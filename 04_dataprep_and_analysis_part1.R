# Data Preparation ####
# Prepare environment ####
library(haven)
library(foreign)
library(dplyr)
library(data.table)
library(tidyverse)
library(fakeunion)
library(arrow)
library(parallel)
library(survival)
library(ggpubr)
library(stringr)
library(labelled)
library(DescTools)
library(lme4)
library(patchwork)
library(margins)
library(RColorBrewer)
library(labelled)
library(flextable)
library(officer)
library(nnet)
library(writexl)
library(xlsx)
library(ggeffects)
library(marginaleffects)
library(scales)

setwd("H:/Kasimir/Interethnic_Unions")

#set values for analysis:
cutoff_firstgen <- 14 #Set max. age at arrival in NL for being part of 1.5 generation. 
lthr <- 18 #set lower age threshold for becoming a potential partner & forming a union
uthr <- 35 #set upper age threshold for becoming a potential partner & forming a union
pmus_thr <- 50 #set threshold for percentage of muslims that makes a country a "Muslim" country.
minyearsresidency <- 5 # define min years of residency in NL to be included in the sample & to the min of years of residency before being considered as ego or alter.
seednr <- 1000

#origin group order for plots:
orig_group_order_once2 <- c("Netherlands", "Germany", "Belgium", "United Kingdom", "Poland", "Spain", 
                            "Suriname", "Antilles", "Cape Verde", "Indonesia",
                            "China", "Hong Kong", "Vietnam",
                            "Bosnia and Herzegovina",
                            "Iran", "Iraq", "Afghanistan", "Pakistan", "Somalia", "Morocco", "Turkey")
#origin groups for datawrangling:
orig_group_order_twice <- c("Netherlands_Netherlands", "Germany_Germany", "Belgium_Belgium", "UnitedKingdom_UnitedKingdom", "Poland_Poland", "Spain_Spain", 
                            "Suriname_Suriname", "DutchAntilles_DutchAntilles", "CapVerde_CapVerde", "Indonesia_Indonesia",
                            "China_China", "Hongkong_Hongkong", "Vietnam_Vietnam",
                            "BosniaHerzegovina_BosniaHerzegovina", 
                            "Iran_Iran", "Iraq_Iraq", "Afghanistan_Afghanistan", "Pakistan_Pakistan", "Somalia_Somalia", "Morocco_Morocco", "Turkey_Turkey")
orig_group_order_originalnames_once <- sub("_.*", "", orig_group_order_twice)
immig_group_order_twice <- orig_group_order_twice[2:21]
muslimgroups <- c("BosniaHerzegovina_BosniaHerzegovina",
                  "Iran_Iran", "Iraq_Iraq", "Afghanistan_Afghanistan", "Pakistan_Pakistan", "Somalia_Somalia", "Morocco_Morocco", "Turkey_Turkey")
nonmuslimimmiggroups <- c("Germany_Germany", "Belgium_Belgium", "UnitedKingdom_UnitedKingdom", "Poland_Poland", "Spain_Spain", "Suriname_Suriname",
                          "DutchAntilles_DutchAntilles", "CapVerde_CapVerde", "Indonesia_Indonesia", "China_China", "Hongkong_Hongkong", "Vietnam_Vietnam")
muslimgroups80 <- c("Afghanistan_Afghanistan", "Iraq_Iraq", "Pakistan_Pakistan", "Somalia_Somalia", "Morocco_Morocco", "Turkey_Turkey")

#some general functions:
`%nin%` <- Negate(`%in%`) #function that negates %in%

# Create CHARPERS file (Characteristics of persons) ####
#load basic register data 
#dataframe for characteristics of persons. Will be used for both, the unionfile and the files of potential partners.
#This charpers dataframe will include information about people's birth year, country of origin, education
gbapersoontab <- read_parquet("H:/Romantic_Unions_Base/Data/Raw_parquet_files/GBAPERSOON2023TABV1.parquet")
names(gbapersoontab) <- tolower(names(gbapersoontab))
gbapersoontab <- as.data.frame(gbapersoontab)
gbapersoontab <- gbapersoontab %>% #get rid of haven labelling and store as numeric variables. 
  mutate(gbageboorteland = as.numeric(as.character(gbageboorteland)),
         gbageboortelandvader = as.numeric(as.character(gbageboortelandvader)),
         gbageboortelandmoeder = as.numeric(as.character(gbageboortelandmoeder)),
         gbageslacht = as.numeric(as.character(gbageslacht)),
         gbaherkomstland = as.numeric(as.character(gbaherkomstland)))

charpers <- gbapersoontab %>%
  select(c("rinpersoon", "gbageslacht", "gbaherkomstland", "gbageboortejaar", "gbageboorteland", "gbageneratie", "gbageboortelandmoeder", "gbageboortelandvader"))
rm(gbapersoontab)

# Add information on first immigration dates:
inmigdat <- read_parquet("H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/first_immigration.parquet")
charpers <- merge(charpers, inmigdat, by = "rinpersoon", all.x = T, all.y = F)

#Generate some basic variables, such as generation and whether someone will be part of the sample later on. 
#assume here that all people (individuals and their patents) for whom we do not observe the country of birth were born abroad
charpers <- charpers %>%
  mutate(firstimdat= as.numeric(substr(firstimdat, 1, 4)),
         gbageboortejaar=as.numeric(gbageboortejaar),
         firstimdat=as.numeric(firstimdat),
         arrival_age = firstimdat - gbageboortejaar,
         arrival_age_above_cutoff = case_when(arrival_age>cutoff_firstgen ~ 1, arrival_age<=cutoff_firstgen ~ 0),
         generation = case_when(gbageboorteland==6030 & gbageboortelandmoeder==6030 & gbageboortelandvader==6030 ~ 0,
                                gbageboorteland!=6030 & gbageboortelandmoeder==6030 & gbageboortelandvader==6030 ~ 0,
                                gbageboorteland==6030 & (gbageboortelandmoeder!=6030 | gbageboortelandvader!=6030) ~ 2, 
                                gbageboorteland!=6030 & (gbageboortelandmoeder!=6030 | gbageboortelandvader!=6030) & arrival_age_above_cutoff==0 ~ 1.5,
                                gbageboorteland!=6030 & (gbageboortelandmoeder!=6030 | gbageboortelandvader!=6030) & arrival_age_above_cutoff==1 ~ 1,
                                gbageboorteland!=6030 & (gbageboortelandmoeder!=6030 | gbageboortelandvader!=6030) & is.na(arrival_age_above_cutoff) ~ NA_real_), #NAs for people who might belong to gen1 or gen1.5 (we don't know!)
         ego_sample = case_when(generation==0 | generation==1.5 | generation==2 ~ 1, generation==1 ~ 0))

#Supplement generational status with information from GBAADRESBUS (contains data about individuals' registration with municipalities). 
#For individuals for whom we do not observe any start date of their migration history to NL, we can use this information. 
tosuppl_immigr <- charpers %>%
  filter(is.na(generation))
#use data on first registration in a Dutch municipality:
adresobjectbus <- read_parquet("H:/Romantic_Unions_Base/Data/Raw_parquet_files/GBAADRESOBJECT2023BUSV1.parquet")
names(adresobjectbus) <- tolower(names(adresobjectbus))
adresobjectbus <- adresobjectbus %>%
  mutate(start_nladdress = as.numeric(substr(gbadatumaanvangadreshouding, start=1, stop=4))) %>%
  select(rinpersoon, start_nladdress)
#extract the first registration of each individual
adresobjectbus <- adresobjectbus %>%
  group_by(rinpersoon) %>%
  arrange(start_nladdress) %>%
  mutate(firstaddress = row_number()) %>%
  ungroup() %>%
  as.data.frame() %>%
  filter(firstaddress==1) %>%
  mutate(already_innl_from = start_nladdress) %>%
  select(rinpersoon, already_innl_from)
#merge it to subsample of those for whom we miss information about arrival date
tosuppl_immigr <- merge(tosuppl_immigr, adresobjectbus, by="rinpersoon", all.x=T, all.y=F)
tosuppl_immigr <- tosuppl_immigr %>%
  mutate(age_at_arrival_address = already_innl_from - gbageboortejaar) %>%
  select(rinpersoon, age_at_arrival_address, already_innl_from)
#merge this information to original charpers dataset
charpers <- merge(charpers, tosuppl_immigr, by = "rinpersoon", all.x = T, all.y = F)
#replace missing values in charpers on firstimdat, arrival_age, arrival_age_above_cutoff, generation and ego_sample. 
charpers <- charpers %>%
  mutate(firstimdat = case_when(!is.na(firstimdat) ~ firstimdat,
                                is.na(firstimdat) ~ already_innl_from),
         arrival_age = case_when(!is.na(arrival_age) ~ arrival_age,
                                 is.na(arrival_age) ~ age_at_arrival_address),
         arrival_age_above_cutoff = case_when(!is.na(arrival_age_above_cutoff) ~ arrival_age_above_cutoff,
                                              is.na(arrival_age_above_cutoff) & arrival_age<=cutoff_firstgen ~ 0,
                                              is.na(arrival_age_above_cutoff) & arrival_age>cutoff_firstgen ~ 1),
         generation = case_when(!is.na(generation) ~ generation,
                                is.na(generation) & arrival_age_above_cutoff==1 ~ 1,
                                is.na(generation) & arrival_age_above_cutoff==0 ~ 1.5),
         ego_sample = case_when(!is.na(ego_sample) ~ ego_sample,
                                is.na(ego_sample) & generation ==1 ~ 0,
                                is.na(ego_sample) & generation == 1.5 ~ 1))
charpers <- charpers %>% select(-c("already_innl_from", "age_at_arrival_address"))
rm(tosuppl_immigr)
rm(adresobjectbus)

#determine origin group for each individual based on country of birth, and country of birth of mother&father. 
charpers <- charpers %>%
  mutate(origingroup = case_when(#Those Born in NL with NL-born mother
    gbageboorteland==6030 & gbageboortelandmoeder==6030 & gbageboortelandvader==6030 ~ 6030,             
    gbageboorteland==6030 & gbageboortelandmoeder==6030 & gbageboortelandvader==0 ~ 6030,
    gbageboorteland==6030 & gbageboortelandmoeder==6030 & gbageboortelandvader %nin% c(0, 6030) ~ gbageboortelandvader,
    #Those Born in NL with mother's birthcountry unknown
    gbageboorteland==6030 & gbageboortelandmoeder==0 & gbageboortelandvader==6030 ~ 6030,                
    gbageboorteland==6030 & gbageboortelandmoeder==0 & gbageboortelandvader==0 ~ 0,
    gbageboorteland==6030 & gbageboortelandmoeder==0 & gbageboortelandvader %nin% c(0, 6030) ~ gbageboortelandvader,
    #Those Born in NL with mother's birthcountry known
    gbageboorteland==6030 & gbageboortelandmoeder %nin% c(0, 6030) & gbageboortelandvader==6030 ~ gbageboortelandmoeder,
    gbageboorteland==6030 & gbageboortelandmoeder %nin% c(0, 6030) & gbageboortelandvader==0 ~ gbageboortelandmoeder,
    gbageboorteland==6030 & gbageboortelandmoeder %nin% c(0, 6030) & gbageboortelandvader %nin% c(0, 6030) ~ gbageboortelandmoeder,
    #Those Born in known country abroad with NL-born mother
    gbageboorteland %nin% c(0, 6030) & gbageboortelandmoeder==6030 & gbageboortelandvader==6030 ~ 6030,
    gbageboorteland %nin% c(0, 6030) & gbageboortelandmoeder==6030 & gbageboortelandvader %nin% c(0, 6030) ~ gbageboorteland,
    gbageboorteland %nin% c(0, 6030) & gbageboortelandmoeder==6030 & gbageboortelandvader==0 ~ gbageboorteland,
    #Those Born in known country abroad with mother born in unknown country
    gbageboorteland %nin% c(0, 6030) & gbageboortelandmoeder==0 & gbageboortelandvader==6030 ~ gbageboorteland,
    gbageboorteland %nin% c(0, 6030) & gbageboortelandmoeder==0 & gbageboortelandvader %nin% c(0, 6030) ~ gbageboorteland,
    gbageboorteland %nin% c(0, 6030) & gbageboortelandmoeder==0 & gbageboortelandvader==0 ~ gbageboorteland,
    #Those Born in known country abroad with mother born in known country
    gbageboorteland %nin% c(0, 6030) & gbageboortelandmoeder %nin% c(0, 6030) & gbageboortelandvader==6030 ~ gbageboorteland,
    gbageboorteland %nin% c(0, 6030) & gbageboortelandmoeder %nin% c(0, 6030) & gbageboortelandvader %nin% c(0, 6030) ~ gbageboorteland,
    gbageboorteland %nin% c(0, 6030) & gbageboortelandmoeder %nin% c(0, 6030) & gbageboortelandvader==0 ~ gbageboorteland,
    #Those Born in unknown country with mother born in NL
    gbageboorteland==0 & gbageboortelandmoeder==6030 & gbageboortelandvader==6030 ~ 6030,
    gbageboorteland==0 & gbageboortelandmoeder==6030 & gbageboortelandvader %nin% c(0, 6030) ~ gbageboortelandvader,
    gbageboorteland==0 & gbageboortelandmoeder==6030 & gbageboortelandvader==0 ~ 0,
    #Those Born in unknown country with mother born in known country abroad
    gbageboorteland==0 & gbageboortelandmoeder %nin% c(0, 6030) & gbageboortelandvader==6030 ~ gbageboortelandmoeder,                                  
    gbageboorteland==0 & gbageboortelandmoeder %nin% c(0, 6030) & gbageboortelandvader %nin% c(0, 6030) ~ gbageboortelandmoeder,
    gbageboorteland==0 & gbageboortelandmoeder %nin% c(0, 6030) & gbageboortelandvader==0 ~ gbageboortelandmoeder,
    #Those Born in unknown country with mother born in unknown country abroad
    gbageboorteland==0 & gbageboortelandmoeder==0 & gbageboortelandvader==6030 ~ 0,
    gbageboorteland==0 & gbageboortelandmoeder==0 & gbageboortelandvader %nin% c(0, 6030) ~ gbageboortelandvader,
    gbageboorteland==0 & gbageboortelandmoeder==0 & gbageboortelandvader==0 ~ 0))

rm(inmigdat)

## Country of origin ####
#Lookup table for countries of origin from CBS, which I supplemented with the country codes and English country names:
lookupcountries <- fread("H:/Romantic_Unions_Base/Data/Reference_tables/countrycodesv12_3lettercodes.csv")
lookupcountries <- lookupcountries %>% select(c("Value", "coo", "code_coo"))
#merge it to the cp datafile for individuals origin country and mothers+fathers country of birth
charpers <- merge(charpers, lookupcountries, by.x = "origingroup", by.y = "Value", suffixes = c("", ""), all.x = T, all.y = F)
charpers <- merge(charpers, lookupcountries, by.x = "gbageboortelandmoeder", by.y = "Value", suffixes = c("", "_m"), all.x = T, all.y = F)
charpers <- merge(charpers, lookupcountries, by.x = "gbageboortelandvader", by.y = "Value", suffixes = c("", "_v"), all.x = T, all.y = F)
charpers <- merge(charpers, lookupcountries, by.x = "gbageboorteland", by.y = "Value", suffixes = c("", "_rinpersoon"), all.x = T, all.y = F)

charpers <- charpers %>%
  mutate(coo = str_replace_all(coo, " ", ""),
         coo_v = str_replace_all(coo_v, " ", ""),
         coo_m = str_replace_all(coo_m, " ", ""),
         coo_rinpersoon = str_replace_all(coo_rinpersoon, " ", ""))

#new variable that defines country of origin based on both parents country of birth - regardless of whether mother or father originates in a country.
charpers <- charpers %>% 
  rowwise() %>%
  mutate(coop = paste(sort(c(coo_m, coo_v)), collapse = "_")) %>%
  ungroup()

#For some people, we do observe the country of birth of their parents but not their own origincountry. We assume that their herkomstland is the country of birth of their mother.
#If the mothers country of birth is also not observed, we assume it is the fathers country of birth. This affects only individuals from origin countries from where very few people immigrate to NL. 
#It therefore doesn't affect the large origin groups we are focusing on. 
charpers <- charpers %>%
  mutate(coo = case_when(coo=="" | coo=="Unknown" ~ coo_m, coo!="" & coo!="Unknown" ~ coo)) %>%
  mutate(coo = case_when(coo=="" | coo=="Unknown" ~ coo_v, coo!="" & coo!="Unknown" ~ coo)) %>%
  mutate(code_coo = case_when(code_coo=="" | code_coo=="ZZZ" ~ code_coo_m, code_coo!="" & code_coo!="ZZZ" ~ code_coo)) %>%
  mutate(code_coo = case_when(code_coo=="" | code_coo=="ZZZ" ~ code_coo_v, code_coo!="" & code_coo!="ZZZ" ~ code_coo)) 

rm(lookupcountries)

charpers <- charpers %>%
  select(-c("gbageboortelandvader", "gbageboortelandmoeder", "gbaherkomstland", "firstimdat", "arrival_age", "arrival_age_above_cutoff"))

charpers <- charpers %>% 
  filter(gbageboortejaar > 1999-uthr & gbageboortejaar < 2023-lthr) #Drop everybody who is out of the age range during the observation window, i.e., is no actual or potential partner.

#Remove all shortterm residents (they are defined as people who are in NL only for max. minyearresidency [defined in top of script] years in in_out_migration.R):
innldur <- read_parquet("H:/Romantic_Unions_Base/Data/In_out_migration_2023/innldur.parquet")
charpers <- merge(charpers, innldur, by = "rinpersoon", all.x = T, all.y = F)
rm(innldur)
#now, remove all people from the sample who are in NL only for a smaller number of years. 
charpers <- charpers %>% filter(innl_duration>=minyearsresidency | is.na(innl_duration)) %>%
  select(-c("innl_duration"))

#Now, also remove all people who entered NL less than minyearsresidency before 2023, i.e., the final year of observation
inmigdat <- read_parquet("H:/Romantic_Unions_Base/Data/In_out_migration_2023/first_immigration.parquet")
charpers <- merge(charpers, inmigdat, by = "rinpersoon", all.x = T, all.y = F)
rm(inmigdat)
charpers <- charpers %>% filter(20231231 - firstimdat >= minyearsresidency*1000 | is.na(firstimdat))

write_parquet(charpers, "H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/charpers.parquet")
rm(charpers)
# Education across different years ####

#Generate classification table for educational degrees:
educlist1 <- read_dta("H:/Romantic_Unions_Base/Data/Reference_tables/OPLEIDINGSNRREFV29.dta") #This links each oplnr to a ctonr. 
educlist1 <- educlist1[educlist1$oplnr!="------", c("oplnr", "cto2021v", "cto2016v")]
educlist1$oplnr <- as.numeric(educlist1$oplnr)
educlist1$cto2021v <- as.numeric(educlist1$cto2021v)
educlist1$cto2016v <- as.numeric(educlist1$cto2016v)
educlist2 <- read_dta("H:/Romantic_Unions_Base/Data/Reference_tables/CTOREFV11.dta") #This links each ctonr to an ISCED Level
educlist2 <- educlist2[, c("cto", "ISCED2011LevelHB")]
educlist2$cto <- as.numeric(educlist2$cto)
educlist2$ISCED2011 <- as.numeric(educlist2$ISCED2011LevelHB)
educcodes <- merge(educlist1, educlist2, by.x = "cto2016v", by.y = "cto", all.x = T, all.y = F) #This creates the classification table linking oplnr to ISCED2011.
educcodes <- educcodes[, c("oplnr", "ISCED2011")]
rm(educlist1)
rm(educlist2)

#For each year 1999-2023: import heduc file, classify education codes with educcodes classification scheme, save as parquet file.
heduc_inputfilenames <- paste0("H:/Romantic_Unions_Base/Data/Raw_parquet_files/heduc", c(1999:2023), ".parquet")
heduc_oplnrhb_names <- paste0("oplnrhb_", c(1999:2023))
heduc_outputfilenames <- paste0("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/heduc", c(1999:2023), "isced.parquet")

for(i in 1:min(length(heduc_inputfilenames), length(heduc_oplnrhb_names))){ #Then loop over the relevant combinations of these two vectors (first element of each vector, second element of each vector, ...)
  heducnew <- read_parquet(heduc_inputfilenames[i])
  heducnew <- merge(heducnew, educcodes, by.x = heduc_oplnrhb_names[i], by.y = "oplnr", all.x = T, all.y = F)
  heducnew <- heducnew %>% 
    select(c("rinpersoon", "ISCED2011"))
  write_parquet(heducnew, heduc_outputfilenames[i])
}
rm(heducnew)
rm(educcodes)
#This loop takes all highest education degrees from 1999, and attaches them to the highest education degrees in 2000, then takes the 2000 degrees and attaches them to the 2001 degrees...
#exports everything back to parquet files --> Always run together with previous chunk that produces the isced.parquet files. 
preceedingyears <- paste0("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/heduc", c(1999:2022), "isced.parquet")
yearstobereplaced <- paste0("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/heduc", c(2000:2023), "isced.parquet")

for(i in 1:min(length(preceedingyears), length(yearstobereplaced))){
heduc_preceed <- read_parquet(preceedingyears[i])
heduc_tbrepl <- read_parquet(yearstobereplaced[i])
heduc_tbrepl <- merge(heduc_preceed, heduc_tbrepl, by = "rinpersoon", all = T)
heduc_tbrepl$ISCED2011 <- ifelse(is.na(heduc_tbrepl$ISCED2011.y), heduc_tbrepl$ISCED2011.x, heduc_tbrepl$ISCED2011.y)
heduc_tbrepl <- heduc_tbrepl[, c("rinpersoon", "ISCED2011")]
write_parquet(heduc_tbrepl, yearstobereplaced[i])
rm(heduc_preceed)
rm(heduc_tbrepl)
}


# Actually observed unions (au) ####
charpers <- read_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/charpers.parquet")
#add information on marriages:
mar <- read_parquet("H:/Romantic_Unions_Base/Data/Raw_parquet_files/GBAVERBINTENISPARTNER2023BUSV1.parquet")
mar <- mar %>% filter(aanvangverbintenis>19940000 & typeverbintenis == "H") #keep only those in observation period and marriages, not registered partnerships

mar <- mar %>%
  mutate(rinpersoon_char = as.character(rinpersoon),
         rinpersoonverbintenisp_char = as.character(rinpersoonverbintenisp)) %>%
  as.data.frame()
mar <- mar %>% #create identifier for a relationship.
  rowwise() %>%
  mutate(mar_comb = paste(sort(c(rinpersoon_char, rinpersoonverbintenisp_char)), collapse = "_")) %>%
  ungroup()
mar <- mar %>% #create identifier for marriage
  mutate(marriage = 1,
         start_marriage = aanvangverbintenis) %>%
  select(c("mar_comb", "marriage", "start_marriage"))

mar <- mar %>%
  mutate(smar = as.Date(as.character(start_marriage), format = "%Y%m%d"))%>% #Date format of start and end-dates
  group_by(mar_comb) %>%
  arrange(smar) %>% #order 
  mutate(n = row_number()) %>% # variable that counts unions per partner combination (just to check it)
  filter(row_number()==1) %>% #select first marriage of a given couple. 
  ungroup()

#add information on all unions:
au <- read_parquet("H:/Romantic_Unions_Base/Data/Raw_parquet_files/GBASAMENWONER2023BUSV1.parquet")
au <- au %>% 
  rename(rinpersoon = RINPERSOON) %>%
  select(c("rinpersoon", "RINPERSOON1PARTNER", "GBAAANVANGSAMENWOONPERIODE1", "GBAEINDESAMENWOONPERIODE1", "GBAREDENAANVANGSAMENWOONPERIODE1"))
#create identifier for unions
au <- au %>%
  rowwise() %>%
  mutate(union_comb = paste(sort(c(rinpersoon, RINPERSOON1PARTNER)), collapse = "_")) %>%
  ungroup()

#Merge partner characteristics to partner0:
au <- merge(x=au, y=charpers, by.x = "rinpersoon", by.y = "rinpersoon", all.x = T, all.y = F)
au <- au %>% rename_with(~paste0(., "_RP0"), gbageboorteland:firstimdat) #rename all columns that were just added with _RP0 suffix

#Merge partner characteristics to partner1:
au <- merge(x=au, y=charpers, by.x = "RINPERSOON1PARTNER", by.y = "rinpersoon", all.x = T, all.y = F)
au <- au %>% rename_with(~paste0(., "_RP1"), gbageboorteland:firstimdat) #rename all columns that were just added with _RP1 suffix

#These unions also include same-sex unions, which we exclude from our analyses#
#Identify everybody who is part of a same-sex union...
samesex_list <- au %>%
  filter(gbageslacht_RP0==gbageslacht_RP1) %>%
  mutate(part_of_samesex_union = 1) %>%
  select(c("rinpersoon", "part_of_samesex_union")) #because each union appears twice, we can just take RP0 and have everyone who was ever part of a samesex union. 
write_parquet(samesex_list, "H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/samesex_list.parquet")
rm(samesex_list)

#determine whether or not individuals are in a union in a given year. 
#The union file includes each union twice (once with male as ego, once with male as alter) -> Just look at rinpersoon and we have all observations we need.
auiu <- au %>% 
  select(c("rinpersoon", "GBAAANVANGSAMENWOONPERIODE1", "GBAEINDESAMENWOONPERIODE1")) %>%
  mutate(iu_2023 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20230101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20230101, 1, 0),
         iu_2022 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20220101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20220101, 1, 0),
         iu_2021 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20210101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20210101, 1, 0),
         iu_2020 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20200101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20200101, 1, 0),
         iu_2019 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20190101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20190101, 1, 0),
         iu_2018 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20180101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20180101, 1, 0),
         iu_2017 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20170101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20170101, 1, 0),
         iu_2016 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20160101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20160101, 1, 0),
         iu_2015 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20150101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20150101, 1, 0),
         iu_2014 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20140101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20140101, 1, 0),
         iu_2013 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20130101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20130101, 1, 0),
         iu_2012 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20120101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20120101, 1, 0),
         iu_2011 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20110101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20110101, 1, 0),
         iu_2010 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20100101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20100101, 1, 0),
         iu_2009 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20090101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20090101, 1, 0),
         iu_2008 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20080101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20080101, 1, 0),
         iu_2007 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20070101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20070101, 1, 0),
         iu_2006 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20060101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20060101, 1, 0),
         iu_2005 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20050101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20050101, 1, 0),
         iu_2004 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20040101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20040101, 1, 0),
         iu_2003 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20030101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20030101, 1, 0),
         iu_2002 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20020101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20020101, 1, 0),
         iu_2001 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20010101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20010101, 1, 0),
         iu_2000 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<20000101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>20000101, 1, 0),
         iu_1999 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<19990101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>19990101, 1, 0),
         iu_1998 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<19980101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>19980101, 1, 0),
         iu_1997 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<19970101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>19970101, 1, 0),
         iu_1996 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<19960101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>19960101, 1, 0),
         iu_1995 = ifelse(as.numeric(GBAAANVANGSAMENWOONPERIODE1)<19950101 & as.numeric(GBAEINDESAMENWOONPERIODE1)>19950101, 1, 0))


#becuase some people have experienced multiple unions in the observation window, we calculate the sum of all observations (unions) per 
#individual for each year. Thus if individual A is in union1 between 20130404 and 20140802 and in union2 between 20160301 and 20170303, 
#their values for 2013, 2014... will be: 0 1 1 0 0 1 1. The auiu dataframe has thus one row per individual that summarizes involvement potentially multiple unions.
auiu <- auiu %>% mutate(GBAAANVANGSAMENWOONPERIODE1 = as.numeric(GBAAANVANGSAMENWOONPERIODE1), GBAEINDESAMENWOONPERIODE1 = as.numeric(GBAEINDESAMENWOONPERIODE1))
auiu <- setDT(auiu)[, lapply(.SD, sum), keyby=rinpersoon]
auiu <- auiu %>% select(-c("GBAAANVANGSAMENWOONPERIODE1", "GBAEINDESAMENWOONPERIODE1"))

#export dataframes for each year:
auiu %>% select(c("rinpersoon", "iu_2023")) %>% mutate(yeariu = 2023) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2023.parquet")
auiu %>% select(c("rinpersoon", "iu_2022")) %>% mutate(yeariu = 2022) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2022.parquet")
auiu %>% select(c("rinpersoon", "iu_2021")) %>% mutate(yeariu = 2021) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2021.parquet")
auiu %>% select(c("rinpersoon", "iu_2020")) %>% mutate(yeariu = 2020) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2020.parquet")
auiu %>% select(c("rinpersoon", "iu_2019")) %>% mutate(yeariu = 2019) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2019.parquet")
auiu %>% select(c("rinpersoon", "iu_2018")) %>% mutate(yeariu = 2018) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2018.parquet")
auiu %>% select(c("rinpersoon", "iu_2017")) %>% mutate(yeariu = 2017) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2017.parquet")
auiu %>% select(c("rinpersoon", "iu_2016")) %>% mutate(yeariu = 2016) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2016.parquet")
auiu %>% select(c("rinpersoon", "iu_2015")) %>% mutate(yeariu = 2015) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2015.parquet")
auiu %>% select(c("rinpersoon", "iu_2014")) %>% mutate(yeariu = 2014) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2014.parquet")
auiu %>% select(c("rinpersoon", "iu_2013")) %>% mutate(yeariu = 2013) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2013.parquet")
auiu %>% select(c("rinpersoon", "iu_2012")) %>% mutate(yeariu = 2012) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2012.parquet")
auiu %>% select(c("rinpersoon", "iu_2011")) %>% mutate(yeariu = 2011) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2011.parquet")
auiu %>% select(c("rinpersoon", "iu_2010")) %>% mutate(yeariu = 2010) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2010.parquet")
auiu %>% select(c("rinpersoon", "iu_2009")) %>% mutate(yeariu = 2009) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2009.parquet")
auiu %>% select(c("rinpersoon", "iu_2008")) %>% mutate(yeariu = 2008) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2008.parquet")
auiu %>% select(c("rinpersoon", "iu_2007")) %>% mutate(yeariu = 2007) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2007.parquet")
auiu %>% select(c("rinpersoon", "iu_2006")) %>% mutate(yeariu = 2006) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2006.parquet")
auiu %>% select(c("rinpersoon", "iu_2005")) %>% mutate(yeariu = 2005) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2005.parquet")
auiu %>% select(c("rinpersoon", "iu_2004")) %>% mutate(yeariu = 2004) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2004.parquet")
auiu %>% select(c("rinpersoon", "iu_2003")) %>% mutate(yeariu = 2003) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2003.parquet")
auiu %>% select(c("rinpersoon", "iu_2002")) %>% mutate(yeariu = 2002) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2002.parquet")
auiu %>% select(c("rinpersoon", "iu_2001")) %>% mutate(yeariu = 2001) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2001.parquet")
auiu %>% select(c("rinpersoon", "iu_2000")) %>% mutate(yeariu = 2000) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_2000.parquet")
auiu %>% select(c("rinpersoon", "iu_1999")) %>% mutate(yeariu = 1999) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_1999.parquet")
auiu %>% select(c("rinpersoon", "iu_1998")) %>% mutate(yeariu = 1998) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_1998.parquet")
auiu %>% select(c("rinpersoon", "iu_1997")) %>% mutate(yeariu = 1997) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_1997.parquet")
auiu %>% select(c("rinpersoon", "iu_1996")) %>% mutate(yeariu = 1996) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_1996.parquet")
auiu %>% select(c("rinpersoon", "iu_1995")) %>% mutate(yeariu = 1995) %>% write_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu_1995.parquet")

write_parquet(auiu, "H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/auiu.parquet")
rm(auiu)

# We now also drop all same-sex couples from au:
au <- au %>%
  filter(gbageslacht_RP0!=gbageslacht_RP1)

samesex_list <- read_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/samesex_list.parquet")

# And also drop all unions involving people who have been or will be in same-sex relationships at some point.
au <- merge(au, samesex_list, by.x = "rinpersoon", by.y = "rinpersoon", all.x = T, all.y = F)
au <- au %>% filter(is.na(part_of_samesex_union)) %>% select(-c("part_of_samesex_union"))
au <- merge(au, samesex_list, by.x = "RINPERSOON1PARTNER", by.y = "rinpersoon", all.x = T, all.y = F)
au <- au %>% filter(is.na(part_of_samesex_union)) %>% select(-c("part_of_samesex_union"))

#And now also drop all unions involving at least one partner who has migrated to the Netherlands less than minresidency years ago. 
au <- au %>% 
  mutate(GBAAANVANGSAMENWOONPERIODE1 = as.numeric(GBAAANVANGSAMENWOONPERIODE1),
         one_partner_not_established = if_else(GBAAANVANGSAMENWOONPERIODE1-firstimdat_RP0 < minyearsresidency*1000 | GBAAANVANGSAMENWOONPERIODE1-firstimdat_RP1 < minyearsresidency*1000, 1, NA))
au <- au %>% filter(is.na(one_partner_not_established))


###Re-order all variables by partners' sex ###
#In the GBASAMENWONERBUS, each person appears twice for each union (once as RP0 and once as RP1). In the case of 
#different-sex unions, we can therefore simply restrict the sample to those unions with a male as RP0 and a female as RP1:
#unions in which partner0 is male: rename columns for RP0 to "h", rename columns for RP1 to "w".
au <- au %>% filter(gbageslacht_RP0==1) %>% as.data.frame() %>%
  rename(rinpersoonh = rinpersoon, rinpersoonw = RINPERSOON1PARTNER)
names(au) <- gsub(x = names(au), pattern = "\\_RP0", replacement = "h")
names(au) <- gsub(x = names(au), pattern = "\\_RP1", replacement = "w")

au <- au %>% #union combination regardless of who is male and who is female in the couple (origin countries sorted alphabetically)
  rowwise() %>%
  mutate(coo_comb = paste(sort(c(cooh, coow)), collapse = "_")) %>%
  mutate(coop_comb = paste(sort(c(cooph, coopw)), collapse = "__")) %>%
  ungroup()

#Some couples may split up and rejoin multiple times throughout their life course. In that case, I only take the first instance of union 
#formation into account. the splitting up&rejoining pattern might result from partners moving to the same place at different times&registering with delay.
au <- au %>%
  mutate(su = as.Date(as.character(GBAAANVANGSAMENWOONPERIODE1), format = "%Y%m%d"), #Date format of start and end-dates
         eu = as.Date(as.character(GBAEINDESAMENWOONPERIODE1), format = "%Y%m%d"),
         rinpersoon_paste = paste(rinpersoonh, rinpersoonw, sep = "_")) %>% #create unique identifier for each h/w combination
  group_by(rinpersoon_paste) %>%
  arrange(su) %>% #order 
  mutate(first_start = first(su), # variables that mark the start/end of the all unions between two partners
         last_end = last(eu),
         n = row_number()) %>% # variable that counts unions per partner combination (just to check it)
  filter(row_number()==1) %>% #select first cohabitation of a given couple. 
  ungroup() %>%
  mutate(union_startyear = as.numeric(substr(GBAAANVANGSAMENWOONPERIODE1, 1, 4)),
         us = union_startyear,
         udur = as.numeric(last_end - first_start), #duration of union
         um = paste0("NL", us))

#How long do unions usually last?
hist(au$udur, breaks = 100) 
quantile(au$udur, probs = c(0.01, 0.05, 0.1, 0.15, 0.2, 0.25, 0.5, 0.75, 0.8, 0.85, 0.9, 0.95, 0.99), na.rm = T)
#We only want to keep those unions in the data frame that last at least 0.5 years (i.e., 365/2 days). They account for 98% of all the unions that remained in the sample so far.
table(au$udur>=365/2)
prop.table(table(au$udur>=365/2))
au <- au %>% filter(udur>=365/2)


#Merge information on marriages to unions based on identifiers:
mar <- mar[, c("mar_comb", "marriage", "smar")]
au <- merge(au, mar, by.x = "union_comb", by.y = "mar_comb", all.x = T, all.y = F)
rm(mar)
#Now, determine whether a union turned into a marriage within 1 year based on dates in au and mar.
au <- au %>%
  mutate(coh_mar_dif = as.numeric(interval(first_start, smar), "days"),
         reltype = case_when(is.na(coh_mar_dif) | coh_mar_dif>365 ~ "cohabitation",
                             coh_mar_dif<=365 ~ "marriage"))

#just as a check for the frequency of marriages and cohabitations
au <- au %>%
  mutate(te = case_when(coh_mar_dif>365 ~ "cont. coh",
                        coh_mar_dif<=365 & coh_mar_dif>=0 ~ "coh_marriage",
                        coh_mar_dif<0 ~ "marriage_coh",
                        is.na(coh_mar_dif) ~ "no marriage"))

#Add information on education to unions:
heduc_inputfilenames <- paste0("02_Data/02_Edit/heduc", c(1999:2023), "isced.parquet")
heduc_varnames_h <- paste0("ISCED_h", c(1999:2023))
heduc_varnames_w <- paste0("ISCED_w", c(1999:2023))
numbersvec <- c(1:25)
heduc_list <- list()

#load all heduc dataframes into a single list:
for(i in 1:min(length(heduc_inputfilenames), length(numbersvec))){
  heduc_list[[numbersvec[i]]] <- read_parquet(heduc_inputfilenames[i])
}

#merge the isced values for each year for each man and woman of each union -> the !! := defines a variable name inside the loop.
for(i in 1:min(length(heduc_varnames_h), length(heduc_varnames_w), length(numbersvec))){
  au <- merge(au, heduc_list[[numbersvec[i]]], by.x = "rinpersoonh", by.y = "rinpersoon", all.x = T, all.y = F) %>% mutate(!! heduc_varnames_h[i] := ISCED2011) %>% select(-c("ISCED2011"))
  au <- merge(au, heduc_list[[numbersvec[i]]], by.x = "rinpersoonw", by.y = "rinpersoon", all.x = T, all.y = F) %>% mutate(!! heduc_varnames_w[i] := ISCED2011) %>% select(-c("ISCED2011"))
}
rm(heduc_list)

#then select the relevant variables:
au <- au %>%
  mutate(iscedh = case_when(um=="NL1999" ~ ISCED_h1999, um=="NL2000" ~ ISCED_h2000, um=="NL2001" ~ ISCED_h2001, um=="NL2002" ~ ISCED_h2002, um=="NL2003" ~ ISCED_h2003,
                            um=="NL2004" ~ ISCED_h2004, um=="NL2005" ~ ISCED_h2005, um=="NL2006" ~ ISCED_h2006, um=="NL2007" ~ ISCED_h2007, um=="NL2008" ~ ISCED_h2008,
                            um=="NL2009" ~ ISCED_h2009, um=="NL2010" ~ ISCED_h2010, um=="NL2011" ~ ISCED_h2011, um=="NL2012" ~ ISCED_h2012, um=="NL2013" ~ ISCED_h2013,
                            um=="NL2014" ~ ISCED_h2014, um=="NL2015" ~ ISCED_h2015, um=="NL2016" ~ ISCED_h2016, um=="NL2017" ~ ISCED_h2017, um=="NL2018" ~ ISCED_h2018,
                            um=="NL2019" ~ ISCED_h2019, um=="NL2020" ~ ISCED_h2020, um=="NL2021" ~ ISCED_h2021, um=="NL2022" ~ ISCED_h2022, um=="NL2023" ~ ISCED_h2023),
         iscedw = case_when(um=="NL1999" ~ ISCED_w1999, um=="NL2000" ~ ISCED_w2000, um=="NL2001" ~ ISCED_w2001, um=="NL2002" ~ ISCED_w2002, um=="NL2003" ~ ISCED_w2003,
                            um=="NL2004" ~ ISCED_w2004, um=="NL2005" ~ ISCED_w2005, um=="NL2006" ~ ISCED_w2006, um=="NL2007" ~ ISCED_w2007, um=="NL2008" ~ ISCED_w2008,
                            um=="NL2009" ~ ISCED_w2009, um=="NL2010" ~ ISCED_w2010, um=="NL2011" ~ ISCED_w2011, um=="NL2012" ~ ISCED_w2012, um=="NL2013" ~ ISCED_w2013,
                            um=="NL2014" ~ ISCED_w2014, um=="NL2015" ~ ISCED_w2015, um=="NL2016" ~ ISCED_w2016, um=="NL2017" ~ ISCED_w2017, um=="NL2018" ~ ISCED_w2018,
                            um=="NL2019" ~ ISCED_w2019, um=="NL2020" ~ ISCED_w2020, um=="NL2021" ~ ISCED_w2021, um=="NL2022" ~ ISCED_w2022, um=="NL2023" ~ ISCED_w2023))
#replace for first & 1.5 generation education missings with 99 -> educated abroad
au <- au %>%
  mutate(iscedh = case_when(!is.na(iscedh) ~ iscedh,
                            is.na(iscedh) & coo_rinpersoonh %nin% c("Netherlands") ~ 99,
                            is.na(iscedh) & coo_rinpersoonh %in% c("Netherlands") ~ 999),
         iscedw = case_when(!is.na(iscedw) ~ iscedw,
                            is.na(iscedw) & coo_rinpersoonw %nin% c("Netherlands") ~ 99,
                            is.na(iscedw) & coo_rinpersoonw %in% c("Netherlands") ~ 999))


#Add age at union formation as additional variable:
au <- au %>%
  mutate(ageh = union_startyear-gbageboortejaarh,
         agew = union_startyear-gbageboortejaarw,
         generationh = case_when(is.na(generationh) ~ "1st or 1.5th",
                                 generationh==0 ~ "0th native",
                                 generationh==1 ~ "1st",
                                 generationh==1.5 ~ "1.5th",
                                 generationh==2 ~ "2nd"),
         generationw = case_when(is.na(generationw) ~ "1st or 1.5th",
                                 generationw==0 ~ "0th native",
                                 generationw==1 ~ "1st",
                                 generationw==1.5 ~ "1.5th",
                                 generationw==2 ~ "2nd"),
         agedif_u = gbageboortejaarw - gbageboortejaarh,
         agedifsq_u = (gbageboortejaarw - gbageboortejaarh)^2,
         cobh = coo_rinpersoonh,
         cobw = coo_rinpersoonw,
         mixedh = case_when(coo_vh==coo_mh & coo_vh!="" & coo_mh!="" ~ 0,
                            coo_vh!=coo_mh & coo_vh!="" & coo_mh!="" ~ 1),
         mixedw = case_when(coo_vw==coo_mw & coo_vw!="" & coo_mw!="" ~ 0,
                            coo_vw!=coo_mw & coo_vw!="" & coo_mw!="" ~ 1),
         idh = rinpersoonh,
         idw = rinpersoonw) %>%
  select(c("idh", "cooh", "cooph", "cobh", "ageh", "generationh", "mixedh", "ego_sampleh", "iscedh",
           "idw", "coow", "coopw", "cobw", "agew", "generationw", "mixedw", "ego_samplew", "iscedw",
           "um", "reltype")) 

### subset actual unions to those formed in period of observation, i.e., after 1 January 1999 
au <- au %>% filter(um %nin% c("NL1995", "NL1996", "NL1997", "NL1998")) %>% mutate(um = as.factor(um)) #convert to factor, since it's needed for the Gullickson approach. 

#continue with one file including all actual unions (au) here:
#Determine whether a certain union is the first union for the male and the female partner:
au <- au %>%
  group_by(idh) %>% arrange(ageh) %>%
  mutate(firstunionh = row_number()) %>%
  ungroup() %>%
  group_by(idw) %>% arrange(agew) %>%
  mutate(firstunionw = row_number()) %>%
  ungroup()

#Generate variables that specify whether a union is part of the men's and the women's ego sample: 
au <- au %>%
  mutate(unionsampleh = case_when(firstunionh==1 & generationh %in% c("0th native", "1.5th", "2nd") ~ 1,
                                  firstunionh>1 | generationh %in% c("1st", "1.5th or 2nd") ~ 0),
         unionsamplew = case_when(firstunionw==1 & generationw %in% c("0th native", "1.5th", "2nd") ~ 1,
                                  firstunionw>1 | generationw %in% c("1st", "1.5th or 2nd") ~ 0))

#Save au file 
write_parquet(au, "H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/au.parquet")

# CREATE FILES INCLUDING POTENTIAL PARTNERS (PP): CPH and CPW ####
# now also specify for the everybody in cp, in which years they are "potential partners". -> later stored in a single variable for each year.
# I create a separate data frame, with one variable for each year stating whether or not an individual is a potential partner in that year.
# Individuals have to fulfill 4 conditions to be a potential partner: within age-range, never part of same-sex union, resident in NL, single

#To keep the data frame as small as possible, I only keep those who are at any time point within the age range.
charpers <- read_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/charpers.parquet")
au <- read_parquet("02_Data/02_Edit/au.parquet")
pp <- charpers %>% 
  mutate(ethdutch = if_else(coop == "Netherlands_Netherlands", 1, 0)) %>% #Indicator for whether someone is ethnically Dutch *i.e., 2 Dutch-born parents
  select("rinpersoon", "gbageboortejaar", "generation", "ethdutch", "firstimdat") %>% filter(gbageboortejaar > 1999-uthr & gbageboortejaar < 2023-lthr) 
pp <- pp %>% mutate(firstimyear = floor(firstimdat/10000)) %>% select(-c("firstimdat"))
#Has an individual ever been part/Will be ever part of a same-sex union?
samesex_list <- read_parquet("02_Data/02_Edit/samesex_list.parquet")
pp <- merge(pp, samesex_list, by = "rinpersoon", all.x = T, all.y = F) 
rm(samesex_list)

# function that creates set of potential partners for each year:
getpotparfile <- function(file_auiu, file_innl, heduc_file, yoi, yoi_factor) {
  #First identify the list of potential partners in a given year:
  pp_year <- pp #get pp as basis for the file.
  auiu_year <- read_parquet(file_auiu) #load file indicating partner status of everybody in the year of interest.
  innl_year <- read_parquet(file_innl) #load file indicating residency status of everybody in the year of interest. 
  heduc_year <- read_parquet(heduc_file) #load file indicating highest education of everybody in the year of interest.
  au_year <- au %>% filter(um == yoi_factor) %>% #load actual unions that started in the year of interest
    mutate(actual_partner = 1) %>% select(c("idh", "idw", "actual_partner")) # and indicate who is an actual partner
  pp_year <- merge(pp_year, auiu_year, by="rinpersoon", all.x = T, all.y = F)
  pp_year <- merge(pp_year, innl_year, by="rinpersoon", all.x = T, all.y = F)
  pp_year <- merge(pp_year, au_year[, c("idh", "actual_partner")], by.x="rinpersoon", by.y="idh", all.x = T, all.y = F)
  pp_year <- pp_year %>% mutate(actual_partnerh = actual_partner) %>% select(-c("actual_partner"))
  pp_year <- merge(pp_year, au_year[, c("idw", "actual_partner")], by.x="rinpersoon", by.y="idw", all.x = T, all.y = F)
  pp_year <- pp_year %>% mutate(actual_partnerw = actual_partner) %>% select(-c("actual_partner"))
  pp_year <- pp_year %>% 
    mutate(a_partner = case_when(is.na(actual_partnerh) & is.na(actual_partnerw) ~ NA_real_,
                                 !is.na(actual_partnerh) | !is.na(actual_partnerw) ~ 1)) %>%
    select(-c("actual_partnerh", "actual_partnerw"))
  names(pp_year) <- c("rinpersoon", "gbageboortejaar", "generation", "ethdutch", "firstimyear", "part_of_samesex_union", "iuvar", "yeariu", "innlvar", "actual_partner") #assign same names to each year variable
  pp_year <- pp_year %>% 
    mutate(innlvar = case_when(innlvar== "in_nl" | is.na(innlvar) ~ "in_nl", innlvar=="out_nl" ~ "out_nl"), #only people who are explicitly not in the country or are not registered in a given year (innl=0) are innl==0. Missings occur because people are not in the migration dataset at all because they remain in NL for the whole time -> coded "in_nl"
           iuvar = case_when(iuvar==1 ~ "in_union", iuvar==0 | is.na(iuvar) ~ "not_in_union"), #people with missings on the in-union variable are not in the union file because they never been in a union -> coded as 0 here
           estinnl = if_else(yoi-firstimyear>=minyearsresidency | generation ==2 | ethdutch==1, 1, 0), #Established in NL if entered NL at least minyearsresidency years ago or second generation.
           potpar = ifelse(iuvar=="not_in_union" & yoi-gbageboortejaar>=lthr & yoi-gbageboortejaar<=uthr & innlvar=="in_nl" & is.na(part_of_samesex_union) & estinnl==1, 1, 0), #potential partners are only those who are currently not in a union, are within the age range and are in NL.
           keeppar = ifelse(potpar==1 | actual_partner==1, 1, 0),
           yearpp = yoi) %>%
    filter(keeppar==1) %>% #only keep those who are potential or actual partners, i.e., only 29% of all people. 
    select(c("rinpersoon", "yearpp"))
  #Second, add information from the other data sets to the list of potential partners
  pp_year <- merge(pp_year, charpers, by = "rinpersoon", all.x = T, all.y = F)
  pp_year <- merge(pp_year, heduc_year, by = "rinpersoon", all.x = T, all.y = F)
  pph_year <- pp_year %>%
    filter(gbageslacht==1) %>%
    mutate(idh = rinpersoon,
           um = paste0("NL", as.character(yearpp)),
           ageh = yoi-gbageboortejaar,
           cooh = coo,
           cooph = coop,
           mixedh = case_when(coo_m==coo_v & coo_m!="" & coo_v!="" ~ 0, 
                              coo_m!=coo_v & coo_m!="" & coo_v!="" ~ 1),
           cobh = coo_rinpersoon, 
           generationh = generation,
           educh = case_when(!is.na(ISCED2011) ~ ISCED2011,
                             is.na(ISCED2011) & cobh %nin% c("Netherlands") ~ 99,
                             is.na(ISCED2011) & cobh %in% c("Netherlands") ~ 999)) %>% #For everyone who was born abroad and has no educ. records in NL, I assume they were educated abroad.
    select(c("idh", "um", "cooh", "cooph", "cobh", "educh", "ageh", "mixedh", "generationh"))
  ppw_year <- pp_year %>%
    filter(gbageslacht==2) %>%
    mutate(idw = rinpersoon,
           um = paste0("NL", as.character(yearpp)),
           agew = yoi-gbageboortejaar,
           coow = coo,
           coopw = coop,
           mixedw = case_when(coo_m==coo_v & coo_m!="" & coo_v!="" ~ 0, 
                              coo_m!=coo_v & coo_m!="" & coo_v!="" ~ 1),
           cobw = coo_rinpersoon, 
           generationw = generation,
           educw = case_when(!is.na(ISCED2011) ~ ISCED2011,
                             is.na(ISCED2011) & cobw %nin% c("Netherlands") ~ 99,
                             is.na(ISCED2011) & cobw %in% c("Netherlands") ~ 999)) %>%
    select(c("idw", "um", "coow", "coopw", "cobw", "educw", "agew", "mixedw", "generationw"))
  potpar_year <- list(pph_year, ppw_year)
  return(potpar_year)
}

#apply this function to all years:
potpar_2023 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2023.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2023.parquet", heduc_file = "02_Data/02_Edit/heduc2023isced.parquet", yoi = 2023, yoi_factor = "NL2023")
potpar_2022 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2022.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2022.parquet", heduc_file = "02_Data/02_Edit/heduc2022isced.parquet", yoi = 2022, yoi_factor = "NL2022")
potpar_2021 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2021.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2021.parquet", heduc_file = "02_Data/02_Edit/heduc2021isced.parquet", yoi = 2021, yoi_factor = "NL2021")
potpar_2020 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2020.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2020.parquet", heduc_file = "02_Data/02_Edit/heduc2020isced.parquet", yoi = 2020, yoi_factor = "NL2020")
potpar_2019 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2019.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2019.parquet", heduc_file = "02_Data/02_Edit/heduc2019isced.parquet", yoi = 2019, yoi_factor = "NL2019")
potpar_2018 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2018.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2018.parquet", heduc_file = "02_Data/02_Edit/heduc2018isced.parquet", yoi = 2018, yoi_factor = "NL2018")
potpar_2017 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2017.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2017.parquet", heduc_file = "02_Data/02_Edit/heduc2017isced.parquet", yoi = 2017, yoi_factor = "NL2017")
potpar_2016 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2016.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2016.parquet", heduc_file = "02_Data/02_Edit/heduc2016isced.parquet", yoi = 2016, yoi_factor = "NL2016")
potpar_2015 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2015.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2015.parquet", heduc_file = "02_Data/02_Edit/heduc2015isced.parquet", yoi = 2015, yoi_factor = "NL2015")
potpar_2014 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2014.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2014.parquet", heduc_file = "02_Data/02_Edit/heduc2014isced.parquet", yoi = 2014, yoi_factor = "NL2014")
potpar_2013 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2013.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2013.parquet", heduc_file = "02_Data/02_Edit/heduc2013isced.parquet", yoi = 2013, yoi_factor = "NL2013")
potpar_2012 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2012.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2012.parquet", heduc_file = "02_Data/02_Edit/heduc2012isced.parquet", yoi = 2012, yoi_factor = "NL2012")
potpar_2011 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2011.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2011.parquet", heduc_file = "02_Data/02_Edit/heduc2011isced.parquet", yoi = 2011, yoi_factor = "NL2011")
potpar_2010 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2010.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2010.parquet", heduc_file = "02_Data/02_Edit/heduc2010isced.parquet", yoi = 2010, yoi_factor = "NL2010")
potpar_2009 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2009.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2009.parquet", heduc_file = "02_Data/02_Edit/heduc2009isced.parquet", yoi = 2009, yoi_factor = "NL2009")
potpar_2008 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2008.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2008.parquet", heduc_file = "02_Data/02_Edit/heduc2008isced.parquet", yoi = 2008, yoi_factor = "NL2008")
potpar_2007 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2007.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2007.parquet", heduc_file = "02_Data/02_Edit/heduc2007isced.parquet", yoi = 2007, yoi_factor = "NL2007")
potpar_2006 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2006.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2006.parquet", heduc_file = "02_Data/02_Edit/heduc2006isced.parquet", yoi = 2006, yoi_factor = "NL2006")
potpar_2005 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2005.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2005.parquet", heduc_file = "02_Data/02_Edit/heduc2005isced.parquet", yoi = 2005, yoi_factor = "NL2005")
potpar_2004 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2004.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2004.parquet", heduc_file = "02_Data/02_Edit/heduc2004isced.parquet", yoi = 2004, yoi_factor = "NL2004")
potpar_2003 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2003.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2003.parquet", heduc_file = "02_Data/02_Edit/heduc2003isced.parquet", yoi = 2003, yoi_factor = "NL2003")
potpar_2002 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2002.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2002.parquet", heduc_file = "02_Data/02_Edit/heduc2002isced.parquet", yoi = 2002, yoi_factor = "NL2002")
potpar_2001 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2001.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2001.parquet", heduc_file = "02_Data/02_Edit/heduc2001isced.parquet", yoi = 2001, yoi_factor = "NL2001")
potpar_2000 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_2000.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_2000.parquet", heduc_file = "02_Data/02_Edit/heduc2000isced.parquet", yoi = 2000, yoi_factor = "NL2000")
potpar_1999 <- getpotparfile(file_auiu = "02_Data/02_Edit/auiu_1999.parquet", file_innl = "H:/Romantic_Unions_Base/Data/In_Out_Migration_2023/innl_files/innl_1999.parquet", heduc_file = "02_Data/02_Edit/heduc1999isced.parquet", yoi = 1999, yoi_factor = "NL1999")

rm(pp)
rm(charpers)
#compile a single dataframe for all potential partners across all years (by sex)
cph <- rbind(potpar_2023[[1]], potpar_2022[[1]], potpar_2021[[1]], potpar_2020[[1]], potpar_2019[[1]], potpar_2018[[1]], potpar_2017[[1]], potpar_2016[[1]], 
             potpar_2015[[1]], potpar_2014[[1]], potpar_2013[[1]], potpar_2012[[1]], potpar_2011[[1]], potpar_2010[[1]], potpar_2009[[1]], potpar_2008[[1]], 
             potpar_2007[[1]], potpar_2006[[1]], potpar_2005[[1]], potpar_2004[[1]], potpar_2003[[1]], potpar_2002[[1]], potpar_2001[[1]], potpar_2000[[1]], potpar_1999[[1]])
cph <- cph %>% arrange(idh, um) # order by idh and year.

cpw <- rbind(potpar_2023[[2]], potpar_2022[[2]], potpar_2021[[2]], potpar_2020[[2]], potpar_2019[[2]], potpar_2018[[2]], potpar_2017[[2]], potpar_2016[[2]], 
             potpar_2015[[2]], potpar_2014[[2]], potpar_2013[[2]], potpar_2012[[2]], potpar_2011[[2]], potpar_2010[[2]], potpar_2009[[2]], potpar_2008[[2]], 
             potpar_2007[[2]], potpar_2006[[2]], potpar_2005[[2]], potpar_2004[[2]], potpar_2003[[2]], potpar_2002[[2]], potpar_2001[[2]], potpar_2000[[2]], potpar_1999[[2]])
cpw <- cpw %>% arrange(idw, um) # order by rinpersoon and year.


write_parquet(cph, "02_Data/02_Edit/cph.parquet")
write_parquet(cpw, "02_Data/02_Edit/cpw.parquet")
rm(list = "potpar_1999", "potpar_2000", "potpar_2001", "potpar_2002", "potpar_2003", "potpar_2004", "potpar_2005", "potpar_2006", "potpar_2007", "potpar_2008", "potpar_2009", "potpar_2010",
   "potpar_2011", "potpar_2012", "potpar_2013", "potpar_2014", "potpar_2015", "potpar_2016", "potpar_2017", "potpar_2018", "potpar_2019", "potpar_2020", "potpar_2021", "potpar_2022", "potpar_2023")
rm(list = "cph", "cpw")

path_to_data <- "H:/Kasimir/Interethnic_Unions/02_Data/02_Edit"
heduc_files_to_delete <- list.files(path_to_data, pattern = "heduc", full.names = T)
file.remove(heduc_files_to_delete)
auiu_files_to_delete <- list.files(path_to_data, pattern = "auiu", full.names = T)
file.remove(auiu_files_to_delete)

# CREATE FILES INCLUDING UNIONS - reload and prepare all datasets required for modelling the marriage markets, define functions and formulae ####
au <- read_parquet("02_Data/02_Edit/au.parquet")

au_s3 <- au %>%
  mutate(eduh = case_when(iscedh %in% c(0, 1, 2) ~ "low(isced0-2)",
                     iscedh %in% c(3, 4, 5) ~ "medium(isced3-5)",
                     iscedh %in% c(6, 7, 8) ~ "high(isced6-8)",
                     iscedh %in% c(99) ~ "abroad",
                     iscedh %in% c(999) ~ "unknownnl"),
         eduw = case_when(iscedw %in% c(0, 1, 2) ~ "low(isced0-2)",
                     iscedw %in% c(3, 4, 5) ~ "medium(isced3-5)",
                     iscedw %in% c(6, 7, 8) ~ "high(isced6-8)",
                     iscedw %in% c(99) ~ "abroad",
                     iscedw %in% c(999) ~ "unknownnl")) %>%
  filter(ageh>=lthr & ageh <= uthr & agew>=lthr & agew <= uthr) %>% 
  as.data.frame()
rm(au)

#Examine, which proportion of the immigrant-origin population we cover with the 20 groups: (once with male and once with male egos)
samp_among_allimmig <- au_s3 %>%
  filter(unionsampleh==1) %>%
  group_by(cooph) %>%
  summarize(N = n()) %>%
  arrange(-N) %>%
  mutate(maingroups = if_else(cooph %in% orig_group_order_twice, 1, 0)) %>%
  mutate(orig1 = sub("\\_.*", "", cooph),
         orig2 = sub(".*_", "", cooph),
         multiethnic = case_when(orig1 == orig2 ~ 0, 
                                 orig1 != orig2 ~ 1)) %>%
  filter(multiethnic==0 & cooph!="Netherlands_Netherlands") %>%
  group_by(maingroups) %>%
  summarise(N_total = sum(N))
samp_among_allimmig[2,2]/(samp_among_allimmig[1,2] + samp_among_allimmig[2,2])
samp_among_allimmig <- au_s3 %>%
  filter(unionsamplew==1) %>%
  group_by(coopw) %>%
  summarize(N = n()) %>%
  arrange(-N) %>%
  mutate(maingroups = if_else(coopw %in% orig_group_order_twice, 1, 0)) %>%
  mutate(orig1 = sub("\\_.*", "", coopw),
         orig2 = sub(".*_", "", coopw),
         multiethnic = case_when(orig1 == orig2 ~ 0, 
                                 orig1 != orig2 ~ 1)) %>%
  filter(multiethnic==0 & coopw!="Netherlands_Netherlands") %>%
  group_by(maingroups) %>%
  summarise(N_total = sum(N))
samp_among_allimmig[2,2]/(samp_among_allimmig[1,2] + samp_among_allimmig[2,2])


N_origgroups_au_s3_me <- au_s3 %>%
  filter(unionsampleh==1) %>%
  group_by(cooph) %>%
  summarize(N = n()) %>%
  arrange(-N) %>%
  filter(cooph!="_" & N>=500) %>%
  mutate(orig1 = sub("\\_.*", "", cooph),
         orig2 = sub(".*_", "", cooph),
         multiethnic = case_when(orig1 == orig2 ~ 0, 
                                 orig1 != orig2 ~ 1))

#share of multiethnic individuals among men's sample: less than 6%
N_origgroups_au_s3_me %>%
  group_by(multiethnic) %>%
  summarise(total_N = sum(N)) %>%
  mutate(share = total_N / sum(total_N))

N_origgroups_au_s3_me <- N_origgroups_au_s3_me %>%
  filter(multiethnic == 0)

N_origgroups_au_s3_we <- au_s3 %>%
  filter(unionsamplew==1) %>%
  group_by(coopw) %>%
  summarize(N = n()) %>%
  arrange(-N) %>%
  filter(coopw!="_" & N>=500) %>%
  mutate(orig1 = sub("\\_.*", "", coopw),
         orig2 = sub(".*_", "", coopw),
         multiethnic = case_when(orig1 == orig2 ~ 0, 
                                 orig1 != orig2 ~ 1)) 

#share of multiethnic individuals among women's sample: less than 6%
N_origgroups_au_s3_we %>%
  group_by(multiethnic) %>%
  summarise(total_N = sum(N)) %>%
  mutate(share = total_N / sum(total_N))

N_origgroups_au_s3_we <- N_origgroups_au_s3_we %>%
  filter(multiethnic == 0)

step3_orig_groups_monoethnic <- intersect(N_origgroups_au_s3_me$cooph, N_origgroups_au_s3_we$coopw)
write.csv(step3_orig_groups_monoethnic, file = "02_Data/02_Edit/step3_orig_groups_monoethnic_list.csv")
step3_orig_groups_monoethnic_once <- sub("^([a-zA-Z]+)_.*", "\\1", step3_orig_groups_monoethnic) #for all these groups, just name them once. 
write.csv(step3_orig_groups_monoethnic_once, file = "02_Data/02_Edit/step3_orig_groups_monoethnic_once_list.csv")

rm(list = c("N_origgroups_au_s3_me", "N_origgroups_au_s3_we"))

##subset to the largest origin groups that remain after dropping all irrelevant cases, 
au_s3 <- au_s3 %>%
  filter(cooph %in% step3_orig_groups_monoethnic & coopw %in% step3_orig_groups_monoethnic)

au_s3 <- au_s3 %>% 
    select(c("idw", "coopw", "cobw", "agew", "eduw", "generationw", "unionsamplew", "idh", "cooph", "cobh", "ageh", "eduh", "generationh", "unionsampleh", "um"))
write_parquet(au_s3, "02_Data/02_Edit/au_s3.parquet")

au_me_s3 <- au_s3 %>%
  filter(unionsampleh==1)
au_we_s3 <- au_s3 %>%
  filter(unionsamplew==1)

# combine datasets for men and women, such that we have one file, with correct egos and alters involving both women and men (either can be ego or alter)
au_me_s3_aux <- au_me_s3 %>% 
  mutate(id_ego = idh, coop_ego = cooph, cob_ego = cobh, age_ego = ageh, edu_ego = eduh, generation_ego = generationh, sex_ego = "male",
         id_alter = idw, coop_alter = coopw, cob_alter = cobw, age_alter = agew, edu_alter = eduw, generation_alter = generationw, sex_alter = "female") %>%
  select(id_ego, coop_ego, cob_ego, age_ego, edu_ego, generation_ego, sex_ego, 
         id_alter, coop_alter, cob_alter, age_alter, edu_alter, generation_alter, sex_alter, um)
au_we_s3_aux <- au_we_s3 %>% 
  mutate(id_ego = idw, coop_ego = coopw, cob_ego = cobw, age_ego = agew, edu_ego = eduw, generation_ego = generationw, sex_ego = "female",
         id_alter = idh, coop_alter = cooph, cob_alter = cobh, age_alter = ageh, edu_alter = eduh, generation_alter = generationh, sex_alter = "male") %>%
  select(id_ego, coop_ego, cob_ego, age_ego, edu_ego, generation_ego, sex_ego, 
         id_alter, coop_alter, cob_alter, age_alter, edu_alter, generation_alter, sex_alter, um)
au_menwomen_s3 <- rbind(au_me_s3_aux, au_we_s3_aux)
rm(list = c("au_me_s3_aux", "au_we_s3_aux"))

au_menwomen_s3 <- au_menwomen_s3 %>%
  mutate(uniontype = case_when(coop_ego==coop_alter ~ "Endogamy",
                               coop_ego=="Netherlands_Netherlands" & coop_alter!="Netherlands_Netherlands" ~ "Exogamy minority-majority",
                               coop_ego!="Netherlands_Netherlands" & coop_alter=="Netherlands_Netherlands" ~ "Exogamy minority-majority",
                               coop_ego!=coop_alter & coop_ego!="Netherlands_Netherlands" & coop_alter!="Netherlands_Netherlands" ~ "Exogamy minority-minority"),
         exo_minmaj = case_when(uniontype=="Exogamy minority-majority" ~ 1, uniontype %in% c("Exogamy minority-minority", "Endogamy") ~ 0),
         exo_minmin = case_when(uniontype=="Exogamy minority-minority" ~ 1, uniontype %in% c("Exogamy minority-majority", "Endogamy") ~ 0),
         endo = case_when(uniontype=="Endogamy" ~ 1, uniontype %in% c("Exogamy minority-minority", "Exogamy minority-majority") ~ 0))

prop.table(table(au_menwomen_s3[au_menwomen_s3$coop_ego!="Netherlands_Netherlands",]$exo_minmin, useNA = "a")) 
#Among all minority group egos, minority-minority unions account for 8% of all unions. 

#create numeric variables for generation and sex
au_menwomen_s3 <- au_menwomen_s3 %>%
  mutate(generation2_ego_num = case_when(generation_ego=="1.5th" ~ 0, generation_ego=="2nd" ~ 1),
         sexmale_ego_num = case_when(sex_ego=="female" ~ 0, sex_ego=="male" ~ 1))

write_parquet(au_me_s3, "02_Data/02_Edit/au_me_s3.parquet")
write_parquet(au_we_s3, "02_Data/02_Edit/au_we_s3.parquet")
write_parquet(au_menwomen_s3, "02_Data/02_Edit/au_menwomen_s3.parquet")
write_parquet(au_s3, "02_Data/02_Edit/au_s3.parquet")
rm(list = c("au_s3", "au_me_s3", "au_we_s3"))

# FIGURE 1: descriptive overview of type of unions (endogamy, min-maj exogamy, min-min exogamy) ####
#Pooled for men and women:
au_menwomen_s3 <- read_parquet("02_Data/02_Edit/au_menwomen_s3.parquet")

au_menwomen_s3_t1 <- au_menwomen_s3 %>%
  group_by(coop_ego) %>%
  summarize(nrobs = n(),
            perc_endo = round(mean(endo), 20),
            perc_exo_minmaj = round(mean(exo_minmaj), 20),
            perc_exo_minmin = round(mean(exo_minmin), 20)) %>%
  mutate(coop_ego = sub("^([a-zA-Z]+)_.*", "\\1", coop_ego),
         coop_ego = case_when(coop_ego %nin% c("DutchAntilles", "UnitedKingdom", "BosniaHerzegovina", "CapVerde", "Hongkong") ~ coop_ego,
                              coop_ego=="DutchAntilles" ~ "Antilles",
                              coop_ego=="UnitedKingdom" ~ "United Kingdom",
                              coop_ego=="CapVerde" ~ "Cape Verde",
                              coop_ego=="Hongkong" ~ "Hong Kong",
                              coop_ego=="BosniaHerzegovina" ~ "Bosnia and Herzegovina"),
         coop_ego_f = as.factor(coop_ego),
         coop_ego_f = fct_relevel(coop_ego_f, orig_group_order_once2))

au_menwomen_s3_t1_long <- pivot_longer(au_menwomen_s3_t1, names_to = "relationship_type",
                                       values_to = "percentage", 
                                       cols = starts_with("perc"))

au_menwomen_s3_t1_long <- au_menwomen_s3_t1_long %>%
  mutate(relationship_type_f = as.factor(case_when(relationship_type=="perc_endo" ~ "Endogamy",
                                                   relationship_type=="perc_exo_minmaj"~ "Exogamy minority–majority",
                                                   relationship_type=="perc_exo_minmin" ~ "Exogamy minority–minority")),
         relationship_type_f = fct_relevel(relationship_type_f, "Endogamy", "Exogamy minority–majority", "Exogamy minority–minority" ))


plot_1 <- ggplot(au_menwomen_s3_t1_long, aes(x=coop_ego_f, y = percentage, fill = relationship_type_f)) +
  geom_bar(position = "stack", stat = "identity", width = 0.7,alpha = 1) +
  scale_fill_manual(values = c("#9E9AC8", "#DADAEB", "#FD8D3C"), breaks = c("Exogamy minority–minority", "Exogamy minority–majority", "Endogamy")) +
  labs(color = "", 
       x = "",
       y = "") +
  scale_y_continuous(expand = c(0,0), limits = c(0, 1), 
                     labels = scales::percent_format(accuracy = 1),
                     breaks = c(0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1)) +
  coord_flip() +
  theme(legend.position = "bottom", legend.title = element_blank(), legend.text = element_text(color = "black"),
        axis.title.x = element_text(vjust = -0.75, face = "bold"),
        axis.title.y = element_text(vjust = 0.75, face = "bold"),
        panel.background = element_blank(),
        panel.grid.major.x = element_line(color = "grey", linewidth = 0.25, linetype = 2),
        axis.text = element_text(color = "black"),
        axis.ticks.y = element_blank(),
        axis.ticks.x = element_line(color = "grey"),
        plot.margin = unit(c(0.1,1,0,0), "cm"), #top, right, bottom, left
        panel.border = element_rect(color = "grey", fill = NA, linewidth = 1))
plot_1
ggsave(plot_1, file = "03_Outputs/01_figures_final/Main_Fig1_partnerchoice_descriptive.png", width = 10, height = 5)
ggsave(plot_1, file = "03_Outputs/01_figures_final/Main_Fig1_partnerchoice_descriptive.svg", width = 10, height = 5)
ggsave(plot_1, file = "03_Outputs/01_figures_final/Main_Fig1_partnerchoice_descriptive.pdf", width = 10, height = 5)

rm(plot_1)
au_menwomen_s3_t1_long <- au_menwomen_s3_t1_long %>% mutate(N_outcome = nrobs * percentage)
write_csv(au_menwomen_s3_t1_long, "03_Outputs/01_figures/Main_Fig1_partnerchoice_table.csv")


# By Sex - for Supplement: ####
au_men_s3_t1 <- au_menwomen_s3 %>%
  filter(sex_ego=="male") %>%
  group_by(coop_ego) %>%
  summarize(m_nrobs = n(),
            m_perc_endo = round(mean(endo), 2),
            m_perc_exo_minmaj = round(mean(exo_minmaj), 2),
            m_perc_exo_minmin = round(mean(exo_minmin), 2))
au_women_s3_t1 <- au_menwomen_s3 %>%
  filter(sex_ego=="female") %>%
  group_by(coop_ego) %>%
  summarize(w_nrobs = n(),
            w_perc_endo = round(mean(endo), 2),
            w_perc_exo_minmaj = round(mean(exo_minmaj), 2),
            w_perc_exo_minmin = round(mean(exo_minmin), 2))
au_t1_bysex <- merge(au_men_s3_t1, au_women_s3_t1, by = "coop_ego")
au_t1_bysex <- au_t1_bysex %>% select(c("coop_ego", "m_perc_exo_minmin", "w_perc_exo_minmin", "m_perc_exo_minmaj", "w_perc_exo_minmaj",
                                        "m_perc_endo", "w_perc_endo", "m_nrobs", "w_nrobs")) %>%
  mutate(nrobs = m_nrobs + w_nrobs, 
         coop_ego = as.character(coop_ego))

m_av_exo_minmin <- prop.table(table(au_menwomen_s3[au_menwomen_s3$coop_ego!="Netherlands_Netherlands" & au_menwomen_s3$sex_ego=="male",]$exo_minmin, useNA = "a"))[2]
w_av_exo_minmin <- prop.table(table(au_menwomen_s3[au_menwomen_s3$coop_ego!="Netherlands_Netherlands" & au_menwomen_s3$sex_ego=="female",]$exo_minmin, useNA = "a"))[2]
m_av_exo_minmaj <- prop.table(table(au_menwomen_s3[au_menwomen_s3$coop_ego!="Netherlands_Netherlands" & au_menwomen_s3$sex_ego=="male",]$exo_minmaj, useNA = "a"))[2]
w_av_exo_minmaj <- prop.table(table(au_menwomen_s3[au_menwomen_s3$coop_ego!="Netherlands_Netherlands" & au_menwomen_s3$sex_ego=="female",]$exo_minmaj, useNA = "a"))[2]
m_av_endo <- prop.table(table(au_menwomen_s3[au_menwomen_s3$coop_ego!="Netherlands_Netherlands" & au_menwomen_s3$sex_ego=="male",]$endo, useNA = "a"))[2]
w_av_endo <- prop.table(table(au_menwomen_s3[au_menwomen_s3$coop_ego!="Netherlands_Netherlands" & au_menwomen_s3$sex_ego=="female",]$endo, useNA = "a"))[2]

sum_m_nrobs <- sum(as.numeric(au_t1_bysex$m_nrobs))
sum_w_nrobs <- sum(as.numeric(au_t1_bysex$w_nrobs))
sum_nrobs <- sum(as.numeric(au_t1_bysex$nrobs))

correlation_mw_endo = cor(au_t1_bysex$m_perc_endo, au_t1_bysex$w_perc_endo)
correlation_mw_exo_minmaj = cor(au_t1_bysex$m_perc_exo_minmaj, au_t1_bysex$w_perc_exo_minmaj)
correlation_mw_exo_minmin = cor(au_t1_bysex$m_perc_exo_minmin, au_t1_bysex$w_perc_exo_minmin)
#get p-values: (all below .001)
cor.test(au_t1_bysex$m_perc_endo, au_t1_bysex$w_perc_endo)
cor.test(au_t1_bysex$m_perc_exo_minmaj, au_t1_bysex$w_perc_exo_minmaj)
cor.test(au_t1_bysex$m_perc_exo_minmin, au_t1_bysex$w_perc_exo_minmin)

au_t1_bysex <- rbind(au_t1_bysex,c("Total", round(m_av_exo_minmin, 2), round(w_av_exo_minmin, 2),
                                   round(m_av_exo_minmaj, 2), round(w_av_exo_minmaj, 2),
                                   round(m_av_endo, 2), round(w_av_endo, 2),
                                   sum_m_nrobs, sum_w_nrobs, sum_nrobs),
                     c("Correlation", 
                                    round(correlation_mw_exo_minmin, 2), NA, 
                                    round(correlation_mw_exo_minmaj, 2), NA, 
                                    round(correlation_mw_endo, 2), NA, 
                                    NA, NA, NA))

au_t1_bysex_flex <- flextable(au_t1_bysex) %>% autofit()
doc <- read_docx()
doc <- body_add_flextable(doc, value = au_t1_bysex_flex)
print(doc, target = "03_Outputs/02_tables/Suppl_TabS2_descriptives_by_sex.docx")

au_t1_bysex_Ns <- au_t1_bysex %>%
  mutate(m_perc_exo_minmin=as.numeric(m_perc_exo_minmin), w_perc_exo_minmin=as.numeric(w_perc_exo_minmin),
         m_perc_exo_minmaj=as.numeric(m_perc_exo_minmaj), w_perc_exo_minmaj=as.numeric(w_perc_exo_minmaj),
         m_perc_endo=as.numeric(m_perc_endo), w_perc_endo=as.numeric(w_perc_endo), 
         m_nrobs=as.numeric(m_nrobs), w_nrobs=as.numeric(w_nrobs),
         m_N_exo_minmin = m_perc_exo_minmin*m_nrobs, w_N_exo_minmin = w_perc_exo_minmin*w_nrobs,
         m_N_exo_minmaj = m_perc_exo_minmaj*m_nrobs, w_N_exo_minmaj = w_perc_exo_minmaj*w_nrobs,
         m_N_endo=m_perc_endo*m_nrobs, w_N_endo=w_perc_endo*w_nrobs,
         across(where(is.numeric), ceiling)) %>%
  select(-c("m_perc_exo_minmin", "w_perc_exo_minmin", "m_perc_exo_minmaj", "w_perc_exo_minmaj", "m_perc_endo", "w_perc_endo"))

write_xlsx(au_t1_bysex_Ns, "03_Outputs/02_tables/Suppl_TabS2_descriptives_by_sex_Ns.xlsx")
rm(list = c("au_t1_bysex", "au_t1_bysex_flex", "au_t1_bysex_Ns", "au_men_s3_t1", "au_women_s3_t1"))


# Supplement Table: marginal frequencies for supplement ####
cph_all <- read_parquet("02_Data/02_Edit/cph.parquet")
cpw_all <- read_parquet("02_Data/02_Edit/cpw.parquet")

summarytable_groups <- au_menwomen_s3 %>%
  mutate(year_um = as.numeric(substr(um, start = 3, stop = 6)),
         edu_high1 = case_when(edu_ego=="high(isced6-8)" ~ 1, edu_ego %in% c("low(isced0-2)", "medium(isced3-5)", "abroad", "unknownnl") ~ 0),
         edu_high2 = case_when(edu_ego=="high(isced6-8)" ~ 1, edu_ego %in% c("low(isced0-2)", "medium(isced3-5)") ~ 0)) %>% #percent higher educated among those with education registered in NL
  group_by(coop_ego) %>%
  summarize(nrobs = n(),
            perc_2ndgen = round(100*mean(generation2_ego_num, na.rm = T), 2),
            perc_male = round(100*mean(sexmale_ego_num), 2),
            mean_age = round(mean(age_ego), 2),
            mean_year = round(mean(year_um), 2),
            mean_eduhigh1 = round(100*mean(edu_high1, na.rm = T), 2),
            mean_eduhigh2 = round(100*mean(edu_high2, na.rm = T), 2))


summarytable_groups$egos_relshare <- summarytable_groups$nrobs / sum(summarytable_groups$nrobs)
summarytable_groups$egos_relimmigshare <- summarytable_groups$nrobs / (sum(summarytable_groups$nrobs) - sum(summarytable_groups[summarytable_groups$coop_ego=="Netherlands_Netherlands",]$nrobs))
summarytable_groups <- summarytable_groups %>%
  mutate(egos_relimmigshare = case_when(coop_ego=="Netherlands_Netherlands" ~ NA, 
                                        coop_ego!="Netherlands_Netherlands" ~ round(egos_relimmigshare, 4)*100),
         egos_relshare = round(egos_relshare, 4)*100)

cph_all_tomerge <- cph_all %>% 
  mutate(coop = cooph, id = idh, generation = generationh, male = 1) %>%
  select(id, coop, generation, male)

cpw_all_tomerge <- cpw_all %>% 
  mutate(coop = coopw, id = idw, generation = generationw, male = 0) %>%
  select(id, coop, generation, male)

cp_all <- rbind(cph_all_tomerge, cpw_all_tomerge)

cp_all %>% filter(coop %in% orig_group_order_twice) %>% group_by(coop) %>% summarize(N_group = n()) %>% print(n = 25) #get size of alter groups. 
cp_all %>% filter(coop %in% orig_group_order_twice) %>% nrow() #get size of alter sample in total

cp_summarytable <- cp_all %>% 
  mutate(generation0 = case_when(generation == 0 ~ 1, generation %in% c(1, 1.5, 2) ~ 0),
         generation1 = case_when(generation == 1 ~ 1, generation %in% c(0, 1.5, 2) ~ 0),
         generation15 = case_when(generation == 1.5 ~ 1, generation %in% c(0, 1, 2) ~ 0),
         generation2 = case_when(generation == 2 ~ 1, generation %in% c(0, 1, 1.5) ~ 0)) %>%
  group_by(coop) %>%
  summarize(nrobs = n(), 
            alter_share_0gen = round(mean(generation0),2),
            alter_share_1gen = round(mean(generation1),2),
            alter_share_15gen = round(mean(generation15),2),
            alter_share_2gen = round(mean(generation2),2),
            alter_share_male = round(mean(male),2))

cp_summarytable$alters_relshare <- cp_summarytable$nrobs / sum(cp_summarytable$nrobs)
cp_summarytable$alters_relimmigshare <- cp_summarytable$nrobs / (sum(cp_summarytable$nrobs) - sum(cp_summarytable[cp_summarytable$coop=="Netherlands_Netherlands",]$nrobs))
cp_summarytable <- cp_summarytable %>%
  mutate(alters_relimmigshare = case_when(coop=="Netherlands_Netherlands" ~ NA, 
                                          coop!="Netherlands_Netherlands" ~ round(alters_relimmigshare, 4)*100))
cp_20immig_N <- cp_all %>% filter(coop %in% orig_group_order_twice) %>% filter(coop != "Netherlands_Netherlands") %>% nrow()
cp_summarytable$alters_relimmig20share <- round(cp_summarytable$nrobs *100 / cp_20immig_N, 2)


summarytable_groups <- merge(summarytable_groups, cp_summarytable[c("coop", "alters_relimmigshare", "alters_relimmig20share", "alter_share_1gen", "alter_share_15gen", "alter_share_2gen", "alter_share_male")], 
                             by.x = "coop_ego", by.y = "coop")


summarytable_groups2 <- summarytable_groups %>%
  mutate(ego_alter_relimmig20share = egos_relimmigshare/alters_relimmig20share,
         ego_alter_relimmigshare = egos_relimmigshare/alters_relimmigshare) %>%
  select(coop_ego, alters_relimmig20share)
#Save group characteristics:
write_parquet(summarytable_groups, "02_Data/02_Edit/summarytable_groups.parquet")
#export as word table:
summarytable_groups_flex <- flextable(summarytable_groups) %>% autofit()
doc <- read_docx()
doc <- body_add_flextable(doc, value = summarytable_groups_flex)
print(doc, target = "03_Outputs/02_tables/Suppl_TabS1_summarytable_groups.docx")

#export as word table (only one extra column):
summarytable_groups_flex <- flextable(summarytable_groups2) %>% autofit()
doc <- read_docx()
doc <- body_add_flextable(doc, value = summarytable_groups_flex)
print(doc, target = "03_Outputs/02_tables/Suppl_TabS1_summarytable2_groups.docx")


rm(list = c("summarytable_groups", "summarytable_groups_flex", "cp_summarytable", "cp_all", "cph_all_tomerge", "cpw_all_tomerge"))


# Multinomial analysis for time trends and generational effects: ####
au_menwomen_s3 <- read_parquet("02_Data/02_Edit/au_menwomen_s3.parquet")

# Generate variables defining religious heritages for egos and alters, whether they share it, and a more fine-grained version of the uniontype variable (dep. var.). 
au_menwomen_s3 <- au_menwomen_s3 %>%
  mutate(relher_ego = case_when(coop_ego %in% c("Netherlands_Netherlands", "Belgium_Belgium", "Indonesia_Indonesia", "UnitedKingdom_UnitedKingdom", "Germany_Germany", "Spain_Spain", "Poland_Poland",  
                                                "CapVerde_CapVerde", "Suriname_Suriname", "DutchAntilles_DutchAntilles", "China_China", "Vietnam_Vietnam", "Hongkong_Hongkong") ~ "Christian and Secular",
                                coop_ego %in% c("BosniaHerzegovina_BosniaHerzegovina", "Iran_Iran") ~ "Partially Muslim",
                                coop_ego %in% c("Afghanistan_Afghanistan", "Turkey_Turkey", "Morocco_Morocco", "Iraq_Iraq", "Pakistan_Pakistan", "Somalia_Somalia") ~ "Muslim"),
         relher_alter = case_when(coop_alter %in% c("Netherlands_Netherlands", "Belgium_Belgium", "Indonesia_Indonesia", "UnitedKingdom_UnitedKingdom", "Germany_Germany", "Spain_Spain", "Poland_Poland",  
                                                "CapVerde_CapVerde", "Suriname_Suriname", "DutchAntilles_DutchAntilles", "China_China", "Vietnam_Vietnam", "Hongkong_Hongkong") ~ "Christian and Secular",
                                coop_alter %in% c("BosniaHerzegovina_BosniaHerzegovina", "Iran_Iran") ~ "Partially Muslim",
                                coop_alter %in% c("Afghanistan_Afghanistan", "Turkey_Turkey", "Morocco_Morocco", "Iraq_Iraq", "Pakistan_Pakistan", "Somalia_Somalia") ~ "Muslim"),
         shared_relher_egoalter_strict = case_when((relher_ego=="Christian and Secular" & relher_alter=="Christian and Secular") | (relher_ego=="Partially Muslim" & relher_alter=="Partially Muslim") |
                                              (relher_ego=="Muslim" & relher_alter=="Muslim") ~ 1,
                                            (relher_ego=="Christian and Secular" & relher_alter %in% c("Partially Muslim", "Muslim")) | 
                                              (relher_ego=="Partially Muslim" & relher_alter %in% c("Christian and Secular", "Muslim")) |
                                              (relher_ego=="Muslim" & relher_alter %in% c("Christian and Secular", "Partially Muslim")) ~ 0),
         shared_relher_egoalter_liberal = case_when((relher_ego %in% c("Christian and Secular", "Partially Muslim") & relher_alter %in% c("Christian and Secular", "Partially Muslim") | 
                                                     (relher_ego %in% c("Muslim", "Partially Muslim") & relher_alter %in% c("Muslim", "Partially Muslim"))) ~ 1,
                                                   (relher_ego=="Christian and Secular" & relher_alter %in% c("Muslim")) |
                                                     (relher_ego=="Muslim" & relher_alter %in% c("Christian and Secular")) ~ 0),
         uniontype_rel_strict = case_when(uniontype=="Endogamy" ~ "Endogamy",
                                          uniontype=="Exogamy minority-majority" ~ "Exogamy minority-majority",
                                          uniontype=="Exogamy minority-minority" & shared_relher_egoalter_strict==1 ~ "Exogamy minority-minority, shared religious heritage",
                                          uniontype=="Exogamy minority-minority" & shared_relher_egoalter_strict==0 ~ "Exogamy minority-minority, no shared religious heritage"),
         uniontype_rel_liberal = case_when(uniontype=="Endogamy" ~ "Endogamy",
                                          uniontype=="Exogamy minority-majority" ~ "Exogamy minority-majority",
                                          uniontype=="Exogamy minority-minority" & shared_relher_egoalter_liberal==1 ~ "Exogamy minority-minority, shared religious heritage",
                                          uniontype=="Exogamy minority-minority" & shared_relher_egoalter_liberal==0 ~ "Exogamy minority-minority, no shared religious heritage"))



# Generate relevant independent variables:
au_menwomen_s3 <- au_menwomen_s3 %>%
  mutate(yearvar = case_when(um %in% c("NL1999", "NL2000", "NL2001", "NL2002", "NL2003") ~ "1999-2003",
                             um %in% c("NL2004", "NL2005", "NL2006", "NL2007", "NL2008") ~ "2004-2008",
                             um %in% c("NL2009", "NL2010", "NL2011", "NL2012", "NL2013") ~ "2009-2013",
                             um %in% c("NL2014", "NL2015", "NL2016", "NL2017", "NL2018") ~ "2014-2018",
                             um %in% c("NL2019", "NL2020", "NL2021", "NL2022", "NL2023") ~ "2019-2023")) %>%
  mutate(y99_03 = if_else(yearvar=="1999-2003", 1, 0),
         y04_08 = if_else(yearvar=="2004-2008", 1, 0),
         y09_13 = if_else(yearvar=="2009-2013", 1, 0),
         y14_18 = if_else(yearvar=="2014-2018", 1, 0),
         y19_23 = if_else(yearvar=="2019-2023", 1, 0))

#subset to dataset with all actual unions to immigrants and their descendants as egos:
au_menwomen_s3_immig <- au_menwomen_s3[au_menwomen_s3$coop_ego!="Netherlands_Netherlands",]
au_menwomen_s3_mus <- au_menwomen_s3[au_menwomen_s3$coop_ego %in% muslimgroups80,]

#Create new dummy variables for the origin groups (Turkey is reference). This is needed for the multinomial models and the predicted probabilities
au_menwomen_s3_immig <- au_menwomen_s3_immig %>%
  mutate(coop_ego_mor = case_when(coop_ego=="Morocco_Morocco" ~ 1, coop_ego!="Morocco_Morocco" ~ 0),
         coop_ego_afg = case_when(coop_ego=="Afghanistan_Afghanistan" ~ 1, coop_ego!="Afghanistan_Afghanistan" ~ 0),
         coop_ego_som = case_when(coop_ego=="Somalia_Somalia" ~ 1, coop_ego!="Somalia_Somalia" ~ 0),
         coop_ego_irq = case_when(coop_ego=="Iraq_Iraq" ~ 1, coop_ego!="Iraq_Iraq" ~ 0),
         coop_ego_pak = case_when(coop_ego=="Pakistan_Pakistan" ~ 1, coop_ego!="Pakistan_Pakistan" ~ 0),
         coop_ego_bel = case_when(coop_ego=="Belgium_Belgium" ~ 1, coop_ego!="Belgium_Belgium" ~ 0),
         coop_ego_uk = case_when(coop_ego=="UnitedKingdom_UnitedKingdom" ~ 1, coop_ego!="UnitedKingdom_UnitedKingdom" ~ 0),
         coop_ego_pol = case_when(coop_ego=="Poland_Poland" ~ 1, coop_ego!="Poland_Poland" ~ 0),
         coop_ego_spa = case_when(coop_ego=="Spain_Spain" ~ 1, coop_ego!="Spain_Spain" ~ 0),
         coop_ego_hok = case_when(coop_ego=="Hongkong_Hongkong" ~ 1, coop_ego!="Hongkong_Hongkong" ~ 0),
         coop_ego_vie = case_when(coop_ego=="Vietnam_Vietnam" ~ 1, coop_ego!="Vietnam_Vietnam" ~ 0),
         coop_ego_ant = case_when(coop_ego=="DutchAntilles_DutchAntilles" ~ 1, coop_ego!="DutchAntilles_DutchAntilles" ~ 0),
         coop_ego_cap = case_when(coop_ego=="CapVerde_CapVerde" ~ 1, coop_ego!="CapVerde_CapVerde" ~ 0),
         coop_ego_bos = case_when(coop_ego=="BosniaHerzegovina_BosniaHerzegovina" ~ 1, coop_ego!="BosniaHerzegovina_BosniaHerzegovina" ~ 0)
         )


#generate separate data frames for each origin group:

au_menwomen_s3_immig_list <- split(au_menwomen_s3_immig, au_menwomen_s3_immig$coop_ego)
for (coop_ego in names(au_menwomen_s3_immig_list)) {
  assign(paste0("au_menwomen_s3_immig_", coop_ego), au_menwomen_s3_immig_list[[coop_ego]])
}

#Function that calculates the predicted probabilities and the contrasts for individual origin groups:
calculate_pred_probs_contrasts_4cats <- function(origgroup, data_set) {
  #run model:
  multinom_generation <- multinom(uniontype_rel_strict ~ generation2_ego_num + sexmale_ego_num + age_ego + y04_08 + y09_13 + y14_18 + y19_23, data = data_set, maxit = 10000)
  #calculate predicted probabilities and contrasts between them:
  contrasts_generations <- comparisons(eval(multinom_generation), 
                                       newdata = datagrid(generation2_ego_num = c(0,1), 
                                                          sexmale_ego_num = mean(get("sexmale_ego_num", data_set)),
                                                          age_ego = mean(get("age_ego", data_set)),
                                                          y04_08 = mean(get("y04_08", data_set)),
                                                          y09_13 = mean(get("y09_13", data_set)),
                                                          y14_18 = mean(get("y14_18", data_set)),
                                                          y19_23 = mean(get("y19_23", data_set))))
  #prepare dataframe with results in wide format
  contrasts_generations <- contrasts_generations %>% 
   filter(term == "generation2_ego_num") %>% 
    mutate(origingroup = origgroup) %>%
    as.data.frame() %>%
    mutate(generation2_ego_num = as.character(generation2_ego_num))
  contrasts_generations <- pivot_wider(contrasts_generations, 
                                       id_cols = c("group", "contrast", "estimate", "p.value", "origingroup"), 
                                       names_from = "generation2_ego_num", names_prefix = "predicted_",
                                       values_from = c("predicted"))
  return(contrasts_generations)
}

calculate_pred_probs_contrasts_3cats <- function(origgroup, data_set) {
  #run model:
  multinom_generation <- multinom(uniontype ~ generation2_ego_num + sexmale_ego_num + age_ego + y04_08 + y09_13 + y14_18 + y19_23, data = data_set, maxit = 10000)
  #calculate predicted probabilities and contrasts between them:
  contrasts_generations <- comparisons(eval(multinom_generation), 
                                       newdata = datagrid(generation2_ego_num = c(0,1), 
                                                          sexmale_ego_num = mean(get("sexmale_ego_num", data_set)),
                                                          age_ego = mean(get("age_ego", data_set)),
                                                          y04_08 = mean(get("y04_08", data_set)),
                                                          y09_13 = mean(get("y09_13", data_set)),
                                                          y14_18 = mean(get("y14_18", data_set)),
                                                          y19_23 = mean(get("y19_23", data_set))))
  #prepare dataframe with results in wide format
  contrasts_generations <- contrasts_generations %>% 
    filter(term == "generation2_ego_num") %>% 
    #select(c("group", "contrast", "generation2_ego_num", "estimate", "p.value", "predicted")) %>%
    mutate(origingroup = origgroup) %>%
    as.data.frame() %>%
    mutate(generation2_ego_num = as.character(generation2_ego_num))
  contrasts_generations <- pivot_wider(contrasts_generations, 
                                       id_cols = c("group", "contrast", "estimate", "p.value", "origingroup"), 
                                       names_from = "generation2_ego_num", names_prefix = "predicted_",
                                       values_from = c("predicted"))
  return(contrasts_generations)
}

#Apply the function to Turkish and Moroccan group for fig 4 & to individual groups for supplementary figure:
contrasts_generations_4cat_tur <- calculate_pred_probs_contrasts_4cats(origgroup = "Turkey_Turkey", data_set = au_menwomen_s3_immig_Turkey_Turkey)
contrasts_generations_4cat_mor <- calculate_pred_probs_contrasts_4cats(origgroup = "Morocco_Morocco", data_set = au_menwomen_s3_immig_Morocco_Morocco)
contrasts_generations_3cat_spa <- calculate_pred_probs_contrasts_3cats(origgroup = "Spain_Spain", data_set = au_menwomen_s3_immig_Spain_Spain)
contrasts_generations_3cat_pol <- calculate_pred_probs_contrasts_3cats(origgroup = "Poland_Poland", data_set = au_menwomen_s3_immig_Poland_Poland)
contrasts_generations_3cat_bos <- calculate_pred_probs_contrasts_3cats(origgroup = "BosniaHerzegovina_BosniaHerzegovina", data_set = au_menwomen_s3_immig_BosniaHerzegovina_BosniaHerzegovina)
contrasts_generations_3cat_irn <- calculate_pred_probs_contrasts_3cats(origgroup = "Iran_Iran", data_set = au_menwomen_s3_immig_Iran_Iran)
contrasts_generations_3cat_cav <- calculate_pred_probs_contrasts_3cats(origgroup = "CapVerde_CapVerde", data_set = au_menwomen_s3_immig_CapVerde_CapVerde)
contrasts_generations_3cat_ant <- calculate_pred_probs_contrasts_3cats(origgroup = "DutchAntilles_DutchAntilles", data_set = au_menwomen_s3_immig_DutchAntilles_DutchAntilles)
contrasts_generations_3cat_sur <- calculate_pred_probs_contrasts_3cats(origgroup = "Suriname_Suriname", data_set = au_menwomen_s3_immig_Suriname_Suriname)
contrasts_generations_3cat_ind <- calculate_pred_probs_contrasts_3cats(origgroup = "Indonesia_Indonesia", data_set = au_menwomen_s3_immig_Indonesia_Indonesia)
contrasts_generations_3cat_chi <- calculate_pred_probs_contrasts_3cats(origgroup = "China_China", data_set = au_menwomen_s3_immig_China_China)
contrasts_generations_3cat_hok <- calculate_pred_probs_contrasts_3cats(origgroup = "Hongkong_Hongkong", data_set = au_menwomen_s3_immig_Hongkong_Hongkong)
contrasts_generations_3cat_vie <- calculate_pred_probs_contrasts_3cats(origgroup = "Vietnam_Vietnam", data_set = au_menwomen_s3_immig_Vietnam_Vietnam)


# Different workflow for models including multiple origin groups: 
# Muslim groups
au_menwomen_s3_immig_mus <- au_menwomen_s3_immig %>% 
  filter(coop_ego %in% c("Afghanistan_Afghanistan", "Somalia_Somalia", "Iraq_Iraq", "Pakistan_Pakistan", "Turkey_Turkey", "Morocco_Morocco"))
multinom_generation_mus <- multinom(uniontype_rel_strict ~ generation2_ego_num*coop_ego_afg + generation2_ego_num*coop_ego_som + generation2_ego_num*coop_ego_pak + 
                                      generation2_ego_num*coop_ego_irq + generation2_ego_num*coop_ego_mor + sexmale_ego_num + age_ego + y04_08 + y09_13 + y14_18 + y19_23,
                                    data = au_menwomen_s3_immig_mus, maxit = 10000)
contrasts_generations_mus <- comparisons(model = multinom_generation_mus, 
                                          newdata = datagrid(generation2_ego_num = c(0,1), 
                                                             sexmale_ego_num = mean(au_menwomen_s3_immig_mus$sexmale_ego_num),
                                                             age_ego = mean(au_menwomen_s3_immig_mus$age_ego),
                                                             y04_08 = mean(au_menwomen_s3_immig_mus$y04_08),
                                                             y09_13 = mean(au_menwomen_s3_immig_mus$y09_13),
                                                             y14_18 = mean(au_menwomen_s3_immig_mus$y14_18),
                                                             y19_23 = mean(au_menwomen_s3_immig_mus$y19_23),
                                                             coop_ego_afg = mean(au_menwomen_s3_immig_mus$coop_ego_afg),
                                                             coop_ego_som = mean(au_menwomen_s3_immig_mus$coop_ego_som),
                                                             coop_ego_pak = mean(au_menwomen_s3_immig_mus$coop_ego_pak),
                                                             coop_ego_irq = mean(au_menwomen_s3_immig_mus$coop_ego_irq),
                                                             coop_ego_mor = mean(au_menwomen_s3_immig_mus$coop_ego_mor)))
contrasts_generations_4cat_mus <- contrasts_generations_mus %>% 
  filter(term == "generation2_ego_num") %>% 
  #select(c("group", "contrast", "generation2_ego_num", "estimate", "p.value", "predicted")) %>%
  mutate(origingroup = "All Muslim Groups") %>%
  as.data.frame() %>%
  mutate(generation2_ego_num = as.character(generation2_ego_num))
contrasts_generations_4cat_mus <- pivot_wider(contrasts_generations_4cat_mus, 
                                          id_cols = c("group", "contrast", "estimate", "p.value", "origingroup"), 
                                          names_from = "generation2_ego_num", names_prefix = "predicted_",
                                          values_from = c("predicted"))

#For main figure: SAPI groups
au_menwomen_s3_immig_sapi <- au_menwomen_s3_immig %>% 
  filter(coop_ego %in% c("Afghanistan_Afghanistan", "Somalia_Somalia", "Iraq_Iraq", "Pakistan_Pakistan"))
multinom_generation_sapi <- multinom(uniontype_rel_strict ~ generation2_ego_num*coop_ego_afg + generation2_ego_num*coop_ego_som + generation2_ego_num*coop_ego_pak +
                                       sexmale_ego_num + age_ego + y04_08 + y09_13 + y14_18 + y19_23,
                                     data = au_menwomen_s3_immig_sapi, maxit = 10000)
contrasts_generations_4cat_sapi <- comparisons(model = multinom_generation_sapi, 
                                     newdata = datagrid(generation2_ego_num = c(0,1), 
                                                        sexmale_ego_num = mean(au_menwomen_s3_immig_sapi$sexmale_ego_num),
                                                        age_ego = mean(au_menwomen_s3_immig_sapi$age_ego),
                                                        y04_08 = mean(au_menwomen_s3_immig_sapi$y04_08),
                                                        y09_13 = mean(au_menwomen_s3_immig_sapi$y09_13),
                                                        y14_18 = mean(au_menwomen_s3_immig_sapi$y14_18),
                                                        y19_23 = mean(au_menwomen_s3_immig_sapi$y19_23),
                                                        coop_ego_afg = mean(au_menwomen_s3_immig_sapi$coop_ego_afg),
                                                        coop_ego_som = mean(au_menwomen_s3_immig_sapi$coop_ego_som),
                                                        coop_ego_pak = mean(au_menwomen_s3_immig_sapi$coop_ego_pak)))
contrasts_generations_4cat_sapi <- contrasts_generations_4cat_sapi %>% 
  filter(term == "generation2_ego_num") %>% 
  #select(c("group", "contrast", "generation2_ego_num", "estimate", "p.value", "predicted")) %>%
  mutate(origingroup = "SAPI") %>%
  as.data.frame() %>%
  mutate(generation2_ego_num = as.character(generation2_ego_num))
contrasts_generations_4cat_sapi <- pivot_wider(contrasts_generations_4cat_sapi, 
                                     id_cols = c("group", "contrast", "estimate", "p.value", "origingroup"), 
                                     names_from = "generation2_ego_num", names_prefix = "predicted_",
                                     values_from = c("predicted"))


#For supplementary figure: European groups: Germany, Belgium, UK including interactions
au_menwomen_s3_immig_gbu <- au_menwomen_s3_immig %>% 
  filter(coop_ego %in% c("Germany_Germany", "Belgium_Belgium", "UnitedKingdom_UnitedKingdom"))
multinom_generation_gbu <- multinom(uniontype ~ generation2_ego_num*coop_ego_bel + generation2_ego_num*coop_ego_uk + sexmale_ego_num + age_ego + y04_08 + y09_13 + y14_18 + y19_23,
                                    data = au_menwomen_s3_immig_gbu, maxit = 10000)
contrasts_generations_3cat_gbu <- comparisons(model = multinom_generation_gbu, 
                                              newdata = datagrid(generation2_ego_num = c(0,1), 
                                                                 sexmale_ego_num = mean(au_menwomen_s3_immig_gbu$sexmale_ego_num),
                                                                 age_ego = mean(au_menwomen_s3_immig_gbu$age_ego),
                                                                 y04_08 = mean(au_menwomen_s3_immig_gbu$y04_08),
                                                                 y09_13 = mean(au_menwomen_s3_immig_gbu$y09_13),
                                                                 y14_18 = mean(au_menwomen_s3_immig_gbu$y14_18),
                                                                 y19_23 = mean(au_menwomen_s3_immig_gbu$y19_23),
                                                                 coop_ego_bel = mean(au_menwomen_s3_immig_gbu$coop_ego_bel),
                                                                 coop_ego_uk = mean(au_menwomen_s3_immig_gbu$coop_ego_uk)))
contrasts_generations_3cat_gbu <- contrasts_generations_3cat_gbu %>% 
  filter(term == "generation2_ego_num") %>% 
  #select(c("group", "contrast", "generation2_ego_num", "estimate", "p.value", "predicted")) %>%
  mutate(origingroup = "GBU") %>%
  as.data.frame() %>%
  mutate(generation2_ego_num = as.character(generation2_ego_num))
contrasts_generations_3cat_gbu <- pivot_wider(contrasts_generations_3cat_gbu, 
                                              id_cols = c("group", "contrast", "estimate", "p.value", "origingroup"), 
                                              names_from = "generation2_ego_num", names_prefix = "predicted_",
                                              values_from = c("predicted"))


#For supplementary figure: SAPI
au_menwomen_s3_immig_sapi <- au_menwomen_s3_immig %>% 
  filter(coop_ego %in% c("Somalia_Somalia", "Pakistan_Pakistan", "Afghanistan_Afganistan", "Iraq_Iraq"))
multinom_generation_sapi <- multinom(uniontype ~ generation2_ego_num*coop_ego_pak + generation2_ego_num*coop_ego_afg + generation2_ego_num*coop_ego_irq + 
                                       sexmale_ego_num + age_ego + y04_08 + y09_13 + y14_18 + y19_23,
                                     data = au_menwomen_s3_immig_sapi, maxit = 10000)
contrasts_generations_3cat_sapi <- comparisons(model = multinom_generation_sapi, 
                                              newdata = datagrid(generation2_ego_num = c(0,1), 
                                                                 sexmale_ego_num = mean(au_menwomen_s3_immig_sapi$sexmale_ego_num),
                                                                 age_ego = mean(au_menwomen_s3_immig_sapi$age_ego),
                                                                 y04_08 = mean(au_menwomen_s3_immig_sapi$y04_08),
                                                                 y09_13 = mean(au_menwomen_s3_immig_sapi$y09_13),
                                                                 y14_18 = mean(au_menwomen_s3_immig_sapi$y14_18),
                                                                 y19_23 = mean(au_menwomen_s3_immig_sapi$y19_23),
                                                                 coop_ego_pak = mean(au_menwomen_s3_immig_sapi$coop_ego_pak),
                                                                 coop_ego_afg = mean(au_menwomen_s3_immig_sapi$coop_ego_afg),
                                                                 coop_ego_irq = mean(au_menwomen_s3_immig_sapi$coop_ego_irq)))
contrasts_generations_3cat_sapi <- contrasts_generations_3cat_sapi %>% 
  filter(term == "generation2_ego_num") %>% 
  #select(c("group", "contrast", "generation2_ego_num", "estimate", "p.value", "predicted")) %>%
  mutate(origingroup = "SAPI") %>%
  as.data.frame() %>%
  mutate(generation2_ego_num = as.character(generation2_ego_num))
contrasts_generations_3cat_sapi <- pivot_wider(contrasts_generations_3cat_sapi, 
                                              id_cols = c("group", "contrast", "estimate", "p.value", "origingroup"), 
                                              names_from = "generation2_ego_num", names_prefix = "predicted_",
                                              values_from = c("predicted"))


df_fig_4cat <- rbind(contrasts_generations_4cat_mus, contrasts_generations_4cat_tur, contrasts_generations_4cat_mor, contrasts_generations_4cat_sapi) %>% 
  mutate(sign = case_when(p.value >=0.05 ~ "n.s.",
                          p.value < 0.05 & p.value>=0.01 ~ "*", 
                          p.value < 0.01 & p.value >=0.001 ~ "**", 
                          p.value < 0.001 ~ "***"))

df_fig_3cat <- rbind(contrasts_generations_3cat_gbu, 
                     contrasts_generations_3cat_spa, contrasts_generations_3cat_pol, contrasts_generations_3cat_bos,
                     contrasts_generations_3cat_irn, contrasts_generations_3cat_cav, 
                     contrasts_generations_3cat_ant, contrasts_generations_3cat_sur, contrasts_generations_3cat_ind, 
                     contrasts_generations_3cat_chi, contrasts_generations_3cat_hok, contrasts_generations_3cat_vie)

df_fig_3cat <- df_fig_3cat %>% 
  mutate(sign = case_when(p.value >=0.05 ~ "n.s.",
                          p.value < 0.05 & p.value>=0.01 ~ "*", 
                          p.value < 0.01 & p.value >=0.001 ~ "**", 
                          p.value < 0.001 ~ "***"))

# Figure 4: Generation differences in different partnership types, 4cat outcome among Muslim-heritage groups ####
df_fig_4cat <- df_fig_4cat %>% 
  mutate(origingroup = case_when(origingroup=="SAPI" ~ "Somalia, Pakistan, Afghanistan, Iraq",
                           origingroup=="Turkey_Turkey" ~ "Turkey",
                           origingroup=="Morocco_Morocco" ~ "Morocco",
                           origingroup=="All Muslim Groups" ~ "All Muslim groups"),
  origingroup = factor(origingroup, levels = c("Somalia, Pakistan, Afghanistan, Iraq", "Morocco", "Turkey", "All Muslim groups")))

df_fig_4cat_annotate <- df_fig_4cat %>%
  mutate(ypos = (predicted_0 + predicted_1)/2)


#Produce the individual panels of the Plot:
generation_plot_mus_endog <- ggplot(subset(df_fig_4cat, group == "Endogamy")) +
  geom_segment(aes(x=origingroup, xend=origingroup, y=predicted_0, yend=predicted_1), color = "grey") +
  geom_point(aes(x=origingroup, y=predicted_0), color = "#9E9AC8") +
  geom_point(aes(x=origingroup, y=predicted_1), color = "#FD8D3C") +
  geom_text(data = df_fig_4cat_annotate[df_fig_4cat_annotate$group=="Endogamy",], 
            aes(x=origingroup, y = ypos, label = sign), vjust = -0.5, size = 3, fontface = "bold") + 
  coord_flip() +
  theme_minimal() +
  geom_hline(yintercept = 0, color = "grey2") +
  theme(plot.title = element_text(hjust = 0.5, size = 10, face = "bold"),
        axis.text.x = element_text(size = 10),
        axis.text = element_text(color = "black"),
        axis.title.x = element_text(size = 10, face = "bold"),
        panel.grid.major.y = element_blank(),
        panel.border = element_rect(color = "grey", fill = NA, linewidth = 1)) +
  ggtitle("Endogamy with partner from own minority group") + 
  xlab("") +
  ylab("Predicted Probability")

generation_plot_mus_exominmaj <- ggplot(subset(df_fig_4cat, group == "Exogamy minority-majority")) +
  geom_segment(aes(x=origingroup, xend=origingroup, y=predicted_0, yend=predicted_1), color = "grey") +
  geom_point(aes(x=origingroup, y=predicted_0), color = "#9E9AC8") +
  geom_point(aes(x=origingroup, y=predicted_1), color = "#FD8D3C") +
  geom_text(data = df_fig_4cat_annotate[df_fig_4cat_annotate$group=="Exogamy minority-majority",], 
            aes(x=origingroup, y = ypos, label = sign), vjust = -0.5, size = 3, fontface = "bold") + 
  coord_flip() +
  
  scale_y_continuous(labels = function(x) sub("^0\\.", ".", x), limits = c(0,1)) + 
  theme_minimal() +
  geom_hline(yintercept = 0, color = "grey2") +
  theme(plot.title = element_text(hjust = 0.5, size = 10, face = "bold"),
        axis.text.y = element_blank(),
        axis.text.x = element_text(size = 10),
        axis.text = element_text(color = "black"),
        axis.title.x = element_text(size = 10, face = "bold"),
        panel.grid.major.y = element_blank(),
        panel.border = element_rect(color = "grey", fill = NA, linewidth = 1)) +
  ggtitle("Exogamy with partner from majority group") + 
  xlab("") +
  ylab("Predicted Probability") 

generation_plot_mus_exominminrelshare <- ggplot(subset(df_fig_4cat, group == "Exogamy minority-minority, shared religious heritage")) +
  geom_segment(aes(x=origingroup, xend=origingroup, y=predicted_0, yend=predicted_1), color = "grey") +
  geom_point(aes(x=origingroup, y=predicted_0), color = "#9E9AC8") +
  geom_point(aes(x=origingroup, y=predicted_1), color = "#FD8D3C") +
  geom_text(data = df_fig_4cat_annotate[df_fig_4cat_annotate$group=="Exogamy minority-minority, shared religious heritage",], 
            aes(x=origingroup, y = ypos, label = sign), vjust = -0.5, size = 3, fontface = "bold") + 
  scale_y_continuous(labels = function(x) sub("^0\\.", ".", x), limits = c(0,0.2)) + 
  coord_flip() +
  theme_minimal() +
  geom_hline(yintercept = 0, color = "grey2") +
  theme(plot.title = element_text(hjust = 0.5, size = 10, face = "bold"),
        axis.text.x = element_text(size = 10),
        axis.text = element_text(color = "black"),
        axis.title.x = element_text(size = 10, face = "bold"),
        panel.grid.major.y = element_blank(),
        panel.border = element_rect(color = "grey", fill = NA, linewidth = 1)) +
  ggtitle("Exogamy with partner from 
another Muslim minority group") + 
  xlab("") +
  ylab("Predicted Probability")

generation_plot_mus_exominminrelnoshare <- ggplot(subset(df_fig_4cat, group == "Exogamy minority-minority, no shared religious heritage")) +
  geom_segment(aes(x=origingroup, xend=origingroup, y=predicted_0, yend=predicted_1), color = "grey") +
  geom_point(aes(x=origingroup, y=predicted_0), color = "#9E9AC8") +
  geom_point(aes(x=origingroup, y=predicted_1), color = "#FD8D3C") +
  geom_text(data = df_fig_4cat_annotate[df_fig_4cat_annotate$group=="Exogamy minority-minority, no shared religious heritage",], 
            aes(x=origingroup, y = ypos, label = sign), vjust = -0.5, size = 3, fontface = "bold") + 
  scale_y_continuous(labels = function(x) sub("^0\\.", ".", x), limits = c(0,0.2)) + 
  coord_flip() +
  theme_minimal() +
  geom_hline(yintercept = 0, color = "grey2") +
  theme(plot.title = element_text(hjust = 0.5, size = 10, face = "bold"),
        axis.text.y = element_blank(),
        axis.text.x = element_text(size = 10),
        axis.title.x = element_text(size = 10, face = "bold"),
        panel.grid.major.y = element_blank(),
        panel.border = element_rect(color = "grey", fill = NA, linewidth = 1)) +
  ggtitle("Exogamy with partner from 
another non-Muslim minority group") + 
  xlab("") +
  ylab("Predicted Probability")


#generate custom legend:
df <- data.frame(
  x = c(1:6),
  y = c(11:16),
  Generation = rep(c("1.5th (immigrated before age 15)", "2nd (born in the Netherlands)"), each = 3))
custom_colors <- c("1.5th (immigrated before age 15)" = "#9E9AC8", "2nd (born in the Netherlands)" = "#FD8D3C")
pl <- ggplot(df, aes(x,y,color=Generation)) +
  geom_point(size = 4) +
  scale_color_manual(values = custom_colors) +
  guides(color = guide_legend(override.aes = list(size = 3))) +
  theme_minimal() +
  theme(legend.position = "bottom",
        legend.text = element_text(color = "black"))
legend_fig4 <- get_legend(pl)

fig4design <- c("AABB
                 AABB
                 AABB
                 AABB
                 CCDD
                 CCDD
                 CCDD
                 CCDD
                 EEEE")

#Create the final plot
generation_plot_mus <- wrap_plots(generation_plot_mus_endog, generation_plot_mus_exominmaj, generation_plot_mus_exominminrelshare, generation_plot_mus_exominminrelnoshare, legend_fig4, design = fig4design)
generation_plot_mus
ggsave(generation_plot_mus, file = "03_Outputs/01_figures_final/Main_Fig4_generation_plot_mus.png", width = 9, height = 5)
ggsave(generation_plot_mus, file = "03_Outputs/01_figures_final/Main_Fig4_generation_plot_mus.svg", width = 9, height = 5)
ggsave(generation_plot_mus, file = "03_Outputs/01_figures_final/Main_Fig4_generation_plot_mus.pdf", width = 9, height = 5)


#get Ns for this plot:
au_menwomen_s3_immig_mus <- au_menwomen_s3_immig_mus %>%
  mutate(coop_ego2 = case_when(coop_ego =="Turkey_Turkey" ~ "Turkey",
                              coop_ego =="Morocco_Morocco" ~ "Morocco",
                              coop_ego %in% c("Iraq_Iraq", "Afghanistan_Afghanistan", "Somalia_Somalia", "Pakistan_Pakistan") ~ "Somalia, Afghanistan, Pakistan, Iraq"))
Fig4_Ns_15gen <- as.data.frame.matrix(table(au_menwomen_s3_immig_mus[au_menwomen_s3_immig_mus$generation2_ego_num==0,]$coop_ego2, au_menwomen_s3_immig_mus[au_menwomen_s3_immig_mus$generation2_ego_num==0,]$uniontype_rel_liberal)) %>% mutate(generation = "1.5")
Fig4_Ns_2gen <- as.data.frame.matrix(table(au_menwomen_s3_immig_mus[au_menwomen_s3_immig_mus$generation2_ego_num==1,]$coop_ego2, au_menwomen_s3_immig_mus[au_menwomen_s3_immig_mus$generation2_ego_num==1,]$uniontype_rel_liberal)) %>% mutate(generation = "2")
Fig4_Ns <- rbind(Fig4_Ns_15gen, Fig4_Ns_2gen)
Fig4_Ns$group <- rep(c("Morocco", "Somalia, Afghanistan, Pakistan, Iraq", "Turkey"), times = 2)

write_xlsx(Fig4_Ns, "03_Outputs/01_figures/Main_Fig4_generation_plot_mus_Ns.xlsx")

# Supplement Figure: Generation Plot for all groups with 3 outcome levels ####
df_fig_3cat <- df_fig_3cat %>% 
  mutate(origingroup = case_when(origingroup=="GBU" ~ "Germany, Belgium, United Kingdom",
                                 origingroup=="Vietnam_Vietnam" ~ "Vietnam",
                                 origingroup=="China_China" ~ "China",
                                 origingroup=="Hongkong_Hongkong" ~ "Hongkong",
                                 origingroup=="Suriname_Suriname" ~ "Suriname",
                                 origingroup=="Poland_Poland" ~ "Poland",
                                 origingroup=="Iran_Iran" ~ "Iran",
                                 origingroup=="Indonesia_Indonesia" ~ "Indonesia",
                                 origingroup=="DutchAntilles_DutchAntilles" ~ "Antilles",
                                 origingroup=="CapVerde_CapVerde" ~ "Cape Verde",
                                 origingroup=="BosniaHerzegovina_BosniaHerzegovina" ~ "Bosnia Herzegovina",
                                 origingroup=="Spain_Spain" ~ "Spain"),
         origingroup = factor(origingroup, levels = c("Germany, Belgium, United Kingdom", "Poland", "Spain", "Suriname", "Antilles", "Cape Verde", 
                                                      "Indonesia", "China", "Hongkong", "Vietnam",  "Bosnia Herzegovina", "Iran" 
                                                      #"Iraq", "Afghanistan",  "Pakistan", "Somalia", 
                                                      #"Somalia, Pakistan, Afghanistan, Iraq",
                                                      #"Morocco", "Turkey"
                                                      )))

  
df_fig_3cat_annotate <- df_fig_3cat %>%
  mutate(ypos = (predicted_0 + predicted_1)/2)

generation_plot_endog <- ggplot(subset(df_fig_3cat, group=="Endogamy")) +
  geom_segment(aes(x=origingroup, xend=origingroup, y=predicted_0, yend=predicted_1), color = "grey") +
  geom_point(aes(x=origingroup, y=predicted_0), color = "#9E9AC8") +
  geom_point(aes(x=origingroup, y=predicted_1), color = "#FD8D3C") +
  geom_text(data = df_fig_3cat_annotate[df_fig_3cat_annotate$group=="Endogamy",], 
            aes(x=origingroup, y = ypos, label = sign), vjust = -0.5, size = 3, fontface = "bold") + 
  geom_hline(yintercept = 0, color = "grey2") +
  coord_flip() +
  theme_minimal() +
  scale_y_continuous(labels = number_format(accuracy = 0.01), limits = c(0,1)) + 
  theme(plot.title = element_text(hjust = 0.5, size = 10, face = "bold"),
        axis.text.x = element_text(size = 10),
        axis.title.x = element_text(size = 10, face = "bold"),
        panel.grid.major.y = element_blank(),
        panel.border = element_rect(color = "grey", fill = NA, linewidth = 1)) +
  ggtitle("Endogamy") +
  xlab("")+
  ylab("Predicted Probability")

generation_plot_exominmaj <- ggplot(subset(df_fig_3cat, group=="Exogamy minority-majority")) +
  geom_segment(aes(x=origingroup, xend=origingroup, y=predicted_0, yend=predicted_1), color = "grey") +
  geom_point(aes(x=origingroup, y=predicted_0), color = "#9E9AC8") +
  geom_point(aes(x=origingroup, y=predicted_1), color = "#FD8D3C") +
  geom_text(data = df_fig_3cat_annotate[df_fig_3cat_annotate$group=="Exogamy minority-majority",], 
            aes(x=origingroup, y = ypos, label = sign), vjust = -0.5, size = 3, fontface = "bold") + 
  geom_hline(yintercept = 0, color = "grey2") +
  coord_flip() +
  theme_minimal() +
  scale_y_continuous(labels = number_format(accuracy = 0.01), limits = c(0,1)) + 
  theme(plot.title = element_text(hjust = 0.5, size = 10, face = "bold"),
        axis.text.x = element_text(size = 10),
        axis.text.y = element_blank(),
        axis.title.x = element_text(size = 10, face = "bold"),
        panel.grid.major.y = element_blank(),
        panel.border = element_rect(color = "grey", fill = NA, linewidth = 1)) +
  ggtitle("Exogamy minority-majority") +
  xlab("")+
  ylab("Predicted Probability")

generation_plot_exominmin <- ggplot(subset(df_fig_3cat, group=="Exogamy minority-minority")) +
  geom_segment(aes(x=origingroup, xend=origingroup, y=predicted_0, yend=predicted_1), color = "grey") +
  geom_point(aes(x=origingroup, y=predicted_0), color = "#9E9AC8") +
  geom_point(aes(x=origingroup, y=predicted_1), color = "#FD8D3C") +
  geom_text(data = df_fig_3cat_annotate[df_fig_3cat_annotate$group=="Exogamy minority-minority",], 
            aes(x=origingroup, y = ypos, label = sign), vjust = -0.5, size = 3, fontface = "bold") + 
  geom_hline(yintercept = 0, color = "grey2") +
  coord_flip() +
  theme_minimal() +
  scale_y_continuous(labels = number_format(accuracy = 0.01), limits = c(0,1)) + 
  theme(plot.title = element_text(hjust = 0.5, size = 10, face = "bold"),
        axis.text.x = element_text(size = 10),
        axis.text.y = element_blank(),
        axis.title.x = element_text(size = 10, face = "bold"),
        panel.grid.major.y = element_blank(),
        panel.border = element_rect(color = "grey", fill = NA, linewidth = 1)) +
  ggtitle("Exogamy minority-minority") +
  xlab("")+
  ylab("Predicted Probability")


#Create the final plot

design_all <- c("ABC
                 ABC
                 ABC
                 ABC
                 ABC
                 ABC
                 ABC
                 ABC
                 ABC
                 ABC
                 EEE")
generation_plot_all <- wrap_plots(generation_plot_endog, generation_plot_exominmaj, generation_plot_exominmin, legend_fig4, design = design_all)
generation_plot_all
ggsave(generation_plot_all, file = "03_Outputs/01_figures/Suppl_FigSX_generation_plot_all.png", width = 9, height = 5)


au_menwomen_s3_immig <- au_menwomen_s3_immig %>%
  mutate(coop_ego2 = case_when(coop_ego %in% c("Germany_Germany", "Belgium_Belgium", "UnitedKingdom_UnitedKingdom") ~ "Germany, Belgium, United Kingdom", 
                               coop_ego %in% c("Somalia_Somalia", "Pakistan_Pakistan", "Afganistan_Afghanistan", "Iraq_Iraq") ~ "Somalia, Pakistan, Afghanistan, Iraq",
                               coop_ego %nin% c("Germany_Germany", "Belgium_Belgium", "UnitedKingdom_UnitedKingdom", "Somalia_Somalia", "Pakistan_Pakistan", "Afganistan_Afghanistan", "Iraq_Iraq") ~ coop_ego))
FigSX_Ns_15gen <- as.data.frame.matrix(table(au_menwomen_s3_immig[au_menwomen_s3_immig$generation2_ego_num==0,]$coop_ego2, au_menwomen_s3_immig[au_menwomen_s3_immig$generation2_ego_num==0,]$uniontype)) %>% mutate(generation = "1.5")
FigSX_Ns_2gen <- as.data.frame.matrix(table(au_menwomen_s3_immig[au_menwomen_s3_immig$generation2_ego_num==1,]$coop_ego2, au_menwomen_s3_immig[au_menwomen_s3_immig$generation2_ego_num==1,]$uniontype)) %>% mutate(generation = "2")
FigSX_generation_plot_all_Ns <- rbind(FigSX_Ns_15gen, FigSX_Ns_2gen)
FigSX_generation_plot_all_Ns$group <- rownames(FigSX_generation_plot_all_Ns)
write_xlsx(FigSX_generation_plot_all_Ns, "03_Outputs/01_figures/FigSX_generation_plot_all_Ns.xlsx")

# Figure 5: (upper row of panels) Differences across years / timing ####
au_menwomen_s3_musyear <- au_menwomen_s3_immig %>%
  filter(coop_ego %in% c("Somalia_Somalia", "Afghanistan_Afghanistan", "Iraq_Iraq", "Pakistan_Pakistan", "Morocco_Morocco", "Turkey_Turkey"))

#Model including all Muslim groups together:
multinom_years_mus <- multinom(uniontype_rel_strict ~ yearvar*coop_ego_afg + yearvar*coop_ego_irq + yearvar*coop_ego_mor + 
                                 yearvar*coop_ego_pak + yearvar*coop_ego_som +
                                 generation2_ego_num + age_ego + sexmale_ego_num, data = au_menwomen_s3_musyear, maxit = 1000)
#Model including Turkish group:
multinom_years_tur <- multinom(uniontype_rel_strict ~ yearvar +
                                 generation2_ego_num + age_ego + sexmale_ego_num, data = subset(au_menwomen_s3_musyear, coop_ego=="Turkey_Turkey"), maxit = 1000)
#Model including Moroccan group:
multinom_years_mor <- multinom(uniontype_rel_strict ~ yearvar +
                                 generation2_ego_num + age_ego + sexmale_ego_num, data = subset(au_menwomen_s3_musyear, coop_ego=="Morocco_Morocco"), maxit = 1000)
#Model including SAPI groups:
multinom_years_sapi <- multinom(uniontype_rel_strict ~ yearvar*coop_ego_afg + yearvar*coop_ego_irq +
                                  yearvar*coop_ego_pak + yearvar*coop_ego_som +
                                  generation2_ego_num + age_ego + sexmale_ego_num, 
                                data = subset(au_menwomen_s3_musyear, coop_ego %in% c("Iraq_Iraq", "Pakistan_Pakistan", "Somalia_Somalia", "Afghanistan_Afghanistan")), maxit = 1000)

predictions_years_mus <- ggeffects::ggemmeans(multinom_years_mus, terms = c("yearvar"))
predictions_years_mus_df <- as.data.frame(predictions_years_mus)
predictions_years_mus_df <- predictions_years_mus_df %>%
  mutate(x = as.character(x),
         origingroup = "All Muslim groups")

predictions_years_tur <- ggeffects::ggemmeans(multinom_years_tur, terms = c("yearvar"))
predictions_years_tur_df <- as.data.frame(predictions_years_tur)
predictions_years_tur_df <- predictions_years_tur_df %>%
  mutate(x = as.character(x),
         origingroup = "Turkey")

predictions_years_mor <- ggeffects::ggemmeans(multinom_years_mor, terms = c("yearvar"))
predictions_years_mor_df <- as.data.frame(predictions_years_mor)
predictions_years_mor_df <- predictions_years_mor_df %>%
  mutate(x = as.character(x),
         origingroup = "Morocco")

predictions_years_sapi <- ggeffects::ggemmeans(multinom_years_sapi, terms = c("yearvar"))
predictions_years_sapi_df <- as.data.frame(predictions_years_sapi)
predictions_years_sapi_df <- predictions_years_sapi_df %>%
  mutate(x = as.character(x),
         origingroup = "Somalia, Pakistan, Afghanistan, Iraq")

predictions_years_mus <- rbind(predictions_years_tur_df, predictions_years_mor_df, predictions_years_sapi_df)

predictions_years_mus$origingroup <- factor(predictions_years_mus$origingroup, levels = c("Turkey", "Morocco", "Somalia, Pakistan, Afghanistan, Iraq"))

predictions_years_mus <- predictions_years_mus %>%
  mutate(x = case_when(x == "1999-2003" ~ "1999–2003",
                       x == "2004-2008" ~ "2004–2008",
                       x == "2009-2013" ~ "2009–2013",
                       x == "2014-2018" ~ "2014–2018",
                       x == "2019-2023" ~ "2019–2023"))
plot_years_mus <- ggplot(predictions_years_mus, aes(x=x, y=predicted, fill = response.level)) +
  facet_wrap(~origingroup, nrow = 1) +
  geom_bar(position="stack", stat="identity") +
  scale_y_continuous(breaks = c(0, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1),
                     labels = c("0", ".1", ".2", ".3", ".4", ".5", "0.6", "0.7", "0.8", "0.9", "1")) +
  scale_fill_manual(values = c("Endogamy" = "#FD8D3C", "Exogamy minority-majority" = "#CBC9E2",
                               "Exogamy minority-minority, no shared religious heritage" = "#9E9AC8",
                               "Exogamy minority-minority, shared religious heritage" = "#6A51A3"),
                    labels = c("Endogamy", "Exogamy with partner from majority group", 
                               "Exogamy with partner From a non-Muslim minority group", "Exogamy with partner from another Muslim minority group")) +
  theme_minimal() +
  theme(legend.position = "bottom",
        legend.box.margin = margin(-20,0,0,0),
        axis.title.y = element_text(face = "bold"),
        strip.text = element_text(face = "bold"),
        axis.text.x = element_text(angle = 45, vjust = 0.8, hjust = 0.8),
        axis.text = element_text(color = "black"),
        legend.title = element_blank(),
        legend.text = element_text(color = "black"),
        panel.border = element_rect(color = "grey", fill = NA, linewidth = 1)) + 
  guides(fill=guide_legend(ncol=2))+
  xlab("") +
  ylab("Predicted Probability from
Multinomial Logistic Regressions") 
plot_years_mus
ggsave(plot_years_mus, file = "03_Outputs/01_figures_final/Main_Fig5_years_mus.png", width = 10, height = 7)
ggsave(plot_years_mus, file = "03_Outputs/01_figures_final/Main_Fig5_years_mus.svg", width = 10, height = 7)
ggsave(plot_years_mus, file = "03_Outputs/01_figures_final/Main_Fig5_years_mus.pdf", width = 10, height = 7)

predictions_years_mus$response.level_f <- factor(predictions_years_mus$response.level, levels = c("Endogamy", "Exogamy minority-majority", "Exogamy minority-minority, no shared religious heritage", "Exogamy minority-minority, shared religious heritage"))
predictions_years_mus$x_f <- factor(predictions_years_mus$x, levels = c("1999-2003", "2004-2008", "2009-2013", "2014-2018", "2019-2023"))
predictions_years_mus <- predictions_years_mus %>%
  mutate(x_num = case_when(x=="1999-2003" ~ 1, x=="2004-2008" ~ 2, x=="2009-2013" ~ 3, x=="2014-2018" ~ 4, x=="2019-2023" ~ 5))


#Check Ns across years:
table(au_menwomen_s3_mus[au_menwomen_s3_mus$coop_ego=="Turkey_Turkey",]$yearvar, au_menwomen_s3_mus[au_menwomen_s3_mus$coop_ego=="Turkey_Turkey",]$uniontype_rel_strict)
table(au_menwomen_s3_mus[au_menwomen_s3_mus$coop_ego=="Morocco_Morocco",]$yearvar, au_menwomen_s3_mus[au_menwomen_s3_mus$coop_ego=="Morocco_Morocco",]$uniontype_rel_strict)
table(au_menwomen_s3_mus[au_menwomen_s3_mus$coop_ego %in% c("Iraq_Iraq", "Pakistan_Pakistan", "Somalia_Somalia", "Afghanistan_Afghanistan"),]$yearvar, 
      au_menwomen_s3_mus[au_menwomen_s3_mus$coop_ego %in% c("Iraq_Iraq", "Pakistan_Pakistan", "Somalia_Somalia", "Afghanistan_Afghanistan"),]$uniontype_rel_strict)

table(au_menwomen_s3_mus[au_menwomen_s3_mus$coop_ego=="Iraq_Iraq",]$yearvar, au_menwomen_s3_mus[au_menwomen_s3_mus$coop_ego=="Iraq_Iraq",]$uniontype_rel_strict)
table(au_menwomen_s3_mus$coop_ego, au_menwomen_s3_mus$yearvar) #all of the SAPI groups grow over time (more union formers in later years) --> trend not just driven by changing subgroup composition

#get Ns for this plot:
au_menwomen_s3_musyear <- au_menwomen_s3_musyear %>%
  mutate(coop_ego2 = case_when(coop_ego =="Turkey_Turkey" ~ "Turkey",
                               coop_ego =="Morocco_Morocco" ~ "Morocco",
                               coop_ego %in% c("Iraq_Iraq", "Afghanistan_Afghanistan", "Somalia_Somalia", "Pakistan_Pakistan") ~ "Somalia, Afghanistan, Pakistan, Iraq"))
FigSX_Ns_y99_03 <- as.data.frame.matrix(table(au_menwomen_s3_musyear[au_menwomen_s3_musyear$y99_03==1,]$coop_ego2, au_menwomen_s3_musyear[au_menwomen_s3_musyear$y99_03==1,]$uniontype_rel_strict)) %>% mutate(year = "y99_03")
FigSX_Ns_y04_08 <- as.data.frame.matrix(table(au_menwomen_s3_musyear[au_menwomen_s3_musyear$y04_08==1,]$coop_ego2, au_menwomen_s3_musyear[au_menwomen_s3_musyear$y04_08==1,]$uniontype_rel_strict)) %>% mutate(year = "y04_08")
FigSX_Ns_y09_13 <- as.data.frame.matrix(table(au_menwomen_s3_musyear[au_menwomen_s3_musyear$y09_13==1,]$coop_ego2, au_menwomen_s3_musyear[au_menwomen_s3_musyear$y09_13==1,]$uniontype_rel_strict)) %>% mutate(year = "y09_13")
FigSX_Ns_y14_18 <- as.data.frame.matrix(table(au_menwomen_s3_musyear[au_menwomen_s3_musyear$y14_18==1,]$coop_ego2, au_menwomen_s3_musyear[au_menwomen_s3_musyear$y14_18==1,]$uniontype_rel_strict)) %>% mutate(year = "y14_18")
FigSX_Ns_y19_23 <- as.data.frame.matrix(table(au_menwomen_s3_musyear[au_menwomen_s3_musyear$y19_23==1,]$coop_ego2, au_menwomen_s3_musyear[au_menwomen_s3_musyear$y19_23==1,]$uniontype_rel_strict)) %>% mutate(year = "y19_23")

Fig5_Ns <- rbind(FigSX_Ns_y99_03, FigSX_Ns_y04_08, FigSX_Ns_y09_13, FigSX_Ns_y14_18, FigSX_Ns_y19_23)
Fig5_Ns$group <- rep(c("Morocco", "Somalia, Afghanistan, Pakistan, Iraq", "Turkey"), times = 5)

write_xlsx(Fig5_Ns, "03_Outputs/01_figures/Main_Fig5_years_mus_Ns.xlsx")


au_menwomen_s3_musyear_grpsze <- au_menwomen_s3_musyear %>%
  group_by(coop_ego, yearvar) %>%
  summarize(ego_count = n()) %>%
  mutate(yearvar=as.factor(yearvar))

groupsizes_time <- ggplot(au_menwomen_s3_musyear_grpsze, aes(x = yearvar, y = ego_count, fill = coop_ego, group = coop_ego)) +
  geom_area()

ggsave(plot = groupsizes_time, filename = "03_Outputs/01_figures/Extra_groupsize_overtime.png", width = 7, height = 7)

#clear changes in relative size of Muslim groups over time:
grpsze2 <- au_menwomen_s3_musyear %>%
  mutate(group2cat = case_when(coop_ego %in% c("Turkey_Turkey") ~ "Turkey",
                               coop_ego %in% c("Morocco_Morocco") ~ "Morocco",
                               coop_ego %in% c("Afghanistan_Afghanistan", "Pakistan_Pakistan", "Somalia_Somalia", "Iraq_Iraq") ~ "SAPI")) %>%
  group_by(group2cat, yearvar) %>%
  summarize(ego_count = n()) %>%
  group_by(yearvar) %>%
  mutate(prop_group = ego_count / sum(ego_count))
grpsze2

grpsze <- au_menwomen_s3_musyear %>%
  filter(yearvar %in% c("1999-2003", "2019-2023")) %>%
  mutate(group2cat = case_when(coop_ego %in% c("Turkey_Turkey", "Morocco_Morocco") ~ "TM",
                               coop_ego %in% c("Afghanistan_Afghanistan", "Pakistan_Pakistan", "Somalia_Somalia", "Iraq_Iraq") ~ "SAPI")) %>%
  group_by(group2cat, yearvar) %>%
  summarize(ego_count = n())

#calculate by how much the turkish and the moroccan group account for the overall increase in Muslim groups in size over time: 80%
(grpsze[4,3]-grpsze[3,3])/(grpsze[2,3]+grpsze[4,3]-grpsze[1,3]-grpsze[3,3])

# Supplement Figure: Time trends among non-Muslim groups ####

#Model including Indonesian minority groups:
multinom_years_ind <- multinom(uniontype ~ yearvar +
                                 generation2_ego_num + age_ego + sexmale_ego_num, 
                               data = subset(au_menwomen_s3_immig, coop_ego %in% c("Indonesia_Indonesia")), maxit = 1000)
predictions_years_ind <- ggeffects::ggemmeans(multinom_years_ind, terms = c("yearvar"))
predictions_years_ind_df <- as.data.frame(predictions_years_ind)
predictions_years_ind_df <- predictions_years_ind_df %>%
  mutate(x = as.character(x),
         origingroup = "Indonesia")

#Model including European minority groups:
multinom_years_eur <- multinom(uniontype ~ yearvar*coop_ego_pol + yearvar*coop_ego_uk +
                                  yearvar*coop_ego_bel + yearvar*coop_ego_spa +
                                  generation2_ego_num + age_ego + sexmale_ego_num, 
                                data = subset(au_menwomen_s3_immig, coop_ego %in% c("Germany_Germany", "Belgium_Belgium", "Spain_Spain", "UnitedKingdom_UnitedKingdom", "Poland_Poland")), maxit = 1000)
predictions_years_eur <- ggeffects::ggemmeans(multinom_years_eur, terms = c("yearvar"))
predictions_years_eur_df <- as.data.frame(predictions_years_eur)
predictions_years_eur_df <- predictions_years_eur_df %>%
  mutate(x = as.character(x),
         origingroup = "Belgium, Germany, Poland, Spain, United Kingdom")

#Model including Bosnia and Iran:
multinom_years_bosirn <- multinom(uniontype ~ yearvar*coop_ego_bos + 
                                 generation2_ego_num + age_ego + sexmale_ego_num, 
                               data = subset(au_menwomen_s3_immig, coop_ego %in% c("Iran_Iran", "BosniaHerzegovina_BosniaHerzegovina")), maxit = 1000)
predictions_years_bosirn <- ggeffects::ggemmeans(multinom_years_bosirn, terms = c("yearvar"))
predictions_years_bosirn_df <- as.data.frame(predictions_years_bosirn)
predictions_years_bosirn_df <- predictions_years_bosirn_df %>%
  mutate(x = as.character(x),
         origingroup = "Bosnia Herzegovina, Iran")


#Model including East-Asian minority groups:
multinom_years_asi <- multinom(uniontype ~ yearvar*coop_ego_hok + yearvar*coop_ego_vie +
                                 generation2_ego_num + age_ego + sexmale_ego_num, 
                               data = subset(au_menwomen_s3_immig, coop_ego %in% c("China_China", "Hongkong_Hongkong", "Vietnam_Vietnam")), maxit = 1000)
predictions_years_asi <- ggeffects::ggemmeans(multinom_years_asi, terms = c("yearvar"))
predictions_years_asi_df <- as.data.frame(predictions_years_asi)
predictions_years_asi_df <- predictions_years_asi_df %>%
  mutate(x = as.character(x),
         origingroup = "China, Hongkong, Vietnam")

#Model including Surinamese/Antillean/Capverdian minority groups:
multinom_years_sac <- multinom(uniontype ~ yearvar*coop_ego_ant + yearvar*coop_ego_cap +
                                 generation2_ego_num + age_ego + sexmale_ego_num, 
                               data = subset(au_menwomen_s3_immig, coop_ego %in% c("Suriname_Suriname", "DutchAntilles_DutchAntilles", "CapVerde_CapVerde")), maxit = 1000)
predictions_years_sac <- ggeffects::ggemmeans(multinom_years_sac, terms = c("yearvar"))
predictions_years_sac_df <- as.data.frame(predictions_years_sac)
predictions_years_sac_df <- predictions_years_sac_df %>%
  mutate(x = as.character(x),
         origingroup = "Suriname, Antilles, Cape Verde")

#Model including Dutch majority group:
au_menwomen_s3_dut <- au_menwomen_s3 %>% filter(coop_ego=="Netherlands_Netherlands") %>% mutate(minmajunion = case_when(uniontype=="Endogamy" ~ 0, uniontype=="Exogamy minority-majority" ~ 1))
logit_years_dutch <- glm(minmajunion ~ yearvar + age_ego + sexmale_ego_num, data = subset(au_menwomen_s3_dut, coop_ego=="Netherlands_Netherlands"), family = binomial)
predictions_years_dutch <- ggeffects::ggemmeans(logit_years_dutch, terms = c("yearvar"))
predictions_years_dutch_df <- as.data.frame(predictions_years_dutch)
predictions_years_dutch_df <- predictions_years_dutch_df %>%
  mutate(x = as.character(x),
         response.level = "Exogamy minority-minority",
         origingroup = "Netherlands") %>%
  select(c("x", "predicted", "std.error", "conf.low", "conf.high", "response.level", "group", "origingroup"))


pred_probs_minexo_nonmus <- rbind(predictions_years_eur_df, predictions_years_sac_df, predictions_years_asi_df, predictions_years_bosirn_df,
                                  predictions_years_ind_df, predictions_years_sac_df, predictions_years_dutch_df)

plot_minexo_nonmus <- ggplot(subset(pred_probs_minexo_nonmus, response.level == "Exogamy minority-minority"), 
                             aes(x = x, y=predicted, color = origingroup, group = origingroup)) +
  geom_line() +
  geom_point() +
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = origingroup), alpha = 0.2) +
  scale_color_manual(values = c("Belgium, Germany, Poland, Spain, United Kingdom" = "#54278F",
                                "Bosnia Herzegovina, Iran" = "#CBC9E2",
                               "Suriname, Antilles, Cape Verde" = "#9E9AC8",
                               "China, Hongkong, Vietnam" = "#8C2D04",
                               "Indonesia" = "#FD8D3C",
                               "Netherlands" = "#FDD0A2")) +
  scale_fill_manual(values = c("Belgium, Germany, Poland, Spain, United Kingdom" = "#54278F",
                               "Bosnia Herzegovina, Iran" = "#CBC9E2",
                                "Suriname, Antilles, Cape Verde" = "#9E9AC8",
                                "China, Hongkong, Vietnam" = "#8C2D04",
                                "Indonesia" = "#FD8D3C",
                                "Netherlands" = "#FDD0A2")) +
  theme_minimal() +
  theme(legend.position = "bottom",
        legend.direction = "vertical", 
        axis.title.y = element_text(face = "bold"),
        panel.border = element_rect(color = "grey", fill = NA, linewidth = 1),
        legend.title = element_blank()) +
  ggtitle("") +
  ylab("Predicted Probability") +
  xlab("") +
  ylim(c(0, 0.3))
plot_minexo_nonmus

ggsave(plot = plot_minexo_nonmus, filename = "03_Outputs/01_figures/Suppl_FigSX_timetrend_exominmin_nonmus.png", width = 7, height = 5)

#check underlying Ns:
au_menwomen_s3 <- au_menwomen_s3 %>%
  mutate(coop_ego3 = case_when(coop_ego %in% c("Belgium_Belgium", "Germany_Germany", "Poland_Poland", "Spain_Spain", "UnitedKingdom_UnitedKindgom") ~ "Belgium, Germany, Poland, Spain, United Kingdom",
                               coop_ego %in% c("Suriname_Suriname", "DutchAntilles_DutchAntilles", "CapVerde_CapVerde") ~ "Suriname, Antilles, Cape Verde",
                               coop_ego %in% c("China_China", "Hongkong_Hongkong", "Vietname_Vietnam") ~ "China, Hongkong, Vietnam",
                               coop_ego %in% c("Indonesia_Indonesia") ~ "Indonesia",
                               coop_ego %in% c("Netherlands_Netherlands") ~ "Netherlands"))

FigSX_Ns_y99_03 <- as.data.frame.matrix(table(au_menwomen_s3[au_menwomen_s3$y99_03==1,]$coop_ego3, au_menwomen_s3[au_menwomen_s3$y99_03==1,]$uniontype)) %>% mutate(year = "y99_03")
FigSX_Ns_y04_08 <- as.data.frame.matrix(table(au_menwomen_s3[au_menwomen_s3$y04_08==1,]$coop_ego3, au_menwomen_s3[au_menwomen_s3$y04_08==1,]$uniontype)) %>% mutate(year = "y04_08")
FigSX_Ns_y09_13 <- as.data.frame.matrix(table(au_menwomen_s3[au_menwomen_s3$y09_13==1,]$coop_ego3, au_menwomen_s3[au_menwomen_s3$y09_13==1,]$uniontype)) %>% mutate(year = "y09_13")
FigSX_Ns_y14_18 <- as.data.frame.matrix(table(au_menwomen_s3[au_menwomen_s3$y14_18==1,]$coop_ego3, au_menwomen_s3[au_menwomen_s3$y14_18==1,]$uniontype)) %>% mutate(year = "y14_18")
FigSX_Ns_y19_23 <- as.data.frame.matrix(table(au_menwomen_s3[au_menwomen_s3$y19_23==1,]$coop_ego3, au_menwomen_s3[au_menwomen_s3$y19_23==1,]$uniontype)) %>% mutate(year = "y19_23")
FigSX_Ns <- rbind(FigSX_Ns_y99_03, FigSX_Ns_y04_08, FigSX_Ns_y09_13, FigSX_Ns_y14_18, FigSX_Ns_y19_23)
FigSX_Ns$group <- rownames(FigSX_Ns)

write_xlsx(FigSX_Ns, "03_Outputs/01_figures/Suppl_FigSX_timetrend_exominmin_nonmus_Ns.xlsx")

# Prepare files to create Markets for clogit models ####
#re-load vector of origin groups:
step3_orig_groups_monoethnic <- read.csv("02_Data/02_Edit/step3_orig_groups_monoethnic_list.csv", header = F)$V2
step3_orig_groups_monoethnic <- step3_orig_groups_monoethnic[2:length(step3_orig_groups_monoethnic)]
step3_orig_groups_monoethnic_once <- read.csv("02_Data/02_Edit/step3_orig_groups_monoethnic_once_list.csv", header = F)$V2
step3_orig_groups_monoethnic_once <- step3_orig_groups_monoethnic_once[2:length(step3_orig_groups_monoethnic_once)]
## Prepare files including potential partners ####
cph <- read_parquet("02_Data/02_Edit/cph.parquet")
cph <- cph %>% 
  filter(cooph %in% c(step3_orig_groups_monoethnic) & ageh>=lthr & ageh<=uthr) %>% 
  mutate(eduh = case_when(educh %in% c(0, 1, 2) ~ "low(isced0-2)",
                          educh %in% c(3, 4, 5) ~ "medium(isced3-5)",
                          educh %in% c(6, 7, 8) ~ "high(isced6-8)",
                          educh %in% c(99) ~ "abroad",
                          educh %in% c(999) ~ "unknownnl"),
         generationh = case_when(generationh==0 ~ "0native",
                                 generationh==1 ~ "1gen",
                                 generationh==1.5 ~ "1.5gen",
                                 generationh==2 ~ "2gen")) %>%
  mutate(cooph = as.factor(cooph), cobh = as.factor(cobh), eduh = as.factor(eduh), generationh = as.factor(generationh), um = as.factor(um)) %>%
  select(c("idh", "cooph", "cobh", "ageh", "eduh", "generationh", "um"))


#now, randomly sample one observation per individual (as each person might appear multiple times which blows up the sample size).
set.seed(seednr)
cph <- cph %>%
  group_by(idh) %>%
  mutate(obs = n()) %>% 
  slice_sample(n=1)

cph <- cph %>% select(-c("obs")) %>% as.data.frame() %>% mutate(idh=as.numeric(idh))

write_parquet(cph, "02_Data/02_Edit/cph_all.parquet")


#Women
cpw <- read_parquet("02_Data/02_Edit/cpw.parquet")
cpw <- cpw %>% 
  filter(coopw %in% c(step3_orig_groups_monoethnic) & agew>=lthr & agew<=uthr) %>% 
  mutate(eduw = case_when(educw %in% c(0, 1, 2) ~ "low(isced0-2)",
                          educw %in% c(3, 4, 5) ~ "medium(isced3-5)",
                          educw %in% c(6, 7, 8) ~ "high(isced6-8)",
                          educw %in% c(99) ~ "abroad",
                          educw %in% c(999) ~ "unknownnl"),
         generationw = case_when(generationw==0 ~ "0native",
                                 generationw==1 ~ "1gen",
                                 generationw==1.5 ~ "1.5gen",
                                 generationw==2 ~ "2gen")) %>%
  mutate(coopw = as.factor(coopw), cobw = as.factor(cobw), eduw = as.factor(eduw), generationw = as.factor(generationw), um = as.factor(um)) %>%
  select(c("idw", "coopw", "cobw", "agew", "eduw", "generationw", "um"))

#now, randomly sample one observation per individual (as each person might appear multiple times which blows up the sample size).
#This is to make the calculation of the weights computationally more efficient. 
set.seed(seednr)
cpw <- cpw %>%
  group_by(idw) %>%
  mutate(obs = n()) %>% 
  slice_sample(n=1)

cpw <- cpw %>% select(-c("obs")) %>% as.data.frame() %>% mutate(idw=as.numeric(idw))

write_parquet(cpw, "02_Data/02_Edit/cpw_all.parquet")

#calculate group sizes 
cph_all_groupsizes <- cph %>% group_by(cooph) %>% summarize(groupsize = n())
cpw_all_groupsizes <- cpw %>% group_by(coopw) %>% summarize(groupsize = n())
cp_all_groupsizes <- cbind(cph_all_groupsizes, cpw_all_groupsizes)
colnames(cp_all_groupsizes) <- c("orig_group", "groupsize_men", "orig_group2", "groupsize_women")
cp_all_groupsizes <- cp_all_groupsizes %>% 
  mutate(groupsize = groupsize_men + groupsize_women,
         groupsize_log = log(groupsize)) 

write_parquet(cp_all_groupsizes, "02_Data/02_Edit/groupsizes.parquet")

rm(list = c("cph", "cpw", "cph_all_groupsizes", "cpw_all_groupsizes", "cp_all_groupsizes"))


## Prepare file including actual unions (data frame with one row per actually observed union) ####
au_s3 <- read_parquet("02_Data/02_Edit/au_s3.parquet")
au_s3_fin <- au_s3 %>%
  mutate(unionsample = as.factor(case_when(unionsampleh==1 & unionsamplew==1 ~ "h_w",
                                 unionsampleh==1 & unionsamplew==0 ~ "h_x",
                                 unionsampleh==0 & unionsamplew==1 ~ "x_w",
                                 unionsampleh==0 & unionsamplew==0 ~ "x_x")),
         generationh = as.factor(case_when(generationh=="0th native" ~ "0native", generationh=="1st" ~ "1gen",
                                           generationh=="1.5th" ~ "1.5gen", generationh=="2nd" ~ "2gen")),
         generationw = as.factor(case_when(generationw=="0th native" ~ "0native", generationw=="1st" ~ "1gen",
                                           generationw=="1.5th" ~ "1.5gen", generationw=="2nd" ~ "2gen"))) %>%
  filter(unionsample!="x_x") %>% #remove all unions in which neither h nor w is part of the analytic sample of egos. 
  mutate(cooph=as.factor(cooph), cobh=as.factor(cobh), ageh=as.numeric(ageh), eduh=as.factor(eduh), generationh=as.factor(generationh),
         coopw=as.factor(coopw), cobw=as.factor(cobw), agew=as.numeric(agew), eduw=as.factor(eduw), generationw=as.factor(generationw)) %>%
  select(idh, cooph, cobh, ageh, eduh, generationh, idw, coopw, cobw, agew, eduw, generationw, um, unionsample)

write_parquet(au_s3_fin, "02_Data/02_Edit/au_s3_fin.parquet")
rm(au_s3)

au_s3_fin <- read_parquet("02_Data/02_Edit/au_s3_fin.parquet")

au_s3_fin_allgroups <- au_s3_fin

au_s3_fin_allgroups <- au_s3_fin_allgroups %>%
  mutate(idh = as.numeric(idh), idw = as.numeric(idw),
         cooph = as.factor(cooph), coopw = as.factor(coopw),
         cobh = as.factor(cobh), cobw = as.factor(cobw),
         eduh = as.factor(eduh), eduw = as.factor(eduw),
         generationh = as.factor(generationh), generationw = as.factor(generationw),
         um = as.factor(um), unionsample = as.factor(unionsample)) %>%
  as.data.frame()

write_parquet(au_s3_fin_allgroups, "02_Data/02_Edit/au_s3_fin_allgroups.parquet")

rm(list = c("au_s3_fin", "au_s3_fin_allgroups"))

# function that generates the fake unions ####
#adapted from the fakeunion package by Aaron Gullickson (https://github.com/AaronGullickson/fakeunion)
generateCouples_generalnew <- function(n, actual, men, women, geo, id="id", weight=NULL, keep=NULL, verbose=TRUE) {
  if(!require(wrswoR)) {
    stop("package wrswoR must be installed.")
  }
  if(verbose) {
    cat("\tSet up....")
  }
  
  #remove cases that are missing values on clustering variable
  actual <- actual[!is.na(actual[,geo]),]
  men <- men[!is.na(men[,geo]),]
  women <- women[!is.na(women[,geo]),]
  
  #remove men and women that come from clusters that are not present in actual
  markets <- unique(actual[,geo])
  men <- men[men[,geo] %in% markets,]
  women <- women[women[,geo] %in% markets,]
  
  #check if sample size exceeds the number of alternates in market area
  small.areas <- names(which(table(men[,geo])<n | table(women[,geo])<n))
  if(any(small.areas %in% markets)) {
    warning(paste("The following areas had less than the required sample for men and women and the entire list was drawn:",
                  paste(small.areas[small.areas %in% markets], collapse = ", "),collapse=" "))
    
  }
  
  #decide whether to sample husband or wife
  #if h_x, i.e., only man is in ego group, then definitely sample from his perspective, 
  #vice-versa for women (x_w), 
  #if h_x, i.e., both are eligible egos (most cases) --> sample randomly
  actual <- actual %>% 
    mutate(sampled = case_when(unionsample=="h_x" ~ "h",
                              unionsample=="x_w" ~ "w",
                              unionsample=="h_w" ~ sample(c("h", "w"), size = n(), replace = T)))
  
  if(verbose) {
    cat("Done\n")
  }
  if(verbose) {
    cat("\tSampling from markets...")
  }
  
  #Split the datasets up by the clustering variable
  markets.actual <- split(actual, actual[,geo], drop = TRUE)
  markets.men <- split(men, men[,geo], drop = TRUE)
  markets.women <- split(women, women[,geo], drop = TRUE)
  
  if(length(markets.actual)!=length(markets.men)) {
    stop("The number of clusters for alternate male partners does not equal the number of clusters for actual unions")
  }
  if(length(markets.actual)!=length(markets.women)) {
    stop("The number of clusters for alternate female partners does not equal the number of clusters for actual unions")
  }
  if(any(names(markets.actual)!=names(markets.men))) {
    stop("The clusters for actual unions do not match the clusters of alternate male partners")
  }
  if(any(names(markets.actual)!=names(markets.women))) {
    stop("The clusters for actual unions do not match the clusters of alternate female partners")
  }
  
  #sample the counterfactual unions.
  fakes <- do.call("rbind",
                   mapply(function(markets.actual, market.men, markets.women) {
                     rbind(organizeColumns(samplePartners(subset(markets.actual,sampled=="h"),
                                                          markets.women,n,"w", weight, id),
                                           geo, keep),
                           organizeColumns(samplePartners(subset(markets.actual,sampled=="w"),
                                                          market.men,n,"h", weight, id),
                                           geo, keep))
                   },
                   markets.actual, markets.men, markets.women,SIMPLIFY = FALSE))
  row.names(fakes) <- NULL
  
  if(verbose) {
    cat("Done. \n")
  }
  if(verbose) {
    cat("\tCombining data....")
  }
  
  actual$choice <- TRUE
  actual$group <- ifelse(actual$sampled=="h", actual$idh, actual$idw)
  partners <- rbind(organizeColumns(actual,geo,keep), fakes)
  partners$group <- as.factor(partners$group)
  partners <- partners[order(partners$group),]
  
  if(verbose) {
    cat("Done\n")
  }
  
  return(partners)
}

# Generate Markets ####
#Re-load data:
cph_all <- read_parquet("02_Data/02_Edit/cph_all.parquet")
cpw_all <- read_parquet("02_Data/02_Edit/cpw_all.parquet")
au_s3_fin_allgroups <- read_parquet("02_Data/02_Edit/au_s3_fin_allgroups.parquet")

#reduce to absolutely necessary variables:
au_s3_fin_allgroups <- au_s3_fin_allgroups[, c("idh", "cooph", "ageh", "eduh", "generationh", "idw", "coopw", "agew", "eduw", "generationw", "unionsample", "um")]
#reduce even further: 
au_s3_fin_allgroups <- au_s3_fin_allgroups[, c("idh", "cooph", "ageh", "idw", "coopw", "agew", "unionsample", "um")]
cph_all <- cph_all[, c("idh", "cooph", "ageh", "um")]
cpw_all <- cpw_all[, c("idw", "coopw", "agew", "um")]

cph_all <- as.data.frame(cph_all)
cpw_all <- as.data.frame(cpw_all)
au_s3_fin_allgroups <- as.data.frame(au_s3_fin_allgroups)

nonmus_inclirnbos <- c(nonmuslimimmiggroups, "BosniaHerzegovina_BosniaHerzegovina", "Iran_Iran")

au_s3_fin_mus <- au_s3_fin_allgroups %>%
  filter(cooph %in% muslimgroups80 & unionsample %in% c("h_x") |
           coopw %in% muslimgroups80 & unionsample %in% c("x_w") |
           cooph %in% muslimgroups80 & coopw %in% muslimgroups80 & unionsample %in% c("h_w"))

#Sort origin groups by religious heritage:
relher_mus_liberal <- c("Afghanistan_Afghanistan", "Turkey_Turkey", "Morocco_Morocco", "Iraq_Iraq", "Pakistan_Pakistan", "Somalia_Somalia", "Iran_Iran", "BosniaHerzegovina_BosniaHerzegovina")
relher_mus_strict <- c("Afghanistan_Afghanistan", "Turkey_Turkey", "Morocco_Morocco", "Iraq_Iraq", "Pakistan_Pakistan", "Somalia_Somalia")
relher_sapi <- c("Afghanistan_Afghanistan", "Iraq_Iraq", "Pakistan_Pakistan", "Somalia_Somalia")
relher_nonmus_liberal <- c("Belgium_Belgium", "CapVerde_CapVerde", "China_China", "DutchAntilles_DutchAntilles", "Germany_Germany", "Hongkong_Hongkong", "Indonesia_Indonesia",
                           "Netherlands_Netherlands", "Poland_Poland", "Spain_Spain", "Suriname_Suriname", "UnitedKingdom_UnitedKingdom", "Vietnam_Vietnam")
relher_nonmusimmig_liberal <- c("Belgium_Belgium", "CapVerde_CapVerde", "China_China", "DutchAntilles_DutchAntilles", "Germany_Germany", "Hongkong_Hongkong", "Indonesia_Indonesia",
                            "Poland_Poland", "Spain_Spain", "Suriname_Suriname", "UnitedKingdom_UnitedKingdom", "Vietnam_Vietnam")
relher_nonmus_strict <- c("Belgium_Belgium", "CapVerde_CapVerde", "China_China", "DutchAntilles_DutchAntilles", "Germany_Germany", "Hongkong_Hongkong", "Indonesia_Indonesia",
                           "Netherlands_Netherlands", "Poland_Poland", "Spain_Spain", "Suriname_Suriname", "UnitedKingdom_UnitedKingdom", "Vietnam_Vietnam", "Iran_Iran", "BosniaHerzegovina_BosniaHerzegovina")
relher_nonmusimmig_strict <- c("Belgium_Belgium", "CapVerde_CapVerde", "China_China", "DutchAntilles_DutchAntilles", "Germany_Germany", "Hongkong_Hongkong", "Indonesia_Indonesia",
                                "Poland_Poland", "Spain_Spain", "Suriname_Suriname", "UnitedKingdom_UnitedKingdom", "Vietnam_Vietnam", "Iran_Iran", "BosniaHerzegovina_BosniaHerzegovina")
## Generate partnership market files for all origin groups with 50 fake partners and 5 iterations ####
nfakes <- 50

#Market dataset 1:
set.seed(4927)
df <- generateCouples_generalnew(nfakes, actual = au_s3_fin_allgroups, men = cph_all, women = cpw_all, geo="um", verbose=FALSE)
df$rexogsym <- fakeunion::createExogamyTerms(df$cooph, df$coopw, symmetric = TRUE)
df <- df %>%  
           mutate(rexogsym = as.character(rexogsym),
           rexogsym = as.factor(rexogsym),
           rexogsym = fct_relevel(rexogsym, "Endog"),
           agedif = ageh-agew,
           agedifsq = (ageh-agew)^2)
write_dta(df, path = "02_Data/02_Edit/markets/markets_allgroups_50/markets_all_50_01.dta")
rm(df)

#Market dataset 2:
set.seed(2980)
df <- generateCouples_generalnew(nfakes, actual = au_s3_fin_allgroups, men = cph_all, women = cpw_all, geo="um", verbose=FALSE)
df$rexogsym <- fakeunion::createExogamyTerms(df$cooph, df$coopw, symmetric = TRUE)
df <- df %>% 
  mutate(rexogsym = as.character(rexogsym),
         rexogsym = as.factor(rexogsym),
         rexogsym = fct_relevel(rexogsym, "Endog"),
         agedif = ageh-agew,
         agedifsq = (ageh-agew)^2)
write_dta(df, path = "02_Data/02_Edit/markets/markets_allgroups_50/markets_all_50_02.dta")
rm(df)

#Market dataset 3:
set.seed(8712)
df <- generateCouples_generalnew(nfakes, actual = au_s3_fin_allgroups, men = cph_all, women = cpw_all, geo="um", verbose=FALSE)
df$rexogsym <- fakeunion::createExogamyTerms(df$cooph, df$coopw, symmetric = TRUE)
df <- df %>%  
  mutate(rexogsym = as.character(rexogsym),
         rexogsym = as.factor(rexogsym),
         rexogsym = fct_relevel(rexogsym, "Endog"),
         agedif = ageh-agew,
         agedifsq = (ageh-agew)^2)
write_dta(df, path = "02_Data/02_Edit/markets/markets_allgroups_50/markets_all_50_03.dta")
rm(df)

#Market dataset 4:
set.seed(1812)
df <- generateCouples_generalnew(nfakes, actual = au_s3_fin_allgroups, men = cph_all, women = cpw_all, geo="um", verbose=FALSE)
df$rexogsym <- fakeunion::createExogamyTerms(df$cooph, df$coopw, symmetric = TRUE)
df <- df %>%  
  mutate(rexogsym = as.character(rexogsym),
         rexogsym = as.factor(rexogsym),
         rexogsym = fct_relevel(rexogsym, "Endog"),
         agedif = ageh-agew,
         agedifsq = (ageh-agew)^2)
write_dta(df, path = "02_Data/02_Edit/markets/markets_allgroups_50/markets_all_50_04.dta")
rm(df)

#Market dataset 5:
set.seed(9624)
df <- generateCouples_generalnew(nfakes, actual = au_s3_fin_allgroups, men = cph_all, women = cpw_all, geo="um", verbose=FALSE)
df$rexogsym <- fakeunion::createExogamyTerms(df$cooph, df$coopw, symmetric = TRUE)
df <- df %>% 
  mutate(rexogsym = as.character(rexogsym),
         rexogsym = as.factor(rexogsym),
         rexogsym = fct_relevel(rexogsym, "Endog"),
         agedif = ageh-agew,
         agedifsq = (ageh-agew)^2)
write_dta(df, path = "02_Data/02_Edit/markets/markets_allgroups_50/markets_all_50_05.dta")
rm(df)

set.seed(seednr) #get back to original seed for the rest of the script.


## Generate partnership market files for mus origin groups with 50 fake partners and 5 iterations ####

nfakes <- 50

sapi_groups <- c("Somalia_Somalia", "Afghanistan_Afghanistan", "Pakistan_Pakistan", "Iraq_Iraq")
#Market dataset 1:
set.seed(4927)
df <- generateCouples_generalnew(nfakes, actual = au_s3_fin_mus, men = cph_all, women = cpw_all, geo="um", verbose=FALSE)
df$rexogsym <- fakeunion::createExogamyTerms(df$cooph, df$coopw, symmetric = TRUE)
df <- df %>%  
  mutate(rexogsym = as.character(rexogsym),
         rexogsym = as.factor(rexogsym),
         rexogsym = fct_relevel(rexogsym, "Endog"),
         agedif = ageh-agew,
         agedifsq = (ageh-agew)^2,
         uniontype_10cat = case_when(cooph==coopw & cooph=="Turkey_Turkey" ~ "Endog_Tur",
                                     cooph==coopw & cooph=="Morocco_Morocco" ~ "Endog_Mor",
                                     cooph==coopw & cooph %in% sapi_groups ~ "Endog_Sapi",
                                    cooph=="Turkey_Turkey" & coopw=="Morocco_Morocco" ~ "Exog_TurMor",
                                    cooph=="Morocco_Morocco" & coopw=="Turkey_Turkey" ~ "Exog_TurMor",
                                    cooph %in% sapi_groups & coopw=="Turkey_Turkey" ~ "Exog_TurSapi",
                                    cooph=="Turkey_Turkey" & coopw %in% sapi_groups ~ "Exog_TurSapi",
                                    cooph %in% sapi_groups & coopw=="Morocco_Morocco" ~ "Exog_MorSapi",
                                    cooph=="Morocco_Morocco" & coopw %in% sapi_groups ~ "Exog_MorSapi",
                                    cooph %in% sapi_groups & coopw %in% sapi_groups & cooph!=coopw ~ "Exog_SapiSapi",
                                    cooph=="Turkey_Turkey" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_TurOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Turkey_Turkey" ~ "Exog_TurOth",
                                    cooph=="Morocco_Morocco" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_MorOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Morocco_Morocco" ~ "Exog_MorOth",
                                    cooph %in% muslimgroups80 & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_SapiOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw %in% muslimgroups80 ~ "Exog_SapiOth"),
         uniontype_10cat_tur = fct_relevel(uniontype_10cat, "Endog_Tur"),
         uniontype_10cat_mor = fct_relevel(uniontype_10cat, "Endog_Mor"),
         uniontype_10cat_sapi = fct_relevel(uniontype_10cat, "Endog_Sapi"),
         uniontype_8cat = case_when(cooph==coopw & cooph %in% muslimgroups80 ~ "Endog",
                                    cooph=="Turkey_Turkey" & coopw=="Morocco_Morocco" ~ "Exog_TurMor",
                                    cooph=="Morocco_Morocco" & coopw=="Turkey_Turkey" ~ "Exog_TurMor",
                                    cooph %in% sapi_groups & coopw=="Turkey_Turkey" ~ "Exog_TurSapi",
                                    cooph=="Turkey_Turkey" & coopw %in% sapi_groups ~ "Exog_TurSapi",
                                    cooph %in% sapi_groups & coopw=="Morocco_Morocco" ~ "Exog_MorSapi",
                                    cooph=="Morocco_Morocco" & coopw %in% sapi_groups ~ "Exog_MorSapi",
                                    cooph %in% sapi_groups & coopw %in% sapi_groups & cooph!=coopw ~ "Exog_SapiSapi",
                                    cooph=="Turkey_Turkey" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_TurOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Turkey_Turkey" ~ "Exog_TurOth",
                                    cooph=="Morocco_Morocco" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_MorOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Morocco_Morocco" ~ "Exog_MorOth",
                                    cooph %in% muslimgroups80 & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_SapiOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw %in% muslimgroups80 ~ "Exog_SapiOth"), 
         uniontype_8cat = fct_relevel(uniontype_8cat, "Endog"),
         yearvar_f = case_when(um %in% c("NL1999", "NL2000", "NL2001", "NL2002", "NL2003") ~ 1,
                               um %in% c("NL2004", "NL2005", "NL2006", "NL2007", "NL2008") ~ 2,
                               um %in% c("NL2009", "NL2010", "NL2011", "NL2012", "NL2013") ~ 3,
                               um %in% c("NL2014", "NL2015", "NL2016", "NL2017", "NL2018") ~ 4,
                               um %in% c("NL2019", "NL2020", "NL2021", "NL2022", "NL2023") ~ 5))
write_dta(df, path = "02_Data/02_Edit/markets/markets_allgroups_50/markets_mus_50_01.dta")
rm(df)

#Market dataset 2:
set.seed(2980)
df <- generateCouples_generalnew(nfakes, actual = au_s3_fin_mus, men = cph_all, women = cpw_all, geo="um", verbose=FALSE)
df$rexogsym <- fakeunion::createExogamyTerms(df$cooph, df$coopw, symmetric = TRUE)
df <- df %>%  
  mutate(rexogsym = as.character(rexogsym),
         rexogsym = as.factor(rexogsym),
         rexogsym = fct_relevel(rexogsym, "Endog"),
         agedif = ageh-agew,
         agedifsq = (ageh-agew)^2,
         uniontype_10cat = case_when(cooph==coopw & cooph=="Turkey_Turkey" ~ "Endog_Tur",
                                     cooph==coopw & cooph=="Morocco_Morocco" ~ "Endog_Mor",
                                     cooph==coopw & cooph %in% sapi_groups ~ "Endog_Sapi",
                                     cooph=="Turkey_Turkey" & coopw=="Morocco_Morocco" ~ "Exog_TurMor",
                                     cooph=="Morocco_Morocco" & coopw=="Turkey_Turkey" ~ "Exog_TurMor",
                                     cooph %in% sapi_groups & coopw=="Turkey_Turkey" ~ "Exog_TurSapi",
                                     cooph=="Turkey_Turkey" & coopw %in% sapi_groups ~ "Exog_TurSapi",
                                     cooph %in% sapi_groups & coopw=="Morocco_Morocco" ~ "Exog_MorSapi",
                                     cooph=="Morocco_Morocco" & coopw %in% sapi_groups ~ "Exog_MorSapi",
                                     cooph %in% sapi_groups & coopw %in% sapi_groups & cooph!=coopw ~ "Exog_SapiSapi",
                                     cooph=="Turkey_Turkey" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_TurOth",
                                     (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Turkey_Turkey" ~ "Exog_TurOth",
                                     cooph=="Morocco_Morocco" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_MorOth",
                                     (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Morocco_Morocco" ~ "Exog_MorOth",
                                     cooph %in% muslimgroups80 & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_SapiOth",
                                     (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw %in% muslimgroups80 ~ "Exog_SapiOth"),
         uniontype_10cat_tur = fct_relevel(uniontype_10cat, "Endog_Tur"),
         uniontype_10cat_mor = fct_relevel(uniontype_10cat, "Endog_Mor"),
         uniontype_10cat_sapi = fct_relevel(uniontype_10cat, "Endog_Sapi"),
         uniontype_8cat = case_when(cooph==coopw & cooph %in% muslimgroups80 ~ "Endog",
                                    cooph=="Turkey_Turkey" & coopw=="Morocco_Morocco" ~ "Exog_TurMor",
                                    cooph=="Morocco_Morocco" & coopw=="Turkey_Turkey" ~ "Exog_TurMor",
                                    cooph %in% sapi_groups & coopw=="Turkey_Turkey" ~ "Exog_TurSapi",
                                    cooph=="Turkey_Turkey" & coopw %in% sapi_groups ~ "Exog_TurSapi",
                                    cooph %in% sapi_groups & coopw=="Morocco_Morocco" ~ "Exog_MorSapi",
                                    cooph=="Morocco_Morocco" & coopw %in% sapi_groups ~ "Exog_MorSapi",
                                    cooph %in% sapi_groups & coopw %in% sapi_groups & cooph!=coopw ~ "Exog_SapiSapi",
                                    cooph=="Turkey_Turkey" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_TurOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Turkey_Turkey" ~ "Exog_TurOth",
                                    cooph=="Morocco_Morocco" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_MorOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Morocco_Morocco" ~ "Exog_MorOth",
                                    cooph %in% muslimgroups80 & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_SapiOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw %in% muslimgroups80 ~ "Exog_SapiOth"), 
         uniontype_8cat = fct_relevel(uniontype_8cat, "Endog"),
         yearvar_f = case_when(um %in% c("NL1999", "NL2000", "NL2001", "NL2002", "NL2003") ~ 1,
                               um %in% c("NL2004", "NL2005", "NL2006", "NL2007", "NL2008") ~ 2,
                               um %in% c("NL2009", "NL2010", "NL2011", "NL2012", "NL2013") ~ 3,
                               um %in% c("NL2014", "NL2015", "NL2016", "NL2017", "NL2018") ~ 4,
                               um %in% c("NL2019", "NL2020", "NL2021", "NL2022", "NL2023") ~ 5))
write_dta(df, path = "02_Data/02_Edit/markets/markets_allgroups_50/markets_mus_50_02.dta")
rm(df)

#Market dataset 3:
set.seed(8712)
df <- generateCouples_generalnew(nfakes, actual = au_s3_fin_mus, men = cph_all, women = cpw_all, geo="um", verbose=FALSE)
df$rexogsym <- fakeunion::createExogamyTerms(df$cooph, df$coopw, symmetric = TRUE)
df <- df %>%  
  mutate(rexogsym = as.character(rexogsym),
         rexogsym = as.factor(rexogsym),
         rexogsym = fct_relevel(rexogsym, "Endog"),
         agedif = ageh-agew,
         agedifsq = (ageh-agew)^2,
         uniontype_10cat = case_when(cooph==coopw & cooph=="Turkey_Turkey" ~ "Endog_Tur",
                                     cooph==coopw & cooph=="Morocco_Morocco" ~ "Endog_Mor",
                                     cooph==coopw & cooph %in% sapi_groups ~ "Endog_Sapi",
                                     cooph=="Turkey_Turkey" & coopw=="Morocco_Morocco" ~ "Exog_TurMor",
                                     cooph=="Morocco_Morocco" & coopw=="Turkey_Turkey" ~ "Exog_TurMor",
                                     cooph %in% sapi_groups & coopw=="Turkey_Turkey" ~ "Exog_TurSapi",
                                     cooph=="Turkey_Turkey" & coopw %in% sapi_groups ~ "Exog_TurSapi",
                                     cooph %in% sapi_groups & coopw=="Morocco_Morocco" ~ "Exog_MorSapi",
                                     cooph=="Morocco_Morocco" & coopw %in% sapi_groups ~ "Exog_MorSapi",
                                     cooph %in% sapi_groups & coopw %in% sapi_groups & cooph!=coopw ~ "Exog_SapiSapi",
                                     cooph=="Turkey_Turkey" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_TurOth",
                                     (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Turkey_Turkey" ~ "Exog_TurOth",
                                     cooph=="Morocco_Morocco" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_MorOth",
                                     (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Morocco_Morocco" ~ "Exog_MorOth",
                                     cooph %in% muslimgroups80 & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_SapiOth",
                                     (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw %in% muslimgroups80 ~ "Exog_SapiOth"),
         uniontype_10cat_tur = fct_relevel(uniontype_10cat, "Endog_Tur"),
         uniontype_10cat_mor = fct_relevel(uniontype_10cat, "Endog_Mor"),
         uniontype_10cat_sapi = fct_relevel(uniontype_10cat, "Endog_Sapi"),
         uniontype_8cat = case_when(cooph==coopw & cooph %in% muslimgroups80 ~ "Endog",
                                    cooph=="Turkey_Turkey" & coopw=="Morocco_Morocco" ~ "Exog_TurMor",
                                    cooph=="Morocco_Morocco" & coopw=="Turkey_Turkey" ~ "Exog_TurMor",
                                    cooph %in% sapi_groups & coopw=="Turkey_Turkey" ~ "Exog_TurSapi",
                                    cooph=="Turkey_Turkey" & coopw %in% sapi_groups ~ "Exog_TurSapi",
                                    cooph %in% sapi_groups & coopw=="Morocco_Morocco" ~ "Exog_MorSapi",
                                    cooph=="Morocco_Morocco" & coopw %in% sapi_groups ~ "Exog_MorSapi",
                                    cooph %in% sapi_groups & coopw %in% sapi_groups & cooph!=coopw ~ "Exog_SapiSapi",
                                    cooph=="Turkey_Turkey" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_TurOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Turkey_Turkey" ~ "Exog_TurOth",
                                    cooph=="Morocco_Morocco" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_MorOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Morocco_Morocco" ~ "Exog_MorOth",
                                    cooph %in% muslimgroups80 & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_SapiOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw %in% muslimgroups80 ~ "Exog_SapiOth"), 
         uniontype_8cat = fct_relevel(uniontype_8cat, "Endog"),
         yearvar_f = case_when(um %in% c("NL1999", "NL2000", "NL2001", "NL2002", "NL2003") ~ 1,
                               um %in% c("NL2004", "NL2005", "NL2006", "NL2007", "NL2008") ~ 2,
                               um %in% c("NL2009", "NL2010", "NL2011", "NL2012", "NL2013") ~ 3,
                               um %in% c("NL2014", "NL2015", "NL2016", "NL2017", "NL2018") ~ 4,
                               um %in% c("NL2019", "NL2020", "NL2021", "NL2022", "NL2023") ~ 5))
write_dta(df, path = "02_Data/02_Edit/markets/markets_allgroups_50/markets_mus_50_03.dta")
rm(df)

#Market dataset 4:
set.seed(1812)
df <- generateCouples_generalnew(nfakes, actual = au_s3_fin_mus, men = cph_all, women = cpw_all, geo="um", verbose=FALSE)
df$rexogsym <- fakeunion::createExogamyTerms(df$cooph, df$coopw, symmetric = TRUE)
df <- df %>%  
  mutate(rexogsym = as.character(rexogsym),
         rexogsym = as.factor(rexogsym),
         rexogsym = fct_relevel(rexogsym, "Endog"),
         agedif = ageh-agew,
         agedifsq = (ageh-agew)^2,
         uniontype_10cat = case_when(cooph==coopw & cooph=="Turkey_Turkey" ~ "Endog_Tur",
                                     cooph==coopw & cooph=="Morocco_Morocco" ~ "Endog_Mor",
                                     cooph==coopw & cooph %in% sapi_groups ~ "Endog_Sapi",
                                     cooph=="Turkey_Turkey" & coopw=="Morocco_Morocco" ~ "Exog_TurMor",
                                     cooph=="Morocco_Morocco" & coopw=="Turkey_Turkey" ~ "Exog_TurMor",
                                     cooph %in% sapi_groups & coopw=="Turkey_Turkey" ~ "Exog_TurSapi",
                                     cooph=="Turkey_Turkey" & coopw %in% sapi_groups ~ "Exog_TurSapi",
                                     cooph %in% sapi_groups & coopw=="Morocco_Morocco" ~ "Exog_MorSapi",
                                     cooph=="Morocco_Morocco" & coopw %in% sapi_groups ~ "Exog_MorSapi",
                                     cooph %in% sapi_groups & coopw %in% sapi_groups & cooph!=coopw ~ "Exog_SapiSapi",
                                     cooph=="Turkey_Turkey" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_TurOth",
                                     (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Turkey_Turkey" ~ "Exog_TurOth",
                                     cooph=="Morocco_Morocco" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_MorOth",
                                     (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Morocco_Morocco" ~ "Exog_MorOth",
                                     cooph %in% muslimgroups80 & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_SapiOth",
                                     (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw %in% muslimgroups80 ~ "Exog_SapiOth"),
         uniontype_10cat_tur = fct_relevel(uniontype_10cat, "Endog_Tur"),
         uniontype_10cat_mor = fct_relevel(uniontype_10cat, "Endog_Mor"),
         uniontype_10cat_sapi = fct_relevel(uniontype_10cat, "Endog_Sapi"),
         uniontype_8cat = case_when(cooph==coopw & cooph %in% muslimgroups80 ~ "Endog",
                                    cooph=="Turkey_Turkey" & coopw=="Morocco_Morocco" ~ "Exog_TurMor",
                                    cooph=="Morocco_Morocco" & coopw=="Turkey_Turkey" ~ "Exog_TurMor",
                                    cooph %in% sapi_groups & coopw=="Turkey_Turkey" ~ "Exog_TurSapi",
                                    cooph=="Turkey_Turkey" & coopw %in% sapi_groups ~ "Exog_TurSapi",
                                    cooph %in% sapi_groups & coopw=="Morocco_Morocco" ~ "Exog_MorSapi",
                                    cooph=="Morocco_Morocco" & coopw %in% sapi_groups ~ "Exog_MorSapi",
                                    cooph %in% sapi_groups & coopw %in% sapi_groups & cooph!=coopw ~ "Exog_SapiSapi",
                                    cooph=="Turkey_Turkey" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_TurOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Turkey_Turkey" ~ "Exog_TurOth",
                                    cooph=="Morocco_Morocco" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_MorOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Morocco_Morocco" ~ "Exog_MorOth",
                                    cooph %in% muslimgroups80 & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_SapiOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw %in% muslimgroups80 ~ "Exog_SapiOth"), 
         uniontype_8cat = fct_relevel(uniontype_8cat, "Endog"),
         yearvar_f = case_when(um %in% c("NL1999", "NL2000", "NL2001", "NL2002", "NL2003") ~ 1,
                               um %in% c("NL2004", "NL2005", "NL2006", "NL2007", "NL2008") ~ 2,
                               um %in% c("NL2009", "NL2010", "NL2011", "NL2012", "NL2013") ~ 3,
                               um %in% c("NL2014", "NL2015", "NL2016", "NL2017", "NL2018") ~ 4,
                               um %in% c("NL2019", "NL2020", "NL2021", "NL2022", "NL2023") ~ 5))
write_dta(df, path = "02_Data/02_Edit/markets/markets_allgroups_50/markets_mus_50_04.dta")
rm(df)

#Market dataset 5:
set.seed(9624)
df <- generateCouples_generalnew(nfakes, actual = au_s3_fin_mus, men = cph_all, women = cpw_all, geo="um", verbose=FALSE)
df$rexogsym <- fakeunion::createExogamyTerms(df$cooph, df$coopw, symmetric = TRUE)
df <- df %>%  
  mutate(rexogsym = as.character(rexogsym),
         rexogsym = as.factor(rexogsym),
         rexogsym = fct_relevel(rexogsym, "Endog"),
         agedif = ageh-agew,
         agedifsq = (ageh-agew)^2,
         uniontype_10cat = case_when(cooph==coopw & cooph=="Turkey_Turkey" ~ "Endog_Tur",
                                     cooph==coopw & cooph=="Morocco_Morocco" ~ "Endog_Mor",
                                     cooph==coopw & cooph %in% sapi_groups ~ "Endog_Sapi",
                                     cooph=="Turkey_Turkey" & coopw=="Morocco_Morocco" ~ "Exog_TurMor",
                                     cooph=="Morocco_Morocco" & coopw=="Turkey_Turkey" ~ "Exog_TurMor",
                                     cooph %in% sapi_groups & coopw=="Turkey_Turkey" ~ "Exog_TurSapi",
                                     cooph=="Turkey_Turkey" & coopw %in% sapi_groups ~ "Exog_TurSapi",
                                     cooph %in% sapi_groups & coopw=="Morocco_Morocco" ~ "Exog_MorSapi",
                                     cooph=="Morocco_Morocco" & coopw %in% sapi_groups ~ "Exog_MorSapi",
                                     cooph %in% sapi_groups & coopw %in% sapi_groups & cooph!=coopw ~ "Exog_SapiSapi",
                                     cooph=="Turkey_Turkey" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_TurOth",
                                     (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Turkey_Turkey" ~ "Exog_TurOth",
                                     cooph=="Morocco_Morocco" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_MorOth",
                                     (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Morocco_Morocco" ~ "Exog_MorOth",
                                     cooph %in% muslimgroups80 & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_SapiOth",
                                     (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw %in% muslimgroups80 ~ "Exog_SapiOth"),
         uniontype_10cat_tur = fct_relevel(uniontype_10cat, "Endog_Tur"),
         uniontype_10cat_mor = fct_relevel(uniontype_10cat, "Endog_Mor"),
         uniontype_10cat_sapi = fct_relevel(uniontype_10cat, "Endog_Sapi"),
         uniontype_8cat = case_when(cooph==coopw & cooph %in% muslimgroups80 ~ "Endog",
                                    cooph=="Turkey_Turkey" & coopw=="Morocco_Morocco" ~ "Exog_TurMor",
                                    cooph=="Morocco_Morocco" & coopw=="Turkey_Turkey" ~ "Exog_TurMor",
                                    cooph %in% sapi_groups & coopw=="Turkey_Turkey" ~ "Exog_TurSapi",
                                    cooph=="Turkey_Turkey" & coopw %in% sapi_groups ~ "Exog_TurSapi",
                                    cooph %in% sapi_groups & coopw=="Morocco_Morocco" ~ "Exog_MorSapi",
                                    cooph=="Morocco_Morocco" & coopw %in% sapi_groups ~ "Exog_MorSapi",
                                    cooph %in% sapi_groups & coopw %in% sapi_groups & cooph!=coopw ~ "Exog_SapiSapi",
                                    cooph=="Turkey_Turkey" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_TurOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Turkey_Turkey" ~ "Exog_TurOth",
                                    cooph=="Morocco_Morocco" & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_MorOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw=="Morocco_Morocco" ~ "Exog_MorOth",
                                    cooph %in% muslimgroups80 & (coopw %in% nonmus_inclirnbos | coopw=="Netherlands_Netherlands") ~ "Exog_SapiOth",
                                    (cooph %in% nonmus_inclirnbos | cooph=="Netherlands_Netherlands") & coopw %in% muslimgroups80 ~ "Exog_SapiOth"), 
         uniontype_8cat = fct_relevel(uniontype_8cat, "Endog"),
         yearvar_f = case_when(um %in% c("NL1999", "NL2000", "NL2001", "NL2002", "NL2003") ~ 1,
                               um %in% c("NL2004", "NL2005", "NL2006", "NL2007", "NL2008") ~ 2,
                               um %in% c("NL2009", "NL2010", "NL2011", "NL2012", "NL2013") ~ 3,
                               um %in% c("NL2014", "NL2015", "NL2016", "NL2017", "NL2018") ~ 4,
                               um %in% c("NL2019", "NL2020", "NL2021", "NL2022", "NL2023") ~ 5))
write_dta(df, path = "02_Data/02_Edit/markets/markets_allgroups_50/markets_mus_50_05.dta")
rm(df)

set.seed(seednr) #get back to original seed for the rest of the script.



# Now, run conditional logit models in Stata, which runs the clogit models faster than R in the secure environment of CBS. 
