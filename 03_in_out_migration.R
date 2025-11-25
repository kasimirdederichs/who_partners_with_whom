#This scripts creates 2 files we can merge to the gbapersoontab:
#1) an overview for everybody who migrated at some point whether they were a resident of the Netherlands in a given year (between 2013 and 2021 as of now)
#2) an overview for everybody who immigrated: the date at which they immigrated.
library(TraMineR)
library(data.table)
library(dplyr)
library(parallel)
library(arrow)
library(matrixStats) 

#read in datafile about all immigrations and emigrations:
gbamigratiebus <- fread("H:/Romantic_Unions_Base/Data/Raw_csv_files/GBAMIGRATIE2021BUSV1.csv")

# Part 1:Add information on people who enter and leave the Netherlands ####

oost <- gbamigratiebus %>% 
  mutate(intonl = case_when(gbamigratietype==1 | gbamigratietype==2 ~ "in_nl",
                            gbamigratietype==3 | gbamigratietype==4 ~ "out_nl"),
         aanvangmigratiedatum = as.integer(substr(as.character(aanvangmigratiedatum), 1, 4)),
         aanvangmigratiedatum = aanvangmigratiedatum + 1, #Add +1 because I take January first of each year as day of interest, meaning that all spells that begun on all other days have not started in that year yet. 
         aanvangmigratiedatum = case_when(aanvangmigratiedatum<1998 ~ 1997, aanvangmigratiedatum>=1998 ~ aanvangmigratiedatum), #truncate start dates of spells to 1997 (i.e., everything that happens before our observation window)
         aanvangmigratiedatum = as.integer(aanvangmigratiedatum),
         eindemigratiedatum = as.integer(substr(as.character(eindemigratiedatum), 1, 4)),
         eindemigratiedatum = eindemigratiedatum + 1,
         eindemigratiedatum = case_when(eindemigratiedatum==2051 ~ 2023, eindemigratiedatum<1998 ~ 1998, eindemigratiedatum>=1998 & eindemigratiedatum<2023 ~ eindemigratiedatum),
         eindemigratiedatum = as.integer(eindemigratiedatum)) %>%
  select(c("rinpersoon", "aanvangmigratiedatum", "eindemigratiedatum", "intonl"))

oost <- oost %>% filter(!is.na(aanvangmigratiedatum) & !is.na(eindemigratiedatum)) #keep only cases for which we have full information

#get the longest duration in the Netherlands for each individual:
innldur <- oost %>%
  mutate(innl_duration = case_when(intonl== "in_nl" ~ eindemigratiedatum - aanvangmigratiedatum,
                                   intonl== "out_nl" ~ NA_integer_)) %>%
  group_by(rinpersoon) %>%
  arrange(desc(innl_duration)) %>%
  mutate(longestinnl = ifelse(row_number()==1, 1, 0)) %>%
  filter(longestinnl == 1)

innldur <- merge(innldur, charpers, by = "rinpersoon", all.x=T, all.y=F)
innldur <- innldur %>% select(c("rinpersoon", "innl_duration"))

write_parquet(innldur, "H:/Romantic_Unions_Base/Data/In_out_migration/innldur.parquet")


oostinmig <- oost %>% filter(intonl == "in_nl")
hist(oostinmig$migduration)

#Add one spell per individual that indicates their status before they first appeared in migration dataset
oost_newrows <- oost %>%
  group_by(rinpersoon) %>%
  summarize(aanvangmigratiedatum = NA_integer_, eindemigratiedatum = NA_integer_, intonl = NA_character_) %>%
  ungroup()

oost <- rbind(oost, oost_newrows) 
rm(oost_newrows)
oost <- oost %>%
  arrange(rinpersoon, !is.na(aanvangmigratiedatum), aanvangmigratiedatum, is.na(eindemigratiedatum), eindemigratiedatum)

setkey(oost, rinpersoon)
oost[, spellid := seq_len(.N), by = rinpersoon] #create counter within each group
oost[, aanvangmigratiedatum := ifelse(spellid==1, 1997, aanvangmigratiedatum)] #set start date for additional spell to 1997
oost[, auxvar := ifelse(spellid==1, lead(intonl), "orig")] #auxillary variable that takes the value of status in upcoming spell
oost$status <- "orig" #create status variable based on intonl for spells 2-n, for first spell inverse of second spell.
oost$status[oost$auxvar=="in_nl"] <- "out_nl"
oost$status[oost$auxvar=="out_nl"] <- "in_nl"
oost$status[oost$spellid>1 & oost$intonl=="out_nl"] <- "out_nl"
oost$status[oost$spellid>1 & oost$intonl=="in_nl"] <- "in_nl"
oost[, eindemigratiedatum := ifelse(spellid!=1, eindemigratiedatum, lead(aanvangmigratiedatum))] #get the end of the first spell based on the beginning of the second spell
oost$aanvangmigratiedatum <- as.integer(oost$aanvangmigratiedatum)
oost$eindemigratiedatum <- as.integer(oost$eindemigratiedatum)
oost <- oost[eindemigratiedatum!=aanvangmigratiedatum, ] #drop spells that started and ended in the same year.
oost <- oost[, c("rinpersoon", "aanvangmigratiedatum", "eindemigratiedatum", "status")]

#Use TraMineR package to transform spell data into STS format (This takes quite some time)
probs <- seq(0.001, 1, 0.001)
percentiles <- quantile(oost$rinpersoon, probs = probs)

#This lapply call splits the spell data into 1000 sections and then transforms each section into spell format and stores each as an element of a list.
oost.sps <- mclapply(1:length(percentiles), function(percentilenr) {
  if(percentilenr==1){
    chunk.spell <- oost[rinpersoon<percentiles[percentilenr]]
  }
  else{
    chunk.spell <- oost[rinpersoon>=percentiles[percentilenr-1] & rinpersoon<percentiles[percentilenr]]
  }
  chunk.sps <- seqformat(data = chunk.spell, 1:4, id = "rinpersoon", from = "SPELL", to = "STS", 
                         begin = "aanvangmigratiedatum", end = "eindemigratiedatum", status = "status", tmin = 1997, tmax = 2023, limit = 2024, process = F)
  chunk.sps[is.na(chunk.sps)] <- "out_nl" #replace all missings with "out_nl" because people seem not to have been registered during these times. 
  chunk.sps$rinpersoon <- row.names(chunk.sps)
  return(chunk.sps)
})
oost.sps <- do.call(rbind, oost.sps) # turn list of dataframes that comes from the mclapply command into a single dataframe. 
names(oost.sps) <- c("innl_1997", "innl_1998", "innl_1999", "innl_2000", "innl_2001", "innl_2002", "innl_2003", "innl_2004", "innl_2005", 
                       "innl_2006", "innl_2007", "innl_2008", "innl_2009", "innl_2010", "innl_2011", "innl_2012", "innl_2013", "innl_2014", "innl_2015", 
                       "innl_2016", "innl_2017", "innl_2018", "innl_2019", "innl_2020", "innl_2021", "innl_2022", "innl_2023", "rinpersoon")

#Now store one file for each year:
innl_vars <- paste0("innl_", c(1999:2021)) #store vector of variable names 1999-2021
innl_storelocations <- paste0("H:/Romantic_Unions_Base/Data/In_out_migration/innl_files/", innl_vars, ".parquet") #and vector of designated file names. 

for(i in 1:min(length(innl_vars), length(innl_storelocations))){ #Then loop over the relevant combinations of these two vectors (first element of each vector, second element of each vector, ...)
  write_parquet(oost.sps[, c("rinpersoon", innl_vars[i])], innl_storelocations[i])
  }

write_parquet(oost.sps, "H:/Romantic_Unions_Base/Data/In_out_migration/innl_sps_all.parquet")
oost.sps <- read_parquet("H:/Romantic_Unions_Base/Data/In_out_migration/innl_sps_all.parquet")

#count the number of years in which a person was residing in the Netherlands
oost.sps$nrinnl <- apply(oost.sps, 1, function(row) sum(grepl("in_nl", row)))

#Now, create a file that that specifies for each individual for each year whether they had at that point already been in the Netherlands before (befinnl) 
woost.sps <- oost.sps %>% 
  mutate_at(vars(starts_with("innl")), ~case_when(.=="in_nl"~2, .=="out_nl"~1)) #the max-value will then just indicate whether someone has ever been registered in NL before. 

befinnl_vars <- paste0("befinnl_", c(1999:2021))
befinnl_storelocations <- paste0("H:/Romantic_Unions_Base/Data/In_out_migration/befinnl_files/", befinnl_vars, ".parquet") #and vector of designated file names. 
lastyear <- c(2:24) #This vector indicates which column is the last relevant one for each year, i.e., always the preceeding column. 

for(i in 1:min(length(befinnl_vars), length(lastyear), length(befinnl_storelocations))){ #Then loop over the relevant combinations of these three vectors (first element of each vector, second element of each vector, ...)
  woost.sps[, befinnl_vars[i]] <- rowMaxs(as.matrix(woost.sps[, 1:lastyear[i]]))
  woost.sps$rinpersoon <- as.integer(woost.sps$rinpersoon)
  write_parquet(woost.sps[, c("rinpersoon", befinnl_vars[i])], befinnl_storelocations[i])
} #The resulting files show 2 if the person has been in NL before, and 1 if they have not been in NL before the year of interest. 

# Part 2: extract date of first immigration to determine 1.5 generation. ####

inmigdat <- gbamigratiebus %>%
  group_by(rinpersoon) %>%
  filter(gbamigratietype==1) %>% #filter immigrations only. 
  arrange(aanvangmigratiedatum, .by_group = TRUE) %>%
  filter(row_number()==1) %>% #only keep the first migration spell for each person. 
  mutate(firstimdat = aanvangmigratiedatum) %>%
  select(c("rinpersoon", "firstimdat")) %>%
  ungroup()
write_parquet(inmigdat, "H:/Romantic_Unions_Base/Data/In_out_migration/first_immigration.parquet")

rm(gbamigratiebus)
