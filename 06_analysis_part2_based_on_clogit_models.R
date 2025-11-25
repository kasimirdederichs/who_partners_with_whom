#Run this script after scripts 01-05 have been run. 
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

# Re-import estimates from conditional logit models in stata ####

#Function that pooles the results from the conditional logit models run in Stata
poolResults <- function(inputpatternstring, refcat) {
  or_files <- list.files(path = "02_Data/02_Edit/step3_odds_ratios/pooled_models", pattern = inputpatternstring)
  or_files <- paste0("02_Data/02_Edit/step3_odds_ratios/pooled_models/", or_files)
  or_overview <- lapply(or_files, read.csv)
  
  or_overview <- lapply(or_overview, function(df) {
    df %>%
      filter(X!="choice" & X!=refcat) %>%
      mutate(b = as.numeric(b),
             se = as.numeric(se))
    })
  
  m <- length(or_overview)
  coefnames <- bind_cols(lapply(or_overview, function(df) { df$X})) #coefficient names
  coef <- bind_cols(lapply(or_overview, function(df) { df$b})) #raw beta coefficients
  se <- bind_cols(lapply(or_overview, function(df) { df$se})) #standard errors of beta coefficients
  
  coefnames.pool <- coefnames[1]
  colnames(coefnames.pool) <- c("coefnames.pool")
  b.pool <- apply(coef,1,mean, na.rm = T)
  between.var <- apply(coef,1,var, na.rm = T)
  within.var <- apply(se^2,1,mean, na.rm = T)
  nr_nonmiss <- as.matrix(rowSums(is.na(coef[, 1:m])))
  se.pool <- sqrt(within.var+between.var+between.var/(m-nr_nonmiss))
  z.pool <- b.pool/se.pool
  pvalue.pool <- (1-pnorm(abs(z.pool)))*2
  or.pool <- exp(b.pool)
  oruci.pool <- exp(b.pool+1.96*se.pool)
  orlci.pool <- exp(b.pool-1.96*se.pool)
  
  return(list(nr_nonmiss_info = nr_nonmiss, binfo = coef, seinfo = se, coefficients=data.frame(coefnames.pool, b.pool, se.pool, or.pool, oruci.pool, orlci.pool, z.pool, pvalue.pool, within.var, between.var)))
  
}

#Apply this function to main results on all groups with endogamy as reference category: 
pooled_results_all_endog_50 <- poolResults(inputpatternstring = "or_allgroups_endog_50", refcat = "Endog")

# Figure 2: Heatmap of all group combinations (endogamy as reference) ####
matrix_file <- as.data.frame(pooled_results_all_endog_50$coefficients)
models_fig2_info <- matrix_file %>% filter(coefnames.pool %in% c("Observations", "BIC", "ll")) %>% select(coefnames.pool, b.pool)
colnames(models_fig2_info) <- c("Statistic", "Value")

#model table for appendix:
clogit_table_50 <- matrix_file %>%
  mutate(group1 = sub("\\..*", "", coefnames.pool),
         group2 = sub("^[^.]+\\.", "", coefnames.pool),
         group1 = sub("_.*", "", group1),
         group2 = sub("^[^_]+\\_", "", group2),
         coefnames.new = paste0(group1, "_", group2)) %>%
  select(coefnames.new, b.pool, se.pool, or.pool, orlci.pool, oruci.pool, pvalue.pool) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

xlsx::write.xlsx(clogit_table_50, file = "03_Outputs/02_tables/Suppl_TabSX_modelcoefs_fig_2.xlsx")

# matrix figure:
matrix_file <- matrix_file %>% filter(coefnames.pool %nin% c("Observations", "BIC", "ll"))

matrix_file <- matrix_file %>%
  filter(coefnames.pool %nin% c("agedif", "agedifsq")) %>%
  mutate(group1 = sub("\\..*", "", coefnames.pool),
         group2 = sub("^[^.]+\\.", "", coefnames.pool),
         group1 = sub("_.*", "", group1),
         group2 = sub("^[^_]+\\_", "", group2)) %>%
  select(-coefnames.pool)

matrix_file <- matrix_file %>%
  mutate(group1 = case_when(group1 %nin% c("DutchAntilles", "UnitedKingdom", "BosniaHerzegovina", "CapVerde", "Hongkong") ~ group1,
                            group1=="DutchAntilles" ~ "Antilles",
                            group1=="UnitedKingdom" ~ "United Kingdom",
                            group1=="CapVerde" ~ "Cape Verde",
                            group1=="Hongkong" ~ "Hong Kong",
                            group1=="BosniaHerzegovina" ~ "Bosnia and Herzegovina")) %>%
  mutate(group2 = case_when(group2 %nin% c("DutchAntilles", "UnitedKingdom", "BosniaHerzegovina", "CapVerde", "Hongkong") ~ group2,
                            group2=="DutchAntilles" ~ "Antilles",
                            group2=="UnitedKingdom" ~ "United Kingdom",
                            group2=="CapVerde" ~ "Cape Verde",
                            group2=="Hongkong" ~ "Hong Kong",
                            group2=="BosniaHerzegovina" ~ "Bosnia and Herzegovina"))

matrix_file <- matrix_file %>% 
  mutate(group1 = factor(group1, levels = orig_group_order_once2), 
         group2 = factor(group2, levels = orig_group_order_once2),
         reversed=0)

matrix_file_reverse <- matrix_file %>%
  mutate(group2_old = group2, group1_old = group1,
         group2=group1_old, group1=group2_old,
         reversed=1) %>%
  select(-c("group1_old", "group2_old"))

matrix_file <- rbind(matrix_file, matrix_file_reverse)
endog_pairings <- data.frame(
  b.pool = rep(0, times = length(orig_group_order_once2)),
  se.pool = rep(0, times = length(orig_group_order_once2)),
  or.pool = rep(1, times = length(orig_group_order_once2)),
  oruci.pool = rep(1, times = length(orig_group_order_once2)),
  orlci.pool = rep(1, times = length(orig_group_order_once2)),
  z.pool = rep(0, times = length(orig_group_order_once2)),
  pvalue.pool = rep(1, times = length(orig_group_order_once2)),
  within.var = rep(0, times = length(orig_group_order_once2)),
  between.var = rep(0, times = length(orig_group_order_once2)),
  group1 = orig_group_order_once2, 
  group2 = orig_group_order_once2,
  reversed = rep(0, times = length(orig_group_order_once2)))
matrix_file <- rbind(matrix_file, endog_pairings)

matrix_file <- matrix_file %>%
  mutate(or.pool_f = case_when(or.pool>=0 & or.pool<0.1 ~ "[0, 0.10)",
                               or.pool>=0.1 & or.pool < 0.25 ~ "[0.10, 0.25)",
                               or.pool>=0.25 & or.pool < 0.4 ~ "[0.25, 0.40)",
                               or.pool>=0.4 & or.pool < 0.55 ~ "[0.40, 0.55)",
                               or.pool>=0.55 & or.pool < 0.7 ~ "[0.55, 0.70)",
                               or.pool>=0.7 & or.pool < 0.85 ~ "[0.70, 0.85)",
                               or.pool>=0.85 & or.pool < 1 ~ "[0.85, 1.00)",
                               or.pool==1 ~ "1.00",
                               or.pool>1.0 & or.pool < 1.1 ~ "(1.00, 1.10)",
                               or.pool>=1.1 & or.pool < 1.25 ~ "[1.10, 1.25)",
                               or.pool>=1.25 & or.pool < 1.5 ~ "[1.25, 1.50)",
                               or.pool>=1.5  ~ "[1.50, +"),
         or.pool_f = factor(or.pool_f, levels = rev(c("[0, 0.10)", "[0.10, 0.25)", "[0.25, 0.40)",
                                                  "[0.40, 0.55)", "[0.55, 0.70)", "[0.70, 0.85)", "[0.85, 1.00)", "1.00", "(1.00, 1.10)", "[1.10, 1.25)",
                                                  "[1.25, 1.50)", "[1.50, +"))))

matrix_file_once <- matrix_file %>% filter(reversed==0)

matrix_file_once <- matrix_file_once %>% 
  mutate(groupcombi = paste0(group1, " - ", group2),
         ci.pool = oruci.pool - orlci.pool) %>%
  arrange(or.pool)


#define custom colors:
color_oranges = brewer.pal(n=7, name = "Oranges")
color_purples = brewer.pal(n=4, name = "Purples")
colorvector <- c(rev(color_purples), "white", color_oranges)
names(colorvector) <- rev(c("[0, 0.10)", "[0.10, 0.25)", "[0.25, 0.40)",
                            "[0.40, 0.55)", "[0.55, 0.70)", "[0.70, 0.85)", "[0.85, 1.00)", "1.00", "(1.00, 1.10)", "[1.10, 1.25)",
                            "[1.25, 1.50)", "[1.50, +"))


gg.heat_main <- ggplot(matrix_file, aes(group1, group2, fill = or.pool_f)) +
  geom_tile(color = NA) +
  theme_minimal() +
  coord_flip() +
  scale_fill_manual(values = colorvector) +
  theme(legend.position = "left", 
        legend.title = element_text(face = "bold"),
        legend.text = element_text(color = "black"),
        legend.box.margin = margin(0,-20,0,0),
        legend.key.height = unit(1.5, "lines"),
        axis.title.x = element_text(vjust = -1.75, face = "bold"),
        axis.title.y = element_text(vjust = 1.75, face = "bold"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1),
        axis.text = element_text(color = "black"),
        plot.margin = unit(c(0.1, 0.1, 0.2, 0), "inches")) +
  xlab("") +
  ylab("") +
  labs(fill = "Odds Ratios
(vis-à-vis endogamy)")
gg.heat_main

ggsave(gg.heat_main, file = "03_Outputs/01_figures_final/Main_Fig2_matrix_endogref_50.png", width = 7, height = 5.5)
ggsave(gg.heat_main, file = "03_Outputs/01_figures_final/Main_Fig2_matrix_endogref_50.svg", width = 7, height = 5.5)
ggsave(gg.heat_main, file = "03_Outputs/01_figures_final/Main_Fig2_matrix_endogref_50.pdf", width = 7, height = 5.5)

write_parquet(matrix_file, "02_Data/02_Edit/matrix_file_50.parquet")
write_parquet(matrix_file_once, "02_Data/02_Edit/matrix_file_once_50.parquet")


# CREATE DATAFRAME WITH GROUP-LEVEL VARIABLES & ADD PREDICTED PROBABILITIES ####
#create basic datafile based on all groups under study:
step3_orig_groups_combinations <- expand.grid(orig_group_order_twice, orig_group_order_twice)
colnames(step3_orig_groups_combinations) <- c("Orig_1", "Orig_2")
step3_orig_groups_combinations$Orig_1_a <- sub("^([a-zA-Z]+)_.*", "\\1", step3_orig_groups_combinations$Orig_1) #for all these groups, just name them once. 
step3_orig_groups_combinations$Orig_2_a <- sub("^([a-zA-Z]+)_.*", "\\1", step3_orig_groups_combinations$Orig_2) #for all these groups, just name them once. 

step3_orig_groups_combinations <- step3_orig_groups_combinations %>%
  mutate(Orig_rel_1 = case_when(Orig_1 %in% muslimgroups80 ~ "Muslim", Orig_1 %nin% muslimgroups80 ~ "non-Muslim"),
         Orig_rel_2 = case_when(Orig_2 %in% muslimgroups80 ~ "Muslim", Orig_2 %nin% muslimgroups80 ~ "non-Muslim"), 
         rel_comb = paste0(Orig_rel_1, " - ", Orig_rel_2), 
         rel_comb = case_when(rel_comb == "non-Muslim - Muslim" ~ "Muslim - non-Muslim", rel_comb != "non-Muslim - Muslim" ~ rel_comb))

#check the education distribution later. 
au <- read_parquet("H:/Kasimir/Interethnic_Unions/02_Data/02_Edit/au.parquet")
au_educcomp_men <- au %>%
  filter(ego_sampleh ==1 & cooph %in% orig_group_order_twice) %>% 
  select(idh, cooph, iscedh)

au_educcomp_men_t <- as.data.frame.matrix(table(au_educcomp_men$cooph, au_educcomp_men$iscedh))
au_educcomp_men_t <- au_educcomp_men_t %>%
  mutate(pct_he = (`6`+`7`+`8`) / (`0`+`1`+`2`+`3`+`4`+`5`+`6`+`7`+`8`),
         pct_he2 = (`6`+`7`+`8`) / (`0`+`1`+`2`+`3`+`4`+`5`+`6`+`7`+`8`+`99`+`999`),
         pct_miss = (`99`+`999`)/ (`0`+`1`+`2`+`3`+`4`+`5`+`6`+`7`+`8`+`99`+`999`))


#Add variable about educational composition of origin groups
au_s3_educcomp <- read_parquet("02_Data/02_Edit/au_s3_educcomp.parquet")
step3_orig_groups_combinations <- merge(step3_orig_groups_combinations, au_s3_educcomp, by.x = "Orig_1", by.y = "orig_group", all.x = T, all.y = F)
step3_orig_groups_combinations <- step3_orig_groups_combinations %>% mutate(highereduc_share_orig1 = highereduc_share) %>% select(-c("highereduc_share"))
step3_orig_groups_combinations <- merge(step3_orig_groups_combinations, au_s3_educcomp, by.x = "Orig_2", by.y = "orig_group", all.x = T, all.y = F)
step3_orig_groups_combinations <- step3_orig_groups_combinations %>% mutate(highereduc_share_orig2 = highereduc_share) %>% select(-c("highereduc_share"))
step3_orig_groups_combinations <- step3_orig_groups_combinations %>% 
  mutate(highereduc_share_diff = case_when(highereduc_share_orig1>highereduc_share_orig2 ~ highereduc_share_orig1-highereduc_share_orig2,
                                           highereduc_share_orig1<=highereduc_share_orig2 ~ highereduc_share_orig2-highereduc_share_orig1),
         highereduc_share_diff = highereduc_share_diff*0.1) #re-scale this variable, so that it indicates an increase of 10 rather than 100 percentage points difference in college completion


# add group combination and prepare final dataset:
step3_orig_groups_combinations <- step3_orig_groups_combinations %>%
  mutate(Samegroup = if_else(Orig_1 == Orig_2, 1, 0)) %>%
  mutate(combi = paste0(Orig_1, "___", Orig_2))

#Add variable about spatial segregation within the Netherlands:
source("02_Data/02_Edit/dissimilarity_indices/regional_segregation_dissimilarity_index.R")
step3_orig_groups_combinations <- merge(step3_orig_groups_combinations, df_dissimilarity_both, by.x = "combi", by.y = "groupcombi", all.x = T, all.y = F)

step3_orig_groups_combinations <- step3_orig_groups_combinations %>%
  mutate(combi2 = paste0(Orig_1_a, "_", Orig_2_a))

# Add variables that indicate geospatial proximity for each origin group combination: (1 countries are less than 1500 km away from one another)
step3_orig_groups_combinations <- step3_orig_groups_combinations %>%
  mutate(geoprox_1500 = if_else(combi2 %in% c("Belgium_BosniaHerzegovina", "BosniaHerzegovina_Belgium",
                                              "Afghanistan_China", "China_Afghanistan",
                                              "Belgium_Germany", "Germany_Belgium",
                                              "BosniaHerzegovina_Germany", "Germany_BosniaHerzegovina",
                                              "Belgium_Spain", "Spain_Belgium",
                                              "BosniaHerzegovina_Spain", "Spain_BosniaHerzegovina",
                                              "CapVerde_Spain", "Spain_CapVerde",
                                              "Germany_Spain", "Spain_Germany",
                                              "Belgium_UnitedKingdom", "UnitedKingdom_Belgium",
                                              "BosniaHerzegovina_UnitedKingdom", "UnitedKingdom_BosniaHerzegovina",
                                              "Germany_UnitedKingdom", "UnitedKingdom_Germany",
                                              "Spain_UnitedKingdom", "UnitedKingdom_Spain",
                                              "China_Hongkong", "Hongkong_China",
                                              "China_Indonesia", "Indonesia_China",
                                              "Afghanistan_Iran", "Iran_Afghanistan",
                                              "China_Iran", "Iran_China",
                                              "Afghanistan_Iraq", "Iraq_Afghanistan",
                                              "Iran_Iraq", "Iraq_Iran",
                                              "Spain_Morocco", "Morocco_Spain",
                                              "Belgium_Netherlands", "Netherlands_Belgium",
                                              "BosniaHerzegovina_Netherlands", "Netherlands_BosniaHerzegovina",
                                              "Germany_Netherlands", "Netherlands_Germany",
                                              "Spain_Netherlands", "Netherlands_Spain",
                                              "UnitedKingdom_Netherlands", "Netherlands_UnitedKingdom",
                                              "Afghanistan_Pakistan", "Pakistan_Afghanistan",
                                              "China_Pakistan", "Pakistan_China",
                                              "Iran_Pakistan", "Pakistan_Iran",
                                              "Iraq_Pakistan", "Pakistan_Iraq",
                                              "Belgium_Poland", "Poland_Belgium",
                                              "BosniaHerzegovina_Poland", "Poland_BosniaHerzegovina",
                                              "Germany_Poland", "Poland_Germany",
                                              "Spain_Poland", "Poland_Spain",
                                              "UnitedKingdom_Poland", "Poland_UnitedKingdom",
                                              "Netherlands_Poland", "Poland_Netherlands",
                                              "Afghanistan_Turkey", "Turkey_Afghanistan",
                                              "BosniaHerzegovina_Turkey", "Turkey_BosniaHerzegovina",
                                              "Germany_Turkey", "Turkey_Germany",
                                              "Iran_Turkey", "Turkey_Iran",
                                              "Iraq_Turkey", "Turkey_Iraq",
                                              "Poland_Turkey", "Turkey_Poland",
                                              "China_Vietnam", "Vietnam_China",
                                              "Hongkong_Vietnam", "Vietnam_Hongkong",
                                              "Indonesia_Vietnam", "Vietnam_Indonesia"), 1, 0))

#Add variable about shared language:
step3_orig_groups_combinations <- step3_orig_groups_combinations %>%
  mutate(samelang = if_else(combi %in% c("Afghanistan_Afghanistan___Iran_Iran", "Iran_Iran___Afghanistan_Afghanistan",
                                         "Belgium_Belgium___DutchAntilles_DutchAntilles", "DutchAntilles_DutchAntilles___Belgium_Belgium",
                                         "Belgium_Belgium___Netherlands_Netherlands", "Netherlands_Netherlands___Belgium_Belgium",
                                         "Belgium_Belgium___Suriname_Suriname", "Suriname_Suriname___Belgium_Belgium",
                                         "Belgium_Belgium___Germany_Germany", "Germany_Germany___Belgium_Belgium",
                                         "China_China___Hongkong_Hongkong", "Hongkong_Hongkong___China_China",
                                         "DutchAntilles_DutchAntilles___Netherlands_Netherlands", "Netherlands_Netherlands___DutchAntilles_DutchAntilles",
                                         "DutchAntilles_DutchAntilles___Suriname_Suriname", "Suriname_Suriname___DutchAntilles_DutchAntilles",
                                         "DutchAntilles_DutchAntilles___UnitedKingdom_UnitedKingdom", "UnitedKingdom_UnitedKingdom___DutchAntilles_DutchAntilles",
                                         "DutchAntilles_DutchAntilles___Hongkong_Hongkong", "Hongkong_Hongkong___DutchAntilles_DutchAntilles",
                                         "DutchAntilles_DutchAntilles___Pakistan_Pakistan", "Pakistan_Pakistan___DutchAntilles_DutchAntilles",
                                         "Hongkong_Hongkong___Pakistan_Pakistan", "Pakistan_Pakistan___Hongkong_Hongkong",
                                         "Hongkong_Hongkong___UnitedKingdom_UnitedKingdom", "UnitedKingdom_UnitedKingdom___Hongkong_Hongkong",
                                         "Iraq_Iraq___Morocco_Morocco", "Morocco_Morocco___Iraq_Iraq", 
                                         "Iraq_Iraq___Somalia_Somalia", "Somalia_Somalia___Iraq_Iraq",
                                         "Morocco_Morocco___Somalia_Somalia", "Somalia_Somalia___Morocco_Morocco",
                                         "Netherlands_Netherlands___Suriname_Suriname", "Suriname_Suriname___Netherlands_Netherlands",
                                         "Pakistan_Pakistan___UnitedKingdom_UnitedKingdom", "UnitedKingdom_UnitedKingdom___Pakistan_Pakistan"), 1, 0),
         samelang = if_else(samelang==1 | Samegroup==1, 1, 0),
         samelang2 = if_else(samelang==1 | combi %in% c("Belgium_Belgium___Indonesia_Indonesia", "Indonesia_Indonesia___Belgium_Belgium",
                                                        "DutchAntilles_DutchAntilles___Indonesia_Indonesia", "Indonesia_Indonesia___DutchAntilles_DutchAntilles",
                                                        "Indonesia_Indonesia___Netherlands_Netherlands", "Netherlands_Netherlands___Indonesia_Indonesia",
                                                        "Indonesia_Indonesia___Suriname_Suriname", "Suriname_Suriname___Indonesia_Indonesia"), 1, 0))

step3_orig_groups_combinations <- step3_orig_groups_combinations %>% 
  mutate(Orig_1_merge = sub("_.*", "", Orig_1),
         Orig_2_merge = sub("_.*", "", Orig_2),
         Orig_1_merge = case_when(Orig_1_merge %nin% c("DutchAntilles", "UnitedKingdom", "BosniaHerzegovina", "CapVerde") ~ Orig_1_merge,
                                  Orig_1_merge=="DutchAntilles" ~ "Antilles",
                                  Orig_1_merge=="UnitedKingdom" ~ "United Kingdom",
                                  Orig_1_merge=="CapVerde" ~ "Cape Verde",
                                  Orig_1_merge=="BosniaHerzegovina" ~ "Bosnia Herzegovina"),
         Orig_2_merge = case_when(Orig_2_merge %nin% c("DutchAntilles", "UnitedKingdom", "BosniaHerzegovina", "CapVerde") ~ Orig_2_merge,
                                  Orig_2_merge=="DutchAntilles" ~ "Antilles",
                                  Orig_2_merge=="UnitedKingdom" ~ "United Kingdom",
                                  Orig_2_merge=="CapVerde" ~ "Cape Verde",
                                  Orig_2_merge=="BosniaHerzegovina" ~ "Bosnia Herzegovina"),
         combi_merge = paste0(Orig_1_merge, "___", Orig_2_merge))

write_parquet(step3_orig_groups_combinations, "02_Data/02_Edit/step3_orig_groups_combinations.parquet")


# Figure 3: Descriptive OR plot (histogram) ####
matrix_file_once <- read_parquet("02_Data/02_Edit/matrix_file_once_50.parquet")
step3_orig_groups_combinations <- read_parquet("02_Data/02_Edit/step3_orig_groups_combinations.parquet")

matrix_file_covariates <- matrix_file_once %>% mutate(combi_merge = paste0(as.character(group1), "___", as.character(group2))) %>% as.data.frame()
step3_orig_groups_combinations <- as.data.frame(step3_orig_groups_combinations)
matrix_file_covariates <- merge(matrix_file_covariates, step3_orig_groups_combinations, by.x = "combi_merge", by.y = "combi_merge", all.x=T, all.y=F)

matrix_file_covariates <- matrix_file_covariates %>%
  mutate(allgroup = "allgroups")
matrix_file_covariates_exog <- matrix_file_covariates %>% filter(Samegroup!=1)

matrix_file_covariates_exog <- matrix_file_covariates_exog %>%
  mutate(or.pool_capped = case_when(or.pool < 1 ~ or.pool,
                                    or.pool>=1 ~ 1),
         b.pool_capped = case_when(b.pool>log(0.1) & b.pool < log(3) ~ b.pool,
                                   b.pool<=log(0.1) ~ log(0.1),
                                   b.pool>=log(3) ~ log(3)))


muslimgroups80_once <- c("Afghanistan", "Iraq", "Pakistan", "Somalia", "Morocco", "Turkey")
matrix_file_covariates_exog <- matrix_file_covariates_exog %>%
  mutate(mus_3cat = case_when(group1 %in% muslimgroups80_once & group2 %in% muslimgroups80_once ~ "Muslim–Muslim",
                               group1 %in% muslimgroups80_once & group2 %nin% muslimgroups80_once ~ "Muslim–non-Muslim",
                               group1 %nin% muslimgroups80_once & group2 %in% muslimgroups80_once ~ "Muslim–non-Muslim",
                               group1 %nin% muslimgroups80_once & group2 %nin% muslimgroups80_once ~ "non-Muslim–non-Muslim"),
         mus_prox1500 = case_when(geoprox_1500==1 ~ paste0(mus_3cat, ", close origin countries"),
                                  geoprox_1500==0 ~ paste0(mus_3cat, ", distant origin countries")),
         mus_prox1500 = factor(mus_prox1500, levels = c("Muslim–Muslim, distant origin countries",
                                                        "Muslim–non-Muslim, distant origin countries",
                                                        "non-Muslim–non-Muslim, distant origin countries",
                                                        "Muslim–Muslim, close origin countries",
                                                        "Muslim–non-Muslim, close origin countries",
                                                        "non-Muslim–non-Muslim, close origin countries")))


medians_df <- matrix_file_covariates_exog %>%
  group_by(mus_prox1500) %>%
  summarize(med = median(or.pool_capped))
medians_df_3cat <- matrix_file_covariates_exog %>%
  group_by(mus_3cat) %>%
  summarize(med = median(or.pool_capped))


fig3 <- ggplot(data = matrix_file_covariates_exog) +
  geom_histogram(aes(x = or.pool_capped), bins = 50, color = "#FD8D3C", fill = "#FD8D3C") +
  scale_x_continuous(breaks = c(0, 0.25, 0.5, 0.75, 1), 
                     labels = c("0.00", "0.25", "0.50", "0.75", ">=1")) +
  scale_y_continuous(breaks = function(x) pretty(x)[pretty(x) %%1 == 0]) +
  geom_vline(data = medians_df, aes(xintercept = med), color = "#9E9AC8", linewidth = 1) +
  facet_wrap(~mus_prox1500, ncol = 3, scales = "free_y") +
  labs(x = "Odds Ratio (vis-à-vis endogamy)", y = "Count") +
  theme_minimal() +
  theme(panel.grid.minor.y = element_blank(),
        axis.text = element_text(color = "black"),
        axis.title = element_text(face = "bold"),
        strip.text = element_text(face = "bold"),
        legend.position = "bottom", 
        legend.title = element_blank(),
        legend.direction = "vertical",
        panel.border = element_rect(color = "grey", fill = NA, linewidth = 1))
fig3

ggsave(plot = fig3, filename = "03_Outputs/01_figures_final/Main_Fig3_oddsratio_histogram.png", height = 5, width = 10)
ggsave(plot = fig3, filename = "03_Outputs/01_figures_final/Main_Fig3_oddsratio_histogram.svg", height = 5, width = 10)
ggsave(plot = fig3, filename = "03_Outputs/01_figures_final/Main_Fig3_oddsratio_histogram.pdf", height = 5, width = 10)


# Supplement Figure: Odds ratios and Dissimilarity index, education, language ####
fig_SX_OR_segr <- ggplot(data = matrix_file_covariates_exog, aes(x= dissimilarity_index_cv, y = or.pool_capped, group = mus_3cat, color = mus_3cat)) +
  geom_point(aes(color=as.factor(mus_3cat))) +
  geom_smooth(method = "loess", se = F) +
  scale_y_continuous(breaks = c(0, 0.25, 0.5, 0.75, 1), 
                     labels = c("0.00", "0.25", "0.50", "0.75", ">=1.00")) +
  scale_color_manual(values = c("Muslim - Muslim" = "#8C2D04","Muslim - non-Muslim" = "#F16913","non-Muslim - non-Muslim" = "#FDAE6B")) +
  theme_minimal() +
  geom_hline(yintercept = 1, color = "grey30") +
  geom_hline(yintercept = 0, color = "grey30") +
  theme(legend.position = "bottom", 
        legend.direction = "vertical",
        legend.title = element_blank(),
        axis.title = element_text(face = "bold"),
        panel.border = element_rect(color = "grey", fill = NA, linewidth = 1)) +
  xlab("Dissimilarity index for two groups across NUTS3-regions") +
  ylab("Odds Ratio (vis-a-vis endogamy)")
fig_SX_OR_segr
ggsave(fig_SX_OR_segr, file = "03_Outputs/01_figures/Suppl_oddsratios_dissimilaritycv.png", width = 7, height = 5)


fig_SX_OR_educ <- ggplot(data = matrix_file_covariates_exog, aes(x= highereduc_share_diff, y = or.pool_capped, group = mus_3cat, color = mus_3cat, shape = partmusgroupinvolved)) +
  geom_point(aes(color=as.factor(mus_3cat))) +
  geom_smooth(method = "loess", se = F) +
  scale_color_manual(values = c("Muslim - Muslim" = "#8C2D04", "Muslim - non Muslim" = "#F16913","non Muslim - non Muslim" = "#FDAE6B")) +
  theme_minimal() +
  geom_hline(yintercept = 1, color = "grey30") +
  geom_hline(yintercept = 0, color = "grey30") +
  theme(legend.position = "bottom", 
        legend.direction = "vertical",
        legend.title = element_blank(),
        panel.border = element_rect(color = "grey", fill = NA, linewidth = 1)) +
  xlab("Difference in Share Tertiary-educated between two Groups") +
  ylab("Odds Ratio (vis-a-vis Endogamy)")
fig_SX_OR_educ
ggsave(fig_SX_OR_educ, file = "03_Outputs/01_figures/Suppl_oddsratios_educationaldiff.png", width = 7, height = 5)


#Test bivariate correlations
cor.test(matrix_file_covariates_exog$or.pool_capped, matrix_file_covariates_exog$dissimilarity_index_cv) #for all groups: insign.
cor.test(matrix_file_covariates_exog[matrix_file_covariates_exog$heri_3cat=="Muslim - Muslim",]$or.pool_capped, 
         matrix_file_covariates_exog[matrix_file_covariates_exog$heri_3cat=="Muslim - Muslim",]$dissimilarity_index_cv) #insign.

cor.test(matrix_file_covariates_exog$or.pool_capped, matrix_file_covariates_exog$highereduc_share_diff) #sign.



# Figure 5: Muslim time trends ####
# Re-import estimates from conditional logit models in stata:
#pool results from conditional logit models in stata: 
pooled_results_mustime_endog_tur_50_1 <- poolResults(inputpatternstring = "or_mus_time10tur_50_1", refcat = "Endog")$coefficients %>% as.data.frame() %>% mutate(year = "1999-2003", refgroup = "Endog_Tur")
pooled_results_mustime_endog_mor_50_1 <- poolResults(inputpatternstring = "or_mus_time10mor_50_1", refcat = "Endog")$coefficients %>% as.data.frame() %>% mutate(year = "1999-2003", refgroup = "Endog_Mor")
pooled_results_mustime_endog_sapi_50_1 <- poolResults(inputpatternstring = "or_mus_time10sapi_50_1", refcat = "Endog")$coefficients %>% as.data.frame() %>% mutate(year = "1999-2003", refgroup = "Endog_Sapi")
pooled_results_mustime_endog_tur_50_2 <- poolResults(inputpatternstring = "or_mus_time10tur_50_2", refcat = "Endog")$coefficients %>% as.data.frame() %>% mutate(year = "2004-2008", refgroup = "Endog_Tur")
pooled_results_mustime_endog_mor_50_2 <- poolResults(inputpatternstring = "or_mus_time10mor_50_2", refcat = "Endog")$coefficients %>% as.data.frame() %>% mutate(year = "2004-2008", refgroup = "Endog_Mor")
pooled_results_mustime_endog_sapi_50_2 <- poolResults(inputpatternstring = "or_mus_time10sapi_50_2", refcat = "Endog")$coefficients %>% as.data.frame() %>% mutate(year = "2004-2008", refgroup = "Endog_Sapi")
pooled_results_mustime_endog_tur_50_3 <- poolResults(inputpatternstring = "or_mus_time10tur_50_3", refcat = "Endog")$coefficients %>% as.data.frame() %>% mutate(year = "2009-2013", refgroup = "Endog_Tur")
pooled_results_mustime_endog_mor_50_3 <- poolResults(inputpatternstring = "or_mus_time10mor_50_3", refcat = "Endog")$coefficients %>% as.data.frame() %>% mutate(year = "2009-2013", refgroup = "Endog_Mor")
pooled_results_mustime_endog_sapi_50_3 <- poolResults(inputpatternstring = "or_mus_time10sapi_50_3", refcat = "Endog")$coefficients %>% as.data.frame() %>% mutate(year = "2009-2013", refgroup = "Endog_Sapi")
pooled_results_mustime_endog_tur_50_4 <- poolResults(inputpatternstring = "or_mus_time10tur_50_4", refcat = "Endog")$coefficients %>% as.data.frame() %>% mutate(year = "2014-2018", refgroup = "Endog_Tur")
pooled_results_mustime_endog_mor_50_4 <- poolResults(inputpatternstring = "or_mus_time10mor_50_4", refcat = "Endog")$coefficients %>% as.data.frame() %>% mutate(year = "2014-2018", refgroup = "Endog_Mor")
pooled_results_mustime_endog_sapi_50_4 <- poolResults(inputpatternstring = "or_mus_time10sapi_50_4", refcat = "Endog")$coefficients %>% as.data.frame() %>% mutate(year = "2014-2018", refgroup = "Endog_Sapi")
pooled_results_mustime_endog_tur_50_5 <- poolResults(inputpatternstring = "or_mus_time10tur_50_5", refcat = "Endog")$coefficients %>% as.data.frame() %>% mutate(year = "2019-2023", refgroup = "Endog_Tur")
pooled_results_mustime_endog_mor_50_5 <- poolResults(inputpatternstring = "or_mus_time10mor_50_5", refcat = "Endog")$coefficients %>% as.data.frame() %>% mutate(year = "2019-2023", refgroup = "Endog_Mor")
pooled_results_mustime_endog_sapi_50_5 <- poolResults(inputpatternstring = "or_mus_time10sapi_50_5", refcat = "Endog")$coefficients %>% as.data.frame() %>% mutate(year = "2019-2023", refgroup = "Endog_Sapi")

pooled_results_mustime_endog_50_allyears <- poolResults(inputpatternstring = "or_mus_time10_50_allyears", refcat = "Endog")$coefficients %>% as.data.frame() %>% mutate(year = "allyears")
#together in one data frame:
pooled_results_mustime <- rbind(pooled_results_mustime_endog_tur_50_1, pooled_results_mustime_endog_mor_50_1, pooled_results_mustime_endog_sapi_50_1,
                                pooled_results_mustime_endog_tur_50_2, pooled_results_mustime_endog_mor_50_2, pooled_results_mustime_endog_sapi_50_2,
                                pooled_results_mustime_endog_tur_50_3, pooled_results_mustime_endog_mor_50_3, pooled_results_mustime_endog_sapi_50_3,
                                pooled_results_mustime_endog_tur_50_4, pooled_results_mustime_endog_mor_50_4, pooled_results_mustime_endog_sapi_50_4,
                                pooled_results_mustime_endog_tur_50_5, pooled_results_mustime_endog_mor_50_5, pooled_results_mustime_endog_sapi_50_5)

pooled_results_mustime <- pooled_results_mustime %>%
  filter(coefnames.pool %nin% c("agedif", "agedifsq", "Observations", "BIC", "ll")) %>%
  filter(coefnames.pool != refgroup) %>%
  mutate(refgroup = fct_relevel(refgroup, "Endog_Tur", "Endog_Mor", "Endog_Sapi"),
         refgroup_label = case_when(refgroup=="Endog_Tur" ~ "Ref.: Endogamy (Turkey)",
                                    refgroup=="Endog_Mor" ~ "Ref.: Endogamy (Morocco)",
                                    refgroup=="Endog_Sapi" ~ "Ref.: Endogamy (Som/Pak/Afg/Irq)"),
         refgroup_label = fct_relevel(refgroup_label, "Ref.: Endogamy (Turkey)", "Ref.: Endogamy (Morocco)", "Ref.: Endogamy (Som/Pak/Afg/Irq)"),
         coefnames.pool = fct_relevel(coefnames.pool, "Exog_TurMor", "Exog_TurSapi", "Exog_MorSapi", "Exog_SapiSapi", "Exog_TurOth", "Exog_MorOth", "Exog_SapiOth"),
         incl_in_plot = if_else((refgroup=="Endog_Tur" & coefnames.pool %in% c("Exog_TurMor", "Exog_TurOth", "Exog_TurSapi")) |
                                    (refgroup=="Endog_Mor" & coefnames.pool %in% c("Exog_TurMor", "Exog_MorOth", "Exog_MorSapi")) | 
                                       (refgroup=="Endog_Sapi" & coefnames.pool %in% c("Exog_TurSapi", "Exog_MorSapi", "Exog_SapiSapi", "Exog_SapiOth")), 1, 0))

pooled_results_mustime <- pooled_results_mustime %>%
  mutate(year = case_when(year == "1999-2003" ~ "1999–2003",
                       year == "2004-2008" ~ "2004–2008",
                       year == "2009-2013" ~ "2009–2013",
                       year == "2014-2018" ~ "2014–2018",
                       year == "2019-2023" ~ "2019–2023"))


plot_clogit_mustime <- ggplot(subset(pooled_results_mustime, incl_in_plot==1), 
                              aes(x = year, y=or.pool, color = coefnames.pool, group = coefnames.pool, fill = coefnames.pool)) +
  geom_ribbon(aes(ymin = orlci.pool, ymax = oruci.pool), alpha = 0.1, color = NA) +
  geom_point(size = 2) +
  geom_line(linewidth = 1) +
  facet_wrap(~refgroup_label, ncol = 3) +
  scale_y_continuous(breaks = c(0, 0.05, 0.1), labels = c("0.00", "0.05", "0.10"), limits = c(0, 0.1)) + 
  scale_color_manual(name = "Exogamy between: ",
                     values = c("Exog_MorOth" = "#CBC9E2",
                                "Exog_MorSapi" = "#FDAE6B",
                                "Exog_SapiOth" = "#6A51A3",
                                "Exog_SapiSapi" = "#FD8D3C",
                                "Exog_TurMor" = "#8C2D04",
                                "Exog_TurOth" = "#9E9AC8",
                                "Exog_TurSapi" = "#F16913"),
                     labels = c("Exog_MorOth" = "Morocco–non-Muslim group",
                                "Exog_MorSapi" = "Morocco–Som/Pak/Afg/Irq",
                                "Exog_SapiOth" = "Som/Pak/Afg/Irq–non-Muslim group",
                                "Exog_SapiSapi" = "Som/Pak/Afg/Irq–Som/Pak/Afg/Irq",
                                "Exog_TurMor" = "Turkey–Morocco",
                                "Exog_TurOth" = "Turkey–non-Muslim group",
                                "Exog_TurSapi" = "Turkey–Som/Pak/Afg/Irq")) +
  scale_fill_manual(name = "Exogamy between: ",
                    values = c("Exog_MorOth" = "grey0",
                               "Exog_MorSapi" = "grey0",
                               "Exog_SapiOth" = "grey0",
                               "Exog_SapiSapi" = "grey0",
                               "Exog_TurMor" = "grey0",
                               "Exog_TurOth" = "grey0",
                               "Exog_TurSapi" = "grey0"),
                    labels = c("Exog_MorOth" = "Morocco–non-Muslim group",
                               "Exog_MorSapi" = "Morocco–Som/Pak/Afg/Irq",
                               "Exog_SapiOth" = "Som/Pak/Afg/Irq–non-Muslim group",
                               "Exog_SapiSapi" = "Som/Pak/Afg/Irq–Som/Pak/Afg/Irq",
                               "Exog_TurMor" = "Turkey–Morocco",
                               "Exog_TurOth" = "Turkey–non-Muslim group",
                               "Exog_TurSapi" = "Turkey–Som/Pak/Afg/Irq")) +
  theme_minimal() +
  theme(legend.position = "bottom",
        legend.text = element_text(color = "black"),
        legend.box.margin = margin(-20,0,0,0),
        strip.text = element_text(face = "bold"),
        axis.title.y = element_text(face = "bold"),
        panel.grid.minor = element_blank(),
        axis.text.x = element_text(angle = 45, vjust = 0.8, hjust = 0.8),
        axis.text = element_text(color = "black"),
        #plot.margin = unit(c(0.1,0,0,0), "cm"), #top, right, bottom, left
        panel.border = element_rect(color = "grey", fill = NA, linewidth = 1)) +
  guides(fill=guide_legend(ncol=2)) +
  guides(color=guide_legend(ncol=2)) +
  ggtitle("") +
  labs(x = "", y = "Odds Ratio (vis-à-vis endogamy)
From Conditional Logit Regressions") 
plot_clogit_mustime
ggsave(plot = plot_clogit_mustime, filename = "03_Outputs/01_figures_final/Main_Fig5_clogit_timetrend_mus.png", width = 7, height = 5)
ggsave(plot = plot_clogit_mustime, filename = "03_Outputs/01_figures_final/Main_Fig5_clogit_timetrend_mus.svg", width = 7, height = 5)
ggsave(plot = plot_clogit_mustime, filename = "03_Outputs/01_figures_final/Main_Fig5_clogit_timetrend_mus.pdf", width = 7, height = 5)


#combine it with multinom plot.
design_fig5 <- c("A
                  A
                  B")
fig5_final <- wrap_plots(plot_years_mus, plot_clogit_mustime, ncol = 1, design = design_fig5)
ggsave(plot = fig5_final, filename = "03_Outputs/01_figures_final/Main_Fig5_final.png", width = 7.5, height = 7.5)
ggsave(plot = fig5_final, filename = "03_Outputs/01_figures_final/Main_Fig5_final.svg", width = 7.5, height = 7.5)
ggsave(plot = fig5_final, filename = "03_Outputs/01_figures_final/Main_Fig5_final.pdf", width = 7.5, height = 7.5)
