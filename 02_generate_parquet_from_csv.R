#GENERATE PARQUET FILES OF ORIGINAL CSV FILES:
#For each original dataset stored as csv file in "Raw_csv_files", I create a copy as parquet file in "Raw_parquet_files". 
#Parquet files reduce the computational effort. 

library(data.table)
# Run this chunk only once to create the parquet files which are easier to handle ####
# Import basic register> characteristics of the partners (based on GBAPERSOONTAB)
gbapersoontab <- fread("H:/Romantic_Unions_Base/Data/Raw_csv_files/GBAPERSOON2021TABV1.csv")
write_parquet(gbapersoontab, "H:/Romantic_Unions_Base/Data/Raw_parquet_files/GBAPERSOON2021TABV1.parquet")
rm(gbapersoontab)
#import file containing all unions
au <- fread("H:/Romantic_Unions_Base/Data/Raw_csv_files/GBASAMENWONERS2021BUSV1.csv")
write_parquet(au, "H:/Romantic_Unions_Base/Data/Raw_parquet_files/GBASAMENWONERS2021BUSV1.parquet")
rm(au)
mar <- fread("H:/Romantic_Unions_Base/Data/Raw_csv_files/GBAVERBINTENISPARTNER2021BUSV1.csv")
write_parquet(mar, "H:/Romantic_Unions_Base/Data/Raw_parquet_files/GBAVERBINTENISPARTNER2021BUSV1.parquet")
rm(mar)

#EDUCATION: For each year, take the csv file produced by the stata fetch do file, store them all in a list, and export each element of that list as a parquet file for easier handling:
heduc_list <- list.files("H:/Romantic_Unions_Base/Data/Raw_csv_files", pattern = "highesteduc", full.names = T)
heduc <- lapply(heduc_list, fread)
names(heduc) <- paste0("heduc", sub(".*highesteduc", "", heduc_list))
lapply(seq_along(heduc), function(i) {
  df <- heduc[[i]]
  filename <- paste0("H:/Romantic_Unions_Base/Data/Raw_parquet_files/heduc", i+1998, ".parquet")
  write_parquet(df, filename)
})
rm(heduc_list)
rm(heduc)
