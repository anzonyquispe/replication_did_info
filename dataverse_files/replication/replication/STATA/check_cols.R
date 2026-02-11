setwd("C:/Users/Usuario/Downloads/dataverse_files/replication/replication")
files <- c(
  "rawdata/Christensen_Garfias_2021_JOP.rds",
  "rawdata/Hankinson_Magazinnik_2023_JOP.rds",
  "rawdata/Eckhouse_2022_AJPS.rds",
  "rawdata/Paglayan_2022_APSR.rds",
  "rawdata/Kuipers_Sahn_2023_APSR.rds",
  "rawdata/Esberg_Siegel_2023_APSR.rds",
  "rawdata/Hirano_etal_2022_JOP.rds",
  "rawdata/Trounstine_2020_APSR.rds",
  "rawdata/Hainmueller_Hangartner_2019_AJPS.rds"
)
for (f in files) {
  df <- as.data.frame(readRDS(f))
  cat(sprintf("=== %s (%d x %d) ===\n", basename(f), nrow(df), ncol(df)))
  cat(paste(names(df), collapse=", "), "\n\n")
}
