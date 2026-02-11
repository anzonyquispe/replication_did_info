library(haven)
setwd("C:/Users/Usuario/Downloads/dataverse_files/replication/replication/STATA")

for (f in c("data_christensen.dta","data_hankinson.dta","data_eckhouse.dta","data_paglayan.dta","data_kuipers.dta","data_esberg.dta","data_hirano.dta","data_trounstine.dta","data_hainmueller.dta")) {
  df <- as.data.frame(read_dta(f))
  cat(sprintf("=== %s (%d obs) ===\n", f, nrow(df)))
  cat("Columns:", paste(names(df), collapse=", "), "\n\n")
}
