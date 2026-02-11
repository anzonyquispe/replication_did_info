library(haven)
setwd("C:/Users/Usuario/Downloads/dataverse_files/replication/replication")
df <- readRDS("rawdata/Bischof_Wagner_2019_AJPS.rds")

# Crear data.frame completamente limpio
df2 <- data.frame(
  country      = as.character(df$country),
  year         = as.numeric(df$year),
  decade       = as.numeric(df$decade),
  polarization = as.numeric(df$polarization),
  rtreatment   = as.numeric(df$rtreatment),
  gdpgrowth    = as.numeric(df$gdpgrowth),
  lunemployment = as.numeric(df$lunemployment),
  lparpol      = as.numeric(df$lparpol),
  lenp         = as.numeric(df$lenp),
  threshold    = as.numeric(df$threshold),
  stringsAsFactors = FALSE
)

cat("Dimensiones:", dim(df2), "\n")
print(head(df2))

write_dta(df2, "STATA/data_bischof.dta")
cat("\nGuardado OK\n")
