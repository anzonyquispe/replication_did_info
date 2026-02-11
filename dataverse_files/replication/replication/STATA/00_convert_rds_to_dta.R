# ==============================================================
# Convertir archivos .rds a .dta (Stata) para los 11 papers
# Ejecutar desde: replication/replication/
# O establecer manualmente:
#   setwd("C:/Users/Usuario/Downloads/dataverse_files/replication/replication")
# ==============================================================

if (!require("haven")) install.packages("haven")
library(haven)

# setwd automático si estamos en RStudio
tryCatch(
  setwd(dirname(dirname(rstudioapi::getActiveDocumentContext()$path))),
  error = function(e) {
    setwd("C:/Users/Usuario/Downloads/dataverse_files/replication/replication")
  }
)

cat("Directorio de trabajo:", getwd(), "\n\n")

# --- Función helper: limpiar data.frame para Stata ---
clean_for_stata <- function(df) {
  # Convertir a data.frame puro (quita atributos de tibble/haven del df)
  df <- as.data.frame(df)

  new_df <- data.frame(row.names = seq_len(nrow(df)))
  for (col in names(df)) {
    x <- df[[col]]
    # Extraer valores puros segun tipo
    if (is.factor(x)) {
      new_df[[col]] <- as.character(x)
    } else if (is.character(x)) {
      new_df[[col]] <- as.character(x)
    } else if (is.logical(x)) {
      new_df[[col]] <- as.integer(x)
    } else {
      # numerico: quitar todas las clases y atributos de haven
      new_df[[col]] <- as.numeric(x)
    }
  }
  names(new_df) <- gsub("\\.", "_", names(new_df))
  return(new_df)
}

# ==============================================================
# 1. BISCHOF (ya convertido, pero incluir por completitud)
# ==============================================================
cat("--- Bischof ---\n")
tryCatch({
  df <- readRDS("rawdata/Bischof_Wagner_2019_AJPS.rds")
  df <- clean_for_stata(df)
  # country ya se encodea en el .do file
  write_dta(df, "STATA/data_bischof.dta")
  cat("OK: bischof (", nrow(df), "obs,", ncol(df), "vars)\n")
}, error = function(e) cat("ERROR:", e$message, "\n"))

# ==============================================================
# 2. CLAYTON & ZETTERBERG
# ==============================================================
cat("\n--- Clayton ---\n")
tryCatch({
  df <- readRDS("rawdata/Clayton_Zetterberg_2018_JOP.rds")
  df <- clean_for_stata(df)
  # country es string, se encodea en .do
  write_dta(df, "STATA/data_clayton.dta")
  cat("OK: clayton (", nrow(df), "obs,", ncol(df), "vars)\n")
  cat("  Columnas:", paste(names(df), collapse=", "), "\n")
}, error = function(e) cat("ERROR:", e$message, "\n"))

# ==============================================================
# 3. CHRISTENSEN & GARFIAS
# ==============================================================
cat("\n--- Christensen ---\n")
tryCatch({
  df <- readRDS("rawdata/Christensen_Garfias_2021_JOP.rds")
  df <- clean_for_stata(df)
  # c6_ibge debería ser numérico
  write_dta(df, "STATA/data_christensen.dta")
  cat("OK: christensen (", nrow(df), "obs,", ncol(df), "vars)\n")
  cat("  Columnas:", paste(names(df), collapse=", "), "\n")
}, error = function(e) cat("ERROR:", e$message, "\n"))

# ==============================================================
# 4. HANKINSON & MAGAZINNIK
# ==============================================================
cat("\n--- Hankinson ---\n")
tryCatch({
  df <- readRDS("rawdata/Hankinson_Magazinnik_2023_JOP.rds")
  df <- clean_for_stata(df)
  # Crear treatment_use = treat (como en R)
  if ("treat" %in% names(df)) {
    df$treatment_use <- df$treat
  }
  write_dta(df, "STATA/data_hankinson.dta")
  cat("OK: hankinson (", nrow(df), "obs,", ncol(df), "vars)\n")
  cat("  Columnas:", paste(names(df), collapse=", "), "\n")
}, error = function(e) cat("ERROR:", e$message, "\n"))

# ==============================================================
# 5. ECKHOUSE
# ==============================================================
cat("\n--- Eckhouse ---\n")
tryCatch({
  df <- readRDS("rawdata/Eckhouse_2022_AJPS.rds")
  df <- clean_for_stata(df)
  write_dta(df, "STATA/data_eckhouse.dta")
  cat("OK: eckhouse (", nrow(df), "obs,", ncol(df), "vars)\n")
  cat("  Columnas:", paste(names(df), collapse=", "), "\n")
}, error = function(e) cat("ERROR:", e$message, "\n"))

# ==============================================================
# 6. PAGLAYAN
# ==============================================================
cat("\n--- Paglayan ---\n")
tryCatch({
  df <- readRDS("rawdata/Paglayan_2022_APSR.rds")
  df <- clean_for_stata(df)
  write_dta(df, "STATA/data_paglayan.dta")
  cat("OK: paglayan (", nrow(df), "obs,", ncol(df), "vars)\n")
  cat("  Columnas:", paste(names(df), collapse=", "), "\n")
}, error = function(e) cat("ERROR:", e$message, "\n"))

# ==============================================================
# 7. KUIPERS & SAHN
# ==============================================================
cat("\n--- Kuipers ---\n")
tryCatch({
  df <- readRDS("rawdata/Kuipers_Sahn_2023_APSR.rds")
  df <- clean_for_stata(df)
  write_dta(df, "STATA/data_kuipers.dta")
  cat("OK: kuipers (", nrow(df), "obs,", ncol(df), "vars)\n")
  cat("  Columnas:", paste(names(df), collapse=", "), "\n")
}, error = function(e) cat("ERROR:", e$message, "\n"))

# ==============================================================
# 8. ESBERG & SIEGEL
# ==============================================================
cat("\n--- Esberg ---\n")
tryCatch({
  df <- readRDS("rawdata/Esberg_Siegel_2023_APSR.rds")
  df <- clean_for_stata(df)
  write_dta(df, "STATA/data_esberg.dta")
  cat("OK: esberg (", nrow(df), "obs,", ncol(df), "vars)\n")
  cat("  Columnas:", paste(names(df), collapse=", "), "\n")
}, error = function(e) cat("ERROR:", e$message, "\n"))

# ==============================================================
# 9. HIRANO ET AL.
# ==============================================================
cat("\n--- Hirano ---\n")
tryCatch({
  df <- readRDS("rawdata/Hirano_etal_2022_JOP.rds")
  df <- clean_for_stata(df)
  # Filtrar solo años pares (como en el R script)
  df <- df[which(df$year %% 2 == 0), ]
  write_dta(df, "STATA/data_hirano.dta")
  cat("OK: hirano (", nrow(df), "obs,", ncol(df), "vars)\n")
  cat("  Columnas:", paste(names(df), collapse=", "), "\n")
}, error = function(e) cat("ERROR:", e$message, "\n"))

# ==============================================================
# 10. TROUNSTINE
# ==============================================================
cat("\n--- Trounstine ---\n")
tryCatch({
  df <- readRDS("rawdata/Trounstine_2020_APSR.rds")
  df <- clean_for_stata(df)
  write_dta(df, "STATA/data_trounstine.dta")
  cat("OK: trounstine (", nrow(df), "obs,", ncol(df), "vars)\n")
  cat("  Columnas:", paste(names(df), collapse=", "), "\n")
}, error = function(e) cat("ERROR:", e$message, "\n"))

# ==============================================================
# 11. HAINMUELLER & HANGARTNER
# ==============================================================
cat("\n--- Hainmueller ---\n")
tryCatch({
  df <- readRDS("rawdata/Hainmueller_Hangartner_2019_AJPS.rds")
  df <- clean_for_stata(df)
  write_dta(df, "STATA/data_hainmueller.dta")
  cat("OK: hainmueller (", nrow(df), "obs,", ncol(df), "vars)\n")
  cat("  Columnas:", paste(names(df), collapse=", "), "\n")
}, error = function(e) cat("ERROR:", e$message, "\n"))

cat("\n==============================================================\n")
cat("Conversion completa. Ejecutar en R antes de correr los .do files.\n")
cat("==============================================================\n")
