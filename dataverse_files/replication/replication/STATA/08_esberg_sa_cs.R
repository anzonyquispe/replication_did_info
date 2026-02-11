# Solo SA y CS para Esberg (datos mensuales - no viables en Stata)
library(fixest)
library(did)
library(haven)

path <- "C:/Users/Usuario/Downloads/dataverse_files/replication/replication"

# Cargar datos
df <- read_dta(file.path(path, "STATA/data_esberg.dta"))

# Variables
Y <- "perc_foreign_policy"
D <- "tweeted_exile"
unit <- "actorid"
time <- "months"
controls <- "log_tweets"

# Preprocesamiento (igual que en R y Stata)
# Eliminar always-treated
treat_mean <- tapply(df[[D]], df[[unit]], mean, na.rm = TRUE)
always <- names(treat_mean[treat_mean == 1])
df <- df[!df[[unit]] %in% always, ]

# FirstTreat
df$FirstTreat <- ave(ifelse(df[[D]] == 1, df[[time]], NA), df[[unit]], FUN = function(x) min(x, na.rm = TRUE))
df$FirstTreat[is.infinite(df$FirstTreat) | is.na(df$FirstTreat)] <- 0

cat("Obs:", nrow(df), "\n")
cat("Cohorts:", length(unique(df$FirstTreat[df$FirstTreat > 0])), "\n\n")

# ============================================================
# SUN & ABRAHAM (sunab)
# ============================================================
fml <- as.formula(paste0(Y, " ~ sunab(FirstTreat, ", time, ") + ", controls, " | ", unit, " + ", time))
sa_fit <- feols(fml, data = df, vcov = ~get(unit))
sa_agg <- summary(sa_fit, agg = "ATT")

cat("=== SUN & ABRAHAM ===\n")
cat("ATT:", coef(sa_agg), "\n")
cat("SE: ", se(sa_agg), "\n")
cat("(R ref: 2.220536  SE: 0.459717)\n\n")

# ============================================================
# CALLAWAY & SANT'ANNA - Not Yet Treated
# ============================================================
cs_ny <- tryCatch({
    fit <- att_gt(yname = Y, tname = time, idname = unit, gname = "FirstTreat",
                  xformla = as.formula(paste0("~", controls)),
                  data = df, control_group = "notyettreated", est_method = "reg")
    agg <- aggte(fit, type = "simple")
    list(est = agg$overall.att, se = agg$overall.se)
}, error = function(e) list(est = NA, se = NA))

cat("=== CS (Not Yet Treated) ===\n")
cat("ATT:", cs_ny$est, "\n")
cat("SE: ", cs_ny$se, "\n")
cat("(R ref: 2.155662  SE: 0.572171)\n\n")

# ============================================================
# CALLAWAY & SANT'ANNA - Never Treated
# ============================================================
cs_nv <- tryCatch({
    fit <- att_gt(yname = Y, tname = time, idname = unit, gname = "FirstTreat",
                  xformla = as.formula(paste0("~", controls)),
                  data = df, control_group = "nevertreated", est_method = "reg")
    agg <- aggte(fit, type = "simple")
    list(est = agg$overall.att, se = agg$overall.se)
}, error = function(e) list(est = NA, se = NA))

cat("=== CS (Never Treated) ===\n")
cat("ATT:", cs_nv$est, "\n")
cat("SE: ", cs_nv$se, "\n")
cat("(R ref: 2.208234  SE: 0.571156)\n\n")

cat("=== RESUMEN ===\n")
cat(sprintf("SA:    %.6f  SE: %.6f\n", coef(sa_agg), se(sa_agg)))
cat(sprintf("CS_NY: %.6f  SE: %.6f\n", cs_ny$est, cs_ny$se))
cat(sprintf("CS_NV: %.6f  SE: %.6f\n", cs_nv$est, cs_nv$se))
