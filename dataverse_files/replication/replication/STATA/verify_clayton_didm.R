setwd("C:/Users/Usuario/Downloads/dataverse_files/replication/replication")
source("code/supp_functions.R")

# Preprocesar exactamente como el Rmd
df <- readRDS("rawdata/Clayton_Zetterberg_2018_JOP.rds")
y <- "percenthealth"
d <- "adopt_quotalag"
f <- c("country", "year")
controls <- c("demlag", "dem_cumlag", "autoclag", "leftlag",
              "left_cumlag", "lnODAlag", "lnOillag", "lnTradelag", "lnFDIlag")
df[["country"]] <- as.numeric(factor(as.character(df[["country"]])))

data.use <- data.preprocess(data=df, Y=y, D=d, X=controls, index=f, cluster=f[1])

cat("=== DATA INFO ===\n")
cat("Obs:", nrow(data.use), "\n")
cat("Units:", length(unique(data.use$country)), "\n")

# === DID_M con los mismos parametros que el Rmd ===
cat("\n=== DID_M (effects=5000, placebo=0) ===\n")
sol.didm <- did_multiplegt_dyn(
    df = data.use,
    outcome = y,
    group = f[1],
    controls = controls,
    time = f[2],
    treatment = d,
    effects = 5000,
    placebo = 0,
    only_never_switchers = FALSE,
    switchers = "",
    cluster = f[1],
    graph_off = TRUE
)

cat("\nATE:", sol.didm$results$ATE[1], "\n")
cat("SE:", sol.didm$results$ATE[2], "\n")
cat("N effects:", nrow(sol.didm$results$Effects), "\n")

cat("\nIndividual Effects:\n")
print(sol.didm$results$Effects)

# === S&A ===
cat("\n=== SUN & ABRAHAM (sunab att=TRUE) ===\n")
fm <- as.formula(paste0(y, " ~ sunab(FirstTreat, year, att=TRUE) + ",
                        paste(controls, collapse="+"), " | country + year"))
sol_sa <- feols(fm, data=data.use, cluster="country", panel.id=f)
cat("ATT:", coef(sol_sa)["ATT"], "\n")
cat("SE:", sol_sa$coeftable["ATT", "Std. Error"], "\n")
cat("Nobs:", sol_sa$nobs, "\n")

# === CS ===
cat("\n=== CS NotYet (method=reg) ===\n")
xfm <- as.formula(paste0("~", paste(controls, collapse="+")))
cs_est <- att_gt(yname=y, gname="FirstTreat", idname=f[1], tname=f[2],
                 xformla=xfm, control_group="notyettreated",
                 allow_unbalanced_panel=TRUE, data=data.use,
                 clustervars="country", est_method="reg")
cs_agg <- aggte(cs_est, type="simple", na.rm=TRUE, bstrap=FALSE)
cat("ATT:", cs_agg$overall.att, "\n")
cat("SE:", cs_agg$overall.se, "\n")

cat("\n=== CS Never (method=reg) ===\n")
cs_est2 <- att_gt(yname=y, gname="FirstTreat", idname=f[1], tname=f[2],
                  xformla=xfm, control_group="nevertreated",
                  allow_unbalanced_panel=TRUE, data=data.use,
                  clustervars="country", est_method="reg")
cs_agg2 <- aggte(cs_est2, type="simple", na.rm=TRUE, bstrap=FALSE)
cat("ATT:", cs_agg2$overall.att, "\n")
cat("SE:", cs_agg2$overall.se, "\n")

# === Imputation ===
cat("\n=== IMPUTATION (fect) ===\n")
fect_res <- fect.coef(data=data.use, Y=y, D=d, X=controls, index=f)
cat("ATT:", fect_res$point[1], "\n")

cat("\n=== RESUMEN ===\n")
cat(sprintf("%-15s %10s\n", "Estimator", "Estimate"))
cat(sprintf("%-15s %10.4f\n", "S&A", coef(sol_sa)["ATT"]))
cat(sprintf("%-15s %10.4f\n", "CS NotYet", cs_agg$overall.att))
cat(sprintf("%-15s %10.4f\n", "CS Never", cs_agg2$overall.att))
cat(sprintf("%-15s %10.4f\n", "DID_M", sol.didm$results$ATE[1]))
cat(sprintf("%-15s %10.4f\n", "Imputation", fect_res$point[1]))
