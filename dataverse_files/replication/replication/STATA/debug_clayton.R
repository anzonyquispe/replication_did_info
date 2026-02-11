setwd("C:/Users/Usuario/Downloads/dataverse_files/replication/replication")
source("code/supp_functions.R")
library(fixest)
library(did)

# === Cargar y preprocesar datos (exactamente como el Rmd) ===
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
cat("Treated units:", sum(data.use$FirstTreat > 0 & !duplicated(data.use$country)), "\n")
cat("Never-treated:", sum(data.use$FirstTreat == 0 & !duplicated(data.use$country)), "\n")
cat("FirstTreat values:", paste(sort(unique(data.use$FirstTreat)), collapse=", "), "\n")
cat("Year range:", range(data.use$year), "\n")

# Check for missing controls
complete <- complete.cases(data.use[, c(y, d, controls)])
cat("Complete cases:", sum(complete), "out of", nrow(data.use), "\n")

# === 1. S&A con sunab ===
cat("\n=== SUN & ABRAHAM ===\n")

# sunab(att=TRUE)
fm <- as.formula(paste0(y, " ~ sunab(FirstTreat, year, att=TRUE) + ",
                        paste(controls, collapse="+"), " | country + year"))
sol_att <- feols(fm, data=data.use, cluster="country", panel.id=f)
cat("sunab(att=TRUE) ATT:", coef(sol_att)["ATT"], "\n")
cat("sunab(att=TRUE) SE:", sol_att$coeftable["ATT","Std. Error"], "\n")

# sunab sin att - por periodo
fm2 <- as.formula(paste0(y, " ~ sunab(FirstTreat, year) + ",
                         paste(controls, collapse="+"), " | country + year"))
sol_full <- feols(fm2, data=data.use, cluster="country", panel.id=f)

coefs <- coef(sol_full)
post_idx <- grep("^year::", names(coefs))
post_coefs <- coefs[post_idx]

cat("\nPeriod-specific IW estimates (from sunab):\n")
for (i in seq_along(post_coefs)) {
    cat(sprintf("  %s: %.6f\n", names(post_coefs)[i], post_coefs[i]))
}

# Obs count por periodo
treated <- data.use[data.use$FirstTreat > 0, ]
cat("\nObs per relative period (post):\n")
for (k in sort(unique(treated$Time_to_Treatment[treated$Time_to_Treatment >= 0]))) {
    n <- sum(treated$Time_to_Treatment == k, na.rm=TRUE)
    cat(sprintf("  k=%2d: n=%d\n", k, n))
}

# Obs usadas por feols
cat("\nObs used by feols:", sol_att$nobs, "\n")

# Aggregation methods
post_only <- post_coefs[grep("^year::[0-9]", names(post_coefs))]
cat("\nSimple average of post:", mean(post_only), "\n")

# Weighted by obs
wt_sum <- 0; att_wt <- 0
for (i in seq_along(post_only)) {
    k_name <- names(post_only)[i]
    k_val <- as.numeric(gsub("year::", "", k_name))
    n <- sum(treated$Time_to_Treatment == k_val, na.rm=TRUE)
    att_wt <- att_wt + post_only[i] * n
    wt_sum <- wt_sum + n
}
cat("Obs-weighted average of post:", att_wt / wt_sum, "\n")

# aggregate function
agg <- aggregate(sol_full, agg="ATT")
cat("aggregate(agg='ATT'):", coef(agg), "\n")

# === 2. CS ===
cat("\n=== CALLAWAY & SANT'ANNA ===\n")
xfm <- as.formula(paste0("~", paste(controls, collapse="+")))

# Not yet treated
cs_ny <- tryCatch({
    cs_est <- att_gt(yname=y, gname="FirstTreat", idname=f[1], tname=f[2],
                     xformla=xfm, control_group="notyettreated",
                     allow_unbalanced_panel=TRUE, data=data.use,
                     clustervars="country", est_method="reg")
    cs_agg <- aggte(cs_est, type="simple", na.rm=TRUE, bstrap=FALSE)
    cat("CS NotYet ATT:", cs_agg$overall.att, " SE:", cs_agg$overall.se, "\n")

    # Show group-time ATTs
    cat("  Group-time ATTs:\n")
    gt_df <- data.frame(group=cs_est$group, t=cs_est$t, att=cs_est$att)
    print(head(gt_df, 20))
    cs_agg
}, error=function(e) { cat("CS NotYet ERROR:", e$message, "\n"); NULL })

# Never treated
cs_nv <- tryCatch({
    cs_est2 <- att_gt(yname=y, gname="FirstTreat", idname=f[1], tname=f[2],
                      xformla=xfm, control_group="nevertreated",
                      allow_unbalanced_panel=TRUE, data=data.use,
                      clustervars="country", est_method="reg")
    cs_agg2 <- aggte(cs_est2, type="simple", na.rm=TRUE, bstrap=FALSE)
    cat("CS Never ATT:", cs_agg2$overall.att, " SE:", cs_agg2$overall.se, "\n")
    cs_agg2
}, error=function(e) { cat("CS Never ERROR:", e$message, "\n"); NULL })

# === 3. DID_M ===
cat("\n=== DID_M ===\n")
tryCatch({
    sol_didm <- did_multiplegt_dyn(
        df=data.use, outcome=y, group=f[1], time=f[2], treatment=d,
        controls=controls, effects=5000, placebo=0,
        only_never_switchers=FALSE, cluster=f[1], graph_off=TRUE)
    cat("DID_M ATE:", sol_didm$results$ATE[1], "\n")
    cat("DID_M SE:", sol_didm$results$ATE[2], "\n")
    cat("N effects estimated:", nrow(sol_didm$results$Effects), "\n")
}, error=function(e) cat("DID_M ERROR:", e$message, "\n"))

# === 4. FEct/Imputation ===
cat("\n=== FECT ===\n")
tryCatch({
    fect_res <- fect.coef(data=data.use, Y=y, D=d, X=controls, index=f)
    cat("FEct ATT:", fect_res$point[1], "\n")
    cat("FEct SE:", fect_res$point[2], "\n")
}, error=function(e) cat("FEct ERROR:", e$message, "\n"))
