setwd("C:/Users/Usuario/Downloads/dataverse_files/replication/replication")
source("code/supp_functions.R")

df <- readRDS("rawdata/Clayton_Zetterberg_2018_JOP.rds")
y <- "percenthealth"
d <- "adopt_quotalag"
f <- c("country", "year")
controls <- c("demlag", "dem_cumlag", "autoclag", "leftlag",
              "left_cumlag", "lnODAlag", "lnOillag", "lnTradelag", "lnFDIlag")
df[["country"]] <- as.numeric(factor(as.character(df[["country"]])))

data.use <- data.preprocess(data=df, Y=y, D=d, X=controls, index=f, cluster=f[1])
cat("Obs:", nrow(data.use), "\n")

# === S&A ===
cat("\n=== SUN & ABRAHAM ===\n")
fm <- as.formula(paste0(y, " ~ sunab(FirstTreat, year, att=TRUE) + ",
                        paste(controls, collapse="+"), " | country + year"))
sol_sa <- tryCatch({
    s <- feols(fm, data=data.use, cluster="country", panel.id=f)
    cat("ATT:", coef(s)["ATT"], "\n")
    cat("SE:", s$coeftable["ATT","Std. Error"], "\n")
    cat("Nobs:", s$nobs, "\n")
    s
}, error=function(e) { cat("ERROR:", e$message, "\n"); NULL })

# === CS NotYet ===
cat("\n=== CS NotYet ===\n")
xfm <- as.formula(paste0("~", paste(controls, collapse="+")))
tryCatch({
    cs1 <- att_gt(yname=y, gname="FirstTreat", idname=f[1], tname=f[2],
                  xformla=xfm, control_group="notyettreated",
                  allow_unbalanced_panel=TRUE, data=data.use,
                  clustervars="country", est_method="reg")
    agg1 <- aggte(cs1, type="simple", na.rm=TRUE, bstrap=FALSE)
    cat("ATT:", agg1$overall.att, "\n")
    cat("SE:", agg1$overall.se, "\n")
}, error=function(e) cat("ERROR:", e$message, "\n"))

# === CS Never ===
cat("\n=== CS Never ===\n")
tryCatch({
    cs2 <- att_gt(yname=y, gname="FirstTreat", idname=f[1], tname=f[2],
                  xformla=xfm, control_group="nevertreated",
                  allow_unbalanced_panel=TRUE, data=data.use,
                  clustervars="country", est_method="reg")
    agg2 <- aggte(cs2, type="simple", na.rm=TRUE, bstrap=FALSE)
    cat("ATT:", agg2$overall.att, "\n")
    cat("SE:", agg2$overall.se, "\n")
}, error=function(e) cat("ERROR:", e$message, "\n"))

# === Imputation (fect) ===
cat("\n=== IMPUTATION (fect) ===\n")
tryCatch({
    fect_res <- fect.coef(data=data.use, Y=y, D=d, X=controls, index=f)
    cat("ATT:", fect_res$point[1], "\n")
}, error=function(e) cat("ERROR:", e$message, "\n"))

# === DID_M (try older method without polars) ===
cat("\n=== DID_M ===\n")
tryCatch({
    sol.didm <- did_multiplegt_dyn(
        df = data.use, outcome = y, group = f[1], controls = controls,
        time = f[2], treatment = d, effects = 5000, placebo = 0,
        only_never_switchers = FALSE, cluster = f[1], graph_off = TRUE)
    cat("ATE:", sol.didm$results$ATE[1], "\n")
}, error=function(e) cat("ERROR:", e$message, "\n"))

# === Cargar referencia de summary.RData ===
cat("\n=== REFERENCIA summary.RData ===\n")
tryCatch({
    load("output/summary.RData")
    idx <- which(sapply(summary, function(x) any(grepl("clayton", tolower(x$paper)))))
    if (length(idx) > 0) {
        s <- summary[[idx]]
        cat("Paper:", s$paper, "\n")
        for (nm in names(s)) {
            if (is.numeric(s[[nm]])) cat(sprintf("  %-15s: %s\n", nm, paste(round(s[[nm]], 4), collapse=", ")))
        }
    } else {
        # Try direct access
        if (exists("summary")) {
            cat("summary object class:", class(summary), "\n")
            cat("summary length:", length(summary), "\n")
            if (is.list(summary)) cat("Names:", paste(names(summary), collapse=", "), "\n")
        }
    }
}, error=function(e) cat("ERROR:", e$message, "\n"))
