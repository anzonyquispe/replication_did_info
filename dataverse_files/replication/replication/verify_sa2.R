setwd("C:/Users/Usuario/Downloads/dataverse_files/replication/replication")
library(fixest)
library(dplyr)
source("code/supp_functions.R")

df <- readRDS("rawdata/Bischof_Wagner_2019_AJPS.rds")
y <- "polarization"
d <- "rtreatment"
f <- c("country", "year")
df[["country"]] <- as.numeric(as.factor(as.character(df[["country"]])))
df[[f[2]]] <- as.numeric(as.factor(df[[f[2]]]))
data.use <- data.preprocess(data=df, Y=y, D=d, X=c(), index=f, cluster=f[1])

# sunab con att=TRUE
sol_att <- feols(polarization ~ sunab(FirstTreat, year, att=TRUE) | country + year,
                 data=data.use, cluster="country", panel.id=f)
cat("=== sunab(att=TRUE) ATT =", coef(sol_att)["ATT"], "===\n\n")

# sunab sin att -> por periodo
sol_full <- feols(polarization ~ sunab(FirstTreat, year) | country + year,
                  data=data.use, cluster="country", panel.id=f)
coefs <- coef(sol_full)

# Extraer solo post-treatment (k >= 0)
post_idx <- grep("^year::[0-9]", names(coefs))
post_coefs <- coefs[post_idx]
post_k <- as.numeric(gsub("year::", "", names(post_coefs)))

cat("=== Post-treatment coefficients ===\n")
for (i in seq_along(post_k)) {
    cat(sprintf("k=%2d  coef=%9.6f\n", post_k[i], post_coefs[i]))
}

# Contar obs tratadas por periodo relativo
treated <- data.use[data.use$FirstTreat > 0 & !is.na(data.use$polarization), ]
obs_by_k <- table(treated$rel_time)

cat("\n=== Obs tratadas por periodo relativo (post) ===\n")
total_post_obs <- 0
for (k in sort(post_k)) {
    n <- as.numeric(obs_by_k[as.character(k)])
    if (is.na(n)) n <- 0
    cat(sprintf("k=%2d  n=%d\n", k, n))
    total_post_obs <- total_post_obs + n
}
cat("Total post obs:", total_post_obs, "\n")

# Metodo 1: promedio simple
cat("\n=== Metodo 1: Promedio simple ===\n")
cat("ATT =", mean(post_coefs), "\n")

# Metodo 2: ponderado por obs (como Stata)
cat("\n=== Metodo 2: Ponderado por obs en cada k (como Stata) ===\n")
wt_sum <- 0
att_weighted <- 0
for (i in seq_along(post_k)) {
    k <- post_k[i]
    n <- as.numeric(obs_by_k[as.character(k)])
    if (is.na(n)) n <- 0
    att_weighted <- att_weighted + post_coefs[i] * n
    wt_sum <- wt_sum + n
}
cat("ATT =", att_weighted / wt_sum, "\n")

# Metodo 3: ponderado por cohort shares (como sunab)
# sunab weights by the number of (g,t) cells or by observation shares
# Let's check using the internal weights
cat("\n=== Metodo 3: Usando sunab internals ===\n")
# sunab summary has weights info
s <- summary(sol_att)
cat("sunab ATT:", s$coeftable["ATT", "Estimate"], "\n")

# Check: what does aggregate(type="att") give us?
# The agg parameter should give weighted average
agg_res <- aggregate(sol_full, agg="att")
cat("\naggregate(agg='att'):\n")
print(agg_res)

cat("\n=== CONCLUSION ===\n")
cat("sunab(att=TRUE):       ", coef(sol_att)["ATT"], "\n")
cat("Promedio simple:       ", mean(post_coefs), "\n")
cat("Ponderado por obs (Stata):", att_weighted / wt_sum, "\n")
