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

# 1. sunab con att=TRUE (lo que reporta el paper)
sol_att <- feols(polarization ~ sunab(FirstTreat, year, att=TRUE) | country + year,
                 data=data.use, cluster="country", panel.id=f)
cat("=== sunab(att=TRUE) ATT ===\n")
print(sol_att$coeftable["ATT",])

# 2. sunab SIN att=TRUE -> coeficientes por periodo relativo
sol_full <- feols(polarization ~ sunab(FirstTreat, year) | country + year,
                  data=data.use, cluster="country", panel.id=f)

cat("\n=== Coeficientes por periodo relativo (post-treatment, k>=0) ===\n")
coefs <- coef(sol_full)
# sunab names are like "year::K:K" format
coef_names <- names(coefs)
cat("Todos los coeficientes:\n")
print(coefs)

# 3. Extraer los periodos post-treatment y calcular manualmente
# sunab coefficients are named like "year::0:FirstTreat" etc
cat("\n=== Aggregation manual ===\n")

# Get the aggregation weights that sunab uses
agg <- aggregate(sol_full, agg="ATT")
cat("\nAggregate ATT (aggregate method):\n")
print(coef(agg))
print(summary(agg)$coeftable)

# 4. Verificar: promedio simple vs ponderado por obs
cat("\n=== Periodos post (k>=0) con conteo de obs ===\n")
treated <- data.use[data.use$FirstTreat > 0, ]
for (k in sort(unique(treated$rel_time[treated$rel_time >= 0]))) {
    n_k <- sum(treated$rel_time == k, na.rm=TRUE)
    cat(sprintf("k=%3d  n=%d\n", k, n_k))
}

# 5. Calcular ATT manualmente ponderando por obs (como el Stata)
cat("\n=== Calculo manual ponderado por obs ===\n")
# Need to get period-specific estimates from sunab
# The names from sunab are formatted differently
# Let's use the summary to get them
s <- summary(sol_full)
ct <- s$coeftable
cat("Coefficient table:\n")
print(ct)

# Get post-treatment estimates
post_names <- grep("^year::", rownames(ct), value=TRUE)
cat("\nAll coefficient names:\n")
print(post_names)
