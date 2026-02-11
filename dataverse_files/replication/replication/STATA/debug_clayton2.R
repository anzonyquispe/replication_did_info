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

cat("=== DATA PREPROCESS DIAGNOSTICS ===\n\n")

# Check Time_to_Treatment
cat("Time_to_Treatment = 9999 (excluded from treated):", sum(data.use$Time_to_Treatment == 9999), "\n")
cat("Time_to_Treatment = NA:", sum(is.na(data.use$Time_to_Treatment)), "\n")
cat("treat == 1:", sum(data.use$treat == 1), "\n")
cat("treat == 0:", sum(data.use$treat == 0), "\n")

# FirstTreat distribution
cat("\n=== FirstTreat distribution ===\n")
print(table(data.use$FirstTreat, useNA="always"))

# Units with FirstTreat but treat=0 (non-monotonic treatment?)
weird <- data.use[data.use$FirstTreat > 0 & data.use$treat == 0, ]
cat("\nUnits with FirstTreat > 0 but treat = 0:", nrow(weird), "\n")
if (nrow(weird) > 0) {
    cat("These are units where treatment reverses:\n")
    print(table(weird$country))
}

# Check: rel_time for treated
cat("\n=== rel_time range for treat==1 ===\n")
treated <- data.use[data.use$treat == 1, ]
cat("min:", min(treated$Time_to_Treatment, na.rm=TRUE), "\n")
cat("max:", max(treated$Time_to_Treatment, na.rm=TRUE), "\n")

# Cohort composition
cat("\n=== Cohort composition ===\n")
cohorts <- data.use[data.use$FirstTreat > 0 & !duplicated(data.use$country), c("country", "FirstTreat")]
print(table(cohorts$FirstTreat))

# Check for treatment reversals
cat("\n=== Treatment reversals check ===\n")
for (u in sort(unique(data.use$country[data.use$FirstTreat > 0]))) {
    sub <- data.use[data.use$country == u, c("year", d, "FirstTreat", "Time_to_Treatment", "treat")]
    d_vec <- sub[[d]]
    # Check if D ever goes from 1 back to 0
    if (any(diff(d_vec) < 0)) {
        cat(sprintf("  Unit %d: REVERSAL (FirstTreat=%d)\n", u, sub$FirstTreat[1]))
        cat("    D pattern:", paste(d_vec, collapse=","), "\n")
    }
}

# Nunca-tratados
cat("\n=== Never-treated count ===\n")
never <- data.use[data.use$FirstTreat == 0, ]
cat("Never-treated obs:", nrow(never), "\n")
cat("Never-treated units:", length(unique(never$country)), "\n")
