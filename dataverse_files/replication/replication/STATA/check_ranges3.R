setwd("C:/Users/Usuario/Downloads/dataverse_files/replication/replication")

papers <- list(
  list(name="bischof",     file="rawdata/Bischof_Wagner_2019_AJPS.rds",       d="rtreatment",     unit="country", time="year"),
  list(name="clayton",     file="rawdata/Clayton_Zetterberg_2018_JOP.rds",    d="adopt_quotalag", unit="country", time="year"),
  list(name="christensen", file="rawdata/Christensen_Garfias_2021_JOP.rds",   d="treatment",      unit="municipality_id", time="year"),
  list(name="hankinson",   file="rawdata/Hankinson_Magazinnik_2023_JOP.rds",  d="treatPost",      unit="place", time="year"),
  list(name="eckhouse",    file="rawdata/Eckhouse_2022_AJPS.rds",             d="post_reform",    unit="state", time="year"),
  list(name="paglayan",    file="rawdata/Paglayan_2022_APSR.rds",             d="treat_post",     unit="leaid", time="year"),
  list(name="kuipers",     file="rawdata/Kuipers_Sahn_2023_APSR.rds",        d="quota",          unit="country", time="year"),
  list(name="esberg",      file="rawdata/Esberg_Siegel_2023_APSR.rds",        d="post",           unit="municipality", time="year"),
  list(name="hirano",      file="rawdata/Hirano_etal_2022_JOP.rds",           d="treat",          unit="unit", time="year"),
  list(name="trounstine",  file="rawdata/Trounstine_2020_APSR.rds",          d="post_cra",       unit="geoid", time="year"),
  list(name="hainmueller", file="rawdata/Hainmueller_Hangartner_2019_AJPS.rds", d="policy",       unit="mun_id", time="year")
)

cat("=== Relative time ranges ===\n\n")
cat(sprintf("%-15s %6s %6s %8s %8s\n", "Paper", "min_k", "max_k", "n_dummy", "obs"))
cat(paste(rep("-", 55), collapse=""), "\n")

for (p in papers) {
  tryCatch({
    df <- readRDS(p$file)
    df <- as.data.frame(df)

    # Numeric encoding
    df$unit_n <- as.numeric(as.factor(as.character(df[[p$unit]])))
    df$time_n <- as.numeric(as.factor(as.character(df[[p$time]])))

    D <- as.numeric(df[[p$d]])
    D[is.na(D)] <- 0

    # Remove always-treated
    agg <- tapply(D, df$unit_n, mean, na.rm=TRUE)
    always <- as.numeric(names(agg[agg == 1]))
    if (length(always) > 0) df <- df[!(df$unit_n %in% always), ]
    D <- as.numeric(df[[p$d]])
    D[is.na(D)] <- 0

    # FirstTreat: first time_n where D > 0
    idx_treat <- which(D > 0)
    if (length(idx_treat) == 0) {
      cat(sprintf("%-15s  NO TREATED OBS\n", p$name))
      next
    }

    ft_list <- tapply(df$time_n[idx_treat], df$unit_n[idx_treat], min)
    ft_df <- data.frame(unit_n=as.numeric(names(ft_list)), FirstTreat=as.numeric(ft_list))
    df <- merge(df, ft_df, by="unit_n", all.x=TRUE)
    df$FirstTreat[is.na(df$FirstTreat)] <- 0

    # rel_time
    treated <- df[df$FirstTreat > 0, ]
    treated$rel_time <- treated$time_n - treated$FirstTreat

    rng <- range(treated$rel_time, na.rm=TRUE)
    n_dummies <- rng[2] - rng[1]

    cat(sprintf("%-15s %6d %6d %8d %8d\n",
                p$name, rng[1], rng[2], n_dummies, nrow(df)))
  }, error = function(e) {
    cat(sprintf("%-15s  ERROR: %s\n", p$name, e$message))
  })
}
