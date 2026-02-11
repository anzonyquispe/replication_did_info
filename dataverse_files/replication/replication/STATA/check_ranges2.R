setwd("C:/Users/Usuario/Downloads/dataverse_files/replication/replication")

papers <- list(
  list(name="bischof",     file="rawdata/Bischof_Wagner_2019_AJPS.rds",       y="polarization",  d="rtreatment",     unit="country", time="year"),
  list(name="clayton",     file="rawdata/Clayton_Zetterberg_2018_JOP.rds",    y="percenthealth",  d="adopt_quotalag", unit="country", time="year"),
  list(name="christensen", file="rawdata/Christensen_Garfias_2021_JOP.rds",   y="total_revenue_pc", d="treatment",   unit="municipality_id", time="year"),
  list(name="hankinson",   file="rawdata/Hankinson_Magazinnik_2023_JOP.rds",  y="permRate",       d="treatPost",      unit="place", time="year"),
  list(name="eckhouse",    file="rawdata/Eckhouse_2022_AJPS.rds",             y="perc_pvt_housing", d="post_reform", unit="state", time="year"),
  list(name="paglayan",    file="rawdata/Paglayan_2022_APSR.rds",             y="expenditures_tot_real_pp", d="treat_post", unit="leaid", time="year"),
  list(name="kuipers",     file="rawdata/Kuipers_Sahn_2023_APSR.rds",        y="women_pct_cabinet", d="quota",      unit="country", time="year"),
  list(name="esberg",      file="rawdata/Esberg_Siegel_2023_APSR.rds",        y="n_killed_civilians_pm", d="post",   unit="municipality", time="year"),
  list(name="hirano",      file="rawdata/Hirano_etal_2022_JOP.rds",           y="score",          d="treat",          unit="unit", time="year"),
  list(name="trounstine",  file="rawdata/Trounstine_2020_APSR.rds",          y="diss",           d="post_cra",       unit="geoid", time="year"),
  list(name="hainmueller", file="rawdata/Hainmueller_Hangartner_2019_AJPS.rds", y="arate",       d="policy",         unit="mun_id", time="year")
)

cat("=== Relative time ranges ===\n\n")
cat(sprintf("%-15s %6s %6s %8s %8s %8s\n", "Paper", "min_k", "max_k", "n_dummy", "obs", "n_treat_obs"))
cat(paste(rep("-", 70), collapse=""), "\n")

for (p in papers) {
  tryCatch({
    df <- readRDS(p$file)
    # Convert to numeric
    df$unit_n <- as.numeric(as.factor(as.character(df[[p$unit]])))
    df$time_n <- as.numeric(as.factor(df[[p$time]]))

    # Remove always-treated
    agg <- aggregate(df[[p$d]], by=list(unit=df$unit_n), FUN=mean, na.rm=TRUE)
    always <- agg$unit[agg$x == 1]
    if (length(always) > 0) df <- df[!(df$unit_n %in% always), ]

    # FirstTreat
    treated_times <- df$time_n[df[[p$d]] == 1]
    ft_df <- aggregate(df$time_n[df[[p$d]] == 1],
                       by=list(unit=df$unit_n[df[[p$d]] == 1]),
                       FUN=min)
    names(ft_df) <- c("unit_n", "FirstTreat")
    df <- merge(df, ft_df, by="unit_n", all.x=TRUE)
    df$FirstTreat[is.na(df$FirstTreat)] <- 0

    # rel_time for treated
    treated <- df[df$FirstTreat > 0, ]
    treated$rel_time <- treated$time_n - treated$FirstTreat

    rng <- range(treated$rel_time, na.rm=TRUE)
    n_dummies <- rng[2] - rng[1]  # approx, minus 1 for omitted period
    n_treat_obs <- sum(treated$rel_time >= 0, na.rm=TRUE)

    cat(sprintf("%-15s %6d %6d %8d %8d %8d\n",
                p$name, rng[1], rng[2], n_dummies, nrow(df), n_treat_obs))
  }, error = function(e) {
    cat(sprintf("%-15s  ERROR: %s\n", p$name, e$message))
  })
}
