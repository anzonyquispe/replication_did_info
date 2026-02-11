setwd("C:/Users/Usuario/Downloads/dataverse_files/replication/replication")
source("code/supp_functions.R")
library(fixest)

papers <- list(
  list(name="bischof",     file="rawdata/Bischof_Wagner_2019_AJPS.rds",       y="polarization",  d="rtreatment",     f=c("country","year"), x=c()),
  list(name="clayton",     file="rawdata/Clayton_Zetterberg_2018_JOP.rds",    y="percenthealth",  d="adopt_quotalag", f=c("country","year"), x=c("demlag","dem_cumlag","autoclag","leftlag","left_cumlag","lnODAlag","lnOillag","lnTradelag","lnFDIlag")),
  list(name="christensen", file="rawdata/Christensen_Garfias_2021_JOP.rds",   y="total_revenue_pc", d="treatment",   f=c("municipality_id","year"), x=c()),
  list(name="hankinson",   file="rawdata/Hankinson_Magazinnik_2023_JOP.rds",  y="permRate",       d="treatPost",      f=c("place","year"), x=c("popEst","workerEst","workerBldg","workerSpecTrade","workerHeavy","workerPBldg")),
  list(name="eckhouse",    file="rawdata/Eckhouse_2022_AJPS.rds",             y="perc_pvt_housing", d="post_reform", f=c("state","year"), x=c("perc_black","perc_crime","perc_unemp","med_income","perc_metro")),
  list(name="paglayan",    file="rawdata/Paglayan_2022_APSR.rds",             y="expenditures_tot_real_pp", d="treat_post", f=c("leaid","year"), x=c()),
  list(name="kuipers",     file="rawdata/Kuipers_Sahn_2023_APSR.rds",        y="women_pct_cabinet", d="quota",      f=c("country","year"), x=c("v2x_polyarchy","gdp_pc_log","population_log","women_pct_parliament")),
  list(name="esberg",      file="rawdata/Esberg_Siegel_2023_APSR.rds",        y="n_killed_civilians_pm", d="post",   f=c("municipality","year"), x=c()),
  list(name="hirano",      file="rawdata/Hirano_etal_2022_JOP.rds",           y="score",          d="treat",          f=c("unit","year"), x=c()),
  list(name="trounstine",  file="rawdata/Trounstine_2020_APSR.rds",          y="diss",           d="post_cra",       f=c("geoid","year"), x=c()),
  list(name="hainmueller", file="rawdata/Hainmueller_Hangartner_2019_AJPS.rds", y="arate",       d="policy",         f=c("mun_id","year"), x=c())
)

cat("=== Relative time ranges for each paper ===\n\n")
for (p in papers) {
  tryCatch({
    df <- readRDS(p$file)
    df[[p$f[1]]] <- as.numeric(as.factor(as.character(df[[p$f[1]]])))
    df[[p$f[2]]] <- as.numeric(as.factor(df[[p$f[2]]]))
    data.use <- data.preprocess(data=df, Y=p$y, D=p$d, X=p$x, index=p$f, cluster=p$f[1])
    treated <- data.use[data.use$FirstTreat > 0, ]
    rng <- range(treated$rel_time, na.rm=TRUE)
    n_post <- sum(treated$rel_time >= 0, na.rm=TRUE)
    n_dummies <- rng[2] - rng[1]  # minus 1 for omitted -1
    cat(sprintf("%-15s  range: [%4d, %4d]  n_dummies: %4d  obs: %5d  post_obs: %5d\n",
                p$name, rng[1], rng[2], n_dummies, nrow(data.use), n_post))
  }, error = function(e) {
    cat(sprintf("%-15s  ERROR: %s\n", p$name, e$message))
  })
}
