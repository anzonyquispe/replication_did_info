library(haven)
setwd("C:/Users/Usuario/Downloads/dataverse_files/replication/replication/STATA")

# Read each do-file header to get Y, D, unit, time
papers <- list(
  list(name="bischof",     file="data_bischof.dta",     d="rtreatment",     unit="country", time="year"),
  list(name="clayton",     file="data_clayton.dta",     d="adopt_quotalag", unit="country", time="year"),
  list(name="christensen", file="data_christensen.dta", d="treatment",      unit="municipality_id", time="year"),
  list(name="hankinson",   file="data_hankinson.dta",   d="treatPost",      unit="place", time="year"),
  list(name="eckhouse",    file="data_eckhouse.dta",    d="post_reform",    unit="state", time="year"),
  list(name="paglayan",    file="data_paglayan.dta",    d="treat_post",     unit="leaid", time="year"),
  list(name="kuipers",     file="data_kuipers.dta",     d="quota",          unit="country", time="year"),
  list(name="esberg",      file="data_esberg.dta",      d="post",           unit="municipality", time="year"),
  list(name="hirano",      file="data_hirano.dta",      d="treat",          unit="unit", time="year"),
  list(name="trounstine",  file="data_trounstine.dta",  d="post_cra",       unit="geoid", time="year"),
  list(name="hainmueller", file="data_hainmueller.dta", d="policy",         unit="mun_id", time="year")
)

cat(sprintf("%-15s %6s %6s %8s %8s\n", "Paper", "min_k", "max_k", "n_dummy", "obs"))
cat(paste(rep("-", 55), collapse=""), "\n")

for (p in papers) {
  tryCatch({
    df <- as.data.frame(read_dta(p$file))

    D <- as.numeric(df[[p$d]])
    D[is.na(D)] <- 0

    unit <- as.numeric(as.factor(as.character(df[[p$unit]])))
    time <- as.numeric(as.factor(as.character(df[[p$time]])))

    # Remove always-treated
    agg <- tapply(D, unit, mean, na.rm=TRUE)
    always <- as.numeric(names(agg[agg == 1]))
    keep <- !(unit %in% always)
    D <- D[keep]; unit <- unit[keep]; time <- time[keep]
    n_obs <- sum(keep)

    # FirstTreat
    idx_treat <- which(D > 0)
    ft_list <- tapply(time[idx_treat], unit[idx_treat], min)
    ft <- rep(0, length(unit))
    for (u in names(ft_list)) {
      ft[unit == as.numeric(u)] <- ft_list[u]
    }

    # rel_time
    treated_mask <- ft > 0
    rel_time <- time[treated_mask] - ft[treated_mask]

    rng <- range(rel_time, na.rm=TRUE)
    n_dummies <- rng[2] - rng[1]

    cat(sprintf("%-15s %6.0f %6.0f %8.0f %8d\n",
                p$name, rng[1], rng[2], n_dummies, n_obs))
  }, error = function(e) {
    cat(sprintf("%-15s  ERROR: %s\n", p$name, e$message))
  })
}
