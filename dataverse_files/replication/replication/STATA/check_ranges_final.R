library(haven)
setwd("C:/Users/Usuario/Downloads/dataverse_files/replication/replication/STATA")

papers <- list(
  list(name="bischof",     file="data_bischof.dta",     d="rtreatment",       unit="country", time="year"),
  list(name="clayton",     file="data_clayton.dta",     d="adopt_quotalag",   unit="country", time="year"),
  list(name="christensen", file="data_christensen.dta", d="cad_update",       unit="c6_ibge", time="year"),
  list(name="hankinson",   file="data_hankinson.dta",   d="treatment_use",    unit="location", time="year"),
  list(name="eckhouse",    file="data_eckhouse.dta",    d="HASCOMPSTAT",      unit="AGENCY", time="YEAR"),
  list(name="paglayan",    file="data_paglayan.dta",    d="treatment",        unit="Countryid", time="year"),
  list(name="kuipers",     file="data_kuipers.dta",     d="treat",            unit="city", time="YEAR"),
  list(name="esberg",      file="data_esberg.dta",      d="tweeted_exile",    unit="actorid", time="months"),
  list(name="hirano",      file="data_hirano.dta",      d="prim_sw",          unit="state", time="year"),
  list(name="trounstine",  file="data_trounstine.dta",  d="fairhousingimp_v1",unit="geo_id2", time="year"),
  list(name="hainmueller", file="data_hainmueller.dta", d="indirect",         unit="bfs", time="year")
)

cat(sprintf("%-15s %7s %7s %8s %8s\n", "Paper", "min_k", "max_k", "n_dummy", "obs"))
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
    if (length(always) > 0) {
      keep <- !(unit %in% always)
      D <- D[keep]; unit <- unit[keep]; time <- time[keep]
    }
    n_obs <- length(D)

    # FirstTreat
    idx_treat <- which(D > 0)
    if (length(idx_treat) == 0) {
      cat(sprintf("%-15s  NO TREATED OBS\n", p$name))
      next
    }
    ft_list <- tapply(time[idx_treat], unit[idx_treat], min)
    ft <- rep(0, length(unit))
    for (u in names(ft_list)) ft[unit == as.numeric(u)] <- ft_list[u]

    # rel_time
    tmask <- ft > 0
    rel <- time[tmask] - ft[tmask]

    rng <- range(rel, na.rm=TRUE)
    n_dummies <- rng[2] - rng[1]

    cat(sprintf("%-15s %7.0f %7.0f %8.0f %8d\n",
                p$name, rng[1], rng[2], n_dummies, n_obs))
  }, error = function(e) {
    cat(sprintf("%-15s  ERROR: %s\n", p$name, e$message))
  })
}
