setwd("C:/Users/Usuario/Downloads/dataverse_files/replication/replication")

papers <- list(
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

for (p in papers) {
  tryCatch({
    df <- as.data.frame(readRDS(p$file))
    D <- df[[p$d]]
    cat(sprintf("%-15s  class:%s  unique:%s  NAs:%d  sum>0:%d  nrow:%d\n",
                p$name, class(D)[1], paste(head(sort(unique(D)),10), collapse=","),
                sum(is.na(D)), sum(D > 0, na.rm=TRUE), nrow(df)))
  }, error = function(e) {
    cat(sprintf("%-15s  ERROR: %s\n", p$name, e$message))
  })
}
