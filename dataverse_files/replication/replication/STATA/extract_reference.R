load("C:/Users/Usuario/Downloads/dataverse_files/replication/replication/output/summary.RData")

# Filter staggered papers only
stag <- d[d$Category == "staggered", ]

cat("=== STAGGERED PAPERS: Reference values from R (summary.RData) ===\n\n")

for (i in 1:nrow(stag)) {
  cat(sprintf("=== %s ===\n", stag$Paper_Index[i]))
  cat(sprintf("  reported: %10.6f  SE: %10.6f\n", stag$reported[i], stag$reported_se[i]))
  cat(sprintf("  twfe:     %10.6f  SE: %10.6f\n", stag$twfe[i], stag$twfe_se[i]))
  cat(sprintf("  iw(SA):   %10.6f  SE: %10.6f\n", stag$iw[i], stag$iw_se[i]))
  cat(sprintf("  stack:    %10.6f  SE: %10.6f\n", stag$stack[i], stag$stack_se[i]))
  cat(sprintf("  cs_ny:    %10.6f  SE: %10.6f\n", stag$cs_notyet[i], stag$cs_notyet_se[i]))
  cat(sprintf("  cs_nv:    %10.6f  SE: %10.6f\n", stag$cs_never[i], stag$cs_never_se[i]))
  cat(sprintf("  didm:     %10.6f  SE: %10.6f\n", stag$didm[i], stag$didm_se[i]))
  cat(sprintf("  fect:     %10.6f  boot_SE: %10.6f\n", stag$fect[i], stag$fect_boot_se[i]))
  cat("\n")
}

cat("\n=== Paper_Index list ===\n")
cat(paste(stag$Paper_Index, collapse="\n"), "\n")
