# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/22_graves_lipper_coverage.R
# Purpose: Appendix Table D.5 (tab:graves_lipper) —
#          Runs the exact four-stage out-of-sample pre-announcement Graves vs.
#          Lipper consideration-set coverage pipeline in
#          code/02_analysis/graves_lipper/ and writes out/graves_lipper/observable_forecast.csv.
# ==============================================================================
source("code/00_config.R")

sub_scripts <- c(
  "code/02_analysis/graves_lipper/75_graves_lipper_entries.R",
  "code/02_analysis/graves_lipper/75b_score_graves_lipper.R",
  "code/02_analysis/graves_lipper/75c_full_set_sizes.R",
  "code/02_analysis/graves_lipper/75d_observable_forecast.R"
)

for (s in sub_scripts) {
  cat(sprintf("Running %s ...\n", s))
  st <- system2(RSCRIPT_BIN, args = s)
  if (st != 0L) stop("Failed in ", s, " with exit code ", st)
}
cat("Completed Appendix Table D.5 Graves/Lipper coverage pipeline.\n")
