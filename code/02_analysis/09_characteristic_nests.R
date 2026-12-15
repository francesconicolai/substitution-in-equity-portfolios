# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/09_characteristic_nests.R
# Purpose: Joint intensive-margin and exit regressions across Koijen-Yogo
#          characteristic quintiles and SIC industry nests (Slide a-nests).
# ==============================================================================
source("code/00_config.R")
source("code/lib/bb.R")

suppressMessages({library(arrow); library(data.table)})

ch <- c("lme", "lbe", "bm", "op", "inv", "dbe", "mom", "beta", "sic2", "sic3")
sc <- setDT(read_parquet(p_work("same_chars.parquet")))

prep_nests <- function(dt) {
  dt <- merge(dt, sc, by = c("eid", "k"), all.x = TRUE)
  dt[, `:=`(same_sic2 = as.integer(sic2 %in% TRUE),
            same_sic3 = as.integer(sic3 %in% TRUE),
            wrho = wj100 * rho)]
  for (cc in ch) dt[, (paste0("w_", cc)) := wj100 * get(paste0("same_", cc))]
  dt
}

d_int <- prep_nests(setDT(read_parquet(p_work("main.parquet")))[!is.na(y)])
d_all <- prep_nests(setDT(read_parquet(p_work("main.parquet"))))

rhs <- c("wrho", paste0("w_", ch))
R <- list(
  joint      = bb_ols(d_int, "y",    rhs, c("fe", "ek")),
  joint_exit = bb_ols(d_all, "exit", rhs, c("fe", "ek"))
)

for (nm in names(R)) { cat("\n==", nm, "\n"); print(bb_tab(R[[nm]], 5)) }
saveRDS(lapply(R, function(r) { r$draws <- NULL; r }), p_work("res_09_char_nests.rds"))
