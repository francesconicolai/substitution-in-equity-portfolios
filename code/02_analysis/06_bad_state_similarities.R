# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/06_bad_state_similarities.R
# Purpose: Estimate main DiD across all 5 bad-state FFN similarity measures
#          (Slides m-eu and a-sim).
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(arrow); library(data.table); library(fixest)})
setFixest_nthreads(N_THREADS)
setFixest_estimation(lean = TRUE)

d  <- setDT(read_parquet(p_work("ps.parquet")))[, .(eid, f, k, wj, ash0, ash1)]
d  <- d[!is.na(ash1)][, y := wins(log(ash1 / ash0))]
s0 <- setDT(read_parquet(p_work("sim_all.parquet")))[, .(eid, k, rho)]
sa <- setDT(read_parquet(p_work("sim_alt.parquet")))
d  <- merge(merge(d, s0, by = c("eid", "k")), sa, by = c("eid", "k"))
d[, `:=`(fe = paste(eid, f), ek = paste(eid, k), wj100 = 100 * wj)]

ms <- c("rho", "rho_dn", "rho_g5", "rho_g10", "ad_g5", "cocrash")
zstd <- function(v) (v - mean(v, na.rm = TRUE)) / sd(v, na.rm = TRUE)
for (m in ms) d[, (paste0("z_", m)) := zstd(get(m)), by = eid]

rk <- sapply(ms[-1], function(m) {
  d[, .(r = cor(rho, get(m), method = "spearman", use = "complete.obs")), by = eid][, median(r, na.rm = TRUE)]
})
cat("Median within-deal Spearman rank correlation with physical rho:\n")
print(round(rk, 3))

A <- lapply(ms, function(m) {
  x <- copy(d)
  x[, S := get(paste0("z_", m))]
  feols(y ~ wj100:S | fe + ek, x[!is.na(S)], cluster = ~ eid + f)
})
names(A) <- ms
print(etable(A, digits = 4))

saveRDS(list(models = A, rankcor = rk), p_work("res_06_bad_state_sim.rds"))
