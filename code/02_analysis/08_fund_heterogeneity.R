# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/08_fund_heterogeneity.R
# Purpose: Fund-type heterogeneity tests: sector funds, top HHI tercile, and
#          large target weights w_j >= 2% (Slide a-controls).
# ==============================================================================
source("code/00_config.R")
source("code/lib/bb.R")

suppressMessages({library(arrow); library(data.table)})

d  <- setDT(read_parquet(p_work("main.parquet")))[!is.na(y)]
fa <- setDT(read_parquet(p_work("fattr2.parquet")))[, .(f, grp, quant)]
cc <- setDT(read_parquet(p_work("fconc.parquet")))
d  <- merge(d, fa, by = "f", all.x = TRUE)
d  <- merge(d, cc, by = c("eid", "f"), all.x = TRUE)
d[is.na(grp), grp := "alternative"]
d[is.na(quant), quant := 0L]

hq <- quantile(unique(d[, .(eid, f, hhi)])$hhi, 2 / 3, na.rm = TRUE)
d[, conc := as.integer(!is.na(hhi) & hhi >= hq)]
d[, `:=`(wrho = wj100 * rho, wtop = wj100 * top)]

groupings <- list(
  class         = d$grp,
  quant         = fifelse(d$quant == 1L, "quant", "other"),
  concentration = fifelse(d$conc == 1, "top HHI tercile", "other"),
  target_weight = fifelse(d$wj >= 0.02, "w_j >= 2%", fifelse(d$wj > 0, "0 < w_j < 2%", "non-holder"))
)

R <- list()
for (g in names(groupings)) {
  lab <- groupings[[g]]
  lv  <- setdiff(sort(unique(lab)), "non-holder")
  for (tr in c("wrho", "wtop")) {
    x <- copy(d)
    nms <- character(0)
    for (l in lv) {
      nm <- paste0(tr, "__", gsub("[^A-Za-z0-9]+", "_", l))
      x[, (nm) := get(tr) * (lab == l)]
      nms <- c(nms, nm)
    }
    R[[paste(g, tr)]] <- bb_ols(x, "y", nms, c("fe", "ek"))
    cat("\n==", g, tr, "\n"); print(bb_tab(R[[paste(g, tr)]]))
  }
}

saveRDS(lapply(R, function(r) { r$draws <- NULL; r }), p_work("res_08_heterogeneity.rds"))
