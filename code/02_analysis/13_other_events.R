# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/13_other_events.R
# Purpose: Choice-set variation beyond cash takeovers: IPO entries (524 deals),
#          voluntary full exits (2,316 deals), and S&P 500 additions (391 deals)
#          (Slide a-events).
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(arrow); library(data.table); library(fixest)})
setFixest_nthreads(N_THREADS)
setFixest_estimation(lean = TRUE)

cl <- ~ eid + f
run_event <- function(tag) {
  d <- setDT(read_parquet(p_work(sprintf("ps_%s.parquet", tag))))
  s <- setDT(read_parquet(p_work(sprintf("sim_%s.parquet", tag))))
  s[, top := as.integer(rho >= quantile(rho, .9)), by = eid]
  d <- merge(d, s, by = c("eid", "k"))
  d[, `:=`(fe = paste(eid, f), ek = paste(eid, k), w100 = 100 * w,
           y = log(ash1 / ash0), exit = as.integer(is.na(ash1)))]
  d[!is.na(y), y := wins(y)]
  x <- d[!is.na(y)]
  M <- list(
    rho  = feols(y    ~ w100:rho | fe + ek, x, cluster = cl),
    top  = feols(y    ~ w100:top | fe + ek, x, cluster = cl),
    exit = feols(exit ~ w100:rho | fe + ek, d, cluster = cl)
  )
  u <- unique(d[w > 0, .(fe, w)])
  S <- list(n_ev = uniqueN(d$eid), n_fe_t = nrow(u), w_mean = mean(u$w), n = nrow(x))
  cat("\n===", toupper(tag), sprintf("(events=%d, treated=%d, mean_w=%.2f%%) ===\n", S$n_ev, S$n_fe_t, 100 * S$w_mean))
  print(etable(M, digits = 4))
  list(M = M, S = S)
}

## S&P 500 first-stage sales diagnostic
own <- setDT(read_parquet(p_work("sp_own.parquet")))
own[, `:=`(exit = as.integer(is.na(ash1)), y = log(ash1 / ash0))]
sp_fs <- list(n = nrow(own), exit_rate = mean(own$exit),
              share_sold = own[, mean(is.na(ash1) | ash1 < 0.99 * ash0)])
cat("\n=== S&P 500 First-Stage Own-Stock Sales ===\n")
str(sp_fs)

OUT <- list(
  ipo   = run_event("ipo"),
  sw    = run_event("sw"),
  sp500 = run_event("sp"),
  sp_fs = sp_fs
)

saveRDS(OUT, p_work("res_13_other_events.rds"))
