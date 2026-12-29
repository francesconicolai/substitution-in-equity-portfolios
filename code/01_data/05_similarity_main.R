# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/05_similarity_main.R
# Purpose: Compute 60-month return correlations and annualized covariances for deal-stock pairs.
# ==============================================================================
source("code/00_config.R")

## Similarity for all main + entry pairs: correlations and annualized covariances (raw and market-model residual)
## over the 60 months ending the month before announcement (>= 24 common months)
suppressMessages({library(arrow); library(data.table)})
W <- WORK_DIR
a <- commandArgs(TRUE); fin <- if (length(a) >= 2) a[1] else "pairs_all.parquet"; fout <- if (length(a) >= 2) a[2] else "sim_all.parquet"
ev <- setDT(read_parquet(file.path(W, "ev.parquet")))
pairs <- setDT(read_parquet(file.path(W, fin)))
msf <- read_wrds_dt("crsp_a_stock/msf", col_select = c("permno", "date", "ret"))
msf <- msf[date >= as.Date("1996-01-01") & !is.na(ret)]
msf[, mo := as.IDate(format(date, "%Y-%m-01"))]
## official Fama-French CRSP value-weighted common-stock market return
ff <- read_wrds_dt("ff_all/factors_monthly", col_select = c("date", "mktrf", "rf"))
mkt <- ff[, .(mo = as.IDate(format(date, "%Y-%m-01")), mret = mktrf + rf)]
msf <- merge(msf, mkt, by = "mo")
setkey(msf, mo)
res <- vector("list", nrow(ev))
for (i in seq_len(nrow(ev))) {
  e <- ev[i]; endm <- as.IDate(format(e$A, "%Y-%m-01")); endm <- seq(endm, by = "-1 month", length.out = 2)[2]
  win <- seq(endm, by = "-1 month", length.out = 60)
  ks <- pairs[eid == e$eid, k]
  r <- msf[J(win), .(permno, mo, ret, mret), nomatch = 0L][permno %in% c(e$j, ks)]
  if (r[permno == e$j, .N] < 24) next
  ## market-model residuals within window
  r[, u := { b <- if (.N >= 24) cov(ret, mret) / var(mret) else NA_real_; ret - b * mret }, by = permno]
  tj <- r[permno == e$j, .(mo, rj = ret, uj = u)]
  x <- merge(r[permno != e$j], tj, by = "mo")
  res[[i]] <- x[, if (.N >= 24) .(rho = cor(ret, rj), rho_u = cor(u, uj), cov12 = 12 * cov(ret, rj), covu12 = 12 * cov(u, uj), nobs = .N), by = .(k = permno)][, eid := e$eid]
  if (i %% 250 == 0) cat(i, "events done\n")
}
sim <- rbindlist(res, fill = TRUE)[!is.na(rho)]
cat("pairs with similarity:", nrow(sim), "of", nrow(pairs), "\n"); print(summary(sim[, .(rho, rho_u)]))
write_parquet(sim, file.path(W, fout))
