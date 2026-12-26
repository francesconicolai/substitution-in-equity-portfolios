# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/06_similarity_window.R
# Purpose: Compute pre- or post-event 60-month return similarity for alternative event samples.
# ==============================================================================
source("code/00_config.R")

## Similarity with a chosen event file and window. Args: pairs_file out_file ev_file post(0/1).
## post = 0: 60 months ending the month before A; post = 1: 60 months starting two months after A (skips the listing month and the first full month).
suppressMessages({library(arrow); library(data.table)})
W <- WORK_DIR
a <- commandArgs(TRUE)
if (length(a) < 4L) stop("Usage: Rscript code/01_data/06_similarity_window.R <pairs_file> <out_file> <ev_file> <post:0|1>")
fin <- a[1]; fout <- a[2]; fev <- a[3]; post <- as.integer(a[4]) == 1
ev <- setDT(read_parquet(file.path(W, fev)))
pairs <- setDT(read_parquet(file.path(W, fin)))
msf <- read_wrds_dt("crsp_a_stock/msf", col_select = c("permno", "date", "ret", "prc", "shrout"))
msf <- msf[date >= as.Date("1996-01-01") & !is.na(ret)]
msf[, mo := as.IDate(format(date, "%Y-%m-01"))]
## value-weighted market from lagged cap
setorder(msf, permno, date)
msf[, cap_l := shift(abs(prc) * shrout), by = permno]
mkt <- msf[!is.na(cap_l), .(mret = sum(ret * cap_l) / sum(cap_l)), by = mo]
msf <- merge(msf, mkt, by = "mo")
setkey(msf, mo)
res <- vector("list", nrow(ev))
for (i in seq_len(nrow(ev))) {
  e <- ev[i]; m0 <- as.IDate(format(e$A, "%Y-%m-01"))
  win <- if (post) seq(m0, by = "1 month", length.out = 62)[3:62] else seq(m0, by = "-1 month", length.out = 61)[2:61]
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
