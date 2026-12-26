# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/16_factor_betas.R
# Purpose: Estimate 60-month Fama-French three-factor loadings, residual variances, and factor covariances.
# ==============================================================================
source("code/00_config.R")

## Fama-French three-factor loadings for every CRSP stock, one window per announcement month: the 60 months ending
## the month before the announcement (>= 24 months of returns). Also residual variance, log market cap and SIC2 at the
## window end, and the factor covariance matrix of the window. Used for the factor-model covariance
## Sigma = B Omega B' + diag(s2) in 22_exposure.R.
suppressMessages({library(arrow); library(data.table)})
W <- WORK_DIR
ev <- setDT(read_parquet(file.path(W, "ev.parquet")))
ev[, m_end := seq(as.IDate(format(A, "%Y-%m-01")), by = "-1 month", length.out = 2)[2], by = eid]
ff <- read_wrds_dt("ff_all/factors_monthly", col_select = c("date", "mktrf", "smb", "hml", "rf"))
ff[, mo := as.IDate(format(date, "%Y-%m-01"))]
msf <- read_wrds_dt("crsp_a_stock/msf", col_select = c("permno", "date", "ret", "prc", "shrout", "hsiccd"))
msf <- msf[date >= as.Date("1996-01-01")][, mo := as.IDate(format(date, "%Y-%m-01"))]
setkey(msf, mo)
months <- sort(unique(ev$m_end))
B <- vector("list", length(months)); O <- vector("list", length(months))
for (i in seq_along(months)) {
  m <- months[i]; win <- seq(m, by = "-1 month", length.out = 60)
  f <- ff[match(win, mo)]
  X <- cbind(1, f$mktrf, f$smb, f$hml)
  r <- msf[J(win), .(permno, mo, ret), nomatch = 0L][!is.na(ret)]
  dw <- dcast(r, mo ~ permno, value.var = "ret")
  Y <- as.matrix(dw[, -1]); Y <- Y[match(win, dw$mo), , drop = FALSE] - f$rf
  n <- colSums(!is.na(Y)); Y <- Y[, n >= 24, drop = FALSE]; n <- n[n >= 24]
  full <- n == 60
  res <- matrix(NA_real_, ncol(Y), 5)
  if (any(full)) {
    Yf <- Y[, full, drop = FALSE]; cf <- solve(crossprod(X), crossprod(X, Yf))
    e <- Yf - X %*% cf; res[full, ] <- cbind(t(cf), colSums(e^2) / (60 - 4))
  }
  for (c in which(!full)) {
    ok <- !is.na(Y[, c]); fit <- .lm.fit(X[ok, , drop = FALSE], Y[ok, c])
    res[c, ] <- c(fit$coefficients, sum(fit$residuals^2) / (sum(ok) - 4))
  }
  last <- msf[J(m), .(permno, me = abs(prc) * shrout, sic2 = hsiccd %/% 100)]
  bt <- data.table(m_end = m, permno = as.integer(colnames(Y)), a = res[, 1], bm = res[, 2], bs = res[, 3], bh = res[, 4], s2 = res[, 5])
  B[[i]] <- merge(bt, last, by = "permno", all.x = TRUE)
  Om <- cov(cbind(f$mktrf, f$smb, f$hml))
  O[[i]] <- data.table(m_end = m, o11 = Om[1, 1], o12 = Om[1, 2], o13 = Om[1, 3], o22 = Om[2, 2], o23 = Om[2, 3], o33 = Om[3, 3])
  if (i %% 25 == 0) cat(i, "of", length(months), "months\n")
}
B <- rbindlist(B); O <- rbindlist(O)
cat("betas:", nrow(B), " months:", nrow(O), "\n"); print(summary(B[, .(bm, bs, bh, s2)]))
write_parquet(B, file.path(W, "betas.parquet")); write_parquet(O, file.path(W, "omega.parquet"))
write_parquet(ev[, .(eid, m_end)], file.path(W, "ev_mend.parquet"))
