# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/07_similarity_alt.R
# Purpose: Compute alternative payoff-similarity measures under FFN substitution-measure state weights.
# ==============================================================================
source("code/00_config.R")

## Alternative similarity measures closer to FFN's substitution measure, main-panel pairs.
## Same 60-month window as 08 (ending the month before announcement); pairs need >= 24 common months.
## A month t is a state; under CRRA utility over the market return, FFN's substitution measure weights state t by
## pi_t * (-u''(c_t)) with c_t = 1 + R_m,t, i.e. weights proportional to (1 + R_m,t)^-(gamma + 1).
##   rho_dn      correlation in months when the market return is in the bottom third of the window
##   rho_g5/g10  correlation under substitution-measure weights with gamma = 5 and 10
##   ad_g5       Arrow-Debreu profile: mean returns of j and k in five market-return states (quintiles of the window),
##               correlation of the two state-payoff profiles weighted by each state's substitution-measure mass (gamma = 5)
##   cocrash     share of j's five worst months in which k is also in its own five worst months
## Vectorized per event: missing months are handled with pairwise-complete weights.
suppressMessages({library(arrow); library(data.table)})
W <- WORK_DIR
ev <- setDT(read_parquet(file.path(W, "ev.parquet")))
pairs <- setDT(read_parquet(file.path(W, "pairs_all.parquet")))
msf <- read_wrds_dt("crsp_a_stock/msf", col_select = c("permno", "date", "ret", "prc", "shrout"))
msf <- msf[date >= as.Date("1996-01-01") & !is.na(ret)]
msf[, mo := as.IDate(format(date, "%Y-%m-01"))]
setorder(msf, permno, date)
msf[, cap_l := shift(abs(prc) * shrout), by = permno]
mkt <- msf[!is.na(cap_l), .(mret = sum(ret * cap_l) / sum(cap_l)), by = mo]
setkey(msf, mo)
## weighted correlation of vector y with each column of X, pairwise complete, weights w (length T)
wcorm <- function(X, y, w) {
  M <- !is.na(X) & !is.na(y); W <- M * w; sw <- colSums(W)
  X0 <- X; X0[!M] <- 0; Y0 <- matrix(y, nrow(X), ncol(X)); Y0[!M] <- 0
  mx <- ifelse(sw > 0, colSums(W * X0) / sw, NA_real_)
  my <- ifelse(sw > 0, colSums(W * Y0) / sw, NA_real_)
  Xc <- sweep(X0, 2, mx) * M; Yc <- sweep(Y0, 2, my) * M
  den <- colSums(W * Xc^2) * colSums(W * Yc^2)
  out <- rep(NA_real_, ncol(X))
  ok <- !is.na(den) & den > 0
  out[ok] <- colSums(W * Xc * Yc)[ok] / sqrt(den[ok])
  out
}
res <- vector("list", nrow(ev))
for (i in seq_len(nrow(ev))) {
  e <- ev[i]; m0 <- as.IDate(format(e$A, "%Y-%m-01"))
  win <- seq(m0, by = "-1 month", length.out = 61)[2:61]
  ks <- pairs[eid == e$eid, unique(k)]
  r <- msf[J(win), .(permno, mo, ret), nomatch = 0L][permno %in% c(e$j, ks)]
  if (r[permno == e$j, .N] < 24) next
  dw <- dcast(r[permno != e$j], mo ~ permno, value.var = "ret")
  X <- as.matrix(dw[, -1]); rownames(X) <- as.character(dw$mo)
  X <- X[match(as.character(win), rownames(X)), , drop = FALSE]
  y <- r[permno == e$j][match(win, mo), ret]
  mw <- mkt[match(win, mo), mret]
  nobs <- colSums(!is.na(X) & !is.na(y))
  dn <- as.numeric(mw <= quantile(mw, 1/3))
  g5 <- (1 + mw)^-6; g10 <- (1 + mw)^-11
  st <- cut(mw, quantile(mw, 0:5 / 5), include.lowest = TRUE, labels = FALSE)
  ## state-payoff profiles (5 x K) and state masses under gamma = 5
  S <- sapply(1:5, function(b) as.numeric(st == b)); qs <- colSums(S * g5); qs <- qs / sum(qs)
  prof <- function(v) { v0 <- v; ok <- !is.na(v0); v0[!ok] <- 0; (t(S) %*% v0) / (t(S) %*% ok) }
  PX <- prof(X); py <- as.vector(prof(y))
  ## co-crash: j's five worst months vs each k's five worst months
  jw <- order(y)[1:5]
  kw <- apply(X, 2, function(v) { o <- order(v); o[1:5] })
  res[[i]] <- data.table(k = as.integer(colnames(X)), nobs = nobs,
    rho_dn = wcorm(X, y, dn), rho_g5 = wcorm(X, y, g5), rho_g10 = wcorm(X, y, g10),
    ad_g5 = wcorm(PX, py, qs), cocrash = colMeans(matrix(kw %in% jw, nrow = 5)), eid = e$eid)[nobs >= 24]
  if (i %% 250 == 0) cat(i, "events done\n")
}
sim <- rbindlist(res, fill = TRUE)
cat("pairs:", nrow(sim), "\n"); print(summary(sim[, .(rho_dn, rho_g5, rho_g10, ad_g5, cocrash)]))
write_parquet(sim, file.path(W, "sim_alt.parquet"))
