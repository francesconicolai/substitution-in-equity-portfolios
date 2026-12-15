# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/04_mv_covariance_horse_race.R
# Purpose: Mean-variance covariance horse race (Ledoit-Wolf, sample Sigma, FF3
#          Woodbury) and binned-scatter table slide_bins_mv.rds (Slide m-mv).
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(duckdb); library(DBI); library(arrow); library(data.table); library(fixest)})
setFixest_nthreads(N_THREADS)
setFixest_estimation(lean = FALSE)

## 1. Load complete surviving holdings and select well-conditioned holder fund-events
pos <- setDT(read_parquet(p_work("pos.parquet")))
pos[, `:=`(dx = (ash1 - ash0) * p0, x0 = ash0 * p0)]
pos[, `:=`(X0 = sum(x0), DX = sum(dx)), by = .(eid, f)]
pos <- pos[X0 > 0 & eqv0 > 0]
pos[, `:=`(v = x0 / X0, dw = dx / eqv0, alpha = DX / X0)]
pos[, e := dx - alpha * x0]
pos[, is_exist := as.integer(ash0 > 0 & ash1 > 0)]

em <- setDT(read_parquet(p_work("ev_mend.parquet")))
ev <- setDT(read_parquet(p_work("ev.parquet")))[, .(eid, j, A = as.IDate(A))]
om <- setDT(read_parquet(p_work("omega.parquet")))
bt <- setDT(read_parquet(p_work("betas.parquet")))
for (v in c("bm", "bs", "bh", "s2")) bt[, (v) := wins(get(v))]

ex_h <- pos[is_exist == 1L & wj >= 0.01]
ex_h[, nh := .N, by = .(eid, f)]
ex_h <- ex_h[nh >= 20 & nh <= 150]
ex_h <- merge(ex_h, em, by = "eid")
fe_sel <- unique(ex_h[, .(eid, f, m_end, wj, eqv0, X0, nh)])
setorder(fe_sel, eid, f)

set.seed(42)
if (nrow(fe_sel) > 4000) fe_sel <- fe_sel[sample(.N, 4000)]
cat("Selected holder fund-events:", nrow(fe_sel), "across", uniqueN(fe_sel$eid), "deals\n")

ex_h <- merge(ex_h, fe_sel[, .(eid, f)], by = c("eid", "f"))
ev_sub <- merge(ev[eid %in% unique(fe_sel$eid)], em, by = "eid")
need_k <- unique(rbind(ex_h[, .(eid, permno = k)], ev_sub[, .(eid, permno = j)]))
rm(pos); gc()

## 2. Pull 60-month pre-event CRSP monthly returns
con <- db_connect("iia.duckdb", read_only = TRUE)
duckdb_register(con, "need_k", need_k)
duckdb_register(con, "ev_sub", ev_sub[, .(eid, m_end = as.Date(m_end))])
rets <- db_query(con, "
  SELECT n.eid, n.permno, CAST(m.mo AS DATE) AS mo, m.ret
  FROM need_k n
  JOIN ev_sub e ON e.eid = n.eid
  JOIN msf m ON m.permno = n.permno
            AND CAST(m.mo AS DATE) <= e.m_end
            AND CAST(m.mo AS DATE) > e.m_end - INTERVAL 60 MONTH
  WHERE m.ret IS NOT NULL
")
dbDisconnect(con, shutdown = TRUE)

ff <- read_wrds_dt("ff_all/factors_monthly", col_select = c("dateff", "mktrf", "rf"))
ff[, mo_1 := as.Date(format(as.Date(dateff), "%Y-%m-01"))]
ff[, mret := mktrf + rf]
ff <- ff[, .(mret = mret[1], rf = rf[1]), by = mo_1]
rets[, mo_1 := as.Date(format(mo, "%Y-%m-01"))]
rets <- merge(rets, ff, by = "mo_1", all.x = TRUE)
rets[, eret := ret - rf]

## 3. Ledoit-Wolf (2004) analytical shrinkage covariance estimator
lw_cov <- function(X) {
  Tn <- nrow(X); p <- ncol(X)
  S  <- crossprod(X) / Tn
  mu <- sum(diag(S)) / p
  d2 <- sum((S - diag(mu, p))^2) / p
  x2 <- rowSums(X^2)
  xSx <- rowSums((X %*% S) * X)
  S2 <- sum(S^2)
  b2 <- min(sum(x2^2 - 2 * xSx + S2) / (Tn^2 * p), d2)
  delta <- if (d2 > 1e-12) b2 / d2 else 1.0
  list(S_lw = (1 - delta) * S + delta * diag(mu, p), S_hist = S, delta = delta)
}

## Weighted Ledoit-Wolf shrinkage for EU WLS projection (through origin on excess returns)
lw_wls <- function(R, q) {
  q <- q / sum(q)
  Tn <- nrow(R); p <- ncol(R)
  Z <- R * sqrt(q * Tn)
  lw_cov(Z)
}

rets_by_eid <- split(rets, by = "eid")
bt_map <- bt[, .(m_end, permno, bm, bs, bh, s2)]
setkey(bt_map, m_end, permno)
setkey(om, m_end)

ex_h <- merge(ex_h, ev_sub[, .(eid, j)], by = "eid")
ex_h <- merge(ex_h, bt[, .(m_end, k = permno, bm, bs, bh, s2)], by = c("m_end", "k"), all.x = TRUE)
setkey(ex_h, eid, f)
fe_list <- split(ex_h, by = c("eid", "f"), drop = TRUE)

out_list <- vector("list", length(fe_list))
for (idx in seq_along(fe_list)) {
  dt <- fe_list[[idx]]
  e_id <- dt$eid[1]; j_id <- dt$j[1]; me_dt <- dt$m_end[1]; wj_val <- dt$wj[1]
  rd <- rets_by_eid[[as.character(e_id)]]
  if (is.null(rd)) next
  wide <- dcast(rd[permno %in% c(j_id, dt$k)], mo ~ permno, value.var = "ret")
  j_col <- as.character(j_id)
  if (!(j_col %in% names(wide))) next
  wide <- wide[!is.na(get(j_col))]
  if (nrow(wide) < 36) next
  k_cols  <- intersect(as.character(dt$k), names(wide))
  valid_k <- k_cols[vapply(k_cols, function(cc) sum(!is.na(wide[[cc]])) >= 36, logical(1))]
  if (length(valid_k) < 15) next

  mat <- as.matrix(wide[, c(j_col, valid_k), with = FALSE])
  cm  <- colMeans(mat, na.rm = TRUE)
  na_idx <- which(is.na(mat), arr.ind = TRUE)
  if (nrow(na_idx) > 0) mat[na_idx] <- cm[na_idx[, 2]]
  X <- sweep(mat, 2, colMeans(mat), "-")

  lw <- lw_cov(X)
  S_hist <- lw$S_hist; S_lw <- lw$S_lw
  p_k <- length(valid_k)

  ## (1) Historical sample MV
  S_kk <- S_hist[-1, -1, drop = FALSE]; s_kj <- S_hist[-1, 1]
  ridge <- if (p_k >= nrow(X) - 5) 1e-4 * mean(diag(S_kk)) else 1e-7 * mean(diag(S_kk))
  b_hist <- as.numeric(solve(S_kk + diag(ridge, p_k), s_kj))

  ## (2) Ledoit-Wolf shrinkage MV
  b_lw <- as.numeric(solve(S_lw[-1, -1, drop = FALSE], S_lw[-1, 1]))

  ## (3) FF3 factor-model MV via Woodbury identity
  dt_sub <- dt[as.character(k) %in% valid_k][match(valid_k, as.character(k))]
  bj_row <- bt_map[.(me_dt, j_id)]
  om_row <- om[.(me_dt)]
  b_fac  <- rep(NA_real_, p_k)
  if (nrow(bj_row) == 1 && !is.na(bj_row$bm) && nrow(om_row) == 1 &&
      all(!is.na(dt_sub$s2) & dt_sub$s2 > 0 & !is.na(dt_sub$bm))) {
    Om <- matrix(c(om_row$o11, om_row$o12, om_row$o13,
                   om_row$o12, om_row$o22, om_row$o23,
                   om_row$o13, om_row$o23, om_row$o33), 3, 3)
    B  <- cbind(dt_sub$bm, dt_sub$bs, dt_sub$bh)
    bj <- c(bj_row$bm, bj_row$bs, bj_row$bh)
    inv_d <- 1 / dt_sub$s2
    cj <- as.numeric(B %*% (Om %*% bj))
    Dinv_cj <- inv_d * cj
    Dinv_B  <- B * inv_d
    M <- solve(solve(Om) + crossprod(B, Dinv_B))
    b_fac <- as.numeric(Dinv_cj - Dinv_B %*% (M %*% crossprod(B, Dinv_cj)))
  }

  ## (4) Expected-utility WLS (CRRA gamma = 5, 10 and downside-state weights)
  b_g5_lw <- b_g10_lw <- b_dn_lw <- b_g5_raw <- b_g10_raw <- rep(NA_real_, p_k)
  w_e <- dcast(rd[permno %in% c(j_id, valid_k) & !is.na(eret)], mo_1 ~ permno, value.var = "eret")
  if (j_col %in% names(w_e)) {
    w_e <- w_e[!is.na(get(j_col))]
    mw_e <- ff[match(w_e$mo_1, mo_1), mret]
    if (nrow(w_e) >= 36 && !any(is.na(mw_e)) && all(valid_k %in% names(w_e))) {
      R_e <- as.matrix(w_e[, c(j_col, valid_k), with = FALSE])
      cm_e <- colMeans(R_e, na.rm = TRUE)
      na_e <- which(is.na(R_e), arr.ind = TRUE)
      if (nrow(na_e) > 0) R_e[na_e] <- cm_e[na_e[, 2]]
      Tn_e <- nrow(R_e)
      q_g5  <- (1 + mw_e)^(-6)
      q_g10 <- (1 + mw_e)^(-11)
      q_dn  <- ifelse(mw_e <= quantile(mw_e, 1/3), 1, 0.05)
      w5  <- lw_wls(R_e, q_g5);  w10 <- lw_wls(R_e, q_g10); wdn <- lw_wls(R_e, q_dn)
      b_g5_lw  <- as.numeric(solve(w5$S_lw[-1, -1, drop = FALSE],  w5$S_lw[-1, 1]))
      b_g10_lw <- as.numeric(solve(w10$S_lw[-1, -1, drop = FALSE], w10$S_lw[-1, 1]))
      b_dn_lw  <- as.numeric(solve(wdn$S_lw[-1, -1, drop = FALSE], wdn$S_lw[-1, 1]))
      r_e <- if (p_k >= Tn_e - 5) 1e-4 else 1e-7
      M5  <- w5$S_hist[-1, -1, drop = FALSE]
      M10 <- w10$S_hist[-1, -1, drop = FALSE]
      b_g5_raw  <- as.numeric(solve(M5  + diag(r_e * mean(diag(M5)),  p_k), w5$S_hist[-1, 1]))
      b_g10_raw <- as.numeric(solve(M10 + diag(r_e * mean(diag(M10)), p_k), w10$S_hist[-1, 1]))
    }
  }

  out_list[[idx]] <- data.table(
    eid = e_id, f = dt$f[1], k = dt_sub$k,
    p_k = p_k, Tn = nrow(X), wj = wj_val,
    wk0 = dt_sub$x0 / dt$eqv0[1],
    e_norm  = dt_sub$e / dt$eqv0[1],
    mv_hist = wj_val * b_hist,
    mv_lw   = wj_val * b_lw,
    mv_fac  = wj_val * b_fac,
    eu_g5_lw   = wj_val * b_g5_lw,
    eu_g10_lw  = wj_val * b_g10_lw,
    eu_dn_lw   = wj_val * b_dn_lw,
    eu_g5_raw  = wj_val * b_g5_raw,
    eu_g10_raw = wj_val * b_g10_raw
  )
}

mv_dt <- rbindlist(out_list)
for (col in c("e_norm", "mv_hist", "mv_lw", "mv_fac",
              "eu_g5_lw", "eu_g10_lw", "eu_dn_lw", "eu_g5_raw", "eu_g10_raw")) {
  mv_dt[, (col) := wins(get(col))]
}
mv_dt[, `:=`(fe = .GRP, lwk0 = log(pmax(wk0, 1e-8))), by = .(eid, f)]
mv_dt[, ek := .GRP, by = .(eid, k)]
mv_dt[, `:=`(wj_wk0 = wj * wk0, wj_lwk0 = wj * lwk0)]

## 4. Excess-trade regressions across covariance estimators (Slide m-mv)
me_lw      <- feols(e_norm ~ mv_lw   | fe + ek, mv_dt, cluster = ~ eid + f)
me_hist    <- feols(e_norm ~ mv_hist | fe + ek, mv_dt, cluster = ~ eid + f)
me_fac     <- feols(e_norm ~ mv_fac  | fe + ek, mv_dt[!is.na(mv_fac)], cluster = ~ eid + f)
me_lw_c    <- feols(e_norm ~ mv_lw   + wk0 + lwk0 + wj_wk0 + wj_lwk0 | fe + ek, mv_dt, cluster = ~ eid + f)
me_hist_c  <- feols(e_norm ~ mv_hist + wk0 + lwk0 + wj_wk0 + wj_lwk0 | fe + ek, mv_dt, cluster = ~ eid + f)
me_hist_ns <- feols(e_norm ~ mv_hist | fe + ek, mv_dt[p_k < Tn - 5], cluster = ~ eid + f)
me_fac_c   <- feols(e_norm ~ mv_fac  + wk0 + lwk0 + wj_wk0 + wj_lwk0 | fe + ek, mv_dt[!is.na(mv_fac)], cluster = ~ eid + f)
print(etable(me_lw, me_hist, me_fac, me_lw_c, me_hist_c, me_hist_ns, me_fac_c,
             headers = c("LW", "Sample", "FF3", "LW+ctrl", "Sample+ctrl", "Sample p<T-5", "FF3+ctrl"), digits = 4))

## 4b. Multivariate Expected-Utility WLS regressions (Section 3.3 / Appendix B)
eu_g5_lw   <- feols(e_norm ~ eu_g5_lw  | fe + ek, mv_dt[!is.na(eu_g5_lw)], cluster = ~ eid + f)
eu_g10_lw  <- feols(e_norm ~ eu_g10_lw | fe + ek, mv_dt[!is.na(eu_g10_lw)], cluster = ~ eid + f)
eu_dn_lw   <- feols(e_norm ~ eu_dn_lw  | fe + ek, mv_dt[!is.na(eu_dn_lw)], cluster = ~ eid + f)
eu_g5_c    <- feols(e_norm ~ eu_g5_lw  + wk0 + lwk0 + wj_wk0 + wj_lwk0 | fe + ek, mv_dt[!is.na(eu_g5_lw)], cluster = ~ eid + f)
eu_g10_c   <- feols(e_norm ~ eu_g10_lw + wk0 + lwk0 + wj_wk0 + wj_lwk0 | fe + ek, mv_dt[!is.na(eu_g10_lw)], cluster = ~ eid + f)
eu_dn_c    <- feols(e_norm ~ eu_dn_lw  + wk0 + lwk0 + wj_wk0 + wj_lwk0 | fe + ek, mv_dt[!is.na(eu_dn_lw)], cluster = ~ eid + f)
eu_g5_ns   <- feols(e_norm ~ eu_g5_raw  | fe + ek, mv_dt[!is.na(eu_g5_raw)  & p_k < Tn - 5], cluster = ~ eid + f)
eu_g10_ns  <- feols(e_norm ~ eu_g10_raw | fe + ek, mv_dt[!is.na(eu_g10_raw) & p_k < Tn - 5], cluster = ~ eid + f)
cat("\n=== MULTIVARIATE EXPECTED-UTILITY WLS (Predicted beta = 1 under EU, 0 under Logit) ===\n")
print(etable(eu_g5_lw, eu_g10_lw, eu_dn_lw, eu_g5_c, eu_g10_c, eu_dn_c, eu_g5_ns, eu_g10_ns,
             headers = c("CRRA5-LW", "CRRA10-LW", "Down-LW", "CRRA5+ctrl", "CRRA10+ctrl", "Down+ctrl", "CRRA5 p<T-5", "CRRA10 p<T-5"),
             digits = 4))

## 5. Residualized 20-bin scatter for Ledoit-Wolf (Slide m-mv figure: fig_mv_bins.pdf)
mv_dt[, `:=`(e_bp = e_norm * 1e4, mv_lw_bp = mv_lw * 1e4)]
m_ey <- feols(e_bp ~ 1 | fe + ek, mv_dt)
m_ex <- feols(mv_lw_bp ~ 1 | fe + ek, mv_dt)
mv_res <- mv_dt[obs(m_ey)]
mv_res[, `:=`(ry = resid(m_ey), rx = resid(m_ex))]
mv_res[, bin := cut(rx, breaks = quantile(rx, probs = seq(0, 1, length.out = 21)),
                    include.lowest = TRUE, labels = FALSE)]
bins_mv <- mv_res[, .(
  x     = mean(rx),
  y     = mean(ry),
  se    = sd(ry) / sqrt(.N),
  se_cl = se(feols(ry ~ 1, .SD, cluster = ~ eid))[["(Intercept)"]]
), by = bin][order(x)]
cat(sprintf("Median ratio of deal-clustered to naive bin SE: %.3f\n", median(bins_mv$se_cl / bins_mv$se)))

saveRDS(bins_mv, p_work("slide_bins_mv.rds"))
saveRDS(list(me_lw = coeftable(me_lw), me_hist = coeftable(me_hist), me_fac = coeftable(me_fac),
             me_lw_c = coeftable(me_lw_c), me_hist_c = coeftable(me_hist_c),
             me_hist_ns = coeftable(me_hist_ns), me_fac_c = coeftable(me_fac_c),
             eu_g5_lw = coeftable(eu_g5_lw), eu_g10_lw = coeftable(eu_g10_lw), eu_dn_lw = coeftable(eu_dn_lw),
             eu_g5_c = coeftable(eu_g5_c), eu_g10_c = coeftable(eu_g10_c), eu_dn_c = coeftable(eu_dn_c),
             eu_g5_ns = coeftable(eu_g5_ns), eu_g10_ns = coeftable(eu_g10_ns),
             n = nobs(me_lw), n_ns = nobs(me_hist_ns), bins_mv = bins_mv),
        p_work("res_04_mv_horse_race.rds"))
cat("Saved slide_bins_mv.rds and res_04_mv_horse_race.rds.\n")
