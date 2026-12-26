# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/26_oos_diversion_horse_race.R
# Purpose: Out-of-sample continuing-share prediction horse race comparing pure
#          IIA, SIC2 nested logit, and Ledoit-Wolf mean-variance across focused
#          high-exposure holder portfolios (Appendix Table B.6).
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(duckdb); library(DBI); library(arrow); library(data.table)})

cat("=== 1. Selecting focused high-exposure holders (wj >= 1%, 20 <= N0 <= 150) ===\n")
pos <- setDT(read_parquet(p_work("pos.parquet")))
pos[, `:=`(x0 = ash0 * p0, x1 = ash1 * p0, is_exist = as.integer(ash0 > 0 & ash1 > 0))]

em <- setDT(read_parquet(p_work("ev_mend.parquet")))
ev <- setDT(read_parquet(p_work("ev.parquet")))[, .(eid, j, A = as.IDate(A))]

ex_h <- pos[is_exist == 1L & wj >= 0.01]
ex_h[, nh := .N, by = .(eid, f)]
ex_h <- ex_h[nh >= 20L & nh <= 150L]
ex_h <- merge(ex_h, em, by = "eid")
fe_sel <- unique(ex_h[, .(eid, f, m_end, wj, eqv0, nh)])
setorder(fe_sel, eid, f)
set.seed(42)
if (nrow(fe_sel) > 2000L) fe_sel <- fe_sel[sample(.N, 2000L)]
cat("Selected holder fund-deals:", nrow(fe_sel), "across", uniqueN(fe_sel$eid), "deals\n")

pos_sel <- merge(pos[is_exist == 1L], fe_sel[, .(eid, f, m_end)], by = c("eid", "f"))
rm(pos, ex_h); gc()

con <- db_connect()
ms_sic <- db_query(con, "
  SELECT permno, CAST(namedt AS DATE) AS d1, CAST(nameendt AS DATE) AS d2,
         CAST(siccd AS INTEGER) AS siccd
  FROM read_parquet('{WRDS}/crsp_a_stock/msenames/*.parquet')
  WHERE siccd IS NOT NULL AND siccd > 0
")
dbDisconnect(con, shutdown = TRUE)
ms_sic[, `:=`(d1 = as.IDate(d1), d2 = as.IDate(d2))]

ev_sub <- merge(ev[eid %in% unique(fe_sel$eid)], em, by = "eid")
ev_sub <- ms_sic[ev_sub, on = .(permno = j, d1 <= A, d2 >= A), mult = "last",
                 .(eid, j = permno, A, m_end, j_sic2 = siccd %/% 100L)]
pos_sel <- merge(pos_sel, ev_sub[, .(eid, j, A, j_sic2)], by = "eid")
k_sic <- unique(pos_sel[, .(eid, k, A)])
k_sic <- ms_sic[k_sic, on = .(permno = k, d1 <= A, d2 >= A), mult = "last",
                .(eid, k = permno, k_sic2 = siccd %/% 100L)]
pos_sel <- merge(pos_sel, k_sic, by = c("eid", "k"), all.x = TRUE)
pos_sel[, same_sic2 := as.integer(!is.na(j_sic2) & !is.na(k_sic2) & j_sic2 == k_sic2)]

need_k <- unique(rbind(pos_sel[, .(eid, permno = k)], ev_sub[, .(eid, permno = j)]))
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
rets_by_eid <- split(rets, by = "eid")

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
  (1 - delta) * S + delta * diag(mu, p)
}

cat("=== 2. Scoring out-of-sample continuing-share predictions ===\n")
setkey(pos_sel, eid, f)
fe_list <- split(pos_sel, by = c("eid", "f"), drop = TRUE)

score_list <- vector("list", length(fe_list))
for (idx in seq_along(fe_list)) {
  dt <- fe_list[[idx]]
  e_id <- dt$eid[1]; j_id <- dt$j[1]; wj_val <- dt$wj[1]; eqv0_val <- dt$eqv0[1]
  if (nrow(dt) < 15L) next
  X0 <- sum(dt$x0); X1 <- sum(dt$x1)
  if (X0 <= 0 || X1 <= 0) next

  rd <- rets_by_eid[[as.character(e_id)]]
  if (is.null(rd)) next
  wide <- dcast(rd[permno %in% c(j_id, dt$k)], mo ~ permno, value.var = "ret")
  j_col <- as.character(j_id)
  if (!(j_col %in% names(wide))) next
  wide <- wide[!is.na(get(j_col))]
  if (nrow(wide) < 36L) next
  k_cols  <- intersect(as.character(dt$k), names(wide))
  valid_k <- k_cols[vapply(k_cols, function(cc) sum(!is.na(wide[[cc]])) >= 36L, logical(1))]
  if (length(valid_k) < 15L) next

  mat <- as.matrix(wide[, c(j_col, valid_k), with = FALSE])
  cm  <- colMeans(mat, na.rm = TRUE)
  na_idx <- which(is.na(mat), arr.ind = TRUE)
  if (nrow(na_idx) > 0) mat[na_idx] <- cm[na_idx[, 2]]
  X <- sweep(mat, 2, colMeans(mat), "-")
  S_lw <- lw_cov(X)
  b_lw <- tryCatch(as.numeric(solve(S_lw[-1, -1, drop = FALSE], S_lw[-1, 1])), error = function(e) NULL)
  if (is.null(b_lw)) next

  m_idx   <- match(as.integer(valid_k), dt$k)
  v0_sub  <- dt$x0[m_idx] / sum(dt$x0[m_idx])
  v1_sub  <- dt$x1[m_idx] / sum(dt$x1[m_idx])
  dv_sub  <- v1_sub - v0_sub
  sic_sub <- dt$same_sic2[m_idx]
  w0_sub  <- dt$x0[m_idx] / eqv0_val

  dv_iia <- rep(0, length(dv_sub))
  w_mv   <- pmax(w0_sub + wj_val * b_lw, 0)
  dv_mv  <- (w_mv / sum(w_mv)) - v0_sub

  nl_pred <- function(sig) {
    w_g <- sum(w0_sub[sic_sub == 1L]); w_o <- sum(w0_sub[sic_sub == 0L])
    if (w_g <= 0 || w_o <= 0) return(dv_iia)
    add_g <- wj_val * (sig + (1 - sig) * w_g / (w_g + w_o))
    add_o <- wj_val * ((1 - sig) * w_o / (w_g + w_o))
    w_nl  <- w0_sub + ifelse(sic_sub == 1L, add_g * (w0_sub / w_g), add_o * (w0_sub / w_o))
    (w_nl / sum(w_nl)) - v0_sub
  }
  dv_nl3 <- nl_pred(0.3); dv_nl5 <- nl_pred(0.5); dv_nl7 <- nl_pred(0.7)

  l1  <- function(p) sum(abs(p - dv_sub))
  rms <- function(p) sqrt(mean((p - dv_sub)^2))

  score_list[[idx]] <- data.table(
    eid = e_id, f = dt$f[1], wj = wj_val, n_k = length(dv_sub),
    has_sic_peer = as.integer(sum(sic_sub) > 0L),
    l1_iia  = l1(dv_iia),  l1_nl3  = l1(dv_nl3),  l1_nl5  = l1(dv_nl5),  l1_nl7  = l1(dv_nl7),  l1_mv  = l1(dv_mv),
    rms_iia = rms(dv_iia), rms_nl3 = rms(dv_nl3), rms_nl5 = rms(dv_nl5), rms_nl7 = rms(dv_nl7), rms_mv = rms(dv_mv)
  )
}
sc <- rbindlist(score_list)

summarize_panel <- function(dt) {
  cols <- c("l1_iia", "l1_nl3", "l1_nl5", "l1_nl7", "l1_mv")
  rcols <- c("rms_iia", "rms_nl3", "rms_nl5", "rms_nl7", "rms_mv")
  lbls <- c("Pure IIA (Proportional)", "Nested Logit SIC2 (sig = 0.3)",
            "Nested Logit SIC2 (sig = 0.5)", "Nested Logit SIC2 (sig = 0.7)",
            "Mean-Variance (Ledoit-Wolf)")
  rbindlist(lapply(seq_along(cols), function(i) {
    v <- dt[[cols[i]]]; r <- dt[[rcols[i]]]; base <- dt$l1_iia
    data.table(
      model      = lbls[i],
      mean_l1    = 100 * mean(v),
      med_l1     = 100 * median(v),
      mean_rmse  = 10000 * mean(r),
      beat_iia   = if (i == 1L) NA_real_ else 100 * mean(v < base),
      t_vs_iia   = if (i == 1L) NA_real_ else as.numeric(t.test(v, base, paired = TRUE)$statistic),
      n_port     = nrow(dt)
    )
  }))
}

pa_all <- summarize_panel(sc)
pa_sic <- summarize_panel(sc[has_sic_peer == 1L])
cat("\n--- Panel A: All Focused High-Exposure Holders ---\n"); print(pa_all, digits = 3)
cat("\n--- Panel B: Subsample with >= 1 Same-SIC2 Peer ---\n"); print(pa_sic, digits = 3)

saveRDS(list(pa_all = pa_all, pa_sic = pa_sic, sc = sc), p_work("res_26_oos_horse_race.rds"))
cat("Saved", p_work("res_26_oos_horse_race.rds"), "\n")
