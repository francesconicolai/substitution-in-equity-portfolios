# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/03_oriv_and_ffn_bias.R
# Purpose: Split-window ORIV for phi (Slides m-mv, a-oriv) and exact translation
#          into FFN26 elasticity bias across 500 holder portfolios (Slides m-implic, a-oriv).
# ==============================================================================
source("code/00_config.R")
source("code/lib/bb.R")

suppressMessages({library(arrow); library(data.table); library(duckdb)})

cat("=== PART A: SPLIT-WINDOW ORIV FOR PHI WITH WINDOW-SPLIT CONTROLS ===\n")
d  <- setDT(read_parquet(p_work("main.parquet")))[!is.na(y)]
sh <- setDT(read_parquet(p_work("sim_half.parquet")))
ch <- setDT(read_parquet(p_work("covp_half.parquet")))
setnames(sh, names(sh), sub("^([AB])_(rho|cov12)$", "\\2_\\1", names(sh)))
setnames(ch, c("A", "B"), c("covp_A", "covp_B"))
d <- merge(d, sh, by = c("eid", "k"), all.x = TRUE)
d <- merge(d, ch, by = c("eid", "f", "k"), all.x = TRUE)

for (h in c("A", "B")) {
  c1h <- wins(d[[paste0("cov12_", h)]])
  c2h <- wins(d[[paste0("covp_", h)]])
  rh  <- d[[paste0("rho_", h)]]
  d[, (paste0("xj_", h))    := fifelse(wj > 0, wj * c1h, 0)]
  d[, (paste0("xp_", h))    := fifelse(wj > 0, wj * c2h, 0)]
  d[, (paste0("wj_rc_", h)) := fifelse(wj > 0 & !is.na(c2h), wj100 * wk0 * c2h, 0)]
  d[, (paste0("wrho_", h))  := fifelse(wj > 0 & !is.na(rh), wj100 * rh, 0)]
}

ev  <- setDT(read_parquet(p_work("ev.parquet")))[, .(eid, A = as.IDate(A), D = as.IDate(D))]
msf <- read_wrds_dt("crsp_a_stock/msf", col_select = c("permno", "date", "ret"))
msf <- msf[date >= as.IDate("2001-01-01") & !is.na(ret)][, mo := as.IDate(format(date, "%Y-%m-01"))]
ev[, `:=`(mA = as.IDate(format(A, "%Y-%m-01")), mD = as.IDate(format(D, "%Y-%m-01")))]
pk <- unique(d[, .(eid, k)])[ev, on = "eid", nomatch = 0L]
rk <- msf[pk, on = .(permno = k, mo >= mA, mo <= mD),
          .(eid = i.eid, k = i.k, rk = prod(1 + x.ret) - 1), by = .EACHI, nomatch = 0L][, .(eid, k, rk)]
rk[, rk := wins(rk)]
d <- merge(d, rk, by = c("eid", "k"), all.x = TRUE)

d[, `:=`(wk = wk0, lwk = log(wk0))]
d[, `:=`(wj_wk = wj100 * wk, wj_lwk = wj100 * lwk, wj_rk = wj100 * fifelse(is.na(rk), 0, rk))]
ctrl_ex     <- c("wk", "lwk", "wj_wk", "wj_lwk", "wj_rk")
ctrl_predet <- c("wk", "lwk", "wj_wk", "wj_lwk")

ds <- d[!is.na(xj_A) & !is.na(xj_B) & !is.na(xp_A) & !is.na(xp_B)]
fe <- c("fe", "ek")

iv_BA        <- bb_iv(ds, "y", c("xj_B", "xp_B", "wj_rc_B", ctrl_ex),
                      c("xj_B", "xp_B", "wj_rc_B"), c("xj_A", "xp_A", "wj_rc_A"), fe)
iv_AB        <- bb_iv(ds, "y", c("xj_A", "xp_A", "wj_rc_A", ctrl_ex),
                      c("xj_A", "xp_A", "wj_rc_A"), c("xj_B", "xp_B", "wj_rc_B"), fe)
iv_BA_predet <- bb_iv(ds, "y", c("xj_B", "xp_B", "wj_rc_B", ctrl_predet),
                      c("xj_B", "xp_B", "wj_rc_B"), c("xj_A", "xp_A", "wj_rc_A"), fe)
iv_AB_predet <- bb_iv(ds, "y", c("xj_A", "xp_A", "wj_rc_A", ctrl_predet),
                      c("xj_A", "xp_A", "wj_rc_A"), c("xj_B", "xp_B", "wj_rc_B"), fe)
iv_BA_noctrl <- bb_iv(ds, "y", c("xj_B", "xp_B"), c("xj_B", "xp_B"), c("xj_A", "xp_A"), fe)
iv_AB_noctrl <- bb_iv(ds, "y", c("xj_A", "xp_A"), c("xj_A", "xp_A"), c("xj_B", "xp_B"), fe)
iv_rho_BA_c  <- bb_iv(ds, "y", c("wrho_B", "wj_rc_B", ctrl_ex),
                      c("wrho_B", "wj_rc_B"), c("wrho_A", "wj_rc_A"), fe)
iv_rho_AB_c  <- bb_iv(ds, "y", c("wrho_A", "wj_rc_A", ctrl_ex),
                      c("wrho_A", "wj_rc_A"), c("wrho_B", "wj_rc_B"), fe)
iv_rho_BA_0  <- bb_iv(ds, "y", "wrho_B", "wrho_B", "wrho_A", fe)
iv_rho_AB_0  <- bb_iv(ds, "y", "wrho_A", "wrho_A", "wrho_B", fe)
ols_half_A   <- bb_ols(ds, "y", "wrho_A", fe)
ols_half_B   <- bb_ols(ds, "y", "wrho_B", fe)

oriv <- function(a, b, i) {
  x <- (a$draws[, i] + b$draws[, i]) / 2
  c(est = unname((a$b[i] + b$b[i]) / 2), sd = sd(x), quantile(x, c(.025, .975)))
}
OR <- rbind(
  xj_ctrl        = oriv(iv_BA, iv_AB, 1),
  xp_ctrl        = oriv(iv_BA, iv_AB, 2),
  xj_ctrl_predet = oriv(iv_BA_predet, iv_AB_predet, 1),
  xj_noctrl      = oriv(iv_BA_noctrl, iv_AB_noctrl, 1),
  rho_ctrl       = oriv(iv_rho_BA_c, iv_rho_AB_c, 1),
  rho_noctrl     = oriv(iv_rho_BA_0, iv_rho_AB_0, 1)
)
print(OR)
cat("30-month half A OLS:", bb_tab(ols_half_A)$est, "(", bb_tab(ols_half_A)$bb_sd, ") N =", nrow(ds), "\n")
cat("30-month half B OLS:", bb_tab(ols_half_B)$est, "(", bb_tab(ols_half_B)$bb_sd, ") N =", nrow(ds), "\n")

phi_oriv   <- unname(OR["xj_ctrl", "est"])
phi_ub     <- unname(OR["xj_ctrl", "97.5%"])
phi_noctrl <- unname(OR["xj_noctrl", "est"])

## Linearized full-diversion benchmark calibration (Section 3.1 & Table 3)
topw    <- d[wj > 0 & in_rand == TRUE, .(tw = sum(wk0 * top) / sum(wk0)), by = fe][, median(tw)]
gap_top <- d[wj > 0 & !is.na(c1) & !is.na(c2) & top == 1L, median(c1 - c2)]
phi_cal <- round((1 / topw) / gap_top)
cat(sprintf("Top-decile weight share = %.4f | median top-decile cov gap = %.4f | linearized phi_full = %d\n",
            topw, gap_top, phi_cal))

## Alternative correlation horizons & factor-implied correlation (Table B.4, Panel B)
cat("\n=== PART A.2: DAILY 252-DAY & FF3 FACTOR CORRELATIONS (TABLE B.4 PANEL B) ===\n")
em_f <- setDT(read_parquet(p_work("ev_mend.parquet")))
ev_f <- setDT(read_parquet(p_work("ev.parquet")))[, .(eid, j, A = as.Date(A))]
bt_f <- setDT(read_parquet(p_work("betas.parquet")))
om_f <- setDT(read_parquet(p_work("omega.parquet")))
bt_om <- merge(bt_f, om_f, by = "m_end")
bt_om[, tot_v := o11*bm^2 + o22*bs^2 + o33*bh^2 + 2*(o12*bm*bs + o13*bm*bh + o23*bs*bh) + s2]

ek_u  <- unique(d[, .(eid, k)])
ek_fm <- merge(merge(ek_u, merge(ev_f[, .(eid, j)], em_f, by = "eid"), by = "eid"),
               bt_om[tot_v > 0, .(m_end, j = permno, bmj = bm, bsj = bs, bhj = bh, vj = tot_v,
                                  o11, o12, o13, o22, o23, o33)], by = c("m_end", "j"))
ek_fm <- merge(ek_fm, bt_om[tot_v > 0, .(m_end, k = permno, bmk = bm, bsk = bs, bhk = bh, vk = tot_v)],
               by = c("m_end", "k"))
ek_fm[, rho_fm := (bmk*(o11*bmj + o12*bsj + o13*bhj) +
                   bsk*(o12*bmj + o22*bsj + o23*bhj) +
                   bhk*(o13*bmj + o23*bsj + o33*bhj)) / sqrt(vj * vk)]

need_p <- data.table(permno = sort(unique(c(ev_f$j, ek_u$k))))
con_d  <- db_connect()
duckdb_register(con_d, "np", need_p)
duckdb_register(con_d, "ev_r", ev_f)
duckdb_register(con_d, "ek_r", ek_u)
db_exec(con_d, "
  CREATE TABLE dsf_s AS
  SELECT d.permno::INTEGER AS permno, CAST(d.date AS DATE) AS dt, d.ret::DOUBLE AS ret
  FROM read_parquet('{WRDS}/crsp_a_stock/dsf/*.parquet') d
  SEMI JOIN np USING (permno)
  WHERE d.date >= DATE '2001-01-01' AND d.ret IS NOT NULL;
  CREATE TABLE cal AS SELECT dt, row_number() OVER (ORDER BY dt) AS rn FROM (SELECT DISTINCT dt FROM dsf_s);
  CREATE TABLE ev_w AS
  SELECT e.eid, e.j, e.A, c_hi.dt AS d_hi, c_lo.dt AS d_lo
  FROM ev_r e
  ASOF JOIN cal c_hi ON c_hi.dt < e.A
  JOIN cal c_lo ON c_lo.rn = greatest(c_hi.rn - 251, 1);
  CREATE TABLE ek_p AS SELECT * FROM ek_r;
")
eids_d   <- sort(unique(ek_u$eid))
chunks_d <- split(eids_d, ceiling(seq_along(eids_d) / 60))
out_d    <- vector("list", length(chunks_d))
for (i in seq_along(chunks_d)) {
  out_d[[i]] <- db_query(con_d, sprintf("
    WITH w  AS (SELECT * FROM ev_w WHERE eid IN (%s)),
         rj AS (SELECT w.eid, d.dt, d.ret AS rj FROM w JOIN dsf_s d ON d.permno = w.j AND d.dt BETWEEN w.d_lo AND w.d_hi)
    SELECT p.eid, p.k, corr(d.ret, rj.rj) AS rho_d, count(*) AS nd
    FROM ek_p p JOIN w ON w.eid = p.eid JOIN rj ON rj.eid = p.eid
    JOIN dsf_s d ON d.permno = p.k AND d.dt = rj.dt
    GROUP BY p.eid, p.k HAVING count(*) >= 126
  ", paste(chunks_d[[i]], collapse = ",")))
}
dbDisconnect(con_d, shutdown = TRUE)
sim_d <- rbindlist(out_d)[!is.na(rho_d)]

d_alt <- merge(d[, .(eid, f, k, wj, wj100, y, rho, fe, ek)], ek_fm[, .(eid, k, rho_fm)], by = c("eid", "k"), all.x = TRUE)
d_alt <- merge(d_alt, sim_d[, .(eid, k, rho_d)], by = c("eid", "k"), all.x = TRUE)
d_alt[, `:=`(wrho = wj100 * rho, wrho_fm = wj100 * rho_fm, wrho_d = wj100 * rho_d)]

ols_daily <- bb_ols(d_alt[!is.na(rho_d)],              "y", "wrho_d",  fe)
iv_daily  <- bb_iv(d_alt[!is.na(rho_d) & !is.na(rho)], "y", "wrho_d", "wrho_d", "wrho", fe)
ols_ff3   <- bb_ols(d_alt[!is.na(rho_fm)],             "y", "wrho_fm", fe)
cat("== daily_rho (252d OLS) ==\n");         print(bb_tab(ols_daily))
cat("== daily_iv (252d IV by 60m rho) ==\n"); print(bb_tab(iv_daily))
cat("== fm_rho (FF3 correlation OLS) ==\n"); print(bb_tab(ols_ff3))

alt_rho_tab <- rbind(
  cbind(spec = "daily_ols", bb_tab(ols_daily)),
  cbind(spec = "daily_iv",  bb_tab(iv_daily)),
  cbind(spec = "ff3_ols",   bb_tab(ols_ff3))
)

rm(d, ds, d_alt, sim_d, out_d, ek_u, ek_fm, bt_f, om_f, bt_om, em_f, ev_f, need_p,
   sh, ch, msf, pk, rk, iv_BA, iv_AB, iv_BA_predet, iv_AB_predet,
   iv_BA_noctrl, iv_AB_noctrl, iv_rho_BA_c, iv_rho_AB_c, iv_rho_BA_0, iv_rho_AB_0,
   ols_half_A, ols_half_B, ols_daily, iv_daily, ols_ff3); gc()

cat("\n=== PART B: FFN26 ELASTICITY BIAS ACROSS 500 HOLDER PORTFOLIOS ===\n")
fe_exp <- setDT(read_parquet(p_work("fe_exposure.parquet")))[wj > 0]
setorder(fe_exp, eid, f)
set.seed(42)
samp <- fe_exp[sample(.N, 500), .(eid, f, m_end, wj)]
ev_j <- setDT(read_parquet(p_work("ev.parquet")))[, .(eid, j)]
samp <- merge(samp, ev_j, by = "eid")

con <- db_connect()
duckdb_register(con, "samp", samp[, .(eid, f)])
pos <- db_query(con, sprintf(
  "SELECT p.eid, p.f, p.k, p.ash0 * p.p0 x0 FROM read_parquet('%s') p SEMI JOIN samp USING (eid, f) WHERE p.ash0 > 0 AND p.p0 > 0",
  p_work("pos.parquet")
))
dbDisconnect(con, shutdown = TRUE)

bt <- setDT(read_parquet(p_work("betas.parquet")))[, .(m_end, permno, bm = wins(bm), bs = wins(bs), bh = wins(bh), s2 = wins(s2))]
setkey(bt, m_end, permno)
om <- setDT(read_parquet(p_work("omega.parquet")))
setkey(pos, eid, f)

phis <- c(-0.37, 0, 2.86, 9.66, round(phi_oriv, 2), round(phi_ub, 2), round(phi_noctrl, 2), phi_cal)
res_list <- vector("list", nrow(samp))
for (idx in seq_len(nrow(samp))) {
  ei <- samp$eid[idx]; fi <- samp$f[idx]; me <- samp$m_end[idx]; ji <- samp$j[idx]; wji <- samp$wj[idx]
  pk <- pos[.(ei, fi), .(permno = k, x0), nomatch = 0L]
  if (nrow(pk) < 20 || nrow(pk) > 800) next
  w0 <- 0.02
  pk[, w := (1 - w0 - wji) * x0 / sum(x0)]
  df <- rbind(data.table(permno = ji, w = wji), pk[, .(permno, w)])
  df <- merge(df, bt[.(me)], by = "permno", all.x = FALSE)
  if (!ji %in% df$permno || nrow(df) < 20) next
  df <- df[order(permno != ji)]
  n  <- nrow(df)
  w  <- df$w
  B  <- as.matrix(df[, .(bm, bs, bh)])
  o  <- om[m_end == me]
  Om <- 12 * matrix(c(o$o11, o$o12, o$o13, o$o12, o$o22, o$o23, o$o13, o$o23, o$o33), 3, 3)
  s2 <- 12 * pmax(df$s2, 1e-6)
  Sigma <- B %*% Om %*% t(B) + diag(s2)

  sd_vec <- sqrt(pmax(diag(Sigma), 1e-12))
  corr_j <- Sigma[-1, 1] / (sd_vec[-1] * sd_vec[1])
  top10  <- corr_j >= quantile(corr_j, 0.90)

  g1   <- -w * w[1]; g1[1] <- w[1] * (1 - w[1])
  wSig <- drop(crossprod(w, Sigma))
  GSig <- sweep(Sigma, 1, w, "*") - outer(w, wSig)

  res_list[[idx]] <- rbindlist(lapply(phis, function(phi) {
    m1 <- if (phi == 0) g1 else solve(diag(n) + phi * GSig, g1)
    omitted_term <- phi * w[1] * sum(Sigma[1, ] * m1) / m1[1]
    ffn_bias_pct <- 100 * abs(1 - 1 / (1 + omitted_term))
    elast_ratio  <- m1[1] / g1[1]
    div_shares   <- (-m1[-1]) / sum(-m1[-1])
    top10_div    <- 100 * sum(div_shares[top10])
    data.table(phi = phi, elast_ratio = elast_ratio, top10_div = top10_div,
               ffn_bias_pct = ffn_bias_pct, wj = w[1], n = n)
  }))
}

ffn_res <- rbindlist(res_list)
ffn_sum <- ffn_res[, .(
  n_port           = .N,
  med_elast_ratio  = median(elast_ratio),
  med_top10_div    = median(top10_div),
  med_ffn_bias_pct = median(ffn_bias_pct),
  p90_ffn_bias_pct = quantile(ffn_bias_pct, 0.90)
), by = phi]
print(ffn_sum, digits = 4)

saveRDS(list(OR = OR, alt_rho_tab = alt_rho_tab, topw = topw, gap_top = gap_top,
             phi_cal = phi_cal, ffn_sum = ffn_sum),
        p_work("res_03_oriv_ffn.rds"))
