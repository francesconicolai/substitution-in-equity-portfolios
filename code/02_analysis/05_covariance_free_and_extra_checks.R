# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/05_covariance_free_and_extra_checks.R
# Purpose: (1) Covariance-free proportional scaling test with ek[wj] and ekl[wj]
#;
#          (2) Merton ICAPM macro state-variable hedging;
#          (3) Pushback checks on near-twins rho >= 0.70, 6-characteristic cosine,
#              and stock-level MSCI ESG similarity.
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(arrow); library(data.table); library(fixest); library(duckdb); library(lubridate)})
setFixest_nthreads(N_THREADS)
setFixest_estimation(lean = TRUE)

out <- list()

## ---- 1. Covariance-free cross-fund test: fe+ek, fe+ek[wj], and fe+ekl[wj] ---
cat("=== 1. COVARIANCE-FREE PROPORTIONAL SCALING (CONTINUING HOLDINGS, wj >= 0.5%) ===\n")
con_cf <- db_connect()
pos <- db_query(con_cf, sprintf("
  WITH p AS (
    SELECT eid, f, k, wj, eqv0, ash0, ash1, p0,
           ash0 * p0 AS x0,
           (ash1 - ash0) * p0 AS dx
    FROM read_parquet('%s')
    WHERE wj >= 0.005 AND eqv0 > 0 AND ash0 > 0
  ),
  fd AS (
    SELECT eid, f, sum(x0) AS X0, count(*) AS nh0,
           sum(CASE WHEN ash1 > 0 THEN x0 ELSE 0 END) AS X0_cont,
           sum(CASE WHEN ash1 > 0 THEN 1 ELSE 0 END) AS nh0_cont
    FROM p GROUP BY 1, 2
  )
  SELECT p.eid, p.f, p.k, p.wj,
         p.x0 / fd.X0 AS v,
         p.x0 / fd.X0_cont AS v_c,
         p.dx / p.eqv0 AS dw,
         fd.nh0, fd.nh0_cont
  FROM p JOIN fd USING (eid, f)
  WHERE fd.X0 > 0 AND fd.X0_cont > 0 AND fd.nh0 >= 10 AND p.ash1 > 0
", p_work("pos.parquet")))
dbDisconnect(con_cf, shutdown = TRUE)

f2 <- setDT(read_parquet(p_work("flows2.parquet")))[, .(eid, f, flow2)]
fa <- setDT(read_parquet(p_work("fattr.parquet")))[, .(f, lipper)]
pos <- merge(pos, f2, by = c("eid", "f"), all.x = TRUE)
pos <- merge(pos, fa, by = "f", all.x = TRUE)

pos[, `:=`(
  dw_w     = wins(dw, 0.01),
  flow_c   = fifelse(is.na(flow2), 0, wins(flow2, 0.01)),
  lv       = log(pmax(v, 1e-8)),
  lv_c     = log(pmax(v_c, 1e-8)),
  invNv_c  = v_c / nh0_cont,
  invNlv_c = log(pmax(v_c, 1e-8)) / nh0_cont
)]
pos[, `:=`(wj_v = wj * v, flow_v = flow_c * v,
           wjv_c = wj * v_c, flv_c = flow_c * v_c, fe = .GRP), by = .(eid, f)]
pos[, ek  := .GRP, by = .(eid, k)]
pos[, ekl := .GRP, by = .(eid, k, lipper)]
pos[, `:=`(n_ek = .N, sd_wj_ek = sd(wj)), by = ek]
pos_ek <- pos[n_ek >= 3 & !is.na(sd_wj_ek) & sd_wj_ek > 1e-4]

m_ek0 <- feols(dw_w ~ wj_v + v + flow_v | fe + ek, pos, cluster = ~ eid + f)
m_ek  <- feols(dw_w ~ wj_v + v + flow_v | fe + ek[wj], pos_ek, cluster = ~ eid + f, fixef.tol = 1e-5, fixef.iter = 500)
pos_l <- pos[!is.na(lipper)]
pos_l[, `:=`(n_ekl = .N, sd_wj_ekl = sd(wj)), by = ekl]
pos_l_ekl <- pos_l[n_ekl >= 3 & !is.na(sd_wj_ekl) & sd_wj_ekl > 1e-4]
m_ekl <- feols(dw_w ~ wj_v + v + flow_v | fe + ekl[wj], pos_l_ekl, cluster = ~ eid + f, fixef.tol = 1e-5, fixef.iter = 500)

# Nonlinear size and continuing-share specifications (Panel B of Table 4)
m_lv_1 <- feols(dw_w ~ wj_v + flow_v + v + lv | fe + ek, pos, cluster = ~ eid + f)
m_lv_2 <- feols(dw_w ~ wj_v + flow_v + v + lv | fe + ek[wj], pos_ek, cluster = ~ eid + f, fixef.tol = 1e-5, fixef.iter = 500)
m_lv_3 <- feols(dw_w ~ wj_v + flow_v + v + lv | fe + ekl[wj], pos_l_ekl, cluster = ~ eid + f, fixef.tol = 1e-5, fixef.iter = 500)

m_vc_1 <- feols(dw_w ~ wjv_c + flv_c + v_c + lv_c + invNv_c + invNlv_c | fe + ek, pos, cluster = ~ eid + f)
m_vc_2 <- feols(dw_w ~ wjv_c + flv_c + v_c + lv_c + invNv_c + invNlv_c | fe + ek[wj], pos_ek, cluster = ~ eid + f, fixef.tol = 1e-5, fixef.iter = 500)
m_vc_3 <- feols(dw_w ~ wjv_c + flv_c + v_c + lv_c + invNv_c + invNlv_c | fe + ekl[wj], pos_l_ekl, cluster = ~ eid + f, fixef.tol = 1e-5, fixef.iter = 500)
print(etable(m_ek0, m_ek, m_ekl, m_lv_1, m_lv_2, m_lv_3, m_vc_1, m_vc_2, m_vc_3, digits = 4))

# Pre-announcement placebo window (r_prev -> r0)
con_pre <- db_connect("iia.duckdb", read_only = TRUE)
pre_cf <- db_query(con_pre, "
  WITH fea_h AS (
    SELECT a.eid, a.f, CAST(a.r0 AS DATE) AS r0, a.wj, e.j
    FROM fea a JOIN ev e ON e.eid = a.eid WHERE a.wj >= 0.005 AND a.eqv0 > 0
  ),
  rprev AS (
    SELECT a.eid, a.f, max(CAST(fr.r AS DATE)) AS rp,
           arg_max(fr.eqv, CAST(fr.r AS DATE) ORDER BY CAST(fr.r AS DATE), fr.eqv) AS eqvp
    FROM fea_h a JOIN fr ON fr.f = a.f AND CAST(fr.r AS DATE) < a.r0 AND CAST(fr.r AS DATE) >= a.r0 - INTERVAL 200 DAY
    WHERE fr.eqv > 0 GROUP BY a.eid, a.f
  ),
  p_all AS (
    SELECT r.eid, r.f, a.wj, r.eqvp, hp.k, hp.ash AS ashp, coalesce(h0.ash, 0.0) AS ash0,
           abs(mp.prc) / nullif(mp.cfacshr, 0) AS pp
    FROM rprev r JOIN fea_h a ON a.eid = r.eid AND a.f = r.f
    JOIN h hp ON hp.f = r.f AND CAST(hp.r AS DATE) = r.rp AND hp.ash > 0
    LEFT JOIN h h0 ON h0.f = r.f AND CAST(h0.r AS DATE) = a.r0 AND h0.k = hp.k AND h0.ash > 0
    JOIN msf mp ON mp.permno = hp.k AND CAST(mp.mo AS DATE) = last_day(r.rp) AND abs(mp.prc) > 0 AND mp.cfacshr > 0
    WHERE hp.k <> a.j
  ),
  fd AS (
    SELECT eid, f, sum(ashp * pp) AS Xp, count(*) AS nhp,
           sum(CASE WHEN ash0 > 0 THEN ashp * pp ELSE 0 END) AS Xp_c,
           sum(CASE WHEN ash0 > 0 THEN 1 ELSE 0 END) AS nhp_c
    FROM p_all GROUP BY 1, 2
  )
  SELECT p.eid, p.f, p.k, p.wj, (p.ashp * p.pp) / fd.Xp AS vp, (p.ashp * p.pp) / fd.Xp_c AS vp_c,
         ((p.ash0 - p.ashp) * p.pp) / p.eqvp AS dwp, fd.nhp, fd.nhp_c
  FROM p_all p JOIN fd USING (eid, f)
  WHERE fd.Xp > 0 AND fd.Xp_c > 0 AND fd.nhp >= 10 AND p.ash0 > 0
")
dbDisconnect(con_pre, shutdown = TRUE)
pre_cf <- merge(pre_cf, fa, by = "f", all.x = TRUE)
pre_cf[, `:=`(dwp_w = wins(dwp, 0.01), wj_vp = wj * vp, lv_p = log(pmax(vp, 1e-8)),
              wjv_c = wj * vp_c, lv_c = log(pmax(vp_c, 1e-8)),
              invNv_c = vp_c / nhp_c, invNlv_c = log(pmax(vp_c, 1e-8)) / nhp_c)]
pre_cf[, fe := .GRP, by = .(eid, f)]
pre_cf[, ek := .GRP, by = .(eid, k)]
pre_cf[, ekl := .GRP, by = .(eid, k, lipper)]
pre_cf[, n_ek := .N, by = ek]
pre_l <- pre_cf[!is.na(lipper)]; pre_l[, n_ekl := .N, by = ekl]

p_vc_1 <- feols(dwp_w ~ wjv_c + vp_c + lv_c + invNv_c + invNlv_c | fe + ek, pre_cf, cluster = ~ eid + f)
p_vc_2 <- feols(dwp_w ~ wjv_c + vp_c + lv_c + invNv_c + invNlv_c | fe + ek[wj], pre_cf[n_ek >= 3], cluster = ~ eid + f, fixef.tol = 1e-4)
p_vc_3 <- feols(dwp_w ~ wjv_c + vp_c + lv_c + invNv_c + invNlv_c | fe + ekl[wj], pre_l[n_ekl >= 3], cluster = ~ eid + f, fixef.tol = 1e-4)
print(etable(p_vc_1, p_vc_2, p_vc_3, headers = c("Pre Col1", "Pre Col2", "Pre Col3"), digits = 4))

# Inline diagnostics cited in Section 3.2:
# (a) Within-position post-minus-pre difference under Column (2)
m_pp <- merge(pos[, .(eid, f, k, wj, dw_w, wjv_c, flv_c, v_c, lv_c, invNv_c, invNlv_c)],
              pre_cf[, .(eid, f, k, dwp_w)], by = c("eid", "f", "k"))
m_pp[, `:=`(dw_diff = dw_w - dwp_w, fe = .GRP), by = .(eid, f)]
m_pp[, ek := .GRP, by = .(eid, k)]
m_pp[, n_ek := .N, by = ek]
m_diff2 <- feols(dw_diff ~ wjv_c + flv_c + v_c + lv_c + invNv_c + invNlv_c | fe + ek[wj],
                 m_pp[n_ek >= 3], cluster = ~ eid + f, fixef.tol = 1e-4)
# (b) Adding predetermined N_{f,0}^{-1} v_{fk} to Panel A Column (2) (or Panel B Col 1/2)
pos_ek[, invN0_v := v / nh0]
m_ek_invN <- feols(dw_w ~ wj_v + v + lv + flow_v + invN0_v | fe + ek[wj],
                   pos_ek, cluster = ~ eid + f, fixef.tol = 1e-5, fixef.iter = 500)
m_vc1_invN0 <- feols(dw_w ~ wjv_c + flv_c + v_c + lv_c + I(v_c / nh0) + I(lv_c / nh0) | fe + ek[wj],
                     pos_ek, cluster = ~ eid + f, fixef.tol = 1e-5, fixef.iter = 500)
cat(sprintf("Post-minus-pre Col(2) wjv_c: %.4f (%.4f), N = %d\n",
            coef(m_diff2)[["wjv_c"]], se(m_diff2)[["wjv_c"]], nobs(m_diff2)))
cat(sprintf("Adding N_{f,0}^{-1} v_fk (Col 2): %.4f (%.4f) | cont-share w/ N0: %.4f (%.4f)\n",
            coef(m_ek_invN)[["wj_v"]], se(m_ek_invN)[["wj_v"]],
            coef(m_vc1_invN0)[["wjv_c"]], se(m_vc1_invN0)[["wjv_c"]]))

out$cov_free <- list(
  ek0  = c(b = coef(m_ek0)[["wj_v"]],   se = se(m_ek0)[["wj_v"]],   flow = coef(m_ek0)[["flow_v"]], flow_se = se(m_ek0)[["flow_v"]], n = nobs(m_ek0)),
  ek   = c(b = coef(m_ek)[["wj_v"]],    se = se(m_ek)[["wj_v"]],    flow = coef(m_ek)[["flow_v"]],  flow_se = se(m_ek)[["flow_v"]],  n = nobs(m_ek)),
  ekl  = c(b = coef(m_ekl)[["wj_v"]],   se = se(m_ekl)[["wj_v"]],   flow = coef(m_ekl)[["flow_v"]], flow_se = se(m_ekl)[["flow_v"]], n = nobs(m_ekl)),
  lv1  = c(b = coef(m_lv_1)[["wj_v"]],  se = se(m_lv_1)[["wj_v"]],  n = nobs(m_lv_1)),
  lv2  = c(b = coef(m_lv_2)[["wj_v"]],  se = se(m_lv_2)[["wj_v"]],  n = nobs(m_lv_2)),
  lv3  = c(b = coef(m_lv_3)[["wj_v"]],  se = se(m_lv_3)[["wj_v"]],  n = nobs(m_lv_3)),
  vc1  = c(b = coef(m_vc_1)[["wjv_c"]], se = se(m_vc_1)[["wjv_c"]], n = nobs(m_vc_1)),
  vc2  = c(b = coef(m_vc_2)[["wjv_c"]], se = se(m_vc_2)[["wjv_c"]], n = nobs(m_vc_2)),
  vc3  = c(b = coef(m_vc_3)[["wjv_c"]], se = se(m_vc_3)[["wjv_c"]], n = nobs(m_vc_3)),
  pre1 = c(b = coef(p_vc_1)[["wjv_c"]], se = se(p_vc_1)[["wjv_c"]], n = nobs(p_vc_1)),
  pre2 = c(b = coef(p_vc_2)[["wjv_c"]], se = se(p_vc_2)[["wjv_c"]], n = nobs(p_vc_2)),
  pre3 = c(b = coef(p_vc_3)[["wjv_c"]], se = se(p_vc_3)[["wjv_c"]], n = nobs(p_vc_3)),
  diff2 = c(b = coef(m_diff2)[["wjv_c"]], se = se(m_diff2)[["wjv_c"]], n = nobs(m_diff2)),
  ek_invN0 = c(b = coef(m_ek_invN)[["wj_v"]], se = se(m_ek_invN)[["wj_v"]], n = nobs(m_ek_invN))
)
rm(pos, pos_l, pre_cf, pre_l, m_pp, f2, fa, m_ek0, m_ek, m_ekl, m_lv_1, m_lv_2, m_lv_3,
   m_vc_1, m_vc_2, m_vc_3, p_vc_1, p_vc_2, p_vc_3, m_diff2, m_ek_invN, m_vc1_invN0); gc()

## ---- 2. Near-twins (rho >= 0.60 and rho >= 0.70) ---------
cat("\n=== 2. NEAR-TWINS (rho >= 0.60 and rho >= 0.70) ===\n")
mn <- setDT(read_parquet(p_work("main.parquet"),
                         col_select = c("eid", "f", "k", "wj", "wj100", "y", "rho", "fe", "ek")))[!is.na(y)]
mn[, `:=`(rho_60 = as.integer(rho >= 0.60), rho_70 = as.integer(rho >= 0.70))]
m_r60 <- feols(y ~ I(wj100 * rho_60) | fe + ek, mn, cluster = ~ eid + f)
m_r70 <- feols(y ~ I(wj100 * rho_70) | fe + ek, mn, cluster = ~ eid + f)
print(etable(m_r60, m_r70, headers = c("rho >= 0.60", "rho >= 0.70"), digits = 4))
out$near_twins60 <- c(b = coef(m_r60)[[1]], se = se(m_r60)[[1]],
                      n_hold_pairs = mn[wj > 0 & rho_60 == 1, .N], n = nobs(m_r60))
out$near_twins   <- c(b = coef(m_r70)[[1]], se = se(m_r70)[[1]],
                      n_hold_pairs = mn[wj > 0 & rho_70 == 1, .N], n = nobs(m_r70))
cat(sprintf("Holder pair counts: rho>=0.60 = %d | rho>=0.70 = %d\n",
            out$near_twins60[["n_hold_pairs"]], out$near_twins[["n_hold_pairs"]]))

## ---- 2b. High-spanning menus (top-quartile target R^2_j) --------------------
cat("\n=== 2b. HIGH-SPANNING MENUS (TOP-QUARTILE TARGET R2) ===\n")
fe_r2 <- setDT(read_parquet(p_work("fe_exposure.parquet"), col_select = c("eid", "f", "R2j")))
q75_r2 <- quantile(fe_r2$R2j, 0.75, na.rm = TRUE)
fe_r2[, hi_r2 := as.integer(!is.na(R2j) & R2j >= q75_r2)]
mn <- merge(mn, fe_r2[, .(eid, f, hi_r2)], by = c("eid", "f"), all.x = TRUE)
mn[is.na(hi_r2), hi_r2 := 0L]
m_span <- feols(y ~ I(wj100 * rho) + I(wj100 * rho * hi_r2) | fe + ek, mn, cluster = ~ eid + f)
print(etable(m_span, headers = "High-spanning R2", digits = 4))
out$high_span <- c(b = coef(m_span)[[2]], se = se(m_span)[[2]], n = nobs(m_span))
rm(fe_r2, m_span)

## ---- 3. 6-Characteristic cosine proximity ----------------
cat("\n=== 3. 6-CHARACTERISTIC COSINE PROXIMITY ===\n")
ev <- setDT(read_parquet(p_work("ev.parquet")))[, .(eid, j, A = as.Date(A))]
ev[, mo0 := ceiling_date(A %m-% months(1), "month") - days(1)]
mn <- merge(mn, ev[, .(eid, j, mo0)], by = "eid", all.x = TRUE)
ek_pairs <- unique(mn[, .(eid, j, k, mo0)])

cq <- setDT(read_parquet(p_work("char_q.parquet"),
                         col_select = c("permno", "mo", "q_lme", "q_bm", "q_op", "q_inv", "q_mom")))
cq[, mo := ceiling_date(as.Date(mo), "month") - days(1)]
bt <- setDT(read_parquet(p_work("betas.parquet"), col_select = c("permno", "m_end", "bm")))
bt[, mo := ceiling_date(as.Date(m_end), "month") - days(1)][, m_end := NULL]

ch <- merge(cq, bt, by = c("permno", "mo"), all.x = TRUE)[mo %in% unique(ev$mo0)]
char_cols <- c("q_lme", "q_bm", "q_op", "q_inv", "q_mom", "bm")
for (cc in char_cols) {
  ch[, (cc) := {
    x <- get(cc); s <- sd(x, na.rm = TRUE)
    if (is.na(s) || s == 0) NA_real_ else (x - mean(x, na.rm = TRUE)) / s
  }, by = mo]
}
ch <- ch[complete.cases(ch[, ..char_cols])]

ek_ch <- merge(ek_pairs, ch, by.x = c("j", "mo0"), by.y = c("permno", "mo"))
setnames(ek_ch, char_cols, paste0("j_", char_cols))
ek_ch <- merge(ek_ch, ch, by.x = c("k", "mo0"), by.y = c("permno", "mo"))
setnames(ek_ch, char_cols, paste0("k_", char_cols))

Jmat <- as.matrix(ek_ch[, paste0("j_", char_cols), with = FALSE])
Kmat <- as.matrix(ek_ch[, paste0("k_", char_cols), with = FALSE])
ek_ch[, char_cos := rowSums(Jmat * Kmat) / pmax(sqrt(rowSums(Jmat^2)) * sqrt(rowSums(Kmat^2)), 1e-8)]

mn_ch <- merge(mn, ek_ch[, .(eid, k, char_cos)], by = c("eid", "k"))
m_ch_cos <- feols(y ~ I(wj100 * char_cos) | fe + ek, mn_ch, cluster = ~ eid + f)
print(etable(m_ch_cos, headers = "6-Char Cosine (wj100)", digits = 4))
out$char_cos <- c(b = coef(m_ch_cos)[[1]], se = se(m_ch_cos)[[1]], n = nobs(m_ch_cos))
rm(cq, bt, ch, ek_ch, Jmat, Kmat, mn_ch, m_ch_cos); gc()

## ---- 4. Merton ICAPM macro state-variable hedging --------------
cat("\n=== 4. MERTON ICAPM MACRO STATE-VARIABLE HEDGING ===\n")
frb <- read_wrds_dt("frb_all/rates_monthly", col_select = c("date", "gs10", "tb3ms", "baa", "aaa"))
frb[, mo := ceiling_date(as.Date(date), "month") - days(1)]
frb <- frb[!is.na(gs10) & !is.na(tb3ms) & !is.na(baa) & !is.na(aaa)]
setorder(frb, mo)
frb <- frb[, .(gs10 = last(gs10), tb3ms = last(tb3ms), baa = last(baa), aaa = last(aaa)), by = mo]

cboe <- read_wrds_dt("cboe_all/cboe", col_select = c("date", "vix"))
cboe <- cboe[!is.na(vix) & vix > 0]
cboe[, mo := ceiling_date(as.Date(date), "month") - days(1)]
setorder(cboe, date)
vix_m <- cboe[, .(vix = last(vix)), by = mo]

mac <- merge(frb, vix_m, by = "mo")
setorder(mac, mo)
mac[, `:=`(term = gs10 - tb3ms, def = baa - aaa, lvix = log(vix))]
mac[, `:=`(d_gs10 = gs10 - shift(gs10), d_term = term - shift(term),
           d_def  = def  - shift(def),  d_lvix = lvix - shift(lvix))]
mcols <- c("d_gs10", "d_term", "d_def", "d_lvix")
mac <- mac[complete.cases(mac[, ..mcols])]
for (mc in mcols) mac[, (mc) := (get(mc) - mean(get(mc))) / sd(get(mc))]

msf <- setDT(read_parquet(p_work("t_msf.parquet"), col_select = c("permno", "mo", "ret")))
msf[, mo := ceiling_date(as.Date(mo), "month") - days(1)]
msf <- msf[!is.na(ret) & permno %in% unique(c(ek_pairs$j, ek_pairs$k))]
msf <- merge(msf, mac[, c("mo", mcols), with = FALSE], by = "mo")
setkey(msf, mo)

mos <- sort(unique(ek_pairs$mo0))
res_list <- vector("list", length(mos))
for (idx in seq_along(mos)) {
  m0 <- mos[idx]
  m_start <- ceiling_date(m0 %m-% months(59), "month") - days(1)
  sub_pairs <- ek_pairs[mo0 == m0]
  p_need <- unique(c(sub_pairs$j, sub_pairs$k))
  win <- msf[mo >= m_start & mo <= m0 & permno %in% p_need]
  if (nrow(win) == 0) next
  cnt <- win[, .N, by = permno][N >= 36]
  if (nrow(cnt) < 2) next
  win <- win[permno %in% cnt$permno]
  mac_w <- mac[mo >= m_start & mo <= m0, ..mcols]
  if (nrow(mac_w) < 36) next
  Om <- cov(as.matrix(mac_w))
  betas_m <- win[, {
    X <- cbind(1, d_gs10, d_term, d_def, d_lvix)
    b <- tryCatch(qr.solve(X, ret), error = function(e) rep(NA_real_, 5))
    list(b1 = b[2], b2 = b[3], b3 = b[4], b4 = b[5])
  }, by = permno]
  betas_m <- betas_m[complete.cases(betas_m)]
  if (nrow(betas_m) < 2) next
  sp <- merge(sub_pairs[, .(eid, j, k)], betas_m, by.x = "j", by.y = "permno")
  setnames(sp, c("b1", "b2", "b3", "b4"), c("jb1", "jb2", "jb3", "jb4"))
  sp <- merge(sp, betas_m, by.x = "k", by.y = "permno")
  setnames(sp, c("b1", "b2", "b3", "b4"), c("kb1", "kb2", "kb3", "kb4"))
  if (nrow(sp) == 0) next
  Bj <- as.matrix(sp[, .(jb1, jb2, jb3, jb4)])
  Bk <- as.matrix(sp[, .(kb1, kb2, kb3, kb4)])
  BjOm <- Bj %*% Om
  cov_jk <- rowSums(BjOm * Bk)
  var_j  <- pmax(rowSums(BjOm * Bj), 1e-12)
  var_k  <- pmax(rowSums((Bk %*% Om) * Bk), 1e-12)
  sp[, `:=`(icapm_cov = cov_jk, icapm_cos = cov_jk / sqrt(var_j * var_k))]
  res_list[[idx]] <- sp[, .(eid, k, icapm_cov, icapm_cos)]
}

ek_ic <- rbindlist(res_list)
ek_ic[, icapm_cov_z := {
  s <- sd(icapm_cov, na.rm = TRUE)
  if (is.na(s) || s == 0) NA_real_ else (icapm_cov - mean(icapm_cov, na.rm = TRUE)) / s
}, by = eid]
mn_ic <- merge(mn, ek_ic[, .(eid, k, icapm_cos, icapm_cov_z)], by = c("eid", "k"))
rk_ic <- mn_ic[!is.na(icapm_cov_z) & !is.na(rho),
               .(r_cov = cor(rho, icapm_cov_z, method = "spearman", use = "complete.obs"),
                 r_cos = cor(rho, icapm_cos,   method = "spearman", use = "complete.obs")),
               by = eid]
med_rk_cov <- median(rk_ic$r_cov, na.rm = TRUE)
med_rk_cos <- median(rk_ic$r_cos, na.rm = TRUE)
cat(sprintf("ICAPM median within-deal Spearman rank corr with rho: cov = %.3f | cos = %.3f\n",
            med_rk_cov, med_rk_cos))
m_ic_cos <- feols(y ~ I(wj100 * icapm_cos) | fe + ek, mn_ic, cluster = ~ eid + f)
m_ic_cov <- feols(y ~ I(wj100 * icapm_cov_z) | fe + ek, mn_ic[!is.na(icapm_cov_z)], cluster = ~ eid + f)
print(etable(m_ic_cos, m_ic_cov, headers = c("ICAPM corr", "ICAPM cov (std)"), digits = 4))
out$icapm     <- c(b = coef(m_ic_cos)[[1]], se = se(m_ic_cos)[[1]], rankcor = med_rk_cos, n = nobs(m_ic_cos))
out$icapm_cov <- c(b = coef(m_ic_cov)[[1]], se = se(m_ic_cov)[[1]], rankcor = med_rk_cov, n = nobs(m_ic_cov))
rm(mn, mn_ic, ek_ic, rk_ic, msf, mac, frb, cboe, vix_m, m_ic_cos, m_ic_cov); gc()

## ---- 5. Stock-level MSCI ESG similarity ------------------
cat("\n=== 5. STOCK-LEVEL MSCI ESG SIMILARITY ===\n")
con <- db_connect()
db_exec(con, sprintf("
  CREATE TABLE ev AS SELECT eid, j, date_trunc('month', CAST(A AS DATE)) - INTERVAL 1 DAY mo FROM read_parquet('%s');
  CREATE TABLE u_mo AS SELECT DISTINCT mo FROM ev;
  CREATE TABLE nm AS
  SELECT DISTINCT permno, substr(ncusip, 1, 6) c6, substr(cusip, 1, 6) hc6,
         CAST(namedt AS DATE) d0, CAST(nameendt AS DATE) d1
  FROM read_parquet('{WRDS}/crsp_a_stock/msenames/*.parquet')
  WHERE ncusip IS NOT NULL OR cusip IS NOT NULL;
  CREATE TABLE nm_hdr AS
  SELECT DISTINCT permno, hc6 FROM nm WHERE hc6 IS NOT NULL;
  CREATE TABLE esg_raw AS
  SELECT substr(issuer_cusip, 1, 6) c6, last_day(CAST(as_of_date AS DATE)) mo,
         avg(industry_adjusted_score) esg_ind
  FROM read_parquet('{WRDS}/msci_esg/msci_esg_ratings/*.parquet')
  WHERE issuer_cusip IS NOT NULL AND industry_adjusted_score IS NOT NULL
  GROUP BY 1, 2;
  CREATE TABLE esg_pm AS
  WITH m_hist AS (
    SELECT nm.permno, e.mo, avg(e.esg_ind) esg_ind
    FROM esg_raw e JOIN u_mo USING (mo)
    JOIN nm ON nm.c6 = e.c6 AND e.mo BETWEEN nm.d0 AND nm.d1
    GROUP BY 1, 2
  ),
  m_hdr AS (
    SELECT h.permno, e.mo, avg(e.esg_ind) esg_ind
    FROM esg_raw e JOIN u_mo USING (mo)
    JOIN nm_hdr h ON h.hc6 = e.c6
    LEFT JOIN m_hist mh ON mh.permno = h.permno AND mh.mo = e.mo
    WHERE mh.permno IS NULL
    GROUP BY 1, 2
  )
  SELECT * FROM m_hist UNION ALL SELECT * FROM m_hdr;
", p_work("ev.parquet")))

mn_esg <- db_query(con, sprintf("
  SELECT m.eid, m.f, m.k, m.wj100, m.y, m.fe, m.ek,
         ek.esg_ind esg_k, ej.esg_ind esg_j
  FROM read_parquet('%s') m
  JOIN ev USING (eid)
  JOIN esg_pm ek ON ek.permno = m.k AND ek.mo = ev.mo
  JOIN esg_pm ej ON ej.permno = ev.j AND ej.mo = ev.mo
  WHERE m.y IS NOT NULL
", p_work("main.parquet")))
dbDisconnect(con, shutdown = TRUE)

mn_esg[, esg_sim := -abs(esg_k - esg_j)]
mn_esg[, esg_sim_z := (esg_sim - mean(esg_sim)) / sd(esg_sim), by = eid]
m_esg <- feols(y ~ I(wj100 * esg_sim_z) | fe + ek, mn_esg, cluster = ~ eid + f)
print(etable(m_esg, headers = "MSCI ESG similarity (SD)", digits = 4))
out$esg <- c(b = coef(m_esg)[[1]], se = se(m_esg)[[1]], n = nobs(m_esg))

saveRDS(out, p_work("res_05_covfree_extra.rds"))
cat("Saved res_05_covfree_extra.rds.\n")
