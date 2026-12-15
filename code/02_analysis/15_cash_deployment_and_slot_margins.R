# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/15_cash_deployment_and_slot_margins.R
# Purpose: (1) Exact 4-way constant-p0 cash deployment (takeovers vs. inflows;
#              Slide m-cash, fig_cash_deployment.pdf);
#          (2) Exact holding-count identity dN = n_ent - n_oth_ex - n_tgt_ex
#              (Slides m-ext, a-extreg);
#          (3) New-position slot sizing w_new on w_j and w_med (Slides m-ext, a-extreg);
#          (4) Unheld entry cutoff: Lipper style-peer vs. payoff twin (Slides m-ext, a-extreg).
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(duckdb); library(DBI); library(arrow); library(data.table); library(fixest)})
setFixest_nthreads(N_THREADS)
setFixest_estimation(lean = TRUE)

## ---- 1. Exact 4-way dollar cash deployment (Slide m-cash) -------------------
cat("=== 1. EXACT 4-WAY DOLLAR CASH DEPLOYMENT ===\n")
pos <- setDT(read_parquet(p_work("pos.parquet")))
pos[, `:=`(
  dx       = (ash1 - ash0) * p0,
  is_exist = as.integer(ash0 > 0 & ash1 > 0),
  is_entry = as.integer(ash0 == 0 & ash1 > 0),
  is_exit  = as.integer(ash0 > 0 & ash1 == 0)
)]
agg <- pos[, .(
  eqv0      = eqv0[1],
  wj        = wj[1],
  net_tot   = sum(dx) / eqv0[1],
  net_exist = sum(dx * is_exist) / eqv0[1],
  net_entry = sum(dx * is_entry) / eqv0[1],
  net_exit  = sum(dx * is_exit)  / eqv0[1]
), by = .(eid, f)]
rm(pos); gc()

fea <- setDT(read_parquet(p_work("t_fea.parquet")))[, .(eid, f, r0 = as.Date(r0), r1 = as.Date(r1), nh0)]
f2  <- setDT(read_parquet(p_work("flows2.parquet")))[, .(eid, f, flow2)]
fa  <- merge(merge(agg, fea, by = c("eid", "f")), f2, by = c("eid", "f"))[!is.na(flow2) & eqv0 > 0 & nh0 >= 10]
fa[, `:=`(win_d = as.numeric(r1 - r0), lnh0 = log(nh0))]
fa <- fa[q_cut(net_tot) & q_cut(net_exist) & q_cut(net_entry) & q_cut(net_exit) & q_cut(flow2)]

m_tot <- feols(net_tot   ~ wj + flow2 + nh0 + lnh0 + win_d | eid + f, fa, cluster = ~ eid + f)
m_ex  <- feols(net_exist ~ wj + flow2 + nh0 + lnh0 + win_d | eid + f, fa, cluster = ~ eid + f)
m_ent <- feols(net_entry ~ wj + flow2 + nh0 + lnh0 + win_d | eid + f, fa, cluster = ~ eid + f)
m_ext <- feols(net_exit  ~ wj + flow2 + nh0 + lnh0 + win_d | eid + f, fa, cluster = ~ eid + f)

cats <- c("Buying new stocks", "Adding to existing stocks", "Fewer exits of other stocks", "Held in cash")
dt_dep <- rbind(
  data.table(cat = cats[1], src = "Cash from takeovers", est = coef(m_ent)[["wj"]] * 100,          se = se(m_ent)[["wj"]] * 100),
  data.table(cat = cats[1], src = "Cash from inflows",   est = coef(m_ent)[["flow2"]] * 100,       se = se(m_ent)[["flow2"]] * 100),
  data.table(cat = cats[2], src = "Cash from takeovers", est = coef(m_ex)[["wj"]] * 100,           se = se(m_ex)[["wj"]] * 100),
  data.table(cat = cats[2], src = "Cash from inflows",   est = coef(m_ex)[["flow2"]] * 100,        se = se(m_ex)[["flow2"]] * 100),
  data.table(cat = cats[3], src = "Cash from takeovers", est = coef(m_ext)[["wj"]] * 100,          se = se(m_ext)[["wj"]] * 100),
  data.table(cat = cats[3], src = "Cash from inflows",   est = coef(m_ext)[["flow2"]] * 100,       se = se(m_ext)[["flow2"]] * 100),
  data.table(cat = cats[4], src = "Cash from takeovers", est = (1 - coef(m_tot)[["wj"]]) * 100,    se = se(m_tot)[["wj"]] * 100),
  data.table(cat = cats[4], src = "Cash from inflows",   est = (1 - coef(m_tot)[["flow2"]]) * 100, se = se(m_tot)[["flow2"]] * 100)
)
print(dt_dep, digits = 3)

## ---- 1a. Positive-inflow vs. outflow split diagnostic -----------------------
fa[, `:=`(flow_pos = pmax(flow2, 0), flow_neg = pmin(flow2, 0))]
mp_tot <- feols(net_tot   ~ wj + flow_pos + flow_neg + nh0 + lnh0 + win_d | eid + f, fa, cluster = ~ eid + f)
mp_ent <- feols(net_entry ~ wj + flow_pos + flow_neg + nh0 + lnh0 + win_d | eid + f, fa, cluster = ~ eid + f)
mp_ex  <- feols(net_exist ~ wj + flow_pos + flow_neg + nh0 + lnh0 + win_d | eid + f, fa, cluster = ~ eid + f)
mp_ext <- feols(net_exit  ~ wj + flow_pos + flow_neg + nh0 + lnh0 + win_d | eid + f, fa, cluster = ~ eid + f)
ext_sh_fl_pos <- (coef(mp_ent)[["flow_pos"]] + coef(mp_ext)[["flow_pos"]]) / coef(mp_tot)[["flow_pos"]]
cat(sprintf("  Positive-inflow only (flow+): tot=%.1f, entry=%.1f, exist=%.1f, exit=%.1f | ext_share=%.1f%%\n",
            100*coef(mp_tot)[["flow_pos"]], 100*coef(mp_ent)[["flow_pos"]],
            100*coef(mp_ex)[["flow_pos"]], 100*coef(mp_ext)[["flow_pos"]], 100*ext_sh_fl_pos))

## ---- 1c. Discrete holder indicator alongside continuous wj ------------------
fa[, holder := as.integer(wj > 0)]
mh_tot  <- feols(net_tot   ~ wj + holder + flow2 + nh0 + lnh0 + win_d | eid + f, fa, cluster = ~ eid + f)
mh_ent  <- feols(net_entry ~ wj + holder + flow2 + nh0 + lnh0 + win_d | eid + f, fa, cluster = ~ eid + f)
mh_ex   <- feols(net_exist ~ wj + holder + flow2 + nh0 + lnh0 + win_d | eid + f, fa, cluster = ~ eid + f)
mh_ext  <- feols(net_exit  ~ wj + holder + flow2 + nh0 + lnh0 + win_d | eid + f, fa, cluster = ~ eid + f)
mh_only <- feols(net_entry ~ wj + flow2 + nh0 + lnh0 + win_d | eid + f, fa[holder == 1L], cluster = ~ eid + f)
cat(sprintf("  +Holder indicator: entry wj=%.3f(%.3f) H=%.4f(%.4f) | exist wj=%.3f(%.3f) H=%.4f(%.4f) | exit wj=%.3f(%.3f) H=%.4f(%.4f)\n",
            coef(mh_ent)[["wj"]], se(mh_ent)[["wj"]], coef(mh_ent)[["holder"]], se(mh_ent)[["holder"]],
            coef(mh_ex)[["wj"]],  se(mh_ex)[["wj"]],  coef(mh_ex)[["holder"]],  se(mh_ex)[["holder"]],
            coef(mh_ext)[["wj"]], se(mh_ext)[["wj"]], coef(mh_ext)[["holder"]], se(mh_ext)[["holder"]]))
cat(sprintf("  Holders-only net_entry on wj: %.3f (%.3f), N = %d\n",
            coef(mh_only)[["wj"]], se(mh_only)[["wj"]], nobs(mh_only)))
holder_check <- list(
  mh_tot = coeftable(mh_tot), mh_ent = coeftable(mh_ent),
  mh_ex  = coeftable(mh_ex),  mh_ext = coeftable(mh_ext),
  mh_only = coeftable(mh_only), n_hold = nobs(mh_only)
)
rm(mp_tot, mp_ent, mp_ex, mp_ext, mh_tot, mh_ent, mh_ex, mh_ext, mh_only)

## ---- 1b. Realized-cash-dollar robustness (adjusting w_j for takeover premium)
cat("\n=== 1b. REALIZED-CASH-DOLLAR DEPLOYMENT (ADJUSTED FOR TAKEOVER PREMIUM) ===\n")
con_dl <- db_connect()
dl_mult <- db_query(con_dl, sprintf("
  WITH ev AS (SELECT eid, j, CAST(A AS DATE) AS A, CAST(D AS DATE) AS D FROM read_parquet('%s')),
  msf AS (SELECT permno, CAST(mo AS DATE) AS mo, abs(prc) AS prc, cfacshr FROM read_parquet('%s') WHERE prc IS NOT NULL AND cfacshr > 0),
  dl AS (
    SELECT permno, CAST(dlstdt AS DATE) AS dlstdt,
           coalesce(CASE WHEN dlamt > 0 THEN dlamt END, CASE WHEN abs(dlprc) > 0 THEN abs(dlprc) END) AS cash_ps
    FROM read_parquet('{WRDS}/crsp_a_stock/msedelist/*.parquet')
    WHERE dlstcd BETWEEN 200 AND 299
  ),
  ev_dl AS (
    SELECT e.eid, e.j, e.D, dl.cash_ps,
           (SELECT m.cfacshr FROM msf m WHERE m.permno = e.j AND m.mo <= last_day(e.D) ORDER BY m.mo DESC LIMIT 1) AS cf_D
    FROM ev e
    JOIN dl ON dl.permno = e.j AND abs(dl.dlstdt - e.D) <= 31
    QUALIFY row_number() OVER (PARTITION BY e.eid ORDER BY abs(dl.dlstdt - e.D), dl.dlstdt, dl.cash_ps DESC) = 1
  ),
  f_r0 AS (
    SELECT DISTINCT eid, CAST(r0 AS DATE) AS r0 FROM read_parquet('%s')
  )
  SELECT fr.eid, fr.r0, ed.cash_ps, ed.cf_D, m0.prc AS prc0, m0.cfacshr AS cf0,
         (ed.cash_ps / ed.cf_D) / (m0.prc / m0.cfacshr) AS cash_mult
  FROM f_r0 fr
  JOIN ev_dl ed ON ed.eid = fr.eid
  JOIN msf m0 ON m0.permno = ed.j AND m0.mo = last_day(fr.r0)
  WHERE ed.cash_ps > 0 AND ed.cf_D > 0 AND m0.prc > 0
", p_work("ev.parquet"), p_work("t_msf.parquet"), p_work("t_fea.parquet")))
dbDisconnect(con_dl, shutdown = TRUE)

dl_mult <- dl_mult[is.finite(cash_mult) & cash_mult >= 0.5 & cash_mult <= 3.0]
med_mult <- median(dl_mult$cash_mult)
cat(sprintf("  Matched (eid, r0) cash multipliers: %d | Median gross mult = %.3f (implied premium = %.1f%%)\n",
            nrow(dl_mult), med_mult, (med_mult - 1) * 100))

fa_c <- merge(fa, dl_mult[, .(eid, r0, cash_mult)], by = c("eid", "r0"), all.x = TRUE)
fa_c[is.na(cash_mult), cash_mult := med_mult]
fa_c[, wj_cash := wj * cash_mult]

mc_tot <- feols(net_tot   ~ wj_cash + flow2 + nh0 + lnh0 + win_d | eid + f, fa_c, cluster = ~ eid + f)
mc_ex  <- feols(net_exist ~ wj_cash + flow2 + nh0 + lnh0 + win_d | eid + f, fa_c, cluster = ~ eid + f)
mc_ent <- feols(net_entry ~ wj_cash + flow2 + nh0 + lnh0 + win_d | eid + f, fa_c, cluster = ~ eid + f)
mc_ext <- feols(net_exit  ~ wj_cash + flow2 + nh0 + lnh0 + win_d | eid + f, fa_c, cluster = ~ eid + f)

dt_dep_cash <- rbind(
  data.table(cat = cats[1], src = "Cash from takeovers (realized $)", est = coef(mc_ent)[["wj_cash"]] * 100,       se = se(mc_ent)[["wj_cash"]] * 100),
  data.table(cat = cats[2], src = "Cash from takeovers (realized $)", est = coef(mc_ex)[["wj_cash"]] * 100,        se = se(mc_ex)[["wj_cash"]] * 100),
  data.table(cat = cats[3], src = "Cash from takeovers (realized $)", est = coef(mc_ext)[["wj_cash"]] * 100,       se = se(mc_ext)[["wj_cash"]] * 100),
  data.table(cat = cats[4], src = "Cash from takeovers (realized $)", est = (1 - coef(mc_tot)[["wj_cash"]]) * 100, se = se(mc_tot)[["wj_cash"]] * 100)
)
print(dt_dep_cash, digits = 3)
ext_sh_tk <- (coef(mc_ent)[["wj_cash"]] + coef(mc_ext)[["wj_cash"]]) / coef(mc_tot)[["wj_cash"]]
ext_sh_fl <- (coef(m_ent)[["flow2"]] + coef(m_ext)[["flow2"]]) / coef(m_tot)[["flow2"]]
cat(sprintf("  Within-equity extensive share: takeovers (realized $) = %.1f%% vs inflows = %.1f%%\n",
            100 * ext_sh_tk, 100 * ext_sh_fl))

saveRDS(list(n = nrow(fa), n_est = nobs(m_tot), dt_dep = dt_dep, dt_dep_cash = dt_dep_cash,
             med_cash_mult = med_mult, ext_sh_tk = ext_sh_tk, ext_sh_fl = ext_sh_fl,
             holder_check = holder_check),
        p_work("t_cash_deploy_exact.rds"))
n_cash_fa <- nrow(fa)
rm(agg, fa, fa_c, dl_mult, m_tot, m_ex, m_ent, m_ext, mc_tot, mc_ex, mc_ent, mc_ext); gc()

## ---- 2. Exact holding-count identity (focused 20 <= nh0 <= 100; Slides m-ext, a-extreg)
cat("\n=== 2. EXACT HOLDING-COUNT IDENTITY (20 <= nh0 <= 100) ===\n")
con <- db_connect("iia.duckdb", read_only = TRUE)

cnt <- db_query(con, "
  WITH base AS (
    SELECT a.eid, a.f, CAST(a.r0 AS DATE) AS r0, CAST(a.r1 AS DATE) AS r1,
           a.eqv0, a.nh0, a.wj, e.j
    FROM fea a JOIN ev e ON e.eid = a.eid
    WHERE a.eqv0 > 0 AND a.nh0 BETWEEN 20 AND 100
  ),
  h0_u AS (
    SELECT b.eid, b.f, h0.k, max(CASE WHEN h0.k = b.j THEN 1 ELSE 0 END) AS is_j
    FROM base b
    JOIN h h0 ON h0.f = b.f AND CAST(h0.r AS DATE) = b.r0 AND h0.mv > 0
    GROUP BY b.eid, b.f, h0.k
  ),
  h1_u AS (
    SELECT b.eid, b.f, h1.k
    FROM base b
    JOIN h h1 ON h1.f = b.f AND CAST(h1.r AS DATE) = b.r1 AND h1.mv > 0
    GROUP BY b.eid, b.f, h1.k
  ),
  joined AS (
    SELECT coalesce(h0.eid, h1.eid) AS eid, coalesce(h0.f, h1.f) AS f,
           count(CASE WHEN h0.k IS NOT NULL THEN 1 END) AS nh0_exact,
           count(CASE WHEN h1.k IS NOT NULL THEN 1 END) AS nh1_exact,
           count(CASE WHEN h0.k IS NULL AND h1.k IS NOT NULL THEN 1 END) AS n_ent,
           count(CASE WHEN h0.k IS NOT NULL AND h1.k IS NULL AND h0.is_j = 0 THEN 1 END) AS n_oth_ex,
           count(CASE WHEN h0.k IS NOT NULL AND h1.k IS NULL AND h0.is_j = 1 THEN 1 END) AS n_tgt_ex
    FROM h0_u h0
    FULL OUTER JOIN h1_u h1 ON h0.eid = h1.eid AND h0.f = h1.f AND h0.k = h1.k
    GROUP BY coalesce(h0.eid, h1.eid), coalesce(h0.f, h1.f)
  )
  SELECT b.eid, b.f, b.r0, b.r1, b.wj,
         j.nh0_exact, j.nh1_exact, j.n_ent, j.n_oth_ex, j.n_tgt_ex
  FROM base b JOIN joined j ON j.eid = b.eid AND j.f = b.f
")

cnt <- merge(cnt, f2, by = c("eid", "f"))[!is.na(flow2)]
cnt[, `:=`(holder = as.integer(wj > 0), win_d = as.numeric(r1 - r0),
           dN = nh1_exact - nh0_exact, lnh0 = log(nh0_exact))]
cnt <- cnt[q_cut(dN) & q_cut(n_ent) & q_cut(n_oth_ex) & q_cut(flow2)]

c_dN  <- feols(dN       ~ holder + flow2 + nh0_exact + lnh0 + win_d | eid + f, cnt, cluster = ~ eid + f)
c_ent <- feols(n_ent    ~ holder + flow2 + nh0_exact + lnh0 + win_d | eid + f, cnt, cluster = ~ eid + f)
c_ex  <- feols(n_oth_ex ~ holder + flow2 + nh0_exact + lnh0 + win_d | eid + f, cnt, cluster = ~ eid + f)
c_tgt <- feols(n_tgt_ex ~ holder + flow2 + nh0_exact + lnh0 + win_d | eid + f, cnt, cluster = ~ eid + f)
print(etable(c_dN, c_ent, c_ex, c_tgt, headers = c("dN", "n_ent", "n_oth_ex", "n_tgt_ex"), digits = 4))

## ---- 3. New-buy slot sizing: w_new on w_j and w_med (Slides m-ext, a-extreg)
cat("\n=== 3. NEW-BUY SLOT SIZING (HOLDERS WITH >= 1 ENTRY) ===\n")
size_dt <- db_query(con, "
  WITH base AS (
    SELECT a.eid, a.f, CAST(a.r0 AS DATE) AS r0, CAST(a.r1 AS DATE) AS r1,
           a.eqv0, a.eqv1, a.nh0, a.wj
    FROM fea a
    WHERE a.wj > 0 AND a.eqv0 > 0 AND a.eqv1 > 0 AND a.nh0 >= 10
  ),
  med_w AS (
    SELECT b.eid, b.f, median(h0.mv / b.eqv0) AS w_med0
    FROM base b
    JOIN h h0 ON h0.f = b.f AND CAST(h0.r AS DATE) = b.r0 AND h0.mv > 0
    GROUP BY b.eid, b.f
  ),
  new_w AS (
    SELECT b.eid, b.f, avg(h1.mv / b.eqv1) AS w_new_avg
    FROM base b
    JOIN h h1 ON h1.f = b.f AND CAST(h1.r AS DATE) = b.r1 AND h1.mv > 0
    LEFT JOIN h h0 ON h0.f = b.f AND CAST(h0.r AS DATE) = b.r0 AND h0.k = h1.k AND h0.mv > 0
    WHERE h0.k IS NULL
    GROUP BY b.eid, b.f
  )
  SELECT b.eid, b.f, b.wj, mw.w_med0, nw.w_new_avg
  FROM base b
  JOIN new_w nw ON nw.eid = b.eid AND nw.f = b.f
  JOIN med_w mw ON mw.eid = b.eid AND mw.f = b.f
")

size_dt[, `:=`(wj_p = wins(wj * 100), wmed_p = wins(w_med0 * 100), wavg_p = wins(w_new_avg * 100))]
m_size <- feols(wavg_p ~ wj_p + wmed_p | eid, size_dt, cluster = ~ eid + f)
print(etable(m_size, headers = "New-buy weight (%)", digits = 4))

## ---- 4. Unheld entry cutoff: Lipper style-peer vs. payoff twin (Slides m-ext, a-extreg)
cat("\n=== 4. UNHELD ENTRY CUTOFF: LIPPER PEER vs PAYOFF TWIN ===\n")
ze <- db_query(con, sprintf("
  WITH z AS (
    SELECT ze.eid, ze.f, ze.k, ze.wj, ze.entry, CAST(a.r0 AS DATE) AS r0, fa.lipper
    FROM read_parquet('%s') ze
    JOIN fea a ON a.eid = ze.eid AND a.f = ze.f
    LEFT JOIN read_parquet('%s') fa ON fa.f = ze.f
  ),
  lip_tot AS (
    SELECT a.eid, fa.lipper, count(DISTINCT a.f) AS n_lip_f
    FROM fea a JOIN read_parquet('%s') fa ON fa.f = a.f
    WHERE fa.lipper IS NOT NULL GROUP BY a.eid, fa.lipper
  ),
  lip_hold AS (
    SELECT a.eid, fa.lipper, h0.k, count(DISTINCT a.f) AS n_lip_hold
    FROM fea a JOIN read_parquet('%s') fa ON fa.f = a.f
    JOIN h h0 ON h0.f = a.f AND CAST(h0.r AS DATE) = CAST(a.r0 AS DATE) AND h0.mv > 0
    WHERE fa.lipper IS NOT NULL GROUP BY a.eid, fa.lipper, h0.k
  ),
  prev_h AS (
    SELECT DISTINCT z.eid, z.f, z.k, 1 AS prev_3y
    FROM z JOIN h hp ON hp.f = z.f AND hp.k = z.k AND hp.mv > 0
      AND CAST(hp.r AS DATE) < z.r0 AND CAST(hp.r AS DATE) >= z.r0 - INTERVAL 1095 DAY
  )
  SELECT z.eid, z.f, z.k, z.wj, z.entry,
         CASE WHEN lt.n_lip_f > 1 THEN coalesce(lh.n_lip_hold, 0) * 1.0 / (lt.n_lip_f - 1) ELSE NULL END AS peer_own,
         coalesce(ph.prev_3y, 0) AS prev_3y,
         rh.rho
  FROM z
  LEFT JOIN lip_tot lt ON lt.eid = z.eid AND lt.lipper = z.lipper
  LEFT JOIN lip_hold lh ON lh.eid = z.eid AND lh.lipper = z.lipper AND lh.k = z.k
  LEFT JOIN prev_h ph ON ph.eid = z.eid AND ph.f = z.f AND ph.k = z.k
  LEFT JOIN read_parquet('%s') rh ON rh.eid = z.eid AND rh.k = z.k
", p_work("zero_entry.parquet"), p_work("fattr.parquet"), p_work("fattr.parquet"),
   p_work("fattr.parquet"), p_work("rho_all.parquet")))
dbDisconnect(con, shutdown = TRUE)

ze[, `:=`(holder = as.integer(wj > 0), entry_bp = entry * 10000, fe = .GRP), by = .(eid, f)]
ze[, ek := .GRP, by = .(eid, k)]
ze[, q90_rho  := quantile(rho,      0.90, na.rm = TRUE), by = eid]
ze[, q90_peer := quantile(peer_own, 0.90, na.rm = TRUE), by = eid]
ze[, top_rho  := as.integer(!is.na(rho)      & rho      >= q90_rho)]
ze[, top_peer := as.integer(!is.na(peer_own) & peer_own >= q90_peer)]

ze_est <- ze[!is.na(peer_own) & !is.na(rho)]
base_rates <- c(
  all      = mean(ze_est$entry_bp),
  top_peer = mean(ze_est[top_peer == 1]$entry_bp),
  prev_3y  = mean(ze_est[prev_3y  == 1]$entry_bp),
  top_rho  = mean(ze_est[top_rho  == 1]$entry_bp)
)
cat("Baseline entry rates (bp):\n"); print(round(base_rates, 2))

m_entry <- feols(entry_bp ~ top_peer + prev_3y + holder:top_peer + holder:prev_3y + holder:top_rho | fe + ek,
                 ze_est, cluster = ~ eid + f)
print(etable(m_entry, headers = "Unheld entry (bp, within-deal deciles)", digits = 3))
rm(ze, ze_est); gc()

## ---- 4b. De novo unheld stock selection (excluding prior 3-year holdings) ---
cat("\n=== 4b. DE NOVO UNHELD STOCK SELECTION (EXCL. PRIOR 3Y HOLDINGS) ===\n")
con_dn <- db_connect("iia.duckdb", read_only = TRUE)
denovo <- db_query(con_dn, sprintf("
  WITH fa AS (SELECT f, lipper FROM read_parquet('%s') WHERE lipper IS NOT NULL),
       fea_s AS (
         SELECT a.eid, a.f, CAST(a.r0 AS DATE) AS r0, CAST(a.r1 AS DATE) AS r1,
                CASE WHEN a.wj > 0 THEN 1 ELSE 0 END AS holder, e.j, fa.lipper
         FROM fea a JOIN ev e ON e.eid = a.eid JOIN fa ON fa.f = a.f
         WHERE a.nh0 >= 20
       ),
       rho_d AS (SELECT eid, k, rho FROM read_parquet('%s') WHERE rho IS NOT NULL),
       h0_lip AS (
         SELECT a.eid, a.lipper, h0.k, count(DISTINCT a.f) AS n_peer_hold
         FROM fea_s a JOIN h h0 ON h0.f = a.f AND CAST(h0.r AS DATE) = a.r0 AND h0.mv > 0
         GROUP BY 1, 2, 3
       ),
       n_lip AS (SELECT eid, lipper, count(DISTINCT f) AS n_lip_f FROM fea_s GROUP BY 1, 2),
       held_3y AS (
         SELECT DISTINCT a.eid, a.f, hp.k
         FROM fea_s a JOIN h hp ON hp.f = a.f AND hp.mv > 0
           AND CAST(hp.r AS DATE) <= a.r0 AND CAST(hp.r AS DATE) >= a.r0 - INTERVAL 1095 DAY
       ),
       cand_pool AS (
         SELECT a.eid, a.f, a.r1, a.holder, rd.k, rd.rho,
                coalesce(hl.n_peer_hold, 0)::DOUBLE / nullif(nl.n_lip_f - 1, 0) AS peer_own,
                row_number() OVER (PARTITION BY a.eid, a.f ORDER BY hash(rd.k, a.eid, a.f)) AS rn
         FROM fea_s a
         JOIN rho_d rd ON rd.eid = a.eid AND rd.k <> a.j
         JOIN n_lip nl ON nl.eid = a.eid AND nl.lipper = a.lipper AND nl.n_lip_f > 1
         LEFT JOIN h0_lip hl ON hl.eid = a.eid AND hl.lipper = a.lipper AND hl.k = rd.k
         ANTI JOIN held_3y h3 ON h3.eid = a.eid AND h3.f = a.f AND h3.k = rd.k
       ),
       cand AS (SELECT * FROM cand_pool WHERE rn <= 40)
  SELECT c.eid, c.f, c.k, c.holder, c.rho, c.peer_own,
         CASE WHEN h1.k IS NOT NULL THEN 10000.0 ELSE 0.0 END AS entry_bp
  FROM cand c
  LEFT JOIN h h1 ON h1.f = c.f AND CAST(h1.r AS DATE) = c.r1 AND h1.k = c.k AND h1.mv > 0
", p_work("fattr.parquet"), p_work("rho_all.parquet")))
dbDisconnect(con_dn, shutdown = TRUE)

denovo[, `:=`(q90_peer = quantile(peer_own, 0.90, na.rm = TRUE),
              q90_rho  = quantile(rho,      0.90, na.rm = TRUE)), by = eid]
denovo[, `:=`(top_peer = as.integer(peer_own >= q90_peer & peer_own > 0),
              top_rho  = as.integer(rho >= q90_rho),
              fe = .GRP), by = .(eid, f)]
denovo[, ek := .GRP, by = .(eid, k)]
denovo_rates <- c(
  all      = mean(denovo$entry_bp),
  top_peer = mean(denovo[top_peer == 1L]$entry_bp),
  top_rho  = mean(denovo[top_rho  == 1L]$entry_bp)
)
cat(sprintf("De novo candidate rows = %d | Baseline entry rates (bp): all=%.2f, top_peer=%.2f, top_rho=%.2f\n",
            nrow(denovo), denovo_rates[["all"]], denovo_rates[["top_peer"]], denovo_rates[["top_rho"]]))
m_denovo <- feols(entry_bp ~ top_peer + holder:top_peer + holder:top_rho | fe + ek, denovo, cluster = ~ eid + f)
print(etable(m_denovo, headers = "De novo unheld entry (bp)", digits = 3))
cat(sprintf("De novo relative lifts: top_peer:holder = +%.1f%% | holder:top_rho = +%.1f%%\n",
            100 * coef(m_denovo)[["top_peer:holder"]] / denovo_rates[["top_peer"]],
            100 * coef(m_denovo)[["holder:top_rho"]]  / denovo_rates[["top_rho"]]))

## Refresh slide_fig_tables.rds dt_dep slot if it already exists
if (file.exists(p_work("slide_fig_tables.rds"))) {
  st <- readRDS(p_work("slide_fig_tables.rds"))
  st$dt_dep <- dt_dep
  saveRDS(st, p_work("slide_fig_tables.rds"))
}

saveRDS(list(
  n_cash       = n_cash_fa,
  dt_dep       = dt_dep,
  dt_dep_cash  = dt_dep_cash,
  holder_check = holder_check,
  med_mult     = med_mult,
  ext_sh_tk    = ext_sh_tk,
  ext_sh_fl    = ext_sh_fl,
  count        = list(dN = coeftable(c_dN), n_ent = coeftable(c_ent), n_ex = coeftable(c_ex), n_tgt = coeftable(c_tgt), n = nobs(c_dN)),
  sizing       = list(ct = coeftable(m_size), n = nobs(m_size)),
  entry        = list(ct = coeftable(m_entry), n = nobs(m_entry), base_rates = base_rates),
  denovo       = list(ct = coeftable(m_denovo), n_raw = nrow(denovo), n = nobs(m_denovo), base_rates = denovo_rates)
), p_work("res_15_cash_slot_margins.rds"))
cat("Saved res_15_cash_slot_margins.rds.\n")
