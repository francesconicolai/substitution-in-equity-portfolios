# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/21_slot_mechanism_and_stock_mergers.R
# Purpose: Appendix Table D.4 (tab:slot_mech) —
#          Panel A: Stake invariance of count refill (focused target holders),
#                   within-fund new-buy sizing (fund + deal FE), and quadratic
#                   takeover congestion at the fund-report level.
#          Panel B: Cash-free 100%-stock mergers (2002-2024) testing non-acquirer
#                   initiations when two slots collapse into one without cash
#                   (held vs. unheld acquirer, size-mandate fit, realized
#                   unabsorbed target stake OLS, and pre-deal 2SLS IV).
# ==============================================================================
source("code/00_config.R")
suppressMessages({library(duckdb); library(DBI); library(arrow); library(data.table); library(fixest)})
setFixest_nthreads(N_THREADS)
setFixest_estimation(lean = TRUE)
set.seed(SEED_MAIN)

t0_all <- proc.time()[3]
f2 <- as.data.table(read_parquet(p_work("flows2.parquet")))
con <- db_connect("iia.duckdb", read_only = TRUE)

# ==============================================================================
# PANEL A.1: Stake invariance of count refill (focused target holders)
# ==============================================================================
cat("\n=== PANEL A.1: STAKE INVARIANCE OF NEW INITIATIONS (FOCUSED HOLDERS) ===\n")
cnt <- db_query(con, "
  WITH base AS (
    SELECT a.eid, a.f, CAST(a.r0 AS DATE) AS r0, CAST(a.r1 AS DATE) AS r1,
           a.eqv0, a.nh0, a.wj, e.j
    FROM fea a JOIN ev e ON e.eid = a.eid
    WHERE a.eqv0 > 0 AND a.nh0 BETWEEN 20 AND 100 AND a.wj > 0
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
           count(CASE WHEN h0.k IS NOT NULL AND h1.k IS NULL AND h0.is_j = 0 THEN 1 END) AS n_oth_ex
    FROM h0_u h0
    FULL OUTER JOIN h1_u h1 ON h0.eid = h1.eid AND h0.f = h1.f AND h0.k = h1.k
    GROUP BY coalesce(h0.eid, h1.eid), coalesce(h0.f, h1.f)
  )
  SELECT b.eid, b.f, b.r0, b.r1, b.wj, j.nh0_exact, j.nh1_exact, j.n_ent, j.n_oth_ex
  FROM base b JOIN joined j ON j.eid = b.eid AND j.f = b.f
")

cnt <- merge(cnt, f2, by = c("eid", "f"))[!is.na(flow2)]
cnt[, `:=`(win_d = as.numeric(r1 - r0), dN = nh1_exact - nh0_exact,
           lnh0 = log(nh0_exact), wj_pct = wj * 100, slot_u = wj * nh0_exact)]
cnt <- cnt[q_cut(dN) & q_cut(n_ent) & q_cut(n_oth_ex) & q_cut(flow2) & q_cut(wj)]

m_wj      <- feols(n_ent    ~ wj_pct + flow2 + nh0_exact + lnh0 + win_d | eid + f, cnt, cluster = ~ eid + f)
m_slot    <- feols(n_ent    ~ slot_u + flow2 + nh0_exact + lnh0 + win_d | eid + f, cnt, cluster = ~ eid + f)
m_wj_dN   <- feols(dN       ~ wj_pct + flow2 + nh0_exact + lnh0 + win_d | eid + f, cnt, cluster = ~ eid + f)
m_slot_dN <- feols(dN       ~ slot_u + flow2 + nh0_exact + lnh0 + win_d | eid + f, cnt, cluster = ~ eid + f)
m_wj_ex   <- feols(n_oth_ex ~ wj_pct + flow2 + nh0_exact + lnh0 + win_d | eid + f, cnt, cluster = ~ eid + f)
m_slot_ex <- feols(n_oth_ex ~ slot_u + flow2 + nh0_exact + lnh0 + win_d | eid + f, cnt, cluster = ~ eid + f)
cat(sprintf("  n_ent    | wj_pct: %.3f (%.3f) | slot_u: %.3f (%.3f) | N = %d\n",
            coef(m_wj)[["wj_pct"]], se(m_wj)[["wj_pct"]], coef(m_slot)[["slot_u"]], se(m_slot)[["slot_u"]], nobs(m_wj)))
cat(sprintf("  dN       | wj_pct: %.3f (%.3f) | slot_u: %.3f (%.3f) | N = %d\n",
            coef(m_wj_dN)[["wj_pct"]], se(m_wj_dN)[["wj_pct"]], coef(m_slot_dN)[["slot_u"]], se(m_slot_dN)[["slot_u"]], nobs(m_wj_dN)))
cat(sprintf("  n_oth_ex | wj_pct: %.3f (%.3f) | slot_u: %.3f (%.3f) | N = %d\n",
            coef(m_wj_ex)[["wj_pct"]], se(m_wj_ex)[["wj_pct"]], coef(m_slot_ex)[["slot_u"]], se(m_slot_ex)[["slot_u"]], nobs(m_wj_ex)))

# ==============================================================================
# PANEL A.2: Within-fund new-buy sizing (adding fund FE alongside deal FE)
# ==============================================================================
cat("\n=== PANEL A.2: WITHIN-FUND NEW-BUY SIZING ===\n")
sz <- db_query(con, "
  WITH base AS (
    SELECT a.eid, a.f, CAST(a.r0 AS DATE) AS r0, CAST(a.r1 AS DATE) AS r1,
           a.eqv0, a.eqv1, a.nh0, a.wj
    FROM fea a
    WHERE a.wj > 0 AND a.eqv0 > 0 AND a.eqv1 > 0 AND a.nh0 >= 10
  ),
  new_w AS (
    SELECT b.eid, b.f, avg(h1.mv / b.eqv1) AS w_new_avg
    FROM base b
    JOIN h h1 ON h1.f = b.f AND CAST(h1.r AS DATE) = b.r1 AND h1.mv > 0
    LEFT JOIN h h0 ON h0.f = b.f AND CAST(h0.r AS DATE) = b.r0 AND h0.k = h1.k AND h0.mv > 0
    WHERE h0.k IS NULL
    GROUP BY b.eid, b.f
  ),
  fr_ord AS (
    SELECT f, CAST(r AS DATE) AS r, eqv,
           lag(CAST(r AS DATE)) OVER (PARTITION BY f ORDER BY CAST(r AS DATE)) AS r_prev
    FROM fr WHERE eqv > 0
  ),
  pre_ent AS (
    SELECT b.eid, b.f, avg(h1.mv / fr1.eqv) AS w_pre_avg
    FROM base b
    JOIN fr_ord fr1 ON fr1.f = b.f
      AND fr1.r < b.r0 AND fr1.r >= b.r0 - INTERVAL 365 DAY
      AND fr1.r_prev IS NOT NULL AND (fr1.r - fr1.r_prev) BETWEEN 1 AND 200
    JOIN h h1 ON h1.f = fr1.f AND CAST(h1.r AS DATE) = fr1.r AND h1.mv > 0
    LEFT JOIN h h0 ON h0.f = fr1.f AND CAST(h0.r AS DATE) = fr1.r_prev AND h0.k = h1.k AND h0.mv > 0
    WHERE h0.k IS NULL
    GROUP BY b.eid, b.f
  )
  SELECT b.eid, b.f, b.wj, nw.w_new_avg, pe.w_pre_avg
  FROM base b
  JOIN new_w nw ON nw.eid = b.eid AND nw.f = b.f
  JOIN pre_ent pe ON pe.eid = b.eid AND pe.f = b.f
")

sz[, `:=`(wj_p = wins(wj * 100), wpre_p = wins(w_pre_avg * 100), wnew_p = wins(w_new_avg * 100))]
m_sz_fe <- feols(wnew_p ~ wj_p + wpre_p | eid + f, sz, cluster = ~ eid + f)
cat(sprintf("  wpre_p: %.3f (%.3f) | wj_p: %.3f (%.3f) | N = %d\n",
            coef(m_sz_fe)[["wpre_p"]], se(m_sz_fe)[["wpre_p"]],
            coef(m_sz_fe)[["wj_p"]],   se(m_sz_fe)[["wj_p"]], nobs(m_sz_fe)))

# ==============================================================================
# PANEL A.3: Quadratic takeover congestion at the (f, r1) fund-report level
# ==============================================================================
cat("\n=== PANEL A.3: QUADRATIC TAKEOVER CONGESTION ===\n")
cong <- db_query(con, "
  SELECT a.f, CAST(a.r1 AS DATE) AS r1,
         count(DISTINCT CASE WHEN a.wj > 0 THEN a.eid END) AS n_lost,
         max(a.nh0) AS nh0, max(fr1.nh) - max(a.nh0) AS dN,
         min(a.eid) AS eid_ref
  FROM fea a
  JOIN fr fr1 ON fr1.f = a.f AND CAST(fr1.r AS DATE) = CAST(a.r1 AS DATE)
  WHERE a.nh0 >= 20
  GROUP BY a.f, CAST(a.r1 AS DATE)
")
cong <- merge(cong, f2, by.x = c("eid_ref", "f"), by.y = c("eid", "f"))[!is.na(flow2)]
cong[, `:=`(flow_c = wins(flow2, 0.01), nh0_w = wins(nh0, 0.01), lnh0 = log(nh0), n_lost2 = n_lost^2)]
m_cong <- feols(dN ~ n_lost + n_lost2 + flow_c + nh0_w + lnh0 | r1 + f, cong, cluster = ~ r1 + f)
cat(sprintf("  n_lost^2: %.4f (%.4f) | N = %d\n",
            coef(m_cong)[["n_lost2"]], se(m_cong)[["n_lost2"]], nobs(m_cong)))

# ==============================================================================
# PANEL B: Cash-free 100%-stock mergers (2002-2024)
# ==============================================================================
cat("\n=== PANEL B: CASH-FREE 100%%-STOCK MERGERS ===\n")
dbDisconnect(con, shutdown = TRUE)
con2 <- db_connect()

stk_ev <- db_query(con2, "
  WITH sdc AS (
    SELECT CAST(dateann AS DATE) AS ann_dt, CAST(dateeff AS DATE) AS eff_dt,
           substr(master_cusip, 1, 6) AS tcusip6, substr(acusip, 1, 6) AS acusip6,
           pct_stk, pct_cash
    FROM read_parquet('{WRDS}/tr_sdc_ma/wrds_ma_details/*.parquet')
    WHERE status = 'Completed' AND tpublic = 'Public'
      AND pct_stk = 100 AND (pct_cash IS NULL OR pct_cash = 0)
      AND CAST(dateann AS DATE) >= DATE '2002-01-01'
      AND CAST(dateeff AS DATE) <= DATE '2024-12-31'
      AND master_cusip IS NOT NULL AND acusip IS NOT NULL
  ),
  nc AS (
    SELECT DISTINCT permno, substr(ncusip, 1, 6) AS c6,
           min(CAST(namedt AS DATE)) AS d0, max(CAST(nameendt AS DATE)) AS d1
    FROM read_parquet('{WRDS}/crsp_a_stock/msenames/*.parquet')
    WHERE shrcd IN (10, 11) AND ncusip IS NOT NULL
    GROUP BY 1, 2
  ),
  dl AS (
    SELECT permno, CAST(dlstdt AS DATE) AS delist_dt, dlstcd
    FROM read_parquet('{WRDS}/crsp_a_stock/msedelist/*.parquet')
    WHERE dlstcd BETWEEN 200 AND 299
  ),
  dedup AS (
    SELECT nt.permno AS tgt, na.permno AS acq, s.ann_dt, dl.delist_dt
    FROM sdc s
    JOIN nc nt ON nt.c6 = s.tcusip6 AND s.ann_dt BETWEEN nt.d0 AND nt.d1
    JOIN nc na ON na.c6 = s.acusip6 AND s.ann_dt BETWEEN na.d0 AND na.d1
    JOIN dl    ON dl.permno = nt.permno AND dl.delist_dt BETWEEN s.ann_dt AND s.eff_dt + INTERVAL 90 DAY
    WHERE nt.permno <> na.permno
    QUALIFY row_number() OVER (PARTITION BY nt.permno, dl.delist_dt ORDER BY s.ann_dt, s.eff_dt, na.permno) = 1
  )
  SELECT row_number() OVER (ORDER BY ann_dt, tgt, acq, delist_dt) AS sid,
         tgt, acq, ann_dt, delist_dt
  FROM dedup
")
cat(sprintf("  Matched 100%%-stock mergers: %d deals\n", nrow(stk_ev)))

dbWriteTable(con2, "stk_ev", stk_ev, overwrite = TRUE)
db_exec(con2, sprintf("
  CREATE TABLE fr_stk AS
  SELECT f.f, CAST(f.r AS DATE) AS r, f.nh, f.eqv
  FROM read_parquet('%s') f
  SEMI JOIN read_parquet('%s') a ON a.f = f.f
  WHERE f.nh >= 20 AND f.eqv > 0;

  CREATE TABLE win_stk AS
  SELECT e.sid, e.tgt, e.acq, e.ann_dt, e.delist_dt, f0.f,
         max(f0.r) AS r0, min(f1.r) AS r1
  FROM stk_ev e
  JOIN fr_stk f0 ON f0.r <= e.ann_dt AND f0.r >= e.ann_dt - INTERVAL 180 DAY
  JOIN fr_stk f1 ON f1.f = f0.f AND f1.r > e.delist_dt AND f1.r <= e.delist_dt + INTERVAL 180 DAY
  GROUP BY 1, 2, 3, 4, 5, 6;

  CREATE TABLE fr_need AS
  SELECT DISTINCT f, r0 AS r FROM win_stk
  UNION
  SELECT DISTINCT f, r1 AS r FROM win_stk;

  CREATE TABLE h_stk AS
  SELECT h.f, CAST(h.r AS DATE) AS r, h.k, h.mv
  FROM read_parquet('%s') h
  SEMI JOIN fr_need fn ON fn.f = h.f AND fn.r = CAST(h.r AS DATE)
  WHERE h.mv > 0;

  CREATE TABLE base_stk AS
  SELECT w.*, f0.nh AS nh0, f1.nh AS nh1, f0.eqv AS eqv0,
         coalesce(ht.mv / f0.eqv, 0.0) AS wj,
         CASE WHEN ha0.mv > 0 THEN 1 ELSE 0 END AS held_acq0,
         coalesce(ha1.mv / f0.eqv, 0.0) AS w_acq1,
         coalesce(ha0.mv / f0.eqv, 0.0) AS w_acq0
  FROM win_stk w
  JOIN fr_stk f0 ON f0.f = w.f AND f0.r = w.r0
  JOIN fr_stk f1 ON f1.f = w.f AND f1.r = w.r1
  LEFT JOIN h_stk ht  ON ht.f  = w.f AND ht.r  = w.r0 AND ht.k  = w.tgt
  LEFT JOIN h_stk ha0 ON ha0.f = w.f AND ha0.r = w.r0 AND ha0.k = w.acq
  LEFT JOIN h_stk ha1 ON ha1.f = w.f AND ha1.r = w.r1 AND ha1.k = w.acq;

  CREATE TABLE keep_stk AS
  SELECT * FROM base_stk WHERE wj > 0
  UNION ALL
  SELECT * EXCLUDE (rn) FROM (
    SELECT *, row_number() OVER (PARTITION BY sid ORDER BY hash(f, sid)) AS rn
    FROM base_stk WHERE wj = 0
  ) WHERE rn <= 100;
", p_work("t_fr.parquet"), p_work("t_act.parquet"), p_work("t_h.parquet")))

stk_pan <- db_query(con2, sprintf("
  WITH ent_nonacq AS (
    SELECT k.sid, k.f,
           sum(CASE WHEN h0.k IS NULL AND h1.k <> k.acq THEN h1.mv ELSE 0 END) / k.eqv0 AS dol_ent_nonacq,
           sum(CASE WHEN h0.k IS NULL AND h1.k <> k.acq THEN 1 ELSE 0 END) AS n_ent_nonacq
    FROM keep_stk k
    JOIN h_stk h1 ON h1.f = k.f AND h1.r = k.r1
    LEFT JOIN h_stk h0 ON h0.f = k.f AND h0.r = k.r0 AND h0.k = h1.k
    GROUP BY 1, 2, k.eqv0
  ),
  oth_ex AS (
    SELECT k.sid, k.f,
           sum(CASE WHEN h1.k IS NULL AND h0.k <> k.tgt AND h0.k <> k.acq THEN 1 ELSE 0 END) AS n_oth_ex
    FROM keep_stk k
    JOIN h_stk h0 ON h0.f = k.f AND h0.r = k.r0
    LEFT JOIN h_stk h1 ON h1.f = k.f AND h1.r = k.r1 AND h1.k = h0.k
    GROUP BY 1, 2
  ),
  cq AS (
    SELECT permno AS k, year(CAST(mo AS DATE)) * 100 + month(CAST(mo AS DATE)) AS ym_i, q_lme AS q_me
    FROM read_parquet('%s')
    WHERE q_lme IS NOT NULL
  ),
  f_qme AS (
    SELECT k.sid, k.f, sum(h0.mv * c.q_me) / sum(h0.mv) AS fq_me
    FROM keep_stk k
    JOIN h_stk h0 ON h0.f = k.f AND h0.r = k.r0
    JOIN cq c ON c.k = h0.k AND c.ym_i = year(k.r0) * 100 + month(k.r0)
    GROUP BY 1, 2
  )
  SELECT k.*, coalesce(en.dol_ent_nonacq, 0.0) AS dol_ent_nonacq,
         coalesce(en.n_ent_nonacq, 0) AS n_ent_nonacq,
         coalesce(ox.n_oth_ex, 0) AS n_oth_ex,
         ca.q_me AS acq_qme, fq.fq_me
  FROM keep_stk k
  LEFT JOIN ent_nonacq en ON en.sid = k.sid AND en.f = k.f
  LEFT JOIN oth_ex ox ON ox.sid = k.sid AND ox.f = k.f
  LEFT JOIN cq ca ON ca.k = k.acq AND ca.ym_i = year(k.r0) * 100 + month(k.r0)
  LEFT JOIN f_qme fq ON fq.sid = k.sid AND fq.f = k.f
", p_work("char_q.parquet")))

stk_pan[, `:=`(
  dol_ent  = wins(dol_ent_nonacq, 0.01),
  dN       = nh1 - nh0,
  holder   = as.integer(wj > 0),
  lnh0     = log(nh0),
  win_d    = as.numeric(as.Date(r1) - as.Date(r0)),
  unabs    = pmax(0, wj - pmax(0, w_acq1 - w_acq0)),
  size_fit = as.integer(!is.na(acq_qme) & !is.na(fq_me) & abs(acq_qme - fq_me) <= 1)
)]
stk_pan[, `:=`(
  wj_held   = wj * held_acq0,
  wj_unheld = wj * (1L - held_acq0),
  wj_fit    = wj * size_fit,
  wj_nofit  = wj * (1L - size_fit),
  h_held    = holder * held_acq0,
  h_unheld  = holder * (1L - held_acq0)
)]

m_stk_held <- feols(dol_ent ~ wj_held + wj_unheld + held_acq0 + nh0 + lnh0 | sid + f, stk_pan, cluster = ~ sid + f)
m_stk_fit  <- feols(dol_ent ~ wj_fit + wj_nofit + size_fit + nh0 + lnh0 | sid + f, stk_pan[!is.na(acq_qme) & !is.na(fq_me)], cluster = ~ sid + f)
m_stk_ols  <- feols(dol_ent ~ unabs + nh0 + lnh0 | sid + f, stk_pan, cluster = ~ sid + f)
m_stk_iv   <- feols(dol_ent ~ nh0 + lnh0 | sid + f | unabs ~ wj_held + wj_unheld + wj_nofit,
                    stk_pan[!is.na(acq_qme) & !is.na(fq_me)], cluster = ~ sid + f)
foc_stk    <- stk_pan[nh0 >= 20 & nh0 <= 100]
m_stk_ex   <- feols(n_oth_ex     ~ h_held + h_unheld + held_acq0 + nh0 + lnh0 + win_d | sid + f, foc_stk, cluster = ~ sid + f)
m_stk_entc <- feols(n_ent_nonacq ~ h_held + h_unheld + held_acq0 + nh0 + lnh0 + win_d | sid + f, foc_stk, cluster = ~ sid + f)
m_stk_dN   <- feols(dN           ~ h_held + h_unheld + held_acq0 + nh0 + lnh0 + win_d | sid + f, foc_stk, cluster = ~ sid + f)

cat(sprintf("  Stock-merger N = %d (fit/IV N = %d; focused count N = %d)\n", nobs(m_stk_held), nobs(m_stk_fit), nobs(m_stk_ex)))
cat(sprintf("  (1) wj x held_acq0: %.3f (%.3f) | wj x unheld_acq0: %.3f (%.3f)\n",
            coef(m_stk_held)[["wj_held"]], se(m_stk_held)[["wj_held"]],
            coef(m_stk_held)[["wj_unheld"]], se(m_stk_held)[["wj_unheld"]]))
cat(sprintf("  (2) wj x size_fit:  %.3f (%.3f) | wj x no_fit: %.3f (%.3f)\n",
            coef(m_stk_fit)[["wj_fit"]], se(m_stk_fit)[["wj_fit"]],
            coef(m_stk_fit)[["wj_nofit"]], se(m_stk_fit)[["wj_nofit"]]))
cat(sprintf("  (3) unabsorbed OLS: %.3f (%.3f)\n", coef(m_stk_ols)[["unabs"]], se(m_stk_ols)[["unabs"]]))
cat(sprintf("  (4) unabsorbed IV:  %.3f (%.3f) | 1st-stage clustered Wald F = %.1f\n",
            coef(m_stk_iv)[["fit_unabs"]], se(m_stk_iv)[["fit_unabs"]],
            fitstat(m_stk_iv, "ivwald1")[[1]]$stat))
cat(sprintf("  (5) focused other exits: H*held = %.3f (%.3f) | H*unheld = %.3f (%.3f)\n",
            coef(m_stk_ex)[["h_held"]], se(m_stk_ex)[["h_held"]],
            coef(m_stk_ex)[["h_unheld"]], se(m_stk_ex)[["h_unheld"]]))
cat(sprintf("  (6) focused non-acq entries: H*held = %.3f (%.3f) | H*unheld = %.3f (%.3f)\n",
            coef(m_stk_entc)[["h_held"]], se(m_stk_entc)[["h_held"]],
            coef(m_stk_entc)[["h_unheld"]], se(m_stk_entc)[["h_unheld"]]))
cat(sprintf("  (7) focused net dN: H*held = %.3f (%.3f) | H*unheld = %.3f (%.3f)\n",
            coef(m_stk_dN)[["h_held"]], se(m_stk_dN)[["h_held"]],
            coef(m_stk_dN)[["h_unheld"]], se(m_stk_dN)[["h_unheld"]]))

dbDisconnect(con2, shutdown = TRUE)
saveRDS(list(
  panel_a = list(m_wj = coeftable(m_wj), m_slot = coeftable(m_slot),
                 m_wj_dN = coeftable(m_wj_dN), m_slot_dN = coeftable(m_slot_dN),
                 m_wj_ex = coeftable(m_wj_ex), m_slot_ex = coeftable(m_slot_ex),
                 m_sz_fe = coeftable(m_sz_fe), m_cong = coeftable(m_cong),
                 n_cnt = nobs(m_wj), n_sz = nobs(m_sz_fe), n_cong = nobs(m_cong)),
  panel_b = list(n_deals = nrow(stk_ev), n_obs = nobs(m_stk_held), n_fit = nobs(m_stk_fit),
                 n_foc = nobs(m_stk_ex), ivwald1 = fitstat(m_stk_iv, "ivwald1")[[1]]$stat,
                 m_stk_held = coeftable(m_stk_held), m_stk_fit = coeftable(m_stk_fit),
                 m_stk_ols = coeftable(m_stk_ols), m_stk_iv = coeftable(m_stk_iv),
                 m_stk_ex = coeftable(m_stk_ex), m_stk_entc = coeftable(m_stk_entc),
                 m_stk_dN = coeftable(m_stk_dN))
), p_work("res_21_slot_mech_and_stock.rds"))
cat(sprintf("Saved res_21_slot_mech_and_stock.rds in %.1fs.\n", proc.time()[3] - t0_all))
