# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/19_global_country_currency_mandates.R
# Purpose: Country and currency nested IIA on global funds,
#          single-country vs. global mandates and cross-border new buys at
#          constant r0 USD prices/FX.
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(duckdb); library(DBI); library(arrow); library(data.table); library(fixest)})
setFixest_nthreads(N_THREADS)
setFixest_estimation(lean = TRUE)

con <- db_connect()

cat("=== 1. CLEAN WORLDWIDE CASH MERGER SAMPLE + SECURITY COUNTRY & CURRENCY ===\n")
db_exec(con, "
  CREATE TABLE sec_meta AS
  WITH ent_c AS (
    SELECT se.fsym_id, min(e.iso_country) AS ctry
    FROM read_parquet('{WRDS}/factset_common/sym_sec_entity/*.parquet') se
    JOIN read_parquet('{WRDS}/factset_common/sym_entity/*.parquet') e
      ON e.factset_entity_id = se.factset_entity_id
    WHERE e.iso_country IS NOT NULL AND trim(e.iso_country) != ''
    GROUP BY se.fsym_id
  ),
  cur_c AS (
    SELECT fsym_security_id AS fsym_id, mode(currency ORDER BY currency) AS curr
    FROM read_parquet('{WRDS}/factset_common/sym_coverage/*.parquet')
    WHERE fsym_security_id IS NOT NULL AND currency IS NOT NULL AND trim(currency) != ''
    GROUP BY fsym_security_id
  )
  SELECT coalesce(ec.fsym_id, cc.fsym_id) AS k, ec.ctry, cc.curr
  FROM ent_c ec FULL OUTER JOIN cur_c cc ON cc.fsym_id = ec.fsym_id;

  CREATE TABLE sdc_raw AS
  SELECT trim(target_sedol) AS sedol, substr(trim(master_cusip), 1, 6) AS cusip6,
         tnation, anation,
         CASE WHEN tnation = 'United States' THEN 1 ELSE 0 END AS is_us_deal,
         CASE WHEN anation IS NOT NULL AND trim(anation) != '' AND tnation != anation THEN 1 ELSE 0 END AS cross_border,
         CAST(dateann AS DATE) AS A, CAST(dateeff AS DATE) AS D
  FROM read_parquet('{WRDS}/tr_sdc_ma/wrds_ma_details/*.parquet')
  WHERE status = 'Completed' AND tpublic = 'Public'
    AND dateann IS NOT NULL AND dateeff IS NOT NULL
    AND CAST(dateeff AS DATE) BETWEEN DATE '2002-06-01' AND DATE '2024-12-31'
    AND date_diff('day', CAST(dateann AS DATE), CAST(dateeff AS DATE)) BETWEEN 0 AND 365
    AND form IN ('Merger', 'Acq. Rem. Int.', 'Acq. Maj. Int.')
    AND (pctacq >= 50 OR pctacq IS NULL)
    AND pct_cash = 100 AND (pct_stk = 0 OR pct_stk IS NULL);

  CREATE TABLE sedol_hits AS
  SELECT DISTINCT trim(sedol) AS sedol, fsym_id AS reg_id
  FROM read_parquet('{WRDS}/factset_common/sym_sedol/*.parquet')
  WHERE trim(sedol) IN (SELECT DISTINCT sedol FROM sdc_raw WHERE sedol IS NOT NULL);

  CREATE TABLE sedol_map AS
  SELECT sedol, fsym_id FROM (
    SELECT s.sedol, c.fsym_security_id AS fsym_id,
           row_number() OVER (
             PARTITION BY s.sedol
             ORDER BY CASE WHEN c.fsym_security_id = c.fsym_primary_equity_id THEN 0 ELSE 1 END,
                      CASE WHEN c.fref_security_type = 'SHARE' THEN 0 ELSE 1 END,
                      c.fsym_security_id
           ) AS rn
    FROM sedol_hits s JOIN read_parquet('{WRDS}/factset_common/sym_coverage/*.parquet') c ON c.fsym_regional_id = s.reg_id
    WHERE c.fsym_security_id IS NOT NULL
      AND c.fref_security_type IN ('SHARE', 'ADR', 'DR', 'GDR')
  ) t WHERE rn = 1;

  CREATE TABLE cusip_hits AS
  SELECT DISTINCT substr(trim(cusip), 1, 6) AS cusip6, fsym_id
  FROM read_parquet('{WRDS}/factset_common/sym_cusip/*.parquet')
  WHERE substr(trim(cusip), 1, 6) IN (SELECT DISTINCT cusip6 FROM sdc_raw WHERE cusip6 IS NOT NULL);

  CREATE TABLE cusip_map AS
  SELECT cusip6, fsym_id FROM (
    SELECT cusip6, sec_id AS fsym_id,
           row_number() OVER (PARTITION BY cusip6 ORDER BY is_prim, is_share, sec_id) AS rn
    FROM (
      SELECT h.cusip6, c.fsym_security_id AS sec_id,
             CASE WHEN c.fsym_security_id = c.fsym_primary_equity_id THEN 0 ELSE 1 END AS is_prim,
             CASE WHEN c.fref_security_type = 'SHARE' THEN 0 ELSE 1 END AS is_share
      FROM cusip_hits h
      JOIN read_parquet('{WRDS}/factset_common/sym_coverage/*.parquet') c ON c.fsym_security_id = h.fsym_id
      WHERE c.fsym_security_id IS NOT NULL
        AND c.fref_security_type IN ('SHARE', 'ADR', 'DR', 'GDR')
      UNION ALL
      SELECT h.cusip6, c.fsym_security_id AS sec_id,
             CASE WHEN c.fsym_security_id = c.fsym_primary_equity_id THEN 0 ELSE 1 END AS is_prim,
             CASE WHEN c.fref_security_type = 'SHARE' THEN 0 ELSE 1 END AS is_share
      FROM cusip_hits h
      JOIN read_parquet('{WRDS}/factset_common/sym_coverage/*.parquet') c ON c.fsym_regional_id = h.fsym_id
      WHERE c.fsym_security_id IS NOT NULL
        AND c.fref_security_type IN ('SHARE', 'ADR', 'DR', 'GDR')
    ) u
  ) t WHERE rn = 1;

  CREATE TABLE ev_g AS
  WITH m1 AS (
    SELECT s.tnation, s.anation, s.is_us_deal, s.cross_border, s.A, s.D,
           coalesce(sm.fsym_id, cm.fsym_id) AS j
    FROM sdc_raw s LEFT JOIN sedol_map sm ON sm.sedol = s.sedol LEFT JOIN cusip_map cm ON cm.cusip6 = s.cusip6
    WHERE coalesce(sm.fsym_id, cm.fsym_id) IS NOT NULL
  ),
  dedup AS (
    SELECT j, tnation, anation, is_us_deal, cross_border, A, D,
           row_number() OVER (PARTITION BY j ORDER BY D DESC, A DESC) AS rn FROM m1
  )
  SELECT row_number() OVER (ORDER BY d.D, d.j) AS eid,
         d.j, d.tnation, d.is_us_deal, d.cross_border, d.A, d.D,
         year(d.D) AS deal_yr, sm.ctry AS j_ctry, sm.curr AS j_curr
  FROM dedup d LEFT JOIN sec_meta sm ON sm.k = d.j
  WHERE d.rn = 1 AND sm.ctry IS NOT NULL AND sm.curr IS NOT NULL;
")

cat("=== 2. ACTIVE FUNDS, PRE-DEAL REVEALED MANDATES, AND CLEAN DELISTING FILTER ===\n")
db_exec(con, "
  CREATE TABLE act_f AS
  SELECT DISTINCT f.factset_fund_id AS f
  FROM read_parquet('{WRDS}/factset_own/own_ent_funds/*.parquet') f
  LEFT JOIN read_parquet('{WRDS}/factset_common/sym_entity/*.parquet') fn
    ON fn.factset_entity_id = f.factset_fund_id
  WHERE f.fund_type = 'OEF'
    AND (f.etf_type IS NULL OR trim(CAST(f.etf_type AS VARCHAR)) = '')
    AND coalesce(f.style, '') <> 'Index'
    AND NOT regexp_matches(upper(coalesce(fn.entity_proper_name, '')),
      'INDEX|INDX|IDX|ETF|SPDR|ISHARES|TRACKER|PASSIVE|MSCI |S&P 500|FTSE 100|EURO STOXX|TOPIX|NIKKEI 225')
    AND f.factset_fund_id NOT IN (
      SELECT DISTINCT factset_feeder_fund_id
      FROM read_parquet('{WRDS}/factset_own/own_ent_funds_feeder_master/*.parquet')
      WHERE factset_feeder_fund_id IS NOT NULL
    );

  CREATE TABLE h_g AS
  SELECT o.factset_fund_id AS f, CAST(o.report_date AS DATE) AS r, o.fsym_id AS k,
         sum(o.adj_holding) AS ash, sum(o.adj_mv) AS mv
  FROM read_parquet('{WRDS}/factset_own/own_fund_detail_eq/*.parquet') o
  JOIN act_f af ON af.f = o.factset_fund_id
  WHERE o.adj_holding > 0 AND o.adj_mv > 0 AND CAST(o.report_date AS DATE) >= DATE '2002-01-01'
  GROUP BY o.factset_fund_id, CAST(o.report_date AS DATE), o.fsym_id;

  CREATE TABLE fr_ctry AS
  SELECT h.f, h.r, sm.ctry, sum(h.mv) AS ctry_mv
  FROM h_g h JOIN sec_meta sm ON sm.k = h.k WHERE sm.ctry IS NOT NULL GROUP BY h.f, h.r, sm.ctry;

  CREATE TABLE fr_g AS
  WITH tot AS (SELECT f, r, count(*) AS nh, sum(mv) AS eqv FROM h_g GROUP BY f, r HAVING count(*) >= 20),
       mx  AS (SELECT f, r, max(ctry_mv) AS max_ctry_mv FROM fr_ctry GROUP BY f, r)
  SELECT t.f, t.r, t.nh, t.eqv, mx.max_ctry_mv / t.eqv AS top_ctry_sh
  FROM tot t JOIN mx ON mx.f = t.f AND mx.r = t.r;

  CREATE TABLE tgt_hold AS
  SELECT e.eid, e.j, e.j_ctry, e.j_curr, e.is_us_deal, e.cross_border, e.deal_yr, e.A, e.D,
         h0.f, max(h0.r) AS r0
  FROM ev_g e JOIN h_g h0 ON h0.k = e.j AND h0.r < e.A AND h0.r >= e.A - INTERVAL 180 DAY
  JOIN fr_g c0 ON c0.f = h0.f AND c0.r = h0.r
  GROUP BY 1, 2, 3, 4, 5, 6, 7, 8, 9, 10;

  CREATE TABLE hold_raw AS
  SELECT t.eid, t.f, t.j, t.j_ctry, t.j_curr, t.is_us_deal, t.cross_border, t.deal_yr,
         t.r0, min(c1.r) AS r1, c0.eqv AS eqv0, c0.nh AS nh0, c0.top_ctry_sh, h0.mv / c0.eqv AS wj
  FROM tgt_hold t
  JOIN fr_g c0 ON c0.f = t.f AND c0.r = t.r0
  JOIN h_g h0 ON h0.f = t.f AND h0.r = t.r0 AND h0.k = t.j
  JOIN fr_g c1 ON c1.f = t.f AND c1.r >= t.D AND c1.r <= t.D + INTERVAL 180 DAY
  GROUP BY 1, 2, 3, 4, 5, 6, 7, 8, 9, 11, 12, 13, 14
  HAVING date_diff('day', t.r0, min(c1.r)) <= 200;

  CREATE TABLE clean_ev AS
  SELECT h.eid, count(*) AS n_hold, avg(CASE WHEN h1.k IS NULL THEN 1.0 ELSE 0.0 END) AS exit_rate_j
  FROM hold_raw h LEFT JOIN h_g h1 ON h1.f = h.f AND h1.r = h.r1 AND h1.k = h.j
  GROUP BY h.eid HAVING count(*) >= 3 AND avg(CASE WHEN h1.k IS NULL THEN 1.0 ELSE 0.0 END) >= 0.80;

  CREATE TABLE nonhold_fe AS
  WITH cand AS (
    SELECT e.eid, c0.f, e.j, e.j_ctry, e.j_curr, e.is_us_deal, e.cross_border, e.deal_yr, max(c0.r) AS r0
    FROM clean_ev ce JOIN ev_g e ON e.eid = ce.eid
    JOIN fr_g c0 ON c0.r < e.A AND c0.r >= e.A - INTERVAL 180 DAY
    LEFT JOIN tgt_hold th ON th.eid = e.eid AND th.f = c0.f
    WHERE th.f IS NULL
    GROUP BY 1, 2, 3, 4, 5, 6, 7, 8
    QUALIFY row_number() OVER (PARTITION BY e.eid ORDER BY hash(c0.f, e.eid)) <= 25
  )
  SELECT cd.eid, cd.f, cd.j, cd.j_ctry, cd.j_curr, cd.is_us_deal, cd.cross_border, cd.deal_yr,
         cd.r0, min(c1.r) AS r1, c0.eqv AS eqv0, c0.nh AS nh0, c0.top_ctry_sh, 0.0 AS wj
  FROM cand cd JOIN ev_g e ON e.eid = cd.eid
  JOIN fr_g c0 ON c0.f = cd.f AND c0.r = cd.r0
  JOIN fr_g c1 ON c1.f = cd.f AND c1.r >= e.D AND c1.r <= e.D + INTERVAL 180 DAY
  GROUP BY 1, 2, 3, 4, 5, 6, 7, 8, 9, 11, 12, 13
  HAVING date_diff('day', cd.r0, min(c1.r)) <= 200;

  CREATE TABLE fe_g AS
  SELECT * FROM hold_raw SEMI JOIN clean_ev USING (eid) UNION ALL SELECT * FROM nonhold_fe;
")
ev_counts <- db_query(con, "SELECT count(*) AS n_clean, sum(e.cross_border) AS n_xborder FROM clean_ev ce JOIN ev_g e USING (eid)")
cat(sprintf("Clean worldwide cash deals: %d (cross-border: %d)\n", ev_counts$n_clean, ev_counts$n_xborder))

## ---- 3. Intensive margin: Country & currency nested IIA on global funds
cat("\n=== 3. COUNTRY & CURRENCY NESTED IIA (GLOBAL FUNDS top_ctry_sh <= 0.60) ===\n")
pan_int <- db_query(con, "
  SELECT a.eid, a.f, a.j_ctry, a.j_curr, a.is_us_deal, a.cross_border, a.deal_yr,
         a.wj * 100 AS wj100, h0.k, ln(h1.ash / h0.ash) AS y,
         CAST(sm.ctry = a.j_ctry AS INT) AS same_ctry,
         CAST(sm.curr = a.j_curr AS INT) AS same_curr
  FROM fe_g a
  JOIN h_g h0 ON h0.f = a.f AND h0.r = a.r0 AND h0.k != a.j
  JOIN h_g h1 ON h1.f = a.f AND h1.r = a.r1 AND h1.k = h0.k
  JOIN sec_meta sm ON sm.k = h0.k
  WHERE a.top_ctry_sh <= 0.60 AND a.nh0 <= 250
")
pan_int[, `:=`(y = wins(y), fe = .GRP, ctry_yr = paste0(j_ctry, "_", deal_yr)), by = .(eid, f)]
pan_int[, ek := .GRP, by = .(eid, k)]

m_ctry_all <- feols(y ~ wj100:same_ctry | fe + ek, pan_int, cluster = ~ eid + f)
m_ctry_cy  <- feols(y ~ wj100:same_ctry | fe + ek, pan_int, cluster = ~ ctry_yr)
m_ctry_nu  <- feols(y ~ wj100:same_ctry | fe + ek, pan_int[is_us_deal == 0], cluster = ~ eid + f)
m_ctry_cb  <- feols(y ~ wj100:same_ctry | fe + ek, pan_int[cross_border == 1], cluster = ~ eid + f)
m_both     <- feols(y ~ wj100:same_ctry + wj100:same_curr | fe + ek, pan_int, cluster = ~ eid + f)
print(etable(m_ctry_all, m_ctry_cy, m_ctry_nu, m_ctry_cb, m_both,
             headers = c("Ctry:All", "Ctry:CY", "Ctry:NonUS", "Ctry:XBorder", "Ctry+Curr"), digits = 4))
rm(pan_int); gc()

## ---- 4. Extensive margin at constant r0 USD prices & FX
cat("\n=== 4. MANDATES & CROSS-BORDER NEW BUYS AT CONSTANT r0 USD PRICES/FX ===\n")
ent_g <- db_query(con, "
  WITH base AS (SELECT * FROM fe_g WHERE top_ctry_sh >= 0.85 OR top_ctry_sh <= 0.60),
  pre_w AS (
    SELECT b.eid, b.f,
           sum(CASE WHEN sm.ctry = b.j_ctry THEN h0.mv ELSE 0 END) / nullif(sum(h0.mv), 0) AS pre_ctry_w,
           sum(CASE WHEN sm.curr = b.j_curr THEN h0.mv ELSE 0 END) / nullif(sum(h0.mv), 0) AS pre_curr_w
    FROM base b JOIN h_g h0 ON h0.f = b.f AND h0.r = b.r0 AND h0.k != b.j
    JOIN sec_meta sm ON sm.k = h0.k GROUP BY b.eid, b.f
  ),
  new_ent AS (
    SELECT b.eid, b.f, b.r0, b.j_ctry, b.j_curr, h1.k, h1.ash AS ash1, h1.mv AS mv1,
           sm.ctry AS k_ctry, sm.curr AS k_curr
    FROM base b JOIN h_g h1 ON h1.f = b.f AND h1.r = b.r1
    LEFT JOIN h_g h0 ON h0.f = b.f AND h0.r = b.r0 AND h0.k = h1.k
    JOIN sec_meta sm ON sm.k = h1.k WHERE h0.k IS NULL
  ),
  p0_need AS (SELECT DISTINCT k, r0 FROM new_ent),
  p0_usd AS (
    SELECT pn.k, pn.r0, arg_max(pr.adj_price, pr.price_date ORDER BY CAST(pr.price_date AS DATE), pr.adj_price) AS p0
    FROM p0_need pn
    JOIN read_parquet('{WRDS}/factset_own/own_sec_prices_eq/*.parquet') pr
      ON pr.fsym_id = pn.k AND CAST(pr.price_date AS DATE) <= pn.r0
      AND CAST(pr.price_date AS DATE) >= pn.r0 - INTERVAL 95 DAY AND pr.adj_price > 0
    GROUP BY pn.k, pn.r0
  ),
  ent_agg AS (
    SELECT ne.eid, ne.f,
           sum(CASE WHEN ne.k_ctry = ne.j_ctry THEN coalesce(ne.ash1 * p.p0, ne.mv1) ELSE 0 END) /
             nullif(sum(coalesce(ne.ash1 * p.p0, ne.mv1)), 0) AS ent_ctry_sh,
           sum(CASE WHEN ne.k_curr = ne.j_curr THEN coalesce(ne.ash1 * p.p0, ne.mv1) ELSE 0 END) /
             nullif(sum(coalesce(ne.ash1 * p.p0, ne.mv1)), 0) AS ent_curr_sh
    FROM new_ent ne LEFT JOIN p0_usd p ON p.k = ne.k AND p.r0 = ne.r0 GROUP BY ne.eid, ne.f
  )
  SELECT b.eid, b.f, b.j_ctry, b.is_us_deal, b.cross_border, b.deal_yr,
         b.r0, b.r1, b.nh0, b.top_ctry_sh, b.wj,
         pw.pre_ctry_w, pw.pre_curr_w, ea.ent_ctry_sh, ea.ent_curr_sh
  FROM base b JOIN pre_w pw ON pw.eid = b.eid AND pw.f = b.f JOIN ent_agg ea ON ea.eid = b.eid AND ea.f = b.f
")
dbDisconnect(con, shutdown = TRUE)

ent_g[, `:=`(
  holder      = as.integer(wj > 0),
  single_ctry = as.integer(top_ctry_sh >= 0.85),
  global_fund = as.integer(top_ctry_sh <= 0.60),
  win_d       = as.numeric(r1 - r0),
  lnh0        = log(nh0),
  ctry_yr     = paste0(j_ctry, "_", deal_yr),
  ex_ctry_ent = ent_ctry_sh - pre_ctry_w,
  ex_curr_ent = ent_curr_sh - pre_curr_w
)]

mandate_means <- ent_g[holder == 1, .(
  n = .N,
  pre_ctry_w  = mean(pre_ctry_w,  na.rm = TRUE),
  ent_ctry_sh = mean(ent_ctry_sh, na.rm = TRUE)
), by = .(mandate = fifelse(single_ctry == 1, "SingleCountry(>=85%)", "Global(<=60%)"))]
print(mandate_means, digits = 3)

m_ex_all  <- feols(ex_ctry_ent ~ I(holder * single_ctry) + I(holder * global_fund) + nh0 + lnh0 + win_d | eid + f,
                   ent_g, cluster = ~ eid + f)
m_ex_cy   <- feols(ex_ctry_ent ~ I(holder * single_ctry) + I(holder * global_fund) + nh0 + lnh0 + win_d | eid + f,
                   ent_g, cluster = ~ ctry_yr)
m_ex_cb   <- feols(ex_ctry_ent ~ holder + nh0 + lnh0 + win_d | eid + f,
                   ent_g[global_fund == 1 & cross_border == 1], cluster = ~ eid + f)
m_ex_curr <- feols(ex_curr_ent ~ holder + nh0 + lnh0 + win_d | eid + f,
                   ent_g[global_fund == 1], cluster = ~ eid + f)
print(etable(m_ex_all, m_ex_cy, m_ex_cb, m_ex_curr,
             headers = c("ExCtry(eid+f)", "ExCtry(CY)", "XBorder:Glob", "ExCurr:Glob"), digits = 4))

saveRDS(list(
  m_ctry_all = coeftable(m_ctry_all), m_ctry_cy = coeftable(m_ctry_cy),
  m_ctry_nu  = coeftable(m_ctry_nu),  m_ctry_cb = coeftable(m_ctry_cb),
  m_both     = coeftable(m_both),
  mandate_means = mandate_means,
  m_ex_all   = coeftable(m_ex_all),   m_ex_cy   = coeftable(m_ex_cy),
  m_ex_cb    = coeftable(m_ex_cb),    m_ex_curr = coeftable(m_ex_curr)
), p_work("res_19_global_country_currency.rds"))
cat("Saved res_19_global_country_currency.rds.\n")
