# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/18_global_factset_mergers.R
# Purpose: Worldwide 100%-cash acquisition battery in FactSet Global Active
#          Mutual Funds across the 2x2 fund-domicile x target-location slices
#.
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(duckdb); library(DBI); library(arrow); library(data.table); library(fixest)})
setFixest_nthreads(N_THREADS)
setFixest_estimation(lean = TRUE)

con <- db_connect()

cat("=== 1. MATCHING WORLDWIDE 100%-CASH PUBLIC MERGERS (SDC -> FACTSET) ===\n")
db_exec(con, "
  CREATE TABLE sdc_raw AS
  SELECT trim(target_sedol) AS sedol,
         substr(trim(master_cusip), 1, 6) AS cusip6,
         tnation,
         CASE WHEN tnation = 'United States' THEN 1 ELSE 0 END AS is_us_deal,
         CAST(dateann AS DATE) AS A,
         CAST(dateeff AS DATE) AS D
  FROM read_parquet('{WRDS}/tr_sdc_ma/wrds_ma_details/*.parquet')
  WHERE status = 'Completed' AND tpublic = 'Public'
    AND dateann IS NOT NULL AND dateeff IS NOT NULL
    AND CAST(dateeff AS DATE) BETWEEN DATE '2002-06-01' AND DATE '2024-12-31'
    AND date_diff('day', CAST(dateann AS DATE), CAST(dateeff AS DATE)) BETWEEN 0 AND 365
    AND form IN ('Merger', 'Acq. Rem. Int.', 'Acq. Maj. Int.')
    AND (pctacq >= 50 OR pctacq IS NULL)
    AND pct_cash = 100;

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
    FROM sedol_hits s
    JOIN read_parquet('{WRDS}/factset_common/sym_coverage/*.parquet') c ON c.fsym_regional_id = s.reg_id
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
      FROM cusip_hits h JOIN read_parquet('{WRDS}/factset_common/sym_coverage/*.parquet') c ON c.fsym_security_id = h.fsym_id
      WHERE c.fsym_security_id IS NOT NULL
        AND c.fref_security_type IN ('SHARE', 'ADR', 'DR', 'GDR')
      UNION ALL
      SELECT h.cusip6, c.fsym_security_id AS sec_id,
             CASE WHEN c.fsym_security_id = c.fsym_primary_equity_id THEN 0 ELSE 1 END AS is_prim,
             CASE WHEN c.fref_security_type = 'SHARE' THEN 0 ELSE 1 END AS is_share
      FROM cusip_hits h JOIN read_parquet('{WRDS}/factset_common/sym_coverage/*.parquet') c ON c.fsym_regional_id = h.fsym_id
      WHERE c.fsym_security_id IS NOT NULL
        AND c.fref_security_type IN ('SHARE', 'ADR', 'DR', 'GDR')
    ) u
  ) t WHERE rn = 1;

  CREATE TABLE ev_glob AS
  WITH m1 AS (
    SELECT s.tnation, s.is_us_deal, s.A, s.D, coalesce(sm.fsym_id, cm.fsym_id) AS j
    FROM sdc_raw s
    LEFT JOIN sedol_map sm ON sm.sedol = s.sedol
    LEFT JOIN cusip_map cm ON cm.cusip6 = s.cusip6
    WHERE coalesce(sm.fsym_id, cm.fsym_id) IS NOT NULL
  ),
  dedup AS (
    SELECT j, tnation, is_us_deal, A, D,
           row_number() OVER (PARTITION BY j ORDER BY D DESC, A DESC) AS rn
    FROM m1
  )
  SELECT row_number() OVER (ORDER BY D, j) AS eid, j, tnation, is_us_deal, A, D
  FROM dedup WHERE rn = 1;
")

cat("=== 2. BUILDING FACTSET GLOBAL ACTIVE EQUITY FUND PANEL ===\n")
db_exec(con, "
  CREATE TABLE act_f AS
  SELECT DISTINCT f.factset_fund_id AS f,
         CASE WHEN se.iso_country = 'US' THEN 1 ELSE 0 END AS is_us_fund
  FROM read_parquet('{WRDS}/factset_own/own_ent_funds/*.parquet') f
  LEFT JOIN read_parquet('{WRDS}/factset_common/sym_entity/*.parquet') se
    ON se.factset_entity_id = f.factset_inst_entity_id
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

  CREATE TABLE h_glob AS
  SELECT o.factset_fund_id AS f, CAST(o.report_date AS DATE) AS r, o.fsym_id AS k,
         sum(o.adj_holding) AS ash, sum(o.adj_mv) AS mv
  FROM read_parquet('{WRDS}/factset_own/own_fund_detail_eq/*.parquet') o
  JOIN act_f af ON af.f = o.factset_fund_id
  WHERE o.adj_holding > 0 AND o.adj_mv > 0 AND CAST(o.report_date AS DATE) >= DATE '2002-01-01'
  GROUP BY o.factset_fund_id, CAST(o.report_date AS DATE), o.fsym_id;

  CREATE TABLE fr_glob AS
  SELECT f, r, count(*) AS nh, sum(mv) AS eqv FROM h_glob GROUP BY f, r HAVING count(*) >= 20;

  CREATE TABLE tgt_hold AS
  SELECT e.eid, e.j, e.is_us_deal, e.A, e.D, h0.f, max(h0.r) AS r0
  FROM ev_glob e
  JOIN h_glob h0 ON h0.k = e.j AND h0.r < e.A AND h0.r >= e.A - INTERVAL 180 DAY
  JOIN fr_glob c0 ON c0.f = h0.f AND c0.r = h0.r
  GROUP BY e.eid, e.j, e.is_us_deal, e.A, e.D, h0.f;

  CREATE TABLE hold_fe AS
  SELECT t.eid, t.f, t.j, t.is_us_deal, t.r0, min(c1.r) AS r1,
         c0.eqv AS eqv0, c0.nh AS nh0, h0.mv / c0.eqv AS wj
  FROM tgt_hold t
  JOIN fr_glob c0 ON c0.f = t.f AND c0.r = t.r0
  JOIN h_glob h0 ON h0.f = t.f AND h0.r = t.r0 AND h0.k = t.j
  JOIN fr_glob c1 ON c1.f = t.f AND c1.r >= t.D AND c1.r <= t.D + INTERVAL 180 DAY
  GROUP BY t.eid, t.f, t.j, t.is_us_deal, t.r0, c0.eqv, c0.nh, h0.mv;

  CREATE TABLE active_ev AS SELECT eid, count(*) AS n_hold FROM hold_fe GROUP BY eid HAVING count(*) >= 3;

  CREATE TABLE nonhold_fe AS
  WITH cand AS (
    SELECT e.eid, c0.f, e.j, e.is_us_deal, max(c0.r) AS r0
    FROM active_ev ae JOIN ev_glob e ON e.eid = ae.eid
    JOIN fr_glob c0 ON c0.r < e.A AND c0.r >= e.A - INTERVAL 180 DAY
    LEFT JOIN tgt_hold th ON th.eid = e.eid AND th.f = c0.f
    WHERE th.f IS NULL
    GROUP BY e.eid, c0.f, e.j, e.is_us_deal
    QUALIFY row_number() OVER (PARTITION BY e.eid ORDER BY hash(c0.f, e.eid)) <= 30
  )
  SELECT cd.eid, cd.f, cd.j, cd.is_us_deal, cd.r0, min(c1.r) AS r1,
         c0.eqv AS eqv0, c0.nh AS nh0, 0.0 AS wj
  FROM cand cd
  JOIN ev_glob e ON e.eid = cd.eid
  JOIN fr_glob c0 ON c0.f = cd.f AND c0.r = cd.r0
  JOIN fr_glob c1 ON c1.f = cd.f AND c1.r >= e.D AND c1.r <= e.D + INTERVAL 180 DAY
  GROUP BY cd.eid, cd.f, cd.j, cd.is_us_deal, cd.r0, c0.eqv, c0.nh;

  CREATE TABLE fe_glob AS
  SELECT u.*, af.is_us_fund
  FROM (SELECT h.* FROM hold_fe h SEMI JOIN active_ev USING (eid) UNION ALL SELECT * FROM nonhold_fe) u
  JOIN act_f af ON af.f = u.f;
")

cat("=== 3. GLOBAL RETURN CORRELATIONS & INTENSIVE MARGIN ===\n")
db_exec(con, "
  CREATE TABLE need_sec AS
  SELECT DISTINCT j AS k FROM fe_glob
  UNION
  SELECT DISTINCT h0.k FROM fe_glob a JOIN h_glob h0 ON h0.f = a.f AND h0.r = a.r0;

  CREATE TABLE fs_ret AS
  WITH p AS (
    SELECT pr.fsym_id AS k, CAST(pr.price_date AS DATE) AS dt, pr.adj_price AS prc,
           lag(pr.adj_price) OVER (PARTITION BY pr.fsym_id ORDER BY CAST(pr.price_date AS DATE)) AS prc_lag,
           date_diff('day', lag(CAST(pr.price_date AS DATE)) OVER (PARTITION BY pr.fsym_id ORDER BY CAST(pr.price_date AS DATE)), CAST(pr.price_date AS DATE)) AS dgap
    FROM read_parquet('{WRDS}/factset_own/own_sec_prices_eq/*.parquet') pr
    SEMI JOIN need_sec ns ON ns.k = pr.fsym_id
    WHERE pr.adj_price > 0
  )
  SELECT k, dt, ln(prc / prc_lag) AS ret
  FROM p WHERE prc_lag > 0 AND dgap BETWEEN 20 AND 100 AND abs(ln(prc / prc_lag)) < 2.0;

  CREATE TABLE ek_pairs AS
  SELECT DISTINCT a.eid, a.j, e.A, h0.k
  FROM fe_glob a JOIN ev_glob e ON e.eid = a.eid
  JOIN h_glob h0 ON h0.f = a.f AND h0.r = a.r0 AND h0.k != a.j;

  CREATE TABLE rho_glob AS
  SELECT p.eid, p.k, corr(rj.ret, rk.ret) AS rho
  FROM ek_pairs p
  JOIN fs_ret rj ON rj.k = p.j AND rj.dt < p.A AND rj.dt >= p.A - INTERVAL 5 YEAR
  JOIN fs_ret rk ON rk.k = p.k AND rk.dt = rj.dt
  GROUP BY p.eid, p.k
  HAVING count(*) >= 16 AND corr(rj.ret, rk.ret) IS NOT NULL;
")

pan <- db_query(con, "
  SELECT a.eid, a.f, a.is_us_deal, a.is_us_fund, a.wj * 100 AS wj100,
         h0.k, ln(h1.ash / h0.ash) AS y, rg.rho
  FROM fe_glob a
  JOIN h_glob h0 ON h0.f = a.f AND h0.r = a.r0 AND h0.k != a.j
  JOIN h_glob h1 ON h1.f = a.f AND h1.r = a.r1 AND h1.k = h0.k
  JOIN rho_glob rg ON rg.eid = a.eid AND rg.k = h0.k
  WHERE a.nh0 <= 250
")
pan[, y := wins(y)]
pan[, top := as.integer(rho >= quantile(rho, 0.90, na.rm = TRUE)), by = eid]
pan[, fe := .GRP, by = .(eid, f)]
pan[, ek := .GRP, by = .(eid, k)]

run_int <- function(sub, lbl) {
  m_t <- feols(y ~ wj100:top | fe + ek, sub, cluster = ~ eid + f)
  cat(sprintf("[Intensive | %-28s] Deals=%4d | N=%9d | top=%.4f(%.4f)\n",
              lbl, uniqueN(sub$eid), nobs(m_t), coef(m_t)[[1]], se(m_t)[[1]]))
  list(deals = uniqueN(sub$eid), n = nobs(m_t), b_top = coef(m_t)[[1]], se_top = se(m_t)[[1]])
}

out_int <- list(
  all_all      = run_int(pan, "All Funds x All Deals"),
  all_nonus    = run_int(pan[is_us_deal == 0], "All Funds x Non-US Deals"),
  usf_all      = run_int(pan[is_us_fund == 1], "US Funds  x All Deals"),
  usf_nonus    = run_int(pan[is_us_fund == 1 & is_us_deal == 0], "US Funds  x Non-US Deals"),
  nonusf_nonus = run_int(pan[is_us_fund == 0 & is_us_deal == 0], "Non-US Funds x Non-US Deals")
)
rm(pan); gc()

cat("\n=== 4. COUNT REFILL & SLOT SIZING (20 <= nh0 <= 100) ===\n")
cnt <- db_query(con, "
  WITH base AS (SELECT * FROM fe_glob WHERE nh0 BETWEEN 20 AND 100),
  h0_u AS (
    SELECT b.eid, b.f, h0.k, h0.mv, max(CASE WHEN h0.k = b.j THEN 1 ELSE 0 END) AS is_j
    FROM base b JOIN h_glob h0 ON h0.f = b.f AND h0.r = b.r0 GROUP BY 1, 2, 3, 4
  ),
  h1_u AS (
    SELECT b.eid, b.f, h1.k, h1.mv
    FROM base b JOIN h_glob h1 ON h1.f = b.f AND h1.r = b.r1 GROUP BY 1, 2, 3, 4
  ),
  eq1  AS (SELECT eid, f, sum(mv) AS eqv1 FROM h1_u GROUP BY 1, 2),
  med0 AS (SELECT eid, f, median(mv) AS med_mv0 FROM h0_u GROUP BY 1, 2),
  joined AS (
    SELECT coalesce(h0.eid, h1.eid) AS eid, coalesce(h0.f, h1.f) AS f,
           count(CASE WHEN h0.k IS NOT NULL THEN 1 END) AS nh0_ex,
           count(CASE WHEN h1.k IS NOT NULL THEN 1 END) AS nh1_ex,
           count(CASE WHEN h0.k IS NULL AND h1.k IS NOT NULL THEN 1 END) AS n_ent,
           count(CASE WHEN h0.k IS NOT NULL AND h1.k IS NULL AND h0.is_j = 0 THEN 1 END) AS n_oth_ex,
           avg(CASE WHEN h0.k IS NULL AND h1.k IS NOT NULL THEN h1.mv END) AS avg_ent_mv
    FROM h0_u h0 FULL OUTER JOIN h1_u h1 ON h0.eid = h1.eid AND h0.f = h1.f AND h0.k = h1.k
    GROUP BY 1, 2
  )
  SELECT b.eid, b.f, b.is_us_deal, b.is_us_fund, b.r0, b.r1, b.eqv0, b.wj,
         j.nh0_ex, j.nh1_ex, j.n_ent, j.n_oth_ex,
         m0.med_mv0 / b.eqv0 AS w_med0,
         j.avg_ent_mv / nullif(e1.eqv1, 0) AS w_new_avg
  FROM base b JOIN joined j ON j.eid = b.eid AND j.f = b.f
  LEFT JOIN med0 m0 ON m0.eid = b.eid AND m0.f = b.f
  LEFT JOIN eq1 e1 ON e1.eid = b.eid AND e1.f = b.f
")
dbDisconnect(con, shutdown = TRUE)

cnt[, `:=`(holder = as.integer(wj > 0), win_d = as.numeric(r1 - r0),
           dN = nh1_ex - nh0_ex, lnh0 = log(nh0_ex))]
cnt[, ok := q_cut(dN) & q_cut(n_ent) & q_cut(n_oth_ex)]

run_cs <- function(sub, lbl) {
  dc <- sub[ok == TRUE]
  m_dN  <- feols(dN       ~ holder + nh0_ex + lnh0 + win_d | eid + f, dc, cluster = ~ eid + f)
  m_ent <- feols(n_ent    ~ holder + nh0_ex + lnh0 + win_d | eid + f, dc, cluster = ~ eid + f)
  m_ex  <- feols(n_oth_ex ~ holder + nh0_ex + lnh0 + win_d | eid + f, dc, cluster = ~ eid + f)
  sz <- sub[holder == 1 & !is.na(w_new_avg) & !is.na(w_med0)]
  sz[, `:=`(wj_p = wins(wj * 100), wmed_p = wins(w_med0 * 100), wnew_p = wins(w_new_avg * 100))]
  m_sz <- feols(wnew_p ~ wj_p + wmed_p | eid, sz, cluster = ~ eid + f)
  cat(sprintf("[Count/Size | %-25s] dN=%.3f(%.3f) ent=%.3f(%.3f) ex=%.3f(%.3f) || wj=%.3f(%.3f) wmed=%.3f(%.3f)\n",
              lbl, coef(m_dN)[["holder"]], se(m_dN)[["holder"]],
              coef(m_ent)[["holder"]], se(m_ent)[["holder"]],
              coef(m_ex)[["holder"]],  se(m_ex)[["holder"]],
              coef(m_sz)[["wj_p"]], se(m_sz)[["wj_p"]], coef(m_sz)[["wmed_p"]], se(m_sz)[["wmed_p"]]))
  list(n_cnt = nobs(m_dN), dN = coef(m_dN)[["holder"]], dN_se = se(m_dN)[["holder"]],
       ent = coef(m_ent)[["holder"]], ent_se = se(m_ent)[["holder"]],
       ex = coef(m_ex)[["holder"]], ex_se = se(m_ex)[["holder"]],
       n_sz = nobs(m_sz), sz_wj = coef(m_sz)[["wj_p"]], sz_wj_se = se(m_sz)[["wj_p"]],
       sz_med = coef(m_sz)[["wmed_p"]], sz_med_se = se(m_sz)[["wmed_p"]])
}

out_cs <- list(
  all_all      = run_cs(cnt, "All Funds x All Deals"),
  all_nonus    = run_cs(cnt[is_us_deal == 0], "All Funds x Non-US Deals"),
  usf_all      = run_cs(cnt[is_us_fund == 1], "US Funds  x All Deals"),
  usf_nonus    = run_cs(cnt[is_us_fund == 1 & is_us_deal == 0], "US Funds  x Non-US Deals"),
  nonusf_nonus = run_cs(cnt[is_us_fund == 0 & is_us_deal == 0], "Non-US Funds x Non-US")
)

saveRDS(list(int = out_int, cs = out_cs), p_work("res_18_global_factset.rds"))
cat("Saved res_18_global_factset.rds.\n")
