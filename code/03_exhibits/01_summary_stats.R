# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/03_exhibits/01_summary_stats.R
# Purpose: Compute publication-ready Table 1 summary statistics for all main
#          datasets used in the paper:
#            - Panel A: Coverage across all six US, global, and China datasets
#            - Panel B: Variable distributions in the main US active mutual fund
#                       sample (Mean, SD, p10, Median, p90, N)
# Outputs:
#   - paper/tables/tab_summary_stats.tex
#   - out/summary_stats_panelA_datasets.csv
#   - out/summary_stats_panelB_variables.csv
#   - IIA_WORK/res_summary_stats.rds
#
# Can be run inside code/run_all.R (--stage=exhibits or full run) or standalone:
#   Rscript code/03_exhibits/01_summary_stats.R
# ==============================================================================
source("code/00_config.R")

suppressMessages({
  library(arrow)
  library(data.table)
  library(DBI)
  library(duckdb)
})

dir.create("paper/tables", showWarnings = FALSE, recursive = TRUE)
dir.create(OUT_DIR,        showWarnings = FALSE, recursive = TRUE)

fmt_int <- function(x) ifelse(is.na(x), "---", formatC(round(x), format = "d", big.mark = ","))
fmt_num <- function(x, d = 2) ifelse(is.na(x), "---", formatC(x, format = "f", digits = d))

sum_row <- function(panel, label, x, scale = 1, digits = 2) {
  v <- as.numeric(x) * scale
  v <- v[is.finite(v)]
  q <- quantile(v, c(0.10, 0.50, 0.90), names = FALSE)
  data.table(
    panel  = panel,
    variable = label,
    mean   = mean(v),
    sd     = sd(v),
    p10    = q[1],
    median = q[2],
    p90    = q[3],
    n      = length(v),
    digits = digits
  )
}

cat("======================================================================\n")
cat("Building Table 1: Summary Statistics of Main Datasets\n")
cat("======================================================================\n")

# ==============================================================================
# PANEL A: COVERAGE ACROSS ALL MAIN DATASETS
# ==============================================================================

## 1 & 2. CRSP Active Mutual Funds (Full 2002-2024 and N-PORT >= 2019Q3)
cat("[1/6] CRSP Active Mutual Funds (Full & N-PORT)...\n")
ev   <- setDT(read_parquet(p_work("ev.parquet")))[, .(eid, j, A = as.IDate(A), D = as.IDate(D))]
ev[, deal_days := as.integer(D - A)]

fea  <- setDT(read_parquet(p_work("t_fea.parquet")))
fea[, `:=`(r0 = as.IDate(r0), r1 = as.IDate(r1))]
fea[, win_d := as.integer(r1 - r0)]

crsp_row <- function(dt, name, period) {
  h <- dt[wj > 0]
  data.table(
    dataset     = name,
    period      = period,
    deals       = uniqueN(dt$eid),
    funds       = uniqueN(dt$f),
    holders     = nrow(h),
    mean_nh0    = mean(h$nh0, na.rm = TRUE),
    wj_mean_pct = 100 * mean(h$wj, na.rm = TRUE),
    wj_med_pct  = 100 * median(h$wj, na.rm = TRUE),
    med_win_d   = median(h$win_d, na.rm = TRUE)
  )
}

pa_crsp_full  <- crsp_row(fea, "CRSP Active Mutual Funds (Main US)", "2002--2024")
pa_crsp_nport <- crsp_row(fea[r0 >= as.IDate("2019-09-30")], "CRSP Active Mutual Funds (N-PORT Era)", "2019Q3--2024")

## 3 & 4. Thomson Reuters S12 and 13F Institutions
cat("[2/6] Thomson Reuters S12 & 13F Institutions...\n")
duckdb_panel_stats <- function(db_file, name, period) {
  con <- db_connect(db_file, read_only = TRUE)
  dt <- db_query(con, "
    SELECT a.eid, a.f, a.nh0,
           date_diff('day', CAST(a.r0 AS DATE), CAST(a.r1 AS DATE)) AS win_d,
           coalesce(hj.mv / nullif(a.eqv0, 0), 0.0) AS wj
    FROM fe a
    JOIN ev e ON e.eid = a.eid
    LEFT JOIN h hj ON hj.f = a.f AND CAST(hj.r AS DATE) = CAST(a.r0 AS DATE)
                  AND hj.k = e.j AND hj.mv > 0
    WHERE a.eqv0 > 0
  ")
  dbDisconnect(con, shutdown = TRUE)
  crsp_row(dt, name, period)
}

pa_s12 <- duckdb_panel_stats("iias12.duckdb", "Thomson Reuters S12 Mutual Funds", "2002--2024")
pa_13f <- duckdb_panel_stats("iia13f.duckdb", "Thomson Reuters 13F Institutions", "2002--2024")

## 5 & 6. FactSet Global Active Mutual Funds (All Worldwide + Clean Country/Currency)
cat("[3/5] FactSet Global Active Mutual Funds (All & Clean Country/Currency)...\n")
con_fs <- db_connect()
db_exec(con_fs, "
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
         CASE WHEN pct_stk = 0 OR pct_stk IS NULL THEN 1 ELSE 0 END AS zero_stk,
         CAST(dateann AS DATE) AS A, CAST(dateeff AS DATE) AS D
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

  CREATE TABLE ev_glob AS
  WITH m1 AS (
    SELECT s.tnation, s.is_us_deal, s.cross_border, s.zero_stk, s.A, s.D,
           coalesce(sm.fsym_id, cm.fsym_id) AS j
    FROM sdc_raw s LEFT JOIN sedol_map sm ON sm.sedol = s.sedol LEFT JOIN cusip_map cm ON cm.cusip6 = s.cusip6
    WHERE coalesce(sm.fsym_id, cm.fsym_id) IS NOT NULL
  ),
  dedup AS (
    SELECT j, tnation, is_us_deal, cross_border, zero_stk, A, D,
           row_number() OVER (PARTITION BY j ORDER BY D DESC, A DESC) AS rn FROM m1
  )
  SELECT row_number() OVER (ORDER BY d.D, d.j) AS eid,
         d.j, d.tnation, d.is_us_deal, d.cross_border, d.zero_stk, d.A, d.D,
         sm.ctry AS j_ctry, sm.curr AS j_curr
  FROM dedup d LEFT JOIN sec_meta sm ON sm.k = d.j
  WHERE d.rn = 1;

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
  SELECT o.factset_fund_id AS f, CAST(o.report_date AS DATE) AS r, o.fsym_id AS k, sum(o.adj_mv) AS mv
  FROM read_parquet('{WRDS}/factset_own/own_fund_detail_eq/*.parquet') o
  JOIN act_f af ON af.f = o.factset_fund_id
  WHERE o.adj_holding > 0 AND o.adj_mv > 0 AND CAST(o.report_date AS DATE) >= DATE '2002-01-01'
  GROUP BY o.factset_fund_id, CAST(o.report_date AS DATE), o.fsym_id;

  CREATE TABLE fr_g AS
  SELECT f, r, count(*) AS nh, sum(mv) AS eqv FROM h_g GROUP BY f, r HAVING count(*) >= 20;

  CREATE TABLE tgt_hold AS
  SELECT e.eid, e.j, e.is_us_deal, e.cross_border, e.zero_stk, e.j_ctry, e.j_curr, e.A, e.D,
         h0.f, max(h0.r) AS r0
  FROM ev_glob e
  JOIN h_g h0 ON h0.k = e.j AND h0.r < e.A AND h0.r >= e.A - INTERVAL 180 DAY
  JOIN fr_g c0 ON c0.f = h0.f AND c0.r = h0.r
  GROUP BY 1, 2, 3, 4, 5, 6, 7, 8, 9, 10;

  CREATE TABLE hold_all AS
  SELECT t.eid, t.f, t.j, t.is_us_deal, t.cross_border, t.zero_stk, t.j_ctry, t.j_curr,
         t.r0, min(c1.r) AS r1,
         date_diff('day', t.r0, min(c1.r)) AS win_d,
         c0.nh AS nh0, h0.mv / c0.eqv AS wj
  FROM tgt_hold t
  JOIN fr_g c0 ON c0.f = t.f AND c0.r = t.r0
  JOIN h_g h0 ON h0.f = t.f AND h0.r = t.r0 AND h0.k = t.j
  JOIN fr_g c1 ON c1.f = t.f AND c1.r >= t.D AND c1.r <= t.D + INTERVAL 180 DAY
  GROUP BY 1, 2, 3, 4, 5, 6, 7, 8, 9, 12, 13;

  CREATE TABLE active_all AS SELECT eid FROM hold_all GROUP BY eid HAVING count(*) >= 3;

  CREATE TABLE clean_ev AS
  SELECT h.eid
  FROM hold_all h
  LEFT JOIN h_g h1 ON h1.f = h.f AND h1.r = h.r1 AND h1.k = h.j
  WHERE h.zero_stk = 1 AND h.j_ctry IS NOT NULL AND h.j_curr IS NOT NULL AND h.win_d <= 200
  GROUP BY h.eid
  HAVING count(*) >= 3 AND avg(CASE WHEN h1.k IS NULL THEN 1.0 ELSE 0.0 END) >= 0.80;
")

fs_all_hold <- db_query(con_fs, "SELECT eid, f, nh0, wj, win_d FROM hold_all SEMI JOIN active_all USING (eid)")
fs_cln_hold <- db_query(con_fs, "SELECT eid, f, nh0, wj, win_d FROM hold_all SEMI JOIN clean_ev USING (eid) WHERE win_d <= 200")
fs_meta <- db_query(con_fs, "
  SELECT (SELECT count(DISTINCT f) FROM fr_g) AS total_funds,
         (SELECT count(DISTINCT e.tnation) FROM ev_glob e SEMI JOIN active_all USING (eid) WHERE e.is_us_deal = 0) AS nonus_ctry,
         (SELECT count(DISTINCT e.eid) FROM ev_glob e SEMI JOIN active_all USING (eid) WHERE e.is_us_deal = 0) AS nonus_deals,
         (SELECT count(DISTINCT e.eid) FROM ev_glob e SEMI JOIN clean_ev USING (eid) WHERE e.cross_border = 1) AS xborder_deals
")
dbDisconnect(con_fs, shutdown = TRUE)

pa_fs_all <- data.table(
  dataset     = sprintf("FactSet Global Active MF (All; %d non-US countries)", fs_meta$nonus_ctry),
  period      = "2002--2024",
  deals       = uniqueN(fs_all_hold$eid),
  funds       = fs_meta$total_funds,
  holders     = nrow(fs_all_hold),
  mean_nh0    = mean(fs_all_hold$nh0, na.rm = TRUE),
  wj_mean_pct = 100 * mean(fs_all_hold$wj, na.rm = TRUE),
  wj_med_pct  = 100 * median(fs_all_hold$wj, na.rm = TRUE),
  med_win_d   = median(fs_all_hold$win_d, na.rm = TRUE)
)

pa_fs_clean <- data.table(
  dataset     = sprintf("FactSet Global Clean Country/FX (%d cross-border)", fs_meta$xborder_deals),
  period      = "2002--2024",
  deals       = uniqueN(fs_cln_hold$eid),
  funds       = uniqueN(fs_cln_hold$f),
  holders     = nrow(fs_cln_hold),
  mean_nh0    = mean(fs_cln_hold$nh0, na.rm = TRUE),
  wj_mean_pct = 100 * mean(fs_cln_hold$wj, na.rm = TRUE),
  wj_med_pct  = 100 * median(fs_cln_hold$wj, na.rm = TRUE),
  med_win_d   = median(fs_cln_hold$win_d, na.rm = TRUE)
)
rm(fs_all_hold, fs_cln_hold); gc()

## 7. China Active Mutual Funds (CSMAR A-Share Delistings, 2006-2024)
cat("[4/5] China Active Mutual Funds (CSMAR)...\n")
con_cn <- db_connect()
cn_hold <- db_query(con_cn, "
  WITH mret AS (
    SELECT lpad(CAST(stkcd AS VARCHAR), 6, '0') stkcd,
           CAST(strptime(CAST(trdmnt AS VARCHAR), '%Y%m') AS DATE) mo
    FROM read_parquet('{WRDS}/csmar_trade/trd_mnth/*.parquet')
    WHERE mretwd IS NOT NULL AND markettype IN (1, 4, 16, 32, 64)
  ),
  co_delist AS (
    SELECT DISTINCT lpad(CAST(stkcd AS VARCHAR), 6, '0') stkcd
    FROM read_parquet('{WRDS}/csmar_trade/trd_co/*.parquet')
    WHERE statco = 'D'
  ),
  last_mo AS (SELECT stkcd, max(mo) last_m FROM mret GROUP BY 1),
  delist AS (
    SELECT l.stkcd j, l.last_m FROM last_mo l
    SEMI JOIN co_delist d ON d.stkcd = l.stkcd
    WHERE l.last_m >= DATE '2006-01-01' AND l.last_m <= (SELECT max(last_m) - INTERVAL 6 MONTH FROM last_mo)
  ),
  act_cn AS (
    SELECT DISTINCT masterfundcode
    FROM read_parquet('{WRDS}/csmar_funds/fund_maininfo/*.parquet')
    WHERE isindexfund = 2 AND isetf = 2 AND isqdii = 2 AND isactiveorpassive = 1
      AND category IN ('Stock Fund', 'Hybrid Fund')
  ),
  fh AS (
    SELECT p.masterfundcode f, CAST(p.enddate AS DATE) r, lpad(CAST(p.symbol AS VARCHAR), 6, '0') k, sum(p.marketvalue) mv
    FROM read_parquet('{WRDS}/csmar_funds/fund_portfolio_stock/*.parquet') p
    SEMI JOIN act_cn a ON a.masterfundcode = p.masterfundcode
    WHERE p.reporttypeid IN (5, 6) AND p.investmenttype = 3
      AND month(CAST(p.enddate AS DATE)) IN (6, 12) AND p.shares > 0 AND p.marketvalue > 0
    GROUP BY 1, 2, 3
  ),
  fcnt AS (SELECT f, r, count(*) n_stk, sum(mv) tot_mv FROM fh GROUP BY 1, 2 HAVING count(*) >= 20),
  fh2  AS (SELECT h.f, h.r, h.k, h.mv / c.tot_mv w, c.n_stk FROM fh h JOIN fcnt c USING (f, r)),
  ev_cn AS (
    SELECT row_number() OVER (ORDER BY d.j) eid, d.j,
           CASE WHEN month(d.last_m) <= 6 THEN make_date(year(d.last_m) - 1, 12, 31) ELSE make_date(year(d.last_m), 6, 30) END r0,
           CASE WHEN month(d.last_m) <= 6 THEN make_date(year(d.last_m), 6, 30) ELSE make_date(year(d.last_m), 12, 31) END r1
    FROM delist d
  ),
  holders AS (
    SELECT e.eid, h0.f, h0.w wj, h0.n_stk nh0, date_diff('day', e.r0, e.r1) win_d
    FROM ev_cn e JOIN fh2 h0 ON h0.r = e.r0 AND h0.k = e.j JOIN fcnt c1 ON c1.f = h0.f AND c1.r = e.r1
  ),
  active_ev AS (SELECT eid FROM holders GROUP BY 1 HAVING count(*) >= 3)
  SELECT h.* FROM holders h SEMI JOIN active_ev USING (eid)
")
dbDisconnect(con_cn, shutdown = TRUE)

pa_cn <- data.table(
  dataset     = "China Active Mutual Funds (CSMAR Delistings)",
  period      = "2006--2024",
  deals       = uniqueN(cn_hold$eid),
  funds       = uniqueN(cn_hold$f),
  holders     = nrow(cn_hold),
  mean_nh0    = mean(cn_hold$nh0, na.rm = TRUE),
  wj_mean_pct = 100 * mean(cn_hold$wj, na.rm = TRUE),
  wj_med_pct  = 100 * median(cn_hold$wj, na.rm = TRUE),
  med_win_d   = median(cn_hold$win_d, na.rm = TRUE)
)
rm(cn_hold); gc()

panel_a <- rbindlist(list(
  pa_crsp_full, pa_crsp_nport, pa_s12, pa_13f, pa_fs_all, pa_fs_clean, pa_cn
))

# ==============================================================================
# PANEL B: MAIN US SAMPLE DISTRIBUTIONS OF KEY VARIABLES
# ==============================================================================
cat("[5/5] Computing Panel B variable distributions...\n")

## Deal-level variables
h_per_deal <- fea[wj > 0, .(n_hold = .N), by = eid]
ev <- merge(ev, h_per_deal, by = "eid", all.x = TRUE)
ev[is.na(n_hold), n_hold := 0L]

## Fund-deal variables (flows, turnover, HHI, extensive-margin counts & sizing)
f2 <- setDT(read_parquet(p_work("flows2.parquet")))[, .(eid, f, flow2)]
fa <- setDT(read_parquet(p_work("fattr.parquet")))[, .(f, turn)]
fc <- setDT(read_parquet(p_work("fconc.parquet")))[, .(eid, f, hhi)]
fd <- merge(merge(merge(fea, f2, by = c("eid", "f"), all.x = TRUE), fa, by = "f", all.x = TRUE),
            fc, by = c("eid", "f"), all.x = TRUE)

## Focused count changes & slot sizing from iia.duckdb
con_iia <- db_connect("iia.duckdb", read_only = TRUE)
cnt_sz <- db_query(con_iia, "
  WITH base AS (
    SELECT a.eid, a.f, CAST(a.r0 AS DATE) AS r0, CAST(a.r1 AS DATE) AS r1, a.eqv0, a.eqv1, a.nh0, a.wj, e.j
    FROM fea a JOIN ev e ON e.eid = a.eid WHERE a.eqv0 > 0 AND a.nh0 >= 10
  ),
  h0_u AS (
    SELECT b.eid, b.f, h0.k, h0.mv, max(CASE WHEN h0.k = b.j THEN 1 ELSE 0 END) AS is_j
    FROM base b JOIN h h0 ON h0.f = b.f AND CAST(h0.r AS DATE) = b.r0 AND h0.mv > 0
    GROUP BY 1, 2, 3, 4
  ),
  h1_u AS (
    SELECT b.eid, b.f, h1.k, h1.mv
    FROM base b JOIN h h1 ON h1.f = b.f AND CAST(h1.r AS DATE) = b.r1 AND h1.mv > 0
    GROUP BY 1, 2, 3, 4
  ),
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
  SELECT b.eid, b.f, b.nh0, b.wj,
         j.nh1_ex - j.nh0_ex AS dN, j.n_ent, j.n_oth_ex,
         m0.med_mv0 / b.eqv0 AS w_med0,
         j.avg_ent_mv / nullif(b.eqv1, 0) AS w_new_avg
  FROM base b JOIN joined j ON j.eid = b.eid AND j.f = b.f
  LEFT JOIN med0 m0 ON m0.eid = b.eid AND m0.f = b.f
")
dbDisconnect(con_iia, shutdown = TRUE)
cnt_foc <- cnt_sz[nh0 >= 20 & nh0 <= 100]
sz_hold <- cnt_sz[wj > 0 & !is.na(w_new_avg) & !is.na(w_med0)]

## Position-level variables (main.parquet)
mn <- setDT(read_parquet(p_work("main.parquet"), col_select = c("y", "exit", "wk0", "rho", "c1", "c2", "wj")))

panel_b <- rbindlist(list(
  # Deal level
  sum_row("Deal level", "Deal completion window, D - A (days)",          ev$deal_days,                   1,    1),
  sum_row("Deal level", "Active mutual fund holders per deal",           ev$n_hold,                      1,    1),
  # Fund-deal level
  sum_row("Fund-deal level", "Target portfolio weight w_j, holders (%)", fd[wj > 0, wj],                 100,  2),
  sum_row("Fund-deal level", "Holdings count at r_0 (N_0)",              fd$nh0,                         1,    1),
  sum_row("Fund-deal level", "Equity portfolio value at r_0 ($M)",       fd$eqv0 / 1e6,                  1,    1),
  sum_row("Fund-deal level", "Report window, r_1 - r_0 (days)",          fd$win_d,                       1,    1),
  sum_row("Fund-deal level", "Merger-adjusted fund flow (%)",            wins(fd$flow2),                 100,  2),
  sum_row("Fund-deal level", "Annual fund turnover (%)",                 wins(fd$turn),                  100,  1),
  sum_row("Fund-deal level", "Portfolio HHI at r_0",                     fd$hhi,                         1,    4),
  sum_row("Fund-deal level", "Holding count change, dN (20<=N_0<=100)",  cnt_foc$dN,                     1,    2),
  sum_row("Fund-deal level", "New entries, N_ent (20<=N_0<=100)",        cnt_foc$n_ent,                  1,    2),
  sum_row("Fund-deal level", "Other exits, N_ex (20<=N_0<=100)",         cnt_foc$n_oth_ex,               1,    2),
  sum_row("Fund-deal level", "Median holding weight, w_med (%)",         wins(sz_hold$w_med0),           100,  2),
  sum_row("Fund-deal level", "Average new-buy weight, w_new (%)",        wins(sz_hold$w_new_avg),        100,  2),
  # Position level
  sum_row("Position level", "Log share change, dlog q (continuing)",     mn$y,                           1,    3),
  sum_row("Position level", "Full position exit indicator",              mn$exit,                        1,    3),
  sum_row("Position level", "Initial stock weight, w_k0 (%)",            mn$wk0,                         100,  2),
  sum_row("Position level", "60-month return correlation (rho_jk)",      mn$rho,                         1,    3),
  sum_row("Position level", "Annualized cov(r_k, r_j)",                  mn$c1,                          1,    4),
  sum_row("Position level", "Annualized cov(r_k, r_p,-j), holders",      mn[wj > 0, c2],                 1,    4)
))

# ==============================================================================
# SAVE CSV, RDS, AND PUBLICATION-READY LATEX TABLE 1
# ==============================================================================
fwrite(panel_a, file.path(OUT_DIR, "summary_stats_panelA_datasets.csv"))
fwrite(panel_b[, .(panel, variable, mean, sd, p10, median, p90, n)],
       file.path(OUT_DIR, "summary_stats_panelB_variables.csv"))
saveRDS(list(panel_a = panel_a, panel_b = panel_b), p_work("res_summary_stats.rds"))

esc_tex <- function(s) {
  s <- gsub("_", "\\\\_", s)
  s <- gsub("%", "\\\\%", s)
  s <- gsub("\\$", "\\\\$", s)
  s <- gsub("<=", "$\\\\le$", s)
  s <- gsub("&", "\\\\&", s)
  s
}

tex_lines <- c(
  "% Auto-generated by code/03_exhibits/01_summary_stats.R",
  "\\begin{tabular}{lcccccccc}",
  "\\toprule",
  "\\multicolumn{9}{l}{\\textit{Panel A: Coverage across main institutional datasets}} \\\\",
  "\\midrule",
  "Dataset & Period & Deals & Funds & Holder Obs. & Mean $N_0$ & Mean $w_j$ (\\%) & Med. $w_j$ (\\%) & Med. Days \\\\",
  "\\midrule"
)

for (i in seq_len(nrow(panel_a))) {
  r <- panel_a[i]
  tex_lines <- c(tex_lines, sprintf(
    "%s & %s & %s & %s & %s & %s & %s & %s & %s \\\\",
    esc_tex(r$dataset), r$period,
    fmt_int(r$deals), fmt_int(r$funds), fmt_int(r$holders),
    fmt_num(r$mean_nh0, 1), fmt_num(r$wj_mean_pct, 2),
    fmt_num(r$wj_med_pct, 2), fmt_int(r$med_win_d)
  ))
}

tex_lines <- c(
  tex_lines,
  "\\midrule",
  "\\multicolumn{9}{l}{\\textit{Panel B: Variable distributions in the main US active mutual fund sample}} \\\\",
  "\\midrule",
  "\\multicolumn{3}{l}{Variable} & Mean & SD & p10 & Median & p90 & Obs. \\\\",
  "\\midrule"
)

cur_p <- ""
for (i in seq_len(nrow(panel_b))) {
  r <- panel_b[i]
  if (r$panel != cur_p) {
    if (nzchar(cur_p)) tex_lines <- c(tex_lines, "\\addlinespace[3pt]")
    tex_lines <- c(tex_lines, sprintf("\\multicolumn{9}{l}{\\textit{%s}} \\\\", esc_tex(r$panel)))
    cur_p <- r$panel
  }
  d <- r$digits
  tex_lines <- c(tex_lines, sprintf(
    "\\multicolumn{3}{l}{\\quad %s} & %s & %s & %s & %s & %s & %s \\\\",
    esc_tex(r$variable),
    fmt_num(r$mean, d), fmt_num(r$sd, d), fmt_num(r$p10, d),
    fmt_num(r$median, d), fmt_num(r$p90, d), fmt_int(r$n)
  ))
}

tex_lines <- c(tex_lines, "\\bottomrule", "\\end{tabular}")
writeLines(tex_lines, "paper/tables/tab_summary_stats.tex")

cat("\n=== PANEL A: DATASET COVERAGE ===\n")
print(panel_a, digits = 3)
cat("\n=== PANEL B: MAIN US VARIABLE DISTRIBUTIONS ===\n")
print(panel_b[, .(panel, variable, mean = round(mean, 4), sd = round(sd, 4),
                  p10 = round(p10, 4), median = round(median, 4),
                  p90 = round(p90, 4), n)])
cat("\nSaved:\n")
cat("  - paper/tables/tab_summary_stats.tex\n")
cat("  - out/summary_stats_panelA_datasets.csv\n")
cat("  - out/summary_stats_panelB_variables.csv\n")
cat("  - ", p_work("res_summary_stats.rds"), "\n", sep = "")
