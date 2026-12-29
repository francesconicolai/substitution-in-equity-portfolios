# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/20_holding_count_stability.R
# Purpose: Holding-count stability, gross name churn vs. net |dN|, and
#          within-fund AUM elasticity across all six institutional datasets.
# ==============================================================================
source("code/00_config.R")
suppressMessages({library(duckdb); library(DBI); library(arrow); library(data.table); library(fixest)})
setFixest_nthreads(N_THREADS)
setFixest_estimation(lean = TRUE)

compute_panel_stats <- function(fr, label, max_gap = 200L) {
  fr <- copy(fr)[nh >= 20 & is.finite(eqv) & eqv > 0]
  fr[, `:=`(r = as.IDate(r), logN = log(nh), logW = log(eqv))]
  fr[, yr := year(r)]
  setorder(fr, f, r)
  fr[, `:=`(
    nh_lag1  = shift(nh, 1L),
    r_lag1   = shift(r, 1L),
    logN_lag = shift(logN, 1L)
  ), by = f]
  fr[, gap_days := as.integer(r - r_lag1)]

  cfr <- fr[!is.na(nh_lag1) & gap_days > 0 & gap_days <= max_gap]
  cfr[, `:=`(abs_dN = abs(nh - nh_lag1), abs_dlogN = abs(logN - logN_lag))]

  # 1-year and 3-year lags (last report per fund-year)
  fy <- fr[, .SD[.N], by = .(f, yr)]
  setorder(fy, f, yr)
  fy[, `:=`(yr_1 = shift(yr, 1L), logN_1 = shift(logN, 1L),
            yr_3 = shift(yr, 3L), logN_3 = shift(logN, 3L)), by = f]
  fy1 <- fy[yr - yr_1 == 1L]
  fy3 <- fy[yr - yr_3 == 3L]

  # Fund FE R^2 on log N_ft
  m_fe  <- feols(logN ~ 1 | f, fr)
  m_aum <- feols(logN ~ logW | f + yr, fr, cluster = ~ f)

  # Focused portfolios (20 <= nh_lag1 <= 100)
  cfr_foc <- cfr[nh_lag1 >= 20 & nh_lag1 <= 100]

  out <- list(
    label      = label,
    n_funds    = uniqueN(fr$f),
    n_reports  = nrow(fr),
    med_N      = median(fr$nh),
    p25_N      = unname(quantile(fr$nh, 0.25)),
    p75_N      = unname(quantile(fr$nh, 0.75)),
    rho_1q     = cor(cfr$logN, cfr$logN_lag),
    rho_1y     = if (nrow(fy1) > 10) cor(fy1$logN, fy1$logN_1) else NA_real_,
    rho_3y     = if (nrow(fy3) > 10) cor(fy3$logN, fy3$logN_3) else NA_real_,
    fe_r2      = unname(r2(m_fe, "r2")),
    fe_adj_r2  = unname(r2(m_fe, "ar2")),
    med_abs_dN = median(cfr$abs_dN),
    sh_le10pct = mean(cfr$abs_dlogN <= 0.10),
    aum_elast  = unname(coef(m_aum)[1]),
    aum_se     = unname(se(m_aum)[1]),
    foc_n      = nrow(cfr_foc),
    foc_med_dN = if (nrow(cfr_foc) > 0) median(cfr_foc$abs_dN) else NA_real_,
    foc_mean_dN= if (nrow(cfr_foc) > 0) mean(cfr_foc$abs_dN) else NA_real_
  )
  cat(sprintf(
    "[%s] Funds=%d | Obs=%d | Med N=%.0f [%.0f,%.0f] | rho1=%.4f, 1y=%.4f, 3y=%.4f | FE R2=%.4f (adj=%.4f) | Med|dN|=%.1f | <=10%%=%.1f%% | dlogN/dlogW=%.4f(%.4f)\n",
    label, out$n_funds, out$n_reports, out$med_N, out$p25_N, out$p75_N,
    out$rho_1q, out$rho_1y, out$rho_3y, out$fe_r2, out$fe_adj_r2, out$med_abs_dN,
    100 * out$sh_le10pct, out$aum_elast, out$aum_se
  ))
  out
}

compute_focused_churn_duckdb <- function(con, fr_sql, h_sql, max_gap = 200L, focused_only = TRUE) {
  nh_cond <- if (focused_only) "nh0 BETWEEN 20 AND 100 AND nh >= 20" else "nh0 >= 20 AND nh >= 20"
  ch <- db_query(con, sprintf("
    WITH fr AS (
      SELECT f, r, nh, lag(r) OVER (PARTITION BY f ORDER BY r) AS r0,
             lag(nh) OVER (PARTITION BY f ORDER BY r) AS nh0
      FROM (%s) t
    ),
    pairs AS (
      SELECT f, r0, r AS r1, nh0, nh AS nh1
      FROM fr
      WHERE r0 IS NOT NULL AND (r - r0) BETWEEN 1 AND %d AND %s
    ),
    h0 AS (SELECT DISTINCT h.f, p.r0, p.r1, h.k FROM pairs p JOIN (%s) h ON h.f = p.f AND h.r = p.r0),
    h1 AS (SELECT DISTINCT h.f, p.r0, p.r1, h.k FROM pairs p JOIN (%s) h ON h.f = p.f AND h.r = p.r1),
    j AS (
      SELECT coalesce(h0.f, h1.f) AS f, coalesce(h0.r0, h1.r0) AS r0, coalesce(h0.r1, h1.r1) AS r1,
             count(CASE WHEN h0.k IS NULL AND h1.k IS NOT NULL THEN 1 END) AS n_ent,
             count(CASE WHEN h0.k IS NOT NULL AND h1.k IS NULL THEN 1 END) AS n_ex,
             count(CASE WHEN h0.k IS NOT NULL THEN 1 END) AS n0,
             count(CASE WHEN h1.k IS NOT NULL THEN 1 END) AS n1
      FROM h0 FULL OUTER JOIN h1 ON h0.f = h1.f AND h0.r0 = h1.r0 AND h0.r1 = h1.r1 AND h0.k = h1.k
      GROUP BY 1, 2, 3
    )
    SELECT * FROM j
  ", fr_sql, max_gap, nh_cond, h_sql, h_sql))
  ch[, `:=`(gross = n_ent + n_ex, net = abs(n1 - n0))]
  # Independent symmetric Poisson (Skellam) null conditional on realized gross churn G_ft:
  # Under E_ft, X_ft ~ indep. Poisson(lambda_ft), E_ft | G_ft ~ Binomial(G_ft, 0.5)
  # regardless of cross-fund heterogeneity in turnover lambda_ft.
  set.seed(SEED_MAIN)
  null_net <- abs(2L * rbinom(nrow(ch), ch$gross, 0.5) - ch$gross)
  list(
    n_pairs          = nrow(ch),
    mean_ent         = mean(ch$n_ent),
    mean_ex          = mean(ch$n_ex),
    mean_gross       = mean(ch$gross),
    med_gross        = median(ch$gross),
    med_net          = median(ch$net),
    mean_net         = mean(ch$net),
    sh_le2           = mean(ch$net <= 2),
    null_mean_net    = mean(null_net),
    null_med_net     = median(null_net),
    null_sh_le2      = mean(null_net <= 2)
  )
}

RES <- list()

## 1 & 2. CRSP Active Mutual Funds (Full, Focused 20<=N<=100, & N-PORT Era)
fr_crsp <- setDT(read_parquet(p_work("t_fr.parquet")))
act     <- setDT(read_parquet(p_work("t_act.parquet")))
fr_crsp <- fr_crsp[f %in% act$f]
RES$crsp_full    <- compute_panel_stats(fr_crsp, "CRSP Active MF (2002-2024)")
RES$crsp_focused <- compute_panel_stats(fr_crsp[nh >= 20 & nh <= 100], "CRSP Focused MF (20<=N<=100)")
RES$crsp_nport   <- compute_panel_stats(fr_crsp[as.IDate(r) >= as.IDate("2019-09-30")], "CRSP N-PORT (2019Q3-2024)")

con_crsp <- db_connect()
ch_crsp_all <- compute_focused_churn_duckdb(
  con_crsp,
  sprintf("SELECT t.f, CAST(t.r AS DATE) AS r, t.nh FROM read_parquet('%s') t SEMI JOIN read_parquet('%s') a ON t.f = a.f",
          p_work("t_fr.parquet"), p_work("t_act.parquet")),
  sprintf("SELECT f, CAST(r AS DATE) AS r, k FROM read_parquet('%s')", p_work("t_h.parquet")),
  focused_only = FALSE
)
ch_crsp <- compute_focused_churn_duckdb(
  con_crsp,
  sprintf("SELECT t.f, CAST(t.r AS DATE) AS r, t.nh FROM read_parquet('%s') t SEMI JOIN read_parquet('%s') a ON t.f = a.f",
          p_work("t_fr.parquet"), p_work("t_act.parquet")),
  sprintf("SELECT f, CAST(r AS DATE) AS r, k FROM read_parquet('%s')", p_work("t_h.parquet")),
  focused_only = TRUE
)
ch_nport <- compute_focused_churn_duckdb(
  con_crsp,
  sprintf("SELECT t.f, CAST(t.r AS DATE) AS r, t.nh FROM read_parquet('%s') t SEMI JOIN read_parquet('%s') a ON t.f = a.f WHERE CAST(t.r AS DATE) >= DATE '2019-09-30'",
          p_work("t_fr.parquet"), p_work("t_act.parquet")),
  sprintf("SELECT f, CAST(r AS DATE) AS r, k FROM read_parquet('%s') WHERE CAST(r AS DATE) >= DATE '2019-09-30'", p_work("t_h.parquet")),
  focused_only = TRUE
)
dbDisconnect(con_crsp, shutdown = TRUE)
RES$crsp_full$churn_all <- ch_crsp_all
RES$crsp_full$churn     <- ch_crsp
RES$crsp_focused$churn  <- ch_crsp
RES$crsp_nport$churn    <- ch_nport
cat(sprintf("  [CRSP All-active churn]    gross=%.2f (med %.0f) vs net=%.2f (med %.0f, null med %.0f, null mean %.2f), |dN|<=2: %.1f%% (null %.1f%%)\n",
            ch_crsp_all$mean_gross, ch_crsp_all$med_gross, ch_crsp_all$mean_net, ch_crsp_all$med_net,
            ch_crsp_all$null_med_net, ch_crsp_all$null_mean_net, 100 * ch_crsp_all$sh_le2, 100 * ch_crsp_all$null_sh_le2))
cat(sprintf("  [CRSP Full focused churn]  gross=%.2f (med %.0f) vs net=%.2f (med %.0f, null med %.0f, null mean %.2f), |dN|<=2: %.1f%% (null %.1f%%)\n",
            ch_crsp$mean_gross, ch_crsp$med_gross, ch_crsp$mean_net, ch_crsp$med_net,
            ch_crsp$null_med_net, ch_crsp$null_mean_net, 100 * ch_crsp$sh_le2, 100 * ch_crsp$null_sh_le2))
cat(sprintf("  [CRSP NPORT focused churn] gross=%.2f (med %.0f) vs net=%.2f (med %.0f, null med %.0f, null mean %.2f), |dN|<=2: %.1f%% (null %.1f%%)\n",
            ch_nport$mean_gross, ch_nport$med_gross, ch_nport$mean_net, ch_nport$med_net,
            ch_nport$null_med_net, ch_nport$null_mean_net, 100 * ch_nport$sh_le2, 100 * ch_nport$null_sh_le2))

## 3. LSEG / Thomson S12 Mutual Funds
con_s12 <- db_connect("iias12.duckdb", read_only = TRUE)
fr_s12  <- db_query(con_s12, "SELECT f, CAST(r AS DATE) AS r, count(DISTINCT k) AS nh, sum(mv) AS eqv FROM h WHERE mv > 0 GROUP BY 1, 2")
RES$s12 <- compute_panel_stats(fr_s12, "LSEG/Thomson S12 (2002-2024)")
ch_s12  <- compute_focused_churn_duckdb(
  con_s12,
  "SELECT f, CAST(r AS DATE) AS r, count(DISTINCT k) AS nh FROM h WHERE mv > 0 GROUP BY 1, 2",
  "SELECT f, CAST(r AS DATE) AS r, k FROM h WHERE mv > 0"
)
dbDisconnect(con_s12, shutdown = TRUE)
RES$s12$churn <- ch_s12
cat(sprintf("  [S12 focused churn]        gross=%.2f (med %.0f) vs net=%.2f (med %.0f), |dN|<=2: %.1f%%\n",
            ch_s12$mean_gross, ch_s12$med_gross, ch_s12$mean_net, ch_s12$med_net, 100 * ch_s12$sh_le2))

## 4. Form 13F Institutions
con_13f <- db_connect("iia13f.duckdb", read_only = TRUE)
fr_13f  <- db_query(con_13f, "SELECT f, CAST(r AS DATE) AS r, count(DISTINCT k) AS nh, sum(mv) AS eqv FROM h WHERE mv > 0 GROUP BY 1, 2")
RES$inst_13f <- compute_panel_stats(fr_13f, "Form 13F Institutions (2002-2024)")
ch_13f  <- compute_focused_churn_duckdb(
  con_13f,
  "SELECT f, CAST(r AS DATE) AS r, count(DISTINCT k) AS nh FROM h WHERE mv > 0 GROUP BY 1, 2",
  "SELECT f, CAST(r AS DATE) AS r, k FROM h WHERE mv > 0"
)
dbDisconnect(con_13f, shutdown = TRUE)
RES$inst_13f$churn <- ch_13f
cat(sprintf("  [13F focused churn]        gross=%.2f (med %.0f) vs net=%.2f (med %.0f), |dN|<=2: %.1f%%\n",
            ch_13f$mean_gross, ch_13f$med_gross, ch_13f$mean_net, ch_13f$med_net, 100 * ch_13f$sh_le2))

## 5. FactSet Global Active Mutual Funds (2002-2024)
con_fs <- db_connect()
db_exec(con_fs, "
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
  CREATE TABLE fr_fs AS
  SELECT o.factset_fund_id AS f, CAST(o.report_date AS DATE) AS r,
         count(DISTINCT o.fsym_id) AS nh, sum(o.adj_mv) AS eqv
  FROM read_parquet('{WRDS}/factset_own/own_fund_detail_eq/*.parquet') o
  SEMI JOIN act_f af ON af.f = o.factset_fund_id
  WHERE o.adj_holding > 0 AND o.adj_mv > 0 AND CAST(o.report_date AS DATE) >= DATE '2002-01-01'
  GROUP BY 1, 2;
")
fr_fs <- db_query(con_fs, "SELECT * FROM fr_fs")
RES$factset <- compute_panel_stats(fr_fs, "FactSet Global Active MF (2002-2024)")
# Focused churn on FactSet
ch_fs <- compute_focused_churn_duckdb(
  con_fs,
  "SELECT f, r, nh FROM fr_fs",
  "SELECT o.factset_fund_id AS f, CAST(o.report_date AS DATE) AS r, o.fsym_id AS k FROM read_parquet('{WRDS}/factset_own/own_fund_detail_eq/*.parquet') o SEMI JOIN act_f af ON af.f = o.factset_fund_id WHERE o.adj_holding > 0 AND o.adj_mv > 0 AND CAST(o.report_date AS DATE) >= DATE '2002-01-01'"
)
dbDisconnect(con_fs, shutdown = TRUE)
RES$factset$churn <- ch_fs
cat(sprintf("  [FactSet focused churn]    gross=%.2f (med %.0f) vs net=%.2f (med %.0f), |dN|<=2: %.1f%%\n",
            ch_fs$mean_gross, ch_fs$med_gross, ch_fs$mean_net, ch_fs$med_net, 100 * ch_fs$sh_le2))

## 6. China CSMAR Active Mutual Funds (2006-2024)
con_cn <- db_connect()
db_exec(con_cn, "
  CREATE TABLE act_cn AS
  SELECT DISTINCT masterfundcode
  FROM read_parquet('{WRDS}/csmar_funds/fund_maininfo/*.parquet')
  WHERE isindexfund = 2 AND isetf = 2 AND isqdii = 2 AND isactiveorpassive = 1
    AND category IN ('Stock Fund', 'Hybrid Fund');
  CREATE TABLE h_cn AS
  SELECT p.masterfundcode AS f, CAST(p.enddate AS DATE) AS r, lpad(CAST(p.symbol AS VARCHAR), 6, '0') AS k,
         sum(p.marketvalue) AS mv
  FROM read_parquet('{WRDS}/csmar_funds/fund_portfolio_stock/*.parquet') p
  SEMI JOIN act_cn a ON a.masterfundcode = p.masterfundcode
  WHERE p.reporttypeid IN (5, 6) AND p.investmenttype = 3
    AND month(CAST(p.enddate AS DATE)) IN (6, 12) AND p.shares > 0 AND p.marketvalue > 0
    AND CAST(p.enddate AS DATE) >= DATE '2006-01-01'
  GROUP BY 1, 2, 3;
  CREATE TABLE fr_cn AS
  SELECT f, r, count(DISTINCT k) AS nh, sum(mv) AS eqv FROM h_cn GROUP BY 1, 2;
")
fr_cn <- db_query(con_cn, "SELECT * FROM fr_cn")
RES$china <- compute_panel_stats(fr_cn, "China CSMAR Active MF (2006-2024)", max_gap = 200L)
ch_cn <- compute_focused_churn_duckdb(con_cn, "SELECT f, r, nh FROM fr_cn", "SELECT f, r, k FROM h_cn", max_gap = 200L)
dbDisconnect(con_cn, shutdown = TRUE)
RES$china$churn <- ch_cn
cat(sprintf("  [China focused churn]      gross=%.2f (med %.0f) vs net=%.2f (med %.0f), |dN|<=2: %.1f%%\n",
            ch_cn$mean_gross, ch_cn$med_gross, ch_cn$mean_net, ch_cn$med_net, 100 * ch_cn$sh_le2))

saveRDS(RES, p_work("res_20_slot_stability.rds"))
cat("Saved work/res_20_slot_stability.rds cleanly.\n")
