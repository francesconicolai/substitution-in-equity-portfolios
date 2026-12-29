# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/17_us_cross_dataset_and_china.R
# Purpose: Cross-dataset replication battery on 4 US datasets (CRSP MF Full,
#          CRSP N-PORT >= 2019Q3, Thomson S12, 13F Institutions)
#          and Chinese active mutual funds (CSMAR 2006-2024).
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(duckdb); library(DBI); library(arrow); library(data.table); library(fixest)})
setFixest_nthreads(N_THREADS)
setFixest_estimation(lean = TRUE)

res <- list()

## Helper: exact holding-count refill (20 <= nh0 <= 100) and slot sizing on DuckDB holdings DB
run_count_and_sizing <- function(db_file, fe_tbl, label, r0_min = NULL, max_nonhold = 80) {
  con <- db_connect(db_file, read_only = TRUE)
  r0_cond <- if (!is.null(r0_min)) sprintf("AND CAST(a.r0 AS DATE) >= DATE '%s'", r0_min) else ""
  has_wj  <- "wj" %in% db_query(con, sprintf("DESCRIBE %s", fe_tbl))$column_name

  wj_sql <- if (has_wj) {
    sprintf("
      SELECT a.eid, a.f, CAST(a.r0 AS DATE) AS r0, CAST(a.r1 AS DATE) AS r1,
             a.eqv0, a.nh0, a.wj, e.j
      FROM %s a JOIN ev e ON e.eid = a.eid
      WHERE a.eqv0 > 0 AND a.nh0 BETWEEN 20 AND 100 %s
    ", fe_tbl, r0_cond)
  } else {
    sprintf("
      WITH raw_fe AS (
        SELECT a.eid, a.f, CAST(a.r0 AS DATE) AS r0, CAST(a.r1 AS DATE) AS r1,
               a.eqv0, a.nh0, e.j, coalesce(hj.mv / a.eqv0, 0.0) AS wj
        FROM %s a JOIN ev e ON e.eid = a.eid
        LEFT JOIN h hj ON hj.f = a.f AND CAST(hj.r AS DATE) = CAST(a.r0 AS DATE) AND hj.k = e.j AND hj.mv > 0
        WHERE a.eqv0 > 0 AND a.nh0 BETWEEN 20 AND 100 %s
      ),
      samp AS (
        SELECT *, row_number() OVER (PARTITION BY eid, CASE WHEN wj > 0 THEN 1 ELSE 0 END ORDER BY hash(f * 1000003 + eid)) AS rn
        FROM raw_fe
      )
      SELECT eid, f, r0, r1, eqv0, nh0, wj, j FROM samp WHERE wj > 0 OR rn <= %d
    ", fe_tbl, r0_cond, max_nonhold)
  }

  dt <- db_query(con, sprintf("
    WITH base AS (%s),
    h0_u AS (
      SELECT b.eid, b.f, h0.k, h0.mv, max(CASE WHEN h0.k = b.j THEN 1 ELSE 0 END) AS is_j
      FROM base b JOIN h h0 ON h0.f = b.f AND CAST(h0.r AS DATE) = b.r0 AND h0.mv > 0
      GROUP BY b.eid, b.f, h0.k, h0.mv
    ),
    h1_u AS (
      SELECT b.eid, b.f, h1.k, h1.mv
      FROM base b JOIN h h1 ON h1.f = b.f AND CAST(h1.r AS DATE) = b.r1 AND h1.mv > 0
      GROUP BY b.eid, b.f, h1.k, h1.mv
    ),
    eq1  AS (SELECT eid, f, sum(mv) AS eqv1 FROM h1_u GROUP BY eid, f),
    med0 AS (SELECT eid, f, median(mv) AS med_mv0 FROM h0_u GROUP BY eid, f),
    joined AS (
      SELECT coalesce(h0.eid, h1.eid) AS eid, coalesce(h0.f, h1.f) AS f,
             count(CASE WHEN h0.k IS NOT NULL THEN 1 END) AS nh0_ex,
             count(CASE WHEN h1.k IS NOT NULL THEN 1 END) AS nh1_ex,
             count(CASE WHEN h0.k IS NULL AND h1.k IS NOT NULL THEN 1 END) AS n_ent,
             count(CASE WHEN h0.k IS NOT NULL AND h1.k IS NULL AND h0.is_j = 0 THEN 1 END) AS n_oth_ex,
             avg(CASE WHEN h0.k IS NULL AND h1.k IS NOT NULL THEN h1.mv END) AS avg_ent_mv
      FROM h0_u h0 FULL OUTER JOIN h1_u h1 ON h0.eid = h1.eid AND h0.f = h1.f AND h0.k = h1.k
      GROUP BY coalesce(h0.eid, h1.eid), coalesce(h0.f, h1.f)
    )
    SELECT b.eid, b.f, b.r0, b.r1, b.eqv0, b.wj,
           j.nh0_ex, j.nh1_ex, j.n_ent, j.n_oth_ex,
           m0.med_mv0 / b.eqv0 AS w_med0,
           j.avg_ent_mv / nullif(e1.eqv1, 0) AS w_new_avg
    FROM base b
    JOIN joined j ON j.eid = b.eid AND j.f = b.f
    LEFT JOIN med0 m0 ON m0.eid = b.eid AND m0.f = b.f
    LEFT JOIN eq1 e1 ON e1.eid = b.eid AND e1.f = b.f
  ", wj_sql))
  dbDisconnect(con, shutdown = TRUE)

  dt[, `:=`(holder = as.integer(wj > 0), win_d = as.numeric(r1 - r0),
            dN = nh1_ex - nh0_ex, lnh0 = log(nh0_ex))]
  dc <- dt[q_cut(dN) & q_cut(n_ent) & q_cut(n_oth_ex)]
  m_dN  <- feols(dN       ~ holder + nh0_ex + lnh0 + win_d | eid + f, dc, cluster = ~ eid + f)
  m_ent <- feols(n_ent    ~ holder + nh0_ex + lnh0 + win_d | eid + f, dc, cluster = ~ eid + f)
  m_ex  <- feols(n_oth_ex ~ holder + nh0_ex + lnh0 + win_d | eid + f, dc, cluster = ~ eid + f)

  sz <- dt[holder == 1 & !is.na(w_new_avg) & !is.na(w_med0)]
  sz[, `:=`(wj_p = wins(wj * 100), wmed_p = wins(w_med0 * 100), wnew_p = wins(w_new_avg * 100))]
  m_sz <- feols(wnew_p ~ wj_p + wmed_p | eid, sz, cluster = ~ eid + f)

  cat(sprintf("[%s] Count N=%d: dN=%.3f(%.3f) | n_ent=%.3f | n_ex=%.3f || Sizing N=%d: wj=%.3f(%.3f), wmed=%.3f(%.3f)\n",
              label, nobs(m_dN), coef(m_dN)[["holder"]], se(m_dN)[["holder"]],
              coef(m_ent)[["holder"]], coef(m_ex)[["holder"]],
              nobs(m_sz), coef(m_sz)[["wj_p"]], se(m_sz)[["wj_p"]],
              coef(m_sz)[["wmed_p"]], se(m_sz)[["wmed_p"]]))

  list(n_cnt = nobs(m_dN), dN = coef(m_dN)[["holder"]], dN_se = se(m_dN)[["holder"]],
       n_ent = coef(m_ent)[["holder"]], n_ex = coef(m_ex)[["holder"]],
       n_sz = nobs(m_sz), sz_wj = coef(m_sz)[["wj_p"]], sz_wj_se = se(m_sz)[["wj_p"]],
       sz_med = coef(m_sz)[["wmed_p"]], sz_med_se = se(m_sz)[["wmed_p"]])
}

## ---- 1 & 2. CRSP MF Full & N-PORT Era (>= 2019Q3) ---------------------------
cat("=== 1 & 2. CRSP MF FULL & POST-2019Q3 N-PORT ===\n")
mn     <- setDT(read_parquet(p_work("main.parquet"), col_select = c("f", "eid", "k", "wj100", "rho", "top", "y", "fe", "ek")))
fea_dt <- setDT(read_parquet(p_work("t_fea.parquet"), col_select = c("eid", "f", "r0")))
fea_dt[, r0 := as.Date(r0)]
mn    <- merge(mn, fea_dt, by = c("eid", "f"), all.x = TRUE)
mn_np <- mn[r0 >= as.Date("2019-09-30")]

m_crsp_top <- feols(y ~ wj100:top | fe + ek, mn,    cluster = ~ eid + f)
m_np_top   <- feols(y ~ wj100:top | fe + ek, mn_np, cluster = ~ eid + f)
cat(sprintf("[CRSP Full]  top=%.4f(%.4f) N=%d\n", coef(m_crsp_top)[[1]], se(m_crsp_top)[[1]], nobs(m_crsp_top)))
cat(sprintf("[CRSP NPORT] top=%.4f(%.4f) N=%d\n", coef(m_np_top)[[1]],   se(m_np_top)[[1]],   nobs(m_np_top)))
rm(mn, mn_np, fea_dt); gc()

res$crsp_full  <- c(list(n_int = nobs(m_crsp_top), b_top = coef(m_crsp_top)[[1]], se_top = se(m_crsp_top)[[1]]),
                    run_count_and_sizing("iia.duckdb", "fea", "CRSP Full"))
res$crsp_nport <- c(list(n_int = nobs(m_np_top),   b_top = coef(m_np_top)[[1]],   se_top = se(m_np_top)[[1]]),
                    run_count_and_sizing("iia.duckdb", "fea", "CRSP NPORT >=2019Q3", r0_min = "2019-09-30"))

## ---- 3 & 4. Thomson S12 & 13F Institutions ----------------------------------
run_us_other <- function(pfile, sfile, db_file, label) {
  ps <- setDT(read_parquet(p_work(pfile)))[ash0 > 0 & ash1 > 0]
  sm <- setDT(read_parquet(p_work(sfile)))[, .(eid, k, rho)]
  sm[, top := as.integer(rho >= quantile(rho, 0.90, na.rm = TRUE)), by = eid]
  ps <- merge(ps, sm, by = c("eid", "k"))
  ps[, `:=`(y = wins(log(ash1 / ash0)), wj100 = wj * 100)]
  ps[, fe := .GRP, by = .(eid, f)]
  ps[, ek := .GRP, by = .(eid, k)]
  m_top <- feols(y ~ wj100:top | fe + ek, ps, cluster = ~ eid + f)
  cat(sprintf("[%s] Intensive top=%.4f(%.4f) N=%d\n", label, coef(m_top)[[1]], se(m_top)[[1]], nobs(m_top)))
  rm(ps, sm); gc()
  c(list(n_int = nobs(m_top), b_top = coef(m_top)[[1]], se_top = se(m_top)[[1]]),
    run_count_and_sizing(db_file, "fe", label))
}

cat("\n=== 3. THOMSON S12 ===\n")
res$s12 <- run_us_other("pss12.parquet", "sims12.parquet", "iias12.duckdb", "Thomson S12")
cat("\n=== 4. 13F INSTITUTIONS ===\n")
res$inst_13f <- run_us_other("ps13f.parquet", "sim13f.parquet", "iia13f.duckdb", "13F Inst.")

## ---- 5. China CSMAR Active Mutual Funds (2006-2024) ------
cat("\n=== 5. CHINESE ACTIVE MUTUAL FUNDS (CSMAR, 2006-2024) ===\n")
con_cn <- db_connect()
db_exec(con_cn, "
  CREATE TABLE mret0 AS
  SELECT lpad(CAST(stkcd AS VARCHAR), 6, '0') stkcd,
         CAST(strptime(CAST(trdmnt AS VARCHAR), '%Y%m') AS DATE) mo,
         mretwd ret, mretnd, mclsprc
  FROM read_parquet('{WRDS}/csmar_trade/trd_mnth/*.parquet')
  WHERE mretwd IS NOT NULL AND markettype IN (1, 4, 16, 32, 64);
  CREATE TABLE mret AS
  WITH lag_m AS (
    SELECT stkcd, mo, ret, mretnd, mclsprc,
           lag(mclsprc) OVER (PARTITION BY stkcd ORDER BY mo) p_lag,
           lag(mo) OVER (PARTITION BY stkcd ORDER BY mo) mo_lag
    FROM mret0
  ),
  sp AS (
    SELECT stkcd, mo, ret,
           CASE WHEN p_lag > 0 AND mclsprc > 0 AND mretnd IS NOT NULL
                     AND date_diff('month', mo_lag, mo) = 1
                     AND (1 + mretnd) * p_lag / mclsprc BETWEEN 0.05 AND 20
                     AND abs((1 + mretnd) * p_lag / mclsprc - 1) > 0.05
                THEN (1 + mretnd) * p_lag / mclsprc ELSE 1.0 END AS split_r
    FROM lag_m
  )
  SELECT stkcd, mo, ret,
         exp(sum(ln(split_r)) OVER (PARTITION BY stkcd ORDER BY mo)) AS cum_split
  FROM sp;
  CREATE TABLE co_delist AS
  SELECT DISTINCT lpad(CAST(stkcd AS VARCHAR), 6, '0') stkcd
  FROM read_parquet('{WRDS}/csmar_trade/trd_co/*.parquet')
  WHERE statco = 'D';
  CREATE TABLE last_mo AS SELECT stkcd, max(mo) last_m FROM mret GROUP BY 1;
  CREATE TABLE delist AS
  SELECT l.stkcd j, l.last_m FROM last_mo l
  SEMI JOIN co_delist d ON d.stkcd = l.stkcd
  WHERE l.last_m >= DATE '2006-01-01' AND l.last_m <= (SELECT max(last_m) - INTERVAL 6 MONTH FROM last_mo);
  CREATE TABLE act_cn AS
  SELECT DISTINCT masterfundcode
  FROM read_parquet('{WRDS}/csmar_funds/fund_maininfo/*.parquet')
  WHERE isindexfund = 2 AND isetf = 2 AND isqdii = 2 AND isactiveorpassive = 1
    AND category IN ('Stock Fund', 'Hybrid Fund');
  CREATE TABLE fh_raw AS
  SELECT p.masterfundcode f, CAST(p.enddate AS DATE) r, lpad(CAST(p.symbol AS VARCHAR), 6, '0') k,
         sum(p.shares) sh, sum(p.marketvalue) mv
  FROM read_parquet('{WRDS}/csmar_funds/fund_portfolio_stock/*.parquet') p
  SEMI JOIN act_cn a ON a.masterfundcode = p.masterfundcode
  WHERE p.reporttypeid IN (5, 6) AND p.investmenttype = 3
    AND month(CAST(p.enddate AS DATE)) IN (6, 12) AND p.shares > 0 AND p.marketvalue > 0
  GROUP BY 1, 2, 3;
  CREATE TABLE fh AS
  SELECT h.f, h.r, h.k,
         h.sh / coalesce(m.cum_split, 1.0) AS sh,
         h.mv
  FROM fh_raw h
  LEFT JOIN mret m ON m.stkcd = h.k AND m.mo = date_trunc('month', h.r);
  CREATE TABLE fcnt AS SELECT f, r, count(*) n_stk, sum(mv) tot_mv FROM fh GROUP BY 1, 2 HAVING count(*) >= 20;
  CREATE TABLE fh2 AS SELECT h.f, h.r, h.k, h.sh, h.mv, h.mv / c.tot_mv w, c.n_stk, c.tot_mv FROM fh h JOIN fcnt c USING (f, r);
  CREATE TABLE ev_cn AS
  SELECT row_number() OVER (ORDER BY d.j) eid, d.j, d.last_m,
         CASE WHEN month(d.last_m) <= 6 THEN make_date(year(d.last_m) - 1, 12, 31) ELSE make_date(year(d.last_m), 6, 30) END r0,
         CASE WHEN month(d.last_m) <= 6 THEN make_date(year(d.last_m), 6, 30) ELSE make_date(year(d.last_m), 12, 31) END r1
  FROM delist d;
  CREATE TABLE holders AS
  SELECT e.eid, h0.f, h0.w wj, h0.n_stk nh0, h0.tot_mv eqv0
  FROM ev_cn e JOIN fh2 h0 ON h0.r = e.r0 AND h0.k = e.j JOIN fcnt c1 ON c1.f = h0.f AND c1.r = e.r1;
  CREATE TABLE active_ev AS SELECT eid, count(*) n_hold FROM holders GROUP BY 1 HAVING count(*) >= 3;
  CREATE TABLE fe_cn AS
  SELECT h.eid, h.f, h.wj, h.nh0, h.eqv0 FROM holders h SEMI JOIN active_ev USING (eid)
  UNION ALL
  SELECT e.eid, c0.f, 0.0 wj, c0.n_stk nh0, c0.tot_mv eqv0
  FROM active_ev ae JOIN ev_cn e USING (eid)
  JOIN fcnt c0 ON c0.r = e.r0 JOIN fcnt c1 ON c1.f = c0.f AND c1.r = e.r1
  LEFT JOIN holders h ON h.eid = e.eid AND h.f = c0.f
  WHERE h.f IS NULL
  QUALIFY row_number() OVER (PARTITION BY e.eid ORDER BY hash(c0.f, e.eid)) <= 50;
")

pan_cn <- db_query(con_cn, "
  SELECT f.eid, f.f, f.wj * 100 wj100, h0.k, ln(h1.sh / h0.sh) y, e.j, date_trunc('month', e.r0) m0
  FROM fe_cn f JOIN ev_cn e USING (eid)
  JOIN fh2 h0 ON h0.f = f.f AND h0.r = e.r0
  JOIN fh2 h1 ON h1.f = f.f AND h1.r = e.r1 AND h1.k = h0.k
  WHERE h0.k <> e.j
")
mret   <- db_query(con_cn, "SELECT stkcd, mo, ret FROM mret WHERE mo >= DATE '2000-01-01'")
cn_cnt <- db_query(con_cn, "
  WITH base AS (
    SELECT f.eid, f.f, f.wj, f.nh0, f.eqv0, e.j, e.r0, e.r1
    FROM fe_cn f JOIN ev_cn e USING (eid) WHERE f.nh0 BETWEEN 20 AND 100
  ),
  h0_u AS (
    SELECT b.eid, b.f, h0.k, h0.mv, max(CASE WHEN h0.k = b.j THEN 1 ELSE 0 END) AS is_j
    FROM base b JOIN fh2 h0 ON h0.f = b.f AND h0.r = b.r0 GROUP BY 1, 2, 3, 4
  ),
  h1_u AS (
    SELECT b.eid, b.f, h1.k, h1.mv
    FROM base b JOIN fh2 h1 ON h1.f = b.f AND h1.r = b.r1 GROUP BY 1, 2, 3, 4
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
  SELECT b.eid, b.f, b.r0, b.r1, b.wj,
         j.nh0_ex, j.nh1_ex, j.n_ent, j.n_oth_ex,
         m0.med_mv0 / b.eqv0 AS w_med0,
         j.avg_ent_mv / nullif(e1.eqv1, 0) AS w_new_avg
  FROM base b JOIN joined j ON j.eid = b.eid AND j.f = b.f
  LEFT JOIN med0 m0 ON m0.eid = b.eid AND m0.f = b.f
  LEFT JOIN eq1 e1 ON e1.eid = b.eid AND e1.f = b.f
")
dbDisconnect(con_cn, shutdown = TRUE)

mret[, mo := as.IDate(mo)]; setkey(mret, stkcd, mo)
u_ev <- unique(pan_cn[, .(eid, j, m0 = as.IDate(m0))])
cor_list <- vector("list", nrow(u_ev))
for (i in seq_len(nrow(u_ev))) {
  ei <- u_ev$eid[i]; ji <- u_ev$j[i]; m0i <- u_ev$m0[i]
  m_lo <- seq(m0i, by = "-1 month", length.out = 60)[60]
  rj <- mret[.(ji)][mo >= m_lo & mo <= m0i, .(mo, rj = ret)]
  if (nrow(rj) < 24) next
  ks <- unique(pan_cn[eid == ei, k])
  rk <- merge(mret[.(ks)][mo >= m_lo & mo <= m0i, .(k = stkcd, mo, rk = ret)], rj, by = "mo")
  cc <- rk[, if (.N >= 24) list(rho = cor(rj, rk)) else list(rho = NA_real_), by = k][!is.na(rho)]
  if (nrow(cc)) { cc[, eid := ei]; cor_list[[i]] <- cc }
}

pan_cn <- merge(pan_cn, rbindlist(cor_list), by = c("eid", "k"))
pan_cn[, y := wins(y)]
pan_cn[, top := as.integer(rho >= quantile(rho, 0.9, na.rm = TRUE)), by = eid]
m_cn_top <- feols(y ~ I(wj100 * top) | eid^f + eid^k, pan_cn, cluster = ~ eid + f)

cn_cnt[, `:=`(holder = as.integer(wj > 0), dN = nh1_ex - nh0_ex, lnh0 = log(nh0_ex))]
cnc <- cn_cnt[q_cut(dN) & q_cut(n_ent) & q_cut(n_oth_ex)]
m_cn_dN <- feols(dN ~ holder + nh0_ex + lnh0 | eid + f, cnc, cluster = ~ eid + f)
cn_sz <- cn_cnt[holder == 1 & !is.na(w_new_avg) & !is.na(w_med0)]
cn_sz[, `:=`(wj_p = wins(wj * 100), wmed_p = wins(w_med0 * 100), wnew_p = wins(w_new_avg * 100))]
m_cn_sz <- feols(wnew_p ~ wj_p + wmed_p | eid, cn_sz, cluster = ~ eid + f)

res$china <- list(
  n_deals = uniqueN(pan_cn$eid), n_int = nobs(m_cn_top),
  b_top = coef(m_cn_top)[[1]], se_top = se(m_cn_top)[[1]],
  dN = coef(m_cn_dN)[["holder"]], dN_se = se(m_cn_dN)[["holder"]],
  sz_wj = coef(m_cn_sz)[["wj_p"]], sz_wj_se = se(m_cn_sz)[["wj_p"]],
  sz_med = coef(m_cn_sz)[["wmed_p"]], sz_med_se = se(m_cn_sz)[["wmed_p"]]
)
cat(sprintf("[China CSMAR] Deals=%d | top=%.4f(%.4f) | dN=%.3f(%.3f) | wj=%.3f(%.3f), wmed=%.3f(%.3f)\n",
            res$china$n_deals, res$china$b_top, res$china$se_top,
            res$china$dN, res$china$dN_se, res$china$sz_wj, res$china$sz_wj_se,
            res$china$sz_med, res$china$sz_med_se))

saveRDS(res, p_work("res_17_us_cross_and_china.rds"))
cat("Saved res_17_us_cross_and_china.rds.\n")
