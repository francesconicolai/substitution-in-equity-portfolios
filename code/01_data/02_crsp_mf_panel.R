# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/02_crsp_mf_panel.R
# Purpose: Build CRSP mutual fund holdings database and fund-deal-stock panel around cash acquisitions.
# ==============================================================================
source("code/00_config.R")

## Fund x event x other-stock panel of holdings changes around cash acquisitions
suppressMessages({library(duckdb); library(data.table)})
W <- WORK_DIR
con <- db_connect("iia.duckdb")
ev <- fread("out/events.csv")[pct_cash %in% 100]
ev[, eid := .I]
duckdb_register(con, "ev_r", ev[, .(eid, j = permno, A = as.Date(dateann), D = as.Date(dlstdt))])
dbExecute(con, sql_path("CREATE OR REPLACE TABLE ev AS SELECT * FROM ev_r"))

## monthly CRSP: split factor and listing status
dbExecute(con, sql_path("CREATE OR REPLACE TABLE msf AS SELECT permno, last_day(date) mo, cfacshr, abs(prc) prc, ret, hsiccd
  FROM read_parquet('{WRDS}/crsp_a_stock/msf/*.parquet') WHERE date >= '1996-01-01'"))
## stock holdings, split-adjusted shares; coalesce missing permno via historical ncusip and keep latest eff_dt per (f, r, k)
dbExecute(con, sql_path("CREATE OR REPLACE TABLE h AS
  WITH nm AS (SELECT permno, ncusip, namedt, nameendt
              FROM read_parquet('{WRDS}/crsp_a_stock/msenames/*.parquet') WHERE ncusip IS NOT NULL),
       h_has AS (
         SELECT crsp_portno::BIGINT f, TRY_CAST(report_dt AS DATE) r, TRY_CAST(eff_dt AS DATE) ed,
                TRY_CAST(permno AS BIGINT) k, TRY_CAST(nbr_shares AS DOUBLE) sh, TRY_CAST(market_val AS DOUBLE) mv
         FROM read_parquet('{MF:holdings}', union_by_name = true)
         WHERE permno IS NOT NULL AND TRY_CAST(report_dt AS DATE) IS NOT NULL
           AND TRY_CAST(nbr_shares AS DOUBLE) > 0 AND TRY_CAST(market_val AS DOUBLE) > 0
       ),
       h_miss AS (
         SELECT raw.f, raw.r, raw.ed, nm.permno::BIGINT k, raw.sh, raw.mv
         FROM (
           SELECT crsp_portno::BIGINT f, TRY_CAST(report_dt AS DATE) r, TRY_CAST(eff_dt AS DATE) ed,
                  substr(trim(cusip), 1, 8) cusip8, TRY_CAST(nbr_shares AS DOUBLE) sh, TRY_CAST(market_val AS DOUBLE) mv
           FROM read_parquet('{MF:holdings}', union_by_name = true)
           WHERE permno IS NULL AND cusip IS NOT NULL AND TRY_CAST(report_dt AS DATE) IS NOT NULL
             AND TRY_CAST(nbr_shares AS DOUBLE) > 0 AND TRY_CAST(market_val AS DOUBLE) > 0
         ) raw
         JOIN nm ON nm.ncusip = raw.cusip8
         WHERE raw.r BETWEEN nm.namedt AND nm.nameendt
       ),
       by_ed AS (
         SELECT u.f, u.r, u.k, u.ed, sum(u.sh * m.cfacshr) ash, sum(u.mv) mv
         FROM (SELECT * FROM h_has UNION ALL SELECT * FROM h_miss) u
         JOIN msf m ON m.permno = u.k AND m.mo = last_day(u.r)
         WHERE m.cfacshr > 0
         GROUP BY 1, 2, 3, 4
       )
  SELECT f, r, k,
         arg_max(ash, coalesce(ed, DATE '1900-01-01')) ash,
         arg_max(mv,  coalesce(ed, DATE '1900-01-01')) mv
  FROM by_ed
  GROUP BY 1, 2, 3"))
dbExecute(con, sql_path("CREATE OR REPLACE TABLE fr AS SELECT f, r, sum(mv) eqv, count(*) nh FROM h GROUP BY 1,2"))
cat("holdings rows:", dbGetQuery(con, sql_path("SELECT count(*) FROM h"))[[1]], "\n")

## fund-event windows: t0 = last report in (A-190, A]; t1 = first report in (D, D+190]
dbExecute(con, sql_path("CREATE OR REPLACE TABLE fe AS
  WITH t0 AS (SELECT e.eid, fr.f, max(fr.r) r0 FROM ev e JOIN fr ON fr.r > e.A - INTERVAL 190 DAY AND fr.r <= e.A GROUP BY 1,2),
       t1 AS (SELECT e.eid, fr.f, min(fr.r) r1 FROM ev e JOIN fr ON fr.r > e.D AND fr.r <= e.D + INTERVAL 190 DAY GROUP BY 1,2)
  SELECT t0.eid, t0.f, r0, r1, a.eqv eqv0, a.nh nh0, b.eqv eqv1
  FROM t0 JOIN t1 USING (eid, f) JOIN fr a ON a.f = t0.f AND a.r = r0 JOIN fr b ON b.f = t1.f AND b.r = r1
  WHERE a.nh >= 20"))
## exposure to the target at t0
dbExecute(con, sql_path("CREATE OR REPLACE TABLE fe2 AS
  SELECT fe.*, coalesce(h.mv, 0) / fe.eqv0 wj FROM fe JOIN ev USING (eid)
  LEFT JOIN h ON h.f = fe.f AND h.r = fe.r0 AND h.k = ev.j"))
## keep all holders; sample up to 100 non-holders per event (deterministic hash)
dbExecute(con, sql_path("CREATE OR REPLACE TABLE fes AS
  SELECT * FROM fe2 WHERE wj > 0
  UNION ALL
  SELECT * EXCLUDE (rk) FROM (SELECT *, row_number() OVER (PARTITION BY eid ORDER BY hash(f, eid)) rk FROM fe2 WHERE wj = 0) WHERE rk <= 100"))
print(dbGetQuery(con, sql_path("SELECT (wj>0) holder, count(*) n, count(DISTINCT eid) ev, avg(wj) wj FROM fes GROUP BY 1")))

## pairs: other stocks k held at t0 and still listed at t1 month
dbExecute(con, sql_path("CREATE OR REPLACE TABLE pan AS
  SELECT s.eid, s.f, s.wj, a.k, a.mv / s.eqv0 wk0, a.ash ash0, b.ash ash1,
         ln(s.eqv1 / s.eqv0) dlog_eqv
  FROM fes s JOIN ev USING (eid)
  JOIN h a ON a.f = s.f AND a.r = s.r0 AND a.k <> ev.j
  JOIN msf m ON m.permno = a.k AND m.mo = last_day(s.r1) AND m.prc > 0
  LEFT JOIN h b ON b.f = s.f AND b.r = s.r1 AND b.k = a.k"))
print(dbGetQuery(con, sql_path("SELECT count(*) n, avg((ash1 IS NULL)::INT) exit_rate FROM pan")))
dbExecute(con, sql_path(sprintf("COPY pan TO '%s' (FORMAT parquet, COMPRESSION zstd)", file.path(W, "pan.parquet"))))
dbExecute(con, sql_path(sprintf("COPY ev TO '%s' (FORMAT parquet)", file.path(W, "ev.parquet"))))
dbDisconnect(con, shutdown = TRUE)
