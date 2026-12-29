# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/11_other_investors_s12.R
# Purpose: Build Thomson Reuters S12 mutual fund holdings panel around cash acquisitions.
# ==============================================================================
source("code/00_config.R")

## Thomson S12 mutual funds: same design as 02/03 and 09; fund = S12 fundno. Domestic equity (modal IOC 2/3/4),
## names indicating index funds or ETFs dropped.
suppressMessages({library(duckdb); library(data.table)})
W <- WORK_DIR
con <- db_connect("iias12.duckdb", tmp_subdir = "tmps12")
dbExecute(con, sql_path(sprintf("CREATE OR REPLACE TABLE ev AS SELECT * FROM read_parquet('%s')", file.path(W, "ev.parquet"))))
dbExecute(con, sql_path("CREATE OR REPLACE TABLE msf AS SELECT permno, last_day(date) mo, cfacshr, abs(prc) prc, hsiccd
  FROM read_parquet('{WRDS}/crsp_a_stock/msf/*.parquet') WHERE date >= '2001-01-01'"))
## first filing per manager-report date; CUSIP -> PERMNO by historical NCUSIP at rdate (fallback to fdate); split-adjust at file month
dbExecute(con, sql_path("CREATE OR REPLACE TABLE h AS
  WITH keep AS (SELECT fundno::BIGINT f FROM read_parquet('{WRDS}/tr_mutualfunds/s12type1/*.parquet')
                GROUP BY 1 HAVING mode(ioc ORDER BY rdate DESC, fdate DESC, ioc) IN (2,3,4)
                   AND NOT bool_or(regexp_matches(upper(fundname), 'INDEX|ETF|SPDR|ISHARES|IDX|S&P 500|VIPER'))),
       s AS (SELECT fundno::BIGINT f, rdate r, fdate, cusip, shares FROM read_parquet('{WRDS}/tr_mutualfunds/s12/*.parquet')
             WHERE rdate >= '2001-06-30' AND shares > 0 AND cusip IS NOT NULL AND fundno::BIGINT IN (SELECT f FROM keep)),
       fst AS (SELECT f, r, min(fdate) fd FROM s GROUP BY 1,2),
       n AS (SELECT permno, ncusip, namedt, nameendt FROM read_parquet('{WRDS}/crsp_a_stock/msenames/*.parquet') WHERE ncusip IS NOT NULL AND shrcd IN (10,11)),
       m_id AS (SELECT s.f, s.r, s.fdate, s.shares, coalesce(nr.permno, nf.permno) k
                FROM s JOIN fst ON fst.f = s.f AND fst.r = s.r AND fst.fd = s.fdate
                LEFT JOIN n nr ON nr.ncusip = s.cusip AND s.r BETWEEN nr.namedt AND nr.nameendt
                LEFT JOIN n nf ON nf.ncusip = s.cusip AND s.fdate BETWEEN nf.namedt AND nf.nameendt
                WHERE coalesce(nr.permno, nf.permno) IS NOT NULL)
  SELECT s.f, s.r, s.k, sum(s.shares * mf.cfacshr) ash, sum(s.shares * mf.cfacshr / mr.cfacshr * mr.prc) mv
  FROM m_id s
  JOIN msf mf ON mf.permno = s.k AND mf.mo = last_day(s.fdate)
  JOIN msf mr ON mr.permno = s.k AND mr.mo = last_day(s.r)
  WHERE mf.cfacshr > 0 AND mr.cfacshr > 0 AND mr.prc > 0
  GROUP BY 1,2,3"))
dbExecute(con, sql_path("CREATE OR REPLACE TABLE fr AS SELECT f, r, sum(mv) eqv, count(*) nh FROM h GROUP BY 1,2"))
cat("S12 holdings rows:", dbGetQuery(con, sql_path("SELECT count(*) FROM h"))[[1]], "\n")
dbExecute(con, sql_path("CREATE OR REPLACE TABLE fe AS
  WITH t0 AS (SELECT e.eid, fr.f, max(fr.r) r0 FROM ev e JOIN fr ON fr.r > e.A - INTERVAL 190 DAY AND fr.r <= e.A GROUP BY 1,2),
       t1 AS (SELECT e.eid, fr.f, min(fr.r) r1 FROM ev e JOIN fr ON fr.r > e.D AND fr.r <= e.D + INTERVAL 190 DAY GROUP BY 1,2)
  SELECT t0.eid, t0.f, r0, r1, a.eqv eqv0, a.nh nh0 FROM t0 JOIN t1 USING (eid, f)
  JOIN fr a ON a.f = t0.f AND a.r = r0 WHERE a.nh >= 20"))
dbExecute(con, sql_path("CREATE OR REPLACE TABLE fe2 AS SELECT fe.*, coalesce(h.mv, 0) / fe.eqv0 wj FROM fe JOIN ev USING (eid)
  LEFT JOIN h ON h.f = fe.f AND h.r = fe.r0 AND h.k = ev.j"))
dbExecute(con, sql_path("CREATE OR REPLACE TABLE fes AS SELECT * FROM fe2 WHERE wj > 0 UNION ALL
  SELECT * EXCLUDE (rk) FROM (SELECT *, row_number() OVER (PARTITION BY eid ORDER BY hash(f, eid)) rk FROM fe2 WHERE wj = 0) WHERE rk <= 100"))
dbExecute(con, sql_path("CREATE OR REPLACE TABLE sic AS SELECT e.eid, m.permno, m.hsiccd FROM ev e JOIN msf m ON m.mo = last_day(e.A - INTERVAL 1 MONTH)"))
dbExecute(con, sql_path("CREATE OR REPLACE TABLE ps AS
  WITH p AS (SELECT s.eid, s.f, s.wj, a.k, a.ash ash0, b.ash ash1,
                    coalesce((s1.hsiccd // 100) = (s2.hsiccd // 100), false) sic2, coalesce((s1.hsiccd // 10) = (s2.hsiccd // 10), false) sic3
             FROM fes s JOIN ev USING (eid)
             JOIN h a ON a.f = s.f AND a.r = s.r0 AND a.k <> ev.j
             JOIN msf m ON m.permno = a.k AND m.mo = last_day(s.r1) AND m.prc > 0
             LEFT JOIN h b ON b.f = s.f AND b.r = s.r1 AND b.k = a.k
             LEFT JOIN sic s1 ON s1.eid = s.eid AND s1.permno = ev.j
             LEFT JOIN sic s2 ON s2.eid = s.eid AND s2.permno = a.k),
       q AS (SELECT *, row_number() OVER (PARTITION BY eid, f ORDER BY hash(k, eid, f)) rk,
                       row_number() OVER (PARTITION BY eid, f, sic2 ORDER BY hash(k, eid, f)) rk2 FROM p)
  SELECT * EXCLUDE (rk, rk2) FROM q WHERE rk <= 60 OR (sic2 AND rk2 <= 60)"))
print(dbGetQuery(con, sql_path("SELECT (wj > 0) holder, count(*) n, count(DISTINCT (eid, f)) fe, avg((ash1 IS NULL)::INT) exit FROM ps GROUP BY 1")))
dbExecute(con, sql_path(sprintf("COPY ps TO '%s' (FORMAT parquet, COMPRESSION zstd)", file.path(W, "pss12.parquet"))))
dbExecute(con, sql_path(sprintf("COPY (SELECT DISTINCT eid, k FROM ps) TO '%s' (FORMAT parquet)", file.path(W, "pairss12.parquet"))))
dbDisconnect(con, shutdown = TRUE)
