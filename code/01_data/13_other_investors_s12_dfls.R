# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/13_other_investors_s12_dfls.R
# Purpose: Rebuild Thomson S12 mutual fund panel with MFLINKS aggregation following Chen (2025).
# ==============================================================================
source("code/00_config.R")

## Thomson S12 mutual funds, rebuilt as in the Chen (2025) package (replication review fix 7): last fdate per
## fundno-rdate; funds linked to MFLINKS wficn; one fundno per wficn-rdate (last fdate, ties by largest assets); one
## report per wficn-quarter (largest equity value); objectives IOC 2, 3, 4, 9 or missing; index-like names dropped
## (INDEX, INDX, IDX, MARKET, S&P, ETF, SPDR, ISHARES). Otherwise the same design as 09b_s12.R; fund = wficn.
suppressMessages({library(duckdb); library(data.table)})
W <- WORK_DIR
con <- db_connect("iias12_dfls.duckdb", tmp_subdir = "tmps12d")
dbExecute(con, sql_path(sprintf("CREATE OR REPLACE TABLE ev AS SELECT * FROM read_parquet('%s')", file.path(W, "ev.parquet"))))
dbExecute(con, sql_path("CREATE OR REPLACE TABLE msf AS SELECT permno, last_day(date) mo, cfacshr, abs(prc) prc, hsiccd
  FROM read_parquet('{WRDS}/crsp_a_stock/msf/*.parquet') WHERE date >= '2001-01-01'"))
dbExecute(con, sql_path("CREATE OR REPLACE TABLE rep AS
  WITH t1 AS (SELECT fundno::BIGINT fundno, rdate, fdate, assets, ioc, upper(fundname) nm FROM read_parquet('{WRDS}/tr_mutualfunds/s12type1/*.parquet')
              WHERE rdate >= '2001-06-30'),
       lastf AS (SELECT * FROM (SELECT *, row_number() OVER (PARTITION BY fundno, rdate ORDER BY fdate DESC, assets DESC NULLS LAST, nm) rn FROM t1) WHERE rn = 1),
       lk AS (SELECT l.*, m.wficn::BIGINT wficn FROM lastf l JOIN (SELECT DISTINCT fundno::BIGINT fundno, fdate, wficn FROM read_parquet('{WRDS}/mflinks_all/mflink2/*.parquet') WHERE wficn IS NOT NULL) m
              ON m.fundno = l.fundno AND m.fdate = l.fdate
              WHERE (l.ioc IN (2, 3, 4, 9) OR l.ioc IS NULL) AND NOT regexp_matches(coalesce(l.nm, ''), 'INDEX|INDX|IDX|MARKET|S&P|ETF|SPDR|ISHARES')),
       one AS (SELECT * FROM (SELECT *, row_number() OVER (PARTITION BY wficn, rdate ORDER BY fdate DESC, assets DESC NULLS LAST, fundno) rn2 FROM lk) WHERE rn2 = 1)
  SELECT wficn f, fundno, rdate r, fdate FROM one"))
dbExecute(con, sql_path("CREATE OR REPLACE TABLE h0 AS
  WITH s AS (SELECT fundno::BIGINT fundno, rdate, fdate, cusip, shares FROM read_parquet('{WRDS}/tr_mutualfunds/s12/*.parquet')
             WHERE rdate >= '2001-06-30' AND shares > 0 AND cusip IS NOT NULL),
       n AS (SELECT permno, ncusip, namedt, nameendt FROM read_parquet('{WRDS}/crsp_a_stock/msenames/*.parquet') WHERE ncusip IS NOT NULL AND shrcd IN (10,11))
  SELECT rep.f, rep.r, n.permno k, sum(s.shares * mf.cfacshr) ash, sum(s.shares * mf.cfacshr / mr.cfacshr * mr.prc) mv
  FROM s JOIN rep ON rep.fundno = s.fundno AND rep.r = s.rdate AND rep.fdate = s.fdate
  JOIN n ON n.ncusip = s.cusip AND s.rdate BETWEEN n.namedt AND n.nameendt
  JOIN msf mf ON mf.permno = n.permno AND mf.mo = last_day(s.fdate)
  JOIN msf mr ON mr.permno = n.permno AND mr.mo = last_day(s.rdate)
  WHERE mf.cfacshr > 0 AND mr.cfacshr > 0 AND mr.prc > 0 GROUP BY 1,2,3"))
## one report per wficn-quarter: the one with the largest equity value
dbExecute(con, sql_path("CREATE OR REPLACE TABLE h AS
  WITH v AS (SELECT f, r, sum(mv) eqv FROM h0 GROUP BY 1,2),
       b AS (SELECT * FROM (SELECT *, row_number() OVER (PARTITION BY f, date_trunc('quarter', r) ORDER BY eqv DESC, r DESC) rn FROM v) WHERE rn = 1)
  SELECT h0.* FROM h0 SEMI JOIN b ON b.f = h0.f AND b.r = h0.r"))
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
dbExecute(con, sql_path(sprintf("COPY ps TO '%s' (FORMAT parquet, COMPRESSION zstd)", file.path(W, "pss12_dfls.parquet"))))
dbExecute(con, sql_path(sprintf("COPY (SELECT DISTINCT eid, k FROM ps) TO '%s' (FORMAT parquet)", file.path(W, "pairss12_dfls.parquet"))))
dbDisconnect(con, shutdown = TRUE)
