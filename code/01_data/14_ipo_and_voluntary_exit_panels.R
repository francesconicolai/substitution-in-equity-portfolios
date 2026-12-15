# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/14_ipo_and_voluntary_exit_panels.R
# Purpose: Build event panels for IPO entries and voluntary full exits (Slide a-events).
# ==============================================================================
source("code/00_config.R")
source("code/lib/build_event_panel.R")

## (1) IPO entries: SDC US IPOs matched (6-digit issuer CUSIP) to common stocks
q("CREATE OR REPLACE TABLE ipo_ev AS
  WITH s AS (SELECT DISTINCT left(cusip, 6) nc, ipodate FROM read_parquet('{WRDS}/tr_sdc_ni/wrds_ni_details/*.parquet')
             WHERE ipo = 'Yes' AND nation = 'United States' AND ipodate BETWEEN '2002-01-01' AND '2023-12-31' AND cusip IS NOT NULL),
       n AS (SELECT DISTINCT permno, left(ncusip, 6) ncusip FROM read_parquet('{WRDS}/crsp_a_stock/msenames/*.parquet') WHERE shrcd IN (10, 11)),
       fm AS (SELECT permno, min(mo) first_mo FROM msf GROUP BY 1),
       x AS (SELECT n.permno j, min(s.ipodate) A FROM s JOIN n ON n.ncusip = s.nc JOIN fm ON fm.permno = n.permno
             WHERE fm.first_mo BETWEEN last_day(s.ipodate) AND last_day(s.ipodate + INTERVAL 1 MONTH) GROUP BY 1)
  SELECT row_number() OVER (ORDER BY j) eid, j, A, A - INTERVAL 190 DAY t0lo, A t0hi, A t1lo, A + INTERVAL 190 DAY t1hi, NULL::BIGINT xk FROM x")
cat("IPO events:", db_query(con, "SELECT count(*) n FROM ipo_ev")$n, "\n")

q("CREATE OR REPLACE TABLE ipo_trt AS
  WITH t1 AS (SELECT e.eid, e.j, fr.f, min(fr.r) r1 FROM ipo_ev e JOIN fr ON fr.r > e.t1lo AND fr.r <= e.t1hi GROUP BY 1,2,3)
  SELECT t1.eid, t1.f, h.mv / fr.eqv w FROM t1 JOIN h ON h.f = t1.f AND h.r = t1.r1 AND h.k = t1.j JOIN fr ON fr.f = t1.f AND fr.r = t1.r1")
build("ipo", "+ INTERVAL 1 MONTH")

## (2) Voluntary full exits: quarter-end to quarter-end exits of stocks that remain listed
q("CREATE OR REPLACE TABLE qfr AS SELECT f, r, eqv FROM fr WHERE month(r) IN (3, 6, 9, 12) AND r = last_day(r) AND f IN (SELECT f FROM act)")
q("CREATE OR REPLACE TABLE ex AS
  WITH pairs AS (SELECT a.f, a.r r0, b.r r1, a.eqv FROM qfr a JOIN qfr b ON b.f = a.f AND b.r = last_day(a.r + INTERVAL 3 MONTH)),
       e AS (SELECT p.f, p.r0, p.r1, h0.k j, h0.mv / p.eqv w FROM pairs p JOIN h h0 ON h0.f = p.f AND h0.r = p.r0
             WHERE h0.mv / p.eqv >= 0.005
               AND NOT EXISTS (SELECT 1 FROM h h1 WHERE h1.f = p.f AND h1.r = p.r1 AND h1.k = h0.k)),
       live AS (SELECT e.* FROM e JOIN msf m ON m.permno = e.j AND m.mo = last_day(e.r1 + INTERVAL 3 MONTH) AND m.prc > 0),
       one AS (SELECT f, r0 FROM live GROUP BY 1,2 HAVING count(*) = 1)
  SELECT live.* FROM live JOIN one USING (f, r0)")
q("CREATE OR REPLACE TABLE sw_ev0 AS
  SELECT j, r0, count(*) nex FROM ex GROUP BY 1,2 HAVING count(*) >= 3")
q("CREATE OR REPLACE TABLE sw_ev AS
  SELECT row_number() OVER (ORDER BY j, r0) eid, j, r0 + INTERVAL 1 DAY A, r0 - INTERVAL 1 DAY t0lo, r0 t0hi,
         last_day(r0 + INTERVAL 3 MONTH) - INTERVAL 1 DAY t1lo, last_day(r0 + INTERVAL 3 MONTH) t1hi, NULL::BIGINT xk
  FROM (SELECT * FROM sw_ev0 ORDER BY hash(j, r0) LIMIT 2500)")
cat("Voluntary exit events:", db_query(con, "SELECT count(*) n FROM sw_ev")$n, "\n")

q("CREATE OR REPLACE TABLE sw_trt AS SELECT e.eid, x.f, x.w FROM sw_ev e JOIN ex x ON x.j = e.j AND x.r0 = e.t0hi")
build("sw")

dbDisconnect(con, shutdown = TRUE)
