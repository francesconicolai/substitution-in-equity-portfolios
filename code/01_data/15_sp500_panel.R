# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/15_sp500_panel.R
# Purpose: Build event panel and first-stage sales data for S&P 500 additions.
# ==============================================================================
source("code/00_config.R")

## S&P 500 additions as demand shocks from index investors. Treated funds: active funds holding the added stock i
## before the announcement (w = its weight); they face higher prices and sell into index demand. Question: where do
## their proceeds go? Same design and outputs as 16 (ps_sp, pairs_sp, ev_sp), plus the first stage (own position).
## Effective date from CRSP dsp500list; announcement assumed at most 10 days earlier, so t0 ends 10 days before.
source("code/lib/build_event_panel.R")
q("CREATE OR REPLACE TABLE sp_ev AS
  WITH a AS (SELECT permno j, start A FROM read_parquet('{WRDS}/crsp_a_indexes/dsp500list/*.parquet')
             WHERE start BETWEEN '2002-06-01' AND '2024-06-30'),
       old AS (SELECT permno, min(mo) first_mo FROM msf GROUP BY 1)
  SELECT row_number() OVER (ORDER BY j, A) eid, j, A, A - INTERVAL 190 DAY t0lo, A - INTERVAL 10 DAY t0hi,
         A t1lo, A + INTERVAL 190 DAY t1hi, NULL::BIGINT xk
  FROM a JOIN old ON old.permno = a.j WHERE old.first_mo <= A - INTERVAL 24 MONTH")
cat("S&P 500 addition events:", dbGetQuery(con, sql_path("SELECT count(*) FROM sp_ev"))[[1]], "\n")
q("CREATE OR REPLACE TABLE sp_trt AS
  WITH t0 AS (SELECT e.eid, e.j, fr.f, max(fr.r) r0 FROM sp_ev e JOIN fr ON fr.r > e.t0lo AND fr.r <= e.t0hi GROUP BY 1,2,3)
  SELECT t0.eid, t0.f, h.mv / fr.eqv w FROM t0 JOIN h ON h.f = t0.f AND h.r = t0.r0 AND h.k = t0.j JOIN fr ON fr.f = t0.f AND fr.r = t0.r0")
build("sp")
## first stage: treated funds' change in log shares of the added stock itself (exit = NA)
q("CREATE OR REPLACE TABLE sp_own AS
  SELECT s.eid, s.f, s.w, a.ash ash0, b.ash ash1
  FROM sp_fes s JOIN sp_ev e USING (eid) JOIN h a ON a.f = s.f AND a.r = s.r0 AND a.k = e.j
  LEFT JOIN h b ON b.f = s.f AND b.r = s.r1 AND b.k = e.j WHERE s.w > 0")
out("sp_own", "sp_own.parquet")
dbDisconnect(con, shutdown = TRUE)
