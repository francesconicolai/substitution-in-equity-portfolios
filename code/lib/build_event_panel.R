# ==============================================================================
# Substitution in Equity Portfolios - Replication Package (Shared Library)
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/lib/build_event_panel.R
# Purpose: Generic DuckDB event-panel builder for IPOs, spin-offs, voluntary exits, and index additions.
# ==============================================================================
source("code/00_config.R")

## Shared setup and generic event-panel builder for 16_entry_switch.R and 20_sp500.R (tables from 02/03/07 in iia.duckdb).
suppressMessages({library(duckdb); library(data.table)})
W <- WORK_DIR
con <- db_connect("iia.duckdb")
q <- function(s) dbExecute(con, sql_path(s))
out <- function(tab, file) q(sprintf("COPY %s TO '%s' (FORMAT parquet, COMPRESSION zstd)", tab, file.path(W, file)))

## generic panel builder. Requires table X_ev(eid, j, A, t0lo, t0hi, t1lo, t1hi) and X_trt(eid, f, w) (treated funds).
## Controls: up to 100 active funds per event with reports in both windows and not treated.
## Pairs: other stocks k (k <> j and k not in X_excl) held at t0 and listed at t1; 60 random + all in j's SIC2.
build <- function(X, sic_month_offset = "- INTERVAL 1 MONTH") {
  q(sprintf("CREATE OR REPLACE TABLE %1$s_fe AS
    WITH t0 AS (SELECT e.eid, fr.f, max(fr.r) r0 FROM %1$s_ev e JOIN fr ON fr.r > e.t0lo AND fr.r <= e.t0hi JOIN act a ON a.f = fr.f GROUP BY 1,2),
         t1 AS (SELECT e.eid, fr.f, min(fr.r) r1 FROM %1$s_ev e JOIN fr ON fr.r > e.t1lo AND fr.r <= e.t1hi GROUP BY 1,2)
    SELECT t0.eid, t0.f, r0, r1, a.eqv eqv0 FROM t0 JOIN t1 USING (eid, f) JOIN fr a ON a.f = t0.f AND a.r = r0 WHERE a.nh >= 20", X))
  q(sprintf("CREATE OR REPLACE TABLE %1$s_fes AS
    SELECT fe.*, t.w FROM %1$s_fe fe JOIN %1$s_trt t USING (eid, f)
    UNION ALL
    SELECT * EXCLUDE (rk) FROM (SELECT fe.*, 0.0 w, row_number() OVER (PARTITION BY fe.eid ORDER BY hash(fe.f, fe.eid)) rk
      FROM %1$s_fe fe ANTI JOIN %1$s_trt t USING (eid, f)) WHERE rk <= 100", X))
  q(sprintf("CREATE OR REPLACE TABLE %1$s_sic AS SELECT e.eid, m.permno, m.hsiccd FROM %1$s_ev e JOIN msf m ON m.mo = last_day(e.A %2$s)", X, sic_month_offset))
  q(sprintf("CREATE OR REPLACE TABLE %1$s_ps AS
    WITH p AS (SELECT s.eid, s.f, s.w, a.k, a.mv / s.eqv0 wk0, a.ash ash0, b.ash ash1,
                      coalesce((s1.hsiccd // 100) = (s2.hsiccd // 100), false) sic2
               FROM %1$s_fes s JOIN %1$s_ev e USING (eid)
               JOIN h a ON a.f = s.f AND a.r = s.r0 AND a.k <> e.j AND a.k <> coalesce(e.xk, -1)
               JOIN msf m ON m.permno = a.k AND m.mo = last_day(s.r1) AND m.prc > 0
               LEFT JOIN h b ON b.f = s.f AND b.r = s.r1 AND b.k = a.k
               LEFT JOIN %1$s_sic s1 ON s1.eid = s.eid AND s1.permno = e.j
               LEFT JOIN %1$s_sic s2 ON s2.eid = s.eid AND s2.permno = a.k),
         r AS (SELECT *, row_number() OVER (PARTITION BY eid, f ORDER BY hash(k, eid, f)) rk FROM p)
    SELECT * EXCLUDE (rk), rk <= 60 AS in_rand FROM r WHERE rk <= 60 OR sic2", X))
  print(dbGetQuery(con, sprintf("SELECT (w > 0) treated, count(*) n, count(DISTINCT (eid, f)) fe, count(DISTINCT eid) ev, avg(w) w FROM %s_ps GROUP BY 1", X)))
  out(sprintf("(SELECT eid, j, A FROM %s_ev)", X), sprintf("ev_%s.parquet", X))
  out(sprintf("%s_ps", X), sprintf("ps_%s.parquet", X))
  out(sprintf("(SELECT DISTINCT eid, k FROM %s_ps)", X), sprintf("pairs_%s.parquet", X))
}
