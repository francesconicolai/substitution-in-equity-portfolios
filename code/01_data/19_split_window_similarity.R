# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/19_split_window_similarity.R
# Purpose: Compute split-window (-60..-31 and -30..-1) covariances and correlations for ORIV.
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(duckdb); library(data.table); library(arrow)})

con <- db_connect("iia.duckdb")

db_exec(con, sprintf(
  "CREATE OR REPLACE TABLE prs AS SELECT DISTINCT eid, k FROM read_parquet('%s') WHERE y IS NOT NULL",
  p_work("main.parquet")
))
db_exec(con, "CREATE OR REPLACE TABLE win2 AS
  SELECT eid, last_day(date_trunc('month', A) - INTERVAL (g.i) MONTH) mo,
         CASE WHEN g.i <= 30 THEN 'B' ELSE 'A' END half
  FROM ev, range(1, 61) g(i)")

## Pair moments by half (months -60..-31 = A, -30..-1 = B; >= 15 overlapping months)
db_exec(con, "CREATE OR REPLACE TABLE simh AS
  WITH rj AS (
    SELECT w.eid, w.mo, w.half, m.ret rj
    FROM win2 w JOIN ev USING (eid) JOIN msf m ON m.permno = ev.j AND m.mo = w.mo
    WHERE m.ret IS NOT NULL
  )
  SELECT p.eid, p.k, rj.half, corr(m.ret, rj.rj) rho, 12 * covar_samp(m.ret, rj.rj) cov12, count(*) n
  FROM prs p JOIN rj ON rj.eid = p.eid JOIN msf m ON m.permno = p.k AND m.mo = rj.mo
  WHERE m.ret IS NOT NULL GROUP BY 1,2,3 HAVING count(*) >= 15")

db_exec(con, sprintf(
  "COPY (PIVOT simh ON half USING first(rho) AS rho, first(cov12) AS cov12 GROUP BY eid, k) TO '%s' (FORMAT parquet)",
  p_work("sim_half.parquet")
))

## Holder portfolio covariance by half (weights fixed at t0), chunked by eid % 10 to bound temp spill
db_exec(con, "CREATE OR REPLACE TABLE prt2 (eid BIGINT, f BIGINT, mo DATE, half VARCHAR, rp DOUBLE)")
for (b in 0:9) {
  db_exec(con, sprintf("INSERT INTO prt2
    SELECT hw.eid, hw.f, w.mo, w.half, sum(hw.w * m.ret) / sum(hw.w) rp
    FROM hw JOIN win2 w USING (eid) JOIN msf m ON m.permno = hw.k AND m.mo = w.mo
    WHERE m.ret IS NOT NULL AND (hw.eid %% 10) = %d
    GROUP BY 1,2,3,4", b))
}

db_exec(con, sprintf(
  "CREATE OR REPLACE TABLE p_hold AS SELECT DISTINCT eid, f, k FROM read_parquet('%s') WHERE wj > 0 AND y IS NOT NULL",
  p_work("main.parquet")
))
db_exec(con, "CREATE OR REPLACE TABLE covp_h_raw (eid BIGINT, f BIGINT, k BIGINT, half VARCHAR, covp12 DOUBLE)")
for (b in 0:9) {
  db_exec(con, sprintf("INSERT INTO covp_h_raw
    SELECT p.eid, p.f, p.k, prt2.half, 12 * covar_samp(m.ret, prt2.rp) covp12
    FROM p_hold p
    JOIN prt2 ON prt2.eid = p.eid AND prt2.f = p.f
    JOIN msf m ON m.permno = p.k AND m.mo = prt2.mo
    WHERE m.ret IS NOT NULL AND (p.eid %% 10) = %d
    GROUP BY 1,2,3,4 HAVING count(*) >= 15", b))
}

db_exec(con, sprintf(
  "COPY (PIVOT covp_h_raw ON half USING first(covp12) GROUP BY eid, f, k) TO '%s' (FORMAT parquet)",
  p_work("covp_half.parquet")
))
db_exec(con, "DROP TABLE IF EXISTS p_hold; DROP TABLE IF EXISTS covp_h_raw;")

dbDisconnect(con, shutdown = TRUE)
cat("Built sim_half.parquet and covp_half.parquet.\n")
