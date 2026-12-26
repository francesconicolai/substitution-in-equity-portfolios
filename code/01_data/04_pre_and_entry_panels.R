# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/04_pre_and_entry_panels.R
# Purpose: Materialize active fund-events (fea) and the deal-stock pair universe (pairs_all).
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(duckdb); library(data.table)})

con <- db_connect("iia.duckdb")

## Active fund-events used in the main sample
db_exec(con, "CREATE OR REPLACE TABLE fea AS SELECT s.* FROM fes s JOIN act a ON a.f = s.f")

## Candidate entry universe (needed to keep the exact deal-level pair universe pairs_all.parquet
## used to compute the 90th-percentile correlation cutoff in sim_all.parquet).
db_exec(con, "CREATE OR REPLACE TABLE uni AS
  SELECT s.eid, s.permno k, s.hsiccd // 100 sic2k, (s.hsiccd // 100) = (t.hsiccd // 100) same2
  FROM sic s JOIN ev USING (eid) JOIN sic t ON t.eid = s.eid AND t.permno = ev.j
  WHERE s.permno <> ev.j")

db_exec(con, "CREATE OR REPLACE TABLE ent AS
  WITH c AS (SELECT a.eid, a.f, a.wj, a.r0, a.r1, u.k, u.same2 FROM fea a JOIN uni u USING (eid)
             WHERE NOT EXISTS (SELECT 1 FROM h WHERE h.f = a.f AND h.r = a.r0 AND h.k = u.k)),
       q AS (SELECT *, row_number() OVER (PARTITION BY eid, f ORDER BY hash(k, f, eid)) rk_all,
                       row_number() OVER (PARTITION BY eid, f, same2 ORDER BY hash(k, f, eid)) rk_s FROM c)
  SELECT q.eid, q.f, q.wj, q.k, q.same2, (hb.k IS NOT NULL)::INT entry
  FROM q JOIN msf m ON m.permno = q.k AND m.mo = last_day(q.r1) AND m.prc > 0
  LEFT JOIN h hb ON hb.f = q.f AND hb.r = q.r1 AND hb.k = q.k
  WHERE q.rk_all <= 40 OR (q.same2 AND q.rk_s <= 40)")

db_exec(con, sprintf(
  "COPY (SELECT DISTINCT eid, k FROM ent UNION SELECT DISTINCT eid, k FROM read_parquet('%s')) TO '%s' (FORMAT parquet)",
  p_work("ps.parquet"), p_work("pairs_all.parquet")
))

## Pre-announcement placebo panel (r_prev -> r0 log share changes for stocks in ps)
db_exec(con, sprintf("
  COPY (
    WITH prev_r AS (
      SELECT a.eid, a.f, a.wj, CAST(a.r0 AS DATE) AS r0, max(CAST(fr.r AS DATE)) AS r_prev
      FROM fea a
      JOIN fr ON fr.f = a.f AND CAST(fr.r AS DATE) < CAST(a.r0 AS DATE)
             AND CAST(fr.r AS DATE) >= CAST(a.r0 AS DATE) - INTERVAL 200 DAY
      GROUP BY 1, 2, 3, 4
    ),
    ps_k AS (SELECT DISTINCT eid, f, k FROM read_parquet('%s'))
    SELECT pr.eid, pr.f, pk.k, pr.wj,
           ln(h0.ash / hp.ash) AS y_pre
    FROM prev_r pr
    JOIN ps_k pk ON pk.eid = pr.eid AND pk.f = pr.f
    JOIN h h0 ON h0.f = pr.f AND CAST(h0.r AS DATE) = pr.r0     AND h0.k = pk.k AND h0.ash > 0
    JOIN h hp ON hp.f = pr.f AND CAST(hp.r AS DATE) = pr.r_prev AND hp.k = pk.k AND hp.ash > 0
  ) TO '%s' (FORMAT parquet, COMPRESSION zstd)
", p_work("ps.parquet"), p_work("pre.parquet")))

cat("Active fund-events:", db_query(con, "SELECT count(*) n FROM fea")$n, "\n")
dbDisconnect(con, shutdown = TRUE)
