# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/17_export_duckdb_tables.R
# Purpose: Export core iia.duckdb tables to parquet and build complete constant-p0 positions (pos.parquet).
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(duckdb)})

con <- db_connect("iia.duckdb")

for (t in c("h", "fr", "msf", "act", "fea", "ev", "hw")) {
  db_exec(con, sprintf(
    "COPY %s TO '%s' (FORMAT parquet, COMPRESSION zstd)",
    t, p_work(paste0("t_", t, ".parquet"))
  ))
}

## Complete surviving stock positions (k != j, held at t0 or t1, listed at t1) priced at t0
db_exec(con, sprintf("COPY (
  WITH u AS (
    SELECT a.eid, a.f, a.r0, a.r1, a.eqv0, a.wj, h.k
    FROM fea a
    JOIN h ON h.f = a.f AND (h.r = a.r0 OR h.r = a.r1)
    JOIN ev e USING (eid)
    WHERE h.k <> e.j
    GROUP BY ALL
  )
  SELECT u.eid, u.f, u.eqv0, u.wj, u.k,
         coalesce(h0.mv, 0) x0, coalesce(h0.ash, 0) ash0, coalesce(h1.ash, 0) ash1,
         m0.prc / m0.cfacshr p0
  FROM u
  JOIN msf m0 ON m0.permno = u.k AND m0.mo = last_day(u.r0) AND m0.prc > 0 AND m0.cfacshr > 0
  JOIN msf m1 ON m1.permno = u.k AND m1.mo = last_day(u.r1) AND m1.prc > 0
  LEFT JOIN h h0 ON h0.f = u.f AND h0.r = u.r0 AND h0.k = u.k
  LEFT JOIN h h1 ON h1.f = u.f AND h1.r = u.r1 AND h1.k = u.k
  ORDER BY u.eid, u.f, u.k
) TO '%s' (FORMAT parquet, COMPRESSION zstd)", p_work("pos.parquet")))

dbDisconnect(con, shutdown = TRUE)
cat("Exported core tables and built pos.parquet.\n")
