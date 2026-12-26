# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/24_zero_entry_universe.R
# Purpose: Build 11-quarter prior-holdings candidate universe (zero_entry.parquet) and correlations (sim_zero.parquet).
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(duckdb); library(data.table); library(arrow)})

con <- db_connect()

db_exec(con, sprintf("CREATE TABLE a AS SELECT DISTINCT m.eid, m.f, m.wj FROM read_parquet('%s') m", p_work("main.parquet")))
db_exec(con, sprintf("CREATE TABLE a2 AS SELECT a.*, fe.r0, fe.r1 FROM a JOIN read_parquet('%s') fe USING (eid, f)", p_work("t_fea.parquet")))
db_exec(con, sprintf("CREATE TABLE fr AS SELECT f, r FROM read_parquet('%s') SEMI JOIN (SELECT DISTINCT f FROM a) USING (f)", p_work("t_fr.parquet")))

## Lagged reports on or before 4, 8, and 11 quarters before t0
db_exec(con, "CREATE TABLE lagr AS
  SELECT a2.eid, a2.f, g.lag_q, max(fr.r) r
  FROM a2 CROSS JOIN (SELECT unnest([4, 8, 11]) lag_q) g
  JOIN fr ON fr.f = a2.f AND fr.r <= a2.r0 - to_months(3 * g.lag_q) AND fr.r > a2.r0 - to_months(3 * g.lag_q + 6)
  GROUP BY 1,2,3")

db_exec(con, "CREATE TABLE need AS SELECT DISTINCT f, r FROM lagr UNION SELECT DISTINCT f, r0 FROM a2 UNION SELECT DISTINCT f, r1 FROM a2")
db_exec(con, sprintf("CREATE TABLE hs AS SELECT h.f, h.r, h.k, h.ash FROM read_parquet('%s') h SEMI JOIN need USING (f, r)", p_work("t_h.parquet")))
db_exec(con, sprintf("CREATE TABLE ev AS SELECT * FROM read_parquet('%s')", p_work("t_ev.parquet")))
db_exec(con, sprintf("CREATE TABLE msf AS SELECT permno, mo, prc FROM read_parquet('%s') WHERE prc > 0", p_work("t_msf.parquet")))

db_exec(con, "CREATE TABLE cand AS
  WITH past AS (SELECT DISTINCT l.eid, l.f, hs.k FROM lagr l JOIN hs ON hs.f = l.f AND hs.r = l.r),
       c AS (SELECT p.* FROM past p JOIN a2 USING (eid, f) JOIN ev USING (eid)
             WHERE p.k <> ev.j
               AND NOT EXISTS (SELECT 1 FROM hs WHERE hs.f = p.f AND hs.r = a2.r0 AND hs.k = p.k)
               AND EXISTS (SELECT 1 FROM msf WHERE msf.permno = p.k AND msf.mo = last_day(a2.r1))),
       r AS (SELECT *, row_number() OVER (PARTITION BY eid, f ORDER BY hash(k, eid, f)) rk FROM c)
  SELECT r.eid, r.f, r.k, a2.wj, (h1.k IS NOT NULL)::INT entry
  FROM r JOIN a2 USING (eid, f)
  LEFT JOIN hs h1 ON h1.f = r.f AND h1.r = a2.r1 AND h1.k = r.k
  WHERE r.rk <= 40")

db_exec(con, sprintf("COPY cand TO '%s' (FORMAT parquet)", p_work("zero_entry.parquet")))
db_exec(con, sprintf("COPY (SELECT DISTINCT eid, k FROM cand) TO '%s' (FORMAT parquet)", p_work("pairs_zero.parquet")))
print(db_query(con, "SELECT (wj > 0) holder, count(*) n, avg(entry) entry FROM cand GROUP BY 1"))
dbDisconnect(con, shutdown = TRUE)

status <- system2(RSCRIPT_BIN, c("code/01_data/05_similarity_main.R", "pairs_zero.parquet", "sim_zero.parquet"))
if (status != 0L) stop("05_similarity_main.R failed for sim_zero.parquet (exit ", status, ")")
