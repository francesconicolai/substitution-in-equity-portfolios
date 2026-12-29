# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/03_active_sample.R
# Purpose: Restrict to active domestic equity mutual funds and draw sampled stock pairs.
# ==============================================================================
source("code/00_config.R")

## Active domestic equity funds only; subsample other stocks k within fund-event
suppressMessages({library(duckdb); library(data.table)})
W <- WORK_DIR
con <- db_connect("iia.duckdb")
## portfolio classification: active = domestic equity objective, date-bounded portno map, never index/ETF flagged or named
dbExecute(con, sql_path("CREATE OR REPLACE TABLE act AS
  SELECT m.crsp_portno f
  FROM read_parquet('{MF:crsp_portno_map}') m
  JOIN read_parquet('{MF:fund_summary2}') s
    ON m.crsp_fundno = s.crsp_fundno AND s.caldt BETWEEN m.begdt AND coalesce(m.enddt, DATE '2100-01-01')
  GROUP BY 1
  HAVING bool_or(s.crsp_obj_cd LIKE 'ED%')
     AND NOT bool_or(s.index_fund_flag IS NOT NULL)
     AND NOT bool_or(s.et_flag IS NOT NULL)
     AND NOT bool_or(regexp_matches(upper(coalesce(s.fund_name, '')),
       'INDEX|INDX|IDX|S&P|DOW JONES|WILSHIRE|RUSSELL|NASDAQ|MSCI|FTSE|ETF|ISHARES|SPDR|VIPER|PROSHARES|DIREXION'))"))
cat("active portfolios:", dbGetQuery(con, sql_path("SELECT count(*) FROM act"))[[1]], "\n")
## SIC of target and of k at announcement month
dbExecute(con, sql_path("CREATE OR REPLACE TABLE sic AS SELECT e.eid, m.permno, m.hsiccd FROM ev e JOIN msf m ON m.mo = last_day(e.A - INTERVAL 1 MONTH)"))
## sample: up to 60 random k per fund-event plus every k in the target's SIC2
dbExecute(con, sql_path("CREATE OR REPLACE TABLE ps AS
  WITH p AS (SELECT p.*, (s1.hsiccd // 100) = (s2.hsiccd // 100) sic2, (s1.hsiccd // 10) = (s2.hsiccd // 10) sic3
             FROM pan p JOIN act a ON a.f = p.f JOIN ev USING (eid)
             LEFT JOIN sic s1 ON s1.eid = p.eid AND s1.permno = ev.j
             LEFT JOIN sic s2 ON s2.eid = p.eid AND s2.permno = p.k),
       q AS (SELECT *, row_number() OVER (PARTITION BY eid, f ORDER BY hash(k, eid, f)) rk FROM p)
  SELECT * EXCLUDE (rk), coalesce(sic2, false) OR rk <= 60 AS keep_rand, rk <= 60 AS in_rand FROM q WHERE coalesce(sic2, false) OR rk <= 60"))
print(dbGetQuery(con, sql_path("SELECT (wj > 0) holder, count(*) n, count(DISTINCT (eid, f)) fe, count(DISTINCT eid) ev, avg(sic2::INT) sic2 FROM ps GROUP BY 1")))
dbExecute(con, sql_path(sprintf("COPY ps TO '%s' (FORMAT parquet, COMPRESSION zstd)", file.path(W, "ps.parquet"))))
dbExecute(con, sql_path(sprintf("COPY (SELECT DISTINCT eid, k FROM ps) TO '%s' (FORMAT parquet)", file.path(W, "pairs.parquet"))))
dbDisconnect(con, shutdown = TRUE)
