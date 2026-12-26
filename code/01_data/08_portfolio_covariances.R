# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/08_portfolio_covariances.R
# Purpose: Compute annualized covariances cov(r_k, r_{f,-j}) with each holder's pre-event portfolio.
# ==============================================================================
source("code/00_config.R")

## Covariance of each stock k with the holder fund's pre-event portfolio excluding the target,
## cov(r_k, r_{p,-j}), over the same 60-month window as rho (annualized). Needed for the model's
## first-order prediction: dlog q_k = FE + phi * w_j * [cov(k, j) - cov(k, p_-j)].
suppressMessages({library(duckdb); library(data.table)})
W <- WORK_DIR
con <- db_connect("iia.duckdb")
## 60-month window ending the month before announcement
dbExecute(con, "CREATE OR REPLACE TABLE win AS
  SELECT eid, last_day(date_trunc('month', A) - INTERVAL (g.i) MONTH) mo
  FROM ev, range(1, 61) g(i)")
## holder fund-events in the active sample and their t0 weights excluding the target
dbExecute(con, "CREATE OR REPLACE TABLE hw AS
  SELECT a.eid, a.f, h.k, h.mv / sum(h.mv) OVER (PARTITION BY a.eid, a.f) w
  FROM fea a JOIN ev USING (eid) JOIN h ON h.f = a.f AND h.r = a.r0 AND h.k <> ev.j WHERE a.wj > 0")
## portfolio return series (weights fixed at t0, missing returns dropped and weights renormalized by month)
dbExecute(con, "CREATE OR REPLACE TABLE prt AS
  SELECT hw.eid, hw.f, win.mo, sum(hw.w * m.ret) / sum(hw.w) rp
  FROM hw JOIN win USING (eid) JOIN msf m ON m.permno = hw.k AND m.mo = win.mo
  WHERE m.ret IS NOT NULL GROUP BY 1,2,3")
cat("portfolio-months:", dbGetQuery(con, "SELECT count(*) FROM prt")[[1]], "\n")
dbExecute(con, sprintf("CREATE OR REPLACE TABLE cp AS
  SELECT p.eid, p.f, p.k, 12 * covar_samp(m.ret, prt.rp) covp12, count(*) n
  FROM (SELECT DISTINCT eid, f, k FROM read_parquet('%s') WHERE wj > 0) p
  JOIN win USING (eid) JOIN msf m ON m.permno = p.k AND m.mo = win.mo
  JOIN prt ON prt.eid = p.eid AND prt.f = p.f AND prt.mo = win.mo
  WHERE m.ret IS NOT NULL GROUP BY 1,2,3 HAVING count(*) >= 24", file.path(W, "ps.parquet")))
print(dbGetQuery(con, "SELECT count(*) n, avg(covp12) mean_cov, median(covp12) med FROM cp"))
dbExecute(con, sprintf("COPY cp TO '%s' (FORMAT parquet)", file.path(W, "covp.parquet")))
dbDisconnect(con, shutdown = TRUE)
