# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/21_stock_characteristics.R
# Purpose: Compute Koijen-Yogo characteristics, momentum, beta, and monthly CRSP common-stock quintiles.
# ==============================================================================
source("code/00_config.R")

## Stock characteristics at the month before each announcement, for the target j and every stock k in the panel.
## Koijen-Yogo characteristics: log market equity, log book equity, operating profitability, investment (asset growth),
## dividends to book equity, market beta; plus book-to-market and momentum (12-2). Book data from Compustat annual
## (fiscal years ending at least 6 months before the month), linked through the CRSP-Compustat link table.
## Quintiles are formed each month across CRSP common stocks (share codes 10/11, exchanges 1-3).
suppressMessages({library(duckdb); library(data.table); library(arrow)})
W <- WORK_DIR
con <- db_connect()
dbExecute(con, sql_path("CREATE TABLE msf AS SELECT permno, permco, last_day(date) mo, ret, abs(prc) * shrout / 1000 me
  FROM read_parquet('{WRDS}/crsp_a_stock/msf/*.parquet') WHERE date >= '1999-01-01'"))
dbExecute(con, sql_path("CREATE TABLE nm AS SELECT permno, namedt, nameendt, shrcd, exchcd FROM read_parquet('{WRDS}/crsp_a_stock/msenames/*.parquet')"))
dbExecute(con, sql_path("CREATE TABLE lnk AS SELECT gvkey, lpermno permno, linkdt, coalesce(linkenddt, DATE '2100-01-01') linkenddt
  FROM read_parquet('{WRDS}/crsp_a_ccm/ccmxpf_lnkhist/*.parquet') WHERE linktype IN ('LU','LC') AND linkprim IN ('P','C')"))
dbExecute(con, sql_path("CREATE TABLE fa AS SELECT gvkey, datadate, \"at\" at_, seq, ceq, pstk, pstkrv, pstkl, txditc, lt, revt, cogs, xsga, xint, dvc
  FROM read_parquet('{WRDS}/comp_na_daily_all/funda/*.parquet')
  WHERE indfmt = 'INDL' AND datafmt = 'STD' AND popsrc = 'D' AND consol = 'C' AND datadate >= '1996-01-01'"))
dbExecute(con, sql_path("CREATE TABLE be AS
  WITH fa_l AS (
    SELECT *, lag(at_) OVER (PARTITION BY gvkey ORDER BY datadate) lat_,
              lag(datadate) OVER (PARTITION BY gvkey ORDER BY datadate) ldt
    FROM fa
  )
  SELECT gvkey, datadate,
    coalesce(seq, ceq + coalesce(pstk, 0), at_ - lt) + coalesce(txditc, 0) - coalesce(pstkrv, pstkl, pstk, 0) be,
    at_,
    CASE WHEN cogs IS NOT NULL OR xsga IS NOT NULL OR xint IS NOT NULL
         THEN revt - coalesce(cogs, 0) - coalesce(xsga, 0) - coalesce(xint, 0) END op_num,
    dvc,
    CASE WHEN lat_ > 0 AND date_diff('month', ldt, datadate) BETWEEN 11 AND 13
         THEN at_ / lat_ - 1 END inv
  FROM fa_l"))
## months needed: announcement month - 1 for all events
dbExecute(con, sql_path(sprintf("CREATE TABLE mm AS SELECT DISTINCT last_day(date_trunc('month', A) - INTERVAL 1 MONTH) mo FROM read_parquet('%s')", file.path(W, "ev.parquet"))))
dbExecute(con, sql_path("CREATE TABLE ch AS
  WITH base0 AS (SELECT m.permno, m.permco, m.mo, m.me FROM msf m JOIN mm USING (mo)
                 JOIN nm ON nm.permno = m.permno AND m.mo BETWEEN nm.namedt AND nm.nameendt
                 WHERE nm.shrcd IN (10, 11) AND nm.exchcd IN (1, 2, 3) AND m.me > 0),
       base AS (SELECT permno, mo, sum(me) OVER (PARTITION BY permco, mo) me FROM base0),
       mom AS (SELECT b.permno, b.mo, exp(sum(ln(greatest(1 + r.ret, 1e-6)))) - 1 mom, count(*) n FROM base b JOIN msf r ON r.permno = b.permno
               AND r.mo <= last_day(date_trunc('month', b.mo) - INTERVAL 1 MONTH)
               AND r.mo > last_day(date_trunc('month', b.mo) - INTERVAL 12 MONTH)
               WHERE r.ret IS NOT NULL GROUP BY 1,2),
       acc AS (SELECT b.permno, b.mo,
                      arg_max(be.be, be.datadate ORDER BY be.datadate, l.gvkey) be,
                      arg_max(be.at_, be.datadate ORDER BY be.datadate, l.gvkey) at_,
                      arg_max(be.op_num, be.datadate ORDER BY be.datadate, l.gvkey) opn,
                      arg_max(be.dvc, be.datadate ORDER BY be.datadate, l.gvkey) dvc,
                      arg_max(be.inv, be.datadate ORDER BY be.datadate, l.gvkey) inv
               FROM base b JOIN lnk l ON l.permno = b.permno AND b.mo BETWEEN l.linkdt AND l.linkenddt
               JOIN be ON be.gvkey = l.gvkey
                 AND be.datadate <= last_day(date_trunc('month', b.mo) - INTERVAL 6 MONTH)
                 AND be.datadate > last_day(date_trunc('month', b.mo) - INTERVAL 18 MONTH)
               GROUP BY 1,2)
  SELECT b.permno, b.mo, ln(b.me) lme, CASE WHEN a.be > 0 THEN ln(a.be) END lbe, CASE WHEN a.be > 0 THEN a.be / b.me END bm,
         CASE WHEN a.be > 0 THEN a.opn / a.be END op, a.inv, CASE WHEN a.be > 0 THEN a.dvc / a.be END dbe,
         CASE WHEN mom.n >= 8 THEN mom.mom END mom
  FROM base b LEFT JOIN acc a USING (permno, mo) LEFT JOIN mom USING (permno, mo)"))
ch <- setDT(dbGetQuery(con, sql_path("SELECT * FROM ch"))); dbDisconnect(con, shutdown = TRUE)
## market beta from the FF3 loadings already estimated per announcement month (betas.parquet)
bt <- setDT(read_parquet(file.path(W, "betas.parquet")))[, .(permno, mo_b = m_end, beta = bm)]
em <- setDT(read_parquet(file.path(W, "ev_mend.parquet")))
ev <- setDT(read_parquet(file.path(W, "ev.parquet")))[, .(eid, j, mo = as.IDate(format(as.IDate(A), "%Y-%m-01")) - 1L)]
ev <- merge(ev, em, by = "eid")
ch[, mo := as.IDate(mo)]
vars <- c("lme", "lbe", "bm", "op", "inv", "dbe", "mom")
for (v in setdiff(vars, "dbe")) {
  ch[, (paste0("q_", v)) := { x <- get(v); r <- frank(x, na.last = "keep", ties.method = "average"); ceiling(5 * r / sum(!is.na(x))) }, by = mo]
}
## dividends/BE: >50% of firms pay zero dividends; put zero payers in group 1 and split positive payers into quartiles 2-5
ch[, q_dbe := {
  out <- rep(NA_real_, .N)
  out[!is.na(dbe) & dbe <= 0] <- 1
  pos <- !is.na(dbe) & dbe > 0
  if (any(pos)) out[pos] <- 1 + ceiling(4 * frank(dbe[pos], ties.method = "average") / sum(pos))
  out
}, by = mo]
## target characteristics
pr <- unique(setDT(read_parquet(file.path(W, "main.parquet"), col_select = c("eid", "k"))))
pr <- merge(pr, ev, by = "eid")
qk <- ch[, c("permno", "mo", paste0("q_", vars)), with = FALSE]
pr <- merge(pr, setnames(copy(qk), c("k", "mo", paste0("k_", vars))), by = c("k", "mo"), all.x = TRUE)
pr <- merge(pr, setnames(copy(qk), c("j", "mo", paste0("j_", vars))), by = c("j", "mo"), all.x = TRUE)
## beta quintiles within announcement month across CRSP common stocks (matching ch universe)
ch_key <- unique(ch[, .(permno, mo_b = as.IDate(format(mo, "%Y-%m-01")))])
bt <- merge(bt, ch_key[, .(permno, mo_b, is_common = 1L)], by = c("permno", "mo_b"), all.x = TRUE)
bt[is_common == 1L, q_beta := ceiling(5 * frank(beta, na.last = "keep", ties.method = "average") / sum(!is.na(beta))), by = mo_b]
write_parquet(qk, file.path(W, "char_q.parquet")); write_parquet(bt[, .(permno, m_end = mo_b, q_beta)], file.path(W, "beta_q.parquet"))
pr <- merge(pr, bt[, .(k = permno, m_end = mo_b, k_beta = q_beta)], by = c("k", "m_end"), all.x = TRUE)
pr <- merge(pr, bt[, .(j = permno, m_end = mo_b, j_beta = q_beta)], by = c("j", "m_end"), all.x = TRUE)
for (v in c(vars, "beta")) pr[, (paste0("same_", v)) := as.integer(get(paste0("k_", v)) == get(paste0("j_", v)))]
out <- pr[, c("eid", "k", paste0("same_", c(vars, "beta"))), with = FALSE]
print(out[, lapply(.SD, function(x) mean(x, na.rm = TRUE)), .SDcols = patterns("same_")])
print(out[, lapply(.SD, function(x) mean(is.na(x))), .SDcols = patterns("same_")])
write_parquet(out, file.path(W, "same_chars.parquet"))
