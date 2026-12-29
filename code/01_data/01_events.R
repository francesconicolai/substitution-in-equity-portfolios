# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/01_events.R
# Purpose: Build sample of 100%-cash US acquisitions (2002-2024) from CRSP delistings and SDC M&A.
# ==============================================================================
source("code/00_config.R")

## Cash-acquisition delistings (CRSP dlstcd 232/233) with SDC announcement dates
suppressMessages({library(duckdb); library(data.table)})
con <- db_connect()
ev <- setDT(dbGetQuery(con, sql_path("
  WITH d AS (SELECT permno, dlstdt, dlstcd FROM read_parquet('{WRDS}/crsp_a_stock/msedelist/*.parquet')
             WHERE dlstcd IN (232,233) AND dlstdt BETWEEN '2002-06-01' AND '2024-12-31'),
       n AS (SELECT DISTINCT permno, permco, substr(ncusip,1,6) cusip6, namedt, nameendt
             FROM read_parquet('{WRDS}/crsp_a_stock/msenames/*.parquet')
             WHERE ncusip IS NOT NULL AND shrcd IN (10, 11)),
       m AS (SELECT permno, last_day(date) mo, abs(prc) * shrout me
             FROM read_parquet('{WRDS}/crsp_a_stock/msf/*.parquet') WHERE date >= '2002-01-01'),
       s AS (SELECT master_cusip cusip6, dateann, dateeff, pct_cash, pctacq, form, tmanames FROM read_parquet('{WRDS}/tr_sdc_ma/wrds_ma_details/*.parquet')
             WHERE status='Completed' AND tpublic='Public' AND dateeff IS NOT NULL AND dateann IS NOT NULL)
  SELECT d.*, n.permco, m.me, s.dateann, s.dateeff, s.pct_cash, s.pctacq, s.form, s.tmanames
  FROM d
  JOIN n ON n.permno = d.permno AND d.dlstdt BETWEEN n.namedt AND n.nameendt
  JOIN s USING (cusip6)
  LEFT JOIN m ON m.permno = d.permno AND m.mo = last_day(s.dateann - INTERVAL 1 MONTH)
  WHERE abs(date_diff('day', s.dateeff, d.dlstdt)) <= 10")))
dbDisconnect(con, shutdown = TRUE)
cat("matched rows:", nrow(ev), " permnos:", uniqueN(ev$permno), " permcos:", uniqueN(ev$permco), "\n")
print(ev[, .N, by = form][order(-N)])
## one deal per delisting: closest effective date, majority acquisitions; deduplicate dual-class targets by permco
ev <- ev[form %in% c("Merger","Acq. Rem. Int.","Acq. Maj. Int.") & (is.na(pctacq) | pctacq >= 50)]
ev[, gap := abs(as.integer(dateeff - dlstdt))]
setorder(ev, permno, gap, -dateann, dateeff, -pct_cash, form, tmanames)
ev <- ev[, .SD[1], by = permno]
setorder(ev, permco, -me, gap, permno, na.last = TRUE)
ev <- ev[, .SD[1], by = .(permco, dlstdt)]
ev[, c("permco", "me") := NULL]
ev[, days := as.integer(dlstdt - dateann)]
ev <- ev[days >= 0 & days <= 365]
cat("events:", nrow(ev), "\n"); print(summary(ev$days)); print(ev[, .N, by = year(dlstdt)][order(year)])
print(ev[, .N, by = .(cash100 = pct_cash %in% 100)])
fwrite(ev, "out/events.csv")
