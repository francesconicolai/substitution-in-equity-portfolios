# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/12_acquirer_purchases.R
# Purpose: Test whether target holders purchase the public US acquirer's common
#          stock (dollar diversion, entry, intensive margin; Slide a-pushback).
# ==============================================================================
source("code/00_config.R")
source("code/lib/bb.R")

suppressMessages({library(duckdb); library(data.table); library(arrow)})

ev  <- setDT(read_parquet(p_work("ev.parquet")))[, .(eid, j, A = as.IDate(A), D = as.IDate(D))]
con <- db_connect()
sdc <- db_query(con, "SELECT master_cusip tc6, dateann, dateeff, acusip, aup, apublic, amanames
                      FROM read_parquet('{WRDS}/tr_sdc_ma/wrds_ma_details/*.parquet') WHERE pct_cash = 100")
nm  <- db_query(con, "SELECT permno, permco, substr(ncusip, 1, 6) c6, namedt, nameendt, shrcd
                      FROM read_parquet('{WRDS}/crsp_a_stock/msenames/*.parquet') WHERE ncusip IS NOT NULL")
me  <- db_query(con, "SELECT permno, permco, last_day(date) mo, abs(prc) * shrout me
                      FROM read_parquet('{WRDS}/crsp_a_stock/msf/*.parquet') WHERE date >= '2001-01-01'")
dbDisconnect(con, shutdown = TRUE)

nm[, `:=`(namedt = as.IDate(namedt), nameendt = as.IDate(nameendt))]
setorder(nm, permno, namedt, nameendt, shrcd)
tc <- nm[ev, on = .(permno = j, namedt <= A, nameendt >= A),
         .(eid = i.eid, tc6 = x.c6, permco_t = x.permco), mult = "last"]
sdc[, `:=`(dateann = as.IDate(dateann), dateeff = as.IDate(dateeff))]
x <- merge(merge(ev, tc, by = "eid"), sdc, by = "tc6", allow.cartesian = TRUE)[dateann == A]
x[, gap_eff := abs(as.integer(dateeff - D))]
setorder(x, eid, gap_eff, acusip, aup, amanames)
x <- x[, .SD[1], by = eid]
x[, ac6 := fifelse(!is.na(acusip) & acusip != "", substr(acusip, 1, 6), substr(aup, 1, 6))]

## Restrict acquirers to US common stocks (shrcd 10/11) so foreign ADRs do not distort relative size
nm_com <- nm[shrcd %in% c(10, 11)]
setorder(nm_com, c6, namedt, nameendt, permno)
ac <- nm_com[x[, .(eid, ac6, A, permco_t)], on = .(c6 = ac6, namedt <= A, nameendt >= A),
             .(eid = i.eid, acq = x.permno, permco_a = x.permco, permco_t = i.permco_t), mult = "last"][!is.na(acq)]
ac <- merge(ac, ev[, .(eid, j, A)], by = "eid")
ac[, mo := as.IDate(format(A, "%Y-%m-01")) - 1L]
me[, mo := as.IDate(mo)]
me_co <- me[, .(me = sum(me, na.rm = TRUE)), by = .(permco, mo)]
ac <- merge(ac, me_co[, .(permco_a = permco, mo, me_a = me)], by = c("permco_a", "mo"), all.x = TRUE)
ac <- merge(ac, me_co[, .(permco_t = permco, mo, me_t = me)], by = c("permco_t", "mo"), all.x = TRUE)
ac[, rel := me_t / me_a]
cat("Deals:", nrow(ev), " | with SDC match:", nrow(x), " | matched US public CRSP acquirers:", nrow(ac), "\n")
print(summary(ac$rel))

pos <- setDT(read_parquet(p_work("pos.parquet")))
pos[, `:=`(dx = (ash1 - ash0) * p0, x0 = ash0 * p0)]
fd <- pos[, .(X0 = sum(x0), DX = sum(dx), wj = wj[1]), by = .(eid, f)][X0 > 0]
fd[, alpha := DX / X0]

pa <- merge(pos[, .(eid, f, k, ash0, ash1, x0, dx)], ac[, .(eid, k = acq)], by = c("eid", "k"))
fd <- merge(fd[eid %in% ac$eid], pa[, .(eid, f, a_ash0 = ash0, a_ash1 = ash1, a_x0 = x0, a_dx = dx)],
            by = c("eid", "f"), all.x = TRUE)
for (v in c("a_ash0", "a_ash1", "a_x0", "a_dx")) fd[is.na(get(v)), (v) := 0]
fd <- merge(fd, ac[, .(eid, rel)], by = "eid")
rel_med <- median(ac$rel, na.rm = TRUE)
fd[, `:=`(
  ps    = wj / (1 - wj),
  wj100 = 100 * wj,
  E     = (a_dx - alpha * a_x0) / X0,
  z     = a_x0 / X0,
  big   = as.integer(!is.na(rel) & rel >= rel_med)
)]
fd[, `:=`(
  Ew       = wins(E, a = 0.005),
  ps_big   = ps * big,
  ps_small = ps * (1L - big),
  w_big    = wj100 * big,
  w_small  = wj100 * (1L - big)
)]
cat("fund-deals:", nrow(fd), " holders of target:", fd[wj > 0, .N], " holding acquirer at t0:", fd[a_ash0 > 0, .N], "\n")

en <- fd[a_ash0 == 0]; en[, entry := as.integer(a_ash1 > 0)]
im <- fd[a_ash0 > 0 & a_ash1 > 0]; im[, yx := wins(log(a_ash1 / a_ash0) - log(1 + alpha), a = 0.01)]

R <- list(
  div       = bb_ols(fd, "Ew",    "ps",                     "eid"),
  div_rel   = bb_ols(fd[!is.na(rel)], "Ew", c("ps_big", "ps_small"), "eid"),
  entry     = bb_ols(en, "entry", "wj100",                  "eid"),
  entry_rel = bb_ols(en[!is.na(rel)], "entry", c("w_big", "w_small"), "eid"),
  int       = bb_ols(im, "yx",    "wj100",                  "eid"),
  int_rel   = bb_ols(im[!is.na(rel)], "yx",    c("w_big", "w_small"), "eid")
)
for (nm_ in names(R)) { cat("\n==", nm_, "\n"); print(bb_tab(R[[nm_]], 5)) }

S <- list(
  n_deals         = uniqueN(fd$eid),
  n_deals_ac      = nrow(ac),
  n_fd            = nrow(fd),
  n_hold          = fd[wj > 0, .N],
  logit_share     = fd[wj > 0, weighted.mean(z, ps)],
  entry_rate_hold = en[wj > 0, mean(entry)],
  entry_rate_non  = en[wj == 0, mean(entry)],
  rel_med         = rel_med,
  hold_acq_share  = fd[wj > 0, mean(a_ash0 > 0)]
)
str(S)
saveRDS(list(R = lapply(R, function(r) { r$draws <- NULL; r }), S = S),
        p_work("res_12_acquirer.rds"))
