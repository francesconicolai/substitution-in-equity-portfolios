# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/11_construction_checks.R
# Purpose: Sample construction checks S0-S9 (CRSP-priced weights, common stocks,
#          diversified/sector, post-2010, equity/TNA, quarter-end, common-stock
#          denominator) and rebuilt KY-13F / Chen-S12 panels (Slide a-const).
# ==============================================================================
source("code/00_config.R")
source("code/lib/bb.R")

suppressMessages({library(duckdb); library(data.table); library(arrow)})

## 1. Compute CRSP-priced target weights (all stocks wj_c, common-stock denominator wj_cc)
con <- db_connect()
db_exec(con, sprintf("CREATE TABLE a AS SELECT eid, f, r0, r1 FROM read_parquet('%s')", p_work("t_fea.parquet")))
db_exec(con, "CREATE TABLE need AS SELECT DISTINCT f, r0 r FROM a")
db_exec(con, sprintf("CREATE TABLE hs AS SELECT h.f, h.r, h.k, h.ash FROM read_parquet('%s') h SEMI JOIN need USING (f, r)", p_work("t_h.parquet")))
db_exec(con, sprintf("CREATE TABLE m AS SELECT permno, mo, prc, cfacshr FROM read_parquet('%s') WHERE prc > 0 AND cfacshr > 0", p_work("t_msf.parquet")))
db_exec(con, "CREATE TABLE nm AS SELECT permno, namedt, nameendt, shrcd FROM read_parquet('{WRDS}/crsp_a_stock/msenames/*.parquet')")
db_exec(con, "CREATE TABLE fv AS
  SELECT hs.f, hs.r, hs.k, hs.ash * m.prc / m.cfacshr val,
         coalesce((SELECT max(nm.shrcd) FROM nm WHERE nm.permno = hs.k AND hs.r BETWEEN nm.namedt AND nm.nameendt) IN (10, 11), false) com
  FROM hs JOIN m ON m.permno = hs.k AND m.mo = last_day(hs.r)")
db_exec(con, "CREATE TABLE tot AS SELECT f, r, sum(val) tota, sum(CASE WHEN com THEN val ELSE 0 END) totc FROM fv GROUP BY 1,2")

wc <- db_query(con, sprintf("
  SELECT a.eid, a.f, a.r0, a.r1,
         coalesce(fv.val, 0) / tot.tota wj_c,
         CASE WHEN tot.totc >= 0.8 * tot.tota THEN coalesce(fv.val, 0) / tot.totc END wj_cc
  FROM a
  JOIN read_parquet('%s') ev USING (eid)
  JOIN tot ON tot.f = a.f AND tot.r = a.r0
  LEFT JOIN fv ON fv.f = a.f AND fv.r = a.r0 AND fv.k = ev.j", p_work("t_ev.parquet")))

eq1 <- db_query(con, sprintf("
  SELECT a.eid, a.f, fr.eqv eqv1
  FROM a JOIN read_parquet('%s') fr ON fr.f = a.f AND fr.r = a.r1", p_work("t_fr.parquet")))

ev_32 <- db_query(con, sprintf("
  WITH ev AS (SELECT eid, j, CAST(A AS DATE) AS A, CAST(D AS DATE) AS D FROM read_parquet('%s')),
       md AS (SELECT permno, CAST(paydt AS DATE) AS paydt, CAST(dclrdt AS DATE) AS dclrdt,
                     CAST(rcrddt AS DATE) AS rcrddt, CAST(exdt AS DATE) AS exdt, distcd
              FROM read_parquet('{WRDS}/crsp_a_stock/msedist/*.parquet')
              WHERE distcd BETWEEN 3200 AND 3299)
  SELECT DISTINCT ev.eid
  FROM ev JOIN md ON md.permno = ev.j
  WHERE coalesce(md.exdt, md.paydt, md.rcrddt, md.dclrdt) BETWEEN ev.A - INTERVAL 30 DAY AND ev.D + INTERVAL 90 DAY
", p_work("t_ev.parquet")))
dbDisconnect(con, shutdown = TRUE)

fea <- setDT(read_parquet(p_work("t_fea.parquet")))[, .(eid, f, eqv0, wj_rep = wj)]
fl2 <- setDT(read_parquet(p_work("flows2.parquet")))[, .(eid, f, tna0 = tna0m, tna1 = tna1m)]
fx  <- merge(merge(merge(wc, fea, by = c("eid", "f"), all.x = TRUE), eq1, by = c("eid", "f"), all.x = TRUE),
             fl2, by = c("eid", "f"), all.x = TRUE)
fx[, `:=`(
  r0 = as.IDate(r0), r1 = as.IDate(r1),
  eqr0 = eqv0 / (1e6 * tna0), eqr1 = eqv1 / (1e6 * tna1)
)]
fx[, `:=`(
  eqok = as.integer(!is.na(eqr0) & !is.na(eqr1) & eqr0 >= 0.8 & eqr0 <= 1.2 & eqr1 >= 0.8 & eqr1 <= 1.2),
  qe   = as.integer(month(r0) %in% c(3, 6, 9, 12) & month(r1) %in% c(3, 6, 9, 12) &
                    mday(r0 + 1L) == 1L & mday(r1 + 1L) == 1L)
)]
cat(sprintf("Target weight reported vs CRSP-priced (holders): corr = %.6f | mean abs diff (pp) = %.6f\n",
            fx[wj_rep > 0 & !is.na(wj_c), cor(wj_rep, wj_c)],
            fx[wj_rep > 0 & !is.na(wj_c), mean(abs(100 * (wj_rep - wj_c)))]))
cat(sprintf("Fund-deals with common-stock share >= 80%%: %d of %d | eq/TNA ok: %.4f | quarter-end: %.4f\n",
            fx[, sum(!is.na(wj_cc))], nrow(fx), fx[, mean(eqok)], fx[, mean(qe)]))

## 2. Assemble main panel, merger-window returns rk, and run S0-S9 checks
d  <- setDT(read_parquet(p_work("main.parquet")))[!is.na(y)]
ev <- setDT(read_parquet(p_work("ev.parquet")))[, .(eid, A = as.IDate(A), D = as.IDate(D))]
msf_r <- read_wrds_dt("crsp_a_stock/msf", col_select = c("permno", "date", "ret"))
msf_r <- msf_r[date >= as.IDate("2001-01-01") & !is.na(ret)][, mo := as.IDate(format(date, "%Y-%m-01"))]
ev[, `:=`(mA = as.IDate(format(A, "%Y-%m-01")), mD = as.IDate(format(D, "%Y-%m-01")))]
pk <- unique(d[, .(eid, k)])[ev, on = "eid", nomatch = 0L]
rk <- msf_r[pk, on = .(permno = k, mo >= mA, mo <= mD),
            .(eid = i.eid, k = i.k, rk = prod(1 + x.ret) - 1), by = .EACHI, nomatch = 0L][, .(eid, k, rk)]
rk[, rk := wins(rk)]
rm(msf_r, pk); gc()
d  <- merge(d, rk, by = c("eid", "k"), all.x = TRUE)
d  <- merge(d, fx[, .(eid, f, r0, wj_c, wj_cc, eqok, qe)], by = c("eid", "f"), all.x = TRUE)
fa <- setDT(read_parquet(p_work("fattr2.parquet")))[, .(f, grp)]
d  <- merge(d, fa, by = "f", all.x = TRUE)
d[, `:=`(wk = wk0, lwk = log(wk0), rc = fifelse(is.na(c2), 0, wk0 * c2), rk0 = fifelse(is.na(rk), 0, rk))]

mk <- function(x, wv) {
  x <- copy(x)
  x[, w := get(wv)]
  x[is.na(w), w := 0]
  x[, w100 := 100 * w]
  x[, `:=`(
    wrho  = w100 * rho,
    wtop  = w100 * top,
    xm2   = fifelse(w > 0, w * (c1 - c2), 0),
    w_wk  = w100 * wk,
    w_lwk = w100 * lwk,
    w_rc  = w100 * rc,
    w_rk  = w100 * rk0
  )]
  x[!is.na(xm2)]
}

ctrl_c <- c("wk", "lwk", "w_wk", "w_lwk", "w_rc", "w_rk")
samples <- list(
  S0 = mk(d, "wj"),
  S1 = mk(d[!is.na(wj_c)], "wj_c"),
  S2 = mk(d[!is.na(wj_c) & common == 1], "wj_c"),
  S3 = mk(d[!is.na(wj_c) & common == 1 & grp %in% c("diversified", "sector")], "wj_c"),
  S4 = mk(d[!is.na(wj_c) & common == 1 & grp %in% c("diversified", "sector") & r0 >= as.IDate("2010-07-01")], "wj_c"),
  S5 = mk(d[eqok == 1], "wj"),
  S6 = mk(d[qe == 1], "wj"),
  S7 = mk(d[grp %in% "diversified"], "wj"),
  S8 = mk(d[!is.na(wj_cc)], "wj_cc"),
  S9 = mk(d[eqok == 1 & qe == 1 & grp %in% "diversified" & !is.na(wj_cc) & common == 1], "wj_cc")
)

OUT <- list()
for (s in names(samples)) {
  x <- samples[[s]]
  r <- list(
    rho   = bb_ols(x, "y", "wrho",            c("fe", "ek")),
    top   = bb_ols(x, "y", "wtop",            c("fe", "ek")),
    xm    = bb_ols(x, "y", "xm2",             c("fe", "ek")),
    rho_c = bb_ols(x, "y", c("wrho", ctrl_c), c("fe", "ek")),
    top_c = bb_ols(x, "y", c("wtop", ctrl_c), c("fe", "ek")),
    xm_c  = bb_ols(x, "y", c("xm2",  ctrl_c), c("fe", "ek"))
  )
  OUT[[s]] <- lapply(r, function(z) { z$draws <- NULL; z })
  cat(sprintf("\n=== %s (rows=%d, deals=%d, holder fund-deals=%d) ===\n",
              s, nrow(x), uniqueN(x$eid), uniqueN(x[w > 0, fe])))
  print(rbindlist(lapply(names(r), function(n) cbind(spec = n, bb_tab(r[[n]])[1]))))
}

## 3. CRSP delisting distribution codes 32XX check (2,319 of 2,326 deals)
cat(sprintf("\n=== CRSP Delisting Distribution Codes 32XX (%d of %d deals) ===\n", nrow(ev_32), nrow(ev)))
x32 <- mk(d[eid %in% ev_32$eid], "wj")
r32 <- list(
  rho = bb_ols(x32, "y", "wrho", c("fe", "ek")),
  top = bb_ols(x32, "y", "wtop", c("fe", "ek")),
  xm  = bb_ols(x32, "y", "xm2",  c("fe", "ek"))
)
print(rbindlist(lapply(names(r32), function(n) cbind(spec = n, bb_tab(r32[[n]])[1]))))
OUT$dist32 <- list(n_deals_matched = nrow(ev_32), est = lapply(r32, function(z) { z$draws <- NULL; z }))

## 3. Rebuilt Koijen-Yogo 13F and Chen (2025) S12 panels
run_other <- function(pfile, sfile) {
  x  <- setDT(read_parquet(p_work(pfile)))
  sx <- setDT(read_parquet(p_work(sfile)))
  sx[, top := as.integer(rho >= quantile(rho, .9)), by = eid]
  x  <- merge(x, sx[, .(eid, k, rho, top)], by = c("eid", "k"))
  x[, `:=`(y = log(ash1 / ash0), wj100 = 100 * wj)]
  x  <- x[!is.na(y)]
  x[, y := wins(y)]
  x[, `:=`(wrho = wj100 * rho, wtop = wj100 * top)]
  x[, fe := .GRP, by = .(eid, f)]
  x[, ek := .GRP, by = .(eid, k)]
  r <- list(
    rho = bb_ols(x, "y", "wrho", c("fe", "ek")),
    top = bb_ols(x, "y", "wtop", c("fe", "ek"))
  )
  print(lapply(r, bb_tab))
  lapply(r, function(z) { z$draws <- NULL; z })
}

cat("\n=== Rebuilt KY-13F ===\n")
OUT$f13_ky   <- run_other("ps13f_ky.parquet", "sim13f_ky.parquet")
cat("\n=== Rebuilt Chen-S12 ===\n")
OUT$s12_dfls <- run_other("pss12_dfls.parquet", "sims12_dfls.parquet")

saveRDS(OUT, p_work("res_11_construction_checks.rds"))
