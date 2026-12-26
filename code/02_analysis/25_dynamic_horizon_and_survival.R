# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/25_dynamic_horizon_and_survival.R
# Purpose: Multi-quarter dynamic path (r1..r4) for intensive-margin correlation
#          tilt (Panel A), focused-fund holding counts (Panel B), and post-entry
#          survival of takeover-triggered new buys (Panel C) (Appendix Table D.6).
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(arrow); library(data.table); library(fixest); library(DBI); library(duckdb)})
setFixest_nthreads(N_THREADS)
setFixest_estimation(lean = TRUE)

con <- db_connect()
cl  <- ~ eid + f

cat("=== 1. Building multi-horizon report schedule (r0, r1, r2, r3, r4) ===\n")
horiz <- db_query(con, sprintf("
  WITH fr AS (
    SELECT f, CAST(r AS DATE) AS r, nh,
           row_number() OVER (PARTITION BY f ORDER BY CAST(r AS DATE)) AS seq
    FROM read_parquet('%s')
  ),
  fea AS (
    SELECT eid, f, CAST(r0 AS DATE) AS r0, CAST(r1 AS DATE) AS r1, eqv0, nh0, wj
    FROM read_parquet('%s')
  ),
  base AS (
    SELECT fea.eid, fea.f, fea.r0, fea.r1, fea.eqv0, fea.nh0, fea.wj,
           f1.seq AS seq1, f1.nh AS nh1
    FROM fea
    JOIN fr f1 ON f1.f = fea.f AND f1.r = fea.r1
  )
  SELECT b.eid, b.f, b.r0, b.r1, b.eqv0, b.nh0, b.wj, b.nh1,
         f2.r AS r2, f2.nh AS nh2,
         f3.r AS r3, f3.nh AS nh3,
         f4.r AS r4, f4.nh AS nh4
  FROM base b
  LEFT JOIN fr f2 ON f2.f = b.f AND f2.seq = b.seq1 + 1
  LEFT JOIN fr f3 ON f3.f = b.f AND f3.seq = b.seq1 + 2
  LEFT JOIN fr f4 ON f4.f = b.f AND f4.seq = b.seq1 + 3
", p_work("t_fr.parquet"), p_work("t_fea.parquet")))

duckdb_register(con, "horiz_tbl", horiz[, .(eid, f, nh0, r1, r2, r3, r4)])

cat("=== 2. Panel A: Intensive-margin correlation tilt at h = 1, 2, 3, 4 ===\n")
ps_dyn <- db_query(con, sprintf("
  SELECT p.eid, p.f, p.k, p.wj, p.ash0, p.ash1,
         h2.ash AS ash2, h3.ash AS ash3, h4.ash AS ash4
  FROM read_parquet('%s') p
  JOIN horiz_tbl hz ON hz.eid = p.eid AND hz.f = p.f
  LEFT JOIN read_parquet('%s') h2 ON h2.f = p.f AND CAST(h2.r AS DATE) = hz.r2 AND h2.k = p.k
  LEFT JOIN read_parquet('%s') h3 ON h3.f = p.f AND CAST(h3.r AS DATE) = hz.r3 AND h3.k = p.k
  LEFT JOIN read_parquet('%s') h4 ON h4.f = p.f AND CAST(h4.r AS DATE) = hz.r4 AND h4.k = p.k
  WHERE p.ash0 > 0
", p_work("ps.parquet"), p_work("t_h.parquet"), p_work("t_h.parquet"), p_work("t_h.parquet")))

sim <- setDT(read_parquet(p_work("sim_all.parquet")))
sim[, top := as.integer(rho >= quantile(rho, 0.90, na.rm = TRUE)), by = eid]
ps_dyn <- merge(ps_dyn, sim[, .(eid, k, rho, top)], by = c("eid", "k"))
ps_dyn[, `:=`(fe = paste(eid, f), ek = paste(eid, k), wj100 = 100 * wj)]

int_tab <- rbindlist(lapply(1:4, function(h) {
  acol <- paste0("ash", h)
  sub <- ps_dyn[!is.na(get(acol)) & get(acol) > 0]
  sub[, y := wins(log(get(acol) / ash0))]
  m_rho <- feols(y ~ wj100:rho | fe + ek, sub, cluster = cl)
  m_top <- feols(y ~ wj100:top | fe + ek, sub, cluster = cl)
  data.table(horizon = h,
             beta_rho = coef(m_rho)[[1]], se_rho = se(m_rho)[[1]],
             beta_top = coef(m_top)[[1]], se_top = se(m_top)[[1]],
             n = nobs(m_rho))
}))
print(int_tab, digits = 4)
rm(ps_dyn); gc()

cat("\n=== 3. Panel B: Holding-count path dN_h (focused funds, 20 <= N0 <= 100) ===\n")
hf <- horiz[nh0 >= 20L & nh0 <= 100L]
hf[, holder := as.integer(wj > 0)]
dn_tab <- rbindlist(lapply(1:4, function(h) {
  nh_col <- paste0("nh", h)
  sub <- hf[!is.na(get(nh_col))]
  sub[, dn := get(nh_col) - nh0]
  sub <- sub[q_cut(dn)]
  m <- feols(dn ~ holder + nh0 | eid + f, sub, cluster = cl)
  data.table(horizon = h,
             med_days = median(as.numeric(sub[[paste0("r", h)]] - sub$r0), na.rm = TRUE),
             est = coef(m)[["holder"]], se = se(m)[["holder"]], n = nobs(m))
}))
print(dn_tab, digits = 4)

cat("\n=== 4. Panel C: Post-entry survival of takeover new buys (r1 -> r2, r3, r4) ===\n")
new_surv <- db_query(con, sprintf("
  WITH ent AS (
    SELECT p.eid, p.f, p.k, p.wj, p.ash1 * p.p0 / p.eqv0 AS w_new
    FROM read_parquet('%s') p
    WHERE p.ash0 = 0 AND p.ash1 > 0 AND p.eqv0 > 0
  )
  SELECT e.eid, e.f, e.k, e.wj, e.w_new, hz.nh0,
         CASE WHEN hz.r2 IS NOT NULL THEN CASE WHEN h2.ash > 0 THEN 1 ELSE 0 END ELSE NULL END AS surv2,
         CASE WHEN hz.r3 IS NOT NULL THEN CASE WHEN h3.ash > 0 THEN 1 ELSE 0 END ELSE NULL END AS surv3,
         CASE WHEN hz.r4 IS NOT NULL THEN CASE WHEN h4.ash > 0 THEN 1 ELSE 0 END ELSE NULL END AS surv4
  FROM ent e
  JOIN horiz_tbl hz ON hz.eid = e.eid AND hz.f = e.f
  LEFT JOIN read_parquet('%s') h2 ON h2.f = e.f AND CAST(h2.r AS DATE) = hz.r2 AND h2.k = e.k
  LEFT JOIN read_parquet('%s') h3 ON h3.f = e.f AND CAST(h3.r AS DATE) = hz.r3 AND h3.k = e.k
  LEFT JOIN read_parquet('%s') h4 ON h4.f = e.f AND CAST(h4.r AS DATE) = hz.r4 AND h4.k = e.k
", p_work("pos.parquet"), p_work("t_h.parquet"), p_work("t_h.parquet"), p_work("t_h.parquet")))
dbDisconnect(con, shutdown = TRUE)

new_surv[, `:=`(holder = as.integer(wj > 0), wj100 = 100 * wj, w_new = wins(w_new))]
surv_tab <- rbindlist(lapply(c("All funds", "Focused (20<=N0<=100)"), function(lbl) {
  sub0 <- if (lbl == "All funds") new_surv else new_surv[nh0 >= 20L & nh0 <= 100L]
  rbindlist(lapply(2:4, function(h) {
    scol <- paste0("surv", h)
    sub <- sub0[!is.na(get(scol))]
    m_h <- feols(as.formula(paste(scol, "~ holder + w_new | eid + f")), sub, cluster = cl)
    m_w <- feols(as.formula(paste(scol, "~ wj100 + w_new | eid + f")), sub, cluster = cl)
    data.table(sample = lbl, report = paste0("r", h),
               base_rate = mean(sub[[scol]]),
               diff_holder = coef(m_h)[["holder"]], se_holder = se(m_h)[["holder"]],
               slope_wj100 = coef(m_w)[["wj100"]],  se_wj100  = se(m_w)[["wj100"]],
               n = nobs(m_h))
  }))
}))
print(surv_tab, digits = 4)

saveRDS(list(int_tab = int_tab, dn_tab = dn_tab, surv_tab = surv_tab),
        p_work("res_25_dynamic_survival.rds"))
cat("Saved", p_work("res_25_dynamic_survival.rds"), "\n")
