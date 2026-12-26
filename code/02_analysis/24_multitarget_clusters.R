# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/24_multitarget_clusters.R
# Purpose: Multi-target and same-sector cluster removals on continuing holdings
#          (Appendix Table B.1, Panel C).
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(arrow); library(data.table); library(fixest); library(DBI); library(duckdb)})
setFixest_nthreads(N_THREADS)
setFixest_estimation(lean = TRUE)

cat("=== 1. Building multi-target and same-SIC2 cluster indicators ===\n")
ev  <- setDT(read_parquet(p_work("ev.parquet")))[, .(eid, j, A = as.IDate(A), D = as.IDate(D))]
sim <- setDT(read_parquet(p_work("sim_all.parquet")))
sim[, top := as.integer(rho >= quantile(rho, 0.90, na.rm = TRUE)), by = eid]

con <- db_connect()
ms_sic <- db_query(con, "
  SELECT permno, CAST(namedt AS DATE) AS d1, CAST(nameendt AS DATE) AS d2,
         CAST(siccd AS INTEGER) AS siccd
  FROM read_parquet('{WRDS}/crsp_a_stock/msenames/*.parquet')
  WHERE siccd IS NOT NULL AND siccd > 0
")
dbDisconnect(con, shutdown = TRUE)
ms_sic[, `:=`(d1 = as.IDate(d1), d2 = as.IDate(d2))]

ev_sic <- ms_sic[ev, on = .(permno = j, d1 <= A, d2 >= A), mult = "last",
                 .(eid, j, A, D, j_sic2 = siccd %/% 100L)]

fea <- setDT(read_parquet(p_work("t_fea.parquet")))[, .(eid, f, r0 = as.IDate(r0), r1 = as.IDate(r1), wj)]
fea <- merge(fea, ev_sic[, .(eid, j_sic2)], by = "eid")
fea_h <- fea[wj > 0]

win_agg <- fea_h[, .(n_deals_win = .N, sum_wj_win = sum(wj)), by = .(f, r0, r1)]
sic_agg <- fea_h[!is.na(j_sic2), .(n_sic2_deals_win = .N, sum_wj_sic2_win = sum(wj)), by = .(f, r0, r1, j_sic2)]

fea_h <- merge(fea_h, win_agg, by = c("f", "r0", "r1"), all.x = TRUE)
fea_h <- merge(fea_h, sic_agg, by = c("f", "r0", "r1", "j_sic2"), all.x = TRUE)
fea_h[is.na(n_sic2_deals_win), `:=`(n_sic2_deals_win = 1L, sum_wj_sic2_win = wj)]

cat(sprintf("Holder fund-deals: multi-deal (>=2) = %d | same-SIC2 cluster (>=2) = %d | combined wj >= 3%% = %d\n",
            fea_h[n_deals_win >= 2L, .N], fea_h[n_sic2_deals_win >= 2L, .N], fea_h[sum_wj_win >= 0.03, .N]))

cat("=== 2. Estimating continuing-holdings cluster regressions ===\n")
d <- setDT(read_parquet(p_work("ps.parquet")))
d <- merge(d, sim[, .(eid, k, rho, top)], by = c("eid", "k"))
d <- merge(d, fea_h[, .(eid, f, n_deals_win, sum_wj_win, n_sic2_deals_win)], by = c("eid", "f"), all.x = TRUE)
d[is.na(n_deals_win), `:=`(n_deals_win = 0L, sum_wj_win = 0, n_sic2_deals_win = 0L)]
d[, `:=`(
  fe            = paste(eid, f),
  ek            = paste(eid, k),
  wj100         = 100 * wj,
  sum_wj100     = 100 * sum_wj_win,
  y             = wins(log(ash1 / ash0)),
  holder        = as.integer(wj > 0),
  multi_deal    = as.integer(n_deals_win >= 2L),
  sic2_cluster  = as.integer(n_sic2_deals_win >= 2L),
  big_loss_3pct = as.integer(sum_wj_win >= 0.03)
)]
s  <- d[!is.na(y)]
cl <- ~ eid + f

m_multi_rho   <- feols(y ~ wj100:rho + wj100:rho:multi_deal    | fe + ek, s, cluster = cl)
m_multi_top   <- feols(y ~ wj100:top + wj100:top:multi_deal    | fe + ek, s, cluster = cl)
m_clust_rho   <- feols(y ~ wj100:rho + wj100:rho:sic2_cluster  | fe + ek, s, cluster = cl)
m_clust_top   <- feols(y ~ wj100:top + wj100:top:sic2_cluster  | fe + ek, s, cluster = cl)
m_big3_rho    <- feols(y ~ wj100:rho + wj100:rho:big_loss_3pct | fe + ek, s, cluster = cl)
m_big3_top    <- feols(y ~ wj100:top + wj100:top:big_loss_3pct | fe + ek, s, cluster = cl)
s_big3        <- s[holder == 0L | sum_wj_win >= 0.03]
m_sum3_rho    <- feols(y ~ sum_wj100:rho | fe + ek, s_big3, cluster = cl)
m_sum3_top    <- feols(y ~ sum_wj100:top | fe + ek, s_big3, cluster = cl)

tab <- data.table(
  row = c("Multi-deal window (>=2 deals, interaction)",
          "Same-SIC2 cluster (>=2 deals, interaction)",
          "Combined lost weight >= 3% (interaction)",
          "Combined lost weight >= 3% vs. non-holders (sum_wj)"),
  est_rho = c(coef(m_multi_rho)[[2]], coef(m_clust_rho)[[2]], coef(m_big3_rho)[[2]], coef(m_sum3_rho)[[1]]),
  se_rho  = c(se(m_multi_rho)[[2]],   se(m_clust_rho)[[2]],   se(m_big3_rho)[[2]],   se(m_sum3_rho)[[1]]),
  est_top = c(coef(m_multi_top)[[2]], coef(m_clust_top)[[2]], coef(m_big3_top)[[2]], coef(m_sum3_top)[[1]]),
  se_top  = c(se(m_multi_top)[[2]],   se(m_clust_top)[[2]],   se(m_big3_top)[[2]],   se(m_sum3_top)[[1]]),
  n_obs   = c(nobs(m_multi_rho), nobs(m_clust_rho), nobs(m_big3_rho), nobs(m_sum3_rho))
)
print(tab, digits = 4)

saveRDS(list(
  tab = tab,
  counts = c(multi_deal = fea_h[n_deals_win >= 2L, .N],
             sic2_cluster = fea_h[n_sic2_deals_win >= 2L, .N],
             big_loss_3pct = fea_h[sum_wj_win >= 0.03, .N]),
  m_multi_rho = coeftable(m_multi_rho), m_multi_top = coeftable(m_multi_top),
  m_clust_rho = coeftable(m_clust_rho), m_clust_top = coeftable(m_clust_top),
  m_big3_rho  = coeftable(m_big3_rho),  m_big3_top  = coeftable(m_big3_top),
  m_sum3_rho  = coeftable(m_sum3_rho),  m_sum3_top  = coeftable(m_sum3_top)
), p_work("res_24_multitarget_clusters.rds"))
cat("Saved", p_work("res_24_multitarget_clusters.rds"), "\n")
