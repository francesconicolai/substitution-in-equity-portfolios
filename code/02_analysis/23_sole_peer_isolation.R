# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/23_sole_peer_isolation.R
# Purpose: Local peer isolation and sole-surviving-peer tests on continuing
#          holdings (Appendix Table C.1, Panel C).
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(arrow); library(data.table); library(fixest); library(DBI); library(duckdb)})
setFixest_nthreads(N_THREADS)
setFixest_estimation(lean = TRUE)

cat("=== 1. Computing complete-portfolio pre-deal peer counts ===\n")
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
                 .(eid, j, A, D, j_sic2 = siccd %/% 100L, j_sic3 = siccd %/% 10L)]

pos <- setDT(read_parquet(p_work("pos.parquet")))[ash0 > 0]
pos <- merge(pos, ev_sic[, .(eid, A, j_sic2, j_sic3)], by = "eid")
pos_k_sic <- unique(pos[, .(eid, k, A)])
pos_k_sic <- ms_sic[pos_k_sic, on = .(permno = k, d1 <= A, d2 >= A), mult = "last",
                    .(eid, k = permno, k_sic2 = siccd %/% 100L, k_sic3 = siccd %/% 10L)]
pos <- merge(pos, pos_k_sic, by = c("eid", "k"), all.x = TRUE)
pos <- merge(pos, sim[, .(eid, k, rho, top)], by = c("eid", "k"), all.x = TRUE)

pos[, `:=`(
  same_sic2 = as.integer(!is.na(j_sic2) & !is.na(k_sic2) & j_sic2 == k_sic2),
  same_sic3 = as.integer(!is.na(j_sic3) & !is.na(k_sic3) & j_sic3 == k_sic3)
)]

peer_cnt <- pos[, .(
  n_hold0 = .N,
  n_sic2  = sum(same_sic2, na.rm = TRUE),
  n_sic3  = sum(same_sic3, na.rm = TRUE),
  n_top   = sum(top == 1L, na.rm = TRUE)
), by = .(eid, f)]
rm(pos, pos_k_sic); gc()

cat("=== 2. Estimating sole-peer and local-isolation regressions ===\n")
d <- setDT(read_parquet(p_work("ps.parquet")))
d <- merge(d, sim[, .(eid, k, rho, top)], by = c("eid", "k"))
d <- merge(d, peer_cnt, by = c("eid", "f"), all.x = TRUE)
d[, `:=`(
  fe     = paste(eid, f),
  ek     = paste(eid, k),
  wj100  = 100 * wj,
  y      = wins(log(ash1 / ash0)),
  holder = as.integer(wj > 0)
)]
s <- d[!is.na(y)]

s[, `:=`(
  sole_sic3  = as.integer(sic3 == 1L & n_sic3 == 1L),
  few_sic3   = as.integer(sic3 == 1L & n_sic3 >= 2L & n_sic3 <= 5L),
  many_sic3  = as.integer(sic3 == 1L & n_sic3 > 5L),
  sole_sic2  = as.integer(sic2 == 1L & n_sic2 == 1L),
  few_sic2   = as.integer(sic2 == 1L & n_sic2 >= 2L & n_sic2 <= 5L),
  many_sic2  = as.integer(sic2 == 1L & n_sic2 > 5L),
  sole_top   = as.integer(top == 1L & n_top == 1L),
  few_top    = as.integer(top == 1L & n_top >= 2L & n_top <= 5L),
  many_top   = as.integer(top == 1L & n_top > 5L),
  inv_n_sic3 = fifelse(sic3 == 1L & n_sic3 > 0L, 1 / n_sic3, 0),
  inv_n_top  = fifelse(top == 1L & n_top > 0L, 1 / n_top, 0)
)]

cl <- ~ eid + f
m_sic3   <- feols(y ~ wj100:sole_sic3 + wj100:few_sic3 + wj100:many_sic3 | fe + ek, s, cluster = cl)
m_sic2   <- feols(y ~ wj100:sole_sic2 + wj100:few_sic2 + wj100:many_sic2 | fe + ek, s, cluster = cl)
m_top    <- feols(y ~ wj100:sole_top  + wj100:few_top  + wj100:many_top  | fe + ek, s, cluster = cl)
m_inv    <- feols(y ~ wj100:sic3 + wj100:inv_n_sic3 + wj100:top + wj100:inv_n_top | fe + ek, s, cluster = cl)

sf <- s[n_hold0 <= 100L]
m_sic3_f <- feols(y ~ wj100:sole_sic3 + wj100:few_sic3 + wj100:many_sic3 | fe + ek, sf, cluster = cl)
m_top_f  <- feols(y ~ wj100:sole_top  + wj100:few_top  + wj100:many_top  | fe + ek, sf, cluster = cl)

summary_tab <- data.table(
  spec = c("Sole SIC3 peer (all funds)", "Sole SIC2 peer (all funds)",
           "Sole top-10% rho peer (all funds)", "Sole SIC3 peer (focused, N0<=100)",
           "Sole top-10% rho peer (focused, N0<=100)",
           "Inverse peer count 1/n_sic3 (all funds)", "Inverse peer count 1/n_top (all funds)"),
  est = c(coef(m_sic3)[["wj100:sole_sic3"]], coef(m_sic2)[["wj100:sole_sic2"]],
          coef(m_top)[["wj100:sole_top"]],   coef(m_sic3_f)[["wj100:sole_sic3"]],
          coef(m_top_f)[["wj100:sole_top"]], coef(m_inv)[["wj100:inv_n_sic3"]],
          coef(m_inv)[["wj100:inv_n_top"]]),
  se  = c(se(m_sic3)[["wj100:sole_sic3"]],   se(m_sic2)[["wj100:sole_sic2"]],
          se(m_top)[["wj100:sole_top"]],     se(m_sic3_f)[["wj100:sole_sic3"]],
          se(m_top_f)[["wj100:sole_top"]],   se(m_inv)[["wj100:inv_n_sic3"]],
          se(m_inv)[["wj100:inv_n_top"]]),
  n_hold_sole = c(s[holder == 1L & sole_sic3 == 1L, .N], s[holder == 1L & sole_sic2 == 1L, .N],
                  s[holder == 1L & sole_top == 1L, .N],  sf[holder == 1L & sole_sic3 == 1L, .N],
                  sf[holder == 1L & sole_top == 1L, .N], NA_integer_, NA_integer_),
  n_obs = c(nobs(m_sic3), nobs(m_sic2), nobs(m_top), nobs(m_sic3_f),
            nobs(m_top_f), nobs(m_inv), nobs(m_inv))
)
print(summary_tab, digits = 4)

res <- list(
  summary_tab = summary_tab,
  m_sic3 = coeftable(m_sic3), m_sic2 = coeftable(m_sic2), m_top = coeftable(m_top),
  m_inv  = coeftable(m_inv),  m_sic3_f = coeftable(m_sic3_f), m_top_f = coeftable(m_top_f)
)
saveRDS(res, p_work("res_23_sole_peer_isolation.rds"))
cat("Saved", p_work("res_23_sole_peer_isolation.rds"), "\n")
