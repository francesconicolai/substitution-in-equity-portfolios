# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/01_main_sticky_benchmark.R
# Purpose: Core intensive-margin DiD (m-main, a-oriv), sticky weights and turnover
#          (m-sticky), peer benchmarks and active weight (a-bench, a-pushback),
#          and sample summary statistics (m-data, a-bench).
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(arrow); library(data.table); library(fixest); library(DBI); library(duckdb)})
setFixest_nthreads(N_THREADS)
setFixest_estimation(lean = TRUE)

sim <- setDT(read_parquet(p_work("sim_all.parquet")))
ev  <- setDT(read_parquet(p_work("ev.parquet")))[, .(eid, days = as.integer(D - A), yr = year(D))]
sim[, top := as.integer(rho >= quantile(rho, .9)), by = eid]

d <- setDT(read_parquet(p_work("ps.parquet")))
d <- merge(d, sim, by = c("eid", "k"))
d <- merge(d, ev, by = "eid")
d[, `:=`(
  fe = paste(eid, f), ek = paste(eid, k),
  wj100 = 100 * wj,
  y = wins(log(ash1 / ash0)),
  exit = as.integer(is.na(ash1)),
  holder = as.integer(wj > 0)
)]

## Model regressor: w_j * [cov(k, j) - cov(k, p_-j)], annualized, covariances winsorized at 1%/99%
cp <- setDT(read_parquet(p_work("covp.parquet")))[, .(eid, f, k, covp12)]
d  <- merge(d, cp, by = c("eid", "f", "k"), all.x = TRUE)
d[, `:=`(c1 = wins(cov12), c2 = wins(covp12))]
d[, xm := fifelse(wj > 0, wj * (c1 - c2), 0)]

s  <- d[!is.na(y) & !is.na(xm)]
cl <- ~ eid + f

## 1. Main intensive-margin DiD (Table 2: cols 1-5 + raw OLS phi)
m_main <- list(
  rho_hold = feols(y ~ rho         | fe,      s[holder == 1L], cluster = cl),
  hold_rho = feols(y ~ holder:rho  | fe + ek, s,               cluster = cl),
  rho      = feols(y ~ wj100:rho   | fe + ek, s,               cluster = cl),
  rho_u    = feols(y ~ wj100:rho_u | fe + ek, s[!is.na(rho_u)], cluster = cl),
  top      = feols(y ~ wj100:top   | fe + ek, s,               cluster = cl),
  phi      = feols(y ~ xm          | fe + ek, s,               cluster = cl)
)

## 2. Sticky positions, traded-only, and high-turnover funds (Slide m-sticky)
fa <- setDT(read_parquet(p_work("fattr.parquet")))
d  <- merge(d, fa, by = "f", all.x = TRUE)
s  <- merge(s, fa, by = "f", all.x = TRUE)
d[, ratio := ash1 / ash0]
d[, `:=`(
  buy  = as.integer(!is.na(ratio) & ratio > 1.01),
  sell = as.integer(is.na(ratio)  | ratio < 0.99)
)]
s[, traded := abs(y) > 0.01]
turn_hi <- quantile(unique(fa[!is.na(turn), .(f, turn)])$turn, 2 / 3)

m_sticky <- list(
  buy        = feols(buy  ~ wj100:rho | fe + ek, d, cluster = cl),
  sell       = feols(sell ~ wj100:rho | fe + ek, d, cluster = cl),
  traded_rho = feols(y    ~ wj100:rho | fe + ek, s[traded == TRUE], cluster = cl),
  traded_top = feols(y    ~ wj100:top | fe + ek, s[traded == TRUE], cluster = cl),
  hi_turn    = feols(y    ~ wj100:rho | fe + ek, s[!is.na(turn) & turn >= turn_hi], cluster = cl)
)

## 3. Leave-one-out Lipper peer benchmark and active weight (Slides a-bench, a-pushback)
bn  <- setDT(read_parquet(p_work("bench.parquet")))
fev <- setDT(read_parquet(p_work("fea.parquet")))[, .(eid, f, eqv0)]
s   <- merge(s, fev, by = c("eid", "f"), all.x = TRUE)
s   <- merge(s, bn[, .(eid, lipper, sjv, sv)], by = c("eid", "lipper"), all.x = TRUE)
s[, bj := fifelse(is.na(sjv), 0, (sjv - wj * eqv0) / (sv - eqv0))]
s[!is.finite(bj) | bj < 0, bj := 0]
s[, `:=`(bj100 = 100 * bj, aj100 = 100 * (wj - bj))]
sb <- s[!is.na(lipper)]

m_bench <- list(
  sep_rho    = feols(y ~ wj100:rho + bj100:rho | fe + ek, sb, cluster = cl),
  active_rho = feols(y ~ aj100:rho             | fe + ek, sb, cluster = cl),
  sep_top    = feols(y ~ wj100:top + bj100:top | fe + ek, sb, cluster = cl)
)

## Sample summary statistics (Slides m-data, m-main, m-sticky, a-bench)
con_mw <- db_connect()
tmw <- db_query(con_mw, sprintf("
  WITH ev AS (SELECT eid, j, last_day(CAST(A AS DATE) - INTERVAL 1 MONTH) AS mo FROM read_parquet('%s')),
       m  AS (SELECT permno, last_day(CAST(date AS DATE)) AS mo, abs(prc) * shrout AS me
              FROM read_parquet('{WRDS}/crsp_a_stock/msf/*.parquet')
              WHERE date >= DATE '2002-01-01' AND prc IS NOT NULL AND shrout > 0),
       tot AS (SELECT mo, sum(me) AS tot_me FROM m GROUP BY mo)
  SELECT ev.eid, m.me / tot.tot_me AS mkt_w
  FROM ev JOIN m ON m.permno = ev.j AND m.mo = ev.mo JOIN tot ON tot.mo = ev.mo
", p_work("ev.parquet")))
dbDisconnect(con_mw, shutdown = TRUE)

hold    <- unique(d[holder == 1, .(fe, wj)])
bj_hold <- unique(sb[holder == 1, .(fe, bj)])
topw    <- d[holder == 1 & in_rand == TRUE, .(tw = sum(wk0 * top) / sum(wk0)), by = fe][, median(tw)]
num <- list(
  n_rows            = nrow(d),
  n_rows_int        = nrow(s),
  n_ev              = uniqueN(d$eid),
  n_funds           = uniqueN(d$f),
  n_fe_hold         = uniqueN(d[holder == 1, fe]),
  wj_mean           = mean(hold$wj),
  wj_med            = median(hold$wj),
  days_med          = ev[, median(days)],
  top_b             = coef(m_main$top)[[1]],
  top_se            = se(m_main$top)[[1]],
  phi_raw           = coef(m_main$phi)[[1]],
  phi_raw_se        = se(m_main$phi)[[1]],
  topshare          = topw,
  unchanged         = s[, mean(!traded)],
  unchanged_hold    = s[holder == 1L, mean(!traded)],
  buy_rate          = d[, mean(buy)],
  sell_rate         = d[, mean(sell)],
  turn_hi           = turn_hi,
  tgt_mktw_med_pct  = 100 * median(tmw$mkt_w, na.rm = TRUE),
  tgt_mktw_p90_pct  = 100 * unname(quantile(tmw$mkt_w, 0.90, na.rm = TRUE)),
  bj_hold_mean_pct  = 100 * mean(bj_hold$bj, na.rm = TRUE)
)

## Sampling weights (IPW), random-60 subsample, and breadth-bin x stock x deal FE (Table B.1)
fea_n0 <- setDT(read_parquet(p_work("t_fea.parquet")))[, .(eid, f, nh0)]
s_w    <- merge(s[!is.na(rho)], fea_n0, by = c("eid", "f"), all.x = TRUE)
s_w[, M_ef   := pmax(nh0 - as.integer(wj100 > 0), 1L)]
s_w[, ipw    := fifelse(!is.na(sic2) & sic2, 1.0, pmax(1.0, M_ef / 60.0))]
s_w[, nbin   := cut(nh0, breaks = c(0, 40, 60, 85, 120, 200, 400, 800, Inf), labels = FALSE)]
s_w[, ek_nb  := .GRP, by = .(eid, k, nbin)]
m_samp <- list(
  ipw_rho  = feols(y ~ wj100:rho | fe + ek,    s_w, weights = ~ ipw, cluster = cl),
  ipw_top  = feols(y ~ wj100:top | fe + ek,    s_w, weights = ~ ipw, cluster = cl),
  rand_rho = feols(y ~ wj100:rho | fe + ek,    s_w[in_rand == TRUE], cluster = cl),
  rand_top = feols(y ~ wj100:top | fe + ek,    s_w[in_rand == TRUE], cluster = cl),
  nbin_rho = feols(y ~ wj100:rho | fe + ek_nb, s_w,                  cluster = cl),
  nbin_top = feols(y ~ wj100:top | fe + ek_nb, s_w,                  cluster = cl)
)
rm(s_w, fea_n0); gc()

saveRDS(list(main = m_main, sticky = m_sticky, bench = m_bench, samp = m_samp, num = num),
        p_work("res_01_main_sticky_bench.rds"))

cat("\n=== Main DiD ===\n");   print(etable(m_main,   digits = 4))
cat("\n=== Sticky ===\n");     print(etable(m_sticky, digits = 4))
cat("\n=== Benchmarks ===\n"); print(etable(m_bench,  digits = 4))
cat("\n=== Sampling & Breadth FE ===\n"); print(etable(m_samp, digits = 4))
str(num)
