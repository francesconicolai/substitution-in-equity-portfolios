# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/10_dollar_diversion.R
# Purpose: Conlon-Mortimer dollar diversion ratios from complete portfolios (Slide a-div).
# ==============================================================================
source("code/00_config.R")
source("code/lib/bb.R")

suppressMessages({library(arrow); library(data.table)})

pos <- setDT(read_parquet(p_work("pos.parquet")))
pos[, `:=`(dx = (ash1 - ash0) * p0, x0 = ash0 * p0)]
pos[, `:=`(X0 = sum(x0), DX = sum(dx)), by = .(eid, f)]
pos <- pos[X0 > 0]
pos[, `:=`(alpha = DX / X0, e = dx - (DX / X0) * x0)]

rh <- setDT(read_parquet(p_work("rho_all.parquet")))[, .(eid, k, rho)]
pos <- merge(pos, rh, by = c("eid", "k"), all.x = TRUE)
th  <- unique(pos[!is.na(rho), .(eid, k, rho)])[, .(t90 = quantile(rho, .9), t95 = quantile(rho, .95)), by = eid]
pos <- merge(pos, th, by = "eid", all.x = TRUE)

ev  <- setDT(read_parquet(p_work("ev.parquet")))[, .(eid, j, mo = as.IDate(format(as.IDate(A), "%Y-%m-01")) - 1L)]
em  <- setDT(read_parquet(p_work("ev_mend.parquet")))
msf <- setDT(read_parquet(p_work("t_msf.parquet")))[, .(permno, mo = as.IDate(mo), hsiccd)]
cq  <- setDT(read_parquet(p_work("char_q.parquet")))[, .(permno, mo = as.IDate(mo), q_lme, q_bm, q_mom)]
bq  <- setDT(read_parquet(p_work("beta_q.parquet")))[, .(permno, m_end, q_beta)]

ev <- merge(ev, msf[, .(j = permno, mo, sicj = hsiccd)], by = c("j", "mo"), all.x = TRUE)
ev <- merge(ev, em, by = "eid")
ev <- merge(ev, cq[, .(j = permno, mo, j_lme = q_lme, j_bm = q_bm, j_mom = q_mom)], by = c("j", "mo"), all.x = TRUE)
ev <- merge(ev, bq[, .(j = permno, m_end, j_beta = q_beta)], by = c("j", "m_end"), all.x = TRUE)

pos <- merge(pos, ev[, .(eid, mo, m_end, sicj, j_lme, j_bm, j_mom, j_beta)], by = "eid")
pos <- merge(pos, msf[, .(k = permno, mo, sick = hsiccd)], by = c("k", "mo"), all.x = TRUE)
pos <- merge(pos, cq[, .(k = permno, mo, k_lme = q_lme, k_bm = q_bm, k_mom = q_mom)], by = c("k", "mo"), all.x = TRUE)
pos <- merge(pos, bq[, .(k = permno, m_end, k_beta = q_beta)], by = c("k", "m_end"), all.x = TRUE)

G <- list(
  top10 = quote(!is.na(rho) & rho >= t90),
  top5  = quote(!is.na(rho) & rho >= t95),
  sic2  = quote(!is.na(sick) & sick %/% 100 == sicj %/% 100),
  sic3  = quote(!is.na(sick) & sick %/% 10 == sicj %/% 10),
  size  = quote(!is.na(k_lme) & !is.na(j_lme) & k_lme == j_lme),
  bm    = quote(!is.na(k_bm) & !is.na(j_bm) & k_bm == j_bm),
  mom   = quote(!is.na(k_mom) & !is.na(j_mom) & k_mom == j_mom),
  beta  = quote(!is.na(k_beta) & !is.na(j_beta) & k_beta == j_beta)
)
for (g in names(G)) pos[, (paste0("g_", g)) := as.integer(eval(G[[g]]) %in% TRUE)]

agg <- pos[, c(
  list(wj = wj[1], X0 = X0[1],
       has_top = as.integer(!is.na(t90[1])), has_sic = as.integer(!is.na(sicj[1])),
       has_lme = as.integer(!is.na(j_lme[1])), has_bm = as.integer(!is.na(j_bm[1])),
       has_mom = as.integer(!is.na(j_mom[1])), has_beta = as.integer(!is.na(j_beta[1]))),
  setNames(lapply(names(G), function(g) sum(e * get(paste0("g_", g))) / X0[1]), paste0("E_", names(G))),
  setNames(lapply(names(G), function(g) sum(x0 * get(paste0("g_", g))) / X0[1]), paste0("z_", names(G)))
), by = .(eid, f)]
agg[, ps := wj / (1 - wj)]

has_map <- c(top10 = "has_top", top5 = "has_top", sic2 = "has_sic", sic3 = "has_sic",
             size = "has_lme", bm = "has_bm", mom = "has_mom", beta = "has_beta")
R <- list(); T_out <- list()
for (g in names(G)) {
  x <- copy(agg[get(has_map[[g]]) == 1L])
  x[, Ey := wins(get(paste0("E_", g)), a = 0.005)]
  r <- bb_ols(x, "Ey", "ps", "eid")
  R[[g]] <- r
  zbar <- x[wj > 0, weighted.mean(get(paste0("z_", g)), ps)]
  T_out[[g]] <- data.table(
    group = g, logit_share = zbar, gamma = r$b, bb_sd = r$sd,
    lo = r$lo, hi = r$hi, diversion = zbar + r$b,
    share_of_full = r$b / (1 - zbar),
    share_of_full_lo = r$lo / (1 - zbar),
    share_of_full_hi = r$hi / (1 - zbar),
    n_deals = r$G, n_obs = r$n
  )
}

T_out <- rbindlist(T_out)
print(T_out, digits = 4)
cat("fund-deals:", nrow(agg), " holders:", agg[wj > 0, .N], "\n")
saveRDS(list(T = T_out, n_fd = nrow(agg), n_hold = agg[wj > 0, .N],
             R = lapply(R, function(r) { r$draws <- NULL; r })),
        p_work("res_10_dollar_diversion.rds"))
