# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/02_lipper_rebalancing_controls.R
# Purpose: Rebalancing controls for phi (Slide a-oriv) and Lipper x stock x deal
#          fixed effects (Slide a-controls) with deal-level Bayesian bootstrap.
# ==============================================================================
source("code/00_config.R")
source("code/lib/bb.R")

suppressMessages({library(arrow); library(data.table); library(fixest)})

d  <- setDT(read_parquet(p_work("main.parquet")))[!is.na(y)]
ev <- setDT(read_parquet(p_work("ev.parquet")))[, .(eid, A = as.IDate(A), D = as.IDate(D))]

## Stock k's buy-and-hold return from announcement month through delisting month
msf <- read_wrds_dt("crsp_a_stock/msf", col_select = c("permno", "date", "ret"))
msf <- msf[date >= as.IDate("2001-01-01") & !is.na(ret)][, mo := as.IDate(format(date, "%Y-%m-01"))]
ev[, `:=`(mA = as.IDate(format(A, "%Y-%m-01")), mD = as.IDate(format(D, "%Y-%m-01")))]
pk <- unique(d[, .(eid, k)])[ev, on = "eid", nomatch = 0L]
rk <- msf[pk, on = .(permno = k, mo >= mA, mo <= mD),
          .(eid = i.eid, k = i.k, rk = prod(1 + x.ret) - 1), by = .EACHI, nomatch = 0L][, .(eid, k, rk)]
rk[, rk := wins(rk)]
d <- merge(d, rk, by = c("eid", "k"), all.x = TRUE)

d[, `:=`(
  wk = wk0, lwk = log(wk0),
  rc = fifelse(is.na(c2), 0, wk0 * c2),
  wrho = wj100 * rho, wtop = wj100 * top
)]
fea_n <- setDT(read_parquet(p_work("t_fea.parquet")))[, .(eid, f, nh0)]
d <- merge(d, fea_n, by = c("eid", "f"), all.x = TRUE)
d[, `:=`(
  wj_wk = wj100 * wk, wj_lwk = wj100 * lwk,
  wj_rc = wj100 * rc, wj_rk  = wj100 * fifelse(is.na(rk), 0, rk),
  invN_wk = (1 / nh0) * wk, invN_lwk = (1 / nh0) * lwk
)]
ctrl        <- c("wk", "lwk", "wj_wk", "wj_lwk", "wj_rc", "wj_rk")
ctrl_predet <- c("wk", "lwk", "wj_wk", "wj_lwk", "wj_rc")
ctrl_nonwj  <- c("wk", "lwk", "invN_wk", "invN_lwk")

R <- list()
dm <- d[!is.na(xm)]
R$rho_base       <- bb_ols(dm, "y", "wrho", c("fe", "ek"))
R$rho_ctrl       <- bb_ols(dm, "y", c("wrho", ctrl), c("fe", "ek"))
R$top_base       <- bb_ols(dm, "y", "wtop", c("fe", "ek"))
R$top_ctrl       <- bb_ols(dm, "y", c("wtop", ctrl), c("fe", "ek"))
R$xm_base        <- bb_ols(dm, "y", "xm", c("fe", "ek"))
R$xm_ctrl        <- bb_ols(dm, "y", c("xm", ctrl), c("fe", "ek"))
R$xm_ctrl_predet <- bb_ols(dm, "y", c("xm", ctrl_predet), c("fe", "ek"))
R$xm_ctrl_nonwj  <- bb_ols(dm[!is.na(nh0)], "y", c("xm", ctrl_nonwj), c("fe", "ek"))
R$sep_base       <- bb_ols(dm, "y", c("xj", "xp"), c("fe", "ek"))
R$sep_ctrl       <- bb_ols(dm, "y", c("xj", "xp", ctrl), c("fe", "ek"))

## Pre-announcement placebo window (pre.parquet)
pre <- setDT(read_parquet(p_work("pre.parquet")))[!is.na(y_pre)]
pre[, y_pre := wins(y_pre)]
pre <- merge(pre, dm[, .(eid, f, k, xm, wk, lwk, wj_wk, wj_lwk, wj_rc)], by = c("eid", "f", "k"))
pre <- pre[!is.na(xm) & !is.na(wk) & wk > 0]
pre[, `:=`(fe = .GRP), by = .(eid, f)]
pre[, `:=`(ek = .GRP), by = .(eid, k)]
m_pre0 <- feols(y_pre ~ xm | fe + ek, pre, cluster = ~ eid + f)
m_pre1 <- feols(y_pre ~ xm + wk + lwk + wj_wk + wj_lwk + wj_rc | fe + ek, pre, cluster = ~ eid + f)
pre_tab <- data.table(
  spec = c("pre_xm_base", "pre_xm_ctrl"),
  est  = c(coef(m_pre0)[["xm"]], coef(m_pre1)[["xm"]]),
  se   = c(se(m_pre0)[["xm"]],   se(m_pre1)[["xm"]]),
  N    = c(nobs(m_pre0),         nobs(m_pre1))
)
rm(pre, m_pre0, m_pre1); gc()

## Same-Lipper-class comparison: deal x stock x Lipper FE
dl <- d[!is.na(lipper)]
dl[, ok := any(holder == 1) & any(holder == 0), by = .(eid, lipper)]
dl <- dl[ok == TRUE]
dl[, ekl := .GRP, by = .(eid, k, lipper)]
R$lip_rho <- bb_ols(dl, "y", "wrho", c("fe", "ekl"))
R$lip_top <- bb_ols(dl, "y", "wtop", c("fe", "ekl"))

for (nm in names(R)) {
  cat("\n==", nm, "\n")
  if (nm %in% c("xm_ctrl", "sep_base", "sep_ctrl")) print(bb_tab(R[[nm]])) else print(bb_tab(R[[nm]])[1])
}
cat("\n== pre_announcement_window_placebo\n"); print(pre_tab, digits = 4)
saveRDS(list(R = lapply(R, function(r) { r$draws <- NULL; r$fun_draws <- NULL; r }), pre_tab = pre_tab),
        p_work("res_02_lipper_rebal.rds"))
