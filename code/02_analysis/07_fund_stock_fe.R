# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/02_analysis/07_fund_stock_fe.R
# Purpose: Stacked fund x stock fixed effects test (Slide a-controls).
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(arrow); library(data.table); library(fixest)})
setFixest_nthreads(N_THREADS)
setFixest_estimation(lean = TRUE)

d <- setDT(read_parquet(p_work("main.parquet")))[!is.na(y)]
d[, `:=`(wrho = wj100 * rho, wtop = wj100 * top)]
d[, fk := .GRP, by = .(f, k)]
d[, `:=`(nd = uniqueN(eid), vh = uniqueN(holder)), by = fk]
x <- d[nd >= 2 & vh == 2]
cat("Rows with fund-stock holder variation:", nrow(x),
    " | pairs:", uniqueN(x$fk), " | funds:", uniqueN(x$f), "\n")

M <- list(
  rho = feols(y ~ wrho | fe + ek + fk, x, cluster = ~ eid + f),
  top = feols(y ~ wtop | fe + ek + fk, x, cluster = ~ eid + f)
)
print(etable(M, digits = 4))

saveRDS(list(ct = lapply(M, coeftable), n = nobs(M$rho),
             n_fk = unname(M$rho$fixef_sizes[["fk"]]), n_f = uniqueN(x$f)),
        p_work("res_07_fund_stock_fe.rds"))
