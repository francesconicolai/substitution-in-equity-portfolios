# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/18_base_analysis_panel.R
# Purpose: Assemble unified intensive/extensive analysis panel (main.parquet) for bootstrap tests.
# ==============================================================================
source("code/00_config.R")

## Analysis-ready fund-deal-stock panel used by the new tests (scripts 3x). Same construction as 10_exhibits.R,
## plus share code / exchange of k at the announcement, integer fixed-effect ids and fund attributes.
suppressMessages({library(arrow); library(data.table); library(duckdb)})
W <- WORK_DIR
wins <- function(v) { q <- quantile(v, c(.01, .99), na.rm = TRUE); pmin(pmax(v, q[1]), q[2]) }
d <- setDT(read_parquet(file.path(W, "ps.parquet")))
sim <- setDT(read_parquet(file.path(W, "sim_all.parquet")))[, .(eid, k, rho, rho_u, cov12)]
sim[, top := as.integer(rho >= quantile(rho, .9)), by = eid]
ev <- setDT(read_parquet(file.path(W, "ev.parquet")))
cp <- setDT(read_parquet(file.path(W, "covp.parquet")))[, .(eid, f, k, covp12)]
d <- merge(d, sim, by = c("eid", "k")); d <- merge(d, cp, by = c("eid", "f", "k"), all.x = TRUE)
d[, `:=`(y = wins(log(ash1 / ash0)), exit = as.integer(is.na(ash1)), holder = as.integer(wj > 0), wj100 = 100 * wj,
         c1 = wins(cov12), c2 = wins(covp12))]
d[, `:=`(xj = fifelse(wj > 0, wj * c1, 0), xp = fifelse(wj > 0, wj * c2, 0))]
d[, xm := xj - xp]
## share code and exchange of k at the announcement month (common stocks 10/11 on NYSE/AMEX/Nasdaq, as in Koijen-Yogo)
con <- db_connect()
nm <- setDT(dbGetQuery(con, sql_path("SELECT permno k, namedt, nameendt, shrcd, exchcd FROM read_parquet('{WRDS}/crsp_a_stock/msenames/*.parquet')")))
dbDisconnect(con, shutdown = TRUE)
ka <- unique(merge(d[, .(eid, k)], ev[, .(eid, A)], by = "eid"))
ka[, A := as.IDate(A)]; nm[, `:=`(namedt = as.IDate(namedt), nameendt = as.IDate(nameendt))]
setorder(nm, k, namedt, nameendt, shrcd, exchcd)
ka <- nm[ka, on = .(k, namedt <= A, nameendt >= A), .(eid = i.eid, k = i.k, shrcd = x.shrcd, exchcd = x.exchcd), mult = "last"]
d <- merge(d, ka, by = c("eid", "k"), all.x = TRUE)
d[, common := as.integer(shrcd %in% c(10, 11) & exchcd %in% 1:3)]
fa <- setDT(read_parquet(file.path(W, "fattr.parquet")))
d <- merge(d, fa, by = "f", all.x = TRUE)
setorder(d, eid, f, k)
d[, `:=`(fe = .GRP), by = .(eid, f)]; d[, ek := .GRP, by = .(eid, k)]
cat("rows:", nrow(d), " intensive:", d[!is.na(y), .N], " share common-stock k:", d[, mean(common)], "\n")
write_parquet(d, file.path(W, "main.parquet"))
