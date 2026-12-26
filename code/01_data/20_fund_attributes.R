# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/20_fund_attributes.R
# Purpose: Classify fund styles (diversified, sector, alternative, quant) and compute true t0 portfolio HHI.
# ==============================================================================
source("code/00_config.R")

## Fund attributes for heterogeneity and sample-definition checks.
## Per CRSP portfolio: modal CRSP objective code and Lipper class over share classes and dates, a fund name,
## a class grouping (diversified, sector, alternative/mixed), and a name-based quantitative flag.
## Per fund-deal: number of positions and Herfindahl index of t0 stock weights (from pos.parquet).
suppressMessages({library(duckdb); library(data.table); library(arrow)})
W <- WORK_DIR
con <- db_connect()
fa <- setDT(dbGetQuery(con, sql_path("
  WITH s AS (SELECT m.crsp_portno f, s.caldt, s.crsp_fundno, s.crsp_obj_cd obj, s.lipper_class lip, s.fund_name nm
             FROM read_parquet('{MF:fund_summary2}') s
             JOIN read_parquet('{MF:crsp_portno_map}') m
               ON m.crsp_fundno = s.crsp_fundno AND s.caldt BETWEEN m.begdt AND coalesce(m.enddt, DATE '2100-01-01'))
  SELECT f,
         mode(obj ORDER BY caldt DESC, crsp_fundno, obj) obj,
         mode(lip ORDER BY caldt DESC, crsp_fundno, lip) lip,
         mode(nm  ORDER BY caldt DESC, crsp_fundno, nm)  nm
  FROM s GROUP BY f")))
div <- c("LCCE", "LCGE", "LCVE", "MLCE", "MLGE", "MLVE", "MCCE", "MCGE", "MCVE", "SCCE", "SCGE", "SCVE", "EIEI", "SESE")
fa[, grp := fifelse(lip %in% div | (is.na(lip) & grepl("^ED(C|Y)", obj)), "diversified",
             fifelse(grepl("^EDS", obj) | lip %in% c("TK", "RE", "H", "NR", "FS", "UT", "ID", "TL", "BM", "CG", "S", "GLD"), "sector",
                     "alternative"))]
fa[, quant := as.integer(grepl("quant|systematic|factor|enhanced|disciplined|multi-factor|smart beta|momentum|low volatility|tax-managed|structured|intrinsic value index",
                               tolower(nm)))]
print(fa[, .N, by = grp]); cat("quant-named portfolios:", fa[, sum(quant)], "\n")
write_parquet(fa, file.path(W, "fattr2.parquet"))
## true t0 HHI across all stock positions held at r0 (including target j and any stocks delisting before t1)
conc <- setDT(dbGetQuery(con, sql_path(sprintf("
  WITH a AS (SELECT eid, f, r0 FROM read_parquet('%s')),
       p AS (SELECT a.eid, a.f, h.mv, sum(h.mv) OVER (PARTITION BY a.eid, a.f) tot
             FROM a JOIN read_parquet('%s') h ON h.f = a.f AND h.r = a.r0 WHERE h.mv > 0)
  SELECT eid, f, count(*) npos, sum(pow(mv / tot, 2)) hhi FROM p GROUP BY 1,2",
  file.path(W, "t_fea.parquet"), file.path(W, "t_h.parquet")))))
write_parquet(conc, file.path(W, "fconc.parquet")); print(summary(conc))
dbDisconnect(con, shutdown = TRUE)
