# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/01_data/22_complete_portfolio_rho.R
# Purpose: Compute 60-month return correlations with the target for every position in pos.parquet.
# ==============================================================================
source("code/00_config.R")

suppressMessages({library(duckdb); library(data.table); library(arrow)})

con <- db_connect()
db_exec(con, sprintf(
  "COPY (SELECT DISTINCT eid, k FROM read_parquet('%s')) TO '%s' (FORMAT parquet)",
  p_work("pos.parquet"), p_work("pairs_rhoall.parquet")
))
n_pairs <- db_query(con, sprintf("SELECT count(*) n FROM read_parquet('%s')", p_work("pairs_rhoall.parquet")))$n
dbDisconnect(con, shutdown = TRUE)
cat("Complete-portfolio deal-stock pairs:", n_pairs, "\n")

status <- system2(RSCRIPT_BIN, c("code/01_data/05_similarity_main.R", "pairs_rhoall.parquet", "rho_all.parquet"))
if (status != 0L) stop("05_similarity_main.R failed for rho_all.parquet (exit ", status, ")")
