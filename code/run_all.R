# ==============================================================================
# Substitution in Equity Portfolios - Master Replication Script
# Authors: Francesco Nicolai and Simona Risteska
#
# Reproduces all datasets, empirical analyses, summary statistics, publication
# figures, and the compiled manuscript (paper/Substitution_in_Equity_Portfolios.pdf)
# from raw WRDS/CRSP/LSEG/FactSet/CSMAR data.
#
# Usage (from the project root):
#   Rscript code/run_all.R                     # Full replication (data + analysis + exhibits + paper)
#   Rscript code/run_all.R --stage=data        # Stage 1: build panels and intermediate data (24 scripts)
#   Rscript code/run_all.R --stage=analysis    # Stage 2: run all empirical analyses (26 scripts)
#   Rscript code/run_all.R --stage=exhibits    # Stage 3: generate Table 1 + Figures 1-6 (4 scripts)
#   Rscript code/run_all.R --stage=paper       # Stage 4: compile paper/Substitution_in_Equity_Portfolios.pdf
#   Rscript code/run_all.R --skip-existing     # Skip steps whose primary output already exists
#   Rscript code/run_all.R --dry-run           # Print execution plan without running
# ==============================================================================

source("code/00_config.R")

# ---- Parse CLI arguments -----------------------------------------------------
args <- commandArgs(trailingOnly = TRUE)
stage_arg     <- "all"
skip_existing <- "--skip-existing" %in% args
dry_run       <- "--dry-run" %in% args
from_step     <- 1L

for (a in args) {
  if (grepl("^--stage=", a)) stage_arg <- sub("^--stage=", "", a)
  if (grepl("^--from=",  a)) from_step <- as.integer(sub("^--from=", "", a))
}
valid_stages <- c("all", "data", "analysis", "exhibits", "paper")
if (!stage_arg %in% valid_stages) {
  stop("Invalid --stage value: ", stage_arg, ". Choose one of: ", paste(valid_stages, collapse = ", "))
}
run_stages <- if (stage_arg == "all") c("data", "analysis", "exhibits", "paper") else stage_arg

# ---- Pre-flight Environment Check --------------------------------------------
cat("======================================================================\n")
cat("Substitution in Equity Portfolios - Replication Package\n")
cat("Authors:     Francesco Nicolai and Simona Risteska\n")
cat("Target:      paper/Substitution_in_Equity_Portfolios.tex\n")
cat("Started:    ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"), "\n")
cat("R version:  ", R.version.string, "\n")
cat("WORK_DIR:   ", WORK_DIR, "\n")
cat("WRDS_DIR:   ", WRDS_DIR, "\n")
cat("CRSP_MF_DIR:", CRSP_MF_DIR, "\n")
cat("Stages:     ", paste(run_stages, collapse = ", "), "\n")
cat("======================================================================\n\n")

req_pkgs <- c("arrow", "data.table", "DBI", "duckdb", "fixest", "ggplot2", "lubridate", "patchwork", "scales")
missing_pkgs <- req_pkgs[!vapply(req_pkgs, requireNamespace, logical(1L), quietly = TRUE)]
if (length(missing_pkgs)) {
  stop("Missing required R packages: ", paste(missing_pkgs, collapse = ", "))
}
if ("data" %in% run_stages && !dir.exists(WRDS_DIR)) {
  stop("WRDS_DIR does not exist: ", WRDS_DIR, ". Set IIA_WRDS in .Rprofile or environment.")
}

# ---- Define Exact Pipeline Steps ---------------------------------------------
step <- function(stage, script, cli_args = character(0), output = NULL, env = character(0), label = NULL) {
  list(stage = stage, script = script, args = cli_args, output = output, env = env,
       label = if (is.null(label)) basename(script) else label)
}

STEPS <- list(
  # ---- Stage 1: Data construction & sample panels (24 scripts) ---------------
  step("data", "code/01_data/01_events.R",                        output = c(p_work("ev.parquet"), "out/events.csv")),
  step("data", "code/01_data/02_crsp_mf_panel.R",                 output = p_work("pan.parquet")),
  step("data", "code/01_data/03_active_sample.R",                 output = p_work("ps.parquet")),
  step("data", "code/01_data/04_pre_and_entry_panels.R",          output = p_work("pairs_all.parquet")),
  step("data", "code/01_data/05_similarity_main.R",               output = p_work("sim_all.parquet"),
       label = "05_similarity_main.R [main]"),
  step("data", "code/01_data/07_similarity_alt.R",                output = p_work("sim_alt.parquet")),
  step("data", "code/01_data/08_portfolio_covariances.R",         output = p_work("covp.parquet")),
  step("data", "code/01_data/09_peer_benchmarks.R",               output = p_work("bench.parquet")),

  # Other US institutional & mutual fund panels + similarities
  step("data", "code/01_data/10_other_investors_13f.R",           output = p_work("ps13f.parquet")),
  step("data", "code/01_data/05_similarity_main.R",
       cli_args = c("pairs13f.parquet", "sim13f.parquet"),        output = p_work("sim13f.parquet"),
       label = "05_similarity_main.R [13F]"),
  step("data", "code/01_data/11_other_investors_s12.R",           output = p_work("pss12.parquet")),
  step("data", "code/01_data/05_similarity_main.R",
       cli_args = c("pairss12.parquet", "sims12.parquet"),        output = p_work("sims12.parquet"),
       label = "05_similarity_main.R [S12]"),
  step("data", "code/01_data/12_other_investors_13f_ky.R",        output = p_work("ps13f_ky.parquet")),
  step("data", "code/01_data/05_similarity_main.R",
       cli_args = c("pairs13f_ky.parquet", "sim13f_ky.parquet"),  output = p_work("sim13f_ky.parquet"),
       label = "05_similarity_main.R [13F-KY]"),
  step("data", "code/01_data/13_other_investors_s12_dfls.R",      output = p_work("pss12_dfls.parquet")),
  step("data", "code/01_data/05_similarity_main.R",
       cli_args = c("pairss12_dfls.parquet", "sims12_dfls.parquet"), output = p_work("sims12_dfls.parquet"),
       label = "05_similarity_main.R [S12-DFLS]"),

  # Alternative choice-set experiments (IPOs, voluntary exits, S&P 500)
  step("data", "code/01_data/14_ipo_and_voluntary_exit_panels.R", output = p_work("ps_sw.parquet")),
  step("data", "code/01_data/06_similarity_window.R",
       cli_args = c("pairs_ipo.parquet", "sim_ipo.parquet", "ev_ipo.parquet", "1"),
       output = p_work("sim_ipo.parquet"),                        label = "06_similarity_window.R [IPO]"),
  step("data", "code/01_data/06_similarity_window.R",
       cli_args = c("pairs_sw.parquet", "sim_sw.parquet", "ev_sw.parquet", "0"),
       output = p_work("sim_sw.parquet"),                         label = "06_similarity_window.R [Voluntary exit]"),
  step("data", "code/01_data/15_sp500_panel.R",                   output = p_work("ps_sp.parquet")),
  step("data", "code/01_data/06_similarity_window.R",
       cli_args = c("pairs_sp.parquet", "sim_sp.parquet", "ev_sp.parquet", "0"),
       output = p_work("sim_sp.parquet"),                         label = "06_similarity_window.R [S&P 500]"),

  # Factor loadings, DuckDB exports, unified panel, ORIV halves, characteristics, flows, zero-entry
  step("data", "code/01_data/16_factor_betas.R",                  output = p_work("betas.parquet")),
  step("data", "code/01_data/17_export_duckdb_tables.R",          output = p_work("pos.parquet")),
  step("data", "code/01_data/18_base_analysis_panel.R",           output = p_work("main.parquet")),
  step("data", "code/01_data/19_split_window_similarity.R",       output = p_work("sim_half.parquet")),
  step("data", "code/01_data/20_fund_attributes.R",               output = p_work("fattr2.parquet")),
  step("data", "code/01_data/21_stock_characteristics.R",         output = p_work("same_chars.parquet")),
  step("data", "code/01_data/22_complete_portfolio_rho.R",        output = p_work("rho_all.parquet")),
  step("data", "code/01_data/23_merger_adjusted_flows.R",         output = p_work("flows2.parquet")),
  step("data", "code/01_data/24_zero_entry_universe.R",           output = p_work("zero_entry.parquet")),

  # ---- Stage 2: Empirical analyses backing the paper (26 scripts) ------------
  # Note: 14 runs before 03 because 03 reads fe_exposure.parquet produced by 14.
  step("analysis", "code/02_analysis/01_main_sticky_benchmark.R",              output = p_work("res_01_main_sticky_bench.rds")),
  step("analysis", "code/02_analysis/02_lipper_rebalancing_controls.R",        output = p_work("res_02_lipper_rebal.rds")),
  step("analysis", "code/02_analysis/14_factor_exposure_mf_and_13f.R",         output = p_work("res_14_factor_exposure.rds")),
  step("analysis", "code/02_analysis/03_oriv_and_ffn_bias.R",                  output = p_work("res_03_oriv_ffn.rds")),
  step("analysis", "code/02_analysis/04_mv_covariance_horse_race.R",           output = p_work("res_04_mv_horse_race.rds")),
  step("analysis", "code/02_analysis/05_covariance_free_and_extra_checks.R",   output = p_work("res_05_covfree_extra.rds")),
  step("analysis", "code/02_analysis/06_bad_state_similarities.R",             output = p_work("res_06_bad_state_sim.rds")),
  step("analysis", "code/02_analysis/07_fund_stock_fe.R",                      output = p_work("res_07_fund_stock_fe.rds")),
  step("analysis", "code/02_analysis/08_fund_heterogeneity.R",                 output = p_work("res_08_heterogeneity.rds")),
  step("analysis", "code/02_analysis/09_characteristic_nests.R",               output = p_work("res_09_char_nests.rds")),
  step("analysis", "code/02_analysis/10_dollar_diversion.R",                   output = p_work("res_10_dollar_diversion.rds")),
  step("analysis", "code/02_analysis/11_construction_checks.R",                output = p_work("res_11_construction_checks.rds")),
  step("analysis", "code/02_analysis/12_acquirer_purchases.R",                 output = p_work("res_12_acquirer.rds")),
  step("analysis", "code/02_analysis/13_other_events.R",                       output = p_work("res_13_other_events.rds")),
  step("analysis", "code/02_analysis/15_cash_deployment_and_slot_margins.R",   output = p_work("res_15_cash_slot_margins.rds")),
  step("analysis", "code/02_analysis/16_margins_placebo_and_atypical_style.R", output = p_work("res_16_margins_placebo_style.rds")),
  step("analysis", "code/02_analysis/17_us_cross_dataset_and_china.R",         output = p_work("res_17_us_cross_and_china.rds")),
  step("analysis", "code/02_analysis/18_global_factset_mergers.R",             output = p_work("res_18_global_factset.rds")),
  step("analysis", "code/02_analysis/19_global_country_currency_mandates.R",   output = p_work("res_19_global_country_currency.rds")),
  step("analysis", "code/02_analysis/20_holding_count_stability.R",            output = p_work("res_20_slot_stability.rds")),
  step("analysis", "code/02_analysis/21_slot_mechanism_and_stock_mergers.R",   output = p_work("res_21_slot_mech_and_stock.rds")),
  step("analysis", "code/02_analysis/22_graves_lipper_coverage.R",             output = "out/graves_lipper/observable_forecast.csv"),
  step("analysis", "code/02_analysis/23_sole_peer_isolation.R",                output = p_work("res_23_sole_peer_isolation.rds")),
  step("analysis", "code/02_analysis/24_multitarget_clusters.R",               output = p_work("res_24_multitarget_clusters.rds")),
  step("analysis", "code/02_analysis/25_dynamic_horizon_and_survival.R",       output = p_work("res_25_dynamic_survival.rds")),
  step("analysis", "code/02_analysis/26_oos_diversion_horse_race.R",           output = p_work("res_26_oos_horse_race.rds")),

  # ---- Stage 3: Paper exhibits (Table 1 + Figures 1-6; 4 scripts) ------------
  step("exhibits", "code/03_exhibits/01_summary_stats.R",            output = c(p_work("res_summary_stats.rds"), file.path(PAPER_TAB_DIR, "tab_summary_stats.tex"))),
  step("exhibits", "code/03_exhibits/02_build_paper_fig_bins.R",     output = file.path(PAPER_FIG_DIR, "fig_bins.pdf")),
  step("exhibits", "code/03_exhibits/03_build_paper_fig_mv_bins.R",  output = file.path(PAPER_FIG_DIR, "fig_mv_bins.pdf")),
  step("exhibits", "code/03_exhibits/04_build_paper_sec4_figures.R", output = c(file.path(PAPER_FIG_DIR, "fig_cash_deployment.pdf"), file.path(PAPER_FIG_DIR, "fig_margins_placebo.pdf"), file.path(PAPER_FIG_DIR, "fig_atypical_flip.pdf"), file.path(PAPER_FIG_DIR, "fig_slot_stability.pdf")))
)

# ---- Execute Selected R Steps ------------------------------------------------
t_start  <- Sys.time()
selected <- Filter(function(s) s$stage %in% run_stages, STEPS)

for (i in seq_along(selected)) {
  if (i < from_step) next
  st <- selected[[i]]
  if (skip_existing && !is.null(st$output) && all(file.exists(st$output))) {
    cat(sprintf("[%02d/%02d] SKIP  %-46s (exists: %s)\n", i, length(selected), st$label, basename(st$output[1L])))
    next
  }
  if (dry_run) {
    cat(sprintf("[%02d/%02d] PLAN  %s %s\n", i, length(selected), st$script, paste(st$args, collapse = " ")))
    next
  }

  log_slug <- gsub("[^A-Za-z0-9_]+", "_", paste0(st$stage, "_", sub("\\.R$", "", st$label)))
  log_file <- file.path(LOG_DIR, paste0(log_slug, ".log"))
  cat(sprintf("[%02d/%02d] RUN   %-46s ... ", i, length(selected), st$label))
  t0 <- Sys.time()
  status <- system2(RSCRIPT_BIN, args = c(st$script, st$args), env = st$env,
                    stdout = log_file, stderr = log_file)
  dt <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
  if (status != 0L) {
    cat(sprintf("FAILED (exit %d, %.1fs)\n", status, dt))
    cat("--- Last 25 lines of", log_file, "---\n")
    if (file.exists(log_file)) cat(tail(readLines(log_file, warn = FALSE), 25), sep = "\n")
    quit(status = status)
  }
  cat(sprintf("OK (%.1fs)\n", dt))
}

# ---- Stage 4: Compile paper/Substitution_in_Equity_Portfolios.pdf ------------
if ("paper" %in% run_stages) {
  tex_stem <- "Substitution_in_Equity_Portfolios"
  tex_file <- paste0(tex_stem, ".tex")
  if (dry_run) {
    cat(sprintf("[PAPER] PLAN  pdflatex -> bibtex -> pdflatex (x2) on %s in %s/\n", tex_file, PAPER_DIR))
  } else {
    cat(sprintf("\n[PAPER] Compiling %s/%s (pdflatex + bibtex + pdflatex x2) ... ", PAPER_DIR, tex_file))
    t0 <- Sys.time()
    old_wd <- setwd(PAPER_DIR)
    on.exit(setwd(old_wd), add = TRUE)
    s1 <- system2("pdflatex", c("-interaction=nonstopmode", tex_file), stdout = FALSE, stderr = FALSE)
    sb <- system2("bibtex",   tex_stem,                                stdout = FALSE, stderr = FALSE)
    s2 <- system2("pdflatex", c("-interaction=nonstopmode", tex_file), stdout = FALSE, stderr = FALSE)
    s3 <- system2("pdflatex", c("-interaction=nonstopmode", tex_file), stdout = FALSE, stderr = FALSE)
    setwd(old_wd)
    on.exit(NULL)
    dt <- as.numeric(difftime(Sys.time(), t0, units = "secs"))
    if (s1 != 0L || sb != 0L || s2 != 0L || s3 != 0L) {
      cat(sprintf("FAILED (exit %d/%d/%d/%d, %.1fs)\n", s1, sb, s2, s3, dt))
      quit(status = 1L)
    }
    log_lines <- readLines(file.path(PAPER_DIR, paste0(tex_stem, ".log")), warn = FALSE)
    undef <- grep("Warning:.*undefined|Undefined control sequence|Overfull", log_lines, value = TRUE)
    cat(sprintf("OK (%.1fs; warnings/overfull: %d)\n", dt, length(undef)))
    if (length(undef)) cat(head(undef, 10), sep = "\n")
  }
}

tot_sec <- as.numeric(difftime(Sys.time(), t_start, units = "secs"))
cat(sprintf("\nReplication finished cleanly in %.1f seconds (%.1f minutes).\n", tot_sec, tot_sec / 60))
