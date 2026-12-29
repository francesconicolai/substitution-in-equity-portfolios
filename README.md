# Substitution in Equity Portfolios - Replication Package

**Authors:** Francesco Nicolai (BI Norwegian Business School) and Simona Risteska (Warwick Business School)  
**Manuscript:** `paper/Substitution_in_Equity_Portfolios.tex` (`paper/Substitution_in_Equity_Portfolios.pdf`, December 2026)

This repository contains the self-contained replication package for every table (Tables 1--11 and Appendix Tables B.1--E.1), figure (Figures 1--6), and empirical statistic in *Substitution in Equity Portfolios*.

---

## 1. Overview and Instructions to Replicators

All scripts are written in R (using DuckDB and `data.table` over Parquet files for joins, `fixest` for high-dimensional fixed-effect regressions, and `ggplot2` for figures). A single master script (`code/run_all.R`) executes the full pipeline in four modular stages from the project root:

```bash
# Preview the complete execution plan without running anything
Rscript code/run_all.R --dry-run

# Full end-to-end replication (Stages 1 through 4)
Rscript code/run_all.R

# Run individual stages (add --skip-existing to resume after any step)
Rscript code/run_all.R --stage=data        # Stage 1: Build analysis panels (24 scripts)
Rscript code/run_all.R --stage=analysis    # Stage 2: Estimate all regressions & stats (26 scripts)
Rscript code/run_all.R --stage=exhibits    # Stage 3: Build Table 1 and Figures 1-6 (4 scripts)
Rscript code/run_all.R --stage=paper       # Stage 4: Compile paper/Substitution_in_Equity_Portfolios.pdf
```

All paths and compute limits are centralized in `code/00_config.R` and overridden via `.Rprofile` or OS environment variables. No other script contains hardcoded paths.

---

## 2. Data Availability and Provenance Statements

This paper uses proprietary institutional holdings, equity return, and M&A databases accessed via Wharton Research Data Services (WRDS), combined with three public time-series datasets. Because WRDS license agreements prohibit redistribution of raw data, replicators must obtain institutional WRDS access to the tables listed below.

### Proprietary WRDS Datasets (6 Institutional Holdings Panels + Equity/M&A Inputs)

| Dataset (Current Official Name) | Historical / Legacy Name(s) | WRDS Library & Tables |
| --- | --- | --- |
| **CRSP Survivor-Bias-Free US Mutual Fund Database** | CRSP Mutual Funds (incl. post-2019Q3 SEC Form N-PORT era) | `crsp_q_mutualfunds/{holdings, crsp_portno_map, fund_summary2, monthly_tna_ret_nav, fund_names}` |
| **LSEG Mutual Fund Holdings (S12)** | Thomson Reuters S12 / Refinitiv S12 / CDA Spectrum | `tr_mutualfunds/{s12, s12type1}`, `mflinks_all/mflink2` |
| **SEC Form 13F Institutional Holdings (LSEG s34)** | Thomson Reuters 13F / Refinitiv s34 | `tr_13f/{s34, s34type1}` |
| **FactSet Ownership (Global Active Mutual Funds)** | FactSet/LionShares | `factset_own/{own_ent_funds, own_fund_detail_eq, own_sec_prices_eq}`, `factset_common/{sym_sedol, sym_cusip, sym_coverage, sym_entity, sym_sec_entity}` |
| **CSMAR Chinese Mutual Fund Holdings** | CSMAR China Stock Market & Accounting Research | `csmar_funds/fund_portfolio_stock`, `csmar_trade/trd_mnth` |
| **CRSP US Stock, Compustat, SDC M&A, and MSCI ESG** | CRSP, Compustat, LSEG/SDC Platinum, MSCI KLD/ESG | `crsp_a_stock/{msf, dsf, msedelist, msenames, msedist}`, `crsp_a_indexes/dsp500list`, `crsp_a_ccm/ccmxpf_lnkhist`, `comp_na_daily_all/funda`, `comp_snapshot/wrds_csa_pit`, `tr_sdc_ma/wrds_ma_details`, `tr_sdc_ni/wrds_ni_details`, `msci_esg/msci_esg_ratings` |

### Public Data Series (Read via WRDS Mirror)
- **Fama-French monthly factors:** `ff_all/factors_monthly` (Kenneth R. French Data Library, https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/data_library.html).
- **US Treasury and corporate bond yields:** `frb_all/rates_monthly` (Federal Reserve Board H.15 Statistical Release).
- **CBOE Volatility Index (VIX):** `cboe_all/cboe` (CBOE Global Markets).

### Derived Outputs Included in `out/`
- `out/summary_stats_panelA_datasets.csv` and `out/summary_stats_panelB_variables.csv`: Aggregate Table 1 summary statistics produced by `code/03_exhibits/01_summary_stats.R`.
- `out/graves_lipper/`: Aggregate out-of-sample consideration-set coverage tables produced by `code/02_analysis/22_graves_lipper_coverage.R`.
- Note: `out/events.csv` (the 2,054 matched CRSP/SDC common-stock acquisition events) is omitted from the public archive to comply with WRDS/CRSP/LSEG licensing and is regenerated automatically by `code/01_data/01_events.R`.

---

## 3. Computational Requirements

### Reference Computing Environment

| Component | Specification |
| --- | --- |
| Operating system | Microsoft Windows 11 Enterprise (`10.0.26200`) |
| CPU | 13th Gen Intel Core i9-13900H (14 cores, 20 logical threads) |
| Memory | 96 GB RAM (configurable down to 32 GB via `IIA_DUCKDB_MEM`) |
| Disk space | ~45 GB in `IIA_WORK` for intermediate DuckDB/Parquet files |
| R runtime | R 4.5.3 (`2026-03-11 ucrt`) |
| R packages | `arrow` (26.0.1), `data.table` (1.18.2.1), `DBI` (1.3.0), `duckdb` (1.5.4.2), `fixest` (0.14.0), `ggplot2` (4.0.2), `lubridate` (1.9.5), `patchwork` (1.3.2), `scales` (1.4.0) |
| LaTeX | MiKTeX 24.1 (`pdflatex` + `bibtex`) |

To install all required R packages:

```r
install.packages(c(
  "arrow", "data.table", "DBI", "duckdb", "fixest",
  "ggplot2", "lubridate", "patchwork", "scales"
))
```

### Path & Resource Configuration (`code/00_config.R`)

| Environment Variable | Default | Purpose |
| --- | --- | --- |
| `IIA_WRDS` | `./wrds` | Root directory of local WRDS Parquet mirror |
| `IIA_CRSP_MF` | `./wrds/crsp_q_mutualfunds` | CRSP Mutual Fund Parquet directory |
| `IIA_WORK` | `./work` | Intermediate DuckDB, Parquet, and `.rds` files |
| `IIA_THREADS` | `8` | `fixest` and `data.table` thread count |
| `IIA_DUCKDB_THREADS` | `12` | DuckDB worker threads |
| `IIA_DUCKDB_MEM` | `60GB` | DuckDB memory limit |
| `IIA_DUCKDB_MAX_TEMP` | `60GiB` | DuckDB temp spill cap in `IIA_WORK/tmp` |

Approximate runtime on the reference machine: Stage 1 (`data`) ~45--60 min; Stage 2 (`analysis`) ~35--45 min; Stage 3 (`exhibits`) ~2 min; Stage 4 (`paper`) ~15 sec.

---

## 4. Complete Exhibit-to-Script Mapping

### Main Paper Tables and Figures

| Exhibit | Title | Producing Script(s) |
| --- | --- | --- |
| **Table 1** | Summary statistics | `code/03_exhibits/01_summary_stats.R` |
| **Figure 1** | Continuing-holdings share changes across correlation bins | `code/03_exhibits/02_build_paper_fig_bins.R` |
| **Table 2** | Baseline continuing-holdings regressions | `code/02_analysis/01_main_sticky_benchmark.R` |
| **Figure 2** | Actual excess trades vs. multivariate mean-variance predicted trades | `code/02_analysis/04_mv_covariance_horse_race.R` -> `code/03_exhibits/03_build_paper_fig_mv_bins.R` |
| **Table 3** | Variance-tilted logit estimate and implied elasticity bias | `code/02_analysis/02_lipper_rebalancing_controls.R`, `03_oriv_and_ffn_bias.R` |
| **Table 4** | Covariance-free test of proportional position scaling | `code/02_analysis/05_covariance_free_and_extra_checks.R` |
| **Table 5** | Expected-utility bad-state overlap and ICAPM hedging tests | `code/02_analysis/06_bad_state_similarities.R` |
| **Table 6** | Portfolio inertia, actively traded positions, and high-turnover funds | `code/02_analysis/01_main_sticky_benchmark.R` |
| **Figure 3** | Deployment of takeover cash vs. investor inflows | `code/02_analysis/15_cash_deployment_and_slot_margins.R` -> `code/03_exhibits/04_build_paper_sec4_figures.R` |
| **Figure 4** | Apparent factor restoration and non-risk placebo tests | `code/02_analysis/16_margins_placebo_and_atypical_style.R` -> `code/03_exhibits/04_build_paper_sec4_figures.R` |
| **Figure 5** | Separating factor hedging from style mandates on atypical targets | `code/02_analysis/16_margins_placebo_and_atypical_style.R` -> `code/03_exhibits/04_build_paper_sec4_figures.R` |
| **Figure 6** | Holding-count stability under name churn and new-position sizing | `code/02_analysis/20_holding_count_stability.R`, `15_cash_deployment_and_slot_margins.R` -> `code/03_exhibits/04_build_paper_sec4_figures.R` |
| **Table 7** | Holding-count stability (Panel A), takeover refill, sizing, and selection (Panel B) | `code/02_analysis/20_holding_count_stability.R` (Panel A); `code/02_analysis/15_cash_deployment_and_slot_margins.R` (Panel B) |
| **Table 8** | Replication across US institutional holdings datasets | `code/02_analysis/17_us_cross_dataset_and_china.R` |
| **Table 9** | International equity markets and Chinese A-share delistings | `code/02_analysis/18_global_factset_mergers.R` (Panel A); `code/02_analysis/17_us_cross_dataset_and_china.R` (Panel B) |
| **Table 10** | Holding-count stability across US and international institutional datasets | `code/02_analysis/20_holding_count_stability.R` |
| **Table 11** | Country and currency IIA on continuing holdings vs. mandate segmentation | `code/02_analysis/19_global_country_currency_mandates.R` |

### Appendix Tables

| Exhibit | Title | Producing Script(s) |
| --- | --- | --- |
| **Table B.1** | Tighter fixed effects, fund-level heterogeneity, and multi-target clusters | `code/02_analysis/01_main_sticky_benchmark.R`, `02_lipper_rebalancing_controls.R`, `07_fund_stock_fe.R`, `08_fund_heterogeneity.R`, `24_multitarget_clusters.R` |
| **Table B.2** | Complete-portfolio dollar diversion ratios | `code/02_analysis/10_dollar_diversion.R` |
| **Table B.3** | Joint characteristic and industry nests on continuing shares and exits | `code/02_analysis/09_characteristic_nests.R` |
| **Table B.4** | Rebalancing controls, pre-announcement placebos, and split-sample IV (ORIV) | `code/02_analysis/02_lipper_rebalancing_controls.R`, `03_oriv_and_ffn_bias.R` |
| **Table B.5** | Definitions and rank correlations of bad-state and macro similarity measures | `code/02_analysis/05_covariance_free_and_extra_checks.R`, `06_bad_state_similarities.R` |
| **Table B.6** | Out-of-sample continuing-share prediction horse race | `code/02_analysis/26_oos_diversion_horse_race.R` |
| **Table C.1** | Alternative substitute definitions, publicly listed acquirers, and local peer isolation | `code/02_analysis/05_covariance_free_and_extra_checks.R`, `12_acquirer_purchases.R`, `23_sole_peer_isolation.R` |
| **Table C.2** | Peer-benchmark weights and active target exposure | `code/02_analysis/01_main_sticky_benchmark.R` |
| **Table C.3** | Continuing-holdings substitution around IPOs, voluntary exits, and S&P 500 additions | `code/02_analysis/13_other_events.R` |
| **Table D.1** | Portfolio-level factor and target-payoff regressions in mutual funds and Form 13F | `code/02_analysis/14_factor_exposure_mf_and_13f.R` |
| **Table D.2** | Form 13F factor and target-payoff regressions by Thomson institution type | `code/02_analysis/14_factor_exposure_mf_and_13f.R` |
| **Table D.3** | Pre-announcement style horse race and drift-controlled atypical-target estimates | `code/02_analysis/16_margins_placebo_and_atypical_style.R` |
| **Table D.4** | Slot-capacity checks and cash-free stock-for-stock merger validation | `code/02_analysis/21_slot_mechanism_and_stock_mergers.R` |
| **Table D.5** | Out-of-sample pre-announcement consideration-set coverage | `code/02_analysis/22_graves_lipper_coverage.R` |
| **Table D.6** | Multi-quarter dynamics and post-entry survival of takeover new buys | `code/02_analysis/25_dynamic_horizon_and_survival.R` |
| **Table E.1** | Sample-construction perturbations and independent 13F and S12 rebuilds | `code/02_analysis/11_construction_checks.R` |

---

## 5. Directory Layout

```text
substitution-in-equity-portfolios/
|-- README.md                              # Replication guide (this file)
|-- .Rprofile                              # Local environment overrides (IIA_WRDS, IIA_WORK)
|-- paper/
|   |-- Substitution_in_Equity_Portfolios.tex  # Main manuscript + Appendices A-E
|   |-- Substitution_in_Equity_Portfolios.pdf  # Compiled manuscript (55 pages)
|   |-- refs.bib                           # Bibliography (72 cited entries)
|   |-- chadstyle.sty, aernobold.bst       # LaTeX style and bibliography files
|   |-- figures/                           # Figures 1-6 (generated by Stage 3)
|   `-- tables/                            # Table 1 LaTeX output (generated by Stage 3)
|-- out/                                   # Non-confidential summary CSVs
|-- logs/                                  # Execution logs written by code/run_all.R
`-- code/
    |-- 00_config.R                        # Central paths, DuckDB helper, wins(), q_cut()
    |-- run_all.R                          # Master runner (--stage=data|analysis|exhibits|paper|all)
    |-- lib/
    |   |-- bb.R                           # Deal-level Bayesian bootstrap (OLS and IV)
    |   |-- build_event_panel.R            # Shared builder for IPO, voluntary exit, S&P 500 panels
    |   `-- paperfig.R                     # Publication figure theme (Okabe-Ito palette)
    |-- 01_data/                           # Stage 1: 24 data-construction scripts (01-24)
    |-- 02_analysis/                       # Stage 2: 26 empirical analysis scripts (01-26)
    `-- 03_exhibits/                       # Stage 3: 4 exhibit-generation scripts (01-04)
```
