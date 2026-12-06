# Out-of-Sample Consideration-Set Coverage After All-Cash Mergers

This folder stores aggregate outputs comparing Graves (2026, Definition 3) and Lipper-peer consideration sets on post-close stock initiations by active domestic-equity mutual funds (Appendix Table D.5).

## 1. Main Results

| Metric | Manager Holdings: Graves | Manager Holdings: Lipper | Vendor-Received: Graves | Vendor-Received: Lipper |
| --- | ---: | ---: | ---: | ---: |
| Eligible post-close purchases covered | 87.9% | 76.8% | 87.1% | 76.8% |
| Mean full set (stocks) | 1,932 | 1,987 | - | - |
| Mean unheld candidates (stocks) | 1,380 | 1,529 | 1,395 | 1,529 |
| Equal-window coverage (fund-deals with purchases) | 79.5% | 83.7% | 78.9% | 83.7% |
| Equal-size expected coverage (common per-window budget) | 62.8% | 68.4% | 61.8% | 68.4% |

**Manager-holdings sample (own pre-announcement holdings):** 82,378 fund-deals (5,147 funds, 1,783 mergers) with 1,782,126 eligible initiations out of 2,452,074 observed; median purchase window is 61 days; average unheld universe is 2,974 stocks.
- Graves leads in purchase-weighted coverage by 11.1 percentage points (95% CI 6.7 to 15.6, clustered by fund and merger), because Graves has the larger set in 47.0% of windows that account for 68.1% of purchases.
- At equal per-window candidate counts (common budget averaging 1,101 stocks), Lipper leads by 5.6 percentage points (95% CI 4.1 to 7.0).
- Counting each of the 63,392 distinct fund/report windows once across deals gives 85.6% (Graves) vs. 81.2% (Lipper).
- On all listed common stocks including those missing industry or book data (`all_listed`), coverage is 80.0% vs. 74.4%. Over the longer announcement-to-close window (`through_close`) on complete-data stocks, coverage is 89.1% vs. 78.4%.

**Vendor-received sample ([observable_forecast.csv](observable_forecast.csv)):** 80,995 fund-deals (5,083 funds, 1,782 mergers, 1,742,465 eligible initiations) with a usable previously disclosed portfolio; median portfolio age is 89 days.
- Graves leads by 10.3 percentage points (95% CI 5.7 to 14.8, clustered by fund and merger). Using actual manager holdings on these same 80,995 fund-deals raises Graves coverage to 88.2%.
- Equal-size thinning uses a common budget averaging 1,106 names. The two independent public-portfolio calculations agree on all 7,292 fund-deals where the vendor had already received the contemporaneous portfolio.

**Rigid-manager mandate rule ([literal_mandate_bounds.csv](literal_mandate_bounds.csv)):** Graves assigns rigid managers only their existing holdings, whereas the main comparisons apply his dynamic rule to all active funds. Across 41,341 fund-deals with 13 consecutive quarterly holding-set overlaps, 37,761 are dynamic, 3,362 are rigid under the mean-overlap criterion, and 218 require the additional portfolio-weight test. Bounding those 218 as rigid or dynamic puts Graves purchase coverage at 77.9%-78.0% (mean unheld set 1,259-1,267) vs. 75.5% for Lipper (mean unheld set 1,462), showing that applying the dynamic rule to every active fund overstates the full mandate procedure for stable funds.

## 2. Test Design and Set Construction

- **Sample and timing:** Active domestic-equity mutual funds holding the target before announcement, evaluated on month-end forecast dates (last project holdings report before announcement, excluding same-day announcements) from 2006 through 2024. Both rules face the same stock universe in every comparison.
- **Initiations:** A post-close initiation is absent from both the forecast portfolio and the first report strictly after the later of legal completion and CRSP delisting, then present at the next report (adjacent post-close reports at most 190 days apart). Holdings cannot detect intra-report round trips or trace which trades used merger cash. `through_close` runs from the forecast date to the first post-close report, so some initiations may precede completion.
- **Graves set (Graves, 2026, Definition 3):** Holdings from the current and prior 12 calendar quarters plus stocks in any 4-digit NAICS industry with at least 2 distinct recent holdings, restricted to the fund's current log market equity and log book equity ranges widened by 5% of each log range at both ends. The manager version uses actual forecast-date positions; the observer version uses only vendor-received holdings as of the forecast date and the latest such portfolio with at least 20 observed names, valued at the forecast date.
- **Lipper set:** Stocks held by other active funds in the same historical Lipper class over the prior 12 completed quarters, using quarter-end reports with 20-200 distinct positions visible by the forecast date. Each candidate must be held by another fund, each forecast requires at least 10 other peers, and peer class and active status come from the latest dated fund summary at its report (maximum age 6 months).
- **Stock universe:** Main tests use NYSE, AMEX, and Nasdaq US common shares with observed market equity, 4-digit NAICS, and positive USD annual book equity at most 18 months old from the forecast-date Compustat snapshot (`comp_snapshot/wrds_csa_pit`). `all_listed` retains stocks missing industry or book data.
- **Metrics:** Full size includes existing holdings; unheld size excludes actual forecast-date holdings. Purchase-weighted coverage counts each eligible new stock once per fund-deal; equal-window coverage weights each fund-deal with at least one eligible entry equally; equal-size coverage randomly thins both lists to the smaller unheld count in that fund-deal using exact expected hits. Zero-purchase windows count toward mean set sizes.

## 3. Replication

From the package root, run `Rscript code/02_analysis/22_graves_lipper_coverage.R`, which executes the four scripts in `code/02_analysis/graves_lipper/` in order using `code/00_config.R`, `data.table`, DuckDB, and local CRSP, historical Lipper, Compustat point-in-time (`comp_snapshot/wrds_csa_pit`), and SDC extracts. Large intermediates and fund-deal forecasts are written to `IIA_WORK`. The set-size script also verifies the stock universe, both set sizes, and all purchase hit counts against individual dated peer positions for three fund-deals.
