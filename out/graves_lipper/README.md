# Predicting new positions after all-cash mergers

| Funds evaluated using their own pre-announcement holdings | Graves | Lipper peers |
|---|---:|---:|
| Eligible post-close purchases covered | 87.9% | 76.8% |
| Mean full set, stocks | 1,932 | 1,987 |
| Mean unheld candidates, stocks | 1,380 | 1,529 |
| Mean coverage across fund-deals with purchases | 79.5% | 83.7% |
| Expected coverage at equal unheld counts within each fund-deal | 62.8% | 68.4% |

The 82,378 fund-deals represent 5,147 funds and 1,783 mergers. There are 1,782,126 eligible fund-deal-stock initiations out of 2,452,074 observed. The median purchase window is 61 days. The purchase-weighted coverage advantage for Graves is 11.1 percentage points (95% interval 6.7 to 15.6, clustered by fund and merger). The average unheld universe contains 2,974 stocks.

At the same candidate count within each fund-deal, Lipper covers 5.6 percentage points more purchases (95% interval 4.1 to 7.0). The common budget averages 1,101 stocks. Graves has the larger set in 47.0% of windows, which account for 68.1% of purchases. That concentration explains how its average set is smaller while its purchase-weighted coverage is higher. For the 63,392 distinct fund/report windows, counting a shared window once across deals, coverage is 85.6% for Graves and 81.2% for Lipper.

On all listed common stocks at forecast formation, including those missing industry or book data, coverage is 80.0% for Graves and 74.4% for Lipper. In the longer window spanning announcement and close, coverage on the complete-data universe is 89.1% and 78.4%, respectively.

## Forecast using only holdings the vendor had received

A usable previously disclosed portfolio exists for 80,995 fund-deals, covering 5,083 funds, 1,782 mergers and 1,742,465 eligible initiations. The median age of the latest available portfolio is 89 days. Graves covers 87.1% of entries and Lipper covers 76.8%. The paired difference is 10.3 percentage points (95% interval 5.7 to 14.8, clustered by fund and merger). On the same observations, letting Graves use the manager's actual holdings raises coverage to 88.2%.

Graves admits 1,395 unheld names on average and Lipper admits 1,529. With both lists randomly trimmed to the same per-window count, coverage is 61.8% for Graves and 68.4% for Lipper, at an average of 1,106 names each. Equal-weighting fund-deals with purchases gives 78.9% and 83.7%, respectively. The two independent public-portfolio calculations agree on all 7,292 fund-deals for which the vendor had already received the entire contemporaneous portfolio. [Observable forecast results](observable_forecast.csv)

## Graves's rigid-manager rule

Among 41,341 fund-deals with thirteen consecutive quarterly comparisons, 37,761 are demonstrably dynamic, 3,362 are rigid under the mean-overlap criterion, and 218 need the additional weight test. Allowing those 218 to be either rigid or dynamic gives Graves purchase coverage of 77.9% to 78.0%, against 75.5% for Lipper. Mean unheld set sizes are 1,259 to 1,267 and 1,462, respectively. Applying the dynamic formula to every active fund therefore overstates how well Graves's full mandate procedure performs for funds with stable holdings. [Mandate bounds](literal_mandate_bounds.csv)

## What the test measures

The sample consists of active domestic-equity mutual funds that held the acquisition target before announcement. The forecast date is the last project holdings report before announcement. The analysis excludes same-day announcements and uses month-end forecast dates from 2006 through 2024. Both rules face the same set of stocks in each comparison.

A post-close initiation is a position absent from both the forecast portfolio and the first report strictly after the later of legal completion and CRSP delisting, then present at the next report. Each pair of adjacent post-close reports is at most 190 days apart. Holdings do not reveal round trips between reports or which trades used the merger proceeds. The separate `through_close` results run from the forecast date to the first post-close report, so some initiations can precede completion.

## Building the two sets

- **Graves.** Take the fund's holdings observed in the current and previous twelve calendar quarters, then add stocks in each four-digit NAICS industry represented by at least two distinct recent holdings. Retain stocks within the range of the fund's current log market and log book equity, widening each end by 5% of that variable's log range. The observer version uses only holdings received by the data vendor by the forecast date and the latest such portfolio with at least 20 observed names. It values that portfolio at the forecast date. The manager version uses the fund's own positions as of the forecast date (Graves, 2026, Definition 3).
- **Lipper.** Collect stocks held by other active funds in the same historical Lipper class during the preceding twelve completed quarters. Each contributing quarter-end report must contain 20 to 200 distinct positions visible by the forecast date. Each candidate requires a holding by another fund. Each forecast requires at least ten other peers. A peer's class and active status come from the latest dated fund summary at its report, with a six-month maximum age.
- **Stock universe.** The main comparison uses listed US common shares on NYSE, AMEX, or Nasdaq, with observed market equity, four-digit industry and positive US-dollar book equity. The latest annual book equity must be no more than 18 months old and come from the Compustat snapshot valid at the forecast date. The broader `all_listed` comparison also scores stocks with missing industry or book data.
- **Set size and coverage.** Full size includes existing positions. Unheld size counts candidates outside the fund's actual forecast-date portfolio. Purchase-weighted coverage counts each eligible new stock once per fund-deal. Equal-window coverage gives each fund-deal with at least one eligible entry one vote. Equal-size coverage randomly thins each list to the smaller unheld count in that fund-deal and uses exact expected hits. Zero-purchase windows still count toward mean set size.
- **Mandates.** Graves assigns rigid managers only their existing holdings. The broad manager and observer comparisons apply his dynamic rule to the project's active funds. The mandate check uses thirteen consecutive quarterly holding-set overlaps. It classifies funds that meet the first rigid criterion and those that fail both rigid criteria, and bounds the remaining cases under either outcome of the portfolio-weight test.

## Replication

From the project root, run `Rscript code/02_analysis/22_graves_lipper_coverage.R` (which executes the four scripts in `code/02_analysis/graves_lipper/` in order). They use `code/00_config.R`, `data.table`, DuckDB, and the local CRSP, historical Lipper, Compustat point-in-time (`comp_snapshot/wrds_csa_pit`), and SDC extracts. Large intermediate tables and fund-deal forecasts go into `IIA_WORK`. The set-size script also verifies the stock universe, both set sizes, and all purchase hit counts directly against individual dated peer positions for three fund-deals.
