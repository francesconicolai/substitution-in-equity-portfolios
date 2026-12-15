# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/03_exhibits/03_build_paper_fig_mv_bins.R
# Purpose: Build publication Figure 2 (paper/figures/fig_mv_bins.pdf and .png)
#          plotting actual excess trades against multivariate mean-variance
#          predicted trades (Ledoit-Wolf shrinkage covariance).
# ==============================================================================
source("code/00_config.R")
source("code/lib/paperfig.R")

suppressMessages({
  library(data.table)
  library(ggplot2)
  library(scales)
})


bins_mv <- as.data.table(readRDS(p_work("slide_bins_mv.rds")))
setorder(bins_mv, bin)
fwrite(bins_mv, "paper/figures/fig_mv_bins_data.csv")

res_mv <- readRDS(p_work("res_04_mv_horse_race.rds"))
lw_slope <- as.numeric(res_mv$me_lw[1, "Estimate"])
lw_lab   <- sprintf("Actual excess trades (slope = %s%.2f)", ifelse(lw_slope < 0, "\u2212", "+"), abs(lw_slope))

xr <- range(bins_mv$x)

theme_set(theme_paper("full"))

# Figure palette (code/lib/paperfig.R): ink blue = actual trades, burnt orange =
# mean-variance benchmark, grey = logit benchmark.
p_mv <- ggplot(bins_mv, aes(x = x, y = y)) +
  fig_refline(y = 0) +
  annotate("segment", x = xr[1], y = xr[1], xend = xr[2], yend = xr[2],
           colour = fig_orange, linewidth = lw(1.3), linetype = "52") +
  geom_errorbar(aes(ymin = y - 1.96 * se, ymax = y + 1.96 * se),
                width = 0, colour = fig_ink, linewidth = lw(0.65), alpha = 0.7) +
  geom_point(size = 1.8, stroke = 0.7, colour = fig_ink, shape = 16) +
  annotate("text", x = 11.5, y = 14.2,
           label = "Mean-variance counterfactual (slope = 1)",
           colour = fig_orange, hjust = 1, size = fs(8)) +
  annotate("text", x = -16.2, y = 4.2,
           label = "Logit counterfactual (slope = 0)",
           colour = fig_ref, hjust = 0, size = fs(8)) +
  annotate("text", x = 16.2, y = -5.2,
           label = lw_lab,
           colour = fig_ink, hjust = 1, size = fs(8), fontface = "bold") +
  scale_x_continuous(
    breaks = seq(-15, 15, by = 5),
    labels = label_number(accuracy = 1)
  ) +
  scale_y_continuous(
    breaks = seq(-15, 15, by = 5),
    labels = label_number(accuracy = 1)
  ) +
  coord_cartesian(xlim = c(-17.2, 17.2), ylim = c(-17.2, 17.2)) +
  labs(
    title = NULL,
    x = "Mean-variance predicted trade, Ledoit-Wolf shrinkage (bp of fund equity)"
  ) +
  y_top("Actual excess trade (bp of fund equity)")

save_fig(p_mv, "paper/figures/fig_mv_bins", target = "full", width = 6.5, height = 3.3)
cat("Saved paper/figures/fig_mv_bins.pdf and .png\n")
