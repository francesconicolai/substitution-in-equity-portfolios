# ==============================================================================
# Substitution in Equity Portfolios - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/03_exhibits/02_build_paper_fig_bins.R
# Purpose: Build single-panel publication Figure 1 (paper/figures/fig_bins.pdf
#          and.png) with smooth red mean-variance counterfactual curve.
# ==============================================================================
source("code/00_config.R")
source("code/lib/paperfig.R")

suppressMessages({
  library(arrow)
  library(data.table)
  library(ggplot2)
  library(scales)
})


## 1. Compute 20-bin demeaned log share changes (holders w_j >= 1% vs non-holders)
##    and three-factor mean-variance counterfactual curve from main.parquet
d <- setDT(read_parquet(p_work("main.parquet"),
                        col_select = c("eid", "f", "k", "wj", "wk0", "y", "rho")))[!is.na(y) & !is.na(rho)]
d[, y_dm := 100 * (y - mean(y)), by = .(eid, f)]
q_brks <- quantile(d$rho, probs = seq(0, 1, length.out = 21), na.rm = TRUE)
d[, bin := cut(rho, breaks = q_brks, include.lowest = TRUE, labels = FALSE)]

d_sub <- d[wj >= 0.01 | wj == 0]
d_sub[, grp := fifelse(wj >= 0.01, "Holders (w_j >= 1%)", "Non-holders")]
ev_bin <- d_sub[, .(x = mean(rho), y = mean(y_dm)), by = .(grp, bin, eid)]
b <- ev_bin[, .(x = mean(x), y = mean(y), se = sd(y) / sqrt(.N), nev = .N), by = .(grp, bin)]
fwrite(b, "paper/figures/fig_bins_data.csv")

## Three-factor MV counterfactual (exact Woodbury inverse) for holders w_j >= 1%
dh <- d[wj >= 0.01 & !is.na(wk0) & wk0 > 0, .(eid, f, k, wj, wk0, rho, bin)]
top10_bench <- dh[, .(wj = wj[1], top_sh = sum(wk0[bin >= 19]) / sum(wk0)), by = .(eid, f)][top_sh > 0]
cat(sprintf("Figure 1 top-decile (bins 19-20, w_j>=1%%): mean w_j=%.2f%%, mean weight share=%.1f%%, implied full-diversion shift=+%.1f%%\n",
            100 * mean(top10_bench$wj), 100 * mean(top10_bench$top_sh),
            100 * mean(top10_bench$wj) / mean(top10_bench$top_sh)))
rm(d, d_sub, ev_bin, top10_bench); gc()
fe_mv <- setDT(read_parquet(p_work("fe_exposure.parquet"),
                            col_select = c("eid", "f", "m_end", "P11", "P12", "P13", "P22", "P23", "P33",
                                           "qj1", "qj2", "qj3", "bmj", "bsj", "bhj")))
om <- setDT(read_parquet(p_work("omega.parquet")))
fe_mv <- merge(fe_mv, om, by = "m_end")
fe_mv[, c("a1", "a2", "a3") := {
  a1 <- a2 <- a3 <- numeric(.N)
  for (i in seq_len(.N)) {
    Om <- matrix(c(o11[i], o12[i], o13[i], o12[i], o22[i], o23[i], o13[i], o23[i], o33[i]), 3, 3)
    Pm <- matrix(c(P11[i], P12[i], P13[i], P12[i], P22[i], P23[i], P13[i], P23[i], P33[i]), 3, 3)
    qq <- c(qj1[i], qj2[i], qj3[i])
    sol <- tryCatch(drop(solve(solve(Om) + Pm, qq)), error = function(e) rep(NA_real_, 3))
    a1[i] <- sol[1]; a2[i] <- sol[2]; a3[i] <- sol[3]
  }
  list(a1, a2, a3)
}]
fe_mv[, `:=`(
  gj1 = o11 * bmj + o12 * bsj + o13 * bhj,
  gj2 = o12 * bmj + o22 * bsj + o23 * bhj,
  gj3 = o13 * bmj + o23 * bsj + o33 * bhj
)]
bt <- setDT(read_parquet(p_work("betas.parquet")))[, .(m_end, k = permno, bm = wins(bm), bs = wins(bs), bh = wins(bh), s2 = wins(s2))]
dh <- merge(dh, fe_mv[!is.na(a1), .(eid, f, m_end, gj1, gj2, gj3, a1, a2, a3)], by = c("eid", "f"))
dh <- merge(dh, bt, by = c("m_end", "k"))
dh <- dh[s2 > 0]
dh[, dw_mv := wj * (bm * (gj1 - a1) + bs * (gj2 - a2) + bh * (gj3 - a3)) / s2]
cat(sprintf("Figure 1 MV floor (ratio < 0.25) binds on %.2f%% of %d holder positions\n",
            100 * mean(1 + dh$dw_mv / dh$wk0 < 0.25), nrow(dh)))
dh[, y_mv_raw := 100 * log(pmax(1 + dw_mv / wk0, 0.25))]
dh[, y_mv_dm := y_mv_raw - mean(y_mv_raw), by = .(eid, f)]
mv_ev <- dh[, .(x = mean(rho), y_mv = mean(y_mv_dm)), by = .(bin, eid)]
mv_curve <- mv_ev[, .(x = mean(x), y_mv = mean(y_mv)), by = bin][order(bin)]
fwrite(mv_curve, "paper/figures/fig_bins_mv_curve.csv")
rm(dh, fe_mv, bt, om, mv_ev); gc()

b[, grp := factor(grp, levels = c("Holders (w_j >= 1%)", "Non-holders"))]
setorder(b, bin, grp)

mv_curve <- merge(mv_curve[, .(bin, y_mv)],
                  b[grp == "Holders (w_j >= 1%)", .(bin, x, nev)], by = "bin")[order(bin)]

# Smooth conditional expectation E[y_mv | rho] across all 20 bins
fit_mv <- loess(y_mv ~ x, data = mv_curve, weights = nev, span = 0.75, degree = 2)
x_grid <- seq(min(mv_curve$x), max(mv_curve$x), length.out = 200)
mv_smooth <- data.table(x = x_grid, y_mv = as.numeric(predict(fit_mv, newdata = data.frame(x = x_grid))))

# Slight horizontal offset so holder and non-holder error bars never collide
b[, x_plot := x + fifelse(grp == "Holders (w_j >= 1%)", 0.0045, -0.0045)]

theme_set(theme_paper("full"))

# Figure palette (code/lib/paperfig.R): ink blue = holders, slate = non-holders,
# burnt orange = mean-variance benchmark, grey = zero reference.
p <- ggplot(b, aes(x = x_plot, y = y, colour = grp, shape = grp)) +
  fig_refline(y = 0) +
  geom_line(data = mv_smooth, aes(x = x, y = y_mv),
            colour = fig_orange, linewidth = lw(1.3),
            linetype = "52", inherit.aes = FALSE) +
  annotate("text", x = 0.02, y = -2.75, hjust = 0, vjust = 1,
           size = fs(8), colour = fig_orange,
           label = "Mean-variance counterfactual") +
  geom_errorbar(aes(ymin = y - 1.96 * se, ymax = y + 1.96 * se),
                width = 0, linewidth = lw(0.65), alpha = 0.7) +
  geom_point(size = 1.8, stroke = 0.7) +
  scale_colour_manual(
    values = c(fig_ink, fig_ref),
    labels = c(expression("Holders (" * w[j] >= "1%)"), "Non-holders")
  ) +
  scale_shape_manual(
    values = c(16, 1),
    labels = c(expression("Holders (" * w[j] >= "1%)"), "Non-holders")
  ) +
  scale_x_continuous(breaks = seq(-0.2, 0.5, by = 0.1),
                     labels = label_number(accuracy = 0.1)) +
  scale_y_continuous(breaks = seq(-4, 4, by = 1),
                     labels = lab_percent(0)) +
  coord_cartesian(xlim = c(-0.20, 0.58), ylim = c(-3.8, 4.0)) +
  labs(title = NULL,
       x = "60-month pre-announcement return correlation with acquired stock") +
  y_top("Demeaned log share change") +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.22, 0.99),
    legend.justification = c(0, 1),
    legend.text = element_text(size = 7.5)
  )

save_fig(p, "paper/figures/fig_bins", target = "full", width = 6.5, height = 3.5)
cat("Saved clean unshaded paper/figures/fig_bins.pdf and .png\n")
