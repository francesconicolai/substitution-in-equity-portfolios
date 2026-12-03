# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Author: Francesco Nicolai
# Script: code/03_exhibits/04_build_paper_sec4_figures.R
# Purpose: Build publication Figures 3, 4, and 5 for Section 4 (Extensive Margin)
#          in paper/figures/ using code/lib/paperfig.R house style:
#            - fig_cash_deployment.pdf/.png (Figure 3)
#            - fig_margins_placebo.pdf/.png (Figure 4, two-panel merged 4.2+4.3)
#            - fig_atypical_flip.pdf/.png   (Figure 5)
# ==============================================================================
source("code/00_config.R")
source("code/lib/paperfig.R")

suppressMessages({
  library(data.table)
  library(ggplot2)
  library(patchwork)
  library(scales)
})

col_blue <- unname(paper_palette["blue"])  # #0072B2
col_red  <- "#B93719"                      # matches Figures 1 & 2 and ChadRed

st      <- readRDS(p_work("slide_fig_tables.rds"))
dt_marg <- as.data.table(copy(st$dt_marg))
dt_plac <- as.data.table(copy(st$dt_plac))
dt_flip <- as.data.table(copy(st$dt_flip))
dt_dep  <- as.data.table(copy(if (!is.null(st$dt_dep)) st$dt_dep else readRDS(p_work("t_cash_deploy_exact.rds"))$dt_dep))
rr      <- readRDS(p_work("slide_placebo_rand.rds"))

theme_set(theme_paper("full"))

## ---- Figure 3: Cash deployment (takeovers vs. investor inflows) -------------
cats <- c("Buying new stocks", "Adding to existing stocks", "Fewer exits of other stocks", "Held in cash")
dt_dep[, cat := factor(cat, levels = rev(cats))]
dt_dep[, src := factor(src, levels = c("Cash from takeovers", "Cash from inflows"))]
fwrite(dt_dep, "paper/figures/fig_cash_deployment_data.csv")

p_dep <- ggplot(dt_dep, aes(x = est, y = cat, colour = src, shape = src)) +
  ref_line(x = 0) +
  geom_errorbar(aes(xmin = est - 1.96 * se, xmax = est + 1.96 * se),
                orientation = "y", width = 0,
                position = position_dodge(width = 0.46),
                linewidth = lw(0.75)) +
  geom_point(size = 2.2, stroke = 0.75, position = position_dodge(width = 0.46)) +
  scale_colour_manual(values = c("Cash from takeovers" = col_blue,
                                 "Cash from inflows"   = col_red)) +
  scale_shape_manual(values = c("Cash from takeovers" = 16,
                                "Cash from inflows"   = 15)) +
  scale_x_continuous(breaks = seq(-15, 75, by = 15),
                     labels = function(x) sub("^-", "\u2212", sprintf("%.0f", x))) +
  coord_cartesian(xlim = c(-18, 72)) +
  labs(title = NULL, x = "Cents per dollar received", y = NULL) +
  theme(
    legend.position = "top",
    legend.justification = "center",
    legend.direction = "horizontal",
    legend.margin = margin(0, 0, 2, 0),
    plot.margin = margin(4, 10, 4, 4)
  )

save_fig(p_dep, "paper/figures/fig_cash_deployment", target = "full", width = 6.5, height = 2.8)

## ---- Figure 4: Merged two-panel (A. Existing vs new buys; B. Placebos) ------
m_labs <- c("Market beta", "Value beta (HML)", "Size beta (SMB)",
            "Book-to-market", "Profitability", "Momentum")
dt_marg[, label := factor(label, levels = rev(m_labs))]
dt_marg[, margin := factor(margin, levels = c("New stocks", "Existing stocks"))]
fwrite(dt_marg, "paper/figures/fig_margins_data.csv")

pA <- ggplot(dt_marg, aes(x = est, y = label, colour = margin, shape = margin)) +
  ref_line(x = 0) +
  geom_errorbar(aes(xmin = est - 1.96 * se, xmax = est + 1.96 * se),
                orientation = "y", width = 0,
                position = position_dodge(width = 0.45),
                linewidth = lw(0.7)) +
  geom_point(size = 2.0, stroke = 0.7, position = position_dodge(width = 0.45)) +
  scale_colour_manual(values = c("New stocks" = col_blue, "Existing stocks" = col_red)) +
  scale_shape_manual(values = c("New stocks" = 16, "Existing stocks" = 17)) +
  scale_x_continuous(breaks = seq(0, 0.6, by = 0.2),
                     labels = label_number(accuracy = 0.1)) +
  coord_cartesian(xlim = c(-0.10, 0.70)) +
  labs(title = "A. Existing holdings vs. new buys",
       x = "Share of lost exposure gap closed", y = NULL) +
  theme(
    legend.position = "top",
    legend.justification = "center",
    legend.direction = "horizontal",
    legend.key.width = unit(14, "pt"),
    legend.margin = margin(0, 0, 2, 0),
    plot.margin = margin(4, 10, 4, 2)
  )

p_labs <- c("Market beta", "Value beta (HML)", "Size beta (SMB)",
            "Idiosyncratic vol.", "Log share price", "Firm age")
dt_plac_ext <- rbind(
  dt_plac[, .(code, label = as.character(label), group, est, se)],
  data.table(code = "rand", label = "Random 50/50 coin flip", group = "Placebos", est = rr$est, se = rr$se)
)
dt_plac_ext[, group := factor(group, levels = c("Factor betas", "Placebos"))]
dt_plac_ext[, label := factor(label, levels = rev(c(p_labs, "Random 50/50 coin flip")))]
fwrite(dt_plac_ext, "paper/figures/fig_placebo_data.csv")

pB <- ggplot(dt_plac_ext, aes(x = est, y = label, colour = group, shape = group)) +
  ref_line(x = 0) +
  geom_vline(xintercept = rr$est, colour = col_red, linewidth = lw(0.65), linetype = "52", alpha = 0.8) +
  geom_errorbar(aes(xmin = est - 1.96 * se, xmax = est + 1.96 * se),
                orientation = "y", width = 0, linewidth = lw(0.7)) +
  geom_point(size = 2.0, stroke = 0.7) +
  scale_colour_manual(values = c("Factor betas" = col_blue, "Placebos" = col_red)) +
  scale_shape_manual(values = c("Factor betas" = 16, "Placebos" = 15)) +
  scale_x_continuous(breaks = seq(0, 0.6, by = 0.2),
                     labels = label_number(accuracy = 0.1)) +
  coord_cartesian(xlim = c(-0.10, 0.70)) +
  labs(title = "B. Factor betas vs. non-risk placebos",
       x = "Share of lost exposure gap closed", y = NULL) +
  theme(
    legend.position = "top",
    legend.justification = "center",
    legend.direction = "horizontal",
    legend.key.width = unit(14, "pt"),
    legend.margin = margin(0, 0, 2, 0),
    plot.margin = margin(4, 8, 4, 10)
  )

p_comb <- pA + pB + plot_layout(widths = c(1, 1))
save_fig(p_comb, "paper/figures/fig_margins_placebo", target = "full", width = 6.5, height = 3.2)

## ---- Figure 5: Two-panel Style Horse Race & Drift-Controlled Atypical Test ---
k_labs <- c("Market beta", "Size beta (SMB)", "Value beta (HML)",
            "Log market cap", "Book-to-market", "Profitability", "Momentum")
col_green <- unname(paper_palette["green"]) # #009E73

dt_hr_raw <- as.data.table(copy(
  if (!is.null(st$dt_style_hr)) st$dt_style_hr else readRDS(p_work("res_16_margins_placebo_style.rds"))$style_hr
))
if (!"label" %in% names(dt_hr_raw)) {
  k_map <- setNames(k_labs, c("bm", "bs", "bh", "qlme", "qbm", "qop", "qmom"))
  dt_hr_raw[, label := k_map[var]]
}
dt_hr_long <- rbind(
  dt_hr_raw[, .(code = var, label, src = "Lipper peers",     est = b_bch,  se = se_bch)],
  dt_hr_raw[, .(code = var, label, src = "Own 3-yr buys",    est = b_ini,  se = se_ini)],
  dt_hr_raw[, .(code = var, label, src = "Target vs. style", est = b_atyp, se = se_atyp)]
)
dt_hr_long[, label := factor(label, levels = rev(k_labs))]
dt_hr_long[, src   := factor(src, levels = c("Lipper peers", "Own 3-yr buys", "Target vs. style"))]
fwrite(dt_hr_long, "paper/figures/fig_style_horserace_data.csv")

p5A <- ggplot(dt_hr_long, aes(x = est, y = label, colour = src, shape = src)) +
  ref_line(x = 0) +
  geom_errorbar(aes(xmin = est - 1.96 * se, xmax = est + 1.96 * se),
                orientation = "y", width = 0,
                position = position_dodge(width = 0.58),
                linewidth = lw(0.68)) +
  geom_point(size = 1.9, stroke = 0.7, position = position_dodge(width = 0.58)) +
  scale_colour_manual(values = c("Lipper peers"     = col_blue,
                                 "Own 3-yr buys"    = col_green,
                                 "Target vs. style" = col_red)) +
  scale_shape_manual(values = c("Lipper peers"     = 16,
                                "Own 3-yr buys"    = 15,
                                "Target vs. style" = 17)) +
  scale_x_continuous(breaks = seq(0, 1.5, by = 0.5),
                     labels = label_number(accuracy = 0.1)) +
  coord_cartesian(xlim = c(-0.30, 1.80)) +
  labs(title = "A. Pre-deal style horse race (new buys)",
       x = "New-buy exposure slope", y = NULL) +
  theme(
    legend.position = "top",
    legend.justification = "center",
    legend.direction = "horizontal",
    legend.key.width = unit(10, "pt"),
    legend.text = element_text(size = 7.4),
    legend.margin = margin(0, 0, 2, 0),
    plot.margin = margin(4, 8, 4, 2)
  )

dt_flip[, label := factor(label, levels = rev(k_labs))]
dt_flip[, regime := factor(regime, levels = c("Target matches past style", "Target goes against past style"))]
dt_flip[, regime_short := factor(fifelse(regime == "Target matches past style", "Matches style", "Against style"),
                                 levels = c("Matches style", "Against style"))]
fwrite(dt_flip, "paper/figures/fig_atypical_flip_data.csv")

p5B <- ggplot(dt_flip, aes(x = est, y = label, colour = regime_short, shape = regime_short)) +
  ref_line(x = 0) +
  geom_vline(xintercept = 1.0, colour = col_red, linewidth = lw(0.6), linetype = "52", alpha = 0.65) +
  geom_errorbar(aes(xmin = est - 1.96 * se, xmax = est + 1.96 * se),
                orientation = "y", width = 0,
                position = position_dodge(width = 0.48),
                linewidth = lw(0.7)) +
  geom_point(size = 2.0, stroke = 0.7, position = position_dodge(width = 0.48)) +
  scale_colour_manual(values = c("Matches style" = col_blue,
                                 "Against style" = col_red)) +
  scale_shape_manual(values = c("Matches style" = 16,
                                "Against style" = 17)) +
  scale_x_continuous(breaks = c(0.0, 0.5, 1.0),
                     labels = label_number(accuracy = 0.1)) +
  coord_cartesian(xlim = c(-0.30, 1.08)) +
  labs(title = "B. Typical vs. atypical targets",
       x = "Drift-controlled gap slope", y = NULL) +
  theme(
    axis.text.y = element_blank(),
    legend.position = "top",
    legend.justification = "center",
    legend.direction = "horizontal",
    legend.key.width = unit(12, "pt"),
    legend.text = element_text(size = 7.6),
    legend.margin = margin(0, 0, 2, 0),
    plot.margin = margin(4, 6, 4, 6)
  )

p_flip <- p5A + p5B + plot_layout(widths = c(1.15, 0.95))
save_fig(p_flip, "paper/figures/fig_atypical_flip", target = "full", width = 6.5, height = 3.3)
cat("Saved all three Section 4 publication figures in paper/figures/\n")
