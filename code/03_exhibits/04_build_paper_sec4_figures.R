# ==============================================================================
# Asset Diversion and IIA - Replication Package
# Authors: Francesco Nicolai and Simona Risteska
# Script: code/03_exhibits/04_build_paper_sec4_figures.R
# Purpose: Build publication Figures 3, 4, 5, and 6 for Section 4 (Extensive Margin)
#          in paper/figures/ using code/lib/paperfig.R house style:
#            - fig_cash_deployment.pdf/.png (Figure 3)
#            - fig_margins_placebo.pdf/.png (Figure 4, two-panel merged 4.2+4.3)
#            - fig_atypical_flip.pdf/.png   (Figure 5)
#            - fig_slot_stability.pdf/.png  (Figure 6, churn vs net count + slot sizing)
# ==============================================================================
source("code/00_config.R")
source("code/lib/paperfig.R")

suppressMessages({
  library(duckdb)
  library(DBI)
  library(data.table)
  library(fixest)
  library(ggplot2)
  library(patchwork)
  library(scales)
})

# Figure palette (code/lib/paperfig.R): ink blue = first series, burnt orange =
# second series or benchmark, olive = third series, greys = references.
col_blue <- fig_ink
col_red  <- fig_orange
# Dot-plot axis treatment shared by Figures 3-5: no y-axis line or ticks.
dot_axes <- theme(axis.ticks.y = element_blank(), axis.line.y = element_blank(),
                  legend.text = element_text(size = 7.5))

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
  fig_refline(x = 0) +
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
  dot_axes +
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
  fig_refline(x = 0) +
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
  dot_axes +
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
  fig_refline(x = 0) +
  geom_vline(xintercept = rr$est, colour = col_red, linewidth = lw(0.6), linetype = "52", alpha = 0.7) +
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
  dot_axes +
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
col_green <- fig_third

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
  fig_refline(x = 0) +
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
  dot_axes +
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
  fig_refline(x = 0) +
  fig_refline(x = 1.0) +
  annotate("text", x = 0.98, y = Inf, label = "Full hedging", hjust = 1, vjust = 1.2,
           colour = fig_ref, size = fs(7)) +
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
  dot_axes +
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

## ---- Figure 6: Holding-count stability under churn + new-slot sizing --------
con6 <- db_connect("iia.duckdb", read_only = TRUE)
churn_dt <- db_query(con6, "
  WITH raw AS (
    SELECT h.f, CAST(h.r AS DATE) AS r, h.k
    FROM h JOIN act a ON a.f = h.f
    WHERE h.mv > 0
  ),
  fc AS (
    SELECT f, r, count(DISTINCT k) AS nh
    FROM raw GROUP BY f, r HAVING count(DISTINCT k) >= 20
  ),
  pairs AS (
    SELECT f, r AS r1, nh AS nh1,
           lag(r) OVER (PARTITION BY f ORDER BY r) AS r0,
           lag(nh) OVER (PARTITION BY f ORDER BY r) AS nh0
    FROM fc
  ),
  foc AS (
    SELECT f, r0, r1, nh0, nh1
    FROM pairs
    WHERE r0 IS NOT NULL AND date_diff('day', r0, r1) BETWEEN 1 AND 200
      AND nh0 BETWEEN 20 AND 100
  ),
  h0 AS (SELECT DISTINCT h.f, p.r0, p.r1, h.k FROM foc p JOIN raw h ON h.f = p.f AND h.r = p.r0),
  h1 AS (SELECT DISTINCT h.f, p.r0, p.r1, h.k FROM foc p JOIN raw h ON h.f = p.f AND h.r = p.r1),
  both_cnt AS (
    SELECT h0.f, h0.r0, h0.r1, count(*) AS n_both
    FROM h0 JOIN h1 ON h0.f = h1.f AND h0.r0 = h1.r0 AND h0.r1 = h1.r1 AND h0.k = h1.k
    GROUP BY h0.f, h0.r0, h0.r1
  )
  SELECT p.nh0, p.nh1,
         abs(p.nh1 - p.nh0) AS abs_dN,
         (p.nh1 - coalesce(b.n_both, 0)) + (p.nh0 - coalesce(b.n_both, 0)) AS gross
  FROM foc p
  LEFT JOIN both_cnt b ON b.f = p.f AND b.r0 = p.r0 AND b.r1 = p.r1
")

size_dt <- db_query(con6, "
  WITH base AS (
    SELECT a.eid, a.f, CAST(a.r0 AS DATE) AS r0, CAST(a.r1 AS DATE) AS r1,
           a.eqv0, a.eqv1, a.nh0, a.wj
    FROM fea a
    WHERE a.wj > 0 AND a.eqv0 > 0 AND a.eqv1 > 0 AND a.nh0 >= 10
  ),
  med_w AS (
    SELECT b.eid, b.f, median(h0.mv / b.eqv0) AS w_med0
    FROM base b
    JOIN h h0 ON h0.f = b.f AND CAST(h0.r AS DATE) = b.r0 AND h0.mv > 0
    GROUP BY b.eid, b.f
  ),
  new_w AS (
    SELECT b.eid, b.f, avg(h1.mv / b.eqv1) AS w_new_avg
    FROM base b
    JOIN h h1 ON h1.f = b.f AND CAST(h1.r AS DATE) = b.r1 AND h1.mv > 0
    LEFT JOIN h h0 ON h0.f = b.f AND CAST(h0.r AS DATE) = b.r0 AND h0.k = h1.k AND h0.mv > 0
    WHERE h0.k IS NULL
    GROUP BY b.eid, b.f
  )
  SELECT b.eid, b.f, b.wj, mw.w_med0, nw.w_new_avg
  FROM base b
  JOIN new_w nw ON nw.eid = b.eid AND nw.f = b.f
  JOIN med_w mw ON mw.eid = b.eid AND mw.f = b.f
")
dbDisconnect(con6, shutdown = TRUE)

cap <- 20L
tab_net   <- churn_dt[, .N, by = .(val = pmin(abs_dN, cap))][, .(val, share = 100 * N / sum(N), series = "Net count change |dN|")]
tab_gross <- churn_dt[, .N, by = .(val = pmin(gross,  cap))][, .(val, share = 100 * N / sum(N), series = "Gross name changes")]
fwrite(rbind(tab_net, tab_gross), "paper/figures/fig_slot_churn_data.csv")

size_dt[, `:=`(wj_p = wins(wj * 100), wmed_p = wins(w_med0 * 100), wnew_p = wins(w_new_avg * 100))]
m_y_med <- feols(wnew_p ~ wj_p   | eid, size_dt)
m_x_med <- feols(wmed_p ~ wj_p   | eid, size_dt)
m_y_wj  <- feols(wnew_p ~ wmed_p | eid, size_dt)
m_x_wj  <- feols(wj_p   ~ wmed_p | eid, size_dt)
mu_y <- mean(size_dt$wnew_p); mu_med <- mean(size_dt$wmed_p); mu_wj <- mean(size_dt$wj_p)

dt_med <- data.table(x = resid(m_x_med) + mu_med, y = resid(m_y_med) + mu_y)
dt_med[, bin := cut(x, breaks = quantile(x, probs = seq(0, 1, length.out = 16)), include.lowest = TRUE, labels = FALSE)]
bins_med <- dt_med[, .(x = mean(x), y = mean(y), se = sd(y) / sqrt(.N), series = "Typical slot weight"), by = bin]

dt_wj <- data.table(x = resid(m_x_wj) + mu_wj, y = resid(m_y_wj) + mu_y)
dt_wj[, bin := cut(x, breaks = quantile(x, probs = seq(0, 1, length.out = 16)), include.lowest = TRUE, labels = FALSE)]
bins_wj <- dt_wj[, .(x = mean(x), y = mean(y), se = sd(y) / sqrt(.N), series = "Lost target weight"), by = bin]

bins_sz <- rbind(bins_med, bins_wj)
bins_sz[, series := factor(series, levels = c("Typical slot weight", "Lost target weight"))]
fwrite(bins_sz, "paper/figures/fig_slot_sizing_data.csv")

p6A <- ggplot() +
  geom_col(data = tab_net, aes(x = val, y = share),
           fill = col_blue, alpha = 0.85, width = 0.72) +
  geom_step(data = tab_gross[order(val)], aes(x = val - 0.36, y = share),
            colour = col_red, linewidth = lw(1.1)) +
  geom_point(data = tab_gross, aes(x = val, y = share),
             colour = col_red, shape = 17, size = 1.4) +
  annotate("text", x = 3.2, y = 26.5, label = "Net |\u0394N|",
           colour = col_blue, hjust = 0, vjust = 0.5, size = fs(7.8)) +
  annotate("text", x = 8.5, y = 12.5, label = "Gross entries + exits",
           colour = col_red, hjust = 0, vjust = 0.5, size = fs(7.8)) +
  scale_x_continuous(breaks = c(0, 5, 10, 15, 20), labels = c("0", "5", "10", "15", "20+")) +
  scale_y_continuous(breaks = seq(0, 35, by = 10), labels = lab_percent(0)) +
  coord_cartesian(xlim = c(-0.6, 20.6), ylim = c(0, 36)) +
  labs(title = "A. Gross name churn vs. net count change",
       x = "Stocks changed per report (focused funds)", y = "Share of fund-reports") +
  theme(plot.margin = margin(4, 10, 4, 4))

p6B <- ggplot(bins_sz, aes(x = x, y = y, colour = series, shape = series)) +
  geom_smooth(method = "lm", se = FALSE, linewidth = lw(0.9), aes(linetype = series)) +
  geom_point(size = 1.7, stroke = 0.5) +
  annotate("text", x = 0.88, y = 1.15, label = "Median weight",
           colour = col_blue, hjust = 0.5, vjust = 0, size = fs(7.5)) +
  annotate("text", x = 1.38, y = 0.58, label = "Target weight",
           colour = col_red, hjust = 0.5, vjust = 0, size = fs(7.5)) +
  scale_colour_manual(values = c("Typical slot weight" = col_blue, "Lost target weight" = col_red)) +
  scale_shape_manual(values = c("Typical slot weight" = 16, "Lost target weight" = 17)) +
  scale_linetype_manual(values = c("Typical slot weight" = "solid", "Lost target weight" = "52")) +
  scale_x_continuous(breaks = seq(0, 1.5, by = 0.5), labels = lab_percent(1)) +
  scale_y_continuous(breaks = seq(0, 1.2, by = 0.4), labels = lab_percent(1)) +
  coord_cartesian(xlim = c(0, 1.75), ylim = c(0, 1.32)) +
  labs(title = "B. Sizing newly initiated positions",
       x = "Pre-deal weight (%)", y = "New-buy weight (%)") +
  theme(legend.position = "none", plot.margin = margin(4, 6, 4, 6))

p_slots <- (p6A | p6B) + plot_layout(widths = c(1.1, 1.0))
save_fig(p_slots, "paper/figures/fig_slot_stability", target = "full", width = 6.5, height = 3.0)
cat(sprintf("Saved all four Section 4 publication figures in paper/figures/ (focused pairs=%d, mean gross=%.2f)\n",
            nrow(churn_dt), mean(churn_dt$gross)))
