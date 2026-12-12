#!/usr/bin/env Rscript
# 72_exp072_figures.R - 4-Asset Dark Cyber figures for Study 72 (EXP-072)

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
})
library(mlbr)

lake <- default_lake()
out_dir <- file.path(lake, "data", "processed")
mod_dir <- file.path(lake, "models")
site_assets <- file.path(lake, "site", "assets")
dir.create(site_assets, recursive = TRUE, showWarnings = FALSE)

slip_df  <- read_parquet(file.path(out_dir, "exp072_slippage_stress_2026.parquet"))
month_df <- read_parquet(file.path(out_dir, "exp072_monthly_rolling_refit_2026.parquet"))
liq_df   <- read_parquet(file.path(out_dir, "exp072_liquidity_stress_2026.parquet"))

dark_cyber <- theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "#090d16", color = NA),
    panel.background = element_rect(fill = "#111827", color = NA),
    panel.grid.major = element_line(color = "#1e293b", linewidth = 0.4),
    panel.grid.minor = element_blank(),
    text = element_text(color = "#e2e8f0"),
    axis.text = element_text(color = "#94a3b8"),
    plot.title = element_text(color = "#f8fafc", face = "bold", size = 14),
    plot.subtitle = element_text(color = "#94a3b8", size = 10),
    legend.background = element_rect(fill = "#090d16", color = NA),
    legend.key = element_rect(fill = "#111827", color = NA)
  )

# ==============================================================================
# Figure 1: Multi-Slippage Stress Curve (0c, 1c, 2c, 3c Adverse Slippage)
# ==============================================================================
p1 <- ggplot(slip_df, aes(x = slippage_c, y = roi_pct, color = arm)) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 3.5) +
  geom_text(aes(label = sprintf("%+.1f%%", roi_pct)), vjust = -0.8, size = 3.0, show.legend = FALSE) +
  scale_color_manual(
    values = c(
      "K0_M4_Frozen" = "#94a3b8",
      "K4_Unified_Frozen" = "#38bdf8",
      "K5_Blend50_Frozen" = "#10b981",
      "K5_Blend50_MonthlyRoll" = "#f59e0b"
    ),
    name = NULL
  ) +
  scale_x_continuous(breaks = 0:3, labels = paste0(0:3, "c")) +
  scale_y_continuous(limits = c(8.5, 19.5)) +
  labs(
    title = "EXP-072: Multi-Slippage Break-Even Stress Sweep (Locked H2 2026, T5 NO-Only)",
    subtitle = "Even at 3c adverse slippage, K5_Blend50_Frozen maintains +15.54% ROI (+$14.6k PnL, -9.96% Max DD) vs M4 +10.12%",
    x = "Adverse Execution Slippage Cushion (cents per contract)",
    y = "Out-of-Sample Net ROI (%)"
  ) +
  dark_cyber +
  theme(legend.position = "top")

p1_clean <- mlbr_strip_plot_env(p1)
ggsave(file.path(mod_dir, "fig_72_k5_slippage_stress_curve.png"), p1, width = 10.5, height = 6.2, dpi = 300, bg = "#090d16")
file.copy(file.path(mod_dir, "fig_72_k5_slippage_stress_curve.png"),
          file.path(site_assets, "fig_72_k5_slippage_stress_curve.png"), overwrite = TRUE)
saveRDS(p1_clean, file.path(mod_dir, "fig_72_k5_slippage_stress_curve.rds"))
write_parquet(slip_df, file.path(mod_dir, "fig_72_k5_slippage_stress_curve.parquet"), compression = "zstd")

w1 <- plot_ly(slip_df, x = ~slippage_c, y = ~roi_pct, color = ~arm,
              colors = c("#94a3b8", "#38bdf8", "#10b981", "#f59e0b"),
              type = "scatter", mode = "lines+markers",
              text = ~sprintf("%s @ %dc slip<br>ROI: %+.2f%%<br>Net PnL: $%.0f (%d orders)<br>Max DD: %.2f%%",
                              arm, slippage_c, roi_pct, net_pnl_usd, n_orders, max_dd_pct),
              hoverinfo = "text") %>%
  layout(
    title = list(text = "EXP-072: Multi-Slippage Stress Sweep (0c-3c, Locked H2 2026)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    font = list(color = "#e2e8f0"),
    xaxis = list(title = "Adverse Slippage (cents)", gridcolor = "#1e293b"),
    yaxis = list(title = "Net ROI (%)", gridcolor = "#1e293b")
  )
saveWidget(w1, file.path(mod_dir, "fig_72_k5_slippage_stress_curve.html"), selfcontained = TRUE)

# ==============================================================================
# Figure 2: Liquidity-Capped Execution Stress & Monthly Stability
# ==============================================================================
f2_liq <- liq_df %>%
  filter(arm == "K5_Blend50_Frozen") %>%
  mutate(vol_label = factor(paste0("Vol >= ", min_vol_20m), levels = paste0("Vol >= ", c(0, 10, 50, 100))))

p2 <- ggplot(f2_liq, aes(x = vol_label, y = roi_pct, fill = roi_pct > 10)) +
  geom_col(width = 0.55) +
  geom_text(aes(label = sprintf("%+.2f%% ROI\n(n=%d | PnL $%.1fk | DD %.1f%%)",
                                roi_pct, n_orders, net_pnl_usd / 1000, max_dd_pct)),
            vjust = -0.25, color = "#e2e8f0", size = 3.1) +
  scale_fill_manual(values = c("FALSE" = "#38bdf8", "TRUE" = "#10b981"), guide = "none") +
  scale_y_continuous(limits = c(0, 20.5)) +
  labs(
    title = "EXP-072: Liquidity-Capped Execution Stress for K5_Blend50_Frozen (1c Slippage)",
    subtitle = "Positive ROI across all 4 volume filters (even top 161 liquid markets >=100 contracts: +4.30% ROI, -6.7% Max DD)",
    x = "Minimum Trailing 20-Minute Contract Volume Filter",
    y = "Out-of-Sample Net ROI (%)"
  ) +
  dark_cyber

p2_clean <- mlbr_strip_plot_env(p2)
ggsave(file.path(mod_dir, "fig_72_k5_liquidity_and_monthly_stress.png"), p2, width = 10.5, height = 6.0, dpi = 300, bg = "#090d16")
file.copy(file.path(mod_dir, "fig_72_k5_liquidity_and_monthly_stress.png"),
          file.path(site_assets, "fig_72_k5_liquidity_and_monthly_stress.png"), overwrite = TRUE)
saveRDS(p2_clean, file.path(mod_dir, "fig_72_k5_liquidity_and_monthly_stress.rds"))
write_parquet(liq_df, file.path(mod_dir, "fig_72_k5_liquidity_and_monthly_stress.parquet"), compression = "zstd")

w2 <- plot_ly(f2_liq, x = ~vol_label, y = ~roi_pct, type = "bar",
              marker = list(color = ifelse(f2_liq$roi_pct > 10, "#10b981", "#38bdf8")),
              text = ~sprintf("%s<br>ROI: %+.2f%%<br>Orders: %d | PnL: $%.0f<br>Max DD: %.2f%%",
                              vol_label, roi_pct, n_orders, net_pnl_usd, max_dd_pct),
              hoverinfo = "text") %>%
  layout(
    title = list(text = "EXP-072: K5_Blend50_Frozen Liquidity-Capped Stress (1c Slippage)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    font = list(color = "#e2e8f0"),
    xaxis = list(title = "20-Min Volume Filter", gridcolor = "#1e293b"),
    yaxis = list(title = "Net ROI (%)", gridcolor = "#1e293b")
  )
saveWidget(w2, file.path(mod_dir, "fig_72_k5_liquidity_and_monthly_stress.html"), selfcontained = TRUE)

cat("Saved all 4-asset figures for EXP-072 cleanly!\n")
cat(sprintf("RDS sizes: %.1f KB, %.1f KB\n",
            file.info(file.path(mod_dir, "fig_72_k5_slippage_stress_curve.rds"))$size / 1024,
            file.info(file.path(mod_dir, "fig_72_k5_liquidity_and_monthly_stress.rds"))$size / 1024))
