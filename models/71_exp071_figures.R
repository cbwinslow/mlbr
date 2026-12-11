#!/usr/bin/env Rscript
# 71_exp071_figures.R - 4-Asset Dark Cyber figures for Study 71 (EXP-071)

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

live_df <- read_parquet(file.path(out_dir, "exp071_live_kxmlbks_h2_2026.parquet"))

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
# Figure 1: Locked H2 2026 Live KXMLBKS LogLoss Ladder (n = 50,710 Real Quotes)
# ==============================================================================
f1_df <- bind_rows(
  tibble(arm = "Kalshi_Live_Mid", mod_ll = live_df$mkt_ll[1], delta_bps_vs_k0 = 204.07,
         tier = "Market Benchmark"),
  live_df %>% transmute(
    arm, mod_ll, delta_bps_vs_k0,
    tier = case_when(
      arm == "K5_Blend50_M4_Unified" ~ "Champion 50/50 Blend",
      arm %in% c("K3_M4_plus_C99Prior", "K4_Unified_PN21_C99") ~ "C99 / PitchNet v2.1",
      arm == "K0_M4_Baseline" ~ "EXP-053 M4 Baseline",
      TRUE ~ "Standalone PitchNet"
    )
  )
) %>%
  mutate(arm = factor(arm, levels = c(
    "Kalshi_Live_Mid", "K2_M4_plus_PN21", "K1_M4_plus_PN1", "K0_M4_Baseline",
    "K4_Unified_PN21_C99", "K3_M4_plus_C99Prior", "K5_Blend50_M4_Unified"
  )))

p1 <- ggplot(f1_df, aes(x = arm, y = mod_ll, fill = tier)) +
  geom_col(width = 0.62) +
  geom_text(aes(label = sprintf("%.5f\n(%+.1f bps)", mod_ll, delta_bps_vs_k0)),
            vjust = -0.25, color = "#e2e8f0", size = 3.0) +
  scale_fill_manual(
    values = c(
      "Market Benchmark" = "#64748b",
      "Standalone PitchNet" = "#f59e0b",
      "EXP-053 M4 Baseline" = "#94a3b8",
      "C99 / PitchNet v2.1" = "#38bdf8",
      "Champion 50/50 Blend" = "#10b981"
    ),
    name = NULL
  ) +
  coord_cartesian(ylim = c(0.418, 0.458)) +
  labs(
    title = "EXP-071: Locked H2 2026 Live KXMLBKS LogLoss Ladder (n = 50,710 Real Kalshi Quotes)",
    subtitle = "K5 Blend (M4 + PitchNet v2.1 + C99 Prior) hits 0.42531 LL: -59.1 bps vs M4 (P<0 = 1.000), -263.1 bps vs Live Market Mid",
    x = NULL, y = "Binary LogLoss on Locked H2 Live Quotes (Lower = Better)"
  ) +
  dark_cyber +
  theme(legend.position = "top", axis.text.x = element_text(angle = 18, hjust = 1, size = 9))

p1_clean <- mlbr_strip_plot_env(p1)
ggsave(file.path(mod_dir, "fig_71_live_kxmlbks_logloss_ladder.png"), p1, width = 11, height = 6.4, dpi = 300, bg = "#090d16")
file.copy(file.path(mod_dir, "fig_71_live_kxmlbks_logloss_ladder.png"),
          file.path(site_assets, "fig_71_live_kxmlbks_logloss_ladder.png"), overwrite = TRUE)
saveRDS(p1_clean, file.path(mod_dir, "fig_71_live_kxmlbks_logloss_ladder.rds"))
write_parquet(f1_df, file.path(mod_dir, "fig_71_live_kxmlbks_logloss_ladder.parquet"), compression = "zstd")

w1 <- plot_ly(f1_df, x = ~arm, y = ~mod_ll, type = "bar",
              color = ~tier, colors = c("#10b981", "#38bdf8", "#94a3b8", "#64748b", "#f59e0b"),
              text = ~sprintf("%s<br>H2 LogLoss: %.5f<br>Delta vs M4: %+.2f bps", arm, mod_ll, delta_bps_vs_k0),
              hoverinfo = "text") %>%
  layout(
    title = list(text = "EXP-071: Locked H2 2026 Live KXMLBKS LogLoss (n = 50,710 Quotes)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    font = list(color = "#e2e8f0"),
    xaxis = list(title = "", gridcolor = "#1e293b"),
    yaxis = list(title = "Binary LogLoss", range = c(0.420, 0.456), gridcolor = "#1e293b")
  )
saveWidget(w1, file.path(mod_dir, "fig_71_live_kxmlbks_logloss_ladder.html"), selfcontained = TRUE)

# ==============================================================================
# Figure 2: Risk-Return Pareto Frontier (T5 NO-Only 1c-Slippage Paper Replay)
# ==============================================================================
f2_df <- live_df %>%
  mutate(
    abs_dd_pct = abs(t5_max_dd_pct),
    is_champ = arm %in% c("K4_Unified_PN21_C99", "K5_Blend50_M4_Unified")
  )

p2 <- ggplot(f2_df, aes(x = abs_dd_pct, y = t5_roi_pct, color = is_champ, size = t5_net_pnl_usd)) +
  geom_point(alpha = 0.92) +
  geom_text(aes(label = sprintf("%s\nROI %+.2f%% | PnL $%.1fk | DD -%.1f%%",
                                arm, t5_roi_pct, t5_net_pnl_usd / 1000, abs_dd_pct)),
            vjust = -1.0, size = 3.0, show.legend = FALSE) +
  scale_color_manual(values = c("FALSE" = "#38bdf8", "TRUE" = "#10b981"),
                     labels = c("FALSE" = "Baseline / Single-Component", "TRUE" = "Unified PitchNet v2.1 + C99"),
                     name = NULL) +
  scale_size_continuous(range = c(5, 11), guide = "none") +
  scale_x_continuous(limits = c(6.5, 16.5)) +
  scale_y_continuous(limits = c(11.5, 18.2)) +
  labs(
    title = "EXP-071: Locked H2 2026 Live KXMLBKS Risk-Return Frontier (T5 NO-Only, 1c Slippage)",
    subtitle = "K5 Blend (+16.81% ROI, +$26.7k PnL, -11.0% DD) & K4 Unified (+16.67% ROI, -8.1% DD) Pareto-dominate M4 (+12.41% ROI, -14.9% DD)",
    x = "Maximum Bankroll Drawdown Magnitude (%, Lower = Safer)",
    y = "Out-of-Sample Net ROI (%, Higher = Better)"
  ) +
  dark_cyber +
  theme(legend.position = "top")

p2_clean <- mlbr_strip_plot_env(p2)
ggsave(file.path(mod_dir, "fig_71_live_kxmlbks_roi_drawdown_frontier.png"), p2, width = 10.5, height = 6.2, dpi = 300, bg = "#090d16")
file.copy(file.path(mod_dir, "fig_71_live_kxmlbks_roi_drawdown_frontier.png"),
          file.path(site_assets, "fig_71_live_kxmlbks_roi_drawdown_frontier.png"), overwrite = TRUE)
saveRDS(p2_clean, file.path(mod_dir, "fig_71_live_kxmlbks_roi_drawdown_frontier.rds"))
write_parquet(f2_df, file.path(mod_dir, "fig_71_live_kxmlbks_roi_drawdown_frontier.parquet"), compression = "zstd")

w2 <- plot_ly(f2_df, x = ~abs_dd_pct, y = ~t5_roi_pct, type = "scatter", mode = "markers+text",
              text = ~arm, textposition = "top center",
              marker = list(size = ~pmax(12, t5_net_pnl_usd / 1200),
                            color = ifelse(f2_df$is_champ, "#10b981", "#38bdf8")),
              hovertext = ~sprintf("%s<br>ROI: %+.2f%%<br>Net PnL: $%.0f (%d orders)<br>Max DD: %.2f%%<br>H2 LL: %.5f",
                                   arm, t5_roi_pct, t5_net_pnl_usd, t5_orders, t5_max_dd_pct, mod_ll),
              hoverinfo = "text") %>%
  layout(
    title = list(text = "EXP-071: Live H2 2026 KXMLBKS Risk-Return Frontier (1c Slippage)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    font = list(color = "#e2e8f0"),
    xaxis = list(title = "Max Drawdown Magnitude (%)", gridcolor = "#1e293b"),
    yaxis = list(title = "Out-of-Sample Net ROI (%)", gridcolor = "#1e293b")
  )
saveWidget(w2, file.path(mod_dir, "fig_71_live_kxmlbks_roi_drawdown_frontier.html"), selfcontained = TRUE)

cat("Saved all 4-asset figures for EXP-071 cleanly!\n")
cat(sprintf("RDS sizes: %.1f KB, %.1f KB\n",
            file.info(file.path(mod_dir, "fig_71_live_kxmlbks_logloss_ladder.rds"))$size / 1024,
            file.info(file.path(mod_dir, "fig_71_live_kxmlbks_roi_drawdown_frontier.rds"))$size / 1024))
