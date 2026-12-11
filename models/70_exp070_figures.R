#!/usr/bin/env Rscript
# 70_exp070_figures.R - 4-Asset Dark Cyber figures for Study 70 (EXP-070)

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(tidyr)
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

oos_df <- read_parquet(file.path(out_dir, "exp070_tempcal_and_ols_pn21_2026.parquet"))
kal_df <- read_parquet(file.path(out_dir, "exp070_kalshi_2026_audit.parquet"))

dark_cyber <- theme_minimal(base_size = 12) +
  theme(
    plot.background = element_rect(fill = "#090d16", color = NA),
    panel.background = element_rect(fill = "#111827", color = NA),
    panel.grid.major = element_line(color = "#1e293b", linewidth = 0.4),
    panel.grid.minor = element_blank(),
    text = element_text(color = "#e2e8f0"),
    axis.text = element_text(color = "#94a3b8"),
    strip.text = element_text(color = "#38bdf8", face = "bold", size = 11),
    strip.background = element_rect(fill = "#0f172a", color = NA),
    plot.title = element_text(color = "#f8fafc", face = "bold", size = 14),
    plot.subtitle = element_text(color = "#94a3b8", size = 10),
    legend.background = element_rect(fill = "#090d16", color = NA),
    legend.key = element_rect(fill = "#111827", color = NA)
  )

# ==============================================================================
# Figure 1: 2025-Fit Temperature Calibration & Hybrid Stack Ladder (Locked 2026)
# ==============================================================================
f1_df <- oos_df %>%
  mutate(
    arm_label = factor(arm, levels = c(
      "Macro_Elo_Standalone", "E2_OLS_PN21_OAA_RawHFA", "E0_D2_OAA_RawHFA",
      "E3_OLS_PN21_OAA_Temp25", "E1_D2_OAA_TempCal25", "E5_Stack25_E2_Macro", "E4_Stack25_D2_Macro"
    )),
    tier = case_when(
      grepl("Stack25", arm) ~ "2025-Fit Hybrid Stack",
      grepl("Temp", arm) ~ "2025-Fit Temp Calibrated",
      grepl("Macro", arm) ~ "Top-Down Macro Elo",
      TRUE ~ "Uncalibrated Raw HFA"
    )
  )

f1_long <- bind_rows(
  f1_df %>% transmute(arm_label, tier, Metric = "A. Full-Game ML LogLoss (Lower = Better)", Value = ml_ll),
  f1_df %>% transmute(arm_label, tier, Metric = "B. Calibration Slope (Ideal = 1.00)", Value = cal_slope),
  f1_df %>% transmute(arm_label, tier, Metric = "C. Expected Calibration Error (ECE, Lower = Better)", Value = ece)
)

p1 <- ggplot(f1_long, aes(x = arm_label, y = Value, fill = tier)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = sprintf("%.4f", Value)), vjust = -0.35, color = "#e2e8f0", size = 3.0) +
  facet_wrap(~Metric, ncol = 1, scales = "free_y") +
  scale_fill_manual(
    values = c(
      "Top-Down Macro Elo" = "#64748b",
      "Uncalibrated Raw HFA" = "#f59e0b",
      "2025-Fit Temp Calibrated" = "#38bdf8",
      "2025-Fit Hybrid Stack" = "#10b981"
    ),
    name = NULL
  ) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.20))) +
  labs(
    title = "EXP-070: Strictly 2025-Fit Temperature Calibration & OLS PitchNet v2.1 Bridge (Locked 2026)",
    subtitle = "cal_slope: 0.728 -> 0.984-1.019 | E3 ECE: 0.0303 -> 0.0196 (-35%) | E4 Stack25 LL: 0.68201 (-11.7 bps vs E0)",
    x = NULL, y = NULL
  ) +
  dark_cyber +
  theme(legend.position = "top", axis.text.x = element_text(angle = 18, hjust = 1, size = 9))

p1_clean <- mlbr_strip_plot_env(p1)
ggsave(file.path(mod_dir, "fig_70_tempcal_and_calibration_ladder.png"), p1, width = 11, height = 8.4, dpi = 300, bg = "#090d16")
file.copy(file.path(mod_dir, "fig_70_tempcal_and_calibration_ladder.png"),
          file.path(site_assets, "fig_70_tempcal_and_calibration_ladder.png"), overwrite = TRUE)
saveRDS(p1_clean, file.path(mod_dir, "fig_70_tempcal_and_calibration_ladder.rds"))
write_parquet(f1_df, file.path(mod_dir, "fig_70_tempcal_and_calibration_ladder.parquet"), compression = "zstd")

w1 <- plot_ly(f1_df, x = ~arm_label, y = ~ml_ll, type = "bar",
              color = ~tier, colors = c("#64748b", "#f59e0b", "#38bdf8", "#10b981"),
              text = ~sprintf("%s<br>ML LL: %.5f (%+.2f bps)<br>Cal Slope: %.3f | ECE: %.4f<br>AUC: %.4f",
                              arm, ml_ll, delta_bps_vs_e0, cal_slope, ece, ml_auc),
              hoverinfo = "text") %>%
  layout(
    title = list(text = "EXP-070: Locked 2026 ML LogLoss & Calibration Ladder", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    font = list(color = "#e2e8f0"),
    xaxis = list(title = "", gridcolor = "#1e293b"),
    yaxis = list(title = "Full-Game ML LogLoss", range = c(0.680, 0.685), gridcolor = "#1e293b")
  )
saveWidget(w1, file.path(mod_dir, "fig_70_tempcal_and_calibration_ladder.html"), selfcontained = TRUE)

# ==============================================================================
# Figure 2: Real-Price 2026 Kalshi KXMLBGAME Efficiency & Maker Execution Audit
# ==============================================================================
p2 <- ggplot(kal_df, aes(x = factor(arm, levels = arm), y = maker_3pct_roi_pct, fill = maker_3pct_roi_pct > -4.0)) +
  geom_col(width = 0.55) +
  geom_hline(yintercept = 0, color = "#e2e8f0", linetype = "dashed", linewidth = 0.6) +
  geom_text(aes(label = sprintf("%+.2f%%\n(n=%d, inc %+.1f bps)", maker_3pct_roi_pct, maker_3pct_n, test_inc_delta_bps)),
            vjust = 1.35, color = "#f8fafc", size = 3.2) +
  scale_fill_manual(values = c("FALSE" = "#f43f5e", "TRUE" = "#f59e0b"), guide = "none") +
  scale_y_continuous(limits = c(-6.5, 1.0)) +
  labs(
    title = "EXP-070: Real-Price 2026 Kalshi KXMLBGAME Test Audit (n = 2,276 Contracts, ADR-021)",
    subtitle = sprintf("Market Mid LL = %.5f vs Model LL = 0.6755-0.6764 (~35 bps gap) | TempCal cuts Maker adverse selection (+1.43 pp ROI), NO-TRADE gate upheld",
                       kal_df$test_mkt_ll[1]),
    x = NULL, y = "Out-of-Sample Maker ROI (%) at >= 3% Edge"
  ) +
  dark_cyber +
  theme(axis.text.x = element_text(angle = 12, hjust = 1))

p2_clean <- mlbr_strip_plot_env(p2)
ggsave(file.path(mod_dir, "fig_70_kalshi_2026_efficiency_audit.png"), p2, width = 10.5, height = 6.0, dpi = 300, bg = "#090d16")
file.copy(file.path(mod_dir, "fig_70_kalshi_2026_efficiency_audit.png"),
          file.path(site_assets, "fig_70_kalshi_2026_efficiency_audit.png"), overwrite = TRUE)
saveRDS(p2_clean, file.path(mod_dir, "fig_70_kalshi_2026_efficiency_audit.rds"))
write_parquet(kal_df, file.path(mod_dir, "fig_70_kalshi_2026_efficiency_audit.parquet"), compression = "zstd")

w2 <- plot_ly(kal_df, x = ~arm, y = ~maker_3pct_roi_pct, type = "bar",
              marker = list(color = ifelse(kal_df$maker_3pct_roi_pct > -4.0, "#f59e0b", "#f43f5e")),
              text = ~sprintf("%s<br>Maker >=3%% Edge ROI: %+.2f%% (n=%d)<br>Test Model LL: %.5f vs Mkt %.5f<br>Incremental Info: %+.2f bps",
                              arm, maker_3pct_roi_pct, maker_3pct_n, test_mod_ll, test_mkt_ll, test_inc_delta_bps),
              hoverinfo = "text") %>%
  layout(
    title = list(text = "EXP-070: Real-Price 2026 Kalshi KXMLBGAME Maker Execution Audit (Test)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    font = list(color = "#e2e8f0"),
    xaxis = list(title = "", gridcolor = "#1e293b"),
    yaxis = list(title = "Maker ROI (%)", gridcolor = "#1e293b")
  )
saveWidget(w2, file.path(mod_dir, "fig_70_kalshi_2026_efficiency_audit.html"), selfcontained = TRUE)

cat("Saved all 4-asset figures for EXP-070 cleanly!\n")
cat(sprintf("RDS sizes: %.1f KB, %.1f KB\n",
            file.info(file.path(mod_dir, "fig_70_tempcal_and_calibration_ladder.rds"))$size / 1024,
            file.info(file.path(mod_dir, "fig_70_kalshi_2026_efficiency_audit.rds"))$size / 1024))
