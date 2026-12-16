# ==============================================================================
# Lab 78: Live Prediction-Market Microstructure & Sticky-Quote Underreaction
# Companion to Study 78 (`site/analyses/78_hot_arm_market_microstructure.qmd`)
# Strictly ADR-021 compliant: reads only aggregated Gold EXP-081 Parquets.
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(dplyr)
  library(arrow)
  library(ggplot2)
})

# ------------------------------------------------------------------------------
# 1. Resolve Data Lake & Load ADR-021 Aggregated Gold EXP-081 Artifacts
# ------------------------------------------------------------------------------
lake <- mlbr::default_lake()
or_tbl   <- arrow::read_parquet(file.path(lake, "data/processed/exp081_hot_arm_overreaction_ratio.parquet"))
irf_tbl  <- arrow::read_parquet(file.path(lake, "data/processed/exp081_hot_arm_impulse_response.parquet"))
attr_tbl <- arrow::read_parquet(file.path(lake, "data/processed/exp081_hot_arm_alpha_attribution.parquet"))

cat("=== 1. Overreaction Ratio (Δp_mkt / Δp_Bayes) by Inning K Burst ===\n")
print(or_tbl |> select(burst_group, n_obs, mean_dp_mkt_bps, mean_dp_bayes_bps, excess_bps, or_est, or_lo, or_hi))

# MENTOR CHECKPOINT 1:
# Notice that OR is ~0.55x-0.61x in EVERY burst bin (both 0 K and 2-3+ K).
# Why does OR < 1.0 falsify "Hot-Arm Overreaction" and instead prove symmetric
# sticky-quote underreaction?

cat("\n=== 2. Post-Event NO-Side Markout Impulse Response ===\n")
print(irf_tbl)

# MENTOR CHECKPOINT 2:
# After a 2+ K inning, the +5m NO markout is -290.8 bps and settlement is -583.8 bps.
# How does Foucault, Kozhan & Tham (2016) "Toxic Arbitrage" explain why YES quotes
# continue drifting UP after a 2+ K inning?

cat("\n=== 3. NO_Only Alpha Attribution (Burst Regime x Hook-Hazard Zone) ===\n")
print(attr_tbl |> select(cell, n_signals, taker_roi_pct, share_of_total_pnl_pct))

# ------------------------------------------------------------------------------
# 4. Dark Cyber Visualization: Impulse-Response Drift by Regime
# ------------------------------------------------------------------------------
irf_plot <- irf_tbl |>
  mutate(horizon = factor(horizon, levels = c("+5m", "+15m", "+30m", "Settlement")))

p_lab78 <- ggplot(irf_plot, aes(x = horizon, y = mean_bps, color = regime, group = regime)) +
  geom_hline(yintercept = 0, color = "#94a3b8", linetype = "dashed") +
  geom_ribbon(aes(ymin = lo_bps, ymax = hi_bps, fill = regime), alpha = 0.18, color = NA) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 3.2) +
  scale_color_manual(values = c("Hot-Arm Burst (2+ K)" = "#f43f5e", "Normal/Cold (0-1 K)" = "#38bdf8"), name = NULL) +
  scale_fill_manual(values = c("Hot-Arm Burst (2+ K)" = "#f43f5e", "Normal/Cold (0-1 K)" = "#38bdf8"), name = NULL) +
  labs(
    title = "Lab 78: Live KXMLBKS NO-Side Markout Drift (2026 H2, ADR-021 Aggregated)",
    subtitle = "Normal/Cold (0-1 K) quotes are stale high (+521 bps NO profit); Hot-Arm (2+ K) quotes are stale low (-584 bps)",
    x = "Horizon After Inning End", y = "NO-Side Markout (bps)"
  ) +
  theme_minimal() +
  theme(
    plot.background = element_rect(fill = "#090d16", color = NA),
    panel.background = element_rect(fill = "#111827", color = NA),
    panel.grid.major = element_line(color = "#1e293b"),
    panel.grid.minor = element_blank(),
    text = element_text(color = "#e2e8f0"),
    axis.text = element_text(color = "#94a3b8"),
    plot.title = element_text(color = "#38bdf8", face = "bold")
  )
print(p_lab78)

# MENTOR CHECKPOINT 3:
# Why must we freeze 2026 H2 parameters (ADR-075) and test any "post-2+K NO veto"
# strictly prospectively on 2027 paper-trading data (with mlbr_evalue_betting_test())?
