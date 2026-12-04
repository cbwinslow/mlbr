#!/usr/bin/env Rscript
# ==============================================================================
# Lab 43: Lineup-Surprise Repricing Latency & Post-Lineup 1-Minute Tape Audit
# Companion to Study 43 (EXP-043, ADR-041) — Aggregate outputs only (ADR-021)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(dplyr); library(ggplot2)
})

lake     <- mlbr::default_lake()
proc_dir <- file.path(lake, "data/processed")
lat_tbl  <- arrow::read_parquet(file.path(proc_dir, "kalshi_2026_lineup_repricing_latency.parquet"))
exec_tbl <- arrow::read_parquet(file.path(proc_dir, "kalshi_2026_postlineup_execution_audit.parquet"))

cat("\n=== Checkpoint 1: Lineup-Shock Repricing Latency Curve (2026 Test) ===\n")
print(lat_tbl, width = 140)

cat("\n=== Checkpoint 2: Post-Lineup STRICT Execution Audit (H03 & H02) ===\n")
print(
  exec_tbl |>
    filter(regime == "STRICT", subset == "HighShock_P2") |>
    select(horizon, tier, n_orders, fill_rate_pct, clv_filled_c, as_gap_mid_c, roi_filled_pct, roi_filled_lo_pct, roi_filled_hi_pct),
  width = 140
)

p_lab43 <- ggplot(lat_tbl, aes(x = factor(horizon, levels = horizon), y = repricing_lag_c)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed") +
  geom_errorbar(aes(ymin = lag_lo_c, ymax = lag_hi_c), width = 0.2, color = "#38bdf8", linewidth = 0.9) +
  geom_point(size = 3.8, color = "#10b981") +
  labs(title = "Lab 43: Kalshi KXMLBKS Lineup-Shock Repricing Latency (2026 Test)",
       subtitle = "Measurable +0.32c -> +0.21c -> +0.10c lag, but 5x smaller than spread+fees",
       x = "Pre-Game Horizon", y = "Unpriced Move to Close (cents)") +
  mlbr::theme_cyber()

mlbr::save_plot_assets(p_lab43, "lab43_lineup_repricing_latency",
                       data = lat_tbl, width = 10.0, height = 5.0,
                       dir = file.path(lake, "models"))
cat("\nLab 43 complete.\n")
