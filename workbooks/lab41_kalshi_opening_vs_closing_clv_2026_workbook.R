#!/usr/bin/env Rscript
# ==============================================================================
# Lab 41: Pre-Game Market-Efficiency Curve & Closing Line Value (CLV) Audit
# Companion to Study 41 (EXP-041, ADR-039) — Aggregate outputs only (ADR-021)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(dplyr); library(ggplot2)
})

lake     <- mlbr::default_lake()
proc_dir <- file.path(lake, "data/processed")
clv_tbl  <- arrow::read_parquet(file.path(proc_dir, "kalshi_2026_horizon_efficiency_clv.parquet"))

cat("\n=== Checkpoint 1: 2026 Kalshi KXMLBKS Pre-Game Efficiency & CLV Curve ===\n")
print(clv_tbl[, c("horizon", "n_test", "ll_q_h", "ll_k4", "med_spread_c",
                  "clv_c", "clv_lo_c", "clv_hi_c", "maker_roi_pct", "maker_lo_pct", "maker_hi_pct")],
      width = 140)

p_clv <- ggplot(clv_tbl, aes(x = factor(horizon, levels = horizon), y = clv_c)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed") +
  geom_errorbar(aes(ymin = clv_lo_c, ymax = clv_hi_c), width = 0.2, color = "#38bdf8", linewidth = 0.9) +
  geom_point(size = 3.8, color = "#10b981") +
  labs(title = "Lab 41: Closing Line Value (CLV) vs. Pre-Game Entry Horizon (2026 Test)",
       subtitle = "Entering at t0 - 12h captures +2.54c [+2.20c, +2.92c] CLV before closing convergence",
       x = "Entry Horizon", y = "Mean Closing Line Value (cents)") +
  mlbr::theme_cyber()

mlbr::save_plot_assets(p_clv, "lab41_horizon_clv_curve",
                       data = clv_tbl, width = 10.0, height = 5.0,
                       dir = file.path(lake, "models"))
cat("\nLab 41 complete.\n")
