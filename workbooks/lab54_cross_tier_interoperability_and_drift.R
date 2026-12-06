#!/usr/bin/env Rscript
# ==============================================================================
# Lab 54: Cross-Tier Feature Interoperability & Concept-Drift Diagnostics
# Companion to Study 54 (EXP-054 / ADR-052)
# ==============================================================================
suppressPackageStartupMessages({
  library(arrow); library(dplyr); library(ggplot2)
})

lake <- Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")
setwd(lake)

p1 <- read_parquet("data/gold/kalshi_2026_live_kprop_cross_tier_ablation.parquet")
dr <- read_parquet("data/gold/kalshi_2026_live_kprop_monthly_drift_profile.parquet") |>
  arrange(month_bin)
rf <- read_parquet("data/gold/kalshi_2026_live_kprop_monthly_refit_audit.parquet")

cat("=== Exercise 1: Cross-Tier Interoperability Ablation (H2 Locked Test) ===\n")
print(p1 |> select(model_id, logloss, delta_ll_vs_m4, t5_no_1c_roi, t5_no_1c_maxdd, ac1_pass))

cat("\n=== Exercise 2: Monthly Calibration Bias & September Regime Shift ===\n")
print(dr |> select(month_bin, n_quotes, ll_static, ll_expand, bias_static, t5_roi_static, t5_roi_expand))

cat("\n=== Exercise 3: Full-H2 vs Aug-Oct Static vs Expanding Replay ===\n")
print(rf |> filter(slip_c == 1.0) |> select(window, model_id, tier, n_orders, roi, max_dd, calmar))
