#!/usr/bin/env Rscript
# ==============================================================================
# Lab 56: Regularized PitchNet + M4 Blending & Causal September Hook-Hazard
# Companion Workbook to Study 56 (EXP-056 / ADR-054)
# ==============================================================================
suppressPackageStartupMessages({
  library(arrow); library(dplyr)
})

lake <- Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")
setwd(lake)

cat("=== Exercise 1: H1 5-Fold OOF Blend Weight Sweep (Zero H2 Leakage) ===\n")
grid_df <- read_parquet("data/gold/exp056_h1_oof_blend_grid.parquet")
print(grid_df |> filter(w_pitchnet %in% c(0, 0.25, 0.50, 0.75, 0.85, 1.00)))

cat("\n=== Exercise 2: Pre-2026 (2024-2025) Causal September Hook-Hazard Shifts ===\n")
sep_df <- read_parquet("data/gold/exp056_september_hook_hazard_2024_2025.parquet")
print(sep_df)

cat("\n=== Exercise 3: Locked 2026 H2 Full & Sep-Oct Regime Audit ===\n")
res_df <- read_parquet("data/gold/exp056_locked_h2_ablation_and_sep_regime.parquet")
print(res_df |> filter(slice == "Full_H2") |>
        select(model_id, logloss, delta_ll_bps, bias_pp, t5_roi, t5_bankroll, t5_calmar))
print(res_df |> filter(slice == "Sep_Oct_2026") |>
        select(model_id, logloss, delta_ll_bps, bias_pp, t5_roi, t5_bankroll))
