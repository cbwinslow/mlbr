#!/usr/bin/env Rscript
# ==============================================================================
# Lab 55: PitchNet Causal Pitch-Sequence Neural Network & Feature Bus Diagnostics
# Companion to Study 55 (EXP-055 / ADR-053)
# ==============================================================================
suppressPackageStartupMessages({
  library(arrow); library(dplyr); library(tidyr)
})

lake <- Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")
setwd(lake)

bench <- read_parquet("data/gold/pitchnet_2026_pitch_level_benchmark.parquet")
curve <- read_parquet("data/gold/pitchnet_training_curve.parquet")
xfer  <- read_parquet("data/gold/pitchnet_2026_live_kprop_transfer.parquet")

cat("=== Exercise 1: PitchNet Causal GRU vs Matched XGBoost (Locked 2026 OOS) ===\n")
print(bench |> pivot_wider(id_cols = c(task, n_eval), names_from = model_id, values_from = c(logloss, roc_auc)))

cat("\n=== Exercise 2: 5-Epoch Training Convergence (3.35M Train -> 791k Val 2025) ===\n")
print(curve)

cat("\n=== Exercise 3: Python PitchNet -> R mlbr Feature Bus Transfer on H2 KXMLBKS ===\n")
print(xfer |> select(model_id, logloss, delta_ll_vs_m4, t5_roi, t5_bankroll, t5_calmar, t6_roi, ac2_pass))
