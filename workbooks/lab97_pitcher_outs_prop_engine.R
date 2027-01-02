#!/usr/bin/env Rscript
# ==============================================================================
# Lab 97: Pitcher Outs Recorded (KXMLBOUTS) Hook-Coupled Live Prop Engine
# Companion work-along script for Study 97 / EXP-102 (ADR-102)
# ==============================================================================

suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

lake <- mlbr::default_lake()

# 1. Inspect ADR-021-clean Gold evaluation tables from EXP-102
model_eval    <- arrow::read_parquet(file.path(lake, "data/processed/exp102_kxmlbouts_model_eval.parquet"))
strategy_grid <- arrow::read_parquet(file.path(lake, "data/processed/exp102_kxmlbouts_strategy_grid.parquet"))

cat("=== EXP-102 Locked 2026 H2 Proper Scoring (6,134 Open KXMLBOUTS Quotes) ===\n")
print(model_eval)

cat("\n=== EXP-102 Tier-5 Execution Grid (0.5x Fee, Q_max=25, +1c/+2c & q0->q60) ===\n")
print(strategy_grid |> select(model, quote, tier, side, slippage_c, n_orders, net_pnl_usd, roi, max_dd, shafer_e_pos, shafer_e_kill))

# 2. Verify saved Dark Cyber ggplot RDS asset loads cleanly without re-querying DuckDB
p_cal <- readRDS(file.path(lake, "models/fig_102_outs_survival_calibration.rds"))
stopifnot(inherits(p_cal, "ggplot"))

# 3. Demonstrate exact payout-normalized Shafer supermartingale bound (Z_g in [-1, 1])
z_example <- c(0.45, -0.55, 0.62, 0.38, -0.40)
e_pos  <- exp(sum(log(1 + 0.05 * z_example)))
e_kill <- exp(sum(log(1 - 0.20 * z_example)))
cat(sprintf("\nPayout-normalized Shafer toy check: E_pos = %.4f | E_kill = %.4f (strictly > 0)\n", e_pos, e_kill))
cat("Lab 97 verification complete.\n")
