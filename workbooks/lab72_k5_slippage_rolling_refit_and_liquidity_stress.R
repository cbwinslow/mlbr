#!/usr/bin/env Rscript
# ==============================================================================
# Lab 72: K5_Blend50_M4_Unified Slippage, Monthly Rolling-Refit & Liquidity Stress
# Companion to Study 72 (EXP-072 / ADR-071)
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(dplyr)
  library(arrow)
})

lake <- default_lake()
out_dir <- file.path(lake, "data", "processed")
cat("=== Lab 72: K5_Blend50_M4_Unified Production Stress Suite ===\n")

# Exercise 1: Multi-Slippage Break-Even Sweep (0c, 1c, 2c, 3c)
slip <- read_parquet(file.path(out_dir, "exp072_slippage_stress_2026.parquet"))
cat("\nTrack A — Multi-Slippage Stress Sweep (0c-3c, T5 NO-Only):\n")
print(as.data.frame(slip %>% filter(arm %in% c("K0_M4_Frozen", "K5_Blend50_Frozen"))))

# Exercise 2: Monthly Stability (Jul / Aug / Sep+) Frozen vs Rolling Refit
mon <- read_parquet(file.path(out_dir, "exp072_monthly_rolling_refit_2026.parquet"))
cat("\nTrack B — Monthly Breakdown (Jul / Aug / Sep+):\n")
print(as.data.frame(mon))

# Exercise 3: Liquidity-Capped Execution Stress (min_vol_20m = 0, 10, 50, 100)
liq <- read_parquet(file.path(out_dir, "exp072_liquidity_stress_2026.parquet"))
cat("\nTrack C — Liquidity-Capped Execution Stress (K5_Blend50_Frozen, 1c Slippage):\n")
print(as.data.frame(liq %>% filter(arm == "K5_Blend50_Frozen")))

cat("\n=== Lab 72 Complete ===\n")
