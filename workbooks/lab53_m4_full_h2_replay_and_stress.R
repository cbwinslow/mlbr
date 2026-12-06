#!/usr/bin/env Rscript
# ==============================================================================
# Lab 53: Full-H2 Production Replay of M4 & 10,000-Path Drawdown Stress Audit
# ==============================================================================
suppressPackageStartupMessages({ library(arrow); library(dplyr) })
lake <- Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")

pl <- read_parquet(file.path(lake, "data/gold/kalshi_2026_live_kprop_m4_platoon_ablation.parquet"))
rp <- read_parquet(file.path(lake, "data/gold/kalshi_2026_live_kprop_m4_full_h2_replay.parquet"))
st <- read_parquet(file.path(lake, "data/gold/kalshi_2026_live_kprop_m4_drawdown_stress.parquet"))

cat("=== Lab 53.1: M2 vs M4 vs M5 Platoon Ablation ===\n")
print(pl |> select(model_id, brier, logloss, stage2_next3_z, delta_ll_vs_m2, ac1_platoon_wins))

cat("\n=== Lab 53.2: Full-H2 107-Day Replay (+1c Slippage) ===\n")
print(rp |> filter(slippage_c == 1.0) |> select(model_id, strategy, n_orders, roi, ci_lo, end_bankroll, max_dd, calmar, ac2_pass))

cat("\n=== Lab 53.3: 10,000-Path Block-Bootstrap Stress Test ===\n")
print(st |> select(strategy, obs_max_dd, p50_max_dd, p95_max_dd, p99_max_dd, prob_dd_le_25, prob_profit))

m4_t5no <- rp |> filter(model_id == "M4_Plus_Next3", strategy == "T5_NO_Only", slippage_c == 1.0)
m2_t5no <- rp |> filter(model_id == "M2_WhiffPost",  strategy == "T5_NO_Only", slippage_c == 1.0)
stopifnot(
  all(rp$ac2_pass),
  m4_t5no$max_dd > m2_t5no$max_dd,
  m4_t5no$calmar > m2_t5no$calmar,
  all(st$prob_profit > 0.99)
)
cat("\nLab 53 verification checks: ALL PASSED.\n")
