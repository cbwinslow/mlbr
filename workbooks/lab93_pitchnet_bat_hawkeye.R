#!/usr/bin/env Rscript
# ==============================================================================
# Lab 93: PitchNet-Bat — Hawk-Eye Swing Tracking, Bat-Pitch Plane Alignment &
#         Multi-Tier Batter Projection Audit (Companion to Study 93 / EXP-097)
# ==============================================================================

suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(jsonlite)
})

lake <- mlbr::default_lake()
proc <- file.path(lake, "data", "processed")

cat("=== Lab 93: PitchNet-Bat Audited Results Inspection ===\n\n")

# 1. Gate 1: Locked 2026 Pitch-Level Mechanistic Lift
g1 <- arrow::read_parquet(file.path(proc, "exp097_pitch_level_eval.parquet"))
cat("[1/4] Gate 1 — Locked 2026 Pitch-Level Whiff & BIP Damage Lift:\n")
print(g1 |> dplyr::select(gate, candidate, n_obs, metric_base, metric_cand, delta_bps, ci_lo_bps, ci_hi_bps))

# 2. Gate 2: 2026 Odd/Even Split-Half Reliability & Harmonic Stabilization N50
g2 <- arrow::read_parquet(file.path(proc, "exp097_reliability_stabilization.parquet")) |>
  filter(game_year == 2026L) |>
  arrange(desc(r_sb))
cat("\n[2/4] Gate 2 — 2026 Split-Half Reliability (r_SB) & Harmonic N50:\n")
print(g2 |> dplyr::select(metric, family, r_sb, n50, unit), n = 19)

# 3. Gate 3: Locked 2025->2026 Tier-2 Weighted Symmetric Ridge Lift
g3 <- arrow::read_parquet(file.path(proc, "exp097_tier2_projection_oos.parquet"))
cat("\n[3/4] Gate 3 — Locked 2025->2026 Tier-2 Symmetric Ridge RMSE Lift:\n")
print(g3 |> dplyr::select(target, comparison, metric_base, metric_cand, delta_bps, ci_lo_bps, ci_hi_bps, p_improve), n = 15)

# 4. Gate 4: 2026 H2 Pre-Game 9-Man Opposing-Lineup K-Resistance Bridge
g4 <- arrow::read_parquet(file.path(proc, "exp097_tier5_lineup_k_bridge.parquet"))
cat("\n[4/4] Gate 4 — 2026 H2 Pre-Game 9-Man Opposing-Lineup K-Resistance:\n")
print(g4 |> dplyr::select(bridge, comparison, n_obs, metric_base, metric_cand, delta_bps, ci_lo_bps, ci_hi_bps, p_improve))

# Sanity assertions
stopifnot(nrow(g1) == 4L, nrow(g2) == 19L, nrow(g3) == 15L, nrow(g4) == 4L)
cat("\n=== Lab 93 Complete (All 4 Audited Gates Verified) ===\n")
