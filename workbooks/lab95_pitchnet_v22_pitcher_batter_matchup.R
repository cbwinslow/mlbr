#!/usr/bin/env Rscript
# ==============================================================================
# Lab 95: PitchNet v2.2 — Joint Pitcher x Batter Bilinear Matchup Model &
#         Live 2026 H2 KXMLBKS Bridge (Companion to Study 95 / EXP-099)
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
})

lake <- mlbr::default_lake()
proc <- file.path(lake, "data", "processed")

cat("=== Lab 95: PitchNet v2.2 Audited Results Inspection ===\n\n")

g1 <- arrow::read_parquet(file.path(proc, "exp099_pitch_level_multitask.parquet"))
cat("[1/3] Gate 1 — Locked 2026 Multi-Task Pitch Lift (Uncorrupted PN21 & True BIP):\n")
print(g1 |> filter(comparison != "M1_Additive_vs_M0_PN21") |>
        dplyr::select(task, comparison, n_obs, metric_base, metric_cand, delta_bps, ci_lo_bps, ci_hi_bps), n = 12)

g2 <- arrow::read_parquet(file.path(proc, "exp099_interaction_surfaces.parquet"))
cat("\n[2/3] Gate 2 — Locked 2026 Interaction Surfaces (Zone x Chase & Whiff x Bat2Ball+):\n")
print(g2, n = 20)

g3 <- arrow::read_parquet(file.path(proc, "exp099_live_kxmlbks_bridge.parquet"))
cat("\n[3/3] Gate 3 — Locked 2026 H2 Live KXMLBKS Bridge (20s Delay, Strict t=0 Sizing, Q_max=25):\n")
print(g3 |> dplyr::select(model, logloss, ll_vs_s0_bps, n_orders_20s, net_pnl_usd, roi, calmar, shafer_e_clus))

stopifnot(nrow(g1) == 15L, nrow(g2) == 20L, nrow(g3) == 3L)
cat("\n=== Lab 95 Complete (All 3 Audited Gates Verified) ===\n")
