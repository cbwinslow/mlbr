#!/usr/bin/env Rscript
# ==============================================================================
# Lab 52: Live KXMLBKS Lineup Pocket & Passive Maker Adverse-Selection Audit
# ==============================================================================
suppressPackageStartupMessages({ library(arrow); library(dplyr) })
lake <- Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")

abl <- read_parquet(file.path(lake, "data/gold/kalshi_2026_live_kprop_lineup_pocket_audit.parquet"))
mk  <- read_parquet(file.path(lake, "data/gold/kalshi_2026_live_maker_adverse_selection_audit.parquet"))

cat("=== Lab 52.1: Upcoming-Lineup Pocket Ablation (H2 Locked Test) ===\n")
print(abl |> select(model_id, brier, logloss, delta_logloss_vs_m2, t5_1c_roi, t5_no_1c_roi, next3_z))

cat("\n=== Lab 52.2: Passive Maker Fill Rate & Adverse Selection ===\n")
print(mk |> select(series, tier, fill_rule, fill_rate, adv_sel_pp, maker_roi, ci_lo, ci_hi, ac2_pass))

m4 <- abl |> filter(model_id == "M4_Plus_Next3Pocket")
m2 <- abl |> filter(model_id == "M2_WhiffPost_Base")
stopifnot(
  m4$logloss < m2$logloss - 0.001,
  m4$next3_z > 3.0,
  m4$t5_no_1c_roi > m2$t5_no_1c_roi,
  all(mk$adv_sel_pp < 0),
  all(!mk$ac2_pass[mk$series == "KXMLBTEAMTOTAL"])
)
cat("\nLab 52 verification checks: ALL PASSED.\n")
