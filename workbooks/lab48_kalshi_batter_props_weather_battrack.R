# ==============================================================================
# Lab 48: Open-Meteo Ballpark Weather Physics, KB 2507_01238 Bat-Tracking Intent
#         & Real-Tape 2026 Kalshi Batter Props Audit Workbench
# Companion to Study 48 (EXP-048 / SPEC-48 / ADR-046)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(dplyr)
})

lake <- mlbr::default_lake()
skill <- arrow::read_parquet(file.path(lake, "data/gold/kalshi_2026_batter_props_model_skill.parquet"))
exec  <- arrow::read_parquet(file.path(lake, "data/gold/kalshi_2026_batter_props_execution_audit.parquet"))

cat("=== 1. 2026 Batter Props Calibration Skill (Phys+KB vs Base & Market) ===\n")
print(skill |> dplyr::select(series, split, n_quotes, med_spread, ll_base, ll_phys, ll_mkt, d_phys_vs_base_bps, d_phys_vs_mkt_bps))

cat("\n=== 2. Locked Test Pre-Game Taker Execution (+0c Slippage, Exact 7% Fees) ===\n")
print(exec |>
  dplyr::filter(split == "test", slippage_cents == 0L, policy %in% c("All_Quotes", "Edge4c_Spr6c", "Edge6c_Spr6c", "Edge8c_Spr6c")) |>
  dplyr::select(series, policy, n_trades, net_roi_pct, ci_lo_pct, ci_hi_pct))
