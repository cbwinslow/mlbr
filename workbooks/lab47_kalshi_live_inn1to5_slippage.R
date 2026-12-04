# ==============================================================================
# Lab 47: Live In-Game KXMLBKS Innings 1-5 Hook-Hazard Survival, Bullpen
#         Workload, Deduplicated 1-Strike Slippage & Fractional Kelly Workbench
# Companion to Study 47 (EXP-047 / SPEC-47 / ADR-045)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(dplyr); library(ggplot2)
})

lake <- mlbr::default_lake()
skill <- arrow::read_parquet(file.path(lake, "data/gold/kalshi_2026_live_inn1to5_model_skill.parquet"))
audit <- arrow::read_parquet(file.path(lake, "data/gold/kalshi_2026_live_inn1to5_slippage_audit.parquet"))
kelly <- arrow::read_parquet(file.path(lake, "data/gold/kalshi_2026_live_inn1to5_kelly_curve.parquet"))

cat("=== 1. Innings 1-5 Model Calibration & Hook-Hazard Skill ===\n")
print(skill |> dplyr::select(split, inning_bucket, hook_rate_pct, hook_bss, ll_v2, d_v2_vs_base_bps, d_v2_vs_kb1_bps))

cat("\n=== 2. Deduplicated 1-Strike T5_TightSpread_6c Slippage & Liquidity Stress ===\n")
print(audit |>
  dplyr::filter(strategy == "T5_TightSpread_6c", dedup_mode == "dedup_1strike", inning_bucket == "I=1:5") |>
  dplyr::select(split, liquidity_tier, slippage_cents, n_trades, net_roi_pct, ci_lo_pct, ci_hi_pct))

cat("\n=== 3. Fractional Kelly Bankroll & Max-Drawdown Frontier (Locked Test) ===\n")
k_sum <- kelly |>
  dplyr::group_by(kelly_frac, slippage_cents) |>
  dplyr::summarise(
    final_bankroll = dplyr::last(bankroll),
    cum_ret_pct    = 100 * (dplyr::last(bankroll) - 1),
    max_dd_pct     = min(max_dd_day_pct),
    .groups = "drop"
  )
print(k_sum)
