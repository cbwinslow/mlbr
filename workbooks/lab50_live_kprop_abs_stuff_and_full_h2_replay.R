# ==============================================================================
# Lab 50: Live KXMLBKS ABS + Causal Stuff/Command Ablation & Full-H2 Paper Replay
# ==============================================================================
# Companion Work-Along Script for Study 50 (EXP-050 / SPEC-50 / ADR-048)
# Run from the repository root: Rscript workbooks/lab50_live_kprop_abs_stuff_and_full_h2_replay.R

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

lake <- Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")

# 1. Load aggregate-only Gold Parquets produced by EXP-050 (ADR-021 compliant)
ablation <- read_parquet(file.path(lake, "data/gold/kalshi_2026_live_kprop_ablation_audit.parquet"))
replay   <- read_parquet(file.path(lake, "data/gold/kalshi_2026_live_kprop_full_h2_replay_summary.parquet"))
equity   <- read_parquet(file.path(lake, "data/gold/kalshi_2026_live_kprop_full_h2_daily_equity.parquet"))

cat("=== 1. Model Ablation Ladder (H2 Locked Test, T5 +1c Slippage) ===\n")
print(ablation |> select(model_id, brier, logloss, delta_logloss_vs_m0,
                         t5_1c_n_orders, t5_1c_roi_pct, delta_roi_vs_m0_pp,
                         t5_1c_end_bank, passes_ac1_gate))

cat("\n=== 2. Full-H2 Production Paper-Trader Replay Summary ===\n")
print(replay |> select(strategy, slippage_c, n_orders, roi_pct, boot_ci_lo, boot_ci_hi,
                       end_bankroll_usd, max_drawdown_pct, h2_sharpe, calmar_ratio))

# 3. Verify Exact Order-Level Kalshi Taker Fee Formula vs Unit Rounding
cat("\n=== 3. Exact Order-Level Kalshi Taker Fee Verification ===\n")
p_eff <- 0.55
n_c   <- 80L
fee_exact <- mlbr::kalshi_taker_fee(p_eff, multiplier = 0.5, contracts = n_c, round_up = TRUE)
fee_naive <- n_c * mlbr::kalshi_taker_fee(p_eff, multiplier = 0.5, contracts = 1L, round_up = TRUE)
cat(sprintf("80 contracts @ $0.55 | Exact order fee = $%.2f vs Naive per-contract rounding = $%.2f (overcharge = $%.2f)\n",
            fee_exact, fee_naive, fee_naive - fee_exact))

# 4. Reproduce Daily Drawdown & Equity Summary for +1c Slippage
cat("\n=== 4. Full-H2 Daily Equity Extremes (+1c Slippage) ===\n")
eq_sum <- equity |>
  group_by(strategy) |>
  summarise(
    active_days  = n(),
    total_filled = sum(n_filled),
    total_halted = sum(n_halted_cap),
    end_bankroll = last(eod_bankroll),
    max_dd_pct   = 100 * min(drawdown_pct),
    .groups = "drop"
  )
print(eq_sum)