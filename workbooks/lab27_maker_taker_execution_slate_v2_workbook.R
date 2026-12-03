# ==============================================================================
# mlbr Lab 27: Kalshi Maker vs. Taker Execution Surface & Daily Slate v2
# Companion to Study 27 (EXP-027 / ADR-025)
# Run directly in RStudio Server or via:
#   Rscript workbooks/lab27_maker_taker_execution_slate_v2_workbook.R
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
})

lake <- mlbr::default_lake()
cat("=== mlbr Lab 27: Kalshi Maker vs. Taker Execution & Daily Slate v2 ===\n")

# ------------------------------------------------------------------------------
# Exercise 1: Exact Kalshi Taker vs. Maker Fees & Breakeven Probabilities
# ------------------------------------------------------------------------------
cat("\n--- Exercise 1: Kalshi Fee & Breakeven Schedule (100 Contracts) ---\n")
prices <- c(0.25, 0.40, 0.50, 0.60, 0.75)
fee_tbl <- tibble(
  mid_c = prices * 100,
  taker_fee_c = mlbr::kalshi_taker_fee(prices, multiplier = 0.5, contracts = 100L),
  game_maker_fee_c = mlbr::kalshi_maker_fee(prices, multiplier = 0.5, maker_ratio = 0.25, contracts = 100L),
  kprop_maker_fee_c = mlbr::kalshi_maker_fee(prices, multiplier = 0.5, maker_ratio = 0.00, contracts = 100L),
  be_taker_pct = round(100 * mlbr::kalshi_breakeven_prob(prices, role = "taker", multiplier = 0.5, contracts = 100L), 2),
  be_game_maker_pct = round(100 * mlbr::kalshi_breakeven_prob(prices, role = "maker", multiplier = 0.5, maker_ratio = 0.25, contracts = 100L), 2),
  be_kprop_maker_pct = round(100 * mlbr::kalshi_breakeven_prob(prices, role = "maker", multiplier = 0.5, maker_ratio = 0.00, contracts = 100L), 2)
)
print(fee_tbl)

# ------------------------------------------------------------------------------
# Exercise 2: Inspect the Saved Breakeven Edge Hurdle Surface
# ------------------------------------------------------------------------------
cat("\n--- Exercise 2: 4c-Spread Breakeven Edge Hurdles at 50c Mid-Price ---\n")
surf <- arrow::read_parquet(file.path(lake, "data/processed/kalshi_maker_taker_breakeven_surface.parquet"))
print(
  surf |>
    filter(abs(mid_price - 0.50) < 1e-9, spread_cents == 4L) |>
    transmute(series, role, exec_c = round(exec_price * 100, 1),
              fee_c = round(fee_per_contract * 100, 2),
              hurdle_vs_mid_c = round(edge_hurdle_cents, 2))
)

# ------------------------------------------------------------------------------
# Exercise 3: 2025 OOS v2 Information Edge — Taker vs. Maker Across Haircuts
# ------------------------------------------------------------------------------
cat("\n--- Exercise 3: Locked 2025 OOS Execution Ablation (2c Spread) ---\n")
ab <- arrow::read_parquet(file.path(lake, "data/processed/slate_v2_execution_ablation_2025.parquet"))
print(
  as_tibble(ab) |>
    filter(spread_cents == 2L, as_haircut_cents %in% c(0.0, 0.5, 1.0)) |>
    transmute(regime, exec_role, as_c = as_haircut_cents, n_trades, net_roi_pct = round(net_roi_pct, 2)),
  n = 30
)

# ------------------------------------------------------------------------------
# Exercise 4: Inspect Saved Paper-Trading Ledger Schema (Zero-Lookahead 2027)
# ------------------------------------------------------------------------------
led_path <- file.path(lake, "data/processed/paper_ledger/paper_ledger_2025.parquet")
if (file.exists(led_path)) {
  cat("\n--- Exercise 4: Paper-Trading Ledger Sample (2025-07-04) ---\n")
  led <- arrow::read_parquet(led_path)
  print(
    led |>
      transmute(game_date, matchup = paste0(away_team, "@", home_team),
                p_ml_v2 = round(p_home_ml_v2, 3),
                ml_tk_c = kalshi_ml_taker_max_c, ml_mk_c = kalshi_ml_maker_max_c,
                home_sp, k_mk_c = kalshi_k_maker_max_c) |>
      head(8)
  )
}

cat("\n*** LAB 27 COMPLETE: Maker vs. Taker Execution & Daily Slate v2 Verified ***\n")
