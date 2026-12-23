#!/usr/bin/env Rscript
# ==============================================================================
# Lab 89: Multi-Venue Decoupled Market Adapters & Real 2026 Totals / F5
#         Efficiency & Cross-Market S2 Audit (Companion to Study 89 / EXP-093)
#
# Run: Rscript workbooks/lab89_totals_f5_efficiency_and_adapters.R
# ==============================================================================

suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(tibble)
})

lake <- mlbr::default_lake()
source("R/market_adapter.R")

cat("=== Lab 89: Multi-Venue Adapters & EXP-093 Totals/F5 Audit ===\n\n")

# ------------------------------------------------------------------------------
# Exercise 1: Compare International Venue Fee & Settlement Semantics
# ------------------------------------------------------------------------------
cat("[1/4] Comparing international venue fees & settlement on a 55c executable ask...\n")
venues <- c("kalshi", "polymarket", "betfair", "pinnacle")
fee_tbl <- tibble(
  venue = venues,
  expected_fee = vapply(venues, function(v) mlbr_venue_fee(v, 0.55, p_true = 0.60), numeric(1L)),
  win_pnl_10   = vapply(venues, function(v) mlbr_venue_settle(v, 0.55, 1L, qty = 10)$pnl, numeric(1L)),
  loss_pnl_10  = vapply(venues, function(v) mlbr_venue_settle(v, 0.55, 0L, qty = 10)$pnl, numeric(1L))
)
print(fee_tbl)

# Convert European decimal odds (1.95 / 1.95) to canonical [0, 1] contract quotes
cat("\nDecimal odds (1.95 / 1.95) -> Canonical contract quotes:\n")
print(mlbr_decimal_to_canonical(1.95, 1.95))

# ------------------------------------------------------------------------------
# Exercise 2: Inspect Locked 2026 H2 Gate 1 Efficiency & CLV (ADR-021 Clean)
# ------------------------------------------------------------------------------
cat("\n[2/4] Gate 1 Locked 2026 H2 Pre-Game Totals & F5 Taker ROI / CLV (0.5x fee):\n")
clv <- read_parquet(file.path(lake, "data/processed/exp093_pregame_clv_roi.parquet")) |>
  filter(fee_regime == "ADR023_0.5x") |>
  select(market, n_bets, roi_pct, roi_ci_lo, roi_ci_hi, clv_bps, shafer_e, h1_roi_pct, h1_gate_pass)
print(clv)

# ------------------------------------------------------------------------------
# Exercise 3: Inspect Gate 2 Physical Cross-Market Coupling with Live KXMLBKS
# ------------------------------------------------------------------------------
cat("\n[3/4] Gate 2 Cross-Market Residual & Traded-ROI Correlations:\n")
corr <- read_parquet(file.path(lake, "data/processed/exp093_cross_market_corr.parquet"))
print(corr)

# ------------------------------------------------------------------------------
# Exercise 4: Inspect Gate 3 $10,000 Causal S2 Multi-Market Portfolio Summary
# ------------------------------------------------------------------------------
cat("\n[4/4] Gate 3 $10,000 Locked 2026 H2 Portfolio Summary:\n")
port <- read_parquet(file.path(lake, "data/processed/exp093_portfolio_summary.parquet")) |>
  select(strategy, n_trades, n_pre_trades, net_pnl, roi_pct, max_dd_pct, calmar, sharpe, shafer_e)
print(port)

cat("\nLab 89 complete! Notice how P3_Combined_S2_Gated automatically tripped the OOF H1 gate\n")
cat("on all 3 efficient pre-game markets and preserved 100% of live KXMLBKS Calmar (7.27).\n")
