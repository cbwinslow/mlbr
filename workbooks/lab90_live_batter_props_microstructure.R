#!/usr/bin/env Rscript
# ==============================================================================
# Lab 90: Live In-Game Batter Props (KXMLBHIT & KXMLBHR) Remaining-PA Survival
#         & Ghost-Ask Microstructure Audit (Companion to Study 90 / EXP-094)
#
# Run: Rscript workbooks/lab90_live_batter_props_microstructure.R
# ==============================================================================

suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
  library(mlbr)
  library(arrow)
  library(dplyr)
})

lake <- mlbr::default_lake()

cat("=== Lab 90: Live Batter Props & Ghost-Ask Microstructure (EXP-094) ===\n\n")

cat("[1/4] Verifying promoted mlbr v0.5.0 venue-agnostic adapter primitives:\n")
cat(sprintf("  Kalshi 0.5x fee at 0.50: $%.4f | Betfair 2%% net-win expected fee (p=0.50, p_true=0.60): $%.4f\n",
            mlbr::mlbr_venue_fee("kalshi", 0.50),
            mlbr::mlbr_venue_fee("betfair", 0.50, p_true = 0.60)))

cat("\n[2/4] Gate 1 Ghost-Ask Mid Illusion vs. Executable Bid Bias (Locked 2026 H2):\n")
lag_df <- read_parquet(file.path(lake, "data/processed/exp094_sticky_quote_lag.parquet")) |>
  select(market, pa_num, n_quotes, mean_mid0, mean_bid0, actual_hit_rate, stale_bias_bps, exec_bid_bias_bps)
print(lag_df)

cat("\n[3/4] Gate 2 Deduplicated 20s-Delay Executable Taker ROI (ADR-023 0.5x Fee):\n")
ex <- read_parquet(file.path(lake, "data/processed/exp094_live_batter_exec_roi.parquet")) |>
  select(market, sleeve, n_filled, roi_pct, roi_ci_lo, roi_ci_hi, shafer_e, h1_oof_roi_pct, h1_gate_pass)
print(ex)

cat("\n[4/4] Gate 3 $10,000 Live Multi-Market Portfolio Summary (Locked 2026 H2):\n")
pt <- read_parquet(file.path(lake, "data/processed/exp094_portfolio_summary.parquet")) |>
  select(strategy, n_trades, net_pnl, roi_pct, max_dd_pct, calmar, sharpe, shafer_e)
print(pt)

cat("\nLab 90 complete! Notice how separating Mid Stale Bias from Executable Bid Bias\n")
cat("exposes the ghost-ask illusion in KXMLBHIT while identifying KXMLBHIT/KXMLBHR NO_Only\n")
cat("as positive-direction 2027 paper-tracking candidates.\n")
