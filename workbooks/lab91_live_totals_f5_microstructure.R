# ==============================================================================
# Lab 91: Live In-Game KXMLBTOTAL & KXMLBF5TOTAL Microstructure & S2 Audit
# Companion to Study 91 (EXP-095 / ADR-095)
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

lake <- mlbr::default_lake()
proc <- file.path(lake, "data", "processed")

# 1. Load ADR-021-clean Gold Parquets from EXP-095
scoring <- arrow::read_parquet(file.path(proc, "exp095_live_totals_scoring.parquet"))
bias    <- arrow::read_parquet(file.path(proc, "exp095_overreaction_bias.parquet"))
phase   <- arrow::read_parquet(file.path(proc, "exp095_phase_bias.parquet"))
exec    <- arrow::read_parquet(file.path(proc, "exp095_live_totals_exec_roi.parquet"))
corr    <- arrow::read_parquet(file.path(proc, "exp095_cross_market_corr.parquet"))
port    <- arrow::read_parquet(file.path(proc, "exp095_portfolio_summary.parquet"))
equity  <- arrow::read_parquet(file.path(proc, "exp095_portfolio_equity.parquet"))

# 2. Gate 1A: Calibration vs Same-Info-Set Kalshi_Live_Mid
cat("\n=== Gate 1A: Locked 2026 H2 Calibration vs Kalshi_Live_Mid ===\n")
print(scoring |> select(market, model, n_quotes_h2, ll_kalshi_bench, ll_model, diff_ll_bps, ci_lo_bps, ci_hi_bps, ece_kalshi, ece_model))

# 3. Gate 1B: Quote-Lag Under-Reaction at t=0 vs t+20s
cat("\n=== Gate 1B: Mid Bias vs Executable Over Edge (t=0 vs t+20s) ===\n")
print(bias |> select(market, runs_bucket, n_quotes, mid_bias_bps, mid_bias_20s_bps, exec_over_edge_bps, exec_over_edge_20s_bps, mean_spread_bps))

# 4. Gate 2: Deduplicated 20s-Delay 1c IOC Taker ROI (0.5x Fee)
cat("\n=== Gate 2: 20s-Delay 1c IOC Taker ROI & H1 OOF Gate ===\n")
print(exec |> filter(fee_mult == 0.5, slip_c == 1L) |>
        select(market, model, sleeve, edge_min_c, n_filled, fill_rate_pct, roi_pct, roi_ci_lo, roi_ci_hi, shafer_e, h1_oof_roi_pct, h1_gate_pass))

# 5. Gate 3: $10,000 Locked H2 S2 Portfolio & Cross-Market Correlation
cat("\n=== Gate 3: $10,000 H2 S2 Portfolio (Strict t=0 Kelly Sizing) ===\n")
print(port)
cat("\n=== Cross-Market Traded PnL Correlation vs Live KXMLBKS ===\n")
print(corr)

# 6. Verify ADR-021 Public-Export Redaction Invariant
for (nm in c("scoring", "bias", "phase", "exec", "corr", "port", "equity")) {
  df <- get(nm)
  bad <- intersect(names(df), c("ticker", "contract_id", "yes_bid", "yes_ask", "bid0", "ask0", "mid0"))
  stopifnot(length(bad) == 0L)
}
cat("\n[OK] All 7 EXP-095 Gold Parquets passed ADR-021 public-export hygiene check.\n")

# 7. Reload Saved Dark Cyber ggplot Asset (.rds) Without Re-Querying DuckDB
p_bias <- readRDS(file.path("models", "fig_95_overreaction_bias.rds"))
print(p_bias)
