# ==============================================================================
# Lab 92: Live In-Game KXMLBGAME (Moneyline) Win-Expectancy & S2 Audit
# Companion to Study 92 (EXP-096 / ADR-096)
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

lake <- mlbr::default_lake()
proc <- file.path(lake, "data", "processed")

# 1. Load ADR-021-clean Gold Parquets from EXP-096
scoring <- arrow::read_parquet(file.path(proc, "exp096_live_ml_scoring.parquet"))
swing   <- arrow::read_parquet(file.path(proc, "exp096_swing_bias.parquet"))
lev     <- arrow::read_parquet(file.path(proc, "exp096_leverage_bias.parquet"))
exec    <- arrow::read_parquet(file.path(proc, "exp096_live_ml_exec_roi.parquet"))
corr    <- arrow::read_parquet(file.path(proc, "exp096_cross_market_corr.parquet"))
port    <- arrow::read_parquet(file.path(proc, "exp096_portfolio_summary.parquet"))
equity  <- arrow::read_parquet(file.path(proc, "exp096_portfolio_equity.parquet"))

# 2. Gate 1A: Locked 2026 H2 Calibration vs Same-Info-Set Kalshi_Live_Mid
cat("\n=== Gate 1A: Locked 2026 H2 Calibration vs Kalshi_Live_Mid ===\n")
print(scoring |> select(market, model, n_quotes_h2, ll_kalshi_bench, ll_model, diff_ll_bps, ci_lo_bps, ci_hi_bps, ece_kalshi, ece_model))

# 3. Gate 1B & 1C: Scoring-Swing & Leverage Regime Bias (t=0 vs t+20s)
cat("\n=== Gate 1B: Scoring-Swing Bias (t=0 vs t+20s) ===\n")
print(swing |> select(swing_bucket, n_quotes, mid_bias_bps, mid_bias_20s_bps, exec_home_edge_20s_bps, exec_away_edge_20s_bps, mean_spread_bps))
cat("\n=== Gate 1C: Leverage Regime Bias ===\n")
print(lev)

# 4. Gate 2: Deduplicated 20s-Delay 1c IOC Taker ROI (0.5x Fee)
cat("\n=== Gate 2: 20s-Delay 1c IOC Taker ROI & H1 OOF Gate ===\n")
print(exec |> filter(fee_mult == 0.5, slip_c == 1L) |>
        select(model, sleeve, edge_min_c, n_filled, fill_rate_pct, roi_pct, roi_ci_lo, roi_ci_hi, shafer_e, h1_oof_roi_pct, h1_gate_pass))

# 5. Gate 3: $10,000 Locked H2 S2 Portfolio & Cross-Market Correlation
cat("\n=== Gate 3: $10,000 H2 S2 Portfolio (Strict t=0 Ordering & Kelly Sizing) ===\n")
print(port)
cat("\n=== Cross-Market Traded PnL Correlation vs Live KXMLBKS ===\n")
print(corr)

# 6. Verify ADR-021 Public-Export Redaction Invariant
for (nm in c("scoring", "swing", "lev", "exec", "corr", "port", "equity")) {
  df <- get(nm)
  bad <- intersect(names(df), c("ticker", "contract_id", "yes_bid", "yes_ask", "bid0", "ask0", "mid0"))
  stopifnot(length(bad) == 0L)
}
cat("\n[OK] All 7 EXP-096 Gold Parquets passed ADR-021 public-export hygiene check.\n")

# 7. Reload Saved Dark Cyber ggplot Asset (.rds) Without Re-Querying DuckDB
p_swing <- readRDS(file.path("models", "fig_96_swing_bias.rds"))
print(p_swing)
