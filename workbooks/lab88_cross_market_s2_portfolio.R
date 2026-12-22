#!/usr/bin/env Rscript
# ==============================================================================
# Lab 88: Cross-Market S2 Portfolio — Real Kalshi Pre-Game Moneyline Efficiency
#         & Live K-Prop Diversification (EXP-091)
#
# Companion Study: site/analyses/88_cross_market_s2_portfolio.qmd
# Spec:            specs/91_cross_market_s2_portfolio.md
#
# Run interactively in RStudio Server or via:
#   Rscript workbooks/lab88_cross_market_s2_portfolio.R
# ==============================================================================

.libPaths(c("/mnt/storage/R/library", .libPaths()))
suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

lake <- mlbr::default_lake()
cat("=== Lab 88: Cross-Market S2 Portfolio Audit (EXP-091) ===\n")

# ------------------------------------------------------------------------------
# Checkpoint 1: Inspect Gate 1 — Real KXMLBGAME Proper Scoring & CLV
# ------------------------------------------------------------------------------
scoring <- arrow::read_parquet(file.path(lake, "data/processed/exp091_kxmlbgame_scoring.parquet"))
clv     <- arrow::read_parquet(file.path(lake, "data/processed/exp091_kxmlbgame_clv_roi.parquet"))

cat("\n[Checkpoint 1] Locked 2026 H2 KXMLBGAME Proper Scoring (n = 1,108 games):\n")
print(scoring |> select(model, log_loss, delta_ll_vs_close, delta_ll_ci_lo, delta_ll_ci_hi, brier, ece))

cat("\n[Checkpoint 1b] Executable KXMLBGAME CLV & Net ROI (1c IOC):\n")
print(clv |> select(quote_window, fee_schedule, min_edge_pct, n_bets, mean_clv_bps, net_roi_pct, ci_lo_pct, ci_hi_pct))

# Exercise 1: Verify that Kalshi_Close_1m beats Sim_v4_CVAP with 95% CI strictly > 0
cvap_row <- scoring |> filter(model == "Sim_v4_CVAP")
stopifnot(cvap_row$delta_ll_ci_lo > 0)
cat(sprintf("  -> Verified: Sim_v4_CVAP trails Kalshi Close by +%.1f bps [+%.1f, +%.1f bps].\n",
            10000 * cvap_row$delta_ll_vs_close, 10000 * cvap_row$delta_ll_ci_lo, 10000 * cvap_row$delta_ll_ci_hi))

# ------------------------------------------------------------------------------
# Checkpoint 2: Inspect Gate 2 — Signed Cross-Market Correlation
# ------------------------------------------------------------------------------
corr <- arrow::read_parquet(file.path(lake, "data/processed/exp091_cross_market_corr.parquet"))
cat("\n[Checkpoint 2] Empirical KXMLBGAME vs. KXMLBKS Correlation:\n")
print(corr)

# Exercise 2: Verify the signed pitcher-team residual coupling is significantly negative
signed_row <- corr |> filter(scope == "Same_Game_PitcherTeam_Win_vs_KUnder")
stopifnot(signed_row$ci_hi < 0)
cat(sprintf("  -> Verified: Signed starter K-Under vs team win residual r = %+.4f [%+.3f, %+.3f].\n",
            signed_row$pearson_r, signed_row$ci_lo, signed_row$ci_hi))

# ------------------------------------------------------------------------------
# Checkpoint 3: Inspect Gate 3 — Unified $10,000 Causal S2 Portfolio
# ------------------------------------------------------------------------------
port <- arrow::read_parquet(file.path(lake, "data/processed/exp091_portfolio_summary.parquet"))
eq   <- arrow::read_parquet(file.path(lake, "data/processed/exp091_portfolio_equity.parquet"))

cat("\n[Checkpoint 3] Locked H2 $10,000 Causal S2 Portfolio Comparison:\n")
print(port |> select(portfolio, n_orders, net_pnl, net_roi_pct, max_dd_pct, calmar, sharpe_ann))

# Exercise 3: Confirm P3_Combined_S2_Gated dominates P2_Combined_Naive on Calmar & PnL
p2 <- port |> filter(portfolio == "P2_Combined_Naive")
p3 <- port |> filter(portfolio == "P3_Combined_S2_Gated")
stopifnot(p3$net_pnl > p2$net_pnl, p3$calmar > p2$calmar)
cat(sprintf("  -> Verified: Gated S2 beats Naive Combined by +$%.0f PnL and +%.2f Calmar.\n",
            p3$net_pnl - p2$net_pnl, p3$calmar - p2$calmar))

# Quick Dark Cyber visualization of portfolio equity curves
p_eq <- ggplot(eq, aes(x = game_date, y = equity, color = portfolio)) +
  geom_hline(yintercept = 10000, linetype = "dotted", color = "#64748b") +
  geom_line(linewidth = 1.0) +
  scale_color_manual(values = c(
    "P0_ML_Only" = "#f43f5e", "P1_KProp_Only" = "#38bdf8",
    "P2_Combined_Naive" = "#f59e0b", "P3_Combined_S2_Gated" = "#10b981"
  )) +
  labs(title = "Lab 88: Causal S2 Portfolio Equity (H2 2026)",
       x = "Game Date", y = "Equity ($)", color = "Portfolio") +
  theme_minimal() +
  theme(plot.background = element_rect(fill = "#090d16", color = NA),
        panel.background = element_rect(fill = "#111827", color = NA),
        text = element_text(color = "#e2e8f0"))

cat("\nLab 88 complete! Run print(p_eq) in RStudio to view the Dark Cyber equity curve.\n")
