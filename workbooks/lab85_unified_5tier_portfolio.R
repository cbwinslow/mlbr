#!/usr/bin/env Rscript
# workbooks/lab85_unified_5tier_portfolio.R
# Companion Lab for Study 85 (EXP-087): Unified 5-Tier Correlated Multi-Market Portfolio
# Inspects H1 5x5 correlation matrix, 3-regime H2 portfolio summary, and demos mlbr_correlated_kelly().

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
})

lake <- mlbr::default_lake()
proc <- file.path(lake, "data", "processed")

cat("=== 1. Empirical 2026 H1 5x5 Within-Game Outcome Correlation Matrix ===\n")
cm <- arrow::read_parquet(file.path(proc, "exp087_5tier_corr_matrix_h1.parquet"))
print(cm |> filter(market_1 != market_2) |> arrange(desc(abs(corr))) |> head(10))

cat("\n=== 2. Locked 2026 H2 3-Regime Portfolio Summary (Synthetic -105 Benchmark) ===\n")
sm <- arrow::read_parquet(file.path(proc, "exp087_5tier_portfolio_summary_h2.parquet"))
print(sm |> select(regime, strategy, n_bets, total_return_pct, max_drawdown_pct,
                   dd_reduction_vs_s0_pct, sharpe_ann, log_calmar, shafer_e_clus), n = 15)

cat("\n=== 3. Interactive Demo: mlbr_correlated_kelly() Stake Deflation on Total O8.5 + F5 O4.5 ===\n")
f_ind <- c(Home_ML = 0.02, Total_O85 = 0.03, F5_O45 = 0.03, SP_K = 0.00, SP_Outs = 0.00)
C <- diag(5)
C[2, 3] <- C[3, 2] <- 0.539
f_corr <- mlbr::mlbr_correlated_kelly(f_ind, C, max_game_exposure = 0.05)
print(tibble(market = names(f_ind), indep_kelly = f_ind, corr_kelly = round(f_corr, 4)))
