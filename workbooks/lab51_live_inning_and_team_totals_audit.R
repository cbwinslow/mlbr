#!/usr/bin/env Rscript
# ==============================================================================
# Lab 51: Live Inning-Level & Team-Total Markets Microstructure & Transfer Audit
# ==============================================================================
# Work-along reproduction of Study 51 (EXP-051 / ADR-049) using published
# ADR-021 aggregate Gold Parquets only.
# ==============================================================================

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

lake <- Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")

micro <- read_parquet(file.path(lake, "data/gold/kalshi_2026_live_inning_team_microstructure.parquet"))
prof  <- read_parquet(file.path(lake, "data/gold/kalshi_2026_live_teamtotal_inning_profile.parquet"))
aud   <- read_parquet(file.path(lake, "data/gold/kalshi_2026_live_teamtotal_transfer_audit.parquet"))

cat("=== Lab 51.1: 4-Series Microstructure Liquidity Gate (AC1) ===\n")
print(micro |> select(series, n_markets_total, med_spread_c, share_le_6c, med_mkt_vol, passes_ac1_liquidity))

cat("\n=== Lab 51.2: KXMLBTEAMTOTAL Pre-Game vs. Live Inning Profile (AC2) ===\n")
print(prof |> select(phase, n_quotes, med_spread_c, kalshi_brier, kalshi_logloss, yes_bias))

cat("\n=== Lab 51.3: H2 Locked Test KXMLBTEAMTOTAL Transfer Audit (AC3) ===\n")
print(aud |> select(tier, slippage_c, n_bets, roi, ci_lo, ci_hi, delta_logloss, ac3_pass))

# Verify Goldilocks gate invariants
stopifnot(
  micro$passes_ac1_liquidity[micro$series == "KXMLBKS"],
  micro$passes_ac1_liquidity[micro$series == "KXMLBTEAMTOTAL"],
  !micro$passes_ac1_liquidity[micro$series == "KXMLBINNINGTOTAL"],
  !micro$passes_ac1_liquidity[micro$series == "KXMLBINNINGWIN"],
  all(!aud$ac3_pass)
)
cat("\nLab 51 verification checks: ALL PASSED.\n")
