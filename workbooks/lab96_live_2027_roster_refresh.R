#!/usr/bin/env Rscript
# ==============================================================================
# Lab 96: Live 2026-2027 Offseason 40-Man Roster & Transactions Refresh +
#         PECOTA-Bio v4 Bracket & Polymarket CLOB Re-Audit
#         (Companion Runnable Workbook to Study 96 / EXP-100)
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(jsonlite)
})

lake <- mlbr::default_lake()
proc <- file.path(lake, "data", "processed")

cat("=== Lab 96: Live 2027 Offseason Roster Refresh & Bracket Rescore ===\n\n")

p_live <- arrow::read_parquet(file.path(proc, "exp100_2027_players_live_rosters.parquet"))
b_live <- arrow::read_parquet(file.path(proc, "exp100_2027_teams_bracket_live.parquet"))
pm_chk <- arrow::read_parquet(file.path(proc, "exp100_polymarket_2027_live_recheck.parquet"))

cat("[1/3] Gate 1 — Live 2027 40-Man Roster Status Breakdown:\n")
print(p_live |> count(role, roster_status))

cat("\n[2/3] Gate 2 — Top 10 2027 World Series Contenders (CRN 10,000 Seasons, S_Moves_Only):\n")
print(
  b_live |>
    arrange(desc(p_ws_moves)) |>
    dplyr::select(team, division, mean_wins_base, delta_wins_moves, mean_wins_moves,
                  fa_exposure_wins, p_playoffs_moves, p_ws_moves, delta_ws_moves_bps) |>
    head(10)
)

cat("\n[3/3] Gate 3 — Live Polymarket 2027 WS Active CLOB Re-Check (ADR-021 Binned):\n")
print(
  pm_chk |>
    filter(market_group == "WS_Champion_2027", is_two_sided) |>
    arrange(desc(best_net_ev_bin_bps)) |>
    dplyr::select(team, best_side, best_net_ev_bin_bps, best_depth_bin_usd, gate3_pass) |>
    head(10)
)

# Verify Gate 1 zero-sum, Gate 2 simplex, and ADR-021 non-invertibility invariants
stopifnot(
  nrow(b_live) == 30L,
  abs(sum(b_live$delta_wins_moves))  < 1e-9,
  abs(sum(b_live$delta_wins_full40)) < 1e-9,
  abs(sum(b_live$p_ws_moves) - 1.0)  < 1e-6,
  !any(c("contract_id", "yes_bid", "yes_ask", "yes_mid", "kelly_full", "model_prob", "norm_mkt_prob") %in% names(pm_chk))
)
cat("\n=== Lab 96 Complete (All 3 Audited Gates & ADR-021 Invariants Verified) ===\n")
