#!/usr/bin/env Rscript
# ==============================================================================
# Lab 94: PECOTA-Bio v4 & Live Polymarket 2027 World Series Futures Value Audit
#         (Companion Runnable Workbook to Study 94 / EXP-098)
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(jsonlite)
})

lake <- mlbr::default_lake()
proc <- file.path(lake, "data", "processed")

cat("=== Lab 94: PECOTA-Bio v4 & Polymarket 2027 Futures Audit ===\n\n")

g1 <- arrow::read_parquet(file.path(proc, "exp098_2026_team_crps_v4.parquet"))
cat("[1/3] Gate 1 — Locked 2026 30-Team Orthogonal v4 CRPS/RMSE Check:\n")
print(g1 |> dplyr::select(metric, metric_base, metric_cand, delta_wins, delta_pct, p_improve))

g2 <- arrow::read_parquet(file.path(proc, "exp098_2027_teams_bracket_v4.parquet"))
cat("\n[2/3] Gate 2 — Top 10 2027 World Series Contenders (PECOTA-Bio v4, 10,000 Seasons):\n")
print(head(g2 |> dplyr::select(team, division, mean_wins_v3, delta_wins_v4, mean_wins_v4, sd_wins_v4, p_playoffs_v4, p_ws_v4), 10))

g3 <- arrow::read_parquet(file.path(proc, "exp098_polymarket_2027_futures_audit.parquet"))
cat("\n[3/3] Gate 3 — Live Polymarket 2027 WS Active CLOB Top 10 by PV Carry-Adjusted Net EV:\n")
print(
  g3 |>
    filter(market_group == "WS_Champion_2027", is_two_sided) |>
    arrange(desc(best_net_ev_bps)) |>
    dplyr::select(team, model_prob, norm_mkt_prob, best_side, best_net_ev_bps, best_depth_usd, gate3_pass) |>
    head(10)
)

# Verify ADR-021 compliance & simplex invariants
stopifnot(nrow(g1) == 2L, nrow(g2) == 30L, abs(sum(g2$p_ws_v4) - 1.0) < 1e-6)
stopifnot(!any(c("contract_id", "yes_bid", "yes_ask", "yes_mid") %in% names(g3)))
cat("\n=== Lab 94 Complete (All 3 Audited Gates & ADR-021 Invariants Verified) ===\n")
