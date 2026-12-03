# ==============================================================================
# mlbr Lab 28: Paper-Trading Settlement, Markout Audit & Bankroll Drawdown
# Companion to Study 28 (EXP-028 / ADR-026)
# Run directly in RStudio Server or via:
#   Rscript workbooks/lab28_paper_trading_settlement_markout_workbook.R
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
})

lake <- mlbr::default_lake()
cat("=== mlbr Lab 28: Paper-Trading Settlement, Markout & Drawdown Audit ===\n")

# ------------------------------------------------------------------------------
# Exercise 1: Run mlbr::score_paper_ledger() on a Synthetic Mini-Slate
# ------------------------------------------------------------------------------
cat("\n--- Exercise 1: Unit Audit of mlbr::score_paper_ledger() ---\n")
mini <- tibble(
  game_date  = as.Date(c("2027-04-01", "2027-04-02", "2027-04-03", "2027-04-04")),
  p_model    = c(0.62, 0.58, 0.34, 0.51),
  q_baseline = c(0.50, 0.50, 0.45, 0.50),
  outcome    = c(1L,   0L,   0L,   1L),
  series     = c("KXMLBKS", "KXMLBKS", "KXMLBKS", "KXMLBGAME")
)
mini_sc <- mlbr::score_paper_ledger(mini, min_edge = 0.025, spread_cents = 2L,
                                    as_haircut_cents = 0.5, contracts = 100L,
                                    start_bankroll = 10000)
print(as_tibble(mini_sc$summary) |> mutate(across(where(is.numeric), ~ round(.x, 4))))

# ------------------------------------------------------------------------------
# Exercise 2: Inspect Full-Season 2025 Replay Settlement Summary
# ------------------------------------------------------------------------------
cat("\n--- Exercise 2: Full-Season 2025 Replay Equity & Max Drawdown ---\n")
sum25 <- arrow::read_parquet(file.path(lake, "data/processed/paper_settlement_summary_2025.parquet"))
print(
  as_tibble(sum25) |>
    transmute(market_lbl, role, n_settled, n_trades,
              brier_m = round(brier_model, 5), ll_m = round(ll_model, 5),
              net_pnl = round(net_pnl, 1), roi_pct = round(net_roi_pct, 2),
              max_dd_pct = round(max_dd_pct, 2))
)

# ------------------------------------------------------------------------------
# Exercise 3: Adverse-Selection Markout Break-Even Curve (95% Bootstrap CIs)
# ------------------------------------------------------------------------------
cat("\n--- Exercise 3: Maker Markout Sensitivity (95% Date-Block Bootstrap CI) ---\n")
mk25 <- arrow::read_parquet(file.path(lake, "data/processed/paper_settlement_markout_ci_2025.parquet"))
print(
  as_tibble(mk25) |>
    filter(as_haircut_cents %in% c(0.0, 0.5, 1.0, 1.5, 2.0, 2.5)) |>
    transmute(market_lbl, as_c = as_haircut_cents, n_trades,
              roi_pct = round(roi_point, 2),
              ci95_lo = round(roi_lo95, 2), ci95_hi = round(roi_hi95, 2)),
  n = 20
)

cat("\n*** LAB 28 COMPLETE: Paper-Trading Settlement & Markout Audit Verified ***\n")
