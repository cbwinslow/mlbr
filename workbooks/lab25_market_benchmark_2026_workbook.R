#!/usr/bin/env Rscript
# ==============================================================================
# Lab 25: 2026 Real-Price Kalshi Market Benchmark & Fee Microstructure
#         (EXP-025 Companion Workbook — Strictly Aggregate, ADR-021 Compliant)
# ==============================================================================
suppressPackageStartupMessages({
  library(DBI)
  library(duckdb)
  library(arrow)
  library(dplyr)
  library(ggplot2)
  library(mlbr)
})

cat("=== Lab 25: 2026 Real-Price Kalshi Market Benchmark (EXP-025) ===\n")
lake <- mlbr::default_lake()
con  <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB'"))

# ------------------------------------------------------------------------------
# CHECKPOINT 1: First-Principles Kalshi Quadratic Taker Fee Verification
# ------------------------------------------------------------------------------
# Kalshi MLB series (KXMLBGAME, KXMLBKS) use fee_multiplier M = 0.5:
#   fee = ceiling(100 * M * 0.07 * C * P * (1 - P)) / 100
p_grid <- c(0.10, 0.25, 0.50, 0.75, 0.90)
fee_100 <- mlbr::kalshi_taker_fee(p_grid, multiplier = 0.5, contracts = 100L, round_up = TRUE)
fee_1   <- mlbr::kalshi_taker_fee(p_grid, multiplier = 0.5, contracts = 1L, round_up = FALSE)
print(data.frame(price = p_grid, per_contract_raw = round(fee_1, 5), per_100_rounded = fee_100))
stopifnot(abs(fee_100[3] - 0.88) < 1e-9, abs(fee_1[1] - fee_1[5]) < 1e-9)
cat("CHECKPOINT 1 PASS: Kalshi quadratic taker fee symmetry & cent round-up verified.\n")

# ------------------------------------------------------------------------------
# CHECKPOINT 2: DuckDB Audit of Locked Jul 1+ Final Test Information Comparison
# ------------------------------------------------------------------------------
p_info <- file.path(lake, "data/processed/market_benchmark_final_test_summary_2026.parquet")
info_df <- DBI::dbGetQuery(con, sprintf("
  SELECT market, n_markets, n_dates,
         ROUND(ll_raw_q, 5) AS ll_raw_q,
         ROUND(ll_raw_mod, 5) AS ll_raw_mod,
         ROUND(ll_A_recal_q, 5) AS ll_A,
         ROUND(ll_B_q_plus_mod, 5) AS ll_B,
         ROUND(delta_ll_B_minus_A, 5) AS dLL_B_minus_A
  FROM read_parquet('%s')
", p_info))
print(info_df, row.names = FALSE)
stopifnot(nrow(info_df) == 3L, all(info_df$dLL_B_minus_A > 0))
cat("CHECKPOINT 2 PASS: Locked Jul 1+ Final Test confirms neither frozen model beats recalibrated Kalshi q.\n")

# ------------------------------------------------------------------------------
# CHECKPOINT 3: Dark Cyber Diagnostic Chart — Fee-Adjusted ROI Sweep (Jul 1+)
# ------------------------------------------------------------------------------
p_prof <- file.path(lake, "data/processed/market_benchmark_final_test_profit_sweep_2026.parquet")
prof_df <- arrow::read_parquet(p_prof) |>
  filter(market %in% c("KXMLBGAME (all spreads)", "KXMLBKS (all spreads)"), !is.na(roi_on_cost))

p_diag <- ggplot(prof_df, aes(x = 100 * edge_thr, y = 100 * roi_on_cost, color = market)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#f43f5e", linewidth = 0.8) +
  geom_errorbar(aes(ymin = 100 * roi_lo95, ymax = 100 * roi_hi95), width = 0.25, alpha = 0.7) +
  geom_line(linewidth = 1.0) +
  geom_point(size = 3.0) +
  scale_color_manual(values = c("KXMLBGAME (all spreads)" = "#10b981", "KXMLBKS (all spreads)" = "#38bdf8"),
                     name = "Kalshi Series") +
  labs(
    title = "Lab 25 Diagnostic: Locked Jul 1+ Flat-Stake ROI After Kalshi Taker Fees",
    subtitle = "95% game-date block-bootstrap intervals straddle zero across all thresholds (Spec 25 verdict: REJECTED)",
    x = "Edge Threshold (cents)", y = "Flat-Stake ROI (%)"
  ) +
  mlbr::theme_cyber(base_size = 11)

out_png <- file.path(lake, "models/lab25_kalshi_roi_diagnostic.png")
ggsave(out_png, p_diag, width = 10.5, height = 5.5, dpi = 300, bg = "#090d16")
stopifnot(file.exists(out_png))
cat(sprintf("CHECKPOINT 3 PASS: Saved Dark Cyber diagnostic chart -> %s\n", out_png))
