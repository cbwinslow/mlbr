#!/usr/bin/env Rscript
# ==============================================================================
# Lab 86: PECOTA-Bio v3 — Unified 2027 Projections, Proper CRPS & 12-Team Bracket
# Companion to Study 86 (EXP-089 / ADR-089)
# ==============================================================================

suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

lake <- mlbr::default_lake()
cat("=== Lab 86: PECOTA-Bio v3 (EXP-089) Interactive Code-Along ===\n")

# ------------------------------------------------------------------------------
# Section 1: Load Audited Gold Artifacts from EXP-089
# ------------------------------------------------------------------------------
oos_df   <- arrow::read_parquet(file.path(lake, "data/processed/exp089_pecota_bio_v3_oos_benchmark.parquet"))
bt_df    <- arrow::read_parquet(file.path(lake, "data/processed/exp089_2026_team_backtest_summary.parquet"))
teams_27 <- arrow::read_parquet(file.path(lake, "data/processed/exp089_pecota_bio_v3_2027_teams_bracket.parquet"))

cat("\n[1] Expanding-Window OOS Player Benchmarks (4,000-rep Player-Clustered Bootstrap):\n")
print(oos_df |> select(domain, model, n_oos, delta_rmse_bps, ci_lo_bps, ci_hi_bps, p_improve))

# CHECKPOINT 1 (Mentor Question):
# Why did M1b_PECOTA_Bio_v3 achieve -124.2 bps on Pitcher HR/BF and -316.3 bps on
# Batter ISO, while Pitcher FIP was a smaller directional -27.2 bps?
# Hint: Compare the signal-to-noise ratio of HR/BF and Bat-Speed ISO vs. 3-outcome FIP.

# ------------------------------------------------------------------------------
# Section 2: Exact Empirical CRPS Verification (First-Principles Math)
# ------------------------------------------------------------------------------
emp_crps <- function(w_sim, y) {
  w_s <- sort(as.numeric(w_sim))
  n <- length(w_s)
  mean(abs(w_s - y)) - sum((2 * seq_len(n) - n - 1) * w_s) / (n * n)
}

# Sanity check on a 2-point uniform draw {0, 1} with y = 0.5 (exact CRPS = 0.25)
stopifnot(abs(emp_crps(c(0, 1), 0.5) - 0.25) < 1e-12)
cat("\n[2] Exact Empirical CRPS Sanity Check PASSED (emp_crps(c(0, 1), 0.5) = 0.25).\n")
cat("    Locked 2026 30-Team Pre-Season Backtest (Common Random Numbers):\n")
print(bt_df)

# CHECKPOINT 2 (Mentor Question):
# Why is CRPS strictly superior to RMSE alone when evaluating 162-game win-total
# distributions, and why did we use Common Random Numbers across M0 and M1?

# ------------------------------------------------------------------------------
# Section 3: Top 10 2027 Contenders & Dark Cyber Visualization
# ------------------------------------------------------------------------------
cat("\n[3] Top 10 2027 MLB Teams (PECOTA-Bio v3 + C99 pa_v3, 10,000 Seasons):\n")
print(teams_27 |>
        select(team, division, mean_wins, wins_073, delta_wins_vs_073, p_playoffs, p_ws) |>
        slice_head(n = 10L))

p_lab <- ggplot(teams_27 |> slice_head(n = 12L),
                aes(x = reorder(team, mean_wins), y = mean_wins, fill = delta_wins_vs_073 > 0)) +
  geom_col(width = 0.65, alpha = 0.9) +
  geom_errorbar(aes(ymin = p10_wins, ymax = p90_wins), width = 0.22, color = "#e2e8f0") +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#10b981", "FALSE" = "#38bdf8"),
                    labels = c("TRUE" = "Up vs EXP-073", "FALSE" = "Down vs EXP-073")) +
  labs(
    title = "Lab 86: Top 12 2027 MLB Teams (PECOTA-Bio v3, 10th-90th Percentile)",
    x = NULL, y = "Projected 2027 Wins", fill = "Shift vs EXP-073"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.background = element_rect(fill = "#090d16", color = NA),
    panel.background = element_rect(fill = "#111827", color = NA),
    panel.grid.major = element_line(color = "#1e293b"),
    text = element_text(color = "#e2e8f0"),
    axis.text = element_text(color = "#cbd5e1"),
    plot.title = element_text(color = "#38bdf8", face = "bold")
  )

# CHECKPOINT 3 (Mentor Question):
# Why did LAD drop -4.5 W (98.1 -> 93.6 W) from EXP-073 to EXP-089 while still
# holding the #1 World Series probability (23.9%) under exact seed-based LCS HFA?

cat("\n=== Lab 86 Complete ===\n")
