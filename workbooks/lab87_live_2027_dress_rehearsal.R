#!/usr/bin/env Rscript
# ==============================================================================
# Lab 87: 2027 Live Feed-Lag, Orderbook Depth & S2 Portfolio Dress Rehearsal
# Companion to Study 87 (EXP-090 / ADR-090)
# ==============================================================================

suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

lake <- mlbr::default_lake()
cat("=== Lab 87: 2027 Live Dress Rehearsal (EXP-090) Interactive Code-Along ===\n")

# ------------------------------------------------------------------------------
# Section 1: Load ADR-021-Safe Gold Frontier Tables
# ------------------------------------------------------------------------------
lat_df   <- arrow::read_parquet(file.path(lake, "data/processed/exp090_latency_depth_frontier.parquet"))
depth_df <- arrow::read_parquet(file.path(lake, "data/processed/exp090_depth_capacity_summary.parquet"))
eq_df    <- arrow::read_parquet(file.path(lake, "data/processed/exp090_s2_bankroll_paths.parquet"))

cat("\n[1] Feed-Lag & IOC Slippage Frontier (Game-Clustered 95% CI, Canonical ADR-023 0.5x Fee):\n")
print(lat_df |> filter(delay_sec %in% c(0L, 5L, 30L, 60L)) |>
        select(delay_sec, slip_c, fill_rate_pct, taker_net_roi_pct, ci_lo_pct, ci_hi_pct))

# CHECKPOINT 1 (Mentor Question):
# Why does the 3c IOC curve cross zero at 15s-30s while 2c IOC remains strictly
# positive (ci_lo > 0) all the way out to 60s?

# ------------------------------------------------------------------------------
# Section 2: Quadrature Epistemic Shrinkage Verification (ADR-087)
# ------------------------------------------------------------------------------
quad_shrink <- function(edge, se = 0.025) ifelse(edge > 0, edge^2 / (edge^2 + se^2), 0)
cat("\n[2] ADR-087 Quadrature Epistemic Shrinkage Factors (se = 2.5c):\n")
for (e in c(0.02, 0.05, 0.08, 0.12)) {
  cat(sprintf("    edge = %4.1fc -> shrinkage = %.3f\n", 100 * e, quad_shrink(e)))
}

# CHECKPOINT 2 (Mentor Question):
# How does quadrature shrinkage edge^2 / (edge^2 + se^2) behave differently from
# a linear probability shift (p - 0.5*se) on marginal vs. high-conviction edges?

# ------------------------------------------------------------------------------
# Section 3: Orderbook Depth Capacity Frontier & Dark Cyber Plot
# ------------------------------------------------------------------------------
cat("\n[3] Orderbook Depth Capacity Frontier ($10k Causal S2 Bankroll, 20s Delay):\n")
print(depth_df |> select(base_slip_c, depth_cap, eff_slip_c, total_pnl_usd, net_roi_pct, max_dd_pct, calmar))

p_lab <- ggplot(depth_df, aes(x = factor(depth_cap), y = calmar, fill = factor(base_slip_c))) +
  geom_col(position = "dodge", width = 0.65, alpha = 0.9) +
  scale_fill_manual(values = c("1" = "#10b981", "2" = "#38bdf8"),
                    labels = c("1" = "1c Base IOC", "2" = "2c Base IOC")) +
  labs(
    title = "Lab 87: Calmar Ratio vs. Per-Signal Depth Cap (Q_max)",
    x = "Per-Signal Contract Cap (Q_max)", y = "Calmar Ratio (Return / |Max DD|)", fill = "Base IOC"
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
# Why does Q_max = 25 maximize Calmar (11.35 at 1c, 8.41 at 2c) while Q_max = 100
# generates more gross dollars but quadruples Max Drawdown?

cat("\n=== Lab 87 Complete ===\n")
