#!/usr/bin/env Rscript
# ==============================================================================
# Lab 44: Real 2026 Kalshi KXMLBTOTAL Efficiency, Online EB Drift & Tape Audit
# Companion to Study 44 (EXP-044, ADR-042) — Aggregate outputs only (ADR-021)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(dplyr); library(ggplot2)
})

lake     <- mlbr::default_lake()
proc_dir <- file.path(lake, "data/processed")
eff_tbl  <- arrow::read_parquet(file.path(proc_dir, "kalshi_2026_totals_efficiency_audit.parquet"))
exec_tbl <- arrow::read_parquet(file.path(proc_dir, "kalshi_2026_totals_execution_audit.parquet"))

cat("\n=== Checkpoint 1: 2026 KXMLBTOTAL Efficiency & Online EB Drift ===\n")
print(eff_tbl, width = 140)

cat("\n=== Checkpoint 2: H12 (t0 - 12h) STRICT Filled Net ROI ===\n")
print(exec_tbl |> filter(regime == "STRICT") |>
        select(tier, n_orders, fill_rate_pct, clv_filled_c, as_gap_mid_c, roi_notional_pct, roi_filled_pct, roi_filled_lo_pct, roi_filled_hi_pct),
      width = 140)

p_lab44 <- ggplot(exec_tbl |> filter(regime == "STRICT"),
                  aes(x = factor(tier, levels = unique(tier)), y = roi_filled_pct)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed") +
  geom_errorbar(aes(ymin = roi_filled_lo_pct, ymax = roi_filled_hi_pct), width = 0.2, color = "#38bdf8", linewidth = 0.9) +
  geom_point(size = 3.6, color = "#10b981") +
  labs(title = "Lab 44: 2026 KXMLBTOTAL H12 STRICT Filled-Only Net ROI",
       subtitle = "-3.5c adverse selection flips notional +8% ROI to -2.8% to -3.0% STRICT filled",
       x = "Execution Tier", y = "STRICT Filled Net ROI (%)") +
  mlbr::theme_cyber()

mlbr::save_plot_assets(p_lab44, "lab44_totals_h12_strict_roi",
                       data = exec_tbl |> filter(regime == "STRICT"),
                       width = 10.0, height = 5.0, dir = file.path(lake, "models"))
cat("\nLab 44 complete.\n")
