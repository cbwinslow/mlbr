#!/usr/bin/env Rscript
# ==============================================================================
# Lab 39: Dynamic ML v2 vs. Real 2026 Kalshi KXMLBGAME Prices
# Companion to Study 39 (EXP-039, ADR-037) — Aggregate outputs only (ADR-021)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(dplyr); library(ggplot2)
})

lake     <- mlbr::default_lake()
proc_dir <- file.path(lake, "data/processed")

info <- arrow::read_parquet(file.path(proc_dir, "ml_v2_kalshi_2026_info_audit.parquet"))
exec <- arrow::read_parquet(file.path(proc_dir, "ml_v2_kalshi_2026_execution_surface.parquet"))

cat("\n=== Checkpoint 1: 2026 KXMLBGAME Information Audit (n = 2,342 Test) ===\n")
print(info[, c("model", "ll_raw_q", "ll_raw_mod", "delta_raw_vs_g0_bps",
               "delta_BA_bps", "delta_BA_lo_bps", "delta_BA_hi_bps")], width = 135)

cat("\n=== Checkpoint 2: Real 2026 Execution Surface (1 Side/Game) ===\n")
print(exec, width = 135)

df_mk <- exec |> filter(policy == "Maker @ Mid (1 Side/Game)", model == "p_g2")
p_mk <- ggplot(df_mk, aes(x = markout_c, y = roi_pct)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed") +
  geom_ribbon(aes(ymin = roi_lo_pct, ymax = roi_hi_pct), fill = "#38bdf8", alpha = 0.18) +
  geom_line(color = "#38bdf8", linewidth = 1.1) +
  geom_point(color = "#f59e0b", size = 3.2) +
  labs(title = "Lab 39: Real 2026 Kalshi KXMLBGAME Maker @ Mid Markout Decay (G2 Refit)",
       subtitle = "Even at 0.0c markout, net ROI sits at -0.53%; honest live-capital refusal",
       x = "Adverse Selection Markout (cents)", y = "Net Realized ROI (%)") +
  mlbr::theme_cyber()

mlbr::save_plot_assets(p_mk, "lab39_ml_markout_decay",
                       data = df_mk, width = 10.0, height = 5.0,
                       dir = file.path(lake, "models"))
cat("\nLab 39 complete.\n")
