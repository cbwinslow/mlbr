#!/usr/bin/env Rscript
# ==============================================================================
# Lab 40: v4 K-Prop Stack (Live Pitch-Count Leash & 2024-25 Refit) vs. Kalshi
# Companion to Study 40 (EXP-040, ADR-038) — Aggregate outputs only (ADR-021)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(dplyr); library(ggplot2)
})

lake     <- mlbr::default_lake()
proc_dir <- file.path(lake, "data/processed")

info <- arrow::read_parquet(file.path(proc_dir, "kprop_v4_kalshi_2026_info_audit.parquet"))
exec <- arrow::read_parquet(file.path(proc_dir, "kprop_v4_kalshi_2026_execution_surface.parquet"))

cat("\n=== Checkpoint 1: 4-Generation K-Prop Progression (2026 Test, n = 15,226) ===\n")
print(info[, c("model", "ll_raw_q", "ll_raw_mod", "delta_raw_vs_v3_bps",
               "delta_raw_lo_bps", "delta_raw_hi_bps", "bias_pp", "delta_BA_bps")], width = 140)

cat("\n=== Checkpoint 2: Real 2026 Execution Surface ===\n")
print(exec, width = 140)

p_prog <- ggplot(info, aes(x = reorder(model, -ll_raw_mod), y = ll_raw_mod)) +
  geom_hline(yintercept = info$ll_raw_q[1], color = "#10b981", linetype = "dashed", linewidth = 0.8) +
  geom_col(fill = "#38bdf8", width = 0.58, alpha = 0.9) +
  geom_text(aes(label = sprintf("%.5f (bias %+.2f pp)", ll_raw_mod, bias_pp)),
            hjust = -0.08, color = "#e2e8f0", size = 3.2) +
  coord_flip(ylim = c(0.47, 0.518)) +
  labs(title = "Lab 40: K-Prop v1 -> v3 -> v4 Progression vs. Real 2026 Kalshi q (Green Dashed)",
       x = NULL, y = "2026 Test Binary Log-Loss") +
  mlbr::theme_cyber()

mlbr::save_plot_assets(p_prog, "lab40_kprop_v4_progression",
                       data = info, width = 10.6, height = 4.8,
                       dir = file.path(lake, "models"))
cat("\nLab 40 complete.\n")
