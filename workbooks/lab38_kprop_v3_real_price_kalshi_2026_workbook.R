#!/usr/bin/env Rscript
# ==============================================================================
# Lab 38: Frozen v3 K-Prop Stack vs. Real 2026 Kalshi KXMLBKS Prices
# Companion to Study 38 (EXP-038, ADR-036) — Aggregate outputs only (ADR-021)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(dplyr); library(ggplot2)
})

lake     <- mlbr::default_lake()
proc_dir <- file.path(lake, "data/processed")

info <- arrow::read_parquet(file.path(proc_dir, "kprop_v3_kalshi_2026_info_audit.parquet"))
exec <- arrow::read_parquet(file.path(proc_dir, "kprop_v3_kalshi_2026_execution_surface.parquet"))

# --- CHECKPOINT 1: Raw Model Upgrade (AC1) & Incremental Info (AC2) -----------
cat("\n=== Checkpoint 1: 2026 KXMLBKS Information Audit (n = 15,226 Test) ===\n")
print(info[, c("model", "ll_raw_q", "ll_raw_mod", "delta_raw_vs_k0_bps",
               "bias_pp", "delta_BA_bps", "delta_BA_lo_bps", "delta_BA_hi_bps")], width = 135)

# --- CHECKPOINT 2: Real-Price Execution Surface (AC3 & P2 Single-Rung Proof) --
cat("\n=== Checkpoint 2: Real 2026 Execution Surface (Taker vs. Maker @ Mid) ===\n")
print(exec, width = 135)

# --- CHECKPOINT 3: Markout Decay Curve (Maker @ Mid P2 Single-Rung) -----------
df_mk <- exec |> filter(policy == "Maker @ Mid (P2 Single-Rung)", model == "p_k2")
p_mk <- ggplot(df_mk, aes(x = markout_c, y = roi_pct)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed") +
  geom_ribbon(aes(ymin = roi_lo_pct, ymax = roi_hi_pct), fill = "#38bdf8", alpha = 0.18) +
  geom_line(color = "#38bdf8", linewidth = 1.1) +
  geom_point(color = "#10b981", size = 3.2) +
  labs(title = "Lab 38: Real 2026 Kalshi KXMLBKS Maker @ Mid Markout Decay (P2 Single-Rung)",
       subtitle = "Break-even adverse selection sits near ~0.9c; 95% date-bootstrap ribbon spans zero",
       x = "Adverse Selection Markout (cents)", y = "Net Realized ROI (%)") +
  mlbr::theme_cyber()

mlbr::save_plot_assets(p_mk, "lab38_markout_decay_curve",
                       data = df_mk, width = 10.0, height = 5.0,
                       dir = file.path(lake, "models"))
cat("\nLab 38 complete.\n")
