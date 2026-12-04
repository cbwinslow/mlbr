#!/usr/bin/env Rscript
# ==============================================================================
# Lab 42: Morning-Open (t0 - 12h) Passive Maker Fill-Rate & Adverse-Selection Audit
# Companion to Study 42 (EXP-042, ADR-040) — Aggregate outputs only (ADR-021)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(dplyr); library(ggplot2)
})

lake     <- mlbr::default_lake()
proc_dir <- file.path(lake, "data/processed")
audit    <- arrow::read_parquet(file.path(proc_dir, "kalshi_2026_morning_open_fill_rate_audit.parquet"))

test_strict <- audit |> filter(window == "test", regime == "STRICT")

cat("\n=== Checkpoint 1: Locked 2026 Test STRICT Fill Rate, Adverse Selection & Net ROI ===\n")
print(
  test_strict |>
    select(tier, n_orders, fill_rate_pct, med_ttf_min, clv_filled_c, clv_unfilled_c,
           as_gap_mid_c, roi_notional_pct, roi_filled_pct, roi_filled_lo_pct, roi_filled_hi_pct, ev_per_order_c),
  width = 140
)

tier_levels <- c("L1_Maker_Bid", "L2_Maker_Mid", "L3_Maker_Improve1c", "L4_Taker_Ask")
p_lab42 <- ggplot(test_strict |> mutate(tier_f = factor(tier, levels = tier_levels)),
                  aes(x = tier_f, y = roi_filled_pct)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed") +
  geom_errorbar(aes(ymin = roi_filled_lo_pct, ymax = roi_filled_hi_pct), width = 0.22, color = "#38bdf8", linewidth = 0.9) +
  geom_point(size = 3.8, color = "#10b981") +
  labs(title = "Lab 42: Real-Tape STRICT Filled-Only Net ROI by Execution Tier (2026 Test)",
       subtitle = "Strict t0-12h causal audit: -5.0c adverse selection turns all passive tiers negative (-1.95% to -5.18%)",
       x = "Execution Tier (t0 - 12h)", y = "Filled-Only Net ROI (%)") +
  mlbr::theme_cyber()

mlbr::save_plot_assets(p_lab42, "lab42_morning_open_strict_filled_roi",
                       data = test_strict, width = 10.0, height = 5.0,
                       dir = file.path(lake, "models"))
cat("\nLab 42 complete.\n")
