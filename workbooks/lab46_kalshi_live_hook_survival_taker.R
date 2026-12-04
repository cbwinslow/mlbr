# ==============================================================================
# Lab 46: Live Hook-Hazard Survival & High-Conviction Taker Audit
# Companion to Study 46 (EXP-046 / SPEC-46 / ADR-044)
# ==============================================================================
library(mlbr)
library(arrow)
library(dplyr)

lake <- mlbr::default_lake()
proc_dir <- file.path(lake, "data", "processed")

cat("=== EXP-046 Model Skill Comparison (Locked 2026 Test) ===\n")
print(arrow::read_parquet(file.path(proc_dir, "kalshi_2026_live_hook_survival_model_skill.parquet")))

cat("\n=== EXP-046 Pre-Registered L4_Taker_Ask Policies (Dev & Locked Test) ===\n")
print(
  arrow::read_parquet(file.path(proc_dir, "kalshi_2026_live_hook_survival_taker_audit.parquet")) |>
    select(split, policy, n_orders, med_spread_c, mean_edge_c,
           taker_roi_pct, roi_lo_pct, roi_hi_pct, clv_c)
)
