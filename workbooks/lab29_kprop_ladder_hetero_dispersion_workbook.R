# ==============================================================================
# mlbr Lab 29: Multi-Threshold Strikeout Ladder (4+ to 9+ K) & Dispersion Audit
# Companion to Study 29 (EXP-029 / ADR-027)
# Run directly in RStudio Server or via:
#   Rscript workbooks/lab29_kprop_ladder_hetero_dispersion_workbook.R
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
})

lake <- mlbr::default_lake()
cat("=== mlbr Lab 29: Multi-Threshold K-Prop Ladder & Dispersion Calibration ===\n")

# ------------------------------------------------------------------------------
# Exercise 1: Generate Exact Monotonic 4+ to 9+ K Ladders for 3 Starter Archetypes
# ------------------------------------------------------------------------------
cat("\n--- Exercise 1: Exact Monotonic KXMLBKS Ladder (mlbr::kalshi_k_ladder_probs) ---\n")
arch <- tibble(
  archetype = c("Opener / Post-IL Leash", "Mid-Rotation Starter", "Power Ace (Skubal/Skenes)"),
  mu_so     = c(3.2, 5.2, 7.6),
  theta     = c(25.0, 136.67, 136.67)
)
lmat <- mlbr::kalshi_k_ladder_probs(arch$mu_so, theta = arch$theta, thresholds = 4:9)
print(bind_cols(arch, as_tibble(round(100 * lmat, 1))))

# ------------------------------------------------------------------------------
# Exercise 2: Inspect Locked 2025 OOS Dispersion Family Ablation (29,154 Rungs)
# ------------------------------------------------------------------------------
cat("\n--- Exercise 2: Locked 2025 OOS Count NLL, RPS & 6-Rung Ladder Brier ---\n")
ab <- arrow::read_parquet(file.path(lake, "data/processed/kprop_ladder_dispersion_ablation_2025.parquet"))
print(
  as_tibble(ab) |>
    transmute(model, n_starts, nll = round(count_nll, 5), rps = round(rps, 5),
              ladder_brier = round(mean_ladder_brier, 5),
              ladder_ll = round(mean_ladder_ll, 5),
              max_bias_pp = round(max_abs_bias_pp, 2))
)

# ------------------------------------------------------------------------------
# Exercise 3: Per-Threshold Calibration Across 4+ to 9+ K
# ------------------------------------------------------------------------------
cat("\n--- Exercise 3: Per-Rung Calibration Bias (M1_Global_NegBin vs M3_Hetero_Disp_NegBin) ---\n")
thr <- arrow::read_parquet(file.path(lake, "data/processed/kprop_ladder_threshold_calibration_2025.parquet"))
print(
  as_tibble(thr) |>
    filter(model %in% c("M1_Global_NegBin", "M3_Hetero_Disp_NegBin")) |>
    transmute(model, rung = paste0(threshold, "+ K"),
              realized_pct = round(realized_pct, 2),
              pred_pct = round(pred_pct, 2),
              bias_pp = round(bias_pp, 2),
              brier = round(brier, 5)),
  n = 20
)

cat("\n*** LAB 29 COMPLETE: Multi-Threshold K-Prop Ladder & Dispersion Verified ***\n")
