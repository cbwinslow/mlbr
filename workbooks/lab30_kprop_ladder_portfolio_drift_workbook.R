# ==============================================================================
# mlbr Student Work-Along Lab 30 (Companion to Study 30 / EXP-030)
# Topic: Correlated Multi-Rung K-Ladder Portfolio Sizing & Online Drift Tracker
# Run in RStudio Server or via:
#   Rscript workbooks/lab30_kprop_ladder_portfolio_drift_workbook.R
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
})

lake <- mlbr::default_lake()
proc_dir <- file.path(lake, "data/processed")

cat("=== Lab 30: Correlated K-Ladder Sizing & Online Drift Calibration ===\n\n")

# --- Checkpoint 1: Inspect Locked 2025 OOS Online Drift Ablation --------------
drift_ab <- arrow::read_parquet(file.path(proc_dir, "kprop_ladder_drift_ablation_2025.parquet"))
cat("[1] Online Causal Drift Calibration Ablation (Locked 2025 OOS, 4,859 starts):\n")
print(as_tibble(drift_ab))

# --- Checkpoint 2: Inspect Multi-Rung Portfolio Sizing Backtest ---------------
port_ab <- arrow::read_parquet(file.path(proc_dir, "kprop_ladder_portfolio_backtest_2025.parquet"))
cat("\n[2] Correlated K-Ladder Portfolio Sizing Backtest (182 Game Dates, Maker @ Mid):\n")
print(as_tibble(port_ab))

# --- Checkpoint 3: Interactive Nested-Covariance Sizing Exercise --------------
cat("\n[3] Hands-On Nested-Covariance Sizing (mlbr::kalshi_k_ladder_kelly):\n")
p_strider <- as.numeric(mlbr::kalshi_k_ladder_probs(mu = 6.55, theta = 268.0, thresholds = 4:9))
# Suppose Kalshi underprices 5+ and 6+ K by 7 cents each
q_kalshi <- p_strider
q_kalshi[2:3] <- q_kalshi[2:3] - 0.07

alloc_naive <- mlbr::kalshi_k_ladder_kelly(p_strider, q_kalshi, mode = "indep_naive", max_starter_frac = 0.10)
alloc_mv    <- mlbr::kalshi_k_ladder_kelly(p_strider, q_kalshi, mode = "joint_mv",    max_starter_frac = 0.10)
alloc_best  <- mlbr::kalshi_k_ladder_kelly(p_strider, q_kalshi, mode = "best_single", max_starter_frac = 0.10)

comp <- tibble(
  Rung        = paste0(4:9, "+ K"),
  Model_Prob  = round(100 * p_strider, 1),
  Market_Mid  = round(100 * q_kalshi, 1),
  Indep_Naive = round(100 * alloc_naive$stake_frac, 2),
  Joint_MV    = round(100 * alloc_mv$stake_frac, 2),
  Best_Single = round(100 * alloc_best$stake_frac, 2)
)
print(comp)
cat(sprintf("Total Bankroll Allocated: Indep_Naive = %.2f%% | Joint_MV = %.2f%% | Best_Single = %.2f%%\n",
            sum(comp$Indep_Naive), sum(comp$Joint_MV), sum(comp$Best_Single)))

# --- Checkpoint 4: Inspect Saved Dark Cyber Plot Asset ------------------------
rds_path <- file.path(lake, "models/klp30_02_correlated_ladder_equity.rds")
if (file.exists(rds_path)) {
  p_obj <- readRDS(rds_path)
  cat(sprintf("\n[4] Reloaded Dark Cyber ggplot asset (%s, %.2f MB) cleanly.\n",
              basename(rds_path), file.info(rds_path)$size / 1e6))
}
cat("\n*** Lab 30 Completed Successfully ***\n")
