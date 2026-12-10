# ==============================================================================
# Lab 66: Unified Level 2 -> Level 4 Batting-Order & Bullpen Monte Carlo
#         Game Validation (EXP-066)
# ==============================================================================
# Interactive code-along companion to Study 66.
# Run in RStudio Server or via:
#   MLBR_LAKE_ROOT=/mnt/storage/Rprojects/mlbr Rscript workbooks/lab66_unified_monte_carlo_game_validation.R

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
})

if (file.exists("pkg/mlbr/DESCRIPTION")) {
  pkgload::load_all("pkg/mlbr", quiet = TRUE)
} else {
  library(mlbr)
}

lake <- default_lake()
proc <- file.path(lake, "data", "processed")

# ------------------------------------------------------------------------------
# Checkpoint 1: Inspect the 5-Layer Locked 2026 Ablation Ladder
# ------------------------------------------------------------------------------
abl <- read_parquet(file.path(proc, "exp066_mc_ablation_summary.parquet"))
cat("\n=== Checkpoint 1: Locked 2026 5-Layer Ablation Summary (2,429 Games) ===\n")
print(abl %>% select(model, ml_hfa_logloss, ml_auc, ml_cal_slope, tot_rmse, sp_k_rmse, sp_k_o55_auc))

# ------------------------------------------------------------------------------
# Checkpoint 2: Simulate a Live Matchup Slate with mlbr::mlbr_simulate_slate()
# ------------------------------------------------------------------------------
cat("\n=== Checkpoint 2: Live Coherent Multi-Market Game Simulation ===\n")
mk_lu <- function(tm, k_base) {
  LineupSpec(
    team = tm,
    batters = lapply(1:9, function(i) BatterProfile(name = paste0(tm, "_", i), k_rate = k_base))
  )
}
ace_vs_contact <- list(list(
  game_id = "DEMO_ACE_VS_CONTACT",
  away_sp = PitcherProfile(name = "ACE_SP", hand = "R", k_rate = 0.30, bb_rate = 0.06,
                           hr_rate = 0.024, mean_bf = 25, hook_sd = 3.5, sd_k_rate = 0.020),
  home_sp = PitcherProfile(name = "AVG_SP", hand = "L", k_rate = 0.21, bb_rate = 0.09,
                           hr_rate = 0.034, mean_bf = 22, hook_sd = 4.2, sd_k_rate = 0.022),
  away_bp = PitcherProfile(name = "AWY_BP", k_rate = 0.25),
  home_bp = PitcherProfile(name = "HOM_BP", k_rate = 0.23),
  away_lineup = mk_lu("AWY", 0.21),
  home_lineup = mk_lu("HOM", 0.25),
  config = SimConfig(n_sims = 1000L, seed = 2026066L, propagate_uncertainty = TRUE)
))
print(mlbr_simulate_slate(ace_vs_contact, cores = 1L))

# ------------------------------------------------------------------------------
# Checkpoint 3: Audit Locked 2026 Game Predictions & Starter K Calibration
# ------------------------------------------------------------------------------
preds <- read_parquet(file.path(proc, "exp066_mc_game_predictions_2026.parquet"))
cat("\n=== Checkpoint 3: 2026 Joint Calibration Audit ===\n")
cat(sprintf("Games: %d | Mean Obs Total: %.3f vs Mean Sim Total: %.3f\n",
            nrow(preds), mean(preds$total_runs), mean(preds$mean_total)))
cat(sprintf("Mean Obs Home SP K: %.3f vs Sim: %.3f | Away SP K: %.3f vs Sim: %.3f\n",
            mean(preds$home_sp_k), mean(preds$mean_home_sp_k),
            mean(preds$away_sp_k), mean(preds$mean_away_sp_k)))

cat("\nLab 66 complete.\n")
