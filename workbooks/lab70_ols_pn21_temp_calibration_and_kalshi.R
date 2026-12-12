#!/usr/bin/env Rscript
# ==============================================================================
# Lab 70: Strictly Causal 2025-Fit Temperature Calibration, OLS PitchNet v2.1
#         Bridge & Real-Price 2026 Kalshi KXMLBGAME Efficiency Audit
# Companion to Study 70 (EXP-070 / ADR-069)
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(dplyr)
  library(arrow)
})

lake <- default_lake()
out_dir <- file.path(lake, "data", "processed")
cat("=== Lab 70: 2025-Fit Temperature Calibration & Real-Price Kalshi Audit ===\n")

# ------------------------------------------------------------------------------
# Exercise 1: Inspect Strictly 2025-Fit Temperature & Stack Parameters
# ------------------------------------------------------------------------------
cal_params <- read_parquet(file.path(out_dir, "exp070_2025_calibration_params.parquet"))
cat("\nStrictly 2025-Fit Calibration & Hybrid Stack Parameters (n = 2,430 games):\n")
print(as.data.frame(cal_params))

# ------------------------------------------------------------------------------
# Exercise 2: Verify Locked 2026 Out-of-Sample Calibration & LogLoss Ladder
# ------------------------------------------------------------------------------
oos26 <- read_parquet(file.path(out_dir, "exp070_tempcal_and_ols_pn21_2026.parquet"))
cat("\nLocked 2026 Full-Season Evaluation (n = 2,429 games, Zero 2026 Tuning):\n")
print(as.data.frame(oos26 %>% select(arm, ml_ll, delta_bps_vs_e0, p_lt_0_vs_e0, ml_auc, cal_slope, ece)))

# ------------------------------------------------------------------------------
# Exercise 3: Inspect Aggregated Real-Price 2026 Kalshi KXMLBGAME Audit (ADR-021)
# ------------------------------------------------------------------------------
kal_audit <- read_parquet(file.path(out_dir, "exp070_kalshi_2026_audit.parquet"))
cat("\nReal-Price 2026 Kalshi KXMLBGAME Test Audit (n = 2,276 Test Contracts):\n")
print(as.data.frame(kal_audit))

# ------------------------------------------------------------------------------
# Exercise 4: Apply 2025-Fit Temperature Scaling to a Live C99 Simulation
# ------------------------------------------------------------------------------
sp_home <- PitcherProfile(name = "Ace_Home", hand = "R", k_rate = 0.29, bb_rate = 0.055, hr_rate = 0.024, mean_bf = 24)
sp_away <- PitcherProfile(name = "BackEnd_Away", hand = "R", k_rate = 0.19, bb_rate = 0.090, hr_rate = 0.038, mean_bf = 20)
lu_avg  <- LineupSpec(team = "MLB", batters = replicate(9, BatterProfile(), simplify = FALSE))

sim <- GameSimulator$new(lu_avg, lu_avg, sp_away, sp_home,
                         config = SimConfig(n_sims = 4000L, seed = 70L, tto_fatigue = TRUE))
res <- sim$simulate()

b_temp <- cal_params$beta_mc[cal_params$model == "D2_TempCal25"]
p_raw_hfa <- stats::plogis(stats::qlogis(res$p_home_win) + 0.138)
p_temp_cal <- stats::plogis(0.138 + b_temp * stats::qlogis(res$p_home_win))

cat(sprintf("\nLive C99 Demo (4,000 games): Raw HFA P(Home) = %.4f -> Temp-Calibrated (beta=%.3f) P(Home) = %.4f\n",
            p_raw_hfa, b_temp, p_temp_cal))
cat("=== Lab 70 Complete ===\n")
