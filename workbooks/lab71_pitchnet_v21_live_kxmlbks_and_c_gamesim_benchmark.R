#!/usr/bin/env Rscript
# ==============================================================================
# Lab 71: PitchNet v2.1 Silver Telemetry + C99 GameSimulator v2 Priors on
#         Real-Price 2026 Kalshi KXMLBKS Markets & mlbr v0.2.1 Calibration
# Companion to Study 71 (EXP-071 / ADR-070)
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(dplyr)
  library(arrow)
})

lake <- default_lake()
out_dir <- file.path(lake, "data", "processed")
cat("=== Lab 71: Live KXMLBKS Unified Benchmark & mlbr v0.2.1 Calibration ===\n")

# ------------------------------------------------------------------------------
# Exercise 1: Inspect Locked H2 2026 Live KXMLBKS Results (n = 50,710 Quotes)
# ------------------------------------------------------------------------------
live_tbl <- read_parquet(file.path(out_dir, "exp071_live_kxmlbks_h2_2026.parquet"))
cat("\nLocked H2 2026 Live KXMLBKS Benchmark (T5 NO-Only, 1c Slippage):\n")
print(as.data.frame(live_tbl %>% select(arm, mod_ll, delta_bps_vs_k0, p_lt_0_vs_k0,
                                        t5_orders, t5_net_pnl_usd, t5_roi_pct, t5_max_dd_pct)))

# ------------------------------------------------------------------------------
# Exercise 2: Inspect Pre-Game 2026 Kalshi KXMLBKS Over 5.5 K C99 Audit
# ------------------------------------------------------------------------------
pre_tbl <- read_parquet(file.path(out_dir, "exp071_pregame_kxmlbks_o55_2026.parquet"))
cat("\nPre-Game 2026 Kalshi KXMLBKS Over 5.5 K C99 Audit (n = 2,070 Test):\n")
print(as.data.frame(pre_tbl))

# ------------------------------------------------------------------------------
# Exercise 3: Demonstrate Exported mlbr_calibrate_sim_probs() (pkg/mlbr v0.2.1)
# ------------------------------------------------------------------------------
sp_h <- PitcherProfile(name = "Ace_H", hand = "R", k_rate = 0.28, bb_rate = 0.06, hr_rate = 0.025, mean_bf = 24)
sp_a <- PitcherProfile(name = "Avg_A", hand = "R", k_rate = 0.21, bb_rate = 0.08, hr_rate = 0.033, mean_bf = 21)
lu   <- LineupSpec(team = "MLB", batters = replicate(9, BatterProfile(), simplify = FALSE))

sim <- GameSimulator$new(lu, lu, sp_a, sp_h,
                         config = SimConfig(n_sims = 4000L, seed = 71L, tto_fatigue = TRUE))
res <- sim$simulate()

p_cal <- mlbr_calibrate_sim_probs(res, hfa_logit = 0.138, beta_temp = 0.725)
p_stk <- mlbr_calibrate_sim_probs(res, p_macro = 0.56, hfa_logit = 0.138, beta_temp = 0.725, w_mc = 0.55)

cat(sprintf("\nmlbr v0.2.1 Demo: Raw MC P(Home)=%.4f | TempCal P(Home)=%.4f | Hybrid Stack P(Home)=%.4f | E[Home SP K]=%.2f\n",
            res$p_home_win, p_cal, p_stk, res$mean_home_sp_k))
cat("=== Lab 71 Complete ===\n")
