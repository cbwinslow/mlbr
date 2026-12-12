# ==============================================================================
# Lab 73: 2027 Pre-Season Win-Total & 12-Team Playoff Bracket Simulator
# Companion to Study 73 (EXP-073 / ADR-072)
# ==============================================================================
suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

lake <- mlbr::default_lake()

# ------------------------------------------------------------------------------
# Exercise 1: Inspect Locked 2026 OOS Team Win-Total Backtest Calibration
# ------------------------------------------------------------------------------
bt_2026 <- arrow::read_parquet(file.path(lake, "data/gold/exp073_2026_win_total_backtest.parquet"))
rmse_26 <- sqrt(mean(bt_2026$err_wins^2))
r2_26   <- stats::cor(bt_2026$proj_wins, bt_2026$actual_wins)^2
cov_80  <- mean(bt_2026$in_pi80)

cat(sprintf("[Checkpoint 1] Locked 2026 OOS Backtest: RMSE=%.2f W | R2=%.3f | 80%% PI Coverage=%.1f%%\n",
            rmse_26, r2_26, 100 * cov_80))
stopifnot(nrow(bt_2026) == 30L, rmse_26 < 8.0, cov_80 >= 0.65)

# ------------------------------------------------------------------------------
# Exercise 2: Audit 2027 Pre-Season Standings & Probability Invariants
# ------------------------------------------------------------------------------
p27 <- arrow::read_parquet(file.path(lake, "data/gold/projections_2027_team_standings_playoffs.parquet"))
print(p27 |> select(team, division, mean_wins, p10_wins, p90_wins, p_div, p_playoffs, p_ws) |> head(10))

cat(sprintf("[Checkpoint 2] Invariants: sum(p_div)=%.4f | sum(p_playoffs)=%.4f | sum(p_ws)=%.4f\n",
            sum(p27$p_div), sum(p27$p_playoffs), sum(p27$p_ws)))
stopifnot(
  abs(sum(p27$p_div) - 6.0) < 1e-6,
  abs(sum(p27$p_playoffs) - 12.0) < 1e-6,
  abs(sum(p27$p_ws) - 1.0) < 1e-6
)

# ------------------------------------------------------------------------------
# Exercise 3: Run a Single Custom 2027 Matchup with C99 GameSimulator v2 + TempCal
# ------------------------------------------------------------------------------
mk_lu <- function(tm, k, bb, hr) {
  mlbr::LineupSpec(
    team = tm,
    batters = lapply(1:9, function(i) mlbr::BatterProfile(name = paste0(tm, i), k_rate = k, bb_rate = bb, hr_rate = hr))
  )
}
sim_lad_sea <- mlbr::GameSimulator$new(
  away_sp = mlbr::PitcherProfile(name = "SEA_Ace", k_rate = 0.275, bb_rate = 0.062, hr_rate = 0.028),
  home_sp = mlbr::PitcherProfile(name = "LAD_Ace", k_rate = 0.270, bb_rate = 0.070, hr_rate = 0.029),
  away_lineup = mk_lu("SEA", 0.235, 0.088, 0.034),
  home_lineup = mk_lu("LAD", 0.210, 0.098, 0.040),
  config = mlbr::SimConfig(n_sims = 2000L, tto_fatigue = TRUE, home_def_factor = 0.992, away_def_factor = 0.995, seed = 73L)
)$simulate()

p_raw <- sim_lad_sea$p_home_win
p_cal <- mlbr::mlbr_calibrate_sim_probs(p_raw, hfa_logit = 0.138, beta_temp = 0.7140)
cat(sprintf("[Checkpoint 3] Custom LAD vs SEA C99 Sim: Raw P(LAD)=%.4f -> TempCal P(LAD)=%.4f\n", p_raw, p_cal))
stopifnot(is.finite(p_cal), p_cal > 0.3, p_cal < 0.8)

# ------------------------------------------------------------------------------
# Exercise 4: Reload Saved Dark Cyber ggplot Asset Without Re-Simulating
# ------------------------------------------------------------------------------
fig_rds <- file.path(lake, "models/fig_73_2027_win_totals_divisions.rds")
p_saved <- readRDS(fig_rds)
stopifnot(inherits(p_saved, "ggplot"))
cat("[Checkpoint 4] Reloaded stripped Dark Cyber ggplot asset cleanly:", basename(fig_rds), "\n")
cat("=== Lab 73 COMPLETE ===\n")
