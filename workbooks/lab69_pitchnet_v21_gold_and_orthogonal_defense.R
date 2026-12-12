#!/usr/bin/env Rscript
# ==============================================================================
# Lab 69: PitchNet v2.1 Gold Leaderboards, Orthogonal Statcast OAA Defense &
#         Bottom-Up C99 Monte Carlo + Top-Down Macro Elo Hybrid Stacking
# Companion to Study 69 (EXP-069 / ADR-068)
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(dplyr)
  library(arrow)
})

lake <- default_lake()
cat("=== Lab 69: PitchNet v2.1 Gold Bridge & Orthogonal OAA Defense ===\n")

# ------------------------------------------------------------------------------
# Exercise 1: Inspect Gold PitchNet v2.1 Pitcher & Batter Leaderboards (2026)
# ------------------------------------------------------------------------------
p_lb <- read_parquet(file.path(lake, "data", "gold", "pitchnet_v21_pitcher_leaderboards_2020_2026.parquet"))
b_lb <- read_parquet(file.path(lake, "data", "gold", "pitchnet_v21_batter_leaderboards_2020_2026.parquet"))

cat(sprintf("Loaded Gold PitchNet v2.1 Leaderboards: %d pitcher-seasons, %d batter-seasons\n",
            nrow(p_lb), nrow(b_lb)))

cat("\nTop 10 2026 Pitchers by Contact Suppression (pn21_contact_plus, min 1000 pitches):\n")
p_lb %>%
  filter(game_year == 2026L, n_pitches >= 1000L) %>%
  arrange(desc(pn21_contact_plus)) %>%
  select(pitcher_id, n_pitches, pn21_contact_plus, pn21_hr_suppress_plus, pn21_deception_plus, obs_hr_rate) %>%
  head(10) %>%
  print()

cat("\nTop 10 2026 Batters by PitchNet v2.1 Power (bat_pn21_power_plus, min 1000 pitches):\n")
b_lb %>%
  filter(game_year == 2026L, n_pitches >= 1000L) %>%
  arrange(desc(bat_pn21_power_plus)) %>%
  select(batter_id, n_pitches, bat_pn21_power_plus, bat_pn21_contact_plus, bat_pn21_k_avoid_plus, obs_hr_rate) %>%
  head(10) %>%
  print()

# ------------------------------------------------------------------------------
# Exercise 2: Verify Locked 2025 -> 2026 Level 2 OOS Projection Lift
# ------------------------------------------------------------------------------
l2_lift <- read_parquet(file.path(lake, "data", "processed", "exp069_level2_oos_lift.parquet"))
cat("\nLocked 2025 -> 2026 Level 2 OOS Projection Lift:\n")
print(as.data.frame(l2_lift))

# ------------------------------------------------------------------------------
# Exercise 3: Compare C99 GameSimulator v2 Arms (Orthogonal OAA vs Ad-Hoc Tilt)
# ------------------------------------------------------------------------------
bench <- read_parquet(file.path(lake, "data", "processed", "exp069_c_gamesim_v2_pn21_oaa.parquet"))
cat("\nC99 GameSimulator v2 Ablation (Locked 2026, n = 2,429 games, 4,000 sims/game):\n")
print(as.data.frame(bench %>% select(arm, ml_ll_hfa, delta_bps_vs_d0, p_lt_0, ml_auc, cal_slope, f5_ml_ll, sp_k_o55_auc)))

# ------------------------------------------------------------------------------
# Exercise 4: Inspect Bottom-Up C99 MC + Top-Down Macro Elo Hybrid Stack
# ------------------------------------------------------------------------------
stack <- read_parquet(file.path(lake, "data", "processed", "exp069_stack_2026.parquet"))
cat("\nBottom-Up C99 MC (D2 Orthogonal OAA) + Top-Down Macro Elo Stack (Locked 2026):\n")
print(as.data.frame(stack))

# ------------------------------------------------------------------------------
# Exercise 5: Live C99 GameSimulator Demo with Orthogonal OAA Defense
# ------------------------------------------------------------------------------
sp_home <- PitcherProfile(name = "Ace_Home", hand = "R", k_rate = 0.28, bb_rate = 0.06, hr_rate = 0.025, mean_bf = 24)
sp_away <- PitcherProfile(name = "Avg_Away", hand = "R", k_rate = 0.22, bb_rate = 0.08, hr_rate = 0.032, mean_bf = 22)
lu_avg <- LineupSpec(team = "MLB", batters = replicate(9, BatterProfile(), simplify = FALSE))

sim_neutral <- GameSimulator$new(lu_avg, lu_avg, sp_away, sp_home,
                                 config = SimConfig(n_sims = 5000L, seed = 69L, tto_fatigue = TRUE))
sim_elite_oaa <- GameSimulator$new(lu_avg, lu_avg, sp_away, sp_home,
                                   config = SimConfig(n_sims = 5000L, seed = 69L, tto_fatigue = TRUE,
                                                      home_def_factor = 0.985, away_def_factor = 1.015))

r_n <- sim_neutral$simulate()
r_o <- sim_elite_oaa$simulate()
cat(sprintf("\nLive C99 Demo (5,000 games): Neutral Def P(Home) = %.4f vs Elite Home OAA P(Home) = %.4f (Delta = %+.2f pp)\n",
            r_n$p_home_win, r_o$p_home_win, 100 * (r_o$p_home_win - r_n$p_home_win)))
cat("=== Lab 69 Complete ===\n")
