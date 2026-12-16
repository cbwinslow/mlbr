test_that("mlbr_run_env_mult shrinks causally and obeys monotonic bounds", {
  # Empty prior season -> exact 1.0
  r0 <- mlbr_run_env_mult(numeric(0), prior_runs_per_game = 8.50)
  expect_equal(r0$rate_mult, 1.0, tolerance = 1e-12)
  expect_equal(r0$n_obs, 0L)

  # Hotter scoring environment -> multiplier > 1.0, strictly bounded
  r_hot <- mlbr_run_env_mult(rep(9.5, 400), prior_runs_per_game = 8.30, prior_games = 200)
  expect_gt(r_hot$rate_mult, 1.02)
  expect_lte(r_hot$rate_mult, 1.15)

  # Extreme outlier capped cleanly by clip
  r_cap <- mlbr_run_env_mult(rep(20.0, 2000), prior_runs_per_game = 8.30, clip = c(0.88, 1.15))
  expect_equal(r_cap$rate_mult, 1.15, tolerance = 1e-12)

  # Fail-fast validation
  expect_error(mlbr_run_env_mult(prior_runs_per_game = -1), "positive finite")
  expect_error(mlbr_run_env_mult(clip = c(1.2, 0.9)), "lo < hi")
})

test_that("mlbr_price_game_slate produces coherent 5-tier slate pricing and Kelly sizing", {
  mk_lu <- function(tm) LineupSpec(team = tm, batters = lapply(1:9, function(i) BatterProfile(name = paste0(tm, i))))
  g1 <- list(
    game_id = "2027-04-01_NYY_LAD",
    away_sp = PitcherProfile(name = "Away SP", k_rate = 0.22, mean_bf = 21.5),
    home_sp = PitcherProfile(name = "Home Ace", k_rate = 0.30, mean_bf = 24.5, pitches_per_pa_mult = 0.95),
    away_bp = PitcherProfile(name = "AWY BP", k_rate = 0.23),
    home_bp = PitcherProfile(name = "HOM BP", k_rate = 0.26),
    away_lineup = mk_lu("NYY"),
    home_lineup = mk_lu("LAD"),
    config = SimConfig(n_sims = 600L, seed = 42L, sim_mode = "pitch_hook_v4",
                       tto_fatigue = TRUE, leverage_bullpen = TRUE),
    home_sp_s2_risk = 0.08,
    away_sp_s2_risk = 0.29,
    p_mkt_home = 0.50,
    p_mkt_away = 0.52
  )

  slate_base <- mlbr_price_game_slate(list(g1), run_env_mult = 1.0, max_stake = 0.03)
  slate_hot  <- mlbr_price_game_slate(list(g1), run_env_mult = 1.06, max_stake = 0.03)

  expect_equal(nrow(slate_base), 1L)
  expect_equal(slate_base$engine_version, "c99-v4.0")
  expect_gt(slate_base$p_home_win_cal, 0.52)
  expect_gt(slate_base$kelly_home_ml, 0.0)
  expect_lte(slate_base$kelly_home_ml, 0.03)
  expect_equal(slate_base$kelly_away_ml, 0.0)
  expect_equal(slate_base$home_sp_s2_risk, 0.08)
  # Higher run_env_mult must raise simulated mean_total
  expect_gt(slate_hot$mean_total, slate_base$mean_total + 0.15)
})
