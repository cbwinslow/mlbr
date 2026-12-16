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

test_that("mlbr_evalue_betting_test satisfies martingale null and detects real edge", {
  set.seed(2026)
  # 1. Positive edge: true p = 0.62 vs market p = 0.50 over 300 bets
  y_pos <- rbinom(300, 1, 0.62)
  res_pos <- mlbr_evalue_betting_test(y_pos, rep(0.50, 300), lambda_bet = 0.08)
  expect_gt(res_pos$e_value, 20.0)
  expect_lt(res_pos$anytime_p, 0.05)
  expect_equal(res_pos$n_bets, 300L)
  expect_equal(length(res_pos$e_trajectory), 300L)

  # 2. Fair null: empirical expectation of E_T over 200 independent streams ~ 1
  p_vec <- rep(0.55, 40)
  null_e <- vapply(1:200, function(i) {
    mlbr_evalue_betting_test(rbinom(40, 1, 0.55), p_vec, lambda_bet = 0.05)$e_value
  }, numeric(1L))
  expect_true(all(null_e > 0))
  expect_gt(mean(null_e), 0.80)
  expect_lt(mean(null_e), 1.25)

  # 3. Zero stakes -> exact identity E_T = 1
  res_zero <- mlbr_evalue_betting_test(c(1, 0, 1), c(0.5, 0.5, 0.5), stakes = c(0, 0, 0))
  expect_equal(res_zero$e_value, 1.0, tolerance = 1e-12)
  expect_equal(res_zero$n_bets, 0L)

  # 4. Fail-fast validation
  expect_error(mlbr_evalue_betting_test(c(0, 2), c(0.5, 0.5)), "binary")
  expect_error(mlbr_evalue_betting_test(c(0, 1), c(0.0, 0.5)), "strictly in")
  expect_error(mlbr_evalue_betting_test(c(0, 1), c(0.5, 0.5), stakes = c(0.1, 1.0)), "lie in")
})

test_that("mlbr_price_game_slate produces coherent multi-market uncertainty-aware Kelly", {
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
    p_mkt_away = 0.52,
    p_mkt_over = 0.40,
    p_mkt_home_k_over = 0.45,
    p_mkt_home_outs_over = 0.45
  )

  slate_shrunk <- mlbr_price_game_slate(list(g1), run_env_mult = 1.0, max_stake = 0.03,
                                        uncertainty_shrink = TRUE)
  slate_raw    <- mlbr_price_game_slate(list(g1), run_env_mult = 1.0, max_stake = 0.03,
                                        uncertainty_shrink = FALSE)
  slate_hot    <- mlbr_price_game_slate(list(g1), run_env_mult = 1.06, max_stake = 0.03,
                                        uncertainty_shrink = TRUE)

  expect_equal(nrow(slate_shrunk), 1L)
  expect_equal(slate_shrunk$engine_version, "c99-v4.0")
  expect_gt(slate_shrunk$p_home_win_cal, 0.52)
  expect_gt(slate_shrunk$kelly_home_ml, 0.0)
  expect_lte(slate_shrunk$kelly_home_ml, slate_raw$kelly_home_ml)
  expect_lte(slate_shrunk$kelly_home_ml, 0.03)
  expect_equal(slate_shrunk$kelly_away_ml, 0.0)
  expect_true(is.finite(slate_shrunk$kelly_over_total))
  expect_true(is.finite(slate_shrunk$kelly_home_k_over))
  expect_true(is.finite(slate_shrunk$kelly_home_outs_over))
  expect_true(is.na(slate_shrunk$kelly_away_k_over))
  expect_gt(slate_shrunk$total_kelly_exposure, 0.0)
  expect_equal(slate_shrunk$home_sp_s2_risk, 0.08)
  # Higher run_env_mult must raise simulated mean_total
  expect_gt(slate_hot$mean_total, slate_shrunk$mean_total + 0.15)
})
