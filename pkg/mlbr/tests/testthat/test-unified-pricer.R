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

test_that("mlbr_correlated_kelly deflates positively correlated bets and preserves hedges", {
  # 1. Uncorrelated bets -> exact preservation
  f_ind <- c(0.02, 0.02, NA_real_)
  res_id <- mlbr_correlated_kelly(f_ind, diag(3), max_game_exposure = 0.10)
  expect_equal(res_id[1:2], c(0.02, 0.02), tolerance = 1e-12)
  expect_true(is.na(res_id[3]))

  # 2. Perfectly correlated identical stakes -> exact 50% halving (zero double-counting)
  C_one <- matrix(c(1, 1, 0, 1, 1, 0, 0, 0, 1), 3, 3)
  res_one <- mlbr_correlated_kelly(f_ind, C_one, max_game_exposure = 0.10)
  expect_equal(res_one[1:2], c(0.01, 0.01), tolerance = 1e-12)

  # 3. Negatively correlated hedge -> unpenalized
  C_neg <- matrix(c(1, -0.6, 0, -0.6, 1, 0, 0, 0, 1), 3, 3)
  res_neg <- mlbr_correlated_kelly(f_ind, C_neg, max_game_exposure = 0.10)
  expect_equal(res_neg[1:2], c(0.02, 0.02), tolerance = 1e-12)

  # 4. max_game_exposure cap enforced proportionally
  res_cap <- mlbr_correlated_kelly(c(0.03, 0.03), diag(2), max_game_exposure = 0.04)
  expect_equal(sum(res_cap), 0.04, tolerance = 1e-12)

  # 5. Fail-fast validation
  expect_error(mlbr_correlated_kelly(c(-0.01, 0.02), diag(2)), "non-negative")
  expect_error(mlbr_correlated_kelly(c(0.01, 0.02), diag(3)), "n x n")
})

test_that("mlbr_price_game_slate produces correlated, epistemic-shrunk multi-market Kelly", {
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

  slate_corr <- mlbr_price_game_slate(list(g1), run_env_mult = 1.0, max_stake = 0.03,
                                      uncertainty_shrink = TRUE, correlate_markets = TRUE)
  slate_ind  <- mlbr_price_game_slate(list(g1), run_env_mult = 1.0, max_stake = 0.03,
                                      uncertainty_shrink = TRUE, correlate_markets = FALSE)
  slate_ep   <- mlbr_price_game_slate(list(g1), run_env_mult = 1.0, max_stake = 0.03,
                                      uncertainty_shrink = TRUE, epistemic_se = 0.06,
                                      correlate_markets = FALSE)
  slate_hot  <- mlbr_price_game_slate(list(g1), run_env_mult = 1.06, max_stake = 0.03,
                                      uncertainty_shrink = TRUE, correlate_markets = TRUE)

  expect_equal(nrow(slate_corr), 1L)
  expect_equal(slate_corr$engine_version, "c99-v4.0")
  expect_gt(slate_corr$p_home_win_cal, 0.52)
  expect_gt(slate_corr$kelly_home_ml, 0.0)
  expect_lte(slate_corr$kelly_home_ml, 0.03)
  expect_equal(slate_corr$kelly_away_ml, 0.0)
  # Correlated same-game pitcher markets (home_ml, home_k, home_outs) must deflate total exposure
  expect_lt(slate_corr$total_kelly_exposure, slate_ind$total_kelly_exposure)
  expect_equal(slate_corr$raw_kelly_exposure, slate_ind$total_kelly_exposure, tolerance = 1e-12)
  # Higher epistemic SE must further shrink stakes
  expect_lt(slate_ep$total_kelly_exposure, slate_ind$total_kelly_exposure)
  expect_true(is.na(slate_corr$kelly_away_k_over))
  expect_equal(slate_corr$home_sp_s2_risk, 0.08)
  # Higher run_env_mult must raise simulated mean_total
  expect_gt(slate_hot$mean_total, slate_corr$mean_total + 0.15)
})


test_that("mlbr_venn_abers_fit/predict produces exact monotonic conformal intervals & abstention", {
  set.seed(2026084)
  s_cal <- runif(400, 0.25, 0.75)
  y_cal <- rbinom(400, 1, s_cal)
  va <- mlbr_venn_abers_fit(s_cal, y_cal)

  s_new <- seq(0.30, 0.70, by = 0.05)
  p_mkt <- rep(0.50, length(s_new))
  pred <- mlbr_venn_abers_predict(va, s_new, p_mkt = p_mkt)

  expect_equal(nrow(pred), length(s_new))
  # Exact probability ordering: 0 <= p0 <= p_va <= p1 <= 1
  expect_true(all(pred$p0 >= 0 & pred$p0 <= pred$p_va + 1e-12 &
                  pred$p_va <= pred$p1 + 1e-12 & pred$p1 <= 1))
  # Monotonicity in score
  expect_true(all(diff(pred$p0) >= -1e-12))
  expect_true(all(diff(pred$p1) >= -1e-12))
  # Abstention when p_mkt inside [p0, p1]
  ab_idx <- which(pred$p0 <= pred$p_mkt & pred$p_mkt <= pred$p1)
  expect_true(all(pred$action[ab_idx] == "ABSTAIN"))
  expect_true(all(pred$guaranteed_edge[ab_idx] == 0.0))

  # Larger calibration set shrinks average interval width
  s_big <- runif(2000, 0.25, 0.75)
  va_big <- mlbr_venn_abers_fit(s_big, rbinom(2000, 1, s_big))
  pred_big <- mlbr_venn_abers_predict(va_big, s_new)
  expect_lt(mean(pred_big$width), mean(pred$width))

  # Engine version provenance guard (EXP-084)
  va_v4 <- mlbr_venn_abers_fit(s_cal, y_cal, engine_version = "c99-v4.0")
  expect_no_error(mlbr_venn_abers_predict(va_v4, s_new, expected_engine_version = "c99-v4.0"))
  expect_error(mlbr_venn_abers_predict(va_v4, s_new, expected_engine_version = "c99-v3.0"), "engine_version mismatch")

  # Fail-fast validation
  expect_error(mlbr_venn_abers_fit(1:5, c(0, 1, 0, 1, 0)), "length >= 10")
  expect_error(mlbr_venn_abers_predict(list(), s_new), "mlbr_venn_abers")
})

test_that("mlbr_cvap_fit/predict pools K folds via geometric mean with provenance guard", {
  set.seed(123)
  s_cal <- runif(400, 0.25, 0.75)
  y_cal <- rbinom(400, 1, s_cal)
  s_new <- seq(0.30, 0.70, by = 0.05)
  p_mkt <- rep(0.50, length(s_new))

  cv <- mlbr_cvap_fit(s_cal, y_cal, k_folds = 5L, seed = 42L, engine_version = "c99-v4.0")
  expect_s3_class(cv, "mlbr_cvap")
  expect_equal(cv$k_folds, 5L)

  pr_mean <- mlbr_cvap_predict(cv, s_new, p_mkt = p_mkt, margin = 0.01, bound = "mean",
                               expected_engine_version = "c99-v4.0")
  pr_env <- mlbr_cvap_predict(cv, s_new, p_mkt = p_mkt, margin = 0.01, bound = "envelope",
                              expected_engine_version = "c99-v4.0")

  expect_true(all(pr_mean$p0_min <= pr_mean$p0_mean + 1e-12))
  expect_true(all(pr_mean$p0_mean <= pr_mean$p1_mean + 1e-12))
  expect_true(all(pr_mean$p1_mean <= pr_mean$p1_max + 1e-12))
  expect_true(all(pr_mean$p_cvap >= 0 & pr_mean$p_cvap <= 1))
  expect_true(all(pr_mean$fold_sd >= 0))
  # Envelope abstention is at least as conservative as mean abstention
  expect_gte(sum(pr_env$action == "ABSTAIN"), sum(pr_mean$action == "ABSTAIN"))

  # Custom date-clustered fold_id support
  dates <- rep(seq_len(20), each = 20)
  cv_date <- mlbr_cvap_fit(s_cal, y_cal, fold_id = dates %% 4L + 1L)
  expect_equal(cv_date$k_folds, 4L)
  pr_date <- mlbr_cvap_predict(cv_date, s_new)
  expect_equal(nrow(pr_date), length(s_new))

  # Provenance mismatch & input validation
  expect_error(mlbr_cvap_predict(cv, s_new, expected_engine_version = "c99-v3.0"), "engine_version mismatch")
  expect_error(mlbr_cvap_fit(1:10, rep(0:1, 5)), "length >= 20")
  expect_error(mlbr_cvap_predict(list(), s_new), "mlbr_cvap")
})

test_that("mlbr_clustered_evalue_test preserves martingale null under within-cluster duplication", {
  set.seed(85)
  # 200 independent clusters, each duplicated 5x identically (perfect within-cluster correlation)
  y_c <- rbinom(200, 1, 0.5)
  y_dup <- rep(y_c, each = 5L)
  p_dup <- rep(0.5, length(y_dup))
  cid <- rep(seq_len(200), each = 5L)

  ev_1 <- mlbr_evalue_betting_test(y_c, rep(0.5, 200), lambda_bet = 0.02)
  ev_c <- mlbr_clustered_evalue_test(y_dup, p_dup, cluster_id = cid, lambda_bet = 0.02)

  # Exact invariance to within-cluster identical duplication
  expect_equal(ev_c$e_value, ev_1$e_value, tolerance = 1e-12)
  expect_equal(ev_c$n_clusters, 200L)
  expect_equal(ev_c$mean_bets_per_cluster, 5.0)
  expect_true(ev_c$anytime_p >= 0 && ev_c$anytime_p <= 1)

  # Detects genuine edge across independent clusters
  y_edge <- rep(rbinom(300, 1, 0.65), each = 3L)
  ev_pos <- mlbr_clustered_evalue_test(y_edge, rep(0.5, 900), cluster_id = rep(1:300, each = 3L), lambda_bet = 0.05)
  expect_gt(ev_pos$e_value, 20.0)
  expect_lt(ev_pos$anytime_p, 0.05)

  # Fail-fast validation
  expect_error(mlbr_clustered_evalue_test(c(0, 1), c(0.5, 0.5), c(1, NA)), "no NAs")
})

test_that("mlbr_vst_fit/predict removes Jensen bias on sqrt and log zero-bounded targets", {
  set.seed(88)
  n <- 2000L
  x <- rnorm(n)
  # Multiplicative log-normal zero-bounded response
  y_log <- exp(1.2 + 0.25 * x + rnorm(n, 0, 0.3))
  # Sqrt-normal zero-bounded response
  y_sq  <- (2.0 + 0.3 * x + rnorm(n, 0, 0.4))^2
  df <- data.frame(x = x, y_log = y_log, y_sq = y_sq)

  f_log <- mlbr_vst_fit(y_log ~ x, data = df[1:1500, ], method = "log")
  p_log <- mlbr_vst_predict(f_log, df[1501:2000, ])
  expect_s3_class(f_log, "mlbr_vst")
  expect_gt(f_log$smear_factor, 1.0)
  expect_lt(abs(mean(p_log) - mean(df$y_log[1501:2000])), 0.12)

  f_sq <- mlbr_vst_fit(y_sq ~ x, data = df[1:1500, ], method = "sqrt")
  p_sq <- mlbr_vst_predict(f_sq, df[1501:2000, ])
  expect_gt(f_sq$resid_var, 0.0)
  expect_lt(abs(mean(p_sq) - mean(df$y_sq[1501:2000])), 0.15)

  # NA alignment & weighted fit check
  df_na <- df[1:200, ]
  df_na$x[c(5, 17, 42)] <- NA_real_
  f_na <- mlbr_vst_fit(y_sq ~ x, data = df_na, method = "sqrt", weights = rep(1.0, 200))
  expect_equal(f_na$n_train, 197L)
  expect_length(mlbr_vst_predict(f_na, df[201:210, ]), 10L)

  # Fail-fast checks
  expect_error(mlbr_vst_fit(y ~ x, data = data.frame(x = 1:20, y = c(-1, rep(1, 19))), method = "sqrt"), "non-negative")
  expect_error(mlbr_vst_fit(y ~ x, data = data.frame(x = 1:20, y = c(0, rep(1, 19))), method = "log"), "strictly positive")
  expect_error(mlbr_vst_predict(list(), df), "mlbr_vst")
})
