test_that("pitch_biomech_fatigue_features enforces strict d < t causality and computes stress/survival targets", {
  mk_game <- function(gpk, gdate, v_i1, v_i2, max_inn = 2L) {
    rows <- list()
    ab <- 0L
    pc <- 0L
    ck <- 0L
    for (inn in seq_len(max_inn)) {
      v <- if (inn == 1L) v_i1 else v_i2
      for (b in 1:3) {
        ab <- ab + 1L
        pc <- pc + 1L
        is_k <- (b == 1L)
        if (is_k) ck <- ck + 1L
        rows[[length(rows) + 1L]] <- tibble::tibble(
          game_pk = as.integer(gpk),
          game_date = as.Date(gdate),
          pitcher_id = 519242L,
          inning = as.integer(inn),
          half_inning = "top",
          at_bat_index = ab,
          pitch_number = 1L,
          pa_end_ts = as.POSIXct(paste0(gdate, " 17:00:00"), tz = "UTC") + ab * 60,
          pitch_end_ts = as.POSIXct(paste0(gdate, " 17:00:00"), tz = "UTC") + ab * 60,
          pitch_type = "FF",
          start_speed = v,
          spin_rate = 2300.0,
          extension = 6.5,
          rel_x = 2.5,
          rel_z = 5.5,
          is_whiff = is_k,
          is_called_strike = FALSE,
          is_last_pitch_of_pa = TRUE,
          is_walk_pa = FALSE,
          pa_rbi = if (inn == 2L && b == 2L) 1L else 0L,
          away_score = if (inn == 2L && b >= 2L) 1L else 0L,
          home_score = 2L,
          sp_pitch_count = pc,
          sp_bf_index = ab,
          sp_tto = 1L,
          sp_cum_k = ck,
          sp_cum_bb = 0L,
          sp_cum_whiff = ck,
          sp_cum_csw = ck,
          outs_after = as.integer(b)
        )
      }
    }
    dplyr::bind_rows(rows)
  }

  # Game 1 (Apr 1): 96 mph; Game 2 (Apr 6): 94 mph in Inn 1, 92 mph in Inn 2
  p_df <- dplyr::bind_rows(
    mk_game(101L, "2026-04-01", 96.0, 96.0, max_inn = 2L),
    mk_game(102L, "2026-04-06", 94.0, 92.0, max_inn = 2L)
  )
  chk <- pitch_biomech_fatigue_features(p_df, innings = 1:2, min_prior_pitches = 4L)
  expect_equal(nrow(chk), 4L)

  # Game 1 has no prior starts -> uses Inning-1 fallback (dv_ff == 0)
  g1_i1 <- chk[chk$game_pk == 101L & chk$inning == 1L, ]
  expect_equal(g1_i1$dv_ff, 0.0)
  expect_equal(g1_i1$hooked_before_next, 0L)
  expect_equal(g1_i1$rem_bf, 3L)
  expect_equal(g1_i1$k_rem, 1L)
  expect_equal(g1_i1$score_diff, 2L)

  # Game 2 uses Game 1 prior (96.0) -> Inn 1 dv_ff = -2.0, Inn 2 dv_ff = -4.0, dv_ff_in_game = -2.0
  g2_i1 <- chk[chk$game_pk == 102L & chk$inning == 1L, ]
  g2_i2 <- chk[chk$game_pk == 102L & chk$inning == 2L, ]
  expect_equal(g2_i1$dv_ff, -2.0)
  expect_equal(g2_i2$dv_ff, -4.0)
  expect_equal(g2_i2$dv_ff_in_game, -2.0)
  expect_equal(g2_i2$runs_in_cur_inn, 1L)
  expect_equal(g2_i2$score_diff, 1L)
  expect_equal(g2_i2$hooked_before_next, 1L)
  expect_equal(g2_i2$k_rem, 0L)
})

test_that("fit_live_hook_survival fits two-stage survival + Bayesian rate model and validates inputs", {
  expect_error(fit_live_hook_survival(tibble::tibble(a = 1)), "missing required columns")

  set.seed(42)
  n <- 300L
  inn <- sample(1:3, n, replace = TRUE)
  pitches <- inn * 16 + round(rnorm(n, 0, 5))
  pitches <- pmax(pitches, 10L)
  bf <- inn * 4 + rpois(n, 1)
  hook <- as.integer(runif(n) < stats::plogis(-4 + 0.06 * pitches + 0.5 * inn))
  rem_bf <- ifelse(hook == 1L, 0L, rpois(n, lambda = pmax(16 - 3 * inn, 2)))
  k_rem <- rpois(n, lambda = pmax(0.25 * rem_bf, 0.05))
  df <- tibble::tibble(
    mu_so = runif(n, 4, 8), dyn_csw = runif(n, 0.25, 0.34), dyn_k = runif(n, 0.18, 0.30),
    inning = inn, pitches_so_far = pitches, bf_so_far = bf, is_tto2p = as.integer(bf >= 10),
    k_so_far = rpois(n, 2), bb_so_far = rpois(n, 1), csw_so_far = round(pitches * 0.29),
    runs_allowed_so_far = rpois(n, 1), pitches_in_cur_inn = round(pitches / inn),
    runs_in_cur_inn = rpois(n, 0.4), bb_in_cur_inn = rpois(n, 0.3),
    score_diff = sample(-3:3, n, replace = TRUE), abs_score_diff = abs(sample(-3:3, n, replace = TRUE)),
    dv_ff = rnorm(n, 0, 0.8), dv_ff_in_game = rnorm(n, -0.3, 0.5),
    dspin_ff = rnorm(n, 0, 50), dext_ff = rnorm(n, 0, 0.15), drel_drift = abs(rnorm(n, 0.1, 0.05)),
    hooked_before_next = hook, rem_bf = rem_bf, k_rem = k_rem
  )
  fit <- fit_live_hook_survival(df[1:220, ], newdata = df[221:300, ])
  expect_equal(nrow(fit$predictions), 80L)
  expect_true(all(fit$predictions$p_hook_next > 0 & fit$predictions$p_hook_next < 1))
  expect_true(all(fit$predictions$mu_rem > 0))
  expect_true(all(fit$predictions$e_rem_bf > 0))

  # extra_terms reach all three stages; the default leaves the published model unchanged.
  fit_x <- fit_live_hook_survival(df[1:220, ], newdata = df[221:300, ],
                                  extra_terms = "pmax(pitches_so_far - 40, 0)")
  for (m in c("fit_hook", "fit_rem_bf", "fit_k_rem")) {
    expect_true("pmax(pitches_so_far - 40, 0)" %in% attr(stats::terms(fit_x[[m]]), "term.labels"))
    expect_false("pmax(pitches_so_far - 40, 0)" %in% attr(stats::terms(fit[[m]]), "term.labels"))
  }
  expect_equal(nrow(fit_x$predictions), 80L)
  expect_error(fit_live_hook_survival(df[1:220, ], extra_terms = 1), "character vector")
})

test_that("fit_live_hook_survival fails fast on unseen inning levels in newdata", {
  set.seed(43)
  n <- 120L
  inn <- sample(1:2, n, replace = TRUE)
  pitches <- pmax(inn * 16 + round(rnorm(n, 0, 4)), 10L)
  bf <- inn * 4 + 1L
  df <- tibble::tibble(
    mu_so = runif(n, 4, 8), dyn_csw = runif(n, 0.25, 0.34), dyn_k = runif(n, 0.18, 0.30),
    inning = inn, pitches_so_far = pitches, bf_so_far = bf, is_tto2p = 0L,
    k_so_far = 1L, bb_so_far = 0L, csw_so_far = round(pitches * 0.29),
    runs_allowed_so_far = 0L, pitches_in_cur_inn = 16L, runs_in_cur_inn = 0L, bb_in_cur_inn = 0L,
    score_diff = 0L, abs_score_diff = 0L, dv_ff = 0, dv_ff_in_game = 0,
    dspin_ff = 0, dext_ff = 0, drel_drift = 0,
    hooked_before_next = as.integer(runif(n) < 0.15), rem_bf = rpois(n, 10), k_rem = rpois(n, 2.5)
  )
  bad_new <- df[1:5, ]
  bad_new$inning <- 4L
  expect_error(fit_live_hook_survival(df, newdata = bad_new), "unseen inning")
})

test_that("bullpen_workload_features enforces strict d < t causality and excludes starters", {
  sched <- tibble::tibble(
    game_pk = c(1001L, 1002L, 1003L),
    teams_home_team_id = c(10L, 10L, 10L),
    teams_away_team_id = c(20L, 20L, 20L)
  )
  # Game 1001 (Apr 1): home SP = 1 (5 pitches), home RP = 2 (30 pitches -> heavy)
  # Game 1002 (Apr 2): home SP = 3 (5 pitches), home RP = 4 (15 pitches -> normal)
  # Game 1003 (Apr 6): 4 days after Apr 2, 5 days after Apr 1 -> 3d = 0, 7d = 45
  make_g <- function(gpk, dt, sp, rp, n_rp) {
    tibble::tibble(
      game_pk = rep(gpk, 5L + n_rp),
      game_date = rep(as.Date(dt), 5L + n_rp),
      pitcher_id = c(rep(sp, 5L), rep(rp, n_rp)),
      half_inning = rep("top", 5L + n_rp),
      at_bat_index = c(rep(1L, 5L), seq_len(n_rp) + 1L),
      pitch_number = rep(1L, 5L + n_rp)
    )
  }
  pitches <- dplyr::bind_rows(
    make_g(1001L, "2026-04-01", 1L, 2L, 30L),
    make_g(1002L, "2026-04-02", 3L, 4L, 15L),
    make_g(1003L, "2026-04-06", 5L, 6L, 20L)
  )
  bp <- bullpen_workload_features(pitches, sched)
  g1 <- bp[bp$game_pk == 1001L, ]
  g2 <- bp[bp$game_pk == 1002L, ]
  g3 <- bp[bp$game_pk == 1003L, ]
  expect_equal(g1$bp_pitches_3d, 0)
  expect_equal(g1$bp_pitches_7d, 0)
  expect_equal(g2$bp_pitches_3d, 30)
  expect_equal(g2$bp_apps_3d, 1)
  expect_equal(g2$bp_heavy_apps_3d, 1)
  expect_equal(g3$bp_pitches_3d, 0)
  expect_equal(g3$bp_pitches_7d, 45)
  expect_error(bullpen_workload_features(pitches[, -1], sched), "missing required columns")
})

test_that("fit_live_hook_survival supports cross_fit = TRUE and bullpen covariates", {
  set.seed(47)
  n <- 400L
  df <- tibble::tibble(
    game_date = as.Date("2026-04-01") + rep(0:39, each = 10L),
    mu_so = stats::runif(n, 3.5, 7.5),
    dyn_csw = stats::runif(n, 0.24, 0.34),
    dyn_k = stats::runif(n, 0.16, 0.30),
    inning = sample(1:5, n, replace = TRUE),
    pitches_so_far = 15L * inning + sample(-4:12, n, replace = TRUE),
    bf_so_far = 4L * inning + sample(-1:3, n, replace = TRUE),
    is_tto2p = as.integer(inning >= 3L),
    k_so_far = stats::rbinom(n, 4L, 0.25) + pmax(inning - 2L, 0L),
    bb_so_far = stats::rbinom(n, 3L, 0.2),
    csw_so_far = round(pitches_so_far * 0.29),
    runs_allowed_so_far = stats::rpois(n, 1.0),
    pitches_in_cur_inn = sample(8:28, n, replace = TRUE),
    runs_in_cur_inn = stats::rpois(n, 0.3),
    bb_in_cur_inn = stats::rbinom(n, 2L, 0.15),
    score_diff = sample(-4:4, n, replace = TRUE),
    abs_score_diff = abs(score_diff),
    dv_ff = stats::rnorm(n, 0, 0.8),
    dv_ff_in_game = stats::rnorm(n, 0, 0.5),
    dspin_ff = stats::rnorm(n, 0, 40),
    dext_ff = stats::rnorm(n, 0, 0.1),
    drel_drift = abs(stats::rnorm(n, 0.1, 0.05)),
    bp_pitches_3d = stats::runif(n, 40, 180),
    bp_pitches_7d = stats::runif(n, 150, 400),
    hooked_before_next = stats::rbinom(n, 1L, stats::plogis(-5.5 + 0.055 * pitches_so_far + 0.4 * inning - 0.004 * bp_pitches_3d)),
    rem_bf = pmax(0L, round((1 - hooked_before_next) * stats::rpois(n, pmax(1, 14 - 2 * inning)))),
    k_rem = stats::rbinom(n, rem_bf, 0.24)
  )
  tr <- df[1:300, ]
  te <- df[301:400, ]
  fit_cf <- fit_live_hook_survival(tr, newdata = te, cross_fit = TRUE, n_folds = 5L)
  expect_true(isTRUE(fit_cf$cross_fitted))
  expect_true(isTRUE(fit_cf$used_bullpen))
  expect_equal(nrow(fit_cf$predictions), 100L)
  expect_true(all(is.finite(fit_cf$predictions$mu_rem)))
  expect_error(fit_live_hook_survival(tr[, setdiff(names(tr), "game_date")], cross_fit = TRUE), "game_date")
  tr_na <- tr; tr_na$game_date[1] <- as.Date(NA)
  expect_error(fit_live_hook_survival(tr_na, cross_fit = TRUE), "must not contain NA")
})

test_that("fit_live_hook_survival supports whiff_post and predict_live_hook_survival matches identically", {
  set.seed(50)
  n <- 400L
  df <- tibble::tibble(
    game_date = as.Date("2026-04-01") + rep(0:39, each = 10L),
    mu_so = stats::runif(n, 3.5, 7.5),
    dyn_csw = stats::runif(n, 0.24, 0.34),
    dyn_whiff = stats::runif(n, 0.08, 0.18),
    dyn_k = stats::runif(n, 0.16, 0.30),
    inning = sample(1:5, n, replace = TRUE),
    pitches_so_far = 15L * inning + sample(-4:12, n, replace = TRUE),
    bf_so_far = 4L * inning + sample(-1:3, n, replace = TRUE),
    is_tto2p = as.integer(inning >= 3L),
    k_so_far = stats::rbinom(n, 4L, 0.25) + pmax(inning - 2L, 0L),
    bb_so_far = stats::rbinom(n, 3L, 0.2),
    whiff_so_far = round(pitches_so_far * dyn_whiff),
    csw_so_far = round(pitches_so_far * dyn_csw),
    runs_allowed_so_far = stats::rpois(n, 1.0),
    pitches_in_cur_inn = sample(8:28, n, replace = TRUE),
    runs_in_cur_inn = stats::rpois(n, 0.3),
    bb_in_cur_inn = stats::rbinom(n, 2L, 0.15),
    score_diff = sample(-4:4, n, replace = TRUE),
    abs_score_diff = abs(score_diff),
    dv_ff = stats::rnorm(n, 0, 0.8),
    dv_ff_in_game = stats::rnorm(n, 0, 0.5),
    dspin_ff = stats::rnorm(n, 0, 40),
    dext_ff = stats::rnorm(n, 0, 0.1),
    drel_drift = abs(stats::rnorm(n, 0.1, 0.05)),
    bp_pitches_3d = stats::runif(n, 40, 180),
    bp_pitches_7d = stats::runif(n, 150, 400),
    hooked_before_next = stats::rbinom(n, 1L, stats::plogis(-5.5 + 0.055 * pitches_so_far + 0.4 * inning)),
    rem_bf = pmax(0L, round((1 - hooked_before_next) * stats::rpois(n, pmax(1, 14 - 2 * inning)))),
    k_rem = stats::rbinom(n, rem_bf, pmin(pmax(0.12 + 0.9 * dyn_whiff, 0.05), 0.55))
  )
  tr <- df[1:300, ]
  te <- df[301:400, ]
  fit_w <- fit_live_hook_survival(tr, newdata = te, cross_fit = TRUE, n_folds = 5L)
  expect_true(isTRUE(fit_w$used_whiff))
  expect_true("whiff_post" %in% names(stats::coef(fit_w$fit_k_rem)))
  expect_true(all(is.finite(fit_w$predictions$whiff_post)))

  preds_direct <- predict_live_hook_survival(fit_w, te)
  expect_equal(preds_direct, fit_w$predictions, tolerance = 1e-12)

  # Fail-fast when whiff columns missing in newdata
  expect_error(
    predict_live_hook_survival(fit_w, te[, setdiff(names(te), "dyn_whiff")]),
    "missing whiff columns"
  )
  # Fail-fast on unseen inning
  bad_te <- te; bad_te$inning[1] <- 9L
  expect_error(predict_live_hook_survival(fit_w, bad_te), "unseen inning")

  # Backward compatibility when whiff columns absent
  tr_now <- tr[, setdiff(names(tr), c("dyn_whiff", "whiff_so_far"))]
  te_now <- te[, setdiff(names(te), c("dyn_whiff", "whiff_so_far"))]
  fit_now <- fit_live_hook_survival(tr_now, newdata = te_now, cross_fit = TRUE)
  expect_false(isTRUE(fit_now$used_whiff))
  expect_true(all(is.na(fit_now$predictions$whiff_post)))
  expect_equal(predict_live_hook_survival(fit_now, te_now), fit_now$predictions, tolerance = 1e-12)
})
test_that("lineup_pocket_k_features enforces d < t causality and exact modular next-3 slots", {
  # 9 batters with distinct 2025 seeds: slots 1-3 = 0.40, slots 4-6 = 0.20, slots 7-9 = 0.10
  seed_df <- tibble::tibble(
    batter_id = 1:9,
    pa_seed   = rep(1000.0, 9L),
    k_seed    = c(rep(400.0, 3L), rep(200.0, 3L), rep(100.0, 3L))
  )
  # Game 1 (Apr 1): 12 PAs across innings 1..3 (4 PAs/inn):
  # End Inn 1 (4 PAs): slots 1..4 observed -> known_next3 == 0 (fallback to obs mean)
  # End Inn 2 (8 PAs): slots 1..8 observed -> known_next3 == 0
  # End Inn 3 (12 PAs): all 9 slots observed; 12 PAs completed -> next 3 are slots 4,5,6!
  pitches <- tibble::tibble(
    game_pk = rep(1001L, 12L),
    game_date = rep(as.Date("2026-04-01"), 12L),
    half_inning = rep("top", 12L),
    inning = c(rep(1L, 4L), rep(2L, 4L), rep(3L, 4L)),
    at_bat_index = seq_len(12L),
    pitch_number = rep(1L, 12L),
    batter_id = c(1:9, 1:3),
    is_last_pitch_of_pa = rep(TRUE, 12L),
    is_strikeout_pa = rep(FALSE, 12L)
  )
  pk <- lineup_pocket_k_features(pitches, batter_seed_df = seed_df, innings = 1:3, prior_pa = 100.0, league_k = 0.224)
  expect_equal(nrow(pk), 3L)
  expect_equal(pk$known_next3, c(0L, 0L, 1L))
  # Expected slot 4-6 shrunk K-rate = (200 + 100*0.224)/(1000 + 100)
  exp_456 <- (200.0 + 100.0 * 0.224) / 1100.0
  expect_equal(pk$next3_k_prior[3], exp_456, tolerance = 1e-9)
  # Non-1-based innings subset must still accumulate slots from Inning 1
  pk3 <- lineup_pocket_k_features(pitches, batter_seed_df = seed_df, innings = 3L, prior_pa = 100.0, league_k = 0.224)
  expect_equal(nrow(pk3), 1L)
  expect_equal(pk3$known_next3, 1L)
  expect_equal(pk3$next3_k_prior, exp_456, tolerance = 1e-9)
  # Fail-fast on missing columns
  expect_error(lineup_pocket_k_features(pitches[, -1]), "missing required columns")
})

test_that("fit_live_hook_survival and predict_live_hook_survival support next3_k_prior", {
  set.seed(52)
  n <- 300L
  df <- tibble::tibble(
    game_date = as.Date("2026-04-01") + rep(0:29, each = 10L),
    mu_so = stats::runif(n, 3.5, 7.5),
    dyn_csw = stats::runif(n, 0.24, 0.34),
    dyn_whiff = stats::runif(n, 0.08, 0.18),
    dyn_k = stats::runif(n, 0.16, 0.30),
    next3_k_prior = stats::runif(n, 0.14, 0.34),
    inning = sample(1:5, n, replace = TRUE),
    pitches_so_far = 15L * inning + sample(-4:12, n, replace = TRUE),
    bf_so_far = 4L * inning + sample(-1:3, n, replace = TRUE),
    is_tto2p = as.integer(inning >= 3L),
    k_so_far = stats::rbinom(n, 4L, 0.25) + pmax(inning - 2L, 0L),
    bb_so_far = stats::rbinom(n, 3L, 0.2),
    whiff_so_far = round(pitches_so_far * dyn_whiff),
    csw_so_far = round(pitches_so_far * dyn_csw),
    runs_allowed_so_far = stats::rpois(n, 1.0),
    pitches_in_cur_inn = sample(8:28, n, replace = TRUE),
    runs_in_cur_inn = stats::rpois(n, 0.3),
    bb_in_cur_inn = stats::rbinom(n, 2L, 0.15),
    score_diff = sample(-4:4, n, replace = TRUE),
    abs_score_diff = abs(score_diff),
    dv_ff = stats::rnorm(n, 0, 0.8),
    dv_ff_in_game = stats::rnorm(n, 0, 0.5),
    dspin_ff = stats::rnorm(n, 0, 40),
    dext_ff = stats::rnorm(n, 0, 0.1),
    drel_drift = abs(stats::rnorm(n, 0.1, 0.05)),
    bp_pitches_3d = stats::runif(n, 40, 180),
    bp_pitches_7d = stats::runif(n, 150, 400),
    hooked_before_next = stats::rbinom(n, 1L, stats::plogis(-5.5 + 0.055 * pitches_so_far + 0.4 * inning)),
    rem_bf = pmax(0L, round((1 - hooked_before_next) * stats::rpois(n, pmax(1, 14 - 2 * inning)))),
    k_rem = stats::rbinom(n, rem_bf, pmin(pmax(0.08 + 0.7 * dyn_whiff + 0.4 * next3_k_prior, 0.05), 0.60))
  )
  tr <- df[1:220, ]; te <- df[221:300, ]
  fit_m4 <- fit_live_hook_survival(tr, newdata = te, cross_fit = TRUE)
  expect_true(isTRUE(fit_m4$used_whiff))
  expect_true(isTRUE(fit_m4$used_next3))
  expect_true("next3_k_prior" %in% names(stats::coef(fit_m4$fit_k_rem)))
  expect_equal(predict_live_hook_survival(fit_m4, te), fit_m4$predictions, tolerance = 1e-12)
  expect_error(predict_live_hook_survival(fit_m4, te[, setdiff(names(te), "next3_k_prior")]), "next3_k_prior")
})


test_that("lineup_pocket_k_features with batting_order_df unlocks exact next3_k_prior at End of Inning 1", {
  p <- tibble::tibble(
    game_pk = 9001L,
    game_date = as.Date("2026-07-10"),
    half_inning = "top",
    inning = 1L,
    at_bat_index = 1:3,
    pitch_number = 1L,
    batter_id = 101:103,
    is_last_pitch_of_pa = TRUE,
    is_strikeout_pa = c(FALSE, FALSE, FALSE)
  )
  seed <- tibble::tibble(
    batter_id = 101:109,
    pa_seed = rep(100, 9L),
    k_seed  = c(10, 10, 10, 40, 40, 40, 20, 20, 20)
  )
  bo <- tibble::tibble(
    game_pk = 9001L,
    half_inning = "top",
    slot = 1:9,
    batter_id = 101:109
  )
  out_no_bo <- lineup_pocket_k_features(p, batter_seed_df = seed, innings = 1:5)
  out_bo    <- lineup_pocket_k_features(p, batter_seed_df = seed, batting_order_df = bo, innings = 1:5)

  expect_equal(out_no_bo$known_next3, 0L)
  expect_equal(out_bo$known_next3, 1L)
  expect_equal(out_bo$next3_k_prior, (40 + 100 * 0.224) / 200, tolerance = 1e-6)

  expect_error(
    lineup_pocket_k_features(p, batting_order_df = tibble::tibble(game_pk = 9001L)),
    "missing required columns"
  )
})


test_that("Release #10: normalize_pitcher_key normalizes accents and punctuation", {
  expect_equal(normalize_pitcher_key(c("Jos\u00e9 Berr\u00edos", "Gerrit Cole ", "A.J. Puk")),
               c("joseberrios", "gerritcole", "ajpuk"))
})

test_that("Release #10: apply_september_k_calibration is no-op when disabled or pre-September", {
  mu <- c(3.0, 2.5, 2.0, 1.5, 1.0)
  inns <- 1:5
  jul_dates <- rep(as.Date("2026-07-15"), 5)
  sep_dates <- rep(as.Date("2026-09-15"), 5)

  expect_equal(apply_september_k_calibration(mu, inns, sep_dates, enabled = FALSE), mu)
  expect_equal(apply_september_k_calibration(mu, inns, jul_dates, enabled = TRUE), mu)
  # Audit #14 Fix #4: strict bit-for-bit no-op below 0.05 outside September
  tiny_mu <- c(0.001, 0.01, 0.04, 1.0, 2.0)
  expect_identical(apply_september_k_calibration(tiny_mu, inns, jul_dates, enabled = TRUE), tiny_mu)

  cal_sep <- apply_september_k_calibration(mu, inns, sep_dates, enabled = TRUE)
  expect_gt(cal_sep[1], mu[1])   # Inning 1: +0.0148
  expect_lt(cal_sep[4], mu[4])   # Inning 4: -0.0362
  expect_lt(cal_sep[5], mu[5])   # Inning 5: -0.0614
  expect_error(apply_september_k_calibration(c(-1.0), 1L, as.Date("2026-09-15"), enabled = TRUE))
})

test_that("Release #10: score_live_pitchnet_checkpoints R->Python bridge enforces strict causality", {
  lake_root <- Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")
  ckpt <- file.path(lake_root, "models", "pitchnet_v1.pt")
  scorer <- file.path(lake_root, "python", "pitchnet", "score_live.py")
  testthat::skip_if_not(file.exists(ckpt) && file.exists(scorer),
                        "Local PitchNet checkpoint/scorer not present in check sandbox")

  rows <- list()
  k <- 0L
  for (inn in 1:3) {
    for (ab in 1:3) {
      for (pn in 1:4) {
        k <- k + 1L
        rows[[k]] <- data.frame(
          game_pk = 999002L, pitcher_id = 543037L, half_inning = "top",
          inning = inn, at_bat_index = (inn - 1L) * 3L + ab, pitch_number = pn,
          start_speed = 95.0 - 0.1 * inn, spin_rate = 2350, pfx_x = -0.4, pfx_z = 1.2,
          px = 0.1 * ((-1)^pn), pz = 2.5, pitch_type = ifelse(pn %% 2L == 1L, "FF", "SL"),
          p_throws = "R", stand = ifelse(ab %% 2L == 0L, "L", "R"),
          balls = min(pn - 1L, 3L), strikes = min(pn - 1L, 2L), outs = ab - 1L,
          stringsAsFactors = FALSE
        )
      }
    }
  }
  df_full <- do.call(rbind, rows)
  df_inn2 <- df_full[df_full$inning <= 2L, ]

  res_inn2 <- score_live_pitchnet_checkpoints(df_inn2, checkpoint_path = ckpt, repo_root = lake_root)
  res_full <- score_live_pitchnet_checkpoints(df_full, checkpoint_path = ckpt, repo_root = lake_root)

  expect_equal(nrow(res_inn2), 2L)
  expect_equal(nrow(res_full), 3L)
  expect_equal(res_inn2$pn_csw_p_cum, res_full$pn_csw_p_cum[1:2], tolerance = 1e-6)
  expect_equal(res_inn2$pn_whiff_p_cum, res_full$pn_whiff_p_cum[1:2], tolerance = 1e-6)
  expect_true(all(res_full$pn_csw_p_cum >= 0 & res_full$pn_csw_p_cum <= 1))

  # Audit #14 Fix #5: inning > max_inning returns clean 0-row typed tibble
  df_inn6 <- df_full[1:4, ]; df_inn6$inning <- 6L
  res_empty <- score_live_pitchnet_checkpoints(df_inn6, checkpoint_path = ckpt, repo_root = lake_root, max_inning = 5L)
  expect_equal(nrow(res_empty), 0L)
  expect_true("pn_csw_p_cum" %in% names(res_empty))
})

lineup_slot_fixture <- function(at_bat_index, batter_id, inning, event) {
  tibble::tibble(
    game_pk = 7001L, game_date = as.Date("2026-06-01"), half_inning = "top",
    inning = as.integer(inning), at_bat_index = as.integer(at_bat_index),
    pitch_number = 1L, batter_id = as.integer(batter_id),
    is_last_pitch_of_pa = TRUE, is_strikeout_pa = FALSE, pa_event_type = event
  )
}
lineup_slot_order <- tibble::tibble(game_pk = 7001L, half_inning = "top", slot = 1:9, batter_id = 1:9)
lineup_slot_seed <- tibble::tibble(batter_id = 1:9, pa_seed = 1000, k_seed = seq(50, 450, by = 50))
lineup_next3 <- function(ids) mean((lineup_slot_seed$k_seed[ids] + 100 * 0.224) / 1100)

test_that("an inning-ending baserunning out does not use up a lineup slot", {
  # Batter 3 is at the plate when a runner is caught stealing, then leads off inning 2.
  p <- lineup_slot_fixture(
    at_bat_index = 0:2, batter_id = 1:3, inning = 1,
    event = c("single", "field_out", "caught_stealing_2b")
  )
  out <- lineup_pocket_k_features(p, lineup_slot_seed, lineup_slot_order, innings = 1L)
  expect_equal(out$next3_k_prior, lineup_next3(3:5))
})

test_that("a mid-inning zero-pitch intentional walk uses up a lineup slot", {
  # at_bat_index 1 (batter 2, automatic walk) has no pitch rows.
  p <- lineup_slot_fixture(
    at_bat_index = c(0, 2, 3, 4), batter_id = c(1, 3, 4, 5), inning = 1,
    event = c("field_out", "field_out", "field_out", "single")
  )
  out <- lineup_pocket_k_features(p, lineup_slot_seed, lineup_slot_order, innings = 1L)
  expect_equal(out$next3_k_prior, lineup_next3(6:8))
})

test_that("at_bat_index gaps between half-innings do not move the lineup", {
  # Indices 3-6 belong to the other team's half.
  p <- lineup_slot_fixture(
    at_bat_index = c(0:2, 7:9), batter_id = 1:6, inning = c(1, 1, 1, 2, 2, 2),
    event = "field_out"
  )
  out <- lineup_pocket_k_features(p, lineup_slot_seed, lineup_slot_order, innings = 1:2)
  expect_equal(out$next3_k_prior, c(lineup_next3(4:6), lineup_next3(7:9)))
})

test_that("lineup_pocket_k_features skips inning-ending baserunning outs and counts zero-pitch IBBs", {
  seed_df <- tibble::tibble(batter_id = 1:9, pa_seed = rep(1000.0, 9L),
                            k_seed = c(rep(400.0, 3L), rep(200.0, 3L), rep(100.0, 3L)))
  exp_456 <- (200.0 + 100.0 * 0.224) / 1100.0
  mk <- function(inning, idx, batter, evt) tibble::tibble(
    game_pk = 1001L, game_date = as.Date("2026-04-01"), half_inning = "top", inning = inning,
    at_bat_index = idx, pitch_number = 1L, batter_id = batter, is_last_pitch_of_pa = TRUE,
    is_strikeout_pa = FALSE, pa_event_type = evt)

  # Inning 2 ends on a caught stealing with batter 9 up; batter 9 leads off inning 3.
  cs <- mk(c(rep(1L, 4L), rep(2L, 5L), rep(3L, 4L)), 1:13, c(1:9, 9L, 1:3),
           c(rep("field_out", 8L), "caught_stealing_2b", rep("field_out", 4L)))
  pk_cs <- lineup_pocket_k_features(cs, batter_seed_df = seed_df, innings = 3L)
  expect_equal(pk_cs$known_next3, 1L)
  expect_equal(pk_cs$next3_k_prior, exp_456, tolerance = 1e-9)
  # The caught-stealing row is not a PA for batter 9's K prior either.
  expect_equal(pk_cs$lineup_k_prior, lineup_pocket_k_features(cs[-9, ], batter_seed_df = seed_df, innings = 3L)$lineup_k_prior)

  # Batter 1 is intentionally walked without a pitch in inning 3: at_bat_index 10 is missing.
  ibb <- mk(c(rep(1L, 4L), rep(2L, 4L), rep(3L, 3L)), c(1:9, 11L, 12L), c(1:9, 2L, 3L), "field_out")
  pk_ibb <- lineup_pocket_k_features(ibb, batter_seed_df = seed_df, innings = 3L)
  expect_equal(pk_ibb$next3_k_prior, exp_456, tolerance = 1e-9)

  # Without pa_event_type the function still runs (old telemetry), and gaps are still used.
  expect_equal(lineup_pocket_k_features(ibb[, setdiff(names(ibb), "pa_event_type")],
                                        batter_seed_df = seed_df, innings = 3L)$next3_k_prior,
               exp_456, tolerance = 1e-9)
})

test_that("lineup_zero_pitch_pa_gaps only fills gaps inside one half-inning", {
  x <- data.frame(game_pk = c(1L, 1L, 1L, 1L, 2L, 2L), game_date = as.Date("2026-04-01"),
                  half_inning = c("top", "top", "bottom", "bottom", "top", "top"),
                  inning = c(1L, 1L, 1L, 1L, 1L, 1L), at_bat_index = c(0, 3, 5, 6, 0, 1))
  g <- lineup_zero_pitch_pa_gaps(x)
  # Game 1: indexes 1-2 are missing inside the top half -> 2 PAs; index 4 is at the
  # top/bottom boundary -> ignored. Game 2 has no gap, and games never bridge.
  expect_equal(g$at_bat_index, c(1, 2))
  expect_true(all(g$half_inning == "top" & g$game_pk == 1L))
  expect_equal(nrow(lineup_zero_pitch_pa_gaps(x[0, ])), 0L)
  expect_true(lineup_is_non_pa_event("pickoff_caught_stealing_2b"))
  expect_false(any(lineup_is_non_pa_event(c("strikeout", "intent_walk", NA))))
})

test_that("fit_live_hook_survival supports stage2_extra_terms without altering Stage 1", {
  set.seed(73)
  n <- 180L
  df <- tibble::tibble(
    game_date = as.Date("2026-04-01") + (seq_len(n) %% 30L),
    mu_so = stats::runif(n, 4.0, 7.0),
    dyn_csw = stats::runif(n, 0.24, 0.34),
    dyn_k = stats::runif(n, 0.16, 0.30),
    inning = sample(1:3, n, replace = TRUE),
    pitches_so_far = sample(15:65, n, replace = TRUE),
    bf_so_far = sample(4:15, n, replace = TRUE),
    is_tto2p = as.integer(stats::runif(n) > 0.6),
    k_so_far = sample(0:5, n, replace = TRUE),
    bb_so_far = sample(0:3, n, replace = TRUE),
    csw_so_far = sample(4:20, n, replace = TRUE),
    runs_allowed_so_far = sample(0:4, n, replace = TRUE),
    pitches_in_cur_inn = sample(10:25, n, replace = TRUE),
    runs_in_cur_inn = sample(0:2, n, replace = TRUE),
    bb_in_cur_inn = sample(0:2, n, replace = TRUE),
    score_diff = sample(-3:3, n, replace = TRUE),
    abs_score_diff = abs(score_diff),
    dv_ff = stats::rnorm(n, 0, 0.5),
    dv_ff_in_game = stats::rnorm(n, 0, 0.5),
    dspin_ff = stats::rnorm(n, 0, 40),
    dext_ff = stats::rnorm(n, 0, 0.1),
    drel_drift = abs(stats::rnorm(n, 0.1, 0.05)),
    pn21_csw_post = stats::runif(n, 0.25, 0.35),
    c99_mu_k = stats::runif(n, 3.5, 7.5),
    hooked_before_next = stats::rbinom(n, 1, 0.15),
    rem_bf = stats::rpois(n, 10) + 1L,
    k_rem = stats::rnbinom(n, mu = 3, size = 4)
  )
  tr <- df[1:140, ]
  te <- df[141:180, ]

  f_base <- fit_live_hook_survival(tr, newdata = te, cross_fit = FALSE)
  f_s2   <- fit_live_hook_survival(tr, newdata = te, cross_fit = FALSE,
                                   stage2_extra_terms = c("pn21_csw_post", "c99_mu_k"))

  expect_equal(f_s2$stage2_extra_terms, c("pn21_csw_post", "c99_mu_k"))
  expect_false("pn21_csw_post" %in% names(stats::coef(f_s2$fit_hook)))
  expect_false("pn21_csw_post" %in% names(stats::coef(f_s2$fit_rem_bf)))
  expect_true(all(c("pn21_csw_post", "c99_mu_k") %in% names(stats::coef(f_s2$fit_k_rem))))
  expect_equal(f_s2$predictions$p_hook_next, f_base$predictions$p_hook_next, tolerance = 1e-12)
  expect_equal(f_s2$predictions$e_rem_bf, f_base$predictions$e_rem_bf, tolerance = 1e-12)

  p_te <- predict_live_hook_survival(f_s2, te)
  expect_equal(p_te$mu_rem, f_s2$predictions$mu_rem, tolerance = 1e-12)
  expect_error(fit_live_hook_survival(tr, stage2_extra_terms = NA_character_), "character vector")
})

test_that("score_live_pitchnet_v21_checkpoints validates inputs and runs pure-ONNX roundtrip", {
  expect_error(score_live_pitchnet_v21_checkpoints(data.frame()), "non-empty")
  expect_error(
    score_live_pitchnet_v21_checkpoints(data.frame(game_pk = 1L), onnx_path = "/nonexistent/model.onnx"),
    "ONNX model not found"
  )
  repo <- default_lake()
  onnx_p <- file.path(repo, "models", "pitchnet_v21.onnx")
  meta_p <- file.path(repo, "models", "pitchnet_v21_meta.json")
  skip_if_not(file.exists(onnx_p) && file.exists(meta_p), "PitchNet v2.1 ONNX artifact not present")

  df <- data.frame(
    game_pk = rep(999002L, 6L),
    pitcher_id = rep(605151L, 6L),
    half_inning = rep("top", 6L),
    inning = c(1L, 1L, 1L, 2L, 2L, 2L),
    at_bat_index = c(1L, 1L, 2L, 3L, 3L, 4L),
    pitch_number = c(1L, 2L, 1L, 1L, 2L, 1L),
    call_code = c("S", "B", "C", "S", "B", "S"),
    balls = c(0L, 1L, 0L, 0L, 1L, 0L),
    strikes = c(1L, 1L, 1L, 1L, 1L, 1L),
    outs_before = c(0L, 0L, 1L, 0L, 0L, 1L),
    pitch_type = c("FF", "SL", "FF", "FF", "CH", "SL"),
    p_throws = rep("R", 6L),
    stand = c("R", "R", "L", "L", "L", "R"),
    start_speed = c(95.0, 86.0, 96.0, 94.5, 84.0, 85.5),
    spin_rate = rep(2350.0, 6L),
    spin_direction = rep(200.0, 6L),
    pfx_x = rep(-4.0, 6L),
    pfx_z = rep(10.0, 6L),
    rel_x = rep(-1.8, 6L),
    rel_z = rep(5.9, 6L),
    extension = rep(6.4, 6L),
    plate_x = rep(0.1, 6L),
    plate_z = rep(2.5, 6L),
    sz_top = rep(3.4, 6L),
    sz_bot = rep(1.6, 6L)
  )
  out <- score_live_pitchnet_v21_checkpoints(df, onnx_path = onnx_p, meta_path = meta_p, repo_root = repo)
  expect_equal(nrow(out), 2L)
  expect_true(all(c("pn21_n_cum", "pn21_csw_cum", "pn21_whiff_cum", "pn21_k_cum", "pn21_ewoba_cum", "pn21_ent_cum") %in% names(out)))
  expect_equal(out$pn21_n_cum, c(3L, 6L))
})
