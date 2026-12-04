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
