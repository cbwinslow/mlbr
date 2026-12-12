test_that("compute_pitchnet_daily_shifts is strictly causal and resets across seasons", {
  daily <- data.frame(
    season = c(2025L, 2025L, 2025L, 2026L, 2026L),
    game_date = as.Date(c("2025-04-01", "2025-04-02", "2025-04-03", "2026-04-01", "2026-04-02")),
    n_p = c(1000, 1000, 1000, 1000, 1000),
    sum_y = c(260, 260, 999, 270, 270),
    sum_p = c(290, 290, 290, 290, 290)
  )

  sh <- compute_pitchnet_daily_shifts(
    daily, season_col = "season", n0 = 5000, prior_rate = 0.285
  )

  # Day 1 of each season must have zero shift (no same-day or prior-season leakage)
  expect_equal(sh$cum_n_prior[sh$game_date == as.Date("2025-04-01")], 0)
  expect_equal(sh$delta_logit[sh$game_date == as.Date("2025-04-01")], 0)
  expect_equal(sh$cum_n_prior[sh$game_date == as.Date("2026-04-01")], 0)
  expect_equal(sh$delta_logit[sh$game_date == as.Date("2026-04-01")], 0)

  # Perturbing day 3 actuals must NOT change day 1 or day 2 shifts
  daily_pert <- daily
  daily_pert$sum_y[3] <- 10
  sh_pert <- compute_pitchnet_daily_shifts(
    daily_pert, season_col = "season", n0 = 5000, prior_rate = 0.285
  )
  expect_equal(sh$delta_logit[1:3], sh_pert$delta_logit[1:3])

  # Over-prediction (sum_y < sum_p) must yield negative logit shift on day 2
  expect_lt(sh$delta_logit[sh$game_date == as.Date("2025-04-02")], 0)
  expect_lt(sh$delta_logit[sh$game_date == as.Date("2026-04-02")], 0)
})

test_that("recalibrate_pitchnet_online preserves row order and reduces drifted logloss", {
  set.seed(42)
  d1 <- data.frame(
    game_year = 2026L,
    game_date = as.Date("2026-04-01"),
    pn_p_csw = rep(0.30, 5000),
    actual_csw = rbinom(5000, 1, 0.26)
  )
  d2 <- data.frame(
    game_year = 2026L,
    game_date = as.Date("2026-04-02"),
    pn_p_csw = rep(0.30, 5000),
    actual_csw = rbinom(5000, 1, 0.26)
  )
  # Intentionally interleave rows to verify order preservation
  df <- rbind(d2[1:100, ], d1, d2[101:5000, ])
  df$row_id <- seq_len(nrow(df))

  res <- recalibrate_pitchnet_online(
    df,
    prob_col = "pn_p_csw",
    actual_col = "actual_csw",
    season_col = "game_year",
    n0 = 5000,
    prior_rate = 0.285
  )

  expect_equal(res$row_id, df$row_id)
  expect_true(all(res$pn_p_csw_delta_logit[res$game_date == as.Date("2026-04-01")] == 0))
  expect_true(all(res$pn_p_csw_delta_logit[res$game_date == as.Date("2026-04-02")] < 0))

  # Day 2 calibrated mean should move closer to 0.26 than raw 0.30
  d2_rows <- res$game_date == as.Date("2026-04-02")
  expect_lt(mean(res$pn_p_csw_cal[d2_rows]), 0.30)
  expect_gt(mean(res$pn_p_csw_cal[d2_rows]), 0.25)

  ll <- function(y, p) -mean(y * log(p) + (1 - y) * log(1 - p))
  expect_lt(
    ll(res$actual_csw[d2_rows], res$pn_p_csw_cal[d2_rows]),
    ll(res$actual_csw[d2_rows], res$pn_p_csw[d2_rows])
  )
})

test_that("recalibrate_pitchnet_online fails fast on invalid inputs", {
  df <- data.frame(game_date = as.Date("2026-04-01"), p = 0.3, y = 1)
  expect_error(recalibrate_pitchnet_online(df, "missing", "y"), "missing required")
  expect_error(recalibrate_pitchnet_online(df, "p", "y", n0 = -1), "non-negative")
  expect_error(recalibrate_pitchnet_online(df, "p", "y", prior_rate = 1.5), "prior_rate")
  expect_error(recalibrate_pitchnet_online(df[0, , drop = FALSE], "p", "y", n0 = -1), "non-negative")
  expect_error(recalibrate_pitchnet_online(data.frame(game_date = as.Date("2026-04-01"), p = 1.2, y = 1), "p", "y"), "within \\[0, 1\\]")
  expect_error(
    compute_pitchnet_daily_shifts(
      data.frame(game_date = as.Date(c("2026-04-01", "2026-04-01")), n_p = c(10, 10), sum_y = c(2, 3), sum_p = c(3, 3))
    ),
    "at most one row"
  )
})
