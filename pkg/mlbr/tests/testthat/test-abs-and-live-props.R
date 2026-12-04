test_that("abs_zone_boundary_features computes exact boundary band and strictly causal CSOE", {
  df <- tibble::tibble(
    game_pk = c(1L, 1L, 1L, 2L, 2L, 3L),
    game_date = as.Date(c("2026-04-01", "2026-04-01", "2026-04-01",
                          "2026-04-02", "2026-04-02", "2026-04-03")),
    umpire_id = c(100L, 100L, 100L, 100L, 100L, 100L),
    fielder_2 = c(200L, 200L, 200L, 200L, 200L, 200L),
    plate_x = c(0.90, 0.00, 1.50, 0.90, 0.80, 0.90),
    plate_z = c(2.50, 2.50, 2.50, 2.50, 2.50, 2.50),
    sz_top = rep(3.5, 6),
    sz_bot = rep(1.5, 6),
    description = c("called_strike", "called_strike", "ball",
                    "called_strike", "ball", "ball")
  )

  res <- abs_zone_boundary_features(df, band_ft = 0.25, prior_n = 10)
  expect_equal(nrow(res$pitches), 6L)
  # Pitch 1 (x=0.90, outside by 0.0667 ft) is in boundary band; Pitch 2 (x=0.00) & Pitch 3 (x=1.50) are not
  expect_equal(res$pitches$in_boundary_band[1:3], c(TRUE, FALSE, FALSE))
  expect_equal(res$pitches$in_true_zone[1:3], c(0L, 1L, 0L))

  # Day 1 must have strictly causal CSOE = 0.0 (no prior dates)
  gc <- res$game_csoe[order(res$game_csoe$game_date), ]
  expect_equal(gc$ump_csoe_eb[1], 0.0)
  expect_equal(gc$catcher_csoe_eb[1], 0.0)
  # Day 2 sees Day 1's +1 csoe_raw (1 pitch) -> 1 / (1 + 10)
  expect_equal(gc$ump_csoe_eb[2], 1 / 11, tolerance = 1e-8)
  expect_equal(gc$catcher_csoe_eb[2], 1 / 11, tolerance = 1e-8)
  # Day 3 sees Day 1 (+1) + Day 2 (+1 on pitch 4, -1 on pitch 5) = +1 across 3 pitches -> 1 / 13
  expect_equal(gc$ump_csoe_eb[3], 1 / 13, tolerance = 1e-8)
})

test_that("abs_zone_boundary_features fails fast on missing cols or NA dates", {
  expect_error(abs_zone_boundary_features(tibble::tibble(game_pk = 1L)), "missing required columns")
  bad <- tibble::tibble(
    game_pk = 1L, game_date = as.Date(NA), plate_x = 0, plate_z = 2.5,
    sz_top = 3.5, sz_bot = 1.5, description = "ball"
  )
  expect_error(abs_zone_boundary_features(bad), "NA or unparseable")
})

test_that("live_count_prop_prob handles cleared strikes, Poisson, and Negative Binomial tails", {
  # Already cleared
  expect_equal(live_count_prop_prob(obs_count = 5, rem_mean = 1.2, strike = 5), 1.0)
  expect_equal(live_count_prop_prob(obs_count = 5, rem_mean = 1.2, strike = 4.5), 1.0)
  # Exact Poisson: need >= 2 remaining with lambda = 1.5
  expect_equal(
    live_count_prop_prob(obs_count = 3, rem_mean = 1.5, strike = 5, overdispersion = 0),
    ppois(1, lambda = 1.5, lower.tail = FALSE),
    tolerance = 1e-10
  )
  # Exact Negative Binomial: overdispersion = 0.5 -> size = 2
  expect_equal(
    live_count_prop_prob(obs_count = 1, rem_mean = 2.0, strike = 3.5, overdispersion = 0.5),
    pnbinom(2, size = 2, mu = 2.0, lower.tail = FALSE),
    tolerance = 1e-10
  )
  # Fail-fast guards
  expect_error(live_count_prop_prob(-1, 1, 2), "non-negative")
  expect_error(live_count_prop_prob(0, -0.1, 2), "non-negative")
  expect_error(live_count_prop_prob(0, 1, 2, overdispersion = -0.1), ">= 0")
})

test_that("abs_zone_boundary_features carries forward d < t CSOE on days with 0 boundary pitches", {
  df <- tibble::tibble(
    game_pk   = c(1L, 2L),
    game_date = as.Date(c("2026-04-01", "2026-04-02")),
    umpire_id = c(100L, 100L),
    fielder_2 = c(200L, 200L),
    plate_x   = c(0.90, 0.00),  # Day 1 is in boundary band; Day 2 is dead-center (NOT in band)
    plate_z   = c(2.50, 2.50),
    sz_top    = c(3.50, 3.50),
    sz_bot    = c(1.50, 1.50),
    description = c("called_strike", "called_strike")
  )
  res <- abs_zone_boundary_features(df, band_ft = 0.25, prior_n = 10)
  gc <- res$game_csoe[order(res$game_csoe$game_date), ]
  expect_equal(gc$ump_csoe_eb[1], 0.0)
  expect_equal(gc$ump_csoe_eb[2], 1 / 11, tolerance = 1e-8)
  expect_equal(gc$catcher_csoe_eb[2], 1 / 11, tolerance = 1e-8)
})
