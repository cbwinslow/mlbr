library(testthat)
library(tibble)

# Load the code from this checkout (not a fixed path), whether run from the repo root or tests/.
source(file.path(if (file.exists("R/report_paper_trading.R")) "." else "..", "R/report_paper_trading.R"))

test_that("compute_paper_health handles OK, WARN, HALT, and NO_DATA circuit states", {
  empty_d <- tibble(game_date = as.Date(character()), n_orders = integer(),
                    n_settled = integer(), settled_stake = numeric(), settled_pnl_usd = numeric())
  expect_equal(compute_paper_health(empty_d)$circuit_status, "NO_DATA")

  ok_d <- tibble(
    game_date = as.Date("2026-07-01") + 0:5,
    n_orders = rep(10L, 6L), n_settled = rep(10L, 6L),
    settled_stake = rep(500, 6L), settled_pnl_usd = c(60, 40, -20, 80, 50, 70),
    depth_cap_rate = rep(0.10, 6L)
  )
  h_ok <- compute_paper_health(ok_d)
  expect_equal(h_ok$circuit_status, "OK")
  expect_equal(h_ok$cum_pnl_usd, 280)
  expect_equal(h_ok$cum_roi, 280 / 3000, tolerance = 1e-9)
  expect_true(is.finite(h_ok$ann_sharpe))

  warn_d <- ok_d
  warn_d$settled_pnl_usd <- c(100, -300, -300, -300, -100, 0) # ~-10% 5d DD -> WARN
  expect_equal(compute_paper_health(warn_d)$circuit_status, "WARN")

  halt_d <- ok_d
  halt_d$settled_pnl_usd <- c(-1000, -1000, -800, 0, 0, 0) # -28% DD -> HALT
  expect_equal(compute_paper_health(halt_d)$circuit_status, "HALT")

  expect_error(compute_paper_health(ok_d[, -1]), "missing required columns")
})


test_that("compute_paper_health recovers from WARN back to OK after bankroll rebounds", {
  rec_d <- tibble(
    game_date = as.Date("2026-07-01") + 0:9,
    n_orders = rep(10L, 10L), n_settled = rep(10L, 10L),
    settled_stake = rep(500, 10L),
    # Days 1-3 dip -9% (WARN), Days 4-10 rebound strongly to new highs (OK)
    settled_pnl_usd = c(-300, -300, -300, 400, 400, 400, 300, 300, 300, 300)
  )
  h <- compute_paper_health(rec_d)
  expect_equal(h$circuit_status, "OK")
  expect_lt(h$worst_5d_dd, -0.08)
  expect_equal(h$cur_5d_dd, 0.0)
  expect_true(is.na(h$avg_logloss))
  expect_true(is.na(h$avg_pn_shadow_coverage))
})

test_that("compute_paper_health aggregates n_settled-weighted calibration and PitchNet shadow coverage", {
  cal_d <- tibble(
    game_date          = as.Date(c("2026-07-01", "2026-07-02")),
    n_orders           = c(10L, 30L),
    n_settled          = c(10L, 30L),
    settled_stake      = c(500, 1500),
    settled_pnl_usd    = c(50, 150),
    settled_logloss    = c(0.40, 0.44),
    settled_brier      = c(0.12, 0.16),
    pn_shadow_coverage = c(1.00, 0.80)
  )
  h <- compute_paper_health(cal_d)
  expect_equal(h$avg_logloss, (10 * 0.40 + 30 * 0.44) / 40, tolerance = 1e-9)
  expect_equal(h$avg_brier, (10 * 0.12 + 30 * 0.16) / 40, tolerance = 1e-9)
  expect_equal(h$avg_pn_shadow_coverage, (10 * 1.00 + 30 * 0.80) / 40, tolerance = 1e-9)

  # Mixed-NA day must be excluded from both numerator and denominator
  cal_na <- cal_d
  cal_na$pn_shadow_coverage[1] <- NA_real_
  expect_equal(compute_paper_health(cal_na)$avg_pn_shadow_coverage, 0.80, tolerance = 1e-9)
})

test_that("compute_paper_health uses payout-normalized Shafer Z_d in [-1, 1] without collapsing on underdog wins", {
  # Binary $1 contracts bought at 15c (25 contracts, stake $3.75, win pays +$21.25 -> +567% stake ROI)
  # Old stake-normalized formula hit 1 - 0.20*5.0 = 0 -> clamped to 1e-12!
  # Payout-normalized Z_d = 21.25 / 25 = +0.85 -> 1 - 0.20*0.85 = 0.83 strictly > 0.
  dog_d <- tibble(
    game_date         = as.Date("2027-04-01") + 0:1,
    n_orders          = c(1L, 1L),
    n_settled         = c(1L, 1L),
    settled_contracts = c(25L, 25L),
    settled_stake     = c(3.75, 12.50),
    settled_pnl_usd   = c(21.25, -12.50)
  )
  h <- compute_paper_health(dog_d)
  expect_equal(h$shafer_norm, "payout")
  z1 <- 21.25 / 25.0
  z2 <- -12.50 / 25.0
  expect_equal(h$shafer_e_val, (1 + 0.02 * z1) * (1 + 0.02 * z2), tolerance = 1e-9)
  expect_equal(h$shafer_kill_e, (1 - 0.20 * z1) * (1 - 0.20 * z2), tolerance = 1e-9)
  expect_gt(h$shafer_kill_e, 0.5)

  # Legacy table without contract counts falls back to stake_bounded [-1, 1] without collapsing
  leg_d <- dog_d |> select(-settled_contracts)
  h_leg <- compute_paper_health(leg_d)
  expect_equal(h_leg$shafer_norm, "stake_bounded")
  expect_equal(h_leg$shafer_kill_e, (1 - 0.20 * 1.0) * (1 - 0.20 * (-1.0)), tolerance = 1e-9)

  # Non-finite settled_pnl_usd on a settled day must fail fast
  bad_na <- dog_d
  bad_na$settled_pnl_usd[2] <- NA_real_
  expect_error(compute_paper_health(bad_na), "non-finite settled_pnl_usd")
})
