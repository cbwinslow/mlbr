test_that("EXP-034 T2 challenger is retained on 2nd-half degradation", {
  g <- gate_promotion(
    incumbent_logloss    = 0.691091, challenger_logloss    = 0.690473,
    incumbent_logloss_2h = 0.693035, challenger_logloss_2h = 0.693501
  )
  expect_false(g$promote)
  expect_equal(g$decision, "RETAIN")
  expect_equal(g$checks$status[g$checks$check == "oos_logloss"], "PASS")
  expect_equal(g$checks$status[g$checks$check == "oos_2h_stability"], "FAIL")
  expect_match(g$reasons, "oos_2h_stability")
  expect_equal(g$metrics$delta_logloss_bps, -6.18, tolerance = 1e-6)
})

test_that("a challenger that improves both halves is promoted", {
  g <- gate_promotion(
    incumbent_logloss    = 0.691091, challenger_logloss    = 0.690473,
    incumbent_logloss_2h = 0.693035, challenger_logloss_2h = 0.692900
  )
  expect_true(g$promote)
  expect_equal(g$decision, "PROMOTE")
  expect_true(all(g$checks$status %in% c("PASS", "not_applicable")))
})

test_that("a challenger with no OOS gain is retained", {
  g <- gate_promotion(
    incumbent_logloss    = 0.690, challenger_logloss    = 0.692,
    incumbent_logloss_2h = 0.690, challenger_logloss_2h = 0.691
  )
  expect_false(g$promote)
  expect_equal(g$checks$status[g$checks$check == "oos_logloss"], "FAIL")
})

test_that("the training AIC screen blocks a worse-fit challenger", {
  g <- gate_promotion(
    incumbent_logloss    = 0.691091, challenger_logloss    = 0.690473,
    incumbent_logloss_2h = 0.693035, challenger_logloss_2h = 0.693001,
    incumbent_aic = 3340, challenger_aic = 3344.07
  )
  expect_false(g$promote)
  expect_equal(g$checks$status[g$checks$check == "training_aic_screen"], "FAIL")
})

test_that("omitted AIC is reported as not_applicable, not as a silent pass", {
  g <- gate_promotion(
    incumbent_logloss    = 0.691, challenger_logloss    = 0.689,
    incumbent_logloss_2h = 0.693, challenger_logloss_2h = 0.692
  )
  expect_equal(g$checks$status[g$checks$check == "training_aic_screen"], "not_applicable")
  expect_true(g$promote)
})

test_that("a minimum gain threshold is enforced", {
  g <- gate_promotion(
    incumbent_logloss    = 0.6910, challenger_logloss    = 0.6909,
    incumbent_logloss_2h = 0.6930, challenger_logloss_2h = 0.6929,
    min_logloss_gain_bps = 5
  )
  expect_false(g$promote)
  expect_equal(g$checks$status[g$checks$check == "oos_logloss"], "FAIL")
})

test_that("an optional AUC floor blocks a challenger that loses discrimination", {
  g <- gate_promotion(
    incumbent_logloss    = 0.691, challenger_logloss    = 0.689,
    incumbent_logloss_2h = 0.693, challenger_logloss_2h = 0.692,
    incumbent_auc = 0.5512, challenger_auc = 0.5437
  )
  expect_false(g$promote)
  expect_equal(g$checks$status[g$checks$check == "oos_auc"], "FAIL")
})

test_that("malformed inputs error rather than returning a decision", {
  expect_error(
    gate_promotion(0.69, 0.68, 0.69, 0.68, incumbent_aic = 10),
    "supplied together"
  )
  expect_error(
    gate_promotion(0.69, NA_real_, 0.69, 0.68),
    "finite numeric"
  )
  expect_error(
    gate_promotion(0.69, 0.68, 0.69, 0.68, incumbent_auc = 0.6),
    "supplied together"
  )
})

# ---------------------------------------------------------------------------
# gate_bootstrap()
# ---------------------------------------------------------------------------

test_that("identical forecasts show a zero difference and no significance", {
  set.seed(42)
  y <- rbinom(600, 1, 0.45)
  p <- rep(0.45, 600)
  b <- gate_bootstrap(y, p, p, n_boot = 500)
  expect_equal(b$delta_bps, 0, tolerance = 1e-9)
  expect_false(b$significant)
  expect_equal(b$lo_bps, 0, tolerance = 1e-9)
  expect_equal(b$hi_bps, 0, tolerance = 1e-9)
})

test_that("a genuinely better challenger is detected as significant", {
  set.seed(7)
  n <- 4000
  y <- rbinom(n, 1, 0.45)
  p_inc <- rep(0.45, n)
  # A clairvoyant challenger: small, well-calibrated edge toward the truth.
  p_chal <- plogis(qlogis(0.45) + 0.35 * (y - mean(y)))
  b <- gate_bootstrap(y, p_inc, p_chal, n_boot = 800)
  expect_lt(b$delta_bps, 0)
  expect_true(b$significant)
  expect_lt(b$hi_bps, 0)
  expect_equal(b$table$n, n)
  expect_true(all(c("n", "n_boot", "delta_bps", "lo_bps", "hi_bps",
                    "p_challenger_worse", "significant") %in% names(b$table)))
})

test_that("a slightly worse challenger is not called significant", {
  set.seed(11)
  n <- 2430
  y <- rbinom(n, 1, 0.45)
  p_inc <- rep(0.45, n)
  p_chal <- pmin(pmax(p_inc + 0.002 * rnorm(n), 0.01), 0.99)
  b <- gate_bootstrap(y, p_inc, p_chal, n_boot = 500)
  expect_gte(b$hi_bps, 0)
  expect_false(b$significant)
})

test_that("the seed makes the bootstrap reproducible", {
  set.seed(3)
  y <- rbinom(500, 1, 0.4)
  p_inc <- rep(0.4, 500)
  p_chal <- plogis(qlogis(0.4) + 0.2 * (y - mean(y)))
  a <- gate_bootstrap(y, p_inc, p_chal, n_boot = 400, seed = 99)
  b <- gate_bootstrap(y, p_inc, p_chal, n_boot = 400, seed = 99)
  c <- gate_bootstrap(y, p_inc, p_chal, n_boot = 400, seed = 100)
  expect_equal(a$delta_bps, b$delta_bps)
  expect_equal(a$lo_bps, b$lo_bps)
  expect_equal(a$hi_bps, b$hi_bps)
  expect_false(isTRUE(all.equal(a$lo_bps, c$lo_bps)))
})

test_that("the confidence level widens the interval", {
  set.seed(5)
  y <- rbinom(1200, 1, 0.45)
  p_inc <- rep(0.45, 1200)
  p_chal <- plogis(qlogis(0.45) + 0.15 * (y - mean(y)))
  narrow <- gate_bootstrap(y, p_inc, p_chal, n_boot = 600, conf = 0.80, seed = 1)
  wide   <- gate_bootstrap(y, p_inc, p_chal, n_boot = 600, conf = 0.99, seed = 1)
  expect_lt(wide$lo_bps, narrow$lo_bps)
  expect_gt(wide$hi_bps, narrow$hi_bps)
})

test_that("gate_bootstrap rejects malformed inputs", {
  y <- c(0L, 1L, 1L, 0L)
  p <- rep(0.5, 4)
  expect_error(gate_bootstrap(y, p, p), "at least 30")
  expect_error(gate_bootstrap(rep(0.5, 40), rep(0.5, 40), rep(0.5, 40)), "only 0 and 1")
  expect_error(gate_bootstrap(rep(c(0, 1), 20), rep(0.5, 39), rep(0.5, 40)), "equal length")
  expect_error(gate_bootstrap(rep(c(0, 1), 20), c(NA, rep(0.5, 39)), rep(0.5, 40)), "NA")
  expect_error(gate_bootstrap(rep(c(0, 1), 20), rep(0.5, 40), rep(1.5, 40)), "\\[0, 1\\]")
  expect_error(
    gate_bootstrap(rep(c(0, 1), 20), rep(0.5, 40), rep(0.5, 40), conf = 1),
    "strictly between"
  )
  expect_error(
    gate_bootstrap(rep(c(0, 1), 20), rep(0.5, 40), rep(0.5, 40), n_boot = 50),
    ">= 100"
  )
})
