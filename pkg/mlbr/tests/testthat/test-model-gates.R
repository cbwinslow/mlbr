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

# ---------------------------------------------------------------------------
# gate_mde() & MDE pre-check integration
# ---------------------------------------------------------------------------

test_that("gate_mde flags an underpowered single-season Totals trial", {
  # EXP-035 scale: n = 2,430, paired SD ~ 1,000 bps, target = 15 bps
  m <- gate_mde(n = 2430L, sd_delta_bps = 1000, target_delta_bps = 15)
  expect_false(m$powered)
  expect_gt(m$mde_bps, 40)
  expect_lt(m$achieved_power, 0.30)
  expect_gt(m$required_n, 20000L)
  expect_equal(m$se_bps, 1000 / sqrt(2430), tolerance = 1e-9)
  expect_true(all(c("n", "sd_delta_bps", "se_bps", "ci_halfwidth_bps",
                    "mde_bps", "target_delta_bps", "powered",
                    "achieved_power", "required_n") %in% names(m$table)))
})

test_that("gate_mde passes when target_delta_bps >= mde_bps and shrinks with n", {
  m_small <- gate_mde(n = 2430L, sd_delta_bps = 500)
  m_large <- gate_mde(n = 7290L, sd_delta_bps = 500)
  expect_true(is.na(m_small$powered))
  expect_lt(m_large$mde_bps, m_small$mde_bps)
  expect_equal(m_large$mde_bps / m_small$mde_bps, 1 / sqrt(3), tolerance = 1e-9)

  m_ok <- gate_mde(n = 7290L, sd_delta_bps = 500, target_delta_bps = m_large$mde_bps + 1)
  expect_true(m_ok$powered)
  expect_gt(m_ok$achieved_power, 0.80)
  expect_lte(m_ok$required_n, 7290L)
})

test_that("two-sided MDE is strictly larger than one-sided MDE", {
  m1 <- gate_mde(n = 2430L, sd_delta_bps = 800, one_sided = TRUE)
  m2 <- gate_mde(n = 2430L, sd_delta_bps = 800, one_sided = FALSE)
  expect_gt(m2$mde_bps, m1$mde_bps)
})

test_that("gate_mde rejects malformed inputs", {
  expect_error(gate_mde(n = 10L, sd_delta_bps = 500), "integer >= 30")
  expect_error(gate_mde(n = 100.5, sd_delta_bps = 500), "integer >= 30")
  expect_error(gate_mde(n = 100L, sd_delta_bps = 0), "positive")
  expect_error(gate_mde(n = 100L, sd_delta_bps = 500, target_delta_bps = -5), "positive")
  expect_error(gate_mde(n = 100L, sd_delta_bps = 500, alpha = 1), "strictly between")
  expect_error(gate_mde(n = 100L, sd_delta_bps = 500, power = 0), "strictly between")
  expect_error(gate_mde(n = 100L, sd_delta_bps = 500, one_sided = NA), "non-NA logical")
})

test_that("gate_promotion enforces optional MDE pre-check", {
  # Underpowered trial is blocked even when point estimates improve both halves
  g_under <- gate_promotion(
    incumbent_logloss    = 0.691091, challenger_logloss    = 0.690473,
    incumbent_logloss_2h = 0.693035, challenger_logloss_2h = 0.692900,
    mde_bps = 45, target_delta_bps = 15
  )
  expect_false(g_under$promote)
  expect_equal(g_under$decision, "RETAIN")
  expect_equal(g_under$checks$status[g_under$checks$check == "power_mde_precheck"], "FAIL")

  # Adequately powered trial passes the MDE pre-check
  g_ok <- gate_promotion(
    incumbent_logloss    = 0.691091, challenger_logloss    = 0.690473,
    incumbent_logloss_2h = 0.693035, challenger_logloss_2h = 0.692900,
    mde_bps = 15, target_delta_bps = 20
  )
  expect_true(g_ok$promote)
  expect_equal(g_ok$checks$status[g_ok$checks$check == "power_mde_precheck"], "PASS")

  # Partial or non-positive MDE args error
  expect_error(
    gate_promotion(0.69, 0.68, 0.69, 0.68, mde_bps = 20),
    "supplied together"
  )
  expect_error(
    gate_promotion(0.69, 0.68, 0.69, 0.68, mde_bps = -5, target_delta_bps = 10),
    "strictly positive"
  )
})

test_that("gate_bootstrap exposes sd_delta_bps and se_bps for gate_mde", {
  set.seed(21)
  n <- 800
  y <- rbinom(n, 1, 0.45)
  p_inc <- rep(0.45, n)
  p_chal <- plogis(qlogis(0.45) + 0.15 * (y - mean(y)))
  b <- gate_bootstrap(y, p_inc, p_chal, n_boot = 400, seed = 21)
  expect_gt(b$sd_delta_bps, 0)
  expect_equal(b$se_bps, b$sd_delta_bps / sqrt(n), tolerance = 1e-9)
  m <- gate_mde(n = n, sd_delta_bps = b$sd_delta_bps, target_delta_bps = 10)
  expect_true(is.finite(m$mde_bps))
})

test_that("lake_log_experiment serializes gate, bootstrap, and mde audits", {
  skip_if_not_installed("jsonlite")
  tmp_lake <- tempfile("mlbr_gate_reg_")
  dir.create(tmp_lake, recursive = TRUE)
  on.exit(unlink(tmp_lake, recursive = TRUE), add = TRUE)

  g <- gate_promotion(
    incumbent_logloss    = 0.691091, challenger_logloss    = 0.690473,
    incumbent_logloss_2h = 0.693035, challenger_logloss_2h = 0.693501
  )
  set.seed(101)
  y <- rbinom(200, 1, 0.45)
  p0 <- rep(0.45, 200)
  p1 <- plogis(qlogis(0.45) + 0.1 * (y - 0.45))
  b <- gate_bootstrap(y, p0, p1, n_boot = 200, seed = 101)
  m <- gate_mde(n = 200L, sd_delta_bps = b$sd_delta_bps, target_delta_bps = 20)

  lake_log_experiment(
    id = "EXP-TEST-GATE-AUDIT",
    title = "Test Gate Serialization",
    tier = 4L,
    status = "REJECTED",
    summary = "Unit test for gate_audit serialization.",
    gate = g,
    bootstrap = b,
    mde = m,
    sync_manifest = FALSE,
    lake = tmp_lake
  )

  rec <- lake_get_experiment("EXP-TEST-GATE-AUDIT", lake = tmp_lake)
  expect_false(is.null(rec$gate_audit))
  expect_equal(rec$gate_audit$promotion$decision, "RETAIN")
  expect_false(rec$gate_audit$promotion$promote)
  expect_equal(length(rec$gate_audit$promotion$checks), nrow(g$checks))
  expect_equal(rec$gate_audit$bootstrap[[1]]$n, 200L)
  expect_equal(rec$gate_audit$mde[[1]]$n, 200L)

  expect_error(
    lake_log_experiment("EXP-BAD", "Bad", 4L, gate = list(a = 1), sync_manifest = FALSE, lake = tmp_lake),
    "gate_promotion"
  )
  expect_error(
    lake_log_experiment("EXP-BAD", "Bad", 4L, bootstrap = list(a = 1), sync_manifest = FALSE, lake = tmp_lake),
    "gate_bootstrap"
  )
  expect_error(
    lake_log_experiment("EXP-BAD", "Bad", 4L, mde = list(a = 1), sync_manifest = FALSE, lake = tmp_lake),
    "gate_mde"
  )
})

test_that("gate_mde defaults align with two-sided gate_bootstrap and avoid int overflow", {
  m_def <- gate_mde(n = 2430L, sd_delta_bps = 800)
  m_two <- gate_mde(n = 2430L, sd_delta_bps = 800, one_sided = FALSE)
  expect_equal(m_def$mde_bps, m_two$mde_bps, tolerance = 1e-12)
  expect_false(m_def$one_sided)

  # Huge required_n stays finite numeric instead of 32-bit NA_integer_ overflow
  m_huge <- gate_mde(n = 2430L, sd_delta_bps = 1000, target_delta_bps = 0.05)
  expect_true(is.finite(m_huge$required_n))
  expect_gt(m_huge$required_n, 2.2e9)

  # Degenerate power <= alpha errors explicitly instead of negative MDE
  expect_error(
    gate_mde(n = 2430L, sd_delta_bps = 500, alpha = 0.10, power = 0.05, one_sided = TRUE),
    "too low relative to"
  )
})
