test_that("S3 mlbr_model polymorphic predict, evaluate, and calibrate work end-to-end", {
  set.seed(123)
  n <- 400L
  x1 <- stats::rnorm(n)
  x2 <- stats::rnorm(n)
  eta <- -0.4 + 1.2 * x1 - 0.8 * x2
  y <- stats::rbinom(n, 1L, stats::plogis(eta))
  df <- data.frame(y = y, x1 = x1, x2 = x2)

  tr <- df[1:250, ]
  va <- df[251:400, ]

  glm_fit <- stats::glm(y ~ x1 + x2, data = tr, family = stats::binomial())
  m <- mlbr_linear_model(glm_fit, target = "y", task = "binary")

  expect_s3_class(m, "mlbr_linear_model")
  expect_s3_class(m, "mlbr_model")
  expect_output(print(m), "<mlbr_model: glm")

  preds <- mlbr_predict(m, va)
  expect_length(preds, nrow(va))
  expect_true(all(preds > 0 & preds < 1))

  ev <- mlbr_evaluate(m, va, va$y)
  expect_s3_class(ev, "tbl_df")
  expect_true(all(c("logloss", "brier", "auc", "ece") %in% names(ev)))
  expect_gt(ev$auc, 0.70)

  # Simulate secular intercept drift on a shifted calibration set
  va_shifted_y <- stats::rbinom(nrow(va), 1L, stats::plogis(stats::qlogis(preds) + 1.2))
  m_cal <- mlbr_calibrate(m, va, va_shifted_y, method = "intercept")
  expect_s3_class(m_cal, "mlbr_calibrated_model")

  ll_raw <- mlbr_logloss(va_shifted_y, mlbr_predict(m, va))
  ll_cal <- mlbr_logloss(va_shifted_y, mlbr_predict(m_cal, va))
  expect_lt(ll_cal, ll_raw)

  # Platt 2-DOF calibration also improves LogLoss and fails fast on invalid y
  m_platt <- mlbr_calibrate(m, va, va_shifted_y, method = "platt")
  expect_s3_class(m_platt, "mlbr_calibrated_model")
  expect_lt(mlbr_logloss(va_shifted_y, mlbr_predict(m_platt, va)), ll_raw)
  expect_error(mlbr_calibrate(m, va, c(NA, va_shifted_y[-1]), method = "intercept"), "finite")

  # Continuous lm model polymorphism (automatic task inference when task omitted)
  lm_fit <- stats::lm(y ~ x1 + x2, data = data.frame(y = 2 * x1 - x2 + stats::rnorm(n, 0, 0.2), x1 = x1, x2 = x2))
  m_reg <- mlbr_linear_model(lm_fit, target = "y")
  expect_equal(m_reg$task, "continuous")
  ev_reg <- mlbr_evaluate(m_reg, df, 2 * x1 - x2)
  expect_true(all(c("rmse", "mae", "r2") %in% names(ev_reg)))
  expect_gt(ev_reg$r2, 0.90)
})
