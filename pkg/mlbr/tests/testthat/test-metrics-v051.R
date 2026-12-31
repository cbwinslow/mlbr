test_that("mlbr_boot_metric_delta computes weighted RMSE and mean deltas accurately", {
  set.seed(123)
  cl <- rep(1:20, each = 5)
  lb <- rep(0.04, 100)
  lc <- rep(0.0225, 100)
  w  <- rep(c(1, 2, 3, 4, 5), 20)

  r_rmse <- mlbr_boot_metric_delta(lb, lc, cl, weights = w, mode = "rmse", n_boot = 200L, seed = 7L)
  expect_equal(r_rmse$metric_base, 0.20, tolerance = 1e-10)
  expect_equal(r_rmse$metric_cand, 0.15, tolerance = 1e-10)
  expect_equal(r_rmse$delta_bps, -2500, tolerance = 1e-8)
  expect_equal(r_rmse$p_improve, 1.0)

  r_mean <- mlbr_boot_metric_delta(lb, lc, cl, weights = w, mode = "mean", n_boot = 200L, seed = 7L)
  expect_equal(r_mean$delta_bps, -175, tolerance = 1e-8)

  expect_error(mlbr_boot_metric_delta(lb, lc[1:10], cl), "equal length")
})

test_that("mlbr_fit_sym_ridge shrinks covariates while keeping anchor unpenalized", {
  skip_if_not_installed("glmnet")
  set.seed(42)
  n <- 120L
  df <- tibble::tibble(
    anchor = rnorm(n, 0.22, 0.04),
    x1 = rnorm(n),
    x2 = rnorm(n),
    w  = runif(n, 100, 600)
  )
  df$y <- df$anchor + 0.02 * df$x1 + rnorm(n, 0, 0.01)

  fit <- mlbr_fit_sym_ridge(df[1:90, ], df[91:120, ], y_col = "y", anchor_col = "anchor",
                            w_col = "w", cov_cols = c("x1", "x2"), nfolds = 5L, seed = 99L)
  expect_length(fit$pred_te, 30L)
  expect_true(all(is.finite(fit$pred_te)))
  rmse_anchor <- sqrt(mean((df$y[91:120] - df$anchor[91:120])^2))
  rmse_ridge  <- sqrt(mean((df$y[91:120] - fit$pred_te)^2))
  expect_lt(rmse_ridge, rmse_anchor)

  expect_error(mlbr_fit_sym_ridge(df[1:90, ], df[91:120, ], y_col = "missing",
                                  anchor_col = "anchor", cov_cols = c("x1")), "missing training cols")
})
