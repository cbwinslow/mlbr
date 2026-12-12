test_that("mlbr binary metrics match analytical values and fail fast on bad inputs", {
  y <- c(1, 0, 1, 0, 1)
  p <- c(0.9, 0.1, 0.8, 0.2, 0.7)

  expected_ll <- -mean(y * log(p) + (1 - y) * log(1 - p))
  expect_equal(mlbr_logloss(y, p), expected_ll, tolerance = 1e-12)
  expect_equal(mlbr_brier(y, p), mean((p - y)^2), tolerance = 1e-12)
  expect_equal(mlbr_auc(y, p), 1.0, tolerance = 1e-12)

  # Ties & degenerate class handling in AUC
  expect_true(is.na(mlbr_auc(c(1, 1, 1), c(0.2, 0.5, 0.9))))
  expect_equal(mlbr_auc(c(0, 1), c(0.5, 0.5)), 0.5)

  # ECE returns scalar or list with calibration bins
  ece_val <- mlbr_ece(y, p, n_bins = 2L)
  expect_true(is.numeric(ece_val) && ece_val >= 0 && ece_val <= 1)
  ece_full <- mlbr_ece(y, p, n_bins = 2L, return_bins = TRUE)
  expect_equal(ece_full$ece, ece_val)
  expect_equal(sum(ece_full$bins$n), length(y))

  # Fail-fast checks
  expect_error(mlbr_logloss(c(0, 2), c(0.5, 0.5)), "binary")
  expect_error(mlbr_logloss(c(0, 1), c(0.5)), "equal length")
  expect_error(mlbr_brier(c(0, NA), c(0.5, 0.5)), "finite")
})

test_that("mlbr continuous metrics match analytical values", {
  y <- c(1, 2, 3, 4, 5)
  yhat <- c(1.1, 1.9, 3.2, 3.8, 5.0)
  expect_equal(mlbr_rmse(y, yhat), sqrt(mean((yhat - y)^2)), tolerance = 1e-12)
  expect_equal(mlbr_mae(y, yhat), mean(abs(yhat - y)), tolerance = 1e-12)
  expect_equal(mlbr_r2(y, yhat), 1 - sum((y - yhat)^2) / sum((y - mean(y))^2), tolerance = 1e-12)
  expect_true(is.na(mlbr_r2(c(3, 3, 3), c(3, 3, 3))))
})

test_that("mlbr_clean_plot eliminates heavy local closure bloat in saved RDS", {
  build_clean_plot <- function() {
    big_blob <- stats::rnorm(500000L) # ~4 MB local object in enclosing scope
    df <- data.frame(x = 1:5, y = (1:5)^2)
    invisible(length(big_blob))
    mlbr_clean_plot(function(d) {
      ggplot2::ggplot(d, ggplot2::aes(x = x, y = y)) +
        ggplot2::geom_point() +
        mlbr::theme_cyber()
    }, d = df)
  }

  p_clean <- build_clean_plot()

  f_clean <- tempfile(fileext = ".rds")
  on.exit(unlink(f_clean), add = TRUE)
  saveRDS(p_clean, f_clean)
  # Clean ggplot RDS must be compact (< 250 KB), never capturing the 4 MB local blob
  expect_lt(file.info(f_clean)$size, 250000)
  p_env <- if (S7::S7_inherits(p_clean)) S7::prop(p_clean, "plot_env") else p_clean$plot_env
  expect_identical(p_env, globalenv())
})
