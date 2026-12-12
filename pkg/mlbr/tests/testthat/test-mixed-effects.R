test_that("mlbr_crossed_re_fit recovers known ground-truth crossed variance components and BLUPs", {
  set.seed(2026)
  n_p <- 60L
  n_b <- 50L
  n_obs <- 6000L

  true_sd_p <- 0.30
  true_sd_b <- 0.20
  true_sd_e <- 0.50

  u_p <- stats::rnorm(n_p, 0, true_sd_p)
  u_b <- stats::rnorm(n_b, 0, true_sd_b)

  p_id <- sample.int(n_p, n_obs, replace = TRUE)
  b_id <- sample.int(n_b, n_obs, replace = TRUE)
  x1 <- stats::rnorm(n_obs)

  y <- 1.5 - 0.4 * x1 + u_p[p_id] + u_b[b_id] + stats::rnorm(n_obs, 0, true_sd_e)
  df <- data.frame(
    y = y,
    x1 = x1,
    pitcher = paste0("P", p_id),
    batter = paste0("B", b_id),
    stringsAsFactors = FALSE
  )

  mod <- mlbr_crossed_re_fit(df, y ~ x1, random_groups = c("pitcher", "batter"), max_iter = 80L)
  expect_s3_class(mod, "mlbr_crossed_re")
  expect_s3_class(mod, "mlbr_model")
  expect_true(mod$fit$converged)

  # Fixed effects close to truth (1.5, -0.4)
  expect_equal(unname(mod$fit$fixed_effects["(Intercept)"]), 1.5, tolerance = 0.08)
  expect_equal(unname(mod$fit$fixed_effects["x1"]), -0.4, tolerance = 0.03)

  # Variance components close to truth
  vc <- mod$fit$variance_components
  expect_equal(sum(vc$icc), 1.0, tolerance = 1e-12)
  sd_p_hat <- vc$sd[vc$component == "pitcher"]
  sd_b_hat <- vc$sd[vc$component == "batter"]
  sd_e_hat <- vc$sd[vc$component == "Residual"]
  expect_equal(sd_p_hat, true_sd_p, tolerance = 0.05)
  expect_equal(sd_b_hat, true_sd_b, tolerance = 0.05)
  expect_equal(sd_e_hat, true_sd_e, tolerance = 0.02)

  # BLUPs strongly correlated with true random effects & positive posterior SEs
  re_p <- mod$fit$random_effects[mod$fit$random_effects$entity_type == "pitcher", ]
  idx_p <- as.integer(sub("^P", "", re_p$entity_id))
  expect_gt(stats::cor(re_p$blup, u_p[idx_p]), 0.90)
  expect_true(all(re_p$post_se > 0 & is.finite(re_p$post_se)))

  # Polymorphic task = "continuous", mlbr_predict() and mlbr_evaluate()
  expect_equal(mod$task, "continuous")
  preds <- mlbr_predict(mod, df[1:20, ])
  expect_length(preds, 20L)
  expect_true(all(is.finite(preds)))
  ev <- mlbr_evaluate(mod, df[1:100, ], df$y[1:100])
  expect_true(all(c("rmse", "mae", "r2") %in% names(ev)))
  expect_gt(ev$r2, 0.40)
})

test_that("mlbr_crossed_re_fit fails fast on invalid inputs", {
  df <- data.frame(y = c(1, 2, 3, 4, 5, 6), x = 1:6, g = c("A", "A", "B", "B", "C", "C"))
  expect_error(mlbr_crossed_re_fit(df, y ~ x, random_groups = "missing_col"), "existing columns")
  expect_error(mlbr_crossed_re_fit(df, ~ x, random_groups = "g"), "two-sided")
  df_one <- df; df_one$g <- "ONLY_ONE"
  expect_error(mlbr_crossed_re_fit(df_one, y ~ x, random_groups = "g"), ">= 2 levels")
  expect_error(mlbr_crossed_re_fit(df, y ~ x, random_groups = c("g", "g")), "unique existing")
})

test_that("mlbr_crossed_re_fit handles rank-deficient fixed effects cleanly", {
  set.seed(123)
  n <- 400L
  x1 <- stats::rnorm(n)
  df <- data.frame(
    y = 1 + 0.5 * x1 + stats::rnorm(n, 0, 0.3),
    x1 = x1,
    x2 = 2 * x1, # exact collinearity -> rank-deficient X
    g = rep(paste0("G", 1:20), each = 20L),
    stringsAsFactors = FALSE
  )
  mod <- mlbr_crossed_re_fit(df, y ~ x1 + x2, random_groups = "g", max_iter = 30L)
  expect_s3_class(mod, "mlbr_crossed_re")
  expect_true(all(is.finite(mod$fit$variance_components$variance)))
  expect_true(all(is.finite(mod$fit$random_effects$post_se)))
})
