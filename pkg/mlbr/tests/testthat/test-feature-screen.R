test_that("scaling uses training rows only and matches the formulas", {
  df <- data.frame(x = c(1, 2, 3, 4, 100), g = 1:5)
  p <- feature_scale_fit(df, "x", rows = 1:4)
  expect_equal(p$mean, 2.5); expect_equal(p$min, 1); expect_equal(p$max, 4)
  out <- feature_scale_apply(df, p)
  expect_equal(out$x_mn, (df$x - 2.5) / 3)
  expect_equal(out$x_z, (df$x - 2.5) / sd(1:4))
  expect_equal(out$x_rz, (df$x - 2.5) / IQR(1:4))
  expect_equal(out$x, df$x)  # original untouched
  expect_true(all(is.na(feature_scale_apply(data.frame(x = c(1, 1)), feature_scale_fit(data.frame(x = c(1, 1)), "x"))$x_z)))
})

test_that("expanding scaling never looks at the current or later seasons", {
  df <- data.frame(season = c(2020, 2020, 2021, 2021, 2022), x = c(1, 3, 10, 20, 5))
  out <- feature_scale_expanding(df, "x")
  expect_equal(out$season, df$season); expect_equal(out$x, df$x)
  expect_true(all(is.na(out$x_z[out$season == 2020])))
  expect_equal(out$x_z[3], (10 - 2) / sd(c(1, 3)))          # 2021 uses 2020 only
  expect_equal(out$x_mn[5], (5 - mean(c(1, 3, 10, 20))) / 19) # 2022 uses 2020-2021
})

test_that("diagnostics suggest log, logit and signed_log", {
  set.seed(1)
  df <- data.frame(skewed = rexp(2000)^2, prop = runif(2000, 0.1, 0.9), tails = rt(2000, df = 3))
  d <- feature_diagnostics(df, names(df))
  expect_equal(d$suggest[d$column == "skewed"], "log")
  expect_equal(d$suggest[d$column == "prop"], "logit")
  expect_equal(d$suggest[d$column == "tails"], "signed_log")
})

test_that("the screen finds a real square term and interaction, not noise", {
  set.seed(42)
  n <- 24000
  df <- data.frame(season = rep(2001:2012, each = n / 12),
                   a = rnorm(n), b = rnorm(n), c = rnorm(n), noise = rnorm(n))
  eta <- 0.3 * df$a + 0.6 * df$b^2 - 0.6 + 0.5 * df$a * df$c
  df$y <- rbinom(n, 1, plogis(eta))
  res <- feature_screen(df, "y", base_features = c("a", "b", "c", "noise"),
                        screen_seasons = 2003:2010, confirm_seasons = 2011:2012,
                        transforms = c("sq", "ns3", "log"),
                        interaction_features = c("a", "c", "noise"),
                        extra_features = "noise")
  cd <- res$candidates
  expect_true(cd$confirmed[cd$candidate == "sq(b)"])
  expect_true(cd$confirmed[cd$candidate == "a x c"])
  expect_false(cd$screen_pass[cd$candidate == "sq(noise)"])
  expect_false(any(cd$candidate == "log(a)"))  # log not applicable to negative data
  expect_equal(sort(unique(res$by_season$season)), 2003:2012)
  expect_error(feature_screen(transform(df, a = replace(a, 1, NA)), "y", "a", 2005), "Non-finite")
})

test_that("scaling does not change an unregularized GLM", {
  set.seed(3)
  df <- data.frame(x = rnorm(500, 50, 10)); df$y <- rbinom(500, 1, plogis((df$x - 50) / 10))
  s <- feature_scale_apply(df, feature_scale_fit(df, "x"))
  p1 <- fitted(glm(y ~ x, binomial, df)); p2 <- fitted(glm(y ~ x_mn, binomial, s))
  expect_equal(unname(p1), unname(p2), tolerance = 1e-8)
})

test_that("poisson screen finds a log-scale effect on counts", {
  set.seed(7)
  n <- 12000
  df <- data.frame(season = rep(1:6, each = n / 6), a = rexp(n), b = rnorm(n))
  df$k <- rpois(n, exp(0.2 + 0.8 * log1p(df$a) + 0.1 * df$b))
  res <- feature_screen(df, "k", c("a", "b"), screen_seasons = 2:5, confirm_seasons = 6,
                        transforms = c("log", "sq"), family = "poisson")
  expect_true(res$candidates$confirmed[res$candidates$candidate == "log(a)"])
  expect_error(feature_screen(transform(df, k = k + 0.5), "k", "a", 3, family = "poisson"), "non-negative integers")
})
