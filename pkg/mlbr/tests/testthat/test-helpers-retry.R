test_that("retry returns the value of expr (max_attempts, delay, expr order)", {
  expect_identical(mlbr:::retry(2, 0, 7), 7)
})

test_that("retry re-evaluates expr and succeeds after transient failures", {
  cnt <- new.env(); cnt$n <- 0L
  res <- suppressMessages(mlbr:::retry(3, 0, { cnt$n <- cnt$n + 1L; if (cnt$n < 3L) stop("boom"); "ok" }))
  expect_identical(res, "ok")
  expect_identical(cnt$n, 3L)
})

test_that("retry rethrows after max_attempts", {
  cnt <- new.env(); cnt$n <- 0L
  expect_error(suppressMessages(mlbr:::retry(2, 0, { cnt$n <- cnt$n + 1L; stop("always") })), "always")
  expect_identical(cnt$n, 2L)
})
