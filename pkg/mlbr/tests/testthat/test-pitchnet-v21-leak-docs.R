test_that("pn21_next_* leakage warning is documented", {
  rd <- system.file("help", package = "mlbr")
  src <- readLines(testthat::test_path("..", "..", "R", "features.R"))
  expect_true(any(grepl("Leakage warning", src)))
  expect_true(any(grepl("pn21_next_entropy.*pn21_next_top1_p|post-hoc", src)))
})
