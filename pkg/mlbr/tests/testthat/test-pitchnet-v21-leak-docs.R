test_that("pn21_next_* leakage warning is documented", {
  rd_txt <- paste(unlist(tools::Rd_db("mlbr")[["lake_register_pitchnet_v21.Rd"]]), collapse = " ")
  expect_true(grepl("Leakage warning", rd_txt, ignore.case = TRUE))
  expect_true(grepl("pn21_next_entropy|post-hoc", rd_txt, ignore.case = TRUE))
})
