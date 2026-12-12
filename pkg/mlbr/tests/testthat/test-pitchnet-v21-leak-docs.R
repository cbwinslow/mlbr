test_that("pn21_next_* leakage warning is documented", {
  rd_file <- system.file("man", "lake_register_pitchnet_v21.Rd", package = "mlbr")
  rd_obj <- if (nzchar(rd_file) && file.exists(rd_file)) {
    tools::parse_Rd(rd_file)
  } else {
    tools::Rd_db("mlbr")[["lake_register_pitchnet_v21.Rd"]]
  }
  rd_txt <- paste(unlist(rd_obj), collapse = " ")
  expect_true(grepl("Leakage warning", rd_txt, ignore.case = TRUE))
  expect_true(grepl("pn21_next_entropy|post-hoc", rd_txt, ignore.case = TRUE))
})
