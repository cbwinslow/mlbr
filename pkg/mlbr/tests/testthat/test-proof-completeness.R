test_that("proof_completeness exact=TRUE fails explicitly when Gold files are missing", {
  tmp_lake <- tempfile("mlbr_proof_test_")
  dir.create(file.path(tmp_lake, "data", "gold"), recursive = TRUE)
  on.exit(unlink(tmp_lake, recursive = TRUE), add = TRUE)

  # Put a decoy parquet in data/gold/ so a non-exact fallback would wrongly pick it up
  arrow::write_parquet(
    data.frame(pitcher = "1", player_name = "Decoy", age_2027 = 28,
               proj_2027_k_marcel = 0.22, proj_2027_k_unified = 0.23,
               delta_k_unified = 0.01, c7 = 1, c8 = 1, c9 = 1, c10 = 1,
               c11 = 1, c12 = 1, c13 = 1, c14 = 1, c15 = 1),
    file.path(tmp_lake, "data", "gold", "aaa_decoy.parquet")
  )

  res <- proof_completeness(lake = tmp_lake)
  g_p <- res[res$test == "Gold 2027 Unified Pitcher Projections", ]
  g_b <- res[res$test == "Gold 2027 Unified Batter Projections", ]
  expect_equal(nrow(g_p), 1L)
  expect_equal(nrow(g_b), 1L)
  expect_equal(g_p$status, "FAIL")
  expect_equal(g_b$status, "FAIL")
  expect_match(g_p$detail, "File not found")
  expect_match(g_b$detail, "File not found")
})
