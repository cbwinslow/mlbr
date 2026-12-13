suppressPackageStartupMessages({
  library(testthat)
  library(tibble)
  library(dplyr)
})

source(file.path(if (file.exists("R/live_kprop_paper_trader.R")) "." else "..", "R/live_kprop_paper_trader.R"))

# Heads are conditional: p_whiff = P(whiff | swing), p_cs = P(called strike | take).
# CSW is the marginal p_swing * p_whiff + (1 - p_swing) * p_cs.

test_that("unified v2.1 training CSW is the marginal probability, not the sum of conditional heads", {
  con <- DBI::dbConnect(duckdb::duckdb())
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  keys <- data.frame(game_year = 2026L, game_pk = 1L, at_bat_number = 1L, pitch_number = 1:2)
  DBI::dbWriteTable(con, "v_statcast", cbind(keys, inning = 1L, inning_topbot = "Top"))
  DBI::dbWriteTable(con, "v_statcast_pitchnet_v21", cbind(
    keys, pitcher = 7L, game_type = "R",
    pn21_p_swing = c(0.5, 0.2), pn21_p_whiff = c(0.4, 0.3), pn21_p_cs = c(0.6, 0.1),
    pn21_p_k = 0, pn21_ewoba_bip = 0, pn21_next_entropy = 0
  ))
  out <- DBI::dbGetQuery(con, pn21_inning_sql("2026"))
  # pitch 1: 0.5*0.4 + 0.5*0.6 = 0.50; pitch 2: 0.2*0.3 + 0.8*0.1 = 0.14
  expect_equal(out$pn21_csw_cum, 0.32, tolerance = 1e-9)
})

test_that("unified v2.1 live CSW is taken from the scorer's marginal column", {
  raw <- tibble(
    game_pk = 1L, pitcher_id = 7L, half_inning = "Top", inning = 1L, pn21_n_cum = 2L,
    pn21_csw_cum = 0.70, pn21_csw_marginal_cum = 0.32, pn21_whiff_cum = 0.35,
    pn21_k_cum = 0.05, pn21_ewoba_cum = 0.3, pn21_ent_cum = 1.4
  )
  out <- clean_pn21_live(raw)
  expect_equal(out$pn21_csw_cum, 0.32)
  expect_equal(out$half_inning, "top")
  expect_error(clean_pn21_live(select(raw, -pn21_csw_marginal_cum)), "pn21_csw_marginal_cum")
})

test_that("compute_sp_pn21_priors uses scale-matched priors for marginal CSW (0.285) and conditional whiff (0.389)", {
  chk <- tibble(
    sp_mlbam = 99L,
    game_date = as.Date("2026-04-01"),
    game_pk = 1001L,
    inning = 1L,
    pn21_n_cum = 15L,
    pn21_csw_cum = 0.29,
    pn21_whiff_cum = 0.39,
    pn21_ewoba_cum = 0.32
  )
  pr <- compute_sp_pn21_priors(chk, latest_only = FALSE)
  expect_equal(pr$pn21_dyn_csw, 0.285, tolerance = 1e-9)
  expect_equal(pr$pn21_dyn_wh, 0.389, tolerance = 1e-9)
  expect_equal(pr$pn21_dyn_ew, 0.315, tolerance = 1e-9)
})

test_that("the whiff prior is one constant that comparison scripts can override", {
  old <- PN21_PRIOR_WH
  on.exit(PN21_PRIOR_WH <<- old)
  PN21_PRIOR_WH <<- 0.115
  chk <- tibble(sp_mlbam = 99L, game_date = as.Date("2026-04-01"), game_pk = 1001L, inning = 1L,
                pn21_n_cum = 15L, pn21_csw_cum = 0.29, pn21_whiff_cum = 0.39, pn21_ewoba_cum = 0.32)
  expect_equal(compute_sp_pn21_priors(chk)$pn21_dyn_wh, 0.115, tolerance = 1e-9)
  expect_equal(compute_sp_pn21_priors(chk, latest_only = TRUE)$pn21_dyn_wh,
               (0.39 * 15 + 150 * 0.115) / 165, tolerance = 1e-9)
})
