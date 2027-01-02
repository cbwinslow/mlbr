library(testthat)
library(tibble)
library(dplyr)
library(arrow)

source(file.path(if (file.exists("R/live_outs_paper_trader.R")) "." else "..", "R/live_outs_paper_trader.R"))

test_that("parse_outs_cli_args enforces ADR-045, ADR-086, ADR-090, ADR-102, and ADR-021 guardrails", {
  cfg <- parse_outs_cli_args(c("--mode", "live", "--dry-run", "--tier", "T5", "--side", "all",
                               "--max-contracts", "25", "--slippage-c", "1", "--once"))
  expect_equal(cfg$mode, "live")
  expect_true(cfg$dry_run)
  expect_equal(cfg$tier, "T5")
  expect_equal(cfg$side, "all")
  expect_equal(cfg$max_contracts, 25L)
  expect_equal(cfg$max_spread, 0.06)
  expect_equal(cfg$min_edge, 0.05)

  expect_error(parse_outs_cli_args(c("--mode", "replay")), "live")
  expect_error(parse_outs_cli_args(c("--slippage-c", "3")), "ADR-086")
  expect_error(parse_outs_cli_args(c("--max-contracts", "100")), "ADR-090")
  expect_error(parse_outs_cli_args(c("--kelly", "0.10")), "ADR-045")
  expect_error(parse_outs_cli_args(c("--out-dir", "site/leaks")), "ADR-021")
  expect_error(parse_outs_cli_args(c("--out-dir", "../escape")), "ADR-021")
  expect_error(parse_outs_cli_args(c("--side", "bad_side")), "Invalid --side")
  expect_error(parse_outs_cli_args(c("--max-runtime-sec", "-5")), "--max-runtime-sec")
  expect_error(parse_outs_cli_args(c("--max-runtime-sec", "45000s")), "--max-runtime-sec")
  expect_error(parse_outs_cli_args(c("--unknown")), "Unknown CLI argument")

  cfg_rt <- parse_outs_cli_args(c("--mode", "live", "--dry-run", "--max-runtime-sec", "45000"))
  expect_equal(cfg_rt$max_runtime_sec, 45000)

  cfg_live_bad <- cfg
  cfg_live_bad$dry_run <- FALSE
  expect_error(validate_outs_trader_config(cfg_live_bad), "ADR-102")
})

test_that("resolve_outs_safe_out_dir enforces data/paper_trading confinement and blocks broken symlinks", {
  lake <- tempfile("mlbr_outs_lake_")
  dir.create(file.path(lake, "data/paper_trading"), recursive = TRUE)
  dir.create(file.path(lake, "site"), recursive = TRUE)
  dir.create(file.path(lake, "data/gold"), recursive = TRUE)

  sym_site <- file.path(lake, "data/paper_trading/sneaky_site")
  file.symlink(file.path(lake, "site"), sym_site)
  expect_error(resolve_outs_safe_out_dir(lake, "data/paper_trading/sneaky_site"), "ADR-021")

  # Broken symlink pointing into non-existent target inside site/ must be rejected
  sym_broken <- file.path(lake, "data/paper_trading/broken_link")
  file.symlink(file.path(lake, "site/does_not_exist_yet"), sym_broken)
  expect_error(resolve_outs_safe_out_dir(lake, "data/paper_trading/broken_link"), "ADR-021")

  # Relative path outside data/paper_trading (e.g. R/) must be rejected
  dir.create(file.path(lake, "R"), recursive = TRUE)
  expect_error(resolve_outs_safe_out_dir(lake, "R"), "ADR-021")

  ok <- resolve_outs_safe_out_dir(lake, "data/paper_trading")
  expect_true(endsWith(ok, "data/paper_trading"))
})

test_that("compute_sp_inning_outs counts starter outs accurately including mid-inning hooks", {
  pitches <- tibble(
    game_pk     = rep(9001L, 8L),
    half_inning = rep("top", 8L),
    inning      = c(1L, 1L, 1L, 2L, 2L, 2L, 3L, 3L),
    pitcher_id  = c(101L, 101L, 101L, 101L, 101L, 101L, 101L, 202L), # reliever 202 finishes inn 3
    outs_before = c(0L, 1L, 2L, 0L, 1L, 2L, 0L, 1L),
    outs_after  = c(1L, 2L, 3L, 1L, 2L, 3L, 1L, 3L)
  )
  sp_keys <- tibble(game_pk = 9001L, half_inning = "top", sp_mlbam = 101L)
  res <- compute_sp_inning_outs(pitches, sp_keys)
  expect_equal(res$inning, c(1L, 2L, 3L))
  expect_equal(res$inn_outs, c(3L, 3L, 1L))
  expect_equal(res$outs_so_far, c(3L, 6L, 7L))
  expect_equal(res$final_outs, c(7L, 7L, 7L))
})

test_that("fit_live_outs_model and predict_live_outs_prob produce calibrated bounded survival curves", {
  set.seed(103L)
  n <- 300L
  inn <- sample(1:5, n, replace = TRUE)
  p_so_far <- inn * 15 + rnorm(n, 0, 5)
  outs_sf <- inn * 3L
  hook_p <- plogis(-4.5 + 0.055 * p_so_far + 0.4 * inn)
  hooked <- rbinom(n, 1L, hook_p)
  outs_rem <- ifelse(hooked == 1L, 0L, pmax(0L, round(18 - outs_sf - 0.08 * p_so_far + rnorm(n, 0, 3))))

  tr_chk <- tibble(
    game_date           = as.Date("2026-04-01") + sample(0:40, n, replace = TRUE),
    inning              = inn,
    pitches_so_far      = pmax(p_so_far, 10),
    outs_so_far         = outs_sf,
    outs_rem            = as.integer(outs_rem),
    hooked_before_next  = as.integer(hooked),
    pitches_in_cur_inn  = pmax(15 + rnorm(n, 0, 4), 5),
    runs_in_cur_inn     = rpois(n, 0.4),
    bb_in_cur_inn       = rpois(n, 0.3),
    runs_allowed_so_far = rpois(n, 1.2),
    bb_so_far           = rpois(n, 1.0),
    score_diff          = rnorm(n, 0, 2),
    abs_score_diff      = abs(rnorm(n, 0, 2)),
    dv_ff               = rnorm(n, 0, 0.8),
    dv_ff_in_game       = rnorm(n, 0, 0.5),
    dext_ff             = rnorm(n, 0, 0.1),
    drel_drift          = abs(rnorm(n, 0, 0.05)),
    bp_pitches_3d       = runif(n, 20, 120),
    bp_pitches_7d       = runif(n, 80, 280),
    dyn_outs_mu         = rnorm(n, 15.5, 1.5)
  )

  fit <- fit_live_outs_model(tr_chk, n_folds = 3L)
  expect_equal(fit$model_name, "M3_Hook_Spline_GAM")

  nd <- tr_chk[rep(1L, 5L), ]
  nd$outs_so_far <- 9L
  nd$inning <- 3L
  nd$pitches_so_far <- 45
  nd$strike <- c(8.5, 11.5, 14.5, 17.5, 29.5) # r = 0, 3, 6, 9, 21
  pr <- predict_live_outs_prob(fit, nd)

  expect_equal(pr$p_model[1], 0.999) # r <= 0 -> already cleared
  expect_equal(pr$p_model[5], 0.001) # r > 18 -> beyond 6 remaining innings
  expect_true(all(pr$p_model[2:4] > 0 & pr$p_model[2:4] < 1))
  expect_gt(pr$p_model[2], pr$p_model[4]) # survival decreases with higher strike
})

test_that("score_and_select_outs_orders filters side BEFORE per-checkpoint deduplication", {
  cfg_no <- parse_outs_cli_args(c("--side", "no_only", "--tier", "T5", "--slippage-c", "1"))
  # Same checkpoint (game_pk=1, sp_mlbam=10, inning=3) with two strikes:
  # strike 14.5 has a huge YES edge (+0.25) and negative NO edge
  # strike 17.5 has a qualifying NO edge (+0.12)
  # If side filter ran AFTER dedup, strike 14.5 would win dedup and then be dropped, returning 0 rows!
  q <- tibble(
    game_pk   = c(1L, 1L),
    game_date = rep(as.Date("2027-04-10"), 2L),
    sp_mlbam  = c(10L, 10L),
    inning    = c(3L, 3L),
    strike    = c(14.5, 17.5),
    p_model   = c(0.85, 0.20),
    yes_bid   = c(0.55, 0.35),
    yes_ask   = c(0.58, 0.38),
    vol_20m   = c(100, 100)
  )
  sel <- score_and_select_outs_orders(q, cfg_no)
  expect_equal(nrow(sel), 1L)
  expect_equal(sel$side, "NO")
  expect_equal(sel$strike, 17.5)
})

test_that("run_live_outs_poll_cycle runs end-to-end with mock MLB + Kalshi KXMLBOUTS APIs and deduplicates", {
  # Fit a lightweight valid model
  set.seed(2027L)
  n <- 180L
  inn <- sample(1:5, n, replace = TRUE)
  p_sf <- inn * 15 + rnorm(n, 0, 4)
  tr_chk <- tibble(
    game_date           = as.Date("2026-05-01") + sample(0:25, n, replace = TRUE),
    inning              = inn,
    pitches_so_far      = pmax(p_sf, 10),
    outs_so_far         = inn * 3L,
    outs_rem            = pmax(0L, as.integer(18L - inn * 3L)),
    hooked_before_next  = as.integer(inn >= 5L),
    pitches_in_cur_inn  = rep(15.0, n),
    runs_in_cur_inn     = rep(0.0, n),
    bb_in_cur_inn       = rep(0.0, n),
    runs_allowed_so_far = rep(1.0, n),
    bb_so_far           = rep(1.0, n),
    score_diff          = rep(0.0, n),
    abs_score_diff      = rep(0.0, n),
    dv_ff               = rep(0.0, n),
    dv_ff_in_game       = rep(0.0, n),
    dext_ff             = rep(0.0, n),
    drel_drift          = rep(0.0, n),
    bp_pitches_3d       = rep(50.0, n),
    bp_pitches_7d       = rep(150.0, n),
    dyn_outs_mu         = rep(16.0, n)
  )
  fit_obj <- fit_live_outs_model(tr_chk, n_folds = 3L)

  # Build mock live MLB game feed with 1 completed inning for starter 543037 (Gerrit Cole)
  t_end <- as.POSIXct("2027-04-10 18:15:00", tz = "UTC")
  now_u <- as.numeric(t_end) + 90.0 # strictly inside [60s, 180s] entry window

  make_pitch_ev <- function(idx, outs_after, ts_sec) {
    list(
      isPitch = TRUE,
      pitchNumber = idx,
      endTime = format(as.POSIXct(ts_sec, origin = "1970-01-01", tz = "UTC"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
      count = list(balls = 0L, strikes = 2L, outs = outs_after),
      details = list(code = "C", description = "Called Strike", type = list(code = "FF"), isInPlay = FALSE, isStrike = TRUE, isBall = FALSE),
      pitchData = list(startSpeed = 96.5, extension = 6.4, coordinates = list(x0 = -1.5, z0 = 5.9), breaks = list(spinRate = 2400))
    )
  }

  mock_http <- function(url) {
    if (grepl("statsapi.mlb.com/api/v1/schedule", url)) {
      return(list(dates = list(list(games = list(list(
        gamePk = 800001L,
        gameType = "R",
        status = list(abstractGameState = "Live", detailedState = "In Progress"),
        teams = list(
          away = list(team = list(id = 111L)),
          home = list(team = list(id = 147L))
        )
      ))))))
    }
    if (grepl("statsapi.mlb.com/api/v1.1/game/800001/feed/live", url)) {
      return(list(
        gameData = list(status = list(abstractGameState = "Live")),
        liveData = list(
          boxscore = list(teams = list(away = list(battingOrder = list()), home = list(battingOrder = list()))),
          plays = list(allPlays = list(
            list(
              about = list(atBatIndex = 0L, inning = 1L, halfInning = "top", isScoringPlay = FALSE),
              matchup = list(pitcher = list(id = 543037L, fullName = "Gerrit Cole"), batter = list(id = 1L)),
              result = list(eventType = "strikeout", awayScore = 0L, homeScore = 0L),
              count = list(outs = 1L),
              playEvents = list(make_pitch_ev(1L, 1L, as.numeric(t_end) - 60))
            ),
            list(
              about = list(atBatIndex = 1L, inning = 1L, halfInning = "top", isScoringPlay = FALSE),
              matchup = list(pitcher = list(id = 543037L, fullName = "Gerrit Cole"), batter = list(id = 2L)),
              result = list(eventType = "field_out", awayScore = 0L, homeScore = 0L),
              count = list(outs = 2L),
              playEvents = list(make_pitch_ev(1L, 2L, as.numeric(t_end) - 30))
            ),
            list(
              about = list(atBatIndex = 2L, inning = 1L, halfInning = "top", isScoringPlay = FALSE),
              matchup = list(pitcher = list(id = 543037L, fullName = "Gerrit Cole"), batter = list(id = 3L)),
              result = list(eventType = "strikeout", awayScore = 0L, homeScore = 0L),
              count = list(outs = 3L),
              playEvents = list(make_pitch_ev(1L, 3L, as.numeric(t_end)))
            )
          ))
        )
      ))
    }
    if (grepl("kalshi.com/trade-api/v2/markets", url)) {
      # Real Kalshi ticker format with 4-digit ET start time (1305) + away/home codes (BOSNYY -> 111/147)
      # Price strike 14.5 at 0.20/0.23 so model (~0.95) has a huge YES edge; also include mismatched-team trap
      return(list(markets = list(
        list(
          ticker = "KXMLBOUTS-27APR101305BOSNYY-COLE-15",
          event_ticker = "KXMLBOUTS-27APR101305BOSNYY",
          status = "open",
          yes_sub_title = "Gerrit Cole: 15+ outs recorded",
          floor_strike = 14.5,
          yes_bid_dollars = "0.20",
          yes_ask_dollars = "0.23",
          yes_bid_size_fp = "40",
          yes_ask_size_fp = "40",
          volume_fp = "250"
        )
      )))
    }
    stop("Unexpected URL: ", url)
  }

  tmp_dir <- tempfile("outs_poll_")
  dir.create(tmp_dir, recursive = TRUE)
  ledger_path <- file.path(tmp_dir, "live_outs_paper_ledger_2027-04-10.parquet")
  cfg <- parse_outs_cli_args(c("--mode", "live", "--dry-run", "--tier", "T5", "--side", "all",
                               "--max-contracts", "25", "--slippage-c", "1", "--date", "2027-04-10"))
  sp_prior <- tibble(sp_mlbam = 543037L, dyn_outs_mu = 17.5)
  bp_df <- tibble(game_pk = 800001L, half_inning = "top", bp_pitches_3d = 40.0, bp_pitches_7d = 120.0)

  res1 <- run_live_outs_poll_cycle(
    cfg, fit_obj, sp_prior, bp_df, ledger_path,
    game_date = as.Date("2027-04-10"), http_get = mock_http, now_utc = now_u
  )
  expect_equal(res1$status, "OK")
  expect_equal(res1$n_new_orders, 1L)
  expect_true(file.exists(ledger_path))
  led <- arrow::read_parquet(ledger_path)
  expect_equal(nrow(led), 1L)
  expect_equal(led$prop_type[1], "outs")
  expect_equal(led$series_ticker[1], "KXMLBOUTS")
  expect_true(led$paper_only[1])
  expect_lte(led$contracts[1], 25L)

  # Second poll must deduplicate the checkpoint via .seen.rds
  res2 <- run_live_outs_poll_cycle(
    cfg, fit_obj, sp_prior, bp_df, ledger_path,
    game_date = as.Date("2027-04-10"), http_get = mock_http, now_utc = now_u + 30.0
  )
  expect_equal(res2$status, "NO_NEW_CHECKPOINTS")
  expect_equal(res2$n_new_orders, 0L)

  # Mismatched away/home team codes in event_ticker must be rejected (NO_MATCHED_QUOTES)
  mock_http_wrong_team <- function(url) {
    if (grepl("kalshi.com/trade-api/v2/markets", url)) {
      return(list(markets = list(list(
        ticker = "KXMLBOUTS-27APR101305LADSF-COLE-15",
        event_ticker = "KXMLBOUTS-27APR101305LADSF",
        status = "open",
        yes_sub_title = "Gerrit Cole: 15+ outs recorded",
        floor_strike = 14.5,
        yes_bid_dollars = "0.20",
        yes_ask_dollars = "0.23",
        yes_bid_size_fp = "40",
        yes_ask_size_fp = "40",
        volume_fp = "250"
      ))))
    }
    mock_http(url)
  }
  ledger_path_wt <- file.path(tmp_dir, "live_outs_paper_ledger_wt_2027-04-10.parquet")
  res_wt <- run_live_outs_poll_cycle(
    cfg, fit_obj, sp_prior, bp_df, ledger_path_wt,
    game_date = as.Date("2027-04-10"), http_get = mock_http_wrong_team, now_utc = now_u
  )
  expect_equal(res_wt$status, "NO_MATCHED_QUOTES")
  expect_equal(res_wt$n_new_orders, 0L)
})

test_that("check_outs_circuit_breaker halts on payout-normalized Shafer E_kill >= 20", {
  d_dir <- tempfile("outs_cb_")
  dir.create(d_dir, recursive = TRUE)
  # 35 consecutive days losing -0.50 per contract -> (1 + 0.10)^35 = 28.10 >= 20
  bad_df <- tibble(
    game_date         = as.Date("2027-04-01") + 0:34,
    n_orders          = rep(5L, 35L),
    n_settled         = rep(5L, 35L),
    settled_contracts = rep(100L, 35L),
    settled_stake     = rep(50.0, 35L),
    settled_pnl_usd   = rep(-50.0, 35L)
  )
  arrow::write_parquet(bad_df, file.path(d_dir, "live_outs_daily_settlement.parquet"))
  cb <- check_outs_circuit_breaker(d_dir)
  expect_equal(cb$status, "HALT")
  expect_equal(cb$health$shafer_norm, "payout")
  expect_gte(cb$health$shafer_kill_e, 20.0)
})

test_that("load_or_fit_outs_model caches daily M3 artifact, hits on identical fingerprint, and invalidates on change", {
  out_dir <- tempfile("outs_cache_")
  dir.create(out_dir, recursive = TRUE)
  d_today <- as.Date("2027-04-10")
  cache_path <- file.path(out_dir, "cache_m3_outs_2027-04-10.rds")

  # Write a valid cached artifact matching fingerprint (live_date, max_game_date, n_rows, n_games, n_sched_rows, n_folds)
  fake_live_ts <- tibble(game_pk = c(1L, 2L), game_date = as.Date(c("2027-04-08", "2027-04-09")))
  fake_sched   <- tibble(game_pk = c(1L, 2L))
  fp <- list(
    live_date     = "2027-04-10",
    max_game_date = "2027-04-09",
    n_rows        = 2L,
    n_games       = 2L,
    n_sched_rows  = 2L,
    n_folds       = 5L,
    model_version = "M3_Hook_Spline_GAM_v1"
  )
  fake_obj <- list(
    fingerprint     = fp,
    fit_obj         = list(model_name = "M3_Hook_Spline_GAM", fit_hook = list(), fit_m3 = list(), n_train = 100L, n_ret = 1000L),
    sp_prior_latest = tibble(sp_mlbam = 543037L, n_starts = 3L, dyn_outs_mu = 16.5)
  )
  saveRDS(fake_obj, cache_path)

  # 1. Exact fingerprint -> cache hit (from_cache = TRUE)
  hit <- load_or_fit_outs_model(fake_live_ts, fake_sched, d_today, out_dir, n_folds = 5L)
  expect_true(hit$from_cache)
  expect_equal(hit$fit_obj$n_train, 100L)
  expect_equal(hit$sp_prior_latest$dyn_outs_mu[1], 16.5)

  # 2. Schedule change invalidates fingerprint -> misses cache and enters build_outs_training_checkpoints()
  expect_error(
    load_or_fit_outs_model(fake_live_ts, bind_rows(fake_sched, tibble(game_pk = 3L)), d_today, out_dir, n_folds = 5L),
    "inning"
  )

  # 3. Corrupt cache file must NOT crash in readRDS; falls through cleanly to build_outs_training_checkpoints()
  writeLines("corrupt rds bytes", cache_path)
  expect_error(
    load_or_fit_outs_model(fake_live_ts, fake_sched, d_today, out_dir, n_folds = 5L),
    "inning"
  )
})
