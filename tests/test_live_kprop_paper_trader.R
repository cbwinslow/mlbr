suppressPackageStartupMessages({
  library(testthat)
  library(tibble)
})

# Load the code from this checkout (not a fixed path), whether run from the repo root or tests/.
source(file.path(if (file.exists("R/live_kprop_paper_trader.R")) "." else "..", "R/live_kprop_paper_trader.R"))

test_that("ADR-045 and ADR-021 guardrails fail fast on invalid params", {
  expect_error(parse_cli_args(c("--kelly", "0.25")), "RISK GUARDRAIL VIOLATION")
  expect_error(parse_cli_args(c("--cap", "0.05")),   "RISK GUARDRAIL VIOLATION")
  expect_error(parse_cli_args(c("--max-daily-risk", "0.80")), "RISK GUARDRAIL VIOLATION")
  expect_error(parse_cli_args(c("--min-vol-20m", "-1")), "Invalid --min-vol-20m")
  expect_error(parse_cli_args(c("--out-dir", "data/gold")), "ADR-021 GUARDRAIL VIOLATION")
  expect_error(parse_cli_args(c("--out-dir", "site/figures")), "ADR-021 GUARDRAIL VIOLATION")
  expect_error(parse_cli_args(c("--out-dir", "/tmp/leak")), "ADR-021 GUARDRAIL VIOLATION")
  expect_error(parse_cli_args(c("--mode", "invalid")), "Invalid --mode")
  expect_error(parse_cli_args(c("--tier", "T9")),      "Invalid --tier")
  cfg <- parse_cli_args(c("--mode", "replay", "--tier", "T5", "--kelly", "0.02", "--cap", "0.005"))
  expect_equal(cfg$max_spread, 0.06)
  expect_equal(cfg$min_edge,   0.05)
})

test_that("score_and_select_orders deduplicates to 1 best-edge strike and uses unrounded unit screening fee", {
  cfg <- parse_cli_args(c("--tier", "T5", "--slippage-c", "1"))
  q <- tibble(
    game_pk   = c(100L, 100L, 100L),
    game_date = as.Date(rep("2026-07-02", 3)),
    sp_mlbam  = c(555L, 555L, 555L),
    inning    = c(3L, 3L, 3L),
    strike    = c(4.5, 5.5, 6.5),
    p_model   = c(0.75, 0.62, 0.20),
    yes_bid   = c(0.55, 0.45, 0.25),
    yes_ask   = c(0.60, 0.50, 0.30),
    vol_20m   = c(5, 5, 5),
    y_out     = c(1L, 1L, 0L)
  )
  sel <- score_and_select_orders(q, cfg)
  expect_equal(nrow(sel), 1L)
  expect_equal(sel$strike, 4.5)
  expect_equal(sel$side, "YES")
  expected_fee <- mlbr::kalshi_taker_fee(0.61, multiplier = 0.5, contracts = 1L, round_up = FALSE)
  expect_equal(sel$cost_unit_est, 0.61 + expected_fee, tolerance = 1e-10)
})

test_that("size_and_settle_paper_orders enforces causal max-daily-risk cap and exact order-level fee", {
  cfg <- parse_cli_args(c("--kelly", "0.02", "--cap", "0.005", "--max-daily-risk", "0.006", "--bankroll", "10000"))
  ord <- tibble(
    game_pk       = c(1L, 2L),
    game_date     = as.Date(c("2026-07-02", "2026-07-02")),
    ts_chk        = c(1000, 2000),
    sp_mlbam      = c(10L, 20L),
    inning        = c(3L, 3L),
    side          = c("YES", "YES"),
    p_side        = c(0.90, 0.90),
    p_eff_side    = c(0.50, 0.50),
    cost_unit_est = c(0.50875, 0.50875),
    y_out         = c(1L, 1L)
  )
  res <- size_and_settle_paper_orders(ord, cfg)
  # Trade 1 takes ~$50 (0.50% cap), leaving only $10 under 0.60% ($60) daily risk cap -> Trade 2 halted causally
  expect_lte(res$orders$stake_usd[1], 50.0 + 1e-6)
  expect_equal(
    res$orders$order_fee[1],
    mlbr::kalshi_taker_fee(0.50, multiplier = 0.5, contracts = res$orders$contracts[1], round_up = TRUE),
    tolerance = 1e-10
  )
  expect_true(res$orders$halted_cap[2])
  expect_equal(res$orders$contracts[2], 0L)
})

test_that("end-to-end historical replay is strictly causal and starter-only on Locked Test 2026-07-01..2026-07-05", {
  skip_if_not(dir.exists(file.path(mlbr::default_lake(), "data/raw/mlbmeta/live_pitch_timestamps/season=2026")),
              "needs the 2026 data lake")
  cfg <- parse_cli_args(c("--mode", "replay", "--start-date", "2026-07-01", "--end-date", "2026-07-05",
                          "--tier", "T5", "--kelly", "0.02", "--cap", "0.005", "--slippage-c", "1"))
  res <- run_historical_replay(cfg)
  expect_lt(res$train_max_date, as.Date("2026-07-01"))
  # Starter-only pre-July 1 checkpoints (~11,263, NOT ~12,726 with relievers)
  expect_lt(res$n_train_rows, 11600L)
  expect_gt(nrow(res$orders), 10L)
  expect_true(all(res$orders$stake_usd <= res$orders$sod_bankroll * 0.005 + 1e-6))
})

test_that("live daemon CLI flags validate --once, --poll-sec, --side, and --date", {
  cfg <- parse_cli_args(c("--mode", "live", "--once", "--poll-sec", "45", "--side", "no_only", "--date", "2026-07-04"))
  expect_true(cfg$once)
  expect_equal(cfg$poll_sec, 45)
  expect_equal(cfg$side, "no_only")
  expect_equal(cfg$live_date, "2026-07-04")

  expect_error(parse_cli_args(c("--poll-sec", "5")),  "poll-sec")
  expect_error(parse_cli_args(c("--poll-sec", "600")), "poll-sec")
  expect_error(parse_cli_args(c("--side", "yes_only")), "side")
  expect_error(parse_cli_args(c("--date", "not-a-date")), "date")
})

test_that("fetch_mlb_live_schedule and fetch_kalshi_open_kprop_markets parse mocked JSON cleanly", {
  mock_mlb <- function(url) {
    list(dates = list(list(games = list(
      list(gamePk = 999001L,
           status = list(abstractGameState = "Live", detailedState = "In Progress"),
           teams  = list(home = list(team = list(id = 147L)), away = list(team = list(id = 111L))))
    ))))
  }
  sc <- fetch_mlb_live_schedule("2026-07-04", http_get = mock_mlb)
  expect_equal(nrow(sc), 1L)
  expect_equal(sc$game_pk, 999001L)
  expect_equal(sc$abstract_state, "Live")

  call_n <- 0L
  mock_kalshi <- function(url) {
    call_n <<- call_n + 1L
    if (call_n == 1L) {
      list(cursor = "NEXTPAGE", markets = list(
        list(ticker = "KXMLBKS-26JUL04-TEST-6", event_ticker = "KXMLBKS-26JUL04-TEST",
             status = "open", yes_sub_title = "Gerrit Cole: 6+", floor_strike = 5.5,
             yes_bid_dollars = "0.5200", yes_ask_dollars = "0.5600", volume_fp = "120.5")
      ))
    } else {
      list(cursor = "", markets = list(
        list(ticker = "KXMLBKS-26JUL04-TEST-7", event_ticker = "KXMLBKS-26JUL04-TEST",
             status = "open", yes_sub_title = "Gerrit Cole: 7+", floor_strike = 6.5,
             yes_bid = 30, yes_ask = 35, volume = 80)
      ))
    }
  }
  mk <- fetch_kalshi_open_kprop_markets("KXMLBKS", http_get = mock_kalshi)
  expect_equal(nrow(mk), 2L)
  expect_equal(mk$yes_bid, c(0.52, 0.30), tolerance = 1e-8)
  expect_equal(mk$yes_ask, c(0.56, 0.35), tolerance = 1e-8)
  expect_equal(mk$vol_20m, c(120.5, 80.0), tolerance = 1e-8)
})

test_that("detect_completed_sp_checkpoints identifies completed starter innings only", {
  df <- tibble(
    game_pk      = rep(999001L, 4),
    half_inning  = rep("top", 4),
    inning       = c(1L, 1L, 2L, 2L),
    at_bat_index = c(1L, 2L, 3L, 4L),
    pitch_number = c(1L, 1L, 1L, 1L),
    pitcher_id   = c(543037L, 543037L, 543037L, 543037L),
    pitcher_name = rep("Gerrit Cole", 4),
    outs_after   = c(1L, 3L, 1L, 2L),
    pitch_end_ts = c("2026-07-04T23:10:00Z", "2026-07-04T23:15:00Z",
                     "2026-07-04T23:25:00Z", "2026-07-04T23:28:00Z")
  )
  chks <- detect_completed_sp_checkpoints(df, max_inning = 5L)
  # Only inning 1 reached outs_after == 3; inning 2 is still in progress (outs_after == 2)
  expect_equal(nrow(chks), 1L)
  expect_equal(chks$inning, 1L)
  expect_equal(chks$sp_mlbam, 543037L)
})

test_that("run_live_paper_poll_cycle gracefully handles NO_LIVE_GAMES and deduplicates across cycles", {
  cfg <- parse_cli_args(c("--mode", "live", "--once", "--tier", "T5", "--date", "2026-12-05"))
  mock_empty <- function(url) list(dates = list())
  tmp_ledger <- tempfile(fileext = ".parquet")
  res0 <- run_live_paper_poll_cycle(cfg, fit_obj = NULL, sp_prior_df = tibble(),
                                    bp_df = tibble(), ledger_path = tmp_ledger,
                                    game_date = "2026-12-05", http_get = mock_empty)
  expect_equal(res0$status, "NO_LIVE_GAMES")
  expect_equal(res0$n_new_orders, 0L)
})
test_that("run_live_paper_poll_cycle executes mocked live cycle and deduplicates on Cycle 2", {
  # Minimal synthetic trained fit_obj using fit_live_hook_survival
  set.seed(50)
  n_tr <- 120L
  tr_syn <- tibble(
    game_date = as.Date("2026-04-01") + (seq_len(n_tr) %% 30L),
    mu_so = runif(n_tr, 4, 7), dyn_csw = runif(n_tr, 0.25, 0.33), dyn_k = runif(n_tr, 0.18, 0.28),
    inning = sample(1:5, n_tr, replace = TRUE), pitches_so_far = sample(15:75, n_tr, replace = TRUE),
    bf_so_far = sample(4:20, n_tr, replace = TRUE), is_tto2p = as.integer(runif(n_tr) > 0.5),
    k_so_far = sample(0:6, n_tr, replace = TRUE), bb_so_far = sample(0:3, n_tr, replace = TRUE),
    csw_so_far = sample(4:25, n_tr, replace = TRUE), runs_allowed_so_far = sample(0:4, n_tr, replace = TRUE),
    pitches_in_cur_inn = sample(10:25, n_tr, replace = TRUE), runs_in_cur_inn = sample(0:2, n_tr, replace = TRUE),
    bb_in_cur_inn = sample(0:2, n_tr, replace = TRUE), score_diff = sample(-3:3, n_tr, replace = TRUE),
    abs_score_diff = abs(score_diff), dv_ff = rnorm(n_tr, 0, 0.5), dv_ff_in_game = rnorm(n_tr, 0, 0.4),
    dspin_ff = rnorm(n_tr, 0, 40), dext_ff = rnorm(n_tr, 0, 0.1), drel_drift = runif(n_tr, 0, 0.2),
    bp_pitches_3d = runif(n_tr, 40, 120), bp_pitches_7d = runif(n_tr, 100, 280),
    hooked_before_next = rbinom(n_tr, 1, 0.3), rem_bf = rpois(n_tr, 8), k_rem = rnbinom(n_tr, size = 3, mu = 3)
  )
  fit_syn <- mlbr::fit_live_hook_survival(tr_syn, cross_fit = FALSE)

  # Mock MLB schedule, live feed (1 completed inning with 3 Ks), and open Kalshi market (clearly mispriced)
  mock_http <- function(url) {
    if (grepl("statsapi\\.mlb\\.com/api/v1/schedule", url)) {
      return(list(dates = list(list(games = list(
        list(gamePk = 888001L,
             status = list(abstractGameState = "Live", detailedState = "In Progress"),
             teams = list(home = list(team = list(id = 147L)), away = list(team = list(id = 111L))))
      )))))
    }
    if (grepl("statsapi\\.mlb\\.com/api/v1\\.1/game/888001/feed/live", url)) {
      make_pa <- function(ab_idx, out_end, ts_s, ts_e) {
        list(
          about = list(atBatIndex = ab_idx, inning = 1L, halfInning = "top",
                       startTime = ts_s, endTime = ts_e),
          matchup = list(pitcher = list(id = 543037L, fullName = "Gerrit Cole"),
                         pitchHand = list(code = "R"),
                         batter = list(id = 600000L + ab_idx),
                         batSide = list(code = "R")),
          result = list(eventType = "strikeout", rbi = 0L, awayScore = 0L, homeScore = 0L),
          count = list(balls = 0L, strikes = 2L, outs = out_end),
          playEvents = list(
            list(isPitch = TRUE, pitchNumber = 1L, startTime = ts_s, endTime = ts_e,
                 details = list(type = list(code = "FF"), call = list(code = "S"),
                                isStrike = TRUE, isInPlay = FALSE),
                 count = list(balls = 0L, strikes = 2L, outs = out_end),
                 pitchData = list(startSpeed = 97.5, extension = 6.5,
                                  breaks = list(spinRate = 2450, spinDirection = 200),
                                  coordinates = list(x0 = -1.5, z0 = 6.0, pfxX = -5, pfxZ = 16, pX = 0.1, pZ = 2.5)))
          )
        )
      }
      return(list(liveData = list(plays = list(allPlays = list(
        make_pa(0L, 1L, "2026-07-04T23:05:00Z", "2026-07-04T23:06:00Z"),
        make_pa(1L, 2L, "2026-07-04T23:07:00Z", "2026-07-04T23:08:00Z"),
        make_pa(2L, 3L, "2026-07-04T23:09:00Z", "2026-07-04T23:10:00Z")
      )))))
    }
    if (grepl("api\\.elections\\.kalshi\\.com", url)) {
      return(list(cursor = "", markets = list(
        list(ticker = "KXMLBKS-26JUL04-TEST-4", event_ticker = "KXMLBKS-26JUL04-TEST",
             status = "open", yes_sub_title = "Gerrit Cole: 4+", floor_strike = 3.5,
             yes_bid_dollars = "0.5000", yes_ask_dollars = "0.5400", volume_fp = "250.0")
      )))
    }
    stop("Unexpected URL in mock_http: ", url)
  }

  cfg <- parse_cli_args(c("--mode", "live", "--once", "--tier", "T5", "--slippage-c", "1", "--date", "2026-07-04"))
  tmp_ledger <- tempfile(fileext = ".parquet")
  on.exit(unlink(tmp_ledger), add = TRUE)

  sp_prior <- tibble(sp_mlbam = 543037L, dyn_k = 0.28, dyn_csw = 0.31, mu_so = 6.5)
  bp_empty <- tibble(game_pk = integer(), half_inning = character(), bp_pitches_3d = numeric(), bp_pitches_7d = numeric())

  # Cycle 1: detects completed inning 1, scores, writes 1 paper order to ledger
  now_ref <- as.numeric(as.POSIXct("2026-07-04T23:11:00Z", format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"))
  on.exit(unlink(paste0(tmp_ledger, ".seen.rds")), add = TRUE)
  c1 <- run_live_paper_poll_cycle(cfg, fit_syn, sp_prior, bp_empty, tmp_ledger,
                                  game_date = "2026-07-04", http_get = mock_http, now_utc = now_ref)
  expect_equal(c1$status, "OK")
  expect_equal(c1$n_new_orders, 1L)
  expect_true(file.exists(tmp_ledger))
  expect_true(all(c1$orders$paper_only))

  # Cycle 2 on the exact same inning: strictly deduplicated -> NO_NEW_CHECKPOINTS
  c2 <- run_live_paper_poll_cycle(cfg, fit_syn, sp_prior, bp_empty, tmp_ledger,
                                  game_date = "2026-07-04", http_get = mock_http, now_utc = now_ref + 30)
  expect_equal(c2$status, "NO_NEW_CHECKPOINTS")
  expect_equal(c2$n_new_orders, 0L)
})

test_that("audit regressions: mid-inning reliever hook excluded, stale checkpoints skipped, 0-order checkpoints deduplicated, wrong-date contracts blocked", {
  # Finding #2: Mid-inning reliever finishing out 3 must NOT emit a starter checkpoint
  df_rel <- tibble(
    game_pk      = rep(999002L, 3),
    half_inning  = rep("top", 3),
    inning       = c(1L, 1L, 1L),
    at_bat_index = c(1L, 2L, 3L),
    pitch_number = c(1L, 1L, 1L),
    pitcher_id   = c(543037L, 543037L, 999999L),
    pitcher_name = c("Gerrit Cole", "Gerrit Cole", "Reliever Bob"),
    outs_after   = c(1L, 2L, 3L),
    pitch_end_ts = c("2026-07-04T23:05:00Z", "2026-07-04T23:07:00Z", "2026-07-04T23:10:00Z")
  )
  expect_equal(nrow(detect_completed_sp_checkpoints(df_rel, max_inning = 5L)), 0L)

  # Minimal synthetic model
  set.seed(51)
  n_tr <- 120L
  tr_syn <- tibble(
    game_date = as.Date("2026-04-01") + (seq_len(n_tr) %% 30L),
    mu_so = runif(n_tr, 4, 7), dyn_csw = runif(n_tr, 0.25, 0.33), dyn_k = runif(n_tr, 0.18, 0.28),
    inning = sample(1:5, n_tr, replace = TRUE), pitches_so_far = sample(15:75, n_tr, replace = TRUE),
    bf_so_far = sample(4:20, n_tr, replace = TRUE), is_tto2p = as.integer(runif(n_tr) > 0.5),
    k_so_far = sample(0:6, n_tr, replace = TRUE), bb_so_far = sample(0:3, n_tr, replace = TRUE),
    csw_so_far = sample(4:25, n_tr, replace = TRUE), runs_allowed_so_far = sample(0:4, n_tr, replace = TRUE),
    pitches_in_cur_inn = sample(10:25, n_tr, replace = TRUE), runs_in_cur_inn = sample(0:2, n_tr, replace = TRUE),
    bb_in_cur_inn = sample(0:2, n_tr, replace = TRUE), score_diff = sample(-3:3, n_tr, replace = TRUE),
    abs_score_diff = abs(score_diff), dv_ff = rnorm(n_tr, 0, 0.5), dv_ff_in_game = rnorm(n_tr, 0, 0.4),
    dspin_ff = rnorm(n_tr, 0, 40), dext_ff = rnorm(n_tr, 0, 0.1), drel_drift = runif(n_tr, 0, 0.2),
    bp_pitches_3d = runif(n_tr, 40, 120), bp_pitches_7d = runif(n_tr, 100, 280),
    hooked_before_next = rbinom(n_tr, 1, 0.3), rem_bf = rpois(n_tr, 8), k_rem = rnbinom(n_tr, size = 3, mu = 3)
  )
  fit_syn <- mlbr::fit_live_hook_survival(tr_syn, cross_fit = FALSE)
  sp_prior <- tibble(sp_mlbam = 543037L, dyn_k = 0.28, dyn_csw = 0.31, mu_so = 6.5)
  bp_empty <- tibble(game_pk = integer(), half_inning = character(), bp_pitches_3d = numeric(), bp_pitches_7d = numeric())
  cfg <- parse_cli_args(c("--mode", "live", "--once", "--tier", "T5", "--slippage-c", "1", "--date", "2026-07-04"))

  make_mock <- function(ev_ticker) {
    function(url) {
      if (grepl("schedule", url)) {
        return(list(dates = list(list(games = list(
          list(gamePk = 888002L, status = list(abstractGameState = "Live", detailedState = "In Progress"),
               teams = list(home = list(team = list(id = 147L)), away = list(team = list(id = 111L))))
        )))))
      }
      if (grepl("feed/live", url)) {
        make_pa <- function(ab_idx, out_end, ts_s, ts_e) {
          list(
            about = list(atBatIndex = ab_idx, inning = 1L, halfInning = "top", startTime = ts_s, endTime = ts_e),
            matchup = list(pitcher = list(id = 543037L, fullName = "Gerrit Cole"), pitchHand = list(code = "R"),
                           batter = list(id = 600000L + ab_idx), batSide = list(code = "R")),
            result = list(eventType = "strikeout", rbi = 0L, awayScore = 0L, homeScore = 0L),
            count = list(balls = 0L, strikes = 2L, outs = out_end),
            playEvents = list(
              list(isPitch = TRUE, pitchNumber = 1L, startTime = ts_s, endTime = ts_e,
                   details = list(type = list(code = "FF"), call = list(code = "S"), isStrike = TRUE, isInPlay = FALSE),
                   count = list(balls = 0L, strikes = 2L, outs = out_end),
                   pitchData = list(startSpeed = 97.5, extension = 6.5,
                                    breaks = list(spinRate = 2450, spinDirection = 200),
                                    coordinates = list(x0 = -1.5, z0 = 6.0, pfxX = -5, pfxZ = 16, pX = 0.1, pZ = 2.5)))
            )
          )
        }
        return(list(liveData = list(plays = list(allPlays = list(
          make_pa(0L, 1L, "2026-07-04T23:05:00Z", "2026-07-04T23:06:00Z"),
          make_pa(1L, 2L, "2026-07-04T23:07:00Z", "2026-07-04T23:08:00Z"),
          make_pa(2L, 3L, "2026-07-04T23:09:00Z", "2026-07-04T23:10:00Z")
        )))))
      }
      list(cursor = "", markets = list(
        list(ticker = paste0(ev_ticker, "-4"), event_ticker = ev_ticker,
             status = "open", yes_sub_title = "Gerrit Cole: 4+", floor_strike = 3.5,
             yes_bid_dollars = "0.2000", yes_ask_dollars = "0.6000", volume_fp = "250.0")
      ))
    }
  }

  # Finding #1a: Stale checkpoint (>180s old) is skipped
  l1 <- tempfile(fileext = ".parquet"); on.exit(unlink(c(l1, paste0(l1, ".seen.rds"))), add = TRUE)
  now_stale <- as.numeric(as.POSIXct("2026-07-04T23:20:00Z", format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"))
  rs <- run_live_paper_poll_cycle(cfg, fit_syn, sp_prior, bp_empty, l1,
                                  game_date = "2026-07-04", http_get = make_mock("KXMLBKS-26JUL04-TEST"),
                                  now_utc = now_stale, max_age_sec = 180)
  expect_equal(rs$status, "STALE_CHECKPOINTS_SKIPPED")

  # Finding #1b: 0-order checkpoint (wide 40c spread) still persisted in seen_path -> Cycle 2 NO_NEW_CHECKPOINTS
  l2 <- tempfile(fileext = ".parquet"); on.exit(unlink(c(l2, paste0(l2, ".seen.rds"))), add = TRUE)
  now_ok <- as.numeric(as.POSIXct("2026-07-04T23:11:00Z", format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"))
  r0 <- run_live_paper_poll_cycle(cfg, fit_syn, sp_prior, bp_empty, l2,
                                  game_date = "2026-07-04", http_get = make_mock("KXMLBKS-26JUL04-TEST"),
                                  now_utc = now_ok, max_age_sec = 180)
  expect_equal(r0$status, "NO_QUALIFYING_EDGES")
  r0_dup <- run_live_paper_poll_cycle(cfg, fit_syn, sp_prior, bp_empty, l2,
                                      game_date = "2026-07-04", http_get = make_mock("KXMLBKS-26JUL04-TEST"),
                                      now_utc = now_ok + 30, max_age_sec = 180)
  expect_equal(r0_dup$status, "NO_NEW_CHECKPOINTS")

  # Finding #5: Wrong-date Kalshi event_ticker (26JUL05 vs 2026-07-04) rejected -> NO_MATCHED_QUOTES
  l3 <- tempfile(fileext = ".parquet"); on.exit(unlink(c(l3, paste0(l3, ".seen.rds"))), add = TRUE)
  rw <- run_live_paper_poll_cycle(cfg, fit_syn, sp_prior, bp_empty, l3,
                                  game_date = "2026-07-04", http_get = make_mock("KXMLBKS-26JUL05-NEXT"),
                                  now_utc = now_ok, max_age_sec = 180)
  expect_equal(rw$status, "NO_MATCHED_QUOTES")

  # A failed Kalshi request must not consume the checkpoint: the next poll retries it
  # while it is still inside the freshness window.
  l4 <- tempfile(fileext = ".parquet"); on.exit(unlink(c(l4, paste0(l4, ".seen.rds"))), add = TRUE)
  ok_mock <- make_mock("KXMLBKS-26JUL04-TEST")
  kalshi_down <- function(url) {
    if (grepl("kalshi", url)) stop("HTTP 429")
    ok_mock(url)
  }
  expect_error(run_live_paper_poll_cycle(cfg, fit_syn, sp_prior, bp_empty, l4,
                                         game_date = "2026-07-04", http_get = kalshi_down,
                                         now_utc = now_ok, max_age_sec = 180), "HTTP 429")
  retry <- run_live_paper_poll_cycle(cfg, fit_syn, sp_prior, bp_empty, l4,
                                     game_date = "2026-07-04", http_get = ok_mock,
                                     now_utc = now_ok + 30, max_age_sec = 180)
  expect_equal(retry$status, "NO_QUALIFYING_EDGES")

  # Entry window matches the audited replay: nothing is evaluated (or consumed) before +60s.
  l5 <- tempfile(fileext = ".parquet"); on.exit(unlink(c(l5, paste0(l5, ".seen.rds"))), add = TRUE)
  early <- run_live_paper_poll_cycle(cfg, fit_syn, sp_prior, bp_empty, l5,
                                     game_date = "2026-07-04", http_get = ok_mock,
                                     now_utc = now_ok - 40, max_age_sec = 180)
  expect_equal(early$status, "AWAITING_ENTRY_WINDOW")
  later <- run_live_paper_poll_cycle(cfg, fit_syn, sp_prior, bp_empty, l5,
                                     game_date = "2026-07-04", http_get = ok_mock,
                                     now_utc = now_ok, max_age_sec = 180)
  expect_equal(later$status, "NO_QUALIFYING_EDGES")
})

test_that("fetch_kalshi_open_kprop_markets parses yes_bid_size_fp and yes_ask_size_fp", {
  mock_http <- function(url) {
    list(
      markets = list(
        list(ticker = "KXMLBKS-26JUL15NYYBOS-A-5", event_ticker = "KXMLBKS-26JUL15NYYBOS-A",
             status = "open", yes_sub_title = "Gerrit Cole: 5+", floor_strike = 5,
             yes_bid_dollars = "0.5200", yes_ask_dollars = "0.5600",
             yes_bid_size_fp = "14.50", yes_ask_size_fp = "22.00", volume_fp = "120.00"),
        list(ticker = "KXMLBKS-26JUL15NYYBOS-A-6", event_ticker = "KXMLBKS-26JUL15NYYBOS-A",
             status = "open", yes_sub_title = "Gerrit Cole: 6+", floor_strike = 6,
             yes_bid = 30, yes_ask = 34, volume = 50)
      ),
      cursor = NULL
    )
  }
  df <- fetch_kalshi_open_kprop_markets("KXMLBKS", http_get = mock_http)
  expect_equal(nrow(df), 2L)
  expect_equal(df$yes_bid_size_fp[1], 14.5)
  expect_equal(df$yes_ask_size_fp[1], 22.0)
  expect_true(is.na(df$yes_bid_size_fp[2]))
  expect_true(is.na(df$yes_ask_size_fp[2]))
})

test_that("size_and_settle_paper_orders enforces top_of_book_size depth cap and recomputes exact fees", {
  cfg <- parse_cli_args(c("--tier", "T5", "--kelly", "0.02", "--cap", "0.005", "--slippage-c", "1", "--bankroll", "10000"))
  q <- tibble(
    game_pk = c(1L, 2L, 3L),
    game_date = rep(as.Date("2026-07-15"), 3L),
    sp_mlbam = c(101L, 102L, 103L),
    inning = c(2L, 2L, 2L),
    strike = c(5.5, 5.5, 5.5),
    p_model = c(0.15, 0.15, 0.85),
    yes_bid = c(0.50, 0.50, 0.50),
    yes_ask = c(0.54, 0.54, 0.54),
    yes_bid_size_fp = c(7.9, 0.5, 100.0),
    yes_ask_size_fp = c(100.0, 100.0, 5.2),
    vol_20m = c(50, 50, 50)
  )
  sel <- score_and_select_orders(q, cfg)
  res <- size_and_settle_paper_orders(sel, cfg)
  o1 <- res$orders |> filter(game_pk == 1L)
  o2 <- res$orders |> filter(game_pk == 2L)
  o3 <- res$orders |> filter(game_pk == 3L)
  expect_equal(o1$side, "NO")
  expect_equal(o1$contracts, 7L)
  expect_true(o1$capped_depth)
  expect_equal(o1$order_fee, mlbr::kalshi_taker_fee(o1$p_eff_side, multiplier = 0.5, contracts = 7L, round_up = TRUE))
  expect_equal(o2$contracts, 0L)
  expect_true(o2$capped_depth)
  expect_equal(o3$side, "YES")
  expect_equal(o3$contracts, 5L)
  expect_true(o3$capped_depth)
  expect_equal(o3$order_fee, mlbr::kalshi_taker_fee(o3$p_eff_side, multiplier = 0.5, contracts = 5L, round_up = TRUE))
})

test_that("run_live_paper_poll_cycle scores with whiff_post (used_whiff = TRUE) and caps to top-of-book depth", {
  set.seed(501)
  n <- 300L
  tr <- tibble(
    game_date = as.Date("2026-04-01") + rep(0:29, each = 10L),
    mu_so = runif(n, 3.5, 7.5),
    dyn_csw = runif(n, 0.24, 0.34),
    dyn_whiff = runif(n, 0.08, 0.18),
    dyn_k = runif(n, 0.16, 0.30),
    inning = sample(1:5, n, replace = TRUE),
    pitches_so_far = 15L * inning + sample(-4:12, n, replace = TRUE),
    bf_so_far = 4L * inning + sample(-1:3, n, replace = TRUE),
    is_tto2p = as.integer(inning >= 3L),
    k_so_far = rbinom(n, 4L, 0.25) + pmax(inning - 2L, 0L),
    bb_so_far = rbinom(n, 3L, 0.2),
    whiff_so_far = round(pitches_so_far * dyn_whiff),
    csw_so_far = round(pitches_so_far * dyn_csw),
    runs_allowed_so_far = rpois(n, 1.0),
    pitches_in_cur_inn = sample(8:28, n, replace = TRUE),
    runs_in_cur_inn = rpois(n, 0.3),
    bb_in_cur_inn = rbinom(n, 2L, 0.15),
    score_diff = sample(-4:4, n, replace = TRUE),
    abs_score_diff = abs(score_diff),
    dv_ff = rnorm(n, 0, 0.8),
    dv_ff_in_game = rnorm(n, 0, 0.5),
    dspin_ff = rnorm(n, 0, 40),
    dext_ff = rnorm(n, 0, 0.1),
    drel_drift = abs(rnorm(n, 0.1, 0.05)),
    bp_pitches_3d = runif(n, 40, 180),
    bp_pitches_7d = runif(n, 150, 400),
    hooked_before_next = rbinom(n, 1L, plogis(-5.5 + 0.055 * pitches_so_far + 0.4 * inning)),
    rem_bf = pmax(0L, round((1 - hooked_before_next) * rpois(n, pmax(1, 14 - 2 * inning)))),
    k_rem = rbinom(n, rem_bf, pmin(pmax(0.12 + 0.9 * dyn_whiff, 0.05), 0.55))
  )
  fit_w <- mlbr::fit_live_hook_survival(tr, cross_fit = TRUE)
  expect_true(isTRUE(fit_w$used_whiff))

  now_ts <- as.numeric(as.POSIXct("2026-07-15T23:30:00Z", format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  mock_http <- function(url) {
    if (grepl("schedule", url)) {
      return(list(dates = list(list(games = list(list(
        gamePk = 990001L,
        status = list(abstractGameState = "Live", detailedState = "In Progress"),
        teams = list(home = list(team = list(id = 147L)), away = list(team = list(id = 111L)))
      ))))))
    }
    if (grepl("feed/live", url)) {
      mk_play <- function(idx, outs_after, end_t) {
        list(
          about = list(atBatIndex = idx, inning = 1L, halfInning = "top", endTime = end_t),
          count = list(outs = outs_after),
          result = list(event = "Groundout", rbi = 0L, homeScore = 0L, awayScore = 0L),
          matchup = list(pitcher = list(id = 543037L, fullName = "Gerrit Cole"),
                         batter = list(id = 600000L + idx, fullName = "Batter")),
          playEvents = list(list(
            isPitch = TRUE, pitchNumber = 1L, endTime = end_t,
            details = list(type = list(code = "FF"), description = "Swinging Strike", call = list(code = "S")),
            pitchData = list(startSpeed = 96.5, extension = 6.5,
                             breaks = list(spinRate = 2400),
                             coordinates = list(x0 = -2.0, z0 = 6.0))
          ))
        )
      }
      return(list(liveData = list(plays = list(allPlays = list(
        mk_play(0L, 1L, "2026-07-15T23:28:00Z"),
        mk_play(1L, 2L, "2026-07-15T23:28:30Z"),
        mk_play(2L, 3L, "2026-07-15T23:29:00Z")
      )))))
    }
    list(markets = list(list(
      ticker = "KXMLBKS-26JUL15BOSNYY-COLE-9",
      event_ticker = "KXMLBKS-26JUL15BOSNYY-COLE",
      status = "open",
      yes_sub_title = "Gerrit Cole: 9+",
      floor_strike = 9,
      yes_bid_dollars = "0.5000",
      yes_ask_dollars = "0.5400",
      yes_bid_size_fp = "6.00",
      yes_ask_size_fp = "25.00",
      volume_fp = "100.00"
    )), cursor = NULL)
  }

  tmp_ledger <- tempfile(fileext = ".parquet")
  cfg <- parse_cli_args(c("--mode", "live", "--tier", "T5", "--side", "no_only", "--bankroll", "10000"))
  sp_pr <- tibble(sp_mlbam = 543037L, dyn_k = 0.25, dyn_csw = 0.30, dyn_whiff = 0.14, mu_so = 5.5)
  bp_d  <- tibble(game_pk = 990001L, half_inning = "top", bp_pitches_3d = 80, bp_pitches_7d = 200)
  out <- run_live_paper_poll_cycle(cfg, fit_w, sp_pr, bp_d, tmp_ledger,
                                   game_date = as.Date("2026-07-15"),
                                   http_get = mock_http, now_utc = now_ts)
  expect_equal(out$status, "OK")
  expect_equal(out$n_new_orders, 1L)
  expect_equal(out$orders$side[1], "NO")
  expect_equal(out$orders$contracts[1], 6L)
  expect_true(out$orders$capped_depth[1])
  expect_true(is.finite(out$orders$whiff_post[1]))
})

test_that("check_paper_circuit_breaker halts daemon on breached drawdown and passes when healthy", {
  td <- tempfile("cb_test_")
  sub_dir <- file.path(td, "paper_sub")
  dir.create(sub_dir, recursive = TRUE)
  on.exit(unlink(td, recursive = TRUE), add = TRUE)

  cb0 <- check_paper_circuit_breaker(sub_dir)
  expect_equal(cb0$status, "OK")

  halt_daily <- tibble(
    game_date       = as.Date(c("2026-07-01", "2026-07-02")),
    n_orders        = c(10L, 12L),
    n_settled       = c(10L, 12L),
    settled_stake   = c(2000.0, 2000.0),
    settled_pnl_usd = c(-1500.0, -1300.0)
  )
  arrow::write_parquet(halt_daily, file.path(sub_dir, "live_kprop_daily_settlement.parquet"))

  cb_halt <- check_paper_circuit_breaker(sub_dir)
  expect_equal(cb_halt$status, "HALT")

  cfg_halt <- parse_cli_args(c("--mode", "live", "--once", "--date", "2026-07-03", "--out-dir", "paper_sub"))
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(tempdir())
  repo_root <- if (file.exists(file.path(old_wd, "R", "report_paper_trading.R"))) old_wd else dirname(old_wd)
  cb_outside <- check_paper_circuit_breaker(sub_dir, lake = repo_root)
  expect_equal(cb_outside$status, "HALT")
  setwd(repo_root)
  res_halt <- run_live_paper_daemon(cfg_halt, lake = td)
  setwd(old_wd)
  expect_equal(res_halt$status, "CIRCUIT_BREAKER_HALT")
  expect_equal(res_halt$n_new_orders, 0L)
})


test_that("CLI parses --september-cal and --pitchnet-shadow flags with FALSE default (ADR-054)", {
  cfg_def <- parse_cli_args(character(0))
  expect_false(isTRUE(cfg_def$september_cal))
  expect_false(isTRUE(cfg_def$pitchnet_shadow))
  cfg_on <- parse_cli_args(c("--september-cal", "--pitchnet-shadow"))
  expect_true(isTRUE(cfg_on$september_cal))
  expect_true(isTRUE(cfg_on$pitchnet_shadow))
})

test_that("PitchNet shadow mode attaches pn_* columns without altering M4_Base sizing and degrades gracefully on error (ADR-054)", {
  set.seed(2026)
  n <- 180L
  tr <- tibble(
    game_date = as.Date("2026-04-01") + rep(0:29, each = 6L),
    game_pk = rep(1:60, each = 3L),
    sp_mlbam = rep(1001:1020, length.out = n),
    dyn_csw = runif(n, 0.24, 0.34),
    dyn_whiff = runif(n, 0.08, 0.18),
    dyn_k = runif(n, 0.16, 0.30),
    mu_so = runif(n, 3.5, 7.5),
    inning = sample(1:5, n, replace = TRUE),
    pitches_so_far = 15L * inning + sample(-4:12, n, replace = TRUE),
    bf_so_far = 4L * inning + sample(-1:3, n, replace = TRUE),
    is_tto2p = as.integer(inning >= 3L),
    k_so_far = rbinom(n, 4L, 0.25) + pmax(inning - 2L, 0L),
    bb_so_far = rbinom(n, 3L, 0.2),
    whiff_so_far = round(pitches_so_far * dyn_whiff),
    csw_so_far = round(pitches_so_far * dyn_csw),
    runs_allowed_so_far = rpois(n, 1.0),
    pitches_in_cur_inn = sample(8:28, n, replace = TRUE),
    runs_in_cur_inn = rpois(n, 0.3),
    bb_in_cur_inn = rbinom(n, 2L, 0.15),
    score_diff = sample(-4:4, n, replace = TRUE),
    abs_score_diff = abs(score_diff),
    dv_ff = rnorm(n, 0, 0.8),
    dv_ff_in_game = rnorm(n, 0, 0.5),
    dspin_ff = rnorm(n, 0, 40),
    dext_ff = rnorm(n, 0, 0.1),
    drel_drift = abs(rnorm(n, 0.1, 0.05)),
    bp_pitches_3d = runif(n, 40, 180),
    bp_pitches_7d = runif(n, 150, 400),
    hooked_before_next = rbinom(n, 1L, plogis(-5.5 + 0.055 * pitches_so_far + 0.4 * inning)),
    rem_bf = pmax(0L, round((1 - hooked_before_next) * rpois(n, pmax(1, 14 - 2 * inning)))),
    k_rem = rbinom(n, rem_bf, pmin(pmax(0.12 + 0.9 * dyn_whiff, 0.05), 0.55))
  )
  fit_w <- mlbr::fit_live_hook_survival(tr, cross_fit = TRUE)

  now_ts <- as.numeric(as.POSIXct("2026-07-15T23:30:00Z", format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  mock_http <- function(url) {
    if (grepl("schedule", url)) {
      return(list(dates = list(list(games = list(list(
        gamePk = 990002L,
        status = list(abstractGameState = "Live", detailedState = "In Progress"),
        teams = list(home = list(team = list(id = 147L)), away = list(team = list(id = 111L)))
      ))))))
    }
    if (grepl("feed/live", url)) {
      mk_play <- function(idx, outs_after, end_t) {
        list(
          about = list(atBatIndex = idx, inning = 1L, halfInning = "top", endTime = end_t),
          count = list(outs = outs_after),
          result = list(event = "Groundout", rbi = 0L, homeScore = 0L, awayScore = 0L),
          matchup = list(pitcher = list(id = 543037L, fullName = "Gerrit Cole"),
                         batter = list(id = 600000L + idx, fullName = "Batter")),
          playEvents = list(list(
            isPitch = TRUE, pitchNumber = 1L, endTime = end_t,
            details = list(type = list(code = "FF"), description = "Swinging Strike", call = list(code = "S")),
            pitchData = list(startSpeed = 96.5, extension = 6.5,
                             breaks = list(spinRate = 2400),
                             coordinates = list(x0 = -2.0, z0 = 6.0))
          ))
        )
      }
      return(list(liveData = list(plays = list(allPlays = list(
        mk_play(0L, 1L, "2026-07-15T23:28:00Z"),
        mk_play(1L, 2L, "2026-07-15T23:28:30Z"),
        mk_play(2L, 3L, "2026-07-15T23:29:00Z")
      )))))
    }
    list(markets = list(list(
      ticker = "KXMLBKS-26JUL15BOSNYY-COLE-9",
      event_ticker = "KXMLBKS-26JUL15BOSNYY-COLE",
      status = "open",
      yes_sub_title = "Gerrit Cole: 9+",
      floor_strike = 9,
      yes_bid_dollars = "0.5000",
      yes_ask_dollars = "0.5400",
      yes_bid_size_fp = "6.00",
      yes_ask_size_fp = "25.00",
      volume_fp = "100.00"
    )), cursor = NULL)
  }

  sp_pr <- tibble(sp_mlbam = 543037L, dyn_k = 0.25, dyn_csw = 0.30, dyn_whiff = 0.14, mu_so = 5.5)
  bp_d  <- tibble(game_pk = 990002L, half_inning = "top", bp_pitches_3d = 80, bp_pitches_7d = 200)

  # 1) Baseline without PitchNet shadow
  l_base <- tempfile(fileext = ".parquet")
  cfg_base <- parse_cli_args(c("--mode", "live", "--tier", "T5", "--side", "no_only", "--bankroll", "10000"))
  out_base <- run_live_paper_poll_cycle(cfg_base, fit_w, sp_pr, bp_d, l_base,
                                        game_date = as.Date("2026-07-15"),
                                        http_get = mock_http, now_utc = now_ts)

  # 2) With PitchNet shadow enabled (mocked scorer)
  l_pn <- tempfile(fileext = ".parquet")
  cfg_pn <- parse_cli_args(c("--mode", "live", "--tier", "T5", "--side", "no_only", "--bankroll", "10000", "--pitchnet-shadow"))
  mock_pn <- function(live_pitches_df, max_inning = 5L) {
    tibble(
      game_pk = 990002L, pitcher_id = 543037L, half_inning = "top", inning = 1L,
      pn_n_pitches_cum = 3L, pn_csw_p_cum = 0.33, pn_whiff_p_cum = 0.16,
      pn_k_p_cum = 0.08, pn_csw_delta_inn = 0.02
    )
  }
  out_pn <- run_live_paper_poll_cycle(cfg_pn, fit_w, sp_pr, bp_d, l_pn,
                                      game_date = as.Date("2026-07-15"),
                                      http_get = mock_http, now_utc = now_ts,
                                      pitchnet_scorer = mock_pn)
  expect_equal(out_pn$status, "OK")
  expect_true("ts_chk" %in% names(out_base$orders))

  # Live sizing follows the settled start-of-day bankroll, not the initial one.
  l_dd <- tempfile(fileext = ".parquet")
  cfg_dd <- cfg_base
  cfg_dd$sod_bankroll <- 600
  out_dd <- run_live_paper_poll_cycle(cfg_dd, fit_w, sp_pr, bp_d, l_dd,
                                      game_date = as.Date("2026-07-15"),
                                      http_get = mock_http, now_utc = now_ts)
  expect_equal(out_dd$orders$sod_bankroll, 600)
  expect_lte(out_dd$orders$stake_usd, 600 * cfg_dd$cap_per_trade + 1e-6)
  expect_equal(out_pn$orders$p_model, out_base$orders$p_model, tolerance = 1e-15)
  expect_equal(out_pn$orders$mu_rem, out_base$orders$mu_rem, tolerance = 1e-15)
  expect_equal(out_pn$orders$edge, out_base$orders$edge, tolerance = 1e-15)
  expect_equal(out_pn$orders$side, out_base$orders$side)
  expect_equal(out_pn$orders$contracts, out_base$orders$contracts)
  expect_equal(out_pn$orders$stake_usd, out_base$orders$stake_usd, tolerance = 1e-15)
  expect_equal(out_pn$orders$pn_whiff_p_cum[1], 0.16, tolerance = 1e-12)
  expect_equal(out_pn$orders$pn_csw_p_cum[1], 0.33, tolerance = 1e-12)
  expect_equal(out_pn$orders$pn_k_p_cum[1], 0.08, tolerance = 1e-12)
  expect_equal(out_pn$orders$pn_csw_delta_inn[1], 0.02, tolerance = 1e-12)
  expect_equal(out_pn$orders$pn_n_pitches_cum[1], 3L)

  # 3) Scorer failure must warn and fall back to NA shadow columns without disrupting M4_Base orders
  l_err <- tempfile(fileext = ".parquet")
  fail_pn <- function(live_pitches_df, max_inning = 5L) stop("simulated python failure")
  expect_warning(
    out_err <- run_live_paper_poll_cycle(cfg_pn, fit_w, sp_pr, bp_d, l_err,
                                         game_date = as.Date("2026-07-15"),
                                         http_get = mock_http, now_utc = now_ts,
                                         pitchnet_scorer = fail_pn),
    "PitchNet shadow scoring failed"
  )
  expect_equal(out_err$status, "OK")
  expect_equal(out_err$orders$contracts, out_base$orders$contracts)
  expect_true(is.na(out_err$orders$pn_whiff_p_cum[1]))

  # 4) Unexpected schema must warn and fall back cleanly to NA shadow columns
  l_bad <- tempfile(fileext = ".parquet")
  bad_pn <- function(live_pitches_df, max_inning = 5L) tibble(game_pk = 990002L)
  expect_warning(
    out_bad <- run_live_paper_poll_cycle(cfg_pn, fit_w, sp_pr, bp_d, l_bad,
                                         game_date = as.Date("2026-07-15"),
                                         http_get = mock_http, now_utc = now_ts,
                                         pitchnet_scorer = bad_pn),
    "unexpected schema"
  )
  expect_equal(out_bad$status, "OK")
  expect_equal(out_bad$orders$contracts, out_base$orders$contracts)
  expect_true(is.na(out_bad$orders$pn_whiff_p_cum[1]))
})

test_that("resolve_sod_bankroll adds settled PnL to the initial bankroll", {
  d <- tempfile("sod_"); dir.create(d)
  expect_equal(resolve_sod_bankroll(d, 10000, "2026-07-03"), 10000)
  arrow::write_parquet(tibble(game_date = as.Date("2026-07-01") + 0:1, settled_pnl_usd = c(-1500, -500)),
                       file.path(d, "live_kprop_daily_settlement.parquet"))
  expect_equal(resolve_sod_bankroll(d, 10000, "2026-07-03"), 8000)
  # Same-day and later rows are not part of that day's starting bankroll.
  expect_equal(resolve_sod_bankroll(d, 10000, "2026-07-02"), 8500)
})

season_lake_fixture <- function() {
  lake <- tempfile("lake_")
  meta <- file.path(lake, "data/raw/mlbmeta")
  for (yr in c(2026L, 2027L)) {
    pdir <- file.path(meta, "live_pitch_timestamps", sprintf("season=%d", yr))
    dir.create(pdir, recursive = TRUE, showWarnings = FALSE)
    gpk <- yr * 10L
    arrow::write_parquet(tibble(game_pk = gpk, game_date = as.Date(sprintf("%d-04-01", yr))),
                         file.path(pdir, "part-0001.parquet"))
    arrow::write_parquet(tibble(game_pk = gpk, official_date = sprintf("%d-04-01", yr),
                                teams_home_team_id = 1L, teams_away_team_id = 2L),
                         file.path(meta, sprintf("schedule-%d.parquet", yr)))
  }
  lake
}

schedule_mock <- function(by_date) {
  function(url) {
    games <- by_date[[sub(".*date=", "", url)]]
    if (is.null(games)) return(list(dates = list()))
    list(dates = list(list(games = lapply(games, function(g) list(
      gamePk = g$pk, gameType = g$type %||% "R",
      status = list(abstractGameState = g$state, detailedState = g$detail %||% g$state),
      teams = list(home = list(team = list(id = 1L)), away = list(team = list(id = 2L)))
    )))))
  }
}

test_that("live history and schedule loaders pick up a new season without code changes", {
  lake <- season_lake_fixture()
  expect_setequal(load_live_pitches(lake)$game_pk, c(20260L, 20270L))
  expect_false("season" %in% names(load_live_pitches(lake)))
  sched <- load_live_schedule(lake)
  expect_setequal(sched$game_pk, c(20260L, 20270L))
  expect_s3_class(sched$game_date, "Date")
})

test_that("check_live_inputs stops when the daily ingest has not run", {
  sched <- tibble(game_pk = c(1L, 2L, 3L))
  pitches <- tibble(game_pk = 1L)
  today <- list(list(pk = 3L, state = "Preview"))
  yday <- function(...) list("2027-04-02" = list(...), "2027-04-03" = today)

  expect_silent(check_live_inputs("2027-04-03", sched, pitches,
                                  schedule_mock(yday(list(pk = 1L, state = "Final")))))
  expect_error(check_live_inputs("2027-04-03", sched, pitches,
                                 schedule_mock(yday(list(pk = 2L, state = "Final")))), "pitch")
  expect_warning(check_live_inputs("2027-04-03", sched, pitches,
                                   schedule_mock(yday(list(pk = 1L, state = "Final"),
                                                      list(pk = 2L, state = "Final")))), "1 of 2")
  expect_error(check_live_inputs("2027-04-03", tibble(game_pk = 1L), pitches,
                                 schedule_mock(list("2027-04-03" = today))), "schedule")
  # Opening Day: yesterday held only spring training; postponed games have no pitches.
  expect_silent(check_live_inputs("2027-04-03", sched, pitches, schedule_mock(yday(
    list(pk = 9L, state = "Final", type = "S"),
    list(pk = 8L, state = "Final", detail = "Postponed")))))
})

test_that("spring training and exhibition games are never polled", {
  mock <- schedule_mock(list("2027-03-10" = list(list(pk = 5L, state = "Live", type = "S"),
                                                 list(pk = 6L, state = "Live", type = "E"))))
  res <- run_live_paper_poll_cycle(parse_cli_args(c("--mode", "live")), fit_obj = NULL,
                                   sp_prior_df = NULL, bp_df = NULL,
                                   ledger_path = tempfile(), game_date = "2027-03-10",
                                   http_get = mock)
  expect_equal(res$status, "NO_LIVE_GAMES")
})

test_that("fee multiplier defaults to the series value and can be stressed", {
  q <- tibble(game_pk = 1L, game_date = as.Date("2026-07-01"), sp_mlbam = 10L, inning = 2L,
              strike = 5, p_model = 0.20, yes_bid = 0.50, yes_ask = 0.52, vol_20m = 0, y_out = 0L)
  cfg <- parse_cli_args(c("--tier", "T5"))
  base <- size_and_settle_paper_orders(score_and_select_orders(q, cfg), cfg)$orders
  cfg$fee_multiplier <- 1.0
  hi <- size_and_settle_paper_orders(score_and_select_orders(q, cfg), cfg)$orders
  expect_equal(base$order_fee, mlbr::kalshi_taker_fee(base$p_eff_side, 0.5, base$contracts, TRUE))
  expect_equal(hi$order_fee, mlbr::kalshi_taker_fee(hi$p_eff_side, 1.0, hi$contracts, TRUE))
  expect_lt(hi$edge, base$edge)
})

test_that("season resolution follows the dates, pools last season live, and never double-counts the seed", {
  lake <- tempfile("lake_"); ts_root <- file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps")
  dir.create(file.path(ts_root, "season=2026"), recursive = TRUE)

  # 2026 replay: unchanged from the old hardcoded behavior.
  r26 <- resolve_trader_seasons(lake, "2026-07-01", "2026-07-05")
  expect_equal(r26$ts_seasons, 2026L); expect_equal(r26$seed_season, 2025L); expect_equal(r26$ticker_yy, "26")

  # 2027 Opening Day, before any 2027 telemetry: train on 2026, seed 2025, schedule covers 2027.
  r27 <- resolve_trader_seasons(lake, "2027-03-26", pool_prior = TRUE)
  expect_equal(r27$ts_seasons, 2026L); expect_equal(r27$seed_season, 2025L)
  expect_equal(r27$sched_seasons, c(2026L, 2027L)); expect_equal(r27$ticker_yy, "27")

  # Mid-2027 with 2027 telemetry: pool both seasons, seed stays 2025.
  dir.create(file.path(ts_root, "season=2027"))
  r27b <- resolve_trader_seasons(lake, "2027-06-01", pool_prior = TRUE)
  expect_equal(r27b$ts_seasons, c(2026L, 2027L)); expect_equal(r27b$seed_season, 2025L)

  # Replay spanning a year boundary matches both ticker years.
  expect_equal(resolve_trader_seasons(lake, "2026-10-01", "2027-04-01")$ticker_yy, c("26", "27"))
  expect_equal(kalshi_ticker_year_sql(c("26", "27")), "(ticker LIKE '%-26%' OR ticker LIKE '%-27%')")

  expect_error(resolve_trader_seasons(lake, "2030-05-01"), "No live_pitch_timestamps partition")
  expect_error(load_trader_schedule(lake, 2027L), "Missing schedule file")

  # Live mode prefers the newest dated snapshot; replay keeps the static schedule file.
  mk <- function(path, date) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    arrow::write_parquet(data.frame(game_pk = 1L, official_date = date,
                                    teams_home_team_id = 1L, teams_away_team_id = 2L), path)
  }
  mk(file.path(lake, "data/raw/mlbmeta/schedule-2027.parquet"), "2027-04-01")
  expect_equal(load_trader_schedule(lake, 2027L, use_snapshots = TRUE)$game_date, as.Date("2027-04-01"))
  snaps <- file.path(lake, "data/raw/mlbmeta/schedule_snapshots/season=2027")
  mk(file.path(snaps, "snapshot_date=2027-03-01.parquet"), "2027-04-02")
  mk(file.path(snaps, "snapshot_date=2027-04-05.parquet"), "2027-05-20")
  expect_equal(load_trader_schedule(lake, 2027L, use_snapshots = TRUE)$game_date, as.Date("2027-05-20"))
  expect_equal(load_trader_schedule(lake, 2027L)$game_date, as.Date("2027-04-01"))
  expect_warning(expect_null(load_prior_season_batter_seed(lake, 2025L)), "No Statcast files")
})

test_that("--unified-v21 live poll cycle blends M4 + Pure-ONNX PitchNet v2.1 and falls back cleanly on error", {
  set.seed(74)
  n <- 220L
  tr <- tibble(
    game_date = as.Date("2026-04-01") + (seq_len(n) %% 40L),
    mu_so = runif(n, 4.0, 7.0), dyn_csw = runif(n, 0.24, 0.34),
    dyn_k = runif(n, 0.16, 0.30), dyn_whiff = runif(n, 0.08, 0.18),
    inning = sample(1:3, n, replace = TRUE),
    pitches_so_far = sample(15:60, n, replace = TRUE), bf_so_far = sample(4:15, n, replace = TRUE),
    is_tto2p = as.integer(runif(n) > 0.6), k_so_far = sample(0:4, n, replace = TRUE),
    bb_so_far = sample(0:3, n, replace = TRUE), csw_so_far = sample(4:18, n, replace = TRUE),
    whiff_so_far = sample(1:9, n, replace = TRUE), runs_allowed_so_far = sample(0:3, n, replace = TRUE),
    pitches_in_cur_inn = sample(10:22, n, replace = TRUE), runs_in_cur_inn = sample(0:2, n, replace = TRUE),
    bb_in_cur_inn = sample(0:2, n, replace = TRUE), score_diff = sample(-3:3, n, replace = TRUE),
    abs_score_diff = abs(score_diff), dv_ff = rnorm(n, 0, 0.5), dv_ff_in_game = rnorm(n, 0, 0.5),
    dspin_ff = rnorm(n, 0, 40), dext_ff = rnorm(n, 0, 0.1), drel_drift = abs(rnorm(n, 0.1, 0.05)),
    bp_pitches_3d = runif(n, 40, 140), bp_pitches_7d = runif(n, 100, 300),
    pn21_csw_post = runif(n, 0.25, 0.40), pn21_wh_post = runif(n, 0.10, 0.25),
    pn21_k_p = runif(n, 0.04, 0.12), pn21_ew_post = runif(n, 0.25, 0.42),
    pn21_ent_post = runif(n, 1.0, 1.8), c99_mu_k = runif(n, 3.5, 7.5),
    hooked_before_next = rbinom(n, 1, 0.15), rem_bf = rpois(n, 10) + 1L,
    k_rem = rnbinom(n, mu = 3, size = 4)
  )
  fit_m4  <- mlbr::fit_live_hook_survival(tr, cross_fit = FALSE)
  fit_u21 <- mlbr::fit_live_hook_survival(tr, cross_fit = FALSE, stage2_extra_terms = UNIFIED_V21_TERMS)

  now_ts <- as.numeric(as.POSIXct("2026-07-15T23:31:00Z", format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
  mock_http <- function(url) {
    if (grepl("/schedule", url)) {
      return(list(dates = list(list(games = list(list(
        gamePk = 990003L, status = list(abstractGameState = "Live", detailedState = "In Progress"),
        teams = list(home = list(team = list(id = 147L)), away = list(team = list(id = 111L)))
      ))))))
    }
    if (grepl("/feed/live", url)) {
      mk_play <- function(ab, outs_after, ts) list(
        about = list(atBatIndex = ab, inning = 1L, halfInning = "top", endTime = ts),
        matchup = list(pitcher = list(id = 543037L, fullName = "Gerrit Cole"),
                       batter = list(id = 600000L + ab), pitchHand = list(code = "R"), batSide = list(code = "R")),
        result = list(eventType = "field_out", rbi = 0L, awayScore = 0L, homeScore = 0L),
        count = list(outs = outs_after, balls = 0L, strikes = 1L),
        playEvents = list(list(
          isPitch = TRUE, pitchNumber = 1L, startTime = ts, endTime = ts,
          details = list(call = list(code = "X"), type = list(code = "FF"), isStrike = TRUE, isInPlay = TRUE),
          pitchData = list(startSpeed = 96.0, extension = 6.5,
                           coordinates = list(x0 = -1.5, z0 = 6.0, pfxX = -5.0, pfxZ = 10.0, pX = 0.1, pZ = 2.5),
                           breaks = list(spinRate = 2400, spinDirection = 210)),
          count = list(balls = 0L, strikes = 1L, outs = outs_after)
        ))
      )
      return(list(liveData = list(plays = list(allPlays = list(
        mk_play(0L, 1L, "2026-07-15T23:28:00Z"),
        mk_play(1L, 2L, "2026-07-15T23:28:30Z"),
        mk_play(2L, 3L, "2026-07-15T23:29:00Z")
      )))))
    }
    list(markets = list(list(
      ticker = "KXMLBKS-26JUL15BOSNYY-COLE-9", event_ticker = "KXMLBKS-26JUL15BOSNYY-COLE",
      status = "open", yes_sub_title = "Gerrit Cole: 9+", floor_strike = 9,
      yes_bid_dollars = "0.5000", yes_ask_dollars = "0.5400",
      yes_bid_size_fp = "6.00", yes_ask_size_fp = "25.00", volume_fp = "100.00"
    )), cursor = NULL)
  }

  sp_pr <- tibble(sp_mlbam = 543037L, dyn_k = 0.25, dyn_csw = 0.30, dyn_whiff = 0.14, mu_so = 5.5)
  bp_d  <- tibble(game_pk = 990003L, half_inning = "top", bp_pitches_3d = 80, bp_pitches_7d = 200)
  cfg_u <- parse_cli_args(c("--mode", "live", "--tier", "T5", "--side", "no_only", "--bankroll", "10000", "--unified-v21"))

  mock_v21 <- function(live_pitches_df, max_inning = 5L) {
    tibble(
      game_pk = 990003L, pitcher_id = 543037L, half_inning = "top", inning = 1L,
      pn21_n_cum = 3L, pn21_csw_cum = 0.60, pn21_csw_marginal_cum = 0.30, pn21_whiff_cum = 0.18,
      pn21_k_cum = 0.08, pn21_ewoba_cum = 0.29, pn21_ent_cum = 1.40, pn21_csw_delta_inn = 0.0
    )
  }
  l_ok <- tempfile(fileext = ".parquet")
  out_u <- run_live_paper_poll_cycle(
    cfg_u, fit_m4, sp_pr, bp_d, l_ok,
    game_date = as.Date("2026-07-15"), http_get = mock_http, now_utc = now_ts,
    fit_obj_u21 = fit_u21, pitchnet_v21_scorer = mock_v21
  )
  expect_equal(out_u$status, "OK")
  expect_true(is.finite(out_u$orders$p_u21[1]))
  expect_equal(out_u$orders$p_model[1], 0.5 * out_u$orders$p_m4[1] + 0.5 * out_u$orders$p_u21[1], tolerance = 1e-12)

  # Missing fit_obj_u21 warns and falls back cleanly to M4
  l_fb <- tempfile(fileext = ".parquet")
  expect_warning(
    out_fb <- run_live_paper_poll_cycle(
      cfg_u, fit_m4, sp_pr, bp_d, l_fb,
      game_date = as.Date("2026-07-15"), http_get = mock_http, now_utc = now_ts,
      fit_obj_u21 = NULL
    ),
    "falling back to M4"
  )
  expect_equal(out_fb$status, "OK")
  expect_true(is.na(out_fb$orders$p_u21[1]))
  expect_equal(out_fb$orders$p_model[1], out_fb$orders$p_m4[1], tolerance = 1e-12)
})

test_that("ADR-086 live guardrail enforces --slippage-c <= 2 in live mode while allowing replay stress up to 5c", {
  expect_no_error(parse_cli_args(c("--mode", "live", "--slippage-c", "2")))
  expect_error(parse_cli_args(c("--mode", "live", "--slippage-c", "3")), "ADR-086 LIVE GUARDRAIL VIOLATION")
  expect_no_error(parse_cli_args(c("--mode", "replay", "--slippage-c", "5")))
})

test_that("ADR-090 live depth guardrail defaults --max-contracts to 25 and enforces <= 50 in live mode", {
  cfg_def <- parse_cli_args(c("--mode", "live"))
  expect_equal(cfg_def$max_contracts, 25L)
  expect_no_error(parse_cli_args(c("--mode", "live", "--max-contracts", "50")))
  expect_error(parse_cli_args(c("--mode", "live", "--max-contracts", "51")), "ADR-090 LIVE DEPTH GUARDRAIL VIOLATION")
  expect_no_error(parse_cli_args(c("--mode", "replay", "--max-contracts", "100")))
})

test_that("ADR-097 --pitchnet-bat-seed parses cleanly and loads valid batter K-resistance priors", {
  cfg_off <- parse_cli_args(c("--mode", "live"))
  expect_false(cfg_off$pitchnet_bat_seed)
  cfg_on <- parse_cli_args(c("--mode", "live", "--pitchnet-bat-seed"))
  expect_true(cfg_on$pitchnet_bat_seed)

  p_traits <- file.path(mlbr::default_lake(), "data/processed/exp097_batter_traits_2024_2026.parquet")
  skip_if_not(file.exists(p_traits), "needs EXP-097 batter traits parquet")
  bs <- load_pitchnet_bat_batter_seed(mlbr::default_lake(), season = 2026L)
  expect_true(all(c("batter_id", "pa_seed", "k_seed") %in% names(bs)))
  expect_gt(nrow(bs), 400L)
  k_rate_eff <- bs$k_seed / bs$pa_seed
  expect_true(all(is.finite(k_rate_eff) & k_rate_eff >= 0.05 & k_rate_eff <= 0.55))
})

test_that("ADR-085 Shafer martingale kill-switch halts sustained negative-edge daily PnL", {
  rpt_env <- new.env(parent = globalenv())
  sys.source(file.path(if (file.exists("R/report_paper_trading.R")) "." else "..", "R/report_paper_trading.R"), envir = rpt_env)

  # 19 consecutive -90% ROI days with small stakes (drawdown stays above -25% halt, but Shafer kill_E = 1.18^19 = 23.2 >= 20)
  d_bad <- tibble(
    game_date = seq.Date(as.Date("2027-04-01"), by = "day", length.out = 19L),
    n_orders = rep(4L, 19L),
    n_settled = rep(4L, 19L),
    settled_stake = rep(50.0, 19L),
    settled_pnl_usd = rep(-45.0, 19L)
  )
  h_bad <- rpt_env$compute_paper_health(d_bad, bankroll_init = 10000.0)
  expect_lt(h_bad$shafer_e_val, 1.0)
  expect_gte(h_bad$shafer_kill_e, 20.0)
  expect_equal(h_bad$circuit_status, "HALT")

  # Healthy positive-edge streak stays OK with shafer_e_val > 1 and shafer_kill_e < 1
  d_good <- tibble(
    game_date = seq.Date(as.Date("2027-04-01"), by = "day", length.out = 15L),
    n_orders = rep(5L, 15L),
    n_settled = rep(5L, 15L),
    settled_stake = rep(200.0, 15L),
    settled_pnl_usd = rep(20.0, 15L)
  )
  h_good <- rpt_env$compute_paper_health(d_good, bankroll_init = 10000.0)
  expect_gt(h_good$shafer_e_val, 1.0)
  expect_lt(h_good$shafer_kill_e, 1.0)
  expect_equal(h_good$circuit_status, "OK")
})
