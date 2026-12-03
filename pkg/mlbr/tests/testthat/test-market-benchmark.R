sched_row <- function(game_pk, start, away = 145L, home = 110L, status = "Final",
                      game_number = 1L, game_type = "R", resumed_from = NA_character_,
                      official_date = substr(start, 1, 10)) {
  data.frame(
    game_pk = game_pk, game_date = start, official_date = official_date,
    game_type = game_type, status_detailed_state = status, game_number = game_number,
    teams_away_team_id = away, teams_home_team_id = home, resumed_from = resumed_from
  )
}

utc <- function(x) as.POSIXct(x, tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ")

test_that("event tickers give Eastern start, teams and doubleheader game number", {
  p <- parse_kalshi_event_ticker(c(
    "KXMLBGAME-26JUL011235CWSBAL", "KXMLBKS-26AUG171340STLCING2",
    "KXMLBGAME-26APR011215ATHATL", "KXMLBGAME-26JUL142000ALNL", "KXMLBGAME-26JUL01XXXYYY"
  ))
  expect_equal(p$series, c("KXMLBGAME", "KXMLBKS", "KXMLBGAME", "KXMLBGAME", "KXMLBGAME"))
  expect_equal(p$ticker_start[1], utc("2026-07-01T16:35:00Z"))
  expect_equal(p$ticker_date[1], as.Date("2026-07-01"))
  expect_equal(p$away_code[1:3], c("CWS", "STL", "ATH"))
  expect_equal(p$home_code[1:3], c("BAL", "CIN", "ATL"))
  expect_equal(p$game_number[1:2], c(NA_integer_, 2L))
  expect_true(is.na(p$away_code[4]))
  expect_true(is.na(p$ticker_start[5]))
})

test_that("a market matches its game and the cutoff is 30 minutes before the earlier start", {
  sched <- sched_row(1L, "2026-07-01T16:40:00Z")
  m <- match_kalshi_events("KXMLBGAME-26JUL011235CWSBAL", sched)
  expect_equal(m$match_status, "matched")
  expect_equal(m$game_pk, 1L)
  expect_equal(m$first_pitch, utc("2026-07-01T16:40:00Z"))
  expect_equal(m$cutoff, utc("2026-07-01T16:05:00Z"))
  expect_equal(m$start_gap_min, 5)

  early <- match_kalshi_events("KXMLBGAME-26JUL011235CWSBAL", sched_row(1L, "2026-07-01T16:05:00Z"))
  expect_equal(early$cutoff, utc("2026-07-01T15:35:00Z"))
})

test_that("home and away order must agree", {
  sched <- sched_row(1L, "2026-07-01T16:35:00Z", away = 110L, home = 145L)
  m <- match_kalshi_events("KXMLBGAME-26JUL011235CWSBAL", sched)
  expect_equal(m$match_status, "no_scheduled_game")
  expect_true(is.na(m$game_pk))
})

test_that("a late Eastern start matches on the Eastern date, not the UTC date", {
  sched <- sched_row(7L, "2026-07-02T02:05:00Z", official_date = "2026-07-01")
  m <- match_kalshi_events("KXMLBGAME-26JUL012205CWSBAL", sched)
  expect_equal(m$game_pk, 7L)
})

test_that("doubleheaders use the game suffix, otherwise the nearest start", {
  sched <- rbind(
    sched_row(1L, "2026-07-01T16:35:00Z", game_number = 1L),
    sched_row(2L, "2026-07-01T23:05:00Z", game_number = 2L)
  )
  m <- match_kalshi_events(
    c("KXMLBGAME-26JUL011235CWSBALG2", "KXMLBGAME-26JUL011905CWSBAL"), sched
  )
  expect_equal(m$game_pk, c(2L, 2L))
  expect_equal(
    match_kalshi_events("KXMLBGAME-26JUL011235CWSBAL", sched)$game_pk, 1L
  )
})

test_that("without a suffix the originally scheduled game wins over a same-day makeup", {
  # 2026-04-05 CHC at CLE: the makeup is listed 5 minutes later and is nearer the ticker time.
  sched <- rbind(
    sched_row(9L, "2026-04-04T23:15:00Z", away = 112L, home = 114L, status = "Postponed"),
    sched_row(8L, "2026-04-05T17:10:00Z", away = 112L, home = 114L),
    sched_row(9L, "2026-04-05T17:15:00Z", away = 112L, home = 114L, game_number = 2L)
  )
  m <- match_kalshi_events(c(
    "KXMLBGAME-26APR051340CHCCLE", "KXMLBGAME-26APR041915CHCCLE", "KXMLBGAME-26APR051315CHCCLEG2"
  ), sched)
  expect_equal(m$game_pk, c(8L, 9L, 9L))
})

test_that("a postponed game keeps the original ticker time as its cutoff", {
  sched <- rbind(
    sched_row(5L, "2026-07-01T16:35:00Z", status = "Postponed"),
    sched_row(5L, "2026-07-02T17:00:00Z")
  )
  m <- match_kalshi_events("KXMLBGAME-26JUL011235CWSBAL", sched)
  expect_equal(m$game_pk, 5L)
  expect_equal(m$first_pitch, utc("2026-07-02T17:00:00Z"))
  expect_equal(m$cutoff, utc("2026-07-01T16:05:00Z"))
  expect_true(m$postponed)
})

test_that("a resumed game starts at its original first pitch", {
  sched <- rbind(
    sched_row(6L, "2026-07-01T16:35:00Z", status = "Final"),
    sched_row(6L, "2026-07-02T17:00:00Z", resumed_from = "2026-07-01T16:35:00Z")
  )
  m <- match_kalshi_events("KXMLBGAME-26JUL021300CWSBAL", sched)
  expect_equal(m$first_pitch, utc("2026-07-01T16:35:00Z"))
  expect_equal(m$cutoff, utc("2026-07-01T16:05:00Z"))
})

test_that("excluded events carry a reason", {
  sched <- rbind(
    sched_row(1L, "2026-03-05T18:05:00Z", game_type = "S"),
    sched_row(2L, "2026-07-01T16:35:00Z", status = "Cancelled")
  )
  m <- match_kalshi_events(c(
    "KXMLBGAME-26JUL142000ALNL", "KXMLBGAME-26MAR051305CWSBAL", "KXMLBGAME-26JUL011235CWSBAL"
  ), sched)
  expect_equal(m$match_status, c("not_two_clubs", "no_scheduled_game", "no_scheduled_game"))
  expect_equal(nrow(m), 3L)
})

test_that("two games equally close to the ticker time are reported as ambiguous", {
  sched <- rbind(
    sched_row(1L, "2026-07-01T16:35:00Z"),
    sched_row(2L, "2026-07-01T16:35:00Z", game_number = 2L)
  )
  m <- match_kalshi_events("KXMLBGAME-26JUL011235CWSBAL", sched)
  expect_equal(m$match_status, "ambiguous")
  expect_true(is.na(m$game_pk))
})

test_that("kalshi_taker_fee matches Kalshi published quadratic formula", {
  # Standard multiplier = 1.0, 100 contracts at 50c => 0.07 * 100 * 0.25 = $1.75
  expect_equal(kalshi_taker_fee(0.50, multiplier = 1.0, contracts = 100L), 1.75)
  # MLB series multiplier = 0.5, 100 contracts at 50c => 0.035 * 100 * 0.25 = $0.875 -> $0.88
  expect_equal(kalshi_taker_fee(0.50, multiplier = 0.5, contracts = 100L, round_up = TRUE), 0.88)
  expect_equal(kalshi_taker_fee(0.50, multiplier = 0.5, contracts = 100L, round_up = FALSE), 0.875)
  # Symmetry: P and 1 - P yield identical fees
  expect_equal(kalshi_taker_fee(c(0.20, 0.80), multiplier = 0.5, round_up = FALSE),
               c(0.0056, 0.0056))
  # Boundary and out-of-range prices
  expect_equal(kalshi_taker_fee(c(0.0, 1.0), multiplier = 0.5, round_up = TRUE), c(0.0, 0.0))
  expect_true(all(is.na(kalshi_taker_fee(c(-0.1, 1.1, NA_real_)))))
})

test_that("kalshi_maker_fee and kalshi_breakeven_prob match KXMLBGAME and KXMLBKS schedules", {
  # KXMLBGAME maker fee: 0.25 * 0.5 * 0.07 * 100 * 0.25 = $0.21875 -> $0.22
  expect_equal(kalshi_maker_fee(0.50, multiplier = 0.5, maker_ratio = 0.25, contracts = 100L, round_up = FALSE), 0.21875)
  expect_equal(kalshi_maker_fee(0.50, multiplier = 0.5, maker_ratio = 0.25, contracts = 100L, round_up = TRUE), 0.22)
  # KXMLBKS maker fee: zero (maker_ratio = 0.0)
  expect_equal(kalshi_maker_fee(c(0.25, 0.50, 0.75), multiplier = 0.5, maker_ratio = 0.0, contracts = 100L), c(0, 0, 0))
  # Breakeven probabilities at 50c (100 contracts, rounded)
  expect_equal(kalshi_breakeven_prob(0.50, role = "taker", multiplier = 0.5, contracts = 100L), 0.5088)
  expect_equal(kalshi_breakeven_prob(0.50, role = "maker", multiplier = 0.5, maker_ratio = 0.25, contracts = 100L), 0.5022)
  expect_equal(kalshi_breakeven_prob(0.50, role = "maker", multiplier = 0.5, maker_ratio = 0.0, contracts = 100L), 0.5000)
  # Taker breakeven always >= Maker breakeven >= price
  qs <- seq(0.10, 0.90, by = 0.10)
  be_t <- kalshi_breakeven_prob(qs, role = "taker", multiplier = 0.5, contracts = 100L)
  be_m <- kalshi_breakeven_prob(qs, role = "maker", multiplier = 0.5, maker_ratio = 0.25, contracts = 100L)
  expect_true(all(be_t >= be_m))
  expect_true(all(be_m >= qs))
  expect_error(kalshi_maker_fee(0.5, maker_ratio = -0.1), "non-negative")
})

test_that("score_paper_ledger validates inputs and computes exact PnL and drawdown", {
  led <- data.frame(
    game_date  = as.Date(c("2025-07-01", "2025-07-02", "2025-07-03", "2025-07-04")),
    p_model    = c(0.60, 0.60, 0.35, 0.55),
    q_baseline = c(0.50, 0.50, 0.45, 0.54),
    outcome    = c(1L,   0L,   0L,   1L),
    series     = c("KXMLBKS", "KXMLBKS", "KXMLBKS", "KXMLBGAME"),
    stringsAsFactors = FALSE
  )
  res <- score_paper_ledger(led, min_edge = 0.025, spread_cents = 2L,
                            as_haircut_cents = 0.0, contracts = 100L,
                            start_bankroll = 1000)
  expect_equal(nrow(res$summary), 2L)
  expect_equal(res$summary$n_settled, c(4L, 4L))
  # First 3 rows have 10c gross edge -> traded by both Taker & Maker; 4th row has 1c edge -> skipped
  expect_equal(res$summary$n_trades, c(3L, 3L))
  # Maker @ Mid has strictly higher net_pnl than Taker @ Ask when adverse selection = 0
  expect_gt(res$summary$net_pnl[res$summary$role == "Maker @ Mid"],
            res$summary$net_pnl[res$summary$role == "Taker @ Ask"])
  # Drawdown must be <= 0
  expect_true(all(res$summary$max_dd_pct <= 0.0))
  # Validation errors
  bad <- led; bad$outcome[1] <- 2L
  expect_error(score_paper_ledger(bad), "binary 0/1")
  expect_error(score_paper_ledger(led[, -1]), "missing required columns")
})

test_that("kalshi_k_ladder_probs produces exact monotonic survival ladders", {
  mat <- kalshi_k_ladder_probs(c(3.5, 5.5, 8.0), theta = c(20, 136.67, Inf), thresholds = 4:9)
  expect_equal(dim(mat), c(3L, 6L))
  expect_equal(colnames(mat), paste0("p_ge_", 4:9))
  # Strictly non-increasing across thresholds for every starter
  for (i in 1:3) {
    expect_true(all(diff(mat[i, ]) <= 0))
  }
  # Exact check against pnbinom and ppois
  expect_equal(unname(mat[2, "p_ge_6"]), pnbinom(5L, size = 136.67, mu = 5.5, lower.tail = FALSE))
  expect_equal(unname(mat[3, "p_ge_8"]), ppois(7L, lambda = 8.0, lower.tail = FALSE))
  # Lower dispersion (theta=20) has fatter upper tail than Poisson (theta=Inf) at same mu=5.5
  m_nb <- kalshi_k_ladder_probs(5.5, theta = 20, thresholds = 9L)
  m_po <- kalshi_k_ladder_probs(5.5, theta = Inf, thresholds = 9L)
  expect_gt(m_nb[1, 1], m_po[1, 1])
  expect_error(kalshi_k_ladder_probs(-1, theta = 50), "positive numeric")
})

test_that("kalshi_k_ladder_kelly enforces nested covariance and per-starter caps", {
  p_mod <- as.numeric(kalshi_k_ladder_probs(6.0, theta = 150, thresholds = 4:9))
  # Market underprices 5+ and 6+ K by ~8c each (positively correlated YES rungs)
  q_mkt <- p_mod
  q_mkt[2:3] <- q_mkt[2:3] - 0.08

  res_mv <- kalshi_k_ladder_kelly(p_mod, q_mkt, thresholds = 4:9, role = "maker",
                                  maker_ratio = 0.0, as_haircut_cents = 0.5,
                                  min_edge = 0.025, kelly_frac = 0.25,
                                  max_starter_frac = 0.50, mode = "joint_mv")
  res_in <- kalshi_k_ladder_kelly(p_mod, q_mkt, thresholds = 4:9, role = "maker",
                                  maker_ratio = 0.0, as_haircut_cents = 0.5,
                                  min_edge = 0.025, kelly_frac = 0.25,
                                  max_starter_frac = 0.50, mode = "indep_naive")
  res_bs <- kalshi_k_ladder_kelly(p_mod, q_mkt, thresholds = 4:9, role = "maker",
                                  maker_ratio = 0.0, as_haircut_cents = 0.5,
                                  min_edge = 0.025, kelly_frac = 0.25,
                                  max_starter_frac = 0.02, mode = "best_single")

  # Only rungs 5+ and 6+ have positive edge
  expect_equal(res_mv$side, c("NONE", "YES", "YES", "NONE", "NONE", "NONE"))
  # Positive nested correlation forces joint_mv total stake strictly below naive independent Kelly
  expect_lt(sum(res_mv$stake_frac), sum(res_in$stake_frac))
  expect_gt(sum(res_mv$stake_frac), 0.0)
  # best_single bets at most 1 rung and respects max_starter_frac
  expect_equal(sum(res_bs$stake_frac > 0), 1L)
  expect_lte(sum(res_bs$stake_frac), 0.02 + 1e-12)
  # Zero edge returns all zero stakes
  res_zero <- kalshi_k_ladder_kelly(p_mod, p_mod, thresholds = 4:9)
  expect_true(all(res_zero$stake_frac == 0.0))
  # Non-monotonic p_model rejected
  expect_error(kalshi_k_ladder_kelly(rev(p_mod), q_mkt, thresholds = 4:9), "monotonically")
})

test_that("paper_drawdown_guardrail enforces zero-lookahead, hysteresis, and hard halt", {
  # Day 1: -1100 (-11% DD -> enters THROTTLED for Day 2)
  # Day 2: +400 * 0.5 = +200 (equity 9100, DD -9% -> stays THROTTLED due to -5% recovery hysteresis)
  # Day 3: +1200 * 0.5 = +600 (equity 9700, DD -3% -> recovers to NORMAL for Day 4)
  # Day 4: -1600 * 1.0 = -1600 (equity 8100, DD -19% -> enters HALTED for Day 5)
  # Day 5: -2000 * 0.0 = 0 (equity stays 8100, HALTED)
  pnl <- c(-1100, 400, 1200, -1600, -2000)
  res <- paper_drawdown_guardrail(pnl, start_bankroll = 10000,
                                  soft_dd_pct = -10.0, hard_dd_pct = -15.0,
                                  soft_scale = 0.50, recovery_pct = -5.0)
  expect_equal(res$daily$state, c("NORMAL", "THROTTLED", "THROTTLED", "NORMAL", "HALTED"))
  expect_equal(res$daily$scale, c(1.0, 0.5, 0.5, 1.0, 0.0))
  expect_equal(res$daily$equity, c(8900, 9100, 9700, 8100, 8100))
  expect_equal(res$summary$days_throttled, 2L)
  expect_equal(res$summary$days_halted, 1L)
  expect_equal(res$summary$end_state, "HALTED")
  expect_error(paper_drawdown_guardrail(pnl, soft_dd_pct = -5, hard_dd_pct = -2), "Thresholds")
})

