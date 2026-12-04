# ==============================================================================
# Lab 45: Live In-Game KXMLBKS Pitch-Telemetry & Local-Projection Audit
# Companion to Study 45 (EXP-045 / SPEC-45 / ADR-043)
# ==============================================================================
library(mlbr)
library(arrow)
library(dplyr)

lake <- mlbr::default_lake()
proc_dir <- file.path(lake, "data", "processed")

# 1. Inspect Aggregate Live Execution Audit (ADR-021 compliant Gold Parquet)
exec_audit <- arrow::read_parquet(file.path(proc_dir, "kalshi_2026_live_ingame_kprop_audit.parquet"))
cat("=== EXP-045 Locked 2026 Test Execution Summary ===\n")
print(
  exec_audit |>
    filter(split == "test") |>
    select(tier, regime, n_filled, fill_rate_pct, notional_roi_pct,
           filled_roi_pct, filled_roi_lo_pct, filled_roi_hi_pct,
           filled_clv_c, adv_sel_gap_c)
)

# 2. Inspect Jorda (2005) Local-Projection Repricing Impulse Curve
lp_curve <- arrow::read_parquet(file.path(proc_dir, "kalshi_2026_live_ingame_local_projections.parquet"))
cat("\n=== EXP-045 Jorda Local-Projection Repricing Impulse ===\n")
print(lp_curve)

# 3. Demonstrate mlbr::parse_mlb_live_feed_pitches() on a minimal synthetic fixture
demo_feed <- list(
  gamePk = 824940L,
  gameData = list(datetime = list(officialDate = "2026-04-01")),
  liveData = list(plays = list(allPlays = list(list(
    about = list(atBatIndex = 0L, inning = 1L, halfInning = "top",
                 startTime = "2026-04-01T16:16:31.000Z", endTime = "2026-04-01T16:17:05.000Z"),
    count = list(outs = 1L),
    matchup = list(pitcher = list(id = 519242L, fullName = "Chris Sale"),
                   pitchHand = list(code = "L"), batter = list(id = 805779L), batSide = list(code = "R")),
    result = list(eventType = "strikeout", rbi = 0L, awayScore = 0L, homeScore = 0L),
    playEvents = list(list(
      isPitch = TRUE, pitchNumber = 1L,
      startTime = "2026-04-01T16:16:33.000Z", endTime = "2026-04-01T16:16:37.000Z",
      details = list(call = list(code = "S"), type = list(code = "FF"), isStrike = TRUE, isInPlay = FALSE),
      count = list(balls = 0L, strikes = 3L),
      pitchData = list(startSpeed = 95.4, extension = 6.62,
                       breaks = list(spinRate = 2350, spinDirection = 120),
                       coordinates = list(x0 = 2.7, z0 = 5.1, pfxX = 7.2, pfxZ = 9.5, pX = -0.4, pZ = 3.2))
    ))
  ))))
)
cat("\n=== Parsed Live Pitch Telemetry Fixture ===\n")
print(mlbr::parse_mlb_live_feed_pitches(demo_feed) |>
        select(game_pk, inning, pitcher_name, pitch_start_ts, start_speed, spin_rate, extension, sp_pitch_count, sp_cum_k))
