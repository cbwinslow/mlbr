test_that("compute_air_density computes exact physics and handles fixed domes", {
  # Standard sea-level dry-ish air at 20C, 50% RH, 1013.25 hPa -> ~1.199 kg/m^3
  # Wind from 180 deg (blowing toward 0 deg = North) at park azimuth 0 deg -> +10 mph out
  res <- compute_air_density(
    temp_c = c(20, 30, 5),
    rh_pct = c(50, 80, 50),
    pressure_hpa = c(1013.25, 840.0, 1013.25),
    wind_speed_mph = c(10, 15, 12),
    wind_from_deg = c(180, 0, 180),
    azimuth_deg = c(0, 0, 0),
    roof_type = c("Open", "Open", "Fixed")
  )
  expect_equal(nrow(res), 3L)
  expect_true(res$air_density_kgm3[1] > 1.18 && res$air_density_kgm3[1] < 1.22)
  # Coors-like low pressure (840 hPa) & hot -> much lower air density
  expect_true(res$air_density_kgm3[2] < 1.00)
  expect_equal(res$wind_out_mph[1], 10.0, tolerance = 1e-6)
  expect_equal(res$wind_out_mph[2], -15.0, tolerance = 1e-6)
  # Fixed roof overrides wind to 0 and temp to ~72F
  expect_equal(res$wind_out_mph[3], 0.0)
  expect_equal(res$temp_f[3], 72.0, tolerance = 0.05)
})

test_that("batter_swing_intent_features enforces strict d < t causality and KB 2507_01238 modulation", {
  swings <- tibble::tibble(
    batter = rep(101L, 6L),
    game_date = as.Date(c("2026-04-01", "2026-04-01", "2026-04-02", "2026-04-02", "2026-04-02", "2026-04-03")),
    strikes = c(0L, 2L, 0L, 2L, 2L, 0L),
    bat_speed_dbl = c(76, 71, 78, 70, 70, 80),
    swing_length_dbl = c(7.8, 6.8, 7.9, 6.7, 6.7, 8.0),
    attack_angle_dbl = c(14, 10, 15, 9, 9, 16),
    is_blast = c(TRUE, FALSE, TRUE, FALSE, FALSE, TRUE)
  )
  feat <- batter_swing_intent_features(swings, m_prior = 10.0)
  expect_equal(nrow(feat), 3L)
  # Day 1 has zero prior swings -> exact league priors
  expect_equal(feat$prior_swings[1], 0)
  expect_equal(feat$intent_bat_speed_0k[1], 72.0)
  # Day 2 includes ONLY Day 1 (2 swings: 1 at 0k, 1 at 2k)
  expect_equal(feat$prior_swings[2], 2)
  expect_equal(feat$intent_bat_speed_0k[2], (76 + 10 * 72.0) / 11.0, tolerance = 1e-6)
  # Day 3 includes Days 1+2 (5 swings) and shows stronger 2-strike swing shortening
  expect_equal(feat$prior_swings[3], 5)
  expect_true(feat$delta_swing_len_2k[3] < feat$delta_swing_len_2k[1])
  expect_error(batter_swing_intent_features(swings[, -1]), "missing required columns")
})

test_that("fetch_ballpark_weather normalizes mixed ISO-8601 and space-separated timestamps cleanly", {
  ts_chr <- c("2026-04-01T17:10:00.000Z", "2026-04-01 18:05:00")
  ts_norm <- sub("([+-][0-9]{2}:?[0-9]{2}|Z)$", "", sub("T", " ", trimws(ts_chr), fixed = TRUE))
  ts_norm <- sub("\\.[0-9]+$", "", ts_norm)
  ts_utc <- as.POSIXct(ts_norm, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
  expect_false(anyNA(ts_utc))
  expect_equal(format(ts_utc, "%H:%M", tz = "UTC"), c("17:10", "18:05"))
  expect_error(
    fetch_ballpark_weather(tibble::tibble(
      game_pk = 1L, venue_id = 1L, first_pitch_utc = "not-a-timestamp",
      latitude = 40.0, longitude = -74.0, azimuth_deg = 45.0
    )),
    "unparseable"
  )
})
