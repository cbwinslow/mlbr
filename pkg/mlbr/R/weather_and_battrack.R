# ==============================================================================
# weather_and_battrack.R — Open-Meteo Ballpark Aerodynamic Physics &
#                          KB 2507_01238 Bat-Tracking Count-Intent Features
# ==============================================================================

#' Compute Moist Air Density and Outfield Wind Vector Component
#'
#' Computes physical moist air density (`air_density_kgm3`, in kg/m^3) from
#' temperature (Celsius), relative humidity (%), and surface barometric pressure
#' (hPa) using the Magnus-Tetens saturation vapor pressure formula and the
#' ideal gas law for moist air. Also projects wind speed (mph) and meteorological
#' wind-from direction (degrees clockwise from North) onto a stadium's home-to-CF
#' outfield azimuth (`azimuth_deg`) to compute `wind_out_mph` (+ = blowing out
#' toward CF, - = blowing in from CF). Fixed-roof domes are standardized to
#' indoor climate (`22.2 C`, `50% RH`, `wind_out_mph = 0`).
#'
#' @param temp_c Numeric vector of air temperature in degrees Celsius.
#' @param rh_pct Numeric vector of relative humidity in percent (0-100).
#' @param pressure_hpa Numeric vector of surface barometric pressure in hPa (mb).
#' @param wind_speed_mph Numeric vector of wind speed in mph.
#' @param wind_from_deg Numeric vector of meteorological wind direction (degrees
#'   clockwise from North *from which* the wind blows).
#' @param azimuth_deg Numeric vector of ballpark home-plate-to-center-field
#'   bearing (degrees clockwise from North).
#' @param roof_type Optional character vector of roof types (`"Fixed"`,
#'   `"Retractable"`, `"Open"`). Rows matching `"Fixed"` (case-insensitive)
#'   receive `wind_out_mph = 0` and indoor temperature/humidity defaults.
#'
#' @return A `tibble::tibble` with `temp_f`, `air_density_kgm3`, `wind_out_mph`,
#'   and `wind_cross_mph`.
#' @export
compute_air_density <- function(temp_c,
                                rh_pct,
                                pressure_hpa,
                                wind_speed_mph,
                                wind_from_deg,
                                azimuth_deg,
                                roof_type = NULL) {
  n <- length(temp_c)
  if (length(rh_pct) != n || length(pressure_hpa) != n ||
      length(wind_speed_mph) != n || length(wind_from_deg) != n ||
      length(azimuth_deg) != n) {
    stop("All numeric weather/geometry vectors must have the same length.", call. = FALSE)
  }
  tc <- as.numeric(temp_c)
  rh <- pmin(pmax(as.numeric(rh_pct), 0.0), 100.0)
  p_hpa <- as.numeric(pressure_hpa)
  w_mph <- pmax(as.numeric(wind_speed_mph), 0.0)
  w_from <- as.numeric(wind_from_deg)
  az <- as.numeric(azimuth_deg)

  is_fixed <- rep(FALSE, n)
  if (!is.null(roof_type)) {
    if (length(roof_type) != n) stop("`roof_type` must match length of `temp_c`.", call. = FALSE)
    is_fixed <- !is.na(roof_type) & grepl("fixed|dome", tolower(as.character(roof_type)))
  }

  tc_eff <- ifelse(is_fixed, 22.222, tc)
  rh_eff <- ifelse(is_fixed, 50.0, rh)
  w_eff  <- ifelse(is_fixed, 0.0, w_mph)

  # Magnus-Tetens saturation vapor pressure (hPa)
  es_hpa <- 6.1078 * exp((17.27 * tc_eff) / (tc_eff + 237.3))
  e_pa   <- (rh_eff / 100.0) * es_hpa * 100.0
  p_pa   <- p_hpa * 100.0
  pd_pa  <- pmax(p_pa - e_pa, 0.0)
  t_k    <- tc_eff + 273.15

  # Ideal gas law for moist air: R_d = 287.058, R_v = 461.495 J/(kg*K)
  rho <- (pd_pa / (287.058 * t_k)) + (e_pa / (461.495 * t_k))

  # Wind blowing TOWARD direction = (wind_from_deg + 180) mod 360
  # Component along outfield azimuth_deg = w * cos(to_deg - az_deg)
  angle_rad <- ((w_from + 180.0) - az) * pi / 180.0
  wind_out   <- ifelse(is_fixed, 0.0, w_eff * cos(angle_rad))
  wind_cross <- ifelse(is_fixed, 0.0, w_eff * sin(angle_rad))

  tibble::tibble(
    temp_f           = tc_eff * 9.0 / 5.0 + 32.0,
    air_density_kgm3 = rho,
    wind_out_mph     = wind_out,
    wind_cross_mph   = wind_cross
  )
}


#' Fetch and Cache Open-Meteo Hourly Ballpark Weather for MLB Games
#'
#' Queries the free Open-Meteo Historical Weather API (`archive-api.open-meteo.com`)
#' once per unique MLB venue over the season's date span, matches each game's
#' `first_pitch_utc` (rounded to the nearest UTC hour), computes physical moist
#' air density and outfield wind vector via [compute_air_density()], and writes
#' a single Parquet cache (`data/raw/mlbmeta/ballpark_weather-YYYY.parquet`).
#'
#' @param games_df Data frame with `game_pk`, `venue_id`, `first_pitch_utc`,
#'   `latitude`, `longitude`, `azimuth_deg`, and optionally `roof_type`.
#' @param out_path Optional Parquet file path to cache/read results.
#' @param overwrite Logical; if `FALSE` (default) and `out_path` exists, reads
#'   from cache without hitting the API.
#'
#' @return A `tibble::tibble` with one row per `game_pk` containing weather and
#'   aerodynamic physics columns (`temp_f`, `rh_pct`, `pressure_hpa`,
#'   `wind_speed_mph`, `wind_from_deg`, `air_density_kgm3`, `wind_out_mph`,
#'   `wind_cross_mph`).
#' @export
fetch_ballpark_weather <- function(games_df, out_path = NULL, overwrite = FALSE) {
  if (!is.null(out_path) && file.exists(out_path) && !isTRUE(overwrite)) {
    return(tibble::as_tibble(arrow::read_parquet(out_path)))
  }
  req_cols <- c("game_pk", "venue_id", "first_pitch_utc", "latitude", "longitude", "azimuth_deg")
  miss <- setdiff(req_cols, names(games_df))
  if (length(miss) > 0L) {
    stop(sprintf("`games_df` missing required columns: %s", paste(miss, collapse = ", ")), call. = FALSE)
  }
  if (!requireNamespace("httr2", quietly = TRUE) || !requireNamespace("jsonlite", quietly = TRUE)) {
    stop("Packages 'httr2' and 'jsonlite' are required for fetch_ballpark_weather().", call. = FALSE)
  }

  g <- as.data.frame(games_df)
  g$game_pk <- as.integer(g$game_pk)
  g$venue_id <- as.integer(g$venue_id)
  if (inherits(g$first_pitch_utc, "POSIXt")) {
    ts_utc <- as.POSIXct(g$first_pitch_utc, tz = "UTC")
  } else {
    ts_chr <- trimws(as.character(g$first_pitch_utc))
    ts_norm <- sub("([+-][0-9]{2}:?[0-9]{2}|Z)$", "", sub("T", " ", ts_chr, fixed = TRUE))
    ts_norm <- sub("\\.[0-9]+$", "", ts_norm)
    ts_utc <- as.POSIXct(ts_norm, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")
  }
  if (anyNA(ts_utc)) {
    stop("`games_df$first_pitch_utc` contains unparseable or NA timestamps.", call. = FALSE)
  }
  # Round to nearest UTC hour string "YYYY-MM-DDTHH:00"
  ts_hr <- as.POSIXct(round(as.numeric(ts_utc) / 3600) * 3600, origin = "1970-01-01", tz = "UTC")
  g$hour_key <- format(ts_hr, "%Y-%m-%dT%H:00", tz = "UTC")
  g$utc_date <- as.Date(ts_hr, tz = "UTC")
  if (!("roof_type" %in% names(g))) g$roof_type <- NA_character_

  venues <- unique(g[, c("venue_id", "latitude", "longitude"), drop = FALSE])
  venues <- venues[is.finite(venues$latitude) & is.finite(venues$longitude), , drop = FALSE]
  if (nrow(venues) == 0L) stop("No venues with finite latitude/longitude found.", call. = FALSE)

  weather_chunks <- vector("list", nrow(venues))
  for (i in seq_len(nrow(venues))) {
    vid <- venues$venue_id[i]
    sub_dates <- g$utc_date[g$venue_id == vid]
    d_min <- format(min(sub_dates) - 1L, "%Y-%m-%d")
    d_max <- format(max(sub_dates) + 1L, "%Y-%m-%d")
    url <- sprintf(
      "https://archive-api.open-meteo.com/v1/archive?latitude=%.5f&longitude=%.5f&start_date=%s&end_date=%s&hourly=temperature_2m,relative_humidity_2m,surface_pressure,wind_speed_10m,wind_direction_10m&wind_speed_unit=mph&timezone=UTC",
      venues$latitude[i], venues$longitude[i], d_min, d_max
    )
    resp <- httr2::request(url) |>
      httr2::req_retry(max_tries = 3L, backoff = ~ 2) |>
      httr2::req_timeout(30) |>
      httr2::req_perform()
    js <- jsonlite::fromJSON(httr2::resp_body_string(resp))
    if (is.null(js$hourly) || is.null(js$hourly$time)) {
      stop(sprintf("Open-Meteo returned empty hourly payload for venue_id=%d.", vid), call. = FALSE)
    }
    weather_chunks[[i]] <- data.frame(
      venue_id       = vid,
      hour_key       = as.character(js$hourly$time),
      temp_c         = as.numeric(js$hourly$temperature_2m),
      rh_pct         = as.numeric(js$hourly$relative_humidity_2m),
      pressure_hpa   = as.numeric(js$hourly$surface_pressure),
      wind_speed_mph = as.numeric(js$hourly$wind_speed_10m),
      wind_from_deg  = as.numeric(js$hourly$wind_direction_10m),
      stringsAsFactors = FALSE
    )
  }
  w_all <- dplyr::bind_rows(weather_chunks)
  joined <- dplyr::left_join(
    g[, c("game_pk", "venue_id", "hour_key", "azimuth_deg", "roof_type"), drop = FALSE],
    w_all,
    by = c("venue_id", "hour_key")
  )
  phys <- compute_air_density(
    temp_c         = joined$temp_c,
    rh_pct         = joined$rh_pct,
    pressure_hpa   = joined$pressure_hpa,
    wind_speed_mph = joined$wind_speed_mph,
    wind_from_deg  = joined$wind_from_deg,
    azimuth_deg    = joined$azimuth_deg,
    roof_type      = joined$roof_type
  )
  out <- tibble::tibble(
    game_pk          = joined$game_pk,
    venue_id         = joined$venue_id,
    hour_key         = joined$hour_key,
    temp_f           = phys$temp_f,
    rh_pct           = joined$rh_pct,
    pressure_hpa     = joined$pressure_hpa,
    wind_speed_mph   = joined$wind_speed_mph,
    wind_from_deg    = joined$wind_from_deg,
    air_density_kgm3 = phys$air_density_kgm3,
    wind_out_mph     = phys$wind_out_mph,
    wind_cross_mph   = phys$wind_cross_mph
  )
  if (!is.null(out_path)) {
    dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
    arrow::write_parquet(out, out_path)
  }
  out
}


#' Compute Strictly Causal KB 2507_01238 Bat-Tracking Count-Intent Features
#'
#' Implements the count-modulated bat-tracking intent decomposition grounded in
#' KB `2507_01238` ("Interpreting Bat Tracking Data via Batter Intent"):
#' for each `(batter, game_date)`, computes strictly causal `d < t` Empirical
#' Bayes-shrunk estimates of:
#' - `intent_bat_speed_0k`: Intended bat speed (mph) in 0-strike counts,
#' - `intent_swing_len_0k`: Intended swing length (ft) in 0-strike counts,
#' - `delta_swing_len_2k`: 2-strike swing-length modulation (`len_2k - len_0k`),
#' - `delta_bat_speed_2k`: 2-strike bat-speed modulation (`speed_2k - speed_0k`),
#' - `attack_angle_eb`: EB-shrunk mean attack angle (degrees),
#' - `blast_rate_eb`: EB-shrunk blast rate across all tracked swings.
#'
#' All cumulative sums are aggregated strictly by `(batter, game_date)` and
#' lagged by one calendar date (`d < t`), eliminating same-day and doubleheader
#' leakage.
#'
#' @param swings_df Data frame of pitch-level tracked swings containing
#'   `batter`, `game_date`, `strikes`, `bat_speed_dbl`, `swing_length_dbl`,
#'   `attack_angle_dbl`, and `is_blast`.
#' @param m_prior Prior pseudo-swing count for Empirical Bayes shrinkage toward
#'   league means (default `30.0`).
#'
#' @return A `tibble::tibble` keyed by `(batter, game_date)` with strictly
#'   causal `d < t` bat-tracking intent features.
#' @export
batter_swing_intent_features <- function(swings_df, m_prior = 30.0) {
  req_cols <- c("batter", "game_date", "strikes", "bat_speed_dbl",
                "swing_length_dbl", "attack_angle_dbl", "is_blast")
  miss <- setdiff(req_cols, names(swings_df))
  if (length(miss) > 0L) {
    stop(sprintf("`swings_df` missing required columns: %s", paste(miss, collapse = ", ")), call. = FALSE)
  }
  if (!is.numeric(m_prior) || length(m_prior) != 1L || is.na(m_prior) || m_prior <= 0) {
    stop("`m_prior` must be a single positive number.", call. = FALSE)
  }

  df <- as.data.frame(swings_df[, req_cols, drop = FALSE])
  df$batter <- as.integer(df$batter)
  df$game_date <- as.Date(df$game_date)
  df$strikes <- as.integer(df$strikes)
  if (anyNA(df$batter) || anyNA(df$game_date)) {
    stop("`swings_df` contains NA values in `batter` or `game_date`.", call. = FALSE)
  }
  df <- df[is.finite(df$bat_speed_dbl) & is.finite(df$swing_length_dbl), , drop = FALSE]
  if (nrow(df) == 0L) {
    return(tibble::tibble(
      batter = integer(), game_date = as.Date(character()),
      prior_swings = numeric(), intent_bat_speed_0k = numeric(),
      intent_swing_len_0k = numeric(), delta_swing_len_2k = numeric(),
      delta_bat_speed_2k = numeric(), attack_angle_eb = numeric(),
      blast_rate_eb = numeric()
    ))
  }

  # League prior constants (fixed physical/MLB baselines — zero test leakage)
  MU_BS_0K <- 72.0
  MU_SL_0K <- 7.30
  MU_BS_2K <- 70.2
  MU_SL_2K <- 7.05
  MU_AA    <- 10.0
  MU_BLAST <- 0.13

  df$is_0k <- as.integer(!is.na(df$strikes) & df$strikes == 0L)
  df$is_2k <- as.integer(!is.na(df$strikes) & df$strikes == 2L)
  df$has_aa <- as.integer(is.finite(df$attack_angle_dbl))
  df$aa_val <- ifelse(df$has_aa == 1L, as.numeric(df$attack_angle_dbl), 0.0)
  df$bl_val <- as.integer(!is.na(df$is_blast) & as.logical(df$is_blast))

  daily <- dplyr::summarise(
    dplyr::group_by(df, .data$batter, .data$game_date),
    n_all = as.numeric(dplyr::n()),
    n_0k  = as.numeric(sum(.data$is_0k)),
    n_2k  = as.numeric(sum(.data$is_2k)),
    s_bs0 = sum(.data$bat_speed_dbl * .data$is_0k),
    s_sl0 = sum(.data$swing_length_dbl * .data$is_0k),
    s_bs2 = sum(.data$bat_speed_dbl * .data$is_2k),
    s_sl2 = sum(.data$swing_length_dbl * .data$is_2k),
    n_aa  = as.numeric(sum(.data$has_aa)),
    s_aa  = sum(.data$aa_val),
    s_bl  = as.numeric(sum(.data$bl_val)),
    .groups = "drop"
  )
  daily <- daily[order(daily$batter, daily$game_date), , drop = FALSE]

  lag_cumsum <- function(x, g) {
    cs <- stats::ave(x, g, FUN = cumsum)
    cs - x
  }
  b <- daily$batter
  p_all <- lag_cumsum(daily$n_all, b)
  p_0k  <- lag_cumsum(daily$n_0k,  b)
  p_2k  <- lag_cumsum(daily$n_2k,  b)
  p_bs0 <- lag_cumsum(daily$s_bs0, b)
  p_sl0 <- lag_cumsum(daily$s_sl0, b)
  p_bs2 <- lag_cumsum(daily$s_bs2, b)
  p_sl2 <- lag_cumsum(daily$s_sl2, b)
  p_aa_n <- lag_cumsum(daily$n_aa, b)
  p_aa_s <- lag_cumsum(daily$s_aa, b)
  p_bl_s <- lag_cumsum(daily$s_bl, b)

  bs_0k_eb <- (p_bs0 + m_prior * MU_BS_0K) / (p_0k + m_prior)
  sl_0k_eb <- (p_sl0 + m_prior * MU_SL_0K) / (p_0k + m_prior)
  bs_2k_eb <- (p_bs2 + m_prior * MU_BS_2K) / (p_2k + m_prior)
  sl_2k_eb <- (p_sl2 + m_prior * MU_SL_2K) / (p_2k + m_prior)

  tibble::tibble(
    batter              = daily$batter,
    game_date           = daily$game_date,
    prior_swings        = p_all,
    intent_bat_speed_0k = bs_0k_eb,
    intent_swing_len_0k = sl_0k_eb,
    delta_swing_len_2k  = sl_2k_eb - sl_0k_eb,
    delta_bat_speed_2k  = bs_2k_eb - bs_0k_eb,
    attack_angle_eb     = (p_aa_s + m_prior * MU_AA) / (p_aa_n + m_prior),
    blast_rate_eb       = (p_bl_s + m_prior * MU_BLAST) / (p_all + m_prior)
  )
}
