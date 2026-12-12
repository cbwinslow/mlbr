# ==============================================================================
# live_telemetry_ingest.R — MLB Stats API v1.1 Live Pitch Telemetry & UTC Clocks
# ==============================================================================
# Extracts exact pitch-level and PA-level UTC wall-clock timestamps alongside
# biomechanical fatigue/stuff features (velocity, spin rate, spin axis,
# extension, release point drift, continuous batter-faced index, TTO, CSW)
# grounded in KB literature (2210_06724 continuous fatigue vs TTO;
# openalex_kang2025_w4409349184 SHAP pitch-biomechanics fatigue features).
# ==============================================================================

#' Parse an MLB Stats API v1.1 Live Feed into Pitch-Level UTC Telemetry
#'
#' Deterministically parses the JSON object (or JSON character string) returned
#' by `https://statsapi.mlb.com/api/v1.1/game/{gamePk}/feed/live` into a
#' strictly typed, pitch-level tibble with exact UTC wall-clock timestamps,
#' biomechanical pitch telemetry, and strictly causal per-pitcher cumulative
#' game state (pitch count, continuous batter-faced index, TTO, K, BB, whiff,
#' CSW).
#'
#' @param feed_json Either a parsed R `list` (from `httr2::resp_body_json()` or
#'   `jsonlite::fromJSON(..., simplifyVector = FALSE)`) or a single JSON
#'   character string.
#' @param game_pk Optional scalar integer MLB `gamePk`. If `NULL`, extracted
#'   from `feed_json$gamePk`.
#'
#' @return A `tibble::tibble` with one row per pitch in chronological order
#'   (or a 0-row typed tibble if the game has no recorded pitches).
#' @export
parse_mlb_live_feed_pitches <- function(feed_json, game_pk = NULL) {
  if (is.character(feed_json)) {
    if (length(feed_json) != 1L || is.na(feed_json) || !nzchar(feed_json)) {
      stop("`feed_json` character input must be a single non-empty JSON string.", call. = FALSE)
    }
    if (!requireNamespace("jsonlite", quietly = TRUE)) {
      stop("Package 'jsonlite' is required to parse JSON strings.", call. = FALSE)
    }
    feed_json <- jsonlite::fromJSON(feed_json, simplifyVector = FALSE)
  }

  if (!is.list(feed_json)) {
    stop("`feed_json` must be a parsed list or JSON string.", call. = FALSE)
  }

  if (is.null(game_pk)) {
    game_pk <- feed_json$gamePk
  }
  if (is.null(game_pk) || length(game_pk) != 1L || is.na(suppressWarnings(as.integer(game_pk)))) {
    stop("`game_pk` must be a valid scalar integer (or present in `feed_json$gamePk`).", call. = FALSE)
  }
  game_pk_int <- as.integer(game_pk)

  live_data <- feed_json$liveData
  if (!is.list(live_data) || !is.list(live_data$plays) || is.null(live_data$plays$allPlays)) {
    stop(sprintf("Malformed live feed for game_pk=%d: missing `liveData$plays$allPlays`.", game_pk_int), call. = FALSE)
  }

  game_date_str <- feed_json$gameData$datetime$officialDate
  if (is.null(game_date_str) || !nzchar(as.character(game_date_str))) {
    game_date_val <- as.Date(NA_character_)
  } else {
    game_date_val <- as.Date(as.character(game_date_str))
  }

  empty_tbl <- function() {
    tibble::tibble(
      game_pk = integer(),
      game_date = as.Date(character()),
      at_bat_index = integer(),
      pitch_number = integer(),
      inning = integer(),
      half_inning = character(),
      outs_before = integer(),
      outs_after = integer(),
      pitcher_id = integer(),
      pitcher_name = character(),
      pitch_hand = character(),
      batter_id = integer(),
      bat_side = character(),
      pitch_start_ts = as.POSIXct(character(), tz = "UTC"),
      pitch_end_ts = as.POSIXct(character(), tz = "UTC"),
      pa_start_ts = as.POSIXct(character(), tz = "UTC"),
      pa_end_ts = as.POSIXct(character(), tz = "UTC"),
      pitch_type = character(),
      call_code = character(),
      is_strike = logical(),
      is_whiff = logical(),
      is_called_strike = logical(),
      is_in_play = logical(),
      balls = integer(),
      strikes = integer(),
      start_speed = double(),
      spin_rate = double(),
      spin_direction = double(),
      extension = double(),
      rel_x = double(),
      rel_z = double(),
      pfx_x = double(),
      pfx_z = double(),
      plate_x = double(),
      plate_z = double(),
      sz_top = double(),
      sz_bot = double(),
      vx0 = double(),
      vy0 = double(),
      vz0 = double(),
      ax = double(),
      ay = double(),
      az = double(),
      on_1b = integer(),
      on_2b = integer(),
      on_3b = integer(),
      is_last_pitch_of_pa = logical(),
      pa_event_type = character(),
      is_strikeout_pa = logical(),
      is_walk_pa = logical(),
      pa_rbi = integer(),
      away_score = integer(),
      home_score = integer(),
      sp_pitch_count = integer(),
      sp_bf_index = integer(),
      sp_tto = integer(),
      sp_cum_k = integer(),
      sp_cum_bb = integer(),
      sp_cum_whiff = integer(),
      sp_cum_csw = integer()
    )
  }

  plays <- live_data$plays$allPlays
  if (length(plays) == 0L) {
    return(empty_tbl())
  }

  as_int1 <- function(x) {
    if (is.null(x) || length(x) == 0L) NA_integer_ else suppressWarnings(as.integer(x[[1L]]))
  }
  as_dbl1 <- function(x) {
    if (is.null(x) || length(x) == 0L) NA_real_ else suppressWarnings(as.double(x[[1L]]))
  }
  as_chr1 <- function(x) {
    if (is.null(x) || length(x) == 0L) NA_character_ else as.character(x[[1L]])
  }
  as_lgl1 <- function(x) {
    if (is.null(x) || length(x) == 0L) NA else isTRUE(x[[1L]])
  }
  parse_utc <- function(x) {
    if (length(x) == 0L) return(as.POSIXct(character(), tz = "UTC"))
    # Strip fractional seconds cleanly for base R POSIXct portability
    clean <- sub("\\.[0-9]+Z$", "Z", x)
    as.POSIXct(clean, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
  }

  rows <- vector("list", length(plays) * 5L)
  idx <- 0L
  prev_half_key <- ""
  prev_outs_after <- 0L
  prev_on_1b <- NA_integer_
  prev_on_2b <- NA_integer_
  prev_on_3b <- NA_integer_

  for (pl in plays) {
    if (!is.list(pl)) next
    ab_idx <- as_int1(pl$about$atBatIndex)
    inning <- as_int1(pl$about$inning)
    half_inning <- tolower(as_chr1(pl$about$halfInning))
    outs_after <- as_int1(pl$count$outs)
    half_key <- paste0(inning, "_", half_inning)
    if (identical(half_key, prev_half_key)) {
      outs_before <- prev_outs_after
      on_1b_before <- prev_on_1b
      on_2b_before <- prev_on_2b
      on_3b_before <- prev_on_3b
    } else {
      outs_before <- 0L
      on_1b_before <- NA_integer_
      on_2b_before <- NA_integer_
      on_3b_before <- NA_integer_
    }
    prev_half_key <- half_key
    prev_outs_after <- if (is.na(outs_after)) 0L else outs_after
    prev_on_1b <- if (is.list(pl$matchup$postOnFirst))  as_int1(pl$matchup$postOnFirst$id)  else NA_integer_
    prev_on_2b <- if (is.list(pl$matchup$postOnSecond)) as_int1(pl$matchup$postOnSecond$id) else NA_integer_
    prev_on_3b <- if (is.list(pl$matchup$postOnThird))  as_int1(pl$matchup$postOnThird$id)  else NA_integer_

    evs <- pl$playEvents
    if (!is.list(evs) || length(evs) == 0L) next
    pitch_evs <- Filter(function(e) is.list(e) && isTRUE(e$isPitch), evs)
    if (length(pitch_evs) == 0L) next

    pitcher_id <- as_int1(pl$matchup$pitcher$id)
    pitcher_name <- as_chr1(pl$matchup$pitcher$fullName)
    pitch_hand <- as_chr1(pl$matchup$pitchHand$code)
    batter_id <- as_int1(pl$matchup$batter$id)
    bat_side <- as_chr1(pl$matchup$batSide$code)

    pa_start_str <- as_chr1(pl$about$startTime)
    pa_end_str <- as_chr1(pl$about$endTime)
    pa_event_type <- as_chr1(pl$result$eventType)
    is_k_pa <- !is.na(pa_event_type) && pa_event_type %in% c("strikeout", "strikeout_double_play")
    is_bb_pa <- !is.na(pa_event_type) && pa_event_type %in% c("walk", "intent_walk")
    pa_rbi <- as_int1(pl$result$rbi)
    away_score <- as_int1(pl$result$awayScore)
    home_score <- as_int1(pl$result$homeScore)

    n_p <- length(pitch_evs)
    for (j in seq_len(n_p)) {
      ev <- pitch_evs[[j]]
      idx <- idx + 1L
      if (idx > length(rows)) {
        length(rows) <- length(rows) * 2L
      }
      call_code <- as_chr1(ev$details$call$code)
      pd <- ev$pitchData
      br <- if (is.list(pd)) pd$breaks else NULL
      co <- if (is.list(pd)) pd$coordinates else NULL

      rows[[idx]] <- list(
        at_bat_index = ab_idx,
        pitch_number = as_int1(ev$pitchNumber),
        inning = inning,
        half_inning = half_inning,
        outs_before = outs_before,
        outs_after = outs_after,
        pitcher_id = pitcher_id,
        pitcher_name = pitcher_name,
        pitch_hand = pitch_hand,
        batter_id = batter_id,
        bat_side = bat_side,
        pitch_start_str = as_chr1(ev$startTime),
        pitch_end_str = as_chr1(ev$endTime),
        pa_start_str = pa_start_str,
        pa_end_str = pa_end_str,
        pitch_type = as_chr1(ev$details$type$code),
        call_code = call_code,
        is_strike = as_lgl1(ev$details$isStrike),
        is_whiff = !is.na(call_code) && call_code %in% c("S", "W", "T", "M"),
        is_called_strike = !is.na(call_code) && call_code == "C",
        is_in_play = as_lgl1(ev$details$isInPlay),
        balls = as_int1(ev$count$balls),
        strikes = as_int1(ev$count$strikes),
        start_speed = if (is.list(pd)) as_dbl1(pd$startSpeed) else NA_real_,
        spin_rate = if (is.list(br)) as_dbl1(br$spinRate) else NA_real_,
        spin_direction = if (is.list(br)) as_dbl1(br$spinDirection) else NA_real_,
        extension = if (is.list(pd)) as_dbl1(pd$extension) else NA_real_,
        rel_x = if (is.list(co)) as_dbl1(co$x0) else NA_real_,
        rel_z = if (is.list(co)) as_dbl1(co$z0) else NA_real_,
        pfx_x = if (is.list(co)) as_dbl1(co$pfxX) else NA_real_,
        pfx_z = if (is.list(co)) as_dbl1(co$pfxZ) else NA_real_,
        plate_x = if (is.list(co)) as_dbl1(co$pX) else NA_real_,
        plate_z = if (is.list(co)) as_dbl1(co$pZ) else NA_real_,
        sz_top = if (is.list(pd)) as_dbl1(pd$strikeZoneTop) else NA_real_,
        sz_bot = if (is.list(pd)) as_dbl1(pd$strikeZoneBottom) else NA_real_,
        vx0 = if (is.list(co)) as_dbl1(co$vX0) else NA_real_,
        vy0 = if (is.list(co)) as_dbl1(co$vY0) else NA_real_,
        vz0 = if (is.list(co)) as_dbl1(co$vZ0) else NA_real_,
        ax = if (is.list(co)) as_dbl1(co$aX) else NA_real_,
        ay = if (is.list(co)) as_dbl1(co$aY) else NA_real_,
        az = if (is.list(co)) as_dbl1(co$aZ) else NA_real_,
        on_1b = on_1b_before,
        on_2b = on_2b_before,
        on_3b = on_3b_before,
        is_last_pitch_of_pa = (j == n_p),
        pa_event_type = pa_event_type,
        is_strikeout_pa = is_k_pa,
        is_walk_pa = is_bb_pa,
        pa_rbi = pa_rbi,
        away_score = away_score,
        home_score = home_score
      )
    }
  }

  if (idx == 0L) {
    return(empty_tbl())
  }
  rows <- rows[seq_len(idx)]
  df <- as.data.frame(data.table::rbindlist(rows, use.names = TRUE, fill = TRUE))
  df$game_pk <- game_pk_int
  df$game_date <- game_date_val
  df$pitch_start_ts <- parse_utc(df$pitch_start_str)
  df$pitch_end_ts <- parse_utc(df$pitch_end_str)
  df$pa_start_ts <- parse_utc(df$pa_start_str)
  df$pa_end_ts <- parse_utc(df$pa_end_str)
  df$pitch_start_str <- NULL
  df$pitch_end_str <- NULL
  df$pa_start_str <- NULL
  df$pa_end_str <- NULL

  ord <- order(df$at_bat_index, df$pitch_number, na.last = TRUE)
  df <- df[ord, , drop = FALSE]
  rownames(df) <- NULL

  # Strictly causal per-pitcher cumulative game state (pure base R, zero NSE)
  pid <- df$pitcher_id
  if (anyNA(pid)) {
    stop(sprintf("Malformed live feed for game_pk=%d: missing pitcher_id on %d pitch(es).", game_pk_int, sum(is.na(pid))), call. = FALSE)
  }
  df$sp_pitch_count <- stats::ave(seq_len(nrow(df)), pid, FUN = seq_along)
  df$sp_bf_index <- as.integer(stats::ave(df$at_bat_index, pid, FUN = function(x) match(x, unique(x))))
  df$sp_tto <- as.integer(ceiling(df$sp_bf_index / 9L))
  df$sp_cum_k <- as.integer(stats::ave(as.integer(df$is_last_pitch_of_pa & df$is_strikeout_pa), pid, FUN = cumsum))
  df$sp_cum_bb <- as.integer(stats::ave(as.integer(df$is_last_pitch_of_pa & df$is_walk_pa), pid, FUN = cumsum))
  df$sp_cum_whiff <- as.integer(stats::ave(as.integer(df$is_whiff), pid, FUN = cumsum))
  df$sp_cum_csw <- as.integer(stats::ave(as.integer(df$is_whiff | df$is_called_strike), pid, FUN = cumsum))

  col_order <- c(
    "game_pk", "game_date", "at_bat_index", "pitch_number", "inning",
    "half_inning", "outs_before", "outs_after", "pitcher_id", "pitcher_name",
    "pitch_hand", "batter_id", "bat_side", "pitch_start_ts", "pitch_end_ts",
    "pa_start_ts", "pa_end_ts", "pitch_type", "call_code", "is_strike",
    "is_whiff", "is_called_strike", "is_in_play", "balls", "strikes",
    "start_speed", "spin_rate", "spin_direction", "extension", "rel_x",
    "rel_z", "pfx_x", "pfx_z", "plate_x", "plate_z", "sz_top", "sz_bot",
    "vx0", "vy0", "vz0", "ax", "ay", "az", "on_1b", "on_2b", "on_3b",
    "is_last_pitch_of_pa",
    "pa_event_type", "is_strikeout_pa", "is_walk_pa", "pa_rbi", "away_score",
    "home_score", "sp_pitch_count", "sp_bf_index", "sp_tto", "sp_cum_k",
    "sp_cum_bb", "sp_cum_whiff", "sp_cum_csw"
  )
  tibble::as_tibble(df[, col_order, drop = FALSE])
}


#' Ingest MLB Stats API v1.1 Live Pitch-Level UTC Telemetry into the Lake
#'
#' Fetches `https://statsapi.mlb.com/api/v1.1/game/{gamePk}/feed/live` for a
#' vector of `game_pks` using polite bounded concurrency, parses each game via
#' [parse_mlb_live_feed_pitches()], and writes resumable per-batch Parquet
#' shards under `data/raw/mlbmeta/live_pitch_timestamps/season=<season>/`.
#'
#' @param lake A `Lake` object (e.g. `mlbr::default_lake()`).
#' @param game_pks Integer vector of MLB `gamePk` identifiers to ingest.
#' @param season Scalar integer season label (default `2026L`).
#' @param out_dir Optional override output directory. Defaults to
#'   `file.path(lake$root, "raw", "mlbmeta", "live_pitch_timestamps", paste0("season=", season))`.
#' @param batch_size Number of games per parallel HTTP batch and Parquet shard
#'   (default `50L`).
#' @param max_active Maximum concurrent HTTP requests per batch (default `6L`).
#' @param timeout_sec Per-request timeout in seconds (default `25`).
#' @param max_tries Maximum retry attempts per request (default `3L`).
#' @param overwrite Logical; if `FALSE` (default), games already present in
#'   existing shards under `out_dir` are skipped.
#' @param fail_on_error Logical; if `TRUE` (default), raises an error if any
#'   requested `game_pk` fails to fetch or parse.
#' @param verbose Logical; emit batch progress messages (default `TRUE`).
#'
#' @return Invisibly returns a summary list with `out_dir`, `n_requested`,
#'   `n_skipped`, `n_fetched`, `n_pitches_written`, and `failed_game_pks`.
#' @export
mlb_live_timestamps_ingest <- function(lake,
                                       game_pks,
                                       season = 2026L,
                                       out_dir = NULL,
                                       batch_size = 50L,
                                       max_active = 6L,
                                       timeout_sec = 25,
                                       max_tries = 3L,
                                       overwrite = FALSE,
                                       fail_on_error = TRUE,
                                       verbose = TRUE) {
  if (!requireNamespace("httr2", quietly = TRUE)) {
    stop("Package 'httr2' is required for mlb_live_timestamps_ingest().", call. = FALSE)
  }
  if (!is.numeric(season) || length(season) != 1L || is.na(season)) {
    stop("`season` must be a single non-NA integer.", call. = FALSE)
  }
  season_int <- as.integer(season)

  gpk_vec <- unique(as.integer(game_pks))
  if (length(gpk_vec) == 0L || anyNA(gpk_vec)) {
    stop("`game_pks` must be a non-empty integer vector with no NAs.", call. = FALSE)
  }
  gpk_vec <- sort(gpk_vec)

  if (is.null(out_dir)) {
    out_dir <- lake_raw(
      lake, "mlbmeta", "live_pitch_timestamps",
      sprintf("season=%d", season_int)
    )
  }
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  existing_files <- list.files(out_dir, pattern = "\\.parquet$", full.names = TRUE)
  if (isTRUE(overwrite) && length(existing_files) > 0L) {
    unlink(existing_files)
    existing_files <- character()
  }

  done_gpks <- integer()
  if (length(existing_files) > 0L) {
    done_gpks <- unique(unlist(lapply(existing_files, function(f) {
      unique(arrow::read_parquet(f, col_select = "game_pk")$game_pk)
    }), use.names = FALSE))
  }

  todo_gpks <- setdiff(gpk_vec, done_gpks)
  n_skipped <- length(gpk_vec) - length(todo_gpks)

  if (length(todo_gpks) == 0L) {
    if (isTRUE(verbose)) {
      message(sprintf("[live_telemetry] All %d games already ingested in %s", length(gpk_vec), out_dir))
    }
    return(invisible(list(
      out_dir = out_dir,
      n_requested = length(gpk_vec),
      n_skipped = n_skipped,
      n_fetched = 0L,
      n_pitches_written = 0L,
      failed_game_pks = integer()
    )))
  }

  batch_size <- as.integer(batch_size)
  max_active <- as.integer(max_active)
  max_tries <- as.integer(max_tries)
  batches <- split(todo_gpks, ceiling(seq_along(todo_gpks) / batch_size))

  n_fetched <- 0L
  n_pitches <- 0L
  failed_gpks <- integer()

  # Start shard numbering after existing shards so resume never collides
  parsed_nums <- suppressWarnings(as.integer(sub("^part-([0-9]+).*$", "\\1", basename(existing_files))))
  parsed_nums <- parsed_nums[!is.na(parsed_nums)]
  shard_offset <- if (length(parsed_nums) > 0L) max(parsed_nums) else 0L

  for (b_idx in seq_along(batches)) {
    b_gpks <- batches[[b_idx]]
    reqs <- lapply(b_gpks, function(gpk) {
      httr2::request(sprintf("https://statsapi.mlb.com/api/v1.1/game/%d/feed/live", gpk)) |>
        httr2::req_timeout(timeout_sec) |>
        httr2::req_retry(max_tries = max_tries, backoff = function(i) 0.5 * (2^(i - 1L)))
    })

    resps <- httr2::req_perform_parallel(
      reqs,
      max_active = max_active,
      on_error = "continue",
      progress = FALSE
    )

    batch_tbls <- vector("list", length(b_gpks))
    for (k in seq_along(b_gpks)) {
      gpk <- b_gpks[[k]]
      r <- resps[[k]]
      if (inherits(r, "error") || !inherits(r, "httr2_response") || httr2::resp_status(r) != 200L) {
        failed_gpks <- c(failed_gpks, gpk)
        next
      }
      parsed <- tryCatch({
        j <- httr2::resp_body_json(r, simplifyVector = FALSE)
        parse_mlb_live_feed_pitches(j, game_pk = gpk)
      }, error = function(e) {
        failed_gpks <<- c(failed_gpks, gpk)
        NULL
      })
      if (!is.null(parsed)) {
        batch_tbls[[k]] <- parsed
        n_fetched <- n_fetched + 1L
      }
    }

    non_null <- Filter(Negate(is.null), batch_tbls)
    if (length(non_null) > 0L) {
      shard_df <- dplyr::bind_rows(non_null)
      if (nrow(shard_df) > 0L) {
        shard_path <- file.path(
          out_dir,
          sprintf("part-%04d-%d-%d.parquet", shard_offset + b_idx, min(b_gpks), max(b_gpks))
        )
        arrow::write_parquet(shard_df, shard_path)
        n_pitches <- n_pitches + nrow(shard_df)
      }
    }

    if (isTRUE(verbose) && (b_idx %% 5L == 0L || b_idx == length(batches))) {
      message(sprintf(
        "[live_telemetry] Batch %d/%d | fetched=%d/%d | pitches=%d | failed=%d",
        b_idx, length(batches), n_fetched, length(todo_gpks), n_pitches, length(failed_gpks)
      ))
    }
  }

  if (isTRUE(fail_on_error) && length(failed_gpks) > 0L) {
    stop(sprintf(
      "mlb_live_timestamps_ingest() failed on %d game_pks (first 10: %s).",
      length(failed_gpks), paste(utils::head(failed_gpks, 10L), collapse = ", ")
    ), call. = FALSE)
  }

  invisible(list(
    out_dir = out_dir,
    n_requested = length(gpk_vec),
    n_skipped = n_skipped,
    n_fetched = n_fetched,
    n_pitches_written = n_pitches,
    failed_game_pks = failed_gpks
  ))
}


#' Parse Starting Batting Order from an MLB Stats API v1.1 Live Feed
#'
#' Extracts the 9-slot batting orders for both teams from
#' `liveData$boxscore$teams$away$battingOrder` (`half_inning = "top"`) and
#' `liveData$boxscore$teams$home$battingOrder` (`half_inning = "bottom"`).
#' Enables exact `next3_k_prior` calculation in
#' [lineup_pocket_k_features()] starting at End of Inning 1 (before all 9
#' lineup slots have completed a plate appearance).
#'
#' @param feed_json Either a parsed R `list` or a single JSON character string
#'   from `https://statsapi.mlb.com/api/v1.1/game/{gamePk}/feed/live`.
#' @param game_pk Optional scalar integer MLB `gamePk`. If `NULL`, extracted
#'   from `feed_json$gamePk`.
#'
#' @return A `tibble::tibble` with columns `game_pk` (integer), `half_inning`
#'   (`"top"` or `"bottom"`), `slot` (integer `1..9`), and `batter_id`
#'   (integer). Returns a 0-row typed tibble if boxscore batting orders are not
#'   yet populated.
#' @export
parse_mlb_live_feed_batting_order <- function(feed_json, game_pk = NULL) {
  if (is.character(feed_json)) {
    if (length(feed_json) != 1L || is.na(feed_json) || !nzchar(feed_json)) {
      stop("`feed_json` character input must be a single non-empty JSON string.", call. = FALSE)
    }
    if (!requireNamespace("jsonlite", quietly = TRUE)) {
      stop("Package 'jsonlite' is required to parse JSON strings.", call. = FALSE)
    }
    feed_json <- jsonlite::fromJSON(feed_json, simplifyVector = FALSE)
  }
  if (!is.list(feed_json)) {
    stop("`feed_json` must be a parsed list or JSON string.", call. = FALSE)
  }
  if (is.null(game_pk)) game_pk <- feed_json$gamePk
  if (is.null(game_pk) || length(game_pk) != 1L || is.na(suppressWarnings(as.integer(game_pk)))) {
    stop("`game_pk` must be a valid scalar integer (or present in `feed_json$gamePk`).", call. = FALSE)
  }
  game_pk_int <- as.integer(game_pk)

  empty_out <- tibble::tibble(
    game_pk     = integer(),
    half_inning = character(),
    slot        = integer(),
    batter_id   = integer()
  )

  teams <- feed_json$liveData$boxscore$teams
  if (!is.list(teams)) return(empty_out)

  extract_side <- function(side_obj, half_label) {
    if (!is.list(side_obj)) return(NULL)
    bo <- side_obj$battingOrder
    if (is.null(bo) || length(bo) == 0L) return(NULL)
    ids <- suppressWarnings(as.integer(unlist(bo, use.names = FALSE)))
    ids <- ids[!is.na(ids)]
    if (length(ids) == 0L) return(NULL)
    ids <- utils::head(ids, 9L)
    tibble::tibble(
      game_pk     = rep(game_pk_int, length(ids)),
      half_inning = rep(half_label, length(ids)),
      slot        = seq_along(ids),
      batter_id   = ids
    )
  }

  parts <- Filter(Negate(is.null), list(
    extract_side(teams$away, "top"),
    extract_side(teams$home, "bottom")
  ))
  if (length(parts) == 0L) return(empty_out)
  dplyr::bind_rows(parts)
}
