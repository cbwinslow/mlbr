#' Compute Strictly Non-Crossing Kalshi Passive Limit Prices
#'
#' Maps opening YES bid/ask quotes (in dollars on `[0.01, 0.99]`) and order
#' directions (`"YES"` or `"NO"`) onto Kalshi's 1-cent integer tick grid for
#' four standardized execution tiers: `L1_Maker_Bid`, `L2_Maker_Mid`,
#' `L3_Maker_Improve1c` (all strictly passive / non-crossing), and
#' `L4_Taker_Ask` (immediate crossing benchmark). Also returns the resting
#' YES-equivalent price thresholds (`s1_yes_c`..`s3_yes_c`) for symmetric
#' 1-minute candle tape fill matching.
#'
#' @param bid Numeric vector of YES bid prices in dollars (`[0.01, 0.99]`).
#' @param ask Numeric vector of YES ask prices in dollars (`[0.01, 0.99]`).
#' @param side Character vector of order sides (`"YES"` or `"NO"`).
#'
#' @return A `data.frame` with integer-cent limit prices (`l1_c`, `l2_c`,
#'   `l3_c`, `l4_c`), dollar limit prices (`l1`, `l2`, `l3`, `l4`), and
#'   resting YES-equivalent integer-cent thresholds (`s1_yes_c`, `s2_yes_c`,
#'   `s3_yes_c`).
#' @export
kalshi_passive_limits <- function(bid, ask, side) {
  n <- length(bid)
  if (length(ask) != n || length(side) != n) {
    stop("`bid`, `ask`, and `side` must have equal length.", call. = FALSE)
  }
  if (n == 0L) {
    return(data.frame(
      l1_c = integer(0), l2_c = integer(0), l3_c = integer(0), l4_c = integer(0),
      l1 = numeric(0), l2 = numeric(0), l3 = numeric(0), l4 = numeric(0),
      s1_yes_c = integer(0), s2_yes_c = integer(0), s3_yes_c = integer(0)
    ))
  }
  if (any(!is.finite(bid) | !is.finite(ask))) {
    stop("`bid` and `ask` must be finite numeric values.", call. = FALSE)
  }
  if (any(bid < 0.01 - 1e-9 | ask > 0.99 + 1e-9 | ask < bid - 1e-9)) {
    stop("`bid` and `ask` must satisfy 0.01 <= bid <= ask <= 0.99.", call. = FALSE)
  }
  side <- toupper(as.character(side))
  if (any(!side %in% c("YES", "NO"))) {
    stop("`side` must contain only 'YES' or 'NO'.", call. = FALSE)
  }

  q_mid <- 0.5 * (bid + ask)
  bid_c <- pmin(pmax(as.integer(round(bid   * 100.0)), 1L), 99L)
  ask_c <- pmin(pmax(as.integer(round(ask   * 100.0)), 1L), 99L)
  mid_c <- pmin(pmax(as.integer(round(q_mid * 100.0)), 1L), 99L)

  is_yes <- side == "YES"
  l1_c <- ifelse(is_yes, bid_c, 100L - ask_c)
  l2_c <- ifelse(
    is_yes,
    pmax(bid_c, pmin(mid_c, ask_c - 1L)),
    pmax(100L - ask_c, pmin(100L - mid_c, (100L - bid_c) - 1L))
  )
  l3_c <- ifelse(
    is_yes,
    pmax(bid_c, pmin(mid_c + 1L, ask_c - 1L)),
    pmax(100L - ask_c, pmin((100L - mid_c) + 1L, (100L - bid_c) - 1L))
  )
  l4_c <- ifelse(is_yes, ask_c, 100L - bid_c)

  s1_yes_c <- ifelse(is_yes, l1_c, 100L - l1_c)
  s2_yes_c <- ifelse(is_yes, l2_c, 100L - l2_c)
  s3_yes_c <- ifelse(is_yes, l3_c, 100L - l3_c)

  data.frame(
    l1_c = as.integer(l1_c), l2_c = as.integer(l2_c),
    l3_c = as.integer(l3_c), l4_c = as.integer(l4_c),
    l1 = l1_c / 100.0, l2 = l2_c / 100.0, l3 = l3_c / 100.0, l4 = l4_c / 100.0,
    s1_yes_c = as.integer(s1_yes_c), s2_yes_c = as.integer(s2_yes_c),
    s3_yes_c = as.integer(s3_yes_c)
  )
}

#' Summarize Kalshi Execution CLV, Adverse Selection & Date-Bootstrapped Net ROI
#'
#' Computes aggregate fill rate, filled vs. unfilled Closing Line Value (CLV),
#' midpoint adverse-selection gap, notional vs. filled-only Net ROI with
#' game-date cluster-bootstrap 95% confidence intervals, and expected value per
#' posted order (`ev_per_order_c`). Produces strictly aggregate statistics
#' compliant with `ADR-021`.
#'
#' @param side Character vector (`"YES"` or `"NO"`).
#' @param limit_price Numeric vector of execution/limit prices in dollars
#'   (in side-contract terms, i.e., `L_yes` for YES and `L_no` for NO).
#' @param q_entry Numeric vector of opening YES midpoint prices in dollars.
#' @param q_close Numeric vector of closing YES midpoint prices in dollars.
#' @param settle_val Numeric vector of YES settlement values in `[0, 1]`.
#' @param game_date Date/character vector of game dates for cluster bootstrap.
#' @param filled Logical or integer (0/1) vector indicating whether each order
#'   filled.
#' @param is_taker Logical scalar; if `TRUE`, uses [kalshi_taker_fee()], else
#'   [kalshi_maker_fee()].
#' @param contracts Integer number of contracts per order (default `1L`).
#' @param n_boot Integer number of date-cluster bootstrap draws (default `1500L`).
#' @param seed Integer RNG seed for reproducible bootstrap CIs.
#'
#' @return A one-row `data.frame` of aggregate execution metrics.
#' @export
kalshi_clv_summary <- function(side, limit_price, q_entry, q_close, settle_val,
                               game_date, filled, is_taker = FALSE,
                               contracts = 1L, n_boot = 1500L, seed = 202643L) {
  n <- length(side)
  if (n == 0L) stop("Input vectors must be non-empty.", call. = FALSE)
  lens <- c(length(limit_price), length(q_entry), length(q_close),
            length(settle_val), length(game_date), length(filled))
  if (any(lens != n)) stop("All input vectors must have equal length.", call. = FALSE)

  side <- toupper(as.character(side))
  if (any(!side %in% c("YES", "NO"))) {
    stop("`side` must contain only 'YES' or 'NO'.", call. = FALSE)
  }
  if (anyNA(game_date)) stop("`game_date` must not contain NA.", call. = FALSE)
  if (any(!is.finite(limit_price) | !is.finite(q_entry) | !is.finite(q_close) | !is.finite(settle_val))) {
    stop("`limit_price`, `q_entry`, `q_close`, and `settle_val` must be finite.", call. = FALSE)
  }
  game_date <- as.character(game_date)
  is_yes <- side == "YES"
  is_f   <- as.logical(filled)
  if (any(is.na(is_f))) stop("`filled` must not contain NA.", call. = FALSE)

  fee <- if (isTRUE(is_taker)) {
    kalshi_taker_fee(limit_price, contracts = contracts, round_up = TRUE) / contracts
  } else {
    kalshi_maker_fee(limit_price, contracts = contracts, round_up = TRUE) / contracts
  }
  cost       <- limit_price + fee
  pay        <- ifelse(is_yes, settle_val, 1.0 - settle_val)
  pnl        <- pay - cost
  clv_exec_c <- 100.0 * ifelse(is_yes, q_close - limit_price, (1.0 - q_close) - limit_price)
  clv_mid_c  <- 100.0 * ifelse(is_yes, q_close - q_entry, q_entry - q_close)

  boot_mean <- function(d, v) {
    if (length(v) == 0L) return(c(est = NA_real_, lo = NA_real_, hi = NA_real_))
    dc <- as.character(d)
    s_by <- as.numeric(rowsum(v, dc, reorder = FALSE))
    n_by <- as.numeric(rowsum(rep(1.0, length(v)), dc, reorder = FALSE))
    nd <- length(s_by)
    if (nd < 5L) return(c(est = sum(s_by) / sum(n_by), lo = NA_real_, hi = NA_real_))
    set.seed(seed)
    idx <- matrix(sample.int(nd, nd * n_boot, replace = TRUE), nrow = nd, ncol = n_boot)
    boots <- colSums(matrix(s_by[idx], nrow = nd)) / colSums(matrix(n_by[idx], nrow = nd))
    qs <- stats::quantile(boots, c(0.025, 0.975), names = FALSE, na.rm = TRUE)
    c(est = sum(s_by) / sum(n_by), lo = qs[1L], hi = qs[2L])
  }

  boot_roi <- function(d, p_vec, c_vec) {
    if (length(p_vec) == 0L || sum(c_vec) <= 0) return(c(roi = NA_real_, lo = NA_real_, hi = NA_real_))
    dc <- as.character(d)
    p_by <- as.numeric(rowsum(p_vec, dc, reorder = FALSE))
    c_by <- as.numeric(rowsum(c_vec, dc, reorder = FALSE))
    nd <- length(p_by)
    if (nd < 5L) return(c(roi = sum(p_by) / sum(c_by), lo = NA_real_, hi = NA_real_))
    set.seed(seed)
    idx <- matrix(sample.int(nd, nd * n_boot, replace = TRUE), nrow = nd, ncol = n_boot)
    boots <- colSums(matrix(p_by[idx], nrow = nd)) / colSums(matrix(c_by[idx], nrow = nd))
    qs <- stats::quantile(boots, c(0.025, 0.975), names = FALSE, na.rm = TRUE)
    c(roi = sum(p_by) / sum(c_by), lo = qs[1L], hi = qs[2L])
  }

  ci_clv_all  <- boot_mean(game_date, clv_exec_c)
  ci_clv_fill <- boot_mean(game_date[is_f], clv_exec_c[is_f])
  ci_clv_unfl <- boot_mean(game_date[!is_f], clv_exec_c[!is_f])
  ci_roi_all  <- boot_roi(game_date, pnl, cost)
  ci_roi_fill <- boot_roi(game_date[is_f], pnl[is_f], cost[is_f])

  mid_fill <- if (any(is_f))  mean(clv_mid_c[is_f], na.rm = TRUE)  else NA_real_
  mid_unfl <- if (any(!is_f)) mean(clv_mid_c[!is_f], na.rm = TRUE) else NA_real_

  data.frame(
    n_orders            = as.integer(n),
    n_filled            = as.integer(sum(is_f)),
    fill_rate_pct       = 100.0 * sum(is_f) / n,
    clv_notional_c      = unname(ci_clv_all["est"]),
    clv_filled_c        = unname(ci_clv_fill["est"]),
    clv_filled_lo_c     = unname(ci_clv_fill["lo"]),
    clv_filled_hi_c     = unname(ci_clv_fill["hi"]),
    clv_unfilled_c      = unname(ci_clv_unfl["est"]),
    as_gap_mid_c        = mid_fill - mid_unfl,
    roi_notional_pct    = 100.0 * unname(ci_roi_all["roi"]),
    roi_notional_lo_pct = 100.0 * unname(ci_roi_all["lo"]),
    roi_notional_hi_pct = 100.0 * unname(ci_roi_all["hi"]),
    roi_filled_pct      = 100.0 * unname(ci_roi_fill["roi"]),
    roi_filled_lo_pct   = 100.0 * unname(ci_roi_fill["lo"]),
    roi_filled_hi_pct   = 100.0 * unname(ci_roi_fill["hi"]),
    ev_per_order_c      = 100.0 * mean(as.numeric(is_f) * pnl, na.rm = TRUE)
  )
}

#' Enforce Point-in-Time Feature Causality for Pre-Game MLB Horizons
#'
#' Fail-fast guardrail preventing post-horizon game-day features (confirmed
#' starting lineups, starting catchers, home-plate umpires, or post-game
#' outcomes) from leaking into pre-game scoring frames. Encodes MLB's
#' announcement schedule:
#' - `horizon_hours > 3.5`: forbids confirmed lineup & catcher columns
#'   (`opp_lineup_k`, `lineup_woba_diff`, `lineup_k_home`, `lineup_k_away`,
#'   `cat_csaa_1k`, `cat_mlbam`).
#' - `horizon_hours > 2.0`: forbids home-plate umpire columns
#'   (`ump_k_eb`, `hp_ump_id`, `umpire_id`).
#' - `horizon_hours >= 0`: always forbids realized post-game outcome columns
#'   (`sp_actual_so`, `actual_so`, `sp_bf`, `home_win`, `result`, `settle_val`).
#'
#' @param feature_names Character vector of feature column names (or a
#'   `data.frame` whose `names()` will be checked).
#' @param horizon_hours Numeric scalar hours before scheduled first pitch
#'   (e.g., `12` for morning open, `3` for post-lineup, `0.5` for `t0 - 30m`).
#'
#' @return Invisibly returns `TRUE` if compliant; raises an informative error
#'   listing every violating column otherwise.
#' @export
assert_pit_causal <- function(feature_names, horizon_hours) {
  if (is.data.frame(feature_names)) feature_names <- names(feature_names)
  if (!is.character(feature_names)) {
    stop("`feature_names` must be a character vector or data.frame.", call. = FALSE)
  }
  if (!is.numeric(horizon_hours) || length(horizon_hours) != 1L || !is.finite(horizon_hours)) {
    stop("`horizon_hours` must be a single finite numeric value.", call. = FALSE)
  }

  forbidden <- character(0)
  if (horizon_hours >= 0) {
    forbidden <- c(forbidden, "sp_actual_so", "actual_so", "sp_bf",
                   "home_win", "result", "settle_val")
  }
  if (horizon_hours > 2.0) {
    forbidden <- c(forbidden, "ump_k_eb", "hp_ump_id", "umpire_id")
  }
  if (horizon_hours > 3.5) {
    forbidden <- c(forbidden, "opp_lineup_k", "lineup_woba_diff",
                   "lineup_k_home", "lineup_k_away", "cat_csaa_1k", "cat_mlbam")
  }

  leaks <- intersect(feature_names, forbidden)
  if (length(leaks) > 0L) {
    stop(sprintf(
      "Point-in-time causality violation at horizon t0 - %.1fh: forbidden post-horizon column(s) present: %s",
      horizon_hours, paste(leaks, collapse = ", ")
    ), call. = FALSE)
  }
  invisible(TRUE)
}

#' Build Unified 3-Tier Pitcher Name -> MLBAM ID Crosswalk
#'
#' Resolves normalized ASCII alphanumeric player name keys to `sp_mlbam`
#' using a prioritized 3-tier waterfall over the lake's DuckDB views:
#' (1) FanGraphs pitching (`Season >= min_season`), (2) Chadwick register,
#' and (3) Statcast (`game_year >= min_season`). Eliminates duplicated
#' crosswalk SQL across Tier-5 prop-market scripts.
#'
#' @param con Active DuckDB `DBIConnection` from [lake_duckdb()].
#' @param min_season Integer minimum season for FanGraphs/Statcast priority
#'   (default `2018L`).
#'
#' @return A `data.frame` with unique `name_key` and integer `sp_mlbam`.
#' @export
pitcher_name_crosswalk <- function(con, min_season = 2018L) {
  if (!DBI::dbIsValid(con)) stop("`con` must be a valid DBI connection.", call. = FALSE)
  min_season <- suppressWarnings(as.integer(min_season))
  if (length(min_season) != 1L || is.na(min_season)) stop("`min_season` must be a single non-NA integer.", call. = FALSE)
  norm_k <- function(x) {
    x <- iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")
    gsub("[^a-z0-9]", "", tolower(x))
  }

  fg <- DBI::dbGetQuery(con, sprintf(
    "SELECT CAST(xMLBAMID AS INTEGER) AS sp_mlbam, PlayerName AS full_name,
            MAX(CAST(Season AS INTEGER)) AS max_yr
     FROM v_fangraphs_pitch
     WHERE xMLBAMID IS NOT NULL AND CAST(Season AS INTEGER) >= %d
     GROUP BY 1, 2", min_season
  ))
  fg$name_key <- norm_k(fg$full_name)
  fg <- fg[order(fg$name_key, -fg$max_yr), , drop = FALSE]
  fg <- fg[!duplicated(fg$name_key), c("name_key", "sp_mlbam"), drop = FALSE]
  fg$prio <- 1L

  cw <- DBI::dbGetQuery(con, sprintf(
    "SELECT CAST(key_mlbam AS INTEGER) AS sp_mlbam,
            TRIM(name_first || ' ' || name_last) AS full_name,
            COALESCE(mlb_played_last, 0) AS max_yr
     FROM v_chadwick_register
     WHERE key_mlbam IS NOT NULL AND (mlb_played_last >= %d OR mlb_played_last IS NULL)",
    min_season
  ))
  cw$name_key <- norm_k(cw$full_name)
  cw <- cw[order(cw$name_key, -cw$max_yr), , drop = FALSE]
  cw <- cw[!duplicated(cw$name_key), c("name_key", "sp_mlbam"), drop = FALSE]
  cw$prio <- 2L

  sc <- DBI::dbGetQuery(con, sprintf(
    "SELECT DISTINCT CAST(pitcher AS INTEGER) AS sp_mlbam, player_name
     FROM v_statcast
     WHERE game_year >= %d AND pitcher IS NOT NULL AND player_name IS NOT NULL",
    min_season
  ))
  sc$full_name <- ifelse(
    grepl(",", sc$player_name),
    paste(trimws(sub("^[^,]+,", "", sc$player_name)), trimws(sub(",.*$", "", sc$player_name))),
    sc$player_name
  )
  sc$name_key <- norm_k(sc$full_name)
  sc <- sc[!duplicated(sc$name_key), c("name_key", "sp_mlbam"), drop = FALSE]
  sc$prio <- 3L

  lut <- rbind(fg, cw, sc)
  lut <- lut[order(lut$name_key, lut$prio), , drop = FALSE]
  lut <- lut[!duplicated(lut$name_key), c("name_key", "sp_mlbam"), drop = FALSE]
  rownames(lut) <- NULL
  lut
}

#' Extract Multi-Horizon Kalshi 1-Minute Candle Snapshots via DuckDB
#'
#' Performs a single-pass DuckDB scan over a bronze Kalshi 1-minute candle
#' directory (`series=KXMLB*`), normalizing both `*_dollars` and fallback
#' dollar columns, and returns the last valid `(ts, bid, ask)` snapshot in
#' `[t0 - h*3600 - window_sec, t0 - h*3600]` for each requested pre-game
#' horizon `h` (in hours).
#'
#' @param con Active DuckDB `DBIConnection`.
#' @param candle_dir Path to the partitioned candle directory containing
#'   `*.parquet` files.
#' @param gate_df A `data.frame` containing `ticker` (character) and `t0_ep`
#'   (numeric UTC epoch seconds of scheduled first pitch).
#' @param horizons_hours Named numeric vector of pre-game horizons in hours
#'   (e.g., `c("12h" = 12, "05h" = 0.5)`).
#' @param window_sec Numeric lookback width in seconds for each horizon
#'   snapshot window (default `1800`, i.e., 30 minutes).
#'
#' @return A `data.frame` keyed by `ticker` with `ts_<name>`, `bid_<name>`,
#'   and `ask_<name>` columns for each entry in `horizons_hours`.
#' @export
kalshi_candle_snapshot <- function(con, candle_dir, gate_df, horizons_hours,
                                   window_sec = 1800) {
  if (!DBI::dbIsValid(con)) stop("`con` must be a valid DBI connection.", call. = FALSE)
  if (!dir.exists(candle_dir)) stop(sprintf("Candle directory not found: %s", candle_dir), call. = FALSE)
  if (!all(c("ticker", "t0_ep") %in% names(gate_df))) {
    stop("`gate_df` must contain columns `ticker` and `t0_ep`.", call. = FALSE)
  }
  if (length(horizons_hours) == 0L || is.null(names(horizons_hours)) ||
      any(!nzchar(names(horizons_hours))) || any(!is.finite(horizons_hours) | horizons_hours < 0)) {
    stop("`horizons_hours` must be a non-empty named non-negative numeric vector.", call. = FALSE)
  }
  if (!all(grepl("^[A-Za-z0-9_]+$", names(horizons_hours))) || anyDuplicated(names(horizons_hours)) > 0L) {
    stop("`names(horizons_hours)` must be unique SQL-safe alphanumeric/underscore identifiers.", call. = FALSE)
  }
  candle_dir_sql <- gsub("'", "''", candle_dir, fixed = TRUE)
  if (!is.numeric(window_sec) || length(window_sec) != 1L || !is.finite(window_sec) || window_sec <= 0) {
    stop("`window_sec` must be a positive finite scalar.", call. = FALSE)
  }

  reg_df <- data.frame(
    ticker = as.character(gate_df$ticker),
    t0_ep  = as.numeric(gate_df$t0_ep),
    stringsAsFactors = FALSE
  )
  duckdb::duckdb_register(con, "_mlbr_candle_gate", reg_df, overwrite = TRUE)
  on.exit(try(duckdb::duckdb_unregister(con, "_mlbr_candle_gate"), silent = TRUE), add = TRUE)

  max_back <- max(horizons_hours) * 3600.0 + window_sec
  min_back <- min(horizons_hours) * 3600.0

  aggs <- vapply(names(horizons_hours), function(nm) {
    h_sec <- horizons_hours[[nm]] * 3600.0
    lo_s  <- h_sec + window_sec
    hi_s  <- h_sec
    sprintf(
      paste0(
        "MAX(ts) FILTER (WHERE ts BETWEEN t0_ep - %.0f AND t0_ep - %.0f AND b IS NOT NULL AND a IS NOT NULL) AS ts_%s,\n",
        "    arg_max(b, ts) FILTER (WHERE ts BETWEEN t0_ep - %.0f AND t0_ep - %.0f AND b IS NOT NULL AND a IS NOT NULL) AS bid_%s,\n",
        "    arg_max(a, ts) FILTER (WHERE ts BETWEEN t0_ep - %.0f AND t0_ep - %.0f AND b IS NOT NULL AND a IS NOT NULL) AS ask_%s"
      ),
      lo_s, hi_s, nm, lo_s, hi_s, nm, lo_s, hi_s, nm
    )
  }, character(1))

  sql <- sprintf("
    WITH raw_c AS (
      SELECT c.ticker,
             CAST(c.ts AS BIGINT) AS ts,
             TRY_CAST(coalesce(nullif(c.yes_bid_close_dollars, ''), c.yes_bid_close) AS DOUBLE) AS b,
             TRY_CAST(coalesce(nullif(c.yes_ask_close_dollars, ''), c.yes_ask_close) AS DOUBLE) AS a,
             g.t0_ep
      FROM read_parquet('%s/*.parquet') c
      JOIN _mlbr_candle_gate g ON c.ticker = g.ticker
      WHERE CAST(c.ts AS BIGINT) BETWEEN g.t0_ep - %.0f AND g.t0_ep - %.0f
    )
    SELECT ticker,
      %s
    FROM raw_c
    GROUP BY ticker
  ", candle_dir_sql, max_back, min_back, paste(aggs, collapse = ",\n      "))

  DBI::dbGetQuery(con, sql)
}
