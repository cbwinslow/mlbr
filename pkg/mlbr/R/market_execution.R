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
