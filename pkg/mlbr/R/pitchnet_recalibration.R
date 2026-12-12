# ==============================================================================
# mlbr: Strictly Causal Online Logit-Intercept Recalibration (ADR-056)
# ==============================================================================
# Codifies the validated EXP-057 daily online Empirical-Bayes logit-intercept
# shift for PitchNet pitch probabilities (`pn_p_csw`, `pn_p_whiff_all`, etc.).
# Strictly causal: day `t` uses only prior dates (`d < t`) within the same
# season, with zero same-day or future lookahead.
# ==============================================================================

.pitchnet_logit_clip <- function(p, eps = 1e-6) {
  pc <- pmin(pmax(as.numeric(p), eps), 1 - eps)
  stats::qlogis(pc)
}

#' Compute Strictly Causal Daily Logit-Intercept Shifts for PitchNet
#'
#' Given daily aggregated pitch counts, observed outcome sums, and predicted
#' probability sums, computes the Empirical-Bayes shrunk logit-intercept shift
#' for each date `t` using strictly prior dates (`d < t`) within each season
#' (per `ADR-056`).
#'
#' @param daily_df A data.frame of daily aggregates.
#' @param n_col Character name of the daily pitch-count column (default `"n_p"`).
#' @param sum_y_col Character name of the daily observed outcome sum column (default `"sum_y"`).
#' @param sum_p_col Character name of the daily predicted probability sum column (default `"sum_p"`).
#' @param date_col Character name of the date column (default `"game_date"`).
#' @param season_col Optional character name of the season grouping column
#'   (e.g. `"season"` or `"game_year"`). When provided, cumulative sums reset
#'   at the start of each season so cross-season leakage cannot occur.
#' @param n0 Non-negative numeric prior strength in pitches (default `5000`,
#'   selected on 2025 validation in `EXP-057` / `ADR-056`).
#' @param prior_rate Optional numeric scalar in `(0, 1)` giving the frozen
#'   training base rate `p0`. When `NULL`, defaults to the first-day predicted
#'   mean within each season (strictly causal).
#' @param eps Probability clipping bound in `(0, 0.5)` (default `1e-6`).
#' @return A data.frame with columns from `daily_df` plus `cum_n_prior`,
#'   `delta_logit`, and `n0`, ordered by `(season, game_date)`.
#' @export
compute_pitchnet_daily_shifts <- function(daily_df,
                                          n_col = "n_p",
                                          sum_y_col = "sum_y",
                                          sum_p_col = "sum_p",
                                          date_col = "game_date",
                                          season_col = NULL,
                                          n0 = 5000,
                                          prior_rate = NULL,
                                          eps = 1e-6) {
  if (!is.data.frame(daily_df)) {
    stop("`daily_df` must be a data.frame.", call. = FALSE)
  }
  req_cols <- c(date_col, n_col, sum_y_col, sum_p_col)
  if (!is.null(season_col)) req_cols <- c(req_cols, season_col)
  missing_cols <- setdiff(req_cols, names(daily_df))
  if (length(missing_cols) > 0L) {
    stop("`daily_df` is missing required column(s): ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  if (!is.numeric(n0) || length(n0) != 1L || !is.finite(n0) || n0 < 0) {
    stop("`n0` must be a single finite non-negative number.", call. = FALSE)
  }
  if (!is.numeric(eps) || length(eps) != 1L || !is.finite(eps) || eps <= 0 || eps >= 0.5) {
    stop("`eps` must be a single finite number in (0, 0.5).", call. = FALSE)
  }
  if (!is.null(prior_rate)) {
    if (!is.numeric(prior_rate) || length(prior_rate) != 1L || !is.finite(prior_rate) ||
        prior_rate <= 0 || prior_rate >= 1) {
      stop("`prior_rate` must be NULL or a single finite number in (0, 1).", call. = FALSE)
    }
  }
  if (nrow(daily_df) == 0L) {
    out <- daily_df
    out$cum_n_prior <- numeric(0)
    out$delta_logit <- numeric(0)
    out$n0 <- numeric(0)
    return(out)
  }

  df <- as.data.frame(daily_df, stringsAsFactors = FALSE)
  dates <- as.Date(df[[date_col]])
  if (any(is.na(dates))) {
    stop("`", date_col, "` contains NA or unparseable dates.", call. = FALSE)
  }
  df[[date_col]] <- dates

  n_vals <- as.numeric(df[[n_col]])
  y_vals <- as.numeric(df[[sum_y_col]])
  p_vals <- as.numeric(df[[sum_p_col]])
  if (any(!is.finite(n_vals)) || any(n_vals < 0)) {
    stop("`", n_col, "` must contain finite non-negative counts.", call. = FALSE)
  }
  if (any(!is.finite(y_vals)) || any(!is.finite(p_vals))) {
    stop("`", sum_y_col, "` and `", sum_p_col, "` must contain finite numeric values.", call. = FALSE)
  }

  grp_key <- if (is.null(season_col)) rep("ALL", nrow(df)) else as.character(df[[season_col]])
  if (any(is.na(grp_key))) {
    stop("`", season_col, "` contains NA values.", call. = FALSE)
  }

  ord <- order(grp_key, dates)
  df <- df[ord, , drop = FALSE]
  grp_key <- grp_key[ord]
  n_vals <- n_vals[ord]
  y_vals <- y_vals[ord]
  p_vals <- p_vals[ord]

  dup_check <- duplicated(paste(grp_key, df[[date_col]], sep = "\r"))
  if (any(dup_check)) {
    stop("`daily_df` must have at most one row per (season, date).", call. = FALSE)
  }

  cum_n_prior <- numeric(nrow(df))
  delta_logit <- numeric(nrow(df))

  for (g in unique(grp_key)) {
    idx <- which(grp_key == g)
    cn <- cumsum(n_vals[idx]) - n_vals[idx]
    cy <- cumsum(y_vals[idx]) - y_vals[idx]
    cp <- cumsum(p_vals[idx]) - p_vals[idx]

    p0 <- if (!is.null(prior_rate)) {
      prior_rate
    } else {
      first_pos <- which(n_vals[idx] > 0)[1]
      if (is.na(first_pos)) 0.5 else min(max(p_vals[idx][first_pos] / n_vals[idx][first_pos], eps), 1 - eps)
    }

    denom <- cn + n0
    shift <- numeric(length(idx))
    pos <- denom > 0 & cn > 0
    if (any(pos)) {
      shift[pos] <- .pitchnet_logit_clip((cy[pos] + n0 * p0) / denom[pos], eps = eps) -
        .pitchnet_logit_clip((cp[pos] + n0 * p0) / denom[pos], eps = eps)
    }
    cum_n_prior[idx] <- cn
    delta_logit[idx] <- shift
  }

  df$cum_n_prior <- cum_n_prior
  df$delta_logit <- delta_logit
  df$n0 <- rep(as.numeric(n0), nrow(df))
  rownames(df) <- NULL
  df
}

#' Apply Strictly Causal Daily Online Logit Recalibration to PitchNet Probabilities
#'
#' Recalibrates a vector of PitchNet probabilities (`prob_col`) in `df` using
#' the strictly causal daily Empirical-Bayes logit-intercept shift (`ADR-056`,
#' `EXP-057`). Every row on date `t` is shifted solely by the cumulative
#' predicted-vs-observed calibration gap on strictly prior dates (`d < t`)
#' within the same season.
#'
#' @param df A data.frame of pitch-level (or checkpoint-level) rows.
#' @param prob_col Character name of the raw predicted probability column
#'   (e.g. `"pn_p_csw"` or `"pn_p_whiff_all"`).
#' @param actual_col Character name of the realized binary outcome column
#'   (0/1 or numeric in `[0, 1]`).
#' @param date_col Character name of the date column (default `"game_date"`).
#' @param season_col Optional character name of the season column (e.g. `"game_year"`).
#' @param n0 Non-negative numeric prior strength in pitches (default `5000`).
#' @param prior_rate Optional numeric scalar in `(0, 1)` giving the frozen
#'   training base rate `p0`.
#' @param eps Probability clipping bound in `(0, 0.5)` (default `1e-6`).
#' @param out_col Optional output column name for recalibrated probabilities
#'   (default `paste0(prob_col, "_cal")`).
#' @param shift_col Optional output column name for the applied daily logit
#'   shift (default `paste0(prob_col, "_delta_logit")`).
#' @return `df` in its original row order with `out_col` and `shift_col` added.
#' @export
recalibrate_pitchnet_online <- function(df,
                                        prob_col,
                                        actual_col,
                                        date_col = "game_date",
                                        season_col = NULL,
                                        n0 = 5000,
                                        prior_rate = NULL,
                                        eps = 1e-6,
                                        out_col = paste0(prob_col, "_cal"),
                                        shift_col = paste0(prob_col, "_delta_logit")) {
  if (!is.data.frame(df)) {
    stop("`df` must be a data.frame.", call. = FALSE)
  }
  req_cols <- c(prob_col, actual_col, date_col)
  if (!is.null(season_col)) req_cols <- c(req_cols, season_col)
  missing_cols <- setdiff(req_cols, names(df))
  if (length(missing_cols) > 0L) {
    stop("`df` is missing required column(s): ", paste(missing_cols, collapse = ", "), call. = FALSE)
  }
  if (!is.numeric(n0) || length(n0) != 1L || !is.finite(n0) || n0 < 0) {
    stop("`n0` must be a single finite non-negative number.", call. = FALSE)
  }
  if (!is.numeric(eps) || length(eps) != 1L || !is.finite(eps) || eps <= 0 || eps >= 0.5) {
    stop("`eps` must be a single finite number in (0, 0.5).", call. = FALSE)
  }
  if (!is.null(prior_rate)) {
    if (!is.numeric(prior_rate) || length(prior_rate) != 1L || !is.finite(prior_rate) ||
        prior_rate <= 0 || prior_rate >= 1) {
      stop("`prior_rate` must be NULL or a single finite number in (0, 1).", call. = FALSE)
    }
  }
  if (nrow(df) == 0L) {
    out <- df
    out[[shift_col]] <- numeric(0)
    out[[out_col]] <- numeric(0)
    return(out)
  }

  p_raw <- as.numeric(df[[prob_col]])
  y_raw <- as.numeric(df[[actual_col]])
  dates <- as.Date(df[[date_col]])
  if (any(is.na(dates))) {
    stop("`", date_col, "` contains NA or unparseable dates.", call. = FALSE)
  }
  if (any(!is.finite(p_raw)) || any(!is.finite(y_raw))) {
    stop("`", prob_col, "` and `", actual_col, "` must be finite numeric columns.", call. = FALSE)
  }
  if (any(p_raw < 0 | p_raw > 1) || any(y_raw < 0 | y_raw > 1)) {
    stop("`", prob_col, "` and `", actual_col, "` must be within [0, 1].", call. = FALSE)
  }

  grp_key <- if (is.null(season_col)) rep("ALL", nrow(df)) else as.character(df[[season_col]])
  if (any(is.na(grp_key))) {
    stop("`", season_col, "` contains NA values.", call. = FALSE)
  }

  key <- paste(grp_key, as.character(dates), sep = "\r")
  u_keys <- unique(key)
  idx_list <- split(seq_len(nrow(df)), factor(key, levels = u_keys))

  daily <- data.frame(
    .grp = vapply(idx_list, function(ix) grp_key[ix[1]], character(1)),
    game_date = as.Date(vapply(idx_list, function(ix) as.character(dates[ix[1]]), character(1))),
    n_p = vapply(idx_list, length, integer(1)),
    sum_y = vapply(idx_list, function(ix) sum(y_raw[ix]), numeric(1)),
    sum_p = vapply(idx_list, function(ix) sum(p_raw[ix]), numeric(1)),
    stringsAsFactors = FALSE
  )

  shifts <- compute_pitchnet_daily_shifts(
    daily_df = daily,
    n_col = "n_p",
    sum_y_col = "sum_y",
    sum_p_col = "sum_p",
    date_col = "game_date",
    season_col = ".grp",
    n0 = n0,
    prior_rate = prior_rate,
    eps = eps
  )

  shift_map_key <- paste(shifts$.grp, as.character(shifts$game_date), sep = "\r")
  row_shift <- shifts$delta_logit[match(key, shift_map_key)]

  p_cal <- stats::plogis(.pitchnet_logit_clip(p_raw, eps = eps) + row_shift)

  out <- df
  out[[shift_col]] <- row_shift
  out[[out_col]] <- p_cal
  out
}
