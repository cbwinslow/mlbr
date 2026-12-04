# ==============================================================================
# live_survival_features.R — Strictly Causal Live Biomechanical Fatigue,
#                            Recency-Stress & Two-Stage Hook-Hazard Survival
# ==============================================================================
# Grounded in KB + Sabermetrics literature:
#   - 2210_06724: Continuous within-game pitcher fatigue (bf_so_far) vs TTO
#   - openalex_kang2025_w4409349184: SHAP biomechanical fatigue deltas
#   - retrosheet_pavitt_d_z (Phillips 2017): Pitch-count thresholds & close-game leverage
#   - arxiv_2505_05120: Conjugate Beta-Bernoulli / state-space Bayesian updating
# ==============================================================================

#' Build Strictly Causal End-of-Inning Biomechanical Fatigue & Stress Checkpoints
#'
#' Transforms pitch-level live telemetry (from [parse_mlb_live_feed_pitches()]
#' or [mlb_live_timestamps_ingest()]) into completed starter end-of-inning
#' checkpoints with strictly causal `(sp_mlbam, game_date)` `d < t` prior-starts
#' biomechanical baselines (Inning-1 fallback), immediate-inning recency stress,
#' score-differential leverage, and discrete-time survival targets.
#'
#' @param pitches_df Data frame / tibble of pitch-level live telemetry.
#' @param sp_keys_df Optional data frame with `game_pk` and `sp_mlbam` (and
#'   optionally `is_home_sp`) to restrict to starting pitchers.
#' @param innings Integer vector of completed starter innings to checkpoint
#'   (default `1:3`).
#' @param min_prior_pitches Minimum prior-game pitches required before using
#'   the `d < t` seasonal baseline instead of the Inning-1 fallback (default `10L`).
#'
#' @return A `tibble::tibble` with one row per `(game_pk, sp_mlbam, inning)`
#'   completed checkpoint.
#' @export
pitch_biomech_fatigue_features <- function(pitches_df,
                                           sp_keys_df = NULL,
                                           innings = 1:3,
                                           min_prior_pitches = 10L) {
  req_cols <- c(
    "game_pk", "game_date", "pitcher_id", "inning", "half_inning",
    "at_bat_index", "pitch_number", "pa_end_ts", "pitch_end_ts",
    "pitch_type", "start_speed", "spin_rate", "extension", "rel_x", "rel_z",
    "is_whiff", "is_called_strike", "is_last_pitch_of_pa", "is_walk_pa",
    "pa_rbi", "away_score", "home_score", "sp_pitch_count", "sp_bf_index",
    "sp_tto", "sp_cum_k", "sp_cum_bb", "sp_cum_whiff", "sp_cum_csw", "outs_after"
  )
  miss <- setdiff(req_cols, names(pitches_df))
  if (length(miss) > 0L) {
    stop(sprintf("`pitches_df` missing required columns: %s", paste(miss, collapse = ", ")), call. = FALSE)
  }
  if (!is.numeric(min_prior_pitches) || length(min_prior_pitches) != 1L || is.na(min_prior_pitches) || min_prior_pitches < 1) {
    stop("`min_prior_pitches` must be a single positive integer.", call. = FALSE)
  }
  min_prior_int <- as.integer(min_prior_pitches)
  innings_int <- unique(as.integer(innings))
  if (length(innings_int) == 0L || anyNA(innings_int)) {
    stop("`innings` must be a non-empty integer vector with no NAs.", call. = FALSE)
  }

  df <- as.data.frame(pitches_df)
  df$game_pk <- as.integer(df$game_pk)
  df$sp_mlbam <- as.integer(df$pitcher_id)
  df$game_date <- as.Date(df$game_date)
  if (anyNA(df$sp_mlbam)) {
    stop("`pitches_df` contains NA pitcher_id values.", call. = FALSE)
  }

  if (!is.null(sp_keys_df)) {
    if (!all(c("game_pk", "sp_mlbam") %in% names(sp_keys_df))) {
      stop("`sp_keys_df` must contain `game_pk` and `sp_mlbam`.", call. = FALSE)
    }
    k_sub <- unique(data.frame(
      game_pk = as.integer(sp_keys_df$game_pk),
      sp_mlbam = as.integer(sp_keys_df$sp_mlbam)
    ))
    key_str <- paste(df$game_pk, df$sp_mlbam, sep = "_")
    keep_str <- paste(k_sub$game_pk, k_sub$sp_mlbam, sep = "_")
    df <- df[key_str %in% keep_str, , drop = FALSE]
  }
  if (nrow(df) == 0L) {
    return(tibble::tibble())
  }

  df$ev_ep <- ifelse(!is.na(df$pa_end_ts), as.numeric(df$pa_end_ts), as.numeric(df$pitch_end_ts))
  df$is_ff <- df$pitch_type %in% c("FF", "SI", "FC")
  df$is_csw_p <- as.integer(isTRUE_vec(df$is_whiff) | isTRUE_vec(df$is_called_strike))
  df$rbi_last <- ifelse(isTRUE_vec(df$is_last_pitch_of_pa) & !is.na(df$pa_rbi), as.integer(df$pa_rbi), 0L)
  df$bb_last  <- ifelse(isTRUE_vec(df$is_last_pitch_of_pa) & isTRUE_vec(df$is_walk_pa), 1L, 0L)

  ord <- order(df$game_pk, df$sp_mlbam, df$at_bat_index, df$pitch_number, na.last = TRUE)
  df <- df[ord, , drop = FALSE]

  # Group key: (game_pk, sp_mlbam)
  gs_key <- paste(df$game_pk, df$sp_mlbam, sep = "_")
  df$cum_runs <- as.integer(stats::ave(df$rbi_last, gs_key, FUN = cumsum))

  # Final starter outcomes per game
  sp_fin <- dplyr::summarise(
    dplyr::group_by(df, .data$game_pk, .data$sp_mlbam),
    actual_so = max(.data$sp_cum_k, na.rm = TRUE),
    final_bf = max(.data$sp_bf_index, na.rm = TRUE),
    final_pitches = max(.data$sp_pitch_count, na.rm = TRUE),
    max_inning_sp = max(.data$inning, na.rm = TRUE),
    sp_last_ep = max(.data$ev_ep, na.rm = TRUE),
    .groups = "drop"
  )

  # Strictly causal (sp_mlbam, game_date) d < t biomechanical baseline
  sp_day <- dplyr::summarise(
    dplyr::group_by(df, .data$sp_mlbam, .data$game_date),
    s_v_ff = sum(.data$start_speed[.data$is_ff & is.finite(.data$start_speed)]),
    n_v_ff = sum(.data$is_ff & is.finite(.data$start_speed)),
    s_spin = sum(.data$spin_rate[.data$is_ff & is.finite(.data$spin_rate)]),
    n_spin = sum(.data$is_ff & is.finite(.data$spin_rate)),
    s_ext  = sum(.data$extension[is.finite(.data$extension)]),
    n_ext  = sum(is.finite(.data$extension)),
    s_rx   = sum(.data$rel_x[is.finite(.data$rel_x) & is.finite(.data$rel_z)]),
    s_rz   = sum(.data$rel_z[is.finite(.data$rel_x) & is.finite(.data$rel_z)]),
    n_rel  = sum(is.finite(.data$rel_x) & is.finite(.data$rel_z)),
    .groups = "drop"
  )
  sp_day <- sp_day[order(sp_day$sp_mlbam, sp_day$game_date), , drop = FALSE]
  lag_cs <- function(x, g) {
    cs <- stats::ave(x, g, FUN = cumsum)
    cs - x
  }
  pv_n <- lag_cs(sp_day$n_v_ff, sp_day$sp_mlbam)
  ps_n <- lag_cs(sp_day$n_spin, sp_day$sp_mlbam)
  pe_n <- lag_cs(sp_day$n_ext,  sp_day$sp_mlbam)
  pr_n <- lag_cs(sp_day$n_rel,  sp_day$sp_mlbam)

  sp_day$prior_v_ff    <- ifelse(pv_n >= min_prior_int, lag_cs(sp_day$s_v_ff, sp_day$sp_mlbam) / pmax(pv_n, 1), NA_real_)
  sp_day$prior_spin_ff <- ifelse(ps_n >= min_prior_int, lag_cs(sp_day$s_spin, sp_day$sp_mlbam) / pmax(ps_n, 1), NA_real_)
  sp_day$prior_ext     <- ifelse(pe_n >= min_prior_int, lag_cs(sp_day$s_ext,  sp_day$sp_mlbam) / pmax(pe_n, 1), NA_real_)
  sp_day$prior_rx      <- ifelse(pr_n >= min_prior_int, lag_cs(sp_day$s_rx,   sp_day$sp_mlbam) / pmax(pr_n, 1), NA_real_)
  sp_day$prior_rz      <- ifelse(pr_n >= min_prior_int, lag_cs(sp_day$s_rz,   sp_day$sp_mlbam) / pmax(pr_n, 1), NA_real_)

  # Inning-1 fallback & in-game velocity anchor (100% causal for I >= 1)
  i1_df <- df[df$inning == 1L, , drop = FALSE]
  i1_bio <- dplyr::summarise(
    dplyr::group_by(i1_df, .data$game_pk, .data$sp_mlbam),
    i1_v_ff = mean_finite(.data$start_speed[.data$is_ff]),
    i1_spin_ff = mean_finite(.data$spin_rate[.data$is_ff]),
    i1_ext = mean_finite(.data$extension),
    i1_rx = mean_finite(.data$rel_x),
    i1_rz = mean_finite(.data$rel_z),
    .groups = "drop"
  )

  # Per-inning checkpoints for requested innings
  sub_df <- df[df$inning %in% innings_int, , drop = FALSE]
  chk <- dplyr::summarise(
    dplyr::group_by(sub_df, .data$game_pk, .data$game_date, .data$sp_mlbam, .data$inning),
    half_inning = dplyr::last(.data$half_inning),
    ts_chk = max(.data$ev_ep, na.rm = TRUE),
    max_outs_in_inn = max(.data$outs_after, na.rm = TRUE),
    pitches_so_far = max(.data$sp_pitch_count, na.rm = TRUE),
    bf_so_far = max(.data$sp_bf_index, na.rm = TRUE),
    tto_now = max(.data$sp_tto, na.rm = TRUE),
    k_so_far = max(.data$sp_cum_k, na.rm = TRUE),
    bb_so_far = max(.data$sp_cum_bb, na.rm = TRUE),
    whiff_so_far = max(.data$sp_cum_whiff, na.rm = TRUE),
    csw_so_far = max(.data$sp_cum_csw, na.rm = TRUE),
    runs_allowed_so_far = max(.data$cum_runs, na.rm = TRUE),
    # Immediate-inning recency stress features
    pitches_in_cur_inn = dplyr::n(),
    runs_in_cur_inn = sum(.data$rbi_last, na.rm = TRUE),
    bb_in_cur_inn = sum(.data$bb_last, na.rm = TRUE),
    csw_in_cur_inn = mean(.data$is_csw_p, na.rm = TRUE),
    # Score differential from starter's team perspective: top => home pitcher, bottom => away pitcher
    home_sc_end = dplyr::last(.data$home_score),
    away_sc_end = dplyr::last(.data$away_score),
    # Current-inning biomechanics
    cur_v_ff = mean_finite(.data$start_speed[.data$is_ff]),
    cur_spin_ff = mean_finite(.data$spin_rate[.data$is_ff]),
    cur_ext = mean_finite(.data$extension),
    cur_rx = mean_finite(.data$rel_x),
    cur_rz = mean_finite(.data$rel_z),
    .groups = "drop"
  )

  chk <- chk[chk$max_outs_in_inn == 3L & is.finite(chk$ts_chk), , drop = FALSE]
  if (nrow(chk) == 0L) return(tibble::tibble())

  chk <- dplyr::left_join(chk, sp_fin, by = c("game_pk", "sp_mlbam"))
  chk <- dplyr::left_join(
    chk,
    sp_day[, c("sp_mlbam", "game_date", "prior_v_ff", "prior_spin_ff", "prior_ext", "prior_rx", "prior_rz")],
    by = c("sp_mlbam", "game_date")
  )
  chk <- dplyr::left_join(chk, i1_bio, by = c("game_pk", "sp_mlbam"))

  # Starter's team lead (+ = ahead, - = trailing) and close-game leverage
  is_home_p <- tolower(chk$half_inning) == "top"
  chk$score_diff <- ifelse(is_home_p, chk$home_sc_end - chk$away_sc_end, chk$away_sc_end - chk$home_sc_end)
  chk$score_diff <- ifelse(is.finite(chk$score_diff), chk$score_diff, 0L)
  chk$abs_score_diff <- abs(chk$score_diff)

  # Causal biomechanical deltas
  base_v   <- ifelse(is.finite(chk$prior_v_ff),    chk$prior_v_ff,    ifelse(is.finite(chk$i1_v_ff),    chk$i1_v_ff,    chk$cur_v_ff))
  base_sp  <- ifelse(is.finite(chk$prior_spin_ff), chk$prior_spin_ff, ifelse(is.finite(chk$i1_spin_ff), chk$i1_spin_ff, chk$cur_spin_ff))
  base_ext <- ifelse(is.finite(chk$prior_ext),     chk$prior_ext,     ifelse(is.finite(chk$i1_ext),     chk$i1_ext,     chk$cur_ext))
  base_rx  <- ifelse(is.finite(chk$prior_rx),      chk$prior_rx,      ifelse(is.finite(chk$i1_rx),      chk$i1_rx,      chk$cur_rx))
  base_rz  <- ifelse(is.finite(chk$prior_rz),      chk$prior_rz,      ifelse(is.finite(chk$i1_rz),      chk$i1_rz,      chk$cur_rz))

  clamp <- function(x, lo, hi, fill = 0.0) ifelse(is.finite(x), pmin(pmax(x, lo), hi), fill)
  chk$dv_ff         <- clamp(chk$cur_v_ff - base_v, -6.0, 6.0, 0.0)
  chk$dv_ff_in_game <- clamp(chk$cur_v_ff - ifelse(is.finite(chk$i1_v_ff), chk$i1_v_ff, chk$cur_v_ff), -6.0, 6.0, 0.0)
  chk$dspin_ff      <- clamp(chk$cur_spin_ff - base_sp, -400.0, 400.0, 0.0)
  chk$dext_ff       <- clamp(chk$cur_ext - base_ext, -1.5, 1.5, 0.0)
  chk$drel_drift    <- clamp(sqrt((chk$cur_rx - base_rx)^2 + (chk$cur_rz - base_rz)^2), 0.0, 1.5, 0.0)

  # Discrete-time survival & remaining-K targets
  chk$is_tto2p <- as.integer(chk$tto_now >= 2L)
  chk$pitches_per_inn <- chk$pitches_so_far / pmax(chk$inning, 1L)
  chk$hooked_before_next <- as.integer(chk$max_inning_sp <= chk$inning)
  chk$rem_bf <- pmax(as.integer(chk$final_bf - chk$bf_so_far), 0L)
  chk$k_rem  <- pmax(as.integer(chk$actual_so - chk$k_so_far), 0L)

  tibble::as_tibble(chk)
}

isTRUE_vec <- function(x) {
  !is.na(x) & as.logical(x)
}

mean_finite <- function(x) {
  x <- x[is.finite(x)]
  if (length(x) == 0L) NA_real_ else mean(x)
}


#' Fit Two-Stage Discrete-Time Hook-Hazard Survival & Conjugate Bayesian Remaining-K Model
#'
#' Fits a strictly causal two-stage live strikeout model on `train_df`:
#' - **Stage 1a (Hook Hazard):** Logistic regression for `hooked_before_next`
#'   using pitch count, inning, immediate-inning stress, score-differential
#'   leverage, and biomechanical fatigue deltas.
#' - **Stage 1b (Remaining Batters Faced):** Negative Binomial GLM for `rem_bf`
#'   incorporating the Stage-1a hook probability.
#' - **Stage 2 (Compound Survival Remaining-K):** Negative Binomial GLM for
#'   `k_rem` combining `log(e_rem_bf)`, `p_hook_next`, conjugate pitcher-specific
#'   Bayesian CSW/K-rate posteriors (`csw_post`, `k_post`), and biomechanical
#'   fatigue deltas.
#'
#' @param train_df Training checkpoint data frame (e.g., Dev split only).
#' @param newdata Optional evaluation data frame to score out-of-sample.
#' @param m_csw Prior pseudo-pitch count for pitcher-specific CSW Bayesian
#'   shrinkage (default `40.0`).
#' @param m_k Prior pseudo-BF count for pitcher-specific K-rate Bayesian
#'   shrinkage (default `20.0`).
#'
#' @return A list with fitted models (`fit_hook`, `fit_rem_bf`, `fit_k_rem`),
#'   `theta_rem`, and scored `predictions` (tibble with `p_hook_next`,
#'   `e_rem_bf`, `csw_post`, `k_post`, `mu_rem`, `theta_rem`) for `newdata`
#'   (or `train_df` when `newdata` is `NULL`).
#' @export
fit_live_hook_survival <- function(train_df,
                                   newdata = NULL,
                                   m_csw = 40.0,
                                   m_k = 20.0) {
  if (!requireNamespace("MASS", quietly = TRUE)) {
    stop("Package 'MASS' is required for fit_live_hook_survival().", call. = FALSE)
  }
  req_cols <- c(
    "mu_so", "dyn_csw", "dyn_k", "inning", "pitches_so_far", "bf_so_far",
    "is_tto2p", "k_so_far", "bb_so_far", "csw_so_far", "runs_allowed_so_far",
    "pitches_in_cur_inn", "runs_in_cur_inn", "bb_in_cur_inn",
    "score_diff", "abs_score_diff", "dv_ff", "dv_ff_in_game",
    "dspin_ff", "dext_ff", "drel_drift",
    "hooked_before_next", "rem_bf", "k_rem"
  )
  miss <- setdiff(req_cols, names(train_df))
  if (length(miss) > 0L) {
    stop(sprintf("`train_df` missing required columns: %s", paste(miss, collapse = ", ")), call. = FALSE)
  }

  add_bayes_rates <- function(d) {
    d <- as.data.frame(d)
    prior_csw <- ifelse(is.finite(d$dyn_csw), pmin(pmax(d$dyn_csw, 0.15), 0.45), 0.290)
    prior_k   <- ifelse(is.finite(d$dyn_k),   pmin(pmax(d$dyn_k,   0.08), 0.45), 0.224)
    d$csw_post <- (d$csw_so_far + m_csw * prior_csw) / (d$pitches_so_far + m_csw)
    d$k_post   <- (d$k_so_far   + m_k   * prior_k)   / (d$bf_so_far      + m_k)
    d$log_mu_pre <- log(pmax(d$mu_so, 0.5))
    train_inns <- sort(unique(train_df$inning))
    unseen <- setdiff(unique(d$inning), train_inns)
    if (length(unseen) > 0L) {
      stop(sprintf("`newdata` contains unseen inning(s) not in `train_df`: %s", paste(unseen, collapse = ", ")), call. = FALSE)
    }
    d$inn_f <- factor(d$inning, levels = sort(unique(train_df$inning)))
    d
  }

  tr <- add_bayes_rates(train_df)

  # Stage 1a: Discrete-time hook hazard (will starter be pulled before next inning?)
  fit_hook <- stats::glm(
    hooked_before_next ~ pitches_so_far + inn_f + pitches_so_far:inning +
      pitches_in_cur_inn + runs_in_cur_inn + bb_in_cur_inn +
      runs_allowed_so_far + bb_so_far + score_diff + abs_score_diff +
      dv_ff + dv_ff_in_game + dext_ff + drel_drift + log_mu_pre,
    data = tr, family = stats::binomial()
  )
  tr$p_hook_next <- pmin(pmax(as.numeric(stats::predict(fit_hook, newdata = tr, type = "response")), 1e-4), 1 - 1e-4)

  # Stage 1b: Expected remaining batters faced (survival-aware workload)
  fit_rem_bf <- stats::glm(
    rem_bf ~ log_mu_pre + pitches_so_far + inn_f + pitches_so_far:inning +
      bf_so_far + is_tto2p + pitches_in_cur_inn + runs_in_cur_inn +
      runs_allowed_so_far + bb_so_far + score_diff + abs_score_diff +
      dv_ff + dv_ff_in_game + drel_drift + p_hook_next,
    data = tr, family = stats::poisson()
  )
  tr$e_rem_bf <- pmax(as.numeric(stats::predict(fit_rem_bf, newdata = tr, type = "response")), 0.25)
  tr$log_e_rem_bf <- log(tr$e_rem_bf)

  # Stage 2: Compound survival remaining-K NegBin model
  fit_k_rem <- MASS::glm.nb(
    k_rem ~ log_e_rem_bf + p_hook_next + log_mu_pre + k_so_far +
      csw_post + k_post + inn_f + dv_ff + dv_ff_in_game + dspin_ff + dext_ff + drel_drift,
    data = tr
  )

  score_df <- if (is.null(newdata)) tr else add_bayes_rates(newdata)
  score_df$p_hook_next <- pmin(pmax(as.numeric(stats::predict(fit_hook, newdata = score_df, type = "response")), 1e-4), 1 - 1e-4)
  score_df$e_rem_bf <- pmax(as.numeric(stats::predict(fit_rem_bf, newdata = score_df, type = "response")), 0.25)
  score_df$log_e_rem_bf <- log(score_df$e_rem_bf)
  mu_rem <- pmax(as.numeric(stats::predict(fit_k_rem, newdata = score_df, type = "response")), 1e-4)

  preds <- tibble::tibble(
    p_hook_next = score_df$p_hook_next,
    e_rem_bf    = score_df$e_rem_bf,
    csw_post    = score_df$csw_post,
    k_post      = score_df$k_post,
    mu_rem      = mu_rem,
    theta_rem   = rep(as.numeric(fit_k_rem$theta), nrow(score_df))
  )

  list(
    fit_hook = fit_hook,
    fit_rem_bf = fit_rem_bf,
    fit_k_rem = fit_k_rem,
    theta_rem = as.numeric(fit_k_rem$theta),
    predictions = preds
  )
}

utils::globalVariables(".data")
