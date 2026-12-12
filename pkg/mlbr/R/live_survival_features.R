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


# Single source of truth for live survival feature preparation (train & serve)
prepare_live_survival_features <- function(d, train_inns, m_csw, m_k, m_whiff, use_bp, use_whiff, use_next3 = FALSE) {
  d <- as.data.frame(d)
  unseen <- setdiff(unique(d$inning), train_inns)
  if (length(unseen) > 0L) {
    stop(sprintf("`newdata` contains unseen inning(s) not in `train_df`: %s", paste(unseen, collapse = ", ")), call. = FALSE)
  }
  prior_csw <- ifelse(is.finite(d$dyn_csw), pmin(pmax(d$dyn_csw, 0.15), 0.45), 0.290)
  prior_k   <- ifelse(is.finite(d$dyn_k),   pmin(pmax(d$dyn_k,   0.08), 0.45), 0.224)
  d$csw_post   <- (d$csw_so_far + m_csw * prior_csw) / (d$pitches_so_far + m_csw)
  d$k_post     <- (d$k_so_far   + m_k   * prior_k)   / (d$bf_so_far      + m_k)
  if (use_whiff) {
    prior_whiff <- ifelse(is.finite(d$dyn_whiff), pmin(pmax(d$dyn_whiff, 0.03), 0.30), 0.115)
    d$whiff_post <- (d$whiff_so_far + m_whiff * prior_whiff) / (d$pitches_so_far + m_whiff)
  } else {
    d$whiff_post <- NA_real_
  }
  if (use_next3) {
    d$next3_k_prior <- ifelse(is.finite(d$next3_k_prior), pmin(pmax(as.numeric(d$next3_k_prior), 0.08), 0.45), 0.224)
  }
  d$log_mu_pre <- log(pmax(d$mu_so, 0.5))
  d$inn_f      <- factor(d$inning, levels = train_inns)
  if (use_bp) {
    d$bp_pitches_3d <- ifelse(is.finite(d$bp_pitches_3d), as.numeric(d$bp_pitches_3d), 0.0)
    d$bp_pitches_7d <- ifelse(is.finite(d$bp_pitches_7d), as.numeric(d$bp_pitches_7d), 0.0)
  }
  d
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
#'   leverage, biomechanical fatigue deltas, and (optionally) rolling 3-day/7-day
#'   team bullpen workload (`bp_pitches_3d`, `bp_pitches_7d`).
#' - **Stage 1b (Remaining Batters Faced):** Poisson GLM for `rem_bf`
#'   incorporating the Stage-1a hook probability.
#' - **Stage 2 (Compound Survival Remaining-K):** Negative Binomial GLM for
#'   `k_rem` combining `log(e_rem_bf)`, `p_hook_next`, conjugate pitcher-specific
#'   Bayesian CSW/K-rate posteriors (`csw_post`, `k_post`), and biomechanical
#'   fatigue deltas.
#'
#' When `cross_fit = TRUE`, Stage 1a (`p_hook_next`) and Stage 1b
#' (`e_rem_bf`) training features for Stage 2 are generated via contiguous
#' **date-blocked K-fold out-of-fold cross-fitting** on `game_date`, preventing
#' nested in-sample stacking bias while fitting full-`train_df` Stage 1 models
#' for out-of-sample `newdata` scoring.
#'
#' @param train_df Training checkpoint data frame (e.g., Dev split only).
#' @param newdata Optional evaluation data frame to score out-of-sample.
#' @param m_csw Prior pseudo-pitch count for pitcher-specific CSW Bayesian
#'   shrinkage (default `40.0`).
#' @param m_k Prior pseudo-BF count for pitcher-specific K-rate Bayesian
#'   shrinkage (default `20.0`).
#' @param m_whiff Prior pseudo-pitch count for pitcher-specific swinging-strike
#'   (whiff) Bayesian shrinkage when `dyn_whiff` and `whiff_so_far` are present
#'   (default `40.0`; EXP-050 / ADR-048).
#' @param cross_fit Logical; if `TRUE`, use date-blocked K-fold
#'   cross-fitting for Stage 1 predictions when fitting Stage 2. Requires
#'   `game_date` in `train_df`.
#' @param extra_terms Optional character vector of extra formula terms (for
#'   example `"pmax(pitches_so_far - 85, 0)"`) added to all three stages
#'   (hook, remaining batters faced, remaining strikeouts). Default none, which
#'   reproduces the published M4 model exactly. Used by feature audits.
#' @param stage2_extra_terms Optional character vector of extra formula terms
#'   added ONLY to Stage 2 (`fit_k_rem`, remaining strikeouts), leaving Stage 1a
#'   and Stage 1b unchanged. Used by unified neural/simulation priors (e.g.
#'   `EXP-071` / `ADR-070` `pn21_*` + `c99_mu_k`).
#' @param n_folds Integer number of contiguous date-blocked folds when
#'   `cross_fit = TRUE` (default `5L`).
#'
#' @return A list with fitted models (`fit_hook`, `fit_rem_bf`, `fit_k_rem`),
#'   `theta_rem`, `cross_fitted`, `used_bullpen`, `used_whiff`, `train_inns`,
#'   `m_csw`, `m_k`, `m_whiff`, `stage2_extra_terms`, and scored `predictions`
#'   (tibble with `p_hook_next`, `e_rem_bf`, `csw_post`, `k_post`, `whiff_post`,
#'   `mu_rem`, `theta_rem`) for `newdata` (or `train_df` when `newdata` is `NULL`).
#' @export
fit_live_hook_survival <- function(train_df,
                                   newdata = NULL,
                                   m_csw = 40.0,
                                   m_k = 20.0,
                                   m_whiff = 40.0,
                                   cross_fit = FALSE,
                                   n_folds = 5L,
                                   extra_terms = character(),
                                   stage2_extra_terms = character()) {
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
  if (!is.logical(cross_fit) || length(cross_fit) != 1L || is.na(cross_fit)) {
    stop("`cross_fit` must be TRUE or FALSE.", call. = FALSE)
  }
  if (isTRUE(cross_fit) && !("game_date" %in% names(train_df))) {
    stop("`train_df` must contain `game_date` when `cross_fit = TRUE`.", call. = FALSE)
  }
  n_folds_int <- as.integer(n_folds)
  if (isTRUE(cross_fit) && (is.na(n_folds_int) || n_folds_int < 2L)) {
    stop("`n_folds` must be an integer >= 2 when `cross_fit = TRUE`.", call. = FALSE)
  }

  use_bp <- all(c("bp_pitches_3d", "bp_pitches_7d") %in% names(train_df))
  if (use_bp && !is.null(newdata)) {
    miss_bp <- setdiff(c("bp_pitches_3d", "bp_pitches_7d"), names(newdata))
    if (length(miss_bp) > 0L) {
      stop(sprintf("`newdata` missing bullpen columns present in `train_df`: %s", paste(miss_bp, collapse = ", ")), call. = FALSE)
    }
  }

  use_whiff <- all(c("dyn_whiff", "whiff_so_far") %in% names(train_df))
  if (use_whiff && !is.null(newdata)) {
    miss_w <- setdiff(c("dyn_whiff", "whiff_so_far"), names(newdata))
    if (length(miss_w) > 0L) {
      stop(sprintf("`newdata` missing whiff columns present in `train_df`: %s", paste(miss_w, collapse = ", ")), call. = FALSE)
    }
  }

  use_next3 <- "next3_k_prior" %in% names(train_df)
  if (use_next3 && !is.null(newdata) && !("next3_k_prior" %in% names(newdata))) {
    stop("`newdata` missing `next3_k_prior` column present in `train_df`.", call. = FALSE)
  }

  train_inns <- sort(unique(train_df$inning))
  tr <- prepare_live_survival_features(
    train_df,
    train_inns = train_inns,
    m_csw = m_csw,
    m_k = m_k,
    m_whiff = m_whiff,
    use_bp = use_bp,
    use_whiff = use_whiff,
    use_next3 = use_next3
  )

  f_hook <- if (use_bp) {
    hooked_before_next ~ pitches_so_far + inn_f + pitches_so_far:inning +
      pitches_in_cur_inn + runs_in_cur_inn + bb_in_cur_inn +
      runs_allowed_so_far + bb_so_far + score_diff + abs_score_diff +
      dv_ff + dv_ff_in_game + dext_ff + drel_drift + log_mu_pre +
      bp_pitches_3d + bp_pitches_7d
  } else {
    hooked_before_next ~ pitches_so_far + inn_f + pitches_so_far:inning +
      pitches_in_cur_inn + runs_in_cur_inn + bb_in_cur_inn +
      runs_allowed_so_far + bb_so_far + score_diff + abs_score_diff +
      dv_ff + dv_ff_in_game + dext_ff + drel_drift + log_mu_pre
  }

  f_rem_bf <- if (use_bp) {
    rem_bf ~ log_mu_pre + pitches_so_far + inn_f + pitches_so_far:inning +
      bf_so_far + is_tto2p + pitches_in_cur_inn + runs_in_cur_inn +
      runs_allowed_so_far + bb_so_far + score_diff + abs_score_diff +
      dv_ff + dv_ff_in_game + drel_drift + bp_pitches_3d + bp_pitches_7d + p_hook_next
  } else {
    rem_bf ~ log_mu_pre + pitches_so_far + inn_f + pitches_so_far:inning +
      bf_so_far + is_tto2p + pitches_in_cur_inn + runs_in_cur_inn +
      runs_allowed_so_far + bb_so_far + score_diff + abs_score_diff +
      dv_ff + dv_ff_in_game + drel_drift + p_hook_next
  }

  if (length(extra_terms) > 0L) {
    if (!is.character(extra_terms) || anyNA(extra_terms)) {
      stop("`extra_terms` must be a character vector of formula terms.", call. = FALSE)
    }
    add_terms <- function(f) stats::update(f, stats::as.formula(paste(". ~ . +", paste(extra_terms, collapse = " + "))))
    f_hook <- add_terms(f_hook)
    f_rem_bf <- add_terms(f_rem_bf)
  }

  # Fit full-sample Stage 1a and Stage 1b for out-of-sample scoring
  fit_hook <- stats::glm(f_hook, data = tr, family = stats::binomial())
  tr_full_s1 <- tr
  tr_full_s1$p_hook_next <- pmin(pmax(as.numeric(stats::predict(fit_hook, newdata = tr_full_s1, type = "response")), 1e-4), 1 - 1e-4)
  fit_rem_bf <- stats::glm(f_rem_bf, data = tr_full_s1, family = stats::poisson())

  did_cross_fit <- FALSE
  if (isTRUE(cross_fit)) {
    if (anyNA(as.Date(tr$game_date))) {
      stop("`train_df$game_date` must not contain NA when `cross_fit = TRUE`.", call. = FALSE)
    }
    u_dates <- sort(unique(as.Date(tr$game_date)))
    k_eff <- min(n_folds_int, length(u_dates))
    if (k_eff >= 2L) {
      fold_map <- ceiling(seq_along(u_dates) * k_eff / length(u_dates))
      date_fold <- fold_map[match(as.Date(tr$game_date), u_dates)]
      oof_p_hook <- rep(NA_real_, nrow(tr))
      oof_e_rem_bf <- rep(NA_real_, nrow(tr))
      for (k in seq_len(k_eff)) {
        idx_val <- which(date_fold == k)
        idx_trn <- which(date_fold != k)
        sub_trn <- tr[idx_trn, , drop = FALSE]
        sub_val <- tr[idx_val, , drop = FALSE]
        fh_k <- suppressWarnings(stats::glm(f_hook, data = sub_trn, family = stats::binomial()))
        sub_trn$p_hook_next <- pmin(pmax(as.numeric(stats::predict(fh_k, newdata = sub_trn, type = "response")), 1e-4), 1 - 1e-4)
        p_val_k <- pmin(pmax(as.numeric(stats::predict(fh_k, newdata = sub_val, type = "response")), 1e-4), 1 - 1e-4)
        sub_val$p_hook_next <- p_val_k
        fb_k <- suppressWarnings(stats::glm(f_rem_bf, data = sub_trn, family = stats::poisson()))
        b_val_k <- pmax(as.numeric(stats::predict(fb_k, newdata = sub_val, type = "response")), 0.25)
        oof_p_hook[idx_val] <- p_val_k
        oof_e_rem_bf[idx_val] <- b_val_k
      }
      tr$p_hook_next <- oof_p_hook
      tr$e_rem_bf <- oof_e_rem_bf
      did_cross_fit <- TRUE
    }
  }

  if (!did_cross_fit) {
    tr$p_hook_next <- tr_full_s1$p_hook_next
    tr$e_rem_bf <- pmax(as.numeric(stats::predict(fit_rem_bf, newdata = tr_full_s1, type = "response")), 0.25)
  }
  tr$log_e_rem_bf <- log(tr$e_rem_bf)

  if (length(stage2_extra_terms) > 0L) {
    if (!is.character(stage2_extra_terms) || anyNA(stage2_extra_terms)) {
      stop("`stage2_extra_terms` must be a character vector of formula terms.", call. = FALSE)
    }
  }

  # Stage 2: Compound survival remaining-K NegBin model
  s2_terms <- c(
    "log_e_rem_bf", "p_hook_next", "log_mu_pre", "k_so_far", "csw_post",
    if (use_whiff) "whiff_post",
    if (use_next3) "next3_k_prior",
    "k_post", "inn_f", "dv_ff", "dv_ff_in_game", "dspin_ff", "dext_ff", "drel_drift",
    extra_terms,
    stage2_extra_terms
  )
  f_k_rem <- stats::as.formula(paste("k_rem ~", paste(s2_terms, collapse = " + ")))
  fit_k_rem <- MASS::glm.nb(f_k_rem, data = tr)

  fit_obj <- list(
    fit_hook = fit_hook,
    fit_rem_bf = fit_rem_bf,
    fit_k_rem = fit_k_rem,
    theta_rem = as.numeric(fit_k_rem$theta),
    cross_fitted = did_cross_fit,
    used_bullpen = use_bp,
    used_whiff = use_whiff,
    used_next3 = use_next3,
    train_inns = train_inns,
    m_csw = m_csw,
    m_k = m_k,
    m_whiff = m_whiff,
    stage2_extra_terms = as.character(stage2_extra_terms)
  )

  if (is.null(newdata)) {
    mu_rem <- pmax(as.numeric(stats::predict(fit_k_rem, newdata = tr, type = "response")), 1e-4)
    preds <- tibble::tibble(
      p_hook_next = tr$p_hook_next,
      e_rem_bf    = tr$e_rem_bf,
      csw_post    = tr$csw_post,
      k_post      = tr$k_post,
      whiff_post  = tr$whiff_post,
      mu_rem      = mu_rem,
      theta_rem   = rep(as.numeric(fit_k_rem$theta), nrow(tr))
    )
  } else {
    preds <- predict_live_hook_survival(fit_obj, newdata)
  }

  fit_obj$predictions <- preds
  fit_obj
}

#' Predict Remaining Strikeouts from a Fitted Live Hook-Survival Model
#'
#' Scores out-of-sample end-of-inning checkpoints using a model object returned
#' by [fit_live_hook_survival()], guaranteeing exact train-serve parity for
#' conjugate Bayesian posteriors (`csw_post`, `k_post`, and optional
#' `whiff_post`), bullpen workload covariates, and inning factor levels.
#'
#' @param fit_obj List returned by [fit_live_hook_survival()].
#' @param newdata Data frame of live or out-of-sample end-of-inning checkpoints.
#'
#' @return A `tibble::tibble` with columns `p_hook_next`, `e_rem_bf`,
#'   `csw_post`, `k_post`, `whiff_post`, `mu_rem`, and `theta_rem`.
#' @export
predict_live_hook_survival <- function(fit_obj, newdata) {
  req_fit <- c("fit_hook", "fit_rem_bf", "fit_k_rem", "theta_rem")
  if (!is.list(fit_obj) || !all(req_fit %in% names(fit_obj))) {
    stop("`fit_obj` must be a fitted object returned by fit_live_hook_survival().", call. = FALSE)
  }
  req_cols <- c(
    "mu_so", "dyn_csw", "dyn_k", "inning", "pitches_so_far", "bf_so_far",
    "is_tto2p", "k_so_far", "bb_so_far", "csw_so_far", "runs_allowed_so_far",
    "pitches_in_cur_inn", "runs_in_cur_inn", "bb_in_cur_inn",
    "score_diff", "abs_score_diff", "dv_ff", "dv_ff_in_game",
    "dspin_ff", "dext_ff", "drel_drift"
  )
  miss <- setdiff(req_cols, names(newdata))
  if (length(miss) > 0L) {
    stop(sprintf("`newdata` missing required columns: %s", paste(miss, collapse = ", ")), call. = FALSE)
  }
  use_bp <- isTRUE(fit_obj$used_bullpen)
  if (use_bp) {
    miss_bp <- setdiff(c("bp_pitches_3d", "bp_pitches_7d"), names(newdata))
    if (length(miss_bp) > 0L) {
      stop(sprintf("`newdata` missing bullpen columns required by `fit_obj`: %s", paste(miss_bp, collapse = ", ")), call. = FALSE)
    }
  }
  use_whiff <- isTRUE(fit_obj$used_whiff)
  if (use_whiff) {
    miss_w <- setdiff(c("dyn_whiff", "whiff_so_far"), names(newdata))
    if (length(miss_w) > 0L) {
      stop(sprintf("`newdata` missing whiff columns required by `fit_obj`: %s", paste(miss_w, collapse = ", ")), call. = FALSE)
    }
  }
  use_next3 <- isTRUE(fit_obj$used_next3)
  if (use_next3 && !("next3_k_prior" %in% names(newdata))) {
    stop("`newdata` missing `next3_k_prior` column required by `fit_obj`.", call. = FALSE)
  }

  train_inns <- if (!is.null(fit_obj$train_inns)) fit_obj$train_inns else as.integer(levels(fit_obj$fit_k_rem$model$inn_f))
  m_csw   <- if (!is.null(fit_obj$m_csw))   fit_obj$m_csw   else 40.0
  m_k     <- if (!is.null(fit_obj$m_k))     fit_obj$m_k     else 20.0
  m_whiff <- if (!is.null(fit_obj$m_whiff)) fit_obj$m_whiff else 40.0

  d <- prepare_live_survival_features(
    newdata,
    train_inns = train_inns,
    m_csw = m_csw,
    m_k = m_k,
    m_whiff = m_whiff,
    use_bp = use_bp,
    use_whiff = use_whiff,
    use_next3 = use_next3
  )

  d$p_hook_next  <- pmin(pmax(as.numeric(stats::predict(fit_obj$fit_hook, newdata = d, type = "response")), 1e-4), 1 - 1e-4)
  d$e_rem_bf     <- pmax(as.numeric(stats::predict(fit_obj$fit_rem_bf, newdata = d, type = "response")), 0.25)
  d$log_e_rem_bf <- log(d$e_rem_bf)
  mu_rem         <- pmax(as.numeric(stats::predict(fit_obj$fit_k_rem, newdata = d, type = "response")), 1e-4)

  tibble::tibble(
    p_hook_next = d$p_hook_next,
    e_rem_bf    = d$e_rem_bf,
    csw_post    = d$csw_post,
    k_post      = d$k_post,
    whiff_post  = d$whiff_post,
    mu_rem      = mu_rem,
    theta_rem   = rep(as.numeric(fit_obj$theta_rem), nrow(d))
  )
}

utils::globalVariables(".data")

#' Compute Strictly Causal Rolling 3-Day & 7-Day Team Bullpen Workload
#'
#' Aggregates non-starting (relief) pitcher workload from pitch-level live
#' telemetry joined to the MLB schedule, computing strictly causal `d < t`
#' rolling 3-day and 7-day bullpen pitch counts and appearance counts for the
#' pitching team in each `(game_pk, half_inning)`.
#'
#' @param pitches_df Data frame of pitch-level telemetry with `game_pk`,
#'   `game_date`, `pitcher_id`, `half_inning`, `at_bat_index`, `pitch_number`.
#' @param schedule_df Data frame with `game_pk`, `teams_home_team_id`, and
#'   `teams_away_team_id`.
#'
#' @return A `tibble::tibble` keyed by `(game_pk, game_date, half_inning, team_id)`
#'   with `bp_pitches_3d`, `bp_pitches_7d`, `bp_apps_3d`, and `bp_heavy_apps_3d`.
#' @export
bullpen_workload_features <- function(pitches_df, schedule_df) {
  req_p <- c("game_pk", "game_date", "pitcher_id", "half_inning", "at_bat_index", "pitch_number")
  miss_p <- setdiff(req_p, names(pitches_df))
  if (length(miss_p) > 0L) {
    stop(sprintf("`pitches_df` missing required columns: %s", paste(miss_p, collapse = ", ")), call. = FALSE)
  }
  req_s <- c("game_pk", "teams_home_team_id", "teams_away_team_id")
  miss_s <- setdiff(req_s, names(schedule_df))
  if (length(miss_s) > 0L) {
    stop(sprintf("`schedule_df` missing required columns: %s", paste(miss_s, collapse = ", ")), call. = FALSE)
  }

  p <- as.data.frame(pitches_df[, req_p, drop = FALSE])
  p$game_pk <- as.integer(p$game_pk)
  p$game_date <- as.Date(p$game_date)
  p$pitcher_id <- as.integer(p$pitcher_id)
  p$half_inning <- tolower(as.character(p$half_inning))
  if (anyNA(p$game_pk) || anyNA(p$game_date) || anyNA(p$pitcher_id)) {
    stop("`pitches_df` contains NA values in `game_pk`, `game_date`, or `pitcher_id`.", call. = FALSE)
  }
  if (nrow(p) == 0L) {
    return(tibble::tibble(
      game_pk = integer(), game_date = as.Date(character()),
      half_inning = character(), team_id = integer(),
      bp_pitches_3d = numeric(), bp_pitches_7d = numeric(),
      bp_apps_3d = numeric(), bp_heavy_apps_3d = numeric()
    ))
  }

  sched <- unique(data.frame(
    game_pk = as.integer(schedule_df$game_pk),
    home_team_id = as.integer(schedule_df$teams_home_team_id),
    away_team_id = as.integer(schedule_df$teams_away_team_id)
  ))
  sched <- sched[!duplicated(sched$game_pk), , drop = FALSE]

  p <- dplyr::inner_join(p, sched, by = "game_pk")
  if (nrow(p) == 0L) {
    return(tibble::tibble(
      game_pk = integer(), game_date = as.Date(character()),
      half_inning = character(), team_id = integer(),
      bp_pitches_3d = numeric(), bp_pitches_7d = numeric(),
      bp_apps_3d = numeric(), bp_heavy_apps_3d = numeric()
    ))
  }
  # Top of inning -> home team pitching; bottom of inning -> away team pitching
  p$team_id <- ifelse(p$half_inning == "top", p$home_team_id, p$away_team_id)

  # Identify starting pitcher per (game_pk, half_inning) by earliest (at_bat_index, pitch_number)
  ord <- order(p$game_pk, p$half_inning, p$at_bat_index, p$pitch_number, na.last = TRUE)
  p <- p[ord, , drop = FALSE]
  gh_key <- paste(p$game_pk, p$half_inning, sep = "_")
  first_idx <- !duplicated(gh_key)
  starters <- data.frame(
    game_pk = p$game_pk[first_idx],
    half_inning = p$half_inning[first_idx],
    starter_id = p$pitcher_id[first_idx],
    stringsAsFactors = FALSE
  )

  # All unique (game_pk, game_date, half_inning, team_id) keys to score
  keys <- unique(p[, c("game_pk", "game_date", "half_inning", "team_id"), drop = FALSE])

  # Relief appearances strictly exclude the starting pitcher
  p <- dplyr::left_join(p, starters, by = c("game_pk", "half_inning"))
  rel <- p[p$pitcher_id != p$starter_id, , drop = FALSE]

  if (nrow(rel) == 0L) {
    keys$bp_pitches_3d <- 0.0
    keys$bp_pitches_7d <- 0.0
    keys$bp_apps_3d <- 0.0
    keys$bp_heavy_apps_3d <- 0.0
    return(tibble::as_tibble(keys))
  }

  # Relief outing pitch counts per (team_id, game_date, game_pk, pitcher_id)
  outings <- dplyr::summarise(
    dplyr::group_by(rel, .data$team_id, .data$game_date, .data$game_pk, .data$pitcher_id),
    n_p = dplyr::n(),
    .groups = "drop"
  )
  daily_bp <- dplyr::summarise(
    dplyr::group_by(outings, .data$team_id, .data$game_date),
    day_p = as.numeric(sum(.data$n_p)),
    day_apps = as.numeric(dplyr::n()),
    day_heavy = as.numeric(sum(.data$n_p >= 25L)),
    .groups = "drop"
  )

  # Strict PIT d < t rolling 3-day and 7-day lookup per (team_id, game_date)
  target_td <- unique(keys[, c("team_id", "game_date"), drop = FALSE])
  target_td$bp_pitches_3d <- 0.0
  target_td$bp_pitches_7d <- 0.0
  target_td$bp_apps_3d <- 0.0
  target_td$bp_heavy_apps_3d <- 0.0

  teams <- unique(target_td$team_id)
  for (tm in teams) {
    idx_t <- which(target_td$team_id == tm)
    sub_b <- daily_bp[daily_bp$team_id == tm, , drop = FALSE]
    if (nrow(sub_b) == 0L) next
    b_dates <- as.integer(sub_b$game_date)
    t_dates <- as.integer(target_td$game_date[idx_t])
    for (j in seq_along(idx_t)) {
      dt <- t_dates[j]
      diff_d <- dt - b_dates
      in_3d <- diff_d >= 1L & diff_d <= 3L
      in_7d <- diff_d >= 1L & diff_d <= 7L
      if (any(in_3d)) {
        target_td$bp_pitches_3d[idx_t[j]]    <- sum(sub_b$day_p[in_3d])
        target_td$bp_apps_3d[idx_t[j]]       <- sum(sub_b$day_apps[in_3d])
        target_td$bp_heavy_apps_3d[idx_t[j]] <- sum(sub_b$day_heavy[in_3d])
      }
      if (any(in_7d)) {
        target_td$bp_pitches_7d[idx_t[j]] <- sum(sub_b$day_p[in_7d])
      }
    }
  }

  out <- dplyr::left_join(keys, target_td, by = c("team_id", "game_date"))
  tibble::as_tibble(out)
}


# Inning-ending baserunning plays get their own at_bat_index in the MLB feed, but the
# batter's plate appearance continues next inning, so they must not advance the lineup.
lineup_is_non_pa_event <- function(pa_event_type) {
  grepl("^(caught_stealing|pickoff|stolen_base|wild_pitch|passed_ball|balk|other_advance|defensive_indiff)",
        if (is.null(pa_event_type)) character() else pa_event_type)
}

# Zero-pitch plate appearances (automatic intentional walks) are missing from pitch
# telemetry. Each game's at_bat_index counts every play, so a gap with the same
# (inning, half_inning) on both sides is a missing PA in that half. Gaps at a
# half-inning boundary are skipped: they are as often a zero-pitch inning-ending
# pickoff (not a PA) as a leadoff intentional walk.
# `last_pa_rows`: one row per PA-ending pitch with game_pk, game_date, half_inning,
# inning, at_bat_index. Returns one row per missing PA, at_bat_index = the missing index.
lineup_zero_pitch_pa_gaps <- function(last_pa_rows) {
  empty <- data.frame(game_pk = integer(), game_date = as.Date(character()), half_inning = character(),
                      inning = integer(), at_bat_index = numeric(), stringsAsFactors = FALSE)
  if (nrow(last_pa_rows) == 0L) return(empty)
  x <- last_pa_rows[, c("game_pk", "game_date", "half_inning", "inning", "at_bat_index"), drop = FALSE]
  x$at_bat_index <- as.numeric(x$at_bat_index)
  x <- x[!duplicated(x[, c("game_pk", "at_bat_index")]), , drop = FALSE]
  x <- x[order(x$game_pk, x$at_bat_index), , drop = FALSE]
  n <- nrow(x)
  if (n < 2L) return(empty)
  prev <- seq_len(n - 1L)
  nxt <- prev + 1L
  gap <- x$at_bat_index[nxt] - x$at_bat_index[prev] - 1
  keep <- x$game_pk[nxt] == x$game_pk[prev] & gap >= 1 &
    x$inning[nxt] == x$inning[prev] & x$half_inning[nxt] == x$half_inning[prev]
  if (!any(keep)) return(empty)
  idx <- nxt[keep]
  reps <- as.integer(gap[keep])
  out <- x[rep(idx, reps), , drop = FALSE]
  # Place each missing PA at its own index, before the PA that follows the gap.
  out$at_bat_index <- out$at_bat_index - unlist(lapply(reps, function(r) rev(seq_len(r))))
  rownames(out) <- NULL
  out
}

#' Compute Strictly Causal Upcoming-3-Batters Lineup Pocket K-Rate Features
#'
#' Computes strictly causal (`d < t`) Empirical-Bayes batter strikeout-rate
#' priors (optionally seeded from prior-season Statcast PA/K totals) and
#' derives the opposing lineup's exact upcoming 3-batter strikeout propensity
#' (`next3_k_prior`) and observed lineup average (`lineup_k_prior`) at each
#' completed half-inning checkpoint using ONLY plate appearances with
#' `inning <= checkpoint` (zero future-inning lookahead; EXP-052 / ADR-050).
#'
#' @param pitches_df Data frame of pitch-level live telemetry with `game_pk`,
#'   `game_date`, `half_inning`, `inning`, `at_bat_index`, `pitch_number`,
#'   `batter_id`, `is_last_pitch_of_pa`, and `is_strikeout_pa`. Optional
#'   `pa_event_type`: inning-ending baserunning outs (caught stealing, pickoff)
#'   are then not counted as plate appearances. Zero-pitch intentional walks,
#'   absent from pitch telemetry, are inferred from gaps in `at_bat_index`
#'   within a half-inning and advance the lineup.
#' @param batter_seed_df Optional prior-season seed data frame with `batter_id`,
#'   `pa_seed`, and `k_seed` (e.g., 2025 Statcast totals).
#' @param batting_order_df Optional data.frame with columns `game_pk`,
#'   `half_inning` (`"top"`/`"bottom"`), `slot` (`1..9`), and `batter_id`
#'   (e.g., from [parse_mlb_live_feed_batting_order()]). When supplied, slots
#'   `1..9` are pre-populated with strictly causal batter K priors before
#'   Inning 1, unlocking exact `next3_k_prior` (`known_next3 = 1L`) starting at
#'   End of Inning 1; mid-game substitutions still overwrite their slot.
#' @param innings Integer vector of checkpoint innings (default `1:5`).
#' @param prior_pa Empirical-Bayes shrinkage pseudo-PA weight (default `100.0`).
#' @param league_k League-average strikeout rate prior (default `0.224`).
#'
#' @return A `tibble::tibble` keyed by `(game_pk, half_inning, inning)` with
#'   `lineup_k_prior`, `next3_k_prior`, and `known_next3` (`1L` when all 9
#'   batting-order slots have been observed causally, `0L` otherwise).
#' @export
lineup_pocket_k_features <- function(pitches_df,
                                     batter_seed_df = NULL,
                                     batting_order_df = NULL,
                                     innings = 1:5,
                                     prior_pa = 100.0,
                                     league_k = 0.224) {
  req_cols <- c(
    "game_pk", "game_date", "half_inning", "inning", "at_bat_index",
    "pitch_number", "batter_id", "is_last_pitch_of_pa", "is_strikeout_pa"
  )
  miss <- setdiff(req_cols, names(pitches_df))
  if (length(miss) > 0L) {
    stop(sprintf("`pitches_df` missing required columns: %s", paste(miss, collapse = ", ")), call. = FALSE)
  }
  if (!is.numeric(prior_pa) || length(prior_pa) != 1L || !is.finite(prior_pa) || prior_pa <= 0) {
    stop("`prior_pa` must be a single positive finite number.", call. = FALSE)
  }
  innings_int <- unique(as.integer(innings))
  if (length(innings_int) == 0L || anyNA(innings_int)) {
    stop("`innings` must be a non-empty integer vector with no NAs.", call. = FALSE)
  }

  empty_out <- tibble::tibble(
    game_pk = integer(), half_inning = character(), inning = integer(),
    lineup_k_prior = numeric(), next3_k_prior = numeric(), known_next3 = integer()
  )
  if (nrow(pitches_df) == 0L) return(empty_out)

  p <- as.data.frame(pitches_df[, req_cols, drop = FALSE])
  p$pa_event_type <- if ("pa_event_type" %in% names(pitches_df)) {
    as.character(pitches_df$pa_event_type)
  } else {
    NA_character_
  }
  p$game_pk <- as.integer(p$game_pk)
  p$game_date <- as.Date(p$game_date)
  p$half_inning <- tolower(as.character(p$half_inning))
  p$inning <- as.integer(p$inning)
  p$batter_id <- as.integer(p$batter_id)
  p <- p[isTRUE_vec(p$is_last_pitch_of_pa) & !is.na(p$batter_id) & !is.na(p$game_date), , drop = FALSE]
  if (nrow(p) == 0L) return(empty_out)

  # Zero-pitch PAs (automatic intentional walks) have no telemetry row; they show up as
  # gaps in the game-wide at_bat_index. Inning-ending baserunning outs (caught stealing,
  # pickoff) do have a row but are not PAs: the batter bats again next inning. Both
  # would otherwise shift every later lineup slot (4.6% -> 1.3% wrong next batter, 2026).
  phantom <- lineup_zero_pitch_pa_gaps(p)
  p <- p[!lineup_is_non_pa_event(p$pa_event_type), , drop = FALSE]
  if (nrow(p) == 0L) return(empty_out)

  # Strictly causal d < t batter K-rate prior
  p$is_k_int <- as.integer(isTRUE_vec(p$is_strikeout_pa))
  bat_day <- dplyr::summarise(
    dplyr::group_by(p, .data$batter_id, .data$game_date),
    pa = dplyr::n(),
    k = sum(.data$is_k_int, na.rm = TRUE),
    .groups = "drop"
  )
  bat_day <- bat_day[order(bat_day$batter_id, bat_day$game_date), , drop = FALSE]
  bat_day <- dplyr::mutate(
    dplyr::group_by(bat_day, .data$batter_id),
    cum_pa = cumsum(.data$pa) - .data$pa,
    cum_k  = cumsum(.data$k) - .data$k
  )
  bat_day <- dplyr::ungroup(bat_day)

  if (!is.null(batter_seed_df)) {
    req_seed <- c("batter_id", "pa_seed", "k_seed")
    miss_s <- setdiff(req_seed, names(batter_seed_df))
    if (length(miss_s) > 0L) {
      stop(sprintf("`batter_seed_df` missing required columns: %s", paste(miss_s, collapse = ", ")), call. = FALSE)
    }
    seed_clean <- unique(data.frame(
      batter_id = as.integer(batter_seed_df$batter_id),
      pa_seed   = as.numeric(batter_seed_df$pa_seed),
      k_seed    = as.numeric(batter_seed_df$k_seed)
    ))
    seed_clean <- seed_clean[!duplicated(seed_clean$batter_id), , drop = FALSE]
    bat_day <- dplyr::left_join(bat_day, seed_clean, by = "batter_id")
    bat_day$pa_seed <- ifelse(is.finite(bat_day$pa_seed), bat_day$pa_seed, 0.0)
    bat_day$k_seed  <- ifelse(is.finite(bat_day$k_seed),  bat_day$k_seed,  0.0)
  } else {
    bat_day$pa_seed <- 0.0
    bat_day$k_seed  <- 0.0
  }
  bat_day$batter_k_prior <- (bat_day$k_seed + bat_day$cum_k + prior_pa * league_k) /
                            (bat_day$pa_seed + bat_day$cum_pa + prior_pa)

  p_sub <- p[p$inning <= max(innings_int), , drop = FALSE]
  if (nrow(p_sub) == 0L) return(empty_out)
  p_sub <- dplyr::left_join(
    p_sub,
    bat_day[, c("batter_id", "game_date", "batter_k_prior"), drop = FALSE],
    by = c("batter_id", "game_date")
  )
  p_sub$batter_k_prior <- ifelse(is.finite(p_sub$batter_k_prior), p_sub$batter_k_prior, league_k)
  p_sub$is_phantom <- FALSE
  phantom <- phantom[phantom$inning <= max(innings_int), , drop = FALSE]
  if (nrow(phantom) > 0L) {
    p_sub <- dplyr::bind_rows(p_sub, data.frame(
      game_pk = phantom$game_pk, game_date = phantom$game_date, half_inning = phantom$half_inning,
      inning = phantom$inning, at_bat_index = phantom$at_bat_index, pitch_number = 0L,
      batter_k_prior = NA_real_, is_phantom = TRUE, stringsAsFactors = FALSE
    ))
  }
  p_sub <- p_sub[order(p_sub$game_pk, p_sub$half_inning, p_sub$at_bat_index, p_sub$pitch_number), , drop = FALSE]

  # Build optional pre-game batting-order slot map with strictly causal d < game_date priors
  bo_map <- NULL
  if (!is.null(batting_order_df)) {
    req_bo <- c("game_pk", "half_inning", "slot", "batter_id")
    miss_bo <- setdiff(req_bo, names(batting_order_df))
    if (length(miss_bo) > 0L) {
      stop(sprintf("`batting_order_df` missing required columns: %s", paste(miss_bo, collapse = ", ")), call. = FALSE)
    }
    if (nrow(batting_order_df) > 0L) {
      bo <- data.frame(
        game_pk     = as.integer(batting_order_df$game_pk),
        half_inning = tolower(as.character(batting_order_df$half_inning)),
        slot        = as.integer(batting_order_df$slot),
        batter_id   = as.integer(batting_order_df$batter_id),
        stringsAsFactors = FALSE
      )
      bo <- bo[!is.na(bo$game_pk) & !is.na(bo$slot) & bo$slot >= 1L & bo$slot <= 9L & !is.na(bo$batter_id), , drop = FALSE]
      bo <- bo[!duplicated(paste(bo$game_pk, bo$half_inning, bo$slot, sep = "_")), , drop = FALSE]
      if (nrow(bo) > 0L) {
        g_dates <- unique(p_sub[, c("game_pk", "half_inning", "game_date"), drop = FALSE])
        g_dates <- g_dates[!duplicated(paste(g_dates$game_pk, g_dates$half_inning, sep = "_")), , drop = FALSE]
        bo <- dplyr::inner_join(bo, g_dates, by = c("game_pk", "half_inning"))
        if (nrow(bo) > 0L) {
          seed_lookup <- if (!is.null(batter_seed_df)) {
            sc <- data.frame(
              batter_id = as.integer(batter_seed_df$batter_id),
              pa_seed   = as.numeric(batter_seed_df$pa_seed),
              k_seed    = as.numeric(batter_seed_df$k_seed)
            )
            sc[!duplicated(sc$batter_id), , drop = FALSE]
          } else {
            data.frame(batter_id = integer(), pa_seed = numeric(), k_seed = numeric())
          }
          bo_u <- unique(bo[, c("batter_id", "game_date"), drop = FALSE])
          bo_u <- dplyr::left_join(bo_u, seed_lookup, by = "batter_id")
          bo_u$pa_seed <- ifelse(is.finite(bo_u$pa_seed), bo_u$pa_seed, 0.0)
          bo_u$k_seed  <- ifelse(is.finite(bo_u$k_seed),  bo_u$k_seed,  0.0)
          bd_by_id <- split(bat_day[, c("game_date", "pa", "k", "cum_pa", "cum_k"), drop = FALSE], bat_day$batter_id)
          bo_u$prior_k <- vapply(seq_len(nrow(bo_u)), function(idx) {
            bid <- as.character(bo_u$batter_id[idx])
            gd  <- bo_u$game_date[idx]
            bd  <- bd_by_id[[bid]]
            c_pa <- 0.0
            c_k  <- 0.0
            if (!is.null(bd)) {
              eq <- which(bd$game_date == gd)
              if (length(eq) > 0L) {
                c_pa <- bd$cum_pa[eq[1L]]
                c_k  <- bd$cum_k[eq[1L]]
              } else {
                prev <- which(bd$game_date < gd)
                if (length(prev) > 0L) {
                  last_i <- prev[length(prev)]
                  c_pa <- bd$cum_pa[last_i] + bd$pa[last_i]
                  c_k  <- bd$cum_k[last_i]  + bd$k[last_i]
                }
              }
            }
            (bo_u$k_seed[idx] + c_k + prior_pa * league_k) /
              (bo_u$pa_seed[idx] + c_pa + prior_pa)
          }, numeric(1L))
          bo <- dplyr::left_join(bo, bo_u[, c("batter_id", "game_date", "prior_k"), drop = FALSE],
                                 by = c("batter_id", "game_date"))
          bo$prior_k <- ifelse(is.finite(bo$prior_k), bo$prior_k, league_k)
          bo_map <- split(bo[, c("slot", "prior_k"), drop = FALSE],
                          paste(bo$game_pk, bo$half_inning, sep = "_"))
        }
      }
    }
  }

  key_vec <- paste(p_sub$game_pk, p_sub$half_inning, sep = "_")
  sp_list <- split(p_sub[, c("game_pk", "half_inning", "inning", "batter_k_prior", "is_phantom"), drop = FALSE], key_vec)

  out_list <- lapply(names(sp_list), function(k_nm) {
    sub <- sp_list[[k_nm]]
    n_rows <- nrow(sub)
    slots <- ((seq_len(n_rows) - 1L) %% 9L) + 1L
    inns <- sort(unique(sub$inning))
    res_i <- vector("list", length(inns))
    slot_k <- rep(NA_real_, 9L)
    if (!is.null(bo_map) && !is.null(bo_map[[k_nm]])) {
      bm <- bo_map[[k_nm]]
      slot_k[bm$slot] <- bm$prior_k
    }
    ptr <- 1L
    for (j in seq_along(inns)) {
      inn_cur <- inns[j]
      while (ptr <= n_rows && sub$inning[ptr] <= inn_cur) {
        if (!sub$is_phantom[ptr]) {
          slot_k[slots[ptr]] <- sub$batter_k_prior[ptr]
        } else if (!is.finite(slot_k[slots[ptr]])) {
          # Unknown intentionally walked batter on the first time through: league rate.
          slot_k[slots[ptr]] <- league_k
        }
        ptr <- ptr + 1L
      }
      n_obs <- ptr - 1L
      vk <- slot_k[is.finite(slot_k)]
      lu_k <- if (length(vk) > 0L) mean(vk) else league_k
      if (all(is.finite(slot_k))) {
        n3_k <- mean(slot_k[((n_obs + 0:2) %% 9L) + 1L])
        kn <- 1L
      } else {
        n3_k <- lu_k
        kn <- 0L
      }
      if (inn_cur %in% innings_int) {
        res_i[[j]] <- data.frame(
          game_pk        = sub$game_pk[1L],
          half_inning    = sub$half_inning[1L],
          inning         = inn_cur,
          lineup_k_prior = lu_k,
          next3_k_prior  = n3_k,
          known_next3    = kn,
          stringsAsFactors = FALSE
        )
      }
    }
    res_i <- Filter(Negate(is.null), res_i)
    if (length(res_i) == 0L) NULL else do.call(rbind, res_i)
  })
  tibble::as_tibble(dplyr::bind_rows(out_list))
}


#' Normalize Pitcher Name to ASCII Alphanumeric Join Key
#'
#' Canonical pitcher-name normalization helper shared across live Kalshi
#' market matching and historical replay pipelines (Release #10).
#'
#' @param x Character vector of pitcher names.
#' @return Lowercase ASCII alphanumeric character vector.
#' @export
normalize_pitcher_key <- function(x) {
  ascii <- iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  ascii <- ifelse(is.na(ascii), as.character(x), ascii)
  gsub("[^a-z0-9]", "", tolower(ascii))
}

#' Apply Causal Pre-2026 Inning-Specific September Remaining-K Calibration
#'
#' Implements the EXP-056 (ADR-054) pre-2026 (2024-2025, N = 45,470 checkpoints)
#' causal September roster-expansion remaining-strikeout calibration. Defaults
#' to `enabled = FALSE` (production M4_Base unchanged) and is a strict no-op
#' outside September/October (`month < 9`).
#'
#' @param mu_rem Numeric vector of predicted remaining strikeouts (non-negative).
#' @param inning Integer vector of completed innings (1..5).
#' @param game_date Date (or ISO character) vector of game dates.
#' @param enabled Logical scalar; if `FALSE`, returns `mu_rem` unchanged.
#' @param shifts Named numeric vector of log-rate shifts keyed by inning `"1"`..`"5"`.
#' @return Numeric vector of calibrated remaining-strikeout means.
#' @export
apply_september_k_calibration <- function(
  mu_rem,
  inning,
  game_date,
  enabled = FALSE,
  shifts = c("1" = 0.0148, "2" = -0.00529, "3" = -0.0139, "4" = -0.0362, "5" = -0.0614)
) {
  mu_rem <- as.numeric(mu_rem)
  if (any(!is.finite(mu_rem)) || any(mu_rem < 0)) {
    stop("apply_september_k_calibration(): mu_rem must be finite and non-negative.", call. = FALSE)
  }
  n <- length(mu_rem)
  if (length(inning) != n || length(game_date) != n) {
    stop("apply_september_k_calibration(): mu_rem, inning, and game_date must have identical length.", call. = FALSE)
  }
  if (!isTRUE(enabled) || n == 0L) {
    return(mu_rem)
  }
  gd <- as.Date(game_date)
  if (any(is.na(gd))) {
    stop("apply_september_k_calibration(): game_date contains invalid/NA dates.", call. = FALSE)
  }
  is_sep <- as.integer(format(gd, "%m")) >= 9L
  inn_chr <- as.character(as.integer(inning))
  sh <- unname(shifts[inn_chr])
  sh[is.na(sh)] <- 0.0
  ifelse(is_sep, pmax(mu_rem * exp(sh), 0.05), mu_rem)
}

#' Score Live Pitches Through PitchNet Causal GRU (R -> Python Bridge)
#'
#' Serializes a live-game pitch data frame to a temporary CSV, invokes
#' `python3 -m python.pitchnet.score_live` with Ivy-Bridge-safe CPU flags
#' (`DNNL_MAX_CPU_ISA=AVX`, `ATEN_CPU_CAPABILITY=default`), and returns
#' strictly causal per-inning Feature Bus checkpoints as a tibble.
#'
#' @param live_pitches_df Data frame of live pitches (MLB Stats API or Statcast schema).
#' @param checkpoint_path Path to trained PitchNet `.pt` checkpoint.
#' @param repo_root Repository root containing `python/pitchnet/score_live.py`.
#' @param python_bin Path or name of Python 3 executable.
#' @param max_inning Maximum inning checkpoint to emit (default `5L`).
#' @return Tibble with columns `game_pk`, `pitcher_id`, `half_inning`, `inning`,
#'   `pn_n_pitches_cum`, `pn_csw_p_cum`, `pn_whiff_p_cum`, `pn_k_p_cum`,
#'   and `pn_csw_delta_inn`.
#' @export
score_live_pitchnet_checkpoints <- function(
  live_pitches_df,
  checkpoint_path = file.path(repo_root, "models", "pitchnet_v1.pt"),
  repo_root = default_lake(),
  python_bin = "python3",
  max_inning = 5L
) {
  if (!is.data.frame(live_pitches_df) || nrow(live_pitches_df) == 0L) {
    stop("score_live_pitchnet_checkpoints(): live_pitches_df must be a non-empty data.frame.", call. = FALSE)
  }
  if (!file.exists(checkpoint_path)) {
    stop(sprintf("score_live_pitchnet_checkpoints(): checkpoint not found at '%s'.", checkpoint_path), call. = FALSE)
  }
  checkpoint_abs <- normalizePath(checkpoint_path, mustWork = TRUE)
  scorer_py <- file.path(repo_root, "python", "pitchnet", "score_live.py")
  if (!file.exists(scorer_py)) {
    stop(sprintf("score_live_pitchnet_checkpoints(): scorer module not found at '%s'.", scorer_py), call. = FALSE)
  }

  in_csv  <- tempfile(pattern = "pitchnet_in_", fileext = ".csv")
  out_csv <- tempfile(pattern = "pitchnet_out_", fileext = ".csv")
  on.exit({
    if (file.exists(in_csv)) unlink(in_csv)
    if (file.exists(out_csv)) unlink(out_csv)
  }, add = TRUE)

  utils::write.csv(live_pitches_df, in_csv, row.names = FALSE, na = "")

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(repo_root)

  res <- system2(
    command = python_bin,
    args = c(
      "-m", "python.pitchnet.score_live",
      "--input", in_csv,
      "--output", out_csv,
      "--checkpoint", checkpoint_abs,
      "--max-inning", as.character(as.integer(max_inning))
    ),
    env = c("DNNL_MAX_CPU_ISA=AVX", "ATEN_CPU_CAPABILITY=default"),
    stdout = TRUE,
    stderr = TRUE
  )
  status <- attr(res, "status")
  if (!is.null(status) && status != 0L) {
    stop(sprintf("score_live_pitchnet_checkpoints(): python scorer failed (exit %d): %s",
                 status, paste(res, collapse = "
")), call. = FALSE)
  }
  if (!file.exists(out_csv)) {
    stop("score_live_pitchnet_checkpoints(): scorer completed without writing output CSV.", call. = FALSE)
  }
  out <- utils::read.csv(out_csv, stringsAsFactors = FALSE)
  tibble::tibble(
    game_pk          = as.integer(out$game_pk),
    pitcher_id       = as.integer(out$pitcher_id),
    half_inning      = as.character(out$half_inning),
    inning           = as.integer(out$inning),
    pn_n_pitches_cum = as.integer(out$pn_n_pitches_cum),
    pn_csw_p_cum     = as.numeric(out$pn_csw_p_cum),
    pn_whiff_p_cum   = as.numeric(out$pn_whiff_p_cum),
    pn_k_p_cum       = as.numeric(out$pn_k_p_cum),
    pn_csw_delta_inn = as.numeric(out$pn_csw_delta_inn)
  )
}

#' Score Live MLB Pitch Telemetry with Pure-ONNX PitchNet v2.1
#'
#' Invokes `python/pitchnet/score_live_v21.py` (pure `onnxruntime` + `numpy`,
#' zero PyTorch dependency) on live MLB Stats API or Statcast pitch rows to
#' emit strictly causal end-of-inning cumulative checkpoints matching Silver
#' `v_statcast_pitchnet_v21` (`EXP-071` / `ADR-070`).
#'
#' @param live_pitches_df Non-empty data.frame of pitch-level live telemetry.
#' @param onnx_path Path to `models/pitchnet_v21.onnx`.
#' @param meta_path Path to `models/pitchnet_v21_meta.json`.
#' @param repo_root Repository root containing `python/pitchnet/score_live_v21.py`.
#' @param python_bin Path or name of Python 3 executable (default `"python3"`).
#' @param max_inning Maximum inning checkpoint to emit (default `5L`).
#' @param batter_priors_path Optional path to a CSV of prior-season batter priors
#'   (`batter_id`, `bat_speed_prior`, `swing_length_prior`, `ev_prior`, `hardhit_prior`).
#'
#' @return A `tibble::tibble` with columns `game_pk`, `pitcher_id`,
#'   `half_inning`, `inning`, `pn21_n_cum`, `pn21_csw_cum`, `pn21_whiff_cum`,
#'   `pn21_k_cum`, `pn21_ewoba_cum`, `pn21_ent_cum`, and `pn21_csw_delta_inn`.
#' @export
score_live_pitchnet_v21_checkpoints <- function(
  live_pitches_df,
  onnx_path = file.path(repo_root, "models", "pitchnet_v21.onnx"),
  meta_path = file.path(repo_root, "models", "pitchnet_v21_meta.json"),
  repo_root = default_lake(),
  python_bin = "python3",
  max_inning = 5L,
  batter_priors_path = NULL
) {
  if (!is.data.frame(live_pitches_df) || nrow(live_pitches_df) == 0L) {
    stop("score_live_pitchnet_v21_checkpoints(): live_pitches_df must be a non-empty data.frame.", call. = FALSE)
  }
  if (!file.exists(onnx_path)) {
    stop(sprintf("score_live_pitchnet_v21_checkpoints(): ONNX model not found at '%s'.", onnx_path), call. = FALSE)
  }
  if (!file.exists(meta_path)) {
    stop(sprintf("score_live_pitchnet_v21_checkpoints(): metadata JSON not found at '%s'.", meta_path), call. = FALSE)
  }
  onnx_abs <- normalizePath(onnx_path, mustWork = TRUE)
  meta_abs <- normalizePath(meta_path, mustWork = TRUE)
  scorer_py <- file.path(repo_root, "python", "pitchnet", "score_live_v21.py")
  if (!file.exists(scorer_py)) {
    stop(sprintf("score_live_pitchnet_v21_checkpoints(): scorer module not found at '%s'.", scorer_py), call. = FALSE)
  }

  in_csv  <- tempfile(pattern = "pitchnet_v21_in_", fileext = ".csv")
  out_csv <- tempfile(pattern = "pitchnet_v21_out_", fileext = ".csv")
  on.exit({
    if (file.exists(in_csv)) unlink(in_csv)
    if (file.exists(out_csv)) unlink(out_csv)
  }, add = TRUE)

  utils::write.csv(live_pitches_df, in_csv, row.names = FALSE, na = "")

  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  setwd(repo_root)

  py_args <- c(
    "-m", "python.pitchnet.score_live_v21",
    "--input", in_csv,
    "--output", out_csv,
    "--onnx", onnx_abs,
    "--meta", meta_abs,
    "--max-inning", as.character(as.integer(max_inning))
  )
  if (!is.null(batter_priors_path)) {
    if (!file.exists(batter_priors_path)) {
      stop(sprintf("score_live_pitchnet_v21_checkpoints(): batter_priors_path not found at '%s'.", batter_priors_path), call. = FALSE)
    }
    py_args <- c(py_args, "--batter-priors", normalizePath(batter_priors_path, mustWork = TRUE))
  }

  res <- system2(
    command = python_bin,
    args = py_args,
    stdout = TRUE,
    stderr = TRUE
  )
  status <- attr(res, "status")
  if (!is.null(status) && status != 0L) {
    stop(sprintf("score_live_pitchnet_v21_checkpoints(): python scorer failed (exit %d): %s",
                 status, paste(res, collapse = "\n")), call. = FALSE)
  }
  if (!file.exists(out_csv)) {
    stop("score_live_pitchnet_v21_checkpoints(): scorer completed without writing output CSV.", call. = FALSE)
  }
  out <- utils::read.csv(out_csv, stringsAsFactors = FALSE)
  tibble::tibble(
    game_pk               = as.integer(out$game_pk),
    pitcher_id            = as.integer(out$pitcher_id),
    half_inning           = as.character(out$half_inning),
    inning                = as.integer(out$inning),
    pn21_n_cum            = as.integer(out$pn21_n_cum),
    pn21_csw_cum          = as.numeric(out$pn21_csw_cum),
    pn21_csw_marginal_cum = as.numeric(out$pn21_csw_marginal_cum),
    pn21_whiff_cum        = as.numeric(out$pn21_whiff_cum),
    pn21_k_cum            = as.numeric(out$pn21_k_cum),
    pn21_ewoba_cum        = as.numeric(out$pn21_ewoba_cum),
    pn21_ent_cum          = as.numeric(out$pn21_ent_cum),
    pn21_csw_delta_inn    = as.numeric(out$pn21_csw_delta_inn)
  )
}
