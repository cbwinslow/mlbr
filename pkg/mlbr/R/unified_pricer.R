# unified_pricer.R - Unified 5-Tier MLB Game & Market Slate Pricer (mlbr v0.4.2)

#' Strictly Causal Online Empirical-Bayes Run-Environment Multiplier
#'
#' Computes a shrinkage-stabilized run-environment drift multiplier from
#' strictly prior (`d < game_date`) MLB regular-season game totals (`EXP-037`
#' principle). Maps the shrunk run-scoring ratio to a sub-linear hit/HR rate
#' multiplier (`ratio^rate_exponent`) suitable for scaling `SimConfig`
#' `park_hr_factor` and `park_hit_factor` inside `GameSimulator` (`c99-v4.0`).
#'
#' @param obs_runs_vec Numeric vector of realized total runs per game from
#'   strictly prior games in the current season (`d < game_date`). May be empty.
#' @param prior_runs_per_game Numeric scalar prior baseline runs per game
#'   (e.g., `8.31` from prior-season simulator mean, default `8.50`).
#' @param prior_games Positive numeric scalar Empirical-Bayes prior weight in
#'   equivalent games (default `250`, preventing April small-sample overreaction).
#' @param rate_exponent Positive numeric scalar mapping run-ratio to per-PA
#'   hit/HR rate multiplier (default `0.55`, since runs scale super-linearly
#'   with base-runner/HR rates).
#' @param clip Numeric length-2 vector `c(lo, hi)` clamping the returned
#'   multiplier (default `c(0.88, 1.15)`).
#' @return A list with `run_ratio`, `rate_mult`, `n_obs`, and `shrunk_rpg`.
#' @export
mlbr_run_env_mult <- function(obs_runs_vec = numeric(0),
                              prior_runs_per_game = 8.50,
                              prior_games = 250,
                              rate_exponent = 0.55,
                              clip = c(0.88, 1.15)) {
  if (!is.numeric(prior_runs_per_game) || length(prior_runs_per_game) != 1L ||
      !is.finite(prior_runs_per_game) || prior_runs_per_game <= 0) {
    stop("mlbr_run_env_mult(): `prior_runs_per_game` must be a single positive finite number.", call. = FALSE)
  }
  if (!is.numeric(prior_games) || length(prior_games) != 1L ||
      !is.finite(prior_games) || prior_games <= 0) {
    stop("mlbr_run_env_mult(): `prior_games` must be a single positive finite number.", call. = FALSE)
  }
  if (!is.numeric(rate_exponent) || length(rate_exponent) != 1L ||
      !is.finite(rate_exponent) || rate_exponent <= 0) {
    stop("mlbr_run_env_mult(): `rate_exponent` must be a single positive finite number.", call. = FALSE)
  }
  if (!is.numeric(clip) || length(clip) != 2L || any(!is.finite(clip)) || clip[1] <= 0 || clip[1] >= clip[2]) {
    stop("mlbr_run_env_mult(): `clip` must be length-2 positive finite bounds with lo < hi.", call. = FALSE)
  }
  obs <- as.numeric(obs_runs_vec)
  obs <- obs[is.finite(obs) & obs >= 0]
  n_obs <- length(obs)
  shrunk_rpg <- (prior_games * prior_runs_per_game + sum(obs)) / (prior_games + n_obs)
  run_ratio <- shrunk_rpg / prior_runs_per_game
  rate_mult <- min(max(run_ratio^rate_exponent, clip[1]), clip[2])
  list(
    run_ratio = run_ratio,
    rate_mult = rate_mult,
    n_obs = n_obs,
    shrunk_rpg = shrunk_rpg
  )
}

#' Unified 5-Tier MLB Game & Prediction-Market Slate Pricer
#'
#' Synergizes all 5 tiers of `mlbr` into a single coherent daily pricing table:
#' Tier 1/2 (`PitcherProfile` & `LineupSpec`, plus optional `EXP-078` `S2`
#' biomechanical skill-cliff risk), Tier 3 (park factors, orthogonal OAA defense,
#' and causal `run_env_mult` drift), Tier 4 (`c99-v4.0` `GameSimulator` +
#' `ADR-069` logistic temperature calibration), and Tier 5 (coherent ML, F5,
#' Totals, Starter K, Starter Outs/IP, and optional Fractional Kelly sizing).
#'
#' @param games Non-empty list of game specification lists (same contract as
#'   [mlbr_simulate_slate()], plus optional `home_sp_s2_risk`, `away_sp_s2_risk`,
#'   `p_mkt_home`, and `p_mkt_away`).
#' @param n_sims Optional integer overriding `g$config@n_sims`.
#' @param cores Integer >= 1 parallel worker count (default `1L`).
#' @param total_line Numeric full-game total line (default `8.5`).
#' @param f5_line Numeric F5 total line (default `4.5`).
#' @param k_threshold Integer starter K threshold (default `6L` = Over 5.5 K).
#' @param outs_threshold Integer starter outs threshold (default `16L` = Over 15.5 outs).
#' @param run_env_mult Positive numeric hit/HR multiplier from
#'   [mlbr_run_env_mult()] (default `1.0`).
#' @param hfa_logit Numeric `ADR-069` HFA logit shift (default `0.138`).
#' @param beta_temp Positive numeric `ADR-069` temperature slope (default `0.7140`).
#' @param kelly_fraction Numeric fractional Kelly multiplier in `(0, 1]` (default `0.25`).
#' @param max_stake Numeric per-market bankroll cap in `(0, 0.25]` (default `0.03`).
#' @return A `tibble` with coherent Tier-4 probabilities and Tier-5 edge/Kelly columns.
#' @export
mlbr_price_game_slate <- function(games,
                                  n_sims = NULL,
                                  cores = 1L,
                                  total_line = 8.5,
                                  f5_line = 4.5,
                                  k_threshold = 6L,
                                  outs_threshold = 16L,
                                  run_env_mult = 1.0,
                                  hfa_logit = 0.138,
                                  beta_temp = 0.7140,
                                  kelly_fraction = 0.25,
                                  max_stake = 0.03) {
  if (!is.list(games) || length(games) == 0L) {
    stop("mlbr_price_game_slate(): `games` must be a non-empty list of game specs.", call. = FALSE)
  }
  if (!is.numeric(run_env_mult) || length(run_env_mult) != 1L || !is.finite(run_env_mult) || run_env_mult <= 0) {
    stop("mlbr_price_game_slate(): `run_env_mult` must be a single positive finite number.", call. = FALSE)
  }
  if (!is.numeric(kelly_fraction) || length(kelly_fraction) != 1L || !is.finite(kelly_fraction) ||
      kelly_fraction <= 0 || kelly_fraction > 1) {
    stop("mlbr_price_game_slate(): `kelly_fraction` must be in (0, 1].", call. = FALSE)
  }
  if (!is.numeric(max_stake) || length(max_stake) != 1L || !is.finite(max_stake) ||
      max_stake <= 0 || max_stake > 0.25) {
    stop("mlbr_price_game_slate(): `max_stake` must be in (0, 0.25].", call. = FALSE)
  }

  kelly_bin <- function(p_model, p_mkt) {
    if (is.na(p_mkt) || !is.finite(p_mkt) || p_mkt <= 0.01 || p_mkt >= 0.99) return(NA_real_)
    edge <- p_model - p_mkt
    if (edge <= 0) return(0.0)
    f_full <- edge / (1.0 - p_mkt)
    min(max(kelly_fraction * f_full, 0.0), max_stake)
  }

  run_one <- function(g) {
    req <- c("game_id", "away_sp", "home_sp", "away_bp", "home_bp",
             "away_lineup", "home_lineup", "config")
    miss <- setdiff(req, names(g))
    if (length(miss) > 0L) {
      stop(sprintf("mlbr_price_game_slate(): game spec missing fields: %s",
                   paste(miss, collapse = ", ")), call. = FALSE)
    }
    cfg <- g$config
    if (abs(run_env_mult - 1.0) > 1e-12) {
      cfg <- SimConfig(
        n_sims = cfg@n_sims, seed = cfg@seed,
        park_hr_factor = cfg@park_hr_factor * run_env_mult,
        park_k_factor = cfg@park_k_factor,
        park_hit_factor = cfg@park_hit_factor * run_env_mult,
        platoon_k_shift = cfg@platoon_k_shift,
        platoon_hr_shift = cfg@platoon_hr_shift,
        extra_innings_ghost = cfg@extra_innings_ghost,
        propagate_uncertainty = cfg@propagate_uncertainty,
        tto_fatigue = cfg@tto_fatigue,
        home_def_factor = cfg@home_def_factor,
        away_def_factor = cfg@away_def_factor,
        home_hfa_mult = cfg@home_hfa_mult,
        sim_mode = cfg@sim_mode,
        leverage_bullpen = cfg@leverage_bullpen,
        league_rates = cfg@league_rates
      )
    }
    res <- GameSimulator$new(
      away_sp = g$away_sp, home_sp = g$home_sp,
      away_bp = g$away_bp, home_bp = g$home_bp,
      away_lineup = g$away_lineup, home_lineup = g$home_lineup,
      config = cfg
    )$simulate(n_sims = n_sims)

    p_home_cal <- mlbr_calibrate_sim_probs(res$p_home_win, hfa_logit = hfa_logit, beta_temp = beta_temp)
    p_away_cal <- 1.0 - p_home_cal
    p_mkt_h <- if (!is.null(g$p_mkt_home)) as.numeric(g$p_mkt_home) else NA_real_
    p_mkt_a <- if (!is.null(g$p_mkt_away)) as.numeric(g$p_mkt_away) else NA_real_
    h_s2 <- if (!is.null(g$home_sp_s2_risk)) as.numeric(g$home_sp_s2_risk) else NA_real_
    a_s2 <- if (!is.null(g$away_sp_s2_risk)) as.numeric(g$away_sp_s2_risk) else NA_real_

    tibble::tibble(
      game_id = as.character(g$game_id),
      engine_version = as.character(res$sim_engine_version),
      away_team = res$away_team,
      home_team = res$home_team,
      p_home_win_raw = res$p_home_win,
      p_home_win_cal = p_home_cal,
      p_home_f5 = res$p_home_f5,
      p_tie_f5 = res$p_tie_f5,
      mean_total = res$mean_total,
      sd_total = res$sd_total,
      p_over_total = mean(res$draws$total_runs > total_line),
      mean_f5_total = res$mean_f5_total,
      p_over_f5 = mean(res$draws$f5_total > f5_line),
      mean_home_sp_k = res$mean_home_sp_k,
      p_home_k_ge = mean(res$draws$home_sp_k >= k_threshold),
      mean_home_sp_outs = res$mean_home_sp_outs,
      p_home_outs_ge = mean(res$draws$home_sp_outs >= outs_threshold),
      mean_home_sp_pitches = res$mean_home_sp_pitches,
      home_sp_s2_risk = h_s2,
      mean_away_sp_k = res$mean_away_sp_k,
      p_away_k_ge = mean(res$draws$away_sp_k >= k_threshold),
      mean_away_sp_outs = res$mean_away_sp_outs,
      p_away_outs_ge = mean(res$draws$away_sp_outs >= outs_threshold),
      mean_away_sp_pitches = res$mean_away_sp_pitches,
      away_sp_s2_risk = a_s2,
      edge_home_ml = if (is.na(p_mkt_h)) NA_real_ else p_home_cal - p_mkt_h,
      kelly_home_ml = kelly_bin(p_home_cal, p_mkt_h),
      edge_away_ml = if (is.na(p_mkt_a)) NA_real_ else p_away_cal - p_mkt_a,
      kelly_away_ml = kelly_bin(p_away_cal, p_mkt_a)
    )
  }

  cores <- as.integer(cores)
  use_mc <- cores > 1L && .Platform$OS.type != "windows" && length(games) > 1L
  rows <- if (use_mc) {
    parallel::mclapply(games, run_one, mc.cores = min(cores, length(games)))
  } else {
    lapply(games, run_one)
  }
  bad <- vapply(rows, function(x) is.null(x) || inherits(x, "try-error"), logical(1L))
  if (any(bad)) stop(sprintf("mlbr_price_game_slate(): worker failure on game %d.", which(bad)[1L]), call. = FALSE)
  dplyr::bind_rows(rows)
}
