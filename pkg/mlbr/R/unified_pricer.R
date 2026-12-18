# unified_pricer.R - Unified 5-Tier MLB Game & Market Slate Pricer (mlbr v0.4.4)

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

#' Anytime-Valid Shafer E-Value Betting Test (Test Martingale)
#'
#' Implements Shafer (2021) *"Testing by Betting"* (`W3159808052`) for
#' continuous, peek-proof evaluation of prediction-market alpha. Given realized
#' binary contract outcomes \eqn{y_t \in \{0, 1\}}, implied market prices
#' \eqn{p_t \in (0, 1)}, and per-bet bankroll fractions \eqn{f_t \in [0, 1)},
#' computes the wealth process (test martingale)
#' \deqn{E_T = \prod_{t=1}^{T} \left(1 + f_t \frac{y_t - p_t}{p_t}\right).}
#' Under the efficient-market null \eqn{H_0: E[y_t | F_{t-1}] \le p_t},
#' \eqn{E_t} is a non-negative supermartingale with \eqn{E[E_\tau] \le 1} at
#' any stopping time \eqn{\tau}, so Ville's inequality guarantees
#' \eqn{P_{H_0}(\sup_t E_t \ge 1/\alpha) \le \alpha} without multiple-testing
#' inflation from daily peeking.
#'
#' @param outcomes Numeric or logical vector of binary contract settlements
#'   (`0`/`1` or `FALSE`/`TRUE`).
#' @param p_mkt Numeric vector of implied market prices strictly in `(0, 1)`
#'   matching `outcomes` in length.
#' @param stakes Optional numeric vector of per-bet bankroll fractions in
#'   `[0, 1)`. Defaults to `rep(lambda_bet, length(outcomes))`.
#' @param lambda_bet Default fractional stake in `(0, 1)` used when `stakes`
#'   is `NULL` (default `0.05`, i.e., 5% bankroll per bet).
#' @return A list with `e_value`, `max_e_value`, `anytime_p`, `log_wealth`,
#'   `n_bets`, `n_wins`, and `e_trajectory`.
#' @export
mlbr_evalue_betting_test <- function(outcomes,
                                     p_mkt,
                                     stakes = NULL,
                                     lambda_bet = 0.05) {
  if (is.logical(outcomes)) outcomes <- as.numeric(outcomes)
  if (!is.numeric(outcomes) || length(outcomes) == 0L || any(!is.finite(outcomes)) ||
      any(!(outcomes %in% c(0, 1)))) {
    stop("mlbr_evalue_betting_test(): `outcomes` must be a non-empty binary (0/1) vector.", call. = FALSE)
  }
  if (!is.numeric(p_mkt) || length(p_mkt) != length(outcomes) || any(!is.finite(p_mkt)) ||
      any(p_mkt <= 0 | p_mkt >= 1)) {
    stop("mlbr_evalue_betting_test(): `p_mkt` must match `outcomes` length and lie strictly in (0, 1).", call. = FALSE)
  }
  if (is.null(stakes)) {
    if (!is.numeric(lambda_bet) || length(lambda_bet) != 1L || !is.finite(lambda_bet) ||
        lambda_bet <= 0 || lambda_bet >= 1) {
      stop("mlbr_evalue_betting_test(): `lambda_bet` must be a single number strictly in (0, 1).", call. = FALSE)
    }
    f_vec <- rep(as.numeric(lambda_bet), length(outcomes))
  } else {
    f_vec <- as.numeric(stakes)
    if (length(f_vec) != length(outcomes) || any(!is.finite(f_vec)) || any(f_vec < 0 | f_vec >= 1)) {
      stop("mlbr_evalue_betting_test(): `stakes` must match `outcomes` length and lie in [0, 1).", call. = FALSE)
    }
  }

  factors <- 1.0 + f_vec * (outcomes - p_mkt) / p_mkt
  log_traj <- cumsum(log(factors))
  e_traj <- exp(log_traj)
  max_e <- max(1.0, max(e_traj))
  list(
    e_value = e_traj[length(e_traj)],
    max_e_value = max_e,
    anytime_p = min(1.0, 1.0 / max_e),
    log_wealth = log_traj[length(log_traj)],
    n_bets = as.integer(sum(f_vec > 0)),
    n_wins = as.integer(sum(outcomes[f_vec > 0] == 1)),
    e_trajectory = e_traj
  )
}

#' Start/Game-Clustered Linear Composite Shafer Martingale E-Value Test
#'
#' Computes an anytime-valid Shafer betting martingale (`ADR-085`) when multiple
#' simultaneously settled or correlated contracts share the same underlying
#' event cluster (e.g., multiple strike rungs of the same pitcher-start or
#' ML/Total/Prop legs of the same game). Within each cluster \eqn{c}, individual
#' net relative returns are aggregated linearly with normalized non-negative
#' weights \eqn{\sum_{i \in c} w_i = 1} and total per-cluster bankroll fraction
#' \eqn{f \in (0, 1)}:
#' \deqn{M_c = 1 + f \sum_{i \in c} w_i \frac{y_i - p_i}{p_i}, \qquad E_T^{\text{clus}} = \prod_{c=1}^{C} M_c.}
#' By linearity of expectation, \eqn{E[M_c \mid F_{c-1}] \le 1} under the
#' efficient-market null regardless of arbitrary within-cluster correlation,
#' preserving Ville's inequality across independent clusters.
#'
#' @param outcomes Numeric or logical vector of binary contract settlements (`0`/`1`).
#' @param p_mkt Numeric vector of executable market entry costs strictly in `(0, 1)`.
#' @param cluster_id Vector identifying independent event clusters (e.g.,
#'   `paste(game_pk, sp_mlbam)` or `game_pk`), ordered chronologically (or
#'   ordered by `time_order` when supplied).
#' @param lambda_bet Total fractional bankroll risk per cluster in `(0, 1)`
#'   (default `0.02`, matching `ADR-045`).
#' @param weights Optional non-negative within-cluster weights matching
#'   `outcomes` (normalized to sum to 1 within each cluster; defaults to equal
#'   weights `1 / m_c`).
#' @param time_order Optional sortable vector (e.g., `game_date` or timestamp)
#'   used to order clusters chronologically by their earliest observation.
#' @return A list with `e_value`, `max_e_value`, `anytime_p`, `log_wealth`,
#'   `n_clusters`, `n_bets`, `mean_bets_per_cluster`, `cluster_ids`, and
#'   `e_trajectory`.
#' @export
mlbr_clustered_evalue_test <- function(outcomes,
                                       p_mkt,
                                       cluster_id,
                                       lambda_bet = 0.02,
                                       weights = NULL,
                                       time_order = NULL) {
  if (is.logical(outcomes)) outcomes <- as.numeric(outcomes)
  n <- length(outcomes)
  if (!is.numeric(outcomes) || n == 0L || any(!is.finite(outcomes)) || any(!(outcomes %in% c(0, 1)))) {
    stop("mlbr_clustered_evalue_test(): `outcomes` must be a non-empty binary (0/1) vector.", call. = FALSE)
  }
  if (!is.numeric(p_mkt) || length(p_mkt) != n || any(!is.finite(p_mkt)) || any(p_mkt <= 0 | p_mkt >= 1)) {
    stop("mlbr_clustered_evalue_test(): `p_mkt` must match `outcomes` and lie strictly in (0, 1).", call. = FALSE)
  }
  if (length(cluster_id) != n || any(is.na(cluster_id))) {
    stop("mlbr_clustered_evalue_test(): `cluster_id` must match `outcomes` with no NAs.", call. = FALSE)
  }
  if (!is.numeric(lambda_bet) || length(lambda_bet) != 1L || !is.finite(lambda_bet) ||
      lambda_bet <= 0 || lambda_bet >= 1) {
    stop("mlbr_clustered_evalue_test(): `lambda_bet` must be a single number strictly in (0, 1).", call. = FALSE)
  }
  if (is.null(weights)) {
    w_vec <- rep(1.0, n)
  } else {
    w_vec <- as.numeric(weights)
    if (length(w_vec) != n || any(!is.finite(w_vec)) || any(w_vec < 0)) {
      stop("mlbr_clustered_evalue_test(): `weights` must be finite and non-negative.", call. = FALSE)
    }
  }
  if (!is.null(time_order)) {
    if (length(time_order) != n || any(is.na(time_order))) {
      stop("mlbr_clustered_evalue_test(): `time_order` must match `outcomes` with no NAs.", call. = FALSE)
    }
    ord <- order(time_order)
    outcomes <- outcomes[ord]
    p_mkt <- p_mkt[ord]
    cluster_id <- cluster_id[ord]
    w_vec <- w_vec[ord]
  }

  cid_chr <- as.character(cluster_id)
  u_cid <- unique(cid_chr)
  idx_list <- split(seq_len(n), factor(cid_chr, levels = u_cid))
  rel_ret <- (outcomes - p_mkt) / p_mkt

  m_fac <- vapply(idx_list, function(ii) {
    wi <- w_vec[ii]
    sw <- sum(wi)
    if (sw <= 0) return(1.0)
    wn <- wi / sw
    max(1.0 + lambda_bet * sum(wn * rel_ret[ii]), 1e-12)
  }, numeric(1L))

  log_traj <- cumsum(log(m_fac))
  e_traj <- exp(log_traj)
  max_e <- max(1.0, max(e_traj))
  list(
    e_value = unname(e_traj[length(e_traj)]),
    max_e_value = unname(max_e),
    anytime_p = unname(min(1.0, 1.0 / max_e)),
    log_wealth = unname(log_traj[length(log_traj)]),
    n_clusters = as.integer(length(u_cid)),
    n_bets = as.integer(n),
    mean_bets_per_cluster = n / length(u_cid),
    cluster_ids = u_cid,
    e_trajectory = unname(e_traj)
  )
}

#' Correlation-Adjusted Multi-Market Kelly Portfolio Sizing
#'
#' Adjusts independent fractional Kelly stakes `f_ind` across multiple markets
#' within the same game (e.g., Moneyline, Total, Starter K, Starter Outs) using
#' their empirical outcome correlation matrix `corr_mat` (Xing et al. 2025,
#' `W4408875977`). Positive correlations deflate overlapping stakes via
#' \deqn{d_j = \frac{1}{\sum_{k \in A} \max(0, C_{j,k}) \cdot (f_k / f_j)},}
#' preventing accidental multi-counting of the same pitcher or game-script
#' bet while leaving uncorrelated or negatively correlated (hedged) bets
#' unpenalized, and enforces an overall `max_game_exposure` cap.
#'
#' @param f_ind Numeric vector of individual non-negative Kelly stakes (`NA`
#'   entries represent unpriced markets and are preserved as `NA`).
#' @param corr_mat Square numeric correlation matrix with dimensions
#'   `length(f_ind) x length(f_ind)`. Non-finite off-diagonals are treated as `0`.
#' @param max_game_exposure Positive numeric scalar capping total combined
#'   bankroll exposure across all active markets in a single game (default `0.06`).
#' @return Numeric vector of correlation-adjusted Kelly stakes matching `f_ind`.
#' @export
mlbr_correlated_kelly <- function(f_ind, corr_mat, max_game_exposure = 0.06) {
  if (!is.numeric(f_ind) || length(f_ind) == 0L) {
    stop("mlbr_correlated_kelly(): `f_ind` must be a non-empty numeric vector.", call. = FALSE)
  }
  n <- length(f_ind)
  if (!is.matrix(corr_mat) || !is.numeric(corr_mat) || nrow(corr_mat) != n || ncol(corr_mat) != n) {
    stop("mlbr_correlated_kelly(): `corr_mat` must be an n x n numeric matrix matching `f_ind`.", call. = FALSE)
  }
  if (!is.numeric(max_game_exposure) || length(max_game_exposure) != 1L ||
      !is.finite(max_game_exposure) || max_game_exposure <= 0 || max_game_exposure > 1) {
    stop("mlbr_correlated_kelly(): `max_game_exposure` must be in (0, 1].", call. = FALSE)
  }
  if (any(is.finite(f_ind) & f_ind < 0)) {
    stop("mlbr_correlated_kelly(): `f_ind` stakes must be non-negative.", call. = FALSE)
  }

  out <- f_ind
  active <- which(is.finite(f_ind) & f_ind > 0)
  if (length(active) == 0L) return(out)

  C_pos <- corr_mat[active, active, drop = FALSE]
  C_pos[!is.finite(C_pos)] <- 0.0
  C_pos <- pmax(pmin(C_pos, 1.0), 0.0)
  diag(C_pos) <- 1.0

  f_act <- f_ind[active]
  # Effective correlated overlap denominator for each active market j
  overlap <- as.numeric(C_pos %*% f_act) / f_act
  f_adj <- f_act / pmax(overlap, 1.0)

  tot <- sum(f_adj)
  if (tot > max_game_exposure) {
    f_adj <- f_adj * (max_game_exposure / tot)
  }
  out[active] <- f_adj
  out
}

#' Unified 5-Tier MLB Game & Prediction-Market Slate Pricer
#'
#' Synergizes all 5 tiers of `mlbr` into a single coherent daily pricing table:
#' Tier 1/2 (`PitcherProfile` & `LineupSpec`, plus optional `EXP-078` `S2`
#' biomechanical skill-cliff risk), Tier 3 (park factors, orthogonal OAA defense,
#' and causal `run_env_mult` drift), Tier 4 (`c99-v4.0` `GameSimulator` +
#' `ADR-069` logistic temperature calibration), and Tier 5 (coherent ML, F5,
#' Totals, Starter K, Starter Outs/IP, Uncertainty-Aware Kelly shrinkage per
#' Metel 2018 / Polson 2026, and Correlated Multi-Market Kelly portfolio sizing
#' per Xing et al. 2025).
#'
#' @param games Non-empty list of game specification lists (same contract as
#'   [mlbr_simulate_slate()], plus optional `home_sp_s2_risk`, `away_sp_s2_risk`,
#'   `epistemic_se`, `p_mkt_home`, `p_mkt_away`, `p_mkt_over`,
#'   `p_mkt_home_k_over`, `p_mkt_away_k_over`, `p_mkt_home_outs_over`,
#'   `p_mkt_away_outs_over`).
#' @param n_sims Optional integer overriding `g$config@n_sims`.
#' @param cores Integer >= 1 parallel worker count (default `1L`).
#' @param total_line Numeric full-game total line (default `8.5`).
#' @param f5_line Numeric F5 total line (default `4.5`).
#' @param k_threshold Integer starter K threshold (default `6L` = Over 5.5 K).
#' @param outs_threshold Integer starter outs threshold (default `16L` = Over 15.5 outs).
#' @param run_env_mult Positive numeric hit/HR multiplier from
#'   `mlbr_run_env_mult()` (default `1.0`).
#' @param hfa_logit Numeric `ADR-069` HFA logit shift (default `0.138`).
#' @param beta_temp Positive numeric `ADR-069` temperature slope (default `0.7140`).
#' @param kelly_fraction Numeric fractional Kelly multiplier in `(0, 1]` (default `0.25`).
#' @param max_stake Numeric per-market bankroll cap in `(0, 0.25]` (default `0.03`).
#' @param uncertainty_shrink Logical; if `TRUE` (default), shrinks raw Kelly
#'   stakes by `edge^2 / (edge^2 + mc_var + epistemic_se^2)` throttling noisy
#'   small-sample or high-epistemic-uncertainty edges.
#' @param epistemic_se Non-negative numeric default epistemic probability SE
#'   added in quadrature with Monte Carlo SE inside `uncertainty_shrink`
#'   (default `0.0`; overridable per game via `g$epistemic_se`).
#' @param correlate_markets Logical; if `TRUE` (default), applies
#'   `mlbr_correlated_kelly()` using the empirical outcome correlation matrix
#'   from `res$draws` to prevent over-betting correlated same-game markets.
#' @param max_game_exposure Positive numeric cap on total combined Kelly
#'   exposure per game (default `0.06`).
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
                                  max_stake = 0.03,
                                  uncertainty_shrink = TRUE,
                                  epistemic_se = 0.0,
                                  correlate_markets = TRUE,
                                  max_game_exposure = 0.06) {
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
  if (!is.logical(uncertainty_shrink) || length(uncertainty_shrink) != 1L || is.na(uncertainty_shrink)) {
    stop("mlbr_price_game_slate(): `uncertainty_shrink` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.numeric(epistemic_se) || length(epistemic_se) != 1L || !is.finite(epistemic_se) || epistemic_se < 0) {
    stop("mlbr_price_game_slate(): `epistemic_se` must be a single non-negative finite number.", call. = FALSE)
  }
  if (!is.logical(correlate_markets) || length(correlate_markets) != 1L || is.na(correlate_markets)) {
    stop("mlbr_price_game_slate(): `correlate_markets` must be TRUE or FALSE.", call. = FALSE)
  }
  if (!is.numeric(max_game_exposure) || length(max_game_exposure) != 1L ||
      !is.finite(max_game_exposure) || max_game_exposure <= 0 || max_game_exposure > 1) {
    stop("mlbr_price_game_slate(): `max_game_exposure` must be in (0, 1].", call. = FALSE)
  }

  kelly_bin <- function(p_model, p_mkt, n_draws, ep_se) {
    if (is.na(p_mkt) || !is.finite(p_mkt) || p_mkt <= 0.01 || p_mkt >= 0.99) return(NA_real_)
    edge <- p_model - p_mkt
    if (edge <= 0) return(0.0)
    f_full <- edge / (1.0 - p_mkt)
    shrink <- 1.0
    if (uncertainty_shrink) {
      mc_var <- max(p_model * (1.0 - p_model), 1e-12) / max(as.numeric(n_draws), 1.0)
      tot_var <- mc_var + ep_se * ep_se
      shrink <- (edge * edge) / (edge * edge + tot_var)
    }
    min(max(kelly_fraction * shrink * f_full, 0.0), max_stake)
  }

  safe_cor <- function(mat) {
    k <- ncol(mat)
    cm <- diag(1.0, k)
    sds <- apply(mat, 2L, stats::sd)
    ok <- which(is.finite(sds) & sds > 0)
    if (length(ok) >= 2L) {
      cm[ok, ok] <- stats::cor(mat[, ok, drop = FALSE])
    }
    cm
  }

  opt_num <- function(g, nm, default = NA_real_) {
    v <- g[[nm]]
    if (is.null(v)) default else as.numeric(v)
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

    draws <- res$draws
    n_draws <- nrow(draws)
    ep_se <- opt_num(g, "epistemic_se", default = epistemic_se)
    if (!is.finite(ep_se) || ep_se < 0) ep_se <- epistemic_se

    p_home_cal <- mlbr_calibrate_sim_probs(res$p_home_win, hfa_logit = hfa_logit, beta_temp = beta_temp)
    p_away_cal <- 1.0 - p_home_cal
    y_home_win <- as.numeric(draws$home_runs > draws$away_runs)
    y_away_win <- 1.0 - y_home_win
    y_over_tot <- as.numeric(draws$total_runs > total_line)
    y_home_k   <- as.numeric(draws$home_sp_k >= k_threshold)
    y_away_k   <- as.numeric(draws$away_sp_k >= k_threshold)
    y_home_out <- as.numeric(draws$home_sp_outs >= outs_threshold)
    y_away_out <- as.numeric(draws$away_sp_outs >= outs_threshold)

    p_over_tot <- mean(y_over_tot)
    p_home_k <- mean(y_home_k)
    p_away_k <- mean(y_away_k)
    p_home_outs <- mean(y_home_out)
    p_away_outs <- mean(y_away_out)

    p_mkt_h <- opt_num(g, "p_mkt_home")
    p_mkt_a <- opt_num(g, "p_mkt_away")
    p_mkt_ov <- opt_num(g, "p_mkt_over")
    p_mkt_hk <- opt_num(g, "p_mkt_home_k_over")
    p_mkt_ak <- opt_num(g, "p_mkt_away_k_over")
    p_mkt_ho <- opt_num(g, "p_mkt_home_outs_over")
    p_mkt_ao <- opt_num(g, "p_mkt_away_outs_over")

    k_ind <- c(
      kelly_bin(p_home_cal, p_mkt_h, n_draws, ep_se),
      kelly_bin(p_away_cal, p_mkt_a, n_draws, ep_se),
      kelly_bin(p_over_tot, p_mkt_ov, n_draws, ep_se),
      kelly_bin(p_home_k, p_mkt_hk, n_draws, ep_se),
      kelly_bin(p_away_k, p_mkt_ak, n_draws, ep_se),
      kelly_bin(p_home_outs, p_mkt_ho, n_draws, ep_se),
      kelly_bin(p_away_outs, p_mkt_ao, n_draws, ep_se)
    )
    raw_exp <- sum(k_ind, na.rm = TRUE)
    if (correlate_markets) {
      y_mat <- cbind(y_home_win, y_away_win, y_over_tot, y_home_k, y_away_k, y_home_out, y_away_out)
      k_vec <- mlbr_correlated_kelly(k_ind, safe_cor(y_mat), max_game_exposure = max_game_exposure)
    } else {
      k_vec <- k_ind
    }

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
      p_over_total = p_over_tot,
      mean_f5_total = res$mean_f5_total,
      p_over_f5 = mean(draws$f5_total > f5_line),
      mean_home_sp_k = res$mean_home_sp_k,
      p_home_k_ge = p_home_k,
      mean_home_sp_outs = res$mean_home_sp_outs,
      p_home_outs_ge = p_home_outs,
      mean_home_sp_pitches = res$mean_home_sp_pitches,
      home_sp_s2_risk = opt_num(g, "home_sp_s2_risk"),
      mean_away_sp_k = res$mean_away_sp_k,
      p_away_k_ge = p_away_k,
      mean_away_sp_outs = res$mean_away_sp_outs,
      p_away_outs_ge = p_away_outs,
      mean_away_sp_pitches = res$mean_away_sp_pitches,
      away_sp_s2_risk = opt_num(g, "away_sp_s2_risk"),
      edge_home_ml = if (is.na(p_mkt_h)) NA_real_ else p_home_cal - p_mkt_h,
      kelly_home_ml = k_vec[1L],
      edge_away_ml = if (is.na(p_mkt_a)) NA_real_ else p_away_cal - p_mkt_a,
      kelly_away_ml = k_vec[2L],
      edge_over_total = if (is.na(p_mkt_ov)) NA_real_ else p_over_tot - p_mkt_ov,
      kelly_over_total = k_vec[3L],
      edge_home_k_over = if (is.na(p_mkt_hk)) NA_real_ else p_home_k - p_mkt_hk,
      kelly_home_k_over = k_vec[4L],
      edge_away_k_over = if (is.na(p_mkt_ak)) NA_real_ else p_away_k - p_mkt_ak,
      kelly_away_k_over = k_vec[5L],
      edge_home_outs_over = if (is.na(p_mkt_ho)) NA_real_ else p_home_outs - p_mkt_ho,
      kelly_home_outs_over = k_vec[6L],
      edge_away_outs_over = if (is.na(p_mkt_ao)) NA_real_ else p_away_outs - p_mkt_ao,
      kelly_away_outs_over = k_vec[7L],
      raw_kelly_exposure = raw_exp,
      total_kelly_exposure = sum(k_vec, na.rm = TRUE)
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


#' Fit an Inductive Venn-Abers Conformal Probability Calibrator
#'
#' Stores a strictly causal calibration set `(scores, labels)` for Inductive
#' Venn-Abers Prediction (Vovk & Petej 2014; Angelopoulos & Bates 2023
#' `c69aa191d8363c25`; Silva Filho et al. 2023 `a4147e40f8c78743`). Downstream
#' calls to [mlbr_venn_abers_predict()] compute exact distribution-free
#' multiprobability intervals `[p0, p1]` via isotonic regression (`stats::isoreg`),
#' enabling principled abstention whenever a prediction-market price falls inside
#' `[p0, p1]`.
#'
#' @param scores Numeric vector of uncalibrated model scores or raw probabilities
#'   from a strictly prior calibration split.
#' @param labels Binary numeric/logical vector of realized outcomes (`0`/`1`).
#' @param engine_version Optional character scalar recording the score generator
#'   version (e.g., `"c99-v4.0"`) so [mlbr_venn_abers_predict()] can fail fast on
#'   cross-generator exchangeability violations (`EXP-084`).
#' @return An S3 object of class `"mlbr_venn_abers"` containing sorted calibration
#'   scores, labels, and optional `engine_version`.
#' @export
mlbr_venn_abers_fit <- function(scores, labels, engine_version = NULL) {
  if (is.logical(labels)) labels <- as.numeric(labels)
  if (!is.numeric(scores) || length(scores) < 10L || any(!is.finite(scores))) {
    stop("mlbr_venn_abers_fit(): `scores` must be a finite numeric vector of length >= 10.", call. = FALSE)
  }
  if (!is.numeric(labels) || length(labels) != length(scores) || any(!is.finite(labels)) ||
      any(!(labels %in% c(0, 1)))) {
    stop("mlbr_venn_abers_fit(): `labels` must be a binary (0/1) vector matching `scores`.", call. = FALSE)
  }
  if (!is.null(engine_version) && (!is.character(engine_version) || length(engine_version) != 1L || !nzchar(engine_version))) {
    stop("mlbr_venn_abers_fit(): `engine_version` must be NULL or a single non-empty string.", call. = FALSE)
  }
  ord <- order(scores)
  structure(
    list(
      scores = as.numeric(scores[ord]),
      labels = as.numeric(labels[ord]),
      n_cal = length(scores),
      engine_version = engine_version
    ),
    class = "mlbr_venn_abers"
  )
}

#' Predict Venn-Abers Calibrated Probabilities, Conformal Intervals & Abstention
#'
#' For each new score \eqn{s^*}, fits two exact isotonic regressions
#' (`stats::isoreg`) over the calibration set augmented with `(s*, 0)` and
#' `(s*, 1)` to produce guaranteed finite-sample probability bounds `[p0, p1]`
#' and the canonical regularized Venn-Abers point estimate
#' \eqn{p_{\text{VA}} = p_1 / (1 - p_0 + p_1)}. When `p_mkt` is supplied,
#' abstains whenever \eqn{p_{\text{mkt}} \in [p_0, p_1]}.
#'
#' @param object An `"mlbr_venn_abers"` object from [mlbr_venn_abers_fit()].
#' @param newdata Numeric vector of new model scores to calibrate.
#' @param p_mkt Optional numeric vector of market prices in `(0, 1)` matching
#'   `newdata` to compute conformal abstention (`"YES"`, `"NO"`, or `"ABSTAIN"`).
#' @param round_digits Optional integer rounding precision for score deduplication
#'   to accelerate large slates (default `NULL` = exact unique scores).
#' @param expected_engine_version Optional character scalar verified against
#'   `object$engine_version`; raises an error on mismatch to prevent silent
#'   cross-generator calibration shift (`EXP-084`).
#' @return A `tibble` with `score`, `p0`, `p1`, `p_va`, `width` (plus `p_mkt`,
#'   `action`, and `guaranteed_edge` when `p_mkt` is provided).
#' @export
mlbr_venn_abers_predict <- function(object, newdata, p_mkt = NULL, round_digits = NULL,
                                    expected_engine_version = NULL) {
  if (!inherits(object, "mlbr_venn_abers")) {
    stop("mlbr_venn_abers_predict(): `object` must be an 'mlbr_venn_abers' object.", call. = FALSE)
  }
  if (!is.null(expected_engine_version)) {
    if (is.null(object$engine_version) || !identical(object$engine_version, expected_engine_version)) {
      stop(sprintf("mlbr_venn_abers_predict(): engine_version mismatch (calibrator='%s', expected='%s').",
                   as.character(object$engine_version %||% "NULL"), expected_engine_version), call. = FALSE)
    }
  }
  if (!is.numeric(newdata) || length(newdata) == 0L || any(!is.finite(newdata))) {
    stop("mlbr_venn_abers_predict(): `newdata` must be a non-empty finite numeric vector.", call. = FALSE)
  }
  if (!is.null(p_mkt)) {
    if (!is.numeric(p_mkt) || length(p_mkt) != length(newdata)) {
      stop("mlbr_venn_abers_predict(): `p_mkt` must be a numeric vector matching `newdata` length.", call. = FALSE)
    }
  }

  cal_s <- if (!is.null(round_digits)) round(object$scores, as.integer(round_digits)) else object$scores
  cal_y <- object$labels

  # Aggregate identical calibration scores into exact weighted PAVA blocks (O(m) vs O(n_cal))
  ord_c <- order(cal_s)
  cs <- cal_s[ord_c]
  cy <- cal_y[ord_c]
  is_new <- c(TRUE, diff(cs) > 0)
  grp <- cumsum(is_new)
  u_cal_s <- cs[is_new]
  u_cal_w <- as.numeric(tabulate(grp))
  u_cal_sy <- as.numeric(rowsum(cy, grp, reorder = FALSE))

  wpava_at <- function(sy, w, target_idx) {
    n <- length(sy)
    bs <- numeric(n)
    bw <- numeric(n)
    b_end <- integer(n)
    top <- 0L
    for (j in seq_len(n)) {
      top <- top + 1L
      bs[top] <- sy[j]
      bw[top] <- w[j]
      b_end[top] <- j
      while (top > 1L && (bs[top - 1L] / bw[top - 1L]) > (bs[top] / bw[top])) {
        bs[top - 1L] <- bs[top - 1L] + bs[top]
        bw[top - 1L] <- bw[top - 1L] + bw[top]
        b_end[top - 1L] <- b_end[top]
        top <- top - 1L
      }
    }
    k <- which(b_end[seq_len(top)] >= target_idx)[1L]
    bs[k] / bw[k]
  }

  eval_s <- if (!is.null(round_digits)) round(as.numeric(newdata), as.integer(round_digits)) else as.numeric(newdata)
  u_s <- unique(eval_s)
  n_u <- length(u_s)
  p0_u <- numeric(n_u)
  p1_u <- numeric(n_u)

  for (i in seq_len(n_u)) {
    sv <- u_s[i]
    pos_lo <- findInterval(sv, u_cal_s, left.open = TRUE)  # before ties -> conservative p0
    pos_hi <- findInterval(sv, u_cal_s, left.open = FALSE) # after ties  -> conservative p1

    sy0 <- append(u_cal_sy, 0.0, after = pos_lo)
    w0  <- append(u_cal_w,  1.0, after = pos_lo)
    p0_u[i] <- wpava_at(sy0, w0, pos_lo + 1L)

    sy1 <- append(u_cal_sy, 1.0, after = pos_hi)
    w1  <- append(u_cal_w,  1.0, after = pos_hi)
    p1_u[i] <- wpava_at(sy1, w1, pos_hi + 1L)
  }

  idx <- match(eval_s, u_s)
  p0 <- pmin(pmax(p0_u[idx], 0.0), 1.0)
  p1 <- pmin(pmax(p1_u[idx], p0), 1.0)
  p_va <- p1 / (1.0 - p0 + p1)

  out <- tibble::tibble(
    score = as.numeric(newdata),
    p0 = p0,
    p1 = p1,
    p_va = p_va,
    width = p1 - p0
  )

  if (!is.null(p_mkt)) {
    pm <- as.numeric(p_mkt)
    act <- ifelse(!is.finite(pm) | pm <= 0 | pm >= 1, NA_character_,
           ifelse(p0 > pm, "YES",
           ifelse(p1 < pm, "NO", "ABSTAIN")))
    gedge <- ifelse(act == "YES", p0 - pm,
             ifelse(act == "NO",  pm - p1, 0.0))
    out$p_mkt <- pm
    out$action <- act
    out$guaranteed_edge <- gedge
  }
  out
}


#' Fit a Cross-Venn-Abers (CVAP) Conformal Probability Calibrator
#'
#' Fits \eqn{K} fold-specific Inductive Venn-Abers calibrators (`mlbr_venn_abers`)
#' across stratified or user-supplied (e.g., date-clustered) folds (Vovk & Petej
#' 2014). Pooling across \eqn{K} folds via geometric-mean log-odds aggregation in
#' [mlbr_cvap_predict()] smooths single-split PAVA step variance while exposing
#' both average conformal bounds `[p0_mean, p1_mean]` and the conservative
#' cross-fold envelope `[p0_min, p1_max]`.
#'
#' @param scores Numeric vector of uncalibrated model scores or raw probabilities
#'   from a strictly prior calibration split.
#' @param labels Binary numeric/logical vector of realized outcomes (`0`/`1`).
#' @param k_folds Integer number of stratified folds (default `5L`, must be
#'   `>= 2L`). Ignored when `fold_id` is supplied.
#' @param fold_id Optional vector of fold assignments matching `scores` (e.g.,
#'   date-clustered folds so same-day games stay together). Must contain at least
#'   2 distinct folds, each with at least 10 observations.
#' @param seed Optional integer seed for deterministic stratified fold assignment
#'   when `fold_id` is `NULL` (default `42L`).
#' @param engine_version Optional character scalar recording the score generator
#'   version (e.g., `"c99-v4.0"`) so [mlbr_cvap_predict()] fails fast on
#'   cross-generator exchangeability violations.
#' @return An S3 object of class `"mlbr_cvap"` containing `folds` (a list of
#'   `"mlbr_venn_abers"` objects), `k_folds`, `n_cal`, and `engine_version`.
#' @export
mlbr_cvap_fit <- function(scores, labels, k_folds = 5L, fold_id = NULL,
                          seed = 42L, engine_version = NULL) {
  if (is.logical(labels)) labels <- as.numeric(labels)
  if (!is.numeric(scores) || length(scores) < 20L || any(!is.finite(scores))) {
    stop("mlbr_cvap_fit(): `scores` must be a finite numeric vector of length >= 20.", call. = FALSE)
  }
  if (!is.numeric(labels) || length(labels) != length(scores) || any(!is.finite(labels)) ||
      any(!(labels %in% c(0, 1)))) {
    stop("mlbr_cvap_fit(): `labels` must be a binary (0/1) vector matching `scores`.", call. = FALSE)
  }
  if (!is.null(engine_version) && (!is.character(engine_version) || length(engine_version) != 1L || !nzchar(engine_version))) {
    stop("mlbr_cvap_fit(): `engine_version` must be NULL or a single non-empty string.", call. = FALSE)
  }

  n <- length(scores)
  if (!is.null(fold_id)) {
    if (length(fold_id) != n || any(is.na(fold_id))) {
      stop("mlbr_cvap_fit(): `fold_id` must match `scores` length with no NAs.", call. = FALSE)
    }
    f_fac <- as.integer(factor(fold_id))
    k_use <- max(f_fac)
    if (k_use < 2L) {
      stop("mlbr_cvap_fit(): `fold_id` must contain at least 2 distinct folds.", call. = FALSE)
    }
  } else {
    k_use <- as.integer(k_folds)
    if (is.na(k_use) || k_use < 2L || n < 10L * k_use) {
      stop("mlbr_cvap_fit(): `k_folds` must be >= 2 with at least 10 observations per fold.", call. = FALSE)
    }
    f_fac <- integer(n)
    idx0 <- which(labels == 0)
    idx1 <- which(labels == 1)
    old_seed <- if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
      get(".Random.seed", envir = .GlobalEnv)
    } else {
      NULL
    }
    on.exit({
      if (is.null(old_seed)) {
        if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
          rm(".Random.seed", envir = .GlobalEnv)
        }
      } else {
        assign(".Random.seed", old_seed, envir = .GlobalEnv)
      }
    }, add = TRUE)
    if (!is.null(seed)) set.seed(as.integer(seed))
    if (length(idx0) > 0L) f_fac[sample(idx0)] <- rep(seq_len(k_use), length.out = length(idx0))
    if (length(idx1) > 0L) f_fac[sample(idx1)] <- rep(seq_len(k_use), length.out = length(idx1))
  }

  folds <- vector("list", k_use)
  for (k in seq_len(k_use)) {
    keep <- which(f_fac != k)
    if (length(keep) < 10L) {
      stop(sprintf("mlbr_cvap_fit(): fold %d leaves fewer than 10 calibration observations.", k), call. = FALSE)
    }
    folds[[k]] <- mlbr_venn_abers_fit(
      scores = scores[keep],
      labels = labels[keep],
      engine_version = engine_version
    )
  }

  structure(
    list(
      folds = folds,
      k_folds = k_use,
      n_cal = n,
      engine_version = engine_version
    ),
    class = "mlbr_cvap"
  )
}


#' Predict Cross-Venn-Abers (CVAP) Pooled Probabilities & Conformal Abstention
#'
#' Evaluates each of the \eqn{K} fold calibrators in an `"mlbr_cvap"` object and
#' aggregates them via the Vovk & Petej (2014) geometric-mean log-odds formula
#' \eqn{p_{\text{CVAP}} = \text{GM}(p_1) / (\text{GM}(1 - p_0) + \text{GM}(p_1))}.
#' Optionally computes market abstention actions using either the mean fold
#' interval (`"mean"`) or conservative cross-fold envelope (`"envelope"`).
#'
#' @param object An `"mlbr_cvap"` object from [mlbr_cvap_fit()].
#' @param newdata Numeric vector of new model scores to calibrate.
#' @param p_mkt Optional numeric vector of market prices in `(0, 1)` matching
#'   `newdata` to compute conformal abstention (`"YES"`, `"NO"`, or `"ABSTAIN"`).
#' @param margin Numeric safety margin (default `0.0`) added to `p_mkt` for YES
#'   and subtracted for NO when `p_mkt` is supplied.
#' @param bound Character scalar: `"mean"` (default) uses `[p0_mean, p1_mean]`
#'   for abstention; `"envelope"` uses the stricter `[p0_min, p1_max]`.
#' @param round_digits Optional integer rounding precision forwarded to
#'   [mlbr_venn_abers_predict()] to accelerate large slates.
#' @param expected_engine_version Optional character scalar verified against
#'   `object$engine_version`; raises an error on mismatch.
#' @return A `tibble` with `score`, `p0_mean`, `p1_mean`, `p0_min`, `p1_max`,
#'   `p_cvap`, `width`, `fold_sd` (plus `p_mkt`, `action`, and `guaranteed_edge`
#'   when `p_mkt` is provided).
#' @export
mlbr_cvap_predict <- function(object, newdata, p_mkt = NULL, margin = 0.0,
                              bound = c("mean", "envelope"), round_digits = NULL,
                              expected_engine_version = NULL) {
  if (!inherits(object, "mlbr_cvap")) {
    stop("mlbr_cvap_predict(): `object` must be an 'mlbr_cvap' object.", call. = FALSE)
  }
  bound <- match.arg(bound)
  if (!is.null(expected_engine_version)) {
    if (is.null(object$engine_version) || !identical(object$engine_version, expected_engine_version)) {
      stop(sprintf("mlbr_cvap_predict(): engine_version mismatch (calibrator='%s', expected='%s').",
                   as.character(object$engine_version %||% "NULL"), expected_engine_version), call. = FALSE)
    }
  }
  if (!is.numeric(margin) || length(margin) != 1L || !is.finite(margin) || margin < 0) {
    stop("mlbr_cvap_predict(): `margin` must be a single finite non-negative number.", call. = FALSE)
  }

  k_use <- object$k_folds
  n_new <- length(newdata)
  p0_mat <- matrix(NA_real_, nrow = n_new, ncol = k_use)
  p1_mat <- matrix(NA_real_, nrow = n_new, ncol = k_use)
  pva_mat <- matrix(NA_real_, nrow = n_new, ncol = k_use)

  for (k in seq_len(k_use)) {
    pr <- mlbr_venn_abers_predict(
      object$folds[[k]],
      newdata = newdata,
      round_digits = round_digits,
      expected_engine_version = expected_engine_version
    )
    p0_mat[, k] <- pr$p0
    p1_mat[, k] <- pr$p1
    pva_mat[, k] <- pr$p_va
  }

  eps <- 1e-12
  gm_p1 <- exp(rowMeans(log(pmax(p1_mat, eps))))
  gm_1mp0 <- exp(rowMeans(log(pmax(1.0 - p0_mat, eps))))
  p_cvap <- gm_p1 / (gm_1mp0 + gm_p1)

  p0_mean <- rowMeans(p0_mat)
  p1_mean <- rowMeans(p1_mat)
  p0_min <- apply(p0_mat, 1L, min)
  p1_max <- apply(p1_mat, 1L, max)
  fold_sd <- apply(pva_mat, 1L, stats::sd)

  out <- tibble::tibble(
    score = as.numeric(newdata),
    p0_mean = p0_mean,
    p1_mean = p1_mean,
    p0_min = p0_min,
    p1_max = p1_max,
    p_cvap = p_cvap,
    width = p1_mean - p0_mean,
    fold_sd = fold_sd
  )

  if (!is.null(p_mkt)) {
    if (!is.numeric(p_mkt) || length(p_mkt) != n_new) {
      stop("mlbr_cvap_predict(): `p_mkt` must be a numeric vector matching `newdata` length.", call. = FALSE)
    }
    pm <- as.numeric(p_mkt)
    lo <- if (bound == "mean") p0_mean else p0_min
    hi <- if (bound == "mean") p1_mean else p1_max
    act <- ifelse(!is.finite(pm) | pm <= 0 | pm >= 1, NA_character_,
           ifelse(lo > pm + margin, "YES",
           ifelse(hi < pm - margin, "NO", "ABSTAIN")))
    gedge <- ifelse(act == "YES", lo - pm,
             ifelse(act == "NO",  pm - hi, 0.0))
    out$p_mkt <- pm
    out$action <- act
    out$guaranteed_edge <- gedge
  }
  out
}


#' Fit a Variance-Stabilizing Transform (VST) Linear Model for Zero-Bounded Targets
#'
#' Fits an OLS regression on a transformed zero-bounded target \eqn{g(y)} using
#' `method = "raw"`, `"sqrt"` (Anscombe/square-root variance stabilization),
#' `"log"`, or `"log1p"`, and stores the exact training-set Jensen bias
#' correction factor (`resid_var` for `"sqrt"`, Duan's nonparametric smearing
#' estimator `mean(exp(e))` for `"log"` / `"log1p"`) so [mlbr_vst_predict()]
#' returns unbiased original-scale expectations (`EXP-088`).
#'
#' @param formula A model formula with a non-negative response on the LHS
#'   (strictly positive for `method = "log"`).
#' @param data A `data.frame` containing the training observations.
#' @param method Character scalar: one of `"sqrt"`, `"log"`, `"log1p"`, or `"raw"`.
#' @param weights Optional numeric vector of observation weights passed to [stats::lm()].
#' @return An S3 object of class `"mlbr_vst"` containing `fit`, `method`,
#'   `smear_factor`, `resid_var`, `response_name`, and `n_train`.
#' @export
mlbr_vst_fit <- function(formula, data, method = c("sqrt", "log", "log1p", "raw"), weights = NULL) {
  method <- match.arg(method)
  if (!inherits(formula, "formula")) {
    stop("mlbr_vst_fit(): `formula` must be a valid R formula.", call. = FALSE)
  }
  if (!is.data.frame(data) || nrow(data) < 10L) {
    stop("mlbr_vst_fit(): `data` must be a data.frame with at least 10 rows.", call. = FALSE)
  }
  mf <- stats::model.frame(formula, data = data, na.action = stats::na.omit)
  na_idx <- stats::na.action(mf)
  dat_fit <- if (is.null(na_idx)) data else data[-as.integer(na_idx), , drop = FALSE]
  y_raw <- stats::model.response(mf)
  if (!is.numeric(y_raw) || length(y_raw) < 10L || any(!is.finite(y_raw))) {
    stop("mlbr_vst_fit(): response must be finite numeric with >= 10 complete rows.", call. = FALSE)
  }
  if (method == "log" && any(y_raw <= 0)) {
    stop("mlbr_vst_fit(): `method = 'log'` requires strictly positive response values.", call. = FALSE)
  }
  if (method %in% c("sqrt", "log1p") && any(y_raw < 0)) {
    stop(sprintf("mlbr_vst_fit(): `method = '%s'` requires non-negative response values.", method), call. = FALSE)
  }

  resp_name <- as.character(formula[[2L]])
  y_tr <- switch(method,
    raw   = y_raw,
    sqrt  = sqrt(y_raw),
    log   = log(y_raw),
    log1p = log1p(y_raw)
  )
  dat_fit$.mlbr_vst_y <- y_tr
  f_tr <- stats::update(formula, .mlbr_vst_y ~ .)
  w_num <- if (is.null(weights)) {
    NULL
  } else {
    w_all <- as.numeric(weights)
    if (length(w_all) != nrow(data)) stop("mlbr_vst_fit(): `weights` must match `nrow(data)`.", call. = FALSE)
    if (is.null(na_idx)) w_all else w_all[-as.integer(na_idx)]
  }
  fit <- if (is.null(w_num)) {
    stats::lm(f_tr, data = dat_fit)
  } else {
    do.call(stats::lm, list(formula = f_tr, data = dat_fit, weights = w_num))
  }
  res <- stats::residuals(fit)
  df_res <- max(as.numeric(fit$df.residual), 1.0)
  if (is.null(w_num)) {
    smear_val <- if (method %in% c("log", "log1p")) mean(exp(res)) else 1.0
    rvar_val  <- sum(res^2) / df_res
  } else {
    wn <- w_num / sum(w_num)
    smear_val <- if (method %in% c("log", "log1p")) sum(wn * exp(res)) else 1.0
    rvar_val  <- sum(wn * res^2) * (length(res) / df_res)
  }
  structure(
    list(
      fit = fit,
      method = method,
      smear_factor = smear_val,
      resid_var = rvar_val,
      response_name = resp_name,
      n_train = length(res)
    ),
    class = "mlbr_vst"
  )
}


#' Predict Original-Scale Expectations from a Variance-Stabilizing Transform Model
#'
#' Back-transforms predictions from an `"mlbr_vst"` object to the original target
#' scale with exact Jensen bias correction:
#' - `"sqrt"`: \eqn{\hat{y} = \max(\hat{\mu}, 0)^2 + \hat{\sigma}_e^2}
#' - `"log"`: \eqn{\hat{y} = \exp(\hat{\mu}) \cdot \overline{\exp(e)}} (Duan smearing)
#' - `"log1p"`: \eqn{\hat{y} = \max(\exp(\hat{\mu}) \cdot \overline{\exp(e)} - 1, 0)}
#' - `"raw"`: \eqn{\hat{y} = \hat{\mu}}
#'
#' @param object An `"mlbr_vst"` object from [mlbr_vst_fit()].
#' @param newdata A `data.frame` of new observations to score.
#' @return Numeric vector of original-scale predictions.
#' @export
mlbr_vst_predict <- function(object, newdata) {
  if (!inherits(object, "mlbr_vst")) {
    stop("mlbr_vst_predict(): `object` must be an 'mlbr_vst' object.", call. = FALSE)
  }
  eta <- as.numeric(stats::predict(object$fit, newdata = newdata))
  switch(object$method,
    raw   = eta,
    sqrt  = pmax(eta, 0.0)^2 + object$resid_var,
    log   = exp(eta) * object$smear_factor,
    log1p = pmax(exp(eta) * object$smear_factor - 1.0, 0.0)
  )
}
