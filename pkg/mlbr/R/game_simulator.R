# game_simulator.R - R6 Batting-Order & Bullpen Monte Carlo MLB Game Simulator

# Vectorized fast 9x7 CDF builder (zero S7 dispatch inside Monte Carlo hot loop)
.extract_lineup_arrays <- function(lineup) {
  batters <- lineup@batters
  list(
    hand        = vapply(batters, function(b) b@hand, character(1L)),
    k_rate      = vapply(batters, function(b) b@k_rate, numeric(1L)),
    bb_rate     = vapply(batters, function(b) b@bb_rate, numeric(1L)),
    hr_rate     = vapply(batters, function(b) b@hr_rate, numeric(1L)),
    single_rate = vapply(batters, function(b) b@single_rate, numeric(1L)),
    double_rate = vapply(batters, function(b) b@double_rate, numeric(1L)),
    triple_rate = vapply(batters, function(b) b@triple_rate, numeric(1L))
  )
}

.build_lineup_cdf_fast <- function(p_hand, p_k, p_bb, p_hr, p_babip, lu, cfg_vals) {
  same_hand <- (lu$hand != "S") & (lu$hand == p_hand)
  k_shift <- ifelse(same_hand, cfg_vals$platoon_k_shift, -0.5 * cfg_vals$platoon_k_shift)
  hr_shift <- ifelse(same_hand, -0.5 * cfg_vals$platoon_hr_shift, cfg_vals$platoon_hr_shift)

  p_so <- .log5_rate(lu$k_rate, p_k, cfg_vals$lg_so) * cfg_vals$park_k_factor + k_shift
  p_bb_v <- .log5_rate(lu$bb_rate, p_bb, cfg_vals$lg_bb)
  p_hr_v <- .log5_rate(lu$hr_rate, p_hr, cfg_vals$lg_hr) * cfg_vals$park_hr_factor + hr_shift

  p_so <- pmin(pmax(p_so, 0.02), 0.70)
  p_bb_v <- pmin(pmax(p_bb_v, 0.01), 0.35)
  p_hr_v <- pmin(pmax(p_hr_v, 0.002), 0.18)

  bip_prob <- pmax(0.05, 1.0 - p_so - p_bb_v - p_hr_v)
  bat_bip_denom <- pmax(0.05, 1.0 - lu$k_rate - lu$bb_rate - lu$hr_rate)
  babip_mult <- (p_babip / 0.295) * cfg_vals$park_hit_factor

  p_1b <- bip_prob * (lu$single_rate / bat_bip_denom) * babip_mult
  p_2b <- bip_prob * (lu$double_rate / bat_bip_denom) * babip_mult
  p_3b <- bip_prob * (lu$triple_rate / bat_bip_denom) * babip_mult

  hit_sum <- p_1b + p_2b + p_3b
  max_hit <- pmax(0.02, bip_prob * 0.85)
  over <- hit_sum > max_hit
  if (any(over)) {
    sc <- max_hit[over] / hit_sum[over]
    p_1b[over] <- p_1b[over] * sc
    p_2b[over] <- p_2b[over] * sc
    p_3b[over] <- p_3b[over] * sc
  }
  p_out <- pmax(1e-6, 1.0 - (p_so + p_bb_v + p_hr_v + p_1b + p_2b + p_3b))
  tot <- p_so + p_bb_v + p_hr_v + p_1b + p_2b + p_3b + p_out

  c1 <- p_so / tot
  c2 <- c1 + p_bb_v / tot
  c3 <- c2 + p_hr_v / tot
  c4 <- c3 + p_1b / tot
  c5 <- c4 + p_2b / tot
  c6 <- c5 + p_3b / tot
  cbind(c1, c2, c3, c4, c5, c6, 1.0)
}

#' R6 Class: Batting-Order & Bullpen Monte Carlo MLB Game Simulator
#'
#' Simulates full 9-inning (and ghost-runner extra-inning) MLB games tracking
#' exact 9-slot batting order rotation, starter-to-bullpen hook transitions,
#' platoon/park matchup pricing via S7 `matchup_event_probs()`, and optional
#' epistemic talent uncertainty propagation. Coherently prices Full-Game ML,
#' F5 ML, Full-Game & F5 Totals, Team Totals, and Starter Strikeout ladders
#' from the same simulated game trajectories.
#'
#' @importFrom R6 R6Class
#' @export
GameSimulator <- R6::R6Class(
  "GameSimulator",
  public = list(
    #' @field away_lineup S7 `LineupSpec` for the visiting team.
    away_lineup = NULL,
    #' @field home_lineup S7 `LineupSpec` for the home team.
    home_lineup = NULL,
    #' @field away_sp S7 `PitcherProfile` for the away starting pitcher.
    away_sp = NULL,
    #' @field home_sp S7 `PitcherProfile` for the home starting pitcher.
    home_sp = NULL,
    #' @field away_bp S7 `PitcherProfile` for the away bullpen aggregate.
    away_bp = NULL,
    #' @field home_bp S7 `PitcherProfile` for the home bullpen aggregate.
    home_bp = NULL,
    #' @field config S7 `SimConfig` simulation settings.
    config = NULL,

    #' @description Initialize a new `GameSimulator` instance.
    #' @param away_lineup `LineupSpec` for away team.
    #' @param home_lineup `LineupSpec` for home team.
    #' @param away_sp `PitcherProfile` for away starter.
    #' @param home_sp `PitcherProfile` for home starter.
    #' @param away_bp `PitcherProfile` for away bullpen (default league avg).
    #' @param home_bp `PitcherProfile` for home bullpen (default league avg).
    #' @param config `SimConfig` settings (default `SimConfig()`).
    initialize = function(away_lineup,
                          home_lineup,
                          away_sp,
                          home_sp,
                          away_bp = PitcherProfile(name = "Away Bullpen", mean_bf = 40),
                          home_bp = PitcherProfile(name = "Home Bullpen", mean_bf = 40),
                          config = SimConfig()) {
      if (!S7::S7_inherits(away_lineup, LineupSpec) || !S7::S7_inherits(home_lineup, LineupSpec)) {
        stop("GameSimulator: `away_lineup` and `home_lineup` must be LineupSpec objects.", call. = FALSE)
      }
      if (!S7::S7_inherits(away_sp, PitcherProfile) || !S7::S7_inherits(home_sp, PitcherProfile) ||
          !S7::S7_inherits(away_bp, PitcherProfile) || !S7::S7_inherits(home_bp, PitcherProfile)) {
        stop("GameSimulator: all pitcher inputs must be PitcherProfile objects.", call. = FALSE)
      }
      if (!S7::S7_inherits(config, SimConfig)) {
        stop("GameSimulator: `config` must be a SimConfig object.", call. = FALSE)
      }
      self$away_lineup <- away_lineup
      self$home_lineup <- home_lineup
      self$away_sp <- away_sp
      self$home_sp <- home_sp
      self$away_bp <- away_bp
      self$home_bp <- home_bp
      self$config <- config
    },

    #' @description Run Monte Carlo simulation of `config@n_sims` games.
    #' @param n_sims Optional override for number of simulations.
    #' @param seed Optional override for RNG seed.
    #' @param live_state Optional named list of mid-game checkpoint state (used by `simulate_live()`).
    #' @return An S3 object of class `"mlbr_sim_result"`.
    simulate = function(n_sims = NULL, seed = NULL, live_state = NULL) {
      n_sim <- if (is.null(n_sims)) self$config@n_sims else as.integer(n_sims)
      rng_seed <- if (is.null(seed)) self$config@seed else as.integer(seed)
      if (length(n_sim) != 1L || is.na(n_sim) || n_sim < 1L) {
        stop("GameSimulator$simulate(): `n_sims` must be an integer >= 1.", call. = FALSE)
      }
      if (length(rng_seed) != 1L || is.na(rng_seed)) {
        stop("GameSimulator$simulate(): `seed` must be a single non-NA integer.", call. = FALSE)
      }
      set.seed(rng_seed)

      # Extract S7 fields ONCE outside the Monte Carlo hot loop for C99 dispatch
      away_lu <- .extract_lineup_arrays(self$away_lineup)
      home_lu <- .extract_lineup_arrays(self$home_lineup)
      lg <- self$config@league_rates
      cfg_vals <- list(
        park_hr_factor   = self$config@park_hr_factor,
        park_k_factor    = self$config@park_k_factor,
        park_hit_factor  = self$config@park_hit_factor,
        platoon_k_shift  = self$config@platoon_k_shift,
        platoon_hr_shift = self$config@platoon_hr_shift,
        lg_so            = lg[["SO"]],
        lg_bb            = lg[["BB"]],
        lg_hr            = lg[["HR"]]
      )

      hsp_hand <- self$home_sp@hand; hsp_k <- self$home_sp@k_rate
      hsp_bb <- self$home_sp@bb_rate; hsp_hr <- self$home_sp@hr_rate
      hsp_babip <- self$home_sp@babip; hsp_mbf <- self$home_sp@mean_bf
      hsp_hsd <- self$home_sp@hook_sd; hsp_sdk <- self$home_sp@sd_k_rate
      hsp_sdbb <- self$home_sp@sd_bb_rate; hsp_sdhr <- self$home_sp@sd_hr_rate

      asp_hand <- self$away_sp@hand; asp_k <- self$away_sp@k_rate
      asp_bb <- self$away_sp@bb_rate; asp_hr <- self$away_sp@hr_rate
      asp_babip <- self$away_sp@babip; asp_mbf <- self$away_sp@mean_bf
      asp_hsd <- self$away_sp@hook_sd; asp_sdk <- self$away_sp@sd_k_rate
      asp_sdbb <- self$away_sp@sd_bb_rate; asp_sdhr <- self$away_sp@sd_hr_rate

      cfg_vals_hdef <- cfg_vals
      cfg_vals_hdef$park_hit_factor <- cfg_vals$park_hit_factor * self$config@home_def_factor
      cfg_vals_adef <- cfg_vals
      cfg_vals_adef$park_hit_factor <- cfg_vals$park_hit_factor * self$config@away_def_factor * self$config@home_hfa_mult
      cfg_vals_adef$park_hr_factor  <- cfg_vals$park_hr_factor * self$config@home_hfa_mult

      use_v4_hook <- identical(self$config@sim_mode, "pitch_hook_v4")
      use_lev_bp  <- isTRUE(self$config@leverage_bullpen)

      build_bp_vec <- function(bp_prof, lu, cv) {
        if (!use_lev_bp) {
          cdf <- .build_lineup_cdf_fast(bp_prof@hand, bp_prof@k_rate, bp_prof@bb_rate,
                                        bp_prof@hr_rate, bp_prof@babip, lu, cv)
          return(as.numeric(t(cdf)))
        }
        # Empirical 2021-2024 low-leverage vs high-leverage reliever splits (SPEC-79)
        cdf_lo <- .build_lineup_cdf_fast(
          bp_prof@hand,
          min(max(bp_prof@k_rate  * 0.959, 0.02), 0.70),
          min(max(bp_prof@bb_rate * 0.957, 0.01), 0.35),
          min(max(bp_prof@hr_rate * 1.043, 0.002), 0.18),
          min(max(bp_prof@babip   * 1.007, 0.15), 0.45),
          lu, cv
        )
        cdf_hi <- .build_lineup_cdf_fast(
          bp_prof@hand,
          min(max(bp_prof@k_rate  * 1.048, 0.02), 0.70),
          min(max(bp_prof@bb_rate * 1.051, 0.01), 0.35),
          min(max(bp_prof@hr_rate * 0.950, 0.002), 0.18),
          min(max(bp_prof@babip   * 0.991, 0.15), 0.45),
          lu, cv
        )
        c(as.numeric(t(cdf_lo)), as.numeric(t(cdf_hi)))
      }

      hbp_cdf_vec <- build_bp_vec(self$home_bp, away_lu, cfg_vals_hdef)
      abp_cdf_vec <- build_bp_vec(self$away_bp, home_lu, cfg_vals_adef)

      prop_unc <- isTRUE(self$config@propagate_uncertainty)

      # Pre-draw vectorized per-game hook thresholds (allow openers >= 1 BF) & epistemic perturbations
      home_hooks <- as.integer(round(pmin(pmax(stats::rnorm(n_sim, hsp_mbf, hsp_hsd), 1), 36)))
      away_hooks <- as.integer(round(pmin(pmax(stats::rnorm(n_sim, asp_mbf, asp_hsd), 1), 36)))
      if (prop_unc) {
        hk_draws  <- if (hsp_sdk  > 0) pmin(pmax(stats::rnorm(n_sim, hsp_k,  hsp_sdk),  0.02), 0.70) else rep(hsp_k, n_sim)
        hbb_draws <- if (hsp_sdbb > 0) pmin(pmax(stats::rnorm(n_sim, hsp_bb, hsp_sdbb), 0.01), 0.35) else rep(hsp_bb, n_sim)
        hhr_draws <- if (hsp_sdhr > 0) pmin(pmax(stats::rnorm(n_sim, hsp_hr, hsp_sdhr), 0.002), 0.18) else rep(hsp_hr, n_sim)
        ak_draws  <- if (asp_sdk  > 0) pmin(pmax(stats::rnorm(n_sim, asp_k,  asp_sdk),  0.02), 0.70) else rep(asp_k, n_sim)
        abb_draws <- if (asp_sdbb > 0) pmin(pmax(stats::rnorm(n_sim, asp_bb, asp_sdbb), 0.01), 0.35) else rep(asp_bb, n_sim)
        ahr_draws <- if (asp_sdhr > 0) pmin(pmax(stats::rnorm(n_sim, asp_hr, asp_sdhr), 0.002), 0.18) else rep(asp_hr, n_sim)
      } else {
        hk_draws <- as.numeric(hsp_k); hbb_draws <- as.numeric(hsp_bb); hhr_draws <- as.numeric(hsp_hr)
        ak_draws <- as.numeric(asp_k); abb_draws <- as.numeric(asp_bb); ahr_draws <- as.numeric(asp_hr)
      }

      enc_hand <- function(h) match(h, c("R", "L", "S")) - 1L
      hsp_leash_shift <- 3.90 * (22.5 - hsp_mbf)
      asp_leash_shift <- 3.90 * (22.5 - asp_mbf)
      cfg_c <- as.numeric(c(
        cfg_vals$park_k_factor, cfg_vals$park_hr_factor, cfg_vals$park_hit_factor,
        self$config@home_def_factor, self$config@away_def_factor,
        cfg_vals$platoon_k_shift, cfg_vals$platoon_hr_shift,
        cfg_vals$lg_so, cfg_vals$lg_bb, cfg_vals$lg_hr,
        as.integer(isTRUE(self$config@extra_innings_ghost)),
        as.integer(isTRUE(self$config@tto_fatigue)),
        as.numeric(self$config@home_hfa_mult),
        as.integer(use_v4_hook),
        as.integer(use_lev_bp),
        as.numeric(hsp_leash_shift),
        as.numeric(asp_leash_shift),
        as.numeric(self$home_sp@pitches_per_pa_mult),
        as.numeric(self$away_sp@pitches_per_pa_mult)
      ))
      if (!is.null(live_state)) {
        pulled_mask <- as.integer(isTRUE(live_state$home_sp_pulled)) +
                       2L * as.integer(isTRUE(live_state$away_sp_pulled))
        cfg_c <- as.numeric(c(
          cfg_c,
          as.integer(live_state$inning),
          as.integer(live_state$away_score),
          as.integer(live_state$home_score),
          as.integer(live_state$away_slot - 1L),
          as.integer(live_state$home_slot - 1L),
          as.integer(live_state$home_sp_bf),
          as.integer(live_state$away_sp_bf),
          as.integer(live_state$home_sp_pitches),
          as.integer(live_state$away_sp_pitches),
          pulled_mask
        ))
      }

      c_res <- .Call(
        C_sim_mlb_games,
        as.integer(n_sim),
        as.integer(enc_hand(hsp_hand)), as.numeric(hk_draws), as.numeric(hbb_draws),
        as.numeric(hhr_draws), as.numeric(hsp_babip),
        as.integer(enc_hand(asp_hand)), as.numeric(ak_draws), as.numeric(abb_draws),
        as.numeric(ahr_draws), as.numeric(asp_babip),
        as.integer(home_hooks), as.integer(away_hooks),
        hbp_cdf_vec, abp_cdf_vec,
        as.integer(enc_hand(away_lu$hand)), as.numeric(away_lu$k_rate), as.numeric(away_lu$bb_rate),
        as.numeric(away_lu$hr_rate), as.numeric(away_lu$single_rate), as.numeric(away_lu$double_rate), as.numeric(away_lu$triple_rate),
        as.integer(enc_hand(home_lu$hand)), as.numeric(home_lu$k_rate), as.numeric(home_lu$bb_rate),
        as.numeric(home_lu$hr_rate), as.numeric(home_lu$single_rate), as.numeric(home_lu$double_rate), as.numeric(home_lu$triple_rate),
        cfg_c
      )

      away_runs <- c_res$away_runs
      home_runs <- c_res$home_runs
      away_f5   <- c_res$away_r5
      home_f5   <- c_res$home_r5
      away_sp_k <- c_res$away_sp_k + if (!is.null(live_state)) as.integer(live_state$away_sp_k_so_far) else 0L
      home_sp_k <- c_res$home_sp_k + if (!is.null(live_state)) as.integer(live_state$home_sp_k_so_far) else 0L
      innings_played  <- c_res$innings
      away_sp_outs    <- c_res$away_sp_outs + if (!is.null(live_state)) as.integer(live_state$away_sp_outs_so_far) else 0L
      home_sp_outs    <- c_res$home_sp_outs + if (!is.null(live_state)) as.integer(live_state$home_sp_outs_so_far) else 0L
      away_sp_pitches <- c_res$away_sp_pitches
      home_sp_pitches <- c_res$home_sp_pitches

      p_home_win <- mean(home_runs > away_runs)
      tot <- away_runs + home_runs
      f5_tot <- away_f5 + home_f5

      structure(
        list(
          n_sims = n_sim,
          seed = rng_seed,
          sim_engine_version = attr(c_res, "sim_engine_version"),
          away_team = self$away_lineup@team,
          home_team = self$home_lineup@team,
          away_sp_name = self$away_sp@name,
          home_sp_name = self$home_sp@name,
          p_home_win = p_home_win,
          p_away_win = 1.0 - p_home_win,
          mc_se_win = sqrt(p_home_win * (1.0 - p_home_win) / n_sim),
          p_home_f5 = mean(home_f5 > away_f5),
          p_away_f5 = mean(away_f5 > home_f5),
          p_tie_f5 = mean(home_f5 == away_f5),
          mean_total = mean(tot),
          sd_total = stats::sd(tot),
          mean_away_runs = mean(away_runs),
          mean_home_runs = mean(home_runs),
          mean_f5_total = mean(f5_tot),
          mean_away_sp_k = mean(away_sp_k),
          sd_away_sp_k = stats::sd(away_sp_k),
          mean_home_sp_k = mean(home_sp_k),
          sd_home_sp_k = stats::sd(home_sp_k),
          mean_away_sp_outs = mean(away_sp_outs),
          sd_away_sp_outs = stats::sd(away_sp_outs),
          mean_home_sp_outs = mean(home_sp_outs),
          sd_home_sp_outs = stats::sd(home_sp_outs),
          mean_away_sp_pitches = mean(away_sp_pitches),
          mean_home_sp_pitches = mean(home_sp_pitches),
          draws = tibble::tibble(
            away_runs = away_runs,
            home_runs = home_runs,
            total_runs = tot,
            away_f5 = away_f5,
            home_f5 = home_f5,
            f5_total = f5_tot,
            away_sp_k = away_sp_k,
            home_sp_k = home_sp_k,
            away_sp_outs = away_sp_outs,
            home_sp_outs = home_sp_outs,
            away_sp_pitches = away_sp_pitches,
            home_sp_pitches = home_sp_pitches,
            innings = innings_played
          )
        ),
        class = "mlbr_sim_result"
      )
    },

    #' @description Run a live mid-game checkpoint Monte Carlo simulation from the start of `inning`.
    #' @param inning Integer starting inning (`1..18`).
    #' @param away_score Integer away runs scored prior to `inning`.
    #' @param home_score Integer home runs scored prior to `inning`.
    #' @param home_sp_pitches Integer pitches already thrown by home starter.
    #' @param away_sp_pitches Integer pitches already thrown by away starter.
    #' @param home_sp_bf Integer batters already faced by home starter.
    #' @param away_sp_bf Integer batters already faced by away starter.
    #' @param home_sp_k_so_far Integer strikeouts already recorded by home starter.
    #' @param away_sp_k_so_far Integer strikeouts already recorded by away starter.
    #' @param home_sp_outs_so_far Integer outs already recorded by home starter.
    #' @param away_sp_outs_so_far Integer outs already recorded by away starter.
    #' @param home_sp_pulled Logical; whether home starter has already been pulled.
    #' @param away_sp_pulled Logical; whether away starter has already been pulled.
    #' @param away_slot Integer (`1..9`) batting order slot leading off for away team.
    #' @param home_slot Integer (`1..9`) batting order slot leading off for home team.
    #' @param n_sims Optional override for number of simulations.
    #' @param seed Optional override for RNG seed.
    #' @return An S3 object of class `"mlbr_sim_result"` with final-game distributions.
    simulate_live = function(inning = 5L,
                             away_score = 0L,
                             home_score = 0L,
                             home_sp_pitches = 0L,
                             away_sp_pitches = 0L,
                             home_sp_bf = 0L,
                             away_sp_bf = 0L,
                             home_sp_k_so_far = 0L,
                             away_sp_k_so_far = 0L,
                             home_sp_outs_so_far = 0L,
                             away_sp_outs_so_far = 0L,
                             home_sp_pulled = FALSE,
                             away_sp_pulled = FALSE,
                             away_slot = 1L,
                             home_slot = 1L,
                             n_sims = NULL,
                             seed = NULL) {
      inning <- as.integer(inning)
      if (length(inning) != 1L || is.na(inning) || inning < 1L || inning > 18L) {
        stop("simulate_live(): `inning` must be an integer in [1, 18].", call. = FALSE)
      }
      if (away_score < 0L || home_score < 0L || home_sp_pitches < 0L || away_sp_pitches < 0L) {
        stop("simulate_live(): scores and pitch counts must be >= 0.", call. = FALSE)
      }
      if (away_slot < 1L || away_slot > 9L || home_slot < 1L || home_slot > 9L) {
        stop("simulate_live(): lineup slots must be in [1, 9].", call. = FALSE)
      }
      self$simulate(
        n_sims = n_sims,
        seed = seed,
        live_state = list(
          inning = inning,
          away_score = as.integer(away_score),
          home_score = as.integer(home_score),
          home_sp_pitches = as.integer(home_sp_pitches),
          away_sp_pitches = as.integer(away_sp_pitches),
          home_sp_bf = as.integer(home_sp_bf),
          away_sp_bf = as.integer(away_sp_bf),
          home_sp_k_so_far = as.integer(home_sp_k_so_far),
          away_sp_k_so_far = as.integer(away_sp_k_so_far),
          home_sp_outs_so_far = as.integer(home_sp_outs_so_far),
          away_sp_outs_so_far = as.integer(away_sp_outs_so_far),
          home_sp_pulled = isTRUE(home_sp_pulled),
          away_sp_pulled = isTRUE(away_sp_pulled),
          away_slot = as.integer(away_slot),
          home_slot = as.integer(home_slot)
        )
      )
    }
  )
)

#' Price Over/Under Total Probability from an `mlbr_sim_result`
#'
#' @param sim_res An `"mlbr_sim_result"` object returned by `GameSimulator$simulate()`.
#' @param line Numeric run total line (e.g. `8.5`).
#' @param f5 Logical; if `TRUE`, prices F5 total instead of full-game total.
#' @return Named numeric vector `c(over, under, push)`.
#' @export
sim_total_probs <- function(sim_res, line, f5 = FALSE) {
  if (!inherits(sim_res, "mlbr_sim_result")) {
    stop("sim_total_probs(): `sim_res` must be an `mlbr_sim_result` object.", call. = FALSE)
  }
  if (!is.numeric(line) || length(line) != 1L || !is.finite(line)) {
    stop("sim_total_probs(): `line` must be a single finite numeric value.", call. = FALSE)
  }
  x <- if (isTRUE(f5)) sim_res$draws$f5_total else sim_res$draws$total_runs
  c(over = mean(x > line), under = mean(x < line), push = mean(x == line))
}

#' Price Starter Strikeout Ladder Probability from an `mlbr_sim_result`
#'
#' @param sim_res An `"mlbr_sim_result"` object.
#' @param side `"home"` or `"away"` starting pitcher.
#' @param thresholds Integer vector of K thresholds (e.g. `4:9`).
#' @return A `tibble` with `threshold` and `p_ge` (`P(K >= threshold)`).
#' @export
sim_k_ladder <- function(sim_res, side = c("home", "away"), thresholds = 3:10) {
  if (!inherits(sim_res, "mlbr_sim_result")) {
    stop("sim_k_ladder(): `sim_res` must be an `mlbr_sim_result` object.", call. = FALSE)
  }
  if (!is.numeric(thresholds) || length(thresholds) == 0L || any(!is.finite(thresholds))) {
    stop("sim_k_ladder(): `thresholds` must be a non-empty finite numeric/integer vector.", call. = FALSE)
  }
  side <- match.arg(side)
  ks <- if (side == "home") sim_res$draws$home_sp_k else sim_res$draws$away_sp_k
  tibble::tibble(
    side = side,
    pitcher = if (side == "home") sim_res$home_sp_name else sim_res$away_sp_name,
    threshold = as.integer(thresholds),
    p_ge = vapply(as.integer(thresholds), function(t) mean(ks >= t), numeric(1L))
  )
}

#' @export
print.mlbr_sim_result <- function(x, ...) {
  cat(sprintf(
    "<mlbr_sim_result: %s @ %s | n=%d | P(Home)=%.3f +/- %.3f | Total=%.2f (SD=%.2f) | SP K: %s=%.2f, %s=%.2f>\n",
    x$away_team, x$home_team, x$n_sims, x$p_home_win, x$mc_se_win,
    x$mean_total, x$sd_total,
    x$away_sp_name, x$mean_away_sp_k, x$home_sp_name, x$mean_home_sp_k
  ))
  invisible(x)
}

#' Simulate a Multi-Game MLB Slate in Parallel via `GameSimulator`
#'
#' Runs [GameSimulator] across a list of game specifications using
#' `parallel::mclapply` on Unix-like hosts (falling back to sequential `lapply`
#' on Windows or when `cores == 1L`). Because each game seeds its own RNG via
#' `g$config@seed`, parallel and sequential runs produce bit-for-bit identical
#' outputs.
#'
#' @param games Non-empty list of game specification lists. Each element must
#'   contain `game_id`, `away_sp`, `home_sp`, `away_bp`, `home_bp`,
#'   `away_lineup`, `home_lineup`, and `config` (`SimConfig`).
#' @param n_sims Optional integer overriding `g$config@n_sims` for every game.
#' @param cores Integer >= 1 number of parallel worker processes (default `1L`).
#' @param total_line Numeric total line for `p_over_line` (default `8.5`).
#' @param k_threshold Integer strikeout threshold for `p_*_k_ge` (default `6L`,
#'   corresponding to `Over 5.5 K`).
#' @return A `tibble` with one row per game containing Moneyline, F5, Total,
#'   and Starter Strikeout distributions.
#' @export
mlbr_simulate_slate <- function(games,
                                n_sims = NULL,
                                cores = 1L,
                                total_line = 8.5,
                                k_threshold = 6L) {
  if (!is.list(games) || length(games) == 0L) {
    stop("mlbr_simulate_slate(): `games` must be a non-empty list of game specs.", call. = FALSE)
  }
  cores <- as.integer(cores)
  if (length(cores) != 1L || is.na(cores) || cores < 1L) {
    stop("mlbr_simulate_slate(): `cores` must be an integer >= 1.", call. = FALSE)
  }
  if (!is.numeric(total_line) || length(total_line) != 1L || !is.finite(total_line)) {
    stop("mlbr_simulate_slate(): `total_line` must be a single finite number.", call. = FALSE)
  }
  k_threshold <- as.integer(k_threshold)
  if (length(k_threshold) != 1L || is.na(k_threshold) || k_threshold < 0L) {
    stop("mlbr_simulate_slate(): `k_threshold` must be a single non-NA integer >= 0.", call. = FALSE)
  }

  run_one <- function(g) {
    req <- c("game_id", "away_sp", "home_sp", "away_bp", "home_bp",
             "away_lineup", "home_lineup", "config")
    miss <- setdiff(req, names(g))
    if (length(miss) > 0L) {
      stop(sprintf("mlbr_simulate_slate(): game spec missing fields: %s",
                   paste(miss, collapse = ", ")), call. = FALSE)
    }
    sim <- GameSimulator$new(
      away_sp = g$away_sp, home_sp = g$home_sp,
      away_bp = g$away_bp, home_bp = g$home_bp,
      away_lineup = g$away_lineup, home_lineup = g$home_lineup,
      config = g$config
    )
    res <- sim$simulate(n_sims = n_sims)
    tot <- res$draws$home_runs + res$draws$away_runs
    tibble::tibble(
      game_id = as.character(g$game_id),
      away_team = res$away_team,
      home_team = res$home_team,
      n_sims = res$n_sims,
      p_home_win = res$p_home_win,
      mc_se_win = res$mc_se_win,
      p_home_f5 = res$p_home_f5,
      p_tie_f5 = res$p_tie_f5,
      mean_away_runs = res$mean_away_runs,
      mean_home_runs = res$mean_home_runs,
      mean_total = res$mean_total,
      sd_total = res$sd_total,
      p_over_line = mean(tot > total_line),
      mean_away_sp_k = res$mean_away_sp_k,
      sd_away_sp_k = res$sd_away_sp_k,
      p_away_k_ge = mean(res$draws$away_sp_k >= k_threshold),
      mean_home_sp_k = res$mean_home_sp_k,
      sd_home_sp_k = res$sd_home_sp_k,
      p_home_k_ge = mean(res$draws$home_sp_k >= k_threshold)
    )
  }

  use_mc <- cores > 1L && .Platform$OS.type != "windows" && length(games) > 1L
  rows <- if (use_mc) {
    parallel::mclapply(games, run_one, mc.cores = min(cores, length(games)))
  } else {
    lapply(games, run_one)
  }

  # Fail fast if any worker returned NULL (OS-killed) or a try-error
  bad <- vapply(rows, function(x) is.null(x) || inherits(x, "try-error"), logical(1L))
  if (any(bad)) {
    stop(sprintf("mlbr_simulate_slate(): worker failure on game %d.", which(bad)[1L]), call. = FALSE)
  }
  dplyr::bind_rows(rows)
}

#' Calibrate & Optionally Stack `GameSimulator` Win Probabilities (`ADR-069`)
#'
#' Applies out-of-sample logistic temperature scaling (correcting bottom-up
#' Monte Carlo over-confidence, e.g. `beta_temp = 0.725` from `EXP-070`) and
#' home-field advantage (`hfa_logit = 0.138`) to `GameSimulator` home win
#' probabilities. When `p_macro` (e.g. a top-down Elo/Run-Diff probability) is
#' supplied, computes a convex logit blend (`ADR-068`):
#' \eqn{\sigma(w_{\mathrm{mc}} \operatorname{logit}(p_{\mathrm{cal}}) + (1 - w_{\mathrm{mc}}) \operatorname{logit}(p_{\mathrm{macro}}))}.
#'
#' @param p_mc Numeric vector of raw Monte Carlo home win probabilities in
#'   `[0, 1]`, or an `"mlbr_sim_result"` object returned by
#'   `GameSimulator$simulate()`.
#' @param p_macro Optional numeric vector of top-down macro home win
#'   probabilities (same length as `p_mc`). If `NULL`, returns temperature-
#'   calibrated Monte Carlo probabilities only.
#' @param hfa_logit Numeric scalar home-field advantage shift in log-odds
#'   (default `0.138`, causal 2023-2025 MLB prior).
#' @param beta_temp Positive numeric scalar temperature slope (default `0.7140`,
#'   exact 2025-fit `EXP-070` `D2_TempCal25` calibration slope).
#' @param w_mc Numeric scalar in `[0, 1]` giving the logit weight on calibrated
#'   Monte Carlo probabilities when `p_macro` is provided (default `0.55`).
#' @param eps Small numeric clipping bound in `(0, 0.1)` to avoid infinite
#'   log-odds at `0` or `1` (default `1e-4`).
#' @param expected_engine_version Optional character scalar (e.g. `"c99-v2.3"`).
#'   When supplied and `p_mc` is an `mlbr_sim_result`, refuses mismatched
#'   simulator engine versions so stale calibration constants cannot silently
#'   score a changed C99 engine.
#' @return Numeric vector of calibrated home win probabilities in `(0, 1)`.
#' @export
mlbr_calibrate_sim_probs <- function(p_mc,
                                     p_macro = NULL,
                                     hfa_logit = 0.138,
                                     beta_temp = 0.7140,
                                     w_mc = 0.55,
                                     eps = 1e-4,
                                     expected_engine_version = NULL) {
  if (inherits(p_mc, "mlbr_sim_result")) {
    if (!is.null(expected_engine_version)) {
      got_ver <- p_mc$sim_engine_version
      if (is.null(got_ver) || !identical(as.character(got_ver), as.character(expected_engine_version))) {
        stop(sprintf(
          "mlbr_calibrate_sim_probs(): engine version mismatch (expected '%s', got '%s'). Refit calibrator.",
          as.character(expected_engine_version),
          if (is.null(got_ver)) "NULL" else as.character(got_ver)
        ), call. = FALSE)
      }
    }
    p_mc <- p_mc$p_home_win
  }
  if (!is.numeric(p_mc) || length(p_mc) == 0L || any(!is.finite(p_mc)) ||
      any(p_mc < 0 | p_mc > 1)) {
    stop("mlbr_calibrate_sim_probs(): `p_mc` must be finite probabilities in [0, 1].", call. = FALSE)
  }
  if (!is.numeric(hfa_logit) || length(hfa_logit) != 1L || !is.finite(hfa_logit)) {
    stop("mlbr_calibrate_sim_probs(): `hfa_logit` must be a single finite number.", call. = FALSE)
  }
  if (!is.numeric(beta_temp) || length(beta_temp) != 1L || !is.finite(beta_temp) || beta_temp <= 0) {
    stop("mlbr_calibrate_sim_probs(): `beta_temp` must be a single finite number > 0.", call. = FALSE)
  }
  if (!is.numeric(w_mc) || length(w_mc) != 1L || !is.finite(w_mc) || w_mc < 0 || w_mc > 1) {
    stop("mlbr_calibrate_sim_probs(): `w_mc` must be a single finite number in [0, 1].", call. = FALSE)
  }
  if (!is.numeric(eps) || length(eps) != 1L || !is.finite(eps) || eps <= 0 || eps >= 0.1) {
    stop("mlbr_calibrate_sim_probs(): `eps` must be in (0, 0.1).", call. = FALSE)
  }

  p_mc_c <- pmin(pmax(as.numeric(p_mc), eps), 1.0 - eps)
  l_cal <- hfa_logit + beta_temp * stats::qlogis(p_mc_c)

  if (is.null(p_macro)) {
    return(stats::plogis(l_cal))
  }
  if (!is.numeric(p_macro) || length(p_macro) != length(p_mc) ||
      any(!is.finite(p_macro)) || any(p_macro < 0 | p_macro > 1)) {
    stop("mlbr_calibrate_sim_probs(): `p_macro` must be finite probabilities in [0, 1] matching `length(p_mc)`.",
         call. = FALSE)
  }
  p_mac_c <- pmin(pmax(as.numeric(p_macro), eps), 1.0 - eps)
  stats::plogis(w_mc * l_cal + (1.0 - w_mc) * stats::qlogis(p_mac_c))
}
