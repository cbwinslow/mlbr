# game_simulator.R - R6 Batting-Order & Bullpen Monte Carlo MLB Game Simulator

# Fast internal half-inning stepper using precomputed 9x7 CDF matrix per pitcher
.sim_half_inning <- function(cdf_sp, cdf_bp, slot, sp_bf, sp_hook_bf,
                             start_ghost = FALSE,
                             walkoff_target = NA_integer_) {
  outs <- 0L
  b1 <- FALSE
  b2 <- isTRUE(start_ghost)
  b3 <- FALSE
  runs <- 0L
  sp_k <- 0L

  while (outs < 3L) {
    using_sp <- sp_bf < sp_hook_bf
    u <- stats::runif(1L)
    row_cdf <- if (using_sp) cdf_sp[slot, ] else cdf_bp[slot, ]
    # Events: 1=SO, 2=BB, 3=HR, 4=1B, 5=2B, 6=3B, 7=OUT
    ev <- 7L
    for (k in 1:6) {
      if (u <= row_cdf[k]) {
        ev <- k
        break
      }
    }

    if (using_sp) {
      sp_bf <- sp_bf + 1L
      if (ev == 1L) sp_k <- sp_k + 1L
    }

    if (ev == 1L) {
      # Strikeout
      outs <- outs + 1L
    } else if (ev == 2L) {
      # Walk / HBP (forced advances only)
      if (b1 && b2 && b3) {
        runs <- runs + 1L
      } else if (b1 && b2) {
        b3 <- TRUE
      } else if (b1) {
        b2 <- TRUE
      }
      b1 <- TRUE
    } else if (ev == 3L) {
      # Home run
      runs <- runs + 1L + as.integer(b1) + as.integer(b2) + as.integer(b3)
      b1 <- FALSE; b2 <- FALSE; b3 <- FALSE
    } else if (ev == 4L) {
      # Single: 3B & 2B score; 1B advances to 3B ~28% of the time else 2B
      runs <- runs + as.integer(b3) + as.integer(b2)
      if (b1) {
        if (stats::runif(1L) < 0.28) {
          b3 <- TRUE; b2 <- FALSE
        } else {
          b3 <- FALSE; b2 <- TRUE
        }
      } else {
        b3 <- FALSE; b2 <- FALSE
      }
      b1 <- TRUE
    } else if (ev == 5L) {
      # Double: 3B & 2B score; 1B scores ~42% of the time else 3B
      runs <- runs + as.integer(b3) + as.integer(b2)
      if (b1) {
        if (stats::runif(1L) < 0.42) {
          runs <- runs + 1L; b3 <- FALSE
        } else {
          b3 <- TRUE
        }
      } else {
        b3 <- FALSE
      }
      b2 <- TRUE; b1 <- FALSE
    } else if (ev == 6L) {
      # Triple: all runners score
      runs <- runs + as.integer(b1) + as.integer(b2) + as.integer(b3)
      b1 <- FALSE; b2 <- FALSE; b3 <- TRUE
    } else {
      # Ball-in-play OUT: allow realistic sac-fly / productive advance with < 2 outs
      outs <- outs + 1L
      if (outs < 3L) {
        if (b3 && stats::runif(1L) < 0.30) {
          runs <- runs + 1L; b3 <- FALSE
        }
        if (b2 && !b3 && stats::runif(1L) < 0.25) {
          b3 <- TRUE; b2 <- FALSE
        }
      }
    }

    slot <- if (slot == 9L) 1L else slot + 1L

    # MLB Rule 7.01(g)(3): immediate walk-off termination in Bot 9th / extra innings.
    # Only the winning run scores on non-HR walk-offs; all runners + batter score on a walk-off HR.
    if (!is.na(walkoff_target) && runs >= walkoff_target) {
      if (ev != 3L) runs <- walkoff_target
      break
    }
  }

  list(runs = runs, slot = slot, sp_bf = sp_bf, sp_k = sp_k)
}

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
    #' @return An S3 object of class `"mlbr_sim_result"`.
    simulate = function(n_sims = NULL, seed = NULL) {
      n_sim <- if (is.null(n_sims)) self$config@n_sims else as.integer(n_sims)
      rng_seed <- if (is.null(seed)) self$config@seed else as.integer(seed)
      if (length(n_sim) != 1L || is.na(n_sim) || n_sim < 1L) {
        stop("GameSimulator$simulate(): `n_sims` must be an integer >= 1.", call. = FALSE)
      }
      if (length(rng_seed) != 1L || is.na(rng_seed)) {
        stop("GameSimulator$simulate(): `seed` must be a single non-NA integer.", call. = FALSE)
      }
      set.seed(rng_seed)

      away_runs <- integer(n_sim)
      home_runs <- integer(n_sim)
      away_f5   <- integer(n_sim)
      home_f5   <- integer(n_sim)
      away_sp_k <- integer(n_sim)
      home_sp_k <- integer(n_sim)
      innings_played <- integer(n_sim)

      # Extract S7 fields ONCE outside the Monte Carlo hot loop for 100x speedup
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

      cdf_home_bp <- .build_lineup_cdf_fast(
        self$home_bp@hand, self$home_bp@k_rate, self$home_bp@bb_rate,
        self$home_bp@hr_rate, self$home_bp@babip, away_lu, cfg_vals
      )
      cdf_away_bp <- .build_lineup_cdf_fast(
        self$away_bp@hand, self$away_bp@k_rate, self$away_bp@bb_rate,
        self$away_bp@hr_rate, self$away_bp@babip, home_lu, cfg_vals
      )

      prop_unc <- isTRUE(self$config@propagate_uncertainty)
      if (!prop_unc) {
        cdf_home_sp <- .build_lineup_cdf_fast(hsp_hand, hsp_k, hsp_bb, hsp_hr, hsp_babip, away_lu, cfg_vals)
        cdf_away_sp <- .build_lineup_cdf_fast(asp_hand, asp_k, asp_bb, asp_hr, asp_babip, home_lu, cfg_vals)
      }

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
      }

      ghost <- isTRUE(self$config@extra_innings_ghost)

      for (s in seq_len(n_sim)) {
        if (prop_unc) {
          cdf_home_sp <- .build_lineup_cdf_fast(hsp_hand, hk_draws[s], hbb_draws[s], hhr_draws[s], hsp_babip, away_lu, cfg_vals)
          cdf_away_sp <- .build_lineup_cdf_fast(asp_hand, ak_draws[s], abb_draws[s], ahr_draws[s], asp_babip, home_lu, cfg_vals)
        }

        home_hook_bf <- home_hooks[s]
        away_hook_bf <- away_hooks[s]

        a_slot <- 1L; h_slot <- 1L
        h_sp_bf <- 0L; a_sp_bf <- 0L
        h_sp_k <- 0L; a_sp_k <- 0L
        a_r <- 0L; h_r <- 0L
        a_r5 <- 0L; h_r5 <- 0L

        inn <- 1L
        repeat {
          is_extra <- inn >= 10L
          # Top of inning: Away bats vs Home pitching
          top <- .sim_half_inning(
            cdf_home_sp, cdf_home_bp, a_slot, h_sp_bf, home_hook_bf,
            start_ghost = is_extra && ghost
          )
          a_r <- a_r + top$runs
          a_slot <- top$slot
          h_sp_bf <- top$sp_bf
          h_sp_k <- h_sp_k + top$sp_k

          # Skip bottom of 9th if Home already leads
          if (inn == 9L && h_r > a_r) {
            break
          }

          # Bottom of inning: Home bats vs Away pitching (with walk-off termination in inn >= 9)
          wo_target <- if (inn >= 9L) (a_r - h_r + 1L) else NA_integer_
          bot <- .sim_half_inning(
            cdf_away_sp, cdf_away_bp, h_slot, a_sp_bf, away_hook_bf,
            start_ghost = is_extra && ghost,
            walkoff_target = wo_target
          )
          h_r <- h_r + bot$runs
          h_slot <- bot$slot
          a_sp_bf <- bot$sp_bf
          a_sp_k <- a_sp_k + bot$sp_k

          if (inn == 5L) {
            a_r5 <- a_r
            h_r5 <- h_r
          }

          if (inn >= 9L && h_r != a_r) {
            break
          }
          inn <- inn + 1L
          if (inn > 18L) {
            # Safety cap on extreme extra-inning loops: resolve coin-flip tiebreak
            if (stats::runif(1L) < 0.5) h_r <- h_r + 1L else a_r <- a_r + 1L
            break
          }
        }

        away_runs[s] <- a_r
        home_runs[s] <- h_r
        away_f5[s]   <- a_r5
        home_f5[s]   <- h_r5
        away_sp_k[s] <- a_sp_k
        home_sp_k[s] <- h_sp_k
        innings_played[s] <- inn
      }

      p_home_win <- mean(home_runs > away_runs)
      tot <- away_runs + home_runs
      f5_tot <- away_f5 + home_f5

      structure(
        list(
          n_sims = n_sim,
          seed = rng_seed,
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
          draws = tibble::tibble(
            away_runs = away_runs,
            home_runs = home_runs,
            total_runs = tot,
            away_f5 = away_f5,
            home_f5 = home_f5,
            f5_total = f5_tot,
            away_sp_k = away_sp_k,
            home_sp_k = home_sp_k,
            innings = innings_played
          )
        ),
        class = "mlbr_sim_result"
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
