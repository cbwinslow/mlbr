# domain_s7.R - Typed S7 domain value objects & polymorphic matchup pricing

#' Default MLB 7-Outcome Plate-Appearance Baseline Rates
#'
#' Canonical 2020-2026 MLB plate-appearance event frequencies over
#' `c("SO", "BB", "HR", "1B", "2B", "3B", "OUT")`, summing strictly to `1.0`.
#'
#' @return Named numeric vector of length 7 summing to `1.0`.
#' @export
mlbr_league_pa_rates <- function() {
  c(
    SO  = 0.224,
    BB  = 0.095,
    HR  = 0.031,
    `1B` = 0.143,
    `2B` = 0.044,
    `3B` = 0.004,
    OUT = 0.459
  )
}

#' S7 Class: Validated Pitcher Talent Profile
#'
#' Represents a pitcher's true-talent (or projected) plate-appearance profile
#' with optional epistemic uncertainty standard deviations for Monte Carlo
#' propagation.
#'
#' @param player_id Character or integer MLBAM / Chadwick identifier.
#' @param name Pitcher display name.
#' @param hand Throwing hand: `"R"` or `"L"`.
#' @param k_rate Strikeout rate per PA in `(0, 1)`.
#' @param bb_rate Walk + HBP rate per PA in `(0, 1)`.
#' @param hr_rate Home run rate per PA in `(0, 1)`.
#' @param babip Batting average on balls in play allowed in `(0.15, 0.45)`.
#' @param mean_bf Expected batters faced per outing (default `22.5` for SP, `4.2` for RP).
#' @param hook_sd Standard deviation of batters faced before manager hook (default `3.5`).
#' @param sd_k_rate Epistemic posterior SD on `k_rate` for MC uncertainty draws (default `0.020`).
#' @param sd_bb_rate Epistemic posterior SD on `bb_rate` (default `0.012`).
#' @param sd_hr_rate Epistemic posterior SD on `hr_rate` (default `0.006`).
#' @param pitchnet_csw_plus Optional PitchNet+ CSW index (100 = league avg).
#' @param pitches_per_pa_mult Optional pitcher-specific pitch-efficiency multiplier for `c99-v4.0`
#'   (`1.0` = league avg, `< 1` = efficient pitch-to-contact, `> 1` = high pitches/PA; bounds `[0.70, 1.40]`).
#' @export
PitcherProfile <- S7::new_class(
  "PitcherProfile",
  properties = list(
    player_id = S7::new_property(S7::class_character, default = "unknown"),
    name = S7::new_property(S7::class_character, default = "League Avg Pitcher"),
    hand = S7::new_property(S7::class_character, default = "R"),
    k_rate = S7::new_property(S7::class_numeric, default = 0.224),
    bb_rate = S7::new_property(S7::class_numeric, default = 0.095),
    hr_rate = S7::new_property(S7::class_numeric, default = 0.031),
    babip = S7::new_property(S7::class_numeric, default = 0.295),
    mean_bf = S7::new_property(S7::class_numeric, default = 22.5),
    hook_sd = S7::new_property(S7::class_numeric, default = 3.5),
    sd_k_rate = S7::new_property(S7::class_numeric, default = 0.020),
    sd_bb_rate = S7::new_property(S7::class_numeric, default = 0.012),
    sd_hr_rate = S7::new_property(S7::class_numeric, default = 0.006),
    pitchnet_csw_plus = S7::new_property(S7::class_numeric, default = 100.0),
    pitches_per_pa_mult = S7::new_property(S7::class_numeric, default = 1.0)
  ),
  validator = function(self) {
    if (length(self@hand) != 1L || !(self@hand %in% c("R", "L"))) {
      return("@hand must be 'R' or 'L'.")
    }
    nums <- c(self@k_rate, self@bb_rate, self@hr_rate, self@babip,
              self@mean_bf, self@hook_sd, self@sd_k_rate, self@sd_bb_rate,
              self@sd_hr_rate, self@pitchnet_csw_plus, self@pitches_per_pa_mult)
    if (any(!is.finite(nums))) return("All numeric pitcher properties must be finite.")
    if (length(self@pitches_per_pa_mult) != 1L || self@pitches_per_pa_mult < 0.70 || self@pitches_per_pa_mult > 1.40) {
      return("@pitches_per_pa_mult must be a single number in [0.70, 1.40].")
    }
    if (self@k_rate <= 0 || self@k_rate >= 0.75) return("@k_rate must be in (0, 0.75).")
    if (self@bb_rate <= 0 || self@bb_rate >= 0.40) return("@bb_rate must be in (0, 0.40).")
    if (self@hr_rate <= 0 || self@hr_rate >= 0.20) return("@hr_rate must be in (0, 0.20).")
    if (self@k_rate + self@bb_rate + self@hr_rate >= 0.90) {
      return("@k_rate + @bb_rate + @hr_rate must be < 0.90.")
    }
    if (self@babip < 0.15 || self@babip > 0.45) return("@babip must be in [0.15, 0.45].")
    if (self@mean_bf < 1 || self@hook_sd < 0) return("@mean_bf must be >= 1 and @hook_sd >= 0.")
    if (self@sd_k_rate < 0 || self@sd_bb_rate < 0 || self@sd_hr_rate < 0) {
      return("Uncertainty SDs must be >= 0.")
    }
    NULL
  }
)

#' S7 Class: Validated Batter Talent Profile
#'
#' Represents a batter's true-talent (or projected) 7-outcome plate-appearance
#' rates plus optional bat-tracking kinematics and epistemic uncertainty SDs.
#'
#' @param player_id Character MLBAM / Chadwick identifier.
#' @param name Batter display name.
#' @param hand Batting side: `"R"`, `"L"`, or `"S"` (switch).
#' @param k_rate Strikeout rate per PA.
#' @param bb_rate Walk + HBP rate per PA.
#' @param hr_rate Home run rate per PA.
#' @param single_rate Single rate per PA.
#' @param double_rate Double rate per PA.
#' @param triple_rate Triple rate per PA.
#' @param sd_k_rate Epistemic posterior SD on `k_rate` (default `0.018`).
#' @param sd_hr_rate Epistemic posterior SD on `hr_rate` (default `0.006`).
#' @param bat_speed Mean bat speed in mph (default `71.5`).
#' @param swing_length Mean swing length in feet (default `7.3`).
#' @export
BatterProfile <- S7::new_class(
  "BatterProfile",
  properties = list(
    player_id = S7::new_property(S7::class_character, default = "unknown"),
    name = S7::new_property(S7::class_character, default = "League Avg Batter"),
    hand = S7::new_property(S7::class_character, default = "R"),
    k_rate = S7::new_property(S7::class_numeric, default = 0.224),
    bb_rate = S7::new_property(S7::class_numeric, default = 0.095),
    hr_rate = S7::new_property(S7::class_numeric, default = 0.031),
    single_rate = S7::new_property(S7::class_numeric, default = 0.143),
    double_rate = S7::new_property(S7::class_numeric, default = 0.044),
    triple_rate = S7::new_property(S7::class_numeric, default = 0.004),
    sd_k_rate = S7::new_property(S7::class_numeric, default = 0.018),
    sd_hr_rate = S7::new_property(S7::class_numeric, default = 0.006),
    bat_speed = S7::new_property(S7::class_numeric, default = 71.5),
    swing_length = S7::new_property(S7::class_numeric, default = 7.3)
  ),
  validator = function(self) {
    if (length(self@hand) != 1L || !(self@hand %in% c("R", "L", "S"))) {
      return("@hand must be 'R', 'L', or 'S'.")
    }
    rates <- c(self@k_rate, self@bb_rate, self@hr_rate,
               self@single_rate, self@double_rate, self@triple_rate)
    if (any(!is.finite(rates)) || any(rates <= 0)) {
      return("All batter PA rates must be strictly positive and finite.")
    }
    if (sum(rates) >= 0.98) {
      return("Sum of non-OUT batter rates must be < 0.98.")
    }
    if (!is.finite(self@sd_k_rate) || self@sd_k_rate < 0 ||
        !is.finite(self@sd_hr_rate) || self@sd_hr_rate < 0) {
      return("Uncertainty SDs must be finite and >= 0.")
    }
    NULL
  }
)

#' S7 Class: Validated 9-Batter Lineup Specification
#'
#' @param team Three-letter MLB team abbreviation (e.g. `"LAD"`).
#' @param batters List of exactly 9 `BatterProfile` objects in batting order.
#' @export
LineupSpec <- S7::new_class(
  "LineupSpec",
  properties = list(
    team = S7::new_property(S7::class_character, default = "MLB"),
    batters = S7::new_property(S7::class_list)
  ),
  validator = function(self) {
    if (length(self@team) != 1L || !nzchar(self@team)) {
      return("@team must be a non-empty string.")
    }
    if (length(self@batters) != 9L) {
      return("@batters must contain exactly 9 BatterProfile objects.")
    }
    ok <- vapply(self@batters, function(b) S7::S7_inherits(b, BatterProfile), logical(1L))
    if (!all(ok)) {
      return("Every element of @batters must be a BatterProfile object.")
    }
    NULL
  }
)

#' S7 Class: Monte Carlo Game Simulation Configuration
#'
#' @param n_sims Integer number of Monte Carlo game replicates (default `2000L`).
#' @param seed Integer RNG seed for deterministic reproducibility (default `42L`).
#' @param park_hr_factor Ballpark HR multiplier (default `1.0`).
#' @param park_k_factor Ballpark K multiplier (default `1.0`).
#' @param park_hit_factor Ballpark non-HR hit multiplier (default `1.0`).
#' @param platoon_k_shift Additive K-rate shift for same-hand matchups (default `0.015`).
#' @param platoon_hr_shift Additive HR-rate shift for opposite-hand matchups (default `0.003`).
#' @param extra_innings_ghost Logical; start extra innings with runner on 2B (default `TRUE`).
#' @param propagate_uncertainty Logical; draw per-game talent uncertainty from SDs (default `TRUE`).
#' @param tto_fatigue Logical; apply Times-Through-the-Order starter fatigue multipliers
#'   (TTO 1 / 2 / 3+, default `FALSE` for backwards compatibility).
#' @param home_def_factor Home team defensive BABIP multiplier (`< 1` = elite defense, default `1.0`).
#' @param away_def_factor Away team defensive BABIP multiplier (`< 1` = elite defense, default `1.0`).
#' @param home_hfa_mult Optional in-engine home batting HR/hit multiplier (`1.0` = neutral, `~1.035` = ~53.4% HFA, default `1.0`).
#' @param sim_mode Simulation engine mode: `"pa_v3"` (default, static BF hook, `c99-v3.0`) or
#'   `"pitch_hook_v4"` (dynamic event-conditional pitch-count accumulation & quadratic EOI/mid-inning hook hazard, `c99-v4.0`).
#' @param leverage_bullpen Logical; split bullpen into empirical high-leverage (`inning >= 7 & |score_diff| <= 3`)
#'   vs. low-leverage tiers (default `FALSE`).
#' @param league_rates Named 7-element league PA event rate vector summing to `1.0`.
#' @export
SimConfig <- S7::new_class(
  "SimConfig",
  properties = list(
    n_sims = S7::new_property(S7::class_integer, default = 2000L),
    seed = S7::new_property(S7::class_integer, default = 42L),
    park_hr_factor = S7::new_property(S7::class_numeric, default = 1.0),
    park_k_factor = S7::new_property(S7::class_numeric, default = 1.0),
    park_hit_factor = S7::new_property(S7::class_numeric, default = 1.0),
    platoon_k_shift = S7::new_property(S7::class_numeric, default = 0.015),
    platoon_hr_shift = S7::new_property(S7::class_numeric, default = 0.003),
    extra_innings_ghost = S7::new_property(S7::class_logical, default = TRUE),
    propagate_uncertainty = S7::new_property(S7::class_logical, default = TRUE),
    tto_fatigue = S7::new_property(S7::class_logical, default = FALSE),
    home_def_factor = S7::new_property(S7::class_numeric, default = 1.0),
    away_def_factor = S7::new_property(S7::class_numeric, default = 1.0),
    home_hfa_mult = S7::new_property(S7::class_numeric, default = 1.0),
    sim_mode = S7::new_property(S7::class_character, default = "pa_v3"),
    leverage_bullpen = S7::new_property(S7::class_logical, default = FALSE),
    league_rates = S7::new_property(S7::class_numeric, default = quote(mlbr_league_pa_rates()))
  ),
  validator = function(self) {
    if (length(self@n_sims) != 1L || is.na(self@n_sims) || self@n_sims < 1L) {
      return("@n_sims must be an integer >= 1.")
    }
    if (length(self@seed) != 1L || is.na(self@seed)) {
      return("@seed must be a single non-NA integer.")
    }
    if (length(self@platoon_k_shift) != 1L || !is.finite(self@platoon_k_shift) ||
        length(self@platoon_hr_shift) != 1L || !is.finite(self@platoon_hr_shift)) {
      return("Platoon shifts must be single finite numbers.")
    }
    pf_vec <- c(self@park_hr_factor, self@park_k_factor, self@park_hit_factor,
                self@home_def_factor, self@away_def_factor, self@home_hfa_mult)
    if (length(self@park_hr_factor) != 1L || length(self@park_k_factor) != 1L ||
        length(self@park_hit_factor) != 1L || length(self@home_def_factor) != 1L ||
        length(self@away_def_factor) != 1L || length(self@home_hfa_mult) != 1L ||
        any(!is.finite(pf_vec)) || any(pf_vec <= 0)) {
      return("Park, defense, and HFA factors must be single strictly positive finite numbers.")
    }
    if (length(self@sim_mode) != 1L || !(self@sim_mode %in% c("pa_v3", "pitch_hook_v4"))) {
      return("@sim_mode must be 'pa_v3' or 'pitch_hook_v4'.")
    }
    if (length(self@leverage_bullpen) != 1L || is.na(self@leverage_bullpen)) {
      return("@leverage_bullpen must be a single non-NA logical.")
    }
    req_names <- c("SO", "BB", "HR", "1B", "2B", "3B", "OUT")
    if (!identical(names(self@league_rates), req_names) ||
        any(!is.finite(self@league_rates)) || any(self@league_rates <= 0) ||
        abs(sum(self@league_rates) - 1.0) > 1e-6) {
      return("@league_rates must be a named positive vector for SO,BB,HR,1B,2B,3B,OUT summing to 1.")
    }
    NULL
  }
)

# Internal helper: odds-ratio Log5 combiner for a single rate
.log5_rate <- function(p_bat, p_pit, p_lg) {
  eps <- 1e-6
  pb <- pmin(pmax(p_bat, eps), 1 - eps)
  pp <- pmin(pmax(p_pit, eps), 1 - eps)
  pl <- pmin(pmax(p_lg, eps), 1 - eps)
  ob <- pb / (1 - pb)
  op <- pp / (1 - pp)
  ol <- pl / (1 - pl)
  odds <- (ob * op) / ol
  odds / (1 + odds)
}

#' S7 Polymorphic Generic: 7-Outcome Matchup Event Probabilities
#'
#' Computes the 7-outcome plate-appearance probability distribution
#' `c("SO", "BB", "HR", "1B", "2B", "3B", "OUT")` for a pitcher-batter matchup
#' under a given simulation configuration.
#'
#' @param pitcher A `PitcherProfile` object.
#' @param batter A `BatterProfile` object.
#' @param config A `SimConfig` object (default `SimConfig()`).
#' @param ... Additional arguments reserved for future S7 methods.
#' @return Named numeric vector of length 7 summing strictly to `1.0`.
#' @export
matchup_event_probs <- S7::new_generic("matchup_event_probs", c("pitcher", "batter", "config"))

S7::method(matchup_event_probs, list(PitcherProfile, BatterProfile, SimConfig)) <-
  function(pitcher, batter, config) {
    lg <- config@league_rates

    # Switch hitters always take the platoon advantage
    same_hand <- (batter@hand != "S") && (batter@hand == pitcher@hand)
    k_shift <- if (same_hand) config@platoon_k_shift else -0.5 * config@platoon_k_shift
    hr_shift <- if (same_hand) -0.5 * config@platoon_hr_shift else config@platoon_hr_shift

    p_so <- .log5_rate(batter@k_rate, pitcher@k_rate, lg[["SO"]]) * config@park_k_factor + k_shift
    p_bb <- .log5_rate(batter@bb_rate, pitcher@bb_rate, lg[["BB"]])
    p_hr <- .log5_rate(batter@hr_rate, pitcher@hr_rate, lg[["HR"]]) * config@park_hr_factor + hr_shift

    p_so <- pmin(pmax(p_so, 0.02), 0.70)
    p_bb <- pmin(pmax(p_bb, 0.01), 0.35)
    p_hr <- pmin(pmax(p_hr, 0.002), 0.18)

    # Scale BIP hit rates by pitcher BABIP ratio & park hit factor
    bip_prob <- max(0.05, 1.0 - p_so - p_bb - p_hr)
    bat_bip_denom <- max(0.05, 1.0 - batter@k_rate - batter@bb_rate - batter@hr_rate)
    babip_mult <- (pitcher@babip / 0.295) * config@park_hit_factor

    p_1b <- bip_prob * (batter@single_rate / bat_bip_denom) * babip_mult
    p_2b <- bip_prob * (batter@double_rate / bat_bip_denom) * babip_mult
    p_3b <- bip_prob * (batter@triple_rate / bat_bip_denom) * babip_mult

    # Ensure non-OUT sum never exceeds 0.96 so OUT remains strictly positive
    hit_sum <- p_1b + p_2b + p_3b
    max_hit <- max(0.02, bip_prob * 0.85)
    if (hit_sum > max_hit) {
      scale_h <- max_hit / hit_sum
      p_1b <- p_1b * scale_h
      p_2b <- p_2b * scale_h
      p_3b <- p_3b * scale_h
    }
    p_out <- max(1e-6, 1.0 - (p_so + p_bb + p_hr + p_1b + p_2b + p_3b))

    probs <- c(SO = p_so, BB = p_bb, HR = p_hr, `1B` = p_1b, `2B` = p_2b, `3B` = p_3b, OUT = p_out)
    probs / sum(probs)
  }
