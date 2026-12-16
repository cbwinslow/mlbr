test_that("S7 domain profiles validate bounds and compute exact simplex matchup probabilities", {
  # Fail-fast validation on bad inputs
  expect_error(PitcherProfile(hand = "X"), "hand")
  expect_error(PitcherProfile(k_rate = 0.95), "k_rate")
  expect_error(BatterProfile(hand = "Z"), "hand")
  expect_error(LineupSpec(team = "NYY", batters = list(BatterProfile())), "9 BatterProfile")

  cfg <- SimConfig(n_sims = 500L, seed = 99L)
  p_r <- PitcherProfile(name = "Ace RHP", hand = "R", k_rate = 0.30, bb_rate = 0.07, hr_rate = 0.025)
  b_r <- BatterProfile(name = "RHB", hand = "R", k_rate = 0.22, bb_rate = 0.09, hr_rate = 0.035)
  b_l <- BatterProfile(name = "LHB", hand = "L", k_rate = 0.22, bb_rate = 0.09, hr_rate = 0.035)

  pr_rvr <- matchup_event_probs(p_r, b_r, cfg)
  pr_rvl <- matchup_event_probs(p_r, b_l, cfg)

  expect_equal(sum(pr_rvr), 1.0, tolerance = 1e-12)
  expect_equal(sum(pr_rvl), 1.0, tolerance = 1e-12)
  expect_true(all(pr_rvr > 0) && all(pr_rvl > 0))

  # Platoon monotonicity: same-hand RvR has higher K and lower HR than opposite-hand RvL
  expect_gt(pr_rvr[["SO"]], pr_rvl[["SO"]])
  expect_lt(pr_rvr[["HR"]], pr_rvl[["HR"]])

  # Park factor monotonicity: Coors-like HR factor increases HR probability
  cfg_coors <- SimConfig(park_hr_factor = 1.30)
  pr_coors <- matchup_event_probs(p_r, b_l, cfg_coors)
  expect_gt(pr_coors[["HR"]], pr_rvl[["HR"]])
})

test_that("R6 GameSimulator is deterministic, coherent, and monotone in pitcher quality", {
  make_lineup <- function(team, k_rate = 0.224, hr_rate = 0.031) {
    batters <- lapply(1:9, function(i) {
      BatterProfile(
        player_id = paste0(team, "_", i),
        name = paste0(team, " Batter ", i),
        hand = if (i %% 3L == 0L) "L" else "R",
        k_rate = k_rate,
        hr_rate = hr_rate
      )
    })
    LineupSpec(team = team, batters = batters)
  }

  away_lu <- make_lineup("AWY")
  home_lu <- make_lineup("HOM")

  ace_sp <- PitcherProfile(name = "Ace", hand = "R", k_rate = 0.32, bb_rate = 0.06, hr_rate = 0.020, mean_bf = 24)
  weak_sp <- PitcherProfile(name = "Weak", hand = "R", k_rate = 0.14, bb_rate = 0.12, hr_rate = 0.050, mean_bf = 18)

  cfg <- SimConfig(n_sims = 600L, seed = 2026L, propagate_uncertainty = TRUE)

  sim <- GameSimulator$new(
    away_lineup = away_lu,
    home_lineup = home_lu,
    away_sp = weak_sp,
    home_sp = ace_sp,
    config = cfg
  )

  res1 <- sim$simulate()
  res2 <- sim$simulate()

  # Exact reproducibility with fixed seed
  expect_s3_class(res1, "mlbr_sim_result")
  expect_identical(res1$draws$home_runs, res2$draws$home_runs)
  expect_identical(res1$draws$home_sp_k, res2$draws$home_sp_k)

  # Home team with Ace SP vs Away Weak SP must be heavily favored and record more SP Ks
  expect_gt(res1$p_home_win, 0.58)
  expect_gt(res1$mean_home_sp_k, res1$mean_away_sp_k + 2.0)

  # Coherent market pricing helpers
  tot_p <- sim_total_probs(res1, line = 8.5)
  expect_equal(sum(tot_p), 1.0, tolerance = 1e-12)
  expect_equal(tot_p[["push"]], 0.0)

  k_lad <- sim_k_ladder(res1, side = "home", thresholds = 3:9)
  expect_equal(nrow(k_lad), 7L)
  # Monotone non-increasing survival ladder
  expect_true(all(diff(k_lad$p_ge) <= 0))

  # MLB Rule 7.01(g)(3) walk-off invariant: extra-inning home wins cannot exceed +4 runs
  extra_home_wins <- res1$draws[res1$draws$innings >= 10L & res1$draws$home_runs > res1$draws$away_runs, ]
  if (nrow(extra_home_wins) > 0L) {
    expect_true(all((extra_home_wins$home_runs - extra_home_wins$away_runs) <= 4L))
  }

  # Exact machine-precision parity between S7 matchup_event_probs() and vectorized .build_lineup_cdf_fast()
  lu_arr <- mlbr:::.extract_lineup_arrays(home_lu)
  lg <- cfg@league_rates
  cfg_vals <- list(
    park_hr_factor = cfg@park_hr_factor,
    park_k_factor = cfg@park_k_factor,
    park_hit_factor = cfg@park_hit_factor,
    platoon_k_shift = cfg@platoon_k_shift,
    platoon_hr_shift = cfg@platoon_hr_shift,
    lg_so = lg[["SO"]], lg_bb = lg[["BB"]], lg_hr = lg[["HR"]]
  )
  fast_cdf <- mlbr:::.build_lineup_cdf_fast(
    ace_sp@hand, ace_sp@k_rate, ace_sp@bb_rate, ace_sp@hr_rate, ace_sp@babip, lu_arr, cfg_vals
  )
  s7_cdf <- t(vapply(home_lu@batters, function(b) cumsum(matchup_event_probs(ace_sp, b, cfg)), numeric(7L)))
  s7_cdf[, 7L] <- 1.0
  expect_equal(unname(fast_cdf), unname(s7_cdf), tolerance = 1e-12)
})


test_that("mlbr_simulate_slate is deterministic across sequential and parallel cores", {
  mk_lineup <- function(team) {
    LineupSpec(team = team, batters = lapply(1:9, function(i) BatterProfile(name = paste0(team, i))))
  }
  mk_game <- function(id, seed) {
    list(
      game_id = id,
      away_sp = PitcherProfile(name = "ASP", k_rate = 0.25, mean_bf = 23),
      home_sp = PitcherProfile(name = "HSP", k_rate = 0.22, mean_bf = 24),
      away_bp = PitcherProfile(name = "ABP", k_rate = 0.24),
      home_bp = PitcherProfile(name = "HBP", k_rate = 0.24),
      away_lineup = mk_lineup("AWY"),
      home_lineup = mk_lineup("HOM"),
      config = SimConfig(n_sims = 120L, seed = seed)
    )
  }
  slate <- list(mk_game("G1", 101L), mk_game("G2", 202L), mk_game("G3", 303L))
  res_seq <- mlbr_simulate_slate(slate, cores = 1L)
  res_par <- mlbr_simulate_slate(slate, cores = 2L)

  expect_equal(nrow(res_seq), 3L)
  expect_equal(res_seq$p_home_win, res_par$p_home_win, tolerance = 1e-12)
  expect_equal(res_seq$mean_total, res_par$mean_total, tolerance = 1e-12)
  expect_equal(res_seq$mean_home_sp_k, res_par$mean_home_sp_k, tolerance = 1e-12)
  expect_error(mlbr_simulate_slate(list()), "non-empty list")
})


test_that("Native C GameSimulator engine supports TTO fatigue, team defense, and 10k-game speed", {
  mk_lu <- function(tm) {
    LineupSpec(team = tm, batters = lapply(1:9, function(i) BatterProfile(name = paste0(tm, i))))
  }
  sp_long <- PitcherProfile(name = "Workhorse", mean_bf = 28, hook_sd = 1.0, sd_k_rate = 0)
  bp <- PitcherProfile(name = "BP", k_rate = 0.24)
  lu_a <- mk_lu("AWY"); lu_h <- mk_lu("HOM")

  # Elite home defense (0.90 BABIP multiplier) reduces away runs and lifts p_home_win
  sim_neut <- GameSimulator$new(away_sp = sp_long, home_sp = sp_long, away_bp = bp, home_bp = bp,
                                away_lineup = lu_a, home_lineup = lu_h,
                                config = SimConfig(n_sims = 3000L, seed = 77L, home_def_factor = 1.0))$simulate()
  sim_def  <- GameSimulator$new(away_sp = sp_long, home_sp = sp_long, away_bp = bp, home_bp = bp,
                                away_lineup = lu_a, home_lineup = lu_h,
                                config = SimConfig(n_sims = 3000L, seed = 77L, home_def_factor = 0.90))$simulate()
  expect_lt(sim_def$mean_away_runs, sim_neut$mean_away_runs - 0.15)
  expect_gt(sim_def$p_home_win, sim_neut$p_home_win + 0.02)

  # TTO fatigue enabled with long leash (28 BF -> heavy TTO 3+) alters K/runs cleanly
  sim_tto <- GameSimulator$new(away_sp = sp_long, home_sp = sp_long, away_bp = bp, home_bp = bp,
                               away_lineup = lu_a, home_lineup = lu_h,
                               config = SimConfig(n_sims = 3000L, seed = 77L, tto_fatigue = TRUE))$simulate()
  expect_true(is.finite(sim_tto$mean_total) && sim_tto$mean_total > 6 && sim_tto$mean_total < 13)

  # Speed check: 10,000 full 9-inning MLB games in C must run in < 2.0 seconds
  t0 <- proc.time()
  sim_fast <- GameSimulator$new(away_sp = sp_long, home_sp = sp_long, away_bp = bp, home_bp = bp,
                                away_lineup = lu_a, home_lineup = lu_h,
                                config = SimConfig(n_sims = 10000L, seed = 99L, tto_fatigue = TRUE))$simulate()
  elapsed <- (proc.time() - t0)[["elapsed"]]
  expect_lt(elapsed, 2.0)
  expect_equal(sim_fast$n_sims, 10000L)
})


test_that("mlbr_calibrate_sim_probs applies temperature scaling, HFA, and hybrid stacking", {
  # Scalar & vector calibration: beta_temp < 1 pulls extreme probabilities toward 0.5 + HFA
  p_raw <- c(0.30, 0.50, 0.70)
  p_cal <- mlbr_calibrate_sim_probs(p_raw, hfa_logit = 0.138, beta_temp = 0.725)
  expect_length(p_cal, 3L)
  expect_equal(p_cal[2], stats::plogis(0.138), tolerance = 1e-12)
  expect_lt(p_cal[3], stats::plogis(stats::qlogis(0.70) + 0.138))
  expect_gt(p_cal[1], stats::plogis(stats::qlogis(0.30) + 0.138))

  # Hybrid logit stack with p_macro lies strictly between calibrated MC and Macro
  p_mac <- c(0.45, 0.52, 0.60)
  p_stk <- mlbr_calibrate_sim_probs(p_raw, p_macro = p_mac, hfa_logit = 0.138, beta_temp = 0.725, w_mc = 0.55)
  expect_true(all(p_stk > pmin(p_cal, p_mac) - 1e-12 & p_stk < pmax(p_cal, p_mac) + 1e-12))

  # Accepts mlbr_sim_result objects directly
  mk_lu <- function(tm) LineupSpec(team = tm, batters = lapply(1:9, function(i) BatterProfile(name = paste0(tm, i))))
  sim_res <- GameSimulator$new(
    away_sp = PitcherProfile(), home_sp = PitcherProfile(),
    away_lineup = mk_lu("A"), home_lineup = mk_lu("H"),
    config = SimConfig(n_sims = 100L, seed = 1L)
  )$simulate()
  expect_length(mlbr_calibrate_sim_probs(sim_res), 1L)

  # Fail-fast validation on bad inputs & boundary clipping
  p_ext <- mlbr_calibrate_sim_probs(c(0, 1), hfa_logit = 0.138, beta_temp = 0.725)
  expect_true(all(is.finite(p_ext) & p_ext > 0 & p_ext < 1))
  expect_equal(mlbr_calibrate_sim_probs(0.60, p_macro = 0.52, w_mc = 0), 0.52, tolerance = 1e-12)
  expect_equal(mlbr_calibrate_sim_probs(0.60, p_macro = 0.52, w_mc = 1),
               mlbr_calibrate_sim_probs(0.60), tolerance = 1e-12)
  expect_error(mlbr_calibrate_sim_probs(c(-0.1, 0.5)), "finite probabilities")
  expect_error(mlbr_calibrate_sim_probs(NA_real_), "finite probabilities")
  expect_error(mlbr_calibrate_sim_probs(0.5, beta_temp = 0), "beta_temp")
  expect_error(mlbr_calibrate_sim_probs(c(0.5, 0.6), p_macro = 0.5), "matching")
  expect_error(sim_total_probs(sim_res, NA_real_), "single finite")
  expect_error(sim_k_ladder(sim_res, thresholds = numeric(0)), "non-empty finite")
})

test_that("C_sim_mlb_games enforces strict TYPEOF guards on direct .Call()", {
  expect_error(
    .Call(
      "C_sim_mlb_games",
      10.0, # double instead of integer
      0L, 0.22, 0.08, 0.03, 0.295,
      0L, 0.22, 0.08, 0.03, 0.295,
      rep(22L, 10L), rep(22L, 10L),
      rep(0.1, 63L), rep(0.1, 63L),
      rep(0L, 9L), rep(0.22, 9L), rep(0.08, 9L), rep(0.03, 9L), rep(0.15, 9L), rep(0.05, 9L), rep(0.005, 9L),
      rep(0L, 9L), rep(0.22, 9L), rep(0.08, 9L), rep(0.03, 9L), rep(0.15, 9L), rep(0.05, 9L), rep(0.005, 9L),
      rep(1.0, 12L),
      PACKAGE = "mlbr"
    ),
    "n_sim must be a single integer"
  )

  # NaN guard (review G-6 / G-7): NaN in cfg or rates must fail fast, never fall through to OUT
  bad_cfg <- rep(1.0, 12L); bad_cfg[11] <- NaN
  expect_error(
    .Call(
      "C_sim_mlb_games",
      10L,
      0L, 0.22, 0.08, 0.03, 0.295,
      0L, 0.22, 0.08, 0.03, 0.295,
      rep(22L, 10L), rep(22L, 10L),
      rep(0.1, 63L), rep(0.1, 63L),
      rep(0L, 9L), rep(0.22, 9L), rep(0.08, 9L), rep(0.03, 9L), rep(0.15, 9L), rep(0.05, 9L), rep(0.005, 9L),
      rep(0L, 9L), rep(0.22, 9L), rep(0.08, 9L), rep(0.03, 9L), rep(0.15, 9L), rep(0.05, 9L), rep(0.005, 9L),
      bad_cfg,
      PACKAGE = "mlbr"
    ),
    "non-finite"
  )

  # Engine version guard (review A-01)
  mk_lu <- function(tm) LineupSpec(team = tm, batters = lapply(1:9, function(i) BatterProfile(name = paste0(tm, i))))
  sim_res <- GameSimulator$new(
    away_sp = PitcherProfile(), home_sp = PitcherProfile(),
    away_lineup = mk_lu("A"), home_lineup = mk_lu("H"),
    config = SimConfig(n_sims = 50L, seed = 2L)
  )$simulate()
  expect_equal(sim_res$sim_engine_version, "c99-v3.0")
  expect_length(mlbr_calibrate_sim_probs(sim_res, expected_engine_version = "c99-v3.0"), 1L)
  expect_error(mlbr_calibrate_sim_probs(sim_res, expected_engine_version = "c99-v1.0"), "engine version mismatch")
})

test_that("C_build_lineup_cdf matches R .build_lineup_cdf_fast to 1e-12 (review A-07) and home_hfa_mult lifts HFA (A-04)", {
  batters <- lapply(1:9, function(i) {
    BatterProfile(
      name = paste0("B", i),
      hand = c("R", "L", "S")[(i %% 3L) + 1L],
      k_rate = 0.16 + 0.015 * i, bb_rate = 0.07 + 0.005 * i, hr_rate = 0.02 + 0.004 * i,
      single_rate = 0.145, double_rate = 0.045, triple_rate = 0.004
    )
  })
  lu <- LineupSpec(team = "TST", batters = batters)
  lu_df <- list(
    hand = vapply(batters, function(b) b@hand, character(1)),
    k_rate = vapply(batters, function(b) b@k_rate, numeric(1)),
    bb_rate = vapply(batters, function(b) b@bb_rate, numeric(1)),
    hr_rate = vapply(batters, function(b) b@hr_rate, numeric(1)),
    single_rate = vapply(batters, function(b) b@single_rate, numeric(1)),
    double_rate = vapply(batters, function(b) b@double_rate, numeric(1)),
    triple_rate = vapply(batters, function(b) b@triple_rate, numeric(1))
  )
  lg <- mlbr_league_pa_rates()
  cfg_vals <- list(
    park_k_factor = 1.02, park_hr_factor = 1.05, park_hit_factor = 0.98 * 0.99,
    platoon_k_shift = 0.015, platoon_hr_shift = 0.003,
    lg_so = lg[["SO"]], lg_bb = lg[["BB"]], lg_hr = lg[["HR"]]
  )
  r_cdf <- mlbr:::.build_lineup_cdf_fast("L", 0.25, 0.075, 0.032, 0.290, lu_df, cfg_vals)
  enc_h <- function(h) as.integer(match(h, c("R", "L", "S")) - 1L)
  c_cdf_vec <- .Call(
    "C_build_lineup_cdf",
    enc_h("L"), as.numeric(c(0.25, 0.075, 0.032, 0.290)),
    enc_h(lu_df$hand), as.numeric(lu_df$k_rate), as.numeric(lu_df$bb_rate),
    as.numeric(lu_df$hr_rate), as.numeric(lu_df$single_rate), as.numeric(lu_df$double_rate), as.numeric(lu_df$triple_rate),
    as.numeric(c(1.02, 1.05, 0.98, 0.99, 0.015, 0.003, lg[["SO"]], lg[["BB"]], lg[["HR"]], 1.0, 1.0, 1.0)),
    PACKAGE = "mlbr"
  )
  c_cdf <- matrix(c_cdf_vec, nrow = 9L, ncol = 7L, byrow = TRUE)
  expect_equal(c_cdf, unname(r_cdf), tolerance = 1e-12)

  # In-engine HFA multiplier lifts both full-game ML and F5 on identical teams
  sim_hfa <- GameSimulator$new(
    away_sp = PitcherProfile(), home_sp = PitcherProfile(),
    away_lineup = lu, home_lineup = lu,
    config = SimConfig(n_sims = 4000L, seed = 74L, home_hfa_mult = 1.045, propagate_uncertainty = FALSE)
  )$simulate()
  expect_gt(sim_hfa$p_home_win, 0.515)
  expect_gt(sim_hfa$p_home_f5, sim_hfa$p_away_f5)
})


test_that("c99-v4.0 pitch-count & hook-hazard engine matches R hook formulas to 1e-12 and obeys physical invariants", {
  # 1. Exact 1e-12 C-vs-R parity for EOI and mid-inning hook hazards (SPEC-79)
  cases <- list(
    list(p = 65.0, inn = 4L, r = 1L, d = 1L, rch = 0L),
    list(p = 92.5, inn = 6L, r = 3L, d = 2L, rch = 1L),
    list(p = 108.0, inn = 7L, r = 0L, d = 5L, rch = 0L)
  )
  for (cc in cases) {
    c_val <- .Call("C_eval_hook_hazard", cc$p, cc$inn, cc$r, cc$d, cc$rch, PACKAGE = "mlbr")
    r_eoi <- stats::plogis(-8.707589860 + 0.061669449 * cc$p + 0.001527389 * (cc$p - 60.0)^2 +
                           0.272192778 * cc$inn + 0.272022621 * cc$r + 0.018247676 * cc$d)
    r_mid <- stats::plogis(-10.30661590 + 0.08259563 * cc$p - 0.07936443 * cc$inn +
                           0.23719128 * cc$r + 1.49408378 * cc$rch)
    expect_equal(c_val[1], r_eoi, tolerance = 1e-12)
    expect_equal(c_val[2], r_mid, tolerance = 1e-12)
  }

  # 2. SimConfig validation on sim_mode and leverage_bullpen
  expect_error(SimConfig(sim_mode = "invalid_v99"), "sim_mode")
  expect_error(SimConfig(leverage_bullpen = NA), "leverage_bullpen")

  # 3. Full c99-v4.0 simulation invariants, pitch/outs telemetry, speed, and monotonicity
  mk_lu <- function(tm) LineupSpec(team = tm, batters = lapply(1:9, function(i) BatterProfile(name = paste0(tm, i))))
  lu_a <- mk_lu("AWY"); lu_h <- mk_lu("HOM")
  sp_short <- PitcherProfile(name = "ShortLeash", mean_bf = 16.0, k_rate = 0.22)
  sp_work  <- PitcherProfile(name = "Workhorse",  mean_bf = 25.5, k_rate = 0.26)
  bp <- PitcherProfile(name = "BP", k_rate = 0.24)

  sim_v4 <- GameSimulator$new(
    away_sp = sp_short, home_sp = sp_work, away_bp = bp, home_bp = bp,
    away_lineup = lu_a, home_lineup = lu_h,
    config = SimConfig(n_sims = 3000L, seed = 79L, sim_mode = "pitch_hook_v4",
                       tto_fatigue = TRUE, leverage_bullpen = TRUE)
  )$simulate()

  expect_equal(sim_v4$sim_engine_version, "c99-v4.0")
  expect_true(all(sim_v4$draws$home_sp_pitches > 0L & sim_v4$draws$home_sp_pitches <= 145L))
  expect_true(all(sim_v4$draws$away_sp_pitches > 0L & sim_v4$draws$away_sp_pitches <= 145L))
  expect_true(all(sim_v4$draws$home_sp_outs >= 0L & sim_v4$draws$home_sp_outs <= 27L))
  # Workhorse (mean_bf=25.5) must record strictly more outs and pitches than ShortLeash (16.0)
  expect_gt(sim_v4$mean_home_sp_outs, sim_v4$mean_away_sp_outs + 2.5)
  expect_gt(sim_v4$mean_home_sp_pitches, sim_v4$mean_away_sp_pitches + 8.0)
  # Realistic MLB starter pitch count range (~75-100 pitches for workhorse)
  expect_true(sim_v4$mean_home_sp_pitches > 70 && sim_v4$mean_home_sp_pitches < 110)
})


test_that("mlbr v0.4.1 supports pitches_per_pa_mult and live mid-game simulate_live() checkpoints", {
  expect_error(PitcherProfile(pitches_per_pa_mult = 0.50), "pitches_per_pa_mult")
  expect_error(PitcherProfile(pitches_per_pa_mult = 1.60), "pitches_per_pa_mult")

  mk_lu <- function(tm) LineupSpec(team = tm, batters = lapply(1:9, function(i) BatterProfile(name = paste0(tm, i))))
  lu_a <- mk_lu("AWY"); lu_h <- mk_lu("HOM")
  sp_eff   <- PitcherProfile(name = "Efficient",  mean_bf = 22.5, pitches_per_pa_mult = 0.85)
  sp_nib   <- PitcherProfile(name = "Nibbler",    mean_bf = 22.5, pitches_per_pa_mult = 1.20)
  bp <- PitcherProfile(name = "BP", k_rate = 0.24)

  sim_eff <- GameSimulator$new(
    away_sp = sp_nib, home_sp = sp_eff, away_bp = bp, home_bp = bp,
    away_lineup = lu_a, home_lineup = lu_h,
    config = SimConfig(n_sims = 2500L, seed = 81L, sim_mode = "pitch_hook_v4",
                       tto_fatigue = TRUE, leverage_bullpen = TRUE)
  )$simulate()
  # Efficient pitcher (0.85x) must record strictly more outs than Nibbler (1.20x) with identical rates & mean_bf
  expect_gt(sim_eff$mean_home_sp_outs, sim_eff$mean_away_sp_outs + 1.5)

  # Live mid-game checkpoint: Top 7th, Home leading 5-1, Home SP at 88 pitches & 6 K so far
  sim_live <- sim_eff$draws
  live_res <- GameSimulator$new(
    away_sp = sp_eff, home_sp = sp_eff, away_bp = bp, home_bp = bp,
    away_lineup = lu_a, home_lineup = lu_h,
    config = SimConfig(n_sims = 2000L, seed = 82L, sim_mode = "pitch_hook_v4",
                       tto_fatigue = TRUE, leverage_bullpen = TRUE)
  )$simulate_live(
    inning = 7L, away_score = 1L, home_score = 5L,
    home_sp_pitches = 88L, away_sp_pitches = 95L,
    home_sp_bf = 23L, away_sp_bf = 25L,
    home_sp_k_so_far = 6L, away_sp_k_so_far = 4L,
    home_sp_outs_so_far = 18L, away_sp_outs_so_far = 18L,
    away_sp_pulled = TRUE
  )
  # Leading 5-1 entering 7th => Home Win Prob must be > 0.85; final SP K >= 6; pulled away SP K == 4
  expect_gt(live_res$p_home_win, 0.85)
  expect_true(all(live_res$draws$home_sp_k >= 6L))
  expect_true(all(live_res$draws$away_sp_k == 4L))
  expect_true(all(live_res$draws$home_runs >= 5L & live_res$draws$away_runs >= 1L))
})
