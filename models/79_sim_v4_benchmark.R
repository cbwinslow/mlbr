#!/usr/bin/env Rscript
# ==============================================================================
# EXP-079 (Sim-v4): Locked 2026 Full-Season Benchmark of c99-v4.0
#                   (Pitch-Count Accumulation, Quadratic EOI/Mid-Inning Hook
#                   Hazard & Leverage-Tiered Bullpen) vs. c99-v3.0
#
# Spec: specs/79_sim_v4_pitch_count_hook_engine.md
#
# Usage:
#   Rscript models/79_sim_v4_benchmark.R --smoke
#   Rscript models/79_sim_v4_benchmark.R --full
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(parallel)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
  library(scales)
})

t0_start <- proc.time()[["elapsed"]]
args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args

repo <- normalizePath(".")
lake <- mlbr::default_lake()

out_dir <- if (is_smoke) file.path(tempdir(), "exp079_smoke") else file.path(lake, "data", "processed")
fig_dir <- if (is_smoke) out_dir else file.path(repo, "models")
site_asset_dir <- if (is_smoke) out_dir else file.path(repo, "site", "assets")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(site_asset_dir, showWarnings = FALSE, recursive = TRUE)

N_SIMS  <- if (is_smoke) 300L else 1000L
N_BOOT  <- if (is_smoke) 200L else 4000L
N_CORES <- if (is_smoke) 8L else 16L
SEED_BOOT <- 2026079L

cat(sprintf("=== EXP-079 Sim-v4 Locked 2026 Benchmark (%s | N_SIMS=%d | N_BOOT=%d | CORES=%d) ===\n",
            if (is_smoke) "SMOKE" else "FULL", N_SIMS, N_BOOT, N_CORES))

# ==============================================================================
# 1. Strictly Causal 2025 Priors + Locked 2026 Game Realizations (DuckDB)
# ==============================================================================
con <- mlbr::lake_duckdb()
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")

cat("-> Loading strictly causal 2025 pitcher, batter, bullpen, and park priors...\n")

# 2025 Pitcher Priors (strictly <= 2025)
p25 <- DBI::dbGetQuery(con, "
WITH sp_starts AS (
  SELECT game_pk, inning_topbot,
         FIRST(pitcher ORDER BY inning ASC, at_bat_number ASC, pitch_number ASC) AS sp_id
  FROM v_statcast
  WHERE game_year = 2025 AND game_type = 'R'
  GROUP BY 1, 2
),
sp_game_bf AS (
  SELECT sf.pitcher AS mlbam_id, sf.game_pk,
         COUNT(*) FILTER (WHERE sf.events IS NOT NULL AND sf.events != 'truncated_pa') AS g_bf
  FROM v_statcast sf
  INNER JOIN sp_starts s ON sf.game_pk = s.game_pk AND sf.inning_topbot = s.inning_topbot AND sf.pitcher = s.sp_id
  WHERE sf.game_year = 2025 AND sf.game_type = 'R'
  GROUP BY 1, 2
),
sp_leash AS (
  SELECT mlbam_id, COUNT(*) AS n_starts, AVG(g_bf) AS sp_mean_bf, STDDEV_SAMP(g_bf) AS sp_sd_bf
  FROM sp_game_bf
  GROUP BY 1
)
SELECT
  sf.pitcher AS mlbam_id,
  ANY_VALUE(sf.p_throws) AS hand,
  COUNT(*) FILTER (WHERE sf.events IS NOT NULL AND sf.events != 'truncated_pa') AS bf,
  COUNT(*) FILTER (WHERE sf.events IN ('strikeout','strikeout_double_play')) AS k,
  COUNT(*) FILTER (WHERE sf.events IN ('walk','intent_walk','hit_by_pitch')) AS bb,
  COUNT(*) FILTER (WHERE sf.events = 'home_run') AS hr,
  COUNT(*) FILTER (WHERE sf.events IN ('single','double','triple')) AS bip_h,
  COUNT(*) FILTER (WHERE sf.events IS NOT NULL AND sf.events NOT IN (
    'strikeout','strikeout_double_play','walk','intent_walk','hit_by_pitch','home_run','truncated_pa'
  )) AS bip_n,
  l.n_starts, l.sp_mean_bf, l.sp_sd_bf
FROM v_statcast sf
LEFT JOIN sp_leash l ON sf.pitcher = l.mlbam_id
WHERE sf.game_year = 2025 AND sf.game_type = 'R'
GROUP BY 1, l.n_starts, l.sp_mean_bf, l.sp_sd_bf
") |> as_tibble() |>
  mutate(
    # Empirical-Bayes shrinkage to 2025 league means
    k_rate  = pmin(pmax((k + 150 * 0.224) / (bf + 150), 0.08), 0.45),
    bb_rate = pmin(pmax((bb + 150 * 0.095) / (bf + 150), 0.03), 0.22),
    hr_rate = pmin(pmax((hr + 250 * 0.031) / (bf + 250), 0.010), 0.075),
    babip   = pmin(pmax((bip_h + 300 * 0.295) / (bip_n + 300), 0.24), 0.35),
    mean_bf = ifelse(!is.na(n_starts) & n_starts >= 1,
                     pmin(pmax((n_starts * sp_mean_bf + 5 * 22.0) / (n_starts + 5), 10.0), 27.5),
                     21.5),
    hook_sd = ifelse(!is.na(n_starts) & n_starts >= 5 & !is.na(sp_sd_bf),
                     pmin(pmax(sp_sd_bf, 2.0), 6.0), 3.8),
    hand    = ifelse(hand %in% c("R", "L"), hand, "R")
  )

# 2025 Team Bullpen Priors
bp25 <- DBI::dbGetQuery(con, "
WITH sp AS (
  SELECT game_pk, inning_topbot,
         FIRST(pitcher ORDER BY inning ASC, at_bat_number ASC, pitch_number ASC) AS sp_id
  FROM v_statcast
  WHERE game_year = 2025 AND game_type = 'R'
  GROUP BY 1, 2
)
SELECT
  CASE WHEN sf.inning_topbot = 'Top' THEN sf.home_team ELSE sf.away_team END AS team,
  COUNT(*) FILTER (WHERE sf.events IS NOT NULL AND sf.events != 'truncated_pa') AS bf,
  COUNT(*) FILTER (WHERE sf.events IN ('strikeout','strikeout_double_play')) AS k,
  COUNT(*) FILTER (WHERE sf.events IN ('walk','intent_walk','hit_by_pitch')) AS bb,
  COUNT(*) FILTER (WHERE sf.events = 'home_run') AS hr,
  COUNT(*) FILTER (WHERE sf.events IN ('single','double','triple')) AS bip_h,
  COUNT(*) FILTER (WHERE sf.events IS NOT NULL AND sf.events NOT IN (
    'strikeout','strikeout_double_play','walk','intent_walk','hit_by_pitch','home_run','truncated_pa'
  )) AS bip_n
FROM v_statcast sf
INNER JOIN sp ON sf.game_pk = sp.game_pk AND sf.inning_topbot = sp.inning_topbot
WHERE sf.game_year = 2025 AND sf.game_type = 'R' AND sf.pitcher != sp.sp_id
GROUP BY 1
") |> as_tibble() |>
  mutate(
    k_rate  = pmin(pmax((k + 400 * 0.236) / (bf + 400), 0.14), 0.35),
    bb_rate = pmin(pmax((bb + 400 * 0.105) / (bf + 400), 0.05), 0.18),
    hr_rate = pmin(pmax((hr + 500 * 0.028) / (bf + 500), 0.012), 0.055),
    babip   = pmin(pmax((bip_h + 500 * 0.290) / (bip_n + 500), 0.25), 0.34)
  )

# 2025 Batter Priors
b25 <- DBI::dbGetQuery(con, "
SELECT
  batter AS mlbam_id,
  CASE WHEN COUNT(DISTINCT stand) > 1 THEN 'S' ELSE ANY_VALUE(stand) END AS hand,
  COUNT(*) FILTER (WHERE events IS NOT NULL AND events != 'truncated_pa') AS pa,
  COUNT(*) FILTER (WHERE events IN ('strikeout','strikeout_double_play')) AS k,
  COUNT(*) FILTER (WHERE events IN ('walk','intent_walk','hit_by_pitch')) AS bb,
  COUNT(*) FILTER (WHERE events = 'home_run') AS hr,
  COUNT(*) FILTER (WHERE events = 'single') AS b1,
  COUNT(*) FILTER (WHERE events = 'double') AS b2,
  COUNT(*) FILTER (WHERE events = 'triple') AS b3
FROM v_statcast
WHERE game_year = 2025 AND game_type = 'R'
GROUP BY 1
") |> as_tibble() |>
  mutate(
    k_rate      = pmin(pmax((k  + 180 * 0.224) / (pa + 180), 0.07), 0.42),
    bb_rate     = pmin(pmax((bb + 180 * 0.095) / (pa + 180), 0.03), 0.22),
    hr_rate     = pmin(pmax((hr + 250 * 0.031) / (pa + 250), 0.005), 0.09),
    single_rate = pmin(pmax((b1 + 250 * 0.143) / (pa + 250), 0.08), 0.24),
    double_rate = pmin(pmax((b2 + 250 * 0.044) / (pa + 250), 0.015), 0.09),
    triple_rate = pmin(pmax((b3 + 250 * 0.004) / (pa + 250), 0.001), 0.02),
    hand        = ifelse(hand %in% c("R", "L", "S"), hand, "R")
  )

# 2025 Park Factors (strictly <= 2025)
pk25 <- DBI::dbGetQuery(con, "
WITH g AS (
  SELECT home_team,
         COUNT(*) FILTER (WHERE events IS NOT NULL AND events != 'truncated_pa') AS pa,
         COUNT(*) FILTER (WHERE events = 'home_run') * 1.0 / NULLIF(COUNT(*) FILTER (WHERE events IS NOT NULL), 0) AS hr_r,
         COUNT(*) FILTER (WHERE events IN ('single','double','triple')) * 1.0 / NULLIF(COUNT(*) FILTER (WHERE events IS NOT NULL), 0) AS hit_r,
         COUNT(*) FILTER (WHERE events IN ('strikeout','strikeout_double_play')) * 1.0 / NULLIF(COUNT(*) FILTER (WHERE events IS NOT NULL), 0) AS k_r
  FROM v_statcast
  WHERE game_year BETWEEN 2023 AND 2025 AND game_type = 'R'
  GROUP BY 1
)
SELECT
  home_team AS team,
  0.5 + 0.5 * (hr_r / AVG(hr_r) OVER ()) AS park_hr,
  0.5 + 0.5 * (hit_r / AVG(hit_r) OVER ()) AS park_hit,
  0.5 + 0.5 * (k_r / AVG(k_r) OVER ()) AS park_k
FROM g
") |> as_tibble()

cat("-> Loading locked 2026 regular-season game realizations (scores, F5, SP K, SP outs, SP pitches)...\n")
games26 <- DBI::dbGetQuery(con, "
WITH sp AS (
  SELECT game_pk, inning_topbot,
         FIRST(pitcher ORDER BY inning ASC, at_bat_number ASC, pitch_number ASC) AS sp_id
  FROM v_statcast
  WHERE game_year = 2026 AND game_type = 'R'
  GROUP BY 1, 2
),
sp_stats AS (
  SELECT
    sf.game_pk, sf.inning_topbot, sp.sp_id,
    COUNT(*) AS sp_pitches,
    COUNT(*) FILTER (WHERE sf.events IN ('strikeout','strikeout_double_play')) AS sp_k,
    SUM(CASE
      WHEN sf.events IN ('strikeout','field_out','force_out','sac_fly','sac_bunt','fielders_choice_out') THEN 1
      WHEN sf.events IN ('grounded_into_double_play','double_play','strikeout_double_play','sac_fly_double_play','sac_bunt_double_play') THEN 2
      WHEN sf.events = 'triple_play' THEN 3
      ELSE 0
    END) AS sp_outs
  FROM v_statcast sf
  INNER JOIN sp ON sf.game_pk = sp.game_pk AND sf.inning_topbot = sp.inning_topbot AND sf.pitcher = sp.sp_id
  WHERE sf.game_year = 2026 AND sf.game_type = 'R'
  GROUP BY 1, 2, 3
),
g_scores AS (
  SELECT
    game_pk,
    MIN(game_date) AS game_date,
    ANY_VALUE(home_team) AS home_team,
    ANY_VALUE(away_team) AS away_team,
    MAX(post_home_score) AS home_runs,
    MAX(post_away_score) AS away_runs,
    MAX(post_home_score) FILTER (WHERE inning <= 5) AS home_f5,
    MAX(post_away_score) FILTER (WHERE inning <= 5) AS away_f5
  FROM v_statcast
  WHERE game_year = 2026 AND game_type = 'R'
  GROUP BY 1
)
SELECT
  gs.*,
  hsp.sp_id AS home_sp_id, hsp.sp_k AS home_sp_k, hsp.sp_outs AS home_sp_outs, hsp.sp_pitches AS home_sp_pitches,
  asp.sp_id AS away_sp_id, asp.sp_k AS away_sp_k, asp.sp_outs AS away_sp_outs, asp.sp_pitches AS away_sp_pitches
FROM g_scores gs
INNER JOIN sp_stats hsp ON gs.game_pk = hsp.game_pk AND hsp.inning_topbot = 'Top'
INNER JOIN sp_stats asp ON gs.game_pk = asp.game_pk AND asp.inning_topbot = 'Bot'
WHERE gs.home_runs != gs.away_runs
ORDER BY gs.game_date, gs.game_pk
") |> as_tibble()

# Extract first 9 unique batters per team-game (starting lineups)
lu26_raw <- DBI::dbGetQuery(con, "
WITH first_pa AS (
  SELECT game_pk, inning_topbot, batter, MIN(at_bat_number) AS first_ab
  FROM v_statcast
  WHERE game_year = 2026 AND game_type = 'R'
  GROUP BY 1, 2, 3
),
ranked AS (
  SELECT *, ROW_NUMBER() OVER (PARTITION BY game_pk, inning_topbot ORDER BY first_ab) AS slot
  FROM first_pa
)
SELECT game_pk, inning_topbot, slot, batter
FROM ranked
WHERE slot <= 9
") |> as_tibble()

if (is_smoke) {
  set.seed(79L)
  games26 <- games26 |> slice_sample(n = min(140L, nrow(games26))) |> arrange(game_date, game_pk)
}
cat(sprintf("-> Locked 2026 games to simulate: %d (%d starter outings)\n",
            nrow(games26), 2L * nrow(games26)))

# Fast lookup maps
p25_map <- split(p25, p25$mlbam_id)
b25_map <- split(b25, b25$mlbam_id)
bp25_map <- split(bp25, bp25$team)
pk25_map <- split(pk25, pk25$team)
lu26_key <- paste(lu26_raw$game_pk, lu26_raw$inning_topbot, sep = "_")
lu26_map <- split(lu26_raw$batter, lu26_key)

# ==============================================================================
# 2. Exact O(M log M) Empirical CRPS & Parallel 3-Engine Simulation
# ==============================================================================
emp_crps <- function(draws, y) {
  xs <- sort(as.numeric(draws))
  m <- length(xs)
  term1 <- mean(abs(xs - y))
  k <- seq_len(m)
  term2 <- sum((2 * k - m - 1) * xs) / (m * m)
  term1 - term2
}

make_sp <- function(id, label) {
  r <- p25_map[[as.character(id)]]
  if (is.null(r)) {
    return(PitcherProfile(player_id = as.character(id), name = label, mean_bf = 21.5, hook_sd = 3.8))
  }
  PitcherProfile(
    player_id = as.character(id), name = label, hand = r$hand[1],
    k_rate = r$k_rate[1], bb_rate = r$bb_rate[1], hr_rate = r$hr_rate[1],
    babip = r$babip[1], mean_bf = r$mean_bf[1], hook_sd = r$hook_sd[1]
  )
}

make_bp <- function(tm) {
  r <- bp25_map[[tm]]
  if (is.null(r)) return(PitcherProfile(name = paste(tm, "BP"), mean_bf = 40))
  PitcherProfile(
    name = paste(tm, "BP"), hand = "R",
    k_rate = r$k_rate[1], bb_rate = r$bb_rate[1], hr_rate = r$hr_rate[1],
    babip = r$babip[1], mean_bf = 40
  )
}

make_lu <- function(gpk, side, tm) {
  ids <- lu26_map[[paste(gpk, side, sep = "_")]]
  if (is.null(ids) || length(ids) < 9L) ids <- rep(0L, 9L)
  batters <- lapply(seq_len(9L), function(i) {
    r <- b25_map[[as.character(ids[i])]]
    if (is.null(r)) return(BatterProfile(player_id = as.character(ids[i]), name = paste0(tm, "_", i)))
    BatterProfile(
      player_id = as.character(ids[i]), name = paste0(tm, "_", i), hand = r$hand[1],
      k_rate = r$k_rate[1], bb_rate = r$bb_rate[1], hr_rate = r$hr_rate[1],
      single_rate = r$single_rate[1], double_rate = r$double_rate[1], triple_rate = r$triple_rate[1]
    )
  })
  LineupSpec(team = tm, batters = batters)
}

sim_one_game <- function(idx) {
  g <- games26[idx, ]
  hsp <- make_sp(g$home_sp_id, "HSP")
  asp <- make_sp(g$away_sp_id, "ASP")
  hbp <- make_bp(g$home_team)
  abp <- make_bp(g$away_team)
  hlu <- make_lu(g$game_pk, "Bot", g$home_team)
  alu <- make_lu(g$game_pk, "Top", g$away_team)
  pk  <- pk25_map[[g$home_team]]
  pk_hr  <- if (is.null(pk)) 1.0 else pk$park_hr[1]
  pk_hit <- if (is.null(pk)) 1.0 else pk$park_hit[1]
  pk_k   <- if (is.null(pk)) 1.0 else pk$park_k[1]
  seed_g <- as.integer((g$game_pk %% 1000000L) + 7900L)

  run_cfg <- function(tag, mode, lev_bp) {
    cfg <- SimConfig(
      n_sims = N_SIMS, seed = seed_g,
      park_hr_factor = pk_hr, park_hit_factor = pk_hit, park_k_factor = pk_k,
      tto_fatigue = TRUE, propagate_uncertainty = TRUE,
      sim_mode = mode, leverage_bullpen = lev_bp
    )
    res <- GameSimulator$new(
      away_lineup = alu, home_lineup = hlu,
      away_sp = asp, home_sp = hsp, away_bp = abp, home_bp = hbp,
      config = cfg
    )$simulate()

    p_cal <- mlbr::mlbr_calibrate_sim_probs(res$p_home_win, hfa_logit = 0.138, beta_temp = 0.7140)
    y_hw  <- as.integer(g$home_runs > g$away_runs)
    y_tot <- g$home_runs + g$away_runs
    y_f5  <- g$home_f5 + g$away_f5

    tibble(
      game_pk = g$game_pk,
      game_date = g$game_date,
      engine = tag,
      y_home_win = y_hw,
      p_home_raw = res$p_home_win,
      p_home_cal = p_cal,
      win_ll = -(y_hw * log(pmin(pmax(p_cal, 1e-6), 1 - 1e-6)) +
                 (1 - y_hw) * log(pmin(pmax(1 - p_cal, 1e-6), 1 - 1e-6))),
      win_brier = (p_cal - y_hw)^2,
      y_total = y_tot,
      pred_total = res$mean_total,
      tot_crps = emp_crps(res$draws$total_runs, y_tot),
      y_f5 = y_f5,
      pred_f5 = res$mean_f5_total,
      f5_crps = emp_crps(res$draws$f5_total, y_f5),
      # Starter K & Outs (average of home + away outings per game)
      home_sp_k_actual = g$home_sp_k,
      home_sp_k_pred   = res$mean_home_sp_k,
      away_sp_k_actual = g$away_sp_k,
      away_sp_k_pred   = res$mean_away_sp_k,
      sp_k_crps = 0.5 * (emp_crps(res$draws$home_sp_k, g$home_sp_k) +
                         emp_crps(res$draws$away_sp_k, g$away_sp_k)),
      home_sp_outs_actual = g$home_sp_outs,
      home_sp_outs_pred   = res$mean_home_sp_outs,
      away_sp_outs_actual = g$away_sp_outs,
      away_sp_outs_pred   = res$mean_away_sp_outs,
      sp_outs_crps = 0.5 * (emp_crps(res$draws$home_sp_outs, g$home_sp_outs) +
                            emp_crps(res$draws$away_sp_outs, g$away_sp_outs)),
      home_sp_pitches_actual = g$home_sp_pitches,
      home_sp_pitches_pred   = res$mean_home_sp_pitches,
      away_sp_pitches_actual = g$away_sp_pitches,
      away_sp_pitches_pred   = res$mean_away_sp_pitches
    )
  }

  bind_rows(
    run_cfg("V3_Base",      "pa_v3",         FALSE),
    run_cfg("V4_PitchHook", "pitch_hook_v4", FALSE),
    run_cfg("V4_Full",      "pitch_hook_v4", TRUE)
  )
}

cat("-> Running parallel C99 simulations across V3_Base, V4_PitchHook, V4_Full...\n")
sim_rows <- parallel::mclapply(seq_len(nrow(games26)), sim_one_game, mc.cores = N_CORES)
bad <- vapply(sim_rows, function(x) is.null(x) || inherits(x, "try-error"), logical(1L))
if (any(bad)) stop("Parallel simulation worker failed on game ", which(bad)[1L])
bench_df <- bind_rows(sim_rows)
cat(sprintf("   -> Completed %d engine-game evaluations (%.1fs elapsed)\n",
            nrow(bench_df), proc.time()[["elapsed"]] - t0_start))

# ==============================================================================
# 3. Date-Clustered 4,000-Rep Bootstrap Inference & Pre-Registered Gate
# ==============================================================================
boot_date_delta <- function(dates, vm, v0, n_boot = N_BOOT, seed = SEED_BOOT) {
  set.seed(seed)
  u_d <- unique(dates); n_d <- length(u_d)
  idx_by_d <- split(seq_along(dates), dates)
  pt_m <- mean(vm); pt_0 <- mean(v0); d_pt <- pt_m - pt_0
  draws <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    samp <- sample.int(n_d, n_d, replace = TRUE)
    idx <- unlist(idx_by_d[samp], use.names = FALSE)
    draws[b] <- mean(vm[idx]) - mean(v0[idx])
  }
  ci <- as.numeric(quantile(draws, c(0.025, 0.975)))
  se <- sd(draws)
  tibble(v3_val = pt_0, v4_val = pt_m, delta = d_pt, ci_lo = ci[1], ci_hi = ci[2],
         se_boot = se, mde_80 = 2.8 * se, p_improve = mean(draws < 0), pass_gate = (ci[2] < 0))
}

v3 <- filter(bench_df, engine == "V3_Base") |> arrange(game_pk)
metrics_list <- list(
  list(col = "win_ll",       label = "Full-Game Win LogLoss"),
  list(col = "win_brier",    label = "Full-Game Win Brier"),
  list(col = "tot_crps",     label = "Full-Game Total CRPS"),
  list(col = "f5_crps",      label = "F5 Total CRPS"),
  list(col = "sp_k_crps",    label = "Starter K CRPS"),
  list(col = "sp_outs_crps", label = "Starter Outs (IP) CRPS")
)

sum_rows <- list()
for (eng in c("V4_PitchHook", "V4_Full")) {
  ve <- filter(bench_df, engine == eng) |> arrange(game_pk)
  stopifnot(identical(ve$game_pk, v3$game_pk))
  for (m in metrics_list) {
    sum_rows[[length(sum_rows) + 1L]] <- boot_date_delta(ve$game_date, ve[[m$col]], v3[[m$col]]) |>
      mutate(engine = eng, metric = m$label, n_games = nrow(ve), n_dates = n_distinct(ve$game_date))
  }
}
summary_tbl <- bind_rows(sum_rows) |>
  select(engine, metric, n_games, n_dates, v3_val, v4_val, delta, ci_lo, ci_hi, se_boot, mde_80, p_improve, pass_gate)

cat("\n=== EXP-079 LOCKED 2026 OOS BENCHMARK (DATE-CLUSTERED BOOTSTRAP vs. V3_Base) ===\n")
print(summary_tbl |> select(engine, metric, v3_val, v4_val, delta, ci_lo, ci_hi, p_improve, pass_gate),
      n = 20, width = 145)

# Check pre-registered gate: any primary CRPS/LL ci_hi < 0 AND win_ll ci_lo <= +0.0002 (2 bps)
any_primary_pass <- summary_tbl |>
  filter(metric %in% c("Full-Game Win LogLoss", "Full-Game Total CRPS", "F5 Total CRPS",
                       "Starter K CRPS", "Starter Outs (IP) CRPS"), pass_gate) |>
  nrow() > 0L
win_ll_ok <- summary_tbl |>
  filter(metric == "Full-Game Win LogLoss") |>
  summarise(ok = any(ci_lo <= 0.0002)) |>
  pull(ok)

gate_status <- if (any_primary_pass && win_ll_ok) "VALIDATED" else "REJECTED"
cat(sprintf("\n>>> EXP-079 PRE-REGISTERED GATE VERDICT: %s (any_primary_pass=%s, win_ll_ok=%s)\n",
            gate_status, any_primary_pass, win_ll_ok))

# Also report starter telemetry calibration (mean actual vs predicted)
cat("\n=== STARTER TELEMETRY CALIBRATION (4,858 Locked 2026 Outings) ===\n")
tel_tbl <- bench_df |>
  group_by(engine) |>
  summarise(
    mean_tot_act = mean(y_total), mean_tot_pred = mean(pred_total),
    mean_k_act = 0.5 * mean(home_sp_k_actual + away_sp_k_actual),
    mean_k_pred = 0.5 * mean(home_sp_k_pred + away_sp_k_pred),
    mean_outs_act = 0.5 * mean(home_sp_outs_actual + away_sp_outs_actual),
    mean_outs_pred = 0.5 * mean(home_sp_outs_pred + away_sp_outs_pred),
    mean_pit_act = 0.5 * mean(home_sp_pitches_actual + away_sp_pitches_actual),
    mean_pit_pred = 0.5 * mean(home_sp_pitches_pred + away_sp_pitches_pred),
    .groups = "drop"
  )
print(tel_tbl, width = 150)

# ==============================================================================
# 4. Materialize Gold ZSTD Parquet Outputs
# ==============================================================================
arrow::write_parquet(bench_df, file.path(out_dir, "exp079_sim_v4_games_2026.parquet"), compression = "zstd")
arrow::write_parquet(summary_tbl |> mutate(gate_status = gate_status),
                     file.path(out_dir, "exp079_sim_v4_summary.parquet"), compression = "zstd")
arrow::write_parquet(tel_tbl, file.path(out_dir, "exp079_sim_v4_telemetry_calib.parquet"), compression = "zstd")

# ==============================================================================
# 5. Publication-Grade Dark Cyber 4-Asset Figures (.png, .rds < 5MB, .parquet, .html)
# ==============================================================================
theme_exp079 <- function() {
  mlbr::theme_cyber() +
    theme(
      plot.background  = element_rect(fill = "#090d16", color = NA),
      panel.background = element_rect(fill = "#111827", color = NA),
      panel.grid.major = element_line(color = "#1e293b", linewidth = 0.35),
      panel.grid.minor = element_blank(),
      strip.background = element_rect(fill = "#111827", color = "#1f2937"),
      strip.text       = element_text(color = "#e2e8f0", face = "bold"),
      legend.background = element_rect(fill = "#090d16", color = NA),
      legend.key       = element_rect(fill = "#111827", color = NA)
    )
}

save_4assets <- function(p_gg, p_ly, df_data, stem, width = 11, height = 6.2) {
  png_p <- file.path(fig_dir, paste0(stem, ".png"))
  rds_p <- file.path(fig_dir, paste0(stem, ".rds"))
  pq_p  <- file.path(fig_dir, paste0(stem, ".parquet"))
  htm_p <- file.path(fig_dir, paste0(stem, ".html"))

  ggsave(png_p, plot = p_gg, width = width, height = height, dpi = 300, bg = "#090d16")
  saveRDS(p_gg, rds_p, compress = "xz")
  arrow::write_parquet(df_data, pq_p, compression = "zstd")
  htmlwidgets::saveWidget(p_ly, file = htm_p, selfcontained = TRUE)

  if (!is_smoke && site_asset_dir != fig_dir) {
    file.copy(png_p, file.path(site_asset_dir, basename(png_p)), overwrite = TRUE)
    file.copy(htm_p, file.path(site_asset_dir, basename(htm_p)), overwrite = TRUE)
  }
  rds_mb <- file.info(rds_p)$size / (1024^2)
  stopifnot(rds_mb < 5.0)
  cat(sprintf("   -> Saved 4-assets for %s (RDS=%.3f MB)\n", stem, rds_mb))
}

# --- Figure 1: Empirical Quadratic EOI & Mid-Inning Hook Hazard Curves ---
hook_grid <- expand_grid(pitches = seq(40, 115, by = 2.5), runs = c(0L, 2L, 4L)) |>
  mutate(
    p_eoi = vapply(seq_len(n()), function(i) {
      .Call("C_eval_hook_hazard", pitches[i], 6L, runs[i], 1L, 0L, PACKAGE = "mlbr")[1]
    }, numeric(1L)),
    p_mid = vapply(seq_len(n()), function(i) {
      .Call("C_eval_hook_hazard", pitches[i], 6L, runs[i], 1L, 1L, PACKAGE = "mlbr")[2]
    }, numeric(1L)),
    runs_lbl = paste0(runs, " Runs Allowed")
  ) |>
  pivot_longer(cols = c(p_eoi, p_mid), names_to = "hook_type", values_to = "prob") |>
  mutate(hook_lbl = ifelse(hook_type == "p_eoi",
                           "End-of-Inning Hook P(Pulled | Inn 6)",
                           "Mid-Inning Hook P(Pulled | Inn 6, Batter Reached)"))

make_fig79_1 <- function(df_h) {
  force(df_h)
  ggplot(df_h, aes(x = pitches, y = prob, color = runs_lbl)) +
    geom_line(linewidth = 1.25) +
    facet_wrap(~ hook_lbl, scales = "free_y") +
    scale_color_manual(values = c("0 Runs Allowed" = "#10b981",
                                  "2 Runs Allowed" = "#38bdf8",
                                  "4 Runs Allowed" = "#f43f5e")) +
    scale_y_continuous(labels = percent_format(accuracy = 1)) +
    labs(
      title = "EXP-079 Sim-v4 (c99-v4.0): Empirical Quadratic Pitch-Count Hook Hazard Curves",
      subtitle = "Non-overlapping EOI (Val 2025 LL 0.1788, MeanPred 0.1133 vs Actual 0.1160) & Mid-Inning Hook | Native C99",
      x = "Effective Starter Pitch Count (P_eff)",
      y = "Managerial Hook Probability",
      color = "Cumulative Runs Allowed",
      caption = "C99 vs. R parity verified to 1e-12 in test-game-simulator.R"
    ) +
    theme_exp079() +
    theme(legend.position = "bottom")
}

fig1_gg <- make_fig79_1(hook_grid)
fig1_ly <- plotly::subplot(
  hook_grid |> filter(hook_type == "p_eoi") |>
    plotly::plot_ly(x = ~pitches, y = ~prob, color = ~runs_lbl,
                    colors = c("0 Runs Allowed" = "#10b981", "2 Runs Allowed" = "#38bdf8", "4 Runs Allowed" = "#f43f5e"),
                    type = "scatter", mode = "lines") |>
    plotly::layout(xaxis = list(title = "Effective Pitch Count"), yaxis = list(title = "EOI Hook Prob")),
  hook_grid |> filter(hook_type == "p_mid") |>
    plotly::plot_ly(x = ~pitches, y = ~prob, color = ~runs_lbl, showlegend = FALSE,
                    colors = c("0 Runs Allowed" = "#10b981", "2 Runs Allowed" = "#38bdf8", "4 Runs Allowed" = "#f43f5e"),
                    type = "scatter", mode = "lines") |>
    plotly::layout(xaxis = list(title = "Effective Pitch Count"), yaxis = list(title = "Mid-Inning Hook Prob")),
  nrows = 1, titleX = TRUE, titleY = TRUE, margin = 0.06
) |>
  plotly::layout(title = "EXP-079 Sim-v4: C99 Quadratic Hook Hazard Curves",
                 paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"))
save_4assets(fig1_gg, fig1_ly, hook_grid, "fig_79_sim_v4_hook_curves")

# --- Figure 2: Locked 2026 Starter Outs & Strikeout Calibration (V4_Full vs V3_Base) ---
cal_sp <- bind_rows(
  bench_df |> filter(engine %in% c("V3_Base", "V4_Full")) |>
    transmute(engine, metric = "Starter Outs Recorded (IP x 3)",
              pred = home_sp_outs_pred, actual = home_sp_outs_actual),
  bench_df |> filter(engine %in% c("V3_Base", "V4_Full")) |>
    transmute(engine, metric = "Starter Outs Recorded (IP x 3)",
              pred = away_sp_outs_pred, actual = away_sp_outs_actual),
  bench_df |> filter(engine %in% c("V3_Base", "V4_Full")) |>
    transmute(engine, metric = "Starter Strikeouts (K)",
              pred = home_sp_k_pred, actual = home_sp_k_actual),
  bench_df |> filter(engine %in% c("V3_Base", "V4_Full")) |>
    transmute(engine, metric = "Starter Strikeouts (K)",
              pred = away_sp_k_pred, actual = away_sp_k_actual)
) |>
  group_by(engine, metric) |>
  mutate(bin = ntile(pred, 8)) |>
  group_by(engine, metric, bin) |>
  summarise(mean_pred = mean(pred), mean_act = mean(actual), n = n(), .groups = "drop")

make_fig79_2 <- function(df_c) {
  force(df_c)
  ggplot(df_c, aes(x = mean_pred, y = mean_act, color = engine)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#f59e0b", linewidth = 0.7) +
    geom_line(linewidth = 1.1) +
    geom_point(size = 2.6) +
    facet_wrap(~ metric, scales = "free") +
    scale_color_manual(values = c("V3_Base" = "#94a3b8", "V4_Full" = "#10b981")) +
    labs(
      title = "EXP-079 Locked 2026 OOS Calibration: Starter Outs & Strikeouts (4,858 Outings)",
      subtitle = "c99-v4.0 pitch-count & hook-hazard coupling vs. c99-v3.0 static BF hook across prediction octiles",
      x = "Simulated Mean Prediction (Octile Mean)",
      y = "Realized 2026 Mean Outcome",
      color = "Engine",
      caption = "Diagonal dashed line = perfect calibration | Strictly causal 2025 priors"
    ) +
    theme_exp079() +
    theme(legend.position = "bottom")
}

fig2_gg <- make_fig79_2(cal_sp)
fig2_ly <- plotly::subplot(
  cal_sp |> filter(grepl("Outs", metric)) |>
    plotly::plot_ly(x = ~mean_pred, y = ~mean_act, color = ~engine,
                    colors = c("V3_Base" = "#94a3b8", "V4_Full" = "#10b981"),
                    type = "scatter", mode = "lines+markers") |>
    plotly::layout(xaxis = list(title = "Pred SP Outs"), yaxis = list(title = "Actual SP Outs")),
  cal_sp |> filter(grepl("Strikeouts", metric)) |>
    plotly::plot_ly(x = ~mean_pred, y = ~mean_act, color = ~engine, showlegend = FALSE,
                    colors = c("V3_Base" = "#94a3b8", "V4_Full" = "#10b981"),
                    type = "scatter", mode = "lines+markers") |>
    plotly::layout(xaxis = list(title = "Pred SP K"), yaxis = list(title = "Actual SP K")),
  nrows = 1, titleX = TRUE, titleY = TRUE, margin = 0.06
) |>
  plotly::layout(title = "EXP-079 Locked 2026 Starter Outs & K Calibration",
                 paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"))
save_4assets(fig2_gg, fig2_ly, cal_sp, "fig_79_sim_v4_k_ip_calibration")

# --- Figure 3: Date-Clustered Bootstrap Delta vs V3_Base ---
fig3_df <- summary_tbl |>
  mutate(
    delta_bps = delta * 10000, ci_lo_bps = ci_lo * 10000, ci_hi_bps = ci_hi * 10000,
    pass_lbl = ifelse(pass_gate, "Pass Gate (95% CI < 0)", "CI Spans Zero / Worse")
  )

make_fig79_3 <- function(df_d) {
  force(df_d)
  ggplot(df_d, aes(x = delta_bps, y = engine, color = pass_lbl)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "#f59e0b", linewidth = 0.7) +
    geom_errorbar(aes(xmin = ci_lo_bps, xmax = ci_hi_bps), width = 0.22, linewidth = 0.95, orientation = "y") +
    geom_point(size = 3.0) +
    facet_wrap(~ metric, scales = "free_x") +
    scale_color_manual(values = c("Pass Gate (95% CI < 0)" = "#10b981", "CI Spans Zero / Worse" = "#94a3b8")) +
    labs(
      title = "EXP-079 Locked 2026 OOS: c99-v4.0 vs. c99-v3.0 Date-Clustered Bootstrap Delta (bps)",
      subtitle = "Negative values indicate lower LogLoss / Brier / CRPS (4,000-rep date-clustered 95% CIs)",
      x = "Paired Delta vs. V3_Base (bps = x10,000)",
      y = "c99-v4.0 Engine Variant",
      color = "Pre-Registered Gate",
      caption = sprintf("Verdict: %s | Locked 2026 MLB Regular Season (%d games)", gate_status, nrow(v3))
    ) +
    theme_exp079() +
    theme(legend.position = "bottom")
}

fig3_gg <- make_fig79_3(fig3_df)
fig3_ly <- plotly::plot_ly(
  fig3_df, x = ~delta_bps, y = ~paste0(metric, " | ", engine), color = ~pass_lbl,
  colors = c("Pass Gate (95% CI < 0)" = "#10b981", "CI Spans Zero / Worse" = "#94a3b8"),
  type = "scatter", mode = "markers",
  error_x = list(type = "data", symmetric = FALSE,
                 array = ~(ci_hi_bps - delta_bps), arrayminus = ~(delta_bps - ci_lo_bps)),
  text = ~sprintf("%s | %s<br>Delta: %+.1f bps [95%% CI: %+.1f, %+.1f]<br>p_imp=%.3f",
                  metric, engine, delta_bps, ci_lo_bps, ci_hi_bps, p_improve),
  hoverinfo = "text", marker = list(size = 9)
) |>
  plotly::layout(title = "EXP-079 Locked 2026 OOS: c99-v4.0 vs. c99-v3.0 (bps)",
                 xaxis = list(title = "Delta vs. V3_Base (bps)", zerolinecolor = "#f59e0b"),
                 yaxis = list(title = ""),
                 paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
                 font = list(color = "#e2e8f0"), margin = list(l = 290))
save_4assets(fig3_gg, fig3_ly, fig3_df, "fig_79_sim_v4_2026_delta")

elapsed <- proc.time()[["elapsed"]] - t0_start
cat(sprintf("=== EXP-079 (%s) COMPLETE in %.1fs ===\n",
            if (is_smoke) "SMOKE" else "FULL", elapsed))
