#!/usr/bin/env Rscript
# 70_ols_pn21_temp_calibration_and_kalshi.R
# EXP-070: OLS-Calibrated Level 2 PitchNet v2.1 -> Level 4 C99 GameSimulator v2
# Bridge + Strictly Causal 2025-Fit Post-Simulation Temperature Calibration +
# 2025-Fit Optimal Hybrid Stack + Real-Price 2026 Kalshi KXMLBGAME Audit.

suppressPackageStartupMessages({
  library(DBI)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(arrow)
  library(data.table)
})

library(mlbr)

t0 <- proc.time()
lake <- default_lake()
out_dir <- file.path(lake, "data", "processed")
gold_dir <- file.path(lake, "data", "gold")
n_cores <- min(parallel::detectCores(logical = FALSE), 16L)

cat(sprintf("=== EXP-070: OLS PitchNet v2.1 Bridge + 2025 Temperature Calibration + Kalshi Audit [cores=%d] ===\n", n_cores))

# ------------------------------------------------------------------------------
# Helpers
# ------------------------------------------------------------------------------
map_statcast_to_retro <- function(tm) {
  rec <- c(
    LAA = "ANA", CHC = "CHN", CWS = "CHA", LAD = "LAN", NYY = "NYA",
    NYM = "NYN", SD = "SDN", SF = "SFN", STL = "SLN", TB = "TBA",
    KC = "KCA", WSH = "WAS", ATH = "OAK", AZ = "ARI"
  )
  ifelse(tm %in% names(rec), unname(rec[tm]), tm)
}

map_fg_to_statcast <- function(tm) {
  rec <- c(
    ARI = "AZ", CHW = "CWS", KCR = "KC", OAK = "ATH",
    SDP = "SD", SFG = "SF", TBR = "TB", WSN = "WSH"
  )
  ifelse(tm %in% names(rec), unname(rec[tm]), tm)
}

make_hash_idx <- function(keys) {
  e <- new.env(hash = TRUE, parent = emptyenv(), size = max(length(keys), 16L))
  for (k in seq_along(keys)) assign(keys[k], k, envir = e)
  e
}
hash_get <- function(env, key) get0(key, envir = env, ifnotfound = NA_integer_)

date_cluster_boot_diff <- function(loss_a, loss_b, dates, B = 1000L, seed = 2026070L) {
  diff_vec <- loss_b - loss_a
  u_d <- sort(unique(as.character(dates)))
  d_idx <- match(as.character(dates), u_d)
  s_d <- as.numeric(tapply(diff_vec, d_idx, sum))
  n_d <- as.numeric(tabulate(d_idx, nbins = length(u_d)))
  k_d <- length(u_d)
  set.seed(seed)
  draws <- numeric(B)
  for (b in seq_len(B)) {
    samp <- sample.int(k_d, size = k_d, replace = TRUE)
    draws[b] <- sum(s_d[samp]) / sum(n_d[samp])
  }
  list(
    point = mean(diff_vec),
    ci_lo = unname(stats::quantile(draws, 0.025)),
    ci_hi = unname(stats::quantile(draws, 0.975)),
    p_lt_0 = mean(draws < 0)
  )
}

row_bin_ll <- function(y, p, eps = 1e-6) {
  pc <- pmin(pmax(p, eps), 1 - eps)
  -(y * log(pc) + (1 - y) * log(1 - pc))
}

con <- lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

# ------------------------------------------------------------------------------
# 1. Load Core Multi-Season Data (2022-2026) Once
# ------------------------------------------------------------------------------
cat("Loading 2022-2026 regular-season PA, schedule, OAA defense & Gold leaderboards...\n")

pa_all <- DBI::dbGetQuery(con, "
  SELECT
    game_year,
    CAST(game_date AS VARCHAR) AS game_date,
    game_pk,
    at_bat_number,
    inning,
    inning_topbot,
    home_team,
    away_team,
    CAST(pitcher AS VARCHAR) AS pitcher,
    CAST(CAST(batter AS BIGINT) AS VARCHAR) AS batter,
    p_throws,
    stand,
    events,
    COALESCE(post_bat_score, bat_score, 0) AS post_bat_score
  FROM v_statcast
  WHERE game_year BETWEEN 2022 AND 2026
    AND game_type = 'R'
    AND events IS NOT NULL AND events <> ''
    AND p_throws IN ('R', 'L') AND stand IN ('R', 'L')
  ORDER BY game_date, game_pk, at_bat_number
")

pa_all$is_so <- as.integer(pa_all$events %in% c("strikeout", "strikeout_double_play"))
pa_all$is_bb <- as.integer(pa_all$events %in% c("walk", "hit_by_pitch", "intent_walk"))
pa_all$is_hr <- as.integer(pa_all$events == "home_run")
pa_all$is_1b <- as.integer(pa_all$events == "single")
pa_all$is_2b <- as.integer(pa_all$events == "double")
pa_all$is_3b <- as.integer(pa_all$events == "triple")
pa_all$is_bip <- as.integer(!(pa_all$is_so == 1L | pa_all$is_bb == 1L | pa_all$is_hr == 1L))
pa_all$is_hit_bip <- as.integer(pa_all$is_1b == 1L | pa_all$is_2b == 1L | pa_all$is_3b == 1L)
pa_all$pitch_team <- ifelse(pa_all$inning_topbot == "Top", pa_all$home_team, pa_all$away_team)

sp_key_all <- pa_all %>% filter(inning == 1L) %>% group_by(game_pk, inning_topbot) %>%
  summarise(sp_id = first(pitcher), .groups = "drop")
pa_all <- pa_all %>% left_join(sp_key_all, by = c("game_pk", "inning_topbot")) %>%
  mutate(is_sp_pa = as.integer(!is.na(sp_id) & pitcher == sp_id))

sched_all <- DBI::dbGetQuery(con, "
  SELECT
    CAST(season AS INTEGER) AS game_year,
    CAST(official_date AS VARCHAR) AS game_date,
    CAST(game_pk AS BIGINT) AS game_pk,
    teams_home_team_id AS home_tid,
    teams_away_team_id AS away_tid,
    teams_home_score AS home_score,
    teams_away_score AS away_score
  FROM v_mlbmeta_schedule
  WHERE CAST(season AS INTEGER) BETWEEN 2022 AND 2026
    AND game_type = 'R'
    AND teams_home_score IS NOT NULL AND teams_away_score IS NOT NULL
    AND teams_home_score <> teams_away_score
  ORDER BY official_date, game_pk
")
sched_all <- sched_all[!duplicated(sched_all$game_pk, fromLast = TRUE), ]
sched_all$home_win <- as.integer(sched_all$home_score > sched_all$away_score)

fg_def_all <- DBI::dbGetQuery(con, "
  SELECT Season, team_name_abb,
         SUM(COALESCE(OAA, 0)) AS team_oaa
  FROM v_fangraphs_fielder
  WHERE Season BETWEEN 2022 AND 2025
    AND team_name_abb IS NOT NULL
    AND team_name_abb NOT LIKE '%Tms%'
    AND team_name_abb <> '- - -'
  GROUP BY Season, team_name_abb
")
fg_def_all$sc_team <- map_fg_to_statcast(fg_def_all$team_name_abb)

pn1_p_all <- read_parquet(file.path(gold_dir, "pitchnet_plus_pitcher_leaderboards_2020_2026.parquet")) %>%
  transmute(game_year, pitcher = as.character(pitcher_id), pn_p_n = n_pitches, pn_k_plus = pn_k_plus)
pn1_b_all <- read_parquet(file.path(gold_dir, "pitchnet_plus_batter_leaderboards_2020_2026.parquet")) %>%
  transmute(game_year, batter = sub("\\.0$", "", as.character(batter)), pn_b_pa = n_pa, bat_pn_whiff_avoid_plus = bat_pn_whiff_avoid_plus)

pn21_p_all <- read_parquet(file.path(gold_dir, "pitchnet_v21_pitcher_leaderboards_2020_2026.parquet")) %>%
  mutate(pitcher_id = sub("\\.0$", "", as.character(pitcher_id)))
pn21_b_all <- read_parquet(file.path(gold_dir, "pitchnet_v21_batter_leaderboards_2020_2026.parquet")) %>%
  mutate(batter_id = sub("\\.0$", "", as.character(batter_id)))

se_all <- read_parquet(file.path(out_dir, "exp065_lme4_posterior_se.parquet")) %>%
  filter(outcome == "whiff_given_swing", entity_type == "pitcher") %>%
  transmute(season, pitcher = as.character(entity_id), emp_sd_k = pmin(pmax(post_se * 0.70, 0.008), 0.045))
bf_all <- read_parquet(file.path(out_dir, "ballpark_factors_2002_2025.parquet")) %>%
  transmute(season, retro_tm = team_id, pf_hr = pf_hr / 100, pf_so = pf_so / 100, pf_babip = pf_babip / 100)

# ------------------------------------------------------------------------------
# 2. Strictly Causal Macro Elo & Run-Diff Spine (2022-2026)
# ------------------------------------------------------------------------------
elo_map <- new.env(hash = TRUE, parent = emptyenv())
rs_map <- new.env(hash = TRUE, parent = emptyenv())
ra_map <- new.env(hash = TRUE, parent = emptyenv())
g_map <- new.env(hash = TRUE, parent = emptyenv())
n_s <- nrow(sched_all)
elo_diff_v <- numeric(n_s); rd_diff_v <- numeric(n_s); prev_yr <- NA_integer_

for (k in seq_len(n_s)) {
  yr <- sched_all$game_year[k]
  if (!is.na(prev_yr) && yr != prev_yr) {
    for (nm in ls(elo_map)) assign(nm, 1500 + 0.67 * (get(nm, envir = elo_map) - 1500), envir = elo_map)
    rm(list = ls(rs_map), envir = rs_map); rm(list = ls(ra_map), envir = ra_map); rm(list = ls(g_map), envir = g_map)
  }
  prev_yr <- yr
  ht <- as.character(sched_all$home_tid[k]); at <- as.character(sched_all$away_tid[k])
  eh <- get0(ht, envir = elo_map, ifnotfound = 1500.0); ea <- get0(at, envir = elo_map, ifnotfound = 1500.0)
  elo_diff_v[k] <- eh - ea
  gh <- get0(ht, envir = g_map, ifnotfound = 0.0); ga <- get0(at, envir = g_map, ifnotfound = 0.0)
  rsh <- get0(ht, envir = rs_map, ifnotfound = 0.0); rah <- get0(ht, envir = ra_map, ifnotfound = 0.0)
  rsa <- get0(at, envir = rs_map, ifnotfound = 0.0); raa <- get0(at, envir = ra_map, ifnotfound = 0.0)
  rd_diff_v[k] <- (rsh - rah) / (gh + 25.0) - (rsa - raa) / (ga + 25.0)

  p_exp <- 1.0 / (1.0 + 10.0^(-(eh - ea + 24.0) / 400.0))
  delta <- 4.5 * log(abs(sched_all$home_score[k] - sched_all$away_score[k]) + 1.0) * (sched_all$home_win[k] - p_exp)
  assign(ht, eh + delta, envir = elo_map); assign(at, ea - delta, envir = elo_map)
  assign(ht, gh + 1.0, envir = g_map); assign(at, ga + 1.0, envir = g_map)
  assign(ht, rsh + sched_all$home_score[k], envir = rs_map); assign(ht, rah + sched_all$away_score[k], envir = ra_map)
  assign(at, rsa + sched_all$away_score[k], envir = rs_map); assign(at, raa + sched_all$home_score[k], envir = ra_map)
}
sched_all$elo_diff <- elo_diff_v
sched_all$rd_diff <- rd_diff_v

# Fit strictly causal Macro Elo models: <=2024 for 2025, <=2025 for 2026
macro_fit_25 <- stats::glm(home_win ~ elo_diff + rd_diff, data = sched_all[sched_all$game_year <= 2024L, ], family = stats::binomial())
macro_fit_26 <- stats::glm(home_win ~ elo_diff + rd_diff, data = sched_all[sched_all$game_year <= 2025L, ], family = stats::binomial())

# ------------------------------------------------------------------------------
# 3. Strictly Causal Level 2 OLS Predictor Builder (No Ad-Hoc Multipliers!)
# ------------------------------------------------------------------------------
fit_l2_ols_priors <- function(lb, id_col, target_year, min_pa = 150L) {
  # Train strictly on consecutive pairs ending <= target_year - 1
  pairs <- lb %>%
    filter(n_pa >= min_pa, game_year <= target_year - 2L) %>%
    inner_join(
      lb %>% filter(n_pa >= min_pa, game_year <= target_year - 1L) %>%
        transmute(!!id_col := .data[[id_col]], game_year = game_year - 1L,
                  next_pa = n_pa, next_hr = obs_hr_rate, next_woba_bip = obs_woba_bip),
      by = c(id_col, "game_year")
    )
  m_hr <- stats::lm(next_hr ~ obs_hr_rate + eb_p_bip_hr + eb_ewoba_bip, data = pairs, weights = pairs$next_pa)
  m_wb <- stats::lm(next_woba_bip ~ obs_woba_bip + eb_ewoba_bip + eb_p_bip_hr, data = pairs, weights = pairs$next_pa)

  # Score target_year - 1 players (strictly pre-target_year!)
  prev_df <- lb %>% filter(game_year == target_year - 1L)
  prev_df$ols_hr_hat <- as.numeric(stats::predict(m_hr, newdata = prev_df))
  prev_df$ols_wb_hat <- as.numeric(stats::predict(m_wb, newdata = prev_df))
  lg_wb <- weighted.mean(prev_df$ols_wb_hat, prev_df$n_pitches, na.rm = TRUE)
  prev_df %>%
    transmute(
      id = .data[[id_col]],
      pn21_n = n_pitches,
      ols_hr_hat = pmin(pmax(ols_hr_hat, 0.004), 0.12),
      ols_wb_delta = ols_wb_hat - lg_wb
    )
}

# ------------------------------------------------------------------------------
# 4. Season Slate Builder & C99 Runner (Strictly Causal for target_year)
# ------------------------------------------------------------------------------
make_causal_cum <- function(df_in, id_col) {
  df_in %>% group_by(.data[[id_col]], game_date) %>%
    summarise(d_pa = n(), d_so = sum(is_so), d_bb = sum(is_bb), d_hr = sum(is_hr),
              d_1b = sum(is_1b), d_2b = sum(is_2b), d_3b = sum(is_3b),
              d_bip = sum(is_bip), d_hbip = sum(is_hit_bip), .groups = "drop") %>%
    arrange(.data[[id_col]], game_date) %>% group_by(.data[[id_col]]) %>%
    mutate(c_pa = lag(cumsum(d_pa), default = 0L), c_so = lag(cumsum(d_so), default = 0L),
           c_bb = lag(cumsum(d_bb), default = 0L), c_hr = lag(cumsum(d_hr), default = 0L),
           c_1b = lag(cumsum(d_1b), default = 0L), c_2b = lag(cumsum(d_2b), default = 0L),
           c_3b = lag(cumsum(d_3b), default = 0L), c_bip = lag(cumsum(d_bip), default = 0L),
           c_hbip = lag(cumsum(d_hbip), default = 0L)) %>%
    ungroup() %>% select(all_of(id_col), game_date, starts_with("c_"))
}

build_season_games_and_slate <- function(target_year, use_ols_pn21 = FALSE, seed_offset = 2026070L) {
  pa_pre <- pa_all[pa_all$game_year >= (target_year - 3L) & pa_all$game_year <= (target_year - 1L), ]
  pa_pre$yr_w <- dplyr::case_when(
    pa_pre$game_year == (target_year - 1L) ~ 3.0,
    pa_pre$game_year == (target_year - 2L) ~ 2.0,
    TRUE ~ 1.0
  )
  w_sum <- sum(pa_pre$yr_w)
  lg_rates <- c(
    SO = sum(pa_pre$yr_w * pa_pre$is_so) / w_sum,
    BB = sum(pa_pre$yr_w * pa_pre$is_bb) / w_sum,
    HR = sum(pa_pre$yr_w * pa_pre$is_hr) / w_sum,
    `1B` = sum(pa_pre$yr_w * pa_pre$is_1b) / w_sum,
    `2B` = sum(pa_pre$yr_w * pa_pre$is_2b) / w_sum,
    `3B` = sum(pa_pre$yr_w * pa_pre$is_3b) / w_sum
  )
  lg_rates["OUT"] <- 1.0 - sum(lg_rates)
  lg_babip <- sum(pa_pre$yr_w * pa_pre$is_hit_bip) / pmax(sum(pa_pre$yr_w * pa_pre$is_bip), 1)

  # Orthogonal pre-target_year Statcast OAA defense
  fg_sub <- fg_def_all %>% filter(Season >= (target_year - 3L) & Season <= (target_year - 1L)) %>%
    mutate(yr_w = dplyr::case_when(Season == (target_year - 1L) ~ 3.0, Season == (target_year - 2L) ~ 2.0, TRUE ~ 1.0))
  team_oaa <- fg_sub %>% group_by(sc_team) %>%
    summarise(w_oaa = sum(yr_w * team_oaa) / sum(yr_w), .groups = "drop") %>%
    mutate(oaa_def_factor = pmin(pmax(1.0 - 0.0008 * 0.55 * w_oaa, 0.96), 1.04))

  pn1_p <- pn1_p_all %>% filter(game_year == (target_year - 1L))
  pn1_b <- pn1_b_all %>% filter(game_year == (target_year - 1L))
  ols_p <- fit_l2_ols_priors(pn21_p_all, "pitcher_id", target_year) %>% rename(pitcher = id)
  ols_b <- fit_l2_ols_priors(pn21_b_all, "batter_id", target_year) %>% rename(batter = id)

  se_p <- se_all %>% filter(season == (target_year - 1L))
  med_sd_k <- stats::median(se_p$emp_sd_k, na.rm = TRUE)
  bf_yr <- bf_all %>% filter(season == (target_year - 1L))

  p_starts_pre <- pa_pre %>% filter(is_sp_pa == 1L) %>% group_by(pitcher, game_pk) %>%
    summarise(bf = n(), yr_w = first(yr_w), .groups = "drop") %>% group_by(pitcher) %>%
    summarise(w_gs = sum(yr_w), mean_bf_raw = sum(yr_w * bf) / sum(yr_w),
              sd_bf_raw = if (n() >= 4L) stats::sd(bf) else 4.2, .groups = "drop")

  p_pre <- pa_pre %>% group_by(pitcher) %>%
    summarise(w_bf = sum(yr_w), w_so = sum(yr_w * is_so), w_bb = sum(yr_w * is_bb),
              w_hr = sum(yr_w * is_hr), w_bip = sum(yr_w * is_bip), w_hbip = sum(yr_w * is_hit_bip), .groups = "drop") %>%
    left_join(p_starts_pre, by = "pitcher") %>%
    left_join(pn1_p, by = "pitcher") %>%
    left_join(ols_p, by = "pitcher") %>%
    left_join(se_p, by = "pitcher") %>%
    mutate(
      k_base = (w_so + 120 * lg_rates["SO"]) / (w_bf + 120),
      bb_base = (w_bb + 150 * lg_rates["BB"]) / (w_bf + 150),
      hr_base = (w_hr + 250 * lg_rates["HR"]) / (w_bf + 250),
      babip_base = (w_hbip + 300 * lg_babip) / (w_bip + 300),
      pn_w = coalesce(pn_p_n / (pn_p_n + 400), 0),
      k_pn1 = pmin(pmax(k_base + 0.0010 * pn_w * (coalesce(pn_k_plus, 100) - 100), 0.08), 0.45),
      # OLS-calibrated Level 2 PitchNet v2.1 bridge (reliability-weighted blend, zero ad-hoc multipliers!)
      ols_w = coalesce(pn21_n / (pn21_n + 600), 0),
      hr_ols = if_else(!is.na(ols_hr_hat), (1 - 0.5 * ols_w) * hr_base + (0.5 * ols_w) * ols_hr_hat, hr_base),
      babip_ols = if_else(!is.na(ols_wb_delta), pmin(pmax(babip_base + 0.40 * ols_w * ols_wb_delta, 0.22), 0.38), babip_base),
      mean_bf = (coalesce(w_gs, 0) * coalesce(mean_bf_raw, 22.5) + 5 * 22.5) / (coalesce(w_gs, 0) + 5),
      hook_sd = pmin(pmax(coalesce(sd_bf_raw, 4.2), 2.5), 6.5),
      sd_k_rate = coalesce(emp_sd_k, med_sd_k)
    )

  b_pre <- pa_pre %>% group_by(batter) %>%
    summarise(w_pa = sum(yr_w), w_so = sum(yr_w * is_so), w_bb = sum(yr_w * is_bb),
              w_hr = sum(yr_w * is_hr), w_1b = sum(yr_w * is_1b), w_2b = sum(yr_w * is_2b), w_3b = sum(yr_w * is_3b), .groups = "drop") %>%
    left_join(pn1_b, by = "batter") %>%
    left_join(ols_b, by = "batter") %>%
    mutate(
      k_base = (w_so + 120 * lg_rates["SO"]) / (w_pa + 120),
      bb_base = (w_bb + 150 * lg_rates["BB"]) / (w_pa + 150),
      hr_base = (w_hr + 220 * lg_rates["HR"]) / (w_pa + 220),
      r1b_base = (w_1b + 200 * lg_rates["1B"]) / (w_pa + 200),
      r2b_base = (w_2b + 220 * lg_rates["2B"]) / (w_pa + 220),
      r3b_base = (w_3b + 300 * lg_rates["3B"]) / (w_pa + 300),
      pn_bw = coalesce(pn_b_pa / (pn_b_pa + 150), 0),
      k_pn1 = pmin(pmax(k_base - 0.0008 * pn_bw * (coalesce(bat_pn_whiff_avoid_plus, 100) - 100), 0.06), 0.45),
      ols_bw = coalesce(pn21_n / (pn21_n + 600), 0),
      hr_ols = if_else(!is.na(ols_hr_hat), (1 - 0.5 * ols_bw) * hr_base + (0.5 * ols_bw) * ols_hr_hat, hr_base)
    )

  team_bp_pre <- pa_pre %>% filter(is_sp_pa == 0L) %>% group_by(pitch_team) %>%
    summarise(w_bf = sum(yr_w), k = (sum(yr_w * is_so) + 400 * lg_rates["SO"]) / (w_bf + 400),
              bb = (sum(yr_w * is_bb) + 400 * lg_rates["BB"]) / (w_bf + 400),
              hr = (sum(yr_w * is_hr) + 400 * lg_rates["HR"]) / (w_bf + 400),
              babip = (sum(yr_w * is_hit_bip) + 500 * lg_babip) / (sum(yr_w * is_bip) + 500), .groups = "drop")

  pa_yr <- pa_all[pa_all$game_year == target_year, ]
  p_cum <- make_causal_cum(pa_yr, "pitcher")
  b_cum <- make_causal_cum(pa_yr, "batter")
  bp_cum <- make_causal_cum(pa_yr[pa_yr$is_sp_pa == 0L, ], "pitch_team")
  sp_bf_cum <- pa_yr %>% filter(is_sp_pa == 1L) %>% group_by(pitcher, game_date, game_pk) %>%
    summarise(bf = n(), .groups = "drop") %>% group_by(pitcher, game_date) %>%
    summarise(d_gs = n(), d_bf = sum(bf), .groups = "drop") %>% arrange(pitcher, game_date) %>%
    group_by(pitcher) %>% mutate(c_gs = lag(cumsum(d_gs), default = 0L), c_sp_bf = lag(cumsum(d_bf), default = 0L)) %>%
    ungroup() %>% select(pitcher, game_date, c_gs, c_sp_bf)

  sp_actual <- pa_yr %>% filter(is_sp_pa == 1L) %>% group_by(game_pk, inning_topbot) %>%
    summarise(sp_id = first(pitcher), sp_hand = first(p_throws), sp_k = sum(is_so), .groups = "drop")
  f5_scores <- pa_yr %>% filter(inning <= 5L) %>% group_by(game_pk, inning_topbot) %>%
    summarise(runs_f5 = max(post_bat_score, na.rm = TRUE), .groups = "drop") %>%
    pivot_wider(names_from = inning_topbot, values_from = runs_f5, values_fill = 0L) %>%
    rename(away_f5 = Top, home_f5 = Bot)

  sched_yr <- sched_all[sched_all$game_year == target_year, c("game_pk", "home_score", "away_score", "home_win", "elo_diff", "rd_diff")]
  games_yr <- pa_yr %>% group_by(game_pk) %>%
    summarise(game_date = first(game_date), home_team = first(home_team), away_team = first(away_team), .groups = "drop") %>%
    inner_join(sched_yr, by = "game_pk") %>%
    inner_join(sp_actual %>% filter(inning_topbot == "Top") %>% select(game_pk, home_sp = sp_id, home_sp_hand = sp_hand, home_sp_k = sp_k), by = "game_pk") %>%
    inner_join(sp_actual %>% filter(inning_topbot == "Bot") %>% select(game_pk, away_sp = sp_id, away_sp_hand = sp_hand, away_sp_k = sp_k), by = "game_pk") %>%
    left_join(f5_scores, by = "game_pk") %>% arrange(game_date, game_pk)

  lineups_yr <- pa_yr %>% group_by(game_pk, inning_topbot, batter) %>%
    summarise(first_ab = min(at_bat_number), b_hand = first(stand), .groups = "drop") %>%
    arrange(game_pk, inning_topbot, first_ab) %>% group_by(game_pk, inning_topbot) %>%
    mutate(slot = row_number()) %>% filter(slot <= 9L) %>% ungroup()
  valid_gpk <- lineups_yr %>% group_by(game_pk, inning_topbot) %>% summarise(n_b = n(), .groups = "drop") %>%
    group_by(game_pk) %>% summarise(ok = n() == 2L && all(n_b == 9L), .groups = "drop") %>% filter(ok) %>% pull(game_pk)
  games_yr <- games_yr %>% filter(game_pk %in% valid_gpk) %>% arrange(game_date, game_pk)

  p_pre_idx <- make_hash_idx(p_pre$pitcher); b_pre_idx <- make_hash_idx(b_pre$batter)
  bp_idx <- make_hash_idx(team_bp_pre$pitch_team); oaa_idx <- make_hash_idx(team_oaa$sc_team)
  bf_idx <- make_hash_idx(bf_yr$retro_tm)
  p_map <- make_hash_idx(paste(p_cum$pitcher, p_cum$game_date, sep = "|"))
  b_map <- make_hash_idx(paste(b_cum$batter, b_cum$game_date, sep = "|"))
  bp_map <- make_hash_idx(paste(bp_cum$pitch_team, bp_cum$game_date, sep = "|"))
  spbf_map <- make_hash_idx(paste(sp_bf_cum$pitcher, sp_bf_cum$game_date, sep = "|"))

  lu_sub <- lineups_yr %>% filter(game_pk %in% games_yr$game_pk)
  lu_away_list <- split(lu_sub[lu_sub$inning_topbot == "Top", ], lu_sub$game_pk[lu_sub$inning_topbot == "Top"])
  lu_home_list <- split(lu_sub[lu_sub$inning_topbot == "Bot", ], lu_sub$game_pk[lu_sub$inning_topbot == "Bot"])

  slate <- lapply(seq_len(nrow(games_yr)), function(idx) {
    g <- games_yr[idx, ]; gpk_c <- as.character(g$game_pk); gdate <- g$game_date

    mk_sp <- function(pid, hand_obs) {
      i <- hash_get(p_pre_idx, pid)
      if (is.na(i)) {
        k0 <- lg_rates["SO"]; bb0 <- lg_rates["BB"]; hr0 <- lg_rates["HR"]
        babip0 <- lg_babip; mbf0 <- 22.5; hsd0 <- 4.2; sdk0 <- med_sd_k
      } else {
        k0 <- p_pre$k_pn1[i]; bb0 <- p_pre$bb_base[i]
        hr0 <- if (use_ols_pn21) p_pre$hr_ols[i] else p_pre$hr_base[i]
        babip0 <- if (use_ols_pn21) p_pre$babip_ols[i] else p_pre$babip_base[i]
        mbf0 <- p_pre$mean_bf[i]; hsd0 <- p_pre$hook_sd[i]; sdk0 <- p_pre$sd_k_rate[i]
      }
      j <- hash_get(p_map, paste(pid, gdate, sep = "|"))
      if (!is.na(j) && p_cum$c_pa[j] > 0L) {
        n_c <- p_cum$c_pa[j]
        k0 <- (p_cum$c_so[j] + 150 * k0) / (n_c + 150)
        bb0 <- (p_cum$c_bb[j] + 180 * bb0) / (n_c + 180)
        hr0 <- (p_cum$c_hr[j] + 280 * hr0) / (n_c + 280)
        babip0 <- (p_cum$c_hbip[j] + 300 * babip0) / (p_cum$c_bip[j] + 300)
      }
      js <- hash_get(spbf_map, paste(pid, gdate, sep = "|"))
      if (!is.na(js) && sp_bf_cum$c_gs[js] > 0L) {
        mbf0 <- (sp_bf_cum$c_sp_bf[js] + 4 * mbf0) / (sp_bf_cum$c_gs[js] + 4)
      }
      PitcherProfile(name = pid, hand = hand_obs, k_rate = pmin(pmax(k0, 0.05), 0.50),
                     bb_rate = pmin(pmax(bb0, 0.02), 0.25), hr_rate = pmin(pmax(hr0, 0.005), 0.10),
                     babip = pmin(pmax(babip0, 0.20), 0.40), mean_bf = pmin(pmax(mbf0, 12), 29),
                     hook_sd = hsd0, sd_k_rate = sdk0, sd_bb_rate = 0.012, sd_hr_rate = 0.005)
    }

    mk_bp <- function(tm) {
      i <- hash_get(bp_idx, tm)
      k0 <- if (is.na(i)) lg_rates["SO"] else team_bp_pre$k[i]
      bb0 <- if (is.na(i)) lg_rates["BB"] else team_bp_pre$bb[i]
      hr0 <- if (is.na(i)) lg_rates["HR"] else team_bp_pre$hr[i]
      babip0 <- if (is.na(i)) lg_babip else team_bp_pre$babip[i]
      j <- hash_get(bp_map, paste(tm, gdate, sep = "|"))
      if (!is.na(j) && bp_cum$c_pa[j] > 0L) {
        n_c <- bp_cum$c_pa[j]
        k0 <- (bp_cum$c_so[j] + 350 * k0) / (n_c + 350)
        bb0 <- (bp_cum$c_bb[j] + 350 * bb0) / (n_c + 350)
        hr0 <- (bp_cum$c_hr[j] + 400 * hr0) / (n_c + 400)
        babip0 <- (bp_cum$c_hbip[j] + 400 * babip0) / (bp_cum$c_bip[j] + 400)
      }
      PitcherProfile(name = paste0(tm, "_BP"), hand = "R", k_rate = k0, bb_rate = bb0,
                     hr_rate = hr0, babip = babip0, mean_bf = 40, hook_sd = 1)
    }

    mk_lu <- function(lu_df, tm) {
      batters <- lapply(seq_len(9L), function(s) {
        bid <- lu_df$batter[s]; hnd <- lu_df$b_hand[s]
        i <- hash_get(b_pre_idx, bid)
        if (is.na(i)) {
          k0 <- lg_rates["SO"]; bb0 <- lg_rates["BB"]; hr0 <- lg_rates["HR"]
          r1 <- lg_rates["1B"]; r2 <- lg_rates["2B"]; r3 <- lg_rates["3B"]
        } else {
          k0 <- b_pre$k_pn1[i]; bb0 <- b_pre$bb_base[i]
          hr0 <- if (use_ols_pn21) b_pre$hr_ols[i] else b_pre$hr_base[i]
          r1 <- b_pre$r1b_base[i]; r2 <- b_pre$r2b_base[i]; r3 <- b_pre$r3b_base[i]
        }
        j <- hash_get(b_map, paste(bid, gdate, sep = "|"))
        if (!is.na(j) && b_cum$c_pa[j] > 0L) {
          n_c <- b_cum$c_pa[j]
          k0 <- (b_cum$c_so[j] + 150 * k0) / (n_c + 150)
          bb0 <- (b_cum$c_bb[j] + 180 * bb0) / (n_c + 180)
          hr0 <- (b_cum$c_hr[j] + 250 * hr0) / (n_c + 250)
          r1 <- (b_cum$c_1b[j] + 220 * r1) / (n_c + 220)
          r2 <- (b_cum$c_2b[j] + 240 * r2) / (n_c + 240)
          r3 <- (b_cum$c_3b[j] + 300 * r3) / (n_c + 300)
        }
        BatterProfile(name = bid, hand = hnd, k_rate = pmin(pmax(k0, 0.04), 0.50),
                      bb_rate = pmin(pmax(bb0, 0.015), 0.28), hr_rate = pmin(pmax(hr0, 0.002), 0.14),
                      single_rate = pmin(pmax(r1, 0.05), 0.30), double_rate = pmin(pmax(r2, 0.01), 0.12),
                      triple_rate = pmin(pmax(r3, 0.0005), 0.03))
      })
      LineupSpec(team = tm, batters = batters)
    }

    rtm <- map_statcast_to_retro(g$home_team)
    bi <- hash_get(bf_idx, rtm)
    pf_hr <- if (is.na(bi)) 1.0 else pmin(pmax(bf_yr$pf_hr[bi], 0.75), 1.30)
    pf_so <- if (is.na(bi)) 1.0 else pmin(pmax(bf_yr$pf_so[bi], 0.85), 1.15)
    pf_hit <- if (is.na(bi)) 1.0 else pmin(pmax(bf_yr$pf_babip[bi], 0.85), 1.18)

    hi_oaa <- hash_get(oaa_idx, g$home_team)
    ai_oaa <- hash_get(oaa_idx, g$away_team)
    hdef <- if (!is.na(hi_oaa)) team_oaa$oaa_def_factor[hi_oaa] else 1.0
    adef <- if (!is.na(ai_oaa)) team_oaa$oaa_def_factor[ai_oaa] else 1.0

    list(
      game_id = gpk_c,
      away_lineup = mk_lu(lu_away_list[[gpk_c]], g$away_team),
      home_lineup = mk_lu(lu_home_list[[gpk_c]], g$home_team),
      away_sp = mk_sp(g$away_sp, g$away_sp_hand),
      home_sp = mk_sp(g$home_sp, g$home_sp_hand),
      away_bp = mk_bp(g$away_team),
      home_bp = mk_bp(g$home_team),
      config = SimConfig(
        n_sims = 4000L, seed = seed_offset + idx,
        park_hr_factor = pf_hr, park_k_factor = pf_so, park_hit_factor = pf_hit,
        home_def_factor = hdef, away_def_factor = adef,
        tto_fatigue = TRUE, propagate_uncertainty = TRUE,
        league_rates = lg_rates
      )
    )
  })
  list(games = games_yr, slate = slate)
}

cl <- parallel::makePSOCKcluster(n_cores)
on.exit(parallel::stopCluster(cl), add = TRUE)
parallel::clusterEvalQ(cl, { library(mlbr); NULL })

run_c99 <- function(label, slate) {
  ta <- proc.time()
  chunks <- split(slate, cut(seq_along(slate), breaks = n_cores, labels = FALSE))
  res <- bind_rows(parallel::parLapply(cl, chunks, mlbr::mlbr_simulate_slate,
                                       total_line = 8.5, k_threshold = 6L))
  el <- (proc.time() - ta)[["elapsed"]]
  cat(sprintf("  [%s] %d games x 4,000 sims in %.1fs (%.0f games/sec)\n",
              label, nrow(res), el, nrow(res) * 4000 / el))
  res
}

# ------------------------------------------------------------------------------
# 5. Simulate 2025 Calibration Set (D2 & E2) + Locked 2026 E2 (Reuse D2 from EXP-069!)
# ------------------------------------------------------------------------------
cat("\n--- Running 2025 Calibration Simulations (Zero 2026 Leakage) ---\n")
s25_d2 <- build_season_games_and_slate(2025L, use_ols_pn21 = FALSE, seed_offset = 2025070L)
r25_d2 <- run_c99("2025_D2_OAA", s25_d2$slate)

s25_e2 <- build_season_games_and_slate(2025L, use_ols_pn21 = TRUE,  seed_offset = 2025070L)
r25_e2 <- run_c99("2025_E2_OLS_PN21_OAA", s25_e2$slate)

cat("\n--- Running Locked 2026 E2 (OLS PN2.1 + OAA) & Loading D2 from EXP-069 ---\n")
s26_e2 <- build_season_games_and_slate(2026L, use_ols_pn21 = TRUE,  seed_offset = 2026070L)
r26_e2 <- run_c99("2026_E2_OLS_PN21_OAA", s26_e2$slate)
r26_d2 <- read_parquet(file.path(out_dir, "exp069_arm_preds_2026.parquet")) %>%
  filter(arm == "D2_Orthogonal_OAA")

# Fit 2-parameter Temperature/Platt Calibrators & Hybrid Stack STRICTLY on 2025!
fit_cal_25 <- function(games25, pred25) {
  d <- games25 %>%
    mutate(game_id = as.character(game_pk)) %>%
    inner_join(pred25 %>% select(game_id, p_home_win), by = "game_id")
  d$p_mc_raw <- pmin(pmax(d$p_home_win, 1e-4), 1 - 1e-4)
  d$l_mc <- stats::qlogis(d$p_mc_raw)
  d$p_macro <- pmin(pmax(stats::predict(macro_fit_25, newdata = d, type = "response"), 1e-4), 1 - 1e-4)
  d$l_macro <- stats::qlogis(d$p_macro)

  cal_glm <- stats::glm(home_win ~ l_mc, data = d, family = stats::binomial())
  stack_glm <- stats::glm(home_win ~ l_mc + l_macro, data = d, family = stats::binomial())
  list(cal_glm = cal_glm, stack_glm = stack_glm, n25 = nrow(d))
}

cal25_d2 <- fit_cal_25(s25_d2$games, r25_d2)
cal25_e2 <- fit_cal_25(s25_e2$games, r25_e2)

cat(sprintf("\n2025-Fit Temperature Calibrator (D2): intercept = %+.4f, slope (beta_temp) = %.4f (n=%d)\n",
            coef(cal25_d2$cal_glm)[1], coef(cal25_d2$cal_glm)[2], cal25_d2$n25))
cat(sprintf("2025-Fit Temperature Calibrator (E2): intercept = %+.4f, slope (beta_temp) = %.4f (n=%d)\n",
            coef(cal25_e2$cal_glm)[1], coef(cal25_e2$cal_glm)[2], cal25_e2$n25))
cat(sprintf("2025-Fit Optimal Stack (E2 + Macro):  int = %+.4f, w_mc = %.4f, w_macro = %.4f\n",
            coef(cal25_e2$stack_glm)[1], coef(cal25_e2$stack_glm)[2], coef(cal25_e2$stack_glm)[3]))

# ------------------------------------------------------------------------------
# 6. Locked 2026 Evaluation Table (Zero 2026 Fitting!)
# ------------------------------------------------------------------------------
g26 <- s26_e2$games %>%
  mutate(game_id = as.character(game_pk)) %>%
  inner_join(r26_d2 %>% select(game_id, p_d2_raw = p_home_win, f5_d2 = p_home_f5, tie5_d2 = p_tie_f5,
                               tot_d2 = mean_total, hk_d2 = mean_home_sp_k, ak_d2 = mean_away_sp_k,
                               hk6_d2 = p_home_k_ge, ak6_d2 = p_away_k_ge), by = "game_id") %>%
  inner_join(r26_e2 %>% select(game_id, p_e2_raw = p_home_win, f5_e2 = p_home_f5, tie5_e2 = p_tie_f5,
                               tot_e2 = mean_total, hk_e2 = mean_home_sp_k, ak_e2 = mean_away_sp_k,
                               hk6_e2 = p_home_k_ge, ak6_e2 = p_away_k_ge), by = "game_id") %>%
  arrange(game_date, game_pk)

g26$l_d2 <- stats::qlogis(pmin(pmax(g26$p_d2_raw, 1e-4), 1 - 1e-4))
g26$l_e2 <- stats::qlogis(pmin(pmax(g26$p_e2_raw, 1e-4), 1 - 1e-4))
g26$p_macro <- pmin(pmax(stats::predict(macro_fit_26, newdata = g26, type = "response"), 1e-4), 1 - 1e-4)
g26$l_macro <- stats::qlogis(g26$p_macro)

# Apply strictly 2025-fit calibrators & stacks to locked 2026
g26$p_e0_d2_rawhfa <- stats::plogis(g26$l_d2 + 0.138)
g26$p_e1_d2_temp25 <- as.numeric(stats::predict(cal25_d2$cal_glm, newdata = data.frame(l_mc = g26$l_d2), type = "response"))
g26$p_e2_ols_rawhfa <- stats::plogis(g26$l_e2 + 0.138)
g26$p_e3_ols_temp25 <- as.numeric(stats::predict(cal25_e2$cal_glm, newdata = data.frame(l_mc = g26$l_e2), type = "response"))
g26$p_e4_stack25_d2 <- as.numeric(stats::predict(cal25_d2$stack_glm, newdata = data.frame(l_mc = g26$l_d2, l_macro = g26$l_macro), type = "response"))
g26$p_e5_stack25_e2 <- as.numeric(stats::predict(cal25_e2$stack_glm, newdata = data.frame(l_mc = g26$l_e2, l_macro = g26$l_macro), type = "response"))

eval_col <- function(name, p_col) {
  p <- pmin(pmax(g26[[p_col]], 1e-4), 1 - 1e-4)
  p0 <- pmin(pmax(g26$p_e0_d2_rawhfa, 1e-4), 1 - 1e-4)
  boot <- date_cluster_boot_diff(row_bin_ll(g26$home_win, p0), row_bin_ll(g26$home_win, p), g26$game_date)
  cm <- stats::glm(g26$home_win ~ stats::qlogis(p), family = stats::binomial())
  tibble(
    arm = name,
    n_games = nrow(g26),
    ml_ll = mlbr_logloss(g26$home_win, p),
    delta_bps_vs_e0 = 10000 * boot$point,
    ci_lo_bps = 10000 * boot$ci_lo,
    ci_hi_bps = 10000 * boot$ci_hi,
    p_lt_0_vs_e0 = boot$p_lt_0,
    ml_auc = mlbr_auc(g26$home_win, p),
    ml_brier = mlbr_brier(g26$home_win, p),
    cal_intercept = unname(coef(cm)[1]),
    cal_slope = unname(coef(cm)[2]),
    ece = mlbr_ece(g26$home_win, p)
  )
}

oos26_tbl <- bind_rows(
  eval_col("E0_D2_OAA_RawHFA",       "p_e0_d2_rawhfa"),
  eval_col("E1_D2_OAA_TempCal25",    "p_e1_d2_temp25"),
  eval_col("E2_OLS_PN21_OAA_RawHFA", "p_e2_ols_rawhfa"),
  eval_col("E3_OLS_PN21_OAA_Temp25", "p_e3_ols_temp25"),
  eval_col("E4_Stack25_D2_Macro",    "p_e4_stack25_d2"),
  eval_col("E5_Stack25_E2_Macro",    "p_e5_stack25_e2"),
  eval_col("Macro_Elo_Standalone",   "p_macro")
)

cat("\n=== EXP-070 Locked 2026 Evaluation (n = 2,429 games, Strictly 2025-Fit Calibration) ===\n")
print(as.data.frame(oos26_tbl))
write_parquet(oos26_tbl, file.path(out_dir, "exp070_tempcal_and_ols_pn21_2026.parquet"), compression = "zstd")

# Save calibration coefficients for auditability
cal_meta <- tibble(
  model = c("D2_TempCal25", "E2_TempCal25", "D2_Stack25", "E2_Stack25"),
  n_train_2025 = c(cal25_d2$n25, cal25_e2$n25, cal25_d2$n25, cal25_e2$n25),
  intercept = c(coef(cal25_d2$cal_glm)[1], coef(cal25_e2$cal_glm)[1], coef(cal25_d2$stack_glm)[1], coef(cal25_e2$stack_glm)[1]),
  beta_mc = c(coef(cal25_d2$cal_glm)[2], coef(cal25_e2$cal_glm)[2], coef(cal25_d2$stack_glm)[2], coef(cal25_e2$stack_glm)[2]),
  beta_macro = c(NA_real_, NA_real_, coef(cal25_d2$stack_glm)[3], coef(cal25_e2$stack_glm)[3])
)
write_parquet(cal_meta, file.path(out_dir, "exp070_2025_calibration_params.parquet"), compression = "zstd")

# ------------------------------------------------------------------------------
# 7. Real-Price 2026 Kalshi KXMLBGAME Information & Execution Audit (ADR-021 Compliant)
# ------------------------------------------------------------------------------
cat("\n--- Real-Price 2026 Kalshi KXMLBGAME Audit (Aggregated Metrics Only, ADR-021) ---\n")
gate_path <- file.path(out_dir, "market_benchmark_gate_2026.parquet")
hist_dir <- file.path(lake, "data", "raw", "markets_history", "kalshi", "kalshi_market")

if (file.exists(gate_path) && dir.exists(file.path(hist_dir, "series=KXMLBGAME"))) {
  gate <- as.data.table(read_parquet(gate_path))
  actual_fp <- as.data.table(read_parquet(file.path(lake, "data/raw/mlbmeta/first_pitch-2026.parquet")))[
    , .(game_pk = as.integer(game_pk),
        actual_first_pitch = as.POSIXct(first_pitch_utc, tz = "UTC", format = "%Y-%m-%dT%H:%M:%OSZ"))
  ]
  gate <- merge(gate, actual_fp, by = "game_pk", all.x = TRUE)
  gate[, lead_hours := as.numeric(difftime(actual_first_pitch, cutoff, units = "hours"))]
  gate[status == "included" & !is.na(lead_hours) & lead_hours > 12.0, status := "postponed_over_12h"]

  mk_meta <- as.data.table(DBI::dbGetQuery(con, sprintf("
    SELECT series, ticker, event_ticker, result,
           CAST(NULLIF(settlement_value_dollars, '') AS DOUBLE) AS settle_val
    FROM read_parquet('%s/series=KXMLBGAME/*.parquet', hive_partitioning = true, union_by_name = true)
    WHERE event_ticker LIKE '%%-26%%'
  ", hist_dir)))
  mk_meta[is.na(settle_val) & result == "yes", settle_val := 1.0]
  mk_meta[is.na(settle_val) & result == "no",  settle_val := 0.0]

  ev_parsed <- as.data.table(mlbr::parse_kalshi_event_ticker(unique(gate$event_ticker)))[
    , .(event_ticker, away_code, home_code)
  ]
  gm <- merge(gate[series == "KXMLBGAME" & status == "included"],
              mk_meta[, .(ticker, result, settle_val)], by = "ticker", all.x = TRUE)
  gm <- merge(gm, ev_parsed, by = "event_ticker", all.x = TRUE)
  gm[, `:=`(
    day = as.Date(day),
    q_mid = 0.5 * (bid + ask),
    y_bin = fifelse(result == "yes", 1L, fifelse(result == "no", 0L, NA_integer_)),
    contract_code = sub("^.*-", "", ticker)
  )]
  gm[, is_home_contract := (contract_code == home_code)]

  g26_dt <- as.data.table(g26 %>% select(game_pk, p_e0_d2_rawhfa, p_e1_d2_temp25, p_e3_ols_temp25, p_e5_stack25_e2))
  gm <- merge(gm, g26_dt, by = "game_pk", all.x = TRUE)
  gm <- gm[!is.na(p_e5_stack25_e2) & is.finite(q_mid) & !is.na(y_bin)]

  eval_kalshi_arm <- function(label, home_col) {
    p_mod <- ifelse(gm$is_home_contract, gm[[home_col]], 1.0 - gm[[home_col]])
    p_mod <- pmin(pmax(p_mod, 1e-4), 1 - 1e-4)
    q_m <- pmin(pmax(gm$q_mid, 1e-4), 1 - 1e-4)

    # Incremental info test: fit on Dev, evaluate strictly on Test
    dev_idx <- gm$window == "development"
    tst_idx <- gm$window == "test"
    df_k <- data.frame(y = gm$y_bin, lq = stats::qlogis(q_m), lp = stats::qlogis(p_mod), day = gm$day)
    f_mkt <- stats::glm(y ~ lq, data = df_k[dev_idx, ], family = stats::binomial())
    f_add <- stats::glm(y ~ lq + lp, data = df_k[dev_idx, ], family = stats::binomial())
    p_mkt_tst <- stats::predict(f_mkt, newdata = df_k[tst_idx, ], type = "response")
    p_add_tst <- stats::predict(f_add, newdata = df_k[tst_idx, ], type = "response")
    b_inc <- date_cluster_boot_diff(row_bin_ll(df_k$y[tst_idx], p_mkt_tst),
                                    row_bin_ll(df_k$y[tst_idx], p_add_tst), df_k$day[tst_idx])

    # Maker execution at >= 3% edge on Test window (one-sided YES buys)
    fee_m <- mlbr::kalshi_maker_fee(q_m[tst_idx], contracts = 1L, round_up = TRUE)
    edge_m <- p_mod[tst_idx] - q_m[tst_idx] - fee_m
    bets <- which(edge_m >= 0.03)
    pnl_m <- if (length(bets) > 0L) sum(gm$y_bin[tst_idx][bets] - q_m[tst_idx][bets] - fee_m[bets]) else 0.0
    cost_m <- if (length(bets) > 0L) sum(q_m[tst_idx][bets] + fee_m[bets]) else 0.0

    tibble(
      arm = label,
      n_total = nrow(gm),
      n_test = sum(tst_idx),
      test_mkt_ll = mlbr_logloss(df_k$y[tst_idx], q_m[tst_idx]),
      test_mod_ll = mlbr_logloss(df_k$y[tst_idx], p_mod[tst_idx]),
      test_inc_delta_bps = 10000 * b_inc$point,
      test_inc_p_lt_0 = b_inc$p_lt_0,
      maker_3pct_n = length(bets),
      maker_3pct_roi_pct = if (cost_m > 0) 100 * pnl_m / cost_m else NA_real_
    )
  }

  kalshi_tbl <- bind_rows(
    eval_kalshi_arm("E0_D2_OAA_RawHFA",       "p_e0_d2_rawhfa"),
    eval_kalshi_arm("E1_D2_OAA_TempCal25",    "p_e1_d2_temp25"),
    eval_kalshi_arm("E3_OLS_PN21_OAA_Temp25", "p_e3_ols_temp25"),
    eval_kalshi_arm("E5_Stack25_E2_Macro",    "p_e5_stack25_e2")
  )
  print(as.data.frame(kalshi_tbl))
  write_parquet(kalshi_tbl, file.path(out_dir, "exp070_kalshi_2026_audit.parquet"), compression = "zstd")
} else {
  cat("Kalshi 2026 gate/market parquet not found; skipping Part 7.\n")
}

cat(sprintf("\nTotal EXP-070 runtime: %.1fs\n", (proc.time() - t0)[["elapsed"]]))
