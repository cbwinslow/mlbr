#!/usr/bin/env Rscript
# 66_unified_monte_carlo_game_validation.R
# EXP-066 / SPEC-66:
#   Unified Level 2 -> Level 4 Batting-Order & Bullpen Monte Carlo Validation
#   across all 2,429 locked 2026 regular-season MLB games (4,858 starts).
#
# Usage:
#   MLBR_LAKE_ROOT=/mnt/storage/Rprojects/mlbr Rscript models/66_unified_monte_carlo_game_validation.R --smoke
#   MLBR_LAKE_ROOT=/mnt/storage/Rprojects/mlbr Rscript models/66_unified_monte_carlo_game_validation.R --full

suppressPackageStartupMessages({
  library(DBI)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(arrow)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
})

if (file.exists("pkg/mlbr/DESCRIPTION")) {
  pkgload::load_all("pkg/mlbr", quiet = TRUE)
} else {
  library(mlbr)
}

args <- commandArgs(trailingOnly = TRUE)
mode <- if ("--full" %in% args) "full" else "smoke"
n_sims_run <- if (mode == "full") 300L else 150L
n_cores <- min(parallel::detectCores(logical = FALSE), 24L)
cat(sprintf("=== EXP-066: Unified Batting-Order & Bullpen Monte Carlo Validation [%s | n_sims=%d | cores=%d] ===\n",
            toupper(mode), n_sims_run, n_cores))
t0 <- proc.time()

lake <- default_lake()
out_dir <- file.path(lake, "data", "processed")
gold_dir <- file.path(lake, "data", "gold")
fig_dir <- "models"
site_assets <- file.path("site", "assets")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(site_assets, showWarnings = FALSE, recursive = TRUE)

# Map Statcast MLBAM team codes -> Retrosheet team_id for ballpark_factors_2002_2025.parquet
map_statcast_to_retro <- function(tm) {
  rec <- c(
    LAA = "ANA", CHC = "CHN", CWS = "CHA", LAD = "LAN", NYY = "NYA",
    NYM = "NYN", SD = "SDN", SF = "SFN", STL = "SLN", TB = "TBA",
    KC = "KCA", WSH = "WAS", ATH = "OAK", AZ = "ARI"
  )
  out <- ifelse(tm %in% names(rec), unname(rec[tm]), tm)
  out
}

date_cluster_boot_diff <- function(loss_a, loss_b, dates, B = 1000L, seed = 2026066L) {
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
    se = stats::sd(draws),
    ci_lo = unname(stats::quantile(draws, 0.025)),
    ci_hi = unname(stats::quantile(draws, 0.975)),
    p_lt_0 = mean(draws < 0)
  )
}

row_bin_ll <- function(y, p, eps = 1e-6) {
  pc <- pmin(pmax(p, eps), 1 - eps)
  -(y * log(pc) + (1 - y) * log(1 - pc))
}

# ------------------------------------------------------------------------------
# 1. Query PA-Level Statcast Outcomes (2023-2026 Regular Season) via DuckDB
# ------------------------------------------------------------------------------
con <- lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

cat("Querying PA-level Statcast outcomes (2023-2026) & 2026 schedule...\n")
pa <- DBI::dbGetQuery(con, "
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
    CAST(batter AS VARCHAR) AS batter,
    p_throws,
    stand,
    events,
    COALESCE(bat_score, 0) AS bat_score,
    COALESCE(fld_score, 0) AS fld_score,
    COALESCE(post_bat_score, bat_score, 0) AS post_bat_score
  FROM v_statcast
  WHERE game_year BETWEEN 2023 AND 2026
    AND game_type = 'R'
    AND events IS NOT NULL
    AND events <> ''
    AND p_throws IN ('R', 'L')
    AND stand IN ('R', 'L')
  ORDER BY game_date, game_pk, at_bat_number
")

sched26 <- DBI::dbGetQuery(con, "
  SELECT
    CAST(game_pk AS BIGINT) AS game_pk,
    SUBSTR(CAST(game_date AS VARCHAR), 1, 10) AS sched_date,
    teams_home_score AS home_score,
    teams_away_score AS away_score
  FROM v_mlbmeta_schedule
  WHERE season = 2026
    AND game_type = 'R'
    AND teams_home_score IS NOT NULL
    AND teams_away_score IS NOT NULL
  ORDER BY game_pk
")
# Deduplicate schedule by game_pk (keep final record)
sched26 <- sched26[!duplicated(sched26$game_pk, fromLast = TRUE), ]

cat(sprintf("Loaded %s PAs (2023-2026) and %d scored 2026 games.\n",
            format(nrow(pa), big.mark = ","), nrow(sched26)))

# Classify 7 canonical PA events
pa$is_so <- as.integer(pa$events %in% c("strikeout", "strikeout_double_play"))
pa$is_bb <- as.integer(pa$events %in% c("walk", "hit_by_pitch", "intent_walk"))
pa$is_hr <- as.integer(pa$events == "home_run")
pa$is_1b <- as.integer(pa$events == "single")
pa$is_2b <- as.integer(pa$events == "double")
pa$is_3b <- as.integer(pa$events == "triple")
pa$is_bip <- as.integer(!(pa$is_so == 1L | pa$is_bb == 1L | pa$is_hr == 1L))
pa$is_hit_bip <- as.integer(pa$is_1b == 1L | pa$is_2b == 1L | pa$is_3b == 1L)
pa$pitch_team <- ifelse(pa$inning_topbot == "Top", pa$home_team, pa$away_team)
pa$bat_team <- ifelse(pa$inning_topbot == "Top", pa$away_team, pa$home_team)

# Identify inning-1 starting pitchers per (game_pk, inning_topbot)
sp_key <- pa %>%
  filter(inning == 1L) %>%
  group_by(game_pk, inning_topbot) %>%
  summarise(sp_id = first(pitcher), .groups = "drop")

pa <- pa %>%
  left_join(sp_key, by = c("game_pk", "inning_topbot")) %>%
  mutate(is_sp_pa = as.integer(!is.na(sp_id) & pitcher == sp_id))

# ------------------------------------------------------------------------------
# 2. Strictly Causal Pre-Season Priors (2023-2025 Weighted 3/2/1, Zero 2026)
# ------------------------------------------------------------------------------
pa_pre <- pa[pa$game_year <= 2025L, ]
pa_pre$yr_w <- dplyr::case_when(
  pa_pre$game_year == 2025L ~ 3.0,
  pa_pre$game_year == 2024L ~ 2.0,
  TRUE ~ 1.0
)

# League average PA rates from 2023-2025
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

cat("2023-2025 League PA Rates:\n"); print(round(lg_rates, 4))

# Load 2025 PitchNet+ leaderboards (STRICTLY season == 2025)
pn_p25 <- read_parquet(file.path(gold_dir, "pitchnet_plus_pitcher_leaderboards_2020_2026.parquet")) %>%
  filter(game_year == 2025L) %>%
  transmute(pitcher = as.character(pitcher_id), pn_p_n = n_pitches, pn_k_plus = pn_k_plus)
pn_b25 <- read_parquet(file.path(gold_dir, "pitchnet_plus_batter_leaderboards_2020_2026.parquet")) %>%
  filter(game_year == 2025L) %>%
  transmute(batter = as.character(batter), pn_b_pa = n_pa, bat_pn_whiff_avoid_plus = bat_pn_whiff_avoid_plus)

# Load EXP-065 empirical-Bayes posterior SEs (STRICTLY season == 2025, NEVER 2026!)
se25 <- read_parquet(file.path(out_dir, "exp065_lme4_posterior_se.parquet")) %>%
  filter(season == 2025L, outcome == "whiff_given_swing")
se25_p <- se25 %>% filter(entity_type == "pitcher") %>%
  transmute(pitcher = as.character(entity_id), emp_sd_k = pmin(pmax(post_se * 0.70, 0.008), 0.045))
med_sd_k <- stats::median(se25_p$emp_sd_k, na.rm = TRUE)

# Load 2025 Ballpark Factors (strictly season == 2025)
bf25 <- read_parquet(file.path(out_dir, "ballpark_factors_2002_2025.parquet")) %>%
  filter(season == 2025L) %>%
  transmute(
    retro_tm = team_id,
    pf_hr = pf_hr / 100,
    pf_so = pf_so / 100,
    pf_babip = pf_babip / 100
  )

# Pre-season Pitcher EB Priors (2023-2025)
p_starts_pre <- pa_pre %>%
  filter(is_sp_pa == 1L) %>%
  group_by(pitcher, game_pk) %>%
  summarise(bf = n(), yr_w = first(yr_w), .groups = "drop") %>%
  group_by(pitcher) %>%
  summarise(
    w_gs = sum(yr_w),
    mean_bf_raw = sum(yr_w * bf) / sum(yr_w),
    sd_bf_raw = if (n() >= 4L) stats::sd(bf) else 4.2,
    .groups = "drop"
  )

p_pre <- pa_pre %>%
  group_by(pitcher) %>%
  summarise(
    hand = first(p_throws),
    w_bf = sum(yr_w),
    w_so = sum(yr_w * is_so),
    w_bb = sum(yr_w * is_bb),
    w_hr = sum(yr_w * is_hr),
    w_bip = sum(yr_w * is_bip),
    w_hbip = sum(yr_w * is_hit_bip),
    .groups = "drop"
  ) %>%
  left_join(p_starts_pre, by = "pitcher") %>%
  left_join(pn_p25, by = "pitcher") %>%
  left_join(se25_p, by = "pitcher") %>%
  mutate(
    k_base = (w_so + 120 * lg_rates["SO"]) / (w_bf + 120),
    bb_base = (w_bb + 150 * lg_rates["BB"]) / (w_bf + 150),
    hr_base = (w_hr + 250 * lg_rates["HR"]) / (w_bf + 250),
    babip_base = (w_hbip + 300 * lg_babip) / (w_bip + 300),
    # PitchNet+ 2025 prior nudge (orthogonal K-rate adjustment)
    pn_w = coalesce(pn_p_n / (pn_p_n + 400), 0),
    k_pn = pmin(pmax(k_base + 0.0010 * pn_w * (coalesce(pn_k_plus, 100) - 100), 0.08), 0.45),
    mean_bf = (coalesce(w_gs, 0) * coalesce(mean_bf_raw, 22.5) + 5 * 22.5) / (coalesce(w_gs, 0) + 5),
    hook_sd = pmin(pmax(coalesce(sd_bf_raw, 4.2), 2.5), 6.5),
    sd_k_rate = coalesce(emp_sd_k, med_sd_k)
  )

# Pre-season Batter EB Priors (2023-2025)
b_pre <- pa_pre %>%
  group_by(batter) %>%
  summarise(
    hand = first(stand),
    w_pa = sum(yr_w),
    w_so = sum(yr_w * is_so),
    w_bb = sum(yr_w * is_bb),
    w_hr = sum(yr_w * is_hr),
    w_1b = sum(yr_w * is_1b),
    w_2b = sum(yr_w * is_2b),
    w_3b = sum(yr_w * is_3b),
    .groups = "drop"
  ) %>%
  left_join(pn_b25, by = "batter") %>%
  mutate(
    k_base = (w_so + 120 * lg_rates["SO"]) / (w_pa + 120),
    bb_base = (w_bb + 150 * lg_rates["BB"]) / (w_pa + 150),
    hr_base = (w_hr + 220 * lg_rates["HR"]) / (w_pa + 220),
    r1b_base = (w_1b + 200 * lg_rates["1B"]) / (w_pa + 200),
    r2b_base = (w_2b + 220 * lg_rates["2B"]) / (w_pa + 220),
    r3b_base = (w_3b + 300 * lg_rates["3B"]) / (w_pa + 300),
    pn_bw = coalesce(pn_b_pa / (pn_b_pa + 150), 0),
    k_pn = pmin(pmax(k_base - 0.0008 * pn_bw * (coalesce(bat_pn_whiff_avoid_plus, 100) - 100), 0.06), 0.45)
  )

# Pre-season Team-Average Batters & Bullpens (2023-2025)
team_bat_pre <- pa_pre %>%
  group_by(bat_team) %>%
  summarise(
    w_pa = sum(yr_w),
    k = (sum(yr_w * is_so) + 500 * lg_rates["SO"]) / (w_pa + 500),
    bb = (sum(yr_w * is_bb) + 500 * lg_rates["BB"]) / (w_pa + 500),
    hr = (sum(yr_w * is_hr) + 500 * lg_rates["HR"]) / (w_pa + 500),
    r1b = (sum(yr_w * is_1b) + 500 * lg_rates["1B"]) / (w_pa + 500),
    r2b = (sum(yr_w * is_2b) + 500 * lg_rates["2B"]) / (w_pa + 500),
    r3b = (sum(yr_w * is_3b) + 500 * lg_rates["3B"]) / (w_pa + 500),
    .groups = "drop"
  )

team_bp_pre <- pa_pre %>%
  filter(is_sp_pa == 0L) %>%
  group_by(pitch_team) %>%
  summarise(
    w_bf = sum(yr_w),
    k = (sum(yr_w * is_so) + 400 * lg_rates["SO"]) / (w_bf + 400),
    bb = (sum(yr_w * is_bb) + 400 * lg_rates["BB"]) / (w_bf + 400),
    hr = (sum(yr_w * is_hr) + 400 * lg_rates["HR"]) / (w_bf + 400),
    babip = (sum(yr_w * is_hit_bip) + 500 * lg_babip) / (sum(yr_w * is_bip) + 500),
    .groups = "drop"
  )

# ------------------------------------------------------------------------------
# 3. Strictly Causal In-Season 2026 Cumulative Stats (d < game_date)
# ------------------------------------------------------------------------------
pa26 <- pa[pa$game_year == 2026L, ]

# Daily aggregated stats per pitcher, batter, and team bullpen, then lag cumsum by date
make_causal_cum <- function(df_in, id_col) {
  daily <- df_in %>%
    group_by(.data[[id_col]], game_date) %>%
    summarise(
      d_pa = n(),
      d_so = sum(is_so),
      d_bb = sum(is_bb),
      d_hr = sum(is_hr),
      d_1b = sum(is_1b),
      d_2b = sum(is_2b),
      d_3b = sum(is_3b),
      d_bip = sum(is_bip),
      d_hbip = sum(is_hit_bip),
      .groups = "drop"
    ) %>%
    arrange(.data[[id_col]], game_date) %>%
    group_by(.data[[id_col]]) %>%
    mutate(
      c_pa = lag(cumsum(d_pa), default = 0L),
      c_so = lag(cumsum(d_so), default = 0L),
      c_bb = lag(cumsum(d_bb), default = 0L),
      c_hr = lag(cumsum(d_hr), default = 0L),
      c_1b = lag(cumsum(d_1b), default = 0L),
      c_2b = lag(cumsum(d_2b), default = 0L),
      c_3b = lag(cumsum(d_3b), default = 0L),
      c_bip = lag(cumsum(d_bip), default = 0L),
      c_hbip = lag(cumsum(d_hbip), default = 0L)
    ) %>%
    ungroup() %>%
    select(all_of(id_col), game_date, starts_with("c_"))
  daily
}

p26_cum <- make_causal_cum(pa26, "pitcher")
b26_cum <- make_causal_cum(pa26, "batter")
bp26_cum <- make_causal_cum(pa26[pa26$is_sp_pa == 0L, ], "pitch_team")

# Causal in-season starter BF/GS (d < game_date)
sp26_bf_cum <- pa26 %>%
  filter(is_sp_pa == 1L) %>%
  group_by(pitcher, game_date, game_pk) %>%
  summarise(bf = n(), .groups = "drop") %>%
  group_by(pitcher, game_date) %>%
  summarise(d_gs = n(), d_bf = sum(bf), .groups = "drop") %>%
  arrange(pitcher, game_date) %>%
  group_by(pitcher) %>%
  mutate(
    c_gs = lag(cumsum(d_gs), default = 0L),
    c_sp_bf = lag(cumsum(d_bf), default = 0L)
  ) %>%
  ungroup() %>%
  select(pitcher, game_date, c_gs, c_sp_bf)

# ------------------------------------------------------------------------------
# 4. Extract Exact 2026 Game Cards (Starters, 9-Man Lineups, Actual Outcomes)
# ------------------------------------------------------------------------------
cat("Building 2026 game cards (starters, 9-man lineups, actual scores & SP K)...\n")

# Actual SP strikeouts & F5 scores per game
sp_actual <- pa26 %>%
  filter(is_sp_pa == 1L) %>%
  group_by(game_pk, inning_topbot) %>%
  summarise(
    sp_id = first(pitcher),
    sp_hand = first(p_throws),
    sp_k = sum(is_so),
    sp_bf = n(),
    .groups = "drop"
  )

f5_scores <- pa26 %>%
  filter(inning <= 5L) %>%
  group_by(game_pk, inning_topbot) %>%
  summarise(runs_f5 = max(post_bat_score, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = inning_topbot, values_from = runs_f5, values_fill = 0L) %>%
  rename(away_f5 = Top, home_f5 = Bot)

games26 <- pa26 %>%
  group_by(game_pk) %>%
  summarise(
    game_date = first(game_date),
    home_team = first(home_team),
    away_team = first(away_team),
    .groups = "drop"
  ) %>%
  inner_join(sched26, by = "game_pk") %>%
  inner_join(sp_actual %>% filter(inning_topbot == "Top") %>%
               select(game_pk, home_sp = sp_id, home_sp_hand = sp_hand, home_sp_k = sp_k),
             by = "game_pk") %>%
  inner_join(sp_actual %>% filter(inning_topbot == "Bot") %>%
               select(game_pk, away_sp = sp_id, away_sp_hand = sp_hand, away_sp_k = sp_k),
             by = "game_pk") %>%
  left_join(f5_scores, by = "game_pk") %>%
  filter(home_score != away_score) %>%
  arrange(game_date, game_pk)

# Extract exact 9-man starting batting order per (game_pk, inning_topbot)
lineups26 <- pa26 %>%
  group_by(game_pk, inning_topbot, batter) %>%
  summarise(first_ab = min(at_bat_number), b_hand = first(stand), .groups = "drop") %>%
  arrange(game_pk, inning_topbot, first_ab) %>%
  group_by(game_pk, inning_topbot) %>%
  mutate(slot = row_number()) %>%
  filter(slot <= 9L) %>%
  ungroup()

# Keep only games with full 9-man lineups on both sides
valid_gpk <- lineups26 %>%
  group_by(game_pk, inning_topbot) %>%
  summarise(n_b = n(), .groups = "drop") %>%
  group_by(game_pk) %>%
  summarise(ok = n() == 2L && all(n_b == 9L), .groups = "drop") %>%
  filter(ok) %>%
  pull(game_pk)

games26 <- games26 %>% filter(game_pk %in% valid_gpk) %>% arrange(game_date, game_pk)
if (mode == "smoke") {
  # Deterministic 160-game sample across the full 2026 calendar
  idx_sm <- unique(round(seq(1, nrow(games26), length.out = min(160L, nrow(games26)))))
  games26 <- games26[idx_sm, ]
}
cat(sprintf("Evaluating %d locked 2026 regular-season games (%d SP starts).\n",
            nrow(games26), 2L * nrow(games26)))

# Fast O(1) hash environments for building game specs (avoid O(N) named-vector scans!)
make_hash_idx <- function(keys) {
  e <- new.env(hash = TRUE, parent = emptyenv(), size = max(length(keys), 16L))
  for (k in seq_along(keys)) {
    assign(keys[k], k, envir = e)
  }
  e
}
hash_get <- function(env, key) {
  val <- get0(key, envir = env, ifnotfound = NA_integer_)
  val
}

p_pre_idx <- make_hash_idx(p_pre$pitcher)
b_pre_idx <- make_hash_idx(b_pre$batter)
tb_idx <- make_hash_idx(team_bat_pre$bat_team)
bp_idx <- make_hash_idx(team_bp_pre$pitch_team)
bf_idx <- make_hash_idx(bf25$retro_tm)

p26_map <- make_hash_idx(paste(p26_cum$pitcher, p26_cum$game_date, sep = "|"))
b26_map <- make_hash_idx(paste(b26_cum$batter, b26_cum$game_date, sep = "|"))
bp26_map <- make_hash_idx(paste(bp26_cum$pitch_team, bp26_cum$game_date, sep = "|"))
spbf_map <- make_hash_idx(paste(sp26_bf_cum$pitcher, sp26_bf_cum$game_date, sep = "|"))

# Pre-split lineups by game_pk + side
lu_sub <- lineups26 %>% filter(game_pk %in% games26$game_pk)
lu_away_list <- split(lu_sub[lu_sub$inning_topbot == "Top", ], lu_sub$game_pk[lu_sub$inning_topbot == "Top"])
lu_home_list <- split(lu_sub[lu_sub$inning_topbot == "Bot", ], lu_sub$game_pk[lu_sub$inning_topbot == "Bot"])

# Helper constructors for each ablation level
make_sp_profile <- function(pid, hand_obs, gdate, use_hook, use_inseason, use_unc) {
  i <- hash_get(p_pre_idx, pid)
  if (is.na(i)) {
    k0 <- lg_rates["SO"]; bb0 <- lg_rates["BB"]; hr0 <- lg_rates["HR"]
    babip0 <- lg_babip; mbf0 <- 22.5; hsd0 <- 4.2; sdk0 <- med_sd_k
  } else {
    k0 <- if (use_inseason) p_pre$k_pn[i] else p_pre$k_base[i]
    bb0 <- p_pre$bb_base[i]; hr0 <- p_pre$hr_base[i]; babip0 <- p_pre$babip_base[i]
    mbf0 <- p_pre$mean_bf[i]; hsd0 <- p_pre$hook_sd[i]; sdk0 <- p_pre$sd_k_rate[i]
  }
  if (use_inseason) {
    j <- hash_get(p26_map, paste(pid, gdate, sep = "|"))
    if (!is.na(j) && p26_cum$c_pa[j] > 0L) {
      n_c <- p26_cum$c_pa[j]
      k0 <- (p26_cum$c_so[j] + 150 * k0) / (n_c + 150)
      bb0 <- (p26_cum$c_bb[j] + 180 * bb0) / (n_c + 180)
      hr0 <- (p26_cum$c_hr[j] + 280 * hr0) / (n_c + 280)
      babip0 <- (p26_cum$c_hbip[j] + 300 * babip0) / (p26_cum$c_bip[j] + 300)
    }
    js <- hash_get(spbf_map, paste(pid, gdate, sep = "|"))
    if (!is.na(js) && sp26_bf_cum$c_gs[js] > 0L) {
      mbf0 <- (sp26_bf_cum$c_sp_bf[js] + 4 * mbf0) / (sp26_bf_cum$c_gs[js] + 4)
    }
  }
  PitcherProfile(
    name = pid,
    hand = hand_obs,
    k_rate = pmin(pmax(k0, 0.05), 0.50),
    bb_rate = pmin(pmax(bb0, 0.02), 0.25),
    hr_rate = pmin(pmax(hr0, 0.005), 0.10),
    babip = pmin(pmax(babip0, 0.20), 0.40),
    mean_bf = if (use_hook) pmin(pmax(mbf0, 12), 29) else 24.0,
    hook_sd = if (use_hook) hsd0 else 0.0,
    sd_k_rate = if (use_unc) sdk0 else 0.0,
    sd_bb_rate = if (use_unc) 0.012 else 0.0,
    sd_hr_rate = if (use_unc) 0.005 else 0.0
  )
}

make_bp_profile <- function(tm, gdate, use_team_bp, use_inseason) {
  if (!use_team_bp) {
    return(PitcherProfile(
      name = "LG_BP", hand = "R",
      k_rate = lg_rates["SO"], bb_rate = lg_rates["BB"],
      hr_rate = lg_rates["HR"], babip = lg_babip,
      mean_bf = 27, hook_sd = 0, sd_k_rate = 0, sd_bb_rate = 0, sd_hr_rate = 0
    ))
  }
  i <- hash_get(bp_idx, tm)
  k0 <- if (is.na(i)) lg_rates["SO"] else team_bp_pre$k[i]
  bb0 <- if (is.na(i)) lg_rates["BB"] else team_bp_pre$bb[i]
  hr0 <- if (is.na(i)) lg_rates["HR"] else team_bp_pre$hr[i]
  babip0 <- if (is.na(i)) lg_babip else team_bp_pre$babip[i]
  if (use_inseason) {
    j <- hash_get(bp26_map, paste(tm, gdate, sep = "|"))
    if (!is.na(j) && bp26_cum$c_pa[j] > 0L) {
      n_c <- bp26_cum$c_pa[j]
      k0 <- (bp26_cum$c_so[j] + 400 * k0) / (n_c + 400)
      bb0 <- (bp26_cum$c_bb[j] + 400 * bb0) / (n_c + 400)
      hr0 <- (bp26_cum$c_hr[j] + 500 * hr0) / (n_c + 500)
      babip0 <- (bp26_cum$c_hbip[j] + 500 * babip0) / (bp26_cum$c_bip[j] + 500)
    }
  }
  PitcherProfile(
    name = paste0(tm, "_BP"), hand = "R",
    k_rate = pmin(pmax(k0, 0.08), 0.45),
    bb_rate = pmin(pmax(bb0, 0.03), 0.20),
    hr_rate = pmin(pmax(hr0, 0.005), 0.08),
    babip = pmin(pmax(babip0, 0.22), 0.38),
    mean_bf = 27, hook_sd = 0, sd_k_rate = 0, sd_bb_rate = 0, sd_hr_rate = 0
  )
}

make_lineup_spec <- function(tm, lu_df, gdate, use_order, use_inseason) {
  if (!use_order) {
    i <- hash_get(tb_idx, tm)
    bp_one <- if (is.na(i)) {
      BatterProfile(name = paste0(tm, "_AVG"), hand = "R")
    } else {
      BatterProfile(
        name = paste0(tm, "_AVG"), hand = "R",
        k_rate = team_bat_pre$k[i], bb_rate = team_bat_pre$bb[i],
        hr_rate = team_bat_pre$hr[i], single_rate = team_bat_pre$r1b[i],
        double_rate = team_bat_pre$r2b[i], triple_rate = team_bat_pre$r3b[i]
      )
    }
    return(LineupSpec(team = tm, batters = rep(list(bp_one), 9L)))
  }
  bats <- lapply(seq_len(9L), function(s) {
    bid <- lu_df$batter[s]
    bh <- lu_df$b_hand[s]
    i <- hash_get(b_pre_idx, bid)
    if (is.na(i)) {
      k0 <- lg_rates["SO"]; bb0 <- lg_rates["BB"]; hr0 <- lg_rates["HR"]
      r1 <- lg_rates["1B"]; r2 <- lg_rates["2B"]; r3 <- lg_rates["3B"]
    } else {
      k0 <- if (use_inseason) b_pre$k_pn[i] else b_pre$k_base[i]
      bb0 <- b_pre$bb_base[i]; hr0 <- b_pre$hr_base[i]
      r1 <- b_pre$r1b_base[i]; r2 <- b_pre$r2b_base[i]; r3 <- b_pre$r3b_base[i]
    }
    if (use_inseason) {
      j <- hash_get(b26_map, paste(bid, gdate, sep = "|"))
      if (!is.na(j) && b26_cum$c_pa[j] > 0L) {
        n_c <- b26_cum$c_pa[j]
        k0 <- (b26_cum$c_so[j] + 150 * k0) / (n_c + 150)
        bb0 <- (b26_cum$c_bb[j] + 180 * bb0) / (n_c + 180)
        hr0 <- (b26_cum$c_hr[j] + 250 * hr0) / (n_c + 250)
        r1 <- (b26_cum$c_1b[j] + 220 * r1) / (n_c + 220)
        r2 <- (b26_cum$c_2b[j] + 240 * r2) / (n_c + 240)
        r3 <- (b26_cum$c_3b[j] + 300 * r3) / (n_c + 300)
      }
    }
    # Guard total probability < 0.96 so OUT >= 0.04
    tot_non_out <- k0 + bb0 + hr0 + r1 + r2 + r3
    if (tot_non_out > 0.94) {
      sc <- 0.94 / tot_non_out
      k0 <- k0 * sc; bb0 <- bb0 * sc; hr0 <- hr0 * sc
      r1 <- r1 * sc; r2 <- r2 * sc; r3 <- r3 * sc
    }
    BatterProfile(
      name = bid, hand = bh,
      k_rate = k0, bb_rate = bb0, hr_rate = hr0,
      single_rate = r1, double_rate = r2, triple_rate = r3
    )
  })
  LineupSpec(team = tm, batters = bats)
}

build_slate <- function(use_order, use_hook_bp_park, use_inseason, use_unc) {
  n_g <- nrow(games26)
  lapply(seq_len(n_g), function(idx) {
    g <- games26[idx, ]
    gpk_c <- as.character(g$game_pk)
    pf_hr_v <- 1.0; pf_so_v <- 1.0; pf_babip_v <- 1.0
    if (use_hook_bp_park) {
      rt <- map_statcast_to_retro(g$home_team)
      bi <- hash_get(bf_idx, rt)
      if (!is.na(bi)) {
        pf_hr_v <- bf25$pf_hr[bi]
        pf_so_v <- bf25$pf_so[bi]
        pf_babip_v <- bf25$pf_babip[bi]
      }
    }
    list(
      game_id = gpk_c,
      away_sp = make_sp_profile(g$away_sp, g$away_sp_hand, g$game_date,
                                use_hook_bp_park, use_inseason, use_unc),
      home_sp = make_sp_profile(g$home_sp, g$home_sp_hand, g$game_date,
                                use_hook_bp_park, use_inseason, use_unc),
      away_bp = make_bp_profile(g$away_team, g$game_date, use_hook_bp_park, use_inseason),
      home_bp = make_bp_profile(g$home_team, g$game_date, use_hook_bp_park, use_inseason),
      away_lineup = make_lineup_spec(g$away_team, lu_away_list[[gpk_c]], g$game_date,
                                     use_order, use_inseason),
      home_lineup = make_lineup_spec(g$home_team, lu_home_list[[gpk_c]], g$game_date,
                                     use_order, use_inseason),
      config = SimConfig(
        n_sims = n_sims_run,
        seed = 202606600L + idx,
        park_hr_factor = pf_hr_v,
        park_k_factor = pf_so_v,
        park_hit_factor = pf_babip_v,
        extra_innings_ghost = TRUE,
        propagate_uncertainty = use_unc,
        league_rates = lg_rates
      )
    )
  })
}

# ------------------------------------------------------------------------------
# 5. Run 5-Model Ablation Ladder in Parallel via Deadlock-Free PSOCK Cluster
# ------------------------------------------------------------------------------
# Note: After DuckDB/Arrow C++ thread pools are initialized in the parent R
# process, POSIX fork() (mclapply) can deadlock on glibc/allocator mutexes.
# Using parallel::makePSOCKcluster() guarantees 100% deadlock-free execution.
ablations <- list(
  A0_TeamAvg_Static         = list(ord = FALSE, hbp = FALSE, ins = FALSE, unc = FALSE),
  A1_Plus_LineupOrder       = list(ord = TRUE,  hbp = FALSE, ins = FALSE, unc = FALSE),
  A2_Plus_Hook_Bullpen_Park = list(ord = TRUE,  hbp = TRUE,  ins = FALSE, unc = FALSE),
  A3_Plus_InSeasonEB_PN     = list(ord = TRUE,  hbp = TRUE,  ins = TRUE,  unc = FALSE),
  A4_Full_EpistemicMC       = list(ord = TRUE,  hbp = TRUE,  ins = TRUE,  unc = TRUE)
)

cl <- parallel::makePSOCKcluster(min(n_cores, nrow(games26)))
on.exit(parallel::stopCluster(cl), add = TRUE)
parallel::clusterEvalQ(cl, {
  suppressPackageStartupMessages(library(mlbr))
  NULL
})

run_slate_psock <- function(slate, total_line = 8.5, k_threshold = 6L) {
  n_w <- length(cl)
  chunks <- split(slate, cut(seq_along(slate), breaks = min(n_w, length(slate)), labels = FALSE))
  # Pass namespace function directly so parLapply does NOT serialize globalenv()!
  res_chunks <- parallel::parLapply(
    cl, chunks, mlbr::mlbr_simulate_slate,
    cores = 1L, total_line = total_line, k_threshold = k_threshold
  )
  dplyr::bind_rows(res_chunks)
}

eval_slate <- function(sim_df, label) {
  m <- games26 %>%
    mutate(game_id = as.character(game_pk)) %>%
    inner_join(sim_df, by = "game_id") %>%
    mutate(
      home_win = as.integer(home_score > away_score),
      total_runs = home_score + away_score,
      over_8_5 = as.integer(total_runs > 8.5),
      p_hw_clip = pmin(pmax(p_home_win, 1e-4), 1 - 1e-4),
      # ADR-007 pre-registered MLB HFA (0.535 -> +0.1402 logit)
      p_hw_hfa = stats::plogis(stats::qlogis(p_hw_clip) + 0.1402),
      p_f5_cond = pmin(pmax(p_home_f5 / pmax(1 - p_tie_f5, 0.05), 1e-4), 1 - 1e-4),
      p_o85_clip = pmin(pmax(p_over_line, 1e-4), 1 - 1e-4)
    )

  # F5 non-ties
  f5_nt <- m %>% filter(!is.na(home_f5), !is.na(away_f5), home_f5 != away_f5) %>%
    mutate(f5_hw = as.integer(home_f5 > away_f5))

  # Starter strikeouts (both sides stacked -> 2 * n_games starts)
  k_obs <- c(m$away_sp_k, m$home_sp_k)
  k_hat <- c(m$mean_away_sp_k, m$mean_home_sp_k)
  k_over <- as.integer(k_obs >= 6L)
  k_p_over <- pmin(pmax(c(m$p_away_k_ge, m$p_home_k_ge), 1e-4), 1 - 1e-4)

  # Calibration slope on ML logit
  logit_p <- stats::qlogis(m$p_hw_clip)
  cal_fit <- stats::glm(m$home_win ~ logit_p, family = stats::binomial())

  list(
    merged = m,
    summary = tibble(
      model = label,
      n_games = nrow(m),
      ml_logloss = mlbr_logloss(m$home_win, m$p_hw_clip),
      ml_hfa_logloss = mlbr_logloss(m$home_win, m$p_hw_hfa),
      ml_brier = mlbr_brier(m$home_win, m$p_hw_hfa),
      ml_auc = mlbr_auc(m$home_win, m$p_hw_hfa),
      ml_ece = mlbr_ece(m$home_win, m$p_hw_hfa),
      ml_cal_slope = unname(stats::coef(cal_fit)[2]),
      f5_logloss = mlbr_logloss(f5_nt$f5_hw, f5_nt$p_f5_cond),
      f5_auc = mlbr_auc(f5_nt$f5_hw, f5_nt$p_f5_cond),
      tot_rmse = mlbr_rmse(m$total_runs, m$mean_total),
      tot_mae = mlbr_mae(m$total_runs, m$mean_total),
      o85_logloss = mlbr_logloss(m$over_8_5, m$p_o85_clip),
      sp_k_rmse = mlbr_rmse(k_obs, k_hat),
      sp_k_mae = mlbr_mae(k_obs, k_hat),
      sp_k_o55_ll = mlbr_logloss(k_over, k_p_over),
      sp_k_o55_auc = mlbr_auc(k_over, k_p_over)
    )
  )
}

results_list <- list()
merged_list <- list()
for (nm in names(ablations)) {
  ab <- ablations[[nm]]
  ts <- proc.time()
  slate <- build_slate(ab$ord, ab$hbp, ab$ins, ab$unc)
  sim_df <- run_slate_psock(slate, total_line = 8.5, k_threshold = 6L)
  ev <- eval_slate(sim_df, nm)
  results_list[[nm]] <- ev$summary
  merged_list[[nm]] <- ev$merged
  cat(sprintf("  %-26s | ML LL=%.5f (HFA=%.5f) AUC=%.4f | Tot RMSE=%.3f | SP K RMSE=%.3f O5.5 AUC=%.4f [%.1fs]\n",
              nm, ev$summary$ml_logloss, ev$summary$ml_hfa_logloss, ev$summary$ml_auc, ev$summary$tot_rmse,
              ev$summary$sp_k_rmse, ev$summary$sp_k_o55_auc, (proc.time() - ts)[["elapsed"]]))
}

ablation_tbl <- bind_rows(results_list)
cat("\n=== Full 5-Model Ablation Table (Locked 2026 OOS) ===\n")
print(ablation_tbl, width = 160)

# Strictly chronological H1 -> H2 Platt calibration check on A4
m_a4 <- merged_list[["A4_Full_EpistemicMC"]]
m_a0 <- merged_list[["A0_TeamAvg_Static"]]
h1_mask <- m_a4$game_date < "2026-07-01"
h2_mask <- m_a4$game_date >= "2026-07-01"

B_boot <- if (mode == "smoke") 200L else 1000L
boot_ml <- date_cluster_boot_diff(
  row_bin_ll(m_a0$home_win, m_a0$p_hw_clip),
  row_bin_ll(m_a4$home_win, m_a4$p_hw_clip),
  m_a4$game_date, B = B_boot, seed = 2026066L
)
boot_k <- date_cluster_boot_diff(
  (c(m_a0$away_sp_k, m_a0$home_sp_k) - c(m_a0$mean_away_sp_k, m_a0$mean_home_sp_k))^2,
  (c(m_a4$away_sp_k, m_a4$home_sp_k) - c(m_a4$mean_away_sp_k, m_a4$mean_home_sp_k))^2,
  c(m_a4$game_date, m_a4$game_date), B = B_boot, seed = 2026067L
)
cat(sprintf("\nDate-Clustered Bootstrap A4 vs A0 ML dLL: %+.5f (95%% CI [%+.5f, %+.5f], P<0=%.4f)\n",
            boot_ml$point, boot_ml$ci_lo, boot_ml$ci_hi, boot_ml$p_lt_0))
cat(sprintf("Date-Clustered Bootstrap A4 vs A0 SP K dMSE: %+.4f (95%% CI [%+.4f, %+.4f], P<0=%.4f)\n",
            boot_k$point, boot_k$ci_lo, boot_k$ci_hi, boot_k$p_lt_0))

if (sum(h1_mask) >= 50L && sum(h2_mask) >= 50L) {
  platt_h1 <- stats::glm(home_win ~ stats::qlogis(p_hw_clip),
                         data = m_a4[h1_mask, ], family = stats::binomial())
  p_h2_cal <- as.numeric(stats::predict(platt_h1, newdata = m_a4[h2_mask, ], type = "response"))
  cat(sprintf("H2 Locked Calibration Check (n=%d): Raw A4 LL=%.5f -> H1-Platt Calibrated A4 LL=%.5f\n",
              sum(h2_mask),
              mlbr_logloss(m_a4$home_win[h2_mask], m_a4$p_hw_clip[h2_mask]),
              mlbr_logloss(m_a4$home_win[h2_mask], p_h2_cal)))
}

# ------------------------------------------------------------------------------
# 6. Save Gold Parquet Outputs & 4-Asset Dark Cyber Figures
# ------------------------------------------------------------------------------
suffix <- if (mode == "full") "" else "_smoke"
arrow::write_parquet(ablation_tbl, file.path(out_dir, paste0("exp066_mc_ablation_summary", suffix, ".parquet")), compression = "zstd")
arrow::write_parquet(
  m_a4 %>% select(game_pk, game_date, away_team = away_team.x, home_team = home_team.x,
                  away_score, home_score, home_win, total_runs,
                  p_home_win, p_home_f5, p_tie_f5, mean_total, sd_total, p_over_line,
                  away_sp_k, mean_away_sp_k, p_away_k_ge, home_sp_k, mean_home_sp_k, p_home_k_ge),
  file.path(out_dir, paste0("exp066_mc_game_predictions_2026", suffix, ".parquet")),
  compression = "zstd"
)

if (mode == "full") {
  cat("\n--- Generating 4-Asset Dark Cyber Figures ---\n")

  # Figure 1: 5-Model Ablation Ladder (ML LogLoss & SP K RMSE)
  fig1_df <- ablation_tbl %>%
    mutate(
      label = dplyr::recode(
        model,
        A0_TeamAvg_Static = "A0: Team-Avg Static",
        A1_Plus_LineupOrder = "A1: +9-Man Lineup Order",
        A2_Plus_Hook_Bullpen_Park = "A2: +Hook/Bullpen/Park",
        A3_Plus_InSeasonEB_PN = "A3: +In-Season EB & PitchNet+",
        A4_Full_EpistemicMC = "A4: Full Epistemic MC"
      ),
      label = factor(label, levels = label),
      is_best = model == "A4_Full_EpistemicMC"
    )

  p1 <- mlbr_clean_plot(function(d) {
    d_long <- tidyr::pivot_longer(
      d, cols = c("ml_logloss", "sp_k_rmse"),
      names_to = "metric", values_to = "val"
    )
    d_long$metric <- ifelse(d_long$metric == "ml_logloss",
                            "Full-Game Moneyline Log-Loss",
                            "Starting Pitcher Strikeout RMSE")
    ggplot2::ggplot(d_long, ggplot2::aes(x = label, y = val, fill = is_best)) +
      ggplot2::geom_col(width = 0.62, show.legend = FALSE) +
      ggplot2::geom_text(ggplot2::aes(label = sprintf("%.4f", val)),
                         hjust = -0.08, color = "#e2e8f0", size = 3.3) +
      ggplot2::coord_flip() +
      ggplot2::facet_wrap(~metric, scales = "free_x") +
      ggplot2::scale_fill_manual(values = c("FALSE" = "#38bdf8", "TRUE" = "#10b981")) +
      ggplot2::labs(
        title = "EXP-066: Locked 2026 Unified Monte Carlo Ablation Ladder (2,429 Games / 4,858 Starts)",
        subtitle = "Marginal OOS gain from Lineup Order, Hook/Bullpen/Park, In-Season EB + PitchNet+, and EXP-065 Epistemic Uncertainty",
        x = NULL, y = NULL
      ) +
      ggplot2::theme_minimal(base_size = 11) +
      ggplot2::theme(
        plot.background = ggplot2::element_rect(fill = "#090d16", color = NA),
        panel.background = ggplot2::element_rect(fill = "#111827", color = NA),
        panel.grid.major = ggplot2::element_line(color = "#1e293b"),
        panel.grid.minor = ggplot2::element_blank(),
        strip.background = ggplot2::element_rect(fill = "#1e293b", color = NA),
        strip.text = ggplot2::element_text(color = "#38bdf8", face = "bold"),
        text = ggplot2::element_text(color = "#e2e8f0"),
        axis.text = ggplot2::element_text(color = "#cbd5e1"),
        plot.title = ggplot2::element_text(color = "#38bdf8", face = "bold"),
        plot.subtitle = ggplot2::element_text(color = "#94a3b8")
      )
  }, d = fig1_df)

  w1 <- plotly::plot_ly(
    fig1_df, x = ~label, y = ~ml_logloss, type = "bar",
    marker = list(color = ifelse(fig1_df$is_best, "#10b981", "#38bdf8")),
    text = ~sprintf("ML LL: %.5f<br>ML AUC: %.4f<br>SP K RMSE: %.4f<br>K O5.5 AUC: %.4f",
                    ml_logloss, ml_auc, sp_k_rmse, sp_k_o55_auc),
    hoverinfo = "text"
  ) %>%
    plotly::layout(
      title = list(text = "EXP-066: Locked 2026 Unified Monte Carlo Ablation", font = list(color = "#38bdf8")),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
      xaxis = list(title = "", gridcolor = "#1e293b"),
      yaxis = list(title = "Moneyline Log-Loss", gridcolor = "#1e293b")
    )

  save_plot_assets(p1, "fig_66_mc_ablation_ladder", dir = fig_dir, data = fig1_df,
                   width = 12, height = 5.5, dpi = 300)
  htmlwidgets::saveWidget(w1, file.path(fig_dir, "fig_66_mc_ablation_ladder.html"), selfcontained = FALSE)
  file.copy(file.path(fig_dir, "fig_66_mc_ablation_ladder.png"),
            file.path(site_assets, "fig_66_mc_ablation_ladder.png"), overwrite = TRUE)

  # Figure 2: Calibration Reliability Curve (ML & Starter Over 5.5 K)
  ece_ml <- mlbr_ece(m_a4$home_win, m_a4$p_hw_clip, n_bins = 10L, return_bins = TRUE)$bins %>%
    mutate(market = "Full-Game Moneyline (Home Win)")
  k_over_all <- as.integer(c(m_a4$away_sp_k, m_a4$home_sp_k) >= 6L)
  k_p_all <- pmin(pmax(c(m_a4$p_away_k_ge, m_a4$p_home_k_ge), 1e-4), 1 - 1e-4)
  ece_k <- mlbr_ece(k_over_all, k_p_all, n_bins = 10L, return_bins = TRUE)$bins %>%
    mutate(market = "Starter Strikeouts (Over 5.5 K)")
  fig2_df <- bind_rows(ece_ml, ece_k)

  p2 <- mlbr_clean_plot(function(d) {
    ggplot2::ggplot(d, ggplot2::aes(x = mean_pred, y = mean_obs, color = market)) +
      ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#94a3b8") +
      ggplot2::geom_line(linewidth = 1.1) +
      ggplot2::geom_point(ggplot2::aes(size = n)) +
      ggplot2::scale_color_manual(values = c("#38bdf8", "#10b981")) +
      ggplot2::labs(
        title = "A4 Full Epistemic Monte Carlo Reliability Curves (Locked 2026 OOS)",
        subtitle = "Joint probability calibration across Full-Game Moneyline and Starter Over 5.5 K from one simulation",
        x = "Mean Simulated Probability", y = "Observed Frequency", color = "Market", size = "Bin N"
      ) +
      ggplot2::theme_minimal(base_size = 12) +
      ggplot2::theme(
        plot.background = ggplot2::element_rect(fill = "#090d16", color = NA),
        panel.background = ggplot2::element_rect(fill = "#111827", color = NA),
        panel.grid.major = ggplot2::element_line(color = "#1e293b"),
        panel.grid.minor = ggplot2::element_blank(),
        text = ggplot2::element_text(color = "#e2e8f0"),
        axis.text = ggplot2::element_text(color = "#cbd5e1"),
        plot.title = ggplot2::element_text(color = "#38bdf8", face = "bold"),
        plot.subtitle = ggplot2::element_text(color = "#94a3b8")
      )
  }, d = fig2_df)

  w2 <- plotly::plot_ly(
    fig2_df, x = ~mean_pred, y = ~mean_obs, color = ~market,
    colors = c("#38bdf8", "#10b981"), type = "scatter", mode = "lines+markers"
  ) %>%
    plotly::layout(
      title = list(text = "EXP-066: A4 Monte Carlo Calibration Reliability (2026 OOS)", font = list(color = "#38bdf8")),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
      xaxis = list(title = "Predicted Probability", gridcolor = "#1e293b"),
      yaxis = list(title = "Observed Frequency", gridcolor = "#1e293b")
    )

  save_plot_assets(p2, "fig_66_mc_calibration_reliability", dir = fig_dir, data = fig2_df,
                   width = 10, height = 5.5, dpi = 300)
  htmlwidgets::saveWidget(w2, file.path(fig_dir, "fig_66_mc_calibration_reliability.html"), selfcontained = FALSE)
  file.copy(file.path(fig_dir, "fig_66_mc_calibration_reliability.png"),
            file.path(site_assets, "fig_66_mc_calibration_reliability.png"), overwrite = TRUE)
}

elapsed <- (proc.time() - t0)[["elapsed"]]
cat(sprintf("\n=== EXP-066 [%s] COMPLETE in %.1f sec ===\n", toupper(mode), elapsed))
