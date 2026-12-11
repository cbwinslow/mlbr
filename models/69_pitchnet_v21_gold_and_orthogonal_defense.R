#!/usr/bin/env Rscript
# 69_pitchnet_v21_gold_and_orthogonal_defense.R
# EXP-069: PitchNet v2.1 Silver -> Gold Contact-Quality & Sequencing Leaderboards
# (4.53M Hawk-Eye pitches, 2020-2026) + Level 2 OOS Projection Lift + Orthogonal
# Statcast OAA Defense in C99 GameSimulator v2 (n_sims=4000, 2,429 locked 2026 games).

suppressPackageStartupMessages({
  library(DBI)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(arrow)
})

library(mlbr)

t0 <- proc.time()
lake <- default_lake()
out_dir <- file.path(lake, "data", "processed")
gold_dir <- file.path(lake, "data", "gold")
n_cores <- min(parallel::detectCores(logical = FALSE), 16L)

cat(sprintf("=== EXP-069: PitchNet v2.1 Gold Bridge + Orthogonal OAA Defense [cores=%d] ===\n", n_cores))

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

date_cluster_boot_diff <- function(loss_a, loss_b, dates, B = 1000L, seed = 2026069L) {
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

# ==============================================================================
# PART A: Full-Population Gold PitchNet v2.1 Leaderboards (2020-2026)
# ==============================================================================
cat("\n--- PART A: Materializing Gold PitchNet v2.1 Pitcher & Batter Leaderboards (2020-2026) ---\n")

pn21_pitcher_raw <- DBI::dbGetQuery(con, "
  SELECT
    p.game_year,
    CAST(p.pitcher AS VARCHAR) AS pitcher_id,
    COUNT(*) AS n_pitches,
    SUM(CASE WHEN s.events IS NOT NULL AND s.events <> '' THEN 1 ELSE 0 END) AS n_pa,
    SUM(CASE WHEN s.type = 'X' THEN 1 ELSE 0 END) AS n_bip,
    AVG(p.pn21_p_swing) AS pn21_p_swing,
    AVG(p.pn21_p_whiff) AS pn21_p_whiff,
    AVG(p.pn21_p_cs) AS pn21_p_cs,
    AVG(p.pn21_p_k) AS pn21_p_k,
    AVG(p.pn21_p_in_play) AS pn21_p_in_play,
    AVG(p.pn21_p_bip_out) AS pn21_p_bip_out,
    AVG(p.pn21_p_bip_1b) AS pn21_p_bip_1b,
    AVG(p.pn21_p_bip_xbh) AS pn21_p_bip_xbh,
    AVG(p.pn21_p_bip_hr) AS pn21_p_bip_hr,
    AVG(p.pn21_ewoba_bip) AS pn21_ewoba_bip,
    AVG(CASE WHEN s.type = 'X' THEN p.pn21_ewoba_bip ELSE NULL END) AS pn21_ewoba_on_bip,
    AVG(p.pn21_next_entropy) AS pn21_next_entropy,
    AVG(p.pn21_next_top1_p) AS pn21_next_top1_p,
    SUM(CASE WHEN s.events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS obs_so,
    SUM(CASE WHEN s.events = 'home_run' THEN 1 ELSE 0 END) AS obs_hr,
    SUM(CASE WHEN s.type = 'X' AND TRY_CAST(s.woba_denom AS DOUBLE) > 0 THEN TRY_CAST(s.woba_value AS DOUBLE) ELSE 0 END) AS obs_bip_woba_num,
    SUM(CASE WHEN s.type = 'X' AND TRY_CAST(s.woba_denom AS DOUBLE) > 0 THEN TRY_CAST(s.woba_denom AS DOUBLE) ELSE 0 END) AS obs_bip_woba_den
  FROM v_statcast_pitchnet_v21 p
  INNER JOIN v_statcast s
    ON p.game_year = s.game_year
   AND p.game_pk = s.game_pk
   AND p.at_bat_number = s.at_bat_number
   AND p.pitch_number = s.pitch_number
  WHERE p.game_type = 'R'
  GROUP BY p.game_year, p.pitcher
  ORDER BY p.game_year, p.pitcher
")

pn21_batter_raw <- DBI::dbGetQuery(con, "
  SELECT
    p.game_year,
    CAST(CAST(s.batter AS BIGINT) AS VARCHAR) AS batter_id,
    COUNT(*) AS n_pitches,
    SUM(CASE WHEN s.events IS NOT NULL AND s.events <> '' THEN 1 ELSE 0 END) AS n_pa,
    SUM(CASE WHEN s.type = 'X' THEN 1 ELSE 0 END) AS n_bip,
    AVG(p.pn21_p_swing) AS pn21_p_swing,
    AVG(p.pn21_p_whiff) AS pn21_p_whiff,
    AVG(p.pn21_p_k) AS pn21_p_k,
    AVG(p.pn21_p_in_play) AS pn21_p_in_play,
    AVG(p.pn21_p_bip_hr) AS pn21_p_bip_hr,
    AVG(p.pn21_p_bip_xbh) AS pn21_p_bip_xbh,
    AVG(p.pn21_p_bip_1b) AS pn21_p_bip_1b,
    AVG(p.pn21_ewoba_bip) AS pn21_ewoba_bip,
    AVG(CASE WHEN s.type = 'X' THEN p.pn21_ewoba_bip ELSE NULL END) AS pn21_ewoba_on_bip,
    AVG(p.pn21_next_entropy) AS pn21_next_entropy,
    SUM(CASE WHEN s.events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS obs_so,
    SUM(CASE WHEN s.events = 'home_run' THEN 1 ELSE 0 END) AS obs_hr,
    SUM(CASE WHEN s.type = 'X' AND TRY_CAST(s.woba_denom AS DOUBLE) > 0 THEN TRY_CAST(s.woba_value AS DOUBLE) ELSE 0 END) AS obs_bip_woba_num,
    SUM(CASE WHEN s.type = 'X' AND TRY_CAST(s.woba_denom AS DOUBLE) > 0 THEN TRY_CAST(s.woba_denom AS DOUBLE) ELSE 0 END) AS obs_bip_woba_den
  FROM v_statcast_pitchnet_v21 p
  INNER JOIN v_statcast s
    ON p.game_year = s.game_year
   AND p.game_pk = s.game_pk
   AND p.at_bat_number = s.at_bat_number
   AND p.pitch_number = s.pitch_number
  WHERE p.game_type = 'R'
  GROUP BY p.game_year, s.batter
  ORDER BY p.game_year, s.batter
")

# Within-season EB shrinkage & Plus-index standardization (zero cross-season leakage)
make_pitcher_lb <- function(df) {
  df %>%
    group_by(game_year) %>%
    mutate(
      lg_ewoba = weighted.mean(pn21_ewoba_bip, n_pitches, na.rm = TRUE),
      lg_hr_bip = weighted.mean(pn21_p_bip_hr, n_pitches, na.rm = TRUE),
      lg_k = weighted.mean(pn21_p_k, n_pitches, na.rm = TRUE),
      lg_ent = weighted.mean(pn21_next_entropy, n_pitches, na.rm = TRUE),
      eb_ewoba_bip = (n_pitches * pn21_ewoba_bip + 400 * lg_ewoba) / (n_pitches + 400),
      eb_p_bip_hr = (n_pitches * pn21_p_bip_hr + 400 * lg_hr_bip) / (n_pitches + 400),
      eb_p_k = (n_pitches * pn21_p_k + 400 * lg_k) / (n_pitches + 400),
      eb_entropy = (n_pitches * pn21_next_entropy + 400 * lg_ent) / (n_pitches + 400),
      sd_ewoba = stats::sd(eb_ewoba_bip[n_pitches >= 300], na.rm = TRUE),
      sd_hr = stats::sd(eb_p_bip_hr[n_pitches >= 300], na.rm = TRUE),
      sd_k = stats::sd(eb_p_k[n_pitches >= 300], na.rm = TRUE),
      sd_ent = stats::sd(eb_entropy[n_pitches >= 300], na.rm = TRUE),
      # Higher Plus = better for pitcher (lower allowed ewoba/HR, higher K/entropy)
      pn21_contact_plus = 100 - 10 * (eb_ewoba_bip - lg_ewoba) / pmax(sd_ewoba, 1e-6),
      pn21_hr_suppress_plus = 100 - 10 * (eb_p_bip_hr - lg_hr_bip) / pmax(sd_hr, 1e-6),
      pn21_k_plus = 100 + 10 * (eb_p_k - lg_k) / pmax(sd_k, 1e-6),
      pn21_deception_plus = 100 + 10 * (eb_entropy - lg_ent) / pmax(sd_ent, 1e-6),
      obs_k_rate = ifelse(n_pa > 0, obs_so / n_pa, NA_real_),
      obs_hr_rate = ifelse(n_pa > 0, obs_hr / n_pa, NA_real_),
      obs_woba_bip = ifelse(obs_bip_woba_den > 0, obs_bip_woba_num / obs_bip_woba_den, NA_real_)
    ) %>%
    ungroup() %>%
    select(-starts_with("lg_"), -starts_with("sd_"))
}

make_batter_lb <- function(df) {
  df %>%
    group_by(game_year) %>%
    mutate(
      lg_ewoba = weighted.mean(pn21_ewoba_bip, n_pitches, na.rm = TRUE),
      lg_hr_bip = weighted.mean(pn21_p_bip_hr, n_pitches, na.rm = TRUE),
      lg_k = weighted.mean(pn21_p_k, n_pitches, na.rm = TRUE),
      eb_ewoba_bip = (n_pitches * pn21_ewoba_bip + 400 * lg_ewoba) / (n_pitches + 400),
      eb_p_bip_hr = (n_pitches * pn21_p_bip_hr + 400 * lg_hr_bip) / (n_pitches + 400),
      eb_p_k = (n_pitches * pn21_p_k + 400 * lg_k) / (n_pitches + 400),
      sd_ewoba = stats::sd(eb_ewoba_bip[n_pitches >= 300], na.rm = TRUE),
      sd_hr = stats::sd(eb_p_bip_hr[n_pitches >= 300], na.rm = TRUE),
      sd_k = stats::sd(eb_p_k[n_pitches >= 300], na.rm = TRUE),
      # Higher Plus = better for batter (higher ewoba/HR, lower K)
      bat_pn21_contact_plus = 100 + 10 * (eb_ewoba_bip - lg_ewoba) / pmax(sd_ewoba, 1e-6),
      bat_pn21_power_plus = 100 + 10 * (eb_p_bip_hr - lg_hr_bip) / pmax(sd_hr, 1e-6),
      bat_pn21_k_avoid_plus = 100 - 10 * (eb_p_k - lg_k) / pmax(sd_k, 1e-6),
      obs_k_rate = ifelse(n_pa > 0, obs_so / n_pa, NA_real_),
      obs_hr_rate = ifelse(n_pa > 0, obs_hr / n_pa, NA_real_),
      obs_woba_bip = ifelse(obs_bip_woba_den > 0, obs_bip_woba_num / obs_bip_woba_den, NA_real_)
    ) %>%
    ungroup() %>%
    select(-starts_with("lg_"), -starts_with("sd_"))
}

pn21_pitcher_lb <- make_pitcher_lb(pn21_pitcher_raw)
pn21_batter_lb <- make_batter_lb(pn21_batter_raw)

write_parquet(pn21_pitcher_lb, file.path(gold_dir, "pitchnet_v21_pitcher_leaderboards_2020_2026.parquet"), compression = "zstd")
write_parquet(pn21_batter_lb, file.path(gold_dir, "pitchnet_v21_batter_leaderboards_2020_2026.parquet"), compression = "zstd")

cat(sprintf("Materialized Gold PitchNet v2.1 Leaderboards: %d pitcher-seasons, %d batter-seasons\n",
            nrow(pn21_pitcher_lb), nrow(pn21_batter_lb)))

# --- YoY Reliability & Strictly Causal Level 2 OOS Projection Lift (Train <=2024->2025, Test 2025->2026) ---
eval_l2_lift <- function(lb, id_col, entity_label, min_pa = 150L) {
  pairs <- lb %>%
    filter(n_pa >= min_pa) %>%
    inner_join(
      lb %>% filter(n_pa >= min_pa) %>%
        transmute(
          !!id_col := .data[[id_col]],
          game_year = game_year - 1L,
          next_pa = n_pa,
          next_k = obs_k_rate,
          next_hr = obs_hr_rate,
          next_woba_bip = obs_woba_bip,
          next_pn21_ewoba = eb_ewoba_bip,
          next_pn21_hr = eb_p_bip_hr,
          next_pn21_k = eb_p_k
        ),
      by = c(id_col, "game_year")
    )
  tr <- pairs %>% filter(game_year <= 2024L)
  te <- pairs %>% filter(game_year == 2025L)

  run_target <- function(target_col, raw_col, pn_cols, next_pn_col, label) {
    f_base <- stats::as.formula(paste(target_col, "~", raw_col))
    f_pn <- stats::as.formula(paste(target_col, "~", paste(c(raw_col, pn_cols), collapse = " + ")))
    m_base <- stats::lm(f_base, data = tr, weights = tr$next_pa)
    m_pn <- stats::lm(f_pn, data = tr, weights = tr$next_pa)
    p_base <- stats::predict(m_base, newdata = te)
    p_pn <- stats::predict(m_pn, newdata = te)
    y <- te[[target_col]]
    w <- te$next_pa
    rmse_base <- sqrt(weighted.mean((y - p_base)^2, w))
    rmse_pn <- sqrt(weighted.mean((y - p_pn)^2, w))
    r2_base <- 1 - sum(w * (y - p_base)^2) / sum(w * (y - weighted.mean(y, w))^2)
    r2_pn <- 1 - sum(w * (y - p_pn)^2) / sum(w * (y - weighted.mean(y, w))^2)
    tibble(
      entity = entity_label,
      target = label,
      n_train = nrow(tr),
      n_test_2026 = nrow(te),
      yoy_r_raw = stats::cor(pairs[[raw_col]], pairs[[target_col]], use = "complete.obs"),
      yoy_r_pn21 = stats::cor(pairs[[pn_cols[1]]], pairs[[next_pn_col]], use = "complete.obs"),
      oos26_rmse_base = rmse_base,
      oos26_rmse_pn21 = rmse_pn,
      delta_rmse_pct = 100 * (rmse_pn - rmse_base) / rmse_base,
      oos26_r2_base = r2_base,
      oos26_r2_pn21 = r2_pn,
      delta_r2 = r2_pn - r2_base
    )
  }

  bind_rows(
    run_target("next_hr", "obs_hr_rate", c("eb_p_bip_hr", "eb_ewoba_bip"), "next_pn21_hr", "HR_rate"),
    run_target("next_woba_bip", "obs_woba_bip", c("eb_ewoba_bip", "eb_p_bip_hr"), "next_pn21_ewoba", "wOBA_on_BIP"),
    run_target("next_k", "obs_k_rate", c("eb_p_k", "eb_ewoba_bip"), "next_pn21_k", "K_rate")
  )
}

l2_lift <- bind_rows(
  eval_l2_lift(pn21_pitcher_lb, "pitcher_id", "Pitcher", min_pa = 150L),
  eval_l2_lift(pn21_batter_lb, "batter_id", "Batter", min_pa = 150L)
)
# Add pitcher sequencing entropy YoY r
p_ent_pairs <- pn21_pitcher_lb %>%
  filter(n_pa >= 150L) %>%
  inner_join(
    pn21_pitcher_lb %>% filter(n_pa >= 150L) %>%
      transmute(pitcher_id, game_year = game_year - 1L, next_ent = eb_entropy),
    by = c("pitcher_id", "game_year")
  )
cat(sprintf("Pitcher Sequencing Entropy YoY r = %.4f (n=%d pairs)\n",
            stats::cor(p_ent_pairs$eb_entropy, p_ent_pairs$next_ent), nrow(p_ent_pairs)))

print(as.data.frame(l2_lift))
write_parquet(l2_lift, file.path(out_dir, "exp069_level2_oos_lift.parquet"), compression = "zstd")

# ==============================================================================
# PART B: Orthogonal Statcast OAA Defense + PitchNet v2.1 in C99 GameSimulator v2
# ==============================================================================
cat("\n--- PART B: Orthogonal Statcast OAA Defense + PitchNet v2.1 in C99 GameSimulator v2 ---\n")

# Strictly pre-2026 (2023-2025) Team Statcast OAA & DRS from v_fangraphs_fielder
fg_def <- DBI::dbGetQuery(con, "
  SELECT
    Season,
    team_name_abb,
    SUM(COALESCE(OAA, 0)) AS team_oaa,
    SUM(COALESCE(DRS, 0)) AS team_drs,
    SUM(COALESCE(Inn, 0)) AS team_inn
  FROM v_fangraphs_fielder
  WHERE Season BETWEEN 2023 AND 2025
    AND team_name_abb IS NOT NULL
    AND team_name_abb NOT LIKE '%Tms%'
    AND team_name_abb <> '- - -'
  GROUP BY Season, team_name_abb
")
fg_def$sc_team <- map_fg_to_statcast(fg_def$team_name_abb)
fg_def$yr_w <- dplyr::case_when(fg_def$Season == 2025L ~ 3.0, fg_def$Season == 2024L ~ 2.0, TRUE ~ 1.0)

team_oaa_pre <- fg_def %>%
  group_by(sc_team) %>%
  summarise(
    w_oaa = sum(yr_w * team_oaa) / sum(yr_w),
    w_drs = sum(yr_w * team_drs) / sum(yr_w),
    w_inn = sum(yr_w * team_inn) / sum(yr_w),
    .groups = "drop"
  ) %>%
  mutate(
    # EB shrink OAA toward 0 (55% weight to 3-yr weighted mean, 45% to 0 for year-to-year regression)
    eb_oaa = 0.55 * w_oaa,
    # 1 OAA ~ 1 BIP hit turned into an out out of ~4,200 team BIPs -> ~0.08% relative BABIP shift
    # Clamp strictly to [0.96, 1.04]
    oaa_def_factor = pmin(pmax(1.0 - 0.0008 * eb_oaa, 0.96), 1.04)
  )

cat(sprintf("Mapped %d/30 MLB teams for pre-2026 Orthogonal Statcast OAA Defense (factor range: %.4f to %.4f)\n",
            nrow(team_oaa_pre), min(team_oaa_pre$oaa_def_factor), max(team_oaa_pre$oaa_def_factor)))

# Load 2023-2026 regular season PA data (exact same spine as EXP-068)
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
    COALESCE(post_bat_score, bat_score, 0) AS post_bat_score
  FROM v_statcast
  WHERE game_year BETWEEN 2023 AND 2026
    AND game_type = 'R'
    AND events IS NOT NULL AND events <> ''
    AND p_throws IN ('R', 'L') AND stand IN ('R', 'L')
  ORDER BY game_date, game_pk, at_bat_number
")

sched26 <- DBI::dbGetQuery(con, "
  SELECT CAST(game_pk AS BIGINT) AS game_pk,
         teams_home_score AS home_score, teams_away_score AS away_score
  FROM v_mlbmeta_schedule
  WHERE season = 2026 AND game_type = 'R'
    AND teams_home_score IS NOT NULL AND teams_away_score IS NOT NULL
  ORDER BY game_pk
")
sched26 <- sched26[!duplicated(sched26$game_pk, fromLast = TRUE), ]

pa$is_so <- as.integer(pa$events %in% c("strikeout", "strikeout_double_play"))
pa$is_bb <- as.integer(pa$events %in% c("walk", "hit_by_pitch", "intent_walk"))
pa$is_hr <- as.integer(pa$events == "home_run")
pa$is_1b <- as.integer(pa$events == "single")
pa$is_2b <- as.integer(pa$events == "double")
pa$is_3b <- as.integer(pa$events == "triple")
pa$is_bip <- as.integer(!(pa$is_so == 1L | pa$is_bb == 1L | pa$is_hr == 1L))
pa$is_hit_bip <- as.integer(pa$is_1b == 1L | pa$is_2b == 1L | pa$is_3b == 1L)
pa$pitch_team <- ifelse(pa$inning_topbot == "Top", pa$home_team, pa$away_team)

sp_key <- pa %>% filter(inning == 1L) %>% group_by(game_pk, inning_topbot) %>%
  summarise(sp_id = first(pitcher), .groups = "drop")
pa <- pa %>% left_join(sp_key, by = c("game_pk", "inning_topbot")) %>%
  mutate(is_sp_pa = as.integer(!is.na(sp_id) & pitcher == sp_id))

pa_pre <- pa[pa$game_year <= 2025L, ]
pa_pre$yr_w <- dplyr::case_when(pa_pre$game_year == 2025L ~ 3.0, pa_pre$game_year == 2024L ~ 2.0, TRUE ~ 1.0)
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

# Priors: PitchNet v1 (for D0 baseline) & PitchNet v2.1 (strictly 2025, for D1/D3)
pn1_p25 <- read_parquet(file.path(gold_dir, "pitchnet_plus_pitcher_leaderboards_2020_2026.parquet")) %>%
  filter(game_year == 2025L) %>% transmute(pitcher = as.character(pitcher_id), pn_p_n = n_pitches, pn_k_plus = pn_k_plus)
pn1_b25 <- read_parquet(file.path(gold_dir, "pitchnet_plus_batter_leaderboards_2020_2026.parquet")) %>%
  filter(game_year == 2025L) %>% transmute(batter = as.character(batter), pn_b_pa = n_pa, bat_pn_whiff_avoid_plus = bat_pn_whiff_avoid_plus)

pn21_p25 <- pn21_pitcher_lb %>%
  filter(game_year == 2025L) %>%
  transmute(pitcher = pitcher_id, pn21_p_n = n_pitches,
            pn21_contact_plus, pn21_hr_suppress_plus, pn21_k_plus)
pn21_b25 <- pn21_batter_lb %>%
  filter(game_year == 2025L) %>%
  transmute(batter = batter_id, pn21_b_n = n_pitches,
            bat_pn21_contact_plus, bat_pn21_power_plus, bat_pn21_k_avoid_plus)

se25_p <- read_parquet(file.path(out_dir, "exp065_lme4_posterior_se.parquet")) %>%
  filter(season == 2025L, outcome == "whiff_given_swing", entity_type == "pitcher") %>%
  transmute(pitcher = as.character(entity_id), emp_sd_k = pmin(pmax(post_se * 0.70, 0.008), 0.045))
med_sd_k <- stats::median(se25_p$emp_sd_k, na.rm = TRUE)
bf25 <- read_parquet(file.path(out_dir, "ballpark_factors_2002_2025.parquet")) %>%
  filter(season == 2025L) %>% transmute(retro_tm = team_id, pf_hr = pf_hr / 100, pf_so = pf_so / 100, pf_babip = pf_babip / 100)

p_starts_pre <- pa_pre %>% filter(is_sp_pa == 1L) %>% group_by(pitcher, game_pk) %>%
  summarise(bf = n(), yr_w = first(yr_w), .groups = "drop") %>% group_by(pitcher) %>%
  summarise(w_gs = sum(yr_w), mean_bf_raw = sum(yr_w * bf) / sum(yr_w),
            sd_bf_raw = if (n() >= 4L) stats::sd(bf) else 4.2, .groups = "drop")

p_pre <- pa_pre %>% group_by(pitcher) %>%
  summarise(w_bf = sum(yr_w), w_so = sum(yr_w * is_so), w_bb = sum(yr_w * is_bb),
            w_hr = sum(yr_w * is_hr), w_bip = sum(yr_w * is_bip), w_hbip = sum(yr_w * is_hit_bip), .groups = "drop") %>%
  left_join(p_starts_pre, by = "pitcher") %>%
  left_join(pn1_p25, by = "pitcher") %>%
  left_join(pn21_p25, by = "pitcher") %>%
  left_join(se25_p, by = "pitcher") %>%
  mutate(
    k_base = (w_so + 120 * lg_rates["SO"]) / (w_bf + 120),
    bb_base = (w_bb + 150 * lg_rates["BB"]) / (w_bf + 150),
    hr_base = (w_hr + 250 * lg_rates["HR"]) / (w_bf + 250),
    babip_base = (w_hbip + 300 * lg_babip) / (w_bip + 300),
    pn_w = coalesce(pn_p_n / (pn_p_n + 400), 0),
    k_pn1 = pmin(pmax(k_base + 0.0010 * pn_w * (coalesce(pn_k_plus, 100) - 100), 0.08), 0.45),
    pn21_w = coalesce(pn21_p_n / (pn21_p_n + 500), 0),
    # PitchNet v2.1 contact-quality + HR suppression + K priors (small, disciplined EB tilts)
    k_pn21 = pmin(pmax(k_pn1 + 0.0004 * pn21_w * (coalesce(pn21_k_plus, 100) - 100), 0.08), 0.45),
    hr_pn21 = pmin(pmax(hr_base * (1.0 - 0.006 * pn21_w * (coalesce(pn21_hr_suppress_plus, 100) - 100)), 0.005), 0.10),
    babip_pn21 = pmin(pmax(babip_base * (1.0 - 0.0025 * pn21_w * (coalesce(pn21_contact_plus, 100) - 100)), 0.22), 0.38),
    mean_bf = (coalesce(w_gs, 0) * coalesce(mean_bf_raw, 22.5) + 5 * 22.5) / (coalesce(w_gs, 0) + 5),
    hook_sd = pmin(pmax(coalesce(sd_bf_raw, 4.2), 2.5), 6.5),
    sd_k_rate = coalesce(emp_sd_k, med_sd_k)
  )

b_pre <- pa_pre %>% group_by(batter) %>%
  summarise(w_pa = sum(yr_w), w_so = sum(yr_w * is_so), w_bb = sum(yr_w * is_bb),
            w_hr = sum(yr_w * is_hr), w_1b = sum(yr_w * is_1b), w_2b = sum(yr_w * is_2b), w_3b = sum(yr_w * is_3b), .groups = "drop") %>%
  left_join(pn1_b25, by = "batter") %>%
  left_join(pn21_b25, by = "batter") %>%
  mutate(
    k_base = (w_so + 120 * lg_rates["SO"]) / (w_pa + 120),
    bb_base = (w_bb + 150 * lg_rates["BB"]) / (w_pa + 150),
    hr_base = (w_hr + 220 * lg_rates["HR"]) / (w_pa + 220),
    r1b_base = (w_1b + 200 * lg_rates["1B"]) / (w_pa + 200),
    r2b_base = (w_2b + 220 * lg_rates["2B"]) / (w_pa + 220),
    r3b_base = (w_3b + 300 * lg_rates["3B"]) / (w_pa + 300),
    pn_bw = coalesce(pn_b_pa / (pn_b_pa + 150), 0),
    k_pn1 = pmin(pmax(k_base - 0.0008 * pn_bw * (coalesce(bat_pn_whiff_avoid_plus, 100) - 100), 0.06), 0.45),
    pn21_bw = coalesce(pn21_b_n / (pn21_b_n + 500), 0),
    k_pn21 = pmin(pmax(k_pn1 - 0.0003 * pn21_bw * (coalesce(bat_pn21_k_avoid_plus, 100) - 100), 0.06), 0.45),
    hr_pn21 = pmin(pmax(hr_base * (1.0 + 0.008 * pn21_bw * (coalesce(bat_pn21_power_plus, 100) - 100)), 0.002), 0.14),
    r2b_pn21 = pmin(pmax(r2b_base * (1.0 + 0.004 * pn21_bw * (coalesce(bat_pn21_contact_plus, 100) - 100)), 0.01), 0.12)
  )

team_bp_pre <- pa_pre %>% filter(is_sp_pa == 0L) %>% group_by(pitch_team) %>%
  summarise(w_bf = sum(yr_w), k = (sum(yr_w * is_so) + 400 * lg_rates["SO"]) / (w_bf + 400),
            bb = (sum(yr_w * is_bb) + 400 * lg_rates["BB"]) / (w_bf + 400),
            hr = (sum(yr_w * is_hr) + 400 * lg_rates["HR"]) / (w_bf + 400),
            babip = (sum(yr_w * is_hit_bip) + 500 * lg_babip) / (sum(yr_w * is_bip) + 500), .groups = "drop")

pa26 <- pa[pa$game_year == 2026L, ]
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

p26_cum <- make_causal_cum(pa26, "pitcher")
b26_cum <- make_causal_cum(pa26, "batter")
bp26_cum <- make_causal_cum(pa26[pa26$is_sp_pa == 0L, ], "pitch_team")

sp26_bf_cum <- pa26 %>% filter(is_sp_pa == 1L) %>% group_by(pitcher, game_date, game_pk) %>%
  summarise(bf = n(), .groups = "drop") %>% group_by(pitcher, game_date) %>%
  summarise(d_gs = n(), d_bf = sum(bf), .groups = "drop") %>% arrange(pitcher, game_date) %>%
  group_by(pitcher) %>% mutate(c_gs = lag(cumsum(d_gs), default = 0L), c_sp_bf = lag(cumsum(d_bf), default = 0L)) %>%
  ungroup() %>% select(pitcher, game_date, c_gs, c_sp_bf)

sp_actual <- pa26 %>% filter(is_sp_pa == 1L) %>% group_by(game_pk, inning_topbot) %>%
  summarise(sp_id = first(pitcher), sp_hand = first(p_throws), sp_k = sum(is_so), .groups = "drop")
f5_scores <- pa26 %>% filter(inning <= 5L) %>% group_by(game_pk, inning_topbot) %>%
  summarise(runs_f5 = max(post_bat_score, na.rm = TRUE), .groups = "drop") %>%
  pivot_wider(names_from = inning_topbot, values_from = runs_f5, values_fill = 0L) %>%
  rename(away_f5 = Top, home_f5 = Bot)

games26 <- pa26 %>% group_by(game_pk) %>%
  summarise(game_date = first(game_date), home_team = first(home_team), away_team = first(away_team), .groups = "drop") %>%
  inner_join(sched26, by = "game_pk") %>%
  inner_join(sp_actual %>% filter(inning_topbot == "Top") %>% select(game_pk, home_sp = sp_id, home_sp_hand = sp_hand, home_sp_k = sp_k), by = "game_pk") %>%
  inner_join(sp_actual %>% filter(inning_topbot == "Bot") %>% select(game_pk, away_sp = sp_id, away_sp_hand = sp_hand, away_sp_k = sp_k), by = "game_pk") %>%
  left_join(f5_scores, by = "game_pk") %>% filter(home_score != away_score) %>% arrange(game_date, game_pk)

lineups26 <- pa26 %>% group_by(game_pk, inning_topbot, batter) %>%
  summarise(first_ab = min(at_bat_number), b_hand = first(stand), .groups = "drop") %>%
  arrange(game_pk, inning_topbot, first_ab) %>% group_by(game_pk, inning_topbot) %>%
  mutate(slot = row_number()) %>% filter(slot <= 9L) %>% ungroup()

valid_gpk <- lineups26 %>% group_by(game_pk, inning_topbot) %>% summarise(n_b = n(), .groups = "drop") %>%
  group_by(game_pk) %>% summarise(ok = n() == 2L && all(n_b == 9L), .groups = "drop") %>% filter(ok) %>% pull(game_pk)
games26 <- games26 %>% filter(game_pk %in% valid_gpk) %>% arrange(game_date, game_pk)

p_pre_idx <- make_hash_idx(p_pre$pitcher)
b_pre_idx <- make_hash_idx(b_pre$batter)
bp_idx <- make_hash_idx(team_bp_pre$pitch_team)
oaa_idx <- make_hash_idx(team_oaa_pre$sc_team)
bf_idx <- make_hash_idx(bf25$retro_tm)
p26_map <- make_hash_idx(paste(p26_cum$pitcher, p26_cum$game_date, sep = "|"))
b26_map <- make_hash_idx(paste(b26_cum$batter, b26_cum$game_date, sep = "|"))
bp26_map <- make_hash_idx(paste(bp26_cum$pitch_team, bp26_cum$game_date, sep = "|"))
spbf_map <- make_hash_idx(paste(sp26_bf_cum$pitcher, sp26_bf_cum$game_date, sep = "|"))

lu_sub <- lineups26 %>% filter(game_pk %in% games26$game_pk)
lu_away_list <- split(lu_sub[lu_sub$inning_topbot == "Top", ], lu_sub$game_pk[lu_sub$inning_topbot == "Top"])
lu_home_list <- split(lu_sub[lu_sub$inning_topbot == "Bot", ], lu_sub$game_pk[lu_sub$inning_topbot == "Bot"])

build_slate <- function(use_pn21 = FALSE, use_oaa = FALSE) {
  lapply(seq_len(nrow(games26)), function(idx) {
    g <- games26[idx, ]
    gpk_c <- as.character(g$game_pk)
    gdate <- g$game_date

    mk_sp <- function(pid, hand_obs) {
      i <- hash_get(p_pre_idx, pid)
      if (is.na(i)) {
        k0 <- lg_rates["SO"]; bb0 <- lg_rates["BB"]; hr0 <- lg_rates["HR"]
        babip0 <- lg_babip; mbf0 <- 22.5; hsd0 <- 4.2; sdk0 <- med_sd_k
      } else {
        k0 <- if (use_pn21) p_pre$k_pn21[i] else p_pre$k_pn1[i]
        bb0 <- p_pre$bb_base[i]
        hr0 <- if (use_pn21) p_pre$hr_pn21[i] else p_pre$hr_base[i]
        babip0 <- if (use_pn21) p_pre$babip_pn21[i] else p_pre$babip_base[i]
        mbf0 <- p_pre$mean_bf[i]; hsd0 <- p_pre$hook_sd[i]; sdk0 <- p_pre$sd_k_rate[i]
      }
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
      j <- hash_get(bp26_map, paste(tm, gdate, sep = "|"))
      if (!is.na(j) && bp26_cum$c_pa[j] > 0L) {
        n_c <- bp26_cum$c_pa[j]
        k0 <- (bp26_cum$c_so[j] + 350 * k0) / (n_c + 350)
        bb0 <- (bp26_cum$c_bb[j] + 350 * bb0) / (n_c + 350)
        hr0 <- (bp26_cum$c_hr[j] + 400 * hr0) / (n_c + 400)
        babip0 <- (bp26_cum$c_hbip[j] + 400 * babip0) / (bp26_cum$c_bip[j] + 400)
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
          k0 <- if (use_pn21) b_pre$k_pn21[i] else b_pre$k_pn1[i]
          bb0 <- b_pre$bb_base[i]
          hr0 <- if (use_pn21) b_pre$hr_pn21[i] else b_pre$hr_base[i]
          r1 <- b_pre$r1b_base[i]
          r2 <- if (use_pn21) b_pre$r2b_pn21[i] else b_pre$r2b_base[i]
          r3 <- b_pre$r3b_base[i]
        }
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
        BatterProfile(name = bid, hand = hnd, k_rate = pmin(pmax(k0, 0.04), 0.50),
                      bb_rate = pmin(pmax(bb0, 0.015), 0.28), hr_rate = pmin(pmax(hr0, 0.002), 0.14),
                      single_rate = pmin(pmax(r1, 0.05), 0.30), double_rate = pmin(pmax(r2, 0.01), 0.12),
                      triple_rate = pmin(pmax(r3, 0.0005), 0.03))
      })
      LineupSpec(team = tm, batters = batters)
    }

    rtm <- map_statcast_to_retro(g$home_team)
    bi <- hash_get(bf_idx, rtm)
    pf_hr <- if (is.na(bi)) 1.0 else pmin(pmax(bf25$pf_hr[bi], 0.75), 1.30)
    pf_so <- if (is.na(bi)) 1.0 else pmin(pmax(bf25$pf_so[bi], 0.85), 1.15)
    pf_hit <- if (is.na(bi)) 1.0 else pmin(pmax(bf25$pf_babip[bi], 0.85), 1.18)

    hi_oaa <- hash_get(oaa_idx, g$home_team)
    ai_oaa <- hash_get(oaa_idx, g$away_team)
    hdef <- if (use_oaa && !is.na(hi_oaa)) team_oaa_pre$oaa_def_factor[hi_oaa] else 1.0
    adef <- if (use_oaa && !is.na(ai_oaa)) team_oaa_pre$oaa_def_factor[ai_oaa] else 1.0

    list(
      game_id = gpk_c,
      away_lineup = mk_lu(lu_away_list[[gpk_c]], g$away_team),
      home_lineup = mk_lu(lu_home_list[[gpk_c]], g$home_team),
      away_sp = mk_sp(g$away_sp, g$away_sp_hand),
      home_sp = mk_sp(g$home_sp, g$home_sp_hand),
      away_bp = mk_bp(g$away_team),
      home_bp = mk_bp(g$home_team),
      config = SimConfig(
        n_sims = 4000L, seed = 2026069L + idx,
        park_hr_factor = pf_hr, park_k_factor = pf_so, park_hit_factor = pf_hit,
        home_def_factor = hdef, away_def_factor = adef,
        tto_fatigue = TRUE, propagate_uncertainty = TRUE,
        league_rates = lg_rates
      )
    )
  })
}

cl <- parallel::makePSOCKcluster(n_cores)
on.exit(parallel::stopCluster(cl), add = TRUE)
parallel::clusterEvalQ(cl, { library(mlbr); NULL })

run_arm <- function(arm_name, slate) {
  ta <- proc.time()
  chunks <- split(slate, cut(seq_along(slate), breaks = n_cores, labels = FALSE))
  res_list <- parallel::parLapply(cl, chunks, mlbr::mlbr_simulate_slate,
                                  total_line = 8.5, k_threshold = 6L)
  el <- (proc.time() - ta)[["elapsed"]]
  df <- bind_rows(res_list)
  cat(sprintf("  [%s] %d games x 4,000 sims in %.1fs (%.0f games/sec)\n",
              arm_name, nrow(df), el, nrow(df) * 4000 / el))
  df$arm <- arm_name
  df$elapsed_sec <- el
  df
}

cat("Building 2 base slates (PN1 & PN21) + cloning OAA configs for 4 C99 arms...\n")
s_d0 <- build_slate(use_pn21 = FALSE, use_oaa = FALSE)
s_d1 <- build_slate(use_pn21 = TRUE,  use_oaa = FALSE)

apply_oaa_cfg <- function(slate_in) {
  lapply(seq_along(slate_in), function(idx) {
    sp <- slate_in[[idx]]
    g <- games26[idx, ]
    hi_oaa <- hash_get(oaa_idx, g$home_team)
    ai_oaa <- hash_get(oaa_idx, g$away_team)
    hdef <- if (!is.na(hi_oaa)) team_oaa_pre$oaa_def_factor[hi_oaa] else 1.0
    adef <- if (!is.na(ai_oaa)) team_oaa_pre$oaa_def_factor[ai_oaa] else 1.0
    sp$config <- SimConfig(
      n_sims = sp$config@n_sims, seed = sp$config@seed,
      park_hr_factor = sp$config@park_hr_factor,
      park_k_factor = sp$config@park_k_factor,
      park_hit_factor = sp$config@park_hit_factor,
      home_def_factor = hdef, away_def_factor = adef,
      tto_fatigue = TRUE, propagate_uncertainty = TRUE,
      league_rates = lg_rates
    )
    sp
  })
}
s_d2 <- apply_oaa_cfg(s_d0)
s_d3 <- apply_oaa_cfg(s_d1)

r_d0 <- run_arm("D0_C2_Baseline", s_d0)
r_d1 <- run_arm("D1_PN21_Priors", s_d1)
r_d2 <- run_arm("D2_Orthogonal_OAA", s_d2)
r_d3 <- run_arm("D3_Unified_PN21_OAA", s_d3)

write_parquet(bind_rows(r_d0, r_d1, r_d2, r_d3),
              file.path(out_dir, "exp069_arm_preds_2026.parquet"), compression = "zstd")

# Evaluate all 4 arms
eval_arm <- function(pred_df, base_pred_df) {
  m <- games26 %>%
    mutate(game_id = as.character(game_pk)) %>%
    inner_join(pred_df, by = "game_id") %>%
    mutate(
      y_home = as.integer(home_score > away_score),
      y_tot = home_score + away_score,
      y_f5_dec = ifelse(home_f5 != away_f5, as.integer(home_f5 > away_f5), NA_integer_)
    )
  mb <- games26 %>%
    mutate(game_id = as.character(game_pk)) %>%
    inner_join(base_pred_df, by = "game_id")

  # HFA-calibrated probability (causal 2023-2025 HFA shift = +0.138 logit)
  p_raw <- pmin(pmax(m$p_home_win, 1e-4), 1 - 1e-4)
  p_hfa <- stats::plogis(stats::qlogis(p_raw) + 0.138)
  p_raw_b <- pmin(pmax(mb$p_home_win, 1e-4), 1 - 1e-4)
  p_hfa_b <- stats::plogis(stats::qlogis(p_raw_b) + 0.138)

  ll_raw <- mlbr_logloss(m$y_home, p_raw)
  ll_hfa <- mlbr_logloss(m$y_home, p_hfa)
  boot <- date_cluster_boot_diff(row_bin_ll(m$y_home, p_hfa_b), row_bin_ll(m$y_home, p_hfa), m$game_date)

  cal_mod <- stats::glm(m$y_home ~ stats::qlogis(p_hfa), family = stats::binomial())
  cal_slope <- unname(stats::coef(cal_mod)[2])

  # F5 ML (decided games only; p_away_f5 = 1 - p_home_f5 - p_tie_f5)
  f5_idx <- !is.na(m$y_f5_dec)
  p_away_f5 <- pmax(1.0 - m$p_home_f5 - m$p_tie_f5, 0.0)
  p_f5_cond <- pmin(pmax(m$p_home_f5[f5_idx] / pmax(m$p_home_f5[f5_idx] + p_away_f5[f5_idx], 1e-6), 1e-4), 1 - 1e-4)
  f5_ll <- mlbr_logloss(m$y_f5_dec[f5_idx], p_f5_cond)

  # Starter K metrics (4,858 starts)
  sp_k_obs <- c(m$home_sp_k, m$away_sp_k)
  sp_k_hat <- c(m$mean_home_sp_k, m$mean_away_sp_k)
  sp_k_o55 <- pmin(pmax(c(m$p_home_k_ge, m$p_away_k_ge), 1e-4), 1 - 1e-4)

  tibble(
    arm = pred_df$arm[1],
    n_games = nrow(m),
    ml_ll_raw = ll_raw,
    ml_ll_hfa = ll_hfa,
    delta_bps_vs_d0 = 10000 * boot$point,
    boot_ci_lo_bps = 10000 * boot$ci_lo,
    boot_ci_hi_bps = 10000 * boot$ci_hi,
    p_lt_0 = boot$p_lt_0,
    ml_auc = mlbr_auc(m$y_home, p_hfa),
    cal_slope = cal_slope,
    f5_ml_ll = f5_ll,
    tot_rmse = mlbr_rmse(m$y_tot, m$mean_total),
    sp_k_rmse = mlbr_rmse(sp_k_obs, sp_k_hat),
    sp_k_o55_auc = mlbr_auc(as.integer(sp_k_obs >= 6L), sp_k_o55),
    sp_k_o55_ll = mlbr_logloss(as.integer(sp_k_obs >= 6L), sp_k_o55),
    elapsed_sec = pred_df$elapsed_sec[1]
  )
}

bench_df <- bind_rows(
  eval_arm(r_d0, r_d0),
  eval_arm(r_d1, r_d0),
  eval_arm(r_d2, r_d0),
  eval_arm(r_d3, r_d0)
)
cat("\n=== EXP-069 C99 GameSimulator v2 Ablation (Locked 2026, n=2,429 games, 4,000 sims/game) ===\n")
print(as.data.frame(bench_df))
write_parquet(bench_df, file.path(out_dir, "exp069_c_gamesim_v2_pn21_oaa.parquet"), compression = "zstd")

# ==============================================================================
# PART C: Bottom-Up C99 Monte Carlo (D2) + Top-Down Macro Elo/Pythag Hybrid Stack
# ==============================================================================
cat("\n--- PART C: Bottom-Up C99 MC (D2) + Top-Down Macro Elo/Pythag Hybrid Stack (Locked 2026) ---\n")

# Strictly causal Elo + Run-Diff/Pythag from v_mlbmeta_schedule (2023-2026, pre-game only!)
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
  WHERE CAST(season AS INTEGER) BETWEEN 2023 AND 2026
    AND game_type = 'R'
    AND teams_home_score IS NOT NULL AND teams_away_score IS NOT NULL
    AND teams_home_score <> teams_away_score
  ORDER BY official_date, game_pk
")
sched_all <- sched_all[!duplicated(sched_all$game_pk, fromLast = TRUE), ]
sched_all$home_win <- as.integer(sched_all$home_score > sched_all$away_score)

# Compute strictly pre-game Elo (K=4.5 * log(MOV+1), 33% offseason regression to 1500) & EB Run-Diff per game
elo_map <- new.env(hash = TRUE, parent = emptyenv())
rs_map <- new.env(hash = TRUE, parent = emptyenv())
ra_map <- new.env(hash = TRUE, parent = emptyenv())
g_map <- new.env(hash = TRUE, parent = emptyenv())
n_s <- nrow(sched_all)
elo_diff_v <- numeric(n_s)
rd_diff_v <- numeric(n_s)
prev_yr <- NA_integer_

for (k in seq_len(n_s)) {
  yr <- sched_all$game_year[k]
  if (!is.na(prev_yr) && yr != prev_yr) {
    # Offseason mean reversion: 33% toward 1500 for Elo, reset season RS/RA
    for (nm in ls(elo_map)) assign(nm, 1500 + 0.67 * (get(nm, envir = elo_map) - 1500), envir = elo_map)
    rm(list = ls(rs_map), envir = rs_map)
    rm(list = ls(ra_map), envir = ra_map)
    rm(list = ls(g_map), envir = g_map)
  }
  prev_yr <- yr
  ht <- as.character(sched_all$home_tid[k])
  at <- as.character(sched_all$away_tid[k])
  eh <- get0(ht, envir = elo_map, ifnotfound = 1500.0)
  ea <- get0(at, envir = elo_map, ifnotfound = 1500.0)
  elo_diff_v[k] <- eh - ea

  gh <- get0(ht, envir = g_map, ifnotfound = 0.0)
  ga <- get0(at, envir = g_map, ifnotfound = 0.0)
  rsh <- get0(ht, envir = rs_map, ifnotfound = 0.0)
  rah <- get0(ht, envir = ra_map, ifnotfound = 0.0)
  rsa <- get0(at, envir = rs_map, ifnotfound = 0.0)
  raa <- get0(at, envir = ra_map, ifnotfound = 0.0)
  rd_h <- (rsh - rah) / (gh + 25.0)
  rd_a <- (rsa - raa) / (ga + 25.0)
  rd_diff_v[k] <- rd_h - rd_a

  # Post-game update (strictly after recording pre-game features)
  p_exp <- 1.0 / (1.0 + 10.0^(-(eh - ea + 24.0) / 400.0))
  mov_mult <- log(abs(sched_all$home_score[k] - sched_all$away_score[k]) + 1.0)
  delta <- 4.5 * mov_mult * (sched_all$home_win[k] - p_exp)
  assign(ht, eh + delta, envir = elo_map)
  assign(at, ea - delta, envir = elo_map)
  assign(ht, gh + 1.0, envir = g_map); assign(at, ga + 1.0, envir = g_map)
  assign(ht, rsh + sched_all$home_score[k], envir = rs_map)
  assign(ht, rah + sched_all$away_score[k], envir = ra_map)
  assign(at, rsa + sched_all$away_score[k], envir = rs_map)
  assign(at, raa + sched_all$home_score[k], envir = ra_map)
}
sched_all$elo_diff <- elo_diff_v
sched_all$rd_diff <- rd_diff_v

# Fit top-down macro logistic model strictly on 2023-2025 (zero 2026 leakage)
macro_tr <- sched_all[sched_all$game_year <= 2025L, ]
macro_fit <- stats::glm(home_win ~ elo_diff + rd_diff, data = macro_tr, family = stats::binomial())

sp_te <- sched_all %>%
  filter(game_year == 2026L) %>%
  mutate(game_id = as.character(game_pk)) %>%
  inner_join(r_d2 %>% select(game_id, p_home_win), by = "game_id") %>%
  arrange(game_date, game_pk)

sp_te$p_macro <- pmin(pmax(stats::predict(macro_fit, newdata = sp_te, type = "response"), 1e-4), 1 - 1e-4)
sp_te$p_mc <- pmin(pmax(stats::plogis(stats::qlogis(pmin(pmax(sp_te$p_home_win, 1e-4), 1 - 1e-4)) + 0.138), 1e-4), 1 - 1e-4)

# Fixed convex logit blends (zero in-sample tuning on 2026!)
ws <- c(0.0, 0.25, 0.40, 0.50, 0.65, 1.0)
stack_df <- bind_rows(lapply(ws, function(w_mc) {
  p_blend <- stats::plogis(w_mc * stats::qlogis(sp_te$p_mc) + (1 - w_mc) * stats::qlogis(sp_te$p_macro))
  boot_vs_mc <- date_cluster_boot_diff(row_bin_ll(sp_te$home_win, sp_te$p_mc),
                                       row_bin_ll(sp_te$home_win, p_blend), sp_te$game_date)
  boot_vs_macro <- date_cluster_boot_diff(row_bin_ll(sp_te$home_win, sp_te$p_macro),
                                          row_bin_ll(sp_te$home_win, p_blend), sp_te$game_date)
  tibble(
    w_mc = w_mc,
    model = sprintf("Blend(%.0f%% MC + %.0f%% MacroElo)", 100 * w_mc, 100 * (1 - w_mc)),
    n_games = nrow(sp_te),
    ml_ll = mlbr_logloss(sp_te$home_win, p_blend),
    ml_auc = mlbr_auc(sp_te$home_win, p_blend),
    ml_brier = mlbr_brier(sp_te$home_win, p_blend),
    delta_bps_vs_mc = 10000 * boot_vs_mc$point,
    p_lt_0_vs_mc = boot_vs_mc$p_lt_0,
    delta_bps_vs_macro = 10000 * boot_vs_macro$point,
    p_lt_0_vs_macro = boot_vs_macro$p_lt_0
  )
}))
cat("\n=== EXP-069 Part C: Bottom-Up C99 MC (D2) + Top-Down Macro Elo/RD Stack (Locked 2026) ===\n")
print(as.data.frame(stack_df))
write_parquet(stack_df, file.path(out_dir, "exp069_stack_2026.parquet"), compression = "zstd")

cat(sprintf("\nTotal EXP-069 runtime: %.1fs\n", (proc.time() - t0)[["elapsed"]]))
