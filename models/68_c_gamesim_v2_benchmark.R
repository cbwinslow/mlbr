#!/usr/bin/env Rscript
# 68_c_gamesim_v2_benchmark.R
# EXP-068 Part B: Native C GameSimulator v2 (n_sims=4000, TTO Fatigue & Causal
# Team Defensive BABIP) across all 2,429 locked 2026 regular-season MLB games.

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

cat(sprintf("=== EXP-068 Part B: C-Accelerated GameSimulator v2 Benchmark [cores=%d] ===\n", n_cores))

map_statcast_to_retro <- function(tm) {
  rec <- c(
    LAA = "ANA", CHC = "CHN", CWS = "CHA", LAD = "LAN", NYY = "NYA",
    NYM = "NYN", SD = "SDN", SF = "SFN", STL = "SLN", TB = "TBA",
    KC = "KCA", WSH = "WAS", ATH = "OAK", AZ = "ARI"
  )
  ifelse(tm %in% names(rec), unname(rec[tm]), tm)
}

make_hash_idx <- function(keys) {
  e <- new.env(hash = TRUE, parent = emptyenv(), size = max(length(keys), 16L))
  for (k in seq_along(keys)) assign(keys[k], k, envir = e)
  e
}
hash_get <- function(env, key) get0(key, envir = env, ifnotfound = NA_integer_)

date_cluster_boot_diff <- function(loss_a, loss_b, dates, B = 1000L, seed = 2026068L) {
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

# Strictly causal Team Defensive BABIP Factor (2023-2025 prior + d < game_date 2026 EB)
team_def_pre <- pa_pre %>%
  group_by(pitch_team) %>%
  summarise(
    w_bip = sum(yr_w * is_bip),
    w_hbip = sum(yr_w * is_hit_bip),
    def_babip_pre = (w_hbip + 1500 * lg_babip) / (w_bip + 1500),
    .groups = "drop"
  )

pn_p25 <- read_parquet(file.path(gold_dir, "pitchnet_plus_pitcher_leaderboards_2020_2026.parquet")) %>%
  filter(game_year == 2025L) %>% transmute(pitcher = as.character(pitcher_id), pn_p_n = n_pitches, pn_k_plus = pn_k_plus)
pn_b25 <- read_parquet(file.path(gold_dir, "pitchnet_plus_batter_leaderboards_2020_2026.parquet")) %>%
  filter(game_year == 2025L) %>% transmute(batter = as.character(batter), pn_b_pa = n_pa, bat_pn_whiff_avoid_plus = bat_pn_whiff_avoid_plus)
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
  left_join(p_starts_pre, by = "pitcher") %>% left_join(pn_p25, by = "pitcher") %>% left_join(se25_p, by = "pitcher") %>%
  mutate(
    k_base = (w_so + 120 * lg_rates["SO"]) / (w_bf + 120),
    bb_base = (w_bb + 150 * lg_rates["BB"]) / (w_bf + 150),
    hr_base = (w_hr + 250 * lg_rates["HR"]) / (w_bf + 250),
    babip_base = (w_hbip + 300 * lg_babip) / (w_bip + 300),
    pn_w = coalesce(pn_p_n / (pn_p_n + 400), 0),
    k_pn = pmin(pmax(k_base + 0.0010 * pn_w * (coalesce(pn_k_plus, 100) - 100), 0.08), 0.45),
    mean_bf = (coalesce(w_gs, 0) * coalesce(mean_bf_raw, 22.5) + 5 * 22.5) / (coalesce(w_gs, 0) + 5),
    hook_sd = pmin(pmax(coalesce(sd_bf_raw, 4.2), 2.5), 6.5),
    sd_k_rate = coalesce(emp_sd_k, med_sd_k)
  )

b_pre <- pa_pre %>% group_by(batter) %>%
  summarise(w_pa = sum(yr_w), w_so = sum(yr_w * is_so), w_bb = sum(yr_w * is_bb),
            w_hr = sum(yr_w * is_hr), w_1b = sum(yr_w * is_1b), w_2b = sum(yr_w * is_2b), w_3b = sum(yr_w * is_3b), .groups = "drop") %>%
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
def26_cum <- make_causal_cum(pa26, "pitch_team")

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
def_idx <- make_hash_idx(team_def_pre$pitch_team)
bf_idx <- make_hash_idx(bf25$retro_tm)
p26_map <- make_hash_idx(paste(p26_cum$pitcher, p26_cum$game_date, sep = "|"))
b26_map <- make_hash_idx(paste(b26_cum$batter, b26_cum$game_date, sep = "|"))
bp26_map <- make_hash_idx(paste(bp26_cum$pitch_team, bp26_cum$game_date, sep = "|"))
def26_map <- make_hash_idx(paste(def26_cum$pitch_team, def26_cum$game_date, sep = "|"))
spbf_map <- make_hash_idx(paste(sp26_bf_cum$pitcher, sp26_bf_cum$game_date, sep = "|"))

lu_sub <- lineups26 %>% filter(game_pk %in% games26$game_pk)
lu_away_list <- split(lu_sub[lu_sub$inning_topbot == "Top", ], lu_sub$game_pk[lu_sub$inning_topbot == "Top"])
lu_home_list <- split(lu_sub[lu_sub$inning_topbot == "Bot", ], lu_sub$game_pk[lu_sub$inning_topbot == "Bot"])

get_def_factor <- function(tm, gdate) {
  i <- hash_get(def_idx, tm)
  b0 <- if (is.na(i)) lg_babip else team_def_pre$def_babip_pre[i]
  j <- hash_get(def26_map, paste(tm, gdate, sep = "|"))
  if (!is.na(j) && def26_cum$c_bip[j] > 0L) {
    b0 <- (def26_cum$c_hbip[j] + 1200 * b0) / (def26_cum$c_bip[j] + 1200)
  }
  pmin(pmax(b0 / lg_babip, 0.92), 1.08)
}

# Build base A4 game specs ONCE (takes ~15s) and vary only SimConfig flags!
cat("Building 2,429 base A4 game specs...\n")
base_slate <- lapply(seq_len(nrow(games26)), function(idx) {
  g <- games26[idx, ]
  gpk_c <- as.character(g$game_pk)
  gdate <- g$game_date

  mk_sp <- function(pid, hand_obs) {
    i <- hash_get(p_pre_idx, pid)
    if (is.na(i)) {
      k0 <- lg_rates["SO"]; bb0 <- lg_rates["BB"]; hr0 <- lg_rates["HR"]
      babip0 <- lg_babip; mbf0 <- 22.5; hsd0 <- 4.2; sdk0 <- med_sd_k
    } else {
      k0 <- p_pre$k_pn[i]; bb0 <- p_pre$bb_base[i]; hr0 <- p_pre$hr_base[i]
      babip0 <- p_pre$babip_base[i]; mbf0 <- p_pre$mean_bf[i]; hsd0 <- p_pre$hook_sd[i]; sdk0 <- p_pre$sd_k_rate[i]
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
      k0 <- (bp26_cum$c_so[j] + 400 * k0) / (n_c + 400)
      bb0 <- (bp26_cum$c_bb[j] + 400 * bb0) / (n_c + 400)
      hr0 <- (bp26_cum$c_hr[j] + 500 * hr0) / (n_c + 500)
      babip0 <- (bp26_cum$c_hbip[j] + 500 * babip0) / (bp26_cum$c_bip[j] + 500)
    }
    PitcherProfile(name = paste0(tm, "_BP"), hand = "R", k_rate = pmin(pmax(k0, 0.08), 0.45),
                   bb_rate = pmin(pmax(bb0, 0.03), 0.20), hr_rate = pmin(pmax(hr0, 0.005), 0.08),
                   babip = pmin(pmax(babip0, 0.22), 0.38), mean_bf = 27, hook_sd = 0,
                   sd_k_rate = 0, sd_bb_rate = 0, sd_hr_rate = 0)
  }

  mk_lu <- function(tm, lu_df) {
    bats <- lapply(seq_len(9L), function(s) {
      bid <- lu_df$batter[s]; bh <- lu_df$b_hand[s]
      i <- hash_get(b_pre_idx, bid)
      if (is.na(i)) {
        k0 <- lg_rates["SO"]; bb0 <- lg_rates["BB"]; hr0 <- lg_rates["HR"]
        r1 <- lg_rates["1B"]; r2 <- lg_rates["2B"]; r3 <- lg_rates["3B"]
      } else {
        k0 <- b_pre$k_pn[i]; bb0 <- b_pre$bb_base[i]; hr0 <- b_pre$hr_base[i]
        r1 <- b_pre$r1b_base[i]; r2 <- b_pre$r2b_base[i]; r3 <- b_pre$r3b_base[i]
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
      tot <- k0 + bb0 + hr0 + r1 + r2 + r3
      if (tot > 0.94) { sc <- 0.94 / tot; k0 <- k0*sc; bb0 <- bb0*sc; hr0 <- hr0*sc; r1 <- r1*sc; r2 <- r2*sc; r3 <- r3*sc }
      BatterProfile(name = bid, hand = bh, k_rate = k0, bb_rate = bb0, hr_rate = hr0,
                    single_rate = r1, double_rate = r2, triple_rate = r3)
    })
    LineupSpec(team = tm, batters = bats)
  }

  bi <- hash_get(bf_idx, map_statcast_to_retro(g$home_team))
  pf_hr_v <- if (is.na(bi)) 1.0 else bf25$pf_hr[bi]
  pf_so_v <- if (is.na(bi)) 1.0 else bf25$pf_so[bi]
  pf_hit_v <- if (is.na(bi)) 1.0 else bf25$pf_babip[bi]

  list(
    game_id = gpk_c,
    away_sp = mk_sp(g$away_sp, g$away_sp_hand),
    home_sp = mk_sp(g$home_sp, g$home_sp_hand),
    away_bp = mk_bp(g$away_team),
    home_bp = mk_bp(g$home_team),
    away_lineup = mk_lu(g$away_team, lu_away_list[[gpk_c]]),
    home_lineup = mk_lu(g$home_team, lu_home_list[[gpk_c]]),
    seed_i = 202606800L + idx,
    pf_hr = pf_hr_v, pf_so = pf_so_v, pf_hit = pf_hit_v,
    h_def = get_def_factor(g$home_team, gdate),
    a_def = get_def_factor(g$away_team, gdate)
  )
})

cl <- parallel::makePSOCKcluster(n_cores)
on.exit(parallel::stopCluster(cl), add = TRUE)
invisible(parallel::clusterEvalQ(cl, { suppressPackageStartupMessages(library(mlbr)); NULL }))

run_variant <- function(label, n_sims_v, use_tto, use_def) {
  ts <- proc.time()
  slate <- lapply(base_slate, function(g) {
    list(
      game_id = g$game_id,
      away_sp = g$away_sp, home_sp = g$home_sp,
      away_bp = g$away_bp, home_bp = g$home_bp,
      away_lineup = g$away_lineup, home_lineup = g$home_lineup,
      config = SimConfig(
        n_sims = as.integer(n_sims_v),
        seed = as.integer(g$seed_i),
        park_hr_factor = g$pf_hr, park_k_factor = g$pf_so, park_hit_factor = g$pf_hit,
        extra_innings_ghost = TRUE, propagate_uncertainty = TRUE,
        tto_fatigue = use_tto,
        home_def_factor = if (use_def) g$h_def else 1.0,
        away_def_factor = if (use_def) g$a_def else 1.0,
        league_rates = lg_rates
      )
    )
  })
  chunks <- split(slate, cut(seq_along(slate), breaks = n_cores, labels = FALSE))
  sim_df <- dplyr::bind_rows(parallel::parLapply(cl, chunks, mlbr::mlbr_simulate_slate, cores = 1L, total_line = 8.5, k_threshold = 6L))
  el <- (proc.time() - ts)[["elapsed"]]

  m <- games26 %>% mutate(game_id = as.character(game_pk)) %>% inner_join(sim_df, by = "game_id") %>%
    mutate(
      home_win = as.integer(home_score > away_score),
      total_runs = home_score + away_score,
      p_hw = pmin(pmax(p_home_win, 1e-4), 1 - 1e-4),
      p_hw_hfa = stats::plogis(stats::qlogis(p_hw) + 0.1402),
      p_f5 = pmin(pmax(p_home_f5 / pmax(1 - p_tie_f5, 0.05), 1e-4), 1 - 1e-4)
    )
  f5_nt <- m %>% filter(!is.na(home_f5), !is.na(away_f5), home_f5 != away_f5) %>% mutate(f5_hw = as.integer(home_f5 > away_f5))
  k_obs <- c(m$away_sp_k, m$home_sp_k)
  k_hat <- c(m$mean_away_sp_k, m$mean_home_sp_k)
  k_o55 <- as.integer(k_obs >= 6L)
  k_p55 <- pmin(pmax(c(m$p_away_k_ge, m$p_home_k_ge), 1e-4), 1 - 1e-4)
  cal_slope <- unname(stats::coef(stats::glm(m$home_win ~ stats::qlogis(m$p_hw_hfa), family = stats::binomial()))[2])

  row <- tibble(
    model = label, n_games = nrow(m), n_sims = n_sims_v, elapsed_sec = el,
    ml_hfa_logloss = mlbr_logloss(m$home_win, m$p_hw_hfa),
    ml_brier = mlbr_brier(m$home_win, m$p_hw_hfa),
    ml_auc = mlbr_auc(m$home_win, m$p_hw_hfa),
    ml_cal_slope = cal_slope,
    f5_logloss = mlbr_logloss(f5_nt$f5_hw, f5_nt$p_f5),
    tot_rmse = mlbr_rmse(m$total_runs, m$mean_total),
    sp_k_rmse = mlbr_rmse(k_obs, k_hat),
    sp_k_o55_ll = mlbr_logloss(k_o55, k_p55),
    sp_k_o55_auc = mlbr_auc(k_o55, k_p55)
  )
  cat(sprintf("  %-24s [n=%4d | %5.1fs] | ML HFA LL=%.5f AUC=%.4f Slope=%.3f | Tot=%.4f | K RMSE=%.4f O5.5 AUC=%.4f\n",
              label, n_sims_v, el, row$ml_hfa_logloss, row$ml_auc, row$ml_cal_slope,
              row$tot_rmse, row$sp_k_rmse, row$sp_k_o55_auc))
  list(row = row, merged = m)
}

r0 <- run_variant("C0_A4_300sims",           300L,  FALSE, FALSE)
r1 <- run_variant("C1_A4_4000sims_C",        4000L, FALSE, FALSE)
r2 <- run_variant("C2_Plus_TTO_Fatigue",     4000L, TRUE,  FALSE)
r3 <- run_variant("C3_Plus_TeamDefense",     4000L, TRUE,  TRUE)

tbl <- bind_rows(r0$row, r1$row, r2$row, r3$row)
print(tbl, width = 160)

b_c1_c0 <- date_cluster_boot_diff(
  row_bin_ll(r0$merged$home_win, r0$merged$p_hw_hfa),
  row_bin_ll(r1$merged$home_win, r1$merged$p_hw_hfa),
  r1$merged$game_date
)
b_c3_c1 <- date_cluster_boot_diff(
  row_bin_ll(r1$merged$home_win, r1$merged$p_hw_hfa),
  row_bin_ll(r3$merged$home_win, r3$merged$p_hw_hfa),
  r3$merged$game_date
)
cat(sprintf("C1 (4000 sims) vs C0 (300 sims) ML dLL: %+.5f (95%% CI [%+.5f, %+.5f], P<0=%.4f)\n",
            b_c1_c0$point, b_c1_c0$ci_lo, b_c1_c0$ci_hi, b_c1_c0$p_lt_0))
cat(sprintf("C3 (TTO+Def)   vs C1 (4000 sims) ML dLL: %+.5f (95%% CI [%+.5f, %+.5f], P<0=%.4f)\n",
            b_c3_c1$point, b_c3_c1$ci_lo, b_c3_c1$ci_hi, b_c3_c1$p_lt_0))

arrow::write_parquet(tbl, file.path(out_dir, "exp068_c_gamesim_v2_benchmark.parquet"), compression = "zstd")
cat(sprintf("=== EXP-068 Part B COMPLETE in %.1fs ===\n", (proc.time() - t0)[["elapsed"]]))
