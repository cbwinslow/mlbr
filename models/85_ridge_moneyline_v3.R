#!/usr/bin/env Rscript
# models/85_ridge_moneyline_v3.R
# EXP-085: Ridge-Regularized Orthogonal Contextual Moneyline Spine v3
# Full-population strictly causal (d < game_date) expanding-window nested-CV
# Ridge logistic regression (2016-2025, 22,763 games) + locked 2026 ABS overlay.
#
# Usage:
#   Rscript models/85_ridge_moneyline_v3.R --smoke
#   Rscript models/85_ridge_moneyline_v3.R --full

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(arrow)
  library(glmnet)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
  library(jsonlite)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
mode_label <- if (is_smoke) "smoke" else "full"
n_boot <- if (is_smoke) 400L else 4000L
min_season <- if (is_smoke) 2021L else 2015L
set.seed(2026085L)

lake <- mlbr::default_lake()
repo <- normalizePath(".", mustWork = TRUE)
out_proc <- file.path(lake, "data", "processed")
out_mod  <- file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

cat(sprintf("=== EXP-085 Ridge-Regularized Orthogonal Moneyline Spine v3 [%s | n_boot=%d] ===\n",
            mode_label, n_boot))

con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")
DBI::dbExecute(con, "SET threads = 8;")

# -----------------------------------------------------------------------------
# 1. Load Base Historical Moneyline Spine (2015-2025)
# -----------------------------------------------------------------------------
cat("[1/7] Loading historical moneyline spine (2015-2025)...\n")
spine <- DBI::dbGetQuery(con, sprintf("
  SELECT
    h.game_id, h.game_date, h.season, h.home_retro, h.away_retro,
    h.home_win, h.park_id, h.is_day,
    h.elo_diff, h.sp_fip_diff, h.rd_diff,
    l.lineup_woba_diff, l.platoon_share_diff
  FROM v_game_spine_history h
  LEFT JOIN v_game_spine_lineup l ON h.game_id = l.game_id AND h.season = l.season
  WHERE h.season >= %d
  ORDER BY h.game_date, h.game_id
", min_season)) |>
  as_tibble() |>
  mutate(
    game_date = as.Date(game_date),
    lineup_woba_diff = coalesce(lineup_woba_diff, 0.0),
    platoon_share_diff = coalesce(platoon_share_diff, 0.0)
  )

retro_to_sc <- c(
  ANA = "LAA", ARI = "AZ",  ATL = "ATL", BAL = "BAL", BOS = "BOS",
  CHA = "CWS", CHN = "CHC", CIN = "CIN", CLE = "CLE", COL = "COL",
  DET = "DET", HOU = "HOU", KCA = "KC",  LAN = "LAD", MIA = "MIA",
  MIL = "MIL", MIN = "MIN", NYA = "NYY", NYN = "NYM", OAK = "OAK",
  PHI = "PHI", PIT = "PIT", SDN = "SD",  SEA = "SEA", SFN = "SF",
  SLN = "STL", TBA = "TB",  TEX = "TEX", TOR = "TOR", WAS = "WSH"
)
spine <- spine |>
  mutate(
    home_sc = ifelse(home_retro == "OAK" & season >= 2025L, "ATH", unname(retro_to_sc[home_retro])),
    away_sc = ifelse(away_retro == "OAK" & season >= 2025L, "ATH", unname(retro_to_sc[away_retro]))
  )
cat(sprintf("    Loaded %d spine games (%d-%d).\n", nrow(spine), min(spine$season), max(spine$season)))

# -----------------------------------------------------------------------------
# 2. Composite 1: 2-Season Exponentially Decaying EB Catcher Framing (d < game_date)
# -----------------------------------------------------------------------------
cat("[2/7] Computing 2-season decaying EB catcher framing (half-life = 180d, 0.73x in 2026 ABS)...\n")
catcher_daily <- DBI::dbGetQuery(con, sprintf("
  WITH shadow AS (
    SELECT
      game_year,
      CAST(game_date AS DATE) AS game_date,
      fielder_2 AS catcher_id,
      stand,
      CAST(ROUND(plate_x * 4.0) AS INTEGER) AS bx,
      CAST(ROUND(((plate_z - sz_bot) / GREATEST(sz_top - sz_bot, 0.5)) * 6.0) AS INTEGER) AS bz,
      CASE WHEN description = 'called_strike' THEN 1.0 ELSE 0.0 END AS is_cs
    FROM v_statcast
    WHERE game_type = 'R'
      AND game_year >= %d - 1
      AND description IN ('called_strike', 'ball')
      AND plate_x IS NOT NULL AND plate_z IS NOT NULL
      AND sz_top IS NOT NULL AND sz_bot IS NOT NULL
      AND fielder_2 IS NOT NULL
      AND (
        (ABS(plate_x) BETWEEN 0.55 AND 1.15 AND plate_z BETWEEN sz_bot - 0.35 AND sz_top + 0.35)
        OR (ABS(plate_x) <= 1.15 AND (ABS(plate_z - sz_top) <= 0.35 OR ABS(plate_z - sz_bot) <= 0.35))
      )
  ),
  zone_mu AS (
    SELECT game_year, stand, bx, bz, AVG(is_cs) AS p_cs_hat
    FROM shadow
    GROUP BY game_year, stand, bx, bz
  ),
  scored AS (
    SELECT
      s.game_year, s.game_date, s.catcher_id,
      s.is_cs - COALESCE(zm_prev.p_cs_hat, 0.50) AS csaa
    FROM shadow s
    LEFT JOIN zone_mu zm_prev
      ON s.game_year - 1 = zm_prev.game_year AND s.stand = zm_prev.stand AND s.bx = zm_prev.bx AND s.bz = zm_prev.bz
    WHERE s.game_year >= %d
  )
  SELECT game_year, game_date, catcher_id, COUNT(*) AS n_sh, SUM(csaa) AS sum_csaa
  FROM scored
  GROUP BY game_year, game_date, catcher_id
  ORDER BY catcher_id, game_date
", min_season, min_season)) |>
  as_tibble() |>
  mutate(game_date = as.Date(game_date))

# Vectorized per-catcher exact 180-day exponential decay (strictly d' < d)
decay_lambda <- log(2.0) / 180.0
catcher_causal <- catcher_daily |>
  arrange(catcher_id, game_date) |>
  group_by(catcher_id) |>
  group_modify(~ {
    n_row <- nrow(.x)
    d_num <- as.numeric(.x$game_date)
    n_v <- .x$n_sh
    s_v <- .x$sum_csaa
    dec_n <- numeric(n_row)
    dec_s <- numeric(n_row)
    cum_n <- 0.0
    cum_s <- 0.0
    for (i in seq_len(n_row)) {
      if (i > 1L) {
        w <- exp(-decay_lambda * (d_num[i] - d_num[i - 1L]))
        cum_n <- cum_n * w + n_v[i - 1L] * w
        cum_s <- cum_s * w + s_v[i - 1L] * w
      }
      dec_n[i] <- cum_n
      dec_s[i] <- cum_s
    }
    tibble(
      game_date = .x$game_date,
      csaa_eb_v3 = dec_s / (dec_n + 300.0)
    )
  }) |>
  ungroup()

# Pre-game honest starting catcher: fielder_2 on pitch #1 of each half-inning (zero in-game substitution lookahead)
game_catchers <- DBI::dbGetQuery(con, sprintf("
  WITH sp_catch AS (
    SELECT
      CAST(game_date AS DATE) AS game_date,
      game_pk, home_team, away_team, inning_topbot,
      FIRST(fielder_2 ORDER BY inning, at_bat_number, pitch_number) AS start_catcher
    FROM v_statcast
    WHERE game_type = 'R' AND game_year >= %d AND fielder_2 IS NOT NULL
    GROUP BY CAST(game_date AS DATE), game_pk, home_team, away_team, inning_topbot
  )
  SELECT
    game_date, game_pk, home_team, away_team,
    MAX(CASE WHEN inning_topbot = 'Top' THEN start_catcher END) AS home_catcher,
    MAX(CASE WHEN inning_topbot = 'Bot' THEN start_catcher END) AS away_catcher
  FROM sp_catch
  GROUP BY game_date, game_pk, home_team, away_team
", min_season)) |>
  as_tibble() |>
  mutate(game_date = as.Date(game_date))

# For historical spine join (by game_date, home_team, away_team), take first game if doubleheader
game_catchers_hist <- game_catchers |>
  group_by(game_date, home_team, away_team) |>
  slice(1L) |>
  ungroup() |>
  select(game_date, home_team, away_team, home_catcher, away_catcher)

# -----------------------------------------------------------------------------
# 3. Composite 2: Leverage-Weighted 3-Day Recency-Decayed Bullpen Load
# -----------------------------------------------------------------------------
cat("[3/7] Computing leverage-weighted 3d recency-decayed bullpen load (2015-2026)...\n")
bp_daily <- DBI::dbGetQuery(con, sprintf("
  WITH sp_id AS (
    SELECT game_pk, inning_topbot,
           FIRST(pitcher ORDER BY inning, at_bat_number, pitch_number) AS sp_pitcher
    FROM v_statcast
    WHERE game_type = 'R' AND game_year >= %d
    GROUP BY game_pk, inning_topbot
  )
  SELECT
    CAST(s.game_date AS DATE) AS game_date,
    CASE WHEN s.inning_topbot = 'Top' THEN s.home_team ELSE s.away_team END AS team_sc,
    COUNT(*) AS bp_pitches,
    SUM(CASE WHEN s.inning >= 7 THEN 1 ELSE 0 END) AS bp_hi_lev_pitches,
    SUM(CASE WHEN s.inning >= 7 THEN 1.5 ELSE 1.0 END) AS bp_lev_eff
  FROM v_statcast s
  JOIN sp_id sp ON s.game_pk = sp.game_pk AND s.inning_topbot = sp.inning_topbot
  WHERE s.game_type = 'R'
    AND s.game_year >= %d
    AND s.pitcher <> sp.sp_pitcher
  GROUP BY CAST(s.game_date AS DATE), CASE WHEN s.inning_topbot = 'Top' THEN s.home_team ELSE s.away_team END
", min_season, min_season)) |>
  as_tibble() |>
  mutate(game_date = as.Date(game_date))

DBI::dbWriteTable(con, "tmp_bp_daily85", bp_daily, overwrite = TRUE, temporary = TRUE)
team_dates_all <- bind_rows(
  spine |> transmute(game_date, team_sc = home_sc),
  spine |> transmute(game_date, team_sc = away_sc),
  game_catchers |> transmute(game_date, team_sc = home_team),
  game_catchers |> transmute(game_date, team_sc = away_team)
) |> distinct()
DBI::dbWriteTable(con, "tmp_team_dates85", team_dates_all, overwrite = TRUE, temporary = TRUE)

bp_causal <- DBI::dbGetQuery(con, "
  SELECT
    td.game_date,
    td.team_sc,
    COALESCE(SUM(CASE WHEN b.game_date = td.game_date - INTERVAL 1 DAY THEN b.bp_pitches ELSE 0 END), 0.0) AS bp_pitches_1d,
    COALESCE(SUM(b.bp_pitches), 0.0) AS bp_pitches_3d,
    COALESCE(SUM(b.bp_hi_lev_pitches), 0.0) AS bp_hi_lev_3d,
    COALESCE(SUM(
      CASE
        WHEN b.game_date = td.game_date - INTERVAL 1 DAY THEN 1.00 * b.bp_lev_eff
        WHEN b.game_date = td.game_date - INTERVAL 2 DAY THEN 0.60 * b.bp_lev_eff
        WHEN b.game_date = td.game_date - INTERVAL 3 DAY THEN 0.35 * b.bp_lev_eff
        ELSE 0.0
      END
    ), 0.0) / 100.0 AS bp_lev_load_v3
  FROM tmp_team_dates85 td
  LEFT JOIN tmp_bp_daily85 b
    ON td.team_sc = b.team_sc
   AND b.game_date >= td.game_date - INTERVAL 3 DAY
   AND b.game_date <  td.game_date
  GROUP BY td.game_date, td.team_sc
") |>
  as_tibble() |>
  mutate(game_date = as.Date(game_date))

# -----------------------------------------------------------------------------
# 4. Composite 3: Signed Eastward Recency-Weighted Circadian Jetlag (Song 2017)
# -----------------------------------------------------------------------------
cat("[4/7] Computing signed eastward recency-weighted circadian jetlag (Song 2017)...\n")
park_geo <- tribble(
  ~park_id, ~lat,    ~lon,     ~tz,
  "ANA01",  33.8003, -117.8827, -8, "PHO01",  33.4455, -112.0667, -7,
  "ATL02",  33.7353,  -84.3894, -5, "ATL03",  33.8907,  -84.4677, -5,
  "BAL12",  39.2839,  -76.6217, -5, "BOS07",  42.3467,  -71.0972, -5,
  "CHI12",  41.8299,  -87.6338, -6, "CHI11",  41.9484,  -87.6553, -6,
  "CIN09",  39.0979,  -84.5082, -5, "CLE08",  41.4962,  -81.6852, -5,
  "DEN02",  39.7559, -104.9942, -7, "DET05",  42.3390,  -83.0485, -5,
  "HOU03",  29.7573,  -95.3555, -6, "KAN06",  39.0517,  -94.4803, -6,
  "LOS03",  34.0739, -118.2400, -8, "MIA02",  25.7781,  -80.2197, -5,
  "MIL06",  43.0280,  -87.9712, -6, "MIN04",  44.9817,  -93.2776, -6,
  "NYC21",  40.8296,  -73.9262, -5, "NYC20",  40.7571,  -73.8458, -5,
  "OAK01",  37.7516, -122.2005, -8, "SAC01",  38.5804, -121.5138, -8,
  "PHI13",  39.9061,  -75.1665, -5, "PIT08",  40.4469,  -80.0057, -5,
  "SAN02",  32.7076, -117.1570, -8, "SEA03",  47.5914, -122.3325, -8,
  "SFO03",  37.7786, -122.3893, -8, "STL10",  38.6226,  -90.1928, -6,
  "STP01",  27.7682,  -82.6534, -5, "TAM02",  27.9803,  -82.5067, -5,
  "ARL02",  32.7512,  -97.0832, -6, "ARL03",  32.7473,  -97.0845, -6,
  "TOR02",  43.6414,  -79.3894, -5, "BUF05",  42.8806,  -78.8738, -5,
  "DUN01",  28.0038,  -82.7867, -5, "WAS11",  38.8730,  -77.0074, -5,
  "LON01",  51.5387,   -0.0166,  0, "TOK01",  35.7056,  139.7519,  9,
  "SEO01",  37.4982,  126.8671,  9, "MEX02",  19.4036,  -99.0846, -6,
  "MNT01",  25.7177, -100.3156, -6, "SJU01",  18.4167,  -66.0736, -4,
  "WIL02",  41.2412,  -77.0011, -5, "DYE01",  42.4978,  -91.1136, -6,
  "BIR01",  33.5082,  -86.8548, -6, "OMA01",  41.2673,  -95.9317, -6,
  "FTB01",  35.1400,  -79.0064, -5, "BST01",  36.5157,  -82.2569, -5
)

haversine_km <- function(lat1, lon1, lat2, lon2) {
  rad <- pi / 180.0
  dlat <- (lat2 - lat1) * rad
  dlon <- (lon2 - lon1) * rad
  a <- sin(dlat / 2)^2 + cos(lat1 * rad) * cos(lat2 * rad) * sin(dlon / 2)^2
  2.0 * 6371.0 * asin(pmin(1.0, sqrt(pmax(0.0, a))))
}

team_sched <- bind_rows(
  spine |> transmute(game_id, game_date, season, team = home_retro, park_id),
  spine |> transmute(game_id, game_date, season, team = away_retro, park_id)
) |>
  left_join(park_geo, by = "park_id") |>
  arrange(team, season, game_date, game_id) |>
  group_by(team, season) |>
  mutate(
    prev_date = lag(game_date),
    prev_lat  = lag(lat),
    prev_lon  = lag(lon),
    prev_tz   = lag(tz),
    gap_days  = as.integer(game_date - prev_date),
    travel_km = ifelse(is.na(gap_days) | gap_days > 4L | is.na(lat) | is.na(prev_lat), 0.0,
                       haversine_km(prev_lat, prev_lon, lat, lon)),
    tz_abs    = ifelse(is.na(gap_days) | gap_days > 4L | is.na(tz) | is.na(prev_tz), 0.0,
                       abs(tz - prev_tz)),
    # Signed eastward shift (>0 means flying East, losing clock hours; ignore >4h international jumps)
    delta_tz_raw = ifelse(is.na(gap_days) | gap_days > 4L | is.na(tz) | is.na(prev_tz), 0.0, tz - prev_tz),
    east_shift_0 = ifelse(abs(delta_tz_raw) <= 4.0 & delta_tz_raw > 0, delta_tz_raw, 0.0),
    new_streak   = is.na(gap_days) | gap_days >= 2L,
    streak_id    = cumsum(new_streak)
  ) |>
  group_by(team, season, streak_id) |>
  mutate(consec_days = row_number() - 1L) |>
  ungroup() |>
  group_by(team, season) |>
  mutate(
    # Recency-weighted 3-day eastward circadian jetlag (decay = 0.55 per calendar day)
    g1 = as.integer(game_date - lag(game_date, 1L)),
    g2 = as.integer(game_date - lag(game_date, 2L)),
    east_lag_v3 = east_shift_0 +
      ifelse(!is.na(g1) & g1 %in% 1:2, (0.55^g1) * coalesce(lag(east_shift_0, 1L), 0.0), 0.0) +
      ifelse(!is.na(g2) & g2 %in% 1:2, (0.55^g2) * coalesce(lag(east_shift_0, 2L), 0.0), 0.0)
  ) |>
  ungroup() |>
  select(game_id, team, travel_km, tz_abs, consec_days, east_lag_v3)

# Assemble full historical dataset
df_all <- spine |>
  left_join(game_catchers_hist, by = c("game_date", "home_sc" = "home_team", "away_sc" = "away_team")) |>
  left_join(catcher_causal |> rename(home_catcher = catcher_id, home_csaa_v3 = csaa_eb_v3),
            by = c("game_date", "home_catcher")) |>
  left_join(catcher_causal |> rename(away_catcher = catcher_id, away_csaa_v3 = csaa_eb_v3),
            by = c("game_date", "away_catcher")) |>
  left_join(bp_causal |> rename(home_sc = team_sc, home_bp_1d = bp_pitches_1d,
                                home_bp_3d = bp_pitches_3d, home_bp_hl3d = bp_hi_lev_3d,
                                home_bp_v3 = bp_lev_load_v3),
            by = c("game_date", "home_sc")) |>
  left_join(bp_causal |> rename(away_sc = team_sc, away_bp_1d = bp_pitches_1d,
                                away_bp_3d = bp_pitches_3d, away_bp_hl3d = bp_hi_lev_3d,
                                away_bp_v3 = bp_lev_load_v3),
            by = c("game_date", "away_sc")) |>
  left_join(team_sched |> rename(home_retro = team, home_km = travel_km, home_tz = tz_abs,
                                 home_cd = consec_days, home_east_v3 = east_lag_v3),
            by = c("game_id", "home_retro")) |>
  left_join(team_sched |> rename(away_retro = team, away_km = travel_km, away_tz = tz_abs,
                                 away_cd = consec_days, away_east_v3 = east_lag_v3),
            by = c("game_id", "away_retro")) |>
  mutate(
    # v3 orthogonal composites
    framing_eb_v3_diff     = coalesce(home_csaa_v3, 0.0) - coalesce(away_csaa_v3, 0.0),
    bp_lev_load_v3_diff    = coalesce(away_bp_v3, 0.0) - coalesce(home_bp_v3, 0.0),
    circadian_east_v3_diff = coalesce(away_east_v3, 0.0) - coalesce(home_east_v3, 0.0),
    # v2 raw collinear features (for direct comparison)
    bp_pitches_1d_diff = (coalesce(away_bp_1d, 0.0) - coalesce(home_bp_1d, 0.0)) / 100.0,
    bp_pitches_3d_diff = (coalesce(away_bp_3d, 0.0) - coalesce(home_bp_3d, 0.0)) / 100.0,
    bp_hi_lev_3d_diff  = (coalesce(away_bp_hl3d, 0.0) - coalesce(home_bp_hl3d, 0.0)) / 100.0,
    travel_km_diff     = (coalesce(away_km, 0.0) - coalesce(home_km, 0.0)) / 1000.0,
    tz_shift_diff      = coalesce(away_tz, 0.0) - coalesce(home_tz, 0.0),
    consec_days_diff   = coalesce(away_cd, 0.0) - coalesce(home_cd, 0.0)
  ) |>
  filter(is.finite(home_win), is.finite(elo_diff), is.finite(sp_fip_diff), is.finite(rd_diff))

# Check max pairwise |r| among the 3 v3 composites vs 7 v2 features
v3_cols <- c("framing_eb_v3_diff", "bp_lev_load_v3_diff", "circadian_east_v3_diff")
v2_cols <- c("framing_eb_v3_diff", "bp_pitches_1d_diff", "bp_pitches_3d_diff",
             "bp_hi_lev_3d_diff", "travel_km_diff", "tz_shift_diff", "consec_days_diff")
cor_v3 <- stats::cor(as.matrix(df_all[, v3_cols]))
cor_v2 <- stats::cor(as.matrix(df_all[, v2_cols]))
max_r_v3 <- max(abs(cor_v3[upper.tri(cor_v3)]))
max_r_v2 <- max(abs(cor_v2[upper.tri(cor_v2)]))
cat(sprintf("    Max pairwise |r|: v2 (7 raw) = %.3f -> v3 (3 orthogonal) = %.3f\n", max_r_v2, max_r_v3))

# -----------------------------------------------------------------------------
# 5. Strictly Chronological Expanding-Window Nested-CV Ridge (2016-2025)
# -----------------------------------------------------------------------------
cat("[5/7] Running expanding-window nested-CV Ridge logistic ablation (2016-2025)...\n")
base_cols <- c("elo_diff", "sp_fip_diff", "rd_diff", "lineup_woba_diff", "platoon_share_diff", "is_day")
all_v3_cols <- c(base_cols, v3_cols)
all_v2_cols <- c(base_cols, v2_cols)

oos_seasons <- sort(unique(df_all$season[df_all$season > min(df_all$season)]))
lambda_log <- list()

oos_preds <- lapply(oos_seasons, function(yr) {
  tr <- df_all |> filter(season < yr)
  te <- df_all |> filter(season == yr)

  # Standardize features strictly on training split (zero leakage)
  mu_v3 <- colMeans(tr[, all_v3_cols])
  sd_v3 <- vapply(tr[, all_v3_cols], stats::sd, numeric(1L))
  sd_v3[sd_v3 < 1e-8] <- 1.0
  X_tr <- scale(as.matrix(tr[, all_v3_cols]), center = mu_v3, scale = sd_v3)
  X_te <- scale(as.matrix(te[, all_v3_cols]), center = mu_v3, scale = sd_v3)
  y_tr <- as.numeric(tr$home_win)

  # Chronological date-blocked 5-fold inner CV (no same-day leakage across folds)
  u_d <- sort(unique(tr$game_date))
  d_fold <- setNames(as.integer(cut(seq_along(u_d), breaks = 5L, labels = FALSE)), as.character(u_d))
  inner_fold <- unname(d_fold[as.character(tr$game_date)])

  # M0_Base (unpenalized GLM)
  f_m0 <- stats::glm(home_win ~ elo_diff + sp_fip_diff + rd_diff + lineup_woba_diff + platoon_share_diff + is_day,
                     data = tr, family = stats::binomial())
  p_m0 <- stats::predict(f_m0, newdata = te, type = "response")

  # M0b_Base_Ridge (L2 Ridge on the 6 base features ONLY, to isolate base shrinkage vs context gain)
  cv_base <- glmnet::cv.glmnet(
    x = X_tr[, seq_along(base_cols), drop = FALSE], y = y_tr, family = "binomial", alpha = 0,
    type.measure = "deviance", foldid = inner_fold, standardize = FALSE
  )
  p_m0b <- as.numeric(stats::predict(cv_base, newx = X_te[, seq_along(base_cols), drop = FALSE],
                                     s = "lambda.min", type = "response"))

  # M1_V2_GLM7 (unpenalized 7-feature EXP-082 GLM)
  f_m1 <- stats::glm(stats::as.formula(paste("home_win ~", paste(all_v2_cols, collapse = " + "))),
                     data = tr, family = stats::binomial())
  p_m1 <- stats::predict(f_m1, newdata = te, type = "response")

  # M2_V3_GLM3 (unpenalized 3-composite GLM)
  f_m2 <- stats::glm(stats::as.formula(paste("home_win ~", paste(all_v3_cols, collapse = " + "))),
                     data = tr, family = stats::binomial())
  p_m2 <- stats::predict(f_m2, newdata = te, type = "response")

  # M3_V3_RidgeAll (standard L2 Ridge across all features)
  cv_all <- glmnet::cv.glmnet(
    x = X_tr, y = y_tr, family = "binomial", alpha = 0,
    type.measure = "deviance", foldid = inner_fold, standardize = FALSE
  )
  p_m3 <- as.numeric(stats::predict(cv_all, newx = X_te, s = "lambda.min", type = "response"))

  # M4_V3_RidgeCtx (selective L2 Ridge with explicit wide lambda grid to avoid boundary trapping)
  pf_ctx <- c(rep(0.0, length(base_cols)), rep(1.0, length(v3_cols)))
  lam_grid <- 10^seq(1.0, -4.0, length.out = 60L)
  cv_ctx <- glmnet::cv.glmnet(
    x = X_tr, y = y_tr, family = "binomial", alpha = 0,
    lambda = lam_grid, type.measure = "deviance", foldid = inner_fold, standardize = FALSE,
    penalty.factor = pf_ctx
  )
  p_m4 <- as.numeric(stats::predict(cv_ctx, newx = X_te, s = "lambda.min", type = "response"))

  b_glm <- stats::coef(stats::glm(y_tr ~ X_tr, family = stats::binomial()))
  b_ctx <- as.numeric(stats::coef(cv_ctx, s = "lambda.min"))
  names(b_ctx) <- c("(Intercept)", all_v3_cols)
  lambda_log[[as.character(yr)]] <<- tibble(
    season = yr,
    lambda_all = cv_all$lambda.min,
    lambda_ctx = cv_ctx$lambda.min,
    beta_framing_glm = unname(b_glm["X_trframing_eb_v3_diff"]),
    beta_bp_glm      = unname(b_glm["X_trbp_lev_load_v3_diff"]),
    beta_east_glm    = unname(b_glm["X_trcircadian_east_v3_diff"]),
    beta_framing_ridge = unname(b_ctx["framing_eb_v3_diff"]),
    beta_bp_ridge      = unname(b_ctx["bp_lev_load_v3_diff"]),
    beta_east_ridge    = unname(b_ctx["circadian_east_v3_diff"])
  )

  clip_p <- function(p) pmin(pmax(as.numeric(p), 1e-6), 1 - 1e-6)
  te |>
    select(game_id, game_date, season, home_win) |>
    mutate(
      M0_Base        = clip_p(p_m0),
      M0b_Base_Ridge = clip_p(p_m0b),
      M1_V2_GLM7     = clip_p(p_m1),
      M2_V3_GLM3     = clip_p(p_m2),
      M3_V3_RidgeAll = clip_p(p_m3),
      M4_V3_RidgeCtx = clip_p(p_m4)
    )
}) |> bind_rows()

coef_tbl <- bind_rows(lambda_log)
print(coef_tbl)

ll_vec <- function(p, y) -(y * log(p) + (1 - y) * log(1 - p))
brier_vec <- function(p, y) (y - p)^2

y_oos <- oos_preds$home_win
ll_m0 <- ll_vec(oos_preds$M0_Base, y_oos)
dates_u <- unique(oos_preds$game_date)
n_d <- length(dates_u)
date_idx <- split(seq_len(nrow(oos_preds)), oos_preds$game_date)

model_names <- c("M0_Base", "M0b_Base_Ridge", "M1_V2_GLM7", "M2_V3_GLM3", "M3_V3_RidgeAll", "M4_V3_RidgeCtx")
ablation_tbl <- bind_rows(lapply(model_names, function(nm) {
  p <- oos_preds[[nm]]
  ll_v <- ll_vec(p, y_oos)
  br_v <- brier_vec(p, y_oos)
  rk <- rank(p)
  n1 <- sum(y_oos == 1L); n0 <- sum(y_oos == 0L)
  auc <- (sum(rk[y_oos == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)

  if (nm == "M0_Base") {
    return(tibble(model = nm, n_games = nrow(oos_preds), n_dates = n_d,
                  logloss = mean(ll_v), brier = mean(br_v), auc = auc,
                  delta_ll_bps = 0.0, ci_lo_bps = 0.0, ci_hi_bps = 0.0, p_improve = NA_real_))
  }
  diff_v <- ll_v - ll_m0
  d_sum <- vapply(date_idx, function(ii) sum(diff_v[ii]), numeric(1L))
  d_n   <- vapply(date_idx, length, integer(1L))
  delta_est <- 10000.0 * sum(d_sum) / sum(d_n)
  boots <- replicate(n_boot, {
    idx <- sample.int(n_d, n_d, replace = TRUE)
    10000.0 * sum(d_sum[idx]) / sum(d_n[idx])
  })
  tibble(
    model = nm, n_games = nrow(oos_preds), n_dates = n_d,
    logloss = mean(ll_v), brier = mean(br_v), auc = auc,
    delta_ll_bps = delta_est,
    ci_lo_bps = unname(stats::quantile(boots, 0.025)),
    ci_hi_bps = unname(stats::quantile(boots, 0.975)),
    p_improve = mean(boots < 0)
  )
}))
print(ablation_tbl)

# Per-season delta LogLoss for M1_V2_GLM7, M3_V3_RidgeAll, and M4_V3_RidgeCtx vs M0_Base
season_tbl <- oos_preds |>
  mutate(
    d_v2   = 10000.0 * (ll_vec(M1_V2_GLM7, home_win) - ll_vec(M0_Base, home_win)),
    d_v3a  = 10000.0 * (ll_vec(M3_V3_RidgeAll, home_win) - ll_vec(M0_Base, home_win)),
    d_v3c  = 10000.0 * (ll_vec(M4_V3_RidgeCtx, home_win) - ll_vec(M0_Base, home_win))
  ) |>
  group_by(season) |>
  summarise(
    n_games = n(),
    delta_v2_glm7_bps = mean(d_v2),
    delta_v3_ridge_all_bps = mean(d_v3a),
    delta_v3_ridge_ctx_bps = mean(d_v3c),
    .groups = "drop"
  )
print(season_tbl)

# -----------------------------------------------------------------------------
# 6. Locked 2026 Sim-v4 ABS Overlay Test (0.73x Framing Attenuation)
# -----------------------------------------------------------------------------
cat("[6/7] Evaluating 2015-2025 selective-Ridge contextual overlay on locked 2026 Sim-v4...\n")
sim26_path <- file.path(out_proc, "exp079_sim_v4_games_2026.parquet")
sim26 <- arrow::read_parquet(sim26_path) |>
  as_tibble() |>
  filter(engine == "V4_Full", is.finite(p_home_cal), y_home_win %in% c(0, 1)) |>
  mutate(game_date = as.Date(game_date))

# Build 2026 team timezone map from Statcast home_team
sc_tz <- c(
  LAA = -8, AZ = -7, ATL = -5, BAL = -5, BOS = -5, CWS = -6, CHC = -6, CIN = -5,
  CLE = -5, COL = -7, DET = -5, HOU = -6, KC = -6, LAD = -8, MIA = -5, MIL = -6,
  MIN = -6, NYY = -5, NYM = -5, ATH = -8, OAK = -8, PHI = -5, PIT = -5, SD = -8,
  SEA = -8, SF = -8, STL = -6, TB = -5, TEX = -6, TOR = -5, WSH = -5
)
g26_meta <- game_catchers |>
  filter(game_date >= as.Date("2026-01-01")) |>
  mutate(park_tz = unname(sc_tz[home_team]))

sched26 <- bind_rows(
  g26_meta |> transmute(game_pk, game_date, team_sc = home_team, tz = park_tz),
  g26_meta |> transmute(game_pk, game_date, team_sc = away_team, tz = park_tz)
) |>
  arrange(team_sc, game_date, game_pk) |>
  group_by(team_sc) |>
  mutate(
    gap_days = as.integer(game_date - lag(game_date)),
    dtz = ifelse(is.na(gap_days) | gap_days > 4L | is.na(tz) | is.na(lag(tz)), 0.0, tz - lag(tz)),
    e0 = ifelse(abs(dtz) <= 4.0 & dtz > 0, dtz, 0.0),
    g1 = as.integer(game_date - lag(game_date, 1L)),
    g2 = as.integer(game_date - lag(game_date, 2L)),
    east_lag_v3 = e0 +
      ifelse(!is.na(g1) & g1 %in% 1:2, (0.55^g1) * coalesce(lag(e0, 1L), 0.0), 0.0) +
      ifelse(!is.na(g2) & g2 %in% 1:2, (0.55^g2) * coalesce(lag(e0, 2L), 0.0), 0.0)
  ) |>
  ungroup() |>
  select(game_pk, team_sc, east_lag_v3)

df26 <- sim26 |>
  left_join(g26_meta |> select(game_pk, home_team, away_team, home_catcher, away_catcher), by = "game_pk") |>
  left_join(catcher_causal |> rename(home_catcher = catcher_id, home_csaa_v3 = csaa_eb_v3),
            by = c("game_date", "home_catcher")) |>
  left_join(catcher_causal |> rename(away_catcher = catcher_id, away_csaa_v3 = csaa_eb_v3),
            by = c("game_date", "away_catcher")) |>
  left_join(bp_causal |> rename(home_team = team_sc, home_bp_v3 = bp_lev_load_v3) |> select(game_date, home_team, home_bp_v3),
            by = c("game_date", "home_team")) |>
  left_join(bp_causal |> rename(away_team = team_sc, away_bp_v3 = bp_lev_load_v3) |> select(game_date, away_team, away_bp_v3),
            by = c("game_date", "away_team")) |>
  left_join(sched26 |> rename(home_team = team_sc, home_east_v3 = east_lag_v3), by = c("game_pk", "home_team")) |>
  left_join(sched26 |> rename(away_team = team_sc, away_east_v3 = east_lag_v3), by = c("game_pk", "away_team")) |>
  mutate(
    # ADR-081: 2026 ABS challenge attenuates catcher framing SD by 0.73x
    framing_eb_v3_diff     = 0.73 * (coalesce(home_csaa_v3, 0.0) - coalesce(away_csaa_v3, 0.0)),
    bp_lev_load_v3_diff    = coalesce(away_bp_v3, 0.0) - coalesce(home_bp_v3, 0.0),
    circadian_east_v3_diff = coalesce(away_east_v3, 0.0) - coalesce(home_east_v3, 0.0)
  )

# Fit 2015-2025 full selective-Ridge contextual coefficients to overlay onto Sim-v4 ADR-069 logit
mu_hist <- colMeans(df_all[, all_v3_cols])
sd_hist <- vapply(df_all[, all_v3_cols], stats::sd, numeric(1L))
sd_hist[sd_hist < 1e-8] <- 1.0
X_hist <- scale(as.matrix(df_all[, all_v3_cols]), center = mu_hist, scale = sd_hist)
u_dh <- sort(unique(df_all$game_date))
dh_fold <- setNames(as.integer(cut(seq_along(u_dh), breaks = 5L, labels = FALSE)), as.character(u_dh))
cv_hist_ctx <- glmnet::cv.glmnet(
  x = X_hist, y = as.numeric(df_all$home_win), family = "binomial", alpha = 0,
  lambda = 10^seq(1.0, -4.0, length.out = 60L),
  type.measure = "deviance", foldid = unname(dh_fold[as.character(df_all$game_date)]),
  standardize = FALSE, penalty.factor = c(rep(0.0, length(base_cols)), rep(1.0, length(v3_cols)))
)
b_hist <- as.numeric(stats::coef(cv_hist_ctx, s = "lambda.min"))
names(b_hist) <- c("(Intercept)", all_v3_cols)
b_ctx_only <- b_hist[v3_cols]

X26_ctx <- scale(as.matrix(df26[, v3_cols]), center = mu_hist[v3_cols], scale = sd_hist[v3_cols])
logit_sim26 <- stats::qlogis(pmin(pmax(df26$p_home_cal, 1e-5), 1 - 1e-5))
p26_base <- pmin(pmax(df26$p_home_cal, 1e-6), 1 - 1e-6)
p26_ov_abs <- pmin(pmax(stats::plogis(logit_sim26 + as.numeric(X26_ctx %*% b_ctx_only)), 1e-6), 1 - 1e-6)

# Also test unscaled framing (1.00x) vs ABS-scaled (0.73x)
X26_ctx_raw <- X26_ctx
X26_ctx_raw[, "framing_eb_v3_diff"] <- ((df26$framing_eb_v3_diff / 0.73) - mu_hist["framing_eb_v3_diff"]) / sd_hist["framing_eb_v3_diff"]
p26_ov_raw <- pmin(pmax(stats::plogis(logit_sim26 + as.numeric(X26_ctx_raw %*% b_ctx_only)), 1e-6), 1 - 1e-6)

d26_idx <- split(seq_len(nrow(df26)), df26$game_date)
n_d26 <- length(d26_idx)
ll26_base <- ll_vec(p26_base, df26$y_home_win)

boot26 <- function(p_cand, label) {
  ll_c <- ll_vec(p_cand, df26$y_home_win)
  br_c <- brier_vec(p_cand, df26$y_home_win)
  if (label == "SimV4_ADR069_Base") {
    return(tibble(model = label, n_games = nrow(df26), n_dates = n_d26,
                  logloss = mean(ll_c), brier = mean(br_c),
                  delta_ll_bps = 0.0, ci_lo_bps = 0.0, ci_hi_bps = 0.0, p_improve = NA_real_))
  }
  dv <- ll_c - ll26_base
  ds <- vapply(d26_idx, function(ii) sum(dv[ii]), numeric(1L))
  dn <- vapply(d26_idx, length, integer(1L))
  est <- 10000.0 * sum(ds) / sum(dn)
  bs <- replicate(n_boot, { ii <- sample.int(n_d26, n_d26, replace = TRUE); 10000.0 * sum(ds[ii]) / sum(dn[ii]) })
  tibble(model = label, n_games = nrow(df26), n_dates = n_d26,
         logloss = mean(ll_c), brier = mean(br_c),
         delta_ll_bps = est,
         ci_lo_bps = unname(stats::quantile(bs, 0.025)),
         ci_hi_bps = unname(stats::quantile(bs, 0.975)),
         p_improve = mean(bs < 0))
}

overlay26_tbl <- bind_rows(
  boot26(p26_base,   "SimV4_ADR069_Base"),
  boot26(p26_ov_raw, "SimV4 + RidgeCtx (1.00x Framing)"),
  boot26(p26_ov_abs, "SimV4 + RidgeCtx (0.73x ABS Framing)")
)
print(overlay26_tbl)

# Write Gold ZSTD Parquets
arrow::write_parquet(ablation_tbl,  file.path(out_proc, "exp085_ridge_ml_v3_ablation.parquet"),     compression = "zstd")
arrow::write_parquet(coef_tbl,      file.path(out_proc, "exp085_ridge_ml_v3_coefs.parquet"),        compression = "zstd")
arrow::write_parquet(overlay26_tbl, file.path(out_proc, "exp085_ridge_ml_v3_2026_overlay.parquet"), compression = "zstd")

# -----------------------------------------------------------------------------
# 7. Generate 3 Dark Cyber 4-Asset Figures (.png, .rds, .parquet, .html)
# -----------------------------------------------------------------------------
cat("[7/7] Generating 3 Dark Cyber 4-asset figures...\n")
theme_cyber <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.background  = element_rect(fill = "#090d16", color = NA),
      panel.background = element_rect(fill = "#111827", color = NA),
      panel.grid.major = element_line(color = "#1e293b", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      text             = element_text(color = "#e2e8f0"),
      axis.text        = element_text(color = "#94a3b8"),
      plot.title       = element_text(color = "#38bdf8", face = "bold", size = 14),
      plot.subtitle    = element_text(color = "#cbd5e1", size = 10.5),
      legend.background = element_rect(fill = "#111827", color = "#1e293b"),
      legend.key       = element_rect(fill = "#111827", color = NA)
    )
}

save_4assets <- function(p_gg, p_ly, df_dat, stem) {
  ggsave(file.path(out_mod, paste0(stem, ".png")), p_gg, width = 9.5, height = 5.4, dpi = 300, bg = "#090d16")
  saveRDS(p_gg, file.path(out_mod, paste0(stem, ".rds")))
  arrow::write_parquet(df_dat, file.path(out_mod, paste0(stem, ".parquet")), compression = "zstd")
  htmlwidgets::saveWidget(p_ly, file.path(out_mod, paste0(stem, ".html")), selfcontained = TRUE)
}

# Figure 1: OOS Delta LogLoss Ablation (2016-2025, 4,000-rep Date-Clustered CI)
fig1_df <- ablation_tbl |>
  filter(model != "M0_Base") |>
  mutate(
    model_lbl = factor(model, levels = rev(c("M0b_Base_Ridge", "M1_V2_GLM7", "M2_V3_GLM3", "M3_V3_RidgeAll", "M4_V3_RidgeCtx"))),
    status_col = ifelse(ci_hi_bps < 0, "Validated (< 0)", ifelse(delta_ll_bps < 0, "Directional (< 0)", "Worse (> 0)"))
  )
p1_gg <- ggplot(fig1_df, aes(x = delta_ll_bps, y = model_lbl, color = status_col)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lo_bps, xmax = ci_hi_bps), width = 0.22, linewidth = 1.1, orientation = "y") +
  geom_point(size = 4.0) +
  geom_text(aes(label = sprintf("%+.2f bps (P=%.2f)", delta_ll_bps, p_improve)),
            vjust = -1.2, size = 3.5, show.legend = FALSE) +
  scale_color_manual(values = c("Validated (< 0)" = "#10b981", "Directional (< 0)" = "#38bdf8", "Worse (> 0)" = "#f43f5e")) +
  labs(
    title = "EXP-085: Ridge Orthogonal Contextual Moneyline Ablation (2016-2025)",
    subtitle = sprintf("Pooled OOS n = %s games (%d dates) | Delta LogLoss vs M0_Base (negative = better)",
                       format(nrow(oos_preds), big.mark = ","), n_d),
    x = "Delta LogLoss vs M0_Base (bps, 95% date-clustered CI)", y = NULL, color = NULL
  ) +
  theme_cyber() + theme(legend.position = "bottom")

p1_ly <- plot_ly(fig1_df, x = ~delta_ll_bps, y = ~model, type = "scatter", mode = "markers",
                 error_x = list(type = "data", symmetric = FALSE,
                                array = fig1_df$ci_hi_bps - fig1_df$delta_ll_bps,
                                arrayminus = fig1_df$delta_ll_bps - fig1_df$ci_lo_bps,
                                color = "#38bdf8"),
                 marker = list(size = 11, color = "#38bdf8"),
                 hovertemplate = "%{y}<br>Delta LL: %{x:.2f} bps<extra></extra>") |>
  layout(paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
         title = "EXP-085: OOS Delta LogLoss vs M0_Base (bps)",
         xaxis = list(title = "Delta LogLoss (bps)", zerolinecolor = "#94a3b8", gridcolor = "#1e293b"),
         yaxis = list(title = "", gridcolor = "#1e293b"))
save_4assets(p1_gg, p1_ly, fig1_df, "fig_85_ridge_ablation_delta")

# Figure 2: GLM vs Selective Ridge Standardized Coefficient Shrinkage across Seasons
fig2_df <- coef_tbl |>
  select(season, beta_framing_glm, beta_bp_glm, beta_east_glm,
         beta_framing_ridge, beta_bp_ridge, beta_east_ridge) |>
  pivot_longer(-season, names_to = "key", values_to = "beta") |>
  mutate(
    estimator = ifelse(grepl("_glm$", key), "Unpenalized GLM", "Selective Ridge (CV)"),
    composite = case_when(
      grepl("framing", key) ~ "1. EB Framing (180d)",
      grepl("bp", key)      ~ "2. Leverage BP Load (3d)",
      TRUE                  ~ "3. Eastward Jetlag (Song 2017)"
    )
  )
p2_gg <- ggplot(fig2_df, aes(x = season, y = beta, color = estimator, linetype = estimator)) +
  geom_hline(yintercept = 0, linetype = "dotted", color = "#64748b") +
  geom_line(linewidth = 1.0) +
  geom_point(size = 2.4) +
  facet_wrap(~ composite, scales = "free_y") +
  scale_color_manual(values = c("Unpenalized GLM" = "#f59e0b", "Selective Ridge (CV)" = "#38bdf8")) +
  labs(
    title = "EXP-085: Expanding-Window Coefficient Shrinkage (Unpenalized GLM vs Selective Ridge)",
    subtitle = sprintf("Max pairwise |r| cut from %.3f (7 raw v2 diffs) to %.3f (3 orthogonal v3 composites)", max_r_v2, max_r_v3),
    x = "OOS Evaluation Season", y = "Standardized Log-Odds Beta", color = NULL, linetype = NULL
  ) +
  theme_cyber() + theme(legend.position = "bottom")

p2_ly <- plot_ly(fig2_df |> filter(estimator == "Selective Ridge (CV)"),
                 x = ~season, y = ~beta, color = ~composite, type = "scatter", mode = "lines+markers",
                 hovertemplate = "%{fullData.name}<br>Season %{x}: beta=%{y:.4f}<extra></extra>") |>
  layout(paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
         title = "Selective Ridge Standardized Betas by Season",
         xaxis = list(title = "Season", gridcolor = "#1e293b"),
         yaxis = list(title = "Standardized Log-Odds Beta", gridcolor = "#1e293b"))
save_4assets(p2_gg, p2_ly, fig2_df, "fig_85_composite_collinearity_and_shrinkage")

# Figure 3: Per-Season Delta LogLoss Stability (v2 GLM7 vs M3 All-9 Ridge vs M4 Selective Ridge)
fig3_df <- season_tbl |>
  pivot_longer(c(delta_v2_glm7_bps, delta_v3_ridge_all_bps, delta_v3_ridge_ctx_bps),
               names_to = "spec", values_to = "delta_bps") |>
  mutate(spec_lbl = case_when(
    spec == "delta_v2_glm7_bps"      ~ "M1: v2 7-Diff GLM",
    spec == "delta_v3_ridge_all_bps" ~ "M3: v3 All-9 Ridge",
    TRUE                             ~ "M4: v3 Selective Ridge"
  ))

p3_gg <- ggplot(fig3_df, aes(x = factor(season), y = delta_bps, fill = spec_lbl)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8") +
  geom_col(position = position_dodge(width = 0.78), width = 0.70) +
  scale_fill_manual(values = c("M1: v2 7-Diff GLM" = "#f43f5e",
                               "M3: v3 All-9 Ridge" = "#38bdf8",
                               "M4: v3 Selective Ridge" = "#10b981")) +
  labs(
    title = "EXP-085: Year-by-Year OOS Delta LogLoss vs M0_Base (2016-2025)",
    subtitle = "M3 (All-9 Ridge) vs M4 (Selective Context Ridge) vs M1 (7-Diff GLM) — negative = better",
    x = "Season", y = "Delta LogLoss vs M0_Base (bps)", fill = NULL
  ) +
  theme_cyber() + theme(legend.position = "bottom")

p3_ly <- plot_ly(fig3_df, x = ~factor(season), y = ~delta_bps, color = ~spec_lbl, type = "bar",
                 colors = c("#f43f5e", "#38bdf8", "#10b981"),
                 hovertemplate = "%{fullData.name}<br>Season %{x}: %{y:+.2f} bps<extra></extra>") |>
  layout(barmode = "group", paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
         title = "Season-by-Season OOS Delta LogLoss (bps)",
         xaxis = list(title = "Season", gridcolor = "#1e293b"),
         yaxis = list(title = "Delta LogLoss (bps)", gridcolor = "#1e293b"))
save_4assets(p3_gg, p3_ly, fig3_df, "fig_85_season_stability_and_2026_abs")

# Save JSON summary
summary_obj <- list(
  experiment = "EXP-085-RIDGE-MONEYLINE-V3",
  mode = mode_label,
  n_boot = n_boot,
  max_r_v2 = max_r_v2,
  max_r_v3 = max_r_v3,
  ablation = ablation_tbl,
  season_stability = season_tbl,
  overlay_2026 = overlay26_tbl,
  final_hist_betas = as.list(b_ctx_only)
)
jsonlite::write_json(summary_obj, file.path(out_mod, "exp085_summary.json"), auto_unbox = TRUE, pretty = TRUE)
cat("=== EXP-085 COMPLETE ===\n")
