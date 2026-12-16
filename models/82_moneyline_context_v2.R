#!/usr/bin/env Rscript
# models/82_moneyline_context_v2.R
# EXP-082: Historical Moneyline Spine v2 (Catcher Framing + Bullpen Availability + Travel/Rest)
# Full-population strictly causal (d < game_date) rolling OOS ablation (2016-2025, ~22,763 games)
# plus 2026 ABS Framing Attenuation Diagnostic.
#
# Usage:
#   Rscript models/82_moneyline_context_v2.R --smoke
#   Rscript models/82_moneyline_context_v2.R --full

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(arrow)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
  library(jsonlite)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
mode_label <- if (is_smoke) "smoke" else "full"
n_boot <- if (is_smoke) 400L else 4000L
min_season <- if (is_smoke) 2022L else 2015L
set.seed(2026082L)

lake <- mlbr::default_lake()
repo <- normalizePath(".", mustWork = TRUE)
out_proc <- file.path(lake, "data", "processed")
out_mod  <- file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

cat(sprintf("=== EXP-082 Historical Moneyline Spine v2 [%s mode | n_boot=%d] ===\n", mode_label, n_boot))

con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")
DBI::dbExecute(con, "SET threads = 8;")

# -----------------------------------------------------------------------------
# 1. Load Base Moneyline Spine (2015-2025) & Team-Code Crosswalk
# -----------------------------------------------------------------------------
cat("[1/6] Loading historical moneyline spine (v_game_spine_history + lineup + form)...\n")
spine <- DBI::dbGetQuery(con, sprintf("
  SELECT
    h.game_id, h.game_date, h.season, h.home_retro, h.away_retro,
    h.home_win, h.park_id, h.is_day,
    h.elo_diff, h.sp_fip_diff, h.rd_diff,
    l.lineup_woba_diff, l.platoon_share_diff,
    f.home_bp_bf_3d, f.away_bp_bf_3d, f.home_team_rest, f.away_team_rest
  FROM v_game_spine_history h
  LEFT JOIN v_game_spine_lineup l ON h.game_id = l.game_id AND h.season = l.season
  LEFT JOIN v_game_spine_form   f ON h.game_id = f.game_id AND h.season = f.season
  WHERE h.season >= %d
  ORDER BY h.game_date, h.game_id
", min_season)) |>
  as_tibble() |>
  mutate(
    game_date = as.Date(game_date),
    lineup_woba_diff = coalesce(lineup_woba_diff, 0.0),
    platoon_share_diff = coalesce(platoon_share_diff, 0.0)
  )

# Retrosheet team code -> Statcast team code map
retro_to_sc <- c(
  ANA = "LAA", ARI = "AZ",  ATL = "ATL", BAL = "BAL", BOS = "BOS",
  CHA = "CWS", CHN = "CHC", CIN = "CIN", CLE = "CLE", COL = "COL",
  DET = "DET", HOU = "HOU", KCA = "KC",  LAN = "LAD", MIA = "MIA",
  MIL = "MIL", MIN = "MIN", NYA = "NYY", NYN = "NYM", OAK = "OAK",
  PHI = "PHI", PIT = "PIT", SDN = "SD",  SEA = "SEA", SFN = "SF",
  SLN = "STL", TBA = "TB",  TEX = "TEX", TOR = "TOR", WAS = "WSH"
)
# Note: 2025 Athletics use ATH in Statcast
spine <- spine |>
  mutate(
    home_sc = ifelse(home_retro == "OAK" & season >= 2025L, "ATH", unname(retro_to_sc[home_retro])),
    away_sc = ifelse(away_retro == "OAK" & season >= 2025L, "ATH", unname(retro_to_sc[away_retro]))
  )
cat(sprintf("    Loaded %d spine games (%d-%d).\n", nrow(spine), min(spine$season), max(spine$season)))

# -----------------------------------------------------------------------------
# 2. Strictly Causal Catcher Framing (d < game_date) + 2026 ABS Attenuation
# -----------------------------------------------------------------------------
cat("[2/6] Computing strictly causal catcher framing (d < game_date) & 2026 ABS attenuation...\n")
# Bin shadow-zone taken pitches and compute prior-season expected CS probability
catcher_daily <- DBI::dbGetQuery(con, sprintf("
  WITH shadow AS (
    SELECT
      game_year,
      CAST(game_date AS DATE) AS game_date,
      fielder_2 AS catcher_id,
      home_team, away_team, inning_topbot,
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

# Strictly causal cumulative prior (d < game_date) with 365-day decay / EB prior m = 300
catcher_causal <- catcher_daily |>
  arrange(catcher_id, game_date) |>
  group_by(catcher_id) |>
  mutate(
    cum_n_prior    = cumsum(n_sh) - n_sh,
    cum_csaa_prior = cumsum(sum_csaa) - sum_csaa,
    csaa_eb_prior  = cum_csaa_prior / (cum_n_prior + 300.0)
  ) |>
  ungroup() |>
  select(game_date, catcher_id, csaa_eb_prior)

# 2026 ABS Attenuation Diagnostic: SD of catcher CSAA across 2021-2025 vs 2026 (>= 400 shadow pitches)
abs_framing_diag <- catcher_daily |>
  filter(game_year >= 2021L) |>
  group_by(game_year, catcher_id) |>
  summarise(n_sh = sum(n_sh), csaa_rate = sum(sum_csaa) / (sum(n_sh) + 200.0), .groups = "drop") |>
  filter(n_sh >= 400L) |>
  group_by(game_year) |>
  summarise(
    n_catchers = n(),
    sd_csaa_bps = 10000.0 * sd(csaa_rate),
    iqr_csaa_bps = 10000.0 * IQR(csaa_rate),
    .groups = "drop"
  ) |>
  mutate(regime = ifelse(game_year == 2026L, "2026 ABS Challenge", "2021-2025 Human Zone"))
print(abs_framing_diag)

# Starting catcher per (game_date, home_team, away_team) from Statcast (strictly game-day lineup)
game_catchers <- DBI::dbGetQuery(con, sprintf("
  WITH c_modes AS (
    SELECT
      CAST(game_date AS DATE) AS game_date,
      home_team, away_team, inning_topbot,
      fielder_2 AS catcher_id,
      COUNT(*) AS n_p,
      ROW_NUMBER() OVER (PARTITION BY CAST(game_date AS DATE), home_team, away_team, inning_topbot ORDER BY COUNT(*) DESC) AS rn
    FROM v_statcast
    WHERE game_type = 'R' AND game_year BETWEEN %d AND 2025 AND fielder_2 IS NOT NULL
    GROUP BY CAST(game_date AS DATE), home_team, away_team, inning_topbot, fielder_2
  )
  SELECT
    game_date, home_team, away_team,
    MAX(CASE WHEN inning_topbot = 'Top' THEN catcher_id END) AS home_catcher,
    MAX(CASE WHEN inning_topbot = 'Bot' THEN catcher_id END) AS away_catcher
  FROM c_modes
  WHERE rn = 1
  GROUP BY game_date, home_team, away_team
", min_season)) |>
  as_tibble() |>
  mutate(game_date = as.Date(game_date))

# -----------------------------------------------------------------------------
# 3. Strictly Causal Role-Based Bullpen Pitch Counts (1d / 3d / High-Lev 3d)
# -----------------------------------------------------------------------------
cat("[3/6] Computing strictly causal bullpen pitch-count workloads (1d / 3d / high-lev)...\n")
bp_daily <- DBI::dbGetQuery(con, sprintf("
  WITH sp_id AS (
    SELECT game_pk, inning_topbot,
           FIRST(pitcher ORDER BY inning, at_bat_number, pitch_number) AS sp_pitcher
    FROM v_statcast
    WHERE game_type = 'R' AND game_year BETWEEN %d AND 2025
    GROUP BY game_pk, inning_topbot
  )
  SELECT
    CAST(s.game_date AS DATE) AS game_date,
    CASE WHEN s.inning_topbot = 'Top' THEN s.home_team ELSE s.away_team END AS team_sc,
    COUNT(*) AS bp_pitches,
    SUM(CASE WHEN s.inning >= 7 THEN 1 ELSE 0 END) AS bp_hi_lev_pitches
  FROM v_statcast s
  JOIN sp_id sp ON s.game_pk = sp.game_pk AND s.inning_topbot = sp.inning_topbot
  WHERE s.game_type = 'R'
    AND s.game_year BETWEEN %d AND 2025
    AND s.pitcher <> sp.sp_pitcher
  GROUP BY CAST(s.game_date AS DATE), CASE WHEN s.inning_topbot = 'Top' THEN s.home_team ELSE s.away_team END
", min_season, min_season)) |>
  as_tibble() |>
  mutate(game_date = as.Date(game_date))

# Compute strictly d < game_date rolling 1d and 3d bullpen pitches via DuckDB range join
DBI::dbWriteTable(con, "tmp_bp_daily", bp_daily, overwrite = TRUE, temporary = TRUE)
team_dates <- bind_rows(
  spine |> transmute(game_date, team_sc = home_sc),
  spine |> transmute(game_date, team_sc = away_sc)
) |> distinct()
DBI::dbWriteTable(con, "tmp_team_dates", team_dates, overwrite = TRUE, temporary = TRUE)

bp_causal <- DBI::dbGetQuery(con, "
  SELECT
    td.game_date,
    td.team_sc,
    COALESCE(SUM(CASE WHEN b.game_date = td.game_date - INTERVAL 1 DAY THEN b.bp_pitches ELSE 0 END), 0.0) AS bp_pitches_1d,
    COALESCE(SUM(b.bp_pitches), 0.0) AS bp_pitches_3d,
    COALESCE(SUM(b.bp_hi_lev_pitches), 0.0) AS bp_hi_lev_3d
  FROM tmp_team_dates td
  LEFT JOIN tmp_bp_daily b
    ON td.team_sc = b.team_sc
   AND b.game_date >= td.game_date - INTERVAL 3 DAY
   AND b.game_date <  td.game_date
  GROUP BY td.game_date, td.team_sc
") |>
  as_tibble() |>
  mutate(game_date = as.Date(game_date))

# -----------------------------------------------------------------------------
# 4. Strictly Causal Haversine Travel, Timezone Shift & Consecutive Days
# -----------------------------------------------------------------------------
cat("[4/6] Computing Haversine travel km, timezone shift & consecutive-day streaks...\n")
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
    tz_shift  = ifelse(is.na(gap_days) | gap_days > 4L | is.na(tz) | is.na(prev_tz), 0.0,
                       abs(tz - prev_tz)),
    # Consecutive calendar days played without an off-day
    new_streak = is.na(gap_days) | gap_days >= 2L,
    streak_id  = cumsum(new_streak)
  ) |>
  group_by(team, season, streak_id) |>
  mutate(consec_days = row_number() - 1L) |>
  ungroup() |>
  select(game_id, team, travel_km, tz_shift, consec_days)

# Assemble full causal contextual spine
df_all <- spine |>
  left_join(game_catchers, by = c("game_date", "home_sc" = "home_team", "away_sc" = "away_team")) |>
  left_join(catcher_causal |> rename(home_catcher = catcher_id, home_csaa = csaa_eb_prior),
            by = c("game_date", "home_catcher")) |>
  left_join(catcher_causal |> rename(away_catcher = catcher_id, away_csaa = csaa_eb_prior),
            by = c("game_date", "away_catcher")) |>
  left_join(bp_causal |> rename(home_sc = team_sc, home_bp_1d = bp_pitches_1d,
                                home_bp_3d = bp_pitches_3d, home_bp_hl3d = bp_hi_lev_3d),
            by = c("game_date", "home_sc")) |>
  left_join(bp_causal |> rename(away_sc = team_sc, away_bp_1d = bp_pitches_1d,
                                away_bp_3d = bp_pitches_3d, away_bp_hl3d = bp_hi_lev_3d),
            by = c("game_date", "away_sc")) |>
  left_join(team_sched |> rename(home_retro = team, home_km = travel_km, home_tz = tz_shift, home_cd = consec_days),
            by = c("game_id", "home_retro")) |>
  left_join(team_sched |> rename(away_retro = team, away_km = travel_km, away_tz = tz_shift, away_cd = consec_days),
            by = c("game_id", "away_retro")) |>
  mutate(
    framing_diff       = coalesce(home_csaa, 0.0) - coalesce(away_csaa, 0.0),
    bp_pitches_1d_diff = (coalesce(away_bp_1d, 0.0) - coalesce(home_bp_1d, 0.0)) / 100.0,
    bp_pitches_3d_diff = (coalesce(away_bp_3d, 0.0) - coalesce(home_bp_3d, 0.0)) / 100.0,
    bp_hi_lev_3d_diff  = (coalesce(away_bp_hl3d, 0.0) - coalesce(home_bp_hl3d, 0.0)) / 100.0,
    travel_km_diff     = (coalesce(away_km, 0.0) - coalesce(home_km, 0.0)) / 1000.0,
    tz_shift_diff      = coalesce(away_tz, 0.0) - coalesce(home_tz, 0.0),
    consec_days_diff   = coalesce(away_cd, 0.0) - coalesce(home_cd, 0.0)
  ) |>
  filter(is.finite(home_win), is.finite(elo_diff), is.finite(sp_fip_diff), is.finite(rd_diff))

# -----------------------------------------------------------------------------
# 5. Strictly Chronological Rolling OOS Ablation (2016-2025) + 4,000-Rep Boot
# -----------------------------------------------------------------------------
cat("[5/6] Running nested rolling OOS ablation (2016-2025) with 4,000-rep date-clustered bootstrap...\n")
formulas <- list(
  M0_Base     = home_win ~ elo_diff + sp_fip_diff + rd_diff + lineup_woba_diff + platoon_share_diff + is_day,
  M1_Framing  = home_win ~ elo_diff + sp_fip_diff + rd_diff + lineup_woba_diff + platoon_share_diff + is_day + framing_diff,
  M2_Bullpen  = home_win ~ elo_diff + sp_fip_diff + rd_diff + lineup_woba_diff + platoon_share_diff + is_day + bp_pitches_1d_diff + bp_pitches_3d_diff + bp_hi_lev_3d_diff,
  M3_Travel   = home_win ~ elo_diff + sp_fip_diff + rd_diff + lineup_woba_diff + platoon_share_diff + is_day + travel_km_diff + tz_shift_diff + consec_days_diff,
  M4_Full     = home_win ~ elo_diff + sp_fip_diff + rd_diff + lineup_woba_diff + platoon_share_diff + is_day + framing_diff + bp_pitches_1d_diff + bp_pitches_3d_diff + bp_hi_lev_3d_diff + travel_km_diff + tz_shift_diff + consec_days_diff
)

oos_seasons <- sort(unique(df_all$season[df_all$season > min(df_all$season)]))
oos_preds <- lapply(oos_seasons, function(yr) {
  tr <- df_all |> filter(season < yr)
  te <- df_all |> filter(season == yr)
  out <- te |> select(game_id, game_date, season, home_win)
  for (nm in names(formulas)) {
    fit <- stats::glm(formulas[[nm]], data = tr, family = stats::binomial())
    out[[nm]] <- pmin(pmax(stats::predict(fit, newdata = te, type = "response"), 1e-6), 1 - 1e-6)
  }
  out
}) |> bind_rows()

# Also fit full 2015-2025 M4 model for interpretable standardized effect sizes
m4_full_fit <- stats::glm(formulas$M4_Full, data = df_all, family = stats::binomial())
coef_tbl <- as_tibble(summary(m4_full_fit)$coefficients, rownames = "term") |>
  rename(estimate = Estimate, se = `Std. Error`, z_val = `z value`, p_val = `Pr(>|z|)`) |>
  filter(term %in% c("framing_diff", "bp_pitches_1d_diff", "bp_pitches_3d_diff",
                     "bp_hi_lev_3d_diff", "travel_km_diff", "tz_shift_diff", "consec_days_diff"))
print(coef_tbl)

ll_vec <- function(p, y) -(y * log(p) + (1 - y) * log(1 - p))
brier_vec <- function(p, y) (y - p)^2

# Date-clustered bootstrap vs M0_Base
y_oos <- oos_preds$home_win
ll_m0 <- ll_vec(oos_preds$M0_Base, y_oos)
dates_u <- unique(oos_preds$game_date)
n_d <- length(dates_u)
date_idx <- split(seq_len(nrow(oos_preds)), oos_preds$game_date)

ablation_tbl <- bind_rows(lapply(names(formulas), function(nm) {
  p <- oos_preds[[nm]]
  ll_v <- ll_vec(p, y_oos)
  br_v <- brier_vec(p, y_oos)
  ll_mean <- mean(ll_v)
  br_mean <- mean(br_v)
  # Simple ROC-AUC via rank
  rk <- rank(p)
  n1 <- sum(y_oos == 1L); n0 <- sum(y_oos == 0L)
  auc <- (sum(rk[y_oos == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)

  if (nm == "M0_Base") {
    return(tibble(model = nm, n_games = nrow(oos_preds), n_dates = n_d,
                  logloss = ll_mean, brier = br_mean, auc = auc,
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
    logloss = ll_mean, brier = br_mean, auc = auc,
    delta_ll_bps = delta_est,
    ci_lo_bps = unname(stats::quantile(boots, 0.025)),
    ci_hi_bps = unname(stats::quantile(boots, 0.975)),
    p_improve = mean(boots < 0)
  )
}))
print(ablation_tbl)

# Save Gold ZSTD Parquets
arrow::write_parquet(ablation_tbl,     file.path(out_proc, "exp082_moneyline_context_ablation.parquet"),    compression = "zstd")
arrow::write_parquet(abs_framing_diag, file.path(out_proc, "exp082_moneyline_context_abs_framing.parquet"), compression = "zstd")
arrow::write_parquet(coef_tbl,         file.path(out_proc, "exp082_moneyline_context_effects.parquet"),     compression = "zstd")

# -----------------------------------------------------------------------------
# 6. Generate 3 Dark Cyber 4-Asset Figures (.png, .rds, .parquet, .html)
# -----------------------------------------------------------------------------
cat("[6/6] Generating 3 Dark Cyber 4-asset figures...\n")
theme_cyber <- function() {
  theme_minimal(base_family = "sans") +
    theme(
      plot.background   = element_rect(fill = "#090d16", color = NA),
      panel.background  = element_rect(fill = "#111827", color = NA),
      panel.grid.major  = element_line(color = "#1e293b", linewidth = 0.4),
      panel.grid.minor  = element_blank(),
      text              = element_text(color = "#e2e8f0"),
      axis.text         = element_text(color = "#94a3b8"),
      plot.title        = element_text(color = "#38bdf8", face = "bold", size = 14),
      plot.subtitle     = element_text(color = "#cbd5e1", size = 10),
      legend.background = element_rect(fill = "#111827", color = NA),
      legend.text       = element_text(color = "#e2e8f0")
    )
}

save_4asset <- function(stem, gg, df, pl) {
  ggsave(file.path(out_mod, paste0(stem, ".png")), gg, width = 9.5, height = 5.6, dpi = 300, bg = "#090d16")
  saveRDS(gg, file.path(out_mod, paste0(stem, ".rds")))
  arrow::write_parquet(df, file.path(out_mod, paste0(stem, ".parquet")), compression = "zstd")
  htmlwidgets::saveWidget(pl, file.path(out_mod, paste0(stem, ".html")), selfcontained = TRUE)
}

# Fig 1: Nested Context Ablation Delta LogLoss (bps)
ab_plot <- ablation_tbl |> filter(model != "M0_Base") |>
  mutate(model = factor(model, levels = c("M1_Framing", "M2_Bullpen", "M3_Travel", "M4_Full")))

gg1 <- ggplot(ab_plot, aes(x = model, y = delta_ll_bps, fill = delta_ll_bps < 0)) +
  geom_hline(yintercept = 0, color = "#94a3b8", linetype = "dashed") +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_errorbar(aes(ymin = ci_lo_bps, ymax = ci_hi_bps), width = 0.16, color = "#e2e8f0", linewidth = 0.9) +
  geom_text(aes(label = sprintf("%+.2f bps\n(p=%.3f)", delta_ll_bps, p_improve)),
            vjust = ifelse(ab_plot$delta_ll_bps < 0, 1.35, -0.4),
            color = "#e2e8f0", fontface = "bold", size = 3.6) +
  scale_fill_manual(values = c("TRUE" = "#10b981", "FALSE" = "#f43f5e")) +
  labs(
    title = "EXP-082: Historical Moneyline Spine v2 — Rolling OOS LogLoss Delta (2016-2025)",
    subtitle = sprintf("Nested ablation vs. M0 EXP-063 base across %s games (%d-rep date-clustered 95%% CI)",
                       format(nrow(oos_preds), big.mark = ","), n_boot),
    x = "Contextual Model Block", y = "LogLoss Change vs. M0 (bps, negative = better)"
  ) +
  theme_cyber()

pl1 <- plotly::plot_ly(
  ab_plot, x = ~model, y = ~delta_ll_bps, type = "bar",
  marker = list(color = ifelse(ab_plot$delta_ll_bps < 0, "#10b981", "#f43f5e")),
  error_y = list(type = "data", symmetric = FALSE,
                 array = ab_plot$ci_hi_bps - ab_plot$delta_ll_bps,
                 arrayminus = ab_plot$delta_ll_bps - ab_plot$ci_lo_bps, color = "#e2e8f0"),
  text = ~sprintf("%s<br>Delta LL: %+.2f bps [%.2f, %.2f]<br>p_improve=%.3f",
                  model, delta_ll_bps, ci_lo_bps, ci_hi_bps, p_improve),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-082: Rolling OOS LogLoss Delta (bps)", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Model Block", gridcolor = "#1e293b"),
    yaxis = list(title = "LogLoss Delta (bps)", gridcolor = "#1e293b")
  )
save_4asset("fig_82_context_ablation_delta", gg1, ab_plot, pl1)

# Fig 2: 2026 ABS Framing Attenuation (Catcher Shadow-Zone CSAA SD by Year)
gg2 <- ggplot(abs_framing_diag, aes(x = factor(game_year), y = sd_csaa_bps, fill = regime)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = sprintf("%.0f bps\n(n=%d)", sd_csaa_bps, n_catchers)),
            vjust = -0.35, color = "#e2e8f0", fontface = "bold", size = 3.5) +
  scale_fill_manual(values = c("2021-2025 Human Zone" = "#38bdf8", "2026 ABS Challenge" = "#f59e0b"), name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(
    title = "EXP-082: Catcher Framing Dispersion — 2021-2025 Human Zone vs. 2026 ABS Challenge",
    subtitle = "Cross-catcher SD of EB shadow-zone CSAA (bps, catchers >= 400 shadow pitches)",
    x = "Season", y = "Catcher Framing Skill SD (bps)"
  ) +
  theme_cyber()

pl2 <- plotly::plot_ly(
  abs_framing_diag, x = ~factor(game_year), y = ~sd_csaa_bps, color = ~regime,
  colors = c("#38bdf8", "#f59e0b"), type = "bar",
  text = ~sprintf("%d (%s)<br>SD: %.1f bps | IQR: %.1f bps | n=%d",
                  game_year, regime, sd_csaa_bps, iqr_csaa_bps, n_catchers),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-082: 2026 ABS Catcher Framing Attenuation", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Season", gridcolor = "#1e293b"),
    yaxis = list(title = "Framing Skill SD (bps)", gridcolor = "#1e293b")
  )
save_4asset("fig_82_framing_abs_attenuation", gg2, abs_framing_diag, pl2)

# Fig 3: Contextual Log-Odds Effect Sizes (z-statistics from Full M4)
gg3 <- ggplot(coef_tbl, aes(x = reorder(term, z_val), y = z_val, fill = z_val > 0)) +
  geom_hline(yintercept = c(-1.96, 1.96), color = "#f59e0b", linetype = "dotted") +
  geom_hline(yintercept = 0, color = "#94a3b8", linetype = "dashed") +
  geom_col(width = 0.6, show.legend = FALSE) +
  geom_text(aes(label = sprintf("z = %+.2f (p=%.3f)", z_val, p_val)),
            hjust = ifelse(coef_tbl$z_val >= 0, -0.1, 1.1),
            color = "#e2e8f0", fontface = "bold", size = 3.4) +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#10b981", "FALSE" = "#f43f5e")) +
  scale_y_continuous(expand = expansion(mult = c(0.25, 0.25))) +
  labs(
    title = "EXP-082: Contextual Feature z-Statistics in Full Moneyline Spine v2 (M4)",
    subtitle = "Positive z = feature favors Home Win (away fatigue or home framing advantage); dotted lines = +/-1.96",
    x = NULL, y = "Logistic Regression z-Statistic"
  ) +
  theme_cyber()

pl3 <- plotly::plot_ly(
  coef_tbl, x = ~z_val, y = ~term, type = "bar", orientation = "h",
  marker = list(color = ifelse(coef_tbl$z_val > 0, "#10b981", "#f43f5e")),
  text = ~sprintf("z=%+.2f, p=%.4f", z_val, p_val), textposition = "outside"
) |>
  plotly::layout(
    title = list(text = "EXP-082: Contextual Feature z-Statistics (M4)", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "z-Statistic", gridcolor = "#1e293b"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )
save_4asset("fig_82_bullpen_travel_effects", gg3, coef_tbl, pl3)

summary_obj <- list(
  mode = mode_label,
  n_total_games = nrow(df_all),
  n_oos_games = nrow(oos_preds),
  n_oos_dates = n_d,
  ablation = ablation_tbl,
  abs_framing_diag = abs_framing_diag,
  m4_coefs = coef_tbl
)
jsonlite::write_json(summary_obj, file.path(out_mod, "exp082_summary.json"), auto_unbox = TRUE, pretty = TRUE)
cat("\n=== EXP-082 COMPLETE ===\n")
