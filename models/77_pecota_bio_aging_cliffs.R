#!/usr/bin/env Rscript
# ==============================================================================
# EXP-077 (PECOTA-Bio): Biomechanics-Conditioned Aging & Performance-Cliff
#                       Prediction (Cohort A Pitchers 2020-2026;
#                       Cohort B Hitters 2023-2026)
#
# Spec: specs/77_pecota_bio_aging_cliffs.md
#
# Usage:
#   Rscript models/77_pecota_bio_aging_cliffs.R --smoke
#   Rscript models/77_pecota_bio_aging_cliffs.R --full
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(glmnet)
  library(pROC)
  library(ggplot2)
  library(patchwork)
  library(plotly)
  library(htmlwidgets)
  library(scales)
})

t0_start <- proc.time()[["elapsed"]]
args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args

repo <- normalizePath(".")
lake <- mlbr::default_lake()

out_dir <- if (is_smoke) file.path(tempdir(), "exp077_smoke") else file.path(lake, "data", "processed")
fig_dir <- if (is_smoke) out_dir else file.path(repo, "models")
site_asset_dir <- if (is_smoke) out_dir else file.path(repo, "site", "assets")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(site_asset_dir, showWarnings = FALSE, recursive = TRUE)

N_BOOT <- if (is_smoke) 120L else 4000L
SEED_BOOT <- 2026077L
LAMBDA_GRID <- 10^seq(2, -4, length.out = 60)

cat(sprintf("=== EXP-077 PECOTA-Bio (%s | N_BOOT=%d) ===\n",
            if (is_smoke) "SMOKE" else "FULL", N_BOOT))

# ==============================================================================
# 1. DuckDB Full-Population Aggregation (Strictly Causal Season Tables)
# ==============================================================================
con <- mlbr::lake_duckdb()
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")

min_statcast_year <- if (is_smoke) 2022L else 2018L

cat("-> Querying pitcher season aggregates (Statcast + Biomechanics + PitchNet v2.1)...\n")
pitcher_sql <- sprintf("
WITH sf_p AS (
  SELECT
    pitcher AS mlbam_id,
    game_year,
    COUNT(*) AS n_pitches,
    COUNT(DISTINCT game_pk) AS n_games,
    COUNT(*) FILTER (WHERE events IS NOT NULL AND events != 'truncated_pa') AS bf,
    COUNT(*) FILTER (WHERE events IN ('strikeout', 'strikeout_double_play')) AS k,
    COUNT(*) FILTER (WHERE events IN ('walk', 'intent_walk')) AS bb,
    COUNT(*) FILTER (WHERE events = 'hit_by_pitch') AS hbp,
    COUNT(*) FILTER (WHERE events = 'home_run') AS hr,
    SUM(CASE
      WHEN events IN ('strikeout','field_out','force_out','sac_fly','sac_bunt','fielders_choice_out') THEN 1
      WHEN events IN ('grounded_into_double_play','double_play','strikeout_double_play','sac_fly_double_play','sac_bunt_double_play') THEN 2
      WHEN events = 'triple_play' THEN 3
      ELSE 0
    END) AS outs,
    COUNT(*) FILTER (WHERE pitch_type IN ('FF','SI','FC') AND release_speed IS NOT NULL) AS n_ff,
    AVG(release_speed) FILTER (WHERE pitch_type IN ('FF','SI','FC')) AS v_ff,
    AVG(release_speed) FILTER (WHERE pitch_type IN ('FF','SI','FC') AND EXTRACT(MONTH FROM game_date) <= 6) AS v_ff_h1,
    AVG(release_speed) FILTER (WHERE pitch_type IN ('FF','SI','FC') AND EXTRACT(MONTH FROM game_date) >= 7) AS v_ff_h2,
    AVG(release_extension) FILTER (WHERE pitch_type IN ('FF','SI','FC')) AS ext_ff,
    AVG(release_spin_rate) FILTER (WHERE pitch_type IN ('FF','SI','FC')) AS spin_ff
  FROM v_statcast_features
  WHERE game_year >= %d AND game_year <= 2026 AND game_type = 'R'
  GROUP BY 1, 2
),
sb_p AS (
  SELECT
    sb.pitcher AS mlbam_id,
    sb.game_year,
    AVG(sb.arm_angle) AS arm_angle,
    STDDEV_SAMP(sb.arm_angle) AS arm_angle_sd,
    AVG(sb.ivb_above_slot) FILTER (WHERE sb.pitch_type IN ('FF','SI','FC')) AS ivb_above_slot
  FROM v_statcast_biomechanics sb
  INNER JOIN v_statcast_features sf
    ON sb.game_pk = sf.game_pk
   AND sb.at_bat_number = sf.at_bat_number
   AND sb.pitch_number = sf.pitch_number
   AND sb.game_year = sf.game_year
  WHERE sb.game_year >= 2020 AND sb.game_year <= 2026 AND sf.game_type = 'R'
  GROUP BY 1, 2
),
pn_p AS (
  SELECT
    pitcher AS mlbam_id,
    game_year,
    AVG(pn21_p_swing * pn21_p_whiff + (1.0 - pn21_p_swing) * pn21_p_cs) AS pn21_csw,
    AVG(pn21_p_k) AS pn21_p_k,
    AVG(pn21_ewoba_bip) AS pn21_ewoba_bip,
    AVG(pn21_next_entropy) AS pn21_next_entropy
  FROM v_statcast_pitchnet_v21
  WHERE game_year >= 2020 AND game_year <= 2026 AND game_type = 'R'
  GROUP BY 1, 2
),
bio AS (
  SELECT
    key_mlbam AS mlbam_id,
    ANY_VALUE(TRIM(COALESCE(name_first, '') || ' ' || COALESCE(name_last, ''))) AS player_name,
    ANY_VALUE(birth_year) AS birth_year,
    ANY_VALUE(birth_month) AS birth_month,
    ANY_VALUE(birth_day) AS birth_day
  FROM v_chadwick_register
  WHERE key_mlbam IS NOT NULL AND birth_year IS NOT NULL
  GROUP BY 1
)
SELECT
  sf_p.*,
  (sf_p.k - sf_p.bb) * 1.0 / NULLIF(sf_p.bf, 0) AS k_bb_pct,
  CASE WHEN sf_p.outs > 0
       THEN ((13.0 * sf_p.hr + 3.0 * (sf_p.bb + sf_p.hbp) - 2.0 * sf_p.k) / (sf_p.outs / 3.0)) + 3.15
       ELSE NULL END AS fip_proxy,
  CASE WHEN (sf_p.bf * 1.0 / NULLIF(sf_p.n_games, 0)) >= 15.0 THEN 1.0 ELSE 0.0 END AS is_sp,
  sb_p.arm_angle,
  sb_p.arm_angle_sd,
  sb_p.ivb_above_slot,
  pn_p.pn21_csw,
  pn_p.pn21_p_k,
  pn_p.pn21_ewoba_bip,
  pn_p.pn21_next_entropy,
  bio.player_name,
  (sf_p.game_year - bio.birth_year) + (7.0 - COALESCE(bio.birth_month, 7)) / 12.0 AS age
FROM sf_p
LEFT JOIN sb_p ON sf_p.mlbam_id = sb_p.mlbam_id AND sf_p.game_year = sb_p.game_year
LEFT JOIN pn_p ON sf_p.mlbam_id = pn_p.mlbam_id AND sf_p.game_year = pn_p.game_year
LEFT JOIN bio  ON sf_p.mlbam_id = bio.mlbam_id
", min_statcast_year)

pitcher_seasons <- DBI::dbGetQuery(con, pitcher_sql) |> as_tibble()
cat(sprintf("   -> Pitcher season-rows: %d\n", nrow(pitcher_seasons)))

cat("-> Querying hitter season aggregates (Statcast + Hawk-Eye Bat-Tracking + PitchNet v2.1)...\n")
hitter_sql <- sprintf("
WITH sf_b AS (
  SELECT
    batter AS mlbam_id,
    game_year,
    COUNT(*) FILTER (WHERE events IS NOT NULL AND events != 'truncated_pa') AS pa,
    AVG(woba_value) FILTER (WHERE woba_value IS NOT NULL) AS woba,
    COUNT(*) FILTER (WHERE events IN ('strikeout','strikeout_double_play')) * 1.0 /
      NULLIF(COUNT(*) FILTER (WHERE events IS NOT NULL AND events != 'truncated_pa'), 0) AS k_pct,
    (COUNT(*) FILTER (WHERE events = 'double') +
     2 * COUNT(*) FILTER (WHERE events = 'triple') +
     3 * COUNT(*) FILTER (WHERE events = 'home_run')) * 1.0 /
      NULLIF(COUNT(*) FILTER (WHERE events IS NOT NULL AND events NOT IN (
        'walk','intent_walk','hit_by_pitch','sac_fly','sac_bunt',
        'sac_fly_double_play','sac_bunt_double_play','catcher_interf','truncated_pa'
      )), 0) AS iso
  FROM v_statcast_features
  WHERE game_year >= %d AND game_year <= 2026 AND game_type = 'R'
  GROUP BY 1, 2
),
sb_b AS (
  SELECT
    sb.batter AS mlbam_id,
    sb.game_year,
    COUNT(sb.bat_speed_dbl) AS n_swings_bt,
    AVG(sb.bat_speed_dbl) AS bat_speed,
    AVG(sb.bat_speed_dbl) FILTER (WHERE EXTRACT(MONTH FROM sb.game_date) <= 6) AS bat_speed_h1,
    AVG(sb.bat_speed_dbl) FILTER (WHERE EXTRACT(MONTH FROM sb.game_date) >= 7) AS bat_speed_h2,
    AVG(sb.swing_length_dbl) AS swing_length,
    AVG(sb.swing_length_dbl) FILTER (WHERE EXTRACT(MONTH FROM sb.game_date) <= 6) AS swing_length_h1,
    AVG(sb.swing_length_dbl) FILTER (WHERE EXTRACT(MONTH FROM sb.game_date) >= 7) AS swing_length_h2,
    AVG(CAST(sb.is_squared_up AS DOUBLE)) FILTER (WHERE sb.bat_speed_dbl IS NOT NULL) AS sq_rate,
    AVG(CAST(sb.is_blast AS DOUBLE)) FILTER (WHERE sb.bat_speed_dbl IS NOT NULL) AS blast_rate
  FROM v_statcast_biomechanics sb
  INNER JOIN v_statcast_features sf
    ON sb.game_pk = sf.game_pk
   AND sb.at_bat_number = sf.at_bat_number
   AND sb.pitch_number = sf.pitch_number
   AND sb.game_year = sf.game_year
  WHERE sb.game_year >= 2023 AND sb.game_year <= 2026 AND sf.game_type = 'R'
  GROUP BY 1, 2
),
pn_b AS (
  SELECT
    sf.batter AS mlbam_id,
    pn.game_year,
    AVG(pn.pn21_p_swing) AS pn21_p_swing,
    AVG(pn.pn21_p_whiff) AS pn21_p_whiff,
    AVG(pn.pn21_p_k) AS pn21_p_k,
    AVG(pn.pn21_ewoba_bip) AS pn21_ewoba_bip
  FROM v_statcast_pitchnet_v21 pn
  INNER JOIN v_statcast_features sf
    ON pn.game_pk = sf.game_pk
   AND pn.at_bat_number = sf.at_bat_number
   AND pn.pitch_number = sf.pitch_number
   AND pn.game_year = sf.game_year
  WHERE pn.game_year >= 2022 AND pn.game_year <= 2026 AND sf.game_type = 'R'
  GROUP BY 1, 2
),
bio AS (
  SELECT
    key_mlbam AS mlbam_id,
    ANY_VALUE(TRIM(COALESCE(name_first, '') || ' ' || COALESCE(name_last, ''))) AS player_name,
    ANY_VALUE(birth_year) AS birth_year,
    ANY_VALUE(birth_month) AS birth_month
  FROM v_chadwick_register
  WHERE key_mlbam IS NOT NULL AND birth_year IS NOT NULL
  GROUP BY 1
)
SELECT
  sf_b.*,
  sb_b.n_swings_bt,
  sb_b.bat_speed,
  sb_b.bat_speed_h1,
  sb_b.bat_speed_h2,
  sb_b.swing_length,
  sb_b.swing_length_h1,
  sb_b.swing_length_h2,
  sb_b.sq_rate,
  sb_b.blast_rate,
  pn_b.pn21_p_swing,
  pn_b.pn21_p_whiff,
  pn_b.pn21_p_k,
  pn_b.pn21_ewoba_bip,
  bio.player_name,
  (sf_b.game_year - bio.birth_year) + (7.0 - COALESCE(bio.birth_month, 7)) / 12.0 AS age
FROM sf_b
LEFT JOIN sb_b ON sf_b.mlbam_id = sb_b.mlbam_id AND sf_b.game_year = sb_b.game_year
LEFT JOIN pn_b ON sf_b.mlbam_id = pn_b.mlbam_id AND sf_b.game_year = pn_b.game_year
LEFT JOIN bio  ON sf_b.mlbam_id = bio.mlbam_id
", min_statcast_year)

hitter_seasons <- DBI::dbGetQuery(con, hitter_sql) |> as_tibble()
cat(sprintf("   -> Hitter season-rows: %d\n", nrow(hitter_seasons)))

# Cross-check Statcast K-BB% and wOBA against FanGraphs (2020-2025)
fg_check_p <- DBI::dbGetQuery(con, "
  SELECT xMLBAMID AS mlbam_id, Season AS game_year,
         \"K-BB_pct\" AS fg_k_bb, FIP AS fg_fip
  FROM v_fangraphs_pitch
  WHERE Season BETWEEN 2020 AND 2025 AND TBF >= 100 AND xMLBAMID IS NOT NULL
") |> as_tibble()
fg_check_b <- DBI::dbGetQuery(con, "
  SELECT xMLBAMID AS mlbam_id, Season AS game_year,
         wOBA AS fg_woba
  FROM v_fangraphs_bat
  WHERE Season BETWEEN 2023 AND 2025 AND PA >= 150 AND xMLBAMID IS NOT NULL
") |> as_tibble()

cor_p_kbb <- pitcher_seasons |>
  inner_join(fg_check_p, by = c("mlbam_id", "game_year")) |>
  summarise(r_kbb = cor(k_bb_pct, fg_k_bb, use = "complete.obs"),
            r_fip = cor(fip_proxy, fg_fip, use = "complete.obs"))
cor_b_woba <- hitter_seasons |>
  inner_join(fg_check_b, by = c("mlbam_id", "game_year")) |>
  summarise(r_woba = cor(woba, fg_woba, use = "complete.obs"))

cat(sprintf("-> FanGraphs cross-check (2020-2025): Pitcher K-BB%% r=%.4f, FIP r=%.4f | Hitter wOBA r=%.4f\n",
            cor_p_kbb$r_kbb, cor_p_kbb$r_fip, cor_b_woba$r_woba))

# ==============================================================================
# 2. Construct Strictly Causal Season t -> t+1 Panels (Survivorship-Controlled)
# ==============================================================================
build_pitcher_panel <- function(df, train_years) {
  lg_means <- df |>
    filter(bf >= 50) |>
    group_by(game_year) |>
    summarise(
      lg_k_bb = weighted.mean(k_bb_pct, bf, na.rm = TRUE),
      lg_fip  = weighted.mean(fip_proxy, bf, na.rm = TRUE),
      .groups = "drop"
    )

  base <- df |>
    left_join(lg_means, by = "game_year")

  # Self-joins for strictly causal lags t-1, t-2 and outcome t+1
  lag1 <- base |>
    transmute(
      mlbam_id, game_year = game_year + 1L,
      bf_m1 = bf, k_bb_m1 = k_bb_pct, fip_m1 = fip_proxy,
      v_ff_m1 = v_ff, ext_ff_m1 = ext_ff, spin_ff_m1 = spin_ff,
      arm_angle_m1 = arm_angle, pn21_csw_m1 = pn21_csw
    )
  lag2 <- base |>
    transmute(
      mlbam_id, game_year = game_year + 2L,
      bf_m2 = bf, k_bb_m2 = k_bb_pct, fip_m2 = fip_proxy
    )
  lead1 <- base |>
    transmute(
      mlbam_id, game_year = game_year - 1L,
      bf_next = bf, k_bb_next = k_bb_pct, fip_next = fip_proxy,
      v_ff_next = v_ff
    )

  panel <- base |>
    filter(game_year >= min(train_years), game_year <= 2025L,
           bf >= 100L, !is.na(age), n_ff >= 30L,
           !is.na(v_ff), !is.na(ext_ff), !is.na(arm_angle), !is.na(pn21_csw)) |>
    left_join(lag1, by = c("mlbam_id", "game_year")) |>
    left_join(lag2, by = c("mlbam_id", "game_year")) |>
    left_join(lead1, by = c("mlbam_id", "game_year")) |>
    mutate(
      bf_next = coalesce(bf_next, 0L),
      # Tango Marcel 5/4/3 with m = 200 BF regression to season-t league mean
      w0 = 5 * bf,
      w1 = 4 * coalesce(bf_m1, 0L),
      w2 = 3 * coalesce(bf_m2, 0L),
      m_prior = 5 * 200,
      marcel_k_bb = (w0 * k_bb_pct + w1 * coalesce(k_bb_m1, lg_k_bb) +
                     w2 * coalesce(k_bb_m2, lg_k_bb) + m_prior * lg_k_bb) /
                    (w0 + w1 + w2 + m_prior),
      marcel_fip  = (w0 * fip_proxy + w1 * coalesce(fip_m1, lg_fip) +
                     w2 * coalesce(fip_m2, lg_fip) + m_prior * lg_fip) /
                    (w0 + w1 + w2 + m_prior),
      age_c = age - 29.0,
      age_c2 = (age - 29.0)^2,
      age_over30 = pmax(0, age - 30.0),
      log_bf = log1p(bf),
      bf_ratio_m1 = ifelse(!is.na(bf_m1) & bf_m1 > 0, pmin(bf / bf_m1, 3.0), 1.0),
      # Biomechanics drift features (strictly <= t)
      dv_ff_inseason = coalesce(v_ff_h2 - v_ff_h1, 0.0),
      dv_ff_yoy = coalesce(v_ff - v_ff_m1, 0.0),
      dext_yoy = coalesce(ext_ff - ext_ff_m1, 0.0),
      dspin_yoy = coalesce(spin_ff - spin_ff_m1, 0.0),
      darm_angle_yoy = coalesce(arm_angle - arm_angle_m1, 0.0),
      has_yoy_bio = as.numeric(!is.na(v_ff_m1)),
      age_x_dv_ff = age_c * dv_ff_yoy,
      # PitchNet v2.1 YoY drift
      dpn21_csw_yoy = coalesce(pn21_csw - pn21_csw_m1, 0.0),
      # Split assignment
      split = case_when(
        game_year %in% train_years ~ "train",
        game_year == 2024L ~ "val",
        game_year == 2025L ~ "test",
        TRUE ~ "other"
      ),
      survived_100 = bf_next >= 100L,
      bf_collapse = bf_next <= 0.50 * bf
    )

  # Freeze SD_train(delta_k_bb) strictly on training split!
  sd_train_kbb <- panel |>
    filter(split == "train", !bf_collapse, !is.na(k_bb_next)) |>
    summarise(s = sd(k_bb_next - k_bb_pct, na.rm = TRUE)) |>
    pull(s)

  panel <- panel |>
    mutate(
      perf_cliff = (!bf_collapse) & !is.na(k_bb_next) & ((k_bb_next - k_bb_pct) <= -sd_train_kbb),
      cliff_event = as.integer(bf_collapse | perf_cliff),
      sd_train_ref = sd_train_kbb
    )

  panel
}

build_hitter_panel <- function(df) {
  lg_means <- df |>
    filter(pa >= 100) |>
    group_by(game_year) |>
    summarise(
      lg_woba = weighted.mean(woba, pa, na.rm = TRUE),
      lg_iso  = weighted.mean(iso, pa, na.rm = TRUE),
      lg_k    = weighted.mean(k_pct, pa, na.rm = TRUE),
      .groups = "drop"
    )

  base <- df |> left_join(lg_means, by = "game_year")

  lag1 <- base |>
    transmute(
      mlbam_id, game_year = game_year + 1L,
      pa_m1 = pa, woba_m1 = woba, iso_m1 = iso, k_m1 = k_pct,
      bat_speed_m1 = bat_speed, swing_length_m1 = swing_length,
      pn21_ewoba_m1 = pn21_ewoba_bip
    )
  lag2 <- base |>
    transmute(
      mlbam_id, game_year = game_year + 2L,
      pa_m2 = pa, woba_m2 = woba
    )
  lead1 <- base |>
    transmute(
      mlbam_id, game_year = game_year - 1L,
      pa_next = pa, woba_next = woba, iso_next = iso, k_next = k_pct,
      bat_speed_next = bat_speed
    )

  panel <- base |>
    filter(game_year >= 2023L, game_year <= 2025L,
           pa >= 150L, !is.na(age), coalesce(n_swings_bt, 0L) >= 50L,
           !is.na(bat_speed), !is.na(swing_length), !is.na(pn21_ewoba_bip)) |>
    left_join(lag1, by = c("mlbam_id", "game_year")) |>
    left_join(lag2, by = c("mlbam_id", "game_year")) |>
    left_join(lead1, by = c("mlbam_id", "game_year")) |>
    mutate(
      pa_next = coalesce(pa_next, 0L),
      w0 = 5 * pa,
      w1 = 4 * coalesce(pa_m1, 0L),
      w2 = 3 * coalesce(pa_m2, 0L),
      m_prior = 5 * 200,
      marcel_woba = (w0 * woba + w1 * coalesce(woba_m1, lg_woba) +
                     w2 * coalesce(woba_m2, lg_woba) + m_prior * lg_woba) /
                    (w0 + w1 + w2 + m_prior),
      age_c = age - 29.0,
      age_c2 = (age - 29.0)^2,
      age_over30 = pmax(0, age - 30.0),
      log_pa = log1p(pa),
      pa_ratio_m1 = ifelse(!is.na(pa_m1) & pa_m1 > 0, pmin(pa / pa_m1, 3.0), 1.0),
      # Biomechanics drift
      dbat_speed_inseason = coalesce(bat_speed_h2 - bat_speed_h1, 0.0),
      dswing_len_inseason = coalesce(swing_length_h2 - swing_length_h1, 0.0),
      dbat_speed_yoy = coalesce(bat_speed - bat_speed_m1, 0.0),
      dswing_len_yoy = coalesce(swing_length - swing_length_m1, 0.0),
      has_yoy_bio = as.numeric(!is.na(bat_speed_m1)),
      # PitchNet v2.1 YoY drift
      dpn21_ewoba_yoy = coalesce(pn21_ewoba_bip - pn21_ewoba_m1, 0.0),
      split = case_when(
        game_year == 2023L ~ "train",
        game_year == 2024L ~ "val",
        game_year == 2025L ~ "test",
        TRUE ~ "other"
      ),
      survived_150 = pa_next >= 150L,
      pa_collapse = pa_next <= 0.50 * pa
    )

  sd_train_woba <- panel |>
    filter(split == "train", !pa_collapse, !is.na(woba_next)) |>
    summarise(s = sd(woba_next - woba, na.rm = TRUE)) |>
    pull(s)

  panel <- panel |>
    mutate(
      perf_cliff = (!pa_collapse) & !is.na(woba_next) & ((woba_next - woba) <= -sd_train_woba),
      cliff_event = as.integer(pa_collapse | perf_cliff),
      sd_train_ref = sd_train_woba
    )

  panel
}

p_train_yrs <- if (is_smoke) 2023L else 2020L:2023L
p_panel <- build_pitcher_panel(pitcher_seasons, p_train_yrs)
b_panel <- build_hitter_panel(hitter_seasons)

cat(sprintf("-> Cohort A Pitchers: train=%d, val=%d, test=%d (2026 cliff rate=%.1f%%, SD_train=%.4f)\n",
            sum(p_panel$split == "train"), sum(p_panel$split == "val"), sum(p_panel$split == "test"),
            100 * mean(p_panel$cliff_event[p_panel$split == "test"]), p_panel$sd_train_ref[1]))
cat(sprintf("-> Cohort B Hitters : train=%d, val=%d, test=%d (2026 cliff rate=%.1f%%, SD_train=%.4f)\n",
            sum(b_panel$split == "train"), sum(b_panel$split == "val"), sum(b_panel$split == "test"),
            100 * mean(b_panel$cliff_event[b_panel$split == "test"]), b_panel$sd_train_ref[1]))

# ==============================================================================
# 3. Leakage-Free Ridge Ladder Fitting & Player-Clustered Bootstrap Engine
# ==============================================================================
prep_matrix <- function(df, cols, med_map = NULL, scale_map = NULL) {
  X <- as.matrix(df[, cols, drop = FALSE])
  storage.mode(X) <- "double"
  if (is.null(med_map)) {
    med_map <- apply(X, 2, function(v) {
      m <- median(v, na.rm = TRUE)
      if (is.na(m)) 0.0 else m
    })
  }
  for (j in seq_along(cols)) {
    bad <- !is.finite(X[, j])
    if (any(bad)) X[bad, j] <- med_map[j]
  }
  if (is.null(scale_map)) {
    mu <- colMeans(X)
    sdv <- apply(X, 2, sd)
    sdv[!is.finite(sdv) | sdv < 1e-8] <- 1.0
    scale_map <- list(mu = mu, sd = sdv)
  }
  Xs <- sweep(sweep(X, 2, scale_map$mu, "-"), 2, scale_map$sd, "/")
  list(X = Xs, med_map = med_map, scale_map = scale_map)
}

fit_ridge_task <- function(df, target_col, feat_cols, family = c("gaussian", "binomial")) {
  family <- match.arg(family)
  tr <- filter(df, split == "train")
  va <- filter(df, split == "val")
  te <- filter(df, split == "test")
  trva <- filter(df, split %in% c("train", "val"))

  # 1. Tune lambda strictly on val
  p_tr <- prep_matrix(tr, feat_cols)
  p_va <- prep_matrix(va, feat_cols, p_tr$med_map, p_tr$scale_map)
  y_tr <- tr[[target_col]]
  y_va <- va[[target_col]]

  fit_val <- glmnet::glmnet(p_tr$X, y_tr, family = family, alpha = 0,
                            lambda = LAMBDA_GRID, standardize = FALSE)
  pred_va_mat <- predict(fit_val, newx = p_va$X, type = "response")

  val_losses <- apply(pred_va_mat, 2, function(pr) {
    if (family == "gaussian") {
      sqrt(mean((pr - y_va)^2))
    } else {
      pr_c <- pmin(pmax(pr, 1e-6), 1 - 1e-6)
      -mean(y_va * log(pr_c) + (1 - y_va) * log(1 - pr_c))
    }
  })
  best_idx <- which.min(val_losses)
  best_lambda <- fit_val$lambda[best_idx]
  val_pred <- as.numeric(pred_va_mat[, best_idx])

  # 2. Refit on train + val using locked best_lambda -> predict locked 2026 OOS
  p_tv <- prep_matrix(trva, feat_cols)
  p_te <- prep_matrix(te, feat_cols, p_tv$med_map, p_tv$scale_map)
  fit_final <- glmnet::glmnet(p_tv$X, trva[[target_col]], family = family, alpha = 0,
                              lambda = best_lambda, standardize = FALSE)
  te_pred <- as.numeric(predict(fit_final, newx = p_te$X, type = "response", s = best_lambda))
  coefs <- as.numeric(coef(fit_final, s = best_lambda))
  names(coefs) <- c("(Intercept)", feat_cols)

  list(
    best_lambda = best_lambda,
    val_loss = val_losses[best_idx],
    val_pred = val_pred,
    test_pred = te_pred,
    coefs = coefs
  )
}

logloss_vec <- function(y, p) {
  pc <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  -(y * log(pc) + (1 - y) * log(1 - pc))
}

boot_paired_delta <- function(ids, y, pred_m, pred_0, metric = c("rmse", "logloss", "auc"),
                              n_boot = N_BOOT, seed = SEED_BOOT) {
  metric <- match.arg(metric)
  set.seed(seed)
  u_ids <- unique(ids)
  n_u <- length(u_ids)
  idx_by_id <- split(seq_along(ids), ids)

  calc_m <- function(idx) {
    yy <- y[idx]; pm <- pred_m[idx]; p0 <- pred_0[idx]
    if (metric == "rmse") {
      sqrt(mean((pm - yy)^2)) - sqrt(mean((p0 - yy)^2))
    } else if (metric == "logloss") {
      mean(logloss_vec(yy, pm)) - mean(logloss_vec(yy, p0))
    } else {
      if (length(unique(yy)) < 2L) return(NA_real_)
      as.numeric(pROC::auc(yy, pm, quiet = TRUE)) - as.numeric(pROC::auc(yy, p0, quiet = TRUE))
    }
  }

  pt_m <- if (metric == "rmse") {
    sqrt(mean((pred_m - y)^2))
  } else if (metric == "logloss") {
    mean(logloss_vec(y, pred_m))
  } else {
    as.numeric(pROC::auc(y, pred_m, quiet = TRUE))
  }
  pt_0 <- if (metric == "rmse") {
    sqrt(mean((pred_0 - y)^2))
  } else if (metric == "logloss") {
    mean(logloss_vec(y, pred_0))
  } else {
    as.numeric(pROC::auc(y, pred_0, quiet = TRUE))
  }
  delta_pt <- pt_m - pt_0

  draws <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    samp <- sample.int(n_u, n_u, replace = TRUE)
    idx <- unlist(idx_by_id[samp], use.names = FALSE)
    draws[b] <- calc_m(idx)
  }
  draws <- draws[is.finite(draws)]
  ci <- as.numeric(quantile(draws, c(0.025, 0.975)))
  se <- sd(draws)
  p_imp <- if (metric == "auc") mean(draws > 0) else mean(draws < 0)
  pass_gate <- if (metric == "auc") (ci[1] > 0) else (ci[2] < 0)

  tibble(
    metric = metric,
    m0_val = pt_0,
    model_val = pt_m,
    delta = delta_pt,
    ci_lo = ci[1],
    ci_hi = ci[2],
    se_boot = se,
    mde_80 = 2.8 * se,
    p_improve = p_imp,
    pass_gate = pass_gate
  )
}

calib_stats <- function(y, pred, family = c("gaussian", "binomial")) {
  family <- match.arg(family)
  if (family == "gaussian") {
    fit <- lm(y ~ pred)
    co <- coef(fit)
    list(intercept = unname(co[1]), slope = unname(co[2]), brier = NA_real_)
  } else {
    pc <- pmin(pmax(pred, 1e-6), 1 - 1e-6)
    lp <- qlogis(pc)
    fit <- suppressWarnings(glm(y ~ lp, family = binomial()))
    co <- coef(fit)
    list(intercept = unname(co[1]), slope = unname(co[2]), brier = mean((pc - y)^2))
  }
}

# ==============================================================================
# 4. Feature Sets & Nested Ladder Execution
# ==============================================================================
p_feats <- list(
  M0 = c("marcel_k_bb", "marcel_fip", "age_c", "age_c2", "age_over30", "log_bf", "bf_ratio_m1", "is_sp"),
  bio = c("v_ff", "dv_ff_inseason", "dv_ff_yoy", "ext_ff", "dext_yoy", "spin_ff", "dspin_yoy",
          "arm_angle", "arm_angle_sd", "darm_angle_yoy", "ivb_above_slot", "has_yoy_bio", "age_x_dv_ff"),
  pn  = c("pn21_csw", "pn21_p_k", "pn21_ewoba_bip", "pn21_next_entropy", "dpn21_csw_yoy")
)
p_ladder <- list(
  M0 = p_feats$M0,
  M1 = c(p_feats$M0, p_feats$bio),
  M2 = c(p_feats$M0, p_feats$pn),
  M3 = c(p_feats$M0, p_feats$bio, p_feats$pn)
)

b_feats <- list(
  M0 = c("marcel_woba", "k_pct", "iso", "age_c", "age_c2", "age_over30", "log_pa", "pa_ratio_m1"),
  bio = c("bat_speed", "swing_length", "sq_rate", "blast_rate",
          "dbat_speed_inseason", "dswing_len_inseason", "dbat_speed_yoy", "dswing_len_yoy", "has_yoy_bio"),
  pn  = c("pn21_p_swing", "pn21_p_whiff", "pn21_p_k", "pn21_ewoba_bip", "dpn21_ewoba_yoy")
)
b_ladder <- list(
  M0 = b_feats$M0,
  M1 = c(b_feats$M0, b_feats$bio),
  M2 = c(b_feats$M0, b_feats$pn),
  M3 = c(b_feats$M0, b_feats$bio, b_feats$pn)
)

run_ladder <- function(df, cohort_name, task_name, target_col, family, ladder) {
  fits <- lapply(names(ladder), function(m) {
    fit_ridge_task(df, target_col, ladder[[m]], family = family)
  })
  names(fits) <- names(ladder)

  te <- filter(df, split == "test")
  y_te <- te[[target_col]]
  p0 <- fits$M0$test_pred

  metrics_to_run <- if (family == "gaussian") "rmse" else c("logloss", "auc")
  rows <- list()
  for (m in names(ladder)) {
    pm <- fits[[m]]$test_pred
    cal <- calib_stats(y_te, pm, family)
    for (met in metrics_to_run) {
      res <- boot_paired_delta(te$mlbam_id, y_te, pm, p0, metric = met) |>
        mutate(
          cohort = cohort_name,
          task = task_name,
          model = m,
          n_test = nrow(te),
          best_lambda = fits[[m]]$best_lambda,
          val_loss = fits[[m]]$val_loss,
          calib_intercept = cal$intercept,
          calib_slope = cal$slope,
          brier = cal$brier
        )
      rows[[length(rows) + 1L]] <- res
    }
  }
  list(summary = bind_rows(rows), fits = fits, test_df = te)
}

cat("-> Fitting Pitcher Cohort A tasks (K-BB%, FIP, Cliff Event)...\n")
p_surv <- filter(p_panel, survived_100, !is.na(k_bb_next), !is.na(fip_next))
res_p_kbb   <- run_ladder(p_surv,  "Pitcher", "K-BB% (t+1)",      "k_bb_next",   "gaussian", p_ladder)
res_p_fip   <- run_ladder(p_surv,  "Pitcher", "FIP_proxy (t+1)",  "fip_next",    "gaussian", p_ladder)
res_p_cliff <- run_ladder(p_panel, "Pitcher", "Cliff Event (t+1)","cliff_event", "binomial", p_ladder)

cat("-> Fitting Hitter Cohort B tasks (wOBA, ISO, K%, Cliff Event)...\n")
b_surv <- filter(b_panel, survived_150, !is.na(woba_next), !is.na(iso_next), !is.na(k_next))
res_b_woba  <- run_ladder(b_surv,  "Hitter",  "wOBA (t+1)",       "woba_next",   "gaussian", b_ladder)
res_b_iso   <- run_ladder(b_surv,  "Hitter",  "ISO (t+1)",        "iso_next",    "gaussian", b_ladder)
res_b_k     <- run_ladder(b_surv,  "Hitter",  "K% (t+1)",         "k_next",      "gaussian", b_ladder)
res_b_cliff <- run_ladder(b_panel, "Hitter",  "Cliff Event (t+1)","cliff_event", "binomial", b_ladder)

summary_tbl <- bind_rows(
  res_p_kbb$summary, res_p_fip$summary, res_p_cliff$summary,
  res_b_woba$summary, res_b_iso$summary, res_b_k$summary, res_b_cliff$summary
) |>
  select(cohort, task, model, metric, n_test, m0_val, model_val, delta,
         ci_lo, ci_hi, se_boot, mde_80, p_improve, pass_gate,
         val_loss, best_lambda, calib_intercept, calib_slope, brier)

cat("\n=== LOCKED 2026 OOS SUMMARY (Primary & Secondary Tasks) ===\n")
print(summary_tbl |>
        filter(model != "M0" | metric %in% c("rmse", "logloss", "auc")) |>
        select(cohort, task, model, metric, model_val, delta, ci_lo, ci_hi, p_improve, pass_gate),
      n = 60, width = 140)

# Gate status per spec Section 4
primary_cont_pass <- summary_tbl |>
  filter(model %in% c("M1","M2","M3"),
         ((cohort == "Pitcher" & task == "K-BB% (t+1)") |
          (cohort == "Hitter"  & task == "wOBA (t+1)")),
         metric == "rmse", pass_gate) |>
  nrow() > 0L

primary_cliff_pass <- summary_tbl |>
  filter(model %in% c("M1","M2","M3"),
         task == "Cliff Event (t+1)", metric == "logloss", pass_gate) |>
  nrow() > 0L

gate_status <- if (primary_cont_pass && primary_cliff_pass) {
  "VALIDATED"
} else if (primary_cont_pass || primary_cliff_pass) {
  "PARTIAL"
} else {
  "REJECTED"
}
cat(sprintf("\n>>> PRE-REGISTERED GATE VERDICT: %s (cont_pass=%s, cliff_pass=%s)\n",
            gate_status, primary_cont_pass, primary_cliff_pass))

# ==============================================================================
# 5. Materialize Gold ZSTD Parquet Outputs
# ==============================================================================
p_oos_2026 <- res_p_cliff$test_df |>
  mutate(
    pred_cliff_M0 = res_p_cliff$fits$M0$test_pred,
    pred_cliff_M1 = res_p_cliff$fits$M1$test_pred,
    pred_cliff_M2 = res_p_cliff$fits$M2$test_pred,
    pred_cliff_M3 = res_p_cliff$fits$M3$test_pred
  ) |>
  left_join(
    res_p_kbb$test_df |>
      transmute(
        mlbam_id,
        pred_kbb_M0 = res_p_kbb$fits$M0$test_pred,
        pred_kbb_M1 = res_p_kbb$fits$M1$test_pred,
        pred_kbb_M2 = res_p_kbb$fits$M2$test_pred,
        pred_kbb_M3 = res_p_kbb$fits$M3$test_pred
      ),
    by = "mlbam_id"
  )

b_oos_2026 <- res_b_cliff$test_df |>
  mutate(
    pred_cliff_M0 = res_b_cliff$fits$M0$test_pred,
    pred_cliff_M1 = res_b_cliff$fits$M1$test_pred,
    pred_cliff_M2 = res_b_cliff$fits$M2$test_pred,
    pred_cliff_M3 = res_b_cliff$fits$M3$test_pred
  ) |>
  left_join(
    res_b_woba$test_df |>
      transmute(
        mlbam_id,
        pred_woba_M0 = res_b_woba$fits$M0$test_pred,
        pred_woba_M1 = res_b_woba$fits$M1$test_pred,
        pred_woba_M2 = res_b_woba$fits$M2$test_pred,
        pred_woba_M3 = res_b_woba$fits$M3$test_pred
      ),
    by = "mlbam_id"
  )

summary_export <- summary_tbl |>
  mutate(
    gate_status = gate_status,
    r_fg_kbb = cor_p_kbb$r_kbb,
    r_fg_fip = cor_p_kbb$r_fip,
    r_fg_woba = cor_b_woba$r_woba
  )

arrow::write_parquet(p_oos_2026,     file.path(out_dir, "exp077_pecota_bio_pitcher_oos_2026.parquet"), compression = "zstd")
arrow::write_parquet(b_oos_2026,     file.path(out_dir, "exp077_pecota_bio_hitter_oos_2026.parquet"),  compression = "zstd")
arrow::write_parquet(summary_export, file.path(out_dir, "exp077_pecota_bio_summary.parquet"),          compression = "zstd")
cat("-> Wrote Gold ZSTD Parquet files to:", out_dir, "\n")

# ==============================================================================
# 6. Publication-Grade Dark Cyber 4-Asset Figures (.png, .rds < 5MB, .parquet, .html)
# ==============================================================================
theme_exp077 <- function() {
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

# --- Figure 1: Biomechanics-Conditioned Aging Curves (Top-level function with force()) ---
make_fig1 <- function(df_age) {
  force(df_age)
  ggplot(df_age, aes(x = age_bin, y = mean_val, color = bio_group, fill = bio_group)) +
    geom_ribbon(aes(ymin = mean_val - 1.96 * se_val, ymax = mean_val + 1.96 * se_val),
                alpha = 0.18, color = NA) +
    geom_line(linewidth = 1.1) +
    geom_point(size = 2.2) +
    facet_wrap(~ panel_label, scales = "free_y") +
    scale_color_manual(values = c("Top Bio Quartile" = "#10b981",
                                  "Middle Bio (Q2-Q3)" = "#38bdf8",
                                  "Bottom Bio Quartile" = "#f43f5e")) +
    scale_fill_manual(values = c("Top Bio Quartile" = "#10b981",
                                 "Middle Bio (Q2-Q3)" = "#38bdf8",
                                 "Bottom Bio Quartile" = "#f43f5e")) +
    labs(
      title = "EXP-077 PECOTA-Bio: Biomechanics-Conditioned Aging & Cliff Curves",
      subtitle = "Chronological age hides massive physical dispersion; Hawk-Eye velocity & bat-speed tiers stratify next-season talent & cliff risk",
      x = "Baseball Age (Season t, July 1)",
      y = "Season t+1 Outcome (Mean +/- 95% SE)",
      color = "Season-t Biomechanics Tier",
      fill  = "Season-t Biomechanics Tier",
      caption = "Source: mlbr Data Lake (Pitchers 2020-2026, Hitters 2023-2026) | Strictly Causal Season t -> t+1"
    ) +
    theme_exp077() +
    theme(legend.position = "bottom")
}

p_age_df <- p_panel |>
  mutate(
    age_bin = pmin(pmax(floor(age), 23), 36),
    bio_group = case_when(
      v_ff >= quantile(v_ff, 0.75, na.rm = TRUE) ~ "Top Bio Quartile",
      v_ff <= quantile(v_ff, 0.25, na.rm = TRUE) ~ "Bottom Bio Quartile",
      TRUE ~ "Middle Bio (Q2-Q3)"
    )
  ) |>
  group_by(age_bin, bio_group) |>
  summarise(
    n = n(),
    mean_val = mean(cliff_event, na.rm = TRUE),
    se_val = sqrt(mean_val * (1 - mean_val) / pmax(n, 1)),
    panel_label = "Pitchers (2020-2026): Next-Season Cliff Rate by Fastball Velo",
    .groups = "drop"
  ) |>
  filter(n >= 8)

b_age_df <- b_panel |>
  mutate(
    age_bin = pmin(pmax(floor(age), 23), 36),
    bio_group = case_when(
      bat_speed >= quantile(bat_speed, 0.75, na.rm = TRUE) ~ "Top Bio Quartile",
      bat_speed <= quantile(bat_speed, 0.25, na.rm = TRUE) ~ "Bottom Bio Quartile",
      TRUE ~ "Middle Bio (Q2-Q3)"
    )
  ) |>
  filter(survived_150, !is.na(woba_next)) |>
  group_by(age_bin, bio_group) |>
  summarise(
    n = n(),
    mean_val = mean(woba_next, na.rm = TRUE),
    se_val = sd(woba_next, na.rm = TRUE) / sqrt(pmax(n, 1)),
    panel_label = "Hitters (2023-2026): Next-Season wOBA by Hawk-Eye Bat Speed",
    .groups = "drop"
  ) |>
  filter(n >= 5)

fig1_df <- bind_rows(p_age_df, b_age_df)
fig1_gg <- make_fig1(fig1_df)
make_fig1_ly <- function(df_age) {
  cols <- c("Top Bio Quartile" = "#10b981", "Middle Bio (Q2-Q3)" = "#38bdf8", "Bottom Bio Quartile" = "#f43f5e")
  p1 <- df_age |> filter(grepl("^Pitchers", panel_label)) |>
    plotly::plot_ly(x = ~age_bin, y = ~mean_val, color = ~bio_group, colors = cols,
                    type = "scatter", mode = "lines+markers",
                    text = ~sprintf("Age %d | %s<br>Cliff Rate: %.1f%% (n=%d)", age_bin, bio_group, 100 * mean_val, n),
                    hoverinfo = "text") |>
    plotly::layout(xaxis = list(title = "Pitcher Age (t)"), yaxis = list(title = "Cliff Rate (t+1)"))
  p2 <- df_age |> filter(grepl("^Hitters", panel_label)) |>
    plotly::plot_ly(x = ~age_bin, y = ~mean_val, color = ~bio_group, colors = cols,
                    type = "scatter", mode = "lines+markers", showlegend = FALSE,
                    text = ~sprintf("Age %d | %s<br>wOBA(t+1): %.3f (n=%d)", age_bin, bio_group, mean_val, n),
                    hoverinfo = "text") |>
    plotly::layout(xaxis = list(title = "Hitter Age (t)"), yaxis = list(title = "wOBA (t+1)"))
  plotly::subplot(p1, p2, nrows = 1, titleX = TRUE, titleY = TRUE, margin = 0.06) |>
    plotly::layout(title = "EXP-077 PECOTA-Bio: Biomechanics-Conditioned Aging Curves",
                   paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
                   font = list(color = "#e2e8f0"))
}
fig1_ly <- make_fig1_ly(fig1_df)
save_4assets(fig1_gg, fig1_ly, fig1_df, "fig_77_bio_aging_curves")

# --- Figure 2: 2026 Locked OOS Cliff Calibration & Early-Warning Player Risk ---
make_fig2 <- function(df_pts) {
  force(df_pts)
  ggplot(df_pts, aes(x = pred_cliff_M3, y = pred_cliff_M0, color = outcome_lbl,
                     text = hover_txt)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#64748b", linewidth = 0.6) +
    geom_point(alpha = 0.72, size = 2.1) +
    facet_wrap(~ cohort) +
    scale_color_manual(values = c("Cliff Event (2026)" = "#f43f5e",
                                  "Survived Healthy (2026)" = "#38bdf8")) +
    scale_x_continuous(labels = percent_format(accuracy = 1)) +
    scale_y_continuous(labels = percent_format(accuracy = 1)) +
    labs(
      title = "EXP-077 Locked 2026 OOS: PECOTA-Bio (M3) vs. Marcel (M0) Cliff Risk",
      subtitle = "Points right of diagonal received higher early-warning cliff risk from Hawk-Eye biomechanics + PitchNet v2.1",
      x = "Predicted 2026 Cliff Probability — Full PECOTA-Bio (M3)",
      y = "Predicted 2026 Cliff Probability — Marcel + Age Baseline (M0)",
      color = "Actual 2026 Outcome",
      caption = "Hover in interactive Plotly widget to inspect individual players, 2025 biomechanics, and 2026 outcomes"
    ) +
    theme_exp077() +
    theme(legend.position = "bottom")
}

fig2_df <- bind_rows(
  p_oos_2026 |>
    transmute(
      cohort = "Cohort A: Pitchers (2025 -> 2026 OOS)",
      mlbam_id, player_name = coalesce(player_name, as.character(mlbam_id)),
      age = round(age, 1),
      pred_cliff_M0, pred_cliff_M3, cliff_event,
      outcome_lbl = ifelse(cliff_event == 1L, "Cliff Event (2026)", "Survived Healthy (2026)"),
      bio_summary = sprintf("Velo=%.1f (dYoY=%+.1f), Arm=%.1f deg", v_ff, dv_ff_yoy, arm_angle),
      hover_txt = sprintf("%s (Age %.1f)<br>M3=%.1f%% vs M0=%.1f%%<br>%s<br>BF: %d -> %d",
                          coalesce(player_name, as.character(mlbam_id)), age,
                          100 * pred_cliff_M3, 100 * pred_cliff_M0, bio_summary, bf, bf_next)
    ),
  b_oos_2026 |>
    transmute(
      cohort = "Cohort B: Hitters (2025 -> 2026 OOS)",
      mlbam_id, player_name = coalesce(player_name, as.character(mlbam_id)),
      age = round(age, 1),
      pred_cliff_M0, pred_cliff_M3, cliff_event,
      outcome_lbl = ifelse(cliff_event == 1L, "Cliff Event (2026)", "Survived Healthy (2026)"),
      bio_summary = sprintf("BatSpd=%.1f (dYoY=%+.1f), Blast=%.1f%%", bat_speed, dbat_speed_yoy, 100 * blast_rate),
      hover_txt = sprintf("%s (Age %.1f)<br>M3=%.1f%% vs M0=%.1f%%<br>%s<br>PA: %d -> %d",
                          coalesce(player_name, as.character(mlbam_id)), age,
                          100 * pred_cliff_M3, 100 * pred_cliff_M0, bio_summary, pa, pa_next)
    )
)

fig2_gg <- make_fig2(fig2_df)
make_fig2_ly <- function(df_pts) {
  cols <- c("Cliff Event (2026)" = "#f43f5e", "Survived Healthy (2026)" = "#38bdf8")
  p1 <- df_pts |> filter(grepl("Pitchers", cohort)) |>
    plotly::plot_ly(x = ~pred_cliff_M3, y = ~pred_cliff_M0, color = ~outcome_lbl, colors = cols,
                    type = "scatter", mode = "markers", text = ~hover_txt, hoverinfo = "text",
                    marker = list(size = 7, opacity = 0.78)) |>
    plotly::layout(xaxis = list(title = "Pitcher M3 Cliff Prob"), yaxis = list(title = "Pitcher M0 Cliff Prob"))
  p2 <- df_pts |> filter(grepl("Hitters", cohort)) |>
    plotly::plot_ly(x = ~pred_cliff_M3, y = ~pred_cliff_M0, color = ~outcome_lbl, colors = cols,
                    type = "scatter", mode = "markers", showlegend = FALSE, text = ~hover_txt, hoverinfo = "text",
                    marker = list(size = 7, opacity = 0.78)) |>
    plotly::layout(xaxis = list(title = "Hitter M3 Cliff Prob"), yaxis = list(title = "Hitter M0 Cliff Prob"))
  plotly::subplot(p1, p2, nrows = 1, titleX = TRUE, titleY = TRUE, margin = 0.06) |>
    plotly::layout(title = "EXP-077 Locked 2026 OOS: PECOTA-Bio (M3) vs. Marcel (M0) Cliff Risk",
                   paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
                   font = list(color = "#e2e8f0"))
}
fig2_ly <- make_fig2_ly(fig2_df)
save_4assets(fig2_gg, fig2_ly, fig2_df, "fig_77_cliff_risk_calibration")

# --- Figure 3: Clustered Bootstrap 95% CI Model Ladder Delta vs M0 ---
make_fig3 <- function(df_delta) {
  force(df_delta)
  ggplot(df_delta, aes(x = delta_bps, y = model, color = pass_lbl)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "#f59e0b", linewidth = 0.7) +
    geom_errorbar(aes(xmin = ci_lo_bps, xmax = ci_hi_bps), width = 0.22, linewidth = 0.95, orientation = "y") +
    geom_point(size = 3.0) +
    facet_wrap(~ panel_lbl, scales = "free_x") +
    scale_color_manual(values = c("Pass Gate (95% CI < 0)" = "#10b981",
                                  "CI Spans Zero / Null"   = "#94a3b8")) +
    labs(
      title = "EXP-077 Locked 2026 OOS: Player-Clustered 4,000-Rep Bootstrap Delta vs. M0 Marcel",
      subtitle = "Negative values indicate error reduction (RMSE or LogLoss in bps = x10,000) relative to M0 Marcel + Age baseline",
      x = "Paired Delta vs. M0 Baseline (bps, 95% Player-Clustered Bootstrap CI)",
      y = "Nested Model Tier",
      color = "Pre-Registered Gate",
      caption = sprintf("Verdict: %s | M1=+Biomechanics, M2=+PitchNet v2.1, M3=Full PECOTA-Bio", gate_status)
    ) +
    theme_exp077() +
    theme(legend.position = "bottom")
}

fig3_df <- summary_tbl |>
  filter(model %in% c("M1", "M2", "M3"),
         metric %in% c("rmse", "logloss"),
         (cohort == "Pitcher" & task %in% c("K-BB% (t+1)", "Cliff Event (t+1)")) |
         (cohort == "Hitter"  & task %in% c("wOBA (t+1)",  "Cliff Event (t+1)"))) |>
  mutate(
    delta_bps = delta * 10000,
    ci_lo_bps = ci_lo * 10000,
    ci_hi_bps = ci_hi * 10000,
    panel_lbl = paste0(cohort, ": ", task, " [", toupper(metric), "]"),
    pass_lbl  = ifelse(pass_gate, "Pass Gate (95% CI < 0)", "CI Spans Zero / Null"),
    model = factor(model, levels = c("M3", "M2", "M1"))
  )

fig3_gg <- make_fig3(fig3_df)
make_fig3_ly <- function(df_delta) {
  cols <- c("Pass Gate (95% CI < 0)" = "#10b981", "CI Spans Zero / Null" = "#94a3b8")
  df_delta |>
    mutate(label = paste0(panel_lbl, " | ", model)) |>
    plotly::plot_ly(
      x = ~delta_bps, y = ~label, color = ~pass_lbl, colors = cols,
      type = "scatter", mode = "markers",
      error_x = list(type = "data", symmetric = FALSE,
                     array = ~(ci_hi_bps - delta_bps),
                     arrayminus = ~(delta_bps - ci_lo_bps)),
      text = ~sprintf("%s<br>Delta: %+.1f bps [95%% CI: %+.1f, %+.1f]<br>p_improve: %.3f",
                      label, delta_bps, ci_lo_bps, ci_hi_bps, p_improve),
      hoverinfo = "text",
      marker = list(size = 9)
    ) |>
    plotly::layout(
      title = "EXP-077 Locked 2026 OOS: Clustered Bootstrap Delta vs. M0 (bps)",
      xaxis = list(title = "Delta vs. M0 (bps, negative = better)", zeroline = TRUE, zerolinecolor = "#f59e0b"),
      yaxis = list(title = ""),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
      font = list(color = "#e2e8f0"),
      margin = list(l = 280)
    )
}
fig3_ly <- make_fig3_ly(fig3_df)
save_4assets(fig3_gg, fig3_ly, fig3_df, "fig_77_model_ladder_delta")

# Print top standardized M3 coefficients for auditability
cat("\n=== TOP STANDARDIZED M3 COEFFICIENTS ===\n")
for (nm in c("Pitcher K-BB%", "Pitcher Cliff", "Hitter wOBA", "Hitter ISO", "Hitter Cliff")) {
  co <- switch(nm,
    "Pitcher K-BB%" = res_p_kbb$fits$M3$coefs,
    "Pitcher Cliff" = res_p_cliff$fits$M3$coefs,
    "Hitter wOBA"   = res_b_woba$fits$M3$coefs,
    "Hitter ISO"    = res_b_iso$fits$M3$coefs,
    "Hitter Cliff"  = res_b_cliff$fits$M3$coefs
  )
  co <- co[names(co) != "(Intercept)"]
  top <- head(co[order(abs(co), decreasing = TRUE)], 6)
  cat(sprintf("  %-14s: %s\n", nm, paste(sprintf("%s=%+.4f", names(top), top), collapse = ", ")))
}

elapsed <- proc.time()[["elapsed"]] - t0_start
cat(sprintf("=== EXP-077 (%s) COMPLETE in %.1fs ===\n",
            if (is_smoke) "SMOKE" else "FULL", elapsed))
