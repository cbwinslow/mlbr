#!/usr/bin/env Rscript
# ==============================================================================
# EXP-078 (PECOTA-Bio v2): Competing-Risks Injury/Workload Collapse vs. Healthy
#                          Skill Decline, Start-by-Start OLS Velocity Slope,
#                          Pitch-Mix JSD & Clean Hawk-Eye ISO Power Bridge
#
# Spec: specs/78_pecota_bio_v2_competing_risks.md
#
# Usage:
#   Rscript models/78_pecota_bio_v2_competing_risks.R --smoke
#   Rscript models/78_pecota_bio_v2_competing_risks.R --full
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
  library(plotly)
  library(htmlwidgets)
  library(scales)
})

t0_start <- proc.time()[["elapsed"]]
args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args

repo <- normalizePath(".")
lake <- mlbr::default_lake()

out_dir <- if (is_smoke) file.path(tempdir(), "exp078_smoke") else file.path(lake, "data", "processed")
fig_dir <- if (is_smoke) out_dir else file.path(repo, "models")
site_asset_dir <- if (is_smoke) out_dir else file.path(repo, "site", "assets")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(fig_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(site_asset_dir, showWarnings = FALSE, recursive = TRUE)

N_BOOT <- if (is_smoke) 120L else 4000L
SEED_BOOT <- 2026078L
LAMBDA_GRID <- 10^seq(1.5, -4, length.out = 55)

cat(sprintf("=== EXP-078 PECOTA-Bio v2 (%s | N_BOOT=%d) ===\n",
            if (is_smoke) "SMOKE" else "FULL", N_BOOT))

# ==============================================================================
# 1. DuckDB Full-Population Aggregation + Start-by-Start Trajectory Slopes
# ==============================================================================
con <- mlbr::lake_duckdb()
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")

min_statcast_year <- if (is_smoke) 2022L else 2018L

cat("-> Querying pitcher season aggregates + start-by-start OLS velocity/arm slopes...\n")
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
    AVG(release_extension) FILTER (WHERE pitch_type IN ('FF','SI','FC')) AS ext_ff,
    AVG(release_spin_rate) FILTER (WHERE pitch_type IN ('FF','SI','FC')) AS spin_ff
  FROM v_statcast_features
  WHERE game_year >= %d AND game_year <= 2026 AND game_type = 'R'
  GROUP BY 1, 2
),
game_p AS (
  SELECT
    sf.pitcher AS mlbam_id,
    sf.game_year,
    sf.game_pk,
    MIN(sf.game_date) AS game_date,
    DATE_DIFF('day', MAKE_DATE(CAST(sf.game_year AS INTEGER), 3, 25), MIN(sf.game_date)) / 30.0 AS month_x,
    COUNT(*) AS g_pitches,
    AVG(sf.release_speed) FILTER (WHERE sf.pitch_type IN ('FF','SI','FC')) AS g_v_ff,
    AVG(sb.arm_angle) AS g_arm_angle
  FROM v_statcast_features sf
  LEFT JOIN v_statcast_biomechanics sb
    ON sf.game_pk = sb.game_pk
   AND sf.at_bat_number = sb.at_bat_number
   AND sf.pitch_number = sb.pitch_number
   AND sf.game_year = sb.game_year
  WHERE sf.game_year >= 2020 AND sf.game_year <= 2026 AND sf.game_type = 'R'
  GROUP BY 1, 2, 3
),
game_p_rn AS (
  SELECT *,
    ROW_NUMBER() OVER (PARTITION BY mlbam_id, game_year ORDER BY game_date DESC, game_pk DESC) AS rn_desc
  FROM game_p
),
traj_p AS (
  SELECT
    mlbam_id,
    game_year,
    COUNT(*) FILTER (WHERE g_v_ff IS NOT NULL) AS n_ff_games,
    REGR_SLOPE(g_v_ff, month_x) AS v_ff_slope_30d,
    AVG(g_v_ff) FILTER (WHERE rn_desc <= 5) - AVG(g_v_ff) AS v_ff_last5_diff,
    REGR_SLOPE(g_arm_angle, month_x) AS arm_angle_slope_30d,
    MAX(g_pitches) AS pitches_per_game_max,
    AVG(CASE WHEN g_pitches >= 95 THEN 1.0 ELSE 0.0 END) AS share_95p_games
  FROM game_p_rn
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
    ANY_VALUE(birth_month) AS birth_month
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
  traj_p.n_ff_games,
  traj_p.v_ff_slope_30d,
  traj_p.v_ff_last5_diff,
  traj_p.arm_angle_slope_30d,
  traj_p.pitches_per_game_max,
  traj_p.share_95p_games,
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
LEFT JOIN traj_p ON sf_p.mlbam_id = traj_p.mlbam_id AND sf_p.game_year = traj_p.game_year
LEFT JOIN sb_p   ON sf_p.mlbam_id = sb_p.mlbam_id   AND sf_p.game_year = sb_p.game_year
LEFT JOIN pn_p   ON sf_p.mlbam_id = pn_p.mlbam_id   AND sf_p.game_year = pn_p.game_year
LEFT JOIN bio    ON sf_p.mlbam_id = bio.mlbam_id
", min_statcast_year)

pitcher_seasons <- DBI::dbGetQuery(con, pitcher_sql) |> as_tibble()

# Compute H2 vs H1 pitch-mix Jensen-Shannon Divergence (JSD)
cat("-> Computing H2-vs-H1 pitch-mix Jensen-Shannon divergence...\n")
mix_sql <- "
SELECT
  pitcher AS mlbam_id,
  game_year,
  CASE WHEN EXTRACT(MONTH FROM game_date) <= 6 THEN 'H1' ELSE 'H2' END AS half_lbl,
  CASE
    WHEN pitch_type IN ('FF') THEN 'FF'
    WHEN pitch_type IN ('SI') THEN 'SI'
    WHEN pitch_type IN ('FC') THEN 'FC'
    WHEN pitch_type IN ('SL','ST','SV') THEN 'SL'
    WHEN pitch_type IN ('CU','KC','CS') THEN 'CU'
    WHEN pitch_type IN ('CH','FS','FO') THEN 'CH'
    ELSE 'OT'
  END AS p_grp,
  COUNT(*) AS n
FROM v_statcast_features
WHERE game_year BETWEEN 2020 AND 2026 AND game_type = 'R' AND pitch_type IS NOT NULL
GROUP BY 1, 2, 3, 4
"
mix_raw <- DBI::dbGetQuery(con, mix_sql) |> as_tibble()
mix_jsd <- mix_raw |>
  group_by(mlbam_id, game_year, half_lbl) |>
  mutate(tot = sum(n), prop = n / tot) |>
  ungroup() |>
  select(mlbam_id, game_year, p_grp, half_lbl, prop) |>
  pivot_wider(names_from = half_lbl, values_from = prop, values_fill = 0.0) |>
  mutate(
    m = 0.5 * (H1 + H2),
    kl1 = ifelse(H1 > 0, H1 * log2(H1 / m), 0.0),
    kl2 = ifelse(H2 > 0, H2 * log2(H2 / m), 0.0)
  ) |>
  group_by(mlbam_id, game_year) |>
  summarise(
    has_both = (sum(H1) > 0.5) & (sum(H2) > 0.5),
    pitch_mix_jsd = ifelse(has_both, 0.5 * sum(kl1 + kl2), 0.0),
    .groups = "drop"
  ) |>
  select(mlbam_id, game_year, pitch_mix_jsd)

pitcher_seasons <- pitcher_seasons |>
  left_join(mix_jsd, by = c("mlbam_id", "game_year")) |>
  mutate(pitch_mix_jsd = coalesce(pitch_mix_jsd, 0.0))

cat(sprintf("   -> Pitcher season-rows: %d\n", nrow(pitcher_seasons)))

cat("-> Querying hitter season aggregates + bat-speed p90/fast-swing/OLS slope...\n")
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
    QUANTILE_CONT(sb.bat_speed_dbl, 0.90) AS bat_speed_p90,
    AVG(CASE WHEN sb.bat_speed_dbl >= 75.0 THEN 1.0 ELSE 0.0 END) FILTER (WHERE sb.bat_speed_dbl IS NOT NULL) AS fast_swing_rate,
    AVG(sb.swing_length_dbl) AS swing_length,
    AVG(CAST(sb.is_squared_up AS DOUBLE)) FILTER (WHERE sb.bat_speed_dbl IS NOT NULL) AS sq_rate,
    AVG(CAST(sb.is_blast AS DOUBLE)) FILTER (WHERE sb.bat_speed_dbl IS NOT NULL) AS blast_rate,
    AVG(CAST(sb.is_blast AS DOUBLE)) FILTER (WHERE sb.bat_speed_dbl IS NOT NULL AND EXTRACT(MONTH FROM sb.game_date) <= 6) AS blast_h1,
    AVG(CAST(sb.is_blast AS DOUBLE)) FILTER (WHERE sb.bat_speed_dbl IS NOT NULL AND EXTRACT(MONTH FROM sb.game_date) >= 7) AS blast_h2
  FROM v_statcast_biomechanics sb
  INNER JOIN v_statcast_features sf
    ON sb.game_pk = sf.game_pk
   AND sb.at_bat_number = sf.at_bat_number
   AND sb.pitch_number = sf.pitch_number
   AND sb.game_year = sf.game_year
  WHERE sb.game_year >= 2023 AND sb.game_year <= 2026 AND sf.game_type = 'R'
  GROUP BY 1, 2
),
game_b AS (
  SELECT
    sb.batter AS mlbam_id,
    sb.game_year,
    sb.game_pk,
    DATE_DIFF('day', MAKE_DATE(CAST(sb.game_year AS INTEGER), 3, 25), MIN(sb.game_date)) / 30.0 AS month_x,
    AVG(sb.bat_speed_dbl) AS g_bat_speed
  FROM v_statcast_biomechanics sb
  INNER JOIN v_statcast_features sf
    ON sb.game_pk = sf.game_pk
   AND sb.at_bat_number = sf.at_bat_number
   AND sb.pitch_number = sf.pitch_number
   AND sb.game_year = sf.game_year
  WHERE sb.game_year >= 2023 AND sb.game_year <= 2026 AND sf.game_type = 'R' AND sb.bat_speed_dbl IS NOT NULL
  GROUP BY 1, 2, 3
),
traj_b AS (
  SELECT
    mlbam_id,
    game_year,
    REGR_SLOPE(g_bat_speed, month_x) AS bat_speed_slope_30d
  FROM game_b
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
  sb_b.bat_speed_p90,
  sb_b.fast_swing_rate,
  sb_b.swing_length,
  sb_b.sq_rate,
  sb_b.blast_rate,
  COALESCE(sb_b.blast_h2 - sb_b.blast_h1, 0.0) AS blast_rate_h2_minus_h1,
  COALESCE(traj_b.bat_speed_slope_30d, 0.0) AS bat_speed_slope_30d,
  bio.player_name,
  (sf_b.game_year - bio.birth_year) + (7.0 - COALESCE(bio.birth_month, 7)) / 12.0 AS age
FROM sf_b
LEFT JOIN sb_b   ON sf_b.mlbam_id = sb_b.mlbam_id   AND sf_b.game_year = sb_b.game_year
LEFT JOIN traj_b ON sf_b.mlbam_id = traj_b.mlbam_id AND sf_b.game_year = traj_b.game_year
LEFT JOIN bio    ON sf_b.mlbam_id = bio.mlbam_id
", min_statcast_year)

hitter_seasons <- DBI::dbGetQuery(con, hitter_sql) |> as_tibble()
cat(sprintf("   -> Hitter season-rows: %d\n", nrow(hitter_seasons)))

# ==============================================================================
# 2. Construct Competing-Risks 3-State Panels (S0, S1, S2)
# ==============================================================================
build_pitcher_cr_panel <- function(df, train_years) {
  lg_means <- df |>
    filter(bf >= 50) |>
    group_by(game_year) |>
    summarise(
      lg_k_bb = weighted.mean(k_bb_pct, bf, na.rm = TRUE),
      lg_fip  = weighted.mean(fip_proxy, bf, na.rm = TRUE),
      .groups = "drop"
    )
  base <- df |> left_join(lg_means, by = "game_year")

  lag1 <- base |> transmute(
    mlbam_id, game_year = game_year + 1L,
    bf_m1 = bf, k_bb_m1 = k_bb_pct, fip_m1 = fip_proxy,
    v_ff_m1 = v_ff, ext_ff_m1 = ext_ff, spin_ff_m1 = spin_ff,
    arm_angle_m1 = arm_angle, pn21_csw_m1 = pn21_csw
  )
  lag2 <- base |> transmute(
    mlbam_id, game_year = game_year + 2L,
    bf_m2 = bf, k_bb_m2 = k_bb_pct, fip_m2 = fip_proxy
  )
  lead1 <- base |> transmute(
    mlbam_id, game_year = game_year - 1L,
    bf_next = bf, k_bb_next = k_bb_pct
  )

  panel <- base |>
    filter(game_year >= min(train_years), game_year <= 2025L,
           bf >= 100L, !is.na(age), n_ff >= 30L, coalesce(n_ff_games, 0L) >= 4L,
           !is.na(v_ff), !is.na(ext_ff), !is.na(arm_angle), !is.na(pn21_csw)) |>
    left_join(lag1, by = c("mlbam_id", "game_year")) |>
    left_join(lag2, by = c("mlbam_id", "game_year")) |>
    left_join(lead1, by = c("mlbam_id", "game_year")) |>
    mutate(
      bf_next = coalesce(bf_next, 0L),
      w0 = 5 * bf, w1 = 4 * coalesce(bf_m1, 0L), w2 = 3 * coalesce(bf_m2, 0L),
      m_prior = 5 * 200,
      marcel_k_bb = (w0 * k_bb_pct + w1 * coalesce(k_bb_m1, lg_k_bb) +
                     w2 * coalesce(k_bb_m2, lg_k_bb) + m_prior * lg_k_bb) / (w0 + w1 + w2 + m_prior),
      marcel_fip  = (w0 * fip_proxy + w1 * coalesce(fip_m1, lg_fip) +
                     w2 * coalesce(fip_m2, lg_fip) + m_prior * lg_fip) / (w0 + w1 + w2 + m_prior),
      age_c = age - 29.0,
      age_c2 = (age - 29.0)^2,
      age_over30 = pmax(0, age - 30.0),
      log_bf = log1p(bf),
      bf_ratio_m1 = ifelse(!is.na(bf_m1) & bf_m1 > 0, pmin(bf / bf_m1, 3.0), 1.0),
      # Clip extreme slopes from short stints to [-3, 3] mph / [-10, 10] deg per 30d
      v_ff_slope_30d = pmin(pmax(coalesce(v_ff_slope_30d, 0.0), -3.0), 3.0),
      v_ff_last5_diff = pmin(pmax(coalesce(v_ff_last5_diff, 0.0), -4.0), 4.0),
      arm_angle_slope_30d = pmin(pmax(coalesce(arm_angle_slope_30d, 0.0), -10.0), 10.0),
      dv_ff_yoy = coalesce(v_ff - v_ff_m1, 0.0),
      dext_yoy = coalesce(ext_ff - ext_ff_m1, 0.0),
      dspin_yoy = coalesce(spin_ff - spin_ff_m1, 0.0),
      darm_angle_yoy = coalesce(arm_angle - arm_angle_m1, 0.0),
      has_yoy_bio = as.numeric(!is.na(v_ff_m1)),
      age_x_dv_ff = age_c * dv_ff_yoy,
      dpn21_csw_yoy = coalesce(pn21_csw - pn21_csw_m1, 0.0),
      split = case_when(
        game_year %in% train_years ~ "train",
        game_year == 2024L ~ "val",
        game_year == 2025L ~ "test",
        TRUE ~ "other"
      ),
      bf_collapse = bf_next <= 0.50 * bf
    )

  sd_train_kbb <- panel |>
    filter(split == "train", !bf_collapse, !is.na(k_bb_next)) |>
    summarise(s = sd(k_bb_next - k_bb_pct, na.rm = TRUE)) |>
    pull(s)

  panel |>
    mutate(
      skill_cliff = (!bf_collapse) & !is.na(k_bb_next) & ((k_bb_next - k_bb_pct) <= -sd_train_kbb),
      state = factor(case_when(
        bf_collapse ~ "S1",
        skill_cliff ~ "S2",
        TRUE        ~ "S0"
      ), levels = c("S0", "S1", "S2")),
      sd_train_ref = sd_train_kbb
    )
}

build_hitter_cr_panel <- function(df) {
  lg_means <- df |>
    filter(pa >= 100) |>
    group_by(game_year) |>
    summarise(
      lg_woba = weighted.mean(woba, pa, na.rm = TRUE),
      lg_iso  = weighted.mean(iso, pa, na.rm = TRUE),
      .groups = "drop"
    )
  base <- df |> left_join(lg_means, by = "game_year")

  lag1 <- base |> transmute(
    mlbam_id, game_year = game_year + 1L,
    pa_m1 = pa, woba_m1 = woba, iso_m1 = iso,
    bat_speed_m1 = bat_speed, swing_length_m1 = swing_length
  )
  lag2 <- base |> transmute(
    mlbam_id, game_year = game_year + 2L,
    pa_m2 = pa, woba_m2 = woba, iso_m2 = iso
  )
  lead1 <- base |> transmute(
    mlbam_id, game_year = game_year - 1L,
    pa_next = pa, woba_next = woba, iso_next = iso
  )

  panel <- base |>
    filter(game_year >= 2023L, game_year <= 2025L,
           pa >= 150L, !is.na(age), coalesce(n_swings_bt, 0L) >= 50L,
           !is.na(bat_speed), !is.na(swing_length)) |>
    left_join(lag1, by = c("mlbam_id", "game_year")) |>
    left_join(lag2, by = c("mlbam_id", "game_year")) |>
    left_join(lead1, by = c("mlbam_id", "game_year")) |>
    mutate(
      pa_next = coalesce(pa_next, 0L),
      w0 = 5 * pa, w1 = 4 * coalesce(pa_m1, 0L), w2 = 3 * coalesce(pa_m2, 0L),
      m_prior = 5 * 200,
      marcel_woba = (w0 * woba + w1 * coalesce(woba_m1, lg_woba) +
                     w2 * coalesce(woba_m2, lg_woba) + m_prior * lg_woba) / (w0 + w1 + w2 + m_prior),
      marcel_iso  = (w0 * iso + w1 * coalesce(iso_m1, lg_iso) +
                     w2 * coalesce(iso_m2, lg_iso) + m_prior * lg_iso) / (w0 + w1 + w2 + m_prior),
      age_c = age - 29.0,
      age_c2 = (age - 29.0)^2,
      age_over30 = pmax(0, age - 30.0),
      log_pa = log1p(pa),
      pa_ratio_m1 = ifelse(!is.na(pa_m1) & pa_m1 > 0, pmin(pa / pa_m1, 3.0), 1.0),
      bat_speed_slope_30d = pmin(pmax(coalesce(bat_speed_slope_30d, 0.0), -3.0), 3.0),
      dbat_speed_yoy = coalesce(bat_speed - bat_speed_m1, 0.0),
      dswing_len_yoy = coalesce(swing_length - swing_length_m1, 0.0),
      has_yoy_bio = as.numeric(!is.na(bat_speed_m1)),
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

  panel |>
    mutate(
      skill_cliff = (!pa_collapse) & !is.na(woba_next) & ((woba_next - woba) <= -sd_train_woba),
      state = factor(case_when(
        pa_collapse ~ "S1",
        skill_cliff ~ "S2",
        TRUE        ~ "S0"
      ), levels = c("S0", "S1", "S2")),
      sd_train_ref = sd_train_woba
    )
}

p_train_yrs <- if (is_smoke) 2023L else 2020L:2023L
p_panel <- build_pitcher_cr_panel(pitcher_seasons, p_train_yrs)
b_panel <- build_hitter_cr_panel(hitter_seasons)

cat(sprintf("-> Cohort A Pitchers: train=%d, val=%d, test=%d | 2026 States: S0=%.1f%%, S1=%.1f%%, S2=%.1f%%\n",
            sum(p_panel$split == "train"), sum(p_panel$split == "val"), sum(p_panel$split == "test"),
            100 * mean(p_panel$state[p_panel$split == "test"] == "S0"),
            100 * mean(p_panel$state[p_panel$split == "test"] == "S1"),
            100 * mean(p_panel$state[p_panel$split == "test"] == "S2")))
cat(sprintf("-> Cohort B Hitters : train=%d, val=%d, test=%d | 2026 States: S0=%.1f%%, S1=%.1f%%, S2=%.1f%%\n",
            sum(b_panel$split == "train"), sum(b_panel$split == "val"), sum(b_panel$split == "test"),
            100 * mean(b_panel$state[b_panel$split == "test"] == "S0"),
            100 * mean(b_panel$state[b_panel$split == "test"] == "S1"),
            100 * mean(b_panel$state[b_panel$split == "test"] == "S2")))

# ==============================================================================
# 3. Leakage-Free Multinomial & Gaussian Ridge + Clustered Bootstrap Engine
# ==============================================================================
prep_matrix <- function(df, cols, med_map = NULL, scale_map = NULL) {
  X <- as.matrix(df[, cols, drop = FALSE])
  storage.mode(X) <- "double"
  if (is.null(med_map)) {
    med_map <- apply(X, 2, function(v) { m <- median(v, na.rm = TRUE); if (is.na(m)) 0.0 else m })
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

multiclass_ll_vec <- function(y_fac, P) {
  idx <- cbind(seq_along(y_fac), as.integer(y_fac))
  pc <- pmin(pmax(P[idx], 1e-6), 1 - 1e-6)
  -log(pc)
}

bin_ll_vec <- function(y, p) {
  pc <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  -(y * log(pc) + (1 - y) * log(1 - pc))
}

fit_multinomial_ridge <- function(df, feat_cols) {
  tr <- filter(df, split == "train")
  va <- filter(df, split == "val")
  te <- filter(df, split == "test")
  trva <- filter(df, split %in% c("train", "val"))

  p_tr <- prep_matrix(tr, feat_cols)
  p_va <- prep_matrix(va, feat_cols, p_tr$med_map, p_tr$scale_map)

  fit_val <- glmnet::glmnet(p_tr$X, tr$state, family = "multinomial", alpha = 0,
                            lambda = LAMBDA_GRID, standardize = FALSE)
  pred_va_arr <- predict(fit_val, newx = p_va$X, type = "response")

  val_losses <- apply(pred_va_arr, 3, function(P) mean(multiclass_ll_vec(va$state, P)))
  best_idx <- which.min(val_losses)
  best_lambda <- fit_val$lambda[best_idx]

  p_tv <- prep_matrix(trva, feat_cols)
  p_te <- prep_matrix(te, feat_cols, p_tv$med_map, p_tv$scale_map)
  fit_final <- glmnet::glmnet(p_tv$X, trva$state, family = "multinomial", alpha = 0,
                              lambda = best_lambda, standardize = FALSE)
  P_te <- predict(fit_final, newx = p_te$X, type = "response", s = best_lambda)[, , 1]
  colnames(P_te) <- levels(trva$state)

  co_list <- coef(fit_final, s = best_lambda)
  list(best_lambda = best_lambda, val_loss = val_losses[best_idx], P_te = P_te, coefs = co_list)
}

fit_gaussian_ridge <- function(df, target_col, feat_cols) {
  tr <- filter(df, split == "train")
  va <- filter(df, split == "val")
  te <- filter(df, split == "test")
  trva <- filter(df, split %in% c("train", "val"))

  p_tr <- prep_matrix(tr, feat_cols)
  p_va <- prep_matrix(va, feat_cols, p_tr$med_map, p_tr$scale_map)
  fit_val <- glmnet::glmnet(p_tr$X, tr[[target_col]], family = "gaussian", alpha = 0,
                            lambda = LAMBDA_GRID, standardize = FALSE)
  pred_va_mat <- predict(fit_val, newx = p_va$X, type = "response")
  val_losses <- apply(pred_va_mat, 2, function(pr) sqrt(mean((pr - va[[target_col]])^2)))
  best_idx <- which.min(val_losses)
  best_lambda <- fit_val$lambda[best_idx]

  p_tv <- prep_matrix(trva, feat_cols)
  p_te <- prep_matrix(te, feat_cols, p_tv$med_map, p_tv$scale_map)
  fit_final <- glmnet::glmnet(p_tv$X, trva[[target_col]], family = "gaussian", alpha = 0,
                              lambda = best_lambda, standardize = FALSE)
  te_pred <- as.numeric(predict(fit_final, newx = p_te$X, type = "response", s = best_lambda))
  co <- as.numeric(coef(fit_final, s = best_lambda))
  names(co) <- c("(Intercept)", feat_cols)
  list(best_lambda = best_lambda, val_loss = val_losses[best_idx], test_pred = te_pred, coefs = co)
}

boot_paired_vec <- function(ids, loss_m, loss_0, higher_better = FALSE, n_boot = N_BOOT, seed = SEED_BOOT) {
  set.seed(seed)
  u_ids <- unique(ids); n_u <- length(u_ids)
  idx_by_id <- split(seq_along(ids), ids)
  pt_m <- mean(loss_m); pt_0 <- mean(loss_0); delta_pt <- pt_m - pt_0
  draws <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    samp <- sample.int(n_u, n_u, replace = TRUE)
    idx <- unlist(idx_by_id[samp], use.names = FALSE)
    draws[b] <- mean(loss_m[idx]) - mean(loss_0[idx])
  }
  ci <- as.numeric(quantile(draws, c(0.025, 0.975)))
  se <- sd(draws)
  p_imp <- if (higher_better) mean(draws > 0) else mean(draws < 0)
  pass <- if (higher_better) (ci[1] > 0) else (ci[2] < 0)
  tibble(m0_val = pt_0, model_val = pt_m, delta = delta_pt, ci_lo = ci[1], ci_hi = ci[2],
         se_boot = se, mde_80 = 2.8 * se, p_improve = p_imp, pass_gate = pass)
}

boot_paired_rmse <- function(ids, y, pm, p0, n_boot = N_BOOT, seed = SEED_BOOT) {
  set.seed(seed)
  u_ids <- unique(ids); n_u <- length(u_ids)
  idx_by_id <- split(seq_along(ids), ids)
  pt_m <- sqrt(mean((pm - y)^2)); pt_0 <- sqrt(mean((p0 - y)^2)); delta_pt <- pt_m - pt_0
  draws <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    samp <- sample.int(n_u, n_u, replace = TRUE)
    idx <- unlist(idx_by_id[samp], use.names = FALSE)
    draws[b] <- sqrt(mean((pm[idx] - y[idx])^2)) - sqrt(mean((p0[idx] - y[idx])^2))
  }
  ci <- as.numeric(quantile(draws, c(0.025, 0.975)))
  se <- sd(draws)
  tibble(m0_val = pt_0, model_val = pt_m, delta = delta_pt, ci_lo = ci[1], ci_hi = ci[2],
         se_boot = se, mde_80 = 2.8 * se, p_improve = mean(draws < 0), pass_gate = (ci[2] < 0))
}

boot_paired_auc <- function(ids, y_bin, pm, p0, n_boot = N_BOOT, seed = SEED_BOOT) {
  set.seed(seed)
  u_ids <- unique(ids); n_u <- length(u_ids)
  idx_by_id <- split(seq_along(ids), ids)
  pt_m <- as.numeric(pROC::auc(y_bin, pm, quiet = TRUE))
  pt_0 <- as.numeric(pROC::auc(y_bin, p0, quiet = TRUE))
  draws <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    samp <- sample.int(n_u, n_u, replace = TRUE)
    idx <- unlist(idx_by_id[samp], use.names = FALSE)
    if (length(unique(y_bin[idx])) < 2L) { draws[b] <- NA_real_; next }
    draws[b] <- as.numeric(pROC::auc(y_bin[idx], pm[idx], quiet = TRUE)) -
                as.numeric(pROC::auc(y_bin[idx], p0[idx], quiet = TRUE))
  }
  draws <- draws[is.finite(draws)]
  ci <- as.numeric(quantile(draws, c(0.025, 0.975)))
  se <- sd(draws)
  tibble(m0_val = pt_0, model_val = pt_m, delta = pt_m - pt_0, ci_lo = ci[1], ci_hi = ci[2],
         se_boot = se, mde_80 = 2.8 * se, p_improve = mean(draws > 0), pass_gate = (ci[1] > 0))
}

# ==============================================================================
# 4. Run Competing-Risks Ladders & Clean Hawk-Eye ISO Bridge
# ==============================================================================
p_M0 <- c("marcel_k_bb", "marcel_fip", "age_c", "age_c2", "age_over30", "log_bf", "bf_ratio_m1", "is_sp")
p_bio_traj <- c("v_ff", "v_ff_slope_30d", "v_ff_last5_diff", "dv_ff_yoy", "ext_ff", "dext_yoy",
                "spin_ff", "dspin_yoy", "arm_angle", "arm_angle_sd", "arm_angle_slope_30d",
                "darm_angle_yoy", "ivb_above_slot", "pitch_mix_jsd", "pitches_per_game_max",
                "share_95p_games", "has_yoy_bio", "age_x_dv_ff")
p_pn <- c("pn21_csw", "pn21_p_k", "pn21_ewoba_bip", "pn21_next_entropy", "dpn21_csw_yoy")

b_M0 <- c("marcel_woba", "marcel_iso", "k_pct", "age_c", "age_c2", "age_over30", "log_pa", "pa_ratio_m1")
b_bio_traj <- c("bat_speed", "bat_speed_p90", "fast_swing_rate", "swing_length", "sq_rate",
                "blast_rate", "bat_speed_slope_30d", "blast_rate_h2_minus_h1",
                "dbat_speed_yoy", "dswing_len_yoy", "has_yoy_bio")

eval_cr_cohort <- function(df, cohort_name, ladder) {
  te <- filter(df, split == "test")
  fits <- lapply(ladder, function(cols) fit_multinomial_ridge(df, cols))
  names(fits) <- names(ladder)
  P0 <- fits[[1]]$P_te

  rows <- list()
  for (m in names(fits)) {
    Pm <- fits[[m]]$P_te
    # Multiclass LogLoss
    rows[[length(rows) + 1L]] <- boot_paired_vec(
      te$mlbam_id, multiclass_ll_vec(te$state, Pm), multiclass_ll_vec(te$state, P0)
    ) |> mutate(cohort = cohort_name, task = "Competing Risks (3-State)", model = m, metric = "multiclass_ll",
                n_test = nrow(te), best_lambda = fits[[m]]$best_lambda, val_loss = fits[[m]]$val_loss)
    # S1: Workload/IL Collapse
    y_s1 <- as.integer(te$state == "S1")
    rows[[length(rows) + 1L]] <- boot_paired_vec(
      te$mlbam_id, bin_ll_vec(y_s1, Pm[, "S1"]), bin_ll_vec(y_s1, P0[, "S1"])
    ) |> mutate(cohort = cohort_name, task = "S1: Workload/IL Collapse", model = m, metric = "logloss",
                n_test = nrow(te), best_lambda = fits[[m]]$best_lambda, val_loss = fits[[m]]$val_loss)
    rows[[length(rows) + 1L]] <- boot_paired_auc(te$mlbam_id, y_s1, Pm[, "S1"], P0[, "S1"]) |>
      mutate(cohort = cohort_name, task = "S1: Workload/IL Collapse", model = m, metric = "auc",
             n_test = nrow(te), best_lambda = fits[[m]]$best_lambda, val_loss = fits[[m]]$val_loss)
    # S2: Healthy Skill Cliff
    y_s2 <- as.integer(te$state == "S2")
    rows[[length(rows) + 1L]] <- boot_paired_vec(
      te$mlbam_id, bin_ll_vec(y_s2, Pm[, "S2"]), bin_ll_vec(y_s2, P0[, "S2"])
    ) |> mutate(cohort = cohort_name, task = "S2: Healthy Skill Cliff", model = m, metric = "logloss",
                n_test = nrow(te), best_lambda = fits[[m]]$best_lambda, val_loss = fits[[m]]$val_loss)
    rows[[length(rows) + 1L]] <- boot_paired_auc(te$mlbam_id, y_s2, Pm[, "S2"], P0[, "S2"]) |>
      mutate(cohort = cohort_name, task = "S2: Healthy Skill Cliff", model = m, metric = "auc",
             n_test = nrow(te), best_lambda = fits[[m]]$best_lambda, val_loss = fits[[m]]$val_loss)
  }
  list(summary = bind_rows(rows), fits = fits, te = te)
}

cat("-> Fitting Pitcher Competing-Risks Ladder (M0, M1_BioTraj, M3_Full)...\n")
res_p_cr <- eval_cr_cohort(p_panel, "Pitcher", list(
  M0 = p_M0,
  M1_BioTraj = c(p_M0, p_bio_traj),
  M3_Full = c(p_M0, p_bio_traj, p_pn)
))

cat("-> Fitting Hitter Competing-Risks Ladder (M0, M1_BioTraj — no PitchNet per ADR-076)...\n")
res_b_cr <- eval_cr_cohort(b_panel, "Hitter", list(
  M0 = b_M0,
  M1_BioTraj = c(b_M0, b_bio_traj)
))

cat("-> Fitting Clean Hawk-Eye Hitter ISO Power Bridge (M0_ISO vs M1_Bio_ISO)...\n")
b_surv <- filter(b_panel, survived_150, !is.na(iso_next))
b_surv_te <- filter(b_surv, split == "test")
fit_iso_0 <- fit_gaussian_ridge(b_surv, "iso_next", b_M0)
fit_iso_1 <- fit_gaussian_ridge(b_surv, "iso_next", c(b_M0, b_bio_traj))

iso_rows <- bind_rows(
  boot_paired_rmse(b_surv_te$mlbam_id, b_surv_te$iso_next, fit_iso_0$test_pred, fit_iso_0$test_pred) |>
    mutate(cohort = "Hitter", task = "ISO Power Bridge (t+1)", model = "M0_ISO", metric = "rmse",
           n_test = nrow(b_surv_te), best_lambda = fit_iso_0$best_lambda, val_loss = fit_iso_0$val_loss),
  boot_paired_rmse(b_surv_te$mlbam_id, b_surv_te$iso_next, fit_iso_1$test_pred, fit_iso_0$test_pred) |>
    mutate(cohort = "Hitter", task = "ISO Power Bridge (t+1)", model = "M1_Bio_ISO", metric = "rmse",
           n_test = nrow(b_surv_te), best_lambda = fit_iso_1$best_lambda, val_loss = fit_iso_1$val_loss)
)

summary_tbl <- bind_rows(res_p_cr$summary, res_b_cr$summary, iso_rows) |>
  select(cohort, task, model, metric, n_test, m0_val, model_val, delta,
         ci_lo, ci_hi, se_boot, mde_80, p_improve, pass_gate, val_loss, best_lambda)

cat("\n=== EXP-078 LOCKED 2026 OOS SUMMARY ===\n")
print(summary_tbl |> select(cohort, task, model, metric, model_val, delta, ci_lo, ci_hi, p_improve, pass_gate),
      n = 40, width = 145)

cr_pass <- summary_tbl |>
  filter(model != "M0", metric %in% c("multiclass_ll", "logloss"), pass_gate) |>
  nrow() > 0L
iso_pass <- summary_tbl |>
  filter(model == "M1_Bio_ISO", metric == "rmse", pass_gate) |>
  nrow() > 0L

gate_status <- if (cr_pass && iso_pass) {
  "VALIDATED"
} else if (cr_pass || iso_pass) {
  "PARTIAL"
} else {
  "REJECTED"
}
cat(sprintf("\n>>> EXP-078 PRE-REGISTERED GATE VERDICT: %s (cr_pass=%s, iso_pass=%s)\n",
            gate_status, cr_pass, iso_pass))

# ==============================================================================
# 5. Materialize Gold ZSTD Parquet Outputs
# ==============================================================================
p_oos_2026 <- res_p_cr$te |>
  mutate(
    p_S1_M0 = res_p_cr$fits$M0$P_te[, "S1"],
    p_S2_M0 = res_p_cr$fits$M0$P_te[, "S2"],
    p_S1_M1 = res_p_cr$fits$M1_BioTraj$P_te[, "S1"],
    p_S2_M1 = res_p_cr$fits$M1_BioTraj$P_te[, "S2"],
    p_S1_M3 = res_p_cr$fits$M3_Full$P_te[, "S1"],
    p_S2_M3 = res_p_cr$fits$M3_Full$P_te[, "S2"]
  )

b_oos_2026 <- res_b_cr$te |>
  mutate(
    p_S1_M0 = res_b_cr$fits$M0$P_te[, "S1"],
    p_S2_M0 = res_b_cr$fits$M0$P_te[, "S2"],
    p_S1_M1 = res_b_cr$fits$M1_BioTraj$P_te[, "S1"],
    p_S2_M1 = res_b_cr$fits$M1_BioTraj$P_te[, "S2"]
  ) |>
  left_join(
    b_surv_te |>
      transmute(mlbam_id, pred_iso_M0 = fit_iso_0$test_pred, pred_iso_M1 = fit_iso_1$test_pred),
    by = "mlbam_id"
  )

summary_export <- summary_tbl |> mutate(gate_status = gate_status)

arrow::write_parquet(p_oos_2026,     file.path(out_dir, "exp078_pecota_bio_v2_pitcher_oos_2026.parquet"), compression = "zstd")
arrow::write_parquet(b_oos_2026,     file.path(out_dir, "exp078_pecota_bio_v2_hitter_oos_2026.parquet"),  compression = "zstd")
arrow::write_parquet(summary_export, file.path(out_dir, "exp078_pecota_bio_v2_summary.parquet"),          compression = "zstd")

# ==============================================================================
# 6. Publication-Grade Dark Cyber 4-Asset Figures (.png, .rds < 5MB, .parquet, .html)
# ==============================================================================
theme_exp078 <- function() {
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

# --- Figure 1: Competing-Risks Delta vs M0 (S1 vs S2 vs Multiclass) ---
make_fig78_1 <- function(df_d) {
  force(df_d)
  ggplot(df_d, aes(x = delta_bps, y = task_lbl, color = pass_lbl)) +
    geom_vline(xintercept = 0, linetype = "dashed", color = "#f59e0b", linewidth = 0.7) +
    geom_errorbar(aes(xmin = ci_lo_bps, xmax = ci_hi_bps), width = 0.22, linewidth = 0.95, orientation = "y") +
    geom_point(size = 3.1) +
    facet_wrap(~ cohort, scales = "free") +
    scale_color_manual(values = c("Pass Gate (95% CI < 0)" = "#10b981", "CI Spans Zero" = "#94a3b8")) +
    labs(
      title = "EXP-078 PECOTA-Bio v2: Competing-Risks & ISO Power Bridge Delta vs. M0 (Locked 2026 OOS)",
      subtitle = "Player-clustered 4,000-rep bootstrap 95% CIs (bps = x10,000; negative = error reduction)",
      x = "Paired Delta vs. M0 Marcel Baseline (bps)",
      y = "",
      color = "Pre-Registered Gate",
      caption = sprintf("Verdict: %s | M1_BioTraj adds start-by-start velocity/bat-speed slopes & pitch-mix JSD", gate_status)
    ) +
    theme_exp078() +
    theme(legend.position = "bottom")
}

fig1_df <- summary_tbl |>
  filter(model %in% c("M1_BioTraj", "M1_Bio_ISO"),
         metric %in% c("multiclass_ll", "logloss", "rmse")) |>
  mutate(
    delta_bps = delta * 10000, ci_lo_bps = ci_lo * 10000, ci_hi_bps = ci_hi * 10000,
    task_lbl = paste0(task, " [", toupper(metric), "]"),
    pass_lbl = ifelse(pass_gate, "Pass Gate (95% CI < 0)", "CI Spans Zero")
  )
fig1_gg <- make_fig78_1(fig1_df)
fig1_ly <- plotly::plot_ly(
  fig1_df, x = ~delta_bps, y = ~paste0(cohort, ": ", task_lbl), color = ~pass_lbl,
  colors = c("Pass Gate (95% CI < 0)" = "#10b981", "CI Spans Zero" = "#94a3b8"),
  type = "scatter", mode = "markers",
  error_x = list(type = "data", symmetric = FALSE,
                 array = ~(ci_hi_bps - delta_bps), arrayminus = ~(delta_bps - ci_lo_bps)),
  text = ~sprintf("%s | %s<br>Delta: %+.1f bps [95%% CI: %+.1f, %+.1f]<br>p_imp=%.3f",
                  cohort, task_lbl, delta_bps, ci_lo_bps, ci_hi_bps, p_improve),
  hoverinfo = "text", marker = list(size = 9)
) |>
  plotly::layout(title = "EXP-078 Locked 2026 OOS Delta vs. M0 (bps)",
                 xaxis = list(title = "Delta vs. M0 (bps)", zerolinecolor = "#f59e0b"),
                 yaxis = list(title = ""),
                 paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
                 font = list(color = "#e2e8f0"), margin = list(l = 290))
save_4assets(fig1_gg, fig1_ly, fig1_df, "fig_78_competing_risks_calibration")

# --- Figure 2: Start-by-Start Velocity Slope & Pitch-Mix JSD vs S1/S2 Risk ---
make_fig78_2 <- function(df_t) {
  force(df_t)
  ggplot(df_t, aes(x = bin_mid, y = rate, color = state_lbl)) +
    geom_line(linewidth = 1.15) +
    geom_point(size = 2.6) +
    facet_wrap(~ feature_lbl, scales = "free_x") +
    scale_color_manual(values = c("S1: Workload/IL Collapse" = "#f43f5e",
                                  "S2: Healthy Skill Cliff" = "#38bdf8")) +
    scale_y_continuous(labels = percent_format(accuracy = 1)) +
    labs(
      title = "EXP-078 Pitcher Intra-Season Trajectories: S1 Workload Collapse vs. S2 Skill Cliff",
      subtitle = "Decoupling S1 vs. S2 reveals how start-by-start velocity decay & late-season troughs load onto workload collapse",
      x = "Season-t Intra-Season Trajectory Metric (Quintile Mean)",
      y = "Season t+1 Realized Event Rate",
      color = "Competing Risk State",
      caption = "Source: mlbr Data Lake (Pitchers 2020-2026) | Strictly Causal Season t -> t+1"
    ) +
    theme_exp078() +
    theme(legend.position = "bottom")
}

fig2_df <- bind_rows(
  p_panel |>
    mutate(q = ntile(v_ff_slope_30d, 5)) |>
    group_by(q) |>
    summarise(bin_mid = mean(v_ff_slope_30d), S1 = mean(state == "S1"), S2 = mean(state == "S2"),
              feature_lbl = "Fastball Velocity Slope (mph / 30d)", .groups = "drop"),
  p_panel |>
    mutate(q = ntile(pitch_mix_jsd, 5)) |>
    group_by(q) |>
    summarise(bin_mid = mean(pitch_mix_jsd), S1 = mean(state == "S1"), S2 = mean(state == "S2"),
              feature_lbl = "H2 vs. H1 Pitch-Mix Shift (JSD bits)", .groups = "drop")
) |>
  pivot_longer(cols = c(S1, S2), names_to = "st", values_to = "rate") |>
  mutate(state_lbl = ifelse(st == "S1", "S1: Workload/IL Collapse", "S2: Healthy Skill Cliff"))

fig2_gg <- make_fig78_2(fig2_df)
fig2_ly <- plotly::subplot(
  fig2_df |> filter(grepl("Slope", feature_lbl)) |>
    plotly::plot_ly(x = ~bin_mid, y = ~rate, color = ~state_lbl,
                    colors = c("S1: Workload/IL Collapse" = "#f43f5e", "S2: Healthy Skill Cliff" = "#38bdf8"),
                    type = "scatter", mode = "lines+markers") |>
    plotly::layout(xaxis = list(title = "Velo Slope (mph/30d)"), yaxis = list(title = "Realized Rate")),
  fig2_df |> filter(grepl("JSD", feature_lbl)) |>
    plotly::plot_ly(x = ~bin_mid, y = ~rate, color = ~state_lbl, showlegend = FALSE,
                    colors = c("S1: Workload/IL Collapse" = "#f43f5e", "S2: Healthy Skill Cliff" = "#38bdf8"),
                    type = "scatter", mode = "lines+markers") |>
    plotly::layout(xaxis = list(title = "Pitch-Mix JSD (bits)"), yaxis = list(title = "Realized Rate")),
  nrows = 1, titleX = TRUE, titleY = TRUE, margin = 0.06
) |>
  plotly::layout(title = "EXP-078 Pitcher Trajectory Signals vs. S1 & S2 Rates",
                 paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"))
save_4assets(fig2_gg, fig2_ly, fig2_df, "fig_78_velo_slope_trajectories")

# --- Figure 3: Clean Hawk-Eye ISO Power Bridge (2026 Locked OOS) ---
make_fig78_3 <- function(df_iso) {
  force(df_iso)
  ggplot(df_iso, aes(x = pred_iso_M1, y = iso_next, color = bat_speed)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#f59e0b", linewidth = 0.7) +
    geom_point(alpha = 0.78, size = 2.3) +
    scale_color_gradient(low = "#38bdf8", high = "#10b981") +
    labs(
      title = "EXP-078 Clean Hawk-Eye Hitter ISO Power Bridge (Locked 2026 OOS, n = 298)",
      subtitle = "Pure Hawk-Eye bat tracking (bat_speed, p90, fast_swing_rate, blast_rate, swing_length) — zero PitchNet contamination",
      x = "Predicted 2026 ISO — M1_Bio_ISO (Hawk-Eye Bat-Tracking Bridge)",
      y = "Actual Realized 2026 ISO",
      color = "2025 Bat Speed (mph)",
      caption = "Hover in Plotly widget for individual hitter projections vs. realized 2026 ISO"
    ) +
    theme_exp078() +
    theme(legend.position = "right")
}

fig3_df <- b_oos_2026 |>
  filter(!is.na(pred_iso_M1), !is.na(iso_next)) |>
  transmute(
    mlbam_id, player_name = coalesce(player_name, as.character(mlbam_id)),
    age = round(age, 1), bat_speed, bat_speed_p90, fast_swing_rate, blast_rate,
    pred_iso_M0, pred_iso_M1, iso_next,
    hover_txt = sprintf("%s (Age %.1f)<br>M1_Bio ISO: %.3f (M0: %.3f) | Actual: %.3f<br>BatSpd=%.1f (p90=%.1f), FastSw=%.1f%%, Blast=%.1f%%",
                        coalesce(player_name, as.character(mlbam_id)), age,
                        pred_iso_M1, pred_iso_M0, iso_next, bat_speed, bat_speed_p90,
                        100 * fast_swing_rate, 100 * blast_rate)
  )

fig3_gg <- make_fig78_3(fig3_df)
fig3_ly <- plotly::plot_ly(
  fig3_df, x = ~pred_iso_M1, y = ~iso_next, color = ~bat_speed,
  colors = c("#38bdf8", "#10b981"), type = "scatter", mode = "markers",
  text = ~hover_txt, hoverinfo = "text", marker = list(size = 7, opacity = 0.8)
) |>
  plotly::layout(
    title = "EXP-078 Clean Hawk-Eye ISO Power Bridge (Locked 2026 OOS)",
    xaxis = list(title = "Predicted 2026 ISO (M1_Bio_ISO)"),
    yaxis = list(title = "Actual 2026 ISO"),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0")
  )
save_4assets(fig3_gg, fig3_ly, fig3_df, "fig_78_iso_power_bridge")

# Print top standardized coefficients for M1_Bio_ISO
cat("\n=== TOP STANDARDIZED M1_Bio_ISO COEFFICIENTS ===\n")
co_iso <- fit_iso_1$coefs[names(fit_iso_1$coefs) != "(Intercept)"]
top_iso <- head(co_iso[order(abs(co_iso), decreasing = TRUE)], 8)
cat("  Hitter ISO:", paste(sprintf("%s=%+.4f", names(top_iso), top_iso), collapse = ", "), "\n")

elapsed <- proc.time()[["elapsed"]] - t0_start
cat(sprintf("=== EXP-078 (%s) COMPLETE in %.1fs ===\n",
            if (is_smoke) "SMOKE" else "FULL", elapsed))
