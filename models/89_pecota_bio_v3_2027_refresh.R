#!/usr/bin/env Rscript
# ==============================================================================
# EXP-089: PECOTA-Bio v3 — Unified Wave 1-3 2027 Player Projections &
#          12-Team Playoff Bracket Refresh
#
# Spec: specs/89_pecota_bio_v3_2027_refresh.md
# Integrates:
#   - EXP-088 / ADR-086: mlbr_vst_fit(..., method = "sqrt") unbiased VST
#   - EXP-083:           Seam-Shifted Wake (SSW) non-Magnus break residual
#   - EXP-080:           Sequencing Entropy+ (seq_entropy_plus)
#   - EXP-078:           PECOTA-Bio v2 S1 workload-collapse risk & Hawk-Eye ISO
#   - EXP-079 / ADR-068: C99 GameSimulator v4.0 + Orthogonal Statcast OAA
#   - ADR-069:           Temperature-scaled Tier-4 game probabilities
#
# Usage:
#   Rscript models/89_pecota_bio_v3_2027_refresh.R --smoke
#   Rscript models/89_pecota_bio_v3_2027_refresh.R --full
# ==============================================================================

suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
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

t0 <- proc.time()[["elapsed"]]
args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args

repo <- normalizePath(".", mustWork = TRUE)
lake <- mlbr::default_lake()

out_proc <- if (is_smoke) file.path(tempdir(), "exp089_smoke") else file.path(lake, "data", "processed")
out_mod  <- if (is_smoke) out_proc else file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

N_BOOT     <- if (is_smoke) 400L  else 4000L
N_PAIR_SIM <- if (is_smoke) 250L  else 1000L
N_BT_SIM   <- if (is_smoke) 1000L else 5000L
N_SEASONS  <- if (is_smoke) 1500L else 10000L
SEED_MAIN  <- 2026089L
set.seed(SEED_MAIN)

cat(sprintf("=== EXP-089 PECOTA-Bio v3 [%s | N_BOOT=%d | N_PAIR=%d | N_SEASONS=%d] ===\n",
            if (is_smoke) "SMOKE" else "FULL", N_BOOT, N_PAIR_SIM, N_SEASONS))

# Canonical 30-Team MLB Division Structure (Statcast codes)
MLB_DIVS <- tibble::tribble(
  ~team, ~league, ~division,
  "BAL", "AL", "AL East",    "BOS", "AL", "AL East",    "NYY", "AL", "AL East",
  "TB",  "AL", "AL East",    "TOR", "AL", "AL East",
  "CLE", "AL", "AL Central", "CWS", "AL", "AL Central", "DET", "AL", "AL Central",
  "KC",  "AL", "AL Central", "MIN", "AL", "AL Central",
  "ATH", "AL", "AL West",    "HOU", "AL", "AL West",    "LAA", "AL", "AL West",
  "SEA", "AL", "AL West",    "TEX", "AL", "AL West",
  "ATL", "NL", "NL East",    "MIA", "NL", "NL East",    "NYM", "NL", "NL East",
  "PHI", "NL", "NL East",    "WSH", "NL", "NL East",
  "CHC", "NL", "NL Central", "CIN", "NL", "NL Central", "MIL", "NL", "NL Central",
  "PIT", "NL", "NL Central", "STL", "NL", "NL Central",
  "AZ",  "NL", "NL West",    "COL", "NL", "NL West",    "LAD", "NL", "NL West",
  "SD",  "NL", "NL West",    "SF",  "NL", "NL West"
)

FG_TO_SC <- c(
  ARI = "AZ", CHW = "CWS", KCR = "KC", OAK = "ATH",
  SDP = "SD", SFG = "SF", TBR = "TB", WSN = "WSH"
)

# Helper: player-clustered bootstrap RMSE delta (candidate - baseline) in bps
boot_rmse_delta <- function(y, pred_base, pred_cand, cluster_id, n_boot = 4000L, seed = 8901L) {
  ok <- is.finite(y) & is.finite(pred_base) & is.finite(pred_cand) & !is.na(cluster_id)
  y <- y[ok]; pb <- pred_base[ok]; pc <- pred_cand[ok]; cl <- as.character(cluster_id[ok])
  e_b <- (y - pb)^2
  e_c <- (y - pc)^2
  rmse_b <- sqrt(mean(e_b))
  rmse_c <- sqrt(mean(e_c))
  delta_bps <- 10000 * (rmse_c - rmse_b) / rmse_b
  mae_b <- mean(abs(y - pb))
  mae_c <- mean(abs(y - pc))
  bias_b <- mean(pb - y)
  bias_c <- mean(pc - y)

  idx_by_cl <- split(seq_along(y), cl)
  n_cl <- length(idx_by_cl)
  cl_sum_b <- vapply(idx_by_cl, function(ix) sum(e_b[ix]), numeric(1))
  cl_sum_c <- vapply(idx_by_cl, function(ix) sum(e_c[ix]), numeric(1))
  cl_n     <- vapply(idx_by_cl, length, integer(1))

  set.seed(seed)
  draws <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    w <- as.integer(stats::rmultinom(1L, size = n_cl, prob = rep(1 / n_cl, n_cl)))
    tot_n <- sum(w * cl_n)
    rb <- sqrt(sum(w * cl_sum_b) / tot_n)
    rc <- sqrt(sum(w * cl_sum_c) / tot_n)
    draws[b] <- 10000 * (rc - rb) / rb
  }
  tibble(
    n_oos = length(y),
    n_players = n_cl,
    rmse_base = rmse_b,
    rmse_cand = rmse_c,
    mae_base = mae_b,
    mae_cand = mae_c,
    bias_base = bias_b,
    bias_cand = bias_c,
    delta_rmse_bps = delta_bps,
    ci_lo_bps = unname(stats::quantile(draws, 0.025)),
    ci_hi_bps = unname(stats::quantile(draws, 0.975)),
    p_improve = mean(draws < 0)
  )
}

# Helper: exact empirical CRPS for MC ensemble vector w_sim vs scalar observation y
emp_crps <- function(w_sim, y) {
  w_s <- sort(as.numeric(w_sim))
  n <- length(w_s)
  term1 <- mean(abs(w_s - y))
  # Exact O(n log n) Gini half-mean-difference: (1 / n^2) * sum_i (2i - n - 1) * w_(i)
  # Note: already incorporates the 1/2 factor from (1/(2n^2)) * sum_{i,j} |w_i - w_j|
  term2 <- sum((2 * seq_len(n) - n - 1) * w_s) / (n * n)
  term1 - term2
}

# Helper: Dark Cyber ggplot theme + 4-asset saver
theme_dark_cyber <- function() {
  theme_minimal(base_size = 11) +
    theme(
      plot.background  = element_rect(fill = "#090d16", color = NA),
      panel.background = element_rect(fill = "#111827", color = NA),
      panel.grid.major = element_line(color = "#1e293b", linewidth = 0.35),
      panel.grid.minor = element_blank(),
      text             = element_text(color = "#e2e8f0"),
      axis.text        = element_text(color = "#cbd5e1"),
      axis.title       = element_text(color = "#e2e8f0", face = "bold"),
      plot.title       = element_text(color = "#38bdf8", face = "bold", size = 13),
      plot.subtitle    = element_text(color = "#94a3b8", size = 9.5),
      plot.caption     = element_text(color = "#64748b", size = 8),
      strip.background = element_rect(fill = "#1e293b", color = NA),
      strip.text       = element_text(color = "#38bdf8", face = "bold"),
      legend.background = element_rect(fill = "#090d16", color = NA),
      legend.key        = element_rect(fill = "#111827", color = NA),
      legend.text       = element_text(color = "#e2e8f0"),
      legend.title      = element_text(color = "#38bdf8", face = "bold")
    )
}

save_4assets <- function(gg_obj, pl_obj, df_data, stem, w = 11, h = 6.5) {
  ggsave(file.path(out_mod, paste0(stem, ".png")), gg_obj, width = w, height = h, dpi = 300, bg = "#090d16")
  saveRDS(gg_obj, file.path(out_mod, paste0(stem, ".rds")))
  arrow::write_parquet(df_data, file.path(out_mod, paste0(stem, ".parquet")), compression = "zstd")
  htmlwidgets::saveWidget(pl_obj, file.path(out_mod, paste0(stem, ".html")), selfcontained = TRUE)
}

# ==============================================================================
# 1. DuckDB Full-Population Extraction (2019-2026)
# ==============================================================================
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")
DBI::dbExecute(con, "SET threads = 8;")

cat("[1/6] Extracting full-population Statcast pitcher/batter panels + SSW + Bat-Tracking (2019-2026)...\n")

# Verify spin_axis movement-angle sign convention on 2021 (strictly pre-OOS)
conv_check <- DBI::dbGetQuery(con, "
  WITH ff AS (
    SELECT spin_axis, pfx_x, pfx_z,
      MOD(DEGREES(ATAN2(-pfx_x, pfx_z)) + 180.0 + 360.0, 360.0) AS ta,
      MOD(DEGREES(ATAN2(pfx_x, pfx_z))  + 180.0 + 360.0, 360.0) AS tb
    FROM v_statcast
    WHERE game_type = 'R' AND game_year = 2021 AND pitch_type = 'FF'
      AND spin_axis IS NOT NULL AND pfx_x IS NOT NULL AND pfx_z IS NOT NULL
  )
  SELECT MEDIAN(ABS(MOD(ta - spin_axis + 540.0, 360.0) - 180.0)) AS ea,
         MEDIAN(ABS(MOD(tb - spin_axis + 540.0, 360.0) - 180.0)) AS eb
  FROM ff
")
atan_expr <- if (conv_check$ea <= conv_check$eb) "ATAN2(-pfx_x, pfx_z)" else "ATAN2(pfx_x, pfx_z)"

# Pitcher season aggregates + SSW + start-level velocity slope + Chadwick/Lahman age
p_panel_raw <- DBI::dbGetQuery(con, sprintf("
  WITH pa AS (
    SELECT
      game_year,
      CAST(pitcher AS BIGINT) AS pitcher_id,
      MIN(game_date) AS game_date,
      MAX(CASE WHEN inning_topbot = 'Top' THEN home_team ELSE away_team END) AS team,
      MAX(p_throws) AS hand,
      game_pk,
      at_bat_number,
      MAX(CASE WHEN events IN ('strikeout','strikeout_double_play') THEN 1 ELSE 0 END) AS is_k,
      MAX(CASE WHEN events IN ('walk','intent_walk') THEN 1 ELSE 0 END) AS is_bb,
      MAX(CASE WHEN events = 'hit_by_pitch' THEN 1 ELSE 0 END) AS is_hbp,
      MAX(CASE WHEN events = 'home_run' THEN 1 ELSE 0 END) AS is_hr,
      MAX(CASE WHEN events IN ('single','double','triple') THEN 1 ELSE 0 END) AS is_bip_hit,
      MAX(CASE WHEN events IN ('single','double','triple','field_out','force_out','grounded_into_double_play',
                               'fielders_choice','fielders_choice_out','double_play','triple_play',
                               'sac_fly','sac_fly_double_play','field_error') THEN 1 ELSE 0 END) AS is_bip,
      MAX(CASE
        WHEN events IN ('strikeout','field_out','force_out','sac_fly','sac_bunt','fielders_choice_out') THEN 1
        WHEN events IN ('grounded_into_double_play','double_play','strikeout_double_play','sac_fly_double_play','sac_bunt_double_play') THEN 2
        WHEN events = 'triple_play' THEN 3
        ELSE 0
      END) AS outs,
      MIN(inning) AS min_inn
    FROM v_statcast
    WHERE game_year BETWEEN 2019 AND 2026 AND game_type = 'R' AND events IS NOT NULL
    GROUP BY game_year, pitcher, game_pk, at_bat_number
  ),
  g_role AS (
    SELECT game_year, pitcher_id, game_pk,
           MIN(game_date) AS game_date,
           MAX(team) AS team, MAX(hand) AS hand,
           COUNT(*) AS bf, SUM(is_k) AS k, SUM(is_bb) AS bb, SUM(is_hbp) AS hbp,
           SUM(is_hr) AS hr, SUM(is_bip_hit) AS bip_h, SUM(is_bip) AS bip, SUM(outs) AS outs,
           CASE WHEN MIN(min_inn) = 1 THEN 1 ELSE 0 END AS is_gs
    FROM pa
    GROUP BY game_year, pitcher_id, game_pk
  ),
  p_agg AS (
    SELECT
      game_year, pitcher_id,
      arg_max(team, (game_date, game_pk)) AS team,
      arg_max(hand, (game_date, game_pk)) AS hand,
      SUM(bf) AS bf, SUM(k) AS k, SUM(bb) AS bb, SUM(hbp) AS hbp,
      SUM(hr) AS hr, SUM(bip_h) AS bip_h, SUM(bip) AS bip, SUM(outs) AS outs,
      SUM(is_gs) AS gs, COUNT(*) AS g
    FROM g_role
    GROUP BY game_year, pitcher_id
  ),
  ssw_raw AS (
    SELECT
      game_year,
      CAST(pitcher AS BIGINT) AS pitcher_id,
      pitch_type, p_throws,
      ABS(12.0 * SQRT(pfx_x * pfx_x + pfx_z * pfx_z) *
        SIN(RADIANS(MOD(MOD(DEGREES(%s) + 180.0 + 360.0, 360.0) - spin_axis + 540.0, 360.0) - 180.0))) AS abs_ssw_in,
      release_speed
    FROM v_statcast
    WHERE game_year BETWEEN 2019 AND 2026 AND game_type = 'R'
      AND spin_axis IS NOT NULL AND pfx_x IS NOT NULL AND pfx_z IS NOT NULL
  ),
  ssw_res AS (
    SELECT
      game_year, pitcher_id, pitch_type, release_speed,
      abs_ssw_in - AVG(abs_ssw_in) OVER (PARTITION BY game_year, pitch_type, p_throws) AS ssw_resid_in
    FROM ssw_raw
  ),
  ssw_p AS (
    SELECT
      game_year, pitcher_id,
      AVG(ssw_resid_in) AS mean_abs_ssw_in,
      AVG(release_speed) FILTER (WHERE pitch_type IN ('FF','SI','FC')) AS v_ff,
      COUNT(*) AS n_pitches
    FROM ssw_res
    GROUP BY 1, 2
  ),
  g_velo AS (
    SELECT
      game_year, CAST(pitcher AS BIGINT) AS pitcher_id, game_pk,
      DATE_DIFF('day', MAKE_DATE(CAST(game_year AS INTEGER), 3, 25), MIN(game_date)) / 30.0 AS month_x,
      AVG(release_speed) FILTER (WHERE pitch_type IN ('FF','SI','FC')) AS g_v_ff
    FROM v_statcast
    WHERE game_year BETWEEN 2019 AND 2026 AND game_type = 'R'
    GROUP BY 1, 2, 3
  ),
  velo_slope AS (
    SELECT game_year, pitcher_id,
           REGR_SLOPE(g_v_ff, month_x) AS v_ff_slope_30d
    FROM g_velo
    GROUP BY 1, 2
  ),
  bio_age AS (
    SELECT
      CAST(c.key_mlbam AS BIGINT) AS pitcher_id,
      TRIM(COALESCE(c.name_first, '') || ' ' || COALESCE(c.name_last, '')) AS player_name,
      MIN(p.birthYear) AS birth_year
    FROM v_chadwick_register c
    LEFT JOIN v_lahman_people p ON c.key_bbref = p.bbrefID
    WHERE c.key_mlbam IS NOT NULL
    GROUP BY 1, 2
  )
  SELECT
    a.*,
    s.mean_abs_ssw_in, s.v_ff, s.n_pitches,
    vs.v_ff_slope_30d,
    b.player_name,
    (a.game_year - b.birth_year) AS age
  FROM p_agg a
  LEFT JOIN ssw_p s      ON a.game_year = s.game_year AND a.pitcher_id = s.pitcher_id
  LEFT JOIN velo_slope vs ON a.game_year = vs.game_year AND a.pitcher_id = vs.pitcher_id
  LEFT JOIN bio_age b    ON a.pitcher_id = b.pitcher_id
  ORDER BY a.pitcher_id, a.game_year
", atan_expr)) |> as_tibble()

# Batter season aggregates + Hawk-Eye bat-tracking (2024-2026) + age
b_panel_raw <- DBI::dbGetQuery(con, "
  WITH pa AS (
    SELECT
      game_year,
      CAST(batter AS BIGINT) AS batter_id,
      MIN(game_date) AS game_date,
      MAX(CASE WHEN inning_topbot = 'Top' THEN away_team ELSE home_team END) AS team,
      MAX(stand) AS hand,
      game_pk,
      at_bat_number,
      MAX(CASE WHEN events IN ('strikeout','strikeout_double_play') THEN 1 ELSE 0 END) AS is_k,
      MAX(CASE WHEN events IN ('walk','intent_walk','hit_by_pitch') THEN 1 ELSE 0 END) AS is_bb,
      MAX(CASE WHEN events = 'home_run' THEN 1 ELSE 0 END) AS is_hr,
      MAX(CASE WHEN events = 'single' THEN 1 ELSE 0 END) AS is_1b,
      MAX(CASE WHEN events = 'double' THEN 1 ELSE 0 END) AS is_2b,
      MAX(CASE WHEN events = 'triple' THEN 1 ELSE 0 END) AS is_3b,
      MAX(CASE WHEN events IN ('single','double','triple','home_run','strikeout','strikeout_double_play',
                               'field_out','force_out','grounded_into_double_play','fielders_choice',
                               'fielders_choice_out','double_play','triple_play','field_error') THEN 1 ELSE 0 END) AS is_ab
    FROM v_statcast
    WHERE game_year BETWEEN 2019 AND 2026 AND game_type = 'R' AND events IS NOT NULL
    GROUP BY game_year, batter, game_pk, at_bat_number
  ),
  b_agg AS (
    SELECT
      game_year, batter_id,
      arg_max(team, (game_date, game_pk)) AS team,
      arg_max(hand, (game_date, game_pk)) AS hand,
      COUNT(*) AS pa, SUM(is_ab) AS ab,
      SUM(is_k) AS k, SUM(is_bb) AS bb, SUM(is_hr) AS hr,
      SUM(is_1b) AS h1b, SUM(is_2b) AS h2b, SUM(is_3b) AS h3b
    FROM pa
    GROUP BY game_year, batter_id
  ),
  bt AS (
    SELECT
      game_year, CAST(batter AS BIGINT) AS batter_id,
      COUNT(*) FILTER (WHERE bat_speed_dbl IS NOT NULL) AS n_swings_bt,
      AVG(bat_speed_dbl) AS bat_speed,
      AVG(swing_length_dbl) AS swing_length,
      AVG(CASE WHEN is_blast THEN 1.0 ELSE 0.0 END) AS blast_rate
    FROM v_statcast_biomechanics
    WHERE game_year BETWEEN 2024 AND 2026
    GROUP BY 1, 2
  ),
  bio_age AS (
    SELECT
      CAST(c.key_mlbam AS BIGINT) AS batter_id,
      TRIM(COALESCE(c.name_first, '') || ' ' || COALESCE(c.name_last, '')) AS player_name,
      MIN(p.birthYear) AS birth_year
    FROM v_chadwick_register c
    LEFT JOIN v_lahman_people p ON c.key_bbref = p.bbrefID
    WHERE c.key_mlbam IS NOT NULL
    GROUP BY 1, 2
  )
  SELECT
    a.*,
    bt.n_swings_bt, bt.bat_speed, bt.swing_length, bt.blast_rate,
    b.player_name,
    (a.game_year - b.birth_year) AS age
  FROM b_agg a
  LEFT JOIN bt      ON a.game_year = bt.game_year AND a.batter_id = bt.batter_id
  LEFT JOIN bio_age b ON a.batter_id = b.batter_id
  ORDER BY a.batter_id, a.game_year
") |> as_tibble()

# Join Gold PitchNet v2.1 leaderboards & EXP-080 Sequencing Entropy+
pn_p_all <- arrow::read_parquet(file.path(lake, "data/gold/pitchnet_v21_pitcher_leaderboards_2020_2026.parquet")) |>
  transmute(game_year = as.integer(game_year), pitcher_id = as.numeric(pitcher_id),
            pn_ewoba = eb_ewoba_bip, pn_hr = eb_p_bip_hr, pn_k = eb_p_k,
            pn_contact_plus = pn21_contact_plus, pn_k_plus = pn21_k_plus)

pn_b_all <- arrow::read_parquet(file.path(lake, "data/gold/pitchnet_v21_batter_leaderboards_2020_2026.parquet")) |>
  transmute(game_year = as.integer(game_year), batter_id = as.numeric(batter_id),
            pn_ewoba = eb_ewoba_bip, pn_hr = eb_p_bip_hr, pn_k = eb_p_k)

seq_all <- arrow::read_parquet(file.path(lake, "data/processed/exp080_sequencing_entropy_leaderboard.parquet")) |>
  transmute(game_year = as.integer(game_year), pitcher_id = as.numeric(pitcher),
            seq_entropy_plus = seq_entropy_plus, mean_ent_resid = mean_ent_resid)

p_panel <- p_panel_raw |>
  mutate(
    pitcher_id = as.numeric(pitcher_id),
    ip = pmax(outs / 3.0, 1e-6),
    fip_raw = (13.0 * hr + 3.0 * (bb + hbp) - 2.0 * k) / ip + 3.15,
    fip = pmin(pmax(fip_raw, 1.0), 9.0),
    k_bf = k / pmax(bf, 1),
    bb_bf = bb / pmax(bf, 1),
    hr_bf = hr / pmax(bf, 1),
    babip_raw = bip_h / pmax(bip, 1)
  ) |>
  left_join(pn_p_all, by = c("game_year", "pitcher_id")) |>
  left_join(seq_all,  by = c("game_year", "pitcher_id"))

b_panel <- b_panel_raw |>
  mutate(
    batter_id = as.numeric(batter_id),
    iso = (h2b + 2.0 * h3b + 3.0 * hr) / pmax(ab, 1)
  ) |>
  left_join(pn_b_all, by = c("game_year", "batter_id"))

cat(sprintf("    Loaded %d pitcher-seasons & %d batter-seasons (2019-2026).\n",
            nrow(p_panel), nrow(b_panel)))

# ==============================================================================
# 2. Helper: Build Strictly Causal Lagged Feature Table for Target Season Y
# ==============================================================================
build_pitcher_features_for_year <- function(target_y) {
  # Uses strictly seasons {target_y - 1, target_y - 2, target_y - 3}
  src <- p_panel |> filter(game_year %in% c(target_y - 1L, target_y - 2L, target_y - 3L))
  lg1 <- src |> filter(game_year == target_y - 1L) |>
    summarise(
      k = sum(k) / sum(bf), bb = sum(bb) / sum(bf), hbp = sum(hbp) / sum(bf),
      hr = sum(hr) / sum(bf), babip = sum(bip_h) / sum(bip),
      fip = weighted.mean(fip, w = bf, na.rm = TRUE),
      pn_k_m = mean(pn_k, na.rm = TRUE), pn_k_s = sd(pn_k, na.rm = TRUE),
      pn_hr_m = mean(pn_hr, na.rm = TRUE), pn_hr_s = sd(pn_hr, na.rm = TRUE),
      pn_ew_m = mean(pn_ewoba, na.rm = TRUE), pn_ew_s = sd(pn_ewoba, na.rm = TRUE),
      ssw_m = mean(mean_abs_ssw_in, na.rm = TRUE), ssw_s = sd(mean_abs_ssw_in, na.rm = TRUE),
      seq_m = mean(seq_entropy_plus, na.rm = TRUE), seq_s = sd(seq_entropy_plus, na.rm = TRUE)
    )
  wt <- c(5.0, 4.0, 3.0)
  names(wt) <- as.character(c(target_y - 1L, target_y - 2L, target_y - 3L))

  mar <- src |>
    mutate(w = wt[as.character(game_year)]) |>
    group_by(pitcher_id) |>
    summarise(
      w_bf = sum(w * bf),
      k_mar     = (sum(w * k)     + 250 * lg1$k)     / (w_bf + 250),
      bb_mar    = (sum(w * bb)    + 250 * lg1$bb)    / (w_bf + 250),
      hbp_mar   = (sum(w * hbp)   + 250 * lg1$hbp)   / (w_bf + 250),
      hr_mar    = (sum(w * hr)    + 350 * lg1$hr)    / (w_bf + 350),
      babip_mar = (sum(w * bip_h) + 600 * lg1$babip) / (sum(w * bip) + 600),
      fip_mar   = (sum(w * bf * fip) + 350 * lg1$fip) / (w_bf + 350),
      .groups = "drop"
    )

  prev1 <- src |>
    filter(game_year == target_y - 1L) |>
    transmute(
      pitcher_id, team_prev = team, hand_prev = hand, player_name,
      bf_prev = bf, gs_prev = gs, g_prev = g,
      age_prev = coalesce(age, 28.0),
      v_ff_prev = v_ff,
      v_ff_slope_prev = coalesce(v_ff_slope_30d, 0.0),
      pn_k_z  = coalesce((pn_k - lg1$pn_k_m) / lg1$pn_k_s, 0.0),
      pn_hr_z = coalesce((pn_hr - lg1$pn_hr_m) / lg1$pn_hr_s, 0.0),
      pn_ew_z = coalesce((pn_ewoba - lg1$pn_ew_m) / lg1$pn_ew_s, 0.0),
      pn_contact_plus = pn_contact_plus,
      ssw_z   = coalesce((mean_abs_ssw_in - lg1$ssw_m) / lg1$ssw_s, 0.0),
      seq_z   = coalesce((seq_entropy_plus - lg1$seq_m) / lg1$seq_s, 0.0),
      # Causal S1 workload-collapse risk proxy (EXP-078: age>31 + negative velo slope + low BF)
      s1_risk_score = pmax(0, age_prev - 30) * 0.06 + pmax(0, -v_ff_slope_prev) * 0.25 + ifelse(bf_prev < 200, 0.10, 0.0)
    )

  mar |>
    inner_join(prev1, by = "pitcher_id") |>
    mutate(
      target_year = target_y,
      age_c = age_prev - 28.0,
      age_over30 = pmax(0.0, age_prev - 30.0),
      log_bf_prev = log1p(bf_prev),
      is_sp_prev = as.numeric(gs_prev >= 3L),
      sqrt_fip_mar = sqrt(pmax(fip_mar, 0.5))
    )
}

build_batter_features_for_year <- function(target_y) {
  src <- b_panel |> filter(game_year %in% c(target_y - 1L, target_y - 2L, target_y - 3L))
  lg1 <- src |> filter(game_year == target_y - 1L) |>
    summarise(
      k = sum(k) / sum(pa), bb = sum(bb) / sum(pa), hr = sum(hr) / sum(pa),
      r1 = sum(h1b) / sum(pa), r2 = sum(h2b) / sum(pa), r3 = sum(h3b) / sum(pa),
      iso = (sum(h2b) + 2 * sum(h3b) + 3 * sum(hr)) / pmax(sum(ab), 1),
      pn_k_m = mean(pn_k, na.rm = TRUE), pn_k_s = sd(pn_k, na.rm = TRUE),
      pn_hr_m = mean(pn_hr, na.rm = TRUE), pn_hr_s = sd(pn_hr, na.rm = TRUE),
      pn_ew_m = mean(pn_ewoba, na.rm = TRUE), pn_ew_s = sd(pn_ewoba, na.rm = TRUE),
      bs_m = mean(bat_speed, na.rm = TRUE), bs_s = sd(bat_speed, na.rm = TRUE),
      sl_m = mean(swing_length, na.rm = TRUE), sl_s = sd(swing_length, na.rm = TRUE),
      bl_m = mean(blast_rate, na.rm = TRUE), bl_s = sd(blast_rate, na.rm = TRUE)
    )
  wt <- c(5.0, 4.0, 3.0)
  names(wt) <- as.character(c(target_y - 1L, target_y - 2L, target_y - 3L))

  mar <- src |>
    mutate(w = wt[as.character(game_year)]) |>
    group_by(batter_id) |>
    summarise(
      w_pa = sum(w * pa),
      w_ab = sum(w * ab),
      k_mar   = (sum(w * k)   + 200 * lg1$k)  / (w_pa + 200),
      bb_mar  = (sum(w * bb)  + 200 * lg1$bb) / (w_pa + 200),
      hr_mar  = (sum(w * hr)  + 300 * lg1$hr) / (w_pa + 300),
      r1_mar  = (sum(w * h1b) + 250 * lg1$r1) / (w_pa + 250),
      r2_mar  = (sum(w * h2b) + 300 * lg1$r2) / (w_pa + 300),
      r3_mar  = (sum(w * h3b) + 400 * lg1$r3) / (w_pa + 400),
      iso_mar = (sum(w * (h2b + 2 * h3b + 3 * hr)) + 250 * lg1$iso) / (w_ab + 250),
      .groups = "drop"
    )

  prev1 <- src |>
    filter(game_year == target_y - 1L) |>
    transmute(
      batter_id, team_prev = team, hand_prev = hand, player_name,
      pa_prev = pa,
      age_prev = coalesce(age, 28.0),
      pn_k_z  = coalesce((pn_k - lg1$pn_k_m) / lg1$pn_k_s, 0.0),
      pn_hr_z = coalesce((pn_hr - lg1$pn_hr_m) / lg1$pn_hr_s, 0.0),
      pn_ew_z = coalesce((pn_ewoba - lg1$pn_ew_m) / lg1$pn_ew_s, 0.0),
      has_bt  = as.numeric(!is.na(bat_speed) & coalesce(n_swings_bt, 0L) >= 50L),
      bs_z    = if (is.finite(lg1$bs_s) && lg1$bs_s > 0) coalesce((bat_speed - lg1$bs_m) / lg1$bs_s, 0.0) else 0.0,
      sl_z    = if (is.finite(lg1$sl_s) && lg1$sl_s > 0) coalesce((swing_length - lg1$sl_m) / lg1$sl_s, 0.0) else 0.0,
      bl_z    = if (is.finite(lg1$bl_s) && lg1$bl_s > 0) coalesce((blast_rate - lg1$bl_m) / lg1$bl_s, 0.0) else 0.0
    )

  mar |>
    inner_join(prev1, by = "batter_id") |>
    mutate(
      target_year = target_y,
      age_c = age_prev - 28.0,
      age_over30 = pmax(0.0, age_prev - 30.0)
    )
}

# ==============================================================================
# 3. Part A: Strict Expanding-Window OOS Player Validation (2022-2026)
# ==============================================================================
cat("[2/6] Part A: Running expanding-window OOS Pitcher FIP (2022-2026) & Batter ISO (2025-2026)...\n")

p_hist <- bind_rows(lapply(2021:2026, function(y) {
  f <- build_pitcher_features_for_year(y)
  tgt <- p_panel |> filter(game_year == y) |>
    select(pitcher_id, bf_next = bf, fip_next = fip,
           k_bf_next = k_bf, bb_bf_next = bb_bf, hr_bf_next = hr_bf, babip_next = babip_raw)
  inner_join(f, tgt, by = "pitcher_id")
})) |>
  filter(bf_prev >= 100L, bf_next >= 150L, is.finite(fip_next), is.finite(fip_mar))

# Expanding-window OOS for target_year in 2023..2026 (minimum 2 training seasons per fold)
# Unweighted OLS/VST matches unweighted OOS evaluation (zero volume-tilt intercept bias)
p_oos_list <- lapply(2023:2026, function(ty) {
  tr <- p_hist |> filter(target_year < ty)
  te <- p_hist |> filter(target_year == ty)

  # M0: Raw linear Marcel + PN21 (EXP-073 baseline)
  fit_m0 <- stats::lm(fip_next ~ fip_mar + age_c + age_over30 + pn_k_z + pn_hr_z + pn_ew_z, data = tr)
  te$pred_m0 <- as.numeric(stats::predict(fit_m0, newdata = te))

  # M1a: Sqrt_VarCorr VST (EXP-088 / ADR-086) on Marcel + age + PN21
  fit_m1a <- mlbr::mlbr_vst_fit(
    fip_next ~ sqrt_fip_mar + age_c + age_over30 + pn_k_z + pn_hr_z + pn_ew_z,
    data = tr, method = "sqrt"
  )
  te$pred_m1a <- mlbr::mlbr_vst_predict(fit_m1a, newdata = te)

  # M1b: Full PECOTA-Bio v3 (Sqrt_VarCorr VST + residualized SSW + Sequencing Entropy+)
  fit_m1b <- mlbr::mlbr_vst_fit(
    fip_next ~ sqrt_fip_mar + age_c + age_over30 + pn_k_z + pn_hr_z + pn_ew_z + ssw_z + seq_z,
    data = tr, method = "sqrt"
  )
  te$pred_m1b <- mlbr::mlbr_vst_predict(fit_m1b, newdata = te)

  # Also test HR/BF with Sqrt_VarCorr
  fit_hr0 <- stats::lm(hr_bf_next ~ hr_mar + age_c + pn_hr_z, data = tr)
  fit_hr1 <- mlbr::mlbr_vst_fit(hr_bf_next ~ sqrt(pmax(hr_mar, 1e-4)) + age_c + pn_hr_z + ssw_z + seq_z,
                                data = tr, method = "sqrt")
  te$pred_hr0 <- as.numeric(stats::predict(fit_hr0, newdata = te))
  te$pred_hr1 <- mlbr::mlbr_vst_predict(fit_hr1, newdata = te)
  te
})
p_oos <- bind_rows(p_oos_list)

res_p_m1a <- boot_rmse_delta(p_oos$fip_next, p_oos$pred_m0, p_oos$pred_m1a, p_oos$pitcher_id, N_BOOT, 8901L) |>
  mutate(domain = "Pitcher_FIP_2023_2026", model = "M1a_VST_Sqrt")
res_p_m1b <- boot_rmse_delta(p_oos$fip_next, p_oos$pred_m0, p_oos$pred_m1b, p_oos$pitcher_id, N_BOOT, 8902L) |>
  mutate(domain = "Pitcher_FIP_2023_2026", model = "M1b_PECOTA_Bio_v3")
res_p_26  <- boot_rmse_delta(
  p_oos$fip_next[p_oos$target_year == 2026L],
  p_oos$pred_m0[p_oos$target_year == 2026L],
  p_oos$pred_m1b[p_oos$target_year == 2026L],
  p_oos$pitcher_id[p_oos$target_year == 2026L], N_BOOT, 8903L
) |> mutate(domain = "Pitcher_FIP_Locked_2026", model = "M1b_PECOTA_Bio_v3")
res_hr_v3 <- boot_rmse_delta(p_oos$hr_bf_next, p_oos$pred_hr0, p_oos$pred_hr1, p_oos$pitcher_id, N_BOOT, 8904L) |>
  mutate(domain = "Pitcher_HRBF_2023_2026", model = "M1b_PECOTA_Bio_v3")

# Batter ISO OOS validation (Hawk-Eye bat-tracking available from 2024 -> target 2025 & 2026)
# Fit causal bridge on 2025 (lagged 2024 bat tracking) -> evaluate locked 2026 (lagged 2025 bat tracking)
b_2025 <- build_batter_features_for_year(2025L) |>
  inner_join(b_panel |> filter(game_year == 2025L) |> select(batter_id, pa_next = pa, iso_next = iso), by = "batter_id") |>
  filter(pa_prev >= 100L, pa_next >= 150L, has_bt == 1)

b_2026 <- build_batter_features_for_year(2026L) |>
  inner_join(b_panel |> filter(game_year == 2026L) |> select(batter_id, pa_next = pa, iso_next = iso), by = "batter_id") |>
  filter(pa_prev >= 100L, pa_next >= 150L, has_bt == 1)

fit_b0 <- stats::lm(iso_next ~ iso_mar + age_c + age_over30 + pn_hr_z + pn_ew_z, data = b_2025)
fit_b1 <- stats::lm(iso_next ~ iso_mar + age_c + age_over30 + pn_hr_z + pn_ew_z + bs_z + sl_z + bl_z, data = b_2025)
b_2026$pred_iso_m0 <- as.numeric(stats::predict(fit_b0, newdata = b_2026))
b_2026$pred_iso_m1 <- as.numeric(stats::predict(fit_b1, newdata = b_2026))

res_b_26 <- boot_rmse_delta(b_2026$iso_next, b_2026$pred_iso_m0, b_2026$pred_iso_m1, b_2026$batter_id, N_BOOT, 8905L) |>
  mutate(domain = "Batter_ISO_Locked_2026", model = "M1_HawkEye_ISO")

oos_bench <- bind_rows(res_p_m1a, res_p_m1b, res_p_26, res_hr_v3, res_b_26) |>
  select(domain, model, everything())
print(oos_bench |> select(domain, model, n_oos, rmse_base, rmse_cand, delta_rmse_bps, ci_lo_bps, ci_hi_bps, p_improve, bias_cand))

# ==============================================================================
# 4. Shared Roster & C99 GameSimulator v4.0 Engine (Used for 2026 OOS & 2027)
# ==============================================================================
cal25 <- arrow::read_parquet(file.path(lake, "data/processed/exp070_2025_calibration_params.parquet"))
d2_row <- cal25 |> filter(model == "D2_TempCal25") |> slice(1)
beta_temp_25 <- if (nrow(d2_row) == 1L && is.finite(d2_row$beta_mc)) d2_row$beta_mc else 0.7140
hfa_25       <- 0.138
SIGMA_TEAM_LOGIT <- 0.032

get_oaa_park <- function(max_yr) {
  oaa_raw <- DBI::dbGetQuery(con, sprintf("
    SELECT team_name_abb AS fg_team, CAST(Season AS INTEGER) AS season,
           SUM(COALESCE(TRY_CAST(OAA AS DOUBLE), 0.0)) AS team_oaa
    FROM v_fangraphs_fielder
    WHERE CAST(Season AS INTEGER) BETWEEN %d AND %d
      AND team_name_abb IS NOT NULL AND team_name_abb NOT LIKE '%%Tms%%' AND team_name_abb != '- - -'
    GROUP BY 1, 2
  ", max_yr - 2L, max_yr)) |>
    as_tibble() |>
    mutate(team = ifelse(fg_team %in% names(FG_TO_SC), unname(FG_TO_SC[fg_team]), fg_team)) |>
    filter(team %in% MLB_DIVS$team) |>
    group_by(team) |>
    summarise(proj_oaa = 0.50 * stats::weighted.mean(team_oaa, w = ifelse(season == max(season), 2.0, 1.0)), .groups = "drop") |>
    mutate(def_factor = pmin(pmax(1.0 - 0.0008 * 0.55 * proj_oaa, 0.96), 1.04))

  pf_raw <- DBI::dbGetQuery(con, sprintf("
    WITH g AS (
      SELECT home_team AS team,
             SUM(CASE WHEN events IN ('strikeout','strikeout_double_play') THEN 1.0 ELSE 0.0 END) AS k,
             SUM(CASE WHEN events = 'home_run' THEN 1.0 ELSE 0.0 END) AS hr,
             SUM(CASE WHEN events IN ('single','double','triple') THEN 1.0 ELSE 0.0 END) AS h,
             COUNT(*) AS pa
      FROM v_statcast
      WHERE game_year BETWEEN %d AND %d AND game_type = 'R' AND events IS NOT NULL
      GROUP BY 1
    )
    SELECT team,
           0.5 + 0.5 * ((k/pa)  / (SUM(k)  OVER() / SUM(pa) OVER())) AS pk_k,
           0.5 + 0.5 * ((hr/pa) / (SUM(hr) OVER() / SUM(pa) OVER())) AS pk_hr,
           0.5 + 0.5 * ((h/pa)  / (SUM(h)  OVER() / SUM(pa) OVER())) AS pk_hit
    FROM g
  ", max_yr - 2L, max_yr)) |> as_tibble()

  list(oaa = oaa_raw, park = pf_raw)
}

build_team_rosters <- function(target_y, mode = c("M0_Baseline", "M1_PECOTA_Bio_v3")) {
  mode <- match.arg(mode)
  pf_p <- build_pitcher_features_for_year(target_y)
  pf_b <- build_batter_features_for_year(target_y)

  if (mode == "M0_Baseline") {
    p_use <- pf_p |>
      mutate(
        k_proj     = pmin(pmax(k_mar     + 0.008  * pn_k_z,  0.08), 0.42),
        bb_proj    = pmin(pmax(bb_mar,                       0.03), 0.18),
        hr_proj    = pmin(pmax(hr_mar    + 0.0025 * pn_hr_z, 0.010), 0.065),
        babip_proj = pmin(pmax(babip_mar + 0.0055 * pn_ew_z, 0.255), 0.340),
        mean_bf    = pmin(pmax(ifelse(gs_prev > 0, bf_prev / gs_prev, 22.0), 18.0), 25.5),
        fip_proj   = fip_mar
      )
    b_use <- pf_b |>
      mutate(
        k_proj  = pmin(pmax(k_mar  + 0.007  * pn_k_z,  0.07), 0.38),
        bb_proj = pmin(pmax(bb_mar,                    0.03), 0.20),
        hr_proj = pmin(pmax(hr_mar + 0.0025 * pn_hr_z, 0.006), 0.085),
        r1_proj = pmin(pmax(r1_mar + 0.004  * pn_ew_z, 0.09), 0.24),
        r2_proj = pmin(pmax(r2_mar + 0.002  * pn_ew_z, 0.02), 0.09),
        r3_proj = pmin(pmax(r3_mar,                    0.001), 0.02),
        iso_proj = iso_mar
      )
  } else {
    # Fit strictly causal VST & OLS pitcher component models on target_year < target_y
    # Zero ad-hoc multipliers (ADR-068/069/079/082 compliant): data learns exact signs & weights
    tr_p <- p_hist |> filter(target_year < target_y)
    fit_fip <- mlbr::mlbr_vst_fit(
      fip_next ~ sqrt_fip_mar + age_c + age_over30 + pn_k_z + pn_hr_z + pn_ew_z + ssw_z + seq_z,
      data = tr_p, method = "sqrt"
    )
    fit_k   <- stats::lm(k_bf_next  ~ k_mar     + age_c + age_over30 + pn_k_z  + ssw_z + seq_z, data = tr_p)
    fit_bb  <- stats::lm(bb_bf_next ~ bb_mar    + age_c + age_over30 + pn_k_z  + seq_z,         data = tr_p)
    fit_hr  <- mlbr::mlbr_vst_fit(
      hr_bf_next ~ sqrt(pmax(hr_mar, 1e-4)) + age_c + pn_hr_z + ssw_z + seq_z,
      data = tr_p, method = "sqrt"
    )
    fit_bab <- stats::lm(babip_next ~ babip_mar + age_c + pn_ew_z + ssw_z, data = tr_p)

    fip_hat <- mlbr::mlbr_vst_predict(fit_fip, newdata = pf_p)
    k_hat   <- as.numeric(stats::predict(fit_k,   newdata = pf_p))
    bb_hat  <- as.numeric(stats::predict(fit_bb,  newdata = pf_p))
    hr_hat  <- mlbr::mlbr_vst_predict(fit_hr,  newdata = pf_p)
    bab_hat <- as.numeric(stats::predict(fit_bab, newdata = pf_p))

    # Fit strictly causal Hawk-Eye batter ISO bridge (M1 vs M0 isolates pure bat-tracking lift, zero PN21 double-counting)
    tr_b <- if (target_y <= 2026L) b_2025 else bind_rows(b_2025, b_2026)
    fit_iso_m0 <- stats::lm(iso_next ~ iso_mar + age_c + age_over30 + pn_hr_z + pn_ew_z, data = tr_b)
    fit_iso_m1 <- stats::lm(iso_next ~ iso_mar + age_c + age_over30 + pn_hr_z + pn_ew_z + bs_z + sl_z + bl_z, data = tr_b)
    iso_m0_hat <- as.numeric(stats::predict(fit_iso_m0, newdata = pf_b))
    iso_m1_hat <- as.numeric(stats::predict(fit_iso_m1, newdata = pf_b))
    iso_hat    <- ifelse(pf_b$has_bt == 1, iso_m1_hat, iso_m0_hat)
    d_iso_bt   <- ifelse(pf_b$has_bt == 1, iso_m1_hat - iso_m0_hat, 0.0)

    p_use <- pf_p |>
      mutate(
        fip_proj   = pmin(pmax(fip_hat, 2.2), 6.5),
        k_proj     = pmin(pmax(k_hat,   0.08), 0.42),
        bb_proj    = pmin(pmax(bb_hat,  0.03), 0.18),
        hr_proj    = pmin(pmax(hr_hat,  0.010), 0.065),
        babip_proj = pmin(pmax(bab_hat, 0.255), 0.340),
        # Preserve starter leash parity with M0 (ADR-077 rejected unvalidated S1 leash heuristics)
        mean_bf    = pmin(pmax(ifelse(gs_prev > 0, bf_prev / gs_prev, 22.0), 18.0), 25.5)
      )

    b_use <- pf_b |>
      mutate(
        iso_proj  = pmin(pmax(iso_hat, 0.04), 0.35),
        d_iso     = pmin(pmax(d_iso_bt, -0.04), 0.04),
        k_proj    = pmin(pmax(k_mar  + 0.007  * pn_k_z, 0.07), 0.38),
        bb_proj   = pmin(pmax(bb_mar,                   0.03), 0.20),
        # Pure Hawk-Eye ISO lift (zero PN21 double-counting): allocate 65% to HR (3 TB), 35% to 2B (1 TB)
        hr_proj   = pmin(pmax(hr_mar + 0.0025 * pn_hr_z + 0.20 * d_iso, 0.006), 0.085),
        r1_proj   = pmin(pmax(r1_mar + 0.004  * pn_ew_z,                0.09),  0.24),
        r2_proj   = pmin(pmax(r2_mar + 0.002  * pn_ew_z + 0.30 * d_iso, 0.02),  0.09),
        r3_proj   = pmin(pmax(r3_mar,                                   0.001), 0.02)
      )
  }

  ctx <- get_oaa_park(target_y - 1L)
  rosters <- lapply(MLB_DIVS$team, function(tm) {
    sps <- p_use |> filter(team_prev == tm, gs_prev >= 3L) |> arrange(desc(gs_prev), desc(bf_prev)) |> slice_head(n = 5L)
    if (nrow(sps) < 5L) {
      extra <- p_use |> filter(team_prev == tm, !(pitcher_id %in% sps$pitcher_id)) |> arrange(desc(bf_prev)) |> slice_head(n = 5L - nrow(sps))
      sps <- bind_rows(sps, extra)
    }
    sp_objs <- lapply(seq_len(nrow(sps)), function(i) {
      r <- sps[i, ]
      mlbr::PitcherProfile(
        player_id = as.character(r$pitcher_id), name = paste0(tm, "_SP", i),
        hand = if (r$hand_prev %in% c("R", "L")) r$hand_prev else "R",
        k_rate = r$k_proj, bb_rate = r$bb_proj, hr_rate = r$hr_proj,
        babip = r$babip_proj, mean_bf = r$mean_bf, hook_sd = 3.5
      )
    })
    bps <- p_use |> filter(team_prev == tm, gs_prev < 3L, bf_prev >= 30L)
    bp_obj <- if (nrow(bps) > 0L) {
      mlbr::PitcherProfile(
        player_id = paste0(tm, "_BP"), name = paste0(tm, "_BP"), hand = "R",
        k_rate = stats::weighted.mean(bps$k_proj, bps$bf_prev),
        bb_rate = stats::weighted.mean(bps$bb_proj, bps$bf_prev),
        hr_rate = stats::weighted.mean(bps$hr_proj, bps$bf_prev),
        babip = stats::weighted.mean(bps$babip_proj, bps$bf_prev),
        mean_bf = 16.0, hook_sd = 3.0
      )
    } else {
      mlbr::PitcherProfile(player_id = paste0(tm, "_BP"), name = paste0(tm, "_BP"))
    }
    bats <- b_use |> filter(team_prev == tm) |> arrange(desc(pa_prev)) |> slice_head(n = 9L)
    bat_objs <- lapply(seq_len(nrow(bats)), function(i) {
      r <- bats[i, ]
      mlbr::BatterProfile(
        player_id = as.character(r$batter_id), name = paste0(tm, "_B", i),
        hand = if (r$hand_prev %in% c("R", "L", "S")) r$hand_prev else "R",
        k_rate = r$k_proj, bb_rate = r$bb_proj, hr_rate = r$hr_proj,
        single_rate = r$r1_proj, double_rate = r$r2_proj, triple_rate = r$r3_proj
      )
    })
    lu <- mlbr::LineupSpec(team = tm, batters = bat_objs)
    pf <- ctx$park |> filter(team == tm)
    park_obj <- if (nrow(pf) == 1L) list(k_factor = pf$pk_k, hr_factor = pf$pk_hr, hit_factor = pf$pk_hit) else list(k_factor = 1, hr_factor = 1, hit_factor = 1)
    dr <- ctx$oaa |> filter(team == tm)
    def_fac <- if (nrow(dr) == 1L) dr$def_factor else 1.0
    oaa_val <- if (nrow(dr) == 1L) dr$proj_oaa else 0.0

    list(
      team = tm, sps = sp_objs, bp = bp_obj, lineup = lu, park = park_obj,
      def_factor = def_fac, proj_oaa = oaa_val,
      sp_fip_avg = mean(sps$fip_proj, na.rm = TRUE),
      sp_s1_avg  = mean(sps$s1_risk_score, na.rm = TRUE),
      bat_iso_avg = mean(bats$iso_proj, na.rm = TRUE)
    )
  })
  names(rosters) <- MLB_DIVS$team
  list(rosters = rosters, pitchers = p_use, batters = b_use)
}

blend_sp <- function(sp_list, weights, tag) {
  w <- weights[seq_along(sp_list)]; w <- w / sum(w)
  mlbr::PitcherProfile(
    player_id = tag, name = tag, hand = sp_list[[1]]@hand,
    k_rate  = sum(w * vapply(sp_list, function(x) x@k_rate,  numeric(1))),
    bb_rate = sum(w * vapply(sp_list, function(x) x@bb_rate, numeric(1))),
    hr_rate = sum(w * vapply(sp_list, function(x) x@hr_rate, numeric(1))),
    babip   = sum(w * vapply(sp_list, function(x) x@babip,   numeric(1))),
    mean_bf = sum(w * vapply(sp_list, function(x) x@mean_bf, numeric(1))),
    hook_sd = 3.5
  )
}

sim_30x30_matrix <- function(rosters, seed_base, include_po = FALSE) {
  reg_sp <- lapply(MLB_DIVS$team, function(tm) blend_sp(rosters[[tm]]$sps, c(0.24, 0.22, 0.20, 0.18, 0.16), paste0(tm, "_REG")))
  names(reg_sp) <- MLB_DIVS$team
  p_reg <- matrix(0.5, nrow = 30L, ncol = 30L, dimnames = list(MLB_DIVS$team, MLB_DIVS$team))
  p_po  <- if (include_po) matrix(0.5, nrow = 30L, ncol = 30L, dimnames = list(MLB_DIVS$team, MLB_DIVS$team)) else NULL
  if (include_po) {
    po_sp <- lapply(MLB_DIVS$team, function(tm) blend_sp(rosters[[tm]]$sps[1:3], c(0.40, 0.35, 0.25), paste0(tm, "_PO")))
    names(po_sp) <- MLB_DIVS$team
  }
  for (h in seq_len(30L)) {
    ht <- MLB_DIVS$team[h]; hr <- rosters[[ht]]
    for (a in seq_len(30L)) {
      if (h == a) next
      at <- MLB_DIVS$team[a]; ar <- rosters[[at]]
      sim_r <- mlbr::GameSimulator$new(
        away_sp = reg_sp[[at]], home_sp = reg_sp[[ht]],
        away_lineup = ar$lineup, home_lineup = hr$lineup,
        away_bp = ar$bp, home_bp = hr$bp,
        config = mlbr::SimConfig(
          n_sims = N_PAIR_SIM, tto_fatigue = TRUE,
          park_k_factor = hr$park$k_factor, park_hr_factor = hr$park$hr_factor, park_hit_factor = hr$park$hit_factor,
          away_def_factor = ar$def_factor, home_def_factor = hr$def_factor,
          seed = seed_base + h * 100L + a
        )
      )$simulate()
      p_reg[h, a] <- mlbr::mlbr_calibrate_sim_probs(sim_r$p_home_win, hfa_logit = hfa_25, beta_temp = beta_temp_25)
      if (include_po) {
        sim_p <- mlbr::GameSimulator$new(
          away_sp = po_sp[[at]], home_sp = po_sp[[ht]],
          away_lineup = ar$lineup, home_lineup = hr$lineup,
          away_bp = ar$bp, home_bp = hr$bp,
          config = mlbr::SimConfig(
            n_sims = N_PAIR_SIM, tto_fatigue = TRUE,
            park_k_factor = hr$park$k_factor, park_hr_factor = hr$park$hr_factor, park_hit_factor = hr$park$hit_factor,
            away_def_factor = ar$def_factor, home_def_factor = hr$def_factor,
            seed = seed_base + 50000L + h * 100L + a
          )
        )$simulate()
        p_po[h, a] <- mlbr::mlbr_calibrate_sim_probs(sim_p$p_home_win, hfa_logit = hfa_25, beta_temp = beta_temp_25)
      }
    }
  }
  list(p_reg = p_reg, p_po = p_po)
}

# ==============================================================================
# 5. Part B: Strictly Causal Locked 2026 30-Team Pre-Season Win-Total Backtest
# ==============================================================================
cat("[3/6] Part B: Running strictly causal 2026 30-team Win-Total Backtest (M0 vs M1 PECOTA-Bio v3)...\n")

games26 <- DBI::dbGetQuery(con, "
  SELECT CAST(game_pk AS INTEGER) AS game_id,
         MIN(home_team) AS home_team, MIN(away_team) AS away_team,
         MAX(CAST(post_home_score AS INTEGER)) AS home_score,
         MAX(CAST(post_away_score AS INTEGER)) AS away_score
  FROM v_statcast
  WHERE game_year = 2026 AND game_type = 'R'
  GROUP BY 1 ORDER BY 1
") |>
  as_tibble() |>
  filter(home_team %in% MLB_DIVS$team, away_team %in% MLB_DIVS$team) |>
  mutate(actual_home_win = as.integer(home_score > away_score))

act26 <- bind_rows(
  games26 |> transmute(team = home_team, w = actual_home_win),
  games26 |> transmute(team = away_team, w = 1L - actual_home_win)
) |>
  group_by(team) |>
  summarise(actual_wins = sum(w), n_games = n(), .groups = "drop")

eval_2026_preseason <- function(mode_name, seed_base) {
  rb <- build_team_rosters(2026L, mode = mode_name)
  pm <- sim_30x30_matrix(rb$rosters, seed_base = seed_base, include_po = FALSE)$p_reg
  hi <- match(games26$home_team, MLB_DIVS$team)
  ai <- match(games26$away_team, MLB_DIVS$team)
  gl <- stats::qlogis(pmin(pmax(pm[cbind(hi, ai)], 1e-4), 1 - 1e-4))

  set.seed(seed_base + 777L)
  wmat <- matrix(0L, nrow = 30L, ncol = N_BT_SIM)
  for (s in seq_len(N_BT_SIM)) {
    sh <- stats::rnorm(30L, 0.0, SIGMA_TEAM_LOGIT)
    pg <- stats::plogis(gl + sh[hi] - sh[ai])
    hw <- as.integer(stats::runif(length(pg)) < pg)
    wmat[, s] <- tabulate(hi[hw == 1L], nbins = 30L) + tabulate(ai[hw == 0L], nbins = 30L)
  }
  df <- MLB_DIVS |>
    left_join(act26, by = "team") |>
    mutate(
      model = mode_name,
      proj_wins = rowMeans(wmat),
      p10_wins  = apply(wmat, 1, stats::quantile, probs = 0.10),
      p90_wins  = apply(wmat, 1, stats::quantile, probs = 0.90),
      in_pi80   = as.integer(actual_wins >= p10_wins & actual_wins <= p90_wins),
      crps      = vapply(seq_len(30L), function(i) emp_crps(wmat[i, ], actual_wins[i]), numeric(1)),
      err_wins  = proj_wins - actual_wins
    )
  metrics <- tibble(
    model = mode_name,
    n_teams = 30L,
    rmse_wins = sqrt(mean(df$err_wins^2)),
    mae_wins  = mean(abs(df$err_wins)),
    r2_wins   = stats::cor(df$proj_wins, df$actual_wins)^2,
    spearman  = stats::cor(df$proj_wins, df$actual_wins, method = "spearman"),
    cov80     = mean(df$in_pi80),
    mean_crps = mean(df$crps)
  )
  list(df = df, metrics = metrics)
}

# Common Random Numbers (same seed_base) eliminate MC noise in M1 - M0 delta
bt_m0 <- eval_2026_preseason("M0_Baseline",      891000L)
bt_m1 <- eval_2026_preseason("M1_PECOTA_Bio_v3", 891000L)
bt_summary <- bind_rows(bt_m0$metrics, bt_m1$metrics)
print(bt_summary)

# ==============================================================================
# 6. Part C: 2027 Unified Pre-Season Projections & 10,000-Season 12-Team Bracket
# ==============================================================================
cat("[4/6] Part C: Building 2027 PECOTA-Bio v3 30-team rosters & simulating 10,000 seasons...\n")

rb27 <- build_team_rosters(2027L, mode = "M1_PECOTA_Bio_v3")
pm27 <- sim_30x30_matrix(rb27$rosters, seed_base = 893000L, include_po = TRUE)
p_reg27 <- pm27$p_reg
p_po27  <- pm27$p_po

h_idx <- match(games26$home_team, MLB_DIVS$team)
a_idx <- match(games26$away_team, MLB_DIVS$team)
g_base_logit <- stats::qlogis(pmin(pmax(p_reg27[cbind(h_idx, a_idx)], 1e-4), 1 - 1e-4))
base_po_logit <- stats::qlogis(pmin(pmax(p_po27, 1e-4), 1 - 1e-4))
n_games_sched <- nrow(games26)

sim_series <- function(hi, lo, host_vec, p_mat) {
  need <- (length(host_vec) + 1L) %/% 2L
  w_hi <- 0L; w_lo <- 0L
  for (g in seq_along(host_vec)) {
    p_hi <- if (host_vec[g] == 1L) p_mat[hi, lo] else (1.0 - p_mat[lo, hi])
    if (stats::runif(1L) < p_hi) w_hi <- w_hi + 1L else w_lo <- w_lo + 1L
    if (w_hi == need) return(hi)
    if (w_lo == need) return(lo)
  }
  hi
}

al_divs <- list(which(MLB_DIVS$division == "AL East"),
                which(MLB_DIVS$division == "AL Central"),
                which(MLB_DIVS$division == "AL West"))
nl_divs <- list(which(MLB_DIVS$division == "NL East"),
                which(MLB_DIVS$division == "NL Central"),
                which(MLB_DIVS$division == "NL West"))

PAT_WC <- c(1L, 1L, 1L)
PAT_DS <- c(1L, 1L, 0L, 0L, 1L)
PAT_7  <- c(1L, 1L, 0L, 0L, 0L, 1L, 1L)

sim_league_bracket <- function(wins_s, tie_noise, divs_list, p_po_s) {
  div_w <- integer(3L)
  for (d in 1:3) {
    ix <- divs_list[[d]]
    div_w[d] <- ix[which.max(wins_s[ix] + tie_noise[ix])]
  }
  div_ord <- div_w[order(-(wins_s[div_w] + tie_noise[div_w]))]
  rem <- setdiff(unlist(divs_list), div_ord)
  wc_ord <- rem[order(-(wins_s[rem] + tie_noise[rem]))][1:3]
  s1 <- div_ord[1]; s2 <- div_ord[2]; s3 <- div_ord[3]
  s4 <- wc_ord[1];  s5 <- wc_ord[2];  s6 <- wc_ord[3]
  w_36  <- sim_series(s3, s6, PAT_WC, p_po_s)
  w_45  <- sim_series(s4, s5, PAT_WC, p_po_s)
  w_ds1 <- sim_series(s1, w_45, PAT_DS, p_po_s)
  w_ds2 <- sim_series(s2, w_36, PAT_DS, p_po_s)
  # MLB rule: ALCS/NLCS HFA goes to higher seed (1..6), not raw regular-season wins
  seeds_lg <- c(s1, s2, s3, s4, s5, s6)
  hi_cs <- if (match(w_ds1, seeds_lg) < match(w_ds2, seeds_lg)) w_ds1 else w_ds2
  lo_cs <- if (hi_cs == w_ds1) w_ds2 else w_ds1
  champ <- sim_series(hi_cs, lo_cs, PAT_7, p_po_s)
  list(div_w = div_ord, wc = wc_ord, bye = c(s1, s2), ds = c(s1, s2, w_36, w_45), cs = c(w_ds1, w_ds2), champ = champ)
}

set.seed(894000L)
wins_mat <- matrix(0L, nrow = 30L, ncol = N_SEASONS)
cnt_div <- integer(30L); cnt_wc <- integer(30L); cnt_bye <- integer(30L)
cnt_ds  <- integer(30L); cnt_cs <- integer(30L); cnt_pen <- integer(30L); cnt_ws <- integer(30L)

for (s in seq_len(N_SEASONS)) {
  sh <- stats::rnorm(30L, 0.0, SIGMA_TEAM_LOGIT)
  p_g <- stats::plogis(g_base_logit + sh[h_idx] - sh[a_idx])
  hw  <- as.integer(stats::runif(n_games_sched) < p_g)
  w_s <- tabulate(h_idx[hw == 1L], nbins = 30L) + tabulate(a_idx[hw == 0L], nbins = 30L)
  wins_mat[, s] <- w_s

  tie_n <- stats::runif(30L, 0, 1e-4)
  p_po_s <- stats::plogis(base_po_logit + outer(sh, sh, "-"))
  al_r <- sim_league_bracket(w_s, tie_n, al_divs, p_po_s)
  nl_r <- sim_league_bracket(w_s, tie_n, nl_divs, p_po_s)

  cnt_div[c(al_r$div_w, nl_r$div_w)] <- cnt_div[c(al_r$div_w, nl_r$div_w)] + 1L
  cnt_wc[c(al_r$wc, nl_r$wc)]        <- cnt_wc[c(al_r$wc, nl_r$wc)] + 1L
  cnt_bye[c(al_r$bye, nl_r$bye)]     <- cnt_bye[c(al_r$bye, nl_r$bye)] + 1L
  cnt_ds[c(al_r$ds, nl_r$ds)]        <- cnt_ds[c(al_r$ds, nl_r$ds)] + 1L
  cnt_cs[c(al_r$cs, nl_r$cs)]        <- cnt_cs[c(al_r$cs, nl_r$cs)] + 1L
  cnt_pen[c(al_r$champ, nl_r$champ)] <- cnt_pen[c(al_r$champ, nl_r$champ)] + 1L

  al_c <- al_r$champ; nl_c <- nl_r$champ
  hi_ws <- if ((w_s[al_c] + tie_n[al_c]) >= (w_s[nl_c] + tie_n[nl_c])) al_c else nl_c
  lo_ws <- if (hi_ws == al_c) nl_c else al_c
  ws_w <- sim_series(hi_ws, lo_ws, PAT_7, p_po_s)
  cnt_ws[ws_w] <- cnt_ws[ws_w] + 1L
}

# Compare directly against EXP-073 2027 baseline
exp073_27 <- arrow::read_parquet(file.path(repo, "models/fig_73_2027_win_totals_divisions.parquet")) |>
  transmute(team, wins_073 = mean_wins, p_playoffs_073 = p_playoffs, p_ws_073 = p_ws)

proj_2027_v3 <- MLB_DIVS |>
  mutate(
    mean_wins   = rowMeans(wins_mat),
    median_wins = apply(wins_mat, 1, stats::median),
    sd_wins     = apply(wins_mat, 1, stats::sd),
    p10_wins    = apply(wins_mat, 1, stats::quantile, probs = 0.10),
    p90_wins    = apply(wins_mat, 1, stats::quantile, probs = 0.90),
    p_div       = cnt_div / N_SEASONS,
    p_wc        = cnt_wc  / N_SEASONS,
    p_playoffs  = (cnt_div + cnt_wc) / N_SEASONS,
    p_bye       = cnt_bye / N_SEASONS,
    p_ds        = cnt_ds  / N_SEASONS,
    p_cs        = cnt_cs  / N_SEASONS,
    p_pennant   = cnt_pen / N_SEASONS,
    p_ws        = cnt_ws  / N_SEASONS,
    proj_oaa    = vapply(team, function(tm) rb27$rosters[[tm]]$proj_oaa, numeric(1)),
    sp_fip_avg  = vapply(team, function(tm) rb27$rosters[[tm]]$sp_fip_avg, numeric(1)),
    sp_s1_avg   = vapply(team, function(tm) rb27$rosters[[tm]]$sp_s1_avg, numeric(1)),
    bat_iso_avg = vapply(team, function(tm) rb27$rosters[[tm]]$bat_iso_avg, numeric(1))
  ) |>
  left_join(exp073_27, by = "team") |>
  mutate(
    delta_wins_vs_073     = mean_wins - wins_073,
    delta_playoffs_vs_073 = p_playoffs - p_playoffs_073,
    delta_ws_vs_073       = p_ws - p_ws_073
  ) |>
  arrange(desc(mean_wins))

print(proj_2027_v3 |> select(team, division, mean_wins, wins_073, delta_wins_vs_073, p_playoffs, p_ws, sp_fip_avg, bat_iso_avg) |> slice_head(n = 15))

# ==============================================================================
# 7. Save Gold ZSTD Parquets & Dark Cyber 4-Asset Figures
# ==============================================================================
cat("[5/6] Writing Gold ZSTD Parquets & 3 Dark Cyber 4-Asset Figures...\n")

arrow::write_parquet(oos_bench, file.path(out_proc, "exp089_pecota_bio_v3_oos_benchmark.parquet"), compression = "zstd")
arrow::write_parquet(proj_2027_v3, file.path(out_proc, "exp089_pecota_bio_v3_2027_teams_bracket.parquet"), compression = "zstd")
arrow::write_parquet(bt_summary, file.path(out_proc, "exp089_2026_team_backtest_summary.parquet"), compression = "zstd")

players_2027 <- bind_rows(
  rb27$pitchers |> transmute(role = "Pitcher", player_id = pitcher_id, player_name, team = team_prev,
                             age_prev, volume_prev = bf_prev, marcel_stat = fip_mar, v3_stat = fip_proj,
                             k_proj, bb_proj, hr_proj, s1_risk = s1_risk_score, ssw_z, seq_z),
  rb27$batters  |> transmute(role = "Batter",  player_id = batter_id,  player_name, team = team_prev,
                             age_prev, volume_prev = pa_prev, marcel_stat = iso_mar, v3_stat = iso_proj,
                             k_proj, bb_proj, hr_proj, s1_risk = NA_real_, ssw_z = NA_real_, seq_z = NA_real_)
)
arrow::write_parquet(players_2027, file.path(out_proc, "exp089_pecota_bio_v3_2027_players.parquet"), compression = "zstd")

# Figure 1: OOS Skill Waterfall (Player-Clustered 95% Bootstrap CI)
fig1_df <- oos_bench |>
  mutate(
    label = paste0(domain, "\n(", model, ")"),
    sig = ifelse(ci_hi_bps < 0, "Validated (<0 bps)", ifelse(delta_rmse_bps < 0, "Directional (<0)", "Neutral/Worse"))
  )

gg1 <- ggplot(fig1_df, aes(x = reorder(label, -delta_rmse_bps), y = delta_rmse_bps, fill = sig)) +
  geom_hline(yintercept = 0, color = "#94a3b8", linetype = "dashed") +
  geom_col(width = 0.62, alpha = 0.9) +
  geom_errorbar(aes(ymin = ci_lo_bps, ymax = ci_hi_bps), width = 0.22, color = "#e2e8f0", linewidth = 0.7) +
  geom_text(aes(label = sprintf("%+.1f bps\n(P=%.3f)", delta_rmse_bps, p_improve)),
            vjust = ifelse(fig1_df$delta_rmse_bps < 0, 1.4, -0.4), color = "#f8fafc", size = 3.1, fontface = "bold") +
  scale_fill_manual(values = c("Validated (<0 bps)" = "#10b981", "Directional (<0)" = "#38bdf8", "Neutral/Worse" = "#f43f5e")) +
  coord_flip() +
  labs(
    title = "EXP-089: PECOTA-Bio v3 Expanding-Window OOS RMSE Delta vs. Marcel + PitchNet v2.1",
    subtitle = sprintf("4,000-rep player-clustered bootstrap 95%% CIs | Negative bps = lower OOS RMSE (better) | 2026 Team CRPS: %.2f -> %.2f W",
                       bt_m0$metrics$mean_crps, bt_m1$metrics$mean_crps),
    x = NULL, y = "OOS RMSE Change vs. M0 Baseline (bps)", fill = "Gate Status",
    caption = "mlbr Wave 4 | Zero temporal leakage | Sqrt_VarCorr (ADR-086) + SSW (EXP-083) + SeqEnt+ (EXP-080) + Hawk-Eye ISO (EXP-078)"
  ) +
  theme_dark_cyber()

pl1 <- plotly::plot_ly(fig1_df, y = ~reorder(label, -delta_rmse_bps), x = ~delta_rmse_bps,
                       type = "bar", orientation = "h", color = ~sig,
                       colors = c("Validated (<0 bps)" = "#10b981", "Directional (<0)" = "#38bdf8", "Neutral/Worse" = "#f43f5e"),
                       error_x = list(array = fig1_df$ci_hi_bps - fig1_df$delta_rmse_bps,
                                      arrayminus = fig1_df$delta_rmse_bps - fig1_df$ci_lo_bps, color = "#e2e8f0"),
                       text = ~sprintf("%s: %+.1f bps [%.1f, %.1f], P=%.3f", label, delta_rmse_bps, ci_lo_bps, ci_hi_bps, p_improve),
                       hoverinfo = "text") |>
  plotly::layout(paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
                 title = "EXP-089: PECOTA-Bio v3 OOS Skill Delta (bps)",
                 xaxis = list(title = "Delta RMSE (bps)", gridcolor = "#1e293b"),
                 yaxis = list(title = "", gridcolor = "#1e293b"))
save_4assets(gg1, pl1, fig1_df, "fig_89_v3_oos_skill_waterfall")

# Figure 2: 2027 30-Team Win Totals + Delta vs EXP-073
fig2_df <- proj_2027_v3 |>
  mutate(
    team_ord = reorder(team, mean_wins),
    shift_dir = ifelse(delta_wins_vs_073 >= 0, "Up vs EXP-073", "Down vs EXP-073")
  )

gg2 <- ggplot(fig2_df, aes(y = team_ord)) +
  geom_vline(xintercept = 81, color = "#475569", linetype = "dotted") +
  geom_segment(aes(x = p10_wins, xend = p90_wins, yend = team_ord), color = "#334155", linewidth = 2.4, alpha = 0.7) +
  geom_point(aes(x = wins_073), color = "#94a3b8", size = 2.2, shape = 1, stroke = 1.1) +
  geom_point(aes(x = mean_wins, color = shift_dir), size = 3.0) +
  geom_text(aes(x = p90_wins + 1.0, label = sprintf("%.1f (%+.1f)", mean_wins, delta_wins_vs_073)),
            color = "#cbd5e1", size = 2.7, hjust = 0) +
  scale_color_manual(values = c("Up vs EXP-073" = "#10b981", "Down vs EXP-073" = "#f59e0b")) +
  facet_wrap(~division, scales = "free_y", ncol = 3) +
  xlim(50, 118) +
  labs(
    title = "EXP-089: 2027 MLB Win Totals — PECOTA-Bio v3 + C99 (pa_v3) vs. EXP-073",
    subtitle = "Solid dot = PECOTA-Bio v3 Mean Wins (bar = 10th–90th pctile) | Hollow circle = EXP-073 Baseline | 10,000 Seasons",
    x = "Projected 2027 Regular-Season Wins", y = NULL, color = "Shift vs EXP-073",
    caption = "mlbr Wave 4 | C99 GameSimulator (pa_v3) + ADR-069 TempCal + ADR-068 Orthogonal OAA"
  ) +
  theme_dark_cyber()

pl2 <- plotly::plot_ly(fig2_df, y = ~team_ord, x = ~mean_wins, type = "scatter", mode = "markers",
                       color = ~shift_dir, colors = c("Up vs EXP-073" = "#10b981", "Down vs EXP-073" = "#f59e0b"),
                       marker = list(size = 9),
                       text = ~sprintf("%s (%s): %.1f W [P10=%.0f, P90=%.0f] | vs EXP-073: %+.1f W | Playoff=%.1f%% | WS=%.1f%%",
                                       team, division, mean_wins, p10_wins, p90_wins, delta_wins_vs_073, 100*p_playoffs, 100*p_ws),
                       hoverinfo = "text") |>
  plotly::layout(paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
                 title = "EXP-089: 2027 Projected Win Totals (PECOTA-Bio v3)",
                 xaxis = list(title = "Projected Wins", gridcolor = "#1e293b"),
                 yaxis = list(title = "", gridcolor = "#1e293b"))
save_4assets(gg2, pl2, fig2_df, "fig_89_2027_win_totals_delta_vs_exp073", w = 12, h = 7.5)

# Figure 3: Top 16 2027 Playoff & World Series Odds
fig3_df <- proj_2027_v3 |>
  arrange(desc(p_ws), desc(p_playoffs)) |>
  slice_head(n = 16L) |>
  mutate(team_f = factor(team, levels = rev(team)))

fig3_long <- fig3_df |>
  select(team_f, team, division, p_playoffs, p_div, p_pennant, p_ws) |>
  pivot_longer(cols = c(p_playoffs, p_div, p_pennant, p_ws), names_to = "stage", values_to = "prob") |>
  mutate(stage = factor(stage,
                        levels = c("p_playoffs", "p_div", "p_pennant", "p_ws"),
                        labels = c("Make Playoffs", "Win Division", "Win Pennant", "Win World Series")))

gg3 <- ggplot(fig3_long, aes(x = team_f, y = 100 * prob, fill = stage)) +
  geom_col(position = "dodge", width = 0.72) +
  coord_flip() +
  scale_fill_manual(values = c("Make Playoffs" = "#38bdf8", "Win Division" = "#10b981",
                               "Win Pennant" = "#f59e0b", "Win World Series" = "#f43f5e")) +
  labs(
    title = "EXP-089: Top 16 2027 MLB Postseason Contenders (PECOTA-Bio v3 + C99 pa_v3)",
    subtitle = "Exact 12-team MLB playoff bracket (Bo3 WC -> Bo5 DS -> Bo7 CS -> Bo7 WS) with ace SP1-3 postseason weighting",
    x = NULL, y = "Simulated Probability (%)", fill = "Postseason Milestone",
    caption = "mlbr Wave 4 | 10,000 Monte Carlo seasons | Carried seasonal shock sigma_team = 0.032"
  ) +
  theme_dark_cyber()

pl3 <- plotly::plot_ly(fig3_df, y = ~team_f, x = ~round(100 * p_playoffs, 1), name = "Playoffs %", type = "bar", orientation = "h", marker = list(color = "#38bdf8")) |>
  plotly::add_trace(x = ~round(100 * p_div, 1), name = "Division %", marker = list(color = "#10b981")) |>
  plotly::add_trace(x = ~round(100 * p_pennant, 1), name = "Pennant %", marker = list(color = "#f59e0b")) |>
  plotly::add_trace(x = ~round(100 * p_ws, 1), name = "World Series %", marker = list(color = "#f43f5e")) |>
  plotly::layout(barmode = "group", paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
                 title = "EXP-089: Top 16 2027 Playoff & World Series Odds",
                 xaxis = list(title = "Probability (%)", gridcolor = "#1e293b"),
                 yaxis = list(title = "", gridcolor = "#1e293b"))
save_4assets(gg3, pl3, fig3_df, "fig_89_2027_playoff_ws_odds_v3", w = 11.5, h = 7.0)

# Gate Evaluation & Summary JSON
gate_p_fip <- (res_p_m1b$ci_hi_bps < 0) && (abs(res_p_m1b$bias_cand) < 0.05)
gate_b_iso <- (res_b_26$delta_rmse_bps <= 0)
gate_t_crps <- (bt_m1$metrics$mean_crps <= bt_m0$metrics$mean_crps) &&
               (bt_m1$metrics$cov80 >= 20/30) && (bt_m1$metrics$cov80 <= 28/30)
overall_pass <- gate_p_fip && gate_b_iso && gate_t_crps

summary_list <- list(
  experiment = "EXP-089",
  mode = if (is_smoke) "smoke" else "full",
  elapsed_sec = round(proc.time()[["elapsed"]] - t0, 1),
  gate_pitcher_fip = gate_p_fip,
  gate_batter_iso  = gate_b_iso,
  gate_team_crps   = gate_t_crps,
  overall_status   = if (overall_pass) "VALIDATED" else "PARTIAL_OR_REJECTED",
  oos_benchmark    = oos_bench,
  backtest_2026    = bt_summary,
  top5_2027        = proj_2027_v3 |> slice_head(n = 5L) |> select(team, division, mean_wins, wins_073, delta_wins_vs_073, p_playoffs, p_ws)
)
jsonlite::write_json(summary_list, file.path(out_mod, "exp089_summary.json"), auto_unbox = TRUE, pretty = TRUE)

cat(sprintf("[6/6] Done in %.1fs | Gates: FIP=%s | ISO=%s | TeamCRPS=%s => %s\n",
            summary_list$elapsed_sec, gate_p_fip, gate_b_iso, gate_t_crps, summary_list$overall_status))
