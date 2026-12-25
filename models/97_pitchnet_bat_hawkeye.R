#!/usr/bin/env Rscript
# ==============================================================================
# EXP-097: PitchNet-Bat — Batter-Centric Hawk-Eye Swing-Tracking,
#          Pitch Recognition & Multi-Tier Projection Audit
#
# Spec: specs/97_pitchnet_bat_hawkeye.md
# Usage:
#   Rscript models/97_pitchnet_bat_hawkeye.R --smoke
#   Rscript models/97_pitchnet_bat_hawkeye.R --full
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
  library(MASS)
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

out_proc <- if (is_smoke) file.path(tempdir(), "exp097_smoke") else file.path(lake, "data", "processed")
out_mod  <- if (is_smoke) out_proc else file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

N_BOOT    <- if (is_smoke) 400L else 4000L
SEED_MAIN <- 2026097L
set.seed(SEED_MAIN)

cat(sprintf("=== EXP-097 PitchNet-Bat [%s | N_BOOT=%d] ===\n",
            if (is_smoke) "SMOKE" else "FULL", N_BOOT))

# ------------------------------------------------------------------------------
# Helpers: Weighted Clustered Bootstrap (RMSE & Mean/Log-Loss) + Dark Cyber
# ------------------------------------------------------------------------------
boot_metric_delta <- function(loss_base, loss_cand, cluster_id,
                              weights = NULL,
                              mode = c("rmse", "mean"),
                              n_boot = 4000L, seed = 9701L) {
  mode <- match.arg(mode)
  if (is.null(weights)) weights <- rep(1.0, length(loss_base))
  ok <- is.finite(loss_base) & is.finite(loss_cand) & is.finite(weights) & weights > 0 & !is.na(cluster_id)
  lb <- loss_base[ok]; lc <- loss_cand[ok]; w_obs <- weights[ok]; cl <- as.character(cluster_id[ok])

  idx_by_cl <- split(seq_along(lb), cl)
  n_cl  <- length(idx_by_cl)
  cl_sb <- vapply(idx_by_cl, function(ix) sum(w_obs[ix] * lb[ix]), numeric(1))
  cl_sc <- vapply(idx_by_cl, function(ix) sum(w_obs[ix] * lc[ix]), numeric(1))
  cl_w  <- vapply(idx_by_cl, function(ix) sum(w_obs[ix]), numeric(1))

  eval_fn <- if (mode == "rmse") function(s, tw) sqrt(s / tw) else function(s, tw) s / tw
  val_b <- eval_fn(sum(cl_sb), sum(cl_w))
  val_c <- eval_fn(sum(cl_sc), sum(cl_w))
  delta_bps <- if (mode == "rmse") 10000 * (val_c - val_b) / val_b else 10000 * (val_c - val_b)

  set.seed(seed)
  draws <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    w <- as.integer(stats::rmultinom(1L, size = n_cl, prob = rep(1 / n_cl, n_cl)))
    tw <- sum(w * cl_w)
    vb <- eval_fn(sum(w * cl_sb), tw)
    vc <- eval_fn(sum(w * cl_sc), tw)
    draws[b] <- if (mode == "rmse") 10000 * (vc - vb) / vb else 10000 * (vc - vb)
  }
  tibble(
    n_obs = length(lb),
    n_clusters = n_cl,
    metric_base = val_b,
    metric_cand = val_c,
    delta_bps = delta_bps,
    ci_lo_bps = unname(stats::quantile(draws, 0.025)),
    ci_hi_bps = unname(stats::quantile(draws, 0.975)),
    p_improve = mean(draws < 0)
  )
}

theme_dark_cyber <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background   = element_rect(fill = "#090d16", color = NA),
      panel.background  = element_rect(fill = "#111827", color = "#1e293b", linewidth = 0.5),
      panel.grid.major  = element_line(color = "#1e293b", linewidth = 0.35),
      panel.grid.minor  = element_blank(),
      text              = element_text(color = "#e2e8f0"),
      axis.text         = element_text(color = "#94a3b8"),
      axis.title        = element_text(color = "#e2e8f0", face = "bold"),
      plot.title        = element_text(color = "#f8fafc", face = "bold", size = base_size + 3),
      plot.subtitle     = element_text(color = "#94a3b8", size = base_size - 0.5),
      plot.caption      = element_text(color = "#64748b", size = base_size - 2),
      legend.background = element_rect(fill = "#090d16", color = NA),
      legend.key        = element_rect(fill = "#111827", color = NA),
      legend.text       = element_text(color = "#cbd5e1"),
      strip.background  = element_rect(fill = "#1e293b", color = NA),
      strip.text        = element_text(color = "#38bdf8", face = "bold")
    )
}

save_4assets <- function(stem, gg_obj, pl_obj, data_df, w = 11, h = 6.5) {
  p_png <- file.path(out_mod, paste0(stem, ".png"))
  p_rds <- file.path(out_mod, paste0(stem, ".rds"))
  p_par <- file.path(out_mod, paste0(stem, ".parquet"))
  p_htm <- file.path(out_mod, paste0(stem, ".html"))

  ggsave(p_png, plot = gg_obj, width = w, height = h, dpi = 300, bg = "#090d16")
  saveRDS(list(ggplot = gg_obj, plotly = pl_obj), p_rds)
  arrow::write_parquet(data_df, p_par, compression = "zstd")
  htmlwidgets::saveWidget(pl_obj, p_htm, selfcontained = TRUE, background = "#090d16")
  unlink(file.path(out_mod, paste0(stem, "_files")), recursive = TRUE, force = TRUE)
}

# ------------------------------------------------------------------------------
# [1/6] Load Full-Population Pitch Telemetry (2023-2026) via DuckDB
# ------------------------------------------------------------------------------
cat("[1/6] Loading Statcast + Features + Biomechanics + PitchNet v2.1 (2023-2026)...\n")
con <- mlbr::lake_duckdb()
on.exit(try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE), add = TRUE)

smoke_clause <- if (is_smoke) "AND (CAST(s.game_pk AS BIGINT) % 5 = 0)" else ""

pitch_df <- DBI::dbGetQuery(con, sprintf("
  SELECT
    CAST(s.game_year AS INTEGER) AS game_year,
    CAST(s.game_date AS DATE)    AS game_date,
    CAST(s.game_pk AS BIGINT)    AS game_pk,
    CAST(s.at_bat_number AS INTEGER) AS at_bat_number,
    CAST(s.pitch_number AS INTEGER)  AS pitch_number,
    CAST(s.batter AS BIGINT)     AS batter_id,
    CAST(s.pitcher AS BIGINT)    AS pitcher_id,
    CAST(s.balls AS INTEGER)     AS balls,
    CAST(s.strikes AS INTEGER)   AS strikes,
    TRY_CAST(s.release_speed AS DOUBLE) AS release_speed,
    TRY_CAST(s.delta_run_exp AS DOUBLE) AS delta_run_exp,
    TRY_CAST(s.woba_value AS DOUBLE)    AS woba_value,
    TRY_CAST(s.woba_denom AS DOUBLE)    AS woba_denom,
    TRY_CAST(s.estimated_woba_using_speedangle AS DOUBLE) AS xwoba_evla,
    CAST(s.events AS VARCHAR)    AS events,
    CAST(f.vaa AS DOUBLE)        AS vaa,
    CAST(f.is_swing AS INTEGER)  AS is_swing,
    CAST(f.is_whiff AS INTEGER)  AS is_whiff,
    CAST(f.is_in_zone AS INTEGER) AS is_in_zone,
    TRY_CAST(s.bat_speed AS DOUBLE)        AS bat_speed,
    TRY_CAST(s.swing_length AS DOUBLE)     AS swing_length,
    TRY_CAST(s.attack_angle AS DOUBLE)     AS attack_angle,
    TRY_CAST(s.attack_direction AS DOUBLE) AS attack_direction,
    TRY_CAST(s.swing_path_tilt AS DOUBLE)  AS swing_path_tilt,
    TRY_CAST(s.intercept_ball_minus_batter_pos_x_inches AS DOUBLE) AS intercept_x,
    TRY_CAST(s.intercept_ball_minus_batter_pos_y_inches AS DOUBLE) AS intercept_y,
    CAST(b.is_squared_up AS DOUBLE) AS is_squared_up,
    CAST(b.is_blast AS DOUBLE)      AS is_blast,
    CAST(b.sq_ratio AS DOUBLE)      AS sq_ratio,
    CAST(p.pn21_p_swing AS DOUBLE)   AS pn21_p_swing,
    CAST(p.pn21_p_whiff AS DOUBLE)   AS pn21_p_whiff,
    CAST(p.pn21_p_cs AS DOUBLE)      AS pn21_p_cs,
    CAST(p.pn21_p_in_play AS DOUBLE) AS pn21_p_in_play,
    CAST(p.pn21_ewoba_bip AS DOUBLE) AS pn21_ewoba_bip
  FROM v_statcast s
  INNER JOIN v_statcast_features f
    ON s.game_pk = f.game_pk AND s.at_bat_number = f.at_bat_number AND s.pitch_number = f.pitch_number
  LEFT JOIN v_statcast_biomechanics b
    ON s.game_pk = b.game_pk AND s.at_bat_number = b.at_bat_number AND s.pitch_number = b.pitch_number
  INNER JOIN v_statcast_pitchnet_v21 p
    ON s.game_pk = p.game_pk AND s.at_bat_number = p.at_bat_number AND s.pitch_number = p.pitch_number
  WHERE s.game_year BETWEEN 2023 AND 2026
    AND s.game_type = 'R'
    %s
", smoke_clause)) |>
  as_tibble() |>
  mutate(
    p_whiff_cond_pn21 = pmin(pmax(pn21_p_whiff / pmax(pn21_p_swing, 0.05), 0.01), 0.99),
    logit_whiff_pn21  = qlogis(p_whiff_cond_pn21),
    plane_mismatch    = abs(attack_angle + vaa),
    ideal_aa          = as.numeric(!is.na(attack_angle) & attack_angle >= 5 & attack_angle <= 20),
    fast_swing        = as.numeric(!is.na(bat_speed) & bat_speed >= 75),
    is_bip            = as.integer(!is.na(woba_denom) & woba_denom > 0 & !is.na(xwoba_evla))
  )

cat(sprintf("    Loaded %s pitches (%s Hawk-Eye tracked swings, %s tracked BIP).\n",
            format(nrow(pitch_df), big.mark = ","),
            format(sum(!is.na(pitch_df$bat_speed) & pitch_df$is_swing == 1L), big.mark = ","),
            format(sum(!is.na(pitch_df$bat_speed) & pitch_df$is_bip == 1L), big.mark = ",")))

# ------------------------------------------------------------------------------
# [2/6] Strict Chronological Stage 1-3 Pitch Models & Gate 1 (Locked 2026)
# ------------------------------------------------------------------------------
cat("[2/6] Fitting chronological Stage 1-3 models (train < y -> score y) & Gate 1 (2026)...\n")

pitch_df$sd_rv        <- NA_real_
pitch_df$bat_power_he <- NA_real_

for (yy in c(2024L, 2025L, 2026L)) {
  tr_all <- pitch_df |> filter(game_year < yy, is.finite(delta_run_exp), is.finite(vaa), is.finite(release_speed))
  te_idx <- which(pitch_df$game_year == yy)
  te_all <- pitch_df[te_idx, ]

  fit_rv_sw <- stats::lm(
    delta_run_exp ~ factor(balls) + factor(strikes) + is_in_zone + pn21_p_whiff + pn21_ewoba_bip + vaa + release_speed,
    data = tr_all |> filter(is_swing == 1L)
  )
  fit_rv_tk <- stats::lm(
    delta_run_exp ~ factor(balls) + factor(strikes) + is_in_zone + pn21_p_cs + vaa + release_speed,
    data = tr_all |> filter(is_swing == 0L)
  )
  rv_sw <- suppressWarnings(as.numeric(stats::predict(fit_rv_sw, newdata = te_all)))
  rv_tk <- suppressWarnings(as.numeric(stats::predict(fit_rv_tk, newdata = te_all)))
  pitch_df$sd_rv[te_idx] <- (te_all$is_swing - te_all$pn21_p_swing) * (rv_sw - rv_tk)

  tr_bip <- pitch_df |> filter(
    game_year < yy, is_bip == 1L, is.finite(woba_value),
    is.finite(bat_speed), is.finite(swing_length), is.finite(attack_angle),
    is.finite(attack_direction), is.finite(swing_path_tilt),
    is.finite(plane_mismatch), is.finite(intercept_x), is.finite(intercept_y)
  )
  fit_b1 <- stats::lm(
    woba_value ~ pn21_ewoba_bip + bat_speed + I(bat_speed^2) + swing_length +
      attack_angle + I(attack_angle^2) + ideal_aa + plane_mismatch +
      attack_direction + swing_path_tilt + intercept_x + intercept_y,
    data = tr_bip
  )
  ok_sw <- !is.na(te_all$bat_speed) & is.finite(te_all$swing_length) &
    is.finite(te_all$attack_angle) & is.finite(te_all$attack_direction) &
    is.finite(te_all$swing_path_tilt) & is.finite(te_all$plane_mismatch) &
    is.finite(te_all$intercept_x) & is.finite(te_all$intercept_y)
  pred_bp <- rep(NA_real_, length(te_idx))
  pred_bp[ok_sw] <- pmin(pmax(as.numeric(stats::predict(fit_b1, newdata = te_all[ok_sw, ])), 0.0), 2.0)
  pitch_df$bat_power_he[te_idx] <- pred_bp
}

# Gate 1A: Locked 2026 Swing-Whiff Model (2024-2025 Train -> 2026 Locked Test)
sw_tr <- pitch_df |> filter(
  game_year %in% c(2024L, 2025L), is_swing == 1L,
  is.finite(bat_speed), is.finite(swing_length), is.finite(attack_angle),
  is.finite(swing_path_tilt), is.finite(plane_mismatch),
  is.finite(intercept_x), is.finite(intercept_y)
)
sw_te <- pitch_df |> filter(
  game_year == 2026L, is_swing == 1L,
  is.finite(bat_speed), is.finite(swing_length), is.finite(attack_angle),
  is.finite(swing_path_tilt), is.finite(plane_mismatch),
  is.finite(intercept_x), is.finite(intercept_y)
)

fit_wh_pn <- stats::glm(is_whiff ~ logit_whiff_pn21 + factor(balls) + factor(strikes),
                        data = sw_tr, family = binomial())
fit_wh_he <- stats::glm(is_whiff ~ logit_whiff_pn21 + factor(balls) + factor(strikes) +
                          bat_speed + swing_length + attack_angle + swing_path_tilt +
                          plane_mismatch + intercept_x + intercept_y,
                        data = sw_tr, family = binomial())

p_wh_pn <- pmin(pmax(as.numeric(stats::predict(fit_wh_pn, newdata = sw_te, type = "response")), 1e-6), 1 - 1e-6)
p_wh_he <- pmin(pmax(as.numeric(stats::predict(fit_wh_he, newdata = sw_te, type = "response")), 1e-6), 1 - 1e-6)
ll_wh_pn <- -(sw_te$is_whiff * log(p_wh_pn) + (1 - sw_te$is_whiff) * log(1 - p_wh_pn))
ll_wh_he <- -(sw_te$is_whiff * log(p_wh_he) + (1 - sw_te$is_whiff) * log(1 - p_wh_he))

g1_whiff <- boot_metric_delta(ll_wh_pn, ll_wh_he, sw_te$game_pk, mode = "mean", n_boot = N_BOOT, seed = 9701L) |>
  mutate(gate = "Gate_1A_Whiff_LogLoss", baseline = "M_whiff_PN21", candidate = "M_whiff_HE", metric_name = "log_loss")

# Gate 1B: Locked 2026 BIP wOBA Damage Models (complete-case intersection across B0..B3)
bip_tr <- pitch_df |> filter(
  game_year %in% c(2024L, 2025L), is_bip == 1L, is.finite(woba_value),
  is.finite(bat_speed), is.finite(swing_length), is.finite(attack_angle),
  is.finite(attack_direction), is.finite(swing_path_tilt),
  is.finite(plane_mismatch), is.finite(intercept_x), is.finite(intercept_y),
  is.finite(is_squared_up), is.finite(is_blast), is.finite(sq_ratio)
)
bip_te <- pitch_df |> filter(
  game_year == 2026L, is_bip == 1L, is.finite(woba_value),
  is.finite(bat_speed), is.finite(swing_length), is.finite(attack_angle),
  is.finite(attack_direction), is.finite(swing_path_tilt),
  is.finite(plane_mismatch), is.finite(intercept_x), is.finite(intercept_y),
  is.finite(is_squared_up), is.finite(is_blast), is.finite(sq_ratio)
)

m_b0 <- stats::lm(woba_value ~ pn21_ewoba_bip, data = bip_tr)
m_b1 <- stats::lm(woba_value ~ pn21_ewoba_bip + bat_speed + I(bat_speed^2) + swing_length +
                    attack_angle + I(attack_angle^2) + ideal_aa + plane_mismatch +
                    attack_direction + swing_path_tilt + intercept_x + intercept_y,
                  data = bip_tr)
m_b2 <- stats::lm(woba_value ~ pn21_ewoba_bip + bat_speed + I(bat_speed^2) + swing_length +
                    attack_angle + I(attack_angle^2) + ideal_aa + plane_mismatch +
                    attack_direction + swing_path_tilt + intercept_x + intercept_y +
                    is_squared_up + is_blast + sq_ratio,
                  data = bip_tr)

se_b0 <- (bip_te$woba_value - as.numeric(stats::predict(m_b0, newdata = bip_te)))^2
se_b1 <- (bip_te$woba_value - as.numeric(stats::predict(m_b1, newdata = bip_te)))^2
se_b2 <- (bip_te$woba_value - as.numeric(stats::predict(m_b2, newdata = bip_te)))^2
se_b3 <- (bip_te$woba_value - bip_te$xwoba_evla)^2

g1_bip_b1 <- boot_metric_delta(se_b0, se_b1, bip_te$game_pk, mode = "rmse", n_boot = N_BOOT, seed = 9702L) |>
  mutate(gate = "Gate_1B_BIP_RMSE", baseline = "B0_PitchNet", candidate = "B1_HawkEye_Kinematics", metric_name = "rmse_woba")
g1_bip_b2 <- boot_metric_delta(se_b0, se_b2, bip_te$game_pk, mode = "rmse", n_boot = N_BOOT, seed = 9703L) |>
  mutate(gate = "Gate_1B_BIP_RMSE", baseline = "B0_PitchNet", candidate = "B2_HawkEye_Impact", metric_name = "rmse_woba")
g1_bip_b3 <- boot_metric_delta(se_b0, se_b3, bip_te$game_pk, mode = "rmse", n_boot = N_BOOT, seed = 9704L) |>
  mutate(gate = "Gate_1B_BIP_RMSE_Ref", baseline = "B0_PitchNet", candidate = "B3_EV_LA_Ref", metric_name = "rmse_woba")

pitch_eval_tbl <- bind_rows(g1_whiff, g1_bip_b1, g1_bip_b2, g1_bip_b3) |>
  dplyr::select(gate, baseline, candidate, metric_name, everything())

cat("    Gate 1 Locked 2026 Pitch-Level Results:\n")
print(pitch_eval_tbl |> dplyr::select(gate, candidate, n_obs, metric_base, metric_cand, delta_bps, ci_lo_bps, ci_hi_bps))

plane_curve_df <- sw_te |>
  mutate(plane_bin = pmin(floor(plane_mismatch / 3) * 3 + 1.5, 31.5)) |>
  group_by(plane_bin) |>
  summarise(
    n_swings = n(),
    whiff_rate = mean(is_whiff),
    pn21_whiff_exp = mean(p_whiff_cond_pn21),
    whiff_resid = mean(is_whiff - p_whiff_cond_pn21),
    bip_woba = mean(woba_value[is_bip == 1L], na.rm = TRUE),
    .groups = "drop"
  ) |>
  filter(n_swings >= 200L)

# ------------------------------------------------------------------------------
# [3/6] Gate 2 — Odd/Even Game Split-Half Reliability (r_SB) & Harmonic N50
# ------------------------------------------------------------------------------
cat("[3/6] Computing Odd/Even Game Split-Half Reliability & Year-Prior EB Priors...\n")

game_bat <- pitch_df |>
  filter(game_year %in% c(2024L, 2025L, 2026L)) |>
  mutate(
    is_pa     = as.integer(!is.na(events) & events != ""),
    is_k      = as.integer(events %in% c("strikeout", "strikeout_double_play")),
    is_bb     = as.integer(events %in% c("walk")),
    is_hit    = as.integer(events %in% c("single", "double", "triple", "home_run")),
    is_hr     = as.integer(events == "home_run"),
    tb_extra  = case_when(events == "double" ~ 1, events == "triple" ~ 2, events == "home_run" ~ 3, TRUE ~ 0),
    is_ab     = as.integer(is_pa == 1L & !(events %in% c("walk", "hit_by_pitch", "sac_fly", "sac_bunt", "catcher_interf", "sac_fly_double_play"))),
    o_pitch   = as.integer(is_in_zone == 0L),
    z_pitch   = as.integer(is_in_zone == 1L),
    o_res     = if_else(is_in_zone == 0L, is_swing - pn21_p_swing, NA_real_),
    z_res     = if_else(is_in_zone == 1L, is_swing - pn21_p_swing, NA_real_),
    b2b_res   = if_else(is_swing == 1L, (1 - is_whiff) - (1 - p_whiff_cond_pn21), NA_real_),
    has_he    = as.integer(is_swing == 1L & !is.na(bat_speed))
  ) |>
  group_by(game_year, batter_id, game_pk, game_date) |>
  summarise(
    n_pitches = n(),
    n_pa      = sum(is_pa),
    n_ab      = sum(is_ab),
    n_k       = sum(is_k),
    n_bb      = sum(is_bb),
    n_hit     = sum(is_hit),
    n_hr      = sum(is_hr),
    tb_extra  = sum(tb_extra),
    woba_num  = sum(woba_value * woba_denom, na.rm = TRUE),
    woba_den  = sum(woba_denom, na.rm = TRUE),
    xwoba_num = sum(if_else(is_bip == 1L, xwoba_evla, woba_value) * woba_denom, na.rm = TRUE),
    n_swings  = sum(is_swing),
    n_he      = sum(has_he),
    n_o       = sum(o_pitch),
    n_z       = sum(z_pitch),
    sd_rv_sum = sum(sd_rv, na.rm = TRUE),
    sd_rv_n   = sum(!is.na(sd_rv)),
    o_res_sum = sum(o_res, na.rm = TRUE),
    z_res_sum = sum(z_res, na.rm = TRUE),
    b2b_sum   = sum(b2b_res, na.rm = TRUE),
    pm_sum    = sum(if_else(has_he == 1L, plane_mismatch, NA_real_), na.rm = TRUE),
    bp_sum    = sum(if_else(has_he == 1L, bat_power_he, NA_real_), na.rm = TRUE),
    bp_n      = sum(has_he == 1L & !is.na(bat_power_he)),
    bs_sum    = sum(if_else(has_he == 1L, bat_speed, NA_real_), na.rm = TRUE),
    sl_sum    = sum(if_else(has_he == 1L, swing_length, NA_real_), na.rm = TRUE),
    fs_sum    = sum(if_else(has_he == 1L, fast_swing, NA_real_), na.rm = TRUE),
    iaa_sum   = sum(if_else(has_he == 1L, ideal_aa, NA_real_), na.rm = TRUE),
    iy_sum    = sum(if_else(has_he == 1L, intercept_y, NA_real_), na.rm = TRUE),
    bl_sum    = sum(if_else(has_he == 1L, is_blast, NA_real_), na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(game_year, batter_id, game_date, game_pk) |>
  group_by(game_year, batter_id) |>
  mutate(half = if_else(row_number() %% 2L == 1L, "odd", "even")) |>
  ungroup()

# 90th-percentile bat speed (season & odd/even split)
bs90_half <- pitch_df |>
  filter(game_year %in% c(2024L, 2025L, 2026L), is_swing == 1L, !is.na(bat_speed)) |>
  inner_join(game_bat |> dplyr::select(game_year, batter_id, game_pk, half),
             by = c("game_year", "batter_id", "game_pk")) |>
  group_by(game_year, batter_id, half) |>
  summarise(bat_speed_90p = unname(stats::quantile(bat_speed, 0.90, na.rm = TRUE)), .groups = "drop")

bs90_season <- pitch_df |>
  filter(game_year %in% c(2024L, 2025L, 2026L), is_swing == 1L, !is.na(bat_speed)) |>
  group_by(game_year, batter_id) |>
  summarise(bat_speed_90p = unname(stats::quantile(bat_speed, 0.90, na.rm = TRUE)),
            n_he_bs = n(), .groups = "drop")

min_pa_rel <- if (is_smoke) 50L else 250L
compute_reliability_for_year <- function(yy) {
  h <- game_bat |>
    filter(game_year == yy) |>
    group_by(batter_id, half) |>
    summarise(
      n_pa = sum(n_pa), n_ab = sum(n_ab), n_p = sum(n_pitches),
      n_sw = sum(n_swings), n_he = sum(n_he), bp_n = sum(bp_n),
      n_o = sum(n_o), n_z = sum(n_z),
      sd_rv_100      = 100 * sum(sd_rv_sum) / pmax(sum(sd_rv_n), 1),
      o_chase_resid  = sum(o_res_sum) / pmax(sum(n_o), 1),
      z_swing_resid  = sum(z_res_sum) / pmax(sum(n_z), 1),
      b2b_resid      = sum(b2b_sum) / pmax(sum(n_sw), 1),
      plane_mismatch = sum(pm_sum) / pmax(sum(n_he), 1),
      bat_power_he   = sum(bp_sum) / pmax(sum(bp_n), 1),
      bat_speed      = sum(bs_sum) / pmax(sum(n_he), 1),
      swing_length   = sum(sl_sum) / pmax(sum(n_he), 1),
      fast_swing     = sum(fs_sum) / pmax(sum(n_he), 1),
      ideal_aa       = sum(iaa_sum) / pmax(sum(n_he), 1),
      intercept_y    = sum(iy_sum) / pmax(sum(n_he), 1),
      blast_rate     = sum(bl_sum) / pmax(sum(n_he), 1),
      k_rate         = sum(n_k) / pmax(sum(n_pa), 1),
      bb_rate        = sum(n_bb) / pmax(sum(n_pa), 1),
      iso            = sum(tb_extra) / pmax(sum(n_ab), 1),
      woba           = sum(woba_num) / pmax(sum(woba_den), 1),
      xwoba          = sum(xwoba_num) / pmax(sum(woba_den), 1),
      hit_rate       = sum(n_hit) / pmax(sum(n_pa), 1),
      .groups = "drop"
    ) |>
    left_join(bs90_half |> filter(game_year == yy) |> dplyr::select(-game_year), by = c("batter_id", "half"))

  qual <- h |> group_by(batter_id) |> summarise(tot_pa = sum(n_pa), tot_he = sum(n_he), .groups = "drop") |>
    filter(tot_pa >= min_pa_rel, tot_he >= 30L)
  h <- h |> inner_join(qual, by = "batter_id")
  h_odd  <- h |> filter(half == "odd")  |> arrange(batter_id)
  h_even <- h |> filter(half == "even") |> arrange(batter_id)
  common <- intersect(h_odd$batter_id, h_even$batter_id)
  h_odd  <- h_odd  |> filter(batter_id %in% common)
  h_even <- h_even |> filter(batter_id %in% common)

  specs <- tibble::tribble(
    ~metric,          ~family,       ~unit,     ~n_col,
    "bat_speed",      "Hawk-Eye",    "swings",  "n_he",
    "bat_speed_90p",  "Hawk-Eye",    "swings",  "n_he",
    "swing_length",   "Hawk-Eye",    "swings",  "n_he",
    "fast_swing",     "Hawk-Eye",    "swings",  "n_he",
    "ideal_aa",       "PitchNet-Bat","swings",  "n_he",
    "plane_mismatch", "PitchNet-Bat","swings",  "n_he",
    "intercept_y",    "PitchNet-Bat","swings",  "n_he",
    "bat_power_he",   "PitchNet-Bat","swings",  "bp_n",
    "b2b_resid",      "PitchNet-Bat","swings",  "n_sw",
    "o_chase_resid",  "PitchNet-Bat","pitches", "n_o",
    "z_swing_resid",  "PitchNet-Bat","pitches", "n_z",
    "sd_rv_100",      "PitchNet-Bat","pitches", "n_p",
    "blast_rate",     "Hawk-Eye",    "swings",  "n_he",
    "k_rate",         "Traditional", "PA",      "n_pa",
    "bb_rate",        "Traditional", "PA",      "n_pa",
    "iso",            "Traditional", "AB",      "n_ab",
    "xwoba",          "Traditional", "PA",      "n_pa",
    "woba",           "Traditional", "PA",      "n_pa",
    "hit_rate",       "Traditional", "PA",      "n_pa"
  )

  purrr::pmap_dfr(specs, function(metric, family, unit, n_col) {
    x <- h_odd[[metric]]; y <- h_even[[metric]]
    nh <- 0.5 * (h_odd[[n_col]] + h_even[[n_col]])
    ok <- is.finite(x) & is.finite(y) & is.finite(nh) & nh > 0
    r_half <- stats::cor(x[ok], y[ok])
    r_sb   <- (2 * r_half) / (1 + r_half)
    # Harmonic mean of half-season sample size (robust to PA range 250..700)
    harm_n_half <- 1 / mean(1 / nh[ok])
    n50 <- harm_n_half * (1 - pmax(r_half, 0.05)) / pmax(r_half, 0.05)
    tibble(
      game_year = yy, metric = metric, family = family, unit = unit,
      n_batters = sum(ok), r_half = r_half, r_sb = r_sb, n50 = n50
    )
  })
}

rel_2024 <- compute_reliability_for_year(2024L)
rel_2025 <- compute_reliability_for_year(2025L)
rel_2026 <- compute_reliability_for_year(2026L)
rel_all  <- bind_rows(rel_2024, rel_2025, rel_2026)

cat("    Gate 2 2026 Split-Half Reliability (r_SB) & Harmonic N50:\n")
print(rel_2026 |> arrange(desc(r_sb)) |> dplyr::select(metric, family, r_sb, n50, unit), n = 19)

# ------------------------------------------------------------------------------
# [4/6] Year-Prior EB Batter-Season Panel (2024-2026) & Gate 3 (Level-Field Ridge)
# ------------------------------------------------------------------------------
cat("[4/6] Building Strictly Causal EB Trait Panel & Gate 3 (2025->2026 Locked OOS)...\n")

# Year-specific prior k_eb (strictly y - 1 for 2025 & 2026; fixed conservative k=50 for 2024)
k_prior_for_year <- function(yy) {
  if (yy == 2024L) {
    setNames(rep(50.0, nrow(rel_2024)), rel_2024$metric)
  } else if (yy == 2025L) {
    setNames(pmin(pmax(rel_2024$n50, 10), 1500), rel_2024$metric)
  } else {
    setNames(pmin(pmax(rel_2025$n50, 10), 1500), rel_2025$metric)
  }
}

bat_season_raw <- game_bat |>
  group_by(game_year, batter_id) |>
  summarise(
    n_pitches = sum(n_pitches), n_pa = sum(n_pa), n_ab = sum(n_ab),
    n_k = sum(n_k), n_bb = sum(n_bb), n_hit = sum(n_hit), n_hr = sum(n_hr),
    tb_extra = sum(tb_extra),
    woba_num = sum(woba_num), woba_den = sum(woba_den), xwoba_num = sum(xwoba_num),
    n_sw = sum(n_swings), n_he = sum(n_he), n_o = sum(n_o), n_z = sum(n_z),
    sd_rv_n = sum(sd_rv_n), bp_n = sum(bp_n),
    sd_rv_raw       = 100 * sum(sd_rv_sum) / pmax(sum(sd_rv_n), 1),
    o_chase_raw     = sum(o_res_sum) / pmax(sum(n_o), 1),
    z_swing_raw     = sum(z_res_sum) / pmax(sum(n_z), 1),
    b2b_raw         = sum(b2b_sum) / pmax(sum(n_sw), 1),
    plane_mis_raw   = sum(pm_sum) / pmax(sum(n_he), 1),
    bat_power_raw   = sum(bp_sum) / pmax(sum(bp_n), 1),
    bat_speed_raw   = sum(bs_sum) / pmax(sum(n_he), 1),
    swing_len_raw   = sum(sl_sum) / pmax(sum(n_he), 1),
    fast_swing_raw  = sum(fs_sum) / pmax(sum(n_he), 1),
    ideal_aa_raw    = sum(iaa_sum) / pmax(sum(n_he), 1),
    intercept_y_raw = sum(iy_sum) / pmax(sum(n_he), 1),
    blast_rate_raw  = sum(bl_sum) / pmax(sum(n_he), 1),
    k_rate   = sum(n_k) / pmax(sum(n_pa), 1),
    bb_rate  = sum(n_bb) / pmax(sum(n_pa), 1),
    iso      = sum(tb_extra) / pmax(sum(n_ab), 1),
    woba     = sum(woba_num) / pmax(sum(woba_den), 1),
    xwoba    = sum(xwoba_num) / pmax(sum(woba_den), 1),
    hit_rate = sum(n_hit) / pmax(sum(n_pa), 1),
    .groups = "drop"
  ) |>
  left_join(bs90_season, by = c("game_year", "batter_id"))

eb_shrink <- function(raw, n, k, lg_mean) {
  n_clean <- coalesce(n, 0)
  val <- coalesce(raw, lg_mean)
  (n_clean * val + k * lg_mean) / (n_clean + k)
}

bat_traits <- purrr::map_dfr(c(2024L, 2025L, 2026L), function(yy) {
  km <- k_prior_for_year(yy)
  bat_season_raw |>
    filter(game_year == yy) |>
    mutate(
      lg_sd_rv = weighted.mean(sd_rv_raw, sd_rv_n, na.rm = TRUE),
      lg_och   = weighted.mean(o_chase_raw, n_o, na.rm = TRUE),
      lg_zsw   = weighted.mean(z_swing_raw, n_z, na.rm = TRUE),
      lg_b2b   = weighted.mean(b2b_raw, n_sw, na.rm = TRUE),
      lg_pm    = weighted.mean(plane_mis_raw, n_he, na.rm = TRUE),
      lg_bp    = weighted.mean(bat_power_raw, bp_n, na.rm = TRUE),
      lg_bs    = weighted.mean(bat_speed_raw, n_he, na.rm = TRUE),
      lg_bs90  = weighted.mean(bat_speed_90p, n_he_bs, na.rm = TRUE),
      lg_sl    = weighted.mean(swing_len_raw, n_he, na.rm = TRUE),
      lg_fs    = weighted.mean(fast_swing_raw, n_he, na.rm = TRUE),
      lg_iaa   = weighted.mean(ideal_aa_raw, n_he, na.rm = TRUE),
      lg_iy    = weighted.mean(intercept_y_raw, n_he, na.rm = TRUE),
      lg_bl    = weighted.mean(blast_rate_raw, n_he, na.rm = TRUE),
      sd_rv_eb          = eb_shrink(sd_rv_raw, sd_rv_n, km[["sd_rv_100"]], lg_sd_rv),
      o_chase_resid_eb  = eb_shrink(o_chase_raw, n_o, km[["o_chase_resid"]], lg_och),
      z_swing_resid_eb  = eb_shrink(z_swing_raw, n_z, km[["z_swing_resid"]], lg_zsw),
      b2b_resid_eb      = eb_shrink(b2b_raw, n_sw, km[["b2b_resid"]], lg_b2b),
      plane_mismatch_eb = eb_shrink(plane_mis_raw, n_he, km[["plane_mismatch"]], lg_pm),
      bat_power_he_eb   = eb_shrink(bat_power_raw, bp_n, km[["bat_power_he"]], lg_bp),
      bat_speed_eb      = eb_shrink(bat_speed_raw, n_he, km[["bat_speed"]], lg_bs),
      bat_speed_90p_eb  = eb_shrink(bat_speed_90p, n_he_bs, km[["bat_speed_90p"]], lg_bs90),
      swing_length_eb   = eb_shrink(swing_len_raw, n_he, km[["swing_length"]], lg_sl),
      fast_swing_eb     = eb_shrink(fast_swing_raw, n_he, km[["fast_swing"]], lg_fs),
      ideal_aa_eb       = eb_shrink(ideal_aa_raw, n_he, km[["ideal_aa"]], lg_iaa),
      intercept_y_eb    = eb_shrink(intercept_y_raw, n_he, km[["intercept_y"]], lg_iy),
      blast_rate_eb     = eb_shrink(blast_rate_raw, n_he, km[["blast_rate"]], lg_bl)
    ) |>
    dplyr::select(-starts_with("lg_"))
})

pn_b <- arrow::read_parquet(file.path(lake, "data/gold/pitchnet_v21_batter_leaderboards_2020_2026.parquet")) |>
  transmute(game_year = as.integer(game_year), batter_id = as.numeric(batter_id),
            pn_ewoba = eb_ewoba_bip, pn_hr = eb_p_bip_hr, pn_k = eb_p_k)

hist_bat <- DBI::dbGetQuery(con, "
  WITH pa_agg AS (
    SELECT
      CAST(game_year AS INTEGER) AS game_year,
      CAST(batter AS BIGINT) AS batter_id,
      COUNT(*) FILTER (WHERE events IS NOT NULL AND events <> '') AS pa,
      COUNT(*) FILTER (WHERE events IS NOT NULL AND events <> '' AND events NOT IN ('walk','hit_by_pitch','sac_fly','sac_bunt','catcher_interf','sac_fly_double_play')) AS ab,
      COUNT(*) FILTER (WHERE events IN ('strikeout','strikeout_double_play')) AS k,
      COUNT(*) FILTER (WHERE events = 'walk') AS bb,
      COUNT(*) FILTER (WHERE events IN ('single','double','triple','home_run')) AS hit,
      SUM(CASE WHEN events = 'double' THEN 1 WHEN events = 'triple' THEN 2 WHEN events = 'home_run' THEN 3 ELSE 0 END) AS tb_extra,
      SUM(COALESCE(TRY_CAST(woba_value AS DOUBLE), 0.0) * COALESCE(TRY_CAST(woba_denom AS DOUBLE), 0.0)) AS woba_num,
      SUM(COALESCE(TRY_CAST(woba_denom AS DOUBLE), 0.0)) AS woba_den
    FROM v_statcast
    WHERE game_year BETWEEN 2021 AND 2026 AND game_type = 'R'
    GROUP BY 1, 2
  ),
  bio AS (
    SELECT CAST(c.key_mlbam AS BIGINT) AS batter_id,
           MAX(TRY_CAST(p.birthYear AS INTEGER)) AS birth_year,
           MAX(COALESCE(p.nameFirst || ' ' || p.nameLast, c.name_first || ' ' || c.name_last)) AS player_name
    FROM v_chadwick_register c
    LEFT JOIN v_lahman_people p ON c.key_bbref = p.bbrefID
    WHERE c.key_mlbam IS NOT NULL
    GROUP BY 1
  )
  SELECT a.*, b.birth_year, b.player_name
  FROM pa_agg a LEFT JOIN bio b ON a.batter_id = b.batter_id
") |> as_tibble() |> mutate(batter_id = as.numeric(batter_id))

build_marcel_year <- function(target_y) {
  sub <- hist_bat |> filter(game_year %in% c(target_y - 3L, target_y - 2L, target_y - 1L))
  lg <- sub |> filter(game_year == target_y - 1L) |>
    summarise(
      k = sum(k) / sum(pa), bb = sum(bb) / sum(pa),
      iso = sum(tb_extra) / pmax(sum(ab), 1),
      woba = sum(woba_num) / pmax(sum(woba_den), 1),
      hit = sum(hit) / sum(pa)
    )
  sub |>
    mutate(w = case_when(game_year == target_y - 1L ~ 5, game_year == target_y - 2L ~ 4, TRUE ~ 3)) |>
    group_by(batter_id) |>
    summarise(
      birth_year  = first(na.omit(birth_year)),
      player_name = first(na.omit(player_name)),
      pa_prev = sum(pa[game_year == target_y - 1L]),
      w_pa = sum(w * pa), w_ab = sum(w * ab), w_wd = sum(w * woba_den),
      k_mar    = (sum(w * k) + 150 * lg$k) / (w_pa + 150),
      bb_mar   = (sum(w * bb) + 200 * lg$bb) / (w_pa + 200),
      iso_mar  = (sum(w * tb_extra) + 250 * lg$iso) / (w_ab + 250),
      woba_mar = (sum(w * woba_num) + 300 * lg$woba) / (w_wd + 300),
      hit_mar  = (sum(w * hit) + 250 * lg$hit) / (w_pa + 250),
      .groups = "drop"
    ) |>
    mutate(
      target_year = target_y,
      age = coalesce(target_y - birth_year, 28),
      age_c = age - 28,
      age_over30 = pmax(age - 30, 0)
    ) |>
    inner_join(bat_traits |> filter(game_year == target_y - 1L) |> mutate(batter_id = as.numeric(batter_id)), by = "batter_id") |>
    left_join(pn_b |> filter(game_year == target_y - 1L), by = "batter_id") |>
    inner_join(
      hist_bat |> filter(game_year == target_y) |>
        transmute(
          batter_id, pa_next = pa, ab_next = ab, woba_den_next = woba_den,
          k_next = k / pmax(pa, 1), bb_next = bb / pmax(pa, 1),
          iso_next = tb_extra / pmax(ab, 1),
          woba_next = woba_num / pmax(woba_den, 1),
          hit_next = hit / pmax(pa, 1)
        ),
      by = "batter_id"
    )
}

min_pa_proj <- if (is_smoke) 30L else 150L
df_tr25 <- build_marcel_year(2025L) |> filter(pa_prev >= min_pa_proj, pa_next >= min_pa_proj)
df_te26 <- build_marcel_year(2026L) |> filter(pa_prev >= min_pa_proj, pa_next >= min_pa_proj)

z_cols <- c("age_c", "age_over30", "pn_ewoba", "pn_hr", "pn_k",
            "bat_speed_eb", "swing_length_eb", "blast_rate_eb",
            "sd_rv_eb", "o_chase_resid_eb", "z_swing_resid_eb", "b2b_resid_eb",
            "plane_mismatch_eb", "bat_power_he_eb", "bat_speed_90p_eb",
            "fast_swing_eb", "ideal_aa_eb", "intercept_y_eb")

na_log <- list()
for (cc in z_cols) {
  mu <- mean(df_tr25[[cc]], na.rm = TRUE)
  sdv <- stats::sd(df_tr25[[cc]], na.rm = TRUE)
  stopifnot(is.finite(sdv), sdv > 0)
  n_na_tr <- sum(!is.finite(df_tr25[[cc]]))
  n_na_te <- sum(!is.finite(df_te26[[cc]]))
  if (n_na_tr > 0L || n_na_te > 0L) na_log[[cc]] <- c(tr = n_na_tr, te = n_na_te)
  df_tr25[[paste0(cc, "_z")]] <- coalesce((df_tr25[[cc]] - mu) / sdv, 0.0)
  df_te26[[paste0(cc, "_z")]] <- coalesce((df_te26[[cc]] - mu) / sdv, 0.0)
}
if (length(na_log) > 0L) {
  cat("    Imputed NA counts (tr/te):", paste(names(na_log), vapply(na_log, function(v) sprintf("%d/%d", v["tr"], v["te"]), ""), collapse = ", "), "\n")
}

cols_m0 <- c("age_c_z", "age_over30_z", "pn_ewoba_z", "pn_hr_z", "pn_k_z")
cols_m1 <- c(cols_m0, "bat_speed_eb_z", "swing_length_eb_z", "blast_rate_eb_z")
cols_m2 <- c(cols_m1, "sd_rv_eb_z", "o_chase_resid_eb_z", "z_swing_resid_eb_z", "b2b_resid_eb_z",
             "plane_mismatch_eb_z", "bat_power_he_eb_z", "bat_speed_90p_eb_z",
             "fast_swing_eb_z", "ideal_aa_eb_z", "intercept_y_eb_z")

# Symmetric Ridge helper: penalty.factor = 0 ONLY on Marcel prior, 1 on all covariates
fit_sym_ridge <- function(df_tr, df_te, y_col, mar_col, w_col, cov_cols, seed) {
  X_tr <- as.matrix(df_tr[, c(mar_col, cov_cols), drop = FALSE])
  X_te <- as.matrix(df_te[, c(mar_col, cov_cols), drop = FALSE])
  pf   <- c(0, rep(1, length(cov_cols)))
  set.seed(seed)
  cv <- glmnet::cv.glmnet(X_tr, df_tr[[y_col]], alpha = 0, nfolds = 5L,
                          weights = df_tr[[w_col]], penalty.factor = pf)
  list(cv = cv, pred_te = as.numeric(stats::predict(cv, newx = X_te, s = "lambda.min")))
}

targets <- tibble::tribble(
  ~target, ~y_col,      ~mar_col,   ~w_col,
  "K%",    "k_next",    "k_mar",    "pa_next",
  "BB%",   "bb_next",   "bb_mar",   "pa_next",
  "ISO",   "iso_next",  "iso_mar",  "ab_next",
  "wOBA",  "woba_next", "woba_mar", "woba_den_next",
  "Hit%",  "hit_next",  "hit_mar",  "pa_next"
)

tier2_rows <- list()
pred_2026_k <- NULL

for (i in seq_len(nrow(targets))) {
  tg <- targets$target[i]; yc <- targets$y_col[i]; mc <- targets$mar_col[i]; wc <- targets$w_col[i]

  r0 <- fit_sym_ridge(df_tr25, df_te26, yc, mc, wc, cols_m0, SEED_MAIN + 10L * i + 1L)
  r1 <- fit_sym_ridge(df_tr25, df_te26, yc, mc, wc, cols_m1, SEED_MAIN + 10L * i + 2L)
  r2 <- fit_sym_ridge(df_tr25, df_te26, yc, mc, wc, cols_m2, SEED_MAIN + 10L * i + 3L)

  y_te <- df_te26[[yc]]
  w_te <- df_te26[[wc]]

  res_m1_m0 <- boot_metric_delta((y_te - r0$pred_te)^2, (y_te - r1$pred_te)^2, df_te26$batter_id,
                                 weights = w_te, mode = "rmse", n_boot = N_BOOT, seed = 9710L + 3L * i) |>
    mutate(target = tg, comparison = "M1_Bio_v3_vs_M0_Base")
  res_m2_m1 <- boot_metric_delta((y_te - r1$pred_te)^2, (y_te - r2$pred_te)^2, df_te26$batter_id,
                                 weights = w_te, mode = "rmse", n_boot = N_BOOT, seed = 9711L + 3L * i) |>
    mutate(target = tg, comparison = "M2_PitchNetBat_vs_M1_Bio_v3")
  res_m2_m0 <- boot_metric_delta((y_te - r0$pred_te)^2, (y_te - r2$pred_te)^2, df_te26$batter_id,
                                 weights = w_te, mode = "rmse", n_boot = N_BOOT, seed = 9712L + 3L * i) |>
    mutate(target = tg, comparison = "M2_PitchNetBat_vs_M0_Base")

  tier2_rows[[length(tier2_rows) + 1L]] <- bind_rows(res_m1_m0, res_m2_m1, res_m2_m0)

  if (tg == "K%") {
    sub25 <- hist_bat |> filter(game_year %in% c(2023L, 2024L, 2025L))
    lg25 <- sub25 |> filter(game_year == 2025L) |> summarise(k = sum(k) / sum(pa))
    seed26 <- sub25 |>
      mutate(w = case_when(game_year == 2025L ~ 5, game_year == 2024L ~ 4, TRUE ~ 3)) |>
      group_by(batter_id) |>
      summarise(
        birth_year = first(na.omit(birth_year)),
        w_pa = sum(w * pa),
        k_mar = (sum(w * k) + 150 * lg25$k) / (w_pa + 150),
        .groups = "drop"
      ) |>
      mutate(age = coalesce(2026L - birth_year, 28), age_c = age - 28, age_over30 = pmax(age - 30, 0)) |>
      left_join(bat_traits |> filter(game_year == 2025L) |> mutate(batter_id = as.numeric(batter_id)), by = "batter_id") |>
      left_join(pn_b |> filter(game_year == 2025L), by = "batter_id")
    for (cc in z_cols) {
      mu <- mean(df_tr25[[cc]], na.rm = TRUE)
      sdv <- stats::sd(df_tr25[[cc]], na.rm = TRUE)
      seed26[[paste0(cc, "_z")]] <- coalesce((seed26[[cc]] - mu) / sdv, 0.0)
    }
    X_all <- as.matrix(seed26[, c("k_mar", cols_m2), drop = FALSE])
    seed26$k_proj_pb <- pmin(pmax(as.numeric(stats::predict(r2$cv, newx = X_all, s = "lambda.min")), 0.05), 0.55)
    pred_2026_k <- seed26 |> dplyr::select(batter_id, k_mar, k_proj_pb)
  }
}

tier2_oos_tbl <- bind_rows(tier2_rows) |>
  dplyr::select(target, comparison, n_obs, n_clusters, metric_base, metric_cand, delta_bps, ci_lo_bps, ci_hi_bps, p_improve)

cat("    Gate 3 Locked 2025->2026 Tier-2 Projection Lift (Weighted Symmetric Ridge):\n")
print(tier2_oos_tbl |> dplyr::select(target, comparison, metric_base, metric_cand, delta_bps, ci_lo_bps, ci_hi_bps, p_improve), n = 15)

# ------------------------------------------------------------------------------
# [5/6] Gate 4 — Strictly Pre-Game 9-Man Starting Lineup K-Resistance (All 2026 Starts)
# ------------------------------------------------------------------------------
cat("[5/6] Evaluating Gate 4 (Pre-Game 9-Man Starting Lineup -> All 2026 Starts & NegBin K-Strikes)...\n")

# Strictly pre-game starting 9 batters per (game_pk, inning_topbot): first 9 distinct batters in batting order
lineup_9 <- DBI::dbGetQuery(con, sprintf("
  WITH batter_first_ab AS (
    SELECT
      CAST(game_pk AS BIGINT) AS game_pk,
      inning_topbot,
      CAST(batter AS BIGINT) AS batter_id,
      MIN(CAST(at_bat_number AS INTEGER)) AS first_ab
    FROM v_statcast
    WHERE game_year = 2026 AND game_type = 'R' %s
    GROUP BY 1, 2, 3
  ),
  ranked AS (
    SELECT *, ROW_NUMBER() OVER (PARTITION BY game_pk, inning_topbot ORDER BY first_ab ASC) AS slot
    FROM batter_first_ab
  )
  SELECT game_pk, inning_topbot, batter_id, slot
  FROM ranked
  WHERE slot <= 9
", gsub("s\\.", "", smoke_clause))) |> as_tibble() |> mutate(batter_id = as.numeric(batter_id))

# All 2026 starting pitcher appearances (NO post-outcome bf >= 9 censoring!)
starts_all <- DBI::dbGetQuery(con, sprintf("
  WITH sp AS (
    SELECT CAST(game_pk AS BIGINT) AS game_pk, inning_topbot,
           FIRST(CAST(pitcher AS BIGINT) ORDER BY at_bat_number, pitch_number) AS sp_id,
           MIN(CAST(game_date AS DATE)) AS game_date
    FROM v_statcast
    WHERE game_year = 2026 AND game_type = 'R' AND inning = 1 %s
    GROUP BY game_pk, inning_topbot
  )
  SELECT
    sp.game_pk, sp.inning_topbot, sp.sp_id, sp.game_date,
    COUNT(*) FILTER (WHERE s.events IS NOT NULL AND s.events <> '') AS bf,
    COUNT(*) FILTER (WHERE s.events IN ('strikeout','strikeout_double_play')) AS actual_k
  FROM v_statcast s
  INNER JOIN sp ON CAST(s.game_pk AS BIGINT) = sp.game_pk
               AND s.inning_topbot = sp.inning_topbot
               AND CAST(s.pitcher AS BIGINT) = sp.sp_id
  WHERE s.game_year = 2026 AND s.game_type = 'R'
  GROUP BY 1, 2, 3, 4
", gsub("s\\.", "", smoke_clause))) |> as_tibble()

# Strictly causal d < game_date starter prior K% from ALL 2025 + prior 2026 dates (starts + relief)
sp_daily <- DBI::dbGetQuery(con, "
  SELECT CAST(pitcher AS BIGINT) AS sp_id,
         CAST(game_year AS INTEGER) AS game_year,
         CAST(game_date AS DATE) AS game_date,
         COUNT(*) FILTER (WHERE events IS NOT NULL AND events <> '') AS bf_d,
         COUNT(*) FILTER (WHERE events IN ('strikeout','strikeout_double_play')) AS k_d
  FROM v_statcast
  WHERE game_year IN (2025, 2026) AND game_type = 'R'
  GROUP BY 1, 2, 3
") |> as_tibble()

sp_2025 <- sp_daily |> filter(game_year == 2025L) |>
  group_by(sp_id) |> summarise(bf25 = sum(bf_d), k25 = sum(k_d), .groups = "drop")
lg_k_25 <- sum(sp_2025$k25) / sum(sp_2025$bf25)

sp_prior_2026 <- sp_daily |>
  filter(game_year == 2026L) |>
  left_join(sp_2025, by = "sp_id") |>
  arrange(sp_id, game_date) |>
  group_by(sp_id) |>
  mutate(
    cum_bf = coalesce(bf25, 0) + cumsum(bf_d) - bf_d,
    cum_k  = coalesce(k25, 0)  + cumsum(k_d)  - k_d,
    sp_k_prior = (cum_k + 120 * lg_k_25) / (cum_bf + 120)
  ) |>
  ungroup() |>
  dplyr::select(sp_id, game_date, sp_k_prior)

opp_lineup_agg <- lineup_9 |>
  left_join(pred_2026_k, by = "batter_id") |>
  mutate(
    k_mar     = coalesce(k_mar, lg_k_25),
    k_proj_pb = coalesce(k_proj_pb, lg_k_25)
  ) |>
  group_by(game_pk, inning_topbot) |>
  summarise(
    n_lineup  = n(),
    opp_k_mar = mean(k_mar),
    opp_k_pb  = mean(k_proj_pb),
    .groups = "drop"
  )

start_lvl <- starts_all |>
  filter(bf >= 1L) |>
  inner_join(opp_lineup_agg, by = c("game_pk", "inning_topbot")) |>
  left_join(sp_prior_2026, by = c("sp_id", "game_date")) |>
  mutate(
    sp_k_prior    = coalesce(sp_k_prior, lg_k_25),
    actual_k_rate = actual_k / bf
  )

st_h1 <- start_lvl |> filter(game_date < as.Date("2026-07-01"))
st_h2 <- start_lvl |> filter(game_date >= as.Date("2026-07-01"))

m_sp_base <- stats::lm(actual_k_rate ~ sp_k_prior, data = st_h1, weights = bf)
m_sp_l0   <- stats::lm(actual_k_rate ~ sp_k_prior + opp_k_mar, data = st_h1, weights = bf)
m_sp_l1   <- stats::lm(actual_k_rate ~ sp_k_prior + opp_k_pb,  data = st_h1, weights = bf)

p_sp_base <- as.numeric(stats::predict(m_sp_base, newdata = st_h2))
p_sp_l0   <- as.numeric(stats::predict(m_sp_l0,   newdata = st_h2))
p_sp_l1   <- as.numeric(stats::predict(m_sp_l1,   newdata = st_h2))

g4_l0_vs_base <- boot_metric_delta((st_h2$actual_k_rate - p_sp_base)^2, (st_h2$actual_k_rate - p_sp_l0)^2,
                                   st_h2$game_pk, weights = st_h2$bf, mode = "rmse", n_boot = N_BOOT, seed = 9750L) |>
  mutate(bridge = "Starter_KRate_H2_AllStarts", comparison = "L0_Marcel_OppK_vs_SP_Only")
g4_l1_vs_base <- boot_metric_delta((st_h2$actual_k_rate - p_sp_base)^2, (st_h2$actual_k_rate - p_sp_l1)^2,
                                   st_h2$game_pk, weights = st_h2$bf, mode = "rmse", n_boot = N_BOOT, seed = 9751L) |>
  mutate(bridge = "Starter_KRate_H2_AllStarts", comparison = "L1_PitchNetBat_OppK_vs_SP_Only")
g4_l1_vs_l0   <- boot_metric_delta((st_h2$actual_k_rate - p_sp_l0)^2,   (st_h2$actual_k_rate - p_sp_l1)^2,
                                   st_h2$game_pk, weights = st_h2$bf, mode = "rmse", n_boot = N_BOOT, seed = 9752L) |>
  mutate(bridge = "Starter_KRate_H2_AllStarts", comparison = "L1_PitchNetBat_vs_L0_Marcel")

# NegBin starter K count log-loss on ALL H2 starts (ADR-012 / ADR-027 overdispersion)
nb_l0 <- MASS::glm.nb(actual_k ~ sp_k_prior + opp_k_mar, data = st_h1)
nb_l1 <- MASS::glm.nb(actual_k ~ sp_k_prior + opp_k_pb,  data = st_h1)
mu_nb_l0 <- pmax(as.numeric(stats::predict(nb_l0, newdata = st_h2, type = "response")), 0.5)
mu_nb_l1 <- pmax(as.numeric(stats::predict(nb_l1, newdata = st_h2, type = "response")), 0.5)

k_lines <- 4:7
ll_l0_vec <- numeric(0); ll_l1_vec <- numeric(0); cl_k_vec <- integer(0)
for (kl in k_lines) {
  y_ov <- as.integer(st_h2$actual_k >= kl)
  p0_ov <- pmin(pmax(1 - stats::pnbinom(kl - 1L, size = nb_l0$theta, mu = mu_nb_l0), 1e-6), 1 - 1e-6)
  p1_ov <- pmin(pmax(1 - stats::pnbinom(kl - 1L, size = nb_l1$theta, mu = mu_nb_l1), 1e-6), 1 - 1e-6)
  ll_l0_vec <- c(ll_l0_vec, -(y_ov * log(p0_ov) + (1 - y_ov) * log(1 - p0_ov)))
  ll_l1_vec <- c(ll_l1_vec, -(y_ov * log(p1_ov) + (1 - y_ov) * log(1 - p1_ov)))
  cl_k_vec  <- c(cl_k_vec, st_h2$game_pk)
}
g4_kprop_ll <- boot_metric_delta(ll_l0_vec, ll_l1_vec, cl_k_vec, mode = "mean", n_boot = N_BOOT, seed = 9753L) |>
  mutate(bridge = "PreGame_NegBin_K_Strikes_4_to_7_H2", comparison = "L1_PitchNetBat_vs_L0_Marcel")

tier5_bridge_tbl <- bind_rows(g4_l0_vs_base, g4_l1_vs_base, g4_l1_vs_l0, g4_kprop_ll) |>
  dplyr::select(bridge, comparison, everything())

cat(sprintf("    Gate 4 2026 Pre-Game 9-Man Lineup Results (H2 n=%d starts | NB theta=%.2f):\n",
            nrow(st_h2), nb_l1$theta))
print(tier5_bridge_tbl |> dplyr::select(bridge, comparison, metric_base, metric_cand, delta_bps, ci_lo_bps, ci_hi_bps, p_improve))

# Decile curve for Gate 4 right-hand panel of Figure 3
lineup_k_curve <- st_h2 |>
  mutate(pred_l1 = p_sp_l1, opp_decile = ntile(opp_k_pb, 8L)) |>
  group_by(opp_decile) |>
  summarise(
    n_starts = n(),
    mean_opp_k_pb = mean(opp_k_pb) * 100,
    actual_sp_k_rate = weighted.mean(actual_k_rate, bf) * 100,
    pred_sp_k_rate = weighted.mean(pred_l1, bf) * 100,
    .groups = "drop"
  )

# ------------------------------------------------------------------------------
# [6/6] Persist Gold ZSTD Parquets, Summary JSON & 3 Dark Cyber 4-Asset Figures
# ------------------------------------------------------------------------------
cat("[6/6] Writing Gold ZSTD Parquets & 3 Dark Cyber 4-Asset Figures...\n")

arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(pitch_eval_tbl),
                     file.path(out_proc, "exp097_pitch_level_eval.parquet"), compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(rel_all),
                     file.path(out_proc, "exp097_reliability_stabilization.parquet"), compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(bat_traits),
                     file.path(out_proc, "exp097_batter_traits_2024_2026.parquet"), compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(tier2_oos_tbl),
                     file.path(out_proc, "exp097_tier2_projection_oos.parquet"), compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(tier5_bridge_tbl),
                     file.path(out_proc, "exp097_tier5_lineup_k_bridge.parquet"), compression = "zstd")

# --- Figure 1: Split-Half Reliability (r_SB) & Harmonic N50 (2026) ---
f1_df <- rel_2026 |>
  mutate(metric_lbl = factor(metric, levels = metric[order(r_sb)]))

gg1 <- ggplot(f1_df, aes(x = r_sb, y = metric_lbl, color = family)) +
  geom_segment(aes(x = 0, xend = r_sb, y = metric_lbl, yend = metric_lbl), linewidth = 1.1, alpha = 0.75) +
  geom_point(size = 3.5) +
  geom_text(aes(label = sprintf("r=%.2f | N50=%.0f %s", r_sb, n50, unit)),
            hjust = -0.1, size = 2.8, color = "#e2e8f0") +
  scale_color_manual(values = c("Hawk-Eye" = "#38bdf8", "PitchNet-Bat" = "#10b981", "Traditional" = "#f59e0b")) +
  scale_x_continuous(limits = c(min(0, min(f1_df$r_sb, na.rm = TRUE) - 0.05), 1.35), breaks = seq(0, 1, 0.2)) +
  labs(
    title = "EXP-097: PitchNet-Bat & Hawk-Eye Split-Half Reliability (2026)",
    subtitle = "Odd/Even-game Spearman-Brown reliability (r_SB) & harmonic stabilization N50 vs. traditional outcomes",
    x = "Full-Season Spearman-Brown Reliability (r_SB)", y = NULL, color = "Trait Family",
    caption = "mlbr EXP-097 | 2026 Regular Season (PA >= 250) | Dark Cyber Standard"
  ) +
  theme_dark_cyber()

pl1 <- plotly::plot_ly(
  data = f1_df |> arrange(r_sb),
  x = ~r_sb, y = ~metric_lbl, color = ~family,
  colors = c("Hawk-Eye" = "#38bdf8", "PitchNet-Bat" = "#10b981", "Traditional" = "#f59e0b"),
  type = "bar", orientation = "h",
  hovertemplate = "<b>%{y}</b><br>r_SB: %{x:.3f}<br>Harmonic N50: %{customdata}<extra></extra>",
  customdata = ~sprintf("%.0f %s", n50, unit)
) |>
  plotly::layout(
    title = list(text = "EXP-097: PitchNet-Bat Split-Half Reliability (2026)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    font = list(color = "#e2e8f0"),
    xaxis = list(title = "Spearman-Brown Reliability (r_SB)", range = c(0, 1.05), gridcolor = "#1e293b"),
    yaxis = list(title = "", gridcolor = "#1e293b"),
    legend = list(orientation = "h", y = -0.15)
  )
save_4assets("fig_97_reliability_stabilization", gg1, pl1, f1_df)

# --- Figure 2: Locked 2025->2026 Tier-2 Weighted Symmetric Ridge Lift ---
f2_df <- tier2_oos_tbl |>
  filter(comparison %in% c("M2_PitchNetBat_vs_M1_Bio_v3", "M2_PitchNetBat_vs_M0_Base")) |>
  mutate(
    comp_lbl = if_else(comparison == "M2_PitchNetBat_vs_M1_Bio_v3", "vs. PECOTA-Bio v3 (M1 Ridge)", "vs. PECOTA Base (M0 Ridge)"),
    target = factor(target, levels = c("K%", "BB%", "ISO", "wOBA", "Hit%"))
  )

gg2 <- ggplot(f2_df, aes(x = target, y = delta_bps, fill = comp_lbl)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed", linewidth = 0.7) +
  geom_col(position = position_dodge(width = 0.65), width = 0.55, alpha = 0.88) +
  geom_errorbar(aes(ymin = ci_lo_bps, ymax = ci_hi_bps),
                position = position_dodge(width = 0.65), width = 0.2, color = "#f8fafc", linewidth = 0.7) +
  scale_fill_manual(values = c("vs. PECOTA-Bio v3 (M1 Ridge)" = "#10b981", "vs. PECOTA Base (M0 Ridge)" = "#38bdf8")) +
  labs(
    title = "EXP-097: Locked 2025->2026 Tier-2 Out-of-Sample RMSE Lift (Symmetric Ridge)",
    subtitle = "Denominator-weighted RMSE (negative bps = improvement) | Player-clustered 95% CI (N_BOOT = 4,000)",
    x = "Next-Season Batter Projection Target (Locked 2026)", y = "Delta RMSE (bps)", fill = "Comparison",
    caption = "mlbr EXP-097 | Strict 2024->2025 Train -> 2025->2026 Locked Holdout | Dark Cyber Standard"
  ) +
  theme_dark_cyber()

pl2 <- plotly::plot_ly(
  data = f2_df, x = ~target, y = ~delta_bps, color = ~comp_lbl,
  colors = c("vs. PECOTA-Bio v3 (M1 Ridge)" = "#10b981", "vs. PECOTA Base (M0 Ridge)" = "#38bdf8"),
  type = "bar",
  error_y = list(type = "data", symmetric = FALSE,
                 array = ~(ci_hi_bps - delta_bps), arrayminus = ~(delta_bps - ci_lo_bps),
                 color = "#f8fafc"),
  hovertemplate = "<b>%{x}</b> (%{fullData.name})<br>Delta RMSE: %{y:.1f} bps<br>95% CI: [%{customdata}]<extra></extra>",
  customdata = ~sprintf("%.1f, %.1f bps", ci_lo_bps, ci_hi_bps)
) |>
  plotly::layout(
    barmode = "group",
    title = list(text = "EXP-097: Locked 2025->2026 Tier-2 RMSE Lift (Symmetric Ridge)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    font = list(color = "#e2e8f0"),
    xaxis = list(title = "Target", gridcolor = "#1e293b"),
    yaxis = list(title = "Delta RMSE (bps, <0 improves)", gridcolor = "#1e293b", zerolinecolor = "#f43f5e"),
    legend = list(orientation = "h", y = -0.15)
  )
save_4assets("fig_97_tier2_oos_lift", gg2, pl2, f2_df)

# --- Figure 3: 2-Panel Physics & Tier-5 Bridge (Plane Mismatch + Pre-Game Lineup K) ---
f3_comb <- bind_rows(
  plane_curve_df |>
    transmute(panel = "A. Bat-Pitch Vertical Plane Mismatch (Gate 1A)",
              x = plane_bin, y_act = whiff_rate * 100, y_ref = pn21_whiff_exp * 100,
              lbl_act = "Actual Whiff %", lbl_ref = "PitchNet v2.1 Expected Whiff %"),
  lineup_k_curve |>
    transmute(panel = "B. Pre-Game 9-Man Opposing Lineup K% (Gate 4)",
              x = mean_opp_k_pb, y_act = actual_sp_k_rate, y_ref = pred_sp_k_rate,
              lbl_act = "Actual Starter K%", lbl_ref = "Model Predicted Starter K%")
)

gg3 <- ggplot(f3_comb, aes(x = x)) +
  geom_line(aes(y = y_act, color = "Realized"), linewidth = 1.2) +
  geom_point(aes(y = y_act, color = "Realized"), size = 2.6) +
  geom_line(aes(y = y_ref, color = "Expected / Model"), linewidth = 1.0, linetype = "dashed") +
  facet_wrap(~panel, scales = "free") +
  scale_color_manual(values = c("Realized" = "#f43f5e", "Expected / Model" = "#38bdf8")) +
  labs(
    title = "EXP-097: Bat-Pitch Plane Alignment (Tier 1) & Pre-Game Opposing Lineup K% (Tier 5)",
    subtitle = "Left: |Attack Angle + VAA| (deg) vs. Whiff % | Right: Pre-Game PitchNet-Bat Lineup K% vs. Starter K% (2026 H2)",
    x = "Left: Plane Mismatch (deg)  |  Right: Pre-Game Opposing Lineup Projected K% (%)",
    y = "Rate (%)", color = "Series",
    caption = "mlbr EXP-097 | Locked 2026 Regular Season | Dark Cyber Standard"
  ) +
  theme_dark_cyber()

p3_a <- plotly::plot_ly(data = plane_curve_df, x = ~plane_bin) |>
  plotly::add_trace(y = ~(whiff_rate * 100), name = "Actual Whiff %", type = "scatter", mode = "lines+markers",
                    line = list(color = "#f43f5e", width = 3), marker = list(color = "#f43f5e", size = 7)) |>
  plotly::add_trace(y = ~(pn21_whiff_exp * 100), name = "PitchNet v2.1 Exp Whiff %", type = "scatter", mode = "lines",
                    line = list(color = "#38bdf8", width = 2.5, dash = "dash")) |>
  plotly::layout(xaxis = list(title = "|Attack Angle + VAA| (deg)", gridcolor = "#1e293b"),
                 yaxis = list(title = "Whiff Rate (%)", gridcolor = "#1e293b"))

p3_b <- plotly::plot_ly(data = lineup_k_curve, x = ~mean_opp_k_pb) |>
  plotly::add_trace(y = ~actual_sp_k_rate, name = "Actual Starter K%", type = "scatter", mode = "lines+markers",
                    line = list(color = "#10b981", width = 3), marker = list(color = "#10b981", size = 7)) |>
  plotly::add_trace(y = ~pred_sp_k_rate, name = "L1 Predicted Starter K%", type = "scatter", mode = "lines",
                    line = list(color = "#f59e0b", width = 2.5, dash = "dash")) |>
  plotly::layout(xaxis = list(title = "Pre-Game Opposing Lineup K% (%)", gridcolor = "#1e293b"),
                 yaxis = list(title = "Starter K% (%)", gridcolor = "#1e293b"))

pl3 <- plotly::subplot(p3_a, p3_b, nrows = 1, margin = 0.07, titleX = TRUE, titleY = TRUE) |>
  plotly::layout(
    title = list(text = "EXP-097: Bat-Pitch Plane Mismatch (Tier 1) & Opposing Lineup K% (Tier 5)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    font = list(color = "#e2e8f0"),
    annotations = list(
      list(x = 0.22, y = 1.05, text = "<b>A. Bat-Pitch Plane Mismatch (2026)</b>", showarrow = FALSE, xref = "paper", yref = "paper", font = list(color = "#38bdf8", size = 13)),
      list(x = 0.78, y = 1.05, text = "<b>B. Pre-Game 9-Man Lineup K% (2026 H2)</b>", showarrow = FALSE, xref = "paper", yref = "paper", font = list(color = "#10b981", size = 13))
    ),
    legend = list(orientation = "h", y = -0.18)
  )
save_4assets("fig_97_bat_plane_and_lineup_k", gg3, pl3, f3_comb, w = 12, h = 6)

# Summary JSON
elapsed <- round(proc.time()[["elapsed"]] - t0, 2)
summary_obj <- list(
  experiment_id = "EXP-097",
  mode = if (is_smoke) "smoke" else "full",
  n_boot = N_BOOT,
  elapsed_sec = elapsed,
  n_pitches_2023_2026 = nrow(pitch_df),
  n_he_swings_2023_2026 = sum(!is.na(pitch_df$bat_speed) & pitch_df$is_swing == 1L),
  n_bip_2026_complete = nrow(bip_te),
  nb_theta_h1 = nb_l1$theta,
  gate1_pitch_level = pitch_eval_tbl,
  gate2_reliability_2026 = rel_2026,
  gate3_tier2_oos = tier2_oos_tbl,
  gate4_tier5_bridge = tier5_bridge_tbl
)
jsonlite::write_json(summary_obj, file.path(out_mod, "exp097_summary.json"),
                     auto_unbox = TRUE, pretty = TRUE, digits = 6)

cat(sprintf("=== EXP-097 COMPLETE in %.1fs ===\n", elapsed))
