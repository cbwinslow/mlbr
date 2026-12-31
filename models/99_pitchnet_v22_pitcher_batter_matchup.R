#!/usr/bin/env Rscript
# ==============================================================================
# EXP-099: PitchNet v2.2 — Joint Pitcher x Batter Matchup Model &
#          Live 2026 H2 KXMLBKS Bridge (ADR-090 20s Delay & Strict t=0 Sizing)
#
# Spec: specs/99_pitchnet_v22_pitcher_batter_matchup.md
# Linear: CLO-361 (Project P-CLO-6)
# Usage:
#   Rscript models/99_pitchnet_v22_pitcher_batter_matchup.R --smoke
#   Rscript models/99_pitchnet_v22_pitcher_batter_matchup.R --full
# ==============================================================================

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

source("R/live_kprop_paper_trader.R")
source("R/live_kprop_research.R")

t0 <- proc.time()[["elapsed"]]
args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args

repo <- normalizePath(".", mustWork = TRUE)
lake <- mlbr::default_lake()

out_proc <- if (is_smoke) file.path(tempdir(), "exp099_smoke") else file.path(lake, "data", "processed")
out_mod  <- if (is_smoke) out_proc else file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

N_BOOT    <- if (is_smoke) 400L else 4000L
SEED_MAIN <- 2026099L
set.seed(SEED_MAIN)

cat(sprintf("=== EXP-099 PitchNet v2.2 Pitcher x Batter Matchup [%s | N_BOOT=%d] ===\n",
            if (is_smoke) "SMOKE" else "FULL", N_BOOT))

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
  arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(data_df), p_par, compression = "zstd")
  htmlwidgets::saveWidget(pl_obj, p_htm, selfcontained = TRUE, background = "#090d16")
  unlink(file.path(out_mod, paste0(stem, "_files")), recursive = TRUE, force = TRUE)
}

# ------------------------------------------------------------------------------
# [1/4] Load 2025-2026 Pitches + Strictly Prior-Season (y - 1) PitchNet-Bat Traits
# ------------------------------------------------------------------------------
cat("[1/4] Loading 2025-2026 Statcast + PitchNet v2.1 + Prior-Season PitchNet-Bat Traits...\n")
con <- mlbr::lake_duckdb()
on.exit(try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE), add = TRUE)

smoke_clause <- if (is_smoke) "AND (CAST(s.game_pk AS BIGINT) % 5 = 0)" else ""

pitch_df <- DBI::dbGetQuery(con, sprintf("
  SELECT
    CAST(s.game_year AS INTEGER)     AS game_year,
    CAST(s.game_date AS DATE)        AS game_date,
    CAST(s.game_pk AS BIGINT)        AS game_pk,
    CAST(s.inning AS INTEGER)        AS inning,
    LOWER(CAST(s.inning_topbot AS VARCHAR)) AS half_raw,
    CAST(s.at_bat_number AS INTEGER) AS at_bat_number,
    CAST(s.pitch_number AS INTEGER)  AS pitch_number,
    CAST(s.batter AS BIGINT)         AS batter_id,
    CAST(s.pitcher AS BIGINT)        AS pitcher_id,
    CAST(s.balls AS INTEGER)         AS balls,
    CAST(s.strikes AS INTEGER)       AS strikes,
    CASE WHEN s.stand = s.p_throws THEN 1 ELSE 0 END AS same_hand,
    CAST(s.type AS VARCHAR)          AS pitch_res_type,
    CAST(s.description AS VARCHAR)   AS description,
    CAST(s.events AS VARCHAR)        AS events,
    TRY_CAST(s.woba_value AS DOUBLE) AS woba_value,
    TRY_CAST(s.woba_denom AS DOUBLE) AS woba_denom,
    CAST(f.vaa AS DOUBLE)            AS vaa,
    CAST(f.is_swing AS INTEGER)      AS is_swing,
    CAST(f.is_whiff AS INTEGER)      AS is_whiff,
    CAST(f.is_in_zone AS INTEGER)    AS is_in_zone,
    CAST(p.pn21_p_swing AS DOUBLE)   AS pn21_p_swing,
    CAST(p.pn21_p_whiff AS DOUBLE)   AS pn21_p_whiff,
    CAST(p.pn21_p_cs AS DOUBLE)      AS pn21_p_cs,
    CAST(p.pn21_p_k AS DOUBLE)       AS pn21_p_k,
    CAST(p.pn21_ewoba_bip AS DOUBLE) AS pn21_ewoba_bip
  FROM v_statcast s
  INNER JOIN v_statcast_features f
    ON s.game_pk = f.game_pk AND s.at_bat_number = f.at_bat_number AND s.pitch_number = f.pitch_number
  INNER JOIN v_statcast_pitchnet_v21 p
    ON s.game_pk = p.game_pk AND s.at_bat_number = p.at_bat_number AND s.pitch_number = p.pitch_number
  WHERE s.game_year IN (2025, 2026)
    AND s.game_type = 'R'
    %s
", smoke_clause)) |>
  as_tibble() |>
  mutate(
    prior_year        = game_year - 1L,
    half_inning       = if_else(half_raw == "top", "top", "bottom"),
    is_cs             = as.integer(description == "called_strike"),
    is_k_pitch        = as.integer(events %in% c("strikeout", "strikeout_double_play")),
    # B2 FIX: Strict true BIP only (type == 'X' & woba_denom > 0; excludes K/BB/HBP!)
    is_bip            = as.integer(pitch_res_type == "X" & !is.na(woba_denom) & woba_denom > 0),
    # B1 FIX: pn21_p_whiff and pn21_p_cs are ALREADY conditional probabilities in v_statcast_pitchnet_v21!
    p_sw_clip         = pmin(pmax(pn21_p_swing, 0.005), 0.995),
    logit_sw_pn21     = qlogis(p_sw_clip),
    p_wh_cond_pn21    = pmin(pmax(pn21_p_whiff, 0.005), 0.995),
    logit_wh_pn21     = qlogis(p_wh_cond_pn21),
    p_cs_cond_pn21    = pmin(pmax(pn21_p_cs, 0.005), 0.995),
    logit_cs_pn21     = qlogis(p_cs_cond_pn21),
    p_k_clip          = pmin(pmax(pn21_p_k, 0.005), 0.995),
    logit_k_pn21      = qlogis(p_k_clip)
  )

bt_prior <- arrow::read_parquet(file.path(lake, "data/processed/exp097_batter_traits_2024_2026.parquet")) |>
  as_tibble() |>
  filter(game_year %in% c(2024L, 2025L)) |>
  transmute(
    prior_year = as.integer(game_year),
    batter_id  = as.numeric(batter_id),
    has_prior_bt = 1L,
    k_rate_prev       = k_rate,
    bb_rate_prev      = bb_rate,
    sd_rv_eb          = sd_rv_eb,
    o_chase_resid_eb  = o_chase_resid_eb,
    z_swing_resid_eb  = z_swing_resid_eb,
    b2b_resid_eb      = b2b_resid_eb,
    plane_mismatch_eb = plane_mismatch_eb,
    bat_power_he_eb   = bat_power_he_eb,
    bat_speed_90p_eb  = bat_speed_90p_eb,
    swing_length_eb   = swing_length_eb,
    fast_swing_eb     = fast_swing_eb,
    ideal_aa_eb       = ideal_aa_eb,
    intercept_y_eb    = intercept_y_eb,
    blast_rate_eb     = blast_rate_eb
  )

lg_means <- bt_prior |>
  group_by(prior_year) |>
  summarise(across(k_rate_prev:blast_rate_eb, ~mean(.x, na.rm = TRUE)), .groups = "drop")

pitch_df <- pitch_df |>
  mutate(batter_id = as.numeric(batter_id)) |>
  left_join(bt_prior, by = c("prior_year", "batter_id")) |>
  left_join(lg_means, by = "prior_year", suffix = c("", "_lg")) |>
  mutate(
    has_prior_bt      = coalesce(has_prior_bt, 0L),
    k_rate_prev       = coalesce(k_rate_prev, k_rate_prev_lg),
    bb_rate_prev      = coalesce(bb_rate_prev, bb_rate_prev_lg),
    sd_rv_eb          = coalesce(sd_rv_eb, sd_rv_eb_lg),
    o_chase_resid_eb  = coalesce(o_chase_resid_eb, o_chase_resid_eb_lg),
    z_swing_resid_eb  = coalesce(z_swing_resid_eb, z_swing_resid_eb_lg),
    b2b_resid_eb      = coalesce(b2b_resid_eb, b2b_resid_eb_lg),
    plane_mismatch_eb = coalesce(plane_mismatch_eb, plane_mismatch_eb_lg),
    bat_power_he_eb   = coalesce(bat_power_he_eb, bat_power_he_eb_lg),
    bat_speed_90p_eb  = coalesce(bat_speed_90p_eb, bat_speed_90p_eb_lg),
    swing_length_eb   = coalesce(swing_length_eb, swing_length_eb_lg),
    fast_swing_eb     = coalesce(fast_swing_eb, fast_swing_eb_lg),
    ideal_aa_eb       = coalesce(ideal_aa_eb, ideal_aa_eb_lg),
    intercept_y_eb    = coalesce(intercept_y_eb, intercept_y_eb_lg),
    blast_rate_eb     = coalesce(blast_rate_eb, blast_rate_eb_lg)
  ) |>
  dplyr::select(-ends_with("_lg")) |>
  filter(is.finite(vaa))

tr_mask <- pitch_df$game_year == 2025L
bat_cols <- c("k_rate_prev", "bb_rate_prev", "sd_rv_eb", "o_chase_resid_eb", "z_swing_resid_eb",
              "b2b_resid_eb", "plane_mismatch_eb", "bat_power_he_eb", "bat_speed_90p_eb",
              "swing_length_eb", "fast_swing_eb", "ideal_aa_eb", "intercept_y_eb", "blast_rate_eb")
for (cc in bat_cols) {
  mu  <- mean(pitch_df[[cc]][tr_mask], na.rm = TRUE)
  sdv <- stats::sd(pitch_df[[cc]][tr_mask], na.rm = TRUE)
  stopifnot(is.finite(sdv), sdv > 0)
  pitch_df[[paste0(cc, "_z")]] <- (pitch_df[[cc]] - mu) / sdv
}

cat(sprintf("    Loaded %s pitches (2025 train: %s | 2026 locked test: %s | prior-BT match: %.1f%%).\n",
            format(nrow(pitch_df), big.mark = ","),
            format(sum(tr_mask), big.mark = ","),
            format(sum(!tr_mask), big.mark = ","),
            100 * mean(pitch_df$has_prior_bt == 1L)))

# ------------------------------------------------------------------------------
# [2/4] Gate 1 — Locked 2026 Multi-Task Pitch Lift (Strict Hierarchical Marginality)
# ------------------------------------------------------------------------------
cat("[2/4] Fitting 5 Multi-Task PitchNet v2.2 Models (2025 Train -> Locked 2026 Test)...\n")

bat_main_rhs <- paste(c("has_prior_bt", paste0(bat_cols, "_z")), collapse = " + ")
# M1 FIX: Common interactions use ONLY main effects present in M0 & M1 on every task
common_int_rhs <- paste(c(
  "is_in_zone:o_chase_resid_eb_z",
  "is_in_zone:z_swing_resid_eb_z",
  "vaa:ideal_aa_eb_z",
  "vaa:plane_mismatch_eb_z",
  "same_hand:o_chase_resid_eb_z",
  "same_hand:b2b_resid_eb_z"
), collapse = " + ")

eval_binary_task <- function(tr_df, te_df, y_col, base_logit_col, task_int_term, task_name, seed_base) {
  stk_term <- if (dplyr::n_distinct(tr_df$strikes) >= 2L) " + factor(strikes)" else ""
  task_int <- paste(common_int_rhs, task_int_term, sep = " + ")
  f0 <- stats::as.formula(sprintf("%s ~ %s + factor(balls)%s + is_in_zone + vaa + same_hand", y_col, base_logit_col, stk_term))
  f1 <- stats::as.formula(sprintf("%s ~ %s + factor(balls)%s + is_in_zone + vaa + same_hand + %s", y_col, base_logit_col, stk_term, bat_main_rhs))
  f2 <- stats::as.formula(sprintf("%s ~ %s + factor(balls)%s + is_in_zone + vaa + same_hand + %s + %s", y_col, base_logit_col, stk_term, bat_main_rhs, task_int))

  m0 <- stats::glm(f0, data = tr_df, family = binomial())
  m1 <- stats::glm(f1, data = tr_df, family = binomial())
  m2 <- stats::glm(f2, data = tr_df, family = binomial())
  stopifnot(!anyNA(stats::coef(m0)), !anyNA(stats::coef(m1)), !anyNA(stats::coef(m2)))

  clip_p <- function(v) pmin(pmax(as.numeric(v), 1e-6), 1 - 1e-6)
  p0 <- clip_p(stats::predict(m0, newdata = te_df, type = "response"))
  p1 <- clip_p(stats::predict(m1, newdata = te_df, type = "response"))
  p2 <- clip_p(stats::predict(m2, newdata = te_df, type = "response"))

  y <- te_df[[y_col]]
  ll0 <- -(y * log(p0) + (1 - y) * log(1 - p0))
  ll1 <- -(y * log(p1) + (1 - y) * log(1 - p1))
  ll2 <- -(y * log(p2) + (1 - y) * log(1 - p2))

  r_m1_m0 <- mlbr::mlbr_boot_metric_delta(ll0, ll1, te_df$game_pk, mode = "mean", n_boot = N_BOOT, seed = seed_base) |>
    mutate(task = task_name, comparison = "M1_Additive_vs_M0_PN21", metric_name = "log_loss")
  r_m2_m0 <- mlbr::mlbr_boot_metric_delta(ll0, ll2, te_df$game_pk, mode = "mean", n_boot = N_BOOT, seed = seed_base + 1L) |>
    mutate(task = task_name, comparison = "M2_PN22_vs_M0_PN21", metric_name = "log_loss")
  r_m2_m1 <- mlbr::mlbr_boot_metric_delta(ll1, ll2, te_df$game_pk, mode = "mean", n_boot = N_BOOT, seed = seed_base + 2L) |>
    mutate(task = task_name, comparison = "M2_PN22_vs_M1_Additive", metric_name = "log_loss")

  list(tbl = bind_rows(r_m1_m0, r_m2_m0, r_m2_m1), p0 = p0, p1 = p1, p2 = p2, m2 = m2)
}

tr_all <- pitch_df |> filter(game_year == 2025L)
te_all <- pitch_df |> filter(game_year == 2026L)

res_sw <- eval_binary_task(tr_all, te_all, "is_swing", "logit_sw_pn21",
                           "logit_sw_pn21:o_chase_resid_eb_z", "T1_Swing", 9901L)

tr_sw <- tr_all |> filter(is_swing == 1L)
te_sw <- te_all |> filter(is_swing == 1L)
res_wh <- eval_binary_task(tr_sw, te_sw, "is_whiff", "logit_wh_pn21",
                           "logit_wh_pn21:b2b_resid_eb_z", "T2_Whiff_Given_Swing", 9911L)

tr_tk <- tr_all |> filter(is_swing == 0L)
te_tk <- te_all |> filter(is_swing == 0L)
res_cs <- eval_binary_task(tr_tk, te_tk, "is_cs", "logit_cs_pn21",
                           "logit_cs_pn21:o_chase_resid_eb_z", "T3_CS_Given_Take", 9921L)

tr_2k <- tr_all |> filter(strikes == 2L)
te_2k <- te_all |> filter(strikes == 2L)
res_k2 <- eval_binary_task(tr_2k, te_2k, "is_k_pitch", "logit_k_pn21",
                           "logit_k_pn21:b2b_resid_eb_z", "T4_K_Given_2Strikes", 9931L)

# Task 5: True BIP (type == 'X') E[wOBA | BIP] RMSE
tr_bip <- tr_all |> filter(is_bip == 1L, is.finite(woba_value))
te_bip <- te_all |> filter(is_bip == 1L, is.finite(woba_value))
bip_int <- paste(common_int_rhs, "pn21_ewoba_bip:bat_speed_90p_eb_z", sep = " + ")
f_b0 <- stats::as.formula("woba_value ~ pn21_ewoba_bip + factor(balls) + factor(strikes) + is_in_zone + vaa + same_hand")
f_b1 <- stats::as.formula(paste("woba_value ~ pn21_ewoba_bip + factor(balls) + factor(strikes) + is_in_zone + vaa + same_hand +", bat_main_rhs))
f_b2 <- stats::as.formula(paste("woba_value ~ pn21_ewoba_bip + factor(balls) + factor(strikes) + is_in_zone + vaa + same_hand +", bat_main_rhs, "+", bip_int))
mb0 <- stats::lm(f_b0, data = tr_bip)
mb1 <- stats::lm(f_b1, data = tr_bip)
mb2 <- stats::lm(f_b2, data = tr_bip)
stopifnot(!anyNA(stats::coef(mb0)), !anyNA(stats::coef(mb1)), !anyNA(stats::coef(mb2)))

se0 <- (te_bip$woba_value - as.numeric(stats::predict(mb0, newdata = te_bip)))^2
se1 <- (te_bip$woba_value - as.numeric(stats::predict(mb1, newdata = te_bip)))^2
se2 <- (te_bip$woba_value - as.numeric(stats::predict(mb2, newdata = te_bip)))^2
res_bip_tbl <- bind_rows(
  mlbr::mlbr_boot_metric_delta(se0, se1, te_bip$game_pk, mode = "rmse", n_boot = N_BOOT, seed = 9941L) |>
    mutate(task = "T5_BIP_wOBA", comparison = "M1_Additive_vs_M0_PN21", metric_name = "rmse_woba"),
  mlbr::mlbr_boot_metric_delta(se0, se2, te_bip$game_pk, mode = "rmse", n_boot = N_BOOT, seed = 9942L) |>
    mutate(task = "T5_BIP_wOBA", comparison = "M2_PN22_vs_M0_PN21", metric_name = "rmse_woba"),
  mlbr::mlbr_boot_metric_delta(se1, se2, te_bip$game_pk, mode = "rmse", n_boot = N_BOOT, seed = 9943L) |>
    mutate(task = "T5_BIP_wOBA", comparison = "M2_PN22_vs_M1_Additive", metric_name = "rmse_woba")
)

multitask_tbl <- bind_rows(res_sw$tbl, res_wh$tbl, res_cs$tbl, res_k2$tbl, res_bip_tbl) |>
  dplyr::select(task, comparison, metric_name, everything())

cat("    Gate 1 Locked 2026 Multi-Task Pitch Lift (Uncorrupted PN21 & True BIP):\n")
print(multitask_tbl |> filter(comparison != "M1_Additive_vs_M0_PN21") |>
        dplyr::select(task, comparison, n_obs, metric_base, metric_cand, delta_bps, ci_lo_bps, ci_hi_bps, p_improve), n = 12)

# ------------------------------------------------------------------------------
# [3/4] Gate 2 — Mechanistic Interaction Surfaces (Locked 2026)
# ------------------------------------------------------------------------------
cat("[3/4] Computing Gate 2 Mechanistic Interaction Surfaces...\n")

surf_chase <- te_all |>
  mutate(
    p_sw_v22 = res_sw$p2,
    chase_q  = ntile(o_chase_resid_eb, 5L),
    zone_lbl = if_else(is_in_zone == 1L, "In-Zone", "Out-of-Zone")
  ) |>
  group_by(surface = "Zone_x_Chase_Swing", stratum = zone_lbl, quintile = chase_q) |>
  summarise(
    n_pitches   = n(),
    actual_rate = mean(is_swing),
    pn21_rate   = mean(pn21_p_swing),
    pn22_rate   = mean(p_sw_v22),
    .groups = "drop"
  )

surf_k2 <- te_2k |>
  mutate(
    p_k_v22 = res_k2$p2,
    b2b_q   = ntile(b2b_resid_eb, 5L),
    wh_tier = if_else(p_wh_cond_pn21 >= stats::median(p_wh_cond_pn21), "High-Whiff Pitch", "Low-Whiff Pitch")
  ) |>
  group_by(surface = "PitchWhiff_x_Bat2Ball_2K", stratum = wh_tier, quintile = b2b_q) |>
  summarise(
    n_pitches   = n(),
    actual_rate = mean(is_k_pitch),
    pn21_rate   = mean(pn21_p_k),
    pn22_rate   = mean(p_k_v22),
    .groups = "drop"
  )

interaction_surfaces <- bind_rows(surf_chase, surf_k2)

# ------------------------------------------------------------------------------
# [4/4] Gate 3 — Tier 5 Live 2026 H2 KXMLBKS Bridge (ADR-090 20s Delay + t=0 Sizing)
# ------------------------------------------------------------------------------
cat("[4/4] Evaluating Gate 3 Live 2026 H2 KXMLBKS Bridge (20s Delay, Strict t=0 Sizing, Q_max=25)...\n")

# Build full starter-inning spine so 0-swing innings carry forward (no prior reset!)
te_2k_scored <- te_2k |>
  mutate(p_k_v22 = res_k2$p2) |>
  group_by(game_pk = as.integer(game_pk), half_inning, sp_mlbam = as.integer(pitcher_id), inning = as.integer(inning)) |>
  summarise(n_2k = n(), sum_k_v22 = sum(p_k_v22), .groups = "drop")

te_sw_scored <- te_sw |>
  mutate(p_wh_v22 = res_wh$p2) |>
  group_by(game_pk = as.integer(game_pk), half_inning, sp_mlbam = as.integer(pitcher_id), inning = as.integer(inning)) |>
  summarise(n_sw = n(), sum_wh_v22 = sum(p_wh_v22), .groups = "drop")

live_ts <- load_live_pitches(lake) |>
  mutate(game_date = as.Date(game_date)) |>
  filter(game_date >= as.Date("2026-03-01"), game_date <= as.Date("2026-10-05"))
if (is_smoke) live_ts <- live_ts |> filter((as.integer(game_pk) %% 5L) == 0L)
sched <- load_live_schedule(lake)

bat_seed_raw <- load_prior_season_batter_seed(lake, 2025L)
bat_seed_pb  <- load_pitchnet_bat_batter_seed(lake, 2025L)

chk_s0 <- build_live_kprop_checkpoints(live_ts, sched, bat_seed_raw) |>
  arrange(game_pk, half_inning, sp_mlbam, inning)
chk_s1 <- build_live_kprop_checkpoints(live_ts, sched, bat_seed_pb) |>
  left_join(te_2k_scored, by = c("game_pk", "half_inning", "sp_mlbam", "inning")) |>
  left_join(te_sw_scored, by = c("game_pk", "half_inning", "sp_mlbam", "inning")) |>
  mutate(across(c(n_2k, sum_k_v22, n_sw, sum_wh_v22), ~coalesce(.x, 0.0))) |>
  arrange(game_pk, half_inning, sp_mlbam, inning) |>
  group_by(game_pk, half_inning, sp_mlbam) |>
  mutate(
    pn22_k_cum  = (cumsum(sum_k_v22)  + 8.0 * 0.25) / (cumsum(n_2k) + 8.0),
    pn22_wh_cum = (cumsum(sum_wh_v22) + 12.0 * 0.24) / (cumsum(n_sw) + 12.0)
  ) |>
  ungroup()

h1_s0 <- chk_s0 |> filter(game_date < as.Date("2026-07-01"))
h2_s0 <- chk_s0 |> filter(game_date >= as.Date("2026-07-01"))
h1_s1 <- chk_s1 |> filter(game_date < as.Date("2026-07-01"))
h2_s1 <- chk_s1 |> filter(game_date >= as.Date("2026-07-01"))

# Assert exact row alignment before binding predictions
stopifnot(identical(h2_s0$game_pk, h2_s1$game_pk),
          identical(h2_s0$sp_mlbam, h2_s1$sp_mlbam),
          identical(h2_s0$inning, h2_s1$inning))

fit_s0 <- mlbr::fit_live_hook_survival(h1_s0, newdata = h2_s0, cross_fit = TRUE)
fit_s1 <- mlbr::fit_live_hook_survival(h1_s1, newdata = h2_s1, cross_fit = TRUE)
fit_s2 <- mlbr::fit_live_hook_survival(h1_s1, newdata = h2_s1, cross_fit = TRUE,
                                       stage2_extra_terms = c("pn22_k_cum", "pn22_wh_cum"))

h2_all <- h2_s0 |>
  mutate(
    mu_s0 = fit_s0$predictions$mu_rem, al_s0 = 1.0 / pmax(fit_s0$predictions$theta_rem, 0.25),
    mu_s1 = fit_s1$predictions$mu_rem, al_s1 = 1.0 / pmax(fit_s1$predictions$theta_rem, 0.25),
    mu_s2 = fit_s2$predictions$mu_rem, al_s2 = 1.0 / pmax(fit_s2$predictions$theta_rem, 0.25)
  )

# B3 FIX: Explicit two-stage q0 (t=0 signal & Kelly sizing) -> q20 (ts_q0 + 20s fill) per ADR-090 / ADR-095!
kxmlbks_q0_q20_quotes <- function(con, lake, chk, from_date, keep, delay_sec = 20L, window_sec = 300L) {
  mkts <- kxmlbks_settled_markets(con, lake, from_date)
  chk_u <- chk |> mutate(name_key = mlbr::normalize_pitcher_key(sp_name)) |>
    group_by(game_date, name_key) |> filter(n_distinct(sp_mlbam) == 1L, n_distinct(game_pk) == 1L) |> ungroup()
  pairs <- chk_u |> inner_join(mkts, by = c("game_date", "name_key"), relationship = "many-to-many") |>
    dplyr::select(all_of(c("game_pk", "game_date", "sp_mlbam", "inning", "ts_chk", "k_so_far", keep, "ticker", "strike", "y_out")))
  tbl <- paste0("k_pairs99_", as.integer(stats::runif(1, 1, 1e9)))
  DBI::dbWriteTable(con, tbl, pairs, overwrite = TRUE)
  on.exit(DBI::dbRemoveTable(con, tbl), add = TRUE)
  DBI::dbGetQuery(con, sprintf("
    WITH raw_c AS (
      SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
        COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
        COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask,
        COALESCE(TRY_CAST(c.volume AS DOUBLE), 0.0) AS vol_20m
      FROM read_parquet('%s/data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet', union_by_name=true) c
      INNER JOIN (SELECT DISTINCT ticker FROM %s) t ON c.ticker = t.ticker
    ),
    clean_c AS (SELECT * FROM raw_c WHERE yes_bid IS NOT NULL AND yes_ask IS NOT NULL AND yes_bid > 0 AND yes_ask < 1 AND yes_ask >= yes_bid),
    q0 AS (
      SELECT p.*, c.ts_c AS ts_q0, c.yes_bid AS yes_bid0, c.yes_ask AS yes_ask0, c.vol_20m,
        ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.sp_mlbam, p.inning, p.strike ORDER BY c.ts_c ASC) AS rn0
      FROM %s p INNER JOIN clean_c c ON p.ticker = c.ticker AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + %d
    ),
    q0_best AS (SELECT * FROM q0 WHERE rn0 = 1),
    q20 AS (
      SELECT q.*, c.ts_c AS ts_q20, c.yes_bid AS yes_bid20, c.yes_ask AS yes_ask20,
        ROW_NUMBER() OVER (PARTITION BY q.game_pk, q.sp_mlbam, q.inning, q.strike ORDER BY c.ts_c ASC) AS rn20
      FROM q0_best q INNER JOIN clean_c c ON q.ticker = c.ticker AND c.ts_c BETWEEN q.ts_q0 + %d AND q.ts_chk + %d
    )
    SELECT * FROM q20 WHERE rn20 = 1", lake, tbl, tbl, as.integer(window_sec), as.integer(delay_sec), as.integer(window_sec))) |>
    as_tibble() |> mutate(game_date = as.Date(game_date))
}

q_h2 <- kxmlbks_q0_q20_quotes(con, lake, h2_all, from_date = "2026-07-01",
                              keep = c("mu_s0", "al_s0", "mu_s1", "al_s1", "mu_s2", "al_s2"),
                              delay_sec = 20L, window_sec = 300L)

score_quotes <- function(q_df, mu_col, al_col) {
  q_df |>
    mutate(
      yes_bid = yes_bid0, yes_ask = yes_ask0,
      p_model = mlbr::live_count_prop_prob(k_so_far, .data[[mu_col]], strike, overdispersion = .data[[al_col]])
    )
}

q_s0 <- score_quotes(q_h2, "mu_s0", "al_s0")
q_s1 <- score_quotes(q_h2, "mu_s1", "al_s1")
q_s2 <- score_quotes(q_h2, "mu_s2", "al_s2")

clip_q <- function(p) pmin(pmax(p, 1e-4), 1 - 1e-4)
ll_s0 <- -(q_s0$y_out * log(clip_q(q_s0$p_model)) + (1 - q_s0$y_out) * log(1 - clip_q(q_s0$p_model)))
ll_s1 <- -(q_s1$y_out * log(clip_q(q_s1$p_model)) + (1 - q_s1$y_out) * log(1 - clip_q(q_s1$p_model)))
ll_s2 <- -(q_s2$y_out * log(clip_q(q_s2$p_model)) + (1 - q_s2$y_out) * log(1 - clip_q(q_s2$p_model)))

g3_ll_s1_s0 <- mlbr::mlbr_boot_metric_delta(ll_s0, ll_s1, q_s0$game_pk, mode = "mean", n_boot = N_BOOT, seed = 9960L) |>
  mutate(model = "S1_M4_PitchNetBat_Seed", vs = "S0_M4_Baseline")
g3_ll_s2_s0 <- mlbr::mlbr_boot_metric_delta(ll_s0, ll_s2, q_s0$game_pk, mode = "mean", n_boot = N_BOOT, seed = 9961L) |>
  mutate(model = "S2_M4_PitchNet_v22", vs = "S0_M4_Baseline")
g3_ll_s2_s1 <- mlbr::mlbr_boot_metric_delta(ll_s1, ll_s2, q_s0$game_pk, mode = "mean", n_boot = N_BOOT, seed = 9962L) |>
  mutate(model = "S2_M4_PitchNet_v22", vs = "S1_M4_PitchNetBat_Seed")

# Strict t=0 signal/Kelly sizing settled at t+20s fill (yes_bid20 -> no_ask20 = 1 - yes_bid20) with 1c IOC & Q_max=25
run_t5_no_20s_q25 <- function(q_df, label) {
  cfg <- parse_cli_args(c("--tier", "T5", "--kelly", "0.02", "--cap", "0.005",
                          "--max-daily-risk", "0.25", "--slippage-c", "1",
                          "--max-contracts", "25", "--bankroll", "10000", "--side", "no_only"))
  # Screen & size strictly at t=0 (yes_bid0 / yes_ask0)
  sel0 <- score_and_select_orders(q_df, cfg) |> filter(side == "NO")
  sized0 <- size_and_settle_paper_orders(sel0, cfg)
  ord0 <- sized0$orders |>
    filter(contracts > 0L) |>
    mutate(
      no_ask0  = 1.0 - yes_bid0,
      no_ask20 = 1.0 - yes_bid20,
      # 1c IOC limit fill: executes only if no_ask20 <= no_ask0 + 0.01
      filled_20s = is.finite(no_ask20) & (no_ask20 <= no_ask0 + 0.01 + 1e-9),
      fill_px    = pmin(pmax(no_ask20, 0.01), 0.99),
      fee_20s    = mapply(mlbr::kalshi_taker_fee, fill_px, contracts = contracts,
                          MoreArgs = list(multiplier = 0.5, round_up = TRUE)),
      stake_20s  = if_else(filled_20s, contracts * fill_px + fee_20s, 0.0),
      y_no       = 1L - y_out,
      pnl_20s    = if_else(filled_20s, contracts * y_no - stake_20s, 0.0)
    ) |>
    filter(filled_20s)

  # Compute daily bankroll path & max DD strictly on 20s-filled PnL
  d_path <- ord0 |>
    group_by(game_date) |>
    summarise(day_pnl = sum(pnl_20s), .groups = "drop") |>
    arrange(game_date) |>
    mutate(bankroll = 10000.0 + cumsum(day_pnl),
           peak = cummax(pmax(bankroll, 10000.0)),
           dd = (bankroll - peak) / peak)
  max_dd <- min(d_path$dd, 0.0)
  calmar <- if (abs(max_dd) > 1e-6) (sum(ord0$pnl_20s) / 10000.0) / abs(max_dd) else NA_real_

  ev_res <- mlbr::mlbr_clustered_evalue_test(
    outcomes   = ord0$y_no,
    p_mkt      = pmin(pmax(ord0$stake_20s / pmax(ord0$contracts, 1L), 1e-4), 1 - 1e-4),
    cluster_id = ord0$game_pk,
    lambda_bet = 0.02,
    weights    = ord0$stake_20s,
    time_order = ord0$game_date
  )
  tibble(
    model         = label,
    n_quotes_20s  = nrow(q_df),
    logloss       = binary_logloss(q_df$p_model, q_df$y_out),
    n_orders_20s  = nrow(ord0),
    stake_usd     = sum(ord0$stake_20s),
    net_pnl_usd   = sum(ord0$pnl_20s),
    roi           = sum(ord0$pnl_20s) / pmax(sum(ord0$stake_20s), 1e-6),
    max_dd        = max_dd,
    calmar        = calmar,
    shafer_e_clus = ev_res$e_value
  )
}

kxmlbks_bridge_tbl <- bind_rows(
  run_t5_no_20s_q25(q_s0, "S0_M4_Baseline"),
  run_t5_no_20s_q25(q_s1, "S1_M4_PitchNetBat_Seed"),
  run_t5_no_20s_q25(q_s2, "S2_M4_PitchNet_v22")
) |>
  left_join(bind_rows(g3_ll_s1_s0, g3_ll_s2_s0) |>
              dplyr::select(model, ll_vs_s0_bps = delta_bps, ll_ci_lo_bps = ci_lo_bps, ll_ci_hi_bps = ci_hi_bps, p_improve),
            by = "model")

cat("    Gate 3 Locked 2026 H2 KXMLBKS Bridge Results (20s Delay, Strict t=0 Sizing, Q_max=25):\n")
print(kxmlbks_bridge_tbl |> dplyr::select(model, logloss, ll_vs_s0_bps, ll_ci_lo_bps, ll_ci_hi_bps, n_orders_20s, net_pnl_usd, roi, calmar, shafer_e_clus))
cat(sprintf("    Direct S2 vs S1 Ablation (in-game PN22 lift): %+.2f bps [%+.2f, %+.2f] (p_improve=%.3f)\n",
            g3_ll_s2_s1$delta_bps, g3_ll_s2_s1$ci_lo_bps, g3_ll_s2_s1$ci_hi_bps, g3_ll_s2_s1$p_improve))

# ------------------------------------------------------------------------------
# Persist ADR-021-Clean Gold Parquets & 3 Dark Cyber 4-Asset Figures
# ------------------------------------------------------------------------------
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(multitask_tbl),
                     file.path(out_proc, "exp099_pitch_level_multitask.parquet"), compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(interaction_surfaces),
                     file.path(out_proc, "exp099_interaction_surfaces.parquet"), compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(kxmlbks_bridge_tbl),
                     file.path(out_proc, "exp099_live_kxmlbks_bridge.parquet"), compression = "zstd")

# --- Figure 1: Locked 2026 Multi-Task Pitch Lift ---
f1_df <- multitask_tbl |>
  filter(comparison %in% c("M2_PN22_vs_M0_PN21", "M2_PN22_vs_M1_Additive")) |>
  mutate(
    comp_lbl = if_else(comparison == "M2_PN22_vs_M0_PN21", "M2 (v2.2) vs. M0 (Pitcher-Only v2.1)", "M2 (v2.2) vs. M1 (Additive Batter)"),
    task = factor(task, levels = c("T1_Swing", "T2_Whiff_Given_Swing", "T3_CS_Given_Take", "T4_K_Given_2Strikes", "T5_BIP_wOBA"))
  )

gg1 <- ggplot(f1_df, aes(x = task, y = delta_bps, fill = comp_lbl)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed", linewidth = 0.7) +
  geom_col(position = position_dodge(width = 0.65), width = 0.55, alpha = 0.9) +
  geom_errorbar(aes(ymin = ci_lo_bps, ymax = ci_hi_bps),
                position = position_dodge(width = 0.65), width = 0.2, color = "#f8fafc", linewidth = 0.7) +
  scale_fill_manual(values = c("M2 (v2.2) vs. M0 (Pitcher-Only v2.1)" = "#38bdf8",
                               "M2 (v2.2) vs. M1 (Additive Batter)" = "#10b981")) +
  labs(
    title = "EXP-099: PitchNet v2.2 Locked 2026 Multi-Task Pitch-Level Lift",
    subtitle = "Uncorrupted PN21 conditional probs & true BIP (type='X') | game_pk-clustered 95% CI (N_BOOT = 4,000)",
    x = "Atomic Pitch Prediction Target (Locked 2026)", y = "Delta Loss (bps)", fill = "Comparison",
    caption = "mlbr EXP-099 | 2025 Train -> Locked 2026 Holdout | Kiraly (2017) Bilinear Matchup | Dark Cyber Standard"
  ) +
  theme_dark_cyber() +
  theme(axis.text.x = element_text(angle = 12, hjust = 1))

pl1 <- plotly::plot_ly(
  data = f1_df, x = ~task, y = ~delta_bps, color = ~comp_lbl,
  colors = c("M2 (v2.2) vs. M0 (Pitcher-Only v2.1)" = "#38bdf8",
             "M2 (v2.2) vs. M1 (Additive Batter)" = "#10b981"),
  type = "bar",
  error_y = list(type = "data", symmetric = FALSE,
                 array = ~(ci_hi_bps - delta_bps), arrayminus = ~(delta_bps - ci_lo_bps), color = "#f8fafc"),
  hovertemplate = "<b>%{x}</b><br>%{fullData.name}<br>Delta: %{y:+.1f} bps<br>95% CI: [%{customdata}]<extra></extra>",
  customdata = ~sprintf("%+.1f, %+.1f bps", ci_lo_bps, ci_hi_bps)
) |>
  plotly::layout(
    barmode = "group",
    title = list(text = "EXP-099: PitchNet v2.2 Multi-Task Pitch Lift (bps)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Target", gridcolor = "#1e293b"),
    yaxis = list(title = "Delta Loss (bps, <0 improves)", gridcolor = "#1e293b", zerolinecolor = "#f43f5e"),
    legend = list(orientation = "h", y = -0.22)
  )
save_4assets("fig_99_multitask_pitch_lift", gg1, pl1, f1_df)

# --- Figure 2: 2-Panel Mechanistic Interaction Surfaces ---
f2_df <- interaction_surfaces |>
  mutate(panel = if_else(surface == "Zone_x_Chase_Swing",
                         "A. Zone x Prior Chase Quintile -> P(Swing)",
                         "B. Pitch Whiff x Prior Bat2Ball+ Quintile -> 2-Strike P(K)"))

gg2 <- ggplot(f2_df, aes(x = quintile, color = stratum)) +
  geom_line(aes(y = actual_rate * 100), linewidth = 1.2) +
  geom_point(aes(y = actual_rate * 100), size = 2.8) +
  geom_line(aes(y = pn22_rate * 100), linewidth = 0.9, linetype = "dashed") +
  facet_wrap(~panel, scales = "free_y") +
  scale_color_manual(values = c("In-Zone" = "#38bdf8", "Out-of-Zone" = "#f43f5e",
                                "High-Whiff Pitch" = "#f59e0b", "Low-Whiff Pitch" = "#10b981")) +
  labs(
    title = "EXP-099: Locked 2026 Pitcher x Batter Bilinear Interaction Surfaces",
    subtitle = "Solid = Realized 2026 Rate | Dashed = PitchNet v2.2 Predicted Rate across Prior-Season Batter Trait Quintiles",
    x = "Prior-Season Batter Trait Quintile (1 = Lowest, 5 = Highest)", y = "Realized vs. Predicted Rate (%)", color = "Pitch Stratum",
    caption = "mlbr EXP-099 | Locked 2026 Regular Season | Dark Cyber Standard"
  ) +
  theme_dark_cyber()

p2_a <- plotly::plot_ly(data = surf_chase, x = ~quintile, y = ~(actual_rate * 100), color = ~stratum,
                        colors = c("In-Zone" = "#38bdf8", "Out-of-Zone" = "#f43f5e"),
                        type = "scatter", mode = "lines+markers") |>
  plotly::layout(xaxis = list(title = "Prior Chase Quintile (1-5)", gridcolor = "#1e293b"),
                 yaxis = list(title = "Swing Rate (%)", gridcolor = "#1e293b"))
p2_b <- plotly::plot_ly(data = surf_k2, x = ~quintile, y = ~(actual_rate * 100), color = ~stratum,
                        colors = c("High-Whiff Pitch" = "#f59e0b", "Low-Whiff Pitch" = "#10b981"),
                        type = "scatter", mode = "lines+markers") |>
  plotly::layout(xaxis = list(title = "Prior Bat2Ball+ Quintile (1-5)", gridcolor = "#1e293b"),
                 yaxis = list(title = "2-Strike K Rate (%)", gridcolor = "#1e293b"))

pl2 <- plotly::subplot(p2_a, p2_b, nrows = 1, margin = 0.07, titleX = TRUE, titleY = TRUE) |>
  plotly::layout(
    title = list(text = "EXP-099: Pitcher x Batter Interaction Surfaces (2026)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    annotations = list(
      list(x = 0.22, y = 1.05, text = "<b>A. Zone x Chase -> Swing %</b>", showarrow = FALSE, xref = "paper", yref = "paper", font = list(color = "#38bdf8", size = 13)),
      list(x = 0.78, y = 1.05, text = "<b>B. Pitch Whiff x Bat2Ball+ -> 2K %</b>", showarrow = FALSE, xref = "paper", yref = "paper", font = list(color = "#10b981", size = 13))
    ),
    legend = list(orientation = "h", y = -0.18)
  )
save_4assets("fig_99_interaction_surfaces", gg2, pl2, f2_df, w = 12, h = 6)

# --- Figure 3: Tier 5 Live 2026 H2 KXMLBKS Bridge (20s Delay, Strict t=0 Sizing) ---
f3_df <- kxmlbks_bridge_tbl |>
  mutate(model_lbl = factor(model, levels = c("S0_M4_Baseline", "S1_M4_PitchNetBat_Seed", "S2_M4_PitchNet_v22")))

gg3 <- ggplot(f3_df, aes(x = model_lbl, y = roi * 100, fill = model_lbl)) +
  geom_col(width = 0.55, alpha = 0.9) +
  geom_text(aes(label = sprintf("%+.2f%% ROI\n$%+.0f | Calmar %.2f\nE=%.2f",
                                roi * 100, net_pnl_usd, calmar, shafer_e_clus)),
            vjust = -0.25, size = 3.2, color = "#f8fafc") +
  scale_fill_manual(values = c("S0_M4_Baseline" = "#38bdf8", "S1_M4_PitchNetBat_Seed" = "#10b981", "S2_M4_PitchNet_v22" = "#f59e0b")) +
  scale_y_continuous(limits = c(0, max(f3_df$roi * 100, 10) * 1.35)) +
  labs(
    title = "EXP-099: Locked 2026 H2 Live KXMLBKS T5_NO_Only Bridge (20s Delay, Q_max=25)",
    subtitle = "Strict t=0 Kelly sizing settled at t+20s 1c IOC fills | Comparing M4 vs. PitchNet-Bat Seed vs. PitchNet v2.2",
    x = NULL, y = "Realized Locked 2026 H2 ROI (%)", fill = "Model",
    caption = "mlbr EXP-099 | Real 2026 H2 Kalshi Quotes (ADR-090 20s Delay, 0.5x Fee, $10k) | Dark Cyber Standard"
  ) +
  theme_dark_cyber() +
  theme(legend.position = "none")

pl3 <- plotly::plot_ly(
  data = f3_df, x = ~model_lbl, y = ~(roi * 100), color = ~model_lbl,
  colors = c("S0_M4_Baseline" = "#38bdf8", "S1_M4_PitchNetBat_Seed" = "#10b981", "S2_M4_PitchNet_v22" = "#f59e0b"),
  type = "bar",
  hovertemplate = "<b>%{x}</b><br>ROI: %{y:+.2f}%<br>Net PnL: $%{customdata}<extra></extra>",
  customdata = ~sprintf("%+.0f | Calmar %.2f | Shafer E=%.2f", net_pnl_usd, calmar, shafer_e_clus)
) |>
  plotly::layout(
    title = list(text = "EXP-099: Locked 2026 H2 Live KXMLBKS 20s-Delay ROI (%)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "", gridcolor = "#1e293b"),
    yaxis = list(title = "H2 ROI (%)", gridcolor = "#1e293b"),
    showlegend = FALSE
  )
save_4assets("fig_99_kxmlbks_v22_bridge", gg3, pl3, f3_df)

elapsed <- round(proc.time()[["elapsed"]] - t0, 2)
summary_obj <- list(
  experiment_id = "EXP-099",
  mode = if (is_smoke) "smoke" else "full",
  n_boot = N_BOOT,
  elapsed_sec = elapsed,
  n_pitches_2025_train = sum(tr_mask),
  n_pitches_2026_test  = sum(!tr_mask),
  prior_bt_match_rate  = mean(pitch_df$has_prior_bt == 1L),
  gate1_multitask = multitask_tbl,
  gate3_kxmlbks_bridge = kxmlbks_bridge_tbl,
  gate3_s2_vs_s1_ablation = g3_ll_s2_s1
)
jsonlite::write_json(summary_obj, file.path(out_mod, "exp099_summary.json"),
                     auto_unbox = TRUE, pretty = TRUE, digits = 6)

cat(sprintf("=== EXP-099 COMPLETE in %.1fs ===\n", elapsed))
