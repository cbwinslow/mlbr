#!/usr/bin/env Rscript
# ==============================================================================
# EXP-056: Regularized PitchNet + M4 Ensemble Blending & Multi-Season (2024-2025)
#          Causal September Roster-Expansion Hook-Hazard Calibration (SPEC-56)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(dplyr); library(duckdb); library(DBI)
  library(MASS); library(tibble); library(ggplot2); library(plotly); library(htmlwidgets)
})

lake <- Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")
setwd(lake)
dir.create("data/gold", recursive = TRUE, showWarnings = FALSE)
dir.create("site/figures", recursive = TRUE, showWarnings = FALSE)
source("R/live_kprop_paper_trader.R")

cat("=== EXP-056: Loading PitchNet Feature Bus & 2026 Live Telemetry ===\n")
pn_bus <- read_parquet("data/silver/feature_bus/pitchnet_live_2026.parquet") |>
  mutate(
    game_pk     = as.integer(game_pk),
    sp_mlbam    = as.integer(pitcher_id),
    half_inning = tolower(as.character(half_inning)),
    inning      = as.integer(inning)
  ) |>
  select(game_pk, sp_mlbam, half_inning, inning,
         pn_n_pitches_cum, pn_csw_p_cum, pn_whiff_p_cum, pn_k_p_cum,
         pn_whiff_resid_cum, pn_csw_delta_inn)

con <- DBI::dbConnect(duckdb::duckdb())
DBI::dbExecute(con, "PRAGMA threads=8")

bat_seed <- load_prior_season_batter_seed(lake)
sched26 <- open_dataset("data/raw/mlbmeta/schedule-2026.parquet") |>
  select(game_pk, game_date = official_date, teams_home_team_id, teams_away_team_id) |>
  mutate(game_date = as.Date(game_date)) |> distinct(game_pk, .keep_all = TRUE) |> collect()

live_ts <- open_dataset("data/raw/mlbmeta/live_pitch_timestamps/season=2026") |>
  collect() |>
  mutate(
    game_date = as.Date(game_date),
    ts_epoch = if (inherits(pitch_end_ts, "POSIXt")) as.numeric(pitch_end_ts)
               else suppressWarnings(as.numeric(as.POSIXct(pitch_end_ts, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")))
  ) |> filter(!is.na(ts_epoch))

sp_keys <- live_ts |> filter(inning == 1L) |> arrange(game_pk, half_inning, at_bat_index, pitch_number) |>
  group_by(game_pk, half_inning) |>
  summarise(sp_mlbam = as.integer(first(pitcher_id)), sp_name = as.character(first(pitcher_name)), .groups = "drop")

bp_feat  <- mlbr::bullpen_workload_features(live_ts, sched26)
pkt_feat <- mlbr::lineup_pocket_k_features(live_ts, batter_seed_df = bat_seed, innings = 1:5)
chk_bio  <- mlbr::pitch_biomech_fatigue_features(live_ts, sp_keys_df = sp_keys, innings = 1:5) |>
  mutate(game_date = as.Date(game_date), sp_mlbam = as.integer(sp_mlbam), half_inning = tolower(as.character(half_inning))) |>
  left_join(sp_keys |> select(game_pk, half_inning, sp_name), by = c("game_pk", "half_inning")) |>
  left_join(bp_feat |> select(game_pk, half_inning, bp_pitches_3d, bp_pitches_7d), by = c("game_pk", "half_inning")) |>
  left_join(pkt_feat |> select(game_pk, half_inning, inning, next3_k_prior), by = c("game_pk", "half_inning", "inning")) |>
  left_join(pn_bus, by = c("game_pk", "sp_mlbam", "half_inning", "inning")) |>
  mutate(bp_pitches_3d = coalesce(bp_pitches_3d, 0.0), bp_pitches_7d = coalesce(bp_pitches_7d, 0.0),
         next3_k_prior = coalesce(next3_k_prior, 0.224))

# Strictly causal d < t rolling 2026 PitchNet prior
pn_game_end <- chk_bio |>
  filter(!is.na(pn_n_pitches_cum)) |>
  group_by(sp_mlbam, game_date, game_pk) |>
  summarise(
    p_end   = max(pn_n_pitches_cum),
    csw_end = pn_csw_p_cum[which.max(inning)] * max(pn_n_pitches_cum),
    wh_end  = pn_whiff_p_cum[which.max(inning)] * max(pn_n_pitches_cum),
    .groups = "drop"
  ) |>
  group_by(sp_mlbam, game_date) |>
  summarise(p = sum(p_end), csw = sum(csw_end), wh = sum(wh_end), .groups = "drop") |>
  arrange(sp_mlbam, game_date) |> group_by(sp_mlbam) |>
  mutate(
    cum_p   = cumsum(p) - p,
    cum_csw = cumsum(csw) - csw,
    cum_wh  = cumsum(wh) - wh,
    pn_dyn_csw   = (cum_csw + 150.0 * 0.285) / (cum_p + 150.0),
    pn_dyn_whiff = (cum_wh  + 150.0 * 0.115) / (cum_p + 150.0)
  ) |> ungroup() |>
  select(sp_mlbam, game_date, pn_dyn_csw, pn_dyn_whiff)

sp_prior <- chk_bio |>
  group_by(sp_mlbam, game_date, game_pk) |>
  summarise(bf = max(final_bf), k = max(actual_so), csw = max(csw_so_far), whiff = max(whiff_so_far), p = max(pitches_so_far), .groups = "drop") |>
  group_by(sp_mlbam, game_date) |>
  summarise(bf = sum(bf), k = sum(k), csw = sum(csw), whiff = sum(whiff), p = sum(p), .groups = "drop") |>
  arrange(sp_mlbam, game_date) |> group_by(sp_mlbam) |>
  mutate(cum_bf = cumsum(bf) - bf, cum_k = cumsum(k) - k, cum_p = cumsum(p) - p,
         cum_csw = cumsum(csw) - csw, cum_whiff = cumsum(whiff) - whiff,
         dyn_k = (cum_k + 60*0.225)/(cum_bf + 60), dyn_csw = (cum_csw + 150*0.285)/(cum_p + 150),
         dyn_whiff = (cum_whiff + 150*0.115)/(cum_p + 150), mu_so = pmax(dyn_k * 22.0, 2.0)) |>
  ungroup() |> select(sp_mlbam, game_date, dyn_k, dyn_csw, dyn_whiff, mu_so)

chk_all <- chk_bio |>
  left_join(sp_prior, by = c("sp_mlbam", "game_date")) |>
  left_join(pn_game_end, by = c("sp_mlbam", "game_date")) |>
  mutate(
    dyn_k = coalesce(dyn_k, 0.225), dyn_csw = coalesce(dyn_csw, 0.285),
    dyn_whiff = coalesce(dyn_whiff, 0.115), mu_so = coalesce(mu_so, 4.8),
    pn_dyn_csw = coalesce(pn_dyn_csw, 0.285), pn_dyn_whiff = coalesce(pn_dyn_whiff, 0.115),
    pn_csw_p_cum = coalesce(pn_csw_p_cum, pn_dyn_csw),
    pn_whiff_p_cum = coalesce(pn_whiff_p_cum, pn_dyn_whiff),
    pn_k_p_cum = coalesce(pn_k_p_cum, 0.055),
    pn_csw_delta_inn = coalesce(pn_csw_delta_inn, 0.0),
    pn_n_pitches_cum = coalesce(pn_n_pitches_cum, 0L),
    pn_csw_post   = (pn_n_pitches_cum * pn_csw_p_cum + 40.0 * pn_dyn_csw) / (pn_n_pitches_cum + 40.0),
    pn_whiff_post = (pn_n_pitches_cum * pn_whiff_p_cum + 40.0 * pn_dyn_whiff) / (pn_n_pitches_cum + 40.0),
    emp_csw_post   = (csw_so_far + 60.0 * dyn_csw) / (pitches_so_far + 60.0),
    emp_whiff_post = (whiff_so_far + 40.0 * dyn_whiff) / (pitches_so_far + 40.0),
    pn_csw_orth   = pn_csw_post - emp_csw_post,
    pn_whiff_orth = pn_whiff_post - emp_whiff_post,
    is_sep = as.integer(as.integer(format(game_date, "%m")) >= 9L)
  )

tr_df <- chk_all |> filter(game_date <= as.Date("2026-06-30"))
te_df <- chk_all |> filter(game_date >= as.Date("2026-07-01"))

# Exact 5-fold OOF Stage-1 parity helper (uses base_fit$fit_k_rem$model directly)
fit_stage2_oof <- function(base_fit, tr_dat, te_dat, extra_terms) {
  tr_f <- as.data.frame(base_fit$fit_k_rem$model)
  stopifnot(nrow(tr_f) == nrow(tr_dat))
  m_csw_v   <- if (!is.null(base_fit$m_csw)) base_fit$m_csw else 60.0
  m_k_v     <- if (!is.null(base_fit$m_k)) base_fit$m_k else 12.0
  m_whiff_v <- if (!is.null(base_fit$m_whiff)) base_fit$m_whiff else 40.0
  use_bp_v  <- isTRUE(base_fit$used_bullpen) || isTRUE(base_fit$used_bp)
  te_f <- mlbr:::prepare_live_survival_features(te_dat, train_inns = base_fit$train_inns,
                                                m_csw = m_csw_v, m_k = m_k_v, m_whiff = m_whiff_v,
                                                use_bp = use_bp_v, use_whiff = TRUE, use_next3 = TRUE)
  te_preds <- mlbr::predict_live_hook_survival(base_fit, te_dat)
  te_f$e_rem_bf     <- pmax(te_preds$e_rem_bf, 0.25)
  te_f$log_e_rem_bf <- log(te_f$e_rem_bf)
  te_f$p_hook_next  <- te_preds$p_hook_next
  for (v in extra_terms) {
    tr_f[[v]] <- tr_dat[[v]]
    te_f[[v]] <- te_dat[[v]]
  }
  fml <- stats::update(stats::formula(base_fit$fit_k_rem),
                       stats::as.formula(paste("~ . +", paste(extra_terms, collapse = " + "))))
  fit_nb <- MASS::glm.nb(fml, data = tr_f)
  mu_te <- as.numeric(stats::predict(fit_nb, newdata = te_f, type = "response"))
  list(mu_te = pmax(mu_te, 0.05), alpha = 1.0 / fit_nb$theta, fit = fit_nb)
}

ll_vec <- function(p, y) {
  p <- pmin(pmax(p, 1e-6), 1.0 - 1e-6)
  -(y * log(p) + (1.0 - y) * log(1.0 - p))
}
logit_fn <- function(p) {
  p <- pmin(pmax(p, 1e-6), 1.0 - 1e-6)
  log(p / (1.0 - p))
}

# ==============================================================================
# TRACK A: 5-Fold Game-Grouped H1 OOF CV for Blending Weight Selection (Zero H2 Leakage)
# ==============================================================================
cat("\n=== TRACK A: 5-Fold Game-Grouped H1 OOF CV (<= 2026-06-30) ===\n")
set.seed(56L)
h1_games <- sort(unique(tr_df$game_pk))
fold_map <- tibble(game_pk = h1_games, fold = ((sample.int(length(h1_games)) - 1L) %% 5L) + 1L)
tr_cv <- tr_df |> left_join(fold_map, by = "game_pk")

oof_mu_m4 <- numeric(nrow(tr_cv))
oof_a_m4  <- numeric(nrow(tr_cv))
oof_mu_pn <- numeric(nrow(tr_cv))
oof_a_pn  <- numeric(nrow(tr_cv))
oof_mu_or <- numeric(nrow(tr_cv))
oof_a_or  <- numeric(nrow(tr_cv))

pn_full_terms <- c("pn_csw_post", "pn_whiff_post", "pn_k_p_cum", "pn_csw_delta_inn")
pn_orth_terms <- c("pn_csw_orth", "pn_whiff_orth", "pn_k_p_cum", "pn_csw_delta_inn")

for (k in 1:5) {
  idx_va <- which(tr_cv$fold == k)
  idx_tr <- which(tr_cv$fold != k)
  f_tr <- tr_cv[idx_tr, ]
  f_va <- tr_cv[idx_va, ]
  bf <- mlbr::fit_live_hook_survival(f_tr, newdata = f_va, cross_fit = TRUE)
  oof_mu_m4[idx_va] <- bf$predictions$mu_rem
  oof_a_m4[idx_va]  <- 1.0 / bf$theta_rem
  e_pn <- fit_stage2_oof(bf, f_tr, f_va, pn_full_terms)
  oof_mu_pn[idx_va] <- e_pn$mu_te
  oof_a_pn[idx_va]  <- e_pn$alpha
  e_or <- fit_stage2_oof(bf, f_tr, f_va, pn_orth_terms)
  oof_mu_or[idx_va] <- e_or$mu_te
  oof_a_or[idx_va]  <- e_or$alpha
}

ths <- 1:6
eval_h1_tail_ll <- function(p_mat, y_mat) {
  mean(ll_vec(as.numeric(p_mat), as.numeric(y_mat)))
}
y_mat  <- sapply(ths, function(th) as.integer((tr_cv$actual_so - tr_cv$k_so_far) >= th))
pm_m4  <- sapply(ths, function(th) mlbr::live_count_prop_prob(tr_cv$k_so_far, oof_mu_m4, tr_cv$k_so_far + th, overdispersion = oof_a_m4))
pm_pn  <- sapply(ths, function(th) mlbr::live_count_prop_prob(tr_cv$k_so_far, oof_mu_pn, tr_cv$k_so_far + th, overdispersion = oof_a_pn))
pm_or  <- sapply(ths, function(th) mlbr::live_count_prop_prob(tr_cv$k_so_far, oof_mu_or, tr_cv$k_so_far + th, overdispersion = oof_a_or))

ll_h1_m4 <- eval_h1_tail_ll(pm_m4, y_mat)
ll_h1_pn <- eval_h1_tail_ll(pm_pn, y_mat)
ll_h1_or <- eval_h1_tail_ll(pm_or, y_mat)
cat(sprintf("H1 5-Fold OOF Tail LL (th=1..6): M4=%.6f | PN_Full=%.6f (%+.2f bps) | PN_Orth=%.6f (%+.2f bps)\n",
            ll_h1_m4, ll_h1_pn, (ll_h1_pn - ll_h1_m4)*1e4, ll_h1_or, (ll_h1_or - ll_h1_m4)*1e4))

w_grid <- seq(0.0, 1.0, by = 0.05)
grid_rows <- lapply(w_grid, function(w) {
  p_prob  <- (1.0 - w) * pm_m4 + w * pm_pn
  p_logit <- stats::plogis((1.0 - w) * logit_fn(pm_m4) + w * logit_fn(pm_pn))
  mu_geo  <- (oof_mu_m4^(1.0 - w)) * (oof_mu_pn^w)
  a_geo   <- (1.0 - w) * oof_a_m4 + w * oof_a_pn
  p_geo   <- sapply(ths, function(th) mlbr::live_count_prop_prob(tr_cv$k_so_far, mu_geo, tr_cv$k_so_far + th, overdispersion = a_geo))
  tibble(
    w_pitchnet = w,
    ll_prob  = eval_h1_tail_ll(p_prob, y_mat),
    ll_logit = eval_h1_tail_ll(p_logit, y_mat),
    ll_geo   = eval_h1_tail_ll(p_geo, y_mat),
    delta_prob_bps  = (ll_prob  - ll_h1_m4) * 1e4,
    delta_logit_bps = (ll_logit - ll_h1_m4) * 1e4,
    delta_geo_bps   = (ll_geo   - ll_h1_m4) * 1e4
  )
})
blend_grid_df <- bind_rows(grid_rows)
write_parquet(blend_grid_df, "data/gold/exp056_h1_oof_blend_grid.parquet")

w_star_prob  <- blend_grid_df$w_pitchnet[which.min(blend_grid_df$ll_prob)]
w_star_logit <- blend_grid_df$w_pitchnet[which.min(blend_grid_df$ll_logit)]
w_star_geo   <- blend_grid_df$w_pitchnet[which.min(blend_grid_df$ll_geo)]
cat(sprintf("H1 OOF Optimal Weights: w_prob=%.2f (%+.2f bps) | w_logit=%.2f (%+.2f bps) | w_geo=%.2f (%+.2f bps)\n",
            w_star_prob, min(blend_grid_df$delta_prob_bps),
            w_star_logit, min(blend_grid_df$delta_logit_bps),
            w_star_geo, min(blend_grid_df$delta_geo_bps)))

# Fit full H1 models -> predict locked H2
m4_fit   <- mlbr::fit_live_hook_survival(tr_df, newdata = te_df, cross_fit = TRUE)
ext_full <- fit_stage2_oof(m4_fit, tr_df, te_df, pn_full_terms)
ext_orth <- fit_stage2_oof(m4_fit, tr_df, te_df, pn_orth_terms)

te_df$mu_m4      <- m4_fit$predictions$mu_rem
alpha_m4         <- 1.0 / m4_fit$theta_rem
te_df$mu_pn_full <- ext_full$mu_te
alpha_pn_full    <- ext_full$alpha
te_df$mu_pn_orth <- ext_orth$mu_te
alpha_pn_orth    <- ext_orth$alpha
te_df$mu_pn_geo  <- (te_df$mu_m4^(1.0 - w_star_geo)) * (te_df$mu_pn_full^w_star_geo)
alpha_pn_geo     <- (1.0 - w_star_geo) * alpha_m4 + w_star_geo * alpha_pn_full

# ==============================================================================
# TRACK B: Multi-Season (2024-2025) Causal September Hook-Hazard Calibration
# ==============================================================================
cat("\n=== TRACK B: Estimating Pre-2026 (2024-2025) Causal September Hook-Hazard Shifts ===\n")
hist_chk <- DBI::dbGetQuery(con, "
  WITH raw_p AS (
    SELECT
      CAST(game_pk AS BIGINT) AS game_pk,
      CAST(game_date AS DATE) AS game_date,
      EXTRACT(YEAR FROM CAST(game_date AS DATE)) AS season,
      EXTRACT(MONTH FROM CAST(game_date AS DATE)) AS month_num,
      CAST(pitcher AS BIGINT) AS pitcher,
      CAST(inning AS INTEGER) AS inning,
      inning_topbot,
      CAST(at_bat_number AS INTEGER) AS ab_num,
      CAST(pitch_number AS INTEGER) AS p_num,
      CASE WHEN description IN ('called_strike','swinging_strike','swinging_strike_blocked','foul_tip','missed_bunt') THEN 1 ELSE 0 END AS is_csw,
      CASE WHEN events IN ('strikeout','strikeout_double_play') THEN 1 ELSE 0 END AS is_k,
      COALESCE(CAST(post_bat_score AS DOUBLE) - CAST(bat_score AS DOUBLE), 0.0) AS runs_on_pitch
    FROM read_parquet('data/raw/statcast/statcast-202[45]-*.parquet', union_by_name=true)
    WHERE game_type = 'R' AND pitcher IS NOT NULL AND inning IS NOT NULL
  ),
  sp_id AS (
    SELECT game_pk, inning_topbot, pitcher AS sp_mlbam
    FROM (
      SELECT game_pk, inning_topbot, pitcher,
             ROW_NUMBER() OVER (PARTITION BY game_pk, inning_topbot ORDER BY inning ASC, ab_num ASC, p_num ASC) AS rn
      FROM raw_p WHERE inning = 1
    ) WHERE rn = 1
  ),
  sp_p AS (
    SELECT r.*, s.sp_mlbam
    FROM raw_p r
    INNER JOIN sp_id s ON r.game_pk = s.game_pk AND r.inning_topbot = s.inning_topbot AND r.pitcher = s.sp_mlbam
  ),
  sp_tot AS (
    SELECT game_pk, sp_mlbam, game_date, season, month_num,
           COUNT(DISTINCT ab_num) AS final_bf,
           SUM(is_k) AS final_k,
           MAX(inning) AS max_inn
    FROM sp_p GROUP BY 1,2,3,4,5
  ),
  inn_agg AS (
    SELECT game_pk, sp_mlbam, inning,
           COUNT(*) AS p_inn,
           COUNT(DISTINCT ab_num) AS bf_inn,
           SUM(is_csw) AS csw_inn,
           SUM(is_k) AS k_inn,
           SUM(runs_on_pitch) AS r_inn
    FROM sp_p GROUP BY 1,2,3
  ),
  cum_chk AS (
    SELECT
      i.game_pk, i.sp_mlbam, t.game_date, t.season, t.month_num, i.inning,
      SUM(i.p_inn)   OVER (PARTITION BY i.game_pk, i.sp_mlbam ORDER BY i.inning) AS pitches_so_far,
      SUM(i.bf_inn)  OVER (PARTITION BY i.game_pk, i.sp_mlbam ORDER BY i.inning) AS bf_so_far,
      SUM(i.csw_inn) OVER (PARTITION BY i.game_pk, i.sp_mlbam ORDER BY i.inning) AS csw_so_far,
      SUM(i.k_inn)   OVER (PARTITION BY i.game_pk, i.sp_mlbam ORDER BY i.inning) AS k_so_far,
      SUM(i.r_inn)   OVER (PARTITION BY i.game_pk, i.sp_mlbam ORDER BY i.inning) AS runs_so_far,
      t.final_bf, t.final_k, t.max_inn
    FROM inn_agg i
    INNER JOIN sp_tot t ON i.game_pk = t.game_pk AND i.sp_mlbam = t.sp_mlbam
  )
  SELECT *,
         GREATEST(final_bf - bf_so_far, 0) AS rem_bf,
         GREATEST(final_k  - k_so_far, 0)  AS rem_k,
         CASE WHEN max_inn = inning THEN 1 ELSE 0 END AS hooked_next,
         CASE WHEN month_num >= 9 THEN 1 ELSE 0 END AS is_sep
  FROM cum_chk
  WHERE inning BETWEEN 1 AND 5
") |> as_tibble() |>
  mutate(
    csw_rate = (csw_so_far + 60.0 * 0.285) / (pitches_so_far + 60.0),
    inn_f = factor(inning, levels = 1:5)
  )

cat(sprintf("2024-2025 Pre-2026 Regular-Season Checkpoints: N = %d (Sep-Oct = %d, %.1f%%)\n",
            nrow(hist_chk), sum(hist_chk$is_sep), 100 * mean(hist_chk$is_sep)))

fit_hook_hist  <- stats::glm(hooked_next ~ inn_f + pitches_so_far + bf_so_far + runs_so_far + csw_rate + is_sep,
                             data = hist_chk, family = stats::binomial())
fit_rembf_hist <- MASS::glm.nb(rem_bf ~ inn_f + pitches_so_far + bf_so_far + runs_so_far + csw_rate + is_sep,
                               data = hist_chk)
fit_remk_glob  <- MASS::glm.nb(rem_k  ~ inn_f + pitches_so_far + bf_so_far + runs_so_far + csw_rate + is_sep,
                               data = hist_chk)
fit_remk_inn   <- MASS::glm.nb(rem_k  ~ inn_f + pitches_so_far + bf_so_far + runs_so_far + csw_rate + inn_f:is_sep,
                               data = hist_chk)

b_hook_sep  <- unname(coef(fit_hook_hist)["is_sep"])
se_hook_sep <- summary(fit_hook_hist)$coefficients["is_sep", "Std. Error"]
b_bf_sep    <- unname(coef(fit_rembf_hist)["is_sep"])
se_bf_sep   <- summary(fit_rembf_hist)$coefficients["is_sep", "Std. Error"]
b_k_sep     <- unname(coef(fit_remk_glob)["is_sep"])
se_k_sep    <- summary(fit_remk_glob)$coefficients["is_sep", "Std. Error"]

inn_coefs <- summary(fit_remk_inn)$coefficients
sep_inn_tbl <- tibble(
  scope = c("global_hook_logit", "global_rem_bf_log", "global_rem_k_log", paste0("inn_", 1:5, "_rem_k_log")),
  inning = c(NA_integer_, NA_integer_, NA_integer_, 1:5),
  estimate = c(b_hook_sep, b_bf_sep, b_k_sep,
               sapply(1:5, function(i) unname(inn_coefs[paste0("inn_f", i, ":is_sep"), "Estimate"]))),
  std_error = c(se_hook_sep, se_bf_sep, se_k_sep,
                sapply(1:5, function(i) unname(inn_coefs[paste0("inn_f", i, ":is_sep"), "Std. Error"]))),
  z_value = c(summary(fit_hook_hist)$coefficients["is_sep", "z value"],
              summary(fit_rembf_hist)$coefficients["is_sep", "z value"],
              summary(fit_remk_glob)$coefficients["is_sep", "z value"],
              sapply(1:5, function(i) unname(inn_coefs[paste0("inn_f", i, ":is_sep"), "z value"]))),
  mult_factor = exp(estimate),
  n_checkpoints = nrow(hist_chk),
  n_sep_checkpoints = sum(hist_chk$is_sep)
)
print(sep_inn_tbl)
write_parquet(sep_inn_tbl, "data/gold/exp056_september_hook_hazard_2024_2025.parquet")

inn_shift_vec <- setNames(sep_inn_tbl$estimate[sep_inn_tbl$inning %in% 1:5], as.character(1:5))

# Structural Stage-1 -> Stage-2 propagation of 2024-2025 causal September hook & rem_bf shifts
m_csw_v   <- if (!is.null(m4_fit$m_csw)) m4_fit$m_csw else 60.0
m_k_v     <- if (!is.null(m4_fit$m_k)) m4_fit$m_k else 12.0
m_whiff_v <- if (!is.null(m4_fit$m_whiff)) m4_fit$m_whiff else 40.0
use_bp_v  <- isTRUE(m4_fit$used_bullpen) || isTRUE(m4_fit$used_bp)
te_f_sep  <- mlbr:::prepare_live_survival_features(te_df, train_inns = m4_fit$train_inns,
                                                   m_csw = m_csw_v, m_k = m_k_v, m_whiff = m_whiff_v,
                                                   use_bp = use_bp_v, use_whiff = TRUE, use_next3 = TRUE)
te_p0     <- mlbr::predict_live_hook_survival(m4_fit, te_df)
te_f_sep$e_rem_bf     <- pmax(te_p0$e_rem_bf * ifelse(te_df$is_sep == 1L, exp(b_bf_sep), 1.0), 0.25)
te_f_sep$log_e_rem_bf <- log(te_f_sep$e_rem_bf)
te_f_sep$p_hook_next  <- ifelse(te_df$is_sep == 1L,
                                stats::plogis(logit_fn(te_p0$p_hook_next) + b_hook_sep),
                                te_p0$p_hook_next)
mu_m4_sep_bfhook <- pmax(as.numeric(stats::predict(m4_fit$fit_k_rem, newdata = te_f_sep, type = "response")), 0.05)

te_f_sep_pn <- te_f_sep
for (v in pn_full_terms) te_f_sep_pn[[v]] <- te_df[[v]]
mu_pn_sep_bfhook <- pmax(as.numeric(stats::predict(ext_full$fit, newdata = te_f_sep_pn, type = "response")), 0.05)

te_df <- te_df |>
  mutate(
    sep_mult_glob      = ifelse(is_sep == 1L, exp(b_k_sep), 1.0),
    sep_mult_inn       = ifelse(is_sep == 1L, exp(unname(inn_shift_vec[as.character(inning)])), 1.0),
    mu_m4_sep_glob     = mu_m4 * sep_mult_glob,
    mu_m4_sep_inn      = mu_m4 * sep_mult_inn,
    mu_m4_sep_bfhook   = mu_m4_sep_bfhook,
    mu_pn_sep_bfhook   = mu_pn_sep_bfhook,
    mu_pn_geo_sep_bf   = (mu_m4_sep_bfhook^(1.0 - w_star_geo)) * (mu_pn_sep_bfhook^w_star_geo)
  )

# ==============================================================================
# JOIN TO LOCKED 2026 H2 KXMLBKS QUOTES (Exact N = 50,710 quotes, 1,158 games)
# ==============================================================================
norm_k <- function(x) gsub("[^a-z0-9]", "", tolower(iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")))
k_mkts <- DBI::dbGetQuery(con, "
  SELECT ticker, event_ticker, yes_sub_title, TRY_CAST(floor_strike AS DOUBLE) AS floor_strike,
         CASE WHEN result = 'yes' THEN 1 ELSE 0 END AS y_out
  FROM read_parquet('data/raw/markets_history/kalshi/kalshi_market/series=KXMLBKS/*.parquet', union_by_name=true)
  WHERE result IN ('yes', 'no') AND floor_strike IS NOT NULL
") |> as_tibble() |> mutate(
  ev_suf = sub("^KXMLBKS-", "", event_ticker),
  game_date = suppressWarnings(as.Date(substr(ev_suf, 1, 7), format = "%y%b%d")),
  name_key = norm_k(trimws(sub(":.*$", "", yes_sub_title))),
  strike = as.integer(ceiling(floor_strike))
) |> filter(!is.na(game_date), game_date >= as.Date("2026-07-01")) |>
  group_by(game_date, name_key) |> filter(n_distinct(event_ticker) == 1L) |> ungroup()

te_u <- te_df |> mutate(name_key = norm_k(sp_name)) |>
  group_by(game_date, name_key) |> filter(n_distinct(sp_mlbam) == 1L, n_distinct(game_pk) == 1L) |> ungroup()

k_pairs <- te_u |> inner_join(k_mkts, by = c("game_date", "name_key"), relationship = "many-to-many") |>
  select(game_pk, game_date, is_sep, sp_mlbam, inning, ts_chk, k_so_far,
         mu_m4, mu_pn_full, mu_pn_orth, mu_pn_geo,
         mu_m4_sep_glob, mu_m4_sep_inn, mu_m4_sep_bfhook, mu_pn_sep_bfhook, mu_pn_geo_sep_bf,
         ticker, strike, y_out)
DBI::dbWriteTable(con, "k_pairs56", k_pairs, overwrite = TRUE)

k_h2 <- DBI::dbGetQuery(con, "
  WITH raw_c AS (
    SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
      COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
      COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask,
      COALESCE(TRY_CAST(c.volume AS DOUBLE), 0.0) AS vol_20m
    FROM read_parquet('data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet', union_by_name=true) c
    INNER JOIN (SELECT DISTINCT ticker FROM k_pairs56) t ON c.ticker = t.ticker
  ),
  clean_c AS (SELECT * FROM raw_c WHERE yes_bid IS NOT NULL AND yes_ask IS NOT NULL AND yes_bid > 0 AND yes_ask < 1 AND yes_ask >= yes_bid),
  first_q AS (
    SELECT p.*, c.ts_c AS ts_q, c.yes_bid, c.yes_ask, c.vol_20m, (c.yes_ask - c.yes_bid) AS spread, 0.5*(c.yes_bid + c.yes_ask) AS mid,
      ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.sp_mlbam, p.inning, p.strike ORDER BY c.ts_c ASC) AS rn
    FROM k_pairs56 p INNER JOIN clean_c c ON p.ticker = c.ticker AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 300
  )
  SELECT * FROM first_q WHERE rn = 1
") |> as_tibble() |> mutate(
  game_date        = as.Date(game_date),
  p_m4             = mlbr::live_count_prop_prob(k_so_far, mu_m4, strike, overdispersion = alpha_m4),
  p_pn_full        = mlbr::live_count_prop_prob(k_so_far, mu_pn_full, strike, overdispersion = alpha_pn_full),
  p_pn_orth        = mlbr::live_count_prop_prob(k_so_far, mu_pn_orth, strike, overdispersion = alpha_pn_orth),
  p_pn_blend_prob  = (1.0 - w_star_prob) * p_m4 + w_star_prob * p_pn_full,
  p_pn_blend_lgt   = stats::plogis((1.0 - w_star_logit) * logit_fn(p_m4) + w_star_logit * logit_fn(p_pn_full)),
  p_pn_geo         = mlbr::live_count_prop_prob(k_so_far, mu_pn_geo, strike, overdispersion = alpha_pn_geo),
  p_m4_sep_glob    = mlbr::live_count_prop_prob(k_so_far, mu_m4_sep_glob, strike, overdispersion = alpha_m4),
  p_m4_sep_inn     = mlbr::live_count_prop_prob(k_so_far, mu_m4_sep_inn, strike, overdispersion = alpha_m4),
  p_m4_sep_bfhook  = mlbr::live_count_prop_prob(k_so_far, mu_m4_sep_bfhook, strike, overdispersion = alpha_m4),
  p_pn_geo_sep_bf  = mlbr::live_count_prop_prob(k_so_far, mu_pn_geo_sep_bf, strike, overdispersion = alpha_pn_geo),
  p_pn_prob_sep_bf = (1.0 - w_star_prob) * p_m4_sep_bfhook + w_star_prob * mlbr::live_count_prop_prob(k_so_far, mu_pn_sep_bfhook, strike, overdispersion = alpha_pn_full)
)

cat(sprintf("\nLocked 2026 H2 KXMLBKS Quotes: N = %d across %d games (Sep-Oct: N = %d across %d games)\n",
            nrow(k_h2), n_distinct(k_h2$game_pk),
            sum(k_h2$is_sep == 1L), n_distinct(k_h2$game_pk[k_h2$is_sep == 1L])))

boot_delta_ll <- function(df, col_a, col_b, B = 2000L, seed = 56L) {
  d <- ll_vec(df[[col_a]], df$y_out) - ll_vec(df[[col_b]], df$y_out)
  g_agg <- tibble(g = df$game_pk, d = d) |> group_by(g) |> summarise(s = sum(d), n = n(), .groups = "drop")
  pt <- sum(g_agg$s) / sum(g_agg$n)
  set.seed(seed); ng <- nrow(g_agg)
  bs <- replicate(B, { ix <- sample.int(ng, ng, replace = TRUE); sum(g_agg$s[ix]) / sum(g_agg$n[ix]) })
  c(point = pt, lo = unname(quantile(bs, 0.025)), hi = unname(quantile(bs, 0.975)))
}

run_replay_metrics <- function(df, p_col, tier_name = "T5", side_mode = "no_only", slip_c = 1.0, B = 2000L, seed = 56L) {
  cfg <- parse_cli_args(c("--tier", tier_name, "--kelly", "0.02", "--cap", "0.005",
                          "--max-daily-risk", "0.25", "--slippage-c", as.character(slip_c),
                          "--side", side_mode))
  inp <- df |> mutate(p_model = .data[[p_col]])
  sigs <- score_and_select_orders(inp, cfg)
  if (identical(side_mode, "no_only")) sigs <- sigs |> filter(side == "NO")
  if (nrow(sigs) == 0L) {
    return(tibble(n_orders = 0L, roi = NA_real_, roi_lo = NA_real_, roi_hi = NA_real_,
                  end_bankroll = 10000.0, max_dd = 0.0, calmar = NA_real_))
  }
  res <- size_and_settle_paper_orders(sigs, cfg)
  ord <- res$orders |> filter(contracts > 0L); dy <- res$daily
  g_pnl <- ord |> group_by(game_pk) |> summarise(st = sum(stake_usd), pn = sum(pnl_usd), .groups = "drop")
  set.seed(seed); ng <- nrow(g_pnl)
  bs_roi <- if (ng > 1L) replicate(B, { ix <- sample.int(ng, ng, replace = TRUE); sum(g_pnl$pn[ix]) / sum(g_pnl$st[ix]) }) else rep(NA_real_, B)
  tot_ret <- (tail(dy$eod_bankroll, 1L) - 10000.0) / 10000.0
  mdd <- min(dy$drawdown_pct, 0.0)
  tibble(
    n_orders = nrow(ord),
    roi = sum(ord$pnl_usd) / sum(ord$stake_usd),
    roi_lo = unname(quantile(bs_roi, 0.025, na.rm = TRUE)),
    roi_hi = unname(quantile(bs_roi, 0.975, na.rm = TRUE)),
    end_bankroll = tail(dy$eod_bankroll, 1L),
    max_dd = mdd,
    calmar = if (mdd < 0) tot_ret / abs(mdd) else NA_real_
  )
}

model_specs <- list(
  list(id = "M4_Base",            col = "p_m4",            track = "Baseline", desc = "Production M4 (whiff_post + next3_k_prior)"),
  list(id = "M4_PN_Full_Unreg",   col = "p_pn_full",       track = "TrackA",   desc = "EXP-055 Unregularized PitchNet Stage-2 NB"),
  list(id = "M4_PN_Orth",         col = "p_pn_orth",       track = "TrackA",   desc = "M4 + Orthogonalized PitchNet Residuals"),
  list(id = "M4_PN_Blend_Prob",   col = "p_pn_blend_prob", track = "TrackA",   desc = sprintf("H1-OOF Convex Prob Blend (w=%.2f)", w_star_prob)),
  list(id = "M4_PN_Blend_Logit",  col = "p_pn_blend_lgt",  track = "TrackA",   desc = sprintf("H1-OOF Log-Odds Blend (w=%.2f)", w_star_logit)),
  list(id = "M4_PN_GeoMean",      col = "p_pn_geo",        track = "TrackA",   desc = sprintf("H1-OOF Geometric-Mean NB Blend (w=%.2f)", w_star_geo)),
  list(id = "M4_SepCal_Global",   col = "p_m4_sep_glob",    track = "TrackB",   desc = "M4 + 2024-2025 Causal Global Sep Rem-K Shift"),
  list(id = "M4_SepCal_Inning",   col = "p_m4_sep_inn",     track = "TrackB",   desc = "M4 + 2024-2025 Causal Inning Sep Rem-K Shift"),
  list(id = "M4_SepCal_BFHook",   col = "p_m4_sep_bfhook",  track = "TrackB",   desc = "M4 + 2024-2025 Structural Stage-1 Hook/BF Sep Shift"),
  list(id = "M4_PN_Geo_SepBF",    col = "p_pn_geo_sep_bf",  track = "Combined", desc = "GeoMean PitchNet + Structural Stage-1 Hook/BF Sep Shift"),
  list(id = "M4_PN_Prob_SepBF",   col = "p_pn_prob_sep_bf", track = "Combined", desc = "ProbBlend PitchNet + Structural Stage-1 Hook/BF Sep Shift")
)

eval_slice <- function(df_slice, slice_name) {
  lapply(model_specs, function(sp) {
    p_vec <- df_slice[[sp$col]]
    dl <- if (sp$id == "M4_Base") c(point = 0, lo = 0, hi = 0) else boot_delta_ll(df_slice, sp$col, "p_m4")
    r5 <- run_replay_metrics(df_slice, sp$col, "T5", "no_only", 1.0)
    r6 <- run_replay_metrics(df_slice, sp$col, "T6", "no_only", 1.0)
    tibble(
      slice = slice_name, model_id = sp$id, track = sp$track, desc = sp$desc,
      n_quotes = nrow(df_slice), n_games = n_distinct(df_slice$game_pk),
      brier = mean((p_vec - df_slice$y_out)^2),
      logloss = mean(ll_vec(p_vec, df_slice$y_out)),
      bias_pp = mean(p_vec - df_slice$y_out) * 100.0,
      delta_ll_bps = dl["point"] * 1e4,
      delta_ll_lo_bps = dl["lo"] * 1e4,
      delta_ll_hi_bps = dl["hi"] * 1e4,
      t5_orders = r5$n_orders, t5_roi = r5$roi, t5_lo = r5$roi_lo, t5_hi = r5$roi_hi,
      t5_bankroll = r5$end_bankroll, t5_maxdd = r5$max_dd, t5_calmar = r5$calmar,
      t6_orders = r6$n_orders, t6_roi = r6$roi, t6_bankroll = r6$end_bankroll, t6_maxdd = r6$max_dd, t6_calmar = r6$calmar
    )
  }) |> bind_rows()
}

res_all <- eval_slice(k_h2, "Full_H2")
res_sep <- eval_slice(k_h2 |> filter(is_sep == 1L), "Sep_Oct_2026")
res_df  <- bind_rows(res_all, res_sep)
write_parquet(res_df, "data/gold/exp056_locked_h2_ablation_and_sep_regime.parquet")

cat("\n=== FULL LOCKED H2 (N = 50,710 quotes, 1,158 games) ===\n")
print(res_all |> select(model_id, logloss, delta_ll_bps, delta_ll_lo_bps, delta_ll_hi_bps, bias_pp, t5_roi, t5_bankroll, t5_calmar, t6_roi), n = 20, width = 160)

cat("\n=== LOCKED SEP-OCT 2026 REGIME SLICE ===\n")
print(res_sep |> select(model_id, logloss, delta_ll_bps, delta_ll_lo_bps, delta_ll_hi_bps, bias_pp, t5_roi, t5_bankroll), n = 20, width = 160)

# ==============================================================================
# DARK CYBER 4-ASSET FIGURES (fig56_1 & fig56_2)
# ==============================================================================
fig1_df <- res_all |>
  filter(model_id != "M4_Base") |>
  mutate(sig = ifelse(delta_ll_hi_bps < 0, "Significant Improvement (CI < 0)",
               ifelse(delta_ll_bps < 0, "Directional Improvement", "Degradation")))

p1 <- ggplot(fig1_df, aes(x = reorder(model_id, -delta_ll_bps), y = delta_ll_bps, color = sig)) +
  geom_hline(yintercept = 0, color = "#8B949E", linetype = "dashed") +
  geom_errorbar(aes(ymin = delta_ll_lo_bps, ymax = delta_ll_hi_bps), width = 0.25, linewidth = 0.8) +
  geom_point(size = 3.2) +
  coord_flip() +
  scale_color_manual(values = c("Significant Improvement (CI < 0)" = "#39D353",
                                "Directional Improvement" = "#58A6FF",
                                "Degradation" = "#F85149")) +
  labs(title = "EXP-056: Locked 2026 H2 Delta LogLoss vs Production M4 (N = 50,710 Quotes, 1,158 Games)",
       subtitle = sprintf("Track A (H1-OOF w_prob=%.2f, w_geo=%.2f) + Track B (2024-2025 Causal Sep Hook Shift) | 95%% Game-Clustered Bootstrap CI", w_star_prob, w_star_geo),
       x = NULL, y = "Delta LogLoss vs M4_Base (bps, negative = better)", color = "OOS Verdict") +
  theme_minimal(base_size = 11.5) +
  theme(plot.background = element_rect(fill = "#0D1117", color = NA),
        panel.background = element_rect(fill = "#0D1117", color = NA),
        panel.grid.major = element_line(color = "#21262D"), panel.grid.minor = element_blank(),
        text = element_text(color = "#E6EDF3"), axis.text = element_text(color = "#C9D1D9"),
        legend.position = "bottom", legend.background = element_rect(fill = "#0D1117", color = NA))

ggsave("site/figures/fig56_1_pitchnet_h1_oof_blend_and_h2_transfer.png", p1, width = 10.5, height = 6.2, dpi = 300, bg = "#0D1117")
saveRDS(p1, "site/figures/fig56_1_pitchnet_h1_oof_blend_and_h2_transfer.rds")
write_parquet(fig1_df, "site/figures/fig56_1_pitchnet_h1_oof_blend_and_h2_transfer.parquet")

ply1 <- plot_ly(fig1_df, y = ~reorder(model_id, -delta_ll_bps), x = ~delta_ll_bps,
                color = ~sig, colors = c("Significant Improvement (CI < 0)" = "#39D353", "Directional Improvement" = "#58A6FF", "Degradation" = "#F85149"),
                type = "scatter", mode = "markers",
                error_x = list(type = "data", symmetric = FALSE,
                               array = ~(delta_ll_hi_bps - delta_ll_bps),
                               arrayminus = ~(delta_ll_bps - delta_ll_lo_bps)),
                text = ~sprintf("%s<br>Delta LL: %+.2f bps [%+.2f, %+.2f]<br>T5 ROI: %+.2f%% ($%s)",
                                model_id, delta_ll_bps, delta_ll_lo_bps, delta_ll_hi_bps, t5_roi*100, format(round(t5_bankroll), big.mark=",")),
                hoverinfo = "text") |>
  layout(title = list(text = "EXP-056: Locked 2026 H2 Delta LogLoss vs M4_Base", font = list(color = "#E6EDF3")),
         paper_bgcolor = "#0D1117", plot_bgcolor = "#0D1117",
         xaxis = list(title = "Delta LogLoss vs M4_Base (bps)", color = "#C9D1D9", gridcolor = "#21262D", zerolinecolor = "#8B949E"),
         yaxis = list(title = "", color = "#C9D1D9", gridcolor = "#21262D"),
         legend = list(font = list(color = "#E6EDF3"), orientation = "h", y = -0.18))
htmlwidgets::saveWidget(ply1, "site/figures/fig56_1_pitchnet_h1_oof_blend_and_h2_transfer.html", selfcontained = TRUE)

fig2_df <- res_sep |>
  filter(model_id %in% c("M4_Base", "M4_SepCal_Global", "M4_SepCal_Inning", "M4_SepCal_BFHook", "M4_PN_GeoMean", "M4_PN_Prob_SepBF")) |>
  mutate(model_id = factor(model_id, levels = c("M4_Base", "M4_SepCal_Global", "M4_SepCal_Inning", "M4_SepCal_BFHook", "M4_PN_GeoMean", "M4_PN_Prob_SepBF")))

p2 <- ggplot(fig2_df, aes(x = model_id, y = bias_pp, fill = ifelse(abs(bias_pp) < 0.75, "Calibrated", "Over-Predicting"))) +
  geom_hline(yintercept = 0, color = "#8B949E", linetype = "dashed") +
  geom_col(width = 0.55) +
  geom_text(aes(label = sprintf("%+.2f pp\n(%+.1f bps)", bias_pp, delta_ll_bps)), vjust = -0.35, color = "#E6EDF3", size = 3.2) +
  scale_fill_manual(values = c("Calibrated" = "#39D353", "Over-Predicting" = "#F85149")) +
  labs(title = "EXP-056: 2026 Sep-Oct Regime Calibration Bias & Delta LogLoss (Pre-2026 Causal Hook-Hazard Shift)",
       subtitle = sprintf("2024-2025 Regular-Season Sep Shift: Hook Log-Odds %+.3f (z=%.1f), Rem-K Mult %.3fx (z=%.1f)",
                          b_hook_sep, summary(fit_hook_hist)$coefficients["is_sep", "z value"],
                          exp(b_k_sep), summary(fit_remk_glob)$coefficients["is_sep", "z value"]),
       x = NULL, y = "Locked Sep-Oct Calibration Bias: mean(p - y) (pp)", fill = "Regime Calibration") +
  theme_minimal(base_size = 11.5) +
  theme(plot.background = element_rect(fill = "#0D1117", color = NA),
        panel.background = element_rect(fill = "#0D1117", color = NA),
        panel.grid.major = element_line(color = "#21262D"), panel.grid.minor = element_blank(),
        text = element_text(color = "#E6EDF3"), axis.text = element_text(color = "#C9D1D9"),
        axis.text.x = element_text(angle = 20, hjust = 1),
        legend.position = "bottom", legend.background = element_rect(fill = "#0D1117", color = NA))

ggsave("site/figures/fig56_2_september_hook_hazard_and_regime_calibration.png", p2, width = 10.5, height = 6.0, dpi = 300, bg = "#0D1117")
saveRDS(p2, "site/figures/fig56_2_september_hook_hazard_and_regime_calibration.rds")
write_parquet(fig2_df, "site/figures/fig56_2_september_hook_hazard_and_regime_calibration.parquet")

ply2 <- plot_ly(fig2_df, x = ~model_id, y = ~bias_pp,
                color = ~ifelse(abs(bias_pp) < 0.75, "Calibrated", "Over-Predicting"),
                colors = c("Calibrated" = "#39D353", "Over-Predicting" = "#F85149"),
                type = "bar",
                text = ~sprintf("%s<br>Sep-Oct Bias: %+.2f pp<br>Delta LL: %+.2f bps [%+.2f, %+.2f]",
                                model_id, bias_pp, delta_ll_bps, delta_ll_lo_bps, delta_ll_hi_bps),
                hoverinfo = "text") |>
  layout(title = list(text = "EXP-056: 2026 Sep-Oct Calibration Bias & Delta LogLoss", font = list(color = "#E6EDF3")),
         paper_bgcolor = "#0D1117", plot_bgcolor = "#0D1117",
         xaxis = list(title = "", color = "#C9D1D9", gridcolor = "#21262D"),
         yaxis = list(title = "Calibration Bias (pp)", color = "#C9D1D9", gridcolor = "#21262D", zerolinecolor = "#8B949E"),
         legend = list(font = list(color = "#E6EDF3"), orientation = "h", y = -0.22))
htmlwidgets::saveWidget(ply2, "site/figures/fig56_2_september_hook_hazard_and_regime_calibration.html", selfcontained = TRUE)

cat("\n=== EXP-056 COMPLETE ===\n")
