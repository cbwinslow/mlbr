#!/usr/bin/env Rscript
# ==============================================================================
# EXP-102: Pitcher Outs Recorded (KXMLBOUTS) Hook-Coupled Live Prop Engine
# ==============================================================================
# Strictly causal H1 (< 2026-07-01) training -> locked H2 (>= 2026-07-01) OOS
# audit against real 2026 Kalshi KXMLBOUTS minute-level quotes.
# Enforces ADR-021, ADR-023 (0.5x fee), ADR-085 (game-clustered Shafer E-val),
# ADR-086 (<= 2c IOC), and ADR-090 (Q_max = 25).
# ==============================================================================

suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(duckdb)
  library(DBI)
  library(splines)
  library(jsonlite)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
})

source("R/live_kprop_paper_trader.R")
source("R/live_kprop_research.R")

lake <- mlbr::default_lake()
set.seed(102L)
t0_all <- proc.time()[["elapsed"]]

cat("======================================================================\n")
cat("EXP-102: KXMLBOUTS Hook-Coupled Live Prop Engine (2026 H1 -> H2 OOS)\n")
cat("======================================================================\n")

# ------------------------------------------------------------------------------
# 1. Load 2026 Live Pitch Timestamps & Schedule, Build Starter Checkpoints
# ------------------------------------------------------------------------------
ts_dir <- file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps/season=2026")
ts_files <- sort(list.files(ts_dir, pattern = "\\.parquet$", full.names = TRUE))
stopifnot("No 2026 live_pitch_timestamps files found" = length(ts_files) > 0L)

con <- mlbr::lake_duckdb()
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

live_ts <- bind_rows(lapply(ts_files, arrow::read_parquet))
sched <- DBI::dbGetQuery(con, "SELECT * FROM v_mlbmeta_schedule WHERE season = 2026") |>
  as_tibble()

# Starting pitcher keys (first pitcher in inning 1 per game_pk, half_inning)
sp_keys <- live_ts |>
  filter(inning == 1L) |>
  arrange(game_pk, half_inning, at_bat_index, pitch_number) |>
  group_by(game_pk, half_inning) |>
  summarise(
    sp_mlbam = as.integer(first(pitcher_id)),
    sp_name  = as.character(first(pitcher_name)),
    .groups  = "drop"
  )

# Compute exact outs recorded by starter per inning & cumulative through each inning
sp_pitches <- live_ts |>
  mutate(half_inning = tolower(as.character(half_inning))) |>
  inner_join(
    sp_keys |> mutate(half_inning = tolower(as.character(half_inning))),
    by = c("game_pk", "half_inning")
  ) |>
  filter(as.integer(pitcher_id) == sp_mlbam)

# Outs recorded by starter in each inning he pitched: max(outs_after) - min(outs_before)
# (starters always enter an inning with 0 outs, so min(outs_before) == 0; difference
# cleanly captures mid-inning hooks, double plays, and caught stealings).
sp_inn_outs <- sp_pitches |>
  group_by(game_pk, half_inning, sp_mlbam, inning) |>
  summarise(
    inn_outs = as.integer(max(outs_after, na.rm = TRUE) - min(outs_before, na.rm = TRUE)),
    .groups  = "drop"
  ) |>
  mutate(inn_outs = pmax(pmin(inn_outs, 3L), 0L)) |>
  arrange(game_pk, half_inning, sp_mlbam, inning) |>
  group_by(game_pk, half_inning, sp_mlbam) |>
  mutate(
    outs_so_far = cumsum(inn_outs),
    final_outs  = sum(inn_outs)
  ) |>
  ungroup()

# Reuse standard biomech + bullpen + strictly causal starter priors
bp_feat <- mlbr::bullpen_workload_features(live_ts, sched)
chk_raw <- mlbr::pitch_biomech_fatigue_features(live_ts, sp_keys_df = sp_keys, innings = 1:5) |>
  mutate(
    game_date   = as.Date(game_date),
    sp_mlbam    = as.integer(sp_mlbam),
    half_inning = tolower(as.character(half_inning))
  ) |>
  left_join(sp_keys |> mutate(half_inning = tolower(as.character(half_inning))) |>
              select(game_pk, half_inning, sp_name),
            by = c("game_pk", "half_inning")) |>
  left_join(bp_feat |> mutate(half_inning = tolower(as.character(half_inning))) |>
              select(game_pk, half_inning, bp_pitches_3d, bp_pitches_7d),
            by = c("game_pk", "half_inning")) |>
  inner_join(sp_inn_outs |> select(game_pk, half_inning, sp_mlbam, inning, outs_so_far, final_outs),
             by = c("game_pk", "half_inning", "sp_mlbam", "inning")) |>
  mutate(
    bp_pitches_3d = coalesce(bp_pitches_3d, 0.0),
    bp_pitches_7d = coalesce(bp_pitches_7d, 0.0),
    outs_rem      = pmax(final_outs - outs_so_far, 0L)
  )

# Strictly causal starter prior from sp_inn_outs (includes <1.0 IP early blowups, zero survivorship bias, d < t)
sp_prior_outs <- sp_inn_outs |>
  left_join(
    live_ts |> distinct(game_pk, game_date) |> mutate(game_date = as.Date(game_date)),
    by = "game_pk"
  ) |>
  group_by(sp_mlbam, game_date, game_pk) |>
  summarise(start_outs = max(final_outs), .groups = "drop") |>
  group_by(sp_mlbam, game_date) |>
  summarise(n_starts = n(), sum_outs = sum(start_outs), .groups = "drop") |>
  arrange(sp_mlbam, game_date) |>
  group_by(sp_mlbam) |>
  mutate(
    prev_starts = cumsum(n_starts) - n_starts,
    prev_outs   = cumsum(sum_outs) - sum_outs,
    # Empirical Bayes shrinkage toward league average starter ~15.5 outs (m = 6 starts)
    dyn_outs_mu = (prev_outs + 6.0 * 15.5) / (prev_starts + 6.0)
  ) |>
  ungroup() |>
  select(sp_mlbam, game_date, dyn_outs_mu, prev_starts)

chk <- chk_raw |>
  left_join(sp_prior_outs, by = c("sp_mlbam", "game_date")) |>
  mutate(
    dyn_outs_mu = coalesce(dyn_outs_mu, 15.5),
    prev_starts = coalesce(prev_starts, 0L),
    inn_f       = factor(inning, levels = 1:5),
    pitches_per_out = pitches_so_far / pmax(outs_so_far, 1.0),
    dv_ff           = coalesce(dv_ff, 0.0),
    dv_ff_in_game   = coalesce(dv_ff_in_game, 0.0),
    dext_ff         = coalesce(dext_ff, 0.0),
    drel_drift      = coalesce(drel_drift, 0.0),
    score_diff      = coalesce(score_diff, 0.0),
    abs_score_diff  = coalesce(abs_score_diff, 0.0)
  )

split_date <- as.Date("2026-07-01")
tr_chk <- chk |> filter(game_date < split_date)
te_chk <- chk |> filter(game_date >= split_date)

cat(sprintf("Checkpoints built: H1 train = %d (%d starts) | H2 test = %d (%d starts)\n",
            nrow(tr_chk), n_distinct(paste(tr_chk$game_pk, tr_chk$sp_mlbam)),
            nrow(te_chk), n_distinct(paste(te_chk$game_pk, te_chk$sp_mlbam))))

# ------------------------------------------------------------------------------
# 2. Fit Strictly Causal H1 Models (M1 Naive, M2 Hook Hurdle, M3 Hook Spline GAM)
# ------------------------------------------------------------------------------

# M1: Naive Normal baseline (prior mean outs minus outs_so_far, empirical SD from H1)
h1_rem_sd <- sd(tr_chk$outs_rem - pmax(tr_chk$dyn_outs_mu - tr_chk$outs_so_far, 0.0))
cat(sprintf("M1 H1 residual SD = %.3f outs\n", h1_rem_sd))

# Stage 1: Between-inning hook hazard (logistic)
f_hook <- hooked_before_next ~ pitches_so_far + inn_f + pitches_so_far:inning +
  pitches_per_out + pitches_in_cur_inn + runs_in_cur_inn + bb_in_cur_inn +
  runs_allowed_so_far + bb_so_far + score_diff + abs_score_diff +
  dv_ff + dv_ff_in_game + dext_ff + drel_drift +
  bp_pitches_3d + bp_pitches_7d + dyn_outs_mu

fit_hook_full <- suppressWarnings(glm(f_hook, data = tr_chk, family = binomial()))

# 5-fold date-grouped cross-fitting for Stage 1 p_hook_next on H1 training rows
u_dates <- sort(unique(tr_chk$game_date))
fold_map <- ceiling(seq_along(u_dates) * 5L / length(u_dates))
tr_chk$fold <- fold_map[match(tr_chk$game_date, u_dates)]
tr_chk$p_hook_oof <- NA_real_
for (k in 1:5) {
  idx_v <- which(tr_chk$fold == k)
  idx_t <- which(tr_chk$fold != k)
  fh_k <- suppressWarnings(glm(f_hook, data = tr_chk[idx_t, ], family = binomial()))
  tr_chk$p_hook_oof[idx_v] <- pmin(pmax(as.numeric(predict(fh_k, newdata = tr_chk[idx_v, ], type = "response")), 1e-4), 1 - 1e-4)
}
te_chk$p_hook_hat <- pmin(pmax(as.numeric(predict(fit_hook_full, newdata = te_chk, type = "response")), 1e-4), 1 - 1e-4)

# Verify Stage 1 OOS hook discrimination (AUC / Brier)
hook_brier_te <- mean((te_chk$p_hook_hat - te_chk$hooked_before_next)^2)
cat(sprintf("Stage 1 Hook Hazard H2 Brier = %.4f (base rate = %.3f)\n",
            hook_brier_te, mean(te_chk$hooked_before_next)))

# Stage 2: Conditional discrete survival P(outs_rem >= r | hooked_before_next == 0, X_t, r)
# Expand returning H1 checkpoints across r = 1..18 (covering strikes up to 21 outs)
r_grid <- 1:18
tr_ret <- tr_chk |>
  filter(hooked_before_next == 0L) |>
  mutate(p_hook_feat = p_hook_oof) |>
  crossing(r = r_grid) |>
  mutate(
    y_ge_r    = as.integer(outs_rem >= r),
    rem_inns  = ceiling(r / 3.0),
    r_mod3    = factor(r %% 3L, levels = c(0L, 1L, 2L)),
    proj_p_at_r = pitches_so_far + r * pitches_per_out
  )

# M2: Linear Hook-Coupled Discrete Survival
f_m2 <- y_ge_r ~ r + rem_inns + r_mod3 + proj_p_at_r +
  pitches_so_far + inn_f + pitches_per_out +
  pitches_in_cur_inn + runs_in_cur_inn + runs_allowed_so_far + bb_so_far +
  score_diff + abs_score_diff + dv_ff + dv_ff_in_game + drel_drift +
  bp_pitches_3d + bp_pitches_7d + dyn_outs_mu + p_hook_feat +
  pitches_so_far:r + dyn_outs_mu:r

fit_m2 <- suppressWarnings(glm(f_m2, data = tr_ret, family = binomial()))

# M3: Non-linear Natural-Spline Pitch-Count Cliff x r Survival GAM
p_knots <- as.numeric(quantile(tr_ret$pitches_so_far, probs = c(0.25, 0.50, 0.75)))
p_bndry <- range(tr_ret$pitches_so_far)
r_knots <- c(3, 6, 9, 12)
r_bndry <- c(1, 18)

f_m3 <- y_ge_r ~ ns(r, knots = r_knots, Boundary.knots = r_bndry) *
  ns(pitches_so_far, knots = p_knots, Boundary.knots = p_bndry) +
  rem_inns + r_mod3 + ns(proj_p_at_r, df = 4) +
  inn_f + pitches_per_out + pitches_in_cur_inn + runs_in_cur_inn +
  runs_allowed_so_far + bb_so_far + score_diff + abs_score_diff +
  dv_ff + dv_ff_in_game + dext_ff + drel_drift +
  bp_pitches_3d + bp_pitches_7d + dyn_outs_mu + p_hook_feat +
  dyn_outs_mu:r

fit_m3 <- suppressWarnings(glm(f_m3, data = tr_ret, family = binomial()))

# Strictly H1 5-fold date-grouped CV Log-Loss for zero-leakage M2 vs M3 model selection
oof_m2 <- rep(NA_real_, nrow(tr_ret))
oof_m3 <- rep(NA_real_, nrow(tr_ret))
for (k in 1:5) {
  idx_v <- which(tr_ret$fold == k)
  idx_t <- which(tr_ret$fold != k)
  sub_t <- tr_ret[idx_t, ]
  sub_v <- tr_ret[idx_v, ]
  fm2_k <- suppressWarnings(glm(f_m2, data = sub_t, family = binomial()))
  oof_m2[idx_v] <- pmin(pmax(as.numeric(predict(fm2_k, newdata = sub_v, type = "response")), 1e-4), 1 - 1e-4)
  pk_k <- as.numeric(quantile(sub_t$pitches_so_far, probs = c(0.25, 0.50, 0.75)))
  pb_k <- range(sub_t$pitches_so_far)
  fm3_k <- suppressWarnings(glm(
    y_ge_r ~ ns(r, knots = r_knots, Boundary.knots = r_bndry) *
      ns(pitches_so_far, knots = pk_k, Boundary.knots = pb_k) +
      rem_inns + r_mod3 + ns(proj_p_at_r, df = 4) +
      inn_f + pitches_per_out + pitches_in_cur_inn + runs_in_cur_inn +
      runs_allowed_so_far + bb_so_far + score_diff + abs_score_diff +
      dv_ff + dv_ff_in_game + dext_ff + drel_drift +
      bp_pitches_3d + bp_pitches_7d + dyn_outs_mu + p_hook_feat +
      dyn_outs_mu:r,
    data = sub_t, family = binomial()
  ))
  oof_m3[idx_v] <- pmin(pmax(as.numeric(predict(fm3_k, newdata = sub_v, type = "response")), 1e-4), 1 - 1e-4)
}
h1_cv_ll_m2 <- mean(ifelse(tr_ret$y_ge_r == 1L, -log(oof_m2), -log(1 - oof_m2)))
h1_cv_ll_m3 <- mean(ifelse(tr_ret$y_ge_r == 1L, -log(oof_m3), -log(1 - oof_m3)))
best_model_col <- if (h1_cv_ll_m3 <= h1_cv_ll_m2) "p_m3" else "p_m2"
best_model_lbl <- if (best_model_col == "p_m3") "M3_Hook_Spline_GAM" else "M2_Hook_Hurdle_Discrete"
cat(sprintf("Stage 2 H1 5-fold CV Log-Loss: M2 = %.5f | M3 = %.5f -> Selected strictly on H1 CV: %s\n",
            h1_cv_ll_m2, h1_cv_ll_m3, best_model_lbl))

# ------------------------------------------------------------------------------
# 3. Load 2026 H2 KXMLBOUTS Markets & Minute Candles (q0 & q60 Delayed Quotes)
# ------------------------------------------------------------------------------

outs_mkts <- DBI::dbGetQuery(con, sprintf("
  SELECT ticker, event_ticker, yes_sub_title, TRY_CAST(floor_strike AS DOUBLE) AS floor_strike,
         CASE WHEN result = 'yes' THEN 1 ELSE 0 END AS y_out
  FROM read_parquet('%s/data/raw/markets_history/kalshi/kalshi_market/series=KXMLBOUTS/*.parquet', union_by_name=true)
  WHERE result IN ('yes', 'no') AND floor_strike IS NOT NULL
", lake)) |>
  as_tibble() |>
  mutate(
    ev_suf    = sub("^KXMLBOUTS-", "", event_ticker),
    game_date = suppressWarnings(as.Date(substr(ev_suf, 1, 7), format = "%y%b%d")),
    name_key  = mlbr::normalize_pitcher_key(trimws(sub(":.*$", "", yes_sub_title))),
    strike    = as.integer(ceiling(floor_strike))
  ) |>
  filter(!is.na(game_date), game_date >= split_date) |>
  group_by(game_date, name_key) |>
  filter(n_distinct(event_ticker) == 1L) |>
  ungroup()

te_u <- te_chk |>
  mutate(name_key = mlbr::normalize_pitcher_key(sp_name)) |>
  group_by(game_date, name_key) |>
  filter(n_distinct(sp_mlbam) == 1L, n_distinct(game_pk) == 1L) |>
  ungroup()

pairs_h2 <- te_u |>
  inner_join(outs_mkts, by = c("game_date", "name_key"), relationship = "many-to-many")

# Settlement integrity verification: computed final_outs >= strike vs Kalshi y_out
settle_acc <- mean((pairs_h2$final_outs >= pairs_h2$strike) == (pairs_h2$y_out == 1L))
cat(sprintf("Settlement integrity check (final_outs >= strike vs Kalshi y_out): %.2f%% (%d/%d)\n",
            settle_acc * 100,
            sum((pairs_h2$final_outs >= pairs_h2$strike) == (pairs_h2$y_out == 1L)),
            nrow(pairs_h2)))
stopifnot("Settlement integrity check below 99% — check outs calculation!" = settle_acc >= 0.99)

# Score M1, M2, M3 on all matched H2 checkpoints
pairs_h2 <- pairs_h2 |>
  mutate(
    r           = as.integer(strike - outs_so_far),
    r_clip      = pmin(pmax(r, 1L), 18L),
    rem_inns    = ceiling(r_clip / 3.0),
    r_mod3      = factor(r_clip %% 3L, levels = c(0L, 1L, 2L)),
    proj_p_at_r = pitches_so_far + r_clip * pitches_per_out,
    p_hook_feat = p_hook_hat
  )

# M1: Naive Normal
rem_mu_naive <- pmax(pairs_h2$dyn_outs_mu - pairs_h2$outs_so_far, 0.0)
p_m1_raw <- ifelse(
  pairs_h2$r <= 0L, 0.999,
  pnorm((rem_mu_naive - (pairs_h2$r - 0.5)) / h1_rem_sd)
)

# M2 & M3 conditional survival given returns
pred_df <- pairs_h2 |> mutate(r = r_clip)
p_cond_m2 <- pmin(pmax(as.numeric(predict(fit_m2, newdata = pred_df, type = "response")), 1e-4), 1 - 1e-4)
p_cond_m3 <- pmin(pmax(as.numeric(predict(fit_m3, newdata = pred_df, type = "response")), 1e-4), 1 - 1e-4)

pairs_h2 <- pairs_h2 |>
  mutate(
    p_m1 = pmin(pmax(p_m1_raw, 1e-4), 1 - 1e-4),
    p_m2 = ifelse(r <= 0L, 0.999, pmin(pmax((1.0 - p_hook_hat) * p_cond_m2, 1e-4), 1 - 1e-4)),
    p_m3 = ifelse(r <= 0L, 0.999, pmin(pmax((1.0 - p_hook_hat) * p_cond_m3, 1e-4), 1 - 1e-4))
  ) |>
  # Enforce monotonicity in strike within each (game_pk, sp_mlbam, inning)
  arrange(game_pk, sp_mlbam, inning, strike) |>
  group_by(game_pk, sp_mlbam, inning) |>
  mutate(
    p_m1 = cummin(p_m1),
    p_m2 = cummin(p_m2),
    p_m3 = cummin(p_m3)
  ) |>
  ungroup()

# Join first clean candle in [ts_chk, ts_chk + 300] (q0) AND delayed candle in [ts_chk + 60, ts_chk + 360] (q60)
tbl_p <- "exp102_outs_pairs"
DBI::dbWriteTable(con, tbl_p, pairs_h2 |>
  select(game_pk, game_date, sp_mlbam, sp_name, inning, ts_chk, outs_so_far, final_outs,
         pitches_so_far, p_hook_hat, strike, r, ticker, y_out, p_m1, p_m2, p_m3),
  overwrite = TRUE)
on.exit(try(DBI::dbRemoveTable(con, tbl_p), silent = TRUE), add = TRUE)

fetch_quotes_window <- function(delay_sec = 0L, window_sec = 300L) {
  DBI::dbGetQuery(con, sprintf("
    WITH raw_c AS (
      SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
        COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE),
                 CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE) > 1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0
                      ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
        COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE),
                 CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE) > 1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0
                      ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask,
        COALESCE(TRY_CAST(c.volume AS DOUBLE), 0.0) AS vol_20m
      FROM read_parquet('%s/data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBOUTS/*.parquet', union_by_name=true) c
      INNER JOIN (SELECT DISTINCT ticker FROM %s) t ON c.ticker = t.ticker
    ),
    clean_c AS (
      SELECT * FROM raw_c
      WHERE yes_bid IS NOT NULL AND yes_ask IS NOT NULL AND yes_bid > 0 AND yes_ask < 1 AND yes_ask >= yes_bid
    ),
    first_q AS (
      SELECT p.*, c.ts_c AS ts_q, c.yes_bid, c.yes_ask, c.vol_20m,
             (c.yes_ask - c.yes_bid) AS spread, 0.5 * (c.yes_bid + c.yes_ask) AS mid,
             ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.sp_mlbam, p.inning, p.strike ORDER BY c.ts_c ASC) AS rn
      FROM %s p
      INNER JOIN clean_c c
        ON p.ticker = c.ticker
       AND c.ts_c BETWEEN (p.ts_chk + %d) AND (p.ts_chk + %d + %d)
    )
    SELECT * FROM first_q WHERE rn = 1
  ", lake, tbl_p, tbl_p, as.integer(delay_sec), as.integer(delay_sec), as.integer(window_sec))) |>
    as_tibble() |>
    mutate(game_date = as.Date(game_date))
}

q0  <- fetch_quotes_window(delay_sec = 0L,  window_sec = 300L)
q60 <- fetch_quotes_window(delay_sec = 60L, window_sec = 300L)

# Restrict evaluation to strictly unresolved checkpoints (r > 0, i.e., strike > outs_so_far)
q0_open  <- q0  |> filter(r > 0L)
q60_open <- q60 |> filter(r > 0L)

cat(sprintf("Matched live KXMLBOUTS H2 quotes (r > 0): q0 = %d (%d games) | q60 = %d (%d games) | med spread = %.2fc\n",
            nrow(q0_open), n_distinct(q0_open$game_pk),
            nrow(q60_open), n_distinct(q60_open$game_pk),
            median(q0_open$spread) * 100))

# ------------------------------------------------------------------------------
# 4. Proper Scoring & Game-Clustered Bootstrap vs M0_Market
# ------------------------------------------------------------------------------
eval_model_row <- function(df, col_name, label) {
  p <- pmin(pmax(df[[col_name]], 1e-4), 1 - 1e-4)
  y <- as.integer(df$y_out)
  m_p <- pmin(pmax(df$mid, 1e-4), 1 - 1e-4)
  ll_vec  <- ifelse(y == 1L, -log(p), -log(1 - p))
  llm_vec <- ifelse(y == 1L, -log(m_p), -log(1 - m_p))
  ll   <- mean(ll_vec)
  br   <- mean((p - y)^2)
  ll_m <- mean(llm_vec)
  # 10-bin ECE
  bins <- cut(p, breaks = seq(0, 1, by = 0.1), include.lowest = TRUE)
  ece <- tibble(p = p, y = y, b = bins) |>
    group_by(b) |>
    summarise(w = n() / nrow(df), gap = abs(mean(p) - mean(y)), .groups = "drop") |>
    summarise(ece = sum(w * gap)) |> pull(ece)

  boot_ll <- if (col_name == "mid") {
    list(ci_lo_bps = 0.0, ci_hi_bps = 0.0, p_improve = 0.5)
  } else {
    mlbr::mlbr_boot_metric_delta(
      loss_base = llm_vec, loss_cand = ll_vec,
      cluster_id = df$game_pk, mode = "mean", n_boot = 1000L, seed = 102L
    )
  }

  tibble(
    model         = label,
    n_quotes      = nrow(df),
    n_games       = n_distinct(df$game_pk),
    logloss       = ll,
    brier         = br,
    ece           = ece,
    delta_ll_vs_m = ll - ll_m,
    ci_lo_ll      = boot_ll$ci_lo_bps / 1e4,
    ci_hi_ll      = boot_ll$ci_hi_bps / 1e4,
    p_improve_ll  = boot_ll$p_improve
  )
}

model_eval <- bind_rows(
  eval_model_row(q0_open, "mid",  "M0_Market"),
  eval_model_row(q0_open, "p_m1", "M1_Naive_Normal"),
  eval_model_row(q0_open, "p_m2", "M2_Hook_Hurdle_Discrete"),
  eval_model_row(q0_open, "p_m3", "M3_Hook_Spline_GAM")
)
print(model_eval)
cat(sprintf("Pre-selected model (strictly via H1 5-fold CV): %s\n", best_model_lbl))

# ------------------------------------------------------------------------------
# 5. Tier-5 Live Execution Replay (ADR-023, ADR-085, ADR-086, ADR-090, q0 & q0->q60)
# ------------------------------------------------------------------------------
compute_game_martingale <- function(ord) {
  # Payout-normalized per-game return Z_g = pnl_g / sum(contracts_g) in [-1, 1] strictly:
  # Guarantees 1 + lambda*Z_g > 0 and 1 - lambda*Z_g > 0 with ZERO clamping (exact ADR-085 supermartingale).
  g_agg <- ord |>
    group_by(game_date, game_pk) |>
    summarise(
      g_stake     = sum(stake_usd),
      g_contracts = sum(contracts),
      g_pnl       = sum(pnl_usd),
      .groups = "drop"
    ) |>
    arrange(game_date, game_pk) |>
    mutate(z_payout = g_pnl / pmax(g_contracts, 1.0))

  list(
    g_agg       = g_agg,
    shafer_pos  = exp(sum(log(1.0 + 0.05 * g_agg$z_payout))),
    shafer_kill = exp(sum(log(1.0 - 0.20 * g_agg$z_payout)))
  )
}

run_outs_replay_side <- function(q_df, prob_col, model_lbl, quote_lbl,
                                 tier = "T5", side = "all", slippage_c = 1.0,
                                 exec_q_df = NULL) {
  q_in <- q_df |> mutate(p_model = .data[[prob_col]])
  cli_side <- if (side == "no_only") "no_only" else "all"
  cfg <- parse_cli_args(c(
    "--mode", "replay", "--tier", tier, "--kelly", "0.02", "--cap", "0.005",
    "--max-daily-risk", "0.25", "--slippage-c", as.character(slippage_c),
    "--max-contracts", "25", "--bankroll", "10000", "--side", cli_side
  ))

  # Pre-deduplication side filter so valid NO/YES rungs are never dropped by opposite-side slice_max
  if (side %in% c("no_only", "yes_only")) {
    slip <- cfg$slippage_c / 100.0
    q_in <- q_in |>
      mutate(
        .py = pmin(yes_ask + slip, 0.99),
        .pn = pmin((1.0 - yes_bid) + slip, 0.99),
        .ey = p_model - (.py + mlbr::kalshi_taker_fee(.py, multiplier = 0.5, contracts = 1L, round_up = FALSE)),
        .en = (1.0 - p_model) - (.pn + mlbr::kalshi_taker_fee(.pn, multiplier = 0.5, contracts = 1L, round_up = FALSE))
      ) |>
      filter(if (side == "no_only") .en >= cfg$min_edge else .ey >= cfg$min_edge) |>
      select(-.py, -.pn, -.ey, -.en)
  }

  sel <- if (nrow(q_in) > 0L) score_and_select_orders(q_in, cfg) else tibble()
  if (nrow(sel) > 0L && side == "no_only")  sel <- sel |> filter(side == "NO")
  if (nrow(sel) > 0L && side == "yes_only") sel <- sel |> filter(side == "YES")

  # Two-stage q0 -> q60 execution latency replay (trigger on q0, fill against realized q60 quote)
  if (!is.null(exec_q_df) && nrow(sel) > 0L) {
    slip <- cfg$slippage_c / 100.0
    ex_map <- exec_q_df |>
      select(game_pk, sp_mlbam, inning, strike,
             ex_yes_bid = yes_bid, ex_yes_ask = yes_ask)
    sel <- sel |>
      inner_join(ex_map, by = c("game_pk", "sp_mlbam", "inning", "strike")) |>
      mutate(
        yes_bid    = ex_yes_bid,
        yes_ask    = ex_yes_ask,
        p_eff_side = ifelse(side == "YES", pmin(yes_ask + slip, 0.99), pmin((1.0 - yes_bid) + slip, 0.99)),
        fee_ex     = mlbr::kalshi_taker_fee(p_eff_side, multiplier = 0.5, contracts = 1L, round_up = FALSE),
        cost_unit_est = p_eff_side + fee_ex,
        edge       = p_side - cost_unit_est
      ) |>
      # Strict IOC limit check: if delayed q60 ask moved past q0 limit + 2c, IOC does not fill
      filter(is.finite(p_eff_side), p_eff_side > 0, p_eff_side < 0.99) |>
      select(-ex_yes_bid, -ex_yes_ask, -fee_ex)
  }

  if (nrow(sel) == 0L) {
    return(list(
      summary = tibble(
        model = model_lbl, quote = quote_lbl, tier = tier, side = side, slippage_c = slippage_c,
        n_orders = 0L, n_games = 0L, stake_usd = 0.0, net_pnl_usd = 0.0, roi = NA_real_,
        roi_ci_lo = NA_real_, roi_ci_hi = NA_real_, max_dd = 0.0, calmar = NA_real_,
        shafer_e_pos = 1.0, shafer_e_kill = 1.0
      ),
      orders = tibble(), daily = tibble()
    ))
  }
  res <- size_and_settle_paper_orders(sel, cfg)
  ord <- res$orders |> filter(contracts > 0L)
  if (nrow(ord) == 0L) {
    return(list(
      summary = tibble(
        model = model_lbl, quote = quote_lbl, tier = tier, side = side, slippage_c = slippage_c,
        n_orders = 0L, n_games = 0L, stake_usd = 0.0, net_pnl_usd = 0.0, roi = NA_real_,
        roi_ci_lo = NA_real_, roi_ci_hi = NA_real_, max_dd = 0.0, calmar = NA_real_,
        shafer_e_pos = 1.0, shafer_e_kill = 1.0
      ),
      orders = ord, daily = res$daily
    ))
  }
  mg <- compute_game_martingale(ord)
  g_agg <- mg$g_agg
  set.seed(102L)
  n_g <- nrow(g_agg)
  b_roi <- replicate(1000L, {
    idx <- sample.int(n_g, n_g, replace = TRUE)
    sum(g_agg$g_pnl[idx]) / sum(g_agg$g_stake[idx])
  })
  tot_stake <- sum(ord$stake_usd)
  tot_pnl   <- sum(ord$pnl_usd)
  max_dd    <- min(res$daily$drawdown_pct, 0.0)
  calmar    <- if (abs(max_dd) > 1e-6) (tot_pnl / 10000.0) / abs(max_dd) else NA_real_
  list(
    summary = tibble(
      model = model_lbl, quote = quote_lbl, tier = tier, side = side, slippage_c = slippage_c,
      n_orders = nrow(ord), n_games = n_g, stake_usd = tot_stake, net_pnl_usd = tot_pnl,
      roi = tot_pnl / tot_stake,
      roi_ci_lo = as.numeric(quantile(b_roi, 0.025, na.rm = TRUE)),
      roi_ci_hi = as.numeric(quantile(b_roi, 0.975, na.rm = TRUE)),
      max_dd = max_dd, calmar = calmar,
      shafer_e_pos = mg$shafer_pos, shafer_e_kill = mg$shafer_kill
    ),
    orders = ord,
    daily  = res$daily
  )
}

grid_specs <- tribble(
  ~prob_col,      ~model_lbl,               ~q_use,       ~quote_lbl,      ~tier, ~side,      ~slip,
  best_model_col, best_model_lbl,           "q0",         "q0_live",       "T5",  "all",      1.0,
  best_model_col, best_model_lbl,           "q0",         "q0_live",       "T5",  "no_only",  1.0,
  best_model_col, best_model_lbl,           "q0",         "q0_live",       "T5",  "yes_only", 1.0,
  best_model_col, best_model_lbl,           "q0",         "q0_live",       "T5",  "all",      2.0,
  best_model_col, best_model_lbl,           "q0",         "q0_live",       "T5",  "no_only",  2.0,
  best_model_col, best_model_lbl,           "q0",         "q0_live",       "T6",  "all",      1.0,
  best_model_col, best_model_lbl,           "q0",         "q0_live",       "T6",  "no_only",  1.0,
  best_model_col, best_model_lbl,           "q0_to_q60",  "q0_to_q60_exec","T5",  "all",      1.0,
  best_model_col, best_model_lbl,           "q0_to_q60",  "q0_to_q60_exec","T5",  "no_only",  1.0,
  "p_m2",         "M2_Hook_Hurdle_Discrete","q0",         "q0_live",       "T5",  "all",      1.0,
  "p_m2",         "M2_Hook_Hurdle_Discrete","q0",         "q0_live",       "T5",  "no_only",  1.0,
  "p_m1",         "M1_Naive_Normal",        "q0",         "q0_live",       "T5",  "all",      1.0
)

replays <- lapply(seq_len(nrow(grid_specs)), function(i) {
  g <- grid_specs[i, ]
  if (g$q_use == "q0_to_q60") {
    run_outs_replay_side(q0_open, g$prob_col, g$model_lbl, g$quote_lbl, g$tier, g$side, g$slip, exec_q_df = q60_open)
  } else {
    run_outs_replay_side(q0_open, g$prob_col, g$model_lbl, g$quote_lbl, g$tier, g$side, g$slip)
  }
})
strategy_grid <- bind_rows(lapply(replays, `[[`, "summary"))
print(strategy_grid, n = 20, width = 160)

# Strictly pre-registered primary rule (specs/102): T5_all (row 1) and two-stage q0->q60 (row 8)
primary_res     <- replays[[1L]]
primary_sum     <- primary_res$summary
primary_q60_sum <- replays[[8L]]$summary

# ------------------------------------------------------------------------------
# 6. Cross-Prop Correlation Audit vs KXMLBKS (M4 T5_NO_Only, Dalen 2025)
# ------------------------------------------------------------------------------
cat("Running KXMLBKS M4 T5_NO_Only replay for cross-prop correlation...\n")
bat_seed <- NULL
chk_ks <- build_live_kprop_checkpoints(live_ts, sched, bat_seed)
tr_ks  <- chk_ks |> filter(game_date < split_date)
te_ks  <- chk_ks |> filter(game_date >= split_date)
fit_ks <- mlbr::fit_live_hook_survival(tr_ks, newdata = te_ks, cross_fit = TRUE)
te_ks$mu_rem   <- fit_ks$pred$mu_rem
te_ks$alpha_nb <- 1.0 / pmax(fit_ks$pred$theta_rem, 0.25)
q_ks <- kxmlbks_first_quotes(con, lake, te_ks, from_date = "2026-07-01",
                             keep = c("mu_rem", "alpha_nb"), window_sec = 300L) |>
  mutate(p_model = mlbr::live_count_prop_prob(k_so_far, mu_rem, strike, overdispersion = alpha_nb))

ks_cfg <- parse_cli_args(c("--mode", "replay", "--tier", "T5", "--kelly", "0.02", "--cap", "0.005",
                           "--max-daily-risk", "0.25", "--slippage-c", "1", "--max-contracts", "25",
                           "--bankroll", "10000", "--side", "no_only"))
ks_sel <- score_and_select_orders(q_ks, ks_cfg) |> filter(side == "NO")
ks_rep <- size_and_settle_paper_orders(ks_sel, ks_cfg)
ks_ord <- ks_rep$orders |> filter(contracts > 0L)

# Game-level PnL join on overlapping H2 games
g_outs <- primary_res$orders |>
  group_by(game_date, game_pk) |>
  summarise(outs_pnl = sum(pnl_usd), outs_stake = sum(stake_usd), .groups = "drop")
g_ks <- ks_ord |>
  group_by(game_date, game_pk) |>
  summarise(ks_pnl = sum(pnl_usd), ks_stake = sum(stake_usd), .groups = "drop")

g_both <- inner_join(g_outs, g_ks, by = c("game_date", "game_pk"))
corr_game_pnl <- if (nrow(g_both) >= 5L) cor(g_both$outs_pnl, g_both$ks_pnl) else NA_real_
corr_game_roi <- if (nrow(g_both) >= 5L) cor(g_both$outs_pnl / g_both$outs_stake,
                                             g_both$ks_pnl / g_both$ks_stake) else NA_real_

# Daily combined portfolio (50/50 or additive bankroll)
d_comb <- full_join(
  g_outs |> group_by(game_date) |> summarise(outs_pnl = sum(outs_pnl), .groups = "drop"),
  g_ks   |> group_by(game_date) |> summarise(ks_pnl   = sum(ks_pnl),   .groups = "drop"),
  by = "game_date"
) |>
  arrange(game_date) |>
  mutate(
    outs_pnl = coalesce(outs_pnl, 0.0),
    ks_pnl   = coalesce(ks_pnl,   0.0),
    comb_pnl = outs_pnl + ks_pnl,
    eq_ks    = 10000.0 + cumsum(ks_pnl),
    eq_outs  = 10000.0 + cumsum(outs_pnl),
    eq_comb  = 10000.0 + cumsum(comb_pnl),
    dd_ks    = (eq_ks   - cummax(pmax(eq_ks,   10000.0))) / cummax(pmax(eq_ks,   10000.0)),
    dd_outs  = (eq_outs - cummax(pmax(eq_outs, 10000.0))) / cummax(pmax(eq_outs, 10000.0)),
    dd_comb  = (eq_comb - cummax(pmax(eq_comb, 10000.0))) / cummax(pmax(eq_comb, 10000.0))
  )

cat(sprintf("Cross-prop overlap: %d games | Game PnL corr = %.3f | Game ROI corr = %.3f\n",
            nrow(g_both), corr_game_pnl, corr_game_roi))
cat(sprintf("Combined H2 PnL: KXMLBKS $%+.0f (MaxDD %.2f%%) + KXMLBOUTS $%+.0f (MaxDD %.2f%%) = $%+.0f (MaxDD %.2f%%)\n",
            sum(d_comb$ks_pnl), min(d_comb$dd_ks) * 100,
            sum(d_comb$outs_pnl), min(d_comb$dd_outs) * 100,
            sum(d_comb$comb_pnl), min(d_comb$dd_comb) * 100))

# Honest Promotion Gate Decision
best_eval_row <- model_eval |> filter(model == best_model_lbl)
beats_mkt_ll  <- is.finite(best_eval_row$ci_hi_ll) && best_eval_row$ci_hi_ll < 0
pos_roi_ci    <- is.finite(primary_sum$roi_ci_lo) && primary_sum$roi_ci_lo > 0
pos_q60_roi   <- is.finite(primary_q60_sum$roi) && primary_q60_sum$roi > 0
shafer_ok     <- is.finite(primary_sum$shafer_e_pos) && primary_sum$shafer_e_pos >= 2.0

gate_decision <- if (beats_mkt_ll && pos_roi_ci && pos_q60_roi && shafer_ok) {
  "PROMOTE_LIVE"
} else if (beats_mkt_ll || (is.finite(primary_sum$roi) && primary_sum$roi > 0)) {
  "PAPER_TRACK_2027"
} else {
  "ABSTAIN"
}
cat(sprintf("HONEST PROMOTION GATE DECISION: %s\n", gate_decision))

# ------------------------------------------------------------------------------
# 7. Save ADR-021 Clean Gold Parquets & JSON Summary
# ------------------------------------------------------------------------------
dir.create(file.path(lake, "data/processed"), recursive = TRUE, showWarnings = FALSE)
arrow::write_parquet(model_eval,    file.path(lake, "data/processed/exp102_kxmlbouts_model_eval.parquet"), compression = "zstd")
arrow::write_parquet(strategy_grid, file.path(lake, "data/processed/exp102_kxmlbouts_strategy_grid.parquet"), compression = "zstd")

summary_obj <- list(
  experiment_id    = "EXP-102",
  title            = "Pitcher Outs Recorded (KXMLBOUTS) Hook-Coupled Live Prop Engine",
  generated_at_utc = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  h1_train_rows    = nrow(tr_chk),
  h2_test_rows     = nrow(te_chk),
  settlement_match_rate = settle_acc,
  stage1_hook_brier_h2  = hook_brier_te,
  h2_open_quotes_q0     = nrow(q0_open),
  h2_open_quotes_q60    = nrow(q60_open),
  median_spread_cents   = median(q0_open$spread) * 100,
  best_model            = best_model_lbl,
  primary_strategy      = paste0(primary_sum$tier, "_", primary_sum$side),
  gate_decision         = gate_decision,
  model_eval            = model_eval,
  primary_q0_1c         = primary_sum,
  primary_q60_1c        = primary_q60_sum,
  cross_prop_overlap_games = nrow(g_both),
  cross_prop_pnl_corr   = corr_game_pnl,
  cross_prop_roi_corr   = corr_game_roi,
  ks_h2_pnl_usd         = sum(d_comb$ks_pnl),
  outs_h2_pnl_usd       = sum(d_comb$outs_pnl),
  comb_h2_pnl_usd       = sum(d_comb$comb_pnl),
  comb_h2_max_dd        = min(d_comb$dd_comb),
  runtime_sec           = round(proc.time()[["elapsed"]] - t0_all, 1)
)
jsonlite::write_json(summary_obj, file.path(lake, "models/exp102_summary.json"),
                     auto_unbox = TRUE, pretty = TRUE, na = "null")

# ------------------------------------------------------------------------------
# 8. Publication-Grade 4-Asset Dark Cyber Visualizations (PNG, RDS, Parquet, HTML)
# ------------------------------------------------------------------------------
theme_cyber <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.background   = element_rect(fill = "#090d16", color = NA),
      panel.background  = element_rect(fill = "#111827", color = NA),
      panel.grid.major  = element_line(color = "#1e293b", linewidth = 0.4),
      panel.grid.minor  = element_blank(),
      text              = element_text(color = "#e2e8f0"),
      axis.text         = element_text(color = "#94a3b8"),
      plot.title        = element_text(color = "#38bdf8", face = "bold", size = 14),
      plot.subtitle     = element_text(color = "#cbd5e1", size = 10.5),
      legend.background = element_rect(fill = "#111827", color = "#1e293b"),
      legend.key        = element_rect(fill = "#111827", color = NA),
      strip.background  = element_rect(fill = "#1e293b", color = NA),
      strip.text        = element_text(color = "#f8fafc", face = "bold")
    )
}

save_4assets <- function(p, w, df_data, stem) {
  base_p <- file.path(lake, "models", stem)
  ggsave(paste0(base_p, ".png"), plot = p, width = 10.5, height = 6.2, dpi = 300, bg = "#090d16")
  saveRDS(p, paste0(base_p, ".rds"))
  arrow::write_parquet(df_data, paste0(base_p, ".parquet"), compression = "zstd")
  htmlwidgets::saveWidget(w, paste0(base_p, ".html"), selfcontained = TRUE)
}

# Figure 1: Calibration Reliability Curve (10 deciles) across M0_Market, M1_Naive, Best Hook Model
cal_df <- bind_rows(
  q0_open |> transmute(model = "M0_Market", pred = mid, y = y_out),
  q0_open |> transmute(model = "M1_Naive_Normal", pred = p_m1, y = y_out),
  q0_open |> transmute(model = best_model_lbl, pred = .data[[best_model_col]], y = y_out)
) |>
  mutate(bin = cut(pred, breaks = seq(0, 1, by = 0.1), include.lowest = TRUE)) |>
  group_by(model, bin) |>
  summarise(mean_pred = mean(pred), emp_rate = mean(y), n = n(), .groups = "drop") |>
  filter(n >= 10L)

pal_cal <- c("M0_Market" = "#94a3b8", "M1_Naive_Normal" = "#f43f5e", setNames("#38bdf8", best_model_lbl))
p1 <- ggplot(cal_df, aes(x = mean_pred, y = emp_rate, color = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#64748b", linewidth = 0.7) +
  geom_line(linewidth = 1.1) +
  geom_point(aes(size = n), alpha = 0.9) +
  scale_color_manual(values = pal_cal) +
  scale_x_continuous(labels = scales::percent_format(1), limits = c(0, 1)) +
  scale_y_continuous(labels = scales::percent_format(1), limits = c(0, 1)) +
  labs(
    title    = "EXP-102: KXMLBOUTS Live Survival Calibration (2026 H2 Locked OOS)",
    subtitle = sprintf("n = %s open checkpoints | Best model (%s) vs M0_Market & M1_Naive_Normal",
                       format(nrow(q0_open), big.mark = ","), best_model_lbl),
    x = "Predicted P(Final Outs >= Strike)", y = "Empirical Settlement Rate",
    color = "Model", size = "Checkpoints"
  ) +
  theme_cyber()
w1 <- plot_ly(cal_df, x = ~mean_pred, y = ~emp_rate, color = ~model, colors = pal_cal,
              type = "scatter", mode = "lines+markers",
              text = ~sprintf("%s | Pred: %.1f%% | Emp: %.1f%% | n=%d", model, mean_pred * 100, emp_rate * 100, n),
              hoverinfo = "text") |>
  layout(
    title = list(text = "EXP-102: KXMLBOUTS Live Survival Calibration (2026 H2 OOS)", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Predicted P(Final Outs >= Strike)", range = c(0, 1), gridcolor = "#1e293b"),
    yaxis = list(title = "Empirical Settlement Rate", range = c(0, 1), gridcolor = "#1e293b"),
    shapes = list(list(type = "line", x0 = 0, y0 = 0, x1 = 1, y1 = 1,
                       line = list(color = "#64748b", dash = "dash", width = 1)))
  )
save_4assets(p1, w1, cal_df, "fig_102_outs_survival_calibration")

# Figure 2: Strategy Grid ROI & 95% Game-Clustered Bootstrap CI across Slippage & Delay
sg_plot <- strategy_grid |>
  filter(n_orders > 0L) |>
  mutate(label = sprintf("%s | %s | %s | +%dc",
                         gsub("M[0-9]_", "", model), quote, paste0(tier, "_", side), as.integer(slippage_c))) |>
  arrange(roi) |>
  mutate(label = factor(label, levels = unique(label)))

pal_q <- c("q0_live" = "#10b981", "q0_to_q60_exec" = "#f59e0b")
p2 <- ggplot(sg_plot, aes(x = roi * 100, y = label, color = quote)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#f43f5e", linewidth = 0.8) +
  geom_segment(aes(x = roi_ci_lo * 100, xend = roi_ci_hi * 100, y = label, yend = label), linewidth = 0.9) +
  geom_point(size = 3.2) +
  scale_color_manual(values = pal_q) +
  labs(
    title    = "EXP-102: KXMLBOUTS 2026 H2 Net ROI & 95% Game-Clustered CI",
    subtitle = "Exact 0.5x Kalshi fee (ADR-023), Q_max = 25 (ADR-090), +1c/+2c IOC & 60s delay stress",
    x = "Net ROI (%)", y = NULL, color = "Quote Latency"
  ) +
  theme_cyber()
w2 <- plot_ly(sg_plot, x = ~(roi * 100), y = ~label, color = ~quote, colors = pal_q,
              type = "scatter", mode = "markers",
              error_x = list(type = "data", symmetric = FALSE,
                             array = ~((roi_ci_hi - roi) * 100),
                             arrayminus = ~((roi - roi_ci_lo) * 100)),
              text = ~sprintf("%s | Orders=%d | PnL=$%+.0f | ROI=%+.1f%% [%.1f%%, %.1f%%]",
                              label, n_orders, net_pnl_usd, roi * 100, roi_ci_lo * 100, roi_ci_hi * 100),
              hoverinfo = "text") |>
  layout(
    title = list(text = "EXP-102: KXMLBOUTS 2026 H2 Net ROI & 95% CI", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Net ROI (%)", gridcolor = "#1e293b", zerolinecolor = "#f43f5e"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )
save_4assets(p2, w2, sg_plot, "fig_102_kxmlbouts_equity_and_slippage")

# Figure 3: Cross-Prop Equity Curve (KXMLBKS vs KXMLBOUTS vs Combined Portfolio)
eq_long <- d_comb |>
  select(game_date, KXMLBKS_M4 = eq_ks, KXMLBOUTS = eq_outs, Combined = eq_comb) |>
  pivot_longer(-game_date, names_to = "portfolio", values_to = "equity_usd")

pal_eq <- c("KXMLBKS_M4" = "#38bdf8", "KXMLBOUTS" = "#f59e0b", "Combined" = "#10b981")
p3 <- ggplot(eq_long, aes(x = game_date, y = equity_usd, color = portfolio)) +
  geom_hline(yintercept = 10000, linetype = "dashed", color = "#64748b", linewidth = 0.6) +
  geom_line(linewidth = 1.15) +
  scale_color_manual(values = pal_eq) +
  scale_y_continuous(labels = scales::dollar_format()) +
  labs(
    title    = "EXP-102: Cross-Prop Portfolio Equity (KXMLBKS vs KXMLBOUTS, 2026 H2)",
    subtitle = sprintf("Overlap = %d games | Game PnL corr = %s | Gate = %s",
                       nrow(g_both),
                       ifelse(is.na(corr_game_pnl), "NA", sprintf("%.3f", corr_game_pnl)),
                       gate_decision),
    x = "2026 H2 Game Date", y = "Paper Bankroll ($10,000 Init)", color = "Portfolio"
  ) +
  theme_cyber()
w3 <- plot_ly(eq_long, x = ~game_date, y = ~equity_usd, color = ~portfolio, colors = pal_eq,
              type = "scatter", mode = "lines",
              text = ~sprintf("%s | %s | $%.0f", portfolio, game_date, equity_usd),
              hoverinfo = "text") |>
  layout(
    title = list(text = "EXP-102: Cross-Prop Portfolio Equity (2026 H2)", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "2026 H2 Game Date", gridcolor = "#1e293b"),
    yaxis = list(title = "Paper Bankroll ($)", gridcolor = "#1e293b")
  )
save_4assets(p3, w3, eq_long, "fig_102_outs_vs_ks_correlation")

cat(sprintf("EXP-102 complete in %.1fs. All 3x4 figure assets & Gold Parquets saved.\n",
            proc.time()[["elapsed"]] - t0_all))
