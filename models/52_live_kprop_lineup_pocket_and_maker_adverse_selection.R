#!/usr/bin/env Rscript
# ==============================================================================
# EXP-052: Live KXMLBKS Upcoming-Lineup Pocket (next3_k_prior) &
#          Passive Maker Adverse-Selection Audit (KXMLBKS & KXMLBTEAMTOTAL)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(dplyr); library(duckdb); library(DBI)
  library(MASS); library(tibble); library(ggplot2); library(plotly); library(htmlwidgets)
})

lake <- Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")
setwd(lake)
dir.create("data/gold", recursive = TRUE, showWarnings = FALSE)
dir.create("site/figures", recursive = TRUE, showWarnings = FALSE)

con <- DBI::dbConnect(duckdb::duckdb())
DBI::dbExecute(con, "PRAGMA threads=8")

cat("=== EXP-052: Part 1 — Strictly Causal 2025-Seeded + 2026 Batter K-Rate Priors ===\n")
bat_2025 <- DBI::dbGetQuery(con, "
  SELECT CAST(batter AS INTEGER) AS batter_id, COUNT(*) AS pa_25,
         SUM(CASE WHEN events LIKE 'strikeout%' THEN 1 ELSE 0 END) AS k_25
  FROM read_parquet('data/raw/statcast/statcast-2025-*.parquet', union_by_name=true)
  WHERE events IS NOT NULL AND batter IS NOT NULL
  GROUP BY 1
") |> as_tibble()
cat(sprintf("Loaded 2025 Statcast batter K-rate seeds: %d batters\n", nrow(bat_2025)))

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

bat_26_day <- live_ts |>
  filter(is_last_pitch_of_pa == TRUE, !is.na(batter_id)) |>
  group_by(batter_id = as.integer(batter_id), game_date) |>
  summarise(pa = n(), k = sum(as.integer(is_strikeout_pa), na.rm = TRUE), .groups = "drop") |>
  arrange(batter_id, game_date) |> group_by(batter_id) |>
  mutate(cum_pa_26 = cumsum(pa) - pa, cum_k_26 = cumsum(k) - k) |> ungroup() |>
  left_join(bat_2025, by = "batter_id") |>
  mutate(
    pa_prior = coalesce(pa_25, 0) + cum_pa_26,
    k_prior  = coalesce(k_25,  0) + cum_k_26,
    batter_k_prior = (k_prior + 100.0 * 0.224) / (pa_prior + 100.0)
  ) |> select(batter_id, game_date, batter_k_prior)

pa_seq <- live_ts |>
  filter(is_last_pitch_of_pa == TRUE, inning >= 1L, inning <= 5L, !is.na(batter_id)) |>
  mutate(batter_id = as.integer(batter_id), half_inning = tolower(as.character(half_inning))) |>
  arrange(game_pk, half_inning, at_bat_index, pitch_number) |>
  left_join(bat_26_day, by = c("batter_id", "game_date")) |>
  mutate(batter_k_prior = coalesce(batter_k_prior, 0.224)) |>
  group_by(game_pk, half_inning) |>
  mutate(pa_num = row_number(), slot = ((pa_num - 1L) %% 9L) + 1L) |> ungroup()

pa_split <- split(pa_seq[, c("game_pk", "half_inning", "inning", "slot", "batter_k_prior")],
                  paste(pa_seq$game_pk, pa_seq$half_inning, sep = "_"))
pocket_df <- bind_rows(lapply(pa_split, function(sub) {
  inns <- sort(unique(sub$inning))
  out_i <- vector("list", length(inns))
  slot_k <- rep(NA_real_, 9L); idx_ptr <- 1L; n_rows <- nrow(sub)
  for (k in seq_along(inns)) {
    inn_cur <- inns[k]
    while (idx_ptr <= n_rows && sub$inning[idx_ptr] <= inn_cur) {
      slot_k[sub$slot[idx_ptr]] <- sub$batter_k_prior[idx_ptr]; idx_ptr <- idx_ptr + 1L
    }
    n_obs <- idx_ptr - 1L; valid_k <- slot_k[is.finite(slot_k)]
    lu_k <- if (length(valid_k) > 0L) mean(valid_k) else 0.224
    if (all(is.finite(slot_k))) {
      n3_k <- mean(slot_k[((n_obs + 0:2) %% 9L) + 1L]); known_n3 <- 1L
    } else { n3_k <- lu_k; known_n3 <- 0L }
    out_i[[k]] <- data.frame(game_pk = sub$game_pk[1L], half_inning = sub$half_inning[1L],
                             inning = inn_cur, lineup_k_prior = lu_k, next3_k_prior = n3_k,
                             known_next3 = known_n3, stringsAsFactors = FALSE)
  }
  do.call(rbind, out_i)
})) |> as_tibble()
cat(sprintf("Built %d lineup-pocket checkpoints (exact next-3 known in %.1f%% of Inn 3-5)\n",
            nrow(pocket_df), 100 * mean(pocket_df$known_next3[pocket_df$inning >= 3L])))

sp_keys <- live_ts |> filter(inning == 1L) |> arrange(game_pk, half_inning, at_bat_index, pitch_number) |>
  group_by(game_pk, half_inning) |>
  summarise(sp_mlbam = as.integer(first(pitcher_id)), sp_name = as.character(first(pitcher_name)), .groups = "drop")

bp_feat <- mlbr::bullpen_workload_features(live_ts, sched26)
chk_bio <- mlbr::pitch_biomech_fatigue_features(live_ts, sp_keys_df = sp_keys, innings = 1:5) |>
  mutate(game_date = as.Date(game_date), sp_mlbam = as.integer(sp_mlbam), half_inning = tolower(as.character(half_inning))) |>
  left_join(sp_keys |> select(game_pk, half_inning, sp_name), by = c("game_pk", "half_inning")) |>
  left_join(bp_feat |> select(game_pk, half_inning, bp_pitches_3d, bp_pitches_7d), by = c("game_pk", "half_inning")) |>
  left_join(pocket_df, by = c("game_pk", "half_inning", "inning")) |>
  mutate(bp_pitches_3d = coalesce(bp_pitches_3d, 0.0), bp_pitches_7d = coalesce(bp_pitches_7d, 0.0),
         lineup_k_prior = coalesce(lineup_k_prior, 0.224), next3_k_prior = coalesce(next3_k_prior, 0.224))

sp_prior <- chk_bio |>
  group_by(sp_mlbam, game_date, game_pk) |>
  summarise(bf = max(final_bf), k = max(actual_so), csw = max(csw_so_far), whiff = max(whiff_so_far), p = max(pitches_so_far), .groups = "drop") |>
  group_by(sp_mlbam, game_date) |>
  summarise(bf = sum(bf), k = sum(k), csw = sum(csw), whiff = sum(whiff), p = sum(p), .groups = "drop") |>
  arrange(sp_mlbam, game_date) |> group_by(sp_mlbam) |>
  mutate(cum_bf = cumsum(bf) - bf, cum_k = cumsum(k) - k, cum_p = cumsum(p) - p,
         cum_csw = cumsum(csw) - csw, cum_whiff = cumsum(whiff) - whiff,
         dyn_k = (cum_k + 60 * 0.225) / (cum_bf + 60), dyn_csw = (cum_csw + 150 * 0.285) / (cum_p + 150),
         dyn_whiff = (cum_whiff + 150 * 0.115) / (cum_p + 150), mu_so = pmax(dyn_k * 22.0, 2.0)) |>
  ungroup() |> select(sp_mlbam, game_date, dyn_k, dyn_csw, dyn_whiff, mu_so)

chk_all <- chk_bio |> left_join(sp_prior, by = c("sp_mlbam", "game_date")) |>
  mutate(dyn_k = coalesce(dyn_k, 0.225), dyn_csw = coalesce(dyn_csw, 0.285),
         dyn_whiff = coalesce(dyn_whiff, 0.115), mu_so = coalesce(mu_so, 4.8))

tr_df <- chk_all |> filter(game_date <= as.Date("2026-06-30"))
te_df <- chk_all |> filter(game_date >= as.Date("2026-07-01"))
m2_fit <- mlbr::fit_live_hook_survival(tr_df, newdata = te_df, cross_fit = TRUE, n_folds = 5L)
stopifnot(isTRUE(m2_fit$used_whiff))
te_df$mu_m2 <- m2_fit$predictions$mu_rem; alpha_m2 <- 1.0 / m2_fit$theta_rem

tr_s2 <- m2_fit$fit_k_rem$model; stopifnot(nrow(tr_s2) == nrow(tr_df))
tr_s2$next3_k_prior <- tr_df$next3_k_prior; tr_s2$lineup_k_prior <- tr_df$lineup_k_prior
fit_m4 <- MASS::glm.nb(
  k_rem ~ log_e_rem_bf + p_hook_next + log_mu_pre + k_so_far + csw_post + whiff_post +
    k_post + inn_f + dv_ff + dv_ff_in_game + dspin_ff + dext_ff + drel_drift + next3_k_prior + lineup_k_prior,
  data = tr_s2
)
coef_m4 <- summary(fit_m4)$coefficients
cat(sprintf("M4 Stage-2 z-stats: next3_k_prior z=%+.2f (p=%.4g) | lineup_k_prior z=%+.2f (p=%.4g)\n",
            coef_m4["next3_k_prior","z value"], coef_m4["next3_k_prior","Pr(>|z|)"],
            coef_m4["lineup_k_prior","z value"], coef_m4["lineup_k_prior","Pr(>|z|)"]))

te_s2 <- te_df |> mutate(
  p_hook_next = m2_fit$predictions$p_hook_next, e_rem_bf = m2_fit$predictions$e_rem_bf,
  log_e_rem_bf = log(e_rem_bf), csw_post = m2_fit$predictions$csw_post,
  whiff_post = m2_fit$predictions$whiff_post, k_post = m2_fit$predictions$k_post,
  log_mu_pre = log(pmax(mu_so, 0.5)), inn_f = factor(inning, levels = m2_fit$train_inns)
)
te_df$mu_m4 <- pmax(as.numeric(predict(fit_m4, newdata = te_s2, type = "response")), 1e-4)
alpha_m4 <- 1.0 / as.numeric(fit_m4$theta)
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
  strike_int = as.integer(ceiling(floor_strike))
) |> filter(!is.na(game_date), game_date >= as.Date("2026-07-01")) |>
  group_by(game_date, name_key) |> filter(n_distinct(event_ticker) == 1L) |> ungroup()

te_u <- te_df |> mutate(name_key = norm_k(sp_name)) |>
  group_by(game_date, name_key) |> filter(n_distinct(sp_mlbam) == 1L, n_distinct(game_pk) == 1L) |> ungroup()

k_pairs <- te_u |> inner_join(k_mkts, by = c("game_date", "name_key"), relationship = "many-to-many") |>
  select(game_pk, game_date, sp_mlbam, inning, ts_chk, k_so_far, mu_m2, mu_m4, ticker, strike_int, y_out)
DBI::dbWriteTable(con, "k_pairs", k_pairs, overwrite = TRUE)

cat("Aligning H2 KXMLBKS quotes + 3-minute maker fill windows in DuckDB...\n")
k_h2 <- DBI::dbGetQuery(con, "
  WITH raw_c AS (
    SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
      COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
      COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask,
      COALESCE(TRY_CAST(c.yes_ask_low_dollars AS DOUBLE),   CASE WHEN TRY_CAST(c.yes_ask_low AS DOUBLE)>1   THEN TRY_CAST(c.yes_ask_low AS DOUBLE)/100.0   ELSE TRY_CAST(c.yes_ask_low AS DOUBLE) END) AS yes_ask_low,
      COALESCE(TRY_CAST(c.yes_bid_high_dollars AS DOUBLE),  CASE WHEN TRY_CAST(c.yes_bid_high AS DOUBLE)>1  THEN TRY_CAST(c.yes_bid_high AS DOUBLE)/100.0  ELSE TRY_CAST(c.yes_bid_high AS DOUBLE) END) AS yes_bid_high,
      COALESCE(TRY_CAST(c.price_low_dollars AS DOUBLE),     CASE WHEN TRY_CAST(c.price_low AS DOUBLE)>1     THEN TRY_CAST(c.price_low AS DOUBLE)/100.0     ELSE TRY_CAST(c.price_low AS DOUBLE) END) AS price_low,
      COALESCE(TRY_CAST(c.price_high_dollars AS DOUBLE),    CASE WHEN TRY_CAST(c.price_high AS DOUBLE)>1    THEN TRY_CAST(c.price_high AS DOUBLE)/100.0    ELSE TRY_CAST(c.price_high AS DOUBLE) END) AS price_high
    FROM read_parquet('data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet', union_by_name=true) c
    INNER JOIN (SELECT DISTINCT ticker FROM k_pairs) t ON c.ticker = t.ticker
  ),
  clean_c AS (SELECT * FROM raw_c WHERE yes_bid IS NOT NULL AND yes_ask IS NOT NULL AND yes_bid > 0 AND yes_ask < 1 AND yes_ask >= yes_bid),
  first_q AS (
    SELECT p.*, c.ts_c AS ts_q, c.yes_bid, c.yes_ask, (c.yes_ask - c.yes_bid) AS spread, 0.5*(c.yes_bid + c.yes_ask) AS mid,
      ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.sp_mlbam, p.inning, p.strike_int ORDER BY c.ts_c ASC) AS rn
    FROM k_pairs p INNER JOIN clean_c c ON p.ticker = c.ticker AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 300
  ),
  q0 AS (SELECT * FROM first_q WHERE rn = 1),
  fut AS (
    SELECT q.game_pk, q.sp_mlbam, q.inning, q.strike_int,
      MIN(LEAST(COALESCE(c.price_low, 999.0), COALESCE(c.yes_ask_low, 999.0))) AS fut_min_px,
      MAX(GREATEST(COALESCE(c.price_high, -1.0), COALESCE(c.yes_bid_high, -1.0))) AS fut_max_px
    FROM q0 q LEFT JOIN raw_c c ON q.ticker = c.ticker AND c.ts_c > q.ts_q AND c.ts_c <= q.ts_q + 180
    GROUP BY 1, 2, 3, 4
  )
  SELECT q.*, f.fut_min_px, f.fut_max_px FROM q0 q
  LEFT JOIN fut f ON q.game_pk=f.game_pk AND q.sp_mlbam=f.sp_mlbam AND q.inning=f.inning AND q.strike_int=f.strike_int
") |> as_tibble() |> mutate(
  p_m2 = mlbr::live_count_prop_prob(k_so_far, mu_m2, strike_int, overdispersion = alpha_m2),
  p_m4 = mlbr::live_count_prop_prob(k_so_far, mu_m4, strike_int, overdispersion = alpha_m4)
)
cat(sprintf("H2 KXMLBKS aligned quotes: %d across %d games\n", nrow(k_h2), n_distinct(k_h2$game_pk)))

eval_k_model <- function(df, p_col, mod_name, B = 2000L, seed = 52L) {
  p <- df[[p_col]]; y <- df$y_out
  brier <- mean((p - y)^2)
  ll <- mean(ifelse(y == 1L, -log(pmin(pmax(p, 1e-4), 1 - 1e-4)), -log(pmin(pmax(1 - p, 1e-4), 1 - 1e-4))))
  run_tier <- function(max_spr, min_edge, slip_c, side_f) {
    slip <- slip_c / 100.0
    cnd <- df |> filter(spread <= max_spr) |> mutate(
      pm = .data[[p_col]], p_yes_eff = pmin(yes_ask + slip, 0.99), p_no_eff = pmin((1.0 - yes_bid) + slip, 0.99),
      fee_yes = mlbr::kalshi_taker_fee(p_yes_eff, multiplier = 0.5, contracts = 1L, round_up = TRUE),
      fee_no  = mlbr::kalshi_taker_fee(p_no_eff,  multiplier = 0.5, contracts = 1L, round_up = TRUE),
      edge_yes = pm - (p_yes_eff + fee_yes), edge_no = (1.0 - pm) - (p_no_eff + fee_no),
      side = ifelse(edge_yes >= edge_no, "YES", "NO"), edge = pmax(edge_yes, edge_no),
      cost = ifelse(side == "YES", p_yes_eff + fee_yes, p_no_eff + fee_no),
      won = ifelse(side == "YES", y_out == 1L, y_out == 0L), pnl = ifelse(won, 1.0 - cost, -cost)
    ) |> filter(edge >= min_edge, cost > 0.01, cost < 0.99)
    if (side_f != "ALL") cnd <- cnd |> filter(side == side_f)
    cnd <- cnd |> group_by(game_pk, sp_mlbam, inning) |> slice_max(edge, n = 1L, with_ties = FALSE) |> ungroup()
    roi_pt <- sum(cnd$pnl) / sum(cnd$cost)
    g <- cnd |> group_by(game_pk) |> summarise(gp = sum(pnl), gc = sum(cost), .groups = "drop")
    set.seed(seed); ng <- nrow(g)
    b <- replicate(B, { idx <- sample.int(ng, ng, replace = TRUE); sum(g$gp[idx]) / sum(g$gc[idx]) })
    ci <- as.numeric(quantile(b, c(0.025, 0.975), na.rm = TRUE))
    list(n = nrow(cnd), roi = roi_pt, lo = ci[1], hi = ci[2])
  }
  t5_all <- run_tier(0.06, 0.05, 1.0, "ALL"); t5_no <- run_tier(0.06, 0.05, 1.0, "NO"); t6_no <- run_tier(0.04, 0.08, 1.0, "NO")
  tibble(model_id = mod_name, n_quotes = nrow(df), n_games = n_distinct(df$game_pk), brier = brier, logloss = ll,
         t5_1c_n = t5_all$n, t5_1c_roi = t5_all$roi, t5_1c_ci_lo = t5_all$lo, t5_1c_ci_hi = t5_all$hi,
         t5_no_1c_n = t5_no$n, t5_no_1c_roi = t5_no$roi, t5_no_1c_ci_lo = t5_no$lo, t5_no_1c_ci_hi = t5_no$hi,
         t6_no_1c_roi = t6_no$roi)
}

ablation_df <- bind_rows(
  eval_k_model(k_h2, "mid",  "Kalshi_Midpoint"),
  eval_k_model(k_h2, "p_m2", "M2_WhiffPost_Base"),
  eval_k_model(k_h2, "p_m4", "M4_Plus_Next3Pocket")
) |> mutate(
  delta_logloss_vs_m2 = logloss - logloss[model_id == "M2_WhiffPost_Base"],
  next3_z  = ifelse(model_id == "M4_Plus_Next3Pocket", as.numeric(coef_m4["next3_k_prior","z value"]), NA_real_),
  lineup_z = ifelse(model_id == "M4_Plus_Next3Pocket", as.numeric(coef_m4["lineup_k_prior","z value"]), NA_real_),
  ac1_pass = (model_id == "M4_Plus_Next3Pocket") & (abs(next3_z) >= 2.0 | abs(lineup_z) >= 2.0) &
             (delta_logloss_vs_m2 < -0.00010) & (t5_1c_ci_lo > 0.0) &
             (t5_1c_roi >= t5_1c_roi[model_id == "M2_WhiffPost_Base"])
)
print(ablation_df |> select(model_id, brier, logloss, delta_logloss_vs_m2, t5_1c_roi, t5_no_1c_roi, ac1_pass))
write_parquet(ablation_df, "data/gold/kalshi_2026_live_kprop_lineup_pocket_audit.parquet")
cat("\n=== EXP-052: Part 2 — Passive Maker Fill-Rate & Adverse-Selection Audit (AC2) ===\n")
eval_maker_tier <- function(df, series_name, tier_label, min_spr, max_spr, min_edge,
                            side_f = "ALL", p_col = "p_m2", strict_cross = FALSE,
                            group_cols = c("game_pk", "sp_mlbam", "inning"),
                            select_mode = "edge", B = 2000L, seed = 52L) {
  cnd <- df |> filter(spread >= min_spr, spread <= max_spr) |> mutate(
    pm = .data[[p_col]], cost_yes = yes_bid, cost_no = 1.0 - yes_ask,
    edge_yes = pm - cost_yes, edge_no = (1.0 - pm) - cost_no,
    side = ifelse(edge_yes >= edge_no, "YES", "NO"), edge = pmax(edge_yes, edge_no),
    cost = ifelse(side == "YES", cost_yes, cost_no),
    won = ifelse(side == "YES", y_out == 1L, y_out == 0L), pnl = ifelse(won, 1.0 - cost, -cost),
    filled = if (strict_cross) {
      ifelse(side == "YES", is.finite(fut_min_px) & (fut_min_px < yes_bid), is.finite(fut_max_px) & (fut_max_px > yes_ask))
    } else {
      ifelse(side == "YES", is.finite(fut_min_px) & (fut_min_px <= yes_bid), is.finite(fut_max_px) & (fut_max_px >= yes_ask))
    }
  ) |> filter(edge >= min_edge, cost > 0.01, cost < 0.99)
  if (side_f != "ALL") cnd <- cnd |> filter(side == side_f)
  if (identical(select_mode, "otm_closest")) {
    cnd <- cnd |> mutate(dist_otm = abs(mid - 0.25)) |>
      group_by(across(all_of(group_cols))) |> slice_min(dist_otm, n = 1L, with_ties = FALSE) |> ungroup()
  } else {
    cnd <- cnd |> group_by(across(all_of(group_cols))) |> slice_max(edge, n = 1L, with_ties = FALSE) |> ungroup()
  }

  n_post <- nrow(cnd); fill_df <- cnd |> filter(filled); unfill_df <- cnd |> filter(!filled)
  n_fill <- nrow(fill_df); fill_rate <- if (n_post > 0L) n_fill / n_post else 0.0
  if (n_fill < 20L) {
    return(tibble(series = series_name, tier = tier_label, fill_rule = ifelse(strict_cross, "StrictCross", "TouchOrCross"),
                  n_posted = n_post, n_filled = n_fill, fill_rate = fill_rate, filled_win_rate = NA_real_,
                  unfilled_win_rate = NA_real_, adv_sel_pp = NA_real_, maker_roi = NA_real_,
                  ci_lo = NA_real_, ci_hi = NA_real_, unfilled_roi = NA_real_, ac2_pass = FALSE))
  }
  roi_fill <- sum(fill_df$pnl) / sum(fill_df$cost)
  roi_unfill <- if (nrow(unfill_df) > 0L) sum(unfill_df$pnl) / sum(unfill_df$cost) else NA_real_
  g <- fill_df |> group_by(game_pk) |> summarise(gp = sum(pnl), gc = sum(cost), .groups = "drop")
  set.seed(seed); ng <- nrow(g)
  b <- replicate(B, { idx <- sample.int(ng, ng, replace = TRUE); sum(g$gp[idx]) / sum(g$gc[idx]) })
  ci <- as.numeric(quantile(b, c(0.025, 0.975), na.rm = TRUE))
  tibble(series = series_name, tier = tier_label, fill_rule = ifelse(strict_cross, "StrictCross", "TouchOrCross"),
         n_posted = n_post, n_filled = n_fill, fill_rate = fill_rate,
         filled_win_rate = mean(fill_df$won), unfilled_win_rate = if (nrow(unfill_df)>0L) mean(unfill_df$won) else NA_real_,
         adv_sel_pp = (mean(fill_df$won) - mean(unfill_df$won)) * 100.0,
         maker_roi = roi_fill, ci_lo = ci[1], ci_hi = ci[2], unfilled_roi = roi_unfill,
         ac2_pass = (fill_rate >= 0.15) & (ci[1] > 0.0))
}

team_map <- tibble(
  team_id = c(108L,109L,110L,111L,112L,113L,114L,115L,116L,117L,118L,119L,120L,121L,
              133L,134L,135L,136L,137L,138L,139L,140L,141L,142L,143L,144L,145L,146L,147L,158L),
  k_abbr  = c("LAA","AZ","BAL","BOS","CHC","CIN","CLE","COL","DET","HOU","KC","LAD","WSH","NYM",
              "ATH","PIT","SD","SEA","SF","STL","TB","TEX","TOR","MIN","PHI","ATL","CWS","MIA","NYY","MIL")
)
sched_u <- sched26 |>
  left_join(team_map |> rename(teams_home_team_id = team_id, home_abbr = k_abbr), by = "teams_home_team_id") |>
  left_join(team_map |> rename(teams_away_team_id = team_id, away_abbr = k_abbr), by = "teams_away_team_id") |>
  filter(!is.na(home_abbr), !is.na(away_abbr)) |> group_by(game_date, away_abbr, home_abbr) |> filter(n() == 1L) |> ungroup()

tt_inn <- live_ts |> filter(inning >= 4L, inning <= 6L, game_date >= as.Date("2026-07-01")) |>
  group_by(game_pk, game_date, inning) |>
  summarise(has_bot3 = any(half_inning == "bottom" & outs_after == 3L, na.rm = TRUE),
            ts_chk = suppressWarnings(max(ts_epoch[half_inning == "bottom"], na.rm = TRUE)), .groups = "drop") |>
  filter(has_bot3, is.finite(ts_chk)) |>
  inner_join(sched_u |> mutate(matchup_str = paste0(away_abbr, home_abbr)), by = c("game_pk", "game_date"))

tt_mkts <- DBI::dbGetQuery(con, "
  SELECT ticker, event_ticker, REGEXP_EXTRACT(ticker, '-([A-Z]+)[0-9]+$', 1) AS team_abbr,
         TRY_CAST(floor_strike AS DOUBLE) AS floor_strike,
         CASE WHEN result = 'yes' THEN 1 ELSE 0 END AS y_out
  FROM read_parquet('data/raw/markets_history/kalshi/kalshi_market/series=KXMLBTEAMTOTAL/*.parquet', union_by_name=true)
  WHERE result IN ('yes', 'no') AND floor_strike IS NOT NULL
") |> as_tibble() |> mutate(
  ev_suf = sub("^KXMLBTEAMTOTAL-", "", event_ticker),
  game_date = suppressWarnings(as.Date(substr(ev_suf, 1, 7), format = "%y%b%d")),
  matchup_str = substr(ev_suf, 12, nchar(ev_suf))
) |> filter(!is.na(game_date), game_date >= as.Date("2026-07-01")) |>
  inner_join(tt_inn |> select(game_pk, game_date, matchup_str, inning, ts_chk),
             by = c("game_date", "matchup_str"), relationship = "many-to-many")
DBI::dbWriteTable(con, "tt_pairs", tt_mkts |> select(game_pk, game_date, inning, team_abbr, ts_chk, ticker, floor_strike, y_out), overwrite = TRUE)

cat("Aligning H2 KXMLBTEAMTOTAL Inn 4-6 passive NO maker windows in DuckDB...\n")
tt_h2 <- DBI::dbGetQuery(con, "
  WITH raw_c AS (
    SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
      COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
      COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask,
      COALESCE(TRY_CAST(c.yes_ask_low_dollars AS DOUBLE),   CASE WHEN TRY_CAST(c.yes_ask_low AS DOUBLE)>1   THEN TRY_CAST(c.yes_ask_low AS DOUBLE)/100.0   ELSE TRY_CAST(c.yes_ask_low AS DOUBLE) END) AS yes_ask_low,
      COALESCE(TRY_CAST(c.yes_bid_high_dollars AS DOUBLE),  CASE WHEN TRY_CAST(c.yes_bid_high AS DOUBLE)>1  THEN TRY_CAST(c.yes_bid_high AS DOUBLE)/100.0  ELSE TRY_CAST(c.yes_bid_high AS DOUBLE) END) AS yes_bid_high,
      COALESCE(TRY_CAST(c.price_low_dollars AS DOUBLE),     CASE WHEN TRY_CAST(c.price_low AS DOUBLE)>1     THEN TRY_CAST(c.price_low AS DOUBLE)/100.0     ELSE TRY_CAST(c.price_low AS DOUBLE) END) AS price_low,
      COALESCE(TRY_CAST(c.price_high_dollars AS DOUBLE),    CASE WHEN TRY_CAST(c.price_high AS DOUBLE)>1    THEN TRY_CAST(c.price_high AS DOUBLE)/100.0    ELSE TRY_CAST(c.price_high AS DOUBLE) END) AS price_high
    FROM read_parquet('data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBTEAMTOTAL/*.parquet', union_by_name=true) c
    INNER JOIN (SELECT DISTINCT ticker FROM tt_pairs) t ON c.ticker = t.ticker
  ),
  clean_c AS (SELECT * FROM raw_c WHERE yes_bid IS NOT NULL AND yes_ask IS NOT NULL AND yes_bid > 0 AND yes_ask < 1 AND yes_ask >= yes_bid),
  first_q AS (
    SELECT p.*, c.ts_c AS ts_q, c.yes_bid, c.yes_ask, (c.yes_ask - c.yes_bid) AS spread, 0.5*(c.yes_bid + c.yes_ask) AS mid,
      ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.inning, p.team_abbr, p.floor_strike ORDER BY c.ts_c ASC) AS rn
    FROM tt_pairs p INNER JOIN clean_c c ON p.ticker = c.ticker AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 300
  ),
  q0 AS (SELECT * FROM first_q WHERE rn = 1),
  fut AS (
    SELECT q.game_pk, q.inning, q.team_abbr, q.floor_strike,
      MIN(LEAST(COALESCE(c.price_low, 999.0), COALESCE(c.yes_ask_low, 999.0))) AS fut_min_px,
      MAX(GREATEST(COALESCE(c.price_high, -1.0), COALESCE(c.yes_bid_high, -1.0))) AS fut_max_px
    FROM q0 q LEFT JOIN raw_c c ON q.ticker = c.ticker AND c.ts_c > q.ts_q AND c.ts_c <= q.ts_q + 180
    GROUP BY 1, 2, 3, 4
  )
  SELECT q.*, f.fut_min_px, f.fut_max_px FROM q0 q
  LEFT JOIN fut f ON q.game_pk=f.game_pk AND q.inning=f.inning AND q.team_abbr=f.team_abbr AND q.floor_strike=f.floor_strike
") |> as_tibble() |> filter(mid >= 0.08, mid <= 0.45) |> mutate(p_heur = pmax(mid - 0.04, 0.01))

maker_df <- bind_rows(
  eval_maker_tier(k_h2,  "KXMLBKS",        "T5_All (spr<=6c, edge>=5c)",        0.00, 0.06, 0.05, "ALL", "p_m2", FALSE),
  eval_maker_tier(k_h2,  "KXMLBKS",        "T5_All (spr<=6c, edge>=5c)",        0.00, 0.06, 0.05, "ALL", "p_m2", TRUE),
  eval_maker_tier(k_h2,  "KXMLBKS",        "T5_NO_Only (spr<=6c, edge>=5c)",    0.00, 0.06, 0.05, "NO",  "p_m2", FALSE),
  eval_maker_tier(k_h2,  "KXMLBKS",        "T5_NO_Only (spr<=6c, edge>=5c)",    0.00, 0.06, 0.05, "NO",  "p_m2", TRUE),
  eval_maker_tier(k_h2,  "KXMLBKS",        "Wide_7to15c (spr 7-15c, edge>=5c)", 0.07, 0.15, 0.05, "NO",  "p_m2", FALSE),
  eval_maker_tier(tt_h2, "KXMLBTEAMTOTAL", "Inn4-6_OTM_NO (spr<=6c)",           0.00, 0.06, 0.03, "NO",  "p_heur", FALSE,
                  group_cols = c("game_pk", "team_abbr", "inning"), select_mode = "otm_closest"),
  eval_maker_tier(tt_h2, "KXMLBTEAMTOTAL", "Inn4-6_OTM_NO (spr 7-15c)",         0.07, 0.15, 0.03, "NO",  "p_heur", FALSE,
                  group_cols = c("game_pk", "team_abbr", "inning"), select_mode = "otm_closest")
)
print(maker_df |> select(series, tier, fill_rule, n_posted, n_filled, fill_rate, adv_sel_pp, maker_roi, ci_lo, ci_hi, ac2_pass))
write_parquet(maker_df, "data/gold/kalshi_2026_live_maker_adverse_selection_audit.parquet")
DBI::dbDisconnect(con, shutdown = TRUE)

cat("\n=== EXP-052: Part 3 — Generating Dark Cyber 4-Asset Figures ===\n")
theme_cyber <- theme_minimal(base_size = 12) + theme(
  plot.background = element_rect(fill = "#0D1117", color = NA), panel.background = element_rect(fill = "#0D1117", color = NA),
  panel.grid.major = element_line(color = "#21262D", linewidth = 0.4), panel.grid.minor = element_blank(),
  text = element_text(color = "#E6EDF3"), axis.text = element_text(color = "#C9D1D9"),
  plot.title = element_text(color = "#58A6FF", face = "bold", size = 14),
  plot.subtitle = element_text(color = "#8B949E", size = 10.5), legend.position = "bottom", legend.title = element_blank()
)

fig1_df <- ablation_df |> filter(model_id != "Kalshi_Midpoint")
fig1_long <- bind_rows(
  fig1_df |> transmute(model_id, tier = "T5_All (+1c)", roi = t5_1c_roi*100, lo = t5_1c_ci_lo*100, hi = t5_1c_ci_hi*100, logloss),
  fig1_df |> transmute(model_id, tier = "T5_NO_Only (+1c)", roi = t5_no_1c_roi*100, lo = t5_no_1c_ci_lo*100, hi = t5_no_1c_ci_hi*100, logloss)
)
p1 <- ggplot(fig1_long, aes(x = tier, y = roi, fill = model_id)) +
  geom_col(position = position_dodge(0.65), width = 0.58, alpha = 0.92) +
  geom_errorbar(aes(ymin = lo, ymax = hi), position = position_dodge(0.65), width = 0.18, color = "#E6EDF3", linewidth = 0.7) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#8B949E", linewidth = 0.6) +
  scale_fill_manual(values = c("M2_WhiffPost_Base" = "#58A6FF", "M4_Plus_Next3Pocket" = "#3FB950")) +
  labs(title = "EXP-052: Live KXMLBKS Upcoming-Lineup Pocket Ablation (H2 Locked Test)",
       subtitle = sprintf("M4 Delta LogLoss vs. M2 = %+.5f | next3_k_prior z = %+.2f | lineup_k_prior z = %+.2f",
                          ablation_df$delta_logloss_vs_m2[ablation_df$model_id=="M4_Plus_Next3Pocket"],
                          ablation_df$next3_z[ablation_df$model_id=="M4_Plus_Next3Pocket"],
                          ablation_df$lineup_z[ablation_df$model_id=="M4_Plus_Next3Pocket"]),
       x = NULL, y = "Fee- & Slippage-Adjusted Taker ROI (%)", caption = "MLBR Tier 5 | Strictly causal 2025-seeded batter K-rate priors | ADR-021") +
  theme_cyber
ggsave("site/figures/fig52_live_kprop_lineup_pocket_ablation.png", p1, width = 10, height = 5.6, dpi = 300, bg = "#0D1117")
saveRDS(p1, "site/figures/fig52_live_kprop_lineup_pocket_ablation.rds")
write_parquet(fig1_long, "site/figures/fig52_live_kprop_lineup_pocket_ablation.parquet")
w1 <- plot_ly(fig1_long, x = ~tier, y = ~roi, color = ~model_id, colors = c("#58A6FF", "#3FB950"), type = "bar",
              error_y = list(type = "data", symmetric = FALSE, array = ~(hi-roi), arrayminus = ~(roi-lo), color = "#E6EDF3"),
              text = ~sprintf("%s | %s | ROI: %+.2f%% [%.2f%%, %.2f%%] | LL: %.5f", model_id, tier, roi, lo, hi, logloss), hoverinfo = "text") |>
  layout(barmode = "group", title = list(text = "EXP-052: Live KXMLBKS Upcoming-Lineup Pocket Ablation", font = list(color = "#58A6FF")),
         paper_bgcolor = "#0D1117", plot_bgcolor = "#0D1117", font = list(color = "#E6EDF3"),
         xaxis = list(title = "", gridcolor = "#21262D"), yaxis = list(title = "Taker ROI (%)", gridcolor = "#21262D"))
saveWidget(w1, "site/figures/fig52_live_kprop_lineup_pocket_ablation.html", selfcontained = TRUE)
unlink("site/figures/fig52_live_kprop_lineup_pocket_ablation_files", recursive = TRUE)

fig2_df <- maker_df |> filter(!is.na(maker_roi)) |> mutate(
  label = sprintf("%s | %s [%s]", series, tier, fill_rule),
  roi_pct = maker_roi*100, lo_pct = ci_lo*100, hi_pct = ci_hi*100,
  status = ifelse(ac2_pass, "PASS (CI > 0%, Fill >= 15%)", "FAIL (Adverse Selection / Unprofitable)")
) |> arrange(roi_pct) |> mutate(label_f = factor(label, levels = label))
p2 <- ggplot(fig2_df, aes(x = label_f, y = roi_pct, color = status)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#8B949E", linewidth = 0.7) +
  geom_errorbar(aes(ymin = lo_pct, ymax = hi_pct), width = 0.22, linewidth = 0.9) + geom_point(size = 3.5) +
  geom_text(aes(y = hi_pct + 1.2, label = sprintf("%+.1f%% (fill=%.0f%%, AS=%+.1fpp)", roi_pct, fill_rate*100, adv_sel_pp)),
            size = 3.0, fontface = "bold", hjust = 0, show.legend = FALSE) +
  scale_color_manual(values = c("PASS (CI > 0%, Fill >= 15%)" = "#3FB950", "FAIL (Adverse Selection / Unprofitable)" = "#F85149")) +
  coord_flip() + expand_limits(y = max(fig2_df$hi_pct, na.rm = TRUE) + 20) +
  labs(title = "EXP-052: Passive Maker Execution & Adverse-Selection Audit (3-Min Resting Window)",
       subtitle = "0% maker fee filled orders only (AS = filled minus unfilled win-rate adverse selection in pp | 95% Game-Cluster CI)",
       x = NULL, y = "Realized Passive Maker ROI (%)", caption = "MLBR Tier 5 | H2 Locked Test (2026-07-01..2026-10-28) | ADR-021") +
  theme_cyber
ggsave("site/figures/fig52_live_maker_vs_taker_adverse_selection.png", p2, width = 10.5, height = 5.8, dpi = 300, bg = "#0D1117")
saveRDS(p2, "site/figures/fig52_live_maker_vs_taker_adverse_selection.rds")
write_parquet(fig2_df, "site/figures/fig52_live_maker_vs_taker_adverse_selection.parquet")
w2 <- plot_ly(fig2_df, y = ~as.character(label_f), x = ~roi_pct, type = "scatter", mode = "markers",
              marker = list(size = 10, color = ifelse(fig2_df$ac2_pass, "#3FB950", "#F85149")),
              error_x = list(type = "data", symmetric = FALSE, array = ~(hi_pct-roi_pct), arrayminus = ~(roi_pct-lo_pct), color = "#E6EDF3"),
              text = ~sprintf("%s | ROI: %+.2f%% [%.2f%%, %.2f%%] | Fill: %.1f%% (%d/%d) | AdvSel: %+.1f pp",
                              label, roi_pct, lo_pct, hi_pct, fill_rate*100, n_filled, n_posted, adv_sel_pp), hoverinfo = "text") |>
  layout(title = list(text = "EXP-052: Passive Maker Execution & Adverse-Selection Audit", font = list(color = "#58A6FF")),
         paper_bgcolor = "#0D1117", plot_bgcolor = "#0D1117", font = list(color = "#E6EDF3"),
         xaxis = list(title = "Realized Maker ROI (%)", gridcolor = "#21262D", zeroline = TRUE, zerolinecolor = "#8B949E"),
         yaxis = list(title = "", gridcolor = "#21262D"))
saveWidget(w2, "site/figures/fig52_live_maker_vs_taker_adverse_selection.html", selfcontained = TRUE)
unlink("site/figures/fig52_live_maker_vs_taker_adverse_selection_files", recursive = TRUE)
cat("=== EXP-052 COMPLETE ===\n")