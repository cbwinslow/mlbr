#!/usr/bin/env Rscript
# ==============================================================================
# EXP-054: Cross-Tier Feature Interoperability (Stuff+/Location+/Seq+/Stamina)
#          & Monthly Expanding-Window Refit / Concept-Drift Audit on KXMLBKS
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

cat("=== EXP-054: Loading 2026 Live Telemetry, Prior-Season Tier-1/2 Traits & H2 KXMLBKS Quotes ===\n")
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
  mutate(bp_pitches_3d = coalesce(bp_pitches_3d, 0.0), bp_pitches_7d = coalesce(bp_pitches_7d, 0.0),
         next3_k_prior = coalesce(next3_k_prior, 0.224))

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

# Strictly causal 2025 Tier-1 & Tier-2 traits (Studies 03, 13, 21)
t1_stuff <- read_parquet("models/stuff04_pitcher_stuff_vs_location_scatter.parquet") |>
  transmute(sp_mlbam = as.integer(pitcher), stuff_plus_25 = as.numeric(stuff_plus),
            location_plus_25 = as.numeric(location_plus)) |>
  distinct(sp_mlbam, .keep_all = TRUE)

t1_seq <- read_parquet("models/seq03_pitcher_entropy_vs_seq_plus_leaderboard.parquet") |>
  transmute(sp_mlbam = as.integer(pitcher), seq_plus_25 = as.numeric(seq_plus),
            entropy_25 = as.numeric(count_entropy_bits)) |>
  distinct(sp_mlbam, .keep_all = TRUE)

t2_stam <- read_parquet("models/fat03_starter_stamina_leaderboard_2025.parquet") |>
  transmute(sp_mlbam = as.integer(pitcher_mlbam), stamina_25 = as.numeric(velo_retention_mph)) |>
  distinct(sp_mlbam, .keep_all = TRUE)

chk_all <- chk_bio |>
  left_join(sp_prior, by = c("sp_mlbam", "game_date")) |>
  left_join(t1_stuff, by = "sp_mlbam") |>
  left_join(t1_seq,   by = "sp_mlbam") |>
  left_join(t2_stam,  by = "sp_mlbam") |>
  mutate(
    dyn_k = coalesce(dyn_k, 0.225), dyn_csw = coalesce(dyn_csw, 0.285),
    dyn_whiff = coalesce(dyn_whiff, 0.115), mu_so = coalesce(mu_so, 4.8),
    has_stuff_25   = as.integer(!is.na(stuff_plus_25)),
    has_seq_25     = as.integer(!is.na(seq_plus_25)),
    has_stamina_25 = as.integer(!is.na(stamina_25))
  )

# Standardize Tier-1/2 traits strictly using H1 training mean/SD (missing rookies/callups -> 0.0 neutral)
tr_mask <- chk_all$game_date <= as.Date("2026-06-30")
z_scale <- function(x, mask) {
  mu <- mean(x[mask], na.rm = TRUE)
  sdv <- sd(x[mask], na.rm = TRUE)
  if (!is.finite(sdv) || sdv <= 0) sdv <- 1.0
  ifelse(is.finite(x), (x - mu) / sdv, 0.0)
}
chk_all <- chk_all |> mutate(
  stuff_z    = z_scale(stuff_plus_25, tr_mask),
  location_z = z_scale(location_plus_25, tr_mask),
  seq_z      = z_scale(seq_plus_25, tr_mask),
  entropy_z  = z_scale(entropy_25, tr_mask),
  stamina_z  = z_scale(stamina_25, tr_mask)
)

tr_df <- chk_all |> filter(game_date <= as.Date("2026-06-30"))
te_df <- chk_all |> filter(game_date >= as.Date("2026-07-01"))
cat(sprintf("2025 trait coverage on H2 checkpoints: Stuff+=%.1f%% | Seq+=%.1f%% | Stamina=%.1f%%\n",
            100 * mean(te_df$has_stuff_25), 100 * mean(te_df$has_seq_25), 100 * mean(te_df$has_stamina_25)))

# Fit production M4 baseline via pkg/mlbr
m4_fit <- mlbr::fit_live_hook_survival(tr_df, newdata = te_df, cross_fit = TRUE)
te_df$mu_m4 <- m4_fit$predictions$mu_rem; alpha_m4 <- 1.0 / m4_fit$theta_rem

# Helper to fit Stage-2 NB extension with extra cross-tier covariates (keeping Stage-1 hook + rem_bf identical)
fit_stage2_ext <- function(base_fit, tr_dat, te_dat, extra_terms) {
  # Use exact 5-fold OOF Stage-1 training frame stored inside base_fit$fit_k_rem$model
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

ext_stuff <- fit_stage2_ext(m4_fit, tr_df, te_df, c("stuff_z", "location_z"))
ext_seq   <- fit_stage2_ext(m4_fit, tr_df, te_df, c("stuff_z", "location_z", "seq_z", "entropy_z"))
ext_all   <- fit_stage2_ext(m4_fit, tr_df, te_df, c("stuff_z", "location_z", "seq_z", "entropy_z", "stamina_z"))

te_df$mu_stuff <- ext_stuff$mu_te
te_df$mu_seq   <- ext_seq$mu_te
te_df$mu_all   <- ext_all$mu_te

# Part 2: Monthly Expanding-Window Refit (Jul = H1 fit, Aug = H1+Jul, Sep-Oct = H1+Jul-Aug)
cat("=== EXP-054: Fitting Monthly Expanding-Window M4 Models (Jul / Aug / Sep-Oct) ===\n")
fit_jul <- m4_fit
tr_aug  <- chk_all |> filter(game_date <= as.Date("2026-07-31"))
te_aug  <- te_df   |> filter(game_date >= as.Date("2026-08-01"), game_date <= as.Date("2026-08-31"))
fit_aug <- mlbr::fit_live_hook_survival(tr_aug, newdata = te_aug, cross_fit = TRUE)

tr_sep  <- chk_all |> filter(game_date <= as.Date("2026-08-31"))
te_sep  <- te_df   |> filter(game_date >= as.Date("2026-09-01"))
fit_sep <- mlbr::fit_live_hook_survival(tr_sep, newdata = te_sep, cross_fit = TRUE)

te_df <- te_df |> mutate(
  month_bin = case_when(
    game_date <= as.Date("2026-07-31") ~ "2026-07 (Jul)",
    game_date <= as.Date("2026-08-31") ~ "2026-08 (Aug)",
    TRUE                               ~ "2026-09+ (Sep-Oct)"
  ),
  mu_exp = mu_m4,
  alpha_exp = alpha_m4
)
idx_aug <- which(te_df$game_date >= as.Date("2026-08-01") & te_df$game_date <= as.Date("2026-08-31"))
idx_sep <- which(te_df$game_date >= as.Date("2026-09-01"))
te_df$mu_exp[idx_aug]    <- fit_aug$predictions$mu_rem
te_df$alpha_exp[idx_aug] <- 1.0 / fit_aug$theta_rem
te_df$mu_exp[idx_sep]    <- fit_sep$predictions$mu_rem
te_df$alpha_exp[idx_sep] <- 1.0 / fit_sep$theta_rem

# Join to Locked H2 KXMLBKS Quotes (exact EXP-053 parity: N = 50,710 quotes, 1,158 games)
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
  select(game_pk, game_date, month_bin, sp_mlbam, inning, ts_chk, k_so_far,
         mu_m4, mu_stuff, mu_seq, mu_all, mu_exp, alpha_exp, ticker, strike, y_out)
DBI::dbWriteTable(con, "k_pairs54", k_pairs, overwrite = TRUE)

k_h2 <- DBI::dbGetQuery(con, "
  WITH raw_c AS (
    SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
      COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
      COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask,
      COALESCE(TRY_CAST(c.volume AS DOUBLE), 0.0) AS vol_20m
    FROM read_parquet('data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet', union_by_name=true) c
    INNER JOIN (SELECT DISTINCT ticker FROM k_pairs54) t ON c.ticker = t.ticker
  ),
  clean_c AS (SELECT * FROM raw_c WHERE yes_bid IS NOT NULL AND yes_ask IS NOT NULL AND yes_bid > 0 AND yes_ask < 1 AND yes_ask >= yes_bid),
  first_q AS (
    SELECT p.*, c.ts_c AS ts_q, c.yes_bid, c.yes_ask, c.vol_20m, (c.yes_ask - c.yes_bid) AS spread, 0.5*(c.yes_bid + c.yes_ask) AS mid,
      ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.sp_mlbam, p.inning, p.strike ORDER BY c.ts_c ASC) AS rn
    FROM k_pairs54 p INNER JOIN clean_c c ON p.ticker = c.ticker AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 300
  )
  SELECT * FROM first_q WHERE rn = 1
") |> as_tibble() |> mutate(
  game_date = as.Date(game_date),
  p_m4    = mlbr::live_count_prop_prob(k_so_far, mu_m4,    strike, overdispersion = alpha_m4),
  p_stuff = mlbr::live_count_prop_prob(k_so_far, mu_stuff, strike, overdispersion = ext_stuff$alpha),
  p_seq   = mlbr::live_count_prop_prob(k_so_far, mu_seq,   strike, overdispersion = ext_seq$alpha),
  p_all   = mlbr::live_count_prop_prob(k_so_far, mu_all,   strike, overdispersion = ext_all$alpha),
  p_exp   = mlbr::live_count_prop_prob(k_so_far, mu_exp,   strike, overdispersion = alpha_exp)
)
DBI::dbDisconnect(con, shutdown = TRUE)
cat(sprintf("H2 Locked Test quotes: %d across %d games (%d active days)\n",
            nrow(k_h2), n_distinct(k_h2$game_pk), n_distinct(k_h2$game_date)))

# Game-cluster bootstrap helper for Delta LogLoss
ll_vec <- function(p, y) {
  pc <- pmin(pmax(p, 1e-4), 1 - 1e-4)
  ifelse(y == 1L, -log(pc), -log(1 - pc))
}
boot_delta_ll <- function(df, p_cand, p_base, B = 2000L, seed = 54L) {
  d_row <- ll_vec(df[[p_cand]], df$y_out) - ll_vec(df[[p_base]], df$y_out)
  g_agg <- tibble(g = df$game_pk, d = d_row) |>
    group_by(g) |> summarise(s = sum(d), n = n(), .groups = "drop")
  pt <- sum(g_agg$s) / sum(g_agg$n)
  set.seed(seed)
  ng <- nrow(g_agg)
  bs <- replicate(B, {
    ix <- sample.int(ng, ng, replace = TRUE)
    sum(g_agg$s[ix]) / sum(g_agg$n[ix])
  })
  c(point = pt, lo = unname(quantile(bs, 0.025)), hi = unname(quantile(bs, 0.975)))
}

run_replay_metrics <- function(df, p_col, tier_name = "T5", side_mode = "no_only", slip_c = 1.0, B = 2000L, seed = 54L) {
  cfg <- parse_cli_args(c("--tier", tier_name, "--kelly", "0.02", "--cap", "0.005",
                          "--max-daily-risk", "0.25", "--slippage-c", as.character(slip_c),
                          "--side", side_mode))
  inp <- df |> mutate(p_model = .data[[p_col]])
  sigs <- score_and_select_orders(inp, cfg)
  if (identical(side_mode, "no_only")) sigs <- sigs |> filter(side == "NO")
  res  <- size_and_settle_paper_orders(sigs, cfg)
  ord  <- res$orders |> filter(contracts > 0L); dy <- res$daily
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

# --- PART 1 RESULTS: Cross-Tier Feature Interoperability ---
cat("\n=== PART 1: Cross-Tier Feature Interoperability (H2 Locked Test) ===\n")
p1_specs <- list(
  list(id = "M4_Base",     col = "p_m4",    traits = "whiff_post + next3_k_prior (production)"),
  list(id = "M4_StuffLoc", col = "p_stuff", traits = "M4 + 2025 Stuff+ & Location+"),
  list(id = "M4_StuffSeq", col = "p_seq",   traits = "M4 + Stuff+/Loc+ + Seq+ & Entropy"),
  list(id = "M4_AllTiers", col = "p_all",   traits = "M4 + Stuff+/Loc+/Seq+/Entropy + Stamina")
)
p1_rows <- lapply(p1_specs, function(sp) {
  p_vec <- k_h2[[sp$col]]
  ll <- mean(ll_vec(p_vec, k_h2$y_out))
  br <- mean((p_vec - k_h2$y_out)^2)
  dl <- if (sp$id == "M4_Base") c(point = 0, lo = 0, hi = 0) else boot_delta_ll(k_h2, sp$col, "p_m4")
  rp <- run_replay_metrics(k_h2, sp$col, "T5", "no_only", 1.0)
  tibble(
    model_id = sp$id, traits = sp$traits, n_quotes = nrow(k_h2), n_games = n_distinct(k_h2$game_pk),
    brier = br, logloss = ll,
    delta_ll_vs_m4 = dl["point"], delta_ll_lo = dl["lo"], delta_ll_hi = dl["hi"],
    t5_no_1c_orders = rp$n_orders, t5_no_1c_roi = rp$roi, t5_no_1c_lo = rp$roi_lo, t5_no_1c_hi = rp$roi_hi,
    t5_no_1c_bankroll = rp$end_bankroll, t5_no_1c_maxdd = rp$max_dd, t5_no_1c_calmar = rp$calmar,
    ac1_pass = (sp$id != "M4_Base") & (dl["point"] <= -0.00050) & (dl["hi"] < 0)
  )
})
p1_df <- bind_rows(p1_rows)
print(p1_df |> select(model_id, logloss, delta_ll_vs_m4, delta_ll_lo, delta_ll_hi, t5_no_1c_roi, t5_no_1c_maxdd, ac1_pass))
write_parquet(p1_df, "data/gold/kalshi_2026_live_kprop_cross_tier_ablation.parquet")

cat("\nStage-2 z-values for 2025 Tier-1/2 traits in M4_AllTiers:\n")
print(round(summary(ext_all$fit)$coefficients[c("stuff_z","location_z","seq_z","entropy_z","stamina_z"), ], 4))

# --- PART 2 RESULTS: Monthly Expanding-Window Refit & Drift ---
cat("\n=== PART 2: Monthly Expanding-Window Refit & Concept-Drift Audit ===\n")
drift_rows <- lapply(unique(k_h2$month_bin), function(mb) {
  sub <- k_h2 |> filter(month_bin == mb)
  dl <- boot_delta_ll(sub, "p_exp", "p_m4")
  r_stat <- run_replay_metrics(sub, "p_m4",  "T5", "no_only", 1.0)
  r_exp  <- run_replay_metrics(sub, "p_exp", "T5", "no_only", 1.0)
  tibble(
    month_bin = mb, n_quotes = nrow(sub), n_games = n_distinct(sub$game_pk),
    ll_static = mean(ll_vec(sub$p_m4, sub$y_out)),
    ll_expand = mean(ll_vec(sub$p_exp, sub$y_out)),
    delta_ll_exp_vs_stat = dl["point"], delta_ll_lo = dl["lo"], delta_ll_hi = dl["hi"],
    bias_static = mean(sub$p_m4 - sub$y_out),
    bias_expand = mean(sub$p_exp - sub$y_out),
    t5_roi_static = r_stat$roi, t5_roi_expand = r_exp$roi,
    t5_orders_static = r_stat$n_orders, t5_orders_expand = r_exp$n_orders
  )
})
drift_df <- bind_rows(drift_rows)
print(drift_df)
write_parquet(drift_df, "data/gold/kalshi_2026_live_kprop_monthly_drift_profile.parquet")

# Combined Aug-Oct post-refit window + full H2 summary across T5/T6 (+1c/+2c)
k_augoct <- k_h2 |> filter(game_date >= as.Date("2026-08-01"))
dl_augoct <- boot_delta_ll(k_augoct, "p_exp", "p_m4")
dl_full   <- boot_delta_ll(k_h2,     "p_exp", "p_m4")

refit_grid <- expand.grid(
  window = c("Aug-Oct (Post-Refit)", "Full H2 (Jul-Oct)"),
  model  = c("M4_Static_H1", "M4_Expanding_Monthly"),
  tier   = c("T5", "T6"),
  slip_c = c(1.0, 2.0),
  stringsAsFactors = FALSE
)
refit_rows <- lapply(seq_len(nrow(refit_grid)), function(i) {
  g <- refit_grid[i, ]
  sub <- if (g$window == "Aug-Oct (Post-Refit)") k_augoct else k_h2
  pc  <- if (g$model == "M4_Static_H1") "p_m4" else "p_exp"
  dl  <- if (g$model == "M4_Static_H1") c(point = 0, lo = 0, hi = 0) else if (g$window == "Aug-Oct (Post-Refit)") dl_augoct else dl_full
  rp  <- run_replay_metrics(sub, pc, g$tier, "no_only", g$slip_c)
  tibble(
    window = g$window, model_id = g$model, tier = g$tier, slip_c = g$slip_c,
    n_quotes = nrow(sub), n_games = n_distinct(sub$game_pk),
    logloss = mean(ll_vec(sub[[pc]], sub$y_out)),
    delta_ll_vs_static = dl["point"], delta_ll_lo = dl["lo"], delta_ll_hi = dl["hi"],
    n_orders = rp$n_orders, roi = rp$roi, roi_lo = rp$roi_lo, roi_hi = rp$roi_hi,
    end_bankroll = rp$end_bankroll, max_dd = rp$max_dd, calmar = rp$calmar
  )
})
refit_df <- bind_rows(refit_rows)
print(refit_df |> select(window, model_id, tier, slip_c, logloss, delta_ll_vs_static, roi, max_dd, calmar))
write_parquet(refit_df, "data/gold/kalshi_2026_live_kprop_monthly_refit_audit.parquet")

# --- FIGURES (Dark Cyber 4-Asset Preservation via native plotly::plot_ly) ---
cat("\n=== Generating EXP-054 Dark Cyber 4-Asset Figures ===\n")
p_fig1 <- ggplot(p1_df, aes(x = factor(model_id, levels = p1_df$model_id), y = delta_ll_vs_m4 * 10000, fill = model_id)) +
  geom_hline(yintercept = 0, color = "#8B949E", linetype = "dashed") +
  geom_hline(yintercept = -5, color = "#39D353", linetype = "dotted") +
  geom_col(width = 0.55) +
  geom_errorbar(aes(ymin = delta_ll_lo * 10000, ymax = delta_ll_hi * 10000), width = 0.18, color = "#E6EDF3", linewidth = 0.7) +
  scale_fill_manual(values = c(M4_Base = "#58A6FF", M4_StuffLoc = "#A371F7", M4_StuffSeq = "#F0883E", M4_AllTiers = "#39D353")) +
  labs(title = "EXP-054: Cross-Tier Feature Interoperability Ablation (H2 Locked KXMLBKS)",
       subtitle = "Delta LogLoss vs Production M4 (bps, lower is better) with 95% Game-Cluster Bootstrap CI | Green line = -5 bps AC1 gate",
       x = NULL, y = "Delta LogLoss vs M4 (bps)") +
  theme_minimal(base_size = 12) +
  theme(plot.background = element_rect(fill = "#0D1117", color = NA),
        panel.background = element_rect(fill = "#0D1117", color = NA),
        panel.grid.major = element_line(color = "#21262D"),
        panel.grid.minor = element_blank(),
        text = element_text(color = "#E6EDF3"), axis.text = element_text(color = "#C9D1D9"),
        legend.position = "none")

ggsave("site/figures/fig54_cross_tier_interoperability_ablation.png", p_fig1, width = 10, height = 5.5, dpi = 300)
saveRDS(p_fig1, "site/figures/fig54_cross_tier_interoperability_ablation.rds")
write_parquet(p1_df, "site/figures/fig54_cross_tier_interoperability_ablation.parquet")
w1 <- plot_ly(p1_df, x = ~model_id, y = ~delta_ll_vs_m4 * 10000, type = "bar",
              marker = list(color = c("#58A6FF", "#A371F7", "#F0883E", "#39D353")),
              error_y = list(type = "data", symmetric = FALSE,
                             array = ~(delta_ll_hi - delta_ll_vs_m4) * 10000,
                             arrayminus = ~(delta_ll_vs_m4 - delta_ll_lo) * 10000,
                             color = "#E6EDF3"),
              text = ~sprintf("ROI: %+.2f%% | MaxDD: %.1f%%", 100*t5_no_1c_roi, 100*t5_no_1c_maxdd),
              hoverinfo = "x+y+text") |>
  layout(title = list(text = "EXP-054: Cross-Tier Interoperability Ablation (Delta LogLoss bps vs M4)", font = list(color = "#E6EDF3")),
         paper_bgcolor = "#0D1117", plot_bgcolor = "#0D1117",
         xaxis = list(title = "", color = "#C9D1D9", gridcolor = "#21262D"),
         yaxis = list(title = "Delta LogLoss vs M4 (bps)", color = "#C9D1D9", gridcolor = "#21262D"))
htmlwidgets::saveWidget(w1, "site/figures/fig54_cross_tier_interoperability_ablation.html", selfcontained = TRUE)

drift_long <- bind_rows(
  drift_df |> transmute(month_bin, model = "M4_Static_H1", logloss = ll_static, roi = t5_roi_static, bias = bias_static),
  drift_df |> transmute(month_bin, model = "M4_Expanding_Monthly", logloss = ll_expand, roi = t5_roi_expand, bias = bias_expand)
)
p_fig2 <- ggplot(drift_long, aes(x = month_bin, y = roi * 100, fill = model)) +
  geom_col(position = position_dodge(0.6), width = 0.52) +
  scale_fill_manual(values = c(M4_Static_H1 = "#58A6FF", M4_Expanding_Monthly = "#39D353")) +
  labs(title = "EXP-054: Monthly Expanding-Window Refit vs Static H1 Fit (T5 NO-Only +1c)",
       subtitle = "Month-by-month H2 locked execution ROI (%) — Jul (identical H1 fit), Aug (H1+Jul refit), Sep-Oct (H1+Jul-Aug refit)",
       x = NULL, y = "T5 NO-Only (+1c) ROI (%)", fill = "Fit Cadence") +
  theme_minimal(base_size = 12) +
  theme(plot.background = element_rect(fill = "#0D1117", color = NA),
        panel.background = element_rect(fill = "#0D1117", color = NA),
        panel.grid.major = element_line(color = "#21262D"),
        panel.grid.minor = element_blank(),
        text = element_text(color = "#E6EDF3"), axis.text = element_text(color = "#C9D1D9"),
        legend.position = "top")

ggsave("site/figures/fig54_monthly_expanding_refit_drift.png", p_fig2, width = 10, height = 5.5, dpi = 300)
saveRDS(p_fig2, "site/figures/fig54_monthly_expanding_refit_drift.rds")
write_parquet(drift_long, "site/figures/fig54_monthly_expanding_refit_drift.parquet")
w2 <- plot_ly(drift_long, x = ~month_bin, y = ~roi * 100, color = ~model,
              colors = c("#39D353", "#58A6FF"), type = "bar",
              text = ~sprintf("LL: %.5f | Bias: %+.3f", logloss, bias), hoverinfo = "x+y+text+name") |>
  layout(barmode = "group",
         title = list(text = "EXP-054: Monthly Expanding-Window Refit vs Static H1 (T5 NO-Only +1c ROI %)", font = list(color = "#E6EDF3")),
         paper_bgcolor = "#0D1117", plot_bgcolor = "#0D1117",
         xaxis = list(title = "", color = "#C9D1D9", gridcolor = "#21262D"),
         yaxis = list(title = "ROI (%)", color = "#C9D1D9", gridcolor = "#21262D"),
         legend = list(font = list(color = "#E6EDF3")))
htmlwidgets::saveWidget(w2, "site/figures/fig54_monthly_expanding_refit_drift.html", selfcontained = TRUE)
cat("=== EXP-054 COMPLETE ===\n")
