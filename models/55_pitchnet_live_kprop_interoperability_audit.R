#!/usr/bin/env Rscript
# ==============================================================================
# EXP-055: PitchNet (Causal Pitch-Sequence Neural Network) -> R mlbr Feature Bus
#          Cross-Tier Transfer Audit on Locked 2026 H2 KXMLBKS (N = 50,710 quotes)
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

cat("=== EXP-055: Loading PitchNet Feature Bus (Python -> R) & 2026 Live Telemetry ===\n")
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

cat(sprintf("PitchNet Feature Bus join coverage on 2026 checkpoints: %.2f%%\n",
            100 * mean(!is.na(chk_bio$pn_csw_p_cum))))

# Strictly causal d < t rolling 2026 PitchNet starter skill prior (updated after every 2026 start!)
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
    # Conjugate-shrunk live PitchNet posteriors (blending d < t rolling PitchNet prior with tonight's live PitchNet pitches)
    pn_csw_post   = (pn_n_pitches_cum * pn_csw_p_cum + 40.0 * pn_dyn_csw) / (pn_n_pitches_cum + 40.0),
    pn_whiff_post = (pn_n_pitches_cum * pn_whiff_p_cum + 40.0 * pn_dyn_whiff) / (pn_n_pitches_cum + 40.0)
  )

tr_df <- chk_all |> filter(game_date <= as.Date("2026-06-30"))
te_df <- chk_all |> filter(game_date >= as.Date("2026-07-01"))

# Fit production M4 baseline via pkg/mlbr (5-fold OOF Stage-1)
m4_fit <- mlbr::fit_live_hook_survival(tr_df, newdata = te_df, cross_fit = TRUE)
te_df$mu_m4 <- m4_fit$predictions$mu_rem; alpha_m4 <- 1.0 / m4_fit$theta_rem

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

ext_live  <- fit_stage2_oof(m4_fit, tr_df, te_df, c("pn_csw_p_cum", "pn_whiff_p_cum", "pn_k_p_cum", "pn_csw_delta_inn"))
ext_prior <- fit_stage2_oof(m4_fit, tr_df, te_df, c("pn_dyn_csw", "pn_dyn_whiff"))
ext_full  <- fit_stage2_oof(m4_fit, tr_df, te_df, c("pn_csw_post", "pn_whiff_post", "pn_k_p_cum", "pn_csw_delta_inn"))

te_df$mu_pn_live  <- ext_live$mu_te
te_df$mu_pn_prior <- ext_prior$mu_te
te_df$mu_pn_full  <- ext_full$mu_te

# Join to Locked H2 KXMLBKS Quotes (exact N = 50,710 quotes, 1,158 games)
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
  select(game_pk, game_date, sp_mlbam, inning, ts_chk, k_so_far,
         mu_m4, mu_pn_live, mu_pn_prior, mu_pn_full, ticker, strike, y_out)
DBI::dbWriteTable(con, "k_pairs55", k_pairs, overwrite = TRUE)

k_h2 <- DBI::dbGetQuery(con, "
  WITH raw_c AS (
    SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
      COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
      COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask,
      COALESCE(TRY_CAST(c.volume AS DOUBLE), 0.0) AS vol_20m
    FROM read_parquet('data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet', union_by_name=true) c
    INNER JOIN (SELECT DISTINCT ticker FROM k_pairs55) t ON c.ticker = t.ticker
  ),
  clean_c AS (SELECT * FROM raw_c WHERE yes_bid IS NOT NULL AND yes_ask IS NOT NULL AND yes_bid > 0 AND yes_ask < 1 AND yes_ask >= yes_bid),
  first_q AS (
    SELECT p.*, c.ts_c AS ts_q, c.yes_bid, c.yes_ask, c.vol_20m, (c.yes_ask - c.yes_bid) AS spread, 0.5*(c.yes_bid + c.yes_ask) AS mid,
      ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.sp_mlbam, p.inning, p.strike ORDER BY c.ts_c ASC) AS rn
    FROM k_pairs55 p INNER JOIN clean_c c ON p.ticker = c.ticker AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 300
  )
  SELECT * FROM first_q WHERE rn = 1
") |> as_tibble() |> mutate(
  game_date  = as.Date(game_date),
  p_m4       = mlbr::live_count_prop_prob(k_so_far, mu_m4,       strike, overdispersion = alpha_m4),
  p_pn_live  = mlbr::live_count_prop_prob(k_so_far, mu_pn_live,  strike, overdispersion = ext_live$alpha),
  p_pn_prior = mlbr::live_count_prop_prob(k_so_far, mu_pn_prior, strike, overdispersion = ext_prior$alpha),
  p_pn_full  = mlbr::live_count_prop_prob(k_so_far, mu_pn_full,  strike, overdispersion = ext_full$alpha)
)
DBI::dbDisconnect(con, shutdown = TRUE)
cat(sprintf("H2 Locked Test quotes: %d across %d games (%d active days)\n",
            nrow(k_h2), n_distinct(k_h2$game_pk), n_distinct(k_h2$game_date)))

ll_vec <- function(p, y) { pc <- pmin(pmax(p, 1e-4), 1 - 1e-4); ifelse(y == 1L, -log(pc), -log(1 - pc)) }
boot_delta_ll <- function(df, p_cand, p_base, B = 2000L, seed = 55L) {
  d_row <- ll_vec(df[[p_cand]], df$y_out) - ll_vec(df[[p_base]], df$y_out)
  g_agg <- tibble(g = df$game_pk, d = d_row) |> group_by(g) |> summarise(s = sum(d), n = n(), .groups = "drop")
  pt <- sum(g_agg$s) / sum(g_agg$n)
  set.seed(seed); ng <- nrow(g_agg)
  bs <- replicate(B, { ix <- sample.int(ng, ng, replace = TRUE); sum(g_agg$s[ix]) / sum(g_agg$n[ix]) })
  c(point = pt, lo = unname(quantile(bs, 0.025)), hi = unname(quantile(bs, 0.975)))
}

run_replay_metrics <- function(df, p_col, tier_name = "T5", side_mode = "no_only", slip_c = 1.0, B = 2000L, seed = 55L) {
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

specs <- list(
  list(id = "M4_Base",          col = "p_m4",       desc = "Production M4 (whiff_post + next3_k_prior)"),
  list(id = "M4_PitchNet_Live", col = "p_pn_live",  desc = "M4 + Live In-Game PitchNet (CSW/Whiff/K/Delta)"),
  list(id = "M4_PitchNet_Prior",col = "p_pn_prior", desc = "M4 + Causal 2026 Rolling PitchNet Prior (d < t)"),
  list(id = "M4_PitchNet_Full", col = "p_pn_full",  desc = "M4 + Conjugate PitchNet Posterior + Live K/Delta")
)
res_rows <- lapply(specs, function(sp) {
  p_vec <- k_h2[[sp$col]]
  dl <- if (sp$id == "M4_Base") c(point = 0, lo = 0, hi = 0) else boot_delta_ll(k_h2, sp$col, "p_m4")
  r5 <- run_replay_metrics(k_h2, sp$col, "T5", "no_only", 1.0)
  r6 <- run_replay_metrics(k_h2, sp$col, "T6", "no_only", 1.0)
  tibble(
    model_id = sp$id, desc = sp$desc, n_quotes = nrow(k_h2), n_games = n_distinct(k_h2$game_pk),
    brier = mean((p_vec - k_h2$y_out)^2), logloss = mean(ll_vec(p_vec, k_h2$y_out)),
    delta_ll_vs_m4 = dl["point"], delta_ll_lo = dl["lo"], delta_ll_hi = dl["hi"],
    t5_orders = r5$n_orders, t5_roi = r5$roi, t5_lo = r5$roi_lo, t5_hi = r5$roi_hi,
    t5_bankroll = r5$end_bankroll, t5_maxdd = r5$max_dd, t5_calmar = r5$calmar,
    t6_orders = r6$n_orders, t6_roi = r6$roi, t6_bankroll = r6$end_bankroll, t6_maxdd = r6$max_dd, t6_calmar = r6$calmar,
    ac2_pass = (sp$id != "M4_Base") & (dl["point"] <= -0.00050) & (dl["hi"] < 0)
  )
})
xfer_df <- bind_rows(res_rows)
print(xfer_df |> select(model_id, logloss, delta_ll_vs_m4, delta_ll_lo, delta_ll_hi, t5_roi, t5_maxdd, t6_roi, ac2_pass))
write_parquet(xfer_df, "data/gold/pitchnet_2026_live_kprop_transfer.parquet")

cat("\nStage-2 z-values in M4_PitchNet_Full:\n")
print(round(summary(ext_full$fit)$coefficients[c("pn_csw_post","pn_whiff_post","pn_k_p_cum","pn_csw_delta_inn"), ], 4))

# --- DARK CYBER 4-ASSET FIGURES (fig55_1 & fig55_2) ---
bench_df <- read_parquet("data/gold/pitchnet_2026_pitch_level_benchmark.parquet")
b_wide <- bench_df |>
  tidyr::pivot_wider(id_cols = c(task, n_eval), names_from = model_id, values_from = c(logloss, roc_auc)) |>
  mutate(
    delta_ll_bps = (logloss_PitchNet_CausalGRU - logloss_XGB_PitchBaseline) * 1e4,
    delta_auc    = roc_auc_PitchNet_CausalGRU - roc_auc_XGB_PitchBaseline,
    winner       = ifelse(delta_ll_bps < 0, "PitchNet Causal GRU", "XGBoost Baseline")
  )

p_fig1 <- ggplot(b_wide, aes(x = reorder(task, delta_ll_bps), y = delta_ll_bps, fill = winner)) +
  geom_hline(yintercept = 0, color = "#8B949E", linetype = "dashed") +
  geom_col(width = 0.55) +
  coord_flip() +
  scale_fill_manual(values = c("PitchNet Causal GRU" = "#39D353", "XGBoost Baseline" = "#F85149")) +
  labs(title = "EXP-055: PitchNet Causal GRU vs Matched XGBoost Hist (Locked 2026 OOS, N = 818,836 Pitches)",
       subtitle = "Delta LogLoss (bps, negative = PitchNet beats XGBoost) | Trained 2020-2024 (3.35M), Val 2025 (791k)",
       x = NULL, y = "Delta LogLoss: PitchNet - XGBoost (bps)", fill = "OOS Winner") +
  theme_minimal(base_size = 12) +
  theme(plot.background = element_rect(fill = "#0D1117", color = NA),
        panel.background = element_rect(fill = "#0D1117", color = NA),
        panel.grid.major = element_line(color = "#21262D"), panel.grid.minor = element_blank(),
        text = element_text(color = "#E6EDF3"), axis.text = element_text(color = "#C9D1D9"),
        legend.position = "top")

ggsave("site/figures/fig55_pitchnet_vs_xgboost_2026_oos.png", p_fig1, width = 10, height = 5.5, dpi = 300)
saveRDS(p_fig1, "site/figures/fig55_pitchnet_vs_xgboost_2026_oos.rds")
write_parquet(b_wide, "site/figures/fig55_pitchnet_vs_xgboost_2026_oos.parquet")
w1 <- plot_ly(b_wide, y = ~task, x = ~delta_ll_bps, type = "bar", orientation = "h",
              color = ~winner, colors = c("#39D353", "#F85149"),
              text = ~sprintf("PitchNet LL=%.5f vs XGB LL=%.5f | dAUC=%+.4f",
                              logloss_PitchNet_CausalGRU, logloss_XGB_PitchBaseline, delta_auc),
              hoverinfo = "y+x+text") |>
  layout(title = list(text = "EXP-055: PitchNet Causal GRU vs XGBoost (2026 OOS Delta LogLoss bps)", font = list(color = "#E6EDF3")),
         paper_bgcolor = "#0D1117", plot_bgcolor = "#0D1117",
         xaxis = list(title = "Delta LogLoss (bps, negative = PitchNet wins)", color = "#C9D1D9", gridcolor = "#21262D"),
         yaxis = list(title = "", color = "#C9D1D9", gridcolor = "#21262D"),
         legend = list(font = list(color = "#E6EDF3")))
htmlwidgets::saveWidget(w1, "site/figures/fig55_pitchnet_vs_xgboost_2026_oos.html", selfcontained = TRUE)

p_fig2 <- ggplot(xfer_df, aes(x = factor(model_id, levels = model_id), y = delta_ll_vs_m4 * 1e4, fill = model_id)) +
  geom_hline(yintercept = 0, color = "#8B949E", linetype = "dashed") +
  geom_hline(yintercept = -5, color = "#39D353", linetype = "dotted") +
  geom_col(width = 0.55) +
  geom_errorbar(aes(ymin = delta_ll_lo * 1e4, ymax = delta_ll_hi * 1e4), width = 0.18, color = "#E6EDF3", linewidth = 0.7) +
  scale_fill_manual(values = c(M4_Base = "#58A6FF", M4_PitchNet_Live = "#A371F7", M4_PitchNet_Prior = "#F0883E", M4_PitchNet_Full = "#39D353")) +
  labs(title = "EXP-055: Python PitchNet -> R mlbr Feature Bus Transfer on Locked H2 KXMLBKS",
       subtitle = "Delta LogLoss vs Production M4 (bps, lower is better) with 95% Game-Cluster CI | Green line = -5 bps AC2 gate",
       x = NULL, y = "Delta LogLoss vs M4 (bps)") +
  theme_minimal(base_size = 12) +
  theme(plot.background = element_rect(fill = "#0D1117", color = NA),
        panel.background = element_rect(fill = "#0D1117", color = NA),
        panel.grid.major = element_line(color = "#21262D"), panel.grid.minor = element_blank(),
        text = element_text(color = "#E6EDF3"), axis.text = element_text(color = "#C9D1D9"),
        legend.position = "none")

ggsave("site/figures/fig55_pitchnet_live_kprop_transfer.png", p_fig2, width = 10, height = 5.5, dpi = 300)
saveRDS(p_fig2, "site/figures/fig55_pitchnet_live_kprop_transfer.rds")
write_parquet(xfer_df, "site/figures/fig55_pitchnet_live_kprop_transfer.parquet")
w2 <- plot_ly(xfer_df, x = ~model_id, y = ~delta_ll_vs_m4 * 1e4, type = "bar",
              marker = list(color = c("#58A6FF", "#A371F7", "#F0883E", "#39D353")),
              error_y = list(type = "data", symmetric = FALSE,
                             array = ~(delta_ll_hi - delta_ll_vs_m4) * 1e4,
                             arrayminus = ~(delta_ll_vs_m4 - delta_ll_lo) * 1e4,
                             color = "#E6EDF3"),
              text = ~sprintf("T5 ROI: %+.2f%% (MaxDD %.1f%%) | T6 ROI: %+.2f%%", 100*t5_roi, 100*t5_maxdd, 100*t6_roi),
              hoverinfo = "x+y+text") |>
  layout(title = list(text = "EXP-055: PitchNet Feature Bus Transfer into M4 (Delta LogLoss bps)", font = list(color = "#E6EDF3")),
         paper_bgcolor = "#0D1117", plot_bgcolor = "#0D1117",
         xaxis = list(title = "", color = "#C9D1D9", gridcolor = "#21262D"),
         yaxis = list(title = "Delta LogLoss vs M4 (bps)", color = "#C9D1D9", gridcolor = "#21262D"))
htmlwidgets::saveWidget(w2, "site/figures/fig55_pitchnet_live_kprop_transfer.html", selfcontained = TRUE)
cat("=== EXP-055 LIVE TRANSFER COMPLETE ===\n")
