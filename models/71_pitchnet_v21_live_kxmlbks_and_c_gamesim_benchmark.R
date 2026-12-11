#!/usr/bin/env Rscript
# ==============================================================================
# EXP-071: PitchNet v2.1 Silver Live Telemetry + Native C99 GameSimulator v2
#          Pre-Game K Priors on Real-Price 2026 Kalshi KXMLBKS Markets
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(DBI)
  library(data.table)
})

t0 <- proc.time()
lake <- default_lake()
setwd(lake)
out_dir <- file.path(lake, "data", "processed")
source("R/live_kprop_paper_trader.R")
source("R/live_kprop_research.R")

cat("=== EXP-071: PitchNet v2.1 Live Telemetry + C99 GameSimulator v2 on Real 2026 KXMLBKS ===\n")

con <- lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

# ------------------------------------------------------------------------------
# 1. Build Canonical 2026 Live K-Prop Checkpoints (Innings 1-5) via shared lib
# ------------------------------------------------------------------------------
cat("-> [1/5] Building canonical 2026 live K-prop checkpoints (innings 1-5)...\n")
bat_seed <- load_prior_season_batter_seed(lake)
sched26 <- open_dataset("data/raw/mlbmeta/schedule-2026.parquet") |>
  select(game_pk, game_date = official_date, teams_home_team_id, teams_away_team_id) |>
  mutate(game_date = as.Date(game_date)) |>
  distinct(game_pk, .keep_all = TRUE) |>
  collect()

live_ts <- open_dataset("data/raw/mlbmeta/live_pitch_timestamps/season=2026") |>
  collect() |>
  mutate(
    game_date = as.Date(game_date),
    ts_epoch = if (inherits(pitch_end_ts, "POSIXt")) as.numeric(pitch_end_ts)
               else suppressWarnings(as.numeric(as.POSIXct(pitch_end_ts, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")))
  ) |>
  filter(!is.na(ts_epoch))

chk_base <- build_live_kprop_checkpoints(live_ts, sched26, bat_seed)
cat(sprintf("   Base checkpoints: %d rows across %d games (H1=%d, H2=%d)\n",
            nrow(chk_base), n_distinct(chk_base$game_pk),
            sum(chk_base$game_date <= as.Date("2026-06-30")),
            sum(chk_base$game_date >= as.Date("2026-07-01"))))

# ------------------------------------------------------------------------------
# 2. Join Silver PitchNet v1, Silver PitchNet v2.1 (Strictly Causal Cum-Inning),
#    and Native C99 GameSimulator v2 Pre-Game Starter K Expectations
# ------------------------------------------------------------------------------
cat("-> [2/5] Joining PitchNet v1 bus, Silver v_statcast_pitchnet_v21 & C99 pre-game K priors...\n")

# PitchNet v1 bus (exact EXP-056 baseline)
pn1_bus <- read_parquet("data/silver/feature_bus/pitchnet_live_2026.parquet") |>
  transmute(
    game_pk = as.integer(game_pk),
    sp_mlbam = as.integer(pitcher_id),
    half_inning = tolower(as.character(half_inning)),
    inning = as.integer(inning),
    pn1_n = pn_n_pitches_cum,
    pn1_csw_p = pn_csw_p_cum,
    pn1_whiff_p = pn_whiff_p_cum,
    pn1_k_p = pn_k_p_cum,
    pn1_csw_delta = pn_csw_delta_inn
  )

# Silver PitchNet v2.1 strictly causal cumulative end-of-inning telemetry (2026)
pn21_inn <- DBI::dbGetQuery(con, "
  WITH p_inn AS (
    SELECT
      CAST(p.game_pk AS INTEGER) AS game_pk,
      CAST(p.pitcher AS INTEGER) AS sp_mlbam,
      CASE WHEN s.inning_topbot = 'Top' THEN 'top' ELSE 'bottom' END AS half_inning,
      CAST(s.inning AS INTEGER) AS inning,
      COUNT(*) AS n_p,
      SUM(p.pn21_p_cs + p.pn21_p_whiff) AS sum_csw,
      SUM(p.pn21_p_whiff) AS sum_whiff,
      SUM(p.pn21_p_k) AS sum_k,
      SUM(p.pn21_ewoba_bip) AS sum_ewoba,
      SUM(p.pn21_next_entropy) AS sum_ent
    FROM v_statcast_pitchnet_v21 p
    INNER JOIN v_statcast s
      ON p.game_year = s.game_year
     AND p.game_pk = s.game_pk
     AND p.at_bat_number = s.at_bat_number
     AND p.pitch_number = s.pitch_number
    WHERE p.game_year = 2026 AND p.game_type = 'R' AND s.inning BETWEEN 1 AND 5
    GROUP BY p.game_pk, p.pitcher, s.inning_topbot, s.inning
  )
  SELECT
    game_pk, sp_mlbam, half_inning, inning,
    SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_n_cum,
    SUM(sum_csw) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) /
      SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_csw_cum,
    SUM(sum_whiff) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) /
      SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_whiff_cum,
    SUM(sum_k) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) /
      SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_k_cum,
    SUM(sum_ewoba) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) /
      SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_ewoba_cum,
    SUM(sum_ent) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) /
      SUM(n_p) OVER (PARTITION BY game_pk, sp_mlbam, half_inning ORDER BY inning) AS pn21_ent_cum
  FROM p_inn
") |> as_tibble()

# Native C99 GameSimulator v2 pre-game starter K expectation (D2_Orthogonal_OAA)
c99_raw <- read_parquet(file.path(out_dir, "exp069_arm_preds_2026.parquet")) |>
  filter(arm == "D2_Orthogonal_OAA")
c99_k <- bind_rows(
  c99_raw |> transmute(game_pk = as.integer(game_id), half_inning = "top",
                       c99_mu_k = mean_home_sp_k, c99_sd_k = sd_home_sp_k, c99_p_k6 = p_home_k_ge),
  c99_raw |> transmute(game_pk = as.integer(game_id), half_inning = "bottom",
                       c99_mu_k = mean_away_sp_k, c99_sd_k = sd_away_sp_k, c99_p_k6 = p_away_k_ge)
)

chk_j <- chk_base |>
  left_join(pn1_bus, by = c("game_pk", "sp_mlbam", "half_inning", "inning")) |>
  left_join(pn21_inn, by = c("game_pk", "sp_mlbam", "half_inning", "inning")) |>
  left_join(c99_k, by = c("game_pk", "half_inning"))

# Strictly causal d < t rolling 2026 PitchNet v1 & v2.1 priors
make_causal_pn_prior <- function(df, n_col, csw_col, wh_col, ew_col = NULL, prefix = "pn1") {
  g_end <- df |>
    filter(!is.na(.data[[n_col]])) |>
    group_by(sp_mlbam, game_date, game_pk) |>
    summarise(
      p_end = max(.data[[n_col]]),
      csw_end = .data[[csw_col]][which.max(inning)] * max(.data[[n_col]]),
      wh_end = .data[[wh_col]][which.max(inning)] * max(.data[[n_col]]),
      ew_end = if (!is.null(ew_col)) .data[[ew_col]][which.max(inning)] * max(.data[[n_col]]) else 0.0,
      .groups = "drop"
    ) |>
    group_by(sp_mlbam, game_date) |>
    summarise(p = sum(p_end), csw = sum(csw_end), wh = sum(wh_end), ew = sum(ew_end), .groups = "drop") |>
    arrange(sp_mlbam, game_date) |>
    group_by(sp_mlbam) |>
    mutate(
      cum_p = cumsum(p) - p, cum_csw = cumsum(csw) - csw, cum_wh = cumsum(wh) - wh, cum_ew = cumsum(ew) - ew,
      dyn_csw = (cum_csw + 150.0 * 0.285) / (cum_p + 150.0),
      dyn_wh = (cum_wh + 150.0 * 0.115) / (cum_p + 150.0),
      dyn_ew = (cum_ew + 150.0 * 0.315) / (cum_p + 150.0)
    ) |>
    ungroup()
  out <- g_end |> select(sp_mlbam, game_date, dyn_csw, dyn_wh, dyn_ew)
  names(out)[3:5] <- paste0(prefix, c("_dyn_csw", "_dyn_wh", "_dyn_ew"))
  out
}

pr_pn1 <- make_causal_pn_prior(chk_j, "pn1_n", "pn1_csw_p", "pn1_whiff_p", NULL, "pn1")
pr_pn21 <- make_causal_pn_prior(chk_j, "pn21_n_cum", "pn21_csw_cum", "pn21_whiff_cum", "pn21_ewoba_cum", "pn21")

chk_all <- chk_j |>
  left_join(pr_pn1, by = c("sp_mlbam", "game_date")) |>
  left_join(pr_pn21, by = c("sp_mlbam", "game_date")) |>
  mutate(
    pn1_n = coalesce(pn1_n, 0),
    pn1_dyn_csw = coalesce(pn1_dyn_csw, 0.285), pn1_dyn_wh = coalesce(pn1_dyn_wh, 0.115),
    pn1_csw_post = (pn1_n * coalesce(pn1_csw_p, pn1_dyn_csw) + 40.0 * pn1_dyn_csw) / (pn1_n + 40.0),
    pn1_wh_post  = (pn1_n * coalesce(pn1_whiff_p, pn1_dyn_wh) + 40.0 * pn1_dyn_wh) / (pn1_n + 40.0),
    pn1_k_p      = coalesce(pn1_k_p, 0.055),
    pn1_csw_delta = coalesce(pn1_csw_delta, 0.0),

    pn21_n = coalesce(pn21_n_cum, 0),
    pn21_dyn_csw = coalesce(pn21_dyn_csw, 0.285), pn21_dyn_wh = coalesce(pn21_dyn_wh, 0.115),
    pn21_dyn_ew  = coalesce(pn21_dyn_ew, 0.315),
    pn21_csw_post = (pn21_n * coalesce(pn21_csw_cum, pn21_dyn_csw) + 40.0 * pn21_dyn_csw) / (pn21_n + 40.0),
    pn21_wh_post  = (pn21_n * coalesce(pn21_whiff_cum, pn21_dyn_wh) + 40.0 * pn21_dyn_wh) / (pn21_n + 40.0),
    pn21_k_p      = coalesce(pn21_k_cum, 0.055),
    pn21_ew_post  = (pn21_n * coalesce(pn21_ewoba_cum, pn21_dyn_ew) + 40.0 * pn21_dyn_ew) / (pn21_n + 40.0),
    pn21_ent_post = (pn21_n * coalesce(pn21_ent_cum, 1.35) + 40.0 * 1.35) / (pn21_n + 40.0),

    c99_mu_k = coalesce(c99_mu_k, mu_so),
    c99_mu_diff = c99_mu_k - mu_so
  )

tr_df <- chk_all |> filter(game_date <= as.Date("2026-06-30"))
te_df <- chk_all |> filter(game_date >= as.Date("2026-07-01"))

# ------------------------------------------------------------------------------
# 3. Fit Live Hook-Survival + Stage-2 Remaining-K Models Strictly on H1 (<= 2026-06-30)
# ------------------------------------------------------------------------------
cat("-> [3/5] Fitting M4, PN1, PN2.1, and C99-Prior models strictly on H1...\n")
base_fit <- mlbr::fit_live_hook_survival(tr_df, newdata = te_df, cross_fit = TRUE)

fit_stage2 <- function(bf, tr_dat, te_dat, extra_terms) {
  tr_f <- as.data.frame(bf$fit_k_rem$model)
  m_csw_v   <- if (!is.null(bf$m_csw)) bf$m_csw else 60.0
  m_k_v     <- if (!is.null(bf$m_k)) bf$m_k else 12.0
  m_whiff_v <- if (!is.null(bf$m_whiff)) bf$m_whiff else 40.0
  use_bp_v  <- isTRUE(bf$used_bullpen) || isTRUE(bf$used_bp)
  te_f <- mlbr:::prepare_live_survival_features(te_dat, train_inns = bf$train_inns,
                                                m_csw = m_csw_v, m_k = m_k_v, m_whiff = m_whiff_v,
                                                use_bp = use_bp_v, use_whiff = TRUE, use_next3 = TRUE)
  te_preds <- mlbr::predict_live_hook_survival(bf, te_dat)
  te_f$e_rem_bf     <- pmax(te_preds$e_rem_bf, 0.25)
  te_f$log_e_rem_bf <- log(te_f$e_rem_bf)
  te_f$p_hook_next  <- te_preds$p_hook_next
  for (v in extra_terms) {
    tr_f[[v]] <- tr_dat[[v]]
    te_f[[v]] <- te_dat[[v]]
  }
  fml <- stats::update(stats::formula(bf$fit_k_rem),
                       stats::as.formula(paste("~ . +", paste(extra_terms, collapse = " + "))))
  fit_nb <- MASS::glm.nb(fml, data = tr_f)
  mu_te <- as.numeric(stats::predict(fit_nb, newdata = te_f, type = "response"))
  list(mu_te = pmax(mu_te, 0.05), alpha = 1.0 / fit_nb$theta, fit = fit_nb)
}

f_k1 <- fit_stage2(base_fit, tr_df, te_df, c("pn1_csw_post", "pn1_wh_post", "pn1_k_p", "pn1_csw_delta"))
f_k2 <- fit_stage2(base_fit, tr_df, te_df, c("pn21_csw_post", "pn21_wh_post", "pn21_k_p", "pn21_ew_post", "pn21_ent_post"))
f_k3 <- fit_stage2(base_fit, tr_df, te_df, c("c99_mu_k", "c99_mu_diff"))
f_k4 <- fit_stage2(base_fit, tr_df, te_df, c("pn21_csw_post", "pn21_wh_post", "pn21_k_p", "pn21_ew_post", "pn21_ent_post", "c99_mu_k"))

te_df$mu_k0 <- base_fit$predictions$mu_rem; a_k0 <- 1.0 / base_fit$theta_rem
te_df$mu_k1 <- f_k1$mu_te;                  a_k1 <- f_k1$alpha
te_df$mu_k2 <- f_k2$mu_te;                  a_k2 <- f_k2$alpha
te_df$mu_k3 <- f_k3$mu_te;                  a_k3 <- f_k3$alpha
te_df$mu_k4 <- f_k4$mu_te;                  a_k4 <- f_k4$alpha

# ------------------------------------------------------------------------------
# 4. Evaluate on Real Locked H2 2026 Kalshi KXMLBKS First-Quote Candles & Paper Replay
# ------------------------------------------------------------------------------
cat("-> [4/5] Matching locked H2 2026 Kalshi KXMLBKS live quotes & running paper-trader replay...\n")
quotes <- kxmlbks_first_quotes(
  con, lake, te_df, from_date = "2026-07-01",
  keep = c("mu_k0", "mu_k1", "mu_k2", "mu_k3", "mu_k4"),
  window_sec = 300L
)
cat(sprintf("   Matched H2 live KXMLBKS quotes: %d contracts across %d games (%d dates)\n",
            nrow(quotes), n_distinct(quotes$game_pk), n_distinct(quotes$game_date)))

quotes$p_k0 <- mlbr::live_count_prop_prob(quotes$k_so_far, quotes$mu_k0, quotes$strike, overdispersion = a_k0)
quotes$p_k1 <- mlbr::live_count_prop_prob(quotes$k_so_far, quotes$mu_k1, quotes$strike, overdispersion = a_k1)
quotes$p_k2 <- mlbr::live_count_prop_prob(quotes$k_so_far, quotes$mu_k2, quotes$strike, overdispersion = a_k2)
quotes$p_k3 <- mlbr::live_count_prop_prob(quotes$k_so_far, quotes$mu_k3, quotes$strike, overdispersion = a_k3)
quotes$p_k4 <- mlbr::live_count_prop_prob(quotes$k_so_far, quotes$mu_k4, quotes$strike, overdispersion = a_k4)
quotes$p_k5 <- 0.50 * quotes$p_k0 + 0.50 * quotes$p_k4

date_cluster_boot_diff <- function(loss_a, loss_b, dates, B = 1000L, seed = 2026071L) {
  diff_vec <- loss_b - loss_a
  u_d <- sort(unique(as.character(dates)))
  d_idx <- match(as.character(dates), u_d)
  s_d <- as.numeric(tapply(diff_vec, d_idx, sum))
  n_d <- as.numeric(tabulate(d_idx, nbins = length(u_d)))
  k_d <- length(u_d)
  set.seed(seed)
  draws <- numeric(B)
  for (b in seq_len(B)) {
    samp <- sample.int(k_d, size = k_d, replace = TRUE)
    draws[b] <- sum(s_d[samp]) / sum(n_d[samp])
  }
  list(point = mean(diff_vec), ci_lo = unname(stats::quantile(draws, 0.025)),
       ci_hi = unname(stats::quantile(draws, 0.975)), p_lt_0 = mean(draws < 0))
}
row_ll <- function(p, y) { pc <- pmin(pmax(p, 1e-4), 1 - 1e-4); ifelse(y == 1L, -log(pc), -log(1 - pc)) }

ll_mkt_v <- row_ll(quotes$mid, quotes$y_out)
ll_k0_v  <- row_ll(quotes$p_k0, quotes$y_out)

arms <- list(
  K0_M4_Baseline         = "p_k0",
  K1_M4_plus_PN1         = "p_k1",
  K2_M4_plus_PN21        = "p_k2",
  K3_M4_plus_C99Prior    = "p_k3",
  K4_Unified_PN21_C99    = "p_k4",
  K5_Blend50_M4_Unified  = "p_k5"
)

live_tbl <- bind_rows(lapply(names(arms), function(nm) {
  pcol <- arms[[nm]]
  pv <- quotes[[pcol]]
  ll_v <- row_ll(pv, quotes$y_out)
  b_k0 <- date_cluster_boot_diff(ll_k0_v, ll_v, quotes$game_date)
  b_mk <- date_cluster_boot_diff(ll_mkt_v, ll_v, quotes$game_date)

  q_tmp <- quotes
  q_tmp$p_model <- pv
  rep_t5 <- replay_paper_strategy(q_tmp, tier = "T5", side = "no_only", slippage_c = 1)

  tibble(
    arm = nm,
    n_quotes = nrow(quotes),
    mkt_ll = mean(ll_mkt_v),
    mod_ll = mean(ll_v),
    delta_bps_vs_k0 = 10000 * b_k0$point,
    p_lt_0_vs_k0 = b_k0$p_lt_0,
    delta_bps_vs_mkt = 10000 * b_mk$point,
    p_lt_0_vs_mkt = b_mk$p_lt_0,
    t5_orders = rep_t5$n_orders,
    t5_stake_usd = rep_t5$stake,
    t5_net_pnl_usd = rep_t5$net_pnl,
    t5_roi_pct = 100 * rep_t5$roi,
    t5_max_dd_pct = 100 * rep_t5$max_dd
  )
}))

cat("\n=== EXP-071 Part A: Locked H2 2026 Live KXMLBKS Benchmark (Real Quotes + T5 NO-Only 1c Slippage Replay) ===\n")
print(as.data.frame(live_tbl))
write_parquet(live_tbl, file.path(out_dir, "exp071_live_kxmlbks_h2_2026.parquet"), compression = "zstd")

# ------------------------------------------------------------------------------
# 5. Part B: Pre-Game 2026 Kalshi KXMLBKS (Over 5.5 K / strike == 6) C99 Ladder Audit
# ------------------------------------------------------------------------------
cat("\n-> [5/5] Pre-Game 2026 Kalshi KXMLBKS (6+ K) C99 GameSimulator v2 Audit (ADR-021)...\n")
gate <- as.data.table(read_parquet(file.path(out_dir, "market_benchmark_gate_2026.parquet")))
mk_ks <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT ticker, event_ticker, yes_sub_title, TRY_CAST(floor_strike AS DOUBLE) AS floor_strike,
         CASE WHEN result = 'yes' THEN 1 ELSE 0 END AS y_out
  FROM read_parquet('%s/data/raw/markets_history/kalshi/kalshi_market/series=KXMLBKS/*.parquet', union_by_name=true)
  WHERE result IN ('yes', 'no') AND TRY_CAST(floor_strike AS DOUBLE) = 5.5
", lake)))

sp_lookup <- chk_base |>
  distinct(game_pk, half_inning, sp_mlbam, sp_name) |>
  mutate(name_key = mlbr::normalize_pitcher_key(sp_name)) |>
  inner_join(c99_k, by = c("game_pk", "half_inning"))

mk_ks[, name_key := mlbr::normalize_pitcher_key(trimws(sub(":.*$", "", yes_sub_title)))]
ks_pre <- merge(gate[series == "KXMLBKS" & status == "included"],
                mk_ks[, .(ticker, name_key, floor_strike, y_out)], by = "ticker")
ks_pre <- merge(ks_pre, as.data.table(sp_lookup), by = c("game_pk", "name_key"))
ks_pre[, q_mid := 0.5 * (bid + ask)]
ks_pre <- ks_pre[is.finite(q_mid) & is.finite(c99_p_k6) & !is.na(y_out)]

tst_pre <- ks_pre[window == "test"]
dev_pre <- ks_pre[window == "development"]
f_mkt_pre <- stats::glm(y_out ~ stats::qlogis(pmin(pmax(q_mid, 1e-4), 1 - 1e-4)), data = dev_pre, family = stats::binomial())
f_add_pre <- stats::glm(y_out ~ stats::qlogis(pmin(pmax(q_mid, 1e-4), 1 - 1e-4)) +
                          stats::qlogis(pmin(pmax(c99_p_k6, 1e-4), 1 - 1e-4)), data = dev_pre, family = stats::binomial())
p_mkt_t <- stats::predict(f_mkt_pre, newdata = tst_pre, type = "response")
p_add_t <- stats::predict(f_add_pre, newdata = tst_pre, type = "response")
b_pre_inc <- date_cluster_boot_diff(row_ll(p_mkt_t, tst_pre$y_out), row_ll(p_add_t, tst_pre$y_out), as.character(tst_pre$day))

pregame_tbl <- tibble(
  market = "PreGame_KXMLBKS_O55_Test",
  n_total = nrow(ks_pre),
  n_test = nrow(tst_pre),
  test_mkt_ll = mean(row_ll(tst_pre$q_mid, tst_pre$y_out)),
  test_c99_ll = mean(row_ll(tst_pre$c99_p_k6, tst_pre$y_out)),
  test_c99_auc = mlbr_auc(tst_pre$y_out, tst_pre$c99_p_k6),
  test_mkt_auc = mlbr_auc(tst_pre$y_out, tst_pre$q_mid),
  test_inc_delta_bps = 10000 * b_pre_inc$point,
  test_inc_p_lt_0 = b_pre_inc$p_lt_0
)
cat("\n=== EXP-071 Part B: Pre-Game 2026 Kalshi KXMLBKS Over 5.5 K C99 Audit ===\n")
print(as.data.frame(pregame_tbl))
write_parquet(pregame_tbl, file.path(out_dir, "exp071_pregame_kxmlbks_o55_2026.parquet"), compression = "zstd")

cat(sprintf("\nTotal EXP-071 runtime: %.1fs\n", (proc.time() - t0)[["elapsed"]]))
