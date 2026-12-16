#!/usr/bin/env Rscript
# models/81_hot_arm_market_microstructure.R
# EXP-081: Live Prediction-Market Microstructure & "Hot-Arm" Behavioral Overreaction
# Strictly frozen 2026 H1-trained model evaluated on locked 2026 H2 KXMLBKS (ADR-075)
# Strictly ADR-021 compliant: exports ONLY aggregated curves, ratios, and markouts.
#
# Usage:
#   Rscript models/81_hot_arm_market_microstructure.R --smoke
#   Rscript models/81_hot_arm_market_microstructure.R --full

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(DBI)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
  library(jsonlite)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
mode_label <- if (is_smoke) "smoke" else "full"
n_boot <- if (is_smoke) 400L else 4000L
set.seed(2026081L)

repo <- normalizePath(".", mustWork = TRUE)
source(file.path(repo, "R/live_kprop_paper_trader.R"))
source(file.path(repo, "R/live_kprop_research.R"))

lake <- mlbr::default_lake()
out_proc <- file.path(lake, "data", "processed")
out_mod  <- file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

cat(sprintf("=== EXP-081 Hot-Arm Market Microstructure [%s mode | n_boot=%d] ===\n", mode_label, n_boot))

# -----------------------------------------------------------------------------
# 1. Build 2026 Checkpoints & Frozen H1-Trained Rational Hook-Survival Posterior
# -----------------------------------------------------------------------------
cat("[1/6] Loading 2026 live pitch timestamps & fitting frozen H1 rational posterior...\n")
sched26 <- arrow::open_dataset(file.path(lake, "data/raw/mlbmeta/schedule-2026.parquet")) |>
  select(game_pk, game_date = official_date, teams_home_team_id, teams_away_team_id) |>
  mutate(game_date = as.Date(game_date)) |>
  distinct(game_pk, .keep_all = TRUE) |>
  collect()

live_ts <- arrow::open_dataset(file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps/season=2026")) |>
  collect() |>
  mutate(
    game_date = as.Date(game_date),
    ts_epoch = if (inherits(pitch_end_ts, "POSIXt")) {
      as.numeric(pitch_end_ts)
    } else {
      suppressWarnings(as.numeric(as.POSIXct(pitch_end_ts, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")))
    }
  ) |>
  filter(!is.na(ts_epoch))

chk_base <- build_live_kprop_checkpoints(live_ts, sched26, load_prior_season_batter_seed(lake))
ctx <- load_unified_v21_training_context(lake, 2026L)
chk <- attach_unified_v21_features(chk_base, ctx$pn21_inn, c99_k = ctx$c99_k) |>
  arrange(game_pk, sp_mlbam, inning) |>
  group_by(game_pk, sp_mlbam) |>
  mutate(
    k_in_inning = as.integer(k_so_far - lag(k_so_far, default = 0L)),
    p_in_inning = as.numeric(pitches_so_far - lag(pitches_so_far, default = 0)),
    burst_group = case_when(
      k_in_inning <= 0L ~ "0 K (Cold)",
      k_in_inning == 1L ~ "1 K (Normal)",
      k_in_inning == 2L ~ "2 K (Hot-Arm)",
      TRUE              ~ "3+ K (Electric)"
    ),
    is_hot_arm = k_in_inning >= 2L
  ) |>
  ungroup()

train_h1 <- chk |> filter(game_date < as.Date("2026-07-01"))
test_h2  <- chk |> filter(game_date >= as.Date("2026-07-01"))
if (is_smoke) {
  test_h2 <- test_h2 |> filter(game_date <= as.Date("2026-07-25"))
}

fit_h1 <- mlbr::fit_live_hook_survival(train_h1, newdata = test_h2, cross_fit = TRUE,
                                       stage2_extra_terms = UNIFIED_V21_TERMS)
test_h2 <- test_h2 |>
  mutate(
    mu = as.numeric(fit_h1$predictions$mu_rem),
    r_disp = pmax(as.numeric(fit_h1$predictions$theta_rem), 0.25),
    p_hook_next = as.numeric(fit_h1$predictions$p_hook_next)
  )
cat(sprintf("    H1 train checkpoints: %d | H2 locked checkpoints: %d\n", nrow(train_h1), nrow(test_h2)))

# -----------------------------------------------------------------------------
# 2. Align 1-Minute KXMLBKS Candles at t0, t+5m, t+15m, t+30m (Zero Raw Export)
# -----------------------------------------------------------------------------
cat("[2/6] Aligning locked 2026 H2 1-minute KXMLBKS candles (t0, +5m, +15m, +30m)...\n")
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")

mkts <- kxmlbks_settled_markets(con, lake, from_date = "2026-07-01")
chk_u <- test_h2 |>
  mutate(name_key = mlbr::normalize_pitcher_key(sp_name)) |>
  group_by(game_date, name_key) |>
  filter(n_distinct(sp_mlbam) == 1L, n_distinct(game_pk) == 1L) |>
  ungroup()

pairs <- chk_u |>
  inner_join(mkts, by = c("game_date", "name_key"), relationship = "many-to-many") |>
  mutate(
    k_need = pmax(as.integer(strike) - as.integer(k_so_far), 0L),
    p_model = ifelse(k_need <= 0L, 1.0, stats::pnbinom(k_need - 1L, size = r_disp, mu = pmax(mu, 1e-4), lower.tail = FALSE))
  ) |>
  select(game_pk, game_date, sp_mlbam, inning, ts_chk, k_so_far, k_in_inning, burst_group,
         is_hot_arm, pitches_so_far, p_model, ticker, strike, y_out)

DBI::dbWriteTable(con, "tmp_exp81_pairs", pairs, overwrite = TRUE, temporary = TRUE)

quotes_multi <- DBI::dbGetQuery(con, sprintf("
  WITH raw_c AS (
    SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
      COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE),
               CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE) > 1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0
                    ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
      COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE),
               CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE) > 1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0
                    ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask,
      COALESCE(TRY_CAST(c.volume AS DOUBLE), 0.0) AS vol_1m
    FROM read_parquet('%s/data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet', union_by_name=true) c
    INNER JOIN (SELECT DISTINCT ticker FROM tmp_exp81_pairs) t ON c.ticker = t.ticker
  ),
  clean_c AS (
    SELECT * FROM raw_c
    WHERE yes_bid IS NOT NULL AND yes_ask IS NOT NULL
      AND yes_bid > 0 AND yes_ask < 1 AND yes_ask >= yes_bid
  ),
  q0 AS (
    SELECT p.*, c.ts_c AS ts_q0, c.yes_bid AS bid0, c.yes_ask AS ask0,
           0.5 * (c.yes_bid + c.yes_ask) AS mid0, (c.yes_ask - c.yes_bid) AS spread0,
           c.vol_1m AS vol0,
           ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.sp_mlbam, p.inning, p.strike ORDER BY c.ts_c ASC) AS rn
    FROM tmp_exp81_pairs p
    JOIN clean_c c ON p.ticker = c.ticker AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 300
  ),
  base_q AS (SELECT * FROM q0 WHERE rn = 1),
  q5 AS (
    SELECT b.game_pk, b.sp_mlbam, b.inning, b.strike, 0.5*(c.yes_bid + c.yes_ask) AS mid_5m,
           ROW_NUMBER() OVER (PARTITION BY b.game_pk, b.sp_mlbam, b.inning, b.strike ORDER BY c.ts_c ASC) AS rn
    FROM base_q b JOIN clean_c c ON b.ticker = c.ticker AND c.ts_c BETWEEN b.ts_q0 + 300 AND b.ts_q0 + 600
  ),
  q15 AS (
    SELECT b.game_pk, b.sp_mlbam, b.inning, b.strike, 0.5*(c.yes_bid + c.yes_ask) AS mid_15m,
           ROW_NUMBER() OVER (PARTITION BY b.game_pk, b.sp_mlbam, b.inning, b.strike ORDER BY c.ts_c ASC) AS rn
    FROM base_q b JOIN clean_c c ON b.ticker = c.ticker AND c.ts_c BETWEEN b.ts_q0 + 900 AND b.ts_q0 + 1200
  ),
  q30 AS (
    SELECT b.game_pk, b.sp_mlbam, b.inning, b.strike, 0.5*(c.yes_bid + c.yes_ask) AS mid_30m,
           ROW_NUMBER() OVER (PARTITION BY b.game_pk, b.sp_mlbam, b.inning, b.strike ORDER BY c.ts_c ASC) AS rn
    FROM base_q b JOIN clean_c c ON b.ticker = c.ticker AND c.ts_c BETWEEN b.ts_q0 + 1800 AND b.ts_q0 + 2400
  )
  SELECT b.*,
         q5.mid_5m, q15.mid_15m, q30.mid_30m
  FROM base_q b
  LEFT JOIN (SELECT * FROM q5  WHERE rn = 1) q5  USING (game_pk, sp_mlbam, inning, strike)
  LEFT JOIN (SELECT * FROM q15 WHERE rn = 1) q15 USING (game_pk, sp_mlbam, inning, strike)
  LEFT JOIN (SELECT * FROM q30 WHERE rn = 1) q30 USING (game_pk, sp_mlbam, inning, strike)
", lake)) |>
  as_tibble() |>
  mutate(game_date = as.Date(game_date))

cat(sprintf("    Aligned %d H2 quote checkpoints across %d unique game dates.\n",
            nrow(quotes_multi), n_distinct(quotes_multi$game_date)))

# -----------------------------------------------------------------------------
# 3. Consecutive-Inning Overreaction Ratio & Impulse Response (Date-Clustered)
# -----------------------------------------------------------------------------
cat("[3/6] Computing Overreaction Ratio (Δp_mkt / Δp_Bayes) with 4,000-rep date-clustered bootstrap...\n")

transitions <- quotes_multi |>
  arrange(game_pk, sp_mlbam, strike, inning) |>
  group_by(game_pk, sp_mlbam, strike) |>
  mutate(
    prev_inning = lag(inning),
    dp_mkt      = mid0 - lag(mid0),
    dp_bayes    = p_model - lag(p_model),
    excess_dp   = dp_mkt - dp_bayes
  ) |>
  ungroup() |>
  filter(inning == prev_inning + 1L, is.finite(dp_mkt), is.finite(dp_bayes))

date_boot_ratio <- function(df, n_b = n_boot) {
  dates <- unique(df$game_date)
  n_d <- length(dates)
  if (n_d < 5L) return(tibble(or_est = NA_real_, or_lo = NA_real_, or_hi = NA_real_,
                              excess_bps = NA_real_, ex_lo = NA_real_, ex_hi = NA_real_, p_over = NA_real_))
  by_d <- split(df, df$game_date)
  d_mkt   <- vapply(by_d, function(x) sum(x$dp_mkt),   numeric(1L))
  d_bayes <- vapply(by_d, function(x) sum(x$dp_bayes), numeric(1L))
  d_n     <- vapply(by_d, nrow,                        integer(1L))

  or_est <- sum(d_mkt) / sum(d_bayes)
  ex_est <- 10000.0 * (sum(d_mkt) - sum(d_bayes)) / sum(d_n)

  b_or <- numeric(n_b)
  b_ex <- numeric(n_b)
  for (b in seq_len(n_b)) {
    idx <- sample.int(n_d, n_d, replace = TRUE)
    sm <- sum(d_mkt[idx])
    sb <- sum(d_bayes[idx])
    sn <- sum(d_n[idx])
    b_or[b] <- if (abs(sb) > 1e-9) sm / sb else NA_real_
    b_ex[b] <- 10000.0 * (sm - sb) / sn
  }
  tibble(
    n_obs = nrow(df),
    n_dates = n_d,
    mean_dp_mkt_bps = 10000.0 * mean(df$dp_mkt),
    mean_dp_bayes_bps = 10000.0 * mean(df$dp_bayes),
    excess_bps = ex_est,
    ex_lo = unname(stats::quantile(b_ex, 0.025, na.rm = TRUE)),
    ex_hi = unname(stats::quantile(b_ex, 0.975, na.rm = TRUE)),
    or_est = or_est,
    or_lo = unname(stats::quantile(b_or, 0.025, na.rm = TRUE)),
    or_hi = unname(stats::quantile(b_or, 0.975, na.rm = TRUE)),
    p_excess_gt0 = mean(b_ex > 0, na.rm = TRUE),
    p_or_gt1 = mean(b_or > 1.0, na.rm = TRUE)
  )
}

burst_levels <- c("0 K (Cold)", "1 K (Normal)", "2 K (Hot-Arm)", "3+ K (Electric)")
or_by_burst <- bind_rows(lapply(burst_levels, function(bl) {
  sub <- transitions |> filter(burst_group == bl)
  if (nrow(sub) < 25L) return(NULL)
  date_boot_ratio(sub) |> mutate(burst_group = bl, .before = 1)
}))
or_hot_pooled <- date_boot_ratio(transitions |> filter(is_hot_arm)) |>
  mutate(burst_group = "Hot-Arm Pooled (2+ K)", .before = 1)
or_cold_pooled <- date_boot_ratio(transitions |> filter(!is_hot_arm)) |>
  mutate(burst_group = "Cold/Normal Pooled (0-1 K)", .before = 1)
or_summary <- bind_rows(or_by_burst, or_hot_pooled, or_cold_pooled)
print(or_summary)

# -----------------------------------------------------------------------------
# 4. Impulse-Response Markout Curves (+5m, +15m, +30m, Settlement)
# -----------------------------------------------------------------------------
cat("[4/6] Computing NO-side markout curves (+5m, +15m, +30m, settlement)...\n")
date_boot_mean <- function(df, col, n_b = n_boot) {
  sub <- df |> filter(is.finite(.data[[col]]))
  dates <- unique(sub$game_date)
  n_d <- length(dates)
  if (n_d < 5L) return(tibble(n_obs = nrow(sub), mean_bps = NA_real_, lo_bps = NA_real_, hi_bps = NA_real_, p_gt0 = NA_real_))
  by_d <- split(sub[[col]], sub$game_date)
  d_sum <- vapply(by_d, sum, numeric(1L))
  d_n   <- vapply(by_d, length, integer(1L))
  est <- 10000.0 * sum(d_sum) / sum(d_n)
  boots <- replicate(n_b, {
    idx <- sample.int(n_d, n_d, replace = TRUE)
    10000.0 * sum(d_sum[idx]) / sum(d_n[idx])
  })
  tibble(
    n_obs = nrow(sub),
    mean_bps = est,
    lo_bps = unname(stats::quantile(boots, 0.025)),
    hi_bps = unname(stats::quantile(boots, 0.975)),
    p_gt0 = mean(boots > 0)
  )
}

mk_df <- quotes_multi |>
  filter(mid0 > 0.08, mid0 < 0.92) |>
  mutate(
    no_mk_5m   = mid0 - mid_5m,
    no_mk_15m  = mid0 - mid_15m,
    no_mk_30m  = mid0 - mid_30m,
    no_mk_settle = mid0 - y_out,
    no_taker_pnl = bid0 - y_out,
    model_no_edge = mid0 - p_model,
    regime = ifelse(is_hot_arm, "Hot-Arm Burst (2+ K)", "Normal/Cold (0-1 K)")
  )

horizons <- list(
  list(label = "+5m",        col = "no_mk_5m",     h_min = 5),
  list(label = "+15m",       col = "no_mk_15m",    h_min = 15),
  list(label = "+30m",       col = "no_mk_30m",    h_min = 30),
  list(label = "Settlement", col = "no_mk_settle", h_min = 60)
)

irf_tbl <- bind_rows(lapply(c("Hot-Arm Burst (2+ K)", "Normal/Cold (0-1 K)"), function(rg) {
  sub <- mk_df |> filter(regime == rg)
  bind_rows(lapply(horizons, function(h) {
    date_boot_mean(sub, h$col) |>
      mutate(regime = rg, horizon = h$label, h_order = h$h_min, .before = 1)
  }))
}))
print(irf_tbl)

# -----------------------------------------------------------------------------
# 5. K5 NO_Only Alpha Attribution: Hot-Arm Burst vs. Hook-Hazard Mispricing
# -----------------------------------------------------------------------------
cat("[5/6] Attributing NO_Only alpha across Hot-Arm Burst vs. Hook-Hazard Pitch Zone...\n")
no_signals <- mk_df |>
  filter(model_no_edge >= 0.05, spread0 <= 0.12) |>
  mutate(
    hook_zone = ifelse(pitches_so_far >= 65, "High-Pitch Hook Zone (>=65 P)", "Low-Pitch Zone (<65 P)"),
    cell = paste(regime, "|", hook_zone),
    no_cost = 1.0 - bid0,
    no_roi_unit = (bid0 - y_out) / pmax(no_cost, 0.05)
  )

alpha_attr <- no_signals |>
  group_by(regime, hook_zone, cell) |>
  summarise(
    n_signals = n(),
    share_of_signals_pct = 100.0 * n() / nrow(no_signals),
    mean_model_edge_bps = 10000.0 * mean(model_no_edge),
    mean_mid_settle_bps = 10000.0 * mean(no_mk_settle),
    mean_taker_pnl_bps  = 10000.0 * mean(no_taker_pnl),
    taker_roi_pct       = 100.0 * sum(no_taker_pnl) / sum(no_cost),
    total_unit_pnl      = sum(no_taker_pnl),
    .groups = "drop"
  ) |>
  mutate(
    share_of_total_pnl_pct = 100.0 * total_unit_pnl / sum(total_unit_pnl)
  )
print(alpha_attr)

# Aggregate overreaction by inning (Inn 2..5) for Hot-Arm bursts
or_by_inning <- bind_rows(lapply(2:5, function(inn) {
  sub <- transitions |> filter(inning == inn, is_hot_arm)
  if (nrow(sub) < 25L) return(NULL)
  date_boot_ratio(sub) |> mutate(inning = inn, .before = 1)
}))
print(or_by_inning)

# Export strictly ADR-021-compliant aggregated Gold ZSTD Parquets (ZERO raw prices/tickers)
arrow::write_parquet(or_summary,   file.path(out_proc, "exp081_hot_arm_overreaction_ratio.parquet"), compression = "zstd")
arrow::write_parquet(irf_tbl,      file.path(out_proc, "exp081_hot_arm_impulse_response.parquet"),   compression = "zstd")
arrow::write_parquet(alpha_attr,   file.path(out_proc, "exp081_hot_arm_alpha_attribution.parquet"),  compression = "zstd")
arrow::write_parquet(or_by_inning, file.path(out_proc, "exp081_hot_arm_by_inning.parquet"),          compression = "zstd")

# -----------------------------------------------------------------------------
# 6. Generate 3 Dark Cyber 4-Asset Figures (.png, .rds, .parquet, .html)
# -----------------------------------------------------------------------------
cat("[6/6] Generating 3 Dark Cyber 4-asset figures...\n")
theme_cyber <- function() {
  theme_minimal(base_family = "sans") +
    theme(
      plot.background   = element_rect(fill = "#090d16", color = NA),
      panel.background  = element_rect(fill = "#111827", color = NA),
      panel.grid.major  = element_line(color = "#1e293b", linewidth = 0.4),
      panel.grid.minor  = element_blank(),
      text              = element_text(color = "#e2e8f0"),
      axis.text         = element_text(color = "#94a3b8"),
      plot.title        = element_text(color = "#38bdf8", face = "bold", size = 14),
      plot.subtitle     = element_text(color = "#cbd5e1", size = 10),
      legend.background = element_rect(fill = "#111827", color = NA),
      legend.text       = element_text(color = "#e2e8f0")
    )
}

save_4asset <- function(stem, gg, df, pl) {
  ggsave(file.path(out_mod, paste0(stem, ".png")), gg, width = 9.5, height = 5.6, dpi = 300, bg = "#090d16")
  saveRDS(gg, file.path(out_mod, paste0(stem, ".rds")))
  arrow::write_parquet(df, file.path(out_mod, paste0(stem, ".parquet")), compression = "zstd")
  htmlwidgets::saveWidget(pl, file.path(out_mod, paste0(stem, ".html")), selfcontained = TRUE)
}

# Fig 1: Impulse-Response NO-Side Markout Curve (+5m -> Settlement)
irf_plot_df <- irf_tbl |>
  mutate(horizon = factor(horizon, levels = c("+5m", "+15m", "+30m", "Settlement")))

gg1 <- ggplot(irf_plot_df, aes(x = horizon, y = mean_bps, color = regime, group = regime)) +
  geom_hline(yintercept = 0, color = "#94a3b8", linetype = "dashed") +
  geom_ribbon(aes(ymin = lo_bps, ymax = hi_bps, fill = regime), alpha = 0.18, color = NA) +
  geom_line(linewidth = 1.3) +
  geom_point(size = 3.2) +
  scale_color_manual(values = c("Hot-Arm Burst (2+ K)" = "#f43f5e", "Normal/Cold (0-1 K)" = "#38bdf8"), name = NULL) +
  scale_fill_manual(values = c("Hot-Arm Burst (2+ K)" = "#f43f5e", "Normal/Cold (0-1 K)" = "#38bdf8"), name = NULL) +
  labs(
    title = "EXP-081: Live KXMLBKS NO-Side Markout Impulse Response (2026 H2)",
    subtitle = sprintf("Mean mid_t - mid_{t+h} (bps) with %d-rep date-clustered 95%% CI (ADR-021 aggregated)", n_boot),
    x = "Post-Inning Horizon", y = "NO-Side Markout (bps, positive = YES reverts down)"
  ) +
  theme_cyber()

pl1 <- plotly::plot_ly(
  irf_plot_df, x = ~horizon, y = ~mean_bps, color = ~regime,
  colors = c("#f43f5e", "#38bdf8"), type = "scatter", mode = "lines+markers",
  error_y = list(type = "data", symmetric = FALSE,
                 array = irf_plot_df$hi_bps - irf_plot_df$mean_bps,
                 arrayminus = irf_plot_df$mean_bps - irf_plot_df$lo_bps),
  text = ~sprintf("%s | %s<br>Markout: %+.1f bps [%.1f, %.1f]<br>n=%d",
                  regime, horizon, mean_bps, lo_bps, hi_bps, n_obs),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-081: Live KXMLBKS Impulse-Response Markout", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Horizon", gridcolor = "#1e293b"),
    yaxis = list(title = "NO-Side Markout (bps)", gridcolor = "#1e293b")
  )
save_4asset("fig_81_hot_arm_impulse_response", gg1, irf_plot_df, pl1)

# Fig 2: Overreaction Ratio by Inning K Burst & Inning Number
or_plot_df <- or_by_burst |>
  mutate(burst_group = factor(burst_group, levels = burst_levels))

gg2 <- ggplot(or_plot_df, aes(x = burst_group, y = excess_bps, fill = excess_bps > 0)) +
  geom_hline(yintercept = 0, color = "#94a3b8", linetype = "dashed") +
  geom_col(width = 0.55, show.legend = FALSE) +
  geom_errorbar(aes(ymin = ex_lo, ymax = ex_hi), width = 0.18, color = "#e2e8f0", linewidth = 0.9) +
  geom_text(aes(label = sprintf("%+.0f bps\nOR=%.2fx", excess_bps, or_est)),
            vjust = ifelse(or_plot_df$excess_bps >= 0, -0.4, 1.3),
            color = "#e2e8f0", fontface = "bold", size = 3.5) +
  scale_fill_manual(values = c("TRUE" = "#f43f5e", "FALSE" = "#10b981")) +
  labs(
    title = "EXP-081: Market Excess Shift vs. Rational Bayesian Posterior by Inning K Burst",
    subtitle = "Excess shift = 10,000 * (Δp_mkt - Δp_Bayes) in bps; OR = Δp_mkt / Δp_Bayes (locked 2026 H2)",
    x = "Inning Strikeout Burst", y = "Excess Market Shift (bps)"
  ) +
  theme_cyber()

pl2 <- plotly::plot_ly(
  or_plot_df, x = ~burst_group, y = ~excess_bps, type = "bar",
  marker = list(color = ifelse(or_plot_df$excess_bps > 0, "#f43f5e", "#10b981")),
  error_y = list(type = "data", symmetric = FALSE,
                 array = or_plot_df$ex_hi - or_plot_df$excess_bps,
                 arrayminus = or_plot_df$excess_bps - or_plot_df$ex_lo, color = "#e2e8f0"),
  text = ~sprintf("%s<br>Excess: %+.1f bps<br>OR: %.2fx [%.2f, %.2f]<br>n=%d",
                  burst_group, excess_bps, or_est, or_lo, or_hi, n_obs),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-081: Market Excess Shift & Overreaction Ratio", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Inning K Burst", gridcolor = "#1e293b"),
    yaxis = list(title = "Excess Shift (bps)", gridcolor = "#1e293b")
  )
save_4asset("fig_81_overreaction_ratio_by_inning", gg2, or_plot_df, pl2)

# Fig 3: Alpha Attribution — Hot-Arm Burst vs. Hook-Hazard Pitch Zone
gg3 <- ggplot(alpha_attr, aes(x = reorder(cell, taker_roi_pct), y = taker_roi_pct, fill = regime)) +
  geom_hline(yintercept = 0, color = "#94a3b8", linetype = "dashed") +
  geom_col(width = 0.6) +
  geom_text(aes(label = sprintf("%+.1f%% ROI\n(%.0f%% of PnL | n=%d)",
                                taker_roi_pct, share_of_total_pnl_pct, n_signals)),
            hjust = -0.1, color = "#e2e8f0", fontface = "bold", size = 3.3) +
  coord_flip() +
  scale_fill_manual(values = c("Hot-Arm Burst (2+ K)" = "#f43f5e", "Normal/Cold (0-1 K)" = "#10b981"), name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0.05, 0.35))) +
  labs(
    title = "EXP-081: NO_Only Alpha Attribution — Hot-Arm Burst vs. Hook-Hazard Zone",
    subtitle = "Taker NO ROI (%) and share of total unit PnL across active signals (mid - p_model >= 5%, spread <= 12c)",
    x = NULL, y = "Realized Taker NO ROI (%)"
  ) +
  theme_cyber()

pl3 <- plotly::plot_ly(
  alpha_attr, x = ~taker_roi_pct, y = ~cell, color = ~regime,
  colors = c("#f43f5e", "#10b981"), type = "bar", orientation = "h",
  text = ~sprintf("%+.1f%% ROI (%.1f%% of PnL, n=%d)", taker_roi_pct, share_of_total_pnl_pct, n_signals),
  textposition = "outside"
) |>
  plotly::layout(
    title = list(text = "EXP-081: NO_Only Alpha Attribution", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Taker NO ROI (%)", gridcolor = "#1e293b"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )
save_4asset("fig_81_alpha_attribution_markout", gg3, alpha_attr, pl3)

summary_obj <- list(
  mode = mode_label,
  n_quotes = nrow(quotes_multi),
  n_dates = n_distinct(quotes_multi$game_date),
  n_transitions = nrow(transitions),
  or_summary = or_summary,
  irf_markouts = irf_tbl,
  alpha_attribution = alpha_attr,
  or_by_inning = or_by_inning
)
jsonlite::write_json(summary_obj, file.path(out_mod, "exp081_summary.json"), auto_unbox = TRUE, pretty = TRUE)
cat("\n=== EXP-081 COMPLETE ===\n")
