#!/usr/bin/env Rscript
# ==============================================================================
# EXP-095: Live In-Game KXMLBTOTAL & KXMLBF5TOTAL Remaining-Runs Survival,
#          Overreaction & Sticky-Quote Microstructure Audit
#
# Spec: specs/95_live_totals_f5_microstructure.md
# Guardrails:
#   - ADR-021: ZERO raw Kalshi tickers/contract_ids or raw quote prices in
#              public Gold Parquets or site/ (via mlbr::mlbr_strip_public_market_cols)
#   - ADR-023: Canonical 0.5x Kalshi taker fee (+ 1.0x sensitivity) via mlbr v0.5.0
#   - ADR-085: Game-clustered cost-weighted Shafer martingales (mlbr_clustered_evalue_test)
#   - ADR-086: <= 2c live IOC slippage
#   - ADR-087: S2_Corr_Epistemic quadrature shrinkage & causal intraday caps
#   - ADR-090: 20s live execution delay, t=0 signal freeze, Q_max = 25 depth cap
#   - ADR-091/093/094: Strictly 5-fold date-clustered OOF H1 gate (ci_lo > 0),
#                      executable ask0 + fee triggers (never mid0)
#
# Usage:
#   Rscript models/95_live_totals_f5_microstructure.R --smoke
#   Rscript models/95_live_totals_f5_microstructure.R --full
# ==============================================================================

suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
  library(mlbr)
  library(DBI)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(arrow)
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
source(file.path(repo, "R/market_adapter.R"))
Sys.setenv(LIVE_KPROP_TRADER_LIBRARY_ONLY = "1")
source(file.path(repo, "R/live_kprop_paper_trader.R"))
Sys.unsetenv("LIVE_KPROP_TRADER_LIBRARY_ONLY")
source(file.path(repo, "R/live_kprop_research.R"))

out_proc <- if (is_smoke) file.path(tempdir(), "exp095_smoke") else file.path(lake, "data", "processed")
out_mod  <- if (is_smoke) out_proc else file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

N_BOOT <- if (is_smoke) 400L else 4000L
set.seed(2026095L)
h1_cut <- as.Date("2026-07-01")

cat(sprintf("=== EXP-095 Live In-Game KXMLBTOTAL & KXMLBF5TOTAL Microstructure Audit [%s | N_BOOT=%d] ===\n",
            if (is_smoke) "SMOKE" else "FULL", N_BOOT))

# ------------------------------------------------------------------------------
# Helpers
# ------------------------------------------------------------------------------
clip_p <- function(p, eps = 1e-4) pmin(pmax(p, eps), 1.0 - eps)
logit  <- function(p) stats::qlogis(clip_p(p))
ll_vec <- function(y, p) { pp <- clip_p(p); -(y * log(pp) + (1.0 - y) * log(1.0 - pp)) }
br_vec <- function(y, p) (y - p)^2

ece_calc <- function(y, p, n_bins = 10L) {
  ok <- is.finite(y) & is.finite(p)
  y <- y[ok]; p <- p[ok]
  if (length(y) < 10L) return(NA_real_)
  brks <- unique(stats::quantile(p, probs = seq(0, 1, length.out = n_bins + 1L)))
  if (length(brks) < 3L) return(abs(mean(y) - mean(p)))
  bins <- cut(p, breaks = brks, include.lowest = TRUE)
  df <- tibble(y = y, p = p, b = bins) |>
    group_by(b) |>
    summarise(n = n(), my = mean(y), mp = mean(p), .groups = "drop")
  sum(df$n * abs(df$my - df$mp)) / sum(df$n)
}

boot_paired_diff <- function(x_cand, x_base, cluster_id, n_boot = 4000L, seed = 9501L) {
  df <- tibble(d = x_cand - x_base, cl = as.character(cluster_id)) |>
    filter(is.finite(d)) |>
    group_by(cl) |>
    summarise(s = sum(d), n = n(), .groups = "drop")
  n_cl <- nrow(df)
  if (n_cl < 5L) return(list(diff = NA_real_, ci_lo = NA_real_, ci_hi = NA_real_, p_better = NA_real_))
  set.seed(seed)
  draws <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    w <- as.integer(stats::rmultinom(1L, size = n_cl, prob = rep(1 / n_cl, n_cl)))
    draws[b] <- sum(w * df$s) / sum(w * df$n)
  }
  list(
    diff = sum(df$s) / sum(df$n),
    ci_lo = unname(stats::quantile(draws, 0.025)),
    ci_hi = unname(stats::quantile(draws, 0.975)),
    p_better = mean(draws < 0)
  )
}

boot_cluster_roi <- function(pnl, cost, cluster_id, n_boot = 4000L, seed = 9502L) {
  df <- tibble(pnl = pnl, cost = cost, cl = as.character(cluster_id)) |>
    filter(is.finite(pnl), is.finite(cost), cost > 0) |>
    group_by(cl) |>
    summarise(pnl = sum(pnl), cost = sum(cost), .groups = "drop")
  n_cl <- nrow(df)
  if (n_cl < 5L || sum(df$cost) <= 0) {
    return(list(roi_pct = NA_real_, ci_lo = NA_real_, ci_hi = NA_real_, p_pos = NA_real_, n_cl = n_cl))
  }
  set.seed(seed)
  draws <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    w <- as.integer(stats::rmultinom(1L, size = n_cl, prob = rep(1 / n_cl, n_cl)))
    den <- sum(w * df$cost)
    draws[b] <- if (den > 0) 100.0 * sum(w * df$pnl) / den else 0.0
  }
  list(
    roi_pct = 100.0 * sum(df$pnl) / sum(df$cost),
    ci_lo = unname(stats::quantile(draws, 0.025)),
    ci_hi = unname(stats::quantile(draws, 0.975)),
    p_pos = mean(draws > 0),
    n_cl = n_cl
  )
}

boot_cluster_corr <- function(x, y, cluster_id, n_boot = 4000L, seed = 9503L) {
  df <- tibble(x = x, y = y, cl = as.character(cluster_id)) |>
    filter(is.finite(x), is.finite(y))
  if (nrow(df) < 10L || stats::sd(df$x) == 0 || stats::sd(df$y) == 0) {
    return(list(r = NA_real_, ci_lo = NA_real_, ci_hi = NA_real_, n = nrow(df), n_cl = 0L))
  }
  r0 <- stats::cor(df$x, df$y)
  u_cl <- unique(df$cl)
  n_cl <- length(u_cl)
  idx_by_cl <- split(seq_len(nrow(df)), df$cl)
  set.seed(seed)
  draws <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    pick <- u_cl[sample.int(n_cl, n_cl, replace = TRUE)]
    rows <- unlist(idx_by_cl[pick], use.names = FALSE)
    sx <- stats::sd(df$x[rows]); sy <- stats::sd(df$y[rows])
    draws[b] <- if (is.finite(sx) && is.finite(sy) && sx > 0 && sy > 0) stats::cor(df$x[rows], df$y[rows]) else 0.0
  }
  list(
    r = r0,
    ci_lo = unname(stats::quantile(draws, 0.025, na.rm = TRUE)),
    ci_hi = unname(stats::quantile(draws, 0.975, na.rm = TRUE)),
    n = nrow(df),
    n_cl = n_cl
  )
}

# Gauss-Hermite 5-point epistemic shrinkage (ADR-087)
gh_x <- c(-2.0201829, -0.9585725, 0.0, 0.9585725, 2.0201829)
gh_w <- c(0.0199532, 0.3936193, 0.9453087, 0.3936193, 0.0199532)
gh_w <- gh_w / sum(gh_w)

shrink_epistemic <- function(p, se = 0.025) {
  if (se <= 0) return(p)
  mu <- logit(p)
  sd_l <- se / pmax(p * (1.0 - p), 0.05)
  vapply(seq_along(p), function(i) sum(gh_w * stats::plogis(mu[i] + sqrt(2) * sd_l[i] * gh_x)), numeric(1L))
}

theme_cyber <- function() {
  theme_minimal(base_size = 11.5) +
    theme(
      plot.background   = element_rect(fill = "#090d16", color = NA),
      panel.background  = element_rect(fill = "#111827", color = NA),
      panel.grid.major  = element_line(color = "#1e293b", linewidth = 0.4),
      panel.grid.minor  = element_blank(),
      text              = element_text(color = "#e2e8f0"),
      axis.text         = element_text(color = "#cbd5e1"),
      axis.title        = element_text(color = "#e2e8f0", face = "bold"),
      plot.title        = element_text(color = "#38bdf8", face = "bold", size = 13.5),
      plot.subtitle     = element_text(color = "#94a3b8", size = 9.8),
      plot.caption      = element_text(color = "#64748b", size = 8.2),
      legend.background = element_rect(fill = "#090d16", color = NA),
      legend.key        = element_rect(fill = "#111827", color = NA)
    )
}

save_4assets <- function(p_gg, p_ly, df_dat, stem, w = 10.5, h = 6.0) {
  ggsave(file.path(out_mod, paste0(stem, ".png")), p_gg, width = w, height = h, dpi = 300, bg = "#090d16")
  saveRDS(p_gg, file.path(out_mod, paste0(stem, ".rds")))
  arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(df_dat),
                       file.path(out_mod, paste0(stem, ".parquet")), compression = "zstd")
  htmlwidgets::saveWidget(p_ly, file.path(out_mod, paste0(stem, ".html")), selfcontained = TRUE)
}

# ==============================================================================
# 1. Load 2026 Sim-v4 Games, Exact Half-Inning Checkpoints & Causal SP Hooks
# ==============================================================================
cat("[1/6] Loading 2026 Sim-v4 games, half-inning checkpoints & starter-hook states...\n")
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")
DBI::dbExecute(con, "SET threads = 8;")

sim26 <- arrow::read_parquet(file.path(lake, "data/processed/exp079_sim_v4_games_2026.parquet")) |>
  as_tibble() |>
  filter(engine == "V4_Full", is.finite(pred_total), is.finite(pred_f5)) |>
  mutate(game_date = as.Date(game_date), game_pk = as.integer(game_pk)) |>
  dplyr::select(game_pk, game_date, y_total, pred_total, y_f5, pred_f5)

lpt_raw <- arrow::open_dataset(file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps/season=2026")) |>
  filter(is_last_pitch_of_pa == TRUE) |>
  dplyr::select(game_pk, at_bat_index, inning, half_inning, outs_after,
                pitcher_id, pa_end_ts, pitch_end_ts, away_score, home_score) |>
  collect() |>
  as_tibble() |>
  mutate(
    game_pk = as.integer(game_pk),
    inning = as.integer(inning),
    outs_after = as.integer(outs_after),
    pitcher_id = as.integer(pitcher_id),
    half_l = tolower(as.character(half_inning)),
    half_idx = 2L * (inning - 1L) + ifelse(half_l == "top", 1L, 2L),
    ts_pa = if (inherits(pa_end_ts, "POSIXt")) as.numeric(pa_end_ts) else
      suppressWarnings(as.numeric(as.POSIXct(as.character(pa_end_ts), format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"))),
    ts_pi = if (inherits(pitch_end_ts, "POSIXt")) as.numeric(pitch_end_ts) else
      suppressWarnings(as.numeric(as.POSIXct(as.character(pitch_end_ts), format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"))),
    ts_chk = ifelse(is.finite(ts_pa), ts_pa, ts_pi)
  ) |>
  filter(is.finite(ts_chk))

live_fp <- lpt_raw |>
  group_by(game_pk) |>
  summarise(actual_fp = min(ts_chk), .groups = "drop")

game_meta <- DBI::dbGetQuery(con, "
  WITH sc AS (
    SELECT CAST(game_pk AS INTEGER) AS game_pk,
           MIN(CAST(game_date AS DATE)) AS sc_date,
           MIN(home_team) AS home_team,
           MIN(away_team) AS away_team,
           MAX(CASE WHEN inning <= 5 THEN CAST(post_home_score AS INTEGER) ELSE NULL END) AS home_f5_runs,
           MAX(CASE WHEN inning <= 5 THEN CAST(post_away_score AS INTEGER) ELSE NULL END) AS away_f5_runs,
           MAX(CAST(post_home_score AS INTEGER)) + MAX(CAST(post_away_score AS INTEGER)) AS sc_total_runs
    FROM v_statcast
    WHERE game_year = 2026 AND game_type = 'R'
    GROUP BY CAST(game_pk AS INTEGER)
  ),
  sched AS (
    SELECT CAST(game_pk AS INTEGER) AS game_pk,
           MIN(CAST(official_date AS DATE)) AS official_date,
           MIN(game_date) AS start_utc
    FROM v_mlbmeta_schedule
    WHERE season = '2026' AND game_type = 'R'
      AND status_detailed_state IN ('Final', 'Completed Early')
    GROUP BY CAST(game_pk AS INTEGER)
  )
  SELECT sc.game_pk, COALESCE(s.official_date, sc.sc_date) AS official_date,
         sc.home_team, sc.away_team, s.start_utc,
         sc.home_f5_runs, sc.away_f5_runs, sc.sc_total_runs
  FROM sc INNER JOIN sched s ON sc.game_pk = s.game_pk
") |>
  as_tibble() |>
  distinct(game_pk, .keep_all = TRUE) |>
  left_join(live_fp, by = "game_pk") |>
  mutate(
    official_date = as.Date(official_date),
    sched_fp = as.numeric(as.POSIXct(start_utc, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")),
    t_first_pitch = ifelse(is.finite(actual_fp), pmin(sched_fp, actual_fp), sched_fp),
    y_f5_sc = as.integer(home_f5_runs + away_f5_runs)
  )

games26 <- sim26 |>
  inner_join(game_meta, by = "game_pk") |>
  filter(is.finite(t_first_pitch), is.finite(y_f5_sc), is.finite(sc_total_runs)) |>
  arrange(official_date, t_first_pitch, game_pk)

if (is_smoke) {
  games26 <- games26 |>
    filter((official_date >= as.Date("2026-04-01") & official_date <= as.Date("2026-05-15")) |
           (official_date >= as.Date("2026-07-01") & official_date <= as.Date("2026-07-25")))
}

cat(sprintf("    Loaded %d regular-season 2026 games (H1=%d, H2=%d).\n",
            nrow(games26),
            sum(games26$official_date < h1_cut),
            sum(games26$official_date >= h1_cut)))

# Build causal starter-hook state and end-of-half-inning checkpoints
lpt_sub <- lpt_raw |>
  semi_join(games26, by = "game_pk") |>
  arrange(game_pk, at_bat_index)

# Identify starting pitcher for each team (home SP pitches in top half; away SP in bottom half)
sp_ids <- lpt_sub |>
  group_by(game_pk, half_l) |>
  slice_head(n = 1L) |>
  ungroup() |>
  dplyr::select(game_pk, half_l, sp_id = pitcher_id)

# Determine earliest half_idx where a non-SP pitched for each side
hook_half <- lpt_sub |>
  inner_join(sp_ids, by = c("game_pk", "half_l")) |>
  filter(pitcher_id != sp_id) |>
  group_by(game_pk, half_l) |>
  summarise(first_reliever_half = min(half_idx), .groups = "drop") |>
  pivot_wider(names_from = half_l, values_from = first_reliever_half, names_prefix = "rel_")
if (!"rel_top" %in% names(hook_half)) hook_half$rel_top <- NA_integer_
if (!"rel_bottom" %in% names(hook_half)) hook_half$rel_bottom <- NA_integer_

# Compute exact per-half-inning runs BEFORE filtering outs_after == 3 (avoids skipped-half double-counting)
half_scores <- lpt_sub |>
  filter(half_idx >= 1L, half_idx <= 16L) |>
  group_by(game_pk, half_idx) |>
  summarise(max_runs = max(as.integer(home_score) + as.integer(away_score), na.rm = TRUE), .groups = "drop") |>
  arrange(game_pk, half_idx) |>
  group_by(game_pk) |>
  mutate(runs_in_half = pmax(max_runs - lag(max_runs, default = 0L), 0L)) |>
  ungroup()

chk_half <- lpt_sub |>
  filter(outs_after == 3L, half_idx >= 1L, half_idx <= 16L) |>
  group_by(game_pk, half_idx) |>
  slice_max(at_bat_index, n = 1L, with_ties = FALSE) |>
  ungroup() |>
  arrange(game_pk, half_idx) |>
  left_join(half_scores, by = c("game_pk", "half_idx")) |>
  mutate(
    runs_scored = as.integer(home_score) + as.integer(away_score),
    runs_last_half = coalesce(as.integer(runs_in_half), 0L)
  ) |>
  left_join(hook_half, by = "game_pk") |>
  inner_join(
    games26 |> dplyr::select(game_pk, official_date, pred_total, pred_f5, sc_total_runs, y_f5_sc),
    by = "game_pk"
  ) |>
  mutate(
    home_sp_hooked = as.integer(!is.na(rel_top) & half_idx >= rel_top),
    away_sp_hooked = as.integer(!is.na(rel_bottom) & half_idx >= rel_bottom),
    sp_hooked_sum = home_sp_hooked + away_sp_hooked,
    score_diff = as.integer(home_score) - as.integer(away_score),
    abs_diff = abs(score_diff),
    home_leads = as.integer(score_diff > 0L),
    is_tied = as.integer(score_diff == 0L),
    rem_runs_full = pmax(as.integer(sc_total_runs) - runs_scored, 0L),
    rem_runs_f5   = pmax(as.integer(y_f5_sc) - runs_scored, 0L),
    rem_half_full = 18L - half_idx,
    rem_half_f5   = 10L - half_idx,
    split = ifelse(official_date < h1_cut, "H1", "H2")
  )

cat(sprintf("    Built %d half-inning checkpoints across %d games (H1=%d, H2=%d).\n",
            nrow(chk_half), n_distinct(chk_half$game_pk),
            sum(chk_half$split == "H1"), sum(chk_half$split == "H2")))

# ==============================================================================
# 2. Match Real 2026 KXMLBTOTAL & KXMLBF5TOTAL Markets & Live Candles
# ==============================================================================
cat("[2/6] Loading KXMLBTOTAL & KXMLBF5TOTAL via mlbr_kalshi_load_pregame_markets()...\n")

mkt_total   <- mlbr_kalshi_load_pregame_markets(con, lake, games26, series = "KXMLBTOTAL")
mkt_f5total <- mlbr_kalshi_load_pregame_markets(con, lake, games26, series = "KXMLBF5TOTAL")

# Verify settlement alignment (all strikes & primary pre-game line)
mm_tot <- mkt_total |>
  inner_join(games26 |> dplyr::select(game_pk, sc_total_runs), by = "game_pk") |>
  summarise(n = n(), mm = sum((sc_total_runs > line) != (outcome == 1L), na.rm = TRUE))
mm_tot_prim <- mkt_total |>
  filter(is.finite(close_mid)) |>
  group_by(game_pk) |>
  slice_min(abs(close_mid - 0.5), n = 1L, with_ties = FALSE) |>
  ungroup() |>
  inner_join(games26 |> dplyr::select(game_pk, sc_total_runs), by = "game_pk") |>
  summarise(mm = sum((sc_total_runs > line) != (outcome == 1L), na.rm = TRUE))
mm_f5  <- mkt_f5total |>
  inner_join(games26 |> dplyr::select(game_pk, y_f5_sc), by = "game_pk") |>
  summarise(n = n(), mm = sum((y_f5_sc > line) != (outcome == 1L), na.rm = TRUE))
cat(sprintf("    KXMLBTOTAL  : %d contracts (%d games, all-strike mm=%d, primary-line mm=%d)\n",
            mm_tot$n, n_distinct(mkt_total$game_pk), mm_tot$mm, mm_tot_prim$mm))
cat(sprintf("    KXMLBF5TOTAL: %d contracts (%d games, all-strike mm=%d)\n",
            mm_f5$n, n_distinct(mkt_f5total$game_pk), mm_f5$mm))
stopifnot(mm_f5$mm == 0L, mm_tot_prim$mm == 0L, mm_tot$mm <= 1L)

# Extract pre-game primary-line implied total (strictly causal at T-1m before first pitch)
pre_implied <- function(mkt_df) {
  mkt_df |>
    filter(is.finite(close_mid), is.finite(line)) |>
    group_by(game_pk) |>
    slice_min(abs(close_mid - 0.5), n = 1L, with_ties = FALSE) |>
    ungroup() |>
    transmute(game_pk, pre_mkt_total = line + (close_mid - 0.5) * 2.5)
}
pre_tot_mkt <- pre_implied(mkt_total)
pre_f5_mkt  <- pre_implied(mkt_f5total)

chk_half <- chk_half |>
  left_join(pre_tot_mkt, by = "game_pk") |>
  left_join(pre_f5_mkt |> rename(pre_mkt_f5 = pre_mkt_total), by = "game_pk") |>
  mutate(
    pre_rate_full = pmax(coalesce(0.5 * pred_total + 0.5 * pre_mkt_total, pred_total), 2.0) / 18.0,
    pre_rate_f5   = pmax(coalesce(0.5 * pred_f5 + 0.5 * pre_mkt_f5, pred_f5), 1.0) / 10.0
  )

# ==============================================================================
# 3. Fit Strictly Chronological H1 Negative Binomial Remaining-Runs Models
#    (5-Fold Date-Clustered OOF on H1 + Full H1 -> Locked H2)
# ==============================================================================
cat("[3/6] Fitting 5-fold date-clustered OOF H1 Negative Binomial survival models...\n")

fit_nb_oof <- function(df_in, rem_col, rem_half_col, pre_rate_col, max_half) {
  df <- df_in |>
    filter(half_idx <= max_half) |>
    mutate(
      y_rem = as.integer(.data[[rem_col]]),
      rem_hi = as.numeric(.data[[rem_half_col]]),
      log_rem_hi = log(pmax(rem_hi, 0.5)),
      log_pre_rate = log(pmax(as.numeric(.data[[pre_rate_col]]), 0.05))
    )

  h1 <- df |> filter(split == "H1")
  u_dt <- sort(unique(h1$official_date))
  fold_map <- tibble(official_date = u_dt, fold_id = (seq_along(u_dt) - 1L) %% 5L + 1L)
  h1 <- h1 |> left_join(fold_map, by = "official_date")
  h2 <- df |> filter(split == "H2") |> mutate(fold_id = NA_integer_)

  fml <- y_rem ~ offset(log_rem_hi) + log_pre_rate + half_idx + abs_diff + home_leads +
    is_tied + runs_last_half + sp_hooked_sum

  # 5-fold date-clustered OOF predictions on H1
  h1$mu_nb <- NA_real_
  h1$theta_nb <- NA_real_
  for (f in 1:5) {
    tr <- h1 |> filter(fold_id != f)
    va_idx <- which(h1$fold_id == f)
    m_f <- suppressWarnings(MASS::glm.nb(fml, data = tr))
    h1$mu_nb[va_idx] <- pmax(as.numeric(stats::predict(m_f, newdata = h1[va_idx, ], type = "response")), 1e-3)
    h1$theta_nb[va_idx] <- max(as.numeric(m_f$theta), 0.25)
  }

  # Full H1 fit -> locked H2 predictions
  m_full <- suppressWarnings(MASS::glm.nb(fml, data = h1))
  h2$mu_nb <- pmax(as.numeric(stats::predict(m_full, newdata = h2, type = "response")), 1e-3)
  h2$theta_nb <- max(as.numeric(m_full$theta), 0.25)

  bind_rows(h1, h2) |>
    dplyr::select(game_pk, official_date, split, fold_id, half_idx, ts_chk,
                  runs_scored, runs_last_half, score_diff, abs_diff, home_leads, is_tied,
                  sp_hooked_sum, y_rem, rem_hi, mu_nb, theta_nb)
}

nb_full <- fit_nb_oof(chk_half, "rem_runs_full", "rem_half_full", "pre_rate_full", max_half = 16L)
nb_f5   <- fit_nb_oof(chk_half, "rem_runs_f5",   "rem_half_f5",   "pre_rate_f5",   max_half = 9L)

cat(sprintf("    KXMLBTOTAL   NB theta (H1 full) = %.3f | H2 mean pred rem=%.2f vs actual=%.2f\n",
            nb_full$theta_nb[nb_full$split == "H2"][1],
            mean(nb_full$mu_nb[nb_full$split == "H2"]),
            mean(nb_full$y_rem[nb_full$split == "H2"])))
cat(sprintf("    KXMLBF5TOTAL NB theta (H1 full) = %.3f | H2 mean pred rem=%.2f vs actual=%.2f\n",
            nb_f5$theta_nb[nb_f5$split == "H2"][1],
            mean(nb_f5$mu_nb[nb_f5$split == "H2"]),
            mean(nb_f5$y_rem[nb_f5$split == "H2"])))

# ==============================================================================
# 4. Join Live Candles (Strict t<=0 Quote + t+20s Delayed Fill) & Fit Blend
# ==============================================================================
cat("[4/6] Joining live KXMLBTOTAL & KXMLBF5TOTAL candles (t<=0 & t+20s delay)...\n")

join_live_totals_candles <- function(nb_df, mkt_df, series_name) {
  pairs <- nb_df |>
    inner_join(
      mkt_df |> dplyr::select(game_pk, ticker = contract_id, line, outcome),
      by = "game_pk", relationship = "many-to-many"
    ) |>
    mutate(
      rem_needed = as.integer(floor(line) + 1L - runs_scored),
      p_nb_raw = ifelse(rem_needed <= 0L, 1.0,
                        stats::pnbinom(rem_needed - 1L, size = theta_nb, mu = mu_nb, lower.tail = FALSE))
    ) |>
    filter(rem_needed >= 1L, is.finite(p_nb_raw), outcome %in% c(0L, 1L)) |>
    dplyr::select(game_pk, official_date, split, fold_id, half_idx, ts_chk,
                  runs_scored, runs_last_half, abs_diff, sp_hooked_sum,
                  ticker, line, rem_needed, p_nb_raw, y_out = outcome)

  tmp_p <- paste0("tmp_exp95_p_", tolower(series_name))
  tmp_c <- paste0("tmp_exp95_c_", tolower(series_name))
  DBI::dbWriteTable(con, tmp_p, pairs, overwrite = TRUE, temporary = TRUE)
  on.exit(try(DBI::dbRemoveTable(con, tmp_p), silent = TRUE), add = TRUE)

  cnd_path <- sprintf("%s/data/raw/markets_history/kalshi/kalshi_candle/series=%s/*.parquet", lake, series_name)
  DBI::dbExecute(con, sprintf("
    CREATE TEMP TABLE %s AS
    SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
      COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE),
               CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE) >= 1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0
                    ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
      COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE),
               CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE) >= 1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0
                    ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask
    FROM read_parquet('%s', union_by_name=true) c
    INNER JOIN (SELECT DISTINCT ticker FROM %s) t ON c.ticker = t.ticker
    WHERE COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE),
                   CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE) >= 1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0
                        ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) > 0.0
      AND COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE),
                   CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE) >= 1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0
                        ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) < 1.0
  ", tmp_c, cnd_path, tmp_p))
  on.exit(try(DBI::dbRemoveTable(con, tmp_c), silent = TRUE), add = TRUE)

  # Strict ADR-090/ADR-094 same-information-set t=0 quote (first candle >= ts_chk within 180s)
  # & t+20s delayed execution quote (first candle >= ts_q0 + 20 within ts_chk + 300)
  joined <- DBI::dbGetQuery(con, sprintf("
    WITH q0 AS (
      SELECT p.*, c.ts_c AS ts_q0, c.yes_bid AS bid0, c.yes_ask AS ask0,
             (c.yes_ask - c.yes_bid) AS spread0, 0.5 * (c.yes_bid + c.yes_ask) AS mid0,
             ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.half_idx, p.ticker ORDER BY c.ts_c ASC) AS rn0
      FROM %s p
      JOIN %s c ON p.ticker = c.ticker
        AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 180
        AND c.yes_ask >= c.yes_bid
    ),
    q0_best AS (SELECT * FROM q0 WHERE rn0 = 1),
    q20 AS (
      SELECT f.*, c.ts_c AS ts_q20, c.yes_bid AS bid20, c.yes_ask AS ask20,
             ROW_NUMBER() OVER (PARTITION BY f.game_pk, f.half_idx, f.ticker ORDER BY c.ts_c ASC) AS rn20
      FROM q0_best f
      LEFT JOIN %s c ON f.ticker = c.ticker
        AND c.ts_c BETWEEN f.ts_q0 + 20 AND f.ts_chk + 300
        AND c.yes_ask >= c.yes_bid
    )
    SELECT * FROM q20 WHERE rn20 = 1
  ", tmp_p, tmp_c, tmp_c)) |>
    as_tibble() |>
    mutate(
      official_date = as.Date(official_date),
      series = series_name,
      no_ask0 = 1.0 - bid0,
      no_ask20 = ifelse(is.finite(bid20), 1.0 - bid20, NA_real_),
      logit_mid0 = logit(mid0),
      logit_nb = logit(p_nb_raw),
      is_late = as.integer(half_idx >= ifelse(series_name == "KXMLBTOTAL", 11L, 6L))
    )

  # Fit 5-fold date-clustered OOF Platt calibration for NB_State_Survival + NB_Market_Blend on H1
  h1 <- joined |> filter(split == "H1")
  h2 <- joined |> filter(split == "H2")

  h1$p_nb <- NA_real_
  h1$p_blend <- NA_real_
  for (f in 1:5) {
    tr <- h1 |> filter(fold_id != f)
    va_idx <- which(h1$fold_id == f)
    m_nb <- suppressWarnings(stats::glm(y_out ~ logit_nb, data = tr, family = binomial()))
    m_bl <- suppressWarnings(stats::glm(y_out ~ logit_mid0 + logit_nb + runs_last_half + sp_hooked_sum + is_late,
                                        data = tr, family = binomial()))
    h1$p_nb[va_idx] <- clip_p(as.numeric(stats::predict(m_nb, newdata = h1[va_idx, ], type = "response")))
    h1$p_blend[va_idx] <- clip_p(as.numeric(stats::predict(m_bl, newdata = h1[va_idx, ], type = "response")))
  }

  m_nb_full <- suppressWarnings(stats::glm(y_out ~ logit_nb, data = h1, family = binomial()))
  m_bl_full <- suppressWarnings(stats::glm(y_out ~ logit_mid0 + logit_nb + runs_last_half + sp_hooked_sum + is_late,
                                           data = h1, family = binomial()))
  h2$p_nb <- clip_p(as.numeric(stats::predict(m_nb_full, newdata = h2, type = "response")))
  h2$p_blend <- clip_p(as.numeric(stats::predict(m_bl_full, newdata = h2, type = "response")))

  cat(sprintf("    %s: %d live quote pairs (H1=%d, H2=%d) | Blend coefs: mid=%.3f, nb=%.3f, runs_last=%.4f (p=%.4f)\n",
              series_name, nrow(h1) + nrow(h2), nrow(h1), nrow(h2),
              coef(m_bl_full)[["logit_mid0"]], coef(m_bl_full)[["logit_nb"]],
              coef(m_bl_full)[["runs_last_half"]],
              summary(m_bl_full)$coefficients["runs_last_half", "Pr(>|z|)"]))

  list(
    data = bind_rows(h1, h2),
    blend_coefs = as.list(coef(m_bl_full)),
    blend_pvals = as.list(summary(m_bl_full)$coefficients[, "Pr(>|z|)"])
  )
}

res_j_tot <- join_live_totals_candles(nb_full, mkt_total,   "KXMLBTOTAL")
res_j_f5  <- join_live_totals_candles(nb_f5,   mkt_f5total, "KXMLBF5TOTAL")

# ==============================================================================
# 5. Evaluate Gate 1 (Calibration & Overreaction Bias) & Gate 2 (20s IOC Exec)
# ==============================================================================
cat("[5/6] Evaluating Gate 1 (Calibration & Overreaction) and Gate 2 (20s IOC Execution)...\n")

eval_live_totals_market <- function(df_all, series_name, max_spread, seed_base) {
  df_h1 <- df_all |> filter(split == "H1")
  df_h2 <- df_all |> filter(split == "H2")

  # Gate 1A: Calibration & Paired Game-Clustered Bootstrap vs Kalshi_Live_Mid (Locked H2)
  # Evaluate on liquid primary-band quotes (spread0 <= max_spread & mid0 in [0.05, 0.95])
  liq_h2 <- df_h2 |> filter(spread0 <= max_spread, mid0 >= 0.05, mid0 <= 0.95)
  ll_m <- ll_vec(liq_h2$y_out, liq_h2$mid0)
  ll_n <- ll_vec(liq_h2$y_out, liq_h2$p_nb)
  ll_b <- ll_vec(liq_h2$y_out, liq_h2$p_blend)

  b_nb <- boot_paired_diff(ll_n, ll_m, liq_h2$game_pk, n_boot = N_BOOT, seed = seed_base + 1L)
  b_bl <- boot_paired_diff(ll_b, ll_m, liq_h2$game_pk, n_boot = N_BOOT, seed = seed_base + 2L)

  scoring_tbl <- tibble(
    market = series_name,
    model = c("NB_State_Survival", "NB_Market_Blend"),
    n_quotes_h2 = nrow(liq_h2),
    n_games_h2 = n_distinct(liq_h2$game_pk),
    ll_kalshi_bench = mean(ll_m),
    ll_model = c(mean(ll_n), mean(ll_b)),
    diff_ll_bps = 10000.0 * c(b_nb$diff, b_bl$diff),
    ci_lo_bps = 10000.0 * c(b_nb$ci_lo, b_bl$ci_lo),
    ci_hi_bps = 10000.0 * c(b_nb$ci_hi, b_bl$ci_hi),
    p_better = c(b_nb$p_better, b_bl$p_better),
    brier_kalshi = mean(br_vec(liq_h2$y_out, liq_h2$mid0)),
    brier_model = c(mean(br_vec(liq_h2$y_out, liq_h2$p_nb)), mean(br_vec(liq_h2$y_out, liq_h2$p_blend))),
    ece_kalshi = ece_calc(liq_h2$y_out, liq_h2$mid0),
    ece_model = c(ece_calc(liq_h2$y_out, liq_h2$p_nb), ece_calc(liq_h2$y_out, liq_h2$p_blend))
  )

  # Gate 1B: Overreaction & Sticky-Quote Bias by runs_last_half (0, 1, 2+) — t=0 vs t+20s
  bias_tbl <- liq_h2 |>
    mutate(
      runs_bucket = case_when(
        runs_last_half == 0L ~ "0_Runs",
        runs_last_half == 1L ~ "1_Run",
        TRUE                 ~ "2+_Runs"
      ),
      has_20s = is.finite(bid20) & is.finite(ask20) & bid20 > 0.0 & ask20 < 1.0,
      mid20 = ifelse(has_20s, 0.5 * (bid20 + ask20), NA_real_),
      fee_yes0  = mlbr::mlbr_venue_fee("kalshi", pmin(pmax(ask0, 1e-4), 0.9999), fee_mult = 0.5),
      fee_no0   = mlbr::mlbr_venue_fee("kalshi", pmin(pmax(no_ask0, 1e-4), 0.9999), fee_mult = 0.5),
      fee_yes20 = ifelse(has_20s, mlbr::mlbr_venue_fee("kalshi", ifelse(has_20s, pmin(pmax(ask20, 1e-4), 0.9999), 0.5), fee_mult = 0.5), NA_real_),
      fee_no20  = ifelse(has_20s, mlbr::mlbr_venue_fee("kalshi", ifelse(has_20s, pmin(pmax(no_ask20, 1e-4), 0.9999), 0.5), fee_mult = 0.5), NA_real_)
    ) |>
    group_by(runs_bucket) |>
    summarise(
      market = series_name,
      n_quotes = n(),
      n_games = n_distinct(game_pk),
      actual_over_rate = mean(y_out),
      mean_nb_prob = mean(p_nb),
      mean_blend_prob = mean(p_blend),
      mid_bias_bps = 10000.0 * mean(mid0 - y_out),
      mid_bias_20s_bps = 10000.0 * mean(mid20 - y_out, na.rm = TRUE),
      exec_over_edge_bps = 10000.0 * mean(y_out - (ask0 + fee_yes0)),
      exec_over_edge_20s_bps = 10000.0 * mean(y_out - (ask20 + fee_yes20), na.rm = TRUE),
      exec_under_edge_bps = 10000.0 * mean((1.0 - y_out) - (no_ask0 + fee_no0)),
      exec_under_edge_20s_bps = 10000.0 * mean((1.0 - y_out) - (no_ask20 + fee_no20), na.rm = TRUE),
      mean_spread_bps = 10000.0 * mean(spread0),
      .groups = "drop"
    ) |>
    dplyr::select(market, runs_bucket, everything())

  # Gate 1C: Bias by Game Phase (Early / Mid / Late)
  phase_tbl <- liq_h2 |>
    mutate(
      phase = if (series_name == "KXMLBTOTAL") {
        case_when(half_idx <= 4L ~ "Early_Inn1_2", half_idx <= 10L ~ "Mid_Inn3_5", TRUE ~ "Late_Inn6_8")
      } else {
        case_when(half_idx <= 3L ~ "Early_Inn1_2T", half_idx <= 6L ~ "Mid_Inn2B_3B", TRUE ~ "Late_Inn4_5T")
      },
      has_20s = is.finite(bid20) & is.finite(ask20) & bid20 > 0.0 & ask20 < 1.0,
      mid20 = ifelse(has_20s, 0.5 * (bid20 + ask20), NA_real_),
      fee_yes20 = ifelse(has_20s, mlbr::mlbr_venue_fee("kalshi", ifelse(has_20s, pmin(pmax(ask20, 1e-4), 0.9999), 0.5), fee_mult = 0.5), NA_real_),
      fee_no20  = ifelse(has_20s, mlbr::mlbr_venue_fee("kalshi", ifelse(has_20s, pmin(pmax(no_ask20, 1e-4), 0.9999), 0.5), fee_mult = 0.5), NA_real_)
    ) |>
    group_by(phase) |>
    summarise(
      market = series_name,
      n_quotes = n(),
      mid_bias_bps = 10000.0 * mean(mid0 - y_out),
      mid_bias_20s_bps = 10000.0 * mean(mid20 - y_out, na.rm = TRUE),
      exec_over_edge_20s_bps = 10000.0 * mean(y_out - (ask20 + fee_yes20), na.rm = TRUE),
      exec_under_edge_20s_bps = 10000.0 * mean((1.0 - y_out) - (no_ask20 + fee_no20), na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::select(market, phase, everything())

  # Gate 2: Realistic 20s-Delay Executable Taker ROI (Deduplicated 1st Entry per Game-Series)
  eval_exec <- function(df_split, model_name, p_col, side_mode, slip, fee_mult, edge_min, seed_off) {
    d <- df_split |>
      filter(spread0 <= max_spread) |>
      mutate(
        p_hat = shrink_epistemic(.data[[p_col]], se = 0.020),
        fee_yes0 = mlbr::mlbr_venue_fee("kalshi", pmin(pmax(ask0, 1e-4), 0.9999), fee_mult = fee_mult),
        fee_no0  = mlbr::mlbr_venue_fee("kalshi", pmin(pmax(no_ask0, 1e-4), 0.9999), fee_mult = fee_mult),
        edge_yes0 = p_hat - (ask0 + fee_yes0),
        edge_no0  = (1.0 - p_hat) - (no_ask0 + fee_no0)
      )

    cand <- if (side_mode == "YES_Only") {
      d |> filter(edge_yes0 >= edge_min) |>
        mutate(bet_side = "YES", edge_t0 = edge_yes0, ask_t0 = ask0, fee_t0 = fee_yes0, cost_t0 = ask0 + fee_yes0,
               ask_t20 = ask20, bet_y = as.integer(y_out), p_side = p_hat)
    } else if (side_mode == "NO_Only") {
      d |> filter(edge_no0 >= edge_min) |>
        mutate(bet_side = "NO", edge_t0 = edge_no0, ask_t0 = no_ask0, fee_t0 = fee_no0, cost_t0 = no_ask0 + fee_no0,
               ask_t20 = no_ask20, bet_y = 1L - as.integer(y_out), p_side = 1.0 - p_hat)
    } else {
      d |> mutate(
        bet_side = ifelse(edge_yes0 >= edge_no0, "YES", "NO"),
        edge_t0 = pmax(edge_yes0, edge_no0),
        ask_t0 = ifelse(bet_side == "YES", ask0, no_ask0),
        fee_t0 = ifelse(bet_side == "YES", fee_yes0, fee_no0),
        cost_t0 = ask_t0 + fee_t0,
        ask_t20 = ifelse(bet_side == "YES", ask20, no_ask20),
        bet_y = ifelse(bet_side == "YES", as.integer(y_out), 1L - as.integer(y_out)),
        p_side = ifelse(bet_side == "YES", p_hat, 1.0 - p_hat)
      ) |> filter(edge_t0 >= edge_min)
    }

    # Strictly causal t=0 deduplication: top edge strike per checkpoint, then 1st entry per game
    cand_dedup <- cand |>
      arrange(official_date, game_pk, half_idx, desc(edge_t0)) |>
      group_by(game_pk, half_idx) |>
      slice_head(n = 1L) |>
      ungroup() |>
      arrange(official_date, game_pk, half_idx) |>
      group_by(game_pk) |>
      slice_head(n = 1L) |>
      ungroup()

    n_sig <- nrow(cand_dedup)
    if (n_sig == 0L) {
      return(list(
        row = tibble(market = series_name, model = model_name, sleeve = side_mode,
                     slip_c = as.integer(round(slip * 100)), fee_mult = fee_mult,
                     edge_min_c = as.integer(round(edge_min * 100)),
                     n_signals = 0L, n_filled = 0L, fill_rate_pct = 0.0,
                     roi_pct = NA_real_, roi_ci_lo = NA_real_, roi_ci_hi = NA_real_,
                     p_pos = NA_real_, shafer_e = 1.0),
        trades = tibble()
      ))
    }

    filled <- cand_dedup |>
      filter(is.finite(ask_t20), ask_t20 > 0.0, ask_t20 < 1.0, ask_t20 <= ask_t0 + slip)

    n_fill <- nrow(filled)
    if (n_fill < 5L) {
      return(list(
        row = tibble(market = series_name, model = model_name, sleeve = side_mode,
                     slip_c = as.integer(round(slip * 100)), fee_mult = fee_mult,
                     edge_min_c = as.integer(round(edge_min * 100)),
                     n_signals = n_sig, n_filled = n_fill, fill_rate_pct = 100.0 * n_fill / n_sig,
                     roi_pct = NA_real_, roi_ci_lo = NA_real_, roi_ci_hi = NA_real_,
                     p_pos = NA_real_, shafer_e = 1.0),
        trades = tibble()
      ))
    }

    st <- mlbr::mlbr_venue_settle("kalshi", filled$ask_t20, filled$bet_y, fee_mult = fee_mult)
    filled <- filled |>
      mutate(
        cost_unit = st$cost,
        pnl_unit = st$pnl,
        fee_unit = st$fee,
        edge_net = p_side - cost_unit
      )

    br <- boot_cluster_roi(filled$pnl_unit, filled$cost_unit, filled$game_pk,
                           n_boot = N_BOOT, seed = seed_base + seed_off)
    ev <- tryCatch(
      mlbr::mlbr_clustered_evalue_test(
        outcomes = filled$bet_y,
        p_mkt = pmin(pmax(filled$cost_unit, 1e-3), 0.999),
        cluster_id = as.character(filled$game_pk),
        lambda_bet = 0.02,
        weights = filled$cost_unit,
        time_order = as.numeric(filled$ts_q20)
      )$e_value,
      error = function(e) 1.0
    )

    list(
      row = tibble(market = series_name, model = model_name, sleeve = side_mode,
                   slip_c = as.integer(round(slip * 100)), fee_mult = fee_mult,
                   edge_min_c = as.integer(round(edge_min * 100)),
                   n_signals = n_sig, n_filled = n_fill, fill_rate_pct = 100.0 * n_fill / n_sig,
                   roi_pct = br$roi_pct, roi_ci_lo = br$ci_lo, roi_ci_hi = br$ci_hi,
                   p_pos = br$p_pos, shafer_e = ev),
      trades = filled
    )
  }

  # Evaluate H1 OOF Gate (5-fold OOF) on primary 1c IOC / 0.5x fee + 2c IOC + 1.0x fee + 3c edge sensitivity
  specs <- tribble(
    ~model,              ~p_col,    ~side,      ~slip, ~fm, ~emin, ~soff,
    "NB_State_Survival", "p_nb",    "Both",     0.01,  0.5, 0.02,  10L,
    "NB_State_Survival", "p_nb",    "YES_Only", 0.01,  0.5, 0.02,  11L,
    "NB_State_Survival", "p_nb",    "NO_Only",  0.01,  0.5, 0.02,  12L,
    "NB_State_Survival", "p_nb",    "Both",     0.02,  0.5, 0.02,  13L,
    "NB_State_Survival", "p_nb",    "Both",     0.01,  1.0, 0.02,  14L,
    "NB_State_Survival", "p_nb",    "Both",     0.01,  0.5, 0.03,  15L,
    "NB_Market_Blend",   "p_blend", "Both",     0.01,  0.5, 0.02,  20L,
    "NB_Market_Blend",   "p_blend", "YES_Only", 0.01,  0.5, 0.02,  21L,
    "NB_Market_Blend",   "p_blend", "NO_Only",  0.01,  0.5, 0.02,  22L,
    "NB_Market_Blend",   "p_blend", "Both",     0.02,  0.5, 0.02,  23L,
    "NB_Market_Blend",   "p_blend", "Both",     0.01,  1.0, 0.02,  24L,
    "NB_Market_Blend",   "p_blend", "Both",     0.01,  0.5, 0.03,  25L
  )

  rows <- list()
  primary_trades <- NULL
  primary_h1_pass <- FALSE
  for (i in seq_len(nrow(specs))) {
    sp <- specs[i, ]
    r_h1 <- eval_exec(df_h1, sp$model, sp$p_col, sp$side, sp$slip, sp$fm, sp$emin, sp$soff + 100L)
    r_h2 <- eval_exec(df_h2, sp$model, sp$p_col, sp$side, sp$slip, sp$fm, sp$emin, sp$soff)
    h1_pass <- is.finite(r_h1$row$roi_ci_lo) && r_h1$row$roi_ci_lo > 0.0
    rows[[i]] <- r_h2$row |>
      mutate(h1_oof_roi_pct = r_h1$row$roi_pct,
             h1_oof_roi_ci_lo = r_h1$row$roi_ci_lo,
             h1_gate_pass = h1_pass)
    if (sp$model == "NB_Market_Blend" && sp$side == "Both" && sp$slip == 0.01 && sp$fm == 0.5 && sp$emin == 0.02) {
      primary_trades <- r_h2$trades
      primary_h1_pass <- h1_pass
    }
  }

  list(
    scoring = scoring_tbl,
    bias = bias_tbl,
    phase = phase_tbl,
    exec = bind_rows(rows),
    primary_trades = primary_trades,
    primary_h1_pass = primary_h1_pass
  )
}

ev_tot <- eval_live_totals_market(res_j_tot$data, "KXMLBTOTAL",   max_spread = 0.05, seed_base = 9510L)
ev_f5  <- eval_live_totals_market(res_j_f5$data,  "KXMLBF5TOTAL", max_spread = 0.08, seed_base = 9550L)

scoring_all <- bind_rows(ev_tot$scoring, ev_f5$scoring)
bias_all    <- bind_rows(ev_tot$bias, ev_f5$bias)
phase_all   <- bind_rows(ev_tot$phase, ev_f5$phase)
exec_all    <- bind_rows(ev_tot$exec, ev_f5$exec)

cat("\n--- Gate 1A: Locked 2026 H2 Calibration vs Kalshi_Live_Mid ---\n")
print(scoring_all |> dplyr::select(market, model, n_quotes_h2, ll_kalshi_bench, ll_model, diff_ll_bps, ci_lo_bps, ci_hi_bps, ece_kalshi, ece_model))

cat("\n--- Gate 1B: Overreaction & Sticky-Quote Bias by Runs in Just-Completed Half-Inning (Locked H2) ---\n")
print(bias_all)

cat("\n--- Gate 2: Locked 2026 H2 20s-Delay Executable IOC Taker ROI ---\n")
print(exec_all |> dplyr::select(market, model, sleeve, slip_c, fee_mult, n_filled, fill_rate_pct, roi_pct, roi_ci_lo, roi_ci_hi, shafer_e, h1_oof_roi_pct, h1_gate_pass), n = 30)

# ==============================================================================
# 6. Gate 3: $10,000 Causal S2 Portfolio (Live KXMLBKS + Live Totals/F5)
# ==============================================================================
cat("\n[6/6] Running locked 2026 H2 $10,000 S2 portfolio & cross-market correlation vs KXMLBKS...\n")

sched26 <- arrow::open_dataset(file.path(lake, "data/raw/mlbmeta/schedule-2026.parquet")) |>
  dplyr::select(game_pk, game_date = official_date, teams_home_team_id, teams_away_team_id) |>
  mutate(game_date = as.Date(game_date)) |>
  distinct(game_pk, .keep_all = TRUE) |>
  collect()

live_ts <- arrow::open_dataset(file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps/season=2026")) |>
  collect() |>
  mutate(
    game_date = as.Date(game_date),
    ts_epoch = if (inherits(pitch_end_ts, "POSIXt")) as.numeric(pitch_end_ts) else
      suppressWarnings(as.numeric(as.POSIXct(pitch_end_ts, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")))
  ) |>
  filter(!is.na(ts_epoch))

chk_base <- build_live_kprop_checkpoints(live_ts, sched26, load_prior_season_batter_seed(lake))
ctx <- load_unified_v21_training_context(lake, 2026L)
chk_k <- attach_unified_v21_features(chk_base, ctx$pn21_inn, c99_k = ctx$c99_k)

train_k_h1 <- chk_k |> filter(game_date < h1_cut)
test_k_h2  <- chk_k |> filter(game_date >= h1_cut)
if (is_smoke) test_k_h2 <- test_k_h2 |> filter(game_date <= as.Date("2026-07-25"))

fit_k_h1 <- mlbr::fit_live_hook_survival(train_k_h1, newdata = test_k_h2, cross_fit = TRUE,
                                         stage2_extra_terms = UNIFIED_V21_TERMS)
test_k_h2 <- test_k_h2 |> mutate(
  mu = as.numeric(fit_k_h1$predictions$mu_rem),
  r_disp = pmax(as.numeric(fit_k_h1$predictions$theta_rem), 0.25)
)

mkts_ks <- kxmlbks_settled_markets(con, lake, from_date = "2026-07-01")
chk_ku <- test_k_h2 |> mutate(name_key = mlbr::normalize_pitcher_key(sp_name)) |>
  group_by(game_date, name_key) |> filter(n_distinct(sp_mlbam) == 1L, n_distinct(game_pk) == 1L) |> ungroup()

pairs_ks <- chk_ku |>
  inner_join(mkts_ks, by = c("game_date", "name_key"), relationship = "many-to-many") |>
  mutate(
    k_need = pmax(as.integer(strike) - as.integer(k_so_far), 0L),
    p_model = ifelse(k_need <= 0L, 1.0, stats::pnbinom(k_need - 1L, size = r_disp, mu = pmax(mu, 1e-4), lower.tail = FALSE))
  ) |>
  filter(k_need > 0L, is.finite(p_model), y_out %in% c(0L, 1L)) |>
  dplyr::select(game_pk, game_date, sp_mlbam, inning, ts_chk, k_so_far, p_model, ticker, strike, y_out)

DBI::dbWriteTable(con, "tmp_exp95_ks_pairs", pairs_ks, overwrite = TRUE, temporary = TRUE)
DBI::dbExecute(con, sprintf("
  CREATE TEMP TABLE tmp_exp95_ks_candles AS
  SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
    COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>=1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
    COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>=1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask
  FROM read_parquet('%s/data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet', union_by_name=true) c
  INNER JOIN (SELECT DISTINCT ticker FROM tmp_exp95_ks_pairs) t ON c.ticker = t.ticker
  WHERE COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>=1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) > 0
    AND COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>=1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) < 1
", lake))

k_signals <- DBI::dbGetQuery(con, "
  WITH q0 AS (
    SELECT p.*, c.ts_c AS ts_q0, c.yes_bid AS bid0, c.yes_ask AS ask0,
           (c.yes_ask - c.yes_bid) AS spread0, 0.5 * (c.yes_bid + c.yes_ask) AS mid0,
           ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.sp_mlbam, p.inning, p.strike ORDER BY c.ts_c ASC) AS rn
    FROM tmp_exp95_ks_pairs p
    JOIN tmp_exp95_ks_candles c ON p.ticker = c.ticker
      AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 180
      AND c.yes_ask >= c.yes_bid
  ),
  q0_first AS (SELECT * FROM q0 WHERE rn = 1),
  q20 AS (
    SELECT f.*, c.ts_c AS ts_q20, c.yes_bid AS bid20, c.yes_ask AS ask20,
           ROW_NUMBER() OVER (PARTITION BY f.game_pk, f.sp_mlbam, f.inning, f.strike ORDER BY c.ts_c ASC) AS rn20
    FROM q0_first f
    LEFT JOIN tmp_exp95_ks_candles c ON f.ticker = c.ticker
      AND c.ts_c BETWEEN f.ts_q0 + 20 AND f.ts_chk + 300
      AND c.yes_ask >= c.yes_bid
  )
  SELECT * FROM q20 WHERE rn20 = 1
") |>
  as_tibble() |>
  mutate(
    game_date = as.Date(game_date),
    p_no = 1.0 - clip_p(p_model),
    p_no_shrunk = shrink_epistemic(p_no, se = 0.025),
    sig_t0 = (spread0 <= 0.06) & ((mid0 - p_model) >= 0.05),
    no_ask0 = 1.0 - bid0,
    fee_no0 = mlbr::mlbr_venue_fee("kalshi", pmin(pmax(no_ask0, 1e-4), 0.99), fee_mult = 0.5),
    cost_t0 = no_ask0 + fee_no0,
    edge_t0_kelly = p_no_shrunk - cost_t0,
    filled_20s = is.finite(bid20) & is.finite(ask20),
    no_ask_exec = ifelse(filled_20s, pmin((1.0 - bid20) + 0.01, 0.99), NA_real_),
    fee_no = ifelse(filled_20s, mlbr::mlbr_venue_fee("kalshi", ifelse(filled_20s, pmin(pmax(no_ask_exec, 1e-4), 0.99), 0.5), fee_mult = 0.5), NA_real_),
    edge_net = ifelse(filled_20s, p_no_shrunk - (no_ask_exec + fee_no), NA_real_),
    edge_t0 = mid0 - p_model,
    bet_y = 1L - as.integer(y_out)
  ) |>
  filter(sig_t0, is.finite(edge_t0_kelly), edge_t0_kelly > 0.0) |>
  group_by(game_pk, sp_mlbam, inning) |>
  slice_max(order_by = edge_t0, n = 1L, with_ties = FALSE) |>
  ungroup() |>
  filter(filled_20s, is.finite(no_ask_exec)) |>
  mutate(
    leg = "KXMLBKS",
    cost_unit = no_ask_exec + fee_no,
    pnl_unit = bet_y - cost_unit,
    p_side = p_no_shrunk,
    h1_pass = TRUE
  ) |>
  dplyr::select(game_date, game_pk, ts_exec = ts_q20, leg, edge_t0 = edge_t0_kelly, cost_t0,
                cost_unit, pnl_unit, bet_y, p_side, h1_pass)

# Combine with live totals primary signals (NB_Market_Blend, Both, 1c IOC, 0.5x fee)
tot_signals <- bind_rows(
  if (!is.null(ev_tot$primary_trades) && nrow(ev_tot$primary_trades) > 0L)
    ev_tot$primary_trades |> mutate(leg = "KXMLBTOTAL", h1_pass = ev_tot$primary_h1_pass) else tibble(),
  if (!is.null(ev_f5$primary_trades) && nrow(ev_f5$primary_trades) > 0L)
    ev_f5$primary_trades |> mutate(leg = "KXMLBF5TOTAL", h1_pass = ev_f5$primary_h1_pass) else tibble()
)

if (nrow(tot_signals) > 0L) {
  tot_signals <- tot_signals |>
    transmute(game_date = official_date, game_pk, ts_exec = ts_q20, leg,
              edge_t0, cost_t0, cost_unit, pnl_unit, bet_y, p_side, h1_pass)
} else {
  tot_signals <- tibble(game_date = as.Date(character()), game_pk = integer(), ts_exec = numeric(),
                        leg = character(), edge_t0 = numeric(), cost_t0 = numeric(),
                        cost_unit = numeric(), pnl_unit = numeric(), bet_y = integer(),
                        p_side = numeric(), h1_pass = logical())
}

# Cross-market game-level PnL correlation with KXMLBKS
k_by_game <- k_signals |> group_by(game_pk) |> summarise(k_pnl = mean(pnl_unit), .groups = "drop")
corr_rows <- list()
for (lg in c("KXMLBTOTAL", "KXMLBF5TOTAL")) {
  sub_g <- tot_signals |> filter(leg == lg) |> group_by(game_pk) |> summarise(t_pnl = mean(pnl_unit), .groups = "drop")
  j_g <- inner_join(k_by_game, sub_g, by = "game_pk")
  cc <- boot_cluster_corr(j_g$k_pnl, j_g$t_pnl, j_g$game_pk, n_boot = N_BOOT, seed = 9580L)
  corr_rows[[lg]] <- tibble(pair = paste0("KXMLBKS_vs_", lg), n_overlap_games = cc$n,
                            r = cc$r, ci_lo = cc$ci_lo, ci_hi = cc$ci_hi)
}
corr_tbl <- bind_rows(corr_rows)

run_live_s2_portfolio <- function(strat_name, include_tot = FALSE, gated = TRUE,
                                  bankroll0 = 10000.0, q_max = 25L,
                                  kelly_mult = 0.20, max_game_exp = 0.05, max_day_exp = 0.50) {
  sigs <- if (include_tot) {
    bind_rows(k_signals, tot_signals |> filter(!gated | h1_pass))
  } else {
    k_signals
  }
  u_dates <- sort(unique(c(k_signals$game_date, tot_signals$game_date)))
  bankroll <- bankroll0
  peak_b <- bankroll0
  max_dd <- 0.0
  daily_eq <- vector("list", length(u_dates))
  all_trades <- list()
  t_idx <- 0L

  for (di in seq_along(u_dates)) {
    dt <- u_dates[di]
    day_sigs <- sigs |> filter(game_date == dt) |> arrange(ts_exec, desc(edge_t0))
    day_cost <- 0.0
    day_pnl  <- 0.0
    game_exp <- list()

    if (nrow(day_sigs) > 0L && bankroll > 10.0) {
      for (i in seq_len(nrow(day_sigs))) {
        r <- day_sigs[i, ]
        if (!is.finite(r$edge_t0) || r$edge_t0 <= 0.0) next
        rem_day <- max(0.0, max_day_exp * bankroll - day_cost)
        g_key <- as.character(r$game_pk)
        cur_g <- if (!is.null(game_exp[[g_key]])) game_exp[[g_key]] else 0.0
        rem_g <- max(0.0, max_game_exp * bankroll - cur_g)
        cap_dol <- min(rem_day, rem_g)
        if (cap_dol < r$cost_t0) next

        # Strictly causal t=0 Kelly sizing (ADR-090); realized PnL settled at t+20s fill price (cost_unit)
        f_kelly <- kelly_mult * r$edge_t0 / max(1.0 - r$cost_t0, 0.05)
        q_raw <- floor(min(f_kelly * bankroll, cap_dol) / r$cost_t0)
        q_ord <- as.integer(min(q_raw, q_max))
        if (q_ord < 1L) next

        c_dol <- q_ord * r$cost_unit
        p_dol <- q_ord * r$pnl_unit
        day_cost <- day_cost + c_dol
        day_pnl  <- day_pnl + p_dol
        game_exp[[g_key]] <- cur_g + c_dol
        t_idx <- t_idx + 1L
        all_trades[[t_idx]] <- tibble(
          game_date = dt, game_pk = r$game_pk, leg = r$leg,
          qty = q_ord, cost = c_dol, pnl = p_dol
        )
      }
    }
    bankroll <- max(0.0, bankroll + day_pnl)
    peak_b <- max(peak_b, bankroll)
    dd <- if (peak_b > 0) (bankroll - peak_b) / peak_b else 0.0
    max_dd <- min(max_dd, dd)
    daily_eq[[di]] <- tibble(strategy = strat_name, game_date = dt,
                             bankroll = bankroll, day_pnl = day_pnl, day_cost = day_cost, dd_pct = 100.0 * dd)
  }

  eq_df <- bind_rows(daily_eq)
  tr_df <- if (length(all_trades) > 0L) bind_rows(all_trades) else tibble(game_date = as.Date(character()), game_pk = integer(), leg = character(), qty = integer(), cost = numeric(), pnl = numeric())
  br <- boot_cluster_roi(tr_df$pnl, tr_df$cost, tr_df$game_pk, n_boot = N_BOOT, seed = 9590L)
  day_ret <- eq_df$day_pnl / pmax(lag(eq_df$bankroll, default = bankroll0), 100.0)
  sharpe <- if (stats::sd(day_ret) > 0) sqrt(length(u_dates)) * mean(day_ret) / stats::sd(day_ret) else 0.0
  net_ret_pct <- 100.0 * (bankroll - bankroll0) / bankroll0
  calmar <- if (abs(max_dd) > 1e-6) (net_ret_pct / 100.0) / abs(max_dd) else NA_real_

  list(
    summary = tibble(
      strategy = strat_name,
      n_trades = nrow(tr_df),
      n_trades_k = sum(tr_df$leg == "KXMLBKS"),
      n_trades_tot = sum(tr_df$leg != "KXMLBKS"),
      total_staked = sum(tr_df$cost),
      net_pnl = bankroll - bankroll0,
      end_bankroll = bankroll,
      roi_pct = br$roi_pct,
      roi_ci_lo = br$ci_lo,
      roi_ci_hi = br$ci_hi,
      max_dd_pct = 100.0 * max_dd,
      calmar = calmar,
      sharpe = sharpe
    ),
    equity = eq_df
  )
}

p1 <- run_live_s2_portfolio("P1_KProp_Only",         include_tot = FALSE, gated = TRUE)
p2 <- run_live_s2_portfolio("P2_Combined_Naive",     include_tot = TRUE,  gated = FALSE)
p3 <- run_live_s2_portfolio("P3_Combined_S2_Gated",  include_tot = TRUE,  gated = TRUE)

port_summary <- bind_rows(p1$summary, p2$summary, p3$summary)
port_equity  <- bind_rows(p1$equity,  p2$equity,  p3$equity)

cat("\n--- Gate 3: Locked 2026 H2 $10,000 S2 Portfolio Summary (Q_max=25, 20s Delay, 1c IOC) ---\n")
print(port_summary)
cat("\n--- Cross-Market PnL Correlation vs Live KXMLBKS ---\n")
print(corr_tbl)

# ==============================================================================
# 7. Save ADR-021-Clean Gold Parquets, Summary JSON & 3 Dark Cyber 4-Asset Figures
# ==============================================================================
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(scoring_all),  file.path(out_proc, "exp095_live_totals_scoring.parquet"),  compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(bias_all),     file.path(out_proc, "exp095_overreaction_bias.parquet"),     compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(phase_all),    file.path(out_proc, "exp095_phase_bias.parquet"),            compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(exec_all),     file.path(out_proc, "exp095_live_totals_exec_roi.parquet"),  compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(corr_tbl),     file.path(out_proc, "exp095_cross_market_corr.parquet"),     compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(port_summary), file.path(out_proc, "exp095_portfolio_summary.parquet"),     compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(port_equity),  file.path(out_proc, "exp095_portfolio_equity.parquet"),      compression = "zstd")

# Figure 1: Overreaction vs Quote-Lag Decay (t=0 vs t+20s Mid Bias & Executable Over Edge)
fig1_df <- bias_all |>
  pivot_longer(cols = c(mid_bias_bps, mid_bias_20s_bps, exec_over_edge_bps, exec_over_edge_20s_bps),
               names_to = "metric", values_to = "bps") |>
  mutate(
    metric_lbl = recode(metric,
      mid_bias_bps = "Mid Bias (t=0)",
      mid_bias_20s_bps = "Mid Bias (t+20s)",
      exec_over_edge_bps = "Exec Over Edge (t=0)",
      exec_over_edge_20s_bps = "Exec Over Edge (t+20s)"
    ),
    runs_bucket = factor(runs_bucket, levels = c("0_Runs", "1_Run", "2+_Runs"))
  )

p1_gg <- ggplot(fig1_df, aes(x = runs_bucket, y = bps, fill = metric_lbl)) +
  geom_hline(yintercept = 0, color = "#64748b", linetype = "dashed") +
  geom_col(position = position_dodge(width = 0.78), width = 0.72) +
  facet_wrap(~market, scales = "free_y") +
  scale_fill_manual(values = c("Mid Bias (t=0)" = "#38bdf8",
                               "Mid Bias (t+20s)" = "#818cf8",
                               "Exec Over Edge (t=0)" = "#10b981",
                               "Exec Over Edge (t+20s)" = "#f59e0b")) +
  labs(
    title = "Live KXMLBTOTAL & KXMLBF5TOTAL: Quote-Lag Under-Reaction at t=0 vs. Repricing at t+20s",
    subtitle = "Locked 2026 H2 | Liquid quotes (spread <= 5c Total / <= 8c F5) | ADR-023 0.5x Kalshi taker fee",
    x = "Runs Scored in Just-Completed Half-Inning",
    y = "Basis Points (bps)",
    fill = NULL,
    caption = "EXP-095 | Transient t=0 under-reaction after 2+-run innings decays inside spread + fee by t+20s"
  ) +
  theme_cyber() +
  theme(legend.position = "bottom")

mkts_f1 <- unique(fig1_df$market)
p1_ly <- plotly::subplot(
  lapply(seq_along(mkts_f1), function(idx) {
    mk <- mkts_f1[idx]
    sub <- fig1_df |> filter(market == mk)
    plotly::plot_ly(sub, x = ~runs_bucket, y = ~bps, color = ~metric_lbl,
                    colors = c("Mid Bias (t=0)" = "#38bdf8",
                               "Mid Bias (t+20s)" = "#818cf8",
                               "Exec Over Edge (t=0)" = "#10b981",
                               "Exec Over Edge (t+20s)" = "#f59e0b"),
                    type = "bar", legendgroup = ~metric_lbl, showlegend = (idx == 1L))
  }),
  nrows = 1L, shareY = FALSE, titleX = TRUE
) |>
  plotly::layout(
    barmode = "group",
    title = list(text = "Live Totals & F5 Totals: Quote-Lag Under-Reaction (t=0 vs t+20s, Locked 2026 H2)", font = list(color = "#38bdf8")),
    annotations = list(
      list(text = mkts_f1[1], x = 0.22, y = 1.04, xref = "paper", yref = "paper", showarrow = FALSE, font = list(color = "#38bdf8", size = 13)),
      list(text = mkts_f1[2], x = 0.78, y = 1.04, xref = "paper", yref = "paper", showarrow = FALSE, font = list(color = "#38bdf8", size = 13))
    ),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    legend = list(orientation = "h", y = -0.15)
  )
save_4assets(p1_gg, p1_ly, fig1_df, "fig_95_overreaction_bias")

# Figure 2: 20s-Delay Executable IOC Taker ROI & 95% Game-Clustered CIs
fig2_df <- exec_all |>
  filter(fee_mult == 0.5, slip_c == 1L, edge_min_c == 2L) |>
  mutate(label = paste0(model, " | ", sleeve))

p2_gg <- ggplot(fig2_df, aes(x = roi_pct, y = reorder(label, roi_pct), color = model)) +
  geom_vline(xintercept = 0, color = "#64748b", linetype = "dashed") +
  geom_segment(aes(x = roi_ci_lo, xend = roi_ci_hi, y = reorder(label, roi_pct), yend = reorder(label, roi_pct)), linewidth = 0.9) +
  geom_point(size = 3.2) +
  facet_wrap(~market, scales = "free_y") +
  scale_color_manual(values = c("NB_State_Survival" = "#38bdf8", "NB_Market_Blend" = "#10b981")) +
  labs(
    title = "Live KXMLBTOTAL & KXMLBF5TOTAL: 20s-Delay 1c IOC Taker ROI (Locked 2026 H2)",
    subtitle = "Deduplicated 1st entry per game-series | Executable ask0 + 0.5x fee trigger (edge >= 2c) | 95% Game-Clustered Bootstrap CI",
    x = "Realized Net ROI (%)",
    y = NULL,
    color = "Model",
    caption = "EXP-095 | Strict t=0 signal freeze & ADR-090 20s execution delay"
  ) +
  theme_cyber() +
  theme(legend.position = "bottom")

mkts_f2 <- unique(fig2_df$market)
p2_ly <- plotly::subplot(
  lapply(seq_along(mkts_f2), function(idx) {
    mk <- mkts_f2[idx]
    sub <- fig2_df |> filter(market == mk) |> arrange(roi_pct)
    plotly::plot_ly(sub, x = ~roi_pct, y = ~label, color = ~model,
                    colors = c("NB_State_Survival" = "#38bdf8", "NB_Market_Blend" = "#10b981"),
                    type = "scatter", mode = "markers",
                    error_x = list(type = "data", symmetric = FALSE,
                                   array = sub$roi_ci_hi - sub$roi_pct,
                                   arrayminus = sub$roi_pct - sub$roi_ci_lo),
                    marker = list(size = 9),
                    legendgroup = ~model, showlegend = (idx == 1L))
  }),
  nrows = 1L, shareY = FALSE, titleX = TRUE
) |>
  plotly::layout(
    title = list(text = "Live Totals & F5 Totals: 20s-Delay 1c IOC Taker ROI (Locked 2026 H2)", font = list(color = "#38bdf8")),
    annotations = list(
      list(text = mkts_f2[1], x = 0.22, y = 1.04, xref = "paper", yref = "paper", showarrow = FALSE, font = list(color = "#38bdf8", size = 13)),
      list(text = mkts_f2[2], x = 0.78, y = 1.04, xref = "paper", yref = "paper", showarrow = FALSE, font = list(color = "#38bdf8", size = 13))
    ),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    legend = list(orientation = "h", y = -0.15)
  )
save_4assets(p2_gg, p2_ly, fig2_df, "fig_95_live_totals_roi")

# Figure 3: $10,000 Locked 2026 H2 S2 Portfolio Equity Curves
p3_gg <- ggplot(port_equity, aes(x = game_date, y = bankroll, color = strategy, linetype = strategy)) +
  geom_hline(yintercept = 10000, color = "#64748b", linetype = "dotted") +
  geom_line(linewidth = 1.1) +
  scale_color_manual(values = c("P1_KProp_Only" = "#38bdf8",
                                "P2_Combined_Naive" = "#f43f5e",
                                "P3_Combined_S2_Gated" = "#10b981")) +
  scale_linetype_manual(values = c("P1_KProp_Only" = "solid",
                                   "P2_Combined_Naive" = "dashed",
                                   "P3_Combined_S2_Gated" = "dotdash")) +
  labs(
    title = "Locked 2026 H2 $10,000 Live S2 Portfolio: KXMLBKS + Live Totals / F5 Totals",
    subtitle = "Q_max = 25 | 20s delay | 1c IOC | 5% game cap | Strict H1 OOF ci_lo > 0 gate",
    x = "2026 H2 Date",
    y = "Bankroll ($)",
    color = "Portfolio",
    linetype = "Portfolio",
    caption = "EXP-095 | P3_Combined_S2_Gated allocates live cash only to sleeves passing 5-fold H1 OOF ci_lo > 0"
  ) +
  theme_cyber() +
  theme(legend.position = "bottom")

p3_ly <- plotly::plot_ly(port_equity, x = ~game_date, y = ~bankroll, color = ~strategy,
                         colors = c("P1_KProp_Only" = "#38bdf8",
                                    "P2_Combined_Naive" = "#f43f5e",
                                    "P3_Combined_S2_Gated" = "#10b981"),
                         type = "scatter", mode = "lines", line = list(width = 2.5)) |>
  plotly::layout(
    title = list(text = "Locked 2026 H2 $10,000 Live S2 Portfolio Equity Curves", font = list(color = "#38bdf8")),
    xaxis = list(title = "2026 H2 Date", gridcolor = "#1e293b"),
    yaxis = list(title = "Bankroll ($)", gridcolor = "#1e293b"),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    legend = list(orientation = "h", y = -0.15)
  )
save_4assets(p3_gg, p3_ly, port_equity, "fig_95_s2_totals_equity")

summary_obj <- list(
  experiment = "EXP-095",
  mode = if (is_smoke) "smoke" else "full",
  n_boot = N_BOOT,
  elapsed_sec = round(proc.time()[["elapsed"]] - t0, 2),
  n_games_total = nrow(games26),
  n_checkpoints = nrow(chk_half),
  mismatches = list(KXMLBTOTAL_all = mm_tot$mm, KXMLBTOTAL_primary = mm_tot_prim$mm, KXMLBF5TOTAL_all = mm_f5$mm),
  blend_diagnostics = list(
    KXMLBTOTAL = list(coefs = res_j_tot$blend_coefs, pvals = res_j_tot$blend_pvals),
    KXMLBF5TOTAL = list(coefs = res_j_f5$blend_coefs, pvals = res_j_f5$blend_pvals)
  ),
  gate1_scoring = scoring_all,
  gate1_bias = bias_all,
  gate1_phase = phase_all,
  gate2_exec = exec_all,
  gate3_corr = corr_tbl,
  gate3_portfolio = port_summary
)
jsonlite::write_json(summary_obj, file.path(out_mod, "exp095_summary.json"),
                     auto_unbox = TRUE, pretty = TRUE, digits = 6)

cat(sprintf("\n=== EXP-095 Complete in %.1fs ===\n", proc.time()[["elapsed"]] - t0))
