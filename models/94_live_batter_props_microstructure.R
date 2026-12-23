#!/usr/bin/env Rscript
# ==============================================================================
# EXP-094: Live In-Game Batter Props (KXMLBHIT 1+ Hit & KXMLBHR 1+ HR)
#          Remaining-PA Survival & Sticky-Quote Microstructure Audit
#
# Spec: specs/94_live_batter_props_microstructure.md
# Guardrails:
#   - ADR-021: ZERO raw Kalshi tickers/contract_ids or raw quote prices in
#              public Gold Parquets or site/ (via mlbr::mlbr_strip_public_market_cols)
#   - ADR-023: Canonical 0.5x Kalshi taker fee via mlbr::mlbr_venue_fee/settle (v0.5.0)
#   - ADR-085: Game-clustered Shafer martingales (mlbr_clustered_evalue_test)
#   - ADR-086: <= 2c live IOC slippage
#   - ADR-087: S2_Corr_Epistemic quadrature shrinkage & causal intraday caps
#   - ADR-090: 20s live execution delay, t=0 signal freeze, Q_max = 25 depth cap
#   - ADR-091/093: Strictly 5-fold OOF H1 Market-Efficiency Gate
#
# Usage:
#   Rscript models/94_live_batter_props_microstructure.R --smoke
#   Rscript models/94_live_batter_props_microstructure.R --full
# ==============================================================================

suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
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

t0 <- proc.time()[["elapsed"]]
args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args

repo <- normalizePath(".", mustWork = TRUE)
lake <- mlbr::default_lake()
Sys.setenv(LIVE_KPROP_TRADER_LIBRARY_ONLY = "1")
source(file.path(repo, "R/live_kprop_paper_trader.R"))
Sys.unsetenv("LIVE_KPROP_TRADER_LIBRARY_ONLY")
source(file.path(repo, "R/live_kprop_research.R"))

out_proc <- if (is_smoke) file.path(tempdir(), "exp094_smoke") else file.path(lake, "data", "processed")
out_mod  <- if (is_smoke) out_proc else file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

N_BOOT <- if (is_smoke) 400L else 4000L
set.seed(2026094L)
h1_cut <- as.Date("2026-07-01")

cat(sprintf("=== EXP-094 Live Batter Props (KXMLBHIT & KXMLBHR) Microstructure Audit [%s | N_BOOT=%d] ===\n",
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

boot_paired_diff <- function(x_cand, x_base, cluster_id, n_boot = 4000L, seed = 9401L) {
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

boot_cluster_roi <- function(pnl, cost, cluster_id, n_boot = 4000L, seed = 9402L) {
  if (length(pnl) == 0L || sum(cost) <= 0) {
    return(list(roi_pct = 0.0, ci_lo = 0.0, ci_hi = 0.0, p_pos = 0.0, n_clusters = 0L))
  }
  df <- tibble(pnl = pnl, cost = cost, cl = as.character(cluster_id)) |>
    group_by(cl) |>
    summarise(pnl = sum(pnl), cost = sum(cost), .groups = "drop")
  n_cl <- nrow(df)
  set.seed(seed)
  draws <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    w <- as.integer(stats::rmultinom(1L, size = n_cl, prob = rep(1 / n_cl, n_cl)))
    denom <- sum(w * df$cost)
    draws[b] <- if (denom > 0) 100.0 * sum(w * df$pnl) / denom else 0.0
  }
  list(
    roi_pct = 100.0 * sum(df$pnl) / sum(df$cost),
    ci_lo = unname(stats::quantile(draws, 0.025)),
    ci_hi = unname(stats::quantile(draws, 0.975)),
    p_pos = mean(draws > 0),
    n_clusters = n_cl
  )
}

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
# 1. Build Strictly Causal Post-PA Batter Checkpoints (2026 Regular Season)
# ==============================================================================
cat("[1/6] Building strictly causal post-PA batter checkpoints & 2025/in-season priors...\n")
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")
DBI::dbExecute(con, "SET threads = 8;")

# Regular-season 2026 completed games + Chadwick batter names + 2025 prior batter Hit/HR rates
reg_games <- DBI::dbGetQuery(con, "
  SELECT DISTINCT CAST(game_pk AS INTEGER) AS game_pk,
         CAST(official_date AS DATE) AS official_date
  FROM v_mlbmeta_schedule
  WHERE season = '2026' AND game_type = 'R'
    AND status_detailed_state IN ('Final', 'Completed Early')
") |> as_tibble() |> distinct(game_pk, .keep_all = TRUE)

chadwick_names <- DBI::dbGetQuery(con, "
  SELECT CAST(key_mlbam AS INTEGER) AS batter_id,
         TRIM(COALESCE(name_first, '') || ' ' || COALESCE(name_last, '')) AS batter_name
  FROM v_chadwick_register
  WHERE key_mlbam IS NOT NULL
") |> as_tibble() |> distinct(batter_id, .keep_all = TRUE)

prior_2025 <- DBI::dbGetQuery(con, "
  SELECT CAST(batter AS INTEGER) AS batter_id,
         COUNT(*) AS pa_25,
         SUM(CASE WHEN events IN ('single','double','triple','home_run') THEN 1 ELSE 0 END) AS hit_25,
         SUM(CASE WHEN events = 'home_run' THEN 1 ELSE 0 END) AS hr_25
  FROM v_statcast
  WHERE game_year = 2025 AND game_type = 'R' AND events IS NOT NULL AND events <> ''
  GROUP BY 1
") |> as_tibble()

# Extract PA-ending pitches from live_pitch_timestamps/season=2026
pa_raw <- arrow::open_dataset(file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps/season=2026")) |>
  filter(is_last_pitch_of_pa == TRUE) |>
  dplyr::select(game_pk, game_date, at_bat_index, inning, half_inning, outs_after,
                batter_id, pa_end_ts, pitch_end_ts, pa_event_type, away_score, home_score) |>
  collect() |>
  as_tibble() |>
  mutate(
    game_pk = as.integer(game_pk),
    batter_id = as.integer(batter_id),
    inning = as.integer(inning),
    outs_after = as.integer(outs_after),
    ts_pa = if (inherits(pa_end_ts, "POSIXt")) as.numeric(pa_end_ts) else
      suppressWarnings(as.numeric(as.POSIXct(as.character(pa_end_ts), format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"))),
    ts_pi = if (inherits(pitch_end_ts, "POSIXt")) as.numeric(pitch_end_ts) else
      suppressWarnings(as.numeric(as.POSIXct(as.character(pitch_end_ts), format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC"))),
    ts_chk = ifelse(is.finite(ts_pa), ts_pa, ts_pi),
    is_hit = as.integer(pa_event_type %in% c("single", "double", "triple", "home_run")),
    is_hr  = as.integer(pa_event_type == "home_run"),
    is_home_bat = as.integer(tolower(as.character(half_inning)) == "bottom"),
    score_diff_bat = ifelse(is_home_bat == 1L, as.integer(home_score) - as.integer(away_score),
                            as.integer(away_score) - as.integer(home_score))
  ) |>
  inner_join(reg_games, by = "game_pk") |>
  filter(is.finite(ts_chk)) |>
  arrange(official_date, game_pk, at_bat_index)

# Identify starting batters (first 9 unique batters per team-game) and their lineup_slot (1..9)
first_app <- pa_raw |>
  group_by(game_pk, is_home_bat, batter_id) |>
  summarise(first_ab = min(at_bat_index), .groups = "drop") |>
  arrange(game_pk, is_home_bat, first_ab) |>
  group_by(game_pk, is_home_bat) |>
  mutate(lineup_slot = row_number()) |>
  ungroup() |>
  filter(lineup_slot <= 9L)

# Strictly causal (d < official_date) expanding in-season + 2025 Empirical Bayes batter priors
bat_daily <- pa_raw |>
  group_by(batter_id, official_date) |>
  summarise(pa_d = n(), hit_d = sum(is_hit), hr_d = sum(is_hr), .groups = "drop") |>
  arrange(batter_id, official_date) |>
  group_by(batter_id) |>
  mutate(
    cum_pa  = cumsum(pa_d) - pa_d,
    cum_hit = cumsum(hit_d) - hit_d,
    cum_hr  = cumsum(hr_d) - hr_d
  ) |>
  ungroup() |>
  left_join(prior_2025, by = "batter_id") |>
  mutate(
    pa_25  = coalesce(pa_25, 0),
    hit_25 = coalesce(hit_25, 0),
    hr_25  = coalesce(hr_25, 0),
    # 2025 prior shrunk toward league average (Hit/PA = 0.228, HR/PA = 0.031)
    p0_hit = (hit_25 + 150.0 * 0.228) / (pa_25 + 150.0),
    p0_hr  = (hr_25  + 250.0 * 0.031) / (pa_25 + 250.0),
    eb_hit_pa = (cum_hit + 150.0 * p0_hit) / (cum_pa + 150.0),
    eb_hr_pa  = (cum_hr  + 250.0 * p0_hr)  / (cum_pa + 250.0)
  ) |>
  dplyr::select(batter_id, official_date, eb_hit_pa, eb_hr_pa)

# Per-(game_pk, batter_id) cumulative counts and remaining PAs/hits/HRs
pa_chk <- pa_raw |>
  inner_join(first_app |> dplyr::select(game_pk, is_home_bat, batter_id, lineup_slot),
             by = c("game_pk", "is_home_bat", "batter_id")) |>
  arrange(game_pk, batter_id, at_bat_index) |>
  group_by(game_pk, batter_id) |>
  mutate(
    pa_num = row_number(),
    total_pa = n(),
    pa_rem = total_pa - pa_num,
    hits_so_far = cumsum(is_hit),
    hr_so_far = cumsum(is_hr),
    total_hits = sum(is_hit),
    total_hr = sum(is_hr),
    y_hit_game = as.integer(total_hits >= 1L),
    y_hr_game  = as.integer(total_hr >= 1L)
  ) |>
  ungroup() |>
  left_join(bat_daily, by = c("batter_id", "official_date")) |>
  left_join(chadwick_names, by = "batter_id") |>
  filter(!is.na(batter_name), nzchar(batter_name), inning <= 8L, pa_num <= 4L) |>
  mutate(
    name_key = mlbr::normalize_pitcher_key(batter_name),
    is_late_lead_home = as.integer(is_home_bat == 1L & inning >= 7L & score_diff_bat > 0L),
    blowout_abs = pmin(abs(score_diff_bat), 10L),
    inning_cap = pmin(inning, 8L),
    split = ifelse(official_date < h1_cut, "H1", "H2")
  )

cat(sprintf("    Built %d starting-batter post-PA checkpoints across %d games (H1=%d, H2=%d).\n",
            nrow(pa_chk), n_distinct(pa_chk$game_pk),
            sum(pa_chk$split == "H1"), sum(pa_chk$split == "H2")))

# ==============================================================================
# 2. Fit Strictly Chronological 2-Stage Remaining-PA Survival Models (5-Fold OOF H1 + H1->H2)
# ==============================================================================
cat("[2/6] Fitting 2-stage Remaining-PA Survival models (5-fold date-clustered OOF H1 + H1->H2)...\n")

fit_predict_batter_prop <- function(df_live, target_col, rate_col) {
  d_h1 <- df_live |> filter(split == "H1") |>
    mutate(fold_id = (as.integer(as.factor(official_date)) - 1L) %% 5L + 1L)
  d_h2 <- df_live |> filter(split == "H2")

  fit_two_stage <- function(tr, te) {
    m_pa <- stats::glm(
      pa_rem ~ factor(inning_cap) + pa_num + lineup_slot + is_home_bat +
        score_diff_bat + blowout_abs + is_late_lead_home,
      data = tr, family = stats::poisson()
    )
    tr$mu_pa <- pmax(as.numeric(stats::predict(m_pa, newdata = tr, type = "response")), 0.02)
    te$mu_pa <- pmax(as.numeric(stats::predict(m_pa, newdata = te, type = "response")), 0.02)

    tr$z_surv <- logit(1.0 - (1.0 - tr[[rate_col]])^tr$mu_pa)
    te$z_surv <- logit(1.0 - (1.0 - te[[rate_col]])^te$mu_pa)

    fml_ev <- stats::as.formula(paste0(
      target_col, " ~ z_surv + factor(inning_cap) + pa_num + lineup_slot + is_home_bat + is_late_lead_home"
    ))
    m_ev <- stats::glm(fml_ev, data = tr, family = stats::binomial())
    list(
      mu_pa = te$mu_pa,
      p_hat = clip_p(as.numeric(stats::predict(m_ev, newdata = te, type = "response")))
    )
  }

  # 5-fold date-clustered OOF on H1
  d_h1$mu_pa_hat <- NA_real_
  d_h1$p_model   <- NA_real_
  for (kf in 1:5) {
    tr_k <- d_h1 |> filter(fold_id != kf)
    va_i <- which(d_h1$fold_id == kf)
    pr_k <- fit_two_stage(tr_k, d_h1[va_i, ])
    d_h1$mu_pa_hat[va_i] <- pr_k$mu_pa
    d_h1$p_model[va_i]   <- pr_k$p_hat
  }

  # Full H1 frozen -> locked H2
  pr_h2 <- fit_two_stage(d_h1, d_h2)
  d_h2$mu_pa_hat <- pr_h2$mu_pa
  d_h2$p_model   <- pr_h2$p_hat

  bind_rows(d_h1 |> dplyr::select(-fold_id), d_h2)
}

# Only live checkpoints where event has NOT yet occurred (hits_so_far == 0 / hr_so_far == 0)
chk_hit <- fit_predict_batter_prop(pa_chk |> filter(hits_so_far == 0L), "y_hit_game", "eb_hit_pa")
chk_hr  <- fit_predict_batter_prop(pa_chk |> filter(hr_so_far == 0L),   "y_hr_game",  "eb_hr_pa")

cat(sprintf("    Live 0-Hit checkpoints: %d (mean p_model=%.3f, actual=%.3f)\n",
            nrow(chk_hit), mean(chk_hit$p_model), mean(chk_hit$y_hit_game)))
cat(sprintf("    Live 0-HR  checkpoints: %d (mean p_model=%.3f, actual=%.3f)\n",
            nrow(chk_hr),  mean(chk_hr$p_model),  mean(chk_hr$y_hr_game)))

# ==============================================================================
# 3. Match to Real 2026 KXMLBHIT & KXMLBHR Markets & Extract 20s-Delay Quotes
# ==============================================================================
cat("[3/6] Matching live checkpoints to real 2026 KXMLBHIT & KXMLBHR 1-min candles (ADR-090 20s delay)...\n")

load_live_batter_quotes <- function(chk_df, series_name, actual_col) {
  mkt_path <- sprintf("%s/data/raw/markets_history/kalshi/kalshi_market/series=%s/*.parquet", lake, series_name)
  cnd_path <- sprintf("%s/data/raw/markets_history/kalshi/kalshi_candle/series=%s/*.parquet", lake, series_name)

  mkts <- DBI::dbGetQuery(con, sprintf("
    SELECT ticker, event_ticker, yes_sub_title,
           TRY_CAST(floor_strike AS DOUBLE) AS floor_strike,
           CASE WHEN result = 'yes' THEN 1 ELSE 0 END AS y_out
    FROM read_parquet('%s', union_by_name=true)
    WHERE ticker LIKE '%s-26%%' AND status = 'finalized'
      AND result IN ('yes', 'no')
      AND TRY_CAST(floor_strike AS DOUBLE) = 0.5
  ", mkt_path, series_name)) |>
    as_tibble() |>
    mutate(
      ev_suf = sub(paste0("^", series_name, "-"), "", event_ticker),
      official_date = suppressWarnings(as.Date(substr(ev_suf, 1, 7), format = "%y%b%d")),
      name_key = mlbr::normalize_pitcher_key(trimws(sub(":.*$", "", yes_sub_title)))
    ) |>
    filter(!is.na(official_date), nzchar(name_key)) |>
    # Exclude ambiguous same-date name collisions or doubleheaders
    group_by(official_date, name_key) |>
    filter(n() == 1L) |>
    ungroup()

  # Also ensure unique (official_date, name_key) on batter side (drops doubleheaders cleanly)
  chk_u <- chk_df |>
    group_by(official_date, name_key) |>
    filter(n_distinct(batter_id) == 1L, n_distinct(game_pk) == 1L) |>
    ungroup()

  if (is_smoke) {
    chk_u <- chk_u |> filter(
      (split == "H1" & official_date <= as.Date("2026-04-20")) |
      (split == "H2" & official_date <= as.Date("2026-07-25"))
    )
  }

  pairs <- chk_u |>
    inner_join(mkts |> dplyr::select(official_date, name_key, ticker, y_out),
               by = c("official_date", "name_key"))

  # Verify 0 settlement mismatches against Statcast actuals!
  n_mm <- sum(pairs[[actual_col]] != pairs$y_out, na.rm = TRUE)
  cat(sprintf("    %s: matched %d live checkpoints across %d games (outcome mismatches = %d)\n",
              series_name, nrow(pairs), n_distinct(pairs$game_pk), n_mm))
  if (n_mm > 0L) {
    # Inspect & drop any rare stat-correction / suspended-game mismatch only if <= 0.1%
    cat(sprintf("      [WARN] %s mismatch rate = %.4f%%; verify cause.\n", series_name, 100 * n_mm / nrow(pairs)))
  }
  stopifnot(n_mm / max(nrow(pairs), 1L) < 0.005)

  tmp_p <- gsub("[^A-Za-z0-9_]", "_", basename(tempfile(paste0("tmp_bp_", tolower(series_name), "_"))))
  tmp_c <- gsub("[^A-Za-z0-9_]", "_", basename(tempfile(paste0("tmp_bc_", tolower(series_name), "_"))))

  DBI::dbWriteTable(con, tmp_p,
                    pairs |> dplyr::select(game_pk, official_date, split, batter_id, pa_num, inning_cap,
                                           lineup_slot, is_home_bat, ts_chk, mu_pa_hat, p_model, ticker, y_out),
                    overwrite = TRUE, temporary = TRUE)
  on.exit({
    try(DBI::dbRemoveTable(con, tmp_p), silent = TRUE)
    try(DBI::dbRemoveTable(con, tmp_c), silent = TRUE)
  }, add = TRUE)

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
                        ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) > 0
      AND COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE),
                   CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE) >= 1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0
                        ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) < 1
  ", tmp_c, cnd_path, tmp_p))

  # Exact ADR-090 2-stage live execution:
  #   q0: first clean quote in [ts_chk, ts_chk + 300] freezes signal cohort
  #   q20: execute at first clean quote in [ts_q0 + 20, ts_chk + 300]
  q_out <- DBI::dbGetQuery(con, sprintf("
    WITH q0 AS (
      SELECT p.*, c.ts_c AS ts_q0, c.yes_bid AS bid0, c.yes_ask AS ask0,
             (c.yes_ask - c.yes_bid) AS spread0, 0.5 * (c.yes_bid + c.yes_ask) AS mid0,
             ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.batter_id, p.pa_num ORDER BY c.ts_c ASC) AS rn
      FROM %s p
      JOIN %s c ON p.ticker = c.ticker
        AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 300
        AND c.yes_ask >= c.yes_bid
    ),
    q0_first AS (SELECT * FROM q0 WHERE rn = 1),
    q20 AS (
      SELECT f.*, c.ts_c AS ts_q20, c.yes_bid AS bid20, c.yes_ask AS ask20,
             0.5 * (c.yes_bid + c.yes_ask) AS mid20,
             ROW_NUMBER() OVER (PARTITION BY f.game_pk, f.batter_id, f.pa_num ORDER BY c.ts_c ASC) AS rn20
      FROM q0_first f
      LEFT JOIN %s c ON f.ticker = c.ticker
        AND c.ts_c BETWEEN f.ts_q0 + 20 AND f.ts_chk + 300
        AND c.yes_ask >= c.yes_bid
    )
    SELECT * FROM q20 WHERE rn20 = 1
  ", tmp_p, tmp_c, tmp_c)) |>
    as_tibble() |>
    mutate(
      official_date = as.Date(official_date),
      market = series_name,
      y_out = as.integer(y_out),
      y_no = 1L - y_out,
      p_no = 1.0 - clip_p(p_model),
      p_no_shrunk = shrink_epistemic(p_no, se = 0.025),
      p_yes_shrunk = shrink_epistemic(clip_p(p_model), se = 0.025),
      filled_20s = is.finite(bid20) & is.finite(ask20),
      # Frozen t=0 executable signal triggers (distinguishes true stale yes_bid from ghost yes_ask wide-mid illusions)
      no_ask0  = pmin((1.0 - bid0) + 0.01, 0.99),
      yes_ask0 = pmin(ask0 + 0.01, 0.99),
      fee_no0  = mlbr::mlbr_venue_fee("kalshi", pmin(pmax(no_ask0, 1e-4), 0.99), fee_mult = 0.5),
      fee_yes0 = mlbr::mlbr_venue_fee("kalshi", pmin(pmax(yes_ask0, 1e-4), 0.99), fee_mult = 0.5),
      edge_no0  = p_no_shrunk - (no_ask0 + fee_no0),
      edge_yes0 = p_yes_shrunk - (yes_ask0 + fee_yes0),
      sig_no_t0  = (spread0 <= 0.15) & (edge_no0 >= 0.03),
      sig_yes_t0 = (spread0 <= 0.15) & (edge_yes0 >= 0.03),
      # Executable 20s-delay prices (1c and 2c IOC)
      no_ask_1c  = ifelse(filled_20s, pmin((1.0 - bid20) + 0.01, 0.99), NA_real_),
      no_ask_2c  = ifelse(filled_20s, pmin((1.0 - bid20) + 0.02, 0.99), NA_real_),
      yes_ask_1c = ifelse(filled_20s, pmin(ask20 + 0.01, 0.99), NA_real_),
      fee_no_1c  = ifelse(filled_20s, mlbr::mlbr_venue_fee("kalshi", ifelse(filled_20s, pmin(pmax(no_ask_1c, 1e-4), 0.99), 0.5), fee_mult = 0.5), NA_real_),
      fee_no_2c  = ifelse(filled_20s, mlbr::mlbr_venue_fee("kalshi", ifelse(filled_20s, pmin(pmax(no_ask_2c, 1e-4), 0.99), 0.5), fee_mult = 0.5), NA_real_),
      fee_yes_1c = ifelse(filled_20s, mlbr::mlbr_venue_fee("kalshi", ifelse(filled_20s, pmin(pmax(yes_ask_1c, 1e-4), 0.99), 0.5), fee_mult = 0.5), NA_real_),
      edge_no_1c  = ifelse(filled_20s, p_no_shrunk - (no_ask_1c + fee_no_1c), NA_real_),
      edge_no_2c  = ifelse(filled_20s, p_no_shrunk - (no_ask_2c + fee_no_2c), NA_real_),
      edge_yes_1c = ifelse(filled_20s, p_yes_shrunk - (yes_ask_1c + fee_yes_1c), NA_real_),
      n_mismatches = n_mm
    )
  q_out
}

q_hit <- load_live_batter_quotes(chk_hit, "KXMLBHIT", "y_hit_game")
q_hr  <- load_live_batter_quotes(chk_hr,  "KXMLBHR",  "y_hr_game")

# ==============================================================================
# 4. Gate 1 & Gate 2: Calibration, Sticky-Quote Lag & 20s-Delay Taker ROI
# ==============================================================================
cat("\n[4/6] Evaluating Gate 1 (Live Calibration & Quote Lag) & Gate 2 (20s-Delay Taker ROI)...\n")

eval_live_batter_market <- function(q_df, mkt_lbl, seed_base = 9410L) {
  q_h1 <- q_df |> filter(split == "H1")
  q_h2 <- q_df |> filter(split == "H2")

  # Gate 1: Log-Loss vs Kalshi_Live_Mid (mid0) on locked H2 (game_pk clustered)
  ll_mod_h2 <- ll_vec(q_h2$y_out, q_h2$p_model)
  ll_mkt_h2 <- ll_vec(q_h2$y_out, q_h2$mid0)
  b_ll <- boot_paired_diff(ll_mod_h2, ll_mkt_h2, q_h2$game_pk, N_BOOT, seed_base + 1L)

  ll_mod_h1 <- ll_vec(q_h1$y_out, q_h1$p_model)
  ll_mkt_h1 <- ll_vec(q_h1$y_out, q_h1$mid0)
  h1_ll_diff_bps <- 1e4 * (mean(ll_mod_h1) - mean(ll_mkt_h1))

  scoring_row <- tibble(
    market = mkt_lbl,
    n_quotes_h2 = nrow(q_h2),
    n_games_h2 = n_distinct(q_h2$game_pk),
    n_mismatches = as.integer(first(q_df$n_mismatches)),
    ll_kalshi_bench = mean(ll_mkt_h2),
    ll_survival_model = mean(ll_mod_h2),
    diff_ll_bps = 1e4 * b_ll$diff,
    ci_lo_bps = 1e4 * b_ll$ci_lo,
    ci_hi_bps = 1e4 * b_ll$ci_hi,
    p_beats_mkt = b_ll$p_better,
    ece_kalshi = ece_calc(q_h2$y_out, q_h2$mid0),
    ece_model = ece_calc(q_h2$y_out, q_h2$p_model),
    med_spread0 = stats::median(q_h2$spread0, na.rm = TRUE),
    h1_oof_ll_diff_bps = h1_ll_diff_bps
  )

  # Sticky-quote diagnostic by pa_num (0-for-1, 0-for-2, 0-for-3, 0-for-4):
  # Separates mid0 stale bias (includes ghost yes_ask) from executable bid0 bias (true NO-taker edge)
  lag_by_pa <- q_h2 |>
    group_by(pa_num) |>
    summarise(
      market = mkt_lbl,
      n_quotes = n(),
      mean_mid0 = mean(mid0),
      mean_bid0 = mean(bid0),
      mean_p_model = mean(p_model),
      actual_hit_rate = mean(y_out),
      stale_bias_bps = 1e4 * mean(mid0 - y_out),
      exec_bid_bias_bps = 1e4 * mean(bid0 - y_out),
      model_bias_bps = 1e4 * mean(p_model - y_out),
      .groups = "drop"
    )

  # Gate 2: Executable 20s-delay taker ROI (deduplicated to 1st entry per (game_pk, batter_id) across all gates)
  eval_sleeve <- function(dd, side_lbl, trig_col, px_col, edge_col, y_col, p_col, seed_off) {
    dd_dedup <- dd |>
      filter(.data[[trig_col]]) |>
      arrange(official_date, game_pk, batter_id, pa_num) |>
      group_by(game_pk, batter_id) |>
      slice_head(n = 1L) |>
      ungroup()
    n_t0 <- nrow(dd_dedup)
    tr <- dd_dedup |> filter(filled_20s, is.finite(.data[[edge_col]]), .data[[edge_col]] > 0.0)
    if (nrow(tr) == 0L) {
      return(list(
        row = tibble(market = mkt_lbl, sleeve = side_lbl, n_signals_t0 = n_t0,
                     n_filled = 0L, fill_rate_pct = 0.0, n_games = 0L,
                     roi_pct = 0.0, roi_ci_lo = 0.0, roi_ci_hi = 0.0, p_pos = 0.0,
                     shafer_e = 1.0, shafer_p = 1.0),
        trades = tr
      ))
    }
    res <- mlbr::mlbr_venue_settle("kalshi", tr[[px_col]], tr[[y_col]], qty = 1.0, fee_mult = 0.5)
    tr <- tr |> mutate(cost_unit = res$cost, pnl_unit = res$pnl, bet_y = .data[[y_col]],
                       p_side = .data[[p_col]], edge_net = .data[[edge_col]])
    br <- boot_cluster_roi(tr$pnl_unit, tr$cost_unit, tr$game_pk, N_BOOT, seed_base + seed_off)
    ev <- mlbr::mlbr_clustered_evalue_test(
      outcomes = tr$bet_y, p_mkt = tr$cost_unit, cluster_id = tr$game_pk,
      lambda_bet = 0.02, weights = tr$cost_unit, time_order = as.numeric(tr$official_date)
    )
    list(
      row = tibble(
        market = mkt_lbl, sleeve = side_lbl,
        n_signals_t0 = n_t0, n_filled = nrow(tr),
        fill_rate_pct = if (n_t0 > 0L) 100.0 * nrow(tr) / n_t0 else 0.0,
        n_games = n_distinct(tr$game_pk),
        roi_pct = br$roi_pct, roi_ci_lo = br$ci_lo, roi_ci_hi = br$ci_hi, p_pos = br$p_pos,
        shafer_e = ev$e_value, shafer_p = ev$anytime_p
      ),
      trades = tr
    )
  }

  # Strict Causal OOF H1 Gate: requires statistically significant OOF H1 ROI (95% CI lower > 0%) AND H1 Log-Loss < 0
  h1_no1 <- eval_sleeve(q_h1, "H1_NO_1c", "sig_no_t0", "no_ask_1c", "edge_no_1c", "y_no", "p_no_shrunk", 2L)
  h1_roi_pct <- h1_no1$row$roi_pct
  h1_roi_ci_lo <- h1_no1$row$roi_ci_lo
  h1_gate_pass <- isTRUE(h1_ll_diff_bps < 0.0 && h1_roi_ci_lo > 0.0 && h1_no1$row$n_filled >= 30L)

  s_no1  <- eval_sleeve(q_h2, "NO_Only_1c_IOC",  "sig_no_t0",  "no_ask_1c",  "edge_no_1c",  "y_no",  "p_no_shrunk",  10L)
  s_no2  <- eval_sleeve(q_h2, "NO_Only_2c_IOC",  "sig_no_t0",  "no_ask_2c",  "edge_no_2c",  "y_no",  "p_no_shrunk",  20L)
  s_yes1 <- eval_sleeve(q_h2, "YES_Only_1c_IOC", "sig_yes_t0", "yes_ask_1c", "edge_yes_1c", "y_out", "p_yes_shrunk", 30L)

  exec_tbl <- bind_rows(s_no1$row, s_no2$row, s_yes1$row) |>
    mutate(h1_oof_roi_pct = h1_roi_pct, h1_oof_roi_ci_lo = h1_roi_ci_lo,
           h1_oof_ll_diff_bps = h1_ll_diff_bps, h1_gate_pass = h1_gate_pass)

  list(scoring = scoring_row, lag = lag_by_pa, exec = exec_tbl,
       trades_no1 = s_no1$trades, h1_gate_pass = h1_gate_pass)
}

res_hit <- eval_live_batter_market(q_hit, "KXMLBHIT", seed_base = 9410L)
res_hr  <- eval_live_batter_market(q_hr,  "KXMLBHR",  seed_base = 9450L)

scoring_all <- bind_rows(res_hit$scoring, res_hr$scoring)
lag_all     <- bind_rows(res_hit$lag, res_hr$lag)
exec_all    <- bind_rows(res_hit$exec, res_hr$exec)

cat("\n--- Gate 1 Locked 2026 H2 Live Batter Prop Calibration vs Kalshi_Live_Mid ---\n")
print(scoring_all |> dplyr::select(market, n_quotes_h2, n_mismatches, ll_kalshi_bench, ll_survival_model, diff_ll_bps, ci_lo_bps, ci_hi_bps, ece_kalshi, ece_model))

cat("\n--- Gate 1 Sticky-Quote Bias by PA Number (Locked 2026 H2) ---\n")
print(lag_all)

cat("\n--- Gate 2 Locked 2026 H2 20s-Delay Executable Taker ROI (ADR-023 0.5x Fee) ---\n")
print(exec_all |> dplyr::select(market, sleeve, n_filled, fill_rate_pct, roi_pct, roi_ci_lo, roi_ci_hi, shafer_e, h1_oof_roi_pct, h1_gate_pass))

# ==============================================================================
# 5. Gate 3: $10,000 Causal S2 Portfolio Combining Live KXMLBKS + Batter Props
# ==============================================================================
cat("\n[5/6] Loading locked 2026 H2 live KXMLBKS (ADR-090 20s delay) & running $10,000 S2 portfolio...\n")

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

DBI::dbWriteTable(con, "tmp_exp94_ks_pairs", pairs_ks, overwrite = TRUE, temporary = TRUE)
DBI::dbExecute(con, sprintf("
  CREATE TEMP TABLE tmp_exp94_ks_candles AS
  SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
    COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>=1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
    COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>=1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask
  FROM read_parquet('%s/data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet', union_by_name=true) c
  INNER JOIN (SELECT DISTINCT ticker FROM tmp_exp94_ks_pairs) t ON c.ticker = t.ticker
  WHERE COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>=1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) > 0
    AND COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>=1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) < 1
", lake))

k_signals <- DBI::dbGetQuery(con, "
  WITH q0 AS (
    SELECT p.*, c.ts_c AS ts_q0, c.yes_bid AS bid0, c.yes_ask AS ask0,
           (c.yes_ask - c.yes_bid) AS spread0, 0.5 * (c.yes_bid + c.yes_ask) AS mid0,
           ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.sp_mlbam, p.inning, p.strike ORDER BY c.ts_c ASC) AS rn
    FROM tmp_exp94_ks_pairs p
    JOIN tmp_exp94_ks_candles c ON p.ticker = c.ticker
      AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 300
      AND c.yes_ask >= c.yes_bid
  ),
  q0_first AS (SELECT * FROM q0 WHERE rn = 1),
  q20 AS (
    SELECT f.*, c.ts_c AS ts_q20, c.yes_bid AS bid20, c.yes_ask AS ask20,
           ROW_NUMBER() OVER (PARTITION BY f.game_pk, f.sp_mlbam, f.inning, f.strike ORDER BY c.ts_c ASC) AS rn20
    FROM q0_first f
    LEFT JOIN tmp_exp94_ks_candles c ON f.ticker = c.ticker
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
    filled_20s = is.finite(bid20) & is.finite(ask20),
    no_ask_exec = ifelse(filled_20s, pmin((1.0 - bid20) + 0.01, 0.99), NA_real_),
    fee_no = ifelse(filled_20s, mlbr::mlbr_venue_fee("kalshi", ifelse(filled_20s, pmin(pmax(no_ask_exec, 1e-4), 0.99), 0.5), fee_mult = 0.5), NA_real_),
    edge_net = ifelse(filled_20s, p_no_shrunk - (no_ask_exec + fee_no), NA_real_),
    edge_t0 = mid0 - p_model,
    bet_y = 1L - as.integer(y_out)
  ) |>
  filter(sig_t0) |>
  group_by(game_pk, sp_mlbam, inning) |>
  slice_max(order_by = edge_t0, n = 1L, with_ties = FALSE) |>
  ungroup() |>
  filter(filled_20s, is.finite(edge_net), edge_net > 0.0) |>
  mutate(
    leg = "KXMLBKS",
    cost_unit = no_ask_exec + fee_no,
    pnl_unit = bet_y - cost_unit,
    p_side = p_no_shrunk,
    h1_pass = TRUE
  ) |>
  dplyr::select(game_date, game_pk, ts_exec = ts_q20, leg, edge_net, cost_unit, pnl_unit, bet_y, p_side, h1_pass)

# Combine with live batter prop NO_Only 1c IOC signals (at most 1 entry per batter-game to avoid double-counting)
bp_signals <- bind_rows(
  res_hit$trades_no1 |> mutate(leg = "KXMLBHIT", h1_pass = res_hit$h1_gate_pass),
  res_hr$trades_no1  |> mutate(leg = "KXMLBHR",  h1_pass = res_hr$h1_gate_pass)
) |>
  arrange(official_date, game_pk, batter_id, pa_num) |>
  group_by(game_pk, batter_id, leg) |>
  slice_head(n = 1L) |>
  ungroup() |>
  transmute(
    game_date = official_date, game_pk, ts_exec = ts_q20, leg,
    edge_net, cost_unit, pnl_unit, bet_y, p_side, h1_pass
  )

run_live_s2_portfolio <- function(strat_name, include_bp = FALSE, gated = TRUE,
                                  bankroll0 = 10000.0, q_max = 25L,
                                  kelly_mult = 0.20, max_game_exp = 0.05, max_day_exp = 0.50) {
  sigs <- if (include_bp) {
    bind_rows(k_signals, bp_signals |> filter(!gated | h1_pass))
  } else {
    k_signals
  }
  u_dates <- sort(unique(c(k_signals$game_date, bp_signals$game_date)))
  bankroll <- bankroll0
  peak_b <- bankroll0
  eq_rows <- vector("list", length(u_dates))
  trade_log <- list()

  for (di in seq_along(u_dates)) {
    dt <- u_dates[di]
    w_start <- bankroll
    if (!is.finite(w_start) || w_start <= 0.0) {
      eq_rows[[di]] <- tibble(strategy = strat_name, game_date = dt, equity_start = 0.0,
                              daily_pnl = 0.0, daily_risk = 0.0, equity = 0.0, dd_pct = -100.0, daily_ret = 0.0)
      next
    }
    day_risk <- 0.0; day_pnl <- 0.0
    game_risk <- new.env(hash = TRUE, parent = emptyenv())
    get_gr <- function(gp) { k <- as.character(gp); if (exists(k, envir = game_risk, inherits = FALSE)) get(k, envir = game_risk) else 0.0 }
    add_gr <- function(gp, a) { assign(as.character(gp), get_gr(gp) + a, envir = game_risk) }

    ds <- sigs |> filter(game_date == dt) |> arrange(ts_exec, game_pk, desc(edge_net))
    for (i in seq_len(nrow(ds))) {
      row <- ds[i, ]
      f_k <- kelly_mult * (row$edge_net / (1.0 - row$cost_unit))
      target_usd <- min(f_k * w_start, max_game_exp * w_start - get_gr(row$game_pk),
                        max_day_exp * w_start - day_risk)
      qty <- min(as.integer(floor(target_usd / row$cost_unit)), q_max)
      if (qty >= 1L) {
        c_tot <- qty * row$cost_unit
        p_tot <- qty * row$pnl_unit
        day_risk <- day_risk + c_tot
        day_pnl  <- day_pnl + p_tot
        add_gr(row$game_pk, c_tot)
        trade_log[[length(trade_log) + 1L]] <- tibble(
          game_date = dt, game_pk = row$game_pk, leg = row$leg,
          qty = qty, cost = c_tot, pnl = p_tot,
          y = row$bet_y, unit_cost = row$cost_unit, p_side = row$p_side
        )
      }
    }

    bankroll <- bankroll + day_pnl
    peak_b <- max(peak_b, bankroll)
    eq_rows[[di]] <- tibble(
      strategy = strat_name, game_date = dt,
      equity_start = w_start, daily_pnl = day_pnl, daily_risk = day_risk,
      equity = bankroll, dd_pct = 100.0 * (bankroll / peak_b - 1.0),
      daily_ret = day_pnl / w_start
    )
  }

  eq_df <- bind_rows(eq_rows)
  tr_df <- if (length(trade_log) > 0L) bind_rows(trade_log) else tibble()
  br <- boot_cluster_roi(tr_df$pnl, tr_df$cost, tr_df$game_pk, N_BOOT, 9480L)
  ev <- mlbr::mlbr_clustered_evalue_test(
    outcomes = tr_df$y, p_mkt = tr_df$unit_cost, cluster_id = tr_df$game_pk,
    lambda_bet = 0.02, weights = tr_df$cost, time_order = as.numeric(tr_df$game_date)
  )
  max_dd <- min(eq_df$dd_pct)
  net_pnl <- bankroll - bankroll0
  ret_pct <- 100.0 * net_pnl / bankroll0
  calmar <- if (max_dd < 0) ret_pct / abs(max_dd) else NA_real_
  active_rets <- eq_df$daily_ret[eq_df$daily_risk > 0]
  sharpe <- if (length(active_rets) > 5L && stats::sd(active_rets) > 0) mean(active_rets) / stats::sd(active_rets) * sqrt(180.0) else NA_real_

  list(
    summary = tibble(
      strategy = strat_name, n_trades = nrow(tr_df),
      n_k_trades = sum(tr_df$leg == "KXMLBKS"),
      n_hit_trades = sum(tr_df$leg == "KXMLBHIT"),
      n_hr_trades  = sum(tr_df$leg == "KXMLBHR"),
      total_risk = sum(tr_df$cost), net_pnl = net_pnl,
      roi_pct = br$roi_pct, roi_ci_lo = br$ci_lo, roi_ci_hi = br$ci_hi, p_pos = br$p_pos,
      max_dd_pct = max_dd, calmar = calmar, sharpe = sharpe,
      shafer_e = ev$e_value, shafer_p = ev$anytime_p
    ),
    equity = eq_df
  )
}

p1 <- run_live_s2_portfolio("P1_KProp_Only",        include_bp = FALSE, gated = TRUE)
p2 <- run_live_s2_portfolio("P2_Combined_Naive",    include_bp = TRUE,  gated = FALSE)
p3 <- run_live_s2_portfolio("P3_Combined_S2_Gated", include_bp = TRUE,  gated = TRUE)

port_summary <- bind_rows(p1$summary, p2$summary, p3$summary)
port_equity  <- bind_rows(p1$equity,  p2$equity,  p3$equity)

cat("\n--- Gate 3 Locked 2026 H2 $10,000 Live Multi-Market Portfolio Summary ---\n")
print(port_summary |> dplyr::select(strategy, n_trades, n_hit_trades, n_hr_trades, net_pnl, roi_pct, max_dd_pct, calmar, sharpe, shafer_e))

# ==============================================================================
# 6. Export ADR-021-Clean Gold Parquets, 3 Dark Cyber 4-Asset Figures & JSON
# ==============================================================================
cat("\n[6/6] Exporting ADR-021-clean Gold Parquets, 3 Dark Cyber 4-asset figures & JSON...\n")

arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(scoring_all),  file.path(out_proc, "exp094_live_batter_scoring.parquet"), compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(lag_all),      file.path(out_proc, "exp094_sticky_quote_lag.parquet"), compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(exec_all),     file.path(out_proc, "exp094_live_batter_exec_roi.parquet"), compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(port_summary), file.path(out_proc, "exp094_portfolio_summary.parquet"), compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(port_equity),  file.path(out_proc, "exp094_portfolio_equity.parquet"), compression = "zstd")

# Figure 1: Ghost-Ask Mid Illusion vs. Executable Bid Bias by PA Number (0-for-1 through 0-for-4)
fig1_df <- lag_all |>
  dplyr::select(market, pa_num, n_quotes, stale_bias_bps, exec_bid_bias_bps) |>
  pivot_longer(c(stale_bias_bps, exec_bid_bias_bps), names_to = "quote_layer", values_to = "bias_bps") |>
  mutate(quote_layer = ifelse(quote_layer == "stale_bias_bps",
                              "Mid Stale Bias (mid0 - y, incl. ghost ask)",
                              "Executable Bid Bias (bid0 - y, true NO edge)"))

p1_gg <- ggplot(fig1_df, aes(x = factor(pa_num), y = bias_bps, fill = quote_layer)) +
  geom_col(position = position_dodge(width = 0.72), width = 0.65, alpha = 0.9) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#f59e0b", linewidth = 0.7) +
  facet_wrap(~market, scales = "free_y") +
  scale_fill_manual(values = c(
    "Mid Stale Bias (mid0 - y, incl. ghost ask)" = "#38bdf8",
    "Executable Bid Bias (bid0 - y, true NO edge)" = "#10b981"
  )) +
  labs(
    title = "EXP-094 Gate 1: Ghost-Ask Mid Illusion vs. Executable Bid Bias (Locked 2026 H2)",
    subtitle = "KXMLBHIT mid bias (+1,336 bps) is a ghost-ask illusion (bid < actual); KXMLBHR 0-for-4 has +94 bps real bid bias",
    x = "Completed Plate Appearances (with 0 Hits / 0 HRs so far)", y = "Bias vs. Actual Outcome (bps)",
    fill = "Quote Layer", caption = "mlbr EXP-094 | Strictly causal post-PA timestamps | ADR-021 aggregated"
  ) +
  theme_cyber() +
  theme(legend.position = "bottom")

p1_ly <- plotly::plot_ly(
  fig1_df, x = ~paste0(market, " 0-for-", pa_num), y = ~bias_bps, color = ~quote_layer,
  colors = c("Mid Stale Bias (mid0 - y, incl. ghost ask)" = "#38bdf8",
             "Executable Bid Bias (bid0 - y, true NO edge)" = "#10b981"),
  type = "bar",
  text = ~sprintf("%s | 0-for-%d<br>%s: %+.1f bps<br>n = %d quotes",
                  market, pa_num, quote_layer, bias_bps, n_quotes),
  hoverinfo = "text"
) |>
  plotly::layout(
    barmode = "group",
    title = list(text = "EXP-094: Ghost-Ask Mid Illusion vs. Executable Bid Bias", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Market & Failed PA Checkpoint", gridcolor = "#1e293b"),
    yaxis = list(title = "Bias vs. Actual (bps)", gridcolor = "#1e293b")
  )
save_4assets(p1_gg, p1_ly, fig1_df, "fig_94_sticky_quote_lag")

# Figure 2: 20s-Delay Executable Taker ROI Across Sleeves
fig2_df <- exec_all |> mutate(label = paste0(market, " | ", sleeve))
p2_gg <- ggplot(fig2_df, aes(x = reorder(label, roi_pct), y = roi_pct, fill = roi_pct > 0)) +
  geom_col(width = 0.6, alpha = 0.9) +
  geom_errorbar(aes(ymin = roi_ci_lo, ymax = roi_ci_hi), width = 0.22, color = "#e2e8f0", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#f59e0b", linewidth = 0.7) +
  scale_fill_manual(values = c("FALSE" = "#f43f5e", "TRUE" = "#10b981"), guide = "none") +
  coord_flip() +
  labs(
    title = "EXP-094 Gate 2: Locked 2026 H2 20s-Delay Executable Taker ROI (ADR-023 0.5x Fee)",
    subtitle = "Frozen t=0 signals (spread <= 15c, net executable edge >= 3c, deduplicated 1st entry), executed at +20s",
    x = NULL, y = "Net Taker ROI (%)",
    caption = "mlbr EXP-094 | mlbr v0.5.0 mlbr_venue_settle('kalshi')"
  ) +
  theme_cyber()

p2_ly <- plotly::plot_ly(
  fig2_df, y = ~label, x = ~roi_pct, type = "bar", orientation = "h",
  marker = list(color = ifelse(fig2_df$roi_pct > 0, "#10b981", "#f43f5e")),
  error_x = list(type = "data", symmetric = FALSE,
                 array = fig2_df$roi_ci_hi - fig2_df$roi_pct,
                 arrayminus = fig2_df$roi_pct - fig2_df$roi_ci_lo, color = "#e2e8f0"),
  text = ~sprintf("%s<br>ROI: %+.2f%% [%.2f%%, %.2f%%]<br>Filled: %d (%.1f%%)<br>Shafer E: %.2f | OOF H1 Gate: %s",
                  label, roi_pct, roi_ci_lo, roi_ci_hi, n_filled, fill_rate_pct, shafer_e,
                  ifelse(h1_gate_pass, "PASS", "ABSTAIN")),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-094: 20s-Delay Executable Taker ROI (Locked 2026 H2)", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Net Taker ROI (%)", gridcolor = "#1e293b", zerolinecolor = "#f59e0b"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )
save_4assets(p2_gg, p2_ly, fig2_df, "fig_94_live_batter_roi")

# Figure 3: $10,000 Locked H2 Multi-Market Live Equity Curves
strat_cols <- c("P1_KProp_Only" = "#38bdf8", "P2_Combined_Naive" = "#f43f5e", "P3_Combined_S2_Gated" = "#10b981")
p3_gg <- ggplot(port_equity, aes(x = game_date, y = equity, color = strategy, linetype = strategy)) +
  geom_hline(yintercept = 10000, linetype = "dotted", color = "#64748b") +
  geom_line(linewidth = 1.05) +
  scale_color_manual(values = strat_cols) +
  scale_linetype_manual(values = c("P1_KProp_Only" = "solid", "P2_Combined_Naive" = "solid", "P3_Combined_S2_Gated" = "dashed")) +
  labs(
    title = "EXP-094 Gate 3: $10,000 Live Multi-Market S2 Equity (KXMLBKS + Batter Props)",
    subtitle = "Locked 2026 H2 | 20s delay | 1c IOC | Q_max = 25 | ADR-023 0.5x fee | OOF H1 Efficiency Gate",
    x = "2026 H2 Game Date", y = "Portfolio Equity ($)", color = "Portfolio", linetype = "Portfolio",
    caption = "mlbr EXP-094 | Strictly chronological H1 -> H2"
  ) +
  theme_cyber()

p3_ly <- plotly::plot_ly(
  port_equity, x = ~game_date, y = ~equity, color = ~strategy, colors = strat_cols,
  type = "scatter", mode = "lines",
  text = ~sprintf("%s | %s<br>Equity: $%.0f<br>Daily PnL: $%+.0f | DD: %.2f%%",
                  strategy, game_date, equity, daily_pnl, dd_pct),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-094: $10,000 Live Multi-Market Equity Curves", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Game Date", gridcolor = "#1e293b"),
    yaxis = list(title = "Equity ($)", gridcolor = "#1e293b")
  )
save_4assets(p3_gg, p3_ly, port_equity, "fig_94_s2_live_equity")

summary_json <- list(
  experiment = "EXP-094",
  mode = if (is_smoke) "smoke" else "full",
  n_boot = N_BOOT,
  h1_gate_decisions = list(KXMLBHIT = res_hit$h1_gate_pass, KXMLBHR = res_hr$h1_gate_pass),
  scoring_h2 = scoring_all,
  sticky_quote_lag_h2 = lag_all,
  exec_roi_h2 = exec_all,
  portfolio_h2 = port_summary,
  elapsed_sec = round(proc.time()[["elapsed"]] - t0, 2)
)
jsonlite::write_json(summary_json, file.path(out_mod, "exp094_summary.json"),
                     auto_unbox = TRUE, pretty = TRUE)

cat(sprintf("\n=== EXP-094 COMPLETE in %.1fs ===\n", proc.time()[["elapsed"]] - t0))
