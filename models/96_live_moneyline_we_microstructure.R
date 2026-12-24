#!/usr/bin/env Rscript
# ==============================================================================
# EXP-096: Live In-Game KXMLBGAME (Moneyline) Win-Expectancy, Leverage &
#          Starter-Hook Microstructure Audit
#
# Spec: specs/96_live_moneyline_we_microstructure.md
# Guardrails:
#   - ADR-021: ZERO raw Kalshi tickers/contract_ids or raw quote prices in
#              public Gold Parquets or site/ (via mlbr::mlbr_strip_public_market_cols)
#   - ADR-023: Canonical 0.5x Kalshi taker fee (+ 1.0x sensitivity) via mlbr v0.5.0
#   - ADR-085: Game-clustered cost-weighted Shafer martingales (lambda_bet = 0.02)
#   - ADR-086: <= 2c live IOC slippage
#   - ADR-087: S2_Corr_Epistemic quadrature shrinkage & causal intraday caps
#   - ADR-090/095: 20s live execution delay, strict t=0 signal freeze & Kelly sizing,
#                  Q_max = 25 depth cap
#   - ADR-091/093/094: Strictly 5-fold date-clustered OOF H1 gate (ci_lo > 0),
#                      executable ask0 + fee triggers (never mid0)
#
# Usage:
#   Rscript models/96_live_moneyline_we_microstructure.R --smoke
#   Rscript models/96_live_moneyline_we_microstructure.R --full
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
source(file.path(repo, "R/market_adapter.R"))
Sys.setenv(LIVE_KPROP_TRADER_LIBRARY_ONLY = "1")
source(file.path(repo, "R/live_kprop_paper_trader.R"))
Sys.unsetenv("LIVE_KPROP_TRADER_LIBRARY_ONLY")
source(file.path(repo, "R/live_kprop_research.R"))

out_proc <- if (is_smoke) file.path(tempdir(), "exp096_smoke") else file.path(lake, "data", "processed")
out_mod  <- if (is_smoke) out_proc else file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

N_BOOT <- if (is_smoke) 400L else 4000L
set.seed(2026096L)
h1_cut <- as.Date("2026-07-01")

cat(sprintf("=== EXP-096 Live In-Game KXMLBGAME (Moneyline) Microstructure Audit [%s | N_BOOT=%d] ===\n",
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

boot_paired_diff <- function(x_cand, x_base, cluster_id, n_boot = 4000L, seed = 9601L) {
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

boot_cluster_roi <- function(pnl, cost, cluster_id, n_boot = 4000L, seed = 9602L) {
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

boot_cluster_corr <- function(x, y, cluster_id, n_boot = 4000L, seed = 9603L) {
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
  unlink(file.path(out_mod, paste0(stem, "_files")), recursive = TRUE)
}

# Game-clustered Liang-Zeger sandwich SEs & two-sided p-values for binomial GLM (MAJOR-1)
glm_cluster_pvals <- function(fit, cluster_vec) {
  X <- stats::model.matrix(fit)
  mu <- stats::fitted(fit)
  y <- fit$y
  u <- X * (y - mu)
  cl_f <- as.factor(cluster_vec)
  G <- nlevels(cl_f)
  K <- ncol(X)
  u_sum <- rowsum(u, cl_f, reorder = FALSE)
  bread <- summary(fit)$cov.unscaled
  meat <- crossprod(u_sum)
  scale_f <- (G / max(G - 1L, 1L)) * ((nrow(X) - 1L) / max(nrow(X) - K, 1L))
  vcov_cl <- scale_f * (bread %*% meat %*% bread)
  se_cl <- sqrt(pmax(diag(vcov_cl), 1e-18))
  z_cl <- stats::coef(fit) / se_cl
  p_cl <- 2.0 * stats::pnorm(-abs(z_cl))
  list(se = as.list(se_cl), pvals = as.list(p_cl), n_clusters = G)
}

# ==============================================================================
# 1. Load 2026 Sim-v4 Games, Half-Inning Checkpoints & Starter-Hook States
# ==============================================================================
cat("[1/6] Loading 2026 Sim-v4 games, half-inning checkpoints & starter-hook states...\n")
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")
DBI::dbExecute(con, "SET threads = 8;")

sim26 <- arrow::read_parquet(file.path(lake, "data/processed/exp079_sim_v4_games_2026.parquet")) |>
  as_tibble() |>
  filter(engine == "V4_Full", is.finite(p_home_cal), y_home_win %in% c(0L, 1L)) |>
  mutate(game_date = as.Date(game_date), game_pk = as.integer(game_pk)) |>
  dplyr::select(game_pk, game_date, y_home_win, p_home_cal)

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
           MIN(away_team) AS away_team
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
         sc.home_team, sc.away_team, s.start_utc
  FROM sc INNER JOIN sched s ON sc.game_pk = s.game_pk
") |>
  as_tibble() |>
  distinct(game_pk, .keep_all = TRUE) |>
  left_join(live_fp, by = "game_pk") |>
  mutate(
    official_date = as.Date(official_date),
    sched_fp = as.numeric(as.POSIXct(start_utc, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")),
    t_first_pitch = ifelse(is.finite(actual_fp), pmin(sched_fp, actual_fp), sched_fp)
  )

games26 <- sim26 |>
  inner_join(game_meta, by = "game_pk") |>
  filter(is.finite(t_first_pitch)) |>
  arrange(official_date, t_first_pitch, game_pk)

if (is_smoke) {
  games26 <- games26 |>
    filter((official_date >= as.Date("2026-04-01") & official_date <= as.Date("2026-05-15")) |
           (official_date >= as.Date("2026-07-01") & official_date <= as.Date("2026-07-25")))
}

cat(sprintf("    Loaded %d regular-season 2026 games (H1=%d, H2=%d).\n",
            nrow(games26), sum(games26$official_date < h1_cut), sum(games26$official_date >= h1_cut)))

# ==============================================================================
# 2. Match Real 2026 KXMLBGAME Home Contracts & Verify 0 Mismatches
# ==============================================================================
cat("[2/6] Loading KXMLBGAME Home contracts via mlbr_kalshi_load_pregame_markets()...\n")

mkt_ml_all <- mlbr_kalshi_load_pregame_markets(con, lake, games26, series = "KXMLBGAME")
mkt_ml <- mkt_ml_all |>
  filter(side == "home") |>
  inner_join(games26 |> dplyr::select(game_pk, y_home_win, p_home_cal), by = "game_pk")

mm_ml <- sum(mkt_ml$outcome != mkt_ml$y_home_win, na.rm = TRUE)
cat(sprintf("    KXMLBGAME Home: %d matched games (settlement mismatches=%d)\n", nrow(mkt_ml), mm_ml))
stopifnot(mm_ml == 0L)

# Build causal half-inning checkpoints with exact signed scoring swing & SP hook diff
lpt_sub <- lpt_raw |>
  semi_join(mkt_ml, by = "game_pk") |>
  arrange(game_pk, at_bat_index)

sp_ids <- lpt_sub |>
  group_by(game_pk, half_l) |>
  slice_head(n = 1L) |>
  ungroup() |>
  dplyr::select(game_pk, half_l, sp_id = pitcher_id)

hook_half <- lpt_sub |>
  inner_join(sp_ids, by = c("game_pk", "half_l")) |>
  filter(pitcher_id != sp_id) |>
  group_by(game_pk, half_l) |>
  summarise(first_reliever_half = min(half_idx), .groups = "drop") |>
  pivot_wider(names_from = half_l, values_from = first_reliever_half, names_prefix = "rel_")
if (!"rel_top" %in% names(hook_half)) hook_half$rel_top <- NA_integer_
if (!"rel_bottom" %in% names(hook_half)) hook_half$rel_bottom <- NA_integer_

# Exact per-half-inning signed run swing BEFORE filtering outs_after == 3
half_swings <- lpt_sub |>
  filter(half_idx >= 1L, half_idx <= 16L) |>
  group_by(game_pk, half_idx) |>
  summarise(
    max_home = max(as.integer(home_score), na.rm = TRUE),
    max_away = max(as.integer(away_score), na.rm = TRUE),
    .groups = "drop"
  ) |>
  arrange(game_pk, half_idx) |>
  group_by(game_pk) |>
  mutate(
    d_home = pmax(max_home - lag(max_home, default = 0L), 0L),
    d_away = pmax(max_away - lag(max_away, default = 0L), 0L),
    lead_change_delta = d_home - d_away
  ) |>
  ungroup()

chk_half <- lpt_sub |>
  filter(outs_after == 3L, half_idx >= 1L, half_idx <= 16L) |>
  group_by(game_pk, half_idx) |>
  slice_max(at_bat_index, n = 1L, with_ties = FALSE) |>
  ungroup() |>
  arrange(game_pk, half_idx) |>
  left_join(half_swings |> dplyr::select(game_pk, half_idx, lead_change_delta), by = c("game_pk", "half_idx")) |>
  left_join(hook_half, by = "game_pk") |>
  inner_join(
    mkt_ml |> dplyr::select(game_pk, official_date, ticker = contract_id, y_out = outcome, p_home_cal, close_mid),
    by = "game_pk"
  ) |>
  mutate(
    home_sp_hooked = as.integer(!is.na(rel_top) & half_idx >= rel_top),
    away_sp_hooked = as.integer(!is.na(rel_bottom) & half_idx >= rel_bottom),
    sp_hook_diff = away_sp_hooked - home_sp_hooked,
    score_diff = as.integer(home_score) - as.integer(away_score),
    rem_half = 18L - half_idx,
    diff_scaled = score_diff / sqrt(pmax(rem_half, 1.0)),
    frac_done = half_idx / 16.0,
    is_bottom = as.integer(half_idx %% 2L == 0L),
    is_high_lev = as.integer(half_idx >= 11L & abs(score_diff) <= 2L),
    lead_change_delta = coalesce(as.integer(lead_change_delta), 0L),
    pre_logit_p = ifelse(is.finite(close_mid), 0.5 * logit(p_home_cal) + 0.5 * logit(close_mid), logit(p_home_cal)),
    split = ifelse(official_date < h1_cut, "H1", "H2")
  )

cat(sprintf("    Built %d half-inning checkpoints across %d matched games (H1=%d, H2=%d).\n",
            nrow(chk_half), n_distinct(chk_half$game_pk),
            sum(chk_half$split == "H1"), sum(chk_half$split == "H2")))

# ==============================================================================
# 3. Join Live KXMLBGAME Candles (Same-Info-Set q0 >= ts_chk & q20 >= ts_q0+20)
# ==============================================================================
cat("[3/6] Joining live KXMLBGAME candles (ADR-090 q0 -> q20)...\n")

DBI::dbWriteTable(con, "tmp_exp96_ml_chk", chk_half, overwrite = TRUE, temporary = TRUE)
cnd_path <- sprintf("%s/data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBGAME/*.parquet", lake)
DBI::dbExecute(con, sprintf("
  CREATE TEMP TABLE tmp_exp96_ml_cnd AS
  SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
    COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE),
             CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE) >= 1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0
                  ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
    COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE),
             CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE) >= 1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0
                  ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask
  FROM read_parquet('%s', union_by_name=true) c
  INNER JOIN (SELECT DISTINCT ticker FROM tmp_exp96_ml_chk) t ON c.ticker = t.ticker
  WHERE COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE),
                 CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE) >= 1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0
                      ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) > 0.0
    AND COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE),
                 CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE) >= 1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0
                      ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) < 1.0
", cnd_path))

ml_live <- DBI::dbGetQuery(con, "
  WITH q0 AS (
    SELECT p.*, c.ts_c AS ts_q0, c.yes_bid AS bid0, c.yes_ask AS ask0,
           (c.yes_ask - c.yes_bid) AS spread0, 0.5 * (c.yes_bid + c.yes_ask) AS mid0,
           ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.half_idx ORDER BY c.ts_c ASC) AS rn0
    FROM tmp_exp96_ml_chk p
    JOIN tmp_exp96_ml_cnd c ON p.ticker = c.ticker
      AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 180
      AND c.yes_ask >= c.yes_bid
  ),
  q0_best AS (SELECT * FROM q0 WHERE rn0 = 1),
  q20 AS (
    SELECT f.*, c.ts_c AS ts_q20, c.yes_bid AS bid20, c.yes_ask AS ask20,
           ROW_NUMBER() OVER (PARTITION BY f.game_pk, f.half_idx ORDER BY c.ts_c ASC) AS rn20
    FROM q0_best f
    LEFT JOIN tmp_exp96_ml_cnd c ON f.ticker = c.ticker
      AND c.ts_c BETWEEN f.ts_q0 + 20 AND f.ts_chk + 300
      AND c.yes_ask >= c.yes_bid
  )
  SELECT * FROM q20 WHERE rn20 = 1
") |>
  as_tibble() |>
  mutate(
    official_date = as.Date(official_date),
    no_ask0 = 1.0 - bid0,
    no_ask20 = ifelse(is.finite(bid20), 1.0 - bid20, NA_real_),
    logit_mid0 = logit(mid0)
  )

# ==============================================================================
# 4. Fit Strictly Chronological 5-Fold OOF H1 Models -> Locked H2
# ==============================================================================
cat("[4/6] Fitting 5-fold date-clustered OOF H1 Win-Expectancy & Blend models...\n")

h1 <- ml_live |> filter(split == "H1")
u_dt <- sort(unique(h1$official_date))
fold_map <- tibble(official_date = u_dt, fold_id = (seq_along(u_dt) - 1L) %% 5L + 1L)
h1 <- h1 |> left_join(fold_map, by = "official_date")
h2 <- ml_live |> filter(split == "H2") |> mutate(fold_id = NA_integer_)

fml_we <- y_out ~ diff_scaled + score_diff + pre_logit_p + frac_done + diff_scaled:frac_done +
  is_bottom + sp_hook_diff + lead_change_delta

h1$p_we <- NA_real_
for (f in 1:5) {
  tr <- h1 |> filter(fold_id != f)
  va_idx <- which(h1$fold_id == f)
  m_f <- suppressWarnings(stats::glm(fml_we, data = tr, family = binomial()))
  h1$p_we[va_idx] <- clip_p(as.numeric(stats::predict(m_f, newdata = h1[va_idx, ], type = "response")))
}
m_we_full <- suppressWarnings(stats::glm(fml_we, data = h1, family = binomial()))
h2$p_we <- clip_p(as.numeric(stats::predict(m_we_full, newdata = h2, type = "response")))

h1 <- h1 |> mutate(logit_we = logit(p_we))
h2 <- h2 |> mutate(logit_we = logit(p_we))

fml_bl <- y_out ~ logit_mid0 + logit_we + lead_change_delta + sp_hook_diff + is_high_lev
h1$p_blend <- NA_real_
for (f in 1:5) {
  tr <- h1 |> filter(fold_id != f)
  va_idx <- which(h1$fold_id == f)
  m_bf <- suppressWarnings(stats::glm(fml_bl, data = tr, family = binomial()))
  h1$p_blend[va_idx] <- clip_p(as.numeric(stats::predict(m_bf, newdata = h1[va_idx, ], type = "response")))
}
m_bl_full <- suppressWarnings(stats::glm(fml_bl, data = h1, family = binomial()))
h2$p_blend <- clip_p(as.numeric(stats::predict(m_bl_full, newdata = h2, type = "response")))
bl_cl <- glm_cluster_pvals(m_bl_full, h1$game_pk)

cat(sprintf("    KXMLBGAME live pairs: %d (H1=%d, H2=%d) | Blend coefs (game-clustered p): mid=%.3f, we=%.3f (p=%.4f), swing=%.4f (p=%.4f), hook=%.4f (p=%.4f)\n",
            nrow(h1) + nrow(h2), nrow(h1), nrow(h2),
            coef(m_bl_full)[["logit_mid0"]], coef(m_bl_full)[["logit_we"]], bl_cl$pvals[["logit_we"]],
            coef(m_bl_full)[["lead_change_delta"]], bl_cl$pvals[["lead_change_delta"]],
            coef(m_bl_full)[["sp_hook_diff"]], bl_cl$pvals[["sp_hook_diff"]]))

# ==============================================================================
# 5. Evaluate Gate 1 (Calibration, Scoring Swing & Leverage) & Gate 2 (20s IOC)
# ==============================================================================
cat("[5/6] Evaluating Gate 1 (Calibration & Swing/Leverage Bias) & Gate 2 (20s IOC Execution)...\n")

liq_h2 <- h2 |> filter(spread0 <= 0.05, mid0 >= 0.05, mid0 <= 0.95)
ll_m <- ll_vec(liq_h2$y_out, liq_h2$mid0)
ll_w <- ll_vec(liq_h2$y_out, liq_h2$p_we)
ll_b <- ll_vec(liq_h2$y_out, liq_h2$p_blend)

b_we <- boot_paired_diff(ll_w, ll_m, liq_h2$game_pk, n_boot = N_BOOT, seed = 9611L)
b_bl <- boot_paired_diff(ll_b, ll_m, liq_h2$game_pk, n_boot = N_BOOT, seed = 9612L)

scoring_tbl <- tibble(
  market = "KXMLBGAME",
  model = c("WE_State_Model", "WE_Market_Blend"),
  n_quotes_h2 = nrow(liq_h2),
  n_games_h2 = n_distinct(liq_h2$game_pk),
  ll_kalshi_bench = mean(ll_m),
  ll_model = c(mean(ll_w), mean(ll_b)),
  diff_ll_bps = 10000.0 * c(b_we$diff, b_bl$diff),
  ci_lo_bps = 10000.0 * c(b_we$ci_lo, b_bl$ci_lo),
  ci_hi_bps = 10000.0 * c(b_we$ci_hi, b_bl$ci_hi),
  p_better = c(b_we$p_better, b_bl$p_better),
  brier_kalshi = mean(br_vec(liq_h2$y_out, liq_h2$mid0)),
  brier_model = c(mean(br_vec(liq_h2$y_out, liq_h2$p_we)), mean(br_vec(liq_h2$y_out, liq_h2$p_blend))),
  ece_kalshi = ece_calc(liq_h2$y_out, liq_h2$mid0),
  ece_model = c(ece_calc(liq_h2$y_out, liq_h2$p_we), ece_calc(liq_h2$y_out, liq_h2$p_blend))
)

# Gate 1B: Scoring-Swing Bias (t=0 vs t+20s)
swing_tbl <- liq_h2 |>
  mutate(
    swing_bucket = case_when(
      lead_change_delta <= -2L ~ "Away_2+",
      lead_change_delta == -1L ~ "Away_1",
      lead_change_delta ==  0L ~ "0_Runs",
      lead_change_delta ==  1L ~ "Home_1",
      TRUE                     ~ "Home_2+"
    ),
    has_20s = is.finite(bid20) & is.finite(ask20) & bid20 > 0.0 & ask20 < 1.0,
    mid20 = ifelse(has_20s, 0.5 * (bid20 + ask20), NA_real_),
    fee_yes0  = mlbr::mlbr_venue_fee("kalshi", pmin(pmax(ask0, 1e-4), 0.9999), fee_mult = 0.5),
    fee_no0   = mlbr::mlbr_venue_fee("kalshi", pmin(pmax(no_ask0, 1e-4), 0.9999), fee_mult = 0.5),
    fee_yes20 = ifelse(has_20s, mlbr::mlbr_venue_fee("kalshi", ifelse(has_20s, pmin(pmax(ask20, 1e-4), 0.9999), 0.5), fee_mult = 0.5), NA_real_),
    fee_no20  = ifelse(has_20s, mlbr::mlbr_venue_fee("kalshi", ifelse(has_20s, pmin(pmax(no_ask20, 1e-4), 0.9999), 0.5), fee_mult = 0.5), NA_real_)
  ) |>
  group_by(swing_bucket) |>
  summarise(
    n_quotes = n(),
    n_games = n_distinct(game_pk),
    actual_home_win = mean(y_out),
    mid_bias_bps = 10000.0 * mean(mid0 - y_out),
    mid_bias_20s_bps = 10000.0 * mean(mid20 - y_out, na.rm = TRUE),
    exec_home_edge_bps = 10000.0 * mean(y_out - (ask0 + fee_yes0)),
    exec_home_edge_20s_bps = 10000.0 * mean(y_out - (ask20 + fee_yes20), na.rm = TRUE),
    exec_away_edge_bps = 10000.0 * mean((1.0 - y_out) - (no_ask0 + fee_no0)),
    exec_away_edge_20s_bps = 10000.0 * mean((1.0 - y_out) - (no_ask20 + fee_no20), na.rm = TRUE),
    mean_spread_bps = 10000.0 * mean(spread0),
    .groups = "drop"
  )

# Gate 1C: Leverage Regime Bias
lev_tbl <- liq_h2 |>
  mutate(
    leverage = case_when(
      abs(score_diff) >= 3L ~ "Low_Lev_3+_Run",
      half_idx < 11L        ~ "Mid_Lev_Early_Close",
      TRUE                  ~ "High_Lev_Late_Close"
    ),
    has_20s = is.finite(bid20) & is.finite(ask20) & bid20 > 0.0 & ask20 < 1.0,
    mid20 = ifelse(has_20s, 0.5 * (bid20 + ask20), NA_real_),
    fee_yes20 = ifelse(has_20s, mlbr::mlbr_venue_fee("kalshi", ifelse(has_20s, pmin(pmax(ask20, 1e-4), 0.9999), 0.5), fee_mult = 0.5), NA_real_),
    fee_no20  = ifelse(has_20s, mlbr::mlbr_venue_fee("kalshi", ifelse(has_20s, pmin(pmax(no_ask20, 1e-4), 0.9999), 0.5), fee_mult = 0.5), NA_real_)
  ) |>
  group_by(leverage) |>
  summarise(
    n_quotes = n(),
    n_games = n_distinct(game_pk),
    mid_bias_bps = 10000.0 * mean(mid0 - y_out),
    mid_bias_20s_bps = 10000.0 * mean(mid20 - y_out, na.rm = TRUE),
    exec_home_edge_20s_bps = 10000.0 * mean(y_out - (ask20 + fee_yes20), na.rm = TRUE),
    exec_away_edge_20s_bps = 10000.0 * mean((1.0 - y_out) - (no_ask20 + fee_no20), na.rm = TRUE),
    .groups = "drop"
  )

# Gate 2: Realistic 20s-Delay Executable IOC Taker ROI (Deduplicated 1st Entry per game_pk)
eval_ml_exec <- function(df_split, model_name, p_col, side_mode, slip, fee_mult, edge_min, seed_off) {
  d <- df_split |>
    filter(spread0 <= 0.05, mid0 >= 0.05, mid0 <= 0.95) |>
    mutate(
      p_hat = shrink_epistemic(.data[[p_col]], se = 0.020),
      fee_yes0 = mlbr::mlbr_venue_fee("kalshi", pmin(pmax(ask0, 1e-4), 0.9999), fee_mult = fee_mult),
      fee_no0  = mlbr::mlbr_venue_fee("kalshi", pmin(pmax(no_ask0, 1e-4), 0.9999), fee_mult = fee_mult),
      edge_yes0 = p_hat - (ask0 + fee_yes0),
      edge_no0  = (1.0 - p_hat) - (no_ask0 + fee_no0)
    )

  cand <- if (side_mode == "Home_YES") {
    d |> filter(edge_yes0 >= edge_min) |>
      mutate(bet_side = "YES", edge_t0 = edge_yes0, ask_t0 = ask0, fee_t0 = fee_yes0, cost_t0 = ask0 + fee_yes0,
             ask_t20 = ask20, bet_y = as.integer(y_out), p_side = p_hat)
  } else if (side_mode == "Away_NO") {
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

  cand_dedup <- cand |>
    arrange(official_date, game_pk, half_idx) |>
    group_by(game_pk) |>
    slice_head(n = 1L) |>
    ungroup()

  n_sig <- nrow(cand_dedup)
  if (n_sig == 0L) {
    return(list(
      row = tibble(market = "KXMLBGAME", model = model_name, sleeve = side_mode,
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
      row = tibble(market = "KXMLBGAME", model = model_name, sleeve = side_mode,
                   slip_c = as.integer(round(slip * 100)), fee_mult = fee_mult,
                   edge_min_c = as.integer(round(edge_min * 100)),
                   n_signals = n_sig, n_filled = n_fill, fill_rate_pct = 100.0 * n_fill / n_sig,
                   roi_pct = NA_real_, roi_ci_lo = NA_real_, roi_ci_hi = NA_real_,
                   p_pos = NA_real_, shafer_e = 1.0),
      trades = tibble()
    ))
  }

  st <- mlbr::mlbr_venue_settle("kalshi", filled$ask_t20, filled$bet_y, fee_mult = fee_mult)
  filled <- filled |> mutate(cost_unit = st$cost, pnl_unit = st$pnl, fee_unit = st$fee)

  br <- boot_cluster_roi(filled$pnl_unit, filled$cost_unit, filled$game_pk,
                         n_boot = N_BOOT, seed = 9620L + seed_off)
  ev <- mlbr::mlbr_clustered_evalue_test(
    outcomes = filled$bet_y,
    p_mkt = pmin(pmax(filled$cost_unit, 1e-3), 0.999),
    cluster_id = as.character(filled$game_pk),
    lambda_bet = 0.02,
    weights = filled$cost_unit,
    time_order = as.numeric(filled$ts_q20)
  )$e_value

  list(
    row = tibble(market = "KXMLBGAME", model = model_name, sleeve = side_mode,
                 slip_c = as.integer(round(slip * 100)), fee_mult = fee_mult,
                 edge_min_c = as.integer(round(edge_min * 100)),
                 n_signals = n_sig, n_filled = n_fill, fill_rate_pct = 100.0 * n_fill / n_sig,
                 roi_pct = br$roi_pct, roi_ci_lo = br$ci_lo, roi_ci_hi = br$ci_hi,
                 p_pos = br$p_pos, shafer_e = ev),
    trades = filled
  )
}

specs <- tribble(
  ~model,            ~p_col,    ~side,      ~slip, ~fm, ~emin, ~soff,
  "WE_State_Model",  "p_we",    "Both",     0.01,  0.5, 0.02,  10L,
  "WE_State_Model",  "p_we",    "Home_YES", 0.01,  0.5, 0.02,  11L,
  "WE_State_Model",  "p_we",    "Away_NO",  0.01,  0.5, 0.02,  12L,
  "WE_State_Model",  "p_we",    "Both",     0.02,  0.5, 0.02,  13L,
  "WE_State_Model",  "p_we",    "Both",     0.01,  1.0, 0.02,  14L,
  "WE_State_Model",  "p_we",    "Both",     0.01,  0.5, 0.03,  15L,
  "WE_Market_Blend", "p_blend", "Both",     0.01,  0.5, 0.02,  20L,
  "WE_Market_Blend", "p_blend", "Home_YES", 0.01,  0.5, 0.02,  21L,
  "WE_Market_Blend", "p_blend", "Away_NO",  0.01,  0.5, 0.02,  22L,
  "WE_Market_Blend", "p_blend", "Both",     0.02,  0.5, 0.02,  23L,
  "WE_Market_Blend", "p_blend", "Both",     0.01,  1.0, 0.02,  24L,
  "WE_Market_Blend", "p_blend", "Both",     0.01,  0.5, 0.03,  25L
)

rows <- list()
primary_trades <- NULL
primary_h1_pass <- FALSE
for (i in seq_len(nrow(specs))) {
  sp <- specs[i, ]
  r_h1 <- eval_ml_exec(h1, sp$model, sp$p_col, sp$side, sp$slip, sp$fm, sp$emin, sp$soff + 100L)
  r_h2 <- eval_ml_exec(h2, sp$model, sp$p_col, sp$side, sp$slip, sp$fm, sp$emin, sp$soff)
  h1_pass <- is.finite(r_h1$row$roi_ci_lo) && r_h1$row$roi_ci_lo > 0.0
  rows[[i]] <- r_h2$row |>
    mutate(h1_oof_roi_pct = r_h1$row$roi_pct,
           h1_oof_roi_ci_lo = r_h1$row$roi_ci_lo,
           h1_gate_pass = h1_pass)
  if (sp$model == "WE_Market_Blend" && sp$side == "Both" && sp$slip == 0.01 && sp$fm == 0.5 && sp$emin == 0.02) {
    primary_trades <- r_h2$trades
    primary_h1_pass <- h1_pass
  }
}
exec_all <- bind_rows(rows)

cat("\n--- Gate 1A: Locked 2026 H2 Calibration vs Kalshi_Live_Mid ---\n")
print(scoring_tbl)
cat("\n--- Gate 1B: Scoring-Swing Bias (t=0 vs t+20s) ---\n")
print(swing_tbl)
cat("\n--- Gate 1C: Leverage Regime Bias ---\n")
print(lev_tbl)
cat("\n--- Gate 2: Locked 2026 H2 20s-Delay Executable IOC Taker ROI ---\n")
print(exec_all |> dplyr::select(model, sleeve, slip_c, fee_mult, edge_min_c, n_filled, fill_rate_pct, roi_pct, roi_ci_lo, roi_ci_hi, shafer_e, h1_oof_roi_pct, h1_gate_pass))

# ==============================================================================
# 6. Gate 3: $10,000 Locked 2026 H2 S2 Portfolio (Strict t=0 Kelly Sizing)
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

DBI::dbWriteTable(con, "tmp_exp96_ks_pairs", pairs_ks, overwrite = TRUE, temporary = TRUE)
DBI::dbExecute(con, sprintf("
  CREATE TEMP TABLE tmp_exp96_ks_candles AS
  SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
    COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>=1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
    COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>=1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask
  FROM read_parquet('%s/data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet', union_by_name=true) c
  INNER JOIN (SELECT DISTINCT ticker FROM tmp_exp96_ks_pairs) t ON c.ticker = t.ticker
  WHERE COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>=1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) > 0
    AND COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>=1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) < 1
", lake))

k_signals <- DBI::dbGetQuery(con, "
  WITH q0 AS (
    SELECT p.*, c.ts_c AS ts_q0, c.yes_bid AS bid0, c.yes_ask AS ask0,
           (c.yes_ask - c.yes_bid) AS spread0, 0.5 * (c.yes_bid + c.yes_ask) AS mid0,
           ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.sp_mlbam, p.inning, p.strike ORDER BY c.ts_c ASC) AS rn
    FROM tmp_exp96_ks_pairs p
    JOIN tmp_exp96_ks_candles c ON p.ticker = c.ticker
      AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 180
      AND c.yes_ask >= c.yes_bid
  ),
  q0_first AS (SELECT * FROM q0 WHERE rn = 1),
  q20 AS (
    SELECT f.*, c.ts_c AS ts_q20, c.yes_bid AS bid20, c.yes_ask AS ask20,
           ROW_NUMBER() OVER (PARTITION BY f.game_pk, f.sp_mlbam, f.inning, f.strike ORDER BY c.ts_c ASC) AS rn20
    FROM q0_first f
    LEFT JOIN tmp_exp96_ks_candles c ON f.ticker = c.ticker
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
    edge_t0_rank = mid0 - p_model,
    bet_y = 1L - as.integer(y_out)
  ) |>
  filter(sig_t0, is.finite(edge_t0_kelly), edge_t0_kelly > 0.0) |>
  group_by(game_pk, sp_mlbam, inning) |>
  slice_max(order_by = edge_t0_rank, n = 1L, with_ties = FALSE) |>
  ungroup() |>
  filter(filled_20s, is.finite(no_ask_exec)) |>
  mutate(
    leg = "KXMLBKS",
    cost_unit = no_ask_exec + fee_no,
    pnl_unit = bet_y - cost_unit,
    p_side = p_no_shrunk,
    h1_pass = TRUE
  ) |>
  dplyr::select(game_date, game_pk, ts_sig = ts_q0, leg, edge_t0 = edge_t0_kelly, cost_t0,
                cost_unit, pnl_unit, bet_y, p_side, h1_pass)

ml_signals <- if (!is.null(primary_trades) && nrow(primary_trades) > 0L) {
  primary_trades |>
    transmute(game_date = official_date, game_pk, ts_sig = ts_q0, leg = "KXMLBGAME",
              edge_t0, cost_t0, cost_unit, pnl_unit, bet_y, p_side, h1_pass = primary_h1_pass)
} else {
  tibble(game_date = as.Date(character()), game_pk = integer(), ts_sig = numeric(),
         leg = character(), edge_t0 = numeric(), cost_t0 = numeric(),
         cost_unit = numeric(), pnl_unit = numeric(), bet_y = integer(),
         p_side = numeric(), h1_pass = logical())
}

k_by_game <- k_signals |> group_by(game_pk) |> summarise(k_pnl = mean(pnl_unit), .groups = "drop")
m_by_game <- ml_signals |> group_by(game_pk) |> summarise(m_pnl = mean(pnl_unit), .groups = "drop")
j_g <- inner_join(k_by_game, m_by_game, by = "game_pk")
cc <- boot_cluster_corr(j_g$k_pnl, j_g$m_pnl, j_g$game_pk, n_boot = N_BOOT, seed = 9680L)
corr_tbl <- tibble(pair = "KXMLBKS_vs_KXMLBGAME_Live", n_overlap_games = cc$n,
                   r = cc$r, ci_lo = cc$ci_lo, ci_hi = cc$ci_hi)

run_live_s2_portfolio <- function(strat_name, include_ml = FALSE, gated = TRUE,
                                  bankroll0 = 10000.0, q_max = 25L,
                                  kelly_mult = 0.20, max_game_exp = 0.05, max_day_exp = 0.50) {
  sigs <- if (include_ml) {
    bind_rows(k_signals, ml_signals |> filter(!gated | h1_pass))
  } else {
    k_signals
  }
  u_dates <- sort(unique(c(k_signals$game_date, ml_signals$game_date)))
  bankroll <- bankroll0
  peak_b <- bankroll0
  max_dd <- 0.0
  daily_eq <- vector("list", length(u_dates))
  all_trades <- list()
  t_idx <- 0L

  for (di in seq_along(u_dates)) {
    dt <- u_dates[di]
    day_sigs <- sigs |> filter(game_date == dt) |> arrange(ts_sig, desc(edge_t0))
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

        # Strictly causal t=0 Kelly sizing (ADR-090/ADR-095)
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
  br <- boot_cluster_roi(tr_df$pnl, tr_df$cost, tr_df$game_pk, n_boot = N_BOOT, seed = 9690L)
  day_ret <- eq_df$day_pnl / pmax(lag(eq_df$bankroll, default = bankroll0), 100.0)
  sharpe <- if (stats::sd(day_ret) > 0) sqrt(length(u_dates)) * mean(day_ret) / stats::sd(day_ret) else 0.0
  net_ret_pct <- 100.0 * (bankroll - bankroll0) / bankroll0
  calmar <- if (abs(max_dd) > 1e-6) (net_ret_pct / 100.0) / abs(max_dd) else NA_real_

  list(
    summary = tibble(
      strategy = strat_name,
      n_trades = nrow(tr_df),
      n_trades_k = sum(tr_df$leg == "KXMLBKS"),
      n_trades_ml = sum(tr_df$leg == "KXMLBGAME"),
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

p1 <- run_live_s2_portfolio("P1_KProp_Only",        include_ml = FALSE, gated = TRUE)
p2 <- run_live_s2_portfolio("P2_Combined_Naive",    include_ml = TRUE,  gated = FALSE)
p3 <- run_live_s2_portfolio("P3_Combined_S2_Gated", include_ml = TRUE,  gated = TRUE)

port_summary <- bind_rows(p1$summary, p2$summary, p3$summary)
port_equity  <- bind_rows(p1$equity,  p2$equity,  p3$equity)

cat("\n--- Gate 3: Locked 2026 H2 $10,000 S2 Portfolio Summary ---\n")
print(port_summary)
cat("\n--- Cross-Market Traded PnL Correlation vs Live KXMLBKS ---\n")
print(corr_tbl)

# ==============================================================================
# 7. Save ADR-021-Clean Gold Parquets, Summary JSON & 3 Dark Cyber 4-Asset Figures
# ==============================================================================
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(scoring_tbl),  file.path(out_proc, "exp096_live_ml_scoring.parquet"),     compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(swing_tbl),    file.path(out_proc, "exp096_swing_bias.parquet"),          compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(lev_tbl),      file.path(out_proc, "exp096_leverage_bias.parquet"),       compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(exec_all),     file.path(out_proc, "exp096_live_ml_exec_roi.parquet"),    compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(corr_tbl),     file.path(out_proc, "exp096_cross_market_corr.parquet"),   compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(port_summary), file.path(out_proc, "exp096_portfolio_summary.parquet"),   compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(port_equity),  file.path(out_proc, "exp096_portfolio_equity.parquet"),    compression = "zstd")

# Figure 1: Scoring-Swing Bias (t=0 vs t+20s)
fig1_df <- swing_tbl |>
  pivot_longer(cols = c(mid_bias_bps, mid_bias_20s_bps, exec_home_edge_20s_bps, exec_away_edge_20s_bps),
               names_to = "metric", values_to = "bps") |>
  mutate(
    metric_lbl = recode(metric,
      mid_bias_bps = "Home Mid Bias (t=0)",
      mid_bias_20s_bps = "Home Mid Bias (t+20s)",
      exec_home_edge_20s_bps = "Exec Home Net Edge (t+20s)",
      exec_away_edge_20s_bps = "Exec Away Net Edge (t+20s)"
    ),
    swing_bucket = factor(swing_bucket, levels = c("Away_2+", "Away_1", "0_Runs", "Home_1", "Home_2+"))
  )

p1_gg <- ggplot(fig1_df, aes(x = swing_bucket, y = bps, fill = metric_lbl)) +
  geom_hline(yintercept = 0, color = "#64748b", linetype = "dashed") +
  geom_col(position = position_dodge(width = 0.78), width = 0.72) +
  scale_fill_manual(values = c("Home Mid Bias (t=0)" = "#38bdf8",
                               "Home Mid Bias (t+20s)" = "#818cf8",
                               "Exec Home Net Edge (t+20s)" = "#10b981",
                               "Exec Away Net Edge (t+20s)" = "#f59e0b")) +
  labs(
    title = "Live KXMLBGAME (Moneyline): Scoring-Swing Mid Bias vs. Executable Net Edge (t=0 vs t+20s)",
    subtitle = "Locked 2026 H2 | Liquid quotes (spread <= 5c) | ADR-023 0.5x Kalshi taker fee",
    x = "Signed Run Swing in Just-Completed Half-Inning (Home - Away)",
    y = "Basis Points (bps)",
    fill = NULL,
    caption = "EXP-096 | Positive Exec Edge = profitable unconditional taker side after spread + 0.5x fee"
  ) +
  theme_cyber() +
  theme(legend.position = "bottom")

p1_ly <- plotly::plot_ly(fig1_df, x = ~swing_bucket, y = ~bps, color = ~metric_lbl,
                         colors = c("Home Mid Bias (t=0)" = "#38bdf8",
                                    "Home Mid Bias (t+20s)" = "#818cf8",
                                    "Exec Home Net Edge (t+20s)" = "#10b981",
                                    "Exec Away Net Edge (t+20s)" = "#f59e0b"),
                         type = "bar") |>
  plotly::layout(
    barmode = "group",
    title = list(text = "Live KXMLBGAME: Scoring-Swing Mid Bias vs Executable Net Edge (Locked 2026 H2)", font = list(color = "#38bdf8")),
    xaxis = list(title = "Half-Inning Run Swing (Home - Away)", gridcolor = "#1e293b"),
    yaxis = list(title = "Basis Points (bps)", gridcolor = "#1e293b"),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    legend = list(orientation = "h", y = -0.15)
  )
save_4assets(p1_gg, p1_ly, fig1_df, "fig_96_swing_bias")

# Figure 2: 20s-Delay Executable IOC Taker ROI & 95% Game-Clustered CIs
fig2_df <- exec_all |>
  filter(fee_mult == 0.5, slip_c == 1L) |>
  mutate(label = paste0(model, " | ", sleeve, " (>=", edge_min_c, "c)"))

p2_gg <- ggplot(fig2_df, aes(x = roi_pct, y = reorder(label, roi_pct), color = model)) +
  geom_vline(xintercept = 0, color = "#64748b", linetype = "dashed") +
  geom_segment(aes(x = roi_ci_lo, xend = roi_ci_hi, y = reorder(label, roi_pct), yend = reorder(label, roi_pct)), linewidth = 0.9) +
  geom_point(size = 3.2) +
  scale_color_manual(values = c("WE_State_Model" = "#38bdf8", "WE_Market_Blend" = "#10b981")) +
  labs(
    title = "Live KXMLBGAME (Moneyline): 20s-Delay 1c IOC Taker ROI (Locked 2026 H2)",
    subtitle = "Deduplicated 1st entry per game | Executable ask0 + 0.5x fee trigger | 95% Game-Clustered Bootstrap CI",
    x = "Realized Net ROI (%)",
    y = NULL,
    color = "Model",
    caption = "EXP-096 | Strict t=0 signal freeze & ADR-090 20s execution delay"
  ) +
  theme_cyber() +
  theme(legend.position = "bottom")

fig2_ord <- fig2_df |> arrange(roi_pct)
p2_ly <- plotly::plot_ly(fig2_ord, x = ~roi_pct, y = ~label, color = ~model,
                         colors = c("WE_State_Model" = "#38bdf8", "WE_Market_Blend" = "#10b981"),
                         type = "scatter", mode = "markers",
                         error_x = list(type = "data", symmetric = FALSE,
                                        array = fig2_ord$roi_ci_hi - fig2_ord$roi_pct,
                                        arrayminus = fig2_ord$roi_pct - fig2_ord$roi_ci_lo),
                         marker = list(size = 9)) |>
  plotly::layout(
    title = list(text = "Live KXMLBGAME: 20s-Delay 1c IOC Taker ROI (Locked 2026 H2)", font = list(color = "#38bdf8")),
    xaxis = list(title = "Realized Net ROI (%)", gridcolor = "#1e293b"),
    yaxis = list(title = "", gridcolor = "#1e293b"),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    legend = list(orientation = "h", y = -0.15)
  )
save_4assets(p2_gg, p2_ly, fig2_df, "fig_96_live_ml_roi")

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
    title = "Locked 2026 H2 $10,000 Live S2 Portfolio: KXMLBKS + Live KXMLBGAME (Moneyline)",
    subtitle = "Strict t=0 Kelly sizing | Q_max = 25 | 20s delay | 1c IOC | 5% game cap | H1 OOF ci_lo > 0 gate",
    x = "2026 H2 Date",
    y = "Bankroll ($)",
    color = "Portfolio",
    linetype = "Portfolio",
    caption = "EXP-096 | P3_Combined_S2_Gated allocates live cash only to sleeves passing 5-fold H1 OOF ci_lo > 0"
  ) +
  theme_cyber() +
  theme(legend.position = "bottom")

p3_ly <- plotly::plot_ly(port_equity, x = ~game_date, y = ~bankroll, color = ~strategy,
                         colors = c("P1_KProp_Only" = "#38bdf8",
                                    "P2_Combined_Naive" = "#f43f5e",
                                    "P3_Combined_S2_Gated" = "#10b981"),
                         type = "scatter", mode = "lines", line = list(width = 2.5)) |>
  plotly::layout(
    title = list(text = "Locked 2026 H2 $10,000 Live S2 Portfolio: KXMLBKS + Live KXMLBGAME", font = list(color = "#38bdf8")),
    xaxis = list(title = "2026 H2 Date", gridcolor = "#1e293b"),
    yaxis = list(title = "Bankroll ($)", gridcolor = "#1e293b"),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    legend = list(orientation = "h", y = -0.15)
  )
save_4assets(p3_gg, p3_ly, port_equity, "fig_96_s2_ml_equity")

summary_obj <- list(
  experiment = "EXP-096",
  mode = if (is_smoke) "smoke" else "full",
  n_boot = N_BOOT,
  elapsed_sec = round(proc.time()[["elapsed"]] - t0, 2),
  n_games_matched = nrow(mkt_ml),
  n_checkpoints = nrow(chk_half),
  mismatches = mm_ml,
  blend_diagnostics = list(
    coefs = as.list(coef(m_bl_full)),
    se_game_clustered = bl_cl$se,
    pvals_game_clustered = bl_cl$pvals,
    n_clusters = bl_cl$n_clusters
  ),
  gate1_scoring = scoring_tbl,
  gate1_swing = swing_tbl,
  gate1_leverage = lev_tbl,
  gate2_exec = exec_all,
  gate3_corr = corr_tbl,
  gate3_portfolio = port_summary
)
jsonlite::write_json(summary_obj, file.path(out_mod, "exp096_summary.json"),
                     auto_unbox = TRUE, pretty = TRUE, digits = 6)

cat(sprintf("\n=== EXP-096 Complete in %.1fs ===\n", proc.time()[["elapsed"]] - t0))
