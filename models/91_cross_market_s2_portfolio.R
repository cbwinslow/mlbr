#!/usr/bin/env Rscript
# ==============================================================================
# EXP-091: Cross-Market S2 Portfolio — Real Kalshi Pre-Game Moneyline (KXMLBGAME)
#          Efficiency, CLV & Live K-Prop (KXMLBKS) Diversification Audit
#
# Spec: specs/91_cross_market_s2_portfolio.md
# Guardrails:
#   - ADR-021: ZERO raw Kalshi tickers or raw prices in public Gold Parquets/site
#   - ADR-023: Canonical 0.5x Kalshi taker fee (+ 1.0x sensitivity)
#   - ADR-085: Game-clustered Shafer martingales (mlbr_clustered_evalue_test)
#   - ADR-086: <= 2c live IOC slippage
#   - ADR-087: S2_Corr_Epistemic quadrature shrinkage & causal intraday caps
#   - ADR-090: Q_max = 25 live KXMLBKS depth cap
#
# Usage:
#   Rscript models/91_cross_market_s2_portfolio.R --smoke
#   Rscript models/91_cross_market_s2_portfolio.R --full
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

out_proc <- if (is_smoke) file.path(tempdir(), "exp091_smoke") else file.path(lake, "data", "processed")
out_mod  <- if (is_smoke) out_proc else file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

N_BOOT <- if (is_smoke) 400L else 4000L
set.seed(2026091L)

cat(sprintf("=== EXP-091 Cross-Market S2 Portfolio Audit [%s | N_BOOT=%d] ===\n",
            if (is_smoke) "SMOKE" else "FULL", N_BOOT))

# ------------------------------------------------------------------------------
# Helpers
# ------------------------------------------------------------------------------
clip_p <- function(p, eps = 1e-4) pmin(pmax(p, eps), 1.0 - eps)
logit  <- function(p) stats::qlogis(clip_p(p))
inv_logit <- function(x) stats::plogis(x)
ll_vec <- function(y, p) { pp <- clip_p(p); -(y * log(pp) + (1 - y) * log(1 - pp)) }
br_vec <- function(y, p) (y - p)^2

boot_paired_diff <- function(x_cand, x_base, cluster_id, n_boot = 4000L, seed = 9101L) {
  df <- tibble(d = x_cand - x_base, cl = as.character(cluster_id)) |>
    group_by(cl) |>
    summarise(s = sum(d), n = n(), .groups = "drop")
  n_cl <- nrow(df)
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

boot_cluster_roi <- function(pnl, cost, cluster_id, n_boot = 4000L, seed = 9102L) {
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

boot_corr <- function(x, y, n_boot = 4000L, seed = 9103L) {
  ok <- is.finite(x) & is.finite(y)
  x <- x[ok]; y <- y[ok]; n <- length(x)
  if (n < 5L || stats::sd(x) == 0 || stats::sd(y) == 0) {
    return(list(r = NA_real_, ci_lo = NA_real_, ci_hi = NA_real_, n = n))
  }
  r0 <- stats::cor(x, y)
  set.seed(seed)
  draws <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    idx <- sample.int(n, n, replace = TRUE)
    sx <- stats::sd(x[idx]); sy <- stats::sd(y[idx])
    draws[b] <- if (sx > 0 && sy > 0) stats::cor(x[idx], y[idx]) else 0.0
  }
  list(
    r = r0,
    ci_lo = unname(stats::quantile(draws, 0.025, na.rm = TRUE)),
    ci_hi = unname(stats::quantile(draws, 0.975, na.rm = TRUE)),
    n = n
  )
}

theme_cyber <- function() {
  theme_minimal(base_size = 11.5) +
    theme(
      plot.background  = element_rect(fill = "#090d16", color = NA),
      panel.background = element_rect(fill = "#111827", color = NA),
      panel.grid.major = element_line(color = "#1e293b", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      text             = element_text(color = "#e2e8f0"),
      axis.text        = element_text(color = "#cbd5e1"),
      axis.title       = element_text(color = "#e2e8f0", face = "bold"),
      plot.title       = element_text(color = "#38bdf8", face = "bold", size = 13.5),
      plot.subtitle    = element_text(color = "#94a3b8", size = 9.8),
      plot.caption     = element_text(color = "#64748b", size = 8.2),
      legend.background = element_rect(fill = "#090d16", color = NA),
      legend.key        = element_rect(fill = "#111827", color = NA)
    )
}

save_4assets <- function(p_gg, p_ly, df_dat, stem, w = 10.5, h = 6.0) {
  ggsave(file.path(out_mod, paste0(stem, ".png")), p_gg, width = w, height = h, dpi = 300, bg = "#090d16")
  saveRDS(p_gg, file.path(out_mod, paste0(stem, ".rds")))
  arrow::write_parquet(df_dat, file.path(out_mod, paste0(stem, ".parquet")), compression = "zstd")
  htmlwidgets::saveWidget(p_ly, file.path(out_mod, paste0(stem, ".html")), selfcontained = TRUE)
}

# ==============================================================================
# 1. Join 2026 Sim-v4 Games to Real Kalshi KXMLBGAME Pre-Game Quotes
# ==============================================================================
cat("[1/6] Loading 2026 Sim-v4 slate & joining real Kalshi KXMLBGAME pre-game quotes...\n")
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")
DBI::dbExecute(con, "SET threads = 8;")

sim26 <- arrow::read_parquet(file.path(lake, "data/processed/exp079_sim_v4_games_2026.parquet")) |>
  as_tibble() |>
  filter(engine == "V4_Full", is.finite(p_home_cal), y_home_win %in% c(0, 1)) |>
  mutate(game_date = as.Date(game_date), game_pk = as.integer(game_pk)) |>
  select(game_pk, game_date, y_home_win, p_home_raw, p_home_cal)

# Get exact schedule start_utc, official_date, game_number, actual first pitch, and Statcast team abbreviations
live_fp <- arrow::open_dataset(file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps/season=2026")) |>
  select(game_pk, pitch_end_ts) |>
  collect() |>
  mutate(
    game_pk = as.integer(game_pk),
    ts_ep = if (inherits(pitch_end_ts, "POSIXt")) as.numeric(pitch_end_ts) else
      suppressWarnings(as.numeric(as.POSIXct(pitch_end_ts, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")))
  ) |>
  filter(is.finite(ts_ep)) |>
  group_by(game_pk) |>
  summarise(actual_fp = min(ts_ep), .groups = "drop")

game_meta <- DBI::dbGetQuery(con, "
  WITH sc AS (
    SELECT DISTINCT CAST(game_pk AS INTEGER) AS game_pk,
           CAST(game_date AS DATE) AS sc_date, home_team, away_team
    FROM v_statcast WHERE game_year = 2026 AND game_type = 'R'
  ),
  sched AS (
    SELECT CAST(game_pk AS INTEGER) AS game_pk,
           MIN(game_date) AS start_utc,
           MIN(CAST(official_date AS DATE)) AS official_date,
           MIN(COALESCE(CAST(game_number AS INTEGER), 1)) AS game_number
    FROM v_mlbmeta_schedule
    WHERE season = '2026' AND game_type = 'R'
      AND status_detailed_state IN ('Final', 'Completed Early')
    GROUP BY CAST(game_pk AS INTEGER)
  )
  SELECT sc.game_pk, COALESCE(s.official_date, sc.sc_date) AS official_date,
         sc.home_team, sc.away_team, s.start_utc, COALESCE(s.game_number, 1) AS game_number
  FROM sc LEFT JOIN sched s ON sc.game_pk = s.game_pk
") |>
  as_tibble() |>
  distinct(game_pk, .keep_all = TRUE) |>
  left_join(live_fp, by = "game_pk") |>
  mutate(
    official_date = as.Date(official_date),
    sched_fp = as.numeric(as.POSIXct(start_utc, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")),
    # Strict pre-game cutoff: minimum of scheduled start and actual first pitch (eliminates suspended/resumed leakage)
    t_first_pitch = ifelse(is.finite(actual_fp), pmin(sched_fp, actual_fp), sched_fp)
  )

games26 <- sim26 |>
  inner_join(game_meta, by = "game_pk") |>
  filter(is.finite(t_first_pitch)) |>
  arrange(official_date, t_first_pitch, game_pk)

# Parse 2026 KXMLBGAME markets (format: KXMLBGAME-26APR011215ATHATL-ATH)
mkts_ml_raw <- DBI::dbGetQuery(con, sprintf("
  SELECT ticker, event_ticker, result, status
  FROM read_parquet('%s/data/raw/markets_history/kalshi/kalshi_market/series=KXMLBGAME/*.parquet', union_by_name=true)
  WHERE ticker LIKE 'KXMLBGAME-26%%' AND status = 'finalized' AND result IN ('yes', 'no')
", lake)) |> as_tibble()

mon_map <- c(JAN="01", FEB="02", MAR="03", APR="04", MAY="05", JUN="06",
             JUL="07", AUG="08", SEP="09", OCT="10", NOV="11", DEC="12")

mkts_ml <- mkts_ml_raw |>
  mutate(
    ev_body   = sub("^KXMLBGAME-", "", event_ticker),
    yy        = substr(ev_body, 1, 2),
    mmm       = substr(ev_body, 3, 5),
    dd        = substr(ev_body, 6, 7),
    rest      = substr(ev_body, 8, nchar(ev_body)),
    has_hhmm  = grepl("^[0-9]{4}", rest),
    ev_hhmm   = ifelse(has_hhmm, substr(rest, 1, 4), "1200"),
    matchup   = ifelse(has_hhmm, substr(rest, 5, nchar(rest)), rest),
    side_team = sub("^.*-", "", ticker),
    ev_date   = as.Date(sprintf("20%s-%s-%s", yy, unname(mon_map[mmm]), dd)),
    # Kalshi event HHMM is US/Eastern local start time; convert to UTC epoch for exact doubleheader matching
    ev_ts_utc = as.numeric(as.POSIXct(
      sprintf("%s %s:%s:00", ev_date, substr(ev_hhmm, 1, 2), substr(ev_hhmm, 3, 4)),
      format = "%Y-%m-%d %H:%M:%S", tz = "America/New_York"
    ))
  ) |>
  filter(!is.na(ev_date), !(side_team %in% c("AL", "NL")))

# Match games26 to finalized KXMLBGAME events strictly causally:
# Exclude ambiguous doubleheaders where n_mlb_games != n_kalshi_events on (date, matchup),
# then pair 1-to-1 by nearest start time (<= 60 min) without ever using settlement result.
ev_tbl <- mkts_ml |>
  distinct(event_ticker, ev_date, ev_hhmm, ev_ts_utc, matchup) |>
  group_by(ev_date, matchup) |>
  mutate(n_ev = n()) |>
  ungroup()

games_matched <- games26 |>
  mutate(matchup = paste0(away_team, home_team)) |>
  group_by(official_date, matchup) |>
  mutate(n_mlb = n()) |>
  ungroup() |>
  inner_join(ev_tbl, by = c("official_date" = "ev_date", "matchup"), relationship = "many-to-many") |>
  filter(n_mlb == n_ev) |>
  mutate(dt_abs = abs(t_first_pitch - ev_ts_utc)) |>
  filter(dt_abs <= 3600) |>
  group_by(game_pk) |>
  slice_min(dt_abs, n = 1L, with_ties = FALSE) |>
  ungroup() |>
  group_by(event_ticker) |>
  slice_min(dt_abs, n = 1L, with_ties = FALSE) |>
  ungroup() |>
  left_join(
    mkts_ml |> select(event_ticker, home_ticker = ticker, home_result = result, side_team),
    by = c("event_ticker", "home_team" = "side_team")
  ) |>
  left_join(
    mkts_ml |> select(event_ticker, away_ticker = ticker, side_team),
    by = c("event_ticker", "away_team" = "side_team")
  ) |>
  filter(!is.na(home_ticker))

n_res_mismatch <- sum((games_matched$y_home_win == 1L) != (games_matched$home_result == "yes"), na.rm = TRUE)
cat(sprintf("    Matched %d / %d regular-season 2026 games (%.1f%%) to KXMLBGAME events (result mismatches = %d).\n",
            nrow(games_matched), nrow(games26), 100.0 * nrow(games_matched) / nrow(games26), n_res_mismatch))
stopifnot(n_res_mismatch == 0L)

# Extract strictly causal pre-game quotes: open_60m (<= t_first_pitch - 3600) & close_1m (<= t_first_pitch - 60)
tkr_tbl <- bind_rows(
  games_matched |> transmute(game_pk, side = "home", ticker = home_ticker, t_fp = t_first_pitch),
  games_matched |> filter(!is.na(away_ticker)) |> transmute(game_pk, side = "away", ticker = away_ticker, t_fp = t_first_pitch)
)
DBI::dbWriteTable(con, "tmp_exp91_ml_tkrs", tkr_tbl, overwrite = TRUE, temporary = TRUE)

ml_quotes_raw <- DBI::dbGetQuery(con, sprintf("
  WITH raw_c AS (
    SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
      COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE),
               CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE) > 1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0
                    ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS y_bid,
      COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE),
               CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE) > 1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0
                    ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS y_ask
    FROM read_parquet('%s/data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBGAME/*.parquet', union_by_name=true) c
    INNER JOIN (SELECT DISTINCT ticker FROM tmp_exp91_ml_tkrs) t ON c.ticker = t.ticker
  ),
  clean_c AS (
    SELECT ticker, ts_c, y_bid, y_ask
    FROM raw_c
    WHERE y_bid IS NOT NULL AND y_ask IS NOT NULL
      AND y_bid > 0.0 AND y_ask < 1.0 AND y_ask >= y_bid
      AND (y_ask - y_bid) <= 0.12
  ),
  open_q AS (
    SELECT t.game_pk, t.side, c.ts_c AS ts_open, c.y_bid AS bid_open, c.y_ask AS ask_open,
           ROW_NUMBER() OVER (PARTITION BY t.game_pk, t.side ORDER BY c.ts_c DESC) AS rn
    FROM tmp_exp91_ml_tkrs t
    JOIN clean_c c ON t.ticker = c.ticker
      AND c.ts_c BETWEEN t.t_fp - 43200 AND t.t_fp - 3600
  ),
  close_q AS (
    SELECT t.game_pk, t.side, c.ts_c AS ts_close, c.y_bid AS bid_close, c.y_ask AS ask_close,
           ROW_NUMBER() OVER (PARTITION BY t.game_pk, t.side ORDER BY c.ts_c DESC) AS rn
    FROM tmp_exp91_ml_tkrs t
    JOIN clean_c c ON t.ticker = c.ticker
      AND c.ts_c BETWEEN t.t_fp - 7200 AND t.t_fp - 60
  )
  SELECT COALESCE(o.game_pk, cl.game_pk) AS game_pk,
         COALESCE(o.side, cl.side) AS side,
         o.ts_open, o.bid_open, o.ask_open,
         cl.ts_close, cl.bid_close, cl.ask_close
  FROM (SELECT * FROM open_q WHERE rn = 1) o
  FULL OUTER JOIN (SELECT * FROM close_q WHERE rn = 1) cl
    ON o.game_pk = cl.game_pk AND o.side = cl.side
", lake)) |> as_tibble()

ml_wide <- ml_quotes_raw |>
  pivot_wider(
    id_cols = game_pk,
    names_from = side,
    values_from = c(ts_open, bid_open, ask_open, ts_close, bid_close, ask_close)
  )

ml_df <- games_matched |>
  inner_join(ml_wide, by = "game_pk") |>
  mutate(
    # Home executable ask & mid (devigged across both legs when available)
    home_mid_open  = ifelse(is.finite(bid_open_home) & is.finite(ask_open_home), 0.5 * (bid_open_home + ask_open_home), NA_real_),
    away_mid_open  = ifelse(is.finite(bid_open_away) & is.finite(ask_open_away), 0.5 * (bid_open_away + ask_open_away), NA_real_),
    p_mkt_open     = ifelse(is.finite(home_mid_open) & is.finite(away_mid_open),
                            0.5 * (home_mid_open + (1.0 - away_mid_open)),
                            coalesce(home_mid_open, 1.0 - away_mid_open)),
    home_ask_open  = coalesce(ask_open_home, 1.0 - bid_open_away),
    away_ask_open  = coalesce(ask_open_away, 1.0 - bid_open_home),

    home_mid_close = ifelse(is.finite(bid_close_home) & is.finite(ask_close_home), 0.5 * (bid_close_home + ask_close_home), NA_real_),
    away_mid_close = ifelse(is.finite(bid_close_away) & is.finite(ask_close_away), 0.5 * (bid_close_away + ask_close_away), NA_real_),
    p_mkt_close    = ifelse(is.finite(home_mid_close) & is.finite(away_mid_close),
                            0.5 * (home_mid_close + (1.0 - away_mid_close)),
                            coalesce(home_mid_close, 1.0 - away_mid_close)),
    home_ask_close = coalesce(ask_close_home, 1.0 - bid_close_away),
    away_ask_close = coalesce(ask_close_away, 1.0 - bid_close_home),

    ts_open_eff  = coalesce(ts_open_home, ts_open_away),
    ts_close_eff = coalesce(ts_close_home, ts_close_away),
    spread_open  = pmax(coalesce(ask_open_home - bid_open_home, ask_open_away - bid_open_away), 0.0),
    spread_close = pmax(coalesce(ask_close_home - bid_close_home, ask_close_away - bid_close_away), 0.0)
  ) |>
  filter(is.finite(p_mkt_open), is.finite(p_mkt_close),
         is.finite(home_ask_open), is.finite(away_ask_open),
         is.finite(home_ask_close), is.finite(away_ask_close))

h1_cut <- as.Date("2026-07-01")
ml_h1 <- ml_df |> filter(official_date < h1_cut)
ml_h2 <- ml_df |> filter(official_date >= h1_cut)
if (is_smoke) ml_h2 <- ml_h2 |> filter(official_date <= as.Date("2026-07-25"))

cat(sprintf("    Complete Open+Close KXMLBGAME quotes: total=%d | H1=%d | H2=%d (median close spread = %.1fc)\n",
            nrow(ml_df), nrow(ml_h1), nrow(ml_h2), 100.0 * stats::median(ml_df$spread_close, na.rm = TRUE)))

# ==============================================================================
# 2. Strictly Causal H1 Calibration (5-Fold CVAP + Market-Prior Blend + Gate)
# ==============================================================================
cat("[2/6] Fitting H1 5-fold date-clustered CVAP, Market-Prior Blend, & H1 Efficiency Gate...\n")
u_d1 <- sort(unique(ml_h1$official_date))
f_map <- setNames((seq_along(u_d1) - 1L) %% 5L + 1L, as.character(u_d1))
fold_h1 <- unname(f_map[as.character(ml_h1$official_date)])

cvap_ml <- mlbr::mlbr_cvap_fit(
  scores = ml_h1$p_home_cal,
  labels = ml_h1$y_home_win,
  fold_id = fold_h1,
  engine_version = "c99-v4.0"
)

# Out-of-fold H1 CVAP predictions for strictly causal H1 efficiency gate & blend weight
h1_oof_p <- numeric(nrow(ml_h1))
h1_oof_se <- numeric(nrow(ml_h1))
for (k in 1:5) {
  tr <- fold_h1 != k
  va <- fold_h1 == k
  sub_f <- mlbr::mlbr_cvap_fit(
    scores = ml_h1$p_home_cal[tr],
    labels = ml_h1$y_home_win[tr],
    fold_id = as.integer(factor(fold_h1[tr])),
    engine_version = "c99-v4.0"
  )
  pr <- mlbr::mlbr_cvap_predict(sub_f, ml_h1$p_home_cal[va])
  h1_oof_p[va]  <- pr$p_cvap
  h1_oof_se[va] <- pmax(pr$width / 2.0, 0.015)
}
ml_h1 <- ml_h1 |> mutate(p_cvap = h1_oof_p, se_cvap = h1_oof_se)

# Predict on locked H2 using H1-frozen CVAP
pr_h2 <- mlbr::mlbr_cvap_predict(cvap_ml, ml_h2$p_home_cal)
ml_h2 <- ml_h2 |> mutate(p_cvap = pr_h2$p_cvap, se_cvap = pmax(pr_h2$width / 2.0, 0.015))

# Fit Market-Prior Blend weight alpha strictly on H1 OOF minimizing Log-Loss
opt_blend <- stats::optimize(
  function(alpha) {
    p_b <- inv_logit((1.0 - alpha) * logit(ml_h1$p_mkt_open) + alpha * logit(ml_h1$p_cvap))
    mean(ll_vec(ml_h1$y_home_win, p_b))
  },
  interval = c(0.0, 1.0)
)
alpha_h1 <- opt_blend$minimum
ml_h1 <- ml_h1 |> mutate(p_blend = inv_logit((1.0 - alpha_h1) * logit(p_mkt_open) + alpha_h1 * logit(p_cvap)))
ml_h2 <- ml_h2 |> mutate(p_blend = inv_logit((1.0 - alpha_h1) * logit(p_mkt_open) + alpha_h1 * logit(p_cvap)))

# Evaluate H1 OOF Pre-Game ML trading performance for the causal H1 Efficiency Gate
eval_ml_trades <- function(df, quote_type = c("open", "close"), fee_mult = 0.5, slip_c = 1L, min_edge = 0.02) {
  quote_type <- match.arg(quote_type)
  h_ask <- if (quote_type == "open") df$home_ask_open else df$home_ask_close
  a_ask <- if (quote_type == "open") df$away_ask_open else df$away_ask_close
  ts_q  <- if (quote_type == "open") df$ts_open_eff else df$ts_close_eff
  sl    <- slip_c / 100.0

  c_home_raw <- h_ask + sl
  c_away_raw <- a_ask + sl
  fee_h <- mlbr::kalshi_taker_fee(pmin(c_home_raw, 0.99), contracts = 1L, multiplier = fee_mult, round_up = FALSE)
  fee_a <- mlbr::kalshi_taker_fee(pmin(c_away_raw, 0.99), contracts = 1L, multiplier = fee_mult, round_up = FALSE)
  c_home <- c_home_raw + fee_h
  c_away <- c_away_raw + fee_a

  edge_h <- df$p_cvap - c_home
  edge_a <- (1.0 - df$p_cvap) - c_away

  pick_home <- edge_h >= edge_a
  side      <- ifelse(pick_home, "HOME", "AWAY")
  p_hat     <- ifelse(pick_home, df$p_cvap, 1.0 - df$p_cvap)
  c_exec    <- ifelse(pick_home, c_home_raw, c_away_raw)
  c_eff     <- ifelse(pick_home, c_home, c_away)
  edge      <- ifelse(pick_home, edge_h, edge_a)
  y_bet     <- ifelse(pick_home, df$y_home_win, 1L - df$y_home_win)
  p_close_s <- ifelse(pick_home, df$p_mkt_close, 1.0 - df$p_mkt_close)

  tibble(
    game_pk = df$game_pk,
    game_date = df$official_date,
    ts_q = ts_q,
    side = side,
    p_hat = p_hat,
    se_p = df$se_cvap,
    c_exec = c_exec,
    c_eff = c_eff,
    edge = edge,
    y_bet = as.integer(y_bet),
    p_close_side = p_close_s,
    clv_bps = 10000.0 * (p_close_s - c_exec),
    pnl_unit = ifelse(y_bet == 1L, 1.0 - c_eff, -c_eff)
  ) |>
    filter(c_exec < 0.99, c_eff < 0.99, edge >= min_edge)
}

h1_ml_tr <- eval_ml_trades(ml_h1, "open", fee_mult = 0.5, slip_c = 1L, min_edge = 0.02)
h1_ll_cvap <- mean(ll_vec(ml_h1$y_home_win, ml_h1$p_cvap))
h1_ll_open <- mean(ll_vec(ml_h1$y_home_win, ml_h1$p_mkt_open))
h1_ml_roi  <- if (nrow(h1_ml_tr) > 0) 100.0 * sum(h1_ml_tr$pnl_unit) / sum(h1_ml_tr$c_eff) else 0.0
h1_ml_clv  <- if (nrow(h1_ml_tr) > 0) mean(h1_ml_tr$clv_bps) else 0.0
h1_ml_gate_pass <- isTRUE(h1_ml_roi > 0.0 && h1_ll_cvap <= h1_ll_open)

cat(sprintf("    H1 Blend alpha = %.3f | H1 LL: CVAP=%.4f vs Open=%.4f | H1 ML ROI=%.2f%% (CLV=%+.0f bps) -> Gate=%s\n",
            alpha_h1, h1_ll_cvap, h1_ll_open, h1_ml_roi, h1_ml_clv, if (h1_ml_gate_pass) "PASS" else "ABSTAIN"))

# ==============================================================================
# 3. Gate 1: Locked H2 KXMLBGAME Proper Scoring, Calibration & CLV/ROI Audit
# ==============================================================================
cat("[3/6] Gate 1: Auditing locked H2 KXMLBGAME Proper Scoring, CLV & Executable ROI...\n")
models_h2 <- list(
  "Sim_v4_Cal"         = ml_h2$p_home_cal,
  "Sim_v4_CVAP"        = ml_h2$p_cvap,
  "Kalshi_Open_60m"    = ml_h2$p_mkt_open,
  "Kalshi_Close_1m"    = ml_h2$p_mkt_close,
  "Market_Prior_Blend" = ml_h2$p_blend
)

base_ll <- ll_vec(ml_h2$y_home_win, ml_h2$p_mkt_close)
base_br <- br_vec(ml_h2$y_home_win, ml_h2$p_mkt_close)

scoring_rows <- lapply(names(models_h2), function(nm) {
  p <- models_h2[[nm]]
  ll_v <- ll_vec(ml_h2$y_home_win, p)
  br_v <- br_vec(ml_h2$y_home_win, p)
  d_ll <- if (nm == "Kalshi_Close_1m") list(diff=0, ci_lo=0, ci_hi=0, p_better=0.5) else
    boot_paired_diff(ll_v, base_ll, ml_h2$game_pk, N_BOOT, 9110L + match(nm, names(models_h2)))
  d_br <- if (nm == "Kalshi_Close_1m") list(diff=0, ci_lo=0, ci_hi=0, p_better=0.5) else
    boot_paired_diff(br_v, base_br, ml_h2$game_pk, N_BOOT, 9120L + match(nm, names(models_h2)))
  # 10-bin ECE
  bins <- cut(p, breaks = seq(0, 1, by = 0.1), include.lowest = TRUE)
  ece <- tibble(y = ml_h2$y_home_win, p = p, b = bins) |>
    group_by(b) |>
    summarise(n = n(), diff = abs(mean(y) - mean(p)), .groups = "drop") |>
    summarise(ece = sum(n * diff) / sum(n)) |> pull(ece)
  tibble(
    model = nm,
    n_games = nrow(ml_h2),
    log_loss = mean(ll_v),
    delta_ll_vs_close = d_ll$diff,
    delta_ll_ci_lo = d_ll$ci_lo,
    delta_ll_ci_hi = d_ll$ci_hi,
    p_beats_close_ll = d_ll$p_better,
    brier = mean(br_v),
    delta_brier_vs_close = d_br$diff,
    ece = ece
  )
})
scoring_tbl <- bind_rows(scoring_rows)
print(scoring_tbl)

# Executable H2 KXMLBGAME CLV & Net ROI grid
ml_grid <- expand.grid(
  quote_type = c("open", "close"),
  fee_mult = c(0.5, 1.0),
  min_edge = c(0.02, 0.04),
  stringsAsFactors = FALSE
)
clv_rows <- lapply(seq_len(nrow(ml_grid)), function(i) {
  qt <- ml_grid$quote_type[i]
  fm <- ml_grid$fee_mult[i]
  me <- ml_grid$min_edge[i]
  tr <- eval_ml_trades(ml_h2, qt, fee_mult = fm, slip_c = 1L, min_edge = me)
  b  <- boot_cluster_roi(tr$pnl_unit, tr$c_eff, tr$game_pk, N_BOOT, 9130L + i)
  ev <- if (nrow(tr) >= 5L) {
    mlbr::mlbr_clustered_evalue_test(
      outcomes = tr$y_bet, p_mkt = tr$c_eff,
      cluster_id = as.character(tr$game_pk), weights = tr$c_eff,
      lambda_bet = 0.02, time_order = tr$ts_q
    )
  } else list(e_value = 1.0, anytime_p = 1.0)
  tibble(
    quote_window = ifelse(qt == "open", "Open_T60m", "Close_T1m"),
    fee_schedule = ifelse(fm == 0.5, "ADR023_0.5x", "Standard_1.0x"),
    min_edge_pct = 100.0 * me,
    n_bets = nrow(tr),
    win_rate_pct = if (nrow(tr) > 0) 100.0 * mean(tr$y_bet) else NA_real_,
    mean_clv_bps = if (nrow(tr) > 0) mean(tr$clv_bps) else NA_real_,
    net_roi_pct = b$roi_pct,
    ci_lo_pct = b$ci_lo,
    ci_hi_pct = b$ci_hi,
    p_pos = b$p_pos,
    shafer_e_clus = ev$e_value,
    anytime_p = ev$anytime_p
  )
})
clv_tbl <- bind_rows(clv_rows)
print(clv_tbl, n = 12)

# ==============================================================================
# 4. Load Canonical Locked H2 KXMLBKS Live Cohort (EXP-090 Operating Point)
# ==============================================================================
cat("[4/6] Loading locked H2 KXMLBKS M4 T5_NO_Only live cohort (20s delay, 1c IOC)...\n")
sched26 <- arrow::open_dataset(file.path(lake, "data/raw/mlbmeta/schedule-2026.parquet")) |>
  select(game_pk, game_date = official_date, teams_home_team_id, teams_away_team_id) |>
  mutate(game_date = as.Date(game_date)) |> distinct(game_pk, .keep_all = TRUE) |> collect()

live_ts <- arrow::open_dataset(file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps/season=2026")) |>
  collect() |>
  mutate(
    game_date = as.Date(game_date),
    ts_epoch = if (inherits(pitch_end_ts, "POSIXt")) as.numeric(pitch_end_ts) else
      suppressWarnings(as.numeric(as.POSIXct(pitch_end_ts, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")))
  ) |> filter(!is.na(ts_epoch))

chk_base <- build_live_kprop_checkpoints(live_ts, sched26, load_prior_season_batter_seed(lake))
ctx <- load_unified_v21_training_context(lake, 2026L)
chk <- attach_unified_v21_features(chk_base, ctx$pn21_inn, c99_k = ctx$c99_k)

train_k_h1 <- chk |> filter(game_date < h1_cut)
test_k_h2  <- chk |> filter(game_date >= h1_cut)
if (is_smoke) test_k_h2 <- test_k_h2 |> filter(game_date <= as.Date("2026-07-25"))

fit_k_h1 <- mlbr::fit_live_hook_survival(train_k_h1, newdata = test_k_h2, cross_fit = TRUE,
                                         stage2_extra_terms = UNIFIED_V21_TERMS)
test_k_h2 <- test_k_h2 |> mutate(
  mu = as.numeric(fit_k_h1$predictions$mu_rem),
  r_disp = pmax(as.numeric(fit_k_h1$predictions$theta_rem), 0.25)
)

mkts_ks <- kxmlbks_settled_markets(con, lake, from_date = "2026-07-01")
chk_u <- test_k_h2 |> mutate(name_key = mlbr::normalize_pitcher_key(sp_name)) |>
  group_by(game_date, name_key) |> filter(n_distinct(sp_mlbam) == 1L, n_distinct(game_pk) == 1L) |> ungroup()
pairs_ks <- chk_u |> inner_join(mkts_ks, by = c("game_date", "name_key"), relationship = "many-to-many") |>
  mutate(
    k_need = pmax(as.integer(strike) - as.integer(k_so_far), 0L),
    p_model = ifelse(k_need <= 0L, 1.0, stats::pnbinom(k_need - 1L, size = r_disp, mu = pmax(mu, 1e-4), lower.tail = FALSE))
  ) |> filter(k_need > 0L, is.finite(p_model), y_out %in% c(0L, 1L)) |>
  select(game_pk, game_date, sp_mlbam, inning, ts_chk, k_so_far, p_model, ticker, strike, y_out)

DBI::dbWriteTable(con, "tmp_exp91_ks_pairs", pairs_ks, overwrite = TRUE, temporary = TRUE)
DBI::dbExecute(con, sprintf("
  CREATE TEMP TABLE tmp_exp91_ks_candles AS
  SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
    COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
    COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask
  FROM read_parquet('%s/data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet', union_by_name=true) c
  INNER JOIN (SELECT DISTINCT ticker FROM tmp_exp91_ks_pairs) t ON c.ticker = t.ticker
  WHERE COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) > 0
    AND COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) < 1
", lake))

ks_20s <- DBI::dbGetQuery(con, "
  WITH q0 AS (
    SELECT p.*, c.ts_c AS ts_q0, c.yes_bid AS bid0, c.yes_ask AS ask0,
           (c.yes_ask - c.yes_bid) AS spread0, 0.5*(c.yes_bid + c.yes_ask) AS mid0,
           ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.sp_mlbam, p.inning, p.strike ORDER BY c.ts_c ASC) AS rn
    FROM tmp_exp91_ks_pairs p
    JOIN tmp_exp91_ks_candles c ON p.ticker = c.ticker
      AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 300
      AND c.yes_ask >= c.yes_bid
  ),
  sig0 AS (
    SELECT game_pk, game_date, sp_mlbam, inning, ts_chk, p_model, ticker, strike, y_out
    FROM q0 WHERE rn = 1 AND spread0 <= 0.06 AND (mid0 - p_model) >= 0.05
  ),
  q20 AS (
    SELECT s.*, c.ts_c AS ts_q, c.yes_bid, c.yes_ask,
           ROW_NUMBER() OVER (PARTITION BY s.game_pk, s.sp_mlbam, s.inning, s.strike ORDER BY c.ts_c ASC) AS rn
    FROM sig0 s
    JOIN tmp_exp91_ks_candles c ON s.ticker = c.ticker
      AND c.ts_c BETWEEN s.ts_chk + 20 AND s.ts_chk + 300
      AND c.yes_ask >= c.yes_bid
  )
  SELECT * FROM q20 WHERE rn = 1
") |>
  as_tibble() |>
  mutate(
    game_date = as.Date(game_date),
    y_bet = as.integer(1L - y_out),
    p_hat = 1.0 - p_model,
    no_ask_base = pmin(pmax(1.0 - yes_bid, 0.01), 0.99),
    raw_edge = p_hat - no_ask_base
  ) |>
  group_by(game_pk, sp_mlbam, inning) |>
  slice_max(raw_edge, n = 1L, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    c_exec = no_ask_base + 0.01,
    fee = mlbr::kalshi_taker_fee(pmin(c_exec, 0.99), contracts = 1L, multiplier = 0.5, round_up = FALSE),
    c_eff = c_exec + fee,
    edge = p_hat - c_eff,
    se_p = 0.025,
    pnl_unit = ifelse(y_bet == 1L, 1.0 - c_eff, -c_eff)
  ) |>
  filter(c_exec < 0.99, c_eff < 0.99, edge > 0) |>
  arrange(game_date, ts_q, game_pk)

cat(sprintf("    Loaded %d deduplicated H2 KXMLBKS live signals across %d games.\n",
            nrow(ks_20s), n_distinct(ks_20s$game_pk)))

# ==============================================================================
# 5. Gate 2: Cross-Market Correlation Audit (Same-Game & Same-Date)
# ==============================================================================
cat("[5/6] Gate 2: Measuring empirical KXMLBGAME vs. KXMLBKS correlation (same-game & same-date)...\n")
ml_h2_tr <- eval_ml_trades(ml_h2, "open", fee_mult = 0.5, slip_c = 1L, min_edge = 0.02)

# Same-game outcome residual correlation SIGNED by pitcher's team (prevents Home/Away sign cancellation!)
sp_side_tbl <- DBI::dbGetQuery(con, "
  SELECT DISTINCT CAST(game_pk AS INTEGER) AS game_pk,
         CAST(pitcher AS INTEGER) AS sp_mlbam,
         CASE WHEN inning_topbot = 'Top' THEN 1 ELSE 0 END AS is_home_sp
  FROM v_statcast WHERE game_year = 2026 AND game_type = 'R' AND inning = 1
") |> as_tibble() |> distinct(game_pk, sp_mlbam, .keep_all = TRUE)

ks_by_sp_game <- ks_20s |>
  left_join(sp_side_tbl, by = c("game_pk", "sp_mlbam")) |>
  filter(!is.na(is_home_sp)) |>
  group_by(game_pk, sp_mlbam, is_home_sp) |>
  summarise(ks_resid = mean(y_bet - c_eff), ks_roi = sum(pnl_unit) / sum(c_eff), .groups = "drop")

ml_by_game_all <- ml_h2 |>
  transmute(game_pk, ml_home_resid = y_home_win - p_mkt_close)

same_game_signed <- inner_join(ml_by_game_all, ks_by_sp_game, by = "game_pk") |>
  mutate(sp_team_win_resid = ifelse(is_home_sp == 1L, ml_home_resid, -ml_home_resid))
c_game_resid <- boot_corr(same_game_signed$sp_team_win_resid, same_game_signed$ks_resid, N_BOOT, 9141L)

ks_by_game <- ks_20s |>
  group_by(game_pk) |>
  summarise(ks_resid = mean(y_bet - c_eff), ks_roi = sum(pnl_unit) / sum(c_eff), .groups = "drop")

# Same-game traded PnL correlation (games where BOTH ML & K-prop fire)
ml_by_game_tr <- ml_h2_tr |>
  group_by(game_pk) |>
  summarise(ml_roi = sum(pnl_unit) / sum(c_eff), .groups = "drop")
same_game_tr <- inner_join(ml_by_game_tr, ks_by_game, by = "game_pk")
c_game_tr <- boot_corr(same_game_tr$ml_roi, same_game_tr$ks_roi, N_BOOT, 9142L)

# Same-calendar-date portfolio PnL correlation
ml_by_date <- ml_h2_tr |> group_by(game_date) |> summarise(ml_day_roi = sum(pnl_unit) / sum(c_eff), .groups = "drop")
ks_by_date <- ks_20s   |> group_by(game_date) |> summarise(ks_day_roi = sum(pnl_unit) / sum(c_eff), .groups = "drop")
same_date_tr <- inner_join(ml_by_date, ks_by_date, by = "game_date")
c_date_tr <- boot_corr(same_date_tr$ml_day_roi, same_date_tr$ks_day_roi, N_BOOT, 9143L)

corr_tbl <- tibble(
  scope = c("Same_Game_PitcherTeam_Win_vs_KUnder", "Same_Game_Traded_ROI", "Same_Date_Traded_ROI"),
  n_pairs = c(c_game_resid$n, c_game_tr$n, c_date_tr$n),
  pearson_r = c(c_game_resid$r, c_game_tr$r, c_date_tr$r),
  ci_lo = c(c_game_resid$ci_lo, c_game_tr$ci_lo, c_date_tr$ci_lo),
  ci_hi = c(c_game_resid$ci_hi, c_game_tr$ci_hi, c_date_tr$ci_hi)
)
print(corr_tbl)

# ==============================================================================
# 6. Gate 3: Unified $10,000 Causal S2 Portfolio Backtest on Locked H2
# ==============================================================================
cat("[6/6] Gate 3: Simulating unified $10k causal S2 portfolios on locked H2...\n")
B0 <- 10000.0
MAX_GAME_EXP  <- 0.05
MAX_DAILY_EXP <- 0.50
KELLY_FRAC    <- 0.25
Q_MAX_LIVE    <- 25L

# Prepare unified trade streams
stream_ml <- ml_h2_tr |>
  transmute(
    market = "KXMLBGAME",
    game_pk = as.integer(game_pk),
    game_date = as.Date(game_date),
    ts_q = as.numeric(ts_q),
    p_hat = p_hat, se_p = se_p, c_eff = c_eff, edge = edge,
    y_bet = as.integer(y_bet), q_cap = 25L
  )

stream_ks <- ks_20s |>
  transmute(
    market = "KXMLBKS",
    game_pk = as.integer(game_pk),
    game_date = as.Date(game_date),
    ts_q = as.numeric(ts_q),
    p_hat = p_hat, se_p = se_p, c_eff = c_eff, edge = edge,
    y_bet = as.integer(y_bet), q_cap = Q_MAX_LIVE
  )

run_causal_s2 <- function(df_stream, label, all_dates) {
  bankroll <- B0
  daily_list <- vector("list", length(all_dates))
  all_orders <- list()

  for (di in seq_along(all_dates)) {
    d <- all_dates[di]
    day_df <- df_stream |> filter(game_date == d) |> arrange(ts_q, game_pk, market)
    if (nrow(day_df) == 0L) {
      daily_list[[di]] <- tibble(portfolio = label, game_date = d, n_orders = 0L,
                                 day_cost = 0.0, day_pnl = 0.0, equity = bankroll)
      next
    }
    b_start <- bankroll
    day_budget <- b_start * MAX_DAILY_EXP
    game_budget <- b_start * MAX_GAME_EXP
    day_spent <- 0.0
    game_spent <- new.env(hash = TRUE, parent = emptyenv())
    n_ord <- 0L
    day_pnl <- 0.0
    ord_rows <- list()

    for (r in seq_len(nrow(day_df))) {
      row <- day_df[r, ]
      gk <- as.character(row$game_pk)
      g_used <- if (exists(gk, envir = game_spent, inherits = FALSE)) get(gk, envir = game_spent) else 0.0
      rem_day  <- max(day_budget - day_spent, 0.0)
      rem_game <- max(game_budget - g_used, 0.0)
      avail <- min(rem_day, rem_game)
      if (avail < row$c_eff) next

      # ADR-087 exact quadrature shrinkage: edge^2 / (edge^2 + se^2)
      shrink <- (row$edge^2) / (row$edge^2 + row$se_p^2)
      f_s2   <- max(row$edge / max(1.0 - row$c_eff, 0.05), 0.0) * KELLY_FRAC * shrink
      target_dollars <- min(b_start * f_s2, avail)
      n_c <- min(as.integer(floor(target_dollars / row$c_eff)), as.integer(row$q_cap))
      if (n_c < 1L) next

      cost_tot <- n_c * row$c_eff
      pnl_tot  <- n_c * ifelse(row$y_bet == 1L, 1.0 - row$c_eff, -row$c_eff)

      day_spent <- day_spent + cost_tot
      assign(gk, g_used + cost_tot, envir = game_spent)
      day_pnl <- day_pnl + pnl_tot
      n_ord <- n_ord + 1L
      ord_rows[[n_ord]] <- tibble(
        game_pk = row$game_pk, ts_q = row$ts_q, market = row$market,
        y_bet = row$y_bet, c_eff = row$c_eff, cost = cost_tot, pnl = pnl_tot
      )
    }

    bankroll <- bankroll + day_pnl
    if (n_ord > 0L) all_orders[[length(all_orders) + 1L]] <- bind_rows(ord_rows)
    daily_list[[di]] <- tibble(portfolio = label, game_date = d, n_orders = n_ord,
                               day_cost = day_spent, day_pnl = day_pnl, equity = bankroll)
  }

  eq_df <- bind_rows(daily_list) |>
    mutate(
      peak = pmax(B0, cummax(equity)),
      dd_pct = 100.0 * (equity - peak) / peak
    )
  ord_df <- if (length(all_orders) > 0L) bind_rows(all_orders) else
    tibble(game_pk = integer(), ts_q = numeric(), market = character(),
           y_bet = integer(), c_eff = numeric(), cost = numeric(), pnl = numeric())

  b_roi <- boot_cluster_roi(ord_df$pnl, ord_df$cost, ord_df$game_pk, N_BOOT, 9150L + nchar(label))
  ev <- if (nrow(ord_df) >= 5L) {
    mlbr::mlbr_clustered_evalue_test(
      outcomes = ord_df$y_bet, p_mkt = ord_df$c_eff,
      cluster_id = as.character(ord_df$game_pk), weights = ord_df$cost,
      lambda_bet = 0.02, time_order = ord_df$ts_q
    )
  } else list(e_value = 1.0, anytime_p = 1.0)

  tot_ret_pct <- 100.0 * (bankroll - B0) / B0
  max_dd_pct  <- min(eq_df$dd_pct)
  calmar      <- if (abs(max_dd_pct) > 1e-6) tot_ret_pct / abs(max_dd_pct) else NA_real_
  eq_prev <- dplyr::lag(eq_df$equity, default = B0)
  active_rets <- eq_df$day_pnl[eq_df$day_cost > 0] / eq_prev[eq_df$day_cost > 0]
  sharpe_ann  <- if (length(active_rets) > 2L && stats::sd(active_rets) > 0) {
    mean(active_rets) / stats::sd(active_rets) * sqrt(180)
  } else NA_real_

  summary_row <- tibble(
    portfolio = label,
    n_orders = nrow(ord_df),
    n_games = n_distinct(ord_df$game_pk),
    total_staked = sum(ord_df$cost),
    end_equity = bankroll,
    net_pnl = bankroll - B0,
    total_return_pct = tot_ret_pct,
    net_roi_pct = b_roi$roi_pct,
    roi_ci_lo_pct = b_roi$ci_lo,
    roi_ci_hi_pct = b_roi$ci_hi,
    p_pos = b_roi$p_pos,
    max_dd_pct = max_dd_pct,
    calmar = calmar,
    sharpe_ann = sharpe_ann,
    shafer_e_clus = ev$e_value,
    anytime_p = ev$anytime_p
  )
  list(summary = summary_row, equity = eq_df)
}

all_h2_dates <- sort(unique(c(ml_h2$official_date, ks_20s$game_date)))
p0 <- run_causal_s2(stream_ml, "P0_ML_Only", all_h2_dates)
p1 <- run_causal_s2(stream_ks, "P1_KProp_Only", all_h2_dates)
p2 <- run_causal_s2(bind_rows(stream_ml, stream_ks), "P2_Combined_Naive", all_h2_dates)
stream_p3 <- if (h1_ml_gate_pass) bind_rows(stream_ml, stream_ks) else stream_ks
p3 <- run_causal_s2(stream_p3, "P3_Combined_S2_Gated", all_h2_dates)

port_tbl <- bind_rows(p0$summary, p1$summary, p2$summary, p3$summary)
eq_tbl   <- bind_rows(p0$equity, p1$equity, p2$equity, p3$equity)
print(port_tbl)

# ==============================================================================
# 7. Save ADR-021-Safe Gold Parquets, 3 Dark Cyber 4-Asset Figures & JSON
# ==============================================================================
arrow::write_parquet(scoring_tbl, file.path(out_proc, "exp091_kxmlbgame_scoring.parquet"), compression = "zstd")
arrow::write_parquet(clv_tbl,     file.path(out_proc, "exp091_kxmlbgame_clv_roi.parquet"), compression = "zstd")
arrow::write_parquet(corr_tbl,    file.path(out_proc, "exp091_cross_market_corr.parquet"), compression = "zstd")
arrow::write_parquet(port_tbl,    file.path(out_proc, "exp091_portfolio_summary.parquet"), compression = "zstd")
arrow::write_parquet(eq_tbl,      file.path(out_proc, "exp091_portfolio_equity.parquet"),  compression = "zstd")

# Figure 1: KXMLBGAME Proper Scoring (Log-Loss vs Kalshi Close)
fig1_df <- scoring_tbl |>
  mutate(model = factor(model, levels = rev(model)),
         ll_bps = 10000.0 * delta_ll_vs_close,
         lo_bps = 10000.0 * delta_ll_ci_lo,
         hi_bps = 10000.0 * delta_ll_ci_hi)

p1_gg <- ggplot(fig1_df, aes(x = ll_bps, y = model)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#f59e0b", linewidth = 0.7) +
  geom_errorbar(aes(xmin = lo_bps, xmax = hi_bps), orientation = "y", width = 0.22, color = "#94a3b8", linewidth = 0.8) +
  geom_point(aes(color = ll_bps <= 0), size = 3.8) +
  scale_color_manual(values = c("TRUE" = "#10b981", "FALSE" = "#f43f5e"), guide = "none") +
  labs(
    title = "EXP-091 Gate 1: Locked 2026 H2 KXMLBGAME Log-Loss vs. Kalshi Closing Line",
    subtitle = sprintf("n = %d matched games | Negative bps beats Kalshi T-1m close | 4,000-rep game-clustered 95%% CI", nrow(ml_h2)),
    x = "Delta Log-Loss vs. Kalshi Close (bps, lower is better)", y = NULL,
    caption = "mlbr EXP-091 | Real 2026 KXMLBGAME quotes | ADR-021 compliant"
  ) + theme_cyber()

p1_ly <- plotly::plot_ly(fig1_df, x = ~ll_bps, y = ~model, type = "scatter", mode = "markers",
                         marker = list(size = 11, color = ifelse(fig1_df$ll_bps <= 0, "#10b981", "#f43f5e")),
                         error_x = list(type = "data", symmetric = FALSE,
                                        array = fig1_df$hi_bps - fig1_df$ll_bps,
                                        arrayminus = fig1_df$ll_bps - fig1_df$lo_bps, color = "#94a3b8"),
                         text = ~sprintf("%s<br>Log-Loss: %.4f<br>Delta vs Close: %+.1f bps [%.1f, %.1f]",
                                         model, log_loss, ll_bps, lo_bps, hi_bps),
                         hoverinfo = "text") |>
  plotly::layout(
    title = list(text = "EXP-091: KXMLBGAME H2 Log-Loss vs. Kalshi Close (bps)", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Delta Log-Loss (bps, lower = better)", gridcolor = "#1e293b", zerolinecolor = "#f59e0b"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )
save_4assets(p1_gg, p1_ly, fig1_df, "fig_91_kxmlbgame_efficiency")

# Figure 2: Cross-Market Correlation (KXMLBGAME vs KXMLBKS)
fig2_df <- corr_tbl |> mutate(scope = factor(scope, levels = rev(scope)))
p2_gg <- ggplot(fig2_df, aes(x = pearson_r, y = scope)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#38bdf8", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lo, xmax = ci_hi), orientation = "y", width = 0.2, color = "#94a3b8", linewidth = 0.9) +
  geom_point(size = 4.0, color = "#f59e0b") +
  geom_text(aes(label = sprintf("r = %+.3f (n=%d)", pearson_r, n_pairs)),
            vjust = -1.1, color = "#e2e8f0", size = 3.5) +
  labs(
    title = "EXP-091 Gate 2: Empirical Cross-Market Correlation (KXMLBGAME vs. KXMLBKS)",
    subtitle = "Locked 2026 H2 | 4,000-rep bootstrap 95% CI | Tests same-game & same-date PnL coupling",
    x = "Pearson Correlation r", y = NULL,
    caption = "mlbr EXP-091 | ADR-021 compliant"
  ) + theme_cyber()

p2_ly <- plotly::plot_ly(fig2_df, x = ~pearson_r, y = ~scope, type = "scatter", mode = "markers",
                         marker = list(size = 11, color = "#f59e0b"),
                         error_x = list(type = "data", symmetric = FALSE,
                                        array = fig2_df$ci_hi - fig2_df$pearson_r,
                                        arrayminus = fig2_df$pearson_r - fig2_df$ci_lo, color = "#94a3b8"),
                         text = ~sprintf("%s<br>r = %+.3f [%.3f, %.3f]<br>n = %d",
                                         scope, pearson_r, ci_lo, ci_hi, n_pairs),
                         hoverinfo = "text") |>
  plotly::layout(
    title = list(text = "EXP-091: Cross-Market Correlation (KXMLBGAME vs KXMLBKS)", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Pearson r", gridcolor = "#1e293b", zerolinecolor = "#38bdf8"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )
save_4assets(p2_gg, p2_ly, fig2_df, "fig_91_cross_market_corr")

# Figure 3: Unified $10,000 Causal S2 Portfolio Equity Curves
pal_p <- c(
  "P0_ML_Only" = "#f43f5e",
  "P1_KProp_Only" = "#38bdf8",
  "P2_Combined_Naive" = "#f59e0b",
  "P3_Combined_S2_Gated" = "#10b981"
)
p3_gg <- ggplot(eq_tbl, aes(x = game_date, y = equity, color = portfolio, linetype = portfolio)) +
  geom_hline(yintercept = B0, linetype = "dotted", color = "#64748b") +
  geom_line(linewidth = 1.1) +
  scale_color_manual(values = pal_p) +
  scale_linetype_manual(values = c("P0_ML_Only"="solid", "P1_KProp_Only"="solid",
                                   "P2_Combined_Naive"="dashed", "P3_Combined_S2_Gated"="dotdash")) +
  labs(
    title = "EXP-091 Gate 3: Locked 2026 H2 Unified $10,000 Causal S2 Portfolio Equity",
    subtitle = sprintf("ADR-023 0.5x fee | ADR-090 Q_max=25 | 5%% game / 50%% daily caps | H1 ML Gate = %s",
                       if (h1_ml_gate_pass) "PASS" else "ABSTAIN"),
    x = "2026 H2 Game Date", y = "Bankroll Equity ($)", color = "Portfolio", linetype = "Portfolio",
    caption = "mlbr EXP-091 | Strictly causal chronological simulation"
  ) + theme_cyber()

p3_ly <- plotly::plot_ly()
for (pf in names(pal_p)) {
  sub <- eq_tbl |> filter(portfolio == pf)
  p3_ly <- p3_ly |> plotly::add_trace(
    data = sub, x = ~game_date, y = ~equity, type = "scatter", mode = "lines",
    name = pf, line = list(color = pal_p[[pf]], width = 2.5),
    text = ~sprintf("%s | %s<br>Equity: $%.0f (DD: %.2f%%)", portfolio, game_date, equity, dd_pct),
    hoverinfo = "text"
  )
}
p3_ly <- p3_ly |> plotly::layout(
  title = list(text = "EXP-091: Unified $10,000 Causal S2 Portfolio Equity (H2 2026)", font = list(color = "#38bdf8")),
  paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
  xaxis = list(title = "2026 H2 Date", gridcolor = "#1e293b"),
  yaxis = list(title = "Equity ($)", gridcolor = "#1e293b")
)
save_4assets(p3_gg, p3_ly, eq_tbl, "fig_91_s2_portfolio_equity")

summary_obj <- list(
  experiment_id = "EXP-091",
  mode = if (is_smoke) "smoke" else "full",
  n_boot = N_BOOT,
  n_games_2026 = nrow(games26),
  n_games_matched_kxmlbgame = nrow(games_matched),
  n_games_complete_quotes = nrow(ml_df),
  n_h1 = nrow(ml_h1),
  n_h2 = nrow(ml_h2),
  alpha_h1_blend = alpha_h1,
  h1_ll_cvap = h1_ll_cvap,
  h1_ll_open = h1_ll_open,
  h1_ml_roi_pct = h1_ml_roi,
  h1_ml_clv_bps = h1_ml_clv,
  h1_ml_gate_pass = h1_ml_gate_pass,
  scoring = scoring_tbl,
  clv_roi = clv_tbl,
  correlations = corr_tbl,
  portfolios = port_tbl,
  elapsed_sec = round(proc.time()[["elapsed"]] - t0, 1)
)
jsonlite::write_json(summary_obj, file.path(out_mod, "exp091_summary.json"),
                     pretty = TRUE, auto_unbox = TRUE)

cat(sprintf("=== EXP-091 COMPLETE in %.1fs ===\n", summary_obj$elapsed_sec))
