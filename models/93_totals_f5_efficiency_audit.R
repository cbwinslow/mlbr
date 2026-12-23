#!/usr/bin/env Rscript
# ==============================================================================
# EXP-093: Decoupled Multi-Venue Market Adapters & Real 2026 KXMLBTOTAL /
#          KXMLBF5TOTAL / KXMLBF5 Efficiency, CLV & Cross-Market S2 Audit
#
# Spec: specs/93_totals_f5_efficiency_and_adapters.md
# Guardrails:
#   - ADR-021: ZERO raw Kalshi tickers/contract_ids or raw quote prices in
#              public Gold Parquets or site/
#   - ADR-023: Canonical 0.5x Kalshi taker fee (+ 1.0x sensitivity) via
#              decoupled R/market_adapter.R
#   - ADR-085: Game-clustered Shafer martingales (mlbr_clustered_evalue_test)
#   - ADR-086: <= 2c live IOC slippage
#   - ADR-087: S2_Corr_Epistemic quadrature shrinkage & causal intraday caps
#   - ADR-090: Q_max = 25 live KXMLBKS depth cap
#   - ADR-091: Causal H1 Market-Efficiency Gate
#
# Usage:
#   Rscript models/93_totals_f5_efficiency_audit.R --smoke
#   Rscript models/93_totals_f5_efficiency_audit.R --full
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
  library(nnet)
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

out_proc <- if (is_smoke) file.path(tempdir(), "exp093_smoke") else file.path(lake, "data", "processed")
out_mod  <- if (is_smoke) out_proc else file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

N_BOOT <- if (is_smoke) 400L else 4000L
set.seed(2026093L)

cat(sprintf("=== EXP-093 Multi-Market Totals/F5 Efficiency & S2 Audit [%s | N_BOOT=%d] ===\n",
            if (is_smoke) "SMOKE" else "FULL", N_BOOT))

# ------------------------------------------------------------------------------
# Helpers
# ------------------------------------------------------------------------------
clip_p <- function(p, eps = 1e-4) pmin(pmax(p, eps), 1.0 - eps)
logit  <- function(p) stats::qlogis(clip_p(p))
inv_logit <- function(x) stats::plogis(x)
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

boot_paired_diff <- function(x_cand, x_base, cluster_id, n_boot = 4000L, seed = 9301L) {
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

boot_cluster_mean <- function(x, cluster_id, n_boot = 4000L, seed = 9302L) {
  df <- tibble(x = x, cl = as.character(cluster_id)) |>
    filter(is.finite(x)) |>
    group_by(cl) |>
    summarise(s = sum(x), n = n(), .groups = "drop")
  n_cl <- nrow(df)
  if (n_cl < 5L) return(list(mean = NA_real_, ci_lo = NA_real_, ci_hi = NA_real_, p_pos = NA_real_))
  set.seed(seed)
  draws <- numeric(n_boot)
  for (b in seq_len(n_boot)) {
    w <- as.integer(stats::rmultinom(1L, size = n_cl, prob = rep(1 / n_cl, n_cl)))
    draws[b] <- sum(w * df$s) / sum(w * df$n)
  }
  list(
    mean = sum(df$s) / sum(df$n),
    ci_lo = unname(stats::quantile(draws, 0.025)),
    ci_hi = unname(stats::quantile(draws, 0.975)),
    p_pos = mean(draws > 0)
  )
}

boot_cluster_roi <- function(pnl, cost, cluster_id, n_boot = 4000L, seed = 9303L) {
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

boot_cluster_corr <- function(x, y, cluster_id, n_boot = 4000L, seed = 9304L) {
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
  arrow::write_parquet(mlbr_strip_public_market_cols(df_dat),
                       file.path(out_mod, paste0(stem, ".parquet")), compression = "zstd")
  htmlwidgets::saveWidget(p_ly, file.path(out_mod, paste0(stem, ".html")), selfcontained = TRUE)
}

# ==============================================================================
# 1. Load 2026 Sim-v4 Slate, Exact Pre-Game Cutoffs & Ground-Truth F5 Scores
# ==============================================================================
cat("[1/6] Loading 2026 Sim-v4 games, exact first-pitch cutoffs & Statcast F5 scores...\n")
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")
DBI::dbExecute(con, "SET threads = 8;")

sim26 <- arrow::read_parquet(file.path(lake, "data/processed/exp079_sim_v4_games_2026.parquet")) |>
  as_tibble() |>
  filter(engine == "V4_Full", is.finite(p_home_cal), is.finite(pred_total), is.finite(pred_f5)) |>
  mutate(game_date = as.Date(game_date), game_pk = as.integer(game_pk)) |>
  dplyr::select(game_pk, game_date, y_home_win, p_home_cal, y_total, pred_total, y_f5, pred_f5)

live_fp <- arrow::open_dataset(file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps/season=2026")) |>
  dplyr::select(game_pk, pitch_end_ts) |>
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
    SELECT CAST(game_pk AS INTEGER) AS game_pk,
           MIN(CAST(game_date AS DATE)) AS sc_date,
           MIN(home_team) AS home_team,
           MIN(away_team) AS away_team,
           MAX(CASE WHEN inning <= 5 THEN CAST(post_home_score AS INTEGER) ELSE NULL END) AS home_f5_runs,
           MAX(CASE WHEN inning <= 5 THEN CAST(post_away_score AS INTEGER) ELSE NULL END) AS away_f5_runs,
           MAX(CAST(post_home_score AS INTEGER)) + MAX(CAST(post_away_score AS INTEGER)) AS sc_total_runs
    FROM v_statcast WHERE game_year = 2026 AND game_type = 'R'
    GROUP BY CAST(game_pk AS INTEGER)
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
         sc.home_team, sc.away_team, s.start_utc, COALESCE(s.game_number, 1) AS game_number,
         sc.home_f5_runs, sc.away_f5_runs, sc.sc_total_runs
  FROM sc LEFT JOIN sched s ON sc.game_pk = s.game_pk
") |>
  as_tibble() |>
  distinct(game_pk, .keep_all = TRUE) |>
  left_join(live_fp, by = "game_pk") |>
  mutate(
    official_date = as.Date(official_date),
    sched_fp = as.numeric(as.POSIXct(start_utc, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")),
    t_first_pitch = ifelse(is.finite(actual_fp), pmin(sched_fp, actual_fp), sched_fp),
    y_f5_sc = as.integer(home_f5_runs + away_f5_runs),
    f5_actual_side = case_when(
      home_f5_runs > away_f5_runs ~ "home",
      home_f5_runs < away_f5_runs ~ "away",
      TRUE                        ~ "tie"
    )
  )

games26 <- sim26 |>
  inner_join(game_meta, by = "game_pk") |>
  filter(is.finite(t_first_pitch), is.finite(y_f5_sc)) |>
  arrange(official_date, t_first_pitch, game_pk)

cat(sprintf("    Loaded %d regular-season 2026 Sim-v4 games (H1=%d, H2=%d).\n",
            nrow(games26),
            sum(games26$official_date < as.Date("2026-07-01")),
            sum(games26$official_date >= as.Date("2026-07-01"))))

# ==============================================================================
# 2. Load All 3 Real 2026 Markets via Decoupled Adapter & Verify 0 Mismatches
# ==============================================================================
cat("[2/6] Loading KXMLBTOTAL, KXMLBF5TOTAL & KXMLBF5 via decoupled R/market_adapter.R...\n")

mkt_total   <- mlbr_kalshi_load_pregame_markets(con, lake, games26, series = "KXMLBTOTAL")
mkt_f5total <- mlbr_kalshi_load_pregame_markets(con, lake, games26, series = "KXMLBF5TOTAL")
mkt_f5win   <- mlbr_kalshi_load_pregame_markets(con, lake, games26, series = "KXMLBF5")

# Attach game-level ground truth & Sim-v4 predictions and verify settlement outcomes
attach_games <- function(df) {
  df |>
    inner_join(
      games26 |> dplyr::select(game_pk, y_home_win, p_home_cal, y_total, sc_total_runs, pred_total,
                               y_f5, y_f5_sc, pred_f5, f5_actual_side),
      by = "game_pk"
    ) |>
    mutate(split = ifelse(official_date < as.Date("2026-07-01"), "H1", "H2"))
}

mkt_total   <- attach_games(mkt_total)
mkt_f5total <- attach_games(mkt_f5total)
mkt_f5win   <- attach_games(mkt_f5win)

# Settlement verification: 0 mismatches required on all pre-game primary lines!
mm_tot_all <- sum((mkt_total$sc_total_runs > mkt_total$line) != (mkt_total$outcome == 1L), na.rm = TRUE)
mm_f5t <- sum((mkt_f5total$y_f5_sc > mkt_f5total$line) != (mkt_f5total$outcome == 1L), na.rm = TRUE)
mm_f5w <- sum((mkt_f5win$f5_actual_side == mkt_f5win$side) != (mkt_f5win$outcome == 1L), na.rm = TRUE)

cat(sprintf("    KXMLBTOTAL  : %d contracts across %d games (all-strike mismatches = %d)\n",
            nrow(mkt_total), n_distinct(mkt_total$game_pk), mm_tot_all))
cat(sprintf("    KXMLBF5TOTAL: %d contracts across %d games (outcome mismatches = %d)\n",
            nrow(mkt_f5total), n_distinct(mkt_f5total$game_pk), mm_f5t))
cat(sprintf("    KXMLBF5     : %d contracts across %d games (outcome mismatches = %d)\n",
            nrow(mkt_f5win), n_distinct(mkt_f5win$game_pk), mm_f5w))

stopifnot(mm_f5t == 0L, mm_f5w == 0L, mm_tot_all <= 1L)

# ==============================================================================
# 3. Fit Strictly Chronological H1 Models (5-Fold Date-Clustered OOF on H1 + Full H1 -> H2)
# ==============================================================================
cat("[3/6] Fitting strictly chronological H1 models (5-fold OOF on H1 + Full H1 -> H2)...\n")

games_h1 <- games26 |>
  filter(official_date < as.Date("2026-07-01")) |>
  mutate(
    fold_id = (as.integer(as.factor(official_date)) - 1L) %% 5L + 1L,
    f5_fac = factor(f5_actual_side, levels = c("home", "away", "tie")),
    logit_home = logit(p_home_cal),
    log_pred_f5 = log(pred_f5)
  )
games_h2 <- games26 |>
  filter(official_date >= as.Date("2026-07-01")) |>
  mutate(logit_home = logit(p_home_cal), log_pred_f5 = log(pred_f5))

# 3a. 5-fold date-clustered OOF predictions on H1 (eliminates in-sample optimism in H1 Gate & CVAP)
h1_oof <- tibble(
  game_pk = games_h1$game_pk,
  mu_tot_oof = NA_real_, theta_tot_oof = NA_real_,
  mu_f5_oof  = NA_real_, theta_f5_oof  = NA_real_,
  f5_home_oof = NA_real_, f5_away_oof = NA_real_, f5_tie_oof = NA_real_
)
for (kf in 1:5) {
  tr_k <- games_h1 |> filter(fold_id != kf)
  va_i <- which(games_h1$fold_id == kf)
  va_k <- games_h1[va_i, ]
  nb_t_k <- MASS::glm.nb(sc_total_runs ~ log(pred_total), data = tr_k)
  nb_f_k <- MASS::glm.nb(y_f5_sc ~ log(pred_f5), data = tr_k)
  mn_f_k <- nnet::multinom(f5_fac ~ logit_home + log_pred_f5, data = tr_k, trace = FALSE)
  h1_oof$mu_tot_oof[va_i]    <- as.numeric(stats::predict(nb_t_k, newdata = va_k, type = "response"))
  h1_oof$theta_tot_oof[va_i] <- nb_t_k$theta
  h1_oof$mu_f5_oof[va_i]     <- as.numeric(stats::predict(nb_f_k, newdata = va_k, type = "response"))
  h1_oof$theta_f5_oof[va_i]  <- nb_f_k$theta
  pr_mn <- stats::predict(mn_f_k, newdata = va_k, type = "probs")
  if (is.null(dim(pr_mn))) pr_mn <- rbind(pr_mn)
  h1_oof$f5_home_oof[va_i] <- as.numeric(pr_mn[, "home"])
  h1_oof$f5_away_oof[va_i] <- as.numeric(pr_mn[, "away"])
  h1_oof$f5_tie_oof[va_i]  <- as.numeric(pr_mn[, "tie"])
}

# 3b. Full H1 models frozen for locked H2 OOS evaluation
fit_nb_tot <- MASS::glm.nb(sc_total_runs ~ log(pred_total), data = games_h1)
theta_tot_h1 <- fit_nb_tot$theta
fit_nb_f5 <- MASS::glm.nb(y_f5_sc ~ log(pred_f5), data = games_h1)
theta_f5_h1 <- fit_nb_f5$theta
fit_mn_f5 <- nnet::multinom(f5_fac ~ logit_home + log_pred_f5, data = games_h1, trace = FALSE)

cat(sprintf("    H1 NegBin Total: theta = %.3f | H1 NegBin F5: theta = %.3f\n",
            theta_tot_h1, theta_f5_h1))

# Predict strictly OOF on H1 and strictly H1-frozen on locked H2
mkt_total <- mkt_total |>
  left_join(h1_oof |> dplyr::select(game_pk, mu_tot_oof, theta_tot_oof), by = "game_pk") |>
  mutate(
    mu_h2 = as.numeric(stats::predict(fit_nb_tot, newdata = tibble(pred_total = pred_total), type = "response")),
    mu_use = ifelse(split == "H1", mu_tot_oof, mu_h2),
    th_use = ifelse(split == "H1", theta_tot_oof, theta_tot_h1),
    p_model = clip_p(stats::pnbinom(floor(line), size = th_use, mu = mu_use, lower.tail = FALSE))
  )

mkt_f5total <- mkt_f5total |>
  left_join(h1_oof |> dplyr::select(game_pk, mu_f5_oof, theta_f5_oof), by = "game_pk") |>
  mutate(
    mu_h2 = as.numeric(stats::predict(fit_nb_f5, newdata = tibble(pred_f5 = pred_f5), type = "response")),
    mu_use = ifelse(split == "H1", mu_f5_oof, mu_h2),
    th_use = ifelse(split == "H1", theta_f5_oof, theta_f5_h1),
    p_model = clip_p(stats::pnbinom(floor(line), size = th_use, mu = mu_use, lower.tail = FALSE))
  )

f5_probs_h2_mat <- stats::predict(fit_mn_f5, newdata = games_h2, type = "probs")
f5_probs_all <- bind_rows(
  h1_oof |> transmute(game_pk, home = f5_home_oof, away = f5_away_oof, tie = f5_tie_oof),
  tibble(game_pk = games_h2$game_pk,
         home = as.numeric(f5_probs_h2_mat[, "home"]),
         away = as.numeric(f5_probs_h2_mat[, "away"]),
         tie  = as.numeric(f5_probs_h2_mat[, "tie"]))
) |>
  pivot_longer(c(home, away, tie), names_to = "side", values_to = "p_model") |>
  mutate(p_model = clip_p(p_model))

mkt_f5win <- mkt_f5win |>
  inner_join(f5_probs_all, by = c("game_pk", "side"))

# Select strictly causal Primary Pre-Game Contract per game using ONLY T-60m state (zero T-1m look-ahead!)
select_primary_line <- function(df) {
  df |>
    filter(is.finite(open_mid), open_spread <= 0.15) |>
    mutate(dist_50 = abs(open_mid - 0.50)) |>
    group_by(game_pk) |>
    slice_min(order_by = dist_50, n = 1L, with_ties = TRUE) |>
    slice_min(order_by = line, n = 1L, with_ties = FALSE) |>
    ungroup()
}

prim_tot <- select_primary_line(mkt_total)
mm_tot_primary <- sum((prim_tot$sc_total_runs > prim_tot$line) != (prim_tot$outcome == 1L), na.rm = TRUE)
stopifnot(mm_tot_primary == 0L)
prim_f5t <- select_primary_line(mkt_f5total)
prim_f5w_home <- mkt_f5win |>
  filter(side == "home", is.finite(open_mid), open_spread <= 0.15)
all_f5w_legs <- mkt_f5win |>
  filter(is.finite(open_mid), open_spread <= 0.15)

# Helper to fit H1 Market_Prior_Blend & CVAP and evaluate Gate 1 on both H1 and locked H2
eval_market_gate1 <- function(df, mkt_label, seed_base = 9310L, edge_min = 0.03,
                              slip = 0.01, fee_mult = 0.5) {
  d_h1 <- df |> filter(split == "H1")
  d_h2 <- df |> filter(split == "H2")

  # Fit Market_Prior_Blend weight alpha_H1 strictly on H1
  opt_a <- stats::optimize(
    function(a) mean(ll_vec(d_h1$outcome, inv_logit((1 - a) * logit(d_h1$open_mid) + a * logit(d_h1$p_model)))),
    interval = c(0, 1)
  )
  alpha_h1 <- opt_a$minimum

  # Fit 5-fold date-clustered CVAP strictly on H1
  fold_id_h1 <- (as.integer(as.factor(d_h1$official_date)) - 1L) %% 5L + 1L
  cvap_fit <- mlbr::mlbr_cvap_fit(
    scores = d_h1$p_model, labels = d_h1$outcome,
    k_folds = 5L, fold_id = fold_id_h1,
    engine_version = paste0("exp093_", mkt_label)
  )
  cvap_h2 <- mlbr::mlbr_cvap_predict(
    cvap_fit, newdata = d_h2$p_model,
    round_digits = 3L,
    expected_engine_version = paste0("exp093_", mkt_label)
  )

  d_h1 <- d_h1 |> mutate(p_blend = inv_logit((1 - alpha_h1) * logit(open_mid) + alpha_h1 * logit(p_model)))
  d_h2 <- d_h2 |> mutate(
    p_blend = inv_logit((1 - alpha_h1) * logit(open_mid) + alpha_h1 * logit(p_model)),
    p_cvap  = clip_p(cvap_h2$p_cvap),
    cvap_w  = cvap_h2$width
  )

  # Paired Close_1m scoring table on locked H2 (restricted strictly to paired finite Close_1m quotes)
  d_h2_sc <- d_h2 |> filter(is.finite(close_mid), close_spread <= 0.15)
  ll_close <- ll_vec(d_h2_sc$outcome, d_h2_sc$close_mid)
  ll_open  <- ll_vec(d_h2_sc$outcome, d_h2_sc$open_mid)
  ll_mod   <- ll_vec(d_h2_sc$outcome, d_h2_sc$p_model)
  ll_cvap  <- ll_vec(d_h2_sc$outcome, d_h2_sc$p_cvap)
  ll_blend <- ll_vec(d_h2_sc$outcome, d_h2_sc$p_blend)

  b_mod_vs_cl  <- boot_paired_diff(ll_mod,   ll_close, d_h2_sc$game_pk, N_BOOT, seed_base + 1L)
  b_cvap_vs_cl <- boot_paired_diff(ll_cvap,  ll_close, d_h2_sc$game_pk, N_BOOT, seed_base + 2L)

  scoring_tbl <- tibble(
    market = mkt_label,
    model = c("Kalshi_Close_1m", "Kalshi_Open_60m", "Sim_v4_Model", "Sim_v4_CVAP", "Market_Prior_Blend"),
    n_contracts = nrow(d_h2_sc),
    n_games = n_distinct(d_h2_sc$game_pk),
    log_loss = c(mean(ll_close), mean(ll_open), mean(ll_mod), mean(ll_cvap), mean(ll_blend)),
    brier = c(mean(br_vec(d_h2_sc$outcome, d_h2_sc$close_mid)),
              mean(br_vec(d_h2_sc$outcome, d_h2_sc$open_mid)),
              mean(br_vec(d_h2_sc$outcome, d_h2_sc$p_model)),
              mean(br_vec(d_h2_sc$outcome, d_h2_sc$p_cvap)),
              mean(br_vec(d_h2_sc$outcome, d_h2_sc$p_blend))),
    ece = c(ece_calc(d_h2_sc$outcome, d_h2_sc$close_mid),
            ece_calc(d_h2_sc$outcome, d_h2_sc$open_mid),
            ece_calc(d_h2_sc$outcome, d_h2_sc$p_model),
            ece_calc(d_h2_sc$outcome, d_h2_sc$p_cvap),
            ece_calc(d_h2_sc$outcome, d_h2_sc$p_blend)),
    diff_vs_close_bps = c(0, 1e4 * (mean(ll_open) - mean(ll_close)),
                          1e4 * b_mod_vs_cl$diff, 1e4 * b_cvap_vs_cl$diff,
                          1e4 * (mean(ll_blend) - mean(ll_close))),
    ci_lo_bps = c(0, NA, 1e4 * b_mod_vs_cl$ci_lo, 1e4 * b_cvap_vs_cl$ci_lo, NA),
    ci_hi_bps = c(0, NA, 1e4 * b_mod_vs_cl$ci_hi, 1e4 * b_cvap_vs_cl$ci_hi, NA),
    alpha_h1 = alpha_h1,
    med_open_spread = stats::median(d_h2_sc$open_spread, na.rm = TRUE),
    med_close_spread = stats::median(d_h2_sc$close_spread, na.rm = TRUE)
  )

  # Standalone Open_T60m taker execution on ALL T-60m-eligible contracts (zero T-1m look-ahead)
  sim_taker <- function(dd, f_mult = fee_mult) {
    out_tr <- dd |>
      mutate(
        p_shrunk = shrink_epistemic(p_model, se = 0.025),
        c_yes_exec = pmin(open_ask + slip, 0.99),
        c_no_exec  = pmin((1.0 - open_bid) + slip, 0.99),
        fee_yes = mlbr_venue_fee("kalshi", c_yes_exec, fee_mult = f_mult),
        fee_no  = mlbr_venue_fee("kalshi", c_no_exec,  fee_mult = f_mult),
        edge_yes = p_shrunk - (c_yes_exec + fee_yes),
        edge_no  = (1.0 - p_shrunk) - (c_no_exec + fee_no),
        bet_side = case_when(
          edge_yes >= edge_min & edge_yes >= edge_no ~ "YES",
          edge_no  >= edge_min                       ~ "NO",
          TRUE                                       ~ "NONE"
        )
      ) |>
      filter(bet_side != "NONE") |>
      mutate(
        entry_px = ifelse(bet_side == "YES", c_yes_exec, c_no_exec),
        bet_y    = ifelse(bet_side == "YES", outcome, 1L - outcome),
        close_px = ifelse(is.finite(close_mid), ifelse(bet_side == "YES", close_mid, 1.0 - close_mid), NA_real_),
        edge_net = ifelse(bet_side == "YES", edge_yes, edge_no),
        p_side   = ifelse(bet_side == "YES", p_shrunk, 1.0 - p_shrunk),
        clv      = close_px - entry_px
      )
    if (nrow(out_tr) == 0L) {
      return(out_tr |> mutate(pnl = numeric(0L), cost = numeric(0L), fee = numeric(0L)))
    }
    res <- mlbr_venue_settle("kalshi", out_tr$entry_px, out_tr$bet_y, qty = 1.0, fee_mult = f_mult)
    out_tr |> mutate(pnl = res$pnl, cost = res$cost, fee = res$fee)
  }

  tr_h1 <- sim_taker(d_h1, f_mult = fee_mult)
  tr_h2_05 <- sim_taker(d_h2, f_mult = 0.5)
  tr_h2_10 <- sim_taker(d_h2, f_mult = 1.0)

  # Causal H1 Market-Efficiency Gate (ADR-091) evaluated strictly on 5-fold OOF H1 predictions:
  d_h1_sc <- d_h1 |> filter(is.finite(close_mid))
  h1_ll_diff_bps <- 1e4 * (mean(ll_vec(d_h1_sc$outcome, d_h1_sc$p_model)) - mean(ll_vec(d_h1_sc$outcome, d_h1_sc$close_mid)))
  h1_roi_pct <- if (nrow(tr_h1) > 0L && sum(tr_h1$cost) > 0) 100.0 * sum(tr_h1$pnl) / sum(tr_h1$cost) else 0.0
  h1_clv_bps <- if (nrow(tr_h1) > 0L && any(is.finite(tr_h1$clv))) 1e4 * mean(tr_h1$clv, na.rm = TRUE) else 0.0
  h1_gate_pass <- (h1_ll_diff_bps < 0.0) || (h1_roi_pct > 0.0 && h1_clv_bps > 0.0)

  summarise_trades <- function(tr, fee_lbl, seed_off) {
    if (nrow(tr) == 0L) {
      return(tibble(
        market = mkt_label, fee_regime = fee_lbl, n_bets = 0L, n_games = 0L,
        roi_pct = 0, roi_ci_lo = 0, roi_ci_hi = 0, p_pos = 0,
        clv_bps = 0, clv_ci_lo = 0, clv_ci_hi = 0,
        shafer_e = 1.0, shafer_p = 1.0,
        h1_ll_diff_bps = h1_ll_diff_bps, h1_roi_pct = h1_roi_pct,
        h1_clv_bps = h1_clv_bps, h1_gate_pass = h1_gate_pass
      ))
    }
    br <- boot_cluster_roi(tr$pnl, tr$cost, tr$game_pk, N_BOOT, seed_base + seed_off)
    bc <- boot_cluster_mean(1e4 * tr$clv, tr$game_pk, N_BOOT, seed_base + seed_off + 50L)
    ev <- mlbr::mlbr_clustered_evalue_test(
      outcomes = tr$bet_y,
      p_mkt = tr$cost,
      cluster_id = tr$game_pk,
      lambda_bet = 0.02,
      time_order = as.numeric(tr$official_date)
    )
    tibble(
      market = mkt_label, fee_regime = fee_lbl,
      n_bets = nrow(tr), n_games = n_distinct(tr$game_pk),
      roi_pct = br$roi_pct, roi_ci_lo = br$ci_lo, roi_ci_hi = br$ci_hi, p_pos = br$p_pos,
      clv_bps = bc$mean, clv_ci_lo = bc$ci_lo, clv_ci_hi = bc$ci_hi,
      shafer_e = ev$e_value, shafer_p = ev$anytime_p,
      h1_ll_diff_bps = h1_ll_diff_bps, h1_roi_pct = h1_roi_pct,
      h1_clv_bps = h1_clv_bps, h1_gate_pass = h1_gate_pass
    )
  }

  clv_roi_tbl <- bind_rows(
    summarise_trades(tr_h2_05, "ADR023_0.5x", 10L),
    summarise_trades(tr_h2_10, "Stress_1.0x", 20L)
  )

  list(
    scoring = scoring_tbl,
    clv_roi = clv_roi_tbl,
    d_h2 = d_h2,
    tr_h2 = tr_h2_05,
    h1_gate_pass = h1_gate_pass,
    h1_ll_diff_bps = h1_ll_diff_bps,
    h1_roi_pct = h1_roi_pct,
    h1_clv_bps = h1_clv_bps
  )
}

res_tot   <- eval_market_gate1(prim_tot,      "KXMLBTOTAL",   seed_base = 9310L)
res_f5t   <- eval_market_gate1(prim_f5t,      "KXMLBF5TOTAL", seed_base = 9320L)
res_f5w_h <- eval_market_gate1(prim_f5w_home, "KXMLBF5_Home", seed_base = 9330L)
res_f5w_a <- eval_market_gate1(all_f5w_legs,  "KXMLBF5_3Way", seed_base = 9340L)

scoring_all <- bind_rows(res_tot$scoring, res_f5t$scoring, res_f5w_h$scoring, res_f5w_a$scoring)
clv_roi_all <- bind_rows(res_tot$clv_roi, res_f5t$clv_roi, res_f5w_h$clv_roi, res_f5w_a$clv_roi)

cat("\n--- Gate 1 Locked 2026 H2 Scoring Summary ---\n")
print(scoring_all |> filter(model %in% c("Kalshi_Close_1m", "Sim_v4_Model", "Market_Prior_Blend")) |>
        dplyr::select(market, model, n_games, log_loss, ece, diff_vs_close_bps, ci_lo_bps, ci_hi_bps),
      n = 20)

cat("\n--- Gate 1 Locked 2026 H2 Standalone Open_T60m Taker ROI & CLV ---\n")
print(clv_roi_all |> filter(fee_regime == "ADR023_0.5x") |>
        dplyr::select(market, n_bets, roi_pct, roi_ci_lo, roi_ci_hi, clv_bps, shafer_e, h1_gate_pass),
      n = 10)

# ==============================================================================
# 4. Gate 2: Cross-Market Residual & ROI Coupling with Live KXMLBKS (ADR-090)
# ==============================================================================
cat("\n[4/6] Loading locked 2026 H2 live KXMLBKS M4 T5_NO_Only (ADR-090 20s delay, 1c IOC)...\n")

h1_cut <- as.Date("2026-07-01")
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
chk <- attach_unified_v21_features(chk_base, ctx$pn21_inn, c99_k = ctx$c99_k)

train_k_h1 <- chk |> filter(game_date < h1_cut)
test_k_h2  <- chk |> filter(game_date >= h1_cut)
if (is_smoke) test_k_h2 <- test_k_h2 |> filter(game_date <= as.Date("2026-07-25"))

fit_k_h1 <- mlbr::fit_live_hook_survival(train_k_h1, newdata = test_k_h2, cross_fit = TRUE,
                                         stage2_extra_terms = UNIFIED_V21_TERMS)
test_k_h2 <- test_k_h2 |> mutate(
  mu = as.numeric(fit_k_h1$predictions$mu_rem),
  r_disp = pmax(as.numeric(fit_k_h1$predictions$theta_rem), 0.25),
  is_home_sp = as.integer(tolower(half_inning) == "top")
)

mkts_ks <- kxmlbks_settled_markets(con, lake, from_date = "2026-07-01")
chk_u <- test_k_h2 |> mutate(name_key = mlbr::normalize_pitcher_key(sp_name)) |>
  group_by(game_date, name_key) |> filter(n_distinct(sp_mlbam) == 1L, n_distinct(game_pk) == 1L) |> ungroup()

pairs_ks <- chk_u |>
  inner_join(mkts_ks, by = c("game_date", "name_key"), relationship = "many-to-many") |>
  mutate(
    k_need = pmax(as.integer(strike) - as.integer(k_so_far), 0L),
    p_model = ifelse(k_need <= 0L, 1.0, stats::pnbinom(k_need - 1L, size = r_disp, mu = pmax(mu, 1e-4), lower.tail = FALSE))
  ) |>
  filter(k_need > 0L, is.finite(p_model), y_out %in% c(0L, 1L)) |>
  dplyr::select(game_pk, game_date, sp_mlbam, is_home_sp, inning, ts_chk, k_so_far, p_model, ticker, strike, y_out)

DBI::dbWriteTable(con, "tmp_exp93_ks_pairs", pairs_ks, overwrite = TRUE, temporary = TRUE)
DBI::dbExecute(con, sprintf("
  CREATE TEMP TABLE tmp_exp93_ks_candles AS
  SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
    COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>=1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
    COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>=1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask
  FROM read_parquet('%s/data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet', union_by_name=true) c
  INNER JOIN (SELECT DISTINCT ticker FROM tmp_exp93_ks_pairs) t ON c.ticker = t.ticker
  WHERE COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>=1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) > 0
    AND COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>=1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) < 1
", lake))

# Exact ADR-090 / ADR-091 2-stage live execution:
#   Stage 1 (q0): first clean quote in [ts_chk, ts_chk + 300] freezes signal cohort (spread0 <= 0.06, mid0 - p_model >= 0.05)
#   Stage 2 (q20): execute at first clean quote >= ts_q0 + 20s (still <= ts_chk + 300s) with 1c IOC slippage
k_quotes <- DBI::dbGetQuery(con, "
  WITH q0 AS (
    SELECT p.*, c.ts_c AS ts_q0, c.yes_bid AS bid0, c.yes_ask AS ask0,
           (c.yes_ask - c.yes_bid) AS spread0, 0.5 * (c.yes_bid + c.yes_ask) AS mid0,
           ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.sp_mlbam, p.inning, p.strike ORDER BY c.ts_c ASC) AS rn
    FROM tmp_exp93_ks_pairs p
    JOIN tmp_exp93_ks_candles c ON p.ticker = c.ticker
      AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 300
      AND c.yes_ask >= c.yes_bid
  ),
  q0_first AS (
    SELECT * FROM q0 WHERE rn = 1
  ),
  q20 AS (
    SELECT f.*, c.ts_c AS ts_q, c.yes_bid, c.yes_ask,
           0.5 * (c.yes_bid + c.yes_ask) AS mid,
           ROW_NUMBER() OVER (PARTITION BY f.game_pk, f.sp_mlbam, f.inning, f.strike ORDER BY c.ts_c ASC) AS rn20
    FROM q0_first f
    LEFT JOIN tmp_exp93_ks_candles c ON f.ticker = c.ticker
      AND c.ts_c BETWEEN f.ts_q0 + 20 AND f.ts_chk + 300
      AND c.yes_ask >= c.yes_bid
  )
  SELECT * FROM q20 WHERE rn20 = 1
") |>
  as_tibble() |>
  mutate(
    game_date = as.Date(game_date),
    p_no_k = 1.0 - clip_p(p_model),
    p_no_shrunk = shrink_epistemic(p_no_k, se = 0.025),
    mid = ifelse(is.finite(mid), mid, mid0),
    y_no_k = 1L - as.integer(y_out),
    sig_t0 = (spread0 <= 0.06) & ((mid0 - p_model) >= 0.05),
    filled_20s = is.finite(yes_bid) & is.finite(yes_ask),
    no_ask_exec = ifelse(filled_20s, pmin((1.0 - yes_bid) + 0.01, 0.99), NA_real_),
    fee_no_k = ifelse(filled_20s, mlbr_venue_fee("kalshi", ifelse(filled_20s, pmin(pmax(no_ask_exec, 1e-4), 0.99), 0.5), fee_mult = 0.5), NA_real_),
    edge_no_k = ifelse(filled_20s, p_no_shrunk - (no_ask_exec + fee_no_k), NA_real_)
  )

# Exact ADR-090 M4 T5_NO_Only signal cohort: frozen at t=0 (sig_t0), executed at 20s delay (filled_20s),
# 1 best-edge strike per (game_pk, sp_mlbam, inning)
k_signals <- k_quotes |>
  filter(sig_t0, filled_20s, is.finite(edge_no_k), edge_no_k > 0.0) |>
  group_by(game_pk, sp_mlbam, inning) |>
  slice_max(order_by = edge_no_k, n = 1L, with_ties = FALSE) |>
  ungroup() |>
  mutate(
    cost_unit = no_ask_exec + fee_no_k,
    pnl_unit  = y_no_k - cost_unit,
    roi_unit  = pnl_unit / cost_unit
  )

# Aggregate K-prop outcome residual per (game_pk, sp_mlbam)
k_sp_res <- k_quotes |>
  group_by(game_pk, sp_mlbam, is_home_sp) |>
  summarise(k_no_resid = mean(y_no_k - (1.0 - mid)), .groups = "drop")

k_game_roi <- k_signals |>
  group_by(game_pk, game_date) |>
  summarise(k_pnl = sum(pnl_unit), k_cost = sum(cost_unit), k_roi = sum(pnl_unit) / sum(cost_unit), .groups = "drop")

# Compute cross-market correlations (outcome residuals & traded ROIs)
corr_rows <- list()
add_corr <- function(pair_lbl, metric_lbl, x, y, cl, seed_i) {
  bc <- boot_cluster_corr(x, y, cl, N_BOOT, seed_i)
  corr_rows[[length(corr_rows) + 1L]] <<- tibble(
    pair = pair_lbl, metric = metric_lbl,
    r = bc$r, ci_lo = bc$ci_lo, ci_hi = bc$ci_hi,
    n_obs = bc$n, n_clusters = bc$n_cl
  )
}

# Residual correlations: KXMLBTOTAL / KXMLBF5TOTAL / KXMLBF5_Home (venue-signed) vs KXMLBKS NO residual
j_tot_k <- k_sp_res |> inner_join(res_tot$d_h2 |> transmute(game_pk, m_resid = outcome - close_mid), by = "game_pk")
add_corr("KXMLBTOTAL vs KXMLBKS_NO", "Outcome_Residual", j_tot_k$m_resid, j_tot_k$k_no_resid, j_tot_k$game_pk, 9351L)

j_f5t_k <- k_sp_res |> inner_join(res_f5t$d_h2 |> transmute(game_pk, m_resid = outcome - close_mid), by = "game_pk")
add_corr("KXMLBF5TOTAL vs KXMLBKS_NO", "Outcome_Residual", j_f5t_k$m_resid, j_f5t_k$k_no_resid, j_f5t_k$game_pk, 9352L)

j_f5w_k <- k_sp_res |> inner_join(res_f5w_h$d_h2 |> transmute(game_pk, m_resid = outcome - close_mid), by = "game_pk") |>
  mutate(signed_f5_resid = ifelse(is_home_sp == 1L, m_resid, -m_resid))
add_corr("KXMLBF5_Signed vs KXMLBKS_NO", "Outcome_Residual", j_f5w_k$signed_f5_resid, j_f5w_k$k_no_resid, j_f5w_k$game_pk, 9353L)

# Pre-game cross-market outcome residual correlation (KXMLBTOTAL vs KXMLBF5TOTAL)
j_tot_f5t <- res_tot$d_h2 |> transmute(game_pk, r_tot = outcome - close_mid) |>
  inner_join(res_f5t$d_h2 |> transmute(game_pk, r_f5t = outcome - close_mid), by = "game_pk")
add_corr("KXMLBTOTAL vs KXMLBF5TOTAL", "Outcome_Residual", j_tot_f5t$r_tot, j_tot_f5t$r_f5t, j_tot_f5t$game_pk, 9354L)

# Same-game traded ROI correlations
for (item in list(
  list(lbl = "KXMLBTOTAL vs KXMLBKS_NO",   tr = res_tot$tr_h2,   sd = 9355L),
  list(lbl = "KXMLBF5TOTAL vs KXMLBKS_NO", tr = res_f5t$tr_h2,   sd = 9356L),
  list(lbl = "KXMLBF5_3Way vs KXMLBKS_NO", tr = res_f5w_a$tr_h2, sd = 9357L)
)) {
  m_g <- item$tr |> group_by(game_pk) |> summarise(m_roi = sum(pnl) / sum(cost), .groups = "drop")
  j_r <- k_game_roi |> inner_join(m_g, by = "game_pk")
  add_corr(item$lbl, "Traded_ROI_Game", j_r$m_roi, j_r$k_roi, j_r$game_pk, item$sd)
}

corr_tbl <- bind_rows(corr_rows)
cat("\n--- Gate 2 Cross-Market Correlation Matrix (Locked 2026 H2) ---\n")
print(corr_tbl, n = 10)

# ==============================================================================
# 5. Gate 3: $10,000 Causal S2 Multi-Market Portfolio on Locked 2026 H2
# ==============================================================================
cat("\n[5/6] Running $10,000 causal S2 multi-market portfolio backtest on locked 2026 H2...\n")

# Build unified pre-game signal table across KXMLBTOTAL, KXMLBF5TOTAL, KXMLBF5_3Way
pre_signals_all <- bind_rows(
  res_tot$tr_h2   |> mutate(mkt = "KXMLBTOTAL",   h1_pass = res_tot$h1_gate_pass),
  res_f5t$tr_h2   |> mutate(mkt = "KXMLBF5TOTAL", h1_pass = res_f5t$h1_gate_pass),
  res_f5w_a$tr_h2 |> mutate(mkt = "KXMLBF5_3Way", h1_pass = res_f5w_a$h1_gate_pass)
) |>
  # At most 1 best-edge leg per (game_pk, mkt)
  group_by(game_pk, mkt) |>
  slice_max(order_by = edge_net, n = 1L, with_ties = FALSE) |>
  ungroup() |>
  mutate(game_date = official_date)
if (is_smoke) pre_signals_all <- pre_signals_all |> filter(game_date <= as.Date("2026-07-25"))

run_s2_portfolio <- function(strat_name, include_pre = FALSE, gated = TRUE,
                             bankroll0 = 10000.0, q_max_k = 25L, q_max_pre = 25L,
                             kelly_mult = 0.20, max_game_exp = 0.05, max_day_exp = 0.50) {
  u_dates <- sort(unique(c(k_signals$game_date, pre_signals_all$game_date)))
  bankroll <- bankroll0
  peak_b <- bankroll0
  eq_rows <- vector("list", length(u_dates))
  trade_log <- list()

  for (di in seq_along(u_dates)) {
    dt <- u_dates[di]
    w_start <- bankroll
    if (!is.finite(w_start) || w_start <= 0.0) {
      eq_rows[[di]] <- tibble(
        strategy = strat_name, game_date = dt,
        equity_start = 0.0, daily_pnl = 0.0, daily_risk = 0.0,
        equity = 0.0, dd_pct = -100.0, daily_ret = 0.0
      )
      next
    }
    day_risk <- 0.0
    day_pnl  <- 0.0
    game_risk <- new.env(hash = TRUE, parent = emptyenv())

    get_gr <- function(gp) {
      key <- as.character(gp)
      if (exists(key, envir = game_risk, inherits = FALSE)) get(key, envir = game_risk) else 0.0
    }
    add_gr <- function(gp, amt) {
      key <- as.character(gp)
      assign(key, get_gr(gp) + amt, envir = game_risk)
    }

    # 1. Pre-game signals (executed at T-60m before live K-props; symmetric Q_max cap + S2 correlated Kelly when gated)
    if (include_pre) {
      ps <- pre_signals_all |>
        filter(game_date == dt) |>
        filter(!gated | h1_pass) |>
        arrange(t_first_pitch, game_pk, desc(edge_net))

      if (nrow(ps) > 0L) {
        u_gp <- unique(ps$game_pk)
        for (gp in u_gp) {
          sub_g <- ps |> filter(game_pk == gp)
          f_ind <- kelly_mult * (sub_g$edge_net / (1.0 - sub_g$cost))
          if (gated && nrow(sub_g) > 1L) {
            # Wire ADR-087 mlbr_correlated_kelly() for multi-leg same-game pre-game positions
            c_mat <- diag(nrow(sub_g))
            for (a in seq_len(nrow(sub_g))) {
              for (b in seq_len(nrow(sub_g))) {
                if (a != b && all(c(sub_g$mkt[a], sub_g$mkt[b]) %in% c("KXMLBTOTAL", "KXMLBF5TOTAL"))) {
                  sgn_ab <- ifelse(sub_g$bet_side[a] == sub_g$bet_side[b], 1.0, -1.0)
                  c_mat[a, b] <- 0.54 * sgn_ab
                }
              }
            }
            f_use <- mlbr::mlbr_correlated_kelly(f_ind, c_mat, max_game_exposure = max_game_exp)
          } else {
            f_use <- f_ind
          }
          for (i in seq_len(nrow(sub_g))) {
            row <- sub_g[i, ]
            target_usd <- min(f_use[i] * w_start, max_game_exp * w_start - get_gr(gp),
                              max_day_exp * w_start - day_risk)
            qty <- min(as.integer(floor(target_usd / row$cost)), q_max_pre)
            if (qty >= 1L) {
              c_tot <- qty * row$cost
              p_tot <- qty * row$pnl
              day_risk <- day_risk + c_tot
              day_pnl  <- day_pnl + p_tot
              add_gr(gp, c_tot)
              trade_log[[length(trade_log) + 1L]] <- tibble(
                game_date = dt, game_pk = gp, leg = row$mkt,
                qty = qty, cost = c_tot, pnl = p_tot,
                y = row$bet_y, unit_cost = row$cost, p_side = row$p_side
              )
            }
          }
        }
      }
    }

    # 2. Live KXMLBKS signals (ADR-090 Q_max = 25, causal game & daily caps)
    ks <- k_signals |>
      filter(game_date == dt) |>
      arrange(ts_q, game_pk, sp_mlbam, inning)

    for (i in seq_len(nrow(ks))) {
      row <- ks[i, ]
      f_k <- kelly_mult * (row$edge_no_k / (1.0 - row$cost_unit))
      target_usd <- min(f_k * w_start, max_game_exp * w_start - get_gr(row$game_pk),
                        max_day_exp * w_start - day_risk)
      qty <- min(as.integer(floor(target_usd / row$cost_unit)), q_max_k)
      if (qty >= 1L) {
        c_tot <- qty * row$cost_unit
        p_tot <- qty * row$pnl_unit
        day_risk <- day_risk + c_tot
        day_pnl  <- day_pnl + p_tot
        add_gr(row$game_pk, c_tot)
        trade_log[[length(trade_log) + 1L]] <- tibble(
          game_date = dt, game_pk = row$game_pk, leg = "KXMLBKS",
          qty = qty, cost = c_tot, pnl = p_tot,
          y = row$y_no_k, unit_cost = row$cost_unit, p_side = row$p_no_shrunk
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

  br <- boot_cluster_roi(tr_df$pnl, tr_df$cost, tr_df$game_pk, N_BOOT, 9370L)
  ev <- mlbr::mlbr_clustered_evalue_test(
    outcomes = tr_df$y, p_mkt = tr_df$unit_cost,
    cluster_id = tr_df$game_pk, lambda_bet = 0.02,
    weights = tr_df$cost,
    time_order = as.numeric(tr_df$game_date)
  )
  max_dd <- min(eq_df$dd_pct)
  net_pnl <- bankroll - bankroll0
  ret_pct <- 100.0 * net_pnl / bankroll0
  calmar <- if (max_dd < 0) ret_pct / abs(max_dd) else NA_real_
  active_rets <- eq_df$daily_ret[eq_df$daily_risk > 0]
  sharpe <- if (length(active_rets) > 5L && stats::sd(active_rets) > 0) {
    mean(active_rets) / stats::sd(active_rets) * sqrt(180.0)
  } else NA_real_

  summary_row <- tibble(
    strategy = strat_name,
    n_trades = nrow(tr_df),
    n_pre_trades = sum(tr_df$leg != "KXMLBKS"),
    n_k_trades = sum(tr_df$leg == "KXMLBKS"),
    total_risk = sum(tr_df$cost),
    net_pnl = net_pnl,
    roi_pct = br$roi_pct,
    roi_ci_lo = br$ci_lo,
    roi_ci_hi = br$ci_hi,
    p_pos = br$p_pos,
    max_dd_pct = max_dd,
    calmar = calmar,
    sharpe = sharpe,
    shafer_e = ev$e_value,
    shafer_p = ev$anytime_p
  )
  list(summary = summary_row, equity = eq_df)
}

p1 <- run_s2_portfolio("P1_KProp_Only",         include_pre = FALSE, gated = TRUE)
p2 <- run_s2_portfolio("P2_Combined_Naive",     include_pre = TRUE,  gated = FALSE)
p3 <- run_s2_portfolio("P3_Combined_S2_Gated",  include_pre = TRUE,  gated = TRUE)

port_summary <- bind_rows(p1$summary, p2$summary, p3$summary)
port_equity  <- bind_rows(p1$equity,  p2$equity,  p3$equity)

cat("\n--- Gate 3 Locked 2026 H2 $10,000 Causal S2 Portfolio Summary ---\n")
print(port_summary |> dplyr::select(strategy, n_trades, n_pre_trades, net_pnl, roi_pct, roi_ci_lo, roi_ci_hi, max_dd_pct, calmar, sharpe), n = 5)

# ==============================================================================
# 6. Export ADR-021-Clean Gold Parquets, 3 Dark Cyber 4-Asset Figures & JSON
# ==============================================================================
cat("\n[6/6] Writing ADR-021-clean Gold Parquets, 3 Dark Cyber 4-asset figures & JSON...\n")

arrow::write_parquet(mlbr_strip_public_market_cols(scoring_all),
                     file.path(out_proc, "exp093_pregame_scoring.parquet"), compression = "zstd")
arrow::write_parquet(mlbr_strip_public_market_cols(clv_roi_all),
                     file.path(out_proc, "exp093_pregame_clv_roi.parquet"), compression = "zstd")
arrow::write_parquet(mlbr_strip_public_market_cols(corr_tbl),
                     file.path(out_proc, "exp093_cross_market_corr.parquet"), compression = "zstd")
arrow::write_parquet(mlbr_strip_public_market_cols(port_summary),
                     file.path(out_proc, "exp093_portfolio_summary.parquet"), compression = "zstd")
arrow::write_parquet(mlbr_strip_public_market_cols(port_equity),
                     file.path(out_proc, "exp093_portfolio_equity.parquet"), compression = "zstd")

# Figure 1: Multi-Market Pre-Game Efficiency (Log-Loss Delta vs Close_1m & Net Taker ROI)
fig1_df <- clv_roi_all |>
  filter(fee_regime == "ADR023_0.5x") |>
  left_join(
    scoring_all |> filter(model == "Sim_v4_Model") |>
      dplyr::select(market, diff_vs_close_bps, ll_ci_lo = ci_lo_bps, ll_ci_hi = ci_hi_bps),
    by = "market"
  )

p1_gg <- ggplot(fig1_df, aes(x = reorder(market, roi_pct), y = roi_pct, fill = roi_pct > 0)) +
  geom_col(width = 0.58, alpha = 0.9) +
  geom_errorbar(aes(ymin = roi_ci_lo, ymax = roi_ci_hi), width = 0.22, color = "#e2e8f0", linewidth = 0.8) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#f59e0b", linewidth = 0.7) +
  scale_fill_manual(values = c("FALSE" = "#f43f5e", "TRUE" = "#10b981"), guide = "none") +
  coord_flip() +
  labs(
    title = "EXP-093 Gate 1: Real 2026 H2 Pre-Game Totals & F5 Taker ROI (ADR-023 0.5x Fee)",
    subtitle = "Standalone Open_T60m execution (1c IOC, edge >= 3c) with 95% game_pk-clustered bootstrap CIs",
    x = NULL, y = "Net Taker ROI (%)",
    caption = "mlbr EXP-093 | Decoupled R/market_adapter.R | Strictly chronological H1 -> locked H2"
  ) +
  theme_cyber()

p1_ly <- plotly::plot_ly(
  fig1_df, y = ~market, x = ~roi_pct, type = "bar", orientation = "h",
  marker = list(color = ifelse(fig1_df$roi_pct > 0, "#10b981", "#f43f5e")),
  error_x = list(type = "data", symmetric = FALSE,
                 array = fig1_df$roi_ci_hi - fig1_df$roi_pct,
                 arrayminus = fig1_df$roi_pct - fig1_df$roi_ci_lo,
                 color = "#e2e8f0"),
  text = ~sprintf("%s<br>ROI: %+.2f%% [%.2f%%, %.2f%%]<br>CLV: %+.1f bps<br>LL vs Close: %+.1f bps<br>H1 Gate: %s",
                  market, roi_pct, roi_ci_lo, roi_ci_hi, clv_bps, diff_vs_close_bps,
                  ifelse(h1_gate_pass, "PASS", "ABSTAIN")),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-093: Pre-Game Totals & F5 Net Taker ROI (Locked 2026 H2)", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Net Taker ROI (%)", gridcolor = "#1e293b", zerolinecolor = "#f59e0b"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )
save_4assets(p1_gg, p1_ly, fig1_df, "fig_93_pregame_efficiency")

# Figure 2: Cross-Market Residual & Traded-ROI Correlation Forest Plot
fig2_df <- corr_tbl |>
  mutate(label = paste0(pair, " (", metric, ")"))

p2_gg <- ggplot(fig2_df, aes(x = reorder(label, r), y = r, color = metric)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#f59e0b", linewidth = 0.7) +
  geom_errorbar(aes(ymin = ci_lo, ymax = ci_hi), width = 0.25, linewidth = 0.85) +
  geom_point(size = 3.2) +
  scale_color_manual(values = c("Outcome_Residual" = "#38bdf8", "Traded_ROI_Game" = "#10b981")) +
  coord_flip() +
  labs(
    title = "EXP-093 Gate 2: Cross-Market Coupling (Totals / F5 vs. Live KXMLBKS)",
    subtitle = "Game-clustered 4,000-rep bootstrap 95% CIs on locked 2026 H2",
    x = NULL, y = "Pearson Correlation (r)", color = "Coupling Layer",
    caption = "mlbr EXP-093 | Positive KXMLBTOTAL/F5TOTAL vs KXMLBKS_NO = early scoring suppresses starter Ks"
  ) +
  theme_cyber()

p2_ly <- plotly::plot_ly(
  fig2_df, y = ~label, x = ~r, color = ~metric,
  colors = c("Outcome_Residual" = "#38bdf8", "Traded_ROI_Game" = "#10b981"),
  type = "scatter", mode = "markers", marker = list(size = 10),
  error_x = list(type = "data", symmetric = FALSE,
                 array = fig2_df$ci_hi - fig2_df$r,
                 arrayminus = fig2_df$r - fig2_df$ci_lo),
  text = ~sprintf("%s<br>r = %+.4f [%+.4f, %+.4f]<br>n = %d (%d games)",
                  label, r, ci_lo, ci_hi, n_obs, n_clusters),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-093: Cross-Market Residual & ROI Coupling", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Pearson r", gridcolor = "#1e293b", zerolinecolor = "#f59e0b"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )
save_4assets(p2_gg, p2_ly, fig2_df, "fig_93_cross_market_corr")

# Figure 3: $10,000 Causal S2 Multi-Market Portfolio Equity Curves
strat_cols <- c(
  "P1_KProp_Only"        = "#38bdf8",
  "P2_Combined_Naive"    = "#f43f5e",
  "P3_Combined_S2_Gated" = "#10b981"
)

p3_gg <- ggplot(port_equity, aes(x = game_date, y = equity, color = strategy, linetype = strategy)) +
  geom_hline(yintercept = 10000, linetype = "dotted", color = "#64748b") +
  geom_line(linewidth = 1.05) +
  scale_color_manual(values = strat_cols) +
  scale_linetype_manual(values = c("P1_KProp_Only" = "solid", "P2_Combined_Naive" = "solid", "P3_Combined_S2_Gated" = "dashed")) +
  labs(
    title = "EXP-093 Gate 3: $10,000 Causal S2 Portfolio Equity (Locked 2026 H2)",
    subtitle = "Comparing ADR-090 KXMLBKS baseline vs. Naive Totals/F5 mixing vs. ADR-091 Causal H1 Gated S2",
    x = "2026 H2 Game Date", y = "Portfolio Equity ($)", color = "Portfolio", linetype = "Portfolio",
    caption = "mlbr EXP-093 | Causal 5% game / 50% daily caps | Q_max = 25 live KXMLBKS | ADR-023 0.5x fee"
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
    title = list(text = "EXP-093: $10,000 Locked 2026 H2 Equity Curves", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Game Date", gridcolor = "#1e293b"),
    yaxis = list(title = "Equity ($)", gridcolor = "#1e293b")
  )
save_4assets(p3_gg, p3_ly, port_equity, "fig_93_s2_portfolio_equity")

# JSON summary
summary_json <- list(
  experiment = "EXP-093",
  mode = if (is_smoke) "smoke" else "full",
  n_boot = N_BOOT,
  n_games_sim26 = nrow(games26),
  matched_games = list(
    KXMLBTOTAL = n_distinct(mkt_total$game_pk),
    KXMLBF5TOTAL = n_distinct(mkt_f5total$game_pk),
    KXMLBF5 = n_distinct(mkt_f5win$game_pk)
  ),
  outcome_mismatches = list(KXMLBTOTAL_primary = mm_tot_primary, KXMLBTOTAL_all_strikes = mm_tot_all,
                            KXMLBF5TOTAL = mm_f5t, KXMLBF5 = mm_f5w),
  h1_nb_theta = list(total = theta_tot_h1, f5_total = theta_f5_h1),
  h1_gate_decisions = list(
    KXMLBTOTAL = res_tot$h1_gate_pass,
    KXMLBF5TOTAL = res_f5t$h1_gate_pass,
    KXMLBF5_Home = res_f5w_h$h1_gate_pass,
    KXMLBF5_3Way = res_f5w_a$h1_gate_pass
  ),
  scoring_h2 = scoring_all,
  clv_roi_h2 = clv_roi_all,
  cross_market_corr = corr_tbl,
  portfolio_h2 = port_summary,
  elapsed_sec = round(proc.time()[["elapsed"]] - t0, 2)
)
jsonlite::write_json(summary_json, file.path(out_mod, "exp093_summary.json"),
                     auto_unbox = TRUE, pretty = TRUE)

cat(sprintf("\n=== EXP-093 COMPLETE in %.1fs ===\n", proc.time()[["elapsed"]] - t0))
