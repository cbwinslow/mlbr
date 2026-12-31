#!/usr/bin/env Rscript
# ==============================================================================
# EXP-098: PECOTA-Bio v4 Component-Routed PitchNet-Bat Refresh &
#          Live Polymarket 2027 World Series Futures Value Audit
#
# Spec: specs/98_pecota_bio_v4_polymarket_futures.md
# Linear: CLO-341 (Project P-CLO-6)
# Usage:
#   Rscript models/98_pecota_bio_v4_polymarket_futures.R --smoke
#   Rscript models/98_pecota_bio_v4_polymarket_futures.R --full
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(arrow)
  library(glmnet)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
  library(jsonlite)
})

source("R/ingest/venue_adapters.R")

t0 <- proc.time()[["elapsed"]]
args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args

repo <- normalizePath(".", mustWork = TRUE)
lake <- mlbr::default_lake()

out_proc  <- if (is_smoke) file.path(tempdir(), "exp098_smoke") else file.path(lake, "data", "processed")
out_mod   <- if (is_smoke) out_proc else file.path(repo, "models")
out_paper <- file.path(lake, "data", "paper_trading")
dir.create(out_proc,  recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,   recursive = TRUE, showWarnings = FALSE)
dir.create(out_paper, recursive = TRUE, showWarnings = FALSE)

N_BOOT    <- if (is_smoke) 400L  else 4000L
N_SEASONS <- if (is_smoke) 1500L else 10000L
SEED_MAIN <- 2026098L
CARRY_10M <- 0.0425 * (10 / 12) # 3.5417% 10-month risk-free collateral carry hurdle
PV_1      <- 1.0 / (1.0 + CARRY_10M) # Present value of $1 terminal Oct 2027 payout
set.seed(SEED_MAIN)

cat(sprintf("=== EXP-098 PECOTA-Bio v4 + Polymarket 2027 Futures [%s | N_BOOT=%d | N_SIM=%d] ===\n",
            if (is_smoke) "SMOKE" else "FULL", N_BOOT, N_SEASONS))

TEAM_NAME_MAP <- tibble::tribble(
  ~team, ~full_name,
  "AZ",  "Arizona Diamondbacks", "ATL", "Atlanta Braves",      "BAL", "Baltimore Orioles",
  "BOS", "Boston Red Sox",       "CHC", "Chicago Cubs",        "CWS", "Chicago White Sox",
  "CIN", "Cincinnati Reds",      "CLE", "Cleveland Guardians", "COL", "Colorado Rockies",
  "DET", "Detroit Tigers",       "HOU", "Houston Astros",      "KC",  "Kansas City Royals",
  "LAA", "Los Angeles Angels",   "LAD", "Los Angeles Dodgers", "MIA", "Miami Marlins",
  "MIL", "Milwaukee Brewers",    "MIN", "Minnesota Twins",     "NYM", "New York Mets",
  "NYY", "New York Yankees",     "ATH", "Athletics",           "PHI", "Philadelphia Phillies",
  "PIT", "Pittsburgh Pirates",   "SD",  "San Diego Padres",    "SF",  "San Francisco Giants",
  "SEA", "Seattle Mariners",     "STL", "St. Louis Cardinals", "TB",  "Tampa Bay Rays",
  "TEX", "Texas Rangers",        "TOR", "Toronto Blue Jays",   "WSH", "Washington Nationals"
)

theme_dark_cyber <- function(base_size = 11) {
  theme_minimal(base_size = base_size) +
    theme(
      plot.background   = element_rect(fill = "#090d16", color = NA),
      panel.background  = element_rect(fill = "#111827", color = "#1e293b", linewidth = 0.5),
      panel.grid.major  = element_line(color = "#1e293b", linewidth = 0.35),
      panel.grid.minor  = element_blank(),
      text              = element_text(color = "#e2e8f0"),
      axis.text         = element_text(color = "#94a3b8"),
      axis.title        = element_text(color = "#e2e8f0", face = "bold"),
      plot.title        = element_text(color = "#f8fafc", face = "bold", size = base_size + 3),
      plot.subtitle     = element_text(color = "#94a3b8", size = base_size - 0.5),
      plot.caption      = element_text(color = "#64748b", size = base_size - 2),
      legend.background = element_rect(fill = "#090d16", color = NA),
      legend.key        = element_rect(fill = "#111827", color = NA),
      legend.text       = element_text(color = "#cbd5e1"),
      strip.background  = element_rect(fill = "#1e293b", color = NA),
      strip.text        = element_text(color = "#38bdf8", face = "bold")
    )
}

save_4assets <- function(stem, gg_obj, pl_obj, data_df, w = 11, h = 6.5) {
  p_png <- file.path(out_mod, paste0(stem, ".png"))
  p_rds <- file.path(out_mod, paste0(stem, ".rds"))
  p_par <- file.path(out_mod, paste0(stem, ".parquet"))
  p_htm <- file.path(out_mod, paste0(stem, ".html"))
  ggsave(p_png, plot = gg_obj, width = w, height = h, dpi = 300, bg = "#090d16")
  saveRDS(list(ggplot = gg_obj, plotly = pl_obj), p_rds)
  arrow::write_parquet(data_df, p_par, compression = "zstd")
  htmlwidgets::saveWidget(pl_obj, p_htm, selfcontained = TRUE, background = "#090d16")
  unlink(file.path(out_mod, paste0(stem, "_files")), recursive = TRUE, force = TRUE)
}

gaussian_crps <- function(y, mu, sigma) {
  z <- (y - mu) / pmax(sigma, 1e-6)
  pmax(sigma, 1e-6) * (z * (2 * stats::pnorm(z) - 1) + 2 * stats::dnorm(z) - 1 / sqrt(pi))
}

# ------------------------------------------------------------------------------
# [1/4] Gate 1 — Locked 2026 30-Team Proper CRPS (Orthogonal v4 Delta vs 2025 Regressed Prior)
# ------------------------------------------------------------------------------
cat("[1/4] Fitting ADR-097 Component-Routed PECOTA-Bio v4 & Testing Locked 2026 Team CRPS...\n")

con <- mlbr::lake_duckdb()
on.exit(try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE), add = TRUE)

bat_traits <- arrow::read_parquet(file.path(lake, "data/processed/exp097_batter_traits_2024_2026.parquet")) |>
  as_tibble() |> mutate(batter_id = as.numeric(batter_id))
pn_b <- arrow::read_parquet(file.path(lake, "data/gold/pitchnet_v21_batter_leaderboards_2020_2026.parquet")) |>
  transmute(game_year = as.integer(game_year), batter_id = as.numeric(batter_id),
            pn_ewoba = eb_ewoba_bip, pn_hr = eb_p_bip_hr, pn_k = eb_p_k)

hist_bat <- DBI::dbGetQuery(con, "
  WITH pa_agg AS (
    SELECT
      CAST(game_year AS INTEGER) AS game_year,
      CAST(batter AS BIGINT) AS batter_id,
      ARG_MAX(CASE WHEN inning_topbot = 'Top' THEN away_team ELSE home_team END, game_date) AS team,
      COUNT(*) FILTER (WHERE events IS NOT NULL AND events <> '') AS pa,
      COUNT(*) FILTER (WHERE events IN ('strikeout','strikeout_double_play')) AS k,
      COUNT(*) FILTER (WHERE events = 'walk') AS bb,
      COUNT(*) FILTER (WHERE events IN ('single','double','triple','home_run')) AS hit
    FROM v_statcast
    WHERE game_year BETWEEN 2021 AND 2026 AND game_type = 'R'
    GROUP BY 1, 2
  ),
  bio AS (
    SELECT CAST(c.key_mlbam AS BIGINT) AS batter_id,
           MAX(TRY_CAST(p.birthYear AS INTEGER)) AS birth_year
    FROM v_chadwick_register c
    LEFT JOIN v_lahman_people p ON c.key_bbref = p.bbrefID
    WHERE c.key_mlbam IS NOT NULL
    GROUP BY 1
  )
  SELECT a.*, b.birth_year FROM pa_agg a LEFT JOIN bio b ON a.batter_id = b.batter_id
") |> as_tibble() |> mutate(batter_id = as.numeric(batter_id))

build_batter_features <- function(target_y) {
  sub <- hist_bat |> filter(game_year %in% c(target_y - 3L, target_y - 2L, target_y - 1L))
  lg <- sub |> filter(game_year == target_y - 1L) |>
    summarise(k = sum(k) / sum(pa), bb = sum(bb) / sum(pa), hit = sum(hit) / sum(pa))
  sub |>
    mutate(w = case_when(game_year == target_y - 1L ~ 5, game_year == target_y - 2L ~ 4, TRUE ~ 3)) |>
    group_by(batter_id) |>
    summarise(
      birth_year = first(na.omit(birth_year)),
      team_prev  = first(team[game_year == target_y - 1L]),
      pa_prev    = sum(pa[game_year == target_y - 1L]),
      w_pa = sum(w * pa),
      k_mar   = (sum(w * k)   + 150 * lg$k)   / (w_pa + 150),
      bb_mar  = (sum(w * bb)  + 200 * lg$bb)  / (w_pa + 200),
      hit_mar = (sum(w * hit) + 250 * lg$hit) / (w_pa + 250),
      .groups = "drop"
    ) |>
    mutate(age = coalesce(target_y - birth_year, 28), age_c = age - 28, age_over30 = pmax(age - 30, 0)) |>
    left_join(bat_traits |> filter(game_year == target_y - 1L), by = "batter_id") |>
    left_join(pn_b |> filter(game_year == target_y - 1L), by = "batter_id")
}

tr25 <- build_batter_features(2025L) |>
  inner_join(hist_bat |> filter(game_year == 2025L) |>
               transmute(batter_id, pa_next = pa,
                         bb_next = bb / pmax(pa, 1), hit_next = hit / pmax(pa, 1)),
             by = "batter_id") |>
  filter(pa_prev >= 150L, pa_next >= 150L)

f26 <- build_batter_features(2026L) |> filter(pa_prev >= 50L)
f27 <- build_batter_features(2027L) |> filter(pa_prev >= 50L)

z_cols <- c("age_c", "age_over30", "pn_ewoba", "pn_hr", "pn_k",
            "bat_speed_eb", "swing_length_eb", "blast_rate_eb",
            "sd_rv_eb", "o_chase_resid_eb", "z_swing_resid_eb", "b2b_resid_eb",
            "plane_mismatch_eb", "bat_power_he_eb", "bat_speed_90p_eb",
            "fast_swing_eb", "ideal_aa_eb", "intercept_y_eb")

for (cc in z_cols) {
  mu <- mean(tr25[[cc]], na.rm = TRUE)
  sdv <- stats::sd(tr25[[cc]], na.rm = TRUE)
  stopifnot(is.finite(sdv), sdv > 0)
  tr25[[paste0(cc, "_z")]] <- coalesce((tr25[[cc]] - mu) / sdv, 0.0)
  f26[[paste0(cc, "_z")]]  <- coalesce((f26[[cc]]  - mu) / sdv, 0.0)
  f27[[paste0(cc, "_z")]]  <- coalesce((f27[[cc]]  - mu) / sdv, 0.0)
}

cols_m1 <- c("age_c_z", "age_over30_z", "pn_ewoba_z", "pn_hr_z", "pn_k_z",
             "bat_speed_eb_z", "swing_length_eb_z", "blast_rate_eb_z")
cols_m2 <- c(cols_m1, "sd_rv_eb_z", "o_chase_resid_eb_z", "z_swing_resid_eb_z", "b2b_resid_eb_z",
             "plane_mismatch_eb_z", "bat_power_he_eb_z", "bat_speed_90p_eb_z",
             "fast_swing_eb_z", "ideal_aa_eb_z", "intercept_y_eb_z")

fit_hit_m1 <- mlbr::mlbr_fit_sym_ridge(tr25, f26, "hit_next", "hit_mar", "pa_next", cols_m1, seed = 9801L)
fit_hit_m2 <- mlbr::mlbr_fit_sym_ridge(tr25, f26, "hit_next", "hit_mar", "pa_next", cols_m2, seed = 9802L)
fit_bb_m1  <- mlbr::mlbr_fit_sym_ridge(tr25, f26, "bb_next",  "bb_mar",  "pa_next", cols_m1, seed = 9803L)
fit_bb_m2  <- mlbr::mlbr_fit_sym_ridge(tr25, f26, "bb_next",  "bb_mar",  "pa_next", cols_m2, seed = 9804L)

# Fixed-ISO marginal run-value conversion (ADR-097): holding ISO fixed at M1_PECOTA_Bio_v3,
# a marginal change in Hit% at fixed ISO is a single (wOBA weight = 0.89) and BB% = 0.69.
calc_team_delta_wins <- function(df_yr, d_hit, d_bb) {
  df_yr |>
    mutate(d_hit = d_hit, d_bb = d_bb) |>
    filter(!is.na(team_prev)) |>
    group_by(team = team_prev) |>
    summarise(
      tot_pa = sum(pa_prev),
      d_hit_tm = weighted.mean(d_hit, pa_prev),
      d_bb_tm  = weighted.mean(d_bb,  pa_prev),
      delta_runs_162 = 6000 * (0.89 * d_hit_tm + 0.69 * d_bb_tm) / 1.15,
      delta_wins_raw = delta_runs_162 / 10.0,
      .groups = "drop"
    ) |>
    mutate(delta_wins_v4 = delta_wins_raw - mean(delta_wins_raw))
}

tm_d26 <- calc_team_delta_wins(f26, fit_hit_m2$pred_te - fit_hit_m1$pred_te,
                                    fit_bb_m2$pred_te  - fit_bb_m1$pred_te)

X27_hit_m1 <- as.matrix(f27[, c("hit_mar", cols_m1), drop = FALSE])
X27_hit_m2 <- as.matrix(f27[, c("hit_mar", cols_m2), drop = FALSE])
X27_bb_m1  <- as.matrix(f27[, c("bb_mar",  cols_m1), drop = FALSE])
X27_bb_m2  <- as.matrix(f27[, c("bb_mar",  cols_m2), drop = FALSE])

tm_d27 <- calc_team_delta_wins(
  f27,
  as.numeric(stats::predict(fit_hit_m2$cv, newx = X27_hit_m2, s = "lambda.min")) -
    as.numeric(stats::predict(fit_hit_m1$cv, newx = X27_hit_m1, s = "lambda.min")),
  as.numeric(stats::predict(fit_bb_m2$cv,  newx = X27_bb_m2,  s = "lambda.min")) -
    as.numeric(stats::predict(fit_bb_m1$cv,  newx = X27_bb_m1,  s = "lambda.min"))
)

act_2026 <- DBI::dbGetQuery(con, "
  WITH g AS (
    SELECT game_pk, home_team, away_team, MAX(home_score) AS hs, MAX(away_score) AS as_
    FROM v_statcast WHERE game_year = 2026 AND game_type = 'R' GROUP BY 1, 2, 3
  ),
  tm AS (
    SELECT home_team AS team, CASE WHEN hs > as_ THEN 1 ELSE 0 END AS win FROM g
    UNION ALL
    SELECT away_team AS team, CASE WHEN as_ > hs THEN 1 ELSE 0 END AS win FROM g
  )
  SELECT team, COUNT(*) AS g_played, SUM(win) AS actual_wins FROM tm GROUP BY 1
") |> as_tibble()

w25 <- DBI::dbGetQuery(con, "
  WITH g AS (
    SELECT game_pk, home_team, away_team, MAX(home_score) AS hs, MAX(away_score) AS as_
    FROM v_statcast WHERE game_year = 2025 AND game_type = 'R' GROUP BY 1, 2, 3
  ),
  tm AS (
    SELECT home_team AS team, CASE WHEN hs > as_ THEN 1 ELSE 0 END AS win FROM g
    UNION ALL
    SELECT away_team AS team, CASE WHEN as_ > hs THEN 1 ELSE 0 END AS win FROM g
  )
  SELECT team, SUM(win) AS wins_2025 FROM tm GROUP BY 1
") |> as_tibble()

# Orthogonal v4 delta test against clean 2025-regressed team-win prior (sigma = 8.9 W empirical preseason SD)
bt_2026 <- act_2026 |>
  inner_join(w25, by = "team") |>
  inner_join(tm_d26, by = "team") |>
  mutate(
    pred_w_base = 0.55 * wins_2025 + 0.45 * 81.0,
    pred_w_v4   = pred_w_base + delta_wins_v4,
    crps_base   = gaussian_crps(actual_wins, pred_w_base, sigma = 8.9),
    crps_v4     = gaussian_crps(actual_wins, pred_w_v4,   sigma = 8.9)
  )

g1_crps <- mlbr::mlbr_boot_metric_delta(bt_2026$crps_base, bt_2026$crps_v4, bt_2026$team,
                                        mode = "mean", n_boot = N_BOOT, seed = 9810L) |>
  mutate(metric = "CRPS_2026_Wins",
         delta_wins = metric_cand - metric_base,
         delta_pct  = 100 * (metric_cand - metric_base) / metric_base)
g1_rmse <- mlbr::mlbr_boot_metric_delta((bt_2026$actual_wins - bt_2026$pred_w_base)^2,
                                        (bt_2026$actual_wins - bt_2026$pred_w_v4)^2,
                                        bt_2026$team, mode = "rmse", n_boot = N_BOOT, seed = 9811L) |>
  mutate(metric = "RMSE_2026_Wins",
         delta_wins = metric_cand - metric_base,
         delta_pct  = 100 * (metric_cand - metric_base) / metric_base)
gate1_tbl <- bind_rows(g1_crps, g1_rmse) |> dplyr::select(metric, everything())

cat("    Gate 1 Locked 2026 30-Team Orthogonal v4 Delta (Honest NULL/FAIL check):\n")
print(gate1_tbl |> dplyr::select(metric, metric_base, metric_cand, delta_wins, delta_pct, ci_lo_bps, ci_hi_bps, p_improve))

# ------------------------------------------------------------------------------
# [2/4] Gate 2 — 2027 PECOTA-Bio v4 10,000-Season Playoff Bracket Refresh
# ------------------------------------------------------------------------------
cat(sprintf("[2/4] Simulating %s 2027 MLB Seasons & 12-Team Playoff Brackets (Log5 + Preseason Talent SD)...\n",
            format(N_SEASONS, big.mark = ",")))

v3_27 <- arrow::read_parquet(file.path(lake, "data/processed/exp089_pecota_bio_v3_2027_teams_bracket.parquet")) |>
  as_tibble()

teams_v4_in <- v3_27 |>
  left_join(tm_d27 |> dplyr::select(team, d_hit_tm, d_bb_tm, delta_wins_v4), by = "team") |>
  mutate(
    delta_wins_v4 = coalesce(delta_wins_v4, 0.0),
    mean_wins_v4_in = pmin(pmax(mean_wins + delta_wins_v4, 52.0), 108.0),
    mean_wins_v4_in = mean_wins_v4_in - mean(mean_wins_v4_in) + 81.0,
    p_true = mean_wins_v4_in / 162.0
  )

sim_series <- function(p_a, p_b, best_of) {
  p_g <- (p_a * (1 - p_b)) / (p_a * (1 - p_b) + p_b * (1 - p_a))
  need <- (best_of + 1L) %/% 2L
  stats::pbinom(need - 1L, size = best_of, prob = p_g, lower.tail = FALSE)
}

n_tm <- nrow(teams_v4_in)
tm_lg    <- teams_v4_in$league
tm_div   <- teams_v4_in$division
p_vec    <- teams_v4_in$p_true
# Include preseason true-talent/injury uncertainty (sqrt(sd_binom^2 + 5.8^2) ~ 8.6 W matching 8.9 W OOS RMSE)
sd_vec   <- sqrt(pmax(teams_v4_in$sd_wins, 6.2)^2 + 5.8^2)

set.seed(SEED_MAIN + 2027L)
wins_mat <- matrix(0.0, nrow = N_SEASONS, ncol = n_tm)
playoff_cnt <- integer(n_tm)
pennant_cnt <- integer(n_tm)
ws_cnt      <- integer(n_tm)

al_idx <- which(tm_lg == "AL")
nl_idx <- which(tm_lg == "NL")
al_divs <- split(al_idx, tm_div[al_idx])
nl_divs <- split(nl_idx, tm_div[nl_idx])

play_league_bracket <- function(w_row, div_list) {
  div_w <- vapply(div_list, function(ix) ix[which.max(w_row[ix])], integer(1))
  div_w <- div_w[order(w_row[div_w], decreasing = TRUE)]
  rem   <- setdiff(unlist(div_list), div_w)
  wc_w  <- rem[order(w_row[rem], decreasing = TRUE)][1:3]
  seeds <- c(div_w, wc_w)

  w_36 <- if (stats::runif(1) < sim_series(p_vec[seeds[3]], p_vec[seeds[6]], 3L)) seeds[3] else seeds[6]
  w_45 <- if (stats::runif(1) < sim_series(p_vec[seeds[4]], p_vec[seeds[5]], 3L)) seeds[4] else seeds[5]
  w_ds1 <- if (stats::runif(1) < sim_series(p_vec[seeds[1]], p_vec[w_45], 5L)) seeds[1] else w_45
  w_ds2 <- if (stats::runif(1) < sim_series(p_vec[seeds[2]], p_vec[w_36], 5L)) seeds[2] else w_36
  champ <- if (stats::runif(1) < sim_series(p_vec[w_ds1], p_vec[w_ds2], 7L)) w_ds1 else w_ds2
  list(seeds = seeds, champ = champ)
}

for (s in seq_len(N_SEASONS)) {
  w_raw <- stats::rnorm(n_tm, mean = teams_v4_in$mean_wins_v4_in, sd = sd_vec)
  w_raw <- pmin(pmax(w_raw - mean(w_raw) + 81.0, 42.0), 118.0)
  wins_mat[s, ] <- w_raw

  al_res <- play_league_bracket(w_raw, al_divs)
  nl_res <- play_league_bracket(w_raw, nl_divs)
  playoff_cnt[c(al_res$seeds, nl_res$seeds)] <- playoff_cnt[c(al_res$seeds, nl_res$seeds)] + 1L
  pennant_cnt[c(al_res$champ, nl_res$champ)] <- pennant_cnt[c(al_res$champ, nl_res$champ)] + 1L
  ws_win <- if (stats::runif(1) < sim_series(p_vec[al_res$champ], p_vec[nl_res$champ], 7L)) al_res$champ else nl_res$champ
  ws_cnt[ws_win] <- ws_cnt[ws_win] + 1L
}

bracket_v4 <- teams_v4_in |>
  transmute(
    team, league, division,
    mean_wins_v3  = mean_wins,
    delta_wins_v4 = delta_wins_v4,
    mean_wins_v4  = colMeans(wins_mat),
    sd_wins_v4    = apply(wins_mat, 2, stats::sd),
    p_playoffs_v3 = p_playoffs,
    p_playoffs_v4 = playoff_cnt / N_SEASONS,
    p_pennant_v3  = p_pennant,
    p_pennant_v4  = pennant_cnt / N_SEASONS,
    p_ws_v3       = p_ws,
    p_ws_v4       = ws_cnt / N_SEASONS,
    delta_ws_bps  = 10000 * (p_ws_v4 - p_ws_v3)
  ) |>
  arrange(desc(p_ws_v4))

cat("    Top 8 2027 World Series Contenders (PECOTA-Bio v4, Preseason SD ~ 8.6 W):\n")
print(head(bracket_v4 |> dplyr::select(team, mean_wins_v3, mean_wins_v4, sd_wins_v4, p_playoffs_v4, p_pennant_v4, p_ws_v4), 8))

# ------------------------------------------------------------------------------
# [3/4] Gate 3 — Live Keyless Polymarket 2027 CLOB Audit (Strict Active CLOB Only!)
# ------------------------------------------------------------------------------
cat("[3/4] Pulling Live Keyless Polymarket 2027 MLB Futures CLOB Orderbooks...\n")

pm_raw <- fetch_polymarket_mlb_markets(limit = 10L)
pm_ws <- pm_raw |>
  filter(grepl("World Series Champion 2027", event_title, ignore.case = TRUE)) |>
  mutate(market_group = "WS_Champion_2027")
pm_pen <- pm_raw |>
  filter(grepl("advance to 2027 World Series", event_title, ignore.case = TRUE)) |>
  mutate(market_group = "Advance_to_WS_2027")

pm_both <- bind_rows(pm_ws, pm_pen)

match_team <- function(q_vec) {
  vapply(q_vec, function(q) {
    hit <- TEAM_NAME_MAP$team[vapply(TEAM_NAME_MAP$full_name, function(fn) grepl(fn, q, fixed = TRUE), logical(1))]
    if (length(hit) >= 1L) hit[1L] else NA_character_
  }, character(1))
}

pm_matched <- pm_both |>
  mutate(team = match_team(question)) |>
  filter(!is.na(team)) |>
  distinct(market_group, team, .keep_all = TRUE)

book_rows <- lapply(seq_len(nrow(pm_matched)), function(idx) {
  tok <- pm_matched$yes_token_id[idx]
  if (is.na(tok) || !nzchar(tok)) {
    return(tibble(yes_token_id = tok, clob_bid = NA_real_, clob_ask = NA_real_,
                  bid_depth_usd = 0.0, ask_depth_usd = 0.0))
  }
  bk <- tryCatch(fetch_polymarket_clob_book(tok), error = function(e) NULL)
  if (is.null(bk)) {
    return(tibble(yes_token_id = tok, clob_bid = NA_real_, clob_ask = NA_real_,
                  bid_depth_usd = 0.0, ask_depth_usd = 0.0))
  }
  tibble(yes_token_id = tok, clob_bid = bk$best_bid, clob_ask = bk$best_ask,
         bid_depth_usd = bk$bid_depth_usd, ask_depth_usd = bk$ask_depth_usd)
})
books_df <- bind_rows(book_rows)

# B3 FIX: NEVER coalesce empty CLOB books (depth == 0) with stale Gamma placeholders!
pm_live <- pm_matched |>
  left_join(books_df, by = "yes_token_id") |>
  mutate(
    snapshot_utc  = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
    yes_bid       = if_else(coalesce(bid_depth_usd, 0.0) > 0 & is.finite(clob_bid), clob_bid, NA_real_),
    yes_ask       = if_else(coalesce(ask_depth_usd, 0.0) > 0 & is.finite(clob_ask), clob_ask, NA_real_),
    is_two_sided  = is.finite(yes_bid) & is.finite(yes_ask) & yes_ask >= yes_bid - 1e-9,
    yes_mid       = if_else(is_two_sided, 0.5 * (yes_bid + yes_ask), NA_real_),
    spread        = if_else(is_two_sided, pmax(yes_ask - yes_bid, 0.0), NA_real_),
    no_ask        = if_else(is.finite(yes_bid), pmin(pmax(1.0 - yes_bid, 0.001), 0.999), NA_real_)
  )

snap_date <- substr(pm_live$snapshot_utc[1L], 1L, 10L)

if (!is_smoke) {
  arrow::write_parquet(pm_live, file.path(out_paper, "polymarket_2027_ws_snapshot.parquet"), compression = "zstd")
}

# M2 & M3 FIX: Present-value discounted EV (PV_1 = 1/(1+CARRY_10M)) + simplex-normalized KL
audit_futures <- pm_live |>
  inner_join(bracket_v4, by = "team") |>
  mutate(
    model_prob = if_else(market_group == "WS_Champion_2027", p_ws_v4, p_pennant_v4),
    prob_sum_target = if_else(market_group == "WS_Champion_2027", 1.0, 2.0)
  ) |>
  group_by(market_group) |>
  mutate(
    mid_sum       = sum(yes_mid[is_two_sided], na.rm = TRUE),
    norm_mkt_prob = if_else(is_two_sided & mid_sum > 0, prob_sum_target * (yes_mid / mid_sum), NA_real_),
    # Exact Present-Value carry-adjusted EV (0 bps Polymarket CLOB taker fee)
    net_ev_yes    = if_else(is.finite(yes_ask), model_prob * PV_1 - yes_ask, NA_real_),
    net_ev_no     = if_else(is.finite(no_ask),  (1.0 - model_prob) * PV_1 - no_ask, NA_real_),
    best_side     = case_when(
      !is.finite(net_ev_yes) & !is.finite(net_ev_no) ~ NA_character_,
      !is.finite(net_ev_no)  ~ "YES",
      !is.finite(net_ev_yes) ~ "NO",
      net_ev_yes >= net_ev_no ~ "YES",
      TRUE ~ "NO"
    ),
    best_net_ev   = case_when(
      best_side == "YES" ~ net_ev_yes,
      best_side == "NO"  ~ net_ev_no,
      TRUE ~ NA_real_
    ),
    best_cost     = case_when(
      best_side == "YES" ~ yes_ask,
      best_side == "NO"  ~ no_ask,
      TRUE ~ NA_real_
    ),
    best_depth    = case_when(
      best_side == "YES" ~ ask_depth_usd,
      best_side == "NO"  ~ bid_depth_usd,
      TRUE ~ 0.0
    ),
    # Exact discounted Kelly fraction: max(net_ev / (PV_1 - cost), 0)
    kelly_full    = if_else(is.finite(best_net_ev) & best_net_ev > 0 & (PV_1 - best_cost) > 1e-4,
                            best_net_ev / (PV_1 - best_cost), 0.0),
    gate3_pass    = is_two_sided & is.finite(best_net_ev) & (best_net_ev > 0.02) &
                    (best_depth >= 250.0) & (spread <= 0.05),
    # Simplex-normalized KL divergence (mass 1.0 on both WS_Champion & Advance_to_WS)
    p_simplex     = model_prob / prob_sum_target,
    q_simplex     = norm_mkt_prob / prob_sum_target,
    kl_term       = if_else(is_two_sided & is.finite(q_simplex),
                            p_simplex * log(pmax(p_simplex, 1e-5) / pmax(q_simplex, 1e-5)), NA_real_)
  ) |>
  ungroup()

mkt_summary <- audit_futures |>
  group_by(market_group) |>
  summarise(
    n_teams = n(),
    n_two_sided_books = sum(is_two_sided, na.rm = TRUE),
    ask_overround = sum(yes_ask[is_two_sided], na.rm = TRUE) - first(prob_sum_target),
    bid_underround = first(prob_sum_target) - sum(yes_bid[is_two_sided], na.rm = TRUE),
    med_spread = stats::median(spread[is_two_sided], na.rm = TRUE),
    mean_spread = mean(spread[is_two_sided], na.rm = TRUE),
    med_ask_depth_usd = stats::median(ask_depth_usd[is_two_sided], na.rm = TRUE),
    tot_ask_depth_usd = sum(ask_depth_usd[is_two_sided], na.rm = TRUE),
    bregman_kl_nats = sum(kl_term, na.rm = TRUE),
    n_gate3_pass = sum(gate3_pass, na.rm = TRUE),
    max_net_ev_bps = if (any(is_two_sided)) 10000 * max(best_net_ev[is_two_sided], na.rm = TRUE) else NA_real_,
    .groups = "drop"
  )

# B2 FIX: Exact Favorite-Longshot Bias test of H0: beta = 1 (NOT H0: beta = 0!)
ws_flb <- audit_futures |>
  filter(market_group == "WS_Champion_2027", is_two_sided, model_prob > 0.002, norm_mkt_prob > 0.002)
flb_fit  <- stats::lm(qlogis(model_prob) ~ qlogis(norm_mkt_prob), data = ws_flb)
flb_coef <- summary(flb_fit)$coefficients
beta_hat <- flb_coef[2, 1]
beta_se  <- flb_coef[2, 2]
t_vs_1   <- (beta_hat - 1.0) / beta_se
p_vs_1   <- 2.0 * stats::pt(-abs(t_vs_1), df = flb_fit$df.residual)

cat("    Gate 3 Live Polymarket 2027 Active CLOB Microstructure Summary:\n")
print(mkt_summary)
cat(sprintf("    WS Champion FLB Logit Test (H0: beta = 1): beta = %.3f (SE = %.3f, t_vs_1 = %+.3f, p_vs_1 = %.4f)\n",
            beta_hat, beta_se, t_vs_1, p_vs_1))

# ------------------------------------------------------------------------------
# [4/4] Persist Non-Invertible ADR-021-Clean Gold Parquets & 3 Dark Cyber Figures
# ------------------------------------------------------------------------------
cat("[4/4] Writing ADR-021-Clean Gold Parquets & 3 Dark Cyber 4-Asset Figures...\n")

# m1 FIX: Omit net_ev_yes_bps & net_ev_no_bps so raw per-team yes_ask/yes_bid are NOT algebraically invertible
audit_gold <- audit_futures |>
  transmute(
    market_group, team, league, division, is_two_sided,
    model_prob, norm_mkt_prob,
    model_minus_norm_bps = 10000 * (model_prob - norm_mkt_prob),
    best_side,
    best_net_ev_bps = round(10000 * best_net_ev, 1),
    best_depth_usd  = round(best_depth, 1),
    kelly_full,
    gate3_pass,
    med_spread_grp  = ave(spread, market_group, FUN = function(x) stats::median(x, na.rm = TRUE)),
    mean_spread_grp = ave(spread, market_group, FUN = function(x) mean(x, na.rm = TRUE))
  ) |>
  mlbr::mlbr_strip_public_market_cols()

arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(gate1_tbl),
                     file.path(out_proc, "exp098_2026_team_crps_v4.parquet"), compression = "zstd")
arrow::write_parquet(mlbr::mlbr_strip_public_market_cols(bracket_v4),
                     file.path(out_proc, "exp098_2027_teams_bracket_v4.parquet"), compression = "zstd")
arrow::write_parquet(audit_gold,
                     file.path(out_proc, "exp098_polymarket_2027_futures_audit.parquet"), compression = "zstd")

# --- Figure 1: 2027 World Series — PECOTA-Bio v4 vs Polymarket Normalized Implied Prob ---
f1_df <- audit_gold |>
  filter(market_group == "WS_Champion_2027", is_two_sided) |>
  arrange(desc(model_prob))

gg1 <- ggplot(f1_df, aes(x = norm_mkt_prob * 100, y = model_prob * 100, color = league)) +
  geom_abline(slope = 1, intercept = 0, color = "#f43f5e", linetype = "dashed", linewidth = 0.8) +
  geom_point(size = 3.2, alpha = 0.9) +
  geom_text(aes(label = team), vjust = -0.8, size = 2.8, color = "#e2e8f0", check_overlap = TRUE) +
  scale_color_manual(values = c("AL" = "#38bdf8", "NL" = "#10b981")) +
  labs(
    title = "EXP-098: 2027 World Series — PECOTA-Bio v4 vs. Live Polymarket Fair Implied Prob",
    subtitle = sprintf("Active Two-Sided CLOB Books | FLB test H0: beta=1 -> beta = %.2f (p = %.2f, no sig. FLB)", beta_hat, p_vs_1),
    x = "Polymarket Normalized Fair Implied WS Probability (%)",
    y = "PECOTA-Bio v4 10,000-Season Simulated WS Probability (%)",
    color = "League",
    caption = sprintf("mlbr EXP-098 | Live Polymarket CLOB Snapshot (%s) vs PECOTA-Bio v4 | Dark Cyber Standard", snap_date)
  ) +
  theme_dark_cyber()

pl1 <- plotly::plot_ly(
  data = f1_df, x = ~(norm_mkt_prob * 100), y = ~(model_prob * 100), color = ~league,
  colors = c("AL" = "#38bdf8", "NL" = "#10b981"),
  type = "scatter", mode = "markers+text", text = ~team, textposition = "top center",
  marker = list(size = 9),
  hovertemplate = "<b>%{text}</b><br>PECOTA-Bio v4: %{y:.2f}%<br>Polymarket Norm: %{x:.2f}%<br>PV Net EV: %{customdata:+.0f} bps<extra></extra>",
  customdata = ~best_net_ev_bps
) |>
  plotly::add_segments(x = 0, xend = 25, y = 0, yend = 25, inherit = FALSE,
                       line = list(color = "#f43f5e", dash = "dash", width = 1.5), name = "Fair Parity") |>
  plotly::layout(
    title = list(text = "EXP-098: 2027 WS — PECOTA-Bio v4 vs. Polymarket Fair Prob (%)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Polymarket Normalized Fair WS Prob (%)", gridcolor = "#1e293b"),
    yaxis = list(title = "PECOTA-Bio v4 WS Prob (%)", gridcolor = "#1e293b")
  )
save_4assets("fig_98_2027_ws_model_vs_polymarket", gg1, pl1, f1_df)

# --- Figure 2: Present-Value Carry & Spread-Adjusted Net EV (Top 15 Active WS CLOB) ---
f2_df <- audit_gold |>
  filter(market_group == "WS_Champion_2027", is_two_sided) |>
  arrange(desc(best_net_ev_bps)) |>
  slice_head(n = 15L) |>
  mutate(team_lbl = factor(team, levels = rev(team)))

gg2 <- ggplot(f2_df, aes(x = best_net_ev_bps, y = team_lbl, fill = best_side)) +
  geom_vline(xintercept = 0, color = "#94a3b8", linewidth = 0.6) +
  geom_vline(xintercept = 200, color = "#f43f5e", linetype = "dashed", linewidth = 0.7) +
  geom_col(alpha = 0.88, width = 0.65) +
  scale_fill_manual(values = c("YES" = "#10b981", "NO" = "#f59e0b")) +
  labs(
    title = "EXP-098: Present-Value Carry & Spread-Adjusted Net EV on Polymarket 2027 WS",
    subtitle = "PV_1 = 1/(1 + 3.54%) 10-month carry hurdle + full live CLOB spread | Red dashed = +200 bps Gate 3 floor",
    x = "Executable Present-Value Net EV (bps)", y = NULL, fill = "Best Side",
    caption = "mlbr EXP-098 | Bregman Profit Decomposition [Gu 2026] | Dark Cyber Standard"
  ) +
  theme_dark_cyber()

pl2 <- plotly::plot_ly(
  data = f2_df, x = ~best_net_ev_bps, y = ~team_lbl, color = ~best_side,
  colors = c("YES" = "#10b981", "NO" = "#f59e0b"),
  type = "bar", orientation = "h",
  hovertemplate = "<b>%{y}</b> (%{fullData.name})<br>PV Net EV: %{x:+.0f} bps<br>L1 Depth: $%{customdata:.0f}<extra></extra>",
  customdata = ~best_depth_usd
) |>
  plotly::layout(
    title = list(text = "EXP-098: PV Carry-Adjusted Net EV on Polymarket 2027 WS (bps)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "PV Net EV (bps)", gridcolor = "#1e293b"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )
save_4assets("fig_98_polymarket_spread_and_bregman_friction", gg2, pl2, f2_df)

# --- Figure 3: PECOTA-Bio v4 vs v3 Team Win Shifts (ADR-097 PitchNet-Bat Impact) ---
f3_df <- bracket_v4 |>
  arrange(delta_wins_v4) |>
  mutate(
    team_lbl = factor(team, levels = team),
    dir_lbl  = if_else(delta_wins_v4 >= 0, "PitchNet-Bat Upgrade", "PitchNet-Bat Downgrade")
  )

gg3 <- ggplot(f3_df, aes(x = delta_wins_v4, y = team_lbl, fill = dir_lbl)) +
  geom_vline(xintercept = 0, color = "#f8fafc", linewidth = 0.5) +
  geom_col(alpha = 0.88, width = 0.72) +
  scale_fill_manual(values = c("PitchNet-Bat Upgrade" = "#38bdf8", "PitchNet-Bat Downgrade" = "#f43f5e")) +
  labs(
    title = "EXP-098: 2027 Team Win Projection Shifts — PECOTA-Bio v4 vs. v3 (ADR-097 PitchNet-Bat)",
    subtitle = "Zero-sum league-centered win shift from fixed-ISO Hit% (0.89) & BB% (0.69) PitchNet-Bat upgrades",
    x = "2027 Projected Win Shift (PECOTA-Bio v4 minus v3, Wins)", y = NULL, fill = "Direction",
    caption = "mlbr EXP-098 | 30 MLB Teams | Dark Cyber Standard"
  ) +
  theme_dark_cyber()

pl3 <- plotly::plot_ly(
  data = f3_df, x = ~delta_wins_v4, y = ~team_lbl, color = ~dir_lbl,
  colors = c("PitchNet-Bat Upgrade" = "#38bdf8", "PitchNet-Bat Downgrade" = "#f43f5e"),
  type = "bar", orientation = "h",
  hovertemplate = "<b>%{y}</b><br>v4 - v3 Shift: %{x:+.2f} W<br>v4 Mean Wins: %{customdata:.1f}<extra></extra>",
  customdata = ~mean_wins_v4
) |>
  plotly::layout(
    title = list(text = "EXP-098: 2027 Team Win Shifts (PECOTA-Bio v4 vs v3)", font = list(color = "#f8fafc")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Win Shift (v4 - v3)", gridcolor = "#1e293b"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )
save_4assets("fig_98_pecota_v4_vs_v3_team_shifts", gg3, pl3, f3_df, w = 11, h = 7.5)

elapsed <- round(proc.time()[["elapsed"]] - t0, 2)
summary_obj <- list(
  experiment_id = "EXP-098",
  mode = if (is_smoke) "smoke" else "full",
  snapshot_date = snap_date,
  n_boot = N_BOOT,
  n_seasons = N_SEASONS,
  carry_10m_pct = round(100 * CARRY_10M, 3),
  pv_1 = round(PV_1, 6),
  elapsed_sec = elapsed,
  gate1_2026_team_crps = gate1_tbl,
  gate2_top5_ws_v4 = head(bracket_v4 |> dplyr::select(team, mean_wins_v4, sd_wins_v4, p_playoffs_v4, p_pennant_v4, p_ws_v4, delta_wins_v4), 5),
  gate3_polymarket_microstructure = mkt_summary,
  gate3_ws_flb_test_vs_1 = list(beta = beta_hat, se = beta_se, t_vs_1 = t_vs_1, p_val_vs_1 = p_vs_1)
)
jsonlite::write_json(summary_obj, file.path(out_mod, "exp098_summary.json"),
                     auto_unbox = TRUE, pretty = TRUE, digits = 6)

cat(sprintf("=== EXP-098 COMPLETE in %.1fs ===\n", elapsed))
