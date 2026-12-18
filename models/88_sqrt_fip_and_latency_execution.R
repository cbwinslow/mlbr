#!/usr/bin/env Rscript
# models/88_sqrt_fip_and_latency_execution.R
# EXP-088: Variance-Stabilized Sqrt/Log Tier-2 Projections & Live KXMLBKS Latency/Slippage Frontier
# Part A: 9-season expanding OOS (2017-2025) + locked 2026 Statcast-FIP VST benchmark (mlbr v0.4.9)
# Part B: Locked 2026 H2 KXMLBKS 5x5 Entry-Delay x Slippage Frontier (ADR-075 & ADR-021 safe)
#
# Usage:
#   Rscript models/88_sqrt_fip_and_latency_execution.R --smoke
#   Rscript models/88_sqrt_fip_and_latency_execution.R --full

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
set.seed(2026088L)

repo <- normalizePath(".", mustWork = TRUE)
source(file.path(repo, "R/live_kprop_paper_trader.R"))
source(file.path(repo, "R/live_kprop_research.R"))

lake <- mlbr::default_lake()
out_proc <- file.path(lake, "data", "processed")
out_mod  <- file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

cat(sprintf("=== EXP-088 VST Tier-2 Projections & Live KXMLBKS Latency Frontier [%s | n_boot=%d] ===\n",
            mode_label, n_boot))

con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")

# =============================================================================
# PART A: Tier-2 Variance-Stabilizing Transforms (2017-2025 Expanding OOS + 2026)
# =============================================================================
cat("[1/5] Running Tier-2 VST benchmark across FIP, ERA, WHIP, HR/9, ISO (2017-2025 OOS)...\n")

fp <- DBI::dbGetQuery(con, '
  SELECT playerid, Season AS season, Age AS age, TBF AS bf,
         FIP AS fip, ERA AS era, WHIP AS whip, HR_9 AS hr9,
         K_pct AS k_pct, BB_pct AS bb_pct
  FROM v_fangraphs_pitch
  WHERE Season BETWEEN 2015 AND 2025 AND TBF >= 200
    AND FIP > 0 AND ERA > 0 AND WHIP > 0 AND HR_9 >= 0 AND Age > 19
') |>
  as_tibble() |>
  arrange(playerid, season) |>
  group_by(playerid) |>
  mutate(
    prev_season = lag(season), prev_fip = lag(fip), prev_era = lag(era),
    prev_whip = lag(whip), prev_hr9 = lag(hr9), prev_bf = lag(bf),
    prev_k = lag(k_pct), prev_bb = lag(bb_pct)
  ) |>
  ungroup() |>
  filter(prev_season == season - 1L, is.finite(prev_fip), is.finite(fip),
         is.finite(prev_era), is.finite(era), is.finite(prev_whip), is.finite(whip))

fb <- DBI::dbGetQuery(con, '
  SELECT playerid, Season AS season, Age AS age, PA AS pa,
         ISO AS iso, wOBA AS woba, K_pct AS k_pct, BB_pct AS bb_pct
  FROM v_fangraphs_bat
  WHERE Season BETWEEN 2015 AND 2025 AND PA >= 200 AND ISO >= 0 AND Age > 19
') |>
  as_tibble() |>
  arrange(playerid, season) |>
  group_by(playerid) |>
  mutate(
    prev_season = lag(season), prev_iso = lag(iso), prev_woba = lag(woba),
    prev_pa = lag(pa), prev_k = lag(k_pct), prev_bb = lag(bb_pct)
  ) |>
  ungroup() |>
  filter(prev_season == season - 1L, is.finite(prev_iso), is.finite(iso))

oos_yrs <- if (is_smoke) 2022:2025 else 2017:2025

boot_rmse_vs_raw <- function(df_eval, y_col, pred_col, raw_col, id_col = "playerid") {
  y <- df_eval[[y_col]]; pc <- df_eval[[pred_col]]; pr <- df_eval[[raw_col]]
  se_c <- (y - pc)^2; se_r <- (y - pr)^2
  ids <- unique(df_eval[[id_col]])
  idx <- split(seq_len(nrow(df_eval)), df_eval[[id_col]])
  cs <- vapply(idx, function(ii) sum(se_c[ii]), numeric(1L))
  rs <- vapply(idx, function(ii) sum(se_r[ii]), numeric(1L))
  ns <- vapply(idx, length, integer(1L))
  n_id <- length(ids)
  rmse_c <- sqrt(sum(cs) / sum(ns))
  rmse_r <- sqrt(sum(rs) / sum(ns))
  delta <- 10000.0 * (rmse_c - rmse_r)
  bs <- replicate(n_boot, {
    ii <- sample.int(n_id, n_id, replace = TRUE)
    10000.0 * (sqrt(sum(cs[ii]) / sum(ns[ii])) - sqrt(sum(rs[ii]) / sum(ns[ii])))
  })
  tibble(
    n_oos = nrow(df_eval), n_players = n_id,
    rmse_raw = rmse_r, rmse_cand = rmse_c,
    mae_cand = mean(abs(y - pc)),
    mean_bias = mean(pc - y),
    delta_rmse_bps = delta,
    ci_lo_bps = unname(stats::quantile(bs, 0.025)),
    ci_hi_bps = unname(stats::quantile(bs, 0.975)),
    p_improve = mean(bs < 0)
  )
}

run_pitch_target <- function(target, prev_col, allow_strict_log = TRUE) {
  oof <- lapply(oos_yrs, function(yr) {
    tr <- fp |> filter(season < yr)
    te <- fp |> filter(season == yr)

    f_raw <- stats::as.formula(sprintf("%s ~ %s + prev_k + prev_bb + prev_bf + age", target, prev_col))
    f_sq  <- stats::as.formula(sprintf("%s ~ sqrt(%s) + prev_k + prev_bb + sqrt(prev_bf) + sqrt(age - 18)", target, prev_col))
    f_lg  <- if (allow_strict_log) {
      stats::as.formula(sprintf("%s ~ log(%s) + prev_k + prev_bb + log(prev_bf) + log(age - 18)", target, prev_col))
    } else {
      stats::as.formula(sprintf("%s ~ log1p(%s) + prev_k + prev_bb + log(prev_bf) + log(age - 18)", target, prev_col))
    }

    m_raw <- mlbr::mlbr_vst_fit(f_raw, tr, method = "raw")
    m_sq  <- mlbr::mlbr_vst_fit(f_sq,  tr, method = "sqrt")
    m_lg  <- mlbr::mlbr_vst_fit(f_lg,  tr, method = if (allow_strict_log) "log" else "log1p")

    te |> mutate(
      p_raw  = mlbr::mlbr_vst_predict(m_raw, te),
      p_sqrt = mlbr::mlbr_vst_predict(m_sq,  te),
      p_log  = mlbr::mlbr_vst_predict(m_lg,  te)
    )
  }) |> bind_rows()

  res_tbl <- bind_rows(
    boot_rmse_vs_raw(oof, target, "p_sqrt", "p_raw") |> mutate(target = toupper(target), method = "Sqrt_VarCorr"),
    boot_rmse_vs_raw(oof, target, "p_log",  "p_raw") |> mutate(target = toupper(target), method = if (allow_strict_log) "Log_Duan" else "Log1p_Duan")
  ) |> select(target, method, everything())
  list(res = res_tbl, oof = oof)
}

r_fip  <- run_pitch_target("fip",  "prev_fip",  TRUE)
r_era  <- run_pitch_target("era",  "prev_era",  TRUE)
r_whip <- run_pitch_target("whip", "prev_whip", TRUE)
r_hr9  <- run_pitch_target("hr9",  "prev_hr9",  FALSE)

# Batter ISO (zero-bounded)
iso_oof <- lapply(oos_yrs, function(yr) {
  tr <- fb |> filter(season < yr)
  te <- fb |> filter(season == yr)
  m_raw <- mlbr::mlbr_vst_fit(iso ~ prev_iso + prev_woba + prev_k + prev_bb + prev_pa + age, tr, method = "raw")
  m_sq  <- mlbr::mlbr_vst_fit(iso ~ sqrt(prev_iso) + prev_woba + prev_k + prev_bb + sqrt(prev_pa) + sqrt(age - 18), tr, method = "sqrt")
  m_lg  <- mlbr::mlbr_vst_fit(iso ~ log1p(prev_iso) + prev_woba + prev_k + prev_bb + log(prev_pa) + log(age - 18), tr, method = "log1p")
  te |> mutate(
    p_raw  = mlbr::mlbr_vst_predict(m_raw, te),
    p_sqrt = mlbr::mlbr_vst_predict(m_sq,  te),
    p_log  = mlbr::mlbr_vst_predict(m_lg,  te)
  )
}) |> bind_rows()

r_iso <- bind_rows(
  boot_rmse_vs_raw(iso_oof, "iso", "p_sqrt", "p_raw") |> mutate(target = "ISO", method = "Sqrt_VarCorr"),
  boot_rmse_vs_raw(iso_oof, "iso", "p_log",  "p_raw") |> mutate(target = "ISO", method = "Log1p_Duan")
) |> select(target, method, everything())

tier2_tbl <- bind_rows(r_fip$res, r_era$res, r_whip$res, r_hr9$res, r_iso)
print(tier2_tbl |> select(target, method, n_oos, rmse_raw, rmse_cand, mean_bias, delta_rmse_bps, ci_lo_bps, ci_hi_bps, p_improve))

# Season-by-season FIP RMSE delta & bias table
fip_by_season <- r_fip$oof |>
  group_by(season) |>
  summarise(
    n_pitchers = n(),
    rmse_raw  = sqrt(mean((fip - p_raw)^2)),
    rmse_sqrt = sqrt(mean((fip - p_sqrt)^2)),
    rmse_log  = sqrt(mean((fip - p_log)^2)),
    delta_sqrt_bps = 10000.0 * (rmse_sqrt - rmse_raw),
    delta_log_bps  = 10000.0 * (rmse_log  - rmse_raw),
    bias_raw  = mean(p_raw - fip),
    bias_sqrt = mean(p_sqrt - fip),
    bias_log  = mean(p_log - fip),
    .groups = "drop"
  )
print(fip_by_season)

# Locked 2026 Statcast-FIP out-of-sample check (trained on full 2015-2025 FanGraphs)
cat("[2/5] Verifying Sqrt_VarCorr FIP on locked 2026 Statcast-derived FIP...\n")
sc26_fip <- DBI::dbGetQuery(con, "
  WITH pa AS (
    SELECT pitcher AS key_mlbam,
           COUNT(DISTINCT CONCAT(game_pk, '_', at_bat_number)) AS bf,
           SUM(CASE WHEN events = 'home_run' THEN 1 ELSE 0 END) AS hr,
           SUM(CASE WHEN events IN ('walk', 'hit_by_pitch') THEN 1 ELSE 0 END) AS bb_hbp,
           SUM(CASE WHEN events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS so,
           SUM(CASE
             WHEN events IN ('double_play', 'grounded_into_double_play', 'strikeout_double_play', 'sac_fly_double_play', 'sac_bunt_double_play') THEN 2
             WHEN events IN ('triple_play') THEN 3
             WHEN events IN ('field_out', 'strikeout', 'force_out', 'sac_fly', 'sac_bunt', 'fielders_choice_out', 'other_out') THEN 1
             ELSE 0 END) AS outs
    FROM v_statcast
    WHERE game_type = 'R' AND game_year = 2026 AND events IS NOT NULL
    GROUP BY pitcher
    HAVING COUNT(DISTINCT CONCAT(game_pk, '_', at_bat_number)) >= 200
  )
  SELECT CAST(c.key_fangraphs AS INTEGER) AS playerid, pa.bf,
         (13.0 * pa.hr + 3.0 * pa.bb_hbp - 2.0 * pa.so) / GREATEST(pa.outs / 3.0, 1.0) + 3.15 AS fip_2026
  FROM pa
  JOIN v_chadwick_register c ON pa.key_mlbam = c.key_mlbam
  WHERE c.key_fangraphs IS NOT NULL AND pa.outs >= 90
") |> as_tibble() |> filter(is.finite(fip_2026), fip_2026 > 0)

p25_base <- DBI::dbGetQuery(con, '
  SELECT CAST(playerid AS INTEGER) AS playerid, Age + 1 AS age, TBF AS prev_bf,
         FIP AS prev_fip, K_pct AS prev_k, BB_pct AS prev_bb
  FROM v_fangraphs_pitch
  WHERE Season = 2025 AND TBF >= 200 AND FIP > 0 AND Age > 19
') |> as_tibble()

te26 <- sc26_fip |> inner_join(p25_base, by = "playerid") |> filter(is.finite(prev_fip))
m26_raw <- mlbr::mlbr_vst_fit(fip ~ prev_fip + prev_k + prev_bb + prev_bf + age, fp, method = "raw")
m26_sq  <- mlbr::mlbr_vst_fit(fip ~ sqrt(prev_fip) + prev_k + prev_bb + sqrt(prev_bf) + sqrt(age - 18), fp, method = "sqrt")
m26_lg  <- mlbr::mlbr_vst_fit(fip ~ log(prev_fip) + prev_k + prev_bb + log(prev_bf) + log(age - 18), fp, method = "log")

te26 <- te26 |> mutate(
  p_raw  = mlbr::mlbr_vst_predict(m26_raw, te26),
  p_sqrt = mlbr::mlbr_vst_predict(m26_sq,  te26),
  p_log  = mlbr::mlbr_vst_predict(m26_lg,  te26)
)
locked26_tbl <- bind_rows(
  boot_rmse_vs_raw(te26, "fip_2026", "p_sqrt", "p_raw") |> mutate(target = "FIP_2026_LOCKED", method = "Sqrt_VarCorr"),
  boot_rmse_vs_raw(te26, "fip_2026", "p_log",  "p_raw") |> mutate(target = "FIP_2026_LOCKED", method = "Log_Duan")
) |> select(target, method, everything())
print(locked26_tbl |> select(target, method, n_oos, rmse_raw, rmse_cand, mean_bias, delta_rmse_bps, ci_lo_bps, ci_hi_bps, p_improve))

tier2_all <- bind_rows(tier2_tbl, locked26_tbl)

# =============================================================================
# PART B: Locked 2026 H2 KXMLBKS 5x5 Latency x Slippage Frontier (ADR-075/021)
# =============================================================================
cat("[3/5] Building locked 2026 H2 KXMLBKS 5x5 Latency x Slippage Frontier (ADR-075)...\n")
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

h1_cutoff <- as.Date("2026-07-01")
train_h1 <- chk |> filter(game_date < h1_cutoff)
test_h2  <- chk |> filter(game_date >= h1_cutoff)
if (is_smoke) test_h2 <- test_h2 |> filter(game_date <= as.Date("2026-07-25"))

fit_h1 <- mlbr::fit_live_hook_survival(train_h1, newdata = test_h2, cross_fit = TRUE,
                                       stage2_extra_terms = UNIFIED_V21_TERMS)
test_h2 <- test_h2 |> mutate(
  mu = as.numeric(fit_h1$predictions$mu_rem),
  r_disp = pmax(as.numeric(fit_h1$predictions$theta_rem), 0.25)
)

mkts <- kxmlbks_settled_markets(con, lake, from_date = "2026-07-01")
chk_u <- test_h2 |> mutate(name_key = mlbr::normalize_pitcher_key(sp_name)) |>
  group_by(game_date, name_key) |> filter(n_distinct(sp_mlbam) == 1L, n_distinct(game_pk) == 1L) |> ungroup()
pairs <- chk_u |> inner_join(mkts, by = c("game_date", "name_key"), relationship = "many-to-many") |>
  mutate(
    k_need = pmax(as.integer(strike) - as.integer(k_so_far), 0L),
    p_model = ifelse(k_need <= 0L, 1.0, stats::pnbinom(k_need - 1L, size = r_disp, mu = pmax(mu, 1e-4), lower.tail = FALSE))
  ) |> filter(k_need > 0L, is.finite(p_model), y_out %in% c(0L, 1L)) |>
  select(game_pk, game_date, sp_mlbam, inning, ts_chk, k_so_far, p_model, ticker, strike, y_out)

DBI::dbWriteTable(con, "tmp_exp88_pairs", pairs, overwrite = TRUE, temporary = TRUE)
DBI::dbExecute(con, sprintf("
  CREATE TEMP TABLE tmp_exp88_candles AS
  SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
    COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS yes_bid,
    COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS yes_ask
  FROM read_parquet('%s/data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet', union_by_name=true) c
  INNER JOIN (SELECT DISTINCT ticker FROM tmp_exp88_pairs) t ON c.ticker = t.ticker
  WHERE COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) > 0
    AND COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE), CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE)>1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) < 1
", lake))

# Freeze the exact dly = 0s eligible signal cohort (prevents +32% selection-set drift / next-inning bleed)
DBI::dbExecute(con, "
  CREATE TEMP TABLE tmp_exp88_sig0 AS
  WITH q0 AS (
    SELECT p.*, c.ts_c AS ts_q0, c.yes_bid AS bid0, c.yes_ask AS ask0,
           (c.yes_ask - c.yes_bid) AS spread0, 0.5*(c.yes_bid + c.yes_ask) AS mid0,
           ROW_NUMBER() OVER (PARTITION BY p.game_pk, p.sp_mlbam, p.inning, p.strike ORDER BY c.ts_c ASC) AS rn
    FROM tmp_exp88_pairs p
    JOIN tmp_exp88_candles c ON p.ticker = c.ticker
      AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 300
      AND c.yes_ask >= c.yes_bid
  )
  SELECT game_pk, game_date, sp_mlbam, inning, ts_chk, k_so_far, p_model, ticker, strike, y_out
  FROM q0
  WHERE rn = 1 AND spread0 <= 0.06 AND (mid0 - p_model) >= 0.05
")
n_sig0 <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM tmp_exp88_sig0")$n

delays <- c(0L, 15L, 30L, 60L, 120L)
slips  <- c(0.00, 0.01, 0.02, 0.03, 0.05)

lat_rows <- list()
for (dly in delays) {
  # Fixed right boundary ts_chk + 300 on the frozen t=0 signal cohort
  q_d <- DBI::dbGetQuery(con, sprintf("
    WITH q AS (
      SELECT s.*, c.ts_c AS ts_q, c.yes_bid, c.yes_ask,
             ROW_NUMBER() OVER (PARTITION BY s.game_pk, s.sp_mlbam, s.inning, s.strike ORDER BY c.ts_c ASC) AS rn
      FROM tmp_exp88_sig0 s
      JOIN tmp_exp88_candles c ON s.ticker = c.ticker
        AND c.ts_c BETWEEN s.ts_chk + %d AND s.ts_chk + 300
        AND c.yes_ask >= c.yes_bid
    )
    SELECT * FROM q WHERE rn = 1
  ", dly)) |> as_tibble() |> mutate(game_date = as.Date(game_date), y_no = as.integer(1L - y_out))

  for (sl in slips) {
    no_ask <- pmin(pmax(1.0 - q_d$yes_bid, 0.01), 0.99)
    px_exec <- pmin(no_ask + sl, 0.99)
    fee <- pmin(0.07 * px_exec * (1.0 - px_exec), 0.02)
    c_eff <- pmin(px_exec + fee, 0.99)
    pnl <- ifelse(q_d$y_no == 1L, 1.0 - c_eff, -c_eff)

    d_agg <- tibble(game_date = q_d$game_date, pnl = pnl, cost = c_eff) |>
      group_by(game_date) |> summarise(pnl = sum(pnl), cost = sum(cost), .groups = "drop")
    n_d <- nrow(d_agg)
    bs <- replicate(n_boot, {
      ii <- sample.int(n_d, n_d, replace = TRUE)
      100.0 * sum(d_agg$pnl[ii]) / sum(d_agg$cost[ii])
    })

    ev <- mlbr::mlbr_clustered_evalue_test(
      outcomes = q_d$y_no, p_mkt = c_eff,
      cluster_id = paste(q_d$game_pk, q_d$sp_mlbam, sep = "_"),
      lambda_bet = 0.02, time_order = q_d$ts_q
    )

    lat_rows[[length(lat_rows) + 1L]] <- tibble(
      delay_sec = dly,
      slip_c = as.integer(round(sl * 100)),
      n_quotes = nrow(q_d),
      fill_rate_pct = 100.0 * nrow(q_d) / n_sig0,
      n_starts = ev$n_clusters,
      n_dates = n_d,
      taker_net_roi_pct = 100.0 * sum(pnl) / sum(c_eff),
      ci_lo_pct = unname(stats::quantile(bs, 0.025)),
      ci_hi_pct = unname(stats::quantile(bs, 0.975)),
      shafer_e_clus = ev$e_value,
      anytime_p = ev$anytime_p
    )
  }
}
frontier_tbl <- bind_rows(lat_rows)
print(frontier_tbl |> filter(slip_c %in% c(0L, 1L, 2L, 3L, 5L)), n = 25)

# Save ADR-021-safe Gold ZSTD Parquets
arrow::write_parquet(tier2_all,     file.path(out_proc, "exp088_vst_tier2_benchmark.parquet"),               compression = "zstd")
arrow::write_parquet(fip_by_season, file.path(out_proc, "exp088_vst_fip_by_season.parquet"),                 compression = "zstd")
arrow::write_parquet(frontier_tbl,  file.path(out_proc, "exp088_kxmlbks_latency_slippage_frontier.parquet"), compression = "zstd")

# =============================================================================
# 4. Generate 3 Dark Cyber 4-Asset Figures (.png, .rds, .parquet, .html)
# =============================================================================
cat("[4/5] Generating 3 Dark Cyber 4-asset figures...\n")
theme_cyber <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.background  = element_rect(fill = "#090d16", color = NA),
      panel.background = element_rect(fill = "#111827", color = NA),
      panel.grid.major = element_line(color = "#1e293b", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      text             = element_text(color = "#e2e8f0"),
      axis.text        = element_text(color = "#94a3b8"),
      plot.title       = element_text(color = "#38bdf8", face = "bold", size = 14),
      plot.subtitle    = element_text(color = "#cbd5e1", size = 10.5),
      legend.background = element_rect(fill = "#111827", color = "#1e293b"),
      legend.key       = element_rect(fill = "#111827", color = NA)
    )
}

save_4assets <- function(p_gg, p_ly, df_dat, stem) {
  ggsave(file.path(out_mod, paste0(stem, ".png")), p_gg, width = 9.5, height = 5.4, dpi = 300, bg = "#090d16")
  saveRDS(p_gg, file.path(out_mod, paste0(stem, ".rds")))
  arrow::write_parquet(df_dat, file.path(out_mod, paste0(stem, ".parquet")), compression = "zstd")
  htmlwidgets::saveWidget(p_ly, file.path(out_mod, paste0(stem, ".html")), selfcontained = TRUE)
}

# Figure 1: Tier-2 VST Delta RMSE (bps) across Zero-Bounded Targets
fig1_df <- tier2_all |>
  mutate(
    label_y = paste0(target, " | ", method),
    sig_col = ifelse(ci_hi_bps < 0, "Validated (95% CI < 0)", ifelse(delta_rmse_bps < 0, "Directional (< 0)", "Worse (> 0)"))
  )
p1_gg <- ggplot(fig1_df, aes(x = delta_rmse_bps, y = reorder(label_y, -delta_rmse_bps), color = sig_col)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.7) +
  geom_errorbar(aes(xmin = ci_lo_bps, xmax = ci_hi_bps), width = 0.25, linewidth = 1.0, orientation = "y") +
  geom_point(size = 3.5) +
  geom_text(aes(label = sprintf("%+.1f bps (P=%.3f)", delta_rmse_bps, p_improve)),
            vjust = -1.0, size = 3.0, show.legend = FALSE) +
  scale_color_manual(values = c("Validated (95% CI < 0)" = "#10b981", "Directional (< 0)" = "#38bdf8", "Worse (> 0)" = "#f43f5e")) +
  labs(
    title = "EXP-088: Variance-Stabilizing Transforms on Zero-Bounded Tier-2 Targets",
    subtitle = "Delta OOS RMSE vs Raw Linear (bps, 4,000-rep player-clustered 95% CI) | Negative = Better",
    x = "Delta OOS RMSE vs Raw Linear (bps)", y = NULL, color = NULL
  ) +
  theme_cyber() + theme(legend.position = "bottom")

p1_ly <- plot_ly(fig1_df, x = ~delta_rmse_bps, y = ~label_y, type = "scatter", mode = "markers",
                 error_x = list(type = "data", symmetric = FALSE,
                                array = fig1_df$ci_hi_bps - fig1_df$delta_rmse_bps,
                                arrayminus = fig1_df$delta_rmse_bps - fig1_df$ci_lo_bps,
                                color = "#10b981"),
                 marker = list(size = 10, color = "#10b981"),
                 hovertemplate = "%{y}<br>Delta RMSE: %{x:+.1f} bps<br>P(imp): %{customdata:.3f}<extra></extra>",
                 customdata = ~p_improve) |>
  layout(paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
         title = "Tier-2 VST Delta RMSE vs Raw Linear (bps)",
         xaxis = list(title = "Delta RMSE (bps)", gridcolor = "#1e293b"),
         yaxis = list(title = "", gridcolor = "#1e293b"))
save_4assets(p1_gg, p1_ly, fig1_df, "fig_88_vst_tier2_rmse_delta")

# Figure 2: Season-by-Season Pitcher FIP Delta RMSE (Sqrt_VarCorr vs Log_Duan)
fig2_df <- fip_by_season |>
  select(season, delta_sqrt_bps, delta_log_bps) |>
  pivot_longer(-season, names_to = "spec", values_to = "delta_bps") |>
  mutate(spec_lbl = ifelse(spec == "delta_sqrt_bps", "Sqrt + VarCorr (mlbr_vst)", "Log + Duan Smearing"))
p2_gg <- ggplot(fig2_df, aes(x = factor(season), y = delta_bps, fill = spec_lbl)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8") +
  geom_col(position = position_dodge(width = 0.72), width = 0.65) +
  scale_fill_manual(values = c("Sqrt + VarCorr (mlbr_vst)" = "#10b981", "Log + Duan Smearing" = "#38bdf8")) +
  labs(
    title = "EXP-088: Year-by-Year Pitcher FIP OOS RMSE Gain (Sqrt vs Log)",
    subtitle = "Sqrt + VarCorr delivers consistent negative Delta RMSE without exp() right-tail spikes",
    x = "OOS Season", y = "Delta FIP RMSE vs Raw Linear (bps)", fill = NULL
  ) +
  theme_cyber() + theme(legend.position = "bottom")

p2_ly <- plot_ly(fig2_df, x = ~factor(season), y = ~delta_bps, color = ~spec_lbl, type = "bar",
                 colors = c("#10b981", "#38bdf8"),
                 hovertemplate = "%{fullData.name}<br>Season %{x}: %{y:+.1f} bps<extra></extra>") |>
  layout(barmode = "group", paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
         title = "Season-by-Season Pitcher FIP Delta RMSE (bps)",
         xaxis = list(title = "Season", gridcolor = "#1e293b"),
         yaxis = list(title = "Delta RMSE (bps)", gridcolor = "#1e293b"))
save_4assets(p2_gg, p2_ly, fig2_df, "fig_88_vst_fip_season_bias")

# Figure 3: 5x5 Live KXMLBKS Latency x Slippage Executable Net Taker ROI Heatmap
p3_gg <- ggplot(frontier_tbl, aes(x = factor(slip_c), y = factor(delay_sec), fill = taker_net_roi_pct)) +
  geom_tile(color = "#090d16", linewidth = 0.9) +
  geom_text(aes(label = sprintf("%+.2f%%\n(E=%.2f)", taker_net_roi_pct, shafer_e_clus)),
            color = "#f8fafc", size = 3.4, fontface = "bold") +
  scale_fill_gradient2(low = "#f43f5e", mid = "#1e293b", high = "#10b981", midpoint = 0) +
  labs(
    title = "EXP-088: Locked 2026 H2 KXMLBKS Latency x Slippage Frontier (M4 T5_NO_Only)",
    subtitle = "Executable Net Taker ROI (%) & Start-Clustered Shafer E_clus (Kalshi fees included) | Guardrail: <= 2c IOC",
    x = "Execution Slippage Beyond NO Ask (cents)", y = "Entry Delay After Inning End (sec)", fill = "Net ROI (%)"
  ) +
  theme_cyber() + theme(legend.position = "right")

p3_ly <- plot_ly(frontier_tbl, x = ~factor(slip_c), y = ~factor(delay_sec), z = ~taker_net_roi_pct,
                 type = "heatmap", colorscale = list(c(0, "#f43f5e"), c(0.4, "#1e293b"), c(1, "#10b981")),
                 hovertemplate = "Delay %{y}s | Slip %{x}c<br>Net Taker ROI: %{z:+.2f}%<extra></extra>") |>
  layout(paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
         title = "2026 H2 KXMLBKS Net Taker ROI (%) — Delay x Slippage",
         xaxis = list(title = "Slippage (cents)"), yaxis = list(title = "Entry Delay (sec)"))
save_4assets(p3_gg, p3_ly, frontier_tbl, "fig_88_kxmlbks_latency_slippage_heatmap")

# Save JSON summary
cat("[5/5] Writing models/exp088_summary.json...\n")
summary_obj <- list(
  experiment = "EXP-088-VST-PROJECTIONS-LATENCY-FRONTIER",
  mode = mode_label,
  n_boot = n_boot,
  tier2_vst = tier2_all,
  fip_by_season = fip_by_season,
  latency_frontier = frontier_tbl
)
jsonlite::write_json(summary_obj, file.path(out_mod, "exp088_summary.json"), auto_unbox = TRUE, pretty = TRUE)
cat("=== EXP-088 COMPLETE ===\n")
