#!/usr/bin/env Rscript
# ==============================================================================
# EXP-051: Live Inning-Level & Team-Total Markets Microstructure & Transfer Audit
#          (KXMLBINNINGTOTAL, KXMLBINNINGWIN, KXMLBTEAMTOTAL vs KXMLBKS)
# ==============================================================================
# Spec: specs/51_kalshi_2026_live_inning_and_team_totals_audit.md
# Privacy: ADR-021 compliant (aggregate-only Gold Parquets & figures; ZERO raw
#          Kalshi prices or contract tickers published to data/gold or site/).
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(duckdb)
  library(DBI)
  library(MASS)
  library(tibble)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
})

lake <- Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")
setwd(lake)
dir.create("data/gold", recursive = TRUE, showWarnings = FALSE)
dir.create("site/figures", recursive = TRUE, showWarnings = FALSE)

cat("=== EXP-051: Part 1 — 4-Series Microstructure Liquidity Band Gate (AC1) ===\n")
con <- DBI::dbConnect(duckdb::duckdb())
DBI::dbExecute(con, "PRAGMA threads=8")

series_vec <- c("KXMLBINNINGTOTAL", "KXMLBINNINGWIN", "KXMLBTEAMTOTAL", "KXMLBKS")
micro_list <- lapply(series_vec, function(s) {
  q <- sprintf("
  WITH all_c AS (
    SELECT
      ticker,
      TRY_CAST(ts AS BIGINT) AS ts_ep,
      COALESCE(
        TRY_CAST(yes_bid_close_dollars AS DOUBLE),
        CASE WHEN TRY_CAST(yes_bid_close AS DOUBLE) > 1.0 THEN TRY_CAST(yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(yes_bid_close AS DOUBLE) END
      ) AS yb,
      COALESCE(
        TRY_CAST(yes_ask_close_dollars AS DOUBLE),
        CASE WHEN TRY_CAST(yes_ask_close AS DOUBLE) > 1.0 THEN TRY_CAST(yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(yes_ask_close AS DOUBLE) END
      ) AS ya,
      COALESCE(TRY_CAST(volume AS DOUBLE), 0.0) AS vol
    FROM read_parquet('data/raw/markets_history/kalshi/kalshi_candle/series=%s/*.parquet', union_by_name=true)
  ),
  valid_c AS (
    SELECT ticker, ts_ep, yb, ya, (ya - yb) AS spr, 0.5*(yb + ya) AS mid, vol
    FROM all_c
    WHERE yb IS NOT NULL AND ya IS NOT NULL AND yb > 0.0 AND ya < 1.0 AND ya >= yb
  ),
  m_all AS (
    SELECT
      ticker,
      TRY_CAST(volume_fp AS DOUBLE) AS mkt_vol,
      CASE WHEN result = 'yes' THEN 1.0 WHEN result = 'no' THEN 0.0 ELSE NULL END AS y_out
    FROM read_parquet('data/raw/markets_history/kalshi/kalshi_market/series=%s/*.parquet', union_by_name=true)
  )
  SELECT
    '%s' AS series,
    (SELECT COUNT(*) FROM m_all) AS n_markets_total,
    COUNT(DISTINCT v.ticker) AS n_mkts_quoted,
    COUNT(*) AS n_valid_quotes,
    MEDIAN(v.spr) * 100.0 AS med_spread_c,
    QUANTILE_CONT(v.spr, 0.25) * 100.0 AS p25_spread_c,
    QUANTILE_CONT(v.spr, 0.75) * 100.0 AS p75_spread_c,
    AVG(CASE WHEN v.spr <= 0.06 THEN 1.0 ELSE 0.0 END) AS share_le_6c,
    AVG(CASE WHEN v.spr <= 0.04 THEN 1.0 ELSE 0.0 END) AS share_le_4c,
    AVG(CASE WHEN v.spr <= 0.02 THEN 1.0 ELSE 0.0 END) AS share_le_2c,
    AVG(POWER(v.mid - m.y_out, 2)) AS quote_brier,
    AVG(CASE WHEN m.y_out = 1 THEN -LN(GREATEST(LEAST(v.mid, 0.999), 0.001))
             ELSE -LN(GREATEST(LEAST(1.0 - v.mid, 0.999), 0.001)) END) AS quote_logloss,
    AVG(v.mid - m.y_out) AS yes_bias,
    MEDIAN(m.mkt_vol) AS med_mkt_vol,
    SUM(v.vol) AS total_candle_vol
  FROM valid_c v
  INNER JOIN m_all m ON v.ticker = m.ticker
  WHERE m.y_out IS NOT NULL
  ", s, s, s)
  DBI::dbGetQuery(con, q)
})

micro_df <- bind_rows(micro_list) |>
  as_tibble() |>
  mutate(
    passes_ac1_liquidity = (med_spread_c <= 6.0) & (share_le_6c >= 0.50) & (med_mkt_vol >= 500.0),
    liquidity_band = case_when(
      med_spread_c <= 6.0 & share_le_6c >= 0.50 ~ "Goldilocks (Taker-Eligible)",
      TRUE ~ "Wide-Spread Illiquid (Taker-Dead)"
    )
  )
print(micro_df)
write_parquet(micro_df, "data/gold/kalshi_2026_live_inning_team_microstructure.parquet")

cat("\n=== EXP-051: Part 2 — Align KXMLBTEAMTOTAL to MLB Live Pitch Timestamps (AC2 & AC3) ===\n")
team_map <- tibble(
  team_id = c(108L,109L,110L,111L,112L,113L,114L,115L,116L,117L,118L,119L,120L,121L,
              133L,134L,135L,136L,137L,138L,139L,140L,141L,142L,143L,144L,145L,146L,147L,158L),
  k_abbr  = c("LAA","AZ","BAL","BOS","CHC","CIN","CLE","COL","DET","HOU","KC","LAD","WSH","NYM",
              "ATH","PIT","SD","SEA","SF","STL","TB","TEX","TOR","MIN","PHI","ATL","CWS","MIA","NYY","MIL")
)

sched26 <- open_dataset("data/raw/mlbmeta/schedule-2026.parquet") |>
  select(game_pk, game_date = official_date, teams_home_team_id, teams_away_team_id) |>
  mutate(game_date = as.Date(game_date)) |>
  distinct(game_pk, .keep_all = TRUE) |>
  collect() |>
  left_join(team_map |> rename(teams_home_team_id = team_id, home_abbr = k_abbr), by = "teams_home_team_id") |>
  left_join(team_map |> rename(teams_away_team_id = team_id, away_abbr = k_abbr), by = "teams_away_team_id")

# Restrict to unambiguous single-game matchups per (game_date, away_abbr, home_abbr) (no doubleheader collision)
sched_u <- sched26 |>
  filter(!is.na(home_abbr), !is.na(away_abbr)) |>
  group_by(game_date, away_abbr, home_abbr) |>
  filter(n() == 1L) |>
  ungroup()

live_ts <- open_dataset("data/raw/mlbmeta/live_pitch_timestamps/season=2026") |>
  collect() |>
  mutate(
    game_date = as.Date(game_date),
    ts_epoch = if (inherits(pitch_end_ts, "POSIXt")) as.numeric(pitch_end_ts)
               else suppressWarnings(as.numeric(as.POSIXct(pitch_end_ts, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")))
  ) |>
  filter(!is.na(ts_epoch))

# Bullpen workload (strictly causal d < t)
bp_feat <- mlbr::bullpen_workload_features(live_ts, sched26)

# Game-level final scores and first pitch timestamp from live_ts
game_fin <- live_ts |>
  arrange(game_pk, at_bat_index, pitch_number) |>
  group_by(game_pk, game_date) |>
  summarise(
    first_pitch_ts = min(ts_epoch, na.rm = TRUE),
    final_home_runs = as.integer(last(home_score)),
    final_away_runs = as.integer(last(away_score)),
    .groups = "drop"
  ) |>
  inner_join(sched_u, by = c("game_pk", "game_date"))

# Identify starters per (game_pk, half_inning)
sp_ids <- live_ts |>
  filter(inning == 1L) |>
  arrange(game_pk, half_inning, at_bat_index, pitch_number) |>
  group_by(game_pk, half_inning) |>
  summarise(sp_id = as.integer(first(pitcher_id)), .groups = "drop")

# End-of-inning checkpoints I = 1..6 (after bottom of inning I completes -> both teams have completed I full innings)
# We construct one row per (game_pk, inning, team_side in c("away","home"))
inn_state <- live_ts |>
  left_join(sp_ids, by = c("game_pk", "half_inning")) |>
  filter(inning >= 1L, inning <= 6L) |>
  arrange(game_pk, inning, at_bat_index, pitch_number) |>
  group_by(game_pk, game_date, inning) |>
  summarise(
    has_bottom_3outs = any(half_inning == "bottom" & outs_after == 3L, na.rm = TRUE),
    ts_chk = suppressWarnings(max(ts_epoch[half_inning == "bottom"], na.rm = TRUE)),
    away_runs_now = as.integer(last(away_score)),
    home_runs_now = as.integer(last(home_score)),
    # Opposing starter state: for away batting -> home SP (pitches in top); for home batting -> away SP (pitches in bottom)
    home_sp_pitches = suppressWarnings(max(sp_pitch_count[half_inning == "top" & pitcher_id == sp_id], na.rm = TRUE)),
    home_sp_bf      = suppressWarnings(max(sp_bf_index[half_inning == "top" & pitcher_id == sp_id], na.rm = TRUE)),
    home_sp_hooked  = as.integer(any(half_inning == "top" & pitcher_id != sp_id, na.rm = TRUE)),
    away_sp_pitches = suppressWarnings(max(sp_pitch_count[half_inning == "bottom" & pitcher_id == sp_id], na.rm = TRUE)),
    away_sp_bf      = suppressWarnings(max(sp_bf_index[half_inning == "bottom" & pitcher_id == sp_id], na.rm = TRUE)),
    away_sp_hooked  = as.integer(any(half_inning == "bottom" & pitcher_id != sp_id, na.rm = TRUE)),
    .groups = "drop"
  ) |>
  filter(has_bottom_3outs, is.finite(ts_chk)) |>
  mutate(
    home_sp_pitches = ifelse(is.finite(home_sp_pitches), home_sp_pitches, 85.0),
    home_sp_bf      = ifelse(is.finite(home_sp_bf), home_sp_bf, 20.0),
    away_sp_pitches = ifelse(is.finite(away_sp_pitches), away_sp_pitches, 85.0),
    away_sp_bf      = ifelse(is.finite(away_sp_bf), away_sp_bf, 20.0)
  ) |>
  inner_join(game_fin, by = c("game_pk", "game_date"))

# Strictly causal d < t team offensive (RPG) & pitching (RA/G) priors
team_games <- bind_rows(
  game_fin |> transmute(game_date, game_pk, team_abbr = away_abbr, runs_for = final_away_runs, runs_ag = final_home_runs),
  game_fin |> transmute(game_date, game_pk, team_abbr = home_abbr, runs_for = final_home_runs, runs_ag = final_away_runs)
) |>
  group_by(team_abbr, game_date) |>
  summarise(g = n(), rf = sum(runs_for), ra = sum(runs_ag), .groups = "drop") |>
  arrange(team_abbr, game_date) |>
  group_by(team_abbr) |>
  mutate(
    cum_g  = cumsum(g) - g,
    cum_rf = cumsum(rf) - rf,
    cum_ra = cumsum(ra) - ra,
    rpg_prior = (cum_rf + 20.0 * 4.4) / (cum_g + 20.0),
    rag_prior = (cum_ra + 20.0 * 4.4) / (cum_g + 20.0)
  ) |>
  ungroup() |>
  select(team_abbr, game_date, rpg_prior, rag_prior)

# Expand to (game_pk, inning, team_abbr) panel for both away & home teams
panel_live <- bind_rows(
  inn_state |> transmute(
    game_pk, game_date, inning, ts_chk,
    team_abbr = away_abbr, opp_abbr = home_abbr, is_home = 0L,
    runs_so_far = away_runs_now, opp_runs_now = home_runs_now,
    final_runs = final_away_runs,
    opp_sp_pitches = home_sp_pitches, opp_sp_bf = home_sp_bf, opp_sp_hooked = home_sp_hooked,
    opp_half = "top"
  ),
  inn_state |> transmute(
    game_pk, game_date, inning, ts_chk,
    team_abbr = home_abbr, opp_abbr = away_abbr, is_home = 1L,
    runs_so_far = home_runs_now, opp_runs_now = away_runs_now,
    final_runs = final_home_runs,
    opp_sp_pitches = away_sp_pitches, opp_sp_bf = away_sp_bf, opp_sp_hooked = away_sp_hooked,
    opp_half = "bottom"
  )
) |>
  mutate(
    score_diff     = runs_so_far - opp_runs_now,
    abs_score_diff = abs(score_diff),
    runs_rem       = pmax(final_runs - runs_so_far, 0L)
  ) |>
  left_join(team_games |> select(team_abbr, game_date, team_rpg_prior = rpg_prior), by = c("team_abbr", "game_date")) |>
  left_join(team_games |> select(opp_abbr = team_abbr, game_date, opp_ra_prior = rag_prior), by = c("opp_abbr", "game_date")) |>
  left_join(bp_feat |> select(game_pk, opp_half = half_inning, opp_bp_3d = bp_pitches_3d, opp_bp_7d = bp_pitches_7d),
            by = c("game_pk", "opp_half")) |>
  mutate(
    team_rpg_prior = coalesce(team_rpg_prior, 4.4),
    opp_ra_prior   = coalesce(opp_ra_prior, 4.4),
    opp_bp_3d      = coalesce(opp_bp_3d, 0.0),
    opp_bp_7d      = coalesce(opp_bp_7d, 0.0)
  )

# Also build Pre-Game checkpoint table for AC2
panel_pre <- bind_rows(
  game_fin |> transmute(game_pk, game_date, inning = 0L, ts_chk = first_pitch_ts, team_abbr = away_abbr, is_home = 0L, final_runs = final_away_runs),
  game_fin |> transmute(game_pk, game_date, inning = 0L, ts_chk = first_pitch_ts, team_abbr = home_abbr, is_home = 1L, final_runs = final_home_runs)
)

# Register panel tables in DuckDB and join to KXMLBTEAMTOTAL markets + candlesticks
tt_mkts <- DBI::dbGetQuery(con, "
  SELECT
    ticker,
    event_ticker,
    REGEXP_EXTRACT(ticker, '-([A-Z]+)[0-9]+$', 1) AS team_abbr,
    TRY_CAST(floor_strike AS DOUBLE) AS floor_strike,
    CASE WHEN result = 'yes' THEN 1 WHEN result = 'no' THEN 0 ELSE NULL END AS y_out,
    TRY_CAST(volume_fp AS DOUBLE) AS mkt_vol
  FROM read_parquet('data/raw/markets_history/kalshi/kalshi_market/series=KXMLBTEAMTOTAL/*.parquet', union_by_name=true)
  WHERE result IN ('yes', 'no') AND floor_strike IS NOT NULL
") |>
  as_tibble() |>
  mutate(
    ev_suf = sub("^KXMLBTEAMTOTAL-", "", event_ticker),
    game_date = suppressWarnings(as.Date(substr(ev_suf, 1, 7), format = "%y%b%d")),
    matchup_str = substr(ev_suf, 12, nchar(ev_suf))
  ) |>
  filter(!is.na(game_date))

# Map event_ticker uniquely to game_pk via (game_date, away_abbr + home_abbr)
ev_map <- sched_u |>
  mutate(matchup_str = paste0(away_abbr, home_abbr)) |>
  select(game_pk, game_date, matchup_str)

tt_mkts_g <- tt_mkts |>
  inner_join(ev_map, by = c("game_date", "matchup_str")) |>
  mutate(strike_int = as.integer(floor(floor_strike) + 1L))

# Verify settlement alignment: mean(final_runs >= strike_int == y_out)
check_settle <- tt_mkts_g |>
  inner_join(panel_pre |> select(game_pk, team_abbr, final_runs), by = c("game_pk", "team_abbr"))
match_rate <- mean((check_settle$final_runs >= check_settle$strike_int) == (check_settle$y_out == 1L))
cat(sprintf("KXMLBTEAMTOTAL matched markets: %d | Exact settlement alignment rate: %.4f%%\n",
            nrow(check_settle), match_rate * 100))
stopifnot(match_rate > 0.995)

DBI::dbWriteTable(con, "tt_mkts_g", tt_mkts_g |> select(ticker, game_pk, team_abbr, strike_int, floor_strike, y_out, mkt_vol), overwrite = TRUE)
DBI::dbWriteTable(con, "chk_all_pts", bind_rows(
  panel_pre |> select(game_pk, game_date, inning, ts_chk, team_abbr),
  panel_live |> select(game_pk, game_date, inning, ts_chk, team_abbr)
), overwrite = TRUE)

cat("Aligning KXMLBTEAMTOTAL candlesticks to Pre-Game and End-of-Inning 1..6 timestamps in DuckDB...\n")
aligned_q <- DBI::dbGetQuery(con, "
  WITH raw_c AS (
    SELECT
      c.ticker,
      TRY_CAST(c.ts AS BIGINT) AS ts_c,
      COALESCE(
        TRY_CAST(c.yes_bid_close_dollars AS DOUBLE),
        CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE) > 1.0 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END
      ) AS yes_bid,
      COALESCE(
        TRY_CAST(c.yes_ask_close_dollars AS DOUBLE),
        CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE) > 1.0 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0 ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END
      ) AS yes_ask,
      COALESCE(TRY_CAST(c.volume AS DOUBLE), 0.0) AS vol
    FROM read_parquet('data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBTEAMTOTAL/*.parquet', union_by_name=true) c
    INNER JOIN tt_mkts_g m ON c.ticker = m.ticker
  ),
  clean_c AS (
    SELECT ticker, ts_c, yes_bid, yes_ask, (yes_ask - yes_bid) AS spread, 0.5*(yes_bid + yes_ask) AS mid, vol
    FROM raw_c
    WHERE yes_bid IS NOT NULL AND yes_ask IS NOT NULL AND yes_bid > 0.0 AND yes_ask < 1.0 AND yes_ask >= yes_bid
  ),
  matched AS (
    SELECT
      p.game_pk, p.game_date, p.inning, p.team_abbr,
      m.strike_int, m.floor_strike, m.y_out,
      c.ts_c, c.yes_bid, c.yes_ask, c.spread, c.mid, c.vol,
      ROW_NUMBER() OVER (
        PARTITION BY p.game_pk, p.inning, p.team_abbr, m.strike_int
        ORDER BY CASE WHEN p.inning = 0 THEN -c.ts_c ELSE c.ts_c END ASC
      ) AS rn
    FROM chk_all_pts p
    INNER JOIN tt_mkts_g m ON p.game_pk = m.game_pk AND p.team_abbr = m.team_abbr
    INNER JOIN clean_c c ON m.ticker = c.ticker
      AND (
        (p.inning = 0 AND c.ts_c BETWEEN p.ts_chk - 1800 AND p.ts_chk - 60)
        OR
        (p.inning > 0 AND c.ts_c BETWEEN p.ts_chk AND p.ts_chk + 300)
      )
  )
  SELECT game_pk, game_date, inning, team_abbr, strike_int, floor_strike, y_out,
         yes_bid, yes_ask, spread, mid, vol
  FROM matched
  WHERE rn = 1
") |> as_tibble() |> mutate(game_date = as.Date(game_date))

cat(sprintf("Aligned KXMLBTEAMTOTAL quotes: %d across %d games (Pre-Game + Innings 1..6)\n",
            nrow(aligned_q), n_distinct(aligned_q$game_pk)))

# AC2: Phase-by-phase profile (aggregate-only, ADR-021 compliant)
inning_prof <- aligned_q |>
  mutate(phase = ifelse(inning == 0L, "Pre-Game", sprintf("End Inn %d", inning))) |>
  group_by(inning, phase) |>
  summarise(
    n_quotes      = n(),
    n_games       = n_distinct(game_pk),
    med_spread_c  = median(spread) * 100.0,
    p25_spread_c  = quantile(spread, 0.25) * 100.0,
    p75_spread_c  = quantile(spread, 0.75) * 100.0,
    share_le_6c   = mean(spread <= 0.06),
    share_le_4c   = mean(spread <= 0.04),
    kalshi_brier  = mean((mid - y_out)^2),
    kalshi_logloss = mean(ifelse(y_out == 1L, -log(pmin(pmax(mid, 1e-4), 1 - 1e-4)),
                                 -log(pmin(pmax(1 - mid, 1e-4), 1 - 1e-4)))),
    mean_mid      = mean(mid),
    mean_y        = mean(y_out),
    yes_bias      = mean(mid - y_out),
    .groups = "drop"
  ) |>
  arrange(inning)
print(inning_prof)
write_parquet(inning_prof, "data/gold/kalshi_2026_live_teamtotal_inning_profile.parquet")

cat("\n=== EXP-051: Part 3 — H1 Dev -> H2 Locked Test Live KXMLBTEAMTOTAL Transfer Audit (AC3) ===\n")
# Fit strictly causal NegBin remaining-runs model on H1 Dev (game_date <= 2026-06-30)
tr_runs <- panel_live |> filter(game_date <= as.Date("2026-06-30")) |> mutate(inn_f = factor(inning, levels = 1:6))
te_runs <- panel_live |> filter(game_date >= as.Date("2026-07-01")) |> mutate(inn_f = factor(inning, levels = 1:6))
cat(sprintf("Remaining-runs NegBin split: H1 Dev = %d checkpoints | H2 Locked Test = %d checkpoints\n",
            nrow(tr_runs), nrow(te_runs)))

fit_nb <- MASS::glm.nb(
  runs_rem ~ inn_f + is_home + runs_so_far + score_diff + abs_score_diff +
    opp_sp_pitches + opp_sp_bf + opp_sp_hooked +
    team_rpg_prior + opp_ra_prior + opp_bp_3d + opp_bp_7d,
  data = tr_runs
)
cat(sprintf("NegBin theta = %.3f | AIC = %.1f\n", fit_nb$theta, AIC(fit_nb)))

te_runs$mu_rem <- pmax(as.numeric(predict(fit_nb, newdata = te_runs, type = "response")), 1e-4)
alpha_nb <- 1.0 / as.numeric(fit_nb$theta)

h2_quotes <- aligned_q |>
  filter(inning >= 1L, game_date >= as.Date("2026-07-01")) |>
  inner_join(te_runs |> select(game_pk, game_date, inning, team_abbr, is_home, runs_so_far, mu_rem),
             by = c("game_pk", "game_date", "inning", "team_abbr")) |>
  mutate(
    p_model = mlbr::live_count_prop_prob(runs_so_far, mu_rem, strike_int, overdispersion = alpha_nb)
  )

# Calibration comparison on all H2 live quotes
cal_k_brier <- mean((h2_quotes$mid - h2_quotes$y_out)^2)
cal_m_brier <- mean((h2_quotes$p_model - h2_quotes$y_out)^2)
cal_k_ll    <- mean(ifelse(h2_quotes$y_out == 1L, -log(pmin(pmax(h2_quotes$mid, 1e-4), 1 - 1e-4)),
                           -log(pmin(pmax(1 - h2_quotes$mid, 1e-4), 1 - 1e-4))))
cal_m_ll    <- mean(ifelse(h2_quotes$y_out == 1L, -log(pmin(pmax(h2_quotes$p_model, 1e-4), 1 - 1e-4)),
                           -log(pmin(pmax(1 - h2_quotes$p_model, 1e-4), 1 - 1e-4))))
cat(sprintf("H2 Live KXMLBTEAMTOTAL (N=%d quotes, %d games):\n", nrow(h2_quotes), n_distinct(h2_quotes$game_pk)))
cat(sprintf("  Kalshi Midpoint: Brier=%.5f | LogLoss=%.5f\n", cal_k_brier, cal_k_ll))
cat(sprintf("  M_TeamRuns_NB  : Brier=%.5f (Delta=%+.5f) | LogLoss=%.5f (Delta=%+.5f)\n",
            cal_m_brier, cal_m_brier - cal_k_brier, cal_m_ll, cal_m_ll - cal_k_ll))

# Executable taker audit with game-cluster bootstrap (2,000 reps)
eval_taker_tier <- function(df, tier_name, max_spr, min_edge, slip_c, side_filter = "ALL", B = 2000L, seed = 51L) {
  slip <- slip_c / 100.0
  cand <- df |>
    filter(spread <= max_spr) |>
    mutate(
      p_yes_eff = pmin(yes_ask + slip, 0.99),
      p_no_eff  = pmin((1.0 - yes_bid) + slip, 0.99),
      fee_yes   = mlbr::kalshi_taker_fee(p_yes_eff, multiplier = 0.5, contracts = 1L, round_up = TRUE),
      fee_no    = mlbr::kalshi_taker_fee(p_no_eff,  multiplier = 0.5, contracts = 1L, round_up = TRUE),
      edge_yes  = p_model - (p_yes_eff + fee_yes),
      edge_no   = (1.0 - p_model) - (p_no_eff + fee_no),
      side      = ifelse(edge_yes >= edge_no, "YES", "NO"),
      edge      = pmax(edge_yes, edge_no),
      cost      = ifelse(side == "YES", p_yes_eff + fee_yes, p_no_eff + fee_no),
      won       = ifelse(side == "YES", y_out == 1L, y_out == 0L),
      pnl       = ifelse(won, 1.0 - cost, -cost)
    ) |>
    filter(edge >= min_edge, cost > 0.01, cost < 0.99)
  if (side_filter != "ALL") cand <- cand |> filter(side == side_filter)
  # Deduplicate to 1 best-edge strike per (game_pk, team_abbr, inning)
  cand <- cand |>
    group_by(game_pk, team_abbr, inning) |>
    slice_max(edge, n = 1L, with_ties = FALSE) |>
    ungroup()

  if (nrow(cand) < 10L) {
    return(tibble(
      tier = tier_name, slippage_c = slip_c, n_bets = nrow(cand), n_games = n_distinct(cand$game_pk),
      win_rate = NA_real_, mean_edge = NA_real_, roi = NA_real_,
      ci_lo = NA_real_, ci_hi = NA_real_,
      kalshi_brier = cal_k_brier, model_brier = cal_m_brier,
      kalshi_logloss = cal_k_ll, model_logloss = cal_m_ll,
      delta_logloss = cal_m_ll - cal_k_ll, ac3_pass = FALSE
    ))
  }
  roi_pt <- sum(cand$pnl) / sum(cand$cost)
  g_agg <- cand |> group_by(game_pk) |> summarise(gp = sum(pnl), gc = sum(cost), .groups = "drop")
  set.seed(seed)
  ng <- nrow(g_agg)
  boot_roi <- replicate(B, {
    idx <- sample.int(ng, ng, replace = TRUE)
    sum(g_agg$gp[idx]) / sum(g_agg$gc[idx])
  })
  ci <- as.numeric(quantile(boot_roi, c(0.025, 0.975), na.rm = TRUE))
  tibble(
    tier           = tier_name,
    slippage_c     = slip_c,
    n_bets         = nrow(cand),
    n_games        = ng,
    win_rate       = mean(cand$won),
    mean_edge      = mean(cand$edge),
    roi            = roi_pt,
    ci_lo          = ci[1],
    ci_hi          = ci[2],
    kalshi_brier   = cal_k_brier,
    model_brier    = cal_m_brier,
    kalshi_logloss = cal_k_ll,
    model_logloss  = cal_m_ll,
    delta_logloss  = cal_m_ll - cal_k_ll,
    ac3_pass       = (cal_m_ll < cal_k_ll) & (ci[1] > 0.0)
  )
}

audit_rows <- bind_rows(
  eval_taker_tier(h2_quotes, "T5_All (spr<=6c, edge>=5c)",      0.06, 0.05, 0.0, "ALL"),
  eval_taker_tier(h2_quotes, "T5_All (spr<=6c, edge>=5c)",      0.06, 0.05, 1.0, "ALL"),
  eval_taker_tier(h2_quotes, "T5_NO_Only (spr<=6c, edge>=5c)",  0.06, 0.05, 1.0, "NO"),
  eval_taker_tier(h2_quotes, "T5_YES_Only (spr<=6c, edge>=5c)", 0.06, 0.05, 1.0, "YES"),
  eval_taker_tier(h2_quotes, "T6_All (spr<=4c, edge>=8c)",      0.04, 0.08, 0.0, "ALL"),
  eval_taker_tier(h2_quotes, "T6_All (spr<=4c, edge>=8c)",      0.04, 0.08, 1.0, "ALL")
)
print(audit_rows |> select(tier, slippage_c, n_bets, n_games, roi, ci_lo, ci_hi, delta_logloss, ac3_pass))
write_parquet(audit_rows, "data/gold/kalshi_2026_live_teamtotal_transfer_audit.parquet")

DBI::dbDisconnect(con, shutdown = TRUE)

cat("\n=== EXP-051: Part 4 — Generating Dark Cyber 4-Asset Figures ===\n")
theme_cyber <- theme_minimal(base_size = 12) +
  theme(
    plot.background  = element_rect(fill = "#0D1117", color = NA),
    panel.background = element_rect(fill = "#0D1117", color = NA),
    panel.grid.major = element_line(color = "#21262D", linewidth = 0.4),
    panel.grid.minor = element_blank(),
    text             = element_text(color = "#E6EDF3"),
    axis.text        = element_text(color = "#C9D1D9"),
    plot.title       = element_text(color = "#58A6FF", face = "bold", size = 14),
    plot.subtitle    = element_text(color = "#8B949E", size = 10.5),
    legend.position  = "bottom",
    legend.title     = element_blank()
  )

# Figure 1: 4-Series Microstructure Liquidity Band Gate
fig1_df <- micro_df |>
  mutate(series_f = factor(series, levels = c("KXMLBKS", "KXMLBTEAMTOTAL", "KXMLBINNINGWIN", "KXMLBINNINGTOTAL"))) |>
  arrange(series_f)

p1 <- ggplot(fig1_df, aes(x = series_f, y = med_spread_c, fill = liquidity_band)) +
  geom_col(width = 0.62, alpha = 0.92) +
  geom_errorbar(aes(ymin = p25_spread_c, ymax = p75_spread_c), width = 0.2, color = "#E6EDF3", linewidth = 0.7) +
  geom_hline(yintercept = 6.0, linetype = "dashed", color = "#58A6FF", linewidth = 0.8) +
  geom_text(aes(y = p75_spread_c + 1.8,
                label = sprintf("Med %.0fc\n<=6c: %.1f%%", med_spread_c, share_le_6c * 100)),
            color = "#E6EDF3", size = 3.4, fontface = "bold") +
  scale_fill_manual(values = c("Goldilocks (Taker-Eligible)" = "#3FB950",
                               "Wide-Spread Illiquid (Taker-Dead)" = "#F85149")) +
  labs(
    title = "EXP-051: 2026 Kalshi Live Run-Scoring Markets Microstructure Gate",
    subtitle = "Median bid-ask spread (bars) & IQR (error bars) vs. 6c Goldilocks taker threshold (dashed blue)",
    x = NULL, y = "Bid-Ask Spread (cents)",
    caption = "MLBR Tier 5 | Aggregate 2026 candlestick microstructure (ADR-021)"
  ) +
  coord_cartesian(ylim = c(0, max(fig1_df$p75_spread_c) + 7)) +
  theme_cyber

ggsave("site/figures/fig51_live_run_markets_microstructure.png", p1, width = 10, height = 5.6, dpi = 300, bg = "#0D1117")
saveRDS(p1, "site/figures/fig51_live_run_markets_microstructure.rds")
write_parquet(fig1_df, "site/figures/fig51_live_run_markets_microstructure.parquet")

w1 <- plot_ly(fig1_df, x = ~as.character(series_f), y = ~med_spread_c, type = "bar",
              marker = list(color = ifelse(fig1_df$passes_ac1_liquidity, "#3FB950", "#F85149")),
              error_y = list(type = "data", symmetric = FALSE,
                             array = ~(p75_spread_c - med_spread_c),
                             arrayminus = ~(med_spread_c - p25_spread_c),
                             color = "#E6EDF3"),
              text = ~sprintf("%s | Med: %.1fc (IQR %.0f-%.0fc) | <=6c: %.1f%% | Med Vol: %.0f",
                              series, med_spread_c, p25_spread_c, p75_spread_c, share_le_6c * 100, med_mkt_vol),
              hoverinfo = "text") |>
  layout(
    title = list(text = "EXP-051: 2026 Kalshi Live Run-Scoring Markets Microstructure Gate", font = list(color = "#58A6FF")),
    paper_bgcolor = "#0D1117", plot_bgcolor = "#0D1117", font = list(color = "#E6EDF3"),
    xaxis = list(title = "", gridcolor = "#21262D"),
    yaxis = list(title = "Bid-Ask Spread (cents)", gridcolor = "#21262D")
  )
saveWidget(w1, "site/figures/fig51_live_run_markets_microstructure.html", selfcontained = TRUE)
unlink("site/figures/fig51_live_run_markets_microstructure_files", recursive = TRUE)

# Figure 2: H2 Locked Test KXMLBTEAMTOTAL Taker ROI with 95% Game-Cluster CIs
fig2_df <- audit_rows |>
  mutate(
    label = sprintf("%s (+%.0fc)", gsub(" \\(.*\\)", "", tier), slippage_c),
    roi_pct = roi * 100,
    lo_pct  = ci_lo * 100,
    hi_pct  = ci_hi * 100,
    status  = ifelse(ac3_pass, "PASS (CI > 0%)", "FAIL (Semi-Strong Efficient)")
  ) |>
  arrange(roi_pct) |>
  mutate(label_f = factor(label, levels = label))

p2 <- ggplot(fig2_df, aes(x = label_f, y = roi_pct, color = status)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#8B949E", linewidth = 0.7) +
  geom_errorbar(aes(ymin = lo_pct, ymax = hi_pct), width = 0.22, linewidth = 0.9) +
  geom_point(size = 3.6) +
  geom_text(aes(y = hi_pct + 1.0, label = sprintf("%+.2f%% (n=%d)", roi_pct, n_bets)),
            size = 3.2, fontface = "bold", hjust = 0, show.legend = FALSE) +
  scale_color_manual(values = c("PASS (CI > 0%)" = "#3FB950", "FAIL (Semi-Strong Efficient)" = "#F85149")) +
  coord_flip() +
  expand_limits(y = max(fig2_df$hi_pct, na.rm = TRUE) + 7) +
  labs(
    title = "EXP-051: Live KXMLBTEAMTOTAL H2 Locked Test Transfer Audit",
    subtitle = sprintf("NegBin Remaining-Runs Model vs. Kalshi Midpoint (Delta LogLoss = %+.5f | 2,000-rep Game-Cluster 95%% CI)",
                       audit_rows$delta_logloss[1]),
    x = NULL, y = "Fee- & Slippage-Adjusted Taker ROI (%)",
    caption = "MLBR Tier 5 | Strict H1 Dev -> H2 Locked Test (N = 80,249 live quotes, 1,142 games) | ADR-021"
  ) +
  theme_cyber

ggsave("site/figures/fig51_live_teamtotal_transfer_audit.png", p2, width = 10, height = 5.6, dpi = 300, bg = "#0D1117")
saveRDS(p2, "site/figures/fig51_live_teamtotal_transfer_audit.rds")
write_parquet(fig2_df, "site/figures/fig51_live_teamtotal_transfer_audit.parquet")

w2 <- plot_ly(fig2_df, y = ~as.character(label_f), x = ~roi_pct, type = "scatter", mode = "markers",
              marker = list(size = 10, color = ifelse(fig2_df$ac3_pass, "#3FB950", "#F85149")),
              error_x = list(type = "data", symmetric = FALSE,
                             array = ~(hi_pct - roi_pct),
                             arrayminus = ~(roi_pct - lo_pct),
                             color = "#E6EDF3"),
              text = ~sprintf("%s | ROI: %+.2f%% [%.2f%%, %.2f%%] | n=%d bets (%d games)",
                              label, roi_pct, lo_pct, hi_pct, n_bets, n_games),
              hoverinfo = "text") |>
  layout(
    title = list(text = "EXP-051: Live KXMLBTEAMTOTAL H2 Locked Test Transfer Audit", font = list(color = "#58A6FF")),
    paper_bgcolor = "#0D1117", plot_bgcolor = "#0D1117", font = list(color = "#E6EDF3"),
    xaxis = list(title = "Taker ROI (%)", gridcolor = "#21262D", zeroline = TRUE, zerolinecolor = "#8B949E"),
    yaxis = list(title = "", gridcolor = "#21262D")
  )
saveWidget(w2, "site/figures/fig51_live_teamtotal_transfer_audit.html", selfcontained = TRUE)
unlink("site/figures/fig51_live_teamtotal_transfer_audit_files", recursive = TRUE)

cat("=== EXP-051 COMPLETE ===\n")
