#!/usr/bin/env Rscript
# ==============================================================================
# Spec 25 pre-scoring gate (EXP-025), part 2: 2025 reconciliation
# Rebuild starters, catchers, lineups and park from Statcast and MLB metadata, then
# compare with the Retrosheet inputs the frozen models were built on.
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(DBI); library(dplyr)
})

lake <- mlbr::default_lake()
con  <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))
q <- function(sql) DBI::dbGetQuery(con, sql)
THRESHOLD <- 0.005  # spec 25 section 2.2: investigate starter or lineup mismatch above this

# 1. Retrosheet game ids <-> MLB game_pk ---------------------------------------
codes <- mlbr::team_crosswalk() |>
  filter(!is.na(team_retro), !is.na(team_statcast)) |>
  distinct(team_retro, team_statcast)
retro <- q("
  WITH cw AS (
    SELECT key_retro, max(CAST(key_mlbam AS INTEGER)) AS mlbam FROM v_chadwick_register
    WHERE key_retro IS NOT NULL AND key_mlbam IS NOT NULL GROUP BY key_retro)
  SELECT g.GAME_ID AS game_id, substr(g.GAME_ID, 1, 3) AS team_retro,
         strptime(substr(g.GAME_ID, 4, 8), '%Y%m%d')::DATE AS game_date,
         greatest(CAST(substr(g.GAME_ID, 12, 1) AS INTEGER), 1) AS game_number,
         CAST(substr(g.GAME_ID, 4, 4) AS INTEGER) AS season,
         g.PARK_ID AS park_id, h.mlbam AS home_sp, a.mlbam AS away_sp
  FROM v_retrosheet_games g
  LEFT JOIN cw h ON h.key_retro = g.HOME_START_PIT_ID
  LEFT JOIN cw a ON a.key_retro = g.AWAY_START_PIT_ID
  WHERE substr(g.GAME_ID, 4, 4) IN ('2024', '2025')")
gold <- arrow::read_parquet(
  file.path(lake, "data/processed/dynamic_statespace_negbin_kprops_2024_2025.parquet"))
retro <- semi_join(retro, gold, by = "game_id")   # the games the models were built on
retro <- retro |> left_join(codes, by = "team_retro") |>
  mutate(team_statcast = coalesce(team_statcast, team_retro))

schedule <- q("
  SELECT game_pk, CAST(official_date AS DATE) AS game_date, game_number,
         any_value(venue_id) AS venue_id
  FROM v_mlbmeta_schedule
  WHERE season IN ('2024', '2025') AND game_type = 'R'
    AND status_detailed_state NOT IN ('Postponed', 'Cancelled')
  GROUP BY 1, 2, 3")
starts <- statcast_game_starts(con, c(2024, 2025), game_types = "R")
sc_games <- starts |>
  filter(is_home_sp == 1L) |>
  select(game_pk, team_statcast = home_team) |>
  inner_join(schedule, by = "game_pk") |>
  # a resumed game has two schedule dates; keep the first
  group_by(game_pk) |> slice_min(game_date, n = 1, with_ties = FALSE) |> ungroup()
games <- retro |>
  left_join(sc_games, by = c("team_statcast", "game_date", "game_number"),
            relationship = "one-to-one")
mapped <- filter(games, !is.na(game_pk))
cat(sprintf("Games in the model tables: %d | matched to a game_pk: %d (%.2f%%)\n",
            nrow(games), nrow(mapped), 100 * nrow(mapped) / nrow(games)))

report <- list()
rate <- function(season, item, matched) {
  tibble(season = season, item = item, compared = length(matched),
         mismatched = sum(!matched %in% TRUE), mismatch_rate = mean(!matched %in% TRUE))
}

# 2. Starters, batters faced, strikeouts, catcher ------------------------------
sc_side <- starts |> select(game_pk, is_home_sp, sc_sp = sp_mlbam, sc_cat = cat_mlbam,
                            sc_bf = sp_bf, sc_so = sp_so)
retro_cat <- q("
  WITH cw AS (
    SELECT key_retro, max(CAST(key_mlbam AS INTEGER)) AS mlbam FROM v_chadwick_register
    WHERE key_retro IS NOT NULL AND key_mlbam IS NOT NULL GROUP BY key_retro),
  first_bf AS (
    SELECT p.GAME_ID AS game_id, CASE WHEN p.BAT_HOME_ID = '0' THEN 1 ELSE 0 END AS is_home_sp,
           arg_min(p.POS2_FLD_ID, CAST(p.EVENT_ID AS INTEGER)) AS cat_retro
    FROM v_retrosheet_plays p
    JOIN v_retrosheet_games g ON p.GAME_ID = g.GAME_ID
    WHERE substr(p.GAME_ID, 4, 4) IN ('2024', '2025') AND p.BAT_EVENT_FL = 'T'
      AND ((p.BAT_HOME_ID = '0' AND p.PIT_ID = g.HOME_START_PIT_ID) OR
           (p.BAT_HOME_ID = '1' AND p.PIT_ID = g.AWAY_START_PIT_ID))
    GROUP BY 1, 2)
  SELECT f.game_id, f.is_home_sp, c.mlbam AS cat_mlbam
  FROM first_bf f LEFT JOIN cw c ON c.key_retro = f.cat_retro")
sides <- gold |>
  select(game_id, season, is_home_sp, sp_mlbam, sp_bf, sp_actual_so, opp_lineup_k) |>
  inner_join(select(mapped, game_id, game_pk), by = "game_id") |>
  left_join(retro_cat, by = c("game_id", "is_home_sp")) |>
  left_join(sc_side, by = c("game_pk", "is_home_sp"), relationship = "one-to-one")

# 3. Lineups --------------------------------------------------------------------
retro_lu <- q("
  WITH cw AS (
    SELECT key_retro, max(CAST(key_mlbam AS INTEGER)) AS mlbam FROM v_chadwick_register
    WHERE key_retro IS NOT NULL AND key_mlbam IS NOT NULL GROUP BY key_retro),
  first_pa AS (
    SELECT GAME_ID AS game_id, CAST(BAT_HOME_ID AS INTEGER) AS bat_home,
           CAST(BAT_LINEUP_ID AS INTEGER) AS slot,
           arg_min(BAT_ID, CAST(EVENT_ID AS INTEGER)) AS bat_retro
    FROM v_retrosheet_plays
    WHERE substr(GAME_ID, 4, 4) IN ('2024', '2025') AND BAT_EVENT_FL = 'T'
      AND CAST(BAT_LINEUP_ID AS INTEGER) BETWEEN 1 AND 9
    GROUP BY 1, 2, 3)
  SELECT f.game_id, f.bat_home, f.slot, c.mlbam AS bat_mlbam
  FROM first_pa f LEFT JOIN cw c ON c.key_retro = f.bat_retro")
sc_lu <- statcast_starting_lineups(con, c(2024, 2025), game_types = "R")
slots <- retro_lu |>
  inner_join(select(mapped, game_id, game_pk, season), by = "game_id") |>
  left_join(rename(select(sc_lu, game_pk, bat_home, slot, bat_mlbam), sc_bat = bat_mlbam),
            by = c("game_pk", "bat_home", "slot"), relationship = "one-to-one")

# 4. Opposing lineup K% rebuilt exactly as models/15 does it --------------------
fg_b <- q("
  SELECT CAST(xMLBAMID AS INTEGER) AS bat_mlbam, CAST(Season AS INTEGER) + 1 AS season,
         CAST(PA AS DOUBLE) AS pa, CAST(K_pct AS DOUBLE) AS k
  FROM v_fangraphs_bat
  WHERE CAST(Season AS INTEGER) IN (2023, 2024) AND xMLBAMID IS NOT NULL
    AND CAST(PA AS DOUBLE) > 0") |>
  arrange(bat_mlbam, season, desc(pa)) |>
  distinct(bat_mlbam, season, .keep_all = TRUE) |>
  mutate(eb_k = (pa * k + 150 * 0.224) / (pa + 150))
sc_k <- sc_lu |>
  left_join(select(fg_b, bat_mlbam, season, eb_k), by = c("bat_mlbam", "season")) |>
  mutate(eb_k = coalesce(eb_k, 0.224), w = seq(1.10, 0.90, length.out = 9)[slot]) |>
  group_by(game_pk, bat_home) |>
  summarise(sc_lineup_k = sum(w * eb_k) / sum(w), .groups = "drop") |>
  # the home starter faces the away lineup
  transmute(game_pk, is_home_sp = 1L - bat_home, sc_lineup_k)
sides <- left_join(sides, sc_k, by = c("game_pk", "is_home_sp"), relationship = "one-to-one")

# 5. Park id from venue id, learned on 2024 only, checked on 2025 ---------------
venue_park <- mapped |>
  filter(season == 2024L) |>
  count(venue_id, park_id) |>
  group_by(venue_id) |> slice_max(n, n = 1, with_ties = FALSE) |> ungroup() |>
  select(venue_id, sc_park = park_id)
parks <- mapped |> filter(season == 2025L) |> left_join(venue_park, by = "venue_id")

for (s in c(2024L, 2025L)) {
  d <- filter(sides, season == s); l <- filter(slots, season == s)
  report <- c(report, list(
    rate(s, "starting pitcher", d$sc_sp == d$sp_mlbam),
    rate(s, "starting catcher", d$sc_cat == d$cat_mlbam),
    rate(s, "starter batters faced", d$sc_bf == d$sp_bf),
    rate(s, "starter strikeouts", d$sc_so == d$sp_actual_so),
    rate(s, "lineup slot (same batter)", l$sc_bat == l$bat_mlbam),
    rate(s, "opposing lineup K% (within 0.001)", abs(d$sc_lineup_k - d$opp_lineup_k) < 0.001)
  ))
}
report <- bind_rows(report, rate(2025L, "park id (mapping from 2024)", parks$sc_park == parks$park_id))
cat("\n--- Statcast rebuild against the Retrosheet inputs\n")
print(as.data.frame(report |> arrange(season) |> mutate(mismatch_rate = round(mismatch_rate, 5))),
      row.names = FALSE)

gap <- sides$sc_lineup_k - sides$opp_lineup_k
cat(sprintf("\nLineup K%% difference: mean %.6f | 99th percentile of |difference| %.5f | max %.5f\n",
            mean(gap, na.rm = TRUE), quantile(abs(gap), 0.99, na.rm = TRUE),
            max(abs(gap), na.rm = TRUE)))
cat("Parks in 2025 with no 2024 mapping:\n")
print(as.data.frame(parks |> filter(is.na(sc_park)) |> count(venue_id, park_id)), row.names = FALSE)

path <- file.path(lake, "data/processed/market_benchmark_reconciliation_2025.parquet")
arrow::write_parquet(report, path, compression = "zstd")
key <- report |> filter(season == 2025L, item %in% c("starting pitcher", "lineup slot (same batter)"))
cat(sprintf("\nSpec threshold %.1f%% on 2025 starters and lineups: %s\n", 100 * THRESHOLD,
            if (all(key$mismatch_rate <= THRESHOLD)) "PASS" else "INVESTIGATE"))
