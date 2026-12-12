#!/usr/bin/env Rscript
# ==============================================================================
# Materialize Confirmed-Lineup wOBA & Platoon Advantage (Silver) -- EXP-063
#
# Purpose
#   Add strictly pre-game offensive context to the EXP-061/062 game spine:
#     * lineup_woba   -- mean shrunk PRIOR-SEASON wOBA of the nine confirmed
#                        starters (empirical Bayes toward the league mean).
#     * platoon_share -- share of the nine starters holding the handedness edge
#                        over the OPPOSING starting pitcher.
#
# Causality contract
#   * Only the *starting* nine are used (announced before first pitch). No
#     in-game substitutions, pinch-hitters, or current-season hitting data.
#   * wOBA uses season S-1 totals only (never season S).
#   * The opposing starter's throwing hand is a static attribute (PIT_HAND_CD).
#
# Output
#   data/features/game_spine_lineup/season=YYYY/part-0.parquet   (ZSTD)
#
# Usage
#   Rscript R/materialize_game_spine_lineup.R
#   Rscript R/materialize_game_spine_lineup.R --out /tmp/lineup
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(DBI); library(arrow); library(data.table)
})

args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(flag, default) {
  i <- match(flag, args)
  if (is.na(i) || i >= length(args)) return(default)
  args[[i + 1L]]
}
start_season <- as.integer(get_arg("--start", 2008L))
end_season   <- as.integer(get_arg("--end",   2025L))
lake         <- mlbr::default_lake()
out_dir      <- get_arg("--out", file.path(lake, "data/features/game_spine_lineup"))

K_WOBA        <- 200   # batter prior-season shrinkage (plate appearances)
K_WOBA_PIT    <- 100   # pitcher batting shrinkage
LG_WOBA       <- 0.320 # fallback league mean if a season is missing
LG_PITCH_WOBA <- 0.160 # league pitcher batting wOBA

cat(sprintf("-> Building lineup-wOBA table %d-%d -> %s\n", start_season, end_season, out_dir))
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))

# ------------------------------------------------------------------------------
# 1. Regular-season game spine (authoritative game universe)
# ------------------------------------------------------------------------------
cat("-> [1/6] Loading game spine...\n")
spine <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT game_id, season, game_date, home_retro, away_retro, home_sp, away_sp
  FROM v_game_spine_history
  WHERE season BETWEEN %d AND %d
", start_season, end_season)))
stopifnot(nrow(spine) > 0L, !anyDuplicated(spine$game_id))

# ------------------------------------------------------------------------------
# 2. Starting lineups (home + away), unpivoted to one row per slot
# ------------------------------------------------------------------------------
cat("-> [2/6] Extracting confirmed starting lineups...\n")
lineup_sql <- function(side) {
  up <- toupper(side)
  vals <- vapply(1:9, function(k) sprintf(
    "    (%d, g.%s_LINEUP%d_BAT_ID, g.%s_LINEUP%d_FLD_CD)", k, up, k, up, k),
    character(1))
  sprintf("
  SELECT g.GAME_ID AS game_id,
         CAST(SUBSTR(g.GAME_ID, 4, 4) AS INT) AS season,
         '%s' AS side, v.slot, v.bat, v.fld
  FROM (SELECT * FROM v_retrosheet_games
        WHERE CAST(SUBSTR(GAME_ID, 4, 4) AS INT) BETWEEN %d AND %d) g,
  LATERAL (VALUES
%s
  ) v(slot, bat, fld)
", side, start_season, end_season, paste(vals, collapse = ",\n"))
}

lu <- rbind(
  as.data.table(DBI::dbGetQuery(con, lineup_sql("home"))),
  as.data.table(DBI::dbGetQuery(con, lineup_sql("away"))))
lu <- merge(lu, spine[, .(game_id)], by = "game_id")  # drop postseason / non-spine games
lu[bat == "", bat := NA_character_]
cat(sprintf("   slots=%d games=%d blank=%d\n", nrow(lu), uniqueN(lu$game_id), sum(is.na(lu$bat))))

# ------------------------------------------------------------------------------
# 3. Prior-season batting (FanGraphs) + league means
# ------------------------------------------------------------------------------
cat("-> [3/6] Loading prior-season FanGraphs batting...\n")
fg <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT Season AS season, playerid, Bats, PA, wOBA
  FROM v_fangraphs_bat
  WHERE Season BETWEEN %d AND %d
", start_season - 1L, end_season - 1L)))
fg[, `:=`(PA = as.numeric(PA), wOBA = as.numeric(wOBA))]
fg[is.na(PA) | PA <= 0, wOBA := NA_real_]   # zero-PA row carries no signal
stopifnot(!anyDuplicated(fg[, .(season, playerid)]))

# PA-weighted league mean wOBA per prior season
lg <- fg[!is.na(wOBA), .(lg_woba = sum(wOBA * PA) / sum(PA)), by = season]

# ------------------------------------------------------------------------------
# 4. Map Retrosheet batter ids -> FanGraphs ids
# ------------------------------------------------------------------------------
cat("-> [4/6] Mapping Retrosheet -> FanGraphs ids...\n")
map <- as.data.table(DBI::dbGetQuery(con, "
  SELECT key_retro, key_fangraphs
  FROM v_chadwick_register
  WHERE key_fangraphs IS NOT NULL AND key_fangraphs <> 0 AND key_retro <> ''"))
setnames(map, c("bat", "playerid"))
map <- unique(map, by = "bat")

# A starter in season S is valued with his season S-1 line.
lu[, prior_season := season - 1L]
lu <- merge(lu, map, by = "bat", all.x = TRUE)
lu <- merge(lu, fg[, .(prior_season = season, playerid, Bats, PA, wOBA)],
            by = c("prior_season", "playerid"), all.x = TRUE)
lu <- merge(lu, lg, by.x = "prior_season", by.y = "season", all.x = TRUE)
lu[is.na(lg_woba), lg_woba := LG_WOBA]

# Empirical-Bayes shrinkage. Pitchers batting (fld_cd == "1") shrink toward the
# league pitcher mean so a 20-PA sample cannot masquerade as league-average.
lu[, woba_batter := (fifelse(is.na(wOBA), 0, wOBA * PA) + K_WOBA * lg_woba) /
                    (fifelse(is.na(PA), 0, PA) + K_WOBA)]
lu[, woba_pitcher := (fifelse(is.na(wOBA), 0, wOBA * PA) + K_WOBA_PIT * LG_PITCH_WOBA) /
                     (fifelse(is.na(PA), 0, PA) + K_WOBA_PIT)]
lu[, woba := fifelse(fld == "1", woba_pitcher, woba_batter)]
lu[is.na(woba), woba := fifelse(fld == "1", LG_PITCH_WOBA, lg_woba)]

# ------------------------------------------------------------------------------
# 5. Opposing starter's throwing hand (static attribute from plays)
# ------------------------------------------------------------------------------
cat("-> [5/6] Resolving starting-pitcher handedness...\n")
hand <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT GAME_ID AS game_id, PIT_ID AS pitcher, ANY_VALUE(PIT_HAND_CD) AS hand
  FROM v_retrosheet_plays
  WHERE CAST(SUBSTR(GAME_ID, 4, 4) AS INT) BETWEEN %d AND %d
  GROUP BY 1, 2
", start_season, end_season)))
hand <- unique(hand, by = c("game_id", "pitcher"))

home_hand <- merge(spine[, .(game_id, home_sp)],
                   hand[, .(game_id, pitcher, hand)],
                   by.x = c("game_id", "home_sp"), by.y = c("game_id", "pitcher"), all.x = TRUE)
home_hand <- home_hand[, .(game_id, home_sp_hand = hand)]
away_hand <- merge(spine[, .(game_id, away_sp)],
                   hand[, .(game_id, pitcher, hand)],
                   by.x = c("game_id", "away_sp"), by.y = c("game_id", "pitcher"), all.x = TRUE)
away_hand <- away_hand[, .(game_id, away_sp_hand = hand)]
sp_hand <- merge(home_hand, away_hand, by = "game_id", all = TRUE)

# Each hitter faces the OTHER side's starter.
lu <- merge(lu, sp_hand, by = "game_id", all.x = TRUE)
lu[, opp_hand := fifelse(side == "home", away_sp_hand, home_sp_hand)]

# Platoon edge: switch hitters always hold the edge; unknown hands are neutral.
lu[, platoon := fcase(
  !is.na(Bats) & Bats == "B",                 1,
  is.na(Bats),                                0.5,
  is.na(opp_hand) | opp_hand == "B",          0.5,
  Bats == "L" & opp_hand == "R",              1,
  Bats == "R" & opp_hand == "L",              1,
  default =                                   0)]

# ------------------------------------------------------------------------------
# 6. Aggregate to game level and write
# ------------------------------------------------------------------------------
cat("-> [6/6] Assembling and writing partitioned parquet...\n")
agg <- lu[!is.na(bat), .(lineup_woba = mean(woba),
                         platoon_share = mean(platoon),
                         n_batters = .N),
          by = .(game_id, side)]

home <- agg[side == "home", .(game_id,
  home_lineup_woba = lineup_woba, home_platoon_share = platoon_share,
  home_lineup_batters = n_batters)]
away <- agg[side == "away", .(game_id,
  away_lineup_woba = lineup_woba, away_platoon_share = platoon_share,
  away_lineup_batters = n_batters)]

out <- merge(spine[, .(game_id, season, game_date, home_retro, away_retro)],
             home, by = "game_id", all.x = TRUE)
out <- merge(out, away, by = "game_id", all.x = TRUE)

# ---- assembly coverage guards (fail loudly on a silent join miss) ------------
cov_lu <- mean(!is.na(out$home_lineup_woba) & !is.na(out$away_lineup_woba))
cov_hand <- mean(!is.na(lu$opp_hand))
cat(sprintf("   join coverage: lineup %.2f%% | SP hand %.2f%%\n", 100 * cov_lu, 100 * cov_hand))
if (cov_lu < 0.99) stop(sprintf("lineup join coverage too low: %.2f%%", 100 * cov_lu))
if (cov_hand < 0.99) stop(sprintf("starting-pitcher hand coverage too low: %.2f%%", 100 * cov_hand))

out[, `:=`(lineup_woba_diff = home_lineup_woba - away_lineup_woba,
           platoon_share_diff = home_platoon_share - away_platoon_share)]
out <- out[, .(game_id, season,
               home_lineup_woba, away_lineup_woba, lineup_woba_diff,
               home_platoon_share, away_platoon_share, platoon_share_diff,
               home_lineup_batters, away_lineup_batters)]
setorder(out, season, game_id)

stopifnot(!anyNA(out$home_lineup_woba), !anyNA(out$away_lineup_woba),
          !anyNA(out$home_platoon_share), !anyNA(out$away_platoon_share))

if (dir.exists(out_dir)) unlink(out_dir, recursive = TRUE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
arrow::write_dataset(as.data.frame(out), path = out_dir, format = "parquet",
                     partitioning = "season", compression = "zstd")

cat(sprintf("   rows=%d games=%d seasons=%d\n", nrow(out), uniqueN(out$game_id), uniqueN(out$season)))
cat(sprintf("   lineup_woba mean=%.4f sd=%.4f | platoon_share mean=%.3f sd=%.3f\n",
            mean(out$home_lineup_woba), sd(out$home_lineup_woba),
            mean(out$home_platoon_share), sd(out$home_platoon_share)))
cat(sprintf("   output: %s\n", out_dir))
