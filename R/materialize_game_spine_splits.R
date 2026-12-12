#!/usr/bin/env Rscript
# ==============================================================================
# Materialize Batter-vs-Pitcher Handedness Splits & Relative Lineup (Silver)
# -- EXP-064
#
# Purpose
#   Add split-level offensive information to the EXP-063 lineup features:
#     * lineup_woba_split -- mean split-adjusted wOBA of the nine confirmed
#       starters, where each batter is valued by his PRIOR-SEASON wOBA against
#       the opposing starter's throwing hand (Retrosheet play-by-play),
#       shrunk toward his overall prior-season wOBA (K = 100 split PA).
#     * split_delta       -- split mean minus the EXP-063 overall lineup wOBA
#       (the pure split increment; primary challenger feature).
#     * rel_lineup        -- lineup wOBA minus the team's expanding mean
#       lineup wOBA over prior games this season (roster-rotation signal).
#
# Causality contract
#   * Splits use season S-1 completed plate appearances only (BAT_EVENT_FL='T').
#   * Relative strength uses team games strictly before the current game.
#   * Only the starting nine; pitchers batting and unknown opposing hands get
#     delta 0 (split value = overall value).
#
# Output
#   data/features/game_spine_splits/season=YYYY/part-0.parquet   (ZSTD)
#
# Usage
#   Rscript R/materialize_game_spine_splits.R
#   Rscript R/materialize_game_spine_splits.R --out /tmp/splits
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
out_dir      <- get_arg("--out", file.path(lake, "data/features/game_spine_splits"))

K_WOBA        <- 200   # overall prior-season shrinkage (EXP-063, replicated)
K_WOBA_PIT    <- 100   # pitcher batting shrinkage (EXP-063, replicated)
K_SPLIT       <- 100   # split-PA shrinkage toward overall shrunk wOBA
LG_WOBA       <- 0.320
LG_PITCH_WOBA <- 0.160
# Fixed modern linear weights for the split-wOBA proxy (documented in spec).
W_NIBB <- 0.69; W_HBP <- 0.72; W_1B <- 0.89; W_2B <- 1.27; W_3B <- 1.62; W_HR <- 2.10

cat(sprintf("-> Building split-platoon table %d-%d -> %s\n", start_season, end_season, out_dir))
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))

# ------------------------------------------------------------------------------
# 1. Spine + EXP-063 overall lineup wOBA (authoritative game universe)
# ------------------------------------------------------------------------------
cat("-> [1/6] Loading game spine and EXP-063 lineup features...\n")
spine <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT game_id, season, game_date, home_retro, away_retro, home_sp, away_sp
  FROM v_game_spine_history WHERE season BETWEEN %d AND %d
", start_season, end_season)))
lu63 <- as.data.table(DBI::dbGetQuery(con, "
  SELECT game_id, home_lineup_woba, away_lineup_woba FROM v_game_spine_lineup"))
stopifnot(nrow(spine) > 0L, !anyDuplicated(spine$game_id), !anyDuplicated(lu63$game_id))

# ------------------------------------------------------------------------------
# 2. Starting lineups, unpivoted (same pattern as the EXP-063 materializer)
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
lu <- merge(lu, spine[, .(game_id)], by = "game_id")
lu[bat == "", bat := NA_character_]
cat(sprintf("   slots=%d games=%d blank=%d\n", nrow(lu), uniqueN(lu$game_id), sum(is.na(lu$bat))))

# ------------------------------------------------------------------------------
# 3. Prior-season overall wOBA (EXP-063 shrinkage replicated verbatim)
# ------------------------------------------------------------------------------
cat("-> [3/6] Loading prior-season FanGraphs batting...\n")
fg <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT Season AS season, playerid, PA, wOBA FROM v_fangraphs_bat
  WHERE Season BETWEEN %d AND %d
", start_season - 1L, end_season - 1L)))
fg[, `:=`(PA = as.numeric(PA), wOBA = as.numeric(wOBA))]
fg[is.na(PA) | PA <= 0, wOBA := NA_real_]
stopifnot(!anyDuplicated(fg[, .(season, playerid)]))
lg <- fg[!is.na(wOBA), .(lg_woba = sum(wOBA * PA) / sum(PA)), by = season]

map <- as.data.table(DBI::dbGetQuery(con, "
  SELECT key_retro AS bat, key_fangraphs AS playerid FROM v_chadwick_register
  WHERE key_fangraphs IS NOT NULL AND key_fangraphs <> 0 AND key_retro <> ''"))
map <- unique(map, by = "bat")

lu[, prior_season := season - 1L]
lu <- merge(lu, map, by = "bat", all.x = TRUE)
lu <- merge(lu, fg[, .(prior_season = season, playerid, PA, wOBA)],
            by = c("prior_season", "playerid"), all.x = TRUE)
lu <- merge(lu, lg, by.x = "prior_season", by.y = "season", all.x = TRUE)
lu[is.na(lg_woba), lg_woba := LG_WOBA]
lu[, overall := fifelse(fld == "1",
  (fifelse(is.na(wOBA), 0, wOBA * PA) + K_WOBA_PIT * LG_PITCH_WOBA) /
    (fifelse(is.na(PA), 0, PA) + K_WOBA_PIT),
  (fifelse(is.na(wOBA), 0, wOBA * PA) + K_WOBA * lg_woba) /
    (fifelse(is.na(PA), 0, PA) + K_WOBA))]
lu[is.na(overall), overall := fifelse(fld == "1", LG_PITCH_WOBA, lg_woba)]

# ------------------------------------------------------------------------------
# 4. Prior-season split batting vs L/R pitchers, from play-by-play
# ------------------------------------------------------------------------------
cat("-> [4/6] Aggregating prior-season split batting from plays...\n")
sp <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT BAT_ID AS bat,
         CAST(SUBSTR(GAME_ID, 4, 4) AS INT) AS prior_season,
         PIT_HAND_CD AS hand,
         COUNT(*) AS pa_split,
         SUM(CASE WHEN EVENT_CD = 14 THEN 1 ELSE 0 END) AS nibb,
         SUM(CASE WHEN EVENT_CD = 16 THEN 1 ELSE 0 END) AS hbp,
         SUM(CASE WHEN EVENT_CD = 20 THEN 1 ELSE 0 END) AS b1,
         SUM(CASE WHEN EVENT_CD = 21 THEN 1 ELSE 0 END) AS b2,
         SUM(CASE WHEN EVENT_CD = 22 THEN 1 ELSE 0 END) AS b3,
         SUM(CASE WHEN EVENT_CD = 23 THEN 1 ELSE 0 END) AS hr
  FROM v_retrosheet_plays
  WHERE CAST(SUBSTR(GAME_ID, 4, 4) AS INT) BETWEEN %d AND %d
    AND BAT_EVENT_FL = 'T' AND PIT_HAND_CD IN ('L', 'R')
  GROUP BY 1, 2, 3
", start_season - 1L, end_season - 1L)))
sp[, woba_split_raw := (W_NIBB * nibb + W_HBP * hbp + W_1B * b1 +
                        W_2B * b2 + W_3B * b3 + W_HR * hr) / pa_split]
cat(sprintf("   split cells=%d (batter-season-hand)\n", nrow(sp)))

# ------------------------------------------------------------------------------
# 5. Opposing starter hand + split adjustment per slot
# ------------------------------------------------------------------------------
cat("-> [5/6] Resolving opposing starter hands and split adjustment...\n")
hand <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT GAME_ID AS game_id, PIT_ID AS pitcher, ANY_VALUE(PIT_HAND_CD) AS hand
  FROM v_retrosheet_plays
  WHERE CAST(SUBSTR(GAME_ID, 4, 4) AS INT) BETWEEN %d AND %d
  GROUP BY 1, 2
", start_season, end_season)))
hand <- unique(hand, by = c("game_id", "pitcher"))
home_hand <- merge(spine[, .(game_id, home_sp)], hand[, .(game_id, pitcher, hand)],
                   by.x = c("game_id", "home_sp"), by.y = c("game_id", "pitcher"), all.x = TRUE)
away_hand <- merge(spine[, .(game_id, away_sp)], hand[, .(game_id, pitcher, hand)],
                   by.x = c("game_id", "away_sp"), by.y = c("game_id", "pitcher"), all.x = TRUE)
sp_hand <- merge(home_hand[, .(game_id, home_sp_hand = hand)],
                 away_hand[, .(game_id, away_sp_hand = hand)], by = "game_id", all = TRUE)
lu <- merge(lu, sp_hand, by = "game_id", all.x = TRUE)
lu[, opp_hand := fifelse(side == "home", away_sp_hand, home_sp_hand)]

lu <- merge(lu, sp[, .(bat, prior_season, hand, pa_split, woba_split_raw)],
            by.x = c("bat", "prior_season", "opp_hand"),
            by.y = c("bat", "prior_season", "hand"), all.x = TRUE)
lu[is.na(pa_split), pa_split := 0]
lu[, split_adj := fifelse(opp_hand %in% c("L", "R") & fld != "1" & pa_split > 0,
  (woba_split_raw * pa_split + K_SPLIT * overall) / (pa_split + K_SPLIT),
  overall)]
lu[is.na(split_adj), split_adj := overall]

agg <- lu[!is.na(bat), .(split_woba = mean(split_adj), n_batters = .N),
          by = .(game_id, side)]
agg_w <- dcast(agg, game_id ~ side, value.var = "split_woba")
setnames(agg_w, c("game_id", "away_lineup_woba_split", "home_lineup_woba_split"),
         skip_absent = TRUE)

# ------------------------------------------------------------------------------
# 6. Relative lineup strength (causal expanding team-season mean) + write
# ------------------------------------------------------------------------------
cat("-> [6/6] Computing relative lineup strength and writing...\n")
tg <- merge(spine[, .(game_id, season, game_date, home_retro, away_retro)],
            lu63, by = "game_id", all.x = TRUE)
team_games <- rbind(
  tg[, .(game_id, season, game_date, team = home_retro, woba = home_lineup_woba, side = "home")],
  tg[, .(game_id, season, game_date, team = away_retro, woba = away_lineup_woba, side = "away")])
setorder(team_games, team, season, game_date, game_id)
team_games[, prior_n := seq_len(.N) - 1L, by = .(team, season)]
team_games[, prior_sum := cumsum(woba) - woba, by = .(team, season)]
team_games[, prior_mean := fifelse(prior_n > 0, prior_sum / prior_n, woba)]
team_games[, rel := fifelse(prior_n > 0, woba - prior_mean, 0)]
rel_w <- dcast(team_games, game_id ~ side, value.var = "rel")
setnames(rel_w, c("game_id", "away_rel_lineup", "home_rel_lineup"), skip_absent = TRUE)

out <- merge(spine[, .(game_id, season)], lu63[, .(game_id, home_lineup_woba, away_lineup_woba)],
             by = "game_id", all.x = TRUE)
out <- merge(out, agg_w, by = "game_id", all.x = TRUE)
out <- merge(out, rel_w, by = "game_id", all.x = TRUE)
out[, `:=`(home_split_delta = home_lineup_woba_split - home_lineup_woba,
           away_split_delta = away_lineup_woba_split - away_lineup_woba)]

req <- c("home_lineup_woba_split", "away_lineup_woba_split",
         "home_split_delta", "away_split_delta", "home_rel_lineup", "away_rel_lineup")
cov_split <- mean(lu$pa_split > 0)
cov_out <- mean(!is.na(out$home_lineup_woba_split) & !is.na(out$away_lineup_woba_split))
cat(sprintf("   slot split-PA coverage %.2f%% | game coverage %.2f%%\n",
            100 * cov_split, 100 * cov_out))
if (cov_out < 0.99) stop(sprintf("split join coverage too low: %.2f%%", 100 * cov_out))
if (anyNA(out[, ..req])) stop("NA in required split columns after assembly.")

out <- out[, .(game_id, season, home_lineup_woba_split, away_lineup_woba_split,
               home_split_delta, away_split_delta, home_rel_lineup, away_rel_lineup)]
setorder(out, season, game_id)
stopifnot(!anyDuplicated(out$game_id))

if (dir.exists(out_dir)) unlink(out_dir, recursive = TRUE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
arrow::write_dataset(as.data.frame(out), path = out_dir, format = "parquet",
                     partitioning = "season", compression = "zstd")

cat(sprintf("   rows=%d games=%d seasons=%d\n", nrow(out), uniqueN(out$game_id), uniqueN(out$season)))
cat(sprintf("   split_delta mean=%.4f sd=%.4f | rel_lineup sd=%.4f\n",
            mean(out$home_split_delta), sd(out$home_split_delta), sd(out$home_rel_lineup)))
cat(sprintf("   output: %s\n", out_dir))
