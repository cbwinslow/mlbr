#!/usr/bin/env Rscript
# ==============================================================================
# Materialize Causal Starter Form (Silver) -- EXP-062
#
# Purpose
#   Add strictly causal in-season starting-pitcher form to the EXP-061 game
#   spine: runs allowed over the prior 5 starts (EB-shrunk), season-to-date
#   runs per start, days of rest, and prior-start count. Also materializes
#   negative-control bullpen-load and team-rest features for the secondary test.
#
# Causality contract
#   * History = the same pitcher's regular-season starts strictly before the
#     current game_date (postseason starts excluded; documented limitation).
#   * Runs allowed per start are the sum of EVENT_RUNS_CT while that pitcher was
#     on the mound (proxy for his line, includes inherited runners scored).
#   * Bullpen load uses team games strictly before the current date (prior 3
#     calendar days); same-day doubleheaders share the same prior load.
#
# Output
#   data/features/game_spine_form/season=YYYY/part-0.parquet  (ZSTD)
#
# Usage
#   Rscript R/materialize_game_spine_form.R
#   Rscript R/materialize_game_spine_form.R --out /tmp/form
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
out_dir      <- get_arg("--out", file.path(lake, "data/features/game_spine_form"))

LG_RUNS_START <- 4.5
K_FORM5       <- 3.0
K_FORM_SEASON <- 4.0

cat(sprintf("-> Building starter-form table %d-%d -> %s\n", start_season, end_season, out_dir))
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))

# ------------------------------------------------------------------------------
# 1. Regular-season starter rows from the frozen EXP-061 spine
# ------------------------------------------------------------------------------
cat("-> [1/4] Loading game spine...\n")
spine <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT game_id, season, game_date, home_retro, away_retro, home_sp, away_sp
  FROM v_game_spine_history
  WHERE season BETWEEN %d AND %d
", start_season, end_season)))

st <- rbind(
  spine[, .(game_id, season, game_date, team = home_retro, pitcher = home_sp, side = "home")],
  spine[, .(game_id, season, game_date, team = away_retro, pitcher = away_sp, side = "away")]
)
setorder(st, pitcher, game_date, game_id)

# ------------------------------------------------------------------------------
# 2. Pitcher-game lines from Retrosheet plays (extra prior seasons for history)
# ------------------------------------------------------------------------------
cat("-> [2/4] Aggregating pitcher-game lines from v_retrosheet_plays...\n")
pg <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT GAME_ID AS game_id, PIT_ID AS pitcher,
         ANY_VALUE(FLD_TEAM_ID) AS team,
         SUM(TRY_CAST(EVENT_RUNS_CT AS INT)) AS runs_allow,
         SUM(CASE WHEN EVENT_CD NOT IN (0,1,4,5,6,7,8,9,10,11,12,13)
                  THEN 1 ELSE 0 END) AS bf
  FROM v_retrosheet_plays
  WHERE CAST(SUBSTR(GAME_ID, 4, 4) AS INT) BETWEEN %d AND %d
  GROUP BY 1, 2
", start_season - 2L, end_season)))

st <- merge(st, pg[, .(game_id, pitcher, runs_allow, bf)], by = c("game_id", "pitcher"), all.x = TRUE)
st[is.na(runs_allow), runs_allow := 0][is.na(bf), bf := 0]
setorder(st, pitcher, game_date, game_id)

# ------------------------------------------------------------------------------
# 3. Causal starter form
# ------------------------------------------------------------------------------
cat("-> [3/4] Computing causal starter form...\n")
st[, starts_prior := seq_len(.N) - 1L, by = pitcher]
st[, rest_days := as.numeric(game_date - shift(game_date)), by = pitcher]
st[, rest_days := pmin(pmax(rest_days, 1), 15)]
st[is.na(rest_days), rest_days := 5]

r5 <- sapply(1:5, function(k) st[, shift(runs_allow, k), by = pitcher]$V1)
n5 <- rowSums(!is.na(r5)); s5 <- rowSums(r5, na.rm = TRUE)
st[, form_ra5 := (s5 + K_FORM5 * LG_RUNS_START) / (n5 + K_FORM5)]

st[, s_ra := cumsum(runs_allow) - runs_allow, by = .(pitcher, season)]
st[, s_n  := seq_len(.N) - 1L, by = .(pitcher, season)]
st[, form_ra_season := (s_ra + K_FORM_SEASON * LG_RUNS_START) / (s_n + K_FORM_SEASON)]

form_h <- st[side == "home", .(game_id,
  home_sp_form_ra5 = form_ra5, home_sp_form_ra_season = form_ra_season,
  home_sp_rest_days = rest_days, home_sp_starts_prior = starts_prior)]
form_a <- st[side == "away", .(game_id,
  away_sp_form_ra5 = form_ra5, away_sp_form_ra_season = form_ra_season,
  away_sp_rest_days = rest_days, away_sp_starts_prior = starts_prior)]

# ---- negative controls: bullpen load + team rest ------------------------------
tg <- merge(pg, spine[, .(game_id, season, game_date, home_retro, away_retro, home_sp, away_sp)],
            by = "game_id")
# `team` comes from FLD_TEAM_ID (authoritative: PIT_ID is always the fielding
# team's pitcher). Do NOT infer it from home_sp/away_sp -- that mislabels every
# non-home-starter as an away pitcher.
tg[, is_sp := pitcher == home_sp | pitcher == away_sp]
rel <- tg[is_sp == FALSE, .(relief_bf = sum(bf), relief_arms = uniqueN(pitcher)),
          by = .(game_id, season, game_date, team)]
setorder(rel, team, game_date)

# Team rest = calendar days since the team's previous game. Build the team-game
# universe from the spine (not from relief usage) so complete games still get a
# row; a team with no relief innings simply has zero bullpen load.
team_games <- unique(rbind(
  spine[, .(game_id, team = home_retro, game_date)],
  spine[, .(game_id, team = away_retro, game_date)]))
team_dates <- unique(team_games[, .(team, game_date)])
setorder(team_dates, team, game_date)
team_dates[, team_rest_days := as.numeric(game_date - shift(game_date)), by = team]
team_dates[, team_rest_days := pmin(pmax(team_rest_days, 1), 10)]
team_dates[is.na(team_rest_days), team_rest_days := 3]

# Bullpen load = relief batters faced / arms used in the prior 3 calendar days.
# Build a dense daily grid per team so calendar gaps are explicit, then take a
# cumsum difference (prior 3 days = cumsum[t-1] - cumsum[t-4]).
daily <- rel[, .(relief_bf = sum(relief_bf), relief_arms = sum(relief_arms)),
             by = .(team, game_date)]
grid <- data.table::CJ(team = sort(unique(team_dates$team)),
                       game_date = seq(min(team_dates$game_date), max(team_dates$game_date), by = "day"))
grid <- merge(grid, daily, by = c("team", "game_date"), all.x = TRUE)
grid[is.na(relief_bf), relief_bf := 0][is.na(relief_arms), relief_arms := 0]
setorder(grid, team, game_date)
grid[, `:=`(cbf = cumsum(relief_bf), car = cumsum(relief_arms)), by = team]
grid[, `:=`(bp_bf_3d = shift(cbf, 1L, fill = 0) - shift(cbf, 4L, fill = 0),
            bp_arms_3d = shift(car, 1L, fill = 0) - shift(car, 4L, fill = 0)), by = team]
bp <- merge(team_dates, grid[, .(team, game_date, bp_bf_3d, bp_arms_3d)],
            by = c("team", "game_date"), all.x = TRUE)
bp[is.na(bp_bf_3d), bp_bf_3d := 0][is.na(bp_arms_3d), bp_arms_3d := 0]

# ------------------------------------------------------------------------------
# 4. Assemble and write
# ------------------------------------------------------------------------------
cat("-> [4/4] Assembling and writing partitioned parquet...\n")
out <- spine[, .(game_id, season, game_date, home_retro, away_retro)]
out <- merge(out, form_h, by = "game_id", all.x = TRUE)
out <- merge(out, form_a, by = "game_id", all.x = TRUE)

# Bullpen / team-rest lookups are keyed by (team, game_date); each game has a
# single home date and a single away date, so the merge is one-to-one.
bp_h <- bp[, .(home_retro = team, game_date, home_bp_bf_3d = bp_bf_3d,
               home_bp_arms_3d = bp_arms_3d, home_team_rest = team_rest_days)]
bp_a <- bp[, .(away_retro = team, game_date, away_bp_bf_3d = bp_bf_3d,
               away_bp_arms_3d = bp_arms_3d, away_team_rest = team_rest_days)]
out <- merge(out, bp_h, by = c("home_retro", "game_date"), all.x = TRUE)
out <- merge(out, bp_a, by = c("away_retro", "game_date"), all.x = TRUE)

# ---- assembly coverage guards (fail loudly on a silent join miss) ------------
cov_sp <- mean(!is.na(out$home_sp_starts_prior) & !is.na(out$away_sp_starts_prior))
cov_bp <- mean(!is.na(out$home_bp_bf_3d) & !is.na(out$away_bp_bf_3d))
cat(sprintf("   join coverage: starter-form %.2f%% | bullpen %.2f%%\n", 100 * cov_sp, 100 * cov_bp))
if (cov_sp < 0.95) stop(sprintf("starter-form join coverage too low: %.2f%%", 100 * cov_sp))
if (cov_bp < 0.99) stop(sprintf("bullpen join coverage too low: %.2f%%", 100 * cov_bp))

num_defaults <- list(
  home_sp_form_ra5 = LG_RUNS_START, away_sp_form_ra5 = LG_RUNS_START,
  home_sp_form_ra_season = LG_RUNS_START, away_sp_form_ra_season = LG_RUNS_START,
  home_sp_rest_days = 5, away_sp_rest_days = 5,
  home_sp_starts_prior = 0, away_sp_starts_prior = 0,
  home_bp_bf_3d = 0, away_bp_bf_3d = 0,
  home_bp_arms_3d = 0, away_bp_arms_3d = 0,
  home_team_rest = 5, away_team_rest = 5
)
for (cc in names(num_defaults)) out[is.na(get(cc)), (cc) := num_defaults[[cc]]]

out <- out[, .(game_id, season,
               home_sp_form_ra5, away_sp_form_ra5,
               home_sp_form_ra_season, away_sp_form_ra_season,
               home_sp_rest_days, away_sp_rest_days,
               home_sp_starts_prior, away_sp_starts_prior,
               home_bp_bf_3d, away_bp_bf_3d, home_bp_arms_3d, away_bp_arms_3d,
               home_team_rest, away_team_rest)]
setorder(out, season, game_id)

if (dir.exists(out_dir)) unlink(out_dir, recursive = TRUE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
arrow::write_dataset(as.data.frame(out), path = out_dir, format = "parquet",
                     partitioning = "season", compression = "zstd")

cat(sprintf("   rows=%d games=%d seasons=%d\n", nrow(out), uniqueN(out$game_id), uniqueN(out$season)))
cat(sprintf("   coverage: prior-start>0 = %.1f%% | form_ra5 sd = %.2f | rest median = %.0f\n",
            100 * mean(out$home_sp_starts_prior > 0), sd(out$home_sp_form_ra5),
            median(out$home_sp_rest_days)))
cat(sprintf("   output: %s\n", out_dir))
