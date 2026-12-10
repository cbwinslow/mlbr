#!/usr/bin/env Rscript
# ==============================================================================
# Materialize Historical MLB Game Spine (Silver Tier)
#
# Purpose
#   Build a reusable, strictly-causal game-level spine for moneyline (and any
#   other game-outcome) modeling across a multi-season window. Fed by Retrosheet
#   game logs (scores, starting pitchers, park, weather, umpire) plus Chadwick /
#   FanGraphs pitcher ratings and park factors.
#
# Why
#   The production moneyline model (models/14, models/39) trained on two seasons
#   (2024-2025, n=4,859). Retrosheet exposes ~2,430 regular-season games per
#   season back to 2008 in this pipeline (and to 1908 with complete lineups/SP/
#   ump/weather). This materializer codifies the feature contract so training can
#   use 18 seasons (~42k games) without temporal leakage.
#
# Causal contract (NO temporal leakage):
#   * Regular-season filter: per-season [min,max] game_date from v_mlbmeta_schedule
#     where game_type='R'. Postseason always follows the last regular date, so the
#     closed interval excludes it; All-Star squads (ALS/NLS) are dropped.
#   * Team in-season ratings: cumulative wins/runs over games strictly before the
#     current game (data.table grouping, ordered by game_date, game_id).
#   * Prior-season team ratings: previous season only.
#   * SP rating: prior-season FIP (IP-shrunk toward the season league mean).
#   * Elo: updated AFTER each game; the stored value is the pre-game rating.
#
# Output
#   data/features/game_spine_history/season=YYYY/part-0.parquet  (ZSTD)
#
# Usage
#   Rscript R/materialize_game_spine_history.R                 # 2008-2025
#   Rscript R/materialize_game_spine_history.R --start 2010 --end 2024
#   Rscript R/materialize_game_spine_history.R --out /tmp/spine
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
out_dir      <- get_arg("--out", file.path(lake, "data/features/game_spine_history"))

K_SHRINK <- 20.0   # empirical-Bayes prior games for team rates
K_IP     <- 55.0   # prior IP for starter FIP shrinkage
LG_RPG   <- 4.5    # league runs per team per game fallback
HFA_ELO  <- 24.0   # Elo home-field advantage
ELO_K    <- 4.0
ELO_BASE <- 1500.0

cat(sprintf("-> Building game spine %d-%d -> %s\n", start_season, end_season, out_dir))
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))

# ------------------------------------------------------------------------------
# 1. Regular-season date bounds (postseason always falls after the last R date)
# ------------------------------------------------------------------------------
bounds <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT CAST(season AS INTEGER) AS season,
         MIN(TRY_CAST(game_date AS DATE)) AS min_d,
         MAX(TRY_CAST(game_date AS DATE)) AS max_d
  FROM v_mlbmeta_schedule
  WHERE game_type = 'R'
    AND TRY_CAST(season AS INTEGER) BETWEEN %d AND %d
  GROUP BY 1 ORDER BY 1
", start_season, end_season)))
if (nrow(bounds) == 0L) stop("No mlbmeta regular-season bounds found for requested window.")
DBI::dbWriteTable(con, "bounds_df", as.data.frame(bounds), overwrite = TRUE)

# ------------------------------------------------------------------------------
# 2. Retrosheet games, filtered to regular season and known scores
# ------------------------------------------------------------------------------
cat("-> [1/7] Pulling Retrosheet regular-season games...\n")
games <- as.data.table(DBI::dbGetQuery(con, sprintf("
  WITH g AS (
    SELECT GAME_ID AS game_id,
           CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER) AS season,
           CAST(strptime(SUBSTR(GAME_ID, 4, 8), '%%Y%%m%%d') AS DATE) AS game_date,
           HOME_TEAM_ID AS home_retro, AWAY_TEAM_ID AS away_retro,
           CAST(HOME_SCORE_CT AS INTEGER) AS home_runs,
           CAST(AWAY_SCORE_CT AS INTEGER) AS away_runs,
           PARK_ID AS park_id, BASE4_UMP_ID AS hp_ump,
           HOME_START_PIT_ID AS home_sp, AWAY_START_PIT_ID AS away_sp,
           CAST(TEMP_PARK_CT AS DOUBLE) AS temp_f,
           TRY_CAST(WIND_SPEED_PARK_CT AS DOUBLE) AS wind_speed,
           DAYNIGHT_PARK_CD AS daynight
    FROM v_retrosheet_games
    WHERE CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER) BETWEEN %d AND %d
      AND HOME_SCORE_CT IS NOT NULL AND AWAY_SCORE_CT IS NOT NULL
  )
  SELECT g.*
  FROM g JOIN bounds_df b USING (season)
  WHERE g.game_date BETWEEN b.min_d AND b.max_d
    AND g.home_retro NOT IN ('ALS', 'NLS')
    AND g.away_retro NOT IN ('ALS', 'NLS')
  ORDER BY g.game_date, g.game_id
", start_season, end_season)))

# Normalize Athletics code (ATH -> OAK) across eras for team continuity
games[home_retro == "ATH", home_retro := "OAK"]
games[away_retro == "ATH", away_retro := "OAK"]
games <- games[home_runs != away_runs]
games[, home_win := as.integer(home_runs > away_runs)]
cat(sprintf("   %d regular-season games across %d seasons\n",
            nrow(games), uniqueN(games$season)))
if (nrow(games) < 1000L) stop("Suspiciously few games; check the season bounds.")

# ------------------------------------------------------------------------------
# 3. Causal team ratings (in-season cumulative, strictly before current game)
# ------------------------------------------------------------------------------
cat("-> [2/7] Causal in-season team aggregates...\n")
home_tg <- games[, .(game_id, season, game_date, team = home_retro,
                     rs = home_runs, ra = away_runs, win = home_win)]
away_tg <- games[, .(game_id, season, game_date, team = away_retro,
                     rs = away_runs, ra = home_runs,
                     win = as.integer(away_runs > home_runs))]
tg <- rbind(home_tg, away_tg)
setorder(tg, team, season, game_date, game_id)
tg[, `:=`(
  prior_g  = seq_len(.N) - 1L,
  prior_w  = cumsum(win) - win,
  prior_rs = cumsum(rs) - rs,
  prior_ra = cumsum(ra) - ra
), by = .(team, season)]
tg[, `:=`(
  wpct_eb  = (prior_w + K_SHRINK * 0.5) / (prior_g + K_SHRINK),
  rd_pg_eb = (prior_rs - prior_ra) / (prior_g + K_SHRINK),
  rs_pg_eb = (prior_rs + K_SHRINK * LG_RPG) / (prior_g + K_SHRINK),
  ra_pg_eb = (prior_ra + K_SHRINK * LG_RPG) / (prior_g + K_SHRINK)
)]
team_in <- tg[, .(game_id, team, wpct_eb, rd_pg_eb, rs_pg_eb, ra_pg_eb, prior_g)]

# Prior-season team ratings
st <- tg[, .(w = sum(win), g = .N, rs = sum(rs), ra = sum(ra)), by = .(season, team)]
st[, `:=`(wpct = w / g,
          pyth = rs^1.83 / (rs^1.83 + ra^1.83),
          rs_pg = rs / g, ra_pg = ra / g)]
prior <- st[, .(season = season + 1L, team,
                prior_wpct = wpct, prior_pyth = pyth,
                prior_rs_pg = rs_pg, prior_ra_pg = ra_pg,
                prior_games = g)]

# ------------------------------------------------------------------------------
# 4. Causal Elo (pre-game rating; updated after each game)
# ------------------------------------------------------------------------------
cat("-> [3/7] Causal Elo ratings...\n")
n_g <- nrow(games)
elo_diff <- numeric(n_g); elo_p <- numeric(n_g)
elo <- new.env(parent = emptyenv())
h_vec <- games$home_retro; a_vec <- games$away_retro; y_vec <- games$home_win
for (i in seq_len(n_g)) {
  h <- h_vec[i]; a <- a_vec[i]
  rh <- if (exists(h, envir = elo, inherits = FALSE)) get(h, envir = elo) else ELO_BASE
  ra <- if (exists(a, envir = elo, inherits = FALSE)) get(a, envir = elo) else ELO_BASE
  d  <- rh + HFA_ELO - ra
  p  <- 1 / (1 + 10^(-d / 400))
  elo_diff[i] <- d; elo_p[i] <- p
  delta <- ELO_K * (y_vec[i] - p)
  assign(h, rh + delta, envir = elo)
  assign(a, ra - delta, envir = elo)
}
games[, `:=`(elo_diff = elo_diff, elo_p_home = elo_p)]

# ------------------------------------------------------------------------------
# 5. Starting-pitcher prior-season FIP (Chadwick retro -> MLBAM -> FanGraphs)
# ------------------------------------------------------------------------------
cat("-> [4/7] Starter prior-season FIP...\n")
cw <- as.data.table(DBI::dbGetQuery(con, "
  SELECT key_retro, TRY_CAST(key_mlbam AS BIGINT) AS mlbam
  FROM v_chadwick_register
  WHERE key_retro IS NOT NULL AND key_retro <> '' AND key_mlbam IS NOT NULL
"))
cw <- unique(cw[!is.na(mlbam)], by = "key_retro")

fg <- as.data.table(DBI::dbGetQuery(con, "
  SELECT CAST(Season AS INTEGER) AS season,
         TRY_CAST(xMLBAMID AS BIGINT) AS mlbam,
         TRY_CAST(IP AS DOUBLE) AS ip, TRY_CAST(FIP AS DOUBLE) AS fip
  FROM v_fangraphs_pitch
  WHERE xMLBAMID IS NOT NULL AND FIP IS NOT NULL AND IP IS NOT NULL
"))
fg <- fg[!is.na(mlbam) & !is.na(fip) & !is.na(ip)]
lg <- fg[, .(lg_fip = sum(fip * pmax(ip, 1)) / sum(pmax(ip, 1))), by = season]
fg <- merge(fg, lg, by = "season")
fg[, fip_shrunk := (fip * ip + lg_fip * K_IP) / (ip + K_IP)]
fg[, season := season + 1L]  # prior season -> target season
sp_prior <- fg[, .(season, mlbam, sp_fip_prior = fip_shrunk,
                   sp_ip_prior = ip, sp_lg_fip = lg_fip)]

# ------------------------------------------------------------------------------
# 6. Park run factors (2002+ Gold artifact)
# ------------------------------------------------------------------------------
cat("-> [5/7] Park factors + assembly...\n")
pf_path <- file.path(lake, "data/processed/ballpark_factors_2002_2025.parquet")
pf <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT CAST(season AS INTEGER) AS season, team_id,
         TRY_CAST(pf_runs AS DOUBLE) AS park_pf
  FROM read_parquet('%s')
", pf_path)))
pf <- unique(pf[!is.na(park_pf)], by = c("season", "team_id"))

# ------------------------------------------------------------------------------
# 7. Assemble model-ready spine
# ------------------------------------------------------------------------------
spine <- games[, .(game_id, season, game_date, home_retro, away_retro,
                   home_runs, away_runs, home_win, home_sp, away_sp,
                   park_id, hp_ump, temp_f, wind_speed, daynight,
                   elo_diff, elo_p_home)]

spine <- merge(spine, team_in[, .(game_id, home_retro = team, home_wpct_eb = wpct_eb,
                                  home_rd_eb = rd_pg_eb, home_rs_eb = rs_pg_eb,
                                  home_ra_eb = ra_pg_eb, home_prior_g = prior_g)],
               by = c("game_id", "home_retro"), all.x = TRUE)
spine <- merge(spine, team_in[, .(game_id, away_retro = team, away_wpct_eb = wpct_eb,
                                  away_rd_eb = rd_pg_eb, away_rs_eb = rs_pg_eb,
                                  away_ra_eb = ra_pg_eb, away_prior_g = prior_g)],
               by = c("game_id", "away_retro"), all.x = TRUE)
spine <- merge(spine, prior[, .(season, home_retro = team, home_prior_wpct = prior_wpct,
                                home_prior_pyth = prior_pyth, home_prior_rs = prior_rs_pg,
                                home_prior_ra = prior_ra_pg)],
               by = c("season", "home_retro"), all.x = TRUE)
spine <- merge(spine, prior[, .(season, away_retro = team, away_prior_wpct = prior_wpct,
                                away_prior_pyth = prior_pyth, away_prior_rs = prior_rs_pg,
                                away_prior_ra = prior_ra_pg)],
               by = c("season", "away_retro"), all.x = TRUE)

spine <- merge(spine, cw[, .(home_sp = key_retro, home_sp_mlbam = mlbam)],
               by = "home_sp", all.x = TRUE)
spine <- merge(spine, cw[, .(away_sp = key_retro, away_sp_mlbam = mlbam)],
               by = "away_sp", all.x = TRUE)
spine <- merge(spine, sp_prior[, .(season, home_sp_mlbam = mlbam,
                                   home_sp_fip = sp_fip_prior, home_sp_ip = sp_ip_prior,
                                   home_lg_fip = sp_lg_fip)],
               by = c("season", "home_sp_mlbam"), all.x = TRUE)
spine <- merge(spine, sp_prior[, .(season, away_sp_mlbam = mlbam,
                                   away_sp_fip = sp_fip_prior, away_sp_ip = sp_ip_prior,
                                   away_lg_fip = sp_lg_fip)],
               by = c("season", "away_sp_mlbam"), all.x = TRUE)
spine <- merge(spine, pf[, .(season, home_retro = team_id, park_pf)],
               by = c("season", "home_retro"), all.x = TRUE)

# ---- league-appropriate fallbacks -------------------------------------------
lg_by <- setNames(lg$lg_fip, as.character(lg$season))
spine[, home_sp_fip := fcoalesce(home_sp_fip, lg_by[as.character(season)])]
spine[, away_sp_fip := fcoalesce(away_sp_fip, lg_by[as.character(season)])]
if (anyNA(spine$home_sp_fip)) spine[is.na(home_sp_fip), home_sp_fip := median(home_sp_fip, na.rm = TRUE)]
if (anyNA(spine$away_sp_fip)) spine[is.na(away_sp_fip), away_sp_fip := median(away_sp_fip, na.rm = TRUE)]

for (cc in c("home_prior_wpct", "away_prior_wpct", "home_prior_pyth", "away_prior_pyth"))
  spine[is.na(get(cc)), (cc) := 0.5]
for (cc in c("home_wpct_eb", "away_wpct_eb"))
  spine[is.na(get(cc)), (cc) := 0.5]
for (cc in c("home_rd_eb", "away_rd_eb"))
  spine[is.na(get(cc)), (cc) := 0.0]
for (cc in c("home_rs_eb", "away_rs_eb", "home_ra_eb", "away_ra_eb"))
  spine[is.na(get(cc)), (cc) := LG_RPG]
for (cc in c("home_prior_rs", "away_prior_rs", "home_prior_ra", "away_prior_ra"))
  spine[is.na(get(cc)), (cc) := LG_RPG]
spine[is.na(park_pf), park_pf := 100.0]
spine[is.na(temp_f), temp_f := median(temp_f, na.rm = TRUE)]
spine[is.na(wind_speed), wind_speed := median(wind_speed, na.rm = TRUE)]
spine[is.na(elo_diff), elo_diff := HFA_ELO]
spine[is.na(elo_p_home), elo_p_home := 0.54]
spine[, is_day := as.integer(grepl("^D", daynight, ignore.case = TRUE))]
spine[is.na(is_day), is_day := 0L]

# ---- model-ready difference features ----------------------------------------
spine[, `:=`(
  wpct_diff        = home_wpct_eb - away_wpct_eb,
  rd_diff          = home_rd_eb - away_rd_eb,
  rs_diff          = home_rs_eb - away_rs_eb,
  ra_diff          = home_ra_eb - away_ra_eb,
  prior_wpct_diff  = home_prior_wpct - away_prior_wpct,
  prior_pyth_diff  = home_prior_pyth - away_prior_pyth,
  prior_off_diff   = home_prior_rs - away_prior_rs,
  prior_def_diff   = away_prior_ra - home_prior_ra,
  sp_fip_diff      = away_sp_fip - home_sp_fip
)]
setorder(spine, season, game_date, game_id)

# ------------------------------------------------------------------------------
# 8. Write partitioned Silver parquet
# ------------------------------------------------------------------------------
cat("-> [6/7] Writing partitioned parquet...\n")
if (dir.exists(out_dir)) unlink(out_dir, recursive = TRUE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
arrow::write_dataset(
  as.data.frame(spine), path = out_dir, format = "parquet",
  partitioning = "season", compression = "zstd"
)

coverage <- sapply(
  c("home_prior_wpct", "home_wpct_eb", "home_sp_fip", "park_pf", "temp_f", "wind_speed"),
  function(cc) mean(!is.na(spine[[cc]]))
)
cat("-> [7/7] Done.\n")
cat(sprintf("   rows=%d  seasons=%d  home_win_rate=%.4f\n",
            nrow(spine), uniqueN(spine$season), mean(spine$home_win)))
cat("   feature coverage: ", paste(sprintf("%s=%.1f%%", names(coverage), 100 * coverage), collapse = "  "), "\n", sep = "")
cat(sprintf("   output: %s\n", out_dir))
