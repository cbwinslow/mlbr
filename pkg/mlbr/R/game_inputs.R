# Statcast events that count as a batter faced (Retrosheet BAT_EVENT_FL). Runner-only
# endings such as `truncated_pa` and `caught_stealing_*` are not batting events.
BATTER_EVENTS <- c(
  "field_out", "strikeout", "single", "walk", "double", "home_run", "force_out",
  "grounded_into_double_play", "hit_by_pitch", "sac_fly", "field_error", "triple",
  "sac_bunt", "intent_walk", "fielders_choice", "double_play", "fielders_choice_out",
  "strikeout_double_play", "catcher_interf", "sac_fly_double_play", "triple_play",
  "sac_bunt_double_play", "fan_interference", "batter_interference"
)

sql_list <- function(x) paste(sprintf("'%s'", x), collapse = ", ")

# Pitches of the requested seasons and game types, with the batting side resolved.
statcast_pitches_sql <- function(seasons, game_types) {
  seasons <- suppressWarnings(as.integer(seasons))
  if (!length(seasons) || anyNA(seasons)) stop("seasons must be integers")
  if (!length(game_types) || !all(game_types %in% c("R", "F", "D", "L", "W", "S"))) {
    stop("game_types must be among R, F, D, L, W, S")
  }
  sprintf("
    SELECT game_pk, CAST(game_year AS INTEGER) AS season, CAST(game_date AS DATE) AS game_date,
           game_type, home_team, away_team,
           CASE WHEN inning_topbot = 'Bot' THEN 1 ELSE 0 END AS bat_home,
           at_bat_number, pitch_number,
           CAST(batter AS INTEGER) AS batter, CAST(pitcher AS INTEGER) AS pitcher,
           CAST(fielder_2 AS INTEGER) AS catcher, stand, p_throws, events
    FROM v_statcast
    WHERE game_year IN (%s) AND game_type IN (%s)",
    paste(seasons, collapse = ", "), sql_list(game_types))
}

#' Starting pitchers, catchers and batters faced, from Statcast pitches
#'
#' The starter is the first pitcher each side used and the catcher is the one behind
#' that first pitch. `sp_bf` and `sp_so` are what the starter did in the game, so they
#' are outcomes: only earlier games' values may be used as features.
#'
#' @param con DuckDB connection with a `v_statcast` view.
#' @param seasons Season years.
#' @param game_types Statcast game types; regular season and postseason by default.
#' @return One row per game and side (`is_home_sp`).
#' @export
statcast_game_starts <- function(con, seasons, game_types = c("R", "F", "D", "L", "W")) {
  DBI::dbGetQuery(con, sprintf("
    WITH p AS (%s),
    starter AS (
      SELECT game_pk, bat_home,
             arg_min(pitcher, (at_bat_number, pitch_number)) AS sp_mlbam,
             arg_min(p_throws, (at_bat_number, pitch_number)) AS sp_throws,
             arg_min(catcher, (at_bat_number, pitch_number)) AS cat_mlbam,
             any_value(season) AS season, any_value(game_date) AS game_date,
             any_value(game_type) AS game_type, any_value(home_team) AS home_team,
             any_value(away_team) AS away_team
      FROM p
      GROUP BY game_pk, bat_home
    )
    SELECT s.game_pk, s.season, s.game_date, s.game_type, s.home_team, s.away_team,
           CAST(1 - s.bat_home AS INTEGER) AS is_home_sp,
           s.sp_mlbam, s.sp_throws, s.cat_mlbam,
           CAST(count(p.events) AS INTEGER) AS sp_bf,
           CAST(count(*) FILTER (WHERE p.events IN ('strikeout', 'strikeout_double_play'))
                AS INTEGER) AS sp_so
    FROM starter s
    LEFT JOIN p
      ON p.game_pk = s.game_pk AND p.bat_home = s.bat_home AND p.pitcher = s.sp_mlbam
     AND p.events IN (%s)
    GROUP BY ALL
    ORDER BY s.game_date, s.game_pk, is_home_sp",
    statcast_pitches_sql(seasons, game_types), sql_list(BATTER_EVENTS)))
}

#' Starting batting orders, from Statcast pitches
#'
#' The first nine batters each side sent up, in order of appearance.
#'
#' @inheritParams statcast_game_starts
#' @return One row per game, side (`bat_home`) and `slot`, with the batter's side of the
#'   plate and the opposing pitcher's throwing hand at that first appearance.
#' @export
statcast_starting_lineups <- function(con, seasons, game_types = c("R", "F", "D", "L", "W")) {
  DBI::dbGetQuery(con, sprintf("
    WITH p AS (%s),
    first_seen AS (
      SELECT game_pk, season, bat_home, batter AS bat_mlbam,
             min((at_bat_number, pitch_number)) AS seen,
             arg_min(stand, (at_bat_number, pitch_number)) AS bat_hand,
             arg_min(p_throws, (at_bat_number, pitch_number)) AS opp_pit_hand
      FROM p
      GROUP BY game_pk, season, bat_home, batter
    ),
    ordered AS (
      SELECT *, CAST(row_number() OVER (PARTITION BY game_pk, bat_home ORDER BY seen)
                     AS INTEGER) AS slot
      FROM first_seen
    )
    SELECT game_pk, season, bat_home, slot, bat_mlbam, bat_hand, opp_pit_hand
    FROM ordered
    WHERE slot <= 9
    ORDER BY game_pk, bat_home, slot",
    statcast_pitches_sql(seasons, game_types)))
}

#' Zero-leakage rolling 1-day and 3-day bullpen pitch workload from Statcast
#'
#' Identifies each club's starting pitcher strictly from Inning 1 (first pitch thrown
#' by each defending club) and aggregates reliever pitches strictly over prior dates
#' (`g2.game_date < g1.game_date`), matching `EXP-013`.
#'
#' @inheritParams statcast_game_starts
#' @param include_same_game_outcomes Logical (default `FALSE`). When `FALSE`,
#'   returns ONLY strictly causal lagged features (`bp_pitches_1d`,
#'   `bp_pitches_3d`, `bp_arm_apps_3d`) so same-game post-hoc reliever usage
#'   can never leak into downstream feature screens. Set `TRUE` only for
#'   post-game diagnostics to also include `bp_pitches_today` and `bp_arms_today`.
#' @return One row per `(game_pk, team_statcast)` with `season`, `game_date`,
#'   `bp_pitches_1d`, `bp_pitches_3d`, and `bp_arm_apps_3d` (plus same-game
#'   post-hoc outcomes `bp_pitches_today`, `bp_arms_today` only when
#'   `include_same_game_outcomes = TRUE`).
#' @export
statcast_bullpen_fatigue <- function(con,
                                     seasons,
                                     game_types = c("R", "F", "D", "L", "W"),
                                     include_same_game_outcomes = FALSE) {
  seasons <- suppressWarnings(as.integer(seasons))
  if (!length(seasons) || anyNA(seasons)) stop("seasons must be integers")
  if (!length(game_types) || !all(game_types %in% c("R", "F", "D", "L", "W", "S"))) {
    stop("game_types must be among R, F, D, L, W, S")
  }
  out <- DBI::dbGetQuery(con, sprintf("
    WITH p_team AS (
      SELECT
        CAST(game_year AS INTEGER) AS season,
        CAST(game_date AS DATE) AS game_date,
        game_pk,
        CASE WHEN inning_topbot = 'Top' THEN home_team ELSE away_team END AS def_team,
        CAST(pitcher AS INTEGER) AS pitcher_mlbam,
        inning, at_bat_number, pitch_number
      FROM v_statcast
      WHERE game_year IN (%s) AND game_type IN (%s) AND pitcher IS NOT NULL
    ),
    starters AS (
      SELECT
        game_pk, def_team,
        arg_min(pitcher_mlbam, (at_bat_number, pitch_number)) AS sp_mlbam
      FROM p_team
      WHERE inning = 1
      GROUP BY game_pk, def_team
    ),
    team_game_daily AS (
      SELECT
        p.season, p.game_date, p.game_pk, p.def_team AS team_statcast,
        CAST(SUM(CASE WHEN p.pitcher_mlbam <> s.sp_mlbam OR s.sp_mlbam IS NULL THEN 1 ELSE 0 END) AS INTEGER) AS bp_pitches_today,
        CAST(COUNT(DISTINCT CASE WHEN p.pitcher_mlbam <> s.sp_mlbam OR s.sp_mlbam IS NULL THEN p.pitcher_mlbam END) AS INTEGER) AS bp_arms_today
      FROM p_team p
      LEFT JOIN starters s ON p.game_pk = s.game_pk AND p.def_team = s.def_team
      GROUP BY p.season, p.game_date, p.game_pk, p.def_team
    )
    SELECT
      g1.season, g1.game_date, g1.game_pk, g1.team_statcast,
      g1.bp_pitches_today, g1.bp_arms_today,
      CAST(COALESCE(SUM(CASE WHEN g2.game_date = g1.game_date - INTERVAL 1 DAY THEN g2.bp_pitches_today ELSE 0 END), 0) AS INTEGER) AS bp_pitches_1d,
      CAST(COALESCE(SUM(CASE WHEN g2.game_date BETWEEN g1.game_date - INTERVAL 3 DAY AND g1.game_date - INTERVAL 1 DAY THEN g2.bp_pitches_today ELSE 0 END), 0) AS INTEGER) AS bp_pitches_3d,
      CAST(COALESCE(SUM(CASE WHEN g2.game_date BETWEEN g1.game_date - INTERVAL 3 DAY AND g1.game_date - INTERVAL 1 DAY THEN g2.bp_arms_today ELSE 0 END), 0) AS INTEGER) AS bp_arm_apps_3d
    FROM team_game_daily g1
    LEFT JOIN team_game_daily g2
      ON g1.team_statcast = g2.team_statcast
     AND g2.game_date BETWEEN g1.game_date - INTERVAL 3 DAY AND g1.game_date - INTERVAL 1 DAY
     AND g2.game_date < g1.game_date
    GROUP BY g1.season, g1.game_date, g1.game_pk, g1.team_statcast,
             g1.bp_pitches_today, g1.bp_arms_today
    ORDER BY g1.game_date, g1.game_pk, g1.team_statcast",
    paste(seasons, collapse = ", "), sql_list(game_types)))
  if (!isTRUE(include_same_game_outcomes)) {
    out <- out[, setdiff(names(out), c("bp_pitches_today", "bp_arms_today")), drop = FALSE]
  }
  out
}

