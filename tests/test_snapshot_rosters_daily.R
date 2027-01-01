suppressPackageStartupMessages({
  library(testthat)
  library(arrow)
})

source(if (file.exists("R/ingest/snapshot_rosters_daily.R")) {
  "R/ingest/snapshot_rosters_daily.R"
} else {
  "../R/ingest/snapshot_rosters_daily.R"
})

make_mock_teams <- function(n = 30L) {
  abbs <- c("ARI","ATH","ATL","BAL","BOS","CHC","CIN","CLE","COL","CWS",
            "DET","HOU","KC","LAA","LAD","MIA","MIL","MIN","NYM","NYY",
            "PHI","PIT","SD","SEA","SF","STL","TB","TEX","TOR","WSH")[seq_len(n)]
  data.frame(
    id = 100L + seq_len(n),
    abbreviation = abbs,
    name = paste("Team", abbs),
    league.id = rep(c(103L, 104L), length.out = n),
    league.name = rep(c("American League", "National League"), length.out = n),
    division.id = rep(200L:205L, length.out = n),
    division.name = rep("Div", n),
    stringsAsFactors = FALSE
  )
}

make_mock_roster <- function(team_id, season) {
  base_id <- team_id * 1000L
  data.frame(
    jerseyNumber = c("1", "2"),
    parentTeamId = c(team_id, team_id),
    person.id = c(base_id + 1L, base_id + 2L),
    person.fullName = c(paste0("PlayerA_", team_id), paste0("PlayerB_", team_id)),
    position.abbreviation = c("P", "SS"),
    status.code = c("A", "A"),
    stringsAsFactors = FALSE
  )
}

make_mock_tx <- function(start_date, end_date) {
  data.frame(
    id = c(1001L, 1002L),
    date = c("2026-12-10", "2026-12-15"),
    typeCode = c("SFA", "TR"),
    typeDesc = c("Signed as Free Agent", "Trade"),
    person.id = c(115001L, 119002L),
    person.fullName = c("PlayerA_115", "PlayerB_119"),
    toTeam.id = c(115L, 119L),
    stringsAsFactors = FALSE
  )
}

test_that("parse_roster_snapshot_args derives season and tx_start cleanly", {
  cfg <- parse_roster_snapshot_args(c("--date", "2027-01-01"))
  expect_equal(cfg$season, 2027L)
  expect_equal(cfg$tx_start, as.Date("2026-11-01"))
  expect_false(cfg$dry_run)

  cfg_nov <- parse_roster_snapshot_args(c("--date", "2026-11-15", "--dry-run"))
  expect_equal(cfg_nov$season, 2027L)
  expect_equal(cfg_nov$tx_start, as.Date("2026-11-01"))
  expect_true(cfg_nov$dry_run)

  expect_error(parse_roster_snapshot_args(c("--bad-flag")), "Unknown argument")
  expect_error(parse_roster_snapshot_args(c("--date", "2027-01-01", "--tx-start", "2027-02-01")), "on or before")
})

test_that("run_roster_snapshot writes atomic ZSTD Parquet and respects idempotency", {
  tmp_lake <- tempfile("lake_roster_")
  dir.create(tmp_lake, recursive = TRUE)
  on.exit(unlink(tmp_lake, recursive = TRUE), add = TRUE)

  cfg <- parse_roster_snapshot_args(c("--date", "2027-01-01", "--season", "2027", "--throttle", "0"))
  res1 <- run_roster_snapshot(
    cfg, lake = tmp_lake,
    fetch_teams_fn = function(s) make_mock_teams(30L),
    fetch_roster_fn = make_mock_roster,
    fetch_tx_fn = make_mock_tx
  )
  expect_equal(res1$roster$status, "written")
  expect_equal(res1$roster$n_teams, 30L)
  expect_equal(res1$roster$n_rows, 60L)
  expect_equal(res1$transactions$status, "written")
  expect_equal(res1$transactions$n_rows, 2L)

  r_path <- latest_roster_snapshot(tmp_lake, 2027L)
  tx_path <- latest_transactions_snapshot(tmp_lake, 2027L)
  expect_true(file.exists(r_path))
  expect_true(file.exists(tx_path))
  expect_equal(nrow(arrow::read_parquet(r_path)), 60L)
  expect_equal(nrow(arrow::read_parquet(tx_path)), 2L)

  # Idempotent: second run skips without invoking fetchers
  res2 <- run_roster_snapshot(
    cfg, lake = tmp_lake,
    fetch_teams_fn = function(s) stop("should not be called"),
    fetch_roster_fn = function(id, s) stop("should not be called"),
    fetch_tx_fn = function(a, b) stop("should not be called")
  )
  expect_equal(res2$roster$status, "exists")
  expect_equal(res2$transactions$status, "exists")
})

test_that("run_roster_snapshot fails fast when MLB API returns != 30 teams", {
  tmp_lake <- tempfile("lake_roster_fail_")
  dir.create(tmp_lake, recursive = TRUE)
  on.exit(unlink(tmp_lake, recursive = TRUE), add = TRUE)

  cfg <- parse_roster_snapshot_args(c("--date", "2027-01-01", "--season", "2027", "--throttle", "0"))
  expect_error(
    run_roster_snapshot(
      cfg, lake = tmp_lake,
      fetch_teams_fn = function(s) make_mock_teams(29L),
      fetch_roster_fn = make_mock_roster,
      fetch_tx_fn = make_mock_tx
    ),
    "Expected 30 MLB teams"
  )
})

test_that("apply_roster_snapshot_to_projections tags RETAINED, MOVED, and FREE_AGENT_OR_NON40", {
  proj <- data.frame(
    player_id = c(101001L, 102001L, 999999L),
    player_name = c("Stayed", "Traded", "FreeAgent"),
    team = c("ARI", "LAD", "NYY"),
    stringsAsFactors = FALSE
  )
  roster <- data.frame(
    person.id = c(101001L, 102001L),
    team_abbreviation = c("ARI", "BOS"),
    position.abbreviation = c("P", "OF"),
    status.code = c("A", "A"),
    stringsAsFactors = FALSE
  )
  out <- apply_roster_snapshot_to_projections(proj, roster)
  expect_equal(out$team, c("ARI", "BOS", "NYY"))
  expect_equal(out$team_prev, c("ARI", "LAD", "NYY"))
  expect_equal(out$roster_status, c("RETAINED", "MOVED", "FREE_AGENT_OR_NON40"))
})
