library(testthat)
library(tibble)
library(arrow)
library(jsonlite)

source(file.path(if (file.exists("R/ops_alert.R")) "." else "..", "R/ops_alert.R"))
source(file.path(if (file.exists("R/daily_ops_digest.R")) "." else "..", "R/daily_ops_digest.R"))

test_that("validate_alert_webhook_url enforces HTTPS for remote hosts and allows localhost mocks", {
  expect_equal(validate_alert_webhook_url("https://ntfy.sh/mlbr_secret_topic"), "https://ntfy.sh/mlbr_secret_topic")
  expect_equal(validate_alert_webhook_url("http://127.0.0.1:8080/hook"), "http://127.0.0.1:8080/hook")
  expect_equal(validate_alert_webhook_url("http://localhost:9000/test"), "http://localhost:9000/test")

  expect_error(validate_alert_webhook_url("http://evil.example.com/hook"), "HTTPS")
  expect_error(validate_alert_webhook_url("https://ntfy.sh/a b"), "whitespace")
  expect_error(validate_alert_webhook_url(""), "empty")
  expect_error(validate_alert_webhook_url(NA_character_), "character scalar")
})

test_that("detect_alert_format and build_alert_payload format ntfy, discord, slack, and generic cleanly", {
  expect_equal(detect_alert_format("https://ntfy.sh/mytopic"), "ntfy")
  expect_equal(detect_alert_format("https://discord.com/api/webhooks/123/abc"), "discord")
  expect_equal(detect_alert_format("https://hooks.slack.com/services/T0/B0/XX"), "slack")
  expect_equal(detect_alert_format("https://ops.example.com/webhook"), "generic")

  p_ntfy <- build_alert_payload("HALT", "Kill Switch", "apiKey=SECRET999 Authorization: Bearer JWT_SECRET_XYZ https://hooks.example.com?key=QSECRET", format = "ntfy")
  expect_match(p_ntfy$body, "apiKey=\\[REDACTED\\]")
  expect_false(grepl("SECRET999", p_ntfy$body, fixed = TRUE))
  expect_false(grepl("JWT_SECRET_XYZ", p_ntfy$body, fixed = TRUE))
  expect_false(grepl("QSECRET", p_ntfy$body, fixed = TRUE))
  expect_true(any(grepl("Priority: urgent", p_ntfy$headers, fixed = TRUE)))

  pem_txt <- "-----BEGIN PRIVATE KEY-----\nMIIEvQIBADANBgkqhkiG\n-----END PRIVATE KEY-----"
  expect_false(grepl("MIIEvQIBADANBgkqhkiG", scrub_alert_text(pem_txt), fixed = TRUE))
  expect_match(scrub_alert_text(pem_txt), "\\[REDACTED_PRIVATE_KEY\\]")

  p_disc <- build_alert_payload("WARN", "Stale Bronze", "Check rosters", format = "discord")
  js_d <- jsonlite::fromJSON(p_disc$body)
  expect_match(js_d$content, "\\[MLBR WARN\\]")

  p_slk <- build_alert_payload("ERROR", "Unit Failed", "journalctl", format = "slack")
  js_s <- jsonlite::fromJSON(p_slk$body)
  expect_match(js_s$text, "\\[MLBR ERROR\\]")

  p_gen <- build_alert_payload("INFO", "Test", "ok", format = "generic")
  js_g <- jsonlite::fromJSON(p_gen$body)
  expect_equal(js_g$source, "mlbr")
  expect_equal(js_g$severity, "INFO")
})

test_that("send_ops_alert skips cleanly when unset, supports dry-run, redacts webhook tokens, and dispatches POST", {
  r_skip <- send_ops_alert("HALT", "Test", "msg", webhook_url = "")
  expect_equal(r_skip$status, "SKIPPED_NO_WEBHOOK")

  r_dry <- send_ops_alert("HALT", "Test", "msg", webhook_url = "https://ntfy.sh/super_secret_topic", dry_run = TRUE)
  expect_equal(r_dry$status, "DRY_RUN")
  expect_equal(r_dry$target, "https://ntfy.sh/[REDACTED]")
  expect_false(grepl("super_secret_topic", r_dry$message, fixed = TRUE))

  captured <- list()
  mock_post <- function(url, body_txt, headers = character()) {
    captured <<- list(url = url, body = body_txt, headers = headers)
    TRUE
  }
  r_ok <- send_ops_alert("WARN", "Digest Warn", "body", webhook_url = "https://hooks.slack.com/services/A/B/SECRET", http_post = mock_post)
  expect_equal(r_ok$status, "SENT")
  expect_equal(r_ok$format, "slack")
  expect_false(grepl("SECRET", r_ok$target, fixed = TRUE))
  expect_equal(captured$url, "https://hooks.slack.com/services/A/B/SECRET")

  # Error from http_post must be non-throwing and scrub any leaked URL token
  mock_fail <- function(url, body_txt, headers = character()) {
    stop(paste0("curl failed on ", url))
  }
  r_err <- send_ops_alert("HALT", "Fail", "body", webhook_url = "https://discord.com/api/webhooks/1/SECRET_TOKEN", http_post = mock_fail)
  expect_equal(r_err$status, "ERROR")
  expect_false(grepl("SECRET_TOKEN", r_err$message, fixed = TRUE))
})

test_that("run_daily_ops_digest triggers alert on HALT/WARN and stays silent on OK_OFFSEASON", {
  lake <- tempfile("mlbr_ops_alert_")
  dir.create(file.path(lake, "data/paper_trading"), recursive = TRUE)
  dir.create(file.path(lake, "data/raw/mlbmeta/roster_snapshots/season=2027"), recursive = TRUE)
  dir.create(file.path(lake, "data/raw/mlbmeta/schedule_snapshots/season=2027"), recursive = TRUE)
  arrow::write_parquet(tibble(player_id = 1L), file.path(lake, "data/raw/mlbmeta/roster_snapshots/season=2027/snapshot_date=2027-01-02.parquet"))
  arrow::write_parquet(tibble(game_pk = 1L),   file.path(lake, "data/raw/mlbmeta/schedule_snapshots/season=2027/snapshot_date=2027-01-02.parquet"))

  n_calls <- 0L
  mock_post <- function(url, body_txt, headers = character()) {
    n_calls <<- n_calls + 1L
    TRUE
  }

  # OK_OFFSEASON -> NOT_TRIGGERED
  res_ok <- run_daily_ops_digest(
    args = c("--date", "2027-01-02", "--skip-live-venues"),
    lake_root = lake,
    now_utc = as.POSIXct("2027-01-02 12:00:00", tz = "UTC"),
    webhook_url = "https://ntfy.sh/test_topic",
    alert_http_post = mock_post
  )
  expect_equal(res_ok$digest$overall_status, "OK_OFFSEASON")
  expect_equal(res_ok$digest$alert_status, "NOT_TRIGGERED")
  expect_equal(n_calls, 0L)

  # HALT -> SENT
  bad_df <- tibble(
    game_date         = as.Date("2027-04-01") + 0:34,
    n_orders          = rep(5L, 35L),
    n_settled         = rep(5L, 35L),
    settled_contracts = rep(100L, 35L),
    settled_stake     = rep(50.0, 35L),
    settled_pnl_usd   = rep(-50.0, 35L)
  )
  arrow::write_parquet(bad_df, file.path(lake, "data/paper_trading/live_outs_daily_settlement.parquet"))
  res_halt <- run_daily_ops_digest(
    args = c("--date", "2027-05-10", "--skip-live-venues"),
    lake_root = lake,
    now_utc = as.POSIXct("2027-05-10 12:00:00", tz = "UTC"),
    webhook_url = "https://ntfy.sh/test_topic",
    alert_http_post = mock_post
  )
  expect_equal(res_halt$digest$overall_status, "HALT")
  expect_equal(res_halt$digest$alert_status, "SENT")
  expect_equal(n_calls, 1L)

  # Invalid webhook URL in run_daily_ops_digest must be non-fatal (warns, returns alert_status = ERROR)
  expect_warning(
    res_bad_url <- run_daily_ops_digest(
      args = c("--date", "2027-05-10", "--skip-live-venues"),
      lake_root = lake,
      now_utc = as.POSIXct("2027-05-10 12:00:00", tz = "UTC"),
      webhook_url = "http://evil.example.com/secret_path"
    ),
    "Daily ops alert failed"
  )
  expect_equal(res_bad_url$digest$overall_status, "HALT")
  expect_equal(res_bad_url$digest$alert_status, "ERROR")
})
