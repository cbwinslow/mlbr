#!/usr/bin/env Rscript
# ==============================================================================
# MLBR Ops Push/Webhook Alerting Helper (EXP-105 / CLO-387)
# ==============================================================================
# Sends optional, secret-safe push alerts via ${MLBR_ALERT_WEBHOOK_URL}
# (supporting ntfy, Discord, Slack, and generic JSON webhooks) for:
#   - R/daily_ops_digest.R HALT / WARN states
#   - systemd OnFailure=mlbr-notify-failure@%n.service crash notifications
#
# Invariants:
#   - Strictly opt-in: when MLBR_ALERT_WEBHOOK_URL is unset, exits 0 cleanly.
#   - HTTPS-only for remote hosts (http://127.0.0.1 / localhost allowed for tests).
#   - Zero secret leakage: scrubs tokens, API keys, and full webhook URLs.
#   - Disables 3xx redirects (--max-redirs 0) and shell-quotes all curl args.
# ==============================================================================

suppressPackageStartupMessages({
  library(jsonlite)
})

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

scrub_alert_text <- function(txt) {
  s <- paste(as.character(txt %||% ""), collapse = "\n")
  s <- gsub("-----BEGIN [A-Z0-9 ]*PRIVATE KEY-----[\\s\\S]*?-----END [A-Z0-9 ]*PRIVATE KEY-----", "[REDACTED_PRIVATE_KEY]", s, perl = TRUE)
  s <- gsub("(apiKey|api_key|token|secret|password|signature)=[^&[:space:]\"']+", "\\1=[REDACTED]", s, ignore.case = TRUE)
  s <- gsub("(Authorization)[[:space:]]*[:=][[:space:]]*(Bearer[[:space:]]+)?\"?[^[:space:],;\"']+\"?", "\\1: [REDACTED]", s, ignore.case = TRUE)
  s <- gsub("\\bBearer[[:space:]]+\"?[^[:space:],;\"']+\"?", "Bearer [REDACTED]", s, ignore.case = TRUE, perl = TRUE)
  s <- gsub("(KALSHI-ACCESS-SIGNATURE|KALSHI-ACCESS-KEY)[[:space:]]*[:=][[:space:]]*\"?[^[:space:],;\"']+\"?", "\\1: [REDACTED]", s, ignore.case = TRUE)
  s <- gsub("https?://[^/?#[:space:]\"']+[/?#][^[:space:]\"']+", "[REDACTED_URL]", s, ignore.case = TRUE)
  s
}

redact_webhook_url <- function(url) {
  u <- trimws(as.character(url %||% ""))
  if (!nzchar(u)) return("")
  m <- regexec("^(https?://[^/?#]+)", u, ignore.case = TRUE)
  hits <- regmatches(u, m)[[1]]
  if (length(hits) >= 2L) paste0(hits[2L], "/[REDACTED]") else "[REDACTED_URL]"
}

validate_alert_webhook_url <- function(url) {
  if (!is.character(url) || length(url) != 1L || is.na(url)) {
    stop("Invalid webhook URL: must be a character scalar.", call. = FALSE)
  }
  u <- trimws(url)
  if (!nzchar(u)) stop("Invalid webhook URL: empty string.", call. = FALSE)
  if (grepl("[[:space:][:cntrl:]]", u)) {
    stop("Invalid webhook URL: must not contain whitespace or control characters.", call. = FALSE)
  }
  if (grepl("^https://[A-Za-z0-9._-]+(:[0-9]+)?(/|$)", u, ignore.case = TRUE)) {
    return(u)
  }
  if (grepl("^http://(127\\.0\\.0\\.1|localhost)(:[0-9]+)?(/|$)", u, ignore.case = TRUE)) {
    return(u)
  }
  stop("Unsafe webhook URL: HTTPS is required for all non-localhost endpoints.", call. = FALSE)
}

detect_alert_format <- function(url, format = "auto") {
  fmt <- tolower(trimws(as.character(format %||% "auto")))
  if (fmt %in% c("ntfy", "discord", "slack", "generic")) return(fmt)
  if (fmt != "auto") {
    stop(sprintf("Invalid alert format '%s': must be auto, ntfy, discord, slack, or generic.", fmt), call. = FALSE)
  }
  u_low <- tolower(url)
  if (grepl("discord\\.com/api/webhooks/|discordapp\\.com/api/webhooks/", u_low)) return("discord")
  if (grepl("hooks\\.slack\\.com/", u_low)) return("slack")
  if (grepl("ntfy\\.sh/|/ntfy/", u_low)) return("ntfy")
  "generic"
}

build_alert_payload <- function(severity, title, message, format = "generic") {
  sev <- toupper(trimws(as.character(severity %||% "INFO")))
  if (!(sev %in% c("INFO", "WARN", "ERROR", "HALT", "CRITICAL"))) sev <- "INFO"
  clean_title <- gsub("[\r\n]+", " ", scrub_alert_text(paste(as.character(title %||% ""), collapse = " ")))
  clean_msg   <- scrub_alert_text(paste(as.character(message %||% ""), collapse = "\n"))
  ts_utc      <- format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")

  if (format == "ntfy") {
    prio <- if (sev %in% c("HALT", "CRITICAL")) "urgent" else if (sev %in% c("WARN", "ERROR")) "high" else "default"
    tag  <- if (sev %in% c("HALT", "CRITICAL")) "rotating_light" else if (sev %in% c("WARN", "ERROR")) "warning" else "white_check_mark"
    return(list(
      body    = clean_msg,
      headers = c(
        paste0("Title: [MLBR ", sev, "] ", clean_title),
        paste0("Priority: ", prio),
        paste0("Tags: ", tag),
        "Content-Type: text/plain; charset=utf-8"
      )
    ))
  }

  if (format == "discord") {
    content <- sprintf("**[MLBR %s] %s**\n%s\n_(%s)_", sev, clean_title, clean_msg, ts_utc)
    if (nchar(content) > 1950L) content <- paste0(substr(content, 1L, 1947L), "...")
    return(list(
      body    = as.character(jsonlite::toJSON(list(content = content), auto_unbox = TRUE)),
      headers = c("Content-Type: application/json")
    ))
  }

  if (format == "slack") {
    text <- sprintf("*[MLBR %s] %s*\n%s\n_%s_", sev, clean_title, clean_msg, ts_utc)
    return(list(
      body    = as.character(jsonlite::toJSON(list(text = text), auto_unbox = TRUE)),
      headers = c("Content-Type: application/json")
    ))
  }

  # Generic JSON webhook
  payload <- list(
    source   = "mlbr",
    severity = sev,
    title    = clean_title,
    message  = clean_msg,
    ts_utc   = ts_utc
  )
  list(
    body    = as.character(jsonlite::toJSON(payload, auto_unbox = TRUE)),
    headers = c("Content-Type: application/json")
  )
}

default_alert_http_post <- function(url, body_txt, headers = character(), timeout_sec = 10L) {
  curl_exe <- unname(Sys.which("curl"))
  if (!nzchar(curl_exe)) stop("curl executable not found on PATH.", call. = FALSE)
  safe_url <- validate_alert_webhook_url(url)

  body_file <- tempfile("mlbr_alert_body_", fileext = ".txt")
  cfg_file  <- tempfile("mlbr_alert_cfg_",  fileext = ".curl")
  err_file  <- tempfile("mlbr_alert_err_",  fileext = ".txt")
  on.exit(unlink(c(body_file, cfg_file, err_file)), add = TRUE)

  writeBin(charToRaw(enc2utf8(paste(as.character(body_txt), collapse = "\n"))), body_file)
  Sys.chmod(body_file, mode = "0600")

  # Write URL and headers to a 0600 curl config file (-K) so webhook tokens never appear in /proc/<pid>/cmdline
  esc_cfg <- function(v) {
    v <- gsub("\\\\", "\\\\\\\\", v)
    gsub("\"", "\\\\\"", v)
  }
  cfg_lines <- c(sprintf('url = "%s"', esc_cfg(safe_url)))
  for (h in headers) {
    h_str <- as.character(h)
    if (grepl("[\r\n[:cntrl:]]", h_str) || startsWith(trimws(h_str), "@")) {
      stop("Unsafe HTTP header rejected.", call. = FALSE)
    }
    cfg_lines <- c(cfg_lines, sprintf('header = "%s"', esc_cfg(h_str)))
  }
  writeLines(cfg_lines, cfg_file, useBytes = TRUE)
  Sys.chmod(cfg_file, mode = "0600")

  args <- c(
    "-sS", "--fail", "--globoff",
    "--max-time", as.character(as.integer(timeout_sec)),
    "--max-redirs", "0",
    "-X", "POST",
    "-K", cfg_file,
    "--data-binary", paste0("@", body_file)
  )

  status <- system2(
    command = curl_exe,
    args    = vapply(args, shQuote, character(1L)),
    stdout  = FALSE,
    stderr  = err_file
  )
  if (!identical(as.integer(status), 0L)) {
    err_txt <- if (file.exists(err_file)) paste(readLines(err_file, warn = FALSE), collapse = " ") else ""
    stop(sprintf("Webhook POST failed (curl exit %d): %s", as.integer(status), scrub_alert_text(err_txt)), call. = FALSE)
  }
  invisible(TRUE)
}

send_ops_alert <- function(severity,
                           title,
                           message,
                           webhook_url = Sys.getenv("MLBR_ALERT_WEBHOOK_URL", ""),
                           format = Sys.getenv("MLBR_ALERT_FORMAT", "auto"),
                           dry_run = FALSE,
                           http_post = default_alert_http_post) {
  raw_url <- trimws(as.character(webhook_url %||% ""))
  if (!nzchar(raw_url)) {
    return(list(
      status  = "SKIPPED_NO_WEBHOOK",
      format  = "none",
      target  = "",
      message = "MLBR_ALERT_WEBHOOK_URL not set."
    ))
  }

  safe_url <- validate_alert_webhook_url(raw_url)
  fmt      <- detect_alert_format(safe_url, format = format)
  built    <- build_alert_payload(severity, title, message, format = fmt)
  redacted <- redact_webhook_url(safe_url)

  if (isTRUE(dry_run)) {
    return(list(
      status  = "DRY_RUN",
      format  = fmt,
      target  = redacted,
      headers = built$headers,
      payload = built$body,
      message = sprintf("Dry-run alert prepared for %s (%s).", redacted, fmt)
    ))
  }

  tryCatch({
    http_post(safe_url, built$body, headers = built$headers)
    list(
      status  = "SENT",
      format  = fmt,
      target  = redacted,
      message = sprintf("Alert delivered to %s (%s).", redacted, fmt)
    )
  }, error = function(e) {
    list(
      status  = "ERROR",
      format  = fmt,
      target  = redacted,
      message = scrub_alert_text(conditionMessage(e))
    )
  })
}

parse_alert_cli_args <- function(args) {
  cfg <- list(
    severity = "INFO",
    title    = "MLBR Ops Notification",
    message  = "",
    format   = Sys.getenv("MLBR_ALERT_FORMAT", "auto"),
    dry_run  = FALSE
  )
  require_val <- function(flag, idx) {
    if (idx >= length(args) || is.na(args[idx + 1L]) || !nzchar(args[idx + 1L])) {
      stop(sprintf("Missing value for CLI argument: %s", flag), call. = FALSE)
    }
    args[idx + 1L]
  }
  i <- 1L
  while (i <= length(args)) {
    a <- args[i]
    if (a == "--severity")     { cfg$severity <- require_val(a, i); i <- i + 2L }
    else if (a == "--title")   { cfg$title    <- require_val(a, i); i <- i + 2L }
    else if (a == "--message") { cfg$message  <- require_val(a, i); i <- i + 2L }
    else if (a == "--format")  { cfg$format   <- require_val(a, i); i <- i + 2L }
    else if (a == "--dry-run") { cfg$dry_run  <- TRUE; i <- i + 1L }
    else { stop(sprintf("Unknown CLI argument: %s", a), call. = FALSE) }
  }
  cfg
}

if (sys.nframe() == 0L) {
  cfg <- parse_alert_cli_args(commandArgs(trailingOnly = TRUE))
  res <- send_ops_alert(
    severity = cfg$severity,
    title    = cfg$title,
    message  = cfg$message,
    format   = cfg$format,
    dry_run  = cfg$dry_run
  )
  cat(sprintf("[ops_alert] status=%s | format=%s | target=%s | %s\n",
              res$status, res$format, res$target, res$message))
  if (identical(res$status, "ERROR")) quit(save = "no", status = 1L)
}
