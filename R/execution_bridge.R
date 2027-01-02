#!/usr/bin/env Rscript
# ==============================================================================
# Thin R -> Python Execution Bridge for Decoupled Kalshi Adapter (EXP-104)
# ==============================================================================
# Delegates order validation, RSA-PSS signing, IOC submission, and fill
# reconciliation to `python -m python.execution` so R strategy runners never
# duplicate cryptographic signing or venue-specific REST logic.
#
# Defaults strictly to `mode = "dry-run"`. Real-money execution (`mode = "live"`)
# requires BOTH `live_confirm = TRUE` AND `MLBR_LIVE_TRADING_ARM=I_UNDERSTAND_LIVE_MONEY`.
# ==============================================================================

suppressPackageStartupMessages({
  library(jsonlite)
})

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

resolve_execution_repo_root <- function(lake_root = NULL) {
  if (!is.null(lake_root) && nzchar(lake_root)) {
    return(normalizePath(lake_root, winslash = "/", mustWork = TRUE))
  }
  env_root <- Sys.getenv("MLBR_LAKE_ROOT", "")
  if (nzchar(env_root) && dir.exists(file.path(env_root, "python/execution"))) {
    return(normalizePath(env_root, winslash = "/", mustWork = TRUE))
  }
  if (dir.exists("python/execution")) {
    return(normalizePath(".", winslash = "/", mustWork = TRUE))
  }
  if (dir.exists("../python/execution")) {
    return(normalizePath("..", winslash = "/", mustWork = TRUE))
  }
  stop("Could not locate python/execution directory; set MLBR_LAKE_ROOT or pass lake_root.", call. = FALSE)
}

assert_scalar_chr <- function(x, name) {
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(trimws(x))) {
    stop(sprintf("Field '%s' must be a non-empty character scalar.", name), call. = FALSE)
  }
  trimws(x)
}

assert_scalar_int <- function(x, name) {
  if (is.logical(x) || !is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x) || x != floor(x)) {
    stop(sprintf("Field '%s' must be an exact integer scalar.", name), call. = FALSE)
  }
  as.integer(x)
}

assert_scalar_num <- function(x, name) {
  if (is.logical(x) || !is.numeric(x) || length(x) != 1L || is.na(x) || !is.finite(x)) {
    stop(sprintf("Field '%s' must be a finite numeric scalar.", name), call. = FALSE)
  }
  as.numeric(x)
}

build_kalshi_order_intent <- function(client_order_id,
                                      series_ticker,
                                      ticker,
                                      side,
                                      count,
                                      limit_price_cents,
                                      best_quote_cents,
                                      expected_fee_usd = 0.0,
                                      sod_bankroll_usd = 10000.0,
                                      cum_daily_stake_usd = 0.0,
                                      shafer_kill_e = 1.0,
                                      n_settled_days = 0L,
                                      circuit_status = "OK",
                                      time_in_force = "immediate_or_cancel",
                                      action = "buy") {
  list(
    client_order_id     = assert_scalar_chr(client_order_id, "client_order_id"),
    venue               = "kalshi",
    series_ticker       = toupper(assert_scalar_chr(series_ticker, "series_ticker")),
    ticker              = assert_scalar_chr(ticker, "ticker"),
    side                = toupper(assert_scalar_chr(side, "side")),
    action              = tolower(assert_scalar_chr(action, "action")),
    count               = assert_scalar_int(count, "count"),
    limit_price_cents   = assert_scalar_int(limit_price_cents, "limit_price_cents"),
    best_quote_cents    = assert_scalar_int(best_quote_cents, "best_quote_cents"),
    time_in_force       = tolower(assert_scalar_chr(time_in_force, "time_in_force")),
    expected_fee_usd    = assert_scalar_num(expected_fee_usd, "expected_fee_usd"),
    sod_bankroll_usd    = assert_scalar_num(sod_bankroll_usd, "sod_bankroll_usd"),
    cum_daily_stake_usd = assert_scalar_num(cum_daily_stake_usd, "cum_daily_stake_usd"),
    shafer_kill_e       = assert_scalar_num(shafer_kill_e, "shafer_kill_e"),
    n_settled_days      = assert_scalar_int(n_settled_days, "n_settled_days"),
    circuit_status      = toupper(assert_scalar_chr(circuit_status, "circuit_status"))
  )
}

run_kalshi_adapter_cli <- function(cli_args,
                                   repo_root = NULL,
                                   python_bin = "python3") {
  root <- resolve_execution_repo_root(repo_root)
  py_cmd <- assert_scalar_chr(python_bin, "python_bin")
  py_exe <- unname(Sys.which(py_cmd))
  if (!nzchar(py_exe)) {
    stop(sprintf("Python executable not found on PATH: %s", py_cmd), call. = FALSE)
  }
  full_args <- c("-m", "python.execution", as.character(cli_args))
  old_pp <- Sys.getenv("PYTHONPATH", unset = "")
  new_pp <- if (nzchar(old_pp)) paste(root, old_pp, sep = .Platform$path.sep) else root
  out_file <- tempfile("kalshi_out_", fileext = ".json")
  err_file <- tempfile("kalshi_err_", fileext = ".json")
  on.exit(unlink(c(out_file, err_file)), add = TRUE)

  # system2() quotes `command` itself; shell-quote every CLI arg and PYTHONPATH to prevent injection
  status <- system2(
    command = py_exe,
    args    = vapply(full_args, shQuote, character(1L)),
    stdout  = out_file,
    stderr  = err_file,
    env     = c(paste0("PYTHONPATH=", shQuote(new_pp)))
  )

  out_txt <- if (file.exists(out_file)) paste(readLines(out_file, warn = FALSE), collapse = "\n") else ""
  err_txt <- if (file.exists(err_file)) paste(readLines(err_file, warn = FALSE), collapse = "\n") else ""

  if (!identical(as.integer(status), 0L)) {
    msg <- err_txt
    parsed_err <- tryCatch(jsonlite::fromJSON(err_txt), error = function(e) NULL)
    if (!is.null(parsed_err) && !is.null(parsed_err$message)) {
      msg <- sprintf("[%s] %s", parsed_err$error_type %||% "ExecutionError", parsed_err$message)
    }
    stop(sprintf("Kalshi execution adapter failed (exit %d): %s", as.integer(status), msg), call. = FALSE)
  }

  jsonlite::fromJSON(out_txt, simplifyVector = TRUE)
}

check_kalshi_execution_health <- function(mode = "dry-run",
                                          lake_root = NULL,
                                          repo_root = NULL,
                                          python_bin = "python3") {
  mode_str <- tolower(assert_scalar_chr(mode, "mode"))
  args <- c("--mode", mode_str, "--action", "health")
  if (!is.null(lake_root) && nzchar(lake_root)) {
    args <- c(args, "--lake-root", assert_scalar_chr(lake_root, "lake_root"))
  }
  run_kalshi_adapter_cli(args, repo_root = repo_root, python_bin = python_bin)
}

submit_kalshi_order_intent <- function(intent,
                                       mode = "dry-run",
                                       live_confirm = FALSE,
                                       lake_root = NULL,
                                       repo_root = NULL,
                                       base_url = NULL,
                                       python_bin = "python3") {
  mode_str <- tolower(assert_scalar_chr(mode, "mode"))
  if (!(mode_str %in% c("dry-run", "demo", "live"))) {
    stop(sprintf("Invalid mode '%s': must be 'dry-run', 'demo', or 'live'.", mode_str), call. = FALSE)
  }
  intent_file <- tempfile("kalshi_intent_", fileext = ".json")
  on.exit(unlink(intent_file), add = TRUE)
  writeLines(
    jsonlite::toJSON(intent, auto_unbox = TRUE, digits = NA, null = "null"),
    intent_file,
    useBytes = TRUE
  )

  args <- c("--mode", mode_str, "--action", "submit", "--intent-json", intent_file)
  if (isTRUE(live_confirm)) {
    args <- c(args, "--live-confirm")
  }
  if (!is.null(lake_root) && nzchar(lake_root)) {
    args <- c(args, "--lake-root", assert_scalar_chr(lake_root, "lake_root"))
  }
  if (!is.null(base_url) && nzchar(base_url)) {
    args <- c(args, "--base-url", assert_scalar_chr(base_url, "base_url"))
  }
  run_kalshi_adapter_cli(args, repo_root = repo_root, python_bin = python_bin)
}

reconcile_kalshi_order_fills <- function(order_ids,
                                         mode = "demo",
                                         lake_root = NULL,
                                         repo_root = NULL,
                                         base_url = NULL,
                                         python_bin = "python3") {
  mode_str <- tolower(assert_scalar_chr(mode, "mode"))
  if (!(mode_str %in% c("dry-run", "demo", "live"))) {
    stop(sprintf("Invalid mode '%s': must be 'dry-run', 'demo', or 'live'.", mode_str), call. = FALSE)
  }
  oids <- unique(trimws(as.character(order_ids)))
  oids <- oids[!is.na(oids) & nzchar(oids)]
  if (length(oids) == 0L) {
    return(list(reconciliation = list()))
  }
  if (any(grepl("[^A-Za-z0-9._-]", oids))) {
    stop("Invalid order_id: must contain only [A-Za-z0-9._-].", call. = FALSE)
  }
  args <- c("--mode", mode_str, "--action", "reconcile", "--order-ids", paste(oids, collapse = ","))
  if (!is.null(lake_root) && nzchar(lake_root)) {
    args <- c(args, "--lake-root", assert_scalar_chr(lake_root, "lake_root"))
  }
  if (!is.null(base_url) && nzchar(base_url)) {
    args <- c(args, "--base-url", assert_scalar_chr(base_url, "base_url"))
  }
  run_kalshi_adapter_cli(args, repo_root = repo_root, python_bin = python_bin)
}
