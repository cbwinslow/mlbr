#!/usr/bin/env Rscript
# ==============================================================================
# EOD Demo/Live Fill & Slippage Reconciliation Engine (EXP-107 / CLO-389)
# ==============================================================================
# Reads gitignored `data/paper_trading/execution_audit_*.jsonl` for submitted
# `demo`/`live` Kalshi BUY IOC orders, reconciles realized venue fills via
# `R/execution_bridge.R` (`GET /portfolio/fills?order_id=...`), computes fill
# rates & realized slippage vs submitted limit prices, flags anomalies
# (overfill, worse-than-limit, unmatched order_id, submit/fill mismatch), and
# atomically writes `data/paper_trading/demo_fill_reconciliation.parquet`
# (strictly ADR-021 confined).
# ==============================================================================

suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
  library(arrow)
  library(dplyr)
  library(tibble)
  library(jsonlite)
})

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

resolve_recon_repo_file <- function(rel_path) {
  if (file.exists(rel_path)) return(rel_path)
  up <- file.path("..", rel_path)
  if (file.exists(up)) return(up)
  lake <- Sys.getenv("MLBR_LAKE_ROOT", "")
  if (nzchar(lake) && file.exists(file.path(lake, rel_path))) {
    return(file.path(lake, rel_path))
  }
  stop(sprintf("Could not locate required repo file: %s", rel_path), call. = FALSE)
}

if (!exists("reconcile_kalshi_order_fills", mode = "function")) {
  source(resolve_recon_repo_file("R/execution_bridge.R"), local = FALSE)
}

assert_not_symlink_path <- function(p) {
  lnk <- suppressWarnings(Sys.readlink(p))
  if (!is.na(lnk) && nzchar(lnk)) {
    stop(sprintf("ADR-021 VIOLATION: symlink rejected in confined path (%s -> %s).", p, lnk), call. = FALSE)
  }
  invisible(TRUE)
}

resolve_recon_out_path <- function(path, lake_root) {
  if (!is.character(path) || length(path) != 1L || is.na(path) || !nzchar(trimws(path))) {
    stop("ADR-021 VIOLATION: reconciliation output path must be a non-empty character scalar.", call. = FALSE)
  }
  norm_in <- sub("/+$", "", gsub("\\\\", "/", trimws(path)))
  if (!nzchar(norm_in) || grepl("(^|/)\\.\\.(/|$)", norm_in)) {
    stop(sprintf("ADR-021 VIOLATION: path traversal rejected: %s", path), call. = FALSE)
  }
  lake_real <- normalizePath(lake_root, winslash = "/", mustWork = TRUE)
  data_dir <- file.path(lake_real, "data")
  allowed_raw <- file.path(lake_real, "data/paper_trading")
  assert_not_symlink_path(data_dir)
  assert_not_symlink_path(allowed_raw)
  if (!dir.exists(allowed_raw)) dir.create(allowed_raw, recursive = TRUE, showWarnings = FALSE)
  allowed <- normalizePath(allowed_raw, winslash = "/", mustWork = TRUE)
  expected_allowed <- paste0(lake_real, "/data/paper_trading")
  if (!identical(allowed, expected_allowed)) {
    stop(sprintf("ADR-021 VIOLATION: data/paper_trading resolved outside lake_root (%s).", allowed), call. = FALSE)
  }

  cand <- if (grepl("^(/|[A-Za-z]:)", norm_in)) norm_in else file.path(lake_real, norm_in)
  cur <- cand
  tail_parts <- character(0L)
  while (!file.exists(cur) && dirname(cur) != cur) {
    assert_not_symlink_path(cur)
    tail_parts <- c(basename(cur), tail_parts)
    cur <- dirname(cur)
  }
  assert_not_symlink_path(cur)
  base_real <- normalizePath(cur, winslash = "/", mustWork = TRUE)
  full_out <- if (length(tail_parts) == 0L) base_real else do.call(file.path, as.list(c(base_real, tail_parts)))
  if (!startsWith(full_out, paste0(allowed, "/"))) {
    stop(sprintf("ADR-021 VIOLATION: reconciliation output must reside inside %s (got %s).", allowed, full_out), call. = FALSE)
  }
  full_out
}

parse_execution_audit_orders <- function(paper_dir, modes = c("demo", "live")) {
  empty_tbl <- tibble(
    audit_date           = as.Date(character()),
    ts_utc               = character(),
    mode                 = character(),
    client_order_id      = character(),
    order_id             = character(),
    ticker               = character(),
    side                 = character(),
    requested_count      = integer(),
    limit_price_cents    = integer(),
    reported_filled      = integer(),
    reported_status      = character()
  )
  if (!dir.exists(paper_dir)) return(empty_tbl)

  files <- sort(list.files(paper_dir, pattern = "^execution_audit_\\d{4}-\\d{2}-\\d{2}\\.jsonl$", full.names = TRUE))
  if (length(files) == 0L) return(empty_tbl)

  rows <- list()
  for (f in files) {
    adate <- suppressWarnings(as.Date(sub("^execution_audit_(\\d{4}-\\d{2}-\\d{2})\\.jsonl$", "\\1", basename(f))))
    lines <- readLines(f, warn = FALSE)
    for (ln in lines) {
      if (!nzchar(trimws(ln))) next
      rec <- tryCatch(jsonlite::fromJSON(ln, simplifyVector = FALSE), error = function(e) NULL)
      if (is.null(rec) || !identical(as.character(rec$event_type %||% ""), "order_submit_result")) next
      p <- rec$payload
      if (!is.list(p)) next
      m_str <- tolower(as.character(p$mode %||% ""))
      oid   <- trimws(as.character(p$order_id %||% ""))
      if (!(m_str %in% modes) || !nzchar(oid)) next

      lim_raw <- suppressWarnings(as.integer(p$limit_price_cents %||% NA_integer_))
      rows[[length(rows) + 1L]] <- tibble(
        audit_date        = adate,
        ts_utc            = as.character(rec$ts_utc %||% NA_character_),
        mode              = m_str,
        client_order_id   = as.character(p$client_order_id %||% ""),
        order_id          = oid,
        ticker            = as.character(p$ticker %||% ""),
        side              = toupper(as.character(p$side %||% "")),
        requested_count   = suppressWarnings(as.integer(p$requested_count %||% 0L)),
        limit_price_cents = lim_raw,
        reported_filled   = suppressWarnings(as.integer(p$filled_count %||% 0L)),
        reported_status   = as.character(p$status %||% "")
      )
    }
  }
  if (length(rows) == 0L) return(empty_tbl)
  # Keep the latest audit record per order_id
  bind_rows(rows) |>
    arrange(desc(ts_utc), order_id) |>
    distinct(order_id, .keep_all = TRUE) |>
    arrange(ts_utc, order_id)
}

reconcile_demo_fills <- function(lake_root = NULL,
                                 mode = "demo",
                                 out_rel = "data/paper_trading/demo_fill_reconciliation.parquet",
                                 batch_size = 50L,
                                 reconcile_fn = NULL) {
  if (is.null(lake_root)) {
    lake_root <- if (nzchar(Sys.getenv("MLBR_LAKE_ROOT", ""))) Sys.getenv("MLBR_LAKE_ROOT") else mlbr::default_lake()
  }
  mode_str <- tolower(trimws(as.character(mode)))
  if (!(mode_str %in% c("demo", "live"))) {
    stop(sprintf("Invalid reconcile mode '%s': must be 'demo' or 'live'.", mode_str), call. = FALSE)
  }
  if (is.logical(batch_size) || !is.numeric(batch_size) || length(batch_size) != 1L ||
      is.na(batch_size) || !is.finite(batch_size) || batch_size < 1 || batch_size != floor(batch_size)) {
    stop("Invalid batch_size: must be a positive integer scalar (>= 1).", call. = FALSE)
  }
  batch_sz <- as.integer(batch_size)

  out_path  <- resolve_recon_out_path(out_rel, lake_root)
  lake_real <- normalizePath(lake_root, winslash = "/", mustWork = TRUE)
  paper_dir <- file.path(lake_real, "data/paper_trading")
  orders    <- parse_execution_audit_orders(paper_dir, modes = mode_str)

  if (nrow(orders) == 0L) {
    return(list(
      status   = "NO_ORDERS",
      n_orders = 0L,
      orders   = tibble(),
      summary  = tibble(
        mode = mode_str, n_orders = 0L, total_requested = 0L, total_filled = 0L,
        fill_rate = NA_real_, mean_slippage_vs_limit_c = NA_real_, n_anomalies = 0L
      ),
      out_path = out_path
    ))
  }

  if (is.null(reconcile_fn)) {
    reconcile_fn <- function(oids) {
      reconcile_kalshi_order_fills(oids, mode = mode_str, lake_root = lake_root)
    }
  }

  oids <- orders$order_id
  chunks <- split(oids, ceiling(seq_along(oids) / batch_sz))
  venue_map <- list()
  for (ch in chunks) {
    res <- reconcile_fn(ch)
    rec <- res$reconciliation %||% list()
    for (nm in names(rec)) {
      venue_map[[nm]] <- rec[[nm]]
    }
  }

  venue_matched <- logical(nrow(orders))
  venue_filled  <- rep(NA_integer_, nrow(orders))
  venue_cost_c  <- rep(NA_real_, nrow(orders))
  venue_n_fills <- rep(NA_integer_, nrow(orders))
  for (i in seq_len(nrow(orders))) {
    oid_i <- orders$order_id[i]
    entry <- venue_map[[oid_i]]
    if (oid_i %in% names(venue_map) && is.list(entry)) {
      venue_matched[i] <- TRUE
      venue_filled[i]  <- as.integer(entry$filled_count %||% 0L)
      venue_cost_c[i]  <- as.numeric(entry$total_cost_cents %||% 0.0)
      fills_obj        <- entry$fills
      venue_n_fills[i] <- if (is.data.frame(fills_obj)) nrow(fills_obj) else length(fills_obj)
    }
  }

  # Note: slippage_vs_limit_cents = venue_avg_fill_cents - limit_price_cents assumes BUY orders
  # (adapter is strictly buy-only per ADR-086): <= 0 is price improvement / exact limit, > 0 is anomaly.
  recon_df <- orders |>
    mutate(
      venue_matched           = venue_matched,
      venue_filled_count      = venue_filled,
      venue_total_cost_cents  = venue_cost_c,
      venue_n_fill_events     = venue_n_fills,
      fill_rate               = ifelse(venue_matched & requested_count > 0L, venue_filled_count / requested_count, NA_real_),
      venue_avg_fill_cents    = ifelse(venue_matched & venue_filled_count > 0L, venue_total_cost_cents / venue_filled_count, NA_real_),
      anomaly_invalid_limit   = is.na(limit_price_cents) | limit_price_cents < 1L | limit_price_cents > 99L,
      slippage_vs_limit_cents = ifelse(!anomaly_invalid_limit & !is.na(venue_avg_fill_cents), venue_avg_fill_cents - limit_price_cents, NA_real_),
      anomaly_unmatched       = !venue_matched,
      anomaly_overfill        = venue_matched & (venue_filled_count > requested_count),
      anomaly_fill_mismatch   = venue_matched & !is.na(reported_filled) & (venue_filled_count != reported_filled),
      anomaly_worse_than_lim  = !is.na(slippage_vs_limit_cents) & slippage_vs_limit_cents > 0.01,
      anomaly_flag            = anomaly_unmatched | anomaly_invalid_limit | anomaly_overfill | anomaly_fill_mismatch | anomaly_worse_than_lim,
      reconciled_utc          = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
    )

  dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
  tmp_out <- tempfile("recon_tmp_", tmpdir = dirname(out_path), fileext = ".parquet")
  on.exit(if (file.exists(tmp_out)) unlink(tmp_out), add = TRUE)
  arrow::write_parquet(recon_df, tmp_out, compression = "zstd")
  if (!file.rename(tmp_out, out_path)) {
    stop(sprintf("Atomic rename failed writing %s", out_path), call. = FALSE)
  }

  tot_req <- sum(recon_df$requested_count, na.rm = TRUE)
  tot_fil <- sum(recon_df$venue_filled_count, na.rm = TRUE)
  ok_slip <- !is.na(recon_df$slippage_vs_limit_cents) & !is.na(recon_df$venue_filled_count) & recon_df$venue_filled_count > 0L
  w_slip <- if (any(ok_slip)) {
    sum(recon_df$slippage_vs_limit_cents[ok_slip] * recon_df$venue_filled_count[ok_slip]) /
      sum(recon_df$venue_filled_count[ok_slip])
  } else {
    NA_real_
  }

  summary_tbl <- tibble(
    mode                     = mode_str,
    n_orders                 = nrow(recon_df),
    total_requested          = as.integer(tot_req),
    total_filled             = as.integer(tot_fil),
    fill_rate                = if (tot_req > 0L) tot_fil / tot_req else NA_real_,
    mean_slippage_vs_limit_c = w_slip,
    n_anomalies              = as.integer(sum(recon_df$anomaly_flag, na.rm = TRUE))
  )

  list(
    status   = if (summary_tbl$n_anomalies > 0L) "ANOMALY_DETECTED" else "OK",
    n_orders = nrow(recon_df),
    orders   = recon_df,
    summary  = summary_tbl,
    out_path = out_path
  )
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  mode <- "demo"
  i <- 1L
  while (i <= length(args)) {
    if (args[i] == "--mode") {
      if (i >= length(args) || !nzchar(args[i + 1L])) {
        stop("--mode requires a value ('demo' or 'live').", call. = FALSE)
      }
      mode <- args[i + 1L]; i <- i + 2L
    } else {
      stop(sprintf("Unknown CLI argument: %s", args[i]), call. = FALSE)
    }
  }
  res <- reconcile_demo_fills(mode = mode)
  cat(sprintf("[reconcile_demo_fills] status=%s | mode=%s | orders=%d | filled=%d/%d (%.1f%%) | slip_vs_lim=%s c | anomalies=%d\n",
              res$status, res$summary$mode, res$summary$n_orders,
              res$summary$total_filled, res$summary$total_requested,
              ifelse(is.na(res$summary$fill_rate), 0.0, res$summary$fill_rate * 100.0),
              ifelse(is.na(res$summary$mean_slippage_vs_limit_c), "NA", sprintf("%+.2f", res$summary$mean_slippage_vs_limit_c)),
              res$summary$n_anomalies))
}
