library(testthat)
library(tibble)
library(arrow)
library(jsonlite)

source(file.path(if (file.exists("R/reconcile_demo_fills.R")) "." else "..", "R/reconcile_demo_fills.R"))

test_that("resolve_recon_out_path enforces ADR-021 confinement including symlinked data/paper_trading and broken symlinks", {
  lake <- tempfile("mlbr_recon_lake_")
  dir.create(file.path(lake, "data/paper_trading"), recursive = TRUE)
  dir.create(file.path(lake, "site"), recursive = TRUE)

  expect_error(resolve_recon_out_path("site/recon.parquet", lake), "ADR-021 VIOLATION")
  expect_error(resolve_recon_out_path("../escape.parquet", lake), "ADR-021 VIOLATION")

  sym_broken <- file.path(lake, "data/paper_trading/broken_link")
  file.symlink(file.path(lake, "site/not_yet"), sym_broken)
  expect_error(resolve_recon_out_path("data/paper_trading/broken_link/out.parquet", lake), "ADR-021 VIOLATION")
  expect_error(resolve_recon_out_path("data/paper_trading/broken_link/", lake), "ADR-021 VIOLATION")

  # Symlinked data/paper_trading itself pointing outside lake must be rejected
  lake2 <- tempfile("mlbr_recon_sym_")
  dir.create(file.path(lake2, "data"), recursive = TRUE)
  outside <- tempfile("mlbr_outside_")
  dir.create(outside, recursive = TRUE)
  file.symlink(outside, file.path(lake2, "data/paper_trading"))
  expect_error(resolve_recon_out_path("data/paper_trading/out.parquet", lake2), "ADR-021 VIOLATION")

  ok <- resolve_recon_out_path("data/paper_trading/sub/demo_fill_reconciliation.parquet", lake)
  expect_true(endsWith(ok, "data/paper_trading/sub/demo_fill_reconciliation.parquet"))
})

test_that("reconcile_demo_fills parses JSONL, supports nested outputs, data.frame fills, and flags all anomalies", {
  lake <- tempfile("mlbr_recon_run_")
  pdir <- file.path(lake, "data/paper_trading")
  dir.create(pdir, recursive = TRUE)

  lines <- c(
    '{"ts_utc":"2027-02-20T18:00:00Z","event_type":"order_dry_run","payload":{"mode":"dry-run","order_id":"dryrun-1"}}',
    'not-valid-json{{{',
    '{"ts_utc":"2027-02-20T18:15:00Z","event_type":"order_submit_result","payload":{"mode":"demo","client_order_id":"cid-1","order_id":"ord-1","ticker":"KXMLBKS-A","side":"NO","requested_count":10,"filled_count":10,"limit_price_cents":46,"status":"filled"}}',
    '{"ts_utc":"2027-02-20T18:20:00Z","event_type":"order_submit_result","payload":{"mode":"demo","client_order_id":"cid-2","order_id":"ord-2","ticker":"KXMLBKS-B","side":"NO","requested_count":10,"filled_count":5,"limit_price_cents":50,"status":"partial_fill"}}'
  )
  writeLines(lines, file.path(pdir, "execution_audit_2027-02-20.jsonl"))

  # Invalid batch_size must fail fast
  expect_error(reconcile_demo_fills(lake_root = lake, batch_size = NA), "batch_size")
  expect_error(reconcile_demo_fills(lake_root = lake, batch_size = 0), "batch_size")

  # Mock venue fills with data.frame fills (matching jsonlite::fromJSON simplifyVector=TRUE) & batch_size=1
  n_batches <- 0L
  mock_recon <- function(oids) {
    n_batches <<- n_batches + 1L
    out <- list()
    if ("ord-1" %in% oids) {
      out[["ord-1"]] <- list(filled_count = 10L, total_cost_cents = 440, fills = data.frame(trade_id = c("t1", "t2")))
    }
    if ("ord-2" %in% oids) {
      out[["ord-2"]] <- list(filled_count = 5L, total_cost_cents = 250, fills = data.frame(trade_id = "t3"))
    }
    list(reconciliation = out)
  }

  # Nested out_rel must still discover JSONL in data/paper_trading/ and create subdirectory
  res <- reconcile_demo_fills(
    lake_root = lake, mode = "demo",
    out_rel = "data/paper_trading/eod/demo_fill_reconciliation.parquet",
    batch_size = 1L, reconcile_fn = mock_recon
  )
  expect_equal(n_batches, 2L)
  expect_equal(res$status, "OK")
  expect_equal(res$n_orders, 2L)
  expect_equal(res$orders$venue_n_fill_events, c(2L, 1L))
  expect_equal(res$summary$fill_rate, 0.75, tolerance = 1e-9)
  expect_equal(res$summary$mean_slippage_vs_limit_c, -20 / 15, tolerance = 1e-9)
  expect_equal(res$summary$n_anomalies, 0L)
  expect_true(file.exists(res$out_path))

  # Anomaly tests: unmatched ord-1, worse-than-limit + fill mismatch on ord-2
  mock_anom <- function(oids) {
    list(reconciliation = list(
      `ord-2` = list(filled_count = 6L, total_cost_cents = 312, fills = list()) # 52c > 50c AND 6 != reported 5
    ))
  }
  res_a <- reconcile_demo_fills(lake_root = lake, mode = "demo", reconcile_fn = mock_anom)
  expect_equal(res_a$status, "ANOMALY_DETECTED")
  expect_equal(res_a$summary$n_anomalies, 2L)
  expect_true(res_a$orders$anomaly_unmatched[1])
  expect_true(res_a$orders$anomaly_fill_mismatch[2])
  expect_true(res_a$orders$anomaly_worse_than_lim[2])
})
