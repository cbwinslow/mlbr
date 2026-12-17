#!/usr/bin/env Rscript
# workbooks/lab83_live_kxmlbks_cvap_execution.R
# Companion Lab for Study 83 (EXP-086): Live KXMLBKS CVAP & Start-Clustered Shafer Martingales
# Inspects ADR-021-safe Gold Parquets and benchmarks mlbr v0.4.7 weighted-PAVA speed.

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
})

lake <- mlbr::default_lake()
proc <- file.path(lake, "data", "processed")

cat("=== 1. EXP-086 Locked 2026 H2 Policy Table (Fee+1c Taker & Start-Clustered Shafer E) ===\n")
pol <- arrow::read_parquet(file.path(proc, "exp086_kxmlbks_cvap_policies.parquet"))
print(pol |> select(policy, n_starts, taker_net_roi_pct, taker_ci_lo_pct, taker_ci_hi_pct,
                    paper_roi_pct, paper_max_dd_pct, shafer_e_clus_taker, shafer_e_1bet_taker))

cat("\n=== 2. Locked 2026 H2 CVAP Calibration Deciles (50,654 Live Quotes) ===\n")
cal <- arrow::read_parquet(file.path(proc, "exp086_kxmlbks_cvap_calibration.parquet"))
print(cal)

cat("\n=== 3. Benchmark: mlbr v0.4.7 Exact Weighted-PAVA CVAP Speed on n_cal = 50,000 ===\n")
set.seed(86)
s_cal <- runif(50000, 0.05, 0.95)
y_cal <- rbinom(50000, 1L, s_cal)
s_new <- runif(10000, 0.05, 0.95)
t0 <- proc.time()[["elapsed"]]
cv <- mlbr::mlbr_cvap_fit(s_cal, y_cal, k_folds = 5L, engine_version = "demo-v47")
pr <- mlbr::mlbr_cvap_predict(cv, s_new, round_digits = 3L, expected_engine_version = "demo-v47")
dt <- proc.time()[["elapsed"]] - t0
cat(sprintf("5-fold CVAP fit+predict on 50k cal / 10k test (round_digits=3): %.2f sec | mean width = %.4f\n",
            dt, mean(pr$width)))
