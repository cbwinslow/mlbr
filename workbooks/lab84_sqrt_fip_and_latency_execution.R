#!/usr/bin/env Rscript
# workbooks/lab84_sqrt_fip_and_latency_execution.R
# Companion Lab for Study 84 (EXP-088): Variance-Stabilized Tier-2 Projections & Live KXMLBKS Latency Frontier
# Inspects Gold ZSTD Parquets and demonstrates unbiased mlbr_vst_fit/predict() (mlbr v0.4.9).

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
})

lake <- mlbr::default_lake()
proc <- file.path(lake, "data", "processed")

cat("=== 1. EXP-088 Tier-2 VST Benchmark (2017-2025 OOS + Locked 2026 Statcast-FIP) ===\n")
t2 <- arrow::read_parquet(file.path(proc, "exp088_vst_tier2_benchmark.parquet"))
print(t2 |> select(target, method, n_oos, rmse_raw, rmse_cand, mean_bias, delta_rmse_bps, ci_lo_bps, ci_hi_bps, p_improve))

cat("\n=== 2. Locked 2026 H2 KXMLBKS Frozen-Cohort 5x5 Latency x Slippage Frontier ===\n")
fr <- arrow::read_parquet(file.path(proc, "exp088_kxmlbks_latency_slippage_frontier.parquet"))
print(fr |> filter(slip_c %in% c(0L, 1L, 2L, 3L, 5L)), n = 25)

cat("\n=== 3. Hands-On Demo: mlbr_vst_fit/predict() Unbiased Sqrt vs Naive Back-Transform ===\n")
set.seed(88)
df <- data.frame(x = rnorm(1500))
df$y <- (2.0 + 0.25 * df$x + rnorm(1500, 0, 0.35))^2
fit_sq <- mlbr::mlbr_vst_fit(y ~ x, data = df[1:1000, ], method = "sqrt")
p_unb  <- mlbr::mlbr_vst_predict(fit_sq, df[1001:1500, ])
p_naive <- pmax(as.numeric(predict(fit_sq$fit, df[1001:1500, ])), 0)^2
cat(sprintf("True OOS mean = %.4f | Unbiased mlbr_vst = %.4f (bias %+.4f) | Naive sq = %.4f (Jensen bias %+.4f)\n",
            mean(df$y[1001:1500]), mean(p_unb), mean(p_unb - df$y[1001:1500]),
            mean(p_naive), mean(p_naive - df$y[1001:1500])))
