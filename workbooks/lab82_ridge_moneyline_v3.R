#!/usr/bin/env Rscript
# workbooks/lab82_ridge_moneyline_v3.R
# Companion Lab for Study 82 (EXP-085): Ridge-Regularized Orthogonal Moneyline Spine v3
# Inspects Gold ZSTD Parquets and demonstrates selective L2 penalty.factor behavior in glmnet.

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(glmnet)
})

lake <- mlbr::default_lake()
proc <- file.path(lake, "data", "processed")

cat("=== 1. EXP-085 Full-Population Ablation (2016-2025, 22,763 Games) ===\n")
abl <- arrow::read_parquet(file.path(proc, "exp085_ridge_ml_v3_ablation.parquet"))
print(abl)

cat("\n=== 2. Expanding-Window Selective Ridge Betas & Interior Lambdas ===\n")
coefs <- arrow::read_parquet(file.path(proc, "exp085_ridge_ml_v3_coefs.parquet"))
print(coefs)

cat("\n=== 3. Locked 2026 Sim-v4 Contextual Overlay Diagnostic (2,429 Games) ===\n")
ov26 <- arrow::read_parquet(file.path(proc, "exp085_ridge_ml_v3_2026_overlay.parquet"))
print(ov26)

cat("\n=== 4. Interactive Demo: Why Explicit Lambda Grids Matter for Selective penalty.factor ===\n")
set.seed(85)
n <- 2000L
X_base <- matrix(rnorm(n * 6L), ncol = 6L)
X_ctx  <- matrix(rnorm(n * 3L), ncol = 3L)
X <- cbind(X_base, X_ctx)
eta <- 0.25 * X_base[, 1] - 0.20 * X_base[, 2] + 0.04 * X_ctx[, 1] + 0.02 * X_ctx[, 3]
y <- rbinom(n, 1L, plogis(eta))

pf <- c(rep(0.0, 6L), rep(1.0, 3L))
cv_default <- cv.glmnet(X, y, family = "binomial", alpha = 0, penalty.factor = pf)
cv_wide    <- cv.glmnet(X, y, family = "binomial", alpha = 0, penalty.factor = pf,
                        lambda = 10^seq(1.0, -4.0, length.out = 60L))

cat(sprintf("Default grid lambda.min = %.4f | ctx beta1 = %.5f\n",
            cv_default$lambda.min, as.numeric(coef(cv_default, s = "lambda.min"))[8L]))
cat(sprintf("Wide grid    lambda.min = %.4f | ctx beta1 = %.5f (true = 0.04000)\n",
            cv_wide$lambda.min, as.numeric(coef(cv_wide, s = "lambda.min"))[8L]))
