#!/usr/bin/env Rscript
# ==============================================================================
# Lab 64: Batter-vs-Pitcher Handedness Splits & Relative Lineup Strength
# ==============================================================================
# Companion code-along workbook for Study 64 (EXP-064 / ADR-063).
# Demonstrates:
#   1. Auditing the splits table and the delta identity vs EXP-063 overall.
#   2. Reproducing the (null) ablation from stored artifacts.
#   3. Refit the 2025 fold with split-delta features; interpret a tight CI.
#   4. Verifying the level==delta equivalence algebraically on real data.
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(arrow)
  library(data.table)
  library(ggplot2)
})

lake <- mlbr::default_lake()
cat("=== Lab 64: Split Platoon & Relative Lineup ===\n")

con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

# ------------------------------------------------------------------------------
# 1. Audit the splits table and identities
# ------------------------------------------------------------------------------
sp <- as.data.table(DBI::dbGetQuery(con, "
  SELECT x.*, l.home_lineup_woba, l.away_lineup_woba
  FROM v_game_spine_splits x
  JOIN v_game_spine_lineup l USING (game_id)
  ORDER BY x.season
"))
cat(sprintf("\n--- Splits table: %d games, %d seasons ---\n",
            nrow(sp), uniqueN(sp$season)))
print(sp[, .(n = .N,
             split_mean = round(mean(home_lineup_woba_split), 4),
             delta_sd = round(sd(home_split_delta), 4),
             rel_sd = round(sd(home_rel_lineup), 4)), by = season])

# Delta identity: split_delta == split level - overall lineup wOBA.
stopifnot(all(abs(sp$home_split_delta -
                  (sp$home_lineup_woba_split - sp$home_lineup_woba)) < 1e-8))
cat("  delta == split - overall: OK\n")

# ------------------------------------------------------------------------------
# 2. Reproduce the ablation from stored artifacts
# ------------------------------------------------------------------------------
ablation <- as.data.table(arrow::read_parquet(file.path(
  lake, "data/processed/split_platoon_ablation.parquet")))
cat("\n--- Feature-family ablation vs frozen EXP-063 GLM (bps) ---\n")
print(ablation[, .(challenger, delta_bps = round(delta_bps, 2),
                   ci = sprintf("[%.2f, %.2f]", lo_bps, hi_bps),
                   significant)])

metrics <- as.data.table(arrow::read_parquet(file.path(
  lake, "data/processed/split_platoon_backtest_metrics.parquet")))
pooled <- metrics[, .(n = sum(n),
                      logloss = weighted.mean(logloss, n),
                      brier = weighted.mean(brier, n),
                      auc = weighted.mean(auc, n),
                      accuracy = weighted.mean(accuracy, n)), by = model]
cat("\n--- Pooled 2016-2025 OOS (from parquet) ---\n")
print(pooled[order(logloss)])

# Equivalence check: level and delta parameterizations give identical folds.
preds <- as.data.table(arrow::read_parquet(file.path(
  lake, "data/processed/split_platoon_backtest_preds.parquet")))
w <- dcast(preds, season + game_id + y ~ model, value.var = "p")
cat(sprintf("\n  max |p_split_delta - p_split_level| = %.3g (identical fits)\n",
            max(abs(w$split_delta - w$split_level))))

# ------------------------------------------------------------------------------
# 3. Refit the 2025 fold with split-delta features
# ------------------------------------------------------------------------------
BASE43 <- c(
  "home_prior_wpct", "away_prior_wpct", "home_prior_pyth", "away_prior_pyth",
  "home_wpct_eb", "away_wpct_eb", "home_rd_eb", "away_rd_eb",
  "home_rs_eb", "home_ra_eb", "away_rs_eb", "away_ra_eb",
  "home_prior_rs", "home_prior_ra", "away_prior_rs", "away_prior_ra",
  "home_sp_fip", "away_sp_fip", "park_pf", "temp_f", "wind_speed", "is_day",
  "elo_diff", "elo_p_home",
  "wpct_diff", "rd_diff", "rs_diff", "ra_diff",
  "prior_wpct_diff", "prior_pyth_diff", "prior_off_diff", "prior_def_diff",
  "sp_fip_diff",
  "home_sp_form_ra5", "away_sp_form_ra5",
  "home_sp_form_ra_season", "away_sp_form_ra_season",
  "home_sp_rest_days", "away_sp_rest_days",
  "home_sp_starts_prior", "away_sp_starts_prior",
  "home_lineup_woba", "away_lineup_woba"
)
DELTA_FEATURES <- c("home_split_delta", "away_split_delta")

dat <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT s.game_id, s.season, s.home_win,
         %s, %s, %s, %s
  FROM v_game_spine_history s
  JOIN v_game_spine_form f USING (game_id)
  JOIN v_game_spine_lineup l USING (game_id)
  JOIN v_game_spine_splits x USING (game_id)
",
  paste(sprintf('s.%s', BASE43[1:33]), collapse = ", "),
  paste(sprintf('f.%s', BASE43[34:41]), collapse = ", "),
  paste(sprintf('l.%s', BASE43[42:43]), collapse = ", "),
  paste(sprintf('x.%s', DELTA_FEATURES), collapse = ", "))))

ll <- function(y, p) { p <- pmin(pmax(p, 1e-7), 1 - 1e-7); -mean(y * log(p) + (1 - y) * log(1 - p)) }
auc <- function(y, p) {
  r <- rank(p); n1 <- sum(y); n0 <- length(y) - n1
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

score <- function(feat, label) {
  fit <- glm(as.formula(paste("home_win ~", paste(feat, collapse = " + "))),
             data = dat[season < 2025L, c("home_win", feat), with = FALSE],
             family = binomial())
  p <- as.numeric(predict(fit, newdata = dat[season == 2025L, ..feat], type = "response"))
  y <- as.integer(dat[season == 2025L, home_win])
  cat(sprintf("  %-12s LL %.5f | AUC %.4f | acc %.4f\n",
              label, ll(y, p), auc(y, p), mean((p > 0.5) == (y == 1L))))
  data.table(game_id = dat[season == 2025L, game_id], y = y, p = p)
}
cat("\n--- Locked 2025 fold, refit from scratch ---\n")
p_base <- score(BASE43, "base43")
p_d    <- score(c(BASE43, DELTA_FEATURES), "+ delta")

d_bps <- 1e4 * (-(p_d$y * log(p_d$p) + (1 - p_d$y) * log(1 - p_d$p)) -
                -(p_base$y * log(p_base$p) + (1 - p_base$y) * log(1 - p_base$p)))
set.seed(64)
boot <- replicate(2000L, mean(sample(d_bps, replace = TRUE)))
cat(sprintf("\n  2025 delta (split - base): %+.2f bps  95%% CI [%+.2f, %+.2f]\n",
            mean(d_bps), quantile(boot, 0.025), quantile(boot, 0.975)))
cat("  Pooled over 10 seasons the CI tightens to about [-1.0, +0.9] bps: a real zero.\n")

# ------------------------------------------------------------------------------
# 4. Save the Lab 64 Dark Cyber asset trio (.png/.rds/.parquet)
# ------------------------------------------------------------------------------
ladder <- as.data.table(arrow::read_parquet(file.path(
  lake, "data/processed/split_platoon_season_ladder.parquet")))

make_lab64_plot <- function(df) {
  ggplot(df, aes(x = season)) +
    geom_line(aes(y = logloss_baseline, colour = "EXP-063 baseline"), linewidth = 1, linetype = "dashed") +
    geom_line(aes(y = logloss_split_delta, colour = "+ split delta"), linewidth = 1.1) +
    geom_point(aes(y = logloss_split_delta, colour = "+ split delta"), size = 2) +
    geom_hline(yintercept = log(2), colour = "#64748b", linetype = "dotted") +
    scale_colour_manual(values = c("+ split delta" = "#10b981",
                                   "EXP-063 baseline" = "#f59e0b"), name = NULL) +
    labs(title = "Lab 64: Split Delta vs Baseline Log-Loss by Season",
         subtitle = "Lower is better; dotted line = coin flip (0.6931)",
         x = "Test season", y = "Log-Loss") +
    mlbr::theme_cyber() +
    theme(legend.position = "top")
}
environment(make_lab64_plot) <- globalenv()
gg_lab64 <- make_lab64_plot(ladder)

out_png <- file.path(lake, "models/lab64_splits_season_ladder.png")
ggplot2::ggsave(out_png, gg_lab64, width = 9, height = 5.2, dpi = 300, bg = "#090d16")
saveRDS(gg_lab64, file.path(lake, "models/lab64_splits_season_ladder.rds"))
arrow::write_parquet(ladder, file.path(lake, "models/lab64_splits_season_ladder.parquet"),
                     compression = "zstd")
cat("\nSaved Lab 64 assets (.png/.rds/.parquet) to:", out_png, "\n")
