#!/usr/bin/env Rscript
# ==============================================================================
# Lab 61: Multi-Season Historical Moneyline Spine & Rolling-Origin Backtest
# ==============================================================================
# Companion code-along workbook for Study 61 (EXP-061 / ADR-060).
# Demonstrates:
#   1. Auditing the 42,197-game Silver spine and its causal invariants.
#   2. Reproducing pooled 2016-2025 out-of-sample metrics from stored artifacts.
#   3. Refitting the 2025 fold from scratch and checking calibration.
#   4. Comparing the historical GLM to the incumbent M3 Log5 and the market.
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(arrow)
  library(data.table)
  library(ggplot2)
})

lake <- mlbr::default_lake()
cat("=== Lab 61: Historical Moneyline Spine & Rolling-Origin Backtest ===\n")

# ------------------------------------------------------------------------------
# 1. Audit the Silver spine through the zero-copy view
# ------------------------------------------------------------------------------
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

spine <- as.data.table(DBI::dbGetQuery(con, "
  SELECT season, game_date, home_retro, away_retro, home_runs, away_runs,
         home_win, elo_diff, home_wpct_eb, away_wpct_eb, home_sp_fip, away_sp_fip
  FROM v_game_spine_history
  ORDER BY season, game_date
"))
cat(sprintf("\n--- Spine: %d games, %d seasons (%d-%d), home win %.4f ---\n",
            nrow(spine), uniqueN(spine$season), min(spine$season), max(spine$season),
            mean(spine$home_win)))
print(spine[, .(n = .N, home_win = round(mean(home_win), 4),
                mean_elo_diff = round(mean(elo_diff), 2),
                sp_fip_gap = round(mean(away_sp_fip - home_sp_fip), 3)), by = season])

# Causal invariant: the first game of each season has no in-season history.
first_game <- spine[order(season, game_date)][, .SD[1], by = season]
cat("\n--- First game of season: prior in-season record must be empty ---\n")
print(first_game[, .(season, game_date, home_retro, away_retro,
                     home_wpct_eb, away_wpct_eb)])

# ------------------------------------------------------------------------------
# 2. Read the stored rolling-origin artifacts (no refitting)
# ------------------------------------------------------------------------------
metrics <- as.data.table(arrow::read_parquet(file.path(
  lake, "data/processed/historical_moneyline_backtest_metrics.parquet")))
pooled <- metrics[, .(n = sum(n),
                      logloss = weighted.mean(logloss, n),
                      brier = weighted.mean(brier, n),
                      auc = weighted.mean(auc, n),
                      accuracy = weighted.mean(accuracy, n)), by = model]
cat("\n--- Pooled 2016-2025 OOS (from parquet) ---\n")
print(pooled[order(logloss)])

# ------------------------------------------------------------------------------
# 3. Refit the 2025 fold from scratch and score it
# ------------------------------------------------------------------------------
FEATURES <- c(
  "home_prior_wpct", "away_prior_wpct", "home_prior_pyth", "away_prior_pyth",
  "home_wpct_eb", "away_wpct_eb", "home_rd_eb", "away_rd_eb",
  "home_rs_eb", "home_ra_eb", "away_rs_eb", "away_ra_eb",
  "home_prior_rs", "home_prior_ra", "away_prior_rs", "away_prior_ra",
  "home_sp_fip", "away_sp_fip", "park_pf", "temp_f", "wind_speed", "is_day",
  "elo_diff", "elo_p_home",
  "wpct_diff", "rd_diff", "rs_diff", "ra_diff",
  "prior_wpct_diff", "prior_pyth_diff", "prior_off_diff", "prior_def_diff",
  "sp_fip_diff"
)
full <- as.data.table(DBI::dbGetQuery(con, "SELECT * FROM v_game_spine_history"))
train <- full[season < 2025L]
test  <- full[season == 2025L]

fit <- glm(as.formula(paste("home_win ~", paste(FEATURES, collapse = " + "))),
           data = train[, c("home_win", FEATURES), with = FALSE],
           family = binomial())
p <- as.numeric(predict(fit, newdata = test[, ..FEATURES], type = "response"))
y <- as.integer(test$home_win)

ll <- function(y, p) { p <- pmin(pmax(p, 1e-7), 1 - 1e-7); -mean(y * log(p) + (1 - y) * log(1 - p)) }
auc <- function(y, p) {
  r <- rank(p); n1 <- sum(y); n0 <- length(y) - n1
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
cal <- coef(glm(y ~ qlogis(p), family = binomial()))
cat(sprintf("\n--- 2025 fold refit: n=%d | LL %.5f | AUC %.4f | acc %.4f | cal slope %.4f ---\n",
            nrow(test), ll(y, p), auc(y, p), mean((p > 0.5) == (y == 1L)), cal[2]))

# ------------------------------------------------------------------------------
# 4. Compare to incumbent M3 and the market target
# ------------------------------------------------------------------------------
cat("\n--- Reference points (2025) ---\n")
cat("  Incumbent M3 Log5 : LL 0.67860 | AUC 0.5787 | acc 0.5642\n")
cat(sprintf("  Historical GLM    : LL %.5f | AUC %.4f | acc %.4f\n",
            ll(y, p), auc(y, p), mean((p > 0.5) == (y == 1L))))
cat("  Market midpoint   : LL 0.67252 | AUC 0.6125 | acc 0.5879 (961 matched 2026 games)\n")

# ------------------------------------------------------------------------------
# 5. Save the Lab 61 Dark Cyber asset trio (.png/.rds/.parquet)
# ------------------------------------------------------------------------------
ladder <- as.data.table(arrow::read_parquet(file.path(
  lake, "data/processed/historical_moneyline_season_ladder.parquet")))

make_lab61_plot <- function(df) {
  ggplot(df, aes(x = season)) +
    geom_line(aes(y = logloss_base, colour = "Constant baseline"), linewidth = 1, linetype = "dashed") +
    geom_line(aes(y = logloss_glm, colour = "Causal GLM"), linewidth = 1.1) +
    geom_point(aes(y = logloss_glm, colour = "Causal GLM"), size = 2) +
    geom_hline(yintercept = log(2), colour = "#64748b", linetype = "dotted") +
    scale_colour_manual(values = c("Causal GLM" = "#38bdf8",
                                   "Constant baseline" = "#f59e0b"), name = NULL) +
    labs(title = "Lab 61: Rolling-Origin Moneyline Log-Loss by Season",
         subtitle = "Lower is better; dotted line = coin flip (0.6931)",
         x = "Test season", y = "Log-Loss") +
    mlbr::theme_cyber() +
    theme(legend.position = "top")
}
environment(make_lab61_plot) <- globalenv()
gg_lab61 <- make_lab61_plot(ladder)

out_png <- file.path(lake, "models/lab61_moneyline_season_ladder.png")
ggplot2::ggsave(out_png, gg_lab61, width = 9, height = 5.2, dpi = 300, bg = "#090d16")
saveRDS(gg_lab61, file.path(lake, "models/lab61_moneyline_season_ladder.rds"))
arrow::write_parquet(ladder, file.path(lake, "models/lab61_moneyline_season_ladder.parquet"),
                     compression = "zstd")
cat("\nSaved Lab 61 assets (.png/.rds/.parquet) to:", out_png, "\n")
