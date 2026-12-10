#!/usr/bin/env Rscript
# ==============================================================================
# Lab 62: Causal In-Season Starter Form for the Moneyline
# ==============================================================================
# Companion code-along workbook for Study 62 (EXP-062 / ADR-061).
# Demonstrates:
#   1. Auditing the causal starter-form table and its leakage guard.
#   2. Reproducing the feature-family ablation from stored artifacts.
#   3. Refitting the 2025 fold from scratch with and without starter form.
#   4. Interpreting a paired bootstrap CI and the single-season MDE.
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(arrow)
  library(data.table)
  library(ggplot2)
})

lake <- mlbr::default_lake()
cat("=== Lab 62: Causal In-Season Starter Form ===\n")

con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

# ------------------------------------------------------------------------------
# 1. Audit the feature table and the leakage guard
# ------------------------------------------------------------------------------
form <- as.data.table(DBI::dbGetQuery(con, "
  SELECT f.*, s.game_date, s.home_sp, s.away_sp
  FROM v_game_spine_form f
  JOIN v_game_spine_history s USING (game_id)
  ORDER BY s.season, s.game_date
"))
cat(sprintf("\n--- Form table: %d games, %d seasons ---\n",
            nrow(form), uniqueN(form$season)))
print(form[, .(n = .N,
               form_ra5_mean = round(mean(home_sp_form_ra5), 3),
               form_ra5_sd = round(sd(home_sp_form_ra5), 3),
               rest_median = median(home_sp_rest_days),
               bp_bf_3d_mean = round(mean(home_bp_bf_3d), 2)), by = season])

# Causal invariant: a pitcher's first start in the lake has no prior form.
first_starts <- form[home_sp_starts_prior == 0 | away_sp_starts_prior == 0, .N]
cat(sprintf("\n--- Games with a starter who has no prior start: %d ---\n", first_starts))

# Show one pitcher's chronological form updates (current game excluded).
demo <- form[home_sp == "colec001" & season == 2024L][order(game_date)]
print(demo[, .(game_date, home_sp_form_ra5, home_sp_form_ra_season,
               home_sp_rest_days, home_sp_starts_prior)])

# ------------------------------------------------------------------------------
# 2. Reproduce the ablation from stored artifacts
# ------------------------------------------------------------------------------
ablation <- as.data.table(arrow::read_parquet(file.path(
  lake, "data/processed/starter_form_ablation.parquet")))
cat("\n--- Feature-family ablation vs frozen EXP-061 GLM (bps) ---\n")
print(ablation[, .(challenger, delta_bps = round(delta_bps, 2),
                   ci = sprintf("[%.2f, %.2f]", lo_bps, hi_bps),
                   significant)])

metrics <- as.data.table(arrow::read_parquet(file.path(
  lake, "data/processed/starter_form_backtest_metrics.parquet")))
pooled <- metrics[, .(n = sum(n),
                      logloss = weighted.mean(logloss, n),
                      brier = weighted.mean(brier, n),
                      auc = weighted.mean(auc, n),
                      accuracy = weighted.mean(accuracy, n)), by = model]
cat("\n--- Pooled 2016-2025 OOS (from parquet) ---\n")
print(pooled[order(logloss)])

# ------------------------------------------------------------------------------
# 3. Refit the 2025 fold with and without starter form
# ------------------------------------------------------------------------------
BASE_FEATURES <- c(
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
SP_FEATURES <- c("home_sp_form_ra5", "away_sp_form_ra5",
                 "home_sp_form_ra_season", "away_sp_form_ra_season",
                 "home_sp_rest_days", "away_sp_rest_days",
                 "home_sp_starts_prior", "away_sp_starts_prior")

dat <- as.data.table(DBI::dbGetQuery(con, "
  SELECT s.game_id, s.season, s.home_win,
         s.home_prior_wpct, s.away_prior_wpct, s.home_prior_pyth, s.away_prior_pyth,
         s.home_wpct_eb, s.away_wpct_eb, s.home_rd_eb, s.away_rd_eb,
         s.home_rs_eb, s.home_ra_eb, s.away_rs_eb, s.away_ra_eb,
         s.home_prior_rs, s.home_prior_ra, s.away_prior_rs, s.away_prior_ra,
         s.home_sp_fip, s.away_sp_fip, s.park_pf, s.temp_f, s.wind_speed, s.is_day,
         s.elo_diff, s.elo_p_home, s.wpct_diff, s.rd_diff, s.rs_diff, s.ra_diff,
         s.prior_wpct_diff, s.prior_pyth_diff, s.prior_off_diff, s.prior_def_diff,
         s.sp_fip_diff,
         f.home_sp_form_ra5, f.away_sp_form_ra5,
         f.home_sp_form_ra_season, f.away_sp_form_ra_season,
         f.home_sp_rest_days, f.away_sp_rest_days,
         f.home_sp_starts_prior, f.away_sp_starts_prior
  FROM v_game_spine_history s
  JOIN v_game_spine_form f USING (game_id)
"))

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
p_base <- score(BASE_FEATURES, "base")
p_sp   <- score(c(BASE_FEATURES, SP_FEATURES), "+ form")

# Paired bootstrap on the 2025 fold: how wide is a single season?
d_bps <- 1e4 * (-(p_sp$y * log(p_sp$p) + (1 - p_sp$y) * log(1 - p_sp$p)) -
                -(p_base$y * log(p_base$p) + (1 - p_base$y) * log(1 - p_base$p)))
set.seed(62)
boot <- replicate(2000L, mean(sample(d_bps, replace = TRUE)))
cat(sprintf("\n  2025 delta (form - base): %+.2f bps  95%% CI [%+.2f, %+.2f]\n",
            mean(d_bps), quantile(boot, 0.025), quantile(boot, 0.975)))
cat("  Single-season MDE is ~92 bps, so this fold cannot resolve a <10 bps effect.\n")

# ------------------------------------------------------------------------------
# 4. Save the Lab 62 Dark Cyber asset trio (.png/.rds/.parquet)
# ------------------------------------------------------------------------------
ladder <- as.data.table(arrow::read_parquet(file.path(
  lake, "data/processed/starter_form_season_ladder.parquet")))

make_lab62_plot <- function(df) {
  ggplot(df, aes(x = season)) +
    geom_line(aes(y = logloss_base, colour = "EXP-061 baseline"), linewidth = 1, linetype = "dashed") +
    geom_line(aes(y = logloss_sp, colour = "+ starter form"), linewidth = 1.1) +
    geom_point(aes(y = logloss_sp, colour = "+ starter form"), size = 2) +
    geom_hline(yintercept = log(2), colour = "#64748b", linetype = "dotted") +
    scale_colour_manual(values = c("+ starter form" = "#10b981",
                                   "EXP-061 baseline" = "#f59e0b"), name = NULL) +
    labs(title = "Lab 62: Starter Form vs Baseline Log-Loss by Season",
         subtitle = "Lower is better; dotted line = coin flip (0.6931)",
         x = "Test season", y = "Log-Loss") +
    mlbr::theme_cyber() +
    theme(legend.position = "top")
}
environment(make_lab62_plot) <- globalenv()
gg_lab62 <- make_lab62_plot(ladder)

out_png <- file.path(lake, "models/lab62_starter_form_season_ladder.png")
ggplot2::ggsave(out_png, gg_lab62, width = 9, height = 5.2, dpi = 300, bg = "#090d16")
saveRDS(gg_lab62, file.path(lake, "models/lab62_starter_form_season_ladder.rds"))
arrow::write_parquet(ladder, file.path(lake, "models/lab62_starter_form_season_ladder.parquet"),
                     compression = "zstd")
cat("\nSaved Lab 62 assets (.png/.rds/.parquet) to:", out_png, "\n")
