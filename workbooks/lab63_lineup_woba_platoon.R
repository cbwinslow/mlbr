#!/usr/bin/env Rscript
# ==============================================================================
# Lab 63: Confirmed-Lineup wOBA & Platoon Advantage
# ==============================================================================
# Companion code-along workbook for Study 63 (EXP-063 / ADR-062).
# Demonstrates:
#   1. Auditing the pre-game lineup table and the prior-season leakage guard.
#   2. Reproducing the feature-family ablation from stored artifacts.
#   3. Refitting the 2025 fold from scratch with and without lineup wOBA.
#   4. Interpreting a paired bootstrap CI next to a single-season MDE.
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(arrow)
  library(data.table)
  library(ggplot2)
})

lake <- mlbr::default_lake()
cat("=== Lab 63: Confirmed-Lineup wOBA & Platoon ===\n")

con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

# ------------------------------------------------------------------------------
# 1. Audit the feature table and the leakage guard
# ------------------------------------------------------------------------------
lu <- as.data.table(DBI::dbGetQuery(con, "
  SELECT l.*, s.game_date, s.home_sp, s.away_sp
  FROM v_game_spine_lineup l
  JOIN v_game_spine_history s USING (game_id)
  ORDER BY s.season, s.game_date
"))
cat(sprintf("\n--- Lineup table: %d games, %d seasons ---\n",
            nrow(lu), uniqueN(lu$season)))
print(lu[, .(n = .N,
             woba_mean = round(mean(home_lineup_woba), 4),
             woba_sd = round(sd(home_lineup_woba), 4),
             platoon_mean = round(mean(home_platoon_share), 3),
             platoon_sd = round(sd(home_platoon_share), 3)), by = season])

# Leakage guard: lineup wOBA is the prior-season value, so it is identical for
# every game in a season for a given hitter. Show one 2024 lineup slot.
demo <- as.data.table(DBI::dbGetQuery(con, "
  SELECT DISTINCT CAST(SUBSTR(g.GAME_ID,4,4) AS INT) AS season,
         g.HOME_LINEUP1_BAT_ID AS bat
  FROM v_retrosheet_games g
  WHERE g.HOME_LINEUP1_BAT_ID <> '' AND g.GAME_ID LIKE 'BOS2024%'
  LIMIT 3
"))
print(demo)

# Diff columns must equal the level differences exactly.
stopifnot(all(abs(lu$lineup_woba_diff - (lu$home_lineup_woba - lu$away_lineup_woba)) < 1e-8))
cat("\n  diff == home - away: OK\n")

# ------------------------------------------------------------------------------
# 2. Reproduce the ablation from stored artifacts
# ------------------------------------------------------------------------------
ablation <- as.data.table(arrow::read_parquet(file.path(
  lake, "data/processed/lineup_woba_ablation.parquet")))
cat("\n--- Feature-family ablation vs frozen EXP-062 GLM (bps) ---\n")
print(ablation[, .(challenger, delta_bps = round(delta_bps, 2),
                   ci = sprintf("[%.2f, %.2f]", lo_bps, hi_bps),
                   significant)])

metrics <- as.data.table(arrow::read_parquet(file.path(
  lake, "data/processed/lineup_woba_backtest_metrics.parquet")))
pooled <- metrics[, .(n = sum(n),
                      logloss = weighted.mean(logloss, n),
                      brier = weighted.mean(brier, n),
                      auc = weighted.mean(auc, n),
                      accuracy = weighted.mean(accuracy, n)), by = model]
cat("\n--- Pooled 2016-2025 OOS (from parquet) ---\n")
print(pooled[order(logloss)])

# ------------------------------------------------------------------------------
# 3. Refit the 2025 fold with and without lineup wOBA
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
LU_FEATURES <- c("home_lineup_woba", "away_lineup_woba")

dat <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT s.game_id, s.season, s.home_win,
         %s, %s, %s
  FROM v_game_spine_history s
  JOIN v_game_spine_form f USING (game_id)
  JOIN v_game_spine_lineup l USING (game_id)
", paste(sprintf('s.%s', BASE_FEATURES), collapse = ", "),
   paste(sprintf('f.%s', SP_FEATURES), collapse = ", "),
   paste(sprintf('l.%s', LU_FEATURES), collapse = ", "))))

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
base41 <- c(BASE_FEATURES, SP_FEATURES)
p_base <- score(base41, "base41")
p_lu   <- score(c(base41, LU_FEATURES), "+ lineup")

# Paired bootstrap on the 2025 fold: how wide is a single season?
d_bps <- 1e4 * (-(p_lu$y * log(p_lu$p) + (1 - p_lu$y) * log(1 - p_lu$p)) -
                -(p_base$y * log(p_base$p) + (1 - p_base$y) * log(1 - p_base$p)))
set.seed(63)
boot <- replicate(2000L, mean(sample(d_bps, replace = TRUE)))
cat(sprintf("\n  2025 delta (lineup - base): %+.2f bps  95%% CI [%+.2f, %+.2f]\n",
            mean(d_bps), quantile(boot, 0.025), quantile(boot, 0.975)))
cat("  Single-season MDE is ~92 bps, so this fold cannot resolve a <10 bps effect.\n")

# ------------------------------------------------------------------------------
# 4. Save the Lab 63 Dark Cyber asset trio (.png/.rds/.parquet)
# ------------------------------------------------------------------------------
ladder <- as.data.table(arrow::read_parquet(file.path(
  lake, "data/processed/lineup_woba_season_ladder.parquet")))

make_lab63_plot <- function(df) {
  ggplot(df, aes(x = season)) +
    geom_line(aes(y = logloss_baseline, colour = "EXP-062 baseline"), linewidth = 1, linetype = "dashed") +
    geom_line(aes(y = logloss_lineup, colour = "+ lineup wOBA"), linewidth = 1.1) +
    geom_point(aes(y = logloss_lineup, colour = "+ lineup wOBA"), size = 2) +
    geom_hline(yintercept = log(2), colour = "#64748b", linetype = "dotted") +
    scale_colour_manual(values = c("+ lineup wOBA" = "#38bdf8",
                                   "EXP-062 baseline" = "#f59e0b"), name = NULL) +
    labs(title = "Lab 63: Lineup wOBA vs Baseline Log-Loss by Season",
         subtitle = "Lower is better; dotted line = coin flip (0.6931)",
         x = "Test season", y = "Log-Loss") +
    mlbr::theme_cyber() +
    theme(legend.position = "top")
}
environment(make_lab63_plot) <- globalenv()
gg_lab63 <- make_lab63_plot(ladder)

out_png <- file.path(lake, "models/lab63_lineup_season_ladder.png")
ggplot2::ggsave(out_png, gg_lab63, width = 9, height = 5.2, dpi = 300, bg = "#090d16")
saveRDS(gg_lab63, file.path(lake, "models/lab63_lineup_season_ladder.rds"))
arrow::write_parquet(ladder, file.path(lake, "models/lab63_lineup_season_ladder.parquet"),
                     compression = "zstd")
cat("\nSaved Lab 63 assets (.png/.rds/.parquet) to:", out_png, "\n")
