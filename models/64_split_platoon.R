#!/usr/bin/env Rscript
# ==============================================================================
# EXP-064: Batter-vs-Pitcher Handedness Splits & Relative Lineup Strength
# Spec: specs/64_split_platoon.md
#
# Pre-registered hypotheses (see spec):
#   H1  Split-delta lineup wOBA improves pooled 2016-2025 OOS Log-Loss vs the
#       43-feature EXP-063 baseline (paired bootstrap 95% CI entirely below 0).
#   H2  Split-level lineup wOBA improves pooled OOS Log-Loss.
#   H3  Relative lineup strength adds signal.
#   H4  Calibration preserved for the promoted model (slope in [0.90, 1.10]).
#   H5  The promoted model beats incumbent M3 on locked 2025 (LL < 0.67860).
#
# CLI:
#   Rscript models/64_split_platoon.R --smoke   # 2025 fold, no log
#   Rscript models/64_split_platoon.R --full    # 2016-2025, logs EXP-064
#   Rscript models/64_split_platoon.R --full --no-log
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(DBI); library(arrow); library(data.table); library(ggplot2)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
if (!is_smoke && !"--full" %in% args) is_smoke <- TRUE
do_log <- !("--no-log" %in% args)
t0 <- proc.time()[3]

lake <- mlbr::default_lake()
proc_dir   <- file.path(lake, "data/processed")
assets_dir <- file.path(lake, "site/assets")
dir.create(assets_dir, showWarnings = FALSE, recursive = TRUE)

TEST_SEASONS <- if (is_smoke) 2025L else 2016:2025
N_BOOT <- if (is_smoke) 200L else 2000L
if (is_smoke) {
  proc_dir   <- file.path(tempdir(), "exp064_smoke")
  assets_dir <- proc_dir
  dir.create(proc_dir, showWarnings = FALSE, recursive = TRUE)
}

M3_2025_LL     <- 0.67860   # incumbent Log5, locked 2025
EXP063_2025_LL <- 0.68127   # frozen 43-feature baseline on 2025

# ------------------------------------------------------------------------------
# 1. Load spine + EXP-062 form + EXP-063 lineup + EXP-064 splits
# ------------------------------------------------------------------------------
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))

has_view <- function(v) nrow(DBI::dbGetQuery(con, sprintf(
  "SELECT 1 FROM information_schema.views WHERE table_name = '%s'", v))) > 0L
src <- function(view, dir) if (has_view(view)) view else
  sprintf("read_parquet('%s', hive_partitioning = true)",
          file.path(lake, "data/features", dir, "**/*.parquet"))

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
SP_FEATURES  <- c("home_sp_form_ra5", "away_sp_form_ra5",
                  "home_sp_form_ra_season", "away_sp_form_ra_season",
                  "home_sp_rest_days", "away_sp_rest_days",
                  "home_sp_starts_prior", "away_sp_starts_prior")
LU_FEATURES  <- c("home_lineup_woba", "away_lineup_woba")
DELTA_FEATURES <- c("home_split_delta", "away_split_delta")
LEVEL_FEATURES <- c("home_lineup_woba_split", "away_lineup_woba_split")
REL_FEATURES   <- c("home_rel_lineup", "away_rel_lineup")

spine <- as.data.table(DBI::dbGetQuery(con, sprintf(
  "SELECT game_id, season, game_date, home_win, %s FROM %s ORDER BY season, game_date, game_id",
  paste(BASE_FEATURES, collapse = ", "), src("v_game_spine_history", "game_spine_history"))))
form <- as.data.table(DBI::dbGetQuery(con, sprintf(
  "SELECT game_id, %s FROM %s", paste(SP_FEATURES, collapse = ", "),
  src("v_game_spine_form", "game_spine_form"))))
lu   <- as.data.table(DBI::dbGetQuery(con, sprintf(
  "SELECT game_id, %s FROM %s", paste(LU_FEATURES, collapse = ", "),
  src("v_game_spine_lineup", "game_spine_lineup"))))
splits <- as.data.table(DBI::dbGetQuery(con, sprintf(
  "SELECT game_id, %s FROM %s",
  paste(c(DELTA_FEATURES, LEVEL_FEATURES, REL_FEATURES), collapse = ", "),
  src("v_game_spine_splits", "game_spine_splits"))))

dat <- merge(merge(merge(spine, form, by = "game_id"), lu, by = "game_id"),
             splits, by = "game_id")
stopifnot(nrow(dat) == nrow(spine))

cat(sprintf("-> joined %d games | 43 baseline + %d split-delta + %d split-level + %d relative\n",
            nrow(dat), length(DELTA_FEATURES), length(LEVEL_FEATURES), length(REL_FEATURES)))

BASE43 <- c(BASE_FEATURES, SP_FEATURES, LU_FEATURES)
MODELS <- list(
  baseline    = BASE43,
  split_delta = c(BASE43, DELTA_FEATURES),
  split_level = c(BASE43, LEVEL_FEATURES),
  relative    = c(BASE43, REL_FEATURES),
  full        = c(BASE43, DELTA_FEATURES, REL_FEATURES)
)

missing_feat <- setdiff(unique(unlist(MODELS)), names(dat))
if (length(missing_feat)) stop("Missing features: ", paste(missing_feat, collapse = ", "))

# ------------------------------------------------------------------------------
# 2. Metrics
# ------------------------------------------------------------------------------
calc_ll <- function(y, p) { p <- pmin(pmax(p, 1e-7), 1 - 1e-7); -mean(y * log(p) + (1 - y) * log(1 - p)) }
calc_brier <- function(y, p) mean((y - p)^2)
calc_auc <- function(y, p) {
  r <- rank(p); n1 <- sum(y == 1L); n0 <- sum(y == 0L)
  if (n1 == 0L || n0 == 0L) return(NA_real_)
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
calc_cal <- function(y, p) {
  p <- pmin(pmax(p, 1e-6), 1 - 1e-6)
  x <- log(p / (1 - p))
  fit <- suppressWarnings(glm(y ~ x, family = binomial()))
  list(intercept = unname(coef(fit)[1]), slope = unname(coef(fit)[2]))
}

# ------------------------------------------------------------------------------
# 3. Rolling-origin backtest
# ------------------------------------------------------------------------------
cat(sprintf("-> rolling-origin test seasons: %s\n", paste(TEST_SEASONS, collapse = ", ")))
metrics_rows <- list(); pred_rows <- list()
for (T in TEST_SEASONS) {
  tr <- dat[season < T]; te <- dat[season == T]
  if (nrow(te) == 0L) next
  yte <- as.integer(te$home_win)
  for (nm in names(MODELS)) {
    feat <- MODELS[[nm]]
    fml <- as.formula(paste("home_win ~", paste(feat, collapse = " + ")))
    fit <- suppressWarnings(glm(fml, data = tr[, c("home_win", feat), with = FALSE],
                                family = binomial()))
    p <- as.numeric(predict(fit, newdata = te[, ..feat], type = "response"))
    metrics_rows[[length(metrics_rows) + 1L]] <- data.table(
      season = T, model = nm, n = nrow(te),
      logloss = calc_ll(yte, p), brier = calc_brier(yte, p),
      auc = calc_auc(yte, p), accuracy = mean((p > 0.5) == (yte == 1L)))
    pred_rows[[length(pred_rows) + 1L]] <- data.table(
      season = T, game_id = te$game_id, model = nm, y = yte, p = p)
  }
  cat(sprintf("   T=%d n=%d | baseline %.5f | split_delta %.5f | full %.5f\n", T, nrow(te),
              metrics_rows[[length(metrics_rows) - 4L]]$logloss,
              metrics_rows[[length(metrics_rows) - 3L]]$logloss,
              metrics_rows[[length(metrics_rows)]]$logloss))
}
metrics <- rbindlist(metrics_rows)
preds   <- rbindlist(pred_rows)

# ------------------------------------------------------------------------------
# 4. Pooled metrics, calibration, paired bootstrap, MDE
# ------------------------------------------------------------------------------
pooled <- metrics[, .(n = sum(n),
                      logloss = weighted.mean(logloss, n),
                      brier = weighted.mean(brier, n),
                      auc = weighted.mean(auc, n),
                      accuracy = weighted.mean(accuracy, n)), by = model]
setorder(pooled, logloss)
cat("\n== pooled OOS (sorted by Log-Loss) ==\n"); print(pooled)

calib <- rbindlist(lapply(unique(preds$model), function(nm) {
  d <- preds[model == nm]; cs <- calc_cal(d$y, d$p)
  data.table(model = nm, intercept = cs$intercept, slope = cs$slope)
}))
cat("\n== pooled calibration ==\n"); print(calib)

wide <- dcast(preds, season + game_id + y ~ model, value.var = "p")
gate <- function(chal) {
  g <- mlbr::gate_bootstrap(wide$y, wide$baseline, wide[[chal]], n_boot = N_BOOT)
  data.table(challenger = chal, delta_bps = g$delta_bps,
             lo_bps = g$lo_bps, hi_bps = g$hi_bps,
             sd_delta_bps = g$sd_delta_bps,
             p_challenger_worse = g$p_challenger_worse, significant = g$significant)
}
ablation <- rbindlist(lapply(c("split_delta", "split_level", "relative", "full"), gate))
cat("\n== paired bootstrap vs frozen EXP-063 43-feature GLM ==\n"); print(ablation)

primary_gate <- ablation[challenger == "split_delta"]
mde <- mlbr::gate_mde(n = nrow(wide), sd_delta_bps = primary_gate$sd_delta_bps)
cat(sprintf("\n== MDE (80%% power): %.2f bps | observed split_delta %.2f bps ==\n",
            mde$mde_bps, primary_gate$delta_bps))

# Promotion rule (spec section 3): delta first, then level; relative only if
# it passes and is not worse than the promoted split model.
promoted <- NA_character_
if (isTRUE(ablation[challenger == "split_delta", significant])) {
  promoted <- "split_delta"
} else if (isTRUE(ablation[challenger == "split_level", significant])) {
  promoted <- "split_level"
}
cat(sprintf("== promoted model: %s ==\n", ifelse(is.na(promoted), "none", promoted)))

# ------------------------------------------------------------------------------
# 5. Save artifacts
# ------------------------------------------------------------------------------
arrow::write_parquet(metrics,   file.path(proc_dir, "split_platoon_backtest_metrics.parquet"))
arrow::write_parquet(preds,     file.path(proc_dir, "split_platoon_backtest_preds.parquet"))
arrow::write_parquet(calib,     file.path(proc_dir, "split_platoon_calibration.parquet"))
arrow::write_parquet(ablation,  file.path(proc_dir, "split_platoon_ablation.parquet"))

focus_model <- if (!is.na(promoted)) promoted else "split_delta"
d_focus <- preds[model == focus_model]
br <- cut(d_focus$p, breaks = seq(0, 1, by = 0.05), include.lowest = TRUE)
bins <- data.table(bin_mid = as.numeric(tapply(d_focus$p, br, mean)),
                   obs = as.numeric(tapply(d_focus$y, br, mean)),
                   n = as.integer(tapply(d_focus$y, br, length)))
bins <- bins[!is.na(bin_mid)]
arrow::write_parquet(bins, file.path(proc_dir, "split_platoon_calibration_bins.parquet"))

theme_dark <- function() theme_minimal(base_size = 12) +
  theme(panel.background = element_rect(fill = "#090d16", colour = NA),
        plot.background = element_rect(fill = "#090d16", colour = NA),
        text = element_text(colour = "#e2e8f0"),
        axis.text = element_text(colour = "#94a3b8"),
        panel.grid = element_line(colour = "#1e293b"))

p_cal <- ggplot(bins, aes(bin_mid, obs)) +
  geom_abline(linetype = "dashed", colour = "#64748b") +
  geom_line(colour = "#10b981") +
  geom_point(aes(size = n), colour = "#10b981") +
  labs(title = sprintf("EXP-064: %s Calibration (2016-2025 pooled)", focus_model),
       subtitle = sprintf("%s  LL=%.5f  AUC=%.4f  slope=%.3f",
                          focus_model,
                          pooled[model == focus_model, logloss],
                          pooled[model == focus_model, auc],
                          calib[model == focus_model, slope]),
       x = "Predicted home-win probability", y = "Observed home-win rate") +
  theme_dark()
ggsave(file.path(assets_dir, "exp064_splits_calibration.png"), p_cal,
       width = 7, height = 5, dpi = 300)
saveRDS(p_cal, file.path(assets_dir, "exp064_splits_calibration.rds"))

ladder <- dcast(metrics[model %in% c("baseline", "split_delta", "split_level")],
                season ~ model, value.var = c("logloss", "auc"))
arrow::write_parquet(ladder, file.path(proc_dir, "split_platoon_season_ladder.parquet"))

p_ladder <- ggplot(ladder, aes(x = season)) +
  geom_line(aes(y = logloss_baseline, colour = "EXP-063 baseline"), linewidth = 1, linetype = "dashed") +
  geom_line(aes(y = logloss_split_delta, colour = "EXP-064 +split delta"), linewidth = 1.1) +
  geom_point(aes(y = logloss_split_delta, colour = "EXP-064 +split delta"), size = 1.8) +
  geom_hline(yintercept = log(2), colour = "#64748b", linetype = "dotted") +
  scale_colour_manual(values = c("EXP-063 baseline" = "#f59e0b",
                                 "EXP-064 +split delta" = "#10b981"), name = NULL) +
  labs(title = "EXP-064: Season-by-Season Log-Loss With Split Platoon",
       subtitle = sprintf("Pooled split_delta %.5f vs baseline %.5f | delta %.2f bps",
                          pooled[model == "split_delta", logloss],
                          pooled[model == "baseline", logloss],
                          ablation[challenger == "split_delta", delta_bps]),
       x = "Test season", y = "Log-Loss (lower is better)") +
  theme_dark() + theme(legend.position = "top")
ggsave(file.path(assets_dir, "exp064_splits_season_ladder.png"), p_ladder,
       width = 8, height = 4.8, dpi = 300)
saveRDS(p_ladder, file.path(assets_dir, "exp064_splits_season_ladder.rds"))

p_abl <- ggplot(ablation, aes(x = reorder(challenger, delta_bps), y = delta_bps)) +
  geom_hline(yintercept = 0, colour = "#64748b", linetype = "dashed") +
  geom_col(fill = "#38bdf8", width = 0.6) +
  geom_errorbar(aes(ymin = lo_bps, ymax = hi_bps), width = 0.18, colour = "#f43f5e") +
  coord_flip() +
  labs(title = "EXP-064: Feature-Family Ablation vs Frozen EXP-063 GLM",
       subtitle = "Paired bootstrap 95% CI of Delta Log-Loss (bps); negative = better",
       x = NULL, y = "Delta Log-Loss (bps)") +
  theme_dark()
ggsave(file.path(assets_dir, "exp064_splits_ablation.png"), p_abl,
       width = 7.5, height = 4.6, dpi = 300)
saveRDS(p_abl, file.path(assets_dir, "exp064_splits_ablation.rds"))

if (requireNamespace("plotly", quietly = TRUE)) {
  fig <- plotly::plot_ly(ladder, x = ~season) |>
    plotly::add_trace(y = ~logloss_split_delta, type = "scatter", mode = "lines+markers",
                      name = "EXP-064 +split delta",
                      line = list(color = "#10b981", width = 3),
                      marker = list(color = "#10b981", size = 7)) |>
    plotly::add_trace(y = ~logloss_baseline, type = "scatter", mode = "lines",
                      name = "EXP-063 baseline",
                      line = list(color = "#f59e0b", width = 2, dash = "dash")) |>
    plotly::layout(
      title = list(text = "EXP-064: Rolling-Origin Log-Loss With Split Platoon"),
      xaxis = list(title = "Test season", color = "#94a3b8"),
      yaxis = list(title = "Log-Loss", color = "#94a3b8"),
      paper_bgcolor = "#090d16", plot_bgcolor = "#090d16",
      font = list(color = "#e2e8f0"),
      legend = list(orientation = "h", x = 0, y = 1.12))
  lib_dir <- file.path(assets_dir, paste0(".exp064_libs_", Sys.getpid()))
  htmlwidgets::saveWidget(fig, file.path(assets_dir, "exp064_splits_season_ladder.html"),
                          selfcontained = TRUE, libdir = lib_dir)
  unlink(lib_dir, recursive = TRUE)
}

cat(sprintf("\n-> wrote artifacts to %s and figures to %s\n", proc_dir, assets_dir))

# ------------------------------------------------------------------------------
# 6. Register experiment (full mode only)
# ------------------------------------------------------------------------------
if (do_log && !is_smoke) {
  base_ll <- pooled[model == "baseline", logloss]
  d_ll    <- pooled[model == "split_delta", logloss]
  d_auc   <- pooled[model == "split_delta", auc]
  d_slope <- calib[model == "split_delta", slope]
  cal_prom <- calib[model == focus_model, slope]
  locked_2025 <- metrics[model == focus_model & season == 2025L]
  h5_pass <- nrow(locked_2025) == 1L && locked_2025$logloss < M3_2025_LL
  rel_pass <- isTRUE(ablation[challenger == "relative", significant])

  status <- if (!is.na(promoted) && cal_prom >= 0.90 && cal_prom <= 1.10) "VALIDATED" else "REJECTED"
  promoted_feats <- if (is.na(promoted)) MODELS$baseline else MODELS[[promoted]]

  mlbr::lake_log_experiment(
    id = "EXP-064-SPLIT-PLATOON",
    title = "Batter-vs-Pitcher Handedness Splits & Relative Lineup Strength (Rolling-Origin, 2016-2025)",
    tier = 4,
    status = status,
    summary = sprintf(paste0(
      "Split-level platoon information from Retrosheet play-by-play: each confirmed ",
      "starter's prior-season wOBA vs the opposing starter's hand, shrunk toward his ",
      "overall prior wOBA (K=100 split PA). Pooled 2016-2025 OOS Log-Loss %.5f -> %.5f ",
      "(split-delta %.2f bps, 95%% CI [%.2f, %.2f]) at AUC %.4f, calibration slope %.3f. ",
      "Promoted model: %s."),
      base_ll, d_ll,
      ablation[challenger == "split_delta", delta_bps],
      ablation[challenger == "split_delta", lo_bps],
      ablation[challenger == "split_delta", hi_bps],
      d_auc, d_slope, ifelse(is.na(promoted), "none (rejected)", promoted)),
    hypotheses = c(
      sprintf("H1: Split-delta improves pooled OOS Log-Loss (95%% CI [%.2f, %.2f]; %s)",
              ablation[challenger == "split_delta", lo_bps],
              ablation[challenger == "split_delta", hi_bps],
              ifelse(ablation[challenger == "split_delta", significant], "VALIDATED", "REJECTED")),
      sprintf("H2: Split-level improves pooled OOS Log-Loss (95%% CI [%.2f, %.2f]; %s)",
              ablation[challenger == "split_level", lo_bps],
              ablation[challenger == "split_level", hi_bps],
              ifelse(ablation[challenger == "split_level", significant], "VALIDATED", "REJECTED")),
      sprintf("H3: Relative lineup strength adds signal (95%% CI [%.2f, %.2f]; %s)",
              ablation[challenger == "relative", lo_bps],
              ablation[challenger == "relative", hi_bps],
              ifelse(rel_pass, "VALIDATED", "REJECTED")),
      sprintf("H4: Calibration preserved for %s (slope %.3f; %s)", focus_model, cal_prom,
              ifelse(cal_prom >= 0.90 && cal_prom <= 1.10, "VALIDATED", "FAILED")),
      sprintf("H5: Beats M3 on locked 2025 (%s %.5f vs 0.67860; %s)", focus_model,
              ifelse(nrow(locked_2025) == 1L, locked_2025$logloss, NA_real_),
              ifelse(h5_pass, "VALIDATED", "NOT SUPPORTED"))),
    formulas = list(
      split_woba = "(0.69*NIBB + 0.72*HBP + 0.89*1B + 1.27*2B + 1.62*3B + 2.10*HR)/PA from prior-season plays (BAT_EVENT_FL='T')",
      split_adj = "(woba_split_raw*PA_split + 100*overall_shrunk) / (PA_split + 100)",
      split_delta = "mean split-adjusted wOBA of confirmed nine minus EXP-063 overall lineup wOBA",
      rel_lineup = "lineup wOBA minus team's expanding prior-games mean lineup wOBA this season"),
    metrics = list(
      test_seasons = paste(range(TEST_SEASONS), collapse = "-"),
      oos_games = nrow(wide),
      base_logloss = base_ll,
      split_delta_logloss = d_ll,
      split_delta_brier = pooled[model == "split_delta", brier],
      split_delta_auc = d_auc,
      split_delta_accuracy = pooled[model == "split_delta", accuracy],
      split_delta_cal_slope = d_slope,
      delta_bps = ablation[challenger == "split_delta", delta_bps],
      delta_ci_low_bps = ablation[challenger == "split_delta", lo_bps],
      delta_ci_high_bps = ablation[challenger == "split_delta", hi_bps],
      p_challenger_worse = ablation[challenger == "split_delta", p_challenger_worse],
      mde_bps = mde$mde_bps,
      split_level_delta_bps = ablation[challenger == "split_level", delta_bps],
      relative_delta_bps = ablation[challenger == "relative", delta_bps],
      full_delta_bps = ablation[challenger == "full", delta_bps],
      promoted_model = ifelse(is.na(promoted), "none", promoted),
      locked_2025_logloss = ifelse(nrow(locked_2025) == 1L, locked_2025$logloss, NA_real_)),
    features = promoted_feats,
    artifacts = list(
      materializer = "R/materialize_game_spine_splits.R",
      features = "data/features/game_spine_splits/",
      script = "models/64_split_platoon.R",
      spec = "specs/64_split_platoon.md",
      study = "site/analyses/64_split_platoon.qmd",
      workbook = "workbooks/lab64_split_platoon.R",
      lab = "site/workbooks/lab64_split_platoon.qmd",
      metrics = "data/processed/split_platoon_backtest_metrics.parquet",
      preds = "data/processed/split_platoon_backtest_preds.parquet",
      ablation = "data/processed/split_platoon_ablation.parquet",
      figure = "site/assets/exp064_splits_calibration.png",
      figure_ladder = "site/assets/exp064_splits_season_ladder.png",
      figure_ablation = "site/assets/exp064_splits_ablation.png",
      interactive = "site/assets/exp064_splits_season_ladder.html"),
    lake = lake
  )
  cat("-> logged EXP-064 to experiments/registry.json\n")
}

cat(sprintf("-> done in %.1fs\n", proc.time()[3] - t0))
