#!/usr/bin/env Rscript
# ==============================================================================
# EXP-063: Confirmed-Lineup wOBA & Platoon Advantage (2016-2025 rolling origin)
# Spec: specs/63_lineup_woba_platoon.md
#
# Pre-registered hypotheses (see spec):
#   H1  Lineup wOBA improves pooled 2016-2025 OOS Log-Loss vs the 41-feature
#       EXP-062 baseline (paired bootstrap 95% CI entirely below 0).
#   H2  Platoon share adds incremental signal beyond lineup wOBA.
#   H3  Calibration is preserved (slope in [0.90, 1.10]).
#   H4  The promoted model beats incumbent M3 on locked 2025 (LL < 0.67860).
#
# CLI:
#   Rscript models/63_lineup_woba_platoon.R --smoke   # 2025 fold, no log
#   Rscript models/63_lineup_woba_platoon.R --full    # 2016-2025, logs EXP-063
#   Rscript models/63_lineup_woba_platoon.R --full --no-log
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
  proc_dir   <- file.path(tempdir(), "exp063_smoke")
  assets_dir <- proc_dir
  dir.create(proc_dir, showWarnings = FALSE, recursive = TRUE)
}

M3_2025_LL    <- 0.67860   # incumbent Log5, locked 2025
EXP062_2025_LL <- 0.68083  # frozen 41-feature baseline on 2025

# ------------------------------------------------------------------------------
# 1. Load the spine, the EXP-062 form features, and the EXP-063 lineup features
# ------------------------------------------------------------------------------
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))

has_view <- function(v) nrow(DBI::dbGetQuery(con, sprintf(
  "SELECT 1 FROM information_schema.views WHERE table_name = '%s'", v))) > 0L
spine_src <- if (has_view("v_game_spine_history")) "v_game_spine_history" else
  sprintf("read_parquet('%s', hive_partitioning = true)",
          file.path(lake, "data/features/game_spine_history/**/*.parquet"))
form_src <- if (has_view("v_game_spine_form")) "v_game_spine_form" else
  sprintf("read_parquet('%s', hive_partitioning = true)",
          file.path(lake, "data/features/game_spine_form/**/*.parquet"))
lu_src <- if (has_view("v_game_spine_lineup")) "v_game_spine_lineup" else
  sprintf("read_parquet('%s', hive_partitioning = true)",
          file.path(lake, "data/features/game_spine_lineup/**/*.parquet"))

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
PL_FEATURES  <- c("home_platoon_share", "away_platoon_share")

spine <- as.data.table(DBI::dbGetQuery(con, sprintf(
  "SELECT game_id, season, game_date, home_win, %s FROM %s ORDER BY season, game_date, game_id",
  paste(BASE_FEATURES, collapse = ", "), spine_src)))
form <- as.data.table(DBI::dbGetQuery(con, sprintf(
  "SELECT game_id, %s FROM %s", paste(SP_FEATURES, collapse = ", "), form_src)))
lu   <- as.data.table(DBI::dbGetQuery(con, sprintf(
  "SELECT game_id, %s FROM %s", paste(c(LU_FEATURES, PL_FEATURES), collapse = ", "), lu_src)))

dat <- merge(merge(spine, form, by = "game_id"), lu, by = "game_id")
stopifnot(nrow(dat) == nrow(spine))

cat(sprintf("-> joined %d games | %d base + %d sp + %d lineup + %d platoon features\n",
            nrow(dat), length(BASE_FEATURES), length(SP_FEATURES),
            length(LU_FEATURES), length(PL_FEATURES)))

BASE41 <- c(BASE_FEATURES, SP_FEATURES)
MODELS <- list(
  baseline   = BASE41,
  lineup     = c(BASE41, LU_FEATURES),
  platoon    = c(BASE41, PL_FEATURES),
  full       = c(BASE41, LU_FEATURES, PL_FEATURES)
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
  cat(sprintf("   T=%d n=%d | baseline %.5f | lineup %.5f | full %.5f\n", T, nrow(te),
              metrics_rows[[length(metrics_rows) - 3L]]$logloss,
              metrics_rows[[length(metrics_rows) - 2L]]$logloss,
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
ablation <- rbindlist(lapply(c("lineup", "platoon", "full"), gate))
cat("\n== paired bootstrap vs frozen EXP-062 41-feature GLM ==\n"); print(ablation)

lu_gate <- ablation[challenger == "lineup"]
mde <- mlbr::gate_mde(n = nrow(wide), sd_delta_bps = lu_gate$sd_delta_bps)
cat(sprintf("\n== MDE (80%% power): %.2f bps | observed lineup %.2f bps ==\n",
            mde$mde_bps, lu_gate$delta_bps))

# ------------------------------------------------------------------------------
# 5. Save artifacts
# ------------------------------------------------------------------------------
arrow::write_parquet(metrics,   file.path(proc_dir, "lineup_woba_backtest_metrics.parquet"))
arrow::write_parquet(preds,     file.path(proc_dir, "lineup_woba_backtest_preds.parquet"))
arrow::write_parquet(calib,     file.path(proc_dir, "lineup_woba_calibration.parquet"))
arrow::write_parquet(ablation,  file.path(proc_dir, "lineup_woba_ablation.parquet"))

d_lu <- preds[model == "lineup"]
br <- cut(d_lu$p, breaks = seq(0, 1, by = 0.05), include.lowest = TRUE)
bins <- data.table(bin_mid = as.numeric(tapply(d_lu$p, br, mean)),
                   obs = as.numeric(tapply(d_lu$y, br, mean)),
                   n = as.integer(tapply(d_lu$y, br, length)))
bins <- bins[!is.na(bin_mid)]
arrow::write_parquet(bins, file.path(proc_dir, "lineup_woba_calibration_bins.parquet"))

theme_dark <- function() theme_minimal(base_size = 12) +
  theme(panel.background = element_rect(fill = "#090d16", colour = NA),
        plot.background = element_rect(fill = "#090d16", colour = NA),
        text = element_text(colour = "#e2e8f0"),
        axis.text = element_text(colour = "#94a3b8"),
        panel.grid = element_line(colour = "#1e293b"))

p_cal <- ggplot(bins, aes(bin_mid, obs)) +
  geom_abline(linetype = "dashed", colour = "#64748b") +
  geom_line(colour = "#38bdf8") +
  geom_point(aes(size = n), colour = "#38bdf8") +
  labs(title = "EXP-063: Lineup-wOBA Moneyline Calibration (2016-2025 pooled)",
       subtitle = sprintf("lineup  LL=%.5f  AUC=%.4f  slope=%.3f",
                          pooled[model == "lineup", logloss],
                          pooled[model == "lineup", auc],
                          calib[model == "lineup", slope]),
       x = "Predicted home-win probability", y = "Observed home-win rate") +
  theme_dark()
ggsave(file.path(assets_dir, "exp063_lineup_calibration.png"), p_cal,
       width = 7, height = 5, dpi = 300)
saveRDS(p_cal, file.path(assets_dir, "exp063_lineup_calibration.rds"))

ladder <- dcast(metrics[model %in% c("baseline", "lineup", "full")],
                season ~ model, value.var = c("logloss", "auc"))
arrow::write_parquet(ladder, file.path(proc_dir, "lineup_woba_season_ladder.parquet"))

p_ladder <- ggplot(ladder, aes(x = season)) +
  geom_line(aes(y = logloss_baseline, colour = "EXP-062 baseline"), linewidth = 1, linetype = "dashed") +
  geom_line(aes(y = logloss_lineup, colour = "EXP-063 +lineup wOBA"), linewidth = 1) +
  geom_point(aes(y = logloss_lineup, colour = "EXP-063 +lineup wOBA"), size = 1.8) +
  geom_hline(yintercept = log(2), colour = "#64748b", linetype = "dotted") +
  scale_colour_manual(values = c("EXP-062 baseline" = "#f59e0b",
                                 "EXP-063 +lineup wOBA" = "#38bdf8"), name = NULL) +
  labs(title = "EXP-063: Season-by-Season Log-Loss With Lineup wOBA",
       subtitle = sprintf("Pooled lineup %.5f vs baseline %.5f | delta %.2f bps",
                          pooled[model == "lineup", logloss],
                          pooled[model == "baseline", logloss], lu_gate$delta_bps),
       x = "Test season", y = "Log-Loss (lower is better)") +
  theme_dark() + theme(legend.position = "top")
ggsave(file.path(assets_dir, "exp063_lineup_season_ladder.png"), p_ladder,
       width = 8, height = 4.8, dpi = 300)
saveRDS(p_ladder, file.path(assets_dir, "exp063_lineup_season_ladder.rds"))

p_abl <- ggplot(ablation, aes(x = reorder(challenger, delta_bps), y = delta_bps)) +
  geom_hline(yintercept = 0, colour = "#64748b", linetype = "dashed") +
  geom_col(fill = "#38bdf8", width = 0.6) +
  geom_errorbar(aes(ymin = lo_bps, ymax = hi_bps), width = 0.18, colour = "#f43f5e") +
  coord_flip() +
  labs(title = "EXP-063: Feature-Family Ablation vs Frozen EXP-062 GLM",
       subtitle = "Paired bootstrap 95% CI of Delta Log-Loss (bps); negative = better",
       x = NULL, y = "Delta Log-Loss (bps)") +
  theme_dark()
ggsave(file.path(assets_dir, "exp063_lineup_ablation.png"), p_abl,
       width = 7.5, height = 4.6, dpi = 300)
saveRDS(p_abl, file.path(assets_dir, "exp063_lineup_ablation.rds"))

if (requireNamespace("plotly", quietly = TRUE)) {
  fig <- plotly::plot_ly(ladder, x = ~season) |>
    plotly::add_trace(y = ~logloss_lineup, type = "scatter", mode = "lines+markers",
                      name = "EXP-063 +lineup wOBA",
                      line = list(color = "#38bdf8", width = 3),
                      marker = list(color = "#38bdf8", size = 7)) |>
    plotly::add_trace(y = ~logloss_baseline, type = "scatter", mode = "lines",
                      name = "EXP-062 baseline",
                      line = list(color = "#f59e0b", width = 2, dash = "dash")) |>
    plotly::layout(
      title = list(text = "EXP-063: Rolling-Origin Log-Loss With Lineup wOBA"),
      xaxis = list(title = "Test season", color = "#94a3b8"),
      yaxis = list(title = "Log-Loss", color = "#94a3b8"),
      paper_bgcolor = "#090d16", plot_bgcolor = "#090d16",
      font = list(color = "#e2e8f0"),
      legend = list(orientation = "h", x = 0, y = 1.12))
  lib_dir <- file.path(assets_dir, paste0(".exp063_libs_", Sys.getpid()))
  htmlwidgets::saveWidget(fig, file.path(assets_dir, "exp063_lineup_season_ladder.html"),
                          selfcontained = TRUE, libdir = lib_dir)
  unlink(lib_dir, recursive = TRUE)
}

cat(sprintf("\n-> wrote artifacts to %s and figures to %s\n", proc_dir, assets_dir))

# ------------------------------------------------------------------------------
# 6. Register experiment (full mode only)
# ------------------------------------------------------------------------------
if (do_log && !is_smoke) {
  base_ll  <- pooled[model == "baseline", logloss]
  lu_ll    <- pooled[model == "lineup", logloss]
  lu_auc   <- pooled[model == "lineup", auc]
  lu_slope <- calib[model == "lineup", slope]
  locked_2025 <- metrics[model == "lineup" & season == 2025L]
  h4_pass <- nrow(locked_2025) == 1L && locked_2025$logloss < M3_2025_LL

  status <- if (lu_gate$significant && lu_slope >= 0.90 && lu_slope <= 1.10) "VALIDATED" else "REJECTED"

  mlbr::lake_log_experiment(
    id = "EXP-063-LINEUP-WOBA-PLATOON",
    title = "Confirmed-Lineup wOBA & Platoon Advantage (Rolling-Origin, 2016-2025)",
    tier = 4,
    status = status,
    summary = sprintf(paste0(
      "Pre-game offensive context from the confirmed starting nine: prior-season ",
      "EB-shrunk wOBA and handedness edge vs the opposing starter. Pooled 2016-2025 ",
      "OOS Log-Loss %.5f -> %.5f (%.2f bps, 95%% CI [%.2f, %.2f]) at AUC %.4f and ",
      "calibration slope %.3f. Platoon share is %s."),
      base_ll, lu_ll, lu_gate$delta_bps, lu_gate$lo_bps, lu_gate$hi_bps,
      lu_auc, lu_slope,
      ifelse(ablation[challenger == "platoon", significant], "additive", "null")),
    hypotheses = c(
      sprintf("H1: Lineup wOBA improves pooled OOS Log-Loss (95%% CI [%.2f, %.2f]; %s)",
              lu_gate$lo_bps, lu_gate$hi_bps,
              ifelse(lu_gate$significant, "VALIDATED", "NOT SUPPORTED")),
      sprintf("H2: Platoon share adds signal beyond lineup wOBA (95%% CI [%.2f, %.2f]; %s)",
              ablation[challenger == "full", lo_bps], ablation[challenger == "full", hi_bps],
              ifelse(ablation[challenger == "full", significant], "VALIDATED", "REJECTED")),
      sprintf("H3: Calibration preserved (slope %.3f; %s)", lu_slope,
              ifelse(lu_slope >= 0.90 && lu_slope <= 1.10, "VALIDATED", "FAILED")),
      sprintf("H4: Beats M3 on locked 2025 (lineup %.5f vs 0.67860; %s)",
              ifelse(nrow(locked_2025) == 1L, locked_2025$logloss, NA_real_),
              ifelse(h4_pass, "VALIDATED", "NOT SUPPORTED"))),
    formulas = list(
      lineup_woba = "mean over 9 starters of (wOBA_prior*PA_prior + K*mu) / (PA_prior + K), K=200",
      pitcher_woba = "pitchers batting shrink to mu=0.160 with K=100",
      platoon_share = "share of 9 starters with handedness edge; switch/unknown = 1 / 0.5"),
    metrics = list(
      test_seasons = paste(range(TEST_SEASONS), collapse = "-"),
      oos_games = nrow(wide),
      base_logloss = base_ll,
      lineup_logloss = lu_ll,
      lineup_brier = pooled[model == "lineup", brier],
      lineup_auc = lu_auc,
      lineup_accuracy = pooled[model == "lineup", accuracy],
      lineup_cal_slope = lu_slope,
      delta_bps = lu_gate$delta_bps,
      delta_ci_low_bps = lu_gate$lo_bps,
      delta_ci_high_bps = lu_gate$hi_bps,
      p_challenger_worse = lu_gate$p_challenger_worse,
      mde_bps = mde$mde_bps,
      platoon_delta_bps = ablation[challenger == "platoon", delta_bps],
      full_delta_bps = ablation[challenger == "full", delta_bps],
      locked_2025_logloss = ifelse(nrow(locked_2025) == 1L, locked_2025$logloss, NA_real_)),
    features = MODELS$lineup,
    artifacts = list(
      materializer = "R/materialize_game_spine_lineup.R",
      features = "data/features/game_spine_lineup/",
      script = "models/63_lineup_woba_platoon.R",
      spec = "specs/63_lineup_woba_platoon.md",
      study = "site/analyses/63_lineup_woba_platoon.qmd",
      workbook = "workbooks/lab63_lineup_woba_platoon.R",
      lab = "site/workbooks/lab63_lineup_woba_platoon.qmd",
      metrics = "data/processed/lineup_woba_backtest_metrics.parquet",
      preds = "data/processed/lineup_woba_backtest_preds.parquet",
      ablation = "data/processed/lineup_woba_ablation.parquet",
      figure = "site/assets/exp063_lineup_calibration.png",
      figure_ladder = "site/assets/exp063_lineup_season_ladder.png",
      figure_ablation = "site/assets/exp063_lineup_ablation.png",
      interactive = "site/assets/exp063_lineup_season_ladder.html"),
    lake = lake
  )
  cat("-> logged EXP-063 to experiments/registry.json\n")
}

cat(sprintf("-> done in %.1fs\n", proc.time()[3] - t0))
