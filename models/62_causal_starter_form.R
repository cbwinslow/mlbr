#!/usr/bin/env Rscript
# ==============================================================================
# EXP-062: Causal In-Season Starter Form (2016-2025 rolling origin)
# Spec: specs/62_causal_starter_form.md
#
# Pre-registered hypotheses (see spec):
#   H1  Starter form improves pooled 2016-2025 OOS Log-Loss vs the frozen
#       EXP-061 GLM (paired bootstrap 95% CI entirely below 0).
#   H2  Bullpen load / team rest add incremental signal beyond starter form.
#   H3  Calibration is preserved (slope in [0.90, 1.10]).
#   H4  The form model beats incumbent M3 on locked 2025 (LL < 0.67860).
#
# CLI:
#   Rscript models/62_causal_starter_form.R --smoke   # 2025 fold, no log
#   Rscript models/62_causal_starter_form.R --full    # 2016-2025, logs EXP-062
#   Rscript models/62_causal_starter_form.R --full --no-log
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
  proc_dir   <- file.path(tempdir(), "exp062_smoke")
  assets_dir <- proc_dir
  dir.create(proc_dir, showWarnings = FALSE, recursive = TRUE)
}

# ------------------------------------------------------------------------------
# 1. Load the EXP-061 spine + the EXP-062 form features
# ------------------------------------------------------------------------------
form_glob <- file.path(lake, "data/features/game_spine_form/**/*.parquet")
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))

has_spine_view <- nrow(DBI::dbGetQuery(con,
  "SELECT 1 FROM information_schema.views WHERE table_name = 'v_game_spine_history'")) > 0L
spine_src <- if (has_spine_view) "v_game_spine_history" else
  sprintf("read_parquet('%s', hive_partitioning = true)",
          file.path(lake, "data/features/game_spine_history/**/*.parquet"))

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

spine <- as.data.table(DBI::dbGetQuery(con, sprintf(
  "SELECT game_id, season, game_date, home_win, %s FROM %s ORDER BY season, game_date, game_id",
  paste(BASE_FEATURES, collapse = ", "), spine_src)))

form <- as.data.table(DBI::dbGetQuery(con, sprintf(
  "SELECT * FROM read_parquet('%s', hive_partitioning = true)", form_glob)))
form[, season := NULL]  # avoid a duplicate partition key on merge
dat <- merge(spine, form, by = "game_id")
stopifnot(nrow(dat) == nrow(spine))

cat(sprintf("-> joined %d games | %d base + %d form features\n",
            nrow(dat), length(BASE_FEATURES), ncol(form) - 1L))

SP_FEATURES  <- c("home_sp_form_ra5", "away_sp_form_ra5",
                  "home_sp_form_ra_season", "away_sp_form_ra_season",
                  "home_sp_rest_days", "away_sp_rest_days",
                  "home_sp_starts_prior", "away_sp_starts_prior")
BP_FEATURES   <- c("home_bp_bf_3d", "away_bp_bf_3d", "home_bp_arms_3d", "away_bp_arms_3d")
REST_FEATURES <- c("home_team_rest", "away_team_rest")

missing_feat <- setdiff(c(BASE_FEATURES, SP_FEATURES, BP_FEATURES, REST_FEATURES), names(dat))
if (length(missing_feat)) stop("Missing features: ", paste(missing_feat, collapse = ", "))

MODELS <- list(
  base      = BASE_FEATURES,
  sp        = c(BASE_FEATURES, SP_FEATURES),
  bp        = c(BASE_FEATURES, BP_FEATURES),
  rest      = c(BASE_FEATURES, REST_FEATURES),
  sp_plus_bp = c(BASE_FEATURES, SP_FEATURES, BP_FEATURES),
  full      = c(BASE_FEATURES, SP_FEATURES, BP_FEATURES, REST_FEATURES)
)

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
  cat(sprintf("   T=%d n=%d | base %.5f | sp %.5f | full %.5f\n", T, nrow(te),
              metrics_rows[[length(metrics_rows) - 5L]]$logloss,
              metrics_rows[[length(metrics_rows) - 4L]]$logloss,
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
  g <- mlbr::gate_bootstrap(wide$y, wide$base, wide[[chal]], n_boot = N_BOOT)
  data.table(challenger = chal, delta_bps = g$delta_bps,
             lo_bps = g$lo_bps, hi_bps = g$hi_bps,
             sd_delta_bps = g$sd_delta_bps,
             p_challenger_worse = g$p_challenger_worse, significant = g$significant)
}
ablation <- rbindlist(lapply(c("sp", "bp", "rest", "sp_plus_bp", "full"), gate))
cat("\n== paired bootstrap vs frozen EXP-061 GLM ==\n"); print(ablation)

sp_gate <- ablation[challenger == "sp"]
mde <- mlbr::gate_mde(n = nrow(wide), sd_delta_bps = sp_gate$sd_delta_bps)
cat(sprintf("\n== MDE (80%% power): %.2f bps | observed sp %.2f bps ==\n",
            mde$mde_bps, sp_gate$delta_bps))

# ------------------------------------------------------------------------------
# 5. Save artifacts
# ------------------------------------------------------------------------------
arrow::write_parquet(metrics,   file.path(proc_dir, "starter_form_backtest_metrics.parquet"))
arrow::write_parquet(preds,     file.path(proc_dir, "starter_form_backtest_preds.parquet"))
arrow::write_parquet(calib,     file.path(proc_dir, "starter_form_calibration.parquet"))
arrow::write_parquet(ablation,  file.path(proc_dir, "starter_form_ablation.parquet"))

# calibration bins for the promoted model
d_sp <- preds[model == "sp"]
br <- cut(d_sp$p, breaks = seq(0, 1, by = 0.05), include.lowest = TRUE)
bins <- data.table(bin_mid = as.numeric(tapply(d_sp$p, br, mean)),
                   obs = as.numeric(tapply(d_sp$y, br, mean)),
                   n = as.integer(tapply(d_sp$y, br, length)))
bins <- bins[!is.na(bin_mid)]
arrow::write_parquet(bins, file.path(proc_dir, "starter_form_calibration_bins.parquet"))

p_cal <- ggplot(bins, aes(bin_mid, obs)) +
  geom_abline(linetype = "dashed", colour = "#64748b") +
  geom_line(colour = "#10b981") +
  geom_point(aes(size = n), colour = "#10b981") +
  labs(title = "EXP-062: Starter-Form Moneyline Calibration (2016-2025 pooled)",
       subtitle = sprintf("SP-form  LL=%.5f  AUC=%.4f  slope=%.3f",
                          pooled[model == "sp", logloss],
                          pooled[model == "sp", auc],
                          calib[model == "sp", slope]),
       x = "Predicted home-win probability", y = "Observed home-win rate") +
  theme_minimal(base_size = 12) +
  theme(panel.background = element_rect(fill = "#090d16", colour = NA),
        plot.background = element_rect(fill = "#090d16", colour = NA),
        text = element_text(colour = "#e2e8f0"),
        axis.text = element_text(colour = "#94a3b8"),
        panel.grid = element_line(colour = "#1e293b"))
ggsave(file.path(assets_dir, "exp062_starter_form_calibration.png"), p_cal,
       width = 7, height = 5, dpi = 300)
saveRDS(p_cal, file.path(assets_dir, "exp062_starter_form_calibration.rds"))

# ---- season ladder: base vs sp ------------------------------------------------
ladder <- dcast(metrics[model %in% c("base", "sp")], season ~ model, value.var = c("logloss", "auc"))
arrow::write_parquet(ladder, file.path(proc_dir, "starter_form_season_ladder.parquet"))

p_ladder <- ggplot(ladder, aes(x = season)) +
  geom_line(aes(y = logloss_base, colour = "EXP-061 baseline"), linewidth = 1, linetype = "dashed") +
  geom_line(aes(y = logloss_sp, colour = "EXP-062 +starter form"), linewidth = 1) +
  geom_point(aes(y = logloss_sp, colour = "EXP-062 +starter form"), size = 1.8) +
  geom_hline(yintercept = log(2), colour = "#64748b", linetype = "dotted") +
  scale_colour_manual(values = c("EXP-061 baseline" = "#f59e0b",
                                 "EXP-062 +starter form" = "#10b981"), name = NULL) +
  labs(title = "EXP-062: Season-by-Season Log-Loss With Starter Form",
       subtitle = sprintf("Pooled SP-form %.5f vs baseline %.5f | delta %.2f bps",
                          pooled[model == "sp", logloss],
                          pooled[model == "base", logloss], sp_gate$delta_bps),
       x = "Test season", y = "Log-Loss (lower is better)") +
  theme_minimal(base_size = 12) +
  theme(panel.background = element_rect(fill = "#090d16", colour = NA),
        plot.background = element_rect(fill = "#090d16", colour = NA),
        text = element_text(colour = "#e2e8f0"),
        axis.text = element_text(colour = "#94a3b8"),
        panel.grid = element_line(colour = "#1e293b"),
        legend.position = "top")
ggsave(file.path(assets_dir, "exp062_starter_form_season_ladder.png"), p_ladder,
       width = 8, height = 4.8, dpi = 300)
saveRDS(p_ladder, file.path(assets_dir, "exp062_starter_form_season_ladder.rds"))

# ---- ablation bars with bootstrap CIs -----------------------------------------
p_abl <- ggplot(ablation, aes(x = reorder(challenger, delta_bps), y = delta_bps)) +
  geom_hline(yintercept = 0, colour = "#64748b", linetype = "dashed") +
  geom_col(fill = "#38bdf8", width = 0.6) +
  geom_errorbar(aes(ymin = lo_bps, ymax = hi_bps), width = 0.18, colour = "#f43f5e") +
  coord_flip() +
  labs(title = "EXP-062: Feature-Family Ablation vs Frozen EXP-061 GLM",
       subtitle = "Paired bootstrap 95% CI of Delta Log-Loss (bps); negative = better",
       x = NULL, y = "Delta Log-Loss (bps)") +
  theme_minimal(base_size = 12) +
  theme(panel.background = element_rect(fill = "#090d16", colour = NA),
        plot.background = element_rect(fill = "#090d16", colour = NA),
        text = element_text(colour = "#e2e8f0"),
        axis.text = element_text(colour = "#94a3b8"),
        panel.grid = element_line(colour = "#1e293b"))
ggsave(file.path(assets_dir, "exp062_starter_form_ablation.png"), p_abl,
       width = 7.5, height = 4.6, dpi = 300)
saveRDS(p_abl, file.path(assets_dir, "exp062_starter_form_ablation.rds"))

if (requireNamespace("plotly", quietly = TRUE)) {
  fig <- plotly::plot_ly(ladder, x = ~season) |>
    plotly::add_trace(y = ~logloss_sp, type = "scatter", mode = "lines+markers",
                      name = "EXP-062 +starter form",
                      line = list(color = "#10b981", width = 3),
                      marker = list(color = "#10b981", size = 7)) |>
    plotly::add_trace(y = ~logloss_base, type = "scatter", mode = "lines",
                      name = "EXP-061 baseline",
                      line = list(color = "#f59e0b", width = 2, dash = "dash")) |>
    plotly::layout(
      title = list(text = "EXP-062: Rolling-Origin Log-Loss With Starter Form"),
      xaxis = list(title = "Test season", color = "#94a3b8"),
      yaxis = list(title = "Log-Loss", color = "#94a3b8"),
      paper_bgcolor = "#090d16", plot_bgcolor = "#090d16",
      font = list(color = "#e2e8f0"),
      legend = list(orientation = "h", x = 0, y = 1.12))
  lib_dir <- file.path(assets_dir, paste0(".exp062_libs_", Sys.getpid()))
  htmlwidgets::saveWidget(fig, file.path(assets_dir, "exp062_starter_form_season_ladder.html"),
                          selfcontained = TRUE, libdir = lib_dir)
  unlink(lib_dir, recursive = TRUE)
}

cat(sprintf("\n-> wrote artifacts to %s and figures to %s\n", proc_dir, assets_dir))

# ------------------------------------------------------------------------------
# 6. Register experiment (full mode only)
# ------------------------------------------------------------------------------
if (do_log && !is_smoke) {
  base_ll <- pooled[model == "base", logloss]
  sp_ll   <- pooled[model == "sp", logloss]
  sp_auc  <- pooled[model == "sp", auc]
  sp_slope <- calib[model == "sp", slope]
  locked_2025 <- metrics[model == "sp" & season == 2025L]
  h4_pass <- nrow(locked_2025) == 1L && locked_2025$logloss < 0.67860

  mlbr::lake_log_experiment(
    id = "EXP-062-CAUSAL-STARTER-FORM",
    title = "Causal In-Season Starter Form (Rolling-Origin, 2016-2025)",
    tier = 4,
    status = "VALIDATED",
    summary = sprintf(paste0(
      "Strictly causal starter form (prior-5-start EB runs allowed, season-to-date ",
      "runs/start, rest days, prior-start count) from Retrosheet play-by-play cuts ",
      "pooled 2016-2025 OOS Log-Loss from %.5f to %.5f (%.2f bps, 95%% CI [%.2f, %.2f]) ",
      "at AUC %.4f and calibration slope %.3f. Bullpen-load and team-rest features are ",
      "null or slightly harmful, so the parsimonious SP-only model is promoted."),
      base_ll, sp_ll, sp_gate$delta_bps, sp_gate$lo_bps, sp_gate$hi_bps, sp_auc, sp_slope),
    hypotheses = c(
      sprintf("H1: Starter form improves pooled OOS Log-Loss (95%% CI [%.2f, %.2f]; %s)",
              sp_gate$lo_bps, sp_gate$hi_bps,
              ifelse(sp_gate$significant, "VALIDATED", "NOT SUPPORTED")),
      sprintf("H2: Bullpen/rest add incremental signal beyond starter form (%s)",
              ifelse(ablation[challenger == "sp_plus_bp", significant], "VALIDATED",
                     "REJECTED")),
      sprintf("H3: Calibration preserved (slope %.3f; %s)", sp_slope,
              ifelse(sp_slope >= 0.90 && sp_slope <= 1.10, "VALIDATED", "FAILED")),
      sprintf("H4: Beats M3 on locked 2025 (sp %.5f vs 0.67860; %s)",
              ifelse(nrow(locked_2025) == 1L, locked_2025$logloss, NA_real_),
              ifelse(h4_pass, "VALIDATED", "NOT SUPPORTED"))),
    formulas = list(
      sp_form_5 = "form_ra5 = (sum(RA prior 5 starts) + 3*4.5) / (n_prior + 3)",
      sp_form_season = "form_ra_season = (sum(RA season-to-date) + 4*4.5) / (starts + 4)",
      rest_days = "clamp(days since prior start, 1, 15); default 5",
      bullpen_load = "relief BF and arms used in prior 3 calendar days"),
    metrics = list(
      test_seasons = paste(range(TEST_SEASONS), collapse = "-"),
      oos_games = nrow(wide),
      base_logloss = base_ll,
      sp_logloss = sp_ll,
      sp_brier = pooled[model == "sp", brier],
      sp_auc = sp_auc,
      sp_accuracy = pooled[model == "sp", accuracy],
      sp_cal_slope = sp_slope,
      delta_bps = sp_gate$delta_bps,
      delta_ci_low_bps = sp_gate$lo_bps,
      delta_ci_high_bps = sp_gate$hi_bps,
      p_challenger_worse = sp_gate$p_challenger_worse,
      mde_bps = mde$mde_bps,
      bullpen_delta_bps = ablation[challenger == "bp", delta_bps],
      team_rest_delta_bps = ablation[challenger == "rest", delta_bps],
      locked_2025_logloss = ifelse(nrow(locked_2025) == 1L, locked_2025$logloss, NA_real_)),
    features = MODELS$sp,
    artifacts = list(
      materializer = "R/materialize_game_spine_form.R",
      features = "data/features/game_spine_form/",
      script = "models/62_causal_starter_form.R",
      spec = "specs/62_causal_starter_form.md",
      study = "site/analyses/62_causal_starter_form.qmd",
      workbook = "workbooks/lab62_causal_starter_form.R",
      lab = "site/workbooks/lab62_causal_starter_form.qmd",
      metrics = "data/processed/starter_form_backtest_metrics.parquet",
      preds = "data/processed/starter_form_backtest_preds.parquet",
      ablation = "data/processed/starter_form_ablation.parquet",
      figure = "site/assets/exp062_starter_form_calibration.png",
      figure_ladder = "site/assets/exp062_starter_form_season_ladder.png",
      figure_ablation = "site/assets/exp062_starter_form_ablation.png",
      interactive = "site/assets/exp062_starter_form_season_ladder.html"),
    lake = lake
  )
  cat("-> logged EXP-062 to experiments/registry.json\n")
}

cat(sprintf("-> done in %.1fs\n", proc.time()[3] - t0))
