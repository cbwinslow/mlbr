#!/usr/bin/env Rscript
# audit_feature_screen_moneyline.R - which transforms, interactions and derived
# features improve the causal moneyline GLM? (AUD-064, read-only on the spine)
#
# Base model = EXP-062 "sp" GLM (33 spine features + 8 starter-form features), refit per
# rolling-origin fold. Every candidate is added alone; see mlbr::feature_screen().
#   screen seasons : 2012-2022 (choose candidates, BH q < 0.05, >= 60% seasons better)
#   confirm seasons: 2023-2024 (never used for choosing)
#   2025 is the locked fold of EXP-061/062 and is NOT touched here.
# Also writes the distribution diagnostics and an example of causal scaled columns.
#
# Usage: Rscript models/audit_feature_screen_moneyline.R [--smoke | --full] [--cores N]

suppressPackageStartupMessages({ library(mlbr); library(DBI); library(data.table); library(ggplot2) })

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- !("--full" %in% args)
cores <- if ("--cores" %in% args) as.integer(args[which(args == "--cores") + 1L]) else 12L
lake <- mlbr::default_lake()
out_dir <- if (is_smoke) file.path(tempdir(), "aud064_smoke") else file.path(lake, "data/processed")
fig_dir <- if (is_smoke) out_dir else file.path(lake, "models")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

SCREEN_SEASONS  <- if (is_smoke) 2020:2021 else 2012:2022
CONFIRM_SEASONS <- if (is_smoke) 2022L else 2023:2024
stopifnot(!2025L %in% c(SCREEN_SEASONS, CONFIRM_SEASONS))

BASE_FEATURES <- c(
  "home_prior_wpct", "away_prior_wpct", "home_prior_pyth", "away_prior_pyth",
  "home_wpct_eb", "away_wpct_eb", "home_rd_eb", "away_rd_eb",
  "home_rs_eb", "home_ra_eb", "away_rs_eb", "away_ra_eb",
  "home_prior_rs", "home_prior_ra", "away_prior_rs", "away_prior_ra",
  "home_sp_fip", "away_sp_fip", "park_pf", "temp_f", "wind_speed", "is_day",
  "elo_diff", "elo_p_home",
  "wpct_diff", "rd_diff", "rs_diff", "ra_diff",
  "prior_wpct_diff", "prior_pyth_diff", "prior_off_diff", "prior_def_diff",
  "sp_fip_diff",
  # EXP-062 promoted starter form
  "home_sp_form_ra5", "away_sp_form_ra5", "home_sp_form_ra_season", "away_sp_form_ra_season",
  "home_sp_rest_days", "away_sp_rest_days", "home_sp_starts_prior", "away_sp_starts_prior")

con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))
dat <- as.data.table(DBI::dbGetQuery(con, "
  SELECT s.*, f.* EXCLUDE (game_id, season)
  FROM v_game_spine_history s JOIN v_game_spine_form f USING (game_id)
  ORDER BY s.season, s.game_date, s.game_id"))
dat[, season := as.integer(season)]
cat(sprintf("-> %d games, seasons %d-%d\n", nrow(dat), min(dat$season), max(dat$season)))

# ---- Derived features: nonlinear baseball forms of inputs already in the spine ------
# (Linear combinations of base features are skipped: a GLM gains nothing from them.)
lg <- function(p) qlogis(pmin(pmax(p, 1e-3), 1 - 1e-3))
dat[, `:=`(
  # Log5 (Bill James): matchup odds = odds(home) / odds(away), i.e. a logit difference
  log5_wpct_eb    = lg(home_wpct_eb) - lg(away_wpct_eb),
  log5_prior_pyth = lg(home_prior_pyth) - lg(away_prior_pyth),
  # Pythagorean matchup: home scores ~ home RS x away RA; logit = 1.83 * log(Rh / Ra)
  pyth_matchup_eb    = 1.83 * (log(home_rs_eb) + log(away_ra_eb) - log(away_rs_eb) - log(home_ra_eb)),
  pyth_matchup_prior = 1.83 * (log(home_prior_rs) + log(away_prior_ra) - log(away_prior_rs) - log(home_prior_ra)),
  # Starter quality on a log (multiplicative) scale; the league FIP cancels within a game
  sp_fip_logratio = log(away_sp_fip) - log(home_sp_fip),
  sp_form_logratio = log(away_sp_form_ra5) - log(home_sp_form_ra5),
  # How far into the season (in-season EB rates get more reliable as this grows)
  season_progress = (home_prior_g + away_prior_g) / 2,
  # Run environment: hot weather in a hitter's park
  run_env = (park_pf - 1) + (temp_f - 70) / 100
)]
EXTRA <- c("log5_wpct_eb", "log5_prior_pyth", "pyth_matchup_eb", "pyth_matchup_prior",
           "sp_fip_logratio", "sp_form_logratio", "season_progress", "run_env")
INTERACT <- c("elo_diff", "wpct_diff", "rd_diff", "prior_pyth_diff", "sp_fip_diff", "park_pf",
              "temp_f", "wind_speed", "is_day", "season_progress",
              "home_sp_form_ra5", "away_sp_form_ra5", "home_sp_rest_days", "away_sp_rest_days")
bad <- names(which(vapply(dat[, c(BASE_FEATURES, EXTRA), with = FALSE], function(x) any(!is.finite(x)), logical(1))))
if (length(bad)) stop("Non-finite derived/base values: ", paste(bad, collapse = ", "))

# ---- Diagnostics ---------------------------------------------------------------------
diag <- as.data.table(feature_diagnostics(dat, c(BASE_FEATURES, EXTRA)))
print(diag[order(-abs(skew))][1:10, .(column, skew = round(skew, 2), suggest)])

# ---- Screen --------------------------------------------------------------------------
t0 <- proc.time()[3]
res <- feature_screen(dat, "home_win", BASE_FEATURES,
                      screen_seasons = SCREEN_SEASONS, confirm_seasons = CONFIRM_SEASONS,
                      transforms = c("sq", "cube", "log", "signed_log", "logit", "ns3"),
                      transform_features = if (is_smoke) BASE_FEATURES[1:6] else BASE_FEATURES,
                      interaction_features = if (is_smoke) INTERACT[1:4] else INTERACT,
                      extra_features = EXTRA, cores = cores)
cand <- as.data.table(res$candidates)
cat(sprintf("-> %d candidates in %.0fs | screen_pass=%d confirmed=%d\n", nrow(cand),
            proc.time()[3] - t0, sum(cand$screen_pass), sum(cand$confirmed, na.rm = TRUE)))
print(cand[1:15, .(candidate, kind, screen_delta_bps = round(screen_delta_bps, 2),
                   q = signif(screen_q_value, 2), share = round(screen_share_seasons_better, 2),
                   confirm_bps = round(confirm_delta_bps, 2), screen_pass, confirmed)])

# ---- Joint check: all confirmed candidates together vs base --------------------------
conf <- cand[confirmed == TRUE]
joint <- NULL
if (nrow(conf)) {
  build <- function(d, train) {
    cols <- list()
    for (i in seq_len(nrow(conf))) {
      r <- conf[i]
      cols[[r$candidate]] <- switch(r$kind,
        extra = d[[r$feature_a]],
        interaction = (d[[r$feature_a]] - mean(d[[r$feature_a]][train])) *
                      (d[[r$feature_b]] - mean(d[[r$feature_b]][train])),
        transform = mlbr:::.fs_transform(d[[r$feature_a]], train, r$transform))
    }
    do.call(cbind, cols)
  }
  joint <- rbindlist(lapply(c(SCREEN_SEASONS, CONFIRM_SEASONS), function(T) {
    tr <- dat$season < T; te <- dat$season == T
    Xb <- as.matrix(dat[, ..BASE_FEATURES]); y <- dat$home_win
    pb <- mlbr:::.fs_fit_predict(Xb, y, tr, te)
    pj <- mlbr:::.fs_fit_predict(cbind(Xb, build(dat, tr)), y, tr, te)
    data.table(season = T, n = sum(te), base_ll = mean(mlbr:::.fs_ll(y[te], pb)),
               joint_ll = mean(mlbr:::.fs_ll(y[te], pj)))
  }))
  joint[, delta_bps := 1e4 * (joint_ll - base_ll)]
  joint[, fold := fifelse(season %in% CONFIRM_SEASONS, "confirm", "screen")]
  print(joint[, .(n = sum(n), delta_bps = weighted.mean(delta_bps, n)), by = fold])
}

# ---- Example: causal scaled columns (separate columns; parameters from prior seasons) --
scaled_example <- as.data.table(feature_scale_expanding(
  dat[, .(game_id, season, elo_diff, sp_fip_diff, temp_f)], c("elo_diff", "sp_fip_diff", "temp_f")))

# ---- Write ---------------------------------------------------------------------------
arrow::write_parquet(cand, file.path(out_dir, "feature_screen_moneyline_candidates.parquet"))
arrow::write_parquet(as.data.table(res$by_season), file.path(out_dir, "feature_screen_moneyline_by_season.parquet"))
arrow::write_parquet(diag, file.path(out_dir, "feature_screen_moneyline_diagnostics.parquet"))
if (!is.null(joint)) arrow::write_parquet(joint, file.path(out_dir, "feature_screen_moneyline_joint.parquet"))
if (is_smoke) arrow::write_parquet(scaled_example, file.path(out_dir, "scaled_example.parquet"))

top <- head(cand[order(screen_delta_bps)], 25)
top[, candidate := factor(candidate, levels = rev(candidate))]
g <- ggplot(top, aes(x = screen_delta_bps, y = candidate, colour = kind)) +
  geom_vline(xintercept = 0, colour = "#1f2937") +
  geom_errorbar(aes(xmin = screen_ci_lo_bps, xmax = screen_ci_hi_bps), width = 0, orientation = "y") +
  geom_point(aes(shape = confirmed), size = 2.4) +
  scale_colour_manual(values = c(transform = "#38bdf8", interaction = "#10b981", extra = "#f59e0b")) +
  labs(title = "AUD-064: feature transform & interaction screen (moneyline GLM)",
       subtitle = sprintf("Out-of-sample log-loss change vs EXP-062 base; screen %d-%d, confirm %d-%d",
                          min(SCREEN_SEASONS), max(SCREEN_SEASONS), min(CONFIRM_SEASONS), max(CONFIRM_SEASONS)),
       x = "Delta log loss (bps, negative = better), 95% CI", y = NULL) +
  mlbr::theme_cyber()
plot_obj <- force(g)
ggsave(file.path(fig_dir, "aud064_feature_screen.png"), plot_obj, width = 10, height = 8, dpi = 300, bg = "#090d16")
saveRDS(plot_obj, file.path(fig_dir, "aud064_feature_screen.rds"))
arrow::write_parquet(top, file.path(fig_dir, "aud064_feature_screen.parquet"))
cat(sprintf("-> wrote outputs to %s (%s)\n", out_dir, if (is_smoke) "SMOKE" else "FULL"))
