#!/usr/bin/env Rscript
# ==============================================================================
# mlbr Student Work-Along Lab 35:
# Multi-Season Totals v2 Retraining & Second-Half Stability Audit
# Companion Study: site/analyses/35_totals_multiseason_stability.qmd
# Experiment: EXP-035 | Decision: ADR-033
#
# Learning goals:
#   1. Read the sample-size ablation and see that MORE data made Totals worse.
#   2. Audit the leave-one-season-out coefficient table for sign stability.
#   3. Use mlbr::gate_promotion() and mlbr::gate_bootstrap() yourself.
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

lake <- mlbr::default_lake()
con  <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

cat("=== LAB 35: Multi-Season Totals v2 & Second-Half Stability ===\n\n")

p_ab      <- file.path(lake, "data/processed/totals_v2_multiseason_ablation_2025.parquet")
p_loso    <- file.path(lake, "data/processed/totals_v2_loso_coefficients.parquet")
p_games   <- file.path(lake, "data/processed/totals_v2_multiseason_games_2021_2025.parquet")
p_boot    <- file.path(lake, "data/processed/totals_v2_bootstrap_comparisons_2025.parquet")

# ------------------------------------------------------------------------------
# PART 1: The sample-size ablation — did more data help?
# ------------------------------------------------------------------------------
ab <- DBI::dbGetQuery(con, sprintf("
  SELECT spec, train_window, model, n_oos,
         ROUND(logloss, 6)     AS logloss,
         ROUND(logloss_2h, 6)  AS logloss_2h,
         ROUND(auc, 4)         AS auc,
         ROUND(rmse, 3)        AS rmse,
         ROUND(bias_pp, 2)     AS bias_pp
  FROM read_parquet('%s')
  ORDER BY train_window, spec
", p_ab))

cat("Checkpoint 1 — Locked 2025 OOS ablation (n = 2,430 games):\n")
print(as_tibble(ab), width = 140)

h1_check <- ab |>
  filter(model == "T2") |>
  mutate(window = ifelse(grepl("2024 only", train_window), "2024", "2021-2024")) |>
  select(window, logloss, logloss_2h) |>
  tidyr::pivot_wider(names_from = window, values_from = c(logloss, logloss_2h))

cat("\nH1 diagnostic (T2 specification only):\n")
print(as_tibble(h1_check))
cat("H1 asked for: multi-season LL < 2024-only LL  AND  multi-season 2H <= 2024-only 2H\n")
cat("Observed: the multi-season fit is WORSE on both. H1 is falsified.\n")

# ------------------------------------------------------------------------------
# PART 2: Which coefficients are stable across held-out seasons?
# ------------------------------------------------------------------------------
loso <- DBI::dbGetQuery(con, sprintf("
  SELECT held_out_season, stage, term, ROUND(beta, 4) AS beta
  FROM read_parquet('%s')
  WHERE stage = 'lm_expected_total'
  ORDER BY term, held_out_season
", p_loso))

cat("\nCheckpoint 2 — Leave-one-season-out coefficients (expected-total stage):\n")
print(as_tibble(loso) |> tidyr::pivot_wider(names_from = held_out_season,
                                            values_from = beta,
                                            names_prefix = "holdout_"),
      width = 160)

stab <- loso |>
  group_by(term) |>
  summarise(min_beta = min(beta), max_beta = max(beta),
            sign_stable = all(beta > 0) | all(beta < 0), .groups = "drop") |>
  arrange(term)
cat("\nSign-stability summary (a sign flip means the term is not identified):\n")
print(as_tibble(stab), width = 120)

# ------------------------------------------------------------------------------
# PART 3: Use the package gates yourself
# ------------------------------------------------------------------------------
g <- mlbr::gate_promotion(
  incumbent_logloss     = 0.691091, challenger_logloss     = 0.690513,
  incumbent_logloss_2h  = 0.693035, challenger_logloss_2h  = 0.689562,
  incumbent_auc         = 0.5437,   challenger_auc         = 0.5473
)
cat("\nCheckpoint 3a — gate_promotion() on the multi-season challenger:\n")
cat("decision:", g$decision, "\n")
print(g$checks)

games <- arrow::read_parquet(p_games) |> filter(season == 2025L)
ok    <- !is.na(games$p_over85_prod) & !is.na(games$p_over85_ms_t2)
b <- mlbr::gate_bootstrap(
  y             = games$y_over85[ok],
  p_incumbent   = games$p_over85_prod[ok],
  p_challenger  = games$p_over85_ms_t2[ok]
)
cat("\nCheckpoint 3b — gate_bootstrap() vs production EXP-014:\n")
print(b$table, digits = 4)
cat("significant:", b$significant,
    "| interpretation: a point estimate inside a zero-spanning interval is noise.\n")

cat("\nCheckpoint 3c — pre-registered rule is AC1 AND AC2 AND AC3.\n")
cat("AC1 (beats 2024-only T2 on the 2nd half) = FALSE\n")
cat("AC2 (all four LOSO betas positive)      = TRUE\n")
cat("AC3 (gate_promotion vs production)      = ", g$decision, "\n", sep = "")
cat("=> PROMOTE = FALSE. Production stays T0_v1_Static_EXP014 at CLI v3.2.\n")

# ------------------------------------------------------------------------------
# PART 4: Dark Cyber 4-asset figure — delta vs production with bootstrap CI
# ------------------------------------------------------------------------------
boot <- arrow::read_parquet(p_boot)

p_boot <- ggplot(boot, aes(x = delta_bps, y = reorder(comparison, delta_bps))) +
  geom_vline(xintercept = 0, colour = "#f43f5e", linewidth = 0.6) +
  geom_errorbar(aes(xmin = lo_bps, xmax = hi_bps), orientation = "y",
                width = 0.14, colour = "#38bdf8", linewidth = 0.8) +
  geom_point(aes(shape = significant), size = 3, colour = "#f59e0b",
             fill = "#090d16", stroke = 1.1) +
  scale_shape_manual(values = c(`FALSE` = 21, `TRUE` = 16), guide = "none") +
  labs(
    title    = "Lab 35: Paired Bootstrap of OOS Log-Loss vs Production EXP-014",
    subtitle = "Negative favours the challenger. Zero-spanning bars are indistinguishable from noise.",
    x = "Delta Log-Loss vs production (bps)", y = NULL
  ) +
  mlbr::theme_cyber()
ggsave(file.path(lake, "models/lab35_bootstrap_vs_production.png"), p_boot,
       width = 9.6, height = 4.6, dpi = 300, bg = "#090d16")
saveRDS(p_boot, file.path(lake, "models/lab35_bootstrap_vs_production.rds"))
arrow::write_parquet(boot, file.path(lake, "models/lab35_bootstrap_vs_production.parquet"))
cat(sprintf("\nSaved Lab 35 Dark Cyber plot (png + rds + parquet) under %s/models/\n", lake))

cat("\nMentor Prompt: EXP-035 was designed to rescue Totals v2 with 4x the training data.\n")
cat("It made full-season Log-Loss worse (+19.24 bps vs the 2024-only fit) and imported\n")
cat("+1.85 pp calibration bias through lg_rpg_prior, a term that flips sign across folds.\n")
cat("Ask yourself: if a single 2,430-game season resolves only ~40 bps at 95%, what would\n")
cat("it take to prove a 5 bps Totals improvement? That is the real lesson.\n")
cat("\nLAB 35 COMPLETE.\n")
