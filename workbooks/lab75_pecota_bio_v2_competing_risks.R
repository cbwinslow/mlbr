#!/usr/bin/env Rscript
# ==============================================================================
# Lab 75: PECOTA-Bio v2 — Competing-Risks Skill Cliffs & Velocity Slopes Lab
# Companion RStudio Work-Along to Study 75 (EXP-078 / ADR-077)
#
# Run from project root:
#   Rscript workbooks/lab75_pecota_bio_v2_competing_risks.R
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

cat("=== Lab 75: PECOTA-Bio v2 Competing Risks & Velocity Slopes ===\n")

lake <- mlbr::default_lake()
con  <- mlbr::lake_duckdb()
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")

# ------------------------------------------------------------------------------
# PART 1: DuckDB Start-by-Start OLS Fastball Velocity Slope (2025 Pitchers)
# ------------------------------------------------------------------------------
slope_sql <- "
WITH g AS (
  SELECT
    pitcher AS mlbam_id,
    game_pk,
    DATE_DIFF('day', MAKE_DATE(2025, 3, 25), MIN(game_date)) / 30.0 AS month_x,
    AVG(release_speed) FILTER (WHERE pitch_type IN ('FF','SI','FC')) AS g_v_ff
  FROM v_statcast_features
  WHERE game_year = 2025 AND game_type = 'R'
  GROUP BY 1, 2
  HAVING AVG(release_speed) FILTER (WHERE pitch_type IN ('FF','SI','FC')) IS NOT NULL
)
SELECT
  mlbam_id,
  COUNT(*) AS n_games,
  AVG(g_v_ff) AS mean_v_ff,
  REGR_SLOPE(g_v_ff, month_x) AS v_ff_slope_30d
FROM g
GROUP BY 1
HAVING COUNT(*) >= 10
"

slopes25 <- DBI::dbGetQuery(con, slope_sql) |> as_tibble()
cat(sprintf("-> 2025 Pitchers (>=10 FF games): %d | Median OLS slope: %+.3f mph/30d\n",
            nrow(slopes25), median(slopes25$v_ff_slope_30d, na.rm = TRUE)))

# ------------------------------------------------------------------------------
# MENTOR CHECKPOINT 1:
# Why does `REGR_SLOPE(g_v_ff, month_x)` capture late-season fatigue more
# faithfully than a simple season-mean fastball velocity?
# ------------------------------------------------------------------------------
cat(sprintf("   [Checkpoint 1] Share of pitchers with negative 2025 velo slope (< 0): %.1f%%\n",
            100 * mean(slopes25$v_ff_slope_30d < 0, na.rm = TRUE)))

# ------------------------------------------------------------------------------
# PART 2: Audit EXP-078 Competing-Risks Summary (S1 vs S2 Breakthrough)
# ------------------------------------------------------------------------------
sum_path <- file.path(lake, "data/processed/exp078_pecota_bio_v2_summary.parquet")
p_path   <- file.path(lake, "data/processed/exp078_pecota_bio_v2_pitcher_oos_2026.parquet")
stopifnot(file.exists(sum_path), file.exists(p_path))

exp78_sum <- arrow::read_parquet(sum_path)
p_oos     <- arrow::read_parquet(p_path)

cat("\n-> Locked 2026 OOS Competing-Risks & ISO Bridge Summary:\n")
print(
  exp78_sum |>
    filter(model %in% c("M1_BioTraj", "M1_Bio_ISO")) |>
    select(cohort, task, model, metric, m0_val, model_val, delta, ci_lo, ci_hi, p_improve, pass_gate),
  n = 20
)

# ------------------------------------------------------------------------------
# MENTOR CHECKPOINT 2:
# Compare Pitcher S1 (Workload/IL Collapse) vs Pitcher S2 (Healthy Skill Cliff).
# Why did M1_BioTraj crush S2 (-114 bps LL, p=0.998; +3.41 AUC, p=1.000) while
# S1 remained statistically indistinguishable from M0?
# ------------------------------------------------------------------------------
s2_ll <- exp78_sum |> filter(cohort == "Pitcher", grepl("^S2", task), model == "M1_BioTraj", metric == "logloss")
cat(sprintf("   [Checkpoint 2] Pitcher S2 LogLoss delta: %+.1f bps [95%% CI: %+.1f, %+.1f], p=%.3f\n",
            10000 * s2_ll$delta, 10000 * s2_ll$ci_lo, 10000 * s2_ll$ci_hi, s2_ll$p_improve))

# ------------------------------------------------------------------------------
# PART 3: Render Dark Cyber Diagnostic Calibration Plot for Pitcher S2
# ------------------------------------------------------------------------------
cal_df <- p_oos |>
  mutate(decile = ntile(p_S2_M1, 5)) |>
  group_by(decile) |>
  summarise(
    pred_s2 = mean(p_S2_M1, na.rm = TRUE),
    actual_s2 = mean(state == "S2", na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

p_lab75 <- ggplot(cal_df, aes(x = pred_s2, y = actual_s2)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#f59e0b", linewidth = 0.8) +
  geom_line(color = "#38bdf8", linewidth = 1.2) +
  geom_point(color = "#10b981", size = 3.5) +
  labs(
    title = "Lab 75 Calibration: Locked 2026 OOS Pitcher S2 (Healthy Skill Cliff)",
    subtitle = "Pure Biomechanical Trajectories (M1_BioTraj) across Risk Quintiles (AUC = 0.755)",
    x = "Mean Predicted S2 Probability (M1_BioTraj)",
    y = "Realized 2026 S2 Skill-Cliff Rate"
  ) +
  mlbr::theme_cyber() +
  theme(
    plot.background  = element_rect(fill = "#090d16", color = NA),
    panel.background = element_rect(fill = "#111827", color = NA)
  )

out_png <- file.path(tempdir(), "lab75_s2_calibration.png")
ggsave(out_png, plot = p_lab75, width = 9, height = 5.2, dpi = 300, bg = "#090d16")
cat("-> Saved student Dark Cyber calibration PNG:", out_png, "\n")

# ------------------------------------------------------------------------------
# MENTOR CHECKPOINT 3:
# Inspect the top 5 S2 pitchers flagged by M1_BioTraj (e.g., José Alvarado,
# Bennett Sousa, Garrett Cleavinger). Notice how negative velocity troughs and
# mid-season pitch-mix JSD shifts warn of next-season K-BB% drops.
# ------------------------------------------------------------------------------
print(
  p_oos |>
    mutate(s2_bump = p_S2_M1 - p_S2_M0, dkbb = k_bb_next - k_bb_pct) |>
    filter(state == "S2") |>
    arrange(desc(s2_bump)) |>
    select(player_name, age, v_ff_slope_30d, v_ff_last5_diff, pitch_mix_jsd, dkbb, p_S2_M0, p_S2_M1) |>
    head(6)
)

cat("=== Lab 75 Complete ===\n")
