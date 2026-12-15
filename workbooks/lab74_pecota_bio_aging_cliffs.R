#!/usr/bin/env Rscript
# ==============================================================================
# Lab 74: PECOTA-Bio — Biomechanics-Conditioned Aging & Performance-Cliff Lab
# Companion RStudio Work-Along to Study 74 (EXP-077 / ADR-076)
#
# Run from project root:
#   Rscript workbooks/lab74_pecota_bio_aging_cliffs.R
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

cat("=== Lab 74: PECOTA-Bio Biomechanics Aging & Performance Cliffs ===\n")

lake <- mlbr::default_lake()
con  <- mlbr::lake_duckdb()
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")

# ------------------------------------------------------------------------------
# PART 1: Zero-Copy DuckDB Survivorship-Controlled Query (2025 -> 2026 Pitchers)
# ------------------------------------------------------------------------------
# Notice the LEFT JOIN from 2025 -> 2026: pitchers with 0 BF in 2026 are NEVER
# dropped. Dropping them creates classic survivorship bias (Fair 2008).
bio_sql <- "
WITH p25 AS (
  SELECT
    sf.pitcher AS mlbam_id,
    COUNT(*) FILTER (WHERE sf.events IS NOT NULL AND sf.events != 'truncated_pa') AS bf_25,
    AVG(sf.release_speed) FILTER (WHERE sf.pitch_type IN ('FF','SI','FC')) AS v_ff_25,
    AVG(sb.arm_angle) AS arm_angle_25
  FROM v_statcast_features sf
  LEFT JOIN v_statcast_biomechanics sb
    ON sf.game_pk = sb.game_pk
   AND sf.at_bat_number = sb.at_bat_number
   AND sf.pitch_number = sb.pitch_number
   AND sf.game_year = sb.game_year
  WHERE sf.game_year = 2025 AND sf.game_type = 'R'
  GROUP BY 1
  HAVING COUNT(*) FILTER (WHERE sf.events IS NOT NULL AND sf.events != 'truncated_pa') >= 100
),
p26 AS (
  SELECT
    pitcher AS mlbam_id,
    COUNT(*) FILTER (WHERE events IS NOT NULL AND events != 'truncated_pa') AS bf_26
  FROM v_statcast_features
  WHERE game_year = 2026 AND game_type = 'R'
  GROUP BY 1
)
SELECT
  p25.mlbam_id,
  p25.bf_25,
  COALESCE(p26.bf_26, 0) AS bf_26,
  p25.v_ff_25,
  p25.arm_angle_25,
  CASE WHEN COALESCE(p26.bf_26, 0) <= 0.50 * p25.bf_25 THEN 1 ELSE 0 END AS workload_collapse
FROM p25
LEFT JOIN p26 ON p25.mlbam_id = p26.mlbam_id
WHERE p25.v_ff_25 IS NOT NULL
"

p_surv_check <- DBI::dbGetQuery(con, bio_sql) |> as_tibble()
cat(sprintf("-> 2025 Qualifying Pitchers (BF >= 100): %d | 2026 Lost/Collapsed (<=50%% BF): %d (%.1f%%)\n",
            nrow(p_surv_check), sum(p_surv_check$workload_collapse),
            100 * mean(p_surv_check$workload_collapse)))

# ------------------------------------------------------------------------------
# MENTOR CHECKPOINT 1:
# Why would changing `LEFT JOIN p26` to `INNER JOIN p26` bias your aging curve?
# Verify: how many 2025 qualifying pitchers threw 0 batters faced in 2026?
# ------------------------------------------------------------------------------
n_zero_bf <- sum(p_surv_check$bf_26 == 0)
cat(sprintf("   [Checkpoint 1] Pitchers with BF_2025 >= 100 and BF_2026 == 0: %d\n", n_zero_bf))

# ------------------------------------------------------------------------------
# PART 2: Audit Gold EXP-077 OOS Summary & Pre-Registered Gate
# ------------------------------------------------------------------------------
sum_path <- file.path(lake, "data/processed/exp077_pecota_bio_summary.parquet")
p_oos_path <- file.path(lake, "data/processed/exp077_pecota_bio_pitcher_oos_2026.parquet")
b_oos_path <- file.path(lake, "data/processed/exp077_pecota_bio_hitter_oos_2026.parquet")
stopifnot(file.exists(sum_path), file.exists(p_oos_path), file.exists(b_oos_path))

exp77_sum <- arrow::read_parquet(sum_path)
p_oos     <- arrow::read_parquet(p_oos_path)
b_oos     <- arrow::read_parquet(b_oos_path)

cat("\n-> Locked 2026 OOS Model Ladder (M3 vs M0):\n")
print(
  exp77_sum |>
    filter(model %in% c("M1", "M3"), metric %in% c("rmse", "logloss")) |>
    select(cohort, task, model, metric, m0_val, model_val, delta, ci_lo, ci_hi, p_improve, pass_gate),
  n = 20
)

# ------------------------------------------------------------------------------
# MENTOR CHECKPOINT 2:
# Inspect Hitter ISO (t+1) M3 vs M0 and Pitcher K-BB% M3 vs M0.
# Why did Hitter ISO clear the 95% clustered CI while Pitcher K-BB% spanned zero?
# Hint: compare `abs(delta)` against `mde_80` (2.8 * SE_boot).
# ------------------------------------------------------------------------------
iso_row <- exp77_sum |> filter(cohort == "Hitter", task == "ISO (t+1)", model == "M3", metric == "rmse")
cat(sprintf("   [Checkpoint 2] Hitter ISO M3: delta=%+.4f (95%% CI [%+.4f, %+.4f], p=%.3f, pass=%s)\n",
            iso_row$delta, iso_row$ci_lo, iso_row$ci_hi, iso_row$p_improve, iso_row$pass_gate))

# ------------------------------------------------------------------------------
# PART 3: Reload Saved Dark Cyber Diagnostic & Render Student Summary Chart
# ------------------------------------------------------------------------------
diag_df <- p_oos |>
  mutate(velo_tier = ntile(v_ff, 4)) |>
  group_by(velo_tier) |>
  summarise(
    mean_velo = mean(v_ff, na.rm = TRUE),
    actual_cliff = mean(cliff_event, na.rm = TRUE),
    pred_M3 = mean(pred_cliff_M3, na.rm = TRUE),
    n = n(),
    .groups = "drop"
  )

p_lab74 <- ggplot(diag_df, aes(x = mean_velo)) +
  geom_col(aes(y = actual_cliff), fill = "#38bdf8", alpha = 0.65, width = 1.1) +
  geom_line(aes(y = pred_M3), color = "#10b981", linewidth = 1.2) +
  geom_point(aes(y = pred_M3), color = "#f59e0b", size = 3.2) +
  labs(
    title = "Lab 74 Diagnostic: 2026 Pitcher Cliff Rate vs. 2025 Fastball Velocity Quartile",
    subtitle = "Bars = Actual 2026 Cliff Rate | Line = Locked OOS PECOTA-Bio (M3) Mean Prediction",
    x = "2025 Fastball Velocity Quartile Mean (mph)",
    y = "2026 Cliff Probability"
  ) +
  mlbr::theme_cyber() +
  theme(
    plot.background  = element_rect(fill = "#090d16", color = NA),
    panel.background = element_rect(fill = "#111827", color = NA)
  )

out_png <- file.path(tempdir(), "lab74_diagnostic_velo_cliff.png")
ggsave(out_png, plot = p_lab74, width = 9, height = 5.2, dpi = 300, bg = "#090d16")
cat("-> Saved student Dark Cyber diagnostic PNG:", out_png, "\n")

# ------------------------------------------------------------------------------
# MENTOR CHECKPOINT 3:
# Inspect the top 5 hitters where M3 assigned much higher cliff risk than M0.
# What physical trait do Jacob Wilson, Victor Scott, and Nick Allen share?
# ------------------------------------------------------------------------------
top_b_warn <- b_oos |>
  mutate(risk_bump = pred_cliff_M3 - pred_cliff_M0) |>
  filter(cliff_event == 1) |>
  arrange(desc(risk_bump)) |>
  select(player_name, age, pa, pa_next, bat_speed, blast_rate, pred_cliff_M0, pred_cliff_M3, risk_bump) |>
  head(5)
print(top_b_warn)

cat("=== Lab 74 Complete ===\n")
