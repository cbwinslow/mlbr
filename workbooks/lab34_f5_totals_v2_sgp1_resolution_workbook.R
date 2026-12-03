#!/usr/bin/env Rscript
# ==============================================================================
# mlbr Student Work-Along Lab 34:
# F5 Home Win v2, Full-Game Totals v2 & SGP1 Mixed-Generation Resolution
# Companion Study: site/analyses/34_f5_totals_v2_sgp1_resolution.qmd
# Experiment: EXP-034 | Decision: ADR-032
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

cat("=== LAB 34: F5 Home Win v2 & SGP1 Matched-Generation Resolution ===\n\n")

# ------------------------------------------------------------------------------
# PART 1: Inspect EXP-034 Gold Ablation Tables via DuckDB SQL
# ------------------------------------------------------------------------------
p_ab34  <- file.path(lake, "data/processed/f5_totals_v2_ablation_2025.parquet")
p_sgp1  <- file.path(lake, "data/processed/sgp1_matched_gen_resolution_2025.parquet")
p_slate <- file.path(lake, "data/processed/slate_v2_f5_totals_2025.parquet")

ab34 <- DBI::dbGetQuery(con, sprintf("
  SELECT market, model, n_oos,
         ROUND(logloss, 5) AS logloss,
         ROUND(brier, 5)   AS brier,
         ROUND(auc, 4)     AS auc,
         ROUND(logloss_2h, 5) AS ll_2h,
         ROUND(bias_pp, 2) AS bias_pp
  FROM read_parquet('%s')
", p_ab34))

cat("Checkpoint 1 — Locked 2025 OOS F5 Home Win & Over 8.5 Totals Ablation:\n")
print(as_tibble(ab34), width = 140)

sgp1 <- DBI::dbGetQuery(con, sprintf("
  SELECT config, n_oos, ROUND(rho_2024, 3) AS rho,
         ROUND(parlay_logloss, 5)  AS parlay_ll,
         ROUND(joint_4cell_nll, 5) AS nll4,
         ROUND(delta_nll4_vs_v1_bps, 2) AS delta_nll4_bps,
         ROUND(cal_bias_pp, 2) AS bias_pp
  FROM read_parquet('%s')
", p_sgp1))

cat("\nCheckpoint 2 — SGP1_HomeML_F5Home Mixed-Generation Pinch Resolution:\n")
print(as_tibble(sgp1), width = 140)

# ------------------------------------------------------------------------------
# PART 2: Inspect Largest F5 Probability Shifts (v2 vs v1) on 2025 OOS
# ------------------------------------------------------------------------------
shifts <- DBI::dbGetQuery(con, sprintf("
  SELECT game_date, away_team || '@' || home_team AS matchup,
         ROUND(rd_diff_inf, 2) AS rd_diff,
         ROUND(100 * p_f5_v1, 1) AS f5_v1_pct,
         ROUND(100 * p_f5_v2, 1) AS f5_v2_pct,
         ROUND(100 * (p_f5_v2 - p_f5_v1), 2) AS shift_pp
  FROM read_parquet('%s')
  ORDER BY ABS(p_f5_v2 - p_f5_v1) DESC
  LIMIT 10
", p_slate))

cat("\nTop 10 Largest Dynamic In-Season F5 Probability Shifts (2025 OOS):\n")
print(as_tibble(shifts), width = 120)

# ------------------------------------------------------------------------------
# PART 3: Dark Cyber Diagnostic Plot — F5 v2 Shift vs. Causal Team RD Diff
# ------------------------------------------------------------------------------
sl_df <- arrow::read_parquet(p_slate) |>
  mutate(shift_pp = 100 * (p_f5_v2 - p_f5_v1))

p_shift <- ggplot(sl_df, aes(x = rd_diff_inf, y = shift_pp)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#94a3b8") +
  geom_point(alpha = 0.35, color = "#10b981", size = 1.6) +
  labs(
    title    = "Lab 34: Dynamic In-Season Team RD Shift on F5 Home Win Probability (2025 OOS)",
    subtitle = "Strictly causal rd_diff_inf (d < t) drives smooth, bounded F5 probability updates",
    x = "Causal In-Season Team Run Differential Advantage (Home - Away, Runs/Game)",
    y = "F5 Home Win Probability Shift (v2 - v1, percentage points)"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.background  = element_rect(fill = "#090d16", color = NA),
    panel.background = element_rect(fill = "#111827", color = NA),
    panel.grid.major = element_line(color = "#1e293b", linewidth = 0.4),
    panel.grid.minor = element_blank(),
    text             = element_text(color = "#e2e8f0"),
    axis.text        = element_text(color = "#cbd5e1"),
    plot.title       = element_text(color = "#38bdf8", face = "bold"),
    plot.subtitle    = element_text(color = "#94a3b8")
  )

out_png <- file.path(lake, "models/lab34_f5_rd_shift_curve.png")
ggsave(out_png, p_shift, width = 9.2, height = 5.4, dpi = 220, bg = "#090d16")
saveRDS(p_shift, file.path(lake, "models/lab34_f5_rd_shift_curve.rds"))
arrow::write_parquet(sl_df |> dplyr::select(game_id, game_date, rd_diff_inf, p_f5_v1, p_f5_v2, shift_pp),
                     file.path(lake, "models/lab34_f5_rd_shift_curve.parquet"))
cat(sprintf("\nCheckpoint 3 — Saved Lab 34 Dark Cyber plot (png + rds + parquet): %s\n", out_png))
cat("Mentor Prompt: T2_v2_Plus_CausalRPG had a slightly lower 2025 OOS Log-Loss\n")
cat("(0.690473 vs 0.691091) yet we retained T0_v1_Static_EXP014 for Over 8.5 production.\n")
cat("Why? Inspect its 2nd-Half Log-Loss (0.693035 -> 0.693501): the gain is early-season only.\n")
cat("The amended SPEC-34 gate requires the 2024 AIC screen AND an OOS LL win with no\n")
cat("2nd-Half degradation. This is stability screening, not test-window peeking.\n")
cat("\nLAB 34 COMPLETE.\n")
