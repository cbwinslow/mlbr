#!/usr/bin/env Rscript
# ==============================================================================
# mlbr Student Work-Along Lab 33:
# Unified Daily Slate CLI v3.1 & Full-Stack v2/v3 Marginal SGP Copula Refresh
# Companion Study: site/analyses/33_unified_slate_v31_sgp_copula_v2.qmd
# Experiment: EXP-033 | Decision: ADR-031
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
})

lake <- mlbr::default_lake()
con  <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

cat("=== LAB 33: Sklar's Theorem Separation & Unified Daily Slate v3.1 ===\n\n")

# ------------------------------------------------------------------------------
# PART 1: First-Principles 16-Point Gauss-Legendre Plackett 2D Gaussian Copula
# ------------------------------------------------------------------------------
# By Sklar's Theorem, the joint hit probability of two correlated binary events
# (Y1, Y2) with univariate marginals (p1, p2) and latent Gaussian correlation rho is:
#   P(Y1 = 1, Y2 = 1) = Phi_2(Phi^-1(p1), Phi^-1(p2); rho)
#                     = p1 * p2 + integral_0^rho phi_2(z1, z2; r) dr
GL16_NODES <- c(
  -0.9894009349916499, -0.9445750230732326, -0.8656312023878318, -0.7554044083550030,
  -0.6178762444026438, -0.4580167776572274, -0.2816035507792589, -0.0950125098376374,
   0.0950125098376374,  0.2816035507792589,  0.4580167776572274,  0.6178762444026438,
   0.7554044083550030,  0.8656312023878318,  0.9445750230732326,  0.9894009349916499
)
GL16_WEIGHTS <- c(
  0.0271524594117541, 0.0622535239386479, 0.0951585116824928, 0.1246289712555339,
  0.1495959888165767, 0.1691565193950025, 0.1826034150449236, 0.1894506104550685,
  0.1894506104550685, 0.1826034150449236, 0.1691565193950025, 0.1495959888165767,
  0.1246289712555339, 0.0951585116824928, 0.0622535239386479, 0.0271524594117541
)

gauss_copula_2d <- function(u, v, rho) {
  u <- pmin(pmax(u, 1e-7), 1 - 1e-7); v <- pmin(pmax(v, 1e-7), 1 - 1e-7)
  if (abs(rho) < 1e-9) return(u * v)
  z1 <- qnorm(u); z2 <- qnorm(v)
  r_pts <- 0.5 * rho * (GL16_NODES + 1.0); w_pts <- 0.5 * rho * GL16_WEIGHTS
  acc <- numeric(length(u)); inv_2pi <- 1.0 / (2.0 * pi)
  for (k in seq_along(r_pts)) {
    rk <- r_pts[k]; omr2 <- 1.0 - rk * rk
    acc <- acc + w_pts[k] * (inv_2pi / sqrt(omr2)) * exp(-(z1^2 - 2 * rk * z1 * z2 + z2^2) / (2 * omr2))
  }
  pmin(pmax(u * v + acc, pmax(0, u + v - 1)), pmin(u, v))
}

# CHECKPOINT 1: Compare Naive Independence vs. Copula for Judge 1+ HR + NYY ML
p_hr_judge <- 0.451
p_nyy_ml   <- 0.541
rho_hr_ml  <- 0.228
p_indep    <- p_hr_judge * p_nyy_ml
p_copula   <- gauss_copula_2d(p_hr_judge, p_nyy_ml, rho_hr_ml)
cat(sprintf("Checkpoint 1 — Aaron Judge 1+ HR (45.1%%) & NYY ML (54.1%%) | rho = +0.228:\n"))
cat(sprintf("  Naive Independence: %.2f%% (+%.0f) | Gaussian Copula: %.2f%% (+%.0f) | Correlation Lift: %+.2f pp\n\n",
            100 * p_indep, 100 * (1 - p_indep) / p_indep,
            100 * p_copula, 100 * (1 - p_copula) / p_copula,
            100 * (p_copula - p_indep)))

# ------------------------------------------------------------------------------
# PART 2: Inspect Locked 2025 OOS Gold SGP Ablation via DuckDB SQL
# ------------------------------------------------------------------------------
p_ab33 <- file.path(lake, "data/processed/sgp_copula_v2_ablation_2025.parquet")
ab33 <- DBI::dbGetQuery(con, sprintf("
  SELECT
    sgp_id, sgp_label, n_oos_2025,
    ROUND(rho_gauss_2024, 3) AS rho_2024,
    ROUND(rho_diag_2025, 3)  AS rho_2025,
    MAX(CASE WHEN model = 'M1_v1_Copula'  THEN joint_4cell_nll END) AS nll4_v1,
    MAX(CASE WHEN model = 'M3_v23_Copula' THEN joint_4cell_nll END) AS nll4_v23,
    ROUND(10000.0 * (
      MAX(CASE WHEN model = 'M3_v23_Copula' THEN joint_4cell_nll END) -
      MAX(CASE WHEN model = 'M1_v1_Copula'  THEN joint_4cell_nll END)
    ), 2) AS delta_nll4_bps,
    ROUND(10000.0 * (
      MAX(CASE WHEN model = 'M3_v23_Copula' THEN parlay_logloss END) -
      MAX(CASE WHEN model = 'M1_v1_Copula'  THEN parlay_logloss END)
    ), 2) AS delta_ll_bps
  FROM read_parquet('%s')
  GROUP BY sgp_id, sgp_label, n_oos_2025, rho_gauss_2024, rho_diag_2025
  ORDER BY delta_nll4_bps ASC
", p_ab33))

cat("Checkpoint 2 — Locked 2025 OOS SGP Ablation (v1 Copula vs. v2/v3 Copula, Frozen rho_2024):\n")
print(as_tibble(ab33), width = 140)

# ------------------------------------------------------------------------------
# PART 3: Dark Cyber Visualization — Dependence Invariance (rho_2024 vs rho_2025)
# ------------------------------------------------------------------------------
p_rho <- ggplot(ab33, aes(x = rho_2024, y = rho_2025, label = sgp_label)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.6) +
  geom_point(color = "#38bdf8", size = 3.8) +
  geom_text(vjust = -0.9, size = 3.1, color = "#e2e8f0") +
  coord_cartesian(xlim = c(-0.35, 0.95), ylim = c(-0.35, 0.95)) +
  labs(
    title    = "Lab 33: Sklar's Theorem Dependence Invariance (2024 MLE vs. 2025 Diagnostic)",
    subtitle = "Points on the 45-degree diagonal confirm zero structural copula drift across seasons",
    x = "Frozen 2024 MLE Correlation (rho_2024)",
    y = "Diagnostic 2025 Empirical Correlation (rho_2025)"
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

out_png <- file.path(lake, "models/lab33_rho_invariance_check.png")
ggsave(out_png, p_rho, width = 9.2, height = 5.4, dpi = 220, bg = "#090d16")
cat(sprintf("\nCheckpoint 3 — Saved Lab 33 Dark Cyber plot: %s\n", out_png))
cat("Mentor Prompt: Why did SGP1_HomeML_F5Home improve Parlay Log-Loss (-3.97 bps) yet regress\n")
cat("on 4-Cell Joint NLL (+17.6 bps)? Hint: inspect the generation of both legs at rho = +0.839!\n")
cat("\nLAB 33 COMPLETE.\n")
