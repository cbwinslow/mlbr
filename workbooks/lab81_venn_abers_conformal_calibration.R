# ==============================================================================
# Lab 81: Venn-Abers Conformal Calibration & Abstention on Sim-v4 (EXP-084)
# Companion to Study 81 (`site/analyses/81_venn_abers_conformal_calibration.qmd`)
# Strictly ADR-021 compliant: reads only aggregated Gold EXP-084 Parquets.
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(dplyr)
  library(arrow)
  library(ggplot2)
})

# ------------------------------------------------------------------------------
# 1. Load Aggregated Gold EXP-084 Calibration & Abstention Artifacts
# ------------------------------------------------------------------------------
lake <- mlbr::default_lake()
cal_tbl <- arrow::read_parquet(file.path(lake, "data/processed/exp084_venn_abers_calibration_2026.parquet"))
rel_tbl <- arrow::read_parquet(file.path(lake, "data/processed/exp084_venn_abers_reliability_bins.parquet"))
pol_tbl <- arrow::read_parquet(file.path(lake, "data/processed/exp084_venn_abers_abstention_2026.parquet"))

cat("=== 1. Locked 2026 Sim-v4 Calibration Benchmark (2,429 Games) ===\n")
print(cal_tbl)

# MENTOR CHECKPOINT 1:
# Even on exact same-generator 2026 H1 -> H2 V4_Full games, ADR-069 logistic
# temperature (LL=0.6817, ECE=0.0303) beat Venn-Abers (LL=0.6836, ECE=0.0392).
# Why do smooth 2-parameter logistic maps outperform non-parametric isotonic
# step functions on binary win-probability calibration?

cat("\n=== 2. 2026 KXMLBGAME Conformal Abstention & Shafer E-Value (ADR-021) ===\n")
print(pol_tbl)

# MENTOR CHECKPOINT 2:
# Venn-Abers abstention (p0 > mid+2%) cut maker losses from -3.27% to -0.75%,
# yet Shafer E_T stayed < 1.0 across every pre-game ML policy. What does E_T < 1
# tell us about pre-game KXMLBGAME efficiency vs. live in-game KXMLBKS (EXP-081)?

# ------------------------------------------------------------------------------
# 3. Live Demo of mlbr v0.4.5 Venn-Abers Engine-Version Guard
# ------------------------------------------------------------------------------
set.seed(84)
s_demo <- runif(300, 0.30, 0.70)
va_demo <- mlbr::mlbr_venn_abers_fit(s_demo, rbinom(300, 1, s_demo), engine_version = "c99-v4.0")
print(mlbr::mlbr_venn_abers_predict(va_demo, c(0.40, 0.50, 0.60),
                                    p_mkt = c(0.45, 0.50, 0.52),
                                    expected_engine_version = "c99-v4.0"))

# ------------------------------------------------------------------------------
# 4. Dark Cyber Visualization: Reliability Diagram with [p0, p1] Bands
# ------------------------------------------------------------------------------
p_lab81 <- ggplot(rel_tbl, aes(x = pred, y = obs, color = method)) +
  geom_abline(slope = 1, intercept = 0, color = "#94a3b8", linetype = "dashed") +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.012, orientation = "y", linewidth = 0.9) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.8) +
  scale_color_manual(values = c("C1_ADR069_Temp" = "#38bdf8", "C2_VennAbers_Raw" = "#10b981"), name = NULL) +
  labs(
    title = "Lab 81: 2026 Sim-v4 Reliability Curve & Venn-Abers [p0, p1] Bands",
    subtitle = "ADR-069 smooth temperature scaling achieves ECE = 0.0152 vs. Venn-Abers step noise",
    x = "Calibrated Win Probability", y = "Realized 2026 Win Rate"
  ) +
  theme_minimal() +
  theme(
    plot.background = element_rect(fill = "#090d16", color = NA),
    panel.background = element_rect(fill = "#111827", color = NA),
    panel.grid.major = element_line(color = "#1e293b"),
    panel.grid.minor = element_blank(),
    text = element_text(color = "#e2e8f0"),
    axis.text = element_text(color = "#94a3b8"),
    plot.title = element_text(color = "#38bdf8", face = "bold")
  )
print(p_lab81)

# MENTOR CHECKPOINT 3:
# Why did we add an `expected_engine_version` fail-fast guard to
# mlbr_venn_abers_predict() after our free-tier muse-ember-1.1-free audit?
