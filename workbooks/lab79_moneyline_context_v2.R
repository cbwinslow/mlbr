# ==============================================================================
# Lab 79: Historical Moneyline Spine v2 — Catcher Framing, Bullpen & Travel
# Companion to Study 79 (`site/analyses/79_moneyline_context_v2.qmd`)
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(dplyr)
  library(arrow)
  library(ggplot2)
})

# ------------------------------------------------------------------------------
# 1. Load Gold EXP-082 Ablation, ABS Framing Diagnostic & Effect Sizes
# ------------------------------------------------------------------------------
lake <- mlbr::default_lake()
ab_tbl   <- arrow::read_parquet(file.path(lake, "data/processed/exp082_moneyline_context_ablation.parquet"))
abs_tbl  <- arrow::read_parquet(file.path(lake, "data/processed/exp082_moneyline_context_abs_framing.parquet"))
coef_tbl <- arrow::read_parquet(file.path(lake, "data/processed/exp082_moneyline_context_effects.parquet"))

cat("=== 1. Nested Rolling OOS Ablation (22,763 Games, 2016-2025) ===\n")
print(ab_tbl)

# MENTOR CHECKPOINT 1:
# Catcher framing is statistically significant in-sample (z = +2.41, p = 0.016),
# yet improves rolling OOS LogLoss by only -0.41 bps ([-2.54, +1.71]). Why can a
# real baseball skill have a tiny effect on single-game moneyline LogLoss?

cat("\n=== 2. 2026 ABS Challenge Era Catcher Framing Attenuation ===\n")
print(abs_tbl)

# MENTOR CHECKPOINT 2:
# Cross-catcher shadow-zone CSAA SD fell from 207.2 bps (2021-2025) to 151.4 bps
# in 2026 (-27%). How should a 2027 projection model adjust pre-2026 framing priors?

cat("\n=== 3. Full-Sample M4 Contextual Feature z-Statistics ===\n")
print(coef_tbl)

# ------------------------------------------------------------------------------
# 4. Dark Cyber Visualization: 2026 ABS Framing Attenuation
# ------------------------------------------------------------------------------
p_lab79 <- ggplot(abs_tbl, aes(x = factor(game_year), y = sd_csaa_bps, fill = regime)) +
  geom_col(width = 0.6) +
  geom_text(aes(label = sprintf("%.0f bps", sd_csaa_bps)), vjust = -0.4, color = "#e2e8f0", fontface = "bold") +
  scale_fill_manual(values = c("2021-2025 Human Zone" = "#38bdf8", "2026 ABS Challenge" = "#f59e0b"), name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
  labs(
    title = "Lab 79: Catcher Framing Dispersion Before & After 2026 ABS Challenge",
    subtitle = "Cross-catcher SD of Empirical-Bayes shadow-zone CSAA (bps, >= 400 shadow pitches)",
    x = "Season", y = "Framing Skill SD (bps)"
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
print(p_lab79)

# MENTOR CHECKPOINT 3:
# Why did unregularized M2_Bullpen (+2.36 bps) and M3_Travel (+3.31 bps) worsen
# OOS LogLoss even when bp_hi_lev_3d_diff had a marginally positive z = +1.84?
