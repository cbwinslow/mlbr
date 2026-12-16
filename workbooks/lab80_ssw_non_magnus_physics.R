# ==============================================================================
# Lab 80: Seam-Shifted Wake (SSW) Non-Magnus Physics Residuals (EXP-083)
# Companion to Study 80 (`site/analyses/80_ssw_non_magnus_physics.qmd`)
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(dplyr)
  library(arrow)
  library(ggplot2)
})

# ------------------------------------------------------------------------------
# 1. Load Gold EXP-083 SSW Physics Artifacts
# ------------------------------------------------------------------------------
lake <- mlbr::default_lake()
pt_tbl  <- arrow::read_parquet(file.path(lake, "data/processed/exp083_ssw_by_pitch_type.parquet"))
oos_tbl <- arrow::read_parquet(file.path(lake, "data/processed/exp083_ssw_oos_2026.parquet"))
ldr_tbl <- arrow::read_parquet(file.path(lake, "data/processed/exp083_ssw_leaders_2026.parquet"))

cat("=== 1. Non-Magnus SSW Break by Pitch Type (2020-2026, 4.52M Pitches) ===\n")
print(pt_tbl)

# MENTOR CHECKPOINT 1:
# Why do Sweepers (7.36 in) and Sinkers (5.65 in) generate more than 2x the
# non-Magnus SSW break of 4-Seam Fastballs (3.00 in) and Curveballs (2.79 in)?

cat("\n=== 2. Locked 2026 OOS Improvement (+SSW vs. Total-Movement Baseline) ===\n")
print(oos_tbl)

# MENTOR CHECKPOINT 2:
# Ground-Ball|BIP (-9.17 bps) and Whiff|Swing (-9.15 bps) both improve at
# P(improve) = 1.000, while per-pitch Run Value RMSE improves by only -0.63 bps.
# Why should Tier-5 prop models route SSW primarily to K-props and Totals/HR?

cat("\n=== 3. Top 10 2026 Pitchers by Mean |SSW Non-Magnus Break| (>= 1,000 Pitches) ===\n")
print(ldr_tbl |> slice_head(n = 10))

# ------------------------------------------------------------------------------
# 4. Dark Cyber Visualization: Non-Magnus SSW Break by Pitch Type
# ------------------------------------------------------------------------------
p_lab80 <- ggplot(pt_tbl, aes(x = reorder(pitch_type, mean_abs_ssw_in), y = mean_abs_ssw_in, fill = mean_abs_ssw_deg)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = sprintf("%.2f in (%.1f°)", mean_abs_ssw_in, mean_abs_ssw_deg)),
            hjust = -0.1, color = "#e2e8f0", fontface = "bold", size = 3.5) +
  coord_flip() +
  scale_fill_gradient(low = "#38bdf8", high = "#f43f5e", name = "Axis Dev (°)") +
  scale_y_continuous(expand = expansion(mult = c(0, 0.28))) +
  labs(
    title = "Lab 80: Seam-Shifted Wake Non-Magnus Break by Pitch Type (2020-2026)",
    subtitle = "De-confounded pitcher YoY stickiness r = 0.875 across 1,695 pairs",
    x = "Pitch Type", y = "Mean |Non-Magnus Break| (inches)"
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
print(p_lab80)

# MENTOR CHECKPOINT 3:
# Why did our free-tier audit (deepseek-v4.1-flash-free) require checking YoY
# stickiness of *residualized* ssw_resid_in (r = 0.875) rather than raw ssw_in alone?
