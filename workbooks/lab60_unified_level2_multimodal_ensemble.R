#!/usr/bin/env Rscript
# ==============================================================================
# Lab 60: Unified Multi-Modal Level 2 Ensemble & 2027 Pre-Season Projections
# ==============================================================================
# Companion code-along workbook for Study 60 (EXP-060 / ADR-059).
# Demonstrates:
#   1. Auditing the locked 2026 OOS ladder (M0_Marcel_Expanded -> M1 -> M2 -> M3).
#   2. Inspecting the production 2027 Pre-Season Pitcher & Batter Projection Tables.
#   3. Visualizing the biggest 2027 Unified vs Marcel K% breakout/regression shifts.
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

lake <- mlbr::default_lake()
cat("=== Lab 60: Unified Multi-Modal Level 2 Ensemble & 2027 Projections ===\n")

# 1. Inspect Locked 2026 OOS Multimodal Ensemble Ladder
bench <- arrow::read_parquet(file.path(lake, "data/gold/exp060_unified_level2_ensemble_benchmark_2025_2026.parquet"))
oos_m3 <- bench |> filter(split == "OOS_2026", model == "M3_Convex_Ensemble")
cat("\n--- Locked 2026 OOS M3_Convex_Ensemble vs M0_Marcel_Expanded ---\n")
print(oos_m3 |> select(role, target, n_players, marcel_n0, rmse_m0, rmse_model, pct_rmse_imp, r2_m0, r2_model, pass_sig))

# 2. Load Production 2027 Pre-Season Projections
pit27 <- arrow::read_parquet(file.path(lake, "data/gold/projections_2027_pitchers_unified.parquet"))
bat27 <- arrow::read_parquet(file.path(lake, "data/gold/projections_2027_batters_unified.parquet"))

cat("\n--- Top 6 2027 Pitcher K% Upgrades (Unified > Marcel) ---\n")
print(pit27 |> arrange(desc(delta_k_unified)) |> slice_head(n = 6) |>
        select(player_name, age_2027, k_2026, proj_2027_k_marcel, proj_2027_k_unified, delta_k_unified))

cat("\n--- Top 6 2027 Batter K% Contact Upgrades (Unified < Marcel) ---\n")
print(bat27 |> arrange(delta_k_unified) |> slice_head(n = 6) |>
        select(player_name, age_2027, k_2026, proj_2027_k_marcel, proj_2027_k_unified, delta_k_unified))

# 3. Save Lab 60 Dark Cyber Asset Trio (.png, .rds, .parquet) using clean helper
top_shifts <- bind_rows(
  pit27 |> slice_max(delta_k_unified, n = 6, with_ties = FALSE) |>
    transmute(role = "Pitcher K% Upgrades", player_name, shift_pp = delta_k_unified * 100),
  bat27 |> slice_min(delta_k_unified, n = 6, with_ties = FALSE) |>
    transmute(role = "Batter K% Contact Upgrades", player_name, shift_pp = delta_k_unified * 100)
)

make_lab60_plot <- function(df) {
  ggplot(df, aes(x = reorder(player_name, shift_pp), y = shift_pp, fill = role)) +
    geom_col(width = 0.65, alpha = 0.9) +
    coord_flip() +
    facet_wrap(~ role, scales = "free") +
    scale_fill_manual(values = c("Pitcher K% Upgrades" = "#38bdf8",
                                 "Batter K% Contact Upgrades" = "#10b981"), guide = "none") +
    labs(
      title = "Lab 60: Largest 2027 Unified Multimodal vs Marcel K% Shifts",
      subtitle = "Pitchers lifted by PitchNet+/Tunneling/IVB-Above-Slot; Batters lifted by Contact PitchNet+ & Compact Swing Length",
      x = NULL,
      y = "2027 Unified - Marcel K% Shift (percentage points)"
    ) +
    mlbr::theme_cyber()
}
environment(make_lab60_plot) <- globalenv()
gg_lab60 <- make_lab60_plot(top_shifts)

out_png <- file.path(lake, "models/lab60_2027_top_multimodal_shifts.png")
ggplot2::ggsave(out_png, gg_lab60, width = 10.5, height = 5.6, dpi = 300, bg = "#090d16")
saveRDS(gg_lab60, file.path(lake, "models/lab60_2027_top_multimodal_shifts.rds"))
arrow::write_parquet(top_shifts, file.path(lake, "models/lab60_2027_top_multimodal_shifts.parquet"), compression = "zstd")
cat("\nSaved Lab 60 assets (.png/.rds/.parquet) to:", out_png, "\n")
