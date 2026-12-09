#!/usr/bin/env Rscript
# ==============================================================================
# Lab 59: PitchNet x Bat-Tracking Biomechanics & 2026 ABS Framing Attenuation
# ==============================================================================
# Companion code-along workbook for Study 59 (EXP-059 / ADR-058).
# Demonstrates:
#   1. Inspecting the 2020-2026 causal catcher framing slope collapse under ABS.
#   2. Auditing the 2023-2026 Gold Batter Biomechanics x PitchNet+ profiles.
#   3. Verifying Track C OOS 2025 -> 2026 K% lift from lagged swing geometry.
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

lake <- mlbr::default_lake()
cat("=== Lab 59: PitchNet x Biomechanics & 2026 ABS Framing Audit ===\n")

# 1. Inspect 2020-2026 Causal Framing Slope (2026 ABS Attenuation)
slopes <- arrow::read_parquet(file.path(lake, "data/gold/exp059_framing_slope_by_season_2020_2026.parquet"))
cat("\n--- Causal Catcher Framing Logit Slope by Season (2020-2026) ---\n")
print(slopes |> select(game_year, n_takes, csaa_logit_slope, csaa_slope_se, csaa_slope_z))

# 2. Inspect Track A & Track B Pitch-Level Locked 2026 OOS Evaluation
eval_tbl <- arrow::read_parquet(file.path(lake, "data/gold/exp059_pitchnet_biomechanics_residual_eval_2025_2026.parquet"))
cat("\n--- Locked 2026 OOS Pitch-Level LogLoss Lift (bps) ---\n")
print(eval_tbl |> filter(split == "OOS_2026") |> select(track, n_pitches, delta_ll_bps, ll_ci_low_bps, ll_ci_high_bps, pass_sig))

# 3. Inspect 2026 Qualified Batter Biomechanics x PitchNet+ Profiles
bp <- arrow::read_parquet(file.path(lake, "data/gold/pitchnet_biomechanics_batter_profiles_2023_2026.parquet"))
bp26 <- bp |> filter(game_year == 2026L, qualified, n_tracked_swings >= 150L)
cat("\n--- 2026 Compact-Swing Contact Leaders (Shortest Swing Length, >=150 Swings) ---\n")
print(bp26 |>
        arrange(avg_swing_length) |>
        slice_head(n = 8) |>
        select(player_name, avg_swing_length, avg_bat_speed, bat_pn_whiff_avoid_plus, actual_k_rate))

# 4. Save Lab 59 Dark Cyber Asset Trio (.png, .rds, .parquet)
gg_lab59 <- ggplot(bp26, aes(x = avg_swing_length, y = bat_pn_whiff_avoid_plus, color = avg_bat_speed)) +
  geom_point(alpha = 0.82, size = 2.2) +
  geom_smooth(method = "lm", se = TRUE, color = "#38bdf8", fill = "#1e293b", linewidth = 0.9) +
  scale_color_gradientn(colors = c("#10b981", "#38bdf8", "#f59e0b", "#f43f5e"), name = "Avg Bat Speed\n(mph)") +
  labs(
    title = sprintf("Lab 59: 2026 Batter Swing Length vs PitchNet Whiff-Avoid+ (n = %d Qualified Batters)", nrow(bp26)),
    subtitle = "Shorter, more compact swings systematically outperform PitchNet's pitch-only whiff expectations",
    x = "Season Average Swing Length (ft)",
    y = "Batter PitchNet Whiff-Avoid+ (Higher = Better Contact)"
  ) +
  mlbr::theme_cyber()

out_png <- file.path(lake, "models/lab59_swing_length_vs_pitchnet.png")
ggplot2::ggsave(out_png, gg_lab59, width = 10, height = 5.8, dpi = 300, bg = "#090d16")
saveRDS(gg_lab59, file.path(lake, "models/lab59_swing_length_vs_pitchnet.rds"))
arrow::write_parquet(bp26, file.path(lake, "models/lab59_swing_length_vs_pitchnet.parquet"), compression = "zstd")
cat("\nSaved Lab 59 assets (.png/.rds/.parquet) to:", out_png, "\n")
