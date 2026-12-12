#!/usr/bin/env Rscript
# ==============================================================================
# Lab 58: Batter PitchNet+ Leaderboards, Level 2 Marcel Lift & Online Recalibration
# ==============================================================================
# Companion code-along workbook for Study 58 (EXP-058 / ADR-057).
# Demonstrates:
#   1. Loading Gold Batter PitchNet+ leaderboards (2020-2026) and inspecting
#      elite contact hitters vs toughest pitch quality faced.
#   2. Verifying Level 2 Marcel + PitchNet+ locked 2026 OOS RMSE lift.
#   3. Applying the newly exported mlbr::recalibrate_pitchnet_online() primitive
#      to strictly causal daily PitchNet calibration.
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

lake <- mlbr::default_lake()

cat("=== Lab 58: Batter PitchNet+ & Level 2 Projections ===\n")

# 1. Inspect 2026 Qualified Batter PitchNet+ Leaders
bat_lb <- arrow::read_parquet(file.path(lake, "data/gold/pitchnet_plus_batter_leaderboards_2020_2026.parquet"))
bat_2026 <- bat_lb |> filter(game_year == 2026L, qualified)

cat("\n--- Top 8 2026 Qualified Batters by PitchNet Whiff-Avoid+ ---\n")
print(bat_2026 |>
        arrange(desc(bat_pn_whiff_avoid_plus)) |>
        slice_head(n = 8) |>
        select(player_name, n_pa, bat_pn_whiff_avoid_plus, bat_pn_csw_avoid_plus, bat_pq_faced_plus, actual_k_rate))

# 2. Inspect Locked 2026 OOS Level 2 Marcel vs Marcel + PitchNet+ Benchmark
bench <- arrow::read_parquet(file.path(lake, "data/gold/exp058_level2_pitchnet_projection_benchmark_2025_2026.parquet"))
oos26 <- bench |> filter(split == "OOS_2026")
cat("\n--- Locked 2026 OOS Level 2 RMSE Reduction ---\n")
print(oos26 |> select(role, target, n_players, rmse_m0, rmse_m1, pct_rmse_imp, pass_sig))

# 3. Verify mlbr::recalibrate_pitchnet_online() on synthetic drifted 2026 stream
set.seed(58)
sim_stream <- bind_rows(lapply(1:10, function(d) {
  tibble(
    game_year = 2026L,
    game_date = as.Date("2026-04-01") + (d - 1L),
    pn_p_csw  = rep(0.295, 2000),
    actual_csw = rbinom(2000, 1, 0.285)
  )
}))
recal <- mlbr::recalibrate_pitchnet_online(
  sim_stream,
  prob_col = "pn_p_csw",
  actual_col = "actual_csw",
  season_col = "game_year",
  n0 = 5000,
  prior_rate = 0.290
)
day_summary <- recal |>
  group_by(game_date) |>
  summarise(
    raw_mean = mean(pn_p_csw),
    cal_mean = mean(pn_p_csw_cal),
    shift    = first(pn_p_csw_delta_logit),
    .groups = "drop"
  )
cat("\n--- mlbr::recalibrate_pitchnet_online() Causal Daily Convergence ---\n")
print(day_summary)

# 4. Save Lab 58 Dark Cyber Plot
gg_lab58 <- ggplot(oos26, aes(x = reorder(paste(role, target), pct_rmse_imp), y = pct_rmse_imp, fill = pass_sig)) +
  geom_hline(yintercept = 0, color = "#94a3b8", linewidth = 0.5) +
  geom_col(width = 0.62, alpha = 0.9) +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#10b981", "FALSE" = "#f59e0b"),
                    labels = c("TRUE" = "Sig. Lift (95% CI < 0)", "FALSE" = "Neutral"),
                    name = "2026 OOS Gate") +
  labs(
    title = "Lab 58: Locked 2026 OOS RMSE Reduction from Adding PitchNet+ to Marcel",
    subtitle = "Pitcher K% (-5.32%), Whiff% (-4.64%), CSW% (-3.55%) & Batter Whiff% (-2.13%) all pass 95% bootstrap CI",
    x = NULL,
    y = "RMSE Reduction vs 3-Year Marcel (%)"
  ) +
  mlbr::theme_cyber()

out_png <- file.path(lake, "models/lab58_level2_pitchnet_lift.png")
ggplot2::ggsave(out_png, gg_lab58, width = 10, height = 5.6, dpi = 300, bg = "#090d16")
saveRDS(gg_lab58, file.path(lake, "models/lab58_level2_pitchnet_lift.rds"))
arrow::write_parquet(oos26, file.path(lake, "models/lab58_level2_pitchnet_lift.parquet"), compression = "zstd")
cat("\nSaved Lab 58 assets (.png/.rds/.parquet) to:", out_png, "\n")
