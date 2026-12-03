# ==============================================================================
# mlbr Student Work-Along Lab 32 (Companion to Study 32 / EXP-032)
# Topic: Batter HR & Total-Bases Props v2 (Causal Bat-Tracking + Pull-Air%)
# Run in RStudio Server or via:
#   Rscript workbooks/lab32_batter_props_v2_pullair_battrack_workbook.R
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
})

lake <- mlbr::default_lake()
proc_dir <- file.path(lake, "data/processed")

cat("=== Lab 32: Batter HR & TB Props v2 (Pull-Air% + Dynamic Bat-Tracking) ===\n\n")

# --- Checkpoint 1: Inspect Locked 2025 OOS Ablation Table ---------------------
ab <- arrow::read_parquet(file.path(proc_dir, "batter_props_v2_ablation_2025.parquet"))
cat("[1] Locked 2025 OOS Ablation (43,740 Batter-Games: 1+ HR & 2+ TB):\n")
print(as_tibble(ab) |> mutate(across(where(is.numeric), ~ round(.x, 5))))

# --- Checkpoint 2: Inspect Top-10 High-Leverage 2025 v2 vs v1 Upgrades --------
sl <- arrow::read_parquet(file.path(proc_dir, "slate_v2_batter_props_2025.parquet"))
cat("\n[2] Top 10 Locked 2025 Batters by Average v2 1+ HR Probability (min 80 starts):\n")
top_hr <- sl |>
  group_by(player_name) |>
  summarise(
    starts       = n(),
    avg_bat_spd  = round(mean(dyn_bat_speed), 1),
    avg_pull_air = round(100 * mean(dyn_pull_air_rate), 1),
    avg_barrel   = round(100 * mean(dyn_barrel_rate), 1),
    p_hr_v1_pct  = round(100 * mean(p_hr_v1), 1),
    p_hr_v2_pct  = round(100 * mean(p_hr_v2), 1),
    real_hr_pct  = round(100 * mean(y_hr), 1),
    .groups = "drop"
  ) |>
  filter(starts >= 80L) |>
  arrange(desc(p_hr_v2_pct)) |>
  head(10L)
print(top_hr)

# --- Checkpoint 3: Reload Saved Dark Cyber Plot Asset -------------------------
rds_path <- file.path(lake, "models/bpv32_02_pullair_batspeed_hr_surface.rds")
if (file.exists(rds_path)) {
  p_obj <- readRDS(rds_path)
  cat(sprintf("\n[3] Reloaded Dark Cyber ggplot asset (%s, %.2f MB) cleanly.\n",
              basename(rds_path), file.info(rds_path)$size / 1e6))
}
cat("\n*** Lab 32 Completed Successfully ***\n")
