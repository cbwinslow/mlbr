# ==============================================================================
# Lab 68: PitchNet v2.1 (Discrete 4-Class BIP Softmax) & Native C99 GameSimulator v2
# ==============================================================================
# Run via:
#   MLBR_LAKE_ROOT=/mnt/storage/Rprojects/mlbr Rscript workbooks/lab68_pitchnet_v21_bip_softmax_and_c_gamesim_v2.R

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
})

if (file.exists("pkg/mlbr/DESCRIPTION")) {
  pkgload::load_all("pkg/mlbr", quiet = TRUE)
} else {
  library(mlbr)
}

lake <- default_lake()
gold <- file.path(lake, "data", "gold")
proc <- file.path(lake, "data", "processed")

# Checkpoint 1: PitchNet v2.0 vs v2.1 Locked 2026 Comparison
b20 <- read_parquet(file.path(gold, "pitchnet_v2_2026_benchmark.parquet"))
b21 <- read_parquet(file.path(gold, "pitchnet_v21_2026_benchmark.parquet"))
cat("\n=== Checkpoint 1: PitchNet v2.1 Locked 2026 OOS (4-Class BIP Softmax) ===\n")
print(b21 %>% select(head, n, logloss, auc, rmse, r2, top1_acc, top2_acc, onnx_max_diff))
cat(sprintf("\nE[wOBA | BIP] R²: v2.0 (Huber) = %+.4f -> v2.1 (BIP Softmax) = %+.4f\n",
            b20$r2[b20$head == "xwoba_given_in_play"],
            b21$r2[b21$head == "ewoba_from_bip_softmax"]))
cat(sprintf("P(HR | BIP)  AUC: v2.0 = %.4f -> v2.1 = %.4f\n",
            b20$auc[b20$head == "hr_given_in_play"],
            b21$auc[b21$head == "hr_given_in_play"]))

# Checkpoint 2: Native C99 GameSimulator v2 Speed & Benchmark
gs2 <- read_parquet(file.path(proc, "exp068_c_gamesim_v2_benchmark.parquet"))
cat("\n=== Checkpoint 2: Native C99 GameSimulator v2 (29.88M Simulated Games) ===\n")
print(gs2 %>% select(model, n_sims, elapsed_sec, ml_hfa_logloss, ml_auc, ml_cal_slope, sp_k_rmse, sp_k_o55_auc))

# Checkpoint 3: Live 10,000-Game Single-Core Speed Test in C
cat("\n=== Checkpoint 3: Live 10,000-Game C99 Speed Demo ===\n")
mk_lu <- function(tm) LineupSpec(team = tm, batters = lapply(1:9, function(i) BatterProfile(name = paste0(tm, i))))
t0 <- proc.time()
res <- GameSimulator$new(
  away_sp = PitcherProfile(name = "ACE", k_rate = 0.28, mean_bf = 25),
  home_sp = PitcherProfile(name = "SP2", k_rate = 0.22, mean_bf = 23),
  away_bp = PitcherProfile(name = "ABP"), home_bp = PitcherProfile(name = "HBP"),
  away_lineup = mk_lu("AWY"), home_lineup = mk_lu("HOM"),
  config = SimConfig(n_sims = 10000L, seed = 2026068L, tto_fatigue = TRUE)
)$simulate()
cat(sprintf("Simulated 10,000 full 9-inning MLB games in %.3f sec!\n", (proc.time() - t0)[["elapsed"]]))
print(res)

cat("\nLab 68 complete.\n")
