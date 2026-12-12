# ==============================================================================
# Lab 67: PitchNet v2 Multi-Task Run-Value, Next-Pitch Neural Net & ONNX Interop
# ==============================================================================
# Interactive code-along companion to Study 67 (EXP-067).
# Run via:
#   MLBR_LAKE_ROOT=/mnt/storage/Rprojects/mlbr Rscript workbooks/lab67_pitchnet_v2_multitask_runvalue_nextpitch_onnx.R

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

# ------------------------------------------------------------------------------
# Checkpoint 1: Inspect PitchNet v2 Locked 2026 8-Head Benchmark & ONNX Parity
# ------------------------------------------------------------------------------
b2 <- read_parquet(file.path(gold, "pitchnet_v2_2026_benchmark.parquet"))
cat("\n=== Checkpoint 1: PitchNet v2 Locked 2026 OOS (8 Multi-Task Heads) ===\n")
print(b2 %>% select(head, n, logloss, auc, rmse, top1_acc, top2_acc, onnx_max_diff))

# ------------------------------------------------------------------------------
# Checkpoint 2: Training Convergence Curve (2025 Validation Season)
# ------------------------------------------------------------------------------
curve <- read_parquet(file.path(gold, "pitchnet_v2_training_curve.parquet"))
cat("\n=== Checkpoint 2: PitchNet v2 5-Epoch Validation Learning Curve ===\n")
print(curve)

# ------------------------------------------------------------------------------
# Checkpoint 3: Next-Pitch Shootout (EXP-065 Markov vs. EXP-067 PitchNet v2)
# ------------------------------------------------------------------------------
m65 <- read_parquet(file.path(proc, "exp065_markov_benchmark.parquet")) %>%
  filter(model == "M4_Hier_Markov_2025Fit")
pn_nxt <- b2 %>% filter(head == "next_pitch_10class")
cat("\n=== Checkpoint 3: Next-Pitch 10-Class Shootout (Locked 2026 OOS) ===\n")
cat(sprintf("EXP-065 M4 Hierarchical Markov : LL=%.4f | Brier=%.4f | Top-1=%.2f%% | Top-2=%.2f%%\n",
            m65$logloss, m65$brier, m65$top1_acc * 100, m65$top2_acc * 100))
cat(sprintf("EXP-067 PitchNet v2 Causal GRU : LL=%.4f | Brier=%.4f | Top-1=%.2f%% | Top-2=%.2f%%\n",
            pn_nxt$logloss, pn_nxt$brier, pn_nxt$top1_acc * 100, pn_nxt$top2_acc * 100))
cat(sprintf("Delta (PitchNet v2 - M4 Markov): %+.1f bps LogLoss\n",
            (pn_nxt$logloss - m65$logloss) * 10000))

cat("\nLab 67 complete.\n")
