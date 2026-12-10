# ==============================================================================
# Lab 65: Hierarchical Pitch-Predicting Markov Chain, Mixed-Effects Variance
#         Decomposition & Doubly-Robust AIPW Counterfactuals (EXP-065)
# ==============================================================================
# Interactive code-along companion to Study 65.
# Run in RStudio Server or via:
#   MLBR_LAKE_ROOT=/mnt/storage/Rprojects/mlbr Rscript workbooks/lab65_hierarchical_pitch_markov_and_inference.R

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

if (file.exists("pkg/mlbr/DESCRIPTION")) {
  pkgload::load_all("pkg/mlbr", quiet = TRUE)
} else {
  library(mlbr)
}

lake <- default_lake()
proc <- file.path(lake, "data", "processed")

# ------------------------------------------------------------------------------
# Checkpoint 1: Inspect the Locked 2026 Next-Pitch Markov Model Ladder
# ------------------------------------------------------------------------------
bench <- read_parquet(file.path(proc, "exp065_markov_benchmark.parquet"))
cat("\n=== Checkpoint 1: Locked 2026 OOS Next-Pitch Markov Ladder ===\n")
print(bench)

count_lift <- read_parquet(file.path(proc, "exp065_markov_count_lift.parquet"))
cat("\nTop 5 Counts Where Previous-Pitch Memory Helps Most (M4 vs M3):\n")
print(head(count_lift, 5))

# ------------------------------------------------------------------------------
# Checkpoint 2: Fit a Toy Hierarchical Markov Chain Live with pkg/mlbr
# ------------------------------------------------------------------------------
cat("\n=== Checkpoint 2: Live S3 Polymorphic mlbr_pitch_markov_fit() Demo ===\n")
toy_train <- data.frame(
  pitcher = c(rep("ACE_RHP", 200), rep("SINKER_RHP", 200)),
  platoon = "R_R",
  count = "0-2",
  prev_pitch = rep(c("FF", "SL", "SI", "CH"), each = 100),
  pitch_class = c(rep("SL", 90), rep("FF", 10),
                  rep("FF", 80), rep("SL", 20),
                  rep("CH", 75), rep("SI", 25),
                  rep("SI", 80), rep("CH", 20)),
  stringsAsFactors = FALSE
)
m_demo <- mlbr_pitch_markov_fit(toy_train, alpha_seq = 15, alpha_cnt = 15, alpha_arsenal = 10)
probe <- data.frame(
  pitcher = c("ACE_RHP", "SINKER_RHP", "DEBUT_ROOKIE"),
  platoon = "R_R",
  count = "0-2",
  prev_pitch = c("FF", "SI", "FF"),
  stringsAsFactors = FALSE
)
print(round(mlbr_predict(m_demo, probe), 3))

# ------------------------------------------------------------------------------
# Checkpoint 3: Crossed Mixed-Effects Variance Decomposition (ABS Check)
# ------------------------------------------------------------------------------
vc <- read_parquet(file.path(proc, "exp065_lme4_variance_components.parquet"))
cat("\n=== Checkpoint 3: Catcher Shadow-Take Framing ICC Collapse (2024 -> 2026) ===\n")
print(vc %>%
        filter(outcome == "called_strike_given_shadow_take", component == "catcher") %>%
        mutate(icc_pct = round(icc * 100, 4)) %>%
        select(season, component, sd, icc_pct))

# ------------------------------------------------------------------------------
# Checkpoint 4: Doubly-Robust AIPW 2-Strike Secondary Pitch Counterfactuals
# ------------------------------------------------------------------------------
aipw <- read_parquet(file.path(proc, "exp065_aipw_two_strike.parquet"))
cat("\n=== Checkpoint 4: AIPW 2-Strike Secondary vs. Fastball Causal Lift ===\n")
print(aipw %>%
        mutate(
          whiff_ate_pp = round(aipw_whiff_ate * 100, 2),
          rv100_ate = round(aipw_rv100_ate, 3)
        ) %>%
        select(stratum, n_pitches, obs_sec_rate, whiff_ate_pp, rv100_ate))

cat("\nLab 65 complete.\n")
