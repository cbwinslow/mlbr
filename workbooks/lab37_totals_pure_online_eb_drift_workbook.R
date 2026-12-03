#!/usr/bin/env Rscript
# ==============================================================================
# Lab 37: Pure Causal Online Empirical-Bayes Run-Environment Drift on Totals
# Companion to Study 37 (EXP-037, ADR-035)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(dplyr); library(ggplot2)
})

lake     <- mlbr::default_lake()
proc_dir <- file.path(lake, "data/processed")

ab   <- arrow::read_parquet(file.path(proc_dir, "totals_v4_pure_drift_ablation.parquet"))
boot <- arrow::read_parquet(file.path(proc_dir, "totals_v4_pure_drift_bootstrap_mde.parquet"))
wf   <- arrow::read_parquet(file.path(proc_dir, "totals_v4_pure_drift_walkforward_2022_2025.parquet"))

# --- CHECKPOINT 1: Inspect Pooled 2022-2025 vs Locked 2025 Ablation -----------
cat("\n=== Checkpoint 1: Pure Online EB Drift Ablation ===\n")
print(ab, width = 130)

# --- CHECKPOINT 2: Verify AC1 (Pooled W0_OnlineDrift vs W0_Static) ------------
cat("\n=== Checkpoint 2: Pooled Gate & Bootstrap (n = 9,718) ===\n")
b_ac1 <- mlbr::gate_bootstrap(wf$y_over85, wf$p_w0, wf$p_w0_drift_500,
                              n_boot = 1000L, conf = 0.95, seed = 20261203L)
m_ac1 <- mlbr::gate_mde(n = nrow(wf), sd_delta_bps = b_ac1$sd_delta_bps, target_delta_bps = 13.0)
r_w0  <- ab[ab$scope == "Pooled 2022-2025 WF" & ab$model == "W0_Static_NoPrior", ]
r_wd  <- ab[ab$scope == "Pooled 2022-2025 WF" & ab$model == "W0_OnlineDrift_N500 (Pure)", ]

g_ac1 <- mlbr::gate_promotion(
  incumbent_logloss     = r_w0$logloss,
  challenger_logloss    = r_wd$logloss,
  incumbent_logloss_2h  = r_w0$logloss_2h,
  challenger_logloss_2h = r_wd$logloss_2h,
  incumbent_auc         = r_w0$auc,
  challenger_auc        = r_wd$auc,
  mde_bps               = m_ac1$mde_bps,
  target_delta_bps      = 13.0
)
cat(sprintf("AC1 Decision: %s | delta = %+.2f bps [%+.2f, %+.2f] | MDE = %.2f bps | sig = %s\n",
            g_ac1$decision, b_ac1$delta_bps, b_ac1$lo_bps, b_ac1$hi_bps,
            m_ac1$mde_bps, b_ac1$significant))
print(g_ac1$checks)

# --- CHECKPOINT 3: Preserve Dark Cyber Prior-Strength Comparison Plot ---------
df_n0 <- boot |> filter(grepl("^Pre-2025:", comparison))
p_n0 <- ggplot(df_n0, aes(x = comparison, y = delta_bps)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed") +
  geom_errorbar(aes(ymin = lo_bps, ymax = hi_bps), width = 0.22, color = "#10b981", linewidth = 0.9) +
  geom_point(size = 3.5, color = "#38bdf8") +
  coord_flip() +
  labs(title = "Lab 37: Pre-2025 (2022-2024, n = 7,288) Prior Strength N0 Sensitivity",
       subtitle = "All three N0 values {250, 500, 1000} beat static W0 at 95% confidence",
       x = NULL, y = "Paired Log-Loss Delta vs. W0_Static (bps)") +
  mlbr::theme_cyber()

mlbr::save_plot_assets(p_n0, "lab37_prior_n0_sensitivity",
                       data = df_n0, width = 10.0, height = 4.6,
                       dir = file.path(lake, "models"))
cat("\nLab 37 complete.\n")
