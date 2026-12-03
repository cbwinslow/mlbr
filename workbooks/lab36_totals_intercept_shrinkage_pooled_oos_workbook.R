#!/usr/bin/env Rscript
# ==============================================================================
# Lab 36: Totals v2 Intercept Confounder Resolution & Pooled Walk-Forward Power
# Companion to Study 36 (EXP-036, ADR-034)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(dplyr); library(ggplot2)
})

lake     <- mlbr::default_lake()
proc_dir <- file.path(lake, "data/processed")

ab   <- arrow::read_parquet(file.path(proc_dir, "totals_v3_ablation_summary.parquet"))
boot <- arrow::read_parquet(file.path(proc_dir, "totals_v3_mde_bootstrap_audit.parquet"))
wf   <- arrow::read_parquet(file.path(proc_dir, "totals_v3_pooled_walkforward_2022_2025.parquet"))

# --- CHECKPOINT 1: Inspect Locked 2025 vs Pooled 2022-2025 Ablation -----------
cat("\n=== Checkpoint 1: Ablation Summary (2025 OOS vs Pooled 2022-2025 WF) ===\n")
print(ab, width = 130)

# --- CHECKPOINT 2: Verify MDE Power Scaling (Single-Season vs 4-Season Pooled) -
cat("\n=== Checkpoint 2: gate_mde() Power Scaling ===\n")
b_2025 <- mlbr::gate_bootstrap(
  wf$y_over85[wf$season == 2025L],
  wf$p_w2[wf$season == 2025L],
  wf$p_w3[wf$season == 2025L],
  n_boot = 1000L, seed = 20261203L
)
b_pool <- mlbr::gate_bootstrap(
  wf$y_over85, wf$p_w2, wf$p_w3, n_boot = 1000L, seed = 20261203L
)
m_1yr <- mlbr::gate_mde(n = 2430L, sd_delta_bps = b_pool$sd_delta_bps, target_delta_bps = 13.0)
m_4yr <- mlbr::gate_mde(n = nrow(wf), sd_delta_bps = b_pool$sd_delta_bps, target_delta_bps = 13.0)

cat(sprintf("W3 Online Drift vs W2 (1 season, n=2,430):  MDE = %.2f bps | powered(13 bps) = %s | power = %.1f%%\n",
            m_1yr$mde_bps, m_1yr$powered, 100 * m_1yr$achieved_power))
cat(sprintf("W3 Online Drift vs W2 (4 seasons, n=9,718): MDE = %.2f bps | powered(13 bps) = %s | power = %.1f%%\n",
            m_4yr$mde_bps, m_4yr$powered, 100 * m_4yr$achieved_power))
cat(sprintf("Observed pooled W3 vs W2 delta: %+.2f bps 95%% CI [%+.2f, %+.2f] (significant = %s)\n",
            b_pool$delta_bps, b_pool$lo_bps, b_pool$hi_bps, b_pool$significant))

# --- CHECKPOINT 3: Reproduce gate_promotion() with MDE Pre-Check --------------
cat("\n=== Checkpoint 3: Machine-Auditable gate_promotion() ===\n")
r_prod <- ab[ab$scope == "Locked 2025 OOS" & grepl("Prod", ab$model), ]
r_chal <- ab[ab$scope == "Locked 2025 OOS" & ab$model == "W3_CausalRPG_OnlineDrift", ]
m_prod <- mlbr::gate_mde(n = 2430L, sd_delta_bps = boot$sd_delta_bps[boot$comparison == "2025: W3_Drift vs Prod T0_v1"],
                         target_delta_bps = 15.0)

g <- mlbr::gate_promotion(
  incumbent_logloss     = r_prod$logloss,
  challenger_logloss    = r_chal$logloss,
  incumbent_logloss_2h  = r_prod$logloss_2h,
  challenger_logloss_2h = r_chal$logloss_2h,
  incumbent_auc         = r_prod$auc,
  challenger_auc        = r_chal$auc,
  mde_bps               = m_prod$mde_bps,
  target_delta_bps      = 15.0
)
cat(sprintf("Decision: %s — %s\n", g$decision, g$reasons))
print(g$checks)

# --- Preserve Lab Plot Assets (Dark Cyber) ------------------------------------
p_mde <- ggplot(boot, aes(x = reorder(comparison, -delta_bps), y = delta_bps,
                          color = significant)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed") +
  geom_errorbar(aes(ymin = lo_bps, ymax = hi_bps), width = 0.25, linewidth = 0.8) +
  geom_point(size = 3) +
  coord_flip() +
  scale_color_manual(values = c("FALSE" = "#38bdf8", "TRUE" = "#10b981")) +
  labs(title = "Lab 36: Paired Bootstrap 95% CIs Across Single-Season & Pooled WF",
       x = NULL, y = "Log-Loss Delta (bps, negative = challenger better)") +
  mlbr::theme_cyber()

mlbr::save_plot_assets(p_mde, "lab36_pooled_mde_bootstrap",
                       data = boot, width = 10.4, height = 5.4,
                       dir = file.path(lake, "models"))
cat("\nLab 36 complete.\n")
