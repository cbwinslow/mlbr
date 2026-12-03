#!/usr/bin/env Rscript
# ==============================================================================
# Lab 26: Dynamic In-Season Team Strength (ML v2) & Leash-Aware K-Prop v2
#         (EXP-026 Companion Workbook)
# ==============================================================================
suppressPackageStartupMessages({
  library(DBI)
  library(duckdb)
  library(arrow)
  library(dplyr)
  library(ggplot2)
  library(mlbr)
})

cat("=== Lab 26: Dynamic In-Season ML v2 & Leash-Aware K-Prop v2 (EXP-026) ===\n")
lake <- mlbr::default_lake()
con  <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB'"))

# ------------------------------------------------------------------------------
# CHECKPOINT 1: First-Principles Empirical Bayes Run-Differential Shrinkage
# ------------------------------------------------------------------------------
# RD_inf(c, t) = sum(RS - RA) / (G + 20)
eb_rd <- function(sum_rd, g, m = 20.0) sum_rd / (g + m)
rd_early <- eb_rd(10, 5)    # +2.0 raw RD over 5 games -> shrunk to +0.40
rd_late  <- eb_rd(100, 100) # +1.0 raw RD over 100 games -> shrunk to +0.833
cat(sprintf("Early (+2.0 raw over 5g) -> %+.3f | Late (+1.0 raw over 100g) -> %+.3f\n", rd_early, rd_late))
stopifnot(abs(rd_early - 0.40) < 1e-9, abs(rd_late - 100 / 120) < 1e-9)
cat("CHECKPOINT 1 PASS: Empirical Bayes team run-differential shrinkage verified.\n")

# ------------------------------------------------------------------------------
# CHECKPOINT 2: DuckDB Audit of Locked 2025 OOS v2 Victories
# ------------------------------------------------------------------------------
p_ml <- file.path(lake, "data/processed/dynamic_inseason_ml_ablation_2025.parquet")
p_kp <- file.path(lake, "data/processed/dynamic_inseason_kprop_v2_ablation_2025.parquet")
ml_df <- DBI::dbGetQuery(con, sprintf("
  SELECT split, model, n_games, ROUND(log_loss, 5) AS log_loss, ROUND(brier, 5) AS brier, ROUND(auc, 4) AS auc
  FROM read_parquet('%s') WHERE split = '2nd Half (Jul 1+)'
", p_ml))
kp_df <- DBI::dbGetQuery(con, sprintf("
  SELECT subgroup, model, n_starts, ROUND(theta, 2) AS theta,
         ROUND(count_nll, 5) AS nll, ROUND(rmse_so, 4) AS rmse, ROUND(auc_o55, 5) AS auc_o55
  FROM read_parquet('%s')
", p_kp))
print(ml_df, row.names = FALSE)
print(kp_df, row.names = FALSE)
stopifnot(
  ml_df$log_loss[ml_df$model == "M7b_DynRD_Plus_Lineup"] < ml_df$log_loss[ml_df$model == "M6_EXP014_Static"],
  kp_df$nll[kp_df$subgroup == "All 2025 Starts" & kp_df$model == "M7_LeashAware_KProp_v2"] <
    kp_df$nll[kp_df$subgroup == "All 2025 Starts" & kp_df$model == "M6_EXP020_DynWorkload"]
)
cat("CHECKPOINT 2 PASS: Locked 2025 OOS improvements confirmed on both 2nd-Half ML and Leash-Aware K-Props.\n")

# ------------------------------------------------------------------------------
# CHECKPOINT 3: Dark Cyber Diagnostic Chart — K-Prop v2 Over 5.5 K AUC Lift
# ------------------------------------------------------------------------------
p_diag <- ggplot(kp_df, aes(x = subgroup, y = auc_o55, fill = model)) +
  geom_col(position = position_dodge(width = 0.7), width = 0.62, alpha = 0.92) +
  geom_text(aes(label = sprintf("%.4f", auc_o55)),
            position = position_dodge(width = 0.7), vjust = -0.35, color = "#f8fafc", size = 3.1, fontface = "bold") +
  scale_fill_manual(values = c("M6_EXP020_DynWorkload" = "#38bdf8", "M7_LeashAware_KProp_v2" = "#10b981"),
                    name = "Model") +
  coord_cartesian(ylim = c(0.55, 0.78)) +
  labs(
    title = "Lab 26 Diagnostic: Locked 2025 OOS Over 5.5 K ROC AUC by Starter Subgroup",
    subtitle = "Overall Over 5.5 K AUC jumps from 0.6855 -> 0.6920 (+0.0066) with causal Post-IL & Opener flags",
    x = "2025 Starter Subgroup", y = "Over 5.5 K ROC AUC"
  ) +
  mlbr::theme_cyber(base_size = 11)

out_png <- file.path(lake, "models/lab26_kprop_v2_auc_diagnostic.png")
ggsave(out_png, p_diag, width = 10.5, height = 5.5, dpi = 300, bg = "#090d16")
stopifnot(file.exists(out_png))
cat(sprintf("CHECKPOINT 3 PASS: Saved Dark Cyber diagnostic chart -> %s\n", out_png))
