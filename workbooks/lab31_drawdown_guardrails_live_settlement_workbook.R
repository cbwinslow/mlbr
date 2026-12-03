# ==============================================================================
# mlbr Student Work-Along Lab 31 (Companion to Study 31 / EXP-031)
# Topic: Automated Drawdown Circuit-Breakers, Live Drift Monitor & Settlement v2
# Run in RStudio Server or via:
#   Rscript workbooks/lab31_drawdown_guardrails_live_settlement_workbook.R
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
})

lake <- mlbr::default_lake()
proc_dir <- file.path(lake, "data/processed")

cat("=== Lab 31: Drawdown Circuit-Breakers & Live Drift Operations Monitor ===\n\n")

# --- Checkpoint 1: Inspect Benign vs. Adversarial Pareto Frontier -------------
pareto <- arrow::read_parquet(file.path(proc_dir, "drawdown_guardrail_pareto_2025.parquet"))
cat("[1] Drawdown Circuit-Breaker Pareto Frontier (Benign 2025 OOS vs. 1,000 Adversarial Paths):\n")
print(as_tibble(pareto))

# --- Checkpoint 2: Inspect Live Causal K/Start Drift Monitor ------------------
drift <- arrow::read_parquet(file.path(proc_dir, "live_drift_monitor_2025.parquet"))
cat("\n[2] Live Causal K/Start Drift Monitor (Opening Day vs. Mid-Season vs. Close):\n")
idx_pts <- unique(c(1L, floor(nrow(drift) / 2L), nrow(drift)))
print(as_tibble(drift[idx_pts, ]) |>
        mutate(mult_pct = round(100 * (exp(delta_t) - 1), 2)))

# --- Checkpoint 3: Hands-On Zero-Lookahead Circuit-Breaker Simulation ---------
cat("\n[3] Hands-On Circuit-Breaker Stress Test (mlbr::paper_drawdown_guardrail):\n")
# Simulate a sudden 10-day losing streak (-$350/day = -35% unguarded loss)
shock_pnl <- rep(-350.0, 10L)
raw_res <- mlbr::paper_drawdown_guardrail(shock_pnl, start_bankroll = 10000,
                                          soft_dd_pct = -999, hard_dd_pct = -999, recovery_pct = -500)
g1_res  <- mlbr::paper_drawdown_guardrail(shock_pnl, start_bankroll = 10000,
                                          soft_dd_pct = -10.0, hard_dd_pct = -20.0,
                                          soft_scale = 0.50, recovery_pct = -5.0)
cat(sprintf("  Unguarded 10-day shock : Final Equity = $%.2f | MaxDD = %.2f%%\n",
            raw_res$summary$final_equity, raw_res$summary$max_dd_pct))
cat(sprintf("  G1_Soft10_Hard20 shock : Final Equity = $%.2f | MaxDD = %.2f%% | End State = %s\n",
            g1_res$summary$final_equity, g1_res$summary$max_dd_pct, g1_res$summary$end_state))

# --- Checkpoint 4: Reload Saved Dark Cyber Asset ------------------------------
rds_path <- file.path(lake, "models/klg31_01_guardrail_pareto_frontier.rds")
if (file.exists(rds_path)) {
  p_obj <- readRDS(rds_path)
  cat(sprintf("\n[4] Reloaded Dark Cyber ggplot asset (%s, %.2f MB) cleanly.\n",
              basename(rds_path), file.info(rds_path)$size / 1e6))
}
cat("\n*** Lab 31 Completed Successfully ***\n")
