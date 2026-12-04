# ==============================================================================
# Lab 49: 2026 ABS Challenge Regime & Live Hook-Survival Transfer (HA/ERA/F5)
# Companion to Study 49 (EXP-049 / ADR-047)
# ==============================================================================

library(mlbr)
library(arrow)
library(dplyr)

lake <- Sys.getenv("MLBR_LAKE_ROOT", "/mnt/storage/Rprojects/mlbr")

# 1. Inspect 2025 vs 2026 ABS 0.25-ft Boundary Compression
abs_tbl <- read_parquet(file.path(lake, "data/gold/mlb_2025_2026_abs_regime_audit.parquet"))
print(abs_tbl |> select(metric, est_2025, est_2026, delta_26_minus_25, z_stat, p_value))

# 2. Demonstrate mlbr::live_count_prop_prob() Poisson vs Negative Binomial Tails
cat("\nPoisson vs NB tail for obs=1, rem_mean=2.0, strike=3.5 (4+):\n")
cat("  Poisson (alpha=0.00):", round(mlbr::live_count_prop_prob(1, 2.0, 3.5, overdispersion = 0.00), 4), "\n")
cat("  NB      (alpha=0.39):", round(mlbr::live_count_prop_prob(1, 2.0, 3.5, overdispersion = 0.39), 4), "\n")

# 3. Inspect Live Model Skill & Execution Audit (KXMLBHA, KXMLBERA, KXMLBF5TOTAL)
skill_tbl <- read_parquet(file.path(lake, "data/gold/kalshi_2026_live_ha_era_f5_model_skill.parquet"))
exec_tbl  <- read_parquet(file.path(lake, "data/gold/kalshi_2026_live_ha_era_f5_execution_audit.parquet"))
print(skill_tbl |> select(series, split, n_quotes, med_spread_c, ll_base, ll_surv, ll_mkt))
print(exec_tbl |> filter(series == "KXMLBF5TOTAL_Locked_Test", slippage_c <= 1))
