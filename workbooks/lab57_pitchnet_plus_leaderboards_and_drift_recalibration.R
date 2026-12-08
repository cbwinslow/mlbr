#!/usr/bin/env Rscript
# ==============================================================================
# WORKBOOK LAB 57: PitchNet+ Neural Leaderboards & Causal CSW Drift Recalibration
# ==============================================================================
# Companion to Study 57 (EXP-057 / ADR-055 / ADR-056).
# Uses the 18th & 19th native DuckDB views (`v_statcast_pitchnet` &
# `v_pitchnet_checkpoints`) over 4.96M Hawk-Eye pitches (2020-2026).
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(duckdb)
  library(dplyr)
  library(ggplot2)
})

lake <- mlbr::default_lake()
con  <- mlbr::lake_duckdb(lake = lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")

# --- SECTION 1: Query Secular CSW & Whiff Drift Across 4.96M Pitches ----------
secular <- DBI::dbGetQuery(con, "
  SELECT
    CAST(game_year AS INTEGER) AS game_year,
    COUNT(*) AS n_pitches,
    AVG(pn_p_csw) AS pred_csw,
    AVG(pn_p_csw + pn_csw_surprise) AS act_csw,
    AVG(pn_csw_surprise) * 100.0 AS csw_bias_pp,
    AVG(pn_whiff_surprise) * 100.0 AS whiff_bias_pp
  FROM v_statcast_pitchnet
  GROUP BY 1
  ORDER BY 1
")
print(secular)

# MENTOR CHECKPOINT 1:
# Why does `csw_bias_pp` shift monotonically from +1.25 pp (2020) to -0.98 pp (2025)
# and -0.70 pp (2026)? Compare this with EXP-012 (umpire zone tightening) and
# EXP-049 (2026 ABS Challenge boundary compression).

# --- SECTION 2: Compute 2026 OOS PitchNet+ Pitcher Leaderboard ----------------
lb26 <- DBI::dbGetQuery(con, "
  SELECT
    CAST(pn.pitcher AS BIGINT) AS pitcher_id,
    COALESCE(MAX(cw.name_first || ' ' || cw.name_last), CAST(ANY_VALUE(pn.pitcher) AS VARCHAR)) AS pitcher_name,
    COUNT(*) AS n_pitches,
    AVG(pn.pn_p_csw) AS pn_csw,
    AVG(pn.pn_p_whiff_all) AS pn_whiff,
    SUM(pn.pn_csw_surprise) / (COUNT(*) + 500.0) AS exec_eb
  FROM v_statcast_pitchnet pn
  LEFT JOIN v_chadwick_register cw ON pn.pitcher = cw.key_mlbam
  WHERE pn.game_year = 2026
  GROUP BY 1
  HAVING COUNT(*) >= 500
") |>
  mutate(
    pn_csw_plus   = 100 + 10 * (pn_csw - mean(pn_csw)) / sd(pn_csw),
    pn_whiff_plus = 100 + 10 * (pn_whiff - mean(pn_whiff)) / sd(pn_whiff),
    pn_exec_plus  = 100 + 10 * (exec_eb - mean(exec_eb)) / sd(exec_eb)
  ) |>
  arrange(desc(pn_csw_plus))

print(head(lb26, 15))

# MENTOR CHECKPOINT 2:
# Inspect pitchers with high `pn_csw_plus` (>115) vs high `pn_exec_plus` (>110).
# Why does `pn_exec_plus` still exhibit r = 0.56 YoY stability across 2025->2026?

# --- SECTION 3: Strictly Causal Online Logit Recalibration (2026 OOS) ---------
logit_c <- function(p) { pc <- pmin(pmax(p, 1e-6), 1 - 1e-6); log(pc / (1 - pc)) }

daily26 <- DBI::dbGetQuery(con, "
  SELECT
    CAST(game_date AS DATE) AS game_date,
    COUNT(*) AS n_p,
    SUM(pn_p_csw + pn_csw_surprise) AS sum_y,
    SUM(pn_p_csw) AS sum_p
  FROM v_statcast_pitchnet
  WHERE game_year = 2026
  GROUP BY 1
  ORDER BY 1
") |>
  mutate(
    cum_n = cumsum(n_p) - n_p,
    cum_y = cumsum(sum_y) - sum_y,
    cum_p = cumsum(sum_p) - sum_p,
    delta_logit = logit_c((cum_y + 5000 * 0.287) / (cum_n + 5000)) -
                  logit_c((cum_p + 5000 * 0.287) / (cum_n + 5000))
  )

p_lab57 <- ggplot(daily26, aes(x = game_date, y = delta_logit)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8") +
  geom_line(color = "#38bdf8", linewidth = 1.0) +
  labs(
    title    = "Lab 57: Strictly Causal 2026 Daily PitchNet CSW Logit Intercept Tracker (N0 = 5,000)",
    subtitle = "Computed strictly from prior-day pitches (game_date < t); zero same-day leakage",
    x        = "2026 Game Date",
    y        = "Online Logit Shift (delta_t)"
  ) +
  mlbr::theme_cyber()

out_png <- file.path(lake, "models", "lab57_causal_logit_drift_tracker.png")
ggsave(out_png, p_lab57, width = 9, height = 5, dpi = 300, bg = "#090d16")
cat("Saved Dark Cyber Lab 57 diagnostic plot:", out_png, "\n")

# MENTOR CHECKPOINT 3:
# Verify that `delta_logit[1] == 0` on Opening Day. What happens if you increase
# N0 from 5,000 to 50,000 pitches? How does that trade off early-season variance vs bias?
