# ==============================================================================
# Lab 77: Sequencing Entropy+ & Counterfactual Pitch Selection (EXP-080)
# Companion to Study 77 (`site/analyses/77_sequencing_entropy_plus.qmd`)
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(dplyr)
  library(arrow)
  library(ggplot2)
})

# ------------------------------------------------------------------------------
# 1. Connect to the Data Lake (Dynamic Path Resolution)
# ------------------------------------------------------------------------------
lake <- mlbr::default_lake()
con  <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '8GB';")

# ------------------------------------------------------------------------------
# 2. Query Secular Trend & Count-State Entropy from PitchNet v2.1
# ------------------------------------------------------------------------------
secular_ent <- DBI::dbGetQuery(con, "
  SELECT game_year,
         COUNT(*) AS n_pitches,
         ROUND(AVG(pn21_next_entropy), 3) AS mean_entropy,
         ROUND(AVG(pn21_next_top1_p), 3) AS mean_top1_p
  FROM v_statcast_pitchnet_v21
  WHERE game_type = 'R' AND game_year BETWEEN 2020 AND 2026
  GROUP BY game_year
  ORDER BY game_year
")
print(secular_ent)

# MENTOR CHECKPOINT 1:
# Why did mean_entropy rise from 1.234 nats (2021) to 1.348 nats (2026),
# and why must we normalize entropy by active arsenal size K before ranking pitchers?

# ------------------------------------------------------------------------------
# 3. Inspect Gold EXP-080 Leaderboard, Battery Variance & Locked 2026 OOS Gate
# ------------------------------------------------------------------------------
lb_path  <- file.path(lake, "data/processed/exp080_sequencing_entropy_leaderboard.parquet")
vc_path  <- file.path(lake, "data/processed/exp080_sequencing_entropy_variance.parquet")
oos_path <- file.path(lake, "data/processed/exp080_sequencing_entropy_oos_2026.parquet")

lb  <- arrow::read_parquet(lb_path)
vc  <- arrow::read_parquet(vc_path)
oos <- arrow::read_parquet(oos_path)

cat("\n=== Battery Variance Decomposition (mlbr_crossed_re_fit) ===\n")
print(vc)

cat("\n=== Locked 2026 OOS Incremental Validation ===\n")
print(oos)

# MENTOR CHECKPOINT 2:
# Catcher alone explains only 0.43% of sequencing variance, while Pitcher:Catcher
# battery pairing explains 15.8%. What does this imply about how MLB pitch-calling
# game plans are constructed?

# ------------------------------------------------------------------------------
# 4. Dark Cyber Visualization: Sequencing Entropy+ vs Sequencing IQ+ (2026)
# ------------------------------------------------------------------------------
lb_2026 <- lb |>
  filter(game_year == 2026, n_pitches >= 1000, is.finite(seq_entropy_plus), is.finite(seq_iq_plus))

p_lab77 <- ggplot(lb_2026, aes(x = seq_entropy_plus, y = seq_iq_plus, color = pn21_rv_100)) +
  geom_hline(yintercept = 100, color = "#94a3b8", linetype = "dashed") +
  geom_vline(xintercept = 100, color = "#94a3b8", linetype = "dashed") +
  geom_point(alpha = 0.8, size = 2.6) +
  scale_color_gradient(low = "#10b981", high = "#f43f5e", name = "PitchNet RV\n(R/100)") +
  labs(
    title = "Lab 77: 2026 Sequencing Entropy+ vs. Sequencing IQ+ (>= 1,000 Pitches)",
    subtitle = "Top-right quadrant: unpredictable AND context-optimal pitch selection (e.g., Drew Rasmussen)",
    x = "Sequencing Entropy+ (Arsenal- & Count-Normalized)",
    y = "Sequencing IQ+ (Counterfactual Selection Gain)"
  ) +
  theme_minimal() +
  theme(
    plot.background = element_rect(fill = "#090d16", color = NA),
    panel.background = element_rect(fill = "#111827", color = NA),
    panel.grid.major = element_line(color = "#1e293b"),
    panel.grid.minor = element_blank(),
    text = element_text(color = "#e2e8f0"),
    axis.text = element_text(color = "#94a3b8"),
    plot.title = element_text(color = "#38bdf8", face = "bold")
  )
print(p_lab77)

# MENTOR CHECKPOINT 3:
# Explain why raw Sequencing Entropy+ has a POSITIVE coefficient (+0.0087) on
# next-season FIP while Sequencing IQ+ has a NEGATIVE coefficient (-0.0018).
# Hint: compare dominant power pitchers vs. pitch-to-contact craft pitchers!
