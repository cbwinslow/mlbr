#!/usr/bin/env Rscript
# ==============================================================================
# Lab 76: Sim-v4 (c99-v4.0) — Pitch-Count & Hook-Hazard Coupled Simulator Lab
# Companion RStudio Work-Along to Study 76 (EXP-079 / ADR-078)
#
# Run from project root:
#   Rscript workbooks/lab76_sim_v4_pitch_count_hook_engine.R
# ==============================================================================

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(ggplot2)
})

cat("=== Lab 76: Sim-v4 (c99-v4.0) Pitch-Count & Hook-Hazard Simulator ===\n")
lake <- mlbr::default_lake()

# ------------------------------------------------------------------------------
# PART 1: Verify 1e-12 C99-vs-R Hook-Hazard Parity & Compare v3 vs v4 Live
# ------------------------------------------------------------------------------
c_hz <- .Call("C_eval_hook_hazard", 95.0, 6L, 2L, 1L, 1L, PACKAGE = "mlbr")
r_eoi <- stats::plogis(-8.707589860 + 0.061669449 * 95.0 + 0.001527389 * (95.0 - 60.0)^2 +
                       0.272192778 * 6 + 0.272022621 * 2 + 0.018247676 * 1)
r_mid <- stats::plogis(-10.30661590 + 0.08259563 * 95.0 - 0.07936443 * 6 +
                       0.23719128 * 2 + 1.49408378 * 1)
stopifnot(abs(c_hz[1] - r_eoi) < 1e-12, abs(c_hz[2] - r_mid) < 1e-12)
cat(sprintf("-> 1e-12 Parity PASS | At 95 pitches, Inn 6, 2 R: EOI=%.1f%%, Mid-Inn(reached)=%.1f%%\n",
            100 * c_hz[1], 100 * c_hz[2]))

# ------------------------------------------------------------------------------
# MENTOR CHECKPOINT 1:
# Why must EOI hook hazard be fit strictly on finished half-innings (finished_inn==1)
# instead of all `inning == last_sp_inn` rows?
# ------------------------------------------------------------------------------

# Compare a High-K/High-BB Strikeout Arm vs. a Low-K Groundball Arm in c99-v4.0
mk_lu <- function(tm) LineupSpec(team = tm, batters = lapply(1:9, function(i) BatterProfile(name = paste0(tm, i))))
sp_k  <- PitcherProfile(name = "High-K/BB Arm", k_rate = 0.30, bb_rate = 0.11, mean_bf = 22.5)
sp_gb <- PitcherProfile(name = "Pitch-to-Contact", k_rate = 0.16, bb_rate = 0.05, mean_bf = 22.5)

sim_v4 <- GameSimulator$new(
  away_sp = sp_gb, home_sp = sp_k,
  away_lineup = mk_lu("AWY"), home_lineup = mk_lu("HOM"),
  config = SimConfig(n_sims = 4000L, seed = 76L, sim_mode = "pitch_hook_v4",
                     tto_fatigue = TRUE, leverage_bullpen = TRUE)
)$simulate()

cat(sprintf("-> High-K/BB Arm:    mean Pitches=%.1f, Outs=%.1f, K=%.2f\n",
            sim_v4$mean_home_sp_pitches, sim_v4$mean_home_sp_outs, sim_v4$mean_home_sp_k))
cat(sprintf("-> Pitch-to-Contact: mean Pitches=%.1f, Outs=%.1f, K=%.2f\n",
            sim_v4$mean_away_sp_pitches, sim_v4$mean_away_sp_outs, sim_v4$mean_away_sp_k))

# ------------------------------------------------------------------------------
# MENTOR CHECKPOINT 2:
# Notice both starters have identical `mean_bf = 22.5`, yet Pitch-to-Contact
# records MORE outs in c99-v4.0! Why? (Hint: SO=4.85 & BB=5.42 pitches vs OUT=3.37)
# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# PART 2: Audit Locked 2026 Full-Season Benchmark (2,429 Games, 4,858 Outings)
# ------------------------------------------------------------------------------
sum_path <- file.path(lake, "data/processed/exp079_sim_v4_summary.parquet")
tel_path <- file.path(lake, "data/processed/exp079_sim_v4_telemetry_calib.parquet")
stopifnot(file.exists(sum_path), file.exists(tel_path))

exp79_sum <- arrow::read_parquet(sum_path)
exp79_tel <- arrow::read_parquet(tel_path)

cat("\n-> Locked 2026 OOS Date-Clustered Bootstrap Summary:\n")
print(exp79_sum |> select(engine, metric, v3_val, v4_val, delta, ci_lo, ci_hi, p_improve, pass_gate), n = 15)
cat("\n-> Telemetry Calibration (4,858 Outings):\n")
print(exp79_tel)

# ------------------------------------------------------------------------------
# PART 3: Render Dark Cyber Pitch-Count Distribution Comparison
# ------------------------------------------------------------------------------
pit_df <- bind_rows(
  tibble(arm = "High-K / High-BB Arm", pitches = sim_v4$draws$home_sp_pitches),
  tibble(arm = "Pitch-to-Contact Arm", pitches = sim_v4$draws$away_sp_pitches)
)
p_lab76 <- ggplot(pit_df, aes(x = pitches, fill = arm)) +
  geom_density(alpha = 0.45, color = "#e2e8f0", linewidth = 0.6) +
  scale_fill_manual(values = c("High-K / High-BB Arm" = "#38bdf8", "Pitch-to-Contact Arm" = "#10b981")) +
  labs(
    title = "Lab 76 Diagnostic: c99-v4.0 Simulated Starter Pitch-Count Distributions",
    subtitle = "4,000 simulated games | Identical mean_bf = 22.5, different pitch efficiency",
    x = "Starter Pitch Count at Hook",
    y = "Density",
    fill = "Starter Archetype"
  ) +
  mlbr::theme_cyber() +
  theme(
    plot.background  = element_rect(fill = "#090d16", color = NA),
    panel.background = element_rect(fill = "#111827", color = NA),
    legend.position  = "bottom"
  )

out_png <- file.path(tempdir(), "lab76_v4_pitch_dist.png")
ggsave(out_png, plot = p_lab76, width = 9, height = 5.2, dpi = 300, bg = "#090d16")
cat("-> Saved student Dark Cyber diagnostic PNG:", out_png, "\n")

# ------------------------------------------------------------------------------
# MENTOR CHECKPOINT 3:
# Inspect Starter Outs CRPS (-262 bps, p=1.000) and Starter K CRPS (-34.8 bps,
# p=0.990) vs Full-Game Win LogLoss (+3.7 bps, neutral). Why does pitch-count
# hook coupling help starter prop distributions much more than full-game ML?
# ------------------------------------------------------------------------------
cat("=== Lab 76 Complete ===\n")
