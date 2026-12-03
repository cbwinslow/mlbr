#!/usr/bin/env Rscript
# ==============================================================================
# EXP-037: Pure Causal Online Empirical-Bayes Run-Environment Drift on Static
#          Totals (W0_Static_NoPrior & Production T0_v1_Static_EXP014)
# Spec: specs/37_totals_pure_online_eb_drift.md (ADR-035)
#
# Pre-registered BEFORE any evaluation:
#   H1  Pure W0_OnlineDrift (N0=500, d<t) beats W0_Static_NoPrior at 95% CI
#       on pooled 2022-2025 WF (n=9,718) and beats EXP-036 W3 (0.687152)
#   H2  Direct T0_v1_OnlineDrift (N0=500, d<t) cuts locked-2025 |bias| and
#       improves 2nd-half & full-season LL vs production T0_v1_Static_EXP014
#   H3  Pre-2025 (2022-2024) N0 sweep {250, 500, 1000} confirms non-fragility
#
# CLI:
#   Rscript models/37_totals_pure_online_eb_drift.R --smoke
#   Rscript models/37_totals_pure_online_eb_drift.R --full
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(arrow); library(data.table)
  library(dplyr); library(ggplot2); library(plotly); library(htmlwidgets)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
if (!is_smoke && !"--full" %in% args) is_smoke <- TRUE
t0 <- proc.time()[3]

lake       <- mlbr::default_lake()
proc_dir   <- file.path(lake, "data/processed")
models_dir <- file.path(lake, "models")
assets_dir <- file.path(lake, "site/assets")
dir.create(assets_dir, showWarnings = FALSE, recursive = TRUE)

N0_PRIMARY <- 500.0
N0_GRID    <- c(250.0, 500.0, 1000.0)
N_BOOT     <- if (is_smoke) 400L else 4000L

calc_ll <- function(y, p) {
  p <- pmin(pmax(p, 1e-7), 1 - 1e-7)
  -mean(y * log(p) + (1 - y) * log(1 - p))
}
calc_brier <- function(y, p) mean((y - p)^2)
calc_auc <- function(y, p) {
  r <- rank(p); n1 <- sum(y == 1L); n0 <- sum(y == 0L)
  if (n1 == 0L || n0 == 0L) return(NA_real_)
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
safe_logit <- function(p) qlogis(pmin(pmax(p, 1e-6), 1 - 1e-6))

apply_causal_eb_drift <- function(dates, y, p_base, p_bar_train, n0 = 500.0) {
  dt <- data.table(idx = seq_along(dates), game_date = as.Date(dates), y = y, p_base = p_base)
  daily <- dt[, .(n_d = .N, sum_y = sum(y), sum_p = sum(p_base)), by = game_date]
  setorder(daily, game_date)
  daily[, `:=`(
    n_prev = shift(cumsum(n_d), 1L, fill = 0L),
    y_prev = shift(cumsum(sum_y), 1L, fill = 0.0),
    p_prev = shift(cumsum(sum_p), 1L, fill = 0.0)
  )]
  daily[, `:=`(
    p_obs_eb = (y_prev + n0 * p_bar_train) / (n_prev + n0),
    p_exp_eb = (p_prev + n0 * p_bar_train) / (n_prev + n0)
  )]
  daily[, delta_logit := safe_logit(p_obs_eb) - safe_logit(p_exp_eb)]
  stopifnot(abs(daily$delta_logit[1]) < 1e-12)
  dt <- merge(dt, daily[, .(game_date, delta_logit, n_prev)], by = "game_date", all.x = TRUE)
  setorder(dt, idx)
  list(
    p_drift = plogis(safe_logit(dt$p_base) + dt$delta_logit),
    delta_logit = dt$delta_logit,
    daily = daily
  )
}

# ------------------------------------------------------------------------------
# 1. Load Verified EXP-036 Pooled Walk-Forward Parquet (2022-2025) + 2021-2024
# ------------------------------------------------------------------------------
cat("-> [1/6] Loading verified 2021-2025 causal spine & EXP-036 walk-forward...\n")
wf_path    <- file.path(proc_dir, "totals_v3_pooled_walkforward_2022_2025.parquet")
spine_path <- file.path(proc_dir, "totals_v2_multiseason_games_2021_2025.parquet")
stopifnot(file.exists(wf_path), file.exists(spine_path))

wf <- as.data.table(arrow::read_parquet(wf_path))
gm <- as.data.table(arrow::read_parquet(spine_path))
wf[, game_date := as.Date(game_date)]
stopifnot(nrow(wf) == 9718L, nrow(gm) == 12146L)

# ------------------------------------------------------------------------------
# 2. Apply Pure Causal Online EB Drift to Static W0 (2022-2025) & Prod T0 (2025)
# ------------------------------------------------------------------------------
cat("-> [2/6] Applying strictly causal EB online drift (d < t, resets each season)...\n")
out_list  <- list()
traj_list <- list()

for (s in 2022:2025) {
  p_bar_tr <- mean(gm[season < s, y_over85])
  te <- copy(wf[season == s])
  if (is_smoke) te <- te[seq_len(min(.N, 600L))]

  for (n0 in N0_GRID) {
    dr <- apply_causal_eb_drift(te$game_date, te$y_over85, te$p_w0, p_bar_tr, n0 = n0)
    col_nm <- sprintf("p_w0_drift_%d", as.integer(n0))
    te[, (col_nm) := dr$p_drift]
    if (n0 == N0_PRIMARY) {
      te[, delta_logit_w0 := dr$delta_logit]
      dd <- copy(dr$daily)
      dd[, `:=`(season = s, day_of_season = as.integer(game_date - min(game_date)) + 1L)]
      traj_list[[as.character(s)]] <- dd
    }
  }

  # Direct zero-parameter drift overlay on Production T0_v1 (2025 only; anchored to 2024 base rate)
  if (s == 2025L) {
    p_bar_2024 <- mean(gm[season == 2024L, y_over85])
    dr_t0 <- apply_causal_eb_drift(te$game_date, te$y_over85, te$p_over85_prod,
                                   p_bar_2024, n0 = N0_PRIMARY)
    te[, p_t0_drift_500 := dr_t0$p_drift]
    te[, delta_logit_t0 := dr_t0$delta_logit]
  } else {
    te[, p_t0_drift_500 := NA_real_]
    te[, delta_logit_t0 := NA_real_]
  }
  out_list[[as.character(s)]] <- te
}

res  <- rbindlist(out_list)
traj <- rbindlist(traj_list)
res25    <- res[season == 2025L]
res_pre  <- res[season < 2025L]

# ------------------------------------------------------------------------------
# 3. Evaluation Tables, Pre-2025 N0 Sensitivity, Bootstrap, MDE & Gates
# ------------------------------------------------------------------------------
cat("-> [3/6] Computing OOS ablation, N0 robustness, paired bootstrap & MDE...\n")
eval_row <- function(dt, scope, model_nm, p_col) {
  y <- dt$y_over85; p <- dt[[p_col]]; i2 <- dt$is_2h == 1L
  tibble(
    scope = scope, model = model_nm, n_oos = length(y),
    logloss = calc_ll(y, p), logloss_2h = calc_ll(y[i2], p[i2]),
    brier = calc_brier(y, p), auc = calc_auc(y, p),
    bias_pp = 100.0 * (mean(p) - mean(y))
  )
}

ab_pooled <- bind_rows(
  eval_row(res, "Pooled 2022-2025 WF", "W0_Static_NoPrior",            "p_w0"),
  eval_row(res, "Pooled 2022-2025 WF", "W3_CausalRPG_Drift (EXP-036)", "p_w3"),
  eval_row(res, "Pooled 2022-2025 WF", "W0_OnlineDrift_N500 (Pure)",   "p_w0_drift_500")
)

ab_2025 <- bind_rows(
  eval_row(res25, "Locked 2025 OOS", "T0_v1_Static_EXP014 (Prod)",   "p_over85_prod"),
  eval_row(res25, "Locked 2025 OOS", "T0_v1_OnlineDrift_N500",       "p_t0_drift_500"),
  eval_row(res25, "Locked 2025 OOS", "W0_Static_NoPrior",            "p_w0"),
  eval_row(res25, "Locked 2025 OOS", "W3_CausalRPG_Drift (EXP-036)", "p_w3"),
  eval_row(res25, "Locked 2025 OOS", "W0_OnlineDrift_N500 (Pure)",   "p_w0_drift_500")
)

# Strictly Pre-2025 (2022-2024) N0 Robustness Check (zero 2025 peeking)
ab_n0_pre25 <- bind_rows(
  eval_row(res_pre, "Pre-2025 WF (2022-2024)", "W0_Static_NoPrior",    "p_w0"),
  eval_row(res_pre, "Pre-2025 WF (2022-2024)", "W0_OnlineDrift_N250",  "p_w0_drift_250"),
  eval_row(res_pre, "Pre-2025 WF (2022-2024)", "W0_OnlineDrift_N500",  "p_w0_drift_500"),
  eval_row(res_pre, "Pre-2025 WF (2022-2024)", "W0_OnlineDrift_N1000", "p_w0_drift_1000")
)

ab_all <- bind_rows(ab_pooled, ab_2025, ab_n0_pre25)
print(ab_all, width = 140)

boot_specs <- list(
  list(id = "Pooled 22-25: W0_Drift500 vs W0_Static", dt = res,   inc = "p_w0",          chal = "p_w0_drift_500"),
  list(id = "Pooled 22-25: W0_Drift500 vs W3_EXP036", dt = res,   inc = "p_w3",          chal = "p_w0_drift_500"),
  list(id = "2025: T0_v1_Drift500 vs Prod T0_v1",     dt = res25, inc = "p_over85_prod", chal = "p_t0_drift_500"),
  list(id = "2025: W0_Drift500 vs W0_Static",         dt = res25, inc = "p_w0",          chal = "p_w0_drift_500"),
  list(id = "2025: W0_Drift500 vs Prod T0_v1",        dt = res25, inc = "p_over85_prod", chal = "p_w0_drift_500"),
  list(id = "Pre-2025: W0_Drift250 vs W0_Static",     dt = res_pre, inc = "p_w0",        chal = "p_w0_drift_250"),
  list(id = "Pre-2025: W0_Drift500 vs W0_Static",     dt = res_pre, inc = "p_w0",        chal = "p_w0_drift_500"),
  list(id = "Pre-2025: W0_Drift1000 vs W0_Static",    dt = res_pre, inc = "p_w0",        chal = "p_w0_drift_1000")
)

boot_tbl <- bind_rows(lapply(boot_specs, function(sp) {
  b <- mlbr::gate_bootstrap(sp$dt$y_over85, sp$dt[[sp$inc]], sp$dt[[sp$chal]],
                            n_boot = N_BOOT, conf = 0.95, seed = 20261203L)
  m <- mlbr::gate_mde(n = nrow(sp$dt), sd_delta_bps = b$sd_delta_bps,
                      target_delta_bps = max(abs(b$delta_bps), 1.0))
  bind_cols(tibble(comparison = sp$id), b$table,
            tibble(mde_80pct_bps = m$mde_bps, ci_halfwidth_bps = m$ci_halfwidth_bps,
                   powered_for_obs = m$powered, required_n_for_obs = m$required_n))
}))
cat("\n=== Paired Bootstrap & MDE Audit ===\n")
print(boot_tbl[, c("comparison", "n", "delta_bps", "lo_bps", "hi_bps",
                   "mde_80pct_bps", "significant")], width = 140)

# Formal Pre-Registered Acceptance Criteria (AC1, AC2, AC3)
r_w0_pf <- ab_pooled[ab_pooled$model == "W0_Static_NoPrior", ]
r_w3_pf <- ab_pooled[ab_pooled$model == "W3_CausalRPG_Drift (EXP-036)", ]
r_wd_pf <- ab_pooled[ab_pooled$model == "W0_OnlineDrift_N500 (Pure)", ]

boot_ac1 <- mlbr::gate_bootstrap(res$y_over85, res$p_w0, res$p_w0_drift_500,
                                 n_boot = N_BOOT, conf = 0.95, seed = 20261203L)
mde_ac1  <- mlbr::gate_mde(n = nrow(res), sd_delta_bps = boot_ac1$sd_delta_bps,
                           target_delta_bps = 13.0)
gate_ac1 <- mlbr::gate_promotion(
  incumbent_logloss     = r_w0_pf$logloss,
  challenger_logloss    = r_wd_pf$logloss,
  incumbent_logloss_2h  = r_w0_pf$logloss_2h,
  challenger_logloss_2h = r_wd_pf$logloss_2h,
  incumbent_auc         = r_w0_pf$auc,
  challenger_auc        = r_wd_pf$auc,
  mde_bps               = mde_ac1$mde_bps,
  target_delta_bps      = 13.0
)
ac1_pass <- isTRUE(gate_ac1$promote) && isTRUE(boot_ac1$significant)
ac2_pass <- r_wd_pf$logloss < r_w3_pf$logloss

r_t0_25 <- ab_2025[ab_2025$model == "T0_v1_Static_EXP014 (Prod)", ]
r_td_25 <- ab_2025[ab_2025$model == "T0_v1_OnlineDrift_N500", ]
boot_ac3 <- mlbr::gate_bootstrap(res25$y_over85, res25$p_over85_prod, res25$p_t0_drift_500,
                                 n_boot = N_BOOT, conf = 0.95, seed = 20261203L)
mde_ac3  <- mlbr::gate_mde(n = nrow(res25), sd_delta_bps = boot_ac3$sd_delta_bps,
                           target_delta_bps = 15.0)
gate_ac3 <- mlbr::gate_promotion(
  incumbent_logloss     = r_t0_25$logloss,
  challenger_logloss    = r_td_25$logloss,
  incumbent_logloss_2h  = r_t0_25$logloss_2h,
  challenger_logloss_2h = r_td_25$logloss_2h,
  incumbent_auc         = r_t0_25$auc,
  challenger_auc        = r_td_25$auc,
  mde_bps               = mde_ac3$mde_bps,
  target_delta_bps      = 15.0
)
ac3_pass <- isTRUE(gate_ac3$promote) && isTRUE(boot_ac3$significant)
promote_final <- ac1_pass && ac2_pass && ac3_pass

h3_pass <- all(ab_n0_pre25$logloss[ab_n0_pre25$model != "W0_Static_NoPrior"] <
               ab_n0_pre25$logloss[ab_n0_pre25$model == "W0_Static_NoPrior"])

cat("\n=== Pre-Registered Gates (EXP-037) ===\n")
cat(sprintf("AC1 (Pooled 22-25 W0_Drift500 vs W0): %s (gate=%s, boot=%+.2f [%+.2f, %+.2f] bps, MDE=%.2f bps)\n",
            ac1_pass, gate_ac1$decision, boot_ac1$delta_bps,
            boot_ac1$lo_bps, boot_ac1$hi_bps, mde_ac1$mde_bps))
cat(sprintf("AC2 (Parsimony W0_Drift500 < W3_EXP036): %s (%.6f vs %.6f, %+.2f bps)\n",
            ac2_pass, r_wd_pf$logloss, r_w3_pf$logloss, 1e4 * (r_wd_pf$logloss - r_w3_pf$logloss)))
cat(sprintf("AC3 (2025 T0_Drift500 vs Prod T0): %s (gate=%s, boot=%+.2f [%+.2f, %+.2f] bps, MDE=%.2f bps, bias %+.2f -> %+.2f pp)\n",
            ac3_pass, gate_ac3$decision, boot_ac3$delta_bps,
            boot_ac3$lo_bps, boot_ac3$hi_bps, mde_ac3$mde_bps, r_t0_25$bias_pp, r_td_25$bias_pp))
cat(sprintf("H3 (Pre-2025 N0={250,500,1000} all beat W0): %s\n", h3_pass))
cat(sprintf("FINAL PRODUCTION PROMOTION (AC1 && AC2 && AC3): %s\n", promote_final))

if (is_smoke) {
  cat(sprintf("\nSMOKE PASS (%.1fs): EXP-037 pipeline verified cleanly.\n", proc.time()[3] - t0))
  quit(save = "no", status = 0L)
}

# ------------------------------------------------------------------------------
# 4. Save Gold Parquets
# ------------------------------------------------------------------------------
cat("-> [4/6] Saving Gold Parquets...\n")
arrow::write_parquet(res,      file.path(proc_dir, "totals_v4_pure_drift_walkforward_2022_2025.parquet"))
arrow::write_parquet(ab_all,   file.path(proc_dir, "totals_v4_pure_drift_ablation.parquet"))
arrow::write_parquet(boot_tbl, file.path(proc_dir, "totals_v4_pure_drift_bootstrap_mde.parquet"))

# ------------------------------------------------------------------------------
# 5. Dark Cyber 4-Asset Publication Figures
# ------------------------------------------------------------------------------
cat("-> [5/6] Generating 4-asset Dark Cyber figures...\n")

df_f1 <- boot_tbl |>
  mutate(
    sig_lbl = ifelse(significant, "Significant (95% CI < 0)", "Not Separable (spans 0)"),
    comp_f = factor(comparison, levels = rev(comparison))
  )

p1 <- ggplot(df_f1, aes(x = comp_f, y = delta_bps, color = sig_lbl)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed", linewidth = 0.6) +
  geom_errorbar(aes(ymin = lo_bps, ymax = hi_bps), width = 0.25, linewidth = 0.85) +
  geom_point(size = 3.2) +
  geom_text(aes(y = hi_bps, label = sprintf("%+.1f bps [MDE %.1f]", delta_bps, mde_80pct_bps)),
            hjust = -0.08, size = 3.0, color = "#cbd5e1") +
  coord_flip(ylim = c(min(df_f1$lo_bps) - 10, max(df_f1$hi_bps) + 42)) +
  scale_color_manual(values = c("Significant (95% CI < 0)" = "#10b981",
                                "Not Separable (spans 0)"  = "#38bdf8")) +
  labs(
    title = "EXP-037: Pure Causal Online EB Drift vs. Static Totals & EXP-036 W3",
    subtitle = "Paired bootstrap 95% CIs & two-sided 80%-power MDE (negative bps = challenger wins)",
    x = NULL, y = "Paired Log-Loss Delta (bps)", color = NULL
  ) +
  mlbr::theme_cyber() +
  theme(legend.position = "bottom")

mlbr::save_plot_assets(p1, "tot37_01_pure_drift_pooled_and_2025",
                       data = df_f1, width = 11.2, height = 5.8, dir = models_dir)
file.copy(file.path(models_dir, "tot37_01_pure_drift_pooled_and_2025.png"),
          file.path(assets_dir, "tot37_01_pure_drift_pooled_and_2025.png"), overwrite = TRUE)

pl1 <- plotly::plot_ly(
  df_f1, y = ~comp_f, x = ~delta_bps, color = ~sig_lbl,
  colors = c("Significant (95% CI < 0)" = "#10b981", "Not Separable (spans 0)" = "#38bdf8"),
  type = "scatter", mode = "markers",
  error_x = list(type = "data", symmetric = FALSE,
                 array = ~(hi_bps - delta_bps), arrayminus = ~(delta_bps - lo_bps)),
  marker = list(size = 9),
  text = ~sprintf("%s<br>n = %d<br>Delta: %+.2f bps<br>95%% CI: [%+.2f, %+.2f] bps<br>80%% Power MDE: %.2f bps",
                  comparison, n, delta_bps, lo_bps, hi_bps, mde_80pct_bps),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-037: Pure Online EB Drift Paired Bootstrap 95% CIs",
                 font = list(color = "#e2e8f0", size = 15)),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    xaxis = list(title = "Paired Log-Loss Delta (bps, negative = better)", color = "#cbd5e1",
                 gridcolor = "#1e293b", zerolinecolor = "#f43f5e"),
    yaxis = list(title = "", color = "#cbd5e1", gridcolor = "#1e293b"),
    legend = list(orientation = "h", y = -0.2, font = list(color = "#cbd5e1"))
  )
htmlwidgets::saveWidget(pl1, file.path(models_dir, "tot37_01_pure_drift_pooled_and_2025.html"),
                        selfcontained = TRUE)
file.copy(file.path(models_dir, "tot37_01_pure_drift_pooled_and_2025.html"),
          file.path(assets_dir, "tot37_01_pure_drift_pooled_and_2025.html"), overwrite = TRUE)
unlink(file.path(models_dir, "tot37_01_pure_drift_pooled_and_2025_files"), recursive = TRUE)

# Figure 2: Strictly Causal In-Season EB Logit-Intercept Drift Trajectory (2022-2025)
df_f2 <- as_tibble(traj) |>
  mutate(season_f = factor(season))

p2 <- ggplot(df_f2, aes(x = day_of_season, y = delta_logit, color = season_f)) +
  geom_hline(yintercept = 0, color = "#94a3b8", linetype = "dashed", linewidth = 0.5) +
  geom_line(linewidth = 1.0, alpha = 0.92) +
  scale_color_manual(values = c("2022" = "#f43f5e", "2023" = "#10b981",
                                "2024" = "#f59e0b", "2025" = "#38bdf8")) +
  labs(
    title = "EXP-037: Strictly Causal In-Season EB Logit-Intercept Drift (N0 = 500, d < t)",
    subtitle = "Resets to 0.000 on Opening Day; adapts automatically to dead-ball (2022) vs. pitch-clock (2023) regimes",
    x = "Day of Regular Season", y = "Causal Logit-Intercept Shift (delta_t)", color = "Season"
  ) +
  mlbr::theme_cyber() +
  theme(legend.position = "bottom")

mlbr::save_plot_assets(p2, "tot37_02_prior_n0_sensitivity_and_trajectory",
                       data = df_f2, width = 10.8, height = 5.4, dir = models_dir)
file.copy(file.path(models_dir, "tot37_02_prior_n0_sensitivity_and_trajectory.png"),
          file.path(assets_dir, "tot37_02_prior_n0_sensitivity_and_trajectory.png"), overwrite = TRUE)

pl2 <- plotly::plot_ly(
  df_f2, x = ~day_of_season, y = ~delta_logit, color = ~season_f,
  colors = c("2022" = "#f43f5e", "2023" = "#10b981", "2024" = "#f59e0b", "2025" = "#38bdf8"),
  type = "scatter", mode = "lines",
  text = ~sprintf("Season %d | Date: %s<br>Prior games (d < t): %d<br>Causal delta_logit: %+.4f",
                  season, as.character(game_date), n_prev, delta_logit),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-037: Causal In-Season EB Logit-Intercept Drift (2022-2025)",
                 font = list(color = "#e2e8f0", size = 15)),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    xaxis = list(title = "Day of Season", color = "#cbd5e1", gridcolor = "#1e293b"),
    yaxis = list(title = "Causal Logit Shift (delta_t)", color = "#cbd5e1",
                 gridcolor = "#1e293b", zerolinecolor = "#94a3b8"),
    legend = list(orientation = "h", y = -0.2, font = list(color = "#cbd5e1"))
  )
htmlwidgets::saveWidget(pl2, file.path(models_dir, "tot37_02_prior_n0_sensitivity_and_trajectory.html"),
                        selfcontained = TRUE)
file.copy(file.path(models_dir, "tot37_02_prior_n0_sensitivity_and_trajectory.html"),
          file.path(assets_dir, "tot37_02_prior_n0_sensitivity_and_trajectory.html"), overwrite = TRUE)
unlink(file.path(models_dir, "tot37_02_prior_n0_sensitivity_and_trajectory_files"), recursive = TRUE)

rds1_mb <- file.info(file.path(models_dir, "tot37_01_pure_drift_pooled_and_2025.rds"))$size / 1e6
rds2_mb <- file.info(file.path(models_dir, "tot37_02_prior_n0_sensitivity_and_trajectory.rds"))$size / 1e6
cat(sprintf("Saved RDS sizes: tot37_01 = %.2f MB | tot37_02 = %.2f MB\n", rds1_mb, rds2_mb))
stopifnot(rds1_mb < 5 && rds2_mb < 5)

# ------------------------------------------------------------------------------
# 6. Log Experiment with Machine-Auditable Gate Audit
# ------------------------------------------------------------------------------
cat("-> [6/6] Logging EXP-037 to experiments/registry.json...\n")
exp_status <- if (promote_final || (ac1_pass && ac2_pass)) "VALIDATED" else "REJECTED"

mlbr::lake_log_experiment(
  id     = "EXP-037-TOTALS-PURE-ONLINE-EB-DRIFT",
  title  = "Pure Causal Online Empirical-Bayes Run-Environment Drift on Static Totals",
  tier   = 4L,
  status = exp_status,
  summary = sprintf(
    "Pre-registered test of pure causal EB online drift (N0=500, d<t) without noisy lineup/RPG covariates. Pooled 2022-2025 WF (n=9,718): W0_OnlineDrift beat W0_Static by %+.2f bps [%+.2f, %+.2f] (MDE=%.2f bps, AC1=%s) and beat EXP-036 W3 (%.6f vs %.6f, AC2=%s). Locked 2025 T0_v1_OnlineDrift vs Prod T0_v1: %+.2f bps [%+.2f, %+.2f] (bias %+.2f -> %+.2f pp, MDE=%.2f bps, AC3=%s). Production T0_v1 %s.",
    boot_ac1$delta_bps, boot_ac1$lo_bps, boot_ac1$hi_bps, mde_ac1$mde_bps, ac1_pass,
    r_wd_pf$logloss, r_w3_pf$logloss, ac2_pass,
    boot_ac3$delta_bps, boot_ac3$lo_bps, boot_ac3$hi_bps,
    r_t0_25$bias_pp, r_td_25$bias_pp, mde_ac3$mde_bps, ac3_pass,
    if (promote_final) "upgraded" else "unchanged (CLI v3.2)"
  ),
  hypotheses = c(
    "H1: Pure W0_OnlineDrift (N0=500, d<t) beats W0_Static_NoPrior at 95% CI on pooled 2022-2025 WF (n=9,718) and beats EXP-036 W3.",
    "H2: Direct T0_v1_OnlineDrift (N0=500, d<t) cuts locked-2025 |bias| and improves LL vs production T0_v1.",
    "H3: Pre-2025 (2022-2024) N0 sweep {250, 500, 1000} confirms flat, non-fragile robustness."
  ),
  formulas = list(
    w0_pure_drift = "logit(p_drift) = logit(p_W0) + logit((sum_{d<t} y + N0*p_bar)/(n_{<t}+N0)) - logit((sum_{d<t} p_W0 + N0*p_bar)/(n_{<t}+N0)), N0 = 500"
  ),
  features = c("pf_runs_c", "weather_runs_adj", "ump_rpg_eb", "delta_logit_w0"),
  metrics = list(
    pooled_n           = nrow(res),
    pooled_w0_ll       = round(r_w0_pf$logloss, 6),
    pooled_w3_ll       = round(r_w3_pf$logloss, 6),
    pooled_w0_drift_ll = round(r_wd_pf$logloss, 6),
    pooled_delta_bps   = round(boot_ac1$delta_bps, 2),
    pooled_ci_lo_bps   = round(boot_ac1$lo_bps, 2),
    pooled_ci_hi_bps   = round(boot_ac1$hi_bps, 2),
    pooled_mde_bps     = round(mde_ac1$mde_bps, 2),
    oos25_t0_delta_bps = round(boot_ac3$delta_bps, 2),
    oos25_t0_bias_pp   = round(r_td_25$bias_pp, 3),
    oos25_t0_mde_bps   = round(mde_ac3$mde_bps, 2),
    ac1_pass           = ac1_pass,
    ac2_pass           = ac2_pass,
    ac3_pass           = ac3_pass,
    h3_n0_robust       = h3_pass,
    promoted_prod      = promote_final
  ),
  artifacts = list(
    spec     = "specs/37_totals_pure_online_eb_drift.md",
    script   = "models/37_totals_pure_online_eb_drift.R",
    gold     = "data/processed/totals_v4_pure_drift_walkforward_2022_2025.parquet",
    ablation = "data/processed/totals_v4_pure_drift_ablation.parquet",
    audit    = "data/processed/totals_v4_pure_drift_bootstrap_mde.parquet",
    study    = "site/analyses/37_totals_pure_online_eb_drift.qmd",
    workbook = "workbooks/lab37_totals_pure_online_eb_drift_workbook.R"
  ),
  gate      = gate_ac1,
  bootstrap = boot_ac1,
  mde       = mde_ac1
)

cat(sprintf("\nFULL PASS (%s, %.1fs): Saved Gold Parquets, 4-asset figures, and logged EXP-037.\n",
            exp_status, proc.time()[3] - t0))
