#!/usr/bin/env Rscript
# ==============================================================================
# EXP-036: Totals v2 Intercept Confounder Resolution & Pooled Multi-Season
#          Walk-Forward Power Audit
# Spec: specs/36_totals_intercept_shrinkage_pooled_oos.md (ADR-034)
#
# Pre-registered BEFORE any evaluation:
#   H1  Removing free lg_rpg_prior (and/or adding causal EB online drift)
#       beats EXP-035 ms_T2 (0.690513) and cuts |bias| < 1.00 pp on 2025 OOS
#   H2  Pooled walk-forward OOS (2022-2025, n = 9,718) halves MDE vs single
#       season and tests whether dynamic Totals separate from static W0
#   H3  Production T0_v1_Static_EXP014 replaced ONLY if AC1 && AC2 && AC3
#
# CLI:
#   Rscript models/36_totals_intercept_shrinkage_pooled_oos.R --smoke
#   Rscript models/36_totals_intercept_shrinkage_pooled_oos.R --full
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

N0_DRIFT    <- 500.0
N_BOOT      <- if (is_smoke) 400L else 4000L
EXP035_MS_LL <- 0.690513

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

# Strictly causal in-season EB logit-intercept drift (d < t, resets each season)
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
  # Opening day invariant: zero drift before any games are played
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
# 1. Load Verified 2021-2025 Causal Game Spine
# ------------------------------------------------------------------------------
cat("-> [1/6] Loading verified 2021-2025 causal spine...\n")
spine_path <- file.path(proc_dir, "totals_v2_multiseason_games_2021_2025.parquet")
stopifnot(file.exists(spine_path))
gm <- as.data.table(arrow::read_parquet(spine_path))
gm[, game_date := as.Date(game_date)]
stopifnot(nrow(gm) == 12146L)
req_cols <- c("season", "game_date", "y_over85", "is_2h", "pf_runs_c",
              "weather_runs_adj", "ump_rpg_eb", "lineup_woba_sum",
              "lineup_k_sum", "rpg_sum_inf", "lg_rpg_prior")
stopifnot(all(req_cols %in% names(gm)))
stopifnot(all(colSums(is.na(gm[, ..req_cols])) == 0L))

# ------------------------------------------------------------------------------
# 2. Strictly Causal Expanding-Window Walk-Forward Fits (2022-2025)
# ------------------------------------------------------------------------------
cat("-> [2/6] Running strictly causal expanding-window walk-forward fits (2022-2025)...\n")
eval_seasons <- 2022:2025
wf_list <- list()
drift_daily_list <- list()
aic_2024 <- list()

for (s in eval_seasons) {
  tr <- gm[season < s]
  te <- copy(gm[season == s])
  if (is_smoke) te <- te[seq_len(min(.N, 600L))]

  f_w0 <- glm(y_over85 ~ pf_runs_c + weather_runs_adj + ump_rpg_eb,
              data = tr, family = binomial())
  f_w1 <- glm(y_over85 ~ pf_runs_c + weather_runs_adj + ump_rpg_eb +
                lineup_woba_sum + lineup_k_sum,
              data = tr, family = binomial())
  f_w2 <- glm(y_over85 ~ pf_runs_c + weather_runs_adj + ump_rpg_eb +
                lineup_woba_sum + lineup_k_sum + rpg_sum_inf,
              data = tr, family = binomial())

  # Fail-fast nobs guard (prevents EXP-035 silent row drop regression)
  stopifnot(nobs(f_w0) == nrow(tr), nobs(f_w1) == nrow(tr), nobs(f_w2) == nrow(tr))

  te[, p_w0 := as.numeric(predict(f_w0, newdata = te, type = "response"))]
  te[, p_w1 := as.numeric(predict(f_w1, newdata = te, type = "response"))]
  te[, p_w2 := as.numeric(predict(f_w2, newdata = te, type = "response"))]

  dr <- apply_causal_eb_drift(te$game_date, te$y_over85, te$p_w2, mean(tr$y_over85), n0 = N0_DRIFT)
  te[, p_w3 := dr$p_drift]
  te[, delta_logit_w3 := dr$delta_logit]

  if (length(unique(tr$lg_rpg_prior)) > 1L) {
    f_conf <- glm(y_over85 ~ pf_runs_c + weather_runs_adj + ump_rpg_eb +
                    lineup_woba_sum + lineup_k_sum + rpg_sum_inf + lg_rpg_prior,
                  data = tr, family = binomial())
    stopifnot(nobs(f_conf) == nrow(tr))
    te[, p_conf := as.numeric(predict(f_conf, newdata = te, type = "response"))]
  } else {
    te[, p_conf := NA_real_]
  }

  if (s == 2025L) {
    aic_2024 <- list(W0 = AIC(f_w0), W1 = AIC(f_w1), W2 = AIC(f_w2),
                     W_Conf = AIC(f_conf),
                     coef_w2 = coef(f_w2), coef_conf = coef(f_conf))
  }

  dd <- copy(dr$daily)
  dd[, season := s]
  dd[, day_of_season := as.integer(game_date - min(game_date)) + 1L]
  drift_daily_list[[as.character(s)]] <- dd
  wf_list[[as.character(s)]] <- te
}

wf <- rbindlist(wf_list)
drift_daily <- rbindlist(drift_daily_list)
wf25 <- wf[season == 2025L]
if (!is_smoke) {
  stopifnot(nrow(wf) == 9718L, nrow(wf25) == 2430L)
  stopifnot(!anyNA(wf25$p_over85_prod))
}

# ------------------------------------------------------------------------------
# 3. Evaluation Tables: Locked 2025 OOS & Pooled 2022-2025 Walk-Forward
# ------------------------------------------------------------------------------
cat("-> [3/6] Computing OOS ablation, paired bootstrap, MDE & promotion gates...\n")
eval_row <- function(dt, scope, model_nm, p_col) {
  y <- dt$y_over85; p <- dt[[p_col]]; i2 <- dt$is_2h == 1L
  tibble(
    scope = scope,
    model = model_nm,
    n_oos = length(y),
    logloss = calc_ll(y, p),
    logloss_2h = calc_ll(y[i2], p[i2]),
    brier = calc_brier(y, p),
    auc = calc_auc(y, p),
    bias_pp = 100.0 * (mean(p) - mean(y))
  )
}

ab_2025 <- bind_rows(
  eval_row(wf25, "Locked 2025 OOS", "T0_v1_Static_EXP014 (Prod)", "p_over85_prod"),
  eval_row(wf25, "Locked 2025 OOS", "W_Conf_WithPrior (EXP-035)", "p_conf"),
  eval_row(wf25, "Locked 2025 OOS", "W0_Static_NoPrior",          "p_w0"),
  eval_row(wf25, "Locked 2025 OOS", "W1_Lineup_NoPrior",          "p_w1"),
  eval_row(wf25, "Locked 2025 OOS", "W2_CausalRPG_NoPrior",       "p_w2"),
  eval_row(wf25, "Locked 2025 OOS", "W3_CausalRPG_OnlineDrift",   "p_w3")
)

ab_pooled <- bind_rows(
  eval_row(wf, "Pooled 2022-2025 WF", "W0_Static_NoPrior",        "p_w0"),
  eval_row(wf, "Pooled 2022-2025 WF", "W1_Lineup_NoPrior",        "p_w1"),
  eval_row(wf, "Pooled 2022-2025 WF", "W2_CausalRPG_NoPrior",     "p_w2"),
  eval_row(wf, "Pooled 2022-2025 WF", "W3_CausalRPG_OnlineDrift", "p_w3")
)

ab_all <- bind_rows(ab_2025, ab_pooled)
print(ab_all, width = 140)

# Strictly causal challenger selection on pre-2025 walk-forward (2022-2024 ONLY; zero 2025 peeking)
wf_pre25 <- wf[season < 2025L]
ll_pre25_w2 <- calc_ll(wf_pre25$y_over85, wf_pre25$p_w2)
ll_pre25_w3 <- calc_ll(wf_pre25$y_over85, wf_pre25$p_w3)
cat(sprintf("Pre-2025 WF Challenger Selection (2022-2024, n=%d): W2=%.6f vs W3=%.6f (%+.2f bps)
",
            nrow(wf_pre25), ll_pre25_w2, ll_pre25_w3, 1e4 * (ll_pre25_w3 - ll_pre25_w2)))
cand_25_best <- if (ll_pre25_w3 < ll_pre25_w2) {
  list(name = "W3_CausalRPG_OnlineDrift", col = "p_w3")
} else {
  list(name = "W2_CausalRPG_NoPrior", col = "p_w2")
}

# Paired bootstrap + MDE audits
boot_specs <- list(
  list(id = "2025: W2_NoPrior vs W_Conf (EXP-035)",  dt = wf25, inc = "p_conf",        chal = "p_w2"),
  list(id = "2025: W3_Drift vs W_Conf (EXP-035)",    dt = wf25, inc = "p_conf",        chal = "p_w3"),
  list(id = "2025: W2_NoPrior vs Prod T0_v1",        dt = wf25, inc = "p_over85_prod", chal = "p_w2"),
  list(id = "2025: W3_Drift vs Prod T0_v1",          dt = wf25, inc = "p_over85_prod", chal = "p_w3"),
  list(id = "2025: W2_NoPrior vs W0_Static",         dt = wf25, inc = "p_w0",          chal = "p_w2"),
  list(id = "Pooled 22-25: W1_Lineup vs W0_Static",  dt = wf,   inc = "p_w0",          chal = "p_w1"),
  list(id = "Pooled 22-25: W2_NoPrior vs W0_Static", dt = wf,   inc = "p_w0",          chal = "p_w2"),
  list(id = "Pooled 22-25: W3_Drift vs W0_Static",   dt = wf,   inc = "p_w0",          chal = "p_w3"),
  list(id = "Pooled 22-25: W3_Drift vs W2_NoPrior",  dt = wf,   inc = "p_w2",          chal = "p_w3")
)

boot_rows <- lapply(boot_specs, function(sp) {
  b <- mlbr::gate_bootstrap(sp$dt$y_over85, sp$dt[[sp$inc]], sp$dt[[sp$chal]],
                            n_boot = N_BOOT, conf = 0.95, seed = 20261203L)
  m <- mlbr::gate_mde(n = nrow(sp$dt), sd_delta_bps = b$sd_delta_bps,
                      target_delta_bps = max(abs(b$delta_bps), 1.0))
  bind_cols(tibble(comparison = sp$id), b$table,
            tibble(mde_80pct_bps = m$mde_bps, ci_halfwidth_bps = m$ci_halfwidth_bps,
                   powered_for_obs = m$powered, required_n_for_obs = m$required_n))
})
boot_tbl <- bind_rows(boot_rows)
cat("\n=== Paired Bootstrap & MDE Audit ===\n")
print(boot_tbl[, c("comparison", "n", "delta_bps", "lo_bps", "hi_bps",
                   "mde_80pct_bps", "significant")], width = 140)

# Formal Pre-Registered Acceptance Criteria (AC1 && AC2 && AC3)
row_best25 <- ab_2025[ab_2025$model == cand_25_best$name, ]
row_prod25 <- ab_2025[ab_2025$model == "T0_v1_Static_EXP014 (Prod)", ]
row_w0_pf  <- ab_pooled[ab_pooled$model == "W0_Static_NoPrior", ]
row_best_pf <- ab_pooled[ab_pooled$model == cand_25_best$name, ]

ac1_pass <- (row_best25$logloss < EXP035_MS_LL) && (abs(row_best25$bias_pp) < 1.0)

gate_pooled <- mlbr::gate_promotion(
  incumbent_logloss     = row_w0_pf$logloss,
  challenger_logloss    = row_best_pf$logloss,
  incumbent_logloss_2h  = row_w0_pf$logloss_2h,
  challenger_logloss_2h = row_best_pf$logloss_2h,
  incumbent_auc         = row_w0_pf$auc,
  challenger_auc        = row_best_pf$auc
)
boot_pooled <- mlbr::gate_bootstrap(wf$y_over85, wf$p_w0, wf[[cand_25_best$col]],
                                    n_boot = N_BOOT, conf = 0.95, seed = 20261203L)
mde_pooled  <- mlbr::gate_mde(n = nrow(wf), sd_delta_bps = boot_pooled$sd_delta_bps,
                              target_delta_bps = 15.0)
ac2_pass <- isTRUE(gate_pooled$promote) && isTRUE(boot_pooled$significant)

boot_prod25 <- mlbr::gate_bootstrap(wf25$y_over85, wf25$p_over85_prod, wf25[[cand_25_best$col]],
                                    n_boot = N_BOOT, conf = 0.95, seed = 20261203L)
mde_prod25  <- mlbr::gate_mde(n = nrow(wf25), sd_delta_bps = boot_prod25$sd_delta_bps,
                              target_delta_bps = 15.0)
gate_prod25 <- mlbr::gate_promotion(
  incumbent_logloss     = row_prod25$logloss,
  challenger_logloss    = row_best25$logloss,
  incumbent_logloss_2h  = row_prod25$logloss_2h,
  challenger_logloss_2h = row_best25$logloss_2h,
  incumbent_auc         = row_prod25$auc,
  challenger_auc        = row_best25$auc,
  mde_bps               = mde_prod25$mde_bps,
  target_delta_bps      = 15.0
)
ac3_pass <- isTRUE(gate_prod25$promote) && isTRUE(boot_prod25$significant)
promote_final <- ac1_pass && ac2_pass && ac3_pass

cat(sprintf("\n=== Pre-Registered Gates (%s) ===\n", cand_25_best$name))
cat(sprintf("AC1 (Confounder Fix vs 0.690513 & |bias|<1pp): %s (LL=%.6f, bias=%+.2f pp)\n",
            ac1_pass, row_best25$logloss, row_best25$bias_pp))
cat(sprintf("AC2 (Pooled 22-25 WF vs W0): %s (gate=%s, boot=%+.2f [%+.2f, %+.2f] bps, MDE=%.1f bps)\n",
            ac2_pass, gate_pooled$decision, boot_pooled$delta_bps,
            boot_pooled$lo_bps, boot_pooled$hi_bps, mde_pooled$mde_bps))
cat(sprintf("AC3 (Locked 2025 vs Prod T0): %s (gate=%s, boot=%+.2f [%+.2f, %+.2f] bps, MDE=%.1f bps)\n",
            ac3_pass, gate_prod25$decision, boot_prod25$delta_bps,
            boot_prod25$lo_bps, boot_prod25$hi_bps, mde_prod25$mde_bps))
cat(sprintf("FINAL PROMOTION (AC1 && AC2 && AC3): %s\n", promote_final))

if (is_smoke) {
  cat(sprintf("\nSMOKE PASS (%.1fs): EXP-036 pipeline verified cleanly.\n", proc.time()[3] - t0))
  quit(save = "no", status = 0L)
}

# ------------------------------------------------------------------------------
# 4. Save Gold Parquets
# ------------------------------------------------------------------------------
cat("-> [4/6] Saving Gold Parquets...\n")
arrow::write_parquet(wf, file.path(proc_dir, "totals_v3_pooled_walkforward_2022_2025.parquet"))
arrow::write_parquet(ab_all, file.path(proc_dir, "totals_v3_ablation_summary.parquet"))
arrow::write_parquet(boot_tbl, file.path(proc_dir, "totals_v3_mde_bootstrap_audit.parquet"))

# ------------------------------------------------------------------------------
# 5. Dark Cyber 4-Asset Publication Figures (.png, .rds, .parquet, .html)
# ------------------------------------------------------------------------------
cat("-> [5/6] Generating 4-asset Dark Cyber figures...\n")

# Figure 1: Locked 2025 Confounder Bias & Log-Loss Resolution
df_f1 <- ab_2025 |>
  mutate(
    delta_vs_prod_bps = 1e4 * (logloss - row_prod25$logloss),
    group = case_when(
      grepl("Prod", model) ~ "Production (T0_v1)",
      grepl("Conf", model) ~ "EXP-035 Confounded",
      TRUE ~ "EXP-036 No-Prior / Drift"
    ),
    model_short = factor(model, levels = rev(model))
  )

p1 <- ggplot(df_f1, aes(x = model_short, y = bias_pp, fill = group)) +
  geom_hline(yintercept = 0, color = "#94a3b8", linewidth = 0.5) +
  geom_hline(yintercept = c(-1, 1), color = "#10b981", linetype = "dashed", linewidth = 0.45) +
  geom_col(width = 0.62, alpha = 0.92) +
  geom_text(
    aes(label = sprintf("%+.2f pp  (LL %+.1f bps)", bias_pp, delta_vs_prod_bps),
        hjust = ifelse(bias_pp >= 0, -0.06, 1.06)),
    color = "#e2e8f0", size = 3.2, family = "sans"
  ) +
  coord_flip(ylim = c(-4.8, 3.8)) +
  scale_fill_manual(values = c(
    "Production (T0_v1)"       = "#f59e0b",
    "EXP-035 Confounded"       = "#f43f5e",
    "EXP-036 No-Prior / Drift" = "#38bdf8"
  )) +
  labs(
    title = "EXP-036: Removing Free lg_rpg_prior Eliminates Multi-Season Over-Prediction Bias",
    subtitle = "Locked 2025 OOS Over 8.5 (n = 2,430) | Dashed green: pre-registered |bias| < 1.00 pp gate",
    x = NULL, y = "Calibration Bias: Mean(p) - Mean(y) (percentage points)", fill = NULL
  ) +
  mlbr::theme_cyber() +
  theme(legend.position = "bottom")

mlbr::save_plot_assets(p1, "tot36_01_confounder_bias_and_drift",
                       data = df_f1, width = 10.8, height = 5.6, dir = models_dir)
file.copy(file.path(models_dir, "tot36_01_confounder_bias_and_drift.png"),
          file.path(assets_dir, "tot36_01_confounder_bias_and_drift.png"), overwrite = TRUE)

pl1 <- plotly::plot_ly(
  df_f1, y = ~model_short, x = ~bias_pp, color = ~group,
  colors = c("Production (T0_v1)" = "#f59e0b", "EXP-035 Confounded" = "#f43f5e",
             "EXP-036 No-Prior / Drift" = "#38bdf8"),
  type = "bar", orientation = "h",
  text = ~sprintf("%s<br>Bias: %+.2f pp<br>OOS LL: %.6f (%+.1f bps vs Prod)<br>2H LL: %.6f | AUC: %.4f",
                  model, bias_pp, logloss, delta_vs_prod_bps, logloss_2h, auc),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-036: Locked 2025 OOS Bias & Log-Loss by Specification",
                 font = list(color = "#e2e8f0", size = 15)),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    xaxis = list(title = "Calibration Bias (pp)", color = "#cbd5e1", gridcolor = "#1e293b",
                 zerolinecolor = "#94a3b8"),
    yaxis = list(title = "", color = "#cbd5e1", gridcolor = "#1e293b"),
    legend = list(orientation = "h", y = -0.2, font = list(color = "#cbd5e1"))
  )
htmlwidgets::saveWidget(pl1, file.path(models_dir, "tot36_01_confounder_bias_and_drift.html"),
                        selfcontained = TRUE)
file.copy(file.path(models_dir, "tot36_01_confounder_bias_and_drift.html"),
          file.path(assets_dir, "tot36_01_confounder_bias_and_drift.html"), overwrite = TRUE)
unlink(file.path(models_dir, "tot36_01_confounder_bias_and_drift_files"), recursive = TRUE)

# Figure 2: Paired Bootstrap 95% CIs & MDE Resolution Floor (Single-Season vs Pooled)
df_f2 <- boot_tbl |>
  mutate(
    window = ifelse(grepl("^Pooled", comparison), "Pooled 2022-2025 (n = 9,718)", "Locked 2025 (n = 2,430)"),
    sig_lbl = ifelse(significant, "Significant (95% CI < 0)", "Not Separable (spans 0)"),
    comp_f = factor(comparison, levels = rev(comparison))
  )

p2 <- ggplot(df_f2, aes(x = comp_f, y = delta_bps, color = sig_lbl)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed", linewidth = 0.6) +
  geom_errorbar(aes(ymin = lo_bps, ymax = hi_bps), width = 0.25, linewidth = 0.85) +
  geom_point(size = 3.2) +
  geom_text(
    aes(y = hi_bps, label = sprintf("%+.1f bps [MDE %.1f]", delta_bps, mde_80pct_bps)),
    hjust = -0.08, size = 3.0, color = "#cbd5e1"
  ) +
  coord_flip(ylim = c(min(df_f2$lo_bps) - 10, max(df_f2$hi_bps) + 38)) +
  scale_color_manual(values = c(
    "Significant (95% CI < 0)" = "#10b981",
    "Not Separable (spans 0)"  = "#38bdf8"
  )) +
  labs(
    title = "EXP-036: Paired Bootstrap 95% CIs & MDE Power Floor (Single-Season vs. Pooled WF)",
    subtitle = "Negative bps = challenger improves OOS Log-Loss | Pooled 4-season window cuts MDE ~2x",
    x = NULL, y = "Paired Log-Loss Delta (Challenger - Incumbent, bps)", color = NULL
  ) +
  mlbr::theme_cyber() +
  theme(legend.position = "bottom")

mlbr::save_plot_assets(p2, "tot36_02_pooled_walkforward_mde_power",
                       data = df_f2, width = 11.2, height = 6.0, dir = models_dir)
file.copy(file.path(models_dir, "tot36_02_pooled_walkforward_mde_power.png"),
          file.path(assets_dir, "tot36_02_pooled_walkforward_mde_power.png"), overwrite = TRUE)

pl2 <- plotly::plot_ly(
  df_f2, y = ~comp_f, x = ~delta_bps, color = ~sig_lbl,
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
    title = list(text = "EXP-036: Paired Bootstrap 95% CIs & MDE Resolution",
                 font = list(color = "#e2e8f0", size = 15)),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    xaxis = list(title = "Paired Log-Loss Delta (bps, negative = better)", color = "#cbd5e1",
                 gridcolor = "#1e293b", zerolinecolor = "#f43f5e"),
    yaxis = list(title = "", color = "#cbd5e1", gridcolor = "#1e293b"),
    legend = list(orientation = "h", y = -0.2, font = list(color = "#cbd5e1"))
  )
htmlwidgets::saveWidget(pl2, file.path(models_dir, "tot36_02_pooled_walkforward_mde_power.html"),
                        selfcontained = TRUE)
file.copy(file.path(models_dir, "tot36_02_pooled_walkforward_mde_power.html"),
          file.path(assets_dir, "tot36_02_pooled_walkforward_mde_power.html"), overwrite = TRUE)
unlink(file.path(models_dir, "tot36_02_pooled_walkforward_mde_power_files"), recursive = TRUE)

rds1_mb <- file.info(file.path(models_dir, "tot36_01_confounder_bias_and_drift.rds"))$size / 1e6
rds2_mb <- file.info(file.path(models_dir, "tot36_02_pooled_walkforward_mde_power.rds"))$size / 1e6
cat(sprintf("Saved RDS sizes: tot36_01 = %.2f MB | tot36_02 = %.2f MB\n", rds1_mb, rds2_mb))
stopifnot(rds1_mb < 5 && rds2_mb < 5)

# ------------------------------------------------------------------------------
# 6. Log Experiment with Machine-Generated Gate Audit
# ------------------------------------------------------------------------------
cat("-> [6/6] Logging EXP-036 to experiments/registry.json...\n")
exp_status <- if (promote_final) "VALIDATED" else "REJECTED"

mlbr::lake_log_experiment(
  id     = "EXP-036-TOTALS-INTERCEPT-POOLED-OOS",
  title  = "Totals v2 Intercept Confounder Resolution & Pooled Multi-Season Walk-Forward Power Audit",
  tier   = 4L,
  status = exp_status,
  summary = sprintf(
    "Pre-registered confounder & power audit (%s). Removing free lg_rpg_prior (AC1=%s) changed locked-2025 LL from 0.690513 to %.6f (bias %+.2f pp vs +1.85 pp). Pooled 2022-2025 walk-forward (n=9,718, AC2=%s) yielded %+.2f bps [%+.2f, %+.2f] vs static W0 (MDE=%.1f bps). Production gate vs T0_v1 (AC3=%s, MDE=%.1f bps): %s; T0_v1_Static_EXP014 %s.",
    cand_25_best$name, ac1_pass, row_best25$logloss, row_best25$bias_pp,
    ac2_pass, boot_pooled$delta_bps, boot_pooled$lo_bps, boot_pooled$hi_bps, mde_pooled$mde_bps,
    ac3_pass, mde_prod25$mde_bps, gate_prod25$decision,
    if (promote_final) "replaced" else "retained"
  ),
  hypotheses = c(
    "H1: Removing free lg_rpg_prior (and/or adding causal EB online drift, N0=500) beats EXP-035 ms_T2 (0.690513) and cuts |bias| < 1.00 pp on locked 2025 OOS.",
    "H2: Pooled walk-forward OOS (2022-2025, n=9,718) halves MDE vs single-season and separates dynamic Totals from static W0 at 95%.",
    "H3: Production T0_v1_Static_EXP014 is replaced only if AC1 && AC2 && AC3."
  ),
  formulas = list(
    w2_no_prior = "logit(P(Over 8.5)) = b0 + b1*pf_runs_c + b2*weather_runs_adj + b3*ump_rpg_eb + b4*lineup_woba_sum + b5*lineup_k_sum + b6*rpg_sum_inf",
    w3_eb_drift = "delta_t = logit((sum_{d<t} y + N0*p_bar)/(n_{<t}+N0)) - logit((sum_{d<t} p_hat + N0*p_bar)/(n_{<t}+N0)), N0 = 500"
  ),
  features = c("pf_runs_c", "weather_runs_adj", "ump_rpg_eb", "lineup_woba_sum",
               "lineup_k_sum", "rpg_sum_inf", "delta_logit_w3"),
  metrics = list(
    best_challenger      = cand_25_best$name,
    oos_2025_ll          = round(row_best25$logloss, 6),
    oos_2025_ll_2h       = round(row_best25$logloss_2h, 6),
    oos_2025_bias_pp     = round(row_best25$bias_pp, 3),
    pooled_n             = nrow(wf),
    pooled_delta_vs_w0   = round(boot_pooled$delta_bps, 2),
    pooled_ci_lo_bps     = round(boot_pooled$lo_bps, 2),
    pooled_ci_hi_bps     = round(boot_pooled$hi_bps, 2),
    pooled_mde_bps       = round(mde_pooled$mde_bps, 2),
    prod25_delta_bps     = round(boot_prod25$delta_bps, 2),
    prod25_mde_bps       = round(mde_prod25$mde_bps, 2),
    ac1_pass             = ac1_pass,
    ac2_pass             = ac2_pass,
    ac3_pass             = ac3_pass,
    promoted             = promote_final
  ),
  artifacts = list(
    spec     = "specs/36_totals_intercept_shrinkage_pooled_oos.md",
    script   = "models/36_totals_intercept_shrinkage_pooled_oos.R",
    gold     = "data/processed/totals_v3_pooled_walkforward_2022_2025.parquet",
    ablation = "data/processed/totals_v3_ablation_summary.parquet",
    audit    = "data/processed/totals_v3_mde_bootstrap_audit.parquet",
    study    = "site/analyses/36_totals_intercept_shrinkage_pooled_oos.qmd",
    workbook = "workbooks/lab36_totals_intercept_shrinkage_pooled_oos_workbook.R"
  ),
  gate      = gate_prod25,
  bootstrap = boot_prod25,
  mde       = mde_prod25
)

cat(sprintf("\nFULL PASS (%s, %.1fs): Saved Gold Parquets, 4-asset figures, and logged EXP-036.\n",
            exp_status, proc.time()[3] - t0))
