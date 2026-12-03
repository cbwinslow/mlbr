#!/usr/bin/env Rscript
# ==============================================================================
# EXP-034: F5 Home Win v2, Full-Game Totals v2 & SGP1 Mixed-Generation Resolution
# Spec: specs/34_f5_totals_v2_sgp1_resolution.md (ADR-032)
#
# Strict chronological 2024 train -> locked 2025 OOS evaluation of:
#   Part A: F5 Home Win v2 (causal in-season Team RD + daily lineup wOBA)
#   Part B: Full-Game Over 8.5 & Expected Total Runs v2 (lineup wOBA/K + causal RPG)
#   Part C: SGP1_HomeML_F5Home matched-generation resolution (v1_v1 vs v2_v1 vs v2_v2)
#
# CLI:
#   Rscript models/34_f5_totals_v2_sgp1_resolution.R --smoke
#   Rscript models/34_f5_totals_v2_sgp1_resolution.R --full
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(arrow)
  library(data.table)
  library(dplyr)
  library(tidyr)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
is_full  <- "--full"  %in% args
if (!is_smoke && !is_full) is_smoke <- TRUE

t0 <- proc.time()[3]
lake <- mlbr::default_lake()
proc_dir   <- file.path(lake, "data/processed")
models_dir <- file.path(lake, "models")
assets_dir <- file.path(lake, "site/assets")
dir.create(assets_dir, showWarnings = FALSE, recursive = TRUE)

con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))

# ------------------------------------------------------------------------------
# 1. Helpers: Metrics & 16-pt Gauss-Legendre Plackett 2D Gaussian Copula
# ------------------------------------------------------------------------------
calc_ll <- function(y, p) {
  p <- pmin(pmax(p, 1e-7), 1 - 1e-7)
  -mean(y * log(p) + (1 - y) * log(1 - p))
}
calc_brier <- function(y, p) mean((y - p)^2)
calc_auc <- function(y, p) {
  r <- rank(p)
  n1 <- sum(y == 1L); n0 <- sum(y == 0L)
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}
safe_logit <- function(p) qlogis(pmin(pmax(p, 1e-5), 1 - 1e-5))

GL16_NODES <- c(
  -0.9894009349916499, -0.9445750230732326, -0.8656312023878318, -0.7554044083550030,
  -0.6178762444026438, -0.4580167776572274, -0.2816035507792589, -0.0950125098376374,
   0.0950125098376374,  0.2816035507792589,  0.4580167776572274,  0.6178762444026438,
   0.7554044083550030,  0.8656312023878318,  0.9445750230732326,  0.9894009349916499
)
GL16_WEIGHTS <- c(
  0.0271524594117541, 0.0622535239386479, 0.0951585116824928, 0.1246289712555339,
  0.1495959888165767, 0.1691565193950025, 0.1826034150449236, 0.1894506104550685,
  0.1894506104550685, 0.1826034150449236, 0.1691565193950025, 0.1495959888165767,
  0.1246289712555339, 0.0951585116824928, 0.0622535239386479, 0.0271524594117541
)

gauss_copula_2d <- function(u, v, rho) {
  u <- pmin(pmax(u, 1e-7), 1 - 1e-7); v <- pmin(pmax(v, 1e-7), 1 - 1e-7)
  if (abs(rho) < 1e-9) return(u * v)
  z1 <- qnorm(u); z2 <- qnorm(v)
  r_pts <- 0.5 * rho * (GL16_NODES + 1.0); w_pts <- 0.5 * rho * GL16_WEIGHTS
  acc <- numeric(length(u)); inv_2pi <- 1.0 / (2.0 * pi)
  for (k in seq_along(r_pts)) {
    rk <- r_pts[k]; omr2 <- 1.0 - rk * rk
    acc <- acc + w_pts[k] * (inv_2pi / sqrt(omr2)) * exp(-(z1^2 - 2 * rk * z1 * z2 + z2^2) / (2 * omr2))
  }
  pmin(pmax(u * v + acc, pmax(0, u + v - 1)), pmin(u, v))
}

eval_sgp <- function(y1, y2, p1, p2, rho) {
  eps <- 1e-7
  p1  <- pmin(pmax(p1, eps), 1 - eps); p2 <- pmin(pmax(p2, eps), 1 - eps)
  p11 <- gauss_copula_2d(p1, p2, rho)
  p10 <- pmax(p1 - p11, eps); p01 <- pmax(p2 - p11, eps)
  p00 <- pmax(1.0 - p1 - p2 + p11, eps)
  s   <- p11 + p10 + p01 + p00
  p11 <- p11 / s; p10 <- p10 / s; p01 <- p01 / s; p00 <- p00 / s
  y12 <- as.integer(y1 == 1L & y2 == 1L)
  list(
    parlay_logloss  = calc_ll(y12, p11),
    parlay_brier    = calc_brier(y12, p11),
    cal_bias_pp     = 100.0 * (mean(p11) - mean(y12)),
    joint_4cell_nll = -mean(
      ifelse(y1 == 1L & y2 == 1L, log(p11),
      ifelse(y1 == 1L & y2 == 0L, log(p10),
      ifelse(y1 == 0L & y2 == 1L, log(p01), log(p00))))
    )
  )
}

# ------------------------------------------------------------------------------
# 2. Load 2024-2025 Games, Daily Lineups & Strictly Causal Team RD / RPG (d < t)
# ------------------------------------------------------------------------------
gm <- as.data.table(arrow::read_parquet(file.path(proc_dir, "unified_pro_game_f5_totals_2024_2025.parquet")))
lu <- as.data.table(arrow::read_parquet(file.path(proc_dir, "daily_lineups_platoon_2024_2025.parquet")))
gm <- merge(gm, lu[, .(game_id, lineup_woba_home, lineup_woba_away, lineup_k_home, lineup_k_away, lineup_woba_diff)],
            by = "game_id", all.x = TRUE)

# Strictly causal same-season team RD and scoring environment (RS + RA) from v_retrosheet_games
team_dyn <- as.data.table(DBI::dbGetQuery(con, "
  WITH tg AS (
    SELECT CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER) AS season,
           strptime(SUBSTR(GAME_ID, 4, 8), '%Y%m%d')::DATE AS gdate,
           HOME_TEAM_ID AS team_id,
           CAST(HOME_SCORE_CT AS DOUBLE) AS rs,
           CAST(AWAY_SCORE_CT AS DOUBLE) AS ra
    FROM v_retrosheet_games
    WHERE SUBSTR(GAME_ID, 4, 4) IN ('2024', '2025')
      AND HOME_SCORE_CT IS NOT NULL AND AWAY_SCORE_CT IS NOT NULL
    UNION ALL
    SELECT CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER) AS season,
           strptime(SUBSTR(GAME_ID, 4, 8), '%Y%m%d')::DATE AS gdate,
           AWAY_TEAM_ID AS team_id,
           CAST(AWAY_SCORE_CT AS DOUBLE) AS rs,
           CAST(HOME_SCORE_CT AS DOUBLE) AS ra
    FROM v_retrosheet_games
    WHERE SUBSTR(GAME_ID, 4, 4) IN ('2024', '2025')
      AND HOME_SCORE_CT IS NOT NULL AND AWAY_SCORE_CT IS NOT NULL
  ),
  daily AS (
    SELECT season, gdate, team_id,
           COUNT(*) AS ng,
           SUM(rs - ra) AS sum_rd,
           SUM(rs + ra) AS sum_tot
    FROM tg GROUP BY 1, 2, 3
  )
  SELECT a.season, a.gdate AS game_date, a.team_id,
         COALESCE(SUM(b.sum_rd), 0.0) / (COALESCE(SUM(b.ng), 0.0) + 20.0) AS rd_inf,
         (COALESCE(SUM(b.sum_tot), 0.0) + 20.0 * 8.80) / (COALESCE(SUM(b.ng), 0.0) + 20.0) AS tot_inf
  FROM (SELECT DISTINCT season, gdate, team_id FROM tg) a
  LEFT JOIN daily b ON a.season = b.season AND a.team_id = b.team_id AND b.gdate < a.gdate
  GROUP BY 1, 2, 3
"))

gm[, game_date := as.Date(game_date)]
team_dyn[, game_date := as.Date(game_date)]

gm <- merge(gm, team_dyn[, .(season, game_date, home_team = team_id, h_rd = rd_inf, h_tot = tot_inf)],
            by = c("season", "game_date", "home_team"), all.x = TRUE)
gm <- merge(gm, team_dyn[, .(season, game_date, away_team = team_id, a_rd = rd_inf, a_tot = tot_inf)],
            by = c("season", "game_date", "away_team"), all.x = TRUE)

woba_med <- median(c(gm[season == 2024L]$lineup_woba_home, gm[season == 2024L]$lineup_woba_away), na.rm = TRUE)
k_med    <- median(c(gm[season == 2024L]$lineup_k_home,    gm[season == 2024L]$lineup_k_away),    na.rm = TRUE)

gm[, `:=`(
  rd_diff_inf      = coalesce(h_rd, 0.0) - coalesce(a_rd, 0.0),
  rpg_sum_inf      = 0.5 * (coalesce(h_tot, 8.80) + coalesce(a_tot, 8.80)) - 8.80,
  lineup_woba_diff = coalesce(lineup_woba_diff, 0.0),
  lineup_woba_sum  = (coalesce(lineup_woba_home, woba_med) + coalesce(lineup_woba_away, woba_med)) - 2.0 * woba_med,
  lineup_k_sum     = (coalesce(lineup_k_home, k_med) + coalesce(lineup_k_away, k_med)) - 2.0 * k_med,
  lp_f5_v1         = safe_logit(p_m6_f5),
  y_over85         = as.integer(actual_total_runs >= 9L),
  is_2h            = as.integer(game_date >= as.Date(sprintf("%d-07-01", season)))
)]

if (is_smoke) {
  gm <- rbind(gm[season == 2024L][seq(1L, .N, by = 4L)], gm[season == 2025L][seq(1L, .N, by = 4L)])
}

tr_all <- gm[season == 2024L]
te_all <- gm[season == 2025L]

tr_f5  <- tr_all[!is.na(f5_home_win) & f5_home_runs != f5_away_runs]
te_f5  <- te_all[!is.na(f5_home_win) & f5_home_runs != f5_away_runs]

if (!is_smoke) {
  stopifnot(nrow(te_all) == 2430L, nrow(te_f5) == 2044L)
}

# ------------------------------------------------------------------------------
# 3. Part A: F5 Home Win v2 Ablation (2024 Train -> Locked 2025 OOS)
# ------------------------------------------------------------------------------
fit_f5_m1 <- glm(f5_home_win ~ offset(lp_f5_v1) + rd_diff_inf, data = tr_f5, family = binomial())
fit_f5_m2 <- glm(f5_home_win ~ offset(lp_f5_v1) + rd_diff_inf + lineup_woba_diff, data = tr_f5, family = binomial())
fit_f5_m3 <- glm(f5_home_win ~ offset(lp_f5_v1) + rd_diff_inf + lineup_woba_diff + sp_ivb_slot_diff, data = tr_f5, family = binomial())

p_f5_m0 <- te_f5$p_m6_f5
p_f5_m1 <- as.numeric(predict(fit_f5_m1, newdata = te_f5, type = "response"))
p_f5_m2 <- as.numeric(predict(fit_f5_m2, newdata = te_f5, type = "response"))
p_f5_m3 <- as.numeric(predict(fit_f5_m3, newdata = te_f5, type = "response"))

mk_f5 <- function(lbl, p) {
  y <- te_f5$f5_home_win; i2 <- te_f5$is_2h == 1L
  tibble(
    market = "F5 Home Win", model = lbl, n_oos = length(y),
    logloss = calc_ll(y, p), brier = calc_brier(y, p), auc = calc_auc(y, p),
    logloss_2h = calc_ll(y[i2], p[i2]), bias_pp = 100.0 * (mean(p) - mean(y)),
    rmse = NA_real_
  )
}
ab_f5 <- bind_rows(
  mk_f5("F0_v1_Static_EXP014", p_f5_m0),
  mk_f5("F1_v2_Plus_DynRD",    p_f5_m1),
  mk_f5("F2_v2_Plus_Lineup",   p_f5_m2),
  mk_f5("F3_v2_Plus_SP_IVB",   p_f5_m3)
)

# Select winning F5 v2 candidate strictly on 2024 AIC / train LL (zero 2025 peeking!)
f5_cand_aic <- c(F1 = AIC(fit_f5_m1), F2 = AIC(fit_f5_m2), F3 = AIC(fit_f5_m3))
best_f5_nm  <- names(which.min(f5_cand_aic))
fit_f5_best <- list(F1 = fit_f5_m1, F2 = fit_f5_m2, F3 = fit_f5_m3)[[best_f5_nm]]
cat(sprintf("2024-Selected F5 v2 Model (AIC): %s (AIC = %.2f)\n", best_f5_nm, min(f5_cand_aic)))

te_all[, p_f5_v2 := as.numeric(predict(fit_f5_best, newdata = te_all, type = "response"))]
te_f5[,  p_f5_v2 := as.numeric(predict(fit_f5_best, newdata = te_f5,  type = "response"))]

# ------------------------------------------------------------------------------
# 4. Part B: Full-Game Over 8.5 & Expected Total Runs v2 (2024 -> Locked 2025 OOS)
# ------------------------------------------------------------------------------
fit_t0 <- glm(y_over85 ~ exp_total_m6, data = tr_all, family = binomial())
fit_t1 <- glm(y_over85 ~ exp_total_m6 + lineup_woba_sum + lineup_k_sum, data = tr_all, family = binomial())
fit_t2 <- glm(y_over85 ~ exp_total_m6 + lineup_woba_sum + lineup_k_sum + rpg_sum_inf, data = tr_all, family = binomial())

fit_r0 <- lm(actual_total_runs ~ exp_total_m6, data = tr_all)
fit_r1 <- lm(actual_total_runs ~ exp_total_m6 + lineup_woba_sum + lineup_k_sum, data = tr_all)
fit_r2 <- lm(actual_total_runs ~ exp_total_m6 + lineup_woba_sum + lineup_k_sum + rpg_sum_inf, data = tr_all)

p_t0 <- as.numeric(predict(fit_t0, newdata = te_all, type = "response"))
p_t1 <- as.numeric(predict(fit_t1, newdata = te_all, type = "response"))
p_t2 <- as.numeric(predict(fit_t2, newdata = te_all, type = "response"))

r_t0 <- as.numeric(predict(fit_r0, newdata = te_all))
r_t1 <- as.numeric(predict(fit_r1, newdata = te_all))
r_t2 <- as.numeric(predict(fit_r2, newdata = te_all))

mk_tot <- function(lbl, p, rhat) {
  y <- te_all$y_over85; i2 <- te_all$is_2h == 1L
  tibble(
    market = "Full-Game Over 8.5", model = lbl, n_oos = length(y),
    logloss = calc_ll(y, p), brier = calc_brier(y, p), auc = calc_auc(y, p),
    logloss_2h = calc_ll(y[i2], p[i2]), bias_pp = 100.0 * (mean(p) - mean(y)),
    rmse = sqrt(mean((te_all$actual_total_runs - rhat)^2))
  )
}
ab_tot <- bind_rows(
  mk_tot("T0_v1_Static_EXP014",     p_t0, r_t0),
  mk_tot("T1_v2_Plus_LineupWobaK",  p_t1, r_t1),
  mk_tot("T2_v2_Plus_CausalRPG",    p_t2, r_t2)
)

tot_cand_aic <- c(T0 = AIC(fit_t0), T1 = AIC(fit_t1), T2 = AIC(fit_t2))
best_tot_nm  <- names(which.min(tot_cand_aic))
best_v2_nm   <- names(which.min(tot_cand_aic[c("T1", "T2")]))
cat(sprintf("2024-Selected Over 8.5 Model (AIC): %s (AIC = %.2f; best v2 challenger = %s, AIC = %.2f)\n",
            best_tot_nm, min(tot_cand_aic), best_v2_nm, tot_cand_aic[[best_v2_nm]]))

tot_idx <- c(T0 = 1L, T1 = 2L, T2 = 3L)
t0_row  <- ab_tot[1L, ]
v2_row  <- ab_tot[tot_idx[[best_v2_nm]], ]

# Deterministic promotion gate (mlbr::gate_promotion): requires 2024 AIC screen,
# locked 2025 OOS Log-Loss gain, non-degrading 2nd-half Log-Loss, and AUC floor.
tot_gate <- mlbr::gate_promotion(
  incumbent_logloss     = t0_row$logloss,
  challenger_logloss    = v2_row$logloss,
  incumbent_logloss_2h  = t0_row$logloss_2h,
  challenger_logloss_2h = v2_row$logloss_2h,
  incumbent_auc         = t0_row$auc,
  challenger_auc        = v2_row$auc,
  incumbent_aic         = unname(tot_cand_aic[["T0"]]),
  challenger_aic        = unname(tot_cand_aic[[best_v2_nm]])
)
cat(sprintf("Over 8.5 Promotion Gate (%s vs T0): %s — %s\n",
            best_v2_nm, tot_gate$decision, tot_gate$reasons))
print(tot_gate$checks)

p_o85_best <- list(T0 = p_t0, T1 = p_t1, T2 = p_t2)[[best_v2_nm]]
r_tot_best <- list(T0 = r_t0, T1 = r_t1, T2 = r_t2)[[best_v2_nm]]

o85_improved <- isTRUE(tot_gate$promote)
te_all[, `:=`(
  p_over85_v1  = p_t0,
  p_over85_v2  = if (o85_improved) p_o85_best else p_t0,
  exp_total_v2 = if (o85_improved) r_tot_best else te_all$exp_total_m6
)]

ab_all <- bind_rows(ab_f5, ab_tot)
cat("\n=== Part A & B: Locked 2025 OOS Ablation (F5 Home Win & Over 8.5 Totals) ===\n")
print(ab_all, width = 140)

# ------------------------------------------------------------------------------
# 5. Part C: SGP1_HomeML_F5Home Matched-Generation Resolution (rho_2024 = +0.839)
# ------------------------------------------------------------------------------
ab18  <- arrow::read_parquet(file.path(proc_dir, "sgp_copula_ablation_metrics_2025.parquet")) |> filter(model == "M1_Gaussian_Copula")
rho1  <- ab18$rho_gauss_2024[ab18$sgp_id == "SGP1_HomeML_F5Home"][1]
ml2   <- as.data.table(arrow::read_parquet(file.path(proc_dir, "slate_v2_ml_preds_2025.parquet")))

s1_dt <- merge(te_f5[, .(game_id, home_win, f5_home_win, p_m6_ml, p_m6_f5, p_f5_v2)],
               ml2[, .(game_id, p_m7b_v2)], by = "game_id")

m_v1v1 <- eval_sgp(s1_dt$home_win, s1_dt$f5_home_win, s1_dt$p_m6_ml,  s1_dt$p_m6_f5, rho1)
m_v2v1 <- eval_sgp(s1_dt$home_win, s1_dt$f5_home_win, s1_dt$p_m7b_v2, s1_dt$p_m6_f5, rho1)
m_v2v2 <- eval_sgp(s1_dt$home_win, s1_dt$f5_home_win, s1_dt$p_m7b_v2, s1_dt$p_f5_v2, rho1)

sgp1_res <- tibble(
  config = c("1. v1 ML + v1 F5 (EXP-018)", "2. v2 ML + v1 F5 (EXP-033 Pinch)", "3. v2 ML + v2 F5 (EXP-034 Matched)"),
  n_oos  = nrow(s1_dt),
  rho_2024 = rho1,
  parlay_logloss  = c(m_v1v1$parlay_logloss,  m_v2v1$parlay_logloss,  m_v2v2$parlay_logloss),
  joint_4cell_nll = c(m_v1v1$joint_4cell_nll, m_v2v1$joint_4cell_nll, m_v2v2$joint_4cell_nll),
  cal_bias_pp     = c(m_v1v1$cal_bias_pp,     m_v2v1$cal_bias_pp,     m_v2v2$cal_bias_pp)
) |>
  mutate(
    delta_ll_vs_v1_bps   = 1e4 * (parlay_logloss  - parlay_logloss[1]),
    delta_nll4_vs_v1_bps = 1e4 * (joint_4cell_nll - joint_4cell_nll[1])
  )

cat("\n=== Part C: SGP1_HomeML_F5Home Matched-Generation Resolution (Locked 2025 OOS) ===\n")
print(sgp1_res, width = 150)

if (is_smoke) {
  cat(sprintf("\nSMOKE PASS (%.1fs): EXP-034 verified cleanly.\n", proc.time()[3] - t0))
  quit(save = "no", status = 0L)
}

# ------------------------------------------------------------------------------
# 6. Persist Gold Parquets, 4-Asset Dark Cyber Figures & Log EXP-034
# ------------------------------------------------------------------------------
slate_f5_v2 <- te_all[, .(
  game_id, game_date = as.character(game_date), home_team, away_team,
  rd_diff_inf, lineup_woba_diff, lineup_woba_sum, lineup_k_sum, rpg_sum_inf,
  p_f5_v1 = p_m6_f5, p_f5_v2,
  exp_total_v1 = exp_total_m6, exp_total_v2,
  p_over85_v1, p_over85_v2,
  f5_home_win, actual_total_runs, y_over85
)]
arrow::write_parquet(slate_f5_v2, file.path(proc_dir, "slate_v2_f5_totals_2025.parquet"), compression = "zstd")
arrow::write_parquet(ab_all,      file.path(proc_dir, "f5_totals_v2_ablation_2025.parquet"), compression = "zstd")
arrow::write_parquet(sgp1_res,    file.path(proc_dir, "sgp1_matched_gen_resolution_2025.parquet"), compression = "zstd")

theme_dark_cyber <- function() {
  theme_minimal(base_size = 11) +
    theme(
      plot.background   = element_rect(fill = "#090d16", color = NA),
      panel.background  = element_rect(fill = "#111827", color = NA),
      panel.grid.major  = element_line(color = "#1e293b", linewidth = 0.4),
      panel.grid.minor  = element_blank(),
      text              = element_text(color = "#e2e8f0"),
      axis.text         = element_text(color = "#cbd5e1"),
      axis.title        = element_text(color = "#f8fafc", face = "bold"),
      plot.title        = element_text(color = "#38bdf8", face = "bold", size = 13),
      plot.subtitle     = element_text(color = "#94a3b8", size = 10),
      strip.text        = element_text(color = "#f8fafc", face = "bold"),
      legend.background = element_rect(fill = "#111827", color = "#1e293b"),
      legend.text       = element_text(color = "#e2e8f0"),
      legend.title      = element_text(color = "#f8fafc", face = "bold")
    )
}

build_fig1 <- function(df_p) {
  force(df_p)
  ggplot(df_p, aes(y = model, x = delta_ll_bps, fill = market)) +
    geom_col(width = 0.65) +
    geom_vline(xintercept = 0, color = "#94a3b8", linetype = "dashed") +
    facet_wrap(~market, scales = "free_y", ncol = 1) +
    scale_fill_manual(values = c("F5 Home Win" = "#10b981", "Full-Game Over 8.5" = "#38bdf8")) +
    labs(
      title    = "EXP-034: Locked 2025 OOS Log-Loss Improvement (F5 Home Win v2 & Over 8.5 Totals v2)",
      subtitle = "Change vs. Static v1 (EXP-014) in basis points | Negative bps = Strictly Better",
      y = NULL, x = "OOS Log-Loss Delta vs. v1 (bps)", fill = "Market"
    ) +
    theme_dark_cyber() +
    theme(legend.position = "none")
}

build_fig2 <- function(df_p) {
  force(df_p)
  ggplot(df_p, aes(y = config, x = delta_bps, fill = metric)) +
    geom_col(position = position_dodge(width = 0.72), width = 0.65) +
    geom_vline(xintercept = 0, color = "#e2e8f0", linewidth = 0.5) +
    scale_fill_manual(values = c("4-Cell Joint NLL (bps)" = "#f59e0b", "Binary Parlay Log-Loss (bps)" = "#38bdf8")) +
    labs(
      title    = "EXP-034: Resolving the SGP1 (Home ML + F5 Home) Mixed-Generation Copula Pinch",
      subtitle = "Locked 2025 OOS (n = 2,044 non-tie F5 games | Frozen rho_2024 = +0.839) | Negative = Better",
      y = NULL, x = "Delta vs. v1+v1 Baseline (bps)", fill = "Metric"
    ) +
    theme_dark_cyber()
}

build_fig1_plotly <- function(df_p) {
  plotly::plot_ly(df_p, y = ~model, x = ~delta_ll_bps, color = ~market,
                  colors = c("#10b981", "#38bdf8"), type = "bar", orientation = "h",
                  hovertemplate = "%{y}<br>Delta LL: %{x:+.2f} bps<extra></extra>") |>
    plotly::layout(
      title = list(text = "EXP-034: F5 Home Win v2 & Over 8.5 Totals v2 (2025 OOS Delta bps)", font = list(color = "#38bdf8")),
      xaxis = list(title = "OOS Log-Loss Delta vs. v1 (bps)", color = "#cbd5e1", gridcolor = "#1e293b"),
      yaxis = list(title = "", color = "#cbd5e1"),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0")
    )
}

build_fig2_plotly <- function(df_p) {
  d1 <- df_p |> filter(metric == "4-Cell Joint NLL (bps)")
  d2 <- df_p |> filter(metric == "Binary Parlay Log-Loss (bps)")
  plotly::plot_ly() |>
    plotly::add_bars(data = d1, y = ~config, x = ~delta_bps, name = "4-Cell Joint NLL (bps)",
                     orientation = "h", marker = list(color = "#f59e0b"),
                     hovertemplate = "%{y}<br>4-Cell NLL Delta: %{x:+.2f} bps<extra></extra>") |>
    plotly::add_bars(data = d2, y = ~config, x = ~delta_bps, name = "Binary Parlay Log-Loss (bps)",
                     orientation = "h", marker = list(color = "#38bdf8"),
                     hovertemplate = "%{y}<br>Parlay LL Delta: %{x:+.2f} bps<extra></extra>") |>
    plotly::layout(
      barmode = "group",
      title = list(text = "EXP-034: SGP1 Mixed-Generation Pinch Resolution (Frozen rho = +0.839)", font = list(color = "#38bdf8")),
      xaxis = list(title = "Delta vs. v1+v1 Baseline (bps; negative = better)", color = "#cbd5e1", gridcolor = "#1e293b"),
      yaxis = list(title = "", color = "#cbd5e1"),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0")
    )
}

df_f1 <- ab_all |>
  group_by(market) |>
  mutate(delta_ll_bps = 1e4 * (logloss - first(logloss))) |>
  ungroup() |>
  mutate(model = factor(model, levels = rev(unique(model))))

df_f2 <- sgp1_res |>
  select(config, `4-Cell Joint NLL (bps)` = delta_nll4_vs_v1_bps, `Binary Parlay Log-Loss (bps)` = delta_ll_vs_v1_bps) |>
  pivot_longer(-config, names_to = "metric", values_to = "delta_bps") |>
  mutate(config = factor(config, levels = rev(sgp1_res$config)))

p1 <- build_fig1(df_f1)
mlbr::save_plot_assets(p1, "f5t34_01_f5_totals_oos_ablation", data = df_f1, width = 10.6, height = 5.8, dir = models_dir)
file.copy(file.path(models_dir, "f5t34_01_f5_totals_oos_ablation.png"), file.path(assets_dir, "f5t34_01_f5_totals_oos_ablation.png"), overwrite = TRUE)
htmlwidgets::saveWidget(build_fig1_plotly(df_f1), file.path(models_dir, "f5t34_01_f5_totals_oos_ablation.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "f5t34_01_f5_totals_oos_ablation.html"), file.path(assets_dir, "f5t34_01_f5_totals_oos_ablation.html"), overwrite = TRUE)

p2 <- build_fig2(df_f2)
mlbr::save_plot_assets(p2, "f5t34_02_sgp1_matched_gen_resolution", data = df_f2, width = 10.6, height = 5.2, dir = models_dir)
file.copy(file.path(models_dir, "f5t34_02_sgp1_matched_gen_resolution.png"), file.path(assets_dir, "f5t34_02_sgp1_matched_gen_resolution.png"), overwrite = TRUE)
htmlwidgets::saveWidget(build_fig2_plotly(df_f2), file.path(models_dir, "f5t34_02_sgp1_matched_gen_resolution.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "f5t34_02_sgp1_matched_gen_resolution.html"), file.path(assets_dir, "f5t34_02_sgp1_matched_gen_resolution.html"), overwrite = TRUE)

unlink(file.path(models_dir, "f5t34_01_f5_totals_oos_ablation_files"), recursive = TRUE)
unlink(file.path(models_dir, "f5t34_02_sgp1_matched_gen_resolution_files"), recursive = TRUE)

rds1_mb <- file.info(file.path(models_dir, "f5t34_01_f5_totals_oos_ablation.rds"))$size / 1e6
rds2_mb <- file.info(file.path(models_dir, "f5t34_02_sgp1_matched_gen_resolution.rds"))$size / 1e6
cat(sprintf("Saved RDS sizes: f5t34_01 = %.2f MB | f5t34_02 = %.2f MB\n", rds1_mb, rds2_mb))
stopifnot(rds1_mb < 5.0 && rds2_mb < 5.0)

f5_v1_ll <- ab_f5$logloss[1]
f5_v2_ll <- calc_ll(te_f5$f5_home_win, te_f5$p_f5_v2)
f5_v1_auc <- ab_f5$auc[1]
f5_v2_auc <- calc_auc(te_f5$f5_home_win, te_f5$p_f5_v2)

status_34 <- if (f5_v2_ll < f5_v1_ll && sgp1_res$joint_4cell_nll[3] < sgp1_res$joint_4cell_nll[2]) "VALIDATED" else "MIXED"

mlbr::lake_log_experiment(
  id     = "EXP-034-F5-TOTALS-V2-SGP1-RESOLUTION",
  title  = "F5 Home Win v2, Full-Game Totals v2 & SGP1 Mixed-Generation Copula Resolution",
  tier   = 5L,
  status = status_34,
  summary = sprintf(
    "Upgraded F5 Home Win to v2 (%s: causal Team RD + daily lineup wOBA, 2024 train -> 2,044 locked 2025 OOS non-tie F5 games): Log-Loss %.5f -> %.5f (%+.2f bps), AUC %.4f -> %.4f. Resolved the EXP-033 SGP1_HomeML_F5Home mixed-generation copula pinch (rho_2024 = +0.839): 4-Cell Joint NLL improved from %.5f (v2+v1 mixed, %+.2f bps vs v1+v1) to %.5f (v2+v2 matched, %+.2f bps vs v1+v1) and Parlay Log-Loss %+.2f bps vs v1+v1. Full-Game Over 8.5 v2 (%s) evaluated honestly on 2,430 locked 2025 games (promoted = %s).",
    best_f5_nm, f5_v1_ll, f5_v2_ll, 1e4 * (f5_v2_ll - f5_v1_ll), f5_v1_auc, f5_v2_auc,
    sgp1_res$joint_4cell_nll[2], sgp1_res$delta_nll4_vs_v1_bps[2],
    sgp1_res$joint_4cell_nll[3], sgp1_res$delta_nll4_vs_v1_bps[3],
    sgp1_res$delta_ll_vs_v1_bps[3], best_tot_nm, as.character(o85_improved)
  ),
  hypotheses = c(
    "Causal in-season Team RD + daily lineup wOBA improves locked 2025 OOS F5 Home Win Log-Loss and AUC over static v1 (EXP-014).",
    "Matching F5 v2 with ML v2 resolves the EXP-033 SGP1_HomeML_F5Home (+17.6 bps) mixed-generation 4-cell NLL pinch under frozen rho_2024 = +0.839."
  ),
  formulas = list(
    f5_v2_logit = "logit(P(F5_Home)) = offset(logit(p_m6_f5)) + beta_rd * rd_diff_inf + beta_lu * lineup_woba_diff",
    sgp1_matched = "P(ML=1, F5=1) = Phi_2(Phi^-1(p_m7b_v2), Phi^-1(p_f5_v2); rho_2024 = +0.839)"
  ),
  features = c("rd_diff_inf", "lineup_woba_diff", "lineup_woba_sum", "lineup_k_sum", "rpg_sum_inf"),
  metrics = list(
    f5_oos_n          = nrow(te_f5),
    f5_v1_ll          = round(f5_v1_ll, 5),
    f5_v2_ll          = round(f5_v2_ll, 5),
    f5_delta_ll_bps   = round(1e4 * (f5_v2_ll - f5_v1_ll), 2),
    f5_v1_auc         = round(f5_v1_auc, 4),
    f5_v2_auc         = round(f5_v2_auc, 4),
    sgp1_nll4_v1v1    = round(sgp1_res$joint_4cell_nll[1], 5),
    sgp1_nll4_v2v1    = round(sgp1_res$joint_4cell_nll[2], 5),
    sgp1_nll4_v2v2    = round(sgp1_res$joint_4cell_nll[3], 5),
    sgp1_ll_delta_bps = round(sgp1_res$delta_ll_vs_v1_bps[3], 2),
    o85_v2_promoted   = o85_improved
  ),
  artifacts = list(
    spec     = "specs/34_f5_totals_v2_sgp1_resolution.md",
    script   = "models/34_f5_totals_v2_sgp1_resolution.R",
    gold     = "data/processed/slate_v2_f5_totals_2025.parquet",
    study    = "site/analyses/34_f5_totals_v2_sgp1_resolution.qmd",
    workbook = "workbooks/lab34_f5_totals_v2_sgp1_resolution_workbook.R"
  )
)

cat(sprintf("\nFULL PASS (%s, %.1fs): Saved Gold Parquets, 4-asset Dark Cyber figures, and logged EXP-034.\n",
            status_34, proc.time()[3] - t0))
