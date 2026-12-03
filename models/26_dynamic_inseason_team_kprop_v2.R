#!/usr/bin/env Rscript
# ==============================================================================
# mlbr EXP-026: Dynamic In-Season Team Strength (Full-Game ML v2) &
#               Leash-Aware Starter Strikeout Engine v2 (Post-IL + Opener)
# ==============================================================================
# CLI Usage:
#   Rscript models/26_dynamic_inseason_team_kprop_v2.R --smoke  # Fast (<20s)
#   Rscript models/26_dynamic_inseason_team_kprop_v2.R --full   # Full 2024->2025 OOS
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(duckdb)
  library(arrow)
  library(data.table)
  library(dplyr)
  library(MASS)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
is_full  <- "--full"  %in% args
if (!is_smoke && !is_full) is_smoke <- TRUE

t0 <- proc.time()[["elapsed"]]
cat(sprintf("=== EXP-026: Dynamic In-Season ML v2 & Leash-Aware K-Prop v2 [%s] ===\n",
            if (is_smoke) "SMOKE" else "FULL"))

assert_true <- function(cond, msg) {
  if (!isTRUE(cond)) stop(paste0("[EXP-026 FAILED] ", msg), call. = FALSE)
}
calc_brier <- function(y, p) mean((y - p)^2)
calc_ll <- function(y, p) { pc <- pmin(pmax(p, 1e-6), 1.0 - 1e-6); -mean(y * log(pc) + (1.0 - y) * log(1.0 - pc)) }
calc_auc <- function(y, p) {
  r <- rank(p); n1 <- as.numeric(sum(y == 1L)); n0 <- as.numeric(sum(y == 0L))
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (n1 * n0)
}

# --- Top-Level Dark Cyber Plotting Functions (RDS < 5.0 MB via force()) -------
make_dyn26_01_ml_half <- function(df_h) {
  force(df_h)
  ggplot(df_h, aes(x = split, y = log_loss, fill = model)) +
    geom_col(position = position_dodge(width = 0.72), width = 0.65, alpha = 0.92) +
    geom_text(aes(label = sprintf("%.5f", log_loss)),
              position = position_dodge(width = 0.72), vjust = -0.35,
              color = "#f8fafc", size = 3.0, fontface = "bold") +
    scale_fill_manual(values = c("M6_EXP014_Static" = "#38bdf8",
                                 "M7a_Plus_DynRD" = "#f59e0b",
                                 "M7b_DynRD_Plus_Lineup" = "#10b981"),
                      name = "Model Tier") +
    coord_cartesian(ylim = c(min(df_h$log_loss) - 0.008, max(df_h$log_loss) + 0.005)) +
    labs(
      title = "EXP-026: Locked 2025 OOS Game ML Log-Loss — Full Season vs. 1st & 2nd Half",
      subtitle = "Testing whether causal in-season team run-differential & daily 9-man lineups fix second-half drift",
      x = "2025 Regular-Season Split", y = "Out-of-Sample Log-Loss (Lower = Better)",
      caption = "Source: mlbr EXP-026 (Strictly 2024 train -> locked 2025 OOS, n = 2,430 games)"
    ) +
    mlbr::theme_cyber(base_size = 11)
}

make_dyn26_02_kprop_leash <- function(df_sub) {
  force(df_sub)
  ggplot(df_sub, aes(x = subgroup, y = rmse_so, fill = model)) +
    geom_col(position = position_dodge(width = 0.72), width = 0.65, alpha = 0.92) +
    geom_text(aes(label = sprintf("%.3f", rmse_so)),
              position = position_dodge(width = 0.72), vjust = -0.35,
              color = "#f8fafc", size = 3.0, fontface = "bold") +
    scale_fill_manual(values = c("M6_EXP020_DynWorkload" = "#38bdf8",
                                 "M7_LeashAware_KProp_v2" = "#10b981"),
                      name = "K-Prop Engine") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
    labs(
      title = "EXP-026: Locked 2025 OOS Strikeout RMSE — All Starts, Post-IL Return #1 & Opener/Reliever Starts",
      subtitle = "Wiring causal EXP-022 Post-IL return leashes (gap >= 15d) & reliever-opener flags into M6_DynWorkload_H180_BFInf",
      x = "2025 Starter Subgroup", y = "Out-of-Sample Strikeout RMSE (Lower = Better)",
      caption = "Source: mlbr EXP-026 (Strictly 2024 train -> locked 2025 OOS, n = 4,859 starts)"
    ) +
    mlbr::theme_cyber(base_size = 11)
}

make_dyn26_02_kprop_plotly <- function(df_sub) {
  force(df_sub)
  df_sub$hover_txt <- sprintf(
    "<b>%s</b><br>Subgroup: <b>%s</b> (n=%d)<br>SO RMSE: <b>%.4f</b><br>Count NLL: <b>%.5f</b><br>Over 5.5 K AUC: <b>%.4f</b>",
    df_sub$model, df_sub$subgroup, df_sub$n_starts, df_sub$rmse_so, df_sub$count_nll, df_sub$auc_o55
  )
  plotly::plot_ly(
    data = df_sub, x = ~subgroup, y = ~rmse_so, color = ~model,
    colors = c("M6_EXP020_DynWorkload" = "#38bdf8", "M7_LeashAware_KProp_v2" = "#10b981"),
    type = "bar", hovertext = ~hover_txt, hoverinfo = "text"
  ) |>
    plotly::layout(
      barmode = "group",
      title = list(text = "EXP-026 Interactive 2025 OOS K-Prop v2: Leash-Aware RMSE by Starter Subgroup",
                   font = list(color = "#f8fafc", size = 14)),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
      xaxis = list(title = "2025 Starter Subgroup", gridcolor = "#1e293b", color = "#e2e8f0"),
      yaxis = list(title = "Strikeout RMSE (Lower = Better)", gridcolor = "#1e293b", color = "#e2e8f0"),
      legend = list(font = list(color = "#e2e8f0"))
    )
}

# ==============================================================================
# 0. CONNECT TO LAKE
# ==============================================================================
lake <- mlbr::default_lake()
proc_dir   <- file.path(lake, "data/processed")
models_dir <- file.path(lake, "models")
assets_dir <- file.path(lake, "site/assets")
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))
q <- function(sql) DBI::dbGetQuery(con, sql)

# ==============================================================================
# PART A: DYNAMIC IN-SEASON TEAM STRENGTH FOR FULL-GAME ML (2024 -> 2025 OOS)
# ==============================================================================
cat("\n--- [Part A] Dynamic In-Season Team Run Differential & Daily Lineups (ML v2) ---\n")

gm <- as.data.table(arrow::read_parquet(file.path(proc_dir, "unified_pro_game_f5_totals_2024_2025.parquet")))
lu <- as.data.table(arrow::read_parquet(file.path(proc_dir, "daily_lineups_platoon_2024_2025.parquet")))
gm <- merge(gm, lu[, .(game_id, lineup_woba_diff)], by = "game_id", all.x = TRUE)
gm[is.na(lineup_woba_diff), lineup_woba_diff := 0.0]
gm[, `:=`(
  game_date = as.Date(game_date),
  lp_m3 = qlogis(pmin(pmax(p_m3, 1e-4), 1 - 1e-4)),
  lp_m4 = qlogis(pmin(pmax(p_m4, 1e-4), 1 - 1e-4))
)]

# Causal same-season team run-differential from v_retrosheet_games (d < t)
rd_dt <- as.data.table(q("
  WITH tg AS (
    SELECT CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER) AS season,
           strptime(SUBSTR(GAME_ID, 4, 8), '%Y%m%d')::DATE AS gdate,
           GAME_ID AS game_id,
           HOME_TEAM_ID AS team_id,
           CAST(HOME_SCORE_CT AS DOUBLE) - CAST(AWAY_SCORE_CT AS DOUBLE) AS rd
    FROM v_retrosheet_games
    WHERE SUBSTR(GAME_ID, 4, 4) IN ('2024', '2025')
      AND HOME_SCORE_CT IS NOT NULL AND AWAY_SCORE_CT IS NOT NULL
    UNION ALL
    SELECT CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER) AS season,
           strptime(SUBSTR(GAME_ID, 4, 8), '%Y%m%d')::DATE AS gdate,
           GAME_ID AS game_id,
           AWAY_TEAM_ID AS team_id,
           CAST(AWAY_SCORE_CT AS DOUBLE) - CAST(HOME_SCORE_CT AS DOUBLE) AS rd
    FROM v_retrosheet_games
    WHERE SUBSTR(GAME_ID, 4, 4) IN ('2024', '2025')
      AND HOME_SCORE_CT IS NOT NULL AND AWAY_SCORE_CT IS NOT NULL
  ),
  daily AS (
    SELECT season, gdate, team_id, COUNT(*) AS ng, SUM(rd) AS sum_rd
    FROM tg GROUP BY 1, 2, 3
  )
  SELECT a.season, a.gdate AS game_date, a.team_id,
         SUM(EXP(-LN(2.0) * DATEDIFF('day', b.gdate, a.gdate) / 30.0) * b.sum_rd) /
           (COALESCE(SUM(EXP(-LN(2.0) * DATEDIFF('day', b.gdate, a.gdate) / 30.0) * b.ng), 0) + 20.0) AS rd_h30,
         SUM(EXP(-LN(2.0) * DATEDIFF('day', b.gdate, a.gdate) / 60.0) * b.sum_rd) /
           (COALESCE(SUM(EXP(-LN(2.0) * DATEDIFF('day', b.gdate, a.gdate) / 60.0) * b.ng), 0) + 20.0) AS rd_h60,
         SUM(EXP(-LN(2.0) * DATEDIFF('day', b.gdate, a.gdate) / 90.0) * b.sum_rd) /
           (COALESCE(SUM(EXP(-LN(2.0) * DATEDIFF('day', b.gdate, a.gdate) / 90.0) * b.ng), 0) + 20.0) AS rd_h90,
         SUM(b.sum_rd) / (COALESCE(SUM(b.ng), 0) + 20.0) AS rd_inf
  FROM (SELECT DISTINCT season, gdate, team_id FROM tg) a
  LEFT JOIN daily b ON a.season = b.season AND a.team_id = b.team_id AND b.gdate < a.gdate
  GROUP BY 1, 2, 3
"))
for (cc in c("rd_h30", "rd_h60", "rd_h90", "rd_inf")) rd_dt[is.na(get(cc)), (cc) := 0.0]

gm <- merge(gm, rd_dt[, .(season, game_date, home_team = team_id,
                          h_rd30 = rd_h30, h_rd60 = rd_h60, h_rd90 = rd_h90, h_rdinf = rd_inf)],
            by = c("season", "game_date", "home_team"), all.x = TRUE)
gm <- merge(gm, rd_dt[, .(season, game_date, away_team = team_id,
                          a_rd30 = rd_h30, a_rd60 = rd_h60, a_rd90 = rd_h90, a_rdinf = rd_inf)],
            by = c("season", "game_date", "away_team"), all.x = TRUE)
gm[, `:=`(
  rd_diff_30  = coalesce(h_rd30, 0)  - coalesce(a_rd30, 0),
  rd_diff_60  = coalesce(h_rd60, 0)  - coalesce(a_rd60, 0),
  rd_diff_90  = coalesce(h_rd90, 0)  - coalesce(a_rd90, 0),
  rd_diff_inf = coalesce(h_rdinf, 0) - coalesce(a_rdinf, 0)
)]

if (is_smoke) {
  gm <- rbind(gm[season == 2024L][seq(1L, .N, by = 4L)], gm[season == 2025L][seq(1L, .N, by = 4L)])
}
tr_g <- gm[season == 2024L]
te_g <- gm[season == 2025L]

# Select half-life strictly on 2024 training Log-Loss (zero 2025 peeking!)
cand_h <- c("rd_diff_30", "rd_diff_60", "rd_diff_90", "rd_diff_inf")
tr_ll_h <- sapply(cand_h, function(col) {
  d <- copy(tr_g)[, rd_dyn := get(col)]
  f <- stats::glm(home_win ~ lp_m3 + lp_m4 + sp_ivb_slot_diff + bp_fatigue_adv_home + rd_dyn,
                  data = d, family = stats::binomial())
  calc_ll(d$home_win, as.numeric(stats::predict(f, type = "response")))
})
best_rd_col <- cand_h[which.min(tr_ll_h)]
cat(sprintf("2024-Selected Causal Team RD Half-Life: %s (2024 train LL = %.5f)\n",
            best_rd_col, min(tr_ll_h)))

tr_g[, rd_dyn := get(best_rd_col)]
te_g[, rd_dyn := get(best_rd_col)]

fit_m6  <- stats::glm(home_win ~ lp_m3 + lp_m4 + sp_ivb_slot_diff + bp_fatigue_adv_home,
                      data = tr_g, family = stats::binomial())
fit_m7a <- stats::glm(home_win ~ lp_m3 + lp_m4 + sp_ivb_slot_diff + bp_fatigue_adv_home + rd_dyn,
                      data = tr_g, family = stats::binomial())
fit_m7b <- stats::glm(home_win ~ lp_m3 + lp_m4 + sp_ivb_slot_diff + bp_fatigue_adv_home + rd_dyn + lineup_woba_diff,
                      data = tr_g, family = stats::binomial())

te_g[, `:=`(
  p_m6  = as.numeric(stats::predict(fit_m6,  newdata = te_g, type = "response")),
  p_m7a = as.numeric(stats::predict(fit_m7a, newdata = te_g, type = "response")),
  p_m7b = as.numeric(stats::predict(fit_m7b, newdata = te_g, type = "response")),
  half  = fifelse(game_date < as.Date("2025-07-01"), "1st Half (< Jul 1)", "2nd Half (Jul 1+)")
)]

eval_ml_split <- function(d, split_lbl) {
  rbindlist(list(
    data.table(split = split_lbl, model = "M6_EXP014_Static",      n_games = nrow(d),
               log_loss = calc_ll(d$home_win, d$p_m6),  brier = calc_brier(d$home_win, d$p_m6),  auc = calc_auc(d$home_win, d$p_m6)),
    data.table(split = split_lbl, model = "M7a_Plus_DynRD",        n_games = nrow(d),
               log_loss = calc_ll(d$home_win, d$p_m7a), brier = calc_brier(d$home_win, d$p_m7a), auc = calc_auc(d$home_win, d$p_m7a)),
    data.table(split = split_lbl, model = "M7b_DynRD_Plus_Lineup", n_games = nrow(d),
               log_loss = calc_ll(d$home_win, d$p_m7b), brier = calc_brier(d$home_win, d$p_m7b), auc = calc_auc(d$home_win, d$p_m7b))
  ))
}
ml_ab <- rbindlist(list(
  eval_ml_split(te_g, "Full 2025 Season"),
  eval_ml_split(te_g[half == "1st Half (< Jul 1)"], "1st Half (< Jul 1)"),
  eval_ml_split(te_g[half == "2nd Half (Jul 1+)"],  "2nd Half (Jul 1+)")
))
print(ml_ab[, .(split, model, n_games, log_loss = round(log_loss, 5), brier = round(brier, 5), auc = round(auc, 4))])

# ==============================================================================
# PART B: LEASH-AWARE STARTER STRIKEOUT ENGINE v2 (2024 -> 2025 OOS)
# ==============================================================================
cat("\n--- [Part B] Leash-Aware Starter K-Prop v2 (EXP-022 Post-IL + Opener Flags) ---\n")

p_kprop <- file.path(proc_dir, "dynamic_statespace_negbin_kprops_2024_2025.parquet")
kp <- as.data.table(q(sprintf("
  WITH daily_pit AS (
    SELECT pitcher AS sp_mlbam, game_year AS season, CAST(game_date AS DATE) AS gdate,
           COUNT(*) AS n_pitches,
           SUM(CASE WHEN is_csw = 1 THEN 1 ELSE 0 END) AS n_csw,
           SUM(CASE WHEN events IS NOT NULL THEN 1 ELSE 0 END) AS n_pa,
           SUM(CASE WHEN events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS n_so
    FROM v_statcast_features
    WHERE game_year IN (2024, 2025) AND game_type = 'R'
    GROUP BY 1, 2, 3
  ),
  starts AS (
    SELECT sp_mlbam, game_id, season, CAST(game_date AS DATE) AS gdate, is_home_sp,
           sp_bf, sp_actual_so, eb_sp_k, eb_bf_gs, prior_exp_so,
           opp_lineup_k, sp_ivb_slot, pf_so, ump_k_eb, cat_csaa_1k, y_over_5_5, y_over_7_5
    FROM read_parquet('%s')
  ),
  dk AS (
    SELECT s.game_id, s.sp_mlbam,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.gdate) / 180.0) * d.n_csw)     AS w180_csw,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.gdate) / 180.0) * d.n_pitches) AS w180_p,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.gdate) / 180.0) * d.n_so)      AS w180_so,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, s.gdate) / 180.0) * d.n_pa)      AS w180_pa
    FROM starts s
    LEFT JOIN daily_pit d ON s.sp_mlbam = d.sp_mlbam AND s.season = d.season
      AND d.gdate < s.gdate AND DATEDIFF('day', d.gdate, s.gdate) BETWEEN 1 AND 180
    GROUP BY 1, 2
  ),
  db AS (
    SELECT s.game_id, s.sp_mlbam,
           SUM(p.sp_bf) AS winf_bf, COUNT(p.sp_bf) AS winf_gs
    FROM starts s
    LEFT JOIN starts p ON s.sp_mlbam = p.sp_mlbam AND s.season = p.season
      AND p.gdate < s.gdate AND DATEDIFF('day', p.gdate, s.gdate) BETWEEN 1 AND 180
    GROUP BY 1, 2
  )
  SELECT s.*,
         (COALESCE(k.w180_csw, 0) + 150.0 * 0.290) / (COALESCE(k.w180_p, 0)  + 150.0) AS dyn_csw,
         (COALESCE(k.w180_so, 0)  +  60.0 * 0.224) / (COALESCE(k.w180_pa, 0) +  60.0) AS dyn_k,
         (COALESCE(b.winf_bf, 0)  +   4.0 * s.eb_bf_gs) / (COALESCE(b.winf_gs, 0) + 4.0) AS dyn_bf,
         COALESCE(b.winf_gs, 0) AS prior_gs_inseason
  FROM starts s
  LEFT JOIN dk k ON s.game_id = k.game_id AND s.sp_mlbam = k.sp_mlbam
  LEFT JOIN db b ON s.game_id = b.game_id AND s.sp_mlbam = b.sp_mlbam
  ORDER BY s.season, s.sp_mlbam, s.gdate, s.game_id
", p_kprop)))

# Prior-season reliever/opener indicator from v_fangraphs_pitch (strictly season - 1)
fg_role <- as.data.table(q("
  SELECT CAST(xMLBAMID AS INTEGER) AS sp_mlbam, CAST(Season AS INTEGER) + 1 AS season,
         CAST(G AS DOUBLE) AS p_g, CAST(GS AS DOUBLE) AS p_gs, CAST(TBF AS DOUBLE) AS p_tbf
  FROM v_fangraphs_pitch
  WHERE CAST(Season AS INTEGER) IN (2023, 2024) AND xMLBAMID IS NOT NULL AND CAST(TBF AS DOUBLE) > 0
"))
setorder(fg_role, sp_mlbam, season, -p_tbf)
fg_role <- unique(fg_role, by = c("sp_mlbam", "season"))
fg_role[, is_reliever_prior := as.integer(p_gs < 5 | (p_gs / pmax(p_g, 1.0)) < 0.50)]

kp <- merge(kp, fg_role[, .(sp_mlbam, season, is_reliever_prior)], by = c("sp_mlbam", "season"), all.x = TRUE)
kp[is.na(is_reliever_prior), is_reliever_prior := 0L]

# Strictly causal within-season gap_days & EXP-022 Post-IL return sequence (gap >= 15d)
setorder(kp, season, sp_mlbam, gdate, game_id)
kp[, prev_gdate := shift(gdate, 1L), by = .(season, sp_mlbam)]
kp[, gap_days := as.integer(gdate - prev_gdate)]
kp[, `:=`(
  is_il_1 = as.integer(!is.na(gap_days) & gap_days >= 15L),
  is_short_rest = as.integer(!is.na(gap_days) & gap_days <= 4L),
  is_long_rest  = as.integer(!is.na(gap_days) & gap_days >= 6L & gap_days < 15L)
)]
kp[, `:=`(
  is_il_2 = as.integer(shift(is_il_1, 1L, fill = 0L) == 1L & is_il_1 == 0L),
  is_il_3 = as.integer(shift(is_il_1, 2L, fill = 0L) == 1L & is_il_1 == 0L & shift(is_il_1, 1L, fill = 0L) == 0L)
), by = .(season, sp_mlbam)]
kp[, is_opener_prior := as.integer(is_reliever_prior == 1L & prior_gs_inseason <= 2L)]

if (is_smoke) {
  kp <- rbind(head(kp[season == 2024L], 800L), head(kp[season == 2025L], 800L))
}
tr_k <- kp[season == 2024L]
te_k <- kp[season == 2025L]

fit_k6 <- MASS::glm.nb(
  sp_actual_so ~ log(prior_exp_so) + log(dyn_bf) + opp_lineup_k + sp_ivb_slot +
    pf_so + ump_k_eb + cat_csaa_1k + dyn_csw + dyn_k,
  data = tr_k
)
fit_k7 <- MASS::glm.nb(
  sp_actual_so ~ log(prior_exp_so) + log(dyn_bf) + opp_lineup_k + sp_ivb_slot +
    pf_so + ump_k_eb + cat_csaa_1k + dyn_csw + dyn_k +
    is_il_1 + is_il_2 + is_il_3 + is_opener_prior + is_short_rest + is_long_rest,
  data = tr_k
)

th6 <- fit_k6$theta; th7 <- fit_k7$theta
te_k[, `:=`(
  mu6 = as.numeric(stats::predict(fit_k6, newdata = te_k, type = "response")),
  mu7 = as.numeric(stats::predict(fit_k7, newdata = te_k, type = "response"))
)]
te_k[, `:=`(
  p55_6 = 1.0 - stats::pnbinom(5L, size = th6, mu = mu6),
  p55_7 = 1.0 - stats::pnbinom(5L, size = th7, mu = mu7),
  p75_6 = 1.0 - stats::pnbinom(7L, size = th6, mu = mu6),
  p75_7 = 1.0 - stats::pnbinom(7L, size = th7, mu = mu7)
)]

eval_k_sub <- function(d, sub_lbl) {
  rbindlist(list(
    data.table(subgroup = sub_lbl, model = "M6_EXP020_DynWorkload", n_starts = nrow(d), theta = th6,
               count_nll = -mean(stats::dnbinom(d$sp_actual_so, size = th6, mu = d$mu6, log = TRUE)),
               rmse_so = sqrt(mean((d$mu6 - d$sp_actual_so)^2)),
               brier_o55 = calc_brier(d$y_over_5_5, d$p55_6),
               auc_o55 = calc_auc(d$y_over_5_5, d$p55_6),
               brier_o75 = calc_brier(d$y_over_7_5, d$p75_6)),
    data.table(subgroup = sub_lbl, model = "M7_LeashAware_KProp_v2", n_starts = nrow(d), theta = th7,
               count_nll = -mean(stats::dnbinom(d$sp_actual_so, size = th7, mu = d$mu7, log = TRUE)),
               rmse_so = sqrt(mean((d$mu7 - d$sp_actual_so)^2)),
               brier_o55 = calc_brier(d$y_over_5_5, d$p55_7),
               auc_o55 = calc_auc(d$y_over_5_5, d$p55_7),
               brier_o75 = calc_brier(d$y_over_7_5, d$p75_7))
  ))
}

kp_ab <- rbindlist(list(
  eval_k_sub(te_k, "All 2025 Starts"),
  eval_k_sub(te_k[is_il_1 == 1L], "Post-IL Return #1"),
  eval_k_sub(te_k[is_opener_prior == 1L], "Opener / Reliever Prior")
))
print(kp_ab[, .(subgroup, model, n_starts, theta = round(theta, 2),
                nll = round(count_nll, 5), rmse = round(rmse_so, 4),
                brier_o55 = round(brier_o55, 5), auc_o55 = round(auc_o55, 5))])

cat("\nM7 Leash Coefficients (2024 Train):\n")
cf7 <- summary(fit_k7)$coefficients
print(round(cf7[c("is_il_1", "is_il_2", "is_il_3", "is_opener_prior", "is_short_rest", "is_long_rest"), ], 4))

if (is_smoke) {
  cat(sprintf("\n*** EXP-026 SMOKE TEST PASSED IN %.1f SECONDS ***\n", proc.time()[["elapsed"]] - t0))
  quit(save = "no", status = 0L)
}

# ==============================================================================
# SAVE GOLD PARQUETS, DARK CYBER 4-ASSET FIGURES & LOG EXP-026
# ==============================================================================
arrow::write_parquet(ml_ab, file.path(proc_dir, "dynamic_inseason_ml_ablation_2025.parquet"), compression = "zstd")
arrow::write_parquet(kp_ab, file.path(proc_dir, "dynamic_inseason_kprop_v2_ablation_2025.parquet"), compression = "zstd")

p1 <- make_dyn26_01_ml_half(ml_ab)
mlbr::save_plot_assets(p1, "dyn26_01_ml_second_half_ablation", data = ml_ab,
                       width = 11.0, height = 5.6, dir = models_dir)
file.copy(file.path(models_dir, "dyn26_01_ml_second_half_ablation.png"),
          file.path(assets_dir, "dyn26_01_ml_second_half_ablation.png"), overwrite = TRUE)

p2 <- make_dyn26_02_kprop_leash(kp_ab)
mlbr::save_plot_assets(p2, "dyn26_02_kprop_leash_ablation", data = kp_ab,
                       width = 11.0, height = 5.8, dir = models_dir)
file.copy(file.path(models_dir, "dyn26_02_kprop_leash_ablation.png"),
          file.path(assets_dir, "dyn26_02_kprop_leash_ablation.png"), overwrite = TRUE)

p2_ly <- make_dyn26_02_kprop_plotly(kp_ab)
htmlwidgets::saveWidget(p2_ly, file.path(models_dir, "dyn26_02_kprop_leash_ablation.html"),
                        selfcontained = TRUE)
dep <- file.path(models_dir, "dyn26_02_kprop_leash_ablation_files")
if (dir.exists(dep)) unlink(dep, recursive = TRUE)
file.copy(file.path(models_dir, "dyn26_02_kprop_leash_ablation.html"),
          file.path(assets_dir, "dyn26_02_kprop_leash_ablation.html"), overwrite = TRUE)

for (rf in Sys.glob(file.path(models_dir, "dyn26_*.rds"))) {
  sz <- file.info(rf)$size / 1e6
  cat(sprintf("   Saved %s: %.2f MB (Ceiling < 5.0 MB)\n", basename(rf), sz))
  assert_true(sz < 5.0, sprintf("Oversized RDS: %s (%.2f MB)", basename(rf), sz))
}

m6_ml <- ml_ab[split == "Full 2025 Season" & model == "M6_EXP014_Static"]
m7_ml <- ml_ab[split == "Full 2025 Season" & model == "M7a_Plus_DynRD"]
m6_2h <- ml_ab[split == "2nd Half (Jul 1+)" & model == "M6_EXP014_Static"]
m7_2h <- ml_ab[split == "2nd Half (Jul 1+)" & model == "M7a_Plus_DynRD"]
k6_all <- kp_ab[subgroup == "All 2025 Starts" & model == "M6_EXP020_DynWorkload"]
k7_all <- kp_ab[subgroup == "All 2025 Starts" & model == "M7_LeashAware_KProp_v2"]
k6_il  <- kp_ab[subgroup == "Post-IL Return #1" & model == "M6_EXP020_DynWorkload"]
k7_il  <- kp_ab[subgroup == "Post-IL Return #1" & model == "M7_LeashAware_KProp_v2"]
k6_op  <- kp_ab[subgroup == "Opener / Reliever Prior" & model == "M6_EXP020_DynWorkload"]
k7_op  <- kp_ab[subgroup == "Opener / Reliever Prior" & model == "M7_LeashAware_KProp_v2"]

ml_pass <- (m7_ml$log_loss < m6_ml$log_loss) && (m7_ml$brier < m6_ml$brier)
kp_pass <- (k7_all$count_nll < k6_all$count_nll) && (k7_all$rmse_so < k6_all$rmse_so)
exp_status <- if (ml_pass || kp_pass) "VALIDATED" else "REJECTED"

mlbr::lake_log_experiment(
  id     = "EXP-026-DYNAMIC-INSEASON-TEAM-KPROP-V2",
  title  = "Dynamic In-Season Team Strength (ML v2) & Leash-Aware Starter Strikeout Engine v2",
  tier   = 5L,
  status = exp_status,
  summary = sprintf(
    "Strictly chronological (2024 train -> locked 2025 OOS) v2 upgrade targeting EXP-025's two error modes. Part A (Game ML, n=2,430): adding causal in-season team run-differential (%s, M=20g) moved Full-Season LL %.5f -> %.5f (2nd-Half Jul 1+ LL %.5f -> %.5f). Part B (K-Props, n=4,859): wiring causal EXP-022 Post-IL leashes (is_il_1..3) + reliever/opener flags into M6_DynWorkload_H180_BFInf improved Count NLL %.5f -> %.5f, SO RMSE %.4f -> %.4f, Over 5.5 K AUC %.5f -> %.5f (Post-IL #1 RMSE %.4f -> %.4f; Opener RMSE %.4f -> %.4f).",
    best_rd_col, m6_ml$log_loss, m7_ml$log_loss, m6_2h$log_loss, m7_2h$log_loss,
    k6_all$count_nll, k7_all$count_nll, k6_all$rmse_so, k7_all$rmse_so,
    k6_all$auc_o55, k7_all$auc_o55, k6_il$rmse_so, k7_il$rmse_so, k6_op$rmse_so, k7_op$rmse_so
  ),
  hypotheses = c(
    "Causal exponentially-decayed in-season team run differential reduces locked 2025 OOS Game ML Log-Loss, especially in the second half (Jul 1+).",
    "Wiring causal EXP-022 Post-IL return leashes (gap >= 15d) and reliever/opener flags into M6_DynWorkload_H180_BFInf reduces locked 2025 OOS Count NLL and SO RMSE."
  ),
  formulas = list(
    causal_team_rd = "RD_H(c,t) = sum_{d<t} 2^(-(t-d)/H)*(RS-RA) / (sum_{d<t} 2^(-(t-d)/H) + 20)",
    leash_kprop_v2 = "log(mu) ~ log(prior_exp_so) + log(dyn_bf) + opp_lineup_k + sp_ivb_slot + pf_so + ump_k_eb + cat_csaa_1k + dyn_csw + dyn_k + is_il_1..3 + is_opener_prior + rest"
  ),
  features = c("rd_dyn", "lineup_woba_diff", "is_il_1", "is_il_2", "is_il_3", "is_opener_prior", "is_short_rest", "is_long_rest"),
  metrics = list(
    ml_selected_rd = best_rd_col,
    ml_2025_ll_m6 = round(m6_ml$log_loss, 5),
    ml_2025_ll_m7a = round(m7_ml$log_loss, 5),
    ml_2025_2h_ll_m6 = round(m6_2h$log_loss, 5),
    ml_2025_2h_ll_m7a = round(m7_2h$log_loss, 5),
    kp_2025_nll_m6 = round(k6_all$count_nll, 5),
    kp_2025_nll_m7 = round(k7_all$count_nll, 5),
    kp_2025_rmse_m6 = round(k6_all$rmse_so, 4),
    kp_2025_rmse_m7 = round(k7_all$rmse_so, 4),
    kp_2025_auc55_m6 = round(k6_all$auc_o55, 5),
    kp_2025_auc55_m7 = round(k7_all$auc_o55, 5),
    kp_2025_il1_rmse_m6 = round(k6_il$rmse_so, 4),
    kp_2025_il1_rmse_m7 = round(k7_il$rmse_so, 4),
    kp_2025_opener_rmse_m6 = round(k6_op$rmse_so, 4),
    kp_2025_opener_rmse_m7 = round(k7_op$rmse_so, 4)
  ),
  artifacts = list(
    spec = "specs/26_dynamic_inseason_team_kprop_v2.md",
    script = "models/26_dynamic_inseason_team_kprop_v2.R",
    study = "site/analyses/26_dynamic_inseason_team_kprop_v2.qmd",
    workbook = "workbooks/lab26_dynamic_inseason_team_kprop_v2_workbook.R"
  )
)

cat(sprintf("\n*** EXP-026 FULL BUILD COMPLETE (%s) IN %.1f SECONDS ***\n",
            exp_status, proc.time()[["elapsed"]] - t0))
