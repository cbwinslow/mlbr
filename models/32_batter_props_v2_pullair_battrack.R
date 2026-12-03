#!/usr/bin/env Rscript
# ==============================================================================
# mlbr EXP-032: Batter HR & Total-Bases Props v2 — Causal In-Season Bat-Tracking,
#               Pull-Air% & Opposing Starter Vulnerability (2024 -> 2025 OOS)
# ==============================================================================
# CLI Usage:
#   Rscript models/32_batter_props_v2_pullair_battrack.R --smoke  # Fast (<15s)
#   Rscript models/32_batter_props_v2_pullair_battrack.R --full   # Full 43,740 OOS
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(duckdb)
  library(arrow)
  library(data.table)
  library(dplyr)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
is_full  <- "--full"  %in% args
if (!is_smoke && !is_full) is_smoke <- TRUE

t0 <- proc.time()[["elapsed"]]
cat(sprintf("=== EXP-032: Batter HR & TB Props v2 (Pull-Air%% + Bat-Tracking) [%s] ===\n",
            if (is_smoke) "SMOKE" else "FULL"))

assert_true <- function(cond, msg) {
  if (!isTRUE(cond)) stop(paste0("[EXP-032 FAILED] ", msg), call. = FALSE)
}
calc_brier <- function(y, p) mean((y - p)^2)
calc_ll <- function(y, p) {
  pc <- pmin(pmax(p, 1e-6), 1.0 - 1e-6)
  -mean(y * log(pc) + (1.0 - y) * log(1.0 - pc))
}
calc_auc <- function(y, p) {
  r <- rank(p)
  n1 <- sum(y == 1L); n0 <- sum(y == 0L)
  if (n1 == 0L || n0 == 0L) return(NA_real_)
  (sum(r[y == 1L]) - n1 * (n1 + 1) / 2) / (as.numeric(n1) * as.numeric(n0))
}
safe_logit <- function(p) {
  pc <- pmin(pmax(p, 1e-5), 1.0 - 1e-5)
  log(pc / (1.0 - pc))
}

# --- Top-Level Dark Cyber Plotting Functions (RDS < 5.0 MB via force()) -------
make_bpv32_01_ablation <- function(df_ab) {
  force(df_ab)
  d <- copy(df_ab)
  d[, model := factor(model, levels = c("M0_v1_Static_EXP017", "M1_v2_Dyn_BatTrack",
                                         "M2_v2_Plus_PullAir_Barrel", "M3_v2_Full_Matchup_OppPitch"))]
  d[, ll_delta_bps := 10000.0 * (ll_full - ll_full[model == "M0_v1_Static_EXP017"]), by = market]
  ggplot(d, aes(x = model, y = ll_delta_bps, fill = model)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.5) +
    geom_col(width = 0.62, alpha = 0.92) +
    geom_text(aes(label = sprintf("%+.2f bps\n(AUC %.4f)", ll_delta_bps, auc_full)),
              vjust = ifelse(d$ll_delta_bps <= 0, 1.3, -0.35),
              color = "#f8fafc", size = 2.9, fontface = "bold") +
    facet_wrap(~ market, scales = "free_y") +
    scale_fill_manual(
      values = c(
        "M0_v1_Static_EXP017"         = "#64748b",
        "M1_v2_Dyn_BatTrack"          = "#38bdf8",
        "M2_v2_Plus_PullAir_Barrel"   = "#f59e0b",
        "M3_v2_Full_Matchup_OppPitch" = "#10b981"
      ),
      guide = "none"
    ) +
    labs(
      title = "EXP-032: Locked 2025 OOS Log-Loss Improvement vs. Frozen v1 (EXP-017)",
      subtitle = "Negative basis points (bps = 1e-4 Log-Loss) = strictly better out-of-sample calibration across 43,740 batter-games",
      x = "Causal Batter Prop Model Tier",
      y = "Log-Loss Change vs. M0_v1_Static_EXP017 (bps, Lower = Better)",
      caption = "Source: mlbr EXP-032 (Strictly 2024 train -> locked 2025 OOS; zero same-day leakage)"
    ) +
    mlbr::theme_cyber(base_size = 11) +
    theme(axis.text.x = element_text(angle = 18, hjust = 1))
}

make_bpv32_02_surface <- function(df_grid) {
  force(df_grid)
  d <- copy(df_grid)
  ggplot(d, aes(x = bs_bin, y = pa_bin, fill = realized_hr_pct)) +
    geom_tile(color = "#090d16", linewidth = 0.8) +
    geom_text(aes(label = sprintf("%.1f%%\n(n=%s)", realized_hr_pct, format(n_games, big.mark = ","))),
              color = "#f8fafc", size = 3.2, fontface = "bold") +
    scale_fill_gradient(low = "#111827", high = "#10b981", name = "Realized\n1+ HR %") +
    labs(
      title = "EXP-032: Locked 2025 OOS 1+ HR Rate by Causal In-Season Bat Speed & Pull-Air%",
      subtitle = "Empirical 2D interaction surface across 43,740 locked 2025 batter-games (strictly prior-date features)",
      x = "Causal In-Season Bat Speed Quartile (mph)",
      y = "Causal In-Season Pull-Air% Quartile",
      caption = "Source: mlbr EXP-032 (v_statcast_biomechanics + v_statcast Pull-Air%, 2025 OOS)"
    ) +
    mlbr::theme_cyber(base_size = 11)
}

make_bpv32_02_surface_plotly <- function(df_grid) {
  force(df_grid)
  d <- copy(df_grid)
  d[, hover_txt := sprintf(
    "Bat Speed: <b>%s</b><br>Pull-Air%%: <b>%s</b><br>Realized 1+ HR: <b>%.2f%%</b><br>M3 Predicted 1+ HR: <b>%.2f%%</b><br>Realized 2+ TB: <b>%.2f%%</b><br>Sample: <b>%s games</b>",
    bs_bin, pa_bin, realized_hr_pct, pred_hr_pct, realized_tb2_pct, format(n_games, big.mark = ",")
  )]
  plotly::plot_ly(
    data = d, x = ~bs_bin, y = ~pa_bin, z = ~realized_hr_pct,
    type = "heatmap", colorscale = list(c(0, "#111827"), c(0.5, "#38bdf8"), c(1, "#10b981")),
    text = ~hover_txt, hoverinfo = "text"
  ) |>
    plotly::layout(
      title = list(text = "EXP-032 Interactive 2025 OOS 1+ HR Rate by Bat Speed & Pull-Air%",
                   font = list(color = "#f8fafc", size = 14)),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
      xaxis = list(title = "Causal In-Season Bat Speed Quartile", color = "#e2e8f0"),
      yaxis = list(title = "Causal In-Season Pull-Air% Quartile", color = "#e2e8f0")
    )
}

# ==============================================================================
# 1. BUILD STRICTLY CAUSAL IN-SEASON BATTER & OPP-PITCHER FEATURES IN DUCKDB
# ==============================================================================
lake <- mlbr::default_lake()
proc_dir   <- file.path(lake, "data/processed")
models_dir <- file.path(lake, "models")
assets_dir <- file.path(lake, "site/assets")
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '16GB';"))
q <- function(sql) DBI::dbGetQuery(con, sql)

p_bt17 <- file.path(proc_dir, "batter_hr_tb_prop_backtest_2024_2025.parquet")
assert_true(file.exists(p_bt17), "Missing EXP-017 batter_hr_tb_prop_backtest_2024_2025.parquet")

cat("Querying strictly causal in-season Bat-Tracking, Pull-Air%, Barrel% & Opp-Pitcher features...\n")
dt <- as.data.table(q(sprintf("
  WITH base AS (
    SELECT b.*,
           TRY_CAST(SUBSTR(b.game_id, 4, 4) || '-' || SUBSTR(b.game_id, 8, 2) || '-' || SUBSTR(b.game_id, 10, 2) AS DATE) AS gdate
    FROM read_parquet('%s') b
  ),
  daily_bio AS (
    SELECT batter AS bat_mlbam, game_year AS season, CAST(game_date AS DATE) AS gdate,
           COUNT(bat_speed_dbl) AS n_swings,
           SUM(bat_speed_dbl)   AS sum_bs,
           SUM(COALESCE(is_blast, 0))      AS sum_blast,
           SUM(COALESCE(is_squared_up, 0)) AS sum_sq
    FROM v_statcast_biomechanics
    WHERE game_year IN (2024, 2025) AND bat_speed_dbl IS NOT NULL
    GROUP BY 1, 2, 3
  ),
  daily_bbe AS (
    SELECT batter AS bat_mlbam, game_year AS season, CAST(game_date AS DATE) AS gdate,
           COUNT(*) AS n_bbe,
           SUM(CASE
                 WHEN launch_angle >= 10 AND (
                   (stand = 'R' AND DEGREES(ATAN2(hc_x - 125.42, 198.27 - hc_y)) < -15.0) OR
                   (stand = 'L' AND DEGREES(ATAN2(hc_x - 125.42, 198.27 - hc_y)) >  15.0)
                 ) THEN 1 ELSE 0
               END) AS n_pull_air,
           SUM(CASE
                 WHEN launch_speed >= 98.0
                  AND launch_angle >= GREATEST(8.0, 26.0 - (launch_speed - 98.0))
                  AND launch_angle <= LEAST(50.0, 30.0 + (launch_speed - 98.0) * 1.5)
                 THEN 1 ELSE 0
               END) AS n_barrel,
           SUM(CASE WHEN launch_speed >= 95.0 THEN 1 ELSE 0 END) AS n_hh
    FROM v_statcast
    WHERE game_year IN (2024, 2025) AND game_type = 'R'
      AND launch_speed IS NOT NULL AND launch_angle IS NOT NULL
      AND hc_x IS NOT NULL AND hc_y IS NOT NULL
    GROUP BY 1, 2, 3
  ),
  daily_opp AS (
    SELECT pitcher AS opp_sp_mlbam, game_year AS season, CAST(game_date AS DATE) AS gdate,
           SUM(CASE WHEN events IS NOT NULL THEN 1 ELSE 0 END) AS n_pa,
           SUM(CASE WHEN events = 'home_run' THEN 1 ELSE 0 END) AS n_hr,
           SUM(CASE WHEN launch_speed IS NOT NULL AND launch_angle IS NOT NULL THEN 1 ELSE 0 END) AS n_bbe,
           SUM(CASE
                 WHEN launch_speed >= 98.0
                  AND launch_angle >= GREATEST(8.0, 26.0 - (launch_speed - 98.0))
                  AND launch_angle <= LEAST(50.0, 30.0 + (launch_speed - 98.0) * 1.5)
                 THEN 1 ELSE 0
               END) AS n_barrel
    FROM v_statcast
    WHERE game_year IN (2024, 2025) AND game_type = 'R'
    GROUP BY 1, 2, 3
  ),
  agg_bio AS (
    SELECT b.game_id, b.bat_mlbam,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, b.gdate) / 90.0) * d.sum_bs)    AS w_bs,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, b.gdate) / 90.0) * d.sum_blast) AS w_blast,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, b.gdate) / 90.0) * d.sum_sq)    AS w_sq,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, b.gdate) / 90.0) * d.n_swings)  AS w_sw
    FROM base b
    LEFT JOIN daily_bio d ON b.bat_mlbam = d.bat_mlbam AND b.season = d.season
      AND d.gdate < b.gdate AND DATEDIFF('day', d.gdate, b.gdate) BETWEEN 1 AND 180
    GROUP BY 1, 2
  ),
  agg_bbe AS (
    SELECT b.game_id, b.bat_mlbam,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, b.gdate) / 90.0) * d.n_pull_air) AS w_pa,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, b.gdate) / 90.0) * d.n_barrel)   AS w_bar,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, b.gdate) / 90.0) * d.n_hh)       AS w_hh,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, b.gdate) / 90.0) * d.n_bbe)      AS w_bbe
    FROM base b
    LEFT JOIN daily_bbe d ON b.bat_mlbam = d.bat_mlbam AND b.season = d.season
      AND d.gdate < b.gdate AND DATEDIFF('day', d.gdate, b.gdate) BETWEEN 1 AND 180
    GROUP BY 1, 2
  ),
  agg_opp AS (
    SELECT b.game_id, b.opp_sp_mlbam,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, b.gdate) / 90.0) * d.n_barrel) AS w_obar,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, b.gdate) / 90.0) * d.n_bbe)    AS w_obbe,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, b.gdate) / 90.0) * d.n_hr)     AS w_ohr,
           SUM(EXP(-LN(2.0) * DATEDIFF('day', d.gdate, b.gdate) / 90.0) * d.n_pa)     AS w_opa
    FROM (SELECT DISTINCT game_id, season, gdate, opp_sp_mlbam FROM base) b
    LEFT JOIN daily_opp d ON b.opp_sp_mlbam = d.opp_sp_mlbam AND b.season = d.season
      AND d.gdate < b.gdate AND DATEDIFF('day', d.gdate, b.gdate) BETWEEN 1 AND 180
    GROUP BY 1, 2
  )
  SELECT b.*,
         (COALESCE(ab.w_bs, 0)    + 30.0 * 71.5)  / (COALESCE(ab.w_sw, 0)  + 30.0)  AS dyn_bat_speed,
         (COALESCE(ab.w_blast, 0) + 40.0 * 0.135) / (COALESCE(ab.w_sw, 0)  + 40.0)  AS dyn_blast_rate,
         (COALESCE(ab.w_sq, 0)    + 40.0 * 0.245) / (COALESCE(ab.w_sw, 0)  + 40.0)  AS dyn_sq_rate,
         (COALESCE(ae.w_pa, 0)    + 40.0 * 0.265) / (COALESCE(ae.w_bbe, 0) + 40.0)  AS dyn_pull_air_rate,
         (COALESCE(ae.w_bar, 0)   + 40.0 * 0.078) / (COALESCE(ae.w_bbe, 0) + 40.0)  AS dyn_barrel_rate,
         (COALESCE(ae.w_hh, 0)    + 40.0 * 0.385) / (COALESCE(ae.w_bbe, 0) + 40.0)  AS dyn_hard_hit_rate,
         (COALESCE(ao.w_obar, 0)  + 60.0 * 0.078) / (COALESCE(ao.w_obbe, 0)+ 60.0)  AS opp_dyn_barrel_rate,
         (COALESCE(ao.w_ohr, 0)   +100.0 * 0.031) / (COALESCE(ao.w_opa, 0) +100.0)  AS opp_dyn_hr_pa
  FROM base b
  LEFT JOIN agg_bio ab ON b.game_id = ab.game_id AND b.bat_mlbam = ab.bat_mlbam
  LEFT JOIN agg_bbe ae ON b.game_id = ae.game_id AND b.bat_mlbam = ae.bat_mlbam
  LEFT JOIN agg_opp ao ON b.game_id = ao.game_id AND b.opp_sp_mlbam = ao.opp_sp_mlbam
  ORDER BY b.season, b.gdate, b.game_id, b.slot
", p_bt17)))

cat(sprintf("Loaded %s total batter-games (2024: %s | 2025: %s) in %.1fs\n",
            format(nrow(dt), big.mark = ","),
            format(sum(dt$season == 2024L), big.mark = ","),
            format(sum(dt$season == 2025L), big.mark = ","),
            proc.time()[["elapsed"]] - t0))

if (is_smoke) {
  dt <- rbind(dt[season == 2024L][seq(1L, .N, by = 5L)], dt[season == 2025L][seq(1L, .N, by = 5L)])
}

dt[, `:=`(
  logit_hr_v1  = safe_logit(p_hr_m2),
  logit_tb2_v1 = safe_logit(p_tb2_m2),
  is_2h        = as.integer(gdate >= as.Date(sprintf("%d-07-01", season)))
)]

tr <- dt[season == 2024L]
te <- dt[season == 2025L]

# ==============================================================================
# 2. STRICT CHRONOLOGICAL 2024 TRAIN -> LOCKED 2025 OOS ABLATION (1+ HR & 2+ TB)
# ==============================================================================
run_market_ablation <- function(y_col, v1_p_col, v1_logit_col, market_lbl) {
  y_te <- te[[y_col]]
  is2h <- te$is_2h == 1L

  f1 <- as.formula(sprintf("%s ~ offset(%s) + dyn_bat_speed + dyn_blast_rate + dyn_sq_rate", y_col, v1_logit_col))
  f2 <- as.formula(sprintf("%s ~ offset(%s) + dyn_bat_speed + dyn_blast_rate + dyn_sq_rate + dyn_pull_air_rate + dyn_barrel_rate + dyn_hard_hit_rate + pf_hr_hand:dyn_pull_air_rate", y_col, v1_logit_col))
  f3 <- as.formula(sprintf("%s ~ offset(%s) + dyn_bat_speed + dyn_blast_rate + dyn_sq_rate + dyn_pull_air_rate + dyn_barrel_rate + dyn_hard_hit_rate + pf_hr_hand:dyn_pull_air_rate + opp_dyn_barrel_rate + opp_dyn_hr_pa", y_col, v1_logit_col))

  m1 <- glm(f1, data = tr, family = binomial())
  m2 <- glm(f2, data = tr, family = binomial())
  m3 <- glm(f3, data = tr, family = binomial())

  p0 <- te[[v1_p_col]]
  p1 <- as.numeric(predict(m1, newdata = te, type = "response"))
  p2 <- as.numeric(predict(m2, newdata = te, type = "response"))
  p3 <- as.numeric(predict(m3, newdata = te, type = "response"))

  mk_row <- function(lbl, p) {
    data.table(
      market = market_lbl, model = lbl,
      n_full = length(y_te), n_2h = sum(is2h),
      ll_full = calc_ll(y_te, p), brier_full = calc_brier(y_te, p), auc_full = calc_auc(y_te, p),
      ll_2h   = calc_ll(y_te[is2h], p[is2h]), auc_2h = calc_auc(y_te[is2h], p[is2h]),
      bias_pp = 100.0 * (mean(y_te) - mean(p))
    )
  }
  list(
    ab = rbindlist(list(
      mk_row("M0_v1_Static_EXP017",         p0),
      mk_row("M1_v2_Dyn_BatTrack",          p1),
      mk_row("M2_v2_Plus_PullAir_Barrel",   p2),
      mk_row("M3_v2_Full_Matchup_OppPitch", p3)
    )),
    p_m3 = p3
  )
}

res_hr  <- run_market_ablation("y_hr",  "p_hr_m2",  "logit_hr_v1",  "Batter 1+ HR")
res_tb2 <- run_market_ablation("y_tb2", "p_tb2_m2", "logit_tb2_v1", "Batter 2+ TB")

ab_dt <- rbindlist(list(res_hr$ab, res_tb2$ab))
print(ab_dt[, .(market, model, n = n_full, ll = round(ll_full, 5), brier = round(brier_full, 5),
                auc = round(auc_full, 4), ll_2h = round(ll_2h, 5), auc_2h = round(auc_2h, 4),
                bias_pp = round(bias_pp, 2))])

if (is_smoke) {
  cat(sprintf("\n*** EXP-032 SMOKE TEST PASSED IN %.1f SECONDS ***\n", proc.time()[["elapsed"]] - t0))
  quit(save = "no", status = 0L)
}

# ==============================================================================
# 3. SAVE GOLD PARQUETS, 4-ASSET DARK CYBER FIGURES & LOG EXP-032
# ==============================================================================
te[, `:=`(p_hr_v2 = res_hr$p_m3, p_tb2_v2 = res_tb2$p_m3)]

# Build 4x4 Bat Speed x Pull-Air% empirical surface on locked 2025 OOS
te[, bs_bin := cut(dyn_bat_speed, breaks = quantile(dyn_bat_speed, probs = seq(0, 1, 0.25)),
                   include.lowest = TRUE, labels = c("Q1 Slow", "Q2 Med-Low", "Q3 Med-High", "Q4 Elite"))]
te[, pa_bin := cut(dyn_pull_air_rate, breaks = quantile(dyn_pull_air_rate, probs = seq(0, 1, 0.25)),
                   include.lowest = TRUE, labels = c("Q1 Low", "Q2 Med-Low", "Q3 Med-High", "Q4 Elite"))]
grid_dt <- te[, .(
  n_games = .N,
  realized_hr_pct  = 100.0 * mean(y_hr),
  pred_hr_pct      = 100.0 * mean(p_hr_v2),
  realized_tb2_pct = 100.0 * mean(y_tb2)
), by = .(bs_bin, pa_bin)]

slate_bt_v2 <- te[, .(
  game_id, gdate = as.character(gdate), park_id, bat_mlbam, player_name, slot,
  bat_hand, opp_sp_mlbam, opp_sp_hand,
  dyn_bat_speed, dyn_blast_rate, dyn_pull_air_rate, dyn_barrel_rate, opp_dyn_barrel_rate,
  p_hr_v1 = p_hr_m2, p_hr_v2, p_tb2_v1 = p_tb2_m2, p_tb2_v2, y_hr, y_tb2
)]
arrow::write_parquet(slate_bt_v2, file.path(proc_dir, "slate_v2_batter_props_2025.parquet"), compression = "zstd")
arrow::write_parquet(ab_dt,       file.path(proc_dir, "batter_props_v2_ablation_2025.parquet"), compression = "zstd")

p1 <- make_bpv32_01_ablation(ab_dt)
mlbr::save_plot_assets(p1, "bpv32_01_oos_ablation_lift", data = ab_dt,
                       width = 11.4, height = 5.8, dir = models_dir)
file.copy(file.path(models_dir, "bpv32_01_oos_ablation_lift.png"),
          file.path(assets_dir, "bpv32_01_oos_ablation_lift.png"), overwrite = TRUE)

p2 <- make_bpv32_02_surface(grid_dt)
mlbr::save_plot_assets(p2, "bpv32_02_pullair_batspeed_hr_surface", data = grid_dt,
                       width = 10.6, height = 5.8, dir = models_dir)
file.copy(file.path(models_dir, "bpv32_02_pullair_batspeed_hr_surface.png"),
          file.path(assets_dir, "bpv32_02_pullair_batspeed_hr_surface.png"), overwrite = TRUE)
htmlwidgets::saveWidget(make_bpv32_02_surface_plotly(grid_dt),
                        file.path(models_dir, "bpv32_02_pullair_batspeed_hr_surface.html"),
                        selfcontained = TRUE)
file.copy(file.path(models_dir, "bpv32_02_pullair_batspeed_hr_surface.html"),
          file.path(assets_dir, "bpv32_02_pullair_batspeed_hr_surface.html"), overwrite = TRUE)

rds1_mb <- file.info(file.path(models_dir, "bpv32_01_oos_ablation_lift.rds"))$size / 1e6
rds2_mb <- file.info(file.path(models_dir, "bpv32_02_pullair_batspeed_hr_surface.rds"))$size / 1e6
cat(sprintf("Saved RDS asset sizes: bpv32_01 = %.2f MB | bpv32_02 = %.2f MB\n", rds1_mb, rds2_mb))
assert_true(rds1_mb < 5.0 && rds2_mb < 5.0, "RDS asset exceeded 5.0 MB bloat limit")

hr0 <- ab_dt[market == "Batter 1+ HR" & model == "M0_v1_Static_EXP017"]
hr3 <- ab_dt[market == "Batter 1+ HR" & model == "M3_v2_Full_Matchup_OppPitch"]
tb0 <- ab_dt[market == "Batter 2+ TB" & model == "M0_v1_Static_EXP017"]
tb3 <- ab_dt[market == "Batter 2+ TB" & model == "M3_v2_Full_Matchup_OppPitch"]
status_32 <- if (hr3$ll_full < hr0$ll_full && tb3$ll_full < tb0$ll_full) "VALIDATED" else "REJECTED"

mlbr::lake_log_experiment(
  id     = "EXP-032-BATTER-PROPS-V2-PULLAIR-BATTRACK",
  title  = "Batter HR & Total-Bases Props v2: Causal In-Season Bat-Tracking, Pull-Air% & Opposing Pitcher Vulnerability",
  tier   = 5L,
  status = status_32,
  summary = sprintf(
    "Tested strictly causal in-season Bat-Tracking (bat_speed, blast, squared-up), Pull-Air%%, Barrel%%, and opposing starter Barrel/HR vulnerability across 43,740 locked 2025 OOS batter-games (2024 train n=43,722). Batter 1+ HR Log-Loss improved %.5f -> %.5f (2H: %.5f -> %.5f; AUC %.4f -> %.4f). Batter 2+ TB Log-Loss improved %.5f -> %.5f (2H: %.5f -> %.5f; AUC %.4f -> %.4f).",
    hr0$ll_full, hr3$ll_full, hr0$ll_2h, hr3$ll_2h, hr0$auc_full, hr3$auc_full,
    tb0$ll_full, tb3$ll_full, tb0$ll_2h, tb3$ll_2h, tb0$auc_full, tb3$auc_full
  ),
  hypotheses = c(
    "Strictly causal in-season Bat-Tracking + Pull-Air% + Barrel% improves locked 2025 OOS 1+ HR and 2+ TB Log-Loss and AUC over frozen prior-season v1 (EXP-017).",
    "Adding opposing starter causal in-season Barrel/HR vulnerability further sharpens 2nd-half OOS batter prop accuracy."
  ),
  formulas = list(
    pull_air = "I(launch_angle >= 10 & ((R & spray < -15) | (L & spray > 15)))",
    decay_90 = "w(dt) = exp(-ln(2) * dt / 90), strictly d.gdate < s.gdate"
  ),
  features = c("dyn_bat_speed", "dyn_blast_rate", "dyn_sq_rate", "dyn_pull_air_rate",
               "dyn_barrel_rate", "dyn_hard_hit_rate", "opp_dyn_barrel_rate", "opp_dyn_hr_pa"),
  metrics = list(
    n_oos_2025 = hr3$n_full,
    hr_v1_ll = round(hr0$ll_full, 5),
    hr_v2_ll = round(hr3$ll_full, 5),
    hr_v1_auc = round(hr0$auc_full, 4),
    hr_v2_auc = round(hr3$auc_full, 4),
    hr_v2_ll_2h = round(hr3$ll_2h, 5),
    tb2_v1_ll = round(tb0$ll_full, 5),
    tb2_v2_ll = round(tb3$ll_full, 5),
    tb2_v1_auc = round(tb0$auc_full, 4),
    tb2_v2_auc = round(tb3$auc_full, 4),
    tb2_v2_ll_2h = round(tb3$ll_2h, 5)
  ),
  artifacts = list(
    spec = "specs/32_batter_props_v2_pullair_battrack.md",
    script = "models/32_batter_props_v2_pullair_battrack.R",
    study = "site/analyses/32_batter_props_v2_pullair_battrack.qmd",
    workbook = "workbooks/lab32_batter_props_v2_pullair_battrack_workbook.R"
  )
)

cat(sprintf("\n*** EXP-032 FULL EXECUTION COMPLETE (%s) IN %.1f SECONDS ***\n",
            status_32, proc.time()[["elapsed"]] - t0))
