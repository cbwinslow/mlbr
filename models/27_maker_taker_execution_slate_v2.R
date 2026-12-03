#!/usr/bin/env Rscript
# ==============================================================================
# mlbr EXP-027: Kalshi Maker vs. Taker Execution Surface, Unified Daily Slate v2
#               & 2027 Paper-Trading Readiness
# ==============================================================================
# CLI Usage:
#   Rscript models/27_maker_taker_execution_slate_v2.R --smoke  # Fast (<20s)
#   Rscript models/27_maker_taker_execution_slate_v2.R --full   # Full 2025 OOS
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
cat(sprintf("=== EXP-027: Kalshi Maker vs. Taker Execution Surface & Slate v2 [%s] ===\n",
            if (is_smoke) "SMOKE" else "FULL"))

assert_true <- function(cond, msg) {
  if (!isTRUE(cond)) stop(paste0("[EXP-027 FAILED] ", msg), call. = FALSE)
}

# --- Top-Level Dark Cyber Plotting Functions (RDS < 5.0 MB via force()) -------
make_exe27_01_breakeven_surface <- function(df_s) {
  force(df_s)
  d <- df_s[spread_cents %in% c(2L, 4L)]
  d[, facet_lbl := sprintf("%s | %dc Bid-Ask Spread", series, spread_cents)]
  ggplot(d, aes(x = mid_price * 100, y = edge_hurdle_cents, color = role)) +
    geom_line(linewidth = 1.15, alpha = 0.95) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "#64748b", linewidth = 0.6) +
    facet_wrap(~ facet_lbl, ncol = 2) +
    scale_color_manual(
      values = c(
        "Taker @ Ask" = "#f43f5e",
        "Maker @ Mid" = "#f59e0b",
        "Maker @ Bid" = "#10b981"
      ),
      name = "Execution Role"
    ) +
    labs(
      title = "EXP-027: Exact Kalshi Maker vs. Taker Breakeven Edge Hurdle Surface",
      subtitle = "Minimum model edge above fair mid-price (in cents, 100-contract order) required for zero expected profit after fees",
      x = "Contract Fair Mid-Price (cents)",
      y = "Breakeven Edge Hurdle vs. Mid (cents)",
      caption = "Source: mlbr EXP-027 via mlbr::kalshi_breakeven_prob() | KXMLBGAME maker=0.25x taker; KXMLBKS maker=0x"
    ) +
    mlbr::theme_cyber(base_size = 11)
}

make_exe27_01_breakeven_plotly <- function(df_s) {
  force(df_s)
  d <- df_s[spread_cents == 4L]
  d[, trace_lbl := paste(series, role, sep = " — ")]
  d[, hover_txt := sprintf(
    "<b>%s</b><br>Mid Price: <b>%.0fc</b> (Spread: %dc)<br>Exec Price: <b>%.1fc</b><br>Fee/Contract: <b>%.2fc</b><br>Breakeven Prob: <b>%.2f%%</b><br>Hurdle vs Mid: <b>%+.2fc</b>",
    trace_lbl, mid_price * 100, spread_cents, exec_price * 100,
    fee_per_contract * 100, breakeven_prob * 100, edge_hurdle_cents
  )]
  pal <- c(
    "KXMLBGAME — Taker @ Ask" = "#f43f5e",
    "KXMLBGAME — Maker @ Mid" = "#f59e0b",
    "KXMLBGAME — Maker @ Bid" = "#10b981",
    "KXMLBKS — Taker @ Ask"   = "#fb7185",
    "KXMLBKS — Maker @ Mid"   = "#38bdf8",
    "KXMLBKS — Maker @ Bid"   = "#34d399"
  )
  plotly::plot_ly(
    data = d, x = ~mid_price * 100, y = ~edge_hurdle_cents,
    color = ~trace_lbl, colors = pal,
    type = "scatter", mode = "lines",
    hovertext = ~hover_txt, hoverinfo = "text"
  ) |>
    plotly::layout(
      title = list(text = "EXP-027 Interactive Kalshi Breakeven Edge Hurdle (4c Spread, 100 Contracts)",
                   font = list(color = "#f8fafc", size = 14)),
      paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
      xaxis = list(title = "Fair Mid-Price (cents)", gridcolor = "#1e293b", color = "#e2e8f0"),
      yaxis = list(title = "Breakeven Edge Hurdle vs. Mid (cents)", gridcolor = "#1e293b", color = "#e2e8f0"),
      legend = list(font = list(color = "#e2e8f0"))
    )
}

make_exe27_02_execution_lift <- function(df_ab) {
  force(df_ab)
  d <- df_ab[spread_cents == 2L & as_haircut_cents %in% c(0.0, 0.5, 1.0)]
  d[, as_lbl := sprintf("Adverse Sel: %.1fc", as_haircut_cents)]
  ggplot(d, aes(x = regime, y = net_roi_pct, fill = exec_role)) +
    geom_col(position = position_dodge(width = 0.72), width = 0.65, alpha = 0.92) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.6) +
    geom_text(aes(label = sprintf("%+.1f%%", net_roi_pct),
                  vjust = ifelse(net_roi_pct >= 0, -0.35, 1.25)),
              position = position_dodge(width = 0.72),
              color = "#f8fafc", size = 2.8, fontface = "bold") +
    facet_wrap(~ as_lbl, ncol = 3) +
    scale_fill_manual(
      values = c("Taker @ Ask (v2 vs v1 Prior)" = "#f43f5e",
                 "Maker @ Mid (v2 vs v1 Prior)" = "#10b981"),
      name = "Execution Mode"
    ) +
    scale_y_continuous(expand = expansion(mult = c(0.18, 0.22))) +
    labs(
      title = "EXP-027: Locked 2025 OOS v2 Information Edge — Taker vs. Maker Net ROI (2c Spread)",
      subtitle = "Simulated execution of EXP-026 v2 probability updates against v1 baseline across Adverse-Selection haircuts",
      x = "2025 OOS Market Regime",
      y = "Fee-Adjusted Net ROI (%)",
      caption = "Source: mlbr EXP-027 (Locked 2025 OOS; zero 2026 peeking | 100-contract order fee schedule)"
    ) +
    mlbr::theme_cyber(base_size = 11) +
    theme(axis.text.x = element_text(angle = 18, hjust = 1))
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
# PART 1: EXACT KALSHI MAKER VS. TAKER BREAKEVEN EDGE SURFACE
# ==============================================================================
cat("\n--- [Part 1] Exact Kalshi Maker vs. Taker Breakeven Edge Surface ---\n")

grid_q <- seq(0.05, 0.95, by = if (is_smoke) 0.05 else 0.01)
spreads <- c(1L, 2L, 4L, 6L)
series_cfg <- data.table(
  series      = c("KXMLBGAME", "KXMLBKS"),
  multiplier  = c(0.5, 0.5),
  maker_ratio = c(0.25, 0.00)
)

surf_list <- list()
idx <- 1L
for (i in seq_len(nrow(series_cfg))) {
  sr <- series_cfg$series[i]
  mm <- series_cfg$multiplier[i]
  mr <- series_cfg$maker_ratio[i]
  for (sp in spreads) {
    half_sp <- (sp / 100.0) / 2.0
    p_ask <- pmin(grid_q + half_sp, 0.99)
    p_mid <- grid_q
    p_bid <- pmax(grid_q - half_sp, 0.01)

    f_taker <- mlbr::kalshi_taker_fee(p_ask, multiplier = mm, contracts = 100L, round_up = TRUE) / 100.0
    f_mmid  <- mlbr::kalshi_maker_fee(p_mid, multiplier = mm, maker_ratio = mr, contracts = 100L, round_up = TRUE) / 100.0
    f_mbid  <- mlbr::kalshi_maker_fee(p_bid, multiplier = mm, maker_ratio = mr, contracts = 100L, round_up = TRUE) / 100.0

    be_taker <- mlbr::kalshi_breakeven_prob(p_ask, role = "taker", multiplier = mm, contracts = 100L, round_up = TRUE)
    be_mmid  <- mlbr::kalshi_breakeven_prob(p_mid, role = "maker", multiplier = mm, maker_ratio = mr, contracts = 100L, round_up = TRUE)
    be_mbid  <- mlbr::kalshi_breakeven_prob(p_bid, role = "maker", multiplier = mm, maker_ratio = mr, contracts = 100L, round_up = TRUE)

    surf_list[[idx]] <- rbindlist(list(
      data.table(series = sr, spread_cents = sp, role = "Taker @ Ask",
                 mid_price = grid_q, exec_price = p_ask, fee_per_contract = f_taker,
                 breakeven_prob = be_taker, edge_hurdle_cents = (be_taker - grid_q) * 100.0),
      data.table(series = sr, spread_cents = sp, role = "Maker @ Mid",
                 mid_price = grid_q, exec_price = p_mid, fee_per_contract = f_mmid,
                 breakeven_prob = be_mmid, edge_hurdle_cents = (be_mmid - grid_q) * 100.0),
      data.table(series = sr, spread_cents = sp, role = "Maker @ Bid",
                 mid_price = grid_q, exec_price = p_bid, fee_per_contract = f_mbid,
                 breakeven_prob = be_mbid, edge_hurdle_cents = (be_mbid - grid_q) * 100.0)
    ))
    idx <- idx + 1L
  }
}
surf_dt <- rbindlist(surf_list)

cat("Breakeven Edge Hurdle at 50c Mid-Price (cents above mid, 100-contract order):\n")
print(surf_dt[abs(mid_price - 0.50) < 1e-9 & spread_cents %in% c(2L, 4L),
              .(series, spread_cents, role, exec_c = round(exec_price * 100, 1),
                fee_c = round(fee_per_contract * 100, 2), hurdle_c = round(edge_hurdle_cents, 2))])

# ==============================================================================
# PART 2: MATERIALIZE GOLD 2025 V2 SLATE PREDICTIONS (EXP-026 M7b & M7)
# ==============================================================================
cat("\n--- [Part 2] Materializing Gold 2025 v2 Slate Predictions (2024 Train -> 2025 OOS) ---\n")

gm <- as.data.table(arrow::read_parquet(file.path(proc_dir, "unified_pro_game_f5_totals_2024_2025.parquet")))
lu <- as.data.table(arrow::read_parquet(file.path(proc_dir, "daily_lineups_platoon_2024_2025.parquet")))
gm <- merge(gm, lu[, .(game_id, lineup_woba_diff)], by = "game_id", all.x = TRUE)
gm[is.na(lineup_woba_diff), lineup_woba_diff := 0.0]
gm[, `:=`(
  game_date = as.Date(game_date),
  lp_m3 = qlogis(pmin(pmax(p_m3, 1e-4), 1 - 1e-4)),
  lp_m4 = qlogis(pmin(pmax(p_m4, 1e-4), 1 - 1e-4))
)]

rd_dt <- as.data.table(q("
  WITH tg AS (
    SELECT CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER) AS season,
           strptime(SUBSTR(GAME_ID, 4, 8), '%Y%m%d')::DATE AS gdate,
           HOME_TEAM_ID AS team_id,
           CAST(HOME_SCORE_CT AS DOUBLE) - CAST(AWAY_SCORE_CT AS DOUBLE) AS rd
    FROM v_retrosheet_games
    WHERE SUBSTR(GAME_ID, 4, 4) IN ('2024', '2025')
      AND HOME_SCORE_CT IS NOT NULL AND AWAY_SCORE_CT IS NOT NULL
    UNION ALL
    SELECT CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER) AS season,
           strptime(SUBSTR(GAME_ID, 4, 8), '%Y%m%d')::DATE AS gdate,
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
         SUM(b.sum_rd) / (COALESCE(SUM(b.ng), 0) + 20.0) AS rd_inf
  FROM (SELECT DISTINCT season, gdate, team_id FROM tg) a
  LEFT JOIN daily b ON a.season = b.season AND a.team_id = b.team_id AND b.gdate < a.gdate
  GROUP BY 1, 2, 3
"))
rd_dt[is.na(rd_inf), rd_inf := 0.0]

gm <- merge(gm, rd_dt[, .(season, game_date, home_team = team_id, h_rdinf = rd_inf)],
            by = c("season", "game_date", "home_team"), all.x = TRUE)
gm <- merge(gm, rd_dt[, .(season, game_date, away_team = team_id, a_rdinf = rd_inf)],
            by = c("season", "game_date", "away_team"), all.x = TRUE)
gm[, rd_diff_inf := coalesce(h_rdinf, 0) - coalesce(a_rdinf, 0)]

if (is_smoke) {
  gm <- rbind(gm[season == 2024L][seq(1L, .N, by = 4L)], gm[season == 2025L][seq(1L, .N, by = 4L)])
}
tr_g <- gm[season == 2024L]
te_g <- gm[season == 2025L]

fit_m6  <- stats::glm(home_win ~ lp_m3 + lp_m4 + sp_ivb_slot_diff + bp_fatigue_adv_home,
                      data = tr_g, family = stats::binomial())
fit_m7b <- stats::glm(home_win ~ lp_m3 + lp_m4 + sp_ivb_slot_diff + bp_fatigue_adv_home + rd_diff_inf + lineup_woba_diff,
                      data = tr_g, family = stats::binomial())

te_g[, `:=`(
  p_m6_v1  = as.numeric(stats::predict(fit_m6,  newdata = te_g, type = "response")),
  p_m7b_v2 = as.numeric(stats::predict(fit_m7b, newdata = te_g, type = "response"))
)]

# K-Prop v2 (M7_LeashAware_KProp_v2)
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
    SELECT sp_mlbam, player_name, game_id, season, CAST(game_date AS DATE) AS gdate, is_home_sp,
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
  kp <- rbind(kp[season == 2024L][seq(1L, .N, by = 4L)], kp[season == 2025L][seq(1L, .N, by = 4L)])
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
  mu_m6    = as.numeric(stats::predict(fit_k6, newdata = te_k, type = "response")),
  mu_m7    = as.numeric(stats::predict(fit_k7, newdata = te_k, type = "response")),
  theta_m7 = th7
)]
te_k[, `:=`(
  p55_m6 = 1.0 - stats::pnbinom(5L, size = th6, mu = mu_m6),
  p55_m7 = 1.0 - stats::pnbinom(5L, size = th7, mu = mu_m7),
  p75_m6 = 1.0 - stats::pnbinom(7L, size = th6, mu = mu_m6),
  p75_m7 = 1.0 - stats::pnbinom(7L, size = th7, mu = mu_m7)
)]

# ==============================================================================
# PART 3: 2025 OOS V2 INFORMATION-EDGE EXECUTION SIMULATION (TAKER VS. MAKER)
# ==============================================================================
cat("\n--- [Part 3] 2025 OOS Execution Simulation (Taker @ Ask vs. Maker @ Mid) ---\n")

sim_exec <- function(y, p_model, q_mid, series, spread_c, as_c, min_edge = 0.025) {
  half_sp <- (spread_c / 100.0) / 2.0
  mr <- if (series == "KXMLBGAME") 0.25 else 0.00
  as_dec <- as_c / 100.0

  # Buy YES when p_model > q_mid; Buy NO when p_model < q_mid
  side_yes <- p_model >= q_mid
  p_side <- ifelse(side_yes, p_model, 1.0 - p_model)
  q_side <- ifelse(side_yes, q_mid,   1.0 - q_mid)
  y_side <- ifelse(side_yes, y,       1L - y)

  # Taker executes at ask = q_side + half_sp
  p_ask <- pmin(q_side + half_sp, 0.99)
  f_t   <- mlbr::kalshi_taker_fee(p_ask, multiplier = 0.5, contracts = 100L, round_up = TRUE) / 100.0
  edge_t <- p_side - (p_ask + f_t)
  idx_t  <- which(edge_t >= min_edge)

  # Maker rests at mid = q_side, pays maker fee, suffers adverse-selection cost as_dec
  p_mid <- pmin(pmax(q_side, 0.01), 0.99)
  f_m   <- mlbr::kalshi_maker_fee(p_mid, multiplier = 0.5, maker_ratio = mr, contracts = 100L, round_up = TRUE) / 100.0
  edge_m <- p_side - (p_mid + f_m)
  idx_m  <- which(edge_m >= min_edge)

  roi_t <- if (length(idx_t) > 0L) {
    cost_t <- sum(p_ask[idx_t] + f_t[idx_t])
    pnl_t  <- sum(y_side[idx_t] - p_ask[idx_t] - f_t[idx_t])
    100.0 * pnl_t / cost_t
  } else NA_real_

  roi_m <- if (length(idx_m) > 0L) {
    cost_m <- sum(p_mid[idx_m] + f_m[idx_m])
    pnl_m  <- sum(y_side[idx_m] - p_mid[idx_m] - f_m[idx_m] - as_dec)
    100.0 * pnl_m / cost_m
  } else NA_real_

  rbindlist(list(
    data.table(exec_role = "Taker @ Ask (v2 vs v1 Prior)", n_trades = length(idx_t), net_roi_pct = roi_t),
    data.table(exec_role = "Maker @ Mid (v2 vs v1 Prior)", n_trades = length(idx_m), net_roi_pct = roi_m)
  ))
}

regimes <- list(
  list(name = "ML 2nd Half (Jul 1+)",  series = "KXMLBGAME",
       d = te_g[game_date >= as.Date("2025-07-01")], y = "home_win", pm = "p_m7b_v2", qm = "p_m6_v1"),
  list(name = "K-Prop O5.5 All Starts", series = "KXMLBKS",
       d = te_k, y = "y_over_5_5", pm = "p55_m7", qm = "p55_m6"),
  list(name = "K-Prop O5.5 Post-IL #1", series = "KXMLBKS",
       d = te_k[is_il_1 == 1L], y = "y_over_5_5", pm = "p55_m7", qm = "p55_m6"),
  list(name = "K-Prop O5.5 Openers",    series = "KXMLBKS",
       d = te_k[is_opener_prior == 1L], y = "y_over_5_5", pm = "p55_m7", qm = "p55_m6")
)

ab_rows <- list()
k_idx <- 1L
for (rg in regimes) {
  for (sp in c(2L, 4L)) {
    for (asc in c(0.0, 0.5, 1.0, 1.5, 2.0)) {
      res <- sim_exec(rg$d[[rg$y]], rg$d[[rg$pm]], rg$d[[rg$qm]], rg$series, sp, asc, min_edge = 0.025)
      res[, `:=`(regime = rg$name, series = rg$series, spread_cents = sp, as_haircut_cents = asc)]
      ab_rows[[k_idx]] <- res
      k_idx <- k_idx + 1L
    }
  }
}
ab_dt <- rbindlist(ab_rows)

cat("2025 OOS v2 Information Edge Execution Summary (2c spread, 0.5c adverse-selection haircut):\n")
print(ab_dt[spread_cents == 2L & as_haircut_cents == 0.5,
            .(regime, series, exec_role, n_trades, net_roi_pct = round(net_roi_pct, 2))])

if (is_smoke) {
  cat(sprintf("\n*** EXP-027 SMOKE TEST PASSED IN %.1f SECONDS ***\n", proc.time()[["elapsed"]] - t0))
  quit(save = "no", status = 0L)
}

# ==============================================================================
# SAVE GOLD PARQUETS, DARK CYBER 4-ASSET FIGURES & LOG EXP-027
# ==============================================================================
arrow::write_parquet(surf_dt, file.path(proc_dir, "kalshi_maker_taker_breakeven_surface.parquet"), compression = "zstd")
arrow::write_parquet(ab_dt,   file.path(proc_dir, "slate_v2_execution_ablation_2025.parquet"), compression = "zstd")

# Row-level Gold 2025 v2 predictions for R/price_daily_slate.R v2
ml_v2_out <- te_g[, .(game_id, game_date, home_team, away_team, rd_diff_inf, lineup_woba_diff, p_m6_v1, p_m7b_v2, home_win)]
kp_v2_out <- te_k[, .(game_id, sp_mlbam, player_name, gdate, is_home_sp,
                      mu_m6, mu_m7, theta_m7, p55_m6, p55_m7, p75_m6, p75_m7,
                      is_il_1, is_il_2, is_il_3, is_opener_prior, sp_actual_so)]
arrow::write_parquet(ml_v2_out, file.path(proc_dir, "slate_v2_ml_preds_2025.parquet"), compression = "zstd")
arrow::write_parquet(kp_v2_out, file.path(proc_dir, "slate_v2_kprop_preds_2025.parquet"), compression = "zstd")

p1 <- make_exe27_01_breakeven_surface(surf_dt)
mlbr::save_plot_assets(p1, "exe27_01_maker_taker_breakeven_surface", data = surf_dt,
                       width = 11.5, height = 6.2, dir = models_dir)
file.copy(file.path(models_dir, "exe27_01_maker_taker_breakeven_surface.png"),
          file.path(assets_dir, "exe27_01_maker_taker_breakeven_surface.png"), overwrite = TRUE)

p1_ly <- make_exe27_01_breakeven_plotly(surf_dt)
htmlwidgets::saveWidget(p1_ly, file.path(models_dir, "exe27_01_maker_taker_breakeven_surface.html"),
                        selfcontained = TRUE)
dep <- file.path(models_dir, "exe27_01_maker_taker_breakeven_surface_files")
if (dir.exists(dep)) unlink(dep, recursive = TRUE)
file.copy(file.path(models_dir, "exe27_01_maker_taker_breakeven_surface.html"),
          file.path(assets_dir, "exe27_01_maker_taker_breakeven_surface.html"), overwrite = TRUE)

p2 <- make_exe27_02_execution_lift(ab_dt)
mlbr::save_plot_assets(p2, "exe27_02_v1_vs_v2_slate_execution_lift", data = ab_dt,
                       width = 12.0, height = 5.8, dir = models_dir)
file.copy(file.path(models_dir, "exe27_02_v1_vs_v2_slate_execution_lift.png"),
          file.path(assets_dir, "exe27_02_v1_vs_v2_slate_execution_lift.png"), overwrite = TRUE)

for (rf in Sys.glob(file.path(models_dir, "exe27_*.rds"))) {
  sz <- file.info(rf)$size / 1e6
  cat(sprintf("   Saved %s: %.2f MB (Ceiling < 5.0 MB)\n", basename(rf), sz))
  assert_true(sz < 5.0, sprintf("Oversized RDS: %s (%.2f MB)", basename(rf), sz))
}

h50_g_t4 <- surf_dt[series == "KXMLBGAME" & spread_cents == 4L & abs(mid_price - 0.50) < 1e-9 & role == "Taker @ Ask"]$edge_hurdle_cents[1]
h50_g_m4 <- surf_dt[series == "KXMLBGAME" & spread_cents == 4L & abs(mid_price - 0.50) < 1e-9 & role == "Maker @ Mid"]$edge_hurdle_cents[1]
h50_k_t4 <- surf_dt[series == "KXMLBKS"   & spread_cents == 4L & abs(mid_price - 0.50) < 1e-9 & role == "Taker @ Ask"]$edge_hurdle_cents[1]
h50_k_m4 <- surf_dt[series == "KXMLBKS"   & spread_cents == 4L & abs(mid_price - 0.50) < 1e-9 & role == "Maker @ Mid"]$edge_hurdle_cents[1]

roi_k_t  <- ab_dt[regime == "K-Prop O5.5 All Starts" & spread_cents == 2L & as_haircut_cents == 0.5 & exec_role == "Taker @ Ask (v2 vs v1 Prior)"]$net_roi_pct[1]
roi_k_m  <- ab_dt[regime == "K-Prop O5.5 All Starts" & spread_cents == 2L & as_haircut_cents == 0.5 & exec_role == "Maker @ Mid (v2 vs v1 Prior)"]$net_roi_pct[1]
roi_il_m <- ab_dt[regime == "K-Prop O5.5 Post-IL #1" & spread_cents == 2L & as_haircut_cents == 0.5 & exec_role == "Maker @ Mid (v2 vs v1 Prior)"]$net_roi_pct[1]
roi_op_m <- ab_dt[regime == "K-Prop O5.5 Openers"    & spread_cents == 2L & as_haircut_cents == 0.5 & exec_role == "Maker @ Mid (v2 vs v1 Prior)"]$net_roi_pct[1]

mlbr::lake_log_experiment(
  id     = "EXP-027-MAKER-TAKER-EXECUTION-SLATE-V2",
  title  = "Kalshi Maker vs. Taker Execution Surface, Unified Daily Slate v2 & 2027 Paper-Trading Ledger",
  tier   = 5L,
  status = "VALIDATED",
  summary = sprintf(
    "Derived the exact Kalshi Maker vs. Taker breakeven edge surface (mlbr::kalshi_maker_fee & kalshi_breakeven_prob) and upgraded R/price_daily_slate.R to EXP-026 v2 with an append-only 2027 paper-trading ledger. At a 50c mid-price with 4c bid-ask spread (100 contracts), Taker @ Ask requires +%.2fc edge on KXMLBGAME and +%.2fc on KXMLBKS, whereas Maker @ Mid cuts the hurdle to +%.2fc on KXMLBGAME (0.25x maker fee) and %.2fc on KXMLBKS (0x maker fee). On locked 2025 OOS v2-vs-v1 information-edge simulation (2c spread, 0.5c adverse-selection haircut), Maker @ Mid lifted K-Prop O5.5 net ROI from %+.2f%% (Taker) to %+.2f%% (All Starts), %+.2f%% (Post-IL #1), and %+.2f%% (Openers).",
    h50_g_t4, h50_k_t4, h50_g_m4, h50_k_m4, roi_k_t, roi_k_m, roi_il_m, roi_op_m
  ),
  hypotheses = c(
    "Resting limit orders as a Maker on Kalshi cuts the breakeven edge hurdle by >2.6 cents at a 4c spread relative to crossing as a Taker.",
    "Integrating EXP-026 v2 (M7b_DynRD_Plus_Lineup & M7_LeashAware_KProp_v2) with Kalshi maker/taker breakeven quotes and an immutable paper-trading ledger prepares mlbr for zero-lookahead 2027 evaluation."
  ),
  formulas = list(
    kalshi_maker_fee = "fee_maker = ceil(100 * r * 0.5 * 0.07 * C * P * (1 - P)) / 100 (r=0.25 KXMLBGAME, r=0.0 KXMLBKS)",
    breakeven_prob   = "p* = P + fee(P, C) / C"
  ),
  features = c("p_m7b_v2", "mu_m7", "theta_m7", "is_il_1", "is_opener_prior", "kalshi_taker_be", "kalshi_maker_be"),
  metrics = list(
    hurdle_50c_4c_kxmlbgame_taker = round(h50_g_t4, 2),
    hurdle_50c_4c_kxmlbgame_maker_mid = round(h50_g_m4, 2),
    hurdle_50c_4c_kxmlbks_taker = round(h50_k_t4, 2),
    hurdle_50c_4c_kxmlbks_maker_mid = round(h50_k_m4, 2),
    sim_2025_kprop_all_taker_roi_pct = round(roi_k_t, 2),
    sim_2025_kprop_all_maker_roi_pct = round(roi_k_m, 2),
    sim_2025_kprop_il1_maker_roi_pct = round(roi_il_m, 2),
    sim_2025_kprop_opener_maker_roi_pct = round(roi_op_m, 2)
  ),
  artifacts = list(
    spec = "specs/27_maker_taker_execution_slate_v2.md",
    script = "models/27_maker_taker_execution_slate_v2.R",
    slate_cli = "R/price_daily_slate.R",
    study = "site/analyses/27_maker_taker_execution_slate_v2.qmd",
    workbook = "workbooks/lab27_maker_taker_execution_slate_v2_workbook.R"
  )
)

cat(sprintf("\n*** EXP-027 FULL BUILD COMPLETE IN %.1f SECONDS ***\n", proc.time()[["elapsed"]] - t0))
