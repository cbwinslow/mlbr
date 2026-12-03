#!/usr/bin/env Rscript
# ==============================================================================
# EXP-039: Dynamic ML v2 (Causal In-Season Team Run Differential & Rolling
#          2024-2025 Refit) vs. Real 2026 Kalshi KXMLBGAME Prices
# Spec: specs/39_ml_v2_real_price_kalshi_2026.md (ADR-037)
#
# Strict anti-peeking & ADR-021 local_research compliance:
#   - Zero parameters refit on 2026 outcomes.
#   - Calibration (Model A / Model B) fit strictly on Dev (Mar 25 - Jun 30),
#     evaluated out-of-sample on Test (Jul 1+).
#   - Aggregate outputs only (never publishes raw/row-level market prices).
#
# CLI:
#   Rscript models/39_ml_v2_real_price_kalshi_2026.R --smoke
#   Rscript models/39_ml_v2_real_price_kalshi_2026.R --full
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(DBI); library(duckdb); library(arrow)
  library(data.table); library(dplyr); library(ggplot2)
  library(plotly); library(htmlwidgets)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
if (!is_smoke && !"--full" %in% args) is_smoke <- TRUE
t0 <- proc.time()[["elapsed"]]

N_BOOT <- if (is_smoke) 300L else 1500L
clip_p <- function(p, eps = 1e-6) pmin(pmax(as.numeric(p), eps), 1.0 - eps)
safe_logit <- function(p) qlogis(clip_p(p, 1e-5))
calc_ll <- function(y, p) { pc <- clip_p(p); -mean(y * log(pc) + (1 - y) * log(1 - pc)) }

boot_date_ci <- function(dates, val_vec, n_boot = 1500L, seed = 202639L) {
  set.seed(seed)
  dt <- data.table(day = dates, v = val_vec)
  by_d <- dt[, .(s = sum(v), n = .N), by = day]
  nd <- nrow(by_d)
  if (nd < 5L) return(c(est = mean(val_vec), lo = NA_real_, hi = NA_real_))
  idx <- matrix(sample.int(nd, nd * n_boot, replace = TRUE), nrow = nd, ncol = n_boot)
  boots <- colSums(matrix(by_d$s[idx], nrow = nd)) / colSums(matrix(by_d$n[idx], nrow = nd))
  qs <- stats::quantile(boots, c(0.025, 0.975), names = FALSE, na.rm = TRUE)
  c(est = sum(by_d$s) / sum(by_d$n), lo = qs[1L], hi = qs[2L])
}

boot_roi_ci <- function(dates, pnl_vec, cost_vec, n_boot = 1500L, seed = 202639L) {
  set.seed(seed)
  dt <- data.table(day = dates, pnl = pnl_vec, cost = cost_vec)
  by_d <- dt[, .(pnl = sum(pnl), cost = sum(cost)), by = day]
  nd <- nrow(by_d)
  if (nd < 5L || sum(cost_vec) <= 0) return(c(roi = NA_real_, lo = NA_real_, hi = NA_real_))
  idx <- matrix(sample.int(nd, nd * n_boot, replace = TRUE), nrow = nd, ncol = n_boot)
  boots <- colSums(matrix(by_d$pnl[idx], nrow = nd)) / colSums(matrix(by_d$cost[idx], nrow = nd))
  qs <- stats::quantile(boots, c(0.025, 0.975), names = FALSE, na.rm = TRUE)
  c(roi = sum(by_d$pnl) / sum(by_d$cost), lo = qs[1L], hi = qs[2L])
}

lake       <- mlbr::default_lake()
proc_dir   <- file.path(lake, "data/processed")
models_dir <- file.path(lake, "models")
assets_dir <- file.path(lake, "site/assets")
dir.create(assets_dir, showWarnings = FALSE, recursive = TRUE)

con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))
q <- function(sql) DBI::dbGetQuery(con, sql)

# ------------------------------------------------------------------------------
# 1. Fit Frozen 2024 & Rolling 2024-2025 M7a_DynRD Models (Zero 2026 Training)
# ------------------------------------------------------------------------------
cat("-> [1/6] Fitting Frozen 2024 & Rolling 2024-2025 M7a_DynRD ML v2 models...\n")
gm2425 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "unified_pro_game_f5_totals_2024_2025.parquet")))
gm2425[, game_date := as.Date(game_date)]
gm2425[, `:=`(lp_m3 = safe_logit(p_m3), lp_m4 = safe_logit(p_m4))]

# Causal in-season team RD (d < t, EB N0 = 20) for 2024-2025 from Retrosheet
td_2425 <- as.data.table(q("
  WITH tg AS (
    SELECT CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER) AS season,
           CAST(strptime(SUBSTR(GAME_ID, 4, 8), '%Y%m%d') AS DATE) AS gdate,
           HOME_TEAM_ID AS team_id,
           CAST(HOME_SCORE_CT AS DOUBLE) - CAST(AWAY_SCORE_CT AS DOUBLE) AS rd
    FROM v_retrosheet_games
    WHERE SUBSTR(GAME_ID, 4, 4) IN ('2024', '2025')
      AND HOME_SCORE_CT IS NOT NULL AND AWAY_SCORE_CT IS NOT NULL
    UNION ALL
    SELECT CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER),
           CAST(strptime(SUBSTR(GAME_ID, 4, 8), '%Y%m%d') AS DATE),
           AWAY_TEAM_ID,
           CAST(AWAY_SCORE_CT AS DOUBLE) - CAST(HOME_SCORE_CT AS DOUBLE)
    FROM v_retrosheet_games
    WHERE SUBSTR(GAME_ID, 4, 4) IN ('2024', '2025')
      AND HOME_SCORE_CT IS NOT NULL AND AWAY_SCORE_CT IS NOT NULL
  ),
  daily AS (
    SELECT season, team_id, gdate, COUNT(*) AS n_g, SUM(rd) AS sum_rd
    FROM tg GROUP BY 1, 2, 3
  )
  SELECT season, team_id, gdate,
         COALESCE(SUM(sum_rd) OVER (PARTITION BY season, team_id ORDER BY gdate ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING), 0.0) /
           (COALESCE(SUM(n_g) OVER (PARTITION BY season, team_id ORDER BY gdate ROWS BETWEEN UNBOUNDED PRECEDING AND 1 PRECEDING), 0.0) + 20.0) AS rd_inf
  FROM daily
"))
td_2425[, gdate := as.Date(gdate)]
gm2425 <- merge(gm2425, td_2425[, .(season, home_team = team_id, game_date = gdate, h_rd = rd_inf)],
                by = c("season", "home_team", "game_date"), all.x = TRUE)
gm2425 <- merge(gm2425, td_2425[, .(season, away_team = team_id, game_date = gdate, a_rd = rd_inf)],
                by = c("season", "away_team", "game_date"), all.x = TRUE)
gm2425[, rd_diff_inf := fifelse(is.na(h_rd), 0.0, h_rd) - fifelse(is.na(a_rd), 0.0, a_rd)]

tr24   <- gm2425[season == 2024L]
tr2425 <- gm2425[season %in% c(2024L, 2025L)]

fit_g1_24   <- glm(home_win ~ lp_m3 + lp_m4 + sp_ivb_slot_diff + bp_fatigue_adv_home + rd_diff_inf,
                   data = tr24, family = binomial())
fit_g2_2425 <- glm(home_win ~ lp_m3 + lp_m4 + sp_ivb_slot_diff + bp_fatigue_adv_home + rd_diff_inf,
                   data = tr2425, family = binomial())
stopifnot(nobs(fit_g1_24) == nrow(tr24), nobs(fit_g2_2425) == nrow(tr2425))
cat(sprintf("   Frozen 2024 beta(rd_diff_inf) = %+.4f (n=%d) | Refit 24-25 beta(rd_diff_inf) = %+.4f (n=%d)\n",
            coef(fit_g1_24)["rd_diff_inf"], nrow(tr24),
            coef(fit_g2_2425)["rd_diff_inf"], nrow(tr2425)))

# ------------------------------------------------------------------------------
# 2. Compute Strictly Causal 2026 In-Season Team RD (d < t, EB N0 = 20)
# ------------------------------------------------------------------------------
cat("-> [2/6] Computing strictly causal 2026 in-season team RD (d < t) & scoring 2026 games...\n")
g_preds <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_game_preds_2026.parquet")))
g_preds[, game_date := as.Date(game_date)]
g_preds[, `:=`(lp_m3 = safe_logit(p_m3), lp_m4 = safe_logit(p_m4))]

# Realized 2026 final scores from v_mlbmeta_schedule (strictly d < t)
sc26 <- as.data.table(q("
  WITH dedup AS (
    SELECT CAST(game_pk AS INTEGER) AS game_pk,
           CAST(official_date AS DATE) AS gdate,
           CAST(teams_home_team_id AS INTEGER) AS home_id,
           CAST(teams_away_team_id AS INTEGER) AS away_id,
           CAST(teams_home_score AS DOUBLE) AS hs,
           CAST(teams_away_score AS DOUBLE) AS ascore,
           ROW_NUMBER() OVER (PARTITION BY game_pk ORDER BY official_date DESC) AS rn
    FROM v_mlbmeta_schedule
    WHERE CAST(season AS INTEGER) = 2026 AND game_type = 'R'
      AND teams_home_score IS NOT NULL AND teams_away_score IS NOT NULL
  )
  SELECT game_pk, gdate, home_id, away_id, hs, ascore FROM dedup WHERE rn = 1
"))
kmap <- mlbr:::KALSHI_TEAM_IDS
id_to_code <- setNames(names(kmap), as.character(kmap))
sc26[, `:=`(home_code = unname(id_to_code[as.character(home_id)]),
            away_code = unname(id_to_code[as.character(away_id)]))]
sc26 <- sc26[!is.na(home_code) & !is.na(away_code)]

tg26 <- rbind(
  sc26[, .(team = home_code, gdate = as.Date(gdate), rd = hs - ascore)],
  sc26[, .(team = away_code, gdate = as.Date(gdate), rd = ascore - hs)]
)
daily26 <- tg26[, .(n_g = .N, sum_rd = sum(rd)), by = .(team, gdate)]
setorder(daily26, team, gdate)
daily26[, `:=`(
  cum_rd_prev = shift(cumsum(sum_rd), 1L, fill = 0.0),
  cum_ng_prev = shift(cumsum(n_g), 1L, fill = 0L)
), by = team]
daily26[, rd_inf := cum_rd_prev / (cum_ng_prev + 20.0)]

# Map g_preds home_team/away_team (Statcast/Retro codes) to Kalshi codes
tc <- as.data.table(mlbr::team_crosswalk())
code_lut <- unique(rbind(
  tc[, .(src = team_statcast, code = team_statcast)],
  tc[, .(src = team_retro,    code = team_statcast)]
), by = "src")
g_preds[home_team == "ATH", home_team := "OAK"]
g_preds[away_team == "ATH", away_team := "OAK"]
g_preds <- merge(g_preds, code_lut, by.x = "home_team", by.y = "src", all.x = TRUE); setnames(g_preds, "code", "h_code")
g_preds <- merge(g_preds, code_lut, by.x = "away_team", by.y = "src", all.x = TRUE); setnames(g_preds, "code", "a_code")
g_preds[is.na(h_code), h_code := home_team]
g_preds[is.na(a_code), a_code := away_team]

# Rolling join: strictly most recent prior game date (d < t) per team
# Merge on exact game_date first (where daily26 has exact lagged value for teams playing that date)
g_preds <- merge(g_preds, daily26[, .(h_code = team, game_date = gdate, h_rd = rd_inf)],
                 by = c("h_code", "game_date"), all.x = TRUE)
g_preds <- merge(g_preds, daily26[, .(a_code = team, game_date = gdate, a_rd = rd_inf)],
                 by = c("a_code", "game_date"), all.x = TRUE)
g_preds[, rd_diff_inf := fifelse(is.na(h_rd), 0.0, h_rd) - fifelse(is.na(a_rd), 0.0, a_rd)]
g_preds[, `:=`(
  p_g0_home = p_m6_ml,
  p_g1_home = as.numeric(predict(fit_g1_24,   newdata = g_preds, type = "response")),
  p_g2_home = as.numeric(predict(fit_g2_2425, newdata = g_preds, type = "response"))
)]
cat(sprintf("   2026 rd_diff_inf coverage: %.2f%% non-zero | range [%.2f, %.2f]\n",
            100 * mean(abs(g_preds$rd_diff_inf) > 1e-6),
            min(g_preds$rd_diff_inf), max(g_preds$rd_diff_inf)))

# ------------------------------------------------------------------------------
# 3. Load 2026 Real-Price Kalshi KXMLBGAME Gate (Exact SPEC-25 Rules)
# ------------------------------------------------------------------------------
cat("-> [3/6] Loading 2026 Kalshi KXMLBGAME gate & matching contracts...\n")
gate <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_gate_2026.parquet")))
actual_fp <- as.data.table(arrow::read_parquet(file.path(lake, "data/raw/mlbmeta/first_pitch-2026.parquet")))[
  , .(game_pk = as.integer(game_pk),
      actual_first_pitch = as.POSIXct(first_pitch_utc, tz = "UTC", format = "%Y-%m-%dT%H:%M:%OSZ"))
]
gate <- merge(gate, actual_fp, by = "game_pk", all.x = TRUE)
gate[, lead_hours := as.numeric(difftime(actual_first_pitch, cutoff, units = "hours"))]
gate[status == "included" & !is.na(lead_hours) & lead_hours > 12.0, status := "postponed_over_12h"]

hist_dir <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_market")
mk_meta <- as.data.table(q(sprintf("
  SELECT series, ticker, event_ticker, result,
         CAST(NULLIF(settlement_value_dollars, '') AS DOUBLE) AS settle_val
  FROM read_parquet('%s/series=KXMLBGAME/*.parquet', hive_partitioning = true, union_by_name = true)
  WHERE event_ticker LIKE '%%-26%%'
", hist_dir)))
mk_meta[is.na(settle_val) & result == "yes", settle_val := 1.0]
mk_meta[is.na(settle_val) & result == "no",  settle_val := 0.0]

ev_parsed <- as.data.table(mlbr::parse_kalshi_event_ticker(unique(gate$event_ticker)))[
  , .(event_ticker, away_code, home_code)
]

gm <- merge(gate[series == "KXMLBGAME" & status == "included"],
            mk_meta[, .(ticker, result, settle_val)], by = "ticker", all.x = TRUE)
gm <- merge(gm, ev_parsed, by = "event_ticker", all.x = TRUE)
gm[, `:=`(
  day              = as.Date(day),
  q_mid            = 0.5 * (bid + ask),
  spread           = ask - bid,
  y_bin            = fifelse(result == "yes", 1L, fifelse(result == "no", 0L, NA_integer_)),
  contract_code    = sub("^.*-", "", ticker)
)]
gm[, is_home_contract := (contract_code == home_code)]
gm <- merge(gm, g_preds[, .(game_pk, p_g0_home, p_g1_home, p_g2_home)], by = "game_pk", all.x = TRUE)
gm <- gm[!is.na(p_g0_home) & is.finite(q_mid)]
if (is_smoke) {
  gm <- rbind(gm[window == "development"][seq_len(min(.N, 600L))],
              gm[window == "test"][seq_len(min(.N, 600L))])
}
gm[, `:=`(
  p_g0 = fifelse(is_home_contract, p_g0_home, 1.0 - p_g0_home),
  p_g1 = fifelse(is_home_contract, p_g1_home, 1.0 - p_g1_home),
  p_g2 = fifelse(is_home_contract, p_g2_home, 1.0 - p_g2_home)
)]
cat(sprintf("   Matched KXMLBGAME contracts: Dev = %d | Test = %d (total = %d)\n",
            nrow(gm[window == "development"]), nrow(gm[window == "test"]), nrow(gm)))

# ------------------------------------------------------------------------------
# 4. Raw Model Upgrade (AC1), Incremental Info (AC2) & Execution Surface (AC3)
# ------------------------------------------------------------------------------
cat("-> [4/6] Evaluating AC1 (Raw LL), AC2 (Incremental Info), and AC3 (Execution Surface)...\n")
dev_bin  <- gm[window == "development" & !is.na(y_bin)]
test_bin <- gm[window == "test"        & !is.na(y_bin)]

eval_spec <- function(tr, ev, label, p_col) {
  tr <- copy(tr); ev <- copy(ev)
  tr[, `:=`(lq = qlogis(clip_p(q_mid, 1e-4)), lp = qlogis(clip_p(get(p_col), 1e-4)))]
  ev[, `:=`(lq = qlogis(clip_p(q_mid, 1e-4)), lp = qlogis(clip_p(get(p_col), 1e-4)))]

  fit_a <- glm(y_bin ~ lq, data = tr, family = binomial())
  fit_b <- glm(y_bin ~ lq + lp, data = tr, family = binomial())
  pa <- as.numeric(predict(fit_a, newdata = ev, type = "response"))
  pb <- as.numeric(predict(fit_b, newdata = ev, type = "response"))

  ll_v <- function(y, p) { pc <- clip_p(p); -(y * log(pc) + (1 - y) * log(1 - pc)) }
  ci_ba <- boot_date_ci(ev$day, ll_v(ev$y_bin, pb) - ll_v(ev$y_bin, pa), n_boot = N_BOOT)
  ci_g0 <- boot_date_ci(ev$day, ll_v(ev$y_bin, ev[[p_col]]) - ll_v(ev$y_bin, ev$p_g0), n_boot = N_BOOT)

  tibble(
    model = label, n_test = nrow(ev), n_dates = uniqueN(ev$day),
    ll_raw_q = calc_ll(ev$y_bin, ev$q_mid),
    ll_raw_mod = calc_ll(ev$y_bin, ev[[p_col]]),
    delta_raw_vs_g0_bps = 1e4 * ci_g0["est"],
    delta_raw_lo_bps    = 1e4 * ci_g0["lo"],
    delta_raw_hi_bps    = 1e4 * ci_g0["hi"],
    ll_A_recal_q = calc_ll(ev$y_bin, pa),
    ll_B_q_plus_mod = calc_ll(ev$y_bin, pb),
    delta_BA_bps = 1e4 * ci_ba["est"],
    delta_BA_lo_bps = 1e4 * ci_ba["lo"],
    delta_BA_hi_bps = 1e4 * ci_ba["hi"],
    beta_mod = unname(coef(fit_b)["lp"]),
    beta_pval = summary(fit_b)$coefficients["lp", "Pr(>|z|)"]
  )
}

info_tbl <- bind_rows(
  eval_spec(dev_bin, test_bin, "G0_v1_EXP025 (p_m6_ml)",        "p_g0"),
  eval_spec(dev_bin, test_bin, "G1_v2_DynRD_Frozen2024",        "p_g1"),
  eval_spec(dev_bin, test_bin, "G2_v2_DynRD_Refit2425",         "p_g2")
)
print(info_tbl[, c("model", "n_test", "ll_raw_q", "ll_raw_mod",
                   "delta_raw_vs_g0_bps", "delta_BA_bps",
                   "delta_BA_lo_bps", "delta_BA_hi_bps")], width = 140)

test_all <- gm[window == "test" & is.finite(settle_val) & is.finite(bid) & is.finite(ask)]

sim_exec <- function(dt, p_col, mode_lbl, is_maker, markout = 0.0, edge_min = 0.04) {
  d <- copy(dt)
  d[, p_use := get(p_col)]
  if (is_maker) {
    d[, `:=`(entry_yes = pmin(q_mid + markout, 0.99),
             fee_yes   = mlbr::kalshi_maker_fee(q_mid, contracts = 1L, round_up = TRUE))]
    d[, edge_yes := p_use - (q_mid + fee_yes)]
  } else {
    d[, `:=`(entry_yes = ask,
             fee_yes   = mlbr::kalshi_taker_fee(ask, multiplier = 0.5, contracts = 1L, round_up = TRUE))]
    d[, edge_yes := p_use - (ask + fee_yes)]
  }
  d <- d[edge_yes > edge_min]
  if (nrow(d) == 0L) {
    return(tibble(policy = mode_lbl, model = p_col, markout_c = 100 * markout,
                  edge_min_c = 100 * edge_min, n_trades = 0L, n_dates = 0L,
                  total_pnl = 0.0, roi_pct = NA_real_, roi_lo_pct = NA_real_, roi_hi_pct = NA_real_))
  }
  # At most 1 side per game_pk (highest net edge)
  setorder(d, game_pk, -edge_yes)
  d <- d[!duplicated(d, by = "game_pk")]
  d[, `:=`(cost = entry_yes + fee_yes, pnl = settle_val - (entry_yes + fee_yes))]
  ci <- boot_roi_ci(d$day, d$pnl, d$cost, n_boot = N_BOOT)
  tibble(
    policy = mode_lbl, model = p_col, markout_c = 100 * markout,
    edge_min_c = 100 * edge_min, n_trades = nrow(d), n_dates = uniqueN(d$day),
    total_pnl = sum(d$pnl), roi_pct = 100 * ci["roi"],
    roi_lo_pct = 100 * ci["lo"], roi_hi_pct = 100 * ci["hi"]
  )
}

exec_tbl <- bind_rows(
  sim_exec(test_all, "p_g0", "Taker @ Ask (1 Side/Game)", FALSE, 0.000, 0.04),
  sim_exec(test_all, "p_g1", "Taker @ Ask (1 Side/Game)", FALSE, 0.000, 0.04),
  sim_exec(test_all, "p_g2", "Taker @ Ask (1 Side/Game)", FALSE, 0.000, 0.04),
  sim_exec(test_all, "p_g2", "Maker @ Mid (1 Side/Game)", TRUE,  0.000, 0.04),
  sim_exec(test_all, "p_g2", "Maker @ Mid (1 Side/Game)", TRUE,  0.005, 0.04),
  sim_exec(test_all, "p_g2", "Maker @ Mid (1 Side/Game)", TRUE,  0.010, 0.04),
  sim_exec(test_all, "p_g2", "Maker @ Mid (1 Side/Game)", TRUE,  0.020, 0.04),
  sim_exec(test_all, "p_g0", "Maker @ Mid (1 Side/Game)", TRUE,  0.005, 0.04)
)
print(exec_tbl, width = 140)

r_g2  <- info_tbl[info_tbl$model == "G2_v2_DynRD_Refit2425", ]
r_ac3 <- exec_tbl[exec_tbl$policy == "Maker @ Mid (1 Side/Game)" &
                    exec_tbl$model == "p_g2" & abs(exec_tbl$markout_c - 0.5) < 1e-6, ]

ac1_pass  <- is.finite(r_g2$delta_raw_hi_bps) && (r_g2$delta_raw_hi_bps < 0)
ac2_pass  <- is.finite(r_g2$delta_BA_hi_bps)  && (r_g2$delta_BA_hi_bps < 0)
ac3_pass  <- is.finite(r_ac3$roi_lo_pct)      && (r_ac3$roi_lo_pct > 0)
deploy_ok <- ac1_pass && ac2_pass && ac3_pass

cat("\n=== Pre-Registered Gates (EXP-039) ===\n")
cat(sprintf("AC1 (v2 Refit2425 Raw LL beats v1 on 2026 Test): %s (%+.2f bps [%+.2f, %+.2f])\n",
            ac1_pass, r_g2$delta_raw_vs_g0_bps, r_g2$delta_raw_lo_bps, r_g2$delta_raw_hi_bps))
cat(sprintf("AC2 (v2 Incremental Info over Kalshi q): %s (%+.2f bps [%+.2f, %+.2f])\n",
            ac2_pass, r_g2$delta_BA_bps, r_g2$delta_BA_lo_bps, r_g2$delta_BA_hi_bps))
cat(sprintf("AC3 (Maker @ Mid 0.5c ROI > 0%%): %s (%+.2f%% [%+.2f%%, %+.2f%%], n=%d)\n",
            ac3_pass, r_ac3$roi_pct, r_ac3$roi_lo_pct, r_ac3$roi_hi_pct, r_ac3$n_trades))
cat(sprintf("FINAL LIVE DEPLOYMENT GATE (AC1 && AC2 && AC3): %s\n", deploy_ok))

if (is_smoke) {
  cat(sprintf("\nSMOKE PASS (%.1fs): EXP-039 pipeline verified cleanly.\n", proc.time()[["elapsed"]] - t0))
  quit(save = "no", status = 0L)
}

# ------------------------------------------------------------------------------
# 5. Save Aggregate-Only Gold Parquets & 4-Asset Dark Cyber Figures
# ------------------------------------------------------------------------------
cat("-> [5/6] Saving aggregate Gold Parquets & 4-asset Dark Cyber figures...\n")
arrow::write_parquet(info_tbl, file.path(proc_dir, "ml_v2_kalshi_2026_info_audit.parquet"))
arrow::write_parquet(exec_tbl, file.path(proc_dir, "ml_v2_kalshi_2026_execution_surface.parquet"))

df_f1 <- bind_rows(
  tibble(model = "Real Kalshi Midpoint q", logloss = r_g2$ll_raw_q, grp = "Market Benchmark"),
  info_tbl |> transmute(model = model, logloss = ll_raw_mod, grp = "mlbr Model")
) |> mutate(model_f = factor(model, levels = rev(model)))

p1 <- ggplot(df_f1, aes(x = model_f, y = logloss, fill = grp)) +
  geom_col(width = 0.58, alpha = 0.92) +
  geom_text(aes(label = sprintf("%.5f", logloss)), hjust = -0.1, color = "#e2e8f0", size = 3.4) +
  coord_flip(ylim = c(0.65, max(df_f1$logloss) + 0.008)) +
  scale_fill_manual(values = c("Market Benchmark" = "#10b981", "mlbr Model" = "#38bdf8")) +
  labs(
    title = "EXP-039: Dynamic ML v2 vs. Real 2026 Kalshi KXMLBGAME Midpoint",
    subtitle = sprintf("Locked 2026 Test Window (Jul 1+, n = %d contracts, %d dates) | Aggregate outputs only (ADR-021)",
                       r_g2$n_test, r_g2$n_dates),
    x = NULL, y = "Out-of-Sample Binary Log-Loss (lower = better)", fill = NULL
  ) +
  mlbr::theme_cyber() + theme(legend.position = "bottom")

mlbr::save_plot_assets(p1, "ml39_01_v1_vs_v2_vs_kalshi_2026",
                       data = df_f1, width = 10.6, height = 5.0, dir = models_dir)
file.copy(file.path(models_dir, "ml39_01_v1_vs_v2_vs_kalshi_2026.png"),
          file.path(assets_dir, "ml39_01_v1_vs_v2_vs_kalshi_2026.png"), overwrite = TRUE)

pl1 <- plotly::plot_ly(
  df_f1, y = ~model_f, x = ~logloss, color = ~grp,
  colors = c("Market Benchmark" = "#10b981", "mlbr Model" = "#38bdf8"),
  type = "bar", orientation = "h",
  text = ~sprintf("%s<br>2026 Test LL: %.5f", model, logloss), hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-039: 2026 KXMLBGAME Test Log-Loss (v1 -> v2 vs. Kalshi q)",
                 font = list(color = "#e2e8f0", size = 15)),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    xaxis = list(title = "Test Log-Loss", range = c(0.65, max(df_f1$logloss) + 0.008),
                 color = "#cbd5e1", gridcolor = "#1e293b"),
    yaxis = list(title = "", color = "#cbd5e1", gridcolor = "#1e293b"),
    legend = list(orientation = "h", y = -0.2, font = list(color = "#cbd5e1"))
  )
htmlwidgets::saveWidget(pl1, file.path(models_dir, "ml39_01_v1_vs_v2_vs_kalshi_2026.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "ml39_01_v1_vs_v2_vs_kalshi_2026.html"),
          file.path(assets_dir, "ml39_01_v1_vs_v2_vs_kalshi_2026.html"), overwrite = TRUE)
unlink(file.path(models_dir, "ml39_01_v1_vs_v2_vs_kalshi_2026_files"), recursive = TRUE)

df_f2 <- exec_tbl |>
  mutate(
    lbl = sprintf("%s | %s (mk=%.1fc, e>%.0fc)", policy, model, markout_c, edge_min_c),
    lbl_f = factor(lbl, levels = rev(lbl)),
    pos_ci = ifelse(!is.na(roi_lo_pct) & roi_lo_pct > 0, "CI > 0%", "CI spans/below 0%")
  )

p2 <- ggplot(df_f2, aes(x = lbl_f, y = roi_pct, color = pos_ci)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed", linewidth = 0.6) +
  geom_errorbar(aes(ymin = roi_lo_pct, ymax = roi_hi_pct), width = 0.25, linewidth = 0.85) +
  geom_point(size = 3.2) +
  geom_text(aes(y = roi_hi_pct, label = sprintf("%+.1f%% (n=%d)", roi_pct, n_trades)),
            hjust = -0.08, size = 3.0, color = "#cbd5e1") +
  coord_flip(ylim = c(min(df_f2$roi_lo_pct, na.rm = TRUE) - 4,
                      max(df_f2$roi_hi_pct, na.rm = TRUE) + 14)) +
  scale_color_manual(values = c("CI > 0%" = "#10b981", "CI spans/below 0%" = "#38bdf8")) +
  labs(
    title = "EXP-039: Real 2026 Kalshi KXMLBGAME Execution Surface (Taker vs. Maker @ Mid)",
    subtitle = "Locked 2026 Test Window (Jul 1+) | 95% game-date block-bootstrap CIs",
    x = NULL, y = "Net Realized ROI (%)", color = NULL
  ) +
  mlbr::theme_cyber() + theme(legend.position = "bottom")

mlbr::save_plot_assets(p2, "ml39_02_maker_taker_markout_surface_2026",
                       data = df_f2, width = 11.2, height = 5.6, dir = models_dir)
file.copy(file.path(models_dir, "ml39_02_maker_taker_markout_surface_2026.png"),
          file.path(assets_dir, "ml39_02_maker_taker_markout_surface_2026.png"), overwrite = TRUE)

pl2 <- plotly::plot_ly(
  df_f2, y = ~lbl_f, x = ~roi_pct, color = ~pos_ci,
  colors = c("CI > 0%" = "#10b981", "CI spans/below 0%" = "#38bdf8"),
  type = "scatter", mode = "markers",
  error_x = list(type = "data", symmetric = FALSE,
                 array = ~(roi_hi_pct - roi_pct), arrayminus = ~(roi_pct - roi_lo_pct)),
  marker = list(size = 9),
  text = ~sprintf("%s<br>Trades: %d (%d dates)<br>ROI: %+.2f%% [%+.2f%%, %+.2f%%]",
                  lbl, n_trades, n_dates, roi_pct, roi_lo_pct, roi_hi_pct),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-039: Real 2026 KXMLBGAME Execution Surface (95% Date-Bootstrap CIs)",
                 font = list(color = "#e2e8f0", size = 15)),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    xaxis = list(title = "Net Realized ROI (%)", color = "#cbd5e1",
                 gridcolor = "#1e293b", zerolinecolor = "#f43f5e"),
    yaxis = list(title = "", color = "#cbd5e1", gridcolor = "#1e293b"),
    legend = list(orientation = "h", y = -0.2, font = list(color = "#cbd5e1"))
  )
htmlwidgets::saveWidget(pl2, file.path(models_dir, "ml39_02_maker_taker_markout_surface_2026.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "ml39_02_maker_taker_markout_surface_2026.html"),
          file.path(assets_dir, "ml39_02_maker_taker_markout_surface_2026.html"), overwrite = TRUE)
unlink(file.path(models_dir, "ml39_02_maker_taker_markout_surface_2026_files"), recursive = TRUE)

rds1_mb <- file.info(file.path(models_dir, "ml39_01_v1_vs_v2_vs_kalshi_2026.rds"))$size / 1e6
rds2_mb <- file.info(file.path(models_dir, "ml39_02_maker_taker_markout_surface_2026.rds"))$size / 1e6
cat(sprintf("Saved RDS sizes: ml39_01 = %.2f MB | ml39_02 = %.2f MB\n", rds1_mb, rds2_mb))
stopifnot(rds1_mb < 5 && rds2_mb < 5)

# ------------------------------------------------------------------------------
# 6. Log Experiment to Registry
# ------------------------------------------------------------------------------
cat("-> [6/6] Logging EXP-039 to experiments/registry.json...\n")
exp_status <- if (deploy_ok) "VALIDATED" else "REJECTED"

mlbr::lake_log_experiment(
  id     = "EXP-039-ML-V2-REAL-PRICE-KALSHI-2026",
  title  = "Dynamic ML v2 (Causal Team RD & Rolling 2024-2025 Refit) vs. Real 2026 Kalshi KXMLBGAME Prices",
  tier   = 5L,
  status = exp_status,
  summary = sprintf(
    "Evaluated Dynamic ML v2 (Frozen 2024 G1 & Refit 2024-2025 G2) on real 2026 Kalshi KXMLBGAME Test Window (n=%d contracts, %d dates). AC1 (G2 raw LL vs v1): %s (%+.2f bps [%+.2f, %+.2f], LL %.5f -> %.5f vs Kalshi q %.5f). AC2 (incremental info over q): %s (%+.2f bps [%+.2f, %+.2f]). AC3 (Maker @ Mid 0.5c ROI > 0%%): %s (%+.2f%% [%+.2f%%, %+.2f%%], n=%d trades). Live deployment gate: %s.",
    r_g2$n_test, r_g2$n_dates, ac1_pass, r_g2$delta_raw_vs_g0_bps,
    r_g2$delta_raw_lo_bps, r_g2$delta_raw_hi_bps, info_tbl$ll_raw_mod[1], r_g2$ll_raw_mod, r_g2$ll_raw_q,
    ac2_pass, r_g2$delta_BA_bps, r_g2$delta_BA_lo_bps, r_g2$delta_BA_hi_bps,
    ac3_pass, r_ac3$roi_pct, r_ac3$roi_lo_pct, r_ac3$roi_hi_pct, r_ac3$n_trades,
    if (deploy_ok) "APPROVED" else "REJECTED"
  ),
  hypotheses = c(
    "AC1: Dynamic ML v2 (causal Team RD, refit 2024-2025) beats v1 p_m6_ml on 2026 Kalshi KXMLBGAME Test Window.",
    "AC2: ML v2 adds statistically significant incremental information over real Kalshi midpoint q (Model B vs A).",
    "AC3: Maker @ Mid (0.5c markout, 1 side/game, edge > 4c) achieves 95% CI ROI > 0% on real 2026 Kalshi quotes."
  ),
  formulas = list(
    ml_v2_2026 = "logit(P(HomeWin)) = b0 + b1*lp_m3 + b2*lp_m4 + b3*sp_ivb_slot_diff + b4*bp_fatigue_adv_home + b5*rd_diff_inf"
  ),
  features = c("lp_m3", "lp_m4", "sp_ivb_slot_diff", "bp_fatigue_adv_home", "rd_diff_inf", "q_mid"),
  metrics = list(
    n_test              = r_g2$n_test,
    n_dates             = r_g2$n_dates,
    ll_kalshi_q         = round(r_g2$ll_raw_q, 5),
    ll_v1_g0            = round(info_tbl$ll_raw_mod[1], 5),
    ll_v2_g1            = round(info_tbl$ll_raw_mod[2], 5),
    ll_v2_g2            = round(r_g2$ll_raw_mod, 5),
    delta_raw_vs_v1_bps = round(r_g2$delta_raw_vs_g0_bps, 2),
    delta_BA_bps        = round(r_g2$delta_BA_bps, 2),
    delta_BA_lo_bps     = round(r_g2$delta_BA_lo_bps, 2),
    delta_BA_hi_bps     = round(r_g2$delta_BA_hi_bps, 2),
    maker_roi_pct       = round(r_ac3$roi_pct, 2),
    maker_lo_pct        = round(r_ac3$roi_lo_pct, 2),
    maker_hi_pct        = round(r_ac3$roi_hi_pct, 2),
    ac1_pass            = ac1_pass,
    ac2_pass            = ac2_pass,
    ac3_pass            = ac3_pass,
    deploy_live         = deploy_ok
  ),
  artifacts = list(
    spec     = "specs/39_ml_v2_real_price_kalshi_2026.md",
    script   = "models/39_ml_v2_real_price_kalshi_2026.R",
    info     = "data/processed/ml_v2_kalshi_2026_info_audit.parquet",
    exec     = "data/processed/ml_v2_kalshi_2026_execution_surface.parquet",
    study    = "site/analyses/39_ml_v2_real_price_kalshi_2026.qmd",
    workbook = "workbooks/lab39_ml_v2_real_price_kalshi_2026_workbook.R"
  )
)

cat(sprintf("\nFULL PASS (%s, %.1fs): Saved aggregate Gold Parquets, 4-asset figures, and logged EXP-039.\n",
            exp_status, proc.time()[["elapsed"]] - t0))
