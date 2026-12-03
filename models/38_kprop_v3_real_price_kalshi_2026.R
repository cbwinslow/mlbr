#!/usr/bin/env Rscript
# ==============================================================================
# EXP-038: Frozen v3 K-Prop Stack (Heteroscedastic Dispersion + Causal Online
#          K-Drift + Maker-First Execution) vs. Real 2026 Kalshi KXMLBKS Prices
# Spec: specs/38_kprop_v3_real_price_kalshi_2026.md (ADR-036)
#
# Strict anti-peeking & ADR-021 local_research compliance:
#   - Zero parameters refit on 2026 outcomes.
#   - Calibration (Model A / Model B) fit strictly on Dev (Mar 25 - Jun 30),
#     evaluated out-of-sample on Test (Jul 1+).
#   - Never publishes raw or row-level Kalshi prices (aggregate outputs only).
#
# CLI:
#   Rscript models/38_kprop_v3_real_price_kalshi_2026.R --smoke
#   Rscript models/38_kprop_v3_real_price_kalshi_2026.R --full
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

N0_PRIOR <- 500.0
N_BOOT   <- if (is_smoke) 300L else 1500L

clip_p <- function(p, eps = 1e-6) pmin(pmax(as.numeric(p), eps), 1.0 - eps)
calc_ll <- function(y, p) { pc <- clip_p(p); -mean(y * log(pc) + (1 - y) * log(1 - pc)) }
calc_brier <- function(y, p) mean((y - p)^2)
norm_name <- function(x) {
  x <- iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  gsub("[^a-z0-9]", "", tolower(x))
}

boot_date_ci <- function(dates, val_vec, n_boot = 1500L, seed = 202638L) {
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

boot_roi_ci <- function(dates, pnl_vec, cost_vec, n_boot = 1500L, seed = 202638L) {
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
# 1. Load Frozen 2024 Prior Means (Zero 2026 Peeking) & 2026 Pre-Game K-Props
# ------------------------------------------------------------------------------
cat("-> [1/6] Loading frozen 2024 prior constants & 2026 starter K-Prop inputs...\n")
kp24 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "dynamic_statespace_negbin_kprops_2024_2025.parquet")))[season == 2024L]
mu_bar_2024 <- mean(kp24$sp_actual_so, na.rm = TRUE)
bar_l_2024  <- mean(log(pmax(kp24$prior_exp_so, 0.5)), na.rm = TRUE)
cat(sprintf("   Frozen 2024 priors: mu_bar_2024 = %.4f | bar_l_2024 = %.4f\n", mu_bar_2024, bar_l_2024))

kp_preds <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_kprop_preds_2026.parquet")))
kp_preds[, game_date := as.Date(game_date)]

# Fetch realized 2026 starter SO per (game_pk, sp_mlbam) strictly for prior-day (d < t) drift
so_2026 <- as.data.table(q("
  SELECT CAST(game_pk AS INTEGER) AS game_pk,
         CAST(pitcher AS INTEGER) AS sp_mlbam,
         SUM(CASE WHEN events IN ('strikeout', 'strikeout_double_play') THEN 1 ELSE 0 END) AS actual_so
  FROM v_statcast_features
  WHERE game_year = 2026 AND game_type IN ('R', 'F', 'D', 'L', 'W')
  GROUP BY 1, 2
"))
kp_preds <- merge(kp_preds, so_2026, by = c("game_pk", "sp_mlbam"), all.x = TRUE)
kp_preds[is.na(actual_so), actual_so := 0L]

# Strictly causal daily EB K/start log-rate drift (d < t, N0 = 500)
daily_k <- kp_preds[, .(n_s = .N, sum_y = sum(actual_so), sum_mu = sum(mu_so)), by = game_date]
setorder(daily_k, game_date)
daily_k[, `:=`(
  cum_y_prev  = shift(cumsum(sum_y), 1L, fill = 0.0),
  cum_mu_prev = shift(cumsum(sum_mu), 1L, fill = 0.0),
  n_prev      = shift(cumsum(n_s), 1L, fill = 0L)
)]
daily_k[, delta_t := log((cum_y_prev + N0_PRIOR * mu_bar_2024) / (cum_mu_prev + N0_PRIOR * mu_bar_2024))]
stopifnot(abs(daily_k$delta_t[1]) < 1e-12)

kp_preds <- merge(kp_preds, daily_k[, .(game_date, delta_t)], by = "game_date", all.x = TRUE)
kp_preds[, `:=`(
  is_opener     = as.integer(dyn_bf < 18.0),
  mu_so_drift   = mu_so * exp(delta_t),
  theta_hetero  = pmin(pmax(exp(4.709 + 2.775 * (log(pmax(mu_so, 0.5)) - bar_l_2024) -
                                1.565 * as.integer(dyn_bf < 18.0)), 5.0), 500.0)
)]
cat(sprintf("   2026 causal K-drift range: [%.4f, %.4f] (final delta_t = %+.4f, exp = %.4f)\n",
            min(daily_k$delta_t), max(daily_k$delta_t),
            tail(daily_k$delta_t, 1), exp(tail(daily_k$delta_t, 1))))

# ------------------------------------------------------------------------------
# 2. Load 2026 Real-Price Kalshi KXMLBKS Gate (Exact SPEC-25 Rules)
# ------------------------------------------------------------------------------
cat("-> [2/6] Loading 2026 Kalshi KXMLBKS gate & matching contracts...\n")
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
  SELECT series, ticker, event_ticker, yes_sub_title,
         CAST(floor_strike AS DOUBLE) AS floor_strike,
         result,
         CAST(NULLIF(settlement_value_dollars, '') AS DOUBLE) AS settle_val
  FROM read_parquet('%s/series=KXMLBKS/*.parquet', hive_partitioning = true, union_by_name = true)
  WHERE event_ticker LIKE '%%-26%%'
", hist_dir)))
mk_meta[is.na(settle_val) & result == "yes", settle_val := 1.0]
mk_meta[is.na(settle_val) & result == "no",  settle_val := 0.0]

ks <- merge(gate[series == "KXMLBKS" & status == "included"],
            mk_meta[, .(ticker, yes_sub_title, floor_strike, result, settle_val)],
            by = "ticker", all.x = TRUE)
ks[, `:=`(
  day        = as.Date(day),
  q_mid      = 0.5 * (bid + ask),
  spread     = ask - bid,
  y_bin      = fifelse(result == "yes", 1L, fifelse(result == "no", 0L, NA_integer_)),
  strike_int = as.integer(floor(floor_strike)),
  name_key   = norm_name(trimws(sub(":.*$", "", yes_sub_title)))
)]

# Deterministic pitcher name -> MLBAM lookup (same as SPEC-25)
fg_names <- as.data.table(q("
  SELECT CAST(xMLBAMID AS INTEGER) AS sp_mlbam, PlayerName AS full_name, MAX(CAST(Season AS INTEGER)) AS max_yr
  FROM v_fangraphs_pitch WHERE xMLBAMID IS NOT NULL AND CAST(Season AS INTEGER) >= 2018
  GROUP BY 1, 2
"))[, key := norm_name(full_name)][order(key, -max_yr)][!duplicated(key), .(name_key = key, sp_mlbam, prio = 1L)]
cw_names <- as.data.table(q("
  SELECT CAST(key_mlbam AS INTEGER) AS sp_mlbam, TRIM(name_first || ' ' || name_last) AS full_name,
         COALESCE(mlb_played_last, 0) AS max_yr
  FROM v_chadwick_register WHERE key_mlbam IS NOT NULL AND (mlb_played_last >= 2018 OR mlb_played_last IS NULL)
"))[, key := norm_name(full_name)][order(key, -max_yr)][!duplicated(key), .(name_key = key, sp_mlbam, prio = 2L)]
sc_names <- as.data.table(q("
  SELECT DISTINCT CAST(pitcher AS INTEGER) AS sp_mlbam, player_name
  FROM v_statcast WHERE game_year = 2026 AND pitcher IS NOT NULL AND player_name IS NOT NULL
"))
sc_names[, full_name := ifelse(grepl(",", player_name),
                               paste(trimws(sub("^[^,]+,", "", player_name)), trimws(sub(",.*$", "", player_name))),
                               player_name)]
sc_names <- sc_names[, key := norm_name(full_name)][!duplicated(key), .(name_key = key, sp_mlbam, prio = 3L)]
p_lut <- rbindlist(list(fg_names, cw_names, sc_names))[order(name_key, prio)][!duplicated(name_key), .(name_key, sp_mlbam)]

ks <- merge(ks, p_lut, by = "name_key", all.x = TRUE)
ks <- merge(ks, kp_preds[, .(game_pk, sp_mlbam, mu_so, mu_so_drift, theta_2024, theta_hetero)],
            by = c("game_pk", "sp_mlbam"), all.x = TRUE)

# Restrict to matched actual starters (scratched contracts dropped symmetrically across K0/K1/K2)
ks_m <- ks[!is.na(mu_so) & is.finite(q_mid) & is.finite(strike_int)]
if (is_smoke) {
  keep_days <- sort(unique(ks_m$day))[seq_len(min(40L, uniqueN(ks_m$day)))]
  ks_m <- ks_m[day %in% keep_days | window == "test"][seq_len(min(.N, 4000L))]
}
ks_m[, `:=`(
  p_k0 = pnbinom(strike_int, size = theta_2024,   mu = mu_so,       lower.tail = FALSE),
  p_k1 = pnbinom(strike_int, size = theta_hetero, mu = mu_so,       lower.tail = FALSE),
  p_k2 = pnbinom(strike_int, size = theta_hetero, mu = mu_so_drift, lower.tail = FALSE)
)]
cat(sprintf("   Matched KXMLBKS contracts: Dev = %d | Test = %d (total = %d)\n",
            nrow(ks_m[window == "development"]), nrow(ks_m[window == "test"]), nrow(ks_m)))

# ------------------------------------------------------------------------------
# 3. Raw Model Upgrade (AC1) & Incremental Information Audit (AC2)
# ------------------------------------------------------------------------------
cat("-> [3/6] Evaluating Raw Model Upgrade (AC1) & Incremental Info over Kalshi q (AC2)...\n")
dev_bin  <- ks_m[window == "development" & !is.na(y_bin)]
test_bin <- ks_m[window == "test"        & !is.na(y_bin)]

eval_spec <- function(tr, ev, label, p_col) {
  tr <- copy(tr); ev <- copy(ev)
  tr[, `:=`(lq = qlogis(clip_p(q_mid, 1e-4)), lp = qlogis(clip_p(get(p_col), 1e-4)))]
  ev[, `:=`(lq = qlogis(clip_p(q_mid, 1e-4)), lp = qlogis(clip_p(get(p_col), 1e-4)))]

  fit_a <- glm(y_bin ~ lq, data = tr, family = binomial())
  fit_b <- glm(y_bin ~ lq + lp, data = tr, family = binomial())
  pa <- as.numeric(predict(fit_a, newdata = ev, type = "response"))
  pb <- as.numeric(predict(fit_b, newdata = ev, type = "response"))

  ll_v <- function(y, p) { pc <- clip_p(p); -(y * log(pc) + (1 - y) * log(1 - pc)) }
  d_ba <- ll_v(ev$y_bin, pb) - ll_v(ev$y_bin, pa)
  ci_ba <- boot_date_ci(ev$day, d_ba, n_boot = N_BOOT)

  d_vs_k0 <- ll_v(ev$y_bin, ev[[p_col]]) - ll_v(ev$y_bin, ev$p_k0)
  ci_k0 <- boot_date_ci(ev$day, d_vs_k0, n_boot = N_BOOT)

  tibble(
    model = label,
    n_test = nrow(ev),
    n_dates = uniqueN(ev$day),
    ll_raw_q = calc_ll(ev$y_bin, ev$q_mid),
    ll_raw_mod = calc_ll(ev$y_bin, ev[[p_col]]),
    delta_raw_vs_k0_bps = 1e4 * ci_k0["est"],
    delta_raw_lo_bps    = 1e4 * ci_k0["lo"],
    delta_raw_hi_bps    = 1e4 * ci_k0["hi"],
    bias_pp = 100.0 * (mean(ev[[p_col]]) - mean(ev$y_bin)),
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
  eval_spec(dev_bin, test_bin, "K0_v1_EXP025 (Global Theta)",    "p_k0"),
  eval_spec(dev_bin, test_bin, "K1_v3_HeteroDisp (EXP-029)",     "p_k1"),
  eval_spec(dev_bin, test_bin, "K2_v3_Hetero_OnlineDrift (v3)",  "p_k2")
)
print(info_tbl[, c("model", "n_test", "ll_raw_q", "ll_raw_mod",
                   "delta_raw_vs_k0_bps", "bias_pp", "delta_BA_bps",
                   "delta_BA_lo_bps", "delta_BA_hi_bps")], width = 140)

# ------------------------------------------------------------------------------
# 4. Execution Surface Audit (Taker @ Ask vs Maker @ Mid, P2_Best_Single_Rung)
# ------------------------------------------------------------------------------
cat("-> [4/6] Auditing Real-Price Execution Surface (Taker vs Maker @ Mid, Markout 0c-2c)...\n")
test_all <- ks_m[window == "test" & is.finite(settle_val) & is.finite(bid) & is.finite(ask)]

sim_exec <- function(dt, p_col, mode_lbl, is_maker, markout = 0.0,
                     edge_min = 0.04, single_rung = TRUE) {
  d <- copy(dt)
  d[, p_use := get(p_col)]
  if (is_maker) {
    d[, `:=`(
      entry_yes = pmin(q_mid + markout, 0.99),
      entry_no  = pmin((1.0 - q_mid) + markout, 0.99)
    )]
    d[, `:=`(
      fee_yes = mlbr::kalshi_maker_fee(q_mid, contracts = 1L, round_up = TRUE),
      fee_no  = mlbr::kalshi_maker_fee(1.0 - q_mid, contracts = 1L, round_up = TRUE)
    )]
    d[, `:=`(
      edge_yes = p_use - (q_mid + fee_yes),
      edge_no  = (1.0 - p_use) - ((1.0 - q_mid) + fee_no)
    )]
  } else {
    d[, `:=`(entry_yes = ask, entry_no = 1.0 - bid)]
    d[, `:=`(
      fee_yes = mlbr::kalshi_taker_fee(ask, multiplier = 0.5, contracts = 1L, round_up = TRUE),
      fee_no  = mlbr::kalshi_taker_fee(1.0 - bid, multiplier = 0.5, contracts = 1L, round_up = TRUE)
    )]
    d[, `:=`(
      edge_yes = p_use - (entry_yes + fee_yes),
      edge_no  = (1.0 - p_use) - (entry_no + fee_no)
    )]
  }
  d[, best_side := fifelse(edge_yes >= edge_no, "YES", "NO")]
  d[, best_edge := pmax(edge_yes, edge_no)]
  d <- d[best_edge > edge_min]
  if (nrow(d) == 0L) {
    return(tibble(policy = mode_lbl, model = p_col, markout_c = 100 * markout,
                  edge_min_c = 100 * edge_min, n_trades = 0L, n_dates = 0L,
                  total_pnl = 0.0, roi_pct = NA_real_, roi_lo_pct = NA_real_, roi_hi_pct = NA_real_))
  }
  if (single_rung) {
    setorder(d, game_pk, sp_mlbam, -best_edge)
    d <- d[!duplicated(d, by = c("game_pk", "sp_mlbam"))]
  }
  d[, `:=`(
    cost = fifelse(best_side == "YES", entry_yes + fee_yes, entry_no + fee_no),
    pay  = fifelse(best_side == "YES", settle_val, 1.0 - settle_val)
  )]
  d[, pnl := pay - cost]
  ci <- boot_roi_ci(d$day, d$pnl, d$cost, n_boot = N_BOOT)
  tibble(
    policy = mode_lbl, model = p_col, markout_c = 100 * markout,
    edge_min_c = 100 * edge_min, n_trades = nrow(d), n_dates = uniqueN(d$day),
    total_pnl = sum(d$pnl), roi_pct = 100 * ci["roi"],
    roi_lo_pct = 100 * ci["lo"], roi_hi_pct = 100 * ci["hi"]
  )
}

exec_tbl <- bind_rows(
  sim_exec(test_all, "p_k0", "Taker @ Ask (P2 Single-Rung)", FALSE, 0.000, 0.04, TRUE),
  sim_exec(test_all, "p_k2", "Taker @ Ask (P2 Single-Rung)", FALSE, 0.000, 0.04, TRUE),
  sim_exec(test_all, "p_k2", "Taker @ Ask (P2 Single-Rung)", FALSE, 0.000, 0.06, TRUE),
  sim_exec(test_all, "p_k2", "Maker @ Mid (P2 Single-Rung)", TRUE,  0.000, 0.04, TRUE),
  sim_exec(test_all, "p_k2", "Maker @ Mid (P2 Single-Rung)", TRUE,  0.005, 0.04, TRUE),
  sim_exec(test_all, "p_k2", "Maker @ Mid (P2 Single-Rung)", TRUE,  0.010, 0.04, TRUE),
  sim_exec(test_all, "p_k2", "Maker @ Mid (P2 Single-Rung)", TRUE,  0.020, 0.04, TRUE),
  sim_exec(test_all, "p_k2", "Maker @ Mid (All Rungs)",      TRUE,  0.005, 0.04, FALSE),
  sim_exec(test_all, "p_k0", "Maker @ Mid (P2 Single-Rung)", TRUE,  0.005, 0.04, TRUE)
)
print(exec_tbl, width = 140)

# Formal Pre-Registered Acceptance Criteria (AC1, AC2, AC3)
r_k2 <- info_tbl[info_tbl$model == "K2_v3_Hetero_OnlineDrift (v3)", ]
r_ac3 <- exec_tbl[exec_tbl$policy == "Maker @ Mid (P2 Single-Rung)" &
                    exec_tbl$model == "p_k2" & abs(exec_tbl$markout_c - 0.5) < 1e-6, ]

ac1_pass <- is.finite(r_k2$delta_raw_hi_bps) && (r_k2$delta_raw_hi_bps < 0)
ac2_pass <- is.finite(r_k2$delta_BA_hi_bps)  && (r_k2$delta_BA_hi_bps < 0)
ac3_pass <- is.finite(r_ac3$roi_lo_pct)      && (r_ac3$roi_lo_pct > 0)
deploy_ok <- ac1_pass && ac2_pass && ac3_pass

cat("\n=== Pre-Registered Gates (EXP-038) ===\n")
cat(sprintf("AC1 (v3 Raw LL beats v1 on 2026 Test): %s (%+.2f bps [%+.2f, %+.2f])\n",
            ac1_pass, r_k2$delta_raw_vs_k0_bps, r_k2$delta_raw_lo_bps, r_k2$delta_raw_hi_bps))
cat(sprintf("AC2 (v3 Incremental Info over Kalshi q): %s (%+.2f bps [%+.2f, %+.2f])\n",
            ac2_pass, r_k2$delta_BA_bps, r_k2$delta_BA_lo_bps, r_k2$delta_BA_hi_bps))
cat(sprintf("AC3 (Maker @ Mid 0.5c P2 ROI > 0%%): %s (%+.2f%% [%+.2f%%, %+.2f%%], n=%d)\n",
            ac3_pass, r_ac3$roi_pct, r_ac3$roi_lo_pct, r_ac3$roi_hi_pct, r_ac3$n_trades))
cat(sprintf("FINAL LIVE DEPLOYMENT GATE (AC1 && AC2 && AC3): %s\n", deploy_ok))

if (is_smoke) {
  cat(sprintf("\nSMOKE PASS (%.1fs): EXP-038 pipeline verified cleanly.\n", proc.time()[["elapsed"]] - t0))
  quit(save = "no", status = 0L)
}

# ------------------------------------------------------------------------------
# 5. Save Aggregate-Only Gold Parquets & 4-Asset Dark Cyber Figures
# ------------------------------------------------------------------------------
cat("-> [5/6] Saving aggregate Gold Parquets & 4-asset Dark Cyber figures...\n")
arrow::write_parquet(info_tbl, file.path(proc_dir, "kprop_v3_kalshi_2026_info_audit.parquet"))
arrow::write_parquet(exec_tbl, file.path(proc_dir, "kprop_v3_kalshi_2026_execution_surface.parquet"))

# Figure 1: Raw LL Progression (v1 -> v3 Hetero -> v3 Drift vs Real Kalshi q)
df_f1 <- bind_rows(
  tibble(model = "Real Kalshi Midpoint q", logloss = r_k2$ll_raw_q, grp = "Market Benchmark"),
  info_tbl |> transmute(model = model, logloss = ll_raw_mod, grp = "mlbr Model")
) |> mutate(model_f = factor(model, levels = rev(model)))

p1 <- ggplot(df_f1, aes(x = model_f, y = logloss, fill = grp)) +
  geom_col(width = 0.58, alpha = 0.92) +
  geom_text(aes(label = sprintf("%.5f", logloss)), hjust = -0.1, color = "#e2e8f0", size = 3.4) +
  coord_flip(ylim = c(0.45, max(df_f1$logloss) + 0.015)) +
  scale_fill_manual(values = c("Market Benchmark" = "#10b981", "mlbr Model" = "#38bdf8")) +
  labs(
    title = "EXP-038: Frozen v3 K-Prop Stack vs. Real 2026 Kalshi KXMLBKS Midpoint",
    subtitle = sprintf("Locked 2026 Test Window (Jul 1+, n = %d contracts, %d dates) | Aggregate metrics only (ADR-021)",
                       r_k2$n_test, r_k2$n_dates),
    x = NULL, y = "Out-of-Sample Binary Log-Loss (lower = better)", fill = NULL
  ) +
  mlbr::theme_cyber() + theme(legend.position = "bottom")

mlbr::save_plot_assets(p1, "kp38_01_v1_vs_v3_vs_kalshi_2026",
                       data = df_f1, width = 10.6, height = 5.0, dir = models_dir)
file.copy(file.path(models_dir, "kp38_01_v1_vs_v3_vs_kalshi_2026.png"),
          file.path(assets_dir, "kp38_01_v1_vs_v3_vs_kalshi_2026.png"), overwrite = TRUE)

pl1 <- plotly::plot_ly(
  df_f1, y = ~model_f, x = ~logloss, color = ~grp,
  colors = c("Market Benchmark" = "#10b981", "mlbr Model" = "#38bdf8"),
  type = "bar", orientation = "h",
  text = ~sprintf("%s<br>2026 Test LL: %.5f", model, logloss), hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-038: 2026 KXMLBKS Test Log-Loss (v1 -> v3 vs. Kalshi q)",
                 font = list(color = "#e2e8f0", size = 15)),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    xaxis = list(title = "Test Log-Loss", range = c(0.46, max(df_f1$logloss) + 0.01),
                 color = "#cbd5e1", gridcolor = "#1e293b"),
    yaxis = list(title = "", color = "#cbd5e1", gridcolor = "#1e293b"),
    legend = list(orientation = "h", y = -0.2, font = list(color = "#cbd5e1"))
  )
htmlwidgets::saveWidget(pl1, file.path(models_dir, "kp38_01_v1_vs_v3_vs_kalshi_2026.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "kp38_01_v1_vs_v3_vs_kalshi_2026.html"),
          file.path(assets_dir, "kp38_01_v1_vs_v3_vs_kalshi_2026.html"), overwrite = TRUE)
unlink(file.path(models_dir, "kp38_01_v1_vs_v3_vs_kalshi_2026_files"), recursive = TRUE)

# Figure 2: Real-Price Execution Surface (ROI & 95% Date-Bootstrap CI across Policies & Markouts)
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
                      max(df_f2$roi_hi_pct, na.rm = TRUE) + 12)) +
  scale_color_manual(values = c("CI > 0%" = "#10b981", "CI spans/below 0%" = "#38bdf8")) +
  labs(
    title = "EXP-038: Real 2026 Kalshi KXMLBKS Execution Surface (Taker vs. Maker @ Mid)",
    subtitle = "Locked 2026 Test Window (Jul 1+) | 95% game-date block-bootstrap CIs across markout levels",
    x = NULL, y = "Net Realized ROI (%)", color = NULL
  ) +
  mlbr::theme_cyber() + theme(legend.position = "bottom")

mlbr::save_plot_assets(p2, "kp38_02_maker_taker_markout_surface_2026",
                       data = df_f2, width = 11.4, height = 5.8, dir = models_dir)
file.copy(file.path(models_dir, "kp38_02_maker_taker_markout_surface_2026.png"),
          file.path(assets_dir, "kp38_02_maker_taker_markout_surface_2026.png"), overwrite = TRUE)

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
    title = list(text = "EXP-038: Real 2026 KXMLBKS Execution Surface (95% Date-Bootstrap CIs)",
                 font = list(color = "#e2e8f0", size = 15)),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
    xaxis = list(title = "Net Realized ROI (%)", color = "#cbd5e1",
                 gridcolor = "#1e293b", zerolinecolor = "#f43f5e"),
    yaxis = list(title = "", color = "#cbd5e1", gridcolor = "#1e293b"),
    legend = list(orientation = "h", y = -0.2, font = list(color = "#cbd5e1"))
  )
htmlwidgets::saveWidget(pl2, file.path(models_dir, "kp38_02_maker_taker_markout_surface_2026.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "kp38_02_maker_taker_markout_surface_2026.html"),
          file.path(assets_dir, "kp38_02_maker_taker_markout_surface_2026.html"), overwrite = TRUE)
unlink(file.path(models_dir, "kp38_02_maker_taker_markout_surface_2026_files"), recursive = TRUE)

rds1_mb <- file.info(file.path(models_dir, "kp38_01_v1_vs_v3_vs_kalshi_2026.rds"))$size / 1e6
rds2_mb <- file.info(file.path(models_dir, "kp38_02_maker_taker_markout_surface_2026.rds"))$size / 1e6
cat(sprintf("Saved RDS sizes: kp38_01 = %.2f MB | kp38_02 = %.2f MB\n", rds1_mb, rds2_mb))
stopifnot(rds1_mb < 5 && rds2_mb < 5)

# ------------------------------------------------------------------------------
# 6. Log Experiment to Registry
# ------------------------------------------------------------------------------
cat("-> [6/6] Logging EXP-038 to experiments/registry.json...\n")
exp_status <- if (deploy_ok) "VALIDATED" else "REJECTED"

mlbr::lake_log_experiment(
  id     = "EXP-038-KPROP-V3-REAL-PRICE-KALSHI-2026",
  title  = "Frozen v3 K-Prop Stack (Hetero-Disp + Causal Online Drift + Maker-First) vs. Real 2026 Kalshi KXMLBKS Prices",
  tier   = 5L,
  status = exp_status,
  summary = sprintf(
    "Evaluated frozen 2024 v3 K-Prop stack against real 2026 Kalshi KXMLBKS Test Window (n=%d contracts, %d dates). AC1 (raw LL vs v1): %s (%+.1f bps [%+.1f, %+.1f], LL %.5f -> %.5f vs Kalshi q %.5f). AC2 (incremental info over q): %s (%+.2f bps [%+.2f, %+.2f]). AC3 (Maker @ Mid 0.5c P2 ROI > 0%%): %s (%+.2f%% [%+.2f%%, %+.2f%%], n=%d trades). Live deployment gate: %s.",
    r_k2$n_test, r_k2$n_dates, ac1_pass, r_k2$delta_raw_vs_k0_bps,
    r_k2$delta_raw_lo_bps, r_k2$delta_raw_hi_bps, info_tbl$ll_raw_mod[1], r_k2$ll_raw_mod, r_k2$ll_raw_q,
    ac2_pass, r_k2$delta_BA_bps, r_k2$delta_BA_lo_bps, r_k2$delta_BA_hi_bps,
    ac3_pass, r_ac3$roi_pct, r_ac3$roi_lo_pct, r_ac3$roi_hi_pct, r_ac3$n_trades,
    if (deploy_ok) "APPROVED" else "REJECTED"
  ),
  hypotheses = c(
    "AC1: Frozen v3 K-Prop (hetero-disp + causal online K-drift, N0=500) beats v1 raw LL on 2026 Kalshi KXMLBKS Test Window.",
    "AC2: v3 adds statistically significant incremental information over real Kalshi midpoint q (Model B vs A).",
    "AC3: Maker @ Mid (0.5c markout, P2_Best_Single_Rung, edge > 4c) achieves 95% CI ROI > 0% on real 2026 Kalshi quotes."
  ),
  formulas = list(
    v3_kprop_2026 = "mu_tilde = mu_2024 * exp(delta_t), log(theta_i) = 4.709 + 2.775*(log(mu_i)-bar_l) - 1.565*I(Opener)"
  ),
  features = c("mu_so", "delta_t", "theta_hetero", "q_mid", "bid", "ask"),
  metrics = list(
    n_test             = r_k2$n_test,
    n_dates            = r_k2$n_dates,
    ll_kalshi_q        = round(r_k2$ll_raw_q, 5),
    ll_v1_k0           = round(info_tbl$ll_raw_mod[1], 5),
    ll_v3_k2           = round(r_k2$ll_raw_mod, 5),
    delta_raw_vs_v1_bps = round(r_k2$delta_raw_vs_k0_bps, 2),
    delta_BA_bps       = round(r_k2$delta_BA_bps, 2),
    delta_BA_lo_bps    = round(r_k2$delta_BA_lo_bps, 2),
    delta_BA_hi_bps    = round(r_k2$delta_BA_hi_bps, 2),
    maker_p2_roi_pct   = round(r_ac3$roi_pct, 2),
    maker_p2_lo_pct    = round(r_ac3$roi_lo_pct, 2),
    maker_p2_hi_pct    = round(r_ac3$roi_hi_pct, 2),
    ac1_pass           = ac1_pass,
    ac2_pass           = ac2_pass,
    ac3_pass           = ac3_pass,
    deploy_live        = deploy_ok
  ),
  artifacts = list(
    spec     = "specs/38_kprop_v3_real_price_kalshi_2026.md",
    script   = "models/38_kprop_v3_real_price_kalshi_2026.R",
    info     = "data/processed/kprop_v3_kalshi_2026_info_audit.parquet",
    exec     = "data/processed/kprop_v3_kalshi_2026_execution_surface.parquet",
    study    = "site/analyses/38_kprop_v3_real_price_kalshi_2026.qmd",
    workbook = "workbooks/lab38_kprop_v3_real_price_kalshi_2026_workbook.R"
  )
)

cat(sprintf("\nFULL PASS (%s, %.1fs): Saved aggregate Gold Parquets, 4-asset figures, and logged EXP-038.\n",
            exp_status, proc.time()[["elapsed"]] - t0))
