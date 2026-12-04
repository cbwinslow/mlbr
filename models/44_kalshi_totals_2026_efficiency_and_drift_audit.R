#!/usr/bin/env Rscript
# ==============================================================================
# EXP-044: Real 2026 Kalshi KXMLBTOTAL Market-Efficiency, Online EB Drift
#          (EXP-037) & 1-Minute Tape Execution Audit
# Spec: specs/44_kalshi_totals_2026_efficiency_and_drift_audit.md (ADR-042)
# Uses mlbr working tools: assert_pit_causal(), kalshi_candle_snapshot(),
#                          kalshi_passive_limits(), kalshi_clv_summary()
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(DBI); library(duckdb); library(arrow)
  library(data.table); library(dplyr); library(MASS)
  library(ggplot2); library(plotly); library(htmlwidgets)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
if (!is_smoke && !"--full" %in% args) is_smoke <- TRUE
t0 <- proc.time()[["elapsed"]]

N0_PRIOR <- 500.0
N_BOOT   <- if (is_smoke) 300L else 1500L

clip_p <- function(p, eps = 1e-6) pmin(pmax(as.numeric(p), eps), 1.0 - eps)
ll_vec <- function(y, p) { pc <- clip_p(p); -(y * log(pc) + (1 - y) * log(1 - pc)) }

boot_date_mean <- function(dates, val_vec, n_boot = 1500L, seed = 202644L) {
  if (length(val_vec) == 0L) return(c(est = NA_real_, lo = NA_real_, hi = NA_real_))
  dc <- as.character(dates)
  s_by <- as.numeric(rowsum(val_vec, dc, reorder = FALSE))
  n_by <- as.numeric(rowsum(rep(1.0, length(val_vec)), dc, reorder = FALSE))
  nd <- length(s_by)
  if (nd < 5L) return(c(est = sum(s_by) / sum(n_by), lo = NA_real_, hi = NA_real_))
  set.seed(seed)
  idx <- matrix(sample.int(nd, nd * n_boot, replace = TRUE), nrow = nd, ncol = n_boot)
  boots <- colSums(matrix(s_by[idx], nrow = nd)) / colSums(matrix(n_by[idx], nrow = nd))
  qs <- stats::quantile(boots, c(0.025, 0.975), names = FALSE, na.rm = TRUE)
  c(est = sum(s_by) / sum(n_by), lo = qs[1L], hi = qs[2L])
}

cat(sprintf("=== EXP-044: 2026 Kalshi KXMLBTOTAL Efficiency, Online EB Drift & Tape Audit (%s) ===\n",
            if (is_smoke) "SMOKE" else "FULL"))
lake       <- mlbr::default_lake()
proc_dir   <- file.path(lake, "data/processed")
models_dir <- file.path(lake, "models")
assets_dir <- file.path(lake, "site/assets")
con        <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
q <- function(sql) DBI::dbGetQuery(con, sql)

# 1. Fit Strictly Causal (t0-12h) NegBin Totals Model on 2021-2025 & Score 2026
cat("-> [1/5] Fitting frozen 2021-2025 NegBin Totals model & scoring 2026 (T0 Static vs T1 Online EB Drift)...\n")
feats_tot <- c("pf_runs", "sp_fip_sum")
mlbr::assert_pit_causal(feats_tot, horizon_hours = 12.0)

# Prior-season EB starter FIP (shrunk to 4.15 with n0 = 80 IP)
fg_fip <- as.data.table(q("
  SELECT CAST(xMLBAMID AS INTEGER) AS mlbam, CAST(Season AS INTEGER) AS season,
         SUM(CAST(IP AS DOUBLE)) AS ip,
         SUM(CAST(IP AS DOUBLE) * CAST(FIP AS DOUBLE)) / NULLIF(SUM(CAST(IP AS DOUBLE)), 0) AS fip
  FROM v_fangraphs_pitch
  WHERE xMLBAMID IS NOT NULL AND CAST(Season AS INTEGER) BETWEEN 2020 AND 2025 AND IP IS NOT NULL AND FIP IS NOT NULL
  GROUP BY 1, 2
"))
fg_fip[, `:=`(next_season = season + 1L,
              fip_eb = (ip * fip + 80.0 * 4.15) / (ip + 80.0))]

# 2021-2025 Retrosheet games + Chadwick retro -> mlbam crosswalk for SPs
tr_games <- as.data.table(q("
  WITH rg AS (
    SELECT GAME_ID AS game_id,
           CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER) AS season,
           PARK_ID AS park_id,
           HOME_START_PIT_ID AS h_retro,
           AWAY_START_PIT_ID AS a_retro,
           CAST(HOME_SCORE_CT AS INTEGER) + CAST(AWAY_SCORE_CT AS INTEGER) AS total_runs
    FROM v_retrosheet_games
    WHERE CAST(SUBSTR(GAME_ID, 4, 4) AS INTEGER) BETWEEN 2020 AND 2025
      AND HOME_SCORE_CT IS NOT NULL AND AWAY_SCORE_CT IS NOT NULL
  ),
  cw AS (
    SELECT key_retro, CAST(key_mlbam AS INTEGER) AS mlbam
    FROM v_chadwick_register WHERE key_retro IS NOT NULL AND key_mlbam IS NOT NULL
  )
  SELECT g.game_id, g.season, g.park_id, g.total_runs,
         ch.mlbam AS home_sp_mlbam, ca.mlbam AS away_sp_mlbam
  FROM rg g
  LEFT JOIN cw ch ON g.h_retro = ch.key_retro
  LEFT JOIN cw ca ON g.a_retro = ca.key_retro
"))

# Strictly causal prior-season park run factor (season - 1, EB prior n0 = 40 games)
pk_yr <- tr_games[, .(n_g = .N, mean_r = mean(total_runs)), by = .(season, park_id)]
lg_yr <- tr_games[, .(lg_r = mean(total_runs)), by = season]
pk_yr <- merge(pk_yr, lg_yr, by = "season")
pk_yr[, `:=`(next_season = season + 1L,
             pf_runs = (n_g * (mean_r / lg_r) + 40.0 * 1.0) / (n_g + 40.0))]

tr <- tr_games[season >= 2021L]
tr <- merge(tr, pk_yr[, .(season = next_season, park_id, pf_runs)], by = c("season", "park_id"), all.x = TRUE)
tr <- merge(tr, fg_fip[, .(season = next_season, home_sp_mlbam = mlbam, h_fip = fip_eb)], by = c("season", "home_sp_mlbam"), all.x = TRUE)
tr <- merge(tr, fg_fip[, .(season = next_season, away_sp_mlbam = mlbam, a_fip = fip_eb)], by = c("season", "away_sp_mlbam"), all.x = TRUE)
tr[is.na(pf_runs), pf_runs := 1.0]
tr[is.na(h_fip), h_fip := 4.15]
tr[is.na(a_fip), a_fip := 4.15]
tr[, sp_fip_sum := h_fip + a_fip]

fit_tot <- MASS::glm.nb(total_runs ~ log(pf_runs) + sp_fip_sum, data = tr)
theta_nb <- fit_tot$theta
mu_bar_tr <- mean(tr$total_runs)
cat(sprintf("   Trained NegBin Totals on 2021-2025 (n=%d, theta=%.2f, mean_runs=%.3f)\n",
            nrow(tr), theta_nb, mu_bar_tr))

# Score 2026 games (strictly causal: 2025 park factor + 2025 SP FIP + causal d<t Online EB Drift)
g26 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_game_preds_2026.parquet")))
g26[, `:=`(season = 2026L, game_date = as.Date(game_date))]
sch26 <- as.data.table(arrow::read_parquet(file.path(lake, "data/raw/mlbmeta/schedule-2026.parquet")))
sch26_res <- sch26[!is.na(teams_home_score) & !is.na(teams_away_score),
                   .(game_pk = as.integer(game_pk),
                     actual_runs = as.integer(teams_home_score) + as.integer(teams_away_score))]
sch26_res <- sch26_res[!duplicated(game_pk)]
g26 <- merge(g26, sch26_res, by = "game_pk", all.x = TRUE)
g26 <- merge(g26, pk_yr[next_season == 2026L, .(park_id, pf_runs)], by = "park_id", all.x = TRUE)
g26 <- merge(g26, fg_fip[next_season == 2026L, .(home_sp_mlbam = mlbam, h_fip = fip_eb)], by = "home_sp_mlbam", all.x = TRUE)
g26 <- merge(g26, fg_fip[next_season == 2026L, .(away_sp_mlbam = mlbam, a_fip = fip_eb)], by = "away_sp_mlbam", all.x = TRUE)
g26[is.na(pf_runs), pf_runs := 1.0]
g26[is.na(h_fip), h_fip := 4.15]
g26[is.na(a_fip), a_fip := 4.15]
g26[, sp_fip_sum := h_fip + a_fip]
g26[, mu_t0 := as.numeric(predict(fit_tot, newdata = g26, type = "response"))]

# Strictly causal (d < t) Online EB Drift (EXP-037, N0 = 500)
dg26 <- g26[!is.na(actual_runs), .(sy = sum(actual_runs), sm = sum(mu_t0)), by = game_date]
setorder(dg26, game_date)
dg26[, `:=`(cy = shift(cumsum(sy), 1L, fill = 0.0), cm = shift(cumsum(sm), 1L, fill = 0.0))]
dg26[, delta_t := log((cy + N0_PRIOR * mu_bar_tr) / (cm + N0_PRIOR * mu_bar_tr))]
g26 <- merge(g26, dg26[, .(game_date, delta_t)], by = "game_date", all.x = TRUE)
g26[is.na(delta_t), delta_t := 0.0]
g26[, mu_t1 := mu_t0 * exp(delta_t)]

# 2. Match 2026 KXMLBTOTAL Contracts & Extract H12 / H005 Snapshots via mlbr::kalshi_candle_snapshot()
cat("-> [2/5] Matching 2026 KXMLBTOTAL contracts & extracting H12 / H005 snapshots...\n")
gate <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_gate_2026.parquet")))
actual_fp <- as.data.table(arrow::read_parquet(file.path(lake, "data/raw/mlbmeta/first_pitch-2026.parquet")))[
  , .(game_pk = as.integer(game_pk),
      actual_first_pitch = as.POSIXct(first_pitch_utc, tz = "UTC", format = "%Y-%m-%dT%H:%M:%OSZ"))
]
gate <- merge(gate, actual_fp, by = "game_pk", all.x = TRUE)
gate[, lead_hours := as.numeric(difftime(actual_first_pitch, cutoff, units = "hours"))]
gate[status == "included" & !is.na(lead_hours) & lead_hours > 12.0, status := "postponed_over_12h"]

# Deterministic event-suffix bridge from KXMLBGAME gated events -> KXMLBTOTAL
ev_bridge <- gate[series == "KXMLBGAME" & status == "included",
                  .(ev_suffix = sub("^KXMLBGAME-", "", event_ticker),
                    game_pk = as.integer(game_pk), day = as.Date(day),
                    window, t0_ep = as.numeric(first_pitch))]
ev_bridge <- ev_bridge[!duplicated(ev_suffix)]

hist_dir <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_market")
mk_tot <- as.data.table(q(sprintf("
  SELECT ticker, event_ticker, CAST(floor_strike AS DOUBLE) AS floor_strike,
         result, CAST(NULLIF(settlement_value_dollars, '') AS DOUBLE) AS settle_val
  FROM read_parquet('%s/series=KXMLBTOTAL/*.parquet', hive_partitioning = true, union_by_name = true)
  WHERE event_ticker LIKE '%%-26%%'
", hist_dir)))
mk_tot[is.na(settle_val) & result == "yes", settle_val := 1.0]
mk_tot[is.na(settle_val) & result == "no",  settle_val := 0.0]
mk_tot[, `:=`(
  ev_suffix = sub("^KXMLBTOTAL-", "", event_ticker),
  y_bin = fifelse(result == "yes", 1L, fifelse(result == "no", 0L, NA_integer_)),
  strike_int = as.integer(floor(floor_strike))
)]

tot <- merge(mk_tot, ev_bridge, by = "ev_suffix", all = FALSE)
tot <- merge(tot, g26[, .(game_pk, mu_t0, mu_t1, delta_t)], by = "game_pk", all = FALSE)
tot <- tot[is.finite(strike_int) & is.finite(settle_val) & !is.na(y_bin)]
if (is_smoke) {
  tot <- rbind(tot[window == "development"][seq_len(min(.N, 2000L))],
               tot[window == "test"][seq_len(min(.N, 3000L))])
}

candle_dir <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBTOTAL")
snaps <- as.data.table(mlbr::kalshi_candle_snapshot(
  con, candle_dir, tot[, .(ticker, t0_ep)],
  horizons_hours = c("12h" = 12.0, "05h" = 0.5), window_sec = 1800
))
tot <- merge(tot, snaps, by = "ticker", all.x = TRUE)
tot[, `:=`(
  p_t0 = pnbinom(strike_int, size = theta_nb, mu = mu_t0, lower.tail = FALSE),
  p_t1 = pnbinom(strike_int, size = theta_nb, mu = mu_t1, lower.tail = FALSE)
)]
cat(sprintf("   Matched 2026 KXMLBTOTAL contracts: Dev=%d, Test=%d (H005 quoted Test=%d, H12 quoted Test=%d)\n",
            sum(tot$window == "development"), sum(tot$window == "test"),
            sum(tot$window == "test" & is.finite(tot$bid_05h) & is.finite(tot$ask_05h)),
            sum(tot$window == "test" & is.finite(tot$bid_12h) & is.finite(tot$ask_12h))))

# 3. Efficiency, Drift & Incremental Info Audit (H12 & H005)
cat("-> [3/5] Computing Efficiency, Online EB Drift (T1 vs T0), & Info Stack (B-A)...\n")
h_specs <- list(
  list(id = "H12 (t0 - 12h)",  hrs = 12.0, b = "bid_12h", a = "ask_12h"),
  list(id = "H005 (t0 - 30m)", hrs = 0.5,  b = "bid_05h", a = "ask_05h")
)
eff_rows <- lapply(h_specs, function(hs) {
  d <- copy(tot[is.finite(get(hs$b)) & is.finite(get(hs$a)) & get(hs$a) >= get(hs$b)])
  d[, `:=`(q_h = 0.5 * (get(hs$b) + get(hs$a)), sp_h = get(hs$a) - get(hs$b))]
  d <- d[q_h > 0.01 & q_h < 0.99]

  tr_d <- d[window == "development"]
  ev_d <- d[window == "test"]
  tr_d[, `:=`(lq = qlogis(clip_p(q_h, 1e-4)), lp = qlogis(clip_p(p_t1, 1e-4)))]
  ev_d[, `:=`(lq = qlogis(clip_p(q_h, 1e-4)), lp = qlogis(clip_p(p_t1, 1e-4)))]

  fit_a <- glm(y_bin ~ lq, data = tr_d, family = binomial())
  fit_b <- glm(y_bin ~ lq + lp, data = tr_d, family = binomial())
  pa <- as.numeric(predict(fit_a, newdata = ev_d, type = "response"))
  pb <- as.numeric(predict(fit_b, newdata = ev_d, type = "response"))

  ci_drift <- boot_date_mean(ev_d$day, ll_vec(ev_d$y_bin, ev_d$p_t1) - ll_vec(ev_d$y_bin, ev_d$p_t0), n_boot = N_BOOT)
  ci_ba    <- boot_date_mean(ev_d$day, ll_vec(ev_d$y_bin, pb) - ll_vec(ev_d$y_bin, pa), n_boot = N_BOOT)

  tibble(
    horizon = hs$id, hours_pre = hs$hrs,
    n_test = nrow(ev_d), n_games = uniqueN(ev_d$game_pk),
    med_spread_c = 100.0 * median(ev_d$sp_h, na.rm = TRUE),
    ll_q_h = mean(ll_vec(ev_d$y_bin, ev_d$q_h)),
    ll_t0  = mean(ll_vec(ev_d$y_bin, ev_d$p_t0)),
    ll_t1  = mean(ll_vec(ev_d$y_bin, ev_d$p_t1)),
    drift_bps = 1e4 * ci_drift["est"], drift_lo_bps = 1e4 * ci_drift["lo"], drift_hi_bps = 1e4 * ci_drift["hi"],
    delta_BA_bps = 1e4 * ci_ba["est"], delta_BA_lo = 1e4 * ci_ba["lo"], delta_BA_hi = 1e4 * ci_ba["hi"]
  )
})
eff_tbl <- bind_rows(eff_rows)
print(eff_tbl, width = 160)

# 4. Real 1-Minute Tape Fill Simulation at H12 (t0 - 12h) over (ts_12h, t0 - 30m]
cat("-> [4/5] Running causal 1-minute tape fill simulation at H12 (t0 - 12h) for P2_Best_Single_Rung...\n")
d12 <- copy(tot[window == "test" & is.finite(bid_12h) & is.finite(ask_12h) & ask_12h >= bid_12h &
                is.finite(bid_05h) & is.finite(ask_05h) & !is.na(ts_12h)])
d12[, `:=`(q_12h = 0.5 * (bid_12h + ask_12h), q_close = 0.5 * (bid_05h + ask_05h))]
d12 <- d12[q_12h > 0.01 & q_12h < 0.99 & bid_12h >= 0.01 & ask_12h <= 0.99]
d12[, `:=`(
  fee_yes = mlbr::kalshi_maker_fee(q_12h, contracts = 1L, round_up = TRUE),
  fee_no  = mlbr::kalshi_maker_fee(1 - q_12h, contracts = 1L, round_up = TRUE)
)]
d12[, `:=`(
  edge_yes = p_t1 - (q_12h + fee_yes),
  edge_no  = (1 - p_t1) - ((1 - q_12h) + fee_no)
)]
d12[, `:=`(best_side = fifelse(edge_yes >= edge_no, "YES", "NO"),
           best_edge = pmax(edge_yes, edge_no))]

ord <- copy(d12[best_edge > 0.04])
setorder(ord, game_pk, -best_edge)
ord <- ord[!duplicated(ord, by = "game_pk")]
ord <- cbind(ord, mlbr::kalshi_passive_limits(ord$bid_12h, ord$ask_12h, ord$best_side))

duckdb::duckdb_register(con, "tot_ord_reg", ord[, .(ticker, ts_entry = ts_12h, t0_ep, best_side, s1_yes_c, s2_yes_c, s3_yes_c)], overwrite = TRUE)
fills <- as.data.table(q(sprintf("
  WITH tape AS (
    SELECT c.ticker, CAST(c.ts AS BIGINT) AS ts,
           CAST(ROUND(TRY_CAST(coalesce(nullif(c.yes_ask_low_dollars,  ''), c.yes_ask_low)  AS DOUBLE) * 100.0) AS INTEGER) AS ask_lo_c,
           CAST(ROUND(TRY_CAST(coalesce(nullif(c.yes_bid_high_dollars, ''), c.yes_bid_high) AS DOUBLE) * 100.0) AS INTEGER) AS bid_hi_c,
           CAST(ROUND(TRY_CAST(coalesce(nullif(c.price_low_dollars,    ''), c.price_low)    AS DOUBLE) * 100.0) AS INTEGER) AS px_lo_c,
           CAST(ROUND(TRY_CAST(coalesce(nullif(c.price_high_dollars,   ''), c.price_high)   AS DOUBLE) * 100.0) AS INTEGER) AS px_hi_c,
           o.ts_entry, o.best_side, o.s1_yes_c, o.s2_yes_c, o.s3_yes_c
    FROM read_parquet('%s/*.parquet') c
    JOIN tot_ord_reg o ON c.ticker = o.ticker
    WHERE CAST(c.ts AS BIGINT) > o.ts_entry AND CAST(c.ts AS BIGINT) <= o.t0_ep - 1800
  )
  SELECT ticker,
    MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s1_yes_c OR px_lo_c < s1_yes_c))
                       OR (best_side = 'NO'  AND (bid_hi_c >= s1_yes_c OR px_hi_c > s1_yes_c))) AS f_l1_strict,
    MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s2_yes_c OR px_lo_c < s2_yes_c))
                       OR (best_side = 'NO'  AND (bid_hi_c >= s2_yes_c OR px_hi_c > s2_yes_c))) AS f_l2_strict,
    MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s3_yes_c OR px_lo_c < s3_yes_c))
                       OR (best_side = 'NO'  AND (bid_hi_c >= s3_yes_c OR px_hi_c > s3_yes_c))) AS f_l3_strict,
    MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s1_yes_c OR px_lo_c <= s1_yes_c))
                       OR (best_side = 'NO'  AND (bid_hi_c >= s1_yes_c OR px_hi_c >= s1_yes_c))) AS f_l1_touch,
    MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s2_yes_c OR px_lo_c <= s2_yes_c))
                       OR (best_side = 'NO'  AND (bid_hi_c >= s2_yes_c OR px_hi_c >= s2_yes_c))) AS f_l2_touch,
    MIN(ts) FILTER (WHERE (best_side = 'YES' AND (ask_lo_c <= s3_yes_c OR px_lo_c <= s3_yes_c))
                       OR (best_side = 'NO'  AND (bid_hi_c >= s3_yes_c OR px_hi_c >= s3_yes_c))) AS f_l3_touch
  FROM tape
  GROUP BY ticker
", candle_dir)))
ord <- merge(ord, fills, by = "ticker", all.x = TRUE)

tiers <- list(
  list(id = "L1_Maker_Bid",       lcol = "l1", s = "f_l1_strict", t = "f_l1_touch", taker = FALSE),
  list(id = "L2_Maker_Mid",       lcol = "l2", s = "f_l2_strict", t = "f_l2_touch", taker = FALSE),
  list(id = "L3_Maker_Improve1c", lcol = "l3", s = "f_l3_strict", t = "f_l3_touch", taker = FALSE),
  list(id = "L4_Taker_Ask",       lcol = "l4", s = NA_character_, t = NA_character_, taker = TRUE)
)
exec_rows <- list()
for (rg in c("STRICT", "TOUCH")) {
  for (tr_s in tiers) {
    fv <- if (tr_s$taker) rep(TRUE, nrow(ord)) else !is.na(ord[[if (rg == "STRICT") tr_s$s else tr_s$t]])
    sdf <- mlbr::kalshi_clv_summary(
      side = ord$best_side, limit_price = ord[[tr_s$lcol]],
      q_entry = ord$q_12h, q_close = ord$q_close,
      settle_val = ord$settle_val, game_date = ord$day,
      filled = fv, is_taker = tr_s$taker, n_boot = N_BOOT, seed = 202644L
    )
    exec_rows[[length(exec_rows) + 1L]] <- bind_cols(tibble(regime = rg, tier = tr_s$id), as_tibble(sdf))
  }
}
exec_tbl <- bind_rows(exec_rows)
print(exec_tbl |> select(regime, tier, n_orders, fill_rate_pct, clv_filled_c, clv_filled_lo_c,
                         as_gap_mid_c, roi_notional_pct, roi_filled_pct, roi_filled_lo_pct, roi_filled_hi_pct), width = 160)

h05_row <- eff_tbl |> filter(hours_pre == 0.5)
ac1_pass <- isTRUE(h05_row$drift_hi_bps < 0.0)
ac2_pass <- any(eff_tbl$delta_BA_hi < 0.0, na.rm = TRUE)
st_ex    <- exec_tbl |> filter(regime == "STRICT", fill_rate_pct >= 25.0)
ac3_pass <- any(st_ex$roi_filled_lo_pct > 0.0 & st_ex$clv_filled_lo_c > 1.0, na.rm = TRUE)
cat(sprintf("\n=== Pre-Registered Gates (EXP-044, Locked 2026 Test KXMLBTOTAL) ===\n"))
cat(sprintf("AC1 (Online EB Drift < 0 bps): %s\nAC2 (Info over Kalshi q_h):    %s\nAC3 (H12 STRICT Live Gate):    %s\n",
            ac1_pass, ac2_pass, ac3_pass))

if (is_smoke) {
  cat(sprintf("\nSMOKE PASS (%.1fs): EXP-044 KXMLBTOTAL audit verified cleanly.\n", proc.time()[["elapsed"]] - t0))
  quit(save = "no", status = 0L)
}

# 5. Save Gold Parquets, 4-Asset Dark Cyber Figures & Log EXP-044
cat("-> [5/5] Saving Gold Parquets, 4-asset figures & logging EXP-044...\n")
arrow::write_parquet(eff_tbl,  file.path(proc_dir, "kalshi_2026_totals_efficiency_audit.parquet"))
arrow::write_parquet(exec_tbl, file.path(proc_dir, "kalshi_2026_totals_execution_audit.parquet"))

df_f1 <- bind_rows(
  eff_tbl |> transmute(horizon, model = "Kalshi Midpoint q_h", ll = ll_q_h),
  eff_tbl |> transmute(horizon, model = "T0_Static (2021-25)", ll = ll_t0),
  eff_tbl |> transmute(horizon, model = "T1_OnlineEB_Drift (EXP-037)", ll = ll_t1)
) |> mutate(h_f = factor(horizon, levels = eff_tbl$horizon))

p1 <- ggplot(df_f1, aes(x = h_f, y = ll, fill = model)) +
  geom_col(position = position_dodge(width = 0.65), width = 0.58, alpha = 0.92) +
  geom_text(aes(label = sprintf("%.4f", ll)), position = position_dodge(width = 0.65), vjust = -0.45, color = "#e2e8f0", size = 3.1) +
  scale_fill_manual(values = c("Kalshi Midpoint q_h" = "#10b981", "T0_Static (2021-25)" = "#f59e0b", "T1_OnlineEB_Drift (EXP-037)" = "#38bdf8")) +
  coord_cartesian(ylim = c(min(df_f1$ll) - 0.015, max(df_f1$ll) + 0.012)) +
  labs(title = "EXP-044: 2026 Kalshi KXMLBTOTAL Efficiency & Online EB Drift Audit (Test)",
       subtitle = sprintf("Locked 2026 Test (n=%d H005 contracts) | Lower Log-Loss = Sharper", h05_row$n_test),
       x = "Pre-Game Horizon", y = "Test Binary Log-Loss", fill = NULL) +
  mlbr::theme_cyber() + theme(legend.position = "bottom")

mlbr::save_plot_assets(p1, "fig44_totals_efficiency_and_drift_2026", data = df_f1, width = 10.6, height = 5.4, dir = models_dir)
file.copy(file.path(models_dir, "fig44_totals_efficiency_and_drift_2026.png"),
          file.path(assets_dir, "fig44_totals_efficiency_and_drift_2026.png"), overwrite = TRUE)

pl1 <- plotly::plot_ly(df_f1, x = ~h_f, y = ~ll, color = ~model, colors = c("#10b981", "#f59e0b", "#38bdf8"),
                       type = "bar", text = ~sprintf("%s | %s<br>Test LL: %.5f", horizon, model, ll), hoverinfo = "text") |>
  plotly::layout(barmode = "group",
                 title = list(text = "EXP-044: 2026 KXMLBTOTAL Efficiency & Online EB Drift", font = list(color = "#e2e8f0", size = 15)),
                 paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
                 xaxis = list(title = "Horizon", color = "#cbd5e1", gridcolor = "#1e293b"),
                 yaxis = list(title = "Test Log-Loss", color = "#cbd5e1", gridcolor = "#1e293b"),
                 legend = list(orientation = "h", y = -0.2, font = list(color = "#cbd5e1")))
htmlwidgets::saveWidget(pl1, file.path(models_dir, "fig44_totals_efficiency_and_drift_2026.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "fig44_totals_efficiency_and_drift_2026.html"),
          file.path(assets_dir, "fig44_totals_efficiency_and_drift_2026.html"), overwrite = TRUE)
unlink(file.path(models_dir, "fig44_totals_efficiency_and_drift_2026_files"), recursive = TRUE)

tier_levels <- c("L1_Maker_Bid", "L2_Maker_Mid", "L3_Maker_Improve1c", "L4_Taker_Ask")
df_f2 <- exec_tbl |> filter(regime == "STRICT") |> mutate(tier_f = factor(tier, levels = tier_levels))
df_f2_long <- bind_rows(
  df_f2 |> transmute(tier_f, tier, series = "Notional 100%-Fill ROI", roi = roi_notional_pct, lo = roi_notional_lo_pct, hi = roi_notional_hi_pct),
  df_f2 |> transmute(tier_f, tier, series = "Real-Tape Filled ROI (STRICT)", roi = roi_filled_pct, lo = roi_filled_lo_pct, hi = roi_filled_hi_pct)
)
p2 <- ggplot(df_f2_long, aes(x = tier_f, y = roi, color = series)) +
  geom_hline(yintercept = 0, color = "#f43f5e", linetype = "dashed", linewidth = 0.6) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.22, linewidth = 0.9, position = position_dodge(width = 0.45)) +
  geom_point(size = 3.5, position = position_dodge(width = 0.45)) +
  geom_text(aes(y = hi, label = sprintf("%+.1f%%", roi)), vjust = -0.45, size = 3.0,
            position = position_dodge(width = 0.45), show.legend = FALSE) +
  scale_color_manual(values = c("Notional 100%-Fill ROI" = "#38bdf8", "Real-Tape Filled ROI (STRICT)" = "#10b981")) +
  coord_cartesian(ylim = c(min(df_f2_long$lo, na.rm = TRUE) - 4, max(df_f2_long$hi, na.rm = TRUE) + 6)) +
  labs(title = "EXP-044: 2026 KXMLBTOTAL H12 (t0-12h) Notional vs. STRICT Filled Net ROI",
       subtitle = "P2_Best_Single_Rung (edge > 4c) | Strictly causal t0-12h features | 95% Date-Bootstrap CIs",
       x = "Execution Tier", y = "Net ROI (%)", color = NULL) +
  mlbr::theme_cyber() + theme(legend.position = "bottom")

mlbr::save_plot_assets(p2, "fig44_totals_h12_strict_filled_roi", data = df_f2_long, width = 10.6, height = 5.4, dir = models_dir)
file.copy(file.path(models_dir, "fig44_totals_h12_strict_filled_roi.png"),
          file.path(assets_dir, "fig44_totals_h12_strict_filled_roi.png"), overwrite = TRUE)

pl2 <- plotly::plot_ly(df_f2, x = ~tier_f) |>
  plotly::add_trace(y = ~roi_notional_pct, name = "Notional 100%-Fill ROI", type = "scatter", mode = "markers",
                    error_y = list(type = "data", symmetric = FALSE, array = ~(roi_notional_hi_pct - roi_notional_pct),
                                   arrayminus = ~(roi_notional_pct - roi_notional_lo_pct)),
                    marker = list(size = 10, color = "#38bdf8"),
                    text = ~sprintf("%s (Notional)<br>ROI: %+.2f%% [%+.2f%%, %+.2f%%]", tier, roi_notional_pct, roi_notional_lo_pct, roi_notional_hi_pct),
                    hoverinfo = "text") |>
  plotly::add_trace(y = ~roi_filled_pct, name = "STRICT Filled ROI", type = "scatter", mode = "markers",
                    error_y = list(type = "data", symmetric = FALSE, array = ~(roi_filled_hi_pct - roi_filled_pct),
                                   arrayminus = ~(roi_filled_pct - roi_filled_lo_pct)),
                    marker = list(size = 10, color = "#10b981"),
                    text = ~sprintf("%s (STRICT, %.1f%% fill)<br>CLV: %+.2fc [%+.2f, %+.2f]<br>ROI: %+.2f%% [%+.2f%%, %+.2f%%]",
                                    tier, fill_rate_pct, clv_filled_c, clv_filled_lo_c, clv_filled_hi_c, roi_filled_pct, roi_filled_lo_pct, roi_filled_hi_pct),
                    hoverinfo = "text") |>
  plotly::layout(title = list(text = "EXP-044: 2026 KXMLBTOTAL H12 STRICT Filled Net ROI", font = list(color = "#e2e8f0", size = 15)),
                 paper_bgcolor = "#090d16", plot_bgcolor = "#111827",
                 xaxis = list(title = "Execution Tier", color = "#cbd5e1", gridcolor = "#1e293b"),
                 yaxis = list(title = "Net ROI (%)", color = "#cbd5e1", gridcolor = "#1e293b", zerolinecolor = "#f43f5e"),
                 legend = list(orientation = "h", y = -0.2, font = list(color = "#cbd5e1")))
htmlwidgets::saveWidget(pl2, file.path(models_dir, "fig44_totals_h12_strict_filled_roi.html"), selfcontained = TRUE)
file.copy(file.path(models_dir, "fig44_totals_h12_strict_filled_roi.html"),
          file.path(assets_dir, "fig44_totals_h12_strict_filled_roi.html"), overwrite = TRUE)
unlink(file.path(models_dir, "fig44_totals_h12_strict_filled_roi_files"), recursive = TRUE)

best_r <- st_ex |> arrange(desc(roi_filled_pct)) |> slice(1)
exp_status <- if (ac1_pass && ac2_pass && ac3_pass) "VALIDATED" else "REJECTED"

mlbr::lake_log_experiment(
  id = "EXP-044-KALSHI-TOTALS-2026-EFFICIENCY-DRIFT-AUDIT",
  title = "Real 2026 Kalshi KXMLBTOTAL Market-Efficiency, Online EB Drift (EXP-037) & 1-Minute Tape Audit",
  tier = 5L, status = exp_status,
  summary = sprintf(
    "Completed 3-market Kalshi trilogy by auditing %d locked 2026 Test KXMLBTOTAL contracts (H005). Kalshi q_h LL=%.4f vs T0=%.4f, T1_OnlineEB=%.4f (drift=%+.2f bps [%+.2f, %+.2f], dLL(B-A)=%+.2f bps). H12 best STRICT tier %s: %.1f%% fill, filled ROI %+.2f%% [%+.2f%%, %+.2f%%]. AC1=%s, AC2=%s, AC3=%s.",
    h05_row$n_test, h05_row$ll_q_h, h05_row$ll_t0, h05_row$ll_t1,
    h05_row$drift_bps, h05_row$drift_lo_bps, h05_row$drift_hi_bps, h05_row$delta_BA_bps,
    best_r$tier, best_r$fill_rate_pct, best_r$roi_filled_pct, best_r$roi_filled_lo_pct, best_r$roi_filled_hi_pct,
    ac1_pass, ac2_pass, ac3_pass
  ),
  hypotheses = c(
    "AC1: T1_OnlineEB_Drift improves 2026 KXMLBTOTAL Test LL over T0_Static (95% CI < 0 bps).",
    "AC2: T1_OnlineEB_Drift adds incremental info over Kalshi KXMLBTOTAL midpoint q_h (dLL(B-A) 95% CI < 0 bps).",
    "AC3: At least one H12 STRICT tier (fill >= 25%) achieves filled Net ROI 95% CI > 0% and CLV 95% CI > +1.0c."
  ),
  formulas = list(drift = "mu_t1 = mu_t0 * exp(log((cy + 500*mu_bar)/(cm + 500*mu_bar)))"),
  features = c("pf_runs", "sp_fip_sum", "delta_t", "bid_12h", "ask_12h", "bid_05h", "ask_05h"),
  metrics = list(
    n_test_h05 = h05_row$n_test,
    ll_q_h05 = round(h05_row$ll_q_h, 5), ll_t1_h05 = round(h05_row$ll_t1, 5),
    drift_bps = round(h05_row$drift_bps, 2),
    delta_BA_h05_bps = round(h05_row$delta_BA_bps, 2),
    best_h12_roi_pct = round(best_r$roi_filled_pct, 2),
    ac1_pass = ac1_pass, ac2_pass = ac2_pass, ac3_pass = ac3_pass
  ),
  artifacts = list(
    spec = "specs/44_kalshi_totals_2026_efficiency_and_drift_audit.md",
    script = "models/44_kalshi_totals_2026_efficiency_and_drift_audit.R",
    gold_eff = "data/processed/kalshi_2026_totals_efficiency_audit.parquet",
    gold_exec = "data/processed/kalshi_2026_totals_execution_audit.parquet",
    study = "site/analyses/44_kalshi_totals_2026_efficiency_and_drift_audit.qmd",
    workbook = "workbooks/lab44_kalshi_totals_2026_efficiency_and_drift_audit_workbook.R"
  )
)
cat(sprintf("\nFULL PASS (%s, %.1fs): Saved Gold Parquets, 4-asset figures & logged EXP-044.\n",
            exp_status, proc.time()[["elapsed"]] - t0))
