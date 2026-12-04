#!/usr/bin/env Rscript
# ==============================================================================
# EXP-045: Live In-Game Kalshi KXMLBKS (6c-11c Spread) Pitch-Telemetry,
#          Continuous Fatigue & Local-Projection Repricing Audit
# Spec: specs/45_kalshi_live_ingame_kprop_telemetry_2026.md (ADR-043)
# KB Methods:
#   - 2210_06724: Continuous pitcher fatigue (bf_so_far) vs discrete TTO
#   - openalex_kang2025_w4409349184: SHAP biomechanical fatigue deltas (dv_ff, dspin_ff, dext_ff, drel_drift)
#   - arxiv_2609_06739: Jorda (2005) local projections for repricing impulse response
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(DBI); library(duckdb); library(arrow)
  library(data.table); library(dplyr); library(MASS)
  library(ggplot2); library(plotly); library(htmlwidgets)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
if (!is_smoke && !"--full" %in% args) is_smoke <- TRUE
t0_run <- proc.time()[["elapsed"]]
N_BOOT <- if (is_smoke) 300L else 1500L

norm_name <- function(x) {
  x <- iconv(as.character(x), from = "UTF-8", to = "ASCII//TRANSLIT")
  gsub("[^a-z0-9]", "", tolower(x))
}

logloss_vec <- function(y, p) {
  p <- pmin(pmax(as.numeric(p), 1e-6), 1 - 1e-6)
  -(y * log(p) + (1 - y) * log(1 - p))
}

boot_date_mean <- function(dates, val_vec, n_boot = 1500L, seed = 202645L) {
  ok <- !is.na(dates) & is.finite(val_vec)
  dates <- dates[ok]; val_vec <- val_vec[ok]
  if (length(val_vec) == 0L) return(c(est = NA_real_, lo = NA_real_, hi = NA_real_))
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

save_4asset_figure <- function(p_gg, p_ly, df_data, base_name, assets_dir) {
  dir.create(assets_dir, recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(file.path(assets_dir, paste0(base_name, ".png")), p_gg,
                  width = 10, height = 6, dpi = 300, bg = "#0b0f19")
  saveRDS(p_gg, file.path(assets_dir, paste0(base_name, ".rds")), compress = "xz")
  arrow::write_parquet(df_data, file.path(assets_dir, paste0(base_name, ".parquet")))
  htmlwidgets::saveWidget(p_ly, file.path(assets_dir, paste0(base_name, ".html")),
                          selfcontained = TRUE)
}
cat(sprintf("=== EXP-045: Live In-Game KXMLBKS Telemetry & Repricing Audit (%s) ===\n",
            if (is_smoke) "SMOKE" else "FULL"))

lake       <- mlbr::default_lake()
proc_dir   <- file.path(lake, "data/processed")
assets_dir <- file.path(lake, "site/assets")
live_dir   <- file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps/season=2026")
candle_dir <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS")
hist_dir   <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_market")

con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
q <- function(sql) DBI::dbGetQuery(con, sql)

# 1. Build Strictly Causal In-Game End-of-Inning Checkpoints (I = 1, 2, 3)
cat("-> [1/5] Building strictly causal starter end-of-inning telemetry checkpoints (I=1,2,3)...\n")
kp26 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_kprop_preds_2026.parquet")))
kp26[, game_date := as.Date(game_date)]
kp26[, `:=`(game_pk = as.integer(game_pk), sp_mlbam = as.integer(sp_mlbam))]
kp26 <- unique(kp26[, .(game_pk, game_date, sp_mlbam, mu_so, theta_2024, dyn_csw, dyn_k, dyn_bf)],
               by = c("game_pk", "sp_mlbam"))

raw_p <- as.data.table(arrow::open_dataset(live_dir) |>
  dplyr::select(game_pk, game_date, sp_mlbam = pitcher_id, inning, at_bat_index, pitch_number,
                pa_end_ts, pitch_end_ts, pitch_type, start_speed, spin_rate, extension,
                rel_x, rel_z, is_whiff, is_called_strike, is_last_pitch_of_pa,
                pa_rbi, sp_pitch_count, sp_bf_index, sp_tto, sp_cum_k, sp_cum_bb,
                sp_cum_whiff, sp_cum_csw, outs_after) |>
  dplyr::collect())
raw_p[, `:=`(game_pk = as.integer(game_pk), sp_mlbam = as.integer(sp_mlbam),
             game_date = as.Date(game_date),
             ev_ep = fifelse(!is.na(pa_end_ts), as.numeric(pa_end_ts), as.numeric(pitch_end_ts)),
             is_ff = pitch_type %in% c('FF', 'SI', 'FC'))]
raw_p <- merge(raw_p, kp26[, .(game_pk, sp_mlbam)], by = c('game_pk', 'sp_mlbam'))

# Final game totals per starter
sp_final <- raw_p[, .(actual_so = max(sp_cum_k, na.rm = TRUE),
                      max_inning_sp = max(inning, na.rm = TRUE),
                      sp_last_ep = max(ev_ep, na.rm = TRUE)), by = .(game_pk, sp_mlbam)]

# Strictly causal prior-starts biomechanical baseline (d < t)
sp_gb <- raw_p[, .(
  g_v_ff = mean(start_speed[is_ff], na.rm = TRUE),
  n_v_ff = sum(is_ff & is.finite(start_speed)),
  g_spin_ff = mean(spin_rate[is_ff], na.rm = TRUE),
  n_spin_ff = sum(is_ff & is.finite(spin_rate)),
  g_ext = mean(extension, na.rm = TRUE),
  n_ext = sum(is.finite(extension)),
  g_rx = mean(rel_x, na.rm = TRUE),
  g_rz = mean(rel_z, na.rm = TRUE),
  n_rel = sum(is.finite(rel_x) & is.finite(rel_z))
), by = .(sp_mlbam, game_date)]
setorder(sp_gb, sp_mlbam, game_date)
sp_gb[, `:=`(
  prior_v_ff    = shift(cumsum(fifelse(n_v_ff > 0L, g_v_ff * n_v_ff, 0.0)), 1L, fill = 0.0) /
                  pmax(shift(cumsum(n_v_ff), 1L, fill = 0L), 1e-9),
  has_prior_v   = shift(cumsum(n_v_ff), 1L, fill = 0L) >= 10L,
  prior_spin_ff = shift(cumsum(fifelse(n_spin_ff > 0L, g_spin_ff * n_spin_ff, 0.0)), 1L, fill = 0.0) /
                  pmax(shift(cumsum(n_spin_ff), 1L, fill = 0L), 1e-9),
  has_prior_sp  = shift(cumsum(n_spin_ff), 1L, fill = 0L) >= 10L,
  prior_ext     = shift(cumsum(fifelse(n_ext > 0L, g_ext * n_ext, 0.0)), 1L, fill = 0.0) /
                  pmax(shift(cumsum(n_ext), 1L, fill = 0L), 1e-9),
  has_prior_ext = shift(cumsum(n_ext), 1L, fill = 0L) >= 10L,
  prior_rx      = shift(cumsum(fifelse(n_rel > 0L, g_rx * n_rel, 0.0)), 1L, fill = 0.0) /
                  pmax(shift(cumsum(n_rel), 1L, fill = 0L), 1e-9),
  prior_rz      = shift(cumsum(fifelse(n_rel > 0L, g_rz * n_rel, 0.0)), 1L, fill = 0.0) /
                  pmax(shift(cumsum(n_rel), 1L, fill = 0L), 1e-9),
  has_prior_rel = shift(cumsum(n_rel), 1L, fill = 0L) >= 10L
), by = sp_mlbam]
sp_gb[has_prior_v == FALSE, prior_v_ff := NA_real_]
sp_gb[has_prior_sp == FALSE, prior_spin_ff := NA_real_]
sp_gb[has_prior_ext == FALSE, prior_ext := NA_real_]
sp_gb[has_prior_rel == FALSE, `:=`(prior_rx = NA_real_, prior_rz = NA_real_)]

# Inning-1 fallback baseline (causal for I >= 1)
i1_bio <- raw_p[inning == 1L, .(
  i1_v_ff = mean(start_speed[is_ff], na.rm = TRUE),
  i1_spin_ff = mean(spin_rate[is_ff], na.rm = TRUE),
  i1_ext = mean(extension, na.rm = TRUE),
  i1_rx = mean(rel_x, na.rm = TRUE),
  i1_rz = mean(rel_z, na.rm = TRUE)
), by = .(game_pk, sp_mlbam)]

# End-of-inning checkpoints I in {1, 2, 3} with strictly cumulative state up to inning I
setorder(raw_p, game_pk, sp_mlbam, at_bat_index, pitch_number)
raw_p[, cum_runs := cumsum(fifelse(is_last_pitch_of_pa & !is.na(pa_rbi), pa_rbi, 0L)), by = .(game_pk, sp_mlbam)]
sp_chk <- raw_p[inning %in% 1:3, .(
  ts_chk = max(ev_ep, na.rm = TRUE),
  max_outs_in_inn = max(outs_after, na.rm = TRUE),
  pitches_so_far = max(sp_pitch_count, na.rm = TRUE),
  bf_so_far = max(sp_bf_index, na.rm = TRUE),
  tto_now = max(sp_tto, na.rm = TRUE),
  k_so_far = max(sp_cum_k, na.rm = TRUE),
  bb_so_far = max(sp_cum_bb, na.rm = TRUE),
  whiff_so_far = max(sp_cum_whiff, na.rm = TRUE),
  csw_so_far = max(sp_cum_csw, na.rm = TRUE),
  runs_allowed_so_far = max(cum_runs, na.rm = TRUE),
  cur_v_ff = mean(start_speed[is_ff], na.rm = TRUE),
  cur_spin_ff = mean(spin_rate[is_ff], na.rm = TRUE),
  cur_ext = mean(extension, na.rm = TRUE),
  cur_rx = mean(rel_x, na.rm = TRUE),
  cur_rz = mean(rel_z, na.rm = TRUE)
), by = .(game_pk, sp_mlbam, inning)]
sp_chk <- sp_chk[max_outs_in_inn == 3L & is.finite(ts_chk)]
sp_chk <- merge(sp_chk, sp_final, by = c('game_pk', 'sp_mlbam'))
sp_chk <- merge(sp_chk, kp26[, .(game_pk, sp_mlbam, game_date)], by = c('game_pk', 'sp_mlbam'))
sp_chk <- merge(sp_chk, sp_gb[, .(game_date, sp_mlbam, prior_v_ff, prior_spin_ff, prior_ext, prior_rx, prior_rz)],
                by = c('game_date', 'sp_mlbam'), all.x = TRUE)
sp_chk <- merge(sp_chk, i1_bio, by = c('game_date', 'sp_mlbam'), all.x = TRUE)
sp_chk[, `:=`(
  dv_ff      = cur_v_ff    - fifelse(is.finite(prior_v_ff),    prior_v_ff,    fifelse(is.finite(i1_v_ff),    i1_v_ff,    cur_v_ff)),
  dspin_ff   = cur_spin_ff - fifelse(is.finite(prior_spin_ff), prior_spin_ff, fifelse(is.finite(i1_spin_ff), i1_spin_ff, cur_spin_ff)),
  dext_ff    = cur_ext     - fifelse(is.finite(prior_ext),     prior_ext,     fifelse(is.finite(i1_ext),     i1_ext,     cur_ext)),
  drel_drift = sqrt((cur_rx - fifelse(is.finite(prior_rx), prior_rx, fifelse(is.finite(i1_rx), i1_rx, cur_rx)))^2 +
                    (cur_rz - fifelse(is.finite(prior_rz), prior_rz, fifelse(is.finite(i1_rz), i1_rz, cur_rz)))^2)
)]
rm(raw_p, sp_gb, i1_bio, sp_final); gc(FALSE)
sp_chk <- merge(sp_chk, kp26, by = c("game_pk", "sp_mlbam", "game_date"), all.x = FALSE)
sp_chk[, `:=`(
  split = fifelse(game_date < as.Date("2026-06-15"), "development", "test"),
  k_rem = pmax(actual_so - k_so_far, 0L),
  csw_rate_so_far = (csw_so_far + 15.0 * 0.290) / (pitches_so_far + 15.0),
  whiff_rate_so_far = (whiff_so_far + 15.0 * 0.115) / (pitches_so_far + 15.0),
  pitches_per_inn = pitches_so_far / inning,
  is_tto2p = as.integer(tto_now >= 2L),
  dv_ff = fifelse(is.finite(dv_ff), pmin(pmax(dv_ff, -6.0), 6.0), 0.0),
  dspin_ff = fifelse(is.finite(dspin_ff), pmin(pmax(dspin_ff, -400.0), 400.0), 0.0),
  dext_ff = fifelse(is.finite(dext_ff), pmin(pmax(dext_ff, -1.5), 1.5), 0.0),
  drel_drift = fifelse(is.finite(drel_drift), pmin(pmax(drel_drift, 0.0), 1.5), 0.0)
)]
cat(sprintf("   Built %d completed starter checkpoints (%d dev, %d test)\n",
            nrow(sp_chk), sum(sp_chk$split == "development"), sum(sp_chk$split == "test")))

# 2. Fit Strictly Causal Remaining-K NegBin Models on Dev (game_date < 2026-06-15)
cat("-> [2/5] Fitting Live_Base vs Live_KB_Telemetry NegBin models strictly on Dev split...\n")
dev_sp <- sp_chk[split == "development"]
fit_live_base <- MASS::glm.nb(
  k_rem ~ log(pmax(mu_so, 0.5)) + k_so_far + pitches_so_far + factor(inning),
  data = dev_sp
)
fit_live_kb <- MASS::glm.nb(
  k_rem ~ log(pmax(mu_so, 0.5)) + k_so_far + pitches_so_far + factor(inning) +
    bf_so_far + is_tto2p + bb_so_far + runs_allowed_so_far +
    pitches_so_far:inning + csw_rate_so_far + dv_ff + dspin_ff + dext_ff + drel_drift,
  data = dev_sp
)
sp_chk[, `:=`(
  mu_rem_base = as.numeric(predict(fit_live_base, newdata = sp_chk, type = "response")),
  mu_rem_kb   = as.numeric(predict(fit_live_kb,   newdata = sp_chk, type = "response")),
  theta_base  = fit_live_base$theta,
  theta_kb    = fit_live_kb$theta
)]
cat(sprintf("   Dev NegBin theta: Base=%.2f | KB_Telemetry=%.2f | AIC Base=%.1f vs KB=%.1f\n",
            fit_live_base$theta, fit_live_kb$theta, AIC(fit_live_base), AIC(fit_live_kb)))

# 3. Match KXMLBKS Contracts & Extract Live 1-Minute Candles (Local Projections + Fill Windows)
cat("-> [3/5] Matching KXMLBKS contracts and scanning live in-game 1-minute candles...\n")
gate <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_gate_2026.parquet")))
ks_g <- gate[series == "KXMLBKS" & status == "included",
             .(ticker, game_pk = as.integer(game_pk), day = as.Date(day), window)]
mk_meta <- as.data.table(q(sprintf("
  SELECT ticker, yes_sub_title, CAST(floor_strike AS DOUBLE) AS floor_strike,
         result, CAST(NULLIF(settlement_value_dollars, '') AS DOUBLE) AS settle_val
  FROM read_parquet('%s/series=KXMLBKS/*.parquet', hive_partitioning = true, union_by_name = true)
  WHERE event_ticker LIKE '%%-26%%'
", hist_dir)))
mk_meta[is.na(settle_val) & result == "yes", settle_val := 1.0]
mk_meta[is.na(settle_val) & result == "no",  settle_val := 0.0]

ks <- merge(ks_g, mk_meta, by = "ticker", all.x = TRUE)
ks[, `:=`(strike_int = as.integer(floor(floor_strike)),
          name_key   = norm_name(trimws(sub(":.*$", "", yes_sub_title))))]

p_lut <- as.data.table(mlbr::pitcher_name_crosswalk(con, min_season = 2018L))
ks <- merge(ks, p_lut[, .(name_key, sp_mlbam)], by = "name_key", all.x = TRUE)
ks <- ks[!is.na(sp_mlbam) & is.finite(strike_int) & is.finite(settle_val)]

# Join contracts to starter end-of-inning checkpoints (I = 1, 2, 3)
panel <- merge(ks, sp_chk, by = c("game_pk", "sp_mlbam"), allow.cartesian = TRUE)
# Keep only contracts where line is NOT already clinched (k_so_far <= strike_int)
# Note: in Kalshi KXMLBKS, floor_strike = X means "X+ strikeouts" (e.g. 5+ => settle YES if actual_so >= strike_int)
# Wait: verify convention from settle_val vs actual_so!
panel[, k_needed := strike_int - k_so_far]
# Verify Kalshi strike convention: floor_strike=5 => actual_so >= 5? Check empirically:
conv_ge <- mean((panel$actual_so >= panel$strike_int) == (panel$settle_val > 0.5), na.rm = TRUE)
conv_gt <- mean((panel$actual_so >  panel$strike_int) == (panel$settle_val > 0.5), na.rm = TRUE)
cat(sprintf("   Strike convention check: actual_so >= floor_strike: %.4f | > floor_strike: %.4f\n", conv_ge, conv_gt))
use_gt <- conv_gt > conv_ge
# If actual_so > strike_int (i.e. >= strike_int + 1), need rem >= (strike_int + 1 - k_so_far)
panel[, req_rem := if (use_gt) (strike_int + 1L - k_so_far) else (strike_int - k_so_far)]
panel <- panel[req_rem >= 1L]

panel[, `:=`(
  p_base = pnbinom(req_rem - 1L, size = theta_base, mu = mu_rem_base, lower.tail = FALSE),
  p_kb   = pnbinom(req_rem - 1L, size = theta_kb,   mu = mu_rem_kb,   lower.tail = FALSE),
  ts_order = as.integer(floor(ts_chk)) + 60L
)]
if (is_smoke) {
  panel <- rbind(panel[split == "development"][seq_len(min(.N, 4000L))],
                 panel[split == "test"][seq_len(min(.N, 6000L))])
}
cat(sprintf("   Live unclinched contract-checkpoints: %d (%d dev, %d test)\n",
            nrow(panel), sum(panel$split == "development"), sum(panel$split == "test")))

# Single DuckDB pass over KXMLBKS 1-minute candles for:
#   - Pre-checkpoint momentum quote (ts_chk - 120s)
#   - Order entry quote at ts_order = ts_chk + 60s (last quote in [ts_chk, ts_order])
#   - Local-projection horizons h = +1, +2, +3, +5, +10 min after ts_order
#   - Real-tape fill range in (ts_order, ts_order + 1200s] (20m window): min(yes_ask), max(yes_bid), min(price), max(price)
duckdb::duckdb_register(con, "live_panel_reg",
                        panel[, .(row_id = .I, ticker, ts_chk = as.integer(floor(ts_chk)), ts_order)],
                        overwrite = TRUE)

tape <- as.data.table(q(sprintf("
  WITH raw_c AS (
    SELECT p.row_id, p.ts_chk, p.ts_order, CAST(c.ts AS BIGINT) AS ts,
           TRY_CAST(coalesce(nullif(c.yes_bid_close_dollars, ''), c.yes_bid_close) AS DOUBLE) AS b,
           TRY_CAST(coalesce(nullif(c.yes_ask_close_dollars, ''), c.yes_ask_close) AS DOUBLE) AS a,
           TRY_CAST(coalesce(nullif(c.price_low_dollars,  ''), c.price_low)  AS DOUBLE) AS p_lo,
           TRY_CAST(coalesce(nullif(c.price_high_dollars, ''), c.price_high) AS DOUBLE) AS p_hi,
           TRY_CAST(c.volume AS DOUBLE) AS vol
    FROM read_parquet('%s/*.parquet') c
    JOIN live_panel_reg p ON c.ticker = p.ticker
    WHERE CAST(c.ts AS BIGINT) BETWEEN p.ts_chk - 180 AND p.ts_chk + 1500
  ),
  entry_q AS (
    SELECT row_id,
           MIN(ts) AS ts_entry,
           arg_min(b, ts) AS bid_ord,
           arg_min(a, ts) AS ask_ord
    FROM raw_c
    WHERE ts BETWEEN ts_chk + 60 AND ts_chk + 180 AND b IS NOT NULL AND a IS NOT NULL AND a >= b
    GROUP BY row_id
  )
  SELECT e.row_id, e.ts_entry, e.bid_ord, e.ask_ord,
    arg_max(0.5*(r.b+r.a), r.ts) FILTER (WHERE r.ts BETWEEN r.ts_chk - 180 AND r.ts_chk - 1 AND r.b IS NOT NULL AND r.a IS NOT NULL AND r.a >= r.b) AS mid_m2,
    arg_max(0.5*(r.b+r.a), r.ts) FILTER (WHERE r.ts BETWEEN e.ts_entry + 1   AND e.ts_entry + 60  AND r.b IS NOT NULL AND r.a IS NOT NULL AND r.a >= r.b) AS mid_h1,
    arg_max(0.5*(r.b+r.a), r.ts) FILTER (WHERE r.ts BETWEEN e.ts_entry + 61  AND e.ts_entry + 120 AND r.b IS NOT NULL AND r.a IS NOT NULL AND r.a >= r.b) AS mid_h2,
    arg_max(0.5*(r.b+r.a), r.ts) FILTER (WHERE r.ts BETWEEN e.ts_entry + 121 AND e.ts_entry + 180 AND r.b IS NOT NULL AND r.a IS NOT NULL AND r.a >= r.b) AS mid_h3,
    arg_max(0.5*(r.b+r.a), r.ts) FILTER (WHERE r.ts BETWEEN e.ts_entry + 241 AND e.ts_entry + 300 AND r.b IS NOT NULL AND r.a IS NOT NULL AND r.a >= r.b) AS mid_h5,
    arg_max(0.5*(r.b+r.a), r.ts) FILTER (WHERE r.ts BETWEEN e.ts_entry + 541 AND e.ts_entry + 600 AND r.b IS NOT NULL AND r.a IS NOT NULL AND r.a >= r.b) AS mid_h10,
    arg_max(0.5*(r.b+r.a), r.ts) FILTER (WHERE r.ts BETWEEN e.ts_entry + 900 AND e.ts_entry + 1200 AND r.b IS NOT NULL AND r.a IS NOT NULL AND r.a >= r.b) AS mid_close20,
    MIN(r.a)    FILTER (WHERE r.ts > e.ts_entry AND r.ts <= e.ts_entry + 1200 AND r.a IS NOT NULL) AS min_ask_20m,
    MAX(r.b)    FILTER (WHERE r.ts > e.ts_entry AND r.ts <= e.ts_entry + 1200 AND r.b IS NOT NULL) AS max_bid_20m,
    MIN(r.p_lo) FILTER (WHERE r.ts > e.ts_entry AND r.ts <= e.ts_entry + 1200 AND r.vol > 0 AND r.p_lo IS NOT NULL) AS min_trd_20m,
    MAX(r.p_hi) FILTER (WHERE r.ts > e.ts_entry AND r.ts <= e.ts_entry + 1200 AND r.vol > 0 AND r.p_hi IS NOT NULL) AS max_trd_20m,
    SUM(COALESCE(r.vol, 0)) FILTER (WHERE r.ts > e.ts_entry AND r.ts <= e.ts_entry + 1200) AS vol_20m
  FROM entry_q e
  JOIN raw_c r ON e.row_id = r.row_id
  GROUP BY e.row_id, e.ts_entry, e.bid_ord, e.ask_ord
", candle_dir)))

panel[, row_id := .I]
panel <- merge(panel, tape, by = "row_id", all.x = TRUE)
panel[, `:=`(
  mid_ord = 0.5 * (bid_ord + ask_ord),
  spread_ord = ask_ord - bid_ord
)]
# Active liquid live quotes filter (pre-registered in SPEC-45)
live_q <- panel[is.finite(bid_ord) & is.finite(ask_ord) &
                bid_ord > 0.02 & ask_ord < 0.98 &
                spread_ord >= 0.0 & spread_ord <= 0.15]
cat(sprintf("   Matched active live quotes (spread <= 15c): %d (%d dev, %d test) | med spread=%.1fc\n",
            nrow(live_q), sum(live_q$split == "development"), sum(live_q$split == "test"),
            100.0 * median(live_q$spread_ord, na.rm = TRUE)))

# 4. Evaluate Model Skill (Live_KB_Telemetry vs Live_Base vs Live Market) & Jorda Local Projections
cat("-> [4/5] Evaluating live LogLoss lift and Jorda (2005) local projections...\n")
test_q <- live_q[split == "test"]
ll_base <- logloss_vec(test_q$settle_val, test_q$p_base)
ll_kb   <- logloss_vec(test_q$settle_val, test_q$p_kb)
ll_mkt  <- logloss_vec(test_q$settle_val, test_q$mid_ord)

b_kb_vs_base <- boot_date_mean(test_q$game_date, (ll_kb - ll_base) * 1e4, n_boot = N_BOOT, seed = 2026451L)
b_kb_vs_mkt  <- boot_date_mean(test_q$game_date, (ll_kb - ll_mkt)  * 1e4, n_boot = N_BOOT, seed = 2026452L)
cat(sprintf("   Locked Test LL: Market=%.4f | Live_Base=%.4f | Live_KB=%.4f\n",
            mean(ll_mkt), mean(ll_base), mean(ll_kb)))
cat(sprintf("   dLL(KB - Base): %+.2f bps [%+.2f, %+.2f] | dLL(KB - Mkt): %+.2f bps [%+.2f, %+.2f]\n",
            b_kb_vs_base["est"], b_kb_vs_base["lo"], b_kb_vs_base["hi"],
            b_kb_vs_mkt["est"],  b_kb_vs_mkt["lo"],  b_kb_vs_mkt["hi"]))

# Jorda (2005) Local Projections on Locked Test: mid(t+h) - mid(t) ~ dp_model + momentum
lp_horizons <- list(
  list(h = 1L,  col = "mid_h1"),
  list(h = 2L,  col = "mid_h2"),
  list(h = 3L,  col = "mid_h3"),
  list(h = 5L,  col = "mid_h5"),
  list(h = 10L, col = "mid_h10")
)
lp_res <- rbindlist(lapply(lp_horizons, function(lh) {
  d <- test_q[is.finite(get(lh$col)) & is.finite(mid_ord)]
  d[, `:=`(
    y_h = get(lh$col) - mid_ord,
    dp_mod = p_kb - mid_ord,
    mom = fifelse(is.finite(mid_m2), mid_ord - mid_m2, 0.0)
  )]
  fit <- stats::lm(y_h ~ dp_mod + mom, data = d)
  beta_hat <- unname(stats::coef(fit)["dp_mod"])
  # Exact algebraic game-date block bootstrap via per-date 3x3 sufficient statistics (X'X, X'y)
  set.seed(2026450L + lh$h)
  udays <- unique(d$game_date)
  nd <- length(udays)
  x1 <- d$dp_mod; x2 <- d$mom; yy <- d$y_h
  g_idx <- match(d$game_date, udays)
  # Per-day sums of 1, x1, x2, x1^2, x1*x2, x2^2, y, x1*y, x2*y
  S <- rowsum(cbind(1.0, x1, x2, x1*x1, x1*x2, x2*x2, yy, x1*yy, x2*yy), g_idx, reorder = TRUE)
  boots <- numeric(N_BOOT)
  for (b in seq_len(N_BOOT)) {
    w <- tabulate(sample.int(nd, nd, replace = TRUE), nbins = nd)
    v <- as.numeric(crossprod(w, S))
    XtX <- matrix(c(v[1], v[2], v[3], v[2], v[4], v[5], v[3], v[5], v[6]), 3L, 3L)
    Xty <- c(v[7], v[8], v[9])
    boots[b] <- tryCatch(solve(XtX, Xty)[2L], error = function(e) NA_real_)
  }
  qs <- stats::quantile(boots, c(0.025, 0.975), names = FALSE, na.rm = TRUE)
  data.table(
    horizon_min = lh$h,
    n_obs = nrow(d),
    beta_impulse = beta_hat,
    beta_ci_lo = qs[1L],
    beta_ci_hi = qs[2L],
    med_spread_c = 100.0 * median(d$spread_ord, na.rm = TRUE)
  )
}))
print(lp_res)

# 5. Real-Tape 1-Minute Causal Execution Audit (L1-L4, STRICT & TOUCH)
cat("-> [5/5] Running real-tape causal execution audit (L1-L4, STRICT & TOUCH)...\n")
run_exec_audit <- function(dt_in, label_split) {
  d <- copy(dt_in)
  d[, `:=`(
    edge_yes = p_kb - mid_ord,
    edge_no  = (1 - p_kb) - (1 - mid_ord)
  )]
  d[, `:=`(
    side = fifelse(edge_yes >= 0, "YES", "NO"),
    abs_edge = abs(edge_yes)
  )]
  d <- d[abs_edge >= 0.03] # Pre-registered P2 >= 3.0c edge
  if (nrow(d) == 0L) return(data.table())

  lims <- mlbr::kalshi_passive_limits(d$bid_ord, d$ask_ord, d$side)
  d <- cbind(d, as.data.table(lims))

  # Benchmark closing quote for CLV: 20m forward mid if available, else settlement
  d[, close_mid_ref := fifelse(is.finite(mid_close20), mid_close20, settle_val)]

  tiers <- list(
    list(name = 'L1_Maker_Bid',       col = 'l1', yes_col = 's1_yes_c', is_taker = FALSE),
    list(name = 'L2_Maker_Mid',       col = 'l2', yes_col = 's2_yes_c', is_taker = FALSE),
    list(name = 'L3_Maker_Improve1c', col = 'l3', yes_col = 's3_yes_c', is_taker = FALSE),
    list(name = 'L4_Taker_Ask',       col = 'l4', yes_col = NULL,       is_taker = TRUE)
  )

  out_rows <- list()
  for (tr in tiers) {
    lim_p <- d[[tr$col]]
    for (reg in c('STRICT', 'TOUCH')) {
      if (tr$is_taker) {
        if (reg == 'TOUCH') next
        filled <- rep(TRUE, nrow(d))
        reg_lbl <- 'TAKER'
      } else {
        yes_eq <- d[[tr$yes_col]] / 100.0
        if (reg == 'STRICT') {
          fill_yes <- (is.finite(d$min_trd_20m) & d$min_trd_20m < (yes_eq - 1e-9)) |
                      (is.finite(d$min_ask_20m) & d$min_ask_20m < (yes_eq - 1e-9))
          fill_no  <- (is.finite(d$max_trd_20m) & d$max_trd_20m > (yes_eq + 1e-9)) |
                      (is.finite(d$max_bid_20m) & d$max_bid_20m > (yes_eq + 1e-9))
        } else {
          fill_yes <- (is.finite(d$min_trd_20m) & d$min_trd_20m <= (yes_eq + 1e-9)) |
                      (is.finite(d$min_ask_20m) & d$min_ask_20m <= (yes_eq + 1e-9))
          fill_no  <- (is.finite(d$max_trd_20m) & d$max_trd_20m >= (yes_eq - 1e-9)) |
                      (is.finite(d$max_bid_20m) & d$max_bid_20m >= (yes_eq - 1e-9))
        }
        filled <- fifelse(d$side == 'YES', fill_yes, fill_no)
        reg_lbl <- reg
      }

      cs <- mlbr::kalshi_clv_summary(
        side        = d$side,
        limit_price = lim_p,
        q_entry     = d$mid_ord,
        q_close     = d$close_mid_ref,
        settle_val  = d$settle_val,
        game_date   = d$game_date,
        filled      = filled,
        is_taker    = tr$is_taker,
        n_boot      = N_BOOT,
        seed        = 202645L
      )
      out_rows[[length(out_rows) + 1L]] <- data.table(
        split = label_split,
        tier = tr$name,
        regime = reg_lbl,
        n_orders = cs$n_orders,
        n_filled = cs$n_filled,
        fill_rate_pct = cs$fill_rate_pct,
        notional_roi_pct = cs$roi_notional_pct,
        filled_roi_pct = cs$roi_filled_pct,
        filled_roi_lo_pct = cs$roi_filled_lo_pct,
        filled_roi_hi_pct = cs$roi_filled_hi_pct,
        filled_clv_c = cs$clv_filled_c,
        filled_clv_lo_c = cs$clv_filled_lo_c,
        filled_clv_hi_c = cs$clv_filled_hi_c,
        unfilled_clv_c = cs$clv_unfilled_c,
        adv_sel_gap_c = cs$as_gap_mid_c,
        ev_per_order_c = cs$ev_per_order_c
      )
    }
  }
  rbindlist(out_rows)
}

exec_dev  <- run_exec_audit(live_q[split == "development"], "development")
exec_test <- run_exec_audit(live_q[split == "test"],        "test")
exec_all  <- rbindlist(list(exec_dev, exec_test))
print(exec_test[, .(tier, regime, n_orders, n_filled, fill_rate_pct = round(fill_rate_pct, 1),
                    notional_roi_pct = round(notional_roi_pct, 2),
                    filled_roi_pct = round(filled_roi_pct, 2),
                    ci_lo = round(filled_roi_lo_pct, 2), ci_hi = round(filled_roi_hi_pct, 2),
                    clv_c = round(filled_clv_c, 2), adv_gap_c = round(adv_sel_gap_c, 2))])

# Gate Evaluation per SPEC-45
lp5 <- lp_res[horizon_min == 5L]
ac1 <- isTRUE(b_kb_vs_base["est"] <= -2.0 && b_kb_vs_base["hi"] < 0.0 && lp5$beta_impulse > 0.0)
strict_rows <- exec_test[regime %in% c("STRICT", "TAKER") & n_filled >= 150L]
ac2 <- any(strict_rows$filled_clv_c >= 0.5 & strict_rows$filled_clv_lo_c > 0.0, na.rm = TRUE)
ac3 <- any(strict_rows$filled_clv_c >= 0.5 & strict_rows$filled_clv_lo_c > 0.0 &
           strict_rows$filled_roi_pct >= 2.0 & strict_rows$filled_roi_lo_pct > 0.0, na.rm = TRUE)
decision <- if (ac1 && ac2 && ac3) "PROMOTED" else "REJECTED"
cat(sprintf("\n=== SPEC-45 GATE VERDICT: AC1=%s | AC2=%s | AC3=%s => %s ===\n",
            ac1, ac2, ac3, decision))

if (!is_smoke) {
  # Save Aggregate-Only Gold Parquets (ADR-021 compliant: zero raw prices or tickers)
  arrow::write_parquet(exec_all, file.path(proc_dir, "kalshi_2026_live_ingame_kprop_audit.parquet"))
  arrow::write_parquet(lp_res,   file.path(proc_dir, "kalshi_2026_live_ingame_local_projections.parquet"))

  # Figure 1: Jorda Local Projection Impulse Response Curve (arxiv_2609_06739)
  p1 <- ggplot(lp_res, aes(x = horizon_min, y = beta_impulse)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.6) +
    geom_ribbon(aes(ymin = beta_ci_lo, ymax = beta_ci_hi), fill = "#38bdf8", alpha = 0.22) +
    geom_line(color = "#38bdf8", linewidth = 1.2) +
    geom_point(color = "#f43f5e", size = 3.2) +
    scale_x_continuous(breaks = c(1, 2, 3, 5, 10)) +
    labs(
      title = "EXP-045: Live KXMLBKS Repricing Impulse Response (Jorda Local Projections)",
      subtitle = sprintf("Locked 2026 Test (n=%d checkpoints, med spread=%.1fc) | dLL(KB - Base)=%+.1f bps [%+.1f, %+.1f]",
                         lp5$n_obs, lp5$med_spread_c,
                         b_kb_vs_base["est"], b_kb_vs_base["lo"], b_kb_vs_base["hi"]),
      x = "Post-Checkpoint Horizon h (Minutes after ts_order = ts_chk + 60s)",
      y = "Impulse Response Beta_h (Market Mid Move per 1.0 Model-Market Gap)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.background = element_rect(fill = "#0b0f19", color = NA),
      panel.background = element_rect(fill = "#111827", color = NA),
      panel.grid.major = element_line(color = "#1f2937"),
      panel.grid.minor = element_blank(),
      text = element_text(color = "#e5e7eb"),
      axis.text = element_text(color = "#cbd5e1"),
      plot.title = element_text(face = "bold", color = "#f8fafc")
    )
  ly1 <- plotly::plot_ly(lp_res, x = ~horizon_min) |>
    plotly::add_ribbons(ymin = ~beta_ci_lo, ymax = ~beta_ci_hi, name = "95% CI",
                        fillcolor = "rgba(56,189,248,0.22)", line = list(color = "transparent")) |>
    plotly::add_trace(y = ~beta_impulse, type = "scatter", mode = "lines+markers", name = "Beta_h",
                      line = list(color = "#38bdf8", width = 3), marker = list(color = "#f43f5e", size = 9)) |>
    plotly::layout(title = "EXP-045: Live KXMLBKS Repricing Impulse Response (Jorda Local Projections)",
                   xaxis = list(title = "Post-Checkpoint Horizon h (Minutes)"),
                   yaxis = list(title = "Impulse Response Beta_h"),
                   paper_bgcolor = "#0b0f19", plot_bgcolor = "#111827", font = list(color = "#e5e7eb"))
  save_4asset_figure(p1, ly1, lp_res, "fig45_live_kprop_repricing_impulse", assets_dir)

  # Figure 2: Live Tape Execution Net ROI & Adverse-Selection Gap (STRICT & TOUCH)
  plot_exec <- exec_test[, .(tier, regime, filled_roi_pct, filled_roi_lo_pct, filled_roi_hi_pct,
                             filled_clv_c, adv_sel_gap_c, n_filled)]
  p2 <- ggplot(plot_exec, aes(x = tier, y = filled_roi_pct, fill = regime)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.6) +
    geom_hline(yintercept = 2.0, linetype = "dotted", color = "#10b981", linewidth = 0.7) +
    geom_col(position = position_dodge(width = 0.75), width = 0.65, alpha = 0.88) +
    geom_errorbar(aes(ymin = filled_roi_lo_pct, ymax = filled_roi_hi_pct),
                  position = position_dodge(width = 0.75), width = 0.22, color = "#f8fafc", linewidth = 0.6) +
    scale_fill_manual(values = c("STRICT" = "#f43f5e", "TOUCH" = "#38bdf8", "TAKER" = "#f59e0b")) +
    labs(
      title = "EXP-045: Live In-Game KXMLBKS Real-Tape Net ROI (Locked 2026 Test)",
      subtitle = "ts_order = ts_chk + 60s | 20m Fill Window | P2 Edge >= 3c | 95% Game-Date Block-Bootstrap CI",
      x = "Execution Tier",
      y = "Filled Net ROI (%) After Exact Kalshi Fees",
      fill = "Fill Regime"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.background = element_rect(fill = "#0b0f19", color = NA),
      panel.background = element_rect(fill = "#111827", color = NA),
      panel.grid.major = element_line(color = "#1f2937"),
      panel.grid.minor = element_blank(),
      text = element_text(color = "#e5e7eb"),
      axis.text = element_text(color = "#cbd5e1"),
      plot.title = element_text(face = "bold", color = "#f8fafc"),
      legend.position = "top"
    )
  ly2 <- plotly::plot_ly(plot_exec, x = ~tier, y = ~filled_roi_pct, color = ~regime,
                         colors = c("STRICT" = "#f43f5e", "TOUCH" = "#38bdf8", "TAKER" = "#f59e0b"),
                         type = "bar",
                         error_y = list(type = "data", symmetric = FALSE,
                                        array = ~(filled_roi_hi_pct - filled_roi_pct),
                                        arrayminus = ~(filled_roi_pct - filled_roi_lo_pct),
                                        color = "#f8fafc")) |>
    plotly::layout(barmode = "group",
                   title = "EXP-045: Live In-Game KXMLBKS Real-Tape Net ROI (Locked 2026 Test)",
                   xaxis = list(title = "Execution Tier"),
                   yaxis = list(title = "Filled Net ROI (%) After Exact Kalshi Fees"),
                   paper_bgcolor = "#0b0f19", plot_bgcolor = "#111827", font = list(color = "#e5e7eb"))
  save_4asset_figure(p2, ly2, plot_exec, "fig45_live_kprop_tape_execution_roi", assets_dir)

  # Log EXP-045 to Experiment Ledger
  best_strict <- strict_rows[which.max(filled_roi_pct)]
  mlbr::lake_log_experiment(
    id = "EXP-045",
    title = "Live In-Game KXMLBKS (6c-11c Spread) Pitch-Telemetry, Continuous Fatigue & Local-Projection Repricing Audit",
    tier = 5L,
    status = decision,
    summary = sprintf("Strict post-event (ts_entry >= ts_chk + 60s) live KXMLBKS audit on 2026 Test: dLL(KB-Base)=%+.2fbps [%+.2f,%+.2f]; dLL(KB-Mkt)=%+.2fbps; LP beta_5m=%+.3f; best STRICT/TAKER ROI=%+.2f%% (CLV=%+.2fc, n=%d)",
                      b_kb_vs_base["est"], b_kb_vs_base["lo"], b_kb_vs_base["hi"], b_kb_vs_mkt["est"],
                      lp5$beta_impulse,
                      if (nrow(best_strict) > 0L) best_strict$filled_roi_pct else NA_real_,
                      if (nrow(best_strict) > 0L) best_strict$filled_clv_c else NA_real_,
                      if (nrow(best_strict) > 0L) best_strict$n_filled else 0L),
    metrics = list(
      test_ll_market = mean(ll_mkt),
      test_ll_live_base = mean(ll_base),
      test_ll_live_kb = mean(ll_kb),
      dll_kb_vs_base_bps = unname(b_kb_vs_base["est"]),
      dll_kb_vs_mkt_bps = unname(b_kb_vs_mkt["est"]),
      lp_beta_5m = lp5$beta_impulse,
      best_strict_roi_pct = if (nrow(best_strict) > 0L) best_strict$filled_roi_pct else NA_real_,
      best_strict_clv_c = if (nrow(best_strict) > 0L) best_strict$filled_clv_c else NA_real_
    ),
    features = c("mu_so", "k_so_far", "pitches_so_far", "inning", "bf_so_far", "is_tto2p",
                 "bb_so_far", "runs_allowed_so_far", "csw_rate_so_far", "dv_ff", "dspin_ff", "dext_ff", "drel_drift"),
    artifacts = list(
      spec = "specs/45_kalshi_live_ingame_kprop_telemetry_2026.md",
      adr = "ADR-043",
      gold_exec = "data/processed/kalshi_2026_live_ingame_kprop_audit.parquet",
      gold_lp = "data/processed/kalshi_2026_live_ingame_local_projections.parquet",
      fig1 = "site/assets/fig45_live_kprop_repricing_impulse.png",
      fig2 = "site/assets/fig45_live_kprop_tape_execution_roi.png"
    ),
    sync_manifest = FALSE,
    lake = lake
  )
  cat("   Saved Gold Parquets, 2 4-asset figures, and logged EXP-045 to experiment_ledger.parquet\n")
}
cat(sprintf("=== EXP-045 COMPLETE in %.1fs ===\n", proc.time()[["elapsed"]] - t0_run))
