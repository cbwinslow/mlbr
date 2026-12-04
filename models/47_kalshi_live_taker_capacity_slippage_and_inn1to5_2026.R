#!/usr/bin/env Rscript
# ==============================================================================
# EXP-047: Live In-Game KXMLBKS Innings 1-5 Hook-Hazard Survival, Cross-Fitted
#          Stacking, 3-Day Bullpen Workload, Deduplicated 1-Strike Capacity &
#          Taker Slippage Stress Audit (2026 Real Tape)
# Spec: specs/47_kalshi_live_taker_capacity_slippage_and_inn1to5_2026.md (ADR-045)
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

boot_date_mean <- function(dates, val_vec, n_boot = 1500L, seed = 202647L) {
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

boot_date_roi <- function(dates, pnl_vec, cost_vec, n_boot = 1500L, seed = 202647L) {
  ok <- !is.na(dates) & is.finite(pnl_vec) & is.finite(cost_vec) & cost_vec > 0
  dates <- dates[ok]; pnl_vec <- pnl_vec[ok]; cost_vec <- cost_vec[ok]
  if (length(pnl_vec) == 0L) return(c(est = NA_real_, lo = NA_real_, hi = NA_real_))
  set.seed(seed)
  dt <- data.table(day = dates, p = pnl_vec, c = cost_vec)
  by_d <- dt[, .(sp = sum(p), sc = sum(c)), by = day]
  nd <- nrow(by_d)
  if (nd < 5L) return(c(est = sum(pnl_vec) / sum(cost_vec), lo = NA_real_, hi = NA_real_))
  idx <- matrix(sample.int(nd, nd * n_boot, replace = TRUE), nrow = nd, ncol = n_boot)
  boots <- colSums(matrix(by_d$sp[idx], nrow = nd)) / colSums(matrix(by_d$sc[idx], nrow = nd))
  qs <- stats::quantile(boots, c(0.025, 0.975), names = FALSE, na.rm = TRUE)
  c(est = sum(by_d$sp) / sum(by_d$sc), lo = qs[1L], hi = qs[2L])
}

save_4asset_figure <- function(p_gg, p_ly, df_data, base_name, assets_dir) {
  dir.create(assets_dir, recursive = TRUE, showWarnings = FALSE)
  ggplot2::ggsave(file.path(assets_dir, paste0(base_name, ".png")), p_gg,
                  width = 10, height = 6, dpi = 300, bg = "#0b0f19")
  saveRDS(p_gg, file.path(assets_dir, paste0(base_name, ".rds")), compress = "xz")
  arrow::write_parquet(df_data, file.path(assets_dir, paste0(base_name, ".parquet")))
  htmlwidgets::saveWidget(p_ly, file.path(assets_dir, paste0(base_name, ".html")),
                          selfcontained = TRUE)
  unlink(file.path(assets_dir, paste0(base_name, "_files")), recursive = TRUE)
}

cat(sprintf("=== EXP-047: Live KXMLBKS Innings 1-5 Survival, Bullpen Workload & Slippage Audit (%s) ===\n",
            if (is_smoke) "SMOKE" else "FULL"))

lake       <- mlbr::default_lake()
proc_dir   <- file.path(lake, "data/processed")
gold_dir   <- file.path(lake, "data/gold")
assets_dir <- file.path(lake, "site/assets")
live_dir   <- file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps/season=2026")
sched_path <- file.path(lake, "data/raw/mlbmeta/schedule-2026.parquet")
candle_dir <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS")
hist_dir   <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_market")
dir.create(gold_dir, recursive = TRUE, showWarnings = FALSE)

con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
q <- function(sql) DBI::dbGetQuery(con, sql)

# 1. Build Innings 1-5 Causal Checkpoints + Strict PIT 3-Day/7-Day Bullpen Workload
cat("-> [1/5] Building Innings 1-5 biomech checkpoints & strict PIT bullpen workload...\n")
kp26 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_kprop_preds_2026.parquet")))
kp26[, `:=`(game_pk = as.integer(game_pk), sp_mlbam = as.integer(sp_mlbam), game_date = as.Date(game_date))]
kp26 <- unique(kp26[, .(game_pk, game_date, sp_mlbam, mu_so, theta_2024, dyn_csw, dyn_k, dyn_bf)],
               by = c("game_pk", "sp_mlbam"))

raw_p <- arrow::open_dataset(live_dir) |> dplyr::collect()
sched26 <- arrow::read_parquet(sched_path)

bp_feat <- as.data.table(mlbr::bullpen_workload_features(pitches_df = raw_p, schedule_df = sched26))
sp_chk <- as.data.table(mlbr::pitch_biomech_fatigue_features(
  pitches_df = raw_p,
  sp_keys_df = kp26[, .(game_pk, sp_mlbam)],
  innings = 1:5,
  min_prior_pitches = 10L
))
sp_chk <- merge(sp_chk, kp26[, .(game_pk, sp_mlbam, mu_so, theta_2024, dyn_csw, dyn_k, dyn_bf)],
                by = c("game_pk", "sp_mlbam"), all.x = TRUE)
sp_chk[, half_inning := tolower(as.character(half_inning))]
sp_chk <- merge(sp_chk, bp_feat[, .(game_pk, half_inning, bp_pitches_3d, bp_pitches_7d, bp_apps_3d, bp_heavy_apps_3d)],
                by = c("game_pk", "half_inning"), all.x = TRUE)
sp_chk[is.na(bp_pitches_3d), `:=`(bp_pitches_3d = 0, bp_pitches_7d = 0, bp_apps_3d = 0, bp_heavy_apps_3d = 0)]
sp_chk <- sp_chk[is.finite(mu_so) & is.finite(ts_chk)]
sp_chk[, split := ifelse(game_date < as.Date("2026-07-01"), "development", "test")]
sp_chk[, csw_rate_so_far := ifelse(pitches_so_far > 0, csw_so_far / pitches_so_far, 0.290)]

cat(sprintf("   Checkpoints (I=1:5): %d total (Dev=%d, Test=%d) | Hook rate by inning:\n",
            nrow(sp_chk), sum(sp_chk$split == "development"), sum(sp_chk$split == "test")))
print(sp_chk[, .(n = .N, hook_pct = round(100 * mean(hooked_before_next), 2),
                 mean_rem_bf = round(mean(rem_bf), 2), mean_bp3d = round(mean(bp_pitches_3d), 1)),
             by = inning][order(inning)])

# 2. Strict 5-Fold Date-Blocked OOF CV on Dev + Full-Dev Cross-Fitted Model on Locked Test
cat("-> [2/5] Running 5-fold date-blocked OOF CV on Dev and cross-fitted fit for Locked Test...\n")
dev_sp  <- sp_chk[split == "development"]
test_sp <- sp_chk[split == "test"]

u_dev_dates <- sort(unique(dev_sp$game_date))
K_DEV <- 5L
fold_map <- ceiling(seq_along(u_dev_dates) * K_DEV / length(u_dev_dates))
dev_sp[, cv_fold := fold_map[match(game_date, u_dev_dates)]]

dev_sp[, `:=`(
  mu_rem_base = NA_real_, theta_base = NA_real_,
  mu_rem_kb1  = NA_real_, theta_kb1  = NA_real_,
  p_hook_next = NA_real_, e_rem_bf   = NA_real_,
  csw_post    = NA_real_, k_post     = NA_real_,
  mu_rem_v2   = NA_real_, theta_v2   = NA_real_
)]

for (k in seq_len(K_DEV)) {
  tr_k <- dev_sp[cv_fold != k]
  va_k <- dev_sp[cv_fold == k]
  idx_va <- which(dev_sp$cv_fold == k)

  fb_k <- MASS::glm.nb(k_rem ~ log(pmax(mu_so, 0.5)) + k_so_far + pitches_so_far + factor(inning), data = tr_k)
  fk_k <- MASS::glm.nb(
    k_rem ~ log(pmax(mu_so, 0.5)) + k_so_far + pitches_so_far + factor(inning) +
      bf_so_far + is_tto2p + bb_so_far + runs_allowed_so_far +
      pitches_so_far:inning + csw_rate_so_far + dv_ff + dspin_ff + dext_ff + drel_drift,
    data = tr_k
  )
  sv_k <- mlbr::fit_live_hook_survival(train_df = tr_k, newdata = va_k, m_csw = 40.0, m_k = 20.0,
                                       cross_fit = TRUE, n_folds = 4L)
  dev_sp[idx_va, `:=`(
    mu_rem_base = pmax(as.numeric(predict(fb_k, newdata = va_k, type = "response")), 1e-4),
    theta_base  = fb_k$theta,
    mu_rem_kb1  = pmax(as.numeric(predict(fk_k, newdata = va_k, type = "response")), 1e-4),
    theta_kb1   = fk_k$theta,
    p_hook_next = sv_k$predictions$p_hook_next,
    e_rem_bf    = sv_k$predictions$e_rem_bf,
    csw_post    = sv_k$predictions$csw_post,
    k_post      = sv_k$predictions$k_post,
    mu_rem_v2   = sv_k$predictions$mu_rem,
    theta_v2    = sv_k$predictions$theta_rem
  )]
}

# Full Dev fit (cross_fit = TRUE) scored strictly out-of-sample on Locked Test
fit_base_full <- MASS::glm.nb(k_rem ~ log(pmax(mu_so, 0.5)) + k_so_far + pitches_so_far + factor(inning), data = dev_sp)
fit_kb1_full <- MASS::glm.nb(
  k_rem ~ log(pmax(mu_so, 0.5)) + k_so_far + pitches_so_far + factor(inning) +
    bf_so_far + is_tto2p + bb_so_far + runs_allowed_so_far +
    pitches_so_far:inning + csw_rate_so_far + dv_ff + dspin_ff + dext_ff + drel_drift,
  data = dev_sp
)
surv_full <- mlbr::fit_live_hook_survival(train_df = dev_sp, newdata = test_sp, m_csw = 40.0, m_k = 20.0,
                                          cross_fit = TRUE, n_folds = 5L)

test_sp[, `:=`(
  mu_rem_base = pmax(as.numeric(predict(fit_base_full, newdata = test_sp, type = "response")), 1e-4),
  theta_base  = fit_base_full$theta,
  mu_rem_kb1  = pmax(as.numeric(predict(fit_kb1_full,  newdata = test_sp, type = "response")), 1e-4),
  theta_kb1   = fit_kb1_full$theta,
  p_hook_next = surv_full$predictions$p_hook_next,
  e_rem_bf    = surv_full$predictions$e_rem_bf,
  csw_post    = surv_full$predictions$csw_post,
  k_post      = surv_full$predictions$k_post,
  mu_rem_v2   = surv_full$predictions$mu_rem,
  theta_v2    = surv_full$predictions$theta_rem
)]

# Verify bullpen coefficient & Hook-Hazard BSS by inning
bp_coef <- summary(surv_full$fit_hook)$coefficients
cat("   Stage-1a Hook-Hazard bullpen coefficients (Dev full fit):\n")
print(bp_coef[intersect(rownames(bp_coef), c("bp_pitches_3d", "bp_pitches_7d")), , drop = FALSE])

inn_base_rates <- dev_sp[, .(inn_base_hook = mean(hooked_before_next), inn_base_bf = mean(rem_bf)), by = inning]
tst_h <- merge(test_sp, inn_base_rates, by = "inning", all.x = TRUE)
brier_hook_inn_base <- mean((tst_h$hooked_before_next - tst_h$inn_base_hook)^2)
brier_hook_mod      <- mean((tst_h$hooked_before_next - tst_h$p_hook_next)^2)
bss_hook_inn1to5    <- 1.0 - brier_hook_mod / brier_hook_inn_base
rmse_bf_base <- sqrt(mean((tst_h$rem_bf - tst_h$inn_base_bf)^2))
rmse_bf_mod  <- sqrt(mean((tst_h$rem_bf - tst_h$e_rem_bf)^2))
cat(sprintf("   Locked Test I=1:5 Hook-Hazard BSS (vs inning base rate) = %.4f (Brier %.4f vs %.4f) | rem_bf RMSE %.2f vs %.2f\n",
            bss_hook_inn1to5, brier_hook_mod, brier_hook_inn_base, rmse_bf_mod, rmse_bf_base))

sp_all <- rbind(dev_sp[, !("cv_fold"), with = FALSE], test_sp)

# 3. Match KXMLBKS Contracts & Strictly Post-Event 1-Minute Candles (+ Volume Confirmation)
cat("-> [3/5] Matching KXMLBKS contracts and extracting strictly post-event live quotes...\n")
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

panel <- merge(ks, sp_all, by = c("game_pk", "sp_mlbam"), allow.cartesian = TRUE)
panel[, req_rem := strike_int + 1L - k_so_far]
panel <- panel[req_rem >= 1L]
panel[, `:=`(
  p_base = pnbinom(req_rem - 1L, size = theta_base, mu = mu_rem_base, lower.tail = FALSE),
  p_kb1  = pnbinom(req_rem - 1L, size = theta_kb1,  mu = mu_rem_kb1,  lower.tail = FALSE),
  p_v2   = pnbinom(req_rem - 1L, size = theta_v2,   mu = mu_rem_v2,   lower.tail = FALSE)
)]
if (is_smoke) {
  panel <- rbind(panel[split == "development"][seq_len(min(.N, 5000L))],
                 panel[split == "test"][seq_len(min(.N, 8000L))])
}
panel[, row_id := .I]
duckdb::duckdb_register(con, "live_p47_reg",
                        panel[, .(row_id, ticker, ts_chk = as.integer(floor(ts_chk)))],
                        overwrite = TRUE)

quotes <- as.data.table(q(sprintf("
  WITH raw_c AS (
    SELECT p.row_id, p.ts_chk, CAST(c.ts AS BIGINT) AS ts,
           TRY_CAST(coalesce(nullif(c.yes_bid_close_dollars, ''), c.yes_bid_close) AS DOUBLE) AS yb,
           TRY_CAST(coalesce(nullif(c.yes_ask_close_dollars, ''), c.yes_ask_close) AS DOUBLE) AS ya,
           COALESCE(TRY_CAST(c.volume AS DOUBLE), 0.0) AS vol
    FROM read_parquet('%s/*.parquet') c
    JOIN live_p47_reg p ON c.ticker = p.ticker
    WHERE CAST(c.ts AS BIGINT) BETWEEN p.ts_chk - 1200 AND p.ts_chk + 180
  ),
  entry_q AS (
    SELECT row_id, MIN(ts) AS ts_entry,
           arg_min(yb, ts) AS yb_entry,
           arg_min(ya, ts) AS ya_entry,
           arg_min(vol, ts) AS vol_entry
    FROM raw_c
    WHERE ts BETWEEN ts_chk + 60 AND ts_chk + 180
      AND yb IS NOT NULL AND ya IS NOT NULL AND ya >= yb
    GROUP BY row_id
  ),
  vol_20 AS (
    SELECT row_id, SUM(vol) AS vol_20m
    FROM raw_c
    WHERE ts BETWEEN ts_chk - 1200 AND ts_chk
    GROUP BY row_id
  )
  SELECT e.row_id, e.ts_entry, e.yb_entry, e.ya_entry, e.vol_entry,
         COALESCE(v.vol_20m, 0.0) AS vol_20m
  FROM entry_q e
  LEFT JOIN vol_20 v ON v.row_id = e.row_id
", candle_dir)))

dat <- merge(panel, quotes, by = "row_id", all = FALSE)
dat <- dat[is.finite(yb_entry) & is.finite(ya_entry) &
           yb_entry > 0.02 & ya_entry < 0.98 &
           (ya_entry - yb_entry) >= 0.0 & (ya_entry - yb_entry) <= 0.15]
dat[, `:=`(
  mid_entry = 0.5 * (yb_entry + ya_entry),
  spread    = ya_entry - yb_entry,
  edge_v2   = p_v2 - 0.5 * (yb_entry + ya_entry),
  abs_edge  = abs(p_v2 - 0.5 * (yb_entry + ya_entry)),
  side      = ifelse(p_v2 >= 0.5 * (yb_entry + ya_entry), "YES", "NO"),
  ll_base   = logloss_vec(settle_val, p_base),
  ll_kb1    = logloss_vec(settle_val, p_kb1),
  ll_v2     = logloss_vec(settle_val, p_v2),
  ll_mkt    = logloss_vec(settle_val, 0.5 * (yb_entry + ya_entry))
)]
cat(sprintf("   Active post-event live quotes (I=1:5): %d total (Dev=%d, Test=%d) | med spread=%.3f | vol_20m>0=%.1f%% | vol_entry>0=%.1f%%\n",
            nrow(dat), sum(dat$split == "development"), sum(dat$split == "test"),
            median(dat$spread), 100 * mean(dat$vol_20m > 0), 100 * mean(dat$vol_entry > 0)))

# 4. Model Calibration & Hook-Hazard Skill Summary (I=1:5, I=1:3, I=4:5)
cat("-> [4/5] Evaluating OOS model calibration skill and deduplicated taker slippage stress...\n")
skill_rows <- list()
for (sp_nm in c("development", "test")) {
  for (inn_lbl in c("I=1:5", "I=1:3", "I=4:5")) {
    sub <- if (inn_lbl == "I=1:5") dat[split == sp_nm] else if (inn_lbl == "I=1:3") dat[split == sp_nm & inning <= 3L] else dat[split == sp_nm & inning >= 4L]
    if (nrow(sub) < 20L) next
    d_base <- boot_date_mean(sub$game_date, (sub$ll_v2 - sub$ll_base) * 1e4, N_BOOT)
    d_kb1  <- boot_date_mean(sub$game_date, (sub$ll_v2 - sub$ll_kb1)  * 1e4, N_BOOT)
    d_mkt  <- boot_date_mean(sub$game_date, (sub$ll_v2 - sub$ll_mkt)  * 1e4, N_BOOT)
    sub_h  <- if (inn_lbl == "I=1:5") sp_all[split == sp_nm] else if (inn_lbl == "I=1:3") sp_all[split == sp_nm & inning <= 3L] else sp_all[split == sp_nm & inning >= 4L]
    sub_h  <- merge(sub_h, inn_base_rates, by = "inning", all.x = TRUE)
    bss_h  <- 1.0 - mean((sub_h$hooked_before_next - sub_h$p_hook_next)^2) / mean((sub_h$hooked_before_next - sub_h$inn_base_hook)^2)
    skill_rows[[length(skill_rows) + 1L]] <- data.table(
      split = sp_nm, inning_bucket = inn_lbl,
      n_checkpoints = nrow(sub_h), hook_rate_pct = 100 * mean(sub_h$hooked_before_next),
      hook_bss = bss_h,
      rem_bf_rmse = sqrt(mean((sub_h$rem_bf - sub_h$e_rem_bf)^2)),
      n_quotes = nrow(sub),
      ll_base = mean(sub$ll_base), ll_kb1 = mean(sub$ll_kb1),
      ll_v2 = mean(sub$ll_v2), ll_mkt = mean(sub$ll_mkt),
      d_v2_vs_base_bps = d_base[["est"]], d_v2_vs_base_lo = d_base[["lo"]], d_v2_vs_base_hi = d_base[["hi"]],
      d_v2_vs_kb1_bps  = d_kb1[["est"]],  d_v2_vs_kb1_lo  = d_kb1[["lo"]],  d_v2_vs_kb1_hi  = d_kb1[["hi"]],
      d_v2_vs_mkt_bps  = d_mkt[["est"]],  d_v2_vs_mkt_lo  = d_mkt[["lo"]],  d_v2_vs_mkt_hi  = d_mkt[["hi"]]
    )
  }
}
skill_dt <- rbindlist(skill_rows)
print(skill_dt[, .(split, inning_bucket, hook_rate_pct = round(hook_rate_pct, 2),
                   hook_bss = round(hook_bss, 4), ll_v2 = round(ll_v2, 4),
                   d_base_bps = round(d_v2_vs_base_bps, 2), d_base_hi = round(d_v2_vs_base_hi, 2),
                   d_kb1_bps = round(d_v2_vs_kb1_bps, 2))])

# Taker execution evaluation helper (exact 7% Kalshi taker fee + adverse slippage)
eval_taker <- function(df_in, strat_name, split_lbl, inn_lbl, dedup_lbl, liq_lbl, slip_cents) {
  if (nrow(df_in) < 10L) return(NULL)
  slip <- slip_cents / 100.0
  ask_base <- ifelse(df_in$side == "YES", df_in$ya_entry, 1.0 - df_in$yb_entry)
  p_eff    <- pmin(ask_base + slip, 0.99)
  fee      <- ceiling(0.5 * 0.07 * p_eff * (1.0 - p_eff) * 100.0) / 100.0
  cost     <- p_eff + fee
  win      <- ifelse(df_in$side == "YES", df_in$settle_val, 1.0 - df_in$settle_val)
  pnl      <- win - cost
  b <- boot_date_roi(df_in$game_date, pnl, cost, N_BOOT)
  data.table(
    split = split_lbl, strategy = strat_name, inning_bucket = inn_lbl,
    dedup_mode = dedup_lbl, liquidity_tier = liq_lbl, slippage_cents = slip_cents,
    n_trades = nrow(df_in),
    n_checkpoints = uniqueN(df_in[, .(game_pk, sp_mlbam, inning)]),
    med_spread = median(df_in$spread),
    mean_cost = mean(cost),
    win_rate = mean(win),
    net_roi_pct = 100.0 * b[["est"]],
    ci_lo_pct   = 100.0 * b[["lo"]],
    ci_hi_pct   = 100.0 * b[["hi"]],
    total_pnl_1c = sum(pnl)
  )
}

# Build deduplicated 1 best-edge strike per (game_pk, sp_mlbam, inning) within each strategy
audit_rows <- list()
strat_defs <- list(
  T5_TightSpread_6c = function(d) d[abs_edge >= 0.06 & spread <= 0.06],
  T5_NO_Only        = function(d) d[side == "NO" & abs_edge >= 0.06 & spread <= 0.06],
  T5_YES_Only       = function(d) d[side == "YES" & abs_edge >= 0.06 & spread <= 0.06],
  T3_HighConv_8c    = function(d) d[abs_edge >= 0.08],
  T6_Tight4c_Edge8c = function(d) d[abs_edge >= 0.08 & spread <= 0.04]
)

for (sp_nm in c("development", "test")) {
  base_sp <- dat[split == sp_nm]
  for (st_nm in names(strat_defs)) {
    st_sub <- strat_defs[[st_nm]](base_sp)
    if (nrow(st_sub) < 10L) next
    for (inn_lbl in c("I=1:5", "I=1:3", "I=4:5")) {
      inn_sub <- if (inn_lbl == "I=1:5") st_sub else if (inn_lbl == "I=1:3") st_sub[inning <= 3L] else st_sub[inning >= 4L]
      if (nrow(inn_sub) < 10L) next
      # Deduped 1 best-edge strike per checkpoint
      setorder(inn_sub, game_pk, sp_mlbam, inning, -abs_edge, spread)
      ded_sub <- inn_sub[, .SD[1L], by = .(game_pk, sp_mlbam, inning)]
      modes <- list(dedup_1strike = ded_sub, all_strikes = inn_sub)
      for (m_nm in names(modes)) {
        m_df <- modes[[m_nm]]
        # Full liquidity & slippage sweep on primary I=1:5 deduped; +0c/+1c/+2c on others
        liqs <- if (m_nm == "dedup_1strike" && inn_lbl == "I=1:5") {
          list(all_active = m_df, vol_20m_pos = m_df[vol_20m > 0], vol_entry_pos = m_df[vol_entry > 0])
        } else {
          list(all_active = m_df)
        }
        for (l_nm in names(liqs)) {
          l_df <- liqs[[l_nm]]
          slips <- if (l_nm == "all_active") c(0L, 1L, 2L) else c(0L, 1L)
          for (sl in slips) {
            res <- eval_taker(l_df, st_nm, sp_nm, inn_lbl, m_nm, l_nm, sl)
            if (!is.null(res)) audit_rows[[length(audit_rows) + 1L]] <- res
          }
        }
      }
    }
  }
}
audit_dt <- rbindlist(audit_rows)

cat("\n=== PRIMARY DEDUPLICATED 1-STRIKE T5_TightSpread_6c SUMMARY (I=1:5) ===\n")
print(audit_dt[strategy == "T5_TightSpread_6c" & dedup_mode == "dedup_1strike" & inning_bucket == "I=1:5",
               .(split, liquidity_tier, slip = slippage_cents, n = n_trades,
                 roi = round(net_roi_pct, 2), lo = round(ci_lo_pct, 2), hi = round(ci_hi_pct, 2))])

cat("\n=== INNING BUCKET & SIDE BREAKDOWN (LOCKED TEST, DEDUPED, +0c SLIPPAGE) ===\n")
print(audit_dt[split == "test" & dedup_mode == "dedup_1strike" & liquidity_tier == "all_active" & slippage_cents == 0L,
               .(strategy, inning_bucket, n = n_trades, roi = round(net_roi_pct, 2),
                 lo = round(ci_lo_pct, 2), hi = round(ci_hi_pct, 2))])

# 5. Fractional Kelly Bankroll & Max-Drawdown Simulation (Locked Test, Deduped T5_TightSpread_6c)
cat("-> [5/5] Running Fractional Kelly bankroll & max-drawdown simulation and saving 4-asset figures...\n")
sim_kelly <- function(df_in, frac = 0.25, slip_cents = 0L, cap = 0.02) {
  d <- copy(df_in)
  setorder(d, game_date, ts_entry, game_pk, sp_mlbam, inning)
  slip <- slip_cents / 100.0
  p_mod <- ifelse(d$side == "YES", d$p_v2, 1.0 - d$p_v2)
  ask_b <- ifelse(d$side == "YES", d$ya_entry, 1.0 - d$yb_entry)
  p_eff <- pmin(ask_b + slip, 0.99)
  fee   <- ceiling(0.5 * 0.07 * p_eff * (1.0 - p_eff) * 100.0) / 100.0
  cost  <- pmin(p_eff + fee, 0.995)
  win   <- ifelse(d$side == "YES", d$settle_val, 1.0 - d$settle_val)
  # Binary contract Kelly: f* = (p_mod - cost) / (1 - cost)
  f_star <- pmax((p_mod - cost) / pmax(1.0 - cost, 0.01), 0.0)
  f_bet  <- pmin(frac * f_star, cap)
  # Strictly causal daily-settled bankroll: all trades on game_date sized from start-of-day bankroll
  # (eliminates intra-game / concurrent same-night settlement look-ahead)
  d[, `:=`(f_bet_i = f_bet, roi_i = (win - cost) / cost)]
  u_days <- sort(unique(d$game_date))
  bank <- 1.0
  peak <- 1.0
  cum_n <- 0L
  out_list <- vector("list", length(u_days))
  for (j in seq_along(u_days)) {
    sub_d <- d[game_date == u_days[j]]
    day_ret <- sum(bank * sub_d$f_bet_i * sub_d$roi_i)
    bank <- max(bank + day_ret, 1e-4)
    if (bank > peak) peak <- bank
    cum_n <- cum_n + nrow(sub_d)
    out_list[[j]] <- data.table(
      kelly_frac = frac, slippage_cents = slip_cents,
      game_date = u_days[j], bankroll = bank,
      max_dd_day_pct = 100.0 * (bank - peak) / peak,
      n_trades_cum = cum_n
    )
  }
  rbindlist(out_list)
}

t5_test_ded <- dat[split == "test" & abs_edge >= 0.06 & spread <= 0.06]
setorder(t5_test_ded, game_pk, sp_mlbam, inning, -abs_edge, spread)
t5_test_ded <- t5_test_ded[, .SD[1L], by = .(game_pk, sp_mlbam, inning)]

kelly_dt <- rbindlist(list(
  sim_kelly(t5_test_ded, 0.02, 0L, cap = 0.005),
  sim_kelly(t5_test_ded, 0.05, 0L, cap = 0.01),
  sim_kelly(t5_test_ded, 0.10, 0L, cap = 0.02),
  sim_kelly(t5_test_ded, 0.25, 0L, cap = 0.02),
  sim_kelly(t5_test_ded, 0.02, 1L, cap = 0.005),
  sim_kelly(t5_test_ded, 0.05, 1L, cap = 0.01),
  sim_kelly(t5_test_ded, 0.25, 1L, cap = 0.02)
))

k_summ <- kelly_dt[, .(final_bankroll = bankroll[.N],
                       cum_ret_pct = 100.0 * (bankroll[.N] - 1.0),
                       max_dd_pct = min(max_dd_day_pct)),
                   by = .(kelly_frac, slippage_cents)]
cat("\n=== FRACTIONAL KELLY BANKROLL SUMMARY (LOCKED TEST, DEDUPED T5_TightSpread_6c) ===\n")
print(k_summ)

# Pre-Registered Acceptance Criteria Check (SPEC-47)
ac1_row <- skill_dt[split == "test" & inning_bucket == "I=1:5"]
ac1_pass <- isTRUE(ac1_row$hook_bss > 0.05 && ac1_row$d_v2_vs_base_hi < 0)

t5_t_0c  <- audit_dt[split == "test" & strategy == "T5_TightSpread_6c" & inning_bucket == "I=1:5" &
                       dedup_mode == "dedup_1strike" & liquidity_tier == "all_active" & slippage_cents == 0L]
t5_t_1c  <- audit_dt[split == "test" & strategy == "T5_TightSpread_6c" & inning_bucket == "I=1:5" &
                       dedup_mode == "dedup_1strike" & liquidity_tier == "all_active" & slippage_cents == 1L]
t5_t_vol <- audit_dt[split == "test" & strategy == "T5_TightSpread_6c" & inning_bucket == "I=1:5" &
                       dedup_mode == "dedup_1strike" & liquidity_tier == "vol_20m_pos" & slippage_cents == 0L]
ac2_pass <- isTRUE(nrow(t5_t_0c) == 1L && t5_t_0c$ci_lo_pct > 0 &&
                     nrow(t5_t_1c) == 1L && t5_t_1c$net_roi_pct > 0 &&
                     nrow(t5_t_vol) == 1L && t5_t_vol$net_roi_pct > 0)

t5_d_0c <- audit_dt[split == "development" & strategy == "T5_TightSpread_6c" & inning_bucket == "I=1:5" &
                      dedup_mode == "dedup_1strike" & liquidity_tier == "all_active" & slippage_cents == 0L]
k25_0c  <- k_summ[kelly_frac == 0.25 & slippage_cents == 0L]
ac3_pass <- isTRUE(nrow(t5_d_0c) == 1L && t5_d_0c$net_roi_pct > 0 &&
                     nrow(k25_0c) == 1L && k25_0c$cum_ret_pct > 0 && k25_0c$max_dd_pct > -25.0)

overall_status <- if (ac1_pass && ac2_pass && ac3_pass) "ACCEPTED" else "REJECTED"
cat(sprintf("\n=== SPEC-47 VERDICT: AC1=%s | AC2=%s | AC3=%s => %s ===\n",
            ac1_pass, ac2_pass, ac3_pass, overall_status))

if (!is_smoke) {
  arrow::write_parquet(audit_dt, file.path(gold_dir, "kalshi_2026_live_inn1to5_slippage_audit.parquet"))
  arrow::write_parquet(skill_dt, file.path(gold_dir, "kalshi_2026_live_inn1to5_model_skill.parquet"))
  arrow::write_parquet(kelly_dt, file.path(gold_dir, "kalshi_2026_live_inn1to5_kelly_curve.parquet"))

  # Figure 1: Innings 1-5 Hook Hazard Rate & Survival BSS + LogLoss Skill
  inn_fig <- sp_all[split == "test", .(
    hook_rate_pct = 100.0 * mean(hooked_before_next),
    pred_hook_pct = 100.0 * mean(p_hook_next),
    mean_rem_bf   = mean(rem_bf),
    pred_rem_bf   = mean(e_rem_bf),
    n_chk         = .N
  ), by = inning][order(inning)]

  p1_gg <- ggplot(inn_fig, aes(x = factor(inning))) +
    geom_col(aes(y = hook_rate_pct), fill = "#38bdf8", alpha = 0.75, width = 0.55) +
    geom_point(aes(y = pred_hook_pct), color = "#f43f5e", size = 3.8) +
    geom_line(aes(y = pred_hook_pct, group = 1), color = "#f43f5e", linewidth = 1.1) +
    geom_text(aes(y = hook_rate_pct + 2.2, label = sprintf("%.1f%%", hook_rate_pct)),
              color = "#e2e8f0", size = 3.5, fontface = "bold") +
    labs(
      title = "EXP-047: Locked Test Starter Hook-Hazard Calibration (Innings 1-5)",
      subtitle = sprintf("Bars = Realized Pull Rate | Line = Cross-Fitted Survival v2 + Bullpen Workload (I=1:5 BSS = %.4f, Test LL vs Base = %.1f bps)",
                         ac1_row$hook_bss, ac1_row$d_v2_vs_base_bps),
      x = "Completed Inning Checkpoint", y = "Pulled Before Next Inning (%)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.background = element_rect(fill = "#0b0f19", color = NA),
      panel.background = element_rect(fill = "#0b0f19", color = NA),
      panel.grid.major = element_line(color = "#1e293b"),
      panel.grid.minor = element_blank(),
      text = element_text(color = "#e2e8f0"),
      axis.text = element_text(color = "#cbd5e1"),
      plot.title = element_text(face = "bold", color = "#f8fafc"),
      plot.subtitle = element_text(color = "#94a3b8")
    )

  p1_ly <- plotly::plot_ly(inn_fig, x = ~factor(inning)) |>
    plotly::add_bars(y = ~hook_rate_pct, name = "Realized Hook %", marker = list(color = "#38bdf8")) |>
    plotly::add_trace(y = ~pred_hook_pct, name = "Predicted Hook % (Survival v2)", type = "scatter",
                      mode = "lines+markers", line = list(color = "#f43f5e", width = 3),
                      marker = list(color = "#f43f5e", size = 9)) |>
    plotly::layout(
      title = list(text = "EXP-047: Locked Test Hook-Hazard Calibration (Innings 1-5)", font = list(color = "#f8fafc")),
      paper_bgcolor = "#0b0f19", plot_bgcolor = "#0b0f19",
      font = list(color = "#e2e8f0"),
      xaxis = list(title = "Completed Inning", gridcolor = "#1e293b"),
      yaxis = list(title = "Hook Hazard (%)", gridcolor = "#1e293b")
    )
  save_4asset_figure(p1_gg, p1_ly, inn_fig, "fig47_01_inn1to5_hook_hazard_and_skill", assets_dir)

  # Figure 2: Deduplicated 1-Strike Taker Slippage Stress & Fractional Kelly Bankroll
  slip_fig <- audit_dt[split == "test" & dedup_mode == "dedup_1strike" & inning_bucket == "I=1:5" &
                         liquidity_tier == "all_active" &
                         strategy %in% c("T5_TightSpread_6c", "T5_NO_Only", "T3_HighConv_8c", "T6_Tight4c_Edge8c")]
  slip_fig[, slip_lbl := paste0("+", slippage_cents, "c Slippage")]

  p2_gg <- ggplot(slip_fig, aes(x = strategy, y = net_roi_pct, fill = slip_lbl)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8") +
    geom_col(position = position_dodge(width = 0.72), width = 0.65, alpha = 0.88) +
    geom_errorbar(aes(ymin = ci_lo_pct, ymax = ci_hi_pct),
                  position = position_dodge(width = 0.72), width = 0.22, color = "#f8fafc", linewidth = 0.6) +
    scale_fill_manual(values = c("+0c Slippage" = "#10b981", "+1c Slippage" = "#f59e0b", "+2c Slippage" = "#ef4444")) +
    labs(
      title = "EXP-047: Deduplicated 1-Strike Live Taker Net ROI Under Adverse Slippage (Locked Test, I=1:5)",
      subtitle = "Exact 7% Kalshi taker fees + 0c/1c/2c adverse slippage | Error bars = 95% date-clustered block bootstrap CI",
      x = NULL, y = "Net ROI (%)", fill = "Execution Stress"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      plot.background = element_rect(fill = "#0b0f19", color = NA),
      panel.background = element_rect(fill = "#0b0f19", color = NA),
      panel.grid.major = element_line(color = "#1e293b"),
      panel.grid.minor = element_blank(),
      text = element_text(color = "#e2e8f0"),
      axis.text = element_text(color = "#cbd5e1"),
      axis.text.x = element_text(angle = 12, hjust = 1),
      plot.title = element_text(face = "bold", color = "#f8fafc"),
      plot.subtitle = element_text(color = "#94a3b8"),
      legend.position = "top"
    )

  p2_ly <- plotly::plot_ly(slip_fig, x = ~strategy, y = ~net_roi_pct, color = ~slip_lbl,
                           colors = c("#10b981", "#f59e0b", "#ef4444"), type = "bar",
                           error_y = list(type = "data", symmetric = FALSE,
                                          array = ~(ci_hi_pct - net_roi_pct),
                                          arrayminus = ~(net_roi_pct - ci_lo_pct),
                                          color = "#f8fafc")) |>
    plotly::layout(
      barmode = "group",
      title = list(text = "EXP-047: Deduplicated 1-Strike Taker Slippage Stress (Locked Test I=1:5)", font = list(color = "#f8fafc")),
      paper_bgcolor = "#0b0f19", plot_bgcolor = "#0b0f19",
      font = list(color = "#e2e8f0"),
      xaxis = list(title = "", gridcolor = "#1e293b"),
      yaxis = list(title = "Net ROI (%)", gridcolor = "#1e293b")
    )
  save_4asset_figure(p2_gg, p2_ly, slip_fig, "fig47_02_deduped_taker_slippage_and_kelly", assets_dir)

  k02_0c <- k_summ[kelly_frac == 0.02 & slippage_cents == 0L]
  k05_0c <- k_summ[kelly_frac == 0.05 & slippage_cents == 0L]
  mlbr::lake_log_experiment(
    id = "EXP-047",
    title = "Live In-Game KXMLBKS Innings 1-5 Hook-Hazard Survival, Cross-Fitted Stacking, Bullpen Workload & Taker Slippage Audit",
    tier = 5L,
    status = overall_status,
    summary = sprintf("I=1:5 Test Hook BSS=%.4f, dLL(v2-Base)=%+.2fbps [%+.2f,%+.2f]; Deduped T5_TightSpread_6c Test +0c=%+.2f%% [%+.2f%%,%+.2f%%], +1c=%+.2f%% [%+.2f%%,%+.2f%%], OOF Dev=%+.2f%%; 0.02x Kelly +%0.1f%% (MaxDD %.1f%%), 0.25x Kelly MaxDD %.1f%% (AC3 sizing gate failed)",
                      ac1_row$hook_bss, ac1_row$d_v2_vs_base_bps, ac1_row$d_v2_vs_base_lo, ac1_row$d_v2_vs_base_hi,
                      t5_t_0c$net_roi_pct, t5_t_0c$ci_lo_pct, t5_t_0c$ci_hi_pct,
                      t5_t_1c$net_roi_pct, t5_t_1c$ci_lo_pct, t5_t_1c$ci_hi_pct,
                      t5_d_0c$net_roi_pct, k02_0c$cum_ret_pct, k02_0c$max_dd_pct, k25_0c$max_dd_pct),
    metrics = list(
      hook_bss_test_i1to5 = ac1_row$hook_bss,
      d_ll_vs_base_bps_test = ac1_row$d_v2_vs_base_bps,
      d_ll_vs_kb1_bps_test = ac1_row$d_v2_vs_kb1_bps,
      t5_dedup_test_0c_roi_pct = t5_t_0c$net_roi_pct,
      t5_dedup_test_0c_lo_pct = t5_t_0c$ci_lo_pct,
      t5_dedup_test_1c_roi_pct = t5_t_1c$net_roi_pct,
      t5_dedup_test_1c_lo_pct = t5_t_1c$ci_lo_pct,
      t5_dedup_test_vol20_roi_pct = t5_t_vol$net_roi_pct,
      t5_dedup_oof_dev_0c_roi_pct = t5_d_0c$net_roi_pct,
      kelly_002_0c_ret_pct = k02_0c$cum_ret_pct,
      kelly_002_0c_maxdd_pct = k02_0c$max_dd_pct,
      kelly_005_0c_ret_pct = k05_0c$cum_ret_pct,
      kelly_005_0c_maxdd_pct = k05_0c$max_dd_pct,
      kelly_025_0c_ret_pct = k25_0c$cum_ret_pct,
      kelly_025_0c_maxdd_pct = k25_0c$max_dd_pct
    ),
    features = c("p_hook_next", "e_rem_bf", "bp_pitches_3d", "bp_pitches_7d",
                 "csw_post", "k_post", "pitches_in_cur_inn", "runs_in_cur_inn",
                 "bb_in_cur_inn", "score_diff", "abs_score_diff",
                 "dv_ff", "dv_ff_in_game", "dspin_ff", "dext_ff", "drel_drift"),
    artifacts = list(
      spec = "specs/47_kalshi_live_taker_capacity_slippage_and_inn1to5_2026.md",
      adr = "ADR-045",
      gold_slippage = "data/gold/kalshi_2026_live_inn1to5_slippage_audit.parquet",
      gold_skill = "data/gold/kalshi_2026_live_inn1to5_model_skill.parquet",
      gold_kelly = "data/gold/kalshi_2026_live_inn1to5_kelly_curve.parquet",
      fig1 = "site/assets/fig47_01_inn1to5_hook_hazard_and_skill.png",
      fig2 = "site/assets/fig47_02_deduped_taker_slippage_and_kelly.png"
    ),
    sync_manifest = FALSE,
    lake = lake
  )
}

cat(sprintf("Done in %.1fs.\n", proc.time()[["elapsed"]] - t0_run))
