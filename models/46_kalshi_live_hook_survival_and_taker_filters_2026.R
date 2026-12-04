#!/usr/bin/env Rscript
# ==============================================================================
# EXP-046: Live In-Game Two-Stage Starter Hook-Hazard Survival, Conjugate
#          Bayesian Rate Updating & High-Conviction Taker Audit (2026 KXMLBKS)
# Spec: specs/46_kalshi_live_hook_survival_and_taker_filters_2026.md (ADR-044)
# Uses mlbr working tools:
#   - mlbr::pitch_biomech_fatigue_features()
#   - mlbr::fit_live_hook_survival()
#   - mlbr::pitcher_name_crosswalk()
#   - mlbr::kalshi_passive_limits()
#   - mlbr::kalshi_clv_summary()
#   - mlbr::lake_log_experiment()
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

boot_date_mean <- function(dates, val_vec, n_boot = 1500L, seed = 202646L) {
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
  unlink(file.path(assets_dir, paste0(base_name, "_files")), recursive = TRUE)
}

cat(sprintf("=== EXP-046: Live Hook-Hazard Survival & High-Conviction Taker Audit (%s) ===\n",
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

# 1. Build Upgraded Strictly Causal Checkpoints via mlbr::pitch_biomech_fatigue_features()
cat("-> [1/5] Building causal biomech fatigue, recency-stress & survival checkpoints...\n")
kp26 <- as.data.table(arrow::read_parquet(file.path(proc_dir, "market_benchmark_kprop_preds_2026.parquet")))
kp26[, `:=`(game_pk = as.integer(game_pk), sp_mlbam = as.integer(sp_mlbam), game_date = as.Date(game_date))]
kp26 <- unique(kp26[, .(game_pk, game_date, sp_mlbam, mu_so, theta_2024, dyn_csw, dyn_k, dyn_bf)],
               by = c("game_pk", "sp_mlbam"))

raw_p <- arrow::open_dataset(live_dir) |> dplyr::collect()
sp_chk <- as.data.table(mlbr::pitch_biomech_fatigue_features(
  pitches_df = raw_p,
  sp_keys_df = kp26[, .(game_pk, sp_mlbam)],
  innings = 1:3,
  min_prior_pitches = 10L
))
rm(raw_p); gc(FALSE)

sp_chk <- merge(sp_chk, kp26[, .(game_pk, sp_mlbam, mu_so, dyn_csw, dyn_k, dyn_bf)],
                by = c("game_pk", "sp_mlbam"), all.x = FALSE)
sp_chk[, `:=`(
  split = fifelse(game_date < as.Date("2026-06-15"), "development", "test"),
  csw_rate_so_far = (csw_so_far + 15.0 * 0.290) / (pitches_so_far + 15.0)
)]
cat(sprintf("   Built %d completed starter checkpoints (%d dev, %d test) | hook_rate=%.2f%%\n",
            nrow(sp_chk), sum(sp_chk$split == "development"), sum(sp_chk$split == "test"),
            100.0 * mean(sp_chk$hooked_before_next)))

# 2. Fit Live_Base, Live_KB_v1 (EXP-045), and Live_Surv_KB_v2 strictly on Dev
cat("-> [2/5] Fitting Live_Base, Live_KB_v1 (EXP-045), and Live_Surv_KB_v2 strictly on Dev...\n")
dev_sp  <- sp_chk[split == "development"]
test_sp <- sp_chk[split == "test"]

fit_base <- MASS::glm.nb(
  k_rem ~ log(pmax(mu_so, 0.5)) + k_so_far + pitches_so_far + factor(inning),
  data = dev_sp
)
fit_kb1 <- MASS::glm.nb(
  k_rem ~ log(pmax(mu_so, 0.5)) + k_so_far + pitches_so_far + factor(inning) +
    bf_so_far + is_tto2p + bb_so_far + runs_allowed_so_far +
    pitches_so_far:inning + csw_rate_so_far + dv_ff + dspin_ff + dext_ff + drel_drift,
  data = dev_sp
)
surv_fit <- mlbr::fit_live_hook_survival(train_df = dev_sp, newdata = sp_chk, m_csw = 40.0, m_k = 20.0)

sp_chk[, `:=`(
  mu_rem_base = as.numeric(predict(fit_base, newdata = sp_chk, type = "response")),
  theta_base  = fit_base$theta,
  mu_rem_kb1  = as.numeric(predict(fit_kb1,  newdata = sp_chk, type = "response")),
  theta_kb1   = fit_kb1$theta,
  p_hook_next = surv_fit$predictions$p_hook_next,
  e_rem_bf    = surv_fit$predictions$e_rem_bf,
  csw_post    = surv_fit$predictions$csw_post,
  k_post      = surv_fit$predictions$k_post,
  mu_rem_v2   = surv_fit$predictions$mu_rem,
  theta_v2    = surv_fit$predictions$theta_rem
)]

# Evaluate Hook-Hazard Survival Skill on Locked Test
tst_h <- sp_chk[split == "test"]
base_hook_rate <- mean(dev_sp$hooked_before_next)
brier_hook_base <- mean((tst_h$hooked_before_next - base_hook_rate)^2)
brier_hook_mod  <- mean((tst_h$hooked_before_next - tst_h$p_hook_next)^2)
bss_hook <- 1.0 - brier_hook_mod / brier_hook_base
rmse_rem_bf_base <- sqrt(mean((tst_h$rem_bf - mean(dev_sp$rem_bf))^2))
rmse_rem_bf_mod  <- sqrt(mean((tst_h$rem_bf - tst_h$e_rem_bf)^2))
cat(sprintf("   Dev AIC: Base=%.1f | KB_v1=%.1f | Surv_KB_v2=%.1f (theta=%.2f)\n",
            AIC(fit_base), AIC(fit_kb1), AIC(surv_fit$fit_k_rem), surv_fit$theta_rem))
cat(sprintf("   Locked Test Hook-Hazard BSS=%.4f (Brier %.4f vs %.4f) | rem_bf RMSE %.2f vs %.2f\n",
            bss_hook, brier_hook_mod, brier_hook_base, rmse_rem_bf_mod, rmse_rem_bf_base))

# 3. Match KXMLBKS Contracts & Strictly Post-Event 1-Minute Candles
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

panel <- merge(ks, sp_chk, by = c("game_pk", "sp_mlbam"), allow.cartesian = TRUE)
panel[, req_rem := strike_int + 1L - k_so_far] # Verified 99.994% exact Kalshi convention (actual_so > floor_strike)
panel <- panel[req_rem >= 1L]
panel[, `:=`(
  p_base = pnbinom(req_rem - 1L, size = theta_base, mu = mu_rem_base, lower.tail = FALSE),
  p_kb1  = pnbinom(req_rem - 1L, size = theta_kb1,  mu = mu_rem_kb1,  lower.tail = FALSE),
  p_v2   = pnbinom(req_rem - 1L, size = theta_v2,   mu = mu_rem_v2,   lower.tail = FALSE)
)]
if (is_smoke) {
  panel <- rbind(panel[split == "development"][seq_len(min(.N, 4000L))],
                 panel[split == "test"][seq_len(min(.N, 6000L))])
}
panel[, row_id := .I]
duckdb::duckdb_register(con, "live_p46_reg",
                        panel[, .(row_id, ticker, ts_chk = as.integer(floor(ts_chk)))],
                        overwrite = TRUE)

tape <- as.data.table(q(sprintf("
  WITH raw_c AS (
    SELECT p.row_id, p.ts_chk, CAST(c.ts AS BIGINT) AS ts,
           TRY_CAST(coalesce(nullif(c.yes_bid_close_dollars, ''), c.yes_bid_close) AS DOUBLE) AS b,
           TRY_CAST(coalesce(nullif(c.yes_ask_close_dollars, ''), c.yes_ask_close) AS DOUBLE) AS a
    FROM read_parquet('%s/*.parquet') c
    JOIN live_p46_reg p ON c.ticker = p.ticker
    WHERE CAST(c.ts AS BIGINT) BETWEEN p.ts_chk + 60 AND p.ts_chk + 1500
  ),
  entry_q AS (
    SELECT row_id, MIN(ts) AS ts_entry, arg_min(b, ts) AS bid_ord, arg_min(a, ts) AS ask_ord
    FROM raw_c
    WHERE ts BETWEEN ts_chk + 60 AND ts_chk + 180 AND b IS NOT NULL AND a IS NOT NULL AND a >= b
    GROUP BY row_id
  )
  SELECT e.row_id, e.ts_entry, e.bid_ord, e.ask_ord,
    arg_max(0.5*(r.b+r.a), r.ts) FILTER (WHERE r.ts BETWEEN e.ts_entry + 900 AND e.ts_entry + 1200 AND r.b IS NOT NULL AND r.a IS NOT NULL AND r.a >= r.b) AS mid_close20
  FROM entry_q e
  JOIN raw_c r ON e.row_id = r.row_id
  GROUP BY e.row_id, e.ts_entry, e.bid_ord, e.ask_ord
", candle_dir)))

panel <- merge(panel, tape, by = "row_id", all.x = TRUE)
panel[, `:=`(mid_ord = 0.5 * (bid_ord + ask_ord), spread_ord = ask_ord - bid_ord)]
live_q <- panel[is.finite(bid_ord) & is.finite(ask_ord) &
                bid_ord > 0.02 & ask_ord < 0.98 &
                spread_ord >= 0.0 & spread_ord <= 0.15]

# 4. Evaluate Locked Test LogLoss Lift (Live_Surv_KB_v2 vs Live_KB_v1 vs Live Market)
cat("-> [4/5] Evaluating Locked 2026 Test LogLoss across models...\n")
tq <- live_q[split == "test"]
ll_mkt  <- logloss_vec(tq$settle_val, tq$mid_ord)
ll_base <- logloss_vec(tq$settle_val, tq$p_base)
ll_kb1  <- logloss_vec(tq$settle_val, tq$p_kb1)
ll_v2   <- logloss_vec(tq$settle_val, tq$p_v2)

b_v2_vs_kb1  <- boot_date_mean(tq$game_date, (ll_v2 - ll_kb1)  * 1e4, n_boot = N_BOOT, seed = 2026461L)
b_v2_vs_base <- boot_date_mean(tq$game_date, (ll_v2 - ll_base) * 1e4, n_boot = N_BOOT, seed = 2026462L)
b_v2_vs_mkt  <- boot_date_mean(tq$game_date, (ll_v2 - ll_mkt)  * 1e4, n_boot = N_BOOT, seed = 2026463L)
cat(sprintf("   Locked Test LL (n=%d): Market=%.4f | Base=%.4f | KB_v1=%.4f | Surv_KB_v2=%.4f\n",
            nrow(tq), mean(ll_mkt), mean(ll_base), mean(ll_kb1), mean(ll_v2)))
cat(sprintf("   dLL(v2 - KB_v1): %+.2f bps [%+.2f, %+.2f] | dLL(v2 - Base): %+.2f bps [%+.2f, %+.2f] | dLL(v2 - Mkt): %+.2f bps [%+.2f, %+.2f]\n",
            b_v2_vs_kb1["est"],  b_v2_vs_kb1["lo"],  b_v2_vs_kb1["hi"],
            b_v2_vs_base["est"], b_v2_vs_base["lo"], b_v2_vs_base["hi"],
            b_v2_vs_mkt["est"],  b_v2_vs_mkt["lo"],  b_v2_vs_mkt["hi"]))

# 5. Evaluate Pre-Registered Taker-Only Policies (T1-T5) on Dev & Locked Test
cat("-> [5/5] Evaluating pre-registered L4_Taker_Ask policies (T1-T5) on Dev & Test...\n")
live_q[, `:=`(
  edge_v2  = p_v2 - mid_ord,
  side     = fifelse(p_v2 >= mid_ord, "YES", "NO"),
  abs_edge = abs(p_v2 - mid_ord),
  close_mid_ref = fifelse(is.finite(mid_close20), mid_close20, settle_val)
)]
lims_all <- mlbr::kalshi_passive_limits(live_q$bid_ord, live_q$ask_ord, live_q$side)
live_q[, l4_ask := lims_all$l4]

policies <- list(
  list(id = "T1_All_3c",         fn = function(d) d[abs_edge >= 0.03]),
  list(id = "T2_HighConv_6c",    fn = function(d) d[abs_edge >= 0.06]),
  list(id = "T3_HighConv_8c",    fn = function(d) d[abs_edge >= 0.08]),
  list(id = "T4_HookShock_NO",   fn = function(d) d[side == "NO" & abs_edge >= 0.05 & (p_hook_next >= 0.20 | dv_ff_in_game <= -1.0)]),
  list(id = "T5_TightSpread_6c", fn = function(d) d[abs_edge >= 0.06 & spread_ord <= 0.06])
)

eval_pols <- rbindlist(lapply(c("development", "test"), function(sp) {
  d_sp <- live_q[split == sp]
  rbindlist(lapply(policies, function(pol) {
    sub <- pol$fn(d_sp)
    if (nrow(sub) < 10L) {
      return(data.table(split = sp, policy = pol$id, n_orders = nrow(sub),
                        med_spread_c = NA_real_, mean_edge_c = NA_real_,
                        taker_roi_pct = NA_real_, roi_lo_pct = NA_real_, roi_hi_pct = NA_real_,
                        clv_c = NA_real_, ev_per_order_c = NA_real_))
    }
    cs <- mlbr::kalshi_clv_summary(
      side = sub$side, limit_price = sub$l4_ask, q_entry = sub$mid_ord,
      q_close = sub$close_mid_ref, settle_val = sub$settle_val,
      game_date = sub$game_date, filled = rep(TRUE, nrow(sub)),
      is_taker = TRUE, n_boot = N_BOOT, seed = 202646L
    )
    data.table(
      split = sp, policy = pol$id, n_orders = cs$n_orders,
      med_spread_c = 100.0 * median(sub$spread_ord),
      mean_edge_c  = 100.0 * mean(sub$abs_edge),
      taker_roi_pct = cs$roi_filled_pct,
      roi_lo_pct    = cs$roi_filled_lo_pct,
      roi_hi_pct    = cs$roi_filled_hi_pct,
      clv_c         = cs$clv_filled_c,
      ev_per_order_c = cs$ev_per_order_c
    )
  }))
}))

print(eval_pols[, .(split, policy, n_orders, med_spread_c = round(med_spread_c, 1),
                    mean_edge_c = round(mean_edge_c, 1),
                    roi_pct = round(taker_roi_pct, 2),
                    ci_lo = round(roi_lo_pct, 2), ci_hi = round(roi_hi_pct, 2),
                    clv_c = round(clv_c, 2))])

# SPEC-46 Gate Evaluation
ac1 <- isTRUE(b_v2_vs_kb1["est"] <= -3.0 && b_v2_vs_kb1["hi"] < 0.0 && bss_hook > 0.05)
t_tst <- eval_pols[split == "test" & n_orders >= 200L]
t_dev <- eval_pols[split == "development"]
t_mrg <- merge(t_tst, t_dev[, .(policy, dev_roi_pct = taker_roi_pct)], by = "policy")
ac2_rows <- t_mrg[taker_roi_pct >= 2.0 & roi_lo_pct > 0.0]
ac2 <- nrow(ac2_rows) > 0L
ac3 <- any(ac2_rows$dev_roi_pct > 0.0, na.rm = TRUE)
decision <- if (ac1 && ac2 && ac3) "PROMOTED" else "REJECTED"
cat(sprintf("\n=== SPEC-46 GATE VERDICT: AC1=%s | AC2=%s | AC3=%s => %s ===\n",
            ac1, ac2, ac3, decision))

if (!is_smoke) {
  # Model comparison summary table (aggregate-only)
  mod_cmp <- data.table(
    model = c("Live_Market_Mid", "Live_Base", "Live_KB_v1_EXP045", "Live_Surv_KB_v2_EXP046"),
    test_n = nrow(tq),
    test_ll = c(mean(ll_mkt), mean(ll_base), mean(ll_kb1), mean(ll_v2)),
    dll_vs_base_bps = c((mean(ll_mkt) - mean(ll_base))*1e4, 0.0, (mean(ll_kb1) - mean(ll_base))*1e4, unname(b_v2_vs_base["est"])),
    hook_hazard_bss = c(NA_real_, NA_real_, NA_real_, bss_hook)
  )
  arrow::write_parquet(eval_pols, file.path(proc_dir, "kalshi_2026_live_hook_survival_taker_audit.parquet"))
  arrow::write_parquet(mod_cmp,   file.path(proc_dir, "kalshi_2026_live_hook_survival_model_skill.parquet"))

  # Figure 1: Hook-Hazard Survival Calibration Deciles + Model LogLoss Ladder
  cal_df <- tst_h[, .(bin = pmin(pmax(floor(p_hook_next * 10) + 1L, 1L), 10L),
                      p_hook_next, hooked_before_next)][
    , .(n = .N, pred_hook = mean(p_hook_next), obs_hook = mean(hooked_before_next)), by = bin
  ][order(bin)]
  p1 <- ggplot(cal_df, aes(x = pred_hook * 100, y = obs_hook * 100, size = n)) +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.7) +
    geom_line(aes(group = 1), color = "#38bdf8", linewidth = 1.0, show.legend = FALSE) +
    geom_point(color = "#f43f5e", alpha = 0.9) +
    labs(
      title = "EXP-046: Live Starter Hook-Hazard Survival Calibration (Locked 2026 Test)",
      subtitle = sprintf("Hook BSS = %.3f | Live_Surv_KB_v2 dLL vs KB_v1 = %+.2f bps [%+.2f, %+.2f] | vs Market = %+.2f bps",
                         bss_hook, b_v2_vs_kb1["est"], b_v2_vs_kb1["lo"], b_v2_vs_kb1["hi"], b_v2_vs_mkt["est"]),
      x = "Predicted Hook Probability Before Next Inning (%)",
      y = "Observed Starter Removal Rate (%)",
      size = "Checkpoints (n)"
    ) +
    theme_minimal(base_size = 12) +
    theme(plot.background = element_rect(fill = "#0b0f19", color = NA),
          panel.background = element_rect(fill = "#111827", color = NA),
          panel.grid.major = element_line(color = "#1f2937"),
          panel.grid.minor = element_blank(),
          text = element_text(color = "#e5e7eb"),
          axis.text = element_text(color = "#cbd5e1"),
          plot.title = element_text(face = "bold", color = "#f8fafc"))
  ly1 <- plotly::plot_ly(cal_df, x = ~(pred_hook * 100), y = ~(obs_hook * 100),
                         type = "scatter", mode = "lines+markers",
                         marker = list(color = "#f43f5e", size = 10),
                         line = list(color = "#38bdf8", width = 2.5),
                         text = ~sprintf("n=%d | Pred=%.1f%% | Obs=%.1f%%", n, pred_hook*100, obs_hook*100)) |>
    plotly::layout(title = "EXP-046: Live Starter Hook-Hazard Calibration (Locked 2026 Test)",
                   xaxis = list(title = "Predicted Hook Probability (%)"),
                   yaxis = list(title = "Observed Hook Rate (%)"),
                   paper_bgcolor = "#0b0f19", plot_bgcolor = "#111827", font = list(color = "#e5e7eb"))
  save_4asset_figure(p1, ly1, cal_df, "fig46_live_hook_survival_calibration", assets_dir)

  # Figure 2: L4_Taker_Ask Net ROI Across Pre-Registered Policies (Dev vs Locked Test)
  p2 <- ggplot(eval_pols, aes(x = policy, y = taker_roi_pct, fill = split)) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.6) +
    geom_hline(yintercept = 2.0, linetype = "dotted", color = "#10b981", linewidth = 0.7) +
    geom_col(position = position_dodge(width = 0.75), width = 0.65, alpha = 0.88) +
    geom_errorbar(aes(ymin = roi_lo_pct, ymax = roi_hi_pct),
                  position = position_dodge(width = 0.75), width = 0.22, color = "#f8fafc", linewidth = 0.6) +
    scale_fill_manual(values = c("development" = "#38bdf8", "test" = "#f59e0b")) +
    labs(
      title = "EXP-046: Live In-Game KXMLBKS L4_Taker_Ask Net ROI by Conviction Policy",
      subtitle = "Strict Post-Event ts_entry >= ts_chk + 60s | Exact 7% Kalshi Taker Fees | 95% Game-Date Block-Bootstrap CI",
      x = "Pre-Registered Taker Policy",
      y = "Net Taker ROI (%)",
      fill = "Split"
    ) +
    theme_minimal(base_size = 12) +
    theme(plot.background = element_rect(fill = "#0b0f19", color = NA),
          panel.background = element_rect(fill = "#111827", color = NA),
          panel.grid.major = element_line(color = "#1f2937"),
          panel.grid.minor = element_blank(),
          text = element_text(color = "#e5e7eb"),
          axis.text = element_text(color = "#cbd5e1", angle = 15, hjust = 1),
          plot.title = element_text(face = "bold", color = "#f8fafc"),
          legend.position = "top")
  ly2 <- plotly::plot_ly(eval_pols, x = ~policy, y = ~taker_roi_pct, color = ~split,
                         colors = c("development" = "#38bdf8", "test" = "#f59e0b"),
                         type = "bar",
                         error_y = list(type = "data", symmetric = FALSE,
                                        array = ~(roi_hi_pct - taker_roi_pct),
                                        arrayminus = ~(taker_roi_pct - roi_lo_pct),
                                        color = "#f8fafc")) |>
    plotly::layout(barmode = "group",
                   title = "EXP-046: Live In-Game KXMLBKS L4_Taker_Ask Net ROI by Policy",
                   xaxis = list(title = "Pre-Registered Taker Policy"),
                   yaxis = list(title = "Net Taker ROI (%)"),
                   paper_bgcolor = "#0b0f19", plot_bgcolor = "#111827", font = list(color = "#e5e7eb"))
  save_4asset_figure(p2, ly2, eval_pols, "fig46_live_taker_policy_roi", assets_dir)

  best_pol <- t_tst[which.max(taker_roi_pct)]
  mlbr::lake_log_experiment(
    id = "EXP-046",
    title = "Live In-Game Two-Stage Starter Hook-Hazard Survival, Conjugate Bayesian Rate Updating & High-Conviction Taker Audit",
    tier = 5L,
    status = decision,
    summary = sprintf("Live_Surv_KB_v2 Test dLL(v2-KB_v1)=%+.2fbps [%+.2f,%+.2f], dLL(v2-Mkt)=%+.2fbps, Hook BSS=%.3f; best taker policy %s: %+.2f%% [%+.2f%%,%+.2f%%] (n=%d)",
                      b_v2_vs_kb1["est"], b_v2_vs_kb1["lo"], b_v2_vs_kb1["hi"], b_v2_vs_mkt["est"],
                      bss_hook, best_pol$policy, best_pol$taker_roi_pct, best_pol$roi_lo_pct, best_pol$roi_hi_pct, best_pol$n_orders),
    metrics = list(
      test_ll_market = mean(ll_mkt),
      test_ll_kb1 = mean(ll_kb1),
      test_ll_surv_v2 = mean(ll_v2),
      dll_v2_vs_kb1_bps = unname(b_v2_vs_kb1["est"]),
      dll_v2_vs_mkt_bps = unname(b_v2_vs_mkt["est"]),
      hook_hazard_bss = bss_hook,
      best_taker_policy = best_pol$policy,
      best_taker_roi_pct = best_pol$taker_roi_pct,
      best_taker_roi_lo_pct = best_pol$roi_lo_pct
    ),
    features = c("p_hook_next", "e_rem_bf", "csw_post", "k_post", "pitches_in_cur_inn",
                 "runs_in_cur_inn", "bb_in_cur_inn", "score_diff", "abs_score_diff",
                 "dv_ff", "dv_ff_in_game", "dspin_ff", "dext_ff", "drel_drift"),
    artifacts = list(
      spec = "specs/46_kalshi_live_hook_survival_and_taker_filters_2026.md",
      adr = "ADR-044",
      gold_taker = "data/processed/kalshi_2026_live_hook_survival_taker_audit.parquet",
      gold_skill = "data/processed/kalshi_2026_live_hook_survival_model_skill.parquet",
      fig1 = "site/assets/fig46_live_hook_survival_calibration.png",
      fig2 = "site/assets/fig46_live_taker_policy_roi.png"
    ),
    sync_manifest = FALSE,
    lake = lake
  )
  cat("   Saved Gold Parquets, 2 4-asset figures, and logged EXP-046\n")
}
cat(sprintf("=== EXP-046 COMPLETE in %.1fs ===\n", proc.time()[["elapsed"]] - t0_run))
