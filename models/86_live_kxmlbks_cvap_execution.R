#!/usr/bin/env Rscript
# models/86_live_kxmlbks_cvap_execution.R
# EXP-086: Live In-Game KXMLBKS CVAP Abstention & 0-1 K Sticky-Quote Execution Engine
# Strictly enforces ADR-075 (H1-only training/CVAP calibration; locked H2 read-only audit)
# and ADR-021 (zero raw tickers/prices/timestamps in exported Parquets or site/).
#
# Usage:
#   Rscript models/86_live_kxmlbks_cvap_execution.R --smoke
#   Rscript models/86_live_kxmlbks_cvap_execution.R --full

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(DBI)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
  library(jsonlite)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
mode_label <- if (is_smoke) "smoke" else "full"
n_boot <- if (is_smoke) 400L else 4000L
set.seed(2026086L)

repo <- normalizePath(".", mustWork = TRUE)
source(file.path(repo, "R/live_kprop_paper_trader.R"))
source(file.path(repo, "R/live_kprop_research.R"))

lake <- mlbr::default_lake()
out_proc <- file.path(lake, "data", "processed")
out_mod  <- file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

cat(sprintf("=== EXP-086 Live KXMLBKS CVAP & 0-1K Execution Engine [%s | n_boot=%d] ===\n",
            mode_label, n_boot))

# -----------------------------------------------------------------------------
# 1. Load 2026 Checkpoints & Compute Out-of-Fold H1 Predictions (Strict ADR-075)
# -----------------------------------------------------------------------------
cat("[1/6] Loading 2026 checkpoints & fitting strictly H1-only M4 + OOF H1 CVAP...\n")
sched26 <- arrow::open_dataset(file.path(lake, "data/raw/mlbmeta/schedule-2026.parquet")) |>
  select(game_pk, game_date = official_date, teams_home_team_id, teams_away_team_id) |>
  mutate(game_date = as.Date(game_date)) |>
  distinct(game_pk, .keep_all = TRUE) |>
  collect()

live_ts <- arrow::open_dataset(file.path(lake, "data/raw/mlbmeta/live_pitch_timestamps/season=2026")) |>
  collect() |>
  mutate(
    game_date = as.Date(game_date),
    ts_epoch = if (inherits(pitch_end_ts, "POSIXt")) {
      as.numeric(pitch_end_ts)
    } else {
      suppressWarnings(as.numeric(as.POSIXct(pitch_end_ts, format = "%Y-%m-%dT%H:%M:%OSZ", tz = "UTC")))
    }
  ) |>
  filter(!is.na(ts_epoch))

chk_base <- build_live_kprop_checkpoints(live_ts, sched26, load_prior_season_batter_seed(lake))
ctx <- load_unified_v21_training_context(lake, 2026L)
chk <- attach_unified_v21_features(chk_base, ctx$pn21_inn, c99_k = ctx$c99_k) |>
  arrange(game_pk, sp_mlbam, inning) |>
  group_by(game_pk, sp_mlbam) |>
  mutate(
    k_in_inning = as.integer(k_so_far - lag(k_so_far, default = 0L)),
    is_low_k_inn = k_in_inning <= 1L,
    is_hook_zone = pitches_so_far >= 65.0
  ) |>
  ungroup()

h1_cutoff <- as.Date("2026-07-01")
train_h1 <- chk |> filter(game_date < h1_cutoff)
test_h2  <- chk |> filter(game_date >= h1_cutoff)
if (is_smoke) {
  test_h2 <- test_h2 |> filter(game_date <= as.Date("2026-07-25"))
}

# 5-fold date-blocked OOF M4 predictions strictly inside H1 so CVAP never calibrates on in-sample M4
h1_dates <- sort(unique(train_h1$game_date))
h1_date_fold <- setNames(as.integer(cut(seq_along(h1_dates), breaks = 5L, labels = FALSE)), as.character(h1_dates))
train_h1 <- train_h1 |> mutate(h1_fold = unname(h1_date_fold[as.character(game_date)]))

h1_oof_list <- lapply(1:5, function(k) {
  tr_k <- train_h1 |> filter(h1_fold != k)
  te_k <- train_h1 |> filter(h1_fold == k)
  f_k <- mlbr::fit_live_hook_survival(tr_k, newdata = te_k, cross_fit = FALSE,
                                      stage2_extra_terms = UNIFIED_V21_TERMS)
  te_k |> mutate(
    mu = as.numeric(f_k$predictions$mu_rem),
    r_disp = pmax(as.numeric(f_k$predictions$theta_rem), 0.25)
  )
})
train_h1_oof <- bind_rows(h1_oof_list)

# Frozen full-H1 M4 model predicting locked H2 (zero H2 peeking)
fit_h1 <- mlbr::fit_live_hook_survival(train_h1, newdata = test_h2, cross_fit = TRUE,
                                       stage2_extra_terms = UNIFIED_V21_TERMS)
test_h2 <- test_h2 |>
  mutate(
    mu = as.numeric(fit_h1$predictions$mu_rem),
    r_disp = pmax(as.numeric(fit_h1$predictions$theta_rem), 0.25)
  )
cat(sprintf("    H1 OOF checkpoints: %d | Locked H2 checkpoints: %d\n", nrow(train_h1_oof), nrow(test_h2)))

# -----------------------------------------------------------------------------
# 2. Join Real KXMLBKS First Quotes (H1 for CVAP Fit, Locked H2 for Audit)
# -----------------------------------------------------------------------------
cat("[2/6] Joining KXMLBKS first quotes (H1 calibration + locked H2 audit)...\n")
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
DBI::dbExecute(con, "SET memory_limit = '12GB';")

keep_cols <- c("mu", "r_disp", "pitches_so_far", "k_in_inning", "is_low_k_inn", "is_hook_zone")
q_h1 <- kxmlbks_first_quotes(con, lake, train_h1_oof, from_date = "2026-03-01", keep = keep_cols) |>
  filter(game_date < h1_cutoff) |>
  mutate(
    k_need = pmax(as.integer(strike) - as.integer(k_so_far), 0L),
    p_model = ifelse(k_need <= 0L, 1.0, stats::pnbinom(k_need - 1L, size = r_disp, mu = pmax(mu, 1e-4), lower.tail = FALSE))
  ) |>
  filter(k_need > 0L, is.finite(p_model), y_out %in% c(0L, 1L))

q_h2 <- kxmlbks_first_quotes(con, lake, test_h2, from_date = "2026-07-01", keep = keep_cols) |>
  filter(game_date >= h1_cutoff) |>
  mutate(
    k_need = pmax(as.integer(strike) - as.integer(k_so_far), 0L),
    p_model = ifelse(k_need <= 0L, 1.0, stats::pnbinom(k_need - 1L, size = r_disp, mu = pmax(mu, 1e-4), lower.tail = FALSE))
  ) |>
  filter(k_need > 0L, is.finite(p_model), y_out %in% c(0L, 1L))

cat(sprintf("    H1 live quotes (k_need>0): %d (%d dates) | Locked H2 live quotes: %d (%d dates)\n",
            nrow(q_h1), n_distinct(q_h1$game_date), nrow(q_h2), n_distinct(q_h2$game_date)))

# -----------------------------------------------------------------------------
# 3. Fit 5-Fold Date-Clustered CVAP on H1 Only & Score Locked H2
# -----------------------------------------------------------------------------
cat("[3/6] Fitting 5-fold date-clustered CVAP on H1 OOF quotes & scoring locked H2...\n")
u_d1 <- sort(unique(q_h1$game_date))
f_d1 <- setNames((seq_along(u_d1) - 1L) %% 5L + 1L, as.character(u_d1))
cvap_h1 <- mlbr::mlbr_cvap_fit(
  scores = q_h1$p_model,
  labels = q_h1$y_out,
  fold_id = unname(f_d1[as.character(q_h1$game_date)]),
  engine_version = "kprop-live-m4"
)

# Single CVAP call at 0.1c resolution (round_digits = 3L with exact weighted PAVA in mlbr v0.4.7 -> <2s)
pr_cvap <- mlbr::mlbr_cvap_predict(
  cvap_h1, newdata = q_h2$p_model, p_mkt = q_h2$mid, margin = 0.02,
  bound = "mean", round_digits = 3L, expected_engine_version = "kprop-live-m4"
)

q_h2 <- q_h2 |>
  mutate(
    p_cvap = pr_cvap$p_cvap,
    cvap_p0_mean = pr_cvap$p0_mean,
    cvap_p1_mean = pr_cvap$p1_mean,
    cvap_p0_min  = pr_cvap$p0_min,
    cvap_p1_max  = pr_cvap$p1_max,
    cvap_width   = pr_cvap$width,
    cvap_fold_sd = pr_cvap$fold_sd,
    cvap_act_mean = pr_cvap$action,
    cvap_act_env  = ifelse(pr_cvap$p0_min > mid + 0.02, "YES",
                    ifelse(pr_cvap$p1_max < mid - 0.02, "NO", "ABSTAIN")),
    # Exact NO Maker upper bound (join NO bid = 1 - yes_ask) and Executable NO Taker (NO ask + 1c slip + Kalshi fee)
    no_cost_maker = pmin(pmax(1.0 - yes_ask, 0.01), 0.99),
    no_ask_raw    = pmin(pmax(1.0 - yes_bid, 0.01), 0.99),
    no_fee_taker  = pmin(0.07 * no_ask_raw * (1.0 - no_ask_raw), 0.02),
    no_cost_taker_net = pmin(no_ask_raw + 0.01 + no_fee_taker, 0.99),
    y_no = as.integer(1L - y_out),
    pnl_no_maker = ifelse(y_no == 1L, 1.0 - no_cost_maker, -no_cost_maker),
    pnl_no_taker_net = ifelse(y_no == 1L, 1.0 - no_cost_taker_net, -no_cost_taker_net)
  )

# Calibration audit on locked H2: Raw M4 vs CVAP vs Kalshi Mid
ece_fn <- function(p, y, b = 10L) {
  qs <- unique(stats::quantile(p, probs = seq(0, 1, length.out = b + 1L), na.rm = TRUE))
  g <- cut(p, breaks = qs, include.lowest = TRUE)
  tb <- tibble(p = p, y = y, g = g) |> group_by(g) |>
    summarise(n = n(), mp = mean(p), my = mean(y), .groups = "drop")
  sum((tb$n / sum(tb$n)) * abs(tb$mp - tb$my))
}

cal_summary <- tibble(
  predictor = c("M4_Raw", "M4_CVAP_H1", "Kalshi_Mid"),
  n_quotes = nrow(q_h2),
  logloss = c(binary_logloss(q_h2$p_model, q_h2$y_out),
              binary_logloss(q_h2$p_cvap,  q_h2$y_out),
              binary_logloss(q_h2$mid,     q_h2$y_out)),
  brier = c(mean((q_h2$y_out - q_h2$p_model)^2),
            mean((q_h2$y_out - q_h2$p_cvap)^2),
            mean((q_h2$y_out - q_h2$mid)^2)),
  ece = c(ece_fn(q_h2$p_model, q_h2$y_out),
          ece_fn(q_h2$p_cvap,  q_h2$y_out),
          ece_fn(q_h2$mid,     q_h2$y_out)),
  mean_width = c(NA_real_, mean(q_h2$cvap_width), NA_real_),
  mean_fold_sd = c(NA_real_, mean(q_h2$cvap_fold_sd), NA_real_)
)
print(cal_summary)

# Reliability bins (ADR-021 safe aggregated deciles)
cal_bins <- q_h2 |>
  mutate(bin = ntile(p_model, 10L)) |>
  group_by(bin) |>
  summarise(
    n = n(),
    mean_p_m4 = mean(p_model),
    mean_p_cvap = mean(p_cvap),
    mean_p0 = mean(cvap_p0_mean),
    mean_p1 = mean(cvap_p1_mean),
    mean_width = mean(cvap_width),
    mean_fold_sd = mean(cvap_fold_sd),
    emp_rate = mean(y_out),
    .groups = "drop"
  )

# -----------------------------------------------------------------------------
# 4. Evaluate 5 Pre-Registered H2 Policies (Bootstrap ROI, Paper Replay & Shafer E)
# -----------------------------------------------------------------------------
cat("[4/6] Evaluating 5 pre-registered H2 execution policies (4,000-rep bootstrap + Shafer E)...\n")
# Base T5 filter (spread <= 0.06, NO edge >= 0.05) matches production paper trader
t5_base <- q_h2 |> filter(spread <= 0.06, (mid - p_model) >= 0.05)

policies <- list(
  P0_M4_PointEdge   = t5_base,
  P1_HookZone_01K   = t5_base |> filter(is_low_k_inn, is_hook_zone),
  P2_CVAP_Mean      = t5_base |> filter(cvap_act_mean == "NO"),
  P3_CVAP_Envelope  = t5_base |> filter(cvap_act_env == "NO"),
  P4_CVAP_HookZone  = t5_base |> filter(cvap_act_mean == "NO", is_low_k_inn, is_hook_zone)
)

eval_policy <- function(df_p, pol_name) {
  if (nrow(df_p) < 5L) {
    return(list(
      row = tibble(policy = pol_name, n_trades = nrow(df_p), n_starts = 0L, n_dates = n_distinct(df_p$game_date),
                   taker_net_roi_pct = NA_real_, taker_ci_lo_pct = NA_real_, taker_ci_hi_pct = NA_real_,
                   maker_ub_roi_pct = NA_real_, paper_n_orders = 0L, paper_roi_pct = NA_real_,
                   paper_max_dd_pct = NA_real_, paper_end_bankroll = 10000,
                   shafer_e_clus_taker = 1.0, shafer_max_e_clus_taker = 1.0, shafer_anytime_p_clus = 1.0,
                   shafer_e_1bet_taker = 1.0),
      traj = tibble()
    ))
  }
  # Date-clustered bootstrap on executable Fee+1c-Slippage Taker ROI (and Maker upper bound)
  d_agg <- df_p |>
    group_by(game_date) |>
    summarise(
      n = n(),
      pnl_t = sum(pnl_no_taker_net), cost_t = sum(no_cost_taker_net),
      pnl_m = sum(pnl_no_maker),     cost_m = sum(no_cost_maker),
      .groups = "drop"
    ) |>
    arrange(game_date)
  n_d <- nrow(d_agg)
  t_roi <- 100.0 * sum(d_agg$pnl_t) / sum(d_agg$cost_t)
  m_roi <- 100.0 * sum(d_agg$pnl_m) / sum(d_agg$cost_m)
  boots <- replicate(n_boot, {
    ii <- sample.int(n_d, n_d, replace = TRUE)
    100.0 * sum(d_agg$pnl_t[ii]) / sum(d_agg$cost_t[ii])
  })

  # Exact production paper-trader replay (1c slippage + Kalshi fee, kelly=0.02, cap=0.005)
  rep_res <- replay_paper_strategy(df_p, tier = "T5", side = "no_only", slippage_c = 1)

  # Strictly valid Start-Clustered Linear Composite Shafer Martingale (Loop 4 audit fix):
  # One cluster c = (game_pk, sp_mlbam), equal weights w_i = 1/m_c, f = 0.02 total per start.
  # Linearity guarantees E[M_c | F_{c-1}] <= 1 regardless of within-start strike correlation!
  clus_df <- df_p |>
    group_by(game_date, game_pk, sp_mlbam) |>
    summarise(
      ts_first = min(ts_q),
      m_quotes = n(),
      mean_rel_ret = mean((y_no - no_cost_taker_net) / no_cost_taker_net),
      first_y = y_no[which.min(ts_q)],
      first_c = no_cost_taker_net[which.min(ts_q)],
      .groups = "drop"
    ) |>
    arrange(game_date, ts_first, game_pk, sp_mlbam)

  f_clus <- 0.02
  m_fac <- pmax(1.0 + f_clus * clus_df$mean_rel_ret, 1e-6)
  e_clus_path <- cumprod(m_fac)
  e_clus_final <- e_clus_path[length(e_clus_path)]
  e_clus_max   <- max(e_clus_path)
  p_anytime_clus <- min(1.0, 1.0 / e_clus_max)

  # Sensitivity: strictly 1-bet-per-start (first causally qualifying quote)
  ev_1bet <- mlbr::mlbr_evalue_betting_test(
    outcomes = clus_df$first_y,
    p_mkt = clus_df$first_c,
    lambda_bet = 0.02
  )

  # Daily anonymized trajectory (ADR-021 safe)
  clus_df$e_step <- e_clus_path
  traj <- clus_df |>
    group_by(game_date) |>
    summarise(e_end = last(e_step), n_starts_day = n(), .groups = "drop") |>
    arrange(game_date) |>
    mutate(
      policy = pol_name,
      day_idx = row_number(),
      log10_e = log10(pmax(e_end, 1e-12))
    ) |>
    select(policy, day_idx, n_starts_day, e_end, log10_e)

  row <- tibble(
    policy = pol_name,
    n_trades = nrow(df_p),
    n_starts = nrow(clus_df),
    n_dates = n_d,
    taker_net_roi_pct = t_roi,
    taker_ci_lo_pct = unname(stats::quantile(boots, 0.025)),
    taker_ci_hi_pct = unname(stats::quantile(boots, 0.975)),
    maker_ub_roi_pct = m_roi,
    paper_n_orders = as.integer(rep_res$n_orders),
    paper_roi_pct = 100.0 * as.numeric(rep_res$roi),
    paper_max_dd_pct = 100.0 * as.numeric(rep_res$max_dd),
    paper_end_bankroll = as.numeric(rep_res$end_bankroll),
    shafer_e_clus_taker = as.numeric(e_clus_final),
    shafer_max_e_clus_taker = as.numeric(e_clus_max),
    shafer_anytime_p_clus = as.numeric(p_anytime_clus),
    shafer_e_1bet_taker = as.numeric(ev_1bet$e_value)
  )
  list(row = row, traj = traj)
}

pol_res <- lapply(names(policies), function(nm) eval_policy(policies[[nm]], nm))
policy_tbl <- bind_rows(lapply(pol_res, `[[`, "row"))
traj_tbl   <- bind_rows(lapply(pol_res, `[[`, "traj"))
print(policy_tbl |> select(policy, n_starts, taker_net_roi_pct, taker_ci_lo_pct, taker_ci_hi_pct,
                           paper_roi_pct, paper_max_dd_pct, shafer_e_clus_taker, shafer_e_1bet_taker))

# Write ADR-021-safe Gold ZSTD Parquets
arrow::write_parquet(policy_tbl, file.path(out_proc, "exp086_kxmlbks_cvap_policies.parquet"),      compression = "zstd")
arrow::write_parquet(cal_bins,   file.path(out_proc, "exp086_kxmlbks_cvap_calibration.parquet"),   compression = "zstd")
arrow::write_parquet(traj_tbl,   file.path(out_proc, "exp086_kxmlbks_cvap_equity_evalue.parquet"), compression = "zstd")

# -----------------------------------------------------------------------------
# 5. Generate 3 Dark Cyber 4-Asset Figures (.png, .rds, .parquet, .html)
# -----------------------------------------------------------------------------
cat("[5/6] Generating 3 Dark Cyber 4-asset figures...\n")
theme_cyber <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.background  = element_rect(fill = "#090d16", color = NA),
      panel.background = element_rect(fill = "#111827", color = NA),
      panel.grid.major = element_line(color = "#1e293b", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      text             = element_text(color = "#e2e8f0"),
      axis.text        = element_text(color = "#94a3b8"),
      plot.title       = element_text(color = "#38bdf8", face = "bold", size = 14),
      plot.subtitle    = element_text(color = "#cbd5e1", size = 10.5),
      legend.background = element_rect(fill = "#111827", color = "#1e293b"),
      legend.key       = element_rect(fill = "#111827", color = NA)
    )
}

save_4assets <- function(p_gg, p_ly, df_dat, stem) {
  ggsave(file.path(out_mod, paste0(stem, ".png")), p_gg, width = 9.5, height = 5.4, dpi = 300, bg = "#090d16")
  saveRDS(p_gg, file.path(out_mod, paste0(stem, ".rds")))
  arrow::write_parquet(df_dat, file.path(out_mod, paste0(stem, ".parquet")), compression = "zstd")
  htmlwidgets::saveWidget(p_ly, file.path(out_mod, paste0(stem, ".html")), selfcontained = TRUE)
}

# Figure 1: Executable Fee+1c-Slip Taker ROI (95% Date-Clustered CI) & Paper Max Drawdown
p0_dd <- policy_tbl$paper_max_dd_pct[policy_tbl$policy == "P0_M4_PointEdge"]
fig1_df <- policy_tbl |>
  mutate(
    pol_lbl = factor(policy, levels = rev(names(policies))),
    gate_col = ifelse(!is.na(taker_ci_lo_pct) & taker_ci_lo_pct > 0 &
                        shafer_e_clus_taker > 20 & paper_max_dd_pct > p0_dd,
                      "Passes All 3 Gate Clauses", "Below Full Gate (or Exploratory)")
  )
p1_gg <- ggplot(fig1_df, aes(x = taker_net_roi_pct, y = pol_lbl, color = gate_col)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "#94a3b8", linewidth = 0.7) +
  geom_errorbar(aes(xmin = taker_ci_lo_pct, xmax = taker_ci_hi_pct), width = 0.22, linewidth = 1.1, orientation = "y") +
  geom_point(size = 4.0) +
  geom_text(aes(label = sprintf("%+.2f%% | starts=%d | E=%.1f | DD=%.1f%%",
                                taker_net_roi_pct, n_starts, shafer_e_clus_taker, paper_max_dd_pct)),
            vjust = -1.2, size = 3.2, show.legend = FALSE) +
  scale_color_manual(values = c("Passes All 3 Gate Clauses" = "#10b981", "Below Full Gate (or Exploratory)" = "#38bdf8")) +
  labs(
    title = "EXP-086: Locked 2026 H2 KXMLBKS Executable Taker ROI (Fee + 1c Slippage)",
    subtitle = "Strictly H1-fitted M4 + 5-fold CVAP (ADR-075) | Start-clustered Shafer E_clus & 4,000-rep 95% CI",
    x = "Executable Net Taker ROI (%)", y = NULL, color = NULL
  ) +
  theme_cyber() + theme(legend.position = "bottom")

p1_ly <- plot_ly(fig1_df, x = ~taker_net_roi_pct, y = ~policy, type = "scatter", mode = "markers",
                 error_x = list(type = "data", symmetric = FALSE,
                                array = fig1_df$taker_ci_hi_pct - fig1_df$taker_net_roi_pct,
                                arrayminus = fig1_df$taker_net_roi_pct - fig1_df$taker_ci_lo_pct,
                                color = "#10b981"),
                 marker = list(size = 11, color = "#10b981"),
                 hovertemplate = "%{y}<br>Net Taker ROI: %{x:+.2f}%<br>Starts: %{customdata}<extra></extra>",
                 customdata = ~n_starts) |>
  layout(paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
         title = "EXP-086: Executable Net Taker ROI (%) by Policy",
         xaxis = list(title = "Net Taker ROI (%)", gridcolor = "#1e293b"),
         yaxis = list(title = "", gridcolor = "#1e293b"))
save_4assets(p1_gg, p1_ly, fig1_df, "fig_86_cvap_policy_roi_drawdown")

# Figure 2: Locked H2 CVAP Reliability Curve & Cross-Fold Uncertainty Ribbon
p2_gg <- ggplot(cal_bins, aes(x = mean_p_cvap)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#94a3b8") +
  geom_ribbon(aes(ymin = pmax(mean_p0 - mean_fold_sd, 0), ymax = pmin(mean_p1 + mean_fold_sd, 1)),
              fill = "#38bdf8", alpha = 0.22) +
  geom_line(aes(y = emp_rate, color = "Empirical H2 Outcome Rate"), linewidth = 1.1) +
  geom_point(aes(y = emp_rate, color = "Empirical H2 Outcome Rate"), size = 3.2) +
  geom_line(aes(y = mean_p_m4, color = "Raw M4 Probability"), linetype = "dotted", linewidth = 0.9) +
  scale_color_manual(values = c("Empirical H2 Outcome Rate" = "#10b981", "Raw M4 Probability" = "#f59e0b")) +
  labs(
    title = "EXP-086: Locked 2026 H2 KXMLBKS CVAP Reliability & Cross-Fold Uncertainty Band",
    subtitle = sprintf("H1-fitted 5-fold CVAP (n_H2 = %s quotes) | Ribbon = [p0 - fold_sd, p1 + fold_sd]",
                       format(nrow(q_h2), big.mark = ",")),
    x = "CVAP Calibrated Probability (p_cvap)", y = "Empirical Strike Hit Rate", color = NULL
  ) +
  theme_cyber() + theme(legend.position = "bottom")

p2_ly <- plot_ly(cal_bins, x = ~mean_p_cvap, y = ~emp_rate, type = "scatter", mode = "lines+markers",
                 name = "Empirical H2 Rate", line = list(color = "#10b981"),
                 hovertemplate = "p_cvap=%{x:.3f}<br>Emp=%{y:.3f}<br>width=%{customdata:.4f}<extra></extra>",
                 customdata = ~mean_width) |>
  add_trace(y = ~mean_p_cvap, name = "Perfect Calibration", mode = "lines",
            line = list(color = "#94a3b8", dash = "dash")) |>
  layout(paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
         title = "Locked 2026 H2 CVAP Reliability",
         xaxis = list(title = "p_cvap", gridcolor = "#1e293b"),
         yaxis = list(title = "Empirical Hit Rate", gridcolor = "#1e293b"))
save_4assets(p2_gg, p2_ly, cal_bins, "fig_86_cvap_reliability_width")

# Figure 3: Anytime-Valid Shafer Martingale E-Value Trajectories (log10 E_t)
p3_gg <- ggplot(traj_tbl, aes(x = day_idx, y = log10_e, color = policy)) +
  geom_hline(yintercept = 0, linetype = "dotted", color = "#64748b") +
  geom_hline(yintercept = log10(20), linetype = "dashed", color = "#f59e0b", linewidth = 0.8) +
  geom_line(linewidth = 1.05) +
  annotate("text", x = max(traj_tbl$day_idx) * 0.12, y = log10(20) + 0.15,
           label = "Shafer E = 20 (anytime p < 0.05)", color = "#f59e0b", size = 3.3, hjust = 0) +
  scale_color_manual(values = c(
    "P0_M4_PointEdge"  = "#94a3b8",
    "P1_HookZone_01K"  = "#f59e0b",
    "P2_CVAP_Mean"     = "#38bdf8",
    "P3_CVAP_Envelope" = "#a78bfa",
    "P4_CVAP_HookZone" = "#10b981"
  )) +
  labs(
    title = "EXP-086: Start-Clustered Anytime-Valid Shafer Martingale (log10 E_clus)",
    subtitle = "Valid linear composite per pitcher-start (f = 0.02, fee + 1c slippage Taker) | Dashed = E=20 (p<0.05)",
    x = "Locked 2026 H2 Trading Day Index", y = "log10(Start-Clustered Shafer E-Value)", color = NULL
  ) +
  theme_cyber() + theme(legend.position = "bottom")

p3_ly <- plot_ly(traj_tbl, x = ~day_idx, y = ~log10_e, color = ~policy, type = "scatter", mode = "lines",
                 hovertemplate = "%{fullData.name}<br>Day %{x}: log10(E)=%{y:.2f}<extra></extra>") |>
  layout(paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
         title = "Anytime-Valid Shafer Martingale (log10 E_t)",
         xaxis = list(title = "H2 Trading Day", gridcolor = "#1e293b"),
         yaxis = list(title = "log10(E_t)", gridcolor = "#1e293b"))
save_4assets(p3_gg, p3_ly, traj_tbl, "fig_86_shafer_evalue_equity_trajectories")

# -----------------------------------------------------------------------------
# 6. Write JSON Summary
# -----------------------------------------------------------------------------
cat("[6/6] Writing models/exp086_summary.json...\n")
summary_obj <- list(
  experiment = "EXP-086-LIVE-KXMLBKS-CVAP-EXECUTION",
  mode = mode_label,
  n_boot = n_boot,
  h1_n_quotes = nrow(q_h1),
  h1_n_dates = n_distinct(q_h1$game_date),
  h2_n_quotes = nrow(q_h2),
  h2_n_dates = n_distinct(q_h2$game_date),
  calibration = cal_summary,
  policies = policy_tbl
)
jsonlite::write_json(summary_obj, file.path(out_mod, "exp086_summary.json"), auto_unbox = TRUE, pretty = TRUE)
cat("=== EXP-086 COMPLETE ===\n")
