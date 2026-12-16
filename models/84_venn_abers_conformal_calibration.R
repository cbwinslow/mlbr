#!/usr/bin/env Rscript
# models/84_venn_abers_conformal_calibration.R
# EXP-084: Venn-Abers Conformal Calibration & Abstention on Sim-v4 (c99-v4.0)
# Strictly ADR-021 compliant: exports ONLY aggregated calibration & abstention metrics.
#
# Usage:
#   Rscript models/84_venn_abers_conformal_calibration.R --smoke
#   Rscript models/84_venn_abers_conformal_calibration.R --full

suppressPackageStartupMessages({
  library(mlbr)
  library(DBI)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(arrow)
  library(data.table)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
  library(jsonlite)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
mode_label <- if (is_smoke) "smoke" else "full"
n_boot <- if (is_smoke) 400L else 4000L
set.seed(2026084L)

lake <- mlbr::default_lake()
repo <- normalizePath(".", mustWork = TRUE)
out_proc <- file.path(lake, "data", "processed")
out_mod  <- file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

cat(sprintf("=== EXP-084 Venn-Abers Conformal Calibration & Abstention [%s mode | n_boot=%d] ===\n",
            mode_label, n_boot))

# -----------------------------------------------------------------------------
# 1. Load Strictly Causal 2024-2025 Calibration Set & Locked 2026 Sim-v4 Games
# -----------------------------------------------------------------------------
cat("[1/5] Loading 2024-2025 calibration games & locked 2026 Sim-v4 (c99-v4.0) games...\n")
cal_df <- arrow::read_parquet(file.path(lake, "data/processed/game_simulation_backtest_2024_2025.parquet")) |>
  as_tibble() |>
  filter(is.finite(p_m4), is.finite(home_win))

g26 <- arrow::read_parquet(file.path(lake, "data/processed/exp079_sim_v4_games_2026.parquet")) |>
  as_tibble() |>
  filter(engine == "V4_Full", is.finite(p_home_raw), is.finite(y_home_win)) |>
  mutate(game_date = as.Date(game_date)) |>
  arrange(game_date, game_pk)

cat(sprintf("    Calibration (2024-2025): n = %d | Locked 2026 Sim-v4: n = %d (%d dates)\n",
            nrow(cal_df), nrow(g26), n_distinct(g26$game_date)))

# -----------------------------------------------------------------------------
# 2. Fit Inductive Venn-Abers Calibrators:
#    (a) Cross-Generator Diagnostic (2024-25 p_m4 -> 2026 V4_Full)
#    (b) Same-Generator Exact-Exchangeability Split (2026 H1 V4_Full -> locked 2026 H2 V4_Full)
# -----------------------------------------------------------------------------
cat("[2/5] Fitting Inductive Venn-Abers calibrators (cross-generator + same-generator H1->H2)...\n")
va_raw <- mlbr::mlbr_venn_abers_fit(cal_df$p_m4, cal_df$home_win, engine_version = "c99-v3-m4")
cal_temp_scores <- mlbr::mlbr_calibrate_sim_probs(cal_df$p_m4, hfa_logit = 0.138, beta_temp = 0.7140)
va_temp <- mlbr::mlbr_venn_abers_fit(cal_temp_scores, cal_df$home_win, engine_version = "c99-v3-m4-temp")

pred_va_raw  <- mlbr::mlbr_venn_abers_predict(va_raw,  g26$p_home_raw, round_digits = 3L)
pred_va_temp <- mlbr::mlbr_venn_abers_predict(va_temp, g26$p_home_cal, round_digits = 3L)

g26 <- g26 |>
  mutate(
    p_c0_raw     = pmin(pmax(p_home_raw, 1e-4), 1 - 1e-4),
    p_c1_adr069  = pmin(pmax(p_home_cal, 1e-4), 1 - 1e-4),
    p_c2_va_raw  = pmin(pmax(pred_va_raw$p_va, 1e-4), 1 - 1e-4),
    va_raw_p0    = pred_va_raw$p0,
    va_raw_p1    = pred_va_raw$p1,
    va_raw_w     = pred_va_raw$width,
    p_c3_va_temp = pmin(pmax(pred_va_temp$p_va, 1e-4), 1 - 1e-4),
    va_temp_p0   = pred_va_temp$p0,
    va_temp_p1   = pred_va_temp$p1,
    va_temp_w    = pred_va_temp$width
  )

# Same-generator exact-exchangeability test: calibrate on 2026 H1 V4_Full, test on locked 2026 H2 V4_Full
h1_26 <- g26 |> filter(game_date < as.Date("2026-07-01"))
h2_26 <- g26 |> filter(game_date >= as.Date("2026-07-01"))
va_same_gen <- mlbr::mlbr_venn_abers_fit(h1_26$p_home_raw, h1_26$y_home_win, engine_version = "c99-v4.0")
pred_h2_same <- mlbr::mlbr_venn_abers_predict(va_same_gen, h2_26$p_home_raw, round_digits = 3L,
                                              expected_engine_version = "c99-v4.0")
h2_26 <- h2_26 |>
  mutate(
    p_va_same = pmin(pmax(pred_h2_same$p_va, 1e-4), 1 - 1e-4),
    va_same_p0 = pred_h2_same$p0,
    va_same_p1 = pred_h2_same$p1,
    va_same_w  = pred_h2_same$width
  )
cat(sprintf("    Cross-gen mean width = %.4f | Same-gen H1->H2 (n_cal=%d, n_test=%d) mean width = %.4f\n",
            mean(g26$va_raw_w), nrow(h1_26), nrow(h2_26), mean(h2_26$va_same_w)))
cat(sprintf("    Same-gen H2 LogLoss: Raw=%.4f | ADR069=%.4f (ECE=%.4f) | VA_SameGen=%.4f (ECE=%.4f)\n",
            mean(-(h2_26$y_home_win * log(h2_26$p_c0_raw) + (1 - h2_26$y_home_win) * log(1 - h2_26$p_c0_raw))),
            mean(-(h2_26$y_home_win * log(h2_26$p_c1_adr069) + (1 - h2_26$y_home_win) * log(1 - h2_26$p_c1_adr069))),
            mlbr::mlbr_ece(h2_26$y_home_win, h2_26$p_c1_adr069),
            mean(-(h2_26$y_home_win * log(h2_26$p_va_same) + (1 - h2_26$y_home_win) * log(1 - h2_26$p_va_same))),
            mlbr::mlbr_ece(h2_26$y_home_win, h2_26$p_va_same)))

# -----------------------------------------------------------------------------
# 3. Locked 2026 Full-Season Calibration Audit (4,000-Rep Date-Clustered Boot)
# -----------------------------------------------------------------------------
cat("[3/5] Running locked 2026 calibration benchmark (4,000-rep date-clustered bootstrap)...\n")
ll_vec <- function(y, p) -(y * log(p) + (1 - y) * log(1 - p))
y26 <- g26$y_home_win
ll_ref <- ll_vec(y26, g26$p_c1_adr069)
d_idx <- split(seq_len(nrow(g26)), g26$game_date)
n_d <- length(d_idx)

eval_cal <- function(name, p_col) {
  p <- g26[[p_col]]
  ll_v <- ll_vec(y26, p)
  ll_m <- mean(ll_v)
  br_m <- mean((y26 - p)^2)
  ece_m <- mlbr::mlbr_ece(y26, p)
  auc_m <- mlbr::mlbr_auc(y26, p)

  if (p_col == "p_c1_adr069") {
    return(tibble(calibrator = name, n_games = nrow(g26), logloss = ll_m, brier = br_m,
                  ece = ece_m, auc = auc_m, delta_ll_vs_adr069_bps = 0.0,
                  ci_lo_bps = 0.0, ci_hi_bps = 0.0, p_improve = NA_real_))
  }
  dv <- ll_v - ll_ref
  ds <- vapply(d_idx, function(ii) sum(dv[ii]), numeric(1L))
  dn <- vapply(d_idx, length, integer(1L))
  est <- 10000.0 * sum(ds) / sum(dn)
  boots <- replicate(n_boot, {
    idx <- sample.int(n_d, n_d, replace = TRUE)
    10000.0 * sum(ds[idx]) / sum(dn[idx])
  })
  tibble(
    calibrator = name, n_games = nrow(g26), logloss = ll_m, brier = br_m,
    ece = ece_m, auc = auc_m, delta_ll_vs_adr069_bps = est,
    ci_lo_bps = unname(stats::quantile(boots, 0.025)),
    ci_hi_bps = unname(stats::quantile(boots, 0.975)),
    p_improve = mean(boots < 0)
  )
}

cal_bench <- bind_rows(
  eval_cal("C0_SimV4_Raw",        "p_c0_raw"),
  eval_cal("C1_ADR069_Temp",      "p_c1_adr069"),
  eval_cal("C2_VennAbers_Raw",    "p_c2_va_raw"),
  eval_cal("C3_VennAbers_Temp",   "p_c3_va_temp")
)
print(cal_bench)

# Reliability curve bins (deciles) for Fig 1
rel_df <- bind_rows(
  g26 |> mutate(bin = ntile(p_c1_adr069, 10L)) |> group_by(bin) |>
    summarise(method = "C1_ADR069_Temp", n = n(), pred = mean(p_c1_adr069), obs = mean(y_home_win),
              lo = mean(p_c1_adr069), hi = mean(p_c1_adr069), .groups = "drop"),
  g26 |> mutate(bin = ntile(p_c2_va_raw, 10L)) |> group_by(bin) |>
    summarise(method = "C2_VennAbers_Raw", n = n(), pred = mean(p_c2_va_raw), obs = mean(y_home_win),
              lo = mean(va_raw_p0), hi = mean(va_raw_p1), .groups = "drop")
)

# -----------------------------------------------------------------------------
# 4. Real 2026 Kalshi KXMLBGAME Conformal Abstention & Shafer E-Value Audit
# -----------------------------------------------------------------------------
cat("[4/5] Evaluating Venn-Abers Conformal Abstention & Shafer E-Value on 2026 KXMLBGAME (ADR-021)...\n")
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

gate <- as.data.table(arrow::read_parquet(file.path(lake, "data/processed/market_benchmark_gate_2026.parquet")))
actual_fp <- as.data.table(arrow::read_parquet(file.path(lake, "data/raw/mlbmeta/first_pitch-2026.parquet")))[
  , .(game_pk = as.integer(game_pk),
      actual_first_pitch = as.POSIXct(first_pitch_utc, tz = "UTC", format = "%Y-%m-%dT%H:%M:%OSZ"))
]
gate <- merge(gate, actual_fp, by = "game_pk", all.x = TRUE)
gate[, lead_hours := as.numeric(difftime(actual_first_pitch, cutoff, units = "hours"))]
gate[status == "included" & !is.na(lead_hours) & lead_hours > 12.0, status := "postponed_over_12h"]

hist_dir <- file.path(lake, "data/raw/markets_history/kalshi/kalshi_market")
mk_meta <- as.data.table(DBI::dbGetQuery(con, sprintf("
  SELECT ticker, event_ticker, result
  FROM read_parquet('%s/series=KXMLBGAME/*.parquet', hive_partitioning = true, union_by_name = true)
  WHERE event_ticker LIKE '%%-26%%'
", hist_dir)))

ev_parsed <- as.data.table(mlbr::parse_kalshi_event_ticker(unique(gate$event_ticker)))[
  , .(event_ticker, away_code, home_code)
]

gm <- merge(gate[series == "KXMLBGAME" & status == "included"], mk_meta[, .(ticker, result)], by = "ticker", all.x = TRUE)
gm <- merge(gm, ev_parsed, by = "event_ticker", all.x = TRUE)
gm[, `:=`(
  day = as.Date(day),
  q_mid = 0.5 * (bid + ask),
  spread = ask - bid,
  y_bin = fifelse(result == "yes", 1L, fifelse(result == "no", 0L, NA_integer_)),
  contract_code = sub("^.*-", "", ticker)
)]
gm[, is_home_contract := (contract_code == home_code)]

g26_join <- as.data.table(g26 |> select(game_pk, p_c1_adr069, p_c2_va_raw, va_raw_p0, va_raw_p1,
                                        p_c3_va_temp, va_temp_p0, va_temp_p1))
gm <- merge(gm, g26_join, by = "game_pk", all.x = FALSE)
gm <- gm[is.finite(q_mid) & q_mid > 0.05 & q_mid < 0.95 & !is.na(y_bin) & spread <= 0.10]

# Map home-win probabilities & conformal intervals [p0, p1] to contract perspective
gm[, `:=`(
  p_adr = fifelse(is_home_contract, p_c1_adr069, 1.0 - p_c1_adr069),
  p_va  = fifelse(is_home_contract, p_c2_va_raw, 1.0 - p_c2_va_raw),
  p0_c  = fifelse(is_home_contract, va_raw_p0,   1.0 - va_raw_p1),
  p1_c  = fifelse(is_home_contract, va_raw_p1,   1.0 - va_raw_p0)
)]
gm <- gm[order(day, game_pk, ticker)]
cat(sprintf("    Matched %d clean 2026 KXMLBGAME contracts across %d dates.\n",
            nrow(gm), uniqueN(gm$day)))

# Evaluate trading policies (YES buys at q_mid with maker fee; strictly aggregated!)
eval_policy <- function(label, keep_mask) {
  sub <- gm[keep_mask]
  n_tot <- nrow(gm)
  n_tr <- nrow(sub)
  if (n_tr < 10L) {
    return(tibble(policy = label, n_trades = n_tr, abstention_pct = 100.0 * (1 - n_tr / n_tot),
                  hit_rate = NA_real_, mean_edge_bps = NA_real_, maker_roi_pct = NA_real_,
                  taker_roi_pct = NA_real_, shafer_e_value = 1.0, shafer_max_e = 1.0,
                  shafer_anytime_p = 1.0))
  }
  fee_m <- mlbr::kalshi_maker_fee(sub$q_mid, contracts = 1L, round_up = TRUE)
  cost_m <- pmin(sub$q_mid + fee_m, 0.99)
  pnl_m <- sub$y_bin - cost_m
  roi_m <- 100.0 * sum(pnl_m) / sum(cost_m)

  fee_t <- mlbr::kalshi_taker_fee(sub$ask, contracts = 1L, round_up = TRUE)
  cost_t <- pmin(sub$ask + fee_t, 0.99)
  pnl_t <- sub$y_bin - cost_t
  roi_t <- 100.0 * sum(pnl_t) / sum(cost_t)

  # Anytime-valid Shafer e-value betting test at conservative 2% fractional stake
  ev <- mlbr::mlbr_evalue_betting_test(sub$y_bin, cost_m, lambda_bet = 0.02)
  tibble(
    policy = label,
    n_trades = n_tr,
    abstention_pct = 100.0 * (1.0 - n_tr / n_tot),
    hit_rate = mean(sub$y_bin),
    mean_edge_bps = 10000.0 * mean(sub$p_adr - sub$q_mid),
    maker_roi_pct = roi_m,
    taker_roi_pct = roi_t,
    shafer_e_value = ev$e_value,
    shafer_max_e = ev$max_e_value,
    shafer_anytime_p = ev$anytime_p
  )
}

policy_tbl <- bind_rows(
  eval_policy("ADR069 Point Edge >= 1%",    gm$p_adr - gm$q_mid >= 0.01),
  eval_policy("ADR069 Point Edge >= 3%",    gm$p_adr - gm$q_mid >= 0.03),
  eval_policy("ADR069 Point Edge >= 5%",    gm$p_adr - gm$q_mid >= 0.05),
  eval_policy("VA Conformal (p0 > mid)",    gm$p0_c  > gm$q_mid),
  eval_policy("VA Conformal (p0 > mid+2%)", gm$p0_c  > gm$q_mid + 0.02),
  eval_policy("VA Conformal (p0 > mid+4%)", gm$p0_c  > gm$q_mid + 0.04)
)
print(policy_tbl)

# Save strictly ADR-021-compliant aggregated Gold ZSTD Parquets
arrow::write_parquet(cal_bench,  file.path(out_proc, "exp084_venn_abers_calibration_2026.parquet"), compression = "zstd")
arrow::write_parquet(rel_df,     file.path(out_proc, "exp084_venn_abers_reliability_bins.parquet"), compression = "zstd")
arrow::write_parquet(policy_tbl, file.path(out_proc, "exp084_venn_abers_abstention_2026.parquet"),  compression = "zstd")

# -----------------------------------------------------------------------------
# 5. Generate 3 Dark Cyber 4-Asset Figures (.png, .rds, .parquet, .html)
# -----------------------------------------------------------------------------
cat("[5/5] Generating 3 Dark Cyber 4-asset figures...\n")
theme_cyber <- function() {
  theme_minimal(base_family = "sans") +
    theme(
      plot.background   = element_rect(fill = "#090d16", color = NA),
      panel.background  = element_rect(fill = "#111827", color = NA),
      panel.grid.major  = element_line(color = "#1e293b", linewidth = 0.4),
      panel.grid.minor  = element_blank(),
      text              = element_text(color = "#e2e8f0"),
      axis.text         = element_text(color = "#94a3b8"),
      plot.title        = element_text(color = "#38bdf8", face = "bold", size = 14),
      plot.subtitle     = element_text(color = "#cbd5e1", size = 10),
      legend.background = element_rect(fill = "#111827", color = NA),
      legend.text       = element_text(color = "#e2e8f0")
    )
}

save_4asset <- function(stem, gg, df, pl) {
  ggsave(file.path(out_mod, paste0(stem, ".png")), gg, width = 9.5, height = 5.6, dpi = 300, bg = "#090d16")
  saveRDS(gg, file.path(out_mod, paste0(stem, ".rds")))
  arrow::write_parquet(df, file.path(out_mod, paste0(stem, ".parquet")), compression = "zstd")
  htmlwidgets::saveWidget(pl, file.path(out_mod, paste0(stem, ".html")), selfcontained = TRUE)
}

# Fig 1: Reliability Diagram with Venn-Abers Conformal Bands [p0, p1]
gg1 <- ggplot(rel_df, aes(x = pred, y = obs, color = method)) +
  geom_abline(slope = 1, intercept = 0, color = "#94a3b8", linetype = "dashed") +
  geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.012, alpha = 0.75, linewidth = 0.9, orientation = "y") +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.8) +
  scale_color_manual(values = c("C1_ADR069_Temp" = "#38bdf8", "C2_VennAbers_Raw" = "#10b981"), name = NULL) +
  labs(
    title = "EXP-084: Locked 2026 Sim-v4 Reliability Curve & Venn-Abers [p0, p1] Bands",
    subtitle = "Decile predicted vs. realized Home Win Rate across 2,429 locked 2026 games (2024-2025 calibrated)",
    x = "Calibrated Win Probability (horizontal bars = Venn-Abers [p0, p1])", y = "Realized 2026 Win Rate"
  ) +
  theme_cyber()

pl1 <- plotly::plot_ly(
  rel_df, x = ~pred, y = ~obs, color = ~method, colors = c("#38bdf8", "#10b981"),
  type = "scatter", mode = "lines+markers",
  text = ~sprintf("%s | Bin %d<br>Pred: %.3f [%.3f, %.3f]<br>Obs: %.3f (n=%d)",
                  method, bin, pred, lo, hi, obs, n),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-084: 2026 Sim-v4 Reliability & Venn-Abers Bands", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Predicted Prob", gridcolor = "#1e293b"),
    yaxis = list(title = "Realized Win Rate", gridcolor = "#1e293b")
  )
save_4asset("fig_84_venn_abers_reliability", gg1, rel_df, pl1)

# Fig 2: Locked 2026 LogLoss Delta vs ADR-069 Temperature Calibrator
cb_plot <- cal_bench |> filter(calibrator != "C1_ADR069_Temp")
gg2 <- ggplot(cb_plot, aes(x = calibrator, y = delta_ll_vs_adr069_bps, fill = delta_ll_vs_adr069_bps < 0)) +
  geom_hline(yintercept = 0, color = "#94a3b8", linetype = "dashed") +
  geom_col(width = 0.5, show.legend = FALSE) +
  geom_errorbar(aes(ymin = ci_lo_bps, ymax = ci_hi_bps), width = 0.16, color = "#e2e8f0", linewidth = 0.9) +
  geom_text(aes(label = sprintf("%+.1f bps\nP(imp)=%.3f", delta_ll_vs_adr069_bps, p_improve)),
            vjust = ifelse(cb_plot$delta_ll_vs_adr069_bps < 0, 1.35, -0.4),
            color = "#e2e8f0", fontface = "bold", size = 3.5) +
  scale_fill_manual(values = c("TRUE" = "#10b981", "FALSE" = "#f43f5e")) +
  labs(
    title = "EXP-084: Locked 2026 LogLoss Delta vs. ADR-069 Temperature Calibrator",
    subtitle = sprintf("2,429 locked 2026 Sim-v4 games (%d-rep date-clustered 95%% CI)", n_boot),
    x = NULL, y = "LogLoss Change vs. ADR-069 (bps, negative = better)"
  ) +
  theme_cyber()

pl2 <- plotly::plot_ly(
  cb_plot, x = ~calibrator, y = ~delta_ll_vs_adr069_bps, type = "bar",
  marker = list(color = ifelse(cb_plot$delta_ll_vs_adr069_bps < 0, "#10b981", "#f43f5e")),
  error_y = list(type = "data", symmetric = FALSE,
                 array = cb_plot$ci_hi_bps - cb_plot$delta_ll_vs_adr069_bps,
                 arrayminus = cb_plot$delta_ll_vs_adr069_bps - cb_plot$ci_lo_bps, color = "#e2e8f0"),
  text = ~sprintf("%s<br>Delta: %+.1f bps [%.1f, %.1f]<br>P(imp)=%.3f | ECE=%.4f",
                  calibrator, delta_ll_vs_adr069_bps, ci_lo_bps, ci_hi_bps, p_improve, ece),
  hoverinfo = "text"
) |>
  plotly::layout(
    title = list(text = "EXP-084: 2026 LogLoss Delta vs ADR-069", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "", gridcolor = "#1e293b"),
    yaxis = list(title = "LogLoss Delta (bps)", gridcolor = "#1e293b")
  )
save_4asset("fig_84_calibration_delta_2026", gg2, cb_plot, pl2)

# Fig 3: KXMLBGAME Conformal Abstention vs Point-Edge Maker ROI & Shafer E-Value
pol_plot <- policy_tbl |> filter(!is.na(maker_roi_pct))
gg3 <- ggplot(pol_plot, aes(x = reorder(policy, maker_roi_pct), y = maker_roi_pct, fill = grepl("^VA", policy))) +
  geom_hline(yintercept = 0, color = "#94a3b8", linetype = "dashed") +
  geom_col(width = 0.6) +
  geom_text(aes(label = sprintf("%+.2f%% ROI | E=%.2f (n=%d, %.0f%% abstain)",
                                maker_roi_pct, shafer_e_value, n_trades, abstention_pct)),
            hjust = ifelse(pol_plot$maker_roi_pct >= 0, -0.05, 1.05),
            color = "#e2e8f0", fontface = "bold", size = 3.1) +
  coord_flip() +
  scale_fill_manual(values = c("TRUE" = "#10b981", "FALSE" = "#38bdf8"),
                    labels = c("FALSE" = "ADR-069 Point Edge", "TRUE" = "Venn-Abers Conformal"), name = NULL) +
  scale_y_continuous(expand = expansion(mult = c(0.25, 0.45))) +
  labs(
    title = "EXP-084: 2026 KXMLBGAME Conformal Abstention vs. Point-Edge Maker ROI",
    subtitle = "Aggregated maker ROI (%) and Shafer anytime-valid E-value (ADR-021 compliant)",
    x = NULL, y = "Realized Maker ROI (%)"
  ) +
  theme_cyber()

pl3 <- plotly::plot_ly(
  pol_plot, x = ~maker_roi_pct, y = ~policy, color = ~ifelse(grepl("^VA", policy), "Venn-Abers", "ADR-069"),
  colors = c("#38bdf8", "#10b981"), type = "bar", orientation = "h",
  text = ~sprintf("%+.2f%% ROI | E=%.2f | n=%d (%.1f%% abstain)", maker_roi_pct, shafer_e_value, n_trades, abstention_pct),
  textposition = "outside"
) |>
  plotly::layout(
    title = list(text = "EXP-084: KXMLBGAME Conformal Abstention ROI & Shafer E", font = list(color = "#38bdf8")),
    paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
    xaxis = list(title = "Maker ROI (%)", gridcolor = "#1e293b"),
    yaxis = list(title = "", gridcolor = "#1e293b")
  )
save_4asset("fig_84_conformal_abstention_roi", gg3, pol_plot, pl3)

summary_obj <- list(
  mode = mode_label,
  n_cal_2024_2025 = nrow(cal_df),
  n_test_2026 = nrow(g26),
  n_kxmlbgame_contracts = nrow(gm),
  mean_va_raw_width = mean(g26$va_raw_w),
  mean_va_temp_width = mean(g26$va_temp_w),
  same_gen_h2_bench = tibble(
    n_cal_h1 = nrow(h1_26),
    n_test_h2 = nrow(h2_26),
    mean_width_same = mean(h2_26$va_same_w),
    ll_raw_h2 = mean(ll_vec(h2_26$y_home_win, h2_26$p_c0_raw)),
    ll_adr069_h2 = mean(ll_vec(h2_26$y_home_win, h2_26$p_c1_adr069)),
    ece_adr069_h2 = mlbr::mlbr_ece(h2_26$y_home_win, h2_26$p_c1_adr069),
    ll_va_same_h2 = mean(ll_vec(h2_26$y_home_win, h2_26$p_va_same)),
    ece_va_same_h2 = mlbr::mlbr_ece(h2_26$y_home_win, h2_26$p_va_same)
  ),
  calibration_bench = cal_bench,
  abstention_policies = policy_tbl
)
jsonlite::write_json(summary_obj, file.path(out_mod, "exp084_summary.json"), auto_unbox = TRUE, pretty = TRUE)
cat("\n=== EXP-084 COMPLETE ===\n")
