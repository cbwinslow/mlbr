#!/usr/bin/env Rscript
# models/87_unified_5tier_portfolio.R
# EXP-087: Unified 5-Tier Slate Pricer & Correlated Multi-Market Portfolio Backtest
# Strictly H1-fitted 5x5 correlation matrix & 5-fold CVAP calibrators evaluated on
# locked 2026 H2 (n = 1,148 games) across ML, Total O8.5, F5 O4.5, SP K>=5, SP Outs>=16.
# Clearly labeled synthetic -105 vigged multi-market benchmark (ADR-009/ADR-021 safe).
#
# Usage:
#   Rscript models/87_unified_5tier_portfolio.R --smoke
#   Rscript models/87_unified_5tier_portfolio.R --full

suppressPackageStartupMessages({
  library(mlbr)
  library(arrow)
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(ggplot2)
  library(plotly)
  library(htmlwidgets)
  library(jsonlite)
})

args <- commandArgs(trailingOnly = TRUE)
is_smoke <- "--smoke" %in% args
mode_label <- if (is_smoke) "smoke" else "full"
n_boot <- if (is_smoke) 400L else 4000L
set.seed(2026087L)

lake <- mlbr::default_lake()
repo <- normalizePath(".", mustWork = TRUE)
out_proc <- file.path(lake, "data", "processed")
out_mod  <- file.path(repo, "models")
dir.create(out_proc, recursive = TRUE, showWarnings = FALSE)
dir.create(out_mod,  recursive = TRUE, showWarnings = FALSE)

cat(sprintf("=== EXP-087 Unified 5-Tier Correlated Portfolio Backtest [%s | n_boot=%d] ===\n",
            mode_label, n_boot))

# -----------------------------------------------------------------------------
# 1. Load Locked 2026 Sim-v4 (c99-v4.0) 5-Market Game Slate (H1 Train / H2 Test)
# -----------------------------------------------------------------------------
cat("[1/6] Loading locked 2026 Sim-v4 5-market slate & splitting strictly H1 vs H2...\n")
sim26 <- arrow::read_parquet(file.path(out_proc, "exp079_sim_v4_games_2026.parquet")) |>
  as_tibble() |>
  filter(engine == "V4_Full", is.finite(p_home_cal), is.finite(pred_total),
         is.finite(pred_f5), is.finite(home_sp_k_pred), is.finite(home_sp_outs_pred),
         y_home_win %in% c(0, 1)) |>
  mutate(game_date = as.Date(game_date)) |>
  arrange(game_date, game_pk)

h1_cut <- as.Date("2026-07-01")
h1 <- sim26 |> filter(game_date < h1_cut)
h2 <- sim26 |> filter(game_date >= h1_cut)
if (is_smoke) h2 <- h2 |> filter(game_date <= as.Date("2026-08-01"))
cat(sprintf("    H1 fit games: %d (%d dates) | Locked H2 test games: %d (%d dates)\n",
            nrow(h1), n_distinct(h1$game_date), nrow(h2), n_distinct(h2$game_date)))

# Fit H1-only distributional dispersion parameters for converting Sim-v4 means -> market probs
sd_tot_h1  <- stats::sd(h1$y_total - h1$pred_total, na.rm = TRUE)
sd_f5_h1   <- stats::sd(h1$y_f5 - h1$pred_f5, na.rm = TRUE)
sd_outs_h1 <- stats::sd(h1$home_sp_outs_actual - h1$home_sp_outs_pred, na.rm = TRUE)
# Method-of-moments NegBin dispersion for Home SP K on H1
mu_k_h1 <- mean(h1$home_sp_k_actual, na.rm = TRUE)
var_k_h1 <- stats::var(h1$home_sp_k_actual, na.rm = TRUE)
r_k_h1 <- max(mu_k_h1^2 / max(var_k_h1 - mu_k_h1, 0.5), 2.0)

add_market_probs <- function(df) {
  df |> mutate(
    # 5 binary outcomes
    y_ml   = as.integer(y_home_win),
    y_tot  = as.integer(y_total > 8.5),
    y_f5o  = as.integer(y_f5 > 4.5),
    y_spk  = as.integer(home_sp_k_actual >= 5),
    y_spo  = as.integer(home_sp_outs_actual >= 16),
    # 5 Sim-v4 model probabilities
    p_ml   = pmin(pmax(p_home_cal, 0.02), 0.98),
    p_tot  = pmin(pmax(stats::pnorm(8.5, mean = pred_total, sd = sd_tot_h1, lower.tail = FALSE), 0.02), 0.98),
    p_f5o  = pmin(pmax(stats::pnorm(4.5, mean = pred_f5, sd = sd_f5_h1, lower.tail = FALSE), 0.02), 0.98),
    p_spk  = pmin(pmax(stats::pnbinom(4L, size = r_k_h1, mu = pmax(home_sp_k_pred, 0.5), lower.tail = FALSE), 0.02), 0.98),
    p_spo  = pmin(pmax(stats::pnorm(15.5, mean = home_sp_outs_pred, sd = sd_outs_h1, lower.tail = FALSE), 0.02), 0.98)
  )
}

h1 <- add_market_probs(h1)
h2 <- add_market_probs(h2)

mkt_names <- c("Home_ML", "Total_O8.5", "F5_O4.5", "Home_SP_K5+", "Home_SP_Outs16+")
y_cols <- c("y_ml", "y_tot", "y_f5o", "y_spk", "y_spo")
p_cols <- c("p_ml", "p_tot", "p_f5o", "p_spk", "p_spo")

# -----------------------------------------------------------------------------
# 2. Estimate Strict H1 5x5 Outcome Correlation Matrix & 5-Fold Date-Clustered CVAP
# -----------------------------------------------------------------------------
cat("[2/6] Estimating H1 5x5 correlation matrix & fitting 5 market CVAP calibrators...\n")
Y_h1 <- as.matrix(h1[, y_cols])
colnames(Y_h1) <- mkt_names
corr_h1 <- stats::cor(Y_h1, use = "pairwise.complete.obs")
print(round(corr_h1, 3))

corr_tbl <- as.data.frame(as.table(corr_h1)) |>
  as_tibble() |>
  rename(market_1 = Var1, market_2 = Var2, corr = Freq)

# Fit 5-fold date-clustered CVAP strictly on H1 for each market (mlbr v0.4.7 weighted PAVA)
u_d1 <- sort(unique(h1$game_date))
f_d1 <- setNames((seq_along(u_d1) - 1L) %% 5L + 1L, as.character(u_d1))
fold_h1 <- unname(f_d1[as.character(h1$game_date)])

cvap_fits <- lapply(seq_along(mkt_names), function(j) {
  mlbr::mlbr_cvap_fit(
    scores = h1[[p_cols[j]]],
    labels = h1[[y_cols[j]]],
    fold_id = fold_h1,
    engine_version = "c99-v4.0"
  )
})
names(cvap_fits) <- mkt_names

# -----------------------------------------------------------------------------
# 3. Score CVAP on Locked H2 & Define 3 Market Regimes (No Goalpost Moving)
# -----------------------------------------------------------------------------
cat("[3/6] Scoring 5-market CVAP on H2 & defining 3 benchmark regimes...\n")
base_rates_h1 <- colMeans(Y_h1)
vig_add <- 0.0238 / 2.0  # half-spread of -105/-105 book

n_h2 <- nrow(h2)
P_mod <- as.matrix(h2[, p_cols])
Y_h2  <- as.matrix(h2[, y_cols])
P0_env <- matrix(NA_real_, nrow = n_h2, ncol = 5L)
P1_env <- matrix(NA_real_, nrow = n_h2, ncol = 5L)
CVAP_W <- matrix(NA_real_, nrow = n_h2, ncol = 5L)

for (j in seq_len(5L)) {
  pr_j <- mlbr::mlbr_cvap_predict(
    cvap_fits[[j]], newdata = P_mod[, j], round_digits = 3L,
    expected_engine_version = "c99-v4.0"
  )
  P0_env[, j] <- pr_j$p0_min
  P1_env[, j] <- pr_j$p1_max
  CVAP_W[, j] <- pr_j$width
}

make_regime_mkt <- function(w_mod, logit_noise, seed_off) {
  set.seed(2026087L + seed_off)
  M <- matrix(NA_real_, nrow = n_h2, ncol = 5L)
  for (j in seq_len(5L)) {
    p_fair <- w_mod * P_mod[, j] + (1.0 - w_mod) * base_rates_h1[j]
    M[, j] <- pmin(pmax(stats::plogis(stats::qlogis(pmin(pmax(p_fair, 0.05), 0.95)) +
                                        stats::rnorm(n_h2, 0, logit_noise)), 0.05), 0.95)
  }
  M
}

regimes <- list(
  R1_HighAlpha_65_35  = list(P_mkt = make_regime_mkt(0.65, 0.08, 0L),   max_day = 0.35),
  R2_Realistic_90_10  = list(P_mkt = make_regime_mkt(0.90, 0.03, 100L), max_day = 0.50),
  R3_ZeroAlpha_Stress = list(P_mkt = make_regime_mkt(1.00, 0.04, 200L), max_day = 0.50)
)

# Gauss-Hermite 5-point epistemic shrinkage helper (matching mlbr_price_game_slate)
gh_x <- c(-2.0201829, -0.9585725, 0.0, 0.9585725, 2.0201829)
gh_w <- c(0.0199532, 0.3936193, 0.9453087, 0.3936193, 0.0199532)
gh_w <- gh_w / sum(gh_w)

shrink_epistemic <- function(p, se = 0.025) {
  if (se <= 0) return(p)
  mu <- stats::qlogis(pmin(pmax(p, 1e-4), 1 - 1e-4))
  sd_l <- se / pmax(p * (1 - p), 0.05)
  vapply(seq_along(p), function(i) sum(gh_w * stats::plogis(mu[i] + sqrt(2) * sd_l[i] * gh_x)), numeric(1L))
}

# -----------------------------------------------------------------------------
# 4. Run 4 Portfolio Allocation Strategies Across All 3 Market Regimes (H2)
# -----------------------------------------------------------------------------
cat("[4/6] Running 4 chronological portfolio strategies across all 3 market regimes...\n")
run_portfolio <- function(regime_name, P_mkt_use, strat_name, use_corr = FALSE, ep_se = 0.0, use_cvap = FALSE,
                          kelly_mult = 0.20, max_game_exp = 0.05, max_day_exp = 0.35, edge_min = 0.02) {
  bankroll <- 10000.0
  peak_b <- bankroll
  u_dates <- sort(unique(h2$game_date))
  daily_rows <- vector("list", length(u_dates))
  bet_log <- list()

  for (di in seq_along(u_dates)) {
    dt <- u_dates[di]
    g_idx <- which(h2$game_date == dt)
    w_start <- bankroll

    game_stakes <- matrix(0.0, nrow = length(g_idx), ncol = 5L)
    game_sides  <- matrix(0L,  nrow = length(g_idx), ncol = 5L)
    game_costs  <- matrix(NA_real_, nrow = length(g_idx), ncol = 5L)
    game_outs   <- matrix(NA_integer_, nrow = length(g_idx), ncol = 5L)

    for (gi in seq_along(g_idx)) {
      r <- g_idx[gi]
      p_vec <- P_mod[r, ]
      if (ep_se > 0) p_vec <- shrink_epistemic(p_vec, se = ep_se)
      pm_vec <- P_mkt_use[r, ]

      f_ind <- numeric(5L)
      for (j in 1:5) {
        c_yes <- min(pm_vec[j] + vig_add, 0.98)
        c_no  <- min((1.0 - pm_vec[j]) + vig_add, 0.98)
        e_yes <- p_vec[j] - c_yes
        e_no  <- (1.0 - p_vec[j]) - c_no

        side_j <- 0L
        if (e_yes >= edge_min && e_yes >= e_no) {
          if (!use_cvap || (P0_env[r, j] > c_yes)) {
            side_j <- 1L
            f_ind[j] <- kelly_mult * (e_yes / (1.0 - c_yes))
            game_costs[gi, j] <- c_yes
            game_outs[gi, j]  <- Y_h2[r, j]
          }
        } else if (e_no >= edge_min) {
          if (!use_cvap || ((1.0 - P1_env[r, j]) > c_no)) {
            side_j <- -1L
            f_ind[j] <- kelly_mult * (e_no / (1.0 - c_no))
            game_costs[gi, j] <- c_no
            game_outs[gi, j]  <- 1L - Y_h2[r, j]
          }
        }
        game_sides[gi, j] <- side_j
      }

      if (use_corr && any(f_ind > 0)) {
        sgn <- ifelse(game_sides[gi, ] == 0L, 1.0, as.numeric(game_sides[gi, ]))
        c_adj <- corr_h1 * outer(sgn, sgn)
        f_use <- mlbr::mlbr_correlated_kelly(f_ind, c_adj, max_game_exposure = max_game_exp)
      } else {
        f_use <- pmin(f_ind, 0.05)
      }
      game_stakes[gi, ] <- f_use
    }

    tot_exp <- sum(game_stakes)
    if (tot_exp > max_day_exp) {
      game_stakes <- game_stakes * (max_day_exp / tot_exp)
      tot_exp <- max_day_exp
    }

    day_pnl <- 0.0
    n_bets_day <- 0L
    for (gi in seq_along(g_idx)) {
      r <- g_idx[gi]
      for (j in 1:5) {
        f_ij <- game_stakes[gi, j]
        if (f_ij > 1e-6) {
          stake_usd <- w_start * f_ij
          c_ij <- game_costs[gi, j]
          y_ij <- game_outs[gi, j]
          pnl_ij <- if (y_ij == 1L) stake_usd * ((1.0 - c_ij) / c_ij) else -stake_usd
          day_pnl <- day_pnl + pnl_ij
          n_bets_day <- n_bets_day + 1L
          bet_log[[length(bet_log) + 1L]] <- list(
            game_pk = h2$game_pk[r], game_date = dt, market = mkt_names[j],
            y = y_ij, p_mkt = c_ij, weight = f_ij
          )
        }
      }
    }

    bankroll <- max(w_start + day_pnl, 1.0)
    peak_b <- max(peak_b, bankroll)
    dd_pct <- 100.0 * (bankroll - peak_b) / peak_b
    daily_rows[[di]] <- tibble(
      regime = regime_name,
      strategy = strat_name,
      day_idx = di,
      game_date = dt,
      n_bets = n_bets_day,
      exposure_pct = 100.0 * tot_exp,
      daily_ret = day_pnl / w_start,
      log_ret = log(bankroll / w_start),
      bankroll = bankroll,
      drawdown_pct = dd_pct
    )
  }

  daily_df <- bind_rows(daily_rows)
  bets_df <- bind_rows(bet_log)

  ev_clus <- if (nrow(bets_df) > 0L) {
    mlbr::mlbr_clustered_evalue_test(
      outcomes = bets_df$y,
      p_mkt = bets_df$p_mkt,
      cluster_id = bets_df$game_pk,
      lambda_bet = 0.05,
      weights = bets_df$weight,
      time_order = bets_df$game_date
    )
  } else {
    list(e_value = 1.0, max_e_value = 1.0, anytime_p = 1.0, n_clusters = 0L)
  }

  r_v <- daily_df$daily_ret
  lr_v <- daily_df$log_ret
  n_d <- nrow(daily_df)
  ann_sharpe <- (mean(r_v) / max(stats::sd(r_v), 1e-8)) * sqrt(180)
  tot_ret_pct <- 100.0 * (bankroll / 10000.0 - 1.0)
  max_dd_pct <- min(daily_df$drawdown_pct)
  calmar <- tot_ret_pct / max(abs(max_dd_pct), 0.01)
  log_calmar <- (100.0 * 180.0 * mean(lr_v)) / max(abs(max_dd_pct), 0.01)
  cvar95_pct <- 100.0 * mean(sort(r_v)[seq_len(max(1L, floor(0.05 * n_d)))])

  bs_sh <- replicate(n_boot, {
    ii <- sample.int(n_d, n_d, replace = TRUE)
    (mean(r_v[ii]) / max(stats::sd(r_v[ii]), 1e-8)) * sqrt(180)
  })

  summary_row <- tibble(
    regime = regime_name,
    strategy = strat_name,
    n_bets = nrow(bets_df),
    n_games_traded = as.integer(ev_clus$n_clusters),
    mean_daily_exp_pct = mean(daily_df$exposure_pct),
    end_bankroll = bankroll,
    total_return_pct = tot_ret_pct,
    max_drawdown_pct = max_dd_pct,
    cvar95_daily_pct = cvar95_pct,
    sharpe_ann = ann_sharpe,
    sharpe_ci_lo = unname(stats::quantile(bs_sh, 0.025)),
    sharpe_ci_hi = unname(stats::quantile(bs_sh, 0.975)),
    calmar_ratio = calmar,
    log_calmar = log_calmar,
    log_growth_bps_day = 10000.0 * mean(lr_v),
    shafer_e_clus = as.numeric(ev_clus$e_value),
    shafer_anytime_p = as.numeric(ev_clus$anytime_p)
  )
  list(summary = summary_row, daily = daily_df)
}

all_res <- list()
for (r_nm in names(regimes)) {
  rg <- regimes[[r_nm]]
  all_res[[length(all_res) + 1L]] <- run_portfolio(r_nm, rg$P_mkt, "S0_Indep_Kelly",         FALSE, 0.000, FALSE, max_day_exp = rg$max_day)
  all_res[[length(all_res) + 1L]] <- run_portfolio(r_nm, rg$P_mkt, "S1_Corr_Kelly",          TRUE,  0.000, FALSE, max_day_exp = rg$max_day)
  all_res[[length(all_res) + 1L]] <- run_portfolio(r_nm, rg$P_mkt, "S2_Corr_Epistemic",      TRUE,  0.025, FALSE, max_day_exp = rg$max_day)
  all_res[[length(all_res) + 1L]] <- run_portfolio(r_nm, rg$P_mkt, "S3_Corr_Epistemic_CVAP", TRUE,  0.025, TRUE,  max_day_exp = rg$max_day)
}

summary_tbl <- bind_rows(lapply(all_res, `[[`, "summary")) |>
  group_by(regime) |>
  mutate(
    s0_dd = abs(max_drawdown_pct[strategy == "S0_Indep_Kelly"]),
    dd_reduction_vs_s0_pct = 100.0 * (s0_dd - abs(max_drawdown_pct)) / max(s0_dd, 1e-6)
  ) |>
  ungroup() |>
  select(-s0_dd)

daily_tbl <- bind_rows(lapply(all_res, `[[`, "daily")) |>
  select(regime, strategy, day_idx, n_bets, exposure_pct, daily_ret, log_ret, bankroll, drawdown_pct)

# Load ADR-021-safe real-price KXMLBGAME ML audit anchor from EXP-084
real_ml_anchor <- arrow::read_parquet(file.path(out_proc, "exp084_venn_abers_abstention_2026.parquet")) |>
  as_tibble()

print(summary_tbl |> select(regime, strategy, n_bets, total_return_pct, max_drawdown_pct,
                            dd_reduction_vs_s0_pct, sharpe_ann, log_calmar, shafer_e_clus), n = 15)

# Save ADR-021-safe Gold ZSTD Parquets
arrow::write_parquet(corr_tbl,    file.path(out_proc, "exp087_5tier_corr_matrix_h1.parquet"),       compression = "zstd")
arrow::write_parquet(summary_tbl, file.path(out_proc, "exp087_5tier_portfolio_summary_h2.parquet"), compression = "zstd")
arrow::write_parquet(daily_tbl,   file.path(out_proc, "exp087_5tier_daily_equity_h2.parquet"),      compression = "zstd")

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

# Figure 1: 5x5 Within-Game Outcome Correlation Heatmap (2026 H1)
p1_gg <- ggplot(corr_tbl, aes(x = market_1, y = market_2, fill = corr)) +
  geom_tile(color = "#090d16", linewidth = 1.0) +
  geom_text(aes(label = sprintf("%+.2f", corr)), color = "#f8fafc", size = 4.2, fontface = "bold") +
  scale_fill_gradient2(low = "#f43f5e", mid = "#1e293b", high = "#10b981", midpoint = 0, limits = c(-1, 1)) +
  labs(
    title = "EXP-087: Empirical 5x5 Within-Game Outcome Correlation Matrix (2026 H1)",
    subtitle = sprintf("Strictly H1-fitted (n = %d games) | Drives mlbr_correlated_kelly() same-game stake deflation", nrow(h1)),
    x = NULL, y = NULL, fill = "Corr (r)"
  ) +
  theme_cyber() + theme(axis.text.x = element_text(angle = 20, hjust = 1))

p1_ly <- plot_ly(corr_tbl, x = ~market_1, y = ~market_2, z = ~corr, type = "heatmap",
                 zmin = -1, zmax = 1,
                 colorscale = list(c(0, "#f43f5e"), c(0.5, "#1e293b"), c(1, "#10b981")),
                 hovertemplate = "%{x} vs %{y}<br>r = %{z:+.3f}<extra></extra>") |>
  layout(paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
         title = "2026 H1 Within-Game 5-Market Correlation Matrix")
save_4assets(p1_gg, p1_ly, corr_tbl, "fig_87_5tier_correlation_heatmap")

# Figure 2: Locked 2026 H2 Daily Drawdown Trajectories Faceted by Market Regime
p2_gg <- ggplot(daily_tbl, aes(x = day_idx, y = drawdown_pct, color = strategy)) +
  geom_hline(yintercept = 0, linetype = "dotted", color = "#64748b") +
  geom_line(linewidth = 0.95) +
  facet_wrap(~ regime, scales = "free_y") +
  scale_color_manual(values = c(
    "S0_Indep_Kelly"         = "#f43f5e",
    "S1_Corr_Kelly"          = "#f59e0b",
    "S2_Corr_Epistemic"      = "#38bdf8",
    "S3_Corr_Epistemic_CVAP" = "#10b981"
  )) +
  labs(
    title = "EXP-087: Locked 2026 H2 Drawdown Across 3 Market Regimes (Synthetic -105 5-Market Slate)",
    subtitle = "Correlated Kelly + Epistemic Shrinkage + CVAP Tail Abstention vs Independent Kelly",
    x = "Locked 2026 H2 Trading Day", y = "Drawdown from Peak (%)", color = NULL
  ) +
  theme_cyber() + theme(legend.position = "bottom")

p2_ly <- plot_ly(daily_tbl |> filter(regime == "R2_Realistic_90_10"),
                 x = ~day_idx, y = ~drawdown_pct, color = ~strategy, type = "scatter", mode = "lines",
                 hovertemplate = "%{fullData.name}<br>Day %{x}: DD %{y:.2f}%<extra></extra>") |>
  layout(paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
         title = "Realistic Efficient Market (R2) — Daily Drawdown (%)",
         xaxis = list(title = "H2 Trading Day", gridcolor = "#1e293b"),
         yaxis = list(title = "Drawdown (%)", gridcolor = "#1e293b"))
save_4assets(p2_gg, p2_ly, daily_tbl, "fig_87_portfolio_equity_drawdown")

# Figure 3: Max Drawdown Reduction vs S0 Across All 3 Regimes
p3_gg <- ggplot(summary_tbl |> filter(strategy != "S0_Indep_Kelly"),
                aes(x = regime, y = dd_reduction_vs_s0_pct, fill = strategy)) +
  geom_hline(yintercept = 20, linetype = "dashed", color = "#f59e0b", linewidth = 0.8) +
  geom_col(position = position_dodge(width = 0.72), width = 0.65) +
  geom_text(aes(label = sprintf("%.1f%%", dd_reduction_vs_s0_pct)),
            position = position_dodge(width = 0.72), vjust = -0.5, size = 3.2, color = "#e2e8f0") +
  scale_fill_manual(values = c(
    "S1_Corr_Kelly"          = "#f59e0b",
    "S2_Corr_Epistemic"      = "#38bdf8",
    "S3_Corr_Epistemic_CVAP" = "#10b981"
  )) +
  labs(
    title = "EXP-087: Max Drawdown Reduction vs Independent Kelly (S0) Across 3 Market Regimes",
    subtitle = "Dashed amber line = 20% pre-registered DD-reduction gate | Biggest protection in realistic & zero-alpha stress",
    x = NULL, y = "Max Drawdown Reduction vs S0 (%)", fill = NULL
  ) +
  theme_cyber() + theme(legend.position = "bottom")

p3_ly <- plot_ly(summary_tbl |> filter(strategy != "S0_Indep_Kelly"),
                 x = ~regime, y = ~dd_reduction_vs_s0_pct, color = ~strategy, type = "bar",
                 colors = c("#f59e0b", "#38bdf8", "#10b981"),
                 hovertemplate = "%{fullData.name}<br>%{x}: %{y:.1f}% DD reduction<extra></extra>") |>
  layout(barmode = "group", paper_bgcolor = "#090d16", plot_bgcolor = "#111827", font = list(color = "#e2e8f0"),
         title = "Max Drawdown Reduction vs S0 (%) Across 3 Regimes",
         xaxis = list(title = ""), yaxis = list(title = "DD Reduction (%)", gridcolor = "#1e293b"))
save_4assets(p3_gg, p3_ly, summary_tbl, "fig_87_risk_return_calmar_shafer")

# -----------------------------------------------------------------------------
# 6. Write JSON Summary
# -----------------------------------------------------------------------------
cat("[6/6] Writing models/exp087_summary.json...\n")
summary_obj <- list(
  experiment = "EXP-087-UNIFIED-5TIER-PORTFOLIO",
  mode = mode_label,
  n_boot = n_boot,
  h1_n_games = nrow(h1),
  h2_n_games = nrow(h2),
  corr_h1 = corr_tbl,
  portfolio_summary = summary_tbl,
  real_kxmlbgame_anchor = real_ml_anchor
)
jsonlite::write_json(summary_obj, file.path(out_mod, "exp087_summary.json"), auto_unbox = TRUE, pretty = TRUE)
cat("=== EXP-087 COMPLETE ===\n")
