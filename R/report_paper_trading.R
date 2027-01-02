#!/usr/bin/env Rscript
# ==============================================================================
# Local-Only Paper-Trading Health & Circuit-Breaker Reporter (ADR-021 / ADR-051)
# ==============================================================================
# Reads gitignored `data/paper_trading/live_kprop_daily_settlement.parquet`
# and reports cumulative PnL, ROI, Sharpe, MaxDD, worst 5-day drawdown,
# depth-cap rate, and production circuit-breaker status (OK / WARN / HALT).
# ==============================================================================

suppressPackageStartupMessages({
  library(arrow)
  library(dplyr)
  library(tibble)
})

compute_paper_health <- function(daily_df,
                                 bankroll_init = 10000.0,
                                 dd_warn = -0.12,
                                 dd_halt = -0.25,
                                 dd5_warn = -0.08,
                                 e_kill_halt = 20.0) {
  req <- c("game_date", "n_orders", "n_settled", "settled_stake", "settled_pnl_usd")
  miss <- setdiff(req, names(daily_df))
  if (length(miss) > 0L) {
    stop(sprintf("daily_df missing required columns: %s", paste(miss, collapse = ", ")), call. = FALSE)
  }
  d <- daily_df |>
    as_tibble() |>
    mutate(game_date = as.Date(game_date)) |>
    filter(n_settled > 0L, settled_stake > 0) |>
    arrange(game_date)

  if (nrow(d) == 0L) {
    return(tibble(
      n_days = 0L, n_settled_orders = 0L, total_stake_usd = 0.0,
      cum_pnl_usd = 0.0, cum_roi = NA_real_, end_bankroll = bankroll_init,
      max_dd = 0.0, cur_dd = 0.0, cur_5d_dd = 0.0, worst_5d_dd = 0.0,
      ann_sharpe = NA_real_, avg_depth_cap_rate = NA_real_,
      avg_logloss = NA_real_, avg_brier = NA_real_, avg_pn_shadow_coverage = NA_real_,
      shafer_e_val = 1.0, shafer_kill_e = 1.0, shafer_norm = "none",
      circuit_status = "NO_DATA"
    ))
  }
  if (!all(is.finite(as.numeric(d$settled_pnl_usd)))) {
    stop("daily_df contains non-finite settled_pnl_usd values on settled days.", call. = FALSE)
  }

  d <- d |>
    mutate(
      eod_bankroll = bankroll_init + cumsum(settled_pnl_usd),
      sod_bankroll = lag(eod_bankroll, default = bankroll_init),
      daily_ret    = settled_pnl_usd / pmax(sod_bankroll, 1.0),
      peak         = cummax(pmax(eod_bankroll, bankroll_init)),
      dd           = (eod_bankroll - peak) / peak
    )

  # Rolling 5-active-day cumulative return / drawdown
  n_d <- nrow(d)
  w5 <- numeric(n_d)
  for (i in seq_len(n_d)) {
    j0 <- max(1L, i - 4L)
    b0 <- d$sod_bankroll[j0]
    w5[i] <- (d$eod_bankroll[i] - b0) / max(b0, 1.0)
  }
  worst_5d <- min(w5, 0.0)
  cur_5d   <- min(tail(w5, 1L), 0.0)
  max_dd   <- min(d$dd, 0.0)
  cur_dd   <- tail(d$dd, 1L)
  ann_sharpe <- if (n_d >= 5L && sd(d$daily_ret) > 0) {
    mean(d$daily_ret) / sd(d$daily_ret) * sqrt(180.0)
  } else NA_real_

  # ADR-085 / ADR-102 anytime-valid daily-clustered Shafer e-value:
  # Positive-edge wealth process (lambda=0.02) and negative-edge kill-switch
  # (lambda=0.20, Ville's inequality alpha=0.05 at E_kill >= 20).
  # Normalize binary $1 contracts by max payout max(settled_contracts, settled_stake)
  # so Z_d in [-1, 1] strictly with zero clamping (preserving E_H0[M_t] <= 1 even on
  # low-priced underdog wins). Legacy tables lacking contract counts fall back to
  # stake-bounded Z_d in [-1, 1].
  has_settled_c <- "settled_contracts" %in% names(d) &&
    all(is.finite(as.numeric(d$settled_contracts)) & as.numeric(d$settled_contracts) > 0)
  has_total_c <- !has_settled_c && "total_contracts" %in% names(d) &&
    all(is.finite(as.numeric(d$total_contracts)) & as.numeric(d$total_contracts) > 0) &&
    (!("n_pending" %in% names(d)) || all(coalesce(as.integer(d$n_pending), 0L) == 0L))

  if (has_settled_c) {
    denom <- pmax(as.numeric(d$settled_contracts), as.numeric(d$settled_stake), 1e-9)
    day_z <- pmin(pmax(as.numeric(d$settled_pnl_usd) / denom, -1.0), 1.0)
    shafer_norm <- "payout"
  } else if (has_total_c) {
    denom <- pmax(as.numeric(d$total_contracts), as.numeric(d$settled_stake), 1e-9)
    day_z <- pmin(pmax(as.numeric(d$settled_pnl_usd) / denom, -1.0), 1.0)
    shafer_norm <- "payout"
  } else {
    day_z <- pmin(pmax(as.numeric(d$settled_pnl_usd) / pmax(as.numeric(d$settled_stake), 1e-9), -1.0), 1.0)
    shafer_norm <- "stake_bounded"
  }
  shafer_e_val  <- exp(sum(log(1.0 + 0.02 * day_z)))
  shafer_kill_e <- exp(sum(log(1.0 - 0.20 * day_z)))

  status <- if (cur_dd <= dd_halt || max_dd <= dd_halt || (n_d >= 10L && shafer_kill_e >= e_kill_halt)) {
    "HALT"
  } else if (cur_dd <= dd_warn || cur_5d <= dd5_warn) {
    "WARN"
  } else {
    "OK"
  }

  avg_dc <- if ("depth_cap_rate" %in% names(d)) mean(d$depth_cap_rate, na.rm = TRUE) else NA_real_
  w_mean <- function(col_name) {
    if (!(col_name %in% names(d))) return(NA_real_)
    vals <- as.numeric(d[[col_name]])
    w    <- as.numeric(d$n_settled)
    ok   <- is.finite(vals) & is.finite(w) & w > 0
    if (!any(ok)) NA_real_ else sum(vals[ok] * w[ok]) / sum(w[ok])
  }
  avg_ll <- w_mean("settled_logloss")
  avg_br <- w_mean("settled_brier")
  avg_pn <- w_mean("pn_shadow_coverage")

  tibble(
    n_days                 = n_d,
    n_settled_orders       = sum(d$n_settled),
    total_stake_usd        = sum(d$settled_stake),
    cum_pnl_usd            = sum(d$settled_pnl_usd),
    cum_roi                = sum(d$settled_pnl_usd) / sum(d$settled_stake),
    end_bankroll           = tail(d$eod_bankroll, 1L),
    max_dd                 = max_dd,
    cur_dd                 = cur_dd,
    cur_5d_dd              = cur_5d,
    worst_5d_dd            = worst_5d,
    ann_sharpe             = ann_sharpe,
    avg_depth_cap_rate     = avg_dc,
    avg_logloss            = avg_ll,
    avg_brier              = avg_br,
    avg_pn_shadow_coverage = avg_pn,
    shafer_e_val           = shafer_e_val,
    shafer_kill_e          = shafer_kill_e,
    shafer_norm            = shafer_norm,
    circuit_status         = status
  )
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  lake <- if (nzchar(Sys.getenv("MLBR_LAKE_ROOT", ""))) Sys.getenv("MLBR_LAKE_ROOT") else mlbr::default_lake()
  sum_path <- if (length(args) >= 1L) args[1] else file.path(lake, "data/paper_trading/live_kprop_daily_settlement.parquet")
  if (!file.exists(sum_path)) {
    cat(sprintf("No settlement summary found at %s yet.\n", sum_path))
    quit(save = "no", status = 0L)
  }
  h <- compute_paper_health(read_parquet(sum_path))
  series_lbl <- if (grepl("outs", basename(sum_path), ignore.case = TRUE)) "KXMLBOUTS" else "KXMLBKS"
  cat(sprintf("=== MLBR LIVE %s PAPER-TRADING HEALTH REPORT (LOCAL-ONLY) ===\n", series_lbl))
  cat(sprintf("Status: %s | Days: %d | Settled Orders: %d | Stake: $%.2f\n",
              h$circuit_status, h$n_days, h$n_settled_orders, h$total_stake_usd))
  cat(sprintf("Cum PnL: $%+.2f (ROI: %+.2f%%) | End Bankroll: $%.2f\n",
              h$cum_pnl_usd, h$cum_roi * 100, h$end_bankroll))
  cat(sprintf("Cur DD: %.2f%% | Max DD: %.2f%% | Worst 5d: %.2f%% | Ann Sharpe: %s | Depth-Cap Rate: %s\n",
              h$cur_dd * 100, h$max_dd * 100, h$worst_5d_dd * 100,
              ifelse(is.na(h$ann_sharpe), "NA", sprintf("%.2f", h$ann_sharpe)),
              ifelse(is.na(h$avg_depth_cap_rate), "NA", sprintf("%.1f%%", h$avg_depth_cap_rate * 100))))
  cat(sprintf("Shafer (%s): E_pos=%.3f | E_kill=%.3f (halt >= 20.0)\n",
              h$shafer_norm, h$shafer_e_val, h$shafer_kill_e))
  cat(sprintf("Calibration: LogLoss=%s | Brier=%s | PitchNet Shadow Coverage=%s\n",
              ifelse(is.na(h$avg_logloss), "NA", sprintf("%.4f", h$avg_logloss)),
              ifelse(is.na(h$avg_brier), "NA", sprintf("%.4f", h$avg_brier)),
              ifelse(is.na(h$avg_pn_shadow_coverage), "NA", sprintf("%.1f%%", h$avg_pn_shadow_coverage * 100))))
}