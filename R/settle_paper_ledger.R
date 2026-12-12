#!/usr/bin/env Rscript
# ==============================================================================
# mlbr Paper-Trading Settlement, CLV, Live Drift & Circuit-Breaker CLI (v3.0 — EXP-042 CLV & Fill Audit)
# Reads append-only pre-game paper ledger (data/processed/paper_ledger/paper_ledger_YYYY.parquet),
# joins completed MLB outcomes post-hoc from v_retrosheet_games + slate_v3_kprop_ladder,
# scores via mlbr::score_paper_ledger(), reports live causal K/start drift delta_t,
# and evaluates the active mlbr::paper_drawdown_guardrail() circuit-breaker state.
#
# CLI:
#   Rscript R/settle_paper_ledger.R --season 2025
#   Rscript R/settle_paper_ledger.R --season 2025 --smoke
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(DBI); library(arrow); library(dplyr)
})

args <- commandArgs(trailingOnly = TRUE)
get_arg <- function(flag, default = NULL) {
  idx <- which(args == flag)
  if (length(idx) == 0L || idx[1] >= length(args)) return(default)
  args[idx[1] + 1L]
}

is_smoke <- "--smoke" %in% args
season   <- as.integer(get_arg("--season", "2025"))

lake <- mlbr::default_lake()
led_file <- file.path(lake, "data/processed/paper_ledger", sprintf("paper_ledger_%d.parquet", season))
if (!file.exists(led_file)) {
  stop(sprintf("Paper ledger not found: %s (run R/price_daily_slate.R --log-paper-ledger first)", led_file), call. = FALSE)
}

led <- arrow::read_parquet(led_file)
con <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

# 1. Join actual completed MLB game outcomes from v_retrosheet_games (KXMLBGAME)
res_ml <- DBI::dbGetQuery(con, sprintf("
  SELECT GAME_ID AS game_id,
         CASE WHEN CAST(HOME_SCORE_CT AS INTEGER) > CAST(AWAY_SCORE_CT AS INTEGER) THEN 1 ELSE 0 END AS home_win
  FROM v_retrosheet_games
  WHERE SUBSTR(GAME_ID, 4, 4) = '%d'
    AND HOME_SCORE_CT IS NOT NULL AND AWAY_SCORE_CT IS NOT NULL
", season))

has_real_quotes <- ("q_entry_ml" %in% names(led)) && any(is.finite(led$q_entry_ml))

settled_ml <- led |>
  inner_join(res_ml, by = "game_id") |>
  transmute(
    game_id, game_date, away_team, home_team, model_version,
    series = "KXMLBGAME",
    p_model = p_home_ml_v2,
    q_baseline = if (has_real_quotes) q_entry_ml else p_home_ml_v1,
    outcome = as.integer(home_win)
  )

if (nrow(settled_ml) == 0L) {
  stop(sprintf("No completed games matched paper ledger for season %d.", season), call. = FALSE)
}

if (!has_real_quotes) {
  # Review P1 #4: Refuse to report ROI / circuit-breaker state against synthetic v1 model probabilities
  cat(sprintf("\n=== mlbr Pre-Game Settlement [MODEL-VS-MODEL DIAGNOSTIC ONLY — NO MARKET QUOTES] (%d | %d games) ===\n",
              season, nrow(settled_ml)))
  cat("WARNING: `q_entry_ml` has 0 finite observed market quotes. ROI and circuit-breaker state are suppressed.\n")
  cat(sprintf("  v2 LogLoss = %.5f | v1 LogLoss = %.5f | Delta = %+.2f bps\n",
              mlbr::mlbr_logloss(settled_ml$outcome, settled_ml$p_model),
              mlbr::mlbr_logloss(settled_ml$outcome, settled_ml$q_baseline),
              10000 * (mlbr::mlbr_logloss(settled_ml$outcome, settled_ml$p_model) -
                       mlbr::mlbr_logloss(settled_ml$outcome, settled_ml$q_baseline))))
  cat(sprintf("  v2 Brier   = %.5f | v1 Brier   = %.5f\n",
              mlbr::mlbr_brier(settled_ml$outcome, settled_ml$p_model),
              mlbr::mlbr_brier(settled_ml$outcome, settled_ml$q_baseline)))
  sc_ml <- list(summary = tibble::tibble(
    mode = "MODEL_VS_MODEL_ONLY",
    n_games = nrow(settled_ml),
    ll_v2 = mlbr::mlbr_logloss(settled_ml$outcome, settled_ml$p_model),
    ll_v1 = mlbr::mlbr_logloss(settled_ml$outcome, settled_ml$q_baseline)
  ))
} else {
  sc_ml <- mlbr::score_paper_ledger(
    settled_ml |> filter(is.finite(q_baseline)),
    min_edge = 0.025,
    spread_cents = 2L,
    as_haircut_cents = 0.5,
    contracts = 100L,
    start_bankroll = 10000
  )
  cat(sprintf("\n=== mlbr Paper-Trading Settlement Report v3.0 (%d | %d settled ML games with real quotes) ===\n",
              season, nrow(settled_ml)))
  print(as_tibble(sc_ml$summary) |> mutate(across(where(is.numeric), ~ round(.x, 4))))
}

# 2. Settle KXMLBKS v3 Ladder Starts (model-vs-model diagnostic only when no market quotes exist)
p_v3 <- file.path(lake, "data/processed", sprintf("slate_v3_kprop_ladder_%d.parquet", season))
if (file.exists(p_v3)) {
  v3 <- arrow::read_parquet(p_v3) |>
    filter(game_id %in% unique(settled_ml$game_id))
  if (nrow(v3) > 0L) {
    v3_k <- v3 |>
      transmute(
        game_id, game_date = gdate,
        series = "KXMLBKS",
        p_model = p_ge_6,
        q_baseline = as.numeric(mlbr::kalshi_k_ladder_probs(mu_m4, theta = 90.0, thresholds = 6L)),
        outcome = as.integer(sp_actual_so >= 6L)
      )
    cat(sprintf("\n=== KXMLBKS v3 Ladder Diagnostic [MODEL-VS-MODEL ONLY] (%d matched starts | 6+ K rung) ===\n", nrow(v3_k)))
    cat(sprintf("  v3 LogLoss = %.5f | M4 LogLoss = %.5f | Delta = %+.2f bps\n",
                mlbr::mlbr_logloss(v3_k$outcome, v3_k$p_model),
                mlbr::mlbr_logloss(v3_k$outcome, v3_k$q_baseline),
                10000 * (mlbr::mlbr_logloss(v3_k$outcome, v3_k$p_model) -
                         mlbr::mlbr_logloss(v3_k$outcome, v3_k$q_baseline))))
    latest_delta <- tail(v3$delta_t[order(v3$gdate)], 1L)
    cat(sprintf("  Latest Causal League K-Drift delta_t : %+.5f (multiplier %.4fx)\n",
                latest_delta, exp(latest_delta)))
  }
}

# 3. Real-Quote CLV & Passive Fill-Rate Audit (v3.0 — ADR-040)
if (all(c("q_entry_ml", "q_close_ml", "fill_status") %in% names(led))) {
  clv_rows <- led |>
    inner_join(res_ml, by = "game_id") |>
    filter(is.finite(q_entry_ml), is.finite(q_close_ml), fill_status %in% c("FILLED", "UNFILLED"))
  if (nrow(clv_rows) > 0L) {
    clv_side <- ifelse(clv_rows$p_home_ml_v2 >= clv_rows$q_entry_ml, "YES", "NO")
    clv_lim  <- ifelse(clv_side == "YES", clv_rows$q_entry_ml, 1.0 - clv_rows$q_entry_ml)
    clv_rep  <- mlbr::kalshi_clv_summary(
      side = clv_side, limit_price = clv_lim,
      q_entry = clv_rows$q_entry_ml, q_close = clv_rows$q_close_ml,
      settle_val = as.numeric(clv_rows$home_win),
      game_date = clv_rows$game_date,
      filled = (clv_rows$fill_status == "FILLED"),
      is_taker = FALSE, n_boot = if (is_smoke) 100L else 1000L
    )
    cat("\n=== Real-Quote CLV & Passive Fill-Rate Audit (mlbr::kalshi_clv_summary) ===\n")
    print(as_tibble(clv_rep) |> mutate(across(where(is.numeric), ~ round(.x, 3))))
  } else {
    cat("\n=== Real-Quote CLV Audit: 0 rows with populated q_entry_ml/q_close_ml & FILLED/UNFILLED status ===\n")
  }
}

if (!is_smoke) {
  out_file <- file.path(lake, "data/processed/paper_ledger", sprintf("settled_%d.parquet", season))
  arrow::write_parquet(settled_ml, out_file, compression = "zstd")
  cat(sprintf("\nSaved settled paper ledger: %s\n", out_file))
} else {
  cat("\nSMOKE PASS: Paper-trading settlement CLI v3.0 (CLV + Fill Audit) verified cleanly.\n")
}
