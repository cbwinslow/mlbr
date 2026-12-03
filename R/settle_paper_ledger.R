#!/usr/bin/env Rscript
# ==============================================================================
# mlbr Paper-Trading Settlement & Markout Audit CLI (EXP-028 / ADR-026)
# Reads append-only pre-game paper ledger (data/processed/paper_ledger/paper_ledger_YYYY.parquet),
# joins completed MLB outcomes post-hoc from v_retrosheet_games, and scores via
# mlbr::score_paper_ledger().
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

# Join actual completed MLB game outcomes from v_retrosheet_games
res_ml <- DBI::dbGetQuery(con, sprintf("
  SELECT GAME_ID AS game_id,
         CASE WHEN CAST(HOME_SCORE_CT AS INTEGER) > CAST(AWAY_SCORE_CT AS INTEGER) THEN 1 ELSE 0 END AS home_win
  FROM v_retrosheet_games
  WHERE SUBSTR(GAME_ID, 4, 4) = '%d'
    AND HOME_SCORE_CT IS NOT NULL AND AWAY_SCORE_CT IS NOT NULL
", season))

settled <- led |>
  inner_join(res_ml, by = "game_id") |>
  transmute(
    game_id, game_date, away_team, home_team, model_version,
    series = "KXMLBGAME",
    p_model = p_home_ml_v2,
    q_baseline = p_home_ml_v1,
    outcome = as.integer(home_win)
  )

if (nrow(settled) == 0L) {
  stop(sprintf("No completed games matched paper ledger for season %d.", season), call. = FALSE)
}

sc <- mlbr::score_paper_ledger(
  settled,
  min_edge = 0.025,
  spread_cents = 2L,
  as_haircut_cents = 0.5,
  contracts = 100L,
  start_bankroll = 10000
)

cat(sprintf("\n=== mlbr Paper-Trading Settlement Report (%d | %d settled games) ===\n", season, nrow(settled)))
print(as_tibble(sc$summary) |> mutate(across(where(is.numeric), ~ round(.x, 4))))

if (!is_smoke) {
  out_file <- file.path(lake, "data/processed/paper_ledger", sprintf("settled_%d.parquet", season))
  arrow::write_parquet(settled, out_file, compression = "zstd")
  cat(sprintf("\nSaved settled paper ledger: %s\n", out_file))
} else {
  cat("\nSMOKE PASS: Paper-trading settlement CLI verified cleanly.\n")
}
