#!/usr/bin/env Rscript
# ==============================================================================
# Spec 25 pre-scoring gate (EXP-025), part 1: markets, games and entry quotes
# Checks the inputs only. It never compares a price or a model with an outcome.
# Output: data/processed/market_benchmark_gate_2026.parquet (holds prices: local only)
# ==============================================================================
suppressPackageStartupMessages({
  library(mlbr); library(DBI); library(dplyr)
})

lake <- mlbr::default_lake()
con  <- mlbr::lake_duckdb(lake)
on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
invisible(DBI::dbExecute(con, "SET memory_limit = '12GB';"))
q <- function(sql) DBI::dbGetQuery(con, sql)

SERIES <- c("KXMLBGAME", "KXMLBKS")
history <- file.path(lake, "data/raw/markets_history/kalshi")
parquet <- function(table) {
  globs <- sprintf("'%s/%s/series=%s/*.parquet'", history, table, SERIES)
  sprintf("read_parquet([%s], hive_partitioning = true, union_by_name = true)",
          paste(globs, collapse = ", "))
}
utc <- function(x) as.POSIXct(x, tz = "UTC", format = "%Y-%m-%dT%H:%M:%OSZ")
check <- function(ok, label) {
  if (!isTRUE(ok)) stop("GATE FAILED: ", label, call. = FALSE)
  cat("PASS:", label, "\n")
}

# 1. Markets and games ---------------------------------------------------------
markets <- q(sprintf("
  SELECT series, ticker, event_ticker, result, close_time
  FROM %s WHERE event_ticker LIKE '%%-26%%'", parquet("kalshi_market")))
schedule <- q("
  SELECT DISTINCT game_pk, game_date, official_date, game_type, status_detailed_state,
         game_number, teams_away_team_id, teams_home_team_id, resumed_from,
         teams_home_is_winner, teams_away_is_winner
  FROM v_mlbmeta_schedule WHERE season = '2026'")
events <- match_kalshi_events(unique(markets$event_ticker), schedule)

d <- markets |>
  inner_join(select(events, -series), by = "event_ticker", relationship = "many-to-one") |>
  mutate(settled = result %in% c("yes", "no"))
stopifnot(nrow(d) == nrow(markets), !anyDuplicated(d$ticker))

# Two events can settle for one game (a market re-listed after a schedule change).
# Score the one whose ticker time is nearest the first pitch.
keep <- d |>
  filter(match_status == "matched", settled) |>
  distinct(series, game_pk, event_ticker, start_gap_min) |>
  arrange(abs(start_gap_min), event_ticker) |>
  group_by(series, game_pk)
duplicates <- keep |> filter(row_number() > 1L) |> pull(event_ticker)
duplicate_key <- paste(d$series, d$event_ticker) %in%
  paste(keep$series, keep$event_ticker)[keep$event_ticker %in% duplicates]

# 2. Entry quote: last one-minute bar in the 30 minutes up to the cutoff -------
cutoffs <- d |>
  filter(match_status == "matched") |>
  transmute(ticker, cutoff_epoch = as.numeric(cutoff))
duckdb::duckdb_register(con, "cutoffs", cutoffs)
quotes <- q(sprintf("
  WITH bar AS (
    SELECT c.ticker, CAST(c.ts AS BIGINT) AS ts,
           CAST(coalesce(nullif(c.yes_bid_close_dollars, ''), c.yes_bid_close) AS DOUBLE) AS bid,
           CAST(coalesce(nullif(c.yes_ask_close_dollars, ''), c.yes_ask_close) AS DOUBLE) AS ask,
           nullif(c.volume, '') AS volume
    FROM %s c
    JOIN cutoffs f ON f.ticker = c.ticker
     AND CAST(c.ts AS BIGINT) BETWEEN f.cutoff_epoch - 1800 AND f.cutoff_epoch
  )
  SELECT ticker, ts AS quote_ts, bid, ask, volume IS NOT NULL AS has_volume
  FROM bar
  QUALIFY row_number() OVER (PARTITION BY ticker ORDER BY ts DESC) = 1", parquet("kalshi_candle")))
check(!anyDuplicated(quotes$ticker), "one entry quote per market")

# 3. One status per market -----------------------------------------------------
d <- d |>
  mutate(duplicate = duplicate_key) |>
  left_join(quotes, by = "ticker", relationship = "one-to-one") |>
  mutate(
    day = as.Date(ifelse(is.na(first_pitch), as.character(ticker_date),
                         format(first_pitch, tz = "America/New_York", format = "%Y-%m-%d"))),
    window = case_when(day < as.Date("2026-03-25") ~ "before_season",
                       day <= as.Date("2026-06-30") ~ "development",
                       TRUE ~ "test"),
    outcome = case_when(settled ~ "yes_no", result %in% "scalar" ~ "scalar", TRUE ~ "unsettled"),
    status = case_when(
      match_status != "matched" ~ match_status,
      duplicate ~ "duplicate_event",
      utc(close_time) <= cutoff ~ "closed_before_cutoff",
      is.na(quote_ts) | is.na(bid) | is.na(ask) ~ "no_quote",
      bid <= 0 & ask >= 1 ~ "empty_book",
      TRUE ~ "included"
    )
  )
inc <- filter(d, status == "included")

check(all(inc$cutoff < inc$first_pitch), "every cutoff is before first pitch")

actual <- arrow::read_parquet(file.path(lake, "data/raw/mlbmeta/first_pitch-2026.parquet")) |>
  transmute(game_pk, actual = utc(first_pitch_utc))
timed <- left_join(inc, actual, by = "game_pk", relationship = "many-to-one")
lead_hours <- as.numeric(difftime(timed$actual, timed$cutoff, units = "hours"))
check(!anyNA(lead_hours) && all(lead_hours > 0),
      sprintf("every cutoff is before the actual first pitch (closest %.0f minutes)",
              60 * min(lead_hours)))
cat(sprintf("NOTE: %d markets (%d settled yes/no) were entered over 12 hours before their game was played\n",
            sum(lead_hours > 12), sum(lead_hours > 12 & timed$outcome == "yes_no")))
check(all(inc$quote_ts <= as.numeric(inc$cutoff) & inc$quote_ts >= as.numeric(inc$cutoff) - 1800),
      "every quote is at or before its cutoff and at most 30 minutes older")
check(all(inc$bid >= 0 & inc$ask <= 1 & inc$bid <= inc$ask),
      "every quote is a price between 0 and 1 with bid <= ask")
check(!anyDuplicated((d |> filter(match_status == "matched", settled, !duplicate) |>
                        distinct(series, game_pk, event_ticker))[c("series", "game_pk")]),
      "at most one settled event per game and series")

winners <- schedule |>
  filter(!status_detailed_state %in% c("Postponed", "Cancelled"),
         teams_home_is_winner | teams_away_is_winner) |>
  distinct(game_pk, home_won = teams_home_is_winner)
results <- d |>
  filter(series == "KXMLBGAME", match_status == "matched", settled) |>
  inner_join(winners, by = "game_pk", relationship = "many-to-one") |>
  mutate(agrees = result == ifelse((sub("^.*-", "", ticker) == home_code) == home_won, "yes", "no"))
check(nrow(results) == sum(d$series == "KXMLBGAME" & d$match_status == "matched" & d$settled) &&
        all(results$agrees),
      sprintf("all %d settled game-winner results agree with final scores", nrow(results)))

# 4. Coverage and exclusions ---------------------------------------------------
cat("\n--- markets by series, window, status and outcome\n")
print(as.data.frame(count(d, series, window, status, outcome)), row.names = FALSE)
cat("\n--- entry quotes by month (share of matched markets; spread in dollars)\n")
print(as.data.frame(
  d |> filter(match_status == "matched") |>
    group_by(series, month = format(day, "%Y-%m")) |>
    summarise(markets = n(), included = round(mean(status == "included"), 3),
              with_volume = round(mean(has_volume[status == "included"]), 3),
              median_spread = median((ask - bid)[status == "included"]),
              spread_over_10c = round(mean(((ask - bid) > 0.10)[status == "included"]), 3),
              .groups = "drop")
), row.names = FALSE)

out <- d |>
  select(series, ticker, event_ticker, game_pk, day, window, first_pitch, cutoff,
         status, outcome, quote_ts, bid, ask, has_volume)
path <- file.path(lake, "data/processed/market_benchmark_gate_2026.parquet")
arrow::write_parquet(out, path, compression = "zstd")
cat(sprintf("\nSaved %d markets to %s\n", nrow(out), path))
