# ==============================================================================
# Decoupled Multi-Venue Prediction Market & Sportsbook Adapter Layer
# ==============================================================================
# Normalizes venue-specific odds/quotes, settlement rules, and fee schedules
# (Kalshi, Polymarket, Betfair/Exchange Net-Win, Pinnacle/Decimal Books) into a
# single venue-agnostic canonical contract schema so downstream efficiency, CLV,
# correlation, and S2_Corr_Epistemic portfolio engines stay 100% venue-agnostic.
#
# Guardrails:
#   - ADR-021: `mlbr_strip_public_market_cols()` removes raw venue tickers /
#              contract IDs and raw quote prices before any Gold Parquet or
#              public `site/` export.
#   - ADR-023: Canonical 0.5x Kalshi taker fee schedule.
#   - ADR-091: Strict causal pre-game cutoff `pmin(sched_fp, actual_fp)`,
#              `n_mlb == n_ev` doubleheader exclusion, `<= 60 min` matching,
#              and zero-mismatch settlement verification.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(DBI)
})

CANONICAL_MARKET_COLS <- c(
  "venue", "market_type", "game_pk", "official_date", "t_first_pitch",
  "side", "line", "contract_id", "outcome",
  "open_bid", "open_ask", "open_mid", "open_spread",
  "close_bid", "close_ask", "close_mid", "close_spread"
)

# ------------------------------------------------------------------------------
# 1. Venue-Agnostic Fee & Odds Conversion Primitives
# ------------------------------------------------------------------------------

#' Compute per-contract venue fee / expected upfront-equivalent cost drag
#'
#' @param venue Character scalar: "kalshi", "polymarket", "betfair",
#'   "exchange_net", "pinnacle", "decimal_book".
#' @param price Numeric vector of executable entry prices strictly in (0, 1).
#' @param p_true Optional true/model win probability vector in (0, 1) used for
#'   net-win exchange commission drag (`commission_rate * p_true * (1 - price)`).
#'   Defaults to `price`.
#' @param fee_mult Numeric Kalshi fee multiplier (ADR-023 canonical = 0.5).
#' @param commission_rate Numeric net-win commission for exchange venues (e.g. 0.02).
#' @param taker_bps Numeric flat taker fee in bps for CLOB venues (e.g. Polymarket = 0).
#' @return Numeric vector of expected upfront-equivalent fee per $1 notional contract.
mlbr_venue_fee <- function(venue, price, p_true = price,
                           fee_mult = 0.5, commission_rate = 0.02, taker_bps = 0.0) {
  if (!is.character(venue) || length(venue) != 1L || is.na(venue)) {
    stop("`venue` must be a single non-NA character scalar")
  }
  venue <- tolower(venue)
  p <- as.numeric(price)
  if (length(p) == 0L) return(numeric(0L))
  if (any(!is.finite(p) | p <= 0.0 | p >= 1.0)) {
    stop("`price` must be finite and strictly in (0, 1)")
  }
  pt <- as.numeric(p_true)
  if (length(pt) == 1L && length(p) > 1L) pt <- rep(pt, length(p))
  if (length(pt) != length(p) || any(!is.finite(pt) | pt <= 0.0 | pt >= 1.0)) {
    stop("`p_true` must match `price` length and lie strictly in (0, 1)")
  }

  if (venue == "kalshi") {
    # ADR-023 canonical Kalshi taker fee: ceil(100 * 0.07 * fee_mult * p * (1 - p)) / 100
    return(ceiling(100.0 * 0.07 * fee_mult * p * (1.0 - p)) / 100.0)
  } else if (venue == "polymarket") {
    return(p * (taker_bps / 10000.0))
  } else if (venue %in% c("betfair", "exchange_net", "smarkets", "matchbook")) {
    # Expected net-win commission charged on winning profit (1 - p)
    return(commission_rate * pt * (1.0 - p))
  } else if (venue %in% c("pinnacle", "decimal_book", "sportsbook")) {
    # Vig is already embedded inside executable decimal ask (1 / decimal_odds)
    return(rep(0.0, length(p)))
  } else {
    stop(sprintf("Unsupported venue '%s' in mlbr_venue_fee()", venue))
  }
}

#' Compute net binary contract PnL under venue-specific fee/commission rules
#'
#' @param venue Character scalar venue identifier.
#' @param entry_price Numeric vector of executable ask prices strictly in (0, 1).
#' @param outcome Integer/numeric vector strictly in {0, 1}.
#' @param qty Numeric vector of non-negative contract quantities (default 1).
#' @param fee_mult Kalshi fee multiplier (ADR-023 = 0.5).
#' @param commission_rate Net-win commission rate for exchange venues.
#' @param taker_bps Flat taker bps for CLOB venues.
#' @return List with `pnl`, `cost`, `fee` numeric vectors.
mlbr_venue_settle <- function(venue, entry_price, outcome, qty = 1.0,
                              fee_mult = 0.5, commission_rate = 0.02, taker_bps = 0.0) {
  if (!is.character(venue) || length(venue) != 1L || is.na(venue)) {
    stop("`venue` must be a single non-NA character scalar")
  }
  venue <- tolower(venue)
  p <- as.numeric(entry_price)
  y <- as.numeric(outcome)
  q <- as.numeric(qty)
  if (length(p) == 0L) return(list(pnl = numeric(0L), cost = numeric(0L), fee = numeric(0L)))
  if (length(q) == 1L && length(p) > 1L) q <- rep(q, length(p))
  if (length(y) != length(p) || length(q) != length(p)) {
    stop("`entry_price`, `outcome`, and `qty` must have compatible lengths")
  }
  if (any(!is.finite(p) | p <= 0.0 | p >= 1.0)) {
    stop("`entry_price` must be finite and strictly in (0, 1)")
  }
  if (any(!is.finite(y) | !(y %in% c(0, 1)))) {
    stop("`outcome` must be strictly in {0, 1}")
  }
  if (any(!is.finite(q) | q < 0.0)) {
    stop("`qty` must be finite and non-negative")
  }

  if (venue %in% c("betfair", "exchange_net", "smarkets", "matchbook")) {
    # Commission applies strictly to positive net winnings
    gross_win <- ifelse(y == 1, 1.0 - p, 0.0)
    comm <- commission_rate * gross_win
    pnl_unit <- ifelse(y == 1, (1.0 - p) - comm, -p)
    cost_unit <- p
    fee_unit <- comm
  } else {
    fee_unit <- mlbr_venue_fee(venue, p, fee_mult = fee_mult,
                               commission_rate = commission_rate, taker_bps = taker_bps)
    cost_unit <- p + fee_unit
    pnl_unit <- y - cost_unit
  }
  list(pnl = q * pnl_unit, cost = q * cost_unit, fee = q * fee_unit)
}

#' Convert decimal odds (international sportsbooks) to canonical [0, 1] contract quotes
#'
#' @param dec_yes Numeric vector of decimal odds for YES / Over / Home side (> 1.0).
#' @param dec_no Numeric vector of decimal odds for NO / Under / Away side (> 1.0).
#' @return Tibble with `yes_bid`, `yes_ask`, `yes_mid`, `spread`, `overround`.
mlbr_decimal_to_canonical <- function(dec_yes, dec_no) {
  dy <- as.numeric(dec_yes)
  dn <- as.numeric(dec_no)
  if (any(!is.finite(dy) | !is.finite(dn) | dy <= 1.0 | dn <= 1.0)) {
    stop("Decimal odds must be finite and strictly > 1.0")
  }
  yes_ask <- 1.0 / dy
  no_ask  <- 1.0 / dn
  overround <- (yes_ask + no_ask) - 1.0
  # Guard against inverted bid > ask on arbitrage (negative overround) books
  yes_bid <- pmin(pmax(1.0 - no_ask, 1e-4), yes_ask)
  yes_mid <- 0.5 * (yes_bid + yes_ask)
  tibble(
    yes_bid   = yes_bid,
    yes_ask   = yes_ask,
    yes_mid   = yes_mid,
    spread    = yes_ask - yes_bid,
    overround = overround
  )
}

#' Convert American odds to implied executable ask probability
mlbr_american_to_prob <- function(american_odds) {
  ao <- as.numeric(american_odds)
  if (any(!is.finite(ao) | abs(ao) < 100.0)) {
    stop("American odds must be finite with |odds| >= 100")
  }
  ifelse(ao > 0, 100.0 / (ao + 100.0), (-ao) / ((-ao) + 100.0))
}

#' Validate that a data frame conforms to the canonical venue-agnostic market schema
mlbr_validate_canonical_markets <- function(df) {
  missing_cols <- setdiff(CANONICAL_MARKET_COLS, names(df))
  if (length(missing_cols) > 0L) {
    stop(sprintf("Canonical market table missing required columns: %s",
                 paste(missing_cols, collapse = ", ")))
  }
  if (nrow(df) > 0L) {
    bad_out <- !is.na(df$outcome) & !(df$outcome %in% c(0L, 1L))
    if (any(bad_out)) stop("Canonical market `outcome` must be in {0L, 1L, NA}")
    bad_oq <- is.finite(df$open_bid) & is.finite(df$open_ask) &
      (df$open_ask < df$open_bid - 1e-9 | df$open_bid <= 0 | df$open_ask >= 1)
    if (any(bad_oq)) stop("Canonical market has invalid open_bid/open_ask")
    bad_cq <- is.finite(df$close_bid) & is.finite(df$close_ask) &
      (df$close_ask < df$close_bid - 1e-9 | df$close_bid <= 0 | df$close_ask >= 1)
    if (any(bad_cq)) stop("Canonical market has invalid close_bid/close_ask")
  }
  invisible(TRUE)
}

#' Strip ADR-021 restricted raw ticker / raw quote columns before public Gold export
#'
#' Preserves explicit aggregate summary columns prefixed with `med_` / `mean_`,
#' while stripping all per-contract IDs, tickers, bids, asks, mids, spreads, and
#' raw execution prices.
mlbr_strip_public_market_cols <- function(df) {
  drop_pat <- paste0(
    "^(contract_id|ticker|event_ticker|yes_price|no_price|mid|",
    "(?!med_|mean_).*(?:_bid|_ask|_mid|_px|_exec)|",
    "(open|close)_spread)$"
  )
  keep_cols <- names(df)[!grepl(drop_pat, names(df), perl = TRUE)]
  df[, keep_cols, drop = FALSE]
}

# ------------------------------------------------------------------------------
# 2. Kalshi Pre-Game Adapter (KXMLBTOTAL, KXMLBF5TOTAL, KXMLBF5, KXMLBGAME)
# ------------------------------------------------------------------------------

#' Load & causally match Kalshi pre-game MLB markets to canonical schema
#'
#' Encapsulates all Kalshi-specific event ticker parsing, America/New_York HHMM
#' matching, n_mlb == n_ev doubleheader exclusion, pmin(sched_fp, actual_fp)
#' pre-game cutoff, and Open_T60m / Close_T1m candle extraction.
mlbr_kalshi_load_pregame_markets <- function(con, lake, games_df,
                                             series = c("KXMLBTOTAL", "KXMLBF5TOTAL", "KXMLBF5", "KXMLBGAME"),
                                             season_yy = "26",
                                             open_lead_sec = 3600L,
                                             close_lead_sec = 60L) {
  series <- match.arg(series)
  mkt_type_map <- c(
    KXMLBTOTAL   = "total",
    KXMLBF5TOTAL = "f5_total",
    KXMLBF5      = "f5_winner",
    KXMLBGAME    = "moneyline"
  )
  market_type <- unname(mkt_type_map[series])

  mkt_path <- sprintf("%s/data/raw/markets_history/kalshi/kalshi_market/series=%s/*.parquet", lake, series)
  cnd_path <- sprintf("%s/data/raw/markets_history/kalshi/kalshi_candle/series=%s/*.parquet", lake, series)

  mkts_raw <- DBI::dbGetQuery(con, sprintf("
    SELECT ticker, event_ticker, result, status,
           TRY_CAST(floor_strike AS DOUBLE) AS floor_strike
    FROM read_parquet('%s', union_by_name=true)
    WHERE ticker LIKE '%s-%s%%' AND status = 'finalized' AND result IN ('yes', 'no')
  ", mkt_path, series, season_yy)) |> as_tibble()

  if (nrow(mkts_raw) == 0L) {
    stop(sprintf("No finalized markets found for series=%s season_yy=%s", series, season_yy))
  }

  mon_map <- c(JAN = "01", FEB = "02", MAR = "03", APR = "04", MAY = "05", JUN = "06",
               JUL = "07", AUG = "08", SEP = "09", OCT = "10", NOV = "11", DEC = "12")
  prefix_re <- paste0("^", series, "-")

  mkts_parsed <- mkts_raw |>
    mutate(
      ev_body   = sub(prefix_re, "", event_ticker),
      yy        = substr(ev_body, 1, 2),
      mmm       = substr(ev_body, 3, 5),
      dd        = substr(ev_body, 6, 7),
      rest      = substr(ev_body, 8, nchar(ev_body)),
      has_hhmm  = grepl("^[0-9]{4}", rest),
      ev_hhmm   = ifelse(has_hhmm, substr(rest, 1, 4), "1200"),
      matchup   = ifelse(has_hhmm, substr(rest, 5, nchar(rest)), rest),
      suffix    = sub("^.*-", "", ticker),
      ev_date   = suppressWarnings(as.Date(sprintf("20%s-%s-%s", yy, unname(mon_map[mmm]), dd))),
      ev_ts_utc = as.numeric(as.POSIXct(
        sprintf("%s %s:%s:00", ev_date, substr(ev_hhmm, 1, 2), substr(ev_hhmm, 3, 4)),
        format = "%Y-%m-%d %H:%M:%S", tz = "America/New_York"
      )),
      outcome   = as.integer(result == "yes")
    ) |>
    filter(!is.na(ev_date), !(suffix %in% c("AL", "NL")))

  # Strictly causal 1-to-1 event matching (ADR-091):
  # Exclude ambiguous doubleheaders where n_mlb != n_ev on (date, matchup),
  # then pair 1-to-1 within <= 60 min without ever inspecting settlement results.
  ev_tbl <- mkts_parsed |>
    distinct(event_ticker, ev_date, ev_hhmm, ev_ts_utc, matchup) |>
    group_by(ev_date, matchup) |>
    mutate(n_ev = n()) |>
    ungroup()

  ev_matched <- games_df |>
    mutate(matchup = paste0(away_team, home_team)) |>
    group_by(official_date, matchup) |>
    mutate(n_mlb = n()) |>
    ungroup() |>
    inner_join(ev_tbl, by = c("official_date" = "ev_date", "matchup"), relationship = "many-to-many") |>
    filter(n_mlb == n_ev) |>
    mutate(dt_abs = abs(t_first_pitch - ev_ts_utc)) |>
    filter(dt_abs <= 3600) |>
    group_by(game_pk) |>
    slice_min(dt_abs, n = 1L, with_ties = FALSE) |>
    ungroup() |>
    group_by(event_ticker) |>
    slice_min(dt_abs, n = 1L, with_ties = FALSE) |>
    ungroup()

  contracts <- ev_matched |>
    inner_join(
      mkts_parsed |> dplyr::select(event_ticker, ticker, suffix, floor_strike, outcome),
      by = "event_ticker",
      relationship = "many-to-many"
    )

  if (series %in% c("KXMLBTOTAL", "KXMLBF5TOTAL")) {
    contracts <- contracts |>
      filter(is.finite(floor_strike)) |>
      mutate(side = "over", line = as.numeric(floor_strike))
  } else if (series == "KXMLBF5") {
    contracts <- contracts |>
      mutate(
        side = case_when(
          suffix == home_team ~ "home",
          suffix == away_team ~ "away",
          suffix == "TIE"     ~ "tie",
          TRUE                ~ NA_character_
        ),
        line = NA_real_
      ) |>
      filter(!is.na(side))
  } else if (series == "KXMLBGAME") {
    contracts <- contracts |>
      mutate(
        side = case_when(
          suffix == home_team ~ "home",
          suffix == away_team ~ "away",
          TRUE                ~ NA_character_
        ),
        line = NA_real_
      ) |>
      filter(!is.na(side))
  }

  # Temp table name without mutating caller's global RNG stream
  tmp_tbl <- gsub("[^A-Za-z0-9_]", "_", basename(tempfile(paste0("tmp_adapter_", tolower(series), "_"))))
  tkr_df <- contracts |> dplyr::select(game_pk, ticker, t_fp = t_first_pitch) |> distinct()
  DBI::dbWriteTable(con, tmp_tbl, tkr_df, overwrite = TRUE, temporary = TRUE)
  on.exit(try(DBI::dbRemoveTable(con, tmp_tbl), silent = TRUE), add = TRUE)

  # Note: Kalshi legacy integer columns (yes_bid_close / yes_ask_close) are in integer cents [0..100],
  # so >= 1 must divide by 100.0 (fixing 1-cent quote parsing).
  quotes <- DBI::dbGetQuery(con, sprintf("
    WITH raw_c AS (
      SELECT c.ticker, TRY_CAST(c.ts AS BIGINT) AS ts_c,
        COALESCE(TRY_CAST(c.yes_bid_close_dollars AS DOUBLE),
                 CASE WHEN TRY_CAST(c.yes_bid_close AS DOUBLE) >= 1 THEN TRY_CAST(c.yes_bid_close AS DOUBLE)/100.0
                      ELSE TRY_CAST(c.yes_bid_close AS DOUBLE) END) AS y_bid,
        COALESCE(TRY_CAST(c.yes_ask_close_dollars AS DOUBLE),
                 CASE WHEN TRY_CAST(c.yes_ask_close AS DOUBLE) >= 1 THEN TRY_CAST(c.yes_ask_close AS DOUBLE)/100.0
                      ELSE TRY_CAST(c.yes_ask_close AS DOUBLE) END) AS y_ask
      FROM read_parquet('%s', union_by_name=true) c
      INNER JOIN (SELECT DISTINCT ticker FROM %s) t ON c.ticker = t.ticker
    ),
    clean_c AS (
      SELECT ticker, ts_c, y_bid, y_ask
      FROM raw_c
      WHERE y_bid IS NOT NULL AND y_ask IS NOT NULL
        AND y_bid > 0.0 AND y_ask < 1.0 AND y_ask >= y_bid
    ),
    q_open AS (
      SELECT t.game_pk, t.ticker, c.y_bid AS open_bid, c.y_ask AS open_ask,
             0.5 * (c.y_bid + c.y_ask) AS open_mid, (c.y_ask - c.y_bid) AS open_spread,
             ROW_NUMBER() OVER (PARTITION BY t.game_pk, t.ticker ORDER BY c.ts_c DESC) AS rn
      FROM %s t INNER JOIN clean_c c ON t.ticker = c.ticker AND c.ts_c <= t.t_fp - %d
    ),
    q_close AS (
      SELECT t.game_pk, t.ticker, c.y_bid AS close_bid, c.y_ask AS close_ask,
             0.5 * (c.y_bid + c.y_ask) AS close_mid, (c.y_ask - c.y_bid) AS close_spread,
             ROW_NUMBER() OVER (PARTITION BY t.game_pk, t.ticker ORDER BY c.ts_c DESC) AS rn
      FROM %s t INNER JOIN clean_c c ON t.ticker = c.ticker AND c.ts_c <= t.t_fp - %d
    )
    SELECT t.game_pk, t.ticker,
           o.open_bid, o.open_ask, o.open_mid, o.open_spread,
           cl.close_bid, cl.close_ask, cl.close_mid, cl.close_spread
    FROM %s t
    LEFT JOIN q_open o ON t.game_pk = o.game_pk AND t.ticker = o.ticker AND o.rn = 1
    LEFT JOIN q_close cl ON t.game_pk = cl.game_pk AND t.ticker = cl.ticker AND cl.rn = 1
  ", cnd_path, tmp_tbl, tmp_tbl, as.integer(open_lead_sec),
     tmp_tbl, as.integer(close_lead_sec), tmp_tbl)) |> as_tibble()

  out <- contracts |>
    left_join(quotes, by = c("game_pk", "ticker")) |>
    transmute(
      venue         = "kalshi",
      market_type   = market_type,
      game_pk       = as.integer(game_pk),
      official_date = as.Date(official_date),
      t_first_pitch = as.numeric(t_first_pitch),
      side          = as.character(side),
      line          = as.numeric(line),
      contract_id   = as.character(ticker),
      outcome       = as.integer(outcome),
      open_bid      = as.numeric(open_bid),
      open_ask      = as.numeric(open_ask),
      open_mid      = as.numeric(open_mid),
      open_spread   = as.numeric(open_spread),
      close_bid     = as.numeric(close_bid),
      close_ask     = as.numeric(close_ask),
      close_mid     = as.numeric(close_mid),
      close_spread  = as.numeric(close_spread)
    )

  mlbr_validate_canonical_markets(out)
  out
}
