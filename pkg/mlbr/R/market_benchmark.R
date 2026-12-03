# MLB club ids for the team codes used in Kalshi tickers.
KALSHI_TEAM_IDS <- c(
  ATH = 133L, ATL = 144L, AZ = 109L, BAL = 110L, BOS = 111L, CHC = 112L, CIN = 113L,
  CLE = 114L, COL = 115L, CWS = 145L, DET = 116L, HOU = 117L, KC = 118L, LAA = 108L,
  LAD = 119L, MIA = 146L, MIL = 158L, MIN = 142L, NYM = 121L, NYY = 147L, PHI = 143L,
  PIT = 134L, SD = 135L, SEA = 136L, SF = 137L, STL = 138L, TB = 139L, TEX = 140L,
  TOR = 141L, WSH = 120L
)

#' Parse Kalshi MLB game event tickers
#'
#' Tickers look like `KXMLBGAME-26JUL011235CWSBAL` (series, date, Eastern start time,
#' away code, home code) with an optional `G1`/`G2` doubleheader suffix.
#'
#' @param event_ticker Character vector of event tickers.
#' @return A data frame with one row per ticker. Fields that cannot be read are `NA`;
#'   `away_code` and `home_code` are `NA` unless both are MLB clubs.
#' @export
parse_kalshi_event_ticker <- function(event_ticker) {
  pattern <- "^([A-Z0-9]+)-([0-9]{2}[A-Z]{3}[0-9]{2})([0-9]{4})([A-Z]+?)(G[0-9])?$"
  parts <- regmatches(event_ticker, regexec(pattern, event_ticker, perl = TRUE))
  field <- function(i) vapply(parts, function(x) if (length(x)) x[i] else NA_character_, "")

  day <- field(3L)
  month <- match(substr(day, 3, 5), toupper(month.abb))
  ticker_date <- as.Date(ifelse(
    is.na(month), NA_character_,
    sprintf("20%s-%02d-%s", substr(day, 1, 2), month, substr(day, 6, 7))
  ))
  ticker_start <- as.POSIXct(paste(ticker_date, field(4L)),
                             format = "%Y-%m-%d %H%M", tz = "America/New_York")
  attr(ticker_start, "tzone") <- "UTC"

  # The two codes are not delimited: accept only a split into two known clubs.
  pair <- field(5L)
  codes <- names(KALSHI_TEAM_IDS)
  split_pair <- function(p) {
    away <- codes[!is.na(p) & startsWith(p, codes)]
    away <- away[substring(rep(p, length(away)), nchar(away) + 1L) %in% codes]
    if (length(away) != 1L) return(c(NA_character_, NA_character_))
    c(away, substring(p, nchar(away) + 1L))
  }
  teams <- vapply(pair, split_pair, character(2), USE.NAMES = FALSE)
  suffix <- field(6L)

  data.frame(
    event_ticker = event_ticker,
    series = sub("-.*$", "", event_ticker),
    ticker_date = ticker_date,
    ticker_start = ticker_start,
    away_code = teams[1L, ],
    home_code = teams[2L, ],
    game_number = suppressWarnings(as.integer(substring(suffix, 2L))),
    stringsAsFactors = FALSE
  )
}

#' Match Kalshi game events to MLB games and set the pre-game price cutoff
#'
#' A game matches on away club, home club and the Eastern date of a scheduled start
#' (or the official date); without a doubleheader suffix, a game never postponed is
#' preferred over a makeup, then the nearest start. Postponed rows can be matched, but the first pitch always
#' comes from the rows actually played; a resumed game starts at its original first
#' pitch. The cutoff is `lead_minutes` before the earlier of the ticker time and the
#' first pitch. All-Star and exhibition games are not matched.
#'
#' @param event_ticker Character vector of event tickers.
#' @param schedule Rows of the MLB schedule (`v_mlbmeta_schedule`).
#' @param lead_minutes Minutes between the price cutoff and the start.
#' @return One row per ticker with `game_pk`, `first_pitch`, `cutoff` (both UTC),
#'   `start_gap_min` (first pitch minus ticker time), `postponed` and `match_status`
#'   (`matched`, `not_two_clubs`, `no_scheduled_game` or `ambiguous`).
#' @export
match_kalshi_events <- function(event_ticker, schedule, lead_minutes = 30) {
  events <- parse_kalshi_event_ticker(event_ticker)
  parse_utc <- function(x) as.POSIXct(x, tz = "UTC", format = "%Y-%m-%dT%H:%M:%OSZ")

  sched <- schedule[schedule$game_type %in% c("R", "F", "D", "L", "W"), , drop = FALSE]
  sched$start <- parse_utc(sched$game_date)
  sched$eastern_date <- as.Date(format(sched$start, tz = "America/New_York", format = "%Y-%m-%d"))
  sched$off <- sched$status_detailed_state %in% c("Postponed", "Cancelled")

  played <- sched[!sched$off, , drop = FALSE]
  resumed <- parse_utc(played$resumed_from)
  starts <- pmin(as.numeric(played$start), as.numeric(resumed), na.rm = TRUE)
  first_pitch <- tapply(starts, as.character(played$game_pk), min)

  by_pair <- split(sched, paste(sched$teams_away_team_id, sched$teams_home_team_id))
  n <- nrow(events)
  game_pk <- rep(NA_integer_, n)
  pitch <- rep(NA_real_, n)
  postponed <- rep(NA, n)
  status <- rep("no_scheduled_game", n)
  status[is.na(events$away_code) | is.na(events$ticker_start)] <- "not_two_clubs"

  for (i in which(status != "not_two_clubs")) {
    cand <- by_pair[[paste(KALSHI_TEAM_IDS[[events$away_code[i]]],
                           KALSHI_TEAM_IDS[[events$home_code[i]]])]]
    if (is.null(cand)) next
    day <- events$ticker_date[i]
    cand <- cand[(cand$eastern_date == day | as.Date(cand$official_date) == day) &
                   as.character(cand$game_pk) %in% names(first_pitch), , drop = FALSE]
    if (!is.na(events$game_number[i])) {
      cand <- cand[cand$game_number == events$game_number[i], , drop = FALSE]
    }
    if (!nrow(cand)) next
    # An unsuffixed event belongs to the game scheduled that day, not to a makeup added to it.
    if (is.na(events$game_number[i])) {
      makeup <- cand$game_pk %in% sched$game_pk[sched$off]
      if (any(!makeup)) cand <- cand[!makeup, , drop = FALSE]
    }
    gap <- abs(as.numeric(cand$start) - as.numeric(events$ticker_start[i]))
    best <- unique(cand$game_pk[gap == min(gap)])
    if (length(best) > 1L) {
      status[i] <- "ambiguous"
      next
    }
    status[i] <- "matched"
    game_pk[i] <- best
    pitch[i] <- first_pitch[[as.character(best)]]
    postponed[i] <- any(sched$off[sched$game_pk == best])
  }

  first <- as.POSIXct(pitch, origin = "1970-01-01", tz = "UTC")
  ticker <- as.numeric(events$ticker_start)
  cutoff <- ifelse(is.na(pitch), NA_real_, pmin(pitch, ticker) - lead_minutes * 60)
  data.frame(
    events,
    game_pk = game_pk,
    first_pitch = first,
    cutoff = as.POSIXct(cutoff, origin = "1970-01-01", tz = "UTC"),
    start_gap_min = (pitch - ticker) / 60,
    postponed = postponed,
    match_status = status,
    stringsAsFactors = FALSE
  )
}

#' Kalshi quadratic taker fee
#'
#' Computes Kalshi's published quadratic taker fee for a contract priced at `price`
#' in dollars (`0 < price < 1`):
#' \deqn{\text{fee} = M \times 0.07 \times C \times P \times (1 - P)}
#' where `M` is the series `fee_multiplier` (`0.5` for `KXMLBGAME` and `KXMLBKS`)
#' and `C` is the number of contracts. When `round_up = TRUE`, the total fee is
#' rounded up to the nearest cent (`ceiling(100 * raw) / 100`).
#'
#' @param price Numeric vector of contract execution prices in dollars `[0, 1]`.
#' @param multiplier Series fee multiplier (`0.5` for MLB game/strikeout series).
#' @param contracts Number of contracts traded (`1L` by default).
#' @param round_up Logical; if `TRUE`, round up to the nearest cent (`$0.01`).
#' @return Numeric vector of total taker fees in dollars.
#' @export
kalshi_taker_fee <- function(price, multiplier = 0.5, contracts = 1L, round_up = TRUE) {
  if (!is.numeric(price)) stop("price must be numeric", call. = FALSE)
  if (!is.numeric(multiplier) || length(multiplier) != 1L || is.na(multiplier) || multiplier < 0) {
    stop("multiplier must be a single non-negative number", call. = FALSE)
  }
  if (!is.numeric(contracts) || length(contracts) != 1L || is.na(contracts) || contracts <= 0) {
    stop("contracts must be a single positive number", call. = FALSE)
  }
  p <- as.numeric(price)
  raw <- multiplier * 0.07 * contracts * p * (1.0 - p)
  raw[is.na(p) | p < 0 | p > 1] <- NA_real_
  if (isTRUE(round_up)) {
    # Guard against floating-point overshoot (e.g. 1.7500000000000002 -> 1.76)
    ceiling(round(100.0 * raw, 9L)) / 100.0
  } else {
    raw
  }
}

#' Kalshi quadratic maker fee
#'
#' Computes Kalshi's maker fee for resting limit orders priced at `price` in
#' dollars (`0 <= price <= 1`):
#' \deqn{\text{fee}_{\text{maker}} = r \times M \times 0.07 \times C \times P \times (1 - P)}
#' where `M` is the series `fee_multiplier` (`0.5` for MLB series) and `r` is the
#' series `maker_ratio` (`0.25` for `KXMLBGAME` which uses
#' `quadratic_with_maker_fees`, and `0.0` for `KXMLBKS` which uses `quadratic`
#' with zero maker fee).
#'
#' @param price Numeric vector of limit order execution prices in dollars `[0, 1]`.
#' @param multiplier Series fee multiplier (`0.5` for MLB series).
#' @param maker_ratio Ratio of maker fee to taker fee (`0.25` for `KXMLBGAME`,
#'   `0.0` for `KXMLBKS`).
#' @param contracts Number of contracts traded (`1L` by default).
#' @param round_up Logical; if `TRUE`, round up to the nearest cent (`$0.01`).
#' @return Numeric vector of total maker fees in dollars.
#' @export
kalshi_maker_fee <- function(price, multiplier = 0.5, maker_ratio = 0.25,
                             contracts = 1L, round_up = TRUE) {
  if (!is.numeric(maker_ratio) || length(maker_ratio) != 1L || is.na(maker_ratio) || maker_ratio < 0) {
    stop("maker_ratio must be a single non-negative number", call. = FALSE)
  }
  kalshi_taker_fee(
    price = price,
    multiplier = multiplier * maker_ratio,
    contracts = contracts,
    round_up = round_up
  )
}

#' Breakeven win probability for a Kalshi binary contract
#'
#' Given an execution price `price` in dollars (`0 < price < 1`), computes the
#' minimum true win probability \eqn{p^*} required for zero expected profit
#' after Kalshi taker or maker fees:
#' \deqn{p^* = P + \frac{\text{fee}(P, C)}{C}}
#' Because a winning contract pays `$1.00` gross and costs `P + fee/C`, expected
#' profit \eqn{p \cdot 1 - (P + \text{fee}/C) = 0} at \eqn{p = p^*}.
#'
#' @param price Numeric vector of contract execution prices in dollars `[0, 1]`.
#' @param role Execution role: `"taker"` (crossing the spread) or `"maker"`
#'   (resting a limit order).
#' @param multiplier Series fee multiplier (`0.5` for MLB series).
#' @param maker_ratio Ratio of maker fee to taker fee when `role = "maker"`
#'   (`0.25` for `KXMLBGAME`, `0.0` for `KXMLBKS`).
#' @param contracts Order size in contracts (`100L` by default to amortize
#'   cent-rounding realistically).
#' @param round_up Logical; if `TRUE`, apply Kalshi's cent-ceiling fee rounding.
#' @return Numeric vector of breakeven probabilities clipped to `[0, 1]`.
#' @export
kalshi_breakeven_prob <- function(price, role = c("taker", "maker"),
                                  multiplier = 0.5, maker_ratio = 0.25,
                                  contracts = 100L, round_up = TRUE) {
  role <- match.arg(role)
  fee <- if (role == "taker") {
    kalshi_taker_fee(price = price, multiplier = multiplier,
                     contracts = contracts, round_up = round_up)
  } else {
    kalshi_maker_fee(price = price, multiplier = multiplier,
                     maker_ratio = maker_ratio, contracts = contracts,
                     round_up = round_up)
  }
  out <- as.numeric(price) + fee / as.numeric(contracts)
  out[is.na(fee)] <- NA_real_
  pmin(pmax(out, 0.0), 1.0)
}


