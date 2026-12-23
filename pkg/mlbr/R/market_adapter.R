#' Canonical Venue-Agnostic Prediction Market & Sportsbook Adapter Primitives
#'
#' Normalizes venue-specific odds/quotes, settlement rules, and fee schedules
#' (`kalshi`, `polymarket`, `betfair`/`exchange_net`, `pinnacle`/`decimal_book`)
#' into a single venue-agnostic canonical contract schema (`ADR-093`) with
#' strict fail-fast validation and `ADR-021` public-export column stripping.
#'
#' @name market_adapter
NULL

#' Return required column names for the canonical venue-agnostic market schema
#'
#' @return Character vector of canonical contract column names.
#' @export
mlbr_canonical_market_cols <- function() {
  c(
    "venue", "market_type", "game_pk", "official_date", "t_first_pitch",
    "side", "line", "contract_id", "outcome",
    "open_bid", "open_ask", "open_mid", "open_spread",
    "close_bid", "close_ask", "close_mid", "close_spread"
  )
}

#' Compute per-contract venue fee / expected upfront-equivalent cost drag
#'
#' @param venue Single non-NA character scalar: `"kalshi"`, `"polymarket"`,
#'   `"betfair"`, `"exchange_net"`, `"smarkets"`, `"matchbook"`, `"pinnacle"`,
#'   `"decimal_book"`, or `"sportsbook"`.
#' @param price Numeric vector of executable entry prices strictly in `(0, 1)`.
#' @param p_true Optional numeric vector of true/model win probabilities in `(0, 1)`
#'   used for net-win exchange commission drag (`commission_rate * p_true * (1 - price)`).
#'   Defaults to `price`.
#' @param fee_mult Kalshi taker fee multiplier (`ADR-023` canonical `0.5`).
#' @param commission_rate Net-win commission rate for exchange venues (default `0.02`).
#' @param taker_bps Flat taker fee in basis points for CLOB venues (default `0.0`).
#' @return Numeric vector of expected fee per `$1` notional contract.
#' @export
mlbr_venue_fee <- function(venue, price, p_true = price,
                           fee_mult = 0.5, commission_rate = 0.02, taker_bps = 0.0) {
  if (!is.character(venue) || length(venue) != 1L || is.na(venue)) {
    stop("`venue` must be a single non-NA character scalar", call. = FALSE)
  }
  venue <- tolower(venue)
  p <- as.numeric(price)
  if (length(p) == 0L) return(numeric(0L))
  if (any(!is.finite(p) | p <= 0.0 | p >= 1.0)) {
    stop("`price` must be finite and strictly in (0, 1)", call. = FALSE)
  }
  pt <- as.numeric(p_true)
  if (length(pt) == 1L && length(p) > 1L) pt <- rep(pt, length(p))
  if (length(pt) != length(p) || any(!is.finite(pt) | pt <= 0.0 | pt >= 1.0)) {
    stop("`p_true` must match `price` length and lie strictly in (0, 1)", call. = FALSE)
  }

  if (venue == "kalshi") {
    return(ceiling(100.0 * 0.07 * fee_mult * p * (1.0 - p)) / 100.0)
  } else if (venue == "polymarket") {
    return(p * (taker_bps / 10000.0))
  } else if (venue %in% c("betfair", "exchange_net", "smarkets", "matchbook")) {
    return(commission_rate * pt * (1.0 - p))
  } else if (venue %in% c("pinnacle", "decimal_book", "sportsbook")) {
    return(rep(0.0, length(p)))
  } else {
    stop(sprintf("Unsupported venue '%s' in mlbr_venue_fee()", venue), call. = FALSE)
  }
}

#' Compute realized binary contract PnL under venue-specific fee/commission rules
#'
#' @param venue Single non-NA character scalar venue identifier.
#' @param entry_price Numeric vector of executable ask prices strictly in `(0, 1)`.
#' @param outcome Integer/numeric vector strictly in `{0, 1}`.
#' @param qty Numeric vector of non-negative contract quantities (default `1.0`).
#' @param fee_mult Kalshi taker fee multiplier (`ADR-023` canonical `0.5`).
#' @param commission_rate Net-win commission rate for exchange venues (default `0.02`).
#' @param taker_bps Flat taker fee in basis points for CLOB venues (default `0.0`).
#' @return Named list with numeric vectors `pnl`, `cost`, and `fee`.
#' @export
mlbr_venue_settle <- function(venue, entry_price, outcome, qty = 1.0,
                              fee_mult = 0.5, commission_rate = 0.02, taker_bps = 0.0) {
  if (!is.character(venue) || length(venue) != 1L || is.na(venue)) {
    stop("`venue` must be a single non-NA character scalar", call. = FALSE)
  }
  venue <- tolower(venue)
  p <- as.numeric(entry_price)
  y <- as.numeric(outcome)
  q <- as.numeric(qty)
  if (length(p) == 0L) return(list(pnl = numeric(0L), cost = numeric(0L), fee = numeric(0L)))
  if (length(q) == 1L && length(p) > 1L) q <- rep(q, length(p))
  if (length(y) != length(p) || length(q) != length(p)) {
    stop("`entry_price`, `outcome`, and `qty` must have compatible lengths", call. = FALSE)
  }
  if (any(!is.finite(p) | p <= 0.0 | p >= 1.0)) {
    stop("`entry_price` must be finite and strictly in (0, 1)", call. = FALSE)
  }
  if (any(!is.finite(y) | !(y %in% c(0, 1)))) {
    stop("`outcome` must be strictly in {0, 1}", call. = FALSE)
  }
  if (any(!is.finite(q) | q < 0.0)) {
    stop("`qty` must be finite and non-negative", call. = FALSE)
  }

  if (venue %in% c("betfair", "exchange_net", "smarkets", "matchbook")) {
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

#' Convert European decimal odds to canonical `(0, 1)` binary contract quotes
#'
#' @param dec_yes Numeric vector of decimal odds for YES / Over / Home side (`> 1.0`).
#' @param dec_no Numeric vector of decimal odds for NO / Under / Away side (`> 1.0`).
#' @return Tibble with `yes_bid`, `yes_ask`, `yes_mid`, `spread`, and `overround`.
#' @export
mlbr_decimal_to_canonical <- function(dec_yes, dec_no) {
  dy <- as.numeric(dec_yes)
  dn <- as.numeric(dec_no)
  if (any(!is.finite(dy) | !is.finite(dn) | dy <= 1.0 | dn <= 1.0)) {
    stop("Decimal odds must be finite and strictly > 1.0", call. = FALSE)
  }
  yes_ask <- 1.0 / dy
  no_ask  <- 1.0 / dn
  overround <- (yes_ask + no_ask) - 1.0
  yes_bid <- pmin(pmax(1.0 - no_ask, 1e-4), yes_ask)
  yes_mid <- 0.5 * (yes_bid + yes_ask)
  tibble::tibble(
    yes_bid   = yes_bid,
    yes_ask   = yes_ask,
    yes_mid   = yes_mid,
    spread    = yes_ask - yes_bid,
    overround = overround
  )
}

#' Convert American moneyline/prop odds to implied executable ask probability
#'
#' @param american_odds Numeric vector of American odds (`|odds| >= 100`).
#' @return Numeric vector of implied probabilities in `(0, 1)`.
#' @export
mlbr_american_to_prob <- function(american_odds) {
  ao <- as.numeric(american_odds)
  if (any(!is.finite(ao) | abs(ao) < 100.0)) {
    stop("American odds must be finite with |odds| >= 100", call. = FALSE)
  }
  ifelse(ao > 0, 100.0 / (ao + 100.0), (-ao) / ((-ao) + 100.0))
}

#' Validate that a data frame conforms to the canonical venue-agnostic market schema
#'
#' @param df Data frame or tibble to validate.
#' @return Invisibly returns `TRUE`; throws an error on any schema or quote invariant violation.
#' @export
mlbr_validate_canonical_markets <- function(df) {
  missing_cols <- setdiff(mlbr_canonical_market_cols(), names(df))
  if (length(missing_cols) > 0L) {
    stop(sprintf("Canonical market table missing required columns: %s",
                 paste(missing_cols, collapse = ", ")), call. = FALSE)
  }
  if (nrow(df) > 0L) {
    bad_out <- !is.na(df$outcome) & !(df$outcome %in% c(0L, 1L))
    if (any(bad_out)) stop("Canonical market `outcome` must be in {0L, 1L, NA}", call. = FALSE)
    bad_oq <- is.finite(df$open_bid) & is.finite(df$open_ask) &
      (df$open_ask < df$open_bid - 1e-9 | df$open_bid <= 0 | df$open_ask >= 1)
    if (any(bad_oq)) stop("Canonical market has invalid open_bid/open_ask", call. = FALSE)
    bad_cq <- is.finite(df$close_bid) & is.finite(df$close_ask) &
      (df$close_ask < df$close_bid - 1e-9 | df$close_bid <= 0 | df$close_ask >= 1)
    if (any(bad_cq)) stop("Canonical market has invalid close_bid/close_ask", call. = FALSE)
  }
  invisible(TRUE)
}

#' Strip ADR-021 restricted raw ticker and raw quote columns before public Gold export
#'
#' Preserves explicit aggregate summary columns prefixed with `med_` or `mean_`,
#' while removing per-contract IDs, tickers, bids, asks, mids, spreads, and raw
#' execution prices.
#'
#' @param df Data frame or tibble to sanitize.
#' @return Data frame with restricted market columns removed.
#' @export
mlbr_strip_public_market_cols <- function(df) {
  drop_pat <- paste0(
    "^(contract_id|ticker|event_ticker|yes_price|no_price|mid|",
    "(?!med_|mean_).*(?:_bid|_ask|_mid|_px|_exec)|",
    "(open|close)_spread)$"
  )
  keep_cols <- names(df)[!grepl(drop_pat, names(df), perl = TRUE)]
  df[, keep_cols, drop = FALSE]
}
