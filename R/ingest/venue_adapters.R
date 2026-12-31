#!/usr/bin/env Rscript
# ==============================================================================
# International Multi-Venue Live Quote Adapters (Wave 5 / ADR-093 / ADR-094)
# ==============================================================================
# Read-only market discovery, L1 quote fetching, and canonical normalization for:
#   1. Polymarket (keyless public Gamma + CLOB REST APIs)
#   2. Pinnacle / Sharp Decimal Sportsbooks (via The Odds API v4, ${ODDS_API_KEY})
#   3. Cross-Venue Fee-Adjusted Line Shopping (Kalshi vs Polymarket vs Pinnacle vs Betfair)
#
# All normalized outputs conform strictly to `mlbr::mlbr_canonical_market_cols()`
# and pass `mlbr::mlbr_validate_canonical_markets()` (fail-fast).
# Strictly read-only: NEVER submits orders or mutates exchange accounts.
# ==============================================================================

suppressPackageStartupMessages({
  .libPaths(c("/mnt/storage/R/library", .libPaths()))
  library(mlbr)
  library(dplyr)
  library(tibble)
  library(jsonlite)
})

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0L) b else a

default_venue_http_get <- function(url, timeout_sec = 12) {
  if (!requireNamespace("httr2", quietly = TRUE)) {
    stop("Package `httr2` is required for live HTTP requests.", call. = FALSE)
  }
  req <- httr2::request(url) |>
    httr2::req_user_agent("mlbr-multi-venue-adapter/0.5.1 (read-only)") |>
    httr2::req_timeout(timeout_sec) |>
    httr2::req_retry(max_tries = 2L)
  resp <- httr2::req_perform(req)
  txt <- httr2::resp_body_string(resp)
  jsonlite::fromJSON(txt, simplifyVector = FALSE)
}

# ------------------------------------------------------------------------------
# 1. Polymarket Gamma & CLOB Public Read-Only Adapters (Keyless)
# ------------------------------------------------------------------------------

#' Discover active MLB markets from Polymarket Gamma REST API (read-only)
fetch_polymarket_mlb_markets <- function(limit = 50L,
                                         active_only = TRUE,
                                         http_get = default_venue_http_get) {
  closed_flag <- if (isTRUE(active_only)) "false" else "true"
  url <- sprintf("https://gamma-api.polymarket.com/events?tag_slug=mlb&closed=%s&limit=%d",
                 closed_flag, as.integer(limit))
  raw <- http_get(url)
  if (is.null(raw) || length(raw) == 0L) {
    return(tibble(
      event_title = character(), condition_id = character(), question = character(),
      slug = character(), yes_token_id = character(), no_token_id = character(),
      best_bid = numeric(), best_ask = numeric(),
      end_date_iso = character(), active = logical()
    ))
  }

  # Flatten /events payloads (each event has $markets) while still supporting flat market lists
  flat_mkts <- list()
  for (item in raw) {
    if (!is.null(item$markets) && is.list(item$markets)) {
      ev_title <- as.character(item$title %||% NA_character_)
      for (m in item$markets) {
        m$.event_title <- ev_title
        flat_mkts[[length(flat_mkts) + 1L]] <- m
      }
    } else {
      item$.event_title <- as.character(item$eventTitle %||% NA_character_)
      flat_mkts[[length(flat_mkts) + 1L]] <- item
    }
  }
  if (length(flat_mkts) == 0L) {
    return(tibble(
      event_title = character(), condition_id = character(), question = character(),
      slug = character(), yes_token_id = character(), no_token_id = character(),
      best_bid = numeric(), best_ask = numeric(),
      end_date_iso = character(), active = logical()
    ))
  }

  parse_token_vec <- function(x) {
    if (is.null(x)) return(character(0L))
    if (is.character(x) && length(x) == 1L && grepl("^\\[", trimws(x))) {
      return(as.character(jsonlite::fromJSON(x)))
    }
    as.character(unlist(x))
  }

  rows <- lapply(flat_mkts, function(m) {
    toks <- parse_token_vec(m$clobTokenIds)
    bid_v <- suppressWarnings(as.numeric(m$bestBid %||% NA_real_))
    ask_v <- suppressWarnings(as.numeric(m$bestAsk %||% NA_real_))
    # Fallback to outcomePrices if Gamma omits bestBid/bestAsk on thin markets
    if ((is.na(bid_v) || is.na(ask_v)) && !is.null(m$outcomePrices)) {
      op <- suppressWarnings(as.numeric(parse_token_vec(m$outcomePrices)))
      if (length(op) >= 1L && is.finite(op[1L]) && op[1L] > 0 && op[1L] < 1) {
        if (is.na(bid_v)) bid_v <- max(op[1L] - 0.01, 0.001)
        if (is.na(ask_v)) ask_v <- min(op[1L] + 0.01, 0.999)
      }
    }
    tibble(
      event_title  = as.character(m$.event_title %||% NA_character_),
      condition_id = as.character(m$conditionId %||% m$id %||% NA_character_),
      question     = as.character(m$question %||% NA_character_),
      slug         = as.character(m$slug %||% NA_character_),
      yes_token_id = if (length(toks) >= 1L) toks[1L] else NA_character_,
      no_token_id  = if (length(toks) >= 2L) toks[2L] else NA_character_,
      best_bid     = bid_v,
      best_ask     = ask_v,
      end_date_iso = as.character(m$endDateIso %||% m$endDate %||% NA_character_),
      active       = isTRUE(m$active %||% TRUE)
    )
  })
  bind_rows(rows)
}

#' Fetch L1 top-of-book quote from Polymarket CLOB orderbook (read-only, keyless)
fetch_polymarket_clob_book <- function(token_id, http_get = default_venue_http_get) {
  if (!is.character(token_id) || length(token_id) != 1L || !nzchar(token_id)) {
    stop("fetch_polymarket_clob_book(): `token_id` must be a non-empty character scalar.", call. = FALSE)
  }
  url <- sprintf("https://clob.polymarket.com/book?token_id=%s", utils::URLencode(token_id, reserved = TRUE))
  bk <- http_get(url)
  parse_side <- function(lvls, pick = c("max", "min")) {
    pick <- match.arg(pick)
    if (is.null(lvls) || length(lvls) == 0L) return(c(px = NA_real_, depth_usd = 0.0))
    pxs <- vapply(lvls, function(x) suppressWarnings(as.numeric(x$price %||% NA_real_)), numeric(1))
    szs <- vapply(lvls, function(x) suppressWarnings(as.numeric(x$size  %||% 0.0)), numeric(1))
    ok <- is.finite(pxs) & pxs > 0 & pxs < 1 & is.finite(szs) & szs >= 0
    if (!any(ok)) return(c(px = NA_real_, depth_usd = 0.0))
    best_px <- if (pick == "max") max(pxs[ok]) else min(pxs[ok])
    top_sz  <- sum(szs[ok & abs(pxs - best_px) < 1e-9])
    c(px = best_px, depth_usd = top_sz * best_px)
  }
  b <- parse_side(bk$bids, "max")
  a <- parse_side(bk$asks, "min")
  mid <- if (is.finite(b["px"]) && is.finite(a["px"])) 0.5 * (b["px"] + a["px"]) else NA_real_
  spr <- if (is.finite(b["px"]) && is.finite(a["px"])) a["px"] - b["px"] else NA_real_
  tibble(
    token_id      = token_id,
    best_bid      = unname(b["px"]),
    best_ask      = unname(a["px"]),
    bid_depth_usd = unname(b["depth_usd"]),
    ask_depth_usd = unname(a["depth_usd"]),
    mid           = mid,
    spread        = spr
  )
}

#' Normalize Polymarket markets (+ optional L1 CLOB books) into mlbr canonical schema
normalize_polymarket_to_canonical <- function(markets_df,
                                              books_df = NULL,
                                              market_type = "moneyline") {
  d <- as_tibble(markets_df)
  if (!is.null(books_df) && nrow(books_df) > 0L) {
    d <- d |>
      left_join(
        books_df |> transmute(yes_token_id = as.character(token_id),
                              clob_bid = best_bid, clob_ask = best_ask),
        by = "yes_token_id"
      ) |>
      mutate(
        best_bid = coalesce(clob_bid, best_bid),
        best_ask = coalesce(clob_ask, best_ask)
      )
  }
  d <- d |>
    filter(is.finite(best_bid), is.finite(best_ask), best_bid > 0, best_ask < 1, best_ask >= best_bid - 1e-9) |>
    mutate(
      mid_px = 0.5 * (best_bid + best_ask),
      spr_px = pmax(best_ask - best_bid, 0.0),
      off_dt = suppressWarnings(as.Date(substr(as.character(end_date_iso), 1L, 10L)))
    )

  out <- tibble(
    venue         = "polymarket",
    market_type   = as.character(market_type),
    game_pk       = if ("game_pk" %in% names(d)) as.integer(d$game_pk) else rep(NA_integer_, nrow(d)),
    official_date = d$off_dt,
    t_first_pitch = if ("t_first_pitch" %in% names(d)) as.numeric(d$t_first_pitch) else rep(NA_real_, nrow(d)),
    side          = if ("side" %in% names(d)) as.character(d$side) else rep("YES", nrow(d)),
    line          = if ("line" %in% names(d)) as.numeric(d$line) else rep(NA_real_, nrow(d)),
    contract_id   = as.character(d$yes_token_id %||% d$condition_id),
    outcome       = if ("outcome" %in% names(d)) as.integer(d$outcome) else rep(NA_integer_, nrow(d)),
    open_bid      = d$best_bid,
    open_ask      = d$best_ask,
    open_mid      = d$mid_px,
    open_spread   = d$spr_px,
    close_bid     = d$best_bid,
    close_ask     = d$best_ask,
    close_mid     = d$mid_px,
    close_spread  = d$spr_px
  )
  mlbr::mlbr_validate_canonical_markets(out)
  out
}

# ------------------------------------------------------------------------------
# 2. Pinnacle / Sharp Decimal Sportsbooks Adapter (The Odds API v4)
# ------------------------------------------------------------------------------

#' Fetch live MLB decimal odds from The Odds API v4 (requires ${ODDS_API_KEY})
fetch_odds_api_mlb_quotes <- function(sport = "baseball_mlb",
                                      regions = "eu,us",
                                      markets = "h2h,totals",
                                      bookmakers = "pinnacle,draftkings,fanduel",
                                      api_key = Sys.getenv("ODDS_API_KEY", ""),
                                      http_get = default_venue_http_get) {
  if (identical(http_get, default_venue_http_get) && !nzchar(api_key)) {
    stop("ODDS_API_KEY environment variable is required for live Odds API requests (never hardcode keys).", call. = FALSE)
  }
  url <- sprintf(
    "https://api.the-odds-api.com/v4/sports/%s/odds/?apiKey=%s&regions=%s&markets=%s&bookmakers=%s&oddsFormat=decimal",
    sport, utils::URLencode(api_key, reserved = TRUE), regions, markets, bookmakers
  )
  http_get(url)
}

#' Normalize The Odds API v4 decimal odds payload into mlbr canonical schema
normalize_odds_api_to_canonical <- function(raw_events,
                                            target_bookmaker = "pinnacle") {
  if (is.null(raw_events) || length(raw_events) == 0L) {
    empty <- tibble(
      venue = character(), market_type = character(), game_pk = integer(),
      official_date = as.Date(character()), t_first_pitch = numeric(),
      side = character(), line = numeric(), contract_id = character(),
      outcome = integer(),
      open_bid = numeric(), open_ask = numeric(), open_mid = numeric(), open_spread = numeric(),
      close_bid = numeric(), close_ask = numeric(), close_mid = numeric(), close_spread = numeric()
    )
    mlbr::mlbr_validate_canonical_markets(empty)
    return(empty)
  }

  target_bk <- tolower(target_bookmaker)
  rows <- list()
  for (ev in raw_events) {
    ev_id     <- as.character(ev$id %||% NA_character_)
    comm_iso  <- as.character(ev$commence_time %||% NA_character_)
    off_date  <- suppressWarnings(as.Date(substr(comm_iso, 1L, 10L)))
    t_fp      <- suppressWarnings(as.numeric(as.POSIXct(comm_iso, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")))
    home_team <- as.character(ev$home_team %||% "")
    away_team <- as.character(ev$away_team %||% "")
    bks <- ev$bookmakers %||% list()

    for (bk in bks) {
      bk_key <- tolower(as.character(bk$key %||% ""))
      if (nzchar(target_bk) && bk_key != target_bk) next
      mkts <- bk$markets %||% list()
      for (mk in mkts) {
        mkey <- tolower(as.character(mk$key %||% ""))
        outs <- mk$outcomes %||% list()
        if (length(outs) != 2L) next

        if (mkey == "h2h") {
          names_o <- vapply(outs, function(o) as.character(o$name %||% ""), character(1))
          prices  <- vapply(outs, function(o) suppressWarnings(as.numeric(o$price %||% NA_real_)), numeric(1))
          idx_h <- which(names_o == home_team)
          idx_a <- which(names_o == away_team)
          if (length(idx_h) != 1L || length(idx_a) != 1L) next
          q <- mlbr::mlbr_decimal_to_canonical(prices[idx_h], prices[idx_a])
          rows[[length(rows) + 1L]] <- tibble(
            venue = bk_key, market_type = "moneyline", game_pk = NA_integer_,
            official_date = off_date, t_first_pitch = t_fp,
            side = "HOME", line = NA_real_,
            contract_id = sprintf("%s:%s:h2h:HOME", bk_key, ev_id),
            outcome = NA_integer_,
            open_bid = q$yes_bid, open_ask = q$yes_ask, open_mid = q$yes_mid, open_spread = q$spread,
            close_bid = q$yes_bid, close_ask = q$yes_ask, close_mid = q$yes_mid, close_spread = q$spread
          )
        } else if (mkey == "totals") {
          names_o <- tolower(vapply(outs, function(o) as.character(o$name %||% ""), character(1)))
          prices  <- vapply(outs, function(o) suppressWarnings(as.numeric(o$price %||% NA_real_)), numeric(1))
          pts     <- vapply(outs, function(o) suppressWarnings(as.numeric(o$point %||% NA_real_)), numeric(1))
          idx_o <- which(names_o == "over")
          idx_u <- which(names_o == "under")
          if (length(idx_o) != 1L || length(idx_u) != 1L) next
          q <- mlbr::mlbr_decimal_to_canonical(prices[idx_o], prices[idx_u])
          rows[[length(rows) + 1L]] <- tibble(
            venue = bk_key, market_type = "total", game_pk = NA_integer_,
            official_date = off_date, t_first_pitch = t_fp,
            side = "OVER", line = pts[idx_o],
            contract_id = sprintf("%s:%s:totals:%.1f", bk_key, ev_id, pts[idx_o]),
            outcome = NA_integer_,
            open_bid = q$yes_bid, open_ask = q$yes_ask, open_mid = q$yes_mid, open_spread = q$spread,
            close_bid = q$yes_bid, close_ask = q$yes_ask, close_mid = q$yes_mid, close_spread = q$spread
          )
        }
      }
    }
  }

  out <- if (length(rows) == 0L) normalize_odds_api_to_canonical(list(), target_bookmaker) else bind_rows(rows)
  mlbr::mlbr_validate_canonical_markets(out)
  out
}

# ------------------------------------------------------------------------------
# 3. Cross-Venue Fee-Adjusted Line Shopping Helper
# ------------------------------------------------------------------------------

#' Compare fee-adjusted executable YES/NO costs & edges across multiple venues
compare_cross_venue_quotes <- function(canonical_df,
                                       p_model,
                                       kalshi_fee_mult = 0.5,
                                       betfair_comm = 0.02,
                                       poly_taker_bps = 0.0) {
  mlbr::mlbr_validate_canonical_markets(canonical_df)
  n <- nrow(canonical_df)
  pm <- as.numeric(p_model)
  if (length(pm) == 1L && n > 1L) pm <- rep(pm, n)
  if (length(pm) != n || any(!is.finite(pm) | pm <= 0 | pm >= 1)) {
    stop("compare_cross_venue_quotes(): `p_model` must be finite in (0, 1) and match nrow(canonical_df).", call. = FALSE)
  }

  yes_ask <- as.numeric(canonical_df$close_ask)
  no_ask  <- pmin(pmax(1.0 - as.numeric(canonical_df$close_bid), 1e-4), 1.0 - 1e-4)

  fee_yes <- numeric(n)
  fee_no  <- numeric(n)
  for (i in seq_len(n)) {
    v <- canonical_df$venue[i]
    fee_yes[i] <- mlbr::mlbr_venue_fee(v, yes_ask[i], p_true = pm[i],
                                       fee_mult = kalshi_fee_mult,
                                       commission_rate = betfair_comm,
                                       taker_bps = poly_taker_bps)
    fee_no[i]  <- mlbr::mlbr_venue_fee(v, no_ask[i], p_true = 1.0 - pm[i],
                                       fee_mult = kalshi_fee_mult,
                                       commission_rate = betfair_comm,
                                       taker_bps = poly_taker_bps)
  }

  canonical_df |>
    mutate(
      p_model       = pm,
      fee_yes       = fee_yes,
      fee_no        = fee_no,
      cost_yes      = yes_ask + fee_yes,
      cost_no       = no_ask + fee_no,
      edge_yes      = pm - cost_yes,
      edge_no       = (1.0 - pm) - cost_no,
      best_side     = if_else(edge_yes >= edge_no, "YES", "NO"),
      best_net_edge = pmax(edge_yes, edge_no)
    ) |>
    arrange(desc(best_net_edge))
}
