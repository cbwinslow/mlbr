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

#' Score a settled paper-trading ledger under Taker and Maker execution
#'
#' Evaluates a data frame of settled pre-game predictions (`game_date`,
#' `p_model`, `q_baseline`, `outcome`, `series`) using proper scoring rules
#' (Brier score, log-loss) and exact Kalshi fee-adjusted Taker @ Ask vs.
#' Maker @ Mid PnL, ROI, and peak-to-trough bankroll drawdown.
#'
#' @param ledger Data frame containing `game_date`, `p_model`, `q_baseline`,
#'   `outcome` (`0`/`1`), and `series` (`"KXMLBGAME"` or `"KXMLBKS"`).
#' @param min_edge Minimum net edge (probability units) required to place a trade.
#' @param spread_cents Full bid-ask spread in cents (`2L` by default).
#' @param as_haircut_cents Maker adverse-selection markout haircut in cents (`0.5` by default).
#' @param contracts Order size in contracts per trade (`100L` by default).
#' @param start_bankroll Starting paper bankroll in dollars (`10000` by default).
#' @return A list with two data frames: `summary` (one row per execution role
#'   with `n_settled`, `brier_model`, `brier_base`, `ll_model`, `ll_base`,
#'   `n_trades`, `total_staked`, `net_pnl`, `net_roi_pct`, `max_dd_pct`) and
#'   `daily` (chronological daily PnL, cumulative equity, and drawdown by role).
#' @export
score_paper_ledger <- function(ledger, min_edge = 0.025, spread_cents = 2L,
                               as_haircut_cents = 0.5, contracts = 100L,
                               start_bankroll = 10000) {
  req_cols <- c("game_date", "p_model", "q_baseline", "outcome", "series")
  miss <- setdiff(req_cols, names(ledger))
  if (length(miss) > 0L) {
    stop(sprintf("ledger missing required columns: %s", paste(miss, collapse = ", ")), call. = FALSE)
  }
  d <- as.data.frame(ledger, stringsAsFactors = FALSE)
  d <- d[!is.na(d$outcome) & !is.na(d$p_model) & !is.na(d$q_baseline), , drop = FALSE]
  if (nrow(d) == 0L) stop("No settled non-NA rows in ledger.", call. = FALSE)
  if (!all(d$outcome %in% c(0, 1))) stop("outcome must be binary 0/1.", call. = FALSE)
  if (any(d$p_model < 0 | d$p_model > 1) || any(d$q_baseline < 0 | d$q_baseline > 1)) {
    stop("p_model and q_baseline must lie in [0, 1].", call. = FALSE)
  }

  clip_p <- function(p) pmin(pmax(as.numeric(p), 1e-6), 1.0 - 1e-6)
  y  <- as.numeric(d$outcome)
  pm <- clip_p(d$p_model)
  qb <- clip_p(d$q_baseline)
  brier_m <- mean((y - pm)^2)
  brier_b <- mean((y - qb)^2)
  ll_m    <- -mean(y * log(pm) + (1.0 - y) * log(1.0 - pm))
  ll_b    <- -mean(y * log(qb) + (1.0 - y) * log(1.0 - qb))

  half_sp <- (as.numeric(spread_cents) / 100.0) / 2.0
  as_dec  <- as.numeric(as_haircut_cents) / 100.0
  mr      <- ifelse(d$series == "KXMLBGAME", 0.25, 0.00)

  side_yes <- pm >= qb
  p_side <- ifelse(side_yes, pm, 1.0 - pm)
  q_side <- ifelse(side_yes, qb, 1.0 - qb)
  y_side <- ifelse(side_yes, y,  1.0 - y)

  # Taker @ Ask
  p_ask <- pmin(q_side + half_sp, 0.99)
  f_t   <- kalshi_taker_fee(p_ask, multiplier = 0.5, contracts = contracts, round_up = TRUE) / as.numeric(contracts)
  tr_t  <- (p_side - (p_ask + f_t)) >= min_edge
  cost_t <- ifelse(tr_t, (p_ask + f_t) * as.numeric(contracts), 0.0)
  pnl_t  <- ifelse(tr_t, (y_side - p_ask - f_t) * as.numeric(contracts), 0.0)

  # Maker @ Mid
  p_mid <- pmin(pmax(q_side, 0.01), 0.99)
  f_m   <- vapply(seq_len(nrow(d)), function(i) {
    kalshi_maker_fee(p_mid[i], multiplier = 0.5, maker_ratio = mr[i],
                     contracts = contracts, round_up = TRUE) / as.numeric(contracts)
  }, numeric(1))
  tr_m  <- (p_side - (p_mid + f_m)) >= min_edge
  cost_m <- ifelse(tr_m, (p_mid + f_m) * as.numeric(contracts), 0.0)
  pnl_m  <- ifelse(tr_m, (y_side - p_mid - f_m - as_dec) * as.numeric(contracts), 0.0)

  build_role <- function(role_lbl, tr_flag, cost_v, pnl_v) {
    gd <- as.Date(d$game_date)
    u_dates <- sort(unique(gd))
    daily_pnl <- vapply(u_dates, function(dt) sum(pnl_v[gd == dt]), numeric(1))
    daily_tr  <- vapply(u_dates, function(dt) sum(tr_flag[gd == dt]), integer(1))
    equity    <- start_bankroll + cumsum(daily_pnl)
    peak      <- cummax(pmax(start_bankroll, equity))
    dd_pct    <- 100.0 * (equity - peak) / peak
    tot_cost  <- sum(cost_v)
    tot_pnl   <- sum(pnl_v)
    list(
      summary = data.frame(
        role = role_lbl, n_settled = nrow(d),
        brier_model = brier_m, brier_base = brier_b,
        ll_model = ll_m, ll_base = ll_b,
        n_trades = sum(tr_flag), total_staked = tot_cost,
        net_pnl = tot_pnl,
        net_roi_pct = if (tot_cost > 0) 100.0 * tot_pnl / tot_cost else NA_real_,
        max_dd_pct = min(0.0, dd_pct),
        stringsAsFactors = FALSE
      ),
      daily = data.frame(
        game_date = u_dates, role = role_lbl,
        n_trades = daily_tr, daily_pnl = daily_pnl,
        equity = equity, dd_pct = dd_pct,
        stringsAsFactors = FALSE
      )
    )
  }

  rt <- build_role("Taker @ Ask", tr_t, cost_t, pnl_t)
  rm <- build_role("Maker @ Mid", tr_m, cost_m, pnl_m)
  list(
    summary = rbind(rt$summary, rm$summary),
    daily   = rbind(rt$daily, rm$daily)
  )
}

#' Multi-threshold Negative Binomial strikeout ladder probabilities
#'
#' Computes exact, guaranteed-monotonic survival probabilities
#' \eqn{P(\text{SO} \ge k)} across a ladder of integer strikeout thresholds
#' (default `4:9`, matching Kalshi `KXMLBKS` `4+` through `9+` contracts) for
#' each starter given expected strikeouts `mu` and NegBin dispersion `theta`
#' (scalar or per-starter vector).
#'
#' @param mu Numeric vector of expected starter strikeouts (> 0).
#' @param theta Positive numeric scalar or vector of NegBin dispersion sizes
#'   (higher `theta` approaches Poisson; `Inf` yields exact Poisson).
#' @param thresholds Integer vector of `k+` thresholds (default `4:9`).
#' @return A numeric matrix with `length(mu)` rows and `length(thresholds)`
#'   columns named `p_ge_4`, `p_ge_5`, ..., guaranteed monotonically
#'   non-increasing across columns.
#' @export
kalshi_k_ladder_probs <- function(mu, theta = 136.67, thresholds = 4:9) {
  if (!is.numeric(mu) || any(is.na(mu)) || any(mu <= 0)) {
    stop("mu must be a positive numeric vector without NAs.", call. = FALSE)
  }
  if (!is.numeric(theta) || any(is.na(theta)) || any(theta <= 0)) {
    stop("theta must be positive without NAs.", call. = FALSE)
  }
  if (length(theta) != 1L && length(theta) != length(mu)) {
    stop("theta must have length 1 or length(mu).", call. = FALSE)
  }
  thr <- as.integer(sort(unique(thresholds)))
  if (length(thr) == 0L || any(is.na(thr)) || any(thr < 1L)) {
    stop("thresholds must be positive integers.", call. = FALSE)
  }
  th_vec <- if (length(theta) == 1L) rep(theta, length(mu)) else theta
  out <- matrix(NA_real_, nrow = length(mu), ncol = length(thr),
                dimnames = list(NULL, paste0("p_ge_", thr)))
  is_pois <- is.infinite(th_vec)
  for (j in seq_along(thr)) {
    k_minus_1 <- thr[j] - 1L
    p_col <- numeric(length(mu))
    if (any(is_pois)) {
      p_col[is_pois] <- stats::ppois(k_minus_1, lambda = mu[is_pois], lower.tail = FALSE)
    }
    if (any(!is_pois)) {
      p_col[!is_pois] <- stats::pnbinom(k_minus_1, size = th_vec[!is_pois],
                                        mu = mu[!is_pois], lower.tail = FALSE)
    }
    out[, j] <- pmin(pmax(p_col, 0.0), 1.0)
  }
  out
}

#' Multi-rung correlated strikeout ladder portfolio sizing (Kalshi KXMLBKS)
#'
#' Computes optimal bankroll stake fractions across a single starter's
#' monotonic strikeout ladder (e.g., `4+` through `9+ K`) using the exact
#' closed-form covariance of nested binary events:
#' \deqn{\text{Cov}(\mathbb{I}(\text{SO}\ge k_a), \mathbb{I}(\text{SO}\ge k_b)) = P(\text{SO}\ge k_b)\bigl(1 - P(\text{SO}\ge k_a)\bigr), \quad k_a \le k_b.}
#' Supports four sizing policies: exact non-negative quadratic multivariate
#' fractional Kelly (`"joint_mv"`), single highest-Sharpe rung (`"best_single"`),
#' independent Kelly with a per-starter total cap (`"indep_capped"`), and
#' uncapped independent per-rung Kelly (`"indep_naive"`).
#'
#' @param p_model Monotonic non-increasing numeric vector of survival
#'   probabilities \eqn{P(\text{SO} \ge k)} for one starter across `thresholds`.
#' @param q_market Numeric vector of market mid prices in `(0, 1)` matching
#'   `p_model`.
#' @param thresholds Integer vector of ascending `k+` thresholds (default `4:9`).
#' @param role Execution role: `"maker"` (default) or `"taker"`.
#' @param multiplier Kalshi series fee multiplier (`0.5` for `KXMLBKS`).
#' @param maker_ratio Kalshi maker-to-taker fee ratio (`0.0` for `KXMLBKS`).
#' @param contracts_fee_ref Reference order size for cent-rounding fee
#'   amortization (`100L` by default).
#' @param spread_cents Full bid-ask spread in cents (`2L` by default; half-spread
#'   applies to `"taker"`).
#' @param as_haircut_cents Adverse-selection markout haircut in cents applied to
#'   `"maker"` execution (`0.5` by default).
#' @param min_edge Minimum net probability edge required to enter a rung
#'   (`0.025` by default).
#' @param kelly_frac Fractional Kelly multiplier (`0.25` by default).
#' @param max_starter_frac Maximum total bankroll fraction allocated to a single
#'   starter across all rungs (`0.02` by default).
#' @param mode Portfolio sizing policy: `"joint_mv"`, `"best_single"`,
#'   `"indep_capped"`, or `"indep_naive"`.
#' @return A data frame with one row per threshold containing `threshold`,
#'   `p_model`, `q_market`, `side` (`"YES"`, `"NO"`, or `"NONE"`), `exec_cost`,
#'   `net_edge`, and `stake_frac`.
#' @export
kalshi_k_ladder_kelly <- function(p_model, q_market, thresholds = 4:9,
                                  role = c("maker", "taker"),
                                  multiplier = 0.5, maker_ratio = 0.0,
                                  contracts_fee_ref = 100L,
                                  spread_cents = 2L, as_haircut_cents = 0.5,
                                  min_edge = 0.025, kelly_frac = 0.25,
                                  max_starter_frac = 0.02,
                                  mode = c("joint_mv", "best_single",
                                           "indep_capped", "indep_naive")) {
  role <- match.arg(role)
  mode <- match.arg(mode)
  n <- length(p_model)
  if (!is.numeric(p_model) || n == 0L || any(is.na(p_model)) || any(p_model < 0 | p_model > 1)) {
    stop("p_model must be a non-empty numeric vector in [0, 1].", call. = FALSE)
  }
  if (!is.numeric(q_market) || length(q_market) != n || any(is.na(q_market)) || any(q_market <= 0 | q_market >= 1)) {
    stop("q_market must match p_model length and lie strictly in (0, 1).", call. = FALSE)
  }
  if (length(thresholds) != n || any(diff(thresholds) <= 0)) {
    stop("thresholds must be strictly ascending and match p_model length.", call. = FALSE)
  }
  if (any(diff(p_model) > 1e-9)) {
    stop("p_model must be monotonically non-increasing across ascending thresholds.", call. = FALSE)
  }

  half_sp <- as.numeric(spread_cents) / 200.0
  as_hc   <- as.numeric(as_haircut_cents) / 100.0
  slip    <- if (role == "taker") half_sp else as_hc

  q_yes <- pmin(pmax(as.numeric(q_market) + slip, 0.01), 0.99)
  q_no  <- pmin(pmax((1.0 - as.numeric(q_market)) + slip, 0.01), 0.99)

  c_yes <- kalshi_breakeven_prob(q_yes, role = role, multiplier = multiplier,
                                 maker_ratio = maker_ratio,
                                 contracts = contracts_fee_ref, round_up = TRUE)
  c_no  <- kalshi_breakeven_prob(q_no, role = role, multiplier = multiplier,
                                 maker_ratio = maker_ratio,
                                 contracts = contracts_fee_ref, round_up = TRUE)

  e_yes <- as.numeric(p_model) - c_yes
  e_no  <- (1.0 - as.numeric(p_model)) - c_no

  side <- rep("NONE", n)
  sgn  <- rep(0.0, n)
  cost <- rep(NA_real_, n)
  edge <- rep(0.0, n)

  yes_ok <- e_yes >= min_edge & e_yes >= e_no
  no_ok  <- !yes_ok & (e_no >= min_edge)
  side[yes_ok] <- "YES"; sgn[yes_ok] <-  1.0; cost[yes_ok] <- c_yes[yes_ok]; edge[yes_ok] <- e_yes[yes_ok]
  side[no_ok]  <- "NO";  sgn[no_ok]  <- -1.0; cost[no_ok]  <- c_no[no_ok];  edge[no_ok]  <- e_no[no_ok]

  stake <- numeric(n)
  act <- which(side != "NONE")
  if (length(act) > 0L) {
    m <- length(act)
    mu_r <- edge[act] / cost[act]
    # Exact nested-event return covariance per $1 staked
    Sigma <- matrix(0.0, nrow = m, ncol = m)
    for (i in seq_len(m)) {
      ai <- act[i]
      for (j in seq_len(m)) {
        aj <- act[j]
        p_hi <- p_model[max(ai, aj)]
        p_lo <- p_model[min(ai, aj)]
        cov_ind <- p_hi * (1.0 - p_lo)
        Sigma[i, j] <- (sgn[ai] * sgn[aj] * cov_ind) / (cost[ai] * cost[aj])
      }
      if (Sigma[i, i] < 1e-9) Sigma[i, i] <- 1e-9
    }
    diag_var <- diag(Sigma)

    if (mode == "best_single") {
      sharpe <- mu_r / sqrt(diag_var)
      best_i <- which.max(sharpe)
      w_raw <- kelly_frac * (mu_r[best_i] / diag_var[best_i])
      stake[act[best_i]] <- min(max(w_raw, 0.0), max_starter_frac)
    } else if (mode == "indep_naive") {
      w_raw <- pmin(pmax(kelly_frac * (mu_r / diag_var), 0.0), max_starter_frac)
      stake[act] <- w_raw
    } else if (mode == "indep_capped") {
      w_raw <- pmax(kelly_frac * (mu_r / diag_var), 0.0)
      tot <- sum(w_raw)
      if (tot > max_starter_frac) w_raw <- w_raw * (max_starter_frac / tot)
      stake[act] <- w_raw
    } else {
      # Exact non-negative quadratic Kelly via projected coordinate descent:
      # max_{w >= 0} mu_r^T w - 0.5 * w^T Sigma w
      w <- numeric(m)
      for (iter in seq_len(200L)) {
        max_delta <- 0.0
        for (i in seq_len(m)) {
          grad_i <- mu_r[i] - sum(Sigma[i, ] * w) + Sigma[i, i] * w[i]
          w_new <- max(0.0, grad_i / Sigma[i, i])
          max_delta <- max(max_delta, abs(w_new - w[i]))
          w[i] <- w_new
        }
        if (max_delta < 1e-11) break
      }
      w <- kelly_frac * w
      tot <- sum(w)
      if (tot > max_starter_frac) w <- w * (max_starter_frac / tot)
      stake[act] <- w
    }
  }

  data.frame(
    threshold  = as.integer(thresholds),
    p_model    = as.numeric(p_model),
    q_market   = as.numeric(q_market),
    side       = side,
    exec_cost  = cost,
    net_edge   = edge,
    stake_frac = stake,
    stringsAsFactors = FALSE
  )
}

#' Strictly causal paper-trading drawdown circuit-breaker state machine
#'
#' Applies a zero-lookahead, hysteresis-protected drawdown risk overlay to a
#' chronological vector of daily unguarded PnL values (`daily_pnl`). At the
#' start of day \eqn{t}, the active stake multiplier (`1.0`, `soft_scale`, or
#' `0.0`) is determined strictly from the realized peak-to-trough drawdown at
#' the close of day \eqn{t - 1}:
#' \itemize{
#'   \item `NORMAL` (`scale = 1.0`): default state.
#'   \item `THROTTLED` (`scale = soft_scale`): entered when trailing drawdown
#'     \eqn{\le} `soft_dd_pct`; returns to `NORMAL` only when trailing drawdown
#'     recovers above `recovery_pct` (hysteresis band prevents whipsaw).
#'   \item `HALTED` (`scale = 0.0`): entered when trailing drawdown \eqn{\le}
#'     `hard_dd_pct`; remains halted until manual review.
#' }
#'
#' @param daily_pnl Numeric vector of chronological daily unguarded PnL in dollars.
#' @param start_bankroll Starting working capital in dollars (`10000` by default).
#' @param soft_dd_pct Negative drawdown percentage triggering throttling (`-10.0`).
#' @param hard_dd_pct Negative drawdown percentage triggering hard halt (`-15.0`).
#' @param soft_scale Stake multiplier while throttled (`0.50` by default).
#' @param recovery_pct Negative drawdown percentage required to exit `THROTTLED`
#'   back to `NORMAL` (`-5.0` by default; must satisfy `soft_dd_pct < recovery_pct <= 0`).
#' @return A list with `summary` (1-row data frame with `final_equity`, `net_pnl`,
#'   `max_dd_pct`, `ann_sharpe`, `calmar`, `days_throttled`, `days_halted`,
#'   `end_state`) and `daily` (day-by-day `day`, `state`, `scale`, `guarded_pnl`,
#'   `equity`, `dd_pct`).
#' @export
paper_drawdown_guardrail <- function(daily_pnl, start_bankroll = 10000.0,
                                     soft_dd_pct = -10.0, hard_dd_pct = -15.0,
                                     soft_scale = 0.50, recovery_pct = -5.0) {
  if (!is.numeric(daily_pnl) || length(daily_pnl) == 0L || any(is.na(daily_pnl))) {
    stop("daily_pnl must be a non-empty numeric vector without NAs.", call. = FALSE)
  }
  if (!is.numeric(start_bankroll) || length(start_bankroll) != 1L || start_bankroll <= 0) {
    stop("start_bankroll must be a single positive number.", call. = FALSE)
  }
  if (hard_dd_pct > soft_dd_pct || soft_dd_pct >= recovery_pct || recovery_pct > 0) {
    stop("Thresholds must satisfy hard_dd_pct <= soft_dd_pct < recovery_pct <= 0.", call. = FALSE)
  }
  if (soft_scale < 0 || soft_scale > 1) {
    stop("soft_scale must lie in [0, 1].", call. = FALSE)
  }

  n <- length(daily_pnl)
  state_vec <- character(n)
  scale_vec <- numeric(n)
  gpnl_vec  <- numeric(n)
  eq_vec    <- numeric(n)
  dd_vec    <- numeric(n)

  eq <- as.numeric(start_bankroll)
  pk <- eq
  cur_state <- "NORMAL"
  cur_scale <- 1.0

  for (t in seq_len(n)) {
    # Strictly causal: today's state & scale were set from day t-1 close
    state_vec[t] <- cur_state
    scale_vec[t] <- cur_scale
    gp <- as.numeric(daily_pnl[t]) * cur_scale
    gpnl_vec[t] <- gp
    eq <- eq + gp
    pk <- max(pk, eq)
    dd <- 100.0 * (eq - pk) / pk
    eq_vec[t] <- eq
    dd_vec[t] <- dd

    # Update state for day t + 1
    if (cur_state != "HALTED") {
      if (dd <= hard_dd_pct) {
        cur_state <- "HALTED"
        cur_scale <- 0.0
      } else if (cur_state == "NORMAL" && dd <= soft_dd_pct) {
        cur_state <- "THROTTLED"
        cur_scale <- soft_scale
      } else if (cur_state == "THROTTLED" && dd >= recovery_pct) {
        cur_state <- "NORMAL"
        cur_scale <- 1.0
      }
    }
  }

  ret <- gpnl_vec / start_bankroll
  ann_sharpe <- if (n > 1L && stats::sd(ret) > 0) sqrt(n) * mean(ret) / stats::sd(ret) else 0.0
  tot_ret_pct <- 100.0 * (eq - start_bankroll) / start_bankroll
  max_dd <- min(dd_vec)
  calmar <- if (max_dd < -1e-9) tot_ret_pct / abs(max_dd) else NA_real_

  list(
    summary = data.frame(
      final_equity   = round(eq, 2),
      net_pnl        = round(eq - start_bankroll, 2),
      max_dd_pct     = round(max_dd, 2),
      ann_sharpe     = round(ann_sharpe, 2),
      calmar         = round(calmar, 2),
      days_throttled = sum(state_vec == "THROTTLED"),
      days_halted    = sum(state_vec == "HALTED"),
      end_state      = cur_state,
      stringsAsFactors = FALSE
    ),
    daily = data.frame(
      day         = seq_len(n),
      state       = state_vec,
      scale       = scale_vec,
      guarded_pnl = gpnl_vec,
      equity      = eq_vec,
      dd_pct      = dd_vec,
      stringsAsFactors = FALSE
    )
  )
}

