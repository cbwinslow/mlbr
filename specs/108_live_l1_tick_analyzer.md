# Spec 108: Live L1 Tick Latency, Repricing & Spring Training Go/No-Go Gate Analyzer (`EXP-108`)

## 1. Purpose & Motivation
Before promoting `KXMLBKS` from Demo Sandbox to controlled micro-stakes real money on Opening Day `2027` (`CLO-337` / `EXP-092`), we must empirically verify four live-microstructure conditions from `data/raw/markets_history/kalshi/live_l1_ticks/` (written by `R/ingest/log_live_l1_ticks.py`):
1. **Clock Integrity:** Local NTP sync rate `>= 95%` and max `|http_clock_skew_ms| <= 2000 ms`.
2. **MLB Pitch-End Feed Lag (`< 20s` Gate):** P90 empirical `feed_lag_sec = (first_seen_ts_utc_ms - pitch_end_epoch_ms) / 1000 <= 20.0s`.
3. **Top-of-Book Liquidity & Spread (`ADR-086` / `ADR-090`):** On `KXMLBKS`, median spread `<= 6.0¢` (`T5`) and `>= 50%` of open ticks have top-of-book depth `min(yes_bid_size, yes_ask_size) >= 25` (`Q_max = 25`).
4. **Empirical Repricing Lag:** Measure median/P90 seconds from MLB strikeout `pitch_end_epoch_ms` to first `>= 1¢` Kalshi `KXMLBKS` mid-price move within `[0s, 180s]`.

## 2. Gate Verdict Rules
- `INSUFFICIENT_DATA`: `n_pitches < min_pitches` (default `500`) or `KXMLBKS` `n_ticks < min_ticks` (default `500`).
- `HOLD_CLOCK`: NTP sync `< 95%` or `max_abs_clock_skew_ms > 2000`.
- `HOLD_LATENCY`: `p90_feed_lag_sec > 20.0`.
- `HOLD_DEPTH`: `KXMLBKS` `pct_depth_ge_25 < 0.50` or `med_spread_c > 6.0`.
- `LIVE_READY`: All 4 gates pass simultaneously.

## 3. Privacy & Output Guardrails (`ADR-021`)
- Strictly read-only on `data/raw/markets_history/kalshi/live_l1_ticks/`.
- Optional JSON/Markdown gate report outputs are symlink/broken-symlink-guarded strictly inside `<lake_root>/data/paper_trading/` and contain aggregate statistics only (zero raw quotes).
