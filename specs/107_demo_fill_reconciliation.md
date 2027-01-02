# Spec 107: EOD Demo Fill & Slippage Reconciliation Engine (`EXP-107`)

## 1. Purpose & Motivation
During Spring Training `2027` Demo Sandbox rehearsals (`R/live_kprop_paper_trader.R --exec-mode demo`), orders are submitted via `python/execution/kalshi_adapter.py` and logged to `data/paper_trading/execution_audit_YYYY-MM-DD.jsonl`. To validate `ADR-086` (`<= 2¢` IOC slippage) and `ADR-090` (`Q_max = 25` fill rate) before any Opening Day real-money launch, we need an automated EOD reconciliation engine that compares **submitted IOC intents** against **realized Kalshi venue fills** (`GET /portfolio/fills?order_id=...`).

## 2. Contracts & Invariants
- **Input:** `data/paper_trading/execution_audit_*.jsonl` (`event_type == "order_submit_result"`, `mode %in% c("demo", "live")`, non-empty `order_id`).
- **Venue Reconciliation:** Batches `order_id`s (<= 50 per CLI call) to `reconcile_kalshi_order_fills()` in `R/execution_bridge.R` -> `python3 -m python.execution --mode <mode> --action reconcile --order-ids <csv>`.
- **Metrics Computed Per Order & Aggregated Daily:**
  - `requested_count`, `venue_filled_count`, `fill_rate = venue_filled_count / requested_count`
  - `limit_price_cents`, `venue_avg_fill_cents = total_cost_cents / venue_filled_count` (or `NA` if 0 filled)
  - `slippage_vs_limit_cents = venue_avg_fill_cents - limit_price_cents` (`<= 0` means price improvement or exact limit fill; `> 0` is an anomaly!)
  - `anomaly_flag = (venue_filled_count > requested_count) | (!is.na(slippage_vs_limit_cents) & slippage_vs_limit_cents > 0.01)`
- **Output (`ADR-021` Confined & Atomic):** Writes `data/paper_trading/demo_fill_reconciliation.parquet` (symlink & broken-symlink guarded via `resolve_recon_out_path()`, atomic `tempfile` + `file.rename`).

## 3. Verification Plan
1. `tests/test_reconcile_demo_fills.R`: JSONL parsing (ignores `order_dry_run` / `order_rejected_pretrade`, deduplicates `order_id`, handles corrupt JSON lines safely), exact fill-rate & price-improvement math, anomaly flagging (`overfill` and `worse_than_limit`), `ADR-021` symlink/broken-symlink path guard, and atomic Parquet persistence.
2. Independent read-only adversarial audit (`research` subagent).
3. Full test & guardrail check.
