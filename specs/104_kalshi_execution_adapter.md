# Spec 104: Decoupled Multi-Venue Execution Layer & Kalshi v2 Adapter (`EXP-104`)

## 1. Purpose & Motivation
With both `KXMLBKS` (`R/live_kprop_paper_trader.R`) and `KXMLBOUTS` (`R/live_outs_paper_trader.R`) operational in read-only paper mode and monitored by `R/daily_ops_digest.R`, the remaining engineering prerequisite before Spring Training `2027` dress rehearsals is a **decoupled, safety-latched order execution adapter**.

Per project architecture principles, execution must be **venue-agnostic** (`ExecutionAdapter` ABC + centralized `PreTradeRiskGuard`) so future venues (Polymarket CLOB, Betfair Exchange, Pinnacle) can plug in without modifying risk controls or strategy code. The concrete Kalshi v2 adapter defaults strictly to **Dry-Run / Demo Sandbox** (`demo-api.kalshi.co`).

## 2. Architecture & Module Boundaries
- `python/execution/base.py`:
  - Data contracts: `ExecutionMode` (`dry-run`, `demo`, `live`), `OrderIntent`, `OrderResult`, `PositionSnapshot`, `BalanceSnapshot`, `RiskLimits`.
  - Centralized `PreTradeRiskGuard`: deterministic, fail-fast pre-trade risk validator executed **before** any network request or signing.
  - `AuditLogWriter`: `ADR-021`-confined JSONL audit logger (`data/paper_trading/execution_audit_YYYY-MM-DD.jsonl`) with symlink & broken-symlink ancestor checks and automatic secret scrubbing.
  - `ExecutionAdapter` ABC: `submit_order()`, `get_order()`, `get_positions()`, `get_balance()`, `reconcile_fills()`.
- `python/execution/kalshi_adapter.py`:
  - Implements `ExecutionAdapter` for Kalshi Trade API v2.
  - **RSA-PSS Auth:** Reads `${KALSHI_API_KEY_ID}` and `${KALSHI_PRIVATE_KEY_PATH}` (PEM), signs `f"{timestamp_ms}{METHOD}{path_no_query}"` with `RSASSA-PSS` (`MGF1(SHA256)`, `SHA256`, `salt_length = PSS.DIGEST_LENGTH`), sets `KALSHI-ACCESS-KEY`, `KALSHI-ACCESS-TIMESTAMP`, `KALSHI-ACCESS-SIGNATURE`.
  - **Endpoints:**
    - Demo (default): `https://demo-api.kalshi.co/trade-api/v2`
    - Live (double-latched): `https://api.elections.kalshi.com/trade-api/v2`
    - `POST /portfolio/orders` (IOC limit orders only: `type = "limit"`, `time_in_force = "immediate_or_cancel"`, `yes_price` or `no_price` in integer cents `1..99`, `client_order_id`).
    - `GET /portfolio/orders/{order_id}`, `GET /portfolio/balance`, `GET /portfolio/positions`, `GET /portfolio/fills`.
- `R/execution_bridge.R`:
  - Thin R wrapper (`submit_kalshi_order_intent()`, `check_kalshi_execution_health()`) invoking `python3 -m python.execution.kalshi_adapter` with JSON payload exchange, defaulting strictly to `mode = "dry-run"`.

## 3. Non-Negotiable Safety & Risk Invariants
Every order intent MUST pass `PreTradeRiskGuard.validate()` before signing or HTTP dispatch:
1. **Double Live-Money Latch:** `mode == LIVE` requires BOTH `live_confirmed = True` (`--live-confirm`) AND environment variable `MLBR_LIVE_TRADING_ARM == "I_UNDERSTAND_LIVE_MONEY"`.
2. **Series Promotion Gate (`ADR-102`):** In `LIVE` mode, `series_ticker` must be in `limits.allowed_live_series` (default `("KXMLBKS",)`). `KXMLBOUTS` (`PAPER_TRACK_2027`) is allowed in `DRY_RUN` and `DEMO`, and hard-blocked in `LIVE`.
3. **Circuit Breaker & Shafer Kill-Switch (`ADR-085` / `ADR-102`):** Hard-blocks if `circuit_status == "HALT"` or (`n_settled_days >= 10` and `shafer_kill_e >= 20.0`).
4. **IOC-Only & Buy-Only (`ADR-086`):** `action == "buy"`, `side in ("YES", "NO")`, `time_in_force == "immediate_or_cancel"`. No resting GTC orders.
5. **Depth Cap (`ADR-090`):** `1 <= count <= limits.max_contracts` (default `25`, hard ceiling `50`).
6. **Slippage Cap (`ADR-086`):** `1 <= limit_price_cents <= 99` and `0 <= limit_price_cents - best_quote_cents <= limits.max_slippage_cents` (default `2` cents).
7. **Bankroll Caps (`ADR-045`):**
   - Per-trade cost `count * limit_price_cents / 100 + expected_fee_usd <= sod_bankroll_usd * 0.005 + 1e-6`.
   - Daily cumulative risk `cum_daily_stake_usd + order_cost <= sod_bankroll_usd * 0.25 + 1e-6`.
8. **Zero Secret Leakage & `ADR-021` Confinement:** Private key material and auth signatures are never written to logs, stdout, or exception messages; audit logs are strictly confined inside `<lake_root>/data/paper_trading/`.

## 4. Verification Plan
1. `tests/test_kalshi_execution_adapter.py` (`pytest`):
   - Ephemeral RSA-2048 keypair + real local `ThreadingHTTPServer` mock Kalshi API verifying RSA-PSS cryptographic signatures, headers, path-without-query signing, IOC order payload, balance, positions, fills reconciliation, and HTTP error handling.
   - Exhaustive tests for all 8 `PreTradeRiskGuard` invariants and `ADR-021` symlink/broken-symlink audit-log confinement.
2. `tests/test_execution_bridge.R` (`testthat`):
   - End-to-end R -> Python bridge dry-run order submission, risk-violation fail-fast, and JSON response parsing.
3. Independent read-only adversarial audit (`research` subagent).
4. Full `make verify`.
