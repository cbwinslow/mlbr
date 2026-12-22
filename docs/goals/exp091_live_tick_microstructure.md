# `EXP-091` (`2027` Spring Training Sub-Second Kalshi L1 vs. MLB Feed-Lag Microstructure) — `/goal` Prompt

> **Framework:** Follows [`docs/GOAL_SEEK_LOOPER.md`](../GOAL_SEEK_LOOPER.md) (all 6 loops).
> **Hard Guardrails:** Strictly enforce **`ADR-021`** (zero raw tickers/prices in public Gold Parquets or `site/`), **`ADR-023`** (canonical `0.5x` Kalshi taker fee), **`ADR-085`** (`game_pk`-clustered Shafer martingales), **`ADR-086`** (`<= 2¢` IOC), and **`ADR-090`** (`Q_max = 25`, max `50`).

```markdown
Execute Q-CRISP study **EXP-091 (`2027 Spring Training Sub-Second Kalshi L1 vs. MLB Feed-Lag Microstructure`)** once live 2027 games begin:

1. **Loop 1 (Telemetry & KB):** Build a lightweight read-only logger capturing sub-second Kalshi `KXMLBKS` L1 bid/ask/size snapshots alongside MLB StatsAPI pitch-end timestamps (`data/raw/markets_history/kalshi/live_l1_ticks/`).
2. **Loop 2 (Spec + Analysis):** Directly measure `KXMLBKS` median feed lag (testing whether `KXMLBKS` matches `KXMLBGAME`'s `4.6s` median lag from `docs/NOTES_FROM_MLBPY.md`), empirical top-of-book size distribution (`Q_max = 25` fill rate), and second-level adverse selection across `0–60s`.
3. **Loop 3–4 (Audit + Infra):** Independent read-only audit of timestamp clock skew (NTP/UTC sync) and adverse-selection attribution.
4. **Loop 5–6 (Publication):** Publish Study 88 + Lab 88 (`1:1` parity), `ADR-091`, and update `ops/README.md` with measured `2027` live feed-lag parameters.
```
