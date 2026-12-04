# SPEC-41: Pre-Game Market-Efficiency Curve & Closing Line Value (CLV) Audit Across 2026 Kalshi `KXMLBKS` 1-Minute Candles (`EXP-041`)

- **Experiment ID:** `EXP-041-KALSHI-OPENING-VS-CLOSING-CLV-2026`
- **Tier:** Level 5 (Market Microstructure, Timing & Closing Line Value)
- **Status:** `PRE-REGISTERED` (written before querying multi-horizon 2026 Kalshi candles)
- **Predecessors:** `SPEC-25` (`ADR-023`), `SPEC-38` (`ADR-036`), `SPEC-40` (`ADR-038`)
- **Data Privacy Invariant (`ADR-021`):** Bronze 1-minute candles are `local_research` only. Never publish raw or row-level market prices; publish aggregate curves, CLV summaries, and figures only.

---

## 1. Problem Statement & Motivation

`EXP-040` (`ADR-038`) proved that our `v4` K-Prop model (`K4_v4_LiveLeash_Rest_Refit2425`) cut locked 2026 `KXMLBKS` Test Log-Loss by `-62.91 bps` over `v3` (`0.501` LL, `-0.65 pp` bias), yet still trailed the **`t0 - 30 min` closing midpoint** (`0.483`) by `~180 bps`.

That raises the decisive microstructure question: **how fast does the Kalshi `KXMLBKS` orderbook become efficient over the 12 hours leading up to first pitch, and can `K4_v4_LiveLeash` capture positive Closing Line Value (CLV) or incremental information at earlier entry horizons (`t0 - 12h`, `t0 - 6h`, `t0 - 2h`) before closing-line convergence?**

---

## 2. Pre-Game Entry Horizons & Definitions

Using `data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet` joined to the exact `SPEC-25` `2026` `KXMLBKS` gate (`>12h` postponements excluded, `Dev`: `Mar 25 – Jun 30`, `Test`: `Jul 1+`), we extract the last 1-minute candle with valid bid/ask inside a 30-minute lookback window before each horizon $h$:
- **`H12` (`t0 - 12h`):** `[t0 - 12.5h, t0 - 12.0h]` (morning opening liquidity)
- **`H06` (`t0 - 6h`):** `[t0 - 6.5h, t0 - 6.0h]` (mid-day pre-lineup)
- **`H02` (`t0 - 2h`):** `[t0 - 2.5h, t0 - 2.0h]` (post-lineup / pre-close)
- **`H005` (`t0 - 30 min`):** `[t0 - 1.0h, t0 - 0.5h]` (closing reference, `q_close`)

For each horizon $h$ and `K4_v4_LiveLeash` prediction $p_i^{(K_4)}$ (fit strictly on `2024–2025`, zero 2026 training labels):
- **Market Efficiency:** `LL(q_h)` and median bid-ask `spread_h`.
- **Incremental Information:** `Model (B): logit(y) ~ logit(q_h) + logit(p_K4)` vs `Model (A): logit(y) ~ logit(q_h)` (fit strictly on Dev, scored on Test with game-date block-bootstrap 95% CIs).
- **Closing Line Value (CLV):** For every `P2_Best_Single_Rung` trade entered at horizon $h$ (`edge > 4c` vs `q_h`), $\text{CLV}_i = s_i (q_{\text{close}, i} - q_{h, i})$ in cents ($s_i = +1$ for YES, $-1$ for NO).

---

## 3. Pre-Registered Acceptance Criteria (`AC1 AND AC2 AND AC3`)

- **`AC1` (Early-Horizon Incremental Information):** At least one pre-close horizon $h \in \{\text{H12}, \text{H06}, \text{H02}\}$ shows `Model (B)` beating `Model (A)` on Test Log-Loss with 95% date-bootstrap CI upper bound `< 0`.
- **`AC2` (Positive Closing Line Value):** At that same horizon, mean `CLV` across `P2_Best_Single_Rung` trades (`edge > 4c`) has 95% date-bootstrap lower bound `> 0c`.
- **`AC3` (Positive Realized Maker @ Mid ROI):** At that same horizon, `Maker @ Mid (0.5c markout, P2 Single-Rung, edge > 4c)` realized net ROI has 95% date-bootstrap lower bound `> 0%`.

---

## 4. Planned Artifacts (Aggregate Only — Zero Row-Level Prices)

- **Script:** `models/41_kalshi_opening_vs_closing_clv_2026.R` (`--smoke` / `--full`)
- **Gold Parquets (Aggregate Only):**
  - `data/processed/kalshi_2026_horizon_efficiency_clv.parquet`
- **4-Asset Dark Cyber Figures (`models/` + `site/assets/`):**
  - `clv41_01_market_efficiency_and_spread_curve` (`.png`, `.rds`, `.parquet`, `.html`)
  - `clv41_02_horizon_clv_and_maker_roi_2026` (`.png`, `.rds`, `.parquet`, `.html`)
- **Study & Lab (1:1 Parity):**
  - `site/analyses/41_kalshi_opening_vs_closing_clv_2026.qmd`
  - `workbooks/lab41_kalshi_opening_vs_closing_clv_2026_workbook.R`
  - `site/workbooks/lab41_kalshi_opening_vs_closing_clv_2026_workbook.qmd`
- **Decision Record:** `ADR-039` in `DECISIONS.md` + `experiments/registry.json`.

---

## 5. Execution Record (2026-12-03, Post-Run)

- **Status:** `REJECTED` for immediate live capital (`AC1 = FALSE`, `AC3 = FALSE`), with **statistically massive opening-line CLV (`+2.54c [+2.20c, +2.92c]`)** discovered at `t0 - 12h`.
- **Locked `2026` Test Window (`Jul 1+`, 4 Pre-Game Horizons):**
  - `H12 (t0 - 12h)` (`n = 10,681`): `q_h` LL `0.49994` (`spread = 2.0c`), `CLV = +2.54c [+2.20, +2.92]`, `Maker @ Mid (0.5c) ROI = +4.62% [-2.21%, +11.84%]` (`1,225` trades).
  - `H06 (t0 - 6h)` (`n = 12,834`): `q_h` LL `0.49636` (`spread = 1.0c`), `CLV = +1.23c [+1.03, +1.46]`, `ROI = +1.45% [-4.57%, +7.28%]` (`1,344` trades).
  - `H02 (t0 - 2h)` (`n = 14,527`): `q_h` LL `0.48897` (`spread = 1.0c`), `CLV = +0.44c [+0.33, +0.56]`, `ROI = +0.85% [-4.41%, +5.90%]` (`1,425` trades).
  - `H005 (t0 - 30m)` (`n = 15,226`): `q_h` LL `0.48336` (`spread = 1.0c`), `CLV = +0.00c`, `ROI = -1.40% [-6.38%, +3.53%]` (`1,405` trades).
