# SPEC-45: Live In-Game Kalshi `KXMLBKS` (`6c–11c` Spread) Pitch-Telemetry, Continuous Fatigue & Local-Projection Repricing Audit (`EXP-045`)

- **Status:** Pre-Registered (Locked prior to viewing live in-game fills)
- **Date:** 2026-12-03
- **Experiment ID:** `EXP-045`
- **Target ADR:** `ADR-043`
- **Data Governance:** `ADR-021` (`local_research` bronze market candles; publish aggregate metrics, sweeps, and figures only — zero raw Kalshi prices or `KXMLB*` tickers in git or `site/docs/`).

## 1. Motivation & Literature Grounding (`/mnt/storage/kb`)

Across `EXP-042`–`EXP-044` (`ADR-040`–`ADR-042`), all three pre-game 2026 Kalshi MLB markets (`KXMLBKS`, `KXMLBGAME`, `KXMLBTOTAL`, ~65,300 contracts) exhibited tight `1.0c–2.0c` spreads and universal `-3.5c` to `-5.0c` passive adverse selection, flipping notional `+7%–8%` passive ROI to negative `STRICT` filled ROI at every pre-game horizon (`t0 - 12h` through `t0 - 30m`).

In contrast, an exploratory live spread scan revealed that while `KXMLBGAME` stays `1.0c` wide in-game, **`KXMLBKS` spreads widen from `1.0c` pre-game to `6.0c` (`0–30m`), `9.0c` (`30–60m`), and `11.0c` (`60–90m`)** with thousands of traded candles. This study tests whether real-time in-game pitch telemetry aligned via exact MLB Stats API v1.1 UTC clocks (`mlbr::mlb_live_timestamps_ingest()`) unlocks positive real-tape execution alpha, grounded in three KB papers:

1. **Continuous Pitcher Fatigue vs. Discontinuous TTO (`2210_06724`, Eq. 2):** Disentangles continuous within-game pitcher decline ($\alpha_1 t_i$, batters faced / pitch count) from discrete TTO jumps ($\beta_2 \mathbb{I}(2\text{TTO}), \beta_3 \mathbb{I}(3\text{TTO})$), showing continuous fatigue dominates discrete TTO cutoffs.
2. **Biomechanical Pitch-Telemetry Fatigue Features (`openalex_kang2025_w4409349184`, Table 10 SHAP rankings):** Identifies fastball release speed ($\Delta v_{\text{FF}}$), fastball spin rate ($\Delta\text{spin}_{\text{FF}}$), release extension ($\Delta\text{ext}$), and release point drift ($\Delta\text{rel}_{x,z}$) as top pitch-level signals of pitcher fatigue/decline.
3. **Jordà (2005) Local Projections for Market Repricing Impulse Responses (`arxiv_2609_06739`):** Measures horizon-by-horizon price adjustment $\beta_h$ ($h = +1, +2, +3, +5, +10$ min) following an information innovation, controlling for pre-move momentum and game-date clustering.

## 2. Strict Causality & Experimental Protocol

- **Chronological Split:** Dev (`game_date < 2026-06-15`) vs. Locked Test (`game_date >= 2026-06-15`), matching `EXP-040`–`EXP-044`.
- **In-Game Checkpoints:** End of starter's completed half-innings $I \in \{1, 2, 3\}$ at exact UTC wall-clock `ts_chk = max(pa_end_ts)`.
- **Causal Latency Buffer:** Every live order is placed at `ts_order = ts_chk + 60s` (next full 1-minute candle strictly after the half-inning completes).
- **Models (Fit strictly on Dev `game_date < 2026-06-15`, predicting Remaining Strikeouts $K_{\text{rem}} = K_{\text{final}} - K_I$ via Negative Binomial GLM):**
  - `Live_Base`: Pre-game `t0 - 30m` starter K projection (`mu_pre`), `k_so_far`, `pitches_so_far`, `inning`.
  - `Live_KB_Telemetry`: `Live_Base` + KB continuous fatigue (`bf_so_far`, `pitches_per_inning`, `bb_so_far`, `runs_allowed_so_far`, `pitches_so_far * inning`) + KB biomechanical SHAP deltas (`dv_ff`, `dspin_ff`, `dext_ff`, `drel_drift`, `csw_rate_so_far`) measured strictly vs. pitcher's causal prior-game / Inning-1 baseline (`d < t`).
- **Contract Pricing:** $P(K_{\text{final}} \ge L \mid \text{state}_I) = \mathbb{I}(K_I \ge L) + \mathbb{I}(K_I < L)\,P_{\text{NB}}(K_{\text{rem}} \ge L - K_I \mid \hat{\mu}_{\text{rem}}, \hat{\theta}_{\text{rem}})$.
- **Execution Tiers & Fill Simulation:** `L1_Maker_Bid`, `L2_Maker_Mid`, `L3_Maker_Improve1c`, `L4_Taker_Ask` via `mlbr::kalshi_passive_limits()` and `mlbr::kalshi_clv_summary()` across `(ts_order, ts_order + 20m]` under both `STRICT` (queue-cleared) and `TOUCH` (top-of-queue) regimes, filtered to active liquid live quotes (`bid > 0.02 & ask < 0.98 & spread <= 0.15`) and `P2` edge $\ge 3.0\text{c}$.
- **Local Projections (`arxiv_2609_06739`):** Regress $\text{mid}(t + h) - \text{mid}(t)$ for $h \in \{1, 2, 3, 5, 10\}$ min on model probability innovation $\Delta p_t$ at end-of-inning checkpoints, controlling for pre-move momentum $\text{mid}(t) - \text{mid}(t - 2)$.

## 3. Pre-Registered Acceptance Criteria (Locked Test `2026-06-15+`)

- **AC1 (Telemetry Skill & Impulse Response):** `Live_KB_Telemetry` improves locked Test `KXMLBKS` contract LogLoss over `Live_Base` by $\le -2.0\text{ bps}$ (95% game-date block-bootstrap CI `< 0`) AND exhibits positive repricing impulse response ($\beta_h > 0$ at $h = +5\text{m}$).
- **AC2 (Filled Tape CLV):** At least one execution tier (`L1`–`L4`) achieves `STRICT` filled CLV $\ge +0.5\text{c}$ (95% game-date block-bootstrap CI `> 0`) on locked Test.
- **AC3 (Real-Tape Net ROI):** That same tier achieves `STRICT` filled Net ROI $\ge +2.0\%$ after exact Kalshi fees with 95% game-date block-bootstrap CI strictly `> 0%` (`n >= 150` filled orders).
- **Promotion Rule:** `PROMOTED` iff `AC1 & AC2 & AC3`; otherwise `REJECTED`.
