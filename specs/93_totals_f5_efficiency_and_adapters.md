# Specification 93: Decoupled Multi-Venue Market Adapters & Real `2026` `KXMLBTOTAL` / `KXMLBF5TOTAL` / `KXMLBF5` Efficiency & Cross-Market `S2` Audit (`EXP-093`)

> **Status:** Pre-Registered (`2026-12-23`)
> **Tier:** Tier 5 (Prediction Markets & Multi-Venue Portfolio Allocation)
> **Related ADRs:** `ADR-001`, `ADR-021`, `ADR-023`, `ADR-069`, `ADR-085`, `ADR-086`, `ADR-087`, `ADR-090`, `ADR-091`

---

## 1. Research Context & Literature Grounding
In `EXP-091` (`ADR-091`), we proved that real `2026` Kalshi pre-game Moneyline (`KXMLBGAME`) markets are semi-strong efficient relative to `Sim-v4` (`Kalshi_Close_1m` Log-Loss `0.6714` vs. `Sim_v4_Cal` `0.6821`, `+109 bps`), and established the **Causal H1 Market-Efficiency Gate** (`w_KXMLBGAME = 0`, routing `100%` of live Tier-5 capital to in-game `KXMLBKS`).

Two high-stakes questions remain before `2027` Opening Day:
1. **Are Pre-Game Totals (`KXMLBTOTAL`), First-5-Innings Totals (`KXMLBF5TOTAL`), or First-5-Innings 3-Way Winners (`KXMLBF5`) less efficient than full-game Moneylines?** Because `Sim-v4` explicitly simulates starter hook survival, pitch-count hazards, and bullpen handoffs (`EXP-079`), `F5` and `Total` markets have distinct physical drivers (starting pitcher suppression vs. bullpen variance) and thinner liquidity (`$17k` median volume on `KXMLBF5TOTAL` 4.5 vs. `$131k` on `KXMLBTOTAL` 8.5).
2. **How do we decouple venue mechanics from modeling & portfolio allocation for international multi-venue expansion?** Hardcoding Kalshi ticker formats and fee formulas inside research scripts couples Tier-5 analytics to one exchange. We introduce `R/market_adapter.R` to normalize any exchange or sportsbook (`kalshi`, `polymarket`, `betfair`, `pinnacle`/`decimal_book`) into a single venue-agnostic canonical contract schema.

---

## 2. Decoupled Multi-Venue Adapter Contract (`R/market_adapter.R`)
All venue adapters MUST return a tibble adhering to the canonical contract schema:
- **Identifiers & Causality:** `venue`, `market_type` (`"total"`, `"f5_total"`, `"f5_winner"`, `"moneyline"`), `game_pk`, `official_date`, `t_first_pitch`, `side` (`"over"`, `"home"`, `"away"`, `"tie"`), `line` (`numeric`, `NA` for non-line contracts), `contract_id` (internal-only; stripped before public export per `ADR-021`).
- **Outcome & Quotes:** `outcome` (`0L`/`1L`), `open_bid`, `open_ask`, `open_mid`, `open_spread`, `close_bid`, `close_ask`, `close_mid`, `close_spread`.
- **Venue Fee Abstraction (`mlbr_venue_fee(venue, price, ...)`):**
  - `kalshi`: `ADR-023` canonical `0.5x` taker fee `ceiling(100 * 0.07 * fee_mult * p * (1 - p)) / 100`.
  - `polymarket`: `0.0` (or configurable bps).
  - `betfair` / `exchange_net`: expected net-win commission drag `commission_rate * p_true * (1 - p)` (with realized settlement charging `commission_rate * (1 - p)` strictly on winning trades).
  - `decimal_book` / `pinnacle`: `0.0` (vig embedded in executable ask `1 / decimal_odds`).

---

## 3. Data Population, Causal Cutoffs & Verification Invariants
- **Population:** All `2,429` regular-season `2026` games in `data/processed/exp079_sim_v4_games_2026.parquet` (`engine == "V4_Full"`).
- **Ground-Truth Outcomes (Verified with `0` Mismatches):**
  - `KXMLBTOTAL`: `y_total` (Statcast/schedule final combined runs); `outcome = as.integer(y_total > line)`.
  - `KXMLBF5TOTAL`: `y_f5` (Statcast combined runs through `inning <= 5`); `outcome = as.integer(y_f5 > line)`.
  - `KXMLBF5`: 3-way score after 5 complete innings (`home_f5_runs` vs. `away_f5_runs` from `v_statcast` `inning <= 5`); `home` wins iff `home_f5_runs > away_f5_runs`, `away` iff `<`, `tie` iff `==`.
- **Strict Pre-Game Cutoffs (`ADR-091`):**
  - `t_first_pitch = pmin(sched_fp, actual_fp)` using `v_mlbmeta_schedule` (`status_detailed_state IN ('Final', 'Completed Early')`) and `live_pitch_timestamps`.
  - Exclude ambiguous doubleheaders (`n_mlb != n_ev` per `(official_date, matchup)`); match 1-to-1 within `<= 60 min` of `America/New_York` event `HHMM`.
  - `Open_T60m`: last clean candle (`0 < bid <= ask < 1`) at `ts <= t_first_pitch - 3600`.
  - `Close_T1m`: last clean candle at `ts <= t_first_pitch - 60`.
  - Primary pre-game contract per game: for `KXMLBTOTAL` and `KXMLBF5TOTAL`, select causally the strike whose `open_mid` is closest to `0.50` (with fallback to `close_mid` only for pure scoring diagnostics, never trading); for `KXMLBF5`, evaluate all 3 legs (`home`, `away`, `tie`) plus the Home-win primary contract.

---

## 4. Strictly Chronological Models (`2026 H1` Fit → Locked `2026 H2` OOS)
- **Split:** `H1`: `official_date < 2026-07-01`; locked `H2`: `official_date >= 2026-07-01`.
- **Run-Total Models (`KXMLBTOTAL` & `KXMLBF5TOTAL`):**
  - Fit `MASS::glm.nb(y_runs ~ log(pred_runs))` strictly on `H1` to learn `(alpha_0, alpha_1, theta_H1)` without any look-ahead.
  - Exact discrete tail probability for any half-integer strike `K.5`:
    $$P(Y > K.5) = 1 - F_{\text{NB}}(\lfloor K.5 \rfloor;\; \mu = \hat{\mu}_i,\; \text{size} = \hat{\theta}_{H1})$$
  - Guarantees exact monotonicity across all strikes (`6.5 > 7.5 > 8.5 > 9.5 > 10.5`) with zero crossings.
  - Also fit a `Market_Prior_Blend` (`logit(p) = (1 - a) * logit(open_mid) + a * logit(p_model)`) strictly on `H1`.
- **First-5-Innings 3-Way Winner Model (`KXMLBF5`):**
  - Fit a 3-class multinomial logit (`nnet::multinom(f5_outcome ~ logit(p_home_cal) + log(pred_f5))`) strictly on `H1` predicting `(p_home_f5, p_away_f5, p_tie_f5)` summing identically to `1.0`.
  - Evaluate the causal `H1` Market-Efficiency Gate strictly on 5-fold date-clustered Out-Of-Fold (OOF) `H1` predictions (zero in-sample optimism).

---

## 5. Pre-Registered Acceptance Gates (`4,000`-Rep `game_pk`-Clustered Bootstrap)
1. **Gate 1 (Efficiency & CLV):** On locked `2026 H2`, does ANY market (`KXMLBTOTAL`, `KXMLBF5TOTAL`, `KXMLBF5`) beat `Kalshi_Close_1m` on Log-Loss (`95% CI upper < 0 bps`) OR achieve positive standalone `Open_T60m` Net Taker ROI (`1¢` IOC, `0.5x` fee, `edge >= 3¢`, `95% CI lower > 0%`) AND positive CLV (`95% CI lower > 0 bps`)?
2. **Gate 2 (Cross-Market Coupling with `KXMLBKS`):** Quantify signed `game_pk`-clustered correlation between `KXMLBTOTAL`/`KXMLBF5TOTAL`/`KXMLBF5` residuals and live `KXMLBKS` starter-strikeout residuals (`r`, `95% CI`).
3. **Gate 3 (`$10,000` Causal `S2` Multi-Market Portfolio):** Compare `P1_KProp_Only` (`ADR-090`) vs. `P2_Combined_Naive` vs. `P3_Combined_S2_Gated` (`ADR-091` causal H1 Efficiency Gate) on locked `H2` net PnL, ROI `[95% CI]`, Max DD, Calmar, Sharpe, and `game_pk`-clustered Shafer $E_T^{\text{clus}}$.

---

## 6. Guardrails & Deliverables
- **`ADR-021`:** Zero raw Kalshi tickers, contract IDs, or raw quote prices in public Gold Parquets (`data/processed/exp093_*.parquet`) or `site/`.
- **Deliverables:** `R/market_adapter.R`, `tests/test_market_adapter.R`, `models/93_totals_f5_efficiency_audit.R`, `models/exp093_summary.json`, 3 Dark Cyber 4-asset figures (`models/fig_93_*`), `data/processed/exp093_*.parquet`, Study 89 (`site/analyses/89_*.qmd`), Lab 89 (`workbooks/lab89_*.R` + `site/workbooks/lab89_*.qmd`), `ADR-093` in `DECISIONS.md`, and `EXP-093` in `experiments/registry.json`.
