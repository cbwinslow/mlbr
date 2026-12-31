# Spec 98: `PECOTA-Bio v4` Component-Routed `PitchNet-Bat` Refresh & Live Polymarket `2027` World Series Futures Value Audit (`EXP-098`)

> **Status:** ACTIVE | **Experiment ID:** `EXP-098` | **Study / Lab:** Study 94 / Lab 94 | **Linear:** `CLO-341`
> **Tiers Impacted:** Tier 2 (`PECOTA-Bio v4`) → Tier 3 (Team BaseRuns) → Tier 4 (`C99` `2027` Playoff Bracket) → Tier 5 (International Multi-Venue Futures Valuation)

---

## 1. Literature & Extracted Formula Grounding (`/srv/kb`)
- **Bregman Profit Decomposition in Prediction Markets (`[Gu 2026, 6b0c660ba853b306]`):**
  $$\pi(\mathbf{s}^*, \mathbf{p}^*) = \underbrace{S(\mathbf{p}; \mathbf{p}^*) - S(\mathbf{q}; \mathbf{p}^*)}_{\text{score gap}} + \underbrace{D_G(\mathbf{q}, \mathbf{p})}_{\text{Bregman divergence}} - \underbrace{L_\rho(\mathbf{s}^*)}_{\text{liquidity / spread friction}}$$
  A forecaster earns positive expected profit in a prediction market only when the model-to-market divergence exceeds the orderbook half-spread + fee friction $L_\rho$.
- **Multi-Outcome Mutually Exclusive Kelly Allocation (`[Beuoy 2026, 6aa6b28e0f2e8e13]`):**
  $$f_i = p_i - \frac{1 - p_i}{o_i}, \qquad w'_i = \frac{p_i}{m_i} \sum_{j=1}^n m_j w_j \quad \left(\sum_{i=1}^n m_i = 1\right)$$
  For mutually exclusive 30-team futures (`WS Champion`), raw YES-ask sums exceed `1.0` (overround / vig), while NO-ask sums (selling longshots) face severe spread + capital lock-up friction (`~10` months until October `2027`).
- **Calibration vs. Accuracy & Favorite-Longshot Bias:** `[Walsh 2024, b46fb72415837aac]` proves calibration-driven selection beats accuracy-driven selection; `[Hegarty 2024, 28d165a26112fee7]` and `[Robbins 2023, cbb78fec754e0584]` formalize favorite-longshot bias tests in multi-outcome betting markets; `[Deng 2025, 84a3687ac9552aa8]` grounds league-adjusted swing-discipline scoring.

---

## 2. Mathematical Specification

### 2.1 Gate 1 — Locked `2026` 30-Team Proper CRPS Check (Orthogonal `v4` Delta vs. `2025`-Regressed Prior)
Using `pkg/mlbr v0.5.1` (`mlbr_fit_sym_ridge()`, `mlbr_boot_metric_delta()`), compute the `ADR-097` component-routed `PitchNet-Bat` marginal offensive shift (`M2_PitchNet_Bat` minus `M1_PECOTA_Bio_v3` on `Hit%` and `BB%` trained strictly on `2024 → 2025`). Holding `ISO` fixed at `M1_PECOTA_Bio_v3`, a marginal change in `Hit%` at fixed `ISO` carries the exact single wOBA weight (`0.89`) and `BB%` carries `0.69`. Evaluate the orthogonal zero-sum team win shift against a `2025`-regressed team-win prior (`0.55 * wins_2025 + 0.45 * 81`, empirical preseason `sigma = 8.9 W`) via proper Gaussian CRPS and RMSE (`N_BOOT = 4,000`).

### 2.2 Gate 2 — `2027` `PECOTA-Bio v4` 10,000-Season Playoff Bracket Refresh
Apply the exact `ADR-097` component-routed `PitchNet-Bat` adjustment (computed from `2026` batter traits) to `EXP-089`'s `2027` 30-team win expectations, include preseason true-talent uncertainty (`sd_tot = sqrt(sd_binom^2 + 5.8^2) ~ 8.6 W`), and simulate `N_SEASONS = 10,000` (`1,500` in `--smoke`) full `2027` MLB seasons + exact 12-team MLB playoff brackets via Log5 series probabilities to obtain `p_ws_v4`, `p_pennant_v4`, `p_playoffs_v4`, and `mean_wins_v4`.

### 2.3 Gate 3 — Live Polymarket `2027` World Series & Pennant CLOB Microstructure & Value Audit
Using `R/ingest/venue_adapters.R` (`fetch_polymarket_mlb_markets()`, `fetch_polymarket_clob_book()`, `normalize_polymarket_to_canonical()`):
1. Pull live keyless L1 orderbooks for all 30 MLB teams in **`MLB World Series Champion 2027`** and **`MLB Playoffs: Team to advance to 2027 World Series`**.
2. Compute market microstructure diagnostics **strictly on active two-sided live CLOB books (`bid_depth_usd > 0 & ask_depth_usd > 0`; never falling back to stale Gamma placeholders)**:
   - **Ask Overround:** $\sum_{i} \text{ask}_i - M$ ($M = 1$ for WS Champion, $M = 2$ for Advance to WS), **Bid Underround**, **Median Spread**, and **Simplex-Normalized KL Divergence** ($p_s = p_i / M$, $q_s = q_i / M$).
   - **Favorite-Longshot Bias (`[Hegarty 2024]`):** Test exact null $H_0: \beta = 1$ (not $\beta = 0$) in $\text{logit}(p_i^{\text{v4}}) = \alpha + \beta \cdot \text{logit}(q_i^{\text{norm}})$.
3. Compute **Present-Value Carry & Spread-Adjusted EV & Multi-Outcome Kelly**:
   - Discount terminal `$1` Oct `2027` payout at $\text{PV}_1 = 1 / (1 + 0.0354) = 0.9658$: $\text{net\_ev\_yes} = p_i \cdot \text{PV}_1 - \text{ask}_i$, $f_{\text{Kelly}} = \max(\text{net\_ev} / (\text{PV}_1 - \text{cost}), 0)$.
   - **Pre-Registered Promotion Gate (`ABSTAIN` vs `ALLOCATE`):** A futures contract clears the live allocation gate **only** if:
     1. Net executable EV after spread + fee + `3.54%` 10-month risk-free carry hurdle is strictly positive (`net_ev_carry > 0.02`, i.e., `> +200 bps`),
     2. Available L1 depth $\ge \$250$, and
     3. Spread $\le 5\text{¢}$ (preventing illiquid off-season wide-book traps).

---

## 3. Deliverables
- Script: `models/98_pecota_bio_v4_polymarket_futures.R` (`--smoke` & `--full`)
- Local Raw Snapshot (gitignored): `data/paper_trading/polymarket_2027_ws_snapshot.parquet`
- Gold ZSTD Parquets (`ADR-021`-clean via `mlbr::mlbr_strip_public_market_cols()`):
  - `data/processed/exp098_2026_team_crps_v4.parquet`
  - `data/processed/exp098_2027_teams_bracket_v4.parquet`
  - `data/processed/exp098_polymarket_2027_futures_audit.parquet`
- Summary JSON: `models/exp098_summary.json`
- 3 Dark Cyber 4-Asset Figures (`models/fig_98_*.{png,rds,parquet,html}`):
  - `fig_98_2027_ws_model_vs_polymarket`
  - `fig_98_polymarket_spread_and_bregman_friction`
  - `fig_98_pecota_v4_vs_v3_team_shifts`
- Q-CRISP Study 94 (`site/analyses/94_pecota_bio_v4_polymarket_futures.qmd`), Lab 94 (`workbooks/lab94_pecota_bio_v4_polymarket_futures.R` + `site/workbooks/lab94_pecota_bio_v4_polymarket_futures.qmd`), `ADR-098` in `DECISIONS.md`, `experiments/registry.json`.
