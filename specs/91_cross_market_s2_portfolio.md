# Spec 91: Cross-Market `S2` Portfolio — Real Kalshi `KXMLBGAME` Efficiency, CLV & Live `KXMLBKS` Diversification Audit (`EXP-091`)

> **Status:** ACTIVE (Q-CRISP Pre-Registration)
> **Related ADRs:** `ADR-021`, `ADR-023`, `ADR-069`, `ADR-084`, `ADR-085`, `ADR-086`, `ADR-087`, `ADR-090`
> **Script:** `models/91_cross_market_s2_portfolio.R`

---

## 1. Scientific Motivation & Gap Closed

`EXP-087` (`ADR-087`) validated the `S2_Corr_Epistemic` quadrature-shrinkage portfolio allocator on a **synthetic `-105` vigged** 5-market benchmark, while `EXP-090` (`ADR-090`) validated live `KXMLBKS` (`M4 T5_NO_Only`) on real 2026 Kalshi quotes with `Q_max = 25` and `<= 2¢` IOC slippage.

A critical production question remains before 2027 live deployment:
1. **Is our Tier 4 `Sim-v4` (`exp079_sim_v4_games_2026.parquet`, `V4_Full`) pre-game moneyline edge real against actual 2026 Kalshi `KXMLBGAME` quotes** (both early pre-game `T-60m` and closing `T-1m` quotes after canonical taker fees), or is `KXMLBGAME` already semi-strong efficient (meaning pre-game ML should be abstained or used only as a market-prior anchor)?
2. **What is the true empirical cross-market correlation** between pre-game `KXMLBGAME` outcomes/PnLs and live `KXMLBKS` `M4 T5_NO_Only` outcomes/PnLs on the **exact same `game_pk`** and **exact same calendar date**?
3. **Does combining Pre-Game `KXMLBGAME` with Live `KXMLBKS`** improve or degrade `$10,000` bankroll Calmar, Sharpe, Max Drawdown, and `game_pk`-clustered Shafer martingale $E_T^{\text{clus}}$ on locked 2026 H2?

---

## 2. Data Universe & Zero-Leakage Causal Contract

1. **Pre-Game Moneyline Universe (`KXMLBGAME`):**
   - Base game slate: `data/processed/exp079_sim_v4_games_2026.parquet` (`engine == "V4_Full"`, `2,429` regular-season 2026 games), joined to `v_mlbmeta_schedule` (`season = '2026'`, `game_type = 'R'`) for exact UTC first-pitch timestamp `t_first_pitch` (`game_date` ISO UTC) and `v_statcast` for `(home_team, away_team)`.
   - Real Kalshi quotes: `data/raw/markets_history/kalshi/kalshi_market/series=KXMLBGAME/*.parquet` and `kalshi_candle/series=KXMLBGAME/*.parquet` (`ticker LIKE 'KXMLBGAME-26%'`).
   - Exact deterministic game matching: Parse `(event_date, event_hhmm, away_code, home_code, team_side)` from `ticker`, join to `(official_date, away_team, home_team)` and disambiguate doubleheaders by matching ordered `event_hhmm` to ordered `t_first_pitch` (`game_number`).
   - **Strict Pre-Game Cutoff (Zero In-Play Leakage):**
     - **Early Pre-Game Quote (`open_60m`):** Latest valid candle with `ts <= t_first_pitch - 3600` (at least 60 minutes before scheduled first pitch).
     - **Closing Pre-Game Quote (`close_1m`):** Latest valid candle with `ts <= t_first_pitch - 60` (at least 1 minute before scheduled first pitch).
     - Executable prices for Home YES (`home_yes_ask = yes_ask_home`) and Home NO / Away YES (`away_yes_ask = yes_ask_away`, or `1 - yes_bid_home` when away-side ask is missing; prefer the tighter of direct Away YES ask and synthetic `1 - Home YES bid`, capped strictly inside `[0.02, 0.98]`).
     - Devigged market mid: `p_mkt_mid = 0.5 * (p_home_mid + (1 - p_away_mid))` where both legs exist, else `p_home_mid = 0.5 * (yes_bid_home + yes_ask_home)`.
2. **Live Strikeout Prop Universe (`KXMLBKS`):**
   - Canonical `M4 T5_NO_Only` H1 → H2 pipeline via `R/live_kprop_research.R` + `R/live_kprop_paper_trader.R` (identical to `EXP-090`: `ADR-090` `Q_max = 25` depth cap, `<= 1¢` and `<= 2¢` IOC slippage sensitivity, canonical `ADR-023` `0.5x` taker fee, sequential chronological `ts_q` intraday caps: `5%` per `game_pk`, `50%` daily).
3. **Strict Chronological Split:**
   - **H1 Train / Calibration (`2026-03-25` to `2026-06-30`):** Fit 5-fold date-clustered CVAP (`mlbr::mlbr_cvap_fit`) on `Sim-v4` `p_home_cal`, fit log-odds Market-Prior Blend weight $\alpha_{\text{H1}} \in [0, 1]$ minimizing H1 Log-Loss, estimate H1 cross-market correlation $\hat{\rho}_{\text{H1}}$, and evaluate the H1 **Market-Efficiency Gate** (H1 OOS net ROI > 0 and H1 CLV > 0).
   - **H2 Locked Out-of-Sample Evaluation (`2026-07-01` to `2026-09-27`):** Zero refitting; all parameters, calibrators, and efficiency gates frozen at `2026-06-30`.

---

## 3. Mathematical Formulation

### 3.1 Closing-Line Value (CLV) & Proper Scoring
For any pre-game bet placed at executable cost $c_{\text{exec}} \in (0, 1)$ (on the chosen side $s \in \{\text{Home}, \text{Away}\}$) against closing devigged probability $p_{\text{close}}^{(s)}$:
$$\text{CLV}_{\text{bps}} = 10{,}000 \times \left(p_{\text{close}}^{(s)} - c_{\text{exec}}\right)$$
Proper scoring on all matched H2 games compares `Sim-v4 Raw/Cal`, `Sim-v4 CVAP`, `Kalshi Open Mid`, `Kalshi Close Mid`, and `Market-Prior Blend` on **Log-Loss** and **Brier Score** with `4,000`-replicate `game_pk`-clustered paired bootstrap differences.

### 3.2 Canonical Fee & `S2_Corr_Epistemic` Cross-Market Sizing
- **Kalshi Taker Fee (`ADR-023`):** $\text{fee}(c) = \text{mlbr::kalshi\_taker\_fee}(c, \text{contracts}=1, \text{multiplier}=0.5)$ (with `multiplier = 1.0` reported in sensitivity table).
- **Epistemic Quadrature Shrinkage (`ADR-087`):** Given CVAP point probability $\hat{p}$, epistemic standard error $\sigma_p = (p_1 - p_0) / 2$, and all-in cost $c_{\text{eff}} = c_{\text{exec}} + \text{fee}(c_{\text{exec}})$:
  $$\mu = \hat{p} - c_{\text{eff}}, \quad f_{\text{S2}} = 0.25 \cdot \frac{\mu}{1 - c_{\text{eff}}} \cdot \frac{\mu^2}{\mu^2 + \sigma_p^2}$$
- **Cross-Market Portfolio Variants (Locked H2, $B_0 = \$10{,}000$, strictly causal chronological execution):**
  - `P0_ML_Only`: Standalone Pre-Game `KXMLBGAME` (`Sim-v4 CVAP`, `edge >= 0.02`, `S2` sizing, `1¢` IOC, `Q_max = 25` or `5%` game cap).
  - `P1_KProp_Only`: Incumbent Champion (`ADR-090`) Live `KXMLBKS` `M4 T5_NO_Only` (`Q_max = 25`, `1¢` IOC, `S2_Corr_Epistemic`, `5%` per-game / `50%` daily).
  - `P2_Combined_Naive`: `P0_ML_Only + P1_KProp_Only` sharing `$10,000` bankroll without an H1 efficiency gate (still enforcing `5%` per-game / `50%` daily causal exposure caps).
  - `P3_Combined_S2_Gated`: Unified `S2` allocator applying the H1 **Market-Efficiency Gate** (allocates to `KXMLBGAME` only if H1 OOS net ROI > 0 AND H1 `Sim-v4` beats or ties `KXMLBGAME` Open Log-Loss; otherwise sets `w_ML = 0`, routing 100% of risk capital to `KXMLBKS` and retaining `KXMLBGAME` purely as a sharp market-prior signal).

---

## 4. Pre-Registered Decision Gates (Locked H2, `4,000`-rep `game_pk`-Clustered Bootstrap)

- **Gate 1 (Pre-Game `KXMLBGAME` Efficiency & CLV Audit):** Determine definitively whether `Sim-v4 CVAP` beats `KXMLBGAME` `close_1m` / `open_60m` on H2 Log-Loss (`95% CI < 0`) and executable net ROI (`95% CI > 0`). Both outcomes (`VALIDATED` edge or `EFFICIENT / ABSTAIN`) are first-class scientific findings.
- **Gate 2 (Cross-Market Correlation Audit):** Report exact H2 same-game and same-day correlation $\rho(\text{KXMLBGAME}, \text{KXMLBKS})$ with `95%` bootstrap CI.
- **Gate 3 (Unified `$10,000` Bankroll & `ADR-085` Shafer Martingale Audit):** Confirm whether `P3_Combined_S2_Gated` achieves strictly positive H2 net ROI (`95% CI > 0`), `game_pk`-clustered Shafer $E_T^{\text{clus}} \ge 20$, and Max Drawdown `<= 5%` (matching or beating `P1_KProp_Only` and dominating `P2_Combined_Naive` if `KXMLBGAME` is efficient).

---

## 5. `ADR-021` Privacy & Public Artifact Contract

- **ZERO** raw Kalshi tickers, raw contract bids/asks, or per-game market prices may be written to `data/processed/exp091_*.parquet`, `models/fig_91_*.parquet`, or `site/`.
- Public Gold Parquets contain only aggregated calibration bins, scoring/CLV summaries, correlation summaries, and anonymized daily equity paths.
