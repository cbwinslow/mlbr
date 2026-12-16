# `EXP-081` Spec: Live Prediction-Market Microstructure & "Hot-Arm" Behavioral Overreaction

- **Experiment ID:** `EXP-081-HOT-ARM-MARKET-MICROSTRUCTURE`
- **Tier:** Tier 5 (Live Prediction-Market Microstructure & Behavioral Alpha Attribution)
- **Date:** 2026-12-16
- **Status:** `REJECTED (Pre-Registered Hot-Arm Overreaction Falsified; Symmetric Sticky-Quote Underreaction Validated)`

---

## 1. Literature Grounding (`/srv/kb`)

1. **`[Green 2017, 9a3f3c32b6aa76c4]`** — *The Hot-Hand Fallacy: Cognitive Mistakes or Equilibrium Adjustments? Evidence from Major League Baseball*, *Management Science* (`10.1287/mnsc.2017.2804`, 105 cites). Formalizes testing whether baseball actors overreact to hot streaks relative to rational Bayesian updating.
2. **`[Foucault 2016, 9d52bb2a2249e548]`** — *Toxic Arbitrage*, *Review of Financial Studies* (`10.1093/rfs/hhw103`, 234 cites). Shows how latency windows around discrete public information shocks create toxic adverse selection against passive liquidity providers.
3. **`[Walsh 2024, b46fb72415837aac]`** — *Machine learning for sports betting: Should model selection be based on accuracy or calibration?* (`19` cites). Demonstrates that probability calibration — not raw classification accuracy — governs realized betting ROI.
4. **`[Wilkens 2021, c87f5bd573aafebe]`** — *Sports prediction and betting models in the machine learning age* (`95` cites). Benchmarks market efficiency and calibration edges in live sports betting markets.

---

## 2. Hard Governance & Privacy Constraints (`ADR-021` & `ADR-075`)

1. **Zero `2026 H2` Hyperparameter Tuning (`ADR-075`):** `R/live_kprop_paper_trader.R` is strictly frozen. All rational posterior probabilities `p_model` are generated from the frozen `2026 H1`-trained `fit_live_hook_survival` model (`train < 2026-07-01`, evaluated strictly out-of-sample on `2026 H2 >= 2026-07-01`).
2. **Strict `ADR-021` Market Privacy:** Zero raw Kalshi tickers, single-contract bids/asks, or order-book rows are written to `data/processed/exp081_*.parquet` or `site/`. All exported assets contain strictly aggregated statistics (group sizes $n \ge 25$), Overreaction Ratios, impulse-response means, basis-point markouts, and date-clustered bootstrap 95% CIs.

---

## 3. Mathematical Formulation

For each locked `2026 H2` starter-inning checkpoint $(g, i, t)$ ($t \in \{1..5\}$) aligned to Kalshi `KXMLBKS` 1-minute candles (`ts_q` within `[ts_chk, ts_chk + 300s]`):

1. **Inning Strikeout Burst (`k_in_inning`):**
   $$b_{g,i,t} = K_{g,i,t} - K_{g,i,t-1} \in \{0, 1, 2, 3+\}$$
   classified as **Cold/Normal** ($b \in \{0, 1\}$) vs. **Hot-Arm Burst** ($b \ge 2$).
2. **Rational Posterior Shift vs. Market Price Shift:**
   For consecutive checkpoints $(t-1 \to t)$ on the same active strike contract:
   $$\Delta p_{\text{Bayes}} = \hat{p}_{\text{model}}(t) - \hat{p}_{\text{model}}(t-1), \qquad \Delta p_{\text{mkt}} = \text{mid}(t) - \text{mid}(t-1).$$
   Define the aggregate **Overreaction Ratio**:
   $$\text{OR}(b) = \frac{\mathbb{E}[\Delta p_{\text{mkt}} \mid b]}{\mathbb{E}[\Delta p_{\text{Bayes}} \mid b]}$$
   with **Excess Market Overreaction (bps)** $\Delta_{\text{over}}(b) = 10{,}000 \cdot \mathbb{E}[\Delta p_{\text{mkt}} - \Delta p_{\text{Bayes}} \mid b]$.
3. **Post-Event Impulse Response & Markouts ($+5\text{m}, +15\text{m}, +30\text{m}$, Settlement):**
   For a `NO` position initiated after checkpoint $t$, the **mid-price markout** at horizon $h \in \{5, 15, 30\}$ minutes is $\text{mid}(t) - \text{mid}(t+h)$ (positive = YES price mean-reverted downward, profiting `NO`), and the **settlement edge** is $\text{mid}(t) - y_{\text{out}}$ (taker edge: $\text{yes\_bid}(t) - y_{\text{out}}$).
4. **Alpha Attribution Decomposition (`NO_Only` Strategy):**
   Decompose total realized `NO_Only` settlement PnL and edge (`mid - p_model >= 0.05`) across:
   - **Post-Hot-Arm Burst** ($b \ge 2$) vs. **Baseline / Hook-Hazard Regime** ($b \le 1$), stratified further by pitch count (`< 65` vs. `>= 65` hook-hazard zone).
5. **Inference:** `4,000`-replicate **date-clustered bootstrap** (resampling game dates with replacement) for all Overreaction Ratios, markouts, and ROI deltas.

---

## 4. Pre-Registered Gate

- **Primary Diagnostic Gate (`VALIDATED`):** Date-clustered 95% CI on `Overreaction Ratio > 1.0` (or excess market shift $\Delta p_{\text{mkt}} - \Delta p_{\text{Bayes}} > 0$ with `p_boot >= 0.95`) after `2+ K` Hot-Arm innings in locked `2026 H2` `KXMLBKS`, PLUS exact quantitative attribution of `NO_Only` alpha between Hot-Arm overreaction and hook-hazard mispricing.
