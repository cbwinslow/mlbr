# `EXP-084` Spec: Venn-Abers Conformal Calibration & Abstention on `Sim-v4`

- **Experiment ID:** `EXP-084-VENN-ABERS-CONFORMAL`
- **Tier:** Tier 4 → Tier 5 (Simulation Probability Calibration & Conformal Market Abstention)
- **Date:** 2026-12-16
- **Status:** `IN_PROGRESS`

---

## 1. Literature Grounding (`/srv/kb`)

1. **`[Angelopoulos 2023, c69aa191d8363c25]`** — *Conformal Prediction: A Gentle Introduction* (`4,161` cites). Establishes distribution-free finite-sample validity for split/inductive conformal predictors.
2. **`[Silva Filho 2023, a4147e40f8c78743]`** — *Classifier calibration: a survey on how to assess and improve predicted class probabilities*, *Machine Learning* (`524` cites). Surveys isotonic, temperature, and Venn-Abers multiprobability calibration.
3. **`[Shafer 2021, cf549f9dca34d9b1]`** — *Testing by Betting: A Strategy for Statistical and Scientific Communication*, *JRSS-A* (`338` cites). Grounds our anytime-valid e-value test martingale (`mlbr_evalue_betting_test()`).
4. **`[Xu 2021, d7f3850a67f7bc7d]`** & **`[Lee 2025, 1339a777f13127ce]`** — Conformal prediction under sequential/time-series distribution shift.

---

## 2. Mathematical Formulation (`mlbr v0.4.5`: `mlbr_venn_abers_fit/predict`)

Given strictly prior calibration scores and binary outcomes $\mathcal{D}_{\text{cal}} = \{(s_i, y_i)\}_{i=1}^{n_{\text{cal}}}$ (`2024–2025`, $n_{\text{cal}} = 4,859$ games):
1. For any new locked `2026` test game score $s^*$:
   - Fit isotonic regression (`stats::isoreg`) on $\mathcal{D}_{\text{cal}} \cup \{(s^*, 0)\}$ to obtain lower bound $p_0(s^*)$.
   - Fit isotonic regression (`stats::isoreg`) on $\mathcal{D}_{\text{cal}} \cup \{(s^*, 1)\}$ to obtain upper bound $p_1(s^*)$.
2. **Multiprobability Interval & Regularized Point Estimate:**
   $$[p_0(s^*),\; p_1(s^*)] \subseteq [0, 1], \qquad p_{\text{VA}}(s^*) = \frac{p_1(s^*)}{1 - p_0(s^*) + p_1(s^*)}, \qquad w(s^*) = p_1(s^*) - p_0(s^*).$$
3. **Conformal Abstention Rule:** Against market price $p_{\text{mkt}}$:
   - Trade `YES` only if $p_0(s^*) > p_{\text{mkt}}$ (guaranteed lower-bound edge).
   - Trade `NO` only if $p_1(s^*) < p_{\text{mkt}}$ (guaranteed upper-bound edge).
   - **`ABSTAIN`** whenever $p_{\text{mkt}} \in [p_0(s^*), p_1(s^*)]$.

---

## 3. Chronological Evaluation & Pre-Registered Gate (`ADR-021` Compliant)

- **Calibration Split:** `2024–2025` (`game_simulation_backtest_2024_2025.parquet`, `n = 4,859`).
- **Locked `2026` Evaluation Split:** `exp079_sim_v4_games_2026.parquet` (`engine == "V4_Full"`, `n = 2,429` games) + real `2026` Kalshi `KXMLBGAME` contracts (`market_benchmark_gate_2026.parquet`, strictly aggregated metrics only per `ADR-021`).
- **Bootstrap:** `4,000`-rep date-clustered bootstrap across `2026` game dates.
- **Pre-Registered Gate (`VALIDATED`):** Inductive Venn-Abers either (a) improves locked `2026` calibration (LogLoss or ECE) vs. `ADR-069` logistic temperature (`95%` date-clustered CI `< 0`), OR (b) Venn-Abers Conformal Abstention improves realized `KXMLBGAME` ROI / Shafer e-value wealth over unconstrained `ADR-069` point-edge trading while reducing trade volume/variance.
