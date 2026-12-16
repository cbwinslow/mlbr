# Cross-Disciplinary OpenAlex Research Frontier for `mlbr` (2026)

> **Purpose:** Curated, abstract-verified cross-disciplinary literature from **Fluid Dynamics / Physics**, **Computer Science / ML Calibration**, **Statistics & Quantitative Finance**, **Market Microstructure**, and **Dynamic Competing-Risks Survival / Biomechanics** selected to push `mlbr` beyond standard baseball-only sabermetrics.
> **Scope:** Every work below was retrieved from OpenAlex (`api.openalex.org`), screened by abstract and venue quality (not blindly taking the first baseball keyword hit), and mapped directly to a concrete tier (`Tier 1`–`Tier 5`) and experiment (`EXP-080`–`EXP-085`) in `mlbr`.

---

## 1. Curated 12-Paper Cross-Disciplinary Dossier

| # | Domain | Authors (Year) | Title | Venue | OpenAlex ID | DOI | Cites | OA | Target `mlbr` Tier |
|---|---|---|---|---|---|---|---:|---|---|
| 1 | Fluid Dynamics / Physics | Barton L. Smith, John Garrett & P. Dufour (2024) | *How seams alter boundary layer separation points on baseballs* | *Experiments in Fluids* | `W4391753337` | `10.1007/s00348-024-03771-3` | — | Yes | Tier 1 (SSW non-Magnus residuals) |
| 2 | Fluid Dynamics / CFD | Emin Issakhanian (2025) | *Numerical investigation of the aerodynamic force variations during rotation of a pitched baseball* | *Discover Mechanical Engineering* | `W4411687262` | — | — | Yes | Tier 1 (Pitch-level aerodynamics / Stuff+) |
| 3 | CS / ML Uncertainty | Anastasios N. Angelopoulos & Stephen Bates (2023) | *Conformal Prediction: A Gentle Introduction* | *Foundations & Trends in Machine Learning* | `W4361012985` | `10.1561/2200000101` | 4,161 | Yes | Tier 4/5 (Finite-sample prediction intervals & abstention) |
| 4 | CS / ML Calibration | Telmo M. Silva Filho, Hao Song, Miquel Perelló-Nieto, Raul Santos-Rodriguez, Meelis Kull & Peter Flach (2023) | *Classifier calibration: a survey on how to assess and improve predicted class probabilities* | *Machine Learning* | `W4376891107` | `10.1007/s10994-023-06336-7` | 524 | Yes | Tier 4/5 (Venn-Abers / isotonic calibration vs. logistic temp) |
| 5 | Statistics / Betting Theory | Glenn R. Shafer (2021) | *Testing by Betting: A Strategy for Statistical and Scientific Communication* | *JRSS Series A* | `W3159808052` | `10.1111/rssa.12647` | 338 | Yes | Tier 5 (Anytime-valid e-value live alpha monitor) |
| 6 | Quant Finance / Sports Markets | Nicholas G. Polson (2026) | *Elo Ratings, Implied Volatility and Kelly Betting in Sports Prediction Markets* | *SSRN* | `W7203757152` | — | — | Yes | Tier 5 (Implied-vol & uncertainty-shrunk Kelly) |
| 7 | Decision Analysis / Kelly | Michael R. Metel (2018) | *Kelly Betting on Horse Races with Uncertainty in Probability Estimates* | *Decision Analysis* | `W2605155485` | `10.1287/deca.2018.0372` | — | Yes | Tier 5 (Variance-penalized Kelly sizing) |
| 8 | Portfolio Optimization | Xiaoyu Xing, Ziyue Wang & Mingzhou Zhang (2025) | *Optimal Kelly Portfolio under Risk Constraints* | *Engineering* | `W4408875977` | — | — | Yes | Tier 5 (Correlated multi-market Kelly portfolio) |
| 9 | Market Microstructure | Thierry Foucault, Roman Kozhan & Wing Wah Tham (2016) | *Toxic Arbitrage* | *Review of Financial Studies* | `W4241344282` | `10.1093/rfs/hhw103` | 234 | Yes | Tier 5 (`EXP-081` live `KXMLBKS` maker-vs-taker guard) |
| 10 | Quantitative Finance | Marcos López de Prado (2023) | *Causal Factor Investing: Can Factor Investing Become Scientific?* | *Cambridge University Press* | `W4387520471` | `10.1017/9781009397315` | 65 | Yes | Tier 1–5 (Causal DAG discipline & deflated Sharpe) |
| 11 | Biomedical ML / Survival | Changhee Lee, Jinsung Yoon & Mihaela van der Schaar (2019) | *Dynamic-DeepHit: A Deep Learning Approach for Dynamic Survival Analysis With Competing Risks Based on Longitudinal Data* | *IEEE Trans. Biomedical Engineering* | `W2928673187` | `10.1109/tbme.2019.2909027` | 458 | No (abstract) | Tier 2 (`PECOTA-Bio v3` longitudinal `S1`/`S2` competing risks) |
| 12 | Biomedical ML / Biomechanics | Håvard Kvamme, Ørnulf Borgan & Ida Scheel (2019); Adam R. Nebel & Abigail C. Schmitt (2025) | *Time-to-Event Prediction with Neural Networks and Cox Regression* (*JMLR*, `W2973382503`, 425 cites, OA) & *Predicting elbow valgus torque from upper extremity baseball pitching kinematics using markerless motion capture* (*Sports Med. Health Sci.*, `W4408076827`, OA) | *JMLR* / *Sports Medicine and Health Science* | `W2973382503` / `W4408076827` | — | 425 / — | Yes | Tier 2 (Continuous-time hazard + arm-angle torque proxy) |

---

## 2. Five Bold Cross-Disciplinary Research Proposals for `mlbr`

### Proposal 1 — Physics-Grounded Seam-Shifted Wake (SSW) Non-Magnus Residuals (Tier 1)
- **Grounded in:** Smith, Garrett & Dufour (2024, `W4391753337`) and Issakhanian (2025, `W4411687262`).
- **Mechanism:** Standard `Stuff+` models treat `pfx_x` and `pfx_z` as undifferentiated movement. Wind-tunnel and CFD studies prove that seam-triggered asymmetric boundary-layer separation produces a **non-Magnus late-break force** that diverges from the spin-axis prediction (`spin_axis` vs. movement-inferred axis `atan2(pfx_z, pfx_x)`). Because batters visually extrapolate the early Magnus trajectory, late SSW deviation generates disproportionately high ground-ball and whiff rates per inch of break.
- **Concrete `mlbr` test:** Materialize `ssw_axis_diff_deg` and `ssw_non_magnus_in` in Silver `v_statcast_features` (2020–2026 Hawk-Eye era where `spin_axis` is tracked) and test whether adding SSW residuals improves `EXP-059` `Stuff+` out-of-sample whiff/run-value log-loss.

### Proposal 2 — Conformal & Venn-Abers Calibration with Abstention Bands (Tier 4/5)
- **Grounded in:** Angelopoulos & Bates (2023, `W4361012985`) and Silva Filho et al. (2023, `W4376891107`).
- **Mechanism:** `ADR-069` uses a 2-parameter global logistic temperature map (`hfa_logit`, `beta_temp`). While clean, it cannot produce finite-sample uncertainty intervals around a predicted probability. **Venn-Abers predictors** output a guaranteed probability interval $[p_0, p_1]$ for every contract; when the market price $p_{\text{mkt}}$ falls inside $[p_0, p_1]$, the model **abstains** rather than trading model estimation noise.
- **Concrete `mlbr` test:** Wrap `mlbr_calibrate_sim_probs()` with an inductive Venn-Abers / split-conformal calibration layer trained strictly on 2024–2025 out-of-sample `Sim-v4` draws and evaluate Sharpe/ROI on 2026–2027 contracts under abstention vs. raw edge thresholds.

### Proposal 3 — Shafer Anytime-Valid E-Value Live Alpha Monitor + Uncertainty-Aware Kelly (Tier 5 — **Shipped in `mlbr v0.4.3`**)
- **Grounded in:** Shafer (2021, `W3159808052`), Metel (2018, `W2605155485`), Polson (2026, `W7203757152`), and Xing et al. (2025, `W4408875977`).
- **Mechanism:**
  1. **Anytime-Valid E-Value Testing (`mlbr_evalue_betting_test()`):** Classical p-values break under continuous peeking during a 162-game live paper-trading season (`EXP-082`). Shafer's test martingale
     $$E_T = \prod_{t=1}^{T} \left(1 + f_t \frac{y_t - p_t}{p_t}\right), \quad f_t \in [0, 1)$$
     is strictly positive for all $p_t \in (0, 1)$ and satisfies $\mathbb{E}_{H_0}[E_\tau] \le 1$ at **any** stopping time $\tau$ (Ville's inequality: $\mathbb{P}_{H_0}(\sup_t E_t \ge 1/\alpha) \le \alpha$), giving a rigorous, peek-proof live alpha certificate (`anytime_p = min(1, 1 / max_e_value)`).
  2. **Uncertainty-Aware Multi-Market Kelly (`mlbr_price_game_slate()`):** Standard Kelly assumes $\hat{p}$ is exact. Following Metel (2018) and Polson (2026), shrinking the raw Kelly fraction by the Monte Carlo + model signal-to-noise ratio $\frac{\text{edge}^2}{\text{edge}^2 + \sigma_{\hat{p}}^2}$ automatically throttles sizing on noisy props or small-sim counts while preserving full fractional Kelly on high-conviction edges across **ML, Totals, Starter K, and Starter Outs**.

### Proposal 4 — Toxic-Arbitrage Microstructure Guard for Live `KXMLBKS` Execution (Tier 5 / `EXP-081`)
- **Grounded in:** Foucault, Kozhan & Tham (2016, `W4241344282`).
- **Mechanism:** Resting passive limit orders ("maker" quotes) on a prediction market are adversely selected during the 2–8 second latency window between a real-world pitch event (strikeout, walk, mound visit, injury) and MLB Gameday feed propagation. Foucault et al. formalize this as *toxic arbitrage* by faster takers picking off stale quotes.
- **Concrete `mlbr` test:** Inside `EXP-081`, implement a **pitch-event quote-cancel / spread-widening guard** triggered by live pitch-clock state and pitcher-count transitions (e.g., 2-strike counts, TTO3 high-pitch-count hook zones from `Sim-v4`), and measure realized maker fill adverse selection (mark-to-mid 30s post-fill) vs. naïve resting quotes.

### Proposal 5 — Longitudinal Competing-Risks `PECOTA-Bio v3` (Tier 2)
- **Grounded in:** Lee, Yoon & van der Schaar (2019, `W2928673187`), Kvamme et al. (2019, `W2973382503`), and Nebel & Schmitt (2025, `W4408076827`).
- **Mechanism:** `EXP-078` (`PECOTA-Bio v2`) proved that separating `S1` (Injury/IL) from `S2` (Healthy Skill Cliff) unlocks `-114.1 bps` log-loss (`AUC 0.721 -> 0.755`) using single-season snapshots. `Dynamic-DeepHit` updates cause-specific hazard curves **within-season** as longitudinal velocity, release-point drift, and arm-angle/valgus-torque proxies (Nebel & Schmitt 2025) arrive pitch-by-pitch.
- **Concrete `mlbr` test:** Upgrade `PECOTA-Bio` from annual off-season snapshots to a monthly/rolling-30-day competing-risks hazard update feeding live `PitcherProfile` adjustments into `mlbr_price_game_slate()`.

---

## 3. Optional `/srv/kb` Ingestion Reference

Per `mlbr` architectural boundaries, `mlbr` never mutates `/srv/kb` directly. To ingest the open-access works above into the local `/srv/kb` OpenAlex Knowledge Base, run the `/srv/kb` harvester CLI with the verified OpenAlex IDs:

```text
W4391753337 W4411687262 W4361012985 W4376891107 W3159808052 W7203757152 W2605155485 W4408875977 W4241344282 W4387520471 W2928673187 W2973382503 W4408076827
```
