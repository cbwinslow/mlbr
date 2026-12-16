# `EXP-080` Spec: Counterfactual Pitch Sequencing & Information-Theory Run Value (`Sequencing Entropy+` & `Sequencing IQ+`)

- **Experiment ID:** `EXP-080-SEQUENCING-ENTROPY-PLUS`
- **Tier:** Tier 1 (Atomic Pitch Telemetry → Information-Theoretic Pitch Selection)
- **Date:** 2026-12-16
- **Status:** `IN_PROGRESS`

---

## 1. Literature Grounding (`/srv/kb`)

1. **`[Weinstein-Gould 2009, ba294edfddcf2e05]`** — *Keeping the Hitter Off Balance: Mixed Strategies in Baseball*, *JQAS* (`10.2202/1559-0410.1173`). Formalizes the pitcher–batter duel as a repeated zero-sum game where optimal mixed strategies require unpredictable pitch-type randomization.
2. **`[White 2024, 24737d44a74d0f73]`** — *Changing It Up: Determining the Nash Equilibria for Major League Baseball Pitchers* (`10.1177/00027642241235829`). Estimates pitcher-specific mixed-strategy Nash equilibria and shows measurable deviations from optimal pitch-type mixtures.
3. **`[Ferrando 2026, 112a0f72c52139e2]`** — *Baseball, An Extensive-Form Game-Theoretic Duel*. Models the plate appearance as an extensive-form sequential game on Statcast data with dynamic-programming best-response duals.
4. **`[Powers 2026, 643cb96b0f1caccd]`** — *Strategies under a pickoff limit in baseball: A zero-sum sequential game with multilevel models*. Demonstrates hierarchical variance decomposition across strategic actors in sequential baseball games.

---

## 2. Scientific Questions & Primary Hypotheses

Using `v_statcast_pitchnet_v21` joined with `v_statcast` across all `2020–2026` Statcast pitches (`4,531,440` pitches; `714,073` locked 2026 OOS pitches):

1. **H1 (Predictability & Secular Drift):** MLB pitch-sequencing entropy (`pn21_next_entropy`) varies systematically by count and arsenal size and has increased monotonically from `2020` to `2026`.
2. **H2 (Counterfactual Pitch-Selection Value):** Restricting strictly to supported pitches ($\ge 5\%$ usage, $\ge 25$ pitches in pitcher-season) with Empirical-Bayes shrinkage ($m = 15$ pitches), pitchers/catchers leave measurable runs/100 pitches on the table relative to optimal context-conditioned selection, while active selection beats uniform randomization (`SelGain > 0`).
3. **H3 (Battery Variance Decomposition & Stickiness):** Repertoire- and count-normalized `Sequencing Entropy+` and `Sequencing IQ+` exhibit high split-half reliability and YoY stickiness ($r_{\text{YoY}}$), with variance decomposed via `lme4` into Pitcher, Catcher (`fielder_2`), and Battery (`pitcher:catcher`) random effects.
4. **H4 (Locked 2026 OOS Predictive Gate):** Adding strictly prior `2025` `Sequencing Entropy+` and `Sequencing IQ+` to a strong `M0` baseline (`2025` Marcel `K-BB%`/`FIP` + `PitchNet v2.1` expected run value) improves locked `2026` OOS RMSE on `K-BB%`, `FIP`, or `TTO3 - TTO1` decay.

---

## 3. Mathematical Formulation

### 3.1 Arsenal- & Count-Normalized `Sequencing Entropy+`
For pitch $t$ thrown by pitcher $i$ in season $y$, count $c_t \in \{0\text{-}0,\dots,3\text{-}2\}$, with active arsenal size $K_{i,y} = |\{k : \text{usage}_{i,y}(k) \ge 0.05\}|$ and role $r_{i,y} \in \{\text{SP}, \text{RP}\}$:
$$e^{\text{ent}}_t = H_t - \hat{\mu}^{\text{ent}}_{y}(c_t, K_{i,y}^{\text{bin}}, r_{i,y})$$
where $H_t = \texttt{pn21\_next\_entropy}_t$ and $\hat{\mu}^{\text{ent}}_{y}$ is the mean entropy in that `(count, arsenal_bin, role)` stratum. Aggregating to pitcher-season $(i, y)$ and standardizing across qualified pitchers ($\ge 500$ pitches):
$$\text{Sequencing Entropy+}_{i,y} = 100 + 10 \cdot \frac{\bar{e}^{\text{ent}}_{i,y} - \mu_y}{\sigma_y}.$$

### 3.2 Counterfactual Pitch Run Value & `Sequencing IQ+`
1. **Expected Pitch Run Value Model (Fit Strictly on `2020–2024` Train Split):**
   $$\widehat{\text{RV}}_t = \hat{\beta}_0(c_t) + \hat{\beta}_1\,\hat{p}_{\text{whiff},t} + \hat{\beta}_2\,\hat{p}_{\text{cs},t} + \hat{\beta}_3\,\hat{p}_{\text{bip},t} + \hat{\beta}_4\,\hat{p}_{\text{bip},t}\cdot\widehat{\text{wOBA}}_{\text{bip},t}$$
   trained via OLS against realized `delta_run_exp` (negative = better for pitcher).
2. **Positivity / Support & Empirical-Bayes Shrinkage:**
   Restrict candidate pitches $\mathcal{A}_{i,y}$ strictly to `pitch_type` values with $\ge 5\%$ usage and $\ge 25$ pitches in $(i, y)$. For each context $(c, s)$ (`count_bucket` $\times$ `stand`) and pitch $k \in \mathcal{A}_{i,y}$:
   $$\widehat{Q}_{i,y}(k \mid c, s) = \frac{n_{i,y}(k,c,s)\,\bar{R}_{i,y}(k,c,s) + m\,\bar{R}_{i,y}(k)}{n_{i,y}(k,c,s) + m}, \quad m = 15.$$
3. **Selection Gain & Optimal Gap (Runs / 100 Pitches):**
   - **Optimal Gap (left on table):** $\text{OptGap}_{i,y} = 100 \sum_{c,s} w_{i,y}(c,s)\left[\sum_{k} \hat{\pi}_{i,y}(k\mid c,s)\widehat{Q}_{i,y}(k\mid c,s) - \min_{k \in \mathcal{A}_{i,y}} \widehat{Q}_{i,y}(k\mid c,s)\right]$.
   - **Selection Gain (vs. uniform over $\mathcal{A}_{i,y}$):** $\text{SelGain}_{i,y} = 100 \sum_{c,s} w_{i,y}(c,s)\left[\frac{1}{|\mathcal{A}_{i,y}|}\sum_{k}\widehat{Q}_{i,y}(k\mid c,s) - \sum_{k}\hat{\pi}_{i,y}(k\mid c,s)\widehat{Q}_{i,y}(k\mid c,s)\right]$.
   - **`Sequencing IQ+`:** Standardized `SelGain` (mean `100`, SD `10`, higher = sharper context-aware pitch selection).

### 3.3 Battery Mixed-Effects Decomposition (`lme4`)
On pitcher-catcher-game observations (`>= 15` pitches per battery-game) in `2021–2025`:
$$\bar{e}^{\text{ent}}_{i,j,g} = \alpha + u_i^{\text{pitcher}} + u_j^{\text{catcher}} + u_{i,j}^{\text{battery}} + \varepsilon_{i,j,g}$$
reporting variance shares $\sigma^2_{\text{pitcher}}, \sigma^2_{\text{catcher}}, \sigma^2_{\text{battery}}, \sigma^2_{\varepsilon}$.

---

## 4. Temporal Split & Promotion Gate

- **Expected RV Calibration Split:** `2020–2024` (train), applied causally to `2025` and `2026`.
- **OOS Regression Calibration Split:** `2021→2022`, `2022→2023`, `2023→2024`, `2024→2025` (pooled chronological `y-1 → y` pairs).
- **Locked OOS Evaluation Split:** `2025 → 2026` (never touched during fitting).
- **Uncertainty Quantification:** `4,000`-rep player-clustered paired bootstrap on locked `2026` pitchers (`>= 500` pitches in `2025` and `>= 30 IP` in `2026`).
- **Primary Gate (`VALIDATED`):** `M1` improves locked `2026` OOS RMSE on `K-BB%` OR `FIP` by $\ge 50\text{ bps}$ with $p_{\text{boot}} \ge 0.95$. Otherwise log `REJECTED` honestly while preserving the validated descriptive/variance-decomposition assets.
