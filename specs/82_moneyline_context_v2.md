# `EXP-082` Spec: Historical Moneyline Spine v2 (Catcher Framing + Bullpen Availability + Travel/Rest)

- **Experiment ID:** `EXP-082-MONEYLINE-CONTEXT-V2`
- **Tier:** Tier 3 (Team / Contextual Moneyline Spine)
- **Date:** 2026-12-16
- **Status:** `IN_PROGRESS`

---

## 1. Literature Grounding (`/srv/kb`)

1. **`[ABDWR3e, 94bfc6c173c4a1de]`** — *Analyzing Baseball Data with R (3e), Ch. 7: Catcher Framing*. Quantifies perimeter strike-zone called-strike probability and Empirical-Bayes catcher framing value (`CSAA`).
2. **`[Burris 2018, 94b7b64d527d0532]`** — *Out of Gas: Quantifying Fatigue in MLB Relievers*. Models short-term reliever pitch counts as cumulative fatigue reducing velocity and effectiveness.
3. **`[Song 2017, 10781826db9b0ea5]`** — *From the Home Team to Home Runs: How Jet Lag Impacts Major League Baseball*, *SLEEP* (`10.1093/sleepj/zsx050.146`). Documents circadian jet-lag performance penalties from cross-timezone MLB travel.
4. **`[Levernier 2006, 97024bd0c944d9e7]`** — *The Probability of Winning and the Effect of Home-Field Advantage: The Case of Major League Baseball*. Separates home-field advantage from travel/rest asymmetry.

---

## 2. Strictly Causal Feature Definitions (`d < game_date`)

All contextual features are computed strictly from games prior to `game_date` across the full `2015–2025` Statcast-era moneyline spine (`25,191` games; `2016–2025` rolling OOS = `22,763` games):

1. **Catcher Framing (`framing_diff = home_csaa_eb - away_csaa_eb`):**
   - Expected called-strike probability $\hat{p}_{\text{CS}}(\text{bin}_x, \text{bin}_z, \text{stand})$ estimated strictly on prior season(s) over taken shadow-zone pitches.
   - Strictly causal (`d < game_date`) expanding/rolling Empirical-Bayes framing rate $\text{CSAA}_{\text{EB}} = \frac{\sum \text{csaa}_{\text{prior}}}{n_{\text{prior}} + 300}$ assigned to each game's starting home and away catcher (`fielder_2`).
   - **2026 ABS Attenuation Diagnostic:** Compare catcher shadow-zone framing dispersion (`SD` across qualified catchers `>= 500` shadow pitches) in `2021–2025` vs. `2026` (ABS challenge era).
2. **Role-Based Bullpen Pitch Availability (`bp_pitches_1d_diff`, `bp_pitches_3d_diff`, `bp_hi_lev_3d_diff`):**
   - Strictly prior (`d - 1` and `[d - 3, d - 1]`) total reliever pitches and late-inning (`inning >= 7`) high-leverage reliever pitches from `v_statcast` (`away - home`, positive = away bullpen more fatigued).
3. **Travel Distance, Timezone Shift & Consecutive Days (`travel_km_diff`, `tz_shift_diff`, `consec_days_diff`):**
   - Haversine km from each team's prior game stadium (`park_id`), absolute UTC timezone shift `abs(tz - lag_tz)`, and consecutive calendar days played without an off-day (`away - home`, positive = away team more fatigued).

---

## 3. Nested Chronological Rolling OOS Ablation & Gate

For each test season $y \in \{2016..2025\}$, fit logistic regression strictly on `season < y` (`2015 .. y-1`):
- **`M0` (Base `EXP-063` Spine):** `elo_diff + sp_fip_diff + rd_diff + lineup_woba_diff + platoon_share_diff + is_day`
- **`M1` (+Catcher Framing):** `M0 + framing_diff`
- **`M2` (+Bullpen Pitch Availability):** `M0 + bp_pitches_1d_diff + bp_pitches_3d_diff + bp_hi_lev_3d_diff`
- **`M3` (+Travel & Circadian Rest):** `M0 + travel_km_diff + tz_shift_diff + consec_days_diff`
- **`M4` (Full Context v2):** `M0 + Framing + Bullpen + Travel/Rest`

**Pre-Registered Gate (`4,000`-rep date-clustered bootstrap across all `22,763` rolling OOS games):** `VALIDATED` if any contextual block or `M4` reduces OOS moneyline LogLoss with 95% date-clustered CI strictly `< 0` (`p_improve >= 0.95`); otherwise honestly `REJECTED`.
