# MLBR Strategic Roadmap & Recursive High-Stakes Task Tree

> Canonical living plan & progress tracker for the **5-Tier Hierarchical MLB Quantitative Platform**
> (`Atomic Pitch Telemetry → Player Projections → Team BaseRuns → Game Simulation → Prediction Market Valuation`).
> Last updated: **2026-12-18** (`main @ a999e80` | `36/36` proofs | `85/85` Study–Lab parity | `187/187` Quarto pages).

---

## 1. Platform Health Snapshot (5-Tier Audit)

| Tier | Production Engine | Grade | Verified State | Next High-Stakes Objective |
|:---|:---|:---:|:---|:---|
| **1. Atomic Pitch Telemetry & Neural** | `v_statcast_features` (`14.64M` pitches, NULL-clean, ZSTD, `36/36` proofs) + **PitchNet v2.1** (`model_v21.py`, pure-ONNX, live-vs-Silver `< 0.0025`) | **A** | Production-ready; atomic `materialize_v21.py`, `max_len=128` chunking | **`EXP-080` (`Sequencing Entropy+`)** counterfactual pitch sequencing & YoY skill stickiness |
| **2. Player Projections** | `EXP-004` (Marcel), `EXP-007` (PECOTA/ZiPS), `EXP-073` (`7.06 W` RMSE / `R²=0.625` on 2026), `EXP-077` (`PECOTA-Bio` v1: `ISO -22.8 bps`, `p=0.988`) | **A-** | `ADR-076` gated; Hawk-Eye `ISO` validated | **`EXP-078` (`PECOTA-Bio v2`)** competing-risks injury vs. skill collapse + start-by-start velocity slope + `ISO` wiring |
| **3. Team BaseRuns & Context** | `EXP-006/008/012/013/024` + `EXP-061..064` (`22,763`-game rolling moneyline spine) | **A-** | Clean historical spine | **`EXP-082` (`Moneyline Context v2`)** catcher framing, role-based bullpen availability, travel/timezone fatigue |
| **4. Game Monte Carlo Simulator** | **C99 `GameSimulator v3.0`** (`pkg/mlbr/src/game_sim.c`, `mlbr v0.3.0`, `1e-12` C-vs-R parity) | **A-** | Empirical 2021–2025 Retrosheet GIDP & baserunning | **`EXP-079` (`Sim-v4`)** pitch-count accumulation, TTO decay & empirical hook-hazard coupled C99 engine |
| **5. Prediction Markets** | Live `KXMLBKS` `K5` (`M4` + `PitchNet v2.1` + `C99`) + daily ingest timer (`mlbr-live-timestamps-ingest.timer`) + EOD settler | **A** | Proven positive alpha (`+13.98%` to `+23.02%` ROI at `+1c`) | **`EXP-081` (`Hot-Arm Microstructure`)** behavioral overreaction on `627M` Polymarket + 1-min 2026 Kalshi candles; 2027 live paper ops |

---

## 2. Master High-Stakes Objectives (Recursive Task Tree & Pre-Registered Gates)

> **Execution Protocol:** Every flagship objective below has a dedicated, versioned `/goal` prompt in `docs/goals/`. Run any objective end-to-end via `/goal docs/goals/<filename>.md` inside a short-lived feature worktree off `main`.

### Completed Flagship Initiatives
- [x] **`EXP-079` (`Sim-v4` / `mlbr v0.4.0` / `c99-v4.0`, Study 76 / Lab 76 / `ADR-078`):** Pitch-count accumulation, non-overlapping quadratic EOI/mid-inning hook hazard (`Val 2025 LL 0.1788`), & leverage-tiered bullpen in C99 (`1e-12` parity, `0/0/0` `R CMD check`). **`VALIDATED`** across all `2,429` locked `2026` games (`4,858` outings, `7.29M` C99 games in `25.2s`): **Starter Outs CRPS `-262 bps` (`p = 1.000`)**, **Starter K CRPS `-34.8 bps` (`p = 0.990`)**, starter pitch count `83.8` pred vs. `83.3` actual.
- [x] **`EXP-078` (`PECOTA-Bio v2`, Study 75 / Lab 75 / `ADR-077`):** Competing-risks decomposition (`S1` Workload/IL Collapse vs. `S2` Healthy Skill Cliff) + start-by-start OLS velocity/arm slopes & pitch-mix JSD. **`PARTIAL` (`cr_pass = TRUE`) BREAKTHROUGH:** Pure biomechanical trajectories (`M1_BioTraj`) crushed `M0` Marcel on locked `2026` OOS Pitcher `S2` Healthy Skill Cliff (**`-114.1 bps` LogLoss**, 95% CI `[-198.0, -36.5]`, `p = 0.998`; **AUC `0.721 → 0.755`**, `+0.0341`, `p = 1.000`). Clean Hawk-Eye `M1_Bio_ISO` beat 3-year Marcel `ISO` by `-7.50 bps` (`0.0389 → 0.0381`, `p = 0.822`).
- [x] **`EXP-077` (`PECOTA-Bio` v1, Study 74 / Lab 74 / `ADR-076`):** Strictly causal, survivorship-controlled evaluation of Hawk-Eye biomechanics & `PitchNet v2.1` on locked `2026` OOS (`n=523` pitchers, `393` hitters; 4,000-rep player-clustered bootstrap). Primary gate **`REJECTED`** (directional gains across all primary tasks, but 1-season MDEs span zero); secondary **Hitter `ISO` `M3` `VALIDATED`** (`-22.8 bps`, `95% CI [-43.1, -2.56]`, `p=0.988`).
- [x] **Knowledge Base (`/srv/kb`) Multi-Domain Upgrade (2026-12-15):** `3,987` curated docs, `100%` hybrid RRF embeddings, `P@5 = 0.9152`, `MRR = 0.9697`, `kb-mcp` server, `python/tools/search_kb.py`, and `.agents/skills/kb-research/SKILL.md`.

---

### Objective 1 (`P0` | Tier 2) — `EXP-078`: `PECOTA-Bio v2` (Competing-Risks Collapse, Start-by-Start Velocity Slope & `ISO` Promotion) — **DONE (2026-12-15)**
- **Goal-Seek Prompt:** [`docs/goals/exp078_pecota_bio_v2.md`](docs/goals/exp078_pecota_bio_v2.md)
- **Why High Stakes:** Directly resolves the 3 bottlenecks uncovered in `EXP-077`: (a) conflating acute workload/injury collapse with healthy skill decline, (b) coarse H2-minus-H1 velocity drift instead of start-by-start OLS velocity slope & pitch-mix shift entropy, and (c) wiring validated Hawk-Eye `bat_speed`/`blast_rate` into Tier-2 `ISO`/HR projections.
- **Recursive Sub-Tasks:**
  - [x] **1.1 Spec & Literature (`specs/78_pecota_bio_v2_competing_risks.md`):**
    - [x] Query `/srv/kb` for competing-risks survival analysis (Fine-Gray / cause-specific hazards) & pitcher workload/injury slope models.
    - [x] Pre-register 3 mutually exclusive season `t+1` states: `S0 = Healthy Stable`, `S1 = Workload/IL Collapse (BF/PA <= 50%)`, `S2 = Healthy Skill Cliff (BF/PA > 50% & >= 1 SD rate drop)`.
  - [x] **1.2 Fine-Grained Causal Trajectory Features (DuckDB SQL over `v_statcast_features` + `v_statcast_biomechanics`):**
    - [x] Compute start-by-start / appearance-by-appearance **OLS fastball velocity slope** (`v_ff_slope_per_30d`), late-season velocity trough (`v_ff_last5_minus_season`), **arm-angle drift slope**, and **pitch-mix Jensen-Shannon divergence** (H2 vs. H1 arsenal shift) for pitchers (`2020–2026`).
    - [x] Compute month-by-month **bat-speed OLS slope**, **90th-percentile bat speed** (`bat_speed_p90`), **fast-swing rate (`>= 75 mph`)**, and **squared-up/blast trend** for hitters (`2023–2026`).
  - [x] **1.3 Multinomial Competing-Risks & Tier-2 `ISO` Bridge (`models/78_pecota_bio_v2_competing_risks.R`):**
    - [x] Fit nested Ridge multinomial (`M0` Marcel+Age vs. `M1` +Trajectory Bio vs. `M3` Full) on `train` / `val` (`2024→2025`) / locked `2026` OOS.
    - [x] Evaluate cause-specific `S1` (Workload Collapse) and `S2` (Healthy Skill Cliff) LogLoss & AUC separately with 4,000-rep player-clustered bootstrap.
    - [x] Benchmark a clean **Hawk-Eye `ISO`/HR Tier-2 projection module** (`M0` Marcel `ISO` vs. `M1_Bio` `bat_speed + blast_rate + swing_length` vs. `EXP-073` team run-scoring impact).
  - [x] **1.4 Publication, Audit & Closeout:**
    - [x] Generate 3 Dark Cyber 4-asset figures (`fig_78_competing_risks_calibration`, `fig_78_velo_slope_trajectories`, `fig_78_iso_power_bridge`), Gold ZSTD Parquets, `EXP-078` registry entry, `ADR-077`, Study 75 + Lab 75 (`75/75` parity), independent audit, and full `make verify`.
- **Success Criteria / Pre-Registered Gate:**
  - `S1` (Workload Collapse) OR `S2` (Healthy Skill Cliff) multiclass/binary LogLoss `95% clustered CI hi < 0` vs. `M0` on locked `2026` OOS; AND Hitter `ISO` `M1_Bio` confirms `95% CI hi < 0` without pitcher-trained `PitchNet v2.1`.

---

### Objective 2 (`P0` | Tier 1 → Tier 4) — `EXP-079`: `Sim-v4` Pitch-Count & Hook-Hazard Coupled C99 Neural Monte Carlo Simulator — **DONE (2026-12-16)**
- **Goal-Seek Prompt:** [`docs/goals/exp079_sim_v4_hook_coupled.md`](docs/goals/exp079_sim_v4_hook_coupled.md)
- **Why High Stakes:** Upgrades `mlbr`'s flagship C99 `GameSimulator v3.0` (`pkg/mlbr/src/game_sim.c`) from static PA-level starter BF draws to a **pitch-count-aware, TTO-decaying, empirically hook-coupled** simulator — directly improving full-game win probability, F5/full-game totals, starter K distributions, and live in-game win expectancy (`mlbr v0.4.0`).
- **Recursive Sub-Tasks:**
  - [x] **2.1 Spec & Empirical Pitch-Per-PA / Hook Calibration (`specs/79_sim_v4_pitch_count_hook_engine.md`):**
    - [x] Fit strictly causal (`2021–2024` train / `2025` val) empirical **pitches-per-PA distributions** conditional on PA outcome (`SO`, `BB`, `HR`, `1B`, `2B`, `3B`, `OUT`) and pitcher pitch-efficiency tier.
    - [x] Fit strictly causal **within-game TTO velocity/K/wOBA decay** and **end-of-inning / mid-inning managerial hook hazard** (`pitches_so_far`, `I((pitches_so_far - 60)^2)`, `inning`, `runs_allowed`, `score_diff`, `tto`).
  - [x] **2.2 C99 Engine Upgrade (`pkg/mlbr/src/game_sim.c` → `c99-v4.0`, `mlbr v0.4.0`):**
    - [x] Add optional `sim_mode = c("pa_v3", "pitch_hook_v4")` to `SimConfig` (`pkg/mlbr/R/domain_s7.R`) keeping 100% backward compatibility with `c99-v3.0`.
    - [x] Implement dynamic pitch-count accumulation, TTO multiplier curve, stochastic hook check, and multi-tier bullpen handoff (`high_leverage` vs. `low_leverage` reliever profiles) in C99 + exact R reference implementation.
    - [x] Lock `1e-12` C-vs-R parity unit tests in `pkg/mlbr/tests/testthat/test-game-simulator.R` and verify `R CMD check` `0/0/0`.
  - [x] **2.3 Locked `2026` Full-Season Benchmark (`models/79_sim_v4_benchmark.R`):**
    - [x] Benchmark `c99-v4.0` vs. `c99-v3.0` across all `2,429` locked `2026` MLB regular-season games on: (a) Full-Game Win Prob LogLoss & Brier, (b) F5 & Full-Game Totals RMSE/CRPS, (c) Starter `IP` & `K` distribution calibration (KS / CRPS).
    - [x] Compute date-clustered 4,000-rep bootstrap 95% CIs (`MDE`, calibration slope).
  - [x] **2.4 Publication, Audit & Closeout:**
    - [x] 3 Dark Cyber 4-asset figures, Gold ZSTD Parquets, `EXP-079`, `ADR-078`, Study 76 + Lab 76 (`76/76` parity), independent audit, `R CMD check 0/0/0`, full `make verify`.
- **Success Criteria / Pre-Registered Gate:**
  - `c99-v4.0` maintains `1e-12` C-vs-R parity and `0/0/0` `R CMD check`; beats `c99-v3.0` with `95% date-clustered CI hi < 0` on at least one of (Full-Game Win LogLoss, Totals CRPS, or Starter K/IP CRPS) with zero degradation (`> 2 bps`) on the others.

---

### Objective 3 (`P1` | Tier 1) — `EXP-080`: Counterfactual Pitch Sequencing & Information-Theory Run Value (`Sequencing Entropy+`) — **DONE (2026-12-16)**
- **Goal-Seek Prompt:** [`docs/goals/exp080_sequencing_entropy_plus.md`](docs/goals/exp080_sequencing_entropy_plus.md)
- **Why High Stakes:** Answers a genuinely novel open-sabermetrics question using `PitchNet v2.1`'s calibrated `next_pitch` entropy (`pn21_next_entropy`) and conditional `P(whiff|swing)` / `P(cs|take)` / `xwOBA` heads: *how many runs per 100 pitches do pitchers/catchers leave on the table via predictability vs. suboptimal pitch selection, and is `Sequencing IQ+` a sticky YoY skill?*
- **Recursive Sub-Tasks:**
  - [x] **3.1 Spec & KB Literature (`specs/80_sequencing_entropy_counterfactual.md`):**
    - [x] Search `/srv/kb` for game-theoretic pitch sequencing, mixed-strategy Nash equilibria, and information-theory entropy in baseball.
    - [x] Formalize **Expected Pitch Run Value** $\widehat{\text{RV}}(p_t \mid h_{t-1})$ and **Counterfactual Optimal-Arsenal Gap** $\Delta \text{RV}_{\text{seq}} = \mathbb{E}_{\pi_{\text{obs}}}[\widehat{\text{RV}}] - \min_{k \in \mathcal{A}_p} \widehat{\text{RV}}(k \mid h_{t-1})$ with overlap/positivity diagnostics.
  - [x] **3.2 Full-Population Computation (`2020–2026`, `~4.5M` pitches via DuckDB + ONNX):**
    - [x] Compute count- and arsenal-size-normalized `Sequencing Entropy+` (`z`-scored within pitcher repertoire size `k` and count state) and counterfactual `Sequencing IQ+` across `2020–2026`.
    - [x] Decompose variance across `pitcher` vs. `catcher` vs. `pitcher × catcher` battery pairs using `mlbr_crossed_re_fit()` mixed-effects models (split-half & YoY reliability $r$).
  - [x] **3.3 Predictive Validation (`2025 → 2026` Locked OOS):**
    - [x] Test whether `Sequencing Entropy+` and `Sequencing IQ+` predict next-season `K-BB%`, `FIP`, and TTO decay above `Stuff+` / `PitchNet v2.1` baseline (`4,000`-rep player-clustered bootstrap).
  - [x] **3.4 Publication, Audit & Closeout:**
    - [x] 3 Dark Cyber 4-asset figures (including pitcher/catcher leaderboards & count-state entropy heatmaps), Gold ZSTD Parquets, `EXP-080`, `ADR-079`, Study 77 + Lab 77, independent audit, full `make verify`.
- **Success Criteria / Pre-Registered Gate:**
  - Split-half reliability $r > 0.60$ and YoY reliability $r > 0.40$ after controlling for arsenal size; honest clustered-bootstrap gate on `2026` OOS incremental run-prevention value (**VALIDATED**: Split-half SB `0.956`, YoY `0.558`, Locked 2026 FIP RMSE `-98.9 bps`, `p_boot = 0.955`).

---

### Objective 4 (`P1` | Tier 5) — `EXP-081`: Live Prediction-Market Microstructure & "Hot-Arm" Behavioral Overreaction — **DONE (2026-12-16)**
- **Goal-Seek Prompt:** [`docs/goals/exp081_hot_arm_microstructure.md`](docs/goals/exp081_hot_arm_microstructure.md)
- **Why High Stakes:** Tests behavioral finance's "hot-hand / hot-arm" overreaction hypothesis directly on our `627M` Polymarket rows and 1-minute `2026` Kalshi `KXMLBKS` / `KXMLBGAME` candles — explaining *structurally why* `KXMLBKS NO_Only` captures `+14% to +23%` ROI and whether live `KXMLBGAME` exhibits exploitable post-big-inning mean reversion.
- **Recursive Sub-Tasks:**
  - [x] **4.1 Spec, Privacy Guard (`ADR-021`) & KB Literature (`specs/81_hot_arm_market_microstructure.md`):**
    - [x] Query `/srv/kb` (`--topic prediction-markets` & `--topic baseball`) for hot-hand fallacy, sports-betting overreaction, and prediction-market microstructure papers.
    - [x] Strictly enforce `ADR-021` (zero raw Kalshi/Polymarket prices leaked into `data/gold/` or `site/`; publish only aggregated statistics, basis-point deltas, and calibration curves) and **freeze 2026 H2 `KXMLBKS` production hyperparameters** (diagnostic/explanatory study only).
  - [x] **4.2 Event-Study Alignment (1-Min Candles × Statcast Inning-End Timestamps):**
    - [x] Align `2026` `KXMLBKS` 1-minute candles around 2-K and 3-K innings (`"Hot-Arm"` shocks) vs. 0-K innings (`"Cold-Arm"` shocks).
    - [x] Measure immediate market implied-probability jump $\Delta p_{\text{mkt}}$ vs. conjugate Bayesian / `PitchNet v2.1` rational posterior jump $\Delta p_{\text{Bayes}}$ (`Overreaction Ratio` = $\Delta p_{\text{mkt}} / \Delta p_{\text{Bayes}}$).
    - [x] Replicate impulse-response & inning-by-inning underreaction audit (`Inn 2–5`, `OR = 0.598x -> 0.484x`) across `50,710` locked `2026 H2` checkpoints.
  - [x] **4.3 Markout, Mean-Reversion & Liquidity Audit:**
    - [x] Compute 5-min, 15-min, 30-min, and settlement markouts conditional on burst magnitude, spread, and pitch-count hook zone, with date-clustered 4,000-rep bootstrap 95% CIs.
  - [x] **4.4 Publication, Audit & Closeout:**
    - [x] 3 Dark Cyber 4-asset figures (event-study impulse response, overreaction ratio by burst, alpha attribution markout), Gold aggregated Parquets, `EXP-081`, `ADR-080`, Study 78 + Lab 78, independent audit, full `make verify`.
- **Success Criteria / Pre-Registered Gate:**
  - Date-clustered 95% CI on `Overreaction Ratio > 1.0` after 2+ K innings in `KXMLBKS` (**HONESTLY `REJECTED`**: `OR = 0.580x` `[0.552, 0.607]`, `p = 0.000` — proving **symmetric sticky-quote underreaction** drives `102.5%` of `NO_Only` alpha in `0–1 K` innings, peaking at `+10.41%` ROI in `>=65 P` hook zones).

---

### Objective 5 (`P1` | Tier 3) — `EXP-082`: Historical Moneyline Spine v2 (Catcher Framing + Bullpen Availability + Travel/Rest) — **DONE (2026-12-16)**
- **Goal-Seek Prompt:** [`docs/goals/exp082_moneyline_context_v2.md`](docs/goals/exp082_moneyline_context_v2.md)
- **Why High Stakes:** Closes the final Tier-3 contextual gap on our `22,763`-game historical rolling moneyline spine (`EXP-061..064`) by adding strictly causal catcher framing (`EXP-012`, with 2026 ABS interaction!), role-based bullpen pitch-count fatigue (`1d/3d/7d` rolling workloads), and cross-timezone travel/rest (`EXP-022`).
- **Recursive Sub-Tasks:**
  - [x] **5.1 Spec & Causal Feature Engineering (`specs/82_moneyline_context_v2.md`):**
    - [x] Build strictly `d < game_date` catcher framing runs saved (`csaa_pitch` rolling EB prior, plus `2026` ABS attenuation diagnostic).
    - [x] Build strictly `d < game_date` bullpen availability index (reliever pitches thrown in last 1d, 3d + high-leverage `inn >= 7` 3d pitches).
    - [x] Build strictly `d < game_date` travel distance (Haversine stadium km), timezone shift (`abs(delta_tz)`), and consecutive-day streak features.
  - [x] **5.2 Multi-Season Rolling Evaluation (`models/82_moneyline_context_v2.R`):**
    - [x] Benchmark nested ablations (`Base EXP-063` → `+Framing` → `+Bullpen` → `+Travel/Rest` → `Full`) across `2016–2025` rolling OOS (`22,763` games, `date-clustered` 4,000-rep bootstrap LogLoss & Brier).
  - [x] **5.3 Publication, Audit & Closeout:**
    - [x] 3 Dark Cyber 4-asset figures, Gold ZSTD Parquets, `EXP-082`, `ADR-081`, Study 79 + Lab 79, free-tier (`opencode/muse-ember-1.1-free`) + independent audit, full `make verify`.
- **Success Criteria / Pre-Registered Gate:**
  - Pooled OOS (`2016–2025`) LogLoss reduction with `95% date-clustered CI hi < 0` (**HONESTLY `REJECTED`**: `M1_Framing` `-0.41 bps` `[-2.54, +1.71]` only positive block; `2026` ABS cuts catcher framing SD by **`-27.0%`**, `207.2 → 151.4 bps`).

---

## 3. 2027 Opening Day Pre-Flight & Production Ops Checklist (`P0` Seasonal)

- [x] Install & enable `mlbr-live-timestamps-ingest.timer` (`09:30 UTC` daily telemetry + schedule snapshot).
- [x] Gate `AUD-065` quadratic pitch-count hook hazard (`EXP-076` / `ADR-075`; held out of prod until 2027 H1).
- [x] Harden `python/pitchnet/` & rebuild full-population Silver `statcast_features` (`14.64M` pitches, `36/36` proofs).
- [ ] **March 2027 Opening Day Launch:**
  - [ ] Enable `ops/mlbr-live-kprop-paper.timer` and `ops/mlbr-live-kprop-settle.timer`; verify dry-run EOD settlement.
  - [ ] Re-run `EXP-073` 2027 win-total & 12-team bracket projections on `c99-v3.0` (`mlbr v0.3.0`, or `c99-v4.0` if `EXP-079` promotes) with final Opening Day 26-man rosters + `EXP-078` Hawk-Eye `ISO` prior.
- [ ] **July 2027 Mid-Season Re-Gate:**
  - [ ] Re-gate `EXP-076` quadratic hook hazard (`I((pitches - 60)^2)`) on combined `2026 H2 + 2027 H1` (`MDE ~3 bps`).
- [ ] **October 2027 Post-Season Re-Gate:**
  - [ ] Re-gate `EXP-077` / `EXP-078` (`PECOTA-Bio`) on combined `2026 + 2027` locked OOS (`MDE` halved).

---

## 4. Platform, Repo & CI Hygiene Backlog (`P2`)

- [x] **Quarto Site Deployment (`site/docs/` untracked, `ADR-088`):** Removed rendered `site/docs/` (~486 MB, 542 files) from the `main` index and gitignored it; published locally via `make deploy-site` → orphan `gh-pages` branch (`ops/deploy_site_gh_pages.sh`) because 63 executable qmds require the local data lake. Historical blobs remain in git history; history rewrite deferred.
- [ ] **PyTorch ONNX Export Modernization:** Migrate `torch.onnx.export(..., dynamo=True)` in `python/pitchnet/model_v2*.py` when upgrading PyTorch to clear deprecation warnings.
- [ ] **PitchNet `v2.2` Silver Column Cleanup (Post-2027):** Rename legacy `pn21_next_*` / `pn21_csw_cum` columns in Silver when rebuilding PitchNet v2.2.
- [x] **Register `kb-mcp` in Antigravity MCP config** (live & verified across all 7 tools).
- [ ] **Optional `/srv/kb` Local Ingestion:** Run `kb ingest-local` for remaining ~150 uningested local files.


---

## 5. Wave 2 — Cross-Disciplinary Frontier Objectives (`EXP-083..085` | 6-Loop Goal-Seek Looper)

- **Framework:** [`docs/GOAL_SEEK_LOOPER.md`](docs/GOAL_SEEK_LOOPER.md) (KB/OpenAlex Research → Spec/Build/Verify → Free-Tier 2nd-Opinion Audit → Proactive Improvement → Macro 5-Tier Impact → `pro`/Carbon Escalation).
- [x] **Objective 6 (`P0` | Tier 1 Physics) — `EXP-083`: Seam-Shifted Wake Non-Magnus Physics Residuals** ([`docs/goals/exp083_ssw_non_magnus_physics.md`](docs/goals/exp083_ssw_non_magnus_physics.md)) — **DONE (2026-12-16, `VALIDATED`: `-9.17 bps` GB|BIP, `-9.15 bps` Whiff|Swing `P(imp)=1.000`, de-confounded YoY `r=0.875`, Study 80 + Lab 80, `ADR-082`)**
- [x] **Objective 7 (`P0` | Tier 4/5 Calibration) — `EXP-084`: Venn-Abers Conformal Calibration & Abstention on `Sim-v4`** ([`docs/goals/exp084_venn_abers_conformal_calibration.md`](docs/goals/exp084_venn_abers_conformal_calibration.md)) — **DONE (2026-12-16, `mlbr v0.4.5` `0/0/0`: `ADR-069` retained for point cal `ECE=0.0152`; VA abstention cut KXMLBGAME losses `-3.27% -> -0.75%`; Shafer `E < 1` confirms pre-game ML efficiency; Study 81 + Lab 81, `ADR-083`)**
- [x] **Objective 8 (`P1` | Tier 3 v3) — `EXP-085`: Ridge-Regularized Orthogonal Contextual Moneyline Spine v3** ([`docs/goals/exp085_ridge_moneyline_v3.md`](docs/goals/exp085_ridge_moneyline_v3.md)) — **DONE (2026-12-16, `REJECTED` on 95% CI gate: `max |r|` cut `0.869 -> 0.095`; `M4_V3_RidgeCtx` `-0.55 bps` `[-2.32, +1.15]` 8/10 seasons & `-3.02 bps` on `2026` overlay; `M0b_Base_Ridge` isolates `-1.73 bps` `P=0.969` for 2027; Study 82 + Lab 82, `ADR-084`)**


---

## 6. Wave 3 — Live Alpha Execution & 5-Tier Portfolio Unification (`EXP-086..087`)

- **Framework:** [`docs/GOAL_SEEK_LOOPER.md`](docs/GOAL_SEEK_LOOPER.md) (all 6 loops, strict `ADR-075` 2026 H2 freeze & `ADR-021` privacy).
- [x] **Objective 9 (`P0` | Tier 5 Live Execution) — `EXP-086`: Live In-Game `KXMLBKS` CVAP Abstention & `0–1 K` Sticky-Quote Execution Engine** ([`docs/goals/exp086_live_kxmlbks_cvap_execution.md`](docs/goals/exp086_live_kxmlbks_cvap_execution.md)) — **DONE (2026-12-16, `mlbr v0.4.7` `0/0/0` 500× weighted PAVA: H2 `ECE=0.0060`; Net Taker ROI `+5.71%` `[+2.47, +8.72]` / exploratory `P1` `+11.59%` DD `-2.32%`; CVAP increment gate `REJECTED` with valid start-clustered Shafer `E_clus=2.37-2.82`; Study 83 + Lab 83, `ADR-085`)**
- [x] **Objective 10 (`P0` | Tier 1→5 Unification) — `EXP-087`: Unified 5-Tier Slate Pricer & Correlated Multi-Market Portfolio Backtest** ([`docs/goals/exp087_unified_5tier_portfolio.md`](docs/goals/exp087_unified_5tier_portfolio.md)) — **DONE (2026-12-18, `ADR-087`: `S2_Corr_Epistemic` adopted as default multi-market sizer `log_calmar 23.39->24.40`, `E_clus 49.3->56.7`, `DD -17.2%`; `S3_CVAP` cuts realistic `R2` DD `-41.1%` & `R1` gate honestly `REJECTED` at `18.9%`; Study 85 + Lab 85)**
- [x] **Objective 11 (`P0` | Tier 2 + Tier 5 Ops) — `EXP-088`: Variance-Stabilized `Sqrt`/`Log` Tier-2 Projections (`-18.0 bps` FIP, `P=0.997`) & Live `KXMLBKS` Latency/Slippage Frontier** ([`docs/goals/exp088_sqrt_fip_and_latency_execution.md`](docs/goals/exp088_sqrt_fip_and_latency_execution.md)) — **DONE (2026-12-17, `VALIDATED`, `mlbr v0.4.9` `0/0/0`: `Sqrt_VarCorr` FIP `-18.15 bps` `[-31.1, -5.6]` `P=0.9988` `bias=-0.0099`, ERA `-19.47 bps`, HR/9 `-16.61 bps`, locked `2026` `-20.74 bps`; frozen-cohort `KXMLBKS` `<= 2c` IOC / `<= 60s` guardrail `+2.59%–+4.15%`; Study 84 + Lab 84, `ADR-086`)**
