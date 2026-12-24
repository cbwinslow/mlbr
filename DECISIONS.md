# Architecture Decision Records (`mlbr`)

Concise log of lasting architectural, storage, and methodological decisions for `mlbr`. Add a new ADR whenever a non-obvious design choice is settled so future sessions do not re-litigate it.

---

## ADR-001: ZSTD-Compressed, Sorted, Hive-Partitioned Apache Parquet + DuckDB/Arrow Compute
- **Status:** Accepted (2026-11-18)
- **Context:** The `mlbr` lake stores 14.64M+ Statcast pitches and 125+ seasons across Retrosheet, FanGraphs, Chadwick, Lahman, and NCAA. Monolithic `.duckdb` files introduce single-writer lock contention across R, Python, and Quarto processes, while `.sql` dumps are slow and bloated.
- **Decision:** Standardize on Apache Parquet with **ZSTD compression** (`ROW_GROUP_SIZE = 100000`), Hive-partitioned by `game_year`, and sorted by `(pitcher, game_date, game_pk, at_bat_number, pitch_number)`. Mount via zero-copy DuckDB views (`mlbr::lake_duckdb()`) and Arrow/Polars (`pyarrow` / `polars.scan_parquet`). Reserve Arrow IPC/Feather strictly for ephemeral scratch IPC.
- **Consequences:** Sub-50ms analytical queries (~39ms on `v_statcast_features`) via min-max row-group pruning, concurrent multi-engine reads (R + Python), and compact disk footprint.

## ADR-002: Medallion Architecture & Full-Population Silver Materialization
- **Status:** Accepted
- **Context:** Ad-hoc feature engineering inside notebooks causes formula drift, inconsistent sample filters, and slow repeated recomputation.
- **Decision:** Enforce strict Bronze (`data/raw/`, 100% zero-drop schema fidelity), Silver (`data/features/`, full-population materialized features keyed by `game_pk`, `at_bat_number`, `pitch_number`), and Gold (`data/processed/`, `data/models/`) tiers. Validated metrics must be codified in `R/materialize_*.R` and `sql/`.
- **Consequences:** Every downstream study, workbook, and model inherits identical, audited feature definitions over the full population.

## ADR-003: Strict Chronological Validation & 4-Asset Preservation
- **Status:** Accepted
- **Context:** Baseball forecasting models are highly vulnerable to temporal leakage (training on future seasons/dates) and unreproducible figures.
- **Decision:** All predictive models must use strictly chronological train/validation/test splits. Every published figure/model must preserve four assets (`.png` at 300 DPI Dark Cyber, `.rds` native R object, `.parquet`/`.csv` aggregated plot data, and `.html` interactive widget where applicable) and log results into `experiments/registry.json`.
- **Consequences:** Full auditability, restyle-without-requery capability, and zero silent regressions in reported findings.

## ADR-004: Empirical Multi-Year Regressed Ballpark Factors & Handedness Asymmetry Decomposition
- **Status:** Accepted (2026-11-20)
- **Context:** Single-season home-vs-road scoring and home run ratios suffer from severe sample noise (~81 home games per season) and schedule imbalance. Furthermore, symmetric park factors mask critical handedness biases caused by asymmetric outfield dimensions (e.g. Yankee Stadium short right porch vs. Oracle Park deep right-center triples alley).
- **Decision:** Derive 3-year rolling weighted (3/2/1) empirical park factors from `v_retrosheet_games` and `v_retrosheet_plays` (`BAT_EVENT_FL = 'T'`, 16.2M+ PAs across 2000-2025) with Empirical Bayes pseudo-count smoothing and event-specific shrinkage denominators ($M = 40$ games for runs, $M = 1500$ PAs for HR, $M = 800$ PAs for LHB/RHB HR splits, $M = 2000$ PAs for SO, BB, and BABIP). Enrich with exact physical geometry, elevation, and roof type from `park_dimensions.parquet`.
- **Consequences:** Provides stable, non-noisy environmental priors (`pf_runs`, `pf_hr`, `pf_hr_rhb`, `pf_hr_lhb`, `pf_so`, `pf_bb`, `pf_babip`) across 720 park-seasons (2002-2025) stored as Gold ADR-001 ZSTD Parquet (`data/processed/ballpark_factors_2002_2025.parquet`) for Level 3 team run creation/prevention and Level 4 Monte Carlo simulation.

## ADR-005: Full-Spectrum True-Talent WAR Decomposition & Residual Sensor Ridge Blending
- **Status:** Accepted (2026-11-20)
- **Context:** True-talent player projections require combining long-term historical aging and stabilization baselines (Tango Marcel + Carleton reliability M) with high-frequency modern physical tracking sensors (Hawk-Eye mlbr Stuff+, Decomposed Pitching+, and Batter Process Engine). Blending sensors of radically different sample lengths directly in a single regression causes L2 over-shrinkage, while standard WAR accounting can inadvertently double-count positional adjustments if FanGraphs `Defense` is combined naively with positional runs.
- **Decision:** Employ a 2-stage orthogonal architecture: Stage 1 establishes multi-year Marcel rates and zero-sum midpoint Delta-Method aging curves; Stage 2 applies a compact zero-mean Residual Ridge learning orthogonal adjustments from modern physics sensors. In WAR accounting, isolate pure fielding runs `b.Fielding AS fld_runs` so that $\text{proj\_def\_runs} = \text{proj\_fld\_runs} + \text{proj\_pos\_runs}$ and $\text{proj\_war} = (\text{proj\_wraa} + \text{proj\_bsr\_runs} + \text{proj\_fld\_runs} + \text{proj\_pos\_runs} + \text{proj\_repl\_runs}) / 9.77$ strictly adheres to FanGraphs WAR without double-counting.
- **Consequences:** Out-of-sample weighted RMSE significantly outperforms Marcel and naive persistences on both pitchers ($p = 1.000$) and batters ($p = 0.983$), while producing calibrated exposure-dependent 80% uncertainty bands and mathematically coherent True-Talent WAR.

## ADR-006: Complete 5-Paradigm Projection Gamut (PECOTA k-NN, ZiPS Archetype Aging, Meta-Ensemble) & Two-Stage `--smoke` -> `--full` Protocol
- **Status:** Accepted (2026-11-21)
- **Context:** While Statcast physical tracking (`EXP-004`) dominates next-season point-estimate RMSE, complete baseball forecasting also requires non-parametric empirical uncertainty fans (`p10–p90`), attrition/survival probabilities, interpretable historical player comps, and multi-year 5-season career trajectories. In addition, rapid iteration on 70k–14.6M-row scripts benefits from a fast smoke-test mode prior to full-lake materialization.
- **Decision:** Standardize a two-stage CLI contract (`--smoke` for `< 25s` schema/assertion verification, `--full` for 100% full-population Gold Parquet materialization) and implement vectorized BLAS PECOTA k-NN similarity matching (`1960–2025` era-neutralized z-scores, strict `comp_season <= T - 2` anti-leakage guard), ZiPS `8/5/4/3` archetype-specific midpoint Delta-Method aging with 5-year horizons (`2026–2030`), and a chronological M5 convex meta-ensemble.
- **Alternatives Considered:** External QP packages (`quadprog`) or finite-difference `BFGS` (not chosen: `BFGS` hit `maxit=100` on flat collinear wOBA MSE surfaces, whereas exact active-set KKT enumeration over all 15 faces of the 4-simplex guarantees $10^{-16}$ global optimality in `< 0.5 ms` with zero external dependencies; revisit only if stacking $m > 10$ models). Matching PECOTA on unregressed single-season deltas (not chosen: double-regresses stars by ~30 pts wOBA; replaced by symmetric 4-year `8/5/4/3` candidate baselines).
- **Consequences:** Delivers all five canonical sabermetric projection paradigms in one unified Gold tier while proving empirically that Statcast physics captures 100% of point-estimate weight and PECOTA/ZiPS provide orthogonal distributional and multi-year career intelligence.

## ADR-007: Level 3 Non-Linear BaseRuns, Dynamic Pythagenpat & Two-Layer Schedule Monte Carlo
- **Status:** Accepted (2026-11-21)
- **Context:** Aggregating player projections into team win totals requires accounting for non-linear run creation (baserunners × advancement), era-specific run environments, ballpark asymmetry, and both game-level binomial variance and pre-season true-talent projection uncertainty.
- **Decision:** Compute David Smyth BaseRuns directly from Retrosheet atomic play events (`2002–2025`), apply Smyth/Patriot dynamic Pythagenpat (`gamma = ((RS+RA)/G)^0.287`), bridge Level 2 `M5` Consensus player projections + `EXP-006` Ballpark Factors into 2026 park-adjusted team runs, and simulate 10,000 full 2,430-game schedules with pre-season logit talent perturbation (`sigma = 0.14`) and neutral HFA (`0.535`).
- **Alternatives Considered:** Fixed Pythagorean exponent (`gamma = 1.83`, not chosen because it misprices extreme high/low run environments) or binomial-only schedule simulation without talent perturbation (not chosen because it understates pre-season win-total credible intervals by ~40%; revisit once Level 4 PA-level simulator is wired).
- **Consequences:** Proves BaseRuns Pythagenpat strictly outperforms actual win% and actual-runs Pythagorean in next-season forecasting (`0.06515` vs `0.07082` RMSE) while generating calibrated 2026 MLB playoff probabilities summing exactly to 6 division titles and 12 playoff berths.

## ADR-008: Level 4 Exact 24 Base-Out Markov Half-Inning Convolution & Zero-Leakage Win Expectancy
- **Status:** Accepted (2026-11-21)
- **Context:** Simulating 4,859 historical MLB games via naive play-by-play Monte Carlo (10,000 paths/game = 48.6M games) is slow and introduces Monte Carlo sampling variance into Brier/Log-Loss backtests.
- **Decision:** Extract exact empirical 24 base-out transition tensors strictly from pre-test `2015–2023` Retrosheet PAs (`1.57M` plays), propagate exact half-inning run distributions analytically across starter TTO 1/2/3 innings, bullpen innings, and extra-inning ghost-runner (`bases = 2`) states, and convolve 9 innings via exact discrete convolution parallelized across 8 cores (`53.5s` for all `4,859` games).
- **Alternatives Considered:** Pure stochastic Monte Carlo game paths (not chosen for pre-game backtest pricing due to $O(1/\sqrt{N})$ sampling noise and 20× slower runtime; reserved for interactive single-game trajectory visualization).
- **Consequences:** Delivers deterministic, zero-variance Moneyline, Run-Line (`-1.5`), and Over/Under Total pricing across all `4,859` regular-season `2024–2025` games (`Brier = 0.24451`, `Cal Slope = 0.949`) plus a 5,372-state empirical Win Expectancy matrix ready for Level 5 market valuation (`EXP-010`).

## ADR-009: Level 5 Chronological Fair-Value Blending, Fractional Kelly Risk Caps & Prediction Market Overround Auditing
- **Status:** Accepted (2026-11-21)
- **Context:** Translating Level 4 pre-game probabilities (`M3_Starter_Team_Log5`, `M4_PA_Markov_Simulator`) and Level 3 season standings (`team_standings_projections_2026.parquet`) into capital allocation exposes portfolios to estimation error, correlated same-day MLB slates, and severe early-season prediction-market overround (`+91.7%` raw sum in archived Polymarket 2027 WS contracts).
- **Decision:** Fit the convex Level 4 fair-value blend weight strictly chronologically (`2024` regular season Log-Loss minimization $\rightarrow$ frozen `w_M3 = 0.453, w_M4 = 0.547` on locked `2025` OOS), size simultaneous-day MLB slates off start-of-day bankroll $W_t$ with zero intraday look-ahead, enforce single-game (`5%`) and daily slate (`35%`) exposure caps, recommend Eighth-Kelly (`c = 0.125`) or Quarter-Kelly (`c = 0.25`) over Full Kelly, and explicitly audit multi-outcome overround ($\nu = \sum q_i^{\text{mid}} - 1$) and bid-ask spreads on archived Polymarket/Kalshi orderbooks.
- **Alternatives Considered:** Full Kelly (`c = 1.0`, rejected: produced `78.4%` max drawdown on locked `2025` OOS vs. `29.5%` for Eighth-Kelly under exact `-105/-105` vig) and unadjusted mid-price comparisons on raw futures books (rejected: ignores `+91.7%` overround and `7–8¢` median bid-ask spread drag).
- **Consequences:** Completes the 5-tier hierarchical `mlbr` platform (`EXP-001` through `EXP-010`) with reproducible Gold valuation tables (`market_valuation_backtest_2024_2025.parquet`, `market_staking_summary_2024_2025.parquet`, `market_2026_futures_valuation.parquet`), transparent disclosure of synthetic vs. live archived market benchmarks, and zero-leakage portfolio risk controls.

## ADR-010: Pro-Grade Signal Expansion (Hawk-Eye Bat-Tracking, Arm-Slot Ride, Weather/Umpire/CSAA, Bullpen Fatigue) & Exact 12-Team MLB Playoff Bracket
- **Status:** Accepted (2026-11-21)
- **Context:** While `EXP-001` through `EXP-010` completed the 5-tier hierarchy, modern MLB front offices and sharp syndicates extract substantial additional signal from Hawk-Eye bat-tracking (`1.04M` competitive swings), pitcher release `arm_angle`, game-time temperature/wind carry, home-plate umpire strike zones, catcher framing (`CSAA`), rolling 3-day bullpen exhaustion, First-5-Innings (F5) markets, and MLB's asymmetric 12-team playoff bracket (Top-2 First-Round Byes).
- **Decision:** Standardize four strictly chronological research engines (`EXP-011`..`EXP-014`): (1) competitive bat-tracking (`>= 60 mph`) & pre-test quadratic `arm_angle` slot-ride (`ivb_above_slot`), (2) zero-sum season-centered 2D strike-zone Catcher Framing (`CSAA`) removing secular 2021–2025 umpire zone-tightening drift + weather/umpire carry, (3) zero-leakage (`g2.game_date < g1.game_date`) rolling 3-day bullpen workload fatigue, and (4) unified multi-market (ML/F5/Totals) pricing paired with an exact 50,000-season 12-team MLB playoff bracket simulator guaranteeing exact AL/NL pennant (`1.000`), bye (`4.00`), and WS (`1.000`) probability sums.
- **Consequences:** Delivers `+0.0302` OOS 4-seam Whiff AUC (`EXP-011`), `-3.66%` OOS ISO RMSE (`EXP-011`), `+23.8` Framing Runs for Patrick Bailey (`EXP-012`), `-0.0118 R/G` locked-2025 OOS Totals RMSE (`EXP-014`), `0.5846` F5 OOS AUC (`EXP-014`), and exact bye-adjusted 2026 World Series probabilities (`NYY 12.91%`, `LAD 10.62%`).

## ADR-011: Exact Daily 9-Man Starting Lineup Extraction & Multi-Factor Poisson Pitcher Strikeout (`SO`) Prop Pricing
- **Status:** Accepted (2026-11-21)
- **Context:** Team-level offensive ratings obscure daily 9-man lineup strikeout propensity, handedness platoon stacking, and venue-specific HR asymmetry (`pf_hr_lhb` vs `pf_hr_rhb`), which are primary drivers of sharp MLB player prop markets.
- **Decision:** Extract exact 1-through-9 starting batting orders directly from `v_retrosheet_plays` (`89,118` lineup slots across `2024–2025`), apply strictly prior-season (`season - 1`) Empirical Bayes batter/pitcher priors ($M = 150$ PA/BF), and price starting pitcher strikeouts via a strictly chronological Poisson GLM (`2024` train $\rightarrow$ locked `2025` OOS `n = 4,859` starts) incorporating opposing 9-man lineup K%, arm-slot ride (`EXP-011`), park `pf_so` (`EXP-006`), pre-test umpire K-factors (`2015–2023`), and prior-season catcher framing (`EXP-012`).
- **Consequences:** Delivers `Over 5.5 K` locked-2025 OOS ROC AUC `0.6638` (`+0.0228` over starter-prior-only `0.6409`) and SO RMSE `2.3285` (`-0.0257` vs starter-only), while demonstrating honestly that daily lineup composition concentrates its strongest incremental alpha in player props rather than raw full-game moneylines.

## ADR-012: Pitch-Level Silver Biomechanics Materialization & Negative Binomial Dynamic State-Space K-Prop Pricing
- **Status:** Accepted (2026-11-21)
- **Context:** Starting pitcher strikeout counts exhibit `28%` extra-Poisson overdispersion (`Var/Mean = 1.28`), while static `season - 1` priors miss in-season pitcher breakouts and velocity/command slumps. Simultaneously, pitch-level `ivb_above_slot`, Alan Nathan `MaxEV`/`is_blast`, and zero-sum `csaa_pitch` needed permanent Silver materialization per ADR-002.
- **Decision:** Materialize `data/features/statcast_biomechanics/` (`4.55M` pitches `2020–2026`, Hive-partitioned ZSTD Parquet) via `R/materialize_biomechanics_framing.R`, and upgrade Strikeout Props to a `MASS::glm.nb` Negative Binomial model incorporating strictly pre-game (`date < t`) trailing 30-day starter `CSW%` ($M = 150$) and `K%` ($M = 60$).
- **Consequences:** Improves locked-2025 OOS (`n = 4,859` starts) SO RMSE `2.3285 -> 2.3068`, exact Count NLL `2.2457 -> 2.2327`, `Over 5.5 K` Brier `0.21295 -> 0.20948` / AUC `0.6638 -> 0.6779`, and `Over 7.5 K` tail Brier `0.11499 -> 0.11333`, while cleanly documenting that 30-day club offensive streaks (`xwOBA` + `bat_speed`) add variance rather than signal to Full-Game ML.

## ADR-013: Native Silver View `v_statcast_biomechanics` (17th Lake View) & Batter HR / Total Bases Prop Pricing
- **Status:** Accepted (2026-11-21)
- **Context:** Promoting `data/features/statcast_biomechanics/` (`4.55M` pitches) to a first-class zero-copy DuckDB view eliminates repeated `read_parquet()` path boilerplate across studies and unlocks batter-level power prop pricing (`HR >= 1` and `TB >= 2`).
- **Decision:** Export `mlbr::lake_register_biomechanics()` and auto-mount `v_statcast_biomechanics` inside `mlbr::lake_duckdb()` (17th view), and price batter `HR >= 1` and `TB >= 2` props via strictly chronological logistic models (`2024` train `n = 43,722` $\rightarrow$ locked `2025` OOS `n = 43,740`) combining `season - 1` Silver `bat_speed`/Blast Rate, batting-order slot, platoon, handedness `pf_hr_hand`, weather/wind carry, and opposing SP `HR%`.
- **Consequences:** Lifts locked-2025 OOS `HR >= 1` ROC AUC `0.5960 -> 0.6155` (`-0.00311` Log-Loss) and `TB >= 2` ROC AUC `0.5418 -> 0.5695` (`-0.00422` Log-Loss), expanding `mlbr` to six validated out-of-sample MLB markets across 17 studies and 17 companion labs.

## ADR-014: Same-Game Parlay (SGP) Within-Game Correlation Matrix & Gaussian/Clayton Copula Pricing
- **Status:** Accepted (2026-11-22)
- **Context:** Pricing multi-leg MLB Same-Game Parlays (SGPs) via naive independence ($\prod p_j$) introduces severe mispricing (`-18.0 pp` on `Home ML + F5 Home`, `-5.04 pp` on `Batter TB 2+ + Game Over 8.5`, `-3.81 pp` on 3-leg `Home ML + Home TB 2+ + Over 8.5`) because all legs share a single realization of game physics and scoring.
- **Decision:** Implement pure-R vectorized 2D/3D Gaussian Copulas (exact Plackett 1954 16-point Gauss-Legendre quadrature, verified `< 1e-6` vs `mvtnorm::pmvnorm`) alongside Clayton & 90°-Rotated Clayton Copulas in `models/18_sgp_correlation_copula_pricing.R`, fit strictly via `2024` 4-cell bivariate Bernoulli MLE and evaluated OOS on locked `2025` across 8 canonical SGP scripts uniting all 6 validated `mlbr` markets (`EXP-014`, `EXP-016`, `EXP-017`).
- **Consequences:** Cuts locked-2025 OOS Log-Loss on `Home ML + F5 Home` (`0.756 -> 0.680`, `1.56x` mult), `Batter HR + Team ML` (`0.268 -> 0.265`, `1.29x`), `Batter TB 2+ + Over 8.5` (`0.521 -> 0.512`, `1.23x`), and 3-leg `Home ML + Home TB 2+ + Over 8.5` (`0.378 -> 0.369`, `-80.2%` pricing bias), while proving that Gaussian and Clayton deliver near-identical 2-leg accuracy and Gaussian generalizes cleanly to $d \ge 3$ legs.

## ADR-015: Joint Multinomial Softmax Total Bases Ladder (`0–4+ TB`) & Continuous Exponential Half-Life Decay (`H* = 30d`)
- **Status:** Accepted (2026-11-22)
- **Context:** Separate binary logits for retail Total Bases ladders (`TB >= 1, 2, 3, 4`) risk probability crossings, while proportional odds (`MASS::polr`) constrains power covariates (`bat_speed`, `blast_rate`, `pf_hr_hand`) to act identically on singles (`TB = 1`) and home runs (`TB >= 4`). Meanwhile, `EXP-016` used a discontinuous flat 30-day boxcar window for in-season pitcher `CSW%` and `K%`.
- **Decision:** Adopt a joint 5-class Multinomial Softmax model (`nnet::multinom`) over `{0, 1, 2, 3, 4+ TB}` guaranteeing zero monotonicity violations across all 4 ladder rungs, and upgrade pitcher K-Prop state-space features to a strictly causal (`d < t`, 90-day lookback) exponential decay kernel with `2024`-selected half-life `H* = 30d` (`w = 2^(-dt/30)`).
- **Consequences:** Improves locked-2025 OOS (`n = 43,740`) 5-class TB Log-Loss `1.4518 -> 1.4429 (POLR) -> 1.4388 (Multinomial)`, RPS `0.1891 -> 0.1865`, and `TB >= 4` AUC `0.5884 -> 0.6003` with `0` monotonicity violations; simultaneously lifts locked-2025 OOS (`n = 4,859`) K-Prop Count NLL `2.2327 -> 2.2303`, RMSE `2.3068 -> 2.3002`, and `Over 5.5 K` AUC `0.6779 -> 0.6827` (`theta: 46.89 -> 51.52`; `H* = 30d` sits on the upper boundary of the `{7, 14, 21, 30}` grid, so testing `H = 45–60d` is logged as a follow-up).

## ADR-016: Causal In-Season Starter Workload (`BF/GS`) State-Space & Multivariate Copula-Kelly Portfolio Sizing
- **Status:** Accepted (2026-11-22)
- **Context:** `EXP-019` updated in-season pitcher `CSW%`/`K%` dynamically (`H* = 30d` on `{7..30}` boundary) while holding starter workload (`eb_bf_gs`) frozen at `season - 1`, leaving substantial pitch-count/IL-ramp variance unexplained. Simultaneously, multi-market same-game portfolios (`ML + K-Props + Totals`) sized independently ignore within-game covariance quantified in `EXP-018`.
- **Decision:** Expand the strictly causal (`d < t`, same-season) exponential half-life sweep to `{14..180d}`, add causal exponentially-decayed prior-start workload `bf_gs_h60` (`M_GS = 4.0` starts shrunk toward `eb_bf_gs`, zero reliever contamination) to `MASS::glm.nb`, and solve exact box-constrained Multivariate Copula-Kelly QPs (`max f'mu - (1/(2c)) f'Sigma f`, `f in [0, 0.05]^m`, `35%` daily slate cap) using `EXP-018`'s `2024` Gaussian Copula covariance matrix.
- **Consequences:** Lifts NegBin dispersion `theta` from `51.78 -> 84.32` (cutting unexplained strikeout overdispersion by ~40%), lowers locked-2025 OOS (`n = 4,859`) Count NLL `2.2301 -> 2.2260`, SO RMSE `2.2999 -> 2.2899`, and `Over 5.5 K` AUC `0.6827 -> 0.6849`; Multivariate Copula-Kelly haircuts positively correlated same-game tickets by `-7.98%`, boosts negatively correlated hedges by `+11.64%`, and lowers daily portfolio volatility (`7.48% -> 7.41%`, with single-path Max DD `32.61% -> 33.95%` from hedge boosting).
- **Correction (2026-11-27):** The figures above and the name `bf_gs_h60` do not match the saved results. The script selects on `2024` training NLL: `H* = 180d` (upper edge of the grid) and the undecayed workload `bf_gs_inf` (`M6_DynWorkload_H180_BFInf`), which the registry metrics describe. Saved values: against `M5_ExpDecay_H30d`, `theta 51.78 -> 89.25`, Count NLL `2.23014 -> 2.22522`, SO RMSE `2.2999 -> 2.2879`, `Over 5.5 K` AUC `0.6827 -> 0.6854`; Copula-Kelly stake change `-8.01%` (`803` games) and `+11.68%` (`654` games), daily volatility `7.55% -> 7.50%`, Max DD `32.08% -> 33.24%`, Sharpe `8.01 -> 7.94`. Sizing lowered volatility only slightly and was worse on drawdown, Sharpe and final bankroll, so spec 20's second acceptance criterion is at best partly met; the experiment status is left for the owner to decide.

## ADR-017: Multi-Pitch Sequencing, Count-Conditioned Shannon Entropy & Orthogonal `Seq+` (Level 1C)
- **Status:** Accepted (2026-11-23)
- **Context:** Raw pitch-group Markov transition rates confound sequencing with count selection and single-pitch stuff (`Breaking -> Breaking` hits `35.2%` raw whiff% mainly in two-strike counts). Isolating true multi-pitch deception requires residualizing against full single-pitch aerodynamics, location, and count.
- **Decision:** Compute full-population (`5.47M` pairs, `2015–2025`) Markov transitions, 2D eye-level shifts (`delta_plate_z × delta_velo_mph`), and count-conditioned pitch-mix Shannon Entropy $H_{\text{count}}(p, s)$, and train strictly chronological `xgboost hist` whiff models (`2020–2023` train $\to$ `2024` val $\to$ locked `2025` OOS `n = 279,640` paired swings) to define orthogonal pitcher `Seq+ = 100 + 10 * z(mean(p_M2 - p_M1))` locked to `2024` scale.
- **Consequences:** Proves multi-pitch sequencing strictly beats full single-pitch physics+location+count on locked `2025` OOS Whiff Log-Loss (`0.46171 -> 0.46091`), Brier (`0.14813 -> 0.14782`), and ROC AUC (`0.76945 -> 0.77087`), while establishing Count Entropy (`YoY r = 0.8428`) and `Seq+` (`YoY r = 0.5936`) as repeatable Level 1C pitcher traits (`Tarik Skubal #1 SP at 130.5 Seq+`).

## ADR-018: Uncensored Post-IL Return Leash Modeling (`-8.75` Pitches) & Rejection of Uncontrolled Circadian Jet-Lag Narratives
- **Status:** Accepted (2026-11-23)
- **Context:** Pitch-count filters (`>= 50` pitches) censor short rehab returns, while popular handicapping folklore attributes road scoring deficits to cross-country circadian jet-lag without controlling for home-field advantage.
- **Decision:** Identify all starting pitchers strictly from Inning 1 (`FIRST_VALUE(pitcher)`) across `35,812` regular-season starts (`2018–2025`), adopt explicit multi-start Post-IL Return flags (`is_il_1`, `is_il_2`, `is_il_3`) for downstream workload/K-Prop pricing, and explicitly reject adding circadian travel/night-to-day flags to Full-Game ML/Totals models after confirming controlled effects are indistinguishable from zero across `50,934` team-games (`2015–2025`, Eastward `2h+` No-Rest `-0.084 R/G`, `p = 0.7444`; Night-to-Day `+0.009 R/G`, `p = 0.8649`).
- **Consequences:** Cuts locked `2024–2025` OOS (`n = 414` IL Return #1 starts) Batters-Faced RMSE by `-14.8%` (`5.6950 -> 4.8529`) and Strikeout RMSE by `-7.3%` (`2.2162 -> 2.0543`), while protecting game-level models from overfitting schedule noise.

---

## Template for New ADRs
```markdown
## ADR-NNN: <Short Title>
- **Status:** Proposed | Accepted | Superseded by ADR-XXX
- **Context:** <Problem and constraints>
- **Decision:** <What we chose>
- **Consequences:** <Trade-offs, invariants, and follow-up work>
```

### ADR-019: Live In-Game Bayesian Win Probability via Zero-Intercept Offset Prior Decay (`EXP-023`)
- **Date:** 2026-11-23
- **Status:** Accepted (`EXP-023`)
- **Context:** Static textbook RE24 Win Expectancy (`EXP-009`) ignores pre-game team strength (`EXP-014` `p_m6_ml`), while naive flat-prior updates distort late innings and unregularized play-level context terms (`M3`) can overfit when ~78 plays share one game outcome.
- **Decision:** Promote **`M2_Bayesian_Decayed_Prior`** — a strictly leak-free `2015–2023` empirical RE24 base WE matrix (`1,615,077` plays, `10,080` states, Empirical Bayes $k=30$) paired with a zero-intercept Bayesian log-odds offset update `logit(WE_static) + beta_1 * f_rem^gamma* * (logit(p_m6_ml) - mu_2024)` ($\gamma^* = 0.15$ via `2024` profile MLE) and empirical `Tango LI` (`mean |Delta WE| = 0.0354`) — as the canonical `mlbr` live Win Probability engine.
- **Evidence (Locked `2025` OOS, `189,311` plays across `2,430` games):** `M2` strictly beats `M0_Static_RE24_WE` (Brier `0.15592 -> 0.15503`, `-0.00089`; Log-Loss `0.46438 -> 0.46283`, `-0.00155`; AUC `0.85109 -> 0.85351`), `M1_Static_Plus_Flat_Prior` (`0.15506`, `0.46295`), and `M3_Full_Context_Live_WE` (`0.15530`, `0.46360`), with peak gains in Innings `1–3` (`-0.00348` to `-0.00191` Brier).

### ADR-020: Directional Park-Wall Geometry & Humidor-Recalibrated xHR Physics (`EXP-024`)
- **Date:** 2026-11-23
- **Status:** Accepted (`EXP-024`)
- **Context:** Standard Statcast EV+LA `xHR` models ignore horizontal spray direction and exact ballpark fence distances/altitude, while pre-humidor (`2018–2021`) training data over-predicts post-2022 universal humidor HR rates.
- **Decision:** Promote **`M3_Full_Wall_Geometry_Elevation`** — XGBoost (`2018–2023` Train, `2024` Val + strictly causal `2024` Platt intercept recalibration) with continuous piecewise-linear fence distance `wall_dist_ft(theta)` across `LF/LCF/CF/RCF/RF`, `elevation_ft`, and `is_dome` (`100.0%` matched across `900,589` BIP) — as the canonical `mlbr` Level 2 `xHR` physics engine.
- **Evidence (Locked `2025` OOS, `124,395` BIP, `5,616` HRs):** Strict monotonic improvement `M3 < M2 < M1 < M0` — `M3` achieves Log-Loss `0.03891` (`-36.6%` vs `M0` `0.06129`), Brier `0.01199` (`-37.4%` vs `0.01917`), and ROC AUC `0.99452` (`+0.00921`), strictly beating scalar park-factor `M2` (`0.03930` LL, `0.01209` Brier, `0.99438` AUC). Batter `Pull-Air%` YoY stability is `r = 0.7340` (`n = 196`), and `2024` `M3` `xHR/BIP` predicts `2025` actual `HR/BIP` at `r = 0.7373` (vs `0.7152` raw).

### ADR-021: Kalshi & Polymarket History Copied from the `mlb` Postgres into Bronze Parquet
- **Date:** 2026-11-27
- **Status:** Accepted
- **Context:** Level 5 needs real market prices; `EXP-010` and `EXP-020` benchmark against model-derived stand-ins. The separate `mlb-baseball` project (Postgres database `mlb`) already backfills Kalshi 1-minute candles and Polymarket price history and captures open markets every 15 minutes, so calling the venues again from `mlbr` would duplicate collection and rate-limit load.
- **Decision:** `mlb` Postgres stays the system of record. `R/ingest/export_market_history.py` attaches it read-only and copies the twelve Kalshi/Polymarket raw tables (ten, plus `kalshi_trade` and `polymarket_trade` once the collector's trade backfill has created them) to `data/raw/markets_history/<venue>/<table>/` as ADR-001 ZSTD Parquet: every column kept as the source typed it, partitioned by series (Kalshi) or UTC month (Polymarket prices and trades, snapshots), sorted inside each partition, with a `_manifest.json` per table. The server-side count and the scan run in one Postgres snapshot, and a table is published only if the written rows equal that count and are not zero. Existing table directories are never overwritten; a skipped table is checked against its manifest. One lock allows a single export at a time.
- **Alternatives Considered:** Re-downloading from the venue APIs (duplicate of data already held); querying Postgres live from DuckDB (large text tables, and studies would change as collectors write).
- **Consequences:** Studies read a stable local snapshot that goes stale until refreshed (delete a table directory and re-run). Market prices are `local_research` only per the `mlb` project's `docs/SOURCE_RIGHTS.md`: never commit, publish or redistribute them. A pre-game price must come from a candle or snapshot timestamped before first pitch; settled or latest prices are not pre-game probabilities. The twice-daily `archive_market_snapshots.py` timer overlaps the 15-minute capture and is a candidate for retirement.

## ADR-022: Retrosheet Lineups Were Ordered as Text (In-Game Substitutes Leaked Into Pre-Game Inputs)
- **Status:** Code fix accepted; re-publication of results **proposed** (2026-11-27)
- **Context:** `EVENT_ID` is text. `models/15` and `models/17` took the first event per lineup slot with `ORDER BY p.EVENT_ID`, where `"100"` sorts before `"11"`. Wrong batter in `107` of `44,514` slots (2024) and `72` of `44,604` (2025).
- **Decision:** Order by `CAST(p.EVENT_ID AS INTEGER)`; `tests/test_retrosheet_event_ordering.py` guards it.
- **Consequences:** A full rerun of `models/15`-`20` in a separate copy changed benchmark metrics very little (selected strikeout model unchanged; `Over 5.5 K` AUC `0.68545 -> 0.68543`, Count NLL `2.22523 -> 2.22546`; copula sizing figures moved by up to about 6% in calibration bias and 2% in one final bankroll). Opposing-lineup K% changed by 0.001+ in `74` (2024) and `52` (2025) starts. Saved Gold tables, registry entries and studies for EXP-015 to EXP-020 still reflect the old code until the owner approves re-publishing.

## ADR-023: Real-Price 2026 Kalshi Benchmark Rejects Frozen v1 Models for Live Paper Trading (`EXP-025`)
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-025` logged as `REJECTED`)
- **Context:** `EXP-010` and `EXP-020` evaluated Kelly staking against model-derived synthetic odds. Spec 25 (`EXP-025`) tested the frozen `2024`-fit models (`models/14` `p_m6_ml` on `KXMLBGAME` and `models/20` `M6_DynWorkload_H180_BFInf` on `KXMLBKS`) against real 2026 Kalshi 1-minute pre-game quotes (`cutoff = min(first_pitch, ticker_start) - 30 min`, `>12h` postponements excluded, exact quadratic taker fee `M * 0.07 * P * (1 - P)` with `M = 0.5`).
- **Decision:** Reject both frozen v1 models for paper trading on Kalshi after neither passed Spec 25 §7 on the one-shot locked Final Test Window (`Jul 1 – postseason`, `n = 2,342` `KXMLBGAME` and `n = 15,326` `KXMLBKS` `yes/no` contracts + `56` scalars):
  - `KXMLBGAME`: Model `(B)` `[q + p_m6_ml]` did not beat recalibrated market `(A)` (`dLL = +0.00058`, `95% date-boot CI [-0.00081, +0.00189]`); flat-stake ROI at dev-locked `edge > 4c` was `-3.63%` (`[-14.29%, +7.87%]`).
  - `KXMLBKS`: Model `(B)` did not beat `(A)` (`dLL = +0.00034`, `[-0.00011, +0.00075]`; `no_ump`: `+0.00047`); flat-stake ROI at dev-locked `edge > 6c` was `-0.95%` (`[-6.67%, +4.51%]`).
- **Consequences:** Prohibits deploying frozen `EXP-014`/`EXP-020` probabilities directly against live Kalshi taker quotes. Identifies two concrete engineering requirements for any v2 challenger (`EXP-026`): (1) dynamic in-season team-strength & roster updates to eliminate second-half drift on `KXMLBGAME`, and (2) starter-selection intercept calibration plus `EXP-022` post-IL pitch-count leashes and opener flags on `KXMLBKS`.

## ADR-024: Dynamic In-Season Team Strength (ML v2) & Leash-Aware Starter Strikeout Engine v2 (`EXP-026`)
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-026` `VALIDATED` on locked `2025` OOS)
- **Context:** `EXP-025` (`ADR-023`) exposed two structural error modes in `mlbr` v1: second-half drift of static pre-season team ratings on Full-Game ML, and omitted Post-IL return leashes (`EXP-022`) + opener/reliever-start flags on Starter Strikeout Props (`EXP-020`).
- **Decision:** Promote two strictly causal (`2024` train $\to$ locked `2025` OOS) v2 engines:
  1. **`M7b_DynRD_Plus_Lineup` (Full-Game ML v2):** Augments `EXP-014` with `2024`-selected cumulative in-season team run-differential (`rd_diff_inf`, $M_G = 20$ games shrinkage) and daily 9-man lineup `wOBA` differential (`EXP-015`). Cuts locked `2025` OOS Full-Season Log-Loss `0.68169 -> 0.68112` (Brier `0.24435 -> 0.24411`) and **2nd-Half (`Jul 1+`, `n = 1,164`) Log-Loss `0.68826 -> 0.68648` (`-0.00178`) / AUC `0.5531 -> 0.5601` (`+0.0070`)**.
  2. **`M7_LeashAware_KProp_v2` (Starter K-Prop v2):** Wires causal `EXP-022` Post-IL return flags (`is_il_1` $\beta = -0.202, z = -5.21$; `is_il_2`, `is_il_3`), reliever-opener indicator (`is_opener_prior` $\beta = -0.233, z = -6.46$), and rest-day flags (`is_short_rest`, `is_long_rest`) into `M6_DynWorkload_H180_BFInf`. Lifts NegBin `theta` `89.25 -> 136.67` (`-35%` remaining overdispersion) and improves locked `2025` OOS (`n = 4,859`) Count NLL `2.22522 -> 2.21585`, SO RMSE `2.2879 -> 2.2690`, and `Over 5.5 K` ROC AUC `0.68545 -> 0.69201` (`+0.00656`), cutting Post-IL #1 RMSE `-8.2%` (`2.0367 -> 1.8707`) and Opener RMSE `-7.1%` (`2.4705 -> 2.2956`).
- **Consequences:** Establishes new canonical Level 4/5 v2 baselines for future out-of-sample 2027 live market testing.

## ADR-025: Kalshi Maker vs. Taker Execution Surface, Unified Daily Slate v2 & 2027 Paper-Trading Ledger (`EXP-027`)
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-027` `VALIDATED`)
- **Context:** `EXP-025` (`ADR-023`) evaluated crossing the spread as a taker (`+2.88c` hurdle above mid at a `50c` contract with `4c` spread). `EXP-026` (`ADR-024`) validated `M7b_DynRD_Plus_Lineup` and `M7_LeashAware_KProp_v2` on locked `2025` OOS, but `R/price_daily_slate.R` still ran v1 models without Kalshi execution quotes or an immutable pre-first-pitch paper-trading ledger.
- **Decision:**
  1. **Package Execution Primitives:** Export `mlbr::kalshi_maker_fee()` (`r = 0.25` for `KXMLBGAME`, `r = 0.00` for `KXMLBKS`) and `mlbr::kalshi_breakeven_prob()` alongside `kalshi_taker_fee()` in `pkg/mlbr/R/market_benchmark.R`.
  2. **Maker-First Execution Economics:** At a `50c` mid-price (`4c` spread, 100 contracts), `Maker @ Mid` lowers the breakeven hurdle from `+2.88c` (`Taker @ Ask`) to `+0.22c` on `KXMLBGAME` and `0.00c` on `KXMLBKS` (`-2.66c` to `-2.88c` friction savings). On locked `2025` OOS v2-vs-v1 information-edge simulation (`2c` spread, `0.5c` adverse-selection haircut), `Maker @ Mid` lifted `K-Prop O5.5` trade volume `2.74x` (`578 -> 1,586` starts) at `+12.29%` ROI (`+15.36%` on Post-IL #1, `+8.84%` on Openers).
  3. **Production Slate v2 & Paper Ledger:** Upgrade `R/price_daily_slate.R` to use `M7b_DynRD_Plus_Lineup` and `M7_LeashAware_KProp_v2` (`theta = 136.67`), emit exact Kalshi Taker/Maker max-pay quotes, and support `--log-paper-ledger` writing append-only UTC-timestamped pre-game rows to `data/processed/paper_ledger/paper_ledger_YYYY.parquet` for zero-lookahead 2027 prospective evaluation.
- **Consequences:** All 2027 prospective paper-trading evaluations will be logged prior to first pitch with exact maker/taker breakeven hurdles and full `ADR-021` privacy compliance (zero raw market prices published).

## ADR-026: Paper-Trading Settlement Engine, Markout Audit & Bankroll Drawdown Guardrails (`EXP-028`)
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-028` `VALIDATED`)
- **Context:** `EXP-027` (`ADR-025`) added append-only pre-game paper-ledger logging (`R/price_daily_slate.R --log-paper-ledger`), but lacked a deterministic post-game settlement CLI, bankroll drawdown audit, and adverse-selection markout break-even characterization.
- **Decision:**
  1. **Settlement Engine:** Export `mlbr::score_paper_ledger()` in `pkg/mlbr/R/market_benchmark.R` (with strict binary-outcome and probability-bounds assertions) and pair it with standalone CLI `R/settle_paper_ledger.R`.
  2. **2025 Full-Season Replay Findings:** Across `4,859` K-Prop starts (`182` game dates, `$10,000` start, `100`-contract flat size, `2c` spread, `0.5c` markout), `KXMLBKS Maker @ Mid` generated `+$8,590.2` (`+12.29%` ROI, 95% game-date block-bootstrap CI `[+7.43%, +17.18%]`, `MaxDD = -6.85%`) vs. `Taker @ Ask` `+$4,410.3` (`+12.39%` ROI, `MaxDD = -4.04%`), and stayed statistically positive even at `2.0c` markout (`+8.88%`, `[+4.03%, +13.78%]`). `KXMLBGAME` 2nd-Half ML had much thinner headroom (`+3.73%`, `[-3.39%, +11.57%]`, crossing zero near `2.4c` markout).
- **Consequences:** Establishes `KXMLBKS` Maker-first paper-trading as the primary 2027 prospective testbed with automated pre-game logging (`R/price_daily_slate.R`) and post-game settlement (`R/settle_paper_ledger.R`).

## ADR-027: Multi-Threshold Strikeout Ladder & Starter-Conditioned Heteroscedastic Dispersion (`EXP-029`)
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-029` `VALIDATED` on locked `2025` OOS)
- **Context:** Kalshi `KXMLBKS` prices 6 simultaneous thresholds (`4+` to `9+ K`) per starter (`29,154` contracts/season), while `EXP-026` (`M7_LeashAware_KProp_v2`) used a single global NegBin dispersion $\theta = 136.67$ across all starter archetypes and leash regimes.
- **Decision:**
  1. **Package Primitive:** Export `mlbr::kalshi_k_ladder_probs(mu, theta, thresholds = 4:9)` guaranteeing `100.00%` monotonic survival ladders.
  2. **Heteroscedastic Dispersion Discovery:** `2024` MLE revealed `Normal` starts are near-Poisson ($\theta = 304.42$), whereas `Post-IL #1` ($\theta = 18.01$, `16.9x` more overdispersed) and `Opener/Reliever` starts ($\theta = 8.73$, `34.9x` more overdispersed) have heavy count variance.
  3. **Promote `M3_Hetero_Disp_NegBin`:** On locked `2025` OOS (`n = 4,859` starts, `29,154` ladder contracts), `M3_Hetero_Disp_NegBin` ($\log \theta_i = 4.709 + 2.775(\log \mu_i - \bar{\ell}) - 0.959\,\mathbb{I}_{\text{IL1}} - 1.565\,\mathbb{I}_{\text{Opener}}$) beat `M1_Global_NegBin` on Count NLL (`2.21585 -> 2.21421`), 6-rung Log-Loss (`0.48935 -> 0.48870`), and upper-tail bias (`6+` to `9+ K`).
- **Consequences:** All 2027 `KXMLBKS` multi-threshold ladder quotes will use `M3_Hetero_Disp_NegBin` dispersion via `mlbr::kalshi_k_ladder_probs()`.

## ADR-028: Online K/Start Drift Calibration, Nested-Covariance K-Ladder Sizing & Daily Slate CLI v3 (`EXP-030`)
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-030` `VALIDATED` on locked `2025` OOS)
- **Context:** `EXP-029` (`ADR-027`) left a `+1.3`–`+2.1 pp` year-over-year league K/start drift bias on `4+`–`6+ K` rungs and lacked a correlation-aware portfolio sizing engine for nested binary ladder contracts (`4+` through `9+ K` on the same starter).
- **Decision:**
  1. **Strictly Causal Online Drift Tracker (`M4_Hetero_OnlineDrift`):** Apply a daily empirical-Bayes log-rate intercept update $\hat{\delta}_t = \log((\sum_{d_i < t} y_i + N_0 \bar{\mu}_{2024}) / (\sum_{d_i < t} \hat{\mu}_i + N_0 \bar{\mu}_{2024}))$ with pre-specified $N_0 = 500$ prior starts (`0.00000` on Opening Day; zero same-day leakage). On locked `2025` OOS (`4,859` starts), this cut mean `|bias|` by `32.2%` (`1.18 -> 0.80 pp`), max `|bias|` by `23.8%` (`2.14 -> 1.63 pp`), and improved Count NLL (`2.21421 -> 2.21419`), RPS (`1.26430 -> 1.26415`), and 6-rung Log-Loss (`0.48870 -> 0.48859`).
  2. **Package Primitive & Production Sizing Policy:** Export `mlbr::kalshi_k_ladder_kelly()` implementing exact nested binary return covariance ($\Sigma_{ab} = s_a s_b P(\text{SO}\ge k_{\max})(1 - P(\text{SO}\ge k_{\min})) / (c_a c_b)$). Across `182` `2025` game dates (`KXMLBKS` `Maker @ Mid`, `r = 0.00`, `0.5c` markout, `0.25x` Kelly, `2.0%` starter cap), naive independent multi-rung Kelly (`P0`) suffered a catastrophic `-122.76%` fixed / `-89.29%` compounded drawdown. **`P2_Best_Single_Rung`** (`+11.98%` ROI, 95% CI `[+9.1%, +14.6%]`, `Sharpe 8.38`, `Fixed MaxDD -18.24%`, `1.00` order/starter) is adopted as the default Kalshi `KXMLBKS` execution policy, with **`P3_Joint_MV_Ladder_Kelly`** (`+10.24%` ROI, `Sharpe 8.02`, `Fixed MaxDD -20.11%`) available when multi-rung liquidity splitting is desired.
  3. **Daily Slate CLI v3 (`v3_EXP026_EXP030`):** Upgrade `R/price_daily_slate.R` to read `data/processed/slate_v3_kprop_ladder_2025.parquet` and print full `4+` to `9+ K` Maker fair-quote ladders with starter-conditioned `theta_m3` and regime badges.
- **Consequences:** Completes the `v3` pre-game K-prop ladder pricing, drift-calibration, and correlation-aware sizing stack ahead of `2027` prospective paper trading.

## ADR-029: Automated Drawdown Circuit-Breakers (`G1_Soft10_Hard20`), Live Drift Monitor & Unified v3 Settlement (`EXP-031`)
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-031` `VALIDATED`)
- **Context:** Automated `2027` prospective paper trading requires deterministic tail-risk protection against sudden market sharpening or regime breaks, without falsely halting profitable models during routine early-season variance.
- **Decision:**
  1. **Package Primitive:** Export `mlbr::paper_drawdown_guardrail()` implementing a strictly causal, zero-lookahead 3-state circuit-breaker (`NORMAL` `1.0x` $\to$ `THROTTLED` `0.5x` with recovery hysteresis $\to$ `HALTED` `0.0x`).
  2. **Adopt `G1_Soft10_Hard20` (`-10%` throttle / `-5%` recovery / `-20%` hard halt):** Across benign `2025` OOS (`P2_Best_Single_Rung`, `184` game dates) and `1,000` block-bootstrapped adversarial negative-EV paths, tighter halts (`-15%`, `-12%`) suffered catastrophic false-positive halts (`180` days halted, `-2.10%` upside retained due to natural `-18.24%` early-season variance), whereas `G1_Soft10_Hard20` retained `98.13%` of benign upside (`Calmar 42.68`, `0` false halts) while halting `100.0%` of adversarial paths and cutting 95th-percentile tail drawdown from `-313.78%` (`-$6,029` wipeout) to `-26.24%` (`$8,232` median capital preserved).
  3. **Unified Settlement CLI v2:** Upgrade `R/settle_paper_ledger.R` to settle both `KXMLBGAME` and `KXMLBKS` v3 ladder starts, report live causal drift $\hat{\delta}_t$, and display the active `G1_Soft10_Hard20` circuit-breaker state and next-day stake multiplier.
- **Consequences:** Completes the end-to-end automated `2027` prospective paper-trading loop (`R/price_daily_slate.R` v3 $\to$ `R/settle_paper_ledger.R` v2).

## ADR-030: Batter HR & Total-Bases Props v2 — Causal In-Season Bat-Tracking, Pull-Air% & Opposing Starter Vulnerability (`EXP-032`)
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-032` `VALIDATED` on locked `2025` OOS)
- **Context:** `EXP-017` (`p_hr_m2`, `p_tb2_m2`) priced daily Batter `1+ HR` and `2+ TB` props using static prior-season power baselines, omitting real-time in-season Bat-Tracking (`v_statcast_biomechanics`), Pull-Air% (`ADR-020`), Barrel%, and opposing starter vulnerability.
- **Decision:** Promote `M3_v2_Full_Matchup_OppPitch` (strictly causal `d.gdate < s.gdate`, $H = 90$-day decay over `v_statcast_biomechanics` + `v_statcast`) as the canonical v2 Batter `1+ HR` and `2+ TB` engine:
  - **Locked `2025` OOS `1+ HR` (`n = 43,740` batter-games):** Log-Loss `0.35303 -> 0.35159` (`-14.4 bps`; 2nd-Half `0.36596 -> 0.36407`, `-18.9 bps`), ROC-AUC `0.6155 -> 0.6250` (2nd-Half `0.6075 -> 0.6202`, `+1.27 pp`), Bias `+0.55 -> +0.19 pp`.
  - **Locked `2025` OOS `2+ TB` (`n = 43,740` batter-games):** Log-Loss `0.64427 -> 0.64395` (`-3.2 bps`), ROC-AUC `0.5695 -> 0.5720`, Bias `+0.49 -> +0.07 pp`.
- **Consequences:** Materializes Gold `data/processed/slate_v2_batter_props_2025.parquet` bringing the Batter Prop stack up to v2 parity alongside Game ML v2 (`ADR-024`) and Pitcher K-Props v3 (`ADR-028`).

## ADR-031: Unified Daily Slate CLI v3.1 (Batter Props v2) & Full-Stack v2/v3 Marginal SGP Copula Refresh (`EXP-033`)
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-033` `VALIDATED` on locked `2025` OOS)
- **Context:** After independently upgrading Game ML (`EXP-026` v2), Pitcher K-Ladders (`EXP-030` v3), and Batter HR/TB Props (`EXP-032` v2), we needed to (a) wire Batter Props v2 into `R/price_daily_slate.R` and (b) test **Sklar's Theorem separation** — whether substituting upgraded v2/v3 marginals into our `EXP-018` Gaussian Copula SGP engine while keeping 2024 MLE $\hat{\rho}_{2024}$ strictly frozen improves joint SGP pricing without re-fitting dependence.
- **Decision:**
  1. **Promote `M3_v23_Copula` (Frozen $\hat{\rho}_{2024}$ + v2/v3 Marginals):** Across all `138,115` locked `2025` OOS 2-leg SGP instances (`SGP1`–`SGP6`), `M3_v23_Copula` improved Binary Parlay Log-Loss on **`6/6` SGPs** (pooled `0.37950 -> 0.37846`, `-10.35 bps`) and 4-Cell Joint NLL on **`5/6` SGPs** (pooled `1.20247 -> 1.19887`, `-35.98 bps`), with the largest NLL gains on `SGP6_BatterTB2_OppSP_O55K` (`-85.0 bps`), `SGP2_HomeSP_O55K_Over85` (`-72.5 bps`), and `SGP3_HomeML_HomeSP_O55K` (`-70.9 bps`).
  2. **Structural Dependence Invariance & Mixed-Generation Finding:** Diagnostic 2025 MLE $\hat{\rho}_{2025}$ matched frozen $\hat{\rho}_{2024}$ with median drift `0.008` (`0.000` on `SGP6`, `+0.001` on `SGP4`). The sole 4-cell NLL regression (`SGP1_HomeML_F5Home`, `+17.6 bps` despite `-3.97 bps` parlay Log-Loss gain) exposed a **mixed-generation marginal pinch** when pairing v2 Full-Game ML with v1 F5 Home at ultra-high $\rho = +0.839$, motivating a future v2 F5 Home upgrade (`EXP-034`).
  3. **Unified Daily Slate CLI v3.1 (`v3.1_EXP026_EXP030_EXP032`):** Upgrade `R/price_daily_slate.R` to overlay `data/processed/slate_v2_batter_props_2025.parquet` and print all three Tier-5 markets (Game ML v2, Pitcher K-Ladders v3, Batter HR/TB Props v2 + Copula `SGP(HR+ML)` & `SGP(TB2+O8.5)`) from one CLI command.
- **Consequences:** All three Tier-5 pricing stacks are now unified in `R/price_daily_slate.R` v3.1 with validated Sklar-separated Gaussian Copula joint pricing.

## ADR-032: F5 Home Win v2, Honest Over 8.5 Totals Audit & SGP1 Matched-Generation Resolution (`EXP-034`)
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-034` `VALIDATED` on locked `2025` OOS)
- **Context:** `EXP-033` (`ADR-031`) revealed a `+17.6 bps` 4-cell Joint NLL regression on `SGP1_HomeML_F5Home` when pairing v2 Full-Game ML (`p_m7b_v2`) with v1 F5 Home (`p_m6_f5`) at $\hat{\rho}_{2024} = +0.839$.
- **Decision:**
  1. **Promote F5 Home Win v2 (`F1_v2_Plus_DynRD`, 2024 AIC = `2843.91`):** Strictly causal in-season Team Run Differential (`rd_diff_inf`, $d < t$) as a logistic offset over `p_m6_f5` improved locked `2025` OOS F5 Home Win Log-Loss (`n = 2,044` non-tie F5 games; 2nd-Half `0.679 -> 0.677`, Brier `0.244 -> 0.243`).
  2. **Resolve `SGP1_HomeML_F5Home` Mixed-Generation Pinch:** Pairing matched `v2 ML + v2 F5` (`p_m7b_v2`, `p_f5_v2`) under frozen $\hat{\rho}_{2024} = +0.839$ eliminated the `+17.6 bps` mixed-generation pinch, delivering **`-3.64 bps` 4-Cell Joint NLL vs. `v1+v1`** (a **`-21.24 bps` turnaround** over `v2+v1` mixed) and best-in-class calibration bias (`-2.55 pp`). All **`6/6`** core 2-leg SGPs (`SGP1`–`SGP6`) now strictly improve 4-Cell Joint NLL over v1 Copula.
  3. **Honest Totals v2 Discipline (gate reconciled 2026-12-03):** `T0_v1_Static_EXP014` is retained for production `Over 8.5` pricing. `T2_v2_Plus_CausalRPG` — the strongest v2 candidate — actually cleared the raw locked `2025` OOS Log-Loss gate (`0.691091 -> 0.690473`, `-6.18 bps`; AUC `0.5437 -> 0.5512`; RMSE `4.5745 -> 4.5576`), but **degraded 2nd-Half Log-Loss (`0.693035 -> 0.693501`, `+4.66 bps`)**, concentrating its gain in the early season of a single `2,430`-game window. Promotion was declined on that stability evidence, **not** on the `2024` AIC ranking alone. `SPEC-34` criterion 3 is amended accordingly: promotion now requires passing both the `2024` AIC screen and the OOS Log-Loss gate *without* 2nd-Half degradation. `T2` is deferred to `EXP-035` (multi-season `2021–2024` training).
  4. **Daily Slate CLI v3.2 (`v3.2_EXP026_EXP030_EXP032_EXP034`):** Overlay `data/processed/slate_v2_f5_totals_2025.parquet` (`p_f5_v2`) into `R/price_daily_slate.R` so `SGP(ML+F5)` uses matched v2 marginals.
- **Consequences:** Every single leg across all 6 core 2-leg SGPs (`SGP1`–`SGP6`) and all Tier-5 daily slate markets is now generation-matched and validated on locked `2025` OOS.





## ADR-033: Multi-Season Totals v2 Refuted — Retain `T0_v1_Static_EXP014` and Institutionalize `gate_promotion()` / `gate_bootstrap()` (`EXP-035`)
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-035` `REJECTED` — negative result, production unchanged)
- **Context:** `ADR-032` deferred `T2_v2_Plus_CausalRPG` to a multi-season retrain on the theory that `~2,430` training games left the in-season scoring coefficient (`rpg_sum_inf`) under-estimated. `SPEC-35` pre-registered that test — `H1` (more data improves locked-`2025` Log-Loss and removes the 2nd-half degradation), `H2` (`beta(rpg_sum_inf) > 0` in all four leave-one-season-out folds), `H3` (pass `mlbr::gate_promotion()` against production) — **before** any `2025` outcome was scored.
- **Decision:**
  1. **Retain `T0_v1_Static_EXP014`; `R/price_daily_slate.R` stays at `v3.2`.** The pre-registered rule is `AC1 AND AC2 AND AC3`. `AC2` passes and `AC3` returns `PROMOTE` on point estimates (`-5.79 bps` overall, `-34.73 bps` 2H, AUC `+0.0035`), but **`AC1` fails**: the multi-season `T2` is *worse* than the `2024`-only `T2` on full-season Log-Loss (`0.690513` vs `0.688589`, `+19.24 bps`) **and** on the 2nd half (`0.689562` vs `0.689339`, `+2.23 bps`). `H1` is falsified on both clauses.
  2. **`H2` passes and the passing is the caveat.** `beta(rpg_sum_inf)` = `+0.2530`, `+0.4188`, `+0.2556`, `+0.0705` across the four held-out seasons: the sign is stable, the magnitude decays monotonically toward the most recent fold.
  3. **A four-season window cannot identify a season-level intercept shifter.** `lg_rpg_prior` flips sign across folds (`-0.9413`, `-0.5159`, `+2.1964`, `-0.5071`) and hands the multi-season fits `~+1.85 pp` over-prediction of Over 8.5 on `2025`, versus `~-0.2 pp` for the `2024`-only fits. Any future multi-season Totals fit must freeze or shrink this term.
  4. **Institutionalize the gates.** `mlbr::gate_promotion()` (deterministic promotion rule with a 2nd-half degradation ceiling) and `mlbr::gate_bootstrap()` (paired bootstrap significance check) are exported, documented, and covered by `46` test assertions in `pkg/mlbr/tests/testthat/test-model-gates.R`. Future Tier-4/Tier-5 promotion notes must record the `gate_promotion()` `checks` table and a `gate_bootstrap()` interval in `experiments/registry.json`.
- **Consequences:** The Totals market remains on the `EXP-014` baseline; there is no evidence-backed replacement. The durable output of `EXP-035` is methodological — a single `2,430`-game season resolves only `~40 bps` of Log-Loss at `95%` (all four candidate intervals span zero: `[-54.6, +42.7]`, `[-60.8, +10.9]`, `[-44.2, +13.6]`), so future Totals claims must be evaluated on a pooled multi-season OOS window or explicitly declared as sub-noise.

## ADR-034: Totals v2 Intercept Confounder Resolved & Pooled Walk-Forward Power Audit — Retain `T0_v1_Static_EXP014`, Isolate Online EB Drift (`EXP-036`)
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-036` `REJECTED` for production replacement; production unchanged)
- **Context:** `EXP-035` (`ADR-033`) left two open questions: whether the `+19.24 bps` multi-season Totals penalty was caused by the unidentifiable `lg_rpg_prior` intercept shifter, and whether pooling multiple walk-forward seasons (`2022–2025`, `n = 9,718`) would reveal a genuine edge masked by the `~40 bps` single-season noise floor. `SPEC-36` pre-registered both tests using `mlbr::gate_mde()`, `mlbr::gate_bootstrap()`, and `mlbr::gate_promotion()`.
- **Decision:**
  1. **Retain `T0_v1_Static_EXP014`; `R/price_daily_slate.R` stays at `v3.2`.** All three pre-registered promotion gates failed (`AC1 = FALSE`, `AC2 = FALSE`, `AC3 = FALSE`). Dropping `lg_rpg_prior` cut locked-`2025` over-prediction bias nearly in half (`+2.215 pp -> +1.151 pp`, and `+0.763 pp` with causal online drift), confirming the confounder diagnosis, but the strictly pre-2025-selected challenger `W3_CausalRPG_OnlineDrift` (`0.691192`, `+1.01 bps [-41.19, +43.36]`, `MDE = 61.96 bps`) and `W2_CausalRPG_NoPrior` (`0.691055`, `-0.37 bps [-44.82, +43.44]`, `MDE = 65.01 bps`) remained statistically indistinguishable from production `T0_v1`.
  2. **Close the book on `EXP-034`/`EXP-035` Totals v2 covariates (`lineup_woba_sum`, `lineup_k_sum`, `rpg_sum_inf`).** Across `n = 9,718` pooled walk-forward games (`2022–2025`, `MDE = 12.5–13.4 bps`), adding daily lineups (`W1`: `+6.46 bps [-2.30, +15.26]`) and causal team RPG (`W2`: `+1.49 bps [-7.98, +10.98]`) yielded zero OOS gain over static park/weather/umpire (`W0_Static_NoPrior`).
  3. **Record the one statistically significant Totals signal (`W3_CausalRPG_OnlineDrift`).** Strictly causal in-season Empirical-Bayes logit-intercept drift ($N_0 = 500$, $d < t$, resetting to `0` on Opening Day) beat `W2` by **`-13.04 bps [-20.93, -4.81]`** (`MDE = 11.50 bps`, `significant = TRUE`) and improved pooled AUC (`0.5607 -> 0.5659`). Any future Totals upgrade should test online EB drift directly on top of `T0_v1`/`W0` rather than adding noisy lineup/RPG covariates.
  4. **Institutionalize `gate_mde()` & automated registry audits.** `mlbr::gate_mde()` and `mlbr::lake_log_experiment(..., gate = ..., bootstrap = ..., mde = ...)` are now part of the core package, writing machine-auditable `gate_audit` blocks directly into `experiments/registry.json`.
- **Consequences:** Stops further cycles on unpowered single-season Totals feature tweaks and redirects future Tier-4/5 research toward higher-signal opportunities (online drift calibration on `T0_v1` and `SPEC-25` live 2026 market benchmarking).

## ADR-035: Pure Causal Online EB Run-Environment Drift Validated on Pooled Walk-Forward (`EXP-037`) — Retain `T0_v1` in Production Pending Multi-Season `T0` Power
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-037` `VALIDATED` on pooled `2022–2025` walk-forward; production `T0_v1` unchanged at CLI `v3.2`)
- **Context:** `EXP-036` (`ADR-034`) showed that lineup wOBA/K and causal team RPG covariates added zero pooled Totals edge, while causal in-season EB logit-intercept drift ($N_0 = 500$, $d < t$) delivered `-13.04 bps`. `SPEC-37` pre-registered testing pure causal EB online drift directly on static `W0_Static_NoPrior` (dropping lineup/RPG) and directly on production `T0_v1_Static_EXP014`.
- **Decision:**
  1. **Validate Pure Causal Online EB Drift (`W0_OnlineDrift_N500`) on Pooled `2022–2025` Walk-Forward (`n = 9,718`).** Clearing both `AC1` (`-15.68 bps [-24.59, -6.60]` vs `W0_Static_NoPrior`, `MDE = 12.89 bps`, `significant = TRUE`, `mlbr::gate_promotion() = PROMOTE`, 2H `-22.87 bps`, AUC `0.5607 -> 0.5663`) and `AC2` (`-4.13 bps` vs `EXP-036`'s 7-parameter `W3_CausalRPG_Drift`, `0.686738` vs `0.687152`), with all three pre-2025 prior strengths $N_0 \in \{250, 500, 1000\}$ beating `W0` at 95% confidence (`H3 = TRUE`).
  2. **Maintain Single-Season Production Discipline (`AC3 = FALSE`, CLI stays `v3.2`).** Applying the zero-parameter drift overlay directly to `T0_v1` on locked `2025` (`n = 2,430`) cut bias by `71%` (`-2.944 -> -0.852 pp`) and improved LL by `-10.80 bps [-27.97, +6.54]` (2H `0.693035 -> 0.691166`), but sat below the single-season `25.12 bps` MDE floor. Production `T0_v1_Static_EXP014` therefore remains untouched per `SPEC-37`.
- **Consequences:** Closes the `EXP-034`–`EXP-037` Totals research arc with a clean, parsimonious, statistically validated architecture (static park/weather/umpire + causal EB online drift, $N_0 = 500$, $d < t$) mirroring `EXP-030`'s K-Prop drift tracker (`ADR-028`).

## ADR-036: Frozen v3 K-Prop Stack Audited on Real 2026 Kalshi `KXMLBKS` Prices (`EXP-038`) — Refuse Live Capital Pending `v4` Live-Leash & Rolling Refit
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-038` `REJECTED` for live capital deployment; `AC1 = TRUE`, `AC2 = FALSE`, `AC3 = FALSE`)
- **Context:** `EXP-028`–`EXP-030` validated the v3 K-Prop stack (`M3_Hetero_Disp_NegBin` + causal online K-drift `N0 = 500` + `P2_Best_Single_Rung` Maker @ Mid) on `2025` synthetic replays (`+12.29%` ROI). `SPEC-38` pre-registered testing the exact `2024`-frozen v3 stack against **30,855 real 2026 Kalshi `KXMLBKS` contracts** (`15,629` Dev + `15,226` Test, aggregate outputs only per `ADR-021`).
- **Decision:**
  1. **Confirm v3 Out-of-Sample Model Gain (`AC1 = TRUE`).** `K2_v3_Hetero_OnlineDrift` beat `EXP-025`'s v1 baseline by a statistically significant **`-16.97 bps [-27.99, -6.16]`** on locked 2026 Test contracts and halved calibration bias (`-2.69 -> -1.39 pp`) with zero 2026 refitting.
  2. **Validate `P2_Best_Single_Rung` on Real Orderbooks.** Multi-rung `Maker @ Mid (All Rungs, 0.5c)` suffered a statistically significant **`-4.14% [-8.26%, -0.09%]`** loss (`6,909` trades), whereas `P2_Best_Single_Rung` flipped realized ROI by `+5.25 pp` to **`+1.11% [-5.10%, +6.66%]`** (`1,578` trades).
  3. **Refuse Live Capital Deployment (`AC2 = FALSE`, `AC3 = FALSE`).** Real Kalshi midpoint `q` (`0.483`) remains `~250 bps` sharper than raw `v3` (`0.508`), yielding zero incremental information (`dLL(B - A) = +3.97 bps [-0.49, +8.37]`) and a break-even Maker @ Mid markout near `0.9c`.
- **Consequences:** Protects real capital from negative-EV live deployment and defines the exact `v4` K-Prop roadmap needed to close the `~250 bps` market-efficiency gap: rolling `2025–2026` refits (eliminating the 2-year `2024` freeze), live pitch-count/leash expectations, and batter-level matchup K-rate projections.

## ADR-037: Dynamic ML v2 Audited on Real 2026 Kalshi `KXMLBGAME` Prices (`EXP-039`) — Refuse Live Capital Pending `v4` Lineup & Bullpen-Leverage Features
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-039` `REJECTED` for live capital deployment; `AC1 = FALSE`, `AC2 = FALSE`, `AC3 = FALSE`)
- **Context:** Pairs with `EXP-038` (`ADR-036`) to complete the v2/v3 real-price Kalshi benchmark across both `KXMLBKS` and `KXMLBGAME`. `SPEC-39` pre-registered auditing `G1_v2_DynRD_Frozen2024` and `G2_v2_DynRD_Refit2425` against `4,884` real 2026 `KXMLBGAME` contracts (`2,542` Dev + `2,342` Test; aggregate outputs only per `ADR-021`).
- **Decision:**
  1. **Record Real Out-of-Sample Progress.** `G2_v2_DynRD_Refit2425` improved raw 2026 Test Log-Loss by `-41.29 bps [-82.90, +1.64]` over `G0_v1` (`0.681 -> 0.677`), cutting the gap to Kalshi midpoint `q` (`0.672`) nearly in half, and improved `Maker @ Mid (0.5c)` ROI by `+2.67 pp` (`-4.35% -> -1.68%`).
  2. **Refuse Live Capital Deployment (`AC2 = FALSE`, `AC3 = FALSE`).** Real Kalshi midpoint `q` (`0.672`) remains `~50 bps` sharper than `G2`, with zero incremental information (`dLL(B - A) = +2.53 bps [-7.52, +11.48]`) and negative Maker @ Mid ROI (`-1.68%` at `0.5c`, `-0.53%` even at `0.0c`).
- **Consequences:** Both Kalshi real-price audits (`EXP-038` & `EXP-039`) now stand as permanent, honest guardrails preventing negative-EV live deployment until `v4` adds confirmed daily 9-man lineups, high-leverage bullpen availability, and live pitch-count leash models.

## ADR-038: `v4` Live-Leash & Rolling `2024–2025` K-Prop Stack (`EXP-040`) — Adopt as New Statistical Baseline (`-62.91 bps` vs `v3`), Keep Closing-Line Live Trading Disabled
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-040` `AC1 = TRUE`, `AC2 = FALSE`, `AC3 = FALSE`; `REJECTED` for closing-line live capital)
- **Context:** `EXP-038` (`ADR-036`) identified the 2-year `2024` freeze and missing pitch-count/IL leash signals as the primary drivers of the `~250 bps` gap to real 2026 Kalshi `KXMLBKS` midpoints. `SPEC-40` pre-registered rolling the NegBin fit to `2024–2025` (`n = 9,714` starts) and adding 4 strictly causal ($d < t$) leash/rest/stuff features (`log(prev_pitches_ema)`, `is_post_il`, `is_short_rest`, `roll_csw_30d`).
- **Decision:**
  1. **Adopt `K4_v4_LiveLeash_Rest_Refit2425` as the Internal Statistical K-Prop Baseline (`AC1 = TRUE`).** On `2024–2025` training, `K4` improved NegBin AIC by **`-534.9`**. On `15,226` locked 2026 Kalshi Test contracts, `K4` beat `v3` by **`-62.91 bps [-106.07, -19.49]`** (`0.508 -> 0.501`, `-79.9 bps` total over `v1`) and cut calibration bias to **`-0.645 pp`**, closing nearly one-third of the gap to Kalshi `q` (`0.483`).
  2. **Keep Closing-Line (`t0 - 30 min`) Live Capital Refused (`AC2 = FALSE`, `AC3 = FALSE`).** Real Kalshi closing midpoints remain `~180 bps` sharper than `K4` (`dLL(B - A) = +11.76 bps`; `Maker @ Mid 0.5c` ROI `-1.33% [-6.57%, +4.07%]`).
- **Consequences:** Establishes the strongest statistical K-Prop model in `mlbr` while redirecting Tier-5 live-alpha research away from efficient `t0 - 30 min` closing lines toward **opening-line (`t0 - 6h` to `12h`)** capture and **live in-game pitch-telemetry** microstructure triggers.

## ADR-039: Pre-Game Market-Efficiency Curve & Opening-Line CLV Discovery on 2026 Kalshi `KXMLBKS` (`EXP-041`) — Pivot 2027 Paper-Trading Entry to Morning Open (`t0 - 12h`)
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-041` `REJECTED` for immediate live capital; opening-line CLV mechanism validated)
- **Context:** `EXP-038`–`EXP-040` showed that `t0 - 30m` Kalshi closing lines are hyper-efficient (`0.483` LL). `SPEC-41` pre-registered scanning 2026 `KXMLBKS` 1-minute bronze candles across 4 pre-game horizons (`t0 - 12h`, `t0 - 6h`, `t0 - 2h`, `t0 - 30m`) using `K4_v4_LiveLeash` (aggregate outputs only per `ADR-021`).
- **Decision:**
  1. **Document Monotonic Pre-Game Efficiency & Opening-Line CLV.** Kalshi `q_h` sharpens by `166 bps` from `t0 - 12h` (`0.49994`) to `t0 - 30m` (`0.48336`). Entering `P2_Best_Single_Rung` trades (`edge > 4c`) at `t0 - 12h` captures **`+2.54c [+2.20c, +2.92c]`** CLV (`>14 SE` above zero) and flips `Maker @ Mid (0.5c)` ROI by **`+6.02 pp`** (`-1.40% -> +4.62% [-2.21%, +11.84%]`).
  2. **Pivot 2027 Paper-Trading Schedule to Morning Open (`t0 - 12h`) & Add CLV Logging.** Keep live capital gated until `EXP-042` audits actual morning-open Maker fill rates and adverse selection on the 1-minute trade/candle tape.
- **Consequences:** Establishes timing (`t0 - 12h` morning open) as the primary lever for real-market `KXMLBKS` alpha rather than chasing `t0 - 30m` closing lines.

## ADR-040: Strict `t0 - 12h` Causal Morning-Open Passive Maker Fill-Rate & Adverse-Selection Audit (`EXP-042`) — Reject Blind Morning-Open Quoting (`-1.95%` to `-5.18%` Filled ROI)
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-042` `AC1 = TRUE` marginal, `AC2 = FALSE`, `AC3 = FALSE`; `REJECTED`)
- **Context:** `EXP-041` (`ADR-039`) found `+2.54c` opening-line CLV and `+4.62%` notional Maker @ Mid ROI at `t0 - 12h` using `t0 - 30m` game-day features and assuming 100% fills. An independent `surgeon-reviewer` audit caught point-in-time lookahead in `opp_lineup_k`, `cat_csaa_1k`, and `ump_k_eb` (none of which are announced at `t0 - 12h`). `SPEC-42` evaluated a strictly `t0 - 12h`-causal model (`K4_v4_MorningOpen_Causal`, prior-game `d < t` opponent team rolling K-rate, zero same-day lineup/catcher/umpire features) with exact 1-minute bronze tape fill simulation in `(ts_entry, t0 - 30m]` across `1,187` locked 2026 Test `P2_Best_Single_Rung` orders (aggregate outputs only per `ADR-021`).
- **Decision:**
  1. **Reject Blind `t0 - 12h` Passive Maker Quoting (`AC2 = FALSE`, `AC3 = FALSE`).** Under strict `t0 - 12h` causality, `-5.0c` of real-tape adverse selection (`+5.45c` to `+6.75c` unfilled CLV vs. `+0.14c` to `+0.31c` filled CLV) drags **every** execution tier into negative Net ROI across both halves of 2026: on Test (`STRICT`), `L1_Maker_Bid` **`-5.18% [-16.00%, +5.10%]`** (`37.8%` fill), `L2_Maker_Mid` **`-3.18% [-12.62%, +5.69%]`** (`57.5%` fill), `L3_Maker_Improve1c` **`-1.95% [-11.26%, +6.96%]`** (`61.2%` fill), and `L4_Taker_Ask` **`-2.99%`**. Even the optimistic `TOUCH` upper bound is negative across all tiers (`-0.33%` to `-1.26%` Test; `-1.30%` to `-2.89%` Dev).
  2. **Redirect Tier-5 Execution Research to Event-Driven Lineup-Drop Latency (`EXP-043`).** Comparing the lookahead run (`+4.53%` `L1`, `+2.53%` `L2`) against this strict causal run (`-5.18%` `L1`, `-3.18%` `L2`) isolates `+5.7` to `+9.7 pp` of realized ROI strictly inside the confirmed lineup/catcher/umpire information shock (`t0 - 4h` to `t0 - 2h`).
  3. **Maintain Live-Capital Freeze.** Do not deploy blind `t0 - 12h` quoting or closing-line quoting with live capital.
- **Consequences:** Demonstrates the critical value of independent point-in-time auditing and real-tape fill simulation: prevented deploying a negative-EV `-3%` to `-5%` morning-open passive strategy while isolating lineup-drop repricing latency (`t0 - 4h` to `t0 - 2h`) as the concrete next Tier-5 hypothesis.

## ADR-041: Lineup-Surprise Repricing Latency & Post-Lineup Execution Audit (`EXP-043`) + `mlbr` Execution & PIT-Causality Working Tools — Close Pre-Game `KXMLBKS` Passive Search
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-043` `AC1 = TRUE`, `AC2 = FALSE`, `AC3 = FALSE`; `REJECTED` for pre-game live capital)
- **Context:** `EXP-042` (`ADR-040`) rejected blind `t0 - 12h` passive quoting and isolated confirmed lineup/catcher/umpire news as the primary information shock. `SPEC-43` pre-registered measuring Kalshi `KXMLBKS` lineup-shock repricing latency (`H04 -> H03 -> H02`) and auditing strictly post-lineup (`t0 - 3h` & `t0 - 2h`, zero umpire via `mlbr::assert_pit_causal(3.0)`) 1-minute tape execution on locked 2026 Test data (aggregate outputs only per `ADR-021`). Alongside `EXP-043`, we exported three permanent working tools in `pkg/mlbr/R/market_execution.R` (`kalshi_passive_limits()`, `kalshi_clv_summary()`, `assert_pit_causal()`) and upgraded `R/price_daily_slate.R` (`v4.0`) and `R/settle_paper_ledger.R` (`v3.0`).
- **Decision:**
  1. **Record Monotonic Lineup Lag (`AC1 = TRUE`) & Late-Window Toxic Flow (`AC2 = FALSE`, `AC3 = FALSE`).** High lineup-shock contracts (`|dp_lineup| >= 2.0c`, `n ~ 8,000`) exhibit `+0.317c` (`H04`) → `+0.210c` (`H03`) → `+0.101c` (`H02`) unpriced lag (`>5 SE`), but this is 5x smaller than the `1.0c` spread + `1.0c` fee. Resting passive limits at `t0 - 2h` gets picked off by late toxic flow (`L1` `-19.6% [-33.4%, -5.75%]`, `L2` `-13.7% [-23.8%, -3.53%]`, `HighShock L1` `-22.6% [-36.9%, -7.20%]`).
  2. **Close Pre-Game `KXMLBKS` Passive Quoting Across All Horizons (`t0 - 12h` to `t0 - 30m`).** Pivot Tier-5 alpha research to **live in-game Statcast pitch-telemetry** microstructure (`EXP-044`) or sub-minute lineup-release API latency.
  3. **Standardize `mlbr` Execution & PIT-Causality Tools.** Require `mlbr::assert_pit_causal()` in all future multi-horizon scripts and `R/price_daily_slate.R` `v4.0`.
- **Consequences:** Completes the full 2026 pre-game `KXMLBKS` real-tape microstructure audit (`EXP-038`–`EXP-043`) with zero unverified assumptions while hardening the platform with reusable, unit-tested causality and CLV execution tools.

## ADR-042: Real 2026 Kalshi `KXMLBTOTAL` Market-Efficiency, Online EB Drift & Tape Audit (`EXP-044`) + `mlbr` Crosswalk/Candle Helpers — Complete 3-Market Pre-Game Benchmark Trilogy
- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-044` `AC1 = FALSE`, `AC2 = FALSE`, `AC3 = FALSE`; `REJECTED` for live capital)
- **Context:** Completed the 3-market real-price Kalshi benchmark trilogy (`KXMLBKS` + `KXMLBGAME` + `KXMLBTOTAL`) by auditing `29,557` matched 2026 `KXMLBTOTAL` contracts (`12,741` locked Test at `H005`, `11,045` at `H12`) using a strictly `t0 - 12h`-causal `2021–2025` NegBin Totals model (`T0_Static`) + `EXP-037` causal Online EB Drift (`T1_OnlineEB_Drift`, $N_0 = 500$, $d < t$), powered by two new package helpers in `pkg/mlbr/R/market_execution.R`: `pitcher_name_crosswalk()` and `kalshi_candle_snapshot()`.
- **Decision:**
  1. **Record Complete 3-Market Pre-Game Efficiency & Keep Live Capital Disabled (`AC1–AC3 = FALSE`).** Real 2026 `KXMLBTOTAL` spreads are `1.0c` already at `t0 - 12h`, sharpening from `0.547` (`H12`) to `0.534` (`H005`). `T1_OnlineEB_Drift` is directionally helpful (`-1.94 bps` `H12`, `-0.61 bps` `H005`) and `dLL(B - A)` is `-1.25 bps` (`H12`) / `-0.91 bps` (`H005`), both spanning zero on a single half-season. Real-tape `STRICT` fills at `H12` (`n = 624` `P2` orders) exhibit `-3.5c` to `-3.6c` adverse selection, flipping notional `+7.8%–8.4%` ROI to `-2.76%` to `-3.00%` (`filled CLV = -1.02c` to `-1.13c`).
  2. **Pivot Future Tier-5 Alpha to Live In-Game `KXMLBKS` (`6c–11c` Spreads).** Pre-game `KXMLBKS`, `KXMLBGAME`, and `KXMLBTOTAL` are now exhaustively audited; future live-alpha work requires ingesting MLB Stats API pitch-level UTC wall-clock timestamps to test live in-game `KXMLBKS` pitch-telemetry repricing without timestamp-alignment leakage.
- **Consequences:** Closes the entire 2026 pre-game Kalshi audit across `~65,300` real contracts with zero unverified assumptions while expanding `pkg/mlbr` to 5 unit-tested market-execution/causality tools (`40/40` tests).

---

## ADR-043: Live In-Game Kalshi `KXMLBKS` (`6c–11c` Spread) Pitch-Telemetry, Continuous Fatigue & Local-Projection Repricing Audit (`EXP-045`)

- **Date:** 2026-12-03
- **Status:** Accepted (`EXP-045` = **`REJECTED`** for live automated deployment; `Live_KB_Telemetry` model & `mlbr::mlb_live_timestamps_ingest()` **`PROMOTED`** to research/tooling library)
- **Spec:** `specs/45_kalshi_live_ingame_kprop_telemetry_2026.md`
- **Artifacts:** `models/45_kalshi_live_ingame_kprop_telemetry_2026.R`, `data/processed/kalshi_2026_live_ingame_kprop_audit.parquet`, `data/processed/kalshi_2026_live_ingame_local_projections.parquet`, `site/analyses/45_kalshi_live_ingame_kprop_telemetry_2026.qmd`, `workbooks/lab45_kalshi_live_ingame_kprop_telemetry.R`

### Context & Literature Grounding (`/mnt/storage/kb`)
Pre-game 2026 Kalshi MLB markets (`KXMLBKS`, `KXMLBGAME`, `KXMLBTOTAL`) all run at `1.0c–2.0c` spreads with `-3.5c` to `-5.0c` passive adverse selection (`ADR-040`–`ADR-042`). Because live in-game `KXMLBKS` spreads widen to `5c–11c`, we built `mlbr::mlb_live_timestamps_ingest()` to extract exact millisecond UTC pitch/PA clocks and biomechanical pitch telemetry across all `2,451` 2026 `KXMLBKS` games (`720,834` pitches, `0` failures) and audited live end-of-inning checkpoints ($I \in \{1, 2, 3\}$) grounded in three KB papers:
1. **`2210_06724`** (continuous within-game pitcher fatigue `bf_so_far` vs. discrete TTO jumps).
2. **`openalex_kang2025_w4409349184`** (SHAP pitch-biomechanics fatigue deltas: `dv_ff`, `dspin_ff`, `dext_ff`, `drel_drift`).
3. **`arxiv_2609_06739`** (Jordà 2005 local projections for horizon-by-horizon repricing impulse responses).

### Findings (Locked 2026 Test `game_date >= 2026-06-15`, Strict Post-Event `ts_entry` in `[ts_chk + 60s, ts_chk + 180s]`)
- **AC1 = TRUE (KB Telemetry Skill & Repricing Impulse):** Adding continuous fatigue and biomechanical SHAP features cuts Dev NegBin AIC by `-49.4` (`23,189.7 -> 23,140.3`) and cuts locked Test contract LogLoss (`n = 28,620`) by **`-17.41 bps [-34.80, -1.08]`** (`0.4717 -> 0.4699`, CI strictly `< 0`), narrowing the gap vs. the live market (`0.4672`) to `+27.69 bps [-33.14, +88.60]`. Jordà local projections confirm a monotonic, >12 SE repricing impulse curve: `beta_1m = +0.0555 [+0.0469, +0.0640]` -> `beta_5m = +0.0848 [+0.0732, +0.0970]` -> `beta_10m = +0.1181 [+0.0954, +0.1389]`.
- **AC2 = FALSE & AC3 = FALSE (Live Tape Execution, `n = 20,779` `P2` orders):**
  - Passive maker tiers (`L1`–`L3`) suffer catastrophic **`-10.0c` to `-14.7c`** live adverse-selection gaps (3× worse than pre-game), flipping `+4.4%` to `+10.5%` notional ROI to **`-11.88%` to `-14.26%`** `STRICT` filled Net ROI (`-7.19%` to `-9.86%` `TOUCH`; Dev `-18.56%` to `-26.45%` `STRICT`).
  - Immediate taker execution (`L4_Taker_Ask`) eliminates adverse selection and outperforms passive makers by `+12.9` to `+15.3 pp` (**`+0.99% [-0.99%, +2.75%]`** Test Net ROI; `+1.11%` Dev Net ROI after exact 7% Kalshi taker fees), but the 95% CI spans zero (`CLV = -1.60c` due to crossing the `5c–6c` spread).

### Decision
- **`EXP-045` = `REJECTED`** for automated live deployment at 60s+ post-inning latency (`AC1 = TRUE, AC2 = FALSE, AC3 = FALSE`).
- **Architectural Rule:** Never rest passive maker quotes in live in-game `KXMLBKS` (`-10c` to `-15c` toxic flow). Live research must target **high-conviction (`>= 6c–8c`) or biomechanical-shock (`dv_ff` / hook-hazard) taker execution** rather than 20-minute passive resting orders.

---

## ADR-044: Live In-Game Two-Stage Starter Hook-Hazard Survival, Conjugate Bayesian Rate Updating & High-Conviction Taker Audit (`EXP-046`)

- **Date:** 2026-12-04
- **Status:** Accepted (`EXP-046` = **`REJECTED`** on strict incremental `AC1` CI vs. `KB_v1`, while **`AC2 = TRUE` & `AC3 = TRUE`** establish the first statistically significant positive real-tape Kalshi execution alpha in `mlbr`; `mlbr::pitch_biomech_fatigue_features()` & `mlbr::fit_live_hook_survival()` **`PROMOTED`** to `pkg/mlbr`)
- **Spec:** `specs/46_kalshi_live_hook_survival_and_taker_filters_2026.md`
- **Artifacts:** `pkg/mlbr/R/live_survival_features.R`, `models/46_kalshi_live_hook_survival_and_taker_filters_2026.R`, `data/processed/kalshi_2026_live_hook_survival_taker_audit.parquet`, `data/processed/kalshi_2026_live_hook_survival_model_skill.parquet`, `site/analyses/46_kalshi_live_hook_survival_and_taker_filters_2026.qmd`, `workbooks/lab46_kalshi_live_hook_survival_taker.R`

### Context & Literature Grounding
Building on `ADR-043` (`EXP-045`, which retired live passive makers after `-10c` to `-15c` adverse selection) and a deep KB + web synthesis (`retrosheet_pavitt_d_z` Phillips 2017 close-game hook thresholds, `arxiv_2505_05120` conjugate Beta-Bernoulli/state-space updating, `2210_06724` continuous workload, `openalex_kang2025_w4409349184` biomechanical SHAP fatigue), we upgraded our live K-prop engine to a **Two-Stage Discrete-Time Hook-Hazard Survival × Conjugate Bayesian Rate (`Live_Surv_KB_v2`)** model and tested 5 pre-registered `L4_Taker_Ask` policies on strictly post-event live quotes (`ts_entry` in `[ts_chk + 60s, ts_chk + 180s]`).

### Findings (Locked 2026 Test `game_date >= 2026-06-15`, `n = 28,620` active live quotes, exact 7% Kalshi taker fees)
- **Model Skill (`AC1 = FALSE` strictly on incremental CI vs. `KB_v1`, though strongly positive on every point metric):**
  - Dev NegBin AIC drops another **`-67.5`** (`23,189.7 -> 23,140.3 -> 23,072.8`, $\theta = 82.55$).
  - Locked Test Hook-Hazard Brier Skill Score = **`0.0606`** (`0.0213` vs. `0.0226` base rate); remaining-BF RMSE drops **`27.4%`** (`5.51 -> 4.00` BF).
  - Locked Test LogLoss: `Live_Base = 0.4717` -> `Live_KB_v1 = 0.4699` -> **`Live_Surv_KB_v2 = 0.4692`** (`-24.83 bps [-48.72, -1.47]` vs. `Live_Base`; `-7.43 bps [-26.51, +13.25]` vs. `Live_KB_v1`; `+20.26 bps [-37.56, +78.93]` vs. Live Market `0.4672`).
- **Real-Tape Taker Execution (`AC2 = TRUE` & `AC3 = TRUE` — First Statistically Significant Positive Kalshi Alpha!):**
  - **`T5_TightSpread_6c`** (`|edge| >= 6c` & `spread <= 6c`, med spread `4c`): Locked Test **`+3.98% [+0.89%, +7.07%]`** (`n = 8,465`), Dev **`+5.11% [+0.69%, +9.73%]`** (`n = 1,855`).
  - **`T3_HighConv_8c`** (`|edge| >= 8c`, med spread `5c`): Locked Test **`+3.05% [+0.06%, +5.96%]`** (`n = 9,705`), Dev **`+5.34% [+2.04%, +8.45%]`** (`n = 3,562`).
  - **`T2_HighConv_6c`** (`|edge| >= 6c`): Locked Test `+2.05% [-0.17%, +4.40%]` (`n = 13,233`), Dev `+3.43% [+0.80%, +5.98%]` (`n = 4,881`).
  - **`T4_HookShock_NO`**: Locked Test `+2.45% [-2.06%, +7.07%]` (`n = 1,824`), Dev `+9.15% [+2.56%, +15.69%]` (`n = 571`).

### Decision
- Honor the pre-registered `SPEC-46` gate (`AC1 = FALSE` -> `REJECTED` for immediate live auto-deployment), while promoting `mlbr::pitch_biomech_fatigue_features()` and `mlbr::fit_live_hook_survival()` into `pkg/mlbr` and designating **`T5_TightSpread_6c` (`+3.98% [+0.89%, +7.07%]` Test, `+5.11%` Dev)** as the **primary live paper-trading candidate** for `EXP-047` (independent liquidity/volume-weighted capacity & slippage stress audit).

## ADR-045: Live In-Game `KXMLBKS` Innings 1–5 Survival, Bullpen Workload & `<= 0.02x` Kelly Sizing Mandate (`EXP-047`)
- **Date:** 2026-12-04
- **Status:** Accepted (Architecture & Sizing Rule); `SPEC-47` formally `REJECTED` strictly on `AC3` (`0.25x` Kelly drawdown gate)
- **Context:** `EXP-047` extended `mlbr::fit_live_hook_survival()` to Innings `1:5` (`21,429` checkpoints, `46,404` strictly post-event quotes) with date-blocked cross-fitted Stage 1 stacking (`cross_fit = TRUE`), strict PIT `d < t` 3-day bullpen workload (`mlbr::bullpen_workload_features()`), and 5-fold date-blocked OOF Dev evaluation.
- **Findings:**
  1. `bp_pitches_3d` causally reduces starter pull log-odds (`-0.00285`, `z = -2.57`, `p = 0.0102`); Locked Test `I=1:5` Hook-Hazard `BSS = 0.2300` (`0.2886` in `I=4:5`) and LogLoss improves **`-41.89 bps [-69.3, -14.52]`** vs `Live_Base` and **`-20.69 bps`** vs `Live_KB_v1` (matching OOF Dev `-40.64 bps` / `-20.54 bps`).
  2. Deduplicated 1-strike-per-checkpoint `T5_TightSpread_6c` (`n = 3,981` Test) achieves **`+6.16% [+2.22%, +9.90%]`** at `+0c`, remains statistically significant at **`+4.17% [+0.30%, +7.84%]`** at **`+1c` adverse slippage** (on top of exact 7% Kalshi taker fees), holds on causal prior-20m `vol_20m > 0` (`+3.59%`) and `vol_entry > 0` (`+6.17%`), and generalizes cleanly from 5-fold OOF Dev (`+7.06% [+3.56%, +10.80%]`).
  3. At ~45 live trades/day, `0.25x` Kelly (`cap = 2%`) produces `-73.5%` max drawdown (daily-settled, failing `AC3`), whereas `0.02x` Kelly (`cap = 0.5%`) delivers **`+220.1%` (`-17.8%` max DD)** at `+0c` and **`+130.4%` (`-19.5%` max DD)** at `+1c`.
- **Decision:** Adopt `mlbr::bullpen_workload_features()` and `cross_fit = TRUE` as the canonical live `KXMLBKS` survival stack across Innings `1:5`, enforce **deduplicated 1 best-edge strike per checkpoint**, and mandate **`<= 0.02x` Fractional Kelly (`<= 0.50%` bankroll per checkpoint)** for all live paper-trading execution.

## ADR-046: Pre-Game Batter Props Market Efficiency & Aerodynamic/Bat-Tracking Feature Retention (`EXP-048`)
- **Date:** 2026-12-04
- **Status:** Accepted (`SPEC-48` formally `REJECTED` for pre-game execution)
- **Context:** `EXP-048` ingested hourly Open-Meteo aerodynamic weather (`2,428 / 2,430` 2026 MLB games) via `mlbr::fetch_ballpark_weather()` / `mlbr::compute_air_density()`, implemented KB `2507_01238` strictly PIT bat-tracking count-intent (`mlbr::batter_swing_intent_features()`, `99.8%` coverage), and audited `109,344` active 2026 pre-game Kalshi quotes (`KXMLBHR` `38,718`, `KXMLBTB` `33,346`, `KXMLBHIT` `37,280`).
- **Findings:**
  1. Physical and bat-tracking signals are highly significant (`KXMLBHR`: `intent_bat_speed_0k` `p = 0.0001`, `attack_angle_eb` `p = 0.0001`, `wind_out_mph` `p = 0.0073`; `KXMLBTB`: `air_density_kgm3` `z = -4.37`, `p < 0.0001`; `KXMLBHIT`: `air_density_kgm3` `p = 0.0021`, `attack_angle_eb` `p = 0.0194`), cutting 5-fold OOF Dev LogLoss by `-23.5 bps` (`KXMLBHR`) and `-13.4 bps` (`KXMLBTB`).
  2. However, pre-game closing spreads are razor-tight (`1.0c–2.0c` Locked Test) and the closing midpoint beats `Batter_Phys_KB` by `+33.3` to `+56.1 bps`, causing `Edge6c_Spr6c` pre-game taker execution to lose `-15.10%` (`KXMLBHR`), `-5.93%` (`KXMLBTB`), and `-4.01%` (`KXMLBHIT`).
- **Decision:** Retain `mlbr::compute_air_density()`, `mlbr::fetch_ballpark_weather()`, and `mlbr::batter_swing_intent_features()` as canonical feature tools, prohibit pre-game batter-prop taker execution across `KXMLBHR`/`KXMLBTB`/`KXMLBHIT`, and focus live execution engineering exclusively on **in-game live `KXMLBKS` (`ADR-045`)**.

## ADR-047: 2026 ABS Challenge Regime Confirmation & Rejection of Live Transfer to `KXMLBHA`/`KXMLBERA`/`KXMLBF5TOTAL` (`EXP-049`)
- **Date:** 2026-12-04
- **Status:** Accepted Governance Decision (`EXP-049` Verdict: **`REJECTED`** on live trading transfer; **`CONFIRMED`** on ABS strike-zone physics)
- **Context:** Tested KB `arxiv_2609_03786` 0.25-ft strike-zone boundary compression across 2025 vs. 2026 MLB Statcast (`N = 257,424` boundary pitches) and audited live hook-survival transfer (`mlbr::fit_live_hook_survival()` + `mlbr::live_count_prop_prob()`) to `KXMLBHA` (Hits Allowed), `KXMLBERA` (Earned Runs Allowed), and `KXMLBF5TOTAL` (First 5 Innings Total Runs).
- **Evidence:**
  1. **ABS Regime (`AC1 = TRUE`):** 2026 ABS Challenge compressed `0-2` boundary bias from `-19.7 pp` to `-15.0 pp` (`+4.64 pp`, `z = +4.80`, `p = 1.56e-6`), improved geometric boundary accuracy from `78.0%` to `79.1%` (`p = 6.95e-13`), and reduced catcher CSOE dispersion by `-8.8%`.
  2. **Live `KXMLBHA` & `KXMLBERA`:** Both late-season series have `32c–33c` median live spreads (`0` and `6` qualifying `T5_TightSpread_6c` trades) — uncrossable as taker strategies.
  3. **Live `KXMLBF5TOTAL`:** Real-time weather & ABS signals are highly significant (`air_density_kgm3` `z = -6.63`, `wind_out_mph` `z = +3.32`, `ump_csoe_eb` `z = +4.56`), but H2 Locked Test spreads tightened to `1.0c`, yielding breakeven/negative net taker ROI (`+0.08% [-4.39%, +4.67%]` at `+0c`, `-1.81% [-6.73%, +3.27%]` at `+1c`).
- **Decision:** Keep `mlbr::abs_zone_boundary_features()` and `mlbr::live_count_prop_prob()` in `pkg/mlbr` for causal feature engineering and run-distribution modeling, but **do not** deploy live taker capital to `KXMLBHA`, `KXMLBERA`, or `KXMLBF5TOTAL`. Concentrate live execution infrastructure exclusively on the confirmed **`KXMLBKS` (`EXP-047` / `ADR-045`)** taker alpha regime.

## ADR-048: Live KXMLBKS Causal Whiff-Rate Upgrade, Full-H2 Paper-Trader Replay & Read-Only Live Polling Daemon (`EXP-050`)
- **Date:** 2026-12-05 | **Status:** Accepted (`VALIDATED` — `AC1 = TRUE`, `AC2 = TRUE`, `AC3 = TRUE`)
- **Pre-Registration:** `specs/50_kalshi_2026_live_kprop_abs_stuff_upgrade_and_full_h2_replay.md`
- **Decision:**
  1. Explicitly ban `data/raw/mlbmeta/stuff_plus.parquet` and `command_plus.parquet` from 2026 PIT models (`season == 2026` full-season aggregates = lookahead leakage).
  2. Promote strictly causal (`d < t`, 2025-seeded) + live in-game Empirical-Bayes `whiff_post` (`z = +6.37, p < 2e-10`): on H2 Locked Test (`46,464` quotes, `1,158` games), `M2_Plus_CausalStuffCmd` improves LogLoss by `-0.00125` and lifts `T5 +1c` ROI from `+6.99%` to `+7.70%` (`+0.71 pp`, MaxDD `-18.52%`); `M3_Full_ABS_StuffCmd` achieves `-0.00131` LogLoss and `+7.74%` ROI (`AC1 = TRUE`), whereas `M1_Plus_ABS` alone does not improve over `M0` (`-0.34 pp`).
  3. Validate the full-H2 (`2026-07-01..2026-10-28`, `107` active days) `R/live_kprop_paper_trader.R` risk envelope (`0.02x` Kelly, `0.50%` cap, `25%` causal intraday max-daily-risk, exact order-level `kalshi_taker_fee()`): at `+1c` slippage, all 4 tiers (`T5_All` `+7.74% [+1.40%, +14.11%]`, `T5_NO_Only` `+9.57% [+2.98%, +15.66%]`, `T6_All` `+9.72% [+2.14%, +17.26%]`, `T6_NO_Only` `+10.28% [+1.99%, +18.67%]`) pass `AC2` with MaxDD `-9.40%` to `-19.13%`; `T5_NO_Only`, `T6_All`, and `T6_NO_Only` remain statistically positive even at `+2c` slippage.
  4. Operationalize the read-only live paper-trading polling daemon (`--mode live --dry-run --once --poll-sec --date --side`) in `R/live_kprop_paper_trader.R` with mocked-HTTP test coverage (`tests/test_live_kprop_paper_trader.R`: `49/49 PASS`), zero live-order endpoints, and strict `ADR-021` `out_dir` guardrails.

## ADR-049: Live Inning & Team-Total Market Rejection (`EXP-051`) & `pkg/mlbr` Release #7 Production Hardening
- **Date:** 2026-12-06 | **Status:** Accepted Governance Decision (`EXP-051`: `AC1` mixed — `KXMLBTEAMTOTAL` passes liquidity, `KXMLBINNINGTOTAL`/`KXMLBINNINGWIN` fail; `AC3 = REJECTED` on live taker transfer)
- **Pre-Registration:** `specs/51_kalshi_2026_live_inning_and_team_totals_audit.md`
- **Context:** Audited 58,330 untapped 2026 live run-scoring markets (`KXMLBINNINGTOTAL` 9,452; `KXMLBINNINGWIN` 15,012; `KXMLBTEAMTOTAL` 33,866; `14.9M` candlesticks) against `KXMLBKS` (`34,679` markets), and promoted `EXP-050`'s `whiff_post` upgrade + orderbook depth capping into `pkg/mlbr` Release #7 and `R/live_kprop_paper_trader.R`.
- **Evidence:**
  1. **Liquidity Gate (`AC1`):** `KXMLBINNINGTOTAL` (`17.0c` median spread, `17.4% <= 6c`, `167` med vol) and `KXMLBINNINGWIN` (`11.0c` median spread, `16.1% <= 6c`, `36` med vol) fail the taker liquidity gate (`Wide-Spread Illiquid`). `KXMLBTEAMTOTAL` passes (`4.0c` median spread, `63.8% <= 6c`, `1,888` med vol, `69.5M` total volume).
  2. **Live `KXMLBTEAMTOTAL` Transfer (`AC3`):** Across `80,249` H2 Locked Test live end-of-inning quotes (`1,142` games, `99.9969%` settlement match), the strictly causal NegBin remaining-runs model (`theta = 2.070`) trails the live Kalshi midpoint (`Delta LogLoss = +0.00077`) and fails to achieve a positive 95% game-cluster bootstrap CI in any taker tier (`T5_All +1c`: `-0.17% [-5.75%, +5.10%]`; `T5_NO_Only +1c`: `+2.04% [-5.97%, +9.61%]`; `T6_All +1c`: `+2.12% [-5.23%, +10.20%]`).
  3. **`pkg/mlbr` Release #7 & Ops Hardening:** Exported `whiff_post` support (`m_whiff = 40.0`) inside `mlbr::fit_live_hook_survival()` and added `mlbr::predict_live_hook_survival()` (`R CMD check` `0/0/0`), upgraded `R/live_kprop_paper_trader.R` with top-of-book depth capping (`yes_bid_size_fp` / `yes_ask_size_fp`, `76/76` tests PASS), and added read-only `systemd` timer templates (`ops/mlbr-live-kprop-paper.{service,timer}`).
- **Decision:** Prohibit live taker deployment on `KXMLBINNINGTOTAL`, `KXMLBINNINGWIN`, and `KXMLBTEAMTOTAL` (game/team run totals are semi-strong live-efficient). Concentrate live paper-trading operations exclusively on **`KXMLBKS` (`M2` with `whiff_post` + depth cap)**.


## ADR-050: Live `KXMLBKS` Lineup Pocket Signal (`next3_k_prior`), Rejection of Passive Maker Execution, & EOD Paper-Ledger Settlement (`EXP-052`)
- **Date:** 2026-12-06 | **Status:** Accepted Governance Decision (`EXP-052`: `next3_k_prior` calibration & `NO_Only` ROI **CONFIRMED**; Passive Maker `StrictCross` & `KXMLBTEAMTOTAL` Maker **REJECTED**)
- **Pre-Registration:** `specs/52_live_kprop_lineup_pocket_and_maker_adverse_selection.md`
- **Evidence:**
  1. **Upcoming 3-Batter Lineup Pocket (`next3_k_prior`):** Strictly causal 2025-seeded + 2026 `d < t` batter K-rate priors (`1,647` batters, `m = 100` PA) yield `next3_k_prior z = +3.87 (p = 0.00011)` on H1 Dev (`100.0%` exact next-3 coverage in Innings 3–5). On H2 Locked Test (`50,710` live `KXMLBKS` quotes, `1,158` games), `M4_Plus_Next3Pocket` cuts LogLoss by `-0.00131` (`0.43239 -> 0.43108`) and lifts `T5_NO_Only (+1c)` ROI by `+0.50 pp` (`+11.06% -> +11.56% [+6.13%, +16.74%]`), while `T5_All (+1c)` is flat (`+10.52% -> +10.44%`).
  2. **Passive Maker Adverse-Selection Audit (`AC2`):** Across 3-minute resting windows `(ts_q, ts_q + 180]`, every series exhibits `-4.5 pp` to `-16.6 pp` adverse selection on filled orders. `KXMLBTEAMTOTAL` Inn 4–6 OTM NO (`0.08 <= mid <= 0.45`) loses `-1.47% [-4.93%, +2.04%]` even at 0% maker fee (`-4.52 pp` adverse selection; wide `7–15c` loses `-0.96%` with `-11.72 pp` adverse selection). On `KXMLBKS` `T5_NO_Only`, conservative `StrictCross` falls to `9.36%` fill rate (`305` fills), `-13.74 pp` adverse selection, and `+6.44% [-6.83%, +18.71%]` (`FAIL`), dominated by active taker execution (`+11.56%` on `1,987` fills).
  3. **EOD Settlement Engine:** Shipped read-only `R/settle_live_paper_ledger.R` (`23/23` tests PASS) + `ops/mlbr-live-kprop-settle.{service,timer}` (`09:00 UTC` daily oneshot) with strict `ADR-021` `out_dir` guardrails.
- **Decision:** Keep **active taker execution (`T5_NO_Only`)** as the sole live `KXMLBKS` execution mode, permanently close `KXMLBTEAMTOTAL` for both taker and passive maker execution, and promote `next3_k_prior` into `pkg/mlbr` Release #8.


## ADR-051: Production Promotion of `M4` (`whiff_post + next3_k_prior`) in `pkg/mlbr` Release #8 & Stress-Calibrated Circuit Breakers (`EXP-053`)
- **Date:** 2026-12-06 | **Status:** Accepted (`VALIDATED` — `AC2 = 16/16 PASS`, `AC3 = CALIBRATED`; `AC1` platoon-split `M5` rejected in favor of unsplit `M4`)
- **Pre-Registration:** `specs/53_live_kprop_m4_full_h2_replay_platoon_and_stress.md`
- **Evidence:**
  1. **Platoon Ablation (`AC1`):** Unsplit `M4_Plus_Next3` (`next3_k_prior z = +8.06`, `Delta LogLoss = -0.00116` vs. `M2` on `N = 50,710` H2 quotes) beats L/R platoon-split `M5_Plus_PlatoonNext3` (`z = +7.79`, `Delta LogLoss = -0.00097`).
  2. **Full-H2 107-Day Production Replay (`AC2`):** All 16/16 `M2`/`M4` configurations at `+1c` and `+2c` slippage pass `AC2` (`95%` game-cluster CI `> 0%`). `M4` cuts MaxDD across every tier: `T5_NO_Only (+1c)` MaxDD improves from `-19.9%` to `-15.1%` (Calmar `12.5 -> 16.5`, `$34,884` end bankroll, `+12.5% [+5.88%, +19.5%]` ROI); `T6_NO_Only (+1c)` MaxDD improves from `-9.17%` to `-7.79%` (Calmar `20.5 -> 23.1`, `$28,006`, `+18.5% [+9.50%, +27.0%]` ROI). At `+2c` slippage, `M4 T5_NO_Only` remains `+11.33% [+4.76%, +17.89%]` and `T6_NO_Only` `+16.84% [+7.00%, +26.02%]`.
  3. **10,000-Path Block-Bootstrap Stress Test (`AC3`):** `M4 T5_NO_Only (+1c)` shows `P(Profit) = 99.94%`, P50 MaxDD `-11.3%`, P95 MaxDD `-20.6%`, P99 MaxDD `-26.0%`, `P(MaxDD <= -25%) = 1.43%`; `M4 T6_NO_Only (+1c)` shows `P(Profit) = 99.99%` and `P(MaxDD <= -25%) = 0.01%`.
- **Decision:** Lock unsplit `M4` (`whiff_post + next3_k_prior`) as the canonical production model in `pkg/mlbr` Release #8 (`lineup_pocket_k_features()`, `R CMD check` `0/0/0`) and `R/live_kprop_paper_trader.R` (`76/76` tests PASS), and deploy `R/report_paper_trading.R` (`8/8` tests PASS) with stress-calibrated `-12% WARN` / `-25% HALT` circuit breakers.


## ADR-052: Reject Static Prior-Season Tier-1/2 Traits & Monthly Expanding Refit on Live `KXMLBKS`; Ship `pkg/mlbr` Release #9 Batting-Order Pocket & Auto-Circuit-Breaker (`EXP-054`)

- **Date:** 2026-12-06
- **Status:** Accepted
- **Context:** After validating `M4` (`whiff_post` + `next3_k_prior`) across all `16/16` locked H2 execution gates (`EXP-053` / `ADR-051`), we pre-registered `EXP-054` (`SPEC-54`) on the identical `N = 50,710` H2 locked `KXMLBKS` quote universe (`1,158` games) to test: (1) whether strictly causal `2025` Tier-1/2 pitcher traits (`Stuff+`, `Location+`, `Seq+`, Count-Entropy, `Stamina`) add OOS lift (`AC1`), and (2) whether monthly expanding-window refits (`H1 -> Jul`, `H1+Jul -> Aug`, `H1+Jul-Aug -> Sep-Oct`) reduce within-season drift (`AC2`). Simultaneously, we hardened the live operational stack (`pkg/mlbr` Release #9).
- **Decision:**
  1. **Reject static prior-season Tier-1/2 traits (`AC1 = FAIL`):** Although `2025` `Stuff+` (`z = +9.59`), `Seq+` (`z = +4.06`), and `Stamina` (`z = +4.07`) are strongly significant in H1 (when current-season priors are noisy), they degrade locked H2 LogLoss by `+15.7` to `+20.2 bps` (`0.43123 -> 0.43280..0.43326`) and lower `T5_NO_Only (+1c)` ROI from `+12.50%` to `+10.76%..+11.24%` (MaxDD `-15.10% -> -17.03%..-18.72%`). Keep production `M4` free of stale prior-year aggregates; pursue real-time pitch-level neural representations (`PitchNet`, `EXP-055`) instead.
  2. **Keep static H1 `M4` cadence (`AC2 = FAIL`) and log September regime shift:** Monthly expanding refit marginally improves August LogLoss (`-1.66 bps`) and lifts `T6_NO_Only (+1c)` (`+18.55% -> +19.28%`, Calmar `23.10 -> 24.57`), but degrades `Sep–Oct` LogLoss (`+13.22 bps`, `Aug–Oct` combined `+4.97 bps`) and `T5_NO_Only (+1c)` (`+12.50% -> +12.34%`). Crucially, `M4` bias flips from `-1.13 pp` (Jul) / `-1.72 pp` (Aug) to `+1.34 pp` (Sep–Oct) as expanded rosters trigger earlier starter hooks (`LL 0.415 -> 0.464`).
  3. **Promote `pkg/mlbr` Release #9 & Daemon Circuit-Breaker:** Export `parse_mlb_live_feed_batting_order()`, add `batting_order_df` to `lineup_pocket_k_features()` (unlocking exact `next3_k_prior` at End of Inning 1), and wire `check_paper_circuit_breaker()` into `run_live_paper_daemon()` startup to auto-HALT on `-25%` drawdown breaches.
- **Consequences:** Production `M4` stays lean and unoverfit; live paper-trading now has both Inning-1 lineup-pocket coverage and automated drawdown protection; `EXP-055` (`PitchNet`) and multi-season September hook modeling are formally scoped as the next alpha-bearing upgrades.


## ADR-053: Promote `PitchNet` Causal Pitch-Sequence GRU (`pitchnet_v1_causal_gru`) as Tier-1 Neural Pitch Foundation Model & Python -> R Feature Bus (`EXP-055`)

- **Date:** 2026-12-06
- **Status:** Accepted
- **Context:** Following `EXP-054` (`ADR-052`), which proved that static prior-season (`2025`) `Stuff+`/`Seq+`/`Stamina` overfit H1 and degrade locked 2026 H2 `KXMLBKS` by `+15.7..+20.2 bps`, we built **`PitchNet`** (`python/pitchnet/`), a multi-task **Causal Pitch-Sequence GRU** (`132,211` params) trained on `3,350,739` Hawk-Eye Statcast pitches (`2020–2024`), validated on `791,245` (`2025`), and benchmarked strictly OOS on `818,836` (`2026`) pitches against a matched-feature 4-head `XGB_PitchBaseline` (`xgboost hist`), then wired into R `mlbr` via a versioned Parquet Feature Bus (`data/silver/feature_bus/pitchnet_live_2026.parquet`, `29,575` causal checkpoints, `99.97%` join coverage).
- **Decision:**
  1. **Promote `PitchNet` (`AC1 = DECISIVE PASS`):** On locked `2026` OOS (`818,836` pitches, `7.3s` inference), `PitchNet_CausalGRU` beats matched `XGB_PitchBaseline` on 4 of 5 tasks: `Swing` (`-63.7 bps`, AUC `0.86767 -> 0.87118`), `Whiff | Swing` (`-5.9 bps`, AUC `0.77582 -> 0.77734`), `CSW Composite` (`-17.9 bps`, AUC `0.79358 -> 0.79638`), and `Strikeout Pitch` (`-10.3 bps`, AUC `0.92565 -> 0.92886`).
  2. **Establish the Python -> R Interoperable Feature Bus (`data/silver/feature_bus/`):** Standardize strictly causal `(game_pk, pitcher_id, half_inning, inning)` Parquet contracts with automated `pytest` causality & schema verification (`tests/test_pitchnet.py`).
  3. **Hold Live `M4` Production Weights (`AC2 = FAIL` on strict `-5 bps` overall LogLoss gate):** Adding `PitchNet` live features to `M4` yields strong Stage-2 signal (`pn_whiff_post z = +6.64`, `pn_csw_post z = +3.28`) and lifts `T5_NO_Only (+1c)` ROI from `+12.50%` (`$34,884`, Calmar `16.48`) to **`+14.15%` (`$38,232`, Calmar `17.26`)** on `M4_PitchNet_Full` (and `T6_NO_Only +1c` from `+18.55%` to **`+19.20%`**, `$29,028`, on `M4_PitchNet_Live`), but unregularized collinearity leaves overall LogLoss slightly elevated (`+3.55 bps` Live, `+18.54 bps` Full). Defer live `M4` promotion to `EXP-056` regularized probability blending + September hook-regime modeling.
- **Consequences:** `mlbr` now has a verified, strictly causal, large-scale PyTorch pitch-sequence foundation model and cross-language Python -> R Feature Bus, setting up `EXP-056` to capture the `+1.65 pp` `T5` ROI lift with clean LogLoss calibration.

## ADR-054: Hold Production `M4` Live Weights, Document `PitchNet` H1->H2 Drift vs Trading Alpha, and Adopt Optional Pre-2026 Inning-Specific September Calibration (`EXP-056`)

- **Date:** 2026-12-06
- **Status:** Accepted
- **Context:** `EXP-056` (`SPEC-56`) tested two strictly causal upgrades on locked 2026 H2 `KXMLBKS` (`N = 50,710` quotes, `1,158` games; `Sep-Oct` slice `N = 15,199` quotes, `387` games) with exact 5-fold OOF Stage-1 parity: (Track A) H1 5-fold game-grouped OOF-tuned `PitchNet` + `M4` blends and orthogonalized residuals; and (Track B) pre-2026 (`2024-2025`, `N = 45,470` checkpoints) causal September roster-expansion hook-hazard and remaining-K shifts applied only to `2026-09+`.
- **Decision:**
  1. **Hold Production `M4_Base` (`AC1/AC2/AC3 = FAIL` on strict 95% CI LogLoss promotion gates):** On H1 OOF CV, `PitchNet` beats `M4_Base` by `-16.91 bps` (selecting `w = 0.85`), and on locked H2 `M4_PN_Blend_Prob` cuts unregularized LogLoss degradation by 37% (`+18.54 -> +11.62 bps`, CI `[-6.27, +30.18]`) while preserving `+13.9%` `T5_NO_Only (+1c)` ROI (`$37,235`, `+$2,351`) and `M4_PN_Orth` reaches Calmar `19.0` (`$38,076`, `-0.31 pp` bias). Because locked-H2 LogLoss remains slightly above `M4_Base`, we do not promote `PitchNet` into default live `M4` probability weights yet.
  2. **Record `M4_SepCal_Inning` as Cleanest Directional September Calibration:** `2024-2025` data proves expanded rosters raise starter hook log-odds by `+0.419` (`z = +8.03`, `1.52x`) and cut remaining BF by `-6.7%` (`z = -15.4`), while higher September K-per-BF partially offsets the BF drop so direct inning-specific remaining-K shifts (`Inning 4: -3.6%`, `Inning 5: -6.1%`) outperform raw BF propagation (`M4_SepCal_BFHook`). `M4_SepCal_Inning` improves Full H2 LogLoss (`-0.91 bps`), `Sep-Oct` LogLoss (`-3.04 bps`, CI `[-7.90, +1.96]`), `Sep-Oct` bias (`+1.34 -> +1.14 pp`), Full H2 `T5_NO_Only (+1c)` (`+12.50% -> +12.80%`, `+$946`, Calmar `16.48 -> 17.10`), and `Sep-Oct` T5 ROI (`+6.08% -> +7.14%`).
- **Consequences:** Production `M4` remains disciplined and unoverfit; `M4_SepCal_Inning` is available as an explicit opt-in calibration flag in `pkg/mlbr` Release #10; and `PitchNet` live single-game scoring (`python/pitchnet/score_live.py`) will be wired for real-time shadow/ensemble tracking.

## ADR-055: Full-Population Silver Materialization of `PitchNet` (`2020–2026`, `4.96M` Pitches) & 18th Native DuckDB View (`v_statcast_pitchnet`)

- **Date:** 2026-12-08
- **Status:** Accepted
- **Context:** `EXP-055` (`ADR-053`) exported `PitchNet` (`models/pitchnet_v1.pt`) Feature Bus checkpoints only for `2026` (`29,575` rows). Per `ADR-001` and `ADR-002` (Full-Population Materialization Mandate), validated Tier-1 neural pitch-sequence features must be materialized across the entire Hawk-Eye population (`2020–2026`) in ZSTD-compressed, key-sorted Silver Parquet and mounted via zero-copy DuckDB views for all downstream R and Python studies.
- **Decision:**
  1. **Codify Full-Population Materializer (`python/pitchnet/materialize_silver.py`):** Implement `--smoke` -> `--full` (`ADR-006`) season-by-season scoring with zero `pyarrow`/`pandas` shim dependency (pure DuckDB `COPY ... (FORMAT PARQUET, COMPRESSION ZSTD, ROW_GROUP_SIZE 100000)` sorted by `(pitcher, game_date, game_pk, at_bat_number, pitch_number)`).
  2. **Materialize Two Silver Datasets (`2020–2026`):**
     - `data/features/statcast_pitchnet/game_year=YYYY/part-0.parquet`: **`4,960,820` pitches** (`100.00%` unique composite Bronze keys `(game_pk, at_bat_number, pitch_number)`), exposing `pn_p_swing`, `pn_p_whiff_given_swing`, `pn_p_cs_given_take`, `pn_p_k`, `pn_p_csw`, `pn_p_whiff_all`, `pn_csw_surprise`, and `pn_whiff_surprise` (`CSW AUC` `0.7955–0.8028`, `Whiff|Swing AUC` `0.7709–0.7778` across all 7 seasons).
     - `data/silver/feature_bus/pitchnet_checkpoints/game_year=YYYY/part-0.parquet`: **`178,867` strictly causal Innings 1–5 checkpoints** across all 7 seasons (expanding `6.0x` from `2026`-only `29,575`).
  3. **Promote 18th Native DuckDB View (`v_statcast_pitchnet`):** Export `mlbr::lake_register_pitchnet()` in `pkg/mlbr/R/features.R` and auto-mount `v_statcast_pitchnet` (alias `statcast_pitchnet`) inside `mlbr::lake_duckdb()`.
- **Consequences:** Every R/Python study, workbook, and live shadow-tracking pipeline now has zero-copy, sub-50ms access to full-population `PitchNet` neural pitch-sequence features across `2020–2026` without re-running PyTorch inference.

## ADR-056: Promote 19th DuckDB View (`v_pitchnet_checkpoints`), Gold `PitchNet+` Leaderboards (`2020–2026`), & Causal Online CSW/Whiff Drift Recalibration (`EXP-057`)

- **Date:** 2026-12-08
- **Status:** Accepted (`EXP-057`: `AC1 = PASS` on YoY stability & OOS incremental lift; `AC2` `PASS` on LogLoss 95% CI `< 0` for both CSW & Whiff and `57.4%` Whiff bias reduction; CSW bias reduction `46.0%` vs `50%` pre-registered threshold)
- **Pre-Registration:** `specs/SPEC-57-pitchnet-plus-leaderboards-and-causal-csw-drift-recalibration.md`
- **Evidence (`4,960,820` Hawk-Eye pitches via `v_statcast_pitchnet`):**
  1. **Gold `PitchNet+` Leaderboards (`5,149` pitcher-seasons, `2020–2026`):** On strictly OOS `2025 -> 2026` qualified pitchers (`n = 345`, `>= 500` pitches), `pn_csw_plus` achieves YoY $r = 0.7816$ (vs raw `CSW%` `0.6184`) and `pn_whiff_plus` achieves YoY $r = 0.8750$ (vs raw `Whiff%` `0.7587`), adding highly significant incremental OOS predictive power over raw rates (`p = 1.20e-5` CSW, `p = 1.43e-6` Whiff). Residual `pn_exec_plus` retains `r = 0.5614` YoY stability.
  2. **Strictly Causal Online Logit-Intercept Recalibration ($N_0^* = 5{,}000$ pitches selected on `2025` Val):** On locked `2026` OOS (`818,836` pitches, `231` game dates, strictly `game_date < t`), cuts CSW LogLoss by **`-1.29 bps [-1.56, -1.02]`** (bias `-0.699 -> -0.378 pp`, `-46.0%`) and Whiff LogLoss by **`-4.00 bps [-4.59, -3.41]`** (bias `-0.920 -> -0.392 pp`, `-57.4%`).
  3. **19th Native DuckDB View & Ops Shadow Staging:** Exported `mlbr::lake_register_pitchnet_checkpoints()` mounting `v_pitchnet_checkpoints` (`178,867` causal checkpoints `2020–2026`) inside `mlbr::lake_duckdb()`, and enabled `--pitchnet-shadow` in `ops/mlbr-live-kprop-paper.service`.
- **Consequences:** `mlbr` now exposes 19 zero-copy DuckDB views, full `2020–2026` Gold neural pitcher leaderboards, and a validated 1-parameter causal online drift recalibrator for future `PitchNet` production upgrades.

## ADR-057: Symmetric Batter PitchNet+ Gold Leaderboards, Level 2 Marcel+PitchNet Promotion & Exported Online Recalibration API (`EXP-058`)
- **Date:** 2026-12-09
- **Status:** ACCEPTED
- **Context:** `EXP-057` (`ADR-056`) established high YoY stability for pitcher `PitchNet+` ratings (`r = 0.78–0.88`) and validated a causal daily online logit-intercept recalibrator (`N0 = 5,000`), but lacked (1) symmetric batter-side neural ratings, (2) proof that `PitchNet+` beats a tuned 3-year `Marcel` baseline out of sample at Level 2, and (3) a reusable `pkg/mlbr` API for the recalibrator.
- **Decision:**
  1. **Promote `mlbr::recalibrate_pitchnet_online()` and `mlbr::compute_pitchnet_daily_shifts()`** into `pkg/mlbr/R/pitchnet_recalibration.R` (with `19/19` causality/input-validation unit tests) and remove small-p truncation (`digits = NA`) in `pkg/mlbr/R/experiment_registry.R`.
  2. **Materialize Full-Population `2020–2026` Batter `PitchNet+` Gold Leaderboards** (`data/gold/pitchnet_plus_batter_leaderboards_2020_2026.parquet`, `9,269` batter-seasons across all `4,960,820` pitches), separating batter contact/discipline skill (`bat_pn_whiff_avoid_plus` OOS YoY `r = 0.8383`, `bat_pn_csw_avoid_plus` `r = 0.7510`) from pitch difficulty faced (`bat_pq_faced_plus` `r = 0.4461`).
  3. **Adopt `Marcel + PitchNet+` as the Level 2 Pitcher `K%` / `CSW%` / `Whiff%` and Batter `Whiff%` Projection Standard:** On locked `2026` OOS (`2021–2024` train, `2025` val $N_0$ tuning), `M1_Marcel_Plus_PitchNet` beats `M0_Marcel` with 95% paired bootstrap `CI < 0` on 4 of 6 targets (`Pitcher K% -5.32%` RMSE / `R² 0.402 → 0.464`, `Pitcher Whiff% -4.64%`, `Pitcher CSW% -3.55%`, `Batter Whiff% -2.13%`) with zero significant regressions (`Batter K% -1.23%` neutral, `Batter CSW% +1.10%` neutral).
- **Consequences:** Level 2 projections and downstream Level 4/5 matchup models now have symmetric, full-population `2020–2026` neural pitcher AND batter ratings in `data/gold/`, plus a unit-tested causal recalibration primitive in `pkg/mlbr`.

## ADR-058: PitchNet × Bat-Tracking Biomechanics Integration, ABS-Era Catcher Framing Rejection & 30-Check Lake Proof Suite (`EXP-059`)
- **Date:** 2026-12-09
- **Status:** ACCEPTED
- **Context:** `EXP-058` (`ADR-057`) showed strong pitcher Level 2 lift from `PitchNet+` but modest batter `K%` and neutral batter `CSW%` gains, motivating a full-population decomposition of the two omitted physical layers: batter swing kinematics (`v_statcast_biomechanics`) and catcher framing (`csaa_pitch`).
- **Decision:**
  1. **Promote Batter Swing Mechanics × `PitchNet+` Gold Profiles (`2023–2026`):** Materialize `data/gold/pitchnet_biomechanics_batter_profiles_2023_2026.parquet` (`2,554` batter-seasons across `1,123,823` tracked swings). Swing kinematics explain `-168.77 bps` (`[-178.32, -157.11]`) of locked `2026` OOS Whiff-given-Swing LogLoss (`47.05 pp` surface gradient), and strictly lagged `2025` `avg_bat_speed + avg_swing_length + avg_attack_angle` adds **`p = 3.15e-6`** (`R² 0.6614 → 0.6885`) incremental OOS lift for `2026` Batter `K%` on top of `PitchNet+`.
  2. **Reject Pre-ABS (`2020–2024`) Catcher Framing Weights for `2026+` Production:** Across `2,258,841` taken pitches using strictly causal `catcher_csaa_prior` (`d < t`, $N_0 = 1,000$; never raw pitch-level `csaa_pitch`), the framing logit slope collapsed `-37.5%` under `2026` ABS (`15.00` in 2025 / `18.65` in 2020–2024 → `9.38` in 2026, `z = 7.46`), causing pre-ABS framing weights to degrade/stall `2026` OOS LogLoss (`+0.22 bps` vs intercept, `+1.60 bps` vs raw). Any 2027+ framing feature must be fit strictly inside the ABS era.
  3. **Upgrade `mlbr::proof_lake()` to `30/30` Checks:** Add Gold `PitchNet+` Pitcher and Batter leaderboard schema completeness invariants to `pkg/mlbr/R/proof.R` and replace the hardcoded lake fallback in `R/proof_lake.R` with `mlbr::default_lake()`.
- **Consequences:** Batter Level 2 `K%` projections now have a validated Gold biomechanics × `PitchNet+` feature table (`+2.71 pp R²` OOS), pre-ABS framing leakage/over-extrapolation is formally blocked, and `proof_lake.R` enforces Gold `PitchNet+` schema integrity on every verification run.

## ADR-059: Unified Multi-Modal Level 2 Projection Standard (Marcel + Age + PitchNet+ + Biomechanics + Tunneling) & 2027 Pre-Season Gold Tables (`EXP-060`)
- **Date:** 2026-12-09
- **Status:** ACCEPTED
- **Context:** `EXP-057`, `EXP-058`, and `EXP-059` validated neural pitch physics (`PitchNet+`), Hawk-Eye biomechanics, and pitch tunneling separately, but `mlbr` lacked a unified multi-modal Level 2 architecture combining all four signal families with L2 regularization, convex stacking, and production `2027` pre-season projections.
- **Decision:**
  1. **Promote `M3_Convex_Ensemble` (`w * M1_Marcel_PitchNet + (1 - w) * M2_Unified_Ridge`) as the Level 2 Production Projection Standard:** Fusing expanded-grid `Marcel` + `Age` + `PitchNet+` + `Biomechanics` + `Tunneling` beats `M0_Marcel_Expanded` on locked `2026` OOS across **all 6 targets** (`5/6` passing 95% paired bootstrap `CI < 0`, zero regressions): Pitcher `K%` (`M2 -8.05%` / `M3 -7.08%`, `R² 0.405 → 0.497`), Pitcher `CSW%` (`M2 -5.44%` / `M3 -5.32%`), Pitcher `Whiff%` (`M2 -5.98%` / `M3 -5.96%`), Batter `K%` (`M3 -3.57%`, flipping from neutral in `EXP-058` to `CI < 0`), Batter `Whiff%` (`M3 -3.63%`), and Batter `CSW%` (`M3 -2.55%`, `p = 0.0305`).
  2. **Materialize Production `2027` Pre-Season Gold Projection Tables:** `data/gold/projections_2027_pitchers_unified.parquet` (`498` qualified pitchers) and `data/gold/projections_2027_batters_unified.parquet` (`461` qualified batters).
  3. **Harden `proof_completeness()` Gold Checks (`exact = TRUE`):** Missing Gold files in `pkg/mlbr/R/proof.R` now fail explicitly with `"File not found"` instead of silently substituting `fs[1]`.
- **Consequences:** Downstream Level 3–5 models (BaseRuns, Monte Carlo game simulator, and 2027 Kalshi K-prop priors) now inherit unified, full-population `2027` pre-season pitcher and batter projections validated out of sample across all four Silver/Bronze signal families.

## ADR-060: Multi-Season Causal Moneyline Spine & Rolling-Origin GLM Baseline (`EXP-061`)
- **Date:** 2026-12-09
- **Status:** ACCEPTED
- **Context:** The production full-game moneyline (`models/14` `p_m6_ml`, `models/39` `G2_Refit2425`) trains on two seasons (`n = 4,859`) with 4–6 features, and `EXP-039` was `REJECTED` against real 2026 Kalshi prices (`AC2 = +2.53 bps`, `p = 0.386`). `EXP-036` put the single-season MDE at `12.5–13.4 bps`, so most 2–5 bps claims were unverifiable, while `v_retrosheet_games` exposes `205,264` games (1900–2025) with complete lineups/SP/ump/weather for 1908+. `models/35` already demonstrated a multi-season causal totals spine.
- **Decision:**
  1. **Materialize a Silver game spine** (`R/materialize_game_spine_history.R` → `data/features/game_spine_history/`): `42,197` regular-season games (2008–2025, `42,197` after dropping 1 tie) with a strictly causal feature contract — prior-season team W%/Pythagorean/RS/RA, in-season EB team rates (`N0 = 20`, `d < t`), prior-season SP FIP (IP-shrunk, `K = 55`), park run factor, temperature/wind/day-night, and pre-game Elo (K=4, HFA=24). Regular-season filtering uses per-season `[min,max] game_date` from `v_mlbmeta_schedule` (`game_type='R'`), which excludes postseason by construction.
  2. **Adopt the rolling-origin GLM as the multi-season moneyline baseline:** pooled `2016–2025` OOS (`n = 22,763`) `Log-Loss = 0.67724`, `Brier = 0.24216`, `AUC = 0.5941`, accuracy `0.5718`, calibration slope `1.0000`, versus a constant home-rate baseline `0.69110` (`-138.63 bps`, 95% bootstrap CI `[-160.33, -117.49]`, MDE `30.54 bps`).
  3. **Record XGBoost as a negative result:** on identical features it scores `0.6795` (AUC `0.5870`, cal slope `0.93`; `0.6792–0.6795` across stochastic runs), worse than the linear model — evidence the signal is approximately linear at this feature set; do not tune nonlinear models to force a win.
  4. **Do not claim market or M3 superiority:** on the locked `2025` fold the GLM scores `0.68020` (AUC `0.5738`, calibration slope `0.847`) versus incumbent M3 `0.67860` (AUC `0.5787`); the `16 bps` gap is within the single-season MDE (`~92 bps`), so `H3` is `NOT SUPPORTED`. The contribution is a well-powered, well-calibrated multi-season baseline, not a market-beating model.
  5. **Mount the spine as a first-class view:** `pkg/mlbr::lake_register_game_spine()` registers `v_game_spine_history` (alias `game_spine_history`) on every `lake_duckdb()` connection (20 views total), with a unit test enforcing the tie-free `home_win ∈ {0,1}` target and the zero-history first-game invariant. Study/Lab 61 publish the result (`site/analyses/61_*`, `workbooks/lab61_*`).
- **Consequences:** `EXP-061` is the reusable training/evaluation substrate for the next moneyline round. Prioritized next features (all already available as Silver/Gold assets): causal in-season starter form, bullpen availability/quality, confirmed-lineup wOBA/platoon, rest/travel, and defense/framing; then extend the spine to 1990–2007 (postseason-safe via the same date bound) and rerun through `gate_promotion()` on a locked split.

## ADR-061: Causal In-Season Starter Form Promoted into the Moneyline Baseline (`EXP-062`)
- **Date:** 2026-12-10
- **Status:** ACCEPTED
- **Context:** `EXP-061`/`ADR-060` predicts the moneyline from **prior-season** starter FIP, so it cannot see a starter's recent results, rest, or cadence — all observable before first pitch. `EXP-061` left causal in-season starter form as the top-priority feature gap.
- **Decision:**
  1. **Materialize a Silver starter-form table** (`R/materialize_game_spine_form.R` → `data/features/game_spine_form/`, view `v_game_spine_form`): `42,197` regular-season games (2008–2025), 14 strictly causal columns — prior-5-start EB runs allowed (`(ΣRA + 3·4.5)/(n + 3)`), season-to-date runs per start (`(ΣRA + 4·4.5)/(starts + 4)`), days of rest (clipped `[1,15]`), prior-start count, plus negative-control bullpen-load and team-rest features. Built from `v_retrosheet_plays`; team assignment uses `FLD_TEAM_ID` (the fielding team is always the pitching team), never inferred from `home_sp`/`away_sp`.
  2. **Promote `base + starter form` (41 features) as the moneyline baseline:** pooled `2016–2025` OOS (`n = 22,763`) Log-Loss `0.67724 → 0.67626` (`-9.80` bps, 95% paired-bootstrap CI `[-17.00, -2.77]`), AUC `0.5941 → 0.5972`, calibration slope `1.0000 → 0.9806` (inside the pre-registered `[0.90, 1.10]` band).
  3. **Reject bullpen load and team rest:** bullpen `+0.59` bps `[-0.33, +1.45]` and team rest `+0.98` bps `[-0.04, +1.99]` are null, and adding them to starter form degrades the model (`-9.16` and `-8.29` bps vs `-9.80`). They are documented negative results, not promoted.
  4. **State the boundary honestly:** the `9.80` bps point estimate is marginally below the `10.21` bps MDE (the CI carries the claim); the gain is not uniform (2017/2023/2025 regress), and the locked `2025` fold (`LL 0.68083`) does **not** beat the `EXP-061` baseline (`0.68020`) or M3 (`0.67860`). No M3 or market claim.
  5. **First-class view + tests + parity:** `pkg/mlbr::lake_register_game_spine_form()` registers `v_game_spine_form` on every `lake_duckdb()` connection (21 views total), guarded by a unit test for one-row-per-game, non-negative form, rest bounds, and 1:1 alignment with the spine. Study 62 / Lab 62 publish the result.
- **Consequences:** The moneyline baseline now includes a causal in-season pitching update. The reusable ablation harness (one feature family at a time, paired bootstrap on the same 22,763 games, keep only if the CI excludes zero and the parsimonious model is not degraded) governs the next round: lineup wOBA/platoon, catcher framing/defense, and travel/rest. Real bullpen availability needs role data, not a three-day usage count.

## ADR-062: Confirmed-Lineup wOBA Promoted into the Moneyline Baseline (`EXP-063`)
- **Date:** 2026-12-10
- **Status:** ACCEPTED
- **Context:** `EXP-061`/`EXP-062` model team offense with results-based rates (prior-season runs, in-season EB team rates). Those aggregate bench and pitchers and lag roster changes, so they cannot see *who is actually playing today*. The confirmed starting nine is known before first pitch.
- **Decision:**
  1. **Materialize a Silver lineup table** (`R/materialize_game_spine_lineup.R` → `data/features/game_spine_lineup/`, view `v_game_spine_lineup`): `42,197` regular-season games (2008–2025). For each game, the mean prior-season empirical-Bayes wOBA of the nine confirmed starters, the share holding the handedness edge over the opposing starter, and audited home−away diffs. Batters shrink toward the PA-weighted league mean with `K = 200` PA; pitchers batting (`fld_cd = 1`) shrink toward `0.160` with `K = 100`. Only the *starting* nine and only season `S-1` hitting data are used.
  2. **Promote `base + starter form + lineup wOBA` (43 features) as the moneyline baseline:** pooled `2016–2025` OOS (`n = 22,763`) Log-Loss `0.67626 → 0.67574` (`-5.20` bps, 95% paired-bootstrap CI `[-9.75, -0.51]`), AUC `0.5972 → 0.5988`, calibration slope `0.9806 → 0.9908` — a rare case where a feature improves calibration as well as Log-Loss.
  3. **Reject platoon share:** `+0.71` bps `[-1.89, +3.15]` is null, and adding it to lineup wOBA makes the full model non-significant (`-4.72` bps, CI `[-10.25, +0.85]`). Recorded as a negative result.
  4. **State the boundary honestly:** the `5.20` bps point estimate is below the `6.66` bps MDE (the CI carries the claim); 7/10 seasons improve but 2019/2023/2025 regress; the locked `2025` fold (`LL 0.68127`) does **not** beat the `EXP-062` baseline (`0.68083`) or M3 (`0.67860`). No M3 or market claim.
  5. **First-class view + test + parity:** `pkg/mlbr::lake_register_game_spine_lineup()` registers `v_game_spine_lineup` on every `lake_duckdb()` connection (22 views total), guarded by a unit test for one-row-per-game, non-null/sane wOBA, platoon-share bounds, 1:1 alignment with the spine, and the exact diff identity. Study 63 / Lab 63 publish the result.
- **Consequences:** The moneyline baseline now includes pre-game offensive composition. The family-ablation harness now covers both pitching form and lineup quality. Platoon needs batter-vs-pitcher granularity to earn its keep. Next candidates: catcher framing/defense, travel/rest, and real bullpen availability.

## ADR-063: Split Platoon & Relative Lineup Rejected; 43-Feature Baseline Stands (`EXP-064`)
- **Date:** 2026-12-10
- **Status:** ACCEPTED (experiment REJECTED; decision accepted)
- **Context:** `EXP-063` rejected lineup platoon share. `AUD-064` (Claude) then screened 297 transforms/interactions of existing features (0 pass, "gains must come from new information"). `EXP-064` tested genuinely new split-level information: each confirmed starter's prior-season wOBA vs the opposing starter's hand, from Retrosheet play-by-play, shrunk toward overall prior wOBA (`K = 100` split PA), plus causal relative-lineup-strength contrasts.
- **Decision:**
  1. **Materialize and retain a Silver splits table** (`R/materialize_game_spine_splits.R` → `data/features/game_spine_splits/`, view `v_game_spine_splits`): `42,197` games, split-delta and relative-lineup columns, 100% game coverage, 90.6% slot split-PA coverage. Retained as a documented negative result (EXP-062 bullpen precedent), unit-tested (1:1 spine alignment, delta identity vs EXP-063 overall).
  2. **Reject split platoon:** split-delta `-0.05` bps, 95% CI `[-1.00, +0.92]` — a tightly estimated zero (MDE only `1.42` bps because the features barely move predictions). Split-level is the identical fit (max prediction diff 3e-15) since overall lineup wOBA is already in the baseline.
  3. **Reject relative lineup strength:** `+1.00` bps `[-0.99, +3.06]`, null with a worse point estimate.
  4. **Baseline unchanged:** the 43-feature EXP-063 GLM (pooled LL `0.67574`, AUC `0.5988`, cal `0.9908`) remains champion. Locked 2025 does not improve (`0.68141` vs `0.68127` baseline vs `0.67860` M3). No M3/market claim.
  5. **Add per-player leakage recomputation tests** for EXP-062 form (`form_ra5` rebuilt from prior regular-season starts) and EXP-063 lineup wOBA (one game's nine batters recomputed from season S−1 FanGraphs), guarding the promoted features against refactor drift.
  6. **Defer spine extension (1990–2007) to a scoped candidate (`EXP-065`):** feasibility probed — plays span 1900+, lineups/FanGraphs cover the 1990s; the sole blocker is pre-2008 regular-season bounds (`v_mlbmeta_schedule` starts 2008, inner-joined in the spine materializer). Requires a defensible bounds source + Elo burn-in + rebuild identity check; not attempted against the frozen EXP-061 asset.
- **Consequences:** Handedness granularity beyond overall lineup wOBA is a closed question at game level (share EXP-063, splits EXP-064, reshapes AUD-064 all null). Next information families: catcher framing/defense, real bullpen availability, travel/rest, and the `EXP-065` spine extension to tighten power.

## ADR-064: Arsenal-Modulated Hierarchical Next-Pitch Markov Chain, Henderson MME REML Solver & AIPW 2-Strike Policy (`EXP-065`)
- **Date:** 2026-12-10
- **Status:** ACCEPTED
- **Context:** `EXP-021` quantified descriptive pitch transitions and Shannon entropy, while `PitchNet v1` (`EXP-055`) conditioned on pitches already thrown; `mlbr` lacked a generative next-pitch transition predictor, an ABI-resilient crossed random-effects variance decomposition solver (`lme4` segfaulted on host `Matrix 1.7.6` ABI mismatch), and formal counterfactual pitch-mix policy evaluation.
- **Decision:**
  1. **Promote `mlbr::mlbr_pitch_markov_fit()` (`c("mlbr_pitch_markov", "mlbr_model")`) as the Canonical Next-Pitch Markov Engine:** Modulates league `(platoon, count, prev_pitch)` lifts by each pitcher's empirical-Bayes arsenal support across 10 canonical pitch classes (`FF, SI, FC, SL, ST, CU, KC, CH, FS, OTHER`), preventing phantom mass on unthrown pitches while handling rookies cleanly. On locked `2026` OOS (`n = 714,115` pitches, HPs locked on `2025`), `M4` achieves `1.6579` multi-class LogLoss (`40.4%` Top-1, `65.9%` Top-2), beating memoryless count-conditional `M3` (`1.7056`) by **`-477.4 bps`** (`95% CI [-500.8, -454.0]`, `P<0 = 1.0000`) and static pitcher arsenal `M2` (`1.7361`) by **`-782.8 bps`** (`P<0 = 1.0000`).
  2. **Export `mlbr::mlbr_crossed_re_fit()` (Sparse Henderson MME Harville-Schall REML):** Eliminates `lme4`/`TMB` `Matrix` C++ ABI fragility while decomposing `whiff|swing` and `called_strike|shadow_take` across `pitcher + batter + catcher + home_team` (`2024–2026`, `338k–375k` pitches/season). Independently confirms `EXP-059`'s 2026 ABS framing collapse: catcher shadow-take ICC fell **`-76.5%`** (`0.287%` in `2024` / `0.210%` in `2025` → `0.067%` in `2026`), while exporting empirical-Bayes posterior SEs (`exp065_lme4_posterior_se.parquet`, filtered strictly to `season == 2025` for locked `2026` simulation) for Tier 4 Monte Carlo epistemic uncertainty propagation.
  3. **Adopt Doubly-Robust AIPW Pitch-Mix Evaluation (`M4` Propensity + Cross-Season Outcome Models):** On locked `2026` two-strike pitches (`n = 213,021`), throwing a secondary pitch vs. fastball yields **`+4.77 pp`** whiff lift (`[+4.46, +5.10]`) and **`+0.374 RV/100`** pitcher run prevention (`[+0.140, +0.615]`), peaking at **`+0.757 RV/100`** (`[+0.289, +1.245]`) on `2-2` counts.
- **Consequences:** `mlbr` gains two first-class reusable S3 modeling engines in `pkg/mlbr`, a locked `2026` `1.6579` LogLoss benchmark for `PitchNet v2`'s neural next-pitch head (`EXP-067`), and empirical epistemic posterior SEs for `GameSimulator` (`EXP-066`).

## ADR-065: Unified Batting-Order & Bullpen Monte Carlo Game Engine (`mlbr_simulate_slate`) & Locked 2026 Multi-Market Validation (`EXP-066`)
- **Date:** 2026-12-10
- **Status:** ACCEPTED
- **Context:** Legacy Level 4 simulation (`EXP-009`) relied on a static 24-base-out analytical Markov solver with prior-year team averages and could not coherently price 9-man batting orders, starter-to-bullpen hook transitions, epistemic uncertainty, or starter strikeout ladders.
- **Decision:**
  1. **Export `mlbr::mlbr_simulate_slate()` in `pkg/mlbr/R/game_simulator.R`:** Deterministic multi-game wrapper over `GameSimulator`. Because POSIX `fork()` (`mclapply`) can deadlock after DuckDB/Arrow C++ thread pools initialize, large-scale batch simulations use `parallel::makePSOCKcluster()` passing `mlbr::mlbr_simulate_slate` directly as `FUN` (zero `globalenv()` closure serialization).
  2. **Validate 5-Layer Unified Architecture Strictly OOS on Locked `2026` (`n = 2,429` Games, `4,858` Starts, `3.64M` Simulated Games):** Using strictly causal `2023–2025` priors, `season == 2025` `PitchNet+` and `EXP-065` posterior SEs, and `d < game_date` in-season EB updates, `A4_Full_EpistemicMC` beats `A0_TeamAvg_Static` decisively across all four markets: Full-Game ML HFA LogLoss `0.69406 → 0.68438` (`-99.5 bps` raw `ΔLL`, 95% CI `[-168.8, -38.0]`, `P<0 = 1.0000`), ML AUC `0.5396 → 0.5730`, Cal Slope `0.416 → 0.682`, F5 LL `0.70324 → 0.69100`, Totals RMSE `4.6269 → 4.5082`, and Starter Strikeouts `RMSE 2.5987 → 2.2575` (`-13.1%`, `dMSE = -1.6569`, `P<0 = 1.0000`) with **`Over 5.5 K ROC AUC = 0.7034`** (`LL = 0.58595`).
  3. **Honest Market Boundary:** Raw `A4` (`0.68438` full-season HFA LL; `0.67842` locked H2) does **not** beat dedicated multi-season Moneyline GLM `G2_v2` (`0.67674`) or Kalshi `2026` closing prices (`0.67174`) because PA-only simulation omits team defense/baserunning and carries `n_sims = 300` MC noise; its highest immediate production alpha is coherent multi-market pricing and Starter Strikeout props (`AUC 0.7034`).
- **Consequences:** `mlbr` now ships a unified, validated Level 2 → Level 4 Monte Carlo engine inside `pkg/mlbr` ready for daily slate pricing and `PitchNet v2` contact-quality integration (`EXP-067`).

## ADR-066: `PitchNet v2` 8-Head Multi-Task Run-Value + Generative Next-Pitch Neural Network & ONNX Export (`EXP-067`)
- **Date:** 2026-12-10
- **Status:** ACCEPTED
- **Context:** `PitchNet v1` (`EXP-055`) modeled only 4 K/CSW heads without contact-quality/power targets, generative next-pitch prediction, lagged batter biomechanics conditioning, or cross-language ONNX export.
- **Decision:**
  1. **Promote `PitchNetV2` (`python/pitchnet/model_v2.py`, `d_model = 128`, 2-layer Causal GRU, 30 numeric + 8 categorical inputs):** Trained strictly chronologically on `2020–2024` (`91,673` outing slices), validated on `2025` (`20,868` slices), and evaluated on locked `2026` (`714,073` pitches). Delivers strong locked `2026` performance across core and new heads: `swing` `0.8713` AUC, `whiff|swing` `0.7812` AUC (`0.45511` LL), `cs|take` `0.9897` AUC (`0.12369` LL), `k_pitch` `0.9284` AUC (`0.13027` LL), **`in_play|swing` `0.6965` AUC (`0.59568` LL)**, and **`hr|in_play` `0.6911` AUC (`0.17276` LL)**.
  2. **Zero-Shot Neural Next-Pitch Prediction Beats Career-Repertoire Markov on Within-Outing Transitions:** `PitchNet v2` Head 8 achieves **`1.4322` 10-class LogLoss (`0.7018` Brier, `41.00%` Top-1, `67.18%` Top-2)** across `693,278` locked `2026` within-outing transitions without using pitcher IDs (vs. `EXP-065` `M4` `1.6579` LL across all `714,115` pitches including pitch #1).
  3. **Document `xwOBA | in_play` Huber Head as Neutral (`R² = -0.0034`):** Huber loss optimizes the conditional median on right-skewed BIP `xwOBA` while raw launch-angle contact noise dominates; `v2.1` should replace Huber with discrete `{OUT, 1B, 2B, HR}` BIP softmax or MSE + batter pull-air/EV priors.
  4. **Adopt ONNX Interoperability Standard (`models/pitchnet_v2.onnx`, `957.1 KB`):** Verified `max |PyTorch - ONNXRuntime| = 7.63e-06` on dynamic `(batch, seq_len)` locked `2026` batches (`tests/test_pitchnet_v2.py`).
- **Consequences:** `mlbr` now has a portable, verified ONNX deep-learning pitch physics + contact/power + next-pitch engine ready for cross-language production inference.

## ADR-067: `PitchNet v2.1` Discrete 4-Class BIP Softmax & Native C99 `GameSimulator v2` (`EXP-068`)
- **Date:** 2026-12-10
- **Status:** ACCEPTED
- **Context:** `EXP-067` (`PitchNet v2.0`) showed neutral `xwOBA | BIP` (`R² = -0.0034`) under Huber loss, while `EXP-066`'s pure-R `GameSimulator` took `250.4s` for `n_sims = 300` across `2,429` games and lacked TTO starter fatigue and defensive BABIP hooks.
- **Decision:**
  1. **Promote `PitchNet v2.1` (`python/pitchnet/model_v21.py`, `models/pitchnet_v21.onnx`, `992.1 KB`, `6.68e-06` ORT parity):** Replacing Huber regression with a 4-Class Discrete BIP Softmax (`{OUT, 1B, XBH, HR}`) + strictly lagged batter `ev_prior` and `hardhit_prior` flips locked-`2026` `E[wOBA | BIP]` `R²` from `-0.0034 → +0.0312` (`RMSE 0.38173 → 0.37510`), lifts `P(HR | in_play)` AUC `0.6911 → 0.7173` (`-34.5 bps` LL), lifts `P(in_play | swing)` AUC `0.6965 → 0.6998`, and cuts `next_pitch_10class` LL `1.43220 → 1.41823` (`41.54%` Top-1, `67.95%` Top-2).
  2. **Promote Native C99 `GameSimulator` Engine (`pkg/mlbr/src/game_sim.c`):** Compiles cleanly under `-Wall -pedantic` with zero external C++ dependencies, delivering **`135,509` games/sec** (`9.72M` games in `71.7s`, `~46×` net throughput gain), lifting `SP K RMSE` to **`2.2540`** (`Over 5.5 K AUC = 0.7053`), and improving Moneyline calibration slope (`0.712 → 0.730`) with `tto_fatigue = TRUE`.
  3. **Hold Raw Team Defensive BABIP (`C3`):** Raw team BABIP lifted ML AUC (`0.5739 → 0.5770`) but double-counted pitcher BABIP and widened dispersion (`cal_slope 0.730 → 0.642`, `+8.0 bps` LL, neutral). Reserve `home_def_factor`/`away_def_factor` for orthogonal OAA/DRS residuals.
- **Consequences:** `mlbr` now combines a `46×` faster native C99 Monte Carlo simulator with a verified ONNX `PitchNet v2.1` engine delivering positive BIP run-value skill and `0.7173` HR|BIP AUC.

### ADR-068: PitchNet v2.1 Gold Leaderboards, Orthogonal Statcast OAA Defense & Bottom-Up/Top-Down Hybrid Stacking (`EXP-069`)
- **Date:** 2026-12-10
- **Status:** Accepted
- **Context:** After materializing `v_statcast_pitchnet_v21` (`4,531,440` Hawk-Eye pitches `2020–2026`), `mlbr` needed to (a) test whether `PitchNet v2.1` contact-quality and sequencing predictions improve strictly causal Level 2 next-season projections, (b) resolve the raw team BABIP double-counting trap (`C3`, `+8.0 bps` ML LL regression in `ADR-067`), and (c) test combining bottom-up C99 Monte Carlo simulation with top-down macro team strength on locked `2026`.
- **Decision:**
  1. Promote Gold `data/gold/pitchnet_v21_pitcher_leaderboards_2020_2026.parquet` (`5,974` pitcher-seasons) and `data/gold/pitchnet_v21_batter_leaderboards_2020_2026.parquet` (`4,965` batter-seasons) for Level 2 player projections: locked `2025 → 2026` OOS Pitcher `HR_rate` RMSE drops `-3.13%` ($R^2$ `0.1024 → 0.1577`), Pitcher `wOBA_on_BIP` $R^2$ flips `-0.0026 → +0.0521` (`-2.76%` RMSE), Batter `HR_rate` RMSE drops `-1.66%` ($R^2$ `0.3434 → 0.3650`), and Pitcher Sequencing Entropy exhibits `r = 0.8858` YoY stability.
  2. Replace raw team BABIP defense with catch-probability-conditioned **Orthogonal Statcast OAA Defense (`D2`)** from `v_fangraphs_fielder` (`def_factor = clip(1 - 0.0008 * 0.55 * OAA, 0.96, 1.04)`), which improves locked `2026` ML HFA LogLoss by `-3.07 bps` (`0.68348 → 0.68317`, `ML AUC = 0.5760`, `cal_slope = 0.7276` with zero over-dispersion). Reject ad-hoc multiplicative `PitchNet v2.1` simulation tilts (`D1`, `+5.66 bps` ML LL); require trained OLS regression predictions for Level 2 → Level 4 ingestion.
  3. Adopt a zero-tuning **`50/50` to `65/35` logit blend** of Bottom-Up C99 `GameSimulator v2` (`D2`) + Top-Down Macro Elo/Run-Diff for Full-Game Moneyline pricing, cutting locked `2026` ML LogLoss to **`0.68146`** (`-17.10 bps` vs. standalone MC, `-25.93 bps` vs. Macro Elo, `P<0 = 0.980`; `65/35` hits `0.5766` AUC with `P<0 = 0.955` vs. MC).
  4. Retire dead pure-R `.sim_half_inning()` from `pkg/mlbr/R/game_simulator.R` (closing `EXP-068` audit MINOR #4).
- **Consequences:** `mlbr` now has a verified, full-population Silver → Gold `PitchNet v2.1` bridge, an orthogonal Statcast OAA defense engine, and a statistically validated bottom-up/top-down hybrid moneyline stack.

### ADR-069: Strictly Causal 2025-Fit Temperature Calibration, OLS PitchNet v2.1 Bridge & Pre-Game Kalshi KXMLBGAME NO-TRADE Gate (`EXP-070`)
- **Date:** 2026-12-11
- **Status:** Accepted
- **Context:** `EXP-069` revealed that bottom-up C99 `GameSimulator v2` was systematically over-confident (`cal_slope = 0.7276`), and that ad-hoc multiplicative `PitchNet v2.1` tilts (`D1`) degraded `cal_slope` to `0.703`. `EXP-070` simulated all `2,430` regular-season `2025` games (`4,000` sims/game) to fit strictly causal 2-parameter Logistic Temperature/Platt calibration and optimal hybrid stack weights, replaced `D1` with chronologically trained Level 2 OLS `PitchNet v2.1` predictions (`E2`/`E3`), and benchmarked locked `2026` outputs against `4,818` real-price Kalshi `KXMLBGAME` contracts (`2,276` Test).
- **Decision:**
  1. Promote strictly out-of-sample **Logistic Temperature Calibration** ($\hat{\beta}_{\text{temp}} = 0.7140$ for `D2`, $0.7384$ for `E2`, fit on `2025`, paired with multi-year HFA intercept `+0.138`): on locked `2026`, `E1_D2_OAA_TempCal25` improves ML LogLoss by `-9.08 bps` (`0.68317 → 0.68227`, `cal_slope = 1.0190`), `E3_OLS_PN21_OAA_Temp25` hits **`cal_slope = 0.9835`** and **`ECE = 0.0196`** (`-35%` ECE reduction), and `E4_Stack25_D2_Macro` reaches **`0.68201` ML LogLoss** (`-11.67 bps` vs `E0`).
  2. Replace ad-hoc multiplicative `PitchNet v2.1` simulation tilts (`D1`, `+5.66 bps`) with trained Level 2 OLS predictions (`E2`), cutting raw-HFA gap by `67%` (`+1.85 bps`) and achieving the lowest ECE (`0.0196`) when temperature-calibrated (`E3`).
  3. Uphold the strict **NO-TRADE** gate on pre-game Kalshi `KXMLBGAME` (`ADR-037`): real-price `2026` Test market mid LogLoss (`0.67206`) remains `~35 bps` sharper than standalone pre-game models (`0.67552–0.67642`, neutral incremental info `+0.55` to `+1.55 bps`, Maker `>= 3%` edge ROI `-3.67%` to `-5.14%`). Concentrate live execution strictly on **In-Game K-Props (`KXMLBKS`)**.
- **Consequences:** `mlbr` now delivers calibrated (`cal_slope ≈ 1.00`, `ECE = 0.0196`) bottom-up C99 Monte Carlo probabilities with zero leakage and an empirically enforced pre-game moneyline risk gate.

### ADR-070: Unified Live KXMLBKS Engine (`M4` + Silver `PitchNet v2.1` + C99 `GameSimulator v2` Priors) & `pkg/mlbr v0.2.1` (`EXP-071`)
- **Date:** 2026-12-11
- **Status:** Accepted
- **Context:** While `ADR-069` confirmed pre-game `KXMLBGAME` moneylines are a strict NO-TRADE market, `mlbr`'s validated live alpha resides in In-Game Starter Strikeout Props (`KXMLBKS`). `EXP-071` united our Silver `v_statcast_pitchnet_v21` live telemetry (BIP softmax `pn21_ewoba_bip`, sequencing entropy `pn21_next_entropy`, whiff/CSW/K) and native C99 `GameSimulator v2` pre-game K priors (`c99_mu_k`) with the canonical H1-trained `M4` hook-survival model (`R/live_kprop_research.R`), evaluated strictly out-of-sample on `50,710` locked H2 `2026` live Kalshi quotes (`1,158` games, `107` dates) and `2,070` pre-game Over 5.5 K Test contracts.
- **Decision:**
  1. Promote **`K5_Blend50_M4_Unified`** (`50% M4` + `50% (M4 + Silver PitchNet v2.1 + C99 c99_mu_k)`) as the new canonical live `KXMLBKS` pricing engine: locked H2 `2026` LogLoss drops **`-59.07 bps`** vs `M4` (`0.43121 → 0.42531`, **`P<0 = 1.000`**, `-263.14 bps` vs Kalshi live market mid `0.45162`), while `T5` NO-only `1c`-slippage paper replay climbs to **`+$26,716` Net PnL**, **`+16.81%` ROI** (up `+4.40 pp` vs `M4`'s `+12.41%`), and cuts Max Drawdown from `-14.93%` to **`-11.04%`** (`-8.09%` standalone on `K4`).
  2. Note positive pre-game incremental information (`-1.26 bps`, `P<0 = 0.864`) for standalone C99 `GameSimulator v2` Over 5.5 K (`0.6924` AUC) on `2,070` locked Test `KXMLBKS` contracts.
  3. Release `pkg/mlbr v0.2.1` exporting `mlbr_calibrate_sim_probs()` (`ADR-069`) with `40/40` `game-simulator` unit tests passing and `0/0/0` `R CMD check`.
- **Consequences:** `mlbr`'s full 5-tier architecture (Silver `PitchNet v2.1` ONNX + C99 `GameSimulator v2` + Live Hook Survival) now delivers a statistically unanimous (`P<0 = 1.000`) `-59.1 bps` live `KXMLBKS` LogLoss breakthrough and `+16.81%` 1c-slippage ROI.

### ADR-071: K5_Blend50_Frozen Production Promotion (`--unified-v21`), >3c Slippage Resilience & C99 Hardening (`EXP-072`)
- **Date:** 2026-12-11
- **Status:** Accepted
- **Context:** Before operationalizing `K5_Blend50_M4_Unified` (`ADR-070`) in `R/live_kprop_paper_trader.R`, `EXP-072` stress-tested it across `0c–3c` adverse slippage, strictly causal monthly expanding-window rolling refits (`Jul`/`Aug`/`Sep+`), and liquidity-capped volume filters (`min_vol_20m` $\in \{0, 10, 50, 100\}$) on all `50,710` locked H2 `2026` live `KXMLBKS` quotes. Simultaneously, an independent codebase quality review identified P0 C99 bounds-checking and simplex-clamping parity improvements in `pkg/mlbr/src/game_sim.c`.
- **Decision:**
  1. Promote **Frozen H1 `K5_Blend50_Frozen`** via `R/live_kprop_paper_trader.R --unified-v21` as the canonical live `KXMLBKS` production engine: survives `3c` adverse slippage with **`+15.54%` ROI** (`+$14,565`, `-9.96%` Max DD vs `M4` `+10.12%` / `-16.23%`), stays profitable in every H2 month (`Jul +22.44%`, `Aug +18.89%`, `Sep+ +10.96%`), and stays positive across all liquidity tiers (`>=10` `+15.41%`, `>=50` `+7.24%`, `>=100` `+4.30%`). Reject monthly rolling refits for execution (`-1.08 bps` LL gain but `-1.00 pp` lower `1c` ROI from `56` marginal orders).
  2. Harden `pkg/mlbr/src/game_sim.c` with full SEXP length guards, `log5_c()` `[1e-6, 0.999999]` clamping, and exact simplex-clamping parity with S7 `domain_s7.R` (`46/46` `game-simulator` tests PASS, `0/0/0` `R CMD check`).
- **Consequences:** `mlbr` now ships a stress-tested, production-wired `--unified-v21` live `KXMLBKS` runner and a memory-safe, S7-parity-verified C99 Monte Carlo engine.

### ADR-072: 2027 Pre-Season Win-Total & 12-Team Playoff Bracket Architecture (`EXP-073`)
- **Date:** 2026-12-12
- **Status:** Accepted
- **Context:** With `mlbr v0.2.2` hardening `C_sim_mlb_games`, `mlbr_calibrate_sim_probs()`, and pure-ONNX `PitchNet v2.1` live scoring, `EXP-073` united all five tiers of the platform (2024–2026 Marcel 5/4/3 rates + Gold `PitchNet v2.1` OLS Level 2 priors + orthogonal Statcast `OAA` defense + C99 `GameSimulator v2` + `2025`-fit Temperature Calibration) to forecast the full 2027 MLB season and 12-team postseason bracket.
- **Decision:**
  1. Adopt team-level seasonal logit talent shocks ($\sigma_{\text{team}} = 0.032$) alongside `2025`-fit Logistic Temperature Calibration (`hfa_logit = 0.138, beta_temp = 0.7140`) for full-season Monte Carlo simulation: validated on locked `2026` OOS standings (`30` teams, `2,429` games) at **RMSE = `7.06 W`**, **MAE = `5.72 W`**, **$R^2 = 0.625$**, **Spearman $\rho = 0.740$**, and **`76.7%`** empirical 80% PI coverage.
  2. Separate regular-season 5-man rotation (`SP1–SP5`) and postseason 3-man ace (`SP1–SP3`) C99 pairwise matchup matrices (`1.74M` PA-level games) feeding `10,000` full 162-game seasons + exact MLB 12-team postseason brackets (Bo3 WC $\rightarrow$ Bo5 DS $\rightarrow$ Bo7 LCS/WS), enforcing exact probability conservation (`sum(p_div) = 6`, `sum(p_playoffs) = 12`, `sum(p_ws) = 1`).
  3. Materialize Gold `data/gold/projections_2027_team_standings_playoffs.parquet` and `data/gold/exp073_2026_win_total_backtest.parquet` alongside 4-asset Dark Cyber figures (`fig_73_*`).
- **Consequences:** `mlbr` now provides an end-to-end, backtest-calibrated pre-season win-total and 12-team postseason bracket engine that refreshes all 30 MLB teams in ~65 seconds as 2027 rosters evolve.

### ADR-073: `mlbr v0.3.0` (`c99-v3.0`) Empirical 2021–2025 Retrosheet Baserunning, Optional In-Engine `home_hfa_mult` & `1e-12` C-vs-R CDF Parity
- **Date:** 2026-12-12
- **Status:** Accepted
- **Context:** The 2026-12-11 full-repository review flagged simplified deterministic baserunning, lack of an optional in-engine home-field advantage multiplier, and absence of a deterministic C-vs-R CDF parity check in `pkg/mlbr/src/game_sim.c` (`c99-v2.0`).
- **Decision:**
  1. Upgrade `pkg/mlbr/src/game_sim.c` to `c99-v3.0` (`mlbr v0.3.0`) with empirical 2021–2025 Retrosheet baserunning transitions (GIDP on 1B with `< 2` outs and out-dependent advancement probabilities on singles and doubles).
  2. Add optional in-engine `home_hfa_mult` to `SimConfig` (`pkg/mlbr/R/domain_s7.R`, `pkg/mlbr/R/game_simulator.R`), defaulting to `1.0` so post-hoc temperature calibration (`ADR-069`) remains backward-compatible and never double-counts HFA.
  3. Lock engine correctness with a `1e-12` C-vs-R CDF parity test in `pkg/mlbr/tests/testthat/test-game-simulator.R`.
- **Consequences:** `GameSimulator` now models realistic out-dependent baserunning and GIDP dynamics while preserving exact C-vs-R parity and explicit engine-version tracking (`c99-v3.0`).

### ADR-074: Marginal CSW Definition in Unified v2.1 K-Prop (`EXP-074`)
- **Date:** 2026-12-12
- **Status:** Accepted
- **Context:** `pn21_csw_post` in `R/live_kprop_paper_trader.R` previously summed two conditional heads (`pn21_p_cs + pn21_p_whiff`), where `pn21_p_whiff = P(whiff | swing)` and `pn21_p_cs = P(called_strike | take)`. That sum averaged `0.7635` rather than true marginal CSW (`0.2921`) and mismatched the `0.285` empirical-Bayes prior in `compute_sp_pn21_priors()`.
- **Decision:**
  1. Replace the conditional-head sum with the true swing-weighted marginal `p_swing * p_whiff + (1 - p_swing) * p_cs` (`PN21_CSW_SQL` and `pn21_inning_sql()`) in `R/live_kprop_paper_trader.R` training SQL, and require `pn21_csw_marginal_cum` in `clean_pn21_live()`.
  2. Enforce training-vs-live parity via `tests/test_unified_v21_csw.R` and `tests/test_score_live_v21.py` (real-outing Silver-vs-live marginal CSW tolerance `< 1e-4`).
  3. Record `EXP-074` (`models/74_exp074_csw_marginal_refit.R`) as a **correctness fix, not an edge**: across `50,710` locked 2026 H2 quotes (date-clustered bootstrap), marginal vs. legacy sum is statistically indistinguishable (`K5` frozen `+3.86 bps`, 95% CI `[-3.02, +11.25]`; rolling `+4.99 bps`, 95% CI `[-1.86, +12.23]`; `K5` `+1c` ROI `16.81% -> 15.37%` frozen, `15.82% -> 14.77%` rolling). Keep `models/71` and `models/72` on the legacy formula for historical reproducibility.
- **Consequences:** Production `--unified-v21` live K-prop training and inference now use a probabilistically consistent marginal CSW aligned with the `0.285` EB prior. Renaming the legacy `pn21_csw_cum` column in Silver is deferred to the next approved Silver rebuild.

### ADR-075: Quadratic Pitch-Count Hook Hazard (`I((pitches_so_far - 60)^2)`) Held Out of Production (`EXP-076`)
- **Date:** 2026-12-14
- **Status:** Accepted
- **Context:** `AUD-065` showed that `M4` models `pitches_so_far` linearly in the Stage 1a hook-hazard logit, whereas real managerial hook probability bends sharply upward past ~75–85 pitches. `EXP-076` (`models/76_exp076_hook_quadratic_gate.R`) tested `extra_terms = "I((pitches_so_far - 60)^2)"` across `M4`, `unified-v21` (`K4`), and the production `K5` (50/50) ensemble on `10,227` H2 checkpoints and `50,710` locked 2026 H2 `KXMLBKS` quotes (`107` dates, `2,150` pitcher-games) under a pre-registered 95% clustered-bootstrap LogLoss gate.
- **Decision:**
  1. **Do NOT promote** `I((pitches_so_far - 60)^2)` into `R/live_kprop_paper_trader.R` yet. Although Stage 1a hook LogLoss improved decisively (`-32.60 bps` frozen, 95% date CI `[-45.20, -20.54]`; `-31.79 bps` rolling, `p_improve = 1.000`) and `K5` improved in point estimate across every window and replay (`-2.31 bps` frozen, `-2.09 bps` rolling; `T5 NO_Only +1c` ROI `+13.98% -> +14.59%` frozen / `+13.82% -> +14.01%` rolling; `T6 NO_Only +1c` ROI `+21.76% -> +23.02%` frozen / `+21.94% -> +22.55%` rolling), the 95% clustered contract LogLoss CIs span zero (`[-6.35, +2.11]` date / `[-5.95, +1.59]` pitcher-game frozen; `[-6.14, +2.34]` date / `[-5.77, +1.74]` pitcher-game rolling).
  2. Keep `extra_terms` support in `mlbr::fit_live_hook_survival()` and re-evaluate `I((pitches_so_far - 60)^2)` once 2027 H1 live data roughly doubles sample power (single-half-season clustered MDE is `~6 bps`, larger than the `~2.2 bps` point effect).
- **Consequences:** Production `R/live_kprop_paper_trader.R` remains unchanged and strictly adheres to pre-registered clustered statistical gating (`AUD-065` unclustered `k_rem` significance caveat confirmed).


### ADR-076: `PECOTA-Bio` (`EXP-077`) — Hold Biomechanics Cliff Classifier Out of Production; Retain Hawk-Eye Bat-Speed Power Prior for `ISO`
- **Date:** 2026-12-15
- **Status:** Accepted
- **Context:** `EXP-077` (`specs/77_pecota_bio_aging_cliffs.md`, `models/77_pecota_bio_aging_cliffs.R`, Q-CRISP Study 74) tested whether strictly causal Hawk-Eye biomechanics (`v_statcast_biomechanics`: fastball velocity/extension/spin/arm-angle drift `2020–2026`; bat speed, swing length, squared-up/blast rates `2023–2026`) and `PitchNet v2.1` latent priors (`v_statcast_pitchnet_v21`) beat a Tango Marcel + chronological age curve baseline (`M0`) on locked `2026` OOS (`n = 523` pitchers, `n = 393` hitters; survivorship-controlled `LEFT JOIN` retaining `0`-BF/`0`-PA lost seasons; 4,000-rep player-clustered bootstrap).
- **Decision:**
  1. **Record Primary Pre-Registered Gate as `REJECTED` and Do NOT Replace Production Tier-2 Marcel/PECOTA Cliff Models Yet:** Although `M1` (Biomechanics) and `M3` (Full `PECOTA-Bio`) improved in point estimate on every primary continuous & cliff task (Pitcher `K-BB%` `M3` `-3.96 bps` [95% CI `-16.7, +8.6`], Pitcher `FIP_proxy` `M3` `-117 bps`, Pitcher Cliff AUC `0.586 -> 0.596`, Hitter `wOBA` `M1` `-6.10 bps` [95% CI `-14.6, +2.05`, `p = 0.928`], Hitter Cliff AUC `0.671 -> 0.681`), single-season clustered 95% CIs span zero because 1-season MDEs (`12–18 bps` RMSE; `99–240 bps` Cliff LogLoss) exceed the 12-month signal-to-noise ratio of acute injury/cliff events.
  2. **Do NOT Feed Pitcher-Trained `PitchNet v2.1` (`M2`) Into Hitter Aging/Cliff Models:** `M2` degraded Hitter `wOBA` RMSE (`+3.55 bps`) and Hitter Cliff LogLoss (`+74.3 bps`) on locked `2026` OOS because `PitchNet v2.1` is pitcher-sequence-centric rather than batter-swing-centric.
  3. **Promote Hawk-Eye Bat-Tracking (`bat_speed`, `blast_rate`, `swing_length`) as a Validated Secondary Power-Forecasting Feature (`ISO`):** Full `M3` cut locked `2026` OOS Hitter `ISO (t+1)` RMSE by `-22.8 bps` (`0.0410 -> 0.0387`, `-5.6%` relative, 95% CI `[-43.1, -2.56] bps`, `p_improve = 0.988`), clearing the 95% clustered gate.
  4. **Re-Gate on Multi-Season `2026 + 2027` Locked OOS:** Re-run `EXP-077` after the `2027` season when Hawk-Eye bat-tracking reaches 4 full seasons (`2023–2027`) and multi-season OOS halves clustered MDEs.
- **Consequences:** Tier-2 production projections remain cleanly gated on clustered OOS evidence, Hawk-Eye bat-speed/blast-rate features are validated for next-season power (`ISO`) projections, and Gold ZSTD artifacts (`data/processed/exp077_pecota_bio_*.parquet`) plus Study 74 / Lab 74 preserve full reproducibility.

### ADR-077: `PECOTA-Bio v2` (`EXP-078`) — Promote Competing-Risks `S2` Healthy Skill-Cliff Classifier (`M1_BioTraj`); Retain 3-Year Marcel `ISO` + Bat-Speed Bridge Pending 2027 OOS
- **Date:** 2026-12-15
- **Status:** Accepted
- **Context:** `EXP-077` (`ADR-076`) conflated acute workload/IL collapse (`S1`) and healthy skill decline (`S2`) into a single binary cliff (`AUC = 0.586`). `EXP-078` (`specs/78_pecota_bio_v2_competing_risks.md`, `models/78_pecota_bio_v2_competing_risks.R`, Study 75) decomposed season `t+1` into 3 mutually exclusive competing risks (`S0` Healthy Stable, `S1` Workload/IL Collapse `<= 50%` BF/PA, `S2` Healthy Skill Cliff `>= 1 SD` rate drop) and added strictly causal intra-season trajectory slopes (`v_ff_slope_30d`, `v_ff_last5_diff`, `arm_angle_slope_30d`, H2-vs-H1 `pitch_mix_jsd`, `bat_speed_p90`, `fast_swing_rate`, `bat_speed_slope_30d`) evaluated on locked `2026` OOS (`n = 523` pitchers, `n = 393` hitters; 4,000-rep player-clustered bootstrap).
- **Decision:**
  1. **Promote Competing-Risks Decomposition & Pure Biomechanical Trajectories (`M1_BioTraj`) for Pitcher Healthy Skill-Cliff Risk (`S2`):** Decoupling `S1` vs. `S2` immediately lifted baseline discrimination by `+10–14` AUC points, and `M1_BioTraj` decisively beat `M0` Marcel on locked `2026` OOS Pitcher `S2` Healthy Skill Cliff: **LogLoss `0.350 -> 0.339` (`-114.1 bps`, 95% CI `[-198.0, -36.5] bps`, `p_improve = 0.998`)** and **ROC-AUC `0.721 -> 0.755` (`+0.0341`, 95% CI `[+0.0138, +0.0566]`, `p_improve = 1.000`)**. Adding `PitchNet v2.1` (`M3_Full`) diluted `S2` (`0.345` LL, `0.736` AUC), so `M1_BioTraj` is the canonical Tier-2 skill-cliff model.
  2. **Do NOT Use Biomechanical Trajectories to Forecast Acute `S1` Workload/IL Collapse Yet:** `S1` remained statistically indistinguishable from `M0` (`+21.1 bps` pitchers, `-38.1 bps` hitters, both CIs spanning zero), confirming that acute catastrophic injuries remain dominated by stochastic trauma at a 12-month horizon.
  3. **Calibrate `EXP-077` `ISO` Finding Against 3-Year Marcel `ISO`:** Upgrading `M0_ISO` from 1-year `iso` (`0.0410`) to 3-year 5/4/3 `marcel_iso` (`0.0389`) absorbed ~67% of `EXP-077`'s gain; pure Hawk-Eye `M1_Bio_ISO` still reduced RMSE by `-7.50 bps` (`0.0389 -> 0.0381`, `p_improve = 0.822`), warranting re-gating on combined `2026 + 2027` OOS.
- **Consequences:** Tier-2 aging and downside-risk modeling now separates acute attrition (`S1`) from biomechanical skill erosion (`S2`), unlocking a validated (`p = 0.998 / 1.000`) 12-month early-warning signal for pitcher skill cliffs without overfitting acute injuries.

### ADR-078: `mlbr v0.4.0` (`c99-v4.0` / `EXP-079`) — Pitch-Count Accumulation, Non-Overlapping Quadratic Hook Hazard & Leverage-Tiered Bullpen Engine
- **Date:** 2026-12-16
- **Status:** Accepted
- **Context:** `c99-v3.0` (`ADR-073`) drew starter longevity (`hook_bf`) statically before the game, ignoring event-conditional pitch counts (`SO = 4.85`, `BB = 5.42`, `BIP = 3.35–3.44` pitches/PA), mid-game runs allowed, and leverage-tiered bullpen deployment. `EXP-079` (`specs/79_sim_v4_pitch_count_hook_engine.md`, `models/79_sim_v4_benchmark.R`, Study 76) implemented `c99-v4.0` in `pkg/mlbr/src/game_sim.c` with strictly causal `2021–2024` empirical fits and benchmarked `7.29M` simulated games across all `2,429` locked `2026` MLB regular-season games (`4,858` starter outings; 4,000-rep date-clustered bootstrap).
- **Decision:**
  1. **Ship `mlbr v0.4.0` (`c99-v4.0`) with Backward-Compatible `SimConfig(sim_mode = "pa_v3" | "pitch_hook_v4", leverage_bullpen = FALSE | TRUE)`:** Default remains `"pa_v3"` (`c99-v3.0`) so existing scripts and `ADR-069` calibrators remain 100% bit-for-bit reproducible; `"pitch_hook_v4"` activates `c99-v4.0` and exposes `away_sp_outs`, `home_sp_outs`, `away_sp_pitches`, and `home_sp_pitches` on `mlbr_sim_result`.
  2. **Enforce Non-Overlapping Conditional Hook Hazards (`finished_inn == 1` for EOI vs. `outs < 3` for Mid-Inning):** Fitting EOI strictly on finished half-innings eliminated mid-inning pull double-counting (Val `2025` EOI LogLoss `0.2316 -> 0.1788`, MeanPred `0.1133` vs. Actual `0.1160`) and calibrated simulated `2026` starter pitch counts to **`83.8` vs. `83.3` actual** with zero `2026` tuning.
  3. **Promote `c99-v4.0` (`VALIDATED`) for Starter Props (`K` & `Outs/IP`) & Game Simulation:** On locked `2026` OOS, `V4_Full` reduced **Starter Outs (IP) CRPS by `-262 bps`** (`2.40 -> 2.38`, 95% CI `[-343, -184]`, `p = 1.000`), `V4_PitchHook` reduced **Starter K CRPS by `-34.8 bps`** (`1.32 -> 1.31`, 95% CI `[-63.5, -5.9]`, `p = 0.990`), and Full-Game Win LogLoss remained statistically unchanged (`+3.7 bps`, 95% CI `[-8.1, +15.8]`).
  4. **Lock `1e-12` C-vs-R Parity & `0/0/0` `R CMD check`:** `C_eval_hook_hazard` parity is verified to `1e-12` in `test-game-simulator.R`.
- **Consequences:** `mlbr v0.4.0` unifies realistic pitch-count mechanics, quadratic hook dynamics, and leverage-tiered bullpen handoffs inside the C99 simulator at `~290,000` simulated games/second across 16 cores.


### ADR-079: `Sequencing Entropy+` & `Sequencing IQ+` (`EXP-080`) — Promote Arsenal-Normalized Sequencing Diagnostics & Battery Variance Decomposition
- **Date:** 2026-12-16
- **Status:** Accepted
- **Context:** `EXP-080` (`specs/80_sequencing_entropy_counterfactual.md`, `models/80_sequencing_entropy_plus.R`, Study 77) evaluated pitch-sequencing unpredictability (`Sequencing Entropy+`, normalized by count, active arsenal size, and role) and Empirical-Bayes counterfactual pitch-selection skill (`Sequencing IQ+`, $m = 15$ shrinkage restricted strictly to $\ge 5\%$ usage / $\ge 25$ pitch repertoires) across all `4,531,440` `2020–2026` Statcast pitches scored by `PitchNet v2.1`.
- **Decision:**
  1. **Promote `EXP-080` (`VALIDATED`) for Pitcher Run-Prevention Forecasting & Battery Diagnostics:** On locked `2026` OOS (`n_train = 1,398` pairs from `2021–2025`, `n_test = 318` locked `2026` pitchers, `4,000`-rep player-clustered bootstrap), adding `Sequencing Entropy+` and `Sequencing IQ+` to `M0` (`FIP_{t-1}` + `PitchNet v2.1` Expected RV) cut locked `2026` `FIP` RMSE by **`-98.9 bps`** (`0.9396 -> 0.9304`, 95% CI `[-208.6, +16.2] bps`, `p_boot = 0.9548`), clearing the pre-registered `>= 50 bps` & `p >= 0.95` gate. Secondary `K-BB%` improved directionally (`-48.1 bps`, `p = 0.788`).
  2. **Distinguish Dominance-Driven Predictability from Context-Aware Pitch Selection:** `Sequencing IQ+` carries a negative (favorable) FIP coefficient (`-0.0018`), whereas raw `Sequencing Entropy+` carries a positive FIP coefficient (`+0.0087`) because elite power arms throw dominant pitches predictably while lower-stuff pitch-to-contact arms scramble selection to survive. Both signals are highly reliable (Split-half Spearman-Brown = `0.956`, YoY `r = 0.558`).
  3. **Use `mlbr::mlbr_crossed_re_fit()` for Battery Variance Decomposition:** Crossed REML-EM over `2021–2025` multi-game batteries (`>= 3` games) decomposes sequencing variance into **33.0% Pitcher**, **15.8% Pitcher:Catcher Battery**, **0.43% Catcher alone**, and **50.7% Game Residual**, avoiding `lme4`/`Matrix` C++ ABI fragility.
- **Consequences:** Gold ZSTD leaderboards (`data/processed/exp080_sequencing_entropy_*.parquet`) and Study 77 / Lab 77 (`77/77` parity) are promoted into `mlbr`'s Tier-1/Tier-2 analytical stack.


### ADR-080: Live `KXMLBKS` Microstructure (`EXP-081`) — Falsify "Hot-Arm Overreaction"; Establish Symmetric Sticky-Quote Underreaction (`OR = 0.55x–0.58x`) & Preserve `ADR-075` 2026 H2 Freeze
- **Date:** 2026-12-16
- **Status:** Accepted
- **Context:** `EXP-081` (`specs/81_hot_arm_market_microstructure.md`, `models/81_hot_arm_market_microstructure.R`, Study 78) aligned `50,710` locked `2026 H2` Kalshi `KXMLBKS` 1-minute candle checkpoints (`35,520` consecutive-inning transitions across `107` game dates) to our strictly frozen `2026 H1`-trained `PitchNet v2.1` hook-survival posterior (`ADR-075`) with zero raw price exports (`ADR-021`).
- **Decision:**
  1. **Record Pre-Registered "Hot-Arm Overreaction" Gate as `REJECTED`:** Live `KXMLBKS` does **not** overreact to `2+ K` Hot-Arm innings (`Overreaction Ratio = 0.580x`, 95% date-clustered CI `[0.552, 0.607]`, `p(OR > 1) = 0.000`; `3+ K` = `0.613x`, excess `-1,204 bps`).
  2. **Codify Symmetric Sticky-Quote Underreaction (`Foucault 2016`) as the True Alpha Mechanism:** Market quotes adjust only `55–61%` as fast as the rational Bayesian posterior in *both* directions. After `0 K` cold innings, YES quotes lag `+601.8 bps` stale too high (`+520.6 bps` NO settlement markout, `p = 1.000`), driving **`102.5%` of all `NO_Only` taker PnL** (`+9.32%` low-pitch ROI, **`+10.41%` high-pitch `>=65 P` hook-zone ROI**). Conversely, `NO` entries after `2+ K` bursts lose **`-1.29%` to `-5.77%` taker ROI** (`-290.8 bps` `+5m` adverse markout).
  3. **Maintain Strict `2026 H2` Production Freeze (`ADR-075`); Queue `Post-2+K NO Veto` for Prospective `2027` Paper-Trading (`mlbr_evalue_betting_test()`):** Do not retro-fit `R/live_kprop_paper_trader.R` on `2026 H2`; evaluate the burst-conditioned veto prospectively in `2027`.
- **Consequences:** We now know *structurally why* `K5 NO_Only` works (stale-quote underreaction after `0–1 K` innings amplified by hook-hazard pitch counts) and have a principled, zero-overfit `2027` execution upgrade ready for prospective validation.


### ADR-081: Historical Moneyline Spine v2 (`EXP-082`) — Retain Parsimonious `M0` (`EXP-063`) Spine; Document `-27.0%` `2026` ABS Catcher Framing Attenuation
- **Date:** 2026-12-16
- **Status:** Accepted
- **Context:** `EXP-082` (`specs/82_moneyline_context_v2.md`, `models/82_moneyline_context_v2.R`, Study 79) tested strictly causal (`d < game_date`) Catcher Framing (`CSAA`), Role-Based Bullpen Pitch Counts (`1d/3d/hi-lev`), and Haversine Travel / Timezone Shift / Consecutive Days across `22,763` rolling OOS MLB games (`2016–2025`, `1,706` game dates, `4,000`-rep date-clustered bootstrap) above `M0` (`EXP-063`, `LogLoss = 0.6765`, `AUC = 0.5966`), plus a `2021–2026` ABS framing attenuation diagnostic.
- **Decision:**
  1. **Record Pre-Registered Contextual Gate as `REJECTED` & Retain `M0` (`EXP-063`) as Production Tier-3 Baseline:** Catcher Framing was the only positive-direction block (`-0.41 bps`, 95% CI `[-2.54, +1.71]`, `p = 0.651`; full-sample `z = +2.41`, `p = 0.016`), while unregularized Bullpen (`+2.36 bps`), Travel/Rest (`+3.31 bps`, `[+0.61, +6.06]`), and Full `M4` (`+5.05 bps`) degraded OOS LogLoss via estimation variance.
  2. **Apply `0.73x` ABS Attenuation to Pre-2026 Catcher Framing Priors:** Cross-catcher shadow-zone CSAA SD fell **`-27.0%`** from `207.2 bps` (`2021–2025` mean) to `151.4 bps` under the `2026` ABS challenge regime.
- **Consequences:** Tier-3 moneyline models stay lean and variance-free, avoiding noisy travel/bullpen overfitting while accurately discounting pre-2026 catcher framing priors for `2027` projections.


### ADR-082: Seam-Shifted Wake Non-Magnus Physics (`EXP-083`) — Validate & Approve De-Confounded SSW Residuals (`ssw_resid_in`) for Tier-1 `Stuff+` & Tier-4 `Sim-v4` GB/Whiff Mix
- **Date:** 2026-12-16
- **Status:** Accepted
- **Context:** `EXP-083` (`specs/83_ssw_non_magnus_physics.md`, `models/83_ssw_non_magnus_physics.R`, Study 80) decomposed Hawk-Eye `spin_axis` vs. movement angle (`ATAN2(-pfx_x, pfx_z) + 180°`, `8.65°` median error on `FF`) across `4.52M` regular-season pitches (`2020–2026`), trained on `3,004,967` `2020–2024` pitches and evaluated on `694,977` locked `2026` OOS pitches (`824` pitchers, `4,000`-rep pitcher-clustered bootstrap), audited via free-tier `opencode/deepseek-v4.1-flash-free`.
- **Decision:**
  1. **Validate `EXP-083` (`VALIDATED`):** Adding SSW non-Magnus physics above a full total-movement baseline (`M0`) beat `M0` on all 3 locked `2026` targets at `P(improve) = 1.000`: **Ground-Ball | BIP LogLoss `-9.17 bps`** `[-12.1, -6.22]`, **Whiff | Swing LogLoss `-9.15 bps`** `[-11.2, -7.10]`, and **Run Value RMSE `-0.631 bps`** `[-0.929, -0.343]`.
  2. **Require De-Confounded `ssw_resid_in` for Tier-2 / Silver Promotion:** Per `deepseek-v4.1-flash-free`'s audit, raw `abs_ssw_in` shares variance with total movement `|pfx|`. Residualizing against `|pfx|` and `pitch_type:p_throws` still yields **`r = 0.875` YoY stickiness** (`n = 1,695` pairs), clearing promotion for Silver `v_statcast_features` and Tier-2 `GB%`/K% projections.
  3. **Establish 6-Loop Goal-Seek Looper (`docs/GOAL_SEEK_LOOPER.md`) & Wave 2 (`EXP-083..085`):** Standardize `/srv/kb` + OpenAlex research, free-tier second-opinion review (`free_model_router.py`), proactive improvement, Macro 5-tier impact analysis, and `pro`/Carbon escalation across all future `/goal` runs.
- **Consequences:** Tier-1 physics gains a validated non-Magnus shape axis (`ST 7.36 in`, `SI 5.65 in`, `FS 4.29 in`) that flows cleanly into `Stuff+`, `GB%` projections, and `c99-v4.0` BIP mix.


### ADR-083: Venn-Abers Conformal Calibration & Abstention (`EXP-084` / `mlbr v0.4.5`) — Retain `ADR-069` Temperature for Point Calibration; Ship Guarded `mlbr_venn_abers_fit/predict()` for Tail Abstention
- **Date:** 2026-12-16
- **Status:** Accepted
- **Context:** `EXP-084` (`specs/84_venn_abers_conformal_calibration.md`, `models/84_venn_abers_conformal_calibration.R`, Study 81) implemented Inductive Venn-Abers Predictors in `mlbr v0.4.5` (`mlbr_venn_abers_fit/predict()`, `0/0/0` `R CMD check`) and benchmarked them against `ADR-069` logistic temperature (`hfa_logit = 0.138, beta_temp = 0.7140`) across `2,429` locked `2026` `Sim-v4` (`c99-v4.0`) games (`4,000`-rep date-clustered bootstrap) and `4,818` real `2026` Kalshi `KXMLBGAME` contracts (`ADR-021` aggregated), audited via free-tier `opencode/muse-ember-1.1-free`.
- **Decision:**
  1. **Record Point-Calibration Replacement Gate as `REJECTED` & Retain `ADR-069`:** Smooth 2-parameter `ADR-069` logistic temperature beat non-parametric Venn-Abers on both cross-generator (`LL 0.6863 / ECE 0.0152` vs. `0.6881 / 0.0375`, `+18.1 bps`) and exact same-generator `2026 H1 → H2` `V4_Full` (`LL 0.6817 / ECE 0.0303` vs. `0.6836 / 0.0392`).
  2. **Ship `mlbr_venn_abers_fit/predict()` with Mandatory `engine_version` Provenance Guard (`mlbr v0.4.5`):** Prevents silent cross-generator exchangeability violations caught by `muse-ember-1.1-free`; retains `[p0, p1]` strictly as a tail-risk abstention veto (cutting `KXMLBGAME` maker losses from `-3.27%` to `-0.75%`).
  3. **Confirm Pre-Game `KXMLBGAME` Efficiency via Shafer Martingale (`E < 1.0`):** Every pre-game `Sim-v4` ML policy ended with Shafer $E_T \in [0.19, 0.71] < 1.0$ (`anytime_p = 0.49–0.77`), confirming that deployable live alpha resides in in-game `KXMLBKS` `0–1 K` sticky-quote underreaction (`EXP-081`) rather than pre-game moneylines.
- **Consequences:** `mlbr v0.4.5` gains a reusable, engine-guarded conformal abstention layer while preserving `ADR-069` as the canonical Tier-4 point calibrator.


### ADR-084: Ridge-Regularized Orthogonal Contextual Moneyline Spine v3 (`EXP-085`) — Reject Pre-Game Contextual Promotion; Close Tier-3 Context Overlay Line & Register `M0b_Base_Ridge` for 2027
- **Date:** 2026-12-16
- **Status:** Accepted
- **Context:** `EXP-085` (`specs/85_ridge_moneyline_v3.md`, `models/85_ridge_moneyline_v3.R`, Study 82) replaced `EXP-082`'s 7 collinear contextual diffs (`max |r| = 0.869`) with 3 strictly causal orthogonal composites (`max |r| = 0.095`): 180-day EB starting-catcher framing (`FIRST(fielder_2)` pre-game honest), leverage-weighted 3d bullpen load, and `[Song 2017, 10781826db9b0ea5]` signed eastward circadian jetlag. Evaluated via expanding-window nested-CV Ridge (`glmnet`, $\alpha = 0$, explicit `10^seq(1, -4, length.out = 60)` grid after `opencode/muse-ember-1.1-free` caught default `penalty.factor` boundary trapping) across `22,763` OOS games (`2016–2025`, `1,706` dates, `4,000`-rep date-clustered bootstrap) plus a `2,429`-game locked `2026` `Sim-v4` overlay diagnostic.
- **Decision:**
  1. **Record Pre-Registered Promotion Gate as `REJECTED`:** Although orthogonalization + explicit-grid selective Ridge (`M4_V3_RidgeCtx`) eliminated `EXP-082`'s `+4.26 bps` variance blowup (`-0.55 bps`, `95% CI [-2.32, +1.15]`, improving in 8/10 seasons; `2026` overlay `-3.02 bps`, `[-7.21, +1.18]`, `P = 0.922`), no contextual candidate crossed `CI upper < 0 bps`.
  2. **Isolate & Register Base-Spine L2 Shrinkage (`M0b_Base_Ridge`) for 2027:** `M0b_Base_Ridge` (L2 shrinkage on the 6 base `M0` features alone) delivered `-1.73 bps` (`[-3.58, +0.09]`, `P = 0.969`), explaining `91%` of `M3_V3_RidgeAll`'s `-1.90 bps`. Register `M0b_Base_Ridge` as a clean standalone hypothesis for untouched `2027` confirmation rather than promoting post-hoc.
  3. **Close Tier-3 Pre-Game Contextual Linear Overlay Line:** Do not spend further research cycles tuning pre-game contextual linear add-ons to `M0_Base`; concentrate Tier-5 capital and research on live in-game `KXMLBKS` `0–1 K` underreaction (`EXP-081`) guarded by `CVAP` (`mlbr v0.4.6`).
- **Consequences:** Wave 2 (`EXP-083..085`) finishes 3/3 with full scientific honesty, zero-lookahead hygiene, and clear resource focus on live in-game alpha.


### ADR-085: Live `KXMLBKS` CVAP Execution (`EXP-086` / `mlbr v0.4.7`) — Ship 500x Weighted-PAVA `mlbr v0.4.7`, Mandate Start-Clustered Shafer Martingales & Reject CVAP Increment Gate
- **Date:** 2026-12-16
- **Status:** Accepted
- **Context:** `EXP-086` (`specs/86_live_kxmlbks_cvap_execution.md`, `models/86_live_kxmlbks_cvap_execution.R`, Study 83) evaluated strictly H1-fitted `M4` + 5-fold date-clustered `CVAP` (`n_H1 = 54,035` quotes) on locked `2026 H2` `KXMLBKS` (`n_H2 = 50,654` quotes, `107` dates, strict `ADR-075` & `ADR-021`), audited via free-tier `opencode/muse-ember-1.1-free`.
- **Decision:**
  1. **Ship `mlbr v0.4.7` Exact Block-Aggregated Weighted PAVA (`0/0/0` `R CMD check`):** Accelerates `mlbr_venn_abers_predict()` / `mlbr_cvap_predict()` by ~500× on large calibration sets (`n = 54,035`) with exact mathematical equivalence; cut locked H2 `ECE` from `0.0070` (`M4_Raw`) to `0.0060` (6.1× better than `Kalshi_Mid` `0.0369`).
  2. **Mandate Start-Clustered Linear Composite Shafer Martingales ($E_T^{\text{clus}}$) & Fee+Slippage Taker Headline:** Per `muse-ember-1.1-free`'s audit, per-quote Shafer compounding across simultaneous strikes of the same pitcher-start violates the martingale filtration. All future Tier-5 evaluations MUST cluster simultaneous same-start/same-game contracts via linear composite factors ($M_c = 1 + f \sum w_i (y_i - c_i^{\text{eff}})/c_i^{\text{eff}}$) on fee+slippage-adjusted executable Taker prices.
  3. **Record CVAP Increment Gate as `REJECTED` & Freeze Hook-Zone (`<=1 K, >=65 P`) for `2027 H1`:** On `T5` (`edge >= 5¢`), `CVAP` vetoed `0` paper orders (`P4 ≡ P1`) and valid start-clustered $E_T^{\text{clus}} = 2.37\text{–}2.82 < 20$ over a single half-season despite strictly positive executable Net Taker ROI (`+5.71%` `[+2.47%, +8.72%]` for `P0`; `+11.59%` `[+6.85%, +16.42%]` exploratory for `P1/P4`). Freeze `P1` thresholds for untouched `2027 H1` confirmation.
- **Consequences:** `mlbr` gains a production-speed `CVAP` engine and mathematically airtight Tier-5 martingale testing while avoiding false credit for `CVAP` or in-sample H2 hook-zone double-dipping.


### ADR-086: Variance-Stabilized Tier-2 Pitcher Projections (`mlbr v0.4.9`) & `2027` Live `KXMLBKS` `<= 2c` IOC / `<= 60s` Execution Guardrail (`EXP-088`)
- **Date:** 2026-12-17
- **Status:** Accepted
- **Context:** `EXP-088` (`specs/88_sqrt_fip_and_latency_execution.md`, `models/88_sqrt_fip_and_latency_execution.R`, Study 84) promoted `mlbr_vst_fit()` / `mlbr_vst_predict()` into `pkg/mlbr v0.4.9` (`0/0/0` `R CMD check`), audited by an independent read-only subagent that caught `df.residual` variance-correction bias, `NA`/weight alignment, and `+32%` latency cohort drift.
- **Decision:**
  1. **Validate & Promote `Sqrt_VarCorr` (`mlbr_vst_fit(..., method = "sqrt")`) for Right-Skewed Zero-Bounded Pitcher Rates (`VALIDATED`):** Across 9 expanding OOS seasons (`2017–2025`, `n = 1,808`, `698` pitchers, `4,000`-rep player-clustered bootstrap), `Sqrt_VarCorr` beat raw linear regression on `FIP` (**`-18.15 bps`** `[-31.10, -5.60]`, `P = 0.9988`, `mean_bias = -0.0099` `< 0.01`), `ERA` (**`-19.47 bps`**, `P = 0.9958`), and `HR/9` (`-11.90 bps` `Sqrt` / `-16.61 bps` `Log1p_Duan`, `P = 0.9982`), confirmed on locked `2026` Statcast-FIP (`-20.74 bps`, `mean_bias = -0.0014`). Keep narrow-support (`WHIP`, `ISO`) and symmetric moneyline differentials untransformed.
  2. **Enforce `<= 2c` IOC Slippage & `<= 60s` Latency Guardrail for `2027` Live `KXMLBKS` Ops:** On the frozen `t = 0` signal cohort (`n = 6,837`, `1,293` starts, fixed `ts_chk + 300` cap, fee on `no_ask + slip`), `M4` `T5_NO_Only` remains profitable up to `60s` at `1¢` (`+4.15%`, `97.6%` fill) and `2¢` (`+2.59%`), but turns negative everywhere at `5¢` (`-0.35%` to `-2.54%`).
- **Consequences:** Tier-2 pitcher projections gain a reusable, zero-NOTE, unbiased VST estimator (`mlbr v0.4.9`), and `2027` live trading inherits a hard empirical slippage/latency survival envelope.


### ADR-087: Unified 5-Tier Portfolio Allocator (`EXP-087`) — Adopt `S2_Corr_Epistemic` as Default Multi-Market Sizer & Reserve `S3_CVAP` for Efficient/Pre-Game Markets
- **Date:** 2026-12-18
- **Status:** Accepted
- **Context:** `EXP-087` (`specs/87_unified_5tier_portfolio.md`, `models/87_unified_5tier_portfolio.R`, Study 85) unified `Sim-v4 (c99-v4.0)`, `ADR-069`, `mlbr_correlated_kelly()`, epistemic quadrature shrinkage, weighted-PAVA `CVAP` (`v0.4.7`), and `mlbr_clustered_evalue_test()` (`v0.4.8`) across 5 correlated MLB markets (`Home ML`, `Total O8.5`, `F5 O4.5`, `Home SP K 5+`, `Home SP Outs 16+`) on `2,429` locked `2026` games (`1,281` `H1` fit → `1,148` locked `H2` test) across 3 explicitly labeled synthetic `-105` regimes (`R1_HighAlpha_65_35`, `R2_Realistic_90_10`, `R3_ZeroAlpha_Stress`) plus the real-price `KXMLBGAME` ML anchor (`EXP-084`).
- **Decision:**
  1. **Adopt `S2_Corr_Epistemic` (`mlbr_correlated_kelly()` + `epistemic_se = 0.025`) as Default Multi-Market Sizer:** Using the H1 `5×5` outcome correlation matrix (`Total↔F5 = +0.539`, `Outs↔K = +0.266`, `Outs↔F5 = -0.268`), `S2` beats `S0_Indep_Kelly` in `R1` on Max DD (`-17.2%`, `-25.66% → -21.25%`), daily `CVaR95` (`-10.13% → -9.12%`), annualized `log_calmar` (`23.39 → 24.40`), and game-clustered Shafer $E_T^{\text{clus}}$ (`49.30 → 56.70`, `p = 0.0176`).
  2. **Record `S3_Corr_Epistemic_CVAP` Strict `R1` Gate as `REJECTED` & Reserve `CVAP` for Efficient Markets:** `S3` fell short of the `R1` gate (`18.90% < 20%` DD reduction, `log_calmar 18.03 < 23.39`), but slashed Max DD by **`-41.1%`** in realistic efficient markets (`R2_Realistic_90_10`: `-2.00% → -1.18%`) and cut zero-alpha stress volume in half (`R3`: `6 → 3` bets).
- **Consequences:** Completes Wave 3 (`3/3`, 100%) and establishes a cohesive, zero-leakage Tier 1→5 architecture ready for `2027` Opening Day.


### ADR-088: Quarto Site Build Artifacts Untracked & Deployed via Local Render → `gh-pages`
- **Date:** 2026-12-18
- **Status:** Accepted
- **Context:** Rendered `site/docs/` (`486 MB`, `542` tracked files) was committed on every site render (~18k-line diff commits) and inflated the git pack to `342 MiB`, slowing worktree creation/merges. The existing `.github/workflows/pages.yml` deployed the tracked `site/docs/` directory via GitHub Pages Actions. However, `63` `site/**/*.qmd` pages execute R chunks that read the local Parquet data lake, so a stock GitHub-hosted Actions runner cannot render the site from scratch.
- **Decision:**
  1. **Untrack `site/docs/` on `main` & gitignore It:** `git rm -r --cached site/docs`; the rendered directory is a local build artifact only. Update `site/AGENTS.md` + `ops/README.md` (`ADR-088`).
  2. **Publish via Local Render → `gh-pages` (`make deploy-site`):** `ops/deploy_site_gh_pages.sh` runs `quarto render site/` locally (on `cbwdellr720`, with data lake access), adds `.nojekyll`, copies `site/docs/` into an orphan/temp `gh-pages` worktree (preserving `CNAME`), commits, and pushes `gh-pages`. Supports `DEPLOY_DRY_RUN=1` (stage only) and `SKIP_RENDER=1` (reuse existing render).
  3. **Remove `.github/workflows/pages.yml`:** One-time owner action: GitHub repo **Settings → Pages → Source = Deploy from a branch → `gh-pages` root**. Keep `.github/workflows/ci.yml` unchanged (no data-lake dependency for tests).
  4. **Defer History Rewrite:** Existing history retains the old `site/docs/` blobs (`~342 MiB` pack); purge with `git filter-repo` only later after coordinating all clones/worktrees (requires force-push).
- **Consequences:** Future commits no longer include HTML artifacts, `main` working tree stays small, and the site reliably renders against the local lake; deploys are explicit local `make deploy-site` runs rather than automatic on push.


### ADR-089: `PECOTA-Bio v3` Unified Wave 1–3 Player Projections & `2027` 12-Team Playoff Bracket (`EXP-089`)
- **Date:** 2026-12-22
- **Status:** Accepted
- **Context:** `EXP-089` (`specs/89_pecota_bio_v3_2027_refresh.md`, `models/89_pecota_bio_v3_2027_refresh.R`, Study 86 / Lab 86) unified Wave 1–3 upgrades (`mlbr_vst_fit(..., method = "sqrt")` from `ADR-086`, within-season residualized `ssw_resid_in` from `ADR-082`, `Sequencing Entropy+` from `ADR-079`, and Hawk-Eye bat-tracking `ISO` from `EXP-078`) into chronologically trained pitcher/batter projection models wired into `C99 GameSimulator (pa_v3)` + `ADR-069` TempCal + `ADR-068` Orthogonal OAA. An independent read-only adversarial audit caught and resolved 1 blocking (`emp_crps` double `0.5` factor) and 4 major issues (`arg_max(team, (game_date, game_pk))` fixing `9.6%–13.2%` traded-player misassignments, eliminating ad-hoc tilts and `PitchNet v2.1` `d_iso` double-counting, enforcing exact seed-based LCS HFA, and Common Random Numbers).
- **Decision:**
  1. **Promote `PECOTA-Bio v3` as the Canonical `2027` Pre-Season Projection & Bracket Baseline:** Validated on expanding-window Pitcher `HR/BF` (**`-124.2 bps`** `[-182.5, -65.1]`, `P = 1.000`), locked `2026` Batter `ISO` (**`-316.3 bps`** `[-563.2, -58.0]`, `P = 0.992`), and strictly causal `2026` 30-team Win-Total proper **CRPS** (`5.45 → 5.28 W`, `RMSE 9.31 → 9.14 W`, `80%` PI coverage `60.0% → 66.7%`). Note transparently that unweighted 4-year pooled `FIP` (`-27.2 bps` `[-61.1, +8.4]`, `P = 0.935`; locked `2026` `-72.5 bps`, `P = 0.972`) is directional rather than strictly `< 0` at 95% CI.
  2. **Mandate `arg_max(team, (game_date, game_pk))`, Zero Ad-Hoc Multipliers & Exact Empirical CRPS:** All future Tier 2→4 roster builders MUST order team/handedness assignments by `(game_date, game_pk)` rather than `game_pk` alone, train simulation component rates chronologically rather than applying hand-coded tilts, and score continuous team/win distributions with exact proper CRPS (`mean(|w - y|) - sum((2i - n - 1) * w_(i)) / n^2`).
- **Consequences:** Establishes a refreshed, auditable `2027` 30-team projection (`LAD` #1 at `93.6 W`, `23.9%` WS; `MIL` `87.0 W`; `SEA` `86.8 W`) and eliminates traded-player roster corruption across all future season simulators.


### ADR-090: `2027` Live `KXMLBKS` Operational Operating Point (`Q_max = 25–50`, `<= 2¢` IOC, Causal `S2` Caps & EOD Reconciliation) (`EXP-090`)
- **Date:** 2026-12-22
- **Status:** Accepted
- **Context:** `EXP-090` (`specs/90_live_2027_dress_rehearsal.md`, `models/90_live_2027_dress_rehearsal.R`, Study 87 / Lab 87) stress-tested the live `KXMLBKS` + `S2_Corr_Epistemic` execution stack against the `4.6s` MLB feed-lag floor (`docs/NOTES_FROM_MLBPY.md`), canonical `ADR-023` `0.5x` Kalshi taker fees, strict `game_pk`-clustered inference (`ADR-085`), tiered orderbook depth walking, and a live subprocess replay of `R/live_kprop_paper_trader.R`. An independent read-only audit resolved 2 blocking (causal sequential intraday caps + real trader subprocess replay) and 3 major items (tiered excess-contract book-walking, canonical `0.5x` fee without fee-waiving cap, and exact `ADR-087` quadrature epistemic shrinkage with 1 best-edge strike/inning).
- **Decision:**
  1. **Approve `2027` Live Operating Envelope (`VALIDATED`):** Under canonical `ADR-023` fees and `game_pk` clustering (`903` games), `M4` `T5_NO_Only` clears the `4.6s` feed-lag floor with strictly positive 95% CIs through `60s` at `1¢` (`+5.17%` `[+1.91%, +8.40%]`) and `2¢` (`+3.58%` `[+0.29%, +6.90%]`) IOC, while `3¢` crosses zero at `15s`.
  2. **Set Default Per-Signal Contract Cap to `Q_max = 25` (Max `50`) for `$10k` Bankroll:** At `20s` operational delay under strictly causal `5%` game / `50%` daily caps, `Q_max = 25` maximizes Calmar (`11.35` at `1¢`, `+$3,947`, `-3.48%` Max DD; `8.41` at `2¢`, `+$3,192`, `-3.80%` Max DD), whereas `Q_max = 100` walks effective slippage past `ADR-086`'s `2¢` boundary (`3.11¢`) and quadruples Max DD (`-14.94%`).
- **Consequences:** `2027` live trading has a fully reconciled, audited, end-to-end pre-flight operating envelope ready for Opening Day.


### ADR-091: Cross-Market `S2` Portfolio & Mandatory Causal H1 Market-Efficiency Gate (`EXP-091`)
- **Date:** 2026-12-22
- **Status:** Accepted
- **Context:** `EXP-087` (`ADR-087`) validated `S2_Corr_Epistemic` on a synthetic `-105` 5-market benchmark, leaving open whether real 2026 Kalshi `KXMLBGAME` pre-game moneyline quotes should be combined with live `KXMLBKS` (`ADR-090`). `EXP-091` (`specs/91_cross_market_s2_portfolio.md`, `models/91_cross_market_s2_portfolio.R`, Study 88 / Lab 88) matched `2,361 / 2,429` (`97.2%`, `0` result mismatches) regular-season 2026 games to finalized `KXMLBGAME` markets (`H1 = 1,253`, locked `H2 = 1,108`, median close spread `1.0¢`) with an independent read-only audit resolving schedule postponement/doubleheader matching (`n_mlb == n_ev`, `pmin(sched_fp, actual_fp)` cutoff) and pitcher-venue correlation signing.
- **Decision:**
  1. **Declare Pre-Game `KXMLBGAME` Semi-Strong Efficient vs. `Sim-v4` (`ABSTAIN`):** On locked H2 (`n = 1,108`), `Kalshi_Close_1m` Log-Loss (`0.6714`) decisively beat `Sim_v4_Cal` (`0.6821`, `+109 bps` `[+36, +185 bps]`) and `Sim_v4_CVAP` (`0.6833`, `+121 bps`). Standalone `KXMLBGAME` (`Open_T60m`, `1¢` IOC, `0.5x` fee) returned `-8.96%` ROI (`-$517`, `-161 bps` CLV). Retain `KXMLBGAME` strictly as a sharp market-prior anchor (`Market_Prior_Blend` `alpha_H1 = 0.105`, `ECE = 0.0117`).
  2. **Record Signed Same-Game Coupling & Mandate Causal Market-Efficiency Gate:** Signing same-game win residuals by pitcher venue (`is_home_sp`) confirmed statistically significant physical coupling (`r = -0.0694` `[-0.126, -0.015]`, `n = 1,237`), while traded-ROI correlation is near zero (`r = +0.037` same-game, `-0.068` same-date). On a `$10,000` H2 bankroll, `P2_Combined_Naive` bled `-$517` and cut Calmar `-32.3%` (`11.42 → 7.74`), whereas `P3_Combined_S2_Gated` automatically tripped the causal H1 Efficiency Gate and preserved `100%` of live `KXMLBKS` performance (`+$3,959`, `+9.48%` ROI `[+5.55%, +13.34%]`, `-3.47%` Max DD, `Calmar = 11.42`, `Sharpe = 5.61`).
- **Consequences:** For `2027 Opening Day`, Tier-5 live capital routes `100%` to `KXMLBKS` (`M4 T5_NO_Only`, `Q_max = 25`, `<= 2¢` IOC); any new market leg (`KXMLBGAME`, `KXMLBTOTAL`, etc.) must pass a strict prior-window OOS positive-CLV & Log-Loss efficiency gate before receiving non-zero `S2` weight.


### ADR-093: Decoupled Multi-Venue Market Adapters (`R/market_adapter.R`) & Real `2026` `KXMLBTOTAL` / `KXMLBF5TOTAL` / `KXMLBF5` Efficiency Audit (`EXP-093`)
- **Date:** 2026-12-23
- **Status:** Accepted
- **Context:** `EXP-091` (`ADR-091`) audited real `2026` `KXMLBGAME` moneylines and established the causal H1 Market-Efficiency Gate, leaving open whether thinner pre-game Totals (`KXMLBTOTAL`, `28,928` contracts), First-5-Innings Totals (`KXMLBF5TOTAL`, `16,590`), or First-5-Innings 3-Way Winners (`KXMLBF5`, `7,110`) unlock a second Tier-5 leg alongside live `KXMLBKS` (`ADR-090`). Simultaneously, preparing `mlbr` for international multi-venue expansion required decoupling venue-specific parsing and fee schedules from downstream portfolio engines. `EXP-093` (`specs/93_totals_f5_efficiency_and_adapters.md`, `R/market_adapter.R`, `models/93_totals_f5_efficiency_audit.R`, Study 89 / Lab 89) matched `2,370 / 2,429` (`97.6%`, `0` primary-line mismatches) regular-season `2026` games and passed an independent read-only adversarial audit (resolving `ADR-090` 20s live delay, zero `T-1m` look-ahead in `T-60m` primary-line selection, 5-fold date-clustered OOF `H1` gate, `1¢` fallback parsing, Betfair `p_true` net-win fee, and symmetric `Q_max = 25` portfolio caps).
- **Decision:**
  1. **Standardize `R/market_adapter.R` as the Canonical Venue-Agnostic Tier-5 Interface (`21/21` Unit Tests Passing):** All exchanges and sportsbooks (`kalshi`, `polymarket`, `betfair`/`exchange_net`, `pinnacle`/`decimal_book`) map into `CANONICAL_MARKET_COLS` with pluggable `mlbr_venue_fee()` / `mlbr_venue_settle()`, decimal/American odds converters, fail-fast validation, and `mlbr_strip_public_market_cols()` (`ADR-021`).
  2. **Declare Pre-Game `KXMLBTOTAL`, `KXMLBF5TOTAL` & `KXMLBF5` Semi-Strong Efficient (`ABSTAIN`, `w_pre = 0`):** On locked `2026 H2` (`1,109` games), `Kalshi_Close_1m` beat `Sim-v4` on all 3 markets (`+41.1` to `+84.4 bps` Log-Loss), and standalone `Open_T60m` taker execution (`1¢` IOC, `0.5x` fee) returned `-1.73%` (`KXMLBTOTAL`), `-0.63%` (`KXMLBF5TOTAL`), and `-5.66%` (`KXMLBF5_3Way`) with `-153` to `-183 bps` CLV and Shafer $E_T \in [0.43, 0.87] < 1.0$. Retain `Sim-v4` run-environment predictions strictly as sharp `Market_Prior_Blend` anchors (`-1.78 bps` Total, `-7.47 bps` F5 Total vs. Close).
  3. **Codify Physical Cross-Market Coupling & Confirm `100%` Live `KXMLBKS` Allocation:** Realized `KXMLBTOTAL` (`r = +0.129` `[+0.088, +0.169]`) and `KXMLBF5TOTAL` (`r = +0.134` `[+0.091, +0.176]`) correlate positively with `KXMLBKS_NO`, while venue-signed `KXMLBF5` correlates negatively (`r = -0.151` `[-0.191, -0.108]`, `2.2×` stronger than full-game ML). On a `$10,000` H2 bankroll (`Q_max = 25`, `20s` live delay), naive mixing bled `-$577` (`Calmar 7.27 → 4.79`, `-34.2%`), whereas `P3_Combined_S2_Gated` tripped the OOF H1 gate on all 3 markets and preserved `100%` of live `KXMLBKS` performance (`+$3,165`, `+8.20%` ROI `[+4.05%, +12.26%]`, `-4.35%` Max DD, `Calmar = 7.27`, `Sharpe = 4.74`).
- **Consequences:** All four major pre-game Kalshi MLB markets (`KXMLBGAME`, `KXMLBTOTAL`, `KXMLBF5TOTAL`, `KXMLBF5`) are now formally audited and gated (`w_pre = 0`), locking `100%` of `2027` Opening Day Tier-5 capital onto live `KXMLBKS` while giving `mlbr` a clean multi-venue adapter layer for international expansion.


### ADR-094: `mlbr v0.5.0` Promoted Multi-Venue Adapter & Live Batter Props (`KXMLBHIT`/`KXMLBHR`) Ghost-Ask Microstructure Audit (`EXP-094`)
- **Date:** 2026-12-23
- **Status:** Accepted
- **Context:** After `ADR-091` and `ADR-093` confirmed all 4 major pre-game Kalshi MLB markets are semi-strong efficient, `EXP-094` (`specs/94_live_batter_props_microstructure.md`, `models/94_live_batter_props_microstructure.R`, Study 90 / Lab 90) promoted the 7 decoupled multi-venue adapter primitives into `pkg/mlbr v0.5.0` (`0/0/0` `R CMD check`) and audited `220,664` live post-PA starting-batter checkpoints (`84,660` `KXMLBHIT` `1+ Hit`, `136,004` `KXMLBHR` `1+ HR`; `92,090` locked `2026 H2` quotes) under `ADR-090` `20s` live execution delay, `ADR-023` `0.5x` fees, and an independent read-only adversarial audit (`0 BLOCKING`, `4 MAJOR`, `5 MINOR` — all resolved).
- **Decision:**
  1. **Ship `mlbr v0.5.0` Multi-Venue Adapter Primitives (`0/0/0` `R CMD check`):** `mlbr_canonical_market_cols()`, `mlbr_venue_fee()`, `mlbr_venue_settle()`, `mlbr_decimal_to_canonical()`, `mlbr_american_to_prob()`, `mlbr_validate_canonical_markets()`, and `mlbr_strip_public_market_cols()` are now first-class exported package functions.
  2. **Codify the Ghost-Ask Wide-Mid Illusion & Executable `t = 0` Trigger Standard:** Although our 2-stage Remaining-PA Survival model beat `Kalshi_Live_Mid` by `-287 bps` (`KXMLBHIT`) and `-223 bps` (`KXMLBHR`), `KXMLBHIT`'s `+1,331 bps` `0-for-4` mid stale bias is an unexecutable ghost-ask illusion (`mean_bid0 = 0.045 < actual 0.093`), whereas `KXMLBHR` `0-for-4` shows genuine executable stale-bid overpricing (`mean_bid0 = 0.0261 > actual 0.0167`, `+94 bps`). All future live prop strategies MUST trigger on executable `no_ask0 + fee` (never `mid0`).
  3. **Queue `KXMLBHIT` & `KXMLBHR` `NO_Only` for Prospective `2027` Paper-Trading (`w_live_cash = 0`, `paper_track = TRUE`):** Deduplicated `20s`-delay `1¢` IOC `NO_Only` delivered directionally positive locked H2 ROI (**`KXMLBHIT +4.07%`** `[-4.58%, +12.79%]`, `n = 433`, $E_T = 1.19$; **`KXMLBHR +1.29%`** `[-2.86%, +5.30%]`, `n = 385`, $E_T = 1.10$), far stronger than all 4 pre-game markets, but missed the strict `h1_oof_roi_ci_lo > 0` live-cash gate (`KXMLBHIT` OOF H1 `+8.26%`, `ci_lo = -0.23%`). `P3_Combined_S2_Gated` preserved `100%` of live `KXMLBKS` Calmar (`6.16`, `+$2,864`, `+7.52%` ROI).
- **Consequences:** `2027` Opening Day live cash remains `100%` concentrated in `KXMLBKS` (`ADR-090`), while `KXMLBHIT`/`KXMLBHR` `NO_Only` run in prospective read-only paper-tracking to accumulate high-power `2027` OOS evidence.


### ADR-095: Live In-Game `KXMLBTOTAL` & `KXMLBF5TOTAL` Microstructure Audit — Declare Broad Half-Inning Taker Execution Semi-Strong Efficient (`ABSTAIN`, `w_live_totals = 0`) & Freeze Strict `t = 0` Portfolio Kelly Sizing (`EXP-095`)
- **Date:** 2026-12-23
- **Status:** Accepted
- **Context:** After `ADR-093` gated pre-game Totals/F5 (`w_pre = 0`) and `ADR-094` found thin live batter props (`~400` fills/half-season), `EXP-095` (`specs/95_live_totals_f5_microstructure.md`, `models/95_live_totals_f5_microstructure.R`, Study 91 / Lab 91) audited Kalshi's deepest live totals markets (`KXMLBTOTAL` `14.25M` candles, `1¢` median spread; `KXMLBF5TOTAL` `5.95M` candles, `4¢` median spread) across `2,370` regular-season `2026` games (`38,824` completed half-inning checkpoints, `428,899` live quote pairs) under `ADR-090` `20s` delay, `ADR-023` `0.5x` fees, `ADR-085` canonical `lambda_bet = 0.02` Shafer martingales, and an independent read-only adversarial audit (`0 BLOCKING`, `4 MAJOR`, `6 MINOR` — all resolved).
- **Decision:**
  1. **Declare Live `KXMLBTOTAL` & `KXMLBF5TOTAL` Semi-Strong Efficient for Broad Half-Inning Taker Execution (`ABSTAIN`, `w_live_totals = 0`):** Same-information-set `Kalshi_Live_Mid` (`ECE = 0.0049` / `0.0041`) beat both `NB_State_Survival` (`+109.8` / `+55.2 bps` Log-Loss) and `NB_Market_Blend` (`+15.5` / `+21.4 bps`) on locked `2026 H2`. Across all `24` executable `20s`-delay `1¢`/`2¢` IOC configurations (`0.5×`/`1.0×` fee, `2¢`/`3¢` edge), **0 of 24** passed the 5-fold date-clustered OOF `H1` gate (`h1_oof_roi_ci_lo > 0`).
  2. **Refute `[Simon 2024]` Overreaction on Kalshi Live Totals; Document Persistent `2+`-Run Under-Reaction:** Live totals quotes under-react after `2+`-run half-innings (`-100.9 → -118.3 bps` on `KXMLBTOTAL`, `-269.5 → -284.5 bps` on `KXMLBF5TOTAL` from `t = 0` to `t + 20s`). Spread + fee absorbs the lag on `KXMLBTOTAL` (`-51.1 bps`), while `KXMLBF5TOTAL` retains `+77.1 bps` unconditional executable Over edge at `t + 20s` (queued as an optional narrow sub-second `EXP-092` paper-track check in `2027`).
  3. **Enforce Strict `t = 0` Kelly Order Sizing in All Live `S2` Backtests & Retain `100%` `2027` Live Cash in `KXMLBKS`:** Freezing order eligibility and Kelly quantities strictly at `t = 0` (`edge_t0`, `cost_t0`) while settling at `t + 20s` fills (`cost_unit`) yields **`P1_KProp_Only` `+$2,456` (`+5.89%` ROI `[+2.05%, +9.73%]`, `-5.16%` Max DD, `Calmar = 4.76`)**. Naive totals mixing (`P2_Combined_Naive`) bled `-$831` (`Calmar 4.76 → 2.59`, `-45.6%`), while `P3_Combined_S2_Gated` preserved `100%` of `KXMLBKS` performance.
- **Consequences:** All major pre-game and live totals/F5 markets are now formally audited and gated, confirming live `KXMLBKS` (`ADR-090`) as `mlbr`'s sole `2027` Opening Day live-cash Tier-5 engine.


### ADR-096: Live In-Game `KXMLBGAME` (Moneyline) Audit — Complete `2026` Tier-5 Market-Efficiency Map (`ABSTAIN`, `w_live_ml = 0`), Mandate Game-Clustered Sandwich SEs & Extend `2027` Live L1 Tick Logger (`EXP-096`)
- **Date:** 2026-12-24
- **Status:** Accepted
- **Context:** `EXP-096` (`specs/96_live_moneyline_we_microstructure.md`, `models/96_live_moneyline_we_microstructure.R`, Study 92 / Lab 92) audited Kalshi's final major untested live baseball market — **`KXMLBGAME` (Moneyline)** (`9.09M` candles, `99.1%` two-sided, `1¢` median spread) — across `2,361` matched regular-season `2026` games (`0` settlement mismatches, `37,737` half-inning checkpoints, `35,410` live `q0 → q20` quote pairs) under `ADR-090`/`ADR-094`/`ADR-095` guardrails and an independent read-only adversarial audit (`0 BLOCKING`, `2 MAJOR`, `5 MINOR` — all resolved).
- **Decision:**
  1. **Declare Live `KXMLBGAME` Semi-Strong Efficient (`ABSTAIN`, `w_live_ml = 0`):** Same-information-set `Kalshi_Live_Mid` (`ECE = 0.0132`) beat both `WE_State_Model` (`+39.0 bps` LL) and `WE_Market_Blend` (`+7.9 bps` LL) on locked `2026 H2`. Across all `12` executable `20s`-delay `1¢`/`2¢` IOC sleeves, **0 of 12** passed the 5-fold date-clustered OOF `H1` gate (`h1_oof_roi_ci_lo > 0`). `WE_Market_Blend`'s apparent `+6.40%` H2 point estimate (`n = 128`, CI `[-9.46%, +21.23%]`, $E_T = 1.06$) is a collinear market-minus-model extrapolation artifact (`1.235 logit_mid0 - 0.263 logit_we`) with negative H1 OOF under `1.0×` fee (`-2.21%`) and `>= 3¢` edge (`-6.75%`).
  2. **Mandate Game-Clustered Sandwich SEs (`glm_cluster_pvals`) for Multi-Checkpoint In-Game Regressions:** Replacing naive i.i.d. GLM SEs with Liang-Zeger game-clustered sandwich SEs (`n_clusters = 1,253`) showed **zero** incremental live ML features are significant (`logit_we` $p = 0.226$, `sp_hook_diff` $p = 0.307$, `lead_change_delta` $p = 0.434$), preventing pseudoreplication false positives.
  3. **Extend `ops/mlbr-live-l1-ticks.service` to All 5 `2027` Live-Cash & Paper-Track Series:** Updated the read-only sub-second L1 tick logger service to capture `KXMLBKS,KXMLBHIT,KXMLBHR,KXMLBF5TOTAL,KXMLBGAME` (`7/7` unit tests passing) while locking `100%` of `2027` Opening Day live cash in `KXMLBKS` (`+$2,456`, `+5.89%` ROI `[+2.04%, +9.64%]`, `Calmar = 4.76`).
- **Consequences:** All major pre-game and live Kalshi MLB markets (`KXMLBGAME`, `KXMLBTOTAL`, `KXMLBF5TOTAL`, `KXMLBF5`, `KXMLBHIT`, `KXMLBHR`, `KXMLBKS`) are now 100% audited on full-population `2026` data with a clear, zero-leakage `2027` Opening Day operational blueprint.
