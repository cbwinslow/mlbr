# A — Simulation Core Review (game_sim.c + R sim/model stack)

Reviewer: Opus (read-only) · Date: 2026-12-11 · Repo: `/mnt/storage/Rprojects/mlbr` (`pkg/mlbr`)

## Scope

- `pkg/mlbr/src/game_sim.c` (403 lines, the **working-tree** version; it had uncommitted edits made ~2 min before this review: `isInteger/isReal` guards were added at L186-224)
- `pkg/mlbr/R/game_simulator.R`, `game_inputs.R`, `pitch_markov.R`, `pitchnet_recalibration.R`, `model_interface.R`, `mixed_effects.R`, `metrics.R`
- Supporting reads: `R/domain_s7.R` (Log5 and S7 classes), `tests/testthat/test-game-simulator.R`, `test-mixed-effects.R`, the test lists of the other in-scope test files, `experiments/registry.json` (EXP-057, EXP-070), and the production callers `models/66,68,70_*.R`.

### Empirical sanity probe (no source edits)

I copied `game_sim.c` to the session scratchpad, built it with `R CMD SHLIB`, and ran 200k games with league-average inputs for both teams (`mlbr_league_pa_rates()`, hook = 22 BF, ghost runner on, TTO off):

| Metric | Sim | MLB reference (approx., not verified here) |
|---|---|---|
| Mean total runs | 9.04 | ~8.6-9.2 (2021-2025) |
| SD of total runs | 4.35 | ~4.4 |
| P(home win), identical teams | **0.499** | ~0.53-0.54 |
| P(home win \| extras) | 0.500 | above 0.5 with the ghost runner |
| P(innings == 19, coin-flip path) | 5e-6 (ghost on) / 6e-4 (ghost off) | n/a |

Run scoring overall looks reasonable. The sim has **no home-field advantage** (see A-04).

### Things I checked that are correct (no finding)

- **Log5 parity, R vs C.** `log5_c` (game_sim.c:12-19) is algebraically the same as the odds-ratio `.log5_rate` (domain_s7.R:228-238). Both reduce to pb(1-l)/(pb(1-l)+(1-p)(1-b)l). Clamps, platoon shifts, BABIP scaling, the hit cap and OUT normalisation match `.build_lineup_cdf_fast` (game_simulator.R:17-57) and `matchup_event_probs` (domain_s7.R:254-293) term by term.
- **`.Call` wiring.** There are 30 arguments, registered as 30 (game_sim.c:396). R passes them in the same order (game_simulator.R:205-219). Bullpen CDFs are sent row-major by slot via `as.numeric(t(cdf))`, which matches `bp_cdf + slot*7`. `PROTECT` count is 9 for 9 PROTECTs. `GetRNGstate/PutRNGstate` bracket every `unif_rand()`. No `error()` is raised between them, so no RNG-state leak. Stack arrays (3x63) are bounded and `tto_idx` is clamped to 2.
- **Walk-off.** The bottom half is skipped when home leads after the top of the 9th (L341). The walk-off target is `a_r - h_r + 1` (L345). Non-HR runs are truncated to the target and all HR runs count (L162-167), which matches Rule 7.01(g)/9.06(f). A sac-fly run cannot score on the third out (L125).
- **Defence side.** `h_def` is applied to the home SP and home bullpen facing the away lineup, and `a_def` the other way round (L300-307, game_simulator.R:164-176). Correct.
- **pitchnet_recalibration is causal.** `cumsum - current` excludes same-day data (pitchnet_recalibration.R:116-118). The season reset is per group. The default `p0` uses the first day's *predicted* mean, which is known before outcomes. No leakage.
- **mixed_effects maths.** The Schall/Harville fixed point is consistent: `rss` is the true ‖y−Wθ‖² because `yty − θ'W'y − θ'Dθ` = ‖e‖² (mixed_effects.R:162), and `df_eff = p + Σ(q_g − λ_g tr C^{gg})` (L164). `post_se = sqrt(σ²_e C^{uu})` is the right prediction-error SD (L214).
- **metrics.** AUC (Mann-Whitney with average ranks), ECE, and multiclass Brier (`Σp² − 2p_true + 1`) are correct.

---

## Findings

Severity: **P0** = wrong money or numbers now · **P1** = likely wrong results or leakage in normal use · **P2** = real defect with bounded blast radius · **P3** = robustness, docs or minor.

There are no P0 findings. I found no memory-safety or UB bug reachable through the public R API.

### P1

**A-01 (P1). Calibration constants are tied to one simulator version with no guard. The live C file is being changed under them.**
- `game_simulator.R:445-450` hard-codes `beta_temp = 0.725` and `hfa_logit = 0.138`. These were fit on a specific GameSimulator build (EXP-070 reports `beta_temp` = 0.7140 for D2 and 0.7384 for E2). The default 0.725 matches **neither** fitted value; it is an unlabelled blend.
- Any change to `game_sim.c` (baserunning, TTO multipliers, hook clamp, or the uncommitted edit seen during this review) shifts the raw `p_mc` distribution. The 2025-fit slope and intercept then silently stop being calibrated. Nothing records which simulator version a calibration belongs to.
- **Fix:**
  1. Add a `SIM_ENGINE_VERSION` constant (C `#define`, returned as an attribute of the `.Call` result) and put it on `mlbr_sim_result`.
  2. Store calibrators as versioned objects (`list(alpha, beta, engine_version, fit_window)`) and make `mlbr_calibrate_sim_probs()` refuse a mismatched engine version.
  3. Set the defaults to the registry values exactly, or require them explicitly.

**A-02 (P1). `statcast_bullpen_fatigue()` returns same-game outcome columns next to lagged features.**
- `game_inputs.R:143-144, 151` emit `bp_pitches_today` and `bp_arms_today`. These are the reliever usage of the game being predicted, which is a post-game outcome.
- The roxygen title says "Zero-leakage" (L103) and lists these columns among the returns (L110-112) without marking them as outcomes. Compare `statcast_game_starts`, which does warn at L35-36.
- `site/data_dictionary/gold.qmd:4325-4326` classifies them as `FEATURE_OR_METADATA`. Any feature-selection step that takes every numeric column (feature screens, xgboost) leaks the result.
- **Fix:** Drop these columns from the return value, or rename them to `outcome_bp_pitches` / `outcome_bp_arms`. Document them as outcomes, like L35-36 does. Add a test asserting that only `*_1d` / `*_3d` columns are returned as features.

### P2

**A-03 (P2). The baserunning model is structurally simplified, which biases state-dependent markets.**
`game_sim.c:120-158`:
- No double plays. A runner on 1st never advances on an out (L123-132).
- A runner on 2nd **always** scores on a single (L142). The real rate is about 60%.
- The 30% sac-fly and 25% 2B→3B rates ignore the out count: no two-out "running on contact".
- No SB/CS, WP/PB, errors, or HBP-specific handling (HBP is folded into BB).

These errors partly cancel in the aggregate (my probe gave 9.04 R/G, SD 4.35). They still distort run-distribution shape and state-dependent quantities: F5 ties (15.2% in the probe), 1st-inning/NRFI, alt totals, and team totals.

**Fix:** Replace the hard-coded transitions with a 24-base-out-state transition table per event (BIP-out → {DP, FC, productive out}, 1B → runner advance by out count), estimated from Retrosheet/Statcast and passed in as a `double[24*7*...]` CDF like the PA CDFs. As a minimum, add GIDP with P ≈ 0.11 per ground-ball out with a runner on 1st and fewer than 2 outs, and make runner-from-2nd-scores-on-1B depend on outs (~0.55 with 0-1 outs, ~0.85 with 2 outs). Recalibrate afterwards (A-01).

**A-04 (P2). The engine has no home-field advantage. `mlbr_simulate_slate` exports uncorrected prices.**
- With identical teams the sim gives P(home) = 0.499 (probe). HFA is added only post hoc in `mlbr_calibrate_sim_probs` (game_simulator.R:472), and only for the full-game moneyline.
- `mlbr_simulate_slate` (L382-402) returns raw `p_home_win`, `p_home_f5`, `p_over_line`, and the team-run means. F5 ML, team totals and K props carry the zero-HFA bias, and the logit shift cannot correct them.
- **Fix:** Model HFA inside the engine, for example a home batting multiplier on 1B/2B/HR (~+2-3% wOBA) applied in `build_lineup_cdf_c` through a cfg slot. Then refit `hfa_logit` toward 0. If that is out of scope, add a calibrated `p_home_win_cal` column to the slate output and document that the other columns are uncalibrated.

**A-05 (P2). The `task` metadata is wrong for three model constructors, which breaks the polymorphic contract.**
- `mlbr_pitch_markov_fit` (pitch_markov.R:192-205) and `mlbr_crossed_re_fit` (mixed_effects.R:227-239) call `new_mlbr_model()` without `task`. `match.arg` then defaults to **"binary"** (model_interface.R:20, 25).
  - The pitch Markov model is multiclass. `mlbr_evaluate()` (model_interface.R:123-134) feeds an N×K matrix into `mlbr_logloss` and errors with a length mismatch.
  - `mlbr_calibrate()` passes its binary gate (L173) and then fails.
  - The crossed-RE LMM is continuous, but `summary()` reports `task=binary`. It also has no `mlbr_predict` method, so `mlbr_evaluate` errors.
- `mlbr_linear_model` (model_interface.R:51-59) documents "`binary` (default for binomial `glm`)" but defaults to `"binary"` for **every** fit, including `lm`. `mlbr_linear_model(lm_fit)` then evaluates with logloss and errors on non-0/1 `y`.
- **Fix:**
  - Pass `task = "multiclass"` (pitch_markov.R:192) and `task = "continuous"` (mixed_effects.R:227).
  - In `mlbr_linear_model`, infer the task when it is missing: `if (inherits(fit,"glm") && family(fit)$family=="binomial") "binary" else "continuous"`.
  - Add `mlbr_evaluate` handling for multiclass using `mlbr_multiclass_logloss/brier`, and add `mlbr_predict.mlbr_crossed_re` (`Xβ + Σ BLUP`, 0 for unseen levels).
  - Add tests for each.

**A-06 (P2). `mlbr_crossed_re_fit` is dense, O(M³) per iteration, and the docs claim otherwise.**
- `mixed_effects.R:98` converts `crossprod(W)` to a dense `as.matrix`. Every iteration then runs a dense `chol` and `chol2inv` (L134-140), only to take the diagonal.
- With pitcher + batter + catcher + park levels, M ≈ 3-4k per season and ~10k+ across the lake. That is 0.1-0.8 GB per matrix and ~10¹⁰-10¹² flops per iteration, for up to 100 iterations.
- The doc (L10-15) claims "sparse … runs in seconds". This conflicts with the Full-Population mandate (CLAUDE.md §2) when it is run lake-wide.
- **Fix:** Keep `C` sparse and use `Matrix::Cholesky(C, LDL=FALSE, perm=TRUE)` with `update()` each iteration (only the diagonal changes). Get diag(C⁻¹) by Takahashi selected inversion, or estimate the traces with Hutchinson probes. Alternatively, delegate to `lme4::lmer` for validation.

**A-07 (P2). The R/C parity test does not cover the C path. Other key sim invariants are untested.**
- `test-game-simulator.R:88-104` checks S7 `matchup_event_probs` against **R** `.build_lineup_cdf_fast`. Nothing compares against C `build_lineup_cdf_c`, which prices every starter PA. A drift in C (for example someone editing `log5_c` or the TTO multipliers) would pass CI.
- Missing tests:
  - 9th-inning walk-off truncation (non-HR margin == 1 when home wins in the bottom of the 9th or later; HR margin ≤ 4)
  - `innings` semantics
  - the `prop_unc` length-`n_sim` path versus length 1
  - TTO index boundaries (BF 9/18)
  - hooks of exactly 1 BF (opener)
  - F5 tie probability
- The speed test `expect_lt(elapsed, 2.0)` (L160-166) is flaky on a loaded 40-core host or in CI.
- **Fix:**
  - Add a debug `.Call` entry, `C_build_lineup_cdf`, exporting the 9×7 CDF, and test it against `.build_lineup_cdf_fast` at 1e-12 tolerance, both with and without TTO multipliers.
  - Add deterministic-CDF tests with degenerate rows (e.g. a row of all-HR, or K=1.0) to check inning and walk-off logic exactly.
  - Gate the timing test behind `skip_on_ci()` or an env var.

### P3

**A-08 (P3). The innings-18 coin flip mislabels and adds a phantom run.**
`game_sim.c:356-360, 369`: after 18 innings it awards +1 run at random and records `innings = 19`, which was never played. Probability is negligible with the ghost runner (5e-6) and 6e-4 without it, but it contaminates `total_runs` and `innings`. **Fix:** Keep simulating with a hard cap of 30 (outcome effectively certain with the ghost runner), or record `innings = 18` and flag `truncated = 1` in a separate output vector.

**A-09 (P3). The epistemic-uncertainty propagation is incomplete, and clamping biases the draws.**
- `game_simulator.R:183-189` draws only **starter** K/BB/HR.
- `BatterProfile@sd_k_rate` and `@sd_hr_rate` (domain_s7.R:113-114) and the bullpen SDs are never used, although the class docs (game_simulator.R:61-66) promise "epistemic talent uncertainty propagation".
- Normal draws clamped with `pmin/pmax` move the mean, for example at k = 0.30 with sd = 0.02 that is fine, but at bb = 0.03 with sd = 0.012 it is not.
- **Fix:** Draw on the logit scale (`plogis(qlogis(p) + rnorm(0, sd/(p(1-p))))`) and either propagate batter SDs or document that only starters are covered.

**A-10 (P3). Global RNG side effect and the default seed shared across games.**
- `game_simulator.R:135`: `set.seed(rng_seed)` overwrites the caller's `.Random.seed`. Use `withr::with_seed()`, or save and restore `.Random.seed`.
- `SimConfig@seed` defaults to `42L` (domain_s7.R:185). Two games built with default configs get identical uniform streams (common random numbers), so cross-game aggregates (parlays, slate P&L variance) are artificially correlated.
- The production scripts (models/66, 68, 70) do set `seed = offset + idx`, so current results are unaffected.
- **Fix:** In `mlbr_simulate_slate`, derive the per-game seed as `hash(game_id, base_seed)` when `config@seed` is the default.

**A-11 (P3). The C entry point does no NA/NaN validation.**
`game_sim.c:186-268` now checks types (uncommitted diff) but not values:
- An `NA_INTEGER` hook makes `sp_bf < INT_MIN` false, so the starter never pitches, silently (L96).
- A NaN rate makes `u <= NaN` false, so every PA is an out (L112-118).
- `(int)cfg[10]` on NaN is undefined behaviour in C (L267-268).

The R wrapper and the S7 validators make these unreachable from the public API, but the test at L208-224 shows direct `.Call` is expected to be guarded. **Fix:** Loop-check `ISNAN`/`NA_INTEGER` on all inputs, require hand ∈ {0,1,2}, hooks ≥ 0, and a monotone non-decreasing bullpen CDF with `row[6]==1`. Also commit the in-flight type-guard diff: at HEAD, `INTEGER()` on a double raises R's own error message, so `test-game-simulator.R:222` would fail on the committed code.

**A-12 (P3). Bullpen handedness and fatigue are fixed.**
- `GameSimulator$initialize` default bullpens are `PitcherProfile(hand="R")` (game_simulator.R:100-101, domain_s7.R:47). Every bullpen PA prices platoon as an RHP, so LHB-heavy lineups get a systematic platoon edge against the pen.
- `mean_bf = 40` is unused for bullpens.
- `statcast_bullpen_fatigue` workload (A-02) is not wired into the engine.
- **Fix:** Use a mixed bullpen: two CDFs (R/L) with a usage share, or a per-slot expected-hand blend.

**A-13 (P3). Bullpen fatigue misses doubleheader game 1.**
`game_inputs.R:158-159`: `g2.game_date < g1.game_date` excludes game 1 of a same-day doubleheader from game 2's workload. **Fix:** Order by `(game_date, game_pk)`, or by first-pitch time, and include earlier same-day games.

**A-14 (P3). The starting-lineup heuristic and switch hitters.**
- `game_inputs.R:84-98` takes the first nine distinct batters. A first-inning injury or pinch-hitter substitution produces a 10th "starter" displacing the real No. 9.
- `bat_hand` comes from the first PA's `stand`, so switch hitters are never `"S"`. Platoon is then priced by the side used against the *starter*, which flips against relievers.
- **Fix:** Use the MLB Stats API boxscore `battingOrder` (already archived in `data/raw/mlb_lineups/`) when available. Map switch hitters via Chadwick/People `bats == 'B'` → `"S"`.

**A-15 (P3). Smaller numerical and robustness items.**
- **mixed_effects.R:134-137, 189-192:** The rank-deficiency fallback adds an *absolute* 1e-8 ridge. With WᵀW diagonals of about n it may not fix a singular X, and a second `chol` failure throws a raw error. Use a relative ridge (`1e-10 * mean(diag(C))`), or drop aliased columns with `qr(X)$pivot[seq_len(rank)]` first. The function also returns `converged = FALSE` silently; add a `warning()`.
- **pitchnet_recalibration.R:78, 210:** `as.Date()` on POSIXct converts in UTC. Night West Coast games whose timestamps are after 00:00 UTC land on the next date, which can create same-day leakage across the date boundary when a date column is a timestamp. Require a `Date` class column or pass `tz = "America/New_York"`.
- **pitchnet_recalibration.R:214:** `actual_col` must be finite for **all** rows, including today's unknown outcomes, which blocks live use. Allow NA `y` on dates that only receive a shift.
- **metrics.R:40-53:** `mlbr_brier` does not check `p ∈ [0,1]`, unlike its logloss counterpart, which clips.
- **game_simulator.R:181-182:** The hook is clamped at 36 BF. That is fine, but note it in the docs.

---

## Concrete Recommendations (priority order)

1. **A-01 and A-07 first.** Version-stamp the engine and calibrators, and add a C↔R CDF parity test before any further `game_sim.c` change. The file is being edited concurrently right now.
2. **A-02.** Remove or rename `bp_pitches_today` / `bp_arms_today`, and fix the data-dictionary classification.
3. **A-05.** Correct `task` in three constructors (a ten-minute fix) and add the multiclass and continuous evaluate paths.
4. **A-03 and A-04.** Add a base-out transition table and in-engine HFA, then **refit EXP-070 calibration** and log the result through `lake_log_experiment()`.
5. **A-06** before any lake-wide crossed-RE run.

## Pros & Cons of the main options

| Option | Pros | Cons |
|---|---|---|
| Empirical 24-state transition tables (A-03) | Data-grounded; fixes DP and productive-out bias; one CDF lookup per event, so C speed is kept | Needs a materialisation script (`R/materialize_*`) and a registry entry; invalidates EXP-070 calibration |
| Minimal GIDP and out-dependent advance patch | Small diff; quick | Still ad hoc constants; partial fix |
| In-engine HFA (A-04) | Fixes all markets (F5, totals, props) coherently | Needs a fitted HFA prior per event type; must refit post-hoc calibration to avoid double counting |
| Post-hoc HFA only (status quo) | Already validated for full-game ML | Leaves F5, team totals and K ladders biased |
| Sparse Cholesky REML (A-06) | Scales to the whole lake | More code; selected inversion is not in base `Matrix` (needs Hutchinson or Takahashi) |
| Delegate to `lme4` | Battle-tested | Heavy dependency; slower on 14M rows |

## Ways to Improve

- Expose `C_build_lineup_cdf` and a deterministic `C_sim_half_inning` debug entry for unit testing with degenerate CDFs.
- Return the per-sim `p_home_win` Monte Carlo SE *and* the calibrated probability in `mlbr_simulate_slate` so downstream EV code cannot use raw probabilities by accident.
- Save a run-environment audit (R/G, SD, NRFI rate, F5 tie rate, extra-inning share against 2023-2025 actuals) as `models/*.parquet` plus a `theme_cyber()` PNG with every engine version, following the CLAUDE.md §3 asset invariant.
- Log engine-version changes and the recalibration as an `EXP-07x` entry in `experiments/registry.json`.
