# `EXP-079` (`Sim-v4`: Pitch-Count & Hook-Hazard Coupled C99 Monte Carlo Simulator) — `/goal` Prompt

> **How to run:** Start a fresh `/goal` session rooted in `/mnt/storage/Rprojects/mlbr` and invoke `/goal docs/goals/exp079_sim_v4_hook_coupled.md`.

```markdown
You are executing flagship Q-CRISP study **EXP-079 (`Sim-v4`: Pitch-Count & Hook-Hazard Coupled C99 Neural Monte Carlo Game Simulator, `mlbr v0.4.0`)** in `/mnt/storage/Rprojects/mlbr` on `cbwdellr720`.

### Mandatory First Steps
1. Read `AGENTS.md`, `CLAUDE.md`, `ROADMAP.md`, `pkg/mlbr/AGENTS.md`, `pkg/mlbr/src/game_sim.c`, `pkg/mlbr/R/game_simulator.R`, `pkg/mlbr/R/domain_s7.R`, `.agents/skills/qcrisp-study/SKILL.md`, and `.agents/skills/kb-research/SKILL.md`.
2. Create a short-lived feature worktree off up-to-date `main`:
   `git worktree add ../mlbr-exp079-sim-v4 -b exp/079-sim-v4 main`
3. Use `mlbr::default_lake()`, `SET memory_limit = '12GB';`, and `on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)`. Never hardcode paths.

---

### Core Scientific & Engineering Question
`mlbr v0.3.0` (`c99-v3.0`) draws a static starter batters-faced limit (`BF_hook`) independent of pitch count, score state, or mid-game runs allowed. **Does coupling C99 `GameSimulator` (`c99-v4.0`) to dynamic pitch-count accumulation per PA, within-game TTO decay, empirical quadratic pitch-count hook hazard (`pitches_so_far`, `I((pitches - 60)^2)`, `runs_allowed`, `score_diff`, `inning`), and leverage-tiered bullpen handoffs beat `c99-v3.0` on locked `2026` full-game win probability, totals CRPS, and starter IP/K distributions?**

---

### PHASES & VERIFICATION LOOPS

#### PHASE 1: `/srv/kb` Literature, Empirical Calibration & Spec (`specs/79_sim_v4_pitch_count_hook_engine.md`)
1. Query `/srv/kb/tools/kb_search.py` for baseball Markov/Monte Carlo game simulation, times-through-the-order (TTO) penalty, and starter pull-timing papers.
2. Fit strictly causal (`2021–2024` train / `2025` val; zero `2026` leakage) empirical parameters from `v_statcast_features`:
   - Pitches-per-PA mean & dispersion conditional on PA outcome (`SO`, `BB`, `HR`, `1B`, `2B`, `3B`, `OUT`).
   - Empirical TTO (`1st/2nd/3rd+`) log-odds shift on `SO`, `BB`, `HR`, and `BIP`.
   - End-of-inning & mid-inning managerial hook-hazard logit (`pitches_so_far`, `(pitches_so_far - 60)^2`, `inning`, `runs_allowed`, `abs(score_diff)`, `tto`).
3. Author `specs/79_sim_v4_pitch_count_hook_engine.md` defining exact C99 state transitions, backward compatibility with `c99-v3.0`, `1e-12` C-vs-R parity contract, and pre-registered date-clustered 4,000-rep bootstrap gate on all `2,429` locked `2026` games.

#### PHASE 2: C99 `c99-v4.0` Implementation (`pkg/mlbr v0.4.0`) & Unit Tests
1. Extend `SimConfig` (`pkg/mlbr/R/domain_s7.R`) with `sim_mode = c("pa_v3", "pitch_hook_v4")` (default `"pa_v3"` for 100% backward compatibility) + hook/TTO/leverage-bullpen parameters.
2. Implement `c99-v4.0` in `pkg/mlbr/src/game_sim.c` and matching R reference in `pkg/mlbr/R/game_simulator.R`.
3. Add deterministic `1e-12` C-vs-R parity tests + invariant tests in `pkg/mlbr/tests/testthat/test-game-simulator.R`.
4. Bump `pkg/mlbr/DESCRIPTION` to `0.4.0`, install `R CMD INSTALL pkg/mlbr`, and verify `devtools::test("pkg/mlbr")` + `R CMD check --no-manual --no-vignettes` (`0/0/0`).

#### PHASE 3: Locked `2026` Full-Season Benchmark (`models/79_sim_v4_benchmark.R`, `--smoke` & `--full`)
1. Run head-to-head `c99-v4.0` vs. `c99-v3.0` across all `2,429` locked `2026` regular-season games (strictly causal pre-game inputs).
2. Evaluate Win Prob LogLoss/Brier, Full-Game & F5 Totals RMSE/CRPS, and Starter IP/K CRPS with 4,000-rep date-clustered bootstrap 95% CIs.
3. Materialize Gold ZSTD Parquets (`data/processed/exp079_sim_v4_*.parquet`) and 3 Dark Cyber 4-asset figures (`fig_79_sim_v4_hook_curves`, `fig_79_sim_v4_k_ip_calibration`, `fig_79_sim_v4_2026_delta`).

#### PHASE 4: Registry, ADR, Study + Lab Parity, Audit & Full Gate
1. Log `EXP-079-SIM-V4-PITCH-HOOK-ENGINE`, append ADR to `DECISIONS.md`, update `ROADMAP.md` & `CLAUDE_HANDOFF.md`.
2. Author matching Q-CRISP Study + runnable Lab + rendered Lab guide (next sequential number, 1:1 parity).
3. Run independent read-only audit, fix findings, run full verification (`proof_lake`, `proof_crosswalks`, `R CMD check 0/0/0`, `make guardrails`, `pytest`, `generate_agent_manifest`, `quarto render site/`), merge to `main`, remove worktree, and report in the 3-part mentoring format.
```
