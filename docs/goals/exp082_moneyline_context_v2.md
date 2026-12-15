# `EXP-082` (`Historical Moneyline Spine v2`: Catcher Framing + Bullpen Availability + Travel/Rest) — `/goal` Prompt

> **How to run:** Start a fresh `/goal` session rooted in `/mnt/storage/Rprojects/mlbr` and invoke `/goal docs/goals/exp082_moneyline_context_v2.md`.

```markdown
You are executing Q-CRISP study **EXP-082 (`Historical Moneyline Spine v2`: Catcher Framing, Role-Based Bullpen Availability & Travel/Rest on the 22,763-Game Rolling Spine)** in `/mnt/storage/Rprojects/mlbr` on `cbwdellr720`.

### Mandatory First Steps
1. Read `AGENTS.md`, `CLAUDE.md`, `ROADMAP.md`, `specs/63_lineup_woba_platoon.md`, `specs/64_split_platoon.md`, `.agents/skills/qcrisp-study/SKILL.md`, and `.agents/skills/kb-research/SKILL.md`.
2. Create a short-lived feature worktree off up-to-date `main`:
   `git worktree add ../mlbr-exp082-moneyline-context-v2 -b exp/082-moneyline-context-v2 main`
3. Use `mlbr::default_lake()`, `SET memory_limit = '12GB';`, and `on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)`. Never hardcode paths.

---

### Core Scientific Question
Our `22,763`-game historical rolling moneyline spine (`v_game_spine_history`, `v_game_spine_form`, `v_game_spine_lineup`, `v_game_spine_splits`) models starting pitching, lineups, and platoon splits but omits three canonical Tier-3 contextual edges: **catcher framing (`EXP-012`, attenuated by `2026` ABS per `EXP-059`)**, **role-based bullpen pitch-count fatigue (`1d/2d/3d` rolling availability)**, and **cross-timezone travel/rest (`EXP-022`)**. Do these strictly causal (`d < game_date`) features reduce multi-season rolling OOS (`2016–2025`) AND locked `2026` OOS moneyline LogLoss under a 4,000-rep date-clustered bootstrap gate?

---

### PHASES & VERIFICATION LOOPS

#### PHASE 1: `/srv/kb` Literature & Spec (`specs/82_moneyline_context_v2.md`)
1. Query `/srv/kb/tools/kb_search.py` for catcher framing value, bullpen workload/fatigue, and MLB travel/circadian jetlag papers.
2. Author `specs/82_moneyline_context_v2.md` defining strictly `d < game_date` SQL derivations for:
   - Catcher rolling EB framing (`csaa_pitch` differential, plus `is_abs_2026` interaction term).
   - Team bullpen availability (top-3 leverage relievers' pitches in last 1d/2d/3d & back-to-back flags).
   - Haversine travel km from prior game stadium, timezone shift `abs(delta_tz)`, and consecutive days without an off-day.
   - Nested ablation ladder (`Base EXP-063` → `+Framing` → `+Bullpen` → `+Travel/Rest` → `Full`) with pre-registered 4,000-rep date-clustered bootstrap gate.

#### PHASE 2: Full-Population Pipeline (`models/82_moneyline_context_v2.R`, `--smoke` & `--full`)
1. Compute strictly causal contextual features across the full `22,763`-game spine (`2015–2026`).
2. Evaluate rolling OOS (`2016–2025`) and locked `2026` OOS LogLoss, Brier, AUC, and calibration slope.
3. Materialize Gold ZSTD Parquets (`data/processed/exp082_moneyline_context_*.parquet`) and 3 Dark Cyber 4-asset figures (`fig_82_context_ablation_delta`, `fig_82_framing_abs_attenuation`, `fig_82_bullpen_travel_effects`).

#### PHASE 3 & 4: Registry, ADR, Study + Lab Parity, Audit & Full Gate
1. Log `EXP-082-MONEYLINE-CONTEXT-V2`, append ADR to `DECISIONS.md`, update `ROADMAP.md` & `CLAUDE_HANDOFF.md`.
2. Author matching Q-CRISP Study + runnable Lab + rendered Lab guide (next sequential number, 1:1 parity).
3. Run independent read-only `sabermetrics-method-auditor`, resolve all findings, pass full verification gate (`proof_lake`, `proof_crosswalks`, `make guardrails`, `pytest`, `generate_agent_manifest`, `quarto render site/`), merge to `main`, remove worktree, and report in the 3-part mentoring format.
```
