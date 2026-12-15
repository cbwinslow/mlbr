# `EXP-080` (`Sequencing Entropy+`: Counterfactual Pitch Sequencing & Information-Theory Run Value) — `/goal` Prompt

> **How to run:** Start a fresh `/goal` session rooted in `/mnt/storage/Rprojects/mlbr` and invoke `/goal docs/goals/exp080_sequencing_entropy_plus.md`.

```markdown
You are executing flagship Q-CRISP study **EXP-080 (`Sequencing Entropy+`: Counterfactual Pitch Sequencing & Information-Theory Run Value)** in `/mnt/storage/Rprojects/mlbr` on `cbwdellr720`.

### Mandatory First Steps
1. Read `AGENTS.md`, `CLAUDE.md`, `ROADMAP.md`, `.agents/skills/qcrisp-study/SKILL.md`, and `.agents/skills/kb-research/SKILL.md`.
2. Create a short-lived feature worktree off up-to-date `main`:
   `git worktree add ../mlbr-exp080-sequencing-entropy -b exp/080-sequencing-entropy main`
3. Use `mlbr::default_lake()`, `SET memory_limit = '12GB';`, and `on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)`. Never hardcode paths.

---

### Core Scientific Question
Using `PitchNet v2.1`'s calibrated `next_pitch` entropy (`pn21_next_entropy`, `pn21_next_top1_p`) and conditional outcome heads (`pn21_p_swing`, `pn21_p_whiff`, `pn21_p_cs`, `pn21_ewoba_bip`) across all `2020–2026` Statcast pitches (`~4.5M` pitches):
1. **How many runs per 100 pitches do MLB pitchers/catchers leave on the table via predictability vs. suboptimal pitch selection?**
2. **Is repertoire-normalized `Sequencing Entropy+` / `Sequencing IQ+` a sticky YoY skill, how much variance belongs to pitcher vs. catcher, and does it predict locked `2026` OOS run prevention (`K-BB%`, `FIP`, TTO decay) above `Stuff+` / `PitchNet v2.1`?**

---

### PHASES & VERIFICATION LOOPS

#### PHASE 1: `/srv/kb` Literature & Spec (`specs/80_sequencing_entropy_counterfactual.md`)
1. Query `/srv/kb/tools/kb_search.py` for pitch sequencing entropy, mixed-strategy Nash equilibria in baseball, and counterfactual pitch-selection papers.
2. Author `specs/80_sequencing_entropy_counterfactual.md` specifying:
   - Arsenal-size- and count-normalized `Sequencing Entropy+` (controlling for number of active pitches so 2-pitch relievers aren't penalized artificially against 6-pitch starters).
   - Counterfactual expected pitch run value $\widehat{\text{RV}}(k \mid h_{t-1})$ and optimal-selection gap (`Sequencing IQ+`) with positivity/support checks (restricted strictly to pitches in the pitcher's own repertoire with $\ge 5\%$ usage).
   - `lme4` mixed-effects variance decomposition (`pitcher + catcher + pitcher:catcher`), split-half reliability, YoY stability, and locked `2026` OOS predictive gate (`4,000`-rep player-clustered bootstrap).

#### PHASE 2: Full-Population Pipeline (`models/80_sequencing_entropy_plus.R`, `--smoke` & `--full`)
1. Compute full-population (`2020–2026`) `Sequencing Entropy+` and `Sequencing IQ+` leaderboards and battery variance decomposition.
2. Run locked `2026` OOS incremental validation (`M0` Marcel + `PitchNet v2.1` Stuff vs. `M1` + `Sequencing Entropy+` / `Sequencing IQ+`).
3. Materialize Gold ZSTD Parquets (`data/processed/exp080_sequencing_entropy_*.parquet`) and 3 Dark Cyber 4-asset figures (`fig_80_entropy_count_heatmap`, `fig_80_battery_variance_stickiness`, `fig_80_sequencing_oos_delta`).

#### PHASE 3 & 4: Registry, ADR, Study + Lab Parity, Audit & Full Gate
1. Log `EXP-080-SEQUENCING-ENTROPY-PLUS`, append ADR to `DECISIONS.md`, update `ROADMAP.md` & `CLAUDE_HANDOFF.md`.
2. Author matching Q-CRISP Study + runnable Lab + rendered Lab guide (next sequential number, 1:1 parity).
3. Run independent read-only `sabermetrics-method-auditor`, resolve all findings, pass full verification gate (`proof_lake`, `proof_crosswalks`, `make guardrails`, `pytest`, `generate_agent_manifest`, `quarto render site/`), merge to `main`, remove worktree, and report in the 3-part mentoring format.
```
