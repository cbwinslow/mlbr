# `EXP-078` (`PECOTA-Bio v2`: Competing-Risks Collapse, Start-by-Start Velocity Slope & `ISO` Bridge) — `/goal` Prompt

> **How to run:** Start a fresh `/goal` session rooted in `/mnt/storage/Rprojects/mlbr` and invoke `/goal docs/goals/exp078_pecota_bio_v2.md`.

```markdown
You are executing Q-CRISP study **EXP-078 (`PECOTA-Bio v2`: Competing-Risks Injury vs. Skill Collapse, Start-by-Start Velocity Slope & Hawk-Eye ISO Bridge)** in `/mnt/storage/Rprojects/mlbr` on `cbwdellr720`.

### Mandatory First Steps
1. Read `AGENTS.md`, `CLAUDE.md`, `ROADMAP.md`, `specs/77_pecota_bio_aging_cliffs.md`, `DECISIONS.md` (`ADR-076`), `.agents/skills/qcrisp-study/SKILL.md`, and `.agents/skills/kb-research/SKILL.md`.
2. Create a short-lived feature worktree off up-to-date `main`:
   `git worktree add ../mlbr-exp078-pecota-bio-v2 -b exp/078-pecota-bio-v2 main`
3. Use `mlbr::default_lake()`, `SET memory_limit = '12GB';`, and `on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)`. Never hardcode paths.
4. Keep the 2026 H2 `KXMLBKS` live betting split 100% untouched.

---

### Core Scientific Question
`EXP-077` (`ADR-076`) showed directional gains across all primary tasks (`REJECTED` on 1-season MDE) and a statistically significant `-22.8 bps` RMSE reduction on Hitter `ISO` (`p=0.988`), while revealing two structural bottlenecks:
1. Combining **acute workload/IL collapse** (`BF/PA <= 50%`) and **healthy skill decline** (`>= 1 SD` drop) into one binary cliff mixes two distinct physical mechanisms.
2. Coarse H2-minus-H1 velocity differences miss start-by-start fatigue slopes and arsenal-shift compensation.

**Does decomposing `t+1` into competing risks (`S0` Healthy Stable, `S1` Workload/IL Collapse, `S2` Healthy Skill Cliff) with start-by-start OLS velocity slope, arm-angle drift slope, pitch-mix Jensen-Shannon divergence, and month-by-month bat-speed slope beat `M0` Marcel on locked `2026` OOS — and does a clean Hawk-Eye `ISO` bridge (`bat_speed + blast_rate + swing_length`, excluding pitcher-trained `PitchNet v2.1`) pass a strict clustered gate?**

---

### PHASES & VERIFICATION LOOPS

#### PHASE 1: `/srv/kb` Literature & Spec (`specs/78_pecota_bio_v2_competing_risks.md`)
1. Query `/srv/kb/tools/kb_search.py` for competing-risks survival/multinomial hazard models and pitcher intra-season velocity-slope / workload-injury literature.
2. Author `specs/78_pecota_bio_v2_competing_risks.md` pre-registering:
   - Exact mutually exclusive 3-state outcome (`S0`, `S1`, `S2`) with `SD_train` frozen on `train`.
   - Start-by-start OLS velocity slope (`v_ff_slope_per_30d`), late-season velocity trough (`v_ff_last5_minus_season`), arm-angle slope, and pitch-mix JSD (H2 vs. H1) for pitchers (`2020–2026`).
   - Month-by-month bat-speed slope, `bat_speed_p90`, `fast_swing_rate` (`>= 75 mph`), and blast/squared-up trends for hitters (`2023–2026`).
   - Nested Ridge multinomial ladder (`M0`, `M1_BioTraj`, `M3_Full`) + dedicated Hitter `ISO` Bridge (`M0_Marcel_ISO` vs. `M1_Bio_ISO`, explicitly excluding pitcher-trained `PitchNet v2.1` per `ADR-076`).
   - Pre-registered 4,000-rep player-clustered bootstrap gate (`95% CI hi < 0`) on locked `2026` OOS.

#### PHASE 2: Full-Population Pipeline (`models/78_pecota_bio_v2_competing_risks.R`, `--smoke` & `--full`)
1. Implement `--smoke` (`< 25s`, writes to `tempdir()`) and `--full` (100% full-population).
2. Materialize Gold ZSTD Parquets:
   - `data/processed/exp078_pecota_bio_v2_pitcher_oos_2026.parquet`
   - `data/processed/exp078_pecota_bio_v2_hitter_oos_2026.parquet`
   - `data/processed/exp078_pecota_bio_v2_summary.parquet`
3. Produce 3 Dark Cyber 4-asset figures (`.png` 300 DPI, `.rds < 5 MB` with `force()`, `.parquet`, native `plotly::plot_ly()` `.html`):
   - `fig_78_competing_risks_calibration` (separate `S1` Workload Collapse vs. `S2` Healthy Skill Cliff calibration)
   - `fig_78_velo_slope_trajectories` (start-by-start velocity slope & pitch-mix JSD risk curves)
   - `fig_78_iso_power_bridge` (Hawk-Eye `M1_Bio_ISO` vs. `M0` Marcel `ISO` 2026 OOS error reduction + player hover)

#### PHASE 3: Study 75 + Lab 75 Parity, Registry, ADR-077 & Independent Audit
1. Log `EXP-078-PECOTA-BIO-V2-COMPETING-RISKS` via `mlbr::lake_log_experiment()` with honest verdict.
2. Append `ADR-077` to `DECISIONS.md`; update `ROADMAP.md` and `CLAUDE_HANDOFF.md`.
3. Author Study 75 (`site/analyses/75_pecota_bio_v2_competing_risks.qmd`), Lab 75 (`workbooks/lab75_pecota_bio_v2_competing_risks.R` + `site/workbooks/lab75_pecota_bio_v2_competing_risks.qmd`), wire into `site/_quarto.yml`, `site/gallery.qmd`, `site/AGENTS.md`, `AGENTS.md` (`75/75` parity).
4. Run independent read-only `sabermetrics-method-auditor` subagent; resolve all findings.

#### PHASE 4: Full Verification Gate, Merge & Clean Closeout
- Run `Rscript R/proof_lake.R` (`36/36`), `mlbr::proof_crosswalks()` (`5/5`), `make guardrails` (`0` violations), `pytest tests/` (all pass).
- Merge `exp/078-pecota-bio-v2` into `main`, remove worktree and branch, then on `main` run `Rscript R/generate_agent_manifest.R` (`6/6`, `75/75` parity) and `quarto render site/` (exit 0), commit rendered `site/docs/`, and report in the mandatory 3-part mentoring format.
```
