# `mlbr` 6-Loop Goal-Seek Looper & Multi-Model Delegation Standard

> **Purpose:** Standard operating loop for every flagship `/goal` execution in `mlbr`. Designed for **maximum scientific quality, proactive self-improvement, token-disciplined free-tier delegation, and explicit 5-tier macro integration** rather than rushing to a bare-minimum pass.

---

## The 6 Mandatory Loops Inside Every `/goal`

```
[1. KB + OpenAlex Research] -> [2. Spec + Build + Smoke/Full]
             ^                              |
             | (if rejected / hard)         v
[6. Higher-Model Escalation] <- [3. Free-Tier 2nd-Opinion Review]
                                            |
                                            v
[5. Macro 5-Tier Impact]   <-  [4. Proactive Improvement & Cleanup]
```

### Loop 1 — `/srv/kb` & Cross-Disciplinary Research Loop
- Always query `/srv/kb/tools/kb_search.py` (hybrid RRF + `--boost-citations`) across relevant topics (`baseball`, `methods`, `prediction-markets`, `finance-quant`, `ai-ml`) before authoring `specs/<NN>_*.md`.
- When hitting a hard or rejected gate, search OpenAlex cross-disciplinary domains (fluid dynamics, biomedical survival, conformal prediction, market microstructure) rather than repeating naive baseball-only queries.

### Loop 2 — Spec → Build → Deterministic Verification Loop
- Author `specs/<NN>_*.md` first with exact mathematical formulas, zero-leakage chronological splits, and pre-registered clustered bootstrap gates (`4,000` replicates).
- Build `models/<NN>_*.R` supporting `--smoke` and `--full`; run `--smoke` first, then `--full` on 100% of the lake population (never arbitrary subsamples).
- Produce 3 Dark Cyber 4-asset figures (`.png`, `.rds`, `.parquet`, `.html` via native `plotly::plot_ly()`), Gold ZSTD Parquets, Q-CRISP Study + runnable Lab (`1:1` parity), ADR, and `experiments/registry.json` entry.

### Loop 3 — Free-Tier Second-Opinion Review Loop (`$0` Cost)
- Delegate an independent methodology/leakage/code review via `python/tools/free_model_router.py`:
  - **`--task audit`** (`opencode/deepseek-v4.1-flash-free` → `opencode/muse-ember-1.1-free` → OpenRouter `recursive/flint-v1.1:free` → `z-ai/glm-5.3:free`).
  - **`--task review`** (`opencode/muse-ember-1.1-free` → `opencode/deepseek-v4.1-flash-free` → `opencode/subq-savant-1.4-free`).
- Keep prompts compact (`<= 12,000` chars) so free-tier reasoning tokens go into deep critique rather than boilerplate. Retired: `opencode/nemotron-3-ultra-free`.

### Loop 4 — Proactive Improvement & Shared-Infra Loop
- Never ignore non-blocking audit caveats or code smells. Fix any subtle leakage fallbacks, collinearity traps, dead code, or missing edge-case guards immediately and re-run `--full`.
- Whenever a reusable mathematical primitive emerges (e.g., `mlbr_correlated_kelly()`, `mlbr_evalue_betting_test()`, `mlbr_crossed_re_fit()`), promote it into `pkg/mlbr` with unit tests (`0/0/0` `R CMD check`).

### Loop 5 — Macro 5-Tier Cross-Impact Analysis Loop
- Explicitly trace how the study's validated (or rejected) finding propagates across all 5 tiers of `mlbr`:
  1. **Tier 1 (Atomic Pitch Telemetry):** Silver Parquet / `Stuff+` / `PitchNet v2.1`
  2. **Tier 2 (Player Projections):** `Marcel` / `PECOTA-Bio` (`S1`/`S2` competing risks, `ISO`)
  3. **Tier 3 (Team & Context):** BaseRuns / Park / Defense / ABS Framing (`0.73x`)
  4. **Tier 4 (Game Simulation):** `c99-v4.0` (`GameSimulator` + `mlbr_run_env_mult()`)
  5. **Tier 5 (Prediction Markets):** `mlbr_price_game_slate()` (Correlated Uncertainty-Aware Kelly + Foucault microstructure guard + Shafer `mlbr_evalue_betting_test()`)

### Loop 6 — Model-Tier Escalation Loop (Hard Problems)
- **Fast / Mechanical Tier (`gemini-4-hydrogen` / `flash` / `flash_lite`):** Mechanical linting, test runs, doc syncing, simple schema lookups. *(Note: Hydrogen is the lightweight fast tier, NOT the deep-reasoning escalation tier.)*
- **Default Builder Tier (`Orchestrator / Neon` / `inherit`):** Standard end-to-end Q-CRISP execution and package engineering.
- **Higher-Level Escalation Tier (`pro` / `Carbon` via `invoke_subagent(..., Model="pro")`):** Escalate here when a mathematical derivation is genuinely subtle, a pre-registered gate fails unexpectedly, or a multi-tier architectural redesign is required.
