# `EXP-081` (`Live Market Microstructure & "Hot-Arm" Behavioral Overreaction`) — `/goal` Prompt

> **How to run:** Start a fresh `/goal` session rooted in `/mnt/storage/Rprojects/mlbr` and invoke `/goal docs/goals/exp081_hot_arm_microstructure.md`.

```markdown
You are executing flagship Q-CRISP study **EXP-081 (`Live Prediction-Market Microstructure & "Hot-Arm" Behavioral Overreaction`)** in `/mnt/storage/Rprojects/mlbr` on `cbwdellr720`.

### Mandatory First Steps
1. Read `AGENTS.md`, `CLAUDE.md`, `ROADMAP.md`, `DECISIONS.md` (`ADR-021` privacy rule & `ADR-075` 2026 H2 freeze), `.agents/skills/qcrisp-study/SKILL.md`, and `.agents/skills/kb-research/SKILL.md`.
2. Create a short-lived feature worktree off up-to-date `main`:
   `git worktree add ../mlbr-exp081-hot-arm-microstructure -b exp/081-hot-arm-microstructure main`
3. **CRITICAL CONSTRAINTS:**
   - **Zero 2026 H2 tuning:** Do NOT touch or re-tune production `R/live_kprop_paper_trader.R` hyperparameters. This is a diagnostic & structural alpha-attribution study.
   - **Strict `ADR-021` Privacy:** Never write raw Kalshi or Polymarket prices/order books into `data/gold/` or `site/`; export only aggregated summary curves, overreaction ratios, and basis-point markouts.
   - Use `mlbr::default_lake()`, `SET memory_limit = '12GB';`, and `on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)`.

---

### Core Scientific Question
Behavioral finance documents "hot-hand" overreaction in live sports markets. Using our `2026` 1-minute Kalshi `KXMLBKS` & `KXMLBGAME` candles (and archived Polymarket MLB markets where aligned) joined to exact Statcast inning-end timestamps:
1. **Do live `KXMLBKS` bettors systematically overreact to 2-K and 3-K innings relative to a rational conjugate Bayesian / `PitchNet v2.1` posterior (`Overreaction Ratio = Δp_mkt / Δp_Bayes > 1.0`)?**
2. **What exact fraction of our proven `K5 NO_Only` live alpha (`+14% to +23%` ROI) comes from post-burst behavioral overreaction vs. starter hook-hazard mispricing?**
3. **Does `KXMLBGAME` exhibit analogous early-inning (`Inn 1–3`) multi-run overreaction relative to `GameSimulator` rational Win Expectancy shifts?**

---

### PHASES & VERIFICATION LOOPS

#### PHASE 1: `/srv/kb` Literature & Spec (`specs/81_hot_arm_market_microstructure.md`)
1. Query `/srv/kb/tools/kb_search.py` (`--topic prediction-markets` and `--topic baseball`) for hot-hand fallacy, live sports-betting overreaction, and prediction-market microstructure papers.
2. Author `specs/81_hot_arm_market_microstructure.md` defining the event-study windows (`t-2m` to `t+30m` + settlement), rational Bayesian benchmark (`Δp_Bayes`), `Overreaction Ratio`, and 4,000-rep date-clustered bootstrap CIs.

#### PHASE 2: Full-Population Event Study (`models/81_hot_arm_market_microstructure.R`, `--smoke` & `--full`)
1. Align `2026` 1-minute `KXMLBKS` candles (and `KXMLBGAME` / Polymarket where available) to Statcast inning-end timestamps.
2. Compute impulse-response curves (`Δp_mkt` vs. `Δp_Bayes`) stratified by inning K burst (`0 K`, `1 K`, `2 K`, `3 K`), pitch count, spread, and 20-minute volume.
3. Decompose `K5 NO_Only` settlement markout into post-burst overreaction vs. baseline hook-hazard mispricing.
4. Materialize `ADR-021`-compliant aggregated Gold ZSTD Parquets (`data/processed/exp081_hot_arm_*.parquet`) and 3 Dark Cyber 4-asset figures (`fig_81_hot_arm_impulse_response`, `fig_81_overreaction_ratio_by_inning`, `fig_81_alpha_attribution_markout`).

#### PHASE 3 & 4: Registry, ADR, Study + Lab Parity, Audit & Full Gate
1. Log `EXP-081-HOT-ARM-MARKET-MICROSTRUCTURE`, append ADR to `DECISIONS.md`, update `ROADMAP.md` & `CLAUDE_HANDOFF.md`.
2. Author matching Q-CRISP Study + runnable Lab + rendered Lab guide (next sequential number, 1:1 parity).
3. Run independent read-only `sabermetrics-method-auditor` (verifying `ADR-021` compliance & zero leakage), pass full verification gate (`proof_lake`, `proof_crosswalks`, `make guardrails`, `pytest`, `generate_agent_manifest`, `quarto render site/`), merge to `main`, remove worktree, and report in the 3-part mentoring format.
```
