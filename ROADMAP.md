# MLBR Strategic Roadmap & Research Task List

> Canonical living plan for the **5-Tier Hierarchical MLB Quantitative Platform**
> (`Atomic Pitch Telemetry → Player Projections → Team BaseRuns → Game Simulation → Prediction Market Valuation`).
> Last updated: **2026-12-14** (`main @ c77b0d8`).

---

## 1. Platform Health Snapshot (5-Tier Audit)

| Tier | Production Engine | Grade | Verified State | Key Next Upgrade |
|:---|:---|:---:|:---|:---|
| **1. Atomic Pitch Telemetry & Neural** | `v_statcast_features` (14.64M pitches, NULL-clean, ZSTD, `36/36` proofs) + **PitchNet v2.1** (`model_v21.py`, pure-ONNX, live-vs-Silver `< 0.0025`) | **A** | Production-ready; atomic `materialize_v21.py`, `max_len=128` chunking | Add pitcher/batter latent embeddings & counterfactual pitch-sequencing study (`#3` below) |
| **2. Player Projections** | `EXP-004` (Marcel), `EXP-007` (PECOTA k-NN + ZiPS 5-yr + KKT M5), `EXP-073` (Marcel + PitchNet v2.1 OLS + OAA: `7.06 W` RMSE / `R² = 0.625` on 2026) | **B+** | Strong baseline | Upgrade PECOTA/ZiPS aging & cliff models with Hawk-Eye biomechanics + `PitchNet v2.1` (`#1` below) |
| **3. Team BaseRuns & Context** | `EXP-006/008/012/013/024` + `EXP-061..064` (`22,763`-game rolling moneyline spine) | **A-** | Clean historical spine | Add catcher framing (`EXP-012`), role-based bullpen availability, and travel/timezone fatigue (`EXP-077`) |
| **4. Game Monte Carlo Simulator** | **C99 `GameSimulator v3.0`** (`pkg/mlbr/src/game_sim.c`, `mlbr v0.3.0`, `1e-12` C-vs-R parity) | **A-** | Empirical 2021–2025 Retrosheet GIDP & baserunning | Re-run `EXP-073` 2027 forecast on `c99-v3.0` pre-Opening Day; build pitch-count & hook-coupled `Sim-v4` (`#2` below) |
| **5. Prediction Markets** | Live `KXMLBKS` `K5` (`M4` + `PitchNet v2.1` + `C99`) + daily ingest timer (`mlbr-live-timestamps-ingest.timer`) + EOD settler | **A** | Proven positive alpha (`+13.98%` to `+23.02%` ROI at `+1c`) | **Freeze 2026 H2 tuning**; run 2027 H1 live paper trading, then re-gate `EXP-076` quadratic hook hazard (`I((pitches - 60)^2)`) |

---

## 2. Four Bold, Publishable MLB Research Initiatives (Flagship Q-CRISP Queue)

Each study combines our 14.64M-pitch lake, `PitchNet v2.1`, C99 simulator, and the local OpenAlex/BP Knowledge Base (`/srv/kb`, `5,209` docs / `105,627` chunks / `3,790` formulas) to add genuinely new findings to open sabermetrics:

- [x] **Idea #1 — `PECOTA-Bio`: Biomechanics-Conditioned Aging & Performance-Cliff Prediction (Tier 2, `EXP-077` / `ADR-076` / Study 74)**
  - *Question:* Do Hawk-Eye bat-speed decay, swing-length drift, arm-angle drift, and fastball extension loss predict next-season performance cliffs and IL stints **12 months before box-score stats drop**?
  - *Result (2026-12-15):* Primary pre-registered gate **`REJECTED`** on locked 2026 OOS (`n=523` pitchers, `n=393` hitters; 4,000-rep player-clustered bootstrap): point estimates improved on every primary task (Pitcher `K-BB%` `M3` `-3.96 bps`, Hitter `wOBA` `M1` `-6.10 bps`, `p=0.928`; Cliff AUC `0.586→0.596` pitchers, `0.671→0.681` hitters), but 1-season clustered MDEs span zero. **Validated secondary discovery:** Full `M3` significantly improves Hitter `ISO (t+1)` RMSE by `-22.8 bps` (`0.0410→0.0387`, 95% CI `[-43.1, -2.56]`, `p=0.988`). Re-gate on multi-season `2026+2027` OOS.
- [ ] **Idea #2 — `Sim-v4`: Pitch-Count & Hook-Hazard Coupled Neural Monte Carlo Game Simulator (Tier 1 → Tier 4)**
  - *Question:* Does coupling `GameSimulator` to dynamic pitch-count accumulation, TTO decay, empirical hook hazard (`I((pitches - 60)^2)`), and bullpen handoffs beat static PA-level `c99-v3.0` on full-game win probability, totals, and live win-expectancy curves?
- [ ] **Idea #3 — Counterfactual Pitch Sequencing & Information-Theory Value (`Sequencing Entropy+`, Tier 1)**
  - *Question:* Using `PitchNet v2.1`'s calibrated `next_pitch` entropy (`pn21_next_entropy`) and conditional `P(whiff|swing)` / `P(cs|take)` / `xwOBA` heads, how many runs per 100 pitches do MLB pitchers/catchers leave on the table via predictability vs. suboptimal pitch selection, and is "Sequencing IQ+" a sticky YoY skill?
- [ ] **Idea #4 — Live Prediction-Market Microstructure & "Hot-Arm" Behavioral Overreaction (Tier 5)**
  - *Question:* Testing `/srv/kb`'s "hot arm" behavioral finance literature on `627M` Polymarket rows + 1-minute 2026 Kalshi `KXMLBKS`/`KXMLBGAME` candles: do live bettors systematically overreact to 1-inning K bursts relative to conjugate Bayesian / PitchNet true talent — explaining *why* `KXMLBKS NO_Only` captures structural alpha?

---

## 3. Near-Term Engineering & 2027 Opening Day Checklist

### Completed (2026-12-14)
- [x] Install & enable `mlbr-live-timestamps-ingest.timer` (`09:30 UTC` daily telemetry + schedule snapshot).
- [x] Gate `AUD-065` quadratic pitch-count hook hazard (`EXP-076` / `ADR-075`; Stage 1a `-32.6 bps`, held out of prod until 2027 H1 doubles cluster power).
- [x] Fix `.agents/scripts/check_guardrails.py` CLI/stdin handling (`tests/test_check_guardrails.py`).
- [x] Harden `python/pitchnet/`: atomic key-checked `materialize_v21.py`, zero hardcoded paths, `max_len=128` chunking in `score_live.py`, verified `< 0.0025` real live-feed → Silver parity.
- [x] Full-population Silver `statcast_features` rebuild (`14,643,543` pitches, `bad_attack_zone = 0`, `bad_is_chase = 0`, 100% ZSTD) + permanent `proof_lake` check (`36/36 PASS`, `R CMD check` `0/0/0`).

### Active / Upcoming
- [x] Build `python/tools/search_kb.py` + `.agents/skills/kb-research/SKILL.md` for instant Postgres `kb` search (`documents`, `chunks`, `formulas`) inside `mlbr`.
- [ ] **2027 Opening Day Pre-Flight (March 2027):**
  - [ ] Enable `ops/mlbr-live-kprop-paper.timer` and `ops/mlbr-live-kprop-settle.timer`.
  - [ ] Re-run `EXP-073` 2027 win-total & 12-team bracket projections on `c99-v3.0` (`mlbr v0.3.0`) with final Opening Day 26-man rosters.
  - [ ] Monitor first 30 days of 2027 live paper trading; once 2027 H1 completes, re-gate `EXP-076` quadratic hook hazard on combined `2026 H2 + 2027 H1` (`MDE ~3 bps`).
- [ ] **Historical Moneyline (`EXP-077`):** Add catcher framing (`EXP-012`), role-based bullpen availability, and travel/rest to the 43-feature `EXP-063` rolling spine (`n = 22,763` games).
- [ ] **Repo & CI Hygiene:**
  - [ ] Move Quarto `site/docs/` (~406 MB) deployment to GitHub Actions so worktrees spin up in `< 2s`.
  - [ ] Migrate `torch.onnx.export(..., dynamo=True)` when upgrading PyTorch to clear ONNX deprecation warnings.
  - [ ] At next PitchNet model version (`v2.2` post-2027), rename legacy Silver `pn21_next_*` / `pn21_csw_cum` columns.

---

## 4. Knowledge Base (`/srv/kb`) Upgrade Plan (COMPLETED 2026-12-15)

Upgraded `/srv/kb` (`/mnt/storage/kb`) & Postgres `kb` scorecard (`2026-12-15`): `3,987` active curated docs (`1,276` noise archived, `15` deduped), `pub_year` `0 → 1,974`, `openalex_id` `0 → 1,416`, `doi` `0 → 1,222`, `100%` active chunk coverage (`tsv_ctx`, `emb_qwen06`, `emb_qwen4b`, `formulas.emb`), `+69` newly harvested papers across 7 domains; **Precision@5 = `0.9152`**, **MRR = `0.9697`**, **`100%` topic isolation**, **`0` internal/peer-reviewed leakage**, **`463.4 ms` p50 hybrid RRF latency**.

- [x] **Curation & Metadata Enrichment:** Schema migrations `000–002`, `source_tier` + `calibrated_quality` normalization (`peer_reviewed` `7.26` / `preprint` `7.97` vs. `internal_project_doc` `3.99`), OpenAlex enrichment & citation graph (`doc_refs` `7.2 MB`), `kb_health_check.py` (15/15 invariants = 0).
- [x] **Targeted New Papers (2024–2026 Frontier):** Harvested 69 new OpenAlex papers across 7 domains (`baseball`, `methods`, `ai-ml`, `prediction-markets`, `finance-quant`, `systems-infra`, `policy-discourse`).
- [x] **Cross-Repo `kb-mcp` Server & Unified CLI:** Shipped `tools/kb_mcp_server.py` (6 MCP tools), `tools/kb_search.py` (hybrid RRF + citation boost), `tools/kb_cli.py`, global `~/.agents/skills/kb-research/SKILL.md`, and weekly `kb-maintenance.timer`.
- [ ] **Optional Follow-Up:** Register `kb-mcp` in Antigravity MCP config (`~/.gemini/`), and optionally run `kb ingest-local` for remaining `150` uningested local files.
