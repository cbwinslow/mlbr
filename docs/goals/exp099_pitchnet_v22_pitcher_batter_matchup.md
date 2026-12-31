# `/goal` Prompt — `EXP-099`: `PitchNet v2.2` Joint Pitcher × Batter Matchup Model & Live `KXMLBKS` Upgrade

> **Created:** 2026-12-31
> **Linear Issue:** `CLO-361` (Project `P-CLO-6`)
> **Framework:** `mlbr` 6-Loop Goal-Seek Looper ([`docs/GOAL_SEEK_LOOPER.md`](../GOAL_SEEK_LOOPER.md))
> **Spec:** [`specs/99_pitchnet_v22_pitcher_batter_matchup.md`](../../specs/99_pitchnet_v22_pitcher_batter_matchup.md)

## Objective
Build, audit, and validate **`PitchNet v2.2`** — a full-population (`2025` Train → `2026` Locked Holdout, `1.42M` regular-season pitches) paired-competition **Pitcher × Batter Matchup Model** grounded in `[Király 2017, 62954ab098c2997e]`'s bilinear interaction formulation, combining pitcher-only `PitchNet v2.1` (`v_statcast_pitchnet_v21`) with strictly prior-season `PitchNet-Bat` traits (`EXP-097`) and explicit pitch × batter interaction terms across:
1. **Gate 1 (Tier 1 Locked `2026` Multi-Task Pitch Lift, `game_pk`-clustered `N_BOOT = 4,000`):** 5 atomic pitch targets — `P(Swing)`, `P(Whiff | Swing)`, `P(Called Strike | Take)`, `P(Strikeout | 2-Strike Pitch)`, and `E[wOBA | BIP]` — comparing `M0_PitchNet_v21` (pitcher-only), `M1_Additive_Bat` (+ prior-season batter main effects), and `M2_PitchNet_v22` (+ explicit pitch × batter interaction terms).
2. **Gate 2 (Mechanistic Interaction Physics):** Quantify exact out-of-sample interaction surfaces (`Zone × Chase`, `Pitch Whiff × Batter Bat2Ball+`, and `Pitch Run Value × Batter Power`).
3. **Gate 3 (Tier 5 Live `2026 H2` `KXMLBKS` Bridge — Real `2026` Kalshi Quotes):** Test whether `PitchNet v2.2` cumulative pitch-level `P(K)` & `P(Whiff)` checkpoint features improve live `KXMLBKS` (`M4 T5_NO_Only`, `20s` delay, `ADR-023` `0.5x` fee, `Q_max = 25`, strict `t = 0` sizing) strike-level Log-Loss, ROI, Calmar, and game-clustered Shafer $E_T^{\text{clus}}$.

## Hard Invariants & Guardrails
- **Zero Temporal Leakage:** Every pitch in year `y` joins strictly prior-season (`y - 1`) `PitchNet-Bat` traits (`2024` for `2025` train; `2025` for locked `2026` test); all model weights train strictly on `2025`; live `KXMLBKS` survival models train strictly on `2026 H1` (`< 2026-07-01`) and evaluate on locked `2026 H2`.
- **Independent Read-Only Adversarial Audit:** Run an independent subagent audit before publication; resolve every `BLOCKING` and `MAJOR` finding and re-run `--full`.
- **1:1 Study ↔ Lab Parity & Full Publication:** Ship Study 95, Lab 95 (`.R` + `.qmd`), 3 Dark Cyber 4-asset figures, Gold ZSTD Parquets (`ADR-021`-clean), `ADR-099`, `experiments/registry.json` (`95/95` parity), push to GitHub, deploy `gh-pages`, and close `CLO-361` in Linear.
