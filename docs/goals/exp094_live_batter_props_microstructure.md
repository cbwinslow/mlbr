# Goal-Seek Prompt: `EXP-094` — Live In-Game Batter Props (`KXMLBHIT` `1+ Hit` & `KXMLBHR` `1+ HR`) Remaining-PA Survival & Sticky-Quote Microstructure Audit

## Objective
Test whether live in-game Kalshi batter prop markets (**`KXMLBHIT` `1+ Hit`, `139k` markets / `21.1M` candles** and **`KXMLBHR` `1+ HR`, `81.8k` markets / `16.1M` candles**) exhibit the same `Foucault (2016)` post-event sticky-quote underreaction that drives our profitable live `KXMLBKS` engine (`ADR-080`, `ADR-090`), and whether either market clears our strictly causal **OOF `H1` Market-Efficiency Gate (`ADR-091`)** to unlock a **second live positive-EV Tier-5 leg** alongside `KXMLBKS` inside `S2_Corr_Epistemic` for `2027` Opening Day.

## Pre-Registered Gates (`4,000`-Rep `game_pk`-Clustered Bootstrap, Locked `2026 H2`)
1. **Gate 1 (Live Survival Calibration & Sticky-Quote Diagnostic):** Strictly `2026 H1`-trained Remaining-PA Survival model (`hits_so_far == 0` / `hr_so_far == 0` post-PA checkpoints) vs. `Kalshi_Live_Mid` on locked `2026 H2` Log-Loss (`95% CI upper < 0 bps`), plus post-PA quote lag after `0-for-2` / `0-for-3` outs.
2. **Gate 2 (Executable `20s`-Delay Taker ROI & Shafer Martingale):** Frozen `t = 0` signal cohort (`spread0 <= 0.06`, `edge0 >= 5¢`), executed at `ts_q0 + 20s` (`<= ts_chk + 300s`) with `1¢` and `2¢` IOC slippage and `mlbr::mlbr_venue_fee("kalshi", ..., fee_mult = 0.5)`. Requires `95% CI lower > 0%` Net Taker ROI.
3. **Gate 3 (`$10,000` Causal `S2` Multi-Market Portfolio with Live `KXMLBKS`):** Compare `P1_KProp_Only` (`ADR-090`) vs. `P2_Combined_Naive` vs. `P3_Combined_S2_Gated` (using strictly 5-fold OOF `H1` Efficiency Gate + `mlbr_correlated_kelly()` + symmetric `Q_max = 25`).

## Execution Standard (`docs/GOAL_SEEK_LOOPER.md`)
Execute all 6 loops: `/srv/kb` research → Spec + `--smoke` + `--full` → Independent read-only adversarial audit → Proactive fixes & re-run → Macro 5-tier impact analysis → 3 Dark Cyber 4-Asset figures + `ADR-021`-clean Gold Parquets + Study 90 + Lab 90 (`90/90` parity) + `ADR-094` + `experiments/registry.json` + full `make verify`.
