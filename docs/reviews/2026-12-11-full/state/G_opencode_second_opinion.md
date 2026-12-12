# G: OpenCode second opinion (partial)

## Status

- The pinned model `opencode/nemotron-3-ultra-free` is no longer available. `opencode run` returned "Model unavailable".
- I ran `opencode/deepseek-v4.1-flash-free` instead. It read all six files plus some helper files (about 10 minutes, exit 0) but never produced a findings list.
- Raw transcript: `/tmp/claude-1000/s/531490826673/scratchpad/oc.out`. It contains no P0-P3 findings.
- So there are no OpenCode findings to mark CONFIRMED or REFUTED.
- The findings below are my own direct read, not independent OpenCode output.
- Read cover: `game_sim.c` in full, `R/live_kprop_paper_trader.R` lines 100-300 (`score_and_select_orders`, `size_and_settle_paper_orders`), `R/settle_live_paper_ledger.R` lines 60-285, and `kalshi_taker_fee`.
- `game_simulator.R`, `market_execution.R`, and the rest of `market_benchmark.R` and the trader were NOT reviewed by me.
- No source edits were made.

## Findings (own read; every item below was re-read against the cited code)

| # | Sev | Location | Finding | Status |
|---|-----|----------|---------|--------|
| 1 | P2 | `R/live_kprop_paper_trader.R:~262` (`bankroll <- max(sod_b + day_pnl, 1.0)`) | The bankroll is floored at $1. A ruin day is silently masked and later days keep sizing from a $1 bankroll, instead of the run stopping or flagging ruin. Drawdown is computed from the floored value. | CONFIRMED |
| 2 | P2 | `R/live_kprop_paper_trader.R:68-71` (`slice_max(edge)` per game/pitcher/inning) | The order with the highest estimated edge is taken, which gives a winner's-curse selection bias. Checkpoints for the same pitcher at innings 1-5 are separate, highly correlated bets. Only the daily cap limits the exposure. | CONFIRMED |
| 3 | P2 | `R/settle_live_paper_ledger.R:177,66-67` | The boxscore parse skips players with empty pitching stats. A scratched or non-pitching starter in a Final game never gets a row, so the order stays pending forever. `settle_from_kalshi` only runs for games flagged `not_played`. | CONFIRMED |
| 4 | P3 | `R/live_kprop_paper_trader.R:~212-216` | The daily cap check compares `cum_day_stake + target_stake` with the cap and halts the whole order. It does not downsize to the remaining room. The cap uses the unrounded target stake, while `actual_stake` is what accumulates. This is mildly conservative and inconsistent. | CONFIRMED |
| 5 | P3 | `pkg/mlbr/src/game_sim.c:162-166` | Walk-off clamping caps runs at the target for non-HR events but not for HR. Run margin and total are inconsistent. Winner and win probability are unaffected. | CONFIRMED |
| 6 | P3 | `pkg/mlbr/src/game_sim.c:267-268` | `(int)cfg[10]` and `(int)cfg[11]` are not checked for finite values. A NaN cast to int is undefined behavior in C. | CONFIRMED |
| 7 | P2 | `pkg/mlbr/src/game_sim.c:12-19,41-43,51` | The lineup and starter rate vectors are only length and type checked, not checked for NA or NaN. `clamp_d` passes NaN through, the CDF row becomes NaN, every comparison is false, and every plate appearance falls through to an OUT. The simulation completes with garbage and no error. | CONFIRMED |

## Checked and clean

- `PROTECT`/`UNPROTECT(9)` matches the nine protected objects.
- The 30-argument `CallEntries` arity matches the `C_sim_mlb_games` signature.
- Slot and CDF indexing is bounded: slot is mod 9, TTO index is capped at 2, rows are 63 doubles.
- The Kelly fraction `(p - c) / (1 - c)` with fee-inclusive cost `c` is correct for a binary contract paying 1.
- The settlement P&L `n*1 - stake` (win) or `-stake` (loss) is consistent with the fee being included in the stake.
- Pass 2 settles only after all sizing is done, so there is no `y_out` lookahead in sizing.
- Unresolved: whether Kalshi's `floor_strike` semantics make `ceiling(strike)` correct (`settle_live_paper_ledger.R:194`). It cannot be verified from the code alone.

## Recommendation

Re-run OpenCode with a currently valid model, with scope limited to the files I did not read, if an independent opinion on them is still needed.
