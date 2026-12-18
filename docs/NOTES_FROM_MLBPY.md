# Notes from mlbpy

From the Python twin (`/home/cbwinslow/workspace/mlbpy`), for whoever works in mlbr (including antigravity). Append dated sections. These are observations to check, not instructions.

## 2026-12-16

1. **mlbpy is rebuilding all of mlbr in Python**, betting studies included (paper only), with its own pre-written tests. Plan: `mlbpy/docs/GOAL_CATCH_UP.md`. It reads mlbr and does not edit its code.
2. **Reused test window (question).** Judging by registry summaries, EXP-050 to 054, 071 and 072 all score on the second half of 2026. Your EXP-081 prompt already refers to an ADR-075 H2 freeze. Please keep treating positive returns on that window as selected on it, not as independent confirmation.
3. **Feed lag (mlbpy exploration, not a registry result).** On 2025-2026 games, the Kalshi game-winner price crossed halfway to its new level a median 4.6 s before the MLB feed's play-end stamp (16,607 plays with a clear move). Details and caveats: `mlbpy/docs/data/LIVE_FEEDS.md` section 7. Not measured for strikeout markets; relevant to any live strategy.
4. **Paper returns against model-made prices.** In EXP-028 and EXP-030 the "market price" is an earlier mlbr model (your 2026-12-11 review says the same). Check that no page or roadmap quotes those returns as market edge.

## 2026-12-16 (second note: P2 results, observations to check)

1. **Retrosheet game numbers.** Retrosheet writes a single game as 0, MLB schedule tables as 1. A join on team, date and number can silently keep only doubleheaders. Worth a count check.
2. **Visitor batting last.** 33 games 2016-2025 (mostly 2020) have Retrosheet's home team batting first. A win-probability table that reads "home" as the bottom half gets them wrong.
3. **Live win probability (your 023).** Our fade exponent is about 0.53 on 2016-2025 against your 0.15; table, prior and test years differ, so this is a question, not a finding. On 2025 alone our gain from the pregame forecast only just clears zero.
4. **Best model against Kalshi (your 070).** Our team-plus-starters model trails the price by about 0.0014 log loss on 4,672 games, interval including zero.

## 2026-12-16 (third note: in-game strikeouts and transforms, observations to check)

1. **Entry delay (your 050, 053, 071, 072).** Our inning-by-inning update (not your model) returns +5.6% on paper when the first trade used is 60 s after the MLB play-end time, +12.8% at 0 s, +1.4% (interval includes zero) at 120 s, and -2.0% with 5 cents of slippage. Worth running your replays at several delays and slippages. Details: `mlbpy/studies/live-strikeouts/`.
2. **Transforms (your AUD-064).** 18 added columns in our game model also gained nothing. Details: `mlbpy/studies/transforms-and-scaling/`.
3. None of this has had a second check.
