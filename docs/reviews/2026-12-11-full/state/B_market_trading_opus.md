# B — Market / Trading / Settlement Review (Opus, read-only)

Date: 2026-12-11. Reviewer: code-review agent (read-only; no source edited).

## Scope reviewed

- `pkg/mlbr/R/market_benchmark.R`, `market_execution.R`, `model_gates.R`, `live_survival_features.R`, `live_telemetry_ingest.R`
- `R/live_kprop_paper_trader.R`, `R/live_kprop_research.R`, `R/price_daily_slate.R`, `R/settle_live_paper_ledger.R`, `R/settle_paper_ledger.R`, `R/report_paper_trading.R`
- `python/pitchnet/score_live_v21.py` (untracked), `tests/test_score_live_v21.py` (untracked); `python/pitchnet/score_live.py` only skimmed (shadow-only, does not touch sizing)
- Context I read to check claims: `ops/mlbr-live-kprop-*.service|timer`, `R/ingest/ingest_live_timestamps_daily.R`, `python/pitchnet/train_v21.py`, `python/pitchnet/model.py`, `models/28_*`, `models/30_*`, and the archived Kalshi series/market/candle parquet.

## Facts I checked against data (not assumed)

- Kalshi `fee_multiplier` is 0.5 for both `KXMLBKS` (`quadratic`) and `KXMLBGAME` (`quadratic_with_maker_fees`), per `data/raw/markets_history/kalshi/kalshi_series`. So the fee constants in `kalshi_taker_fee()`/`kalshi_maker_fee()` and the trader are correct. Whether the maker ratio is exactly 0.25 was **not** checked: that value is not in the series table.
- `KXMLBKS` `floor_strike` values are half-integers (`0.5` … `13.5`), e.g. "Luis Severino: 5+" has `floor_strike = 4.5`. The `ceiling(strike)` convention in `live_count_prop_prob()` and `settle_live_paper_ledger.R:194` is correct.
- The candle fallback columns `yes_bid_close` / `yes_ask_close` are already in dollars (max 0.99) in both the `KXMLBGAME` and `KXMLBKS` candle lakes. `kalshi_candle_snapshot()` therefore has no unit bug, even though it lacks the `>1 → /100` guard.
- PitchNet v2.1 trains on ≤2024, validates on 2025 and tests on 2026 (`python/pitchnet/model.py:24-25`). The `next_ctx` input feeds only the next-pitch (entropy) head (`train_v21.py:193-197`, `model_v21.py:112`), not the whiff/CS/K heads. **Not a leak.**
- The telemetry ingest asks only for Final games (`R/ingest/ingest_live_timestamps_daily.R:81`), so training labels (`final_bf`, `actual_so`) never come from truncated games.
- Secrets: none of the files in scope read, print or need API keys. The Kalshi and MLB endpoints are public. `default_http_get` uses `shQuote()`, and ticker and cursor are URL-encoded. **No secrets issue.**

## Verdict

**There are no P0s.** The live trader is paper-only, and its sizing math is sound: binary Kelly `(p-c)/(1-c)` with c including the fee, an order-level fee with cent ceiling, a causal intraday risk cap, and a NO-side depth taken from the YES bid size. One P1 is analytical: the pre-game paper "ROI" is measured against a model, not a market. Several P2s concern parity, races and silent fallbacks.

---

## P1 — Important

### P1-1. Pre-game paper ledger "PnL/ROI/drawdown/circuit-breaker" is scored against a model, not a market price
- `R/settle_paper_ledger.R:51-52` uses `q_baseline = p_home_ml_v1`, the old v1 model. `:83` uses `q_baseline = kalshi_k_ladder_probs(mu_m4, theta = 90)`, also a model.
- `pkg/mlbr/R/market_benchmark.R:289-309`: `score_paper_ledger()` treats `q_baseline` as the market quote. Taker pays `q_side + half_spread` (`:295`) and maker pays `q_side` (`:302`).
- The result is "v2 model trades against v1 model at v1's price". The ROI, MaxDD and the "Active Circuit-Breaker State" (`settle_paper_ledger.R:94-107`, which feeds `paper_drawdown_guardrail()` with this PnL) say nothing about market edge. The same pattern produced the EXP-028 and EXP-030 headline ROIs: `models/28_paper_trading_settlement_markout.R:127,135` (`q_baseline = p_m6_v1`, `p55_m6`) and `models/30_kprop_ladder_portfolio_drift.R:381` (`q_market = qmat_v1`). Any registry entry that quotes those ROIs as tradeable edge is overstated or meaningless.
- The real-quote CLV block (`settle_paper_ledger.R:112-132`) never runs. `price_daily_slate.R:380-384` always writes `q_entry_ml`/`q_close_ml = NA` and `fill_status = "PENDING"`, and nothing else in the repo fills them in (grep confirms only these two files mention `q_entry_ml`).
- **Fix:**
  1. Rename the argument to `q_market` and document that it must be an observed quote.
  2. Fill in `q_entry_*`/`q_close_*` from `kalshi_candle_snapshot()`, using `match_kalshi_events()` cutoffs at log time or in a settle-time backfill.
  3. Make `settle_paper_ledger.R` refuse to report ROI or circuit state when no market quotes are present. Report only Brier and log-loss vs v1, labelled "model-vs-model".
  4. Re-label the EXP-028 and EXP-030 registry entries as synthetic-baseline results.

---

## P2 — Should fix

### P2-1. Live pitcher→market mapping is name-only; ticker team codes are ignored
- `R/live_kprop_paper_trader.R:1098-1117` joins model checkpoints to open markets on `normalize_pitcher_key(name)` only.
- The collision guard is good: it drops a name_key that has more than one `sp_mlbam` or more than one event ticker. But it only sees **currently open** markets and **currently checkpointed** starters. Suppose pitcher A (live, checkpointed) and pitcher B (same normalized name, different game today) both exist, and A's market is not in the `status=open` pull (halted or closed early) while B's is. Then A's model gets B's market.
- The tickers carry team and game identity: the event `KXMLBKS-26APR011215ATHATL` and the market `…-ATHLSEVERINO40-5`. **Fix:** parse the event with `parse_kalshi_event_ticker()` and require that the away/home codes map (via `KALSHI_TEAM_IDS`) to the checkpoint's `game_pk` teams. Optionally also require the market's team prefix to match the pitcher's team. Apply the same check in the replay (`:584-597`) and `R/live_kprop_research.R:55-68`.
- Related: `pitcher_name_crosswalk()` (`pkg/mlbr/R/market_execution.R:274-309`) settles name collisions silently by keeping the most recent season, or the first statcast row (`:304`). Two active "Luis García"s will map to one ID. It is used by `models/45`, `models/46`. **Fix:** return colliding keys with `sp_mlbam = NA` (or a `n_ids` column) so callers must disambiguate.

### P2-2. Ledger read-modify-write is racy and non-atomic (possible lost paper orders)
- Daemon: `live_kprop_paper_trader.R:914` reads the ledger and `:1141-1145` rewrites `bind_rows(existing, new)`. Settler: `settle_live_paper_ledger.R:145` reads and `:206` rewrites the **same** per-day file.
- Normally the timers do not overlap: the daemon runs 16:30–05:30 UTC and settlement at 09:00 UTC. But `ops/mlbr-live-kprop-settle.timer` has `Persistent=true`, so after downtime it fires on boot, possibly mid-slate, and it processes **every** ledger including today's. The settler's HTTP loop (10 s timeout per game) holds a stale copy for seconds to minutes. An order the daemon appends in that window is then overwritten. The checkpoint is already in `.seen.rds` (`:959-963`), so it is never re-logged. The same pattern exists in `price_daily_slate.R:387-394`.
- `write_parquet()` straight onto the live path also means a crash mid-write leaves a corrupt ledger. Every later cycle then fails into `ERROR_RETRY` (`:1283-1287`) and nothing trades for the rest of the day.
- **Fix:**
  1. Write to `paste0(path, ".tmp")`, then `file.rename()`.
  2. Take an advisory lock (`filelock::lock()`) around read-modify-write in both scripts.
  3. Have the settler skip `ledger_date >= today` or set `Persistent=false`.

### P2-3. Live `vol_20m` is lifetime market volume; replay `vol_20m` is the 20-minute candle sum
- Live: `live_kprop_paper_trader.R:861` reads `vol <- m$volume_fp %||% m$volume`, which is cumulative contracts traded. Replay: `:627-631` sums candle `volume` over `[ts_chk-1200, ts_chk]`. Research: `R/live_kprop_research.R:87` uses a **single** candle's volume and calls it `vol_20m`.
- With the default `--min-vol-20m 0` this has no effect. Any non-zero threshold tuned on replay will be far looser live. **Fix:** in live, keep a per-ticker rolling volume diff between polls, or query `/markets/{ticker}/candlesticks` for the last 20 min. Rename the research column.

### P2-4. Replay assumes unlimited top-of-book depth; live caps at displayed depth
- The replay quotes (`:611-639`) have no size column, so `has_depth_col` is FALSE and `n_c` is never capped (`:232-242`). Live caps at `yes_ask_size`/`yes_bid_size`. EXP-047 and replay ROI therefore assume fills that live trading cannot get on thin `KXMLBKS` books.
- **Fix:** archive orderbook size in the snapshot ingest. Until then, report replay ROI under a fixed haircut cap (for example ≤ 25 contracts) next to the uncapped number.

### P2-5. `--unified-v21` replay blend swallows errors, grafts columns by position, and is silently ignored in live mode
- `live_kprop_paper_trader.R:542-545`: any failure becomes a `warning()` and the run falls back to M4. The run continues, and its ROI is printed under a config that asked for the blend.
- `:524-536`: `tr_f <- as.data.frame(surv$fit_k_rem$model)` then `tr_f[[v]] <- tr_u[[v]]`. This relies on the glm model frame having the same rows **in the same order** as `tr_u`. Today a duplicate key in `c99_k` (`:492-495`, no uniqueness check) or a row dropped by `na.omit` gives a length error, which is then swallowed. A same-length reorder would silently misalign features.
- The live path (`run_live_paper_poll_cycle`, `:892-1148`) never reads `cfg$unified_v21`, yet the CLI accepts the flag in live mode (`:71`).
- Also unverified: whether `data/processed/exp069_arm_preds_2026.parquet` (the C99 per-game sim) was produced only from data before each game date. If not, the blend's replay ROI carries look-ahead.
- **Fix:** fit with `fit_live_hook_survival(tr_u, newdata = re_u, cross_fit = TRUE, stage2_extra_terms = u21_terms)`, which already exists for this purpose. Add `stopifnot(!anyDuplicated(c99_k[c("game_pk","half_inning")]))`. Make failure fatal when the flag is set. Reject `--unified-v21` in `validate_trader_config()` when `mode == "live"`. Document C99 causality in the registry.

### P2-6. Routine settlement uses the MLB boxscore, not Kalshi's own result
- `settle_live_paper_ledger.R:183-202` settles Final games from `boxscore…strikeOuts` and uses Kalshi only for postponed or cancelled games (`:204`). Kalshi's settlement source, stat corrections, and its rules (for example "Completed Early" or a starter ejected in the 1st) can differ from the boxscore. Paper PnL then drifts from what the contract actually paid.
- **Fix:** every ledger row has `ticker`, so settle from `fetch_kalshi_market_settlement()` once it is `finalized`. Keep the boxscore as a cross-check and flag disagreements. Suspended games then resolve too; today they stay pending forever.

### P2-7. Pre-game ledger can double-count games, and its KS section is not append-only
- `price_daily_slate.R:389-390` dedups on `(game_id, model_version, horizon_hours)`. `settle_paper_ledger.R:46-47` then inner-joins on `game_id` alone, so a game logged at two horizons or engine versions is scored twice in Brier and ROI.
- `settle_paper_ledger.R:75-84` re-reads `slate_v3_kprop_ladder_<season>.parquet` at settle time instead of using what was logged. Regenerating the gold file changes historical "paper" results.
- **Fix:** filter the settle input to one `horizon_hours`/`model_version` (CLI args). Log the KS ladder probabilities into the ledger at log time and settle only from logged columns.

### P2-8. `assert_pit_causal()` call in the slate runner is a static tautology
- `price_daily_slate.R:36-37` checks a hard-coded vector of names, not the columns actually loaded into `slate`. **Fix:** call `mlbr::assert_pit_causal(slate, horizon_hours)` after the joins (around `:249`). Also include `p_m7b_v2`/`lineup_woba_diff`-derived columns that encode confirmed lineups.

### P2-9. `score_live_v21.py` has train/serve skew on MLB live-feed rows; the parity test only covers the Statcast schema
- `python/pitchnet/score_live_v21.py:194-238`: `parse_mlb_live_feed_pitches()` does not emit `vx0, vy0, vz0, ax, ay, az, sz_top, sz_bot, on_1b/2b/3b` (see the column list at `pkg/mlbr/R/live_telemetry_ingest.R:272-283`). So live rows get constants (`vy0 = -130`, `ay = 28`, `sz_top = 3.40`, base_state 0).
- `:203` maps `rel_x`/`rel_z` (feed `coordinates.x0/z0`, measured at y = 50 ft) onto features trained on Statcast `release_pos_x/z` (measured at release). These are different quantities.
- `tests/test_score_live_v21.py:135-224` checks parity with Silver only for Statcast-schema rows, and only for outings of 60–95 pitches, so neither the live-feed path nor the 128-step chunking (`:389-406`) is tested.
- This does not affect trading today: v2.1 is only used in replay, through the Silver view. It must be fixed before wiring v2.1 live.
- **Fix:**
  1. Extend `parse_mlb_live_feed_pitches()` to emit `pitchData.coordinates.{vX0,vY0,vZ0,aX,aY,aZ}`, `strikeZoneTop/Bottom` and base state from `matchup.postOnFirst…`.
  2. Add a test that scores a recorded live-feed JSON against Silver for the same game.
  3. Add a truncation test: scoring rows up to inning I must equal the full-outing checkpoint at I.
  4. Commit both untracked files together.

---

## P3 — Minor / hygiene

1. **Mislabelled "annualized" Sharpe.** `market_benchmark.R:636` uses `sqrt(n) * mean / sd`, where n is the number of days in the sample. `report_paper_trading.R:64-66` uses `sqrt(180)`. Multi-season inputs inflate the first. Use one convention (√180 MLB days) in both.
2. **`gate_promotion()` promotes ties.** `model_gates.R:186` uses `d_ll <= -min_logloss_gain_bps`, so with the default 0 an identical log-loss passes, while the doc says "strict improvement". A negative `min_logloss_gain_bps` is also accepted and would allow worse models. Use `<` when the gain is 0, and require `min_logloss_gain_bps >= 0`.
3. **Maker haircut not in the trade decision.** `score_paper_ledger()` subtracts `as_dec` in maker PnL (`market_benchmark.R:309`) but not in `tr_m` (`:307`). Every other series silently gets maker ratio 0 (`:287`). Include the haircut in the edge test. Map maker ratio from `kalshi_series.fee_type`, and error on unknown series.
4. **`kalshi_clv_summary()` assumes KXMLBGAME.** It always uses the default `maker_ratio = 0.25` (`market_execution.R:122-126`), which overstates fees for `KXMLBKS` (ratio 0). Add a `maker_ratio` argument.
5. **`kalshi_passive_limits()` crosses on locked books.** It accepts `bid == ask` (`market_execution.R:35`), and then L1–L3 equal the ask, so they cross. Require `ask > bid` for the passive tiers, or return NA.
6. **Global RNG side effect.** `set.seed()` inside `kalshi_clv_summary()` (`:140,154`) and `gate_bootstrap()` (`model_gates.R:340`) changes the caller's RNG state. Wrap in `withr::with_seed()`.
7. **Slate max-price fee approximation.** `price_daily_slate.R:238-241` evaluates the fee at the model probability `p`, not at the price paid. Solve `P + fee(P)/C = p` instead. The error is small.
8. **NO-only filter after dedup.** `live_kprop_paper_trader.R:168-169` picks the best-edge strike across both sides; the NO-only filter runs afterwards (`:653`, `:1125`). A qualifying NO on another strike in the same inning is discarded. Filter by side before `slice_max`. Replay and live are consistent, so this costs opportunities but does not distort results.
9. **Market pagination can truncate silently.** `fetch_kalshi_open_kprop_markets()` stops at `max_pages = 5` (1,000 markets) without warning while a cursor remains (`:849-880`). Warn or raise when truncated.
10. **Bankroll floor hides ruin.** `size_and_settle_paper_orders()` floors the bankroll at $1 (`:274`). Record a `ruined` flag instead.
11. **WARN does not reduce stakes.** The circuit breaker's WARN state (`:1162-1165`) leaves stakes at full size, unlike `paper_drawdown_guardrail()`'s 0.5× THROTTLED state. Choose one risk policy.
12. **NA schedule start times can crash matching.** In `match_kalshi_events()` (`market_benchmark.R:101-102`), if `sched$start` is NA, `|` yields NA row indices. That can produce `best = NA`, which is labelled "matched", and then `first_pitch[["NA"]]` errors. Wrap the condition in `which()`.
13. **Fragile replay join.** The `u21` replay SQL hard-codes `game_year = 2026` (`:479`). Join on the replay seasons instead.
14. **Daemon start-up gaps.** It starts at 16:30 UTC, after the first innings of 12:05 ET games, and `Restart=no` means a start-up crash (for example in the model fit) loses the whole day with only a journal entry. Add an `OnFailure=` alert unit.
15. **Research quotes start earlier than live.** The research quote window `[ts_chk, ts_chk+300]` (`live_kprop_research.R:95`) includes the candle ending at `ts_chk`. Live waits at least 60 s and replay uses `[+60, +180]`. Research results are therefore slightly optimistic relative to live. Align the windows.

## Test gaps (most valuable first)

1. Name collision across games on the same day, with one pitcher's market missing from the open list: the daemon must not trade (P2-1).
2. Concurrent ledger writer: simulate settler and daemon interleaving and assert no order is lost; also a crash during write (P2-2).
3. A `--unified-v21` failure must be fatal, and live mode must reject the flag (P2-5).
4. Kalshi result vs boxscore disagreement during settlement (P2-6).
5. `score_live_v21` on live-feed JSON vs Silver, plus truncation invariance (P2-9).
6. `score_paper_ledger()` must refuse a non-market baseline, once the API adds a guard (P1-1).
7. `gate_promotion()` tie case (P3-2).

## Recommendations

- **Immediate:** relabel the EXP-028 and EXP-030 ROI claims (P1-1). Add atomic writes and a lock to both ledger writers, and stop settling today's ledger (P2-2).
- **Next:** match markets on ticker team codes (P2-1). Make settlement Kalshi-first (P2-6). Fix the `vol_20m` semantics (P2-3).
- **Before going live with v2.1:** fix the live-feed schema and tests (P2-9), refactor the blend onto `stage2_extra_terms` (P2-5), and audit C99 causality.

## Pros and cons of the main options

- **Kalshi-first settlement:** + matches real payouts and handles suspended or scalar results; − needs the market to be finalized (can lag hours) and adds an external dependency. Keep the boxscore as a fallback and cross-check.
- **Ticker-based matching:** + removes name ambiguity entirely; − depends on Kalshi's ticker format staying stable. Keep the name check as a second assertion rather than the only key.
- **Depth-capped replay:** + realistic ROI; − needs orderbook archiving (storage and rate limits). A fixed contract cap is a cheap interim proxy.

## Ways to improve

- Expose the unit fee, breakeven and Kelly helpers as one tested `kalshi_order_economics()` used by the trader, `score_paper_ledger()` and the ladder Kelly, so fee and slippage conventions cannot diverge.
- Persist a per-cycle audit row (quote timestamp, quote age, matched ticker, team-code check) so ledger rows can be traced to the exact quote used.
