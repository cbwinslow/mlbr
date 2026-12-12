# mlbr full review: merged findings (2026-12-11)

Source reports: `state/A..G_*.md`. Built from the reviewers' summaries plus the report headings. Only the P0 was independently spot-checked (helpers.R:16 signature vs callers).

## P0
1. pkg `retry()` arg order (`helpers.R:16` is `retry(expr, max_attempts, delay)`; callers use `retry(3, 10, call)`), so package ingests discard data. [C] CONFIRMED by grep.

## P1
2. Silver `pn21_next_entropy` / `pn21_next_top1_p` depend on the same pitch's outcome: leakage if used as features. [D]
3. "CSW" is defined two incompatible ways (v1 vs v2.1), locked in by a test. [D]
4. Pre-game paper ROI / circuit breaker scored against a v1 model, not market quotes; affects EXP-028/030. [B]
5. Silver `attack_zone`/`is_chase` treat missing location as real (about 517k swings mislabeled). [E]
6. `crosswalk_game` doubleheader mapping wrong. [E]
7. Roxygen misattached in `features.R`; `lake_register_pitchnet` un-exported. [E]
8. Bronze is Snappy, not ZSTD (ADR-001); 27 statcast columns have mixed types across files; Silver pitchnet writers also Snappy. [C, D]
9. Partial in-progress month frozen; `ingest_all.R` drops args; legacy `ingest.R` writes truncated statcast; torn-file skip. [C]
10. Sim: calibration constants not tied to engine version; bullpen fatigue returns same-game outcome columns. [A]
11. CI skips `tests/` and parse checks; Pages deploys committed 406MB `site/docs`; no bloat strategy (.git 291MB, 216 .rds tracked). [F]

## P2 themes
Non-atomic writes (ledger, registry, rebuilds, materialize_v21); name-only pitcher matching; swallowed blend errors; boxscore settlement; simplified baserunning / no in-engine home advantage / wrong `task` in 3 constructors / no C-R parity test; 42 scripts without seeds, no renv; hardcoded paths (57 files); duplicated theme_cyber/metrics/SQL.

## Second opinion (G)
Weak: the opencode model was unavailable and the fallback gave no findings; the agent filled in 7 P2/P3 items from its own read, all CONFIRMED. `game_simulator.R`, `market_execution.R` and most of `market_benchmark.R` were NOT second-reviewed.
