# D. python/pitchnet (excl. score_live*.py) + tests/*.py, tests/*.R review (sonnet)

Scope read in full: python/pitchnet/{io_utils,model,model_v2,model_v21,train_and_export,train_v2,train_v21,eval_and_export,materialize_silver,materialize_v21}.py and all tests/*.py, tests/*.R (live_kprop test read to line 260, grepped for the rest). Verified by reading plus three small probes (SNAPPY codec, spring-training row share, np.lexsort on object arrays). No source edited. I ran no tests.

Temporal split: the lagged batter priors (`game_year+1` join) and the train-only scaler are correct. TRAIN_MAX_YEAR=2024, VAL_YEAR=2025, test is 2026 and later. Epoch selection uses val only, and test is evaluated once. No train/test leakage found in the training scripts.

## P1

### P1-1 `pn21_next_entropy` and `pn21_next_top1_p` in Silver are conditioned on the realized outcome of the same pitch
- Evidence: materialize_v21.py:150-152 builds `next_ctx` from `LEAD(balls/strikes/at_bat_number)`. materialize_v21.py:174-178 and 201-206 feed it to the next-pitch head (model_v21.py:112). Columns are written at :234-235.
- The next count and `next_same_pa` are deterministic functions of the current pitch's result.
  - `next_same_pa=0` means the PA ended (K, BB, in-play).
  - Balls+1 means a ball.
- The columns sit in `data/features/` (Silver) as if pre-pitch features. They are consumed by pkg/mlbr/R/features.R, live_survival_features.R, R/live_kprop_paper_trader.R and site analyses 69/71.
- Impact: any pitch- or PA-level model that uses them as predictors leaks the label. This is the same bug class as the `pn_*surprise` columns, but nothing flags these as post-hoc.
- Tests: test_pitchnet_v2.py:33-57 and test_pitchnet_v21.py:22-40 only test that `next_ctx` at t does not affect outputs at t-1. They do not test that the column is pre-pitch-safe.
- Fix: rename to `pn21_next_*_given_outcome`, or recompute with a marginalized/zero ctx for a pre-pitch variant. Document in the data dictionary. Add a test that Silver columns marked pre-pitch are invariant to the current pitch's `description`.

### P1-2 "CSW" is defined two incompatible ways, and the wrong one is locked in by a test
- v1: materialize_silver.py:182 and train_and_export.py:410 use `p_sw*p_wh + (1-p_sw)*p_cs`, a valid probability.
- v2.1 live scorer (outside scope, read for the cross-check): score_live_v21.py:408 uses `p_cs + p_whiff`.
  - These are conditioned on different events (take vs swing). The sum is not a probability and can exceed 1.
  - tests/test_score_live_v21.py:94 asserts `< 2.0`, and :188 builds the Silver-parity oracle as `pn21_p_cs + pn21_p_whiff`.
  - R/live_kprop_paper_trader.R:474 sums the same thing for pricing.
- Impact: the `dyn_csw` feed into the K-prop hook model changes meaning between v1 and v2.1, and the bound assertion hides it. Verify against how the survival model's training `dyn_csw` is defined (not read).
- Fix: use `p_swing*p_whiff + (1-p_swing)*p_cs` everywhere, or name the sum something else (`pn21_p_cs_plus_whiff`). Change the test bound to `<= 1.0`.

## P2

### P2-1 Gold and Silver Parquet are written with SNAPPY, not ZSTD (ADR-001, CLAUDE.md "Storage Format")
- io_utils.py:40 uses `(FORMAT PARQUET)`. I verified the output is SNAPPY via `parquet_metadata`.
- The feature-bus COPY at train_and_export.py:469 and eval_and_export.py:197 also omits the codec.
- This affects every `data/gold/pitchnet_*` benchmark and curve file, and the v1 feature bus `pitchnet_live_2026.parquet`.
- Fix: add `COMPRESSION ZSTD` (and `ROW_GROUP_SIZE`) in all three places. Also write via tmp and `os.replace`, since io_utils writes directly to the final path.
- Test gap: test_io_utils_parquet_roundtrip (test_pitchnet.py:126) does not assert the codec.

### P2-2 materialize_v21.py has no staged write or validation
- materialize_silver.py stages to `.tmp`, checks row count and key uniqueness, then `os.replace`s.
- materialize_v21.py:371-376 and :303-330 COPY straight to the live `part-0.parquet` with no row-count or `(game_pk, at_bat_number, pitch_number)` uniqueness check.
- A mid-COPY failure leaves a truncated live partition. The Silver key invariant is not enforced.
- The SHA check at :350 is an `assert`, which `python -O` strips. Use `raise`.
- Fix: port the staging and validation block from materialize_silver.py:341-357.

### P2-3 The v21 ONNX and meta artifacts have no reproducible producer
- train_v21.py:454-469 writes `pitchnet_v21.onnx` (full) and the `.pt`, but nothing writes `models/pitchnet_v21_meta.json`. Grep finds only readers (materialize_v21.py:346, score_live_v21.py, tests).
- The meta carries scaler_mean, scaler_sd and onnx_sha256, so it was hand-assembled.
- A `--full` retrain silently overwrites the production ONNX. materialize_v21 then fails the SHA assert, which is safe but unrecoverable without manual steps.
- Fix: emit meta (version, sha256, scaler, feature list) from train_v21 next to the ONNX. Version the file names (`pitchnet_v21_<sha8>.onnx`). Add a test that meta scaler equals the `.pt` scaler and meta sha equals the ONNX file.

### P2-4 v1 trains and scores on all game types, v2/v2.1 on 'R' only
- train_and_export.py:86-94 has no `game_type` filter. materialize_silver.py:111 and eval_and_export.py (via the loader) are the same.
- I probed 2025 raw: S=104,214 of ~831k pitches (12.5%), plus E/F/D/L/W.
- Spring training is in the train set and in the scaler mu/sd. The tags are documented, but v1 and v2.1 are not comparable on the same pitch universe.
- Fix: filter `game_type='R'` for training and keep other types only for scoring, or document the 12.5% contamination as an intentional experiment-registry entry.

### P2-5 Brittle, data-dependent tests
- test_live_kprop_paper_trader.R:71-79 runs `run_historical_replay` on the real lake with hard-coded `n_train_rows < 11600` and `nrow(orders) > 10`. There is no skip guard. Any backfill or refresh of the lake flips it with no code change. The same test hits the real lake with no `MLBR_LAKE_ROOT` skip.
- test_pitchnet.py:170-203 asserts `elapsed < 10.0` wall-clock for a subprocess that imports torch. This is a flaky timing assertion under load.
- test_pitchnet.py:121 hard-codes `row[0] > 20000` for the feature bus.
- test_pitchnet.py:279-284 asserts that the full-run partitions for all years exist. This is machine state, not a smoke result.
- Fix: replace the replay thresholds with relational assertions (train rows < count with relievers), drop the timing assertion or put it under a marker, and guard on lake presence.

### P2-6 Missing coverage of the highest-risk behavior
Untested:
- Any of the train/val/test slicing logic. No test constructs mixed-year slices and checks that the scaler uses only train rows.
- `prepare_tensors_v21` / `compute_loss_v21` masking (swing/take/in-play masks, `ignore_index=-1`).
- `evaluate_v21` metrics (4-class Brier, top-2 via argpartition).
- Any of materialize_v21.py: `score_year_onnx`, `build_outing_slices`, the lexsort order, and the CSV and COPY schema (game_date as VARCHAR vs DATE in v1, materialize_v21.py:308 vs materialize_silver.py:258).
- End-to-end torch-vs-ONNX parity through the numpy path (`sigmoid_np` / `softmax_np` with the -30 clip, materialize_v21.py:36-44).
- ONNX parity at B=1/L=1, the padded sorted batches that materialization actually uses, and the v1 model (no export or ONNX test exists).
- Chunking of outings over 128 pitches (the GRU state resets at the chunk boundary, which differs from live scoring).
- `write_rows_parquet` with NaN, mixed or missing keys.
  - Probe: DuckDB's CSV sniffer round-trips NaN today.
  - `csv.DictWriter` silently writes "" for a missing key, which becomes NULL, and an all-NaN column auto-types as DOUBLE.
- The silver-parity test (test_score_live_v21.py:135) skips if Silver is absent and re-implements the bio_lag SQL, so SQL drift is only caught for 2026 and one outing.

## P3

- Missing `best_state` guard: train_v21.py:442-446, train_v2.py:440-442 and train_and_export.py:333-337 raise on `load_state_dict(None)` if the composite is NaN or epochs=0. Initialize `best_state` to the first epoch.
- Temp CSV leak on error: train_and_export.py:415-474 and eval_and_export.py:142-202 `os.unlink(tmp_bus)` only on the success path. Use try/finally.
- Hard-coded years: eval_and_export.py:53-55 uses 2024/2025/2026 rather than TRAIN_MAX_YEAR/VAL_YEAR. train_and_export.py:242 evaluates only `VAL_YEAR+1`, while pitchnet_split() labels all later years 'test'. This will drift when the constants change or 2027 arrives.
- Determinism:
  - v2/v21 seed torch and numpy, but there is no `use_deterministic_algorithms`.
  - Thread counts are hard-coded (24/20/16), so runs are not bit-reproducible across hosts.
  - v1 alone disables mkldnn. `iter_length_sorted_batches` (train_and_export.py:139-147) fixes batch composition across epochs (only batch order is shuffled), and stable-sorted ties put consecutive-in-time outings in the same batch.
- Device handling is CPU-only everywhere (no CUDA path or `.to(device)`). That is fine if intentional, but undocumented. `torch.load(..., weights_only=False)` at eval_and_export.py:39 and materialize_silver.py:403 is arbitrary pickle (trusted local file).
- Unescaped paths in DuckDB SQL (materialize_silver.py:271-273 and :327, materialize_v21.py:327-329) are not quote-safe. io_utils.py escapes correctly.
- Silver schema drift: game_date is DATE in v1 and VARCHAR in v21. The v21 CSV roundtrip relies on `read_csv_auto` sniffing `model_sha256` and `model_version` (materialize_v21.py:327). Pass `all_varchar` or explicit `types=`, as materialize_silver does.
- Dead code and nits: `lengths` is unused (test_pitchnet.py:81); `p_sw, p_wh, p_cs, p_k` are unused (eval_and_export.py:136); the unused `canonical_pitch_idx` / `CANON_PT_MAP` SQL is duplicated (train_v2.py:52 vs model_v2.py:45).
- Per-row f-string CSV loop (materialize_v21.py:288-300) is slow for ~800k rows/year but correct.
- test_retrosheet_event_ordering.py:8: the regex matches only the first column after ORDER BY, so `ORDER BY game_id, EVENT_ID` is not caught. `read_text()` has no encoding and `rglob` scans broad trees.
- test_ingest_live_timestamps_daily.R:18 compares to the New York date; midnight-boundary flake risk is small. test_settle_live_paper_ledger.R:6 and test_report_paper_trading.R:4 hard-code the absolute repo path instead of MLBR_LAKE_ROOT.

## Verified OK
- Lagged priors join (year+1) matches between train_v21.py:61-77/140-142 and materialize_v21.py:68-82/125 (no leakage; 2020 defaults consistently).
- Scaler is fit on `tr_mask` only. The GRU is unidirectional and padding is trailing, so there is no padding leakage. test_pitchnet_strict_causality and test_pitchnet_packed_padding_invariance cover this.
- `outcome` targets are never inputs. `next_ctx` feeds only the next-pitch head (model_v21.py:112).
- ONNX export uses dynamic axes. test_pitchnet_v2.py:59 and test_pitchnet_v21.py:43 check a different B/L at 1e-5. The in-script parity assert is at 1e-4 on 8 outings.
- Idempotent staging, atomic replace and key checks exist in materialize_silver.py.
- Market and ingest tests (archive, export, first_pitch, ledger and settlement R tests) are well-isolated with mocks and tmp dirs.

## Recommendations
1. Fix P1-1 and P1-2 now (the column semantics and the CSW definition), because they feed live trading.
2. Switch to ZSTD in the three Parquet writers.
3. Port staging and validation to materialize_v21.py.
4. Generate meta from training.
5. Make the three data-dependent tests lake-agnostic.
6. Add the split, loss-mask and numpy-ONNX-path tests.
