# E. pkg/mlbr core review (READ-ONLY) - 2026-12-11

Scope: pkg/mlbr/R/{features,feature_screen,crosswalk,proof,experiment_registry,ai_manifest,domain_s7,helpers,utilities,visuals,manager,zzz}.R, DESCRIPTION, NAMESPACE, man/, sql/*.sql, R/materialize_*.R, R/generate_agent_manifest.R.
Method: read all files; ran roxygen on a scratch copy; queried data/raw/statcast and retrosheet with DuckDB to verify claims; validated experiments/registry.json. No source edited.
Note: the working tree is dirty (features.R, NAMESPACE, DESCRIPTION, man/ edited by someone else during this review). Line numbers refer to the working tree as read.

## P1 (wrong results or broken public API)

### P1-1 Roxygen block attached to the wrong function; lake_register_pitchnet un-exported (uncommitted refactor)
- pkg/mlbr/R/features.R:350-369 holds the `lake_register_pitchnet` docs plus `@export`, but the next function is `.register_hive_view` (line 369). `lake_register_pitchnet` (line 387) has no roxygen block.
- Consequence already visible in `git diff`: NAMESPACE now has `export(.register_hive_view)`, drops `export(lake_register_pitchnet)`, and `man/lake_register_pitchnet.Rd` is deleted (a `man/dot-register_hive_view.Rd` is generated instead).
- pkg/mlbr/tests/testthat/test-pitchnet-silver-view.R:54 calls `mlbr::lake_register_pitchnet(...)`. That fails with "not an exported object". The function is only reachable internally via utilities.R:132.
- Fix: move the roxygen block (350-368) to sit directly above `lake_register_pitchnet` at line 387. Mark `.register_hive_view` with `@noRd` plus `@keywords internal` and no `@export`. Re-run `roxygen2::roxygenise()` and confirm NAMESPACE has `export(lake_register_pitchnet)` and no `.register_hive_view`.

### P1-2 Silver `attack_zone` / `is_in_zone` / `is_chase` treat missing location as a real location (silent bias in a materialized Silver tier)
- features.R:70-75 and sql/01_statcast_features.sql: when `plate_x` or `plate_z` is NULL, every WHEN is NULL and the CASE falls to `ELSE 'Waste'`.
- features.R:84-89: when `zone` and the location are both NULL, `is_in_zone` falls to `ELSE 0`. features.R:117 then gives `is_chase = (is_swing=1 AND is_in_zone=0)`, so a swing with no tracking data counts as a chase.
- Verified on data/raw/statcast: 517,248 swing pitches (swinging_strike, swinging_strike_blocked, foul_tip, foul, hit_into_play) have NULL location and NULL zone. All are flagged `is_chase=1`. That is about 7% of all swings, so chase rate and O-Swing are inflated and 'Waste' is polluted by about 1.0M pitches with NULL `plate_x`.
- This flows to every consumer of data/features/statcast_features (tunneling `attack_zone`/`is_chase` columns, the whiff and CSW models).
- Fix: in both the R string and sql/01, use `CASE WHEN plate_x IS NULL OR plate_z IS NULL THEN NULL ...` for `attack_zone`. Make `is_in_zone` NULL when `zone` is NULL and the location is NULL. Make `is_chase` NULL when `is_in_zone` is NULL. Re-run R/materialize_features.R and R/materialize_tunneling.R, then log the change via `lake_log_experiment()` (CLAUDE.md section 4).
- Related: rate aggregations over these flags (for example `SUM(is_chase)/SUM(is_swing)`) must switch to the NULL-aware denominator once the flags are NULL-able.

### P1-3 crosswalk_game maps doubleheaders incorrectly (wrong join key, silently returns the wrong game)
- crosswalk.R:301-309, 336, 293. Verified in data/raw/retrosheet/games-2023.parquet: `GAME_CT` is VARCHAR '0' (single), '1' (first of DH), '2' (second of DH), and equals the last character of `GAME_ID`.
- The code assumes a 0-based index. For MLB `game_number` 2 it computes `game_ct = 1`, which is the Retrosheet FIRST game. For `gnum == 1` it matches `GAME_CT = 0 OR 1` with `LIMIT 1` and no `ORDER BY`, so the result is nondeterministic.
- The reverse direction (336) maps last digit 1 to `gnum = 2` and last digit 2 to `gnum = 3`, so the schedule lookup at 354-358 gets the wrong game or none.
- The Retrosheet-to-pk Statcast branch (343-350) ignores doubleheaders entirely and takes `sc_matches$game_pk[1]`.
- The fallback branch at 293 does `rg$GAME_CT[1] + 1L` on a character column, which errors with "non-numeric argument".
- `proof_crosswalks` Stage 5 (553) only tests a non-DH game, so it never catches this.
- Fix: `retro_ct <- if (gnum == 1L && !is_dh) 0L else gnum` (needs a DH flag from the schedule's `double_header`/`game_number` plus a count of games on that date). Compare `GAME_CT = as.character(...)`, add `ORDER BY GAME_CT`, and in the reverse direction use `gct` directly (0 means game 1, 1 means 1, 2 means 2) and filter Statcast candidates by DH ordering (earliest `game_pk` is game 1). Add a DH test.

## P2

### P2-1 is_swing / is_whiff exclude bunt swings
- features.R:79-81 (and sql/01). Bronze `description` also contains `foul_bunt` 38,248, `missed_bunt` 7,546, `bunt_foul_tip` 756, `swinging_pitchout` 36. Savant counts `missed_bunt` as a whiff and `foul_bunt` as a swing. Impact is small (about 0.7% of swings) but it breaks parity with published whiff and swing definitions.
- Fix: add them, or document the exclusion in the manifest caveats (ai_manifest.R:143-148, LAKE_AGENT_PROMPT.md rule 3). `audit_lake_semantic` test 3 and the prompt hard-code the same definition.

### P2-2 SQL duplicated between sql/*.sql and the R strings (drift risk, two sources of truth)
- features.R:31-133 duplicates sql/01_statcast_features.sql. features.R:190-311 duplicates sql/02_pitch_tunneling.sql. materialize_tunneling.R reads the .sql file but `lake_register_tunneling(force_dynamic=TRUE)` uses the R copy. They are currently equivalent except the `game_type` guard. P1-2 above must be fixed in both places.
- Fix: have the R functions `readLines(system.file("sql", ...))` (ship sql/ under pkg/mlbr/inst/sql) or have the materializers call the R function only.

### P2-3 Registry write is not corruption-safe (data-loss path)
- experiment_registry.R:78-82: if registry.json fails to parse, `tryCatch(..., error = function(e) list())` silently starts from an empty registry. The next `write_json` (line 145) then overwrites 75 experiments with 1. No backup, no abort.
- Also not atomic (direct write, no tmp+rename) and has no lock. Two concurrent `lake_log_experiment` calls (the materializer scripts run in parallel) race and lose updates.
- Fix: on a parse error, `stop()` with the file path. Write to `reg_file.tmp` then `file.rename`. Consider a lockfile.
- Verified registry.json currently: 75 entries, no duplicate ids, valid statuses and tiers, all required keys present, README has 75 rows, agent_context.json has the same 75 ids, all 509 artifact paths exist.

### P2-4 agent_context.json drops registry precision when regenerated
- ai_manifest.R:305 writes `compact_context` (including `experiments = lake_get_experiments()`) with `digits = 6`. jsonlite then writes decimals to 6 places, so a p-value of 3e-8 becomes 0.000000. The registry deliberately uses `digits = NA` (experiment_registry.R:145), so the two files disagree after `generate_agent_manifest()`.
- Fix: `digits = NA` here too.

### P2-5 Stale or incorrect API advertised to agents
- ai_manifest.R:115 `r_helper = "crosswalk_game(id, to = 'game_pk')"`. `crosswalk_game` has no `to` argument (crosswalk.R:206). It misleads agents reading lake_manifest.json.
- ai_manifest.R:309-336: LAKE_AGENT_PROMPT.md hard-codes row counts (14.5M, 23.8M, 527,990, 42,197, ...) that drift from the lake.
- ai_manifest.R:219-230: the test is named "20% - 30%" and the detail says "Swings-only ~24%" but the PASS band is 8-15% of all pitches. The name and band disagree, so the test is misleading.
- manager.R:33 docs say "28-check"; proof_lake runs a different count.

### P2-6 Non-atomic Silver rebuilds (the safe staging+rename pattern in materialize_features/tunneling is not used elsewhere)
- `unlink(out_dir)` before the write: R/materialize_biomechanics_framing.R:57, R/materialize_game_spine_history.R:293, _form.R:193, _lineup.R:206, _splits.R:225. A crash mid-write leaves the Silver table empty or partial, and `lake_register_*` then mounts the partial table.
- Fix: write to `<out>_staging`, verify, then rename (copy the pattern from materialize_features.R:182-198).

### P2-7 lake_find_column only inspects the first file per source
- utilities.R:23-33 uses `sample_files[1]` as the whole source. Verified: statcast-2008-03.parquet does contain bat_speed and arm_angle (schemas are unioned), so Statcast is OK today. For sources whose schema evolves (fangraphs bat-1901 vs bat-2025, retrosheet games-1900 vs games-2025) the match set is wrong (false negatives for modern columns). `lake_describe` takes the alphabetically last file (utilities.R:170), which is inconsistent.
- Fix: scan first and last (or all) files with union, or query DuckDB `DESCRIBE`.

### P2-8 Undeclared hard dependencies
- DBI (63 `DBI::` uses across the scoped files, features.R and crosswalk.R without a `requireNamespace` guard) and duckdb are in Suggests only, while lake_duckdb, every `lake_register_*`, crosswalk_*, proof_crosswalks, build_lake_manifest, and audit_lake_semantic need them. jsonlite (generate_agent_manifest) and httr2 are also Suggests with no guard.
- Fix: move DBI and duckdb to Imports (the package's central API is DuckDB), or guard every entry point.
- DESCRIPTION also depends on `baseballr` via `Remotes` pinned to a commit (R CMD check/CRAN cannot resolve it); acceptable for a private package, but note it.

### P2-9 biomechanics Silver does not cover the full population and has silent edge behaviour
- materialize_biomechanics_framing.R:60: `game_year BETWEEN 2020 AND 2026` and `game_type = 'R'` only. That is justified for arm_angle, but `csaa_pitch` (called-strike framing) and the Alan Nathan quantities could span 2008-2026 and include postseason. CLAUDE.md section 2 mandates full-population materialization once validated. Document the restriction in the registry or extend.
- Unmatched strike-zone bins use `COALESCE(g.p_cs_exp, 0.0)`: a called strike in an unseen bin scores +1.0 CSAA. Prefer dropping the row (NULL).
- The 2021-2023 training grid is applied to the same rows (in-sample).

## P3

- feature_screen.R:292-301: the paired z-test treats rows as independent. Pitches within a game, pitcher, or batter are clustered, so p-values and q-values are anti-conservative. Cluster by game_pk or use season-level paired deltas.
- feature_screen.R:119-139 `feature_diagnostics`: with an all-NA or single-value column, `s` is NA and `if (s > 0)` errors. Guard with `isTRUE(s > 0)`.
- feature_screen.R:20: `utils::globalVariables("delta_bps")` is dead (the symbol is created in-function via `$`).
- crosswalk.R:138,142: `query_clean` is interpolated unescaped into SQL (injection, or a broken query on an apostrophe). The `name` branch escapes; retro/bbref do not. Also `as.integer(query_clean)` for IDs above 2^31 becomes NA, then `sprintf("%d", NA)` is a SQL syntax error. crosswalk.R:110: the auto-detect regex `^[a-z]{4,6}[0-9]{2,3}$` misclassifies BBRef IDs with 7+ letters (e.g. judgeaa01 has 7 letters), which fall through to the name search.
- crosswalk.R:237-246 re-defines a hard-coded team-name VALUES table that duplicates `team_crosswalk()` (dead duplication). The `proof_crosswalks` Stage 4 asserts properties of a literal table (tautology).
- crosswalk.R:34-36: duplicate `team_statcast` values (LAA/MIA/WSH appear twice). Reverse `match()` is order-dependent. Retrosheet FLO to MIA (2012) breaks continuity: game_spine_history.R:105-112 keys Elo and prior-season stats on retro team code, so Marlins 2012 get ELO_BASE and the 0.5 prior fallback.
- game_spine_history.R:233-236: the league FIP fallback uses `lg` indexed by the current season, i.e. the same-season league mean (mild look-ahead). Use the prior season, which is what `sp_prior` already does.
- experiment_registry.R:116 and 154: timestamp labelled "UTC" but formatted in local time (`format(Sys.time(), ...)` without `tz="UTC"`).
- experiment_registry.R:180: `nchar(key_info) > 60` errors (length > 1 condition) if `formulas[[1]]` is a multi-element list or vector. Wrap with `paste(..., collapse=" ")`.
- experiment_registry.R: empty `formulas` or `artifacts` round-trip as `[]` (17 formulas, 11 artifacts entries in registry.json), so the schema type varies between object and array. Normalize with `setNames(list(), character())`.
- helpers.R:51-57 `write_df`: `unlink(path)` then `file.rename` is not atomic and leaves no file if the rename fails. Check the rename result.
- helpers.R:61-70 `default_lake`: hard-codes `/mnt/storage/Rprojects/mlbr` as a fallback, which is surprising in any other environment.
- helpers.R:15-33 `retry`: lazy `expr` is re-evaluated each attempt (correct), but it retries on any error including programming errors.
- visuals.R:96-137 `save_plot_assets`: no PNG for plotly input and no `.html` for ggplot (as documented), and `theme_cyber` is not enforced. The relative `dir = "models"` depends on the cwd.
- domain_s7.R:252: roxygen says `config` defaults to `SimConfig()` but the S7 generic has no default, so `matchup_event_probs(p, b)` errors. PitcherProfile validator (59-79) does not enforce scalar length for rates (a length-2 `k_rate` raises an `if` condition error rather than a validation message).
- zzz.R: `S7::methods_register()` is correct; `@useDynLib` sits on `.onLoad`'s roxygen and is valid.
- manager.R:104: hard-coded `/tmp/baseball-ingest.log`.
- generate_agent_manifest.R:4: hard-coded `.libPaths("/mnt/storage/R/library")`.
- utilities.R:62-66: `lake_duckdb(read_only = TRUE)` with `":memory:"` works with duckdb 2.0.0 (verified), but the argument is meaningless for in-memory databases and may fail on other duckdb versions.

## Checked, no issue found
- NAMESPACE/man: before the working-tree refactor, every `export()` had an .Rd alias and a definition (no missing docs; no orphans), and roxygen reproduced NAMESPACE and man/ exactly apart from the P1-1 change.
- SQL rates: materialize_features.R verification uses `SUM(is_whiff)::DOUBLE / NULLIF(SUM(is_swing),0)` (sum-before-divide, NULLIF present). materialize_tunneling.R:93-94 aggregate ratios use `SUM/NULLIF(SUM)`. The per-row `break_to_tunnel_ratio` uses `GREATEST(tunnel_dist_in, 1.0)` as a documented denominator floor.
- Tunneling SQL: windows partition by `(game_pk, at_bat_number)` ordered by `pitch_number`. Pairs require `prev_pitch_number = pitch_number - 1` and the same pitcher, so filtered-out pitches and mid-PA pitching changes are excluded. Kinematics (vy_f, t_flight, y=23.8 commit-point) are internally consistent.
- Chadwick joins use `key_mlbam` against Statcast `pitcher`/`batter` and `key_retro` for Retrosheet; the register is accessed via `v_chadwick_register` everywhere in scope.
- Full-population mandate: no sampling, LIMIT, or TABLESAMPLE in any `materialize_*.R` production path. `proof_statcast` samples 6 files for bounds (verification only, acceptable). materialize_features.R and materialize_tunneling.R use verified staging + swap + sort-order checks.
- Global state: no `<<-` outside tryCatch handlers in proof.R (local `res` list); no `options()` changes; `.onLoad` side effects limited to S7 registration. Compiled artifacts (`src/*.o`, `*.so`) are untracked.
- feature_screen.R is causal (train < T, parameters from training rows only) and handles non-finite inputs and family validation.

## Recommended order of fixes
1. P1-1 (restores the export and un-breaks the test), then re-run roxygen.
2. P1-2 plus P2-1 plus P2-2 together (one SQL change, one re-materialization of statcast_features and statcast_tunneling, one registry entry).
3. P1-3 with a doubleheader test.
4. P2-3, P2-4, P2-6 (cheap robustness).
