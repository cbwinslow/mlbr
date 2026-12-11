# pkg/mlbr — R Package (AGENTS.md)

## Purpose
`mlbr` is an R package and analytical engine providing high-performance, type-safe, and zero-copy access to the local MLB Data Lake via DuckDB and Apache Parquet. It exposes dataset ingestion, lake management (`LakeManager` R6), data proofing/verification (`proof_lake`), and analytical query interfaces.

## Ownership
- Owned by `cbwinslow`.
- Maintained as a production-grade R package eligible for CRAN / GitHub publication.
- Source path: `/mnt/storage/Rprojects/mlbr/pkg/mlbr/`.
- Target installation library: `/mnt/storage/R/library/mlbr`.

## Local Contracts
- **Package Name:** `mlbr` (MUST NOT reference `baseballLake`).
- **Dynamic Pathing:** NEVER hardcode absolute file paths inside functions. Always resolve via `default_lake(lake)` which queries:
  1. Explicit `lake` argument
  2. Environment variable `MLBR_LAKE_ROOT` (with `MLBR_DATA_PATH` legacy fallback)
  3. Option `options("mlbr.lake")` / `options("mlbr.path")`
  4. Local project root detection (`/mnt/storage/Rprojects/mlbr` or `getwd()`)
- **Schema Preservation:** 0 columns dropped. Ingestion and extraction preserve 100% of raw fields.
- **R CMD Check Cleanliness:** Must pass with 0 ERRORS, 0 WARNINGS, and 0 R-code check NOTEs.
- **Documentation:** All exported functions and methods must have complete roxygen2 documentation with `@export`, `@param`, `@return`, and `@examples`.

## Work Guidance
- Use `R6` for manager classes (`LakeManager`).
- Use `duckdb` and `arrow` for zero-copy views over parquet files in `data/raw/`.
- Exported functions:
  - `LakeManager`: R6 controller class with methods `$status()`, `$proof()`, `$duckdb()`, `$find()`, `$describe()`, `$monitor()`.
  - `lake_status(lake)`: Data lake health and inventory audit table.
  - `lake_duckdb(lake, read_only=TRUE)`: DuckDB connection pre-mounted with views across all parquet datasets.
  - `proof_lake(lake, verbose=TRUE)`: Comprehensive test suite of 35 benchmark, schema, and sabermetric invariants.
  - Ingestion wrappers: `statcast_ingest`, `retrosheet_github_ingest`, `fangraphs_ingest`, `lahman_ingest`, `chadwick_ingest`, etc.
  - Silver & Visual helpers: `lake_register_features(con, lake, force_dynamic)`, `lake_register_tunneling(con, lake, force_dynamic)`, `lake_register_pitchnet(con, lake)`, `lake_register_pitchnet_v21(con, lake)` (mounts `v_statcast_pitchnet_v21`), `lake_register_pitchnet_checkpoints(con, lake)`, `lake_register_game_spine(con, lake)` (mounts `v_game_spine_history`, the 42,197-game causal 2008–2025 moneyline spine), `lake_register_game_spine_form(con, lake)` (`EXP-062`), `lake_register_game_spine_lineup(con, lake)` (`EXP-063`), `lake_register_game_spine_splits(con, lake)` (`EXP-064`), `theme_cyber()`, `cyber_palette()`, `cyber_pitch_colors()`, `cyber_quadrant_colors()`, `save_plot_assets()` (writes ZSTD Parquet), `lake_log_experiment()`.
  - Quantitative Engine (`v0.2.x`, S7 + R6 + C99): S7 value types (`PitcherProfile`, `BatterProfile`, `LineupSpec`, `ParkProfile`, `SimConfig`, `PitchMarkovModel`), R6 `GameSimulator` backed by hardened C99 `C_sim_mlb_games` (with `LENGTH()` + `TYPEOF()` guards, `mlbr_simulate_slate()`, `mlbr_calibrate_sim_probs()`, `sim_total_probs()`, `sim_k_ladder()`), and S3 model interface (`mlbr_fit()`, `mlbr_predict()`, `mlbr_eval()`).
  - Live telemetry & Pure-ONNX scoring: `telemetry_coverage(lake, season)` (`make coverage`), `lineup_pocket_k_features()`, `fit_live_hook_survival(..., stage2_extra_terms = ...)` / `predict_live_hook_survival()`, `score_live_pitchnet_checkpoints()`, and `score_live_pitchnet_v21_checkpoints()` (pure `onnxruntime`, zero PyTorch dependency).
- When adding or modifying functions, regenerate docs with `roxygen2::roxygenise()` and reinstall with `R CMD INSTALL pkg/mlbr --library=/mnt/storage/R/library`.

## Verification
- Run test suite: `Rscript -e 'devtools::test("pkg/mlbr")'` or `Rscript R/proof_lake.R`.
- Check package: `R CMD check pkg/mlbr --no-manual --as-cran`.

## Child DOX Index
None.
