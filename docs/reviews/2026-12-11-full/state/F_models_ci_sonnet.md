# F: models / workbooks / CI / repo hygiene review (read-only)

Scope: models/*.R (84), workbooks/*.R (73), .github/workflows, site/_quarto.yml, site/analyses/*.qmd structure, .gitignore, repo size. Findings verified by command output (counts), with spot file:line reads. Not every script was read in full; "sampled" noted.

## Headline numbers
- .git = 291 MB (pack 279 MB), 147 commits. Largest blobs are committed .rds (8.6, 8.5, 8.3 MB) and a 4.8 MB data_dictionary html, stored in history twice.
- Tracked: 570 png, 433 html, 216 rds, 205 parquet, 2 onnx. models/ has 723 tracked files (502 MB on disk), site/docs 459 tracked (406 MB), site/assets 349 MB.
- Same interactive widget is tracked 3x (e.g. stuff04_pitcher_stuff_vs_location_interactive.html in models/, site/assets/, site/docs/assets/; 4 MB each).

## Parity (positive, with gaps)
Numbered 01-72 are 1:1:1 across site/analyses, workbooks, site/workbooks (verified by set diff). Gaps:
- P2: 5 unnumbered analyses (experiment_registry, pitch_classification, pitch_clustering, run_expectancy, xwoba_surface .qmd) have no lab or workbook guide, violating the CLAUDE.md section 5 mandate. workbooks/my_first_experiment.R has no analysis. Fix: number them or document an exemption list in R/generate_agent_manifest.R.
- P3: models/ has 84 scripts vs 72 studies: duplicate prefixes 01, 25 (x4: 25_build_2026_inputs, 25_market_benchmark_2026, 25_market_benchmark_gate, 25_reconcile_inputs_2025), 68-72 (multiple). Ambiguous study-to-script mapping. Fix: manifest mapping study -> script(s), suffix helpers as `25a_`.

## Findings

### P1 CI does not test most of the repo
.github/workflows/ci.yml:33-35 only runs R CMD build/check on pkg/mlbr. Gaps:
- Top-level tests/ (14 files: pytest .py and R test_*.R, incl. 40 KB test_live_kprop_paper_trader.R) never run in CI. These guard money-handling paper trading/settlement logic.
- No parse/lint check of 84 models + 73 workbooks (cheap `Rscript -e 'parse()'` loop would catch syntax breaks), no quarto render check, no lintr.
- ci.yml triggers only main; r-version pinned 4.5 but no renv.lock exists (no lockfile at all, verified), so CI and server library (/mnt/storage/R/library) can diverge.
- Mitigation: R CMD check --as-cran will run pkg testthat (25 files) if tests are not skipped on CI; confirm lake-dependent tests use skip_if_not.
Fix: add jobs for pytest tests/, Rscript tests/test_*.R, parse-all-scripts; add renv or pak lockfile.

### P1 Pages deploys committed build output
.github/workflows/pages.yml:21-24 uploads site/docs, never renders Quarto. So the 406 MB rendered tree must be committed (459 tracked files, 250 html), which is the largest driver of bloat; every re-render rewrites multi-MB html blobs into history. _quarto.yml:3 output-dir: docs, :391 freeze: auto.
Fix: stop tracking site/docs and site/assets build outputs; render on a runner (needs data, so alternatively publish via gh-pages branch force-push with orphan history, or upload artifact from server). Add `site/docs/`, `site/_freeze` to .gitignore.

### P1 Repo bloat has no strategy
.gitignore ignores data/, models/*.pt only. 216 .rds / 570 png / 433 html / 205 parquet / 2 onnx are tracked; models/ alone is 502 MB. Large .rds (fig58_*.rds 8 MB) hold full ggplot objects with embedded data, committing both .rds and .parquet audit data duplicates payload.
Fix: git-lfs or DVC/R2 for models/*.{rds,parquet,onnx} and large html; keep only manifest+hash in git; `git filter-repo` to purge history (expect .git well below 100 MB); ignore models/*.html when copy exists in site/assets. Remove the 3x copies (models/ -> site/assets -> site/docs/assets) by making site/assets the sole destination or symlinking.

### P2 Saved-Object Invariant not uniformly met
Of 84 models scripts: saveRDS in 27, ggsave in 29, but pkg helper `save_plot_assets` (pkg/mlbr/R/visuals.R:96, png+rds+parquet) used by 46 (grep of helper names; sampled). Scripts lacking any saveRDS include 01_eda_feature_expansion, 01_whiff_model, 02-24 core studies, 25-37 (list above in grep). Some of these may route via the helper, so it is unverified per-script; but the invariant (png+rds+audit+widget) is not enforced mechanically. Fix: add a check to generate_agent_manifest.R/CI listing figures in site/ lacking .rds/.parquet siblings in models/.

### P2 theme_cyber duplicated and diverging
Re-defined locally in models/50_...:629 (as function), 51_...:476, 52_...:371, 53_...:308 (as object), and theme_cyber_dark in 01_eda_feature_expansion.R:134, while the package has theme_cyber(base_size, base_family) at pkg/mlbr/R/visuals.R:10. Local objects vs function signature differ, so palette drift is likely. Fix: delete local copies, call mlbr::theme_cyber().

### P2 Duplicated metric helpers across scripts
logloss_vec defined 5x, logloss 2x, brier inline in models/*.R (grep) while pkg/mlbr/R/metrics.R exists. Fix: move to pkg and replace; add testthat tests.

### P2 Hardcoded paths
57 of 157 models+workbooks files contain /mnt/storage, /home/cbwinslow or 192.168 literals. Examples: `.libPaths(c("/mnt/storage/R/library", ...))` at models/01_whiff_model.R:14, 05_...:15, 07_...:12, 08_...:12, 11-14_*:12; hardcoded study URL http://192.168.10.1:8088/... at models/02_platoon_splits_analysis.R:491 and 03_tunneling_stuff_plus.R:1389. Reproducibility on any host other than cbwdellr720 fails; also leaks internal LAN IP into published artifacts. Fix: `Sys.getenv("MLBR_ROOT")`/`here::here()`, R_LIBS_USER in .Renviron, URL from options.

### P2 Reproducibility
- 42 of 84 model scripts have no set.seed (grep -L). Several stochastic (Monte Carlo, CV, bootstrap) so results are not deterministic.
- 0 scripts call sessionInfo()/session_info(); no renv.lock. Model/package versions unrecorded per experiment.
- lake_log_experiment used in 51 of 84 scripts; CLAUDE.md section 4 requires logging every validated/rejected result. Fix: have a shared `mlbr_run_context(seed=)` that sets seed, writes sessionInfo json next to outputs, and logs registry.

### P3 Giant monolith scripts
models/04_player_projections_marcel_aging.R is 2498 lines, 03_tunneling_stuff_plus.R 1404. Hard to review/test; extract model functions to pkg/mlbr/R with tests.

### P3 Secrets by name
No secret files tracked (`git ls-files` matches only generated html/figure names containing "key"/"secret"-like substrings, and pkg/mlbr/man/normalize_pitcher_key.Rd; false positives). Env-var names referenced: API_KEY/TOKEN-style tokens appear in python/tools/generate_data_dictionary.py only; no values read. Recommend adding gitleaks to CI, since ingest scripts target Kalshi/Polymarket.

### P3 Misc
- .gitignore: no `*.rds`, `site/docs`, `.env`, `.Renviron`, `*.onnx` rules; tests/__pycache__ is ignored (0 tracked) fine.
- ci.yml lacks `concurrency`, `permissions: contents: read`, and caching.

## Recommended order
1. Move build outputs/binaries out of git (LFS/R2) + filter-repo (P1).
2. Expand CI to run tests/, parse scripts, enforce asset invariant (P1).
3. Lockfile + shared run-context (seed, sessionInfo, registry) (P2).
4. Dedupe theme_cyber and metrics into pkg; remove hardcoded paths (P2).
5. Close the 5-study parity gap (P2).

## Pros/Cons and improvements (per project protocol)
- LFS/purge: pro smaller clones, cons rewrites history (coordinate force-push). 
- Render-in-CI: pro reproducible site, cons needs data access (use pre-rendered artifact upload from server instead).
- Ways to improve: manifest-driven parity + asset checks in CI; pkg-level `save_study_assets()` made mandatory.
