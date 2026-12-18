# site — Multi-Page Quarto Documentation & Analysis Gallery (AGENTS.md)

## Purpose
`site` contains the Quarto website source code, configuration, visual assets, and machine learning analysis gallery for the `mlbr` platform. It builds into `/mnt/storage/Rprojects/mlbr/site/docs` (untracked, gitignored build output) and is published to the `gh-pages` branch for `cloudcurio.cc` and GitHub Pages.

## Ownership
- Owned by `cbwinslow`.
- Maintained as an interactive, publication-ready data science site inspired by scikit-learn's `auto_examples` gallery.

## Local Contracts
- **Build Engine:** Quarto (`/usr/local/bin/quarto` or `/usr/lib/rstudio-server/bin/quarto/bin/quarto`).
- **Target Output Directory:** `docs/` (relative to `site/`, i.e. `site/docs/`) — **untracked / gitignored**; never commit rendered HTML to `main`.
- **Deployment:** Local render → `gh-pages` branch via `make deploy-site` (`ops/deploy_site_gh_pages.sh`); Pages source = `gh-pages` root (`ADR-088`). Stock GitHub-hosted CI cannot render because `63` pages execute R chunks against the local data lake.
- **Domain & CNAME:** `cloudcurio.cc`.
- **Navigation & Layout:**
  - Left-docked, collapsible sidebar with structured category grouping.
  - Global full-text search integrated into sidebar/overlay.
  - Automatic sitemap generation enabled (`sitemap: true`).
  - Analysis gallery listing with cards, categories, tags, and reading/execution times.
- **Reproducibility:** All code chunks use `library(mlbr)` and DuckDB zero-copy views. R plots use high-resolution svg/png (`fig-format: retina`, `fig-width: 8`, `fig-height: 5`).

## Work Guidance
- Site layout:
  - `_quarto.yml`: Root project configuration and sidebar navigation.
  - `index.qmd`: Executive dashboard, interactive lake status table, quickstart code.
  - `setup.qmd`: Installation and environment configuration (RStudio Server + local R).
  - `architecture.qmd`: Parquet partition layout, DuckDB zero-copy mounting, rate-limit safety rules.
  - `gallery.qmd`: Scikit-learn style card gallery of all studies.
  - `analyses/*.qmd`: Machine learning & quantitative studies (`01` through `76`, plus 4 foundational tutorials: `pitch_clustering`, `pitch_classification`, `xwoba_surface`, `run_expectancy`). Authoritative study list and navigation live in `site/_quarto.yml` and `site/gallery.qmd` (verified mechanically by `R/generate_agent_manifest.R`).
  - `workbooks/*.qmd`: Companion Student Work-Along Labs with strict 1:1 parity for every numbered Q-CRISP study (`lab01`–`lab76`, matching `workbooks/lab01`–`lab76_*.R`).
- Build command: `quarto render site/` from project root (or `make render`).
- Deploy command: `make deploy-site` (renders, then pushes `site/docs/` to `gh-pages`; `DEPLOY_DRY_RUN=1` stages without pushing, `SKIP_RENDER=1` reuses an existing render).

## Verification
- Test compilation: `cd /mnt/storage/Rprojects/mlbr && quarto render site/` must execute with exit code 0.
- Verify output: Check that `/mnt/storage/Rprojects/mlbr/site/docs/index.html` and analysis HTML files exist and render without markdown/code syntax errors.
- Verify `site/docs/` is untracked: `git ls-files site/docs | wc -l` must be `0`.

## Child DOX Index
None.
