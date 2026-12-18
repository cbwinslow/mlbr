# mlbr task runner. `make help` lists targets. `make verify` is the pre-push gate (CLAUDE_HANDOFF.md §4).
SHELL := /bin/bash
.ONESHELL:
.SHELLFLAGS := -eu -o pipefail -c
export MLBR_LAKE_ROOT ?= $(CURDIR)

R := Rscript
CHECK_DIR ?= /tmp/mlbr-rcheck

.PHONY: help verify test test-pkg test-r test-py check proof crosswalks manifest guardrails coverage ingest-dry render deploy-site schedule-snapshot install roadmap-status

help: ## List targets
	@grep -E '^[a-z-]+:.*## ' $(MAKEFILE_LIST) | awk -F':.*## ' '{printf "  %-12s %s\n", $$1, $$2}'

verify: proof crosswalks manifest test guardrails ## Full pre-push gate: proofs, manifest parity, all tests, guardrails

test: test-pkg test-r test-py ## All unit tests (package, repo R scripts, Python)

test-pkg: ## pkg/mlbr testthat suite
	$(R) -e 'r <- as.data.frame(devtools::test("pkg/mlbr", reporter = "summary")); if (sum(r$$failed) + sum(r$$error) > 0) quit(status = 1)'

test-r: ## Repo-level R tests in tests/ (trader, settler, ingest, reporter)
	$(R) -e 'r <- as.data.frame(testthat::test_dir("tests", reporter = "summary", stop_on_failure = FALSE)); if (sum(r$$failed) + sum(r$$error) > 0) quit(status = 1)'

test-py: ## pytest suite
	pytest -q tests/

check: ## R CMD build + check --no-manual (must be 0 errors / 0 warnings / 0 notes)
	rm -rf $(CHECK_DIR) && mkdir -p $(CHECK_DIR) && cd $(CHECK_DIR)
	R CMD build --no-build-vignettes $(CURDIR)/pkg/mlbr
	_R_CHECK_FORCE_SUGGESTS_=false R CMD check --no-manual mlbr_*.tar.gz
	tail -3 mlbr.Rcheck/00check.log

proof: ## Lake invariant proofs
	$(R) R/proof_lake.R

crosswalks: ## Crosswalk proofs
	$(R) -e 'mlbr::proof_crosswalks()'

manifest: ## Agent manifest + Study/Lab parity
	$(R) R/generate_agent_manifest.R

guardrails: ## No hardcoded lake paths in tracked R/Python/SQL changes
	git diff --name-only HEAD -- '*.R' '*.py' '*.sql' | xargs -r python3 .agents/scripts/check_guardrails.py

coverage: ## Live pitch-telemetry coverage vs stored schedule (SEASON=2026)
	$(R) -e 'r <- mlbr::telemetry_coverage(season = $(or $(SEASON),2026)); cat(sprintf("final=%d ingested=%d missing=%d\n", r$$n_final, r$$n_ingested, nrow(r$$missing))); print(r$$missing)'

ingest-dry: ## Count games the daily telemetry ingest would fetch (DAYS=3)
	$(R) R/ingest/ingest_live_timestamps_daily.R --days $(or $(DAYS),3) --dry-run

schedule-snapshot: ## Store today's dated schedule copy (SEASONS=2026,2027; default this year)
	$(R) R/ingest/snapshot_schedule_daily.R $(if $(SEASONS),--seasons $(SEASONS))

install: ## Install pkg/mlbr from the working tree
	R CMD INSTALL pkg/mlbr

render: ## Render the Quarto site to site/docs (untracked build output)
	quarto render site/

deploy-site: ## Render locally and publish site/docs/ to the gh-pages branch (DEPLOY_DRY_RUN=1, SKIP_RENDER=1)
	DEPLOY_DRY_RUN="$(or $(DEPLOY_DRY_RUN),0)" SKIP_RENDER="$(or $(SKIP_RENDER),0)" bash ops/deploy_site_gh_pages.sh

.PHONY: data-dictionary data-dictionary-test
DD_PAGES := site/data_dictionary.qmd site/data_dictionary/bronze.qmd site/data_dictionary/silver.qmd site/data_dictionary/gold.qmd site/data_dictionary/conventions.qmd

data-dictionary: ## Regenerate data dictionary (JSON, CSV, Quarto pages) and render its pages
	python3 python/tools/generate_data_dictionary.py
	for f in $(DD_PAGES); do quarto render $$f || exit 1; done

data-dictionary-test: ## Check the generated data dictionary (views covered, types, descriptions)
	pytest -q tests/test_data_dictionary.py

roadmap-status: ## Print live completion progress across ROADMAP.md high-stakes objectives
	@python3 -c 'import re, pathlib; txt = pathlib.Path("ROADMAP.md").read_text(); pd = re.compile(r"^\s*- \[x\]", re.M); pa = re.compile(r"^\s*- \[[ x]\]", re.M); d, t = len(pd.findall(txt)), len(pa.findall(txt)); print("ROADMAP Progress: %d/%d tasks done (%.1f%%)" % (d, t, 100*d/max(t,1))); [print("  [%2d/%2d] %s" % (len(pd.findall(s)), len(pa.findall(s)), s.splitlines()[0].replace("### ", "").strip())) for s in re.split(r"\n(?=### )", txt) if s.startswith("### Objective") or s.startswith("### Completed")]'
