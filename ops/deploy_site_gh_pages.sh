#!/usr/bin/env bash
# Render the Quarto site locally and publish site/docs/ to the gh-pages branch.
#
# Why local: 63 site/*.qmd pages execute R chunks against the local Parquet data
# lake, so a stock GitHub-hosted runner cannot render the site.
#
# Usage:
#   ops/deploy_site_gh_pages.sh [--dry-run] [--skip-render]
#   DEPLOY_DRY_RUN=1 make deploy-site   # stage a gh-pages commit without pushing
#   SKIP_RENDER=1   make deploy-site   # publish already-rendered site/docs/
set -euo pipefail

DRY_RUN="${DEPLOY_DRY_RUN:-0}"
SKIP_RENDER="${SKIP_RENDER:-0}"
for arg in "$@"; do
  case "$arg" in
    --dry-run) DRY_RUN=1 ;;
    --skip-render) SKIP_RENDER=1 ;;
    *) echo "Unknown argument: $arg" >&2; exit 2 ;;
  esac
done

ROOT="$(git rev-parse --show-toplevel)"
cd "$ROOT"

# Guard: rendered output must never be tracked on main again.
if [[ -n "$(git ls-files -- site/docs | head -n 1)" ]]; then
  echo "ERROR: site/docs/ is still tracked on this branch. Untrack it before deploying." >&2
  exit 1
fi

if [[ "$SKIP_RENDER" != "1" ]]; then
  command -v quarto >/dev/null 2>&1 || { echo "ERROR: quarto not found in PATH." >&2; exit 1; }
  echo "[deploy-site] Rendering Quarto site (site/ -> site/docs/)..."
  quarto render site/
fi

if [[ ! -f site/docs/index.html ]]; then
  echo "ERROR: site/docs/index.html not found; render the site first." >&2
  exit 1
fi

# GitHub Pages must serve asset directories starting with '_' unchanged.
touch site/docs/.nojekyll

TMP_BASE="$(mktemp -d "${TMPDIR:-/tmp}/mlbr-gh-pages.XXXXXX")"
TMP_WT="$TMP_BASE/gh-pages"
cleanup() {
  git worktree remove --force "$TMP_WT" >/dev/null 2>&1 || true
  rm -rf "$TMP_BASE"
}
trap cleanup EXIT

BRANCH="gh-pages"
if git show-ref --verify --quiet "refs/heads/$BRANCH"; then
  git worktree add -f "$TMP_WT" "$BRANCH" >/dev/null
elif [[ -n "$(git ls-remote --heads origin "$BRANCH" 2>/dev/null || true)" ]]; then
  git fetch origin "$BRANCH:$BRANCH" >/dev/null
  git worktree add -f "$TMP_WT" "$BRANCH" >/dev/null
else
  git worktree add --orphan -b "$BRANCH" "$TMP_WT" >/dev/null
fi

# Replace the entire gh-pages tree with the freshly rendered site.
find "$TMP_WT" -mindepth 1 -maxdepth 1 ! -name .git -exec rm -rf {} +
tar -C site/docs -cf - . | tar -C "$TMP_WT" -xf -

cd "$TMP_WT"
git add -A
if git rev-parse --verify --quiet HEAD >/dev/null && git diff --cached --quiet; then
  echo "[deploy-site] No site changes to publish; gh-pages is already up to date."
else
  git commit -q -m "Deploy Quarto site ($(date -u +%Y-%m-%dT%H:%M:%SZ))"
  if [[ "$DRY_RUN" == "1" ]]; then
    echo "[deploy-site] Dry run: prepared gh-pages commit $(git rev-parse --short HEAD); not pushing."
  else
    git push -q origin "$BRANCH"
    echo "[deploy-site] Pushed gh-pages commit $(git rev-parse --short HEAD) to origin ($(git rev-parse --short HEAD))."
  fi
fi
