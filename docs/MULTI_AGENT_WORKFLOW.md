# Multi-Agent Workflow & Safe Orchestration Guide (`mlbr`)

This document codifies how multiple AI coding agents (**Antigravity (`agy`)**, **Claude Code (`claude`)**, and **OpenCode v2 (`opencode`)**) collaborate on `mlbr` on `cbwdellr720` with **zero working-tree collisions** and **100% Terms-of-Service compliance**.

---

## 1. Git Worktree Isolation (Mandatory for Parallel Agents)

Never let two active agents edit the same working tree simultaneously. Use `git worktree` so every track has its own branch and working directory while sharing the same `.git` object store and the same read-only/append-only data lake (`MLBR_LAKE_ROOT=/mnt/storage/Rprojects/mlbr`).

| Worktree Path | Branch | Primary Owner | Active Track |
|---|---|---|---|
| `/mnt/storage/Rprojects/mlbr` | `main` | Shared / Production | Canonical lake root (`data/`), production timers, clean merges |
| `/mnt/storage/Rprojects/mlbr-claude` | `claude/*` | Claude Code | Moneyline rebuild (`EXP-061`–`063`), feature screening |
| `/mnt/storage/Rprojects/mlbr-engine` | `agy/world-class-engine` | Antigravity (`agy`) | `pkg/mlbr` S3/S7/R6 modeling core, Monte Carlo simulator, Pitch Markov, `PitchNet v2` |

### Rules for Worktree Hygiene
1. Set `export MLBR_LAKE_ROOT=/mnt/storage/Rprojects/mlbr` when running scripts from a secondary worktree so `mlbr::default_lake()` resolves to the canonical Parquet lake without duplicating a single byte of data.
2. Always stage files explicitly (`git add <paths>`); never use `git add -A`.
3. Coordinate experiment numbers (`EXP-064+`) and ADR numbers (`ADR-060+`) against `origin/main` before merging.
4. Keep `specs/` and `experiments/registry.json` as the shared source of truth across agents.

---

## 2. Terms-of-Service Safe Subagent Orchestration (Zero Ban Risk)

### PROHIBITED (Risk of Account Suspension)
- **Never** extract, copy, or proxy **Claude Pro / Max consumer subscription OAuth tokens** into `opencode`, custom scripts, or automated headless subagent loops.
- **Never** run automated third-party harnesses that impersonate first-party CLI sessions on consumer subscription plans.

### APPROVED & 100% COMPLIANT PATTERNS
1. **OpenCode v2 + OpenRouter / Commercial API Keys (`opencode v2.5+`):**
   - Configure `opencode` with `OPENROUTER_API_KEY` (or direct pay-as-you-go `ANTHROPIC_API_KEY` / `OPENAI_API_KEY` / `GEMINI_API_KEY`).
   - Commercial API billing is explicitly permitted for headless runs (`opencode run ...`), local server mode (`opencode serve`), and **ACP (Agent Client Protocol)** integrations.
   - Ideal for delegating narrow, deterministic tasks: unit-test generation, PyTorch script refactoring, or second-opinion read-only code audits.
2. **First-Party Interactive Parallel Sessions:**
   - Run **Claude Code** interactively in its own terminal on `/mnt/storage/Rprojects/mlbr-claude` and **Antigravity (`agy`)** on `/mnt/storage/Rprojects/mlbr-engine`.
   - Hand off artifacts through git commits, `specs/`, and `DECISIONS.md`.
3. **Antigravity Built-In Subagents (`research`, `self`):**
   - Use `agy`'s built-in read-only `research` subagent for independent post-implementation audits (zero extra auth needed).

---

## 3. Shared Contract Bus Across Agents
Every agent working on `mlbr` MUST honor:
- `AGENTS.md` (Medallion architecture, 1:1 Study/Lab parity, Dark Cyber 4-asset preservation, ADR-021 privacy).
- `specs/SPEC-ROADMAP-WORLD-CLASS-ENGINE.md` (Master 6-phase execution plan).
- `make verify` + tarball `R CMD check --no-manual --no-vignettes` (`0/0/0`) before merging any branch to `main`.
