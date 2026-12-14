#!/usr/bin/env python3
"""Lightweight guardrail for mlbr.

Supports two invocation modes:
1. CLI mode (`Makefile` / pre-commit): `python3 .agents/scripts/check_guardrails.py file1.R file2.py ...`
   Checks each provided path directly without reading stdin. Exits non-zero if
   any hardcoded canonical path violation is found in `.R`/`.py`/`.sql` files.
2. Antigravity PostToolUse hook mode (no CLI arguments): reads hook JSON on
   stdin and emits advisory `systemMessage` JSON on stdout (always exits 0 so
   it never breaks an interactive session).
"""
from __future__ import annotations

import json
import sys
from pathlib import Path

HARDCODED_ROOT = "/mnt/storage/Rprojects/mlbr"


def check_path(target_path: str) -> tuple[list[str], list[str]]:
    """Return (advisories, violations) for a single path."""
    p = Path(target_path)
    advisories: list[str] = []
    violations: list[str] = []

    if p.name == "registry.json" and "experiments" in p.parts:
        advisories.append(
            "mlbr guardrail: experiments/registry.json changed -- remember to run "
            "`Rscript R/generate_agent_manifest.R` before closeout."
        )

    if p.suffix in {".R", ".py", ".sql"} and p.exists() and ".agents" not in p.parts:
        try:
            text = p.read_text(encoding="utf-8", errors="ignore")
            if HARDCODED_ROOT in text:
                violations.append(
                    f"mlbr guardrail: hardcoded `{HARDCODED_ROOT}` found in {target_path}. "
                    "Use `mlbr::default_lake()` (or dynamic path resolution) per AGENTS.md."
                )
        except OSError:
            pass

    return advisories, violations


def main(argv: list[str] | None = None) -> int:
    cli_paths = list(sys.argv[1:] if argv is None else argv)

    # CLI mode (used by `make guardrails` via xargs)
    if cli_paths:
        all_advisories: list[str] = []
        all_violations: list[str] = []
        for path in cli_paths:
            adv, viol = check_path(path)
            all_advisories.extend(adv)
            all_violations.extend(viol)
        for msg in all_advisories:
            print(msg, file=sys.stderr)
        for msg in all_violations:
            print(msg, file=sys.stderr)
        return 1 if all_violations else 0

    # Hook mode (reads Antigravity hook JSON on stdin, always fails open)
    if sys.stdin.isatty():
        print(json.dumps({}))
        return 0
    try:
        payload = json.load(sys.stdin)
    except Exception:
        print(json.dumps({}))
        return 0

    tool_call = payload.get("toolCall") or {}
    args = tool_call.get("args") or {}
    target_path = args.get("Path") or args.get("TargetFile") or args.get("path") or ""
    if not target_path:
        print(json.dumps({}))
        return 0

    advisories, violations = check_path(target_path)
    warnings = advisories + violations
    if warnings:
        print(json.dumps({"systemMessage": "\n".join(warnings)}))
    else:
        print(json.dumps({}))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
