#!/usr/bin/env python3
"""Token-disciplined Free-Tier Model Delegation Router (OpenCode Zen + OpenRouter).

Routes second-opinion audits, spec reviews, and code checks across verified 2026
free-tier models (retiring deprecated nemotron-3-ultra-free), with automatic
fallback on rate limits (HTTP 429) or timeouts.

Usage:
  python3 python/tools/free_model_router.py --task audit --prompt-file brief.md
  python3 python/tools/free_model_router.py --task review --prompt "Review ..."
"""

from __future__ import annotations

import argparse
import os
import pathlib
import re
import shutil
import subprocess
import sys
import time
from typing import Any

import httpx

TASK_ROUTES: dict[str, list[tuple[str, str]]] = {
    "audit": [
        ("opencode", "opencode/deepseek-v4.1-flash-free"),
        ("opencode", "opencode/muse-ember-1.1-free"),
        ("openrouter", "recursive/flint-v1.1:free"),
        ("openrouter", "z-ai/glm-5.3:free"),
        ("openrouter", "openrouter/free"),
    ],
    "review": [
        ("opencode", "opencode/muse-ember-1.1-free"),
        ("opencode", "opencode/deepseek-v4.1-flash-free"),
        ("opencode", "opencode/subq-savant-1.4-free"),
        ("openrouter", "recursive/flint-v1.1:free"),
        ("openrouter", "openrouter/free"),
    ],
    "code": [
        ("opencode", "opencode/deepseek-v4.1-flash-free"),
        ("opencode", "opencode/flint-v1.1-free"),
        ("openrouter", "z-ai/glm-5.3:free"),
        ("openrouter", "recursive/flint-v1.1:free"),
    ],
}


def load_openrouter_key() -> str:
    k = os.environ.get("OPENROUTER_API_KEY", "").strip()
    if k:
        return k
    sec = pathlib.Path.home() / ".bash_secrets"
    if sec.exists():
        m = re.search(r'^\s*(?:export\s+)?OPENROUTER_API_KEY\s*=\s*(.+)$', sec.read_text(errors="ignore"), re.M)
        if m:
            return m.group(1).strip().strip('"').strip("'")
    return ""


def call_opencode(model: str, prompt: str, timeout: int = 90) -> str:
    oc = shutil.which("opencode") or str(pathlib.Path.home() / ".opencode/bin/opencode")
    if not pathlib.Path(oc).exists():
        raise RuntimeError("opencode CLI not found")
    out = subprocess.check_output([oc, "run", "-m", model, prompt], text=True, timeout=timeout, stderr=subprocess.STDOUT)
    cleaned = out.strip()
    if not cleaned:
        raise RuntimeError("Empty response from opencode")
    return cleaned


def call_openrouter(model: str, prompt: str, max_tokens: int = 1200, timeout: float = 60.0) -> str:
    key = load_openrouter_key()
    if not key:
        raise RuntimeError("OPENROUTER_API_KEY not configured")
    r = httpx.post(
        "https://openrouter.ai/api/v1/chat/completions",
        headers={"Authorization": f"Bearer {key}", "Content-Type": "application/json"},
        json={"model": model, "messages": [{"role": "user", "content": prompt}], "max_tokens": max_tokens},
        timeout=timeout,
    )
    if r.status_code != 200:
        raise RuntimeError(f"HTTP {r.status_code}: {r.text[:200]}")
    msg: dict[str, Any] = r.json()["choices"][0]["message"]
    content = (msg.get("content") or msg.get("reasoning") or "").strip()
    if not content:
        raise RuntimeError("Empty response from OpenRouter")
    return content


def run_delegation(task: str, prompt: str, max_chars: int = 12000, max_tokens: int = 1200) -> tuple[str, str]:
    trimmed = prompt[:max_chars]
    errors: list[str] = []
    for provider, model in TASK_ROUTES[task]:
        t0 = time.time()
        try:
            if provider == "opencode":
                resp = call_opencode(model, trimmed)
            else:
                resp = call_openrouter(model, trimmed, max_tokens=max_tokens)
            return f"{provider}:{model} ({time.time() - t0:.1f}s)", resp
        except Exception as exc:
            errors.append(f"{provider}:{model} -> {exc}")
    raise RuntimeError("All free-tier models failed:\n  " + "\n  ".join(errors))


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--task", choices=tuple(TASK_ROUTES.keys()), default="audit")
    parser.add_argument("--prompt", default="", help="Inline prompt text")
    parser.add_argument("--prompt-file", default="", help="Path to markdown/text prompt file")
    parser.add_argument("--max-chars", type=int, default=12000, help="Token-discipline input cap (chars)")
    parser.add_argument("--max-tokens", type=int, default=1200, help="Max completion tokens for OpenRouter")
    args = parser.parse_args()

    text = args.prompt
    if args.prompt_file:
        text = pathlib.Path(args.prompt_file).read_text(encoding="utf-8")
    if not text.strip():
        sys.exit("Error: provide --prompt or --prompt-file")

    used, response = run_delegation(args.task, text, max_chars=args.max_chars, max_tokens=args.max_tokens)
    print(f"=== Delegated Free-Tier Model: {used} ===\n")
    print(response)


if __name__ == "__main__":
    main()
