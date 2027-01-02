"""Module entrypoint for `python3 -m python.execution` (avoids runpy double-import warning)."""

from .kalshi_adapter import main

if __name__ == "__main__":
    raise SystemExit(main())
