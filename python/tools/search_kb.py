#!/usr/bin/env python3
"""Read-only CLI search helper for the local OpenAlex/Sabermetrics KB (`/srv/kb` + Postgres `kb`).

Queries Postgres `kb` (`documents`, `chunks` via GIN `tsv_ctx`, and `formulas`
via GIN `tsv`) with zero third-party Python dependencies (`psql` CLI), and falls
back automatically to `/srv/kb/manifest/documents.jsonl` when Postgres is
unavailable or `--manifest-only` is set.

Usage:
  python3 python/tools/search_kb.py "pitch sequencing entropy" --mode chunks --limit 8
  python3 python/tools/search_kb.py "bat speed aging curve" --mode docs --limit 10
  python3 python/tools/search_kb.py "kelly criterion" --mode formulas --limit 5
  python3 python/tools/search_kb.py 952000894e6b20ec --mode doc
"""
from __future__ import annotations

import argparse
import json
import os
import shutil
import subprocess
import sys
from pathlib import Path
from typing import Any

DEFAULT_KB_ROOT = Path(os.environ.get("MLBR_KB_ROOT", "/srv/kb"))
DEFAULT_KB_DB = os.environ.get("MLBR_KB_DB", "kb")


def _sql_lit(val: str) -> str:
    return "'" + val.replace("'", "''") + "'"


def build_sql(
    mode: str,
    query: str,
    limit: int = 8,
    topic: str | None = None,
    min_quality: int | None = None,
    min_relevance: int | None = None,
    source_tier: str | None = None,
    min_year: int | None = None,
    include_internal: bool = False,
) -> str:
    """Build a read-only Postgres JSON-returning SQL query for the `kb` database."""
    q_lit = _sql_lit(query)
    lim = max(1, min(int(limit), 50))
    filters = ["d.status = 'active'"]
    if not include_internal and not source_tier:
        filters.append("COALESCE(d.source_tier, '') <> 'internal_project_doc'")
    if source_tier:
        filters.append(f"d.source_tier = {_sql_lit(source_tier)}")
    if min_year is not None:
        filters.append(f"d.pub_year >= {int(min_year)}")
    if topic:
        filters.append(f"{_sql_lit(topic)} = ANY(d.topics)")
    if min_quality is not None:
        filters.append(f"COALESCE(d.calibrated_quality, d.quality, 0) >= {int(min_quality)}")
    if min_relevance is not None:
        filters.append(f"COALESCE(d.relevance, 0) >= {int(min_relevance)}")
    where_doc = " AND ".join(filters)

    if mode == "chunks":
        return f"""
        WITH q AS (SELECT websearch_to_tsquery('english', {q_lit}) AS tsq),
        hits AS (
          SELECT
            c.chunk_id,
            c.doc_id,
            c.position,
            d.title,
            d.source,
            d.source_tier,
            d.pub_year,
            d.url,
            COALESCE(d.calibrated_quality, d.quality) AS quality,
            d.relevance,
            d.topics,
            ROUND(ts_rank_cd(c.tsv_ctx, q.tsq)::numeric, 4) AS score,
            LEFT(REGEXP_REPLACE(COALESCE(c.context || ' | ', '') || c.text, E'\\\\s+', ' ', 'g'), 420) AS snippet
          FROM chunks c
          JOIN documents d ON d.doc_id = c.doc_id
          CROSS JOIN q
          WHERE {where_doc}
            AND c.tsv_ctx @@ q.tsq
          ORDER BY score DESC, COALESCE(d.calibrated_quality, d.quality, 0) DESC, COALESCE(d.relevance, 0) DESC
          LIMIT {lim}
        )
        SELECT COALESCE(json_agg(hits), '[]'::json) FROM hits;
        """

    if mode == "docs":
        return f"""
        WITH q AS (SELECT websearch_to_tsquery('english', {q_lit}) AS tsq),
        hits AS (
          SELECT
            d.doc_id,
            d.title,
            d.source,
            d.kind,
            d.url,
            d.path,
            d.quality,
            d.relevance,
            d.topics,
            d.methods,
            LEFT(REGEXP_REPLACE(COALESCE(d.summary, ''), E'\\\\s+', ' ', 'g'), 360) AS summary,
            ROUND(ts_rank_cd(
              to_tsvector('english', d.title || ' ' || COALESCE(d.summary, '')),
              q.tsq
            )::numeric, 4) AS score
          FROM documents d
          CROSS JOIN q
          WHERE {where_doc}
            AND to_tsvector('english', d.title || ' ' || COALESCE(d.summary, '')) @@ q.tsq
          ORDER BY score DESC, COALESCE(d.quality, 0) DESC, COALESCE(d.relevance, 0) DESC
          LIMIT {lim}
        )
        SELECT COALESCE(json_agg(hits), '[]'::json) FROM hits;
        """

    if mode == "formulas":
        return f"""
        WITH q AS (SELECT websearch_to_tsquery('english', {q_lit}) AS tsq),
        hits AS (
          SELECT
            f.formula_id,
            f.doc_id,
            f.doc_title AS title,
            f.doc_url AS url,
            f.section,
            f.label,
            f.latex,
            LEFT(REGEXP_REPLACE(COALESCE(f.context_before, '') || ' ' || COALESCE(f.context_after, ''), E'\\\\s+', ' ', 'g'), 280) AS context,
            ROUND(ts_rank_cd(f.tsv, q.tsq)::numeric, 4) AS score
          FROM formulas f
          CROSS JOIN q
          WHERE f.tsv @@ q.tsq
          ORDER BY score DESC
          LIMIT {lim}
        )
        SELECT COALESCE(json_agg(hits), '[]'::json) FROM hits;
        """

    if mode == "doc":
        return f"""
        WITH meta AS (
          SELECT
            d.doc_id, d.title, d.source, d.kind, d.url, d.path,
            d.quality, d.relevance, d.trust, d.topics, d.methods, d.summary,
            (
              SELECT COALESCE(json_agg(sub), '[]'::json)
              FROM (
                SELECT position, LEFT(REGEXP_REPLACE(text, E'\\\\s+', ' ', 'g'), 500) AS text
                FROM chunks
                WHERE doc_id = d.doc_id
                ORDER BY position ASC
                LIMIT {lim}
              ) sub
            ) AS chunks
          FROM documents d
          WHERE d.doc_id = {q_lit}
          LIMIT 1
        )
        SELECT COALESCE(json_agg(meta), '[]'::json) FROM meta;
        """

    raise ValueError(f"Unsupported mode: {mode}")


def query_postgres_kb(sql: str, db: str = DEFAULT_KB_DB) -> list[dict[str, Any]]:
    """Execute read-only JSON query against Postgres `kb` via `psql`."""
    if shutil.which("psql") is None:
        raise RuntimeError("`psql` binary not found in PATH.")
    res = subprocess.run(
        ["psql", "-d", db, "-At", "-v", "ON_ERROR_STOP=1", "-c", sql],
        capture_output=True,
        text=True,
        check=False,
        timeout=30,
    )
    if res.returncode != 0:
        raise RuntimeError(f"psql query failed: {res.stderr.strip()}")
    raw = res.stdout.strip()
    if not raw:
        return []
    return json.loads(raw)


def search_manifest_fallback(
    query: str,
    limit: int = 8,
    kb_root: Path = DEFAULT_KB_ROOT,
) -> list[dict[str, Any]]:
    """Fallback keyword search over `/srv/kb/manifest/documents.jsonl`."""
    manifest = kb_root / "manifest" / "documents.jsonl"
    if not manifest.exists():
        raise FileNotFoundError(f"KB manifest not found: {manifest}")
    terms = [t.lower() for t in query.split() if t.strip()]
    if not terms:
        return []
    scored: list[tuple[int, dict[str, Any]]] = []
    with manifest.open("r", encoding="utf-8") as fh:
        for line in fh:
            line = line.strip()
            if not line:
                continue
            d = json.loads(line)
            hay = f"{d.get('title', '')} {d.get('source', '')} {d.get('url', '')}".lower()
            hits = sum(1 for t in terms if t in hay)
            if hits > 0:
                scored.append((
                    hits,
                    {
                        "doc_id": d.get("doc_id"),
                        "title": d.get("title"),
                        "source": d.get("source"),
                        "kind": d.get("kind"),
                        "url": d.get("url"),
                        "path": d.get("path"),
                        "score": hits / len(terms),
                    },
                ))
    scored.sort(key=lambda x: (-x[0], str(x[1].get("title") or "")))
    return [row for _, row in scored[: max(1, int(limit))]]


def format_markdown(mode: str, results: list[dict[str, Any]], backend: str) -> str:
    if not results:
        return f"No results found (backend={backend}, mode={mode})."
    lines = [f"### KB Search Results ({len(results)} hits | backend={backend} | mode={mode})"]
    for idx, r in enumerate(results, 1):
        title = r.get("title") or "(untitled)"
        doc_id = r.get("doc_id") or ""
        src = r.get("source") or ""
        url = r.get("url") or ""
        score = r.get("score")
        q_str = f" | q={r.get('quality')}/r={r.get('relevance')}" if r.get("quality") is not None else ""
        s_str = f" | score={score}" if score is not None else ""
        lines.append(f"\n{idx}. **{title}** (`{doc_id}` | {src}{q_str}{s_str})")
        if url:
            lines.append(f"   - URL: {url}")
        if mode == "chunks" and r.get("snippet"):
            lines.append(f"   - Snippet: {r['snippet']}")
        elif mode == "docs" and r.get("summary"):
            lines.append(f"   - Summary: {r['summary']}")
        elif mode == "formulas":
            lines.append(f"   - LaTeX: `{r.get('latex', '')}`")
            if r.get("context"):
                lines.append(f"   - Context: {r['context']}")
        elif mode == "doc":
            if r.get("summary"):
                lines.append(f"   - Summary: {r['summary']}")
            for ch in r.get("chunks") or []:
                lines.append(f"   - [chunk {ch.get('position')}]: {ch.get('text')}")
    return "\n".join(lines)


def main(argv: list[str] | None = None) -> int:
    parser = argparse.ArgumentParser(description="Search the local OpenAlex/Sabermetrics KB.")
    parser.add_argument("query", help="Search query string (or doc_id when --mode doc).")
    parser.add_argument("--mode", choices=("chunks", "docs", "formulas", "doc"), default="chunks")
    parser.add_argument("--limit", type=int, default=8)
    parser.add_argument("--topic", default=None, help="Filter by KB topic tag (e.g. baseball, methods).")
    parser.add_argument("--source-tier", default=None, help="Filter by source_tier (peer_reviewed, preprint, etc.).")
    parser.add_argument("--min-year", type=int, default=None, help="Minimum publication year.")
    parser.add_argument("--include-internal", action="store_true", help="Include internal_project_doc entries.")
    parser.add_argument("--hybrid", action="store_true", help="Delegate to /srv/kb/tools/kb_search.py hybrid RRF engine.")
    parser.add_argument("--min-quality", type=int, default=None)
    parser.add_argument("--min-relevance", type=int, default=None)
    parser.add_argument("--db", default=DEFAULT_KB_DB)
    parser.add_argument("--kb-root", type=Path, default=DEFAULT_KB_ROOT)
    parser.add_argument("--manifest-only", action="store_true", help="Skip Postgres and search manifest JSONL.")
    parser.add_argument("--json", action="store_true", dest="as_json", help="Emit raw JSON output.")
    args = parser.parse_args(argv)

    kb_hybrid = args.kb_root / "tools" / "kb_search.py"
    if args.hybrid and not args.manifest_only and kb_hybrid.exists():
        cmd = [sys.executable, str(kb_hybrid), args.query, "-k", str(args.limit), "--boost-citations"]
        if args.topic:
            cmd += ["--topic", args.topic]
        if args.source_tier:
            cmd += ["--source-tier", args.source_tier]
        if args.min_year is not None:
            cmd += ["--min-year", str(args.min_year)]
        if args.min_quality is not None:
            cmd += ["--min-quality", str(args.min_quality)]
        if args.include_internal:
            cmd.append("--include-internal")
        if args.mode == "docs":
            cmd.append("--documents")
        elif args.mode == "formulas":
            cmd.append("--formulas")
        if args.as_json:
            cmd.append("--json")
        res = subprocess.run(cmd, check=False)
        return res.returncode

    backend = "postgres"
    if args.manifest_only:
        backend = "manifest"
        results = search_manifest_fallback(args.query, limit=args.limit, kb_root=args.kb_root)
    else:
        try:
            sql = build_sql(
                args.mode,
                args.query,
                limit=args.limit,
                topic=args.topic,
                min_quality=args.min_quality,
                min_relevance=args.min_relevance,
                source_tier=args.source_tier,
                min_year=args.min_year,
                include_internal=args.include_internal,
            )
            results = query_postgres_kb(sql, db=args.db)
        except Exception:
            backend = "manifest"
            results = search_manifest_fallback(args.query, limit=args.limit, kb_root=args.kb_root)

    if args.as_json:
        print(json.dumps({"backend": backend, "mode": args.mode, "results": results}, indent=2))
    else:
        print(format_markdown(args.mode, results, backend=backend))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
