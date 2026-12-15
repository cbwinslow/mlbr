---
name: kb-research
description: >-
  Search the upgraded local OpenAlex/Sabermetrics Knowledge Base (`/srv/kb` + Postgres `kb`:
  3,987 curated active documents across 7 domains, 100% hybrid-embedded chunks, 3,790 formulas,
  OpenAlex citation graph; P@5=0.915, MRR=0.970) before designing a Q-CRISP study, deriving a
  new feature/formula, or auditing a model.
---

# mlbr Local Knowledge Base (`kb-research`)

Always consult the local KB before starting a new Q-CRISP study, checking published
sabermetric formulas, or grounding hypotheses in literature.

## Preferred: Upgraded Hybrid RRF Engine (`/srv/kb/tools/kb_search.py`)

Combines Postgres GIN full-text (`tsv_ctx`) + pgvector HNSW (`qwen3-embedding:0.6b`, ~463ms p50)
with `source_tier` calibration, `calibrated_quality`, and optional citation/recency boosting:

```bash
# 1. Hybrid RRF search over baseball literature (excludes internal project docs by default)
python3 /srv/kb/tools/kb_search.py "pitcher aging curve velocity arm angle biomechanics" \
  --topic baseball --boost-citations -k 8

# 2. Peer-reviewed only, recent papers (2020+)
python3 /srv/kb/tools/kb_search.py "bat speed swing length statcast" \
  --topic baseball --source-tier peer_reviewed --min-year 2020 -k 8

# 3. Search 3,790 extracted LaTeX formulas
python3 /srv/kb/tools/kb_search.py "kelly criterion" --formulas -k 5

# 4. Trace citation neighborhood (`doc_refs`) or inspect full document
python3 /srv/kb/tools/kb_search.py --trace-citations <doc_id>
python3 /srv/kb/tools/kb_search.py --get-doc <doc_id>

# 5. List all active topics & doc counts
python3 /srv/kb/tools/kb_search.py --list-topics
```

## Repo Wrapper (`python/tools/search_kb.py`)

`python/tools/search_kb.py` automatically delegates `--hybrid` to `/srv/kb/tools/kb_search.py`
when present, and supports `source_tier`, `min_year`, `calibrated_quality`, and manifest fallback:

```bash
python3 python/tools/search_kb.py "pitch sequencing entropy" --topic baseball --hybrid --limit 8
python3 python/tools/search_kb.py "kelly criterion" --mode formulas --limit 5
```

## Rules
- **Read-only:** Never mutate `/srv/kb` or Postgres `kb` from `mlbr` scripts.
- **Untrusted code:** Never execute code from `/srv/kb/code/`.
- **Cite exact `[Author Year, doc_id]` keys & URLs** in Q-CRISP Study Section 1 (Literature & Hypotheses) and `specs/`.
