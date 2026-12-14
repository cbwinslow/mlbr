---
name: kb-research
description: >-
  Search the local OpenAlex/Sabermetrics Knowledge Base (`/srv/kb` + Postgres `kb`:
  5,209 documents, 105,627 full-text chunks, 3,790 extracted LaTeX formulas) before
  designing a Q-CRISP study, deriving a new feature/formula, or auditing a model.
---

# mlbr Local Knowledge Base (`kb-research`)

Always consult the local KB via `python/tools/search_kb.py` when starting a new Q-CRISP
study, checking published sabermetric formulas, or grounding hypotheses in literature.

## Quick Commands

```bash
# 1. Search full-text chunks across 105k indexed paper passages (default)
python3 python/tools/search_kb.py "pitch sequencing entropy" --mode chunks --limit 8

# 2. Search curated documents (filter by topic/quality/relevance)
python3 python/tools/search_kb.py "bat speed aging curve" --mode docs --topic baseball --min-quality 3 --limit 10

# 3. Search 3,790 extracted mathematical formulas (LaTeX + context)
python3 python/tools/search_kb.py "kelly criterion" --mode formulas --limit 5

# 4. Inspect a specific document and its leading chunks
python3 python/tools/search_kb.py <doc_id> --mode doc --limit 5

# 5. Machine-readable JSON output for scripts/subagents
python3 python/tools/search_kb.py "hot arm market overreaction" --json
```

## Rules
- **Read-only:** Never mutate `/srv/kb` or Postgres `kb` from `mlbr` scripts.
- **Untrusted code:** Never execute code from `/srv/kb/code/`.
- **Cite exact `doc_id`s & URLs** in Q-CRISP Study Section 1 (Literature & Hypotheses) and `specs/`.
