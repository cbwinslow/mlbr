# 2026 Free-Tier Model Routing & Delegation Registry (OpenCode Zen + OpenRouter)

> **Purpose:** Keep `mlbr`'s review loops, second-opinion audits, spec critiques, and literature synthesis powered by the **strongest live free-tier models** across **OpenCode Zen** and **OpenRouter**, retiring deprecated/outdated models (`opencode/nemotron-3-ultra-free` is officially **RETIRED**).
> **Verified Live:** 2026-12-16 via `opencode models`, `https://openrouter.ai/api/v1/models`, and live smoke inference.

---

## 1. Live Verified Free-Tier Roster (Priority Order)

| Priority | Provider | Model ID | Context | Tools / Reasoning | Live Smoke | Best Delegation Use Case |
|---:|---|---|---:|---|---|---|
| **1** | OpenCode Zen | `opencode/deepseek-v4.1-flash-free` | Large | Reasoning + Code | **OK (`2.5s`)** | Mathematical derivation checks, temporal-leakage audits, SQL/R/C99 code review |
| **2** | OpenCode Zen | `opencode/muse-ember-1.1-free` | Large | Reasoning + Plan | **OK (`3.2s`)** | Spec critique, architectural second opinions, Q-CRISP study narrative & rubric review |
| **3** | OpenCode Zen | `opencode/subq-savant-1.4-free` | Large | Reasoning | Live | Hard multi-step statistical & experimental design critique |
| **4** | OpenRouter `:free` | `recursive/flint-v1.1:free` | `262K` | Tools + Reasoning | **OK (`17.2s`)** | Deep chain-of-thought second-opinion audits (long-context specs/diffs) |
| **5** | OpenRouter `:free` | `z-ai/glm-5.3:free` | `1,048K` | Tools + Reasoning | Catalog (watch `429`) | Massive-context synthesis / fallback when upstream rate limit clears |
| **6** | OpenRouter `:free` | `nvidia/nemotron-3.5-super-vl:free` | `1,000K` | Tools + Reasoning | Catalog | Next-gen Nemotron 3.5 fallback (replaces retired `nemotron-3-ultra`) |
| **7** | OpenRouter `:free` | `openrouter/free` | `200K` | Auto-router | Catalog | Last-resort automatic free-tier fallback |

### Retired / Paid-Only Notes
- **Retired:** `opencode/nemotron-3-ultra-free` (unavailable / superseded by `deepseek-v4.1-flash-free`, `muse-ember-1.1-free`, `glm-5.3:free`, and `nemotron-3.5-super-vl:free`).
- **Paid-Only on OpenRouter:** `baidu/ernie-5.5-flash-preview` and `baai/bge-m3` embeddings are currently paid endpoints (`HTTP 402` without OpenRouter credits).

---

## 2. Token-Disciplined Delegation Protocol

- **Quality over speed:** Prefer passing focused, structured summaries/diffs (`<= 12,000` chars) rather than dumping entire 1,000-line files so free-tier reasoning models spend their budget on deep analysis instead of boilerplate.
- **CLI Router:** Use `python/tools/free_model_router.py`:

```bash
# Second-opinion leakage & math audit via DeepSeek v4.1 Flash -> Muse Ember -> Flint v1.1 cascade
python3 python/tools/free_model_router.py --task audit --prompt-file /tmp/audit_brief.md

# Spec & architecture review via Muse Ember 1.1 -> DeepSeek v4.1 Flash cascade
python3 python/tools/free_model_router.py --task review --prompt "Critique EXP-082 framing x ABS interaction..."
```

- **Never commit secrets:** `free_model_router.py` reads `OPENROUTER_API_KEY` from process env or `~/.bash_secrets` at runtime only.
