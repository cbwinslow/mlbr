# `EXP-085` (`Ridge-Regularized Orthogonal Contextual Moneyline Spine v3`) — `/goal` Prompt

> **Framework:** Follows [`docs/GOAL_SEEK_LOOPER.md`](../GOAL_SEEK_LOOPER.md) (all 6 loops).

```markdown
Execute Q-CRISP study **EXP-085 (`Ridge-Regularized Orthogonal Contextual Moneyline Spine v3`)** implementing `opencode/muse-ember-1.1-free`'s `EXP-082` v3 audit recommendation in `/mnt/storage/Rprojects/mlbr`.
1. Replace the 7 raw collinear contextual diffs from `EXP-082` with 3 strictly causal orthogonal composites: (a) 2-season decaying EB framing scaled by `0.73x` in `2026` ABS, (b) leverage-weighted 3d bullpen workload, and (c) signed eastward/westward recency-weighted timezone shift (`[Song 2017, 10781826db9b0ea5]`).
2. Fit nested-rolling-CV Ridge logistic regression (`2016–2025`, `22,763` games + locked `2026` games) and test against `M0` (`EXP-063`) with 4,000-rep date-clustered bootstrap.
3. Run `python/tools/free_model_router.py --task audit` + proactive improvement pass + Macro 5-Tier Impact Analysis, publish Study 82 + Lab 82, ADR, and full verification gate.
```
