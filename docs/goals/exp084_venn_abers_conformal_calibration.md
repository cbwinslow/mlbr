# `EXP-084` (`Venn-Abers Conformal Calibration & Abstention on Sim-v4`) — `/goal` Prompt

> **Framework:** Follows [`docs/GOAL_SEEK_LOOPER.md`](../GOAL_SEEK_LOOPER.md) (all 6 loops).

```markdown
Execute Q-CRISP study **EXP-084 (`Venn-Abers Conformal Calibration & Abstention on Sim-v4`)** in `/mnt/storage/Rprojects/mlbr`.
1. Ground in `/srv/kb` conformal/calibration literature (`[Angelopoulos 2023, c69aa191d8363c25]`, `[Silva Filho 2023, a4147e40f8c78743]`, `[Shafer 2021, cf549f9dca34d9b1]`).
2. Fit an inductive Venn-Abers probability calibrator on `2024–2025` OOS `Sim-v4` (`c99-v4.0`) win/prop probabilities, outputting guaranteed finite-sample intervals `[p0, p1]` for every locked `2026` game.
3. Evaluate whether abstaining whenever `p_mkt` lies inside `[p0, p1]` improves calibration error, Sharpe ratio, and Shafer `mlbr_evalue_betting_test()` wealth vs. `ADR-069` point-estimate temperature calibration (`4,000`-rep date-clustered bootstrap).
4. Run `python/tools/free_model_router.py --task audit` + proactive improvement pass + Macro 5-Tier Impact Analysis, publish Study 81 + Lab 81, ADR, and full verification gate.
```
