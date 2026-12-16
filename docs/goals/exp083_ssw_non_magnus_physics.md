# `EXP-083` (`Seam-Shifted Wake Non-Magnus Physics Residuals`) — `/goal` Prompt

> **Framework:** Follows [`docs/GOAL_SEEK_LOOPER.md`](../GOAL_SEEK_LOOPER.md) (all 6 loops: KB research, Spec/Build/Verify, Free-Tier Review via `free_model_router.py`, Proactive Improvement, Macro 5-Tier Impact Analysis, and `pro`/Carbon escalation if needed).

```markdown
Execute Q-CRISP study **EXP-083 (`Seam-Shifted Wake Non-Magnus Physics Residuals`)** across all 4.52M Hawk-Eye pitches (`2020–2026`) in `/mnt/storage/Rprojects/mlbr`.
1. Ground in `/srv/kb` fluid dynamics literature (`[Smith 2024, b59eb52c60890187]`, `[Issakhanian 2025, 79c0332c3d50d464]`, `[Healey 2021, 99665a423d7c8e85]`, `[Watts 1987, 750182038b449aab]`).
2. Decompose `pfx_x`, `pfx_z`, and Hawk-Eye `spin_axis` into `ssw_axis_diff_deg` and `ssw_non_magnus_in` (inches of late break perpendicular to Magnus force) after empirically verifying the exact Statcast `spin_axis` clock convention on 4-seam fastballs.
3. Evaluate strictly out-of-sample on locked `2026` pitches (`n ~ 713K`, `2020–2024` train, `2025` val, `4,000`-rep pitcher-clustered bootstrap) above a Magnus-only Stuff baseline on (a) Whiff|Swing LogLoss, (b) Ground-Ball|BIP LogLoss, and (c) Pitch Run Value RMSE.
4. Run `python/tools/free_model_router.py --task audit` + proactive improvement pass + Macro 5-Tier Impact Analysis, publish Study 80 + Lab 80 (`80/80` parity), `ADR-082`, and full verification gate.
```
