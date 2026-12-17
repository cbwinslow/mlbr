# `EXP-088` (`Variance-Stabilized Sqrt/Log Tier-2 Projections & Live KXMLBKS Latency/Slippage Frontier`) — `/goal` Prompt

> **Framework:** Follows [`docs/GOAL_SEEK_LOOPER.md`](../GOAL_SEEK_LOOPER.md) (all 6 loops).
> **Motivation:** Directly formalizes two breakthrough empirical findings from our 2026-12-17 diagnostics:
> 1. On 9 expanding OOS seasons (`2017–2025`, `1,808` pitcher-seasons, `698` pitchers), **`sqrt(FIP)` + variance correction ($\hat{y} = \hat{\mu}^2 + \hat{\sigma}^2$)** beat raw linear FIP by **`-18.0 bps`** (`95% CI [-30.9, -5.32]`, `P = 0.997`), with tighter right-tail control than `log(FIP)` + Duan smearing (`-19.4 bps`, `P = 0.908`).
> 2. On locked `2026 H2` `KXMLBKS` (`1,293–1,427` starts), `M4` `T5_NO_Only` remains profitable at `60s` (`+4.69%`) and `120s` (`+3.37%`) entry delays at `1¢` slippage, but flips negative at `5¢` slippage (`-0.47%` to `-2.83%`).

```markdown
Execute Q-CRISP study **EXP-088 (`Variance-Stabilized Sqrt/Log Tier-2 Projections & Live KXMLBKS Latency/Slippage Frontier`)** in `/mnt/storage/Rprojects/mlbr`:

1. **Loop 1 (KB Research):** Query `/srv/kb` for Box-Cox / Anscombe variance-stabilizing transforms, Duan's smearing estimator, and limit-order execution latency / slippage decay.
2. **Loop 2 (Spec + Build + Full-Pop Benchmark):**
   - Author `specs/88_sqrt_fip_and_latency_execution.md` and `models/88_sqrt_fip_and_latency_execution.R` (`--smoke` and `--full`).
   - **Part A (Tier-2 Variance-Stabilizing Projections, `2016–2025` rolling OOS + locked `2026`):** Test `Raw` vs `Sqrt + VarCorr` vs `Log + Duan Smearing` vs `Box-Cox` across pitcher `FIP`, `ERA`, `WHIP`, `HR/9` and batter `ISO` on top of our `PECOTA-Bio` feature set (`4,000`-rep player-clustered bootstrap; verify zero Jensen bias on original scale).
   - **Part B (Tier-5 Live `KXMLBKS` Latency × Slippage Frontier, strict `ADR-075` & `ADR-021`):** Benchmark `0s / 15s / 30s / 60s / 120s` entry delays × `0¢ / 1¢ / 2¢ / 3¢ / 5¢` slippages using `mlbr v0.4.8`'s `mlbr_clustered_evalue_test()`, plus exact break-even slippage curve and `2¢` max-slippage IOC guardrail recommendation for `2027` live ops.
   - Pre-Registered Gate: `Sqrt + VarCorr` (or `Log + Duan`) improves locked `2026` & pooled `2017–2025` pitcher `FIP` RMSE with player-clustered 95% CI `< 0 bps` AND `abs(mean_bias) < 0.01` FIP.
3. **Loop 3–4 (Free-Tier Audit + Proactive Improvements):** Run `python3 python/tools/free_model_router.py --task review`, fix any bias/retransformation/latency caveats, and promote `mlbr_vst_fit()` / `mlbr_vst_predict()` (variance-stabilizing `sqrt`/`log` + Duan smearing helper) into `pkg/mlbr` (`0/0/0` `R CMD check`) if validated.
4. **Loop 5–6 (Publication, Macro 5-Tier Impact & Full Verification Gate):** Generate 3 Dark Cyber 4-asset figures (9-season `sqrt`/`log` FIP RMSE gain + bias check, 2D Latency × Slippage ROI heatmap, start-clustered Shafer $E_T^{\text{clus}}$ decay curve), Study + Lab (`1:1` parity), ADR, `experiments/registry.json`, `ROADMAP.md`, merge to `main`, and pass `proof_lake.R`, `proof_crosswalks()`, `generate_agent_manifest.R`, and `quarto render site/`.
```
