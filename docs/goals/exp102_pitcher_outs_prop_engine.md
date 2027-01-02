# Goal-Seek Prompt: `EXP-102` — Pitcher Outs Recorded (`KXMLBOUTS`) Hook-Coupled Live Prop Engine (`CLO-371`)

## Objective
Extend the verified `M4` hook-coupled pitcher state engine (`KXMLBKS`, `+13.2%` ROI / `Calmar = 10.7`) to **Kalshi Pro Baseball Outs Recorded (`KXMLBOUTS`, `2,327` settled `2026` H2 markets, `754,539` minute-level candles, `1¢` median spread, `0.5x` quadratic fee)**:
1. Ground the discrete-time hurdle survival formulation in `/srv/kb` literature (`[Burris 2018, 94b7b64d527d0532]`, `[Kvamme 2019, 8e47b943cd5e3db0]`, `[Lee 2019, be88ab75a5e2c56b]`, `[Dalen 2025, 96fcab04d395d703]`).
2. Train strictly on `2026` H1 (`< 2026-07-01`) MLB pitch-level survival data (zero market lookahead) and evaluate strictly OOS on locked `2026` H2 (`>= 2026-07-01`) `KXMLBOUTS` live quotes across `M0_Market`, `M1_Naive_Normal`, `M2_Hook_Hurdle_Discrete`, and `M3_Hook_Spline_GAM`.
3. Enforce all Tier-5 execution guardrails (`ADR-021`, `ADR-023`, `ADR-085` game-clustered Shafer `E`-value, `ADR-086` `<= 2¢` IOC, `ADR-090` `Q_max = 25`, `q60` latency delay stress test) and quantify cross-prop correlation $\rho(\text{KXMLBKS}, \text{KXMLBOUTS})$ on overlapping starts.
4. Apply an honest **Market-Efficiency Promotion Gate** (`PROMOTE` only if game-clustered Log-Loss beats `M0_Market` AND `+1¢` IOC + `q60` delay net ROI 95% CI clears `0` with `E_pos > 1`; otherwise `PAPER_TRACK` or `ABSTAIN` with `w_kxmlbouts = 0`).
5. Run an independent read-only adversarial audit, publish Study 97 + Lab 97 (`97/97` parity), log `ADR-102` + `experiments/registry.json`, pass `make verify`, deploy site to `gh-pages`, close Linear `CLO-371`, and push `main`.
