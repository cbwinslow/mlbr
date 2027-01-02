# Spec 102: Pitcher Outs Recorded (`KXMLBOUTS`) Hook-Coupled Live Prop Engine

- **Experiment ID:** `EXP-102` (`CLO-371`)
- **Date:** `2027-01-02`
- **Tier:** Tier 5 (Live Markets & Execution) coupled to Tier 1/4 Hook Survival
- **Literature Grounding (`/srv/kb`):**
  - `[Burris 2018, 94b7b64d527d0532]` — Pitch-level fatigue toxin & fastball velocity decay in MLB pitchers.
  - `[Kvamme 2019, 8e47b943cd5e3db0]` — Discrete-time survival hazard modeling & proper Brier/log-loss evaluation.
  - `[Lee 2019, be88ab75a5e2c56b]` — Dynamic landmarking survival with competing risks at longitudinal checkpoints.
  - `[Dalen 2025, 96fcab04d395d703]` — Jump-diffusion covariance $\beta_{i \leftarrow j}$ across correlated prediction market contracts (`KXMLBOUTS` vs `KXMLBKS`).

## 1. Mathematical Formulation (Discrete Hurdle Survival)

At each end-of-inning checkpoint $I \in \{1, 2, 3, 4, 5\}$ for starting pitcher $p$ in game $g$:
- Let $O_{\text{obs}}(I)$ be the cumulative outs recorded by starter $p$ through the end of inning $I$, and $O_{\text{final}}$ be his total outs recorded in the start.
- Let $S = \lceil \text{floor\_strike} \rceil$ be the integer outs threshold (e.g., `floor_strike = 15.5` $\implies S = 16+$ outs), and $r = S - O_{\text{obs}}(I)$ be the remaining outs required.
- Because managers predominantly remove starters **between innings**, remaining outs $O_{\text{rem}} = O_{\text{final}} - O_{\text{obs}}(I)$ has a point mass at $0$ (hooked before inning $I+1$) and discrete mass clustered at multiples of $3$:

$$P(O_{\text{final}} \ge S \mid X_t) = \begin{cases} 1, & S \le O_{\text{obs}}(I) \\ (1 - \hat{p}_{\text{hook,next}}(X_t)) \cdot \hat{P}(O_{\text{rem}} \ge r \mid \text{returns}, X_t, r), & S > O_{\text{obs}}(I) \end{cases}$$

where:
- **Stage 1 (Between-Inning Hook Hazard):** $\hat{p}_{\text{hook,next}}(X_t) = \sigma(\beta^\top X_t)$ fitted via logistic regression on `2026` H1 (`< 2026-07-01`) using pitch count, inning factor, `pitches_so_far:inning`, current-inning pitch/run/walk stress, cumulative runs/walks, score differential, Statcast biomechanical fatigue (`dv_ff`, `dv_ff_in_game`, `dext_ff`, `drel_drift`), bullpen 3d/7d workload (`bp_pitches_3d`, `bp_pitches_7d`), and strictly causal prior outs per start (`dyn_outs_mu`).
- **Stage 2 (Conditional Discrete Survival):** Fitted on returning checkpoints (`hooked_before_next == 0`) expanded across integer remaining-out thresholds $r \in \{1, \dots, 18\}$, with out-of-fold cross-fitted $\hat{p}_{\text{hook,next}}$ (5-fold date-grouped CV in H1), inning-boundary structure (`r_mod3`, `rem_inns = ceiling(r / 3)`), and non-linear pitch-count × `r` splines (`M3_Hook_Spline_GAM`).
- **Monotonicity Invariant:** Within every `(game_pk, sp_mlbam, inning)`, predicted survival probabilities are enforced to be non-increasing in strike $S$.

## 2. Temporal Split & Data Integrity Invariants
- **Training Split:** Strictly `2026` H1 (`game_date < 2026-07-01`) from `data/raw/mlbmeta/live_pitch_timestamps/season=2026/`. Zero `KXMLBOUTS` market data enters training.
- **Locked OOS Evaluation Split:** `2026` H2 (`game_date >= 2026-07-01`) joined to settled `KXMLBOUTS` markets and minute-level candles (`ts_c` in `[ts_chk, ts_chk + 300]`, plus delayed `q60` quote in `[ts_chk + 60, ts_chk + 360]`).
- **Settlement Sanity Check:** Computed `final_outs >= strike` must match Kalshi settled `y_out` on `>= 99%` of matched `(game_date, sp_name, strike)` pairs; ambiguous pitcher-day name collisions are dropped identically to `R/live_kprop_research.R`.

## 3. Execution Guardrails, Pre-Registered Primary Rule & Promotion Gate
- **Model Selection (Zero H2 Leakage):** Candidate models (`M2_Hook_Hurdle_Discrete` vs `M3_Hook_Spline_GAM`) are selected strictly on **H1 5-fold date-grouped CV Log-Loss** before evaluating locked `2026` H2.
- **Pre-Registered Primary Execution Rule:** **`T5_all`** (`spread <= 6¢`, `edge >= 5¢`, symmetric two-sided taker, because `KXMLBOUTS` has a balanced `49.9%` YES settlement base rate). `T5_no_only`, `T5_yes_only`, and `T6_all` are reported strictly as secondary diagnostics.
- **Fee:** Exact Kalshi `0.5x` quadratic taker fee (`mlbr::kalshi_taker_fee(..., multiplier = 0.5, round_up = TRUE)`, `ADR-023`).
- **Sizing:** Strict `t = 0` fractional Kelly (`0.02x`), `0.50%` per-checkpoint bankroll cap, `25%` causal intraday daily-risk cap, `Q_max = 25` live depth cap (`ADR-090`).
- **Slippage & Two-Stage Latency (`ADR-086` / `ADR-090`):** `+1¢` and `+2¢` IOC plus a **two-stage `q0 -> q60` execution latency replay** (trigger & size on `q0`, fill against realized `q60` quote + `+1¢` IOC).
- **Inference (`ADR-085`):** Game-clustered block bootstrap 95% CIs (`mlbr::mlbr_boot_metric_delta()`) and payout-normalized game-clustered Shafer test martingales ($Z_g = \text{pnl}_g / \sum \text{contracts}_g \in [-1, 1]$ so $1 \pm \lambda Z_g > 0$ strictly with zero clamping; $\lambda_{\text{pos}} = 0.05$, $\lambda_{\text{kill}} = 0.20$).
- **Promotion Gate:**
  - `PROMOTE_LIVE`: Beats `M0_Market` Log-Loss (game-clustered 95% CI upper bound `< 0`), positive net ROI at `+1¢` IOC & `q60` delay (95% CI lower bound `> 0`), and `shafer_e_val >= 2.0`.
  - `PAPER_TRACK_2027`: Beats `M0_Market` Log-Loss OR positive point-estimate ROI at `+1¢` IOC, but 95% CI crosses `0` or `q60` degrades below break-even.
  - `ABSTAIN` (`w_kxmlbouts = 0`): Fails to beat `M0_Market` Log-Loss and negative net ROI at `+1¢` IOC.
- **ADR-021 Privacy Guard:** Gold Parquet outputs under `data/processed/` contain strictly aggregate model/strategy metrics — zero raw Kalshi contract prices or quotes.
