# Spec 100: Live `2026–2027` Offseason 40-Man Roster & Transactions Refresh + `PECOTA-Bio v4` Rescore (`EXP-100`)

- **Linear Issue:** `CLO-369` (Project `P-CLO-6`)
- **Goal Prompt:** [`docs/goals/exp100_live_2027_roster_refresh.md`](../docs/goals/exp100_live_2027_roster_refresh.md)
- **Status:** In Progress (Q-CRISP Study 96 / Lab 96)

---

## 1. Motivation & Literature Grounding (`/srv/kb`)

`EXP-089` and `EXP-098` projected `2027` team wins and 12-team playoff probabilities using end-of-`2026` team assignments. Between `2026-11-01` and `2027-01-02`, MLB clubs executed `1,073` winter transactions shifting `121` projected major-league contributors onto new 40-man rosters while `468` additional players remain unsigned free agents or off 40-man rosters.

Key literature anchors from `/srv/kb`:
- **[Allen 2025, `7700880953cdf21d`]** (*Assessing win strength in MLB win prediction models*): Pythagorean run-to-win mapping $\text{Win\%} = \frac{\text{RS}^2}{\text{RS}^2 + \text{RA}^2}$, supporting linear marginal run-to-win conversion ($\approx 10$ runs/win around `.500`).
- **[Susmann 2026, `df5b5b584c1bba2d`]** (*The Counterfactual Combine: A Causal Framework for Player Evaluation*): Counterfactual valuation under roster reassignment $A^*$, motivating explicit separation of verified reassignments (`MOVED`) from unresolved counterfactuals (`FREE_AGENT_OR_NON40`).
- **[Glickman 2026, `150fc4f033668a52`]** (*Regularization in Paired Comparison Models via Pseudo-Games and Phantom Players*): Regularization and phantom/replacement-level anchors prevent unplayed/unassigned slots from distorting league-wide win totals.
- **[Gu 2026, `6b0c660ba853b306`]** (*When do prophets profit in prediction markets?*): Bregman profit decomposition $\mathbf{s}_G(\mathbf{p}, \mathbf{q}) \cdot (\mathbf{p}^* - \mathbf{q}) = [S(\mathbf{p}; \mathbf{p}^*) - S(\mathbf{q}; \mathbf{p}^*)] + D_G(\mathbf{q}, \mathbf{p})$ governing whether roster-updated probabilities clear Polymarket CLOB spread + carry friction.

---

## 2. Data & Mathematical Contract

### 2.1 Inputs
- **Live Bronze 40-Man Roster Snapshot:** `latest_roster_snapshot(lake, 2027L)` (`data/raw/mlbmeta/roster_snapshots/season=2027/snapshot_date=2027-01-02.parquet`, `1,192` players across `30` MLB teams).
- **Live Bronze Transactions Snapshot:** `latest_transactions_snapshot(lake, 2027L)` (`1,073` transactions `2026-11-01`..`2027-01-02`).
- **Player Projections:** `data/processed/exp089_pecota_bio_v3_2027_players.parquet` (`1,530` players: `662` batters, `868` pitchers).
- **Baseline `2027` Team Bracket:** `data/processed/exp098_2027_teams_bracket_v4.parquet` (`30` MLB teams).
- **Live Polymarket `2027` CLOB Books:** Keyless Gamma + CLOB L1 books via `R/ingest/venue_adapters.R`.

### 2.2 Player WAR-Equivalent Run Value (Audited B1/B2/M1/M3)
- **Position-Player Pitching Hygiene (`M1`):** Exclude blowout position-player pitching rows (`role == "Pitcher" & volume_prev < 40` when a `Batter` row exists for the same `player_id`) and count team arrivals/departures by `n_distinct(player_id)`.
- **Role-Tiered Regressed Playing Time (`B2`, `M3`):**
  - Batters: if $\text{PA}_{2026} < 50$, keep $\text{PA}_{\text{proj}} = \text{PA}_{2026}$ (no upward regression of cup-of-coffee non-40 rows); otherwise $\text{PA}_{\text{proj}} = \min(0.70 \cdot \text{PA}_{2026} + 0.30 \cdot 250, 680)$.
  - Pitchers: if $\text{BF}_{2026} \ge 350$ (starters), $\text{BF}_{\text{proj}} = \min(0.75 \cdot \text{BF}_{2026} + 0.25 \cdot 550, 820)$; if $40 \le \text{BF}_{2026} < 350$ (relievers), $\text{BF}_{\text{proj}} = 0.70 \cdot \text{BF}_{2026} + 0.30 \cdot 180$; if $\text{BF}_{2026} < 40$, $\text{BF}_{\text{proj}} = \text{BF}_{2026}$. $\text{IP}_{\text{proj}} = \text{BF}_{\text{proj}} / 4.25$.
- **Batter Projected WAR (`B1`):**
  - Convert per-AB `ISO` (`v3_stat`) to per-PA (`iso_pa = iso_r * (1 - bb_r)`), adjust for triples share (`f_3b = 0.085`), and subtract `1.0 * non_hr_xbh` from total non-HR hits (`bip_r * 0.292`) so non-HR XBH are never double-counted (`woba_lg ~ 0.320`, `woba_repl = woba_lg - 20 * 1.15 / 600 ~ 0.282`):
    $$\text{WAR}_{\text{bat}} = \max\!\left(\frac{(\text{wOBA}_{\text{proj}} - \text{wOBA}_{\text{repl}})}{1.15} \cdot \frac{\text{PA}_{\text{proj}}}{10.0},\; -0.5\right)$$
- **Pitcher Projected WAR (`B2`):**
  - Calibrated replacement FIP: $\text{FIP}_{\text{repl}} = \text{FIP}_{\text{lg}} + 1.25$ for starters ($\text{BF}_{2026} \ge 350$) and $+0.90$ for relievers:
    $$\text{WAR}_{\text{pit}} = \max\!\left(\frac{(\text{FIP}_{\text{repl}} - \text{FIP}_{\text{proj}}) \cdot \text{IP}_{\text{proj}}}{9.0 \cdot 10.0},\; -0.5\right)$$
- **CRN Playoff Bracket Note (`m1`):** Postseason `sim_series()` uses preseason `p_vec = mean_w_vec / 162` to maintain exact 41-draw CRN parity with `EXP-098` (`ADR-098`).

### 2.3 Two Strictly Zero-Sum Offseason Scenarios
1. **`S_Moves_Only` (Primary Conservative):** Only verified `MOVED` 40-man players (`team_live != team_prev`) transfer `+war_proj` to `team_live` and `-war_proj` from `team_prev`. Exact invariant: $\left|\sum_{t=1}^{30} \Delta W_t^{\text{moves}}\right| < 10^{-9}$.
2. **`S_Live_40Man_Repl` (Sensitivity Bound):** Both `MOVED` transfers and `FREE_AGENT_OR_NON40` departures backfilled at `0.0` WAR, then league-centered so $\sum_{t=1}^{30} \Delta W_t^{\text{full40}} = 0$. The difference $\text{FA\_Exposure}_t = \Delta W_t^{\text{full40}} - \Delta W_t^{\text{moves}}$ measures each club's net exposure to unsigned winter free agents.

---

## 3. Validation Gates & Guardrails
- **Gate 1 (Roster Invariants):** Exact `30/30` team match, zero-sum `abs(sum(delta_wins_moves)) < 1e-9` and `abs(sum(delta_wins_full40)) < 1e-9`, no `NA` win projections.
- **Gate 2 (CRN `10,000`-Season Bracket):** Common Random Numbers (`SEED_MAIN + 2027L`) with `ADR-098` preseason true-talent SD (`~8.5 W`) across `Baseline_EXP098`, `S_Moves_Only`, and `S_Live_40Man_Repl`.
- **Gate 3 (Live Polymarket CLOB Re-Audit):** Strict active two-sided CLOB books (`bid_depth_usd > 0`, `ask_depth_usd > 0`), `PV_1 = 1/(1 + CARRY_10M)` carry discounting, exact $H_0: \beta = 1$ FLB test, simplex-normalized KL, and `ADR-021`-clean non-invertible Gold Parquet export.
