# Spec 25: 2026 Real-Price Market Benchmark (Game Winner & Starter Strikeouts)

- **Status:** COMPLETE — `REJECTED` for paper trading (one-shot final test run 2026-12-03; logged in `experiments/registry.json` & `ADR-023`).
- **Experiment:** `EXP-025-REAL-PRICE-KALSHI-BENCHMARK-2026`
- **Architecture Tier:** Level 5
- **Upstream:** `EXP-014` (game moneyline), `EXP-016`/`EXP-020`/`EXP-022` (starter strikeouts)
- **Replaces:** the model-derived price stand-ins in `EXP-010` and `EXP-020`

## 1. Objective

Answer one question per market: **does the frozen model carry information that the pre-game
Kalshi price does not?** Profit simulation is secondary to that question.

## 2. Inputs

Bronze market history (ADR-021): `data/raw/markets_history/kalshi/{kalshi_market,kalshi_candle}/`.

| Series | Contract | Frozen model (fit on 2024 rows only) |
|:---|:---|:---|
| `KXMLBGAME` | team wins the game (one contract per team) | `p_m6_ml` from `models/14` (`fit_ml`, binomial GLM); away = `1 - p_m6_ml` |
| `KXMLBKS` | starter records at least `N` strikeouts (`floor_strike = N - 0.5`) | `P(SO >= N)` from `models/20` variant `M6_DynWorkload_H180_BFInf` (NegBin) |

`M6_DynWorkload_H180_BFInf` is the variant with the lowest 2024 training NLL in
`dynamic_workload_kprop_ablation_2025.parquet`, and the one the registry metrics describe.
`ADR-016` and Study 20 described the `bf_gs_h60` variant instead; both were corrected on
2026-11-27 to match the saved results. The 180-day half-life sits on the edge of the tested range.

The post-IL multipliers (`EXP-022`) are excluded from the primary test and may be reported as a
secondary variant. Inputs that come from other fitted models (`p_m3`, `p_m4`) use the same code and
fit windows as their registered experiments. No coefficient is refit on 2025 or 2026 outcomes. The
scripts do not save model objects, so refitting on the identical 2024 rows must first reproduce the
saved 2025 metrics.

### 2.1 Entry price rule (leakage guard)

- First pitch `t0` comes from `v_mlbmeta_schedule`, reduced to **one row per `game_pk`**: drop
  `Postponed` rows, keep the earliest start actually played, and treat suspended or resumed games
  (`resumed_from`) as starting at the original first pitch. The 2026 schedule has 29 duplicated
  (date, teams, game number) keys, so the market-to-game join must be asserted unique.
- Cross-check `t0` against the Eastern start time encoded in the market ticker and list every
  disagreement over 15 minutes. The earlier of the two is used for the cutoff.
- Matching (`match_kalshi_events()`): away club, home club and Eastern date. Without a `G1`/`G2`
  suffix a game that was never postponed is preferred over a same-day makeup, then the nearest
  start. Postponed originals match their game and keep the earlier ticker time as the cutoff.
- When two events for one game and series both settle `yes`/`no` (re-listed after a schedule
  change), only the one whose ticker time is nearest the first pitch is used.
- A market that closed at or before its cutoff is excluded. Events with no game on their ticker
  date in the schedule (games moved to another day) are excluded.
- **Do not use `occurrence_datetime` or `close_time` as `t0`.** In the July 2026 rows sampled,
  `occurrence_datetime` was 3 hours after the start time encoded in the ticker.
- The entry quote is the last 1-minute candle with `ts <= t0 - 30 min`, no older than 30 minutes
  before that cutoff. Markets without such a candle are excluded and counted, by window.
- Market probability `q` = midpoint of the bid and ask closes. Buying pays the ask.
- The scoring universe is every market with an entry quote. A pitcher is never selected by who
  actually started the game.

```sql
-- Entry quote per market; :first_pitch is a table (ticker, cutoff_epoch)
SELECT c.ticker,
       arg_max(CAST(coalesce(nullif(c.yes_bid_close_dollars, ''), c.yes_bid_close) AS DOUBLE),
               CAST(c.ts AS BIGINT)) AS bid,
       arg_max(CAST(coalesce(nullif(c.yes_ask_close_dollars, ''), c.yes_ask_close) AS DOUBLE),
               CAST(c.ts AS BIGINT)) AS ask,
       max(CAST(c.ts AS BIGINT)) AS quote_ts
FROM read_parquet('data/raw/markets_history/kalshi/kalshi_candle/series=KXMLBKS/*.parquet') c
JOIN first_pitch f
  ON f.ticker = c.ticker
 AND CAST(c.ts AS BIGINT) BETWEEN f.cutoff_epoch - 1800 AND f.cutoff_epoch
GROUP BY c.ticker
```

Column coverage in the exported bars (`KXMLBGAME`, `KXMLBKS`): before August 2026 only the
unsuffixed quote columns are filled (already in dollars), August is mixed, and from September only
the `_dollars` columns are filled. **Volume and open interest are empty before August** because the
collector read the wrong field names from the historical endpoint. The collector is fixed
(`mlb-baseball` PR #407); until the candles are downloaded again and re-exported, liquidity filters
and buckets use the bid-ask spread.

### 2.2 2026 model inputs

The `EXP-014`/`EXP-016` pipelines read Retrosheet, which ends at 2025 in this lake. 2026 starters,
lineups and game context must be derived from Statcast and MLB metadata.

**Reconciliation gate:** build the same derived inputs for 2025 and compare them with the
Retrosheet-based Gold tables before any 2026 row is scored. Report match rates; investigate any
starter or lineup mismatch above 0.5% of games.

Every feature must be knowable at `t0 - 30 min`. Lineups, umpire assignment and observed weather
need an explicit availability check; where it fails, use the prior or forecast-free variant.

## 3. Targets and Loss

- Target: settled `result`. Log-Loss and Brier use `yes`/`no` rows only. In 2025–2026, 1,076
  `KXMLBKS` and 22 `KXMLBGAME` markets settled `scalar` (an in-between value, for example a
  scratched pitcher); they are excluded from scoring, counted, and **kept in the profit
  simulation**.
- Metrics: Log-Loss and Brier (Brier, 1950) on identical rows.
- Information test. Fit both on the development window only:

$$\text{(A)}\quad \text{logit}\,P(y=1) = \alpha + \beta_{mkt}\,\text{logit}(q)$$

$$\text{(B)}\quad \text{logit}\,P(y=1) = \alpha + \beta_{mkt}\,\text{logit}(q) + \beta_{mod}\,\text{logit}(p)$$

  The model adds information only if **(B) beats (A)** on the test window. Comparing (B) with raw
  `q` is not enough, because recalibrating the market alone can pass it. Raw `q` is still reported.
- Uncertainty: 95% bootstrap intervals on the difference, resampling **game dates**, because
  contracts within a game and a day are correlated.

## 4. Validation Strategy

| Window | Dates (2026) | Use |
|:---|:---|:---|
| Fit | 2024 | frozen model coefficients |
| Development | Mar 25 – Jun 30 | models (A) and (B), edge threshold, liquidity rule, bug fixes |
| Final test | Jul 1 – end of postseason | run once, after development choices are committed to git |

Any change made after the final test is seen counts as a new experiment, and that window is no
longer a clean test for it.

## 5. Baselines

1. Raw market midpoint `q`.
2. Recalibrated market, model (A). This is the bar to beat.
3. Constant base rate per series and strike.
4. The registered model without in-season updates.

## 6. Profit Simulation

- YES edge: `p - yes_ask - fee`. NO edge: `(1 - p) - no_ask - fee`, where `no_ask = 1 - yes_bid`.
  Trade only above the development-window threshold.
- **One position per game** for `KXMLBGAME` (home YES and away NO are the same bet: take the
  cheaper route) and **one position per pitcher-game** for `KXMLBKS` (the largest edge).
- Every triggered trade counts, settling at `settlement_value_dollars`, including `scalar`
  results and postponed games.
- Fees: `kalshi_series` lists `quadratic_with_maker_fees` (`KXMLBGAME`) and `quadratic`
  (`KXMLBKS`), both with `fee_multiplier = 0.5`. Confirmed against Kalshi's published fee schedule:
  taker fee is `M * 0.07 * C * P * (1 - P)` (rounded up to the nearest cent), implemented and
  unit-tested in `mlbr::kalshi_taker_fee()` (`0.035 * P * (1 - P)` per contract for `M = 0.5`).
- Flat 1-unit stakes first; fractional Kelly only if flat staking is positive.
- Report trade count, ROI with a date-bootstrap interval, and results by bid-ask spread bucket.

## 7. Acceptance

A market is `VALIDATED` for paper trading only if, on the final test window, (B) beats (A) on
Log-Loss **and** flat-stake ROI after fees is positive, each with a 95% interval excluding zero.
Otherwise the result is logged in `experiments/registry.json` as `REJECTED`.

## 8. Implementation Blueprint

- A pre-scoring gate runs first and must pass: unique market-to-game join, every cutoff before
  first pitch, quote and volume coverage by month, exclusion counts by window and reason, and the
  2025 reconciliation of derived inputs.
- `models/25_market_benchmark_2026.R` with `--smoke` and `--full`.
- Gold outputs in `data/processed/` (contain market prices: local only).
- Study 25 plus Lab 25 (1:1 parity), published figures limited to aggregates.

### 8.1 Gate results, part 1 (`models/25_market_benchmark_gate.R`, 2026-11-27)

Passed: one entry quote per market; every cutoff before the scheduled first pitch; every quote
inside its 30-minute window; at most one settled event per game and series; all 4,934 settled
game-winner results agree with final scores. No model was scored and no price was compared with an
outcome.

| Series | Window | Included `yes`/`no` | Included `scalar` | Excluded |
|:---|:---|---:|---:|---:|
| `KXMLBGAME` | development | 2,561 | 0 | 1 |
| `KXMLBGAME` | test | 2,360 | 14 | 30 |
| `KXMLBKS` | development | 15,672 | 196 | 2,260 |
| `KXMLBKS` | test | 15,394 | 162 | 995 |

Rows are markets (two per game for `KXMLBGAME`). Most exclusions are strikeout strikes with no
quote in the window. Start times come from the MLB schedule, which lists the second game of a
traditional doubleheader earlier than it starts; that only moves the cutoff earlier. Part 2 (the
2025 reconciliation of derived inputs) is not done.

**Actual first-pitch check (2026-11-27).** `R/ingest/fetch_first_pitch.py 2026` saved the MLB
Stats API first-pitch time for all 2,469 played games. Every included market's cutoff precedes
the actual first pitch (closest: 29 minutes). 312 included markets (112 settled yes/no) were
entered over 12 hours before their game was played (postponements). **Proposed, pending owner
approval:** exclude them, because the realized starter and lineup may not have been known at the
cutoff.

### 8.2 Gate results, part 2 (`models/25_reconcile_inputs_2025.R`, 2026-11-27)

All 4,859 games of 2025 map to a `game_pk`. Starter, catcher, batters faced and strikeouts match
the Retrosheet inputs on all 4,859 starts; 6 of 43,740 lineup slots differ (spec threshold 0.5%:
passed). Park ids from a 2024 venue mapping differ only for the 165 games at four venues absent in
2024. Still to build for 2026: bullpen fatigue, venue-to-park mapping, plate umpire (source:
`raw.mlb_umpire`), and the feature tables.

**Defect found (ADR-022):** `models/15` and `models/17` ordered `EVENT_ID` as text, so some
"starting" lineups held later substitutes. The code is fixed; **saved results of EXP-015 to
EXP-020 still come from the old code.** Proposed, pending owner approval: re-publish them and fit
the frozen 2026 models on the corrected 2024 rows.

### 8.3 Phase 2 results: 2025 reproduction & 2026 pre-game inputs (`models/25_build_2026_inputs.R`, 2026-12-03)

Passed with zero peeking at 2026 Kalshi prices or 2026 outcomes:
- **Frozen `models/14` `fit_ml` (2024 fit):** exact 2025 reproduction (`Brier = 0.244353`, `max |p diff| = 0.00e+00`).
- **Frozen `models/20` `M6_DynWorkload_H180_BFInf` (2024 fit):** exact 2025 reproduction (`theta = 89.252`, `NLL = 2.22522`, `RMSE = 2.2879`, `Over 5.5 K AUC = 0.68545`).
- **2025 bullpen fatigue reconciliation (`mlbr::statcast_bullpen_fatigue()`):** `4,860` team-games, `100.000%` exact 3-day pitch match, `max |adj diff| = 0.00000`.
- **2026 umpires (`data/raw/mlbmeta/umpires-2026.parquet`):** `2,469/2,469` (`100.00%`) played 2026 games matched; `80.7%` mapped to pre-test `2015–2023` Retrosheet K-factors (rookie/post-2022 umpires shrink to `0.0`).
- **2026 pre-game model predictions saved (zero market prices):** `2,469` games (`data/processed/market_benchmark_game_preds_2026.parquet`) and `4,938` starts (`data/processed/market_benchmark_kprop_preds_2026.parquet`, with both `mu_so` and `mu_so_no_ump`).

### 8.4 One-shot Final Test results (`models/25_market_benchmark_2026.R --unlock-final-test`, 2026-12-03)

Frozen at commit `e43b1b8` after Development Window (`Mar 25 – Jun 30`, `98` dates) verification, then executed **once** on the locked Final Test Window (`Jul 1 – postseason`):
- **`KXMLBGAME` (`n = 2,342` `yes/no`, `105` dates):** Raw Kalshi `q` LL `0.67174` vs. frozen `p_m6_ml` `0.68087`; Model `(B)` `0.67446` vs. `(A)` `0.67388` (`dLL = +0.00058`, `95% CI [-0.00081, +0.00189]`); flat ROI at dev-locked `edge > 4c` = `-3.63%` (`470` trades, `[-14.29%, +7.87%]`).
- **`KXMLBKS` (`n = 15,326` `yes/no` + `56` scalars, `107` dates):** Raw Kalshi `q` LL `0.48296` vs. frozen `M6_DynWorkload_H180_BFInf` `0.50876`; Model `(B)` `0.48346` vs. `(A)` `0.48312` (`dLL = +0.00034`, `[-0.00011, +0.00075]`; `no_ump`: `+0.00047`); flat ROI at dev-locked `edge > 6c` = `-0.95%` (`1,267` trades, `[-6.67%, +4.51%]`).
- **Acceptance verdict (§7):** **`REJECTED`** for paper trading on both markets (logged in `experiments/registry.json` and `ADR-023`).

## 9. Constraints

Market prices are `local_research` only (ADR-021). Do not publish raw or row-level prices.
