# Spec 25: 2026 Real-Price Market Benchmark (Game Winner & Starter Strikeouts)

- **Status:** DRAFT. Not approved. No model has been scored against these prices.
- **Experiment (planned):** `EXP-025`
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
`ADR-016` and Study 20 describe the `bf_gs_h60` variant instead; that mismatch must be resolved
in the records. The 180-day half-life sits on the edge of the tested range.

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
- Fees: `raw.kalshi_series` lists `quadratic_with_maker_fees` (game) and `quadratic` (strikeouts),
  multiplier `0.5`. **The formula and its history must be confirmed from Kalshi's published fee
  schedule before any profit figure is reported.**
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

## 9. Constraints

Market prices are `local_research` only (ADR-021). Do not publish raw or row-level prices.
