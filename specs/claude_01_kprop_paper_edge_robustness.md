# Claude-01: Does the KXMLBKS paper-trading edge survive scrutiny?

Status: pre-registered on 2026-12-08, before any of the runs below. Results are appended at the end.
Owner: Claude. Numbered outside the `NN_` sequence so it cannot collide with Antigravity's studies.
Nothing here changes trading defaults.

## Question

The July 1 to October 28 replay reports about +6.7% ROI (all sides) and +8.2% (NO only).
Is that distinguishable from zero, and does it survive less favourable execution assumptions?

## Tests

1. **Uncertainty.** 95% interval for stake-weighted ROI, bootstrapping whole game dates (10,000 draws, seed 1).
   Also bootstrapping whole pitcher-games.
2. **Near-holdout.** May 1 to June 30, which specs 52 and 53 did not report. Features and model form were
   chosen later in the season, so this is not a clean holdout.
3. **Monthly walk-forward.** Refit at the start of each month, May to October.
4. **Slippage.** 0, 1 (current), 2, 3 and 5 cents.
5. **Fill delay.** First quote at least 60 (current), 120, 300 and 600 seconds after the half-inning ends.
6. **Fees.** Series multiplier 0.5 (current) against 1.0 for games before 2026-08-07. Kalshi's public
   fee-change log shows 0.5 scheduled on that date and does not say what applied earlier.
7. **Correlated orders.** Only the first order per pitcher-game, instead of up to one per inning.
8. **Does the model add information?** Brier score of the model against the market mid on every quote, and a
   logistic fit of the outcome on both log-odds.
9. **Settlement check.** Share of markets where Kalshi's result differs from boxscore strikeouts >= strike.

## Pass criteria

The edge "holds" only if, for the pooled May to October walk-forward, the lower end of the date-clustered
95% interval is above zero at the current settings, at 2 cents slippage, and at a 120 second fill delay.
Otherwise it is reported as unproven.

## Known limits

No order-book depth history, so fill size is assumed. One season. NO-only was chosen after looking at
results, so its figures are optimistic by construction.

## Amendment 1 (after the first run, before the second)

The first run showed that dollar-weighted ROI depends on the compounding path: later months carry more
weight, and test 6 (which restarted the bankroll on Aug 7) rose when fees went up. This is a flaw in the
metric. Every figure is now also computed with each order scaled by that day's starting bankroll. Both
versions are reported, and the verdict is shown under both.

Added, exploratory (chosen after seeing the first run, so weaker evidence):

10. **Blend.** For each month from June, fit `outcome ~ logit(market mid) + logit(model)` on earlier months
    only, then trade the blended probability under unchanged rules.
11. **Postseason and side.** ROI by regular season against postseason, split by YES and NO.

## Results (2026-12-08)

Full table: `models/claude_01_kprop_paper_edge_robustness.csv`. "Bankroll" is the corrected metric from
Amendment 1; "dollars" is the original one.

**Verdict: HOLDS under both metrics.** Lowest interval bound across the three pre-registered settings:
all sides +0.24% (dollars), +2.91% (bankroll); NO only +1.76% (dollars), +3.00% (bankroll).

| May-Oct walk-forward | All sides (bankroll) | NO only (bankroll) |
|---|---|---|
| Current settings | +9.4% [4.5, 14.2] | +9.4% [4.0, 14.6] |
| 3 cents slippage | +5.7% [0.6, 10.8] | +6.4% [0.9, 12.0] |
| 5 cents slippage | +2.1% [-3.3, 7.5] | +3.0% [-2.9, 8.9] |
| 300 s fill delay | +5.1% [0.4, 9.7] | +7.6% [2.5, 12.7] |
| May-Jun only | +12.3% [3.9, 21.5] | +9.8% [0.2, 19.6] |

- **Decline through the season.** All sides by month, May to October: +22.9, +7.3, +15.3, +9.3, +4.1,
  -36.8%. NO only: +18.6, +5.6, +16.0, +8.5, +0.5, +7.5% (October is 32 orders). One season cannot separate
  a market getting sharper from noise or from late-season baseball behaving differently.
- **Postseason** (168 orders) is negative on both sides with intervals about 60 to 100 points wide:
  no conclusion.
- **Model against market.** The mid has the better Brier score (0.1365 against 0.1391; difference interval
  excludes zero). The model still carries weight beside it (0.41 [0.31, 0.51], market 0.66).
- **Blend (exploratory).** NO only, Jun-Oct: +13.7% [7.4, 19.4] on 1,034 orders, against +8.4% [2.9, 13.7]
  on 3,187 for the model alone. A higher rate on a third of the orders, and the difference was not tested.
  Needs a forward test before any default changes.
- **Fees before Aug 7** at 1.0x barely matter (+9.1% against +9.4%).
- **Settlement.** 0 of 24,403 quoted markets disagree with the telemetry strikeout count.

These figures do not remove selection bias: features, thresholds and the NO-only variant were chosen with
2026 data in view, and fill size is assumed.
