# MLBR Read-Only Live Paper-Trading Ops Templates

These `systemd` user-unit templates run `R/live_kprop_paper_trader.R` in strictly **read-only `--dry-run` mode** (`ADR-045` / `ADR-048` / `ADR-049`):

- **Zero Auth Keys / Zero Live Orders:** Uses only public read-only MLB StatsAPI and Kalshi public market endpoints (`api.elections.kalshi.com/trade-api/v2/markets`).
- **Privacy Guard (`ADR-021`):** Writes ledgers exclusively to gitignored `data/paper_trading/`.
- **Risk & Depth Guardrails:** `T5`, `NO_Only`, `0.02x` Kelly, `0.50%` per-checkpoint cap, `25%` causal intraday max-daily-risk, `+1c` default slippage with hard `<= 2c` live IOC cap & `<= 60s` latency budget (`ADR-086`), top-of-book `yes_bid_size_fp` / `yes_ask_size_fp` depth capping, and start-clustered Shafer martingale monitoring (`mlbr_clustered_evalue_test()`, `ADR-085`).

## Reproducible Installation & Platform Support (Linux / WSL2 / macOS)

All `systemd` user-unit templates live in this tracked `ops/` directory (including `mlbr-market-archive.{service,timer}`, `mlbr-roster-snapshot.{service,timer}`, `mlbr-daily-ops-digest.{service,timer}`, `mlbr-live-timestamps-ingest.{service,timer}`, `mlbr-live-kprop-settle.{service,timer}`, `mlbr-live-kprop-paper.{service,timer}`, `mlbr-live-outs-paper.{service,timer}`, and `mlbr-live-l1-ticks.service`) so any contributor can reproduce the exact same automation from git.

- **Tier-1 Platform:** Linux (including Windows via **WSL2**). Install and enable timers with automatic checkout-path substitution via:
  ```bash
  bash ops/install_user_timers.sh --offseason   # Weekly roster snapshot + daily ops digest
  bash ops/install_user_timers.sh --inseason    # Adds live timestamps ingest, settle, and paper trader
  bash ops/install_user_timers.sh --dry-run     # Preview without modifying ~/.config/systemd/user/
  ```
- **Best-Effort Analytics Platform:** macOS (and native Windows R/Python) can run all R/Python analytics, DuckDB queries, and CLI scripts directly by setting `MLBR_LAKE_ROOT`; replace `systemd` timers with `launchd` or `cron` invoking the exact same `Rscript`/`python3` commands.

## Optional Manual Installation on `cbwdellr720` (User Service)

```bash
mkdir -p ~/.config/systemd/user
cp ops/mlbr-live-kprop-paper.service ~/.config/systemd/user/
cp ops/mlbr-live-kprop-paper.timer   ~/.config/systemd/user/
systemctl --user daemon-reload
systemctl --user enable --now mlbr-live-kprop-paper.timer
systemctl --user list-timers mlbr-live-kprop-paper.timer
```


## Daily EOD Settlement Timer (Read-Only)

`ops/mlbr-live-kprop-settle.service` & `.timer` run `R/settle_live_paper_ledger.R` daily at `09:00 UTC` (`5:00 AM EDT`) to settle completed `Final` games in both `data/paper_trading/live_kprop_paper_ledger_*.parquet` (`KXMLBKS` -> `live_kprop_daily_settlement.parquet`) and `data/paper_trading/live_outs_paper_ledger_*.parquet` (`KXMLBOUTS` -> `live_outs_daily_settlement.parquet`), recording `settled_contracts` for payout-normalized `ADR-085`/`ADR-102` Shafer martingales.

## Live `KXMLBOUTS` Read-Only Paper-Trading Daemon (`EXP-103` / `ADR-102`)

`ops/mlbr-live-outs-paper.service` & `.timer` run `R/live_outs_paper_trader.R` (`M3_Hook_Spline_GAM`, `PAPER_TRACK_2027`, strictly `--dry-run`, `T5_all`, `Q_max = 25`, `<= 2c` IOC, `ADR-021` symlink-aware `data/paper_trading/` confinement) daily at `16:30 UTC`. Included automatically in `bash ops/install_user_timers.sh --inseason`.

```bash
cp ops/mlbr-live-kprop-settle.service ~/.config/systemd/user/
cp ops/mlbr-live-kprop-settle.timer   ~/.config/systemd/user/
systemctl --user daemon-reload
systemctl --user enable --now mlbr-live-kprop-settle.timer
```

## Daily Pitch-Telemetry & Schedule Snapshot Ingest (Read-Only, required by paper trader)

`ops/mlbr-live-timestamps-ingest.service` & `.timer` run `R/ingest/ingest_live_timestamps_daily.R` daily at `09:30 UTC`. It appends finished regular-season and postseason games from the last 3 days to `data/raw/mlbmeta/live_pitch_timestamps/season=<season>/`, which the paper daemon trains on (the daemon refuses to start if none of the previous day's completed games are in the lake). Games already in the lake are skipped; the unit fails if any game cannot be downloaded. The same unit then runs `R/ingest/snapshot_schedule_daily.R`, which stores a dated copy of this season's schedule at `data/raw/mlbmeta/schedule_snapshots/season=<season>/snapshot_date=<date>.parquet` (append-only, keeping static `schedule-<season>.parquet` untouched for historical replay). The paper daemon reads the newest snapshot so postponed-then-played and rescheduled games have the right status and date.

```bash
cp ops/mlbr-live-timestamps-ingest.service ~/.config/systemd/user/
cp ops/mlbr-live-timestamps-ingest.timer   ~/.config/systemd/user/
systemctl --user daemon-reload
systemctl --user enable --now mlbr-live-timestamps-ingest.timer
```

Backfill a range by hand with `--end-date YYYY-MM-DD --days N` (add `--dry-run` to only count games).

## Quarto Site Deployment (`make deploy-site`, `ADR-088`)

Rendered `site/docs/` is **not tracked** on `main` (gitignored build output). The Quarto site has `63` pages with executable R chunks that read the local data lake, so it is rendered on `cbwdellr720` and published to the `gh-pages` branch:

```bash
make render                       # quarto render site/ -> site/docs/
make deploy-site                  # render + commit & push site/docs/ to gh-pages
make deploy-site DEPLOY_DRY_RUN=1 # render + stage a gh-pages commit without pushing
make deploy-site SKIP_RENDER=1    # push an existing site/docs/ render
```

One-time owner action in GitHub: **Settings → Pages → Source = Deploy from a branch → `gh-pages` / `/ (root)`**. The old tracked-`site/docs` `.github/workflows/pages.yml` workflow was removed. `ops/deploy_site_gh_pages.sh` adds `.nojekyll`, preserves `CNAME`, and refuses to deploy if `site/docs/` is ever tracked again.

In a feature worktree (`data/` is not checked out), run deploy from the canonical root `/mnt/storage/Rprojects/mlbr` or link the shared lake first: `ln -s /mnt/storage/Rprojects/mlbr/data data` (remove the symlink before committing).


## 2027 Live Depth Guardrail (`ADR-090`)
- `R/live_kprop_paper_trader.R` defaults `--max-contracts` to `25` in `--mode live` and hard-blocks `> 50` contracts (`ADR-090 LIVE DEPTH GUARDRAIL VIOLATION`), preventing book-walking slippage past the `ADR-086` `2¢` IOC boundary.


## 2027 Spring Training Sub-Second L1 Tick & Pitch-End Logger (`EXP-092`)
- `R/ingest/log_live_l1_ticks.py` (with template `ops/mlbr-live-l1-ticks.service`) polls public read-only Kalshi L1 top-of-book (`yes_bid`/`yes_ask`/`yes_bid_size_fp`/`yes_ask_size_fp`) and live MLB StatsAPI pitch-end timestamps at `1.0s` cadence (hard rate-limit floor `>= 0.5s`), logging NTP sync status, HTTP `Date` clock skew, and per-pitch empirical feed lag (`first_seen_ts - pitch_end_ts`) to gitignored `data/raw/markets_history/kalshi/live_l1_ticks/` (`ADR-001` ZSTD Parquet, `ADR-021` path-guarded).
- Smoke-test without writing files:
  ```bash
  python3 R/ingest/log_live_l1_ticks.py --series KXMLBKS,KXMLBHIT,KXMLBHR,KXMLBF5TOTAL,KXMLBGAME --max-ticks 2 --dry-run
  ```

## Unified Daily Ops Health & Multi-Venue Digest (`EXP-101` / `CLO-370`)
- `R/daily_ops_digest.R` (templates `ops/mlbr-daily-ops-digest.service` & `.timer`, `09:45 UTC` daily) summarizes:
  1. Paper-trader settlement PnL, drawdowns (`cur_dd`, `cur_5d_dd`, `max_dd`, `worst_5d_dd`), and `ADR-085` anytime-valid Shafer martingale `E`-values (`shafer_kill_e >= 20` halt check).
  2. Live L1 tick logger Parquet freshness, inter-poll gap/drop rate, NTP sync rate, and MLB pitch feed lag (`EXP-092`).
  3. Bronze 40-man roster & schedule snapshot freshness (`EXP-100`).
  4. Live multi-venue aggregate spreads across all 5 Kalshi series, Polymarket Gamma/CLOB, and Pinnacle/The Odds API (`${ODDS_API_KEY}` optional; redacted in all error telemetry).
- Strictly `ADR-021` path-guarded (with symlink ancestor resolution): JSON/Markdown exports may only write inside gitignored `data/paper_trading/`.
- Weekly Bronze 40-man roster snapshot templates (`ops/mlbr-roster-snapshot.service` & `.timer`) run Mondays at `09:35 UTC` (10 minutes before the daily digest) through Opening Day `2027`.
- Manual rehearsal run:
  ```bash
  Rscript R/daily_ops_digest.R \
    --out-json data/paper_trading/daily_ops_digest_latest.json \
    --out-md   data/paper_trading/daily_ops_digest_latest.md
  ```
