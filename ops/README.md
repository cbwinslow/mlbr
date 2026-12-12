# MLBR Read-Only Live Paper-Trading Ops Templates

These `systemd` user-unit templates run `R/live_kprop_paper_trader.R` in strictly **read-only `--dry-run` mode** (`ADR-045` / `ADR-048` / `ADR-049`):

- **Zero Auth Keys / Zero Live Orders:** Uses only public read-only MLB StatsAPI and Kalshi public market endpoints (`api.elections.kalshi.com/trade-api/v2/markets`).
- **Privacy Guard (`ADR-021`):** Writes ledgers exclusively to gitignored `data/paper_trading/`.
- **Risk & Depth Guardrails:** `T5`, `NO_Only`, `0.02x` Kelly, `0.50%` per-checkpoint cap, `25%` causal intraday max-daily-risk, `+1c` slippage, and top-of-book `yes_bid_size_fp` / `yes_ask_size_fp` depth capping.

## Optional Installation on `cbwdellr720` (User Service)

```bash
mkdir -p ~/.config/systemd/user
cp ops/mlbr-live-kprop-paper.service ~/.config/systemd/user/
cp ops/mlbr-live-kprop-paper.timer   ~/.config/systemd/user/
systemctl --user daemon-reload
systemctl --user enable --now mlbr-live-kprop-paper.timer
systemctl --user list-timers mlbr-live-kprop-paper.timer
```


## Daily EOD Settlement Timer (Read-Only)

`ops/mlbr-live-kprop-settle.service` & `.timer` run `R/settle_live_paper_ledger.R` daily at `09:00 UTC` (`5:00 AM EDT`) to settle completed `Final` games in `data/paper_trading/live_kprop_paper_ledger_*.parquet` and update `data/paper_trading/live_kprop_daily_settlement.parquet`.

```bash
cp ops/mlbr-live-kprop-settle.service ~/.config/systemd/user/
cp ops/mlbr-live-kprop-settle.timer   ~/.config/systemd/user/
systemctl --user daemon-reload
systemctl --user enable --now mlbr-live-kprop-settle.timer
```

## Daily Pitch Telemetry Ingest (required by the paper trader)

`ops/mlbr-live-pitch-ingest.service` & `.timer` run `R/ingest/ingest_live_pitches_daily.R` daily at `10:00 UTC`: it refreshes the current season's schedule file and ingests pitch telemetry for completed games. The paper daemon refuses to start when none of the previous day's games are in the lake.

```bash
cp ops/mlbr-live-pitch-ingest.service ~/.config/systemd/user/
cp ops/mlbr-live-pitch-ingest.timer   ~/.config/systemd/user/
systemctl --user daemon-reload
systemctl --user enable --now mlbr-live-pitch-ingest.timer
```

## Daily Pitch-Telemetry Ingest (Read-Only)

`ops/mlbr-live-timestamps-ingest.service` & `.timer` run `R/ingest/ingest_live_timestamps_daily.R` daily at `09:30 UTC`. It appends finished regular-season and postseason games from the last 3 days to `data/raw/mlbmeta/live_pitch_timestamps/season=<season>/`, which the paper daemon trains on. Without it a new season has no telemetry. Games already in the lake are skipped; the unit fails if any game cannot be downloaded. The same unit then runs `R/ingest/snapshot_schedule_daily.R`, which stores a dated copy of this season's schedule at `data/raw/mlbmeta/schedule_snapshots/season=<season>/snapshot_date=<date>.parquet` (append-only). The paper daemon reads the newest snapshot instead of the never-refreshed `schedule-<season>.parquet`, so postponed-then-played and rescheduled games have the right status and date.

```bash
cp ops/mlbr-live-timestamps-ingest.service ~/.config/systemd/user/
cp ops/mlbr-live-timestamps-ingest.timer   ~/.config/systemd/user/
systemctl --user daemon-reload
systemctl --user enable --now mlbr-live-timestamps-ingest.timer
```

Backfill a range by hand with `--end-date YYYY-MM-DD --days N` (add `--dry-run` to only count games).
