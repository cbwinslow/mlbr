# Spec 105: Ops Webhook/ntfy Alerting, `systemd` Failure Notifications & `M3` Model Cache (`EXP-105`)

## 1. Purpose & Motivation
With both `KXMLBKS` (`R/live_kprop_paper_trader.R`) and `KXMLBOUTS` (`R/live_outs_paper_trader.R`) operational, `R/daily_ops_digest.R` monitoring both bots, and `python/execution/` ready for Demo Sandbox rehearsals, two operational gaps remain before Spring Training `2027`:
1. **Unattended Failure Visibility:** If a `systemd` timer/service crashes or `daily_ops_digest.R` detects `HALT` (e.g., `ADR-085`/`ADR-102` Shafer kill-switch `E_kill >= 20`) or `WARN` (stale Bronze snapshots, high L1 tick drop rate), no push notification is sent unless the operator manually checks journalctl or `data/paper_trading/daily_ops_digest_latest.md`.
2. **Mid-Slate Restart Latency:** `R/live_outs_paper_trader.R` retrains `M3_Hook_Spline_GAM` (~110s on 21.5k checkpoints) on every startup. Caching the daily trained artifact inside `ADR-021`-confined `data/paper_trading/` reduces mid-slate restarts to `< 2s`.

## 2. Design & Safety Invariants

### 2.1 Reusable Alerting Helper (`R/ops_alert.R`)
- **Opt-In Configuration:** Reads `${MLBR_ALERT_WEBHOOK_URL}` (and optional `${MLBR_ALERT_FORMAT}`: `auto`, `ntfy`, `discord`, `slack`, `generic`). When unset, returns `status = "SKIPPED_NO_WEBHOOK"` with exit `0`.
- **URL Hygiene:** Enforces `https://` for all remote hosts; allows `http://127.0.0.1` / `http://localhost` for local test harnesses only. Rejects whitespace, control characters, and shell metacharacters.
- **Zero Secret Leakage:** Scrubs secrets/tokens/PEM keys from both the alert body and error messages; never logs the full webhook URL (logs only `scheme://host/[REDACTED]`).
- **Transport:** Uses `curl` via `system2()` with argument vector (never concatenating unquoted shell strings) and `--max-time 10 --fail-with-body`, passing payload via a temporary file (`--data-binary @<tmp>`) so arbitrary alert text never touches shell parsing.
- **Digest Integration (`R/daily_ops_digest.R`):**
  - Triggers automatically when `overall_status %in% c("HALT", "WARN")` (or when `--alert-always` is explicitly passed for operator smoke testing).
  - Never fails the digest if alerting is unconfigured or the webhook endpoint is temporarily unreachable (logs scrubbed warning and records `digest$alert_status`).

### 2.2 `systemd` `OnFailure=` Template (`ops/mlbr-notify-failure@.service`)
- Instantiated unit `mlbr-notify-failure@%n.service` invokes `Rscript R/ops_alert.R --severity ERROR --title "MLBR systemd failure: %i" --message "Unit %i failed on host %H"`.
- Wired into `ops/mlbr-daily-ops-digest.service`, `ops/mlbr-roster-snapshot.service`, `ops/mlbr-live-timestamps-ingest.service`, `ops/mlbr-live-kprop-settle.service`, `ops/mlbr-live-kprop-paper.service`, `ops/mlbr-live-outs-paper.service`, and installed automatically by `ops/install_user_timers.sh`.

### 2.3 Daily `M3_Hook_Spline_GAM` Model Cache (`R/live_outs_paper_trader.R`)
- Path: `<out_dir_full>/cache_m3_outs_<YYYY-MM-DD>.rds` (strictly inside `ADR-021`-confined `data/paper_trading/`).
- Fingerprint: `list(live_date = format(d_today, "%Y-%m-%d"), max_game_date = ..., n_rows = nrow(live_ts), model_version = "M3_Hook_Spline_GAM_v1")`.
- On startup: if cache exists and fingerprint matches exactly, reload `fit_obj` + `sp_prior_latest` in `< 1s`; otherwise fit cleanly and write atomically via `tmp + file.rename`.

## 3. Verification Plan
1. `tests/test_ops_alert.R`: URL allowlist/rejection, format auto-detection (`ntfy`/`discord`/`slack`/`generic`), webhook URL redaction, dry-run, mock HTTP POST dispatch, and `daily_ops_digest.R` escalation (`HALT`/`WARN` fires, `OK_OFFSEASON` stays silent).
2. `tests/test_live_outs_paper_trader.R`: `M3` model cache hit, fingerprint invalidation on new rows, and corrupt-cache fallback.
3. Independent read-only adversarial audit (`research` subagent).
4. Full `make verify` + `bash ops/install_user_timers.sh --offseason` verification on `cbwdellr720`.
