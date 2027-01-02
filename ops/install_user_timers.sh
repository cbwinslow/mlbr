#!/usr/bin/env bash
# ==============================================================================
# Reproducible User-Systemd Timer Installer (Linux / WSL2)
# ==============================================================================
# Installs tracked templates from ops/*.service and ops/*.timer into
# ~/.config/systemd/user/, substituting MLBR_LAKE_ROOT with the current repo
# checkout path so any Linux/WSL2 machine reproduces the exact same schedule.
#
# Usage:
#   bash ops/install_user_timers.sh --offseason   # Roster + Daily Ops Digest
#   bash ops/install_user_timers.sh --inseason    # Adds Paper Trader, Settle, Ingest
#   bash ops/install_user_timers.sh --dry-run     # Print actions without modifying systemd
# ==============================================================================
set -euo pipefail

REPO_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
SYSTEMD_DIR="${XDG_CONFIG_HOME:-$HOME/.config}/systemd/user"
MODE="offseason"
DRY_RUN=0

for arg in "$@"; do
  case "$arg" in
    --offseason) MODE="offseason" ;;
    --inseason)  MODE="inseason" ;;
    --dry-run)   DRY_RUN=1 ;;
    -h|--help)
      echo "Usage: bash ops/install_user_timers.sh [--offseason|--inseason] [--dry-run]"
      exit 0
      ;;
    *)
      echo "Unknown argument: $arg" >&2
      exit 1
      ;;
  esac
done

UNITS=(
  "mlbr-roster-snapshot"
  "mlbr-daily-ops-digest"
  "mlbr-market-archive"
)
if [[ "$MODE" == "inseason" ]]; then
  UNITS+=(
    "mlbr-live-timestamps-ingest"
    "mlbr-live-kprop-settle"
    "mlbr-live-kprop-paper"
    "mlbr-live-outs-paper"
  )
fi

if [[ "$DRY_RUN" -eq 0 ]]; then
  mkdir -p "$SYSTEMD_DIR"
fi

# Escape &, |, and \ for safe sed replacement
ESCAPED_ROOT="$(printf '%s' "$REPO_ROOT" | sed -e 's/[\\&|]/\\&/g')"

# Install OnFailure alert notifier template service (no timer)
NOTIFY_SRC="$REPO_ROOT/ops/mlbr-notify-failure@.service"
NOTIFY_DST="$SYSTEMD_DIR/mlbr-notify-failure@.service"
if [[ ! -f "$NOTIFY_SRC" ]]; then
  echo "ERROR: Missing tracked template $NOTIFY_SRC" >&2
  exit 1
fi
if [[ "$DRY_RUN" -eq 1 ]]; then
  echo "[dry-run] install $NOTIFY_SRC -> $NOTIFY_DST (root=$REPO_ROOT)"
else
  tmp_dst="$(mktemp "${NOTIFY_DST}.tmp.XXXXXX")"
  sed "s|/mnt/storage/Rprojects/mlbr|${ESCAPED_ROOT}|g" "$NOTIFY_SRC" > "$tmp_dst"
  mv -f "$tmp_dst" "$NOTIFY_DST"
  echo "[installed] $NOTIFY_DST"
fi

for unit in "${UNITS[@]}"; do
  for ext in service timer; do
    src="$REPO_ROOT/ops/${unit}.${ext}"
    dst="$SYSTEMD_DIR/${unit}.${ext}"
    if [[ ! -f "$src" ]]; then
      echo "ERROR: Missing tracked template $src" >&2
      exit 1
    fi
    if [[ "$DRY_RUN" -eq 1 ]]; then
      echo "[dry-run] install $src -> $dst (root=$REPO_ROOT)"
    else
      tmp_dst="$(mktemp "${dst}.tmp.XXXXXX")"
      sed "s|/mnt/storage/Rprojects/mlbr|${ESCAPED_ROOT}|g" "$src" > "$tmp_dst"
      mv -f "$tmp_dst" "$dst"
      echo "[installed] $dst"
    fi
  done
done

if [[ "$DRY_RUN" -eq 0 ]]; then
  systemctl --user daemon-reload
  for unit in "${UNITS[@]}"; do
    systemctl --user enable --now "${unit}.timer"
    echo "[enabled] ${unit}.timer"
  done
  systemctl --user list-timers --all | grep -E "NEXT|mlbr-" || true
fi
