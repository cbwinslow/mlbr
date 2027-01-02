"""Venue-agnostic execution contracts, pre-trade risk guardrails, and ADR-021 audit logging.

All prediction-market execution adapters (Kalshi, Polymarket CLOB, Betfair, etc.)
implement `ExecutionAdapter` and pass every `OrderIntent` through `PreTradeRiskGuard`
before signing or submitting any order.
"""

from __future__ import annotations

import abc
import dataclasses
import datetime as dt
import enum
import json
import math
import os
import re
from pathlib import Path
from typing import Any, Dict, List, Optional, Sequence, Tuple


LIVE_TRADING_ARM_ENV = "MLBR_LIVE_TRADING_ARM"
LIVE_TRADING_ARM_PHRASE = "I_UNDERSTAND_LIVE_MONEY"
HARD_CONTRACT_CEILING = 50
ALLOWED_CIRCUIT_STATUSES = ("OK", "NO_DATA", "WARN")


class ExecutionError(RuntimeError):
    """Base error for execution adapter failures."""


class RiskViolationError(ExecutionError):
    """Raised when an OrderIntent breaches a hard pre-trade risk or safety invariant."""


class ExecutionMode(str, enum.Enum):
    DRY_RUN = "dry-run"
    DEMO = "demo"
    LIVE = "live"

    @classmethod
    def parse(cls, raw: str) -> "ExecutionMode":
        norm = str(raw or "").strip().lower()
        for member in cls:
            if member.value == norm:
                return member
        raise ValueError(f"Invalid execution mode '{raw}': must be one of dry-run, demo, live.")


_SECRET_PATTERNS = (
    (re.compile(r"(apiKey|api_key|token|secret|password|signature)=[^&\s\"']+", re.IGNORECASE), r"\1=[REDACTED]"),
    (re.compile(r"(Bearer|Authorization|KALSHI-ACCESS-SIGNATURE|KALSHI-ACCESS-KEY)\s*[:=]\s*\"?[^\s,;\"']+\"?", re.IGNORECASE), r"\1: [REDACTED]"),
    (re.compile(r"-----BEGIN [A-Z ]*PRIVATE KEY-----[\s\S]*?-----END [A-Z ]*PRIVATE KEY-----"), "[REDACTED_PRIVATE_KEY]"),
)

_SENSITIVE_KEY_RE = re.compile(
    r"(api[_-]?key|access[_-]?key|signature|private[_-]?key|authorization|bearer|token|secret|password)",
    re.IGNORECASE,
)


def scrub_secrets(text: Any) -> str:
    """Redact API keys, auth headers, and PEM private keys from logs/errors."""
    s = str(text if text is not None else "")
    for pat, repl in _SECRET_PATTERNS:
        s = pat.sub(repl, s)
    return s


def scrub_payload(obj: Any) -> Any:
    """Recursively redact sensitive dict keys and secret patterns in nested payloads."""
    if isinstance(obj, dict):
        out: Dict[str, Any] = {}
        for k, v in obj.items():
            ks = str(k)
            if _SENSITIVE_KEY_RE.search(ks):
                out[ks] = "[REDACTED]"
            else:
                out[ks] = scrub_payload(v)
        return out
    if isinstance(obj, list):
        return [scrub_payload(x) for x in obj]
    if isinstance(obj, tuple):
        return [scrub_payload(x) for x in obj]
    if isinstance(obj, str):
        return scrub_secrets(obj)
    return obj


def _is_strict_int(val: Any) -> bool:
    return isinstance(val, int) and not isinstance(val, bool)


def _is_finite_number(val: Any) -> bool:
    if isinstance(val, bool) or not isinstance(val, (int, float)):
        return False
    return math.isfinite(float(val))


def _require_str(raw: Dict[str, Any], key: str) -> str:
    val = raw.get(key)
    if not isinstance(val, str) or not val.strip():
        raise ValueError(f"OrderIntent field '{key}' must be a non-empty string.")
    return val.strip()


def _require_float(raw: Dict[str, Any], key: str, default: Optional[float] = None) -> float:
    if key not in raw:
        if default is not None:
            return default
        raise ValueError(f"OrderIntent missing required numeric field '{key}'.")
    val = raw[key]
    if isinstance(val, bool) or not isinstance(val, (int, float)) or not math.isfinite(float(val)):
        raise ValueError(f"OrderIntent field '{key}' must be a finite number (got {val!r}).")
    return float(val)


@dataclasses.dataclass(frozen=True)
class RiskLimits:
    """Hard pre-trade risk limits encoding ADR-045, ADR-085, ADR-086, ADR-090, ADR-102."""

    max_contracts: int = 25
    max_per_trade_frac: float = 0.005
    max_daily_risk_frac: float = 0.25
    max_slippage_cents: int = 2
    e_kill_halt: float = 20.0
    min_days_for_shafer_halt: int = 10
    allowed_live_series: Tuple[str, ...] = ("KXMLBKS",)
    allowed_time_in_force: Tuple[str, ...] = ("immediate_or_cancel",)

    def __post_init__(self) -> None:
        if not _is_strict_int(self.max_contracts) or self.max_contracts < 1 or self.max_contracts > HARD_CONTRACT_CEILING:
            raise RiskViolationError(
                f"ADR-090 VIOLATION: max_contracts must be in [1, {HARD_CONTRACT_CEILING}] (got {self.max_contracts})."
            )
        if not _is_finite_number(self.max_per_trade_frac) or not (0.0 < self.max_per_trade_frac <= 0.02):
            raise RiskViolationError(
                f"ADR-045 VIOLATION: max_per_trade_frac must be in (0, 0.02] (got {self.max_per_trade_frac})."
            )
        if not _is_finite_number(self.max_daily_risk_frac) or not (0.0 < self.max_daily_risk_frac <= 0.50):
            raise RiskViolationError(
                f"ADR-045 VIOLATION: max_daily_risk_frac must be in (0, 0.50] (got {self.max_daily_risk_frac})."
            )
        if not _is_strict_int(self.max_slippage_cents) or not (0 <= self.max_slippage_cents <= 2):
            raise RiskViolationError(
                f"ADR-086 VIOLATION: max_slippage_cents must be in [0, 2] (got {self.max_slippage_cents})."
            )
        if not _is_finite_number(self.e_kill_halt) or self.e_kill_halt <= 1.0:
            raise RiskViolationError(f"ADR-085 VIOLATION: e_kill_halt must be > 1.0 (got {self.e_kill_halt}).")
        if not _is_strict_int(self.min_days_for_shafer_halt) or self.min_days_for_shafer_halt < 1:
            raise RiskViolationError(
                f"ADR-085 VIOLATION: min_days_for_shafer_halt must be >= 1 (got {self.min_days_for_shafer_halt})."
            )


@dataclasses.dataclass(frozen=True)
class OrderIntent:
    """Venue-agnostic order intent submitted by a strategy runner."""

    client_order_id: str
    venue: str
    series_ticker: str
    ticker: str
    side: str  # "YES" or "NO"
    action: str = "buy"
    count: int = 1
    limit_price_cents: int = 50
    best_quote_cents: int = 50
    time_in_force: str = "immediate_or_cancel"
    expected_fee_usd: float = 0.0
    sod_bankroll_usd: float = 10000.0
    cum_daily_stake_usd: float = 0.0
    shafer_kill_e: float = 1.0
    n_settled_days: int = 0
    circuit_status: str = "OK"

    def order_cost_usd(self) -> float:
        return self.count * (self.limit_price_cents / 100.0) + self.expected_fee_usd

    @classmethod
    def from_dict(cls, raw: Dict[str, Any]) -> "OrderIntent":
        if not isinstance(raw, dict):
            raise ValueError("OrderIntent payload must be a JSON object.")
        required = (
            "client_order_id",
            "venue",
            "series_ticker",
            "ticker",
            "side",
            "count",
            "limit_price_cents",
            "best_quote_cents",
            "sod_bankroll_usd",
        )
        missing = [k for k in required if k not in raw]
        if missing:
            raise ValueError(f"OrderIntent missing required fields: {', '.join(missing)}")

        action_raw = raw.get("action", "buy")
        tif_raw = raw.get("time_in_force", "immediate_or_cancel")
        cb_raw = raw.get("circuit_status", "OK")
        if not isinstance(action_raw, str) or not isinstance(tif_raw, str) or not isinstance(cb_raw, str):
            raise ValueError("OrderIntent fields 'action', 'time_in_force', and 'circuit_status' must be strings.")

        return cls(
            client_order_id=_require_str(raw, "client_order_id"),
            venue=_require_str(raw, "venue").lower(),
            series_ticker=_require_str(raw, "series_ticker").upper(),
            ticker=_require_str(raw, "ticker"),
            side=_require_str(raw, "side").upper(),
            action=action_raw.strip().lower(),
            count=raw["count"],
            limit_price_cents=raw["limit_price_cents"],
            best_quote_cents=raw["best_quote_cents"],
            time_in_force=tif_raw.strip().lower(),
            expected_fee_usd=_require_float(raw, "expected_fee_usd", 0.0),
            sod_bankroll_usd=_require_float(raw, "sod_bankroll_usd"),
            cum_daily_stake_usd=_require_float(raw, "cum_daily_stake_usd", 0.0),
            shafer_kill_e=_require_float(raw, "shafer_kill_e", 1.0),
            n_settled_days=raw.get("n_settled_days", 0),
            circuit_status=cb_raw.strip().upper(),
        )


@dataclasses.dataclass(frozen=True)
class OrderResult:
    """Normalized venue execution response."""

    venue: str
    mode: str
    client_order_id: str
    order_id: Optional[str]
    ticker: str
    side: str
    requested_count: int
    filled_count: int
    limit_price_cents: int
    avg_fill_price_cents: Optional[float]
    status: str
    submitted_utc: str
    raw_status: Optional[str] = None
    message: str = ""

    def to_dict(self) -> Dict[str, Any]:
        return dataclasses.asdict(self)


@dataclasses.dataclass(frozen=True)
class PositionSnapshot:
    """Normalized venue open-position snapshot."""

    venue: str
    ticker: str
    position: int  # >0 YES, <0 NO
    market_exposure_cents: int
    realized_pnl_cents: int
    fees_paid_cents: int

    def to_dict(self) -> Dict[str, Any]:
        return dataclasses.asdict(self)


@dataclasses.dataclass(frozen=True)
class BalanceSnapshot:
    """Normalized venue account balance snapshot."""

    venue: str
    mode: str
    balance_cents: int
    portfolio_value_cents: Optional[int] = None

    def to_dict(self) -> Dict[str, Any]:
        return dataclasses.asdict(self)


class PreTradeRiskGuard:
    """Centralized, venue-agnostic pre-trade risk & safety-latch validator."""

    def __init__(self, limits: Optional[RiskLimits] = None) -> None:
        self.limits = limits if limits is not None else RiskLimits()

    def validate(
        self,
        intent: OrderIntent,
        mode: ExecutionMode,
        *,
        live_confirmed: bool = False,
        env_live_arm: Optional[str] = None,
    ) -> None:
        if not isinstance(mode, ExecutionMode):
            raise RiskViolationError(f"Invalid ExecutionMode: {mode!r}")

        series_u = str(intent.series_ticker or "").strip().upper()
        ticker_u = str(intent.ticker or "").strip().upper()
        if not series_u or not ticker_u:
            raise RiskViolationError("OrderIntent series_ticker and ticker must be non-empty.")

        # Enforce ticker belongs to declared series_ticker (prevents ADR-102 series spoofing)
        if not (ticker_u == series_u or ticker_u.startswith(f"{series_u}-")):
            raise RiskViolationError(
                f"SERIES MISMATCH VIOLATION: ticker '{intent.ticker}' does not match series_ticker '{series_u}'."
            )

        # 1. Double live-money safety latch (strict identity check on live_confirmed)
        if mode is ExecutionMode.LIVE:
            arm_val = os.environ.get(LIVE_TRADING_ARM_ENV, "") if env_live_arm is None else env_live_arm
            if live_confirmed is not True:
                raise RiskViolationError(
                    "LIVE SAFETY LATCH: mode=live requires explicit live_confirmed=True (--live-confirm)."
                )
            if arm_val != LIVE_TRADING_ARM_PHRASE:
                raise RiskViolationError(
                    f"LIVE SAFETY LATCH: mode=live requires {LIVE_TRADING_ARM_ENV}='{LIVE_TRADING_ARM_PHRASE}'."
                )
            # 2. ADR-102 series promotion gate in LIVE mode
            if series_u not in self.limits.allowed_live_series:
                raise RiskViolationError(
                    f"ADR-102 PROMOTION GATE VIOLATION: series '{series_u}' is not promoted for LIVE "
                    f"(allowed: {list(self.limits.allowed_live_series)}). Use mode=demo or mode=dry-run."
                )

        # 3. Circuit breaker (fail-closed allowlist) & ADR-085 / ADR-102 Shafer kill-switch
        cb_norm = str(intent.circuit_status or "").strip().upper()
        if cb_norm not in ALLOWED_CIRCUIT_STATUSES:
            raise RiskViolationError(
                f"CIRCUIT BREAKER HALT: refusing order submission while circuit_status={intent.circuit_status!r} "
                f"(allowed: {list(ALLOWED_CIRCUIT_STATUSES)})."
            )
        if not _is_strict_int(intent.n_settled_days) or intent.n_settled_days < 0:
            raise RiskViolationError(f"Invalid n_settled_days: {intent.n_settled_days!r}")
        if not _is_finite_number(intent.shafer_kill_e) or intent.shafer_kill_e < 0.0:
            raise RiskViolationError(f"Invalid shafer_kill_e: {intent.shafer_kill_e!r}")
        if intent.n_settled_days >= self.limits.min_days_for_shafer_halt and intent.shafer_kill_e >= self.limits.e_kill_halt:
            raise RiskViolationError(
                f"ADR-085 SHAFER KILL-SWITCH HALT: shafer_kill_e={intent.shafer_kill_e:.3f} >= "
                f"{self.limits.e_kill_halt:.1f} over {intent.n_settled_days} days."
            )

        # 4. Basic field & IOC-only / buy-only checks
        if not isinstance(intent.client_order_id, str) or not intent.client_order_id or len(intent.client_order_id) > 64 or not re.match(r"^[A-Za-z0-9._-]+$", intent.client_order_id):
            raise RiskViolationError(f"Invalid client_order_id: {intent.client_order_id!r}")
        if intent.side not in ("YES", "NO"):
            raise RiskViolationError(f"Invalid side '{intent.side}': must be 'YES' or 'NO'.")
        if intent.action != "buy":
            raise RiskViolationError(f"Unsupported action '{intent.action}': adapter is strictly buy-only.")
        if intent.time_in_force not in self.limits.allowed_time_in_force:
            raise RiskViolationError(
                f"ADR-086 IOC VIOLATION: time_in_force='{intent.time_in_force}' blocked "
                f"(allowed: {list(self.limits.allowed_time_in_force)})."
            )

        # 5. Depth cap (ADR-090)
        if not _is_strict_int(intent.count) or intent.count < 1 or intent.count > self.limits.max_contracts:
            raise RiskViolationError(
                f"ADR-090 DEPTH GUARDRAIL VIOLATION: count={intent.count} outside [1, {self.limits.max_contracts}]."
            )

        # 6. Price bounds & slippage cap (ADR-086)
        if not _is_strict_int(intent.limit_price_cents) or not (1 <= intent.limit_price_cents <= 99):
            raise RiskViolationError(f"Invalid limit_price_cents={intent.limit_price_cents}: must be in [1, 99].")
        if not _is_strict_int(intent.best_quote_cents) or not (1 <= intent.best_quote_cents <= 99):
            raise RiskViolationError(f"Invalid best_quote_cents={intent.best_quote_cents}: must be in [1, 99].")
        slip = intent.limit_price_cents - intent.best_quote_cents
        if slip < 0 or slip > self.limits.max_slippage_cents:
            raise RiskViolationError(
                f"ADR-086 SLIPPAGE VIOLATION: limit_price_cents ({intent.limit_price_cents}) - "
                f"best_quote_cents ({intent.best_quote_cents}) = {slip}c outside [0, {self.limits.max_slippage_cents}]c."
            )

        # 7. Bankroll & cumulative daily risk caps (ADR-045)
        if not _is_finite_number(intent.sod_bankroll_usd) or intent.sod_bankroll_usd <= 0.0:
            raise RiskViolationError(f"Invalid sod_bankroll_usd={intent.sod_bankroll_usd}.")
        if not _is_finite_number(intent.expected_fee_usd) or intent.expected_fee_usd < 0.0:
            raise RiskViolationError(f"Invalid expected_fee_usd={intent.expected_fee_usd}.")
        if not _is_finite_number(intent.cum_daily_stake_usd) or intent.cum_daily_stake_usd < 0.0:
            raise RiskViolationError(f"Invalid cum_daily_stake_usd={intent.cum_daily_stake_usd}.")

        order_cost = intent.order_cost_usd()
        per_trade_cap = intent.sod_bankroll_usd * self.limits.max_per_trade_frac
        if order_cost > per_trade_cap + 1e-6:
            raise RiskViolationError(
                f"ADR-045 PER-TRADE CAP VIOLATION: order_cost=${order_cost:.2f} > "
                f"cap=${per_trade_cap:.2f} ({self.limits.max_per_trade_frac * 100:.2f}% of ${intent.sod_bankroll_usd:.2f})."
            )
        daily_cap = intent.sod_bankroll_usd * self.limits.max_daily_risk_frac
        if intent.cum_daily_stake_usd + order_cost > daily_cap + 1e-6:
            raise RiskViolationError(
                f"ADR-045 DAILY RISK CAP VIOLATION: cum_daily=${intent.cum_daily_stake_usd:.2f} + "
                f"order=${order_cost:.2f} > daily_cap=${daily_cap:.2f}."
            )


class AuditLogWriter:
    """ADR-021 confined append-only JSONL execution audit logger."""

    def __init__(self, lake_root: str | Path, subdir: str = "data/paper_trading") -> None:
        self.lake_root = Path(lake_root).resolve(strict=True)
        self.log_dir = self._resolve_confined_dir(subdir)

    def _assert_no_escaping_symlink(self, parts: Sequence[str], boundary: Path) -> None:
        cur = self.lake_root
        b_str = str(boundary)
        for part in parts:
            cur = cur / part
            if os.path.islink(cur):
                target = os.path.realpath(cur)
                if not (target == b_str or target.startswith(b_str + os.sep)):
                    raise RiskViolationError(
                        f"ADR-021 VIOLATION: symlink '{cur}' escapes confined directory '{boundary}'."
                    )

    def _resolve_confined_dir(self, subdir: str) -> Path:
        norm = str(subdir).replace("\\", "/").strip()
        if not norm or norm.startswith("/") or re.match(r"^[A-Za-z]:", norm) or ".." in Path(norm).parts:
            raise RiskViolationError(f"ADR-021 VIOLATION: invalid audit subdir '{subdir}'.")

        # Verify `data` and `data/paper_trading` ancestors BEFORE creating directories
        self._assert_no_escaping_symlink(("data", "paper_trading"), self.lake_root)
        allowed_raw = self.lake_root / "data" / "paper_trading"
        allowed_raw.mkdir(parents=True, exist_ok=True)
        allowed = allowed_raw.resolve(strict=True)
        if not (str(allowed) == str(self.lake_root) or str(allowed).startswith(str(self.lake_root) + os.sep)):
            raise RiskViolationError(
                f"ADR-021 VIOLATION: data/paper_trading resolves outside lake_root '{self.lake_root}'."
            )

        # Verify every component of requested subdir stays inside allowed
        self._assert_no_escaping_symlink(Path(norm).parts, allowed)
        cand = self.lake_root / norm
        resolved = Path(os.path.realpath(cand))
        if not (resolved == allowed or str(resolved).startswith(str(allowed) + os.sep)):
            raise RiskViolationError(
                f"ADR-021 VIOLATION: audit directory '{resolved}' must reside inside '{allowed}'."
            )
        resolved.mkdir(parents=True, exist_ok=True)
        return resolved

    def append(self, event_type: str, payload: Dict[str, Any]) -> Path:
        now_utc = dt.datetime.now(dt.timezone.utc)
        fname = f"execution_audit_{now_utc.strftime('%Y-%m-%d')}.jsonl"
        out_path = self.log_dir / fname
        record = {
            "ts_utc": now_utc.strftime("%Y-%m-%dT%H:%M:%SZ"),
            "event_type": str(event_type),
            "payload": scrub_payload(payload),
        }
        line = (json.dumps(record, separators=(",", ":"), default=str) + "\n").encode("utf-8")
        flags = os.O_WRONLY | os.O_CREAT | os.O_APPEND | getattr(os, "O_NOFOLLOW", 0)
        try:
            fd = os.open(out_path, flags, 0o600)
        except OSError as exc:
            raise RiskViolationError(f"ADR-021 VIOLATION: cannot safely open audit log '{out_path}': {exc}") from None
        try:
            os.write(fd, line)
        finally:
            os.close(fd)
        return out_path


class ExecutionAdapter(abc.ABC):
    """Abstract base class for decoupled prediction-market execution adapters."""

    venue_name: str = "unknown"

    @abc.abstractmethod
    def submit_order(self, intent: OrderIntent) -> OrderResult:
        """Validate intent via PreTradeRiskGuard and submit an IOC limit order."""

    @abc.abstractmethod
    def get_order(self, order_id: str) -> OrderResult:
        """Fetch current status & fill count for an existing venue order ID."""

    @abc.abstractmethod
    def get_positions(self, ticker: Optional[str] = None) -> List[PositionSnapshot]:
        """Fetch open market positions."""

    @abc.abstractmethod
    def get_balance(self) -> BalanceSnapshot:
        """Fetch available account balance."""

    @abc.abstractmethod
    def reconcile_fills(self, order_ids: Sequence[str]) -> Dict[str, Dict[str, Any]]:
        """Reconcile fills for a set of venue order_ids against venue fill history."""
