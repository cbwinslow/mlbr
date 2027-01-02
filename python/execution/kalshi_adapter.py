"""Kalshi Trade API v2 Decoupled Execution Adapter (EXP-104 / CLO-386).

Defaults strictly to Kalshi Demo Sandbox (`demo-api.kalshi.co`) or `dry-run` mode.
Live production (`api.elections.kalshi.com`) is double-latched behind BOTH
`live_confirmed=True` (`--live-confirm`) AND `MLBR_LIVE_TRADING_ARM=I_UNDERSTAND_LIVE_MONEY`.

Authentication uses Kalshi's RSASSA-PSS (SHA-256) request signing with credentials
loaded strictly from environment variables (`KALSHI_API_KEY_ID` and
`KALSHI_PRIVATE_KEY_PATH`). Private keys and signatures are never logged.
"""

from __future__ import annotations

import argparse
import base64
import dataclasses
import datetime as dt
import json
import os
import sys
import time
import urllib.error
import urllib.parse
import urllib.request
from pathlib import Path
from typing import Any, Dict, List, Optional, Sequence

from cryptography.hazmat.primitives import hashes, serialization
from cryptography.hazmat.primitives.asymmetric import padding, rsa

from .base import (
    AuditLogWriter,
    BalanceSnapshot,
    ExecutionAdapter,
    ExecutionError,
    ExecutionMode,
    OrderIntent,
    OrderResult,
    PositionSnapshot,
    PreTradeRiskGuard,
    RiskLimits,
    RiskViolationError,
    scrub_secrets,
)

KALSHI_DEMO_BASE_URL = "https://demo-api.kalshi.co/trade-api/v2"
KALSHI_LIVE_BASE_URL = "https://api.elections.kalshi.com/trade-api/v2"
_LOCALHOST_HOSTS = ("127.0.0.1", "localhost", "::1")


class _NoRedirectHandler(urllib.request.HTTPRedirectHandler):
    """Prevent urllib from forwarding KALSHI-ACCESS-SIGNATURE headers across 3xx redirects."""

    def redirect_request(self, req, fp, code, msg, headers, newurl):  # type: ignore[override]
        raise ExecutionError(
            f"Kalshi HTTP {code} redirect refused (auth headers must never be forwarded on redirects)."
        )


_HTTP_OPENER = urllib.request.build_opener(_NoRedirectHandler)


def _utc_now_iso() -> str:
    return dt.datetime.now(dt.timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def _validate_base_url(url: str, mode: ExecutionMode) -> str:
    parsed = urllib.parse.urlparse(url)
    host = (parsed.hostname or "").lower()
    if parsed.query or parsed.fragment or parsed.username or parsed.password:
        raise ExecutionError(f"Unsafe Kalshi base URL '{url}': query, fragment, and userinfo are forbidden.")
    norm = url.rstrip("/")

    if mode is ExecutionMode.LIVE:
        if norm != KALSHI_LIVE_BASE_URL:
            raise ExecutionError(
                f"LIVE SAFETY LATCH: base_url override '{url}' is forbidden in mode=live "
                f"(must be '{KALSHI_LIVE_BASE_URL}')."
            )
        return norm

    # DEMO / DRY_RUN allow official Demo URL or localhost mock servers only
    if parsed.scheme == "https" and host == "demo-api.kalshi.co":
        return norm
    if parsed.scheme == "http" and host in _LOCALHOST_HOSTS:
        return norm
    raise ExecutionError(
        f"Unsafe Kalshi base URL '{url}' for mode={mode.value}: "
        f"only '{KALSHI_DEMO_BASE_URL}' or localhost mock endpoints are allowed."
    )


def _parse_int_or_fp(obj: Dict[str, Any], int_key: str, fp_key: Optional[str] = None, default: int = 0) -> int:
    val = obj.get(int_key)
    if val is None and fp_key is not None:
        val = obj.get(fp_key)
    if val is None or val == "":
        return default
    return int(round(float(val)))


def _parse_cents_or_dollars(obj: Dict[str, Any], cents_key: str, dollars_key: Optional[str] = None) -> Optional[int]:
    val = obj.get(cents_key)
    if val is not None and val != "":
        return int(round(float(val)))
    if dollars_key is not None:
        dval = obj.get(dollars_key)
        if dval is not None and dval != "":
            return int(round(float(dval) * 100.0))
    return None


def load_rsa_private_key(pem_path: str | Path) -> rsa.RSAPrivateKey:
    """Load an RSA private key from a PEM file without ever logging key material."""
    p = Path(pem_path).expanduser()
    if not p.is_file():
        raise ExecutionError(f"Kalshi private key file not found at configured path: {p.name}")
    try:
        raw = p.read_bytes()
        key = serialization.load_pem_private_key(raw, password=None)
    except Exception as exc:
        raise ExecutionError(f"Failed to load RSA private key PEM: {scrub_secrets(exc)}") from None
    if not isinstance(key, rsa.RSAPrivateKey):
        raise ExecutionError("Configured Kalshi private key is not an RSA key.")
    return key


def sign_kalshi_request(
    private_key: rsa.RSAPrivateKey,
    timestamp_ms: str,
    method: str,
    path_without_query: str,
) -> str:
    """Compute base64 RSASSA-PSS(SHA-256) signature per Kalshi Trade API v2 spec."""
    msg = f"{timestamp_ms}{method.upper()}{path_without_query}".encode("utf-8")
    sig = private_key.sign(
        msg,
        padding.PSS(
            mgf=padding.MGF1(hashes.SHA256()),
            salt_length=padding.PSS.DIGEST_LENGTH,
        ),
        hashes.SHA256(),
    )
    return base64.b64encode(sig).decode("ascii")


class KalshiExecutionAdapter(ExecutionAdapter):
    """Concrete Kalshi v2 execution adapter with Demo-first defaults & hard risk guards."""

    venue_name = "kalshi"

    def __init__(
        self,
        mode: ExecutionMode | str = ExecutionMode.DEMO,
        *,
        lake_root: Optional[str | Path] = None,
        risk_limits: Optional[RiskLimits] = None,
        live_confirmed: bool = False,
        env_live_arm: Optional[str] = None,
        api_key_id: Optional[str] = None,
        private_key_path: Optional[str | Path] = None,
        private_key: Optional[rsa.RSAPrivateKey] = None,
        base_url: Optional[str] = None,
        timeout_sec: float = 10.0,
    ) -> None:
        self.mode = mode if isinstance(mode, ExecutionMode) else ExecutionMode.parse(mode)
        self.live_confirmed = live_confirmed is True
        self.env_live_arm = env_live_arm
        self.risk_guard = PreTradeRiskGuard(risk_limits)
        self.timeout_sec = float(timeout_sec)

        if base_url is not None:
            self.base_url = _validate_base_url(base_url, self.mode)
        elif self.mode is ExecutionMode.LIVE:
            self.base_url = KALSHI_LIVE_BASE_URL
        else:
            self.base_url = KALSHI_DEMO_BASE_URL

        self.audit: Optional[AuditLogWriter] = None
        if lake_root is not None:
            self.audit = AuditLogWriter(lake_root)

        self._api_key_id: Optional[str] = None
        self._private_key: Optional[rsa.RSAPrivateKey] = None

        if self.mode in (ExecutionMode.DEMO, ExecutionMode.LIVE):
            key_id = api_key_id if api_key_id is not None else os.environ.get("KALSHI_API_KEY_ID", "").strip()
            if not key_id:
                raise ExecutionError(
                    "Missing Kalshi API key ID: set ${KALSHI_API_KEY_ID} (required for demo/live modes)."
                )
            self._api_key_id = key_id
            if private_key is not None:
                self._private_key = private_key
            else:
                pk_path = (
                    private_key_path
                    if private_key_path is not None
                    else os.environ.get("KALSHI_PRIVATE_KEY_PATH", "").strip()
                )
                if not pk_path:
                    raise ExecutionError(
                        "Missing Kalshi private key path: set ${KALSHI_PRIVATE_KEY_PATH} (required for demo/live modes)."
                    )
                self._private_key = load_rsa_private_key(pk_path)

    def _audit_event(self, event_type: str, payload: Dict[str, Any]) -> None:
        if self.audit is not None:
            self.audit.append(event_type, payload)

    def _request(
        self,
        method: str,
        endpoint: str,
        *,
        query: Optional[Dict[str, Any]] = None,
        body: Optional[Dict[str, Any]] = None,
    ) -> Dict[str, Any]:
        if self.mode is ExecutionMode.DRY_RUN:
            raise ExecutionError("Internal error: _request() must never be called in dry-run mode.")
        if self._api_key_id is None or self._private_key is None:
            raise ExecutionError("Kalshi credentials are not initialized.")

        ep = endpoint if endpoint.startswith("/") else f"/{endpoint}"
        url = f"{self.base_url}{ep}"
        if query:
            clean_q = {k: v for k, v in query.items() if v is not None and str(v) != ""}
            if clean_q:
                url = f"{url}?{urllib.parse.urlencode(clean_q)}"

        parsed = urllib.parse.urlparse(url)
        timestamp_ms = str(int(time.time() * 1000))
        sig = sign_kalshi_request(self._private_key, timestamp_ms, method, parsed.path)

        data_bytes: Optional[bytes] = None
        headers = {
            "Accept": "application/json",
            "KALSHI-ACCESS-KEY": self._api_key_id,
            "KALSHI-ACCESS-TIMESTAMP": timestamp_ms,
            "KALSHI-ACCESS-SIGNATURE": sig,
        }
        if body is not None:
            data_bytes = json.dumps(body, separators=(",", ":")).encode("utf-8")
            headers["Content-Type"] = "application/json"

        req = urllib.request.Request(url, data=data_bytes, headers=headers, method=method.upper())
        try:
            with _HTTP_OPENER.open(req, timeout=self.timeout_sec) as resp:
                raw_txt = resp.read().decode("utf-8")
                return json.loads(raw_txt) if raw_txt.strip() else {}
        except ExecutionError:
            raise
        except urllib.error.HTTPError as exc:
            err_body = ""
            try:
                err_body = exc.read().decode("utf-8", errors="replace")[:500]
            except Exception:
                pass
            raise ExecutionError(
                f"Kalshi HTTP {exc.code} on {method.upper()} {parsed.path}: {scrub_secrets(err_body)}"
            ) from None
        except urllib.error.URLError as exc:
            raise ExecutionError(
                f"Kalshi network error on {method.upper()} {parsed.path}: {scrub_secrets(exc.reason)}"
            ) from None
        except Exception as exc:
            raise ExecutionError(
                f"Kalshi request failed on {method.upper()} {parsed.path}: {scrub_secrets(exc)}"
            ) from None

    @staticmethod
    def _parse_order_response(
        order_obj: Dict[str, Any],
        *,
        mode: ExecutionMode,
        fallback_intent: Optional[OrderIntent] = None,
    ) -> OrderResult:
        side = str(order_obj.get("side") or (fallback_intent.side if fallback_intent else "")).upper()
        req_count = _parse_int_or_fp(
            order_obj,
            "initial_count",
            "initial_count_fp",
            default=_parse_int_or_fp(
                order_obj,
                "count",
                "count_fp",
                default=(fallback_intent.count if fallback_intent else 0),
            ),
        )
        filled_count = _parse_int_or_fp(
            order_obj,
            "fill_count",
            "fill_count_fp",
            default=_parse_int_or_fp(order_obj, "filled_count", None, default=0),
        )
        if side == "YES":
            lim_px_opt = _parse_cents_or_dollars(order_obj, "yes_price", "yes_price_dollars")
        else:
            lim_px_opt = _parse_cents_or_dollars(order_obj, "no_price", "no_price_dollars")
        lim_px = lim_px_opt if lim_px_opt is not None else (fallback_intent.limit_price_cents if fallback_intent else 0)

        raw_status = str(order_obj.get("status", "unknown")).lower()
        if filled_count >= req_count and req_count > 0:
            norm_status = "filled"
        elif filled_count > 0:
            norm_status = "partial_fill"
        elif raw_status in ("canceled", "cancelled", "expired"):
            norm_status = "unfilled_canceled"
        elif raw_status == "executed" and filled_count == 0:
            norm_status = "zero_fill_executed"
        else:
            norm_status = raw_status

        # Compute actual average fill price from taker/maker fill cost (never fabricate from limit price)
        avg_px_val: Optional[float] = None
        if order_obj.get("avg_fill_price") is not None:
            avg_px_val = float(order_obj["avg_fill_price"])
        elif filled_count > 0:
            taker_cost = _parse_cents_or_dollars(order_obj, "taker_fill_cost", "taker_fill_cost_dollars")
            maker_cost = _parse_cents_or_dollars(order_obj, "maker_fill_cost", "maker_fill_cost_dollars")
            if taker_cost is not None or maker_cost is not None:
                avg_px_val = float((taker_cost or 0) + (maker_cost or 0)) / float(filled_count)

        return OrderResult(
            venue="kalshi",
            mode=mode.value,
            client_order_id=str(
                order_obj.get("client_order_id") or (fallback_intent.client_order_id if fallback_intent else "")
            ),
            order_id=order_obj.get("order_id"),
            ticker=str(order_obj.get("ticker") or (fallback_intent.ticker if fallback_intent else "")),
            side=side,
            requested_count=req_count,
            filled_count=filled_count,
            limit_price_cents=lim_px,
            avg_fill_price_cents=avg_px_val,
            status=norm_status,
            submitted_utc=str(order_obj.get("created_time") or _utc_now_iso()),
            raw_status=raw_status,
        )

    def submit_order(self, intent: OrderIntent) -> OrderResult:
        if intent.venue != self.venue_name:
            raise RiskViolationError(
                f"Venue mismatch: KalshiExecutionAdapter cannot submit intent for venue '{intent.venue}'."
            )
        try:
            self.risk_guard.validate(
                intent,
                self.mode,
                live_confirmed=self.live_confirmed,
                env_live_arm=self.env_live_arm,
            )
        except RiskViolationError as exc:
            self._audit_event(
                "order_rejected_pretrade",
                {
                    "mode": self.mode.value,
                    "client_order_id": intent.client_order_id,
                    "ticker": intent.ticker,
                    "series_ticker": intent.series_ticker,
                    "reason": str(exc),
                },
            )
            raise

        if self.mode is ExecutionMode.DRY_RUN:
            res = OrderResult(
                venue=self.venue_name,
                mode=self.mode.value,
                client_order_id=intent.client_order_id,
                order_id=f"dryrun-{intent.client_order_id}",
                ticker=intent.ticker,
                side=intent.side,
                requested_count=intent.count,
                filled_count=0,
                limit_price_cents=intent.limit_price_cents,
                avg_fill_price_cents=None,
                status="dry_run_simulated",
                submitted_utc=_utc_now_iso(),
                raw_status="dry_run",
                message="Passed PreTradeRiskGuard; zero network calls made in dry-run mode.",
            )
            self._audit_event("order_dry_run", res.to_dict())
            return res

        payload: Dict[str, Any] = {
            "ticker": intent.ticker,
            "action": intent.action,
            "side": intent.side.lower(),
            "type": "limit",
            "count": intent.count,
            "client_order_id": intent.client_order_id,
            "time_in_force": intent.time_in_force,
        }
        if intent.side == "YES":
            payload["yes_price"] = intent.limit_price_cents
        else:
            payload["no_price"] = intent.limit_price_cents

        self._audit_event(
            "order_submit_attempt",
            {
                "mode": self.mode.value,
                "base_url": self.base_url,
                "payload": payload,
            },
        )
        resp = self._request("POST", "/portfolio/orders", body=payload)
        order_obj = resp.get("order", resp) if isinstance(resp, dict) else {}
        res = self._parse_order_response(order_obj, mode=self.mode, fallback_intent=intent)
        self._audit_event("order_submit_result", res.to_dict())
        return res

    def get_order(self, order_id: str) -> OrderResult:
        if self.mode is ExecutionMode.DRY_RUN:
            raise ExecutionError("get_order() requires mode=demo or mode=live.")
        if not isinstance(order_id, str) or not order_id.strip():
            raise ValueError("order_id must be a non-empty string.")
        oid = urllib.parse.quote(order_id.strip(), safe="")
        resp = self._request("GET", f"/portfolio/orders/{oid}")
        order_obj = resp.get("order", resp) if isinstance(resp, dict) else {}
        return self._parse_order_response(order_obj, mode=self.mode)

    def get_balance(self) -> BalanceSnapshot:
        if self.mode is ExecutionMode.DRY_RUN:
            return BalanceSnapshot(venue=self.venue_name, mode=self.mode.value, balance_cents=0, portfolio_value_cents=0)
        resp = self._request("GET", "/portfolio/balance")
        bal = int(resp.get("balance", 0) or 0)
        pval = resp.get("portfolio_value")
        return BalanceSnapshot(
            venue=self.venue_name,
            mode=self.mode.value,
            balance_cents=bal,
            portfolio_value_cents=int(pval) if pval is not None else None,
        )

    def get_positions(self, ticker: Optional[str] = None, max_pages: int = 20) -> List[PositionSnapshot]:
        if self.mode is ExecutionMode.DRY_RUN:
            return []
        out: List[PositionSnapshot] = []
        cursor: Optional[str] = None
        for _ in range(max_pages):
            query: Dict[str, Any] = {"limit": 200}
            if ticker:
                query["ticker"] = ticker
            if cursor:
                query["cursor"] = cursor
            resp = self._request("GET", "/portfolio/positions", query=query)
            raw_pos = resp.get("market_positions", []) if isinstance(resp, dict) else []
            for p in raw_pos:
                out.append(
                    PositionSnapshot(
                        venue=self.venue_name,
                        ticker=str(p.get("ticker", "")),
                        position=_parse_int_or_fp(p, "position", "position_fp", default=0),
                        market_exposure_cents=_parse_cents_or_dollars(p, "market_exposure", "market_exposure_dollars") or 0,
                        realized_pnl_cents=_parse_cents_or_dollars(p, "realized_pnl", "realized_pnl_dollars") or 0,
                        fees_paid_cents=_parse_cents_or_dollars(p, "fees_paid", "fees_paid_dollars") or 0,
                    )
                )
            cursor = resp.get("cursor") if isinstance(resp, dict) else None
            if not cursor:
                break
        if cursor:
            raise ExecutionError("Kalshi get_positions() pagination truncated before exhausting cursor.")
        return out

    def reconcile_fills(self, order_ids: Sequence[str], max_pages_per_order: int = 10) -> Dict[str, Dict[str, Any]]:
        """Reconcile fills via Kalshi GET /portfolio/fills?order_id=<id> (exact v2 schema)."""
        wanted = [str(x).strip() for x in order_ids if isinstance(x, str) and x.strip()]
        summary: Dict[str, Dict[str, Any]] = {
            oid: {"filled_count": 0, "total_cost_cents": 0, "fills": []} for oid in wanted
        }
        if self.mode is ExecutionMode.DRY_RUN or not wanted:
            return summary

        for oid in wanted:
            cursor: Optional[str] = None
            for _ in range(max_pages_per_order):
                query: Dict[str, Any] = {"order_id": oid, "limit": 200}
                if cursor:
                    query["cursor"] = cursor
                resp = self._request("GET", "/portfolio/fills", query=query)
                fills = resp.get("fills", []) if isinstance(resp, dict) else []
                for f in fills:
                    f_oid = str(f.get("order_id", "")).strip()
                    if f_oid != oid:
                        continue
                    cnt = _parse_int_or_fp(f, "count", "count_fp", default=0)
                    side = str(f.get("side", "")).lower()
                    px = (
                        _parse_cents_or_dollars(f, "yes_price", "yes_price_dollars")
                        if side == "yes"
                        else _parse_cents_or_dollars(f, "no_price", "no_price_dollars")
                    ) or 0
                    summary[oid]["filled_count"] += cnt
                    summary[oid]["total_cost_cents"] += cnt * px
                    summary[oid]["fills"].append(
                        {
                            "trade_id": f.get("trade_id") or f.get("fill_id"),
                            "order_id": f_oid,
                            "ticker": f.get("ticker"),
                            "side": side.upper(),
                            "count": cnt,
                            "price_cents": px,
                            "created_time": f.get("created_time"),
                        }
                    )
                cursor = resp.get("cursor") if isinstance(resp, dict) else None
                if not cursor:
                    break
            if cursor:
                raise ExecutionError(f"Kalshi reconcile_fills() truncated pagination for order_id={oid}.")

        self._audit_event("fills_reconciled", {"n_orders": len(wanted), "summary": summary})
        return summary


def _build_arg_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(description="MLBR Kalshi v2 Execution Adapter (Demo-First)")
    p.add_argument("--mode", default="dry-run", choices=["dry-run", "demo", "live"])
    p.add_argument("--live-confirm", action="store_true", help="Explicit confirmation flag required for mode=live")
    p.add_argument("--action", required=True, choices=["health", "balance", "positions", "submit", "reconcile"])
    p.add_argument("--intent-json", default=None, help="Path to JSON OrderIntent file (required for --action submit)")
    p.add_argument("--order-ids", default="", help="Comma-separated venue order_ids for --action reconcile")
    p.add_argument("--ticker", default=None, help="Optional ticker filter for --action positions")
    p.add_argument("--lake-root", default=os.environ.get("MLBR_LAKE_ROOT", ""), help="MLBR lake root for ADR-021 audit log")
    p.add_argument("--base-url", default=None, help="Optional base URL override (Demo/localhost only)")
    return p


def main(argv: Optional[Sequence[str]] = None) -> int:
    args = _build_arg_parser().parse_args(argv)
    lake_root = args.lake_root.strip() or None
    try:
        adapter = KalshiExecutionAdapter(
            mode=args.mode,
            lake_root=lake_root,
            live_confirmed=args.live_confirm,
            base_url=args.base_url,
        )
        if args.action == "health":
            out = {
                "status": "OK",
                "venue": adapter.venue_name,
                "mode": adapter.mode.value,
                "base_url": adapter.base_url,
                "limits": dataclasses.asdict(adapter.risk_guard.limits),
            }
        elif args.action == "balance":
            out = adapter.get_balance().to_dict()
        elif args.action == "positions":
            out = {"positions": [pos.to_dict() for pos in adapter.get_positions(ticker=args.ticker)]}
        elif args.action == "submit":
            if not args.intent_json:
                raise ValueError("--intent-json is required for --action submit")
            with open(args.intent_json, "r", encoding="utf-8") as fh:
                raw_intent = json.load(fh)
            intent = OrderIntent.from_dict(raw_intent)
            out = adapter.submit_order(intent).to_dict()
        elif args.action == "reconcile":
            oids = [c.strip() for c in args.order_ids.split(",") if c.strip()]
            out = {"reconciliation": adapter.reconcile_fills(oids)}
        else:
            raise ValueError(f"Unsupported action: {args.action}")
        print(json.dumps(out))
        return 0
    except Exception as exc:
        err = {"status": "ERROR", "error_type": type(exc).__name__, "message": scrub_secrets(exc)}
        print(json.dumps(err), file=sys.stderr)
        return 1


if __name__ == "__main__":
    raise SystemExit(main())
