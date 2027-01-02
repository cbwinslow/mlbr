"""Unit & cryptographic mock-server tests for python/execution/ (EXP-104 / CLO-386)."""

from __future__ import annotations

import base64
import http.server
import json
import os
import sys
import threading
import urllib.parse
from pathlib import Path
from typing import Any, Dict, List

_REPO_ROOT = str(Path(__file__).resolve().parents[1])
if _REPO_ROOT not in sys.path:
    sys.path.insert(0, _REPO_ROOT)

import pytest
from cryptography.hazmat.primitives import hashes, serialization
from cryptography.hazmat.primitives.asymmetric import padding, rsa

from python.execution import (
    AuditLogWriter,
    ExecutionError,
    ExecutionMode,
    KALSHI_DEMO_BASE_URL,
    KALSHI_LIVE_BASE_URL,
    KalshiExecutionAdapter,
    OrderIntent,
    PreTradeRiskGuard,
    RiskLimits,
    RiskViolationError,
    scrub_secrets,
)
from python.execution.base import LIVE_TRADING_ARM_PHRASE
from python.execution.kalshi_adapter import main as kalshi_cli_main


@pytest.fixture(scope="module")
def ephemeral_rsa_keypair(tmp_path_factory: pytest.TempPathFactory):
    """Generate an ephemeral RSA-2048 keypair and write PEM to a temp file."""
    priv = rsa.generate_private_key(public_exponent=65537, key_size=2048)
    pub = priv.public_key()
    pem_bytes = priv.private_bytes(
        encoding=serialization.Encoding.PEM,
        format=serialization.PrivateFormat.PKCS8,
        encryption_algorithm=serialization.NoEncryption(),
    )
    pem_path = tmp_path_factory.mktemp("kalshi_keys") / "test_key.pem"
    pem_path.write_bytes(pem_bytes)
    return priv, pub, pem_path


def _make_intent(**overrides: Any) -> OrderIntent:
    base = dict(
        client_order_id="mlbr-test-001",
        venue="kalshi",
        series_ticker="KXMLBKS",
        ticker="KXMLBKS-27APR101305BOSNYY-COLE-6",
        side="NO",
        action="buy",
        count=10,
        limit_price_cents=46,
        best_quote_cents=45,
        time_in_force="immediate_or_cancel",
        expected_fee_usd=0.09,
        sod_bankroll_usd=10000.0,
        cum_daily_stake_usd=0.0,
        shafer_kill_e=1.0,
        n_settled_days=5,
        circuit_status="OK",
    )
    base.update(overrides)
    return OrderIntent(**base)


def test_pretrade_risk_guard_enforces_all_safety_invariants() -> None:
    guard = PreTradeRiskGuard(RiskLimits())
    valid = _make_intent()

    # Dry-run & Demo pass cleanly
    guard.validate(valid, ExecutionMode.DRY_RUN)
    guard.validate(valid, ExecutionMode.DEMO)

    # 1. LIVE requires BOTH strict live_confirmed=True AND MLBR_LIVE_TRADING_ARM phrase
    with pytest.raises(RiskViolationError, match="LIVE SAFETY LATCH"):
        guard.validate(valid, ExecutionMode.LIVE, live_confirmed=False, env_live_arm=LIVE_TRADING_ARM_PHRASE)
    with pytest.raises(RiskViolationError, match="LIVE SAFETY LATCH"):
        guard.validate(valid, ExecutionMode.LIVE, live_confirmed="true", env_live_arm=LIVE_TRADING_ARM_PHRASE)  # type: ignore[arg-type]
    with pytest.raises(RiskViolationError, match="LIVE SAFETY LATCH"):
        guard.validate(valid, ExecutionMode.LIVE, live_confirmed=True, env_live_arm="wrong")
    guard.validate(valid, ExecutionMode.LIVE, live_confirmed=True, env_live_arm=LIVE_TRADING_ARM_PHRASE)

    # 2. ADR-102: KXMLBOUTS (PAPER_TRACK_2027) allowed in DEMO, blocked in LIVE
    outs_intent = _make_intent(series_ticker="KXMLBOUTS", ticker="KXMLBOUTS-27APR101305BOSNYY-COLE-15")
    guard.validate(outs_intent, ExecutionMode.DEMO)
    with pytest.raises(RiskViolationError, match="ADR-102"):
        guard.validate(outs_intent, ExecutionMode.LIVE, live_confirmed=True, env_live_arm=LIVE_TRADING_ARM_PHRASE)

    # 2b. Ticker/series_ticker spoofing must be rejected
    with pytest.raises(RiskViolationError, match="SERIES MISMATCH"):
        guard.validate(
            _make_intent(series_ticker="KXMLBKS", ticker="KXMLBOUTS-27APR101305BOSNYY-COLE-15"),
            ExecutionMode.LIVE,
            live_confirmed=True,
            env_live_arm=LIVE_TRADING_ARM_PHRASE,
        )

    # 3. Circuit breaker (fail-closed allowlist) & ADR-085 Shafer kill-switch
    for bad_cb in ("HALT", "halt", "TRIPPED", ""):
        with pytest.raises(RiskViolationError, match="CIRCUIT BREAKER HALT"):
            guard.validate(_make_intent(circuit_status=bad_cb), ExecutionMode.DEMO)
    with pytest.raises(RiskViolationError, match="SHAFER KILL-SWITCH HALT"):
        guard.validate(_make_intent(n_settled_days=12, shafer_kill_e=20.5), ExecutionMode.DEMO)

    # 4. IOC-only & buy-only
    with pytest.raises(RiskViolationError, match="IOC VIOLATION"):
        guard.validate(_make_intent(time_in_force="good_till_canceled"), ExecutionMode.DEMO)
    with pytest.raises(RiskViolationError, match="buy-only"):
        guard.validate(_make_intent(action="sell"), ExecutionMode.DEMO)

    # 5. ADR-090 depth cap (Q_max = 25)
    with pytest.raises(RiskViolationError, match="ADR-090"):
        guard.validate(_make_intent(count=26), ExecutionMode.DEMO)
    with pytest.raises(RiskViolationError, match="ADR-090"):
        guard.validate(_make_intent(count=True), ExecutionMode.DEMO)  # bool != int

    # 6. ADR-086 slippage cap (<= 2c)
    with pytest.raises(RiskViolationError, match="ADR-086 SLIPPAGE"):
        guard.validate(_make_intent(best_quote_cents=45, limit_price_cents=48), ExecutionMode.DEMO)
    with pytest.raises(RiskViolationError, match="ADR-086 SLIPPAGE"):
        guard.validate(_make_intent(best_quote_cents=45, limit_price_cents=44), ExecutionMode.DEMO)

    # 7. ADR-045 per-trade (0.50%) & daily (25%) caps
    with pytest.raises(RiskViolationError, match="PER-TRADE CAP"):
        guard.validate(_make_intent(sod_bankroll_usd=500.0), ExecutionMode.DEMO)
    with pytest.raises(RiskViolationError, match="DAILY RISK CAP"):
        guard.validate(_make_intent(cum_daily_stake_usd=2498.0), ExecutionMode.DEMO)


def test_order_intent_from_dict_rejects_null_and_bool_coercion() -> None:
    base = {
        "client_order_id": "cid-1",
        "venue": "kalshi",
        "series_ticker": "KXMLBKS",
        "ticker": "KXMLBKS-27APR101305BOSNYY-COLE-6",
        "side": "NO",
        "count": 5,
        "limit_price_cents": 46,
        "best_quote_cents": 45,
        "sod_bankroll_usd": 10000.0,
    }
    bad_null = dict(base, ticker=None)
    with pytest.raises(ValueError, match="non-empty string"):
        OrderIntent.from_dict(bad_null)

    bad_bool = dict(base, sod_bankroll_usd=True)
    with pytest.raises(ValueError, match="finite number"):
        OrderIntent.from_dict(bad_bool)


def test_audit_log_writer_enforces_adr021_confinement_and_recursive_secret_scrubbing(tmp_path: Path) -> None:
    (tmp_path / "data" / "paper_trading").mkdir(parents=True)
    (tmp_path / "site").mkdir()

    # Reject outside data/paper_trading
    with pytest.raises(RiskViolationError, match="ADR-021"):
        AuditLogWriter(tmp_path, subdir="site")
    with pytest.raises(RiskViolationError, match="ADR-021"):
        AuditLogWriter(tmp_path, subdir="../escape")

    # Reject symlink escaping to site/
    sym = tmp_path / "data" / "paper_trading" / "sneaky"
    os.symlink(tmp_path / "site", sym)
    with pytest.raises(RiskViolationError, match="ADR-021"):
        AuditLogWriter(tmp_path, subdir="data/paper_trading/sneaky")

    # Reject broken symlink pointing to non-existent path inside site/
    broken = tmp_path / "data" / "paper_trading" / "broken_sneaky"
    os.symlink(tmp_path / "site" / "not_yet", broken)
    with pytest.raises(RiskViolationError, match="ADR-021"):
        AuditLogWriter(tmp_path, subdir="data/paper_trading/broken_sneaky")

    # Reject symlink at data/paper_trading itself pointing outside lake_root
    lake2 = tmp_path / "lake2"
    (lake2 / "data").mkdir(parents=True)
    outside = tmp_path / "outside_dir"
    outside.mkdir()
    os.symlink(outside, lake2 / "data" / "paper_trading")
    with pytest.raises(RiskViolationError, match="ADR-021"):
        AuditLogWriter(lake2)

    # Valid write scrubs both inline secrets and JSON-quoted sensitive dict keys
    writer = AuditLogWriter(tmp_path)
    log_path = writer.append(
        "test_event",
        {
            "note": "apiKey=SECRET123 KALSHI-ACCESS-SIGNATURE: abcdef12345",
            "headers": {"KALSHI-ACCESS-KEY": "MY_KEY_XYZ", "signature": "SIG_999"},
        },
    )
    txt = log_path.read_text(encoding="utf-8")
    for secret in ("SECRET123", "abcdef12345", "MY_KEY_XYZ", "SIG_999"):
        assert secret not in txt
    assert "[REDACTED]" in txt


def test_kalshi_adapter_defaults_to_demo_and_enforces_host_allowlist(tmp_path: Path, capsys) -> None:
    (tmp_path / "data" / "paper_trading").mkdir(parents=True)

    # Dry-run requires no credentials and makes zero network calls
    adapter = KalshiExecutionAdapter(mode=ExecutionMode.DRY_RUN, lake_root=tmp_path)
    assert adapter.base_url == KALSHI_DEMO_BASE_URL
    res = adapter.submit_order(_make_intent())
    assert res.status == "dry_run_simulated"
    assert res.filled_count == 0
    assert res.requested_count == 10

    # CLI --action health succeeds and returns valid JSON
    rc = kalshi_cli_main(["--mode", "dry-run", "--action", "health", "--lake-root", str(tmp_path)])
    assert rc == 0
    health_out = json.loads(capsys.readouterr().out)
    assert health_out["status"] == "OK"
    assert health_out["limits"]["max_contracts"] == 25

    # Arbitrary external base_url rejected in BOTH demo and live modes
    with pytest.raises(ExecutionError, match="Unsafe Kalshi base URL"):
        KalshiExecutionAdapter(mode=ExecutionMode.DRY_RUN, base_url="https://evil.example.com/trade-api/v2")
    with pytest.raises(ExecutionError, match="LIVE SAFETY LATCH"):
        KalshiExecutionAdapter(
            mode=ExecutionMode.LIVE,
            live_confirmed=True,
            base_url="https://demo-api.kalshi.co/trade-api/v2",
        )


def test_kalshi_adapter_cryptographic_rsa_pss_and_endpoints_against_mock_server(
    ephemeral_rsa_keypair, tmp_path: Path
) -> None:
    _priv, pub, pem_path = ephemeral_rsa_keypair
    (tmp_path / "data" / "paper_trading").mkdir(parents=True)

    captured: List[Dict[str, Any]] = []

    class MockKalshiHandler(http.server.BaseHTTPRequestHandler):
        def log_message(self, format: str, *args: Any) -> None:  # noqa: A002
            return

        def _verify_auth(self) -> bool:
            key_id = self.headers.get("KALSHI-ACCESS-KEY", "")
            ts_ms = self.headers.get("KALSHI-ACCESS-TIMESTAMP", "")
            sig_b64 = self.headers.get("KALSHI-ACCESS-SIGNATURE", "")
            if key_id != "test-key-id-123" or not ts_ms or not sig_b64:
                return False
            path_no_query = urllib.parse.urlparse(self.path).path
            msg = f"{ts_ms}{self.command.upper()}{path_no_query}".encode("utf-8")
            try:
                pub.verify(
                    base64.b64decode(sig_b64),
                    msg,
                    padding.PSS(
                        mgf=padding.MGF1(hashes.SHA256()),
                        salt_length=padding.PSS.DIGEST_LENGTH,
                    ),
                    hashes.SHA256(),
                )
                return True
            except Exception:
                return False

        def _send_json(self, code: int, payload: Dict[str, Any]) -> None:
            raw = json.dumps(payload).encode("utf-8")
            self.send_response(code)
            self.send_header("Content-Type", "application/json")
            self.send_header("Content-Length", str(len(raw)))
            self.end_headers()
            self.wfile.write(raw)

        def do_POST(self) -> None:
            if not self._verify_auth():
                self._send_json(401, {"error": "invalid_signature"})
                return
            length = int(self.headers.get("Content-Length", "0"))
            body = json.loads(self.rfile.read(length).decode("utf-8"))
            captured.append({"method": "POST", "path": self.path, "body": body})
            if body.get("ticker") == "KXMLBKS-FAIL-400":
                self._send_json(400, {"error": "insufficient_balance"})
                return
            # Realistic price-improved fill: limit 46c, filled at 44c -> taker_fill_cost = 440c
            self._send_json(
                201,
                {
                    "order": {
                        "order_id": "ord-demo-999",
                        "client_order_id": body["client_order_id"],
                        "ticker": body["ticker"],
                        "side": body["side"],
                        "initial_count": body["count"],
                        "fill_count": body["count"],
                        "no_price": body.get("no_price"),
                        "yes_price": body.get("yes_price"),
                        "taker_fill_cost": 440,
                        "maker_fill_cost": 0,
                        "status": "executed",
                        "created_time": "2027-04-10T18:16:00Z",
                    }
                },
            )

        def do_GET(self) -> None:
            if not self._verify_auth():
                self._send_json(401, {"error": "invalid_signature"})
                return
            parsed = urllib.parse.urlparse(self.path)
            qs = urllib.parse.parse_qs(parsed.query)
            captured.append({"method": "GET", "path": self.path})
            if parsed.path.endswith("/portfolio/balance"):
                self._send_json(200, {"balance": 1000000, "portfolio_value": 1005000})
            elif parsed.path.endswith("/portfolio/positions"):
                self._send_json(
                    200,
                    {
                        "market_positions": [
                            {
                                "ticker": "KXMLBKS-27APR101305BOSNYY-COLE-6",
                                "position": -10,
                                "market_exposure": 440,
                                "realized_pnl": None,
                                "fees_paid": 9,
                            }
                        ],
                        "cursor": "",
                    },
                )
            elif parsed.path.endswith("/portfolio/fills"):
                # Real Kalshi v2 /portfolio/fills returns order_id (NOT client_order_id)
                req_oid = (qs.get("order_id") or [""])[0]
                if req_oid == "ord-demo-999":
                    self._send_json(
                        200,
                        {
                            "fills": [
                                {
                                    "trade_id": "trd-1",
                                    "order_id": "ord-demo-999",
                                    "ticker": "KXMLBKS-27APR101305BOSNYY-COLE-6",
                                    "side": "no",
                                    "count": 10,
                                    "no_price": 44,
                                    "created_time": "2027-04-10T18:16:00Z",
                                }
                            ],
                            "cursor": "",
                        },
                    )
                else:
                    self._send_json(200, {"fills": [], "cursor": ""})
            elif "/portfolio/orders/" in parsed.path:
                self._send_json(
                    200,
                    {
                        "order": {
                            "order_id": "ord-demo-999",
                            "client_order_id": "mlbr-test-001",
                            "ticker": "KXMLBKS-27APR101305BOSNYY-COLE-6",
                            "side": "no",
                            "initial_count": 10,
                            "fill_count": 10,
                            "no_price": 46,
                            "taker_fill_cost": 440,
                            "status": "executed",
                        }
                    },
                )
            else:
                self._send_json(404, {"error": "not_found"})

    server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), MockKalshiHandler)
    port = server.server_address[1]
    thread = threading.Thread(target=server.serve_forever, daemon=True)
    thread.start()

    try:
        adapter = KalshiExecutionAdapter(
            mode=ExecutionMode.DEMO,
            lake_root=tmp_path,
            api_key_id="test-key-id-123",
            private_key_path=pem_path,
            base_url=f"http://127.0.0.1:{port}/trade-api/v2",
        )

        # 1. Submit IOC NO order -> RSA-PSS verified + true avg fill price from taker_fill_cost (44.0c, not 46.0c)
        res = adapter.submit_order(_make_intent())
        assert res.status == "filled"
        assert res.order_id == "ord-demo-999"
        assert res.filled_count == 10
        assert res.limit_price_cents == 46
        assert res.avg_fill_price_cents == pytest.approx(44.0)
        post_body = captured[0]["body"]
        assert post_body["time_in_force"] == "immediate_or_cancel"
        assert post_body["no_price"] == 46
        assert "yes_price" not in post_body

        # 2. Balance, positions (including None realized_pnl), order lookup, and order_id-based fills reconciliation
        bal = adapter.get_balance()
        assert bal.balance_cents == 1000000
        pos = adapter.get_positions(ticker="KXMLBKS-27APR101305BOSNYY-COLE-6")
        assert len(pos) == 1 and pos[0].position == -10 and pos[0].realized_pnl_cents == 0
        ord_res = adapter.get_order("ord-demo-999")
        assert ord_res.status == "filled" and ord_res.avg_fill_price_cents == pytest.approx(44.0)
        rec = adapter.reconcile_fills(["ord-demo-999", "ord-missing"])
        assert rec["ord-demo-999"]["filled_count"] == 10
        assert rec["ord-demo-999"]["total_cost_cents"] == 440
        assert rec["ord-missing"]["filled_count"] == 0

        # 3. HTTP 400 error raises clean ExecutionError
        with pytest.raises(ExecutionError, match="Kalshi HTTP 400"):
            adapter.submit_order(_make_intent(ticker="KXMLBKS-FAIL-400"))
    finally:
        server.shutdown()
        server.server_close()


def test_scrub_secrets_redacts_pem_and_headers() -> None:
    pem_sample = "-----BEGIN PRIVATE KEY-----\nMIIEvQIBADANBgkqhkiG\n-----END PRIVATE KEY-----"
    out = scrub_secrets(pem_sample)
    assert "MIIEvQIBADANBgkqhkiG" not in out
    assert "[REDACTED_PRIVATE_KEY]" in out
    assert KALSHI_LIVE_BASE_URL.startswith("https://")
