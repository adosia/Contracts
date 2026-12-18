"""riverArk API v1 client (https://ark.riverark.io/docs) + local Sandbox mode.

Mirrors the exact non-custodial flow used in riverark-woocommerce:
  GET    /api/v1/ping
  POST   /api/v1/invoices
  GET    /api/v1/invoices/{reference}
  GET    /api/v1/invoices/{reference}/status
  DELETE /api/v1/invoices/{reference}

Funds move directly from the buyer's Lightning wallet (Cash App / Strike / etc.)
to the 3D printer operator's own Strike business account in USD. riverArk and
Adosia never take custody of funds.
"""

from __future__ import annotations

import json
import time
import uuid
from dataclasses import dataclass, field
from typing import Any, Dict, List, Optional
from urllib import error as urlerror
from urllib import parse as urlparse
from urllib import request as urlrequest

DEFAULT_BASE_URL = "https://ark.riverark.io"
REQUIRED_ABILITIES = ("Create Invoice", "View Invoice", "Cancel Invoice")


class RiverArkAPIError(RuntimeError):
    def __init__(
        self,
        message: str,
        status: int = 0,
        body: Optional[Dict[str, Any]] = None,
        retry_after: int = 0,
    ):
        super().__init__(message)
        self.status = status
        self.body = body or {}
        self.retry_after = retry_after


def normalize_token(token: str) -> str:
    clean = (token or "").strip()
    if clean.lower().startswith("bearer "):
        clean = clean[7:].strip()
    return clean


class RiverArkClient:
    """Live HTTP client for the riverArk v1 API."""

    def __init__(
        self,
        api_key: str,
        base_url: str = DEFAULT_BASE_URL,
        timeout: int = 15,
    ):
        self.token = normalize_token(api_key)
        self.base_url = (base_url or DEFAULT_BASE_URL).rstrip("/")
        self.timeout = timeout

    def ping(self) -> Dict[str, Any]:
        return self._request("GET", "/api/v1/ping", timeout=15)

    def verify_abilities(self) -> Dict[str, Any]:
        res = self.ping()
        abilities = set(res.get("abilities") or [])
        missing = [a for a in REQUIRED_ABILITIES if a not in abilities]
        return {
            "ok": len(missing) == 0,
            "message": res.get("message", "pong"),
            "abilities": sorted(abilities),
            "missing_abilities": missing,
        }

    def create_invoice(
        self,
        machine_id: str,
        trade_no: str,
        items: List[Dict[str, Any]],
        currency: str = "USD",
    ) -> Dict[str, Any]:
        payload = {
            "machine_id": str(machine_id)[:255],
            "trade_no": str(trade_no)[:255],
            "currency": currency,
            "items": items,
        }
        try:
            return self._request("POST", "/api/v1/invoices", payload, timeout=30)
        except RiverArkAPIError as exc:
            # Short 503 replay once on the same idempotency trade_no
            if exc.status == 503 and exc.retry_after <= 3:
                time.sleep(max(0.5, exc.retry_after))
                return self._request("POST", "/api/v1/invoices", payload, timeout=30)
            raise

    def get_invoice(self, reference: str) -> Dict[str, Any]:
        ref = urlparse.quote(reference, safe="")
        return self._request("GET", f"/api/v1/invoices/{ref}", timeout=15)

    def get_invoice_status(self, reference: str) -> Dict[str, Any]:
        ref = urlparse.quote(reference, safe="")
        return self._request("GET", f"/api/v1/invoices/{ref}/status", timeout=10)

    def cancel_invoice(self, reference: str) -> Dict[str, Any]:
        ref = urlparse.quote(reference, safe="")
        return self._request("DELETE", f"/api/v1/invoices/{ref}", timeout=15)

    def _request(
        self,
        method: str,
        path: str,
        body: Optional[Dict[str, Any]] = None,
        timeout: Optional[int] = None,
    ) -> Dict[str, Any]:
        if not self.token:
            raise RiverArkAPIError("riverArk API key is not configured.", status=0)

        url = f"{self.base_url}{path}"
        headers = {
            "Authorization": f"Bearer {self.token}",
            "Content-Type": "application/json",
            "Accept": "application/json",
            "User-Agent": "adosia-space-fab/0.1.0",
        }
        raw_body = json.dumps(body).encode("utf-8") if body is not None else None
        req = urlrequest.Request(url, data=raw_body, headers=headers, method=method)

        try:
            with urlrequest.urlopen(req, timeout=timeout or self.timeout) as resp:
                text = resp.read().decode("utf-8", errors="replace")
                return json.loads(text) if text else {}
        except urlerror.HTTPError as exc:
            raw = exc.read().decode("utf-8", errors="replace")
            try:
                parsed = json.loads(raw) if raw else {}
            except json.JSONDecodeError:
                parsed = {}
            retry_after = 0
            if isinstance(parsed, dict) and "retry_after_seconds" in parsed:
                retry_after = int(parsed["retry_after_seconds"] or 0)
            elif exc.headers and exc.headers.get("Retry-After", "").isdigit():
                retry_after = int(exc.headers["Retry-After"])
            msg = (
                parsed.get("message")
                if isinstance(parsed, dict) and parsed.get("message")
                else f"riverArk API returned HTTP {exc.code}."
            )
            raise RiverArkAPIError(
                str(msg), status=exc.code, body=parsed, retry_after=max(0, retry_after)
            ) from exc
        except urlerror.URLError as exc:
            raise RiverArkAPIError(f"Network error contacting riverArk: {exc.reason}") from exc


# ---------------------------------------------------------------------------
# Built-in Sandbox Client (for local testing & demos without a live Strike key)
# ---------------------------------------------------------------------------


def _fake_bolt11(amount_usd: float, ref_hex: str) -> str:
    """Syntactically valid BOLT11-shaped test string for QR rendering in Sandbox mode."""
    # Bech32 charset only (lowercase alphanumeric excluding 1, b, i, o)
    alphabet = "qpzry9x8gf2tvdw0s3jn54khce6mua7l"
    sats = max(100, int(round(amount_usd * 1000)))  # rough display value for sandbox
    payload_chars = []
    seed = int(ref_hex.replace("-", "")[:16], 16)
    for i in range(110):
        payload_chars.append(alphabet[(seed + i * 17) % len(alphabet)])
    return f"lnbc{sats}n1p" + "".join(payload_chars)


@dataclass
class _SandboxInvoice:
    reference: str
    machine_id: str
    trade_no: str
    amount_usd: float
    bolt11: str
    provider_invoice_id: str
    created_at: float
    expires_at: float
    status: str = "pending"
    status_version: int = 1
    paid_at: Optional[float] = None
    items: List[Dict[str, Any]] = field(default_factory=list)


class SandboxRiverArkClient:
    """In-memory mock matching riverArk v1 API response shapes and edge cases."""

    def __init__(self, expiry_seconds: int = 90):
        self.expiry_seconds = expiry_seconds
        self._invoices: Dict[str, _SandboxInvoice] = {}
        self._by_trade_no: Dict[str, str] = {}

    def ping(self) -> Dict[str, Any]:
        return {
            "message": "pong (sandbox)",
            "abilities": list(REQUIRED_ABILITIES),
        }

    def verify_abilities(self) -> Dict[str, Any]:
        return {
            "ok": True,
            "message": "pong (sandbox)",
            "abilities": list(REQUIRED_ABILITIES),
            "missing_abilities": [],
        }

    def create_invoice(
        self,
        machine_id: str,
        trade_no: str,
        items: List[Dict[str, Any]],
        currency: str = "USD",
    ) -> Dict[str, Any]:
        if currency != "USD":
            raise RiverArkAPIError("Only USD currency is supported.", status=422)
        total = round(sum(float(i.get("amount", 0)) for i in items), 2)
        if trade_no in self._by_trade_no:
            existing = self._invoices[self._by_trade_no[trade_no]]
            if existing.machine_id == machine_id and abs(existing.amount_usd - total) < 0.001:
                return self._format_invoice(existing)
            raise RiverArkAPIError("trade_no already exists with different payload.", status=409)

        ref = str(uuid.uuid4())
        now = time.time()
        inv = _SandboxInvoice(
            reference=ref,
            machine_id=machine_id,
            trade_no=trade_no,
            amount_usd=total,
            bolt11=_fake_bolt11(total, ref),
            provider_invoice_id=f"strike-sim-{ref[:12]}",
            created_at=now,
            expires_at=now + self.expiry_seconds,
            items=items,
        )
        self._invoices[ref] = inv
        self._by_trade_no[trade_no] = ref
        return self._format_invoice(inv)

    def get_invoice(self, reference: str) -> Dict[str, Any]:
        inv = self._require(reference)
        self._refresh_expiry(inv)
        return self._format_invoice(inv)

    def get_invoice_status(self, reference: str) -> Dict[str, Any]:
        inv = self._require(reference)
        self._refresh_expiry(inv)
        remaining = max(0, int(inv.expires_at - time.time()))
        payment = None
        if inv.status == "paid":
            payment = {
                "amount": inv.amount_usd,
                "currency": "USD",
                "settlement": "Strike USD (Sandbox)",
                "completed_at": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime(inv.paid_at)),
            }
        return {
            "data": {
                "reference": inv.reference,
                "trade_no": inv.trade_no,
                "machine_id": inv.machine_id,
                "status": inv.status,
                "status_version": inv.status_version,
                "quote_expiration": time.strftime(
                    "%Y-%m-%dT%H:%M:%SZ", time.gmtime(inv.expires_at)
                ),
                "quote_expiration_in_sec": remaining,
                "payment": payment,
            }
        }

    def cancel_invoice(self, reference: str) -> Dict[str, Any]:
        inv = self._require(reference)
        if inv.status == "paid":
            raise RiverArkAPIError("Cannot cancel a paid invoice.", status=409)
        if inv.status != "cancelled":
            inv.status = "cancelled"
            inv.status_version += 1
        return self.get_invoice_status(reference)

    def simulate_payment(self, reference: str) -> Dict[str, Any]:
        """Sandbox-only helper to settle a pending Lightning invoice."""
        inv = self._require(reference)
        if inv.status in ("cancelled", "timed_out"):
            raise RiverArkAPIError(f"Invoice is already {inv.status}.", status=409)
        inv.status = "paid"
        inv.paid_at = time.time()
        inv.status_version += 1
        return self.get_invoice_status(reference)

    def _require(self, reference: str) -> _SandboxInvoice:
        inv = self._invoices.get(reference)
        if not inv:
            raise RiverArkAPIError("Invoice not found.", status=404)
        return inv

    def _refresh_expiry(self, inv: _SandboxInvoice) -> None:
        if inv.status == "pending" and time.time() >= inv.expires_at:
            inv.status = "timed_out"
            inv.status_version += 1

    def _format_invoice(self, inv: _SandboxInvoice) -> Dict[str, Any]:
        remaining = max(0, int(inv.expires_at - time.time()))
        return {
            "data": {
                "reference": inv.reference,
                "trade_no": inv.trade_no,
                "machine_id": inv.machine_id,
                "currency": "USD",
                "amount": inv.amount_usd,
                "status": inv.status,
                "provider_invoice_id": inv.provider_invoice_id,
                "sandbox": True,
                "metadata": {
                    "bolt11_invoice": inv.bolt11,
                    "quote_expiration": time.strftime(
                        "%Y-%m-%dT%H:%M:%SZ", time.gmtime(inv.expires_at)
                    ),
                    "quote_expiration_in_sec": remaining,
                },
            }
        }
