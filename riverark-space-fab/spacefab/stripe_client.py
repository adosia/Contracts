"""Zero-dependency Stripe Connect Direct Charge client + dual-rail USD pricing helpers.

When STRIPE_SECRET_KEY is configured and a Printer Operator has linked their own
Stripe Connect account (`acct_...`), card / Apple Pay payments settle as Direct
Charges straight onto the Operator's Stripe balance (zero MTLs for Adosia/riverArk),
with an optional Stripe-native `application_fee_amount` for platform SaaS / RA licensing.

When STRIPE_SECRET_KEY is unset, SandboxStripeClient runs locally so operators and
buyers can test end-to-end Visa / Apple Pay checkout immediately without API keys.
"""

from __future__ import annotations

import base64
import json
import os
import secrets
from typing import Any, Dict, Optional
from urllib import error as urlerror
from urllib import parse as urlparse
from urllib import request as urlrequest

STRIPE_API_BASE = "https://api.stripe.com/v1"
CARD_SURCHARGE_PCT = 0.02          # +2% credit / debit card fee
CARD_FIXED_FEE_USD = 1.00          # +$1.00 flat card & chargeback protection fee
RIVERARK_DISCOUNT_PCT = 0.02       # -2% instant buyer discount for Bitcoin / riverArk (offsets Strike/Cash App 1% + rewards buyer)
RIVERARK_PLATFORM_FEE_PCT = 0.01   # 1% riverArk platform fee
DEFAULT_PLATFORM_FEE_PCT = 0.03    # Optional Stripe Connect application_fee_amount (3%)


def compute_dual_rail_pricing(
    base_total_usd: float,
    ra_creator_fee_waiver_usd: float = 0.0,
) -> Dict[str, Any]:
    """Compute transparent dual-rail totals: Credit Card (+2% + $1.00) vs Bitcoin/riverArk (-2% + free RA creator fee)."""
    base = round(max(0.50, float(base_total_usd)), 2)
    waiver = round(max(0.0, min(base - 0.50, float(ra_creator_fee_waiver_usd or 0.0))), 2)
    card_fee = round(CARD_FIXED_FEE_USD + base * CARD_SURCHARGE_PCT, 2)
    card_total = round(base + card_fee, 2)
    discountable = max(0.50, base - waiver)
    riverark_discount = round(discountable * RIVERARK_DISCOUNT_PCT, 2)
    riverark_total = round(max(0.50, base - waiver - riverark_discount), 2)
    riverark_savings = round(max(0.0, card_total - riverark_total), 2)
    return {
        "base_usd": base,
        "card_surcharge_pct": 2,
        "card_fixed_fee_usd": CARD_FIXED_FEE_USD,
        "card_processing_usd": card_fee,
        "card_total_usd": card_total,
        "riverark_discount_pct": 2,
        "riverark_discount_usd": riverark_discount,
        "ra_creator_fee_waiver_usd": waiver,
        "riverark_rail_fee_usd": 0.0,
        "riverark_total_usd": riverark_total,
        "riverark_savings_usd": riverark_savings,
    }


class StripeConnectError(RuntimeError):
    def __init__(self, message: str, status: int = 0):
        super().__init__(message)
        self.status = status


class StripeConnectClient:
    """Minimal zero-dep Stripe Connect Direct Charge client."""

    def __init__(self, secret_key: str, stripe_account_id: str = "", timeout: int = 20):
        self.secret_key = secret_key.strip()
        self.stripe_account_id = stripe_account_id.strip()
        self.timeout = timeout

    def _auth_header(self) -> str:
        tok = base64.b64encode(f"{self.secret_key}:".encode("utf-8")).decode("ascii")
        return f"Basic {tok}"

    def create_payment_intent(
        self,
        amount_usd: float,
        order_id: str,
        description: str,
        application_fee_usd: float = 0.0,
        currency: str = "usd",
    ) -> Dict[str, Any]:
        cur = (currency or "usd").strip().lower() or "usd"
        is_zero_dec = cur in ("jpy", "krw")
        amount_minor = max(50, int(round(float(amount_usd)))) if is_zero_dec else max(50, int(round(float(amount_usd) * 100)))
        form: Dict[str, str] = {
            "amount": str(amount_minor),
            "currency": cur,
            "automatic_payment_methods[enabled]": "true",
            "description": description[:220],
            "metadata[order_id]": order_id,
            "metadata[platform]": "adosia-space-fab",
        }
        if self.stripe_account_id and application_fee_usd > 0:
            fee_minor = max(1, int(round(float(application_fee_usd)))) if is_zero_dec else max(1, int(round(float(application_fee_usd) * 100)))
            form["application_fee_amount"] = str(min(fee_minor, max(1, amount_minor - 10)))

        body = urlparse.urlencode(form).encode("utf-8")
        headers = {
            "Authorization": self._auth_header(),
            "Content-Type": "application/x-www-form-urlencoded",
        }
        if self.stripe_account_id:
            headers["Stripe-Account"] = self.stripe_account_id

        req = urlrequest.Request(
            f"{STRIPE_API_BASE}/payment_intents",
            data=body,
            headers=headers,
            method="POST",
        )
        try:
            with urlrequest.urlopen(req, timeout=self.timeout) as resp:
                data = json.loads(resp.read().decode("utf-8"))
        except urlerror.HTTPError as exc:
            err_body = exc.read().decode("utf-8", errors="ignore")
            raise StripeConnectError(f"Stripe API HTTP {exc.code}: {err_body[:240]}", status=exc.code) from exc
        except urlerror.URLError as exc:
            raise StripeConnectError(f"Could not reach Stripe API: {exc.reason}") from exc

        return {
            "payment_intent_id": data.get("id", ""),
            "client_secret": data.get("client_secret", ""),
            "status": data.get("status", "requires_payment_method"),
            "stripe_account_id": self.stripe_account_id,
            "amount_usd": round(float(amount_usd), 2),
            "currency": cur.upper(),
            "sandbox": False,
        }


class SandboxStripeClient:
    """Offline test-mode Visa / Mastercard / Apple Pay simulator."""

    def __init__(self, stripe_account_id: str = ""):
        self.stripe_account_id = stripe_account_id.strip() or "acct_sandbox_operator"

    def create_payment_intent(
        self,
        amount_usd: float,
        order_id: str,
        description: str,
        application_fee_usd: float = 0.0,
        currency: str = "usd",
    ) -> Dict[str, Any]:
        pi_id = "pi_sandbox_" + secrets.token_hex(10)
        return {
            "payment_intent_id": pi_id,
            "currency": (currency or "usd").strip().upper() or "USD",
            "client_secret": f"{pi_id}_secret_{secrets.token_hex(8)}",
            "status": "succeeded",
            "stripe_account_id": self.stripe_account_id,
            "amount_usd": round(float(amount_usd), 2),
            "application_fee_usd": round(float(application_fee_usd), 2),
            "sandbox": True,
        }


def get_stripe_client(stripe_account_id: str = "") -> Any:
    key = os.environ.get("STRIPE_SECRET_KEY", "").strip()
    if key:
        return StripeConnectClient(secret_key=key, stripe_account_id=stripe_account_id)
    return SandboxStripeClient(stripe_account_id=stripe_account_id)
