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
DEFAULT_PLATFORM_FEE_PCT = max(0.0, min(0.50, float(os.environ.get("ADOSIA_PRINT_PLATFORM_FEE_PCT", "0.03") or "0.03")))  # Stripe Connect application_fee_amount for physical prints (default 3%)
STL_PLATFORM_FEE_PCT = max(0.0, min(0.50, float(os.environ.get("ADOSIA_STL_PLATFORM_FEE_PCT", "0.10") or "0.10")))
BILLING_ENTITY_NAME = (os.environ.get("ADOSIA_BILLING_ENTITY", "Adosia (LoboLoco LLC)") or "Adosia (LoboLoco LLC)").strip()
BILLING_THRESHOLD_USD = max(1.0, float(os.environ.get("ADOSIA_BILLING_THRESHOLD_USD", "10.00") or "10.00"))
BILLING_MONTHLY_MIN_USD = max(0.50, float(os.environ.get("ADOSIA_BILLING_MONTHLY_MIN_USD", "1.00") or "1.00"))
BILLING_PAST_DUE_GRACE_SECONDS = 7 * 86400  # 7 days before pausing listings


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

    def _platform_request(self, method: str, endpoint: str, form: Optional[Dict[str, str]] = None) -> Dict[str, Any]:
        """Make a platform-level Stripe API call on Adosia (LoboLoco LLC)'s own Stripe account."""
        headers = {"Authorization": self._auth_header()}
        data_bytes = None
        if form is not None:
            headers["Content-Type"] = "application/x-www-form-urlencoded"
            data_bytes = urlparse.urlencode(form).encode("utf-8")
        req = urlrequest.Request(
            f"{STRIPE_API_BASE}/{endpoint.lstrip('/')}",
            data=data_bytes,
            headers=headers,
            method=method.upper(),
        )
        try:
            with urlrequest.urlopen(req, timeout=self.timeout) as resp:
                return json.loads(resp.read().decode("utf-8"))
        except urlerror.HTTPError as exc:
            err_body = exc.read().decode("utf-8", errors="ignore")
            raise StripeConnectError(f"Stripe API HTTP {exc.code}: {err_body[:240]}", status=exc.code) from exc
        except urlerror.URLError as exc:
            raise StripeConnectError(f"Could not reach Stripe API: {exc.reason}") from exc

    def create_customer(self, email: str, name: str, user_id: str) -> Dict[str, Any]:
        form: Dict[str, str] = {
            "metadata[user_id]": str(user_id),
            "metadata[role]": "designer",
            "metadata[billing_entity]": BILLING_ENTITY_NAME,
        }
        if email:
            form["email"] = email.strip()
        if name:
            form["name"] = name.strip()[:120]
        data = self._platform_request("POST", "customers", form)
        return {"customer_id": str(data.get("id") or ""), "sandbox": False}

    def create_setup_intent(self, customer_id: str, user_id: str) -> Dict[str, Any]:
        form: Dict[str, str] = {
            "customer": customer_id,
            "usage": "off_session",
            "payment_method_types[0]": "card",
            "description": f"{BILLING_ENTITY_NAME} Designer Platform Fee Billing Card",
            "metadata[user_id]": str(user_id),
            "metadata[billing_entity]": BILLING_ENTITY_NAME,
        }
        data = self._platform_request("POST", "setup_intents", form)
        return {
            "setup_intent_id": str(data.get("id") or ""),
            "client_secret": str(data.get("client_secret") or ""),
            "customer_id": customer_id,
            "publishable_key": os.environ.get("STRIPE_PUBLISHABLE_KEY", "").strip(),
            "sandbox": False,
        }

    def get_payment_method(self, payment_method_id: str) -> Dict[str, Any]:
        data = self._platform_request("GET", f"payment_methods/{urlparse.quote(payment_method_id, safe='')}")
        card = data.get("card") or {}
        exp_m = int(card.get("exp_month") or 0)
        exp_y = int(card.get("exp_year") or 0)
        exp_str = f"{exp_m:02d}/{str(exp_y)[-2:]}" if (exp_m and exp_y) else ""
        return {
            "payment_method_id": str(data.get("id") or payment_method_id),
            "brand": str(card.get("brand") or "card").lower(),
            "last4": str(card.get("last4") or "0000"),
            "exp": exp_str,
            "customer_id": str(data.get("customer") or ""),
            "sandbox": False,
        }

    def charge_off_session(
        self,
        customer_id: str,
        payment_method_id: str,
        amount_usd: float,
        invoice_id: str,
        description: str,
        metadata: Optional[Dict[str, str]] = None,
        currency: str = "usd",
    ) -> Dict[str, Any]:
        cur = (currency or "usd").strip().lower() or "usd"
        is_zero_dec = cur in ("jpy", "krw")
        amount_minor = max(50, int(round(float(amount_usd)))) if is_zero_dec else max(50, int(round(float(amount_usd) * 100)))
        form: Dict[str, str] = {
            "amount": str(amount_minor),
            "currency": cur,
            "customer": customer_id,
            "payment_method": payment_method_id,
            "off_session": "true",
            "confirm": "true",
            "description": description[:220],
            "metadata[invoice_id]": invoice_id,
            "metadata[billing_entity]": BILLING_ENTITY_NAME,
            "metadata[billing_type]": "designer_platform_fee",
        }
        for k, v in (metadata or {}).items():
            form[f"metadata[{str(k)[:40]}]"] = str(v)[:450]
        data = self._platform_request("POST", "payment_intents", form)
        return {
            "payment_intent_id": str(data.get("id") or ""),
            "status": str(data.get("status") or "failed"),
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

    def create_customer(self, email: str, name: str, user_id: str) -> Dict[str, Any]:
        return {"customer_id": "cus_sandbox_" + secrets.token_hex(8), "sandbox": True}

    def create_setup_intent(self, customer_id: str, user_id: str) -> Dict[str, Any]:
        seti_id = "seti_sandbox_" + secrets.token_hex(8)
        return {
            "setup_intent_id": seti_id,
            "client_secret": f"{seti_id}_secret_{secrets.token_hex(8)}",
            "customer_id": customer_id,
            "publishable_key": "",
            "sandbox": True,
        }

    def get_payment_method(self, payment_method_id: str) -> Dict[str, Any]:
        return {
            "payment_method_id": payment_method_id or ("pm_sandbox_" + secrets.token_hex(8)),
            "brand": "visa",
            "last4": "4242",
            "exp": "12/29",
            "customer_id": "",
            "sandbox": True,
        }

    def charge_off_session(
        self,
        customer_id: str,
        payment_method_id: str,
        amount_usd: float,
        invoice_id: str,
        description: str,
        metadata: Optional[Dict[str, str]] = None,
        currency: str = "usd",
    ) -> Dict[str, Any]:
        if "fail" in str(payment_method_id or "").lower():
            raise StripeConnectError("Your card was declined (sandbox test failure).", status=402)
        pi_id = "pi_sandbox_bill_" + secrets.token_hex(8)
        return {
            "payment_intent_id": pi_id,
            "status": "succeeded",
            "amount_usd": round(float(amount_usd), 2),
            "currency": (currency or "usd").strip().upper() or "USD",
            "sandbox": True,
        }


def get_stripe_client(stripe_account_id: str = "") -> Any:
    key = os.environ.get("STRIPE_SECRET_KEY", "").strip()
    if key:
        return StripeConnectClient(secret_key=key, stripe_account_id=stripe_account_id)
    return SandboxStripeClient(stripe_account_id=stripe_account_id)
