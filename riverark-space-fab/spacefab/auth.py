"""Zero-dependency Unified Authentication: Signed Session Cookies, Google OAuth 2.0, Email Magic Links & CIP-30 Nonces."""

from __future__ import annotations

import base64
import hashlib
import hmac
import json
import os
import secrets
import smtplib
import time
from email.message import EmailMessage
from pathlib import Path
from typing import Any, Dict, Optional, Tuple
from urllib import parse as urlparse
from urllib import request as urlrequest

SESSION_COOKIE_NAME = "adosia_session"
OAUTH_STATE_COOKIE_NAME = "adosia_oauth_state"
SESSION_TTL_SECONDS = 14 * 24 * 3600  # 14 days
MAGIC_LINK_TTL_SECONDS = 15 * 60      # 15 minutes


def _b64u_encode(raw: bytes) -> str:
    return base64.urlsafe_b64encode(raw).rstrip(b"=").decode("ascii")


def _b64u_decode(text: str) -> bytes:
    pad = "=" * (-len(text) % 4)
    return base64.urlsafe_b64decode((text + pad).encode("ascii"))


class AuthManager:
    """Manages HMAC-signed HttpOnly session cookies, Google OAuth 2.0, and Email Magic Links."""

    def __init__(self, data_dir: Path):
        self.data_dir = Path(data_dir)
        self.data_dir.mkdir(parents=True, exist_ok=True)
        self._secret = self._load_or_create_secret()
        self.google_client_id = (os.environ.get("GOOGLE_CLIENT_ID") or "").strip()
        self.google_client_secret = (os.environ.get("GOOGLE_CLIENT_SECRET") or "").strip()
        self.smtp_host = (os.environ.get("ADOSIA_SMTP_HOST") or "").strip()
        self.smtp_port = int(os.environ.get("ADOSIA_SMTP_PORT") or "587")
        self.smtp_user = (os.environ.get("ADOSIA_SMTP_USER") or "").strip()
        self.smtp_pass = (os.environ.get("ADOSIA_SMTP_PASS") or "").strip()
        self.smtp_from = (os.environ.get("ADOSIA_SMTP_FROM") or "noreply@adosia.io").strip()

    @property
    def google_live(self) -> bool:
        return bool(self.google_client_id and self.google_client_secret)

    @property
    def smtp_live(self) -> bool:
        return bool(self.smtp_host)

    def _load_or_create_secret(self) -> bytes:
        env_secret = (os.environ.get("ADOSIA_SESSION_SECRET") or "").strip()
        if env_secret:
            return env_secret.encode("utf-8")
        secret_file = self.data_dir / "session.secret"
        if secret_file.is_file():
            raw = secret_file.read_text(encoding="utf-8").strip()
            if len(raw) >= 32:
                return raw.encode("utf-8")
        generated = secrets.token_hex(32)
        secret_file.write_text(generated, encoding="utf-8")
        try:
            os.chmod(secret_file, 0o600)
        except OSError:
            pass
        return generated.encode("utf-8")

    # ------------------------------------------------------------------
    # Signed Token / Cookie Primitives
    # ------------------------------------------------------------------

    def sign_payload(self, payload: Dict[str, Any], ttl_seconds: int = SESSION_TTL_SECONDS) -> str:
        body = dict(payload)
        body["exp"] = int(time.time()) + int(ttl_seconds)
        raw = json.dumps(body, separators=(",", ":"), sort_keys=True).encode("utf-8")
        b64 = _b64u_encode(raw)
        sig = hmac.new(self._secret, b64.encode("ascii"), hashlib.sha256).digest()
        return f"{b64}.{_b64u_encode(sig)}"

    def verify_token(self, token: str) -> Optional[Dict[str, Any]]:
        if not token or "." not in token:
            return None
        try:
            b64, sig_b64 = token.split(".", 1)
            expected = hmac.new(self._secret, b64.encode("ascii"), hashlib.sha256).digest()
            actual = _b64u_decode(sig_b64)
            if not hmac.compare_digest(expected, actual):
                return None
            payload = json.loads(_b64u_decode(b64).decode("utf-8"))
            if int(payload.get("exp") or 0) < int(time.time()):
                return None
            return payload
        except Exception:
            return None

    def make_session_cookie(self, user_id: str, secure: bool = False) -> str:
        tok = self.sign_payload({"uid": user_id}, ttl_seconds=SESSION_TTL_SECONDS)
        parts = [
            f"{SESSION_COOKIE_NAME}={tok}",
            "Path=/",
            f"Max-Age={SESSION_TTL_SECONDS}",
            "HttpOnly",
            "SameSite=Lax",
        ]
        if secure:
            parts.append("Secure")
        return "; ".join(parts)

    def clear_session_cookie(self) -> str:
        return f"{SESSION_COOKIE_NAME}=; Path=/; Max-Age=0; HttpOnly; SameSite=Lax"

    def parse_cookie(self, cookie_header: str, name: str) -> str:
        if not cookie_header:
            return ""
        for chunk in cookie_header.split(";"):
            if "=" not in chunk:
                continue
            k, v = chunk.split("=", 1)
            if k.strip() == name:
                return v.strip()
        return ""

    def extract_session_user_id(self, cookie_header: str) -> Optional[str]:
        tok = self.parse_cookie(cookie_header, SESSION_COOKIE_NAME)
        payload = self.verify_token(tok)
        if not payload:
            return None
        uid = str(payload.get("uid") or "").strip()
        return uid or None

    # ------------------------------------------------------------------
    # Google OAuth 2.0 Authorization Code Flow
    # ------------------------------------------------------------------

    def build_google_auth_url(self, redirect_uri: str, intended_role: str = "buyer") -> Tuple[str, str]:
        nonce = secrets.token_urlsafe(18)
        state_tok = self.sign_payload({"n": nonce, "role": intended_role}, ttl_seconds=600)
        params = urlparse.urlencode(
            {
                "client_id": self.google_client_id,
                "redirect_uri": redirect_uri,
                "response_type": "code",
                "scope": "openid email profile",
                "state": state_tok,
                "prompt": "select_account",
            }
        )
        state_cookie = f"{OAUTH_STATE_COOKIE_NAME}={state_tok}; Path=/; Max-Age=600; HttpOnly; SameSite=Lax"
        return f"https://accounts.google.com/o/oauth2/v2/auth?{params}", state_cookie

    def verify_google_callback(
        self, code: str, state_param: str, cookie_header: str, redirect_uri: str
    ) -> Tuple[Dict[str, Any], str]:
        cookie_state = self.parse_cookie(cookie_header, OAUTH_STATE_COOKIE_NAME)
        if not state_param or not cookie_state or not hmac.compare_digest(state_param, cookie_state):
            raise ValueError("OAuth state mismatch - please retry Sign in with Google.")
        parsed_state = self.verify_token(state_param)
        if not parsed_state:
            raise ValueError("OAuth state expired - please retry Sign in with Google.")

        form = urlparse.urlencode(
            {
                "code": code,
                "client_id": self.google_client_id,
                "client_secret": self.google_client_secret,
                "redirect_uri": redirect_uri,
                "grant_type": "authorization_code",
            }
        ).encode("utf-8")
        req = urlrequest.Request(
            "https://oauth2.googleapis.com/token",
            data=form,
            headers={"Content-Type": "application/x-www-form-urlencoded", "Accept": "application/json"},
            method="POST",
        )
        with urlrequest.urlopen(req, timeout=15) as resp:
            tok_data = json.loads(resp.read().decode("utf-8"))
        access_token = str(tok_data.get("access_token") or "")
        if not access_token:
            raise ValueError("Google token exchange did not return an access_token.")

        ureq = urlrequest.Request(
            "https://openidconnect.googleapis.com/v1/userinfo",
            headers={"Authorization": f"Bearer {access_token}", "Accept": "application/json"},
        )
        with urlrequest.urlopen(ureq, timeout=15) as uresp:
            profile = json.loads(uresp.read().decode("utf-8"))
        if not profile.get("email"):
            raise ValueError("Google profile did not include an email address.")
        return profile, str(parsed_state.get("role") or "buyer")

    # ------------------------------------------------------------------
    # Passwordless Email Magic Links & Cardano Wallet Binding Nonces
    # ------------------------------------------------------------------

    @staticmethod
    def generate_magic_token() -> Tuple[str, str]:
        raw = secrets.token_urlsafe(32)
        digest = hashlib.sha256(raw.encode("utf-8")).hexdigest()
        return raw, digest

    @staticmethod
    def hash_magic_token(raw: str) -> str:
        return hashlib.sha256((raw or "").strip().encode("utf-8")).hexdigest()

    def send_magic_email(self, to_email: str, verify_url: str) -> bool:
        if not self.smtp_live:
            return False
        msg = EmailMessage()
        msg["Subject"] = "Your Adosia Space Fab Sign-In Link"
        msg["From"] = self.smtp_from
        msg["To"] = to_email
        msg.set_content(
            "Click the link below to sign in to Adosia Space Fab (valid for 15 minutes):\n\n"
            f"{verify_url}\n\n"
            "If you did not request this link, you can safely ignore this email."
        )
        with smtplib.SMTP(self.smtp_host, self.smtp_port, timeout=12) as smtp:
            smtp.starttls()
            if self.smtp_user:
                smtp.login(self.smtp_user, self.smtp_pass)
            smtp.send_message(msg)
        return True

    def create_wallet_challenge(self, user_id: str) -> Dict[str, Any]:
        nonce = secrets.token_hex(16)
        tok = self.sign_payload({"uid": user_id, "wallet_nonce": nonce}, ttl_seconds=600)
        return {
            "challenge_token": tok,
            "message": f"Adosia Space Fab Operator Verification\nUser: {user_id}\nNonce: {nonce}",
            "expires_in_seconds": 600,
        }
