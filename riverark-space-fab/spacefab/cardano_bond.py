"""Cardano ADA Printer Bond, CIP-68 Reputation, and Ed25519 Shipping Oracle.

Produces Ed25519 signatures over the EXACT v2 domain-separated byte sequences
verified on-chain by `printer-bond/validators/printer_bond.ak` and
`printer-bond/validators/test_print_pool.ak` (Plutus V3):

  shipment_message (v2):
    "ADOSIA:SHIP:v2|" || policy_id_28b || "|" || ref_name_32b || "|" || machine_id || "|" || be64(nonce) || "|" || be64(count) || "|" || be64(expires_at) || "|" || batch_hash_32b

  slash_message (v2):
    "ADOSIA:SLASH:v2|" || policy_id_28b || "|" || ref_name_32b || "|" || machine_id || "|" || be64(nonce) || "|" || be64(slash_lovelace) || "|" || be64(expires_at) || "|" || order_hash_32b
"""

from __future__ import annotations

import hashlib
import json
import os
import struct
from pathlib import Path
from typing import Any, Dict, Optional
from urllib import request as urlrequest

from cryptography.exceptions import InvalidSignature
from cryptography.hazmat.primitives.asymmetric.ed25519 import (
    Ed25519PrivateKey,
    Ed25519PublicKey,
)
from cryptography.hazmat.primitives.serialization import (
    Encoding,
    NoEncryption,
    PrivateFormat,
    PublicFormat,
)

import time

LOVELACE_PER_ADA = 1_000_000
MIN_BOND_ADA = 200.0
DEFAULT_ADA_USD = 0.65
COOLDOWN_SECONDS = 7 * 24 * 3600  # 7 days (604_800_000 ms in printer_bond.ak)
DEFAULT_VOUCHER_TTL_MS = 72 * 3600 * 1000  # 72h default oracle signature expiry
ZERO_POLICY_ID = b"\x00" * 28
ZERO_REF_NAME = b"\x00" * 32


def _norm_fixed_bytes(val: Any, length: int, default: bytes) -> bytes:
    if val is None or val == "" or val == b"":
        return default
    if isinstance(val, (bytes, bytearray)):
        b = bytes(val)
    else:
        clean = str(val).strip().lower().removeprefix("0x")
        b = bytes.fromhex(clean) if clean else default
    if len(b) != length:
        raise ValueError(f"Expected {length} bytes, got {len(b)}")
    return b


def shipment_message(
    machine_id: str,
    nonce: int,
    count: int,
    batch_hash: bytes,
    policy_id: bytes = ZERO_POLICY_ID,
    ref_name: bytes = ZERO_REF_NAME,
    expires_at: int = 0,
) -> bytes:
    if len(batch_hash) != 32:
        raise ValueError("batch_hash must be 32 bytes")
    pol = _norm_fixed_bytes(policy_id, 28, ZERO_POLICY_ID)
    ref = _norm_fixed_bytes(ref_name, 32, ZERO_REF_NAME)
    return (
        b"ADOSIA:SHIP:v2|"
        + pol
        + b"|"
        + ref
        + b"|"
        + machine_id.encode("utf-8")
        + b"|"
        + struct.pack(">Q", nonce)
        + b"|"
        + struct.pack(">Q", count)
        + b"|"
        + struct.pack(">Q", int(expires_at))
        + b"|"
        + batch_hash
    )


def slash_message(
    machine_id: str,
    nonce: int,
    slash_lovelace: int,
    order_hash: bytes,
    policy_id: bytes = ZERO_POLICY_ID,
    ref_name: bytes = ZERO_REF_NAME,
    expires_at: int = 0,
) -> bytes:
    if len(order_hash) != 32:
        raise ValueError("order_hash must be 32 bytes")
    pol = _norm_fixed_bytes(policy_id, 28, ZERO_POLICY_ID)
    ref = _norm_fixed_bytes(ref_name, 32, ZERO_REF_NAME)
    return (
        b"ADOSIA:SLASH:v2|"
        + pol
        + b"|"
        + ref
        + b"|"
        + machine_id.encode("utf-8")
        + b"|"
        + struct.pack(">Q", nonce)
        + b"|"
        + struct.pack(">Q", slash_lovelace)
        + b"|"
        + struct.pack(">Q", int(expires_at))
        + b"|"
        + order_hash
    )


def shipment_royalty_message(
    machine_id: str,
    nonce: int,
    count: int,
    designer_pkh: bytes,
    royalty_lovelace: int,
    oracle_fee_pkh: bytes,
    oracle_fee_lovelace: int,
    batch_hash: bytes,
    policy_id: bytes = ZERO_POLICY_ID,
    ref_name: bytes = ZERO_REF_NAME,
    expires_at: int = 0,
    treasury_lovelace: int = 0,
    min_tx_fee_lovelace: int = 0,
) -> bytes:
    if len(designer_pkh) != 28:
        raise ValueError("designer_pkh must be 28 bytes")
    if len(oracle_fee_pkh) != 28:
        raise ValueError("oracle_fee_pkh must be 28 bytes")
    if len(batch_hash) != 32:
        raise ValueError("batch_hash must be 32 bytes")
    if int(treasury_lovelace) < 0:
        raise ValueError("treasury_lovelace must be >= 0")
    if int(min_tx_fee_lovelace) < 0:
        raise ValueError("min_tx_fee_lovelace must be >= 0")
    pol = _norm_fixed_bytes(policy_id, 28, ZERO_POLICY_ID)
    ref = _norm_fixed_bytes(ref_name, 32, ZERO_REF_NAME)
    return (
        b"ADOSIA:SHIPROYALTY:v3|"
        + pol
        + b"|"
        + ref
        + b"|"
        + machine_id.encode("utf-8")
        + b"|"
        + struct.pack(">Q", nonce)
        + b"|"
        + struct.pack(">Q", count)
        + b"|"
        + designer_pkh
        + b"|"
        + struct.pack(">Q", royalty_lovelace)
        + b"|"
        + oracle_fee_pkh
        + b"|"
        + struct.pack(">Q", oracle_fee_lovelace)
        + b"|"
        + struct.pack(">Q", int(treasury_lovelace))
        + b"|"
        + struct.pack(">Q", int(min_tx_fee_lovelace))
        + b"|"
        + struct.pack(">Q", int(expires_at))
        + b"|"
        + batch_hash
    )


def moonpay_ada_topup_url(wallet_address: str, default_usd: int = 50) -> str:
    """Build a direct non-custodial MoonPay ADA onramp URL pre-filled with the operator's wallet."""
    from urllib.parse import urlencode

    params = {
        "currencyCode": "ada",
        "baseCurrencyCode": "usd",
        "baseCurrencyAmount": str(max(20, int(default_usd))),
    }
    if wallet_address and wallet_address.strip():
        params["walletAddress"] = wallet_address.strip()
    return f"https://buy.moonpay.com/?{urlencode(params)}"


def reprint_bounty_message(
    machine_id: str,
    nonce: int,
    bounty_lovelace: int,
    treasury_lovelace: int,
    backup_operator_pkh: bytes,
    order_hash: bytes,
    policy_id: bytes = ZERO_POLICY_ID,
    ref_name: bytes = ZERO_REF_NAME,
    expires_at: int = 0,
) -> bytes:
    if len(backup_operator_pkh) != 28:
        raise ValueError("backup_operator_pkh must be 28 bytes")
    if len(order_hash) != 32:
        raise ValueError("order_hash must be 32 bytes")
    pol = _norm_fixed_bytes(policy_id, 28, ZERO_POLICY_ID)
    ref = _norm_fixed_bytes(ref_name, 32, ZERO_REF_NAME)
    return (
        b"ADOSIA:REPRINT:v2|"
        + pol
        + b"|"
        + ref
        + b"|"
        + machine_id.encode("utf-8")
        + b"|"
        + struct.pack(">Q", nonce)
        + b"|"
        + struct.pack(">Q", bounty_lovelace)
        + b"|"
        + struct.pack(">Q", treasury_lovelace)
        + b"|"
        + backup_operator_pkh
        + b"|"
        + struct.pack(">Q", int(expires_at))
        + b"|"
        + order_hash
    )


def hash32(text: str) -> bytes:
    return hashlib.blake2b(text.encode("utf-8"), digest_size=32).digest()


def compute_order_cap_usd(
    bond_lovelace: int,
    ada_usd: float,
    jobs_completed: int,
    jobs_missed: int,
    status: str = "Active",
) -> Dict[str, Any]:
    """Compute a printer's safe active unshipped USD order cap from ADA bond + CIP-68 rep."""
    bond_ada = bond_lovelace / LOVELACE_PER_ADA
    bond_usd = round(bond_ada * ada_usd, 2)

    if status != "Active" or bond_ada < MIN_BOND_ADA:
        return {
            "bond_ada": round(bond_ada, 2),
            "bond_usd": bond_usd,
            "tier": "Inactive" if status != "Active" else "Underbonded",
            "cap_ratio": 0.0,
            "max_active_usd": 0.0,
        }

    # Reputation multiplier: starts at 40% of ADA bond value, scales up to 80%
    # for proven printers with zero misses; penalized sharply on missed ships.
    base_ratio = 0.40
    if jobs_completed >= 50 and jobs_missed == 0:
        tier = "Platinum Bonded"
        ratio = 0.80
    elif jobs_completed >= 10 and jobs_missed == 0:
        tier = "Verified Bonded"
        ratio = 0.60
    elif jobs_missed > 0:
        tier = "Probation Bonded"
        ratio = max(0.15, base_ratio - 0.10 * jobs_missed)
    else:
        tier = "Bonded"
        ratio = base_ratio

    return {
        "bond_ada": round(bond_ada, 2),
        "bond_usd": bond_usd,
        "tier": tier,
        "cap_ratio": round(ratio, 2),
        "max_active_usd": round(bond_usd * ratio, 2),
    }


class Ed25519ShippingOracle:
    """Signs carrier-verified shipment & missed-deadline attestations for Plutus V3."""

    def __init__(self, private_key: Ed25519PrivateKey):
        self._sk = private_key
        self._pk = private_key.public_key()

    @classmethod
    def from_hex_seed(cls, hex_seed: str) -> "Ed25519ShippingOracle":
        raw = bytes.fromhex(hex_seed.strip())
        return cls(Ed25519PrivateKey.from_private_bytes(raw))

    @classmethod
    def load_or_create(cls, key_path: Path) -> "Ed25519ShippingOracle":
        env_seed = os.environ.get("ADOSIA_ORACLE_SEED_HEX", "").strip()
        if env_seed:
            return cls.from_hex_seed(env_seed)
        if key_path.is_file():
            return cls.from_hex_seed(key_path.read_text(encoding="utf-8").strip())
        key_path.parent.mkdir(parents=True, exist_ok=True)
        sk = Ed25519PrivateKey.generate()
        raw = sk.private_bytes(Encoding.Raw, PrivateFormat.Raw, NoEncryption())
        key_path.write_text(raw.hex() + "\n", encoding="utf-8")
        try:
            os.chmod(key_path, 0o600)
        except OSError:
            pass
        return cls(sk)

    @property
    def vkey_hex(self) -> str:
        return self._pk.public_bytes(Encoding.Raw, PublicFormat.Raw).hex()

    def sign_shipment(
        self,
        machine_id: str,
        nonce: int,
        count: int,
        batch_hash: bytes,
        policy_id: Any = ZERO_POLICY_ID,
        ref_name: Any = ZERO_REF_NAME,
        expires_at: Optional[int] = None,
    ) -> Dict[str, Any]:
        exp_ms = int(expires_at) if expires_at is not None else int(time.time() * 1000) + DEFAULT_VOUCHER_TTL_MS
        pol = _norm_fixed_bytes(policy_id, 28, ZERO_POLICY_ID)
        ref = _norm_fixed_bytes(ref_name, 32, ZERO_REF_NAME)
        msg = shipment_message(machine_id, nonce, count, batch_hash, policy_id=pol, ref_name=ref, expires_at=exp_ms)
        sig = self._sk.sign(msg)
        return {
            "kind": "RecordShipments",
            "oracle_vkey": self.vkey_hex,
            "policy_id": pol.hex(),
            "ref_name": ref.hex(),
            "machine_id": machine_id,
            "nonce": nonce,
            "count": count,
            "expires_at": exp_ms,
            "batch_hash": batch_hash.hex(),
            "message_hex": msg.hex(),
            "signature_hex": sig.hex(),
            "aiken_redeemer": {
                "constructor": 1,
                "fields": [
                    {"int": count},
                    {"bytes": batch_hash.hex()},
                    {"int": exp_ms},
                    {"bytes": sig.hex()},
                ],
            },
        }

    def sign_shipment_with_royalty(
        self,
        machine_id: str,
        nonce: int,
        count: int,
        batch_hash: bytes,
        designer_pkh_hex: str,
        royalty_lovelace: int,
        oracle_fee_pkh_hex: str,
        oracle_fee_lovelace: int,
        tx_metadata_6810: Optional[Dict[str, Any]] = None,
        policy_id: Any = ZERO_POLICY_ID,
        ref_name: Any = ZERO_REF_NAME,
        expires_at: Optional[int] = None,
        treasury_lovelace: int = 0,
        min_tx_fee_lovelace: int = 0,
    ) -> Dict[str, Any]:
        exp_ms = int(expires_at) if expires_at is not None else int(time.time() * 1000) + DEFAULT_VOUCHER_TTL_MS
        pol = _norm_fixed_bytes(policy_id, 28, ZERO_POLICY_ID)
        ref = _norm_fixed_bytes(ref_name, 32, ZERO_REF_NAME)
        designer_bytes = bytes.fromhex(designer_pkh_hex)
        oracle_bytes = bytes.fromhex(oracle_fee_pkh_hex)
        tr_ll = max(0, int(treasury_lovelace))
        min_fee_ll = max(0, int(min_tx_fee_lovelace))
        msg = shipment_royalty_message(
            machine_id=machine_id,
            nonce=nonce,
            count=count,
            designer_pkh=designer_bytes,
            royalty_lovelace=royalty_lovelace,
            oracle_fee_pkh=oracle_bytes,
            oracle_fee_lovelace=oracle_fee_lovelace,
            batch_hash=batch_hash,
            policy_id=pol,
            ref_name=ref,
            expires_at=exp_ms,
            treasury_lovelace=tr_ll,
            min_tx_fee_lovelace=min_fee_ll,
        )
        sig = self._sk.sign(msg)
        return {
            "kind": "RecordShipmentWithRoyalty",
            "oracle_vkey": self.vkey_hex,
            "policy_id": pol.hex(),
            "ref_name": ref.hex(),
            "machine_id": machine_id,
            "nonce": nonce,
            "count": count,
            "expires_at": exp_ms,
            "batch_hash": batch_hash.hex(),
            "designer_pkh": designer_pkh_hex,
            "royalty_lovelace": royalty_lovelace,
            "royalty_ada": round(royalty_lovelace / LOVELACE_PER_ADA, 6),
            "oracle_fee_pkh": oracle_fee_pkh_hex,
            "oracle_fee_lovelace": oracle_fee_lovelace,
            "oracle_fee_ada": round(oracle_fee_lovelace / LOVELACE_PER_ADA, 6),
            "treasury_lovelace": tr_ll,
            "treasury_ada": round(tr_ll / LOVELACE_PER_ADA, 6),
            "min_tx_fee_lovelace": min_fee_ll,
            "min_tx_fee_ada": round(min_fee_ll / LOVELACE_PER_ADA, 6),
            "tx_metadata_6810": tx_metadata_6810 or {},
            "message_hex": msg.hex(),
            "signature_hex": sig.hex(),
            "aiken_redeemer": {
                "constructor": 2,
                "fields": [
                    {"int": count},
                    {"bytes": batch_hash.hex()},
                    {"bytes": designer_pkh_hex},
                    {"int": royalty_lovelace},
                    {"bytes": oracle_fee_pkh_hex},
                    {"int": oracle_fee_lovelace},
                    {"int": tr_ll},
                    {"int": min_fee_ll},
                    {"int": exp_ms},
                    {"bytes": sig.hex()},
                ],
            },
        }

    def sign_slash(
        self,
        machine_id: str,
        nonce: int,
        slash_lovelace: int,
        order_hash: bytes,
        policy_id: Any = ZERO_POLICY_ID,
        ref_name: Any = ZERO_REF_NAME,
        expires_at: Optional[int] = None,
    ) -> Dict[str, Any]:
        exp_ms = int(expires_at) if expires_at is not None else int(time.time() * 1000) + DEFAULT_VOUCHER_TTL_MS
        pol = _norm_fixed_bytes(policy_id, 28, ZERO_POLICY_ID)
        ref = _norm_fixed_bytes(ref_name, 32, ZERO_REF_NAME)
        msg = slash_message(machine_id, nonce, slash_lovelace, order_hash, policy_id=pol, ref_name=ref, expires_at=exp_ms)
        sig = self._sk.sign(msg)
        return {
            "kind": "Slash",
            "oracle_vkey": self.vkey_hex,
            "policy_id": pol.hex(),
            "ref_name": ref.hex(),
            "machine_id": machine_id,
            "nonce": nonce,
            "slash_lovelace": slash_lovelace,
            "expires_at": exp_ms,
            "order_hash": order_hash.hex(),
            "message_hex": msg.hex(),
            "signature_hex": sig.hex(),
            "aiken_redeemer": {
                "constructor": 3,
                "fields": [
                    {"bytes": order_hash.hex()},
                    {"int": slash_lovelace},
                    {"int": exp_ms},
                    {"bytes": sig.hex()},
                ],
            },
        }

    def sign_reprint_bounty(
        self,
        machine_id: str,
        nonce: int,
        bounty_lovelace: int,
        treasury_lovelace: int,
        backup_operator_pkh_hex: str,
        order_hash: bytes,
        policy_id: Any = ZERO_POLICY_ID,
        ref_name: Any = ZERO_REF_NAME,
        expires_at: Optional[int] = None,
    ) -> Dict[str, Any]:
        exp_ms = int(expires_at) if expires_at is not None else int(time.time() * 1000) + DEFAULT_VOUCHER_TTL_MS
        pol = _norm_fixed_bytes(policy_id, 28, ZERO_POLICY_ID)
        ref = _norm_fixed_bytes(ref_name, 32, ZERO_REF_NAME)
        backup_bytes = bytes.fromhex(backup_operator_pkh_hex)
        msg = reprint_bounty_message(
            machine_id=machine_id,
            nonce=nonce,
            bounty_lovelace=bounty_lovelace,
            treasury_lovelace=treasury_lovelace,
            backup_operator_pkh=backup_bytes,
            order_hash=order_hash,
            policy_id=pol,
            ref_name=ref,
            expires_at=exp_ms,
        )
        sig = self._sk.sign(msg)
        return {
            "kind": "SlashToReprintBounty",
            "oracle_vkey": self.vkey_hex,
            "policy_id": pol.hex(),
            "ref_name": ref.hex(),
            "machine_id": machine_id,
            "nonce": nonce,
            "bounty_lovelace": bounty_lovelace,
            "treasury_lovelace": treasury_lovelace,
            "backup_operator_pkh": backup_operator_pkh_hex,
            "expires_at": exp_ms,
            "order_hash": order_hash.hex(),
            "message_hex": msg.hex(),
            "signature_hex": sig.hex(),
            "aiken_redeemer": {
                "constructor": 4,
                "fields": [
                    {"bytes": order_hash.hex()},
                    {"int": bounty_lovelace},
                    {"int": treasury_lovelace},
                    {"bytes": backup_operator_pkh_hex},
                    {"int": exp_ms},
                    {"bytes": sig.hex()},
                ],
            },
        }

    def sign_test_print_claim(
        self,
        operator_pkh_hex: str,
        utxo_tx_hash_hex: str,
        utxo_output_index: int,
        reward_lovelace: int,
        evidence_sha256_hex: str,
        script_hash_hex: str = "",
        expires_at: Optional[int] = None,
        asset_policy_id_hex: str = "",
        asset_name_hex: str = "",
    ) -> Dict[str, Any]:
        """Sign an Ed25519 Test-Print Bounty Claim voucher (v2 ADA / v3 Native Asset, matching test_print_pool.ak)."""
        exp_ms = int(expires_at) if expires_at is not None else int(time.time() * 1000) + DEFAULT_VOUCHER_TTL_MS
        sh_clean = (script_hash_hex or ("0" * 56)).strip().lower()
        if len(sh_clean) != 56:
            sh_clean = hashlib.blake2b(sh_clean.encode("utf-8"), digest_size=28).hexdigest()
        pkh_clean = (operator_pkh_hex or ("0" * 56)).strip().lower()
        if len(pkh_clean) != 56:
            pkh_clean = hashlib.blake2b(pkh_clean.encode("utf-8"), digest_size=28).hexdigest()
        txh_clean = (utxo_tx_hash_hex or ("0" * 64)).strip().lower()
        if len(txh_clean) != 64:
            txh_clean = hashlib.sha256(txh_clean.encode("utf-8")).hexdigest()
        ev_clean = (evidence_sha256_hex or ("0" * 64)).strip().lower()
        if len(ev_clean) != 64:
            ev_clean = hashlib.sha256(ev_clean.encode("utf-8")).hexdigest()
        pol_clean = str(asset_policy_id_hex or "").strip().lower()
        an_clean = str(asset_name_hex or "").strip().lower()
        is_native = bool(pol_clean or an_clean)
        if is_native:
            msg = (
                b"TEST_PRINT_CLAIM:v3|"
                + bytes.fromhex(sh_clean)
                + b"|"
                + bytes.fromhex(txh_clean)
                + b"|"
                + int(utxo_output_index).to_bytes(4, "big")
                + b"|"
                + bytes.fromhex(pkh_clean)
                + b"|"
                + bytes.fromhex(pol_clean)
                + b"|"
                + bytes.fromhex(an_clean)
                + b"|"
                + int(reward_lovelace).to_bytes(8, "big")
                + b"|"
                + int(exp_ms).to_bytes(8, "big")
                + b"|"
                + bytes.fromhex(ev_clean)
            )
        else:
            msg = (
                b"TEST_PRINT_CLAIM:v2|"
                + bytes.fromhex(sh_clean)
                + b"|"
                + bytes.fromhex(txh_clean)
                + b"|"
                + int(utxo_output_index).to_bytes(4, "big")
                + b"|"
                + bytes.fromhex(pkh_clean)
                + b"|"
                + int(reward_lovelace).to_bytes(8, "big")
                + b"|"
                + int(exp_ms).to_bytes(8, "big")
                + b"|"
                + bytes.fromhex(ev_clean)
            )
        sig = self._sk.sign(msg)
        return {
            "kind": "ClaimTestPrintBounty",
            "version": "v3" if is_native else "v2",
            "oracle_vkey": self.vkey_hex,
            "script_hash": sh_clean,
            "utxo_tx_hash": txh_clean,
            "utxo_output_index": int(utxo_output_index),
            "operator_pkh": pkh_clean,
            "asset_policy_id": pol_clean,
            "asset_name_hex": an_clean,
            "reward_lovelace": reward_lovelace,
            "expires_at": exp_ms,
            "evidence_hash": ev_clean,
            "message_hex": msg.hex(),
            "signature_hex": sig.hex(),
            "aiken_redeemer": {
                "constructor": 1,
                "fields": [
                    {"bytes": pkh_clean},
                    {"int": reward_lovelace},
                    {"bytes": ev_clean},
                    {"int": exp_ms},
                    {"bytes": sig.hex()},
                ],
            },
        }

    @staticmethod
    def verify(vkey_hex: str, message_hex: str, signature_hex: str) -> bool:
        try:
            pk = Ed25519PublicKey.from_public_bytes(bytes.fromhex(vkey_hex))
            pk.verify(bytes.fromhex(signature_hex), bytes.fromhex(message_hex))
            return True
        except (InvalidSignature, ValueError):
            return False


from .cardano_cbor import decode_printer_datum_cbor

CIP68_REF_PREFIX = "000643b0"

KOIOS_URLS = {
    "mainnet": "https://api.koios.rest/api/v1",
    "preprod": "https://preprod.koios.rest/api/v1",
    "preview": "https://preview.koios.rest/api/v1",
}


def fetch_bond_utxos(
    script_address: str,
    provider: str = "koios",
    network: str = "preprod",
    api_key: Optional[str] = None,
    endpoint_url: Optional[str] = None,
) -> list:
    """Self-sovereign read-only Cardano UTxO lookup (Koios or self-hosted Kupo).

    Defaults to Koios (decentralized community Cardano API; works without an API key)
    and supports self-hosted Kupo (`KUPO_URL`) for zero third-party dependency.
    """
    prov = (provider or os.environ.get("CARDANO_PROVIDER") or "koios").strip().lower()
    net = (network or os.environ.get("CARDANO_NETWORK") or "preprod").strip().lower()
    if not script_address:
        return []

    if prov == "koios":
        base = (endpoint_url or os.environ.get("KOIOS_URL") or KOIOS_URLS.get(net, KOIOS_URLS["preprod"])).rstrip("/")
        token = api_key or os.environ.get("KOIOS_API_KEY", "").strip()
        headers = {"Content-Type": "application/json", "Accept": "application/json"}
        if token:
            headers["Authorization"] = f"Bearer {token}"
        body = json.dumps({"_addresses": [script_address], "_extended": True}).encode("utf-8")
        req = urlrequest.Request(f"{base}/address_utxos", data=body, headers=headers, method="POST")
        with urlrequest.urlopen(req, timeout=12) as resp:
            raw = json.loads(resp.read().decode("utf-8"))
        return _normalize_koios_utxos(raw)

    if prov == "kupo":
        base = (endpoint_url or os.environ.get("KUPO_URL") or "http://127.0.0.1:1442").rstrip("/")
        req = urlrequest.Request(
            f"{base}/matches/{script_address}?unspent",
            headers={"Accept": "application/json"},
        )
        with urlrequest.urlopen(req, timeout=12) as resp:
            matches = json.loads(resp.read().decode("utf-8"))
        # Resolve datum CBOR from Kupo /datums/{hash}
        enriched = []
        for m in matches or []:
            dhash = m.get("datum_hash")
            inline_hex = ""
            if dhash and m.get("datum_type") == "inline":
                dreq = urlrequest.Request(f"{base}/datums/{dhash}", headers={"Accept": "application/json"})
                with urlrequest.urlopen(dreq, timeout=10) as dresp:
                    inline_hex = (json.loads(dresp.read().decode("utf-8")) or {}).get("datum", "")
            enriched.append({**m, "_resolved_inline_datum": inline_hex})
        return _normalize_kupo_utxos(enriched)

    raise ValueError(f"Unsupported Cardano provider '{prov}'. Use 'koios' or self-hosted 'kupo'.")


def fetch_address_ada_balance(
    address: str,
    network: str = "preprod",
    api_key: Optional[str] = None,
    endpoint_url: Optional[str] = None,
) -> float:
    """Read-only live Cardano ADA balance for an address (Wallet B royalty gas) via Koios."""
    addr = str(address or "").strip()
    if not addr:
        return 0.0
    net = (network or os.environ.get("CARDANO_NETWORK") or "preprod").strip().lower()
    base = (endpoint_url or os.environ.get("KOIOS_URL") or KOIOS_URLS.get(net, KOIOS_URLS["preprod"])).rstrip("/")
    token = api_key or os.environ.get("KOIOS_API_KEY", "").strip()
    headers = {"Content-Type": "application/json", "Accept": "application/json"}
    if token:
        headers["Authorization"] = f"Bearer {token}"
    body = json.dumps({"_addresses": [addr]}).encode("utf-8")
    req = urlrequest.Request(f"{base}/address_info", data=body, headers=headers, method="POST")
    with urlrequest.urlopen(req, timeout=12) as resp:
        rows = json.loads(resp.read().decode("utf-8"))
    if not isinstance(rows, list) or not rows:
        return 0.0
    first = rows[0] if isinstance(rows[0], dict) else {}
    lovelace = int(first.get("balance") or 0)
    stake_addr = str(first.get("stake_address") or "").strip()

    # For HD wallets (Eternl, Lace, Nami, etc.), ADA is often split across multiple
    # derived receive/change addresses sharing the same stake key. Sum all non-script
    # payment addresses under that stake key so we report the true liquid wallet balance
    # without ever counting ADA locked inside smart contract script addresses.
    if stake_addr:
        try:
            acct_body = json.dumps(
                {"_stake_addresses": [stake_addr], "_first_only": False, "_empty": False}
            ).encode("utf-8")
            acct_req = urlrequest.Request(
                f"{base}/account_addresses", data=acct_body, headers=headers, method="POST"
            )
            with urlrequest.urlopen(acct_req, timeout=12) as acct_resp:
                acct_rows = json.loads(acct_resp.read().decode("utf-8"))
            wallet_addrs: List[str] = []
            if isinstance(acct_rows, list) and acct_rows and isinstance(acct_rows[0], dict):
                wallet_addrs = [
                    str(a).strip()
                    for a in (acct_rows[0].get("addresses") or [])
                    if str(a).strip()
                ]
            if wallet_addrs:
                total_liquid = 0
                for i in range(0, len(wallet_addrs), 50):
                    chunk = wallet_addrs[i : i + 50]
                    c_body = json.dumps({"_addresses": chunk}).encode("utf-8")
                    c_req = urlrequest.Request(
                        f"{base}/address_info", data=c_body, headers=headers, method="POST"
                    )
                    with urlrequest.urlopen(c_req, timeout=12) as c_resp:
                        c_rows = json.loads(c_resp.read().decode("utf-8"))
                    if isinstance(c_rows, list):
                        for info in c_rows:
                            if isinstance(info, dict) and not bool(info.get("script_address")):
                                total_liquid += int(info.get("balance") or 0)
                if total_liquid >= lovelace:
                    lovelace = total_liquid
        except Exception:
            pass

    return round(lovelace / LOVELACE_PER_ADA, 2)


def verify_ado_payment_tx(
    tx_hash: str,
    deposit_address: str,
    policy_id: str,
    asset_name_hex: str,
    min_raw_units: int,
    network: str = "mainnet",
    api_key: Optional[str] = None,
    endpoint_url: Optional[str] = None,
) -> Dict[str, Any]:
    """Verify via Koios that a confirmed Cardano tx delivered >= min_raw_units of ADO to deposit_address."""
    clean_tx = str(tx_hash or "").strip().lower().removeprefix("0x")
    if len(clean_tx) != 64:
        raise ValueError("Transaction hash must be a 64-character hex Cardano tx hash.")
    try:
        bytes.fromhex(clean_tx)
    except ValueError as exc:
        raise ValueError("Invalid hex Cardano transaction hash.") from exc

    dest = str(deposit_address or "").strip()
    pol = str(policy_id or "").strip().lower()
    aname = str(asset_name_hex or "").strip().lower()
    net = (network or os.environ.get("CARDANO_NETWORK") or "preprod").strip().lower()
    base = (endpoint_url or os.environ.get("KOIOS_URL") or KOIOS_URLS.get(net, KOIOS_URLS["preprod"])).rstrip("/")
    token = api_key or os.environ.get("KOIOS_API_KEY", "").strip()
    headers = {"Content-Type": "application/json", "Accept": "application/json"}
    if token:
        headers["Authorization"] = f"Bearer {token}"
    body = json.dumps({"_tx_hashes": [clean_tx]}).encode("utf-8")
    req = urlrequest.Request(f"{base}/tx_info", data=body, headers=headers, method="POST")
    with urlrequest.urlopen(req, timeout=14) as resp:
        rows = json.loads(resp.read().decode("utf-8"))
    if not isinstance(rows, list) or not rows:
        raise ValueError("Transaction not yet indexed on Cardano. Wait ~20 seconds for block confirmation and retry.")

    tx = rows[0]
    received_raw = 0
    for out in tx.get("outputs") or []:
        paddr = out.get("payment_addr") or {}
        bech = str(paddr.get("bech32") or out.get("address") or "").strip()
        if bech != dest:
            continue
        if pol:
            for asset in out.get("asset_list") or []:
                a_pol = str(asset.get("policy_id") or "").strip().lower()
                a_name = str(asset.get("asset_name") or "").strip().lower()
                if a_pol == pol and (not aname or a_name == aname):
                    received_raw += int(asset.get("quantity") or 0)
        else:
            received_raw += int(out.get("value") or 0)

    if received_raw < int(min_raw_units):
        raise ValueError(
            f"Transaction {clean_tx[:12]}... sent {received_raw} ADO units to deposit wallet, "
            f"but at least {int(min_raw_units)} units are required."
        )
    return {
        "verified": True,
        "tx_hash": clean_tx,
        "deposit_address": dest,
        "received_raw_units": received_raw,
        "block_height": tx.get("block_height"),
    }


def _normalize_koios_utxos(rows: list) -> list:
    out = []
    for r in rows or []:
        inline_obj = r.get("inline_datum") or {}
        inline_hex = inline_obj.get("bytes", "") if isinstance(inline_obj, dict) else str(inline_obj or "")
        assets = {}
        for a in r.get("asset_list") or []:
            unit = f"{a.get('policy_id', '')}{a.get('asset_name', '')}"
            assets[unit] = int(a.get("quantity") or 0)
        out.append(
            {
                "tx_hash": r.get("tx_hash", ""),
                "output_index": int(r.get("tx_index") or 0),
                "lovelace": int(r.get("value") or 0),
                "assets": assets,
                "inline_datum": inline_hex,
            }
        )
    return out


def _normalize_kupo_utxos(rows: list) -> list:
    out = []
    for r in rows or []:
        val = r.get("value") or {}
        assets = {}
        for k, qty in (val.get("assets") or {}).items():
            # Kupo uses "policy_id.asset_name"
            unit = str(k).replace(".", "")
            assets[unit] = int(qty or 0)
        out.append(
            {
                "tx_hash": r.get("transaction_id", ""),
                "output_index": int(r.get("output_index") or 0),
                "lovelace": int(val.get("coins") or 0),
                "assets": assets,
                "inline_datum": r.get("_resolved_inline_datum", ""),
            }
        )
    return out


def decode_bond_utxos(normalized_utxos: list, policy_id: str = "") -> list:
    """Decode normalized Cardano UTxOs carrying CIP-68 (100) Ref NFTs + inline PrinterDatum CBOR."""
    printers = []
    for utxo in normalized_utxos or []:
        inline_hex = utxo.get("inline_datum") or ""
        if not inline_hex:
            continue
        ref_unit = ""
        for unit, qty in (utxo.get("assets") or {}).items():
            if policy_id and not unit.startswith(policy_id):
                continue
            asset_name = unit[56:]
            if asset_name.startswith(CIP68_REF_PREFIX) and int(qty) == 1:
                ref_unit = unit
                break
        if not ref_unit:
            continue
        try:
            datum = decode_printer_datum_cbor(inline_hex)
            datum["cip68_asset_id"] = ref_unit
            datum["utxo_ref"] = f"{utxo.get('tx_hash', '')}#{utxo.get('output_index', 0)}"
            printers.append(datum)
        except Exception:
            continue
    return printers
