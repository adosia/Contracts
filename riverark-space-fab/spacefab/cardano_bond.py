"""Cardano ADA Printer Bond, CIP-68 Reputation, and Ed25519 Shipping Oracle.

Produces Ed25519 signatures over the EXACT byte sequences verified on-chain by
`printer-bond/validators/printer_bond.ak` (Plutus V3):

  shipment_message:
    "ADOSIA:SHIP:v1|" || machine_id || "|" || be64(nonce) || "|" || be64(count) || "|" || batch_hash_32b

  slash_message:
    "ADOSIA:SLASH:v1|" || machine_id || "|" || be64(nonce) || "|" || be64(slash_lovelace) || "|" || order_hash_32b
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

LOVELACE_PER_ADA = 1_000_000
MIN_BOND_ADA = 200.0
DEFAULT_ADA_USD = 0.65
COOLDOWN_SECONDS = 7 * 24 * 3600  # 7 days (604_800_000 ms in printer_bond.ak)


def shipment_message(
    machine_id: str,
    nonce: int,
    count: int,
    batch_hash: bytes,
) -> bytes:
    if len(batch_hash) != 32:
        raise ValueError("batch_hash must be 32 bytes")
    return (
        b"ADOSIA:SHIP:v1|"
        + machine_id.encode("utf-8")
        + b"|"
        + struct.pack(">Q", nonce)
        + b"|"
        + struct.pack(">Q", count)
        + b"|"
        + batch_hash
    )


def slash_message(
    machine_id: str,
    nonce: int,
    slash_lovelace: int,
    order_hash: bytes,
) -> bytes:
    if len(order_hash) != 32:
        raise ValueError("order_hash must be 32 bytes")
    return (
        b"ADOSIA:SLASH:v1|"
        + machine_id.encode("utf-8")
        + b"|"
        + struct.pack(">Q", nonce)
        + b"|"
        + struct.pack(">Q", slash_lovelace)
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
    ) -> Dict[str, Any]:
        msg = shipment_message(machine_id, nonce, count, batch_hash)
        sig = self._sk.sign(msg)
        return {
            "kind": "RecordShipments",
            "oracle_vkey": self.vkey_hex,
            "machine_id": machine_id,
            "nonce": nonce,
            "count": count,
            "batch_hash": batch_hash.hex(),
            "message_hex": msg.hex(),
            "signature_hex": sig.hex(),
            "aiken_redeemer": {
                "constructor": 1,
                "fields": [
                    {"int": count},
                    {"bytes": batch_hash.hex()},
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
    ) -> Dict[str, Any]:
        msg = slash_message(machine_id, nonce, slash_lovelace, order_hash)
        sig = self._sk.sign(msg)
        return {
            "kind": "Slash",
            "oracle_vkey": self.vkey_hex,
            "machine_id": machine_id,
            "nonce": nonce,
            "slash_lovelace": slash_lovelace,
            "order_hash": order_hash.hex(),
            "message_hex": msg.hex(),
            "signature_hex": sig.hex(),
            "aiken_redeemer": {
                "constructor": 2,
                "fields": [
                    {"bytes": order_hash.hex()},
                    {"int": slash_lovelace},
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


def fetch_bond_utxos_blockfrost(
    script_address: str,
    project_id: Optional[str] = None,
    network: str = "preprod",
) -> list:
    """Optional read-only Blockfrost lookup for live CIP-68 bond UTxOs."""
    pid = project_id or os.environ.get("BLOCKFROST_PROJECT_ID", "").strip()
    if not pid or not script_address:
        return []
    base = {
        "mainnet": "https://cardano-mainnet.blockfrost.io/api/v0",
        "preprod": "https://cardano-preprod.blockfrost.io/api/v0",
        "preview": "https://cardano-preview.blockfrost.io/api/v0",
    }.get(network, "https://cardano-preprod.blockfrost.io/api/v0")
    req = urlrequest.Request(
        f"{base}/addresses/{script_address}/utxos",
        headers={"project_id": pid, "Accept": "application/json"},
    )
    with urlrequest.urlopen(req, timeout=10) as resp:
        return json.loads(resp.read().decode("utf-8"))


def parse_blockfrost_bond_utxos(utxos: list, policy_id: str = "") -> list:
    """Decode live Blockfrost UTxOs carrying CIP-68 (100) Ref NFTs + inline PrinterDatum CBOR."""
    printers = []
    for utxo in utxos or []:
        inline_hex = utxo.get("inline_datum")
        if not inline_hex:
            continue
        ref_unit = ""
        for amt in utxo.get("amount") or []:
            unit = str(amt.get("unit") or "")
            if unit == "lovelace":
                continue
            if policy_id and not unit.startswith(policy_id):
                continue
            asset_name = unit[56:]
            if asset_name.startswith(CIP68_REF_PREFIX) and str(amt.get("quantity")) == "1":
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
