"""Zero-dependency Plutus Data CBOR encoder & decoder for Adosia Printer Bond (Plutus V3).

Supports encoding `BondParams` for `aiken blueprint apply` and decoding live
Blockfrost CIP-68 `inline_datum` hex into structured `PrinterDatum` dicts.
"""

from __future__ import annotations

from dataclasses import dataclass
from typing import Any, Dict, List, Tuple, Union


@dataclass(frozen=True)
class Constr:
    tag: int
    fields: List[Any]


PlutusValue = Union[int, bytes, List[Any], Dict[Any, Any], Constr]


# ---------------------------------------------------------------------------
# Minimal RFC 8949 / Plutus Data CBOR Encoder
# ---------------------------------------------------------------------------


def _encode_head(major: int, val: int) -> bytes:
    m = major << 5
    if val < 24:
        return bytes([m | val])
    if val < 256:
        return bytes([m | 24, val])
    if val < 65536:
        return bytes([m | 25]) + val.to_bytes(2, "big")
    if val < 4294967296:
        return bytes([m | 26]) + val.to_bytes(4, "big")
    return bytes([m | 27]) + val.to_bytes(8, "big")


def encode_plutus_cbor(val: PlutusValue) -> bytes:
    if isinstance(val, Constr):
        if 0 <= val.tag <= 6:
            head = _encode_head(6, 121 + val.tag)
        elif 7 <= val.tag <= 127:
            head = _encode_head(6, 1280 + (val.tag - 7))
        else:
            return _encode_head(6, 102) + _encode_head(4, 2) + encode_plutus_cbor(val.tag) + encode_plutus_cbor(val.fields)
        if not val.fields:
            return head + b"\x80"
        body = b"".join(encode_plutus_cbor(f) for f in val.fields)
        return head + b"\x9f" + body + b"\xff"

    if isinstance(val, bool):
        return encode_plutus_cbor(Constr(1 if val else 0, []))

    if isinstance(val, int):
        if val >= 0:
            return _encode_head(0, val)
        return _encode_head(1, -1 - val)

    if isinstance(val, (bytes, bytearray)):
        b = bytes(val)
        if len(b) <= 64:
            return _encode_head(2, len(b)) + b
        # Cardano Plutus Data chunks byte strings > 64 bytes as indefinite-length
        chunks = [b[i : i + 64] for i in range(0, len(b), 64)]
        return b"\x5f" + b"".join(_encode_head(2, len(c)) + c for c in chunks) + b"\xff"

    if isinstance(val, list):
        if not val:
            return b"\x80"
        return b"\x9f" + b"".join(encode_plutus_cbor(x) for x in val) + b"\xff"

    if isinstance(val, dict):
        items = b"".join(encode_plutus_cbor(k) + encode_plutus_cbor(v) for k, v in val.items())
        return _encode_head(5, len(val)) + items

    raise TypeError(f"Unsupported Plutus Data type: {type(val).__name__}")


# ---------------------------------------------------------------------------
# Minimal RFC 8949 / Plutus Data CBOR Decoder
# ---------------------------------------------------------------------------


def _read_uint(buf: bytes, pos: int, ai: int) -> Tuple[int, int]:
    if ai < 24:
        return ai, pos
    if ai == 24:
        return buf[pos], pos + 1
    if ai == 25:
        return int.from_bytes(buf[pos : pos + 2], "big"), pos + 2
    if ai == 26:
        return int.from_bytes(buf[pos : pos + 4], "big"), pos + 4
    if ai == 27:
        return int.from_bytes(buf[pos : pos + 8], "big"), pos + 8
    raise ValueError(f"Invalid CBOR additional info: {ai}")


def _decode_at(buf: bytes, pos: int) -> Tuple[Any, int]:
    ib = buf[pos]
    pos += 1
    major = ib >> 5
    ai = ib & 0x1F

    if major == 0:
        return _read_uint(buf, pos, ai)
    if major == 1:
        v, pos = _read_uint(buf, pos, ai)
        return -1 - v, pos
    if major == 2:
        if ai == 31:
            chunks = bytearray()
            while buf[pos] != 0xFF:
                c, pos = _decode_at(buf, pos)
                chunks.extend(c)
            return bytes(chunks), pos + 1
        length, pos = _read_uint(buf, pos, ai)
        return buf[pos : pos + length], pos + length
    if major == 4:
        items = []
        if ai == 31:
            while buf[pos] != 0xFF:
                item, pos = _decode_at(buf, pos)
                items.append(item)
            return items, pos + 1
        length, pos = _read_uint(buf, pos, ai)
        for _ in range(length):
            item, pos = _decode_at(buf, pos)
            items.append(item)
        return items, pos
    if major == 5:
        out: Dict[Any, Any] = {}
        if ai == 31:
            while buf[pos] != 0xFF:
                k, pos = _decode_at(buf, pos)
                v, pos = _decode_at(buf, pos)
                out[k] = v
            return out, pos + 1
        length, pos = _read_uint(buf, pos, ai)
        for _ in range(length):
            k, pos = _decode_at(buf, pos)
            v, pos = _decode_at(buf, pos)
            out[k] = v
        return out, pos
    if major == 6:
        tag, pos = _read_uint(buf, pos, ai)
        inner, pos = _decode_at(buf, pos)
        if 121 <= tag <= 127:
            return Constr(tag - 121, inner), pos
        if 1280 <= tag <= 1400:
            return Constr(tag - 1280 + 7, inner), pos
        if tag == 102 and isinstance(inner, list) and len(inner) == 2:
            return Constr(int(inner[0]), inner[1]), pos
        return (tag, inner), pos

    raise ValueError(f"Unsupported CBOR major type {major} at byte {pos - 1}")


def decode_plutus_cbor(raw: Union[bytes, str]) -> Any:
    buf = bytes.fromhex(raw.strip()) if isinstance(raw, str) else bytes(raw)
    val, end = _decode_at(buf, 0)
    if end != len(buf):
        raise ValueError(f"Trailing bytes in Plutus CBOR ({len(buf) - end} extra bytes)")
    return val


# ---------------------------------------------------------------------------
# Adosia Printer Bond Domain Codecs (matching `printer-bond/lib/printer_bond/types.ak`)
# ---------------------------------------------------------------------------


def encode_bond_params_cbor(
    oracle_vkey_hex: str,
    treasury_script_hash_hex: str,
    min_bond_lovelace: int = 200_000_000,
    cooldown_ms: int = 604_800_000,
) -> bytes:
    """Encode `BondParams` as Plutus Data CBOR for `aiken blueprint apply`."""
    # Address { payment_credential: Script(hash) [tag 1], stake_credential: None [tag 1] }
    treasury_addr = Constr(
        0,
        [
            Constr(1, [bytes.fromhex(treasury_script_hash_hex)]),
            Constr(1, []),  # Option::None
        ],
    )
    params = Constr(
        0,
        [
            bytes.fromhex(oracle_vkey_hex),
            treasury_addr,
            int(min_bond_lovelace),
            int(cooldown_ms),
        ],
    )
    return encode_plutus_cbor(params)


def encode_printer_datum_cbor(datum: Dict[str, Any]) -> bytes:
    """Encode a `PrinterDatum` dict into exact Plutus V3 inline datum CBOR."""
    status_str = str(datum.get("status") or "Active")
    if status_str == "Active":
        status_c = Constr(0, [])
    elif status_str == "Cooldown":
        status_c = Constr(1, [int(datum.get("cooldown_unlock_ms") or 0)])
    else:
        status_c = Constr(2, [])

    c = Constr(
        0,
        [
            bytes.fromhex(datum["operator_pkh"]),
            datum["machine_id"].encode("utf-8"),
            datum["region_code"].encode("utf-8"),
            int(datum["bond_lovelace"]),
            int(datum["jobs_completed"]),
            int(datum["jobs_missed"]),
            int(datum["attestation_nonce"]),
            bytes.fromhex(datum.get("last_attestation_hash") or ""),
            status_c,
        ],
    )
    return encode_plutus_cbor(c)


def decode_printer_datum_cbor(cbor_hex: str) -> Dict[str, Any]:
    """Decode a Cardano inline `PrinterDatum` CBOR hex string into a structured dict."""
    val = decode_plutus_cbor(cbor_hex)
    if not isinstance(val, Constr) or val.tag != 0 or len(val.fields) != 9:
        raise ValueError("CBOR does not represent an Adosia PrinterDatum (expected Constr 0 with 9 fields).")

    op_pkh, mid, region, bond, completed, missed, nonce, last_hash, status_c = val.fields
    if not isinstance(status_c, Constr):
        raise ValueError("Invalid PrinterStatus constructor.")

    cooldown_unlock_ms = None
    if status_c.tag == 0:
        status = "Active"
    elif status_c.tag == 1 and len(status_c.fields) == 1:
        status = "Cooldown"
        cooldown_unlock_ms = int(status_c.fields[0])
    elif status_c.tag == 2:
        status = "Inactive"
    else:
        raise ValueError(f"Unknown PrinterStatus tag: {status_c.tag}")

    return {
        "operator_pkh": bytes(op_pkh).hex(),
        "machine_id": bytes(mid).decode("utf-8"),
        "region_code": bytes(region).decode("utf-8"),
        "bond_lovelace": int(bond),
        "jobs_completed": int(completed),
        "jobs_missed": int(missed),
        "attestation_nonce": int(nonce),
        "last_attestation_hash": bytes(last_hash).hex(),
        "status": status,
        "cooldown_unlock_ms": cooldown_unlock_ms,
    }
