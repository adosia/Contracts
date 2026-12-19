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
# Zero-Dependency Cardano Bech32 + Base Script Address Helpers (CIP-19)
# ---------------------------------------------------------------------------

_BECH32_CHARSET = "qpzry9x8gf2tvdw0s3jn54khce6mua7l"
_BECH32_GEN = (0x3B6A57B2, 0x26508E6D, 0x1EA119FA, 0x3D4233DD, 0x2A1462B3)


def _bech32_polymod(values: List[int]) -> int:
    chk = 1
    for v in values:
        top = chk >> 25
        chk = ((chk & 0x1FFFFFF) << 5) ^ v
        for i in range(5):
            if (top >> i) & 1:
                chk ^= _BECH32_GEN[i]
    return chk


def _bech32_hrp_expand(hrp: str) -> List[int]:
    return [ord(x) >> 5 for x in hrp] + [0] + [ord(x) & 31 for x in hrp]


def _convert_bits(data: List[int], from_bits: int, to_bits: int, pad: bool = True) -> bytes:
    acc = 0
    bits = 0
    ret = bytearray()
    maxv = (1 << to_bits) - 1
    for value in data:
        if value < 0 or (value >> from_bits):
            raise ValueError("Invalid bit group in Bech32 conversion")
        acc = (acc << from_bits) | value
        bits += from_bits
        while bits >= to_bits:
            bits -= to_bits
            ret.append((acc >> bits) & maxv)
    if pad:
        if bits:
            ret.append((acc << (to_bits - bits)) & maxv)
    elif bits >= from_bits or ((acc << (to_bits - bits)) & maxv):
        raise ValueError("Invalid padding in Bech32 data")
    return bytes(ret)


def bech32_decode(addr: str) -> Tuple[str, bytes]:
    s = (addr or "").strip()
    if not s or (s.lower() != s and s.upper() != s):
        raise ValueError("Invalid mixed-case Bech32 address")
    s = s.lower()
    pos = s.rfind("1")
    if pos < 1 or pos + 7 > len(s):
        raise ValueError(f"Invalid Bech32 address format: {addr}")
    hrp = s[:pos]
    data_part = s[pos + 1 :]
    vals: List[int] = []
    for ch in data_part:
        idx = _BECH32_CHARSET.find(ch)
        if idx < 0:
            raise ValueError(f"Invalid Bech32 character '{ch}' in {addr}")
        vals.append(idx)
    if _bech32_polymod(_bech32_hrp_expand(hrp) + vals) != 1:
        raise ValueError(f"Invalid Bech32 checksum for {addr}")
    return hrp, _convert_bits(vals[:-6], 5, 8, pad=False)


def bech32_encode(hrp: str, payload: bytes) -> str:
    data = list(_convert_bits(list(payload), 8, 5, pad=True))
    polymod = _bech32_polymod(_bech32_hrp_expand(hrp) + data + [0, 0, 0, 0, 0, 0]) ^ 1
    checksum = [(polymod >> 5 * (5 - i)) & 31 for i in range(6)]
    return hrp + "1" + "".join(_BECH32_CHARSET[d] for d in (data + checksum))


def extract_stake_key_hash(stake_addr_or_hex: str) -> str:
    """Extract a 28-byte (56-hex) Cardano staking verification key hash.

    Accepts:
      - Empty string -> "" (unstaked enterprise mode)
      - 56-character hex stake key hash -> normalized lowercase hex
      - Bech32 reward address (`stake_test1...` / `stake1...`, 29 bytes)
      - Bech32 base address (`addr_test1...` / `addr1...`, 57 bytes) -> extracts its staking key hash
    """
    raw = (stake_addr_or_hex or "").strip()
    if not raw:
        return ""
    clean_hex = raw.lower().removeprefix("0x")
    if len(clean_hex) == 56 and all(c in "0123456789abcdef" for c in clean_hex):
        return clean_hex
    hrp, payload = bech32_decode(raw)
    if hrp in ("stake", "stake_test"):
        if len(payload) != 29:
            raise ValueError(f"Unexpected stake address byte length ({len(payload)}) for {raw}")
        header_type = payload[0] >> 4
        if header_type != 0xE:
            raise ValueError(f"Expected key-based stake address (header 0xE), got 0x{header_type:x}")
        return payload[1:29].hex()
    if hrp in ("addr", "addr_test"):
        if len(payload) != 57:
            raise ValueError(f"Address {raw} does not carry a 28-byte staking credential (len={len(payload)})")
        header_type = payload[0] >> 4
        if header_type not in (0x0, 0x1):
            raise ValueError(f"Expected key-based staking credential in base address, got header 0x{header_type:x}")
        return payload[29:57].hex()
    raise ValueError(f"Unsupported Cardano address prefix '{hrp}' in {raw}")


def derive_base_script_address(
    script_hash_hex: str,
    stake_key_hash_hex: str = "",
    mainnet: bool = False,
) -> str:
    """Derive a CIP-19 Cardano script address with optional split protocol staking key.

    - With 28-byte `stake_key_hash_hex`: Base script address (header 0x11 mainnet `addr1z...`
      or 0x10 preprod/testnet `addr_test1z...`) - Payment=ScriptHash, Staking=Protocol KeyHash.
    - Without `stake_key_hash_hex`: Enterprise script address (header 0x71 mainnet `addr1w...`
      or 0x70 preprod/testnet `addr_test1w...`).
    """
    script_bytes = bytes.fromhex(script_hash_hex.strip())
    if len(script_bytes) != 28:
        raise ValueError(f"script_hash must be 28 bytes (got {len(script_bytes)})")
    stake_clean = extract_stake_key_hash(stake_key_hash_hex)
    hrp = "addr" if mainnet else "addr_test"
    net_bit = 1 if mainnet else 0
    if stake_clean:
        stake_bytes = bytes.fromhex(stake_clean)
        # CIP-19 type 0001 (0x1): Payment = ScriptHash (bit 4=1), Staking = KeyHash (bit 5=0)
        header = bytes([(0x1 << 4) | net_bit])
        return bech32_encode(hrp, header + script_bytes + stake_bytes)
    header = bytes([(0x7 << 4) | net_bit])
    return bech32_encode(hrp, header + script_bytes)


# ---------------------------------------------------------------------------
# Adosia Printer Bond Domain Codecs (matching `printer-bond/lib/printer_bond/types.ak`)
# ---------------------------------------------------------------------------


def encode_bond_params_cbor(
    oracle_vkey_hex: str,
    min_bond_lovelace: int = 200_000_000,
    cooldown_ms: int = 604_800_000,
    protocol_stake_key_hash_hex: str = "",
) -> bytes:
    """Encode `BondParams` as Plutus Data CBOR for `aiken blueprint apply`."""
    stake_hex = extract_stake_key_hash(protocol_stake_key_hash_hex)
    stake_bytes = bytes.fromhex(stake_hex) if stake_hex else b""
    params = Constr(
        0,
        [
            bytes.fromhex(oracle_vkey_hex),
            int(min_bond_lovelace),
            int(cooldown_ms),
            stake_bytes,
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
