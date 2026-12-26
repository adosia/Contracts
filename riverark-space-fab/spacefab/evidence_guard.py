"""Anti-abuse image screening, perceptual hashing, and cryptographic receipt helpers
for Adosia Space Fab's Test-Print & Earn bounty system.

Zero required third-party dependencies:
- Parses true pixel dimensions for PNG, JPEG (SOF0/SOF2), and WebP (VP8/VP8L/VP8X).
- Computes 64-bit perceptual difference hashes (dHash) using Pillow when available,
  or a pure-Python PNG zlib pixel decoder / JPEG-WebP normalized luminance-strip hash.
- Rejects tiny thumbnails, blank/solid-color images, and near-duplicate re-uploads
  (Hamming distance <= 6 bits) even after 1-pixel edits, EXIF stripping, or recompression.
- Supports optional Gemini Vision verification when GEMINI_API_KEY is configured.
"""

from __future__ import annotations

import base64
import hashlib
import io
import json
import math
import os
import secrets
import struct
import urllib.request
import zlib
from typing import Any, Dict, List, Optional, Tuple

try:
    from PIL import Image as _PILImage  # type: ignore
except Exception:
    _PILImage = None

# Unambiguous uppercase alphanumeric alphabet (excludes 0/O, 1/I/L)
_NONCE_ALPHABET = "23456789ABCDEFGHJKMNPQRSTUVWXYZ"

MIN_EVIDENCE_WIDTH = 480
MIN_EVIDENCE_HEIGHT = 360
DEFAULT_PHASH_MAX_HAMMING = 6


def generate_challenge_nonce(prefix: str = "SF") -> str:
    """Generate a short human-writable challenge code like 'SF-7K4M'."""
    code = "".join(secrets.choice(_NONCE_ALPHABET) for _ in range(4))
    return f"{prefix}-{code}"


def compute_claim_receipt_hash(
    evidence_sha256: str,
    plate_session_id: str,
    challenge_nonce: str,
    design_keys: List[str],
) -> str:
    """Compute a 32-byte hex digest binding photo, session, nonce, and claimed designs
    for inclusion in the on-chain test_print_pool.ak Ed25519 voucher."""
    norm_keys = ",".join(sorted({str(k).strip() for k in (design_keys or []) if str(k).strip()}))
    payload = (
        f"ADOSIA:TP_RECEIPT:v1|{str(evidence_sha256).strip().lower()}|"
        f"{str(plate_session_id).strip()}|{str(challenge_nonce).strip().upper()}|{norm_keys}"
    )
    return hashlib.sha256(payload.encode("utf-8")).hexdigest()


def detect_image_format_and_size(img_bytes: bytes) -> Tuple[str, int, int]:
    """Return (ext, width, height) for PNG, JPEG, or WebP without external dependencies."""
    if not img_bytes or len(img_bytes) < 24:
        raise ValueError("Evidence photo is empty or corrupted.")

    # PNG
    if img_bytes.startswith(b"\x89PNG\r\n\x1a\n"):
        if len(img_bytes) < 24 or img_bytes[12:16] != b"IHDR":
            raise ValueError("Invalid PNG header.")
        w, h = struct.unpack(">II", img_bytes[16:24])
        return ".png", int(w), int(h)

    # JPEG
    if img_bytes.startswith(b"\xff\xd8\xff"):
        i = 2
        n = len(img_bytes)
        while i + 4 < n:
            if img_bytes[i] != 0xFF:
                i += 1
                continue
            while i < n and img_bytes[i] == 0xFF:
                i += 1
            if i >= n:
                break
            marker = img_bytes[i]
            i += 1
            if marker in (0xD8, 0xD9, 0x01) or (0xD0 <= marker <= 0xD7):
                continue
            if i + 2 > n:
                break
            seg_len = struct.unpack(">H", img_bytes[i : i + 2])[0]
            if seg_len < 2 or i + seg_len > n:
                break
            if marker in (0xC0, 0xC1, 0xC2, 0xC3, 0xC5, 0xC6, 0xC7, 0xC9, 0xCA, 0xCB, 0xCD, 0xCE, 0xCF):
                if seg_len >= 7:
                    h, w = struct.unpack(">HH", img_bytes[i + 3 : i + 7])
                    return ".jpg", int(w), int(h)
            i += seg_len
        raise ValueError("Unable to read JPEG dimensions from evidence photo.")

    # WebP
    if img_bytes[:4] == b"RIFF" and img_bytes[8:12] == b"WEBP":
        chunk = img_bytes[12:16]
        if chunk == b"VP8 " and len(img_bytes) >= 30:
            w = struct.unpack("<H", img_bytes[26:28])[0] & 0x3FFF
            h = struct.unpack("<H", img_bytes[28:30])[0] & 0x3FFF
            return ".webp", int(w), int(h)
        if chunk == b"VP8L" and len(img_bytes) >= 25:
            b0, b1, b2, b3 = img_bytes[21], img_bytes[22], img_bytes[23], img_bytes[24]
            w = 1 + (((b1 & 0x3F) << 8) | b0)
            h = 1 + (((b3 & 0x0F) << 10) | (b2 << 2) | ((b1 & 0xC0) >> 6))
            return ".webp", int(w), int(h)
        if chunk == b"VP8X" and len(img_bytes) >= 30:
            w = 1 + int.from_bytes(img_bytes[24:27], "little")
            h = 1 + int.from_bytes(img_bytes[27:30], "little")
            return ".webp", int(w), int(h)
        raise ValueError("Unable to read WebP dimensions from evidence photo.")

    raise ValueError("Evidence photo must be a valid PNG, JPG, or WebP image.")


def _paeth_predictor(a: int, b: int, c: int) -> int:
    p = a + b - c
    pa = abs(p - a)
    pb = abs(p - b)
    pc = abs(p - c)
    if pa <= pb and pa <= pc:
        return a
    if pb <= pc:
        return b
    return c


def _decode_png_grid_9x8(img_bytes: bytes) -> Optional[Tuple[List[List[float]], float]]:
    """Pure-Python PNG decoder returning a 9x8 grayscale grid and luminance stddev."""
    try:
        pos = 8
        n = len(img_bytes)
        w = h = bit_depth = color_type = interlace = 0
        idat_chunks: List[bytes] = []
        palette: List[Tuple[int, int, int]] = []
        while pos + 8 <= n:
            clen = struct.unpack(">I", img_bytes[pos : pos + 4])[0]
            ctype = img_bytes[pos + 4 : pos + 8]
            cdata = img_bytes[pos + 8 : pos + 8 + clen]
            pos += 12 + clen
            if ctype == b"IHDR" and len(cdata) >= 13:
                w, h, bit_depth, color_type, _comp, _filt, interlace = struct.unpack(">IIBBBBB", cdata[:13])
            elif ctype == b"PLTE":
                for k in range(0, len(cdata) - 2, 3):
                    palette.append((cdata[k], cdata[k + 1], cdata[k + 2]))
            elif ctype == b"IDAT":
                idat_chunks.append(cdata)
            elif ctype == b"IEND":
                break
        if w <= 0 or h <= 0 or bit_depth != 8 or interlace != 0:
            return None
        channels_map = {0: 1, 2: 3, 3: 1, 4: 2, 6: 4}
        bpp = channels_map.get(color_type)
        if not bpp:
            return None
        raw = zlib.decompress(b"".join(idat_chunks))
        stride = w * bpp
        if len(raw) < h * (stride + 1):
            return None

        # Unfilter rows and accumulate into 9x8 buckets
        bucket_sum = [[0.0] * 9 for _ in range(8)]
        bucket_cnt = [[0] * 9 for _ in range(8)]
        prev_row = bytearray(stride)
        sample_vals: List[float] = []
        step_x = max(1, w // 36)
        step_y = max(1, h // 32)

        off = 0
        for y in range(h):
            ftype = raw[off]
            off += 1
            row = bytearray(raw[off : off + stride])
            off += stride
            if ftype == 1:  # Sub
                for i in range(bpp, stride):
                    row[i] = (row[i] + row[i - bpp]) & 0xFF
            elif ftype == 2:  # Up
                for i in range(stride):
                    row[i] = (row[i] + prev_row[i]) & 0xFF
            elif ftype == 3:  # Average
                for i in range(stride):
                    left = row[i - bpp] if i >= bpp else 0
                    row[i] = (row[i] + ((left + prev_row[i]) >> 1)) & 0xFF
            elif ftype == 4:  # Paeth
                for i in range(stride):
                    left = row[i - bpp] if i >= bpp else 0
                    up = prev_row[i]
                    ul = prev_row[i - bpp] if i >= bpp else 0
                    row[i] = (row[i] + _paeth_predictor(left, up, ul)) & 0xFF
            prev_row = row

            if (y % step_y) != 0 and y != h - 1:
                continue
            by = min(7, (y * 8) // h)
            for x in range(0, w, step_x):
                bx = min(8, (x * 9) // w)
                idx = x * bpp
                if color_type == 0 or color_type == 4:
                    lum = float(row[idx])
                elif color_type == 3 and palette:
                    r_c, g_c, b_c = palette[row[idx] % len(palette)]
                    lum = 0.299 * r_c + 0.587 * g_c + 0.114 * b_c
                else:
                    lum = 0.299 * row[idx] + 0.587 * row[idx + 1] + 0.114 * row[idx + 2]
                bucket_sum[by][bx] += lum
                bucket_cnt[by][bx] += 1
                sample_vals.append(lum)

        grid = [
            [(bucket_sum[r][c] / bucket_cnt[r][c]) if bucket_cnt[r][c] else 0.0 for c in range(9)]
            for r in range(8)
        ]
        if sample_vals:
            mean = sum(sample_vals) / len(sample_vals)
            var = sum((v - mean) ** 2 for v in sample_vals) / len(sample_vals)
            stddev = math.sqrt(var)
        else:
            stddev = 0.0
        return grid, stddev
    except Exception:
        return None


def _grid_to_dhash_hex(grid_9x8: List[List[float]]) -> str:
    """Convert an 8-row x 9-col luminance grid into a 16-hex-char (64-bit) dHash."""
    bits = 0
    for r in range(8):
        row = grid_9x8[r]
        for c in range(8):
            bits = (bits << 1) | (1 if row[c] > row[c + 1] else 0)
    return f"{bits:016x}"


def _byte_stream_entropy(data: bytes) -> float:
    if not data:
        return 0.0
    sample = data[:65536]
    counts = [0] * 256
    for b in sample:
        counts[b] += 1
    n = len(sample)
    ent = 0.0
    for c in counts:
        if c:
            p = c / n
            ent -= p * math.log2(p)
    return ent


def _strip_jpeg_metadata(img_bytes: bytes) -> bytes:
    """Extract only the entropy-coded JPEG scan payload (ignores EXIF/comment mutations)."""
    i = 2
    n = len(img_bytes)
    while i + 4 < n:
        if img_bytes[i] != 0xFF:
            i += 1
            continue
        while i < n and img_bytes[i] == 0xFF:
            i += 1
        if i >= n:
            break
        marker = img_bytes[i]
        i += 1
        if marker == 0xDA:  # Start of Scan (SOS)
            if i + 2 > n:
                break
            seg_len = struct.unpack(">H", img_bytes[i : i + 2])[0]
            scan_start = i + seg_len
            end = img_bytes.rfind(b"\xff\xd9")
            if end <= scan_start:
                end = n
            return img_bytes[scan_start:end]
        if marker in (0xD8, 0xD9, 0x01) or (0xD0 <= marker <= 0xD7):
            continue
        if i + 2 > n:
            break
        seg_len = struct.unpack(">H", img_bytes[i : i + 2])[0]
        if seg_len < 2:
            break
        i += seg_len
    return img_bytes


def _fallback_payload_dhash(payload: bytes) -> str:
    """Deterministic 64-bit gradient hash over 72 buckets of metadata-stripped image scan data."""
    if len(payload) < 72:
        h = hashlib.sha256(payload).hexdigest()[:16]
        return h
    bucket_len = len(payload) / 72.0
    vals: List[float] = []
    for idx in range(72):
        s = int(idx * bucket_len)
        e = max(s + 1, int((idx + 1) * bucket_len))
        chunk = payload[s:e]
        vals.append(sum(chunk) / len(chunk))
    grid = [vals[r * 9 : (r + 1) * 9] for r in range(8)]
    return _grid_to_dhash_hex(grid)


def compute_image_phash_and_variance(img_bytes: bytes, ext: str) -> Tuple[str, float]:
    """Compute a 64-bit dHash hex string and luminance/complexity stddev."""
    if _PILImage is not None:
        try:
            with _PILImage.open(io.BytesIO(img_bytes)) as im:
                gray = im.convert("L")
                small = gray.resize((9, 8), _PILImage.Resampling.BILINEAR)
                px = list(small.getdata())
                grid = [[float(px[r * 9 + c]) for c in range(9)] for r in range(8)]
                dhash = _grid_to_dhash_hex(grid)
                med = gray.resize((32, 32), _PILImage.Resampling.BILINEAR)
                mpx = [float(v) for v in med.getdata()]
                mean = sum(mpx) / len(mpx)
                stddev = math.sqrt(sum((v - mean) ** 2 for v in mpx) / len(mpx))
                return dhash, round(stddev, 2)
        except Exception:
            pass

    if ext == ".png":
        decoded = _decode_png_grid_9x8(img_bytes)
        if decoded is not None:
            grid, stddev = decoded
            return _grid_to_dhash_hex(grid), round(stddev, 2)

    payload = _strip_jpeg_metadata(img_bytes) if ext == ".jpg" else img_bytes[24:]
    dhash = _fallback_payload_dhash(payload)
    # Approximate complexity using Shannon entropy + payload density
    ent = _byte_stream_entropy(payload)
    # Map entropy 0..8 -> pseudo-stddev 0..48
    pseudo_std = round(max(0.0, (ent - 1.0) * 6.5), 2)
    return dhash, pseudo_std


def hamming_distance_hex(h1: str, h2: str) -> int:
    """Bitwise Hamming distance between two 16-char hex perceptual hashes."""
    a = str(h1 or "").strip().lower()
    b = str(h2 or "").strip().lower()
    if len(a) != 16 or len(b) != 16:
        return 64
    try:
        return bin(int(a, 16) ^ int(b, 16)).count("1")
    except ValueError:
        return 64


def screen_evidence_with_vision(
    img_bytes: bytes,
    ext: str,
    challenge_nonce: str,
    design_names: List[str],
) -> Optional[Dict[str, Any]]:
    """Optional Gemini Vision verification when GEMINI_API_KEY is configured in .env."""
    api_key = str(os.environ.get("GEMINI_API_KEY") or "").strip()
    if not api_key:
        return None
    mime_map = {".png": "image/png", ".jpg": "image/jpeg", ".webp": "image/webp"}
    mime = mime_map.get(ext, "image/jpeg")
    model = str(os.environ.get("ADOSIA_VISION_MODEL") or "gemini-2.5-flash").strip()
    prompt = (
        "You are a strict anti-fraud verifier for a 3D-printing marketplace. "
        f"Inspect this photo of a 3D printer build plate or workbench. "
        f"Expected handwritten or printed challenge code visible in the photo: '{challenge_nonce}'. "
        f"Expected printed catalog item(s): {', '.join(design_names[:8])}. "
        "Reply ONLY with valid JSON: "
        '{"nonce_visible": true/false, "shows_3d_printed_parts": true/false, '
        '"looks_authentic_photo": true/false, "confidence": 0.0-1.0, "summary": "short reason"}'
    )
    body = {
        "contents": [
            {
                "parts": [
                    {"text": prompt},
                    {"inline_data": {"mime_type": mime, "data": base64.b64encode(img_bytes).decode("ascii")}},
                ]
            }
        ],
        "generationConfig": {"responseMimeType": "application/json", "temperature": 0.0},
    }
    url = f"https://generativelanguage.googleapis.com/v1beta/models/{model}:generateContent?key={api_key}"
    req = urllib.request.Request(
        url,
        data=json.dumps(body).encode("utf-8"),
        headers={"Content-Type": "application/json"},
        method="POST",
    )
    try:
        with urllib.request.urlopen(req, timeout=18) as resp:
            raw = json.loads(resp.read().decode("utf-8"))
        txt = raw["candidates"][0]["content"]["parts"][0]["text"]
        parsed = json.loads(txt)
        return {
            "nonce_visible": bool(parsed.get("nonce_visible")),
            "shows_3d_printed_parts": bool(parsed.get("shows_3d_printed_parts")),
            "looks_authentic_photo": bool(parsed.get("looks_authentic_photo")),
            "confidence": max(0.0, min(1.0, float(parsed.get("confidence") or 0.0))),
            "summary": str(parsed.get("summary") or "")[:200],
        }
    except Exception:
        return None


def analyze_evidence_photo(
    img_bytes: bytes,
    challenge_nonce: str = "",
    design_names: Optional[List[str]] = None,
) -> Dict[str, Any]:
    """Run all Layer 4 & Layer 5 photo validation checks and return a screening report."""
    ext, width, height = detect_image_format_and_size(img_bytes)
    if width < MIN_EVIDENCE_WIDTH or height < MIN_EVIDENCE_HEIGHT:
        raise ValueError(
            f"Evidence photo resolution ({width}x{height}) is too small. "
            f"Upload a clear real photo at least {MIN_EVIDENCE_WIDTH}x{MIN_EVIDENCE_HEIGHT} pixels."
        )
    aspect = max(width, height) / max(1, min(width, height))
    if aspect > 3.5:
        raise ValueError("Evidence photo aspect ratio looks cropped or distorted. Upload a full uncropped photo.")

    # Reject tiny synthetic / solid-color JPEGs & PNGs
    pixels = width * height
    bytes_per_pixel = len(img_bytes) / max(1, pixels)
    if len(img_bytes) < 12_000 and bytes_per_pixel < 0.04:
        raise ValueError("Evidence photo appears blank or solid-color. Upload a real photograph of your printed parts.")

    phash, luma_std = compute_image_phash_and_variance(img_bytes, ext)
    if luma_std < 8.0:
        raise ValueError("Evidence photo has almost zero visual detail (solid or blank image). Upload a real bed photo.")

    sha256_hex = hashlib.sha256(img_bytes).hexdigest()
    score = 0.72
    notes_parts = [f"{width}x{height} {ext[1:].upper()}", f"detail={luma_std:.1f}", f"pHash={phash[:8]}"]

    # Optional Vision model check
    vision = screen_evidence_with_vision(img_bytes, ext, challenge_nonce, design_names or [])
    vision_flagged = False
    if vision is not None:
        if vision["nonce_visible"] and vision["shows_3d_printed_parts"] and vision["looks_authentic_photo"]:
            score = max(0.85, float(vision["confidence"]))
            notes_parts.append(f"Vision OK ({int(score * 100)}%): {vision['summary']}")
        else:
            score = min(0.30, float(vision["confidence"]))
            vision_flagged = True
            notes_parts.append(f"Vision Flagged: {vision['summary']}")
    else:
        if width >= 1000 and height >= 750 and luma_std >= 22.0:
            score = 0.80
        notes_parts.append("Queued for 48h challenge window / admin review")

    return {
        "ext": ext,
        "width": width,
        "height": height,
        "sha256": sha256_hex,
        "phash": phash,
        "luma_std": luma_std,
        "screen_score": round(score, 2),
        "vision_flagged": vision_flagged,
        "screen_notes": " | ".join(notes_parts),
    }
