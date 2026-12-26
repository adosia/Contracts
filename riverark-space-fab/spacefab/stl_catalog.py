"""High-performance 3D STL & Multi-Part Kit catalog, mesh pre-flight validator, and USD quoter.

Supports thousands of STL models and multi-part kits instantaneously via:
- Pre-computed `_catalog/catalog.json` & `_catalog/thumbs/*.png` acceleration when present
- `(mtime, size)` in-memory STL geometry caching for newly uploaded / dropped files
- Server-side faceted search, sorting, and pagination
- Designer Studio watertight pre-flight verification & kit publishing with Cardano ADA royalties
"""

from __future__ import annotations

import hashlib
import io
import json
import math
import os
import re
import struct
import time
import zipfile
from collections import Counter
from dataclasses import asdict, dataclass
from pathlib import Path
from typing import Any, Dict, Iterable, List, Optional, Tuple

from .kits_generator import ensure_flagship_kits
from .cardano_bond import DEFAULT_ADA_USD
from .shipping import get_shipping_price, quote_shipping_options
from .slicer import MATERIALS, estimate_slice

KIT_BUNDLE_DISCOUNT = 0.10  # 10% multi-part kit discount on material + machine time
MAX_BED_MM = (220.0, 220.0, 250.0)
DEFAULT_RA_DESIGNER_HANDLE = "RiverArk Official"
DEFAULT_RA_DESIGNER_PKH = "66666666666666666666666666666666666666666666666666666666"
DEFAULT_RA_DESIGNER_ADDR = "addr1qxriverarkofficialdesignstreasury00000000000000000000000000"


def infer_category(filename: str) -> str:
    low = filename.lower()
    if any(k in low for k in ("doomsday", "survival", "capsule", "filter", "water", "battery", "vault", "emergency", "hurricane", "solar", "radio", "seed")):
        return "Doomsday & Off-Grid"
    if any(k in low for k in ("landscape", "landscaping", "irrigation", "sprinkler", "drip", "lawn", "edging", "trellis", "mulch", "paver", "spigot", "fence", "pathway", "sapling")):
        return "Landscaping & Irrigation"
    if any(k in low for k in ("whistle", "wrench", "clamp", "tool", "tensioner", "spool", "hook", "bracket", "clip", "mount", "jig", "funnel")):
        return "Field Tools"
    if any(k in low for k in ("nozzle", "rocket", "space", "drone", "adapter", "gear")):
        return "Aerospace & Hardware"
    return "Storage & Desk"


def normalize_material(raw: str) -> str:
    up = (raw or "").upper()
    for m in ("PETG", "ASA", "ABS", "TPU", "PLA"):
        if m in up:
            return m
    return "PETG"


def infer_multi_color_and_paint(
    name: str,
    description: str,
    category: str = "",
    *,
    is_kit: bool = False,
    part_count: int = 1,
    explicit_mc: Any = None,
    explicit_paint_note: str = "",
) -> Tuple[Dict[str, Any], str]:
    """Return (multi_color_info, paint_note) honoring explicit metadata with smart fallbacks."""
    low = f"{name} {description} {category}".lower()

    # 1. Paint / finishing note
    paint_note = str(explicit_paint_note or "").strip()
    if not paint_note:
        if any(k in low for k in ("domino", "pip", "braille", "tactile", "measuring spoon", "measuring cup", "engraved", "embossed", "debossed", "recessed")):
            paint_note = (
                "Single-color prints look sharpest if you fill the recessed pips, numbers, or raised lettering "
                "with a fine-tip acrylic paint pen and wipe the flat surface clean."
            )
        elif any(k in low for k in ("1:64", "1:12", "1:10", "28 mm", "28mm", "dungeon", "terrain", "miniature", "railroad", "scenery", "diorama", "cosplay", "scale model")):
            paint_note = (
                "Ships in solid filament color; primer and acrylic model paint or a dark wash are recommended "
                "to bring out panel lines, trim, and scale details."
            )
        elif is_kit and part_count >= 2:
            paint_note = (
                "Looks best in Two-Tone (contrasting primary and accent colors) or with hand-painted accents on clips, labels, or trim."
            )

    # 2. Multi-color capability metadata
    if isinstance(explicit_mc, dict) and explicit_mc.get("mode"):
        mode = str(explicit_mc.get("mode")).strip().lower()
        if mode not in ("split_parts", "layer_swap", "ams_inlay"):
            mode = "split_parts"
        ams_req = bool(explicit_mc.get("ams_required", mode == "ams_inlay"))
        surcharge = 4.0 if mode == "ams_inlay" else 2.0
        hint = str(explicit_mc.get("hint") or "").strip() or (
            "Flush multi-color inlay printed on AMS / MMU capable makers."
            if mode == "ams_inlay"
            else (
                f"Filament color swap at Z={explicit_mc['color_swap_z_mm']} mm for crisp contrasting text/details."
                if mode == "layer_swap" and explicit_mc.get("color_swap_z_mm")
                else "Contrasting accent color printed on separate parts or trim (works on any maker node)."
            )
        )
        return (
            {
                "available": True,
                "mode": mode,
                "surcharge_usd": surcharge,
                "ams_required": ams_req,
                "color_swap_z_mm": explicit_mc.get("color_swap_z_mm"),
                "accent_parts": list(explicit_mc.get("accent_parts") or []),
                "default_primary_color": str(explicit_mc.get("default_primary_color") or ""),
                "default_accent_color": str(explicit_mc.get("default_accent_color") or ""),
                "hint": hint,
            },
            paint_note,
        )

    if any(k in low for k in ("status sign", "tactile", "braille", "marker", "tag", "label", "domino", "dice", "sign")):
        return (
            {
                "available": True,
                "mode": "layer_swap",
                "surcharge_usd": 2.0,
                "ams_required": False,
                "color_swap_z_mm": None,
                "accent_parts": [],
                "default_primary_color": "",
                "default_accent_color": "",
                "hint": "Two-tone filament swap for crisp contrasting raised text, numbers, or markers (works on any maker node).",
            },
            paint_note,
        )
    if is_kit and part_count >= 2:
        return (
            {
                "available": True,
                "mode": "split_parts",
                "surcharge_usd": 2.0,
                "ams_required": False,
                "color_swap_z_mm": None,
                "accent_parts": [],
                "default_primary_color": "",
                "default_accent_color": "",
                "hint": "Two-tone build: main body in Primary color, accent parts/clips/brackets in Accent color.",
            },
            paint_note,
        )
    return (
        {
            "available": False,
            "mode": "single",
            "surcharge_usd": 0.0,
            "ams_required": False,
            "color_swap_z_mm": None,
            "accent_parts": [],
            "default_primary_color": "",
            "default_accent_color": "",
            "hint": "",
        },
        paint_note,
    )


def infer_safety_guardrails(
    name: str,
    text: str,
    explicit_req: Any = None,
    explicit_fit: Optional[str] = None,
) -> Dict[str, Any]:
    """Return required_materials & fit_check_prompt from explicit catalog/kit metadata or smart fallbacks.

    When explicit_req is provided (even an empty list [] meaning PLA-safe), or explicit_fit is
    provided (even an empty string "" meaning no fit check), honor it directly without falling back
    to keyword heuristics.
    """
    req: List[str] = []
    if explicit_req is not None:
        if isinstance(explicit_req, list):
            for m in explicit_req:
                up = str(m).strip().upper()
                if up in ("PLA", "PETG", "ABS", "ASA", "TPU") and up not in req:
                    req.append(up)
    else:
        hay = f"{name} {text}".lower()
        if any(k in hay for k in ("dishwasher", "hot water", "boiling", "exhaust", "oven")):
            req = ["ABS", "ASA"]
        elif any(k in hay for k in ("car ", "dash", "vehicle", "overland", "starlink", "solar", "outdoor", "boat", "marine", "kayak", "rv ", "rain barrel", "hose", "landscape", "landscaping", "irrigation", "sprinkler", "drip", "lawn", "edging", "trellis", "mulch", "paver", "spigot", "fence", "pathway", "sapling")):
            req = ["PETG", "ASA", "ABS"]

    if explicit_fit is not None:
        fit_prompt = str(explicit_fit).strip()
    else:
        hay = f"{name} {text}".lower()
        fit_prompt = ""
        m = re.search(r"(\d+(?:\.\d+)?\s*mm|\d+/\d+\s*in\b|wide[- ]mouth|regular[- ]mouth)", hay)
        if m and any(k in hay for k in ("pipe", "conduit", "mason", "bottle", "clamp", "bar", "pole", "slat", "tube", "hose", "vial", "container", "cereal")):
            fit_prompt = f"Confirm your matching hardware/item size ({m.group(1)}) before ordering this custom-fitted part."

    return {
        "required_materials": req,
        "fit_check_prompt": fit_prompt,
    }


def derive_pkh_from_address(addr: str) -> str:
    """Derive a deterministic 28-byte (56-hex) payment key hash placeholder if raw hex isn't given."""
    clean = (addr or "").strip()
    if len(clean) == 56 and all(c in "0123456789abcdefABCDEF" for c in clean):
        return clean.lower()
    if not clean:
        return DEFAULT_RA_DESIGNER_PKH
    return hashlib.blake2b(clean.encode("utf-8"), digest_size=28).hexdigest()


@dataclass
class ModelStats:
    model_id: str
    name: str
    filename: str
    triangles: int
    size_x_mm: float
    size_y_mm: float
    size_z_mm: float
    volume_cm3: float
    file_bytes: int

    def quote(
        self,
        material: str = "PLA",
        quantity: int = 1,
        layer_height: str = "0.20",
        infill_pct: int = 20,
        supports: bool = False,
        shipping_method: str = "usps_ground",
        royalty_ada: float = 0.0,
        ada_usd: float = DEFAULT_ADA_USD,
    ) -> Dict[str, object]:
        qty = max(1, int(quantity))
        sliced = estimate_slice(
            volume_cm3=self.volume_cm3,
            material=material,
            layer_height=layer_height,
            infill_pct=infill_pct,
            supports=supports,
            quantity=qty,
        )
        designer_fee_usd = round(max(0.0, float(royalty_ada)) * qty * float(ada_usd), 2)
        item_price_usd = round(float(sliced["item_price_usd"]) + designer_fee_usd, 2)
        subtotal_usd = round(item_price_usd + float(sliced["handling_usd"]), 2)
        ship = get_shipping_price(shipping_method, float(sliced["filament_grams"]))
        shipping_usd = float(ship["price_usd"])
        total_usd = round(subtotal_usd + shipping_usd, 2)
        return {
            **sliced,
            "designer_fee_usd": designer_fee_usd,
            "item_price_usd": item_price_usd,
            "subtotal_usd": subtotal_usd,
            "shipping_method": ship["id"],
            "shipping_label": ship["label"],
            "shipping_carrier": ship["carrier"],
            "shipping_eta": ship["eta"],
            "shipping_usd": shipping_usd,
            "shipping_options": quote_shipping_options(float(sliced["filament_grams"])),
            "total_usd": total_usd,
        }

    def to_dict(
        self,
        material: str = "PLA",
        layer_height: str = "0.20",
        infill_pct: int = 20,
        supports: bool = False,
        quantity: int = 1,
        shipping_method: str = "usps_ground",
        extra: Optional[Dict[str, Any]] = None,
    ) -> Dict[str, object]:
        out = asdict(self)
        meta = extra or {}
        out["item_type"] = "single"
        out["category"] = str(meta.get("category") or infer_category(self.filename))
        out["tagline"] = str(meta.get("tagline") or meta.get("notes") or "")
        out["description"] = str(meta.get("description") or meta.get("notes") or "")
        out["recommended_material"] = normalize_material(str(meta.get("recommended_material") or meta.get("material") or "PLA"))
        out["demand_tier"] = str(meta.get("demand_tier") or "B")
        out["thumb_url"] = str(meta.get("thumb_url") or "")
        out["designer_handle"] = str(meta.get("designer_handle") or DEFAULT_RA_DESIGNER_HANDLE)
        out["designer_address"] = str(meta.get("designer_address") or DEFAULT_RA_DESIGNER_ADDR)
        out["designer_pkh"] = str(meta.get("designer_pkh") or derive_pkh_from_address(out["designer_address"]))
        out["royalty_ada"] = float(meta.get("royalty_ada") if meta.get("royalty_ada") is not None else 1.0)
        out["is_ra_official"] = bool(meta.get("is_ra_official", True))
        out["designer_icon_url"] = str(
            meta.get("designer_icon_url")
            or ("/assets/riverark-mark.png" if out["is_ra_official"] else "")
        )
        out["license"] = str(meta.get("license") or "MIT Open Hardware")
        out["designer_user_id"] = str(meta.get("designer_user_id") or "")
        # Default lifetime .STL download pricing for single components: $0.25 personal / $9.95 commercial
        raw_p = meta.get("personal_download_usd")
        raw_c = meta.get("commercial_license_usd")
        out["personal_download_usd"] = round(max(0.0, float(0.25 if raw_p is None else raw_p)), 2)
        out["commercial_license_usd"] = round(max(0.0, float(9.95 if raw_c is None else raw_c)), 2)
        guards = infer_safety_guardrails(
            self.name,
            f"{out['tagline']} {out['description']}",
            explicit_req=meta["required_materials"] if "required_materials" in meta else None,
            explicit_fit=str(meta["fit_check_prompt"] or "") if "fit_check_prompt" in meta else None,
        )
        out["required_materials"] = guards["required_materials"]
        out["fit_check_prompt"] = guards["fit_check_prompt"]
        out["hardware_needed"] = list(meta.get("hardware_needed") or [])
        out["print_notes"] = str(meta.get("print_notes") or meta.get("notes") or "")
        mc_info, p_note = infer_multi_color_and_paint(
            self.name,
            f"{out['tagline']} {out['description']} {out['print_notes']}",
            out["category"],
            is_kit=False,
            part_count=1,
            explicit_mc=meta.get("multi_color"),
            explicit_paint_note=str(meta.get("paint_note") or ""),
        )
        out["multi_color"] = mc_info
        out["paint_note"] = p_note
        raw_tags = meta.get("tags")
        if raw_tags:
            out["tags"] = [str(t).lower() for t in raw_tags]
        else:
            out["tags"] = [w for w in re.split(r"[-_.\s]+", self.model_id.lower()) if len(w) > 1]
        out["quote"] = self.quote(
            material=material,
            quantity=quantity,
            layer_height=layer_height,
            infill_pct=infill_pct,
            supports=supports,
            shipping_method=shipping_method,
            royalty_ada=float(out["royalty_ada"]),
        )
        return out


def _signed_tet_volume(
    v0: Tuple[float, float, float],
    v1: Tuple[float, float, float],
    v2: Tuple[float, float, float],
) -> float:
    return (
        v0[0] * (v1[1] * v2[2] - v1[2] * v2[1])
        - v0[1] * (v1[0] * v2[2] - v1[2] * v2[0])
        + v0[2] * (v1[0] * v2[1] - v1[1] * v2[0])
    ) / 6.0


def _is_binary_stl(data: bytes) -> bool:
    if len(data) < 84:
        return False
    tri_count = struct.unpack_from("<I", data, 80)[0]
    expected_size = 84 + tri_count * 50
    if expected_size == len(data):
        return True
    return not data[:80].lstrip().startswith(b"solid")


def parse_stl_bytes(data: bytes) -> Tuple[int, Tuple[float, float, float], float]:
    """Return (triangle_count, (dx_mm, dy_mm, dz_mm), volume_cm3)."""
    min_x = min_y = min_z = float("inf")
    max_x = max_y = max_z = float("-inf")
    vol_mm3 = 0.0
    triangles = 0

    if _is_binary_stl(data):
        tri_count = struct.unpack_from("<I", data, 80)[0]
        offset = 84
        max_possible = (len(data) - 84) // 50
        tri_count = min(tri_count, max_possible)
        for _ in range(tri_count):
            v0 = struct.unpack_from("<fff", data, offset + 12)
            v1 = struct.unpack_from("<fff", data, offset + 24)
            v2 = struct.unpack_from("<fff", data, offset + 36)
            offset += 50
            triangles += 1
            vol_mm3 += _signed_tet_volume(v0, v1, v2)
            for vx, vy, vz in (v0, v1, v2):
                if vx < min_x:
                    min_x = vx
                if vx > max_x:
                    max_x = vx
                if vy < min_y:
                    min_y = vy
                if vy > max_y:
                    max_y = vy
                if vz < min_z:
                    min_z = vz
                if vz > max_z:
                    max_z = vz
    else:
        text = data.decode("utf-8", errors="ignore")
        verts: List[Tuple[float, float, float]] = []
        for match in re.finditer(
            r"vertex\s+([-+0-9.eE]+)\s+([-+0-9.eE]+)\s+([-+0-9.eE]+)", text
        ):
            v = (float(match.group(1)), float(match.group(2)), float(match.group(3)))
            verts.append(v)
            vx, vy, vz = v
            if vx < min_x:
                min_x = vx
            if vx > max_x:
                max_x = vx
            if vy < min_y:
                min_y = vy
            if vy > max_y:
                max_y = vy
            if vz < min_z:
                min_z = vz
            if vz > max_z:
                max_z = vz
            if len(verts) == 3:
                vol_mm3 += _signed_tet_volume(verts[0], verts[1], verts[2])
                triangles += 1
                verts.clear()

    if triangles == 0:
        raise ValueError("STL file contains no valid triangles.")

    dx = round(max_x - min_x, 2)
    dy = round(max_y - min_y, 2)
    dz = round(max_z - min_z, 2)
    volume_cm3 = round(abs(vol_mm3) / 1000.0, 2)
    if volume_cm3 <= 0.0:
        volume_cm3 = round(max(1.0, (dx * dy * dz * 0.25) / 1000.0), 2)
    return triangles, (dx, dy, dz), volume_cm3


def validate_stl_preflight(data: bytes, filename: str = "model.stl") -> Dict[str, Any]:
    """Run watertight manifold, bounding-box bed fit, and printability checks for Designer Studio."""
    if len(data) > 25 * 1024 * 1024:
        raise ValueError("STL exceeds 25 MB upload limit.")

    min_x = min_y = min_z = float("inf")
    max_x = max_y = max_z = float("-inf")
    vol_mm3 = 0.0
    triangles = 0
    edge_counts: Counter = Counter()

    def qv(v: Tuple[float, float, float]) -> Tuple[int, int, int]:
        return (int(round(v[0] * 1000)), int(round(v[1] * 1000)), int(round(v[2] * 1000)))

    def record_tri(v0: Tuple[float, float, float], v1: Tuple[float, float, float], v2: Tuple[float, float, float]) -> None:
        nonlocal min_x, min_y, min_z, max_x, max_y, max_z, vol_mm3, triangles
        triangles += 1
        vol_mm3 += _signed_tet_volume(v0, v1, v2)
        for vx, vy, vz in (v0, v1, v2):
            if vx < min_x: min_x = vx
            if vx > max_x: max_x = vx
            if vy < min_y: min_y = vy
            if vy > max_y: max_y = vy
            if vz < min_z: min_z = vz
            if vz > max_z: max_z = vz
        # Quantized undirected edge check (watertight closed mesh has every edge shared by >=2 tris)
        if triangles <= 150000:
            a, b, c = qv(v0), qv(v1), qv(v2)
            for p, q in ((a, b), (b, c), (c, a)):
                edge_counts[(p, q) if p < q else (q, p)] += 1

    if _is_binary_stl(data):
        tri_count = min(struct.unpack_from("<I", data, 80)[0], (len(data) - 84) // 50)
        offset = 84
        for _ in range(tri_count):
            v0 = struct.unpack_from("<fff", data, offset + 12)
            v1 = struct.unpack_from("<fff", data, offset + 24)
            v2 = struct.unpack_from("<fff", data, offset + 36)
            offset += 50
            record_tri(v0, v1, v2)
    else:
        text = data.decode("utf-8", errors="ignore")
        verts: List[Tuple[float, float, float]] = []
        for match in re.finditer(r"vertex\s+([-+0-9.eE]+)\s+([-+0-9.eE]+)\s+([-+0-9.eE]+)", text):
            verts.append((float(match.group(1)), float(match.group(2)), float(match.group(3))))
            if len(verts) == 3:
                record_tri(verts[0], verts[1], verts[2])
                verts.clear()

    if triangles == 0:
        raise ValueError("STL file contains no valid triangles.")

    dx = round(max_x - min_x, 2)
    dy = round(max_y - min_y, 2)
    dz = round(max_z - min_z, 2)
    vol_cm3 = round(abs(vol_mm3) / 1000.0, 2)
    open_edges = sum(1 for c in edge_counts.values() if c == 1)
    watertight = open_edges == 0
    fits_bed = dx <= MAX_BED_MM[0] and dy <= MAX_BED_MM[1] and dz <= MAX_BED_MM[2]
    warnings: List[str] = []
    if not watertight:
        warnings.append(f"Mesh has {open_edges} open boundary edge(s) - repair manifold before production printing.")
    if not fits_bed:
        warnings.append(f"Dimensions ({dx}x{dy}x{dz} mm) exceed standard 220x220x250 mm build plate.")
    if vol_cm3 <= 0.05:
        warnings.append("Mesh volume is extremely small; check STL units (must be millimeters).")

    est = estimate_slice(max(0.5, vol_cm3), material="PETG", layer_height="0.20", infill_pct=20)
    return {
        "ok": True,
        "filename": sanitize_filename(filename),
        "triangles": triangles,
        "size_x_mm": dx,
        "size_y_mm": dy,
        "size_z_mm": dz,
        "volume_cm3": vol_cm3,
        "file_bytes": len(data),
        "watertight": watertight,
        "open_edges": open_edges,
        "fits_bed": fits_bed,
        "warnings": warnings,
        "estimated_grams": est["filament_grams"],
        "estimated_hours": est["print_hours"],
        "estimated_print_usd": round(float(est["material_usd"]) + float(est["machine_usd"]), 2),
        "sha256": hashlib.sha256(data).hexdigest(),
    }


def _pretty_name(filename: str) -> str:
    stem = Path(filename).stem
    return re.sub(r"[-_]+", " ", stem).strip().title()


def sanitize_filename(filename: str) -> str:
    base = os.path.basename(filename).strip()
    base = re.sub(r"[^A-Za-z0-9._-]+", "-", base)
    if not base.lower().endswith(".stl"):
        base += ".stl"
    if base.startswith("."):
        base = "model" + base
    return base


def sanitize_slug(text: str) -> str:
    slug = re.sub(r"[^a-z0-9]+", "-", (text or "").strip().lower()).strip("-")
    return slug or f"design-{int(time.time())}"


class ModelCatalog:
    def __init__(self, models_dir: Path):
        self.models_dir = Path(models_dir)
        self.models_dir.mkdir(parents=True, exist_ok=True)
        ensure_sample_models(self.models_dir)
        ensure_flagship_kits(self.models_dir)
        # Fast caches so 3,200+ STLs & 575+ kits respond in <25ms!
        self._stl_cache: Dict[str, Tuple[float, int, ModelStats]] = {}
        self._catalog_json_mtime: float = -1.0
        self._indexed_models: Dict[str, Dict[str, Any]] = {}
        self._indexed_kit_files: Dict[str, Dict[str, Any]] = {}
        self._thumb_files: set = set()
        self._kit_cache: Dict[str, Tuple[float, Dict[str, Any]]] = {}
        self._raw_models_cache: Tuple[float, List[Tuple[ModelStats, Dict[str, Any]]]] = (0.0, [])
        self._dir_sig: Tuple[float, float, float] = (-1.0, -1.0, -1.0)
        self._dir_sig_checked_at: float = 0.0
        self._quoted_snapshot_cache: Dict[Tuple[Any, ...], Tuple[List[Dict[str, Any]], List[Dict[str, Any]], Dict[str, str]]] = {}
        self._refresh_external_index()

    def _compute_dir_sig(self) -> Tuple[float, float, float]:
        cat_json = self.models_dir / "_catalog" / "catalog.json"
        kits_dir = self.models_dir / "kits"
        try:
            c_mt = cat_json.stat().st_mtime if cat_json.is_file() else 0.0
        except OSError:
            c_mt = 0.0
        try:
            m_mt = self.models_dir.stat().st_mtime if self.models_dir.is_dir() else 0.0
        except OSError:
            m_mt = 0.0
        try:
            k_mt = kits_dir.stat().st_mtime if kits_dir.is_dir() else 0.0
        except OSError:
            k_mt = 0.0
        return (c_mt, m_mt, k_mt)

    def _invalidate_catalog_caches(self) -> None:
        self._raw_models_cache = (0.0, [])
        self._quoted_snapshot_cache.clear()
        self._dir_sig = (-1.0, -1.0, -1.0)
        self._dir_sig_checked_at = 0.0

    def _refresh_external_index(self) -> None:
        """Load pre-computed `_catalog/catalog.json` & `_catalog/thumbs/` if present/updated."""
        cat_dir = self.models_dir / "_catalog"
        cat_json = cat_dir / "catalog.json"
        if not cat_json.is_file():
            return
        try:
            mtime = cat_json.stat().st_mtime
            if mtime == self._catalog_json_mtime:
                return
            data = json.loads(cat_json.read_text(encoding="utf-8"))
            by_file: Dict[str, Dict[str, Any]] = {}
            for m in data.get("models") or []:
                f = str(m.get("file") or "").strip()
                if f:
                    by_file[f] = m
            kf_map: Dict[str, Dict[str, Any]] = {}
            for kf in data.get("kit_files") or []:
                f = str(kf.get("file") or "").strip()
                if f:
                    kf_map[f] = kf
            thumbs_dir = cat_dir / "thumbs"
            thumb_set = (
                {
                    p.name
                    for p in thumbs_dir.iterdir()
                    if p.is_file() and p.suffix.lower() in (".png", ".jpg", ".jpeg", ".webp")
                }
                if thumbs_dir.is_dir()
                else set()
            )
            self._indexed_models = by_file
            self._indexed_kit_files = kf_map
            self._thumb_files = thumb_set
            self._catalog_json_mtime = mtime
            self._kit_cache.clear()
            self._raw_models_cache = (0.0, [])
            self._quoted_snapshot_cache.clear()
        except Exception:
            return

    def get_thumb_path(self, filename: str) -> Path:
        safe = os.path.basename(filename).strip()
        if not safe or safe.startswith(".") or not safe.lower().endswith((".png", ".jpg", ".jpeg", ".webp")):
            raise FileNotFoundError(f"Thumbnail not found: {filename}")
        thumbs_dir = (self.models_dir / "_catalog" / "thumbs").resolve()
        target = (thumbs_dir / safe).resolve()
        if not str(target).startswith(str(thumbs_dir)) or not target.is_file():
            raise FileNotFoundError(f"Thumbnail not found: {filename}")
        return target

    def _resolve_thumb_url(self, rel_thumb: str) -> str:
        if not rel_thumb:
            return ""
        name = os.path.basename(rel_thumb)
        if name in self._thumb_files:
            return f"/api/thumbs/{name}"
        return ""

    def _load_sidecar_meta(self, stl_path: Path) -> Dict[str, Any]:
        meta_path = stl_path.with_suffix(".meta.json")
        if meta_path.is_file():
            try:
                return json.loads(meta_path.read_text(encoding="utf-8"))
            except Exception:
                return {}
        return {}

    def _stats_from_path_fast(self, path: Path, rel_key: Optional[str] = None) -> ModelStats:
        """Return ModelStats in O(1) using `_catalog/catalog.json` or `(mtime, size)` cache."""
        if rel_key and rel_key in self._indexed_models:
            m = self._indexed_models[rel_key]
            sz = m.get("size_mm") or [10.0, 10.0, 10.0]
            return ModelStats(
                model_id=path.stem,
                name=str(m.get("name") or _pretty_name(path.name)),
                filename=path.name,
                triangles=int(m.get("triangles") or 0),
                size_x_mm=round(float(sz[0]), 2),
                size_y_mm=round(float(sz[1]), 2),
                size_z_mm=round(float(sz[2]), 2),
                volume_cm3=round(max(0.1, float(m.get("volume_cm3") or 1.0)), 2),
                file_bytes=0,
            )
        if rel_key and rel_key in self._indexed_kit_files:
            kf = self._indexed_kit_files[rel_key]
            sz = kf.get("size_mm") or [10.0, 10.0, 10.0]
            # Look up volume from indexed_models by source_id if available
            vol = round(max(0.5, (float(sz[0]) * float(sz[1]) * float(sz[2]) * 0.22) / 1000.0), 2)
            src_id = str(kf.get("source_id") or "")
            if src_id:
                src_match = self._indexed_models.get(f"kits/{src_id}.stl") or self._indexed_models.get(f"{src_id}.stl")
                if src_match and src_match.get("volume_cm3"):
                    vol = round(max(0.1, float(src_match["volume_cm3"])), 2)
            return ModelStats(
                model_id=path.stem,
                name=_pretty_name(path.name),
                filename=path.name,
                triangles=int(kf.get("triangles") or 0),
                size_x_mm=round(float(sz[0]), 2),
                size_y_mm=round(float(sz[1]), 2),
                size_z_mm=round(float(sz[2]), 2),
                volume_cm3=vol,
                file_bytes=0,
            )

        st = path.stat()
        ckey = str(path)
        cached = self._stl_cache.get(ckey)
        if cached and cached[0] == st.st_mtime and cached[1] == st.st_size:
            return cached[2]
        stats = self.inspect_file(path)
        self._stl_cache[ckey] = (st.st_mtime, st.st_size, stats)
        return stats

    def _raw_models_list(self) -> List[Tuple[ModelStats, Dict[str, Any]]]:
        now = time.monotonic()
        if self._raw_models_cache[1] and (now - self._raw_models_cache[0]) < 3.0:
            return self._raw_models_cache[1]
        self._refresh_external_index()
        out: List[Tuple[ModelStats, Dict[str, Any]]] = []
        for path in sorted(self.models_dir.glob("*.stl")):
            try:
                idx_meta = self._indexed_models.get(path.name) or {}
                sidecar = self._load_sidecar_meta(path)
                stats = self._stats_from_path_fast(path, rel_key=path.name)
                merged_meta: Dict[str, Any] = {}
                if idx_meta:
                    merged_meta["category"] = idx_meta.get("category") or idx_meta.get("app_category") or infer_category(path.name)
                    merged_meta["notes"] = idx_meta.get("notes") or ""
                    merged_meta["material"] = idx_meta.get("material") or "PLA"
                    merged_meta["demand_tier"] = idx_meta.get("demand_tier") or "B"
                    merged_meta["thumb_url"] = self._resolve_thumb_url(str(idx_meta.get("thumb") or ""))
                    if "required_materials" in idx_meta:
                        merged_meta["required_materials"] = idx_meta["required_materials"]
                    if "fit_check_prompt" in idx_meta:
                        merged_meta["fit_check_prompt"] = idx_meta["fit_check_prompt"]
                    if "hardware_needed" in idx_meta:
                        merged_meta["hardware_needed"] = idx_meta["hardware_needed"]
                    if "print_notes" in idx_meta:
                        merged_meta["print_notes"] = idx_meta["print_notes"]
                merged_meta.update(sidecar)
                out.append((stats, merged_meta))
            except Exception:
                continue
        self._raw_models_cache = (now, out)
        return out

    def list_models(
        self,
        material: str = "PLA",
        layer_height: str = "0.20",
        infill_pct: int = 20,
        supports: bool = False,
        quantity: int = 1,
        shipping_method: str = "usps_ground",
    ) -> List[Dict[str, object]]:
        items: List[Dict[str, object]] = []
        for stats, meta in self._raw_models_list():
            items.append(
                stats.to_dict(
                    material=material,
                    layer_height=layer_height,
                    infill_pct=infill_pct,
                    supports=supports,
                    quantity=quantity,
                    shipping_method=shipping_method,
                    extra=meta,
                )
            )
        return items

    def _load_kit_geometry_cached(self, manifest_path: Path) -> Dict[str, Any]:
        st = manifest_path.stat()
        ckey = str(manifest_path)
        cached = self._kit_cache.get(ckey)
        if cached and cached[0] == st.st_mtime:
            return cached[1]

        meta = json.loads(manifest_path.read_text(encoding="utf-8"))
        kit_dir = manifest_path.parent
        kit_id = str(meta.get("kit_id") or meta.get("id") or kit_dir.name)

        parts_out: List[Dict[str, Any]] = []
        total_vol_cm3 = 0.0
        total_tris = 0
        total_pieces = 0
        max_x = max_y = max_z = 0.0
        thumb_url = ""

        raw_parts = meta.get("parts") or [
            {"filename": fp.name} for fp in sorted(kit_dir.glob("*.stl"))
        ]
        for p in raw_parts:
            if isinstance(p, str):
                p = {"filename": p}
            fname = str(p.get("filename") or p.get("file") or p.get("stl") or "").strip()
            if not fname:
                continue
            p_path = kit_dir / os.path.basename(fname)
            if not p_path.is_file():
                continue
            rel_key = f"kits/{kit_dir.name}/{p_path.name}"
            stats = self._stats_from_path_fast(p_path, rel_key=rel_key)
            p_qty = max(1, int(p.get("quantity") or p.get("qty") or 1))
            total_vol_cm3 += stats.volume_cm3 * p_qty
            total_tris += stats.triangles * p_qty
            total_pieces += p_qty
            max_x = max(max_x, stats.size_x_mm)
            max_y = max(max_y, stats.size_y_mm)
            max_z = max(max_z, stats.size_z_mm)

            kf = self._indexed_kit_files.get(rel_key) or {}
            copy_of = str(kf.get("copy_of") or "").strip()
            src_id = str(kf.get("source_id") or "").strip().replace("/", "--")
            cands = [
                f"{kit_id}--{p_path.stem}.png",
                f"{src_id}.png" if src_id else "",
                f"{copy_of}.png" if copy_of else "",
                f"{p_path.stem}.png",
            ]
            part_thumb_url = ""
            for cand in cands:
                if cand and cand in self._thumb_files:
                    part_thumb_url = f"/api/thumbs/{cand}"
                    break
            if not thumb_url and part_thumb_url:
                thumb_url = part_thumb_url

            parts_out.append(
                {
                    "part_id": str(p.get("part_id") or p.get("id") or stats.model_id),
                    "name": str(p.get("name") or p.get("title") or stats.name),
                    "filename": stats.filename,
                    "quantity": p_qty,
                    "role": str(p.get("role") or p.get("description") or p.get("notes") or ""),
                    "triangles": stats.triangles,
                    "size_x_mm": stats.size_x_mm,
                    "size_y_mm": stats.size_y_mm,
                    "size_z_mm": stats.size_z_mm,
                    "volume_cm3": stats.volume_cm3,
                    "thumb_url": part_thumb_url,
                    "stl_url": f"/api/kits/{kit_id}/parts/{stats.filename}",
                }
            )

        if not parts_out:
            raise ValueError(f"Kit {kit_id} has no valid STL parts.")

        # Showcase up to 4 visually distinct hero components (largest volume first)
        # so multi-part kits display a meaningful collage instead of one tiny piece.
        seen_thumbs: set = set()
        part_thumbs: List[Dict[str, Any]] = []
        ranked_parts = sorted(
            enumerate(parts_out),
            key=lambda pair: (-float(pair[1]["volume_cm3"]), pair[0]),
        )
        for _, pt in ranked_parts:
            tu = str(pt.get("thumb_url") or "")
            if tu and tu not in seen_thumbs:
                seen_thumbs.add(tu)
                part_thumbs.append(
                    {
                        "name": pt["name"],
                        "quantity": pt["quantity"],
                        "thumb_url": tu,
                    }
                )
                if len(part_thumbs) >= 4:
                    break
        if part_thumbs:
            thumb_url = part_thumbs[0]["thumb_url"]

        hero_url = str(meta.get("hero_url") or "").strip()
        if not hero_url:
            for ext in ("webp", "jpg", "jpeg", "png"):
                hero_cand = f"kit-hero--{kit_id}.{ext}"
                if hero_cand in self._thumb_files:
                    hero_url = f"/api/thumbs/{hero_cand}"
                    break
        if hero_url:
            thumb_url = hero_url

        # Option A: Auto-scaled lifetime .STL licensing by unique STL part count
        uniq_parts = len(parts_out)
        if uniq_parts <= 5:
            def_pers_usd, def_comm_usd = 4.95, 29.95
        elif uniq_parts <= 10:
            def_pers_usd, def_comm_usd = 7.95, 49.95
        else:
            def_pers_usd, def_comm_usd = 12.95, 89.95

        designer_addr = str(meta.get("designer_address") or DEFAULT_RA_DESIGNER_ADDR)
        kit_name = str(meta.get("name") or _pretty_name(kit_id))
        kit_desc = str(meta.get("description") or "")
        kit_notes = str(meta.get("print_notes") or meta.get("assembly_notes") or "")
        guards = infer_safety_guardrails(
            kit_name,
            f"{meta.get('tagline', '')} {kit_desc} {kit_notes}",
            explicit_req=meta["required_materials"] if "required_materials" in meta else None,
            explicit_fit=str(meta["fit_check_prompt"] or "") if "fit_check_prompt" in meta else None,
        )
        kit_cat = str(meta.get("category") or "Doomsday & Off-Grid")
        mc_info, p_note = infer_multi_color_and_paint(
            kit_name,
            f"{meta.get('tagline', '')} {kit_desc} {kit_notes}",
            kit_cat,
            is_kit=True,
            part_count=uniq_parts,
            explicit_mc=meta.get("multi_color"),
            explicit_paint_note=str(meta.get("paint_note") or ""),
        )
        base = {
            "item_type": "kit",
            "kit_id": kit_id,
            "model_id": kit_id,
            "name": kit_name,
            "category": kit_cat,
            "tagline": str(meta.get("tagline") or ""),
            "description": kit_desc,
            "recommended_material": normalize_material(str(meta.get("recommended_material") or "PETG")),
            "difficulty": str(meta.get("difficulty") or "Easy"),
            "assembly_notes": str(meta.get("assembly_notes") or ""),
            "required_materials": guards["required_materials"],
            "fit_check_prompt": guards["fit_check_prompt"],
            "hardware_needed": list(meta.get("hardware_needed") or []),
            "print_notes": kit_notes,
            "multi_color": mc_info,
            "paint_note": p_note,
            "tags": [str(t).lower() for t in (meta.get("tags") or [])],
            "part_count": uniq_parts,
            "total_pieces": total_pieces,
            "parts": parts_out,
            "triangles": total_tris,
            "size_x_mm": round(max_x, 1),
            "size_y_mm": round(max_y, 1),
            "size_z_mm": round(max_z, 1),
            "volume_cm3": round(total_vol_cm3, 2),
            "thumb_url": thumb_url,
            "hero_url": hero_url,
            "part_thumbs": part_thumbs,
            "designer_handle": str(meta.get("designer_handle") or DEFAULT_RA_DESIGNER_HANDLE),
            "designer_address": designer_addr,
            "designer_pkh": str(meta.get("designer_pkh") or derive_pkh_from_address(designer_addr)),
            "royalty_ada": float(meta.get("royalty_ada") if meta.get("royalty_ada") is not None else 2.0),
            "is_ra_official": bool(meta.get("is_ra_official", True)),
            "designer_icon_url": str(
                meta.get("designer_icon_url")
                or ("/assets/riverark-mark.png" if bool(meta.get("is_ra_official", True)) else "")
            ),
            "license": str(meta.get("license") or "MIT Open Hardware"),
            "designer_user_id": str(meta.get("designer_user_id") or ""),
            "personal_download_usd": round(
                max(0.0, float(def_pers_usd if meta.get("personal_download_usd") is None else meta.get("personal_download_usd"))),
                2,
            ),
            "commercial_license_usd": round(
                max(0.0, float(def_comm_usd if meta.get("commercial_license_usd") is None else meta.get("commercial_license_usd"))),
                2,
            ),
        }
        self._kit_cache[ckey] = (st.st_mtime, base)
        return base

    def _quote_kit(
        self,
        base: Dict[str, Any],
        material: str = "PLA",
        layer_height: str = "0.20",
        infill_pct: int = 20,
        supports: bool = False,
        quantity: int = 1,
        shipping_method: str = "usps_ground",
    ) -> Dict[str, Any]:
        qty = max(1, int(quantity))
        sliced = estimate_slice(
            volume_cm3=float(base["volume_cm3"]),
            material=material,
            layer_height=layer_height,
            infill_pct=infill_pct,
            supports=supports,
            quantity=qty,
        )
        raw_print = float(sliced["material_usd"]) + float(sliced["machine_usd"])
        bundle_savings = round(raw_print * KIT_BUNDLE_DISCOUNT, 2)
        designer_fee_usd = round(max(0.0, float(base.get("royalty_ada") or 0.0)) * qty * float(DEFAULT_ADA_USD), 2)
        kit_item_price = round(max(1.0, raw_print - bundle_savings) + designer_fee_usd, 2)
        discounted_subtotal = round(kit_item_price + float(sliced["handling_usd"]), 2)
        ship = get_shipping_price(shipping_method, float(sliced["filament_grams"]))
        shipping_usd = float(ship["price_usd"])
        total_usd = round(discounted_subtotal + shipping_usd, 2)
        quote = {
            **sliced,
            "bundle_discount_usd": bundle_savings,
            "designer_fee_usd": designer_fee_usd,
            "item_price_usd": kit_item_price,
            "subtotal_usd": discounted_subtotal,
            "shipping_method": ship["id"],
            "shipping_label": ship["label"],
            "shipping_carrier": ship["carrier"],
            "shipping_eta": ship["eta"],
            "shipping_usd": shipping_usd,
            "shipping_options": quote_shipping_options(float(sliced["filament_grams"])),
            "total_usd": total_usd,
        }
        out = dict(base)
        out["quote"] = quote
        return out

    def list_kits(
        self,
        material: str = "PLA",
        layer_height: str = "0.20",
        infill_pct: int = 20,
        supports: bool = False,
        quantity: int = 1,
        shipping_method: str = "usps_ground",
    ) -> List[Dict[str, Any]]:
        self._refresh_external_index()
        kits_root = self.models_dir / "kits"
        if not kits_root.is_dir():
            return []
        kits: List[Dict[str, Any]] = []
        for manifest_path in sorted(kits_root.glob("*/kit.json")):
            try:
                base = self._load_kit_geometry_cached(manifest_path)
                kits.append(
                    self._quote_kit(
                        base,
                        material=material,
                        layer_height=layer_height,
                        infill_pct=infill_pct,
                        supports=supports,
                        quantity=quantity,
                        shipping_method=shipping_method,
                    )
                )
            except Exception:
                continue
        return kits

    def get_kit(
        self,
        kit_id: str,
        material: str = "PLA",
        layer_height: str = "0.20",
        infill_pct: int = 20,
        supports: bool = False,
        quantity: int = 1,
        shipping_method: str = "usps_ground",
    ) -> Dict[str, Any]:
        self._refresh_external_index()
        safe_id = re.sub(r"[^A-Za-z0-9_-]+", "", kit_id)
        manifest_path = self.models_dir / "kits" / safe_id / "kit.json"
        if not manifest_path.is_file():
            raise FileNotFoundError(f"Kit not found: {kit_id}")
        base = self._load_kit_geometry_cached(manifest_path)
        return self._quote_kit(
            base,
            material=material,
            layer_height=layer_height,
            infill_pct=infill_pct,
            supports=supports,
            quantity=quantity,
            shipping_method=shipping_method,
        )

    def get_single_item(
        self,
        model_id: str,
        material: str = "PLA",
        layer_height: str = "0.20",
        infill_pct: int = 20,
        supports: bool = False,
        quantity: int = 1,
        shipping_method: str = "usps_ground",
    ) -> Dict[str, Any]:
        self._refresh_external_index()
        path = self.get_model_path(model_id)
        stats = self._stats_from_path_fast(path, rel_key=path.name)
        idx_meta = self._indexed_models.get(path.name) or {}
        sidecar = self._load_sidecar_meta(path)
        merged_meta: Dict[str, Any] = {}
        if idx_meta:
            merged_meta["category"] = idx_meta.get("category") or idx_meta.get("app_category") or infer_category(path.name)
            merged_meta["notes"] = idx_meta.get("notes") or ""
            merged_meta["material"] = idx_meta.get("material") or "PLA"
            merged_meta["demand_tier"] = idx_meta.get("demand_tier") or "B"
            merged_meta["thumb_url"] = self._resolve_thumb_url(str(idx_meta.get("thumb") or ""))
            if "required_materials" in idx_meta:
                merged_meta["required_materials"] = idx_meta["required_materials"]
            if "fit_check_prompt" in idx_meta:
                merged_meta["fit_check_prompt"] = idx_meta["fit_check_prompt"]
            if "hardware_needed" in idx_meta:
                merged_meta["hardware_needed"] = idx_meta["hardware_needed"]
            if "print_notes" in idx_meta:
                merged_meta["print_notes"] = idx_meta["print_notes"]
        merged_meta.update(sidecar)
        return stats.to_dict(
            material=material,
            layer_height=layer_height,
            infill_pct=infill_pct,
            supports=supports,
            quantity=quantity,
            shipping_method=shipping_method,
            extra=merged_meta,
        )

    def get_kit_part_path(self, kit_id: str, filename: str) -> Path:
        safe_id = re.sub(r"[^A-Za-z0-9_-]+", "", kit_id)
        safe_file = sanitize_filename(filename)
        path = (self.models_dir / "kits" / safe_id / safe_file).resolve()
        root = (self.models_dir / "kits" / safe_id).resolve()
        if not str(path).startswith(str(root)) or not path.is_file():
            raise FileNotFoundError(f"Kit part not found: {kit_id}/{filename}")
        return path

    def _get_quoted_snapshot(
        self,
        material: str,
        layer_height: str,
        infill_pct: int,
        supports: bool,
        quantity: int,
        shipping_method: str,
    ) -> Tuple[List[Dict[str, Any]], List[Dict[str, Any]], Dict[str, str]]:
        """Return cached (kits, models, search_haystacks) for the given quote parameters."""
        now = time.monotonic()
        if (now - self._dir_sig_checked_at) >= 10.0 or self._dir_sig == (-1.0, -1.0, -1.0):
            sig = self._compute_dir_sig()
            self._dir_sig_checked_at = now
            if sig != self._dir_sig:
                self._dir_sig = sig
                self._refresh_external_index()
                self._raw_models_cache = (0.0, [])
                self._quoted_snapshot_cache.clear()

        qkey = (
            str(material).upper(),
            str(layer_height),
            int(infill_pct),
            bool(supports),
            int(quantity),
            str(shipping_method).lower(),
        )
        cached = self._quoted_snapshot_cache.get(qkey)
        if cached is not None:
            return cached

        kits = self.list_kits(
            material=material,
            layer_height=layer_height,
            infill_pct=infill_pct,
            supports=supports,
            quantity=quantity,
            shipping_method=shipping_method,
        )
        models = self.list_models(
            material=material,
            layer_height=layer_height,
            infill_pct=infill_pct,
            supports=supports,
            quantity=quantity,
            shipping_method=shipping_method,
        )
        hays: Dict[str, str] = {}
        for item in kits + models:
            dkey = f"{item['item_type']}:{item['model_id']}"
            hays[dkey] = " ".join(
                [
                    str(item.get("name", "")),
                    str(item.get("category", "")),
                    str(item.get("tagline", "")),
                    str(item.get("description", "")),
                    str(item.get("recommended_material", "")),
                    str(item.get("designer_handle", "")),
                    " ".join(item.get("tags") or []),
                    " ".join(p.get("name", "") for p in (item.get("parts") or [])),
                ]
            ).lower()

        if len(self._quoted_snapshot_cache) >= 8:
            self._quoted_snapshot_cache.clear()
        snap = (kits, models, hays)
        self._quoted_snapshot_cache[qkey] = snap
        return snap

    def search_index(
        self,
        q: str = "",
        category: str = "",
        item_type: str = "all",
        limit: int = 40,
    ) -> Dict[str, Any]:
        """Lightweight search across the entire catalog for searchable pickers (Design Packs, Test-Print Bed)."""
        base_kits, base_models, hay_map = self._get_quoted_snapshot(
            material="PLA",
            layer_height="0.20",
            infill_pct=20,
            supports=False,
            quantity=1,
            shipping_method="usps_ground",
        )
        all_items_full = base_kits + base_models
        type_filter = (item_type or "all").strip().lower()
        cat_filter = (category or "").strip().lower()
        query = (q or "").strip().lower()
        q_tokens = query.split() if query else []
        lim = max(1, min(100, int(limit or 40)))

        cat_counter = Counter(str(x["category"]) for x in all_items_full)
        all_cats = [c for c, _ in cat_counter.most_common()]

        if type_filter in ("kit", "kits"):
            pool = base_kits
        elif type_filter in ("single", "singles", "model"):
            pool = base_models
        else:
            pool = all_items_full

        matched: List[Dict[str, Any]] = []
        for item in pool:
            if cat_filter and cat_filter != "all" and str(item["category"]).lower() != cat_filter:
                continue
            if q_tokens:
                dkey = f"{item['item_type']}:{item['model_id']}"
                hay = hay_map.get(dkey, "")
                if not all(tok in hay for tok in q_tokens):
                    continue
            matched.append(item)

        if query:
            # Rank exact/prefix name matches ahead of body-only matches
            def _rank(it: Dict[str, Any]) -> Tuple[int, int, str]:
                nm = str(it.get("name") or "").lower()
                if nm == query:
                    score = 0
                elif nm.startswith(query):
                    score = 1
                elif query in nm:
                    score = 2
                else:
                    score = 3
                return (score, 0 if it.get("item_type") == "kit" else 1, nm)
            matched.sort(key=_rank)

        def _build_plate_parts(it: Dict[str, Any]) -> List[Dict[str, Any]]:
            if it.get("item_type") == "kit":
                expanded: List[Dict[str, Any]] = []
                for p in (it.get("parts") or []):
                    qty = max(1, int(p.get("quantity") or 1))
                    entry = {
                        "name": str(p.get("name") or it["name"]),
                        "stl_url": str(p.get("stl_url") or ""),
                        "x_mm": round(float(p.get("size_x_mm") or 35.0), 1),
                        "y_mm": round(float(p.get("size_y_mm") or 35.0), 1),
                        "z_mm": round(float(p.get("size_z_mm") or 18.0), 1),
                    }
                    for _ in range(qty):
                        expanded.append(entry)
                        if len(expanded) >= 48:
                            return expanded
                return expanded
            return [
                {
                    "name": str(it["name"]),
                    "stl_url": f"/api/models/{it['model_id']}/stl",
                    "x_mm": round(float(it.get("size_x_mm") or 45.0), 1),
                    "y_mm": round(float(it.get("size_y_mm") or 45.0), 1),
                    "z_mm": round(float(it.get("size_z_mm") or 20.0), 1),
                }
            ]

        out_items = [
            {
                "design_key": f"{it['item_type']}:{it['model_id']}",
                "model_id": it["model_id"],
                "name": it["name"],
                "item_type": it["item_type"],
                "category": it["category"],
                "part_count": int(it.get("part_count") or 1),
                "total_pieces": int(it.get("total_pieces") or it.get("part_count") or 1),
                "thumb_url": it.get("hero_url") or it.get("thumb_url") or "",
                "recommended_material": it.get("recommended_material") or "PETG",
                "size_x_mm": round(float(it.get("size_x_mm") or 45.0), 1),
                "size_y_mm": round(float(it.get("size_y_mm") or 45.0), 1),
                "size_z_mm": round(float(it.get("size_z_mm") or 20.0), 1),
                "filament_grams": round(float((it.get("quote") or {}).get("filament_grams") or 18.0), 1),
                "print_hours": round(float((it.get("quote") or {}).get("print_hours") or 0.8), 2),
                "plate_parts": _build_plate_parts(it),
            }
            for it in matched[:lim]
        ]
        return {
            "total_catalog": len(all_items_full),
            "total_matching": len(matched),
            "categories": all_cats,
            "items": out_items,
        }

    def search_catalog(
        self,
        q: str = "",
        category: str = "",
        item_type: str = "all",
        material: str = "PLA",
        layer_height: str = "0.20",
        infill_pct: int = 20,
        supports: bool = False,
        quantity: int = 1,
        shipping_method: str = "usps_ground",
        max_price: Optional[float] = None,
        max_hours: Optional[float] = None,
        sort_by: str = "featured",
        page: int = 1,
        page_size: int = 0,
        verifications: Optional[Dict[str, Dict[str, Any]]] = None,
        verification_filter: str = "all",
    ) -> Dict[str, Any]:
        base_kits, base_models, hay_map = self._get_quoted_snapshot(
            material=material,
            layer_height=layer_height,
            infill_pct=infill_pct,
            supports=supports,
            quantity=quantity,
            shipping_method=shipping_method,
        )

        vmap = verifications or {}
        default_ver_cache: Dict[str, Dict[str, Any]] = {}

        def _get_ver(item: Dict[str, Any]) -> Dict[str, Any]:
            dkey = f"{item['item_type']}:{item['model_id']}"
            v = vmap.get(dkey)
            if v is not None:
                return v
            dv = default_ver_cache.get(dkey)
            if dv is None:
                dv = {
                    "design_key": dkey,
                    "tier": "CAD_CHECKED",
                    "tier_label": "CAD-Checked (Beta)",
                    "cad_passed": True,
                    "operator_tests": 0,
                    "operator_passed": 0,
                    "buyer_reviews": 0,
                    "total_reviews": 0,
                    "avg_print_score": 0.0,
                    "avg_fit_score": 0.0,
                    "worked_pct": 0,
                    "quarantined": False,
                    "quarantine_reason": "",
                    "revision_version": 1,
                    "first_print_bounty_ada": 5.0,
                }
                default_ver_cache[dkey] = dv
            return dv

        all_items_full = base_kits + base_models
        type_filter = (item_type or "all").strip().lower()
        if type_filter in ("kit", "kits"):
            cat_pool = base_kits
        elif type_filter in ("single", "singles", "model"):
            cat_pool = base_models
        elif type_filter == "ra":
            cat_pool = [x for x in all_items_full if x.get("is_ra_official")]
        else:
            cat_pool = all_items_full

        cat_counter = Counter(str(x["category"]) for x in cat_pool)
        ver_counter = Counter(str(_get_ver(x)["tier"]) for x in cat_pool)
        all_cats = [c for c, _ in cat_counter.most_common()]

        query = (q or "").strip().lower()
        q_tokens = query.split() if query else []
        cat_filter = (category or "").strip().lower()
        v_filter = (verification_filter or "all").strip().lower()

        def matches(item: Dict[str, Any]) -> bool:
            v_tier = str(_get_ver(item)["tier"])
            if v_filter == "verified" and v_tier != "VERIFIED":
                return False
            if v_filter == "tested" and v_tier not in ("PRINT_TESTED", "VERIFIED"):
                return False
            if v_filter == "print_tested" and v_tier != "PRINT_TESTED":
                return False
            if v_filter == "beta" and v_tier != "CAD_CHECKED":
                return False
            if v_filter == "quarantined" and v_tier != "QUARANTINED":
                return False
            if type_filter in ("kit", "kits") and item["item_type"] != "kit":
                return False
            if type_filter in ("single", "singles", "model") and item["item_type"] != "single":
                return False
            if type_filter == "ra" and not item.get("is_ra_official"):
                return False
            if cat_filter and cat_filter != "all" and str(item["category"]).lower() != cat_filter:
                return False
            if max_price is not None and float(item["quote"]["item_price_usd"]) > max_price:
                return False
            if max_hours is not None and float(item["quote"]["print_hours"]) > max_hours:
                return False
            if q_tokens:
                dkey = f"{item['item_type']}:{item['model_id']}"
                hay = hay_map.get(dkey, "")
                return all(tok in hay for tok in q_tokens)
            return True

        f_kits = [k for k in base_kits if matches(k)]
        f_models = [m for m in base_models if matches(m)]
        combined = f_kits + f_models

        s = (sort_by or "featured").strip().lower()
        if s == "price_asc":
            combined.sort(key=lambda x: float(x["quote"]["item_price_usd"]))
        elif s == "price_desc":
            combined.sort(key=lambda x: float(x["quote"]["item_price_usd"]), reverse=True)
        elif s == "fastest":
            combined.sort(key=lambda x: float(x["quote"]["print_hours"]))
        elif s == "name":
            combined.sort(key=lambda x: str(x["name"]).lower())
        else:
            tier_rank = {"A": 0, "R": 1, "B": 2, "C": 3, "D": 4}
            ver_rank = {"VERIFIED": 0, "PRINT_TESTED": 1, "CAD_CHECKED": 2, "QUARANTINED": 3}
            combined.sort(
                key=lambda x: (
                    ver_rank.get(str(_get_ver(x)["tier"]), 2),
                    0 if x["item_type"] == "kit" else 1,
                    -int(x.get("part_count", 0)),
                    tier_rank.get(str(x.get("demand_tier", "B")), 3),
                    str(x["name"]),
                )
            )

        total_filtered = len(combined)
        pg = max(1, int(page or 1))
        if page_size and page_size > 0:
            ps = min(100, max(1, int(page_size)))
            total_pages = max(1, math.ceil(total_filtered / ps))
            pg = min(pg, total_pages)
            start = (pg - 1) * ps
            raw_page_items = combined[start : start + ps]
        else:
            ps = total_filtered
            total_pages = 1
            raw_page_items = combined

        # Shallow-copy only the returned page items so cached snapshots stay immutable
        page_items = [dict(x, verification=_get_ver(x)) for x in raw_page_items]

        return {
            "categories": all_cats,
            "category_counts": dict(cat_counter),
            "verification_counts": dict(ver_counter),
            "catalog_total_count": len(all_items_full),
            "catalog_kits_count": len(base_kits),
            "catalog_singles_count": len(base_models),
            "total_count": total_filtered,
            "page": pg,
            "page_size": ps,
            "total_pages": total_pages,
            "items": page_items,
            "kits": [x for x in page_items if x["item_type"] == "kit"],
            "models": [x for x in page_items if x["item_type"] == "single"],
        }

    def get_model(self, model_id: str) -> ModelStats:
        safe = sanitize_filename(model_id)
        path = self.models_dir / safe
        if not path.is_file():
            alt = self.models_dir / f"{Path(safe).stem}.stl"
            if alt.is_file():
                path = alt
            else:
                raise FileNotFoundError(f"Model not found: {model_id}")
        return self._stats_from_path_fast(path, rel_key=path.name)

    def get_model_path(self, model_id: str) -> Path:
        safe = sanitize_filename(model_id)
        path = self.models_dir / safe
        if not path.is_file():
            alt = self.models_dir / f"{Path(safe).stem}.stl"
            if alt.is_file():
                path = alt
            else:
                raise FileNotFoundError(f"Model not found: {model_id}")
        return path

    def inspect_file(self, path: Path) -> ModelStats:
        data = path.read_bytes()
        triangles, (dx, dy, dz), vol_cm3 = parse_stl_bytes(data)
        return ModelStats(
            model_id=path.stem,
            name=_pretty_name(path.name),
            filename=path.name,
            triangles=triangles,
            size_x_mm=dx,
            size_y_mm=dy,
            size_z_mm=dz,
            volume_cm3=vol_cm3,
            file_bytes=len(data),
        )

    def save_uploaded_stl(self, filename: str, data: bytes) -> ModelStats:
        if len(data) > 25 * 1024 * 1024:
            raise ValueError("STL exceeds 25 MB limit.")
        parse_stl_bytes(data)
        safe = sanitize_filename(filename)
        target = self.models_dir / safe
        target.write_bytes(data)
        self._stl_cache.pop(str(target), None)
        self._invalidate_catalog_caches()
        return self.inspect_file(target)

    def publish_single_design(
        self,
        *,
        name: str,
        filename: str,
        stl_bytes: bytes,
        category: str = "Field Tools",
        tagline: str = "",
        description: str = "",
        recommended_material: str = "PETG",
        tags: Optional[List[str]] = None,
        designer_handle: str = "Community Designer",
        designer_address: str = "",
        royalty_ada: float = 0.0,
        is_ra_official: bool = False,
        license_name: str = "MIT Open Hardware",
        designer_icon_url: str = "",
        designer_user_id: str = "",
        personal_download_usd: float = 0.0,
        commercial_license_usd: float = 0.0,
    ) -> Dict[str, Any]:
        preflight = validate_stl_preflight(stl_bytes, filename)
        slug = sanitize_slug(name or Path(filename).stem)
        safe = sanitize_filename(f"{slug}.stl")
        target = self.models_dir / safe
        target.write_bytes(stl_bytes)
        self._stl_cache.pop(str(target), None)

        addr = (designer_address or "").strip() or (DEFAULT_RA_DESIGNER_ADDR if is_ra_official else "")
        meta = {
            "name": name.strip() or _pretty_name(safe),
            "category": category.strip() or "Field Tools",
            "tagline": tagline.strip(),
            "description": description.strip(),
            "recommended_material": normalize_material(recommended_material),
            "tags": [t.strip().lower() for t in (tags or []) if t.strip()],
            "designer_handle": (designer_handle or "").strip() or (DEFAULT_RA_DESIGNER_HANDLE if is_ra_official else "Community Designer"),
            "designer_address": addr,
            "designer_pkh": derive_pkh_from_address(addr),
            "designer_user_id": (designer_user_id or "").strip(),
            "royalty_ada": round(max(0.0, float(royalty_ada)), 2),
            "personal_download_usd": round(max(0.0, float(personal_download_usd or 0.0)), 2),
            "commercial_license_usd": round(max(0.0, float(commercial_license_usd or 0.0)), 2),
            "is_ra_official": bool(is_ra_official),
            "designer_icon_url": (designer_icon_url or "").strip(),
            "license": license_name.strip() or "MIT Open Hardware",
            "preflight": preflight,
            "published_at": int(time.time()),
        }
        target.with_suffix(".meta.json").write_text(json.dumps(meta, indent=2), encoding="utf-8")
        self._invalidate_catalog_caches()
        return self.get_single_item(target.stem, material=meta["recommended_material"])

    def publish_kit(
        self,
        *,
        name: str,
        parts: List[Dict[str, Any]],
        category: str = "Doomsday & Off-Grid",
        tagline: str = "",
        description: str = "",
        assembly_notes: str = "",
        recommended_material: str = "PETG",
        difficulty: str = "Easy",
        tags: Optional[List[str]] = None,
        designer_handle: str = "Community Designer",
        designer_address: str = "",
        royalty_ada: float = 2.0,
        is_ra_official: bool = False,
        license_name: str = "MIT Open Hardware",
        designer_icon_url: str = "",
        designer_user_id: str = "",
        personal_download_usd: float = 0.0,
        commercial_license_usd: float = 0.0,
    ) -> Dict[str, Any]:
        if not parts:
            raise ValueError("A kit requires at least one STL part.")
        kit_id = sanitize_slug(name)
        kit_dir = self.models_dir / "kits" / kit_id
        kit_dir.mkdir(parents=True, exist_ok=True)

        manifest_parts: List[Dict[str, Any]] = []
        for idx, part in enumerate(parts):
            stl_bytes = part.get("stl_bytes")
            if not isinstance(stl_bytes, (bytes, bytearray)) or len(stl_bytes) < 84:
                raise ValueError(f"Part #{idx + 1} is missing valid STL binary data.")
            fname = sanitize_filename(str(part.get("filename") or f"part-{idx + 1}.stl"))
            validate_stl_preflight(bytes(stl_bytes), fname)
            part_path = kit_dir / fname
            part_path.write_bytes(bytes(stl_bytes))
            self._stl_cache.pop(str(part_path), None)
            manifest_parts.append(
                {
                    "part_id": Path(fname).stem,
                    "name": str(part.get("name") or _pretty_name(fname)),
                    "filename": fname,
                    "quantity": max(1, int(part.get("quantity") or 1)),
                    "role": str(part.get("role") or ""),
                }
            )

        addr = (designer_address or "").strip() or (DEFAULT_RA_DESIGNER_ADDR if is_ra_official else "")
        manifest = {
            "kit_id": kit_id,
            "name": name.strip() or _pretty_name(kit_id),
            "category": category.strip() or "Doomsday & Off-Grid",
            "tagline": tagline.strip(),
            "description": description.strip(),
            "assembly_notes": assembly_notes.strip(),
            "recommended_material": normalize_material(recommended_material),
            "difficulty": difficulty.strip() or "Easy",
            "tags": [t.strip().lower() for t in (tags or []) if t.strip()],
            "designer_handle": (designer_handle or "").strip() or (DEFAULT_RA_DESIGNER_HANDLE if is_ra_official else "Community Designer"),
            "designer_address": addr,
            "designer_pkh": derive_pkh_from_address(addr),
            "designer_user_id": (designer_user_id or "").strip(),
            "royalty_ada": round(max(0.0, float(royalty_ada)), 2),
            "personal_download_usd": round(max(0.0, float(personal_download_usd or 0.0)), 2),
            "commercial_license_usd": round(max(0.0, float(commercial_license_usd or 0.0)), 2),
            "is_ra_official": bool(is_ra_official),
            "designer_icon_url": (designer_icon_url or "").strip(),
            "license": license_name.strip() or "MIT Open Hardware",
            "parts": manifest_parts,
            "published_at": int(time.time()),
        }
        manifest_path = kit_dir / "kit.json"
        manifest_path.write_text(json.dumps(manifest, indent=2), encoding="utf-8")
        self._kit_cache.pop(str(manifest_path), None)
        self._invalidate_catalog_caches()
        return self.get_kit(kit_id, material=manifest["recommended_material"])

    def save_badge_icon(self, filename: str, raw_bytes: bytes) -> Dict[str, Any]:
        """Store an uploaded designer/operator corner badge icon (raster PNG/JPG/WebP only, <= 1 MB).

        SVG uploads are blocked to eliminate stored XSS; raster magic bytes are verified.
        """
        if not raw_bytes or len(raw_bytes) < 16:
            raise ValueError("Uploaded icon file is empty.")
        if len(raw_bytes) > 1024 * 1024:
            raise ValueError("Icon file must be 1 MB or smaller.")
        ext = Path(filename or "icon.png").suffix.lower()
        if ext not in (".png", ".jpg", ".jpeg", ".webp"):
            raise ValueError("Icon must be a raster .png, .jpg, or .webp image (SVG is blocked for security).")
        # Verify true raster magic bytes to prevent polyglot/HTML/SVG spoofing
        is_png = raw_bytes.startswith(b"\x89PNG\r\n\x1a\n")
        is_jpg = raw_bytes.startswith(b"\xff\xd8\xff")
        is_webp = len(raw_bytes) >= 12 and raw_bytes[:4] == b"RIFF" and raw_bytes[8:12] == b"WEBP"
        if ext == ".png" and not is_png:
            raise ValueError("Invalid PNG image header.")
        if ext in (".jpg", ".jpeg") and not is_jpg:
            raise ValueError("Invalid JPEG image header.")
        if ext == ".webp" and not is_webp:
            raise ValueError("Invalid WebP image header.")
        slug = sanitize_slug(Path(filename or "badge").stem)[:32]
        digest = hashlib.sha256(raw_bytes).hexdigest()[:10]
        safe_name = f"{slug}-{digest}{ext}"
        icons_dir = self.models_dir / "_icons"
        icons_dir.mkdir(parents=True, exist_ok=True)
        target = icons_dir / safe_name
        target.write_bytes(raw_bytes)
        return {"filename": safe_name, "icon_url": f"/api/icons/{safe_name}", "size_bytes": len(raw_bytes)}

    def get_icon_path(self, filename: str) -> Path:
        clean = Path(filename).name
        target = (self.models_dir / "_icons" / clean).resolve()
        root = (self.models_dir / "_icons").resolve()
        if not str(target).startswith(str(root)) or not target.is_file():
            raise FileNotFoundError(f"Icon not found: {clean}")
        return target

    def resolve_design_for_license(self, design_key: str) -> Dict[str, Any]:
        """Resolve a single:<id> or kit:<id> design key to its full catalog record."""
        key = str(design_key or "").strip()
        if key.startswith("kit:"):
            return self.get_kit(key[4:])
        if key.startswith("single:"):
            return self.get_single_item(key[7:])
        try:
            return self.get_kit(key)
        except Exception:
            return self.get_single_item(key)

    def build_license_download_zip(self, design_key: str, license_rec: Dict[str, Any]) -> Tuple[str, bytes]:
        """Build a ZIP archive containing the licensed STL(s) + Lifetime License Certificate."""
        item = self.resolve_design_for_license(design_key)
        tier = str(license_rec.get("license_tier") or "personal").lower()
        is_commercial = tier == "commercial"
        rights_text = (
            "COMMERCIAL MAKER LIFETIME LICENSE:\n"
            "- Grants the licensee perpetual, non-exclusive rights to 3D print and sell physical copies\n"
            "  of this design worldwide via Adosia Space Fab, local shops, or direct fulfillment.\n"
            "- Redistribution or resale of the digital .STL source files remains prohibited.\n"
            if is_commercial
            else
            "PERSONAL (NON-COMMERCIAL) LIFETIME LICENSE:\n"
            "- Grants the licensee perpetual rights to download and 3D print this design for personal,\n"
            "  non-commercial use only.\n"
            "- Commercial sale of prints or redistribution of the digital .STL files is prohibited.\n"
        )
        cert = (
            "========================================================================\n"
            "ADOSIA SPACE FAB - LIFETIME DIGITAL STL LICENSE CERTIFICATE\n"
            "========================================================================\n"
            f"License ID:    {license_rec.get('license_id')}\n"
            f"License Tier:  {'Commercial Lifetime (Operator / Maker)' if is_commercial else 'Personal Lifetime (Non-Commercial)'}\n"
            f"Design:        {item.get('name')} ({design_key})\n"
            f"Designer:      {license_rec.get('designer_handle') or item.get('designer_handle')}\n"
            f"Licensee:      {license_rec.get('buyer_name') or license_rec.get('buyer_email') or 'Verified Buyer'}\n"
            f"Amount Paid:   {license_rec.get('price_usd')} {license_rec.get('currency', 'USD')} via {license_rec.get('payment_rail')}\n"
            f"Issued At:     {time.strftime('%Y-%m-%d %H:%M:%S UTC', time.gmtime(int(license_rec.get('paid_at') or time.time())))}\n"
            "------------------------------------------------------------------------\n"
            f"{rights_text}"
            "========================================================================\n"
        )

        buf = io.BytesIO()
        slug = sanitize_slug(str(item.get("kit_id") or item.get("model_id") or "design"))
        with zipfile.ZipFile(buf, "w", compression=zipfile.ZIP_DEFLATED) as zf:
            zf.writestr("ADOSIA_LIFETIME_LICENSE.txt", cert.encode("utf-8"))
            if item.get("item_type") == "kit":
                kit_id = str(item["kit_id"])
                for p in item.get("parts") or []:
                    fname = str(p.get("filename") or "")
                    if not fname:
                        continue
                    p_path = self.get_kit_part_path(kit_id, fname)
                    qty = max(1, int(p.get("quantity") or 1))
                    arc_name = f"stls/{qty}x_{fname}" if qty > 1 else f"stls/{fname}"
                    zf.writestr(arc_name, p_path.read_bytes())
            else:
                stl_path = self.get_model_path(str(item["model_id"]))
                zf.writestr(f"stls/{stl_path.name}", stl_path.read_bytes())
        return f"adosia-{slug}-{tier}-license.zip", buf.getvalue()

    def build_pack_download_zip(self, pack_rec: Dict[str, Any], license_rec: Dict[str, Any]) -> Tuple[str, bytes]:
        """Build a ZIP archive containing ALL STLs from every design in a Design Pack + License Certificate."""
        tier = str(license_rec.get("license_tier") or "personal").lower()
        is_commercial = tier == "commercial"
        design_keys = list(pack_rec.get("design_keys") or [])
        rights_text = (
            "COMMERCIAL MAKER LIFETIME DESIGN PACK LICENSE:\n"
            "- Perpetual, non-exclusive rights to 3D print and sell physical copies of every design in this pack.\n"
            "- Redistribution or resale of the digital .STL source files remains prohibited.\n"
            if is_commercial
            else
            "PERSONAL (NON-COMMERCIAL) LIFETIME DESIGN PACK LICENSE:\n"
            "- Perpetual rights to download and 3D print every design in this pack for personal use only.\n"
            "- Commercial sale of prints or redistribution of the digital .STL files is prohibited.\n"
        )
        included_lines: List[str] = []
        buf = io.BytesIO()
        slug = sanitize_slug(str(pack_rec.get("pack_id") or pack_rec.get("name") or "pack"))
        with zipfile.ZipFile(buf, "w", compression=zipfile.ZIP_DEFLATED) as zf:
            for dkey in design_keys:
                try:
                    item = self.resolve_design_for_license(str(dkey))
                except Exception:
                    continue
                folder = sanitize_slug(str(item.get("kit_id") or item.get("model_id") or dkey))
                included_lines.append(f"- {item.get('name')} ({dkey})")
                if item.get("item_type") == "kit":
                    kit_id = str(item["kit_id"])
                    for p in item.get("parts") or []:
                        fname = str(p.get("filename") or "")
                        if not fname:
                            continue
                        p_path = self.get_kit_part_path(kit_id, fname)
                        qty = max(1, int(p.get("quantity") or 1))
                        arc = f"{folder}/{qty}x_{fname}" if qty > 1 else f"{folder}/{fname}"
                        zf.writestr(arc, p_path.read_bytes())
                else:
                    stl_path = self.get_model_path(str(item["model_id"]))
                    zf.writestr(f"{folder}/{stl_path.name}", stl_path.read_bytes())
            cert = (
                "========================================================================\n"
                "ADOSIA SPACE FAB - LIFETIME DESIGN PACK LICENSE CERTIFICATE\n"
                "========================================================================\n"
                f"License ID:    {license_rec.get('license_id')}\n"
                f"Design Pack:   {pack_rec.get('name')} (pack:{pack_rec.get('pack_id')})\n"
                f"License Tier:  {'Commercial Lifetime (Operator / Maker)' if is_commercial else 'Personal Lifetime (Non-Commercial)'}\n"
                f"Designer:      {license_rec.get('designer_handle') or pack_rec.get('designer_handle')}\n"
                f"Licensee:      {license_rec.get('buyer_name') or license_rec.get('buyer_email') or 'Verified Buyer'}\n"
                f"Amount Paid:   {license_rec.get('price_usd')} {license_rec.get('currency', 'USD')} via {license_rec.get('payment_rail')}\n"
                f"Issued At:     {time.strftime('%Y-%m-%d %H:%M:%S UTC', time.gmtime(int(license_rec.get('paid_at') or time.time())))}\n"
                "------------------------------------------------------------------------\n"
                "Included Designs:\n"
                + ("\n".join(included_lines) or "- (see pack folders)")
                + "\n------------------------------------------------------------------------\n"
                + rights_text
                + "========================================================================\n"
            )
            zf.writestr("ADOSIA_LIFETIME_LICENSE.txt", cert.encode("utf-8"))
        return f"adosia-pack-{slug}-{tier}-license.zip", buf.getvalue()

    def update_design_license_pricing(
        self,
        design_key: str,
        *,
        personal_download_usd: float = 0.0,
        commercial_license_usd: float = 0.0,
        designer_user_id: str = "",
    ) -> Dict[str, Any]:
        """Persist digital .STL download pricing on a kit manifest or standalone .meta.json."""
        key = str(design_key or "").strip()
        p_usd = round(max(0.0, float(personal_download_usd or 0.0)), 2)
        c_usd = round(max(0.0, float(commercial_license_usd or 0.0)), 2)
        if key.startswith("kit:"):
            kit_id = key[4:]
            m_path = self.models_dir / "kits" / kit_id / "kit.json"
            if not m_path.is_file():
                raise FileNotFoundError(f"Kit manifest not found: {kit_id}")
            data = json.loads(m_path.read_text(encoding="utf-8"))
            data["personal_download_usd"] = p_usd
            data["commercial_license_usd"] = c_usd
            if designer_user_id and not data.get("designer_user_id"):
                data["designer_user_id"] = designer_user_id
            m_path.write_text(json.dumps(data, indent=2), encoding="utf-8")
            self._kit_cache.pop(str(m_path), None)
            self._invalidate_catalog_caches()
            return self.get_kit(kit_id)
        model_id = key[7:] if key.startswith("single:") else key
        stl_path = self.get_model_path(model_id)
        meta_path = stl_path.with_suffix(".meta.json")
        data = json.loads(meta_path.read_text(encoding="utf-8")) if meta_path.is_file() else {}
        data["personal_download_usd"] = p_usd
        data["commercial_license_usd"] = c_usd
        if designer_user_id and not data.get("designer_user_id"):
            data["designer_user_id"] = designer_user_id
        meta_path.write_text(json.dumps(data, indent=2), encoding="utf-8")
        self._invalidate_catalog_caches()
        return self.get_single_item(model_id)


# ---------------------------------------------------------------------------
# Procedural Binary STL Generator (ships 3 real printable sample models)
# ---------------------------------------------------------------------------

Vec3 = Tuple[float, float, float]
Tri = Tuple[Vec3, Vec3, Vec3]


def _write_binary_stl(path: Path, header_label: str, tris: Iterable[Tri]) -> None:
    tri_list = list(tris)
    header = header_label.encode("ascii", errors="ignore")[:80].ljust(80, b"\x00")
    buf = bytearray(header)
    buf.extend(struct.pack("<I", len(tri_list)))
    for v0, v1, v2 in tri_list:
        ux, uy, uz = v1[0] - v0[0], v1[1] - v0[1], v1[2] - v0[2]
        wx, wy, wz = v2[0] - v0[0], v2[1] - v0[1], v2[2] - v0[2]
        nx = uy * wz - uz * wy
        ny = uz * wx - ux * wz
        nz = ux * wy - uy * wx
        length = math.sqrt(nx * nx + ny * ny + nz * nz) or 1.0
        buf.extend(struct.pack("<fff", nx / length, ny / length, nz / length))
        buf.extend(struct.pack("<fff", *v0))
        buf.extend(struct.pack("<fff", *v1))
        buf.extend(struct.pack("<fff", *v2))
        buf.extend(struct.pack("<H", 0))
    path.write_bytes(bytes(buf))


def _lathe_solid(profile: List[Tuple[float, float]], segments: int = 32) -> List[Tri]:
    """Revolve a (radius, z) profile around the Z axis into a closed watertight mesh."""
    tris: List[Tri] = []
    rings: List[List[Vec3]] = []
    for r, z in profile:
        ring = []
        for i in range(segments):
            a = 2.0 * math.pi * i / segments
            ring.append((r * math.cos(a), r * math.sin(a), z))
        rings.append(ring)

    r0, z0 = profile[0]
    if r0 > 0.0:
        center = (0.0, 0.0, z0)
        for i in range(segments):
            j = (i + 1) % segments
            tris.append((center, rings[0][j], rings[0][i]))

    for k in range(len(rings) - 1):
        a_ring = rings[k]
        b_ring = rings[k + 1]
        for i in range(segments):
            j = (i + 1) % segments
            tris.append((a_ring[i], a_ring[j], b_ring[j]))
            tris.append((a_ring[i], b_ring[j], b_ring[i]))

    rn, zn = profile[-1]
    if rn > 0.0:
        center = (0.0, 0.0, zn)
        for i in range(segments):
            j = (i + 1) % segments
            tris.append((center, rings[-1][i], rings[-1][j]))

    return tris


def _box_tris(x0: float, y0: float, z0: float, x1: float, y1: float, z1: float) -> List[Tri]:
    p000 = (x0, y0, z0)
    p100 = (x1, y0, z0)
    p110 = (x1, y1, z0)
    p010 = (x0, y1, z0)
    p001 = (x0, y0, z1)
    p101 = (x1, y0, z1)
    p111 = (x1, y1, z1)
    p011 = (x0, y1, z1)
    return [
        (p000, p110, p100), (p000, p010, p110),
        (p001, p101, p111), (p001, p111, p011),
        (p000, p100, p101), (p000, p101, p001),
        (p010, p111, p110), (p010, p011, p111),
        (p000, p001, p011), (p000, p011, p010),
        (p100, p110, p111), (p100, p111, p101),
    ]


def ensure_sample_models(models_dir: Path) -> None:
    """Populate 3 clean printable binary STLs if the models directory is empty."""
    if any(models_dir.glob("*.stl")):
        return

    nozzle_profile = [
        (26.0, 0.0), (26.0, 4.0), (23.0, 12.0), (18.0, 26.0),
        (13.0, 40.0), (11.0, 48.0), (15.0, 56.0), (18.0, 64.0), (16.0, 68.0),
    ]
    _write_binary_stl(
        models_dir / "adosia-space-nozzle.stl",
        "Adosia Space Nozzle (sample)",
        _lathe_solid(nozzle_profile, segments=36),
    )

    hex_profile = [
        (32.0, 0.0), (34.0, 10.0), (36.0, 45.0), (38.0, 75.0), (36.0, 78.0),
    ]
    _write_binary_stl(
        models_dir / "hex-desk-organizer.stl",
        "Hex Desk Organizer (sample)",
        _lathe_solid(hex_profile, segments=6),
    )

    stand_tris: List[Tri] = []
    stand_tris.extend(_box_tris(-35.0, -40.0, 0.0, 35.0, 40.0, 8.0))
    stand_tris.extend(_box_tris(-35.0, 18.0, 8.0, 35.0, 32.0, 72.0))
    stand_tris.extend(_box_tris(-35.0, -34.0, 8.0, 35.0, -24.0, 18.0))
    _write_binary_stl(
        models_dir / "modular-desk-stand.stl",
        "Modular Desk Stand (sample)",
        stand_tris,
    )
