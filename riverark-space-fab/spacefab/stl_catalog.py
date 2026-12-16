"""Pure-Python 3D STL catalog, mesh analyzer, USD quoter, and sample generator.

Drop any Claude-generated binary or ASCII `.stl` file into `models/` (or upload
through the web UI) to compute bounding box, volume (cm^3), estimated filament
grams, print duration, and exact USD quote without external slicer binaries.
"""

from __future__ import annotations

import json
import math
import os
import re
import struct
from dataclasses import asdict, dataclass
from pathlib import Path
from typing import Any, Dict, Iterable, List, Optional, Tuple

from .kits_generator import ensure_flagship_kits
from .shipping import get_shipping_price, quote_shipping_options
from .slicer import MATERIALS, estimate_slice

KIT_BUNDLE_DISCOUNT = 0.10  # 10% multi-part kit discount on material + machine time


def infer_category(filename: str) -> str:
    low = filename.lower()
    if any(k in low for k in ("doomsday", "survival", "capsule", "filter", "water", "battery", "vault", "emergency", "hurricane", "solar", "radio", "seed")):
        return "Doomsday & Off-Grid"
    if any(k in low for k in ("whistle", "wrench", "clamp", "tool", "tensioner", "spool", "hook", "bracket", "clip", "mount", "jig", "funnel")):
        return "Field Tools"
    if any(k in low for k in ("nozzle", "rocket", "space", "drone", "adapter", "gear")):
        return "Aerospace & Hardware"
    return "Storage & Desk"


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
    ) -> Dict[str, object]:
        sliced = estimate_slice(
            volume_cm3=self.volume_cm3,
            material=material,
            layer_height=layer_height,
            infill_pct=infill_pct,
            supports=supports,
            quantity=quantity,
        )
        ship = get_shipping_price(shipping_method, float(sliced["filament_grams"]))
        shipping_usd = float(ship["price_usd"])
        total_usd = round(float(sliced["subtotal_usd"]) + shipping_usd, 2)
        return {
            **sliced,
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
    ) -> Dict[str, object]:
        out = asdict(self)
        out["item_type"] = "single"
        out["category"] = infer_category(self.filename)
        out["tags"] = [w for w in re.split(r"[-_.\s]+", self.model_id.lower()) if len(w) > 1]
        out["quote"] = self.quote(
            material=material,
            quantity=quantity,
            layer_height=layer_height,
            infill_pct=infill_pct,
            supports=supports,
            shipping_method=shipping_method,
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
    # Some exporters add trailing padding; check if ASCII header clearly absent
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
            # Skip normal (12 bytes), read 3 vertices (36 bytes), skip attr (2 bytes)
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
        # Fallback bounding-box estimate for non-watertight meshes
        volume_cm3 = round(max(1.0, (dx * dy * dz * 0.25) / 1000.0), 2)
    return triangles, (dx, dy, dz), volume_cm3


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


class ModelCatalog:
    def __init__(self, models_dir: Path):
        self.models_dir = Path(models_dir)
        self.models_dir.mkdir(parents=True, exist_ok=True)
        ensure_sample_models(self.models_dir)
        ensure_flagship_kits(self.models_dir)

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
        for path in sorted(self.models_dir.glob("*.stl")):
            try:
                stats = self.inspect_file(path)
                items.append(
                    stats.to_dict(
                        material=material,
                        layer_height=layer_height,
                        infill_pct=infill_pct,
                        supports=supports,
                        quantity=quantity,
                        shipping_method=shipping_method,
                    )
                )
            except ValueError:
                continue
        return items

    def list_kits(
        self,
        material: str = "PLA",
        layer_height: str = "0.20",
        infill_pct: int = 20,
        supports: bool = False,
        quantity: int = 1,
        shipping_method: str = "usps_ground",
    ) -> List[Dict[str, Any]]:
        kits_root = self.models_dir / "kits"
        if not kits_root.is_dir():
            return []
        kits: List[Dict[str, Any]] = []
        for manifest_path in sorted(kits_root.glob("*/kit.json")):
            try:
                kits.append(
                    self._load_kit(
                        manifest_path,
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
        safe_id = re.sub(r"[^A-Za-z0-9_-]+", "", kit_id)
        manifest_path = self.models_dir / "kits" / safe_id / "kit.json"
        if not manifest_path.is_file():
            raise FileNotFoundError(f"Kit not found: {kit_id}")
        return self._load_kit(
            manifest_path,
            material=material,
            layer_height=layer_height,
            infill_pct=infill_pct,
            supports=supports,
            quantity=quantity,
            shipping_method=shipping_method,
        )

    def get_kit_part_path(self, kit_id: str, filename: str) -> Path:
        safe_id = re.sub(r"[^A-Za-z0-9_-]+", "", kit_id)
        safe_file = sanitize_filename(filename)
        path = (self.models_dir / "kits" / safe_id / safe_file).resolve()
        root = (self.models_dir / "kits" / safe_id).resolve()
        if not str(path).startswith(str(root)) or not path.is_file():
            raise FileNotFoundError(f"Kit part not found: {kit_id}/{filename}")
        return path

    def _load_kit(
        self,
        manifest_path: Path,
        material: str = "PLA",
        layer_height: str = "0.20",
        infill_pct: int = 20,
        supports: bool = False,
        quantity: int = 1,
        shipping_method: str = "usps_ground",
    ) -> Dict[str, Any]:
        meta = json.loads(manifest_path.read_text(encoding="utf-8"))
        kit_dir = manifest_path.parent
        kit_id = str(meta.get("kit_id") or meta.get("id") or kit_dir.name)
        qty = max(1, int(quantity))

        parts_out: List[Dict[str, Any]] = []
        total_vol_cm3 = 0.0
        total_tris = 0
        total_pieces = 0
        max_x = max_y = max_z = 0.0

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
            stats = self.inspect_file(p_path)
            p_qty = max(1, int(p.get("quantity") or p.get("qty") or 1))
            total_vol_cm3 += stats.volume_cm3 * p_qty
            total_tris += stats.triangles * p_qty
            total_pieces += p_qty
            max_x = max(max_x, stats.size_x_mm)
            max_y = max(max_y, stats.size_y_mm)
            max_z = max(max_z, stats.size_z_mm)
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
                    "stl_url": f"/api/kits/{kit_id}/parts/{stats.filename}",
                }
            )

        if not parts_out:
            raise ValueError(f"Kit {kit_id} has no valid STL parts.")

        sliced = estimate_slice(
            volume_cm3=round(total_vol_cm3, 2),
            material=material,
            layer_height=layer_height,
            infill_pct=infill_pct,
            supports=supports,
            quantity=qty,
        )
        # Apply 10% multi-part kit bundle savings on material + machine time
        raw_print = float(sliced["material_usd"]) + float(sliced["machine_usd"])
        bundle_savings = round(raw_print * KIT_BUNDLE_DISCOUNT, 2)
        discounted_subtotal = round(max(1.0, float(sliced["subtotal_usd"]) - bundle_savings), 2)
        ship = get_shipping_price(shipping_method, float(sliced["filament_grams"]))
        shipping_usd = float(ship["price_usd"])
        total_usd = round(discounted_subtotal + shipping_usd, 2)

        quote = {
            **sliced,
            "bundle_discount_usd": bundle_savings,
            "subtotal_usd": discounted_subtotal,
            "shipping_method": ship["id"],
            "shipping_label": ship["label"],
            "shipping_carrier": ship["carrier"],
            "shipping_eta": ship["eta"],
            "shipping_usd": shipping_usd,
            "shipping_options": quote_shipping_options(float(sliced["filament_grams"])),
            "total_usd": total_usd,
        }

        return {
            "item_type": "kit",
            "kit_id": kit_id,
            "model_id": kit_id,
            "name": str(meta.get("name") or _pretty_name(kit_id)),
            "category": str(meta.get("category") or "Doomsday & Off-Grid"),
            "tagline": str(meta.get("tagline") or ""),
            "description": str(meta.get("description") or ""),
            "recommended_material": str(meta.get("recommended_material") or "PETG"),
            "difficulty": str(meta.get("difficulty") or "Easy"),
            "assembly_notes": str(meta.get("assembly_notes") or ""),
            "tags": [str(t).lower() for t in (meta.get("tags") or [])],
            "part_count": len(parts_out),
            "total_pieces": total_pieces,
            "parts": parts_out,
            "triangles": total_tris,
            "size_x_mm": round(max_x, 1),
            "size_y_mm": round(max_y, 1),
            "size_z_mm": round(max_z, 1),
            "volume_cm3": round(total_vol_cm3, 2),
            "quote": quote,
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
    ) -> Dict[str, Any]:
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

        # Collect all available categories before filtering
        all_cats = sorted({str(x["category"]) for x in kits + models})

        query = (q or "").strip().lower()
        cat_filter = (category or "").strip().lower()
        type_filter = (item_type or "all").strip().lower()

        def matches(item: Dict[str, Any]) -> bool:
            if type_filter in ("kit", "kits") and item["item_type"] != "kit":
                return False
            if type_filter in ("single", "singles", "model") and item["item_type"] != "single":
                return False
            if cat_filter and cat_filter != "all" and str(item["category"]).lower() != cat_filter:
                return False
            if max_price is not None and float(item["quote"]["total_usd"]) > max_price:
                return False
            if max_hours is not None and float(item["quote"]["print_hours"]) > max_hours:
                return False
            if query:
                hay = " ".join(
                    [
                        str(item.get("name", "")),
                        str(item.get("category", "")),
                        str(item.get("tagline", "")),
                        str(item.get("description", "")),
                        str(item.get("recommended_material", "")),
                        " ".join(item.get("tags") or []),
                        " ".join(p.get("name", "") for p in (item.get("parts") or [])),
                    ]
                ).lower()
                return all(tok in hay for tok in query.split())
            return True

        f_kits = [k for k in kits if matches(k)]
        f_models = [m for m in models if matches(m)]
        combined = f_kits + f_models

        s = (sort_by or "featured").strip().lower()
        if s == "price_asc":
            combined.sort(key=lambda x: float(x["quote"]["total_usd"]))
        elif s == "price_desc":
            combined.sort(key=lambda x: float(x["quote"]["total_usd"]), reverse=True)
        elif s == "fastest":
            combined.sort(key=lambda x: float(x["quote"]["print_hours"]))
        elif s == "name":
            combined.sort(key=lambda x: str(x["name"]).lower())
        else:
            # Featured: kits first (highest part count first), then single models
            combined.sort(key=lambda x: (0 if x["item_type"] == "kit" else 1, -int(x.get("part_count", 0)), str(x["name"])))

        return {
            "categories": all_cats,
            "kits": f_kits,
            "models": f_models,
            "items": combined,
            "total_count": len(combined),
        }

    def get_model(self, model_id: str) -> ModelStats:
        safe = sanitize_filename(model_id)
        path = self.models_dir / safe
        if not path.is_file():
            # Allow matching stem without .stl
            alt = self.models_dir / f"{Path(safe).stem}.stl"
            if alt.is_file():
                path = alt
            else:
                raise FileNotFoundError(f"Model not found: {model_id}")
        return self.inspect_file(path)

    def get_model_path(self, model_id: str) -> Path:
        stats = self.get_model(model_id)
        return self.models_dir / stats.filename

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
        # Validate before writing
        parse_stl_bytes(data)
        safe = sanitize_filename(filename)
        target = self.models_dir / safe
        target.write_bytes(data)
        return self.inspect_file(target)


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

    # Bottom cap
    r0, z0 = profile[0]
    if r0 > 0.0:
        center = (0.0, 0.0, z0)
        for i in range(segments):
            j = (i + 1) % segments
            tris.append((center, rings[0][j], rings[0][i]))

    # Side quads
    for k in range(len(rings) - 1):
        a_ring = rings[k]
        b_ring = rings[k + 1]
        for i in range(segments):
            j = (i + 1) % segments
            tris.append((a_ring[i], a_ring[j], b_ring[j]))
            tris.append((a_ring[i], b_ring[j], b_ring[i]))

    # Top cap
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
        (p000, p110, p100), (p000, p010, p110),  # bottom
        (p001, p101, p111), (p001, p111, p011),  # top
        (p000, p100, p101), (p000, p101, p001),  # front
        (p010, p111, p110), (p010, p011, p111),  # back
        (p000, p001, p011), (p000, p011, p010),  # left
        (p100, p110, p111), (p100, p111, p101),  # right
    ]


def ensure_sample_models(models_dir: Path) -> None:
    """Populate 3 clean printable binary STLs if the models directory is empty."""
    if any(models_dir.glob("*.stl")):
        return

    # 1. Adosia Space Nozzle (rocket bell tribute to Adosia Space Printer!)
    nozzle_profile = [
        (26.0, 0.0),
        (26.0, 4.0),
        (23.0, 12.0),
        (18.0, 26.0),
        (13.0, 40.0),
        (11.0, 48.0),
        (15.0, 56.0),
        (18.0, 64.0),
        (16.0, 68.0),
    ]
    _write_binary_stl(
        models_dir / "adosia-space-nozzle.stl",
        "Adosia Space Nozzle (sample)",
        _lathe_solid(nozzle_profile, segments=36),
    )

    # 2. Hex Desk Organizer Cup
    hex_profile = [
        (32.0, 0.0),
        (34.0, 10.0),
        (36.0, 45.0),
        (38.0, 75.0),
        (36.0, 78.0),
    ]
    _write_binary_stl(
        models_dir / "hex-desk-organizer.stl",
        "Hex Desk Organizer (sample)",
        _lathe_solid(hex_profile, segments=6),
    )

    # 3. Modular Phone / Wallet Stand
    stand_tris: List[Tri] = []
    stand_tris.extend(_box_tris(-35.0, -40.0, 0.0, 35.0, 40.0, 8.0))       # base plate
    stand_tris.extend(_box_tris(-35.0, 18.0, 8.0, 35.0, 32.0, 72.0))       # backrest
    stand_tris.extend(_box_tris(-35.0, -34.0, 8.0, 35.0, -24.0, 18.0))     # front lip
    _write_binary_stl(
        models_dir / "modular-desk-stand.stl",
        "Modular Desk Stand (sample)",
        stand_tris,
    )
