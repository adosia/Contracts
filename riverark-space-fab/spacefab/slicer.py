"""Slicing engine & pricing calculator (BambuStudio / OrcaSlicer / PrusaSlicer CLI + analytical fallback).

Supports real headless slicing when BambuStudio, OrcaSlicer, or PrusaSlicer is
installed on the host, and falls back to an accurate layer-height + infill +
support analytical model when running without a desktop slicer binary.
"""

from __future__ import annotations

import os
import re
import shutil
import subprocess
from pathlib import Path
from typing import Any, Dict, Optional

MATERIALS: Dict[str, Dict[str, Any]] = {
    "PLA": {
        "label": "PLA Matte",
        "density_g_cm3": 1.24,
        "usd_per_gram": 0.030,
        "machine_usd_per_hour": 1.15,
        "cm3_per_hour": 28.0,
        "nozzle_c": 215,
        "bed_c": 60,
    },
    "PETG": {
        "label": "PETG Tough",
        "density_g_cm3": 1.27,
        "usd_per_gram": 0.036,
        "machine_usd_per_hour": 1.30,
        "cm3_per_hour": 22.0,
        "nozzle_c": 245,
        "bed_c": 80,
    },
    "ABS": {
        "label": "ABS Engineering",
        "density_g_cm3": 1.04,
        "usd_per_gram": 0.042,
        "machine_usd_per_hour": 1.45,
        "cm3_per_hour": 20.0,
        "nozzle_c": 265,
        "bed_c": 100,
    },
    "ASA": {
        "label": "ASA UV-Outdoor",
        "density_g_cm3": 1.07,
        "usd_per_gram": 0.046,
        "machine_usd_per_hour": 1.50,
        "cm3_per_hour": 20.0,
        "nozzle_c": 260,
        "bed_c": 100,
    },
    "TPU": {
        "label": "TPU 95A Flex",
        "density_g_cm3": 1.21,
        "usd_per_gram": 0.055,
        "machine_usd_per_hour": 1.65,
        "cm3_per_hour": 12.0,
        "nozzle_c": 230,
        "bed_c": 50,
    },
}

ALL_MATERIALS = ("PLA", "PETG", "ABS", "ASA", "TPU")

FILAMENT_COLORS = [
    {"id": "black", "name": "Matte Black", "hex": "#27272a"},
    {"id": "white", "name": "White", "hex": "#f4f4f5"},
    {"id": "gray", "name": "Charcoal Gray", "hex": "#6b7280"},
    {"id": "red", "name": "Crimson Red", "hex": "#dc2626"},
    {"id": "orange", "name": "Safety Orange", "hex": "#f97316"},
    {"id": "blue", "name": "Royal Blue", "hex": "#2563eb"},
    {"id": "green", "name": "Forest Green", "hex": "#2f6f4e"},
    {"id": "tan", "name": "Warm Tan", "hex": "#c2a378"},
]

LAYER_HEIGHTS: Dict[str, Dict[str, Any]] = {
    "0.12": {"label": "Best (0.12mm Fine)", "tier": "Best", "speed_mult": 1.55, "quality_note": "Ultra-smooth detail & tight threads"},
    "0.20": {"label": "Better (0.20mm Balanced)", "tier": "Better", "speed_mult": 1.00, "quality_note": "Balanced strength, fit & speed"},
    "0.28": {"label": "Good (0.28mm Fast)", "tier": "Good", "speed_mult": 0.72, "quality_note": "Faster utility print with visible layers"},
}

BASE_HANDLING_USD = 2.00


def detect_installed_slicer() -> Optional[Dict[str, str]]:
    """Detect BambuStudio, OrcaSlicer, or PrusaSlicer CLI on macOS/Linux."""
    candidates = [
        ("bambustudio", "/Applications/BambuStudio.app/Contents/MacOS/BambuStudio"),
        ("orcaslicer", "/Applications/OrcaSlicer.app/Contents/MacOS/OrcaSlicer"),
        ("prusaslicer", "/Applications/PrusaSlicer.app/Contents/MacOS/PrusaSlicer"),
        ("orcaslicer", shutil.which("orca-slicer") or ""),
        ("prusaslicer", shutil.which("prusa-slicer") or ""),
        ("bambustudio", shutil.which("bambu-studio") or ""),
    ]
    for name, path in candidates:
        if path and Path(path).is_file() and os.access(path, os.X_OK):
            return {"engine": name, "binary": path}
    return None


def estimate_slice(
    volume_cm3: float,
    material: str = "PLA",
    layer_height: str = "0.20",
    infill_pct: int = 20,
    supports: bool = False,
    quantity: int = 1,
) -> Dict[str, Any]:
    """Compute realistic filament grams, print hours, and USD breakdown (excluding shipping)."""
    mat_key = material.upper() if material.upper() in MATERIALS else "PLA"
    mat = MATERIALS[mat_key]
    lh_key = str(layer_height) if str(layer_height) in LAYER_HEIGHTS else "0.20"
    lh = LAYER_HEIGHTS[lh_key]
    infill = max(10, min(100, int(infill_pct)))
    qty = max(1, int(quantity))

    # Effective plastic fraction: ~24% shell/top/bottom walls + scaled interior infill
    fill_fraction = min(1.0, 0.24 + 0.76 * (infill / 100.0))
    support_mult = 1.14 if supports else 1.0
    effective_cm3 = max(1.5, volume_cm3 * fill_fraction * support_mult)

    grams_each = round(effective_cm3 * mat["density_g_cm3"], 1)
    hours_each = round(
        max(0.28, (effective_cm3 / mat["cm3_per_hour"]) * lh["speed_mult"] * (1.08 if supports else 1.0)),
        2,
    )

    material_usd = round(grams_each * mat["usd_per_gram"] * qty, 2)
    machine_usd = round(hours_each * mat["machine_usd_per_hour"] * qty, 2)
    item_price_usd = round(max(0.50, material_usd + machine_usd), 2)
    handling_usd = round(BASE_HANDLING_USD, 2)
    subtotal_usd = round(item_price_usd + handling_usd, 2)

    detected = detect_installed_slicer()
    return {
        "material": mat_key,
        "material_label": mat["label"],
        "layer_height": lh_key,
        "layer_label": lh["label"],
        "infill_pct": infill,
        "supports": bool(supports),
        "quantity": qty,
        "filament_grams": round(grams_each * qty, 1),
        "print_hours": round(hours_each * qty, 2),
        "material_usd": material_usd,
        "machine_usd": machine_usd,
        "item_price_usd": item_price_usd,
        "handling_usd": handling_usd,
        "subtotal_usd": subtotal_usd,
        "slicer_engine": detected["engine"] if detected else "analytical",
    }


def slice_stl_to_gcode(
    stl_path: Path,
    output_dir: Path,
    layer_height: str = "0.20",
    infill_pct: int = 20,
    supports: bool = False,
) -> Dict[str, Any]:
    """Run headless PrusaSlicer/OrcaSlicer/BambuStudio CLI if installed; else return original STL."""
    detected = detect_installed_slicer()
    if not detected:
        return {
            "sliced": False,
            "engine": "analytical",
            "artifact_path": str(stl_path),
            "note": "No local desktop slicer CLI detected; sending STL directly.",
        }

    output_dir.mkdir(parents=True, exist_ok=True)
    engine = detected["engine"]
    binary = detected["binary"]

    if engine == "prusaslicer":
        out_gcode = output_dir / f"{stl_path.stem}.gcode"
        cmd = [
            binary,
            "--export-gcode",
            "--layer-height", str(layer_height),
            "--fill-density", f"{int(infill_pct)}%",
            "--output", str(out_gcode),
            str(stl_path),
        ]
        if supports:
            cmd.insert(-1, "--support-material")
        proc = subprocess.run(cmd, capture_output=True, text=True, timeout=90)
        if proc.returncode == 0 and out_gcode.is_file():
            meta = _parse_gcode_metadata(out_gcode)
            return {
                "sliced": True,
                "engine": engine,
                "artifact_path": str(out_gcode),
                **meta,
            }

    elif engine in ("bambustudio", "orcaslicer"):
        out_3mf = output_dir / f"{stl_path.stem}.3mf"
        cmd = [binary, "--slice", "0", "--export-3mf", str(out_3mf), str(stl_path)]
        proc = subprocess.run(cmd, capture_output=True, text=True, timeout=120)
        if proc.returncode == 0 and out_3mf.is_file():
            return {
                "sliced": True,
                "engine": engine,
                "artifact_path": str(out_3mf),
            }

    return {
        "sliced": False,
        "engine": "analytical",
        "artifact_path": str(stl_path),
        "note": f"{engine} CLI fallback to STL.",
    }


def _parse_gcode_metadata(gcode_path: Path) -> Dict[str, Any]:
    text = gcode_path.read_text(encoding="utf-8", errors="ignore")
    tail = text[-6000:]
    grams = None
    m_g = re.search(r"total filament used \[g\]\s*=\s*([0-9.]+)", tail)
    if m_g:
        grams = round(float(m_g.group(1)), 1)
    return {"gcode_grams": grams}
