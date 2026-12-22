#!/usr/bin/env python3
"""
Batch-generate assembled "in-use" lifestyle hero thumbnails for Adosia Space Fab kits.

Reads every kit in `<models_dir>/kits/*/kit.json`, loads up to 3 of its existing
STL component preview PNGs from `<models_dir>/_catalog/thumbs/` as multimodal visual
references (so the assembled scene matches the real printable geometry), and calls
the Google Gemini Image Generation API (`gemini-2.5-flash-image`) to produce a crisp
4:3 photorealistic studio/lifestyle image saved as:

    <models_dir>/_catalog/thumbs/kit-hero--<kit_id>.jpg

Features:
- 100% resumable: skips kits that already have a `kit-hero--<kit_id>.*` thumbnail
  (unless `--overwrite` is passed).
- Concurrent worker pool (`--workers`, default 3) with exponential backoff on rate limits.
- Filter by `--kit-id`, `--category`, or `--limit` for fast test runs.
- Zero third-party dependencies beyond Python stdlib (optional Pillow for JPEG compression).

Usage:
    export GEMINI_API_KEY="AIza..."
    python3 scripts/generate_kit_heroes.py --models-dir ./models --limit 10
    python3 scripts/generate_kit_heroes.py --models-dir ~/spacefab-staging/models --workers 4
"""

from __future__ import annotations

import argparse
import base64
import concurrent.futures
import io
import json
import os
import sys
import time
import urllib.error
import urllib.request
from pathlib import Path
from typing import Any, Dict, List, Optional, Tuple


DEFAULT_MODEL = "gemini-2.5-flash-image"


def load_kit_part_refs(kit_dir: Path, thumbs_dir: Path, kit_id: str, meta: Dict[str, Any], max_refs: int = 3) -> List[Path]:
    """Find up to `max_refs` existing STL part thumbnail PNGs for visual grounding."""
    refs: List[Path] = []
    seen: set = set()
    parts = meta.get("parts") or []
    for p in parts:
        fname = str((p.get("filename") or p.get("file") or p.get("stl") or "") if isinstance(p, dict) else p).strip()
        if not fname:
            continue
        stem = Path(fname).stem
        for cand in (f"{kit_id}--{stem}.png", f"{stem}.png"):
            cp = thumbs_dir / cand
            if cp.is_file() and cp.name not in seen:
                seen.add(cp.name)
                refs.append(cp)
                break
        if len(refs) >= max_refs:
            break
    return refs


def build_prompt(kit_id: str, meta: Dict[str, Any], has_refs: bool) -> str:
    name = str(meta.get("name") or kit_id).strip()
    category = str(meta.get("category") or "3D Printed Hardware").strip()
    tagline = str(meta.get("tagline") or "").strip()
    desc = str(meta.get("description") or "").strip()
    assembly = str(meta.get("assembly_notes") or "").strip()
    material = str(meta.get("recommended_material") or "PETG").strip()
    hardware = ", ".join(str(h) for h in (meta.get("hardware_needed") or []) if h)

    part_lines: List[str] = []
    for p in (meta.get("parts") or [])[:12]:
        if isinstance(p, dict):
            pname = str(p.get("name") or p.get("filename") or "").strip()
            qty = int(p.get("quantity") or 1)
            role = str(p.get("role") or "").strip()
            if pname:
                part_lines.append(f"- {qty}x {pname}" + (f" ({role})" if role else ""))
    parts_block = "\n".join(part_lines) if part_lines else "- Multi-part 3D-printed kit"

    ref_note = (
        "The attached reference images show the actual individual 3D-printed STL components included in this kit. "
        "Keep the shapes and proportions faithful to those components while showing them fully assembled and actively in use. "
        if has_refs
        else ""
    )

    return (
        f"Create a crisp, photorealistic 4:3 product lifestyle photograph showing the 3D-printed kit '{name}' "
        f"(category: {category}) fully assembled and actively in real-world use so a shopper immediately understands what it is for.\n\n"
        f"{ref_note}"
        f"Kit summary: {tagline} {desc}\n"
        + (f"Assembly context: {assembly}\n" if assembly else "")
        + (f"Companion real-world hardware/items: {hardware}\n" if hardware else "")
        + f"Included printed parts:\n{parts_block}\n\n"
        f"Visual style requirements:\n"
        f"- Realistic matte 3D-printed {material} plastic finish (subtle FDM layer texture, clean functional colors like matte charcoal, slate, white, or accent orange/sky-blue).\n"
        f"- Show the assembled kit in its natural environment (desk, workbench, wall, kitchen, garden, workshop, or play table) holding or interacting with the real-world objects it is designed for.\n"
        f"- Clean natural daylight studio photography, shallow depth of field, sharp focus on the assembled 3D-printed kit.\n"
        f"- Horizontal 4:3 framing, well-centered subject with breathing room for storefront thumbnail cropping.\n"
        f"- NO watermarks, NO logos, NO floating promotional callout text or price badges."
    )


def call_gemini_image(
    api_key: str,
    model: str,
    prompt: str,
    ref_paths: List[Path],
    timeout_s: int = 90,
) -> Tuple[bytes, str]:
    parts: List[Dict[str, Any]] = []
    for rp in ref_paths:
        raw = rp.read_bytes()
        parts.append(
            {
                "inlineData": {
                    "mimeType": "image/png",
                    "data": base64.b64encode(raw).decode("ascii"),
                }
            }
        )
    parts.append({"text": prompt})

    payload = {
        "contents": [{"role": "user", "parts": parts}],
        "generationConfig": {
            "responseModalities": ["IMAGE", "TEXT"],
            "imageConfig": {"aspectRatio": "4:3"},
        },
    }
    url = f"https://generativelanguage.googleapis.com/v1beta/models/{model}:generateContent?key={api_key}"
    req = urllib.request.Request(
        url,
        data=json.dumps(payload).encode("utf-8"),
        headers={"Content-Type": "application/json"},
        method="POST",
    )
    with urllib.request.urlopen(req, timeout=timeout_s) as resp:
        data = json.loads(resp.read().decode("utf-8"))

    for cand in data.get("candidates") or []:
        content = cand.get("content") or {}
        for part in content.get("parts") or []:
            inline = part.get("inlineData") or part.get("inline_data")
            if inline and inline.get("data"):
                mime = str(inline.get("mimeType") or inline.get("mime_type") or "image/png")
                return base64.b64decode(inline["data"]), mime

    raise RuntimeError(f"Gemini response contained no image data: {json.dumps(data)[:400]}")


def save_compressed_hero(img_bytes: bytes, mime: str, out_base: Path) -> Path:
    """Save as compact JPEG (~80-150 KB) when Pillow is available, otherwise preserve raw format."""
    try:
        from PIL import Image  # type: ignore

        im = Image.open(io.BytesIO(img_bytes)).convert("RGB")
        if im.width > 960:
            ratio = 960.0 / float(im.width)
            im = im.resize((960, max(1, int(round(im.height * ratio)))), Image.LANCZOS)
        out_path = out_base.with_suffix(".jpg")
        im.save(out_path, format="JPEG", quality=86, optimize=True)
        return out_path
    except Exception:
        ext = ".jpg" if "jpeg" in mime or "jpg" in mime else (".webp" if "webp" in mime else ".png")
        out_path = out_base.with_suffix(ext)
        out_path.write_bytes(img_bytes)
        return out_path


def hero_exists(thumbs_dir: Path, kit_id: str) -> Optional[Path]:
    for ext in (".webp", ".jpg", ".jpeg", ".png"):
        p = thumbs_dir / f"kit-hero--{kit_id}{ext}"
        if p.is_file() and p.stat().st_size > 1024:
            return p
    return None


def main() -> int:
    parser = argparse.ArgumentParser(description="Generate assembled in-use hero thumbnails for Space Fab kits.")
    parser.add_argument("--models-dir", default="./models", help="Path to models directory containing kits/ and _catalog/thumbs/")
    parser.add_argument("--model", default=os.environ.get("GEMINI_IMAGE_MODEL", DEFAULT_MODEL), help="Gemini image model name")
    parser.add_argument("--kit-id", default="", help="Generate only a single kit_id")
    parser.add_argument("--category", default="", help="Generate only kits matching category substring")
    parser.add_argument("--limit", type=int, default=0, help="Max number of kits to generate in this run (0 = all)")
    parser.add_argument("--workers", type=int, default=3, help="Concurrent API requests (default: 3)")
    parser.add_argument("--overwrite", action="store_true", help="Regenerate even if kit-hero already exists")
    parser.add_argument("--dry-run", action="store_true", help="List kits that would be generated without calling API")
    args = parser.parse_args()

    api_key = os.environ.get("GEMINI_API_KEY", "").strip()
    if not api_key and not args.dry_run:
        print("ERROR: Set GEMINI_API_KEY in your environment before running.", file=sys.stderr)
        return 1

    models_dir = Path(args.models_dir).expanduser().resolve()
    kits_dir = models_dir / "kits"
    thumbs_dir = models_dir / "_catalog" / "thumbs"
    thumbs_dir.mkdir(parents=True, exist_ok=True)

    if not kits_dir.is_dir():
        print(f"ERROR: Kits directory not found: {kits_dir}", file=sys.stderr)
        return 1

    queue: List[Tuple[str, Path, Dict[str, Any]]] = []
    for kd in sorted(kits_dir.iterdir()):
        if not kd.is_dir():
            continue
        kjson = kd / "kit.json"
        if not kjson.is_file():
            continue
        kit_id = kd.name
        if args.kit_id and kit_id != args.kit_id:
            continue
        try:
            meta = json.loads(kjson.read_text(encoding="utf-8"))
        except Exception:
            continue
        if args.category and args.category.lower() not in str(meta.get("category") or "").lower():
            continue
        if not args.overwrite and hero_exists(thumbs_dir, kit_id):
            continue
        queue.append((kit_id, kd, meta))

    # Prioritize multi-part flagship kits first
    queue.sort(key=lambda item: (-len(item[2].get("parts") or []), item[0]))
    if args.limit > 0:
        queue = queue[: args.limit]

    print(f"Queued {len(queue)} kits for in-use hero generation (model={args.model}, thumbs_dir={thumbs_dir}).")
    if args.dry_run:
        for kit_id, _, meta in queue[:30]:
            print(f"  - {kit_id}: {meta.get('name')} ({len(meta.get('parts') or [])} STLs)")
        if len(queue) > 30:
            print(f"  ... and {len(queue) - 30} more")
        return 0

    done = 0
    failed = 0

    def process_one(entry: Tuple[str, Path, Dict[str, Any]]) -> Tuple[str, bool, str]:
        kit_id, kd, meta = entry
        refs = load_kit_part_refs(kd, thumbs_dir, kit_id, meta, max_refs=3)
        prompt = build_prompt(kit_id, meta, has_refs=bool(refs))
        out_base = thumbs_dir / f"kit-hero--{kit_id}"
        for attempt in range(4):
            try:
                img_bytes, mime = call_gemini_image(api_key, args.model, prompt, refs)
                saved = save_compressed_hero(img_bytes, mime, out_base)
                return kit_id, True, f"{saved.name} ({saved.stat().st_size // 1024} KB)"
            except urllib.error.HTTPError as exc:
                body = ""
                try:
                    body = exc.read().decode("utf-8", "replace")[:200]
                except Exception:
                    pass
                if exc.code in (429, 500, 502, 503, 504) and attempt < 3:
                    time.sleep(2.5 * (2 ** attempt))
                    continue
                return kit_id, False, f"HTTP {exc.code}: {body}"
            except Exception as exc:
                if attempt < 2:
                    time.sleep(2.0 * (attempt + 1))
                    continue
                return kit_id, False, str(exc)
        return kit_id, False, "Retries exhausted"

    with concurrent.futures.ThreadPoolExecutor(max_workers=max(1, args.workers)) as pool:
        for kit_id, ok, info in pool.map(process_one, queue):
            if ok:
                done += 1
                print(f"[{done + failed}/{len(queue)}] OK   {kit_id} -> {info}", flush=True)
            else:
                failed += 1
                print(f"[{done + failed}/{len(queue)}] FAIL {kit_id}: {info}", file=sys.stderr, flush=True)

    print(f"Finished: {done} generated, {failed} failed.")
    return 0 if failed == 0 else 2


if __name__ == "__main__":
    raise SystemExit(main())
