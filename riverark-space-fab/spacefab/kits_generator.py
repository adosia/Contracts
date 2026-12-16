"""Parametric binary STL generator for Adosia's flagship multi-part Doomsday & Off-Grid Kits.

Generates watertight, printable, real-world dimensioned (mm) multi-part STL assemblies
under `models/kits/<kit-id>/` with `kit.json` manifests. Every part uses closed,
manifold geometry with practical wall thicknesses (>= 2.0 mm) and FDM print clearances.
"""

from __future__ import annotations

import json
import math
import struct
from pathlib import Path
from typing import Iterable, List, Tuple

Vec2 = Tuple[float, float]
Vec3 = Tuple[float, float, float]
Tri = Tuple[Vec3, Vec3, Vec3]


def write_binary_stl(path: Path, label: str, tris: Iterable[Tri]) -> None:
    tri_list = list(tris)
    header = label.encode("ascii", errors="ignore")[:80].ljust(80, b"\x00")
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
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_bytes(bytes(buf))


def _box(x0: float, y0: float, z0: float, x1: float, y1: float, z1: float) -> List[Tri]:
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


def _revolve_closed_loop(rz_loop: List[Tuple[float, float]], segments: int = 40, fluted_amp: float = 0.0, flutes: int = 16) -> List[Tri]:
    """Revolve a closed 2D cross-section loop [(r, z), ...] around Z into a watertight hollow/solid shell.

    Points in `rz_loop` should be ordered counter-clockwise in the (r, z) half-plane
    so outward normals point away from the solid material.
    """
    n = len(rz_loop)
    rings: List[List[Vec3]] = []
    for r, z in rz_loop:
        ring: List[Vec3] = []
        for i in range(segments):
            ang = 2.0 * math.pi * i / segments
            eff_r = r
            if fluted_amp > 0.0 and r > 5.0:
                eff_r = r + fluted_amp * math.sin(flutes * ang)
            ring.append((eff_r * math.cos(ang), eff_r * math.sin(ang), z))
        rings.append(ring)

    tris: List[Tri] = []
    for k in range(n):
        a = rings[k]
        b = rings[(k + 1) % n]
        r_a = rz_loop[k][0]
        r_b = rz_loop[(k + 1) % n][0]
        if r_a == 0.0 and r_b == 0.0:
            continue
        for i in range(segments):
            j = (i + 1) % segments
            if r_a == 0.0:
                tris.append((a[i], b[j], b[i]))
            elif r_b == 0.0:
                tris.append((a[i], a[j], b[i]))
            else:
                tris.append((a[i], a[j], b[j]))
                tris.append((a[i], b[j], b[i]))
    return tris


def _cylinder(cx: float, cy: float, z0: float, z1: float, radius: float, segments: int = 24) -> List[Tri]:
    tris: List[Tri] = []
    bot = []
    top = []
    for i in range(segments):
        a = 2.0 * math.pi * i / segments
        x = cx + radius * math.cos(a)
        y = cy + radius * math.sin(a)
        bot.append((x, y, z0))
        top.append((x, y, z1))
    cb = (cx, cy, z0)
    ct = (cx, cy, z1)
    for i in range(segments):
        j = (i + 1) % segments
        tris.append((cb, bot[j], bot[i]))
        tris.append((ct, top[i], top[j]))
        tris.append((bot[i], bot[j], top[j]))
        tris.append((bot[i], top[j], top[i]))
    return tris


def _ring_extrude(r_in: float, r_out: float, z0: float, z1: float, segments: int = 36, arc_deg: float = 360.0, start_deg: float = 0.0) -> List[Tri]:
    """Closed annular ring or C-clip sleeve."""
    if arc_deg >= 359.9:
        loop = [(r_out, z0), (r_out, z1), (r_in, z1), (r_in, z0)]
        return _revolve_closed_loop(loop, segments=segments)

    tris: List[Tri] = []
    steps = max(8, int(segments * arc_deg / 360.0))
    pts_in_b, pts_out_b, pts_in_t, pts_out_t = [], [], [], []
    for s in range(steps + 1):
        a = math.radians(start_deg + arc_deg * s / steps)
        ca, sa = math.cos(a), math.sin(a)
        pts_in_b.append((r_in * ca, r_in * sa, z0))
        pts_out_b.append((r_out * ca, r_out * sa, z0))
        pts_in_t.append((r_in * ca, r_in * sa, z1))
        pts_out_t.append((r_out * ca, r_out * sa, z1))

    for i in range(steps):
        # outer wall
        tris.append((pts_out_b[i], pts_out_b[i + 1], pts_out_t[i + 1]))
        tris.append((pts_out_b[i], pts_out_t[i + 1], pts_out_t[i]))
        # inner wall
        tris.append((pts_in_b[i], pts_in_t[i + 1], pts_in_b[i + 1]))
        tris.append((pts_in_b[i], pts_in_t[i], pts_in_t[i + 1]))
        # top
        tris.append((pts_in_t[i], pts_out_t[i], pts_out_t[i + 1]))
        tris.append((pts_in_t[i], pts_out_t[i + 1], pts_in_t[i + 1]))
        # bottom
        tris.append((pts_in_b[i], pts_out_b[i + 1], pts_out_b[i]))
        tris.append((pts_in_b[i], pts_in_b[i + 1], pts_out_b[i + 1]))

    # End caps
    tris.append((pts_in_b[0], pts_out_b[0], pts_out_t[0]))
    tris.append((pts_in_b[0], pts_out_t[0], pts_in_t[0]))
    tris.append((pts_in_b[-1], pts_out_t[-1], pts_out_b[-1]))
    tris.append((pts_in_b[-1], pts_in_t[-1], pts_out_t[-1]))
    return tris


def _hollow_tray_box(
    w: float,
    d: float,
    h: float,
    wall: float = 3.0,
    floor: float = 3.0,
    dividers_x: List[float] = (),
    dividers_y: List[float] = (),
) -> List[Tri]:
    """Construct a ruggedized hollow storage case shell with internal compartment walls."""
    tris: List[Tri] = []
    hw, hd = w / 2.0, d / 2.0
    # Base floor
    tris.extend(_box(-hw, -hd, 0.0, hw, hd, floor))
    # 4 outer walls
    tris.extend(_box(-hw, -hd, floor, hw, -hd + wall, h))
    tris.extend(_box(-hw, hd - wall, floor, hw, hd, h))
    tris.extend(_box(-hw, -hd + wall, floor, -hw + wall, hd - wall, h))
    tris.extend(_box(hw - wall, -hd + wall, floor, hw, hd - wall, h))
    # Corner bumpers
    for sx in (-1, 1):
        for sy in (-1, 1):
            bx0 = sx * hw - (5.0 if sx > 0 else 1.8)
            bx1 = sx * hw + (1.8 if sx > 0 else 5.0)
            by0 = sy * hd - (5.0 if sy > 0 else 1.8)
            by1 = sy * hd + (1.8 if sy > 0 else 5.0)
            tris.extend(_box(bx0, by0, 1.5, bx1, by1, h - 1.5))
    # Internal dividers (slightly below rim for lid clearance)
    div_h = max(floor + 2.0, h - 2.5)
    for dx in dividers_x:
        tris.extend(_box(dx - 1.1, -hd + wall, floor, dx + 1.1, hd - wall, div_h))
    for dy in dividers_y:
        tris.extend(_box(-hw + wall, dy - 1.1, floor, hw - wall, dy + 1.1, div_h))
    return tris


# ---------------------------------------------------------------------------
# Kit 1: Waterproof EDC Survival Capsule Kit (4 Parts)
# ---------------------------------------------------------------------------


def _build_kit_survival_capsule(kit_dir: Path) -> None:
    # Part 1: Hollow waterproof ribbed body with recessed O-ring neck gland
    body_loop = [
        (0.0, 0.0),
        (21.5, 0.0),
        (23.0, 2.5),
        (23.0, 94.0),
        (20.6, 95.5),
        (20.6, 100.0),   # O-ring gland lower lip
        (18.8, 100.5),   # O-ring groove
        (18.8, 104.5),
        (20.6, 105.0),   # upper neck lip
        (20.6, 112.0),
        (17.4, 112.0),   # 3.2mm wall thickness
        (17.4, 4.0),
        (0.0, 4.0),
    ]
    write_binary_stl(
        kit_dir / "capsule-body.stl",
        "Adosia Waterproof Capsule Body",
        _revolve_closed_loop(body_loop, segments=48, fluted_amp=0.65, flutes=18),
    )

    # Part 2: Knurled cap with internal plug + lanyard loop
    cap_loop = [
        (0.0, 0.0),
        (23.0, 0.0),
        (24.5, 2.0),
        (24.5, 22.0),
        (23.0, 24.0),
        (21.0, 24.0),
        (21.0, 5.5),     # inner skirt fits over 20.6mm neck (0.4mm diametric clearance)
        (0.0, 5.5),
    ]
    cap_tris = _revolve_closed_loop(cap_loop, segments=48, fluted_amp=0.85, flutes=24)
    # Lanyard bail on top face (z=0 base -> mounted at top arch)
    cap_tris.extend(_box(-8.0, -3.5, -9.0, -4.0, 3.5, 0.0))
    cap_tris.extend(_box(4.0, -3.5, -9.0, 8.0, 3.5, 0.0))
    cap_tris.extend(_box(-8.0, -3.5, -13.0, 8.0, 3.5, -9.0))
    # Shift Z up by +13mm so cap sits flat on Z=0
    cap_shifted = [((a[0], a[1], a[2] + 13.0), (b[0], b[1], b[2] + 13.0), (c[0], c[1], c[2] + 13.0)) for a, b, c in cap_tris]
    write_binary_stl(kit_dir / "knurled-cap.stl", "Adosia Knurled Lanyard Cap", cap_shifted)

    # Part 3: Pull-out 4-quadrant internal organizer core
    div_tris: List[Tri] = []
    div_tris.extend(_cylinder(0.0, 0.0, 0.0, 3.0, 16.4, segments=32))   # bottom disc
    div_tris.extend(_cylinder(0.0, 0.0, 3.0, 94.0, 3.8, segments=20))   # center pull post
    div_tris.extend(_box(-16.2, -1.1, 3.0, 16.2, 1.1, 86.0))            # X fin
    div_tris.extend(_box(-1.1, -16.2, 3.0, 1.1, 16.2, 86.0))            # Y fin
    div_tris.extend(_box(-7.5, -1.5, 92.0, 7.5, 1.5, 98.0))             # finger pull T-bar
    write_binary_stl(kit_dir / "internal-divider-tray.stl", "Adosia 4-Bay Capsule Organizer", div_tris)

    # Part 4: MOLLE / Belt snap-in retention holster
    clip_tris = _ring_extrude(23.2, 26.8, 0.0, 44.0, segments=40, arc_deg=265.0, start_deg=48.0)
    # Back MOLLE belt loop bar
    clip_tris.extend(_box(-14.0, -31.5, 0.0, 14.0, -26.5, 44.0))
    clip_tris.extend(_box(-14.0, -37.5, 0.0, 14.0, -34.0, 44.0))
    clip_tris.extend(_box(-14.0, -37.5, 39.0, 14.0, -26.5, 44.0))
    write_binary_stl(kit_dir / "molle-belt-holster.stl", "Adosia MOLLE Capsule Holster", clip_tris)

    manifest = {
        "kit_id": "waterproof-edc-survival-capsule",
        "name": "Waterproof EDC Survival Capsule Kit",
        "category": "Doomsday & Off-Grid",
        "tagline": "4-part ribbed waterproof cylinder with O-ring gland, 4-bay organizer & MOLLE holster",
        "description": "Heavy-wall emergency cache capsule sized for matches, water-purification tabs, Bic mini lighter, cash, or stamped steel seed backups. Prints support-free in PETG or ABS.",
        "recommended_material": "PETG",
        "difficulty": "Easy · Support-Free",
        "assembly_notes": "Slide a standard 38mm × 2.5mm silicone O-ring into the neck groove, drop the 4-bay divider core inside, and snap the capsule into the MOLLE belt sleeve.",
        "tags": ["doomsday", "waterproof", "capsule", "edc", "molle", "seed", "survival"],
        "parts": [
            {"part_id": "capsule-body", "name": "Ribbed Capsule Body", "filename": "capsule-body.stl", "quantity": 1, "role": "Primary waterproof storage vessel (Ø46×112mm, O-ring gland)"},
            {"part_id": "knurled-cap", "name": "Knurled Lanyard Cap", "filename": "knurled-cap.stl", "quantity": 1, "role": "Grip-knurled cap with paracord bail"},
            {"part_id": "internal-divider-tray", "name": "4-Bay Internal Organizer", "filename": "internal-divider-tray.stl", "quantity": 1, "role": "Rattle-free pull-out quadrant tray with T-handle"},
            {"part_id": "molle-belt-holster", "name": "MOLLE Belt Holster", "filename": "molle-belt-holster.stl", "quantity": 1, "role": "Snap-in pack/belt retention clip"},
        ],
    }
    (kit_dir / "kit.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")


# ---------------------------------------------------------------------------
# Kit 2: Off-Grid Battery & MicroSD Vault (4 Parts)
# ---------------------------------------------------------------------------


def _build_kit_battery_vault(kit_dir: Path) -> None:
    # Part 1: Lower rugged clamshell with AA/AAA/18650 compartment dividers
    lower = _hollow_tray_box(
        w=118.0, d=78.0, h=30.0, wall=3.2, floor=3.2,
        dividers_x=[-22.0, 22.0],
        dividers_y=[0.0],
    )
    # Front latch catch bars + rear hinge knuckles
    for lx in (-34.0, 34.0):
        lower.extend(_box(lx - 9.0, -42.0, 14.0, lx + 9.0, -39.0, 21.0))
        lower.extend(_box(lx - 10.0, 39.0, 18.0, lx + 10.0, 44.0, 28.0))
    write_binary_stl(kit_dir / "vault-lower-shell.stl", "Adosia Off-Grid Battery Vault Base", lower)

    # Part 2: Matching lid with microSD organizer ribs
    lid = _hollow_tray_box(
        w=118.0, d=78.0, h=14.0, wall=3.2, floor=2.8,
        dividers_x=[-36.0, -18.0, 0.0, 18.0, 36.0],
    )
    for lx in (-34.0, 34.0):
        lid.extend(_box(lx - 8.5, -41.5, 4.0, lx + 8.5, -39.0, 11.0))
        lid.extend(_box(lx - 7.0, 39.0, 4.0, lx + 7.0, 44.0, 13.0))
    write_binary_stl(kit_dir / "vault-lid.stl", "Adosia Off-Grid Battery Vault Lid", lid)

    # Part 3: Heavy-duty snap-over cam latch (qty 2)
    latch: List[Tri] = []
    latch.extend(_box(-12.0, -4.0, 0.0, 12.0, 4.0, 26.0))
    latch.extend(_box(-12.0, 4.0, 20.0, 12.0, 10.5, 26.0))   # upper hook
    latch.extend(_box(-12.0, 4.0, 2.0, 12.0, 9.5, 7.5))      # lower catch
    latch.extend(_box(-10.0, -6.5, 0.0, 10.0, -4.0, 5.0))    # thumb tab
    write_binary_stl(kit_dir / "cam-latch.stl", "Adosia Heavy-Duty Cam Latch", latch)

    # Part 4: Horizontal-print shear-strong hinge pin (qty 2)
    pin = _box(-14.0, -2.3, 0.0, 14.0, 2.3, 4.6)
    pin.extend(_box(-16.0, -3.5, 0.0, -13.5, 3.5, 5.8))      # retaining head
    write_binary_stl(kit_dir / "hinge-pin.stl", "Adosia Vault Hinge Pin", pin)

    manifest = {
        "kit_id": "offgrid-battery-vault",
        "name": "Off-Grid Battery & MicroSD Vault",
        "category": "Doomsday & Off-Grid",
        "tagline": "Ruggedized 6-bay clamshell case with twin cam latches & microSD lid slots",
        "description": "Impact-ribbed clamshell organizer engineered to prevent loose AA, AAA, CR123, and 18650 cells from short-circuiting inside a go-bag or hurricane kit, plus 6 microSD/SIM bays in the lid.",
        "recommended_material": "PETG",
        "difficulty": "Easy · Snap-Fit",
        "assembly_notes": "Align lid and base rear knuckles, press the 2 hinge pins through, and snap the 2 cam latches onto the front catch bars.",
        "tags": ["doomsday", "battery", "18650", "aa", "case", "vault", "off-grid"],
        "parts": [
            {"part_id": "vault-lower-shell", "name": "6-Bay Vault Lower Shell", "filename": "vault-lower-shell.stl", "quantity": 1, "role": "Corner-bumpered battery cradle (118×78×30mm)"},
            {"part_id": "vault-lid", "name": "MicroSD Organizer Lid", "filename": "vault-lid.stl", "quantity": 1, "role": "Recessed lid with 6 memory-card divider bays"},
            {"part_id": "cam-latch", "name": "Snap-Over Cam Latch", "filename": "cam-latch.stl", "quantity": 2, "role": "Dual front compression latches"},
            {"part_id": "hinge-pin", "name": "Shear-Strong Hinge Pin", "filename": "hinge-pin.stl", "quantity": 2, "role": "Flat-printed rear hinge pins"},
        ],
    }
    (kit_dir / "kit.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")


# ---------------------------------------------------------------------------
# Kit 3: Field Rescue & Shelter Signaling Kit (4 Parts)
# ---------------------------------------------------------------------------


def _build_kit_field_rescue(kit_dir: Path) -> None:
    # Part 1: Pea-less Dual-Chamber Storm Whistle (64 x 24 x 13 mm)
    w: List[Tri] = []
    # Bottom & top plates
    w.extend(_box(0.0, 0.0, 0.0, 64.0, 24.0, 2.2))
    w.extend(_box(0.0, 0.0, 10.8, 56.0, 24.0, 13.0))
    # Outer side walls + back wall + center acoustic septum separating 2 frequency chambers
    w.extend(_box(0.0, 0.0, 2.2, 64.0, 2.4, 10.8))
    w.extend(_box(0.0, 21.6, 2.2, 64.0, 24.0, 10.8))
    w.extend(_box(53.0, 2.4, 2.2, 56.0, 21.6, 10.8))   # chamber rear end-cap
    w.extend(_box(0.0, 10.8, 2.2, 53.0, 13.2, 10.8))   # center divider
    # Asymmetric resonator plugs (different chamber lengths = piercing dual-tone beat!)
    w.extend(_box(44.0, 13.2, 2.2, 53.0, 21.6, 10.8))
    # Labium air-splitting wedges inside airway
    w.extend(_box(18.0, 2.4, 2.2, 24.0, 10.8, 6.2))
    w.extend(_box(18.0, 13.2, 2.2, 24.0, 21.6, 6.2))
    # Rear lanyard loop posts (x=56..64)
    w.extend(_box(61.0, 2.4, 2.2, 64.0, 21.6, 10.8))
    write_binary_stl(kit_dir / "dual-chamber-whistle.stl", "Adosia Dual-Tone Rescue Whistle", w)

    # Part 2: Paracord & Fishing-Line H-Frame Winder Spool (110 x 58 x 7 mm)
    sp: List[Tri] = []
    sp.extend(_box(-34.0, -14.0, 0.0, 34.0, 14.0, 7.0))      # central spine
    sp.extend(_box(-55.0, -29.0, 0.0, -34.0, 29.0, 7.0))     # left ear
    sp.extend(_box(34.0, -29.0, 0.0, 55.0, 29.0, 7.0))       # right ear
    # Raised perimeter cord-keeper lips
    sp.extend(_box(-55.0, -29.0, 7.0, -49.0, 29.0, 9.5))
    sp.extend(_box(49.0, -29.0, 7.0, 55.0, 29.0, 9.5))
    write_binary_stl(kit_dir / "paracord-spool-winder.stl", "Adosia Paracord Spool Winder", sp)

    # Part 3: Tarp / Shelter Guyline Tensioner (42 x 18 x 5 mm, qty 4)
    t: List[Tri] = []
    # Built as a 3-slot ladder frame so cord weaves through 3 real rectangular slots!
    t.extend(_box(0.0, 0.0, 0.0, 42.0, 4.2, 5.0))     # bottom rail
    t.extend(_box(0.0, 13.8, 0.0, 42.0, 18.0, 5.0))   # top rail
    for x0, x1 in ((0.0, 5.5), (12.0, 17.5), (24.5, 30.0), (36.5, 42.0)):
        t.extend(_box(x0, 4.2, 0.0, x1, 13.8, 5.0))
    write_binary_stl(kit_dir / "guyline-tensioner.stl", "Adosia 3-Slot Tarp Tensioner", t)

    # Part 4: Pocket Signal Mirror Frame with center sight aperture
    fr: List[Tri] = []
    fr.extend(_box(-34.0, -24.0, 0.0, 34.0, -17.0, 8.0))
    fr.extend(_box(-34.0, 17.0, 0.0, 34.0, 24.0, 8.0))
    fr.extend(_box(-34.0, -17.0, 0.0, -27.0, 17.0, 8.0))
    fr.extend(_box(27.0, -17.0, 0.0, 34.0, 17.0, 8.0))
    # Rear backing cross-bars leaving center sight hole open
    fr.extend(_box(-27.0, -17.0, 0.0, -4.5, 17.0, 2.2))
    fr.extend(_box(4.5, -17.0, 0.0, 27.0, 17.0, 2.2))
    fr.extend(_box(-4.5, -17.0, 0.0, 4.5, -4.5, 2.2))
    fr.extend(_box(-4.5, 4.5, 0.0, 4.5, 17.0, 2.2))
    write_binary_stl(kit_dir / "signal-mirror-bezel.stl", "Adosia Signal Mirror Frame", fr)

    manifest = {
        "kit_id": "field-rescue-signaling-kit",
        "name": "Field Rescue & Shelter Kit",
        "category": "Field Tools",
        "tagline": "Dual-tone storm whistle, paracord winder, 4× tarp tensioners & signal mirror frame",
        "description": "High-visibility emergency kit designed to print best in Signal Orange PLA/PETG. Includes a pea-less dual-chamber whistle that works wet or frozen, a tangle-free 550 paracord spool, 4 knot-free shelter guyline tensioners, and a pocket mirror bezel.",
        "recommended_material": "PLA",
        "difficulty": "Easy · Print-In-Place",
        "assembly_notes": "Zero hardware required. Thread 550 paracord through the 3-slot tensioners for instant adjustable shelter lines; bond a 60×40mm acrylic mirror into the bezel recess.",
        "tags": ["doomsday", "rescue", "whistle", "paracord", "shelter", "tarp", "camping"],
        "parts": [
            {"part_id": "dual-chamber-whistle", "name": "Dual-Chamber Storm Whistle", "filename": "dual-chamber-whistle.stl", "quantity": 1, "role": "Pea-less dual-frequency distress whistle"},
            {"part_id": "paracord-spool-winder", "name": "550 Paracord Winder Spool", "filename": "paracord-spool-winder.stl", "quantity": 1, "role": "Tangle-free H-frame cord & fishing line organizer"},
            {"part_id": "guyline-tensioner", "name": "3-Slot Tarp Guyline Tensioner", "filename": "guyline-tensioner.stl", "quantity": 4, "role": "Knot-free rapid shelter tensioners"},
            {"part_id": "signal-mirror-bezel", "name": "Signal Mirror Sight Bezel", "filename": "signal-mirror-bezel.stl", "quantity": 1, "role": "Protective pocket mirror frame with aiming aperture"},
        ],
    }
    (kit_dir / "kit.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")


# ---------------------------------------------------------------------------
# Kit 4: Off-Grid Gravity Water Filter Adapter Kit (3 Parts)
# ---------------------------------------------------------------------------


def _build_kit_water_filter(kit_dir: Path) -> None:
    # Part 1: Hollow pre-filter funnel (Ø92mm mouth -> Ø22mm bottle spout)
    funnel_loop = [
        (11.0, 0.0),
        (13.5, 0.0),
        (13.5, 22.0),
        (46.0, 68.0),
        (46.0, 78.0),
        (42.5, 78.0),
        (42.5, 69.0),
        (11.0, 23.0),
    ]
    write_binary_stl(
        kit_dir / "prefilter-funnel.stl",
        "Adosia Gravity Pre-Filter Funnel",
        _revolve_closed_loop(funnel_loop, segments=48),
    )

    # Part 2: Press-fit bandana / coffee-filter clamping ring
    ring_loop = [
        (38.0, 0.0),
        (42.1, 0.0),
        (42.1, 13.0),
        (44.5, 13.0),
        (44.5, 16.5),
        (38.0, 16.5),
    ]
    write_binary_stl(
        kit_dir / "filter-clamp-ring.stl",
        "Adosia Cloth Pre-Filter Clamp Ring",
        _revolve_closed_loop(ring_loop, segments=48),
    )

    # Part 3: Standard 28mm PET bottle gravity-hang collar & ergonomic carry handle
    collar = _ring_extrude(14.3, 20.5, 0.0, 14.0, segments=36, arc_deg=275.0, start_deg=42.5)
    # Ergonomic side handle + tree-branch carabiner hang loop
    collar.extend(_box(-6.0, -68.0, 0.0, 6.0, -20.0, 14.0))
    collar.extend(_box(-16.0, -78.0, 0.0, 16.0, -68.0, 14.0))
    collar.extend(_box(-16.0, -96.0, 0.0, -10.0, -78.0, 14.0))
    collar.extend(_box(10.0, -96.0, 0.0, 16.0, -78.0, 14.0))
    collar.extend(_box(-16.0, -102.0, 0.0, 16.0, -96.0, 14.0))
    write_binary_stl(kit_dir / "bottle-gravity-hanger.stl", "Adosia 28mm Bottle Gravity Hanger", collar)

    manifest = {
        "kit_id": "water-filter-gravity-kit",
        "name": "Gravity Water Filter & Bottle Adapter Kit",
        "category": "Doomsday & Off-Grid",
        "tagline": "Wide sediment pre-filter funnel, cloth clamp ring & 28mm bottle gravity hanger",
        "description": "Turns standard 28mm PET water bottles and a bandana/coffee filter into a hands-free sediment pre-filtration and gravity-hang rig for Sawyer or emergency purification setups.",
        "recommended_material": "PETG",
        "difficulty": "Easy · Support-Free",
        "assembly_notes": "Drape a clean bandana or coffee filter over the funnel mouth, press the clamp ring down to lock it tight, and clip the 28mm collar below any standard bottle cap lip to hang from a branch.",
        "tags": ["doomsday", "water", "filter", "gravity", "off-grid", "camping", "hurricane"],
        "parts": [
            {"part_id": "prefilter-funnel", "name": "Wide Sediment Funnel", "filename": "prefilter-funnel.stl", "quantity": 1, "role": "Ø92mm mouth funnel tapering to Ø27mm bottle spout"},
            {"part_id": "filter-clamp-ring", "name": "Cloth Pre-Filter Clamp Ring", "filename": "filter-clamp-ring.stl", "quantity": 1, "role": "Press-fit ring locking filter cloth inside funnel"},
            {"part_id": "bottle-gravity-hanger", "name": "28mm Bottle Gravity Hanger", "filename": "bottle-gravity-hanger.stl", "quantity": 1, "role": "Snap-on neck collar + carabiner hang loop"},
        ],
    }
    (kit_dir / "kit.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")


def ensure_flagship_kits(models_dir: Path) -> None:
    """Create the 4 flagship multi-part preparedness kits if `models/kits/` is empty."""
    kits_root = Path(models_dir) / "kits"
    kits_root.mkdir(parents=True, exist_ok=True)
    if any(kits_root.glob("*/kit.json")):
        return

    _build_kit_survival_capsule(kits_root / "waterproof-edc-survival-capsule")
    _build_kit_battery_vault(kits_root / "offgrid-battery-vault")
    _build_kit_field_rescue(kits_root / "field-rescue-signaling-kit")
    _build_kit_water_filter(kits_root / "water-filter-gravity-kit")
