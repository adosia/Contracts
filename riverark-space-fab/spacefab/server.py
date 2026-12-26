"""HTTP server & REST API for Adosia Space Fab (riverArk USD + Cardano ADA Bond)."""

from __future__ import annotations

import base64
import hashlib
import html
import io
import ipaddress
import json
import math
import mimetypes
import os
import re
import secrets
import socket
import threading
import time
import uuid
import zipfile
from collections import defaultdict, deque
from http import HTTPStatus
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from typing import Any, Dict, List, Optional, Tuple
from urllib.parse import parse_qs, quote as url_quote, unquote as url_unquote, urlparse

from .auth import AuthManager, OAUTH_STATE_COOKIE_NAME
from .cardano_bond import (
    DEFAULT_ADA_USD,
    LOVELACE_PER_ADA,
    Ed25519ShippingOracle,
    decode_bond_utxos,
    fetch_address_ada_balance,
    fetch_bond_utxos,
    hash32,
    verify_ado_payment_tx,
)
from .cardano_cbor import derive_base_script_address, extract_stake_key_hash
from .db import SpaceFabDB, compute_slash_multiplier, estimate_transit_hours
from .evidence_guard import (
    DEFAULT_PHASH_MAX_HAMMING,
    analyze_evidence_photo,
    compute_claim_receipt_hash,
    generate_challenge_nonce,
)
from .printer_bridge import dispatch_print_job, test_printer_connection
from .riverark_client import RiverArkAPIError, RiverArkClient, SandboxRiverArkClient
from .shipping import carrier_tracking_url, get_shipping_price, quote_combined_cart_shipping
from .slicer import BASE_HANDLING_USD, FILAMENT_COLORS, LAYER_HEIGHTS, MATERIALS, detect_installed_slicer, slice_stl_to_gcode
from .stl_catalog import (
    DEFAULT_RA_DESIGNER_ADDR,
    DEFAULT_RA_DESIGNER_HANDLE,
    DEFAULT_RA_DESIGNER_PKH,
    ModelCatalog,
    derive_pkh_from_address,
    validate_stl_preflight,
)
from .stripe_client import (
    BILLING_ENTITY_NAME,
    BILLING_MONTHLY_MIN_USD,
    BILLING_PAST_DUE_GRACE_SECONDS,
    BILLING_THRESHOLD_USD,
    DEFAULT_PLATFORM_FEE_PCT,
    STL_PLATFORM_FEE_PCT,
    SandboxStripeClient,
    StripeConnectError,
    compute_dual_rail_pricing,
    get_stripe_client,
)

DEFAULT_ORACLE_FEE_ADA = 1.00
DEFAULT_SHIPMENT_TREASURY_ADA = 0.10
DEFAULT_SHIPMENT_MIN_TX_FEE_ADA = 0.00
DEFAULT_ORACLE_FEE_PKH = DEFAULT_RA_DESIGNER_PKH
MIN_ROYALTY_UTXO_ADA = 1.20
MAX_ROYALTY_OUTPUTS_PER_TX = 20

STATIC_DIR = Path(__file__).parent / "static"
SHIP_DEADLINE_SECONDS = 72 * 3600  # 72 hours to hand off to carrier
MAX_JSON_BYTES = 16 * 1024 * 1024   # 16 MB max JSON payload (supports multi-part kit uploads)
MAX_STL_BYTES = 25 * 1024 * 1024    # 25 MB max raw STL upload
MAX_ICON_BYTES = 1 * 1024 * 1024    # 1 MB max corner badge icon upload


class PayloadTooLargeError(Exception):
    """Raised when an HTTP request body exceeds the endpoint byte limit."""


class RateLimiter:
    """Thread-safe in-memory per-IP sliding-window rate limiter."""

    def __init__(self) -> None:
        self._lock = threading.Lock()
        self._hits: Dict[Tuple[str, str], deque] = defaultdict(deque)

    def check(self, bucket: str, client_ip: str, max_requests: int, window_seconds: int = 60) -> Tuple[bool, int]:
        if max_requests <= 0:
            return True, 0
        now = time.monotonic()
        cutoff = now - float(window_seconds)
        key = (bucket, client_ip or "unknown")
        with self._lock:
            q = self._hits[key]
            while q and q[0] < cutoff:
                q.popleft()
            if len(q) >= max_requests:
                retry_after = max(1, int(window_seconds - (now - q[0])))
                return False, retry_after
            q.append(now)
            return True, 0


def validate_outbound_url(raw_url: str, *, allow_private_lan: bool = True, allow_bare_ip: bool = False) -> str:
    """SSRF guard for operator-configured URLs (OctoPrint, Moonraker, Bambu LAN, Kupo, riverArk).

    Always blocks non-HTTP(S) schemes and cloud metadata / link-local ranges (169.254.0.0/16, fe80::/10).
    When ADOSIA_BLOCK_PRIVATE_NET=1 or allow_private_lan=False, also blocks loopback & RFC1918 LAN IPs.
    """
    url = (raw_url or "").strip()
    if not url:
        return ""
    if allow_bare_ip and "://" not in url:
        host = url.split(":", 1)[0].strip("[]")
    else:
        parsed = urlparse(url)
        if parsed.scheme not in ("http", "https"):
            raise ValueError("Outbound endpoint must use http:// or https://.")
        host = (parsed.hostname or "").strip()
    if not host:
        raise ValueError("Outbound endpoint hostname is required.")

    block_private = (
        os.environ.get("ADOSIA_BLOCK_PRIVATE_NET", "").strip().lower() in ("1", "true", "yes")
    ) or (not allow_private_lan)

    ips = []
    try:
        ips.append(ipaddress.ip_address(host))
    except ValueError:
        try:
            for info in socket.getaddrinfo(host, None):
                addr_str = info[4][0].split("%", 1)[0]
                ips.append(ipaddress.ip_address(addr_str))
        except Exception as exc:
            raise ValueError(f"Could not resolve endpoint host '{host}': {exc}") from exc

    for ip in ips:
        if ip.is_link_local or ip.is_multicast or ip.is_unspecified:
            raise ValueError(f"Blocked unsafe outbound target IP ({ip}). Cloud metadata and link-local addresses are forbidden.")
        if block_private and (ip.is_private or ip.is_loopback or ip.is_reserved):
            raise ValueError(f"Blocked private/loopback outbound target ({ip}) in production network mode.")
    return url


def build_cardano_royalty_plan(line_royalties: List[Dict[str, Any]]) -> Dict[str, Any]:
    """Aggregate per-item designer royalties by designer_pkh and chunk into <=20-output Cardano txs.

    Prevents Cardano 16 KB maxTxSize overflows on large multi-designer carts and enforces
    the ledger min-UTxO floor (>= 1.2 ADA per on-chain designer payout output).
    """
    agg: Dict[str, Dict[str, Any]] = {}
    for entry in line_royalties:
        raw_ada = round(max(0.0, float(entry.get("royalty_ada") or 0.0)), 2)
        if raw_ada <= 0.0:
            continue
        pkh = str(entry.get("designer_pkh") or DEFAULT_RA_DESIGNER_PKH).strip()
        handle = str(entry.get("designer_handle") or DEFAULT_RA_DESIGNER_HANDLE).strip()
        addr = str(entry.get("designer_address") or DEFAULT_RA_DESIGNER_ADDR).strip()
        units = max(1, int(entry.get("units") or 1))
        cur = agg.get(pkh)
        if not cur:
            agg[pkh] = {
                "designer_pkh": pkh,
                "designer_handle": handle,
                "designer_address": addr,
                "units": units,
                "raw_royalty_ada": raw_ada,
            }
        else:
            cur["units"] += units
            cur["raw_royalty_ada"] = round(cur["raw_royalty_ada"] + raw_ada, 2)

    splits: List[Dict[str, Any]] = []
    for sp in sorted(agg.values(), key=lambda x: -float(x["raw_royalty_ada"])):
        raw_ada = float(sp["raw_royalty_ada"])
        payout_ada = round(max(MIN_ROYALTY_UTXO_ADA, raw_ada), 2)
        splits.append(
            {
                "designer_pkh": sp["designer_pkh"],
                "designer_handle": sp["designer_handle"],
                "designer_address": sp["designer_address"],
                "units": sp["units"],
                "raw_royalty_ada": raw_ada,
                "royalty_ada": payout_ada,
                "min_utxo_floored": payout_ada > raw_ada,
            }
        )

    chunks: List[Dict[str, Any]] = []
    for idx in range(0, len(splits), MAX_ROYALTY_OUTPUTS_PER_TX):
        batch = splits[idx : idx + MAX_ROYALTY_OUTPUTS_PER_TX]
        chunk_num = len(chunks) + 1
        # Conservative Cardano CBOR size estimate: ~2.8 KB base Plutus V3 bond tx + ~140 B per output
        base_bytes = 2850 if chunk_num == 1 else 620
        est_bytes = base_bytes + len(batch) * 145
        chunks.append(
            {
                "chunk_index": chunk_num,
                "includes_bond_cip68_update": chunk_num == 1,
                "output_count": len(batch),
                "total_ada": round(sum(float(x["royalty_ada"]) for x in batch), 2),
                "estimated_tx_bytes": est_bytes,
                "within_16kb_limit": est_bytes <= 16384,
                "designers": [x["designer_handle"] for x in batch],
            }
        )

    total_ada = round(sum(float(x["royalty_ada"]) for x in splits), 2)
    return {
        "splits": splits,
        "chunks": chunks,
        "unique_designers": len(splits),
        "tx_chunk_count": max(1, len(chunks)),
        "total_royalty_ada": total_ada,
    }


class SpaceFabApp:
    """Application container tying together catalog, DB, riverArk clients, and Cardano oracle."""

    def __init__(
        self,
        data_dir: Path,
        models_dir: Optional[Path] = None,
        ada_usd: float = DEFAULT_ADA_USD,
    ):
        self.data_dir = Path(data_dir)
        self.data_dir.mkdir(parents=True, exist_ok=True)
        self.models_dir = Path(models_dir or (self.data_dir / "models"))
        self.queue_dir = self.data_dir / "print-queue"
        self.ada_usd = ada_usd

        self.catalog = ModelCatalog(self.models_dir)
        self.db = SpaceFabDB(self.data_dir / "spacefab.sqlite3", ada_usd=ada_usd)
        self.auth = AuthManager(self.data_dir)
        self.rate_limiter = RateLimiter()
        self.oracle = Ed25519ShippingOracle.load_or_create(self.data_dir / "oracle.ed25519.hex")
        self.sandbox_riverark = SandboxRiverArkClient(expiry_seconds=90)

    def _riverark_for_printer(self, printer_with_secrets: Dict[str, Any]):
        api_key = (printer_with_secrets.get("riverark_api_key") or "").strip()
        if api_key:
            base_url = printer_with_secrets.get("riverark_base_url") or "https://ark.riverark.io"
            return RiverArkClient(api_key=api_key, base_url=base_url), False
        return self.sandbox_riverark, True

    def create_order_and_invoice(self, payload: Dict[str, Any]) -> Dict[str, Any]:
        shipping_method = str(payload.get("shipping_method") or "usps_ground").strip().lower()
        machine_id = str(payload.get("machine_id") or "").strip().upper()
        buyer_name = str(payload.get("buyer_name") or "Community Buyer").strip()
        shipping_address = str(payload.get("shipping_address") or "").strip()
        shipping_zip = str(payload.get("shipping_zip") or "").strip()
        buyer_region = str(payload.get("buyer_region") or "US").strip().upper()
        buyer_user_id = str(payload.get("buyer_user_id") or "").strip()
        sort_strategy = str(payload.get("sort_strategy") or "best_value").strip().lower()

        raw_cart = payload.get("cart_items")
        if isinstance(raw_cart, list) and len(raw_cart) > 0:
            return self._create_cart_order(
                cart_items=raw_cart,
                shipping_method=shipping_method,
                machine_id=machine_id,
                buyer_name=buyer_name,
                shipping_address=shipping_address,
                shipping_zip=shipping_zip,
                buyer_region=buyer_region,
                buyer_user_id=buyer_user_id,
                sort_strategy=sort_strategy,
            )

        item_type = str(payload.get("item_type") or ("kit" if payload.get("kit_id") else "single")).strip().lower()
        kit_id = str(payload.get("kit_id") or "").strip()
        model_id = str(payload.get("model_id") or kit_id).strip()
        material = str(payload.get("material") or "PLA").strip().upper()
        color = str(payload.get("color") or "obsidian").strip().lower()
        layer_height = str(payload.get("layer_height") or "0.20").strip()
        infill_pct = max(10, min(100, int(payload.get("infill_pct") or 20)))
        supports = bool(payload.get("supports", False))
        quantity = max(1, int(payload.get("quantity") or 1))

        parts_list = []
        designer_handle = DEFAULT_RA_DESIGNER_HANDLE
        designer_address = DEFAULT_RA_DESIGNER_ADDR
        designer_pkh = DEFAULT_RA_DESIGNER_PKH
        royalty_ada = 0.0
        is_ra_official = False
        req_mats: List[str] = []
        if item_type == "kit":
            kit = self.catalog.get_kit(
                kit_id or model_id,
                material=material,
                layer_height=layer_height,
                infill_pct=infill_pct,
                supports=supports,
                quantity=quantity,
                shipping_method=shipping_method,
            )
            item_id = kit["kit_id"]
            item_name = kit["name"]
            quote = kit["quote"]
            req_mats = list(kit.get("required_materials") or [])
            designer_handle = str(kit.get("designer_handle") or DEFAULT_RA_DESIGNER_HANDLE)
            designer_address = str(kit.get("designer_address") or DEFAULT_RA_DESIGNER_ADDR)
            designer_pkh = str(kit.get("designer_pkh") or derive_pkh_from_address(designer_address))
            royalty_ada = round(float(kit.get("royalty_ada") or 0.0) * quantity, 2)
            is_ra_official = bool(kit.get("is_ra_official", False))
            parts_list = [
                {
                    "part_id": p["part_id"],
                    "name": p["name"],
                    "filename": p["filename"],
                    "kit_id": kit["kit_id"],
                    "quantity": int(p["quantity"]) * quantity,
                    "role": p.get("role", ""),
                }
                for p in kit["parts"]
            ]
        else:
            single = self.catalog.get_single_item(
                model_id,
                material=material,
                layer_height=layer_height,
                infill_pct=infill_pct,
                supports=supports,
                quantity=quantity,
                shipping_method=shipping_method,
            )
            item_id = str(single["model_id"])
            item_name = str(single["name"])
            quote = single["quote"]
            req_mats = list(single.get("required_materials") or [])
            designer_handle = str(single.get("designer_handle") or DEFAULT_RA_DESIGNER_HANDLE)
            designer_address = str(single.get("designer_address") or DEFAULT_RA_DESIGNER_ADDR)
            designer_pkh = str(single.get("designer_pkh") or derive_pkh_from_address(designer_address))
            royalty_ada = round(float(single.get("royalty_ada") or 0.0) * quantity, 2)
            is_ra_official = bool(single.get("is_ra_official", False))
            parts_list = [
                {
                    "part_id": item_id,
                    "name": item_name,
                    "filename": str(single["filename"]),
                    "model_id": item_id,
                    "quantity": quantity,
                    "role": "Single printable part",
                }
            ]

        # Enforce Quarantine & Material Safety Locks before taking payment
        design_key = f"{item_type}:{item_id}"
        ver_info = self.db.get_design_reviews(design_key)["verification"]
        if ver_info.get("quarantined"):
            raise ValueError(
                f"Design '{item_name}' is currently quarantined for CAD revision "
                f"({ver_info.get('quarantine_reason') or 'fit check pending v2'})."
            )
        if req_mats and material not in req_mats:
            raise ValueError(
                f"Material safety lock: '{item_name}' requires {' or '.join(req_mats)} "
                f"({material} is disabled for heat/durability safety)."
            )

        color_mode = str(payload.get("color_mode") or "single").strip().lower()
        if color_mode not in ("single", "split_parts", "layer_swap", "ams_inlay"):
            color_mode = "single"
        accent_color = str(payload.get("accent_color") or "").strip()[:32]
        mc_unit_fee = 4.0 if color_mode == "ams_inlay" else (2.0 if color_mode in ("split_parts", "layer_swap") else 0.0)
        mc_surcharge = round(mc_unit_fee * quantity, 2)

        # Re-quote shipping for the buyer's region (US / EU / UK / CA)
        reg_ship = get_shipping_price(shipping_method, float(quote["filament_grams"]), region=buyer_region)
        reg_total = round(float(quote["subtotal_usd"]) + mc_surcharge + float(reg_ship["price_usd"]), 2)
        royalty_plan = build_cardano_royalty_plan(
            [
                {
                    "designer_pkh": designer_pkh,
                    "designer_handle": designer_handle,
                    "designer_address": designer_address,
                    "royalty_ada": royalty_ada,
                    "units": quantity,
                }
            ]
        )

        return self._finalize_order(
            item_type=item_type,
            item_id=item_id,
            item_name=item_name,
            parts_list=parts_list,
            material=material,
            color=color,
            color_mode=color_mode,
            accent_color=accent_color,
            layer_height=layer_height,
            infill_pct=infill_pct,
            supports=supports,
            quantity=quantity,
            total_usd=reg_total,
            shipping_method=str(reg_ship["id"]),
            shipping_usd=float(reg_ship["price_usd"]),
            filament_grams=float(quote["filament_grams"]),
            print_hours=float(quote["print_hours"]),
            invoice_items=[
                {
                    "description": f"Adosia {'Kit' if item_type == 'kit' else '3D Print'}: {item_name} ({material} {layer_height}mm x{quantity})",
                    "amount": reg_total,
                }
            ],
            machine_id=machine_id,
            buyer_name=buyer_name,
            shipping_address=shipping_address,
            shipping_zip=shipping_zip,
            buyer_region=buyer_region,
            buyer_user_id=buyer_user_id,
            sort_strategy=sort_strategy,
            designer_handle=designer_handle,
            designer_address=designer_address,
            designer_pkh=designer_pkh,
            royalty_ada=royalty_plan["total_royalty_ada"],
            royalty_plan=royalty_plan,
            ra_creator_fee_waiver_usd=round(float(quote.get("designer_fee_usd") or 0.0), 2) if is_ra_official else 0.0,
        )

    def _price_cart_lines(
        self,
        raw_cart: list,
        shipping_method: str,
        buyer_region: str = "US",
    ) -> List[Dict[str, Any]]:
        priced: List[Dict[str, Any]] = []
        for line in raw_cart:
            l_type = str(line.get("item_type") or ("kit" if line.get("kit_id") else "single")).lower()
            l_mat = str(line.get("material") or "PETG").upper()
            l_col = str(line.get("color") or "signal").lower()
            l_lh = str(line.get("layer_height") or "0.20")
            l_inf = max(10, min(100, int(line.get("infill_pct") or 20)))
            l_sup = bool(line.get("supports", False))
            l_qty = max(1, int(line.get("quantity") or 1))

            if l_type == "kit":
                kid = str(line.get("kit_id") or line.get("model_id") or "").strip()
                kit = self.catalog.get_kit(
                    kid,
                    material=l_mat,
                    layer_height=l_lh,
                    infill_pct=l_inf,
                    supports=l_sup,
                    quantity=l_qty,
                    shipping_method=shipping_method,
                )
                q = kit["quote"]
                line_print = round(float(q.get("item_price_usd") or q["subtotal_usd"]), 2)
                line_vol = round(float(kit["volume_cm3"]) * l_qty, 2)
                line_roy = round(float(kit.get("royalty_ada") or 0.0) * l_qty, 2)
                line_ra_waiver = round(float(q.get("designer_fee_usd") or 0.0), 2) if bool(kit.get("is_ra_official", False)) else 0.0
                d_handle = str(kit.get("designer_handle") or DEFAULT_RA_DESIGNER_HANDLE)
                d_addr = str(kit.get("designer_address") or DEFAULT_RA_DESIGNER_ADDR)
                d_pkh = str(kit.get("designer_pkh") or derive_pkh_from_address(d_addr))
                name = kit["name"]
                thumb_url = kit.get("thumb_url", "")
                part_count = kit["part_count"]
                parts_expanded = [
                    {
                        "part_id": p["part_id"],
                        "name": f"{p['name']} [{l_mat}/{l_col}]",
                        "filename": p["filename"],
                        "kit_id": kit["kit_id"],
                        "quantity": int(p["quantity"]) * l_qty,
                        "role": p.get("role", ""),
                    }
                    for p in kit["parts"]
                ]
            else:
                mid = str(line.get("model_id") or "").strip()
                single = self.catalog.get_single_item(
                    mid,
                    material=l_mat,
                    layer_height=l_lh,
                    infill_pct=l_inf,
                    supports=l_sup,
                    quantity=l_qty,
                    shipping_method=shipping_method,
                )
                q = single["quote"]
                line_print = round(float(q.get("item_price_usd") or q["subtotal_usd"]), 2)
                line_vol = round(float(single["volume_cm3"]) * l_qty, 2)
                line_roy = round(float(single.get("royalty_ada") or 0.0) * l_qty, 2)
                line_ra_waiver = round(float(q.get("designer_fee_usd") or 0.0), 2) if bool(single.get("is_ra_official", False)) else 0.0
                d_handle = str(single.get("designer_handle") or DEFAULT_RA_DESIGNER_HANDLE)
                d_addr = str(single.get("designer_address") or DEFAULT_RA_DESIGNER_ADDR)
                d_pkh = str(single.get("designer_pkh") or derive_pkh_from_address(d_addr))
                name = str(single["name"])
                thumb_url = str(single.get("thumb_url") or "")
                part_count = 1
                parts_expanded = [
                    {
                        "part_id": str(single["model_id"]),
                        "name": f"{name} [{l_mat}/{l_col}]",
                        "filename": str(single["filename"]),
                        "model_id": str(single["model_id"]),
                        "quantity": l_qty,
                        "role": "Single printable part",
                    }
                ]

            l_cmode = str(line.get("color_mode") or "single").strip().lower()
            if l_cmode not in ("single", "split_parts", "layer_swap", "ams_inlay"):
                l_cmode = "single"
            l_accent = str(line.get("accent_color") or "").strip()[:32]
            l_mc_fee = round((4.0 if l_cmode == "ams_inlay" else (2.0 if l_cmode in ("split_parts", "layer_swap") else 0.0)) * l_qty, 2)
            line_print = round(line_print + l_mc_fee, 2)

            priced.append(
                {
                    "item_type": l_type,
                    "model_id": line.get("kit_id") if l_type == "kit" else line.get("model_id"),
                    "name": name,
                    "material": l_mat,
                    "color": l_col,
                    "color_mode": l_cmode,
                    "accent_color": l_accent,
                    "layer_height": l_lh,
                    "infill_pct": l_inf,
                    "supports": l_sup,
                    "quantity": l_qty,
                    "part_count": part_count,
                    "line_print_usd": line_print,
                    "grams": round(float(q["filament_grams"]), 1),
                    "hours": round(float(q["print_hours"]), 2),
                    "volume_cm3": line_vol,
                    "royalty_ada": line_roy,
                    "ra_creator_fee_waiver_usd": line_ra_waiver,
                    "designer_handle": d_handle,
                    "designer_address": d_addr,
                    "designer_pkh": d_pkh,
                    "thumb_url": thumb_url,
                    "parts_expanded": parts_expanded,
                }
            )
        return priced

    def _plan_cart_shipments(
        self,
        priced_lines: List[Dict[str, Any]],
        shipping_method: str,
        buyer_region: str = "US",
        preferred_machine_id: str = "",
        buyer_zip: str = "",
        sort_strategy: str = "best_value",
    ) -> List[Dict[str, Any]]:
        """Partition cart items into the minimum number of bonded operator sub-orders.

        Ranks eligible printers by Price/Cost + Delivery Time (cheaper/faster bids carry
        higher ADA bond slash risk) and splits large/mixed carts only when necessary.
        """
        if not priced_lines:
            return []

        all_mats = sorted({str(x["material"]).upper() for x in priced_lines})
        total_print = round(sum(float(x["line_print_usd"]) for x in priced_lines), 2)
        total_hours = round(sum(float(x["hours"]) for x in priced_lines), 2)
        ship_lines = [{"grams": x["grams"], "volume_cm3": x["volume_cm3"], "quantity": x["quantity"]} for x in priced_lines]
        combined = quote_combined_cart_shipping(ship_lines, shipping_method=shipping_method, print_subtotal_usd=total_print, region=buyer_region)
        ship_usd = float(combined["selected"]["price_usd"])
        grand_total = round(total_print + BASE_HANDLING_USD + ship_usd, 2)

        pref = (preferred_machine_id or "").strip().upper()
        if pref == "POOL":
            return [{"printer": {"machine_id": "POOL", "display_name": "Open Maker Pool (Uber Dispatch)", "region_code": buyer_region}, "lines": priced_lines, "combined_shipping": combined, "total_usd": grand_total}]
        if pref and pref != "AUTO":
            p = self.db.get_printer(pref)
            if p:
                p_thresh = float(p.get("free_shipping_threshold") or 0.0) if p.get("free_shipping_enabled") else None
                p_comb = quote_combined_cart_shipping(
                    ship_lines,
                    shipping_method=shipping_method,
                    print_subtotal_usd=total_print,
                    region=buyer_region,
                    free_ground_threshold_usd=p_thresh,
                )
                p_total = round(total_print + BASE_HANDLING_USD + float(p_comb["selected"]["price_usd"]), 2)
                return [{"printer": p, "lines": priced_lines, "combined_shipping": p_comb, "total_usd": p_total}]

        all_royalty_ada = round(sum(float(x.get("royalty_ada") or 0.0) for x in priced_lines), 2)
        single_eligible = self.db.filter_eligible_printers(
            all_mats,
            min_cap_usd=grand_total,
            buyer_region=buyer_region,
            buyer_zip=buyer_zip,
            base_print_usd=total_print,
            shipping_usd=ship_usd,
            print_hours=total_hours,
            sort_strategy=sort_strategy,
            required_royalty_ada=all_royalty_ada,
        )
        if single_eligible:
            top_p = single_eligible[0]
            top_thresh = float(top_p.get("free_shipping_threshold") or 0.0) if top_p.get("free_shipping_enabled") else None
            top_comb = quote_combined_cart_shipping(
                ship_lines,
                shipping_method=shipping_method,
                print_subtotal_usd=total_print,
                region=buyer_region,
                free_ground_threshold_usd=top_thresh,
            )
            top_total = round(total_print + BASE_HANDLING_USD + float(top_comb["selected"]["price_usd"]), 2)
            return [{"printer": top_p, "lines": priced_lines, "combined_shipping": top_comb, "total_usd": top_total}]

        # Greedy multi-operator split: assign each line to the best-priced/fastest compatible printer
        pool = self.db.filter_eligible_printers(
            [],
            min_cap_usd=0.0,
            buyer_region=buyer_region,
            buyer_zip=buyer_zip,
            sort_strategy=sort_strategy,
        )
        remaining_cap: Dict[str, float] = {p["machine_id"]: float(p["available_cap_usd"]) for p in pool}
        buckets: Dict[str, Dict[str, Any]] = {}
        bucket_order: List[str] = []

        for line in sorted(priced_lines, key=lambda x: -float(x["line_print_usd"])):
            mat = str(line["material"]).upper()
            needed = float(line["line_print_usd"]) + BASE_HANDLING_USD + 6.0
            chosen = None
            # Prefer an operator already in this cart to maximize combined-box shipping
            for mid in bucket_order:
                p = buckets[mid]["printer"]
                if mat in set(p.get("supported_materials") or []) and remaining_cap.get(mid, 0.0) >= float(line["line_print_usd"]):
                    chosen = p
                    break
            if not chosen:
                for p in pool:
                    if mat in set(p.get("supported_materials") or []) and remaining_cap.get(p["machine_id"], 0.0) >= needed:
                        chosen = p
                        break
            if not chosen:
                for p in pool:
                    if mat in set(p.get("supported_materials") or []) and remaining_cap.get(p["machine_id"], 0.0) >= float(line["line_print_usd"]):
                        chosen = p
                        break
            if not chosen:
                raise ValueError(
                    f"Unable to place {line['name']} ({mat}, ${line['line_print_usd']:.2f}) - "
                    "no active bonded printer has matching material & remaining bond capacity."
                )
            mid = chosen["machine_id"]
            if mid not in buckets:
                buckets[mid] = {"printer": chosen, "lines": []}
                bucket_order.append(mid)
            buckets[mid]["lines"].append(line)
            remaining_cap[mid] = round(max(0.0, remaining_cap[mid] - float(line["line_print_usd"])), 2)

        groups: List[Dict[str, Any]] = []
        for mid in bucket_order:
            glines = buckets[mid]["lines"]
            g_print = round(sum(float(x["line_print_usd"]) for x in glines), 2)
            g_ship_lines = [{"grams": x["grams"], "volume_cm3": x["volume_cm3"], "quantity": x["quantity"]} for x in glines]
            gp = buckets[mid]["printer"]
            g_thresh = float(gp.get("free_shipping_threshold") or 0.0) if gp.get("free_shipping_enabled") else None
            g_comb = quote_combined_cart_shipping(
                g_ship_lines,
                shipping_method=shipping_method,
                print_subtotal_usd=g_print,
                region=buyer_region,
                free_ground_threshold_usd=g_thresh,
            )
            g_total = round(g_print + BASE_HANDLING_USD + float(g_comb["selected"]["price_usd"]), 2)
            groups.append({"printer": gp, "lines": glines, "combined_shipping": g_comb, "total_usd": g_total})
        return groups

    def quote_cart(self, payload: Dict[str, Any]) -> Dict[str, Any]:
        """Compute exact backend combined-box shipping, price+delivery routing, multi-operator split & Cardano royalty chunks."""
        raw_cart = payload.get("cart_items") or []
        shipping_method = str(payload.get("shipping_method") or "usps_ground").strip().lower()
        buyer_region = str(payload.get("buyer_region") or "US").strip().upper()
        buyer_zip = str(payload.get("shipping_zip") or "").strip()
        sort_strategy = str(payload.get("sort_strategy") or "best_value").strip().lower()
        preferred_machine_id = str(payload.get("preferred_machine_id") or "").strip().upper()
        if not isinstance(raw_cart, list) or not raw_cart:
            return {
                "items": [],
                "print_subtotal_usd": 0.0,
                "handling_usd": 0.0,
                "shipping_usd": 0.0,
                "total_usd": 0.0,
                "royalty_ada": 0.0,
                "combined_shipping": None,
                "dual_rail": compute_dual_rail_pricing(0.50),
                "eligible_printers": self.db.filter_eligible_printers([], min_cap_usd=0.0, buyer_region=buyer_region, buyer_zip=buyer_zip, sort_strategy=sort_strategy),
                "shipment_count": 0,
                "royalty_plan": build_cardano_royalty_plan([]),
            }

        priced_lines = self._price_cart_lines(raw_cart, shipping_method=shipping_method, buyer_region=buyer_region)
        ship_lines = [{"grams": x["grams"], "volume_cm3": x["volume_cm3"], "quantity": x["quantity"]} for x in priced_lines]
        total_print_usd = round(sum(float(x["line_print_usd"]) for x in priced_lines), 2)
        total_grams = round(sum(float(x["grams"]) for x in priced_lines), 1)
        total_hours = round(sum(float(x["hours"]) for x in priced_lines), 2)
        total_vol = round(sum(float(x["volume_cm3"]) for x in priced_lines), 1)

        royalty_plan = build_cardano_royalty_plan(
            [
                {
                    "designer_pkh": x["designer_pkh"],
                    "designer_handle": x["designer_handle"],
                    "designer_address": x["designer_address"],
                    "royalty_ada": x["royalty_ada"],
                    "units": x["quantity"],
                }
                for x in priced_lines
            ]
        )

        combined = quote_combined_cart_shipping(
            line_items=ship_lines,
            shipping_method=shipping_method,
            print_subtotal_usd=total_print_usd,
            region=buyer_region,
        )
        ship_usd = float(combined["selected"]["price_usd"])
        grand_total = round(total_print_usd + BASE_HANDLING_USD + ship_usd, 2)
        cart_materials = sorted({str(line["material"]).upper() for line in priced_lines})
        eligible = self.db.filter_eligible_printers(
            cart_materials,
            min_cap_usd=grand_total,
            buyer_region=buyer_region,
            buyer_zip=buyer_zip,
            base_print_usd=total_print_usd,
            shipping_usd=ship_usd,
            print_hours=total_hours,
            sort_strategy=sort_strategy,
            required_royalty_ada=royalty_plan["total_royalty_ada"],
        )

        shipment_plan: List[Dict[str, Any]] = []
        operator_currency = "USD"
        try:
            groups = self._plan_cart_shipments(
                priced_lines,
                shipping_method=shipping_method,
                buyer_region=buyer_region,
                preferred_machine_id=preferred_machine_id,
                buyer_zip=buyer_zip,
                sort_strategy=sort_strategy,
            )
            if len(groups) > 1:
                ship_usd = round(sum(float(g["combined_shipping"]["selected"]["price_usd"]) for g in groups), 2)
                handling_total = round(BASE_HANDLING_USD * len(groups), 2)
                grand_total = round(total_print_usd + handling_total + ship_usd, 2)
            elif len(groups) == 1:
                handling_total = BASE_HANDLING_USD
                combined = groups[0]["combined_shipping"]
                ship_usd = float(combined["selected"]["price_usd"])
                p0 = groups[0]["printer"]
                operator_currency = str(p0.get("shop_currency") or "USD").upper()
                pm0 = float(p0.get("price_multiplier") or 1.0)
                grand_total = round(round(total_print_usd * pm0, 2) + handling_total + ship_usd, 2)
            else:
                handling_total = BASE_HANDLING_USD
            for g in groups:
                bq = g["printer"].get("bid_quote") or {}
                shipment_plan.append(
                    {
                        "machine_id": g["printer"]["machine_id"],
                        "display_name": g["printer"]["display_name"],
                        "region_code": g["printer"]["region_code"],
                        "shop_currency": str(g["printer"].get("shop_currency") or "USD").upper(),
                        "free_shipping_enabled": bool(g["printer"].get("free_shipping_enabled", False)),
                        "free_shipping_threshold": float(g["printer"].get("free_shipping_threshold") or 0.0),
                        "item_count": len(g["lines"]),
                        "total_usd": float(g["total_usd"]),
                        "est_delivery_days": int(bq.get("est_delivery_days") or 4),
                        "price_multiplier": float(bq.get("price_multiplier") or g["printer"].get("price_multiplier") or 1.0),
                        "slash_multiplier": float(bq.get("slash_multiplier") or g["printer"].get("slash_multiplier") or 2.0),
                    }
                )
        except ValueError:
            handling_total = BASE_HANDLING_USD

        total_ra_waiver = round(sum(float(x.get("ra_creator_fee_waiver_usd") or 0.0) for x in priced_lines), 2)
        public_items = [{k: v for k, v in x.items() if k != "parts_expanded"} for x in priced_lines]
        return {
            "items": public_items,
            "print_subtotal_usd": total_print_usd,
            "handling_usd": handling_total,
            "shipping_usd": ship_usd,
            "total_usd": grand_total,
            "operator_currency": operator_currency,
            "total_grams": total_grams,
            "total_hours": total_hours,
            "total_volume_cm3": total_vol,
            "royalty_ada": royalty_plan["total_royalty_ada"],
            "royalty_plan": royalty_plan,
            "required_materials": cart_materials,
            "buyer_region": buyer_region,
            "combined_shipping": combined,
            "dual_rail": compute_dual_rail_pricing(grand_total, ra_creator_fee_waiver_usd=total_ra_waiver),
            "eligible_printers": eligible,
            "shipment_count": max(1, len(shipment_plan)),
            "shipment_plan": shipment_plan,
        }

    def _create_cart_order(
        self,
        cart_items: list,
        shipping_method: str,
        machine_id: str,
        buyer_name: str,
        shipping_address: str,
        shipping_zip: str,
        buyer_region: str = "US",
        buyer_user_id: str = "",
        sort_strategy: str = "best_value",
    ) -> Dict[str, Any]:
        """Create unified or auto-split multi-operator cart orders with aggregated chunked designer royalties."""
        priced_lines = self._price_cart_lines(cart_items, shipping_method=shipping_method, buyer_region=buyer_region)
        groups = self._plan_cart_shipments(
            priced_lines,
            shipping_method=shipping_method,
            buyer_region=buyer_region,
            preferred_machine_id=machine_id,
            buyer_zip=shipping_zip,
            sort_strategy=sort_strategy,
        )

        created_responses: List[Dict[str, Any]] = []
        for g in groups:
            glines = g["lines"]
            g_parts = []
            for ln in glines:
                g_parts.extend(ln["parts_expanded"])
            g_grams = round(sum(float(x["grams"]) for x in glines), 1)
            g_hours = round(sum(float(x["hours"]) for x in glines), 2)
            g_qty = sum(int(x["quantity"]) for x in glines)
            g_mats = sorted({str(x["material"]).upper() for x in glines})
            g_names = [f"{x['quantity']}x {x['name']}" for x in glines]
            summary_name = (
                g_names[0]
                if len(g_names) == 1
                else f"Order ({len(glines)} items: {', '.join(g_names[:2])}" + ("..." if len(g_names) > 2 else "") + ")"
            )
            g_royalty_plan = build_cardano_royalty_plan(
                [
                    {
                        "designer_pkh": x["designer_pkh"],
                        "designer_handle": x["designer_handle"],
                        "designer_address": x["designer_address"],
                        "royalty_ada": x["royalty_ada"],
                        "units": x["quantity"],
                    }
                    for x in glines
                ]
            )
            top_designer = g_royalty_plan["splits"][0] if g_royalty_plan["splits"] else {
                "designer_handle": DEFAULT_RA_DESIGNER_HANDLE,
                "designer_address": DEFAULT_RA_DESIGNER_ADDR,
                "designer_pkh": DEFAULT_RA_DESIGNER_PKH,
            }
            ship = g["combined_shipping"]["selected"]
            target_mid = str(g["printer"]["machine_id"]) if (not machine_id or machine_id.upper() == "AUTO") else machine_id
            resp = self._finalize_order(
                item_type="bundle",
                item_id=f"CART-{len(glines)}ITEMS",
                item_name=summary_name[:120],
                parts_list=g_parts,
                material=str(glines[0]["material"]),
                color=str(glines[0]["color"]),
                color_mode=str(glines[0].get("color_mode") or "single"),
                accent_color=str(glines[0].get("accent_color") or ""),
                layer_height=str(glines[0]["layer_height"]),
                infill_pct=int(glines[0]["infill_pct"]),
                supports=any(bool(x["supports"]) for x in glines),
                quantity=g_qty,
                total_usd=float(g["total_usd"]),
                shipping_method=str(ship["id"]),
                shipping_usd=float(ship["price_usd"]),
                filament_grams=g_grams,
                print_hours=g_hours,
                invoice_items=[{"description": f"Adosia {summary_name}"[:180], "amount": float(g["total_usd"])}],
                machine_id=target_mid,
                buyer_name=buyer_name,
                shipping_address=shipping_address,
                shipping_zip=shipping_zip,
                buyer_region=buyer_region,
                buyer_user_id=buyer_user_id,
                sort_strategy=sort_strategy,
                designer_handle=str(top_designer["designer_handle"]),
                designer_address=str(top_designer["designer_address"]),
                designer_pkh=str(top_designer["designer_pkh"]),
                royalty_ada=g_royalty_plan["total_royalty_ada"],
                required_materials=g_mats,
                royalty_plan=g_royalty_plan,
                ra_creator_fee_waiver_usd=round(sum(float(x.get("ra_creator_fee_waiver_usd") or 0.0) for x in glines), 2),
            )
            created_responses.append(resp)

        primary = created_responses[0]
        if len(created_responses) > 1:
            primary["split_orders"] = created_responses
            primary["shipment_count"] = len(created_responses)
        return primary

    def _finalize_order(
        self,
        item_type: str,
        item_id: str,
        item_name: str,
        parts_list: list,
        material: str,
        color: str,
        layer_height: str,
        infill_pct: int,
        supports: bool,
        quantity: int,
        total_usd: float,
        shipping_method: str,
        shipping_usd: float,
        filament_grams: float,
        print_hours: float,
        invoice_items: list,
        machine_id: str,
        buyer_name: str,
        shipping_address: str,
        shipping_zip: str,
        buyer_region: str = "US",
        buyer_user_id: str = "",
        sort_strategy: str = "best_value",
        designer_handle: str = DEFAULT_RA_DESIGNER_HANDLE,
        designer_address: str = DEFAULT_RA_DESIGNER_ADDR,
        designer_pkh: str = DEFAULT_RA_DESIGNER_PKH,
        royalty_ada: float = 0.0,
        required_materials: Optional[List[str]] = None,
        royalty_plan: Optional[Dict[str, Any]] = None,
        ra_creator_fee_waiver_usd: float = 0.0,
        color_mode: str = "single",
        accent_color: str = "",
    ) -> Dict[str, Any]:
        req_mats = sorted({str(m).strip().upper() for m in (required_materials or [material]) if str(m).strip()})
        requested_mid = (machine_id or "").strip()
        base_print_usd = round(max(1.0, float(total_usd) - float(shipping_usd) - BASE_HANDLING_USD), 2)
        now = int(time.time())
        order_id = f"ADO-{uuid.uuid4().hex[:8].upper()}"
        trade_no = f"FAB-{order_id}"
        rplan = royalty_plan or build_cardano_royalty_plan(
            [
                {
                    "designer_pkh": designer_pkh or derive_pkh_from_address(designer_address),
                    "designer_handle": designer_handle,
                    "designer_address": designer_address,
                    "royalty_ada": royalty_ada,
                    "units": quantity,
                }
            ]
        )

        # Uber-style Open Maker Pool Broadcast: no fiat collected until a qualified bonded operator claims the job!
        if requested_mid.upper() == "POOL":
            order_record = {
                "order_id": order_id,
                "model_id": item_id,
                "model_name": item_name,
                "item_type": item_type,
                "parts_json": json.dumps(parts_list),
                "material": material,
                "color": color,
                "color_mode": color_mode,
                "accent_color": accent_color,
                "layer_height": layer_height,
                "infill_pct": infill_pct,
                "supports": 1 if supports else 0,
                "quantity": quantity,
                "total_usd": round(float(total_usd), 2),
                "shipping_method": shipping_method,
                "shipping_usd": shipping_usd,
                "filament_grams": filament_grams,
                "print_hours": print_hours,
                "machine_id": "POOL",
                "buyer_name": buyer_name,
                "shipping_address": shipping_address,
                "shipping_zip": shipping_zip,
                "buyer_region": buyer_region,
                "buyer_user_id": buyer_user_id,
                "trade_no": trade_no,
                "invoice_ref": "",
                "bolt11": "",
                "provider_invoice_id": "",
                "quote_expiration": "",
                "quote_expires_at": now + 1800,
                "sandbox": 1,
                "payment_status": "awaiting_operator",
                "fulfillment_status": "open_for_claim",
                "ship_deadline_at": now + 48 * 3600,
                "created_at": now,
                "payment_rail": "riverark",
                "stripe_payment_intent_id": "",
                "designer_handle": designer_handle,
                "designer_address": designer_address,
                "designer_pkh": designer_pkh or derive_pkh_from_address(designer_address),
                "royalty_ada": round(max(0.0, float(rplan["total_royalty_ada"])), 2),
                "oracle_fee_ada": self._delivery_tax_config()["tax_ada"],
                "royalty_splits_json": json.dumps(rplan["splits"]),
                "royalty_tx_chunks_json": json.dumps(rplan["chunks"]),
                "price_multiplier": 1.0,
                "turnaround_hours": 48,
                "slash_multiplier": compute_slash_multiplier(1.0, 48),
                "est_delivery_days": 4,
                "released_from": "",
                "ra_creator_fee_waiver_usd": round(max(0.0, float(ra_creator_fee_waiver_usd or 0.0)), 2),
            }
            created = self.db.create_order(order_record)
            out = self._format_order_response(created)
            out["royalty_plan"] = rplan
            out["awaiting_operator_claim"] = True
            return out

        if not requested_mid or requested_mid.lower() == "auto":
            eligible = self.db.filter_eligible_printers(
                req_mats,
                min_cap_usd=total_usd,
                buyer_region=buyer_region,
                buyer_zip=shipping_zip,
                base_print_usd=base_print_usd,
                shipping_usd=shipping_usd,
                print_hours=print_hours,
                sort_strategy=sort_strategy,
                required_royalty_ada=float(rplan["total_royalty_ada"]),
            )
            if not eligible:
                raise ValueError(
                    f"No active ADA-bonded printer currently supports {', '.join(req_mats)} "
                    f"with ${total_usd:.2f} available bond capacity and sufficient Wallet B royalty ADA."
                )
            machine_id = str(eligible[0]["machine_id"])
            printer = self.db.get_printer(machine_id, include_secrets=True)
        else:
            machine_id = requested_mid.upper()
            printer = self.db.get_printer(machine_id, include_secrets=True)

        if not printer:
            raise ValueError(f"Unknown printer machine_id: {machine_id}")
        if printer["status"] != "Active":
            raise ValueError(f"Printer {machine_id} is currently {printer['status']} and not accepting orders.")
        if (
            os.environ.get("ADOSIA_REQUIRE_ONCHAIN_BOND", "").strip().lower() in ("1", "true", "yes")
            and not printer.get("onchain_verified")
        ):
            raise ValueError(
                f"Printer {machine_id} does not have a verified on-chain Cardano ADA bond UTxO synced via Koios/Kupo."
            )
        supported = set(printer.get("supported_materials") or [])
        missing_mats = [m for m in req_mats if m not in supported]
        if missing_mats:
            raise ValueError(
                f"Printer {machine_id} only supports {', '.join(printer.get('supported_materials') or [])} "
                f"and cannot print {', '.join(missing_mats)}. Choose a compatible printer or use Auto-Match."
            )

        # Validate operator's unlocked Wallet B ADA covers designer royalties + Adosia delivery tax + tx gas
        tax_cfg = self._delivery_tax_config()
        req_roy_ada = round(
            max(0.0, float(rplan["total_royalty_ada"]))
            + float(tax_cfg["tax_ada"])
            + float(tax_cfg.get("treasury_ada") or 0.0)
            + max(0.30, float(tax_cfg.get("min_tx_fee_ada") or 0.0)),
            2,
        )
        avail_roy_ada = float(printer.get("available_royalty_ada") or 0.0)
        if req_roy_ada > 0.30 and avail_roy_ada < req_roy_ada:
            raise ValueError(
                f"Printer {machine_id} only has {avail_roy_ada:.2f} available ADA in Wallet B, "
                f"but this job requires {req_roy_ada:.2f} ADA for designer royalties, Adosia delivery fee ({tax_cfg['label']}), and Cardano tx gas. "
                "Top up Wallet B or choose another bonded printer."
            )

        pm = float(printer.get("price_multiplier") or 1.0)
        ta_hours = int(printer.get("turnaround_hours") or 48)
        slash_mult = float(printer.get("slash_multiplier") or compute_slash_multiplier(pm, ta_hours))
        designer_fee_usd = round(max(0.0, float(rplan["total_royalty_ada"])) * float(self.ada_usd), 2)
        operator_work_usd = max(0.50, round(base_print_usd - designer_fee_usd, 2))
        adjusted_total = round(max(0.50, operator_work_usd * pm) + designer_fee_usd + BASE_HANDLING_USD + float(shipping_usd), 2)

        if adjusted_total > printer["available_cap_usd"]:
            raise ValueError(
                f"Order total (${adjusted_total:.2f}) exceeds {machine_id}'s available ADA-bonded cap "
                f"(${printer['available_cap_usd']:.2f}). Choose a higher-bonded printer or top up bond."
            )
        bond_usd = float(printer.get("bond_ada") or 0.0) * float(self.ada_usd)
        required_bond_usd = round(adjusted_total * slash_mult, 2)
        if bond_usd < required_bond_usd:
            raise ValueError(
                f"{machine_id}'s bid rate ({pm:.2f}x / {ta_hours}h SLA -> {slash_mult:.2f}x slash risk) "
                f"requires ${required_bond_usd:.2f} in ADA bond, but only ${bond_usd:.2f} is bonded."
            )

        transit_hrs = estimate_transit_hours(
            printer.get("region_code", "US-EAST"),
            printer.get("postal_code", ""),
            buyer_region or "US",
            shipping_zip or "",
        )
        est_deliv_hrs = float(printer.get("active_queue_hours") or 0.0) + float(print_hours or 2.0) + ta_hours + transit_hrs
        est_delivery_days = max(1, int(round(est_deliv_hrs / 24.0)))

        # Bill the discounted (-2% + waived RA Official creator fee) Bitcoin / riverArk USD amount
        ra_waiver = round(max(0.0, float(ra_creator_fee_waiver_usd or 0.0)), 2)
        ra_invoice_usd = float(
            compute_dual_rail_pricing(adjusted_total, ra_creator_fee_waiver_usd=ra_waiver)["riverark_total_usd"]
        )
        final_invoice_items = list(invoice_items)
        if final_invoice_items:
            final_invoice_items = [dict(final_invoice_items[0], amount=ra_invoice_usd)]

        client, is_sandbox = self._riverark_for_printer(printer)

        inv_resp = client.create_invoice(
            machine_id=machine_id,
            trade_no=trade_no,
            items=final_invoice_items,
            currency="USD",
        )
        inv_data = inv_resp.get("data", inv_resp)
        meta = inv_data.get("metadata") or {}
        exp_sec = int(meta.get("quote_expiration_in_sec") or 60)

        order_record = {
            "order_id": order_id,
            "model_id": item_id,
            "model_name": item_name,
            "item_type": item_type,
            "parts_json": json.dumps(parts_list),
            "material": material,
            "color": color,
            "color_mode": color_mode,
            "accent_color": accent_color,
            "layer_height": layer_height,
            "infill_pct": infill_pct,
            "supports": 1 if supports else 0,
            "quantity": quantity,
            "total_usd": adjusted_total,
            "shipping_method": shipping_method,
            "shipping_usd": shipping_usd,
            "filament_grams": filament_grams,
            "print_hours": print_hours,
            "machine_id": machine_id,
            "buyer_name": buyer_name,
            "shipping_address": shipping_address,
            "shipping_zip": shipping_zip,
            "buyer_region": buyer_region,
            "buyer_user_id": buyer_user_id,
            "trade_no": trade_no,
            "invoice_ref": str(inv_data.get("reference") or ""),
            "bolt11": str(meta.get("bolt11_invoice") or ""),
            "provider_invoice_id": str(inv_data.get("provider_invoice_id") or ""),
            "quote_expiration": str(meta.get("quote_expiration") or ""),
            "quote_expires_at": now + exp_sec,
            "sandbox": 1 if is_sandbox else 0,
            "payment_status": "pending",
            "fulfillment_status": "awaiting_payment",
            "ship_deadline_at": now + ta_hours * 3600,
            "created_at": now,
            "payment_rail": "riverark",
            "stripe_payment_intent_id": "",
            "designer_handle": designer_handle,
            "designer_address": designer_address,
            "designer_pkh": designer_pkh or derive_pkh_from_address(designer_address),
            "royalty_ada": round(max(0.0, float(rplan["total_royalty_ada"])), 2),
            "oracle_fee_ada": tax_cfg["tax_ada"],
            "royalty_splits_json": json.dumps(rplan["splits"]),
            "royalty_tx_chunks_json": json.dumps(rplan["chunks"]),
            "price_multiplier": pm,
            "turnaround_hours": ta_hours,
            "slash_multiplier": slash_mult,
            "est_delivery_days": est_delivery_days,
            "released_from": "",
            "ra_creator_fee_waiver_usd": ra_waiver,
        }
        created = self.db.create_order(order_record)
        out = self._format_order_response(created)
        out["royalty_plan"] = rplan
        return out

    def pay_order_with_card(self, order_id: str, card_method: str = "visa") -> Dict[str, Any]:
        """Settle an order via Visa / Mastercard / Apple Pay using Stripe Connect Direct Charge."""
        order = self.db.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        if order["payment_status"] == "paid":
            return self._format_order_response(order)

        printer = self.db.get_printer(order["machine_id"], include_secrets=True)
        if not printer:
            raise KeyError(f"Printer not found: {order['machine_id']}")
        if not printer.get("accepts_card", True):
            raise ValueError(f"Printer {order['machine_id']} does not accept Visa/Card payments; use riverArk USD.")

        dual = compute_dual_rail_pricing(float(order["total_usd"]))
        card_total = float(dual["card_total_usd"])
        app_fee = round(float(order["total_usd"]) * DEFAULT_PLATFORM_FEE_PCT, 2)
        stripe = get_stripe_client(stripe_account_id=str(printer.get("stripe_account_id") or ""))
        intent = stripe.create_payment_intent(
            amount_usd=card_total,
            order_id=order_id,
            description=f"Adosia Space Fab ({card_method.upper()}): {order['model_name']}",
            application_fee_usd=app_fee,
            currency=str(printer.get("shop_currency") or "USD").lower(),
        )

        now = int(time.time())
        if intent.get("status") == "succeeded":
            order = self.db.update_order(
                order_id,
                {
                    "payment_rail": "stripe_card",
                    "stripe_payment_intent_id": intent["payment_intent_id"],
                    "payment_status": "paid",
                    "fulfillment_status": "queued",
                    "paid_at": now,
                    "ship_deadline_at": now + SHIP_DEADLINE_SECONDS,
                },
            )
            if printer.get("printer_driver") in ("sim", "manual"):
                order = self.dispatch_order(order_id)["order"]
        else:
            order = self.db.update_order(
                order_id,
                {
                    "payment_rail": "stripe_card",
                    "stripe_payment_intent_id": intent["payment_intent_id"],
                },
            )
        resp = self._format_order_response(order)
        resp["stripe"] = intent
        return resp

    def poll_order_status(self, order_id: str) -> Dict[str, Any]:
        order = self.db.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        if order["payment_status"] == "paid":
            return self._format_order_response(order)
        if order["payment_status"] == "awaiting_operator" or order["fulfillment_status"] == "open_for_claim":
            resp = self._format_order_response(order)
            resp["awaiting_operator_claim"] = True
            return resp

        printer = self.db.get_printer(order["machine_id"], include_secrets=True)
        if not printer:
            raise KeyError(f"Printer missing for order {order_id}")
        client, _ = self._riverark_for_printer(printer)

        resp = client.get_invoice_status(order["invoice_ref"])
        data = resp.get("data", resp)
        status = str(data.get("status") or "pending")

        # Authoritative check: both reference and trade_no must match our order
        if (
            status == "paid"
            and data.get("reference") == order["invoice_ref"]
            and data.get("trade_no") == order["trade_no"]
        ):
            now = int(time.time())
            order = self.db.update_order(
                order_id,
                {
                    "payment_status": "paid",
                    "fulfillment_status": "queued",
                    "paid_at": now,
                    "ship_deadline_at": now + SHIP_DEADLINE_SECONDS,
                },
            )
            # Auto-dispatch immediately for local simulator printers
            if printer.get("printer_driver") in ("sim", "manual"):
                order = self.dispatch_order(order_id)["order"]
        elif status in ("timed_out", "cancelled", "error"):
            order = self.db.update_order(order_id, {"payment_status": status})

        return self._format_order_response(order)

    def renew_order_invoice(self, order_id: str) -> Dict[str, Any]:
        order = self.db.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        if order["payment_status"] == "paid":
            return self._format_order_response(order)

        printer = self.db.get_printer(order["machine_id"], include_secrets=True)
        if not printer:
            raise KeyError("Printer not found.")
        client, is_sandbox = self._riverark_for_printer(printer)

        # Try to cancel previous invoice; 409 means it was paid at the last second!
        if order["invoice_ref"]:
            try:
                client.cancel_invoice(order["invoice_ref"])
            except RiverArkAPIError as exc:
                if exc.status == 409:
                    return self.poll_order_status(order_id)

        # Bump attempt suffix on trade_no (-R1, -R2, ...)
        m = re.search(r"-R(\d+)$", order["trade_no"])
        next_n = int(m.group(1)) + 1 if m else 1
        base_trade = re.sub(r"-R\d+$", "", order["trade_no"])
        new_trade_no = f"{base_trade}-R{next_n}"

        ra_renew_usd = float(
            compute_dual_rail_pricing(
                float(order["total_usd"]),
                ra_creator_fee_waiver_usd=float(order.get("ra_creator_fee_waiver_usd") or 0.0),
            )["riverark_total_usd"]
        )
        inv_resp = client.create_invoice(
            machine_id=order["machine_id"],
            trade_no=new_trade_no,
            items=[
                {
                    "description": f"Adosia 3D Print: {order['model_name']} ({order['material']} x{order['quantity']})",
                    "amount": ra_renew_usd,
                }
            ],
            currency="USD",
        )
        inv_data = inv_resp.get("data", inv_resp)
        meta = inv_data.get("metadata") or {}
        exp_sec = int(meta.get("quote_expiration_in_sec") or 60)
        now = int(time.time())

        updated = self.db.update_order(
            order_id,
            {
                "trade_no": new_trade_no,
                "invoice_ref": str(inv_data.get("reference") or ""),
                "bolt11": str(meta.get("bolt11_invoice") or ""),
                "provider_invoice_id": str(inv_data.get("provider_invoice_id") or ""),
                "quote_expiration": str(meta.get("quote_expiration") or ""),
                "quote_expires_at": now + exp_sec,
                "sandbox": 1 if is_sandbox else 0,
                "payment_status": "pending",
            },
        )
        return self._format_order_response(updated)

    def simulate_sandbox_payment(self, order_id: str) -> Dict[str, Any]:
        order = self.db.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        if not order["sandbox"]:
            raise ValueError("Cannot simulate payment on a live riverArk order.")
        self.sandbox_riverark.simulate_payment(order["invoice_ref"])
        return self.poll_order_status(order_id)

    def build_order_stl_bundle_zip(self, order_id: str) -> bytes:
        """Package every STL file for an order (single, kit, or cart bundle) + print sheet into a ZIP archive."""
        order = self.db.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")

        buf = io.BytesIO()
        parts = []
        try:
            parts = json.loads(order.get("parts_json") or "[]")
        except Exception:
            parts = []

        added_files: List[str] = []
        with zipfile.ZipFile(buf, "w", compression=zipfile.ZIP_DEFLATED) as zf:
            for idx, part in enumerate(parts, start=1):
                qty = max(1, int(part.get("quantity") or 1))
                fname = str(part.get("filename") or "").strip()
                kit_id = str(part.get("kit_id") or "").strip()
                mid = str(part.get("model_id") or "").strip()
                stl_path: Optional[Path] = None
                try:
                    if kit_id and fname:
                        stl_path = self.catalog.get_kit_part_path(kit_id, fname)
                    elif mid:
                        stl_path = self.catalog.get_model_path(mid)
                    elif order.get("item_type") == "kit" and fname:
                        stl_path = self.catalog.get_kit_part_path(str(order["model_id"]), fname)
                    elif order.get("model_id"):
                        stl_path = self.catalog.get_model_path(str(order["model_id"]))
                except Exception:
                    stl_path = None

                if stl_path and stl_path.is_file():
                    arcname = f"stl/{idx:02d}_x{qty}_{stl_path.name}"
                    zf.writestr(arcname, stl_path.read_bytes())
                    added_files.append(f"  - {arcname} ({part.get('name') or stl_path.stem}, qty {qty})")

            if not added_files:
                # Fallback to primary model or kit parts
                if order.get("item_type") == "kit":
                    kit = self.catalog.get_kit(str(order["model_id"]))
                    for idx, kp in enumerate(kit["parts"], start=1):
                        p = self.catalog.get_kit_part_path(kit["kit_id"], kp["filename"])
                        arcname = f"stl/{idx:02d}_x{kp['quantity']}_{p.name}"
                        zf.writestr(arcname, p.read_bytes())
                        added_files.append(f"  - {arcname} ({kp['name']}, qty {kp['quantity']})")
                else:
                    p = self.catalog.get_model_path(str(order["model_id"]))
                    arcname = f"stl/01_x{order['quantity']}_{p.name}"
                    zf.writestr(arcname, p.read_bytes())
                    added_files.append(f"  - {arcname} ({order['model_name']}, qty {order['quantity']})")

            readme = "\n".join(
                [
                    "ADOSIA SPACE FAB - OPERATOR PRINT JOB BUNDLE",
                    "============================================",
                    f"Order ID:      {order['order_id']}",
                    f"Item:          {order['model_name']} ({order['item_type']})",
                    f"Assigned Node: {order['machine_id']}",
                    f"Material:      {order['material']} | Color: {order.get('color', 'obsidian')}",
                    f"Slicer Target: {order.get('layer_height', '0.20')}mm | {order.get('infill_pct', 20)}% infill | Supports: {'ON' if order.get('supports') else 'OFF'}",
                    f"Est. Mass/Hrs: {order.get('filament_grams', 0)}g / {order.get('print_hours', 0)} hrs",
                    "",
                    "Ship To:",
                    f"  {order.get('buyer_name') or 'Community Buyer'}",
                    f"  {order.get('shipping_address') or '(see Operator Portal label)'}",
                    f"  Postal/ZIP: {order.get('shipping_zip') or ''} | Region: {order.get('buyer_region') or 'US'}",
                    "",
                    "Included STL Files (compatible with Anycubic Slicer Next, OrcaSlicer, Bambu Studio, PrusaSlicer):",
                    *added_files,
                    "",
                    "After printing & packing, enter your carrier tracking number in the Operator Portal",
                    "to publish the shipment proof and settle the on-chain Cardano designer royalty.",
                ]
            )
            zf.writestr("PRINT_JOB_README.txt", readme.encode("utf-8"))

        return buf.getvalue()

    def build_batch_orders_stl_zip(self, order_ids: List[str]) -> bytes:
        """Package STLs from multiple queued orders into ONE combined build-plate ZIP with a sorting sheet."""
        clean_ids: List[str] = []
        for oid in order_ids:
            s = str(oid or "").strip()
            if s and s not in clean_ids:
                clean_ids.append(s)
        if not clean_ids:
            raise ValueError("Select at least one order to build a combined bed plate.")
        if len(clean_ids) > 40:
            raise ValueError("Maximum 40 orders per combined bed plate.")

        buf = io.BytesIO()
        mat_combos: set = set()
        total_grams = 0.0
        total_hours = 0.0
        total_files = 0
        sections: List[str] = []

        with zipfile.ZipFile(buf, "w", compression=zipfile.ZIP_DEFLATED) as zf:
            for o_idx, oid in enumerate(clean_ids, start=1):
                order = self.db.get_order(oid)
                if not order:
                    raise KeyError(f"Order not found: {oid}")
                mat = str(order.get("material") or "PETG").upper()
                col = str(order.get("color") or "obsidian")
                mat_combos.add(f"{mat} ({col})")
                total_grams += float(order.get("filament_grams") or 0)
                total_hours += float(order.get("print_hours") or 0)

                parts = []
                try:
                    parts = json.loads(order.get("parts_json") or "[]")
                except Exception:
                    parts = []

                order_lines: List[str] = [
                    f"ORDER {o_idx}: {oid} - {order['model_name']} [{mat} / {col}]",
                    f"  Ship To: {order.get('buyer_name') or 'Buyer'} | ZIP: {order.get('shipping_zip') or ''} ({order.get('buyer_region') or 'US'})",
                ]
                added_for_order = 0
                for p_idx, part in enumerate(parts, start=1):
                    qty = max(1, int(part.get("quantity") or 1))
                    fname = str(part.get("filename") or "").strip()
                    kid = str(part.get("kit_id") or "").strip()
                    mid = str(part.get("model_id") or "").strip()
                    stl_path: Optional[Path] = None
                    try:
                        if kid and fname:
                            stl_path = self.catalog.get_kit_part_path(kid, fname)
                        elif mid:
                            stl_path = self.catalog.get_model_path(mid)
                        elif order.get("item_type") == "kit" and fname:
                            stl_path = self.catalog.get_kit_part_path(str(order["model_id"]), fname)
                        elif order.get("model_id"):
                            stl_path = self.catalog.get_model_path(str(order["model_id"]))
                    except Exception:
                        stl_path = None
                    if stl_path and stl_path.is_file():
                        arcname = f"plate/{oid}_{p_idx:02d}_x{qty}_{stl_path.name}"
                        zf.writestr(arcname, stl_path.read_bytes())
                        order_lines.append(f"  [ ] {arcname}  ({part.get('name') or stl_path.stem}, qty {qty})")
                        added_for_order += 1
                        total_files += 1

                if added_for_order == 0:
                    if order.get("item_type") == "kit":
                        kit = self.catalog.get_kit(str(order["model_id"]))
                        for p_idx, kp in enumerate(kit["parts"], start=1):
                            p = self.catalog.get_kit_part_path(kit["kit_id"], kp["filename"])
                            arcname = f"plate/{oid}_{p_idx:02d}_x{kp['quantity']}_{p.name}"
                            zf.writestr(arcname, p.read_bytes())
                            order_lines.append(f"  [ ] {arcname}  ({kp['name']}, qty {kp['quantity']})")
                            total_files += 1
                    else:
                        p = self.catalog.get_model_path(str(order["model_id"]))
                        qty = max(1, int(order.get("quantity") or 1))
                        arcname = f"plate/{oid}_01_x{qty}_{p.name}"
                        zf.writestr(arcname, p.read_bytes())
                        order_lines.append(f"  [ ] {arcname}  ({order['model_name']}, qty {qty})")
                        total_files += 1
                sections.append("\n".join(order_lines))

            warn = (
                "NOTE: Multiple materials/colors selected (" + ", ".join(sorted(mat_combos)) + ") - split across separate plates or AMS slots."
                if len(mat_combos) > 1
                else "Single filament batch: " + next(iter(mat_combos), "PETG") + " (drop all STLs in plate/ onto one bed and hit Auto-Arrange!)"
            )
            sheet = "\n".join(
                [
                    "ADOSIA SPACE FAB - COMBINED BED PLATE SORTING SHEET",
                    "===================================================",
                    f"Orders Batched:  {len(clean_ids)}",
                    f"Total STL Files: {total_files}",
                    f"Est. Filament:   {round(total_grams, 1)}g | Est. Print Time: {round(total_hours, 1)} hrs",
                    warn,
                    "",
                    "How to Print:",
                    "  1. Extract plate/ and drag all .STL files into Bambu Studio, OrcaSlicer, PrusaSlicer, or Anycubic Slicer Next.",
                    "  2. Multiply any part whose filename shows _x2, _x4, etc. using Clone in your slicer.",
                    "  3. Click Auto-Arrange to pack the bed, slice, and print together.",
                    "  4. Use the checklist below to sort finished parts into each buyer's box.",
                    "",
                    "\n\n".join(sections),
                ]
            )
            zf.writestr("BED_PLATE_SORTING_SHEET.txt", sheet.encode("utf-8"))
        return buf.getvalue()

    def test_print_policy(self) -> Dict[str, Any]:
        """Return configurable 6-layer Test-Print & Earn anti-abuse policy."""
        def _env_bool(name: str, default: bool) -> bool:
            raw = os.environ.get(name)
            if raw is None or str(raw).strip() == "":
                return default
            return str(raw).strip().lower() not in ("0", "false", "no", "off")

        def _env_float(name: str, default: float) -> float:
            raw = os.environ.get(name)
            if raw is None or str(raw).strip() == "":
                return default
            try:
                return float(raw)
            except Exception:
                return default

        def _env_int(name: str, default: int) -> int:
            raw = os.environ.get(name)
            if raw is None or str(raw).strip() == "":
                return default
            try:
                return int(float(raw))
            except Exception:
                return default

        return {
            "require_bond": _env_bool("ADOSIA_TEST_PRINT_REQUIRE_BOND", True),
            "max_per_design": max(1, _env_int("ADOSIA_TEST_PRINT_MAX_PER_DESIGN", 2)),
            "min_time_ratio": max(0.0, min(1.0, _env_float("ADOSIA_TEST_PRINT_MIN_TIME_RATIO", 0.35))),
            "min_floor_minutes": max(0.0, _env_float("ADOSIA_TEST_PRINT_MIN_FLOOR_MINUTES", 10.0)),
            "challenge_hours": max(0.0, _env_float("ADOSIA_TEST_PRINT_CHALLENGE_HOURS", 48.0)),
            "trusted_shipments_min": max(1, _env_int("ADOSIA_TEST_PRINT_TRUSTED_SHIPMENTS", 5)),
            "daily_max_designs": max(1, _env_int("ADOSIA_TEST_PRINT_DAILY_MAX_DESIGNS", 10)),
            "daily_max_ada": max(1.0, _env_float("ADOSIA_TEST_PRINT_DAILY_MAX_ADA", 50.0)),
            "slash_ada": max(5.0, _env_float("ADOSIA_TEST_PRINT_SLASH_ADA", 50.0)),
            "phash_max_hamming": max(0, _env_int("ADOSIA_TEST_PRINT_PHASH_HAMMING", DEFAULT_PHASH_MAX_HAMMING)),
        }

    def resolve_catalog_design_meta(self, design_key: str) -> Dict[str, Any]:
        """Layer 2: Strictly validate that a design_key exists in the live ModelCatalog and return its metadata."""
        dk = str(design_key or "").strip()
        if not dk:
            raise ValueError("Empty design key.")
        if dk.startswith("kit:"):
            kid = dk.split(":", 1)[1]
            try:
                kit = self.catalog.get_kit(kid)
            except Exception:
                raise ValueError(f"Unknown catalog kit: {dk}")
            q = kit.get("quote") or {}
            hrs = float(q.get("print_hours") or max(0.5, len(kit.get("parts") or []) * 0.45))
            return {
                "design_key": f"kit:{kit['kit_id']}",
                "item_type": "kit",
                "name": str(kit.get("name") or kid),
                "print_hours": round(max(0.25, hrs), 2),
                "kit": kit,
            }
        mid = dk.split(":", 1)[1] if ":" in dk else dk
        try:
            p = self.catalog.get_model_path(mid)
            m = self.catalog.get_model(mid)
        except Exception:
            raise ValueError(f"Unknown catalog design: {dk}")
        q = (m or {}).get("quote") or {}
        hrs = float(q.get("print_hours") or 0.6)
        return {
            "design_key": f"single:{mid}",
            "item_type": "single",
            "name": str((m or {}).get("name") or p.stem),
            "print_hours": round(max(0.2, hrs), 2),
            "path": p,
        }

    def build_test_plate_stl_zip(
        self,
        design_keys: List[str],
        *,
        challenge_nonce: str = "",
        session_id: str = "",
        min_wait_minutes: float = 0.0,
    ) -> Tuple[bytes, float, List[str], List[str]]:
        """Package verified catalog single designs/kits into ONE combined test-print bed plate ZIP with challenge code."""
        clean_keys: List[str] = []
        for dk in design_keys:
            s = str(dk or "").strip()
            if s and s not in clean_keys:
                clean_keys.append(s)
        if not clean_keys:
            raise ValueError("Add at least one catalog design or kit to your test bed plate.")
        if len(clean_keys) > 25:
            raise ValueError("Maximum 25 catalog items per combined test bed plate.")

        resolved = [self.resolve_catalog_design_meta(dk) for dk in clean_keys]
        est_print_minutes = round(sum(float(r["print_hours"]) * 60.0 for r in resolved), 1)
        validated_keys = [r["design_key"] for r in resolved]
        design_names = [r["name"] for r in resolved]

        buf = io.BytesIO()
        lines: List[str] = [
            "ADOSIA SPACE FAB - VERIFIED TEST-PRINT BED PLATE BUNDLE",
            "=======================================================",
            f"Catalog Items on Plate: {len(resolved)}",
            f"Estimated Print Time: ~{est_print_minutes:.0f} min",
        ]
        if challenge_nonce:
            lines.extend([
                "",
                "*** REQUIRED ANTI-FRAUD PHOTO VERIFICATION CODE ***",
                f"CHALLENGE CODE: {challenge_nonce}",
                f"PLATE SESSION:  {session_id}",
                f"MIN PRINT WAIT: {min_wait_minutes:.0f} minutes after download",
                f"Write '{challenge_nonce}' clearly on a piece of paper or sticky note placed NEXT TO",
                "your finished printed parts on the build plate before taking your photo.",
                "Submissions without a valid plate session, or reused/edited photos, are rejected and slashable.",
            ])
        lines.extend([
            "",
            "Drop all .STL files from test_plate/ into your slicer, click Auto-Arrange, print together,",
            "and upload ONE clear overhead/3-4 photo showing the finished parts + your code in Test-Print & Earn.",
            "",
        ])
        idx_file = 0
        with zipfile.ZipFile(buf, "w", compression=zipfile.ZIP_DEFLATED) as zf:
            for meta in resolved:
                dk = meta["design_key"]
                if meta["item_type"] == "kit":
                    kit = meta["kit"]
                    lines.append(f"KIT: {kit['name']} ({dk}) | Rec Material: {kit.get('recommended_material', 'PETG')}")
                    if kit.get("print_notes"):
                        lines.append(f"  Print Notes: {kit['print_notes']}")
                    for kp in kit.get("parts", []):
                        idx_file += 1
                        p = self.catalog.get_kit_part_path(kit["kit_id"], kp["filename"])
                        arc = f"test_plate/{idx_file:02d}_x{kp['quantity']}_{kit['kit_id']}--{p.name}"
                        zf.writestr(arc, p.read_bytes())
                        lines.append(f"  - {arc} ({kp['name']}, qty {kp['quantity']})")
                else:
                    p = meta["path"]
                    idx_file += 1
                    arc = f"test_plate/{idx_file:02d}_x1_{p.name}"
                    zf.writestr(arc, p.read_bytes())
                    lines.append(f"SINGLE: {meta['name']} ({dk}) -> {arc}")
                lines.append("")
            zf.writestr("TEST_PLATE_SHEET.txt", "\n".join(lines).encode("utf-8"))
            if challenge_nonce:
                zf.writestr(
                    f"VERIFICATION-CODE-{challenge_nonce}.txt",
                    (
                        f"CHALLENGE CODE: {challenge_nonce}\n"
                        f"SESSION ID:     {session_id}\n"
                        f"ITEMS:          {', '.join(validated_keys)}\n\n"
                        f"Write {challenge_nonce} clearly on paper next to your printed parts on the bed before photographing.\n"
                    ).encode("utf-8"),
                )
        return buf.getvalue(), est_print_minutes, validated_keys, design_names

    def dispatch_order(self, order_id: str, external_job_id: str = "") -> Dict[str, Any]:
        order = self.db.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        if order["payment_status"] != "paid":
            raise ValueError("Cannot dispatch an unpaid order.")

        if external_job_id:
            updated = self.db.update_order(
                order_id,
                {"fulfillment_status": "printing", "print_job_id": external_job_id},
            )
            return {"order": updated, "dispatch": {"print_job_id": external_job_id}}

        printer = self.db.get_printer(order["machine_id"], include_secrets=True)
        if not printer:
            raise KeyError("Printer not found.")

        # Support multi-part Kit AND multi-item Cart Bundle dispatch
        if order.get("item_type") in ("kit", "bundle"):
            parts = json.loads(order.get("parts_json") or "[]")
            stl_paths = []
            for p in parts:
                if p.get("kit_id"):
                    stl_paths.append(self.catalog.get_kit_part_path(p["kit_id"], p["filename"]))
                elif order.get("item_type") == "kit":
                    stl_paths.append(self.catalog.get_kit_part_path(order["model_id"], p["filename"]))
                else:
                    stl_paths.append(self.catalog.get_model_path(p.get("model_id") or p["filename"]))
        else:
            stl_paths = [self.catalog.get_model_path(order["model_id"])]

        dispatched_jobs = []
        for idx, stl_path in enumerate(stl_paths):
            sliced = slice_stl_to_gcode(
                stl_path=stl_path,
                output_dir=self.data_dir / "sliced",
                layer_height=str(order.get("layer_height") or "0.20"),
                infill_pct=int(order.get("infill_pct") or 20),
                supports=bool(order.get("supports")),
            )
            artifact_path = Path(sliced["artifact_path"])
            part_order = dict(order)
            if len(stl_paths) > 1:
                part_order["order_id"] = f"{order['order_id']}-P{idx + 1}"
            d_res = dispatch_print_job(
                order=part_order,
                artifact_path=artifact_path,
                driver=printer.get("printer_driver", "sim"),
                endpoint=printer.get("printer_endpoint", ""),
                api_key=printer.get("printer_api_key", ""),
                bambu_serial=printer.get("bambu_serial", ""),
                bambu_access_code=printer.get("bambu_access_code", ""),
                queue_dir=self.queue_dir,
            )
            d_res["slicer"] = sliced
            dispatched_jobs.append(d_res)

        primary_job_id = (
            dispatched_jobs[0]["print_job_id"]
            if len(dispatched_jobs) == 1
            else f"{dispatched_jobs[0]['driver']}:{order['order_id']} ({len(dispatched_jobs)} parts)"
        )
        updated = self.db.update_order(
            order_id,
            {
                "fulfillment_status": "printing",
                "print_job_id": primary_job_id,
            },
        )
        return {
            "order": updated,
            "dispatch": {
                "print_job_id": primary_job_id,
                "parts_dispatched": len(dispatched_jobs),
                "jobs": dispatched_jobs,
            },
        }

    def _active_cardano_manifest(self) -> Dict[str, Any]:
        for d in (
            self.data_dir / "blueprints",
            Path(__file__).resolve().parents[2] / "printer-bond",
            Path(__file__).resolve().parent / "blueprints",
        ):
            mf = d / "deployment.json"
            if mf.is_file():
                try:
                    return json.loads(mf.read_text(encoding="utf-8"))
                except Exception:
                    pass
        return {}

    def _printer_v2_binding(self, printer: Dict[str, Any]) -> Tuple[str, str]:
        """Return (policy_id_hex, ref_name_hex) for v2 domain-separated oracle signing."""
        manifest = self._active_cardano_manifest()
        policy_id = str(manifest.get("policy_id") or "").strip().lower()
        asset = str(printer.get("cip68_asset_id") or "").strip().lower()
        ref_name = ""
        if len(asset) == 120:
            if not policy_id:
                policy_id = asset[:56]
            ref_name = asset[56:]
        elif len(asset) == 64:
            ref_name = asset
        return (policy_id if len(policy_id) == 56 else "", ref_name if len(ref_name) == 64 else "")

    def _delivery_tax_config(self) -> Dict[str, Any]:
        """Pure ADA protocol revenue + governance-tunable Cardano L1 Treasury / Fee split
        paid on every shipped print confirmation.

        Enforced on-chain via Plutus V3 RecordShipmentWithRoyalty v3:
          - oracle_fee_pkh + oracle_fee_lovelace (Adosia delivery tax; unconstrained >= 0 for future low minUTxO)
          - treasury_lovelace (Conway tx.treasury_donation >= 0, 1 lovelace min, zero minUTxO)
          - min_tx_fee_lovelace (L1 tx.fee floor >= 0; redirect to SPOs & stakers whenever governance underperforms)

        Env vars:
          - ADOSIA_DELIVERY_TAX_ADA: ADA revenue to Adosia per delivery (default 1.00 ADA)
          - ADOSIA_DELIVERY_TAX_ADDRESS: Adosia Cardano address receiving delivery revenue
          - ADOSIA_SHIPMENT_TREASURY_ADA: Native Cardano L1 treasury_donation per delivery (default 0.10 ADA)
          - ADOSIA_SHIPMENT_MIN_TX_FEE_ADA: Optional L1 tx fee floor in ADA (default 0.00 = standard min fee)
        """
        raw_ada = os.environ.get("ADOSIA_DELIVERY_TAX_ADA", "").strip()
        tax_ada = round(max(0.0, float(raw_ada) if raw_ada else DEFAULT_ORACLE_FEE_ADA), 6)

        raw_treasury = os.environ.get("ADOSIA_SHIPMENT_TREASURY_ADA", "").strip()
        treasury_ada = round(
            max(0.0, float(raw_treasury) if raw_treasury else DEFAULT_SHIPMENT_TREASURY_ADA),
            6,
        )

        raw_min_fee = os.environ.get("ADOSIA_SHIPMENT_MIN_TX_FEE_ADA", "").strip()
        min_tx_fee_ada = round(
            max(0.0, float(raw_min_fee) if raw_min_fee else DEFAULT_SHIPMENT_MIN_TX_FEE_ADA),
            6,
        )

        tax_addr = (
            os.environ.get("ADOSIA_DELIVERY_TAX_ADDRESS", "").strip()
            or os.environ.get("ADOSIA_ADO_DEPOSIT_ADDRESS", "").strip()
            or DEFAULT_RA_DESIGNER_ADDR
        )
        tax_pkh = derive_pkh_from_address(tax_addr)
        if len(tax_pkh) != 56:
            tax_pkh = DEFAULT_ORACLE_FEE_PKH

        return {
            "tax_ada": tax_ada,
            "tax_lovelace": int(round(tax_ada * LOVELACE_PER_ADA)),
            "treasury_ada": treasury_ada,
            "treasury_lovelace": int(round(treasury_ada * LOVELACE_PER_ADA)),
            "min_tx_fee_ada": min_tx_fee_ada,
            "min_tx_fee_lovelace": int(round(min_tx_fee_ada * LOVELACE_PER_ADA)),
            "tax_address": tax_addr,
            "tax_pkh": tax_pkh,
            "label": f"{tax_ada:.2f} ADA" + (f" + {treasury_ada:.2f} ADA Treasury" if treasury_ada > 0 else ""),
        }

    def ship_order_and_attest(
        self, order_id: str, carrier: str, tracking_number: str
    ) -> Dict[str, Any]:
        order = self.db.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        if order["payment_status"] != "paid":
            raise ValueError("Order is not paid.")
        if order["fulfillment_status"] == "shipped":
            raise ValueError("Order is already marked shipped.")
        if not tracking_number.strip():
            raise ValueError("Carrier tracking_number is required.")

        printer = self.db.get_printer(order["machine_id"])
        if not printer:
            raise KeyError("Printer not found.")

        next_nonce = int(printer["attestation_nonce"]) + 1
        batch_hash = hash32(f"{order_id}|{carrier.upper()}|{tracking_number.strip()}")
        royalty_ada = float(order.get("royalty_ada") or 0.0)
        tax_cfg = self._delivery_tax_config()
        oracle_fee_ada = max(float(order.get("oracle_fee_ada") or 0.0), float(tax_cfg["tax_ada"]))
        treasury_ada = float(tax_cfg["treasury_ada"])
        min_tx_fee_ada = float(tax_cfg["min_tx_fee_ada"])
        oracle_fee_pkh = tax_cfg["tax_pkh"]
        designer_pkh = str(order.get("designer_pkh") or DEFAULT_RA_DESIGNER_PKH)
        if len(designer_pkh) != 56:
            designer_pkh = DEFAULT_RA_DESIGNER_PKH
        tx_meta_6810 = {
            "v": 2,
            "app": "adosia-space-fab",
            "order": order_id,
            "model": str(order.get("model_id", ""))[:48],
            "carrier": carrier.upper(),
            "proof": batch_hash.hex(),
            "rail": str(order.get("payment_rail") or "riverark"),
            "designer": str(order.get("designer_handle") or DEFAULT_RA_DESIGNER_HANDLE)[:48],
            "royalty_ada": str(round(royalty_ada, 6)),
            "adosia_fee_ada": str(round(oracle_fee_ada, 6)),
            "cardano_treasury_ada": str(round(treasury_ada, 6)),
            "min_tx_fee_ada": str(round(min_tx_fee_ada, 6)),
        }
        policy_id_hex, ref_name_hex = self._printer_v2_binding(printer)
        if royalty_ada > 0 or oracle_fee_ada > 0 or treasury_ada > 0 or min_tx_fee_ada > 0:
            attestation = self.oracle.sign_shipment_with_royalty(
                machine_id=order["machine_id"],
                nonce=next_nonce,
                count=1,
                batch_hash=batch_hash,
                designer_pkh_hex=designer_pkh,
                royalty_lovelace=int(round(royalty_ada * LOVELACE_PER_ADA)),
                oracle_fee_pkh_hex=oracle_fee_pkh,
                oracle_fee_lovelace=int(round(oracle_fee_ada * LOVELACE_PER_ADA)),
                tx_metadata_6810=tx_meta_6810,
                policy_id=policy_id_hex,
                ref_name=ref_name_hex,
                treasury_lovelace=int(tax_cfg["treasury_lovelace"]),
                min_tx_fee_lovelace=int(tax_cfg["min_tx_fee_lovelace"]),
            )
            attestation["adosia_fee_ada"] = round(oracle_fee_ada, 6)
            attestation["cardano_treasury_ada"] = round(treasury_ada, 6)
            attestation["min_tx_fee_ada"] = round(min_tx_fee_ada, 6)
            attestation["adosia_tax_address"] = tax_cfg["tax_address"]
        else:
            attestation = self.oracle.sign_shipment(
                machine_id=order["machine_id"],
                nonce=next_nonce,
                count=1,
                batch_hash=batch_hash,
                policy_id=policy_id_hex,
                ref_name=ref_name_hex,
            )
        return self.db.apply_shipment_attestation(
            machine_id=order["machine_id"],
            order_id=order_id,
            carrier=carrier.upper(),
            tracking_number=tracking_number.strip(),
            attestation=attestation,
        )

    def slash_missed_order(self, order_id: str) -> Dict[str, Any]:
        order = self.db.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        if order["payment_status"] != "paid":
            raise ValueError("Only paid orders can trigger a missed-shipment slash.")
        if order["fulfillment_status"] in ("shipped", "slashed_missed_deadline"):
            raise ValueError(f"Order is already {order['fulfillment_status']}.")

        printer = self.db.get_printer(order["machine_id"])
        if not printer:
            raise KeyError("Printer not found.")

        # Dynamic bond-risk slash: cheaper/faster bids carry higher slash_multiplier (2.0x to 3.45x)
        slash_mult = max(2.0, float(order.get("slash_multiplier") or 2.0))
        slash_ada = max(25.0, round((order["total_usd"] * slash_mult) / self.ada_usd, 2))
        slash_lovelace = int(round(slash_ada * LOVELACE_PER_ADA))
        next_nonce = int(printer["attestation_nonce"]) + 1
        order_hash = hash32(f"{order_id}|MISSED_DEADLINE|{order['invoice_ref']}")
        policy_id_hex, ref_name_hex = self._printer_v2_binding(printer)
        attestation = self.oracle.sign_slash(
            machine_id=order["machine_id"],
            nonce=next_nonce,
            slash_lovelace=slash_lovelace,
            order_hash=order_hash,
            policy_id=policy_id_hex,
            ref_name=ref_name_hex,
        )
        res = self.db.apply_slash_attestation(
            machine_id=order["machine_id"],
            order_id=order_id,
            attestation=attestation,
        )
        res["slash_multiplier"] = slash_mult
        return res

    def claim_pool_order(self, order_id: str, machine_id: str) -> Dict[str, Any]:
        """Uber-style dispatch claim: first qualified bonded operator claims an open_for_claim order."""
        order = self.db.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        if order["fulfillment_status"] != "open_for_claim":
            raise ValueError(f"Order {order_id} is not open for claim (status: {order['fulfillment_status']}).")

        mid = str(machine_id or "").strip().upper()
        printer = self.db.get_printer(mid, include_secrets=True)
        if not printer:
            raise KeyError(f"Printer not found: {mid}")
        if printer["status"] != "Active":
            raise ValueError(f"Printer {mid} is {printer['status']} and cannot claim open jobs.")
        if (
            os.environ.get("ADOSIA_REQUIRE_ONCHAIN_BOND", "").strip().lower() in ("1", "true", "yes")
            and not printer.get("onchain_verified")
        ):
            raise ValueError(
                f"Printer {mid} does not have a verified on-chain Cardano ADA bond UTxO synced via Koios/Kupo."
            )

        order_mat = str(order.get("material") or "PETG").upper()
        if order_mat not in set(printer.get("supported_materials") or []):
            raise ValueError(f"Printer {mid} does not support {order_mat}.")

        tax_cfg = self._delivery_tax_config()
        order_roy_ada = round(max(0.0, float(order.get("royalty_ada") or 0.0)), 2)
        needed_roy_ada = round(order_roy_ada + float(tax_cfg["tax_ada"]) + 0.30, 2)
        avail_roy_ada = float(printer.get("available_royalty_ada") or 0.0)
        if needed_roy_ada > 0.30 and avail_roy_ada < needed_roy_ada:
            raise ValueError(
                f"Printer {mid} only has {avail_roy_ada:.2f} available ADA in Wallet B, "
                f"but claiming this job requires {needed_roy_ada:.2f} ADA for designer royalties, Adosia delivery fee ({tax_cfg['label']}), and gas."
            )

        pm = float(printer.get("price_multiplier") or 1.0)
        ta_hours = int(printer.get("turnaround_hours") or 48)
        slash_mult = float(printer.get("slash_multiplier") or compute_slash_multiplier(pm, ta_hours))
        already_paid = order["payment_status"] == "paid"

        if already_paid:
            final_total = round(float(order["total_usd"]), 2)
        else:
            base_print = round(
                max(1.0, float(order["total_usd"]) - float(order.get("shipping_usd") or 0.0) - BASE_HANDLING_USD),
                2,
            )
            final_total = round(
                max(1.0, base_print * pm) + BASE_HANDLING_USD + float(order.get("shipping_usd") or 0.0),
                2,
            )

        if final_total > float(printer["available_cap_usd"]):
            raise ValueError(
                f"Order total (${final_total:.2f}) exceeds {mid}'s available ADA-bonded cap "
                f"(${printer['available_cap_usd']:.2f})."
            )
        bond_usd = float(printer.get("bond_ada") or 0.0) * float(self.ada_usd)
        required_bond_usd = round(final_total * slash_mult, 2)
        if bond_usd < required_bond_usd:
            raise ValueError(
                f"{mid}'s rate ({pm:.2f}x / {ta_hours}h SLA -> {slash_mult:.2f}x slash risk) "
                f"requires ${required_bond_usd:.2f} in ADA bond, but only ${bond_usd:.2f} is bonded."
            )

        transit_hrs = estimate_transit_hours(
            printer.get("region_code", "US-EAST"),
            printer.get("postal_code", ""),
            order.get("buyer_region", "US"),
            order.get("shipping_zip", ""),
        )
        est_deliv_hrs = float(printer.get("active_queue_hours") or 0.0) + float(order.get("print_hours") or 2.0) + ta_hours + transit_hrs
        est_delivery_days = max(1, int(round(est_deliv_hrs / 24.0)))
        now = int(time.time())

        if already_paid:
            updates = {
                "fulfillment_status": "queued",
                "ship_deadline_at": now + ta_hours * 3600,
                "price_multiplier": pm,
                "turnaround_hours": ta_hours,
                "slash_multiplier": slash_mult,
                "est_delivery_days": est_delivery_days,
            }
            claimed = self.db.claim_pool_order_atomic(order_id, mid, updates)
            if printer.get("printer_driver") in ("sim", "manual"):
                claimed = self.dispatch_order(order_id)["order"]
            resp = self._format_order_response(claimed)
            resp["claimed_by"] = mid
            return resp

        # Unpaid broadcast order: generate direct riverArk invoice for the claiming operator (zero MTL!)
        client, is_sandbox = self._riverark_for_printer(printer)
        trade_no = f"FAB-{order_id}-C1"
        ra_claim_usd = float(
            compute_dual_rail_pricing(
                final_total,
                ra_creator_fee_waiver_usd=float(order.get("ra_creator_fee_waiver_usd") or 0.0),
            )["riverark_total_usd"]
        )
        inv_resp = client.create_invoice(
            machine_id=mid,
            trade_no=trade_no,
            items=[
                {
                    "description": f"Adosia 3D Print: {order['model_name']} ({order['material']} x{order['quantity']})",
                    "amount": ra_claim_usd,
                }
            ],
            currency="USD",
        )
        inv_data = inv_resp.get("data", inv_resp)
        meta = inv_data.get("metadata") or {}
        exp_sec = int(meta.get("quote_expiration_in_sec") or 60)

        updates = {
            "total_usd": final_total,
            "trade_no": trade_no,
            "invoice_ref": str(inv_data.get("reference") or ""),
            "bolt11": str(meta.get("bolt11_invoice") or ""),
            "provider_invoice_id": str(inv_data.get("provider_invoice_id") or ""),
            "quote_expiration": str(meta.get("quote_expiration") or ""),
            "quote_expires_at": now + exp_sec,
            "sandbox": 1 if is_sandbox else 0,
            "payment_status": "pending",
            "fulfillment_status": "awaiting_payment",
            "ship_deadline_at": now + ta_hours * 3600,
            "price_multiplier": pm,
            "turnaround_hours": ta_hours,
            "slash_multiplier": slash_mult,
            "est_delivery_days": est_delivery_days,
        }
        claimed = self.db.claim_pool_order_atomic(order_id, mid, updates)
        resp = self._format_order_response(claimed)
        resp["claimed_by"] = mid
        return resp

    def release_order_to_pool(self, order_id: str) -> Dict[str, Any]:
        """Release an unshipped queued order back to the Uber Open Maker Pool."""
        order = self.db.release_order_to_pool(order_id)
        return {"order": order, "pool_status": "open_for_claim"}

    def rescue_order_to_backup(
        self, order_id: str, backup_machine_id: str = ""
    ) -> Dict[str, Any]:
        """Self-healing buyer protection: slash Operator A (1.2x ADA bounty to Backup
        Operator B + 0.8x ADA to Cardano Protocol Treasury via Conway tx.treasury_donation)
        and automatically reassign + dispatch the buyer's kit to Backup Operator B."""
        order = self.db.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        if order["payment_status"] != "paid":
            raise ValueError("Only paid orders can be rescued.")
        if order["fulfillment_status"] in ("shipped", "slashed_missed_deadline", "refunded_by_operator"):
            raise ValueError(f"Order is already {order['fulfillment_status']}.")

        orig = self.db.get_printer(order["machine_id"])
        if not orig:
            raise KeyError("Original printer not found.")

        order_mat = str(order.get("material") or "PETG").upper()
        candidates = [
            p
            for p in self.db.list_printers()
            if p["status"] == "Active"
            and p["machine_id"] != orig["machine_id"]
            and p["operator_pkh"] != orig["operator_pkh"]
            and order_mat in set(p.get("supported_materials") or [])
        ]
        if backup_machine_id:
            backup = next((p for p in candidates if p["machine_id"] == backup_machine_id.upper()), None)
        else:
            backup = candidates[0] if candidates else None

        if not backup:
            raise ValueError("No distinct Active backup ADA-bonded printer available for rescue.")

        slash_mult = max(2.0, float(order.get("slash_multiplier") or 2.0))
        bounty_ada = max(15.0, round((order["total_usd"] * slash_mult * 0.60) / self.ada_usd, 2))
        treasury_ada = max(10.0, round((order["total_usd"] * slash_mult * 0.40) / self.ada_usd, 2))
        bounty_lovelace = int(round(bounty_ada * LOVELACE_PER_ADA))
        treasury_lovelace = int(round(treasury_ada * LOVELACE_PER_ADA))

        next_nonce = int(orig["attestation_nonce"]) + 1
        order_hash = hash32(f"{order_id}|REPRINT_BOUNTY|{orig['machine_id']}|{backup['machine_id']}")
        policy_id_hex, ref_name_hex = self._printer_v2_binding(orig)
        attestation = self.oracle.sign_reprint_bounty(
            machine_id=orig["machine_id"],
            nonce=next_nonce,
            bounty_lovelace=bounty_lovelace,
            treasury_lovelace=treasury_lovelace,
            backup_operator_pkh_hex=backup["operator_pkh"],
            order_hash=order_hash,
            policy_id=policy_id_hex,
            ref_name=ref_name_hex,
        )
        res = self.db.apply_reprint_bounty_rescue(
            original_machine_id=orig["machine_id"],
            backup_machine_id=backup["machine_id"],
            order_id=order_id,
            attestation=attestation,
        )
        # Immediately dispatch rescued kit/model to the backup printer if simulator
        if backup.get("printer_driver") == "sim":
            dispatched = self.dispatch_order(order_id)
            res["order"] = dispatched["order"]
            res["dispatch"] = dispatched["dispatch"]
        return res

    def slash_unpaid_royalty(self, order_id: str) -> Dict[str, Any]:
        """Enforce designer royalty payout from the operator's locked Plutus V3 ADA Bond UTxO.

        If an operator prints/ships an order but refuses to broadcast RecordShipmentWithRoyalty
        (or drains Wallet B), the oracle signs SlashToReprintBounty targeting designer_pkh:
        pays 1.5x the unpaid royalty directly to the designer from the locked bond + 0.5x to Cardano Treasury.
        """
        order = self.db.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        if order["payment_status"] != "paid":
            raise ValueError("Only paid orders can trigger a royalty bond slash.")
        royalty_ada = round(float(order.get("royalty_ada") or 0.0), 2)
        if royalty_ada <= 0.0:
            raise ValueError("This order has 0 ADA designer royalty due.")
        printer = self.db.get_printer(order["machine_id"])
        if not printer:
            raise KeyError("Printer not found.")
        designer_pkh = str(order.get("designer_pkh") or DEFAULT_RA_DESIGNER_PKH).strip()
        if len(designer_pkh) != 56:
            designer_pkh = DEFAULT_RA_DESIGNER_PKH
        if designer_pkh == str(printer.get("operator_pkh") or "").strip():
            raise ValueError("Operator and designer share the same PKH; self-slash is not applicable.")

        # Maintain on-chain >= 40% Cardano Treasury share (treasury * 3 >= bounty * 2)
        designer_payout_ada = max(2.0, round(royalty_ada * 1.5, 2))
        treasury_ada = max(1.4, round(designer_payout_ada * (2.0 / 3.0) + 0.01, 2))
        next_nonce = int(printer["attestation_nonce"]) + 1
        order_hash = hash32(f"{order_id}|UNPAID_ROYALTY|{designer_pkh}|{royalty_ada:.2f}")
        policy_id_hex, ref_name_hex = self._printer_v2_binding(printer)
        attestation = self.oracle.sign_reprint_bounty(
            machine_id=printer["machine_id"],
            nonce=next_nonce,
            bounty_lovelace=int(round(designer_payout_ada * LOVELACE_PER_ADA)),
            treasury_lovelace=int(round(treasury_ada * LOVELACE_PER_ADA)),
            backup_operator_pkh_hex=designer_pkh,
            order_hash=order_hash,
            policy_id=policy_id_hex,
            ref_name=ref_name_hex,
        )
        return self.db.apply_royalty_slash_attestation(
            machine_id=printer["machine_id"],
            order_id=order_id,
            attestation=attestation,
        )

    def self_refund_order(self, order_id: str, refund_reference: str) -> Dict[str, Any]:
        """Honest escape hatch: operator refunds buyer directly from their own Strike account
        before the deadline to avoid a 2x ADA bond slash."""
        order = self.db.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        if order["payment_status"] != "paid":
            raise ValueError("Order is not paid.")
        if order["fulfillment_status"] in ("shipped", "slashed_missed_deadline", "refunded_by_operator"):
            raise ValueError(f"Order is already {order['fulfillment_status']}.")
        if not (refund_reference or "").strip():
            raise ValueError("Strike / Lightning refund receipt reference is required.")
        return self.db.apply_operator_self_refund(order_id, refund_reference)

    def _format_order_response(self, order: Dict[str, Any]) -> Dict[str, Any]:
        now = int(time.time())
        remaining = max(0, int(order.get("quote_expires_at", 0)) - now)
        bolt11 = order.get("bolt11") or ""
        provider_id = order.get("provider_invoice_id") or ""
        printer = self.db.get_printer(order["machine_id"]) or {}
        dual = compute_dual_rail_pricing(
            float(order.get("total_usd") or 0.0),
            ra_creator_fee_waiver_usd=float(order.get("ra_creator_fee_waiver_usd") or 0.0),
        )
        return {
            "order": order,
            "payment": {
                "bolt11": bolt11,
                "bolt11_qr": bolt11.upper(),
                "remaining_seconds": remaining,
                "sandbox": bool(order.get("sandbox")),
                "cash_app_url": f"https://cash.app/launch/lightning/{bolt11}" if bolt11 else "",
                "strike_url": f"https://strike.me/pay/{provider_id}" if provider_id else "",
                "lightning_url": f"lightning:{bolt11}" if bolt11 else "",
                "card_enabled": bool(printer.get("accepts_card", True)),
                "stripe_live": bool(os.environ.get("STRIPE_SECRET_KEY", "").strip() and printer.get("stripe_account_id")),
                "dual_rail": dual,
            },
        }

    # ------------------------------------------------------------------
    # Direct-to-Designer Lifetime Digital .STL License Checkout
    # ------------------------------------------------------------------

    def _designer_riverark_client(self, payouts: Dict[str, Any]):
        ra_key = str(payouts.get("designer_riverark_api_key") or "").strip()
        if ra_key:
            return RiverArkClient(
                api_key=ra_key,
                base_url=str(payouts.get("designer_riverark_base_url") or "https://ark.riverark.io"),
            ), False
        platform_key = os.environ.get("RIVERARK_API_KEY", "").strip()
        if platform_key:
            return RiverArkClient(
                api_key=platform_key,
                base_url=os.environ.get("RIVERARK_BASE_URL", "https://ark.riverark.io").strip() or "https://ark.riverark.io",
            ), False
        return self.sandbox_riverark, True

    def create_license_checkout(
        self,
        *,
        design_key: str,
        license_tier: str,
        buyer_user: Optional[Dict[str, Any]] = None,
        buyer_name: str = "",
        buyer_email: str = "",
    ) -> Dict[str, Any]:
        tier = str(license_tier or "personal").strip().lower()
        if tier not in ("personal", "commercial"):
            raise ValueError("License tier must be 'personal' or 'commercial'.")
        if str(design_key or "").startswith("pack:"):
            pack_id = str(design_key)[5:].strip()
            pack = self.db.get_design_pack(pack_id)
            if not pack:
                raise KeyError(f"Design pack not found: {pack_id}")
            item = pack
        else:
            item = self.catalog.resolve_design_for_license(design_key)
        price_usd = float(
            item.get("commercial_license_usd") if tier == "commercial" else item.get("personal_download_usd")
        or 0.0)
        if price_usd <= 0.0:
            raise ValueError(f"Designer has not enabled {tier} .STL downloads for this design.")

        designer_uid = str(item.get("designer_user_id") or "").strip()
        billing_uid = self._resolve_billing_user_id(designer_uid, str(item.get("designer_handle") or ""))
        if billing_uid and billing_uid != "riverark_official":
            binfo = self.db.get_designer_billing(billing_uid)
            if binfo.get("billing_status") == "paused":
                raise ValueError("This designer's .STL storefront is temporarily paused pending account billing verification.")
        payouts = self.db.get_designer_payouts(designer_uid, include_secrets=True) if designer_uid else {}
        currency = str(payouts.get("designer_currency") or "USD").upper()
        dual = compute_dual_rail_pricing(price_usd)

        lic_id = f"LIC-{int(time.time())}-{secrets.token_hex(3).upper()}"
        dl_token = secrets.token_urlsafe(24)
        client, is_sandbox = self._designer_riverark_client(payouts)
        ra_usd = float(dual["riverark_total_usd"])
        inv_resp = client.create_invoice(
            machine_id=f"DESIGNER-{designer_uid or 'STL'}"[:64],
            trade_no=lic_id,
            items=[
                {
                    "name": f"Adosia {tier.title()} STL License: {item.get('name', design_key)}"[:96],
                    "amount": ra_usd,
                }
            ],
            currency="USD",
        )
        inv = inv_resp.get("data") if isinstance(inv_resp.get("data"), dict) else (inv_resp.get("invoice") if isinstance(inv_resp.get("invoice"), dict) else inv_resp)
        meta = inv.get("metadata") if isinstance(inv.get("metadata"), dict) else {}
        bolt11 = str(meta.get("bolt11_invoice") or inv.get("payment_qr_data") or inv.get("bolt11") or "")
        provider_id = str(inv.get("provider_invoice_id") or "")
        invoice_ref = str(inv.get("reference") or inv.get("invoice_ref") or lic_id)

        rec = self.db.create_digital_license(
            {
                "license_id": lic_id,
                "design_key": design_key,
                "item_type": str(item.get("item_type") or "single"),
                "item_name": str(item.get("name") or design_key),
                "license_tier": tier,
                "price_usd": price_usd,
                "currency": currency,
                "designer_user_id": designer_uid,
                "designer_handle": str(item.get("designer_handle") or "Community Designer"),
                "buyer_user_id": str((buyer_user or {}).get("user_id") or ""),
                "buyer_email": str(buyer_email or (buyer_user or {}).get("email") or "").strip(),
                "buyer_name": str(buyer_name or (buyer_user or {}).get("display_name") or "").strip(),
                "payment_rail": "riverark",
                "payment_status": "pending",
                "invoice_ref": invoice_ref,
                "payment_qr_data": bolt11,
                "download_token": dl_token,
            }
        )
        return self._format_license_checkout_payload(rec, payouts, is_sandbox=is_sandbox, provider_id=provider_id)

    def create_license_cart_checkout(
        self,
        *,
        items: List[Dict[str, Any]],
        buyer_user: Optional[Dict[str, Any]] = None,
        buyer_name: str = "",
        buyer_email: str = "",
    ) -> Dict[str, Any]:
        """Checkout 1 or more digital .STL licenses from the shopping cart in a single payment."""
        if not isinstance(items, list) or not items:
            raise ValueError("No .STL items provided for checkout.")
        if len(items) > 50:
            raise ValueError("Maximum 50 .STL downloads per checkout.")
        if len(items) == 1:
            one = items[0]
            return self.create_license_checkout(
                design_key=str(one.get("design_key") or "").strip(),
                license_tier=str(one.get("license_tier") or "personal").strip().lower(),
                buyer_user=buyer_user,
                buyer_name=buyer_name,
                buyer_email=buyer_email,
            )

        resolved: List[Dict[str, Any]] = []
        seen_keys = set()
        for raw in items:
            dkey = str(raw.get("design_key") or "").strip()
            tier = str(raw.get("license_tier") or "personal").strip().lower()
            if not dkey:
                continue
            if tier not in ("personal", "commercial"):
                raise ValueError("License tier must be 'personal' or 'commercial'.")
            dedupe = f"{dkey}|{tier}"
            if dedupe in seen_keys:
                continue
            seen_keys.add(dedupe)
            if dkey.startswith("pack:"):
                pack_id = dkey[5:].strip()
                item = self.db.get_design_pack(pack_id)
                if not item:
                    raise KeyError(f"Design pack not found: {pack_id}")
            else:
                item = self.catalog.resolve_design_for_license(dkey)
            price_usd = float(
                (item.get("commercial_license_usd") if tier == "commercial" else item.get("personal_download_usd"))
                or 0.0
            )
            if price_usd <= 0.0:
                raise ValueError(f"Designer has not enabled {tier} .STL downloads for {item.get('name', dkey)}.")
            resolved.append({"design_key": dkey, "tier": tier, "item": item, "price_usd": round(price_usd, 2)})

        if not resolved:
            raise ValueError("No valid .STL items found for checkout.")
        if len(resolved) == 1:
            one = resolved[0]
            return self.create_license_checkout(
                design_key=one["design_key"],
                license_tier=one["tier"],
                buyer_user=buyer_user,
                buyer_name=buyer_name,
                buyer_email=buyer_email,
            )

        total_usd = round(sum(r["price_usd"] for r in resolved), 2)
        for r in resolved:
            b_uid = self._resolve_billing_user_id(
                str(r["item"].get("designer_user_id") or ""),
                str(r["item"].get("designer_handle") or ""),
            )
            if b_uid and b_uid != "riverark_official":
                binfo = self.db.get_designer_billing(b_uid)
                if binfo.get("billing_status") == "paused":
                    raise ValueError(
                        f"Downloads for {r['item'].get('name', r['design_key'])} are temporarily paused pending creator billing verification."
                    )
        first_uid = str(resolved[0]["item"].get("designer_user_id") or "").strip()
        same_designer = all(str(r["item"].get("designer_user_id") or "").strip() == first_uid for r in resolved)
        payouts = self.db.get_designer_payouts(first_uid, include_secrets=True) if (same_designer and first_uid) else {}
        currency = str(payouts.get("designer_currency") or "USD").upper()
        dual = compute_dual_rail_pricing(total_usd)
        batch_id = f"LICCART-{int(time.time())}-{secrets.token_hex(3).upper()}"
        client, is_sandbox = self._designer_riverark_client(payouts)
        ra_usd = float(dual["riverark_total_usd"])
        inv_items = [
            {
                "name": f"{r['tier'].title()} STL: {r['item'].get('name', r['design_key'])}"[:96],
                "amount": r["price_usd"],
            }
            for r in resolved
        ]
        inv_resp = client.create_invoice(
            machine_id=f"DESIGNER-{first_uid or 'STLCART'}"[:64],
            trade_no=batch_id,
            items=inv_items if abs(sum(i["amount"] for i in inv_items) - ra_usd) < 0.01 else [
                {"name": f"Adosia .STL Cart ({len(resolved)} designs)", "amount": ra_usd}
            ],
            currency="USD",
        )
        inv = inv_resp.get("data") if isinstance(inv_resp.get("data"), dict) else (inv_resp.get("invoice") if isinstance(inv_resp.get("invoice"), dict) else inv_resp)
        meta = inv.get("metadata") if isinstance(inv.get("metadata"), dict) else {}
        bolt11 = str(meta.get("bolt11_invoice") or inv.get("payment_qr_data") or inv.get("bolt11") or "")
        provider_id = str(inv.get("provider_invoice_id") or "")
        invoice_ref = str(inv.get("reference") or inv.get("invoice_ref") or batch_id)

        created: List[Dict[str, Any]] = []
        for idx, r in enumerate(resolved):
            it = r["item"]
            lic_id = f"LIC-{int(time.time())}-{idx + 1}-{secrets.token_hex(2).upper()}"
            rec = self.db.create_digital_license(
                {
                    "license_id": lic_id,
                    "design_key": r["design_key"],
                    "item_type": str(it.get("item_type") or "single"),
                    "item_name": str(it.get("name") or r["design_key"]),
                    "license_tier": r["tier"],
                    "price_usd": r["price_usd"],
                    "currency": currency,
                    "designer_user_id": str(it.get("designer_user_id") or "").strip(),
                    "designer_handle": str(it.get("designer_handle") or "Community Designer"),
                    "buyer_user_id": str((buyer_user or {}).get("user_id") or ""),
                    "buyer_email": str(buyer_email or (buyer_user or {}).get("email") or "").strip(),
                    "buyer_name": str(buyer_name or (buyer_user or {}).get("display_name") or "").strip(),
                    "payment_rail": "riverark",
                    "payment_status": "pending",
                    "invoice_ref": invoice_ref,
                    "payment_qr_data": bolt11,
                    "download_token": secrets.token_urlsafe(24),
                }
            )
            created.append(rec)

        return self._format_license_checkout_payload(created[0], payouts, is_sandbox=is_sandbox, provider_id=provider_id)

    def _license_batch_rows(self, rec: Dict[str, Any]) -> List[Dict[str, Any]]:
        inv_ref = str(rec.get("invoice_ref") or "").strip()
        if inv_ref:
            rows = self.db.list_licenses_by_invoice_ref(inv_ref)
            if rows:
                return rows
        return [rec]

    def _ado_payment_config(self, price_usd: float) -> Dict[str, Any]:
        deposit_addr = os.environ.get("ADOSIA_ADO_DEPOSIT_ADDRESS", "").strip()
        policy_id = os.environ.get("ADOSIA_ADO_POLICY_ID", "").strip().lower()
        raw_name = os.environ.get("ADOSIA_ADO_ASSET_NAME", "41444f").strip()
        # Allow either hex ("41444f") or ASCII ("ADO")
        try:
            bytes.fromhex(raw_name)
            asset_name_hex = raw_name.lower()
        except ValueError:
            asset_name_hex = raw_name.encode("utf-8").hex()
        decimals = max(0, min(12, int(os.environ.get("ADOSIA_ADO_DECIMALS", "0") or "0")))
        ado_usd = max(0.0001, float(os.environ.get("ADOSIA_ADO_USD", "0.02") or "0.02"))
        net = (os.environ.get("ADOSIA_ADO_NETWORK") or os.environ.get("CARDANO_NETWORK") or "preprod").strip().lower()
        if net not in ("preprod", "mainnet"):
            net = "preprod"
        ado_tokens = max(1, int(math.ceil(max(0.01, float(price_usd)) / ado_usd)))
        ado_raw_units = int(ado_tokens * (10 ** decimals))
        return {
            "enabled": bool(deposit_addr),
            "live": bool(deposit_addr and policy_id),
            "deposit_address": deposit_addr,
            "policy_id": policy_id,
            "asset_name_hex": asset_name_hex,
            "unit": (policy_id + asset_name_hex) if policy_id else "",
            "decimals": decimals,
            "usd_rate": ado_usd,
            "amount_ado": ado_tokens,
            "raw_units": ado_raw_units,
            "network": net,
            "network_title": "Mainnet" if net == "mainnet" else "Preprod",
        }

    def _format_license_checkout_payload(
        self,
        rec: Dict[str, Any],
        payouts: Optional[Dict[str, Any]] = None,
        *,
        is_sandbox: Optional[bool] = None,
        provider_id: str = "",
    ) -> Dict[str, Any]:
        batch_rows = self._license_batch_rows(rec)
        batch_total_usd = round(sum(float(r.get("price_usd") or 0.0) for r in batch_rows), 2)
        p = payouts if payouts is not None else self.db.get_designer_payouts(str(rec.get("designer_user_id") or ""), include_secrets=True)
        bolt11 = str(rec.get("payment_qr_data") or "")
        if is_sandbox is None:
            is_sandbox = not bool(str(p.get("designer_riverark_api_key") or "").strip())
        dual = compute_dual_rail_pricing(batch_total_usd)
        ado_cfg = self._ado_payment_config(batch_total_usd)

        def _safe(r: Dict[str, Any]) -> Dict[str, Any]:
            paid = r.get("payment_status") == "paid"
            dl = f"/api/licenses/{r['license_id']}/download?token={r['download_token']}" if paid else ""
            out = {k: v for k, v in r.items() if k != "download_token"}
            out["download_url"] = dl
            return out

        safe_batch = [_safe(r) for r in batch_rows]
        safe_rec = _safe(rec)
        if len(safe_batch) > 1:
            safe_rec["batch_count"] = len(safe_batch)
            safe_rec["batch_total_usd"] = batch_total_usd
        return {
            "license": safe_rec,
            "licenses": safe_batch,
            "batch_count": len(safe_batch),
            "batch_total_usd": batch_total_usd,
            "payment": {
                "bolt11": bolt11,
                "bolt11_qr": bolt11.upper(),
                "sandbox": bool(is_sandbox),
                "cash_app_url": f"https://cash.app/launch/lightning/{bolt11}" if bolt11 else "",
                "strike_url": f"https://strike.me/pay/{provider_id}" if provider_id else "",
                "lightning_url": f"lightning:{bolt11}" if bolt11 else "",
                "card_enabled": True,
                "stripe_live": bool(os.environ.get("STRIPE_SECRET_KEY", "").strip() and p.get("designer_stripe_account_id")),
                "designer_has_riverark": bool(p.get("has_riverark")),
                "designer_has_stripe": bool(p.get("has_stripe")),
                "dual_rail": dual,
                "ado": ado_cfg,
            },
        }

    def pay_license_with_card(self, license_id: str, card_method: str = "card") -> Dict[str, Any]:
        rec = self.db.get_digital_license(license_id)
        if not rec:
            raise KeyError(f"License not found: {license_id}")
        if rec["payment_status"] == "paid":
            return self._format_license_checkout_payload(rec)
        batch_rows = self._license_batch_rows(rec)
        total_usd = round(sum(float(r.get("price_usd") or 0.0) for r in batch_rows), 2)
        if total_usd < 2.0:
            raise ValueError("Card / Apple Pay requires a $2.00 minimum. Pay instantly with Bitcoin, Cash App, or ADO Token, or add more .STLs to your cart.")
        payouts = self.db.get_designer_payouts(str(rec.get("designer_user_id") or ""), include_secrets=True)
        dual = compute_dual_rail_pricing(total_usd)
        card_total = float(dual["card_total_usd"])
        app_fee = round(total_usd * STL_PLATFORM_FEE_PCT, 2)
        stripe = get_stripe_client(stripe_account_id=str(payouts.get("designer_stripe_account_id") or ""))
        desc = (
            f"Adosia .STL Cart ({len(batch_rows)} lifetime licenses)"
            if len(batch_rows) > 1
            else f"Adosia {rec['license_tier'].title()} STL License: {rec['item_name']}"
        )
        intent = stripe.create_payment_intent(
            amount_usd=card_total,
            order_id=license_id,
            description=desc,
            application_fee_usd=app_fee,
            currency=str(rec.get("currency") or "USD").lower(),
        )
        if intent.get("status") == "succeeded":
            rec = self.db.mark_digital_license_paid(
                license_id,
                payment_rail=f"stripe_{card_method}",
                stripe_payment_intent_id=str(intent.get("payment_intent_id") or ""),
            )
            self._record_license_fees_and_maybe_bill(rec, provider_ref=str(intent.get("payment_intent_id") or ""))
        payload = self._format_license_checkout_payload(rec, payouts)
        payload["stripe_intent"] = intent
        return payload

    def pay_license_with_ado(
        self,
        license_id: str,
        tx_hash: str = "",
        sandbox: bool = False,
    ) -> Dict[str, Any]:
        """Verify an on-chain Cardano ADO (Adosia Token) transfer to unlock instant .STL download."""
        rec = self.db.get_digital_license(license_id)
        if not rec:
            raise KeyError(f"License not found: {license_id}")
        if rec["payment_status"] == "paid":
            return self._format_license_checkout_payload(rec)
        batch_rows = self._license_batch_rows(rec)
        batch_ids = {str(r["license_id"]) for r in batch_rows}
        total_usd = round(sum(float(r.get("price_usd") or 0.0) for r in batch_rows), 2)
        ado_cfg = self._ado_payment_config(total_usd)
        cur_env = (os.environ.get("ADOSIA_ENV") or "development").strip().lower()
        clean_tx = str(tx_hash or "").strip().lower().removeprefix("0x")
        if ado_cfg["enabled"]:
            if not clean_tx:
                raise ValueError("Provide the Cardano transaction hash confirming your ADO transfer.")
            # Prevent reusing the same ADO tx hash across unrelated license orders
            existing = self.db.find_license_by_payment_ref(f"ado:{clean_tx}")
            if existing and str(existing.get("license_id")) not in batch_ids:
                raise ValueError("That Cardano transaction hash was already redeemed for another license.")
            verified = verify_ado_payment_tx(
                tx_hash=clean_tx,
                deposit_address=ado_cfg["deposit_address"],
                policy_id=ado_cfg["policy_id"],
                asset_name_hex=ado_cfg["asset_name_hex"],
                min_raw_units=ado_cfg["raw_units"],
                network=ado_cfg["network"],
            )
            rec = self.db.mark_digital_license_paid(
                license_id,
                payment_rail="cardano_ado",
                stripe_payment_intent_id=f"ado:{verified['tx_hash']}",
            )
            self._record_license_fees_and_maybe_bill(rec, provider_ref=f"ado:{verified['tx_hash']}")
            payload = self._format_license_checkout_payload(rec)
            payload["ado_verification"] = verified
            return payload
        if sandbox and cur_env in ("development", "staging"):
            rec = self.db.mark_digital_license_paid(
                license_id,
                payment_rail="cardano_ado_sandbox",
                stripe_payment_intent_id=f"ado_sandbox:{clean_tx or license_id}",
            )
            self._record_license_fees_and_maybe_bill(rec, provider_ref=f"ado_sandbox:{clean_tx or license_id}")
            return self._format_license_checkout_payload(rec)
        raise ValueError("ADO deposit wallet is not configured yet on this server. Set ADOSIA_ADO_DEPOSIT_ADDRESS.")

    def confirm_sandbox_license(self, license_id: str) -> Dict[str, Any]:
        rec = self.db.get_digital_license(license_id)
        if not rec:
            raise KeyError(f"License not found: {license_id}")
        payouts = self.db.get_designer_payouts(str(rec.get("designer_user_id") or ""), include_secrets=True)
        if str(payouts.get("designer_riverark_api_key") or "").strip():
            raise ValueError("Sandbox confirm is disabled when the designer has a live riverArk key.")
        rec = self.db.mark_digital_license_paid(license_id, payment_rail="riverark")
        self._record_license_fees_and_maybe_bill(rec, provider_ref=str(rec.get("invoice_ref") or license_id))
        return self._format_license_checkout_payload(rec, payouts, is_sandbox=True)

    def poll_license_status(self, license_id: str) -> Dict[str, Any]:
        rec = self.db.get_digital_license(license_id)
        if not rec:
            raise KeyError(f"License not found: {license_id}")
        payouts = self.db.get_designer_payouts(str(rec.get("designer_user_id") or ""), include_secrets=True)
        if rec["payment_status"] != "paid" and rec.get("invoice_ref"):
            client, is_sandbox = self._designer_riverark_client(payouts)
            if not is_sandbox:
                try:
                    st = client.get_invoice_status(str(rec["invoice_ref"]))
                    st_data = st.get("data") if isinstance(st.get("data"), dict) else st
                    if str(st_data.get("status") or "").lower() in ("paid", "settled", "completed"):
                        prov_id = str(st_data.get("provider_invoice_id") or rec.get("invoice_ref") or "")
                        rec = self.db.mark_digital_license_paid(
                            license_id,
                            payment_rail="riverark",
                            stripe_payment_intent_id=prov_id,
                        )
                        self._record_license_fees_and_maybe_bill(rec, provider_ref=prov_id)
                except Exception:
                    pass
        return self._format_license_checkout_payload(rec, payouts)

    # ------------------------------------------------------------------
    # Designer Platform Fee Post-Billing (Adosia / LoboLoco LLC)
    # ------------------------------------------------------------------

    def _resolve_billing_user_id(self, designer_user_id: str, designer_handle: str = "") -> str:
        """Resolve which user account owes Adosia (LoboLoco LLC) 10% platform fees.

        All designers (including RiverArk Official) pay the 10% platform fee to LoboLoco LLC.
        When a built-in RiverArk Official design has no explicit designer_user_id, map it to
        the configured RiverArk admin user (first ADOSIA_ADMIN_EMAILS account in DB) if present,
        or 'riverark_official' otherwise.
        """
        uid = str(designer_user_id or "").strip()
        if uid:
            return uid
        handle = str(designer_handle or "").strip().lower()
        if handle == "riverark official" or not handle:
            raw_admins = os.environ.get("ADOSIA_ADMIN_EMAILS", "")
            for em in [x.strip().lower() for x in raw_admins.split(",") if x.strip()]:
                u = self.db.get_user_by_email(em)
                if u and u.get("user_id"):
                    return str(u["user_id"])
            return "riverark_official"
        return ""

    def _record_license_fees_and_maybe_bill(self, rec: Dict[str, Any], provider_ref: str = "") -> None:
        """Record 10% platform fee ledger items for all licenses in a paid batch and auto-charge at $10.00 threshold."""
        rows = self._license_batch_rows(rec)
        touched_designers = set()
        for r in rows:
            if r.get("payment_status") != "paid":
                continue
            b_uid = self._resolve_billing_user_id(
                str(r.get("designer_user_id") or ""),
                str(r.get("designer_handle") or ""),
            )
            entry = self.db.record_license_platform_fee(
                r,
                fee_pct=STL_PLATFORM_FEE_PCT,
                designer_user_id_override=b_uid,
                provider_ref=provider_ref or str(r.get("stripe_payment_intent_id") or r.get("invoice_ref") or ""),
            )
            if entry and entry.get("billing_status") == "accrued" and b_uid:
                touched_designers.add(b_uid)

        for uid in touched_designers:
            try:
                unpaid = self.db.list_unpaid_fee_rows(uid)
                total_unpaid = round(sum(float(x.get("fee_usd") or 0.0) for x in unpaid), 2)
                if total_unpaid >= BILLING_THRESHOLD_USD:
                    self.charge_designer_accrued_fees(
                        uid,
                        trigger_reason="threshold",
                        min_amount_usd=BILLING_THRESHOLD_USD,
                    )
            except Exception:
                # Never break buyer download unlock if off-session card billing fails (recorded as past_due)
                pass

    def get_designer_billing_summary(self, user_id: str, include_all_for_admin: bool = False) -> Dict[str, Any]:
        info = self.db.get_designer_billing(user_id, include_all_for_admin=include_all_for_admin)
        info["billing_entity"] = BILLING_ENTITY_NAME
        info["fee_pct"] = round(STL_PLATFORM_FEE_PCT * 100.0, 2)
        info["threshold_usd"] = BILLING_THRESHOLD_USD
        info["monthly_min_usd"] = BILLING_MONTHLY_MIN_USD
        info["grace_days"] = int(BILLING_PAST_DUE_GRACE_SECONDS // 86400)
        info["stripe_live"] = bool(os.environ.get("STRIPE_SECRET_KEY", "").strip())
        info["stripe_publishable_key"] = os.environ.get("STRIPE_PUBLISHABLE_KEY", "").strip()
        return info

    def create_designer_billing_setup_intent(self, user: Dict[str, Any]) -> Dict[str, Any]:
        uid = str(user["user_id"])
        stripe = get_stripe_client(stripe_account_id="")
        b = self.db.get_designer_billing(uid)
        cus_id = str(b.get("stripe_customer_id") or "").strip()
        if not cus_id or (not isinstance(stripe, SandboxStripeClient) and cus_id.startswith("cus_sandbox_")):
            cus = stripe.create_customer(
                email=str(user.get("email") or ""),
                name=str(user.get("display_name") or user.get("default_designer_handle") or ""),
                user_id=uid,
            )
            cus_id = str(cus.get("customer_id") or "")
            if cus_id:
                self.db.set_designer_stripe_customer(uid, cus_id)
        si = stripe.create_setup_intent(customer_id=cus_id, user_id=uid)
        si["billing_entity"] = BILLING_ENTITY_NAME
        si["fee_pct"] = round(STL_PLATFORM_FEE_PCT * 100.0, 2)
        si["threshold_usd"] = BILLING_THRESHOLD_USD
        si["monthly_min_usd"] = BILLING_MONTHLY_MIN_USD
        return si

    def confirm_designer_billing_card(
        self,
        user: Dict[str, Any],
        body: Dict[str, Any],
        client_ip: str = "",
    ) -> Dict[str, Any]:
        uid = str(user["user_id"])
        if not bool(body.get("terms_accepted")):
            raise ValueError(
                f"You must authorize {BILLING_ENTITY_NAME} to bill your card on file for 10% platform fees."
            )
        stripe = get_stripe_client(stripe_account_id="")
        b = self.db.get_designer_billing(uid)
        cus_id = str(body.get("customer_id") or b.get("stripe_customer_id") or "").strip()
        if not cus_id:
            cus = stripe.create_customer(
                email=str(user.get("email") or ""),
                name=str(user.get("display_name") or ""),
                user_id=uid,
            )
            cus_id = str(cus.get("customer_id") or "")
        pm_id = str(body.get("payment_method_id") or "").strip()
        if not isinstance(stripe, SandboxStripeClient):
            if not pm_id or not pm_id.startswith("pm_"):
                raise ValueError("A verified Stripe payment method (pm_...) is required.")
            pm = stripe.get_payment_method(pm_id)
            brand = pm["brand"]
            last4 = pm["last4"]
            exp = pm["exp"]
            if pm.get("customer_id"):
                cus_id = pm["customer_id"]
        else:
            pm_id = pm_id or ("pm_sandbox_" + secrets.token_hex(8))
            brand = str(body.get("card_brand") or "visa").strip().lower()
            raw_last4 = "".join(ch for ch in str(body.get("card_last4") or "4242") if ch.isdigit())
            last4 = (raw_last4[-4:] if len(raw_last4) >= 4 else "4242")
            exp = str(body.get("card_exp") or "12/29").strip()[:7]

        saved = self.db.save_designer_billing_card(
            uid,
            customer_id=cus_id,
            payment_method_id=pm_id,
            card_brand=brand,
            card_last4=last4,
            card_exp=exp,
            terms_ip=client_ip,
        )
        # If the designer was past_due or paused and just updated their card, immediately try to settle overdue fees
        auto_invoice = None
        if saved.get("billing_status") in ("past_due", "paused") and float(saved.get("accrued_fee_usd") or 0.0) >= 0.50:
            try:
                auto_invoice = self.charge_designer_accrued_fees(uid, trigger_reason="card_updated", min_amount_usd=0.50)
            except Exception:
                pass
        return {
            "billing": self.get_designer_billing_summary(uid),
            "auto_invoice": auto_invoice,
        }

    def charge_designer_accrued_fees(
        self,
        designer_user_id: str,
        *,
        trigger_reason: str = "manual",
        min_amount_usd: float = 0.50,
    ) -> Optional[Dict[str, Any]]:
        uid = str(designer_user_id or "").strip()
        if not uid:
            return None
        b = self.db.get_designer_billing(uid)
        unpaid_rows = self.db.list_unpaid_fee_rows(uid)
        if not unpaid_rows:
            return None
        amount_usd = round(sum(float(r.get("fee_usd") or 0.0) for r in unpaid_rows), 2)
        if amount_usd < max(0.50, float(min_amount_usd)):
            return None
        if not b.get("has_card"):
            # No card on file yet -> mark invoice attempt failed so 7-day past-due grace clock starts
            inv_id = f"INV-{int(time.time())}-{secrets.token_hex(3).upper()}"
            u = self.db.get_user(uid) or {}
            handle = str(u.get("default_designer_handle") or u.get("display_name") or unpaid_rows[0].get("designer_handle") or "Designer")
            return self.db.record_billing_invoice_attempt(
                invoice_id=inv_id,
                designer_user_id=uid,
                designer_handle=handle,
                billing_entity=BILLING_ENTITY_NAME,
                amount_usd=amount_usd,
                currency=str(unpaid_rows[0].get("currency") or "USD"),
                trigger_reason=trigger_reason,
                card_summary="No card on file",
                ledger_rows=unpaid_rows,
                succeeded=False,
                failure_reason="No billing credit card on file.",
            )

        stripe = get_stripe_client(stripe_account_id="")
        inv_id = f"INV-{int(time.time())}-{secrets.token_hex(3).upper()}"
        u = self.db.get_user(uid) or {}
        handle = str(u.get("default_designer_handle") or u.get("display_name") or unpaid_rows[0].get("designer_handle") or "Designer")
        orig_refs = ",".join(
            [str(r.get("original_invoice_ref") or r.get("license_id")) for r in unpaid_rows[:12]]
        )[:450]
        desc = f"{BILLING_ENTITY_NAME} 10% .STL Platform Fees ({len(unpaid_rows)} sales) - {inv_id}"
        try:
            pi = stripe.charge_off_session(
                customer_id=str(b["stripe_customer_id"]),
                payment_method_id=str(b["payment_method_id"]),
                amount_usd=amount_usd,
                invoice_id=inv_id,
                description=desc,
                metadata={
                    "designer_user_id": uid,
                    "designer_handle": handle[:80],
                    "tx_count": str(len(unpaid_rows)),
                    "original_refs": orig_refs,
                    "trigger_reason": trigger_reason,
                },
                currency="usd",
            )
            ok = str(pi.get("status") or "").lower() == "succeeded"
            return self.db.record_billing_invoice_attempt(
                invoice_id=inv_id,
                designer_user_id=uid,
                designer_handle=handle,
                billing_entity=BILLING_ENTITY_NAME,
                amount_usd=amount_usd,
                currency="USD",
                trigger_reason=trigger_reason,
                card_summary=str(b.get("card_summary") or ""),
                ledger_rows=unpaid_rows,
                succeeded=ok,
                stripe_payment_intent_id=str(pi.get("payment_intent_id") or ""),
                failure_reason="" if ok else f"Stripe payment status: {pi.get('status')}",
            )
        except Exception as exc:
            return self.db.record_billing_invoice_attempt(
                invoice_id=inv_id,
                designer_user_id=uid,
                designer_handle=handle,
                billing_entity=BILLING_ENTITY_NAME,
                amount_usd=amount_usd,
                currency="USD",
                trigger_reason=trigger_reason,
                card_summary=str(b.get("card_summary") or ""),
                ledger_rows=unpaid_rows,
                succeeded=False,
                failure_reason=str(exc),
            )

    def run_designer_billing_sweep(self, force_monthly: bool = False) -> Dict[str, Any]:
        """Auto-pause 7-day past-due accounts and bill designers at $10 threshold or 1st-of-month ($1 min)."""
        paused_count = self.db.refresh_past_due_pauses(grace_seconds=BILLING_PAST_DUE_GRACE_SECONDS)
        is_first_of_month = time.gmtime().tm_mday == 1
        use_monthly = bool(force_monthly or is_first_of_month)
        min_amt = BILLING_MONTHLY_MIN_USD if use_monthly else BILLING_THRESHOLD_USD
        reason = "monthly" if use_monthly else "threshold"
        designer_ids = self.db.list_designer_ids_with_unpaid_fees()
        results: List[Dict[str, Any]] = []
        for uid in designer_ids:
            inv = self.charge_designer_accrued_fees(uid, trigger_reason=reason, min_amount_usd=min_amt)
            if inv:
                results.append(inv)
        return {
            "paused_count": paused_count,
            "monthly_sweep": use_monthly,
            "min_threshold_usd": min_amt,
            "invoices_attempted": len(results),
            "invoices_paid": sum(1 for r in results if r.get("status") == "paid"),
            "invoices_failed": sum(1 for r in results if r.get("status") != "paid"),
            "invoices": results,
        }


_SITEMAP_CACHE: Dict[str, Tuple[Tuple[str, int, int], bytes]] = {}
_SITEMAP_LOCK = threading.Lock()
_WALLET_B_CACHE: Dict[Tuple[str, str], Tuple[float, float]] = {}


def _safe_json_for_script(obj: Any) -> str:
    """Serialize JSON safely for inline <script> tags without breaking HTML parsing."""
    return json.dumps(obj, ensure_ascii=False, separators=(",", ":")).replace("</", "<\\/")


def render_seo_product_html(
    base_html: str,
    origin: str,
    kind: str,
    slug: str,
    item: Dict[str, Any],
    verification: Optional[Dict[str, Any]] = None,
) -> bytes:
    """Server-render SEO/AEO meta tags, Schema.org Product+FAQ JSON-LD, and initial hydration payload."""
    origin_clean = origin.rstrip("/")
    canonical = f"{origin_clean}/p/{kind}/{url_quote(slug, safe='')}"
    name = str(item.get("name") or slug).strip()
    category = str(item.get("category") or ("Design Packs" if kind == "pack" else "3D Printed Parts")).strip()
    tagline = str(item.get("tagline") or "").strip()
    desc_raw = str(item.get("description") or tagline or "").strip()

    is_pack = kind == "pack"
    is_kit = kind == "kit"
    q_obj = item.get("quote") or {}
    mat = str(q_obj.get("material") or item.get("recommended_material") or "PETG").strip()
    grams = q_obj.get("filament_grams")
    price_usd = q_obj.get("item_price_usd", q_obj.get("subtotal_usd"))
    p_usd = float(item.get("personal_download_usd") or 0.0)
    c_usd = float(item.get("commercial_license_usd") or 0.0)
    req_mats = item.get("required_materials") or []
    parts = item.get("parts") or []
    part_count = int(item.get("part_count") or len(parts) or 1)
    total_pieces = int(item.get("total_pieces") or part_count or 1)
    designer_handle = str(item.get("designer_handle") or "RiverArk Official").strip()
    ver = verification or item.get("verification") or {}
    ver_tier = str(ver.get("tier") or "CAD_CHECKED")
    ver_label = (
        "Verified (Bench Tested & Community Rated)"
        if ver_tier == "VERIFIED"
        else ("Print Tested by Bonded Maker" if ver_tier == "PRINT_TESTED" else "Watertight CAD Checked")
    )

    thumb_rel = str(item.get("thumb_url") or "").strip()
    if not thumb_rel and is_pack:
        thumbs = item.get("preview_thumbs") or []
        if thumbs:
            thumb_rel = str(thumbs[0])
    if thumb_rel.startswith("http://") or thumb_rel.startswith("https://"):
        og_image = thumb_rel
        og_img_type = "image/png" if thumb_rel.lower().endswith(".png") else "image/jpeg"
    elif thumb_rel:
        og_image = f"{origin_clean}{thumb_rel if thumb_rel.startswith('/') else '/' + thumb_rel}"
        og_img_type = "image/png" if thumb_rel.lower().endswith(".png") else "image/jpeg"
    else:
        og_image = f"{origin_clean}/assets/og-share.jpg?v=2"
        og_img_type = "image/jpeg"

    if is_pack:
        low_dl = min([x for x in (p_usd, c_usd) if x > 0] or [0.0])
        pack_cnt = len(item.get("design_keys") or [])
        pack_summary = desc_raw or f"Curated {pack_cnt}-design .STL pack in {category}."
        title_txt = f"{name} - Lifetime .STL Design Pack | Adosia Space Fab"
        meta_desc = (
            f"{pack_summary} "
            f"Instant lifetime digital .STL download from ${low_dl:.2f} USD."
        ).strip()
        og_price = f"{low_dl:.2f}" if low_dl > 0 else ""
    else:
        stl_suffix = " & Lifetime .STL" if (p_usd > 0 or c_usd > 0) else ""
        title_txt = f"{name} - 3D Printed in {mat}{stl_suffix} | Adosia Space Fab"
        spec_bits = []
        if is_kit:
            spec_bits.append(f"{total_pieces}-piece kit")
        if grams:
            spec_bits.append(f"{mat} ({grams}g)")
        if price_usd is not None:
            spec_bits.append(f"from ${float(price_usd):.2f} USD")
        spec_str = ", ".join(spec_bits)
        base_summary = desc_raw or f"Watertight {name} in {category}, 3D printed on demand by bonded makers."
        meta_desc = f"{base_summary} ({spec_str})." if spec_str else base_summary
        og_price = f"{float(price_usd):.2f}" if price_usd is not None else ""

    if len(meta_desc) > 165:
        meta_desc = meta_desc[:162].rstrip(" ,.;:") + "..."

    offers: List[Dict[str, Any]] = []
    if not is_pack and price_usd is not None:
        offers.append(
            {
                "@type": "Offer",
                "name": f"On-Demand 3D Print ({mat})",
                "price": f"{float(price_usd):.2f}",
                "priceCurrency": "USD",
                "availability": "https://schema.org/InStock",
                "itemCondition": "https://schema.org/NewCondition",
                "url": canonical,
                "seller": {"@type": "Organization", "name": "Adosia Space Fab Bonded Makers"},
            }
        )
    if p_usd > 0:
        offers.append(
            {
                "@type": "Offer",
                "name": "Lifetime Personal .STL Download (Non-Commercial)",
                "price": f"{p_usd:.2f}",
                "priceCurrency": "USD",
                "availability": "https://schema.org/InStock",
                "url": canonical,
                "seller": {"@type": "Organization", "name": designer_handle},
            }
        )
    if c_usd > 0:
        offers.append(
            {
                "@type": "Offer",
                "name": "Lifetime Commercial Maker .STL License",
                "price": f"{c_usd:.2f}",
                "priceCurrency": "USD",
                "availability": "https://schema.org/InStock",
                "url": canonical,
                "seller": {"@type": "Organization", "name": designer_handle},
            }
        )

    add_props: List[Dict[str, Any]] = [
        {"@type": "PropertyValue", "name": "Verification Level", "value": ver_label},
        {"@type": "PropertyValue", "name": "Designer", "value": designer_handle},
    ]
    if not is_pack:
        dx = item.get("size_x_mm")
        dy = item.get("size_y_mm")
        dz = item.get("size_z_mm")
        if dx and dy and dz:
            add_props.append({"@type": "PropertyValue", "name": "Dimensions (mm)", "value": f"{dx} x {dy} x {dz} mm"})
        if is_kit:
            add_props.append({"@type": "PropertyValue", "name": "Parts Included", "value": f"{part_count} STLs ({total_pieces} pieces)"})
        if req_mats:
            add_props.append({"@type": "PropertyValue", "name": "Required Materials", "value": ", ".join(req_mats)})

    product_ld: Dict[str, Any] = {
        "@type": "Product",
        "name": name,
        "description": desc_raw or meta_desc,
        "sku": f"{kind}:{slug}",
        "category": category,
        "image": [og_image],
        "url": canonical,
        "brand": {"@type": "Brand", "name": "Adosia Space Fab"},
        "additionalProperty": add_props,
    }
    if not is_pack:
        product_ld["material"] = mat
        if grams:
            product_ld["weight"] = {"@type": "QuantitativeValue", "value": float(grams), "unitCode": "GRM"}
    if len(offers) == 1:
        product_ld["offers"] = offers[0]
    elif len(offers) > 1:
        product_ld["offers"] = offers

    faq_entities: List[Dict[str, Any]] = []
    if is_pack:
        faq_entities.append(
            {
                "@type": "Question",
                "name": f"What is included in the {name} design pack?",
                "acceptedAnswer": {
                    "@type": "Answer",
                    "text": f"The {name} pack includes {len(item.get('design_keys') or [])} verified watertight .STL designs with an instant ZIP download and signed Lifetime License Certificate.",
                },
            }
        )
    else:
        mat_ans = (
            f"{name} requires {', '.join(req_mats)} for heat or outdoor durability and defaults to {mat} ({grams or 0}g)."
            if req_mats
            else f"{name} is recommended in {mat} ({grams or 0}g) and can be customized across PLA, PETG, ABS, ASA, or TPU."
        )
        faq_entities.append(
            {
                "@type": "Question",
                "name": f"What material is {name} 3D printed in?",
                "acceptedAnswer": {"@type": "Answer", "text": mat_ans},
            }
        )
        faq_entities.append(
            {
                "@type": "Question",
                "name": f"How is {name} manufactured and shipped?",
                "acceptedAnswer": {
                    "@type": "Answer",
                    "text": f"{name} is 3D printed on demand by a regionally matched, ADA-bonded maker on Adosia Space Fab and shipped directly with tracked delivery. Pay with Card / Apple Pay or riverArk (Verified Cash App & Bitcoin).",
                },
            }
        )
        if p_usd > 0 or c_usd > 0:
            dl_parts = []
            if p_usd > 0:
                dl_parts.append(f"Personal Lifetime license (${p_usd:.2f} USD)")
            if c_usd > 0:
                dl_parts.append(f"Commercial Maker Lifetime license (${c_usd:.2f} USD)")
            faq_entities.append(
                {
                    "@type": "Question",
                    "name": f"Can I buy and download the .STL files for {name}?",
                    "acceptedAnswer": {
                        "@type": "Answer",
                        "text": f"Yes. Instant ZIP downloads with a signed Lifetime License Certificate are available directly from {designer_handle}: " + " and ".join(dl_parts) + ".",
                    },
                }
            )

    graph_ld = {
        "@context": "https://schema.org",
        "@graph": [
            product_ld,
            {
                "@type": "BreadcrumbList",
                "itemListElement": [
                    {"@type": "ListItem", "position": 1, "name": "Adosia Space Fab", "item": f"{origin_clean}/"},
                    {"@type": "ListItem", "position": 2, "name": category, "item": f"{origin_clean}/?category={url_quote(category)}"},
                    {"@type": "ListItem", "position": 3, "name": name, "item": canonical},
                ],
            },
            {
                "@type": "FAQPage",
                "mainEntity": faq_entities,
            },
        ],
    }

    esc_title = html.escape(title_txt, quote=True)
    esc_desc = html.escape(meta_desc, quote=True)
    esc_name = html.escape(name, quote=True)
    esc_canon = html.escape(canonical, quote=True)
    esc_img = html.escape(og_image, quote=True)

    page = base_html.replace("__PUBLIC_ORIGIN__", origin_clean)
    page = re.sub(r"<title>.*?</title>", f"<title>{esc_title}</title>", page, count=1, flags=re.S)
    page = re.sub(
        r'<meta name="description" content="[^"]*"\s*/?>',
        f'<meta name="description" content="{esc_desc}" />',
        page,
        count=1,
    )
    page = re.sub(
        r'<link rel="canonical" href="[^"]*"\s*/?>',
        f'<link rel="canonical" href="{esc_canon}" />',
        page,
        count=1,
    )
    page = re.sub(r'<meta property="og:type" content="[^"]*"\s*/?>', '<meta property="og:type" content="product" />', page, count=1)
    page = re.sub(r'<meta property="og:title" content="[^"]*"\s*/?>', f'<meta property="og:title" content="{esc_title}" />', page, count=1)
    page = re.sub(r'<meta property="og:description" content="[^"]*"\s*/?>', f'<meta property="og:description" content="{esc_desc}" />', page, count=1)
    page = re.sub(r'<meta property="og:url" content="[^"]*"\s*/?>', f'<meta property="og:url" content="{esc_canon}" />', page, count=1)
    page = re.sub(r'<meta property="og:image" content="[^"]*"\s*/?>', f'<meta property="og:image" content="{esc_img}" />', page, count=1)
    page = re.sub(r'<meta property="og:image:secure_url" content="[^"]*"\s*/?>', f'<meta property="og:image:secure_url" content="{esc_img}" />', page, count=1)
    page = re.sub(r'<meta property="og:image:type" content="[^"]*"\s*/?>', f'<meta property="og:image:type" content="{og_img_type}" />', page, count=1)
    page = re.sub(r'<meta property="og:image:alt" content="[^"]*"\s*/?>', f'<meta property="og:image:alt" content="{esc_name} - Adosia Space Fab" />', page, count=1)
    page = re.sub(r'<meta name="twitter:url" content="[^"]*"\s*/?>', f'<meta name="twitter:url" content="{esc_canon}" />', page, count=1)
    page = re.sub(r'<meta name="twitter:title" content="[^"]*"\s*/?>', f'<meta name="twitter:title" content="{esc_title}" />', page, count=1)
    page = re.sub(r'<meta name="twitter:description" content="[^"]*"\s*/?>', f'<meta name="twitter:description" content="{esc_desc}" />', page, count=1)
    page = re.sub(r'<meta name="twitter:image" content="[^"]*"\s*/?>', f'<meta name="twitter:image" content="{esc_img}" />', page, count=1)
    page = re.sub(r'<meta name="twitter:image:alt" content="[^"]*"\s*/?>', f'<meta name="twitter:image:alt" content="{esc_name} - Adosia Space Fab" />', page, count=1)

    extra_meta = ""
    if og_price:
        extra_meta = (
            f'  <meta property="product:price:amount" content="{html.escape(og_price, quote=True)}" />\n'
            '  <meta property="product:price:currency" content="USD" />\n'
        )
    boot_payload = {
        "kind": kind,
        "slug": slug,
        "design_key": f"{kind}:{slug}",
        "item": dict(item, verification=ver),
    }
    head_inject = (
        f'{extra_meta}'
        f'  <script type="application/ld+json">{_safe_json_for_script(graph_ld)}</script>\n'
        f'  <script>window.__ADOSIA_INITIAL_PRODUCT__={_safe_json_for_script(boot_payload)};</script>\n'
        "</head>"
    )
    page = page.replace("</head>", head_inject, 1)

    # Semantic <noscript> summary for HTML-only crawlers & AEO parsers
    parts_li = ""
    if is_kit and parts:
        parts_li = "<ul>" + "".join(
            f"<li>{html.escape(str(p.get('label') or p.get('filename') or 'Part'))} (x{int(p.get('quantity') or 1)})</li>"
            for p in parts[:20]
        ) + "</ul>"
    noscript_block = (
        "<noscript><article style=\"max-width:860px;margin:24px auto;padding:20px;color:#f1f5f9;font-family:system-ui,sans-serif\">"
        f"<h1>{esc_name}</h1>"
        f"<p><strong>Category:</strong> {html.escape(category)} | <strong>Designer:</strong> {html.escape(designer_handle)} | <strong>Status:</strong> {html.escape(ver_label)}</p>"
        f"<p>{html.escape(desc_raw or meta_desc)}</p>"
        + (f"<p><strong>Starting Print Price:</strong> ${float(price_usd):.2f} USD in {html.escape(mat)} ({grams}g)</p>" if (not is_pack and price_usd is not None) else "")
        + (f"<p><strong>Personal Lifetime .STL Download:</strong> ${p_usd:.2f} USD</p>" if p_usd > 0 else "")
        + (f"<p><strong>Commercial Maker Lifetime .STL License:</strong> ${c_usd:.2f} USD</p>" if c_usd > 0 else "")
        + parts_li
        + f"<p><a href=\"{origin_clean}/\">Browse all 3D printable hardware on Adosia Space Fab</a></p>"
        "</article></noscript>"
    )
    page = page.replace("<body>", "<body>\n" + noscript_block, 1)
    return page.encode("utf-8")


def make_handler(app: SpaceFabApp):
    class Handler(BaseHTTPRequestHandler):
        def log_message(self, fmt: str, *args: Any) -> None:
            return

        def _is_secure_request(self) -> bool:
            proto = (self.headers.get("X-Forwarded-Proto") or "").strip().lower()
            return proto == "https"

        def _request_origin(self) -> str:
            scheme = "https" if self._is_secure_request() else "http"
            host_hdr = (self.headers.get("Host") or "127.0.0.1:8787").strip()
            return f"{scheme}://{host_hdr}"

        def _current_user(self) -> Optional[Dict[str, Any]]:
            cookie_hdr = self.headers.get("Cookie") or ""
            uid = app.auth.extract_session_user_id(cookie_hdr)
            if not uid:
                return None
            return app.db.get_user(uid)

        def _require_signed_in(self) -> Optional[Dict[str, Any]]:
            user = self._current_user()
            if user:
                return user
            self._send_json(
                401,
                {
                    "error": "Please sign in with Google or Email to continue.",
                    "auth_required": True,
                },
            )
            return None

        def _has_admin_token(self) -> bool:
            required = os.environ.get("ADOSIA_ADMIN_TOKEN", "").strip()
            if not required:
                return False
            hdr = (self.headers.get("X-Operator-Token") or "").strip()
            if not hdr:
                auth = (self.headers.get("Authorization") or "").strip()
                if auth.lower().startswith("bearer "):
                    hdr = auth[7:].strip()
            return bool(hdr) and hdr == required

        def _is_admin(self) -> bool:
            if self._has_admin_token():
                return True
            user = self._current_user()
            if not user:
                return False
            email = str(user.get("email") or "").strip().lower()
            raw_admins = os.environ.get("ADOSIA_ADMIN_EMAILS", "kyle@riverark.io")
            allowed = {e.strip().lower() for e in raw_admins.split(",") if e.strip()}
            return bool(email) and email in allowed

        def _require_operator(
            self,
            target_machine_id: Optional[str] = None,
            order_id: Optional[str] = None,
        ) -> bool:
            # 1. Explicit Admin / CLI daemon token always passes
            if self._has_admin_token():
                return True

            # Resolve target printer for multi-tenant ownership enforcement
            resolved_mid = (target_machine_id or "").strip().upper()
            if not resolved_mid and order_id:
                ord_row = app.db.get_order(order_id)
                if ord_row:
                    resolved_mid = str(ord_row.get("machine_id") or "").strip().upper()

            # 2. Signed-in user session check + strict multi-tenant printer ownership
            user = self._current_user()
            if user is not None:
                if "operator" not in user.get("roles", []):
                    self._send_json(
                        403,
                        {
                            "error": "Operator role required. Enable Operator access in your account menu.",
                            "role_required": "operator",
                        },
                    )
                    return False
                if resolved_mid and not app.db.printer_owned_by(resolved_mid, user["user_id"]):
                    self._send_json(
                        403,
                        {
                            "error": f"Forbidden: printer {resolved_mid} belongs to another operator account.",
                        },
                    )
                    return False
                return True

            # 3. Anonymous caller: block access to any printer owned by a registered operator
            if resolved_mid:
                target_printer = app.db.get_printer(resolved_mid)
                if target_printer and str(target_printer.get("owner_user_id") or "").strip():
                    self._send_json(
                        401,
                        {
                            "error": f"Sign in as the owner of {resolved_mid} to manage this printer.",
                            "auth_required": True,
                        },
                    )
                    return False

            # 4. In strict production auth mode, require login or admin token
            strict = bool(os.environ.get("ADOSIA_ADMIN_TOKEN", "").strip()) or (
                os.environ.get("ADOSIA_REQUIRE_AUTH", "").strip().lower() in ("1", "true", "yes")
            )
            if strict:
                self._send_json(
                    401,
                    {
                        "error": "Operator authentication required. Sign in with Google/Email or pass X-Operator-Token.",
                        "auth_required": True,
                    },
                )
                return False
            return True

        def _send_security_headers(self, extra_csp: Optional[str] = None) -> None:
            self.send_header("X-Content-Type-Options", "nosniff")
            self.send_header("X-Frame-Options", "DENY")
            self.send_header("Referrer-Policy", "strict-origin-when-cross-origin")
            self.send_header("Permissions-Policy", "geolocation=(), microphone=(), camera=()")
            if extra_csp:
                self.send_header("Content-Security-Policy", extra_csp)

        def _client_ip(self) -> str:
            xff = (self.headers.get("X-Forwarded-For") or "").strip()
            if xff:
                return xff.split(",", 1)[0].strip()
            return str(self.client_address[0] if self.client_address else "unknown")

        def _check_rate_limit(self, bucket: str, default_limit: int) -> bool:
            env_name = f"ADOSIA_RATE_LIMIT_{bucket.upper()}"
            raw_lim = os.environ.get(env_name, "").strip()
            limit = int(raw_lim) if raw_lim.isdigit() else default_limit
            ok, retry = app.rate_limiter.check(bucket, self._client_ip(), max_requests=limit, window_seconds=60)
            if not ok:
                self._send_json(
                    429,
                    {"error": f"Too many requests. Please retry in {retry} seconds."},
                    extra_headers=[("Retry-After", str(retry))],
                )
                return False
            return True

        def _check_csrf_origin(self) -> bool:
            # Defense-in-depth alongside SameSite=Lax: verify Origin matches Host on cookie-auth POSTs
            cookie_hdr = self.headers.get("Cookie") or ""
            origin_hdr = (self.headers.get("Origin") or "").strip()
            if not origin_hdr or "adosia_session=" not in cookie_hdr:
                return True
            host_hdr = (self.headers.get("Host") or "").strip().lower()
            origin_host = (urlparse(origin_hdr).netloc or "").strip().lower()
            if host_hdr and origin_host and origin_host != host_hdr:
                self._send_json(403, {"error": "Cross-origin POST blocked by CSRF protection."})
                return False
            return True

        def _send_html(self, code: int, body: str) -> None:
            raw = body.encode("utf-8")
            self.send_response(code)
            self._send_security_headers()
            self.send_header("Content-Type", "text/html; charset=utf-8")
            self.send_header("Content-Length", str(len(raw)))
            self.send_header("Cache-Control", "no-store")
            self.end_headers()
            self.wfile.write(raw)

        def _send_json(
            self,
            code: int,
            data: Dict[str, Any],
            extra_headers: Optional[List[tuple]] = None,
        ) -> None:
            raw = json.dumps(data).encode("utf-8")
            self.send_response(code)
            self._send_security_headers()
            self.send_header("Content-Type", "application/json; charset=utf-8")
            self.send_header("Content-Length", str(len(raw)))
            self.send_header("Cache-Control", "no-store")
            for k, v in (extra_headers or []):
                self.send_header(k, v)
            self.end_headers()
            self.wfile.write(raw)

        def _send_redirect(
            self,
            location: str,
            extra_headers: Optional[List[tuple]] = None,
        ) -> None:
            self.send_response(302)
            self._send_security_headers()
            self.send_header("Location", location)
            self.send_header("Cache-Control", "no-store")
            for k, v in (extra_headers or []):
                self.send_header(k, v)
            self.end_headers()

        def _read_body(self, max_bytes: int) -> bytes:
            raw_len = (self.headers.get("Content-Length") or "0").strip()
            try:
                length = int(raw_len)
            except ValueError as exc:
                raise ValueError("Invalid Content-Length header.") from exc
            if length < 0:
                raise ValueError("Invalid negative Content-Length.")
            if length > max_bytes:
                raise PayloadTooLargeError(
                    f"Request body ({length} bytes) exceeds maximum allowed size ({max_bytes} bytes)."
                )
            return self.rfile.read(length) if length > 0 else b""

        def _read_json(self, max_bytes: int = MAX_JSON_BYTES) -> Dict[str, Any]:
            raw = self._read_body(max_bytes)
            return json.loads(raw.decode("utf-8")) if raw else {}

        def _proxy_koios(self, method: str, subpath: str, query_str: str = "") -> None:
            """Same-origin proxy to decentralized Koios REST API (avoids browser CORS blocks)."""
            import urllib.error as _uerr
            import urllib.request as _ureq

            clean_sub = "/" + subpath.lstrip("/")
            if ".." in clean_sub or len(clean_sub) > 200:
                self._send_json(400, {"error": "Invalid Koios path."})
                return
            net = (os.environ.get("CARDANO_NETWORK") or "preprod").strip().lower()
            base = (os.environ.get("KOIOS_URL") or "").strip().rstrip("/") or (
                "https://api.koios.rest/api/v1"
                if net == "mainnet"
                else "https://preprod.koios.rest/api/v1"
            )
            url = base + clean_sub + (f"?{query_str}" if query_str else "")
            body = self._read_body(2 * 1024 * 1024) if method == "POST" else None
            hdrs = {
                "Accept": self.headers.get("Accept") or "application/json",
                "User-Agent": "Adosia-SpaceFab/1.0",
            }
            if method == "POST":
                hdrs["Content-Type"] = self.headers.get("Content-Type") or "application/json"
            koios_key = (os.environ.get("KOIOS_API_KEY") or "").strip()
            if koios_key:
                hdrs["Authorization"] = f"Bearer {koios_key}"
            req = _ureq.Request(url, data=body, method=method, headers=hdrs)
            try:
                with _ureq.urlopen(req, timeout=25) as resp:
                    resp_bytes = resp.read()
                    resp_code = resp.status
                    resp_ctype = resp.headers.get("Content-Type") or "application/json"
            except _uerr.HTTPError as e:
                resp_bytes = e.read()
                resp_code = e.code
                resp_ctype = e.headers.get("Content-Type") or "application/json"
            self.send_response(resp_code)
            self._send_security_headers()
            self.send_header("Content-Type", resp_ctype)
            self.send_header("Content-Length", str(len(resp_bytes)))
            self.end_headers()
            if not getattr(self, "_is_head_request", False):
                self.wfile.write(resp_bytes)

        def _serve_static(self, rel_path: str) -> None:
            clean = rel_path.lstrip("/") or "index.html"
            target = (STATIC_DIR / clean).resolve()
            if not str(target).startswith(str(STATIC_DIR.resolve())) or not target.is_file():
                self.send_error(HTTPStatus.NOT_FOUND)
                return
            data = target.read_bytes()
            if clean == "index.html":
                origin = self._request_origin().rstrip("/")
                data = data.replace(b"__PUBLIC_ORIGIN__", origin.encode("utf-8"))
            suf = target.suffix.lower()
            if suf == ".ico":
                ctype = "image/x-icon"
            elif suf == ".html":
                ctype = "text/html; charset=utf-8"
            elif suf in (".js", ".mjs"):
                ctype = "application/javascript; charset=utf-8"
            elif suf == ".wasm":
                ctype = "application/wasm"
            elif suf in (".jpg", ".jpeg"):
                ctype = "image/jpeg"
            elif suf == ".txt":
                ctype = "text/plain; charset=utf-8"
            else:
                ctype = mimetypes.guess_type(target.name)[0] or "application/octet-stream"
            self.send_response(HTTPStatus.OK)
            if suf in (".png", ".jpg", ".jpeg", ".webp", ".ico"):
                self.send_header("X-Content-Type-Options", "nosniff")
                self.send_header("Cross-Origin-Resource-Policy", "cross-origin")
                self.send_header("Access-Control-Allow-Origin", "*")
            else:
                self._send_security_headers()
            if clean.startswith("vendor/"):
                self.send_header("Cache-Control", "public, max-age=31536000, immutable")
            self.send_header("Content-Type", ctype)
            self.send_header("Content-Length", str(len(data)))
            self.end_headers()
            if not getattr(self, "_is_head_request", False):
                self.wfile.write(data)

        def do_HEAD(self) -> None:
            self._is_head_request = True
            try:
                self.do_GET()
            finally:
                self._is_head_request = False

        def do_GET(self) -> None:
            parsed = urlparse(self.path)
            path = parsed.path
            qs = parse_qs(parsed.query)

            try:
                if path == "/api/auth/me":
                    user = self._current_user()
                    cur_env = (os.environ.get("ADOSIA_ENV") or "development").strip().lower()
                    dev_auth_ok = (cur_env not in ("staging", "production")) and (
                        (not app.auth.google_live)
                        or (os.environ.get("ADOSIA_ALLOW_DEV_AUTH", "").strip().lower() in ("1", "true", "yes"))
                    )
                    self._send_json(
                        200,
                        {
                            "authenticated": user is not None,
                            "user": user,
                            "is_admin": self._is_admin(),
                            "env": cur_env,
                            "providers": {
                                "google_live": app.auth.google_live,
                                "smtp_live": app.auth.smtp_live,
                                "dev_auth_enabled": dev_auth_ok,
                            },
                            "require_auth": (
                                os.environ.get("ADOSIA_REQUIRE_AUTH", "").strip().lower()
                                in ("1", "true", "yes")
                            ),
                        },
                    )
                    return

                if path == "/api/auth/google":
                    if not app.auth.google_live:
                        self._send_json(
                            400,
                            {
                                "error": "Google OAuth credentials are not configured yet (set GOOGLE_CLIENT_ID and GOOGLE_CLIENT_SECRET). Use Dev Google Sign-In or Email Magic Link in local mode.",
                                "google_live": False,
                            },
                        )
                        return
                    role = (qs.get("role") or ["buyer"])[0].strip().lower()
                    if role not in ("buyer", "designer", "operator"):
                        role = "buyer"
                    redirect_uri = f"{self._request_origin()}/api/auth/google/callback"
                    auth_url, state_cookie = app.auth.build_google_auth_url(
                        redirect_uri=redirect_uri,
                        intended_role=role,
                    )
                    self._send_redirect(auth_url, extra_headers=[("Set-Cookie", state_cookie)])
                    return

                if path == "/api/auth/google/callback":
                    code = (qs.get("code") or [""])[0].strip()
                    state_param = (qs.get("state") or [""])[0].strip()
                    err_param = (qs.get("error") or [""])[0].strip()
                    if err_param:
                        self._send_redirect(f"/?auth_error={err_param}")
                        return
                    redirect_uri = f"{self._request_origin()}/api/auth/google/callback"
                    profile, role = app.auth.verify_google_callback(
                        code=code,
                        state_param=state_param,
                        cookie_header=self.headers.get("Cookie") or "",
                        redirect_uri=redirect_uri,
                    )
                    grant = [role] if role in ("designer", "operator") else []
                    user = app.db.upsert_user_by_email(
                        email=str(profile.get("email") or ""),
                        display_name=str(profile.get("name") or ""),
                        avatar_url=str(profile.get("picture") or ""),
                        auth_provider="google",
                        grant_roles=grant,
                    )
                    sess_cookie = app.auth.make_session_cookie(
                        user["user_id"], secure=self._is_secure_request()
                    )
                    clear_state = f"{OAUTH_STATE_COOKIE_NAME}=; Path=/; Max-Age=0; HttpOnly; SameSite=Lax"
                    dest = "/?tab=designer" if role == "designer" else ("/?tab=orders" if role == "operator" else "/")
                    self._send_redirect(
                        dest,
                        extra_headers=[("Set-Cookie", sess_cookie), ("Set-Cookie", clear_state)],
                    )
                    return

                if path == "/api/auth/magic-verify":
                    raw_tok = (qs.get("token") or [""])[0].strip()
                    if not raw_tok:
                        self._send_json(400, {"error": "Missing sign-in token."})
                        return
                    try:
                        res = app.db.consume_magic_link(app.auth.hash_magic_token(raw_tok))
                    except ValueError as exc:
                        self._send_json(400, {"error": str(exc)})
                        return
                    user = res["user"]
                    role = res["intended_role"]
                    sess_cookie = app.auth.make_session_cookie(
                        user["user_id"], secure=self._is_secure_request()
                    )
                    wants_json = (
                        (qs.get("json") or [""])[0] == "1"
                        or "application/json" in (self.headers.get("Accept") or "").lower()
                    )
                    if wants_json:
                        self._send_json(
                            200,
                            {"authenticated": True, "user": user, "intended_role": role},
                            extra_headers=[("Set-Cookie", sess_cookie)],
                        )
                    else:
                        dest = "/?tab=designer" if role == "designer" else ("/?tab=orders" if role == "operator" else "/")
                        self._send_redirect(dest, extra_headers=[("Set-Cookie", sess_cookie)])
                    return

                if path == "/api/my-orders":
                    user = self._require_signed_in()
                    if not user:
                        return
                    orders = app.db.list_orders_for_buyer(user["user_id"])
                    for o in orders:
                        o["tracking_url"] = carrier_tracking_url(o.get("carrier", ""), o.get("tracking_number", ""))
                    self._send_json(200, {"orders": orders, "user": user})
                    return

                if path == "/api/health" or path == "/api/config":
                    detected = detect_installed_slicer()
                    printers_now = app.db.list_printers()
                    self._send_json(
                        200,
                        {
                            "ok": True,
                            "env": (os.environ.get("ADOSIA_ENV") or "development").strip().lower(),
                            "oracle_vkey": app.oracle.vkey_hex,
                            "ada_usd": app.ada_usd,
                            "models_dir": str(app.models_dir),
                            "operator_auth_enabled": bool(os.environ.get("ADOSIA_ADMIN_TOKEN", "").strip()),
                            "require_auth": os.environ.get("ADOSIA_REQUIRE_AUTH", "").strip().lower() in ("1", "true", "yes"),
                            "require_onchain_bond": os.environ.get("ADOSIA_REQUIRE_ONCHAIN_BOND", "").strip().lower() in ("1", "true", "yes"),
                            "block_private_net": os.environ.get("ADOSIA_BLOCK_PRIVATE_NET", "").strip().lower() in ("1", "true", "yes"),
                            "google_oauth_live": app.auth.google_live,
                            "smtp_live": app.auth.smtp_live,
                            "stripe_live": bool(os.environ.get("STRIPE_SECRET_KEY", "").strip()),
                            "cardano_provider": (os.environ.get("CARDANO_PROVIDER") or "koios").strip().lower(),
                            "cardano_network": (os.environ.get("CARDANO_NETWORK") or "preprod").strip().lower(),
                            "active_printers": sum(1 for p in printers_now if p.get("status") == "Active"),
                            "onchain_verified_printers": sum(1 for p in printers_now if p.get("onchain_verified")),
                            "slicer_engine": detected["engine"] if detected else "analytical",
                            "delivery_tax": app._delivery_tax_config(),
                            "materials": MATERIALS,
                            "colors": FILAMENT_COLORS,
                            "layer_heights": LAYER_HEIGHTS,
                        },
                    )
                    return

                if path == "/api/catalog/search-index":
                    q_text = (qs.get("q") or [""])[0]
                    category = (qs.get("category") or [""])[0]
                    item_type = (qs.get("type") or ["all"])[0]
                    limit = int((qs.get("limit") or ["40"])[0])
                    idx_res = app.catalog.search_index(
                        q=q_text,
                        category=category,
                        item_type=item_type,
                        limit=limit,
                    )
                    self._send_json(200, idx_res)
                    return

                if path == "/api/catalog":
                    q_text = (qs.get("q") or [""])[0]
                    category = (qs.get("category") or [""])[0]
                    item_type = (qs.get("type") or ["all"])[0]
                    material = (qs.get("material") or ["PLA"])[0]
                    layer_height = (qs.get("layer_height") or ["0.20"])[0]
                    infill_pct = int((qs.get("infill_pct") or ["20"])[0])
                    supports = (qs.get("supports") or ["0"])[0].lower() in ("1", "true", "yes")
                    quantity = int((qs.get("quantity") or ["1"])[0])
                    shipping_method = (qs.get("shipping_method") or ["usps_ground"])[0]
                    sort_by = (qs.get("sort") or ["featured"])[0]
                    max_price_raw = (qs.get("max_price") or [""])[0].strip()
                    max_hours_raw = (qs.get("max_hours") or [""])[0].strip()
                    max_price = float(max_price_raw) if max_price_raw else None
                    max_hours = float(max_hours_raw) if max_hours_raw else None
                    page = int((qs.get("page") or ["1"])[0])
                    page_size = int((qs.get("page_size") or ["0"])[0])
                    verification_filter = (qs.get("verification") or ["all"])[0]
                    cat_res = app.catalog.search_catalog(
                        q=q_text,
                        category=category,
                        item_type=item_type,
                        material=material,
                        layer_height=layer_height,
                        infill_pct=infill_pct,
                        supports=supports,
                        quantity=quantity,
                        shipping_method=shipping_method,
                        max_price=max_price,
                        max_hours=max_hours,
                        sort_by=sort_by,
                        page=page,
                        page_size=page_size,
                        verifications=app.db.get_all_design_verifications(),
                        verification_filter=verification_filter,
                    )
                    if q_text.strip() and int(cat_res.get("total_count", len(cat_res.get("items") or []))) == 0:
                        try:
                            app.db.record_zero_search(q_text)
                        except Exception:
                            pass
                    self._send_json(200, cat_res)
                    return

                if path == "/api/admin/zero-searches":
                    if not self._require_operator():
                        return
                    lim = int((qs.get("limit") or ["200"])[0])
                    fmt = (qs.get("format") or ["json"])[0].strip().lower()
                    rows = app.db.list_zero_searches(limit=lim)
                    if fmt == "csv":
                        lines = ["query,count"] + [
                            f'"{str(r["query"]).replace(chr(34), chr(34)*2)}",{int(r["count"])}'
                            for r in rows
                        ]
                        csv_bytes = ("\n".join(lines) + "\n").encode("utf-8")
                        self.send_response(200)
                        self._send_security_headers()
                        self.send_header("Content-Type", "text/csv; charset=utf-8")
                        self.send_header("Content-Disposition", 'attachment; filename="zero-searches.csv"')
                        self.send_header("Content-Length", str(len(csv_bytes)))
                        self.end_headers()
                        self.wfile.write(csv_bytes)
                        return
                    self._send_json(200, {"zero_searches": rows, "count": len(rows)})
                    return

                if path == "/api/designs/reviews":
                    dkey = (qs.get("design_key") or [""])[0].strip()
                    if not dkey:
                        raise ValueError("design_key query parameter is required.")
                    self._send_json(200, app.db.get_design_reviews(dkey))
                    return

                m_thumb = re.match(r"^/api/thumbs/([^/]+)$", path)
                if m_thumb:
                    t_path = app.catalog.get_thumb_path(m_thumb.group(1))
                    data = t_path.read_bytes()
                    ctype = mimetypes.guess_type(t_path.name)[0] or "image/png"
                    self.send_response(200)
                    self._send_security_headers(extra_csp="default-src 'none'; sandbox")
                    self.send_header("Content-Type", ctype)
                    self.send_header("Content-Length", str(len(data)))
                    self.send_header("Cache-Control", "public, max-age=86400")
                    self.end_headers()
                    self.wfile.write(data)
                    return

                m_icon = re.match(r"^/api/icons/([^/]+)$", path)
                if m_icon:
                    i_path = app.catalog.get_icon_path(m_icon.group(1))
                    data = i_path.read_bytes()
                    ctype = mimetypes.guess_type(i_path.name)[0] or "image/png"
                    self.send_response(200)
                    self._send_security_headers(extra_csp="default-src 'none'; sandbox")
                    self.send_header("Content-Type", ctype)
                    self.send_header("Content-Length", str(len(data)))
                    self.send_header("Cache-Control", "public, max-age=86400")
                    self.end_headers()
                    self.wfile.write(data)
                    return

                m_ev = re.match(r"^/api/evidence/([a-zA-Z0-9._-]+)$", path)
                if m_ev:
                    ev_dir = (app.data_dir / "evidence").resolve()
                    ev_path = (ev_dir / m_ev.group(1)).resolve()
                    if not str(ev_path).startswith(str(ev_dir)) or not ev_path.is_file():
                        self.send_error(HTTPStatus.NOT_FOUND)
                        return
                    data = ev_path.read_bytes()
                    ctype = mimetypes.guess_type(ev_path.name)[0] or "image/jpeg"
                    self.send_response(200)
                    self._send_security_headers(extra_csp="default-src 'none'; sandbox")
                    self.send_header("Content-Type", ctype)
                    self.send_header("Content-Length", str(len(data)))
                    self.send_header("Cache-Control", "public, max-age=86400")
                    self.end_headers()
                    self.wfile.write(data)
                    return

                if path == "/api/bounty-pool":
                    user = self._current_user()
                    uid = user["user_id"] if user else ""
                    pol = app.test_print_policy()
                    is_adm = self._is_admin()
                    summary = app.db.get_bounty_pool_summary(
                        uid,
                        include_admin=is_adm,
                        daily_max_designs=pol["daily_max_designs"],
                        daily_max_ada=pol["daily_max_ada"],
                        trusted_shipments_min=pol["trusted_shipments_min"],
                    )
                    summary["pool_script_address"] = (os.environ.get("ADOSIA_BOUNTY_POOL_ADDRESS") or "").strip()
                    summary["oracle_vkey"] = app.oracle.vkey_hex
                    summary["is_admin"] = is_adm
                    summary["anti_abuse_policy"] = pol
                    self._send_json(200, summary)
                    return

                if path.startswith("/api/koios/"):
                    self._proxy_koios("GET", path[len("/api/koios"):], parsed.query)
                    return

                if path == "/api/cardano/blueprint":
                    net = (os.environ.get("CARDANO_NETWORK") or "preprod").strip().lower()
                    if net not in ("preprod", "mainnet"):
                        net = "preprod"
                    koios_url = f"{self._request_origin().rstrip('/')}/api/koios"
                    explorer_prefix = (
                        "https://cardanoscan.io/transaction/"
                        if net == "mainnet"
                        else "https://preprod.cardanoscan.io/transaction/"
                    )
                    bp_dirs = [
                        app.data_dir / "blueprints",
                        Path(__file__).resolve().parents[2] / "printer-bond",
                        Path(__file__).resolve().parent / "blueprints",
                    ]
                    manifest: Dict[str, Any] = {}
                    bond_cbor = ""
                    for d in bp_dirs:
                        mf = d / "deployment.json"
                        bp = d / "plutus.deployed.json"
                        if mf.is_file() and bp.is_file():
                            manifest = json.loads(mf.read_text(encoding="utf-8"))
                            bp_json = json.loads(bp.read_text(encoding="utf-8"))
                            for v in bp_json.get("validators", []):
                                if str(v.get("title") or "").startswith("printer_bond.printer_bond."):
                                    bond_cbor = str(v.get("compiledCode") or "")
                                    break
                            if bond_cbor:
                                break
                    is_test_seed = bool(manifest.get("is_test_seed", False))
                    if net == "mainnet" and is_test_seed:
                        self._send_json(
                            503,
                            {
                                "ready": False,
                                "error": "Refusing to serve test-seed blueprint on Mainnet. Run printer-bond/scripts/deploy_blueprint.py with your private server oracle_vkey and place deployment.json + plutus.deployed.json in data/blueprints/.",
                            },
                        )
                        return
                    manifest_params = manifest.get("params") or {}
                    raw_stake_param = (
                        os.environ.get("ADOSIA_PROTOCOL_STAKE_KEY_HASH")
                        or os.environ.get("ADOSIA_PROTOCOL_STAKE_ADDRESS")
                        or manifest_params.get("protocol_stake_key_hash")
                        or manifest_params.get("protocol_stake_address")
                        or ""
                    ).strip()
                    protocol_stake_key_hash = ""
                    if raw_stake_param:
                        try:
                            protocol_stake_key_hash = extract_stake_key_hash(raw_stake_param)
                        except Exception:
                            protocol_stake_key_hash = ""
                    policy_id_val = str(manifest.get("policy_id") or "")
                    default_bond_addr = (
                        manifest.get("mainnet_address")
                        if net == "mainnet"
                        else manifest.get("preprod_address")
                    ) or ""
                    if policy_id_val and protocol_stake_key_hash:
                        try:
                            default_bond_addr = derive_base_script_address(
                                policy_id_val, protocol_stake_key_hash, mainnet=(net == "mainnet")
                            )
                        except Exception:
                            pass
                    bond_addr = (os.environ.get("ADOSIA_BOND_SCRIPT_ADDRESS") or default_bond_addr).strip()
                    bounty_addr = (os.environ.get("ADOSIA_BOUNTY_POOL_ADDRESS") or bond_addr).strip()
                    self._send_json(
                        200,
                        {
                            "network": "Mainnet" if net == "mainnet" else "Preprod",
                            "network_lower": net,
                            "provider": "koios",
                            "koios_url": koios_url,
                            "explorer_tx_prefix": explorer_prefix,
                            "plutus_version": "PlutusV3",
                            "policy_id": policy_id_val,
                            "bond_script_address": bond_addr,
                            "bounty_pool_address": bounty_addr,
                            "bond_validator_cbor": bond_cbor,
                            "protocol_stake_key_hash": protocol_stake_key_hash,
                            "staking_mode": "protocol_delegated" if protocol_stake_key_hash else "enterprise_unstaked",
                            "min_bond_lovelace": int(manifest_params.get("min_bond_lovelace") or 200_000_000),
                            "cooldown_ms": int(manifest_params.get("cooldown_ms") or 604_800_000),
                            "oracle_vkey": str(manifest_params.get("oracle_vkey") or app.oracle.vkey_hex),
                            "ready": bool(bond_cbor and bond_addr),
                        },
                    )
                    return

                if path == "/robots.txt":
                    origin = self._request_origin().rstrip("/")
                    txt = (
                        "User-agent: *\n"
                        "Allow: /\n"
                        f"Sitemap: {origin}/sitemap.xml\n"
                    ).encode("utf-8")
                    self.send_response(200)
                    self._send_security_headers()
                    self.send_header("Content-Type", "text/plain; charset=utf-8")
                    self.send_header("Content-Length", str(len(txt)))
                    self.end_headers()
                    if not getattr(self, "_is_head_request", False):
                        self.wfile.write(txt)
                    return

                if path == "/llms.txt":
                    origin = self._request_origin().rstrip("/")
                    probe = app.catalog.search_catalog(page=1, page_size=1)
                    packs = app.db.list_design_packs()
                    raw_cats = probe.get("categories") or []
                    cats = [
                        str(c.get("name") if isinstance(c, dict) else c)
                        for c in raw_cats[:40]
                        if (c.get("name") if isinstance(c, dict) else c)
                    ]
                    md = (
                        "# Adosia Space Fab - Agent-Discoverable 3D Manufacturing & STL License Catalog\n\n"
                        f"> On-demand 3D printed hardware, multi-part kits, and lifetime .STL design packs ({probe.get('catalog_total_count', 0)} catalog items + {len(packs)} curated design packs).\n\n"
                        "## Agent Discovery APIs (No Auth Required for Read/Search)\n"
                        f"- Search & Filter Catalog JSON: `{origin}/api/agent/catalog?q=<query>&category=<cat>&type=all|kit|single|pack&material=PETG|PLA|ABS|ASA|TPU&downloadable=0|1&max_price=<usd>&page=1&page_size=25`\n"
                        f"- Curated Design Packs JSON: `{origin}/api/design-packs`\n"
                        f"- Live Pricing & Material Catalog API: `{origin}/api/catalog?q=<query>&page=1&page_size=24`\n"
                        f"- Canonical Product Pages (Schema.org Product + FAQPage JSON-LD): `{origin}/p/kit/<kit_id>`, `{origin}/p/single/<model_id>`, `{origin}/p/pack/<pack_id>`\n"
                        f"- Full XML Sitemap: `{origin}/sitemap.xml`\n"
                        f"- Agent Manifest: `{origin}/.well-known/ai-plugin.json`\n\n"
                        "## Ordering & Licensing Endpoints\n"
                        f"- Quote Multi-Item Print Cart: `POST {origin}/api/cart/quote`\n"
                        f"- Create Physical Print Order (Card / Apple Pay or riverArk Verified Cash App & Bitcoin): `POST {origin}/api/orders`\n"
                        f"- Purchase Lifetime Digital .STL License (Personal Non-Commercial or Commercial Maker): `POST {origin}/api/licenses/checkout` with `{{\"design_key\": \"kit:...\" | \"single:...\" | \"pack:...\", \"license_tier\": \"personal\" | \"commercial\"}}`\n\n"
                        "## Verification Levels\n"
                        "- Silver Check (CAD_CHECKED): Automated watertight geometry & printability audit passed.\n"
                        "- Green Check (PRINT_TESTED): Physically test-printed and photo-verified by a bonded maker.\n"
                        "- Gold Check (VERIFIED): Bench-tested plus 3+ verified buyer deliveries averaging 4.0+ stars.\n\n"
                        "## Top Categories\n"
                        + "\n".join(f"- {c}" for c in cats)
                        + "\n"
                    ).encode("utf-8")
                    self.send_response(200)
                    self._send_security_headers()
                    self.send_header("Content-Type", "text/markdown; charset=utf-8")
                    self.send_header("Access-Control-Allow-Origin", "*")
                    self.send_header("Content-Length", str(len(md)))
                    self.end_headers()
                    if not getattr(self, "_is_head_request", False):
                        self.wfile.write(md)
                    return

                if path == "/.well-known/ai-plugin.json":
                    origin = self._request_origin().rstrip("/")
                    self._send_json(
                        200,
                        {
                            "schema_version": "v1",
                            "name_for_human": "Adosia Space Fab",
                            "name_for_model": "adosia_space_fab",
                            "description_for_human": "Search thousands of watertight 3D printable hardware parts, multi-part kits, and lifetime .STL design packs.",
                            "description_for_model": "Search and quote on-demand 3D printed parts, multi-part kits, and purchasable lifetime personal/commercial .STL downloads and design packs. Use GET /api/agent/catalog with query parameters q, category, type (all|kit|single|pack), material, downloadable (1 for STL licenses), and max_price.",
                            "auth": {"type": "none"},
                            "api": {
                                "type": "rest",
                                "catalog_endpoint": f"{origin}/api/agent/catalog",
                                "design_packs_endpoint": f"{origin}/api/design-packs",
                                "license_checkout_endpoint": f"{origin}/api/licenses/checkout",
                                "llms_txt": f"{origin}/llms.txt",
                                "sitemap_xml": f"{origin}/sitemap.xml",
                            },
                            "logo_url": f"{origin}/assets/icon-192.png",
                            "legal_info_url": f"{origin}/",
                        },
                        extra_headers=[("Access-Control-Allow-Origin", "*")],
                    )
                    return

                if path == "/sitemap.xml":
                    origin = self._request_origin().rstrip("/")
                    kits_all = app.catalog.list_kits()
                    models_all = app.catalog.list_models()
                    packs_all = app.db.list_design_packs()
                    cache_sig = (origin, len(kits_all) + len(models_all), len(packs_all))
                    with _SITEMAP_LOCK:
                        cached = _SITEMAP_CACHE.get(origin)
                    if cached and cached[0] == cache_sig:
                        xml = cached[1]
                    else:
                        lines = [
                            '<?xml version="1.0" encoding="UTF-8"?>',
                            '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
                            f'  <url><loc>{html.escape(origin)}/</loc><priority>1.0</priority></url>',
                            f'  <url><loc>{html.escape(origin)}/llms.txt</loc><priority>0.6</priority></url>',
                            f'  <url><loc>{html.escape(origin)}/api/agent/catalog</loc><priority>0.6</priority></url>',
                            f'  <url><loc>{html.escape(origin)}/api/design-packs</loc><priority>0.6</priority></url>',
                        ]
                        for pk in packs_all:
                            pid = url_quote(str(pk.get("pack_id") or ""), safe="")
                            if pid:
                                lines.append(f'  <url><loc>{html.escape(origin)}/p/pack/{pid}</loc><priority>0.85</priority></url>')
                        for kt in kits_all:
                            kid = url_quote(str(kt.get("kit_id") or ""), safe="")
                            if kid:
                                lines.append(f'  <url><loc>{html.escape(origin)}/p/kit/{kid}</loc><priority>0.85</priority></url>')
                        for md in models_all:
                            mid = url_quote(str(md.get("model_id") or ""), safe="")
                            if mid:
                                lines.append(f'  <url><loc>{html.escape(origin)}/p/single/{mid}</loc><priority>0.75</priority></url>')
                        lines.append("</urlset>\n")
                        xml = "\n".join(lines).encode("utf-8")
                        with _SITEMAP_LOCK:
                            _SITEMAP_CACHE[origin] = (cache_sig, xml)
                    self.send_response(200)
                    self._send_security_headers()
                    self.send_header("Content-Type", "application/xml; charset=utf-8")
                    self.send_header("Content-Length", str(len(xml)))
                    self.end_headers()
                    if not getattr(self, "_is_head_request", False):
                        self.wfile.write(xml)
                    return

                if path.startswith("/api/item/"):
                    parts_seg = [p for p in path.split("/") if p]
                    if len(parts_seg) == 4 and parts_seg[2] in ("kit", "single", "pack"):
                        kind = parts_seg[2]
                        slug = url_unquote(parts_seg[3])
                        req_mat = (qs.get("material") or [""])[0].strip().upper()
                        req_lh = (qs.get("layer_height") or ["0.20"])[0].strip() or "0.20"
                        try:
                            req_infill = max(5, min(100, int((qs.get("infill_pct") or ["20"])[0] or "20")))
                        except ValueError:
                            req_infill = 20
                        req_supports = (qs.get("supports") or ["0"])[0].strip().lower() in ("1", "true", "yes")
                        try:
                            req_qty = max(1, min(100, int((qs.get("quantity") or ["1"])[0] or "1")))
                        except ValueError:
                            req_qty = 1
                        req_ship = (qs.get("shipping_method") or ["usps_ground"])[0].strip() or "usps_ground"
                        req_cmode = (qs.get("color_mode") or ["single"])[0].strip().lower()
                        if req_cmode not in ("single", "split_parts", "layer_swap", "ams_inlay"):
                            req_cmode = "single"
                        mc_extra = round(
                            (4.0 if req_cmode == "ams_inlay" else (2.0 if req_cmode in ("split_parts", "layer_swap") else 0.0)) * req_qty,
                            2,
                        )
                        try:
                            if kind == "kit":
                                base_item = app.catalog.get_kit(slug)
                                rec_mat = req_mat or str(base_item.get("recommended_material") or "PETG")
                                item = app.catalog.get_kit(
                                    slug,
                                    material=rec_mat,
                                    layer_height=req_lh,
                                    infill_pct=req_infill,
                                    supports=req_supports,
                                    quantity=req_qty,
                                    shipping_method=req_ship,
                                )
                                if mc_extra > 0 and isinstance(item.get("quote"), dict):
                                    item["quote"]["multi_color_usd"] = mc_extra
                                    item["quote"]["item_price_usd"] = round(float(item["quote"].get("item_price_usd") or item["quote"]["subtotal_usd"]) + mc_extra, 2)
                                    item["quote"]["subtotal_usd"] = round(float(item["quote"]["subtotal_usd"]) + mc_extra, 2)
                                    item["quote"]["total_usd"] = round(float(item["quote"]["total_usd"]) + mc_extra, 2)
                                ver = app.db.get_design_reviews(f"kit:{item['kit_id']}")["verification"]
                                item["verification"] = ver
                                self._send_json(200, {"kind": "kit", "slug": item["kit_id"], "item": item}, extra_headers=[("Access-Control-Allow-Origin", "*")])
                                return
                            if kind == "single":
                                base_item = app.catalog.get_single_item(slug)
                                rec_mat = req_mat or str(base_item.get("recommended_material") or "PETG")
                                item = app.catalog.get_single_item(
                                    slug,
                                    material=rec_mat,
                                    layer_height=req_lh,
                                    infill_pct=req_infill,
                                    supports=req_supports,
                                    quantity=req_qty,
                                    shipping_method=req_ship,
                                )
                                if mc_extra > 0 and isinstance(item.get("quote"), dict):
                                    item["quote"]["multi_color_usd"] = mc_extra
                                    item["quote"]["item_price_usd"] = round(float(item["quote"].get("item_price_usd") or item["quote"]["subtotal_usd"]) + mc_extra, 2)
                                    item["quote"]["subtotal_usd"] = round(float(item["quote"]["subtotal_usd"]) + mc_extra, 2)
                                    item["quote"]["total_usd"] = round(float(item["quote"]["total_usd"]) + mc_extra, 2)
                                ver = app.db.get_design_reviews(f"single:{item['model_id']}")["verification"]
                                item["verification"] = ver
                                self._send_json(200, {"kind": "single", "slug": item["model_id"], "item": item}, extra_headers=[("Access-Control-Allow-Origin", "*")])
                                return
                            pk = app.db.get_design_pack(slug)
                            if not pk:
                                raise FileNotFoundError(f"Pack not found: {slug}")
                            self._send_json(200, {"kind": "pack", "slug": pk["pack_id"], "item": pk}, extra_headers=[("Access-Control-Allow-Origin", "*")])
                            return
                        except FileNotFoundError:
                            self._send_json(404, {"error": "Product not found"})
                            return

                if path.startswith("/p/"):
                    parts_seg = [p for p in path.split("/") if p]
                    if len(parts_seg) == 3 and parts_seg[1] in ("kit", "single", "pack"):
                        kind = parts_seg[1]
                        slug = url_unquote(parts_seg[2])
                        origin = self._request_origin().rstrip("/")
                        try:
                            ver = None
                            if kind == "kit":
                                item = app.catalog.get_kit(slug)
                                rec_mat = str(item.get("recommended_material") or "PETG")
                                if rec_mat != (item.get("quote") or {}).get("material"):
                                    item = app.catalog.get_kit(slug, material=rec_mat)
                                slug = str(item.get("kit_id") or slug)
                                ver = app.db.get_design_reviews(f"kit:{slug}")["verification"]
                            elif kind == "single":
                                item = app.catalog.get_single_item(slug)
                                rec_mat = str(item.get("recommended_material") or "PETG")
                                if rec_mat != (item.get("quote") or {}).get("material"):
                                    item = app.catalog.get_single_item(slug, material=rec_mat)
                                slug = str(item.get("model_id") or slug)
                                ver = app.db.get_design_reviews(f"single:{slug}")["verification"]
                            else:
                                pk = app.db.get_design_pack(slug)
                                if not pk:
                                    raise FileNotFoundError(f"Pack not found: {slug}")
                                thumbs = []
                                names = []
                                for dk in (pk.get("design_keys") or [])[:4]:
                                    try:
                                        sub_it = app.catalog.resolve_design_for_license(str(dk))
                                        names.append(str(sub_it.get("name") or dk))
                                        if sub_it.get("thumb_url"):
                                            thumbs.append(str(sub_it["thumb_url"]))
                                    except Exception:
                                        names.append(str(dk))
                                item = dict(pk, preview_thumbs=thumbs, design_names=names, design_count=len(pk.get("design_keys") or []))
                                slug = str(pk["pack_id"])
                            base_html = (STATIC_DIR / "index.html").read_text(encoding="utf-8")
                            page_bytes = render_seo_product_html(base_html, origin, kind, slug, item, verification=ver)
                            self.send_response(HTTPStatus.OK)
                            self._send_security_headers()
                            self.send_header("Content-Type", "text/html; charset=utf-8")
                            self.send_header("Content-Length", str(len(page_bytes)))
                            self.end_headers()
                            if not getattr(self, "_is_head_request", False):
                                self.wfile.write(page_bytes)
                            return
                        except FileNotFoundError:
                            self.send_error(HTTPStatus.NOT_FOUND)
                            return

                if path == "/api/design-packs":
                    packs = app.db.list_design_packs()
                    enriched_packs = []
                    for pk in packs:
                        thumbs = []
                        names = []
                        for dk in (pk.get("design_keys") or [])[:4]:
                            try:
                                it = app.catalog.resolve_design_for_license(str(dk))
                                names.append(str(it.get("name") or dk))
                                if it.get("thumb_url"):
                                    thumbs.append(str(it["thumb_url"]))
                            except Exception:
                                names.append(str(dk))
                        pk_copy = dict(pk)
                        pk_copy["design_names"] = names
                        pk_copy["design_count"] = len(pk.get("design_keys") or [])
                        pk_copy["preview_thumbs"] = thumbs
                        enriched_packs.append(pk_copy)
                    self._send_json(
                        200,
                        {"packs": enriched_packs, "count": len(enriched_packs)},
                        extra_headers=[("Access-Control-Allow-Origin", "*")],
                    )
                    return

                if path == "/api/agent/catalog":
                    origin = self._request_origin().rstrip("/")
                    q_text = (qs.get("q") or [""])[0].strip()
                    cat_filter = (qs.get("category") or [""])[0].strip()
                    item_type = (qs.get("type") or ["all"])[0].strip().lower()
                    material = (qs.get("material") or ["PETG"])[0].strip().upper()
                    dl_only = (qs.get("downloadable") or ["0"])[0].strip().lower() in ("1", "true", "yes")
                    max_price_raw = (qs.get("max_price") or [""])[0].strip()
                    max_price = float(max_price_raw) if max_price_raw else None
                    page = max(1, int((qs.get("page") or ["1"])[0] or "1"))
                    page_size = max(1, min(100, int((qs.get("page_size") or ["25"])[0] or "25")))

                    results: List[Dict[str, Any]] = []
                    # Include curated Design Packs when type is all or pack
                    if item_type in ("all", "pack"):
                        for pk in app.db.list_design_packs():
                            hay = f"{pk['name']} {pk.get('description','')} {pk.get('category','')} {pk.get('designer_handle','')}".lower()
                            if q_text and q_text.lower() not in hay:
                                continue
                            if cat_filter and cat_filter.lower() != str(pk.get("category") or "").lower():
                                continue
                            p_usd = float(pk.get("personal_download_usd") or 0.0)
                            c_usd = float(pk.get("commercial_license_usd") or 0.0)
                            if max_price is not None and min([x for x in (p_usd, c_usd) if x > 0] or [999999.0]) > max_price:
                                continue
                            pack_url = f"{origin}/p/pack/{url_quote(str(pk['pack_id']), safe='')}"
                            results.append(
                                {
                                    "design_key": f"pack:{pk['pack_id']}",
                                    "item_type": "pack",
                                    "name": pk["name"],
                                    "category": pk.get("category") or "Design Packs",
                                    "description": pk.get("description") or "",
                                    "url": pack_url,
                                    "included_design_keys": pk.get("design_keys") or [],
                                    "designer": {"handle": pk.get("designer_handle") or "Community Designer", "royalty_free_with_riverark": False},
                                    "digital_license": {
                                        "available": True,
                                        "personal_lifetime_usd": p_usd,
                                        "commercial_lifetime_usd": c_usd,
                                        "url": pack_url,
                                        "checkout_endpoint": f"{origin}/api/licenses/checkout",
                                    },
                                }
                            )

                    total_matching = len(results)
                    if item_type != "pack":
                        cat_res = app.catalog.search_catalog(
                            q=q_text,
                            category=cat_filter,
                            item_type=item_type if item_type in ("kit", "single") else "all",
                            material=material,
                            max_price=max_price,
                            page=page,
                            page_size=page_size,
                        )
                        total_matching = int(cat_res.get("total_count") or cat_res.get("filtered_total_count") or cat_res.get("total") or 0) + len(results)
                        for it in cat_res.get("items") or []:
                            p_usd = float(it.get("personal_download_usd") or 0.0)
                            c_usd = float(it.get("commercial_license_usd") or 0.0)
                            if dl_only and p_usd <= 0.0 and c_usd <= 0.0:
                                continue
                            is_kit_it = it.get("item_type") == "kit"
                            slug_val = str(it["kit_id"] if is_kit_it else it["model_id"])
                            dkey = f"kit:{slug_val}" if is_kit_it else f"single:{slug_val}"
                            item_url = f"{origin}/p/{'kit' if is_kit_it else 'single'}/{url_quote(slug_val, safe='')}"
                            q_obj = it.get("quote") or {}
                            ver = it.get("verification") or {}
                            tier_raw = str(ver.get("tier") or "CAD_CHECKED")
                            badge = "gold" if tier_raw == "VERIFIED" else ("green" if tier_raw == "PRINT_TESTED" else "silver")
                            d_handle = str(it.get("designer_handle") or "RiverArk Official")
                            results.append(
                                {
                                    "design_key": dkey,
                                    "item_type": it.get("item_type") or "single",
                                    "name": it.get("name") or "",
                                    "category": it.get("category") or "",
                                    "tagline": it.get("tagline") or "",
                                    "description": it.get("description") or "",
                                    "tags": it.get("tags") or [],
                                    "url": item_url,
                                    "verification": {"tier": tier_raw, "badge": badge},
                                    "designer": {
                                        "handle": d_handle,
                                        "royalty_free_with_riverark": "riverark" in d_handle.lower(),
                                    },
                                    "physical_print": {
                                        "price_usd": q_obj.get("item_price_usd", q_obj.get("subtotal_usd")),
                                        "material": q_obj.get("material", material),
                                        "required_materials": it.get("required_materials") or [],
                                        "grams": q_obj.get("filament_grams"),
                                        "dimensions_mm": [it.get("size_x_mm"), it.get("size_y_mm"), it.get("size_z_mm")],
                                        "url": item_url,
                                    },
                                    "digital_license": {
                                        "available": bool(p_usd > 0.0 or c_usd > 0.0),
                                        "personal_lifetime_usd": p_usd,
                                        "commercial_lifetime_usd": c_usd,
                                        "url": item_url,
                                        "checkout_endpoint": f"{origin}/api/licenses/checkout",
                                    },
                                }
                            )
                    self._send_json(
                        200,
                        {
                            "ok": True,
                            "provider": "Adosia Space Fab",
                            "llms_txt": f"{origin}/llms.txt",
                            "page": page,
                            "page_size": page_size,
                            "total_matching": total_matching,
                            "items": results,
                        },
                        extra_headers=[("Access-Control-Allow-Origin", "*")],
                    )
                    return

                if path == "/api/designer/payouts":
                    user = self._require_signed_in()
                    if not user:
                        return
                    self._send_json(
                        200,
                        {
                            "payouts": app.db.get_designer_payouts(user["user_id"], include_secrets=False),
                            "billing": app.get_designer_billing_summary(
                                user["user_id"], include_all_for_admin=self._is_admin()
                            ),
                        },
                    )
                    return

                if path == "/api/designer/billing":
                    user = self._require_signed_in()
                    if not user:
                        return
                    self._send_json(
                        200,
                        {
                            "billing": app.get_designer_billing_summary(
                                user["user_id"], include_all_for_admin=self._is_admin()
                            )
                        },
                    )
                    return

                if path == "/api/my-licenses":
                    user = self._require_signed_in()
                    if not user:
                        return
                    rows = app.db.list_buyer_licenses(user["user_id"])
                    out_rows = []
                    for r in rows:
                        item_r = {k: v for k, v in r.items() if k != "download_token"}
                        item_r["download_url"] = f"/api/licenses/{r['license_id']}/download?token={r['download_token']}"
                        out_rows.append(item_r)
                    self._send_json(200, {"licenses": out_rows})
                    return

                m_lic_st = re.match(r"^/api/licenses/([^/]+)/status$", path)
                if m_lic_st:
                    self._send_json(200, app.poll_license_status(m_lic_st.group(1)))
                    return

                m_lic_dl = re.match(r"^/api/licenses/([^/]+)/download$", path)
                if m_lic_dl:
                    lic_id = m_lic_dl.group(1)
                    rec = app.db.get_digital_license(lic_id)
                    if not rec or rec.get("payment_status") != "paid":
                        self._send_json(402, {"error": "Paid lifetime license required before downloading."})
                        return
                    tok = (qs.get("token") or [""])[0].strip()
                    user = self._current_user()
                    owns_lic = bool(user and rec.get("buyer_user_id") and user["user_id"] == rec["buyer_user_id"])
                    token_ok = bool(tok and rec.get("download_token") and secrets.compare_digest(tok, str(rec["download_token"])))
                    if not (owns_lic or token_ok or self._is_admin()):
                        self._send_json(403, {"error": "Invalid or missing license download token."})
                        return
                    dkey = str(rec["design_key"])
                    if dkey.startswith("pack:"):
                        pack_rec = app.db.get_design_pack(dkey[5:].strip())
                        if not pack_rec:
                            self._send_json(404, {"error": "Design pack no longer exists."})
                            return
                        zip_name, zip_bytes = app.catalog.build_pack_download_zip(pack_rec, rec)
                    else:
                        zip_name, zip_bytes = app.catalog.build_license_download_zip(dkey, rec)
                    app.db.increment_license_download(lic_id)
                    self.send_response(200)
                    self._send_security_headers()
                    self.send_header("Content-Type", "application/zip")
                    self.send_header("Content-Disposition", f'attachment; filename="{zip_name}"')
                    self.send_header("Content-Length", str(len(zip_bytes)))
                    self.send_header("Cache-Control", "no-store")
                    self.end_headers()
                    self.wfile.write(zip_bytes)
                    return

                if path == "/api/designer/earnings":
                    user = self._current_user()
                    earnings = app.db.list_designer_earnings()
                    atts = app.db.list_attestations()
                    lic_sales = app.db.list_designer_license_sales(user["user_id"] if user and not self._is_admin() else "")
                    safe_sales = [{k: v for k, v in s.items() if k != "download_token"} for s in lic_sales]
                    billing = (
                        app.get_designer_billing_summary(user["user_id"], include_all_for_admin=self._is_admin())
                        if user
                        else None
                    )
                    self._send_json(
                        200,
                        {
                            "earnings": earnings,
                            "total_cardano_txs": len(atts),
                            "total_royalties_ada": round(sum(e["total_royalty_ada"] for e in earnings), 2),
                            "license_sales": safe_sales,
                            "total_license_sales_count": len(safe_sales),
                            "total_license_sales_usd": round(sum(float(s.get("price_usd") or 0.0) for s in safe_sales), 2),
                            "billing": billing,
                        },
                    )
                    return

                m_kit_part = re.match(r"^/api/kits/([^/]+)/parts/([^/]+)$", path)
                if m_kit_part:
                    stl_path = app.catalog.get_kit_part_path(m_kit_part.group(1), m_kit_part.group(2))
                    data = stl_path.read_bytes()
                    self.send_response(200)
                    self.send_header("Content-Type", "model/stl")
                    self.send_header("Content-Length", str(len(data)))
                    self.end_headers()
                    self.wfile.write(data)
                    return

                if path == "/api/models":
                    material = (qs.get("material") or ["PLA"])[0]
                    layer_height = (qs.get("layer_height") or ["0.20"])[0]
                    infill_pct = int((qs.get("infill_pct") or ["20"])[0])
                    supports = (qs.get("supports") or ["0"])[0].lower() in ("1", "true", "yes")
                    quantity = int((qs.get("quantity") or ["1"])[0])
                    shipping_method = (qs.get("shipping_method") or ["usps_ground"])[0]
                    self._send_json(
                        200,
                        {
                            "models": app.catalog.list_models(
                                material=material,
                                layer_height=layer_height,
                                infill_pct=infill_pct,
                                supports=supports,
                                quantity=quantity,
                                shipping_method=shipping_method,
                            )
                        },
                    )
                    return

                m_stl = re.match(r"^/api/models/([^/]+)/stl$", path)
                if m_stl:
                    stl_path = app.catalog.get_model_path(m_stl.group(1))
                    data = stl_path.read_bytes()
                    self.send_response(200)
                    self.send_header("Content-Type", "model/stl")
                    self.send_header("Content-Length", str(len(data)))
                    self.end_headers()
                    self.wfile.write(data)
                    return

                if path == "/api/operator/account":
                    if not self._require_operator():
                        return
                    user = self._current_user()
                    if not user:
                        self._send_json(401, {"error": "Sign in to view your operator account."})
                        return
                    acct = app.db.get_operator_account(user["user_id"])
                    # Keep Wallet B live-synced from Cardano (30s TTL cache) so makers never see stale ADA balances
                    wb_addr = str(acct.get("royalty_wallet_address") or acct.get("cardano_address") or "").strip()
                    if wb_addr.startswith("addr1") or wb_addr.startswith("addr_test1"):
                        net = (os.environ.get("CARDANO_NETWORK") or "preprod").strip().lower()
                        if net not in ("preprod", "mainnet"):
                            net = "preprod"
                        cache_key = (net, wb_addr)
                        now_ts = time.time()
                        cached = _WALLET_B_CACHE.get(cache_key)
                        live_ada: Optional[float] = None
                        if cached and (now_ts - cached[0]) < 30.0:
                            live_ada = cached[1]
                        else:
                            try:
                                live_ada = fetch_address_ada_balance(wb_addr, network=net)
                                _WALLET_B_CACHE[cache_key] = (now_ts, live_ada)
                            except Exception:
                                live_ada = None
                        if live_ada is not None and (
                            abs(float(acct.get("royalty_wallet_ada") or 0.0) - live_ada) >= 0.01
                            or not str(acct.get("royalty_wallet_address") or "").strip()
                        ):
                            acct = app.db.upsert_operator_bond(
                                user["user_id"],
                                {
                                    "royalty_wallet_address": wb_addr,
                                    "royalty_wallet_ada": live_ada,
                                },
                            )
                    self._send_json(
                        200,
                        {
                            "account": acct,
                            "ada_usd": app.ada_usd,
                            "oracle_vkey": app.oracle.vkey_hex,
                            "is_admin": self._is_admin(),
                        },
                    )
                    return

                if path == "/api/printers":
                    scope = (qs.get("scope") or ["all"])[0].strip().lower()
                    user = self._current_user()
                    cur_env = (os.environ.get("ADOSIA_ENV") or "development").strip().lower()
                    allow_demo = cur_env not in ("staging", "production")
                    if scope == "mine" and user:
                        printers_list = app.db.list_printers_for_operator(
                            user["user_id"], include_shared_demo=allow_demo
                        )
                    else:
                        printers_list = app.db.list_printers()
                    self._send_json(
                        200,
                        {
                            "printers": printers_list,
                            "ada_usd": app.ada_usd,
                            "oracle_vkey": app.oracle.vkey_hex,
                        },
                    )
                    return

                if path == "/api/orders/pool":
                    pool_orders = app.db.list_open_pool_orders()
                    self._send_json(200, {"orders": pool_orders, "count": len(pool_orders)})
                    return

                if path == "/api/orders":
                    mid = (qs.get("machine_id") or [None])[0]
                    if not self._require_operator(target_machine_id=mid):
                        return
                    scope = (qs.get("scope") or ["all"])[0].strip().lower()
                    user = self._current_user()
                    cur_env = (os.environ.get("ADOSIA_ENV") or "development").strip().lower()
                    allow_demo = cur_env not in ("staging", "production")
                    if scope == "mine" and user and not mid:
                        orders = app.db.list_orders_for_operator(user["user_id"], include_shared_demo=allow_demo)
                    elif user and not self._has_admin_token() and not mid:
                        orders = app.db.list_orders_for_operator(user["user_id"], include_shared_demo=allow_demo)
                    else:
                        orders = app.db.list_orders(machine_id=mid)
                    for o in orders:
                        o["tracking_url"] = carrier_tracking_url(o.get("carrier", ""), o.get("tracking_number", ""))
                    self._send_json(200, {"orders": orders})
                    return

                m_track = re.match(r"^/track/([^/]+)$", path)
                if m_track:
                    order = app.db.get_order(m_track.group(1))
                    if not order:
                        self._send_html(404, "<h1>Order not found</h1>")
                        return
                    printer = app.db.get_printer(order["machine_id"]) or {}
                    self._send_html(200, render_buyer_tracking_html(order, printer))
                    return

                m_slip = re.match(r"^/api/orders/([^/]+)/packing-slip$", path)
                if m_slip:
                    if not self._require_operator(order_id=m_slip.group(1)):
                        return
                    order = app.db.get_order(m_slip.group(1))
                    if not order:
                        self._send_html(404, "<h1>Order not found</h1>")
                        return
                    host_hdr = self.headers.get("Host") or "127.0.0.1:8787"
                    scheme = "https" if self._is_secure_request() else "http"
                    track_url = f"{scheme}://{host_hdr}/track/{order['order_id']}"
                    self._send_html(200, render_packing_slip_html(order, track_url))
                    return

                m_label = re.match(r"^/api/orders/([^/]+)/shipping-label$", path)
                if m_label:
                    if not self._require_operator(order_id=m_label.group(1)):
                        return
                    order = app.db.get_order(m_label.group(1))
                    if not order:
                        self._send_html(404, "<h1>Order not found</h1>")
                        return
                    printer = app.db.get_printer(order["machine_id"]) or {}
                    host_hdr = self.headers.get("Host") or "127.0.0.1:8787"
                    scheme = "https" if self._is_secure_request() else "http"
                    track_url = f"{scheme}://{host_hdr}/track/{order['order_id']}"
                    self._send_html(200, render_shipping_label_html(order, printer, track_url))
                    return

                m_bundle = re.match(r"^/api/orders/([^/]+)/stl-bundle$", path)
                if m_bundle:
                    oid = m_bundle.group(1)
                    if not self._require_operator(order_id=oid):
                        return
                    zip_bytes = app.build_order_stl_bundle_zip(oid)
                    self.send_response(200)
                    self._send_security_headers()
                    self.send_header("Content-Type", "application/zip")
                    self.send_header("Content-Disposition", f'attachment; filename="{oid}-stl-bundle.zip"')
                    self.send_header("Content-Length", str(len(zip_bytes)))
                    self.end_headers()
                    self.wfile.write(zip_bytes)
                    return

                m_status = re.match(r"^/api/orders/([^/]+)/status$", path)
                if m_status:
                    self._send_json(200, app.poll_order_status(m_status.group(1)))
                    return

                if path == "/api/attestations":
                    mid = (qs.get("machine_id") or [None])[0]
                    self._send_json(
                        200,
                        {
                            "oracle_vkey": app.oracle.vkey_hex,
                            "attestations": app.db.list_attestations(machine_id=mid),
                        },
                    )
                    return

                self._serve_static(path)
            except (FileNotFoundError, KeyError) as exc:
                self._send_json(404, {"error": str(exc)})
            except (RiverArkAPIError, StripeConnectError) as exc:
                self._send_json(502, {"error": str(exc), "provider_status": exc.status})
            except Exception as exc:
                self._send_json(500, {"error": str(exc)})

        def do_POST(self) -> None:
            parsed = urlparse(self.path)
            path = parsed.path
            qs = parse_qs(parsed.query)

            try:
                if not self._check_csrf_origin():
                    return
                if path.startswith("/api/auth/"):
                    if not self._check_rate_limit("auth", 30):
                        return
                elif not self._check_rate_limit("write", 180):
                    return

                if path.startswith("/api/koios/"):
                    self._proxy_koios("POST", path[len("/api/koios"):], parsed.query)
                    return

                # Unified Auth routes (Google OAuth / Dev Google / Magic Links / Role Upgrade / CIP-30 Wallet Binding)
                if path == "/api/auth/magic-link":
                    body = self._read_json()
                    email = str(body.get("email") or "").strip().lower()
                    display_name = str(body.get("display_name") or "").strip()
                    intended_role = str(body.get("intended_role") or "buyer").strip().lower()
                    cur_env = (os.environ.get("ADOSIA_ENV") or "development").strip().lower()
                    if cur_env in ("staging", "production") and not app.auth.smtp_live:
                        self._send_json(
                            503,
                            {
                                "error": "Email sign-in requires SMTP configuration (ADOSIA_SMTP_HOST / USER / PASS) on staging and production.",
                                "smtp_live": False,
                            },
                        )
                        return
                    raw_tok, tok_hash = app.auth.generate_magic_token()
                    app.db.create_magic_link(
                        token_hash=tok_hash,
                        email=email,
                        display_name=display_name,
                        intended_role=intended_role,
                    )
                    verify_url = f"{self._request_origin()}/api/auth/magic-verify?token={raw_tok}"
                    sent = False
                    if app.auth.smtp_live:
                        sent = app.auth.send_magic_email(email, verify_url)
                    self._send_json(
                        200,
                        {
                            "sent_via_email": sent,
                            "email": email,
                            "intended_role": intended_role,
                            "expires_in_seconds": 900,
                            "dev_verify_url": "" if (sent or cur_env in ("staging", "production")) else verify_url,
                        },
                    )
                    return

                if path == "/api/auth/dev-google":
                    cur_env = (os.environ.get("ADOSIA_ENV") or "development").strip().lower()
                    allow_dev = (cur_env not in ("staging", "production")) and (
                        (not app.auth.google_live)
                        or (os.environ.get("ADOSIA_ALLOW_DEV_AUTH", "").strip().lower() in ("1", "true", "yes"))
                    )
                    if not allow_dev:
                        self._send_json(403, {"error": "Dev Google sign-in is disabled on staging/production. Configure GOOGLE_CLIENT_ID and GOOGLE_CLIENT_SECRET for real Google OAuth."})
                        return
                    body = self._read_json()
                    email = str(body.get("email") or "").strip().lower()
                    display_name = str(body.get("display_name") or "").strip()
                    intended_role = str(body.get("intended_role") or "buyer").strip().lower()
                    grant = [intended_role] if intended_role in ("designer", "operator") else []
                    user = app.db.upsert_user_by_email(
                        email=email,
                        display_name=display_name,
                        auth_provider="google_dev",
                        grant_roles=grant,
                    )
                    sess_cookie = app.auth.make_session_cookie(
                        user["user_id"], secure=self._is_secure_request()
                    )
                    self._send_json(
                        200,
                        {"authenticated": True, "user": user},
                        extra_headers=[("Set-Cookie", sess_cookie)],
                    )
                    return

                if path == "/api/auth/logout":
                    self._send_json(
                        200,
                        {"ok": True, "authenticated": False},
                        extra_headers=[("Set-Cookie", app.auth.clear_session_cookie())],
                    )
                    return

                if path == "/api/auth/enable-role":
                    user = self._require_signed_in()
                    if not user:
                        return
                    body = self._read_json()
                    role = str(body.get("role") or "").strip().lower()
                    updated = app.db.grant_user_role(user["user_id"], role)
                    self._send_json(200, {"user": updated})
                    return

                if path == "/api/auth/wallet-challenge":
                    user = self._require_signed_in()
                    if not user:
                        return
                    self._send_json(200, app.auth.create_wallet_challenge(user["user_id"]))
                    return

                if path == "/api/auth/wallet-link":
                    user = self._require_signed_in()
                    if not user:
                        return
                    body = self._read_json()
                    ctok = str(body.get("challenge_token") or "").strip()
                    if ctok:
                        verified = app.auth.verify_token(ctok)
                        if not verified or verified.get("uid") != user["user_id"]:
                            self._send_json(400, {"error": "Invalid or expired wallet challenge token."})
                            return
                    updated = app.db.link_user_cardano_wallet(
                        user_id=user["user_id"],
                        cardano_address=str(body.get("cardano_address") or ""),
                        operator_pkh=str(body.get("operator_pkh") or ""),
                        default_designer_handle=body.get("default_designer_handle"),
                        grant_operator=bool(body.get("grant_operator", True)),
                    )
                    self._send_json(200, {"user": updated})
                    return

                # Public buyer routes (cart quote, checkout, Visa/Stripe card pay, invoice renewal)
                if path == "/api/cart/quote":
                    body = self._read_json()
                    self._send_json(200, app.quote_cart(body))
                    return

                if path == "/api/orders":
                    body = self._read_json()
                    user = self._current_user()
                    if user:
                        body["buyer_user_id"] = user["user_id"]
                        if not str(body.get("buyer_name") or "").strip():
                            body["buyer_name"] = user.get("display_name") or "Community Buyer"
                    self._send_json(201, app.create_order_and_invoice(body))
                    return

                m_card = re.match(r"^/api/orders/([^/]+)/pay-card$", path)
                if m_card:
                    body = self._read_json()
                    self._send_json(
                        200,
                        app.pay_order_with_card(
                            m_card.group(1),
                            card_method=str(body.get("card_method") or "visa"),
                        ),
                    )
                    return

                m_renew = re.match(r"^/api/orders/([^/]+)/renew$", path)
                if m_renew:
                    self._send_json(200, app.renew_order_invoice(m_renew.group(1)))
                    return

                m_sim = re.match(r"^/api/orders/([^/]+)/simulate-pay$", path)
                if m_sim:
                    self._send_json(200, app.simulate_sandbox_payment(m_sim.group(1)))
                    return

                # Designer Studio routes (watertight pre-flight + single/kit publishing)
                if path == "/api/designer/preflight":
                    ctype = (self.headers.get("Content-Type") or "").lower()
                    if "application/json" in ctype:
                        body = self._read_json(max_bytes=MAX_STL_BYTES)
                        raw = base64.b64decode(str(body.get("stl_base64") or ""))
                        fname = str(body.get("filename") or "design.stl")
                    else:
                        fname = (qs.get("filename") or [self.headers.get("X-Filename") or "design.stl"])[0]
                        raw = self._read_body(MAX_STL_BYTES)
                    self._send_json(200, validate_stl_preflight(raw, fname))
                    return

                if path == "/api/icons/upload":
                    ctype = (self.headers.get("Content-Type") or "").lower()
                    if "application/json" in ctype:
                        body = self._read_json(max_bytes=MAX_ICON_BYTES * 2)
                        raw = base64.b64decode(str(body.get("icon_base64") or ""))
                        fname = str(body.get("filename") or "badge.png")
                    else:
                        fname = (qs.get("filename") or [self.headers.get("X-Filename") or "badge.png"])[0]
                        raw = self._read_body(MAX_ICON_BYTES)
                    saved = app.catalog.save_badge_icon(fname, raw)
                    user = self._current_user()
                    if user:
                        app.db.update_user_badge_icon(user["user_id"], saved["icon_url"])
                    self._send_json(201, saved)
                    return

                if path == "/api/designer/publish":
                    body = self._read_json()
                    user = self._current_user()
                    strict_auth = os.environ.get("ADOSIA_REQUIRE_AUTH", "").strip().lower() in ("1", "true", "yes")
                    if strict_auth and not user:
                        self._send_json(
                            401,
                            {"error": "Sign in with Google or Email to publish designs.", "auth_required": True},
                        )
                        return
                    if user:
                        binfo = app.db.get_designer_billing(user["user_id"])
                        if not binfo.get("can_publish"):
                            msg = (
                                f"Your designer listings are paused due to an overdue platform fee balance owed to {BILLING_ENTITY_NAME}. Update your billing card in Payouts & Billing to resume publishing."
                                if binfo.get("billing_status") == "paused"
                                else f"A billing credit card on file is required before publishing designs on Adosia ({BILLING_ENTITY_NAME} 10% platform fee post-billing). Add your card under Payouts & Billing."
                            )
                            self._send_json(
                                402,
                                {"error": msg, "billing_card_required": True, "billing_status": binfo.get("billing_status")},
                            )
                            return
                        if "designer" not in user.get("roles", []):
                            user = app.db.grant_user_role(user["user_id"], "designer")
                        if not str(body.get("designer_handle") or "").strip() and user.get("default_designer_handle"):
                            body["designer_handle"] = user["default_designer_handle"]
                        if not str(body.get("designer_address") or "").strip() and user.get("cardano_address"):
                            body["designer_address"] = user["cardano_address"]
                        if not str(body.get("designer_icon_url") or "").strip() and user.get("badge_icon_url"):
                            body["designer_icon_url"] = user["badge_icon_url"]
                    pub_type = str(body.get("publish_type") or "single").lower()
                    # Only authenticated RiverArk admins may mint Official catalog items ($0 RA fee waiver)
                    allow_ra_official = bool(body.get("is_ra_official", False)) and self._has_admin_token()
                    tags = body.get("tags")
                    if isinstance(tags, str):
                        tags = [t.strip() for t in tags.split(",") if t.strip()]
                    if pub_type == "kit":
                        raw_parts = body.get("parts") or []
                        decoded_parts = []
                        for p in raw_parts:
                            decoded_parts.append(
                                {
                                    "name": p.get("name") or "",
                                    "filename": p.get("filename") or "part.stl",
                                    "quantity": int(p.get("quantity") or 1),
                                    "role": p.get("role") or "",
                                    "stl_bytes": base64.b64decode(str(p.get("stl_base64") or "")),
                                }
                            )
                        item = app.catalog.publish_kit(
                            name=str(body.get("name") or ""),
                            parts=decoded_parts,
                            category=str(body.get("category") or "Doomsday & Off-Grid"),
                            tagline=str(body.get("tagline") or ""),
                            description=str(body.get("description") or ""),
                            assembly_notes=str(body.get("assembly_notes") or ""),
                            recommended_material=str(body.get("recommended_material") or "PETG"),
                            difficulty=str(body.get("difficulty") or "Easy"),
                            tags=tags or [],
                            designer_handle=str(body.get("designer_handle") or "Community Designer"),
                            designer_address=str(body.get("designer_address") or ""),
                            royalty_ada=float(body.get("royalty_ada") or 0.0),
                            is_ra_official=allow_ra_official,
                            license_name=str(body.get("license") or "MIT Open Hardware"),
                            designer_icon_url=str(body.get("designer_icon_url") or ""),
                            designer_user_id=str(user["user_id"]) if user else "",
                            personal_download_usd=float(body.get("personal_download_usd") or 0.0),
                            commercial_license_usd=float(body.get("commercial_license_usd") or 0.0),
                        )
                    else:
                        stl_bytes = base64.b64decode(str(body.get("stl_base64") or ""))
                        item = app.catalog.publish_single_design(
                            name=str(body.get("name") or ""),
                            filename=str(body.get("filename") or "design.stl"),
                            stl_bytes=stl_bytes,
                            category=str(body.get("category") or "Field Tools"),
                            tagline=str(body.get("tagline") or ""),
                            description=str(body.get("description") or ""),
                            recommended_material=str(body.get("recommended_material") or "PETG"),
                            tags=tags or [],
                            designer_handle=str(body.get("designer_handle") or "Community Designer"),
                            designer_address=str(body.get("designer_address") or ""),
                            royalty_ada=float(body.get("royalty_ada") or 0.0),
                            is_ra_official=allow_ra_official,
                            license_name=str(body.get("license") or "MIT Open Hardware"),
                            designer_icon_url=str(body.get("designer_icon_url") or ""),
                            designer_user_id=str(user["user_id"]) if user else "",
                            personal_download_usd=float(body.get("personal_download_usd") or 0.0),
                            commercial_license_usd=float(body.get("commercial_license_usd") or 0.0),
                        )
                    self._send_json(201, {"item": item})
                    return

                # Operator / Admin routes (protected when ADOSIA_ADMIN_TOKEN is configured)
                if path == "/api/design-packs":
                    user = self._require_signed_in()
                    if not user:
                        return
                    binfo = app.db.get_designer_billing(user["user_id"])
                    if not binfo.get("can_publish"):
                        self._send_json(
                            402,
                            {
                                "error": f"Add an active billing credit card in Payouts & Billing before creating Design Packs ({BILLING_ENTITY_NAME} 10% platform fee billing).",
                                "billing_card_required": True,
                                "billing_status": binfo.get("billing_status"),
                            },
                        )
                        return
                    body = self._read_json()
                    pack = app.db.create_design_pack(
                        {
                            "name": body.get("name"),
                            "description": body.get("description") or "",
                            "category": body.get("category") or "Design Packs",
                            "designer_user_id": user["user_id"],
                            "designer_handle": str(body.get("designer_handle") or user.get("default_designer_handle") or user.get("display_name") or "Community Designer"),
                            "design_keys": body.get("design_keys") or [],
                            "personal_download_usd": body.get("personal_download_usd") or 0.0,
                            "commercial_license_usd": body.get("commercial_license_usd") or 0.0,
                        }
                    )
                    self._send_json(201, {"pack": pack})
                    return

                if path == "/api/designer/payouts":
                    user = self._require_signed_in()
                    if not user:
                        return
                    body = self._read_json()
                    ping_result = None
                    if body.get("designer_riverark_api_key"):
                        ra_base = str(body.get("designer_riverark_base_url") or "https://ark.riverark.io").strip()
                        validate_outbound_url(ra_base, allow_private_lan=False)
                        client = RiverArkClient(api_key=str(body["designer_riverark_api_key"]).strip(), base_url=ra_base)
                        ping_result = client.verify_abilities()
                        if not ping_result["ok"]:
                            self._send_json(
                                400,
                                {
                                    "error": "riverArk API key is missing required abilities.",
                                    "missing_abilities": ping_result["missing"],
                                },
                            )
                            return
                    payouts = app.db.update_designer_payouts(user["user_id"], body)
                    self._send_json(200, {"payouts": payouts, "riverark_ping": ping_result})
                    return

                if path == "/api/designer/billing/setup-intent":
                    user = self._require_signed_in()
                    if not user:
                        return
                    si = app.create_designer_billing_setup_intent(user)
                    self._send_json(200, si)
                    return

                if path == "/api/designer/billing/confirm-card":
                    user = self._require_signed_in()
                    if not user:
                        return
                    body = self._read_json()
                    client_ip = (
                        self.headers.get("X-Forwarded-For", "").split(",")[0].strip()
                        or (self.client_address[0] if self.client_address else "")
                    )
                    res = app.confirm_designer_billing_card(user, body, client_ip=client_ip)
                    self._send_json(200, res)
                    return

                if path == "/api/designer/billing/pay-now":
                    user = self._require_signed_in()
                    if not user:
                        return
                    inv = app.charge_designer_accrued_fees(user["user_id"], trigger_reason="manual", min_amount_usd=0.50)
                    if not inv:
                        self._send_json(400, {"error": "No accrued platform fee balance of at least $0.50 to pay."})
                        return
                    self._send_json(
                        200 if inv.get("status") == "paid" else 402,
                        {
                            "invoice": inv,
                            "billing": app.get_designer_billing_summary(
                                user["user_id"], include_all_for_admin=self._is_admin()
                            ),
                            "error": inv.get("failure_reason") if inv.get("status") != "paid" else None,
                        },
                    )
                    return

                if path == "/api/admin/designer-billing/run-sweep":
                    if not (self._is_admin() or self._has_admin_token()):
                        self._send_json(403, {"error": "Admin authorization required to run billing sweep."})
                        return
                    body = self._read_json()
                    summary = app.run_designer_billing_sweep(force_monthly=bool(body.get("force_monthly")))
                    self._send_json(200, summary)
                    return

                if path == "/api/designs/license-pricing":
                    user = self._require_signed_in()
                    if not user:
                        return
                    body = self._read_json()
                    dkey = str(body.get("design_key") or "").strip()
                    if not dkey:
                        self._send_json(400, {"error": "design_key is required."})
                        return
                    cur_item = app.catalog.resolve_design_for_license(dkey)
                    owner_uid = str(cur_item.get("designer_user_id") or "")
                    if not (self._is_admin() or (owner_uid and owner_uid == user["user_id"])):
                        self._send_json(403, {"error": "Only the design creator or admin can update .STL download pricing."})
                        return
                    updated = app.catalog.update_design_license_pricing(
                        dkey,
                        personal_download_usd=float(body.get("personal_download_usd") or 0.0),
                        commercial_license_usd=float(body.get("commercial_license_usd") or 0.0),
                        designer_user_id=owner_uid or user["user_id"],
                    )
                    self._send_json(200, {"item": updated})
                    return

                if path == "/api/licenses/checkout":
                    body = self._read_json()
                    user = self._current_user()
                    res = app.create_license_checkout(
                        design_key=str(body.get("design_key") or "").strip(),
                        license_tier=str(body.get("license_tier") or "personal").strip().lower(),
                        buyer_user=user,
                        buyer_name=str(body.get("buyer_name") or ""),
                        buyer_email=str(body.get("buyer_email") or ""),
                    )
                    self._send_json(201, res)
                    return

                if path == "/api/licenses/cart-checkout":
                    body = self._read_json()
                    user = self._current_user()
                    res = app.create_license_cart_checkout(
                        items=body.get("items") or [],
                        buyer_user=user,
                        buyer_name=str(body.get("buyer_name") or ""),
                        buyer_email=str(body.get("buyer_email") or ""),
                    )
                    self._send_json(201, res)
                    return

                m_lic_card = re.match(r"^/api/licenses/([^/]+)/pay-card$", path)
                if m_lic_card:
                    body = self._read_json()
                    res = app.pay_license_with_card(
                        m_lic_card.group(1),
                        card_method=str(body.get("method") or "card"),
                    )
                    self._send_json(200, res)
                    return

                m_lic_ado = re.match(r"^/api/licenses/([^/]+)/pay-ado$", path)
                if m_lic_ado:
                    body = self._read_json()
                    res = app.pay_license_with_ado(
                        m_lic_ado.group(1),
                        tx_hash=str(body.get("tx_hash") or ""),
                        sandbox=bool(body.get("sandbox", False)),
                    )
                    self._send_json(200, res)
                    return

                m_lic_sb = re.match(r"^/api/licenses/([^/]+)/confirm-sandbox$", path)
                if m_lic_sb:
                    res = app.confirm_sandbox_license(m_lic_sb.group(1))
                    self._send_json(200, res)
                    return

                if path == "/api/cardano/sync":
                    if not self._require_operator():
                        return
                    body = self._read_json()
                    script_addr = str(
                        body.get("script_address")
                        or os.environ.get("ADOSIA_BOND_SCRIPT_ADDRESS")
                        or ""
                    ).strip()
                    policy_id = str(
                        body.get("policy_id")
                        or os.environ.get("ADOSIA_BOND_POLICY_ID")
                        or ""
                    ).strip()
                    provider = str(body.get("provider") or os.environ.get("CARDANO_PROVIDER") or "koios").lower()
                    network = str(body.get("network") or os.environ.get("CARDANO_NETWORK") or "preprod").lower()
                    api_key = str(body.get("api_key") or "").strip() or None
                    endpoint_url = str(body.get("endpoint_url") or "").strip() or None
                    if endpoint_url:
                        validate_outbound_url(endpoint_url, allow_private_lan=True)
                    utxos = fetch_bond_utxos(
                        script_addr,
                        provider=provider,
                        network=network,
                        api_key=api_key,
                        endpoint_url=endpoint_url,
                    )
                    decoded = decode_bond_utxos(utxos, policy_id=policy_id)
                    synced = [app.db.sync_onchain_printer_datum(d) for d in decoded]
                    self._send_json(200, {"provider": provider, "synced_count": len(synced), "printers": synced})
                    return

                if path == "/api/models/upload":
                    if not self._require_operator():
                        return
                    filename = (qs.get("filename") or [self.headers.get("X-Filename") or "custom-model.stl"])[0]
                    raw = self._read_body(MAX_STL_BYTES)
                    stats = app.catalog.save_uploaded_stl(filename, raw)
                    self._send_json(201, {"model": stats.to_dict()})
                    return

                if path == "/api/printers/test-connection":
                    if not self._require_operator():
                        return
                    body = self._read_json()
                    drv = str(body.get("printer_driver") or "sim").strip().lower()
                    ep = str(body.get("printer_endpoint") or "").strip()
                    if ep and drv not in ("sim", "manual"):
                        validate_outbound_url(ep, allow_private_lan=True, allow_bare_ip=(drv == "bambu"))
                    probe = test_printer_connection(
                        driver=drv,
                        endpoint=ep,
                        api_key=str(body.get("printer_api_key") or ""),
                        bambu_serial=str(body.get("bambu_serial") or ""),
                        bambu_access_code=str(body.get("bambu_access_code") or ""),
                    )
                    self._send_json(200 if probe.get("ok") else 400, probe)
                    return

                m_test = re.match(r"^/api/printers/([^/]+)/test-connection$", path)
                if m_test:
                    if not self._require_operator(target_machine_id=m_test.group(1)):
                        return
                    printer = app.db.get_printer(m_test.group(1), include_secrets=True)
                    if not printer:
                        raise KeyError(f"Printer not found: {m_test.group(1)}")
                    drv = str(printer.get("printer_driver") or "sim").strip().lower()
                    ep = str(printer.get("printer_endpoint") or "").strip()
                    if ep and drv not in ("sim", "manual"):
                        validate_outbound_url(ep, allow_private_lan=True, allow_bare_ip=(drv == "bambu"))
                    probe = test_printer_connection(
                        driver=drv,
                        endpoint=ep,
                        api_key=str(printer.get("printer_api_key") or ""),
                        bambu_serial=str(printer.get("bambu_serial") or ""),
                        bambu_access_code=str(printer.get("bambu_access_code") or ""),
                    )
                    self._send_json(200 if probe.get("ok") else 400, probe)
                    return

                if path == "/api/bounty-pool/deposit":
                    if not self._is_admin():
                        self._send_json(
                            403,
                            {"error": "Only authorized Adosia admins (kyle@riverark.io) can fund the test-print bounty pool."},
                        )
                        return
                    user = self._current_user()
                    body = self._read_json()
                    ticker = str(body.get("ticker") or "ADA").strip().upper()
                    amt = float(body.get("amount") if body.get("amount") is not None else (body.get("amount_ada") or 0.0))
                    rpp_raw = body.get("reward_per_print")
                    rpp = float(rpp_raw) if (rpp_raw is not None and str(rpp_raw).strip() != "") else (5.0 if ticker == "ADA" else 0.0)
                    tx_hash = str(body.get("tx_hash") or "").strip()
                    notes = str(body.get("notes") or "").strip()
                    addr = str(body.get("cardano_address") or (user.get("cardano_address") if user else "") or "").strip()
                    summary = app.db.deposit_bounty_asset_pool(
                        ticker=ticker,
                        display_name=str(body.get("display_name") or ticker).strip(),
                        policy_id=str(body.get("policy_id") or "").strip(),
                        asset_name=str(body.get("asset_name") or body.get("asset_name_hex") or "").strip(),
                        decimals=int(body.get("decimals") if body.get("decimals") is not None else (6 if ticker in ("ADA", "USDM", "NIGHT") else 0)),
                        amount=amt,
                        reward_per_print=rpp,
                        active=bool(body.get("active", True)),
                        user_id=user["user_id"] if user else "admin",
                        cardano_address=addr,
                        tx_hash=tx_hash,
                        notes=notes,
                    )
                    self._send_json(201, {"ok": True, "pool": summary})
                    return

                if path == "/api/bounty-pool/asset-config":
                    if not self._is_admin():
                        self._send_json(
                            403,
                            {"error": "Only authorized Adosia admins can configure multi-asset bounty pool rates."},
                        )
                        return
                    user = self._current_user()
                    body = self._read_json()
                    ak = str(body.get("asset_key") or body.get("ticker") or "").strip()
                    if not ak:
                        raise ValueError("asset_key or ticker is required.")
                    rpp_val = float(body["reward_per_print"]) if (body.get("reward_per_print") is not None and str(body.get("reward_per_print")).strip() != "") else None
                    act_val = bool(body["active"]) if ("active" in body and body["active"] is not None) else None
                    summary = app.db.configure_bounty_asset_pool(
                        asset_key=ak,
                        reward_per_print=rpp_val,
                        active=act_val,
                        policy_id=body.get("policy_id"),
                        asset_name=body.get("asset_name"),
                        user_id=user["user_id"] if user else "admin",
                    )
                    self._send_json(200, {"ok": True, "pool": summary})
                    return

                if path == "/api/orders/batch-stl-bundle":
                    body = self._read_json()
                    order_ids = body.get("order_ids") or []
                    if not isinstance(order_ids, list) or not order_ids:
                        raise ValueError("Provide a non-empty order_ids list.")
                    for oid in order_ids:
                        if not self._require_operator(order_id=str(oid)):
                            return
                    zip_bytes = app.build_batch_orders_stl_zip([str(x) for x in order_ids])
                    self.send_response(200)
                    self._send_security_headers()
                    self.send_header("Content-Type", "application/zip")
                    self.send_header(
                        "Content-Disposition",
                        f'attachment; filename="adosia-bed-plate-{len(order_ids)}-orders.zip"',
                    )
                    self.send_header("Content-Length", str(len(zip_bytes)))
                    self.end_headers()
                    self.wfile.write(zip_bytes)
                    return

                if path == "/api/bounty-pool/batch-stl-bundle":
                    if not self._require_operator():
                        return
                    user = self._current_user()
                    if not user:
                        self._send_json(401, {"error": "Sign in as a bonded operator to create a verified test plate."})
                        return
                    pol = app.test_print_policy()
                    elig = app.db.get_operator_test_print_eligibility(
                        user["user_id"],
                        daily_max_designs=pol["daily_max_designs"],
                        daily_max_ada=pol["daily_max_ada"],
                        trusted_shipments_min=pol["trusted_shipments_min"],
                    )
                    if elig["is_banned"]:
                        self._send_json(403, {"error": f"Operator suspended from Test-Print & Earn: {elig['ban_reason']}"})
                        return
                    if pol["require_bond"] and not elig["is_bonded"]:
                        self._send_json(
                            403,
                            {"error": "An active on-chain Maker ADA Bond is required to download verified bounty test plates. Lock your Maker Bond first."},
                        )
                        return
                    body = self._read_json()
                    design_keys = body.get("design_keys") or []
                    if not isinstance(design_keys, list) or not design_keys:
                        raise ValueError("Add at least one catalog design to your test bed plate.")

                    # Layer 2: Validate every design exists & check global cap before issuing a challenge session
                    nonce = generate_challenge_nonce("SF")
                    preview_meta = [app.resolve_catalog_design_meta(str(x)) for x in design_keys[:25]]
                    capped_keys = [
                        m["design_key"]
                        for m in preview_meta
                        if app.db.get_design_verification_count(m["design_key"]) >= pol["max_per_design"]
                    ]
                    if capped_keys and len(capped_keys) == len(preview_meta):
                        raise ValueError(
                            f"All selected designs have already reached the global verification cap ({pol['max_per_design']}/{pol['max_per_design']}). Pick unverified designs instead."
                        )
                    eligible_keys = [m["design_key"] for m in preview_meta if m["design_key"] not in capped_keys]
                    est_min = round(sum(float(m["print_hours"]) * 60.0 for m in preview_meta if m["design_key"] in eligible_keys), 1)
                    min_wait = round(max(pol["min_floor_minutes"], est_min * pol["min_time_ratio"]), 1)
                    sess = app.db.create_test_plate_session(
                        user_id=user["user_id"],
                        challenge_nonce=nonce,
                        design_keys=eligible_keys,
                        est_print_minutes=est_min,
                        min_wait_minutes=min_wait,
                    )
                    zip_bytes, _est_m, _vkeys, _names = app.build_test_plate_stl_zip(
                        eligible_keys,
                        challenge_nonce=sess["challenge_nonce"],
                        session_id=sess["session_id"],
                        min_wait_minutes=sess["min_wait_minutes"],
                    )
                    self.send_response(200)
                    self._send_security_headers()
                    self.send_header("Content-Type", "application/zip")
                    self.send_header(
                        "Content-Disposition",
                        f'attachment; filename="adosia-test-plate-{sess["challenge_nonce"]}-{len(eligible_keys)}-items.zip"',
                    )
                    self.send_header("X-Test-Plate-Session-Id", sess["session_id"])
                    self.send_header("X-Test-Plate-Nonce", sess["challenge_nonce"])
                    self.send_header("X-Test-Plate-Min-Wait-Min", str(sess["min_wait_minutes"]))
                    self.send_header("X-Test-Plate-Est-Min", str(sess["est_print_minutes"]))
                    self.send_header("Access-Control-Expose-Headers", "X-Test-Plate-Session-Id, X-Test-Plate-Nonce, X-Test-Plate-Min-Wait-Min, X-Test-Plate-Est-Min")
                    self.send_header("Content-Length", str(len(zip_bytes)))
                    self.end_headers()
                    self.wfile.write(zip_bytes)
                    return

                if path == "/api/bounty-pool/submit-evidence":
                    if not self._require_operator():
                        return
                    user = self._current_user()
                    if not user:
                        self._send_json(401, {"error": "Sign in as a bonded operator to submit test-print evidence."})
                        return
                    pol = app.test_print_policy()
                    elig = app.db.get_operator_test_print_eligibility(
                        user["user_id"],
                        daily_max_designs=pol["daily_max_designs"],
                        daily_max_ada=pol["daily_max_ada"],
                        trusted_shipments_min=pol["trusted_shipments_min"],
                    )
                    # Layer 1: Banned & Active Maker Bond enforcement
                    if elig["is_banned"]:
                        self._send_json(403, {"error": f"Operator suspended from Test-Print & Earn: {elig['ban_reason']}"})
                        return
                    if pol["require_bond"] and not elig["is_bonded"]:
                        self._send_json(
                            403,
                            {"error": "Active on-chain Maker ADA Bond required to earn test-print bounties. Lock your Maker Bond first."},
                        )
                        return

                    body = self._read_json(max_bytes=10 * 1024 * 1024)
                    # Layer 3: Require server-issued single-use Plate Session & Challenge Nonce
                    plate_session_id = str(body.get("plate_session_id") or "").strip()
                    if not plate_session_id:
                        raise ValueError(
                            "Download your Test Plate .ZIP first to receive your unique verification code (e.g. SF-XXXX) before submitting photo proof."
                        )
                    sess = app.db.get_test_plate_session(plate_session_id)
                    if not sess or str(sess.get("user_id")) != user["user_id"]:
                        raise ValueError("Invalid or unknown test plate session. Download a fresh Test Plate .ZIP first.")
                    if str(sess.get("status")) != "open":
                        raise ValueError("This test plate session has already been used. Download a new Test Plate .ZIP for your next print.")

                    # Layer 4A: Minimum Print-Time Physics Gate
                    now_ts = int(time.time())
                    elapsed_min = max(0.0, (now_ts - int(sess.get("created_at") or now_ts)) / 60.0)
                    min_wait_min = float(sess.get("min_wait_minutes") or 0.0)
                    if elapsed_min < min_wait_min:
                        rem_min = max(1, int(math.ceil(min_wait_min - elapsed_min)))
                        raise ValueError(
                            f"Minimum print-time gate active for session {sess['challenge_nonce']}: "
                            f"wait ~{rem_min} more minute(s) (minimum {min_wait_min:.0f} min required for this plate)."
                        )

                    # Layer 2: Strict Catalog Validation + Session Subset Enforcement
                    sess_keys = list(sess.get("design_keys") or [])
                    raw_keys = body.get("design_keys")
                    design_keys: List[str] = []
                    if isinstance(raw_keys, list):
                        for dk in raw_keys:
                            s = str(dk or "").strip()
                            if s and s not in design_keys:
                                design_keys.append(s)
                    single_key = str(body.get("design_key") or "").strip()
                    if not design_keys and single_key:
                        design_keys = [single_key]
                    if not design_keys:
                        design_keys = list(sess_keys)
                    if not design_keys:
                        raise ValueError("Select at least one catalog design or kit tested on your bed.")
                    if len(design_keys) > 25:
                        raise ValueError("Maximum 25 designs per bed photo submission.")

                    resolved_metas = [app.resolve_catalog_design_meta(dk) for dk in design_keys]
                    canonical_keys = [m["design_key"] for m in resolved_metas]
                    design_names = [m["name"] for m in resolved_metas]
                    unauthorized = [k for k in canonical_keys if k not in sess_keys]
                    if unauthorized:
                        raise ValueError(
                            f"Submitted design(s) were not part of your downloaded Test Plate session ({sess['challenge_nonce']}): {', '.join(unauthorized[:3])}"
                        )

                    # Layer 4B & Layer 5A: Image Dimension, Entropy, Perceptual dHash & Optional Vision Screening
                    raw_b64 = str(body.get("evidence_base64") or "").strip()
                    if "," in raw_b64:
                        raw_b64 = raw_b64.split(",", 1)[1]
                    if not raw_b64:
                        raise ValueError("Upload a photo of your completed test print with your handwritten challenge code visible.")
                    img_bytes = base64.b64decode(raw_b64)
                    if len(img_bytes) > 6 * 1024 * 1024:
                        raise ValueError("Evidence photo must be under 6 MB.")

                    report = analyze_evidence_photo(
                        img_bytes,
                        challenge_nonce=str(sess["challenge_nonce"]),
                        design_names=design_names,
                    )
                    dup_img = app.db.find_duplicate_evidence_photo(
                        evidence_sha256=report["sha256"],
                        evidence_phash=report["phash"],
                        max_hamming=pol["phash_max_hamming"],
                        exclude_session_id=plate_session_id,
                    )
                    if dup_img:
                        raise ValueError(
                            f"Duplicate or near-identical photo detected ({dup_img['match_type']}, distance={dup_img['distance']} bits). "
                            "Take a fresh photo of your physical print bed with your challenge code visible."
                        )

                    ev_hash = report["sha256"]
                    ext = report["ext"]
                    ev_dir = app.data_dir / "evidence"
                    ev_dir.mkdir(parents=True, exist_ok=True)
                    ev_name = f"ev-{ev_hash[:16]}{ext}"
                    (ev_dir / ev_name).write_bytes(img_bytes)
                    ev_url = f"/api/evidence/{ev_name}"
                    material_used = str(body.get("material_used") or "PETG").upper()
                    print_score = int(body.get("print_score") or 5)
                    fit_score = int(body.get("fit_score") or 5)
                    notes = str(body.get("notes") or "").strip()

                    receipt_hash = compute_claim_receipt_hash(
                        evidence_sha256=ev_hash,
                        plate_session_id=plate_session_id,
                        challenge_nonce=str(sess["challenge_nonce"]),
                        design_keys=canonical_keys,
                    )
                    trusted_fast = bool(elig["trusted_fast_track"]) and not bool(report["vision_flagged"])
                    challenge_secs = int(round(pol["challenge_hours"] * 3600))

                    created_claims: List[Dict[str, Any]] = []
                    skipped: List[Dict[str, str]] = []
                    for dk in canonical_keys:
                        try:
                            clm = app.db.record_test_print_claim(
                                user_id=user["user_id"],
                                design_key=dk,
                                material_used=material_used,
                                print_score=print_score,
                                fit_score=fit_score,
                                notes=notes,
                                evidence_url=ev_url,
                                evidence_sha256=ev_hash,
                                evidence_phash=report["phash"],
                                image_width=report["width"],
                                image_height=report["height"],
                                plate_session_id=plate_session_id,
                                challenge_nonce=str(sess["challenge_nonce"]),
                                screen_score=report["screen_score"],
                                screen_notes=report["screen_notes"],
                                claim_receipt_hash=receipt_hash,
                                max_per_design=pol["max_per_design"],
                                challenge_window_seconds=challenge_secs,
                                trusted_fast_track=trusted_fast,
                                daily_max_designs=pol["daily_max_designs"],
                                daily_max_ada=pol["daily_max_ada"],
                            )
                            created_claims.append(clm)
                            try:
                                app.db.add_design_review(
                                    design_key=dk,
                                    reviewer_role="operator",
                                    reviewer_name=user.get("display_name") or user.get("email") or "Maker",
                                    print_score=print_score,
                                    fit_score=fit_score,
                                    worked=True,
                                    material_used=material_used,
                                    layer_height="0.20",
                                    notes=f"{notes} [Code {sess['challenge_nonce']} · SHA-256: {ev_hash[:12]}]".strip(),
                                    is_first_print_test=True,
                                    bounty_ada=float(clm.get("reward_ada") or 0.0),
                                )
                            except Exception:
                                pass
                        except ValueError as ve:
                            skipped.append({"design_key": dk, "reason": str(ve)})
                    if not created_claims:
                        first_reason = skipped[0]["reason"] if skipped else "All selected designs were ineligible."
                        raise ValueError(first_reason)

                    # Mark plate session single-use submitted
                    app.db.mark_test_plate_session_submitted(plate_session_id)
                    total_reward = round(sum(float(c.get("reward_ada") or 0.0) for c in created_claims), 2)
                    all_pending = all(c.get("status") == "pending_review" for c in created_claims)
                    self._send_json(
                        201,
                        {
                            "ok": True,
                            "claim": created_claims[0],
                            "claims": created_claims,
                            "verified_count": len(created_claims),
                            "skipped_duplicates": skipped,
                            "total_reward_ada": total_reward,
                            "pending_review": all_pending,
                            "challenge_nonce": sess["challenge_nonce"],
                            "claim_receipt_hash": receipt_hash,
                            "screen_report": {
                                "width": report["width"],
                                "height": report["height"],
                                "phash": report["phash"],
                                "screen_score": report["screen_score"],
                                "screen_notes": report["screen_notes"],
                            },
                            "pool": app.db.get_bounty_pool_summary(
                                user["user_id"],
                                include_admin=self._is_admin(),
                                daily_max_designs=pol["daily_max_designs"],
                                daily_max_ada=pol["daily_max_ada"],
                                trusted_shipments_min=pol["trusted_shipments_min"],
                            ),
                        },
                    )
                    return

                if path == "/api/bounty-pool/admin/review-claim":
                    if not self._is_admin():
                        self._send_json(403, {"error": "Only authorized Adosia admins can review or slash test-print claims."})
                        return
                    admin_user = self._current_user() or {}
                    admin_email = str(admin_user.get("email") or "admin")
                    body = self._read_json()
                    claim_id = str(body.get("claim_id") or "").strip()
                    action = str(body.get("action") or "").strip().lower()
                    reason = str(body.get("reason") or "").strip()
                    if not claim_id:
                        raise ValueError("claim_id is required.")

                    slash_voucher = None
                    if action == "reject_and_slash":
                        pol = app.test_print_policy()
                        slash_ada = float(body.get("slash_ada") or pol["slash_ada"])
                        slash_ll = int(round(max(1.0, slash_ada) * LOVELACE_PER_ADA))
                        # Lookup target claim & operator bond for signing a real SlashOperator voucher
                        with app.db._connect() as conn:
                            crow = conn.execute("SELECT user_id, design_key, plate_session_id FROM test_print_claims WHERE claim_id = ?", (claim_id,)).fetchone()
                            if not crow:
                                raise KeyError(f"Test-print claim not found: {claim_id}")
                            target_uid = str(crow["user_id"] or "")
                            prow = conn.execute(
                                "SELECT machine_id, cip68_asset_id, bond_lovelace FROM printers WHERE owner_user_id = ? AND bond_lovelace > 0 ORDER BY bond_lovelace DESC LIMIT 1",
                                (target_uid,),
                            ).fetchone()
                        machine_id = str(prow["machine_id"]) if prow else f"acct:{target_uid}"
                        ref_hex = str(prow["cip68_asset_id"]) if (prow and prow["cip68_asset_id"]) else ""
                        policy_id = str(app._active_cardano_manifest().get("cip68_policy_id") or "")
                        slash_voucher = app.oracle.sign_slash(
                            machine_id=machine_id,
                            nonce=int(time.time()),
                            slash_lovelace=slash_ll,
                            order_hash=hash32(f"FRAUD-{claim_id}"),
                            policy_id=policy_id,
                            ref_name=ref_hex,
                        )
                        slash_voucher["slash_ada"] = round(slash_ll / LOVELACE_PER_ADA, 2)
                        slash_voucher["reason"] = reason or f"Fraudulent test-print evidence ({claim_id})"

                    res = app.db.review_test_print_claim(
                        claim_id=claim_id,
                        action=action,
                        admin_email=admin_email,
                        reason=reason,
                        slash_voucher=slash_voucher,
                    )
                    pol = app.test_print_policy()
                    res["pool"] = app.db.get_bounty_pool_summary(
                        str(admin_user.get("user_id") or ""),
                        include_admin=True,
                        daily_max_designs=pol["daily_max_designs"],
                        daily_max_ada=pol["daily_max_ada"],
                        trusted_shipments_min=pol["trusted_shipments_min"],
                    )
                    self._send_json(200, {"ok": True, **res})
                    return

                if path == "/api/bounty-pool/claim":
                    if not self._require_operator():
                        return
                    user = self._current_user()
                    if not user:
                        self._send_json(401, {"error": "Sign in to claim your earned rewards."})
                        return
                    pol = app.test_print_policy()
                    elig = app.db.get_operator_test_print_eligibility(
                        user["user_id"],
                        daily_max_designs=pol["daily_max_designs"],
                        daily_max_ada=pol["daily_max_ada"],
                        trusted_shipments_min=pol["trusted_shipments_min"],
                    )
                    if elig["is_banned"]:
                        self._send_json(403, {"error": f"Operator suspended from Test-Print & Earn: {elig['ban_reason']}"})
                        return
                    if pol["require_bond"] and not elig["is_bonded"]:
                        self._send_json(403, {"error": "An active on-chain Maker ADA Bond is required to claim test-print rewards."})
                        return
                    body = self._read_json()
                    acct = app.db.get_operator_account(user["user_id"])
                    pool = app.db.get_bounty_pool_summary(
                        user["user_id"],
                        daily_max_designs=pol["daily_max_designs"],
                        daily_max_ada=pol["daily_max_ada"],
                        trusted_shipments_min=pol["trusted_shipments_min"],
                    )
                    claimable_ada = float(pool.get("my_claimable_ada") or 0.0)
                    claimable_assets = pool.get("my_claimable_assets") or []
                    if claimable_ada <= 0 and not claimable_assets:
                        pending_ada = float(pool.get("my_pending_ada") or 0.0)
                        if pending_ada > 0:
                            raise ValueError(
                                f"You have {pending_ada} ADA currently in the 48-hour escrow review window. Rewards unlock automatically once verified."
                            )
                        raise ValueError("You have 0 claimable ADA or native-token rewards right now. Submit a verified test print first.")
                    dest = str(body.get("destination") or "wallet").strip().lower()
                    claim_addr = str(body.get("claim_address") or acct.get("cardano_address") or user.get("cardano_address") or "").strip()
                    pkh = str(acct.get("operator_pkh") or user.get("operator_pkh") or "").strip()
                    if claim_addr and not pkh:
                        try:
                            pkh = derive_pkh_from_address(claim_addr)
                        except Exception:
                            pkh = ""

                    # Layer 6: Bind on-chain voucher to canonical composite claim receipt digest across all claimable rows
                    claimable_rows = [c for c in (pool.get("my_claims") or []) if c.get("status") == "claimable"]
                    receipt_parts = sorted(
                        str(c.get("claim_receipt_hash") or c.get("evidence_sha256") or c.get("claim_id") or "")
                        for c in claimable_rows
                    )
                    batch_receipt_hash = hashlib.sha256(
                        ("ADOSIA:TP_CLAIM_BATCH:v1|" + user["user_id"] + "|" + "|".join(receipt_parts)).encode("utf-8")
                    ).hexdigest()
                    manifest = app._active_cardano_manifest()
                    pool_script_hash = str(manifest.get("bounty_pool_script_hash") or "").strip().lower()
                    voucher = app.oracle.sign_test_print_claim(
                        operator_pkh_hex=pkh,
                        utxo_tx_hash_hex=str(body.get("utxo_tx_hash") or ""),
                        utxo_output_index=int(body.get("utxo_output_index") or 0),
                        reward_lovelace=int(round(claimable_ada * 1_000_000)),
                        evidence_sha256_hex=batch_receipt_hash,
                        script_hash_hex=pool_script_hash if len(pool_script_hash) == 56 else "",
                    )
                    asset_vouchers: List[Dict[str, Any]] = []
                    for ca in claimable_assets:
                        if ca.get("policy_id"):
                            dec = int(ca.get("decimals") or 0)
                            raw_units = int(round(float(ca.get("amount") or 0.0) * (10 ** dec)))
                            if raw_units > 0:
                                asset_vouchers.append(
                                    app.oracle.sign_test_print_claim(
                                        operator_pkh_hex=pkh,
                                        utxo_tx_hash_hex=str(body.get("utxo_tx_hash") or ""),
                                        utxo_output_index=int(body.get("utxo_output_index") or 0),
                                        reward_lovelace=raw_units,
                                        evidence_sha256_hex=batch_receipt_hash,
                                        script_hash_hex=pool_script_hash if len(pool_script_hash) == 56 else "",
                                        asset_policy_id_hex=str(ca.get("policy_id") or ""),
                                        asset_name_hex=str(ca.get("asset_name_hex") or ""),
                                    )
                                )
                    res = app.db.claim_earned_bounty_ada(
                        user_id=user["user_id"],
                        destination=dest,
                        claim_address=claim_addr,
                        oracle_signature_hex=voucher["signature_hex"],
                        claim_tx_hash=str(body.get("claim_tx_hash") or ""),
                    )
                    res["voucher"] = voucher
                    res["asset_vouchers"] = asset_vouchers
                    res["batch_receipt_hash"] = batch_receipt_hash
                    self._send_json(200, {"ok": True, **res})
                    return

                if path == "/api/operator/profile":
                    if not self._require_operator():
                        return
                    user = self._current_user()
                    if not user:
                        self._send_json(401, {"error": "Sign in to update your shop profile."})
                        return
                    body = self._read_json()
                    ping_result = None
                    if body.get("riverark_api_key"):
                        ra_base = str(body.get("riverark_base_url") or "https://ark.riverark.io").strip()
                        validate_outbound_url(ra_base, allow_private_lan=False)
                        client = RiverArkClient(api_key=str(body["riverark_api_key"]).strip(), base_url=ra_base)
                        ping_result = client.verify_abilities()
                        if not ping_result["ok"]:
                            self._send_json(
                                400,
                                {
                                    "error": "riverArk API key is missing required abilities.",
                                    "missing_abilities": ping_result["missing_abilities"],
                                },
                            )
                            return
                    acct = app.db.upsert_operator_profile(user["user_id"], body)
                    self._send_json(200, {"account": acct, "ping": ping_result})
                    return

                if path == "/api/operator/bond":
                    if not self._require_operator():
                        return
                    user = self._current_user()
                    if not user:
                        self._send_json(401, {"error": "Sign in to manage your account ADA bond."})
                        return
                    body = self._read_json()
                    c_addr = str(body.get("cardano_address") or "").strip()
                    if c_addr and not str(body.get("operator_pkh") or "").strip():
                        try:
                            body["operator_pkh"] = derive_pkh_from_address(c_addr)
                        except Exception:
                            pass
                    acct = app.db.upsert_operator_bond(user["user_id"], body)
                    self._send_json(200, {"account": acct})
                    return

                if path == "/api/operator/bond/cooldown":
                    if not self._require_operator():
                        return
                    user = self._current_user()
                    if not user:
                        self._send_json(401, {"error": "Sign in to manage your account ADA bond."})
                        return
                    body = self._read_json()
                    unlock_ms = body.get("unlock_time_ms")
                    unlock_sec = int(int(unlock_ms) // 1000) if unlock_ms else None
                    acct = app.db.request_operator_cooldown(
                        user["user_id"],
                        operator_pkh=str(body.get("operator_pkh") or "").strip(),
                        unlock_at=unlock_sec,
                        tx_hash=str(body.get("tx_hash") or "").strip(),
                    )
                    self._send_json(200, {"account": acct})
                    return

                if path == "/api/operator/bond/cancel-cooldown":
                    if not self._require_operator():
                        return
                    user = self._current_user()
                    if not user:
                        self._send_json(401, {"error": "Sign in to manage your account ADA bond."})
                        return
                    body = self._read_json()
                    acct = app.db.cancel_operator_cooldown(
                        user["user_id"],
                        operator_pkh=str(body.get("operator_pkh") or "").strip(),
                    )
                    self._send_json(200, {"account": acct})
                    return

                if path == "/api/operator/bond/withdraw":
                    if not self._require_operator():
                        return
                    user = self._current_user()
                    if not user:
                        self._send_json(401, {"error": "Sign in to withdraw your account ADA bond."})
                        return
                    body = self._read_json()
                    res = app.db.withdraw_operator_bond(
                        user["user_id"],
                        force_staging=bool(body.get("force_staging", False)),
                        operator_pkh=str(body.get("operator_pkh") or "").strip(),
                        tx_hash=str(body.get("tx_hash") or "").strip(),
                    )
                    self._send_json(200, {"ok": True, **res})
                    return

                if path == "/api/operator/bond/sync":
                    if not self._require_operator():
                        return
                    user = self._current_user()
                    if not user:
                        self._send_json(401, {"error": "Sign in to sync your account ADA bonds."})
                        return
                    body = self._read_json()
                    net = (os.environ.get("CARDANO_NETWORK") or "preprod").strip().lower()
                    if net not in ("preprod", "mainnet"):
                        net = "preprod"
                    manifest: Dict[str, Any] = {}
                    for d in (
                        app.data_dir / "blueprints",
                        Path(__file__).resolve().parents[2] / "printer-bond",
                        Path(__file__).resolve().parent / "blueprints",
                    ):
                        mf = d / "deployment.json"
                        if mf.is_file():
                            manifest = json.loads(mf.read_text(encoding="utf-8"))
                            break
                    policy_id_val = str(manifest.get("policy_id") or "")
                    bond_addr = (
                        os.environ.get("ADOSIA_BOND_SCRIPT_ADDRESS")
                        or (manifest.get("mainnet_address") if net == "mainnet" else manifest.get("preprod_address"))
                        or ""
                    ).strip()
                    if not bond_addr:
                        self._send_json(400, {"error": "Bond script address not configured on server."})
                        return
                    raw_utxos = fetch_bond_utxos(bond_addr, provider="koios", network=net)
                    decoded = decode_bond_utxos(raw_utxos, policy_id=policy_id_val)
                    conn_addr = str(body.get("connected_address") or "").strip()
                    conn_pkh = str(body.get("connected_pkh") or "").strip().lower()
                    if conn_addr and not conn_pkh:
                        try:
                            conn_pkh = derive_pkh_from_address(conn_addr)
                        except Exception:
                            pass
                    sync_res = app.db.sync_operator_wallet_bonds_onchain(
                        user["user_id"],
                        decoded,
                        connected_pkh=conn_pkh,
                        connected_address=conn_addr,
                    )
                    try:
                        acct_after = sync_res.get("account") or app.db.get_operator_account(user["user_id"])
                        wb_addr = str(
                            acct_after.get("royalty_wallet_address")
                            or conn_addr
                            or acct_after.get("cardano_address")
                            or ""
                        ).strip()
                        if wb_addr.startswith("addr1") or wb_addr.startswith("addr_test1"):
                            wb_ada = fetch_address_ada_balance(wb_addr, network=net)
                            _WALLET_B_CACHE[(net, wb_addr)] = (time.time(), wb_ada)
                            sync_res["account"] = app.db.upsert_operator_bond(
                                user["user_id"],
                                {
                                    "royalty_wallet_address": wb_addr,
                                    "royalty_wallet_ada": wb_ada,
                                },
                            )
                    except Exception:
                        pass
                    self._send_json(200, {"ok": True, "onchain_utxos_found": len(decoded), **sync_res})
                    return

                if path == "/api/operator/wallet-b/sync":
                    if not self._require_operator():
                        return
                    user = self._current_user()
                    if not user:
                        self._send_json(401, {"error": "Sign in to sync your Wallet B balance."})
                        return
                    body = self._read_json()
                    acct_cur = app.db.get_operator_account(user["user_id"])
                    target_addr = str(
                        body.get("royalty_wallet_address")
                        or acct_cur.get("royalty_wallet_address")
                        or acct_cur.get("cardano_address")
                        or ""
                    ).strip()
                    if not target_addr:
                        self._send_json(400, {"error": "Enter a Cardano address for Wallet B first."})
                        return
                    if not (target_addr.startswith("addr1") or target_addr.startswith("addr_test1")):
                        self._send_json(400, {"error": "Wallet B address must be a valid Cardano addr1... or addr_test1... address."})
                        return
                    net = (os.environ.get("CARDANO_NETWORK") or "preprod").strip().lower()
                    if net not in ("preprod", "mainnet"):
                        net = "preprod"
                    live_ada = fetch_address_ada_balance(target_addr, network=net)
                    _WALLET_B_CACHE[(net, target_addr)] = (time.time(), live_ada)
                    updated_acct = app.db.upsert_operator_bond(
                        user["user_id"],
                        {
                            "royalty_wallet_address": target_addr,
                            "royalty_wallet_ada": live_ada,
                        },
                    )
                    self._send_json(
                        200,
                        {
                            "ok": True,
                            "royalty_wallet_address": target_addr,
                            "royalty_wallet_ada": live_ada,
                            "network": net,
                            "account": updated_acct,
                        },
                    )
                    return

                m_hw = re.match(r"^/api/printers/([^/]+)/hardware$", path)
                if m_hw:
                    if not self._require_operator(target_machine_id=m_hw.group(1)):
                        return
                    body = self._read_json()
                    drv = str(body.get("printer_driver") or "manual").strip().lower()
                    ep = str(body.get("printer_endpoint") or "").strip()
                    if ep and drv not in ("sim", "manual"):
                        validate_outbound_url(ep, allow_private_lan=True, allow_bare_ip=(drv in ("bambu", "anycubic_lan")))
                    printer = app.db.update_printer_hardware(m_hw.group(1), body)
                    self._send_json(200, {"printer": printer})
                    return

                m_del_p = re.match(r"^/api/printers/([^/]+)/delete$", path)
                if m_del_p:
                    if not self._require_operator(target_machine_id=m_del_p.group(1)):
                        return
                    app.db.delete_printer(m_del_p.group(1))
                    self._send_json(200, {"deleted": m_del_p.group(1)})
                    return

                if path == "/api/printers":
                    body = self._read_json()
                    if not self._require_operator(target_machine_id=str(body.get("machine_id") or "")):
                        return
                    user = self._current_user()
                    if user:
                        body["owner_user_id"] = user["user_id"]
                        if not str(body.get("operator_pkh") or "").strip() and user.get("operator_pkh"):
                            body["operator_pkh"] = user["operator_pkh"]
                        if not str(body.get("royalty_wallet_address") or "").strip() and user.get("cardano_address"):
                            body["royalty_wallet_address"] = user["cardano_address"]
                    ping_result = None
                    if body.get("riverark_api_key"):
                        ra_base = str(body.get("riverark_base_url") or "https://ark.riverark.io").strip()
                        validate_outbound_url(ra_base, allow_private_lan=False)
                        client = RiverArkClient(
                            api_key=body["riverark_api_key"],
                            base_url=ra_base,
                        )
                        ping_result = client.verify_abilities()
                        if not ping_result["ok"]:
                            self._send_json(
                                400,
                                {
                                    "error": "riverArk API key is missing required abilities.",
                                    "missing_abilities": ping_result["missing_abilities"],
                                },
                            )
                            return
                    printer = app.db.upsert_printer(body)
                    self._send_json(201, {"printer": printer, "ping": ping_result})
                    return

                m_topup = re.match(r"^/api/printers/([^/]+)/topup$", path)
                if m_topup:
                    if not self._require_operator(target_machine_id=m_topup.group(1)):
                        return
                    body = self._read_json()
                    printer = app.db.topup_printer_bond(m_topup.group(1), float(body.get("added_ada") or 0))
                    self._send_json(200, {"printer": printer})
                    return

                m_rtopup = re.match(r"^/api/printers/([^/]+)/royalty-topup$", path)
                if m_rtopup:
                    if not self._require_operator(target_machine_id=m_rtopup.group(1)):
                        return
                    body = self._read_json()
                    printer = app.db.topup_royalty_wallet(m_rtopup.group(1), float(body.get("added_ada") or 0))
                    self._send_json(200, {"printer": printer})
                    return

                m_mats = re.match(r"^/api/printers/([^/]+)/materials$", path)
                if m_mats:
                    if not self._require_operator(target_machine_id=m_mats.group(1)):
                        return
                    body = self._read_json()
                    printer = app.db.update_printer_materials(
                        m_mats.group(1),
                        body.get("supported_materials"),
                        multi_color_capable=body.get("multi_color_capable"),
                    )
                    self._send_json(200, {"printer": printer})
                    return

                m_price = re.match(r"^/api/printers/([^/]+)/pricing$", path)
                if m_price:
                    if not self._require_operator(target_machine_id=m_price.group(1)):
                        return
                    body = self._read_json()
                    printer = app.db.update_printer_pricing(
                        m_price.group(1),
                        price_multiplier=body.get("price_multiplier"),
                        turnaround_hours=body.get("turnaround_hours"),
                        postal_code=body.get("postal_code"),
                    )
                    self._send_json(200, {"printer": printer})
                    return

                m_claim = re.match(r"^/api/orders/([^/]+)/claim$", path)
                if m_claim:
                    body = self._read_json()
                    target_mid = str(body.get("machine_id") or "").strip().upper()
                    if not target_mid:
                        raise ValueError("machine_id is required to claim a job.")
                    if not self._require_operator(target_machine_id=target_mid):
                        return
                    res = app.claim_pool_order(m_claim.group(1), target_mid)
                    self._send_json(200, res)
                    return

                m_rel = re.match(r"^/api/orders/([^/]+)/release$", path)
                if m_rel:
                    if not self._require_operator(order_id=m_rel.group(1)):
                        return
                    res = app.release_order_to_pool(m_rel.group(1))
                    self._send_json(200, res)
                    return

                m_cd = re.match(r"^/api/printers/([^/]+)/cooldown$", path)
                if m_cd:
                    if not self._require_operator(target_machine_id=m_cd.group(1)):
                        return
                    printer = app.db.request_cooldown(m_cd.group(1))
                    self._send_json(200, {"printer": printer})
                    return

                m_disp = re.match(r"^/api/orders/([^/]+)/dispatch$", path)
                if m_disp:
                    if not self._require_operator(order_id=m_disp.group(1)):
                        return
                    body = self._read_json()
                    self._send_json(
                        200,
                        app.dispatch_order(m_disp.group(1), external_job_id=str(body.get("print_job_id") or "")),
                    )
                    return

                m_ship = re.match(r"^/api/orders/([^/]+)/ship$", path)
                if m_ship:
                    if not self._require_operator(order_id=m_ship.group(1)):
                        return
                    body = self._read_json()
                    res = app.ship_order_and_attest(
                        m_ship.group(1),
                        carrier=str(body.get("carrier") or "USPS"),
                        tracking_number=str(body.get("tracking_number") or ""),
                    )
                    self._send_json(200, res)
                    return

                m_slash = re.match(r"^/api/orders/([^/]+)/slash$", path)
                if m_slash:
                    if not self._require_operator(order_id=m_slash.group(1)):
                        return
                    res = app.slash_missed_order(m_slash.group(1))
                    self._send_json(200, res)
                    return

                m_rslash = re.match(r"^/api/orders/([^/]+)/slash-royalty$", path)
                if m_rslash:
                    if not self._require_operator(order_id=m_rslash.group(1)):
                        return
                    res = app.slash_unpaid_royalty(m_rslash.group(1))
                    self._send_json(200, res)
                    return

                m_rescue = re.match(r"^/api/orders/([^/]+)/rescue$", path)
                if m_rescue:
                    if not self._require_operator(order_id=m_rescue.group(1)):
                        return
                    body = self._read_json()
                    res = app.rescue_order_to_backup(
                        m_rescue.group(1),
                        backup_machine_id=str(body.get("backup_machine_id") or ""),
                    )
                    self._send_json(200, res)
                    return

                m_refund = re.match(r"^/api/orders/([^/]+)/self-refund$", path)
                if m_refund:
                    if not self._require_operator(order_id=m_refund.group(1)):
                        return
                    body = self._read_json()
                    res = app.self_refund_order(
                        m_refund.group(1),
                        refund_reference=str(body.get("refund_reference") or ""),
                    )
                    self._send_json(200, res)
                    return

                # Verification Tiers, Dual Reviews & Zero-Fee-Burn Defect Remedies
                if path == "/api/designs/reviews":
                    body = self._read_json()
                    dkey = str(body.get("design_key") or "").strip()
                    if not dkey:
                        raise ValueError("design_key is required.")
                    role = str(body.get("reviewer_role") or "buyer").strip().lower()
                    order_id = str(body.get("order_id") or "").strip()
                    if role == "operator":
                        if not self._require_operator():
                            return
                    elif order_id:
                        ord_row = app.db.get_order(order_id)
                        if not ord_row:
                            raise KeyError(f"Order not found: {order_id}")
                    res = app.db.add_design_review(
                        design_key=dkey,
                        reviewer_role=role,
                        reviewer_name=str(body.get("reviewer_name") or ""),
                        print_score=int(body.get("print_score") or 5),
                        fit_score=int(body.get("fit_score") or 5),
                        worked=bool(body.get("worked", True)),
                        material_used=str(body.get("material_used") or "PETG"),
                        layer_height=str(body.get("layer_height") or "0.20"),
                        notes=str(body.get("notes") or ""),
                        order_id=order_id,
                    )
                    self._send_json(201, res)
                    return

                if path == "/api/designs/quarantine":
                    if not self._require_operator():
                        return
                    body = self._read_json()
                    dkey = str(body.get("design_key") or "").strip()
                    if not dkey:
                        raise ValueError("design_key is required.")
                    res = app.db.quarantine_design(
                        design_key=dkey,
                        reason=str(body.get("reason") or "CAD fit/tolerance failure reported on print bed"),
                        flagged_by=str(body.get("flagged_by") or "Operator Bench QC"),
                        order_id=str(body.get("order_id") or ""),
                    )
                    self._send_json(200, res)
                    return

                if path == "/api/designs/clear-quarantine":
                    if not self._require_operator():
                        return
                    body = self._read_json()
                    dkey = str(body.get("design_key") or "").strip()
                    if not dkey:
                        raise ValueError("design_key is required.")
                    self._send_json(200, app.db.clear_design_quarantine(dkey))
                    return

                m_swap = re.match(r"^/api/orders/([^/]+)/kit-swap$", path)
                if m_swap:
                    if not self._require_operator(order_id=m_swap.group(1)):
                        return
                    self._send_json(200, app.db.issue_operator_kit_swap(m_swap.group(1)))
                    return

                m_v2 = re.match(r"^/api/orders/([^/]+)/v2-reprint$", path)
                if m_v2:
                    if not self._require_operator(order_id=m_v2.group(1)):
                        return
                    self._send_json(200, app.db.queue_v2_reprint(m_v2.group(1)))
                    return

                m_cstatus = re.match(r"^/api/orders/([^/]+)/carrier-status$", path)
                if m_cstatus:
                    if not self._require_operator(order_id=m_cstatus.group(1)):
                        return
                    body = self._read_json()
                    self._send_json(
                        200,
                        app.db.update_carrier_status(
                            m_cstatus.group(1),
                            str(body.get("carrier_status") or "delivered"),
                        ),
                    )
                    return

                m_dispute = re.match(r"^/api/orders/([^/]+)/dispute$", path)
                if m_dispute:
                    body = self._read_json()
                    self._send_json(
                        200,
                        app.db.open_order_dispute(
                            m_dispute.group(1),
                            kind=str(body.get("kind") or "print_defect"),
                            reason=str(body.get("reason") or ""),
                            evidence=str(body.get("evidence") or ""),
                        ),
                    )
                    return

                m_dres = re.match(r"^/api/orders/([^/]+)/dispute/resolve$", path)
                if m_dres:
                    if not self._require_operator(order_id=m_dres.group(1)):
                        return
                    body = self._read_json()
                    self._send_json(
                        200,
                        app.db.resolve_order_dispute(
                            m_dres.group(1),
                            action=str(body.get("action") or "free_reprint"),
                            note=str(body.get("note") or ""),
                        ),
                    )
                    return

                self._send_json(404, {"error": f"Unknown endpoint: {path}"})
            except PayloadTooLargeError as exc:
                self._send_json(413, {"error": str(exc)})
            except (ValueError,) as exc:
                self._send_json(400, {"error": str(exc)})
            except (FileNotFoundError, KeyError) as exc:
                self._send_json(404, {"error": str(exc)})
            except (RiverArkAPIError, StripeConnectError) as exc:
                self._send_json(502, {"error": str(exc), "provider_status": exc.status})
            except Exception as exc:
                self._send_json(500, {"error": str(exc)})

    return Handler


def render_buyer_tracking_html(order: Dict[str, Any], printer: Dict[str, Any]) -> str:
    e = html.escape
    paid = order["payment_status"] == "paid"
    printing = order["fulfillment_status"] in ("printing", "shipped")
    shipped = order["fulfillment_status"] == "shipped"
    t_url = carrier_tracking_url(order.get("carrier", ""), order.get("tracking_number", ""))
    track_block = (
        f'<a href="{e(t_url)}" target="_blank" rel="noopener" style="color:#34d399;font-weight:700">'
        f'{e(order.get("carrier", ""))}: {e(order.get("tracking_number", ""))}</a>'
        if shipped and t_url
        else (e(order.get("tracking_number", "")) if shipped else "Pending carrier scan")
    )
    protection_banner = ""
    if order.get("rescued_from"):
        protection_banner = (
            f'<div style="margin-bottom:12px;padding:10px 12px;border-radius:10px;background:rgba(16,185,129,0.12);border:1px solid rgba(16,185,129,0.35);font-size:0.82rem;color:#6ee7b7">'
            f'<strong>Protected by Adosia ADA Bond:</strong> Original node <code>{e(order["rescued_from"])}</code> missed its deadline and was slashed on Cardano. '
            f'Your order was automatically reassigned to backup printer <strong>{e(printer.get("display_name", order["machine_id"]))}</strong> at zero cost to you.'
            f'</div>'
        )
    elif order.get("fulfillment_status") == "refunded_by_operator":
        protection_banner = (
            f'<div style="margin-bottom:12px;padding:10px 12px;border-radius:10px;background:rgba(59,130,246,0.12);border:1px solid rgba(59,130,246,0.35);font-size:0.82rem;color:#93c5fd">'
            f'<strong>Refunded Directly by Operator (Strike):</strong> Receipt <code>{e(order.get("refund_reference", ""))}</code>'
            f'</div>'
        )
    elif order.get("defect_status") == "kit_swap_issued":
        protection_banner = (
            f'<div style="margin-bottom:12px;padding:10px 12px;border-radius:10px;background:rgba(16,185,129,0.12);border:1px solid rgba(16,185,129,0.35);font-size:0.82rem;color:#6ee7b7">'
            f'<strong>Zero-Fee Same-Operator Kit Swap Issued:</strong> Code <code>{e(order.get("swap_credit_code", ""))}</code> '
            f'(${order["total_usd"]:.2f} equal-value swap on {e(order["machine_id"])}, 0% payment refund fee lost).'
            f'</div>'
        )
    elif order.get("defect_status") == "v2_reprint_queued":
        protection_banner = (
            f'<div style="margin-bottom:12px;padding:10px 12px;border-radius:10px;background:rgba(59,130,246,0.12);border:1px solid rgba(59,130,246,0.35);font-size:0.82rem;color:#93c5fd">'
            f'<strong>Free v2 Replacement Reprint Queued:</strong> Funded via Cardano ADA QA Bounty (0% fiat refund fee loss).'
            f'</div>'
        )
    elif order.get("defect_status") == "design_quarantined":
        protection_banner = (
            f'<div style="margin-bottom:12px;padding:10px 12px;border-radius:10px;background:rgba(249,115,22,0.14);border:1px solid rgba(249,115,22,0.4);font-size:0.82rem;color:#fed7aa">'
            f'<strong>CAD Design Defect Flagged (Operator Bond Protected):</strong> This design was quarantined for a v2 CAD fix. You qualify for a zero-fee v2 replacement reprint or equal-value kit swap.'
            f'</div>'
        )
    dkey = f"{'kit' if order.get('item_type') == 'kit' else 'single'}:{order.get('model_id', '')}"
    review_section = ""
    if paid:
        review_section = f"""
    <div class="ship-box" style="margin-top:14px">
      <div class="ship-box-title">Verified Delivery Printability &amp; Fit Review</div>
      <div style="font-size:0.78rem;color:var(--text-2);margin-bottom:10px">Rate how cleanly this part printed and whether it fit/worked as described. 3+ positive verified reviews promote this design to <strong>Verified Fit</strong>.</div>
      <form id="trackReviewForm" style="display:grid;gap:8px">
        <div class="field-grid">
          <div><label class="f-lbl">Print Quality (1-5)</label><select id="trPrint"><option value="5">5 - Flawless</option><option value="4">4 - Good</option><option value="3">3 - Acceptable</option><option value="2">2 - Rough</option><option value="1">1 - Defective</option></select></div>
          <div><label class="f-lbl">Design Fit &amp; Function (1-5)</label><select id="trFit"><option value="5">5 - Perfect Fit</option><option value="4">4 - Fits Well</option><option value="3">3 - Tight/Loose</option><option value="2">2 - Poor Fit</option><option value="1">1 - Does Not Work</option></select></div>
        </div>
        <select id="trWorked"><option value="1">Worked as Described: Yes</option><option value="0">Worked as Described: No (needs v2 CAD fix or reprint)</option></select>
        <input id="trNotes" type="text" placeholder="Optional note (tolerances, thread fit, strength, material feedback...)" />
        <button class="btn btn-cta btn-sm" type="submit">Submit Verified Delivery Review</button>
        <div id="trMsg" style="font-size:0.78rem;color:#6ee7b7"></div>
      </form>
      <script>
        document.getElementById('trackReviewForm').addEventListener('submit', async function(ev) {{
          ev.preventDefault();
          var msg = document.getElementById('trMsg');
          try {{
            var r = await fetch('/api/designs/reviews', {{
              method: 'POST',
              headers: {{'Content-Type': 'application/json'}},
              body: JSON.stringify({{
                design_key: {json.dumps(dkey)},
                order_id: {json.dumps(order['order_id'])},
                reviewer_role: 'buyer',
                reviewer_name: {json.dumps(order.get('buyer_name') or 'Verified Buyer')},
                print_score: parseInt(document.getElementById('trPrint').value, 10),
                fit_score: parseInt(document.getElementById('trFit').value, 10),
                worked: document.getElementById('trWorked').value === '1',
                material_used: {json.dumps(order.get('material') or 'PETG')},
                layer_height: {json.dumps(order.get('layer_height') or '0.20')},
                notes: document.getElementById('trNotes').value
              }})
            }});
            var j = await r.json();
            if (!r.ok) throw new Error(j.error || 'Review failed');
            msg.textContent = 'Verified review recorded! Current tier: ' + j.verification.tier_label + ' (Cardano hash: ' + j.cardano_review_hash.slice(0, 14) + '...)';
          }} catch (err) {{
            msg.style.color = '#fca5a5';
            msg.textContent = err.message;
          }}
        }});
      </script>
    </div>
    <details class="proof-drawer" style="margin-top:12px">
      <summary>Need help? Report Item Not Received or Defective Part (Zero-Fee Replacement)</summary>
      <form id="trackDisputeForm" style="display:grid;gap:8px;margin-top:10px">
        <select id="tdKind">
          <option value="print_defect">Defective Print Quality (layer shift, broken, wrong material)</option>
          <option value="design_defect">CAD Design / Fit Problem (threads bind, wrong clearance)</option>
          <option value="transit_damage">Damaged in Carrier Transit ($100 USPS insurance)</option>
          <option value="not_received">Item Not Received (checked against carrier delivery scan)</option>
        </select>
        <input id="tdReason" type="text" placeholder="Describe the issue clearly..." required />
        <input id="tdEvidence" type="text" placeholder="Optional photo URL or measurement note (e.g. thread OD 1.2mm tight)" />
        <button class="btn btn-danger btn-sm" type="submit">Open 48h Operator Resolution Window</button>
        <div id="tdMsg" style="font-size:0.78rem;color:#fed7aa"></div>
      </form>
      <script>
        document.getElementById('trackDisputeForm').addEventListener('submit', async function(ev) {{
          ev.preventDefault();
          var msg = document.getElementById('tdMsg');
          try {{
            var r = await fetch('/api/orders/{e(order["order_id"])}/dispute', {{
              method: 'POST',
              headers: {{'Content-Type': 'application/json'}},
              body: JSON.stringify({{
                kind: document.getElementById('tdKind').value,
                reason: document.getElementById('tdReason').value,
                evidence: document.getElementById('tdEvidence').value
              }})
            }});
            var j = await r.json();
            if (!r.ok) throw new Error(j.error || 'Could not submit issue');
            msg.textContent = j.resolution;
          }} catch (err) {{
            msg.style.color = '#fca5a5';
            msg.textContent = err.message;
          }}
        }});
      </script>
    </details>"""
    return f"""<!doctype html>
<html lang="en"><head><meta charset="utf-8"/><meta name="viewport" content="width=device-width,initial-scale=1"/>
<title>Order {e(order['order_id'])} - Adosia Space Fab</title>
<link rel="icon" href="/favicon.ico" sizes="any"/>
<link rel="icon" type="image/png" sizes="32x32" href="/assets/favicon-32x32.png"/>
<link rel="apple-touch-icon" sizes="180x180" href="/apple-touch-icon.png"/>
<link rel="stylesheet" href="/styles.css"/></head>
<body style="display:flex;align-items:center;justify-content:center;min-height:100vh;padding:20px">
  <div class="panel" style="max-width:620px;width:100%">
    <div style="display:flex;justify-content:space-between;align-items:center;gap:12px;margin-bottom:16px">
      <div class="brand-wrap">
        <img class="brand-emblem" src="/assets/adosia-icon.png" alt="Adosia"/>
        <div>
          <img src="/assets/adosia-wordmark-white.png" alt="Adosia" style="height:15px;display:block;margin-bottom:3px"/>
          <div class="brand-sub">Order <strong class="mono" style="color:var(--text)">{e(order['order_id'])}</strong> &middot; Settled via {'Visa / Card' if order.get('payment_rail') == 'stripe_card' else 'riverArk USD'}</div>
        </div>
      </div>
      <span class="badge green num">${order['total_usd']:.2f} USD</span>
    </div>
    {protection_banner}
    <div class="stepper">
      <div class="step {'done' if paid else 'active'}">1. USD Paid</div>
      <div class="step {'done' if shipped else ('active' if printing else '')}">2. 3D Printing</div>
      <div class="step {'done' if shipped else ''}">3. Shipped</div>
      <div class="step {'done' if shipped else ''}">4. CIP-68 Proof</div>
    </div>
    <div class="order-body-grid">
      <div class="ship-box">
        <div class="ship-box-title">Part &amp; Print Specs</div>
        <div><strong>{e(order['model_name'])}</strong> &times; {order['quantity']}</div>
        <div style="color:var(--text-2)">{e(order['material'])} ({e(order.get('color','obsidian'))}) &middot; {e(order.get('layer_height','0.20'))}mm &middot; {order.get('infill_pct',20)}% infill</div>
      </div>
      <div class="ship-box">
        <div class="ship-box-title">Carrier Tracking</div>
        <div>{track_block}</div>
        <div style="color:var(--text-2);margin-top:4px">Fulfilled by <strong>{e(printer.get('display_name', order['machine_id']))}</strong> ({printer.get('bond_ada', 0)} ADA bonded)</div>
      </div>
    </div>
    {review_section}
    <div style="margin-top:18px;display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:10px">
      <span style="display:inline-flex;align-items:center;gap:6px;font-size:0.74rem;color:var(--text-3)">
        <img src="/assets/riverark-mark.png" alt="riverArk" style="width:15px;height:15px;border-radius:50%"/>
        Powered by riverArk + Cardano ADA Bonds
      </span>
      <a href="/" class="btn btn-secondary btn-sm">Back to Marketplace</a>
    </div>
  </div>
</body></html>"""


def render_packing_slip_html(order: Dict[str, Any], track_url: str) -> str:
    e = html.escape
    parts = json.loads(order.get("parts_json") or "[]")
    parts_html = ""
    if parts:
        rows = "".join(
            f'<li style="margin:4px 0">&#9744; <strong>{int(p.get("quantity", 1))}&times; {e(p.get("name", ""))}</strong>'
            f' <span class="muted">({e(p.get("filename", ""))})</span></li>'
            for p in parts
        )
        parts_html = f'<div class="lbl" style="margin-top:14px">QC Parts Checklist</div><ul style="list-style:none;padding:0;margin:6px 0 0">{rows}</ul>'
    return f"""<!doctype html>
<html lang="en"><head><meta charset="utf-8"/><title>ADOSIA SPACE FAB - Packing Slip {e(order['order_id'])}</title>
<link rel="icon" type="image/png" href="/assets/adosia-icon.png"/>
<style>
  body{{font-family:-apple-system,BlinkMacSystemFont,sans-serif;color:#111;max-width:560px;margin:24px auto;padding:24px;border:2px solid #111;border-radius:12px}}
  h1{{margin:0 0 4px;font-size:1.35rem}} .muted{{color:#555;font-size:0.86rem}}
  .grid{{display:grid;grid-template-columns:1fr 1fr;gap:16px;margin:18px 0;padding:14px 0;border-top:1px solid #ddd;border-bottom:1px solid #ddd}}
  .lbl{{font-size:0.72rem;text-transform:uppercase;letter-spacing:0.06em;color:#666;font-weight:700;margin-bottom:4px}}
  @media print{{.no-print{{display:none}} body{{border:none;margin:0}}}}
</style></head>
<body>
  <div style="display:flex;justify-content:space-between;align-items:center;gap:12px">
    <div>
      <div style="display:flex;align-items:center;gap:10px;margin-bottom:4px">
        <img src="/assets/adosia-wordmark-dark.png" alt="ADOSIA SPACE FAB" style="height:22px;display:block"/>
        <span style="font-size:0.72rem;font-weight:800;letter-spacing:0.1em;padding:2px 7px;border:1.5px solid #111;border-radius:5px">SPACE FAB</span>
      </div>
      <div class="muted">Packing Slip &middot; Non-Custodial riverArk USD Fulfillment</div>
    </div>
    <div style="text-align:right;font-family:monospace;font-weight:700;font-size:1.08rem">{e(order['order_id'])}</div>
  </div>
  <div class="grid">
    <div><div class="lbl">Ship To</div><strong>{e(order['buyer_name'])}</strong><br/>{e(order.get('shipping_address') or 'Address on file')}<br/>ZIP: {e(order.get('shipping_zip') or '')}</div>
    <div><div class="lbl">Fulfilled By</div><strong>{e(order['machine_id'])}</strong><br/>Shipping: {e((order.get('shipping_method') or 'usps_ground').replace('_',' ').upper())}<br/>Total Paid: <strong>${order['total_usd']:.2f} USD</strong></div>
  </div>
  <div class="lbl">{'Multi-Part 3D Kit' if order.get('item_type') == 'kit' else '3D Printed Part'}</div>
  <div style="font-size:1rem;font-weight:700">{e(order['model_name'])} &times; {order['quantity']}</div>
  <div class="muted">{e(order['material'])} ({e(order.get('color','obsidian'))}) &middot; {e(order.get('layer_height','0.20'))}mm layer &middot; {order.get('infill_pct',20)}% infill &middot; {order['filament_grams']}g</div>
  {parts_html}
  <div style="margin-top:20px;display:flex;align-items:center;gap:16px">
    <canvas id="slipQr" width="110" height="110"></canvas>
    <div class="muted"><strong>Scan for live shipping status &amp; Cardano CIP-68 operator proof</strong><br/><code>{e(track_url)}</code></div>
  </div>
  <div class="no-print" style="margin-top:20px"><button onclick="window.print()" style="padding:10px 18px;font-weight:700;cursor:pointer">Print Packing Slip</button></div>
  <script src="/riverark-qr.js"></script>
  <script>window.riverarkQR.draw(document.getElementById('slipQr'), {json.dumps(track_url)});</script>
</body></html>"""


def render_shipping_label_html(order: Dict[str, Any], printer: Dict[str, Any], track_url: str) -> str:
    """Printable 4x6 eBay-style thermal/PDF shipping label with parcel weight, box tier, and tracking barcode."""
    e = html.escape
    carrier = (order.get("carrier") or ("UPS" if "ups" in (order.get("shipping_method") or "") else "USPS")).upper()
    method_label = (order.get("shipping_method") or "usps_ground").replace("_", " ").upper()
    tracking = order.get("tracking_number") or f"940011189922{order['order_id'][-6:]}"
    parcel_oz = round((float(order.get("filament_grams") or 50.0) + 95.0) / 28.3495, 1)
    from_name = printer.get("display_name") or order.get("machine_id") or "Adosia Bonded Node"
    from_region = printer.get("region_code") or "US-EAST"
    return f"""<!doctype html>
<html lang="en"><head><meta charset="utf-8"/><title>4x6 Shipping Label {e(order['order_id'])}</title>
<link rel="icon" type="image/png" href="/assets/adosia-icon.png"/>
<style>
  @page {{ size: 4in 6in; margin: 0.12in; }}
  body {{ font-family: -apple-system, BlinkMacSystemFont, "Helvetica Neue", Arial, sans-serif; color: #000; background: #f3f4f6; margin: 0; padding: 20px; display: flex; flex-direction: column; align-items: center; gap: 14px; }}
  .label {{ width: 4in; min-height: 6in; background: #fff; border: 2.5px solid #000; box-sizing: border-box; display: flex; flex-direction: column; }}
  .top-band {{ display: grid; grid-template-columns: 0.9in 1fr; border-bottom: 3px solid #000; }}
  .class-box {{ border-right: 3px solid #000; font-size: 2.6rem; font-weight: 900; display: grid; place-items: center; padding: 8px 0; }}
  .postage {{ padding: 8px 10px; font-size: 0.68rem; line-height: 1.35; display: flex; justify-content: space-between; align-items: center; }}
  .service-bar {{ border-bottom: 3px solid #000; text-align: center; font-weight: 900; font-size: 0.95rem; letter-spacing: 0.05em; padding: 6px; }}
  .addr-from {{ padding: 8px 12px; font-size: 0.72rem; line-height: 1.35; border-bottom: 1.5px solid #000; }}
  .addr-to {{ padding: 14px 16px; font-size: 1rem; font-weight: 700; line-height: 1.35; flex: 1; }}
  .addr-to small {{ display: block; font-size: 0.65rem; text-transform: uppercase; letter-spacing: 0.08em; color: #444; margin-bottom: 4px; }}
  .track-band {{ border-top: 3px solid #000; border-bottom: 3px solid #000; padding: 10px 12px; text-align: center; }}
  .track-title {{ font-size: 0.72rem; font-weight: 800; letter-spacing: 0.08em; margin-bottom: 6px; }}
  .barcode {{ height: 48px; background: repeating-linear-gradient(90deg, #000 0 2px, #fff 2px 4px, #000 4px 7px, #fff 7px 8px, #000 8px 9px, #fff 9px 12px); margin: 4px 10px; }}
  .track-num {{ font-family: ui-monospace, monospace; font-weight: 800; font-size: 0.88rem; letter-spacing: 0.06em; margin-top: 4px; }}
  .foot-band {{ padding: 8px 12px; display: flex; align-items: center; justify-content: space-between; gap: 10px; font-size: 0.66rem; }}
  @media print {{ body {{ background: #fff; padding: 0; }} .no-print {{ display: none; }} }}
</style></head>
<body>
  <div class="label">
    <div class="top-band">
      <div class="class-box">{'P' if 'PRIORITY' in method_label else 'G'}</div>
      <div class="postage">
        <div><strong>{e(carrier)} COMMERCIAL</strong><br/>WT: {parcel_oz} OZ ({round(float(order.get('filament_grams') or 50.0) + 95.0)}g)<br/>ORDER: {e(order['order_id'])}</div>
        <img src="/assets/adosia-wordmark-dark.png" alt="Adosia" style="height:15px"/>
      </div>
    </div>
    <div class="service-bar">{e(carrier)} {e(method_label)} &middot; $100 CARRIER INSURANCE</div>
    <div class="addr-from">
      <strong>FROM:</strong> {e(from_name)} ({e(order['machine_id'])})<br/>
      ADOSIA BONDED HUB - REGION {e(from_region)}
    </div>
    <div class="addr-to">
      <small>SHIP TO:</small>
      {e(order['buyer_name']).upper()}<br/>
      {e(order.get('shipping_address') or 'ADDRESS ON FILE').upper()}<br/>
      ZIP {e(order.get('shipping_zip') or '')}
    </div>
    <div class="track-band">
      <div class="track-title">{e(carrier)} TRACKING # (EBAY-GRADE PROOF OF DELIVERY)</div>
      <div class="barcode"></div>
      <div class="track-num">{e(tracking)}</div>
    </div>
    <div class="foot-band">
      <div>
        <strong>CONTENTS:</strong> {e(order['model_name'])} (x{order['quantity']})<br/>
        <strong>MAT:</strong> {e(order['material'])} &middot; <strong>CIP-68:</strong> {e(order['machine_id'])}<br/>
        Scan QR for live carrier proof &amp; delivery review
      </div>
      <canvas id="lblQr" width="64" height="64"></canvas>
    </div>
  </div>
  <div class="no-print" style="display:flex;gap:10px">
    <button onclick="window.print()" style="padding:10px 18px;font-weight:700;cursor:pointer;border-radius:8px;border:1px solid #111;background:#111;color:#fff">Print 4x6 Thermal Label</button>
    <a href="/api/orders/{e(order['order_id'])}/packing-slip" style="padding:10px 16px;font-weight:700;text-decoration:none;border-radius:8px;border:1px solid #111;color:#111;background:#fff">Open Packing Slip</a>
  </div>
  <script src="/riverark-qr.js"></script>
  <script>window.riverarkQR.draw(document.getElementById('lblQr'), {json.dumps(track_url)});</script>
</body></html>"""


def run_server(
    host: str = "127.0.0.1",
    port: int = 8787,
    data_dir: Path = Path("data"),
    models_dir: Optional[Path] = None,
    ada_usd: float = DEFAULT_ADA_USD,
) -> ThreadingHTTPServer:
    app = SpaceFabApp(data_dir=data_dir, models_dir=models_dir, ada_usd=ada_usd)
    server = ThreadingHTTPServer((host, port), make_handler(app))
    server.app = app  # type: ignore[attr-defined]
    return server
