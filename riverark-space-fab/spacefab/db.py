"""SQLite persistence for ADA-bonded printers, riverArk USD orders, and Cardano attestations."""

from __future__ import annotations

import json
import os
import sqlite3
import threading
import time
from pathlib import Path
from typing import Any, Dict, List, Optional

from .cardano_bond import (
    COOLDOWN_SECONDS,
    DEFAULT_ADA_USD,
    LOVELACE_PER_ADA,
    MIN_BOND_ADA,
    compute_order_cap_usd,
    moonpay_ada_topup_url,
)
from .slicer import ALL_MATERIALS, BASE_HANDLING_USD

MIN_PRICE_MULTIPLIER = 0.70
MAX_PRICE_MULTIPLIER = 1.50
ALLOWED_TURNAROUND_HOURS = (24, 48, 72)


def clamp_price_multiplier(raw: Any) -> float:
    try:
        val = float(raw)
    except Exception:
        val = 1.0
    return round(max(MIN_PRICE_MULTIPLIER, min(MAX_PRICE_MULTIPLIER, val)), 2)


def clamp_turnaround_hours(raw: Any) -> int:
    try:
        hrs = int(round(float(raw)))
    except Exception:
        hrs = 48
    if hrs <= 24:
        return 24
    if hrs <= 48:
        return 48
    return 72


def compute_slash_multiplier(price_multiplier: float, turnaround_hours: int) -> float:
    """Dynamic Cardano ADA bond slash exposure.

    Cheaper underbidders (price_multiplier < 1.0) and tighter ship-by SLAs (24h/48h)
    rank higher for orders AND post higher slash exposure if they miss their deadline,
    incentivizing honest capacity/pricing and punishing flaky race-to-the-bottom bids.
    """
    pm = clamp_price_multiplier(price_multiplier)
    ta = clamp_turnaround_hours(turnaround_hours)
    mult = 2.0
    if pm < 1.0:
        # Up to +1.20x additional slash risk at the 0.70x floor (3.20x total before SLA bonus)
        mult += (1.0 - pm) * 4.0
    if ta <= 24:
        mult += 0.25
    elif ta <= 48:
        mult += 0.10
    return round(mult, 2)


def estimate_transit_hours(
    printer_region: str,
    printer_postal: str,
    buyer_region: str,
    buyer_zip: str = "",
) -> int:
    """Estimate carrier transit hours from region and postal prefix proximity."""
    p_reg = str(printer_region or "US-EAST").strip().upper()
    p_pref = p_reg.split("-")[0]
    b_pref = str(buyer_region or "US").strip().upper().split("-")[0]
    p_zip = "".join(ch for ch in str(printer_postal or "").upper() if ch.isalnum())
    b_zip = "".join(ch for ch in str(buyer_zip or "").upper() if ch.isalnum())

    if b_pref == "ANY":
        return 48
    if p_pref == b_pref:
        if p_zip and b_zip and p_zip[:2] == b_zip[:2]:
            return 24  # Local metro / same postal zone (1-day ground)
        if p_zip and b_zip and p_zip[:1] == b_zip[:1]:
            return 36  # Same regional hub
        return 48      # Domestic standard ground
    if {p_pref, b_pref} <= {"EU", "UK"}:
        return 72      # Cross-channel EU <-> UK
    if {p_pref, b_pref} <= {"US", "CA"}:
        return 84      # Cross-border US <-> Canada
    return 120         # Intercontinental transit


def normalize_supported_materials(raw: Any, allow_default: bool = True) -> List[str]:
    """Validate and canonicalize a printer's supported filament list."""
    items: List[str] = []
    if isinstance(raw, str):
        stripped = raw.strip()
        if stripped.startswith("["):
            try:
                parsed = json.loads(stripped)
                if isinstance(parsed, list):
                    items = [str(x).strip().upper() for x in parsed]
            except Exception:
                items = [x.strip().upper() for x in stripped.split(",")]
        elif stripped:
            items = [x.strip().upper() for x in stripped.split(",")]
    elif isinstance(raw, (list, tuple, set)):
        items = [str(x).strip().upper() for x in raw]

    valid = [m for m in ALL_MATERIALS if m in set(items)]
    if not valid:
        if allow_default:
            return list(ALL_MATERIALS)
        raise ValueError(
            f"Select at least one supported material ({', '.join(ALL_MATERIALS)})."
        )
    return valid

SCHEMA_SQL = """
CREATE TABLE IF NOT EXISTS printers (
    machine_id TEXT PRIMARY KEY,
    display_name TEXT NOT NULL,
    region_code TEXT NOT NULL,
    operator_pkh TEXT NOT NULL,
    stake_key_hash TEXT NOT NULL DEFAULT '',
    cip68_asset_id TEXT NOT NULL DEFAULT '',
    bond_lovelace INTEGER NOT NULL,
    jobs_completed INTEGER NOT NULL DEFAULT 0,
    jobs_missed INTEGER NOT NULL DEFAULT 0,
    attestation_nonce INTEGER NOT NULL DEFAULT 0,
    last_attestation_hash TEXT NOT NULL DEFAULT '',
    status TEXT NOT NULL DEFAULT 'Active',
    cooldown_unlock_at INTEGER,
    riverark_api_key TEXT NOT NULL DEFAULT '',
    riverark_base_url TEXT NOT NULL DEFAULT 'https://ark.riverark.io',
    printer_driver TEXT NOT NULL DEFAULT 'sim',
    printer_model TEXT NOT NULL DEFAULT 'Bambu Lab X1C',
    printer_endpoint TEXT NOT NULL DEFAULT '',
    printer_api_key TEXT NOT NULL DEFAULT '',
    bambu_serial TEXT NOT NULL DEFAULT '',
    bambu_access_code TEXT NOT NULL DEFAULT '',
    created_at INTEGER NOT NULL
);

CREATE TABLE IF NOT EXISTS orders (
    order_id TEXT PRIMARY KEY,
    model_id TEXT NOT NULL,
    model_name TEXT NOT NULL,
    item_type TEXT NOT NULL DEFAULT 'single',
    parts_json TEXT NOT NULL DEFAULT '[]',
    material TEXT NOT NULL,
    color TEXT NOT NULL DEFAULT 'obsidian',
    layer_height TEXT NOT NULL DEFAULT '0.20',
    infill_pct INTEGER NOT NULL DEFAULT 20,
    supports INTEGER NOT NULL DEFAULT 0,
    quantity INTEGER NOT NULL,
    total_usd REAL NOT NULL,
    shipping_method TEXT NOT NULL DEFAULT 'usps_ground',
    shipping_usd REAL NOT NULL DEFAULT 5.25,
    filament_grams REAL NOT NULL,
    print_hours REAL NOT NULL,
    machine_id TEXT NOT NULL,
    buyer_name TEXT NOT NULL DEFAULT '',
    shipping_address TEXT NOT NULL DEFAULT '',
    shipping_zip TEXT NOT NULL DEFAULT '',
    trade_no TEXT NOT NULL,
    invoice_ref TEXT NOT NULL DEFAULT '',
    bolt11 TEXT NOT NULL DEFAULT '',
    provider_invoice_id TEXT NOT NULL DEFAULT '',
    quote_expiration TEXT NOT NULL DEFAULT '',
    quote_expires_at INTEGER NOT NULL DEFAULT 0,
    sandbox INTEGER NOT NULL DEFAULT 1,
    payment_status TEXT NOT NULL DEFAULT 'pending',
    fulfillment_status TEXT NOT NULL DEFAULT 'awaiting_payment',
    carrier TEXT NOT NULL DEFAULT '',
    tracking_number TEXT NOT NULL DEFAULT '',
    print_job_id TEXT NOT NULL DEFAULT '',
    ship_deadline_at INTEGER NOT NULL DEFAULT 0,
    paid_at INTEGER,
    shipped_at INTEGER,
    created_at INTEGER NOT NULL,
    FOREIGN KEY(machine_id) REFERENCES printers(machine_id)
);

CREATE TABLE IF NOT EXISTS attestations (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    machine_id TEXT NOT NULL,
    order_id TEXT NOT NULL,
    kind TEXT NOT NULL,
    nonce INTEGER NOT NULL,
    payload_json TEXT NOT NULL,
    created_at INTEGER NOT NULL
);

CREATE TABLE IF NOT EXISTS design_reviews (
    id INTEGER PRIMARY KEY AUTOINCREMENT,
    design_key TEXT NOT NULL,
    order_id TEXT NOT NULL DEFAULT '',
    reviewer_role TEXT NOT NULL,
    reviewer_name TEXT NOT NULL,
    print_score INTEGER NOT NULL,
    fit_score INTEGER NOT NULL,
    worked INTEGER NOT NULL DEFAULT 1,
    material_used TEXT NOT NULL DEFAULT 'PETG',
    layer_height TEXT NOT NULL DEFAULT '0.20',
    notes TEXT NOT NULL DEFAULT '',
    is_first_print_test INTEGER NOT NULL DEFAULT 0,
    bounty_ada REAL NOT NULL DEFAULT 0.0,
    cardano_review_hash TEXT NOT NULL DEFAULT '',
    created_at INTEGER NOT NULL
);
CREATE INDEX IF NOT EXISTS idx_design_reviews_key ON design_reviews(design_key);

CREATE TABLE IF NOT EXISTS design_status (
    design_key TEXT PRIMARY KEY,
    quarantined INTEGER NOT NULL DEFAULT 0,
    quarantine_reason TEXT NOT NULL DEFAULT '',
    flagged_by TEXT NOT NULL DEFAULT '',
    revision_version INTEGER NOT NULL DEFAULT 1,
    first_print_bounty_ada REAL NOT NULL DEFAULT 5.0,
    updated_at INTEGER NOT NULL
);

CREATE TABLE IF NOT EXISTS users (
    user_id TEXT PRIMARY KEY,
    email TEXT UNIQUE NOT NULL,
    display_name TEXT NOT NULL DEFAULT '',
    avatar_url TEXT NOT NULL DEFAULT '',
    auth_provider TEXT NOT NULL DEFAULT 'magic_link',
    roles_json TEXT NOT NULL DEFAULT '["buyer"]',
    default_designer_handle TEXT NOT NULL DEFAULT '',
    cardano_address TEXT NOT NULL DEFAULT '',
    operator_pkh TEXT NOT NULL DEFAULT '',
    created_at INTEGER NOT NULL,
    last_login_at INTEGER NOT NULL
);

CREATE TABLE IF NOT EXISTS magic_links (
    token_hash TEXT PRIMARY KEY,
    email TEXT NOT NULL,
    display_name TEXT NOT NULL DEFAULT '',
    intended_role TEXT NOT NULL DEFAULT 'buyer',
    expires_at INTEGER NOT NULL,
    used_at INTEGER,
    created_at INTEGER NOT NULL
);

CREATE TABLE IF NOT EXISTS search_misses (
    query_norm TEXT PRIMARY KEY,
    sample_query TEXT NOT NULL,
    miss_count INTEGER NOT NULL DEFAULT 1,
    last_seen_at INTEGER NOT NULL
);
"""


class SpaceFabDB:
    def __init__(self, db_path: Path, ada_usd: float = DEFAULT_ADA_USD):
        self.db_path = Path(db_path)
        self.db_path.parent.mkdir(parents=True, exist_ok=True)
        self.ada_usd = ada_usd
        self._lock = threading.Lock()
        self._init_schema()
        self._seed_demo_printers()

    def _connect(self) -> sqlite3.Connection:
        conn = sqlite3.connect(str(self.db_path))
        conn.row_factory = sqlite3.Row
        return conn

    def _init_schema(self) -> None:
        with self._lock, self._connect() as conn:
            conn.executescript(SCHEMA_SQL)
            # Forward-compatible column migrations for existing local SQLite databases
            self._ensure_columns(
                conn,
                "printers",
                {
                    "printer_model": "TEXT NOT NULL DEFAULT 'Bambu Lab X1C'",
                    "bambu_serial": "TEXT NOT NULL DEFAULT ''",
                    "bambu_access_code": "TEXT NOT NULL DEFAULT ''",
                    "stripe_account_id": "TEXT NOT NULL DEFAULT ''",
                    "accepts_card": "INTEGER NOT NULL DEFAULT 1",
                    "royalty_wallet_address": "TEXT NOT NULL DEFAULT ''",
                    "royalty_wallet_ada": "REAL NOT NULL DEFAULT 125.0",
                    "supported_materials_json": 'TEXT NOT NULL DEFAULT \'["PLA","PETG","ABS","ASA","TPU"]\'',
                    "owner_user_id": "TEXT NOT NULL DEFAULT ''",
                    "price_multiplier": "REAL NOT NULL DEFAULT 1.0",
                    "turnaround_hours": "INTEGER NOT NULL DEFAULT 48",
                    "postal_code": "TEXT NOT NULL DEFAULT ''",
                    "onchain_synced_at": "INTEGER NOT NULL DEFAULT 0",
                },
            )
            self._ensure_columns(
                conn,
                "orders",
                {
                    "color": "TEXT NOT NULL DEFAULT 'obsidian'",
                    "layer_height": "TEXT NOT NULL DEFAULT '0.20'",
                    "infill_pct": "INTEGER NOT NULL DEFAULT 20",
                    "supports": "INTEGER NOT NULL DEFAULT 0",
                    "shipping_method": "TEXT NOT NULL DEFAULT 'usps_ground'",
                    "shipping_usd": "REAL NOT NULL DEFAULT 5.25",
                    "shipping_address": "TEXT NOT NULL DEFAULT ''",
                    "item_type": "TEXT NOT NULL DEFAULT 'single'",
                    "parts_json": "TEXT NOT NULL DEFAULT '[]'",
                    "rescued_from": "TEXT NOT NULL DEFAULT ''",
                    "refund_reference": "TEXT NOT NULL DEFAULT ''",
                    "payment_rail": "TEXT NOT NULL DEFAULT 'riverark'",
                    "stripe_payment_intent_id": "TEXT NOT NULL DEFAULT ''",
                    "designer_handle": "TEXT NOT NULL DEFAULT 'RiverArk Official'",
                    "designer_address": "TEXT NOT NULL DEFAULT ''",
                    "designer_pkh": "TEXT NOT NULL DEFAULT ''",
                    "royalty_ada": "REAL NOT NULL DEFAULT 0.0",
                    "oracle_fee_ada": "REAL NOT NULL DEFAULT 0.5",
                    "defect_status": "TEXT NOT NULL DEFAULT ''",
                    "swap_credit_code": "TEXT NOT NULL DEFAULT ''",
                    "carrier_status": "TEXT NOT NULL DEFAULT ''",
                    "dispute_status": "TEXT NOT NULL DEFAULT ''",
                    "dispute_kind": "TEXT NOT NULL DEFAULT ''",
                    "dispute_reason": "TEXT NOT NULL DEFAULT ''",
                    "dispute_evidence": "TEXT NOT NULL DEFAULT ''",
                    "buyer_region": "TEXT NOT NULL DEFAULT 'US'",
                    "royalty_splits_json": "TEXT NOT NULL DEFAULT '[]'",
                    "royalty_tx_chunks_json": "TEXT NOT NULL DEFAULT '[]'",
                    "buyer_user_id": "TEXT NOT NULL DEFAULT ''",
                    "price_multiplier": "REAL NOT NULL DEFAULT 1.0",
                    "turnaround_hours": "INTEGER NOT NULL DEFAULT 48",
                    "slash_multiplier": "REAL NOT NULL DEFAULT 2.0",
                    "est_delivery_days": "INTEGER NOT NULL DEFAULT 4",
                    "released_from": "TEXT NOT NULL DEFAULT ''",
                    "ra_creator_fee_waiver_usd": "REAL NOT NULL DEFAULT 0.0",
                },
            )
            self._ensure_columns(
                conn,
                "users",
                {
                    "badge_icon_url": "TEXT NOT NULL DEFAULT ''",
                },
            )

    @staticmethod
    def _ensure_columns(conn: sqlite3.Connection, table: str, cols: Dict[str, str]) -> None:
        existing = {r[1] for r in conn.execute(f"PRAGMA table_info({table})").fetchall()}
        for col, ddl in cols.items():
            if col not in existing:
                conn.execute(f"ALTER TABLE {table} ADD COLUMN {col} {ddl}")

    def _seed_demo_printers(self) -> None:
        with self._lock, self._connect() as conn:
            count = conn.execute("SELECT COUNT(*) FROM printers").fetchone()[0]
            if count > 0:
                return
            now = int(time.time())
            seeds = [
                (
                    "ADOSIA-PRINTER-01",
                    "Miami Bambu Lab X1C Node",
                    "US-EAST",
                    "11111111111111111111111111111111111111111111111111111111",
                    "22222222222222222222222222222222222222222222222222222222",
                    "000643b0a1b2c3d4e5f60718293a4b5c6d7e8f90a1b2c3d4e5f60718",
                    500 * LOVELACE_PER_ADA,
                    14,
                    0,
                    14,
                    "Active",
                    "Bambu Lab X1C",
                    json.dumps(["PLA", "PETG", "ABS", "ASA", "TPU"]),
                    0.92,
                    24,
                    "33101",
                    now,
                ),
                (
                    "ADOSIA-PRINTER-02",
                    "Austin Prusa MK4S Farm",
                    "US-CENTRAL",
                    "aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa",
                    "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb",
                    "000643b0f1e2d3c4b5a69788796a5b4c3d2e1f00f1e2d3c4b5a69788",
                    1200 * LOVELACE_PER_ADA,
                    52,
                    0,
                    52,
                    "Active",
                    "Prusa MK4S",
                    json.dumps(["PLA", "PETG", "TPU"]),
                    1.00,
                    48,
                    "78701",
                    now,
                ),
                (
                    "ADOSIA-EU-01",
                    "Berlin Bambu Lab X1C Studio",
                    "EU-CENTRAL",
                    "cccccccccccccccccccccccccccccccccccccccccccccccccccccccc",
                    "dddddddddddddddddddddddddddddddddddddddddddddddddddddddd",
                    "000643b0c1d2e3f4a5b6c7d8e9f0a1b2c3d4e5f6a7b8c9d0e1f2a3b4",
                    900 * LOVELACE_PER_ADA,
                    38,
                    0,
                    38,
                    "Active",
                    "Bambu Lab X1C",
                    json.dumps(["PLA", "PETG", "ABS", "ASA", "TPU"]),
                    0.95,
                    24,
                    "10115",
                    now,
                ),
                (
                    "ADOSIA-UK-01",
                    "London Bambu Lab P1S Node",
                    "UK",
                    "eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee",
                    "ffffffffffffffffffffffffffffffffffffffffffffffffffffffff",
                    "000643b0e1f2a3b4c5d6e7f8a9b0c1d2e3f4a5b6c7d8e9f0a1b2c3d4",
                    700 * LOVELACE_PER_ADA,
                    24,
                    0,
                    24,
                    "Active",
                    "Bambu Lab P1S",
                    json.dumps(["PLA", "PETG", "ABS", "ASA", "TPU"]),
                    1.05,
                    48,
                    "SW1A",
                    now,
                ),
            ]
            conn.executemany(
                """
                INSERT INTO printers (
                    machine_id, display_name, region_code, operator_pkh,
                    stake_key_hash, cip68_asset_id, bond_lovelace,
                    jobs_completed, jobs_missed, attestation_nonce,
                    status, printer_model, supported_materials_json,
                    price_multiplier, turnaround_hours, postal_code, created_at
                ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                """,
                seeds,
            )

    def _enrich_printer(
        self,
        row: sqlite3.Row,
        active_unshipped_usd: float,
        active_queue_hours: float = 0.0,
        active_committed_royalty_ada: float = 0.0,
    ) -> Dict[str, Any]:
        d = dict(row)
        cap = compute_order_cap_usd(
            bond_lovelace=d["bond_lovelace"],
            ada_usd=self.ada_usd,
            jobs_completed=d["jobs_completed"],
            jobs_missed=d["jobs_missed"],
            status=d["status"],
        )
        available_usd = round(max(0.0, cap["max_active_usd"] - active_unshipped_usd), 2)
        has_live_key = bool(d.get("riverark_api_key"))
        has_bambu_code = bool(d.get("bambu_access_code"))
        # Never expose raw API / LAN secrets in public payloads
        d.pop("riverark_api_key", None)
        d.pop("printer_api_key", None)
        d.pop("bambu_access_code", None)
        d.update(cap)
        d["active_unshipped_usd"] = round(active_unshipped_usd, 2)
        d["active_queue_hours"] = round(float(active_queue_hours or 0.0), 1)
        d["available_cap_usd"] = available_usd
        d["price_multiplier"] = clamp_price_multiplier(d.get("price_multiplier", 1.0))
        d["turnaround_hours"] = clamp_turnaround_hours(d.get("turnaround_hours", 48))
        d["postal_code"] = str(d.get("postal_code") or "").strip().upper()
        d["slash_multiplier"] = compute_slash_multiplier(d["price_multiplier"], d["turnaround_hours"])
        d["has_live_riverark_key"] = has_live_key
        d["has_bambu_access_code"] = has_bambu_code
        d["staking_yield_enabled"] = bool(d.get("stake_key_hash"))
        d["accepts_card"] = bool(d.get("accepts_card", 1))
        d["has_live_stripe"] = bool(d.get("stripe_account_id"))
        rw_addr = str(d.get("royalty_wallet_address") or "").strip()
        if not rw_addr:
            rw_addr = f"addr1q9{d['operator_pkh'][:48]}royalty"
        d["royalty_wallet_address"] = rw_addr
        d["royalty_wallet_ada"] = round(float(d.get("royalty_wallet_ada", 125.0)), 2)
        committed_roy = round(float(active_committed_royalty_ada or 0.0), 2)
        d["committed_royalty_ada"] = committed_roy
        d["available_royalty_ada"] = round(max(0.0, d["royalty_wallet_ada"] - committed_roy), 2)
        onchain_ts = int(d.get("onchain_synced_at") or 0)
        d["onchain_synced_at"] = onchain_ts
        d["onchain_verified"] = onchain_ts > 0
        d["moonpay_topup_url"] = moonpay_ada_topup_url(rw_addr, default_usd=50)
        d["supported_materials"] = normalize_supported_materials(
            d.get("supported_materials_json"), allow_default=True
        )
        rails = ["riverArk USD" + (" (Live)" if has_live_key else " (Sandbox)")]
        if d["accepts_card"]:
            rails.append("Visa/Apple Pay" + (" (Stripe Live)" if d["has_live_stripe"] else " (Card Sandbox)"))
        d["settlement_rail"] = " + ".join(rails)
        return d

    def _active_queue_stats(self, conn: sqlite3.Connection, machine_id: str) -> tuple:
        row = conn.execute(
            """
            SELECT
                COALESCE(SUM(total_usd), 0.0),
                COALESCE(SUM(print_hours), 0.0),
                COALESCE(SUM(COALESCE(royalty_ada, 0.0) + COALESCE(oracle_fee_ada, 0.5) + 0.30), 0.0)
            FROM orders
            WHERE machine_id = ?
              AND payment_status = 'paid'
              AND fulfillment_status IN ('queued', 'printing')
            """,
            (machine_id,),
        ).fetchone()
        return float(row[0] or 0.0), float(row[1] or 0.0), float(row[2] or 0.0)

    def _active_unshipped_usd(self, conn: sqlite3.Connection, machine_id: str) -> float:
        usd, _, _ = self._active_queue_stats(conn, machine_id)
        return usd

    def list_printers(self) -> List[Dict[str, Any]]:
        with self._lock, self._connect() as conn:
            rows = conn.execute(
                "SELECT * FROM printers ORDER BY price_multiplier ASC, turnaround_hours ASC, jobs_completed DESC"
            ).fetchall()
            out = []
            for r in rows:
                usd, hrs, roy_ada = self._active_queue_stats(conn, r["machine_id"])
                out.append(self._enrich_printer(r, usd, hrs, roy_ada))
            return out

    def get_printer(self, machine_id: str, include_secrets: bool = False) -> Optional[Dict[str, Any]]:
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT * FROM printers WHERE machine_id = ?", (machine_id,)
            ).fetchone()
            if not row:
                return None
            unshipped, q_hrs, roy_ada = self._active_queue_stats(conn, machine_id)
            enriched = self._enrich_printer(row, unshipped, q_hrs, roy_ada)
            if include_secrets:
                enriched["riverark_api_key"] = row["riverark_api_key"]
                enriched["printer_api_key"] = row["printer_api_key"]
                enriched["bambu_access_code"] = row["bambu_access_code"]
            return enriched

    def upsert_printer(self, data: Dict[str, Any]) -> Dict[str, Any]:
        machine_id = str(data.get("machine_id") or "").strip().upper()
        if not machine_id:
            raise ValueError("machine_id is required.")
        bond_ada = float(data.get("bond_ada", 0))
        if bond_ada < MIN_BOND_ADA:
            raise ValueError(f"Initial ADA bond must be at least {int(MIN_BOND_ADA)} ADA.")

        now = int(time.time())
        bond_lovelace = int(round(bond_ada * LOVELACE_PER_ADA))
        display_name = str(data.get("display_name") or machine_id).strip()
        region_code = str(data.get("region_code") or "US-EAST").strip().upper()
        operator_pkh = str(data.get("operator_pkh") or ("0" * 56)).strip()
        stake_key_hash = str(data.get("stake_key_hash") or ("f" * 56)).strip()
        riverark_api_key = str(data.get("riverark_api_key") or "").strip()
        riverark_base_url = str(
            data.get("riverark_base_url") or "https://ark.riverark.io"
        ).strip()
        printer_driver = str(data.get("printer_driver") or "sim").strip().lower()
        printer_model = str(data.get("printer_model") or "Bambu Lab X1C").strip()
        printer_endpoint = str(data.get("printer_endpoint") or "").strip()
        printer_api_key = str(data.get("printer_api_key") or "").strip()
        bambu_serial = str(data.get("bambu_serial") or "").strip()
        bambu_access_code = str(data.get("bambu_access_code") or "").strip()
        stripe_account_id = str(data.get("stripe_account_id") or "").strip()
        accepts_card = 1 if data.get("accepts_card", True) else 0
        royalty_wallet_address = str(data.get("royalty_wallet_address") or "").strip()
        royalty_wallet_ada = float(data.get("royalty_wallet_ada", 125.0))
        owner_user_id = str(data.get("owner_user_id") or "").strip()
        price_multiplier = clamp_price_multiplier(data.get("price_multiplier", 1.0))
        turnaround_hours = clamp_turnaround_hours(data.get("turnaround_hours", 48))
        postal_code = str(data.get("postal_code") or "").strip().upper()[:16]
        raw_mats = data.get("supported_materials")
        if raw_mats is not None:
            supported_mats = normalize_supported_materials(raw_mats, allow_default=False)
        else:
            supported_mats = list(ALL_MATERIALS)
        supported_mats_json = json.dumps(supported_mats)

        with self._lock, self._connect() as conn:
            existing = conn.execute(
                "SELECT machine_id FROM printers WHERE machine_id = ?", (machine_id,)
            ).fetchone()
            if existing:
                conn.execute(
                    """
                    UPDATE printers
                    SET display_name = ?, region_code = ?, operator_pkh = ?,
                        stake_key_hash = ?, bond_lovelace = ?, status = 'Active',
                        riverark_api_key = CASE WHEN ? != '' THEN ? ELSE riverark_api_key END,
                        riverark_base_url = ?, printer_driver = ?, printer_model = ?,
                        printer_endpoint = ?,
                        printer_api_key = CASE WHEN ? != '' THEN ? ELSE printer_api_key END,
                        bambu_serial = ?,
                        bambu_access_code = CASE WHEN ? != '' THEN ? ELSE bambu_access_code END,
                        stripe_account_id = CASE WHEN ? != '' THEN ? ELSE stripe_account_id END,
                        accepts_card = ?,
                        royalty_wallet_address = CASE WHEN ? != '' THEN ? ELSE royalty_wallet_address END,
                        supported_materials_json = ?,
                        owner_user_id = CASE WHEN ? != '' THEN ? ELSE owner_user_id END,
                        price_multiplier = ?,
                        turnaround_hours = ?,
                        postal_code = CASE WHEN ? != '' THEN ? ELSE postal_code END
                    WHERE machine_id = ?
                    """,
                    (
                        display_name,
                        region_code,
                        operator_pkh,
                        stake_key_hash,
                        bond_lovelace,
                        riverark_api_key,
                        riverark_api_key,
                        riverark_base_url,
                        printer_driver,
                        printer_model,
                        printer_endpoint,
                        printer_api_key,
                        printer_api_key,
                        bambu_serial,
                        bambu_access_code,
                        bambu_access_code,
                        stripe_account_id,
                        stripe_account_id,
                        accepts_card,
                        royalty_wallet_address,
                        royalty_wallet_address,
                        supported_mats_json,
                        owner_user_id,
                        owner_user_id,
                        price_multiplier,
                        turnaround_hours,
                        postal_code,
                        postal_code,
                        machine_id,
                    ),
                )
            else:
                conn.execute(
                    """
                    INSERT INTO printers (
                        machine_id, display_name, region_code, operator_pkh,
                        stake_key_hash, cip68_asset_id, bond_lovelace,
                        riverark_api_key, riverark_base_url, printer_driver,
                        printer_model, printer_endpoint, printer_api_key,
                        bambu_serial, bambu_access_code, stripe_account_id,
                        accepts_card, royalty_wallet_address, royalty_wallet_ada,
                        supported_materials_json, owner_user_id,
                        price_multiplier, turnaround_hours, postal_code, created_at
                    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                    """,
                    (
                        machine_id,
                        display_name,
                        region_code,
                        operator_pkh,
                        stake_key_hash,
                        f"000643b0{machine_id.encode().hex()[:48]}",
                        bond_lovelace,
                        riverark_api_key,
                        riverark_base_url,
                        printer_driver,
                        printer_model,
                        printer_endpoint,
                        printer_api_key,
                        bambu_serial,
                        bambu_access_code,
                        stripe_account_id,
                        accepts_card,
                        royalty_wallet_address,
                        royalty_wallet_ada,
                        supported_mats_json,
                        owner_user_id,
                        price_multiplier,
                        turnaround_hours,
                        postal_code,
                        now,
                    ),
                )
        return self.get_printer(machine_id)  # type: ignore[return-value]

    def update_printer_materials(self, machine_id: str, materials: Any) -> Dict[str, Any]:
        """Update the filament materials a printer node supports for job routing."""
        valid = normalize_supported_materials(materials, allow_default=False)
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT machine_id FROM printers WHERE machine_id = ?", (machine_id,)
            ).fetchone()
            if not row:
                raise KeyError(f"Printer not found: {machine_id}")
            conn.execute(
                "UPDATE printers SET supported_materials_json = ? WHERE machine_id = ?",
                (json.dumps(valid), machine_id),
            )
        return self.get_printer(machine_id)  # type: ignore[return-value]

    def update_printer_pricing(
        self,
        machine_id: str,
        price_multiplier: Any = None,
        turnaround_hours: Any = None,
        postal_code: Any = None,
    ) -> Dict[str, Any]:
        """Update an operator's competitive bid rate, ship-by turnaround SLA, and postal code."""
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT price_multiplier, turnaround_hours, postal_code FROM printers WHERE machine_id = ?",
                (machine_id,),
            ).fetchone()
            if not row:
                raise KeyError(f"Printer not found: {machine_id}")
            new_pm = (
                clamp_price_multiplier(price_multiplier)
                if price_multiplier is not None
                else clamp_price_multiplier(row["price_multiplier"])
            )
            new_ta = (
                clamp_turnaround_hours(turnaround_hours)
                if turnaround_hours is not None
                else clamp_turnaround_hours(row["turnaround_hours"])
            )
            new_zip = (
                str(postal_code).strip().upper()[:16]
                if postal_code is not None
                else str(row["postal_code"] or "")
            )
            conn.execute(
                """
                UPDATE printers
                SET price_multiplier = ?, turnaround_hours = ?, postal_code = ?
                WHERE machine_id = ?
                """,
                (new_pm, new_ta, new_zip, machine_id),
            )
        return self.get_printer(machine_id)  # type: ignore[return-value]

    def filter_eligible_printers(
        self,
        required_materials: List[str],
        min_cap_usd: float = 0.0,
        buyer_region: str = "",
        buyer_zip: str = "",
        base_print_usd: Optional[float] = None,
        shipping_usd: float = 0.0,
        print_hours: float = 2.0,
        sort_strategy: str = "best_value",
        required_royalty_ada: float = 0.0,
        require_onchain: Optional[bool] = None,
    ) -> List[Dict[str, Any]]:
        """Rank Active eligible printers by Price/Cost + Delivery Time, enforcing bond AND Wallet B royalty solvency.

        Cheaper bids (price_multiplier < 1.0) and tighter turnaround SLAs (24h) score higher
        on price and delivery speed, while carrying higher ADA bond slash multipliers so
        aggressive underbidders must post sufficient ADA bond to back their extra risk.
        """
        req_set = {str(m).strip().upper() for m in required_materials if str(m).strip()}
        strat = str(sort_strategy or "best_value").strip().lower()
        if strat not in ("best_value", "cheapest", "fastest"):
            strat = "best_value"
        must_verify_onchain = (
            os.environ.get("ADOSIA_REQUIRE_ONCHAIN_BOND", "").strip().lower() in ("1", "true", "yes")
            if require_onchain is None
            else bool(require_onchain)
        )
        needed_royalty_ada = round(max(0.0, float(required_royalty_ada or 0.0)) + 0.50 + 0.30, 2)

        eligible: List[Dict[str, Any]] = []
        for p in self.list_printers():
            if p["status"] != "Active":
                continue
            if must_verify_onchain and not p.get("onchain_verified"):
                continue
            p_mats = set(p.get("supported_materials") or ALL_MATERIALS)
            if req_set and not req_set.issubset(p_mats):
                continue

            # Pre-job Royalty & Gas Wallet B solvency check: operator must hold enough unlocked
            # ADA in Wallet B to cover committed + new designer royalties, oracle fee, and tx gas!
            avail_royalty_ada = float(p.get("available_royalty_ada") or 0.0)
            if required_royalty_ada > 0 and avail_royalty_ada < needed_royalty_ada:
                continue

            pm = float(p.get("price_multiplier") or 1.0)
            ta = int(p.get("turnaround_hours") or 48)
            slash_mult = float(p.get("slash_multiplier") or compute_slash_multiplier(pm, ta))

            if base_print_usd is not None and float(base_print_usd) > 0:
                op_print_usd = round(max(1.0, float(base_print_usd) * pm), 2)
                op_total_usd = round(op_print_usd + BASE_HANDLING_USD + float(shipping_usd or 0.0), 2)
            else:
                op_total_usd = round(max(0.0, float(min_cap_usd or 0.0) * pm), 2)

            check_cap = op_total_usd if op_total_usd > 0 else float(min_cap_usd or 0.0)
            if float(p["available_cap_usd"]) < check_cap:
                continue

            # Dynamic bond-risk solvency check: cheap underbidders with higher slash_multiplier
            # must have enough staked ADA bond to cover their elevated slash exposure!
            bond_usd = float(p.get("bond_ada") or 0.0) * float(self.ada_usd)
            required_bond_usd = round(check_cap * slash_mult, 2)
            if check_cap > 0 and bond_usd < required_bond_usd:
                continue

            q_hrs = float(p.get("active_queue_hours") or 0.0)
            transit_hrs = estimate_transit_hours(
                p.get("region_code", "US-EAST"),
                p.get("postal_code", ""),
                buyer_region or "US",
                buyer_zip or "",
            )
            est_deliv_hrs = round(q_hrs + float(print_hours or 2.0) + ta + transit_hrs, 1)
            est_deliv_days = max(1, int(round(est_deliv_hrs / 24.0)))
            # Composite score: trades $1.75 of price against 1 day of delivery time
            value_score = round(op_total_usd + (est_deliv_hrs / 24.0) * 1.75, 2)

            enriched = dict(p)
            enriched["bid_quote"] = {
                "operator_total_usd": op_total_usd,
                "price_multiplier": pm,
                "turnaround_hours": ta,
                "active_queue_hours": q_hrs,
                "transit_hours": transit_hrs,
                "est_delivery_hours": est_deliv_hrs,
                "est_delivery_days": est_deliv_days,
                "slash_multiplier": slash_mult,
                "required_bond_usd": required_bond_usd,
                "required_royalty_ada": needed_royalty_ada,
                "available_royalty_ada": avail_royalty_ada,
                "value_score": value_score,
            }
            eligible.append(enriched)

        if strat == "cheapest":
            eligible.sort(
                key=lambda p: (
                    p["bid_quote"]["operator_total_usd"],
                    p["bid_quote"]["est_delivery_hours"],
                    -float(p.get("bond_ada") or 0.0),
                )
            )
        elif strat == "fastest":
            eligible.sort(
                key=lambda p: (
                    p["bid_quote"]["est_delivery_hours"],
                    p["bid_quote"]["operator_total_usd"],
                    -float(p.get("bond_ada") or 0.0),
                )
            )
        else:
            eligible.sort(
                key=lambda p: (
                    p["bid_quote"]["value_score"],
                    p["bid_quote"]["operator_total_usd"],
                    p["bid_quote"]["est_delivery_hours"],
                )
            )
        return eligible

    def topup_royalty_wallet(self, machine_id: str, added_ada: float) -> Dict[str, Any]:
        if added_ada <= 0:
            raise ValueError("added_ada must be positive.")
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT royalty_wallet_ada FROM printers WHERE machine_id = ?", (machine_id,)
            ).fetchone()
            if not row:
                raise KeyError(f"Printer not found: {machine_id}")
            new_bal = round(float(row["royalty_wallet_ada"]) + float(added_ada), 2)
            conn.execute(
                "UPDATE printers SET royalty_wallet_ada = ? WHERE machine_id = ?",
                (new_bal, machine_id),
            )
        return self.get_printer(machine_id)  # type: ignore[return-value]

    def topup_printer_bond(self, machine_id: str, added_ada: float) -> Dict[str, Any]:
        if added_ada <= 0:
            raise ValueError("added_ada must be positive.")
        added_lovelace = int(round(added_ada * LOVELACE_PER_ADA))
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT bond_lovelace, status FROM printers WHERE machine_id = ?",
                (machine_id,),
            ).fetchone()
            if not row:
                raise KeyError(f"Printer not found: {machine_id}")
            new_bond = int(row["bond_lovelace"]) + added_lovelace
            new_status = (
                "Active"
                if new_bond >= int(MIN_BOND_ADA * LOVELACE_PER_ADA)
                else row["status"]
            )
            conn.execute(
                """
                UPDATE printers
                SET bond_lovelace = ?, status = ?, cooldown_unlock_at = NULL
                WHERE machine_id = ?
                """,
                (new_bond, new_status, machine_id),
            )
        return self.get_printer(machine_id)  # type: ignore[return-value]

    def request_cooldown(self, machine_id: str) -> Dict[str, Any]:
        unlock_at = int(time.time()) + COOLDOWN_SECONDS
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT status FROM printers WHERE machine_id = ?", (machine_id,)
            ).fetchone()
            if not row:
                raise KeyError(f"Printer not found: {machine_id}")
            if row["status"] != "Active":
                raise ValueError("Only Active printers can enter Cooldown.")
            conn.execute(
                "UPDATE printers SET status = 'Cooldown', cooldown_unlock_at = ? WHERE machine_id = ?",
                (unlock_at, machine_id),
            )
        return self.get_printer(machine_id)  # type: ignore[return-value]

    def create_order(self, order: Dict[str, Any]) -> Dict[str, Any]:
        row_data = dict(order)
        row_data.setdefault("payment_rail", "riverark")
        row_data.setdefault("stripe_payment_intent_id", "")
        row_data.setdefault("designer_handle", "RiverArk Official")
        row_data.setdefault("designer_address", "")
        row_data.setdefault("designer_pkh", "")
        row_data.setdefault("royalty_ada", 0.0)
        row_data.setdefault("oracle_fee_ada", 0.5)
        row_data.setdefault("buyer_region", "US")
        row_data.setdefault("royalty_splits_json", "[]")
        row_data.setdefault("royalty_tx_chunks_json", "[]")
        row_data.setdefault("buyer_user_id", "")
        row_data.setdefault("price_multiplier", 1.0)
        row_data.setdefault("turnaround_hours", 48)
        row_data.setdefault("slash_multiplier", 2.0)
        row_data.setdefault("est_delivery_days", 4)
        row_data.setdefault("released_from", "")
        row_data.setdefault("ra_creator_fee_waiver_usd", 0.0)
        with self._lock, self._connect() as conn:
            conn.execute(
                """
                INSERT INTO orders (
                    order_id, model_id, model_name, item_type, parts_json, material, color,
                    layer_height, infill_pct, supports, quantity,
                    total_usd, shipping_method, shipping_usd,
                    filament_grams, print_hours, machine_id,
                    buyer_name, shipping_address, shipping_zip, buyer_region, buyer_user_id,
                    trade_no, invoice_ref, bolt11,
                    provider_invoice_id, quote_expiration, quote_expires_at,
                    sandbox, payment_status, fulfillment_status,
                    ship_deadline_at, created_at,
                    payment_rail, stripe_payment_intent_id,
                    designer_handle, designer_address, designer_pkh,
                    royalty_ada, oracle_fee_ada,
                    royalty_splits_json, royalty_tx_chunks_json,
                    price_multiplier, turnaround_hours, slash_multiplier, est_delivery_days,
                    released_from, ra_creator_fee_waiver_usd
                ) VALUES (
                    :order_id, :model_id, :model_name, :item_type, :parts_json, :material, :color,
                    :layer_height, :infill_pct, :supports, :quantity,
                    :total_usd, :shipping_method, :shipping_usd,
                    :filament_grams, :print_hours, :machine_id,
                    :buyer_name, :shipping_address, :shipping_zip, :buyer_region, :buyer_user_id,
                    :trade_no, :invoice_ref, :bolt11,
                    :provider_invoice_id, :quote_expiration, :quote_expires_at,
                    :sandbox, :payment_status, :fulfillment_status,
                    :ship_deadline_at, :created_at,
                    :payment_rail, :stripe_payment_intent_id,
                    :designer_handle, :designer_address, :designer_pkh,
                    :royalty_ada, :oracle_fee_ada,
                    :royalty_splits_json, :royalty_tx_chunks_json,
                    :price_multiplier, :turnaround_hours, :slash_multiplier, :est_delivery_days,
                    :released_from, :ra_creator_fee_waiver_usd
                )
                """,
                row_data,
            )
        return self.get_order(order["order_id"])  # type: ignore[return-value]

    def update_order(self, order_id: str, fields: Dict[str, Any]) -> Dict[str, Any]:
        if not fields:
            return self.get_order(order_id)  # type: ignore[return-value]
        cols = ", ".join(f"{k} = :{k}" for k in fields)
        params = dict(fields)
        params["order_id"] = order_id
        with self._lock, self._connect() as conn:
            conn.execute(f"UPDATE orders SET {cols} WHERE order_id = :order_id", params)
        return self.get_order(order_id)  # type: ignore[return-value]

    def get_order(self, order_id: str) -> Optional[Dict[str, Any]]:
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT * FROM orders WHERE order_id = ?", (order_id,)
            ).fetchone()
            return dict(row) if row else None

    def list_orders(self, machine_id: Optional[str] = None) -> List[Dict[str, Any]]:
        with self._lock, self._connect() as conn:
            if machine_id:
                rows = conn.execute(
                    "SELECT * FROM orders WHERE machine_id = ? ORDER BY created_at DESC",
                    (machine_id,),
                ).fetchall()
            else:
                rows = conn.execute(
                    "SELECT * FROM orders ORDER BY created_at DESC"
                ).fetchall()
            return [dict(r) for r in rows]

    def apply_shipment_attestation(
        self,
        machine_id: str,
        order_id: str,
        carrier: str,
        tracking_number: str,
        attestation: Dict[str, Any],
    ) -> Dict[str, Any]:
        now = int(time.time())
        with self._lock, self._connect() as conn:
            conn.execute(
                """
                UPDATE orders
                SET fulfillment_status = 'shipped', carrier = ?,
                    tracking_number = ?, carrier_status = 'in_transit', shipped_at = ?
                WHERE order_id = ?
                """,
                (carrier, tracking_number, now, order_id),
            )
            royalty_spent = round(
                float(attestation.get("royalty_ada", 0.0))
                + float(attestation.get("oracle_fee_ada", 0.0))
                + 0.25,  # estimated Cardano Plutus V3 tx fee
                2,
            )
            conn.execute(
                """
                UPDATE printers
                SET jobs_completed = jobs_completed + ?,
                    attestation_nonce = ?,
                    last_attestation_hash = ?,
                    royalty_wallet_ada = MAX(0.0, ROUND(royalty_wallet_ada - ?, 2))
                WHERE machine_id = ?
                """,
                (
                    int(attestation["count"]),
                    int(attestation["nonce"]),
                    str(attestation["batch_hash"]),
                    royalty_spent,
                    machine_id,
                ),
            )
            conn.execute(
                """
                INSERT INTO attestations (machine_id, order_id, kind, nonce, payload_json, created_at)
                VALUES (?, ?, ?, ?, ?, ?)
                """,
                (
                    machine_id,
                    order_id,
                    attestation["kind"],
                    int(attestation["nonce"]),
                    json.dumps(attestation),
                    now,
                ),
            )
        return {
            "order": self.get_order(order_id),
            "printer": self.get_printer(machine_id),
            "attestation": attestation,
        }

    def apply_slash_attestation(
        self,
        machine_id: str,
        order_id: str,
        attestation: Dict[str, Any],
    ) -> Dict[str, Any]:
        now = int(time.time())
        requested_slash = int(attestation["slash_lovelace"])
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT bond_lovelace, status FROM printers WHERE machine_id = ?",
                (machine_id,),
            ).fetchone()
            if not row:
                raise KeyError(f"Printer not found: {machine_id}")
            actual_slash = min(requested_slash, int(row["bond_lovelace"]))
            remaining = int(row["bond_lovelace"]) - actual_slash
            new_status = (
                "Inactive"
                if remaining < int(MIN_BOND_ADA * LOVELACE_PER_ADA)
                else row["status"]
            )
            conn.execute(
                """
                UPDATE printers
                SET bond_lovelace = ?,
                    jobs_missed = jobs_missed + 1,
                    attestation_nonce = ?,
                    last_attestation_hash = ?,
                    status = ?
                WHERE machine_id = ?
                """,
                (
                    remaining,
                    int(attestation["nonce"]),
                    str(attestation["order_hash"]),
                    new_status,
                    machine_id,
                ),
            )
            conn.execute(
                "UPDATE orders SET fulfillment_status = 'slashed_missed_deadline' WHERE order_id = ?",
                (order_id,),
            )
            conn.execute(
                """
                INSERT INTO attestations (machine_id, order_id, kind, nonce, payload_json, created_at)
                VALUES (?, ?, ?, ?, ?, ?)
                """,
                (
                    machine_id,
                    order_id,
                    attestation["kind"],
                    int(attestation["nonce"]),
                    json.dumps(attestation),
                    now,
                ),
            )
        return {
            "order": self.get_order(order_id),
            "printer": self.get_printer(machine_id),
            "attestation": attestation,
            "slashed_ada": round(actual_slash / LOVELACE_PER_ADA, 2),
        }

    def apply_reprint_bounty_rescue(
        self,
        original_machine_id: str,
        backup_machine_id: str,
        order_id: str,
        attestation: Dict[str, Any],
    ) -> Dict[str, Any]:
        """Slash Operator A's ADA bond (1.2x bounty to Backup Operator B + 0.8x to Cardano Treasury)
        and reassign the buyer's order to Backup Operator B so the customer still gets their kit."""
        now = int(time.time())
        req_bounty = int(attestation["bounty_lovelace"])
        req_treasury = int(attestation["treasury_lovelace"])
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT bond_lovelace, status FROM printers WHERE machine_id = ?",
                (original_machine_id,),
            ).fetchone()
            if not row:
                raise KeyError(f"Printer not found: {original_machine_id}")
            old_bond = int(row["bond_lovelace"])
            actual_bounty = min(req_bounty, old_bond)
            actual_treasury = min(req_treasury, old_bond - actual_bounty)
            remaining = old_bond - actual_bounty - actual_treasury
            new_status = (
                "Inactive"
                if remaining < int(MIN_BOND_ADA * LOVELACE_PER_ADA)
                else row["status"]
            )
            conn.execute(
                """
                UPDATE printers
                SET bond_lovelace = ?,
                    jobs_missed = jobs_missed + 1,
                    attestation_nonce = ?,
                    last_attestation_hash = ?,
                    status = ?
                WHERE machine_id = ?
                """,
                (
                    remaining,
                    int(attestation["nonce"]),
                    str(attestation["order_hash"]),
                    new_status,
                    original_machine_id,
                ),
            )
            conn.execute(
                """
                UPDATE orders
                SET machine_id = ?,
                    rescued_from = ?,
                    fulfillment_status = 'queued',
                    print_job_id = '',
                    ship_deadline_at = ?
                WHERE order_id = ?
                """,
                (
                    backup_machine_id,
                    original_machine_id,
                    now + 72 * 3600,
                    order_id,
                ),
            )
            conn.execute(
                """
                INSERT INTO attestations (machine_id, order_id, kind, nonce, payload_json, created_at)
                VALUES (?, ?, ?, ?, ?, ?)
                """,
                (
                    original_machine_id,
                    order_id,
                    attestation["kind"],
                    int(attestation["nonce"]),
                    json.dumps(attestation),
                    now,
                ),
            )
        return {
            "order": self.get_order(order_id),
            "slashed_printer": self.get_printer(original_machine_id),
            "backup_printer": self.get_printer(backup_machine_id),
            "attestation": attestation,
            "bounty_ada": round(actual_bounty / LOVELACE_PER_ADA, 2),
            "treasury_ada": round(actual_treasury / LOVELACE_PER_ADA, 2),
        }

    def apply_operator_self_refund(
        self, order_id: str, refund_reference: str
    ) -> Dict[str, Any]:
        with self._lock, self._connect() as conn:
            conn.execute(
                """
                UPDATE orders
                SET fulfillment_status = 'refunded_by_operator',
                    refund_reference = ?
                WHERE order_id = ?
                """,
                (refund_reference.strip(), order_id),
            )
        return {"order": self.get_order(order_id)}

    def apply_royalty_slash_attestation(
        self,
        machine_id: str,
        order_id: str,
        attestation: Dict[str, Any],
    ) -> Dict[str, Any]:
        """Slash an operator's locked ADA bond when they ship without settling designer royalties on-chain.

        Uses the exact Plutus V3 SlashToReprintBounty validator with backup_operator_pkh = designer_pkh:
        pays 1.5x unpaid royalty directly to the cheated designer + 0.5x penalty to Cardano Treasury.
        """
        now = int(time.time())
        req_bounty = int(attestation["bounty_lovelace"])
        req_treasury = int(attestation["treasury_lovelace"])
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT bond_lovelace, status FROM printers WHERE machine_id = ?",
                (machine_id,),
            ).fetchone()
            if not row:
                raise KeyError(f"Printer not found: {machine_id}")
            old_bond = int(row["bond_lovelace"])
            actual_bounty = min(req_bounty, old_bond)
            actual_treasury = min(req_treasury, old_bond - actual_bounty)
            remaining = old_bond - actual_bounty - actual_treasury
            new_status = (
                "Inactive"
                if remaining < int(MIN_BOND_ADA * LOVELACE_PER_ADA)
                else row["status"]
            )
            conn.execute(
                """
                UPDATE printers
                SET bond_lovelace = ?,
                    jobs_missed = jobs_missed + 1,
                    attestation_nonce = ?,
                    last_attestation_hash = ?,
                    status = ?
                WHERE machine_id = ?
                """,
                (
                    remaining,
                    int(attestation["nonce"]),
                    str(attestation["order_hash"]),
                    new_status,
                    machine_id,
                ),
            )
            conn.execute(
                """
                UPDATE orders
                SET defect_status = 'royalty_slashed_from_bond'
                WHERE order_id = ?
                """,
                (order_id,),
            )
            conn.execute(
                """
                INSERT INTO attestations (machine_id, order_id, kind, nonce, payload_json, created_at)
                VALUES (?, ?, ?, ?, ?, ?)
                """,
                (
                    machine_id,
                    order_id,
                    "SlashUnpaidRoyalty",
                    int(attestation["nonce"]),
                    json.dumps(attestation),
                    now,
                ),
            )
        return {
            "order": self.get_order(order_id),
            "printer": self.get_printer(machine_id),
            "attestation": attestation,
            "designer_payout_ada": round(actual_bounty / LOVELACE_PER_ADA, 2),
            "treasury_ada": round(actual_treasury / LOVELACE_PER_ADA, 2),
        }

    def sync_onchain_printer_datum(self, datum: Dict[str, Any]) -> Dict[str, Any]:
        """Update or insert a printer's bond & CIP-68 reputation from decoded Cardano CBOR."""
        machine_id = str(datum["machine_id"]).strip().upper()
        now = int(time.time())
        unlock_sec = (
            int(datum["cooldown_unlock_ms"] // 1000)
            if datum.get("cooldown_unlock_ms")
            else None
        )
        with self._lock, self._connect() as conn:
            existing = conn.execute(
                "SELECT machine_id FROM printers WHERE machine_id = ?", (machine_id,)
            ).fetchone()
            if existing:
                conn.execute(
                    """
                    UPDATE printers
                    SET operator_pkh = ?, region_code = ?, cip68_asset_id = ?,
                        bond_lovelace = ?, jobs_completed = ?, jobs_missed = ?,
                        attestation_nonce = ?, last_attestation_hash = ?,
                        status = ?, cooldown_unlock_at = ?, onchain_synced_at = ?
                    WHERE machine_id = ?
                    """,
                    (
                        datum["operator_pkh"],
                        datum["region_code"],
                        datum.get("cip68_asset_id", ""),
                        int(datum["bond_lovelace"]),
                        int(datum["jobs_completed"]),
                        int(datum["jobs_missed"]),
                        int(datum["attestation_nonce"]),
                        datum.get("last_attestation_hash", ""),
                        datum["status"],
                        unlock_sec,
                        now,
                        machine_id,
                    ),
                )
            else:
                conn.execute(
                    """
                    INSERT INTO printers (
                        machine_id, display_name, region_code, operator_pkh,
                        stake_key_hash, cip68_asset_id, bond_lovelace,
                        jobs_completed, jobs_missed, attestation_nonce,
                        last_attestation_hash, status, cooldown_unlock_at,
                        onchain_synced_at, created_at
                    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                    """,
                    (
                        machine_id,
                        f"On-Chain Node {machine_id}",
                        datum["region_code"],
                        datum["operator_pkh"],
                        "onchain-staked",
                        datum.get("cip68_asset_id", ""),
                        int(datum["bond_lovelace"]),
                        int(datum["jobs_completed"]),
                        int(datum["jobs_missed"]),
                        int(datum["attestation_nonce"]),
                        datum.get("last_attestation_hash", ""),
                        datum["status"],
                        unlock_sec,
                        now,
                        now,
                    ),
                )
        return self.get_printer(machine_id)  # type: ignore[return-value]

    def list_attestations(self, machine_id: Optional[str] = None) -> List[Dict[str, Any]]:
        with self._lock, self._connect() as conn:
            if machine_id:
                rows = conn.execute(
                    "SELECT * FROM attestations WHERE machine_id = ? ORDER BY id DESC LIMIT 50",
                    (machine_id,),
                ).fetchall()
            else:
                rows = conn.execute(
                    "SELECT * FROM attestations ORDER BY id DESC LIMIT 50"
                ).fetchall()
            out = []
            for r in rows:
                d = dict(r)
                d["payload"] = json.loads(d.pop("payload_json"))
                out.append(d)
            return out

    def list_designer_earnings(self) -> List[Dict[str, Any]]:
        """Aggregate verified Cardano ADA royalties earned by designers from shipped orders (including multi-designer carts)."""
        with self._lock, self._connect() as conn:
            rows = conn.execute(
                """
                SELECT designer_handle, designer_address, quantity, royalty_ada, oracle_fee_ada, royalty_splits_json
                FROM orders
                WHERE fulfillment_status = 'shipped'
                """
            ).fetchall()

        agg: Dict[tuple, Dict[str, Any]] = {}
        for r in rows:
            splits = []
            raw_sp = r["royalty_splits_json"] or ""
            if raw_sp and raw_sp != "[]":
                try:
                    parsed = json.loads(raw_sp)
                    if isinstance(parsed, list) and parsed:
                        splits = parsed
                except Exception:
                    splits = []
            if splits:
                for sp in splits:
                    h = str(sp.get("designer_handle") or "RiverArk Official")
                    addr = str(sp.get("designer_address") or "")
                    k = (h, addr)
                    e = agg.setdefault(
                        k,
                        {
                            "designer_handle": h,
                            "designer_address": addr,
                            "shipped_orders": 0,
                            "total_units": 0,
                            "total_royalty_ada": 0.0,
                            "total_oracle_ada": 0.0,
                        },
                    )
                    e["shipped_orders"] += 1
                    e["total_units"] += int(sp.get("units") or 1)
                    e["total_royalty_ada"] = round(e["total_royalty_ada"] + float(sp.get("royalty_ada") or 0.0), 2)
            else:
                h = str(r["designer_handle"] or "RiverArk Official")
                addr = str(r["designer_address"] or "")
                k = (h, addr)
                e = agg.setdefault(
                    k,
                    {
                        "designer_handle": h,
                        "designer_address": addr,
                        "shipped_orders": 0,
                        "total_units": 0,
                        "total_royalty_ada": 0.0,
                        "total_oracle_ada": 0.0,
                    },
                )
                e["shipped_orders"] += 1
                e["total_units"] += int(r["quantity"] or 1)
                e["total_royalty_ada"] = round(e["total_royalty_ada"] + float(r["royalty_ada"] or 0.0), 2)
                e["total_oracle_ada"] = round(e["total_oracle_ada"] + float(r["oracle_fee_ada"] or 0.0), 2)

        out = list(agg.values())
        out.sort(key=lambda x: -float(x["total_royalty_ada"]))
        return out

    # ------------------------------------------------------------------
    # Design Verification Tiers, Dual Reviews & Bond-Safe Defect Handling
    # ------------------------------------------------------------------

    @staticmethod
    def default_verification(design_key: str = "") -> Dict[str, Any]:
        return {
            "design_key": design_key,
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
            "flagged_by": "",
            "revision_version": 1,
            "first_print_bounty_ada": 5.0,
        }

    @classmethod
    def _compute_verification(
        cls,
        design_key: str,
        reviews: List[Dict[str, Any]],
        status_row: Optional[Dict[str, Any]],
    ) -> Dict[str, Any]:
        out = cls.default_verification(design_key)
        if status_row:
            out["quarantined"] = bool(status_row.get("quarantined"))
            out["quarantine_reason"] = str(status_row.get("quarantine_reason") or "")
            out["flagged_by"] = str(status_row.get("flagged_by") or "")
            out["revision_version"] = int(status_row.get("revision_version") or 1)
            out["first_print_bounty_ada"] = round(float(status_row.get("first_print_bounty_ada") or 5.0), 2)

        op_revs = [r for r in reviews if r["reviewer_role"] == "operator"]
        buyer_revs = [r for r in reviews if r["reviewer_role"] == "buyer"]
        op_passed = [r for r in op_revs if int(r["worked"]) == 1 and int(r["fit_score"]) >= 4]
        out["operator_tests"] = len(op_revs)
        out["operator_passed"] = len(op_passed)
        out["buyer_reviews"] = len(buyer_revs)
        out["total_reviews"] = len(reviews)

        if reviews:
            out["avg_print_score"] = round(sum(int(r["print_score"]) for r in reviews) / len(reviews), 2)
            out["avg_fit_score"] = round(sum(int(r["fit_score"]) for r in reviews) / len(reviews), 2)
            out["worked_pct"] = int(round((sum(int(r["worked"]) for r in reviews) / len(reviews)) * 100))

        buyer_fit_avg = (
            sum(int(r["fit_score"]) for r in buyer_revs) / len(buyer_revs)
            if buyer_revs
            else 0.0
        )
        buyer_worked_pct = (
            (sum(int(r["worked"]) for r in buyer_revs) / len(buyer_revs)) * 100.0
            if buyer_revs
            else 0.0
        )

        if out["quarantined"]:
            out["tier"] = "QUARANTINED"
            out["tier_label"] = "Quarantined - Needs v2 Fix"
        elif len(op_passed) >= 1 and len(buyer_revs) >= 3 and buyer_fit_avg >= 4.0 and buyer_worked_pct >= 80.0:
            out["tier"] = "VERIFIED"
            out["tier_label"] = f"Verified Fit ({out['avg_fit_score']:.1f}★)"
        elif len(op_passed) >= 1:
            out["tier"] = "PRINT_TESTED"
            out["tier_label"] = "Print-Tested"
        else:
            out["tier"] = "CAD_CHECKED"
            out["tier_label"] = "CAD-Checked (Beta)"
        return out

    def get_all_design_verifications(self) -> Dict[str, Dict[str, Any]]:
        """Fast batch fetch of all design verification statuses for the catalog index."""
        with self._lock, self._connect() as conn:
            rev_rows = conn.execute(
                "SELECT design_key, reviewer_role, print_score, fit_score, worked FROM design_reviews"
            ).fetchall()
            stat_rows = conn.execute("SELECT * FROM design_status").fetchall()

        by_key_revs: Dict[str, List[Dict[str, Any]]] = {}
        for r in rev_rows:
            d = dict(r)
            by_key_revs.setdefault(d["design_key"], []).append(d)
        by_key_stat = {r["design_key"]: dict(r) for r in stat_rows}

        all_keys = set(by_key_revs.keys()) | set(by_key_stat.keys())
        return {
            k: self._compute_verification(k, by_key_revs.get(k, []), by_key_stat.get(k))
            for k in all_keys
        }

    def get_design_reviews(self, design_key: str) -> Dict[str, Any]:
        with self._lock, self._connect() as conn:
            rev_rows = conn.execute(
                "SELECT * FROM design_reviews WHERE design_key = ? ORDER BY id DESC LIMIT 100",
                (design_key,),
            ).fetchall()
            stat_row = conn.execute(
                "SELECT * FROM design_status WHERE design_key = ?", (design_key,)
            ).fetchone()
        reviews = [dict(r) for r in rev_rows]
        summary = self._compute_verification(design_key, reviews, dict(stat_row) if stat_row else None)
        return {"verification": summary, "reviews": reviews}

    def add_design_review(
        self,
        *,
        design_key: str,
        reviewer_role: str,
        reviewer_name: str,
        print_score: int,
        fit_score: int,
        worked: bool,
        material_used: str = "PETG",
        layer_height: str = "0.20",
        notes: str = "",
        order_id: str = "",
    ) -> Dict[str, Any]:
        import hashlib

        role = (reviewer_role or "buyer").strip().lower()
        if role not in ("operator", "buyer"):
            raise ValueError("reviewer_role must be 'operator' or 'buyer'.")
        ps = max(1, min(5, int(print_score)))
        fs = max(1, min(5, int(fit_score)))
        worked_int = 1 if worked else 0
        now = int(time.time())

        # Check if this is the very first passing operator bench test (First-Print Bounty!)
        existing = self.get_design_reviews(design_key)
        is_first_test = (
            1
            if (role == "operator" and worked_int == 1 and fs >= 4 and existing["verification"]["operator_passed"] == 0)
            else 0
        )
        bounty_ada = float(existing["verification"]["first_print_bounty_ada"]) if is_first_test else 0.0
        review_hash = hashlib.blake2b(
            f"ADOSIA:REVIEW:v1|{design_key}|{order_id}|{role}|{ps}|{fs}|{worked_int}|{now}".encode("utf-8"),
            digest_size=32,
        ).hexdigest()

        with self._lock, self._connect() as conn:
            conn.execute(
                """
                INSERT INTO design_reviews (
                    design_key, order_id, reviewer_role, reviewer_name,
                    print_score, fit_score, worked, material_used, layer_height,
                    notes, is_first_print_test, bounty_ada, cardano_review_hash, created_at
                ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                """,
                (
                    design_key,
                    order_id.strip(),
                    role,
                    (reviewer_name or ("Bonded Operator" if role == "operator" else "Verified Buyer")).strip(),
                    ps,
                    fs,
                    worked_int,
                    (material_used or "PETG").upper(),
                    (layer_height or "0.20").strip(),
                    (notes or "").strip()[:800],
                    is_first_test,
                    bounty_ada,
                    review_hash,
                    now,
                ),
            )
        updated = self.get_design_reviews(design_key)
        updated["first_print_bounty_awarded_ada"] = bounty_ada
        updated["cardano_review_hash"] = review_hash
        return updated

    def quarantine_design(
        self,
        design_key: str,
        reason: str,
        flagged_by: str = "Operator Bench QC",
        order_id: str = "",
    ) -> Dict[str, Any]:
        """Pause a broken CAD design immediately WITHOUT slashing the honest operator's ADA bond."""
        now = int(time.time())
        clean_reason = (reason or "Geometry/fit defect flagged during print verification").strip()[:400]
        with self._lock, self._connect() as conn:
            conn.execute(
                """
                INSERT INTO design_status (design_key, quarantined, quarantine_reason, flagged_by, revision_version, updated_at)
                VALUES (?, 1, ?, ?, 1, ?)
                ON CONFLICT(design_key) DO UPDATE SET
                    quarantined = 1,
                    quarantine_reason = excluded.quarantine_reason,
                    flagged_by = excluded.flagged_by,
                    updated_at = excluded.updated_at
                """,
                (design_key, clean_reason, (flagged_by or "Operator").strip(), now),
            )
            if order_id:
                conn.execute(
                    "UPDATE orders SET defect_status = 'design_quarantined' WHERE order_id = ?",
                    (order_id,),
                )
        res = self.get_design_reviews(design_key)
        if order_id:
            res["order"] = self.get_order(order_id)
        res["bond_slashed"] = False
        return res

    def clear_design_quarantine(self, design_key: str) -> Dict[str, Any]:
        """Bump revision to v2+ and re-enable checkout after CAD fix is uploaded."""
        now = int(time.time())
        with self._lock, self._connect() as conn:
            conn.execute(
                """
                INSERT INTO design_status (design_key, quarantined, quarantine_reason, flagged_by, revision_version, updated_at)
                VALUES (?, 0, '', '', 2, ?)
                ON CONFLICT(design_key) DO UPDATE SET
                    quarantined = 0,
                    quarantine_reason = '',
                    revision_version = revision_version + 1,
                    updated_at = excluded.updated_at
                """,
                (design_key, now),
            )
        return self.get_design_reviews(design_key)

    def issue_operator_kit_swap(self, order_id: str) -> Dict[str, Any]:
        """Closed-loop same-operator Equal-Value Kit Swap voucher (0% Cash App/Strike/Stripe refund fee loss)."""
        import secrets

        order = self.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        code = f"SWAP-{order['machine_id'][:6]}-{secrets.token_hex(3).upper()}"
        updated = self.update_order(
            order_id,
            {
                "defect_status": "kit_swap_issued",
                "swap_credit_code": code,
            },
        )
        return {
            "order": updated,
            "swap_credit_code": code,
            "credit_usd": round(float(order["total_usd"]), 2),
            "valid_machine_id": order["machine_id"],
            "fiat_refund_fee_lost_usd": 0.0,
        }

    def queue_v2_reprint(self, order_id: str) -> Dict[str, Any]:
        """Queue a free v2 replacement reprint funded via ADA QA bounty (0% fiat refund fee loss)."""
        order = self.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        updated = self.update_order(
            order_id,
            {
                "defect_status": "v2_reprint_queued",
                "fulfillment_status": "queued",
            },
        )
        return {
            "order": updated,
            "fiat_refund_fee_lost_usd": 0.0,
            "funding_rail": "Cardano P2P ADA QA Reprint Bounty (~0.25 ADA tx fee)",
        }

    def update_carrier_status(self, order_id: str, carrier_status: str) -> Dict[str, Any]:
        """Update carrier scan milestone: label_created -> in_transit -> delivered (protects operator on INR claims)."""
        clean = (carrier_status or "").strip().lower()
        if clean not in ("label_created", "in_transit", "delivered"):
            raise ValueError("carrier_status must be 'label_created', 'in_transit', or 'delivered'.")
        order = self.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        updated = self.update_order(order_id, {"carrier_status": clean})
        return {"order": updated, "seller_protected": clean in ("in_transit", "delivered")}

    def open_order_dispute(
        self,
        order_id: str,
        *,
        kind: str,
        reason: str,
        evidence: str = "",
    ) -> Dict[str, Any]:
        """Buyer reports INR (item not received) or defective item from /track/{order_id}."""
        order = self.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        if order.get("payment_status") != "paid":
            raise ValueError("Only paid orders can open a dispute.")
        clean_kind = (kind or "print_defect").strip().lower()
        if clean_kind not in ("not_received", "print_defect", "design_defect", "transit_damage"):
            raise ValueError("kind must be not_received, print_defect, design_defect, or transit_damage.")

        # eBay-style Seller Protection: verified carrier delivery blocks INR bond slashing automatically!
        if clean_kind == "not_received" and order.get("carrier_status") == "delivered" and order.get("tracking_number"):
            updated = self.update_order(
                order_id,
                {
                    "dispute_status": "closed_carrier_delivered",
                    "dispute_kind": clean_kind,
                    "dispute_reason": (reason or "Item not received").strip()[:400],
                    "dispute_evidence": (evidence or "").strip()[:400],
                },
            )
            return {
                "order": updated,
                "auto_resolved": True,
                "bond_slashed": False,
                "resolution": (
                    f"Carrier tracking ({order.get('carrier')} {order.get('tracking_number')}) confirms DELIVERED. "
                    "Operator ADA bond is protected; buyer may file a USPS/UPS carrier claim (USPS Ground Advantage includes $100 insurance)."
                ),
            }

        updated = self.update_order(
            order_id,
            {
                "dispute_status": "open_48h_cure",
                "dispute_kind": clean_kind,
                "dispute_reason": (reason or "Buyer reported issue").strip()[:400],
                "dispute_evidence": (evidence or "").strip()[:400],
            },
        )
        return {
            "order": updated,
            "auto_resolved": False,
            "bond_slashed": False,
            "resolution": (
                "Opened 48-hour Operator Right-to-Cure window. Operator can issue a 0%-fee Free Reprint, "
                "Flag CAD Defect (Auto-Quarantine, Bond-Safe), or issue a Same-Operator Equal-Value Kit Swap."
            ),
        }

    def resolve_order_dispute(self, order_id: str, action: str, note: str = "") -> Dict[str, Any]:
        """Operator or Oracle resolves an open defect claim without burning 1%+1% fiat refund fees."""
        order = self.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        act = (action or "free_reprint").strip().lower()
        if act == "free_reprint":
            updated = self.update_order(
                order_id,
                {
                    "dispute_status": "resolved_free_reprint",
                    "fulfillment_status": "printing",
                    "defect_status": "operator_free_reprint",
                },
            )
            return {"order": updated, "action": act, "fiat_refund_fee_lost_usd": 0.0, "bond_slashed": False}
        if act == "kit_swap":
            res = self.issue_operator_kit_swap(order_id)
            res["order"] = self.update_order(order_id, {"dispute_status": "resolved_kit_swap"})
            return res
        if act == "quarantine_cad":
            dkey = f"{'kit' if order.get('item_type') == 'kit' else 'single'}:{order.get('model_id', '')}"
            qres = self.quarantine_design(dkey, note or order.get("dispute_reason") or "CAD defect confirmed", "Dispute Triage", order_id=order_id)
            v2 = self.queue_v2_reprint(order_id)
            updated = self.update_order(order_id, {"dispute_status": "resolved_cad_v2_reprint"})
            return {
                "order": updated,
                "verification": qres["verification"],
                "funding_rail": v2["funding_rail"],
                "fiat_refund_fee_lost_usd": 0.0,
                "bond_slashed": False,
            }
        raise ValueError("action must be 'free_reprint', 'kit_swap', or 'quarantine_cad'.")

    # ------------------------------------------------------------------
    # Unified Accounts, Magic Links & Multi-Tenant Role Isolation
    # ------------------------------------------------------------------

    @staticmethod
    def _enrich_user(row: sqlite3.Row) -> Dict[str, Any]:
        d = dict(row)
        raw_roles = d.pop("roles_json", '["buyer"]')
        try:
            roles = [str(r).strip().lower() for r in json.loads(raw_roles) if str(r).strip()]
        except Exception:
            roles = ["buyer"]
        if "buyer" not in roles:
            roles.insert(0, "buyer")
        d["roles"] = roles
        return d

    def get_user(self, user_id: str) -> Optional[Dict[str, Any]]:
        uid = (user_id or "").strip()
        if not uid:
            return None
        with self._lock, self._connect() as conn:
            row = conn.execute("SELECT * FROM users WHERE user_id = ?", (uid,)).fetchone()
            return self._enrich_user(row) if row else None

    def upsert_user_by_email(
        self,
        email: str,
        display_name: str = "",
        avatar_url: str = "",
        auth_provider: str = "magic_link",
        grant_roles: Optional[List[str]] = None,
    ) -> Dict[str, Any]:
        import uuid

        clean_email = (email or "").strip().lower()
        if not clean_email or "@" not in clean_email:
            raise ValueError("Valid email address is required.")
        now = int(time.time())
        allowed_roles = {"buyer", "designer", "operator"}
        requested = [
            str(r).strip().lower()
            for r in (grant_roles or [])
            if str(r).strip().lower() in allowed_roles
        ]
        fallback_name = clean_email.split("@", 1)[0].replace(".", " ").replace("_", " ").title()
        clean_name = (display_name or "").strip()[:80] or fallback_name
        default_handle = "@" + "".join(
            ch for ch in clean_email.split("@", 1)[0].lower() if ch.isalnum() or ch in ("_", "-")
        )[:28]

        with self._lock, self._connect() as conn:
            existing = conn.execute(
                "SELECT * FROM users WHERE email = ?", (clean_email,)
            ).fetchone()
            if existing:
                user = self._enrich_user(existing)
                roles = list(user["roles"])
                for r in requested:
                    if r not in roles:
                        roles.append(r)
                new_name = (display_name or "").strip()[:80] or user["display_name"] or clean_name
                new_avatar = (avatar_url or "").strip() or user["avatar_url"]
                conn.execute(
                    """
                    UPDATE users
                    SET display_name = ?, avatar_url = ?, auth_provider = ?,
                        roles_json = ?, last_login_at = ?
                    WHERE user_id = ?
                    """,
                    (
                        new_name,
                        new_avatar,
                        auth_provider or user["auth_provider"],
                        json.dumps(roles),
                        now,
                        user["user_id"],
                    ),
                )
                uid = user["user_id"]
            else:
                uid = f"usr_{uuid.uuid4().hex[:16]}"
                roles = ["buyer"]
                for r in requested:
                    if r not in roles:
                        roles.append(r)
                conn.execute(
                    """
                    INSERT INTO users (
                        user_id, email, display_name, avatar_url, auth_provider,
                        roles_json, default_designer_handle, cardano_address, operator_pkh,
                        created_at, last_login_at
                    ) VALUES (?, ?, ?, ?, ?, ?, ?, '', '', ?, ?)
                    """,
                    (
                        uid,
                        clean_email,
                        clean_name,
                        (avatar_url or "").strip(),
                        auth_provider or "magic_link",
                        json.dumps(roles),
                        default_handle,
                        now,
                        now,
                    ),
                )
        return self.get_user(uid)  # type: ignore[return-value]

    def grant_user_role(self, user_id: str, role: str) -> Dict[str, Any]:
        clean_role = (role or "").strip().lower()
        if clean_role not in ("buyer", "designer", "operator"):
            raise ValueError("role must be 'buyer', 'designer', or 'operator'.")
        user = self.get_user(user_id)
        if not user:
            raise KeyError(f"User not found: {user_id}")
        roles = list(user["roles"])
        if clean_role not in roles:
            roles.append(clean_role)
        with self._lock, self._connect() as conn:
            conn.execute(
                "UPDATE users SET roles_json = ? WHERE user_id = ?",
                (json.dumps(roles), user_id),
            )
        return self.get_user(user_id)  # type: ignore[return-value]

    def update_user_badge_icon(self, user_id: str, icon_url: str) -> Dict[str, Any]:
        with self._lock, self._connect() as conn:
            conn.execute(
                "UPDATE users SET badge_icon_url = ? WHERE user_id = ?",
                ((icon_url or "").strip(), user_id),
            )
        return self.get_user(user_id)  # type: ignore[return-value]

    def link_user_cardano_wallet(
        self,
        user_id: str,
        cardano_address: str,
        operator_pkh: str = "",
        default_designer_handle: Optional[str] = None,
        grant_operator: bool = True,
    ) -> Dict[str, Any]:
        user = self.get_user(user_id)
        if not user:
            raise KeyError(f"User not found: {user_id}")
        addr = (cardano_address or "").strip()
        if not addr or not (addr.startswith("addr1") or addr.startswith("addr_test1")):
            raise ValueError("Enter a valid Cardano address (addr1... or addr_test1...).")
        pkh = (operator_pkh or "").strip()
        if not pkh:
            import hashlib

            pkh = hashlib.blake2b(addr.encode("utf-8"), digest_size=28).hexdigest()
        roles = list(user["roles"])
        if grant_operator and "operator" not in roles:
            roles.append("operator")
        handle = (
            (default_designer_handle or "").strip()[:40]
            if default_designer_handle is not None
            else user.get("default_designer_handle", "")
        )
        with self._lock, self._connect() as conn:
            conn.execute(
                """
                UPDATE users
                SET cardano_address = ?, operator_pkh = ?, default_designer_handle = ?, roles_json = ?
                WHERE user_id = ?
                """,
                (addr, pkh, handle, json.dumps(roles), user_id),
            )
        return self.get_user(user_id)  # type: ignore[return-value]

    def create_magic_link(
        self,
        token_hash: str,
        email: str,
        display_name: str = "",
        intended_role: str = "buyer",
        ttl_seconds: int = 900,
    ) -> Dict[str, Any]:
        clean_email = (email or "").strip().lower()
        if not clean_email or "@" not in clean_email:
            raise ValueError("Valid email address is required.")
        role = (intended_role or "buyer").strip().lower()
        if role not in ("buyer", "designer", "operator"):
            role = "buyer"
        now = int(time.time())
        expires_at = now + max(60, int(ttl_seconds))
        with self._lock, self._connect() as conn:
            conn.execute(
                """
                INSERT INTO magic_links (token_hash, email, display_name, intended_role, expires_at, used_at, created_at)
                VALUES (?, ?, ?, ?, ?, NULL, ?)
                """,
                (token_hash, clean_email, (display_name or "").strip()[:80], role, expires_at, now),
            )
        return {"email": clean_email, "intended_role": role, "expires_at": expires_at}

    def consume_magic_link(self, token_hash: str) -> Dict[str, Any]:
        now = int(time.time())
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT * FROM magic_links WHERE token_hash = ?", (token_hash,)
            ).fetchone()
            if not row:
                raise ValueError("Invalid sign-in link.")
            if row["used_at"] is not None:
                raise ValueError("Sign-in link has already been used.")
            if int(row["expires_at"]) < now:
                raise ValueError("Sign-in link has expired. Please request a new one.")
            cur = conn.execute(
                "UPDATE magic_links SET used_at = ? WHERE token_hash = ? AND used_at IS NULL",
                (now, token_hash),
            )
            if cur.rowcount != 1:
                raise ValueError("Sign-in link has already been used.")
            email = str(row["email"])
            display_name = str(row["display_name"] or "")
            intended_role = str(row["intended_role"] or "buyer")

        grant = [intended_role] if intended_role in ("designer", "operator") else []
        user = self.upsert_user_by_email(
            email=email,
            display_name=display_name,
            auth_provider="magic_link",
            grant_roles=grant,
        )
        return {"user": user, "intended_role": intended_role}

    def list_orders_for_buyer(self, user_id: str) -> List[Dict[str, Any]]:
        uid = (user_id or "").strip()
        if not uid:
            return []
        with self._lock, self._connect() as conn:
            rows = conn.execute(
                "SELECT * FROM orders WHERE buyer_user_id = ? ORDER BY created_at DESC",
                (uid,),
            ).fetchall()
            return [dict(r) for r in rows]

    def list_printers_for_operator(
        self, user_id: str, include_shared_demo: bool = True
    ) -> List[Dict[str, Any]]:
        uid = (user_id or "").strip()
        if not uid:
            return []
        with self._lock, self._connect() as conn:
            if include_shared_demo:
                rows = conn.execute(
                    """
                    SELECT * FROM printers
                    WHERE owner_user_id = ? OR owner_user_id = ''
                    ORDER BY (owner_user_id = ?) DESC, bond_lovelace DESC, jobs_completed DESC
                    """,
                    (uid, uid),
                ).fetchall()
            else:
                rows = conn.execute(
                    """
                    SELECT * FROM printers
                    WHERE owner_user_id = ?
                    ORDER BY bond_lovelace DESC, jobs_completed DESC
                    """,
                    (uid,),
                ).fetchall()
            out = []
            for r in rows:
                usd, hrs, roy_ada = self._active_queue_stats(conn, r["machine_id"])
                out.append(self._enrich_printer(r, usd, hrs, roy_ada))
            return out

    def list_orders_for_operator(
        self, user_id: str, include_shared_demo: bool = True
    ) -> List[Dict[str, Any]]:
        printers = self.list_printers_for_operator(user_id, include_shared_demo=include_shared_demo)
        mids = [p["machine_id"] for p in printers]
        if not mids:
            return []
        placeholders = ",".join("?" for _ in mids)
        with self._lock, self._connect() as conn:
            rows = conn.execute(
                f"SELECT * FROM orders WHERE machine_id IN ({placeholders}) ORDER BY created_at DESC",
                tuple(mids),
            ).fetchall()
            return [dict(r) for r in rows]

    def printer_owned_by(self, machine_id: str, user_id: str) -> bool:
        """Returns True if printer is an unowned demo node or owned by user_id; False if owned by another operator."""
        p = self.get_printer(machine_id)
        if not p:
            return True
        owner = str(p.get("owner_user_id") or "").strip()
        if not owner:
            return True
        return owner == (user_id or "").strip()

    # ------------------------------------------------------------------
    # Uber-Style Open Job Pool (Broadcast -> First Qualified Operator Claims)
    # ------------------------------------------------------------------

    def list_open_pool_orders(self) -> List[Dict[str, Any]]:
        """List all open jobs waiting in the Uber-style operator dispatch pool, sorted by payout & urgency.

        Buyer street address and full name are redacted until an operator claims the job.
        """
        with self._lock, self._connect() as conn:
            rows = conn.execute(
                """
                SELECT * FROM orders
                WHERE fulfillment_status = 'open_for_claim'
                ORDER BY turnaround_hours ASC, total_usd DESC, created_at ASC
                """
            ).fetchall()
            sanitized: List[Dict[str, Any]] = []
            for r in rows:
                d = dict(r)
                raw_zip = str(d.get("shipping_zip") or "").strip()
                d["buyer_name"] = "Verified Buyer"
                d["shipping_address"] = ""
                d["shipping_zip"] = f"{raw_zip[:3]}**" if len(raw_zip) >= 3 else ""
                sanitized.append(d)
            return sanitized

    def release_order_to_pool(self, order_id: str, released_by_machine_id: str = "") -> Dict[str, Any]:
        """Allow an operator who cannot print a queued job to release it cleanly to the Uber Open Pool."""
        order = self.get_order(order_id)
        if not order:
            raise KeyError(f"Order not found: {order_id}")
        if order["fulfillment_status"] in ("shipped", "slashed_missed_deadline", "refunded_by_operator"):
            raise ValueError(f"Order {order_id} is already {order['fulfillment_status']} and cannot be released.")
        prev_mid = released_by_machine_id or str(order.get("machine_id") or "")
        with self._lock, self._connect() as conn:
            conn.execute(
                """
                UPDATE orders
                SET fulfillment_status = 'open_for_claim',
                    released_from = ?,
                    machine_id = 'POOL',
                    print_job_id = ''
                WHERE order_id = ?
                """,
                (prev_mid, order_id),
            )
        return self.get_order(order_id)  # type: ignore[return-value]

    def claim_pool_order_atomic(
        self,
        order_id: str,
        machine_id: str,
        fields: Dict[str, Any],
    ) -> Dict[str, Any]:
        """Atomically lock an open_for_claim order to the first claiming bonded operator (prevents double-claim)."""
        params = dict(fields)
        params["machine_id"] = machine_id
        params["order_id"] = order_id
        cols = ", ".join(f"{k} = :{k}" for k in params if k != "order_id")
        with self._lock, self._connect() as conn:
            cur = conn.execute(
                f"UPDATE orders SET {cols} WHERE order_id = :order_id AND fulfillment_status = 'open_for_claim'",
                params,
            )
            if cur.rowcount != 1:
                raise ValueError(f"Order {order_id} was already claimed by another operator.")
        return self.get_order(order_id)  # type: ignore[return-value]

    # ------------------------------------------------------------------
    # Zero-Result Search Telemetry (Guides Future Catalog Design Batches)
    # ------------------------------------------------------------------

    def record_zero_search(self, raw_query: str) -> None:
        """Increment counter for a shopper search query that returned 0 catalog matches."""
        clean = " ".join((raw_query or "").strip().split())[:120]
        if len(clean) < 2:
            return
        norm = clean.lower()
        now = int(time.time())
        with self._lock, self._connect() as conn:
            conn.execute(
                """
                INSERT INTO search_misses (query_norm, sample_query, miss_count, last_seen_at)
                VALUES (?, ?, 1, ?)
                ON CONFLICT(query_norm) DO UPDATE SET
                    miss_count = miss_count + 1,
                    sample_query = excluded.sample_query,
                    last_seen_at = excluded.last_seen_at
                """,
                (norm, clean, now),
            )

    def list_zero_searches(self, limit: int = 200) -> List[Dict[str, Any]]:
        """Return top zero-result shopper queries ordered by miss count descending."""
        lim = max(1, min(1000, int(limit or 200)))
        with self._lock, self._connect() as conn:
            rows = conn.execute(
                """
                SELECT query_norm AS query, sample_query, miss_count AS count, last_seen_at
                FROM search_misses
                ORDER BY miss_count DESC, last_seen_at DESC
                LIMIT ?
                """,
                (lim,),
            ).fetchall()
            return [dict(r) for r in rows]
