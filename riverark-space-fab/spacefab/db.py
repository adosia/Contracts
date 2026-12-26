"""SQLite persistence for ADA-bonded printers, riverArk USD orders, and Cardano attestations."""

from __future__ import annotations

import json
import os
import secrets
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
from .evidence_guard import DEFAULT_PHASH_MAX_HAMMING, hamming_distance_hex
from .slicer import ALL_MATERIALS, BASE_HANDLING_USD

MIN_PRICE_MULTIPLIER = 0.70
MAX_PRICE_MULTIPLIER = 2.00
ALLOWED_TURNAROUND_HOURS = (24, 48, 72)
SUPPORTED_SHOP_CURRENCIES = (
    "USD", "EUR", "GBP", "CAD", "AUD", "CHF", "JPY", "MXN", "BRL", "NZD", "SEK", "NOK"
)


def normalize_shop_currency(raw: Any) -> str:
    cur = str(raw or "USD").strip().upper()[:6]
    return cur if cur in SUPPORTED_SHOP_CURRENCIES else "USD"


def normalize_free_shipping_threshold(enabled: Any, raw_threshold: Any) -> tuple[int, float]:
    is_on = 1 if bool(enabled) and str(enabled).strip().lower() not in ("0", "false", "no", "off", "") else 0
    try:
        val = round(max(0.0, float(raw_threshold or 0.0)), 2)
    except Exception:
        val = 0.0
    if not is_on or val <= 0.0:
        return (0, 0.0)
    return (1, min(val, 10000.0))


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


VALID_REGIONS = (
    "US",
    "PR",
    "CA",
    "UK",
    "EU",
    "AU",
    "GLOBAL",
)

_LEGACY_REGION_MAP = {
    "US-EAST": "US",
    "US-CENTRAL": "US",
    "US-WEST": "US",
    "USA": "US",
    "PUERTO-RICO": "PR",
    "EU-WEST": "EU",
    "EU-CENTRAL": "EU",
}


def normalize_regions(raw: Any, fallback: str = "US") -> Tuple[str, List[str]]:
    """Normalize a single region, comma-separated regions, or list of regions."""
    parts: List[str] = []
    if isinstance(raw, (list, tuple, set)):
        for item in raw:
            for sub in str(item or "").split(","):
                tok = sub.strip().upper()
                if tok:
                    parts.append(tok)
    elif isinstance(raw, str):
        stripped = raw.strip()
        if stripped.startswith("["):
            try:
                parsed = json.loads(stripped)
                if isinstance(parsed, list):
                    for item in parsed:
                        tok = str(item or "").strip().upper()
                        if tok:
                            parts.append(tok)
            except Exception:
                parts = [s.strip().upper() for s in stripped.split(",") if s.strip()]
        else:
            parts = [s.strip().upper() for s in stripped.split(",") if s.strip()]
    out: List[str] = []
    seen = set()
    for p in parts:
        clean = "".join(ch for ch in p if ch.isalnum() or ch == "-")[:16]
        clean = _LEGACY_REGION_MAP.get(clean, clean)
        if clean and clean not in seen:
            seen.add(clean)
            out.append(clean)
    if not out:
        fb = [_LEGACY_REGION_MAP.get(s.strip().upper(), s.strip().upper()) for s in str(fallback or "US").split(",") if s.strip()]
        out = list(dict.fromkeys(fb)) or ["US"]
    csv_val = ",".join(out)[:120]
    return csv_val, out


def _single_region_transit_hours(
    p_reg: str,
    p_zip: str,
    b_pref: str,
    b_zip: str,
) -> int:
    p_pref = str(p_reg or "US").strip().upper().split("-")[0]
    if b_pref == "ANY" or p_pref in ("GLOBAL", "ANY"):
        return 48
    if p_pref == b_pref:
        if p_zip and b_zip and p_zip[:2] == b_zip[:2]:
            return 24  # Local metro / same postal zone (1-day ground)
        if p_zip and b_zip and p_zip[:1] == b_zip[:1]:
            return 36  # Same regional hub
        return 48      # Domestic standard ground
    if {p_pref, b_pref} <= {"US", "PR"}:
        return 60      # USPS domestic US mainland <-> Puerto Rico
    if {p_pref, b_pref} <= {"EU", "UK"}:
        return 72      # Cross-channel EU <-> UK
    if {p_pref, b_pref} <= {"US", "CA", "PR"}:
        return 84      # Cross-border North America
    return 120         # Intercontinental transit


def estimate_transit_hours(
    printer_region: str,
    printer_postal: str,
    buyer_region: str,
    buyer_zip: str = "",
) -> int:
    """Estimate carrier transit hours across one or multiple printer shipping regions."""
    _, regions = normalize_regions(printer_region)
    b_pref = str(buyer_region or "US").strip().upper().split("-")[0]
    p_zip = "".join(ch for ch in str(printer_postal or "").upper() if ch.isalnum())
    b_zip = "".join(ch for ch in str(buyer_zip or "").upper() if ch.isalnum())
    return min(_single_region_transit_hours(r, p_zip, b_pref, b_zip) for r in regions)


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

CREATE TABLE IF NOT EXISTS operator_accounts (
    user_id TEXT PRIMARY KEY,
    shop_name TEXT NOT NULL DEFAULT '',
    region_code TEXT NOT NULL DEFAULT 'US-EAST',
    postal_code TEXT NOT NULL DEFAULT '',
    cardano_address TEXT NOT NULL DEFAULT '',
    operator_pkh TEXT NOT NULL DEFAULT '',
    stake_key_hash TEXT NOT NULL DEFAULT '',
    cip68_asset_id TEXT NOT NULL DEFAULT '',
    bond_lovelace INTEGER NOT NULL DEFAULT 0,
    bond_status TEXT NOT NULL DEFAULT 'Unbonded',
    bond_tx_hash TEXT NOT NULL DEFAULT '',
    cooldown_unlock_at INTEGER,
    royalty_wallet_address TEXT NOT NULL DEFAULT '',
    royalty_wallet_ada REAL NOT NULL DEFAULT 0.0,
    stripe_account_id TEXT NOT NULL DEFAULT '',
    accepts_card INTEGER NOT NULL DEFAULT 1,
    riverark_api_key TEXT NOT NULL DEFAULT '',
    riverark_base_url TEXT NOT NULL DEFAULT 'https://ark.riverark.io',
    price_multiplier REAL NOT NULL DEFAULT 1.0,
    turnaround_hours INTEGER NOT NULL DEFAULT 48,
    shop_currency TEXT NOT NULL DEFAULT 'USD',
    free_shipping_enabled INTEGER NOT NULL DEFAULT 0,
    free_shipping_threshold REAL NOT NULL DEFAULT 0.0,
    updated_at INTEGER NOT NULL DEFAULT 0
);

CREATE TABLE IF NOT EXISTS operator_wallet_bonds (
    user_id TEXT NOT NULL,
    operator_pkh TEXT NOT NULL,
    cardano_address TEXT NOT NULL DEFAULT '',
    bond_lovelace INTEGER NOT NULL DEFAULT 0,
    bond_status TEXT NOT NULL DEFAULT 'Active',
    cooldown_unlock_at INTEGER,
    bond_tx_hash TEXT NOT NULL DEFAULT '',
    cip68_asset_id TEXT NOT NULL DEFAULT '',
    updated_at INTEGER NOT NULL DEFAULT 0,
    PRIMARY KEY (user_id, operator_pkh)
);
CREATE INDEX IF NOT EXISTS idx_operator_wallet_bonds_user ON operator_wallet_bonds(user_id);

CREATE TABLE IF NOT EXISTS bounty_pool_ledger (
    entry_id INTEGER PRIMARY KEY AUTOINCREMENT,
    entry_type TEXT NOT NULL,
    amount_lovelace INTEGER NOT NULL,
    user_id TEXT NOT NULL DEFAULT '',
    cardano_address TEXT NOT NULL DEFAULT '',
    tx_hash TEXT NOT NULL DEFAULT '',
    notes TEXT NOT NULL DEFAULT '',
    created_at INTEGER NOT NULL
);

CREATE TABLE IF NOT EXISTS bounty_asset_pools (
    asset_key TEXT PRIMARY KEY,
    ticker TEXT NOT NULL,
    display_name TEXT NOT NULL DEFAULT '',
    policy_id TEXT NOT NULL DEFAULT '',
    asset_name_hex TEXT NOT NULL DEFAULT '',
    decimals INTEGER NOT NULL DEFAULT 6,
    reward_per_print REAL NOT NULL DEFAULT 5.0,
    deposited_amount REAL NOT NULL DEFAULT 0.0,
    allocated_amount REAL NOT NULL DEFAULT 0.0,
    claimed_amount REAL NOT NULL DEFAULT 0.0,
    active INTEGER NOT NULL DEFAULT 1,
    updated_at INTEGER NOT NULL DEFAULT 0
);

CREATE TABLE IF NOT EXISTS bounty_asset_deposits (
    deposit_id TEXT PRIMARY KEY,
    asset_key TEXT NOT NULL,
    ticker TEXT NOT NULL,
    policy_id TEXT NOT NULL DEFAULT '',
    asset_name_hex TEXT NOT NULL DEFAULT '',
    decimals INTEGER NOT NULL DEFAULT 6,
    amount REAL NOT NULL,
    reward_per_print REAL NOT NULL DEFAULT 0.0,
    user_id TEXT NOT NULL DEFAULT '',
    cardano_address TEXT NOT NULL DEFAULT '',
    tx_hash TEXT NOT NULL DEFAULT '',
    notes TEXT NOT NULL DEFAULT '',
    created_at INTEGER NOT NULL
);

CREATE TABLE IF NOT EXISTS test_print_asset_claims (
    asset_claim_id TEXT PRIMARY KEY,
    claim_id TEXT NOT NULL,
    user_id TEXT NOT NULL,
    design_key TEXT NOT NULL,
    asset_key TEXT NOT NULL,
    ticker TEXT NOT NULL,
    policy_id TEXT NOT NULL DEFAULT '',
    asset_name_hex TEXT NOT NULL DEFAULT '',
    decimals INTEGER NOT NULL DEFAULT 6,
    reward_amount REAL NOT NULL DEFAULT 0.0,
    status TEXT NOT NULL DEFAULT 'claimable',
    claim_destination TEXT NOT NULL DEFAULT '',
    claim_address TEXT NOT NULL DEFAULT '',
    claim_tx_hash TEXT NOT NULL DEFAULT '',
    created_at INTEGER NOT NULL,
    claimed_at INTEGER
);
CREATE INDEX IF NOT EXISTS idx_tp_asset_claims_user ON test_print_asset_claims(user_id, status);

CREATE TABLE IF NOT EXISTS test_plate_sessions (
    session_id TEXT PRIMARY KEY,
    user_id TEXT NOT NULL,
    challenge_nonce TEXT NOT NULL,
    design_keys_json TEXT NOT NULL DEFAULT '[]',
    est_print_minutes REAL NOT NULL DEFAULT 30.0,
    min_wait_minutes REAL NOT NULL DEFAULT 10.0,
    status TEXT NOT NULL DEFAULT 'open',
    created_at INTEGER NOT NULL,
    used_at INTEGER
);
CREATE INDEX IF NOT EXISTS idx_test_plate_sessions_user ON test_plate_sessions(user_id, status);

CREATE TABLE IF NOT EXISTS test_print_claims (
    claim_id TEXT PRIMARY KEY,
    user_id TEXT NOT NULL,
    design_key TEXT NOT NULL,
    material_used TEXT NOT NULL DEFAULT 'PETG',
    print_score INTEGER NOT NULL DEFAULT 5,
    fit_score INTEGER NOT NULL DEFAULT 5,
    notes TEXT NOT NULL DEFAULT '',
    evidence_url TEXT NOT NULL DEFAULT '',
    evidence_sha256 TEXT NOT NULL DEFAULT '',
    evidence_phash TEXT NOT NULL DEFAULT '',
    image_width INTEGER NOT NULL DEFAULT 0,
    image_height INTEGER NOT NULL DEFAULT 0,
    plate_session_id TEXT NOT NULL DEFAULT '',
    challenge_nonce TEXT NOT NULL DEFAULT '',
    screen_score REAL NOT NULL DEFAULT 0.0,
    screen_notes TEXT NOT NULL DEFAULT '',
    release_after INTEGER NOT NULL DEFAULT 0,
    reviewed_by TEXT NOT NULL DEFAULT '',
    reviewed_at INTEGER,
    review_reason TEXT NOT NULL DEFAULT '',
    slash_voucher_json TEXT NOT NULL DEFAULT '',
    claim_receipt_hash TEXT NOT NULL DEFAULT '',
    reward_lovelace INTEGER NOT NULL DEFAULT 0,
    status TEXT NOT NULL DEFAULT 'pending_review',
    claim_destination TEXT NOT NULL DEFAULT '',
    claim_address TEXT NOT NULL DEFAULT '',
    oracle_signature_hex TEXT NOT NULL DEFAULT '',
    claim_tx_hash TEXT NOT NULL DEFAULT '',
    created_at INTEGER NOT NULL,
    claimed_at INTEGER
);
CREATE INDEX IF NOT EXISTS idx_test_print_claims_user ON test_print_claims(user_id);
CREATE INDEX IF NOT EXISTS idx_test_print_claims_design ON test_print_claims(design_key, status);

CREATE TABLE IF NOT EXISTS digital_licenses (
    license_id TEXT PRIMARY KEY,
    design_key TEXT NOT NULL,
    item_type TEXT NOT NULL DEFAULT 'single',
    item_name TEXT NOT NULL,
    license_tier TEXT NOT NULL,
    price_usd REAL NOT NULL,
    currency TEXT NOT NULL DEFAULT 'USD',
    designer_user_id TEXT NOT NULL DEFAULT '',
    designer_handle TEXT NOT NULL DEFAULT '',
    buyer_user_id TEXT NOT NULL DEFAULT '',
    buyer_email TEXT NOT NULL DEFAULT '',
    buyer_name TEXT NOT NULL DEFAULT '',
    payment_rail TEXT NOT NULL DEFAULT 'riverark',
    payment_status TEXT NOT NULL DEFAULT 'pending',
    invoice_ref TEXT NOT NULL DEFAULT '',
    payment_qr_data TEXT NOT NULL DEFAULT '',
    stripe_payment_intent_id TEXT NOT NULL DEFAULT '',
    download_token TEXT NOT NULL DEFAULT '',
    downloads_count INTEGER NOT NULL DEFAULT 0,
    created_at INTEGER NOT NULL,
    paid_at INTEGER
);
CREATE INDEX IF NOT EXISTS idx_digital_licenses_buyer ON digital_licenses(buyer_user_id);
CREATE INDEX IF NOT EXISTS idx_digital_licenses_designer ON digital_licenses(designer_user_id);

CREATE TABLE IF NOT EXISTS design_packs (
    pack_id TEXT PRIMARY KEY,
    name TEXT NOT NULL,
    description TEXT NOT NULL DEFAULT '',
    category TEXT NOT NULL DEFAULT 'Design Packs',
    designer_user_id TEXT NOT NULL,
    designer_handle TEXT NOT NULL DEFAULT 'Community Designer',
    design_keys_json TEXT NOT NULL DEFAULT '[]',
    personal_download_usd REAL NOT NULL DEFAULT 0.0,
    commercial_license_usd REAL NOT NULL DEFAULT 0.0,
    created_at INTEGER NOT NULL
);
CREATE INDEX IF NOT EXISTS idx_design_packs_designer ON design_packs(designer_user_id);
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
                    "shop_currency": "TEXT NOT NULL DEFAULT 'USD'",
                    "free_shipping_enabled": "INTEGER NOT NULL DEFAULT 0",
                    "free_shipping_threshold": "REAL NOT NULL DEFAULT 0.0",
                    "multi_color_capable": "INTEGER NOT NULL DEFAULT 0",
                },
            )
            self._ensure_columns(
                conn,
                "operator_accounts",
                {
                    "shop_currency": "TEXT NOT NULL DEFAULT 'USD'",
                    "free_shipping_enabled": "INTEGER NOT NULL DEFAULT 0",
                    "free_shipping_threshold": "REAL NOT NULL DEFAULT 0.0",
                    "multi_color_capable": "INTEGER NOT NULL DEFAULT 0",
                    "test_print_banned": "INTEGER NOT NULL DEFAULT 0",
                    "test_print_ban_reason": "TEXT NOT NULL DEFAULT ''",
                },
            )
            self._ensure_columns(
                conn,
                "test_print_claims",
                {
                    "evidence_phash": "TEXT NOT NULL DEFAULT ''",
                    "image_width": "INTEGER NOT NULL DEFAULT 0",
                    "image_height": "INTEGER NOT NULL DEFAULT 0",
                    "plate_session_id": "TEXT NOT NULL DEFAULT ''",
                    "challenge_nonce": "TEXT NOT NULL DEFAULT ''",
                    "screen_score": "REAL NOT NULL DEFAULT 0.0",
                    "screen_notes": "TEXT NOT NULL DEFAULT ''",
                    "release_after": "INTEGER NOT NULL DEFAULT 0",
                    "reviewed_by": "TEXT NOT NULL DEFAULT ''",
                    "reviewed_at": "INTEGER",
                    "review_reason": "TEXT NOT NULL DEFAULT ''",
                    "slash_voucher_json": "TEXT NOT NULL DEFAULT ''",
                    "claim_receipt_hash": "TEXT NOT NULL DEFAULT ''",
                },
            )
            self._ensure_columns(
                conn,
                "orders",
                {
                    "color": "TEXT NOT NULL DEFAULT 'obsidian'",
                    "color_mode": "TEXT NOT NULL DEFAULT 'single'",
                    "accent_color": "TEXT NOT NULL DEFAULT ''",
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
                    "oracle_fee_ada": "REAL NOT NULL DEFAULT 1.0",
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
                    "designer_stripe_account_id": "TEXT NOT NULL DEFAULT ''",
                    "designer_riverark_api_key": "TEXT NOT NULL DEFAULT ''",
                    "designer_riverark_base_url": "TEXT NOT NULL DEFAULT 'https://ark.riverark.io'",
                    "designer_currency": "TEXT NOT NULL DEFAULT 'USD'",
                    "billing_stripe_customer_id": "TEXT NOT NULL DEFAULT ''",
                    "billing_payment_method_id": "TEXT NOT NULL DEFAULT ''",
                    "billing_card_brand": "TEXT NOT NULL DEFAULT ''",
                    "billing_card_last4": "TEXT NOT NULL DEFAULT ''",
                    "billing_card_exp": "TEXT NOT NULL DEFAULT ''",
                    "billing_terms_accepted_at": "INTEGER NOT NULL DEFAULT 0",
                    "billing_terms_ip": "TEXT NOT NULL DEFAULT ''",
                    "billing_status": "TEXT NOT NULL DEFAULT 'none'",
                    "billing_past_due_since": "INTEGER NOT NULL DEFAULT 0",
                },
            )
            conn.executescript(
                """
                CREATE TABLE IF NOT EXISTS designer_fee_ledger (
                    ledger_id TEXT PRIMARY KEY,
                    designer_user_id TEXT NOT NULL DEFAULT '',
                    designer_handle TEXT NOT NULL DEFAULT '',
                    license_id TEXT NOT NULL UNIQUE,
                    design_key TEXT NOT NULL DEFAULT '',
                    item_name TEXT NOT NULL DEFAULT '',
                    license_tier TEXT NOT NULL DEFAULT 'personal',
                    gross_usd REAL NOT NULL DEFAULT 0.0,
                    fee_pct REAL NOT NULL DEFAULT 0.10,
                    fee_usd REAL NOT NULL DEFAULT 0.0,
                    currency TEXT NOT NULL DEFAULT 'USD',
                    payment_rail TEXT NOT NULL DEFAULT 'riverark',
                    original_invoice_ref TEXT NOT NULL DEFAULT '',
                    original_payment_ref TEXT NOT NULL DEFAULT '',
                    buyer_user_id TEXT NOT NULL DEFAULT '',
                    buyer_email TEXT NOT NULL DEFAULT '',
                    sale_paid_at INTEGER NOT NULL DEFAULT 0,
                    billing_status TEXT NOT NULL DEFAULT 'accrued',
                    billing_invoice_id TEXT NOT NULL DEFAULT '',
                    created_at INTEGER NOT NULL DEFAULT 0
                );
                CREATE INDEX IF NOT EXISTS idx_fee_ledger_designer ON designer_fee_ledger(designer_user_id, billing_status, created_at);
                CREATE TABLE IF NOT EXISTS designer_billing_invoices (
                    invoice_id TEXT PRIMARY KEY,
                    designer_user_id TEXT NOT NULL,
                    designer_handle TEXT NOT NULL DEFAULT '',
                    billing_entity TEXT NOT NULL DEFAULT 'Adosia (LoboLoco LLC)',
                    amount_usd REAL NOT NULL DEFAULT 0.0,
                    currency TEXT NOT NULL DEFAULT 'USD',
                    line_count INTEGER NOT NULL DEFAULT 0,
                    trigger_reason TEXT NOT NULL DEFAULT 'threshold',
                    stripe_payment_intent_id TEXT NOT NULL DEFAULT '',
                    card_summary TEXT NOT NULL DEFAULT '',
                    evidence_json TEXT NOT NULL DEFAULT '[]',
                    status TEXT NOT NULL DEFAULT 'pending',
                    failure_reason TEXT NOT NULL DEFAULT '',
                    created_at INTEGER NOT NULL DEFAULT 0,
                    paid_at INTEGER
                );
                CREATE INDEX IF NOT EXISTS idx_billing_invoices_designer ON designer_billing_invoices(designer_user_id, created_at);
                """
            )

    @staticmethod
    def _ensure_columns(conn: sqlite3.Connection, table: str, cols: Dict[str, str]) -> None:
        existing = {r[1] for r in conn.execute(f"PRAGMA table_info({table})").fetchall()}
        for col, ddl in cols.items():
            if col not in existing:
                conn.execute(f"ALTER TABLE {table} ADD COLUMN {col} {ddl}")

    def _seed_demo_printers(self) -> None:
        cur_env = (os.environ.get("ADOSIA_ENV") or "development").strip().lower()
        if cur_env in ("staging", "production"):
            return
        if (os.environ.get("ADOSIA_SEED_DEMO") or "").strip().lower() in ("0", "false", "no"):
            return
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
        reg_csv, reg_list = normalize_regions(d.get("region_code"))
        d["region_code"] = reg_csv
        d["regions"] = reg_list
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
        d["shop_currency"] = normalize_shop_currency(d.get("shop_currency"))
        fs_on, fs_thresh = normalize_free_shipping_threshold(
            d.get("free_shipping_enabled", 0), d.get("free_shipping_threshold", 0.0)
        )
        d["free_shipping_enabled"] = bool(fs_on)
        d["free_shipping_threshold"] = fs_thresh
        d["moonpay_topup_url"] = moonpay_ada_topup_url(rw_addr, default_usd=50)
        d["supported_materials"] = normalize_supported_materials(
            d.get("supported_materials_json"), allow_default=True
        )
        d["multi_color_capable"] = bool(d.get("multi_color_capable", 0))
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
                COALESCE(SUM(COALESCE(royalty_ada, 0.0) + COALESCE(oracle_fee_ada, 1.0) + 0.30), 0.0)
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
        import re as _re

        cur_env = (os.environ.get("ADOSIA_ENV") or "development").strip().lower()
        owner_user_id = str(data.get("owner_user_id") or "").strip()
        acct = None
        if owner_user_id:
            with self._lock, self._connect() as conn:
                r_acct = conn.execute(
                    "SELECT * FROM operator_accounts WHERE user_id = ?", (owner_user_id,)
                ).fetchone()
                if r_acct:
                    acct = dict(r_acct)

        printer_model = str(data.get("printer_model") or "Bambu Lab X1C").strip()
        machine_id = str(data.get("machine_id") or "").strip().upper()
        if not machine_id:
            if owner_user_id:
                slug = _re.sub(r"[^A-Z0-9]+", "-", printer_model.upper()).strip("-")[:14] or "PRINTER"
                uid_tag = _re.sub(r"[^A-Z0-9]", "", owner_user_id.upper())[-5:] or "OP"
                with self._lock, self._connect() as conn:
                    cnt = conn.execute(
                        "SELECT COUNT(*) FROM printers WHERE owner_user_id = ?", (owner_user_id,)
                    ).fetchone()[0]
                machine_id = f"{slug}-{uid_tag}-{cnt + 1:02d}"
            else:
                raise ValueError("machine_id is required.")

        raw_bond = data.get("bond_ada")
        if raw_bond is not None and str(raw_bond).strip() != "":
            bond_ada = float(raw_bond)
        elif acct is not None:
            bond_ada = float(acct.get("bond_lovelace") or 0) / LOVELACE_PER_ADA
        else:
            bond_ada = 0.0

        if not owner_user_id and bond_ada < MIN_BOND_ADA:
            raise ValueError(f"Initial ADA bond must be at least {int(MIN_BOND_ADA)} ADA.")

        now = int(time.time())
        bond_lovelace = int(round(max(0.0, bond_ada) * LOVELACE_PER_ADA))
        printer_status = "Active" if bond_ada >= MIN_BOND_ADA else "AwaitingBond"
        if acct and acct.get("bond_status") == "Cooldown":
            printer_status = "Cooldown"

        display_name = str(data.get("display_name") or "").strip()
        if not display_name:
            shop_prefix = (acct.get("shop_name") or "").strip() if acct else ""
            display_name = f"{shop_prefix} - {printer_model}" if shop_prefix else printer_model
        region_code, _ = normalize_regions(
            data.get("regions") or data.get("region_code"),
            fallback=(acct.get("region_code") if acct else "US-EAST") or "US-EAST",
        )
        operator_pkh = str(
            data.get("operator_pkh") or (acct.get("operator_pkh") if acct else "") or ("0" * 56)
        ).strip()
        stake_key_hash = str(
            data.get("stake_key_hash") or (acct.get("stake_key_hash") if acct else "") or ("f" * 56)
        ).strip()
        riverark_api_key = str(
            data.get("riverark_api_key") or (acct.get("riverark_api_key") if acct else "") or ""
        ).strip()
        riverark_base_url = str(
            data.get("riverark_base_url") or (acct.get("riverark_base_url") if acct else "") or "https://ark.riverark.io"
        ).strip()
        printer_driver = str(
            data.get("printer_driver") or ("manual" if owner_user_id else "sim")
        ).strip().lower()
        printer_endpoint = str(data.get("printer_endpoint") or "").strip()
        printer_api_key = str(data.get("printer_api_key") or "").strip()
        bambu_serial = str(data.get("bambu_serial") or "").strip()
        bambu_access_code = str(data.get("bambu_access_code") or "").strip()
        stripe_account_id = str(
            data.get("stripe_account_id") or (acct.get("stripe_account_id") if acct else "") or ""
        ).strip()
        accepts_card = 1 if data.get("accepts_card", acct.get("accepts_card", 1) if acct else True) else 0
        royalty_wallet_address = str(
            data.get("royalty_wallet_address") or (acct.get("royalty_wallet_address") if acct else "") or ""
        ).strip()
        default_royalty = 0.0 if cur_env in ("staging", "production") else 125.0
        if data.get("royalty_wallet_ada") is not None:
            royalty_wallet_ada = float(data.get("royalty_wallet_ada"))
        elif acct is not None:
            royalty_wallet_ada = float(acct.get("royalty_wallet_ada") or 0.0)
        else:
            royalty_wallet_ada = default_royalty
        price_multiplier = clamp_price_multiplier(
            data.get("price_multiplier") if data.get("price_multiplier") is not None else (acct.get("price_multiplier", 1.0) if acct else 1.0)
        )
        turnaround_hours = clamp_turnaround_hours(
            data.get("turnaround_hours") if data.get("turnaround_hours") is not None else (acct.get("turnaround_hours", 48) if acct else 48)
        )
        postal_code = str(
            data.get("postal_code") or (acct.get("postal_code") if acct else "") or ""
        ).strip().upper()[:16]
        raw_mats = data.get("supported_materials")
        if raw_mats is not None:
            supported_mats = normalize_supported_materials(raw_mats, allow_default=False)
        else:
            supported_mats = list(ALL_MATERIALS)
        supported_mats_json = json.dumps(supported_mats)
        multi_color_capable = 1 if data.get("multi_color_capable", False) else 0
        has_mc_flag = "multi_color_capable" in data

        with self._lock, self._connect() as conn:
            existing = conn.execute(
                "SELECT machine_id FROM printers WHERE machine_id = ?", (machine_id,)
            ).fetchone()
            if existing:
                conn.execute(
                    """
                    UPDATE printers
                    SET display_name = ?, region_code = ?, operator_pkh = ?,
                        stake_key_hash = ?, bond_lovelace = ?, status = ?,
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
                        postal_code = CASE WHEN ? != '' THEN ? ELSE postal_code END,
                        multi_color_capable = CASE WHEN ? = 1 THEN ? ELSE multi_color_capable END
                    WHERE machine_id = ?
                    """,
                    (
                        display_name,
                        region_code,
                        operator_pkh,
                        stake_key_hash,
                        bond_lovelace,
                        printer_status,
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
                        1 if has_mc_flag else 0,
                        multi_color_capable,
                        machine_id,
                    ),
                )
            else:
                conn.execute(
                    """
                    INSERT INTO printers (
                        machine_id, display_name, region_code, operator_pkh,
                        stake_key_hash, cip68_asset_id, bond_lovelace, status,
                        riverark_api_key, riverark_base_url, printer_driver,
                        printer_model, printer_endpoint, printer_api_key,
                        bambu_serial, bambu_access_code, stripe_account_id,
                        accepts_card, royalty_wallet_address, royalty_wallet_ada,
                        supported_materials_json, owner_user_id,
                        price_multiplier, turnaround_hours, postal_code, multi_color_capable, created_at
                    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                    """,
                    (
                        machine_id,
                        display_name,
                        region_code,
                        operator_pkh,
                        stake_key_hash,
                        f"000643b0{machine_id.encode().hex()[:48]}",
                        bond_lovelace,
                        printer_status,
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
                        multi_color_capable,
                        now,
                    ),
                )
            if owner_user_id:
                self._sync_account_to_printers(conn, owner_user_id)
            if "shop_currency" in data or "free_shipping_enabled" in data or "free_shipping_threshold" in data:
                sc = normalize_shop_currency(data.get("shop_currency", "USD"))
                fs_on, fs_th = normalize_free_shipping_threshold(
                    data.get("free_shipping_enabled", False),
                    data.get("free_shipping_threshold", 0.0),
                )
                conn.execute(
                    "UPDATE printers SET shop_currency = ?, free_shipping_enabled = ?, free_shipping_threshold = ? WHERE machine_id = ?",
                    (sc, fs_on, fs_th, machine_id),
                )
        return self.get_printer(machine_id)  # type: ignore[return-value]

    def update_printer_materials(
        self,
        machine_id: str,
        materials: Any = None,
        multi_color_capable: Any = None,
    ) -> Dict[str, Any]:
        """Update the filament materials and multi-color (AMS/MMU) capability of a printer node."""
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT machine_id FROM printers WHERE machine_id = ?", (machine_id,)
            ).fetchone()
            if not row:
                raise KeyError(f"Printer not found: {machine_id}")
            if materials is not None:
                valid = normalize_supported_materials(materials, allow_default=False)
                conn.execute(
                    "UPDATE printers SET supported_materials_json = ? WHERE machine_id = ?",
                    (json.dumps(valid), machine_id),
                )
            if multi_color_capable is not None:
                conn.execute(
                    "UPDATE printers SET multi_color_capable = ? WHERE machine_id = ?",
                    (1 if bool(multi_color_capable) else 0, machine_id),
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
        row_data.setdefault("oracle_fee_ada", 1.0)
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
        row_data.setdefault("color_mode", "single")
        row_data.setdefault("accent_color", "")
        with self._lock, self._connect() as conn:
            conn.execute(
                """
                INSERT INTO orders (
                    order_id, model_id, model_name, item_type, parts_json, material, color,
                    color_mode, accent_color,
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
                    :color_mode, :accent_color,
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

    # ------------------------------------------------------------------
    # Operator Account (Single Account-Level ADA Bond + Shop Payouts)
    # ------------------------------------------------------------------

    def _ensure_wallet_bonds_backfilled(self, conn: sqlite3.Connection, uid: str) -> None:
        """Backfill legacy single-wallet operator_accounts bond into operator_wallet_bonds once."""
        cnt = conn.execute(
            "SELECT COUNT(*) AS c FROM operator_wallet_bonds WHERE user_id = ?", (uid,)
        ).fetchone()["c"]
        if cnt > 0:
            return
        acct = conn.execute(
            "SELECT * FROM operator_accounts WHERE user_id = ?", (uid,)
        ).fetchone()
        if not acct:
            return
        bond_ll = int(acct["bond_lovelace"] or 0)
        raw_st = str(acct["bond_status"] or "Unbonded")
        if bond_ll <= 0 and raw_st not in ("Cooldown", "Retired"):
            return
        c_addr = str(acct["cardano_address"] or "").strip()
        pkh = str(acct["operator_pkh"] or "").strip().lower() or (c_addr[:56] if c_addr else "primary")
        st = raw_st if raw_st in ("Active", "Cooldown", "Retired") else ("Active" if bond_ll > 0 else "Retired")
        conn.execute(
            """
            INSERT OR IGNORE INTO operator_wallet_bonds (
                user_id, operator_pkh, cardano_address, bond_lovelace,
                bond_status, cooldown_unlock_at, bond_tx_hash, cip68_asset_id, updated_at
            ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)
            """,
            (
                uid,
                pkh,
                c_addr,
                bond_ll,
                st,
                acct["cooldown_unlock_at"],
                str(acct["bond_tx_hash"] or ""),
                str(acct["cip68_asset_id"] or ""),
                int(acct["updated_at"] or time.time()),
            ),
        )

    def _recompute_account_bond_totals(self, conn: sqlite3.Connection, uid: str) -> None:
        """Aggregate all wallet_bonds for a user into operator_accounts and sync printers."""
        rows = conn.execute(
            "SELECT * FROM operator_wallet_bonds WHERE user_id = ? ORDER BY updated_at DESC",
            (uid,),
        ).fetchall()
        active_ll = sum(int(r["bond_lovelace"] or 0) for r in rows if r["bond_status"] == "Active" and int(r["bond_lovelace"] or 0) > 0)
        cooldown_rows = [r for r in rows if r["bond_status"] == "Cooldown" and int(r["bond_lovelace"] or 0) > 0]
        cooldown_ll = sum(int(r["bond_lovelace"] or 0) for r in cooldown_rows)
        any_retired = any(r["bond_status"] == "Retired" for r in rows)
        primary_row = next((r for r in rows if r["bond_status"] == "Active" and int(r["bond_lovelace"] or 0) > 0), None)
        if not primary_row and cooldown_rows:
            primary_row = cooldown_rows[0]
        if not primary_row and rows:
            primary_row = rows[0]

        if active_ll > 0:
            agg_ll = active_ll
            agg_status = "Active" if (active_ll / LOVELACE_PER_ADA) >= MIN_BOND_ADA else "Unbonded"
            agg_unlock = None
        elif cooldown_ll > 0:
            agg_ll = cooldown_ll
            agg_status = "Cooldown"
            unlocks = [int(r["cooldown_unlock_at"]) for r in cooldown_rows if r["cooldown_unlock_at"]]
            agg_unlock = min(unlocks) if unlocks else None
        else:
            agg_ll = 0
            agg_status = "Retired" if any_retired else "Unbonded"
            agg_unlock = None

        now = int(time.time())
        p_addr = str(primary_row["cardano_address"] or "") if primary_row else ""
        p_pkh = str(primary_row["operator_pkh"] or "") if primary_row else ""
        p_tx = str(primary_row["bond_tx_hash"] or "") if primary_row else ""
        conn.execute(
            """
            UPDATE operator_accounts
            SET bond_lovelace = ?,
                bond_status = ?,
                cooldown_unlock_at = ?,
                cardano_address = CASE WHEN ? != '' THEN ? ELSE cardano_address END,
                operator_pkh = CASE WHEN ? != '' THEN ? ELSE operator_pkh END,
                bond_tx_hash = CASE WHEN ? != '' THEN ? ELSE bond_tx_hash END,
                updated_at = ?
            WHERE user_id = ?
            """,
            (agg_ll, agg_status, agg_unlock, p_addr, p_addr, p_pkh, p_pkh, p_tx, p_tx, now, uid),
        )
        self._sync_account_to_printers(conn, uid)

    def _serialize_wallet_bonds(self, rows: List[sqlite3.Row]) -> List[Dict[str, Any]]:
        now_ts = int(time.time())
        order_rank = {"Active": 0, "Cooldown": 1, "Retired": 2, "Unbonded": 3}
        out: List[Dict[str, Any]] = []
        for r in rows:
            ll = int(r["bond_lovelace"] or 0)
            ada = round(ll / LOVELACE_PER_ADA, 2)
            st = str(r["bond_status"] or "Active")
            unlock_at = r["cooldown_unlock_at"]
            cd_rem = max(0, int(unlock_at) - now_ts) if (st == "Cooldown" and unlock_at) else 0
            cd_ready = bool(st == "Cooldown" and ll > 0 and cd_rem == 0)
            out.append(
                {
                    "operator_pkh": str(r["operator_pkh"] or ""),
                    "cardano_address": str(r["cardano_address"] or ""),
                    "bond_lovelace": ll,
                    "bond_ada": ada,
                    "bond_status": st,
                    "cooldown_unlock_at": unlock_at,
                    "cooldown_remaining_seconds": cd_rem,
                    "cooldown_ready": cd_ready,
                    "bond_tx_hash": str(r["bond_tx_hash"] or ""),
                    "cip68_asset_id": str(r["cip68_asset_id"] or ""),
                    "updated_at": int(r["updated_at"] or 0),
                }
            )
        out.sort(key=lambda x: (order_rank.get(x["bond_status"], 9), -x["bond_lovelace"], -x["updated_at"]))
        return out

    def _sync_account_to_printers(self, conn: sqlite3.Connection, user_id: str) -> None:
        """Propagate account-level bond, payouts, and shop settings to all printers owned by user_id."""
        r = conn.execute("SELECT * FROM operator_accounts WHERE user_id = ?", (user_id,)).fetchone()
        if not r:
            return
        acct = dict(r)
        bond_lovelace = int(acct.get("bond_lovelace") or 0)
        bond_ada = bond_lovelace / LOVELACE_PER_ADA
        status = "Active" if bond_ada >= MIN_BOND_ADA else "AwaitingBond"
        if acct.get("bond_status") == "Cooldown":
            status = "Cooldown"
        conn.execute(
            """
            UPDATE printers
            SET bond_lovelace = ?,
                status = ?,
                cooldown_unlock_at = ?,
                operator_pkh = CASE WHEN ? != '' THEN ? ELSE operator_pkh END,
                stake_key_hash = CASE WHEN ? != '' THEN ? ELSE stake_key_hash END,
                region_code = CASE WHEN ? != '' THEN ? ELSE region_code END,
                postal_code = CASE WHEN ? != '' THEN ? ELSE postal_code END,
                stripe_account_id = ?,
                accepts_card = ?,
                riverark_api_key = CASE WHEN ? != '' THEN ? ELSE riverark_api_key END,
                royalty_wallet_address = CASE WHEN ? != '' THEN ? ELSE royalty_wallet_address END,
                royalty_wallet_ada = ?,
                price_multiplier = ?,
                turnaround_hours = ?,
                shop_currency = ?,
                free_shipping_enabled = ?,
                free_shipping_threshold = ?
            WHERE owner_user_id = ?
            """,
            (
                bond_lovelace,
                status,
                acct.get("cooldown_unlock_at"),
                acct.get("operator_pkh") or "",
                acct.get("operator_pkh") or "",
                acct.get("stake_key_hash") or "",
                acct.get("stake_key_hash") or "",
                acct.get("region_code") or "",
                acct.get("region_code") or "",
                acct.get("postal_code") or "",
                acct.get("postal_code") or "",
                acct.get("stripe_account_id") or "",
                int(acct.get("accepts_card") if acct.get("accepts_card") is not None else 1),
                acct.get("riverark_api_key") or "",
                acct.get("riverark_api_key") or "",
                acct.get("royalty_wallet_address") or "",
                acct.get("royalty_wallet_address") or "",
                float(acct.get("royalty_wallet_ada") or 0.0),
                clamp_price_multiplier(acct.get("price_multiplier", 1.0)),
                clamp_turnaround_hours(acct.get("turnaround_hours", 48)),
                normalize_shop_currency(acct.get("shop_currency")),
                *normalize_free_shipping_threshold(
                    acct.get("free_shipping_enabled", 0),
                    acct.get("free_shipping_threshold", 0.0),
                ),
                user_id,
            ),
        )

    def get_operator_account(self, user_id: str) -> Dict[str, Any]:
        """Return the signed-in operator's single account bond, shop payouts, fleet, and setup status."""
        uid = str(user_id or "").strip()
        with self._lock, self._connect() as conn:
            u_row = conn.execute("SELECT * FROM users WHERE user_id = ?", (uid,)).fetchone()
            u = dict(u_row) if u_row else {}
            r = conn.execute("SELECT * FROM operator_accounts WHERE user_id = ?", (uid,)).fetchone()
            p_rows = conn.execute(
                "SELECT * FROM printers WHERE owner_user_id = ? ORDER BY created_at ASC", (uid,)
            ).fetchall()

            # Compute total active exposure across ALL printers owned by this operator (one shared bond!)
            total_exposure_usd = 0.0
            total_royalty_pending = 0.0
            total_completed = 0
            total_missed = 0
            printers: List[Dict[str, Any]] = []
            for pr in p_rows:
                usd, hrs, roy_ada = self._active_queue_stats(conn, pr["machine_id"])
                total_exposure_usd += usd
                total_royalty_pending += roy_ada
                total_completed += int(pr["jobs_completed"] or 0)
                total_missed += int(pr["jobs_missed"] or 0)
                printers.append(self._enrich_printer(pr, usd, hrs, roy_ada))

            self._ensure_wallet_bonds_backfilled(conn, uid)
            wb_rows = conn.execute(
                "SELECT * FROM operator_wallet_bonds WHERE user_id = ?", (uid,)
            ).fetchall()
            if r:
                acct = dict(r)
            else:
                # Backfill cleanly from existing owned printers if any, otherwise pure zero (NO dummy data!)
                max_bond_ll = max([int(pr["bond_lovelace"] or 0) for pr in p_rows], default=0)
                first_p = dict(p_rows[0]) if p_rows else {}
                acct = {
                    "user_id": uid,
                    "shop_name": str(u.get("display_name") or "").strip(),
                    "region_code": str(first_p.get("region_code") or "US-EAST"),
                    "postal_code": str(first_p.get("postal_code") or ""),
                    "cardano_address": str(u.get("cardano_address") or ""),
                    "operator_pkh": str(u.get("operator_pkh") or first_p.get("operator_pkh") or ""),
                    "stake_key_hash": str(first_p.get("stake_key_hash") or ""),
                    "cip68_asset_id": str(first_p.get("cip68_asset_id") or ""),
                    "bond_lovelace": max_bond_ll,
                    "bond_status": "Active" if (max_bond_ll / LOVELACE_PER_ADA) >= MIN_BOND_ADA else "Unbonded",
                    "bond_tx_hash": "",
                    "cooldown_unlock_at": first_p.get("cooldown_unlock_at"),
                    "royalty_wallet_address": str(first_p.get("royalty_wallet_address") or ""),
                    "royalty_wallet_ada": float(first_p.get("royalty_wallet_ada") or 0.0),
                    "stripe_account_id": str(first_p.get("stripe_account_id") or ""),
                    "accepts_card": int(first_p.get("accepts_card") if first_p else 1),
                    "riverark_api_key": str(first_p.get("riverark_api_key") or ""),
                    "riverark_base_url": str(first_p.get("riverark_base_url") or "https://ark.riverark.io"),
                    "price_multiplier": float(first_p.get("price_multiplier") or 1.0),
                    "turnaround_hours": int(first_p.get("turnaround_hours") or 48),
                    "updated_at": 0,
                }

        wallet_bonds = self._serialize_wallet_bonds(wb_rows)
        active_bond_ll = sum(w["bond_lovelace"] for w in wallet_bonds if w["bond_status"] == "Active" and w["bond_lovelace"] > 0)
        cooldown_bond_ll = sum(w["bond_lovelace"] for w in wallet_bonds if w["bond_status"] == "Cooldown" and w["bond_lovelace"] > 0)
        total_locked_ll = active_bond_ll + cooldown_bond_ll
        bond_ll = active_bond_ll if active_bond_ll > 0 else (cooldown_bond_ll if cooldown_bond_ll > 0 else int(acct.get("bond_lovelace") or 0))
        bond_ada = round(bond_ll / LOVELACE_PER_ADA, 2)
        active_bond_ada = round(active_bond_ll / LOVELACE_PER_ADA, 2)
        cooldown_bond_ada = round(cooldown_bond_ll / LOVELACE_PER_ADA, 2)
        total_locked_ada = round(total_locked_ll / LOVELACE_PER_ADA, 2)
        if active_bond_ada >= MIN_BOND_ADA:
            cap_info = compute_order_cap_usd(
                bond_lovelace=active_bond_ll,
                ada_usd=self.ada_usd,
                jobs_completed=total_completed,
                jobs_missed=total_missed,
                status="Active",
            )
            order_cap_usd = round(float(cap_info.get("max_active_usd") or 0.0), 2)
        elif not wallet_bonds and bond_ada >= MIN_BOND_ADA and str(acct.get("bond_status") or "") not in ("Cooldown", "Retired"):
            cap_info = compute_order_cap_usd(
                bond_lovelace=bond_ll,
                ada_usd=self.ada_usd,
                jobs_completed=total_completed,
                jobs_missed=total_missed,
                status="Active",
            )
            order_cap_usd = round(float(cap_info.get("max_active_usd") or 0.0), 2)
        else:
            order_cap_usd = 0.0
        avail_cap_usd = round(max(0.0, order_cap_usd - total_exposure_usd), 2)
        royalty_ada = round(float(acct.get("royalty_wallet_ada") or 0.0), 2)
        avail_royalty_ada = round(max(0.0, royalty_ada - total_royalty_pending), 2)
        pm = clamp_price_multiplier(acct.get("price_multiplier", 1.0))
        ta = clamp_turnaround_hours(acct.get("turnaround_hours", 48))

        shop_done = bool(str(acct.get("shop_name") or "").strip() and str(acct.get("region_code") or "").strip() and str(acct.get("postal_code") or "").strip())
        raw_status = str(acct.get("bond_status") or "Unbonded")
        bond_done = bool(bond_ada >= MIN_BOND_ADA and raw_status not in ("Cooldown", "Retired"))
        printers_done = len(printers) > 0
        ready = shop_done and bond_done and printers_done
        now_ts = int(time.time())
        unlock_at = acct.get("cooldown_unlock_at")
        cd_rem = max(0, int(unlock_at) - now_ts) if (raw_status == "Cooldown" and unlock_at) else 0
        cd_ready = bool(raw_status == "Cooldown" and bond_ll > 0 and cd_rem == 0)
        cur_env = (os.environ.get("ADOSIA_ENV") or "development").strip().lower()
        display_status = (
            "Active"
            if bond_done
            else (raw_status if raw_status in ("Cooldown", "Retired") else "Unbonded")
        )

        acct_region_csv, acct_regions = normalize_regions(acct.get("region_code") or "US-EAST")
        return {
            "user_id": uid,
            "shop_name": str(acct.get("shop_name") or ""),
            "region_code": acct_region_csv,
            "regions": acct_regions,
            "postal_code": str(acct.get("postal_code") or ""),
            "badge_icon_url": str(u.get("badge_icon_url") or ""),
            "cardano_address": str(acct.get("cardano_address") or u.get("cardano_address") or ""),
            "operator_pkh": str(acct.get("operator_pkh") or u.get("operator_pkh") or ""),
            "bond_lovelace": bond_ll,
            "bond_ada": bond_ada,
            "active_bond_ada": active_bond_ada,
            "cooldown_bond_ada": cooldown_bond_ada,
            "total_locked_ada": total_locked_ada,
            "bonded_wallets_count": sum(1 for w in wallet_bonds if w["bond_lovelace"] > 0),
            "wallet_bonds": wallet_bonds,
            "min_bond_ada": int(MIN_BOND_ADA),
            "bond_status": display_status,
            "bond_tx_hash": str(acct.get("bond_tx_hash") or ""),
            "cooldown_unlock_at": unlock_at,
            "cooldown_remaining_seconds": cd_rem,
            "cooldown_ready": cd_ready,
            "can_staging_fast_withdraw": cur_env in ("development", "staging"),
            "order_cap_usd": order_cap_usd,
            "active_exposure_usd": round(total_exposure_usd, 2),
            "available_cap_usd": avail_cap_usd,
            "royalty_wallet_address": str(acct.get("royalty_wallet_address") or ""),
            "royalty_wallet_ada": royalty_ada,
            "available_royalty_ada": avail_royalty_ada,
            "stripe_account_id": str(acct.get("stripe_account_id") or ""),
            "has_stripe": bool(str(acct.get("stripe_account_id") or "").strip()),
            "accepts_card": bool(acct.get("accepts_card", 1)),
            "has_riverark": bool(str(acct.get("riverark_api_key") or "").strip()),
            "price_multiplier": pm,
            "turnaround_hours": ta,
            "shop_currency": normalize_shop_currency(acct.get("shop_currency")),
            "free_shipping_enabled": bool(
                normalize_free_shipping_threshold(
                    acct.get("free_shipping_enabled", 0),
                    acct.get("free_shipping_threshold", 0.0),
                )[0]
            ),
            "free_shipping_threshold": normalize_free_shipping_threshold(
                acct.get("free_shipping_enabled", 0),
                acct.get("free_shipping_threshold", 0.0),
            )[1],
            "slash_multiplier": compute_slash_multiplier(pm, ta),
            "jobs_completed": total_completed,
            "jobs_missed": total_missed,
            "printers_count": len(printers),
            "active_printers_count": sum(1 for p in printers if p.get("status") == "Active"),
            "printers": printers,
            "moonpay_topup_url": moonpay_ada_topup_url(str(acct.get("cardano_address") or "")),
            "setup_steps": {
                "shop_done": shop_done,
                "bond_done": bond_done,
                "printers_done": printers_done,
                "ready": ready,
            },
        }

    def upsert_operator_profile(self, user_id: str, data: Dict[str, Any]) -> Dict[str, Any]:
        """Save Step 1 shop profile, shipping origin, bid settings, and payout keys once per account."""
        uid = str(user_id or "").strip()
        if not uid:
            raise ValueError("Operator user_id is required.")
        shop_name = str(data.get("shop_name") or "").strip()[:80]
        if not shop_name:
            raise ValueError("Shop / studio name is required.")
        region_code, _ = normalize_regions(data.get("regions") or data.get("region_code") or "US-EAST")
        postal_code = str(data.get("postal_code") or "").strip().upper()[:16]
        if not postal_code:
            raise ValueError("Postal / ZIP code is required for shipping distance estimates.")
        price_multiplier = clamp_price_multiplier(data.get("price_multiplier", 1.0))
        turnaround_hours = clamp_turnaround_hours(data.get("turnaround_hours", 48))
        shop_currency = normalize_shop_currency(data.get("shop_currency", "USD"))
        free_ship_on, free_ship_thresh = normalize_free_shipping_threshold(
            data.get("free_shipping_enabled", False),
            data.get("free_shipping_threshold", 0.0),
        )
        stripe_account_id = str(data.get("stripe_account_id") or "").strip()[:64]
        accepts_card = 1 if data.get("accepts_card", True) else 0
        riverark_api_key = str(data.get("riverark_api_key") or "").strip()[:128]
        now = int(time.time())

        with self._lock, self._connect() as conn:
            existing = conn.execute(
                "SELECT * FROM operator_accounts WHERE user_id = ?", (uid,)
            ).fetchone()
            if existing:
                keep_ra = riverark_api_key if riverark_api_key else str(existing["riverark_api_key"] or "")
                if data.get("clear_riverark_key"):
                    keep_ra = ""
                conn.execute(
                    """
                    UPDATE operator_accounts
                    SET shop_name = ?, region_code = ?, postal_code = ?,
                        price_multiplier = ?, turnaround_hours = ?,
                        shop_currency = ?, free_shipping_enabled = ?, free_shipping_threshold = ?,
                        stripe_account_id = ?, accepts_card = ?,
                        riverark_api_key = ?, updated_at = ?
                    WHERE user_id = ?
                    """,
                    (
                        shop_name,
                        region_code,
                        postal_code,
                        price_multiplier,
                        turnaround_hours,
                        shop_currency,
                        free_ship_on,
                        free_ship_thresh,
                        stripe_account_id,
                        accepts_card,
                        keep_ra,
                        now,
                        uid,
                    ),
                )
            else:
                u_row = conn.execute(
                    "SELECT cardano_address, operator_pkh FROM users WHERE user_id = ?", (uid,)
                ).fetchone()
                c_addr = str(u_row["cardano_address"] or "") if u_row else ""
                op_pkh = str(u_row["operator_pkh"] or "") if u_row else ""
                conn.execute(
                    """
                    INSERT INTO operator_accounts (
                        user_id, shop_name, region_code, postal_code,
                        cardano_address, operator_pkh,
                        stripe_account_id, accepts_card, riverark_api_key,
                        price_multiplier, turnaround_hours,
                        shop_currency, free_shipping_enabled, free_shipping_threshold,
                        updated_at
                    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                    """,
                    (
                        uid,
                        shop_name,
                        region_code,
                        postal_code,
                        c_addr,
                        op_pkh,
                        stripe_account_id,
                        accepts_card,
                        riverark_api_key,
                        price_multiplier,
                        turnaround_hours,
                        shop_currency,
                        free_ship_on,
                        free_ship_thresh,
                        now,
                    ),
                )
            self._sync_account_to_printers(conn, uid)
        return self.get_operator_account(uid)

    def upsert_operator_bond(self, user_id: str, data: Dict[str, Any]) -> Dict[str, Any]:
        """Lock or top up an operator wallet's ADA bond (multi-wallet safe) & optional Wallet B royalty gas."""
        uid = str(user_id or "").strip()
        if not uid:
            raise ValueError("Operator user_id is required.")
        now = int(time.time())
        cardano_address = str(data.get("cardano_address") or "").strip()
        operator_pkh = str(data.get("operator_pkh") or "").strip().lower()
        royalty_wallet_address = str(data.get("royalty_wallet_address") or "").strip()
        bond_tx_hash = str(data.get("bond_tx_hash") or "").strip()
        cip68_asset_id = str(data.get("cip68_asset_id") or "").strip()
        topup_ada = float(data.get("topup_ada") or 0.0)
        set_bond_ada = data.get("bond_ada")
        royalty_topup_ada = float(data.get("royalty_topup_ada") or 0.0)
        set_royalty_ada = data.get("royalty_wallet_ada")

        if topup_ada < 0 or royalty_topup_ada < 0:
            raise ValueError("Top-up amounts cannot be negative.")

        with self._lock, self._connect() as conn:
            self._ensure_wallet_bonds_backfilled(conn, uid)
            existing = conn.execute(
                "SELECT * FROM operator_accounts WHERE user_id = ?", (uid,)
            ).fetchone()
            u_row = conn.execute(
                "SELECT display_name, cardano_address, operator_pkh FROM users WHERE user_id = ?",
                (uid,),
            ).fetchone()
            cur_royalty = float(existing["royalty_wallet_ada"]) if existing else 0.0
            cur_addr = str(existing["cardano_address"] or "") if existing else (str(u_row["cardano_address"] or "") if u_row else "")
            cur_pkh = str(existing["operator_pkh"] or "").strip().lower() if existing else (str(u_row["operator_pkh"] or "").strip().lower() if u_row else "")
            cur_r_addr = str(existing["royalty_wallet_address"] or "") if existing else ""

            new_addr = cardano_address or cur_addr
            wallet_pkh = operator_pkh or cur_pkh or (new_addr[:56] if new_addr else "primary")
            new_r_addr = royalty_wallet_address or cur_r_addr or new_addr

            # Ensure operator_accounts row exists before updating wallet_bonds
            if not existing:
                shop_nm = str(u_row["display_name"] or "").strip() if u_row else ""
                conn.execute(
                    """
                    INSERT INTO operator_accounts (
                        user_id, shop_name, cardano_address, operator_pkh,
                        bond_lovelace, bond_status, bond_tx_hash,
                        royalty_wallet_address, royalty_wallet_ada, updated_at
                    ) VALUES (?, ?, ?, ?, 0, 'Unbonded', '', ?, 0.0, ?)
                    """,
                    (uid, shop_nm, new_addr, wallet_pkh, new_r_addr, now),
                )

            existing_wb = conn.execute(
                "SELECT * FROM operator_wallet_bonds WHERE user_id = ? AND operator_pkh = ?",
                (uid, wallet_pkh),
            ).fetchone()
            # Enforce one active deposit wallet at a time per shop account
            other_active = conn.execute(
                """
                SELECT operator_pkh, cardano_address, bond_lovelace
                FROM operator_wallet_bonds
                WHERE user_id = ? AND operator_pkh != ? AND bond_status = 'Active' AND bond_lovelace > 0
                LIMIT 1
                """,
                (uid, wallet_pkh),
            ).fetchone()
            if other_active and ((set_bond_ada is not None and str(set_bond_ada).strip() != "") or topup_ada > 0):
                other_addr = str(other_active["cardano_address"] or other_active["operator_pkh"])
                tail = f"...{other_addr[-10:]}" if len(other_addr) > 14 else other_addr
                raise ValueError(
                    f"Only one active deposit wallet is allowed per shop. Your shop already has an active bond from wallet {tail}. Top up from that wallet, or close and withdraw it first to switch wallets."
                )
            cur_w_ll = int(existing_wb["bond_lovelace"]) if existing_wb else 0
            cur_w_tx = str(existing_wb["bond_tx_hash"] or "") if existing_wb else ""
            cur_w_cip = str(existing_wb["cip68_asset_id"] or "") if existing_wb else ""
            cur_w_addr = str(existing_wb["cardano_address"] or "") if existing_wb else ""

            if set_bond_ada is not None and str(set_bond_ada).strip() != "":
                target_ada = float(set_bond_ada)
                if target_ada < MIN_BOND_ADA:
                    raise ValueError(f"Wallet ADA bond must be at least {int(MIN_BOND_ADA)} ADA.")
                new_w_ll = int(round(target_ada * LOVELACE_PER_ADA))
            elif topup_ada > 0:
                new_w_ll = cur_w_ll + int(round(topup_ada * LOVELACE_PER_ADA))
            else:
                new_w_ll = cur_w_ll

            if new_w_ll > 0 or existing_wb:
                w_status = "Active" if (new_w_ll / LOVELACE_PER_ADA) >= MIN_BOND_ADA else (
                    str(existing_wb["bond_status"]) if existing_wb else "Unbonded"
                )
                conn.execute(
                    """
                    INSERT INTO operator_wallet_bonds (
                        user_id, operator_pkh, cardano_address, bond_lovelace,
                        bond_status, cooldown_unlock_at, bond_tx_hash, cip68_asset_id, updated_at
                    ) VALUES (?, ?, ?, ?, ?, NULL, ?, ?, ?)
                    ON CONFLICT(user_id, operator_pkh) DO UPDATE SET
                        cardano_address = CASE WHEN excluded.cardano_address != '' THEN excluded.cardano_address ELSE operator_wallet_bonds.cardano_address END,
                        bond_lovelace = excluded.bond_lovelace,
                        bond_status = excluded.bond_status,
                        cooldown_unlock_at = NULL,
                        bond_tx_hash = CASE WHEN excluded.bond_tx_hash != '' THEN excluded.bond_tx_hash ELSE operator_wallet_bonds.bond_tx_hash END,
                        cip68_asset_id = CASE WHEN excluded.cip68_asset_id != '' THEN excluded.cip68_asset_id ELSE operator_wallet_bonds.cip68_asset_id END,
                        updated_at = excluded.updated_at
                    """,
                    (
                        uid,
                        wallet_pkh,
                        cardano_address or cur_w_addr or new_addr,
                        new_w_ll,
                        w_status,
                        bond_tx_hash or cur_w_tx,
                        cip68_asset_id or cur_w_cip,
                        now,
                    ),
                )

            if set_royalty_ada is not None and str(set_royalty_ada).strip() != "":
                new_royalty = max(0.0, float(set_royalty_ada))
            else:
                new_royalty = max(0.0, cur_royalty + royalty_topup_ada)

            conn.execute(
                """
                UPDATE operator_accounts
                SET royalty_wallet_address = ?, royalty_wallet_ada = ?, updated_at = ?
                WHERE user_id = ?
                """,
                (new_r_addr, round(new_royalty, 2), now, uid),
            )
            if new_addr or wallet_pkh:
                conn.execute(
                    "UPDATE users SET cardano_address = CASE WHEN ? != '' THEN ? ELSE cardano_address END, operator_pkh = CASE WHEN ? != '' THEN ? ELSE operator_pkh END WHERE user_id = ?",
                    (new_addr, new_addr, wallet_pkh, wallet_pkh, uid),
                )
            self._recompute_account_bond_totals(conn, uid)
        return self.get_operator_account(uid)

    def request_operator_cooldown(
        self,
        user_id: str,
        operator_pkh: str = "",
        unlock_at: Optional[int] = None,
        tx_hash: str = "",
    ) -> Dict[str, Any]:
        """Begin 7-day cooldown on a specific wallet bond OR all active wallet bonds (Retire Shop)."""
        uid = str(user_id or "").strip()
        pkh = str(operator_pkh or "").strip().lower()
        now = int(time.time())
        target_unlock = int(unlock_at) if unlock_at else (now + COOLDOWN_SECONDS)
        with self._lock, self._connect() as conn:
            self._ensure_wallet_bonds_backfilled(conn, uid)
            if pkh:
                row = conn.execute(
                    "SELECT * FROM operator_wallet_bonds WHERE user_id = ? AND operator_pkh = ?",
                    (uid, pkh),
                ).fetchone()
                if not row or int(row["bond_lovelace"] or 0) <= 0:
                    raise ValueError("No bonded ADA found for that wallet.")
                conn.execute(
                    """
                    UPDATE operator_wallet_bonds
                    SET bond_status = 'Cooldown',
                        cooldown_unlock_at = ?,
                        bond_tx_hash = CASE WHEN ? != '' THEN ? ELSE bond_tx_hash END,
                        updated_at = ?
                    WHERE user_id = ? AND operator_pkh = ?
                    """,
                    (target_unlock, tx_hash, tx_hash, now, uid, pkh),
                )
            else:
                rows = conn.execute(
                    "SELECT COUNT(*) AS c FROM operator_wallet_bonds WHERE user_id = ? AND bond_lovelace > 0 AND bond_status = 'Active'",
                    (uid,),
                ).fetchone()
                if not rows or rows["c"] == 0:
                    raise ValueError("No active bonded ADA to retire.")
                conn.execute(
                    """
                    UPDATE operator_wallet_bonds
                    SET bond_status = 'Cooldown',
                        cooldown_unlock_at = ?,
                        bond_tx_hash = CASE WHEN ? != '' THEN ? ELSE bond_tx_hash END,
                        updated_at = ?
                    WHERE user_id = ? AND bond_lovelace > 0 AND bond_status = 'Active'
                    """,
                    (target_unlock, tx_hash, tx_hash, now, uid),
                )
            self._recompute_account_bond_totals(conn, uid)
        return self.get_operator_account(uid)

    def cancel_operator_cooldown(self, user_id: str, operator_pkh: str = "") -> Dict[str, Any]:
        """Cancel cooldown on a specific wallet bond OR all cooldown wallet bonds."""
        uid = str(user_id or "").strip()
        pkh = str(operator_pkh or "").strip().lower()
        now = int(time.time())
        with self._lock, self._connect() as conn:
            self._ensure_wallet_bonds_backfilled(conn, uid)
            if pkh:
                row = conn.execute(
                    "SELECT * FROM operator_wallet_bonds WHERE user_id = ? AND operator_pkh = ?",
                    (uid, pkh),
                ).fetchone()
                if not row or (int(row["bond_lovelace"] or 0) / LOVELACE_PER_ADA) < MIN_BOND_ADA:
                    raise ValueError(f"At least {int(MIN_BOND_ADA)} ADA is required to reactivate this wallet bond.")
                conn.execute(
                    "UPDATE operator_wallet_bonds SET bond_status = 'Active', cooldown_unlock_at = NULL, updated_at = ? WHERE user_id = ? AND operator_pkh = ?",
                    (now, uid, pkh),
                )
            else:
                rows = conn.execute(
                    "SELECT * FROM operator_wallet_bonds WHERE user_id = ? AND bond_status = 'Cooldown'",
                    (uid,),
                ).fetchall()
                if not rows:
                    raise ValueError("No wallet bonds are currently in cooldown.")
                for r in rows:
                    if (int(r["bond_lovelace"] or 0) / LOVELACE_PER_ADA) >= MIN_BOND_ADA:
                        conn.execute(
                            "UPDATE operator_wallet_bonds SET bond_status = 'Active', cooldown_unlock_at = NULL, updated_at = ? WHERE user_id = ? AND operator_pkh = ?",
                            (now, uid, r["operator_pkh"]),
                        )
            self._recompute_account_bond_totals(conn, uid)
        return self.get_operator_account(uid)

    def withdraw_operator_bond(
        self,
        user_id: str,
        force_staging: bool = False,
        operator_pkh: str = "",
        tx_hash: str = "",
    ) -> Dict[str, Any]:
        """Withdraw 100% of a specific wallet's bond OR all eligible cooldown wallet bonds."""
        uid = str(user_id or "").strip()
        pkh = str(operator_pkh or "").strip().lower()
        acct = self.get_operator_account(uid)
        cur_env = (os.environ.get("ADOSIA_ENV") or "development").strip().lower()
        allow_fast = bool(force_staging) and cur_env in ("development", "staging")
        now = int(time.time())

        wallet_bonds = acct.get("wallet_bonds") or []
        targets = (
            [w for w in wallet_bonds if w["operator_pkh"].lower() == pkh]
            if pkh
            else [w for w in wallet_bonds if w["bond_status"] == "Cooldown" and w["bond_lovelace"] > 0]
        )
        if not targets:
            raise ValueError("No wallet bond in Cooldown found to withdraw. Start the 7-day cooldown first.")

        for w in targets:
            if w["bond_status"] != "Cooldown":
                raise ValueError("Start the 7-day cooldown on this wallet first before withdrawing.")
            if int(w["bond_lovelace"] or 0) <= 0:
                raise ValueError("This wallet bond balance is already 0 ADA.")
            rem = int(w.get("cooldown_remaining_seconds") or 0)
            if rem > 0 and not allow_fast:
                hrs = max(1, (rem + 3599) // 3600)
                raise ValueError(f"Cooldown has ~{hrs} hours remaining before withdrawal unlocks.")

        # Only block withdrawal if remaining active bonds cannot cover active unshipped exposure
        active_exp = float(acct.get("active_exposure_usd") or 0.0)
        if active_exp > 0 and float(acct.get("active_bond_ada") or 0.0) < MIN_BOND_ADA:
            raise ValueError(
                f"Cannot withdraw bond while ${active_exp:.2f} of paid orders are still unshipped. Ship or release active orders first."
            )

        withdrawn_ll = sum(int(w["bond_lovelace"] or 0) for w in targets)
        withdrawn_ada = round(withdrawn_ll / LOVELACE_PER_ADA, 2)
        target_addrs = [w["cardano_address"] for w in targets if w.get("cardano_address")]

        with self._lock, self._connect() as conn:
            for w in targets:
                conn.execute(
                    """
                    UPDATE operator_wallet_bonds
                    SET bond_lovelace = 0,
                        bond_status = 'Retired',
                        cooldown_unlock_at = NULL,
                        bond_tx_hash = CASE WHEN ? != '' THEN ? ELSE bond_tx_hash END,
                        updated_at = ?
                    WHERE user_id = ? AND operator_pkh = ?
                    """,
                    (tx_hash, tx_hash, now, uid, w["operator_pkh"]),
                )
            self._recompute_account_bond_totals(conn, uid)
        updated_acct = self.get_operator_account(uid)
        return {
            "withdrawn_ada": withdrawn_ada,
            "withdrawn_lovelace": withdrawn_ll,
            "cardano_address": ", ".join(target_addrs) or (acct.get("cardano_address") or ""),
            "retired_at": now,
            "aiken_redeemer": {"constructor": 6, "fields": []},
            "account": updated_acct,
        }

    def sync_operator_wallet_bonds_onchain(
        self,
        user_id: str,
        decoded_utxos: List[Dict[str, Any]],
        connected_pkh: str = "",
        connected_address: str = "",
    ) -> Dict[str, Any]:
        """Reconcile live on-chain Plutus V3 bond UTxOs into operator_wallet_bonds for this user."""
        uid = str(user_id or "").strip()
        conn_pkh = str(connected_pkh or "").strip().lower()
        conn_addr = str(connected_address or "").strip()
        now = int(time.time())
        synced_count = 0

        with self._lock, self._connect() as conn:
            self._ensure_wallet_bonds_backfilled(conn, uid)
            known_rows = conn.execute(
                "SELECT operator_pkh, cardano_address FROM operator_wallet_bonds WHERE user_id = ?",
                (uid,),
            ).fetchall()
            u_row = conn.execute(
                "SELECT cardano_address, operator_pkh FROM users WHERE user_id = ?", (uid,)
            ).fetchone()
            known_pkhs = {str(r["operator_pkh"] or "").strip().lower() for r in known_rows if r["operator_pkh"]}
            addr_by_pkh = {str(r["operator_pkh"] or "").strip().lower(): str(r["cardano_address"] or "") for r in known_rows}
            if u_row and u_row["operator_pkh"]:
                upkh = str(u_row["operator_pkh"]).strip().lower()
                known_pkhs.add(upkh)
                addr_by_pkh.setdefault(upkh, str(u_row["cardano_address"] or ""))
            if conn_pkh:
                known_pkhs.add(conn_pkh)
                if conn_addr:
                    addr_by_pkh[conn_pkh] = conn_addr

            # Ensure operator_accounts row exists if we find a matching on-chain bond
            existing_acct = conn.execute(
                "SELECT user_id FROM operator_accounts WHERE user_id = ?", (uid,)
            ).fetchone()

            # Aggregate ALL authentic live Ref NFT UTxOs per operator_pkh so multiple
            # UTxOs for the same wallet (e.g. two fast back-to-back locks) sum accurately
            # instead of overwriting one another.
            grouped: Dict[str, List[Dict[str, Any]]] = {}
            for u in decoded_utxos or []:
                upkh = str(u.get("operator_pkh") or "").strip().lower()
                if not upkh or upkh not in known_pkhs:
                    continue
                grouped.setdefault(upkh, []).append(u)

            for upkh, utxo_list in grouped.items():
                if not existing_acct:
                    conn.execute(
                        "INSERT INTO operator_accounts (user_id, shop_name, cardano_address, operator_pkh, updated_at) VALUES (?, '', ?, ?, ?)",
                        (uid, addr_by_pkh.get(upkh, ""), upkh, now),
                    )
                    existing_acct = {"user_id": uid}
                total_bond_ll = 0
                has_active = False
                has_cooldown = False
                max_unlock_sec: Optional[int] = None
                primary_tx = ""
                primary_cip = ""
                largest_ll = -1
                for u in utxo_list:
                    b_ll = int(u.get("bond_lovelace") or 0)
                    raw_st = str(u.get("status") or "Active")
                    if b_ll > 0:
                        total_bond_ll += b_ll
                        if raw_st == "Cooldown":
                            has_cooldown = True
                            u_ms = u.get("cooldown_unlock_ms")
                            if u_ms:
                                u_sec = int(u_ms // 1000)
                                if max_unlock_sec is None or u_sec > max_unlock_sec:
                                    max_unlock_sec = u_sec
                        elif raw_st != "Inactive":
                            has_active = True
                    if b_ll >= largest_ll:
                        largest_ll = b_ll
                        primary_tx = str(u.get("utxo_ref") or "").split("#")[0]
                        primary_cip = str(u.get("cip68_asset_id") or "")

                if has_active:
                    st = "Active"
                    unlock_sec = None
                elif has_cooldown:
                    st = "Cooldown"
                    unlock_sec = max_unlock_sec
                else:
                    st = "Retired"
                    unlock_sec = None

                conn.execute(
                    """
                    INSERT INTO operator_wallet_bonds (
                        user_id, operator_pkh, cardano_address, bond_lovelace,
                        bond_status, cooldown_unlock_at, bond_tx_hash, cip68_asset_id, updated_at
                    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)
                    ON CONFLICT(user_id, operator_pkh) DO UPDATE SET
                        cardano_address = CASE WHEN excluded.cardano_address != '' THEN excluded.cardano_address ELSE operator_wallet_bonds.cardano_address END,
                        bond_lovelace = excluded.bond_lovelace,
                        bond_status = excluded.bond_status,
                        cooldown_unlock_at = excluded.cooldown_unlock_at,
                        bond_tx_hash = CASE WHEN excluded.bond_tx_hash != '' THEN excluded.bond_tx_hash ELSE operator_wallet_bonds.bond_tx_hash END,
                        cip68_asset_id = CASE WHEN excluded.cip68_asset_id != '' THEN excluded.cip68_asset_id ELSE operator_wallet_bonds.cip68_asset_id END,
                        updated_at = excluded.updated_at
                    """,
                    (uid, upkh, addr_by_pkh.get(upkh, ""), total_bond_ll, st, unlock_sec, primary_tx, primary_cip, now),
                )
                synced_count += 1

            if synced_count > 0:
                self._recompute_account_bond_totals(conn, uid)
        return {"synced_wallets": synced_count, "account": self.get_operator_account(uid)}

    def update_printer_hardware(self, machine_id: str, data: Dict[str, Any]) -> Dict[str, Any]:
        """Attach or update optional LAN / REST / MQTT bridge settings on an existing printer."""
        drv = str(data.get("printer_driver") or "manual").strip().lower()
        endpoint = str(data.get("printer_endpoint") or "").strip()
        api_key = str(data.get("printer_api_key") or "").strip()
        serial = str(data.get("bambu_serial") or "").strip()
        access_code = str(data.get("bambu_access_code") or "").strip()
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT machine_id FROM printers WHERE machine_id = ?", (machine_id,)
            ).fetchone()
            if not row:
                raise KeyError(f"Printer not found: {machine_id}")
            conn.execute(
                """
                UPDATE printers
                SET printer_driver = ?,
                    printer_endpoint = ?,
                    printer_api_key = CASE WHEN ? != '' THEN ? ELSE printer_api_key END,
                    bambu_serial = ?,
                    bambu_access_code = CASE WHEN ? != '' THEN ? ELSE bambu_access_code END
                WHERE machine_id = ?
                """,
                (drv, endpoint, api_key, api_key, serial, access_code, access_code, machine_id),
            )
        return self.get_printer(machine_id)  # type: ignore[return-value]

    def delete_printer(self, machine_id: str) -> None:
        """Remove a printer that has no active paid unshipped orders."""
        with self._lock, self._connect() as conn:
            usd, _, _ = self._active_queue_stats(conn, machine_id)
            if usd > 0:
                raise ValueError("Cannot remove a printer with active unshipped orders.")
            conn.execute("DELETE FROM printers WHERE machine_id = ?", (machine_id,))

    # ------------------------------------------------------------------
    # Funded Test-Print Bounty Pool & Claimable ADA Rewards
    # ------------------------------------------------------------------

    def _settle_matured_test_print_claims(self, conn: sqlite3.Connection, now: Optional[int] = None) -> int:
        """Auto-promote unchallenged pending_review claims past their challenge window (if not flagged)."""
        ts = int(now if now is not None else time.time())
        rows = conn.execute(
            """
            SELECT claim_id, reward_lovelace
            FROM test_print_claims
            WHERE status = 'pending_review'
              AND release_after > 0
              AND release_after <= ?
              AND screen_score >= 0.50
            """,
            (ts,),
        ).fetchall()
        promoted = 0
        for r in rows:
            cid = str(r["claim_id"])
            ll = int(r["reward_lovelace"] or 0)
            has_assets = int(
                conn.execute(
                    "SELECT COUNT(*) FROM test_print_asset_claims WHERE claim_id = ? AND status = 'pending_review'",
                    (cid,),
                ).fetchone()[0]
                or 0
            )
            next_st = "claimable" if (ll > 0 or has_assets > 0) else "verified_unfunded"
            conn.execute(
                "UPDATE test_print_claims SET status = ?, reviewed_by = 'auto_window', reviewed_at = ? WHERE claim_id = ?",
                (next_st, ts, cid),
            )
            if has_assets > 0:
                conn.execute(
                    "UPDATE test_print_asset_claims SET status = 'claimable' WHERE claim_id = ? AND status = 'pending_review'",
                    (cid,),
                )
            promoted += 1
        return promoted

    def _ensure_ada_asset_pool_row(self, conn: sqlite3.Connection) -> Dict[str, Any]:
        """Keep the canonical ADA entry in bounty_asset_pools synchronized with bounty_pool_ledger."""
        self._settle_matured_test_print_claims(conn)
        row = conn.execute("SELECT * FROM bounty_asset_pools WHERE asset_key = 'ADA'").fetchone()
        deposited_ll = int(
            conn.execute(
                "SELECT COALESCE(SUM(amount_lovelace), 0) FROM bounty_pool_ledger WHERE entry_type = 'deposit'"
            ).fetchone()[0]
            or 0
        )
        withdrawn_ll = int(
            conn.execute(
                "SELECT COALESCE(SUM(amount_lovelace), 0) FROM bounty_pool_ledger WHERE entry_type = 'withdraw'"
            ).fetchone()[0]
            or 0
        )
        allocated_ll = int(
            conn.execute(
                "SELECT COALESCE(SUM(reward_lovelace), 0) FROM test_print_claims WHERE status IN ('pending_review', 'claimable', 'claimed')"
            ).fetchone()[0]
            or 0
        )
        claimed_ll = int(
            conn.execute(
                "SELECT COALESCE(SUM(reward_lovelace), 0) FROM test_print_claims WHERE status = 'claimed'"
            ).fetchone()[0]
            or 0
        )
        dep_ada = round(max(0, deposited_ll - withdrawn_ll) / LOVELACE_PER_ADA, 6)
        alloc_ada = round(allocated_ll / LOVELACE_PER_ADA, 6)
        claim_ada = round(claimed_ll / LOVELACE_PER_ADA, 6)
        now = int(time.time())
        if not row:
            conn.execute(
                """
                INSERT INTO bounty_asset_pools (
                    asset_key, ticker, display_name, policy_id, asset_name_hex, decimals,
                    reward_per_print, deposited_amount, allocated_amount, claimed_amount, active, updated_at
                ) VALUES ('ADA', 'ADA', 'Cardano ADA', '', '', 6, 5.0, ?, ?, ?, 1, ?)
                """,
                (dep_ada, alloc_ada, claim_ada, now),
            )
            row = conn.execute("SELECT * FROM bounty_asset_pools WHERE asset_key = 'ADA'").fetchone()
        else:
            conn.execute(
                """
                UPDATE bounty_asset_pools
                SET deposited_amount = ?, allocated_amount = ?, claimed_amount = ?
                WHERE asset_key = 'ADA'
                """,
                (dep_ada, alloc_ada, claim_ada),
            )
            row = conn.execute("SELECT * FROM bounty_asset_pools WHERE asset_key = 'ADA'").fetchone()
        return dict(row)

    @staticmethod
    def _normalize_asset_key(ticker: str, policy_id: str = "", asset_name_hex: str = "") -> str:
        t = "".join(ch for ch in str(ticker or "").strip().upper() if ch.isalnum() or ch in ("_", "-"))[:16]
        pid = str(policy_id or "").strip().lower()
        if t == "ADA" or (not pid and (not t or t == "LOVELACE")):
            return "ADA"
        if not t:
            t = "TOKEN"
        return t

    @staticmethod
    def _normalize_asset_name_hex(raw: str) -> str:
        s = str(raw or "").strip()
        if not s:
            return ""
        try:
            bytes.fromhex(s)
            if len(s) % 2 == 0:
                return s.lower()
        except ValueError:
            pass
        return s.encode("utf-8").hex()

    def create_test_plate_session(
        self,
        *,
        user_id: str,
        challenge_nonce: str,
        design_keys: List[str],
        est_print_minutes: float,
        min_wait_minutes: float,
    ) -> Dict[str, Any]:
        """Layer 3 & 4: Create a server-issued single-use test-plate session bound to a challenge nonce."""
        uid = str(user_id or "").strip()
        if not uid:
            raise ValueError("user_id is required to create a test plate session.")
        now = int(time.time())
        sid = f"TPS-{now}-{secrets.token_hex(4).upper()}"
        clean_keys = [str(k).strip() for k in (design_keys or []) if str(k).strip()]
        with self._lock, self._connect() as conn:
            conn.execute(
                """
                INSERT INTO test_plate_sessions (
                    session_id, user_id, challenge_nonce, design_keys_json,
                    est_print_minutes, min_wait_minutes, status, created_at
                ) VALUES (?, ?, ?, ?, ?, ?, 'open', ?)
                """,
                (
                    sid,
                    uid,
                    str(challenge_nonce).strip().upper(),
                    json.dumps(clean_keys),
                    round(max(1.0, float(est_print_minutes or 30.0)), 1),
                    round(max(0.0, float(min_wait_minutes or 0.0)), 1),
                    now,
                ),
            )
        return {
            "session_id": sid,
            "user_id": uid,
            "challenge_nonce": str(challenge_nonce).strip().upper(),
            "design_keys": clean_keys,
            "est_print_minutes": round(max(1.0, float(est_print_minutes or 30.0)), 1),
            "min_wait_minutes": round(max(0.0, float(min_wait_minutes or 0.0)), 1),
            "status": "open",
            "created_at": now,
        }

    def get_test_plate_session(self, session_id: str) -> Optional[Dict[str, Any]]:
        sid = str(session_id or "").strip()
        if not sid:
            return None
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT * FROM test_plate_sessions WHERE session_id = ?", (sid,)
            ).fetchone()
            if not row:
                return None
            d = dict(row)
            try:
                d["design_keys"] = json.loads(d.get("design_keys_json") or "[]")
            except Exception:
                d["design_keys"] = []
            return d

    def mark_test_plate_session_submitted(self, session_id: str) -> None:
        sid = str(session_id or "").strip()
        if not sid:
            return
        now = int(time.time())
        with self._lock, self._connect() as conn:
            conn.execute(
                "UPDATE test_plate_sessions SET status = 'submitted', used_at = ? WHERE session_id = ?",
                (now, sid),
            )

    def get_operator_test_print_eligibility(
        self,
        user_id: str,
        *,
        daily_max_designs: int = 10,
        daily_max_ada: float = 50.0,
        trusted_shipments_min: int = 5,
    ) -> Dict[str, Any]:
        """Return Layer 1 & Layer 6 eligibility telemetry (bond, ban, completed shipments, 24h quotas)."""
        uid = str(user_id or "").strip()
        now = int(time.time())
        cutoff = now - 86400
        if not uid:
            return {
                "is_bonded": False,
                "bond_ada": 0.0,
                "bond_status": "Unbonded",
                "operator_pkh": "",
                "is_banned": False,
                "ban_reason": "",
                "completed_shipments": 0,
                "trusted_fast_track": False,
                "daily_designs_used": 0,
                "daily_designs_limit": daily_max_designs,
                "daily_ada_used": 0.0,
                "daily_ada_limit": daily_max_ada,
            }
        with self._lock, self._connect() as conn:
            acct = conn.execute(
                "SELECT bond_lovelace, bond_status, operator_pkh, cardano_address, test_print_banned, test_print_ban_reason FROM operator_accounts WHERE user_id = ?",
                (uid,),
            ).fetchone()
            bond_ll = int(acct["bond_lovelace"] or 0) if acct else 0
            bond_st = str(acct["bond_status"] or "Unbonded") if acct else "Unbonded"
            op_pkh = str(acct["operator_pkh"] or "") if acct else ""
            is_banned = bool(int(acct["test_print_banned"] or 0)) if acct else False
            ban_reason = str(acct["test_print_ban_reason"] or "") if acct else ""

            # Also check bonded machines & multi-wallet bonds owned by this operator
            pr_bond = conn.execute(
                """
                SELECT COALESCE(MAX(bond_lovelace), 0) AS max_ll,
                       COUNT(*) AS cnt
                FROM printers
                WHERE owner_user_id = ? AND bond_lovelace > 0 AND lower(status) IN ('active', 'bonded')
                """,
                (uid,),
            ).fetchone()
            pr_ll = int(pr_bond["max_ll"] or 0) if pr_bond else 0
            wb_bond = conn.execute(
                """
                SELECT COALESCE(SUM(bond_lovelace), 0) AS sum_ll
                FROM operator_wallet_bonds
                WHERE user_id = ? AND bond_lovelace > 0 AND lower(bond_status) IN ('active', 'bonded')
                """,
                (uid,),
            ).fetchone()
            wb_ll = int(wb_bond["sum_ll"] or 0) if wb_bond else 0
            eff_bond_ll = max(bond_ll if bond_st.lower() in ("active", "bonded") else 0, pr_ll, wb_ll)
            is_bonded = eff_bond_ll > 0

            # Count real paid customer shipments completed by this operator's printers
            ship_row = conn.execute(
                """
                SELECT COUNT(*) AS cnt
                FROM orders o
                JOIN printers p ON o.machine_id = p.machine_id
                WHERE p.owner_user_id = ?
                  AND o.payment_status = 'paid'
                  AND o.fulfillment_status IN ('shipped', 'delivered')
                """,
                (uid,),
            ).fetchone()
            completed_shipments = int(ship_row["cnt"] or 0) if ship_row else 0

            daily_row = conn.execute(
                """
                SELECT COUNT(*) AS cnt,
                       COALESCE(SUM(reward_lovelace), 0) AS total_ll
                FROM test_print_claims
                WHERE user_id = ?
                  AND created_at >= ?
                  AND status IN ('pending_review', 'claimable', 'claimed', 'verified_unfunded')
                """,
                (uid, cutoff),
            ).fetchone()
            daily_cnt = int(daily_row["cnt"] or 0) if daily_row else 0
            daily_ada = round(int(daily_row["total_ll"] or 0) / LOVELACE_PER_ADA, 2) if daily_row else 0.0

        return {
            "is_bonded": is_bonded,
            "bond_ada": round(eff_bond_ll / LOVELACE_PER_ADA, 2),
            "bond_status": "Active" if is_bonded else bond_st,
            "operator_pkh": op_pkh,
            "is_banned": is_banned,
            "ban_reason": ban_reason,
            "completed_shipments": completed_shipments,
            "trusted_fast_track": is_bonded and not is_banned and completed_shipments >= int(trusted_shipments_min),
            "daily_designs_used": daily_cnt,
            "daily_designs_limit": int(daily_max_designs),
            "daily_ada_used": daily_ada,
            "daily_ada_limit": round(float(daily_max_ada), 2),
        }

    def get_design_verification_count(self, design_key: str) -> int:
        dk = str(design_key or "").strip()
        if not dk:
            return 0
        with self._lock, self._connect() as conn:
            return int(
                conn.execute(
                    """
                    SELECT COUNT(*)
                    FROM test_print_claims
                    WHERE design_key = ?
                      AND status IN ('pending_review', 'claimable', 'claimed', 'verified_unfunded')
                    """,
                    (dk,),
                ).fetchone()[0]
                or 0
            )

    def find_duplicate_evidence_photo(
        self,
        *,
        evidence_sha256: str,
        evidence_phash: str,
        max_hamming: int = DEFAULT_PHASH_MAX_HAMMING,
        exclude_session_id: str = "",
    ) -> Optional[Dict[str, Any]]:
        """Layer 4: Detect exact SHA-256 or perceptual-hash (dHash) photo reuse across ALL accounts."""
        sha = str(evidence_sha256 or "").strip().lower()
        ph = str(evidence_phash or "").strip().lower()
        excl = str(exclude_session_id or "").strip()
        with self._lock, self._connect() as conn:
            rows = conn.execute(
                """
                SELECT claim_id, user_id, design_key, plate_session_id, evidence_sha256, evidence_phash
                FROM test_print_claims
                WHERE status != 'rejected'
                """
            ).fetchall()
            for r in rows:
                if excl and str(r["plate_session_id"] or "") == excl:
                    continue
                if sha and str(r["evidence_sha256"] or "").strip().lower() == sha:
                    return {"match_type": "exact_sha256", "claim_id": r["claim_id"], "distance": 0}
                existing_ph = str(r["evidence_phash"] or "").strip().lower()
                if ph and existing_ph:
                    dist = hamming_distance_hex(ph, existing_ph)
                    if dist <= int(max_hamming):
                        return {"match_type": "perceptual_dhash", "claim_id": r["claim_id"], "distance": dist}
        return None

    def get_bounty_pool_summary(
        self,
        user_id: str = "",
        *,
        include_admin: bool = False,
        daily_max_designs: int = 10,
        daily_max_ada: float = 50.0,
        trusted_shipments_min: int = 5,
    ) -> Dict[str, Any]:
        """Return multi-asset funded pools (ADA + native Cardano tokens), operator claimable balances, sessions, and moderation queue."""
        with self._lock, self._connect() as conn:
            ada_row = self._ensure_ada_asset_pool_row(conn)
            deposited_ll = int(
                conn.execute(
                    "SELECT COALESCE(SUM(amount_lovelace), 0) FROM bounty_pool_ledger WHERE entry_type = 'deposit'"
                ).fetchone()[0]
                or 0
            )
            withdrawn_ll = int(
                conn.execute(
                    "SELECT COALESCE(SUM(amount_lovelace), 0) FROM bounty_pool_ledger WHERE entry_type = 'withdraw'"
                ).fetchone()[0]
                or 0
            )
            allocated_ll = int(
                conn.execute(
                    "SELECT COALESCE(SUM(reward_lovelace), 0) FROM test_print_claims WHERE status IN ('pending_review', 'claimable', 'claimed')"
                ).fetchone()[0]
                or 0
            )
            claimed_ll = int(
                conn.execute(
                    "SELECT COALESCE(SUM(reward_lovelace), 0) FROM test_print_claims WHERE status = 'claimed'"
                ).fetchone()[0]
                or 0
            )
            total_submissions = int(
                conn.execute(
                    "SELECT COUNT(*) FROM test_print_claims WHERE status != 'rejected'"
                ).fetchone()[0]
                or 0
            )

            raw_pools = conn.execute(
                "SELECT * FROM bounty_asset_pools ORDER BY CASE WHEN asset_key = 'ADA' THEN 0 ELSE 1 END, ticker ASC"
            ).fetchall()
            asset_pools: List[Dict[str, Any]] = []
            for p in raw_pools:
                pd = dict(p)
                dep = float(pd.get("deposited_amount") or 0.0)
                alloc = float(pd.get("allocated_amount") or 0.0)
                clm = float(pd.get("claimed_amount") or 0.0)
                avail = round(max(0.0, dep - alloc), 6)
                pd["available_amount"] = avail
                pd["deposited_amount"] = round(dep, 6)
                pd["allocated_amount"] = round(alloc, 6)
                pd["claimed_amount"] = round(clm, 6)
                pd["reward_per_print"] = round(float(pd.get("reward_per_print") or 0.0), 6)
                pd["active"] = bool(pd.get("active"))
                pd["unit"] = (str(pd.get("policy_id") or "") + str(pd.get("asset_name_hex") or "")) if pd.get("policy_id") else "lovelace"
                pd["prints_remaining"] = int(avail // pd["reward_per_print"]) if (pd["reward_per_print"] > 0 and avail > 0) else 0
                asset_pools.append(pd)

            my_claims: List[Dict[str, Any]] = []
            my_claimable_ll = 0
            my_pending_ll = 0
            my_claimed_ll = 0
            my_asset_claimable: Dict[str, Dict[str, Any]] = {}
            my_asset_pending: Dict[str, Dict[str, Any]] = {}
            my_asset_claimed: Dict[str, Dict[str, Any]] = {}
            active_sessions: List[Dict[str, Any]] = []
            if user_id:
                srows = conn.execute(
                    """
                    SELECT * FROM test_plate_sessions
                    WHERE user_id = ? AND status = 'open'
                    ORDER BY created_at DESC LIMIT 8
                    """,
                    (user_id,),
                ).fetchall()
                for sr in srows:
                    sd = dict(sr)
                    try:
                        sd["design_keys"] = json.loads(sd.get("design_keys_json") or "[]")
                    except Exception:
                        sd["design_keys"] = []
                    active_sessions.append(sd)

                rows = conn.execute(
                    "SELECT * FROM test_print_claims WHERE user_id = ? ORDER BY created_at DESC LIMIT 50",
                    (user_id,),
                ).fetchall()
                asset_rows_by_claim: Dict[str, List[Dict[str, Any]]] = {}
                arows = conn.execute(
                    "SELECT * FROM test_print_asset_claims WHERE user_id = ? ORDER BY created_at DESC LIMIT 200",
                    (user_id,),
                ).fetchall()
                for ar in arows:
                    ad = dict(ar)
                    asset_rows_by_claim.setdefault(str(ad["claim_id"]), []).append(ad)
                    ak = str(ad["asset_key"])
                    amt = float(ad.get("reward_amount") or 0.0)
                    if ad["status"] == "claimable" and amt > 0:
                        bucket = my_asset_claimable.setdefault(
                            ak,
                            {
                                "asset_key": ak,
                                "ticker": ad["ticker"],
                                "policy_id": ad["policy_id"],
                                "asset_name_hex": ad["asset_name_hex"],
                                "decimals": int(ad["decimals"] or 0),
                                "amount": 0.0,
                            },
                        )
                        bucket["amount"] = round(bucket["amount"] + amt, 6)
                    elif ad["status"] == "pending_review" and amt > 0:
                        bucket = my_asset_pending.setdefault(
                            ak,
                            {
                                "asset_key": ak,
                                "ticker": ad["ticker"],
                                "policy_id": ad["policy_id"],
                                "asset_name_hex": ad["asset_name_hex"],
                                "decimals": int(ad["decimals"] or 0),
                                "amount": 0.0,
                            },
                        )
                        bucket["amount"] = round(bucket["amount"] + amt, 6)
                    elif ad["status"] == "claimed" and amt > 0:
                        bucket = my_asset_claimed.setdefault(
                            ak,
                            {
                                "asset_key": ak,
                                "ticker": ad["ticker"],
                                "policy_id": ad["policy_id"],
                                "asset_name_hex": ad["asset_name_hex"],
                                "decimals": int(ad["decimals"] or 0),
                                "amount": 0.0,
                            },
                        )
                        bucket["amount"] = round(bucket["amount"] + amt, 6)

                for r in rows:
                    d = dict(r)
                    d["reward_ada"] = round(int(d["reward_lovelace"]) / LOVELACE_PER_ADA, 2)
                    d["asset_rewards"] = asset_rows_by_claim.get(str(d["claim_id"]), [])
                    if d["status"] == "claimable":
                        my_claimable_ll += int(d["reward_lovelace"])
                    elif d["status"] == "pending_review":
                        my_pending_ll += int(d["reward_lovelace"])
                    elif d["status"] == "claimed":
                        my_claimed_ll += int(d["reward_lovelace"])
                    my_claims.append(d)

            admin_pending_claims: List[Dict[str, Any]] = []
            if include_admin:
                prows = conn.execute(
                    """
                    SELECT c.*, u.email AS operator_email, u.display_name AS operator_name,
                           oa.bond_lovelace AS operator_bond_lovelace, oa.operator_pkh AS operator_pkh
                    FROM test_print_claims c
                    LEFT JOIN users u ON u.user_id = c.user_id
                    LEFT JOIN operator_accounts oa ON oa.user_id = c.user_id
                    WHERE c.status = 'pending_review'
                    ORDER BY c.created_at DESC
                    LIMIT 60
                    """
                ).fetchall()
                for pr in prows:
                    pd = dict(pr)
                    pd["reward_ada"] = round(int(pd.get("reward_lovelace") or 0) / LOVELACE_PER_ADA, 2)
                    pd["operator_bond_ada"] = round(int(pd.get("operator_bond_lovelace") or 0) / LOVELACE_PER_ADA, 2)
                    admin_pending_claims.append(pd)

            deposits = [
                {
                    "entry_id": r["entry_id"],
                    "asset_key": "ADA",
                    "ticker": "ADA",
                    "amount": round(int(r["amount_lovelace"]) / LOVELACE_PER_ADA, 2),
                    "amount_ada": round(int(r["amount_lovelace"]) / LOVELACE_PER_ADA, 2),
                    "tx_hash": r["tx_hash"],
                    "notes": r["notes"],
                    "created_at": r["created_at"],
                }
                for r in conn.execute(
                    "SELECT * FROM bounty_pool_ledger WHERE entry_type = 'deposit' ORDER BY created_at DESC LIMIT 20"
                ).fetchall()
            ]
            asset_deposits = [
                dict(r)
                for r in conn.execute(
                    "SELECT * FROM bounty_asset_deposits ORDER BY created_at DESC LIMIT 25"
                ).fetchall()
            ]

        available_ll = max(0, deposited_ll - withdrawn_ll - allocated_ll)
        ada_per_print = round(float(ada_row.get("reward_per_print") or 5.0), 4)
        elig = (
            self.get_operator_test_print_eligibility(
                user_id,
                daily_max_designs=daily_max_designs,
                daily_max_ada=daily_max_ada,
                trusted_shipments_min=trusted_shipments_min,
            )
            if user_id
            else None
        )
        out = {
            "pool_deposited_ada": round(deposited_ll / LOVELACE_PER_ADA, 2),
            "pool_available_ada": round(available_ll / LOVELACE_PER_ADA, 2),
            "pool_claimed_ada": round(claimed_ll / LOVELACE_PER_ADA, 2),
            "bounty_per_print_ada": ada_per_print,
            "total_verified_prints": total_submissions,
            "my_claimable_ada": round(my_claimable_ll / LOVELACE_PER_ADA, 2),
            "my_pending_ada": round(my_pending_ll / LOVELACE_PER_ADA, 2),
            "my_claimed_ada": round(my_claimed_ll / LOVELACE_PER_ADA, 2),
            "my_claimable_assets": list(my_asset_claimable.values()),
            "my_pending_assets": list(my_asset_pending.values()),
            "my_claimed_assets": list(my_asset_claimed.values()),
            "active_plate_sessions": active_sessions,
            "operator_eligibility": elig,
            "asset_pools": asset_pools,
            "my_claims": my_claims,
            "recent_deposits": deposits,
            "recent_asset_deposits": asset_deposits,
        }
        if include_admin:
            out["admin_pending_claims"] = admin_pending_claims
        return out

    def deposit_bounty_pool(
        self,
        amount_ada: float,
        user_id: str = "",
        cardano_address: str = "",
        tx_hash: str = "",
        notes: str = "",
        reward_per_print: Optional[float] = None,
    ) -> Dict[str, Any]:
        """Record an ADA deposit into the Test-Print Bounty Pool smart contract."""
        amt = float(amount_ada or 0.0)
        if amt <= 0:
            raise ValueError("Deposit amount must be greater than 0 ADA.")
        ll = int(round(amt * LOVELACE_PER_ADA))
        now = int(time.time())
        with self._lock, self._connect() as conn:
            self._ensure_ada_asset_pool_row(conn)
            conn.execute(
                """
                INSERT INTO bounty_pool_ledger (
                    entry_type, amount_lovelace, user_id, cardano_address, tx_hash, notes, created_at
                ) VALUES ('deposit', ?, ?, ?, ?, ?, ?)
                """,
                (ll, user_id, cardano_address.strip(), tx_hash.strip(), notes.strip()[:200], now),
            )
            if reward_per_print is not None and float(reward_per_print) >= 0:
                conn.execute(
                    "UPDATE bounty_asset_pools SET reward_per_print = ?, active = 1, updated_at = ? WHERE asset_key = 'ADA'",
                    (round(float(reward_per_print), 4), now),
                )
        return self.get_bounty_pool_summary(user_id)

    def deposit_bounty_asset_pool(
        self,
        *,
        ticker: str,
        amount: float,
        reward_per_print: float,
        display_name: str = "",
        policy_id: str = "",
        asset_name: str = "",
        decimals: int = 6,
        user_id: str = "",
        cardano_address: str = "",
        tx_hash: str = "",
        notes: str = "",
        active: bool = True,
    ) -> Dict[str, Any]:
        """Deposit ADA or any Cardano native asset (HOSKY, USDM, NIGHT, ADO, custom) and set X per print."""
        ak = self._normalize_asset_key(ticker, policy_id, asset_name)
        amt = float(amount or 0.0)
        rpp = float(reward_per_print or 0.0)
        if amt < 0:
            raise ValueError("Deposit amount cannot be negative.")
        if rpp < 0:
            raise ValueError("Reward per print cannot be negative.")
        if ak == "ADA":
            if amt > 0:
                return self.deposit_bounty_pool(
                    amount_ada=amt,
                    user_id=user_id,
                    cardano_address=cardano_address,
                    tx_hash=tx_hash,
                    notes=notes,
                    reward_per_print=rpp if rpp > 0 else None,
                )
            return self.configure_bounty_asset_pool(
                asset_key="ADA",
                reward_per_print=rpp,
                active=active,
                user_id=user_id,
            )

        pid = str(policy_id or "").strip().lower()
        if pid and (len(pid) != 56 or any(ch not in "0123456789abcdef" for ch in pid)):
            raise ValueError("Cardano Policy ID must be 56 hexadecimal characters (or leave blank for staging simulation).")
        an_hex = self._normalize_asset_name_hex(asset_name or ak)
        dec = max(0, min(12, int(decimals if decimals is not None else 6)))
        disp = str(display_name or ak).strip()[:60]
        now = int(time.time())
        dep_id = f"BDEP-{now}-{secrets.token_hex(3).upper()}"

        with self._lock, self._connect() as conn:
            existing = conn.execute(
                "SELECT * FROM bounty_asset_pools WHERE asset_key = ?", (ak,)
            ).fetchone()
            if existing:
                new_dep = round(float(existing["deposited_amount"] or 0.0) + amt, 6)
                new_rpp = round(rpp if rpp > 0 else float(existing["reward_per_print"] or 0.0), 6)
                conn.execute(
                    """
                    UPDATE bounty_asset_pools
                    SET display_name = CASE WHEN ? != '' THEN ? ELSE display_name END,
                        policy_id = CASE WHEN ? != '' THEN ? ELSE policy_id END,
                        asset_name_hex = CASE WHEN ? != '' THEN ? ELSE asset_name_hex END,
                        decimals = ?,
                        reward_per_print = ?,
                        deposited_amount = ?,
                        active = ?,
                        updated_at = ?
                    WHERE asset_key = ?
                    """,
                    (disp, disp, pid, pid, an_hex, an_hex, dec, new_rpp, new_dep, 1 if active else 0, now, ak),
                )
            else:
                if rpp <= 0:
                    raise ValueError(f"Set a positive reward per print for {ak}.")
                conn.execute(
                    """
                    INSERT INTO bounty_asset_pools (
                        asset_key, ticker, display_name, policy_id, asset_name_hex, decimals,
                        reward_per_print, deposited_amount, allocated_amount, claimed_amount, active, updated_at
                    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, 0.0, 0.0, ?, ?)
                    """,
                    (ak, ak, disp, pid, an_hex, dec, round(rpp, 6), round(amt, 6), 1 if active else 0, now),
                )
            if amt > 0:
                conn.execute(
                    """
                    INSERT INTO bounty_asset_deposits (
                        deposit_id, asset_key, ticker, policy_id, asset_name_hex, decimals,
                        amount, reward_per_print, user_id, cardano_address, tx_hash, notes, created_at
                    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                    """,
                    (
                        dep_id,
                        ak,
                        ak,
                        pid,
                        an_hex,
                        dec,
                        round(amt, 6),
                        round(rpp, 6),
                        str(user_id or ""),
                        str(cardano_address or "").strip(),
                        str(tx_hash or "").strip(),
                        str(notes or "").strip()[:200],
                        now,
                    ),
                )
        return self.get_bounty_pool_summary(user_id)

    def configure_bounty_asset_pool(
        self,
        *,
        asset_key: str,
        reward_per_print: Optional[float] = None,
        active: Optional[bool] = None,
        policy_id: Optional[str] = None,
        asset_name: Optional[str] = None,
        user_id: str = "",
    ) -> Dict[str, Any]:
        ak = self._normalize_asset_key(asset_key)
        now = int(time.time())
        with self._lock, self._connect() as conn:
            if ak == "ADA":
                self._ensure_ada_asset_pool_row(conn)
            row = conn.execute("SELECT * FROM bounty_asset_pools WHERE asset_key = ?", (ak,)).fetchone()
            if not row:
                raise KeyError(f"Asset pool not found: {ak}")
            rpp = round(float(reward_per_print), 6) if (reward_per_print is not None and float(reward_per_print) >= 0) else float(row["reward_per_print"])
            act = (1 if active else 0) if active is not None else int(row["active"])
            pid = str(policy_id).strip().lower() if policy_id is not None else str(row["policy_id"] or "")
            if pid and ak != "ADA" and (len(pid) != 56 or any(ch not in "0123456789abcdef" for ch in pid)):
                raise ValueError("Policy ID must be 56 hex characters.")
            an_hex = self._normalize_asset_name_hex(asset_name) if asset_name is not None else str(row["asset_name_hex"] or "")
            conn.execute(
                """
                UPDATE bounty_asset_pools
                SET reward_per_print = ?, active = ?, policy_id = ?, asset_name_hex = ?, updated_at = ?
                WHERE asset_key = ?
                """,
                (rpp, act, pid, an_hex, now, ak),
            )
        return self.get_bounty_pool_summary(user_id)

    def record_test_print_claim(
        self,
        user_id: str,
        design_key: str,
        material_used: str,
        print_score: int,
        fit_score: int,
        notes: str,
        evidence_url: str,
        evidence_sha256: str,
        reward_ada: Optional[float] = None,
        *,
        evidence_phash: str = "",
        image_width: int = 0,
        image_height: int = 0,
        plate_session_id: str = "",
        challenge_nonce: str = "",
        screen_score: float = 0.75,
        screen_notes: str = "",
        claim_receipt_hash: str = "",
        max_per_design: int = 2,
        challenge_window_seconds: int = 48 * 3600,
        trusted_fast_track: bool = False,
        daily_max_designs: int = 10,
        daily_max_ada: float = 50.0,
    ) -> Dict[str, Any]:
        """Record a photo-evidenced test print with all 6 anti-abuse layers enforced atomically."""
        uid = str(user_id or "").strip()
        dk = str(design_key or "").strip()
        if not uid or not dk:
            raise ValueError("user_id and design_key are required.")
        if not evidence_sha256:
            raise ValueError("Photo evidence of your test print is required to earn rewards.")
        now = int(time.time())
        claim_id = f"CLM-{secrets.token_hex(4).upper()}"
        granted_assets: List[Dict[str, Any]] = []

        with self._lock, self._connect() as conn:
            ada_pool = self._ensure_ada_asset_pool_row(conn)

            # Layer 1: Banned check
            ban_row = conn.execute(
                "SELECT test_print_banned, test_print_ban_reason FROM operator_accounts WHERE user_id = ?",
                (uid,),
            ).fetchone()
            if ban_row and int(ban_row["test_print_banned"] or 0):
                reason = str(ban_row["test_print_ban_reason"] or "Fraudulent test-print submission")
                raise ValueError(f"Operator suspended from Test-Print & Earn: {reason}")

            # Duplicate check for same operator + design
            dup = conn.execute(
                "SELECT claim_id FROM test_print_claims WHERE user_id = ? AND design_key = ? AND status != 'rejected'",
                (uid, dk),
            ).fetchone()
            if dup:
                raise ValueError("You have already submitted test-print evidence for this design.")

            # Layer 2: Global verification cap per design across ALL operators
            if int(max_per_design) > 0:
                g_cnt = int(
                    conn.execute(
                        """
                        SELECT COUNT(*) FROM test_print_claims
                        WHERE design_key = ? AND status IN ('pending_review', 'claimable', 'claimed', 'verified_unfunded')
                        """,
                        (dk,),
                    ).fetchone()[0]
                    or 0
                )
                if g_cnt >= int(max_per_design):
                    raise ValueError(
                        f"Design '{dk}' has already reached its global verification cap ({max_per_design}/{max_per_design})."
                    )

            # Layer 6: Rolling 24-hour per-operator design & ADA caps
            cutoff = now - 86400
            daily_row = conn.execute(
                """
                SELECT COUNT(*) AS cnt, COALESCE(SUM(reward_lovelace), 0) AS total_ll
                FROM test_print_claims
                WHERE user_id = ? AND created_at >= ? AND status IN ('pending_review', 'claimable', 'claimed', 'verified_unfunded')
                """,
                (uid, cutoff),
            ).fetchone()
            daily_cnt = int(daily_row["cnt"] or 0) if daily_row else 0
            daily_ll = int(daily_row["total_ll"] or 0) if daily_row else 0
            if int(daily_max_designs) > 0 and daily_cnt >= int(daily_max_designs):
                raise ValueError(
                    f"Daily test-print cap reached ({daily_cnt}/{daily_max_designs} designs in the last 24h)."
                )

            eff_ada_rate = float(ada_pool["reward_per_print"]) if reward_ada is None else float(reward_ada)
            ada_active = bool(ada_pool.get("active", 1))
            req_ll = int(round(max(0.0, eff_ada_rate) * LOVELACE_PER_ADA)) if ada_active else 0
            daily_max_ll = int(round(max(0.0, float(daily_max_ada)) * LOVELACE_PER_ADA))
            if daily_max_ll > 0 and req_ll > 0:
                rem_daily_ll = max(0, daily_max_ll - daily_ll)
                if rem_daily_ll <= 0:
                    raise ValueError(
                        f"Daily ADA bounty cap reached ({round(daily_ll / LOVELACE_PER_ADA, 2)}/{daily_max_ada} ADA in the last 24h)."
                    )
                req_ll = min(req_ll, rem_daily_ll)

            deposited_ll = int(
                conn.execute(
                    "SELECT COALESCE(SUM(amount_lovelace), 0) FROM bounty_pool_ledger WHERE entry_type = 'deposit'"
                ).fetchone()[0]
                or 0
            )
            withdrawn_ll = int(
                conn.execute(
                    "SELECT COALESCE(SUM(amount_lovelace), 0) FROM bounty_pool_ledger WHERE entry_type = 'withdraw'"
                ).fetchone()[0]
                or 0
            )
            allocated_ll = int(
                conn.execute(
                    "SELECT COALESCE(SUM(reward_lovelace), 0) FROM test_print_claims WHERE status IN ('pending_review', 'claimable', 'claimed')"
                ).fetchone()[0]
                or 0
            )
            avail_ll = max(0, deposited_ll - withdrawn_ll - allocated_ll)
            if req_ll > 0 and avail_ll >= req_ll:
                granted_ll = req_ll
            elif req_ll > 0 and avail_ll > 0:
                granted_ll = avail_ll
            else:
                granted_ll = 0

            # Layer 5: Escrow into pending_review for 48h challenge window unless trusted_fast_track & clean screen
            fast_ok = bool(trusted_fast_track) and float(screen_score) >= 0.70
            release_after = 0 if fast_ok else (now + max(60, int(challenge_window_seconds)))

            # Check active native pools first so we know if any reward was reserved
            native_pools = conn.execute(
                "SELECT * FROM bounty_asset_pools WHERE asset_key != 'ADA' AND active = 1 AND reward_per_print > 0"
            ).fetchall()
            pending_native_grants: List[tuple] = []
            for np in native_pools:
                dep = float(np["deposited_amount"] or 0.0)
                alloc = float(np["allocated_amount"] or 0.0)
                avail_tok = round(max(0.0, dep - alloc), 6)
                rpp = float(np["reward_per_print"] or 0.0)
                if avail_tok <= 0 or rpp <= 0:
                    continue
                grant_amt = round(min(avail_tok, rpp), 6)
                if grant_amt > 0:
                    pending_native_grants.append((np, grant_amt))

            has_any_reward = granted_ll > 0 or bool(pending_native_grants)
            if not has_any_reward:
                st = "verified_unfunded" if fast_ok else "pending_review"
            else:
                st = "claimable" if fast_ok else "pending_review"

            conn.execute(
                """
                INSERT INTO test_print_claims (
                    claim_id, user_id, design_key, material_used, print_score, fit_score,
                    notes, evidence_url, evidence_sha256, evidence_phash,
                    image_width, image_height, plate_session_id, challenge_nonce,
                    screen_score, screen_notes, release_after, claim_receipt_hash,
                    reward_lovelace, status, created_at
                ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                """,
                (
                    claim_id,
                    uid,
                    dk,
                    str(material_used or "PETG").upper(),
                    max(1, min(5, int(print_score))),
                    max(1, min(5, int(fit_score))),
                    str(notes or "").strip()[:400],
                    evidence_url,
                    evidence_sha256,
                    str(evidence_phash or "").strip().lower(),
                    int(image_width or 0),
                    int(image_height or 0),
                    str(plate_session_id or "").strip(),
                    str(challenge_nonce or "").strip().upper(),
                    round(float(screen_score or 0.0), 2),
                    str(screen_notes or "").strip()[:300],
                    release_after,
                    str(claim_receipt_hash or "").strip().lower(),
                    granted_ll,
                    st,
                    now,
                ),
            )

            asset_st = "claimable" if fast_ok else "pending_review"
            for np, grant_amt in pending_native_grants:
                ac_id = f"ACLM-{secrets.token_hex(4).upper()}"
                conn.execute(
                    """
                    INSERT INTO test_print_asset_claims (
                        asset_claim_id, claim_id, user_id, design_key, asset_key, ticker,
                        policy_id, asset_name_hex, decimals, reward_amount, status, created_at
                    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                    """,
                    (
                        ac_id,
                        claim_id,
                        uid,
                        dk,
                        str(np["asset_key"]),
                        str(np["ticker"]),
                        str(np["policy_id"] or ""),
                        str(np["asset_name_hex"] or ""),
                        int(np["decimals"] or 0),
                        grant_amt,
                        asset_st,
                        now,
                    ),
                )
                conn.execute(
                    "UPDATE bounty_asset_pools SET allocated_amount = ROUND(allocated_amount + ?, 6), updated_at = ? WHERE asset_key = ?",
                    (grant_amt, now, str(np["asset_key"])),
                )
                granted_assets.append(
                    {
                        "asset_claim_id": ac_id,
                        "asset_key": str(np["asset_key"]),
                        "ticker": str(np["ticker"]),
                        "reward_amount": grant_amt,
                        "decimals": int(np["decimals"] or 0),
                        "status": asset_st,
                    }
                )

        return {
            "claim_id": claim_id,
            "design_key": dk,
            "reward_ada": round(granted_ll / LOVELACE_PER_ADA, 2),
            "asset_rewards": granted_assets,
            "status": st,
            "release_after": release_after,
            "challenge_nonce": str(challenge_nonce or "").strip().upper(),
            "screen_score": round(float(screen_score or 0.0), 2),
            "screen_notes": str(screen_notes or "").strip()[:300],
            "claim_receipt_hash": str(claim_receipt_hash or "").strip().lower(),
            "evidence_url": evidence_url,
            "evidence_sha256": evidence_sha256,
            "pool": self.get_bounty_pool_summary(uid),
        }

    def review_test_print_claim(
        self,
        *,
        claim_id: str,
        action: str,
        admin_email: str,
        reason: str = "",
        slash_voucher: Optional[Dict[str, Any]] = None,
    ) -> Dict[str, Any]:
        """Layer 1 & Layer 5: Admin approve, reject, or reject_and_slash a pending/claimable test-print claim."""
        cid = str(claim_id or "").strip()
        act = str(action or "").strip().lower()
        if act not in ("approve", "reject", "reject_and_slash"):
            raise ValueError("action must be 'approve', 'reject', or 'reject_and_slash'.")
        now = int(time.time())
        with self._lock, self._connect() as conn:
            row = conn.execute("SELECT * FROM test_print_claims WHERE claim_id = ?", (cid,)).fetchone()
            if not row:
                raise KeyError(f"Test-print claim not found: {cid}")
            cur_status = str(row["status"] or "")
            uid = str(row["user_id"] or "")
            if cur_status == "claimed":
                raise ValueError("This claim has already been paid out on-chain.")
            if act == "approve":
                ll = int(row["reward_lovelace"] or 0)
                has_assets = int(
                    conn.execute(
                        "SELECT COUNT(*) FROM test_print_asset_claims WHERE claim_id = ? AND status IN ('pending_review', 'claimable')",
                        (cid,),
                    ).fetchone()[0]
                    or 0
                )
                next_st = "claimable" if (ll > 0 or has_assets > 0) else "verified_unfunded"
                conn.execute(
                    """
                    UPDATE test_print_claims
                    SET status = ?, reviewed_by = ?, reviewed_at = ?, review_reason = ?, release_after = 0
                    WHERE claim_id = ?
                    """,
                    (next_st, admin_email, now, reason.strip()[:240] or "Admin approved", cid),
                )
                conn.execute(
                    "UPDATE test_print_asset_claims SET status = 'claimable' WHERE claim_id = ? AND status = 'pending_review'",
                    (cid,),
                )
                return {"claim_id": cid, "user_id": uid, "status": next_st, "action": act}

            # Reject or Reject + Slash: refund reserved native tokens back into bounty_asset_pools
            arows = conn.execute(
                "SELECT asset_claim_id, asset_key, reward_amount FROM test_print_asset_claims WHERE claim_id = ? AND status IN ('pending_review', 'claimable')",
                (cid,),
            ).fetchall()
            for ar in arows:
                amt = float(ar["reward_amount"] or 0.0)
                ak = str(ar["asset_key"])
                conn.execute(
                    "UPDATE test_print_asset_claims SET status = 'rejected' WHERE asset_claim_id = ?",
                    (str(ar["asset_claim_id"]),),
                )
                if amt > 0:
                    conn.execute(
                        "UPDATE bounty_asset_pools SET allocated_amount = MAX(0.0, ROUND(allocated_amount - ?, 6)), updated_at = ? WHERE asset_key = ?",
                        (amt, now, ak),
                    )
            sv_json = json.dumps(slash_voucher) if slash_voucher else ""
            conn.execute(
                """
                UPDATE test_print_claims
                SET status = 'rejected',
                    reviewed_by = ?,
                    reviewed_at = ?,
                    review_reason = ?,
                    slash_voucher_json = ?
                WHERE claim_id = ?
                """,
                (admin_email, now, reason.strip()[:240] or "Rejected as invalid/fraudulent evidence", sv_json, cid),
            )
            banned = False
            if act == "reject_and_slash" and uid:
                conn.execute(
                    """
                    UPDATE operator_accounts
                    SET test_print_banned = 1,
                        test_print_ban_reason = ?,
                        updated_at = ?
                    WHERE user_id = ?
                    """,
                    (reason.strip()[:200] or f"Fraudulent test-print evidence ({cid})", now, uid),
                )
                banned = True
            self._ensure_ada_asset_pool_row(conn)
            return {
                "claim_id": cid,
                "user_id": uid,
                "status": "rejected",
                "action": act,
                "operator_banned": banned,
                "slash_voucher": slash_voucher,
            }

    def claim_earned_bounty_ada(
        self,
        user_id: str,
        destination: str,
        claim_address: str,
        oracle_signature_hex: str,
        claim_tx_hash: str = "",
    ) -> Dict[str, Any]:
        """Claim all claimable test-print ADA and Cardano native-asset rewards for user_id."""
        uid = str(user_id or "").strip()
        dest = str(destination or "wallet").strip().lower()
        if dest not in ("wallet", "account_bond", "royalty_gas"):
            dest = "wallet"
        addr = str(claim_address or "").strip()
        if dest == "wallet" and not addr:
            raise ValueError("Connect or enter a Cardano address to claim rewards to your wallet.")
        now = int(time.time())

        claimed_assets_summary: Dict[str, float] = {}
        with self._lock, self._connect() as conn:
            rows = conn.execute(
                "SELECT claim_id, reward_lovelace FROM test_print_claims WHERE user_id = ? AND status = 'claimable'",
                (uid,),
            ).fetchall()
            arows = conn.execute(
                "SELECT asset_claim_id, asset_key, ticker, reward_amount FROM test_print_asset_claims WHERE user_id = ? AND status = 'claimable'",
                (uid,),
            ).fetchall()
            if not rows and not arows:
                raise ValueError("No claimable ADA or native-token rewards available yet.")
            total_ll = sum(int(r["reward_lovelace"]) for r in rows)
            claim_ids = [str(r["claim_id"]) for r in rows]
            txh = claim_tx_hash.strip() or f"voucher_{oracle_signature_hex[:24]}"
            for cid in claim_ids:
                conn.execute(
                    """
                    UPDATE test_print_claims
                    SET status = 'claimed',
                        claim_destination = ?,
                        claim_address = ?,
                        oracle_signature_hex = ?,
                        claim_tx_hash = ?,
                        claimed_at = ?
                    WHERE claim_id = ?
                    """,
                    (dest, addr, oracle_signature_hex, txh, now, cid),
                )
            for ar in arows:
                amt = float(ar["reward_amount"] or 0.0)
                ak = str(ar["asset_key"])
                tk = str(ar["ticker"])
                conn.execute(
                    """
                    UPDATE test_print_asset_claims
                    SET status = 'claimed',
                        claim_destination = ?,
                        claim_address = ?,
                        claim_tx_hash = ?,
                        claimed_at = ?
                    WHERE asset_claim_id = ?
                    """,
                    (dest, addr, txh, now, str(ar["asset_claim_id"])),
                )
                conn.execute(
                    "UPDATE bounty_asset_pools SET claimed_amount = ROUND(claimed_amount + ?, 6), updated_at = ? WHERE asset_key = ?",
                    (amt, now, ak),
                )
                claimed_assets_summary[tk] = round(claimed_assets_summary.get(tk, 0.0) + amt, 6)

        total_ada = round(total_ll / LOVELACE_PER_ADA, 2)
        if total_ada > 0:
            if dest == "account_bond":
                self.upsert_operator_bond(uid, {"topup_ada": total_ada, "cardano_address": addr})
            elif dest == "royalty_gas":
                self.upsert_operator_bond(uid, {"royalty_topup_ada": total_ada, "royalty_wallet_address": addr})

        return {
            "claimed_ada": total_ada,
            "claimed_lovelace": total_ll,
            "claimed_assets": [{"ticker": k, "amount": v} for k, v in claimed_assets_summary.items()],
            "claim_ids": claim_ids,
            "destination": dest,
            "claim_address": addr,
            "oracle_signature_hex": oracle_signature_hex,
            "claim_tx_hash": txh,
            "pool": self.get_bounty_pool_summary(uid),
            "account": self.get_operator_account(uid),
        }

    # ------------------------------------------------------------------
    # Designer Direct Payouts & Lifetime Digital .STL Licenses
    # ------------------------------------------------------------------

    def get_designer_payouts(self, user_id: str, include_secrets: bool = False) -> Dict[str, Any]:
        uid = str(user_id or "").strip()
        if not uid:
            return {
                "user_id": "",
                "designer_stripe_account_id": "",
                "has_stripe": False,
                "has_riverark": False,
                "designer_riverark_base_url": "https://ark.riverark.io",
                "designer_currency": "USD",
            }
        with self._lock, self._connect() as conn:
            row = conn.execute(
                """
                SELECT user_id, default_designer_handle, cardano_address,
                       designer_stripe_account_id, designer_riverark_api_key,
                       designer_riverark_base_url, designer_currency
                FROM users WHERE user_id = ?
                """,
                (uid,),
            ).fetchone()
        if not row:
            return {
                "user_id": uid,
                "designer_stripe_account_id": "",
                "has_stripe": False,
                "has_riverark": False,
                "designer_riverark_base_url": "https://ark.riverark.io",
                "designer_currency": "USD",
            }
        ra_key = str(row["designer_riverark_api_key"] or "").strip()
        st_id = str(row["designer_stripe_account_id"] or "").strip()
        c_addr = str(row["cardano_address"] or "").strip()
        out: Dict[str, Any] = {
            "user_id": uid,
            "default_designer_handle": str(row["default_designer_handle"] or ""),
            "cardano_address": c_addr,
            "has_cardano": bool(c_addr),
            "designer_stripe_account_id": st_id,
            "has_stripe": bool(st_id),
            "has_riverark": bool(ra_key),
            "designer_riverark_base_url": str(row["designer_riverark_base_url"] or "https://ark.riverark.io"),
            "designer_currency": normalize_shop_currency(row["designer_currency"]),
        }
        if include_secrets:
            out["designer_riverark_api_key"] = ra_key
        return out

    def update_designer_payouts(self, user_id: str, data: Dict[str, Any]) -> Dict[str, Any]:
        uid = str(user_id or "").strip()
        if not uid:
            raise ValueError("Designer user_id is required.")
        st_id = str(data.get("designer_stripe_account_id") or "").strip()[:64]
        ra_key = str(data.get("designer_riverark_api_key") or "").strip()[:128]
        ra_base = str(data.get("designer_riverark_base_url") or "https://ark.riverark.io").strip()[:160]
        cur = normalize_shop_currency(data.get("designer_currency", "USD"))
        clear_ra = bool(data.get("clear_riverark_key"))
        has_cardano_field = "cardano_address" in data
        c_addr = str(data.get("cardano_address") or "").strip()[:160] if has_cardano_field else ""
        if c_addr and not (c_addr.startswith("addr1") or c_addr.startswith("addr_test1")):
            raise ValueError("Cardano royalty address must start with addr1... or addr_test1...")
        if c_addr and len(c_addr) < 20:
            raise ValueError("Cardano royalty address looks too short.")
        with self._lock, self._connect() as conn:
            existing = conn.execute(
                "SELECT designer_riverark_api_key, cardano_address FROM users WHERE user_id = ?", (uid,)
            ).fetchone()
            if not existing:
                raise KeyError("User account not found.")
            keep_ra = "" if clear_ra else (ra_key if ra_key else str(existing["designer_riverark_api_key"] or ""))
            keep_cardano = c_addr if has_cardano_field else str(existing["cardano_address"] or "")
            conn.execute(
                """
                UPDATE users
                SET cardano_address = ?,
                    designer_stripe_account_id = ?,
                    designer_riverark_api_key = ?,
                    designer_riverark_base_url = ?,
                    designer_currency = ?
                WHERE user_id = ?
                """,
                (keep_cardano, st_id, keep_ra, ra_base or "https://ark.riverark.io", cur, uid),
            )
        return self.get_designer_payouts(uid, include_secrets=False)

    def create_digital_license(self, rec: Dict[str, Any]) -> Dict[str, Any]:
        now = int(time.time())
        with self._lock, self._connect() as conn:
            conn.execute(
                """
                INSERT INTO digital_licenses (
                    license_id, design_key, item_type, item_name, license_tier,
                    price_usd, currency, designer_user_id, designer_handle,
                    buyer_user_id, buyer_email, buyer_name,
                    payment_rail, payment_status, invoice_ref, payment_qr_data,
                    stripe_payment_intent_id, download_token, downloads_count, created_at
                ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, 0, ?)
                """,
                (
                    str(rec["license_id"]),
                    str(rec["design_key"]),
                    str(rec.get("item_type") or "single"),
                    str(rec.get("item_name") or ""),
                    str(rec["license_tier"]),
                    round(float(rec["price_usd"]), 2),
                    normalize_shop_currency(rec.get("currency", "USD")),
                    str(rec.get("designer_user_id") or ""),
                    str(rec.get("designer_handle") or "Community Designer"),
                    str(rec.get("buyer_user_id") or ""),
                    str(rec.get("buyer_email") or ""),
                    str(rec.get("buyer_name") or ""),
                    str(rec.get("payment_rail") or "riverark"),
                    str(rec.get("payment_status") or "pending"),
                    str(rec.get("invoice_ref") or ""),
                    str(rec.get("payment_qr_data") or ""),
                    str(rec.get("stripe_payment_intent_id") or ""),
                    str(rec.get("download_token") or ""),
                    now,
                ),
            )
        return self.get_digital_license(str(rec["license_id"]))  # type: ignore[return-value]

    def get_digital_license(self, license_id: str) -> Optional[Dict[str, Any]]:
        with self._lock, self._connect() as conn:
            r = conn.execute(
                "SELECT * FROM digital_licenses WHERE license_id = ?", (str(license_id),)
            ).fetchone()
        return dict(r) if r else None

    def list_licenses_by_invoice_ref(self, invoice_ref: str) -> List[Dict[str, Any]]:
        ref = str(invoice_ref or "").strip()
        if not ref:
            return []
        with self._lock, self._connect() as conn:
            rows = conn.execute(
                "SELECT * FROM digital_licenses WHERE invoice_ref = ? ORDER BY created_at ASC, license_id ASC",
                (ref,),
            ).fetchall()
        return [dict(r) for r in rows]

    def find_license_by_payment_ref(self, payment_ref: str) -> Optional[Dict[str, Any]]:
        ref = str(payment_ref or "").strip()
        if not ref:
            return None
        with self._lock, self._connect() as conn:
            r = conn.execute(
                "SELECT * FROM digital_licenses WHERE stripe_payment_intent_id = ? LIMIT 1",
                (ref,),
            ).fetchone()
        return dict(r) if r else None

    def mark_digital_license_paid(
        self,
        license_id: str,
        payment_rail: Optional[str] = None,
        stripe_payment_intent_id: str = "",
    ) -> Dict[str, Any]:
        now = int(time.time())
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT * FROM digital_licenses WHERE license_id = ?", (str(license_id),)
            ).fetchone()
            if not row:
                raise KeyError(f"License not found: {license_id}")
            rail = payment_rail or str(row["payment_rail"] or "riverark")
            pi = stripe_payment_intent_id or str(row["stripe_payment_intent_id"] or "")
            paid_at = int(row["paid_at"] or now)
            inv_ref = str(row["invoice_ref"] or "").strip()
            if inv_ref:
                conn.execute(
                    """
                    UPDATE digital_licenses
                    SET payment_status = 'paid',
                        payment_rail = ?,
                        stripe_payment_intent_id = ?,
                        paid_at = COALESCE(paid_at, ?)
                    WHERE invoice_ref = ?
                    """,
                    (rail, pi, paid_at, inv_ref),
                )
            else:
                conn.execute(
                    """
                    UPDATE digital_licenses
                    SET payment_status = 'paid',
                        payment_rail = ?,
                        stripe_payment_intent_id = ?,
                        paid_at = ?
                    WHERE license_id = ?
                    """,
                    (rail, pi, paid_at, str(license_id)),
                )
        return self.get_digital_license(str(license_id))  # type: ignore[return-value]

    def increment_license_download(self, license_id: str) -> None:
        with self._lock, self._connect() as conn:
            conn.execute(
                "UPDATE digital_licenses SET downloads_count = downloads_count + 1 WHERE license_id = ?",
                (str(license_id),),
            )

    def list_buyer_licenses(self, user_id: str) -> List[Dict[str, Any]]:
        uid = str(user_id or "").strip()
        if not uid:
            return []
        with self._lock, self._connect() as conn:
            rows = conn.execute(
                """
                SELECT * FROM digital_licenses
                WHERE buyer_user_id = ? AND payment_status = 'paid'
                ORDER BY paid_at DESC, created_at DESC
                LIMIT 100
                """,
                (uid,),
            ).fetchall()
        return [dict(r) for r in rows]

    def list_designer_license_sales(self, user_id: str = "") -> List[Dict[str, Any]]:
        with self._lock, self._connect() as conn:
            if user_id:
                rows = conn.execute(
                    """
                    SELECT * FROM digital_licenses
                    WHERE designer_user_id = ? AND payment_status = 'paid'
                    ORDER BY paid_at DESC
                    LIMIT 100
                    """,
                    (str(user_id),),
                ).fetchall()
            else:
                rows = conn.execute(
                    """
                    SELECT * FROM digital_licenses
                    WHERE payment_status = 'paid'
                    ORDER BY paid_at DESC
                    LIMIT 100
                    """
                ).fetchall()
        return [dict(r) for r in rows]

    def create_design_pack(self, data: Dict[str, Any]) -> Dict[str, Any]:
        import re as _re

        uid = str(data.get("designer_user_id") or "").strip()
        name = str(data.get("name") or "").strip()[:100]
        if not uid:
            raise ValueError("Sign in as a designer to create a design pack.")
        if not name:
            raise ValueError("Design pack name is required.")
        raw_keys = data.get("design_keys") or []
        keys = [str(k).strip() for k in raw_keys if str(k).strip()]
        # Deduplicate preserving order
        seen = set()
        uniq_keys = []
        for k in keys:
            if k not in seen:
                seen.add(k)
                uniq_keys.append(k)
        if len(uniq_keys) < 2:
            raise ValueError("Select at least 2 designs to create a Design Pack.")
        p_usd = round(max(0.0, float(data.get("personal_download_usd") or 0.0)), 2)
        c_usd = round(max(0.0, float(data.get("commercial_license_usd") or 0.0)), 2)
        if p_usd <= 0.0 and c_usd <= 0.0:
            raise ValueError("Set a Personal or Commercial lifetime price for the Design Pack.")

        slug = _re.sub(r"[^a-z0-9]+", "-", name.lower()).strip("-")[:36] or "pack"
        now = int(time.time())
        pack_id = f"{slug}-{now % 100000}"
        with self._lock, self._connect() as conn:
            conn.execute(
                """
                INSERT INTO design_packs (
                    pack_id, name, description, category,
                    designer_user_id, designer_handle, design_keys_json,
                    personal_download_usd, commercial_license_usd, created_at
                ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                """,
                (
                    pack_id,
                    name,
                    str(data.get("description") or "").strip()[:400],
                    str(data.get("category") or "Design Packs").strip()[:60],
                    uid,
                    str(data.get("designer_handle") or "Community Designer").strip()[:60],
                    json.dumps(uniq_keys),
                    p_usd,
                    c_usd,
                    now,
                ),
            )
        return self.get_design_pack(pack_id)  # type: ignore[return-value]

    def get_design_pack(self, pack_id: str) -> Optional[Dict[str, Any]]:
        with self._lock, self._connect() as conn:
            r = conn.execute("SELECT * FROM design_packs WHERE pack_id = ?", (str(pack_id),)).fetchone()
        if not r:
            return None
        d = dict(r)
        try:
            d["design_keys"] = json.loads(d.pop("design_keys_json", "[]") or "[]")
        except Exception:
            d["design_keys"] = []
        d["item_type"] = "pack"
        d["design_key"] = f"pack:{d['pack_id']}"
        return d

    def list_design_packs(self, designer_user_id: str = "") -> List[Dict[str, Any]]:
        with self._lock, self._connect() as conn:
            if designer_user_id:
                rows = conn.execute(
                    "SELECT * FROM design_packs WHERE designer_user_id = ? ORDER BY created_at DESC LIMIT 100",
                    (str(designer_user_id),),
                ).fetchall()
            else:
                rows = conn.execute(
                    "SELECT * FROM design_packs ORDER BY created_at DESC LIMIT 100"
                ).fetchall()
        out = []
        for r in rows:
            d = dict(r)
            try:
                d["design_keys"] = json.loads(d.pop("design_keys_json", "[]") or "[]")
            except Exception:
                d["design_keys"] = []
            d["item_type"] = "pack"
            d["design_key"] = f"pack:{d['pack_id']}"
            out.append(d)
        return out

    # ------------------------------------------------------------------
    # Designer Platform Fee Ledger & Post-Billing (Adosia / LoboLoco LLC)
    # ------------------------------------------------------------------

    def get_user_by_email(self, email: str) -> Optional[Dict[str, Any]]:
        clean = str(email or "").strip().lower()
        if not clean:
            return None
        with self._lock, self._connect() as conn:
            r = conn.execute("SELECT * FROM users WHERE lower(email) = ? LIMIT 1", (clean,)).fetchone()
        return dict(r) if r else None

    def set_designer_stripe_customer(self, user_id: str, customer_id: str) -> None:
        uid = str(user_id or "").strip()
        cid = str(customer_id or "").strip()
        if not uid or not cid:
            return
        with self._lock, self._connect() as conn:
            conn.execute(
                "UPDATE users SET billing_stripe_customer_id = ? WHERE user_id = ?",
                (cid, uid),
            )

    def save_designer_billing_card(
        self,
        user_id: str,
        *,
        customer_id: str,
        payment_method_id: str,
        card_brand: str,
        card_last4: str,
        card_exp: str,
        terms_ip: str = "",
    ) -> Dict[str, Any]:
        uid = str(user_id or "").strip()
        if not uid:
            raise ValueError("user_id is required")
        now = int(time.time())
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT billing_status FROM users WHERE user_id = ?",
                (uid,),
            ).fetchone()
            cur_status = str(row["billing_status"] or "none") if row else "none"
            unpaid_row = conn.execute(
                "SELECT COALESCE(SUM(fee_usd), 0.0) FROM designer_fee_ledger WHERE designer_user_id = ? AND billing_status IN ('accrued', 'failed')",
                (uid,),
            ).fetchone()
            unpaid_amt = round(float(unpaid_row[0] or 0.0), 2) if unpaid_row else 0.0
            next_status = cur_status if (cur_status in ("past_due", "paused") and unpaid_amt > 0.0) else "active"
            conn.execute(
                """
                UPDATE users
                SET billing_stripe_customer_id = ?,
                    billing_payment_method_id = ?,
                    billing_card_brand = ?,
                    billing_card_last4 = ?,
                    billing_card_exp = ?,
                    billing_terms_accepted_at = ?,
                    billing_terms_ip = ?,
                    billing_status = ?,
                    billing_past_due_since = CASE WHEN ? = 'active' THEN 0 ELSE billing_past_due_since END
                WHERE user_id = ?
                """,
                (
                    str(customer_id or "").strip(),
                    str(payment_method_id or "").strip(),
                    str(card_brand or "card").strip().lower()[:24],
                    str(card_last4 or "0000").strip()[-4:],
                    str(card_exp or "").strip()[:10],
                    now,
                    str(terms_ip or "").strip()[:64],
                    next_status,
                    next_status,
                    uid,
                ),
            )
        return self.get_designer_billing(uid)

    def refresh_past_due_pauses(self, grace_seconds: int = 7 * 86400) -> int:
        cutoff = int(time.time()) - max(60, int(grace_seconds))
        with self._lock, self._connect() as conn:
            cur = conn.execute(
                """
                UPDATE users
                SET billing_status = 'paused'
                WHERE billing_status = 'past_due'
                  AND billing_past_due_since > 0
                  AND billing_past_due_since <= ?
                """,
                (cutoff,),
            )
            return int(cur.rowcount or 0)

    def get_designer_billing(self, user_id: str, include_all_for_admin: bool = False) -> Dict[str, Any]:
        uid = str(user_id or "").strip()
        self.refresh_past_due_pauses()
        with self._lock, self._connect() as conn:
            u = conn.execute(
                """
                SELECT user_id, email, display_name, default_designer_handle,
                       billing_stripe_customer_id, billing_payment_method_id,
                       billing_card_brand, billing_card_last4, billing_card_exp,
                       billing_terms_accepted_at, billing_terms_ip,
                       billing_status, billing_past_due_since
                FROM users WHERE user_id = ?
                """,
                (uid,),
            ).fetchone()
            if include_all_for_admin:
                ledger_rows = conn.execute(
                    "SELECT * FROM designer_fee_ledger ORDER BY created_at DESC LIMIT 100"
                ).fetchall()
                inv_rows = conn.execute(
                    "SELECT * FROM designer_billing_invoices ORDER BY created_at DESC LIMIT 50"
                ).fetchall()
            else:
                ledger_rows = conn.execute(
                    "SELECT * FROM designer_fee_ledger WHERE designer_user_id = ? ORDER BY created_at DESC LIMIT 100",
                    (uid,),
                ).fetchall()
                inv_rows = conn.execute(
                    "SELECT * FROM designer_billing_invoices WHERE designer_user_id = ? ORDER BY created_at DESC LIMIT 50",
                    (uid,),
                ).fetchall()

        ledger = [dict(r) for r in ledger_rows]
        invoices = []
        for r in inv_rows:
            d = dict(r)
            try:
                d["evidence"] = json.loads(d.pop("evidence_json", "[]") or "[]")
            except Exception:
                d["evidence"] = []
            invoices.append(d)

        accrued_usd = round(
            sum(float(r.get("fee_usd") or 0.0) for r in ledger if r.get("billing_status") in ("accrued", "failed")),
            2,
        )
        collected_checkout_usd = round(
            sum(float(r.get("fee_usd") or 0.0) for r in ledger if r.get("billing_status") == "collected_at_checkout"),
            2,
        )
        billed_paid_usd = round(
            sum(float(r.get("fee_usd") or 0.0) for r in ledger if r.get("billing_status") == "paid"),
            2,
        )
        gross_stl_usd = round(sum(float(r.get("gross_usd") or 0.0) for r in ledger), 2)

        has_card = bool(u and str(u["billing_payment_method_id"] or "").strip())
        status = str(u["billing_status"] or ("active" if has_card else "none")) if u else "none"
        brand = str(u["billing_card_brand"] or "").strip().lower() if u else ""
        last4 = str(u["billing_card_last4"] or "").strip() if u else ""
        exp = str(u["billing_card_exp"] or "").strip() if u else ""
        card_summary = f"{brand.title() if brand else 'Card'} .... {last4}" + (f" (Exp {exp})" if exp else "") if has_card else ""
        past_due_since = int(u["billing_past_due_since"] or 0) if u else 0
        days_until_pause = 0
        if status == "past_due" and past_due_since > 0:
            rem = (past_due_since + 7 * 86400) - int(time.time())
            days_until_pause = max(0, int((rem + 86399) // 86400))

        return {
            "user_id": uid,
            "has_card": has_card,
            "can_publish": bool(has_card and status != "paused"),
            "billing_status": status,
            "stripe_customer_id": str(u["billing_stripe_customer_id"] or "") if u else "",
            "payment_method_id": str(u["billing_payment_method_id"] or "") if u else "",
            "card_brand": brand,
            "card_last4": last4,
            "card_exp": exp,
            "card_summary": card_summary,
            "terms_accepted_at": int(u["billing_terms_accepted_at"] or 0) if u else 0,
            "past_due_since": past_due_since,
            "days_until_pause": days_until_pause,
            "gross_stl_usd": gross_stl_usd,
            "accrued_fee_usd": accrued_usd,
            "collected_at_checkout_usd": collected_checkout_usd,
            "billed_paid_usd": billed_paid_usd,
            "total_platform_fees_usd": round(accrued_usd + collected_checkout_usd + billed_paid_usd, 2),
            "ledger": ledger,
            "invoices": invoices,
        }

    def record_license_platform_fee(
        self,
        license_row: Dict[str, Any],
        fee_pct: float = 0.10,
        designer_user_id_override: str = "",
        provider_ref: str = "",
    ) -> Optional[Dict[str, Any]]:
        """Idempotently record Adosia (LoboLoco LLC) platform fee on a paid .STL license (ALL designers incl. RiverArk Official)."""
        lic_id = str(license_row.get("license_id") or "").strip()
        if not lic_id:
            return None
        gross = round(max(0.0, float(license_row.get("price_usd") or 0.0)), 2)
        if gross <= 0.0:
            return None
        pct = round(max(0.0, min(0.50, float(fee_pct))), 4)
        fee_usd = round(gross * pct, 2)
        if fee_usd <= 0.0:
            fee_usd = 0.01
        rail = str(license_row.get("payment_rail") or "riverark").strip().lower()
        b_status = "collected_at_checkout" if rail.startswith("stripe_") else "accrued"
        uid = str(designer_user_id_override or license_row.get("designer_user_id") or "").strip()
        handle = str(license_row.get("designer_handle") or "Community Designer").strip()
        if not uid and handle.lower() == "riverark official":
            uid = "riverark_official"
        now = int(time.time())
        orig_pay_ref = str(provider_ref or license_row.get("stripe_payment_intent_id") or "").strip()
        ledger_id = f"FEE-{now}-{secrets.token_hex(4).upper()}"
        with self._lock, self._connect() as conn:
            existing = conn.execute(
                "SELECT * FROM designer_fee_ledger WHERE license_id = ?",
                (lic_id,),
            ).fetchone()
            if existing:
                return dict(existing)
            conn.execute(
                """
                INSERT INTO designer_fee_ledger (
                    ledger_id, designer_user_id, designer_handle, license_id,
                    design_key, item_name, license_tier, gross_usd, fee_pct, fee_usd,
                    currency, payment_rail, original_invoice_ref, original_payment_ref,
                    buyer_user_id, buyer_email, sale_paid_at, billing_status,
                    billing_invoice_id, created_at
                ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, '', ?)
                """,
                (
                    ledger_id,
                    uid,
                    handle,
                    lic_id,
                    str(license_row.get("design_key") or ""),
                    str(license_row.get("item_name") or ""),
                    str(license_row.get("license_tier") or "personal"),
                    gross,
                    pct,
                    fee_usd,
                    normalize_shop_currency(license_row.get("currency", "USD")),
                    rail,
                    str(license_row.get("invoice_ref") or ""),
                    orig_pay_ref,
                    str(license_row.get("buyer_user_id") or ""),
                    str(license_row.get("buyer_email") or ""),
                    int(license_row.get("paid_at") or now),
                    b_status,
                    now,
                ),
            )
            row = conn.execute("SELECT * FROM designer_fee_ledger WHERE ledger_id = ?", (ledger_id,)).fetchone()
        return dict(row) if row else None

    def list_unpaid_fee_rows(self, designer_user_id: str) -> List[Dict[str, Any]]:
        uid = str(designer_user_id or "").strip()
        if not uid:
            return []
        with self._lock, self._connect() as conn:
            rows = conn.execute(
                """
                SELECT * FROM designer_fee_ledger
                WHERE designer_user_id = ? AND billing_status IN ('accrued', 'failed')
                ORDER BY created_at ASC
                """,
                (uid,),
            ).fetchall()
        return [dict(r) for r in rows]

    def list_designer_ids_with_unpaid_fees(self) -> List[str]:
        with self._lock, self._connect() as conn:
            rows = conn.execute(
                """
                SELECT DISTINCT designer_user_id FROM designer_fee_ledger
                WHERE billing_status IN ('accrued', 'failed') AND designer_user_id != ''
                """
            ).fetchall()
        return [str(r[0]) for r in rows if r[0]]

    def record_billing_invoice_attempt(
        self,
        *,
        invoice_id: str,
        designer_user_id: str,
        designer_handle: str,
        billing_entity: str,
        amount_usd: float,
        currency: str,
        trigger_reason: str,
        card_summary: str,
        ledger_rows: List[Dict[str, Any]],
        succeeded: bool,
        stripe_payment_intent_id: str = "",
        failure_reason: str = "",
    ) -> Dict[str, Any]:
        now = int(time.time())
        evidence = [
            {
                "ledger_id": r["ledger_id"],
                "license_id": r["license_id"],
                "item_name": r["item_name"],
                "license_tier": r["license_tier"],
                "gross_usd": float(r["gross_usd"]),
                "fee_usd": float(r["fee_usd"]),
                "payment_rail": r["payment_rail"],
                "original_invoice_ref": r["original_invoice_ref"],
                "original_payment_ref": r["original_payment_ref"],
                "buyer_email": r["buyer_email"],
                "sale_paid_at": int(r["sale_paid_at"] or 0),
            }
            for r in ledger_rows
        ]
        status = "paid" if succeeded else "failed"
        with self._lock, self._connect() as conn:
            conn.execute(
                """
                INSERT INTO designer_billing_invoices (
                    invoice_id, designer_user_id, designer_handle, billing_entity,
                    amount_usd, currency, line_count, trigger_reason,
                    stripe_payment_intent_id, card_summary, evidence_json,
                    status, failure_reason, created_at, paid_at
                ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                """,
                (
                    invoice_id,
                    designer_user_id,
                    designer_handle,
                    billing_entity,
                    round(float(amount_usd), 2),
                    normalize_shop_currency(currency or "USD"),
                    len(ledger_rows),
                    trigger_reason,
                    str(stripe_payment_intent_id or ""),
                    str(card_summary or ""),
                    json.dumps(evidence),
                    status,
                    str(failure_reason or "")[:300],
                    now,
                    now if succeeded else None,
                ),
            )
            lids = [r["ledger_id"] for r in ledger_rows]
            if lids:
                placeholders = ",".join("?" for _ in lids)
                if succeeded:
                    conn.execute(
                        f"UPDATE designer_fee_ledger SET billing_status = 'paid', billing_invoice_id = ? WHERE ledger_id IN ({placeholders})",
                        [invoice_id] + lids,
                    )
                else:
                    conn.execute(
                        f"UPDATE designer_fee_ledger SET billing_status = 'failed', billing_invoice_id = ? WHERE ledger_id IN ({placeholders})",
                        [invoice_id] + lids,
                    )
            if succeeded:
                conn.execute(
                    """
                    UPDATE users
                    SET billing_status = 'active',
                        billing_past_due_since = 0
                    WHERE user_id = ?
                    """,
                    (designer_user_id,),
                )
            else:
                conn.execute(
                    """
                    UPDATE users
                    SET billing_status = CASE WHEN billing_status = 'paused' THEN 'paused' ELSE 'past_due' END,
                        billing_past_due_since = CASE WHEN billing_past_due_since > 0 THEN billing_past_due_since ELSE ? END
                    WHERE user_id = ?
                    """,
                    (now, designer_user_id),
                )
            row = conn.execute(
                "SELECT * FROM designer_billing_invoices WHERE invoice_id = ?",
                (invoice_id,),
            ).fetchone()
        out = dict(row)
        out["evidence"] = evidence
        out.pop("evidence_json", None)
        return out
