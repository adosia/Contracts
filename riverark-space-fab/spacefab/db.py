"""SQLite persistence for ADA-bonded printers, riverArk USD orders, and Cardano attestations."""

from __future__ import annotations

import json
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
                    now,
                ),
            ]
            conn.executemany(
                """
                INSERT INTO printers (
                    machine_id, display_name, region_code, operator_pkh,
                    stake_key_hash, cip68_asset_id, bond_lovelace,
                    jobs_completed, jobs_missed, attestation_nonce,
                    status, created_at
                ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                """,
                seeds,
            )

    def _enrich_printer(self, row: sqlite3.Row, active_unshipped_usd: float) -> Dict[str, Any]:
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
        d["available_cap_usd"] = available_usd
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
        d["moonpay_topup_url"] = moonpay_ada_topup_url(rw_addr, default_usd=50)
        rails = ["riverArk USD" + (" (Live)" if has_live_key else " (Sandbox)")]
        if d["accepts_card"]:
            rails.append("Visa/Apple Pay" + (" (Stripe Live)" if d["has_live_stripe"] else " (Card Sandbox)"))
        d["settlement_rail"] = " + ".join(rails)
        return d

    def _active_unshipped_usd(self, conn: sqlite3.Connection, machine_id: str) -> float:
        row = conn.execute(
            """
            SELECT COALESCE(SUM(total_usd), 0.0)
            FROM orders
            WHERE machine_id = ?
              AND payment_status = 'paid'
              AND fulfillment_status IN ('queued', 'printing')
            """,
            (machine_id,),
        ).fetchone()
        return float(row[0] or 0.0)

    def list_printers(self) -> List[Dict[str, Any]]:
        with self._lock, self._connect() as conn:
            rows = conn.execute(
                "SELECT * FROM printers ORDER BY jobs_completed DESC, bond_lovelace DESC"
            ).fetchall()
            return [
                self._enrich_printer(r, self._active_unshipped_usd(conn, r["machine_id"]))
                for r in rows
            ]

    def get_printer(self, machine_id: str, include_secrets: bool = False) -> Optional[Dict[str, Any]]:
        with self._lock, self._connect() as conn:
            row = conn.execute(
                "SELECT * FROM printers WHERE machine_id = ?", (machine_id,)
            ).fetchone()
            if not row:
                return None
            unshipped = self._active_unshipped_usd(conn, machine_id)
            enriched = self._enrich_printer(row, unshipped)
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
                        royalty_wallet_address = CASE WHEN ? != '' THEN ? ELSE royalty_wallet_address END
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
                        created_at
                    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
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
                        now,
                    ),
                )
        return self.get_printer(machine_id)  # type: ignore[return-value]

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
        with self._lock, self._connect() as conn:
            conn.execute(
                """
                INSERT INTO orders (
                    order_id, model_id, model_name, item_type, parts_json, material, color,
                    layer_height, infill_pct, supports, quantity,
                    total_usd, shipping_method, shipping_usd,
                    filament_grams, print_hours, machine_id,
                    buyer_name, shipping_address, shipping_zip,
                    trade_no, invoice_ref, bolt11,
                    provider_invoice_id, quote_expiration, quote_expires_at,
                    sandbox, payment_status, fulfillment_status,
                    ship_deadline_at, created_at,
                    payment_rail, stripe_payment_intent_id,
                    designer_handle, designer_address, designer_pkh,
                    royalty_ada, oracle_fee_ada
                ) VALUES (
                    :order_id, :model_id, :model_name, :item_type, :parts_json, :material, :color,
                    :layer_height, :infill_pct, :supports, :quantity,
                    :total_usd, :shipping_method, :shipping_usd,
                    :filament_grams, :print_hours, :machine_id,
                    :buyer_name, :shipping_address, :shipping_zip,
                    :trade_no, :invoice_ref, :bolt11,
                    :provider_invoice_id, :quote_expiration, :quote_expires_at,
                    :sandbox, :payment_status, :fulfillment_status,
                    :ship_deadline_at, :created_at,
                    :payment_rail, :stripe_payment_intent_id,
                    :designer_handle, :designer_address, :designer_pkh,
                    :royalty_ada, :oracle_fee_ada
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
                    tracking_number = ?, shipped_at = ?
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
                        status = ?, cooldown_unlock_at = ?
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
                        last_attestation_hash, status, cooldown_unlock_at, created_at
                    ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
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
        """Aggregate verified Cardano ADA royalties earned by designers from shipped orders."""
        with self._lock, self._connect() as conn:
            rows = conn.execute(
                """
                SELECT designer_handle, designer_address,
                       COUNT(*) AS shipped_orders,
                       COALESCE(SUM(quantity), 0) AS total_units,
                       COALESCE(SUM(royalty_ada), 0.0) AS total_royalty_ada,
                       COALESCE(SUM(oracle_fee_ada), 0.0) AS total_oracle_ada
                FROM orders
                WHERE fulfillment_status = 'shipped'
                GROUP BY designer_handle, designer_address
                ORDER BY total_royalty_ada DESC
                """
            ).fetchall()
            return [
                {
                    "designer_handle": r["designer_handle"] or "RiverArk Official",
                    "designer_address": r["designer_address"] or "",
                    "shipped_orders": int(r["shipped_orders"]),
                    "total_units": int(r["total_units"]),
                    "total_royalty_ada": round(float(r["total_royalty_ada"]), 2),
                    "total_oracle_ada": round(float(r["total_oracle_ada"]), 2),
                }
                for r in rows
            ]
