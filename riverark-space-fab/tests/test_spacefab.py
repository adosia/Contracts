"""End-to-end & unit tests for Adosia Space Fab (riverArk USD + Cardano ADA Bond)."""

from __future__ import annotations

import json
import tempfile
import threading
import unittest
from http.server import BaseHTTPRequestHandler, HTTPServer
from pathlib import Path
from urllib import error as urlerror
from urllib import request as urlrequest

from spacefab.cardano_bond import (
    LOVELACE_PER_ADA,
    Ed25519ShippingOracle,
    _normalize_koios_utxos,
    _normalize_kupo_utxos,
    compute_order_cap_usd,
    decode_bond_utxos,
    fetch_bond_utxos,
)
from spacefab.cardano_cbor import (
    decode_printer_datum_cbor,
    encode_bond_params_cbor,
    encode_printer_datum_cbor,
)
from spacefab.printer_bridge import dispatch_print_job, test_printer_connection
from spacefab.riverark_client import RiverArkAPIError, RiverArkClient
from spacefab.server import run_server
from spacefab.shipping import carrier_tracking_url, quote_shipping_options
from spacefab.slicer import estimate_slice
from spacefab.stl_catalog import ModelCatalog, parse_stl_bytes

ASCII_CUBE_STL = b"""solid cube
  facet normal 0 0 -1
    outer loop
      vertex 0 0 0
      vertex 20 20 0
      vertex 20 0 0
    endloop
  endfacet
  facet normal 0 0 -1
    outer loop
      vertex 0 0 0
      vertex 0 20 0
      vertex 20 20 0
    endloop
  endfacet
  facet normal 0 0 1
    outer loop
      vertex 0 0 20
      vertex 20 0 20
      vertex 20 20 20
    endloop
  endfacet
  facet normal 0 0 1
    outer loop
      vertex 0 0 20
      vertex 20 20 20
      vertex 0 20 20
    endloop
  endfacet
  facet normal 0 -1 0
    outer loop
      vertex 0 0 0
      vertex 20 0 0
      vertex 20 0 20
    endloop
  endfacet
  facet normal 0 -1 0
    outer loop
      vertex 0 0 0
      vertex 20 0 20
      vertex 0 0 20
    endloop
  endfacet
  facet normal 0 1 0
    outer loop
      vertex 0 20 0
      vertex 20 20 20
      vertex 20 20 0
    endloop
  endfacet
  facet normal 0 1 0
    outer loop
      vertex 0 20 0
      vertex 0 20 20
      vertex 20 20 20
    endloop
  endfacet
  facet normal -1 0 0
    outer loop
      vertex 0 0 0
      vertex 0 0 20
      vertex 0 20 20
    endloop
  endfacet
  facet normal -1 0 0
    outer loop
      vertex 0 0 0
      vertex 0 20 20
      vertex 0 20 0
    endloop
  endfacet
  facet normal 1 0 0
    outer loop
      vertex 20 0 0
      vertex 20 20 0
      vertex 20 20 20
    endloop
  endfacet
  facet normal 1 0 0
    outer loop
      vertex 20 0 0
      vertex 20 20 20
      vertex 20 0 20
    endloop
  endfacet
endsolid cube
"""


class TestAikenCrossLanguageVectors(unittest.TestCase):
    """Guarantees byte-for-byte parity with `printer-bond/validators/printer_bond.ak`
    and `printer-bond/validators/test_print_pool.ak` (v2.1 hardened)."""

    def test_ed25519_matches_aiken_validator_tests(self) -> None:
        oracle = Ed25519ShippingOracle.from_hex_seed("11" * 32)
        self.assertEqual(
            oracle.vkey_hex,
            "d04ab232742bb4ab3a1368bd4615e4e6d0224ab71a016baf8520a332c9778737",
        )
        policy_id = bytes.fromhex("44" * 28)
        ref_name = bytes.fromhex(
            "000643b07d84d0dc2cad16c2c8a2ca8bd904f9162faae5d137f0506d38492398"
        )
        expires_at = 1_800_000_000_000

        ship = oracle.sign_shipment(
            machine_id="ADOSIA-PRINTER-01",
            nonce=1,
            count=3,
            batch_hash=bytes.fromhex("aa" * 32),
            policy_id=policy_id,
            ref_name=ref_name,
            expires_at=expires_at,
        )
        self.assertEqual(
            ship["signature_hex"],
            "a5f4a240692c8ccd6a336d73d89310bac87d4f499869e2bf9798400fe055082f4e39f001bcd03c3f430f7c28a35a69d4e554bb0f6580cbca4d01c1ab6be61f01",
        )
        self.assertTrue(
            Ed25519ShippingOracle.verify(
                ship["oracle_vkey"], ship["message_hex"], ship["signature_hex"]
            )
        )

        slash = oracle.sign_slash(
            machine_id="ADOSIA-PRINTER-01",
            nonce=1,
            slash_lovelace=50_000_000,
            order_hash=bytes.fromhex("bb" * 32),
            policy_id=policy_id,
            ref_name=ref_name,
            expires_at=expires_at,
        )
        self.assertEqual(
            slash["signature_hex"],
            "cdb33a91733a1b978522e68f3f04cbe9bb0dbc34a8994d12cda1016b5d64ec0bf9a04cb9dce6e006b224ff0103f807f86416d0618450808e385181550f8c7505",
        )
        self.assertTrue(
            Ed25519ShippingOracle.verify(
                slash["oracle_vkey"], slash["message_hex"], slash["signature_hex"]
            )
        )

        roy = oracle.sign_shipment_with_royalty(
            machine_id="ADOSIA-PRINTER-01",
            nonce=1,
            count=1,
            batch_hash=bytes.fromhex("dd" * 32),
            designer_pkh_hex="55" * 28,
            royalty_lovelace=3_000_000,
            oracle_fee_pkh_hex="66" * 28,
            oracle_fee_lovelace=1_000_000,
            treasury_lovelace=100_000,
            min_tx_fee_lovelace=0,
            policy_id=policy_id,
            ref_name=ref_name,
            expires_at=expires_at,
        )
        self.assertEqual(
            roy["signature_hex"],
            "6aa304f55f9b3e04f912821d515862b88657d2989e1ed59069a3efc3a798a6f80274f9c5bae8004e60958d4878ce824cba0baab9a13692192e8d906bd2f11500",
        )
        self.assertEqual(roy["treasury_ada"], 0.1)
        self.assertEqual(roy["min_tx_fee_lovelace"], 0)
        self.assertEqual(len(roy["aiken_redeemer"]["fields"]), 10)
        self.assertTrue(
            Ed25519ShippingOracle.verify(
                roy["oracle_vkey"], roy["message_hex"], roy["signature_hex"]
            )
        )

        # Future-proof 0.20 ADA Adosia + 0.90 ADA Cardano Treasury vector
        roy_future = oracle.sign_shipment_with_royalty(
            machine_id="ADOSIA-PRINTER-01",
            nonce=1,
            count=1,
            batch_hash=bytes.fromhex("dd" * 32),
            designer_pkh_hex="55" * 28,
            royalty_lovelace=2_000_000,
            oracle_fee_pkh_hex="66" * 28,
            oracle_fee_lovelace=200_000,
            treasury_lovelace=900_000,
            min_tx_fee_lovelace=0,
            policy_id=policy_id,
            ref_name=ref_name,
            expires_at=expires_at,
        )
        self.assertEqual(
            roy_future["signature_hex"],
            "674b0baa02ebae8b78bc9b8d3b3901d5d05a293ce18945a91bc627db07053211f52d49878d9e79984935e4e0a9015d96568c247898d02eaa4fbb96ec10018600",
        )

        # Governance toggle: 0 ADA Treasury, redirect into 1.20 ADA L1 tx fee floor (80% SPOs/Stakers)
        roy_boost = oracle.sign_shipment_with_royalty(
            machine_id="ADOSIA-PRINTER-01",
            nonce=1,
            count=1,
            batch_hash=bytes.fromhex("dd" * 32),
            designer_pkh_hex="55" * 28,
            royalty_lovelace=2_000_000,
            oracle_fee_pkh_hex="66" * 28,
            oracle_fee_lovelace=1_000_000,
            treasury_lovelace=0,
            min_tx_fee_lovelace=1_200_000,
            policy_id=policy_id,
            ref_name=ref_name,
            expires_at=expires_at,
        )
        self.assertEqual(
            roy_boost["signature_hex"],
            "db33c4ae69283702aee197100658159cfc43d940aa9d75c8c54a1a5b3f11ee73ccb1260df924c75dd0b8952c94330e335fb98b9350d30b9e8db00d551a0e880b",
        )

        reprint = oracle.sign_reprint_bounty(
            machine_id="ADOSIA-PRINTER-01",
            nonce=1,
            bounty_lovelace=60_000_000,
            treasury_lovelace=40_000_000,
            backup_operator_pkh_hex="aa" * 28,
            order_hash=bytes.fromhex("cc" * 32),
            policy_id=policy_id,
            ref_name=ref_name,
            expires_at=expires_at,
        )
        self.assertEqual(
            reprint["signature_hex"],
            "4c446401f3c6d8063f3903c673a35bdfdb4f00a38bc7cf71a5c334843f2ec25a0251269cb814506641ffc9c85658cd2de51798f867a796b7a4aa46b3ccede207",
        )
        self.assertTrue(
            Ed25519ShippingOracle.verify(
                reprint["oracle_vkey"], reprint["message_hex"], reprint["signature_hex"]
            )
        )

        # Cross-language parity with `printer-bond/validators/test_print_pool.ak`
        tp_claim = oracle.sign_test_print_claim(
            operator_pkh_hex="22" * 28,
            utxo_tx_hash_hex="88" * 32,
            utxo_output_index=0,
            reward_lovelace=5_000_000,
            evidence_sha256_hex="dd" * 32,
            script_hash_hex="33" * 28,
            expires_at=expires_at,
        )
        self.assertEqual(
            tp_claim["signature_hex"],
            "6361045e3d69485bdf24421f4490b3648d8e7d1b9c455a2df01127c0d55b8616cdd760b58edcc4ae57f85c7df271ea2e2c6c6c44378d44ec9ea20d84b173ea04",
        )
        self.assertTrue(
            Ed25519ShippingOracle.verify(
                tp_claim["oracle_vkey"], tp_claim["message_hex"], tp_claim["signature_hex"]
            )
        )


class TestSTLCatalog(unittest.TestCase):
    def test_ascii_cube_volume_and_quote(self) -> None:
        tris, dims, vol_cm3 = parse_stl_bytes(ASCII_CUBE_STL)
        self.assertEqual(tris, 12)
        self.assertEqual(dims, (20.0, 20.0, 20.0))
        self.assertAlmostEqual(vol_cm3, 8.0, places=2)

    def test_sample_models_bootstrap_and_upload(self) -> None:
        with tempfile.TemporaryDirectory() as tmp:
            cat = ModelCatalog(Path(tmp))
            models = cat.list_models()
            self.assertEqual(len(models), 3)
            uploaded = cat.save_uploaded_stl("claude-cube.stl", ASCII_CUBE_STL)
            self.assertEqual(uploaded.triangles, 12)
            self.assertAlmostEqual(uploaded.volume_cm3, 8.0, places=2)
            q = uploaded.quote("PETG", quantity=2)
            self.assertGreater(q["total_usd"], 5.0)


class TestBondCapLogic(unittest.TestCase):
    def test_order_cap_scales_with_reputation_and_penalizes_misses(self) -> None:
        base = compute_order_cap_usd(500 * LOVELACE_PER_ADA, 0.65, 0, 0, "Active")
        verified = compute_order_cap_usd(500 * LOVELACE_PER_ADA, 0.65, 15, 0, "Active")
        probation = compute_order_cap_usd(500 * LOVELACE_PER_ADA, 0.65, 15, 2, "Active")
        inactive = compute_order_cap_usd(500 * LOVELACE_PER_ADA, 0.65, 15, 0, "Cooldown")

        self.assertGreater(verified["max_active_usd"], base["max_active_usd"])
        self.assertLess(probation["max_active_usd"], base["max_active_usd"])
        self.assertEqual(inactive["max_active_usd"], 0.0)


class TestRiverArkHTTPClient(unittest.TestCase):
    def test_ping_create_retry_503_and_cancel_409(self) -> None:
        attempts = {"create": 0}

        class MockRiverArk(BaseHTTPRequestHandler):
            def log_message(self, fmt, *args):
                return

            def _json(self, code, obj, headers=None):
                raw = json.dumps(obj).encode()
                self.send_response(code)
                self.send_header("Content-Type", "application/json")
                self.send_header("Content-Length", str(len(raw)))
                for k, v in (headers or {}).items():
                    self.send_header(k, v)
                self.end_headers()
                self.wfile.write(raw)

            def do_GET(self):
                if self.path == "/api/v1/ping":
                    self._json(
                        200,
                        {
                            "message": "pong",
                            "abilities": ["Create Invoice", "View Invoice", "Cancel Invoice"],
                        },
                    )
                elif self.path == "/api/v1/invoices/ref-1/status":
                    self._json(200, {"data": {"reference": "ref-1", "trade_no": "T-1", "status": "paid"}})
                else:
                    self._json(404, {"message": "not found"})

            def do_POST(self):
                if self.path == "/api/v1/invoices":
                    attempts["create"] += 1
                    if attempts["create"] == 1:
                        self._json(503, {"message": "busy", "retry_after_seconds": 0})
                        return
                    self._json(
                        201,
                        {
                            "data": {
                                "reference": "ref-1",
                                "trade_no": "T-1",
                                "metadata": {
                                    "bolt11_invoice": "lnbc100n1ptest",
                                    "quote_expiration_in_sec": 60,
                                },
                            }
                        },
                    )

            def do_DELETE(self):
                if self.path == "/api/v1/invoices/ref-1":
                    self._json(409, {"message": "already paid"})

        srv = HTTPServer(("127.0.0.1", 0), MockRiverArk)
        port = srv.server_address[1]
        t = threading.Thread(target=srv.serve_forever, daemon=True)
        t.start()
        try:
            client = RiverArkClient("Bearer abcdefghijklmnop", base_url=f"http://127.0.0.1:{port}")
            self.assertEqual(client.token, "abcdefghijklmnop")
            abilities = client.verify_abilities()
            self.assertTrue(abilities["ok"])

            inv = client.create_invoice("ADOSIA-PRINTER-01", "T-1", [{"description": "Part", "amount": 15.0}])
            self.assertEqual(inv["data"]["reference"], "ref-1")
            self.assertEqual(attempts["create"], 2)  # retried once after 503

            st = client.get_invoice_status("ref-1")
            self.assertEqual(st["data"]["status"], "paid")

            with self.assertRaises(RiverArkAPIError) as ctx:
                client.cancel_invoice("ref-1")
            self.assertEqual(ctx.exception.status, 409)
        finally:
            srv.shutdown()
            srv.server_close()


class TestEndToEndSpaceFabServer(unittest.TestCase):
    def setUp(self) -> None:
        self._tmp = tempfile.TemporaryDirectory()
        base = Path(self._tmp.name)
        self.srv = run_server(
            host="127.0.0.1",
            port=0,
            data_dir=base / "data",
            models_dir=base / "models",
            ada_usd=0.65,
        )
        self.port = self.srv.server_address[1]
        self.base_url = f"http://127.0.0.1:{self.port}"
        self.thread = threading.Thread(target=self.srv.serve_forever, daemon=True)
        self.thread.start()

    def tearDown(self) -> None:
        self.srv.shutdown()
        self.srv.server_close()
        self._tmp.cleanup()

    def _req(self, method: str, path: str, body=None, raw_bytes=None, headers=None):
        hdrs = dict(headers or {})
        data = raw_bytes
        if body is not None:
            data = json.dumps(body).encode("utf-8")
            hdrs["Content-Type"] = "application/json"
        req = urlrequest.Request(f"{self.base_url}{path}", data=data, headers=hdrs, method=method)
        try:
            with urlrequest.urlopen(req, timeout=10) as resp:
                return resp.status, json.loads(resp.read().decode("utf-8"))
        except urlerror.HTTPError as exc:
            return exc.code, json.loads(exc.read().decode("utf-8"))

    def test_full_checkout_dispatch_ship_slash_and_cooldown_flow(self) -> None:
        # 1. Upload a Claude-generated STL
        code, uploaded = self._req(
            "POST",
            "/api/models/upload?filename=claude-bracket.stl",
            raw_bytes=ASCII_CUBE_STL,
            headers={"Content-Type": "application/octet-stream"},
        )
        self.assertEqual(code, 201)
        model_id = uploaded["model"]["model_id"]

        # 2. Register a minimum-bonded printer (200 ADA @ $0.65 = $130 bond -> 40% cap = $52 USD)
        code, reg = self._req(
            "POST",
            "/api/printers",
            body={
                "machine_id": "ADOSIA-TEST-09",
                "display_name": "Test Lab Printer",
                "region_code": "US-EAST",
                "bond_ada": 200,
            },
        )
        self.assertEqual(code, 201)
        self.assertAlmostEqual(reg["printer"]["max_active_usd"], 52.0, places=2)

        # 3. Order exceeding available ADA bond cap is rejected
        code, rejected = self._req(
            "POST",
            "/api/orders",
            body={
                "model_id": model_id,
                "material": "ABS",
                "quantity": 100,
                "machine_id": "ADOSIA-TEST-09",
            },
        )
        self.assertEqual(code, 400)
        self.assertIn("exceeds", rejected["error"])

        # 4. Normal USD order creates a riverArk invoice
        code, created = self._req(
            "POST",
            "/api/orders",
            body={
                "model_id": model_id,
                "material": "PLA",
                "quantity": 1,
                "machine_id": "ADOSIA-TEST-09",
                "buyer_name": "Kyle",
                "shipping_zip": "33101",
            },
        )
        self.assertEqual(code, 201)
        order_id = created["order"]["order_id"]
        self.assertTrue(created["payment"]["bolt11"].startswith("lnbc"))
        self.assertIn("cash.app/launch/lightning/", created["payment"]["cash_app_url"])

        # 5. Renew invoice cleanly bumps trade_no to -R1
        code, renewed = self._req("POST", f"/api/orders/{order_id}/renew")
        self.assertEqual(code, 200)
        self.assertTrue(renewed["order"]["trade_no"].endswith("-R1"))

        # 6. Simulate Lightning settlement -> auto-dispatches to simulator queue
        code, paid = self._req("POST", f"/api/orders/{order_id}/simulate-pay")
        self.assertEqual(code, 200)
        self.assertEqual(paid["order"]["payment_status"], "paid")
        self.assertEqual(paid["order"]["fulfillment_status"], "printing")
        self.assertTrue(paid["order"]["print_job_id"].startswith("sim:"))

        # 7. Submit carrier tracking -> signs real Ed25519 Plutus V3 attestation & bumps CIP-68 rep
        code, shipped = self._req(
            "POST",
            f"/api/orders/{order_id}/ship",
            body={"carrier": "USPS", "tracking_number": "9400111899220001234567"},
        )
        self.assertEqual(code, 200)
        self.assertEqual(shipped["printer"]["jobs_completed"], 1)
        att = shipped["attestation"]
        self.assertTrue(
            Ed25519ShippingOracle.verify(att["oracle_vkey"], att["message_hex"], att["signature_hex"])
        )

        # 8. Second order -> simulate missed shipping deadline -> non-custodial Cardano Treasury slash
        code, ord2 = self._req(
            "POST",
            "/api/orders",
            body={"model_id": model_id, "material": "PLA", "quantity": 1, "machine_id": "ADOSIA-TEST-09"},
        )
        oid2 = ord2["order"]["order_id"]
        self._req("POST", f"/api/orders/{oid2}/simulate-pay")
        code, slashed = self._req("POST", f"/api/orders/{oid2}/slash")
        self.assertEqual(code, 200)
        self.assertEqual(slashed["printer"]["jobs_missed"], 1)
        self.assertLess(slashed["printer"]["bond_ada"], 200.0)
        # Bond fell below 200 ADA minimum -> automatically marked Inactive
        self.assertEqual(slashed["printer"]["status"], "Inactive")

        # 9. TopUp reactivates printer, then Cooldown pauses routing
        code, topped = self._req(
            "POST", "/api/printers/ADOSIA-TEST-09/topup", body={"added_ada": 250}
        )
        self.assertEqual(code, 200)
        self.assertEqual(topped["printer"]["status"], "Active")

        code, cooled = self._req("POST", "/api/printers/ADOSIA-TEST-09/cooldown")
        self.assertEqual(code, 200)
        self.assertEqual(cooled["printer"]["status"], "Cooldown")

        # 10. Packing slip and public buyer tracking HTML pages render cleanly
        with urlrequest.urlopen(f"{self.base_url}/api/orders/{order_id}/packing-slip", timeout=5) as resp:
            slip_html = resp.read().decode("utf-8")
            self.assertEqual(resp.status, 200)
            self.assertIn(order_id, slip_html)
            self.assertIn("ADOSIA SPACE FAB", slip_html)
        with urlrequest.urlopen(f"{self.base_url}/track/{order_id}", timeout=5) as resp:
            track_html = resp.read().decode("utf-8")
            self.assertEqual(resp.status, 200)
            self.assertIn("9400111899220001234567", track_html)

        # 11. Operator auth guard when ADOSIA_ADMIN_TOKEN is enabled
        import os
        os.environ["ADOSIA_ADMIN_TOKEN"] = "super-secret-op-token"
        try:
            code, denied = self._req(
                "POST", "/api/printers/ADOSIA-TEST-09/topup", body={"added_ada": 100}
            )
            self.assertEqual(code, 401)
            self.assertTrue(denied.get("auth_required"))

            code, allowed = self._req(
                "POST",
                "/api/printers/ADOSIA-TEST-09/topup",
                body={"added_ada": 100},
                headers={"X-Operator-Token": "super-secret-op-token"},
            )
            self.assertEqual(code, 200)
            self.assertGreaterEqual(allowed["printer"]["bond_ada"], 400.0)
        finally:
            os.environ.pop("ADOSIA_ADMIN_TOKEN", None)


        # 12. Multi-part Doomsday Kit catalog search, kit checkout, multi-part dispatch & QC packing slip
        code, cat = self._req("GET", "/api/catalog?category=Doomsday%20%26%20Off-Grid&type=kit")
        self.assertEqual(code, 200)
        self.assertGreaterEqual(len(cat["kits"]), 3)
        capsule_kit = next(k for k in cat["kits"] if k["kit_id"] == "waterproof-edc-survival-capsule")
        self.assertEqual(capsule_kit["part_count"], 4)
        self.assertGreater(capsule_kit["quote"]["bundle_discount_usd"], 0)

        code, q_whistle = self._req("GET", "/api/catalog?q=whistle")
        self.assertEqual(code, 200)
        self.assertEqual(len(q_whistle["kits"]), 1)
        self.assertEqual(q_whistle["kits"][0]["kit_id"], "field-rescue-signaling-kit")

        # Verify each kit part STL serves cleanly and parses with valid positive volume
        for part in capsule_kit["parts"]:
            with urlrequest.urlopen(f"{self.base_url}{part['stl_url']}", timeout=5) as resp:
                self.assertEqual(resp.status, 200)
                tris, dims, vol = parse_stl_bytes(resp.read())
                self.assertGreater(tris, 10)
                self.assertGreater(vol, 1.0)

        # Place multi-part kit order -> settle -> verify all 4 STL parts dispatch + QC checklist renders
        code, kit_order = self._req(
            "POST",
            "/api/orders",
            body={
                "item_type": "kit",
                "kit_id": "waterproof-edc-survival-capsule",
                "material": "PETG",
                "color": "signal",
                "machine_id": "ADOSIA-PRINTER-02",
                "buyer_name": "Prepper Alex",
                "shipping_zip": "33101",
            },
        )
        self.assertEqual(code, 201)
        k_oid = kit_order["order"]["order_id"]
        self.assertEqual(kit_order["order"]["item_type"], "kit")

        code, k_paid = self._req("POST", f"/api/orders/{k_oid}/simulate-pay")
        self.assertEqual(code, 200)
        self.assertIn("4 parts", k_paid["order"]["print_job_id"])

        with urlrequest.urlopen(f"{self.base_url}/api/orders/{k_oid}/packing-slip", timeout=5) as resp:
            slip = resp.read().decode("utf-8")
            self.assertIn("QC Parts Checklist", slip)
            self.assertIn("Ribbed Capsule Body", slip)
            self.assertIn("MOLLE Belt Holster", slip)

        # 13. Self-healing Reprint Bounty Rescue: Operator A ghosts -> 1.2x ADA bounty to Backup B + 0.8x to Cardano Treasury
        code, rescued = self._req("POST", f"/api/orders/{k_oid}/rescue", body={})
        self.assertEqual(code, 200)
        self.assertEqual(rescued["order"]["rescued_from"], "ADOSIA-PRINTER-02")
        self.assertNotEqual(rescued["order"]["machine_id"], "ADOSIA-PRINTER-02")
        self.assertGreater(rescued["bounty_ada"], 0)
        self.assertGreater(rescued["treasury_ada"], 0)
        self.assertEqual(rescued["attestation"]["kind"], "SlashToReprintBounty")
        self.assertTrue(
            Ed25519ShippingOracle.verify(
                rescued["attestation"]["oracle_vkey"],
                rescued["attestation"]["message_hex"],
                rescued["attestation"]["signature_hex"],
            )
        )
        with urlrequest.urlopen(f"{self.base_url}/track/{k_oid}", timeout=5) as resp:
            t_html = resp.read().decode("utf-8")
            self.assertIn("Protected by Adosia ADA Bond", t_html)

        # 14. Honest escape hatch: Operator self-refunds via Strike (zero ADA bond slash)
        code, ord_ref = self._req(
            "POST",
            "/api/orders",
            body={"model_id": model_id, "material": "PLA", "quantity": 1, "machine_id": "ADOSIA-PRINTER-01"},
        )
        r_oid = ord_ref["order"]["order_id"]
        self._req("POST", f"/api/orders/{r_oid}/simulate-pay")
        code, refunded = self._req(
            "POST",
            f"/api/orders/{r_oid}/self-refund",
            body={"refund_reference": "strike-refund-test-001"},
        )
        self.assertEqual(code, 200)
        self.assertEqual(refunded["order"]["fulfillment_status"], "refunded_by_operator")

        # 15. Faceted Marketplace sort/filter + Multi-Item Procurement Cart BOM checkout
        code, sorted_cat = self._req("GET", "/api/catalog?sort=price_asc&max_hours=4")
        self.assertEqual(code, 200)
        prices = [x["quote"]["item_price_usd"] for x in sorted_cat["items"]]
        self.assertEqual(prices, sorted(prices))
        for x in sorted_cat["items"]:
            self.assertLess(x["quote"]["item_price_usd"], x["quote"]["total_usd"])

        code, cart_ord = self._req(
            "POST",
            "/api/orders",
            body={
                "cart_items": [
                    {
                        "item_type": "kit",
                        "kit_id": "water-filter-gravity-kit",
                        "material": "PETG",
                        "color": "signal",
                        "quantity": 1,
                    },
                    {
                        "item_type": "single",
                        "model_id": model_id,
                        "material": "PLA",
                        "color": "cobalt",
                        "quantity": 2,
                    },
                ],
                "shipping_method": "usps_ground",
                "machine_id": "ADOSIA-PRINTER-02",
                "buyer_name": "Procurement Ops",
                "shipping_zip": "33101",
            },
        )
        self.assertEqual(code, 201)
        c_oid = cart_ord["order"]["order_id"]
        self.assertEqual(cart_ord["order"]["item_type"], "bundle")

        code, c_paid = self._req("POST", f"/api/orders/{c_oid}/simulate-pay")
        self.assertEqual(code, 200)
        # 3 kit STLs + 1 single STL = 4 STL parts dispatched under one invoice
        self.assertIn("4 parts", c_paid["order"]["print_job_id"])

        with urlrequest.urlopen(f"{self.base_url}/api/orders/{c_oid}/packing-slip", timeout=5) as resp:
            slip = resp.read().decode("utf-8")
            self.assertIn("Wide Sediment Funnel", slip)
            self.assertIn("Claude Bracket", slip)


class TestCardanoCBORAndProviderSync(unittest.TestCase):
    def test_printer_datum_cbor_roundtrip_and_multi_provider_sync(self) -> None:
        sample = {
            "operator_pkh": "11" * 28,
            "machine_id": "BAMBU-X1C-PREPROD",
            "region_code": "US-EAST",
            "bond_lovelace": 750_000_000,
            "jobs_completed": 27,
            "jobs_missed": 0,
            "attestation_nonce": 27,
            "last_attestation_hash": "aa" * 32,
            "status": "Active",
        }
        cbor_hex = encode_printer_datum_cbor(sample).hex()
        decoded = decode_printer_datum_cbor(cbor_hex)
        self.assertEqual(decoded["machine_id"], "BAMBU-X1C-PREPROD")
        self.assertEqual(decoded["bond_lovelace"], 750_000_000)
        self.assertEqual(decoded["jobs_completed"], 27)
        self.assertEqual(decoded["status"], "Active")

        # Cooldown variant round-trip
        cool = dict(sample, status="Cooldown", cooldown_unlock_ms=1_750_000_000_000)
        dec_cool = decode_printer_datum_cbor(encode_printer_datum_cbor(cool).hex())
        self.assertEqual(dec_cool["status"], "Cooldown")
        self.assertEqual(dec_cool["cooldown_unlock_ms"], 1_750_000_000_000)

        policy = "7fe515d921cb8966ed0af910bb7e2e8415500ebb8a8c5f498d4c0ecf"
        asset_name = "000643b0" + "cd" * 28
        ref_unit = policy + asset_name

        # 1. Koios format (default decentralized community Cardano API)
        koios_raw = [
            {
                "tx_hash": "99" * 32,
                "tx_index": 0,
                "value": "752000000",
                "inline_datum": {"bytes": cbor_hex},
                "asset_list": [{"policy_id": policy, "asset_name": asset_name, "quantity": "1"}],
            }
        ]
        k_parsed = decode_bond_utxos(_normalize_koios_utxos(koios_raw), policy_id=policy)
        self.assertEqual(len(k_parsed), 1)
        self.assertEqual(k_parsed[0]["machine_id"], "BAMBU-X1C-PREPROD")
        self.assertEqual(k_parsed[0]["cip68_asset_id"], ref_unit)

        # 2. Self-hosted Kupo format (zero third-party API)
        kupo_raw = [
            {
                "transaction_id": "88" * 32,
                "output_index": 1,
                "value": {"coins": 752_000_000, "assets": {f"{policy}.{asset_name}": 1}},
                "_resolved_inline_datum": cbor_hex,
            }
        ]
        u_parsed = decode_bond_utxos(_normalize_kupo_utxos(kupo_raw), policy_id=policy)
        self.assertEqual(len(u_parsed), 1)
        self.assertEqual(u_parsed[0]["utxo_ref"], f"{'88' * 32}#1")

        # 3. Live mock Koios HTTP fetch
        class MockKoios(BaseHTTPRequestHandler):
            def log_message(self, fmt, *args):
                return

            def do_POST(self):
                if self.path == "/address_utxos":
                    length = int(self.headers.get("Content-Length") or 0)
                    _ = self.rfile.read(length)
                    raw = json.dumps(koios_raw).encode("utf-8")
                    self.send_response(200)
                    self.send_header("Content-Type", "application/json")
                    self.send_header("Content-Length", str(len(raw)))
                    self.end_headers()
                    self.wfile.write(raw)

        srv = HTTPServer(("127.0.0.1", 0), MockKoios)
        port = srv.server_address[1]
        t = threading.Thread(target=srv.serve_forever, daemon=True)
        t.start()
        try:
            utxos = fetch_bond_utxos(
                "addr_test1wpl729wey89cjehdptu3pwm796zp25qwhw9gch6f34xqancdjcxf0",
                provider="koios",
                endpoint_url=f"http://127.0.0.1:{port}",
            )
            fetched = decode_bond_utxos(utxos, policy_id=policy)
            self.assertEqual(len(fetched), 1)
            self.assertEqual(fetched[0]["jobs_completed"], 27)
        finally:
            srv.shutdown()
            srv.server_close()

        # BondParams CBOR encodes deterministically for `aiken blueprint apply`
        params_cbor = encode_bond_params_cbor("d0" * 32)
        self.assertTrue(params_cbor.startswith(b"\xd8\x79"))


class TestSlicerShippingAndHardwareBridge(unittest.TestCase):
    def test_slicer_profiles_and_shipping_rates(self) -> None:
        draft = estimate_slice(40.0, material="PLA", layer_height="0.28", infill_pct=15, supports=False)
        fine = estimate_slice(40.0, material="PLA", layer_height="0.12", infill_pct=60, supports=True)
        self.assertGreater(fine["print_hours"], draft["print_hours"])
        self.assertGreater(fine["filament_grams"], draft["filament_grams"])
        self.assertGreater(fine["subtotal_usd"], draft["subtotal_usd"])

        opts = {o["id"]: o for o in quote_shipping_options(fine["filament_grams"])}
        self.assertEqual(opts["local_pickup"]["price_usd"], 0.0)
        self.assertGreater(opts["usps_priority"]["price_usd"], opts["usps_ground"]["price_usd"])
        self.assertIn("tools.usps.com", carrier_tracking_url("USPS", "9400111899220001"))

    def test_bambu_validation_and_octoprint_live_mock(self) -> None:
        bad_bambu = test_printer_connection(driver="bambu", endpoint="", bambu_access_code="")
        self.assertFalse(bad_bambu["ok"])

        uploaded_files = []

        class MockOctoPrint(BaseHTTPRequestHandler):
            def log_message(self, fmt, *args):
                return

            def do_GET(self):
                if self.headers.get("X-Api-Key") != "OCTO-SECRET":
                    self.send_response(403)
                    self.end_headers()
                    return
                if self.path == "/api/version":
                    body = json.dumps({"server": "1.10.2"}).encode()
                elif self.path == "/api/printer":
                    body = json.dumps(
                        {
                            "state": {"text": "Operational"},
                            "temperature": {"tool0": {"actual": 210.5}, "bed": {"actual": 60.0}},
                        }
                    ).encode()
                else:
                    self.send_response(404)
                    self.end_headers()
                    return
                self.send_response(200)
                self.send_header("Content-Type", "application/json")
                self.send_header("Content-Length", str(len(body)))
                self.end_headers()
                self.wfile.write(body)

            def do_POST(self):
                if self.path == "/api/files/local" and self.headers.get("X-Api-Key") == "OCTO-SECRET":
                    length = int(self.headers.get("Content-Length") or 0)
                    uploaded_files.append(self.rfile.read(length))
                    body = json.dumps({"done": True}).encode()
                    self.send_response(201)
                    self.send_header("Content-Type", "application/json")
                    self.send_header("Content-Length", str(len(body)))
                    self.end_headers()
                    self.wfile.write(body)

        srv = HTTPServer(("127.0.0.1", 0), MockOctoPrint)
        port = srv.server_address[1]
        t = threading.Thread(target=srv.serve_forever, daemon=True)
        t.start()
        try:
            probe = test_printer_connection(
                driver="octoprint",
                endpoint=f"http://127.0.0.1:{port}",
                api_key="OCTO-SECRET",
            )
            self.assertTrue(probe["ok"])
            self.assertEqual(probe["state"], "Operational")
            self.assertEqual(probe["temps"]["nozzle_c"], 210.5)

            with tempfile.TemporaryDirectory() as tmp:
                gcode = Path(tmp) / "part.gcode"
                gcode.write_text("G28\nG1 X10 Y10\n", encoding="utf-8")
                res = dispatch_print_job(
                    order={"order_id": "ADO-OCTO1", "machine_id": "OCTO-01", "model_id": "part", "material": "PLA", "quantity": 1},
                    artifact_path=gcode,
                    driver="octoprint",
                    endpoint=f"http://127.0.0.1:{port}",
                    api_key="OCTO-SECRET",
                )
                self.assertTrue(res["auto_started"])
                self.assertEqual(len(uploaded_files), 1)
                self.assertIn(b"ADO-OCTO1_part.gcode", uploaded_files[0])
        finally:
            srv.shutdown()
            srv.server_close()


class TestDesignerDualRailAndRoyaltyEngine(unittest.TestCase):
    """End-to-end verification of Designer Studio, Combined Cart Shipping, Visa/Card Rail, and Cardano Royalties."""

    def setUp(self) -> None:
        self._tmp = tempfile.TemporaryDirectory()
        root = Path(self._tmp.name)
        self.server = run_server(
            host="127.0.0.1",
            port=0,
            data_dir=root / "data",
            models_dir=root / "models",
        )
        self.port = self.server.server_address[1]
        self.thread = threading.Thread(target=self.server.serve_forever, daemon=True)
        self.thread.start()

    def tearDown(self) -> None:
        self.server.shutdown()
        self.server.server_close()
        self._tmp.cleanup()

    def _req(self, method: str, path: str, body=None, headers=None):
        data = None
        hdrs = dict(headers or {})
        if isinstance(body, (dict, list)):
            data = json.dumps(body).encode("utf-8")
            hdrs.setdefault("Content-Type", "application/json")
        elif isinstance(body, (bytes, bytearray)):
            data = bytes(body)
        req = urlrequest.Request(f"http://127.0.0.1:{self.port}{path}", data=data, headers=hdrs, method=method)
        try:
            with urlrequest.urlopen(req, timeout=10) as resp:
                return resp.status, json.loads(resp.read().decode("utf-8"))
        except urlerror.HTTPError as exc:
            return exc.code, json.loads(exc.read().decode("utf-8"))

    def test_designer_preflight_publish_combined_cart_visa_and_cardano_royalty(self) -> None:
        import base64

        # 1. Designer Studio watertight pre-flight check
        code, pf = self._req(
            "POST",
            "/api/designer/preflight?filename=cube.stl",
            body=ASCII_CUBE_STL,
            headers={"Content-Type": "application/octet-stream"},
        )
        self.assertEqual(code, 200)
        self.assertTrue(pf["watertight"])
        self.assertTrue(pf["fits_bed"])
        self.assertEqual(pf["open_edges"], 0)

        # 2. Upload custom raster PNG corner badge icon & publish multi-part kit with 4.0 ADA royalty
        png_icon = (
            b"\x89PNG\r\n\x1a\n\x00\x00\x00\rIHDR\x00\x00\x00\x01\x00\x00\x00\x01"
            b"\x08\x02\x00\x00\x00\x90wS\xde\x00\x00\x00\x0cIDATx\x9cc\xf8\xcf\xc0\x00\x00\x03\x01\x01\x00\x18\xdd\x8d\xb0"
            b"\x00\x00\x00\x00IEND\xaeB`\x82"
        )
        code, icon_res = self._req(
            "POST",
            "/api/icons/upload?filename=wolf-badge.png",
            body=png_icon,
            headers={"Content-Type": "application/octet-stream"},
        )
        self.assertEqual(code, 201)
        self.assertTrue(icon_res["icon_url"].startswith("/api/icons/"))
        with urlrequest.urlopen(f"http://127.0.0.1:{self.port}{icon_res['icon_url']}", timeout=5) as iresp:
            self.assertEqual(iresp.status, 200)
            self.assertEqual(iresp.headers.get("X-Content-Type-Options"), "nosniff")
            self.assertIn("sandbox", iresp.headers.get("Content-Security-Policy") or "")
            self.assertTrue(iresp.read().startswith(b"\x89PNG\r\n\x1a\n"))

        b64_cube = base64.b64encode(ASCII_CUBE_STL).decode("ascii")
        code, pub = self._req(
            "POST",
            "/api/designer/publish",
            body={
                "publish_type": "kit",
                "name": "Solar Relay Box Kit",
                "category": "Doomsday & Off-Grid",
                "tagline": "Weatherproof solar relay enclosure",
                "recommended_material": "PETG",
                "designer_handle": "@adosiawolf",
                "designer_address": "addr1q9designerwolfpayoutaddress00000000000000000000000000",
                "designer_icon_url": icon_res["icon_url"],
                "royalty_ada": 4.0,
                "parts": [
                    {"name": "Enclosure Body", "filename": "body.stl", "quantity": 1, "stl_base64": b64_cube},
                    {"name": "Gasket Lid", "filename": "lid.stl", "quantity": 1, "stl_base64": b64_cube},
                ],
            },
        )
        self.assertEqual(code, 201)
        self.assertEqual(pub["item"]["item_type"], "kit")
        self.assertEqual(pub["item"]["royalty_ada"], 4.0)
        self.assertEqual(pub["item"]["designer_icon_url"], icon_res["icon_url"])
        kit_id = pub["item"]["kit_id"]

        # 3. Paginated catalog lookup returns metadata & pagination counters
        code, cat = self._req("GET", "/api/catalog?page=1&page_size=2")
        self.assertEqual(code, 200)
        self.assertEqual(len(cat["items"]), 2)
        self.assertGreaterEqual(cat["total_pages"], 2)
        self.assertGreaterEqual(cat["catalog_kits_count"], 5)

        # 4. Combined shipping cart quote shows savings & dual-rail Bitcoin/riverArk (-2% off) vs Card (+2%) pricing
        code, cq = self._req(
            "POST",
            "/api/cart/quote",
            body={
                "cart_items": [
                    {"item_type": "kit", "kit_id": kit_id, "material": "PETG", "quantity": 1},
                    {"item_type": "kit", "kit_id": "waterproof-edc-survival-capsule", "material": "PETG", "quantity": 1},
                ],
                "shipping_method": "usps_ground",
            },
        )
        self.assertEqual(code, 200)
        self.assertGreater(cq["combined_shipping"]["combined_savings_usd"], 0.0)
        self.assertGreater(cq["dual_rail"]["card_total_usd"], cq["dual_rail"]["base_usd"])
        self.assertLess(cq["dual_rail"]["riverark_total_usd"], cq["dual_rail"]["base_usd"])
        self.assertGreater(cq["dual_rail"]["riverark_discount_usd"], 0.0)
        # RiverArk Official kit in cart gets its Creator License Fee waived when paying via Bitcoin/riverArk!
        self.assertGreater(cq["dual_rail"]["ra_creator_fee_waiver_usd"], 0.0)
        self.assertAlmostEqual(
            cq["dual_rail"]["riverark_savings_usd"],
            round(cq["dual_rail"]["card_total_usd"] - cq["dual_rail"]["riverark_total_usd"], 2),
            places=2,
        )

        # 5. Create order for the designer's kit and pay via Visa / Apple Pay rail
        code, created = self._req(
            "POST",
            "/api/orders",
            body={
                "item_type": "kit",
                "kit_id": kit_id,
                "material": "PETG",
                "machine_id": "ADOSIA-PRINTER-01",
                "buyer_name": "Mainstream Visa Buyer",
                "shipping_zip": "33101",
            },
        )
        self.assertEqual(code, 201)
        self.assertTrue(created["payment"]["card_enabled"])
        oid = created["order"]["order_id"]

        code, paid = self._req("POST", f"/api/orders/{oid}/pay-card", body={"card_method": "apple_pay"})
        self.assertEqual(code, 200)
        self.assertEqual(paid["order"]["payment_status"], "paid")
        self.assertEqual(paid["order"]["payment_rail"], "stripe_card")
        self.assertTrue(paid["order"]["stripe_payment_intent_id"].startswith("pi_sandbox_"))

        # 6. Top up Operator's separate Royalty & Gas Wallet (Wallet B)
        code, rtop = self._req("POST", "/api/printers/ADOSIA-PRINTER-01/royalty-topup", body={"added_ada": 50})
        self.assertEqual(code, 200)
        bal_before = rtop["printer"]["royalty_wallet_ada"]
        self.assertGreaterEqual(bal_before, 175.0)

        # 7. Ship order -> triggers atomic RecordShipmentWithRoyalty Plutus V3 proof + deducts from Wallet B
        code, shipped = self._req(
            "POST",
            f"/api/orders/{oid}/ship",
            body={"carrier": "USPS", "tracking_number": "940011189922999999"},
        )
        self.assertEqual(code, 200)
        self.assertEqual(shipped["attestation"]["kind"], "RecordShipmentWithRoyalty")
        self.assertEqual(shipped["attestation"]["royalty_ada"], 4.0)
        self.assertEqual(shipped["attestation"]["tx_metadata_6810"]["rail"], "stripe_card")
        self.assertLess(shipped["printer"]["royalty_wallet_ada"], bal_before)

        # 8. Designer Earnings ledger reflects settled Cardano ADA royalty
        code, earn = self._req("GET", "/api/designer/earnings")
        self.assertEqual(code, 200)
        self.assertEqual(earn["total_royalties_ada"], 4.0)
        self.assertGreaterEqual(earn["total_cardano_txs"], 1)

        # 9. Verification Tiers: CAD_CHECKED -> Operator Bench Test -> PRINT_TESTED (+5 ADA First-Print Bounty) -> 3 Buyer Reviews -> VERIFIED
        dkey = f"kit:{kit_id}"
        code, v0 = self._req("GET", f"/api/designs/reviews?design_key={dkey}")
        self.assertEqual(code, 200)
        self.assertEqual(v0["verification"]["tier"], "CAD_CHECKED")

        code, op_rev = self._req(
            "POST",
            "/api/designs/reviews",
            body={
                "design_key": dkey,
                "reviewer_role": "operator",
                "reviewer_name": "ADOSIA-PRINTER-01",
                "print_score": 5,
                "fit_score": 5,
                "worked": True,
                "material_used": "PETG",
                "notes": "Clean print, lid threads fit smoothly.",
            },
        )
        self.assertEqual(code, 201)
        self.assertEqual(op_rev["verification"]["tier"], "PRINT_TESTED")
        self.assertEqual(op_rev["first_print_bounty_awarded_ada"], 5.0)

        for i in range(3):
            code, b_rev = self._req(
                "POST",
                "/api/designs/reviews",
                body={
                    "design_key": dkey,
                    "order_id": oid,
                    "reviewer_role": "buyer",
                    "reviewer_name": f"Buyer {i + 1}",
                    "print_score": 5,
                    "fit_score": 5,
                    "worked": True,
                    "notes": "Worked great in the field.",
                },
            )
            self.assertEqual(code, 201)
        self.assertEqual(b_rev["verification"]["tier"], "VERIFIED")

        # 10. eBay-grade 4x6 Shipping Label + Carrier Delivered INR Seller Protection
        with urlrequest.urlopen(f"http://127.0.0.1:{self.port}/api/orders/{oid}/shipping-label", timeout=10) as resp:
            lbl_html = resp.read().decode("utf-8")
            self.assertIn("Print 4x6 Thermal Label", lbl_html)
            self.assertIn("940011189922999999", lbl_html)

        code, deliv = self._req("POST", f"/api/orders/{oid}/carrier-status", body={"carrier_status": "delivered"})
        self.assertEqual(code, 200)
        self.assertTrue(deliv["seller_protected"])

        code, inr = self._req("POST", f"/api/orders/{oid}/dispute", body={"kind": "not_received", "reason": "Did not see package"})
        self.assertEqual(code, 200)
        self.assertTrue(inr["auto_resolved"])
        self.assertFalse(inr["bond_slashed"])

        # 11. Defective Part Claim -> 48h Cure -> Confirm CAD Defect (Bond-Safe Quarantine + 0%-Fee v2 Reprint) -> Clear to v2
        code, def_open = self._req(
            "POST",
            f"/api/orders/{oid}/dispute",
            body={"kind": "design_defect", "reason": "Latch clearance tight", "evidence": "photo://latch.jpg"},
        )
        self.assertEqual(code, 200)
        self.assertFalse(def_open["auto_resolved"])
        self.assertEqual(def_open["order"]["dispute_status"], "open_48h_cure")

        code, resolved = self._req(
            "POST",
            f"/api/orders/{oid}/dispute/resolve",
            body={"action": "quarantine_cad", "note": "Confirmed latch needs +0.25mm clearance"},
        )
        self.assertEqual(code, 200)
        self.assertEqual(resolved["verification"]["tier"], "QUARANTINED")
        self.assertFalse(resolved["bond_slashed"])
        self.assertEqual(resolved["fiat_refund_fee_lost_usd"], 0.0)

        # Quarantined design blocks new orders cleanly
        code, blocked = self._req(
            "POST",
            "/api/orders",
            body={"item_type": "kit", "kit_id": kit_id, "material": "PETG", "machine_id": "ADOSIA-PRINTER-01"},
        )
        self.assertEqual(code, 400)
        self.assertIn("quarantined", blocked["error"].lower())

        # Clearing quarantine bumps to v2 and re-enables ordering
        code, cleared = self._req("POST", "/api/designs/clear-quarantine", body={"design_key": dkey})
        self.assertEqual(code, 200)
        self.assertEqual(cleared["verification"]["revision_version"], 2)
        self.assertFalse(cleared["verification"]["quarantined"])

        # Closed-loop 0%-fee Same-Operator Kit Swap
        code, swap = self._req("POST", f"/api/orders/{oid}/kit-swap")
        self.assertEqual(code, 200)
        self.assertTrue(swap["swap_credit_code"].startswith("SWAP-"))
        self.assertEqual(swap["fiat_refund_fee_lost_usd"], 0.0)

        # 12. ASA Material Support + Printer Material Capability Routing & Auto-Match
        # ADOSIA-PRINTER-02 (Prusa MK4S) defaults to PLA/PETG/TPU, so explicit ASA fails with 400
        code, asa_blocked = self._req(
            "POST",
            "/api/orders",
            body={"item_type": "kit", "kit_id": kit_id, "material": "ASA", "machine_id": "ADOSIA-PRINTER-02"},
        )
        self.assertEqual(code, 400)
        self.assertIn("ASA", asa_blocked["error"])

        # Auto-Match (machine_id="auto") automatically routes ASA to the enclosed ASA-capable node (ADOSIA-PRINTER-01)
        code, asa_auto = self._req(
            "POST",
            "/api/orders",
            body={"item_type": "kit", "kit_id": kit_id, "material": "ASA", "machine_id": "auto"},
        )
        self.assertEqual(code, 201)
        self.assertEqual(asa_auto["order"]["machine_id"], "ADOSIA-PRINTER-01")
        self.assertEqual(asa_auto["order"]["material"], "ASA")

        # Operator updates ADOSIA-PRINTER-02 supported materials to include ASA -> now eligible for ASA jobs!
        code, mat_upd = self._req(
            "POST",
            "/api/printers/ADOSIA-PRINTER-02/materials",
            body={"supported_materials": ["PLA", "PETG", "ASA", "TPU"]},
        )
        self.assertEqual(code, 200)
        self.assertIn("ASA", mat_upd["printer"]["supported_materials"])

        code, asa_ok = self._req(
            "POST",
            "/api/orders",
            body={"item_type": "kit", "kit_id": kit_id, "material": "ASA", "machine_id": "ADOSIA-PRINTER-02"},
        )
        self.assertEqual(code, 201)
        self.assertEqual(asa_ok["order"]["machine_id"], "ADOSIA-PRINTER-02")

        # 13. European Regional Routing (EU buyer routes automatically to Berlin EU-CENTRAL node!)
        code, eu_ord = self._req(
            "POST",
            "/api/orders",
            body={
                "item_type": "kit",
                "kit_id": kit_id,
                "material": "ASA",
                "machine_id": "auto",
                "buyer_region": "EU",
            },
        )
        self.assertEqual(code, 201)
        self.assertEqual(eu_ord["order"]["machine_id"], "ADOSIA-EU-01")
        self.assertEqual(eu_ord["order"]["buyer_region"], "EU")

        # 14. Cardano 16 KB Tx Chunking & >= 1.2 ADA Min-UTxO Edge Case (100 items across 55 unique designers)
        from spacefab.server import MAX_ROYALTY_OUTPUTS_PER_TX, MIN_ROYALTY_UTXO_ADA, build_cardano_royalty_plan

        hundred_lines = []
        for i in range(100):
            d_idx = i % 55
            hundred_lines.append(
                {
                    "designer_pkh": f"{d_idx:056x}",
                    "designer_handle": f"@designer_{d_idx}",
                    "designer_address": f"addr1qdesigner{d_idx:040d}",
                    "royalty_ada": 0.50 if d_idx < 10 else 1.50,
                    "units": 1,
                }
            )
        plan = build_cardano_royalty_plan(hundred_lines)
        self.assertEqual(plan["unique_designers"], 55)
        self.assertEqual(plan["tx_chunk_count"], 3)
        for sp in plan["splits"]:
            self.assertGreaterEqual(sp["royalty_ada"], MIN_ROYALTY_UTXO_ADA)
        for ch in plan["chunks"]:
            self.assertLessEqual(ch["output_count"], MAX_ROYALTY_OUTPUTS_PER_TX)
            self.assertTrue(ch["within_16kb_limit"])
        self.assertTrue(plan["chunks"][0]["includes_bond_cip68_update"])
        self.assertFalse(plan["chunks"][1]["includes_bond_cip68_update"])

        # 15. Manual / Any-Slicer STL Bundle ZIP Download (Anycubic Slicer Next / OrcaSlicer / PrusaSlicer)
        import io
        import zipfile

        with urlrequest.urlopen(f"http://127.0.0.1:{self.port}/api/orders/{oid}/stl-bundle", timeout=10) as zresp:
            self.assertEqual(zresp.status, 200)
            zbytes = zresp.read()
        with zipfile.ZipFile(io.BytesIO(zbytes), "r") as zf:
            names = zf.namelist()
            self.assertIn("PRINT_JOB_README.txt", names)
            self.assertTrue(any(n.endswith(".stl") for n in names))
            readme_txt = zf.read("PRINT_JOB_README.txt").decode("utf-8")
            self.assertIn(oid, readme_txt)

        # 16. Anycubic LAN Mode & PrusaLink Hardware Driver Probes + Dispatch
        from http.server import ThreadingHTTPServer
        from spacefab.printer_bridge import dispatch_print_job, test_printer_connection

        class MockAnycubicAndPrusaHandler(BaseHTTPRequestHandler):
            def log_message(self, fmt, *args):
                pass

            def do_GET(self):
                if self.path == "/api/info":
                    body = json.dumps({"model": "Anycubic Kobra S1", "status": "idle"}).encode("utf-8")
                elif self.path == "/api/v1/info":
                    body = json.dumps({"name": "Prusa MK4S", "serial": "SN-PRUSA-01"}).encode("utf-8")
                elif self.path == "/api/v1/status":
                    body = json.dumps({"printer": {"state": "IDLE", "temp_nozzle": 24.5, "temp_bed": 23.0}}).encode("utf-8")
                else:
                    body = b"{}"
                self.send_response(200)
                self.send_header("Content-Type", "application/json")
                self.send_header("Content-Length", str(len(body)))
                self.end_headers()
                self.wfile.write(body)

            def do_POST(self):
                length = int(self.headers.get("Content-Length") or 0)
                _ = self.rfile.read(length)
                body = json.dumps({"ok": True}).encode("utf-8")
                self.send_response(200)
                self.send_header("Content-Type", "application/json")
                self.send_header("Content-Length", str(len(body)))
                self.end_headers()
                self.wfile.write(body)

            def do_PUT(self):
                length = int(self.headers.get("Content-Length") or 0)
                _ = self.rfile.read(length)
                body = json.dumps({"ok": True}).encode("utf-8")
                self.send_response(201)
                self.send_header("Content-Type", "application/json")
                self.send_header("Content-Length", str(len(body)))
                self.end_headers()
                self.wfile.write(body)

        mock_srv = ThreadingHTTPServer(("127.0.0.1", 0), MockAnycubicAndPrusaHandler)
        mock_port = mock_srv.server_address[1]
        threading.Thread(target=mock_srv.serve_forever, daemon=True).start()
        try:
            mock_url = f"http://127.0.0.1:{mock_port}"
            ac_probe = test_printer_connection(driver="anycubic_lan", endpoint=mock_url, bambu_serial="AC-S1-001")
            self.assertTrue(ac_probe["ok"])
            self.assertIn("Kobra S1", ac_probe["details"])

            pl_probe = test_printer_connection(driver="prusalink", endpoint=mock_url, api_key="prusa-key-1")
            self.assertTrue(pl_probe["ok"])
            self.assertIn("Prusa MK4S", pl_probe["details"])

            with tempfile.TemporaryDirectory() as gdir:
                tmp_gcode = Path(gdir) / "test_part.gcode"
                tmp_gcode.write_text("G28\nG1 X10 Y10\n", encoding="utf-8")
                ac_job = dispatch_print_job(
                    order={"order_id": "ADO-AC1", "machine_id": "AC-01", "model_id": "part", "material": "PETG", "quantity": 1},
                    artifact_path=tmp_gcode,
                    driver="anycubic_lan",
                    endpoint=mock_url,
                    bambu_serial="AC-S1-001",
                )
                self.assertTrue(ac_job["print_job_id"].startswith("anycubic:"))
                self.assertTrue(ac_job["auto_started"])

                pl_job = dispatch_print_job(
                    order={"order_id": "ADO-PL1", "machine_id": "PL-01", "model_id": "part", "material": "PETG", "quantity": 1},
                    artifact_path=tmp_gcode,
                    driver="prusalink",
                    endpoint=mock_url,
                    api_key="prusa-key-1",
                )
                self.assertTrue(pl_job["print_job_id"].startswith("prusalink:"))
                self.assertTrue(pl_job["auto_started"])
        finally:
            mock_srv.shutdown()
            mock_srv.server_close()


class TestUnifiedAuthAndMultiTenantIsolation(unittest.TestCase):
    """Verify Google/Email magic-link sessions, CIP-30 wallet binding, buyer order history, and multi-tenant isolation."""

    def setUp(self) -> None:
        self._tmp = tempfile.TemporaryDirectory()
        root = Path(self._tmp.name)
        self.server = run_server(
            host="127.0.0.1",
            port=0,
            data_dir=root / "data",
            models_dir=root / "models",
        )
        self.port = self.server.server_address[1]
        self.thread = threading.Thread(target=self.server.serve_forever, daemon=True)
        self.thread.start()

    def tearDown(self) -> None:
        self.server.shutdown()
        self.server.server_close()
        self._tmp.cleanup()

    def _req(self, method: str, path: str, body=None, cookie: str = "", headers=None):
        data = None
        hdrs = dict(headers or {})
        if cookie:
            hdrs["Cookie"] = cookie
        if isinstance(body, (dict, list)):
            data = json.dumps(body).encode("utf-8")
            hdrs.setdefault("Content-Type", "application/json")
        req = urlrequest.Request(f"http://127.0.0.1:{self.port}{path}", data=data, headers=hdrs, method=method)
        try:
            with urlrequest.urlopen(req, timeout=10) as resp:
                sc = resp.headers.get("Set-Cookie") or ""
                return resp.status, json.loads(resp.read().decode("utf-8")), sc
        except urlerror.HTTPError as exc:
            sc = exc.headers.get("Set-Cookie") or ""
            return exc.code, json.loads(exc.read().decode("utf-8")), sc

    @staticmethod
    def _cookie_pair(set_cookie_hdr: str) -> str:
        return (set_cookie_hdr or "").split(";", 1)[0].strip()

    def test_magic_link_single_use_buyer_orders_and_operator_isolation(self) -> None:
        # 1. Anonymous session check
        code, me0, _ = self._req("GET", "/api/auth/me")
        self.assertEqual(code, 200)
        self.assertFalse(me0["authenticated"])

        # 2. Operator A signs in via Passwordless Email Magic Link (intended_role=operator)
        code, ml, _ = self._req(
            "POST",
            "/api/auth/magic-link",
            body={"email": "op_alpha@adosia.io", "display_name": "Alpha Print Lab", "intended_role": "operator"},
        )
        self.assertEqual(code, 200)
        self.assertTrue(ml["dev_verify_url"])
        verify_path = ml["dev_verify_url"].split(f"127.0.0.1:{self.port}", 1)[1] + "&json=1"

        code, v1, sc_alpha = self._req("GET", verify_path)
        self.assertEqual(code, 200)
        self.assertTrue(v1["authenticated"])
        self.assertIn("operator", v1["user"]["roles"])
        self.assertIn("HttpOnly", sc_alpha)
        cookie_alpha = self._cookie_pair(sc_alpha)

        # Single-use check: replaying same magic link fails with 400
        code, replay, _ = self._req("GET", verify_path)
        self.assertEqual(code, 400)
        self.assertIn("used", replay["error"].lower())

        # Session cookie authenticates GET /api/auth/me
        code, me_alpha, _ = self._req("GET", "/api/auth/me", cookie=cookie_alpha)
        self.assertEqual(code, 200)
        self.assertTrue(me_alpha["authenticated"])
        self.assertEqual(me_alpha["user"]["email"], "op_alpha@adosia.io")

        # 3. Operator A links CIP-30 Cardano wallet via signed challenge
        code, ch, _ = self._req("POST", "/api/auth/wallet-challenge", cookie=cookie_alpha)
        self.assertEqual(code, 200)
        self.assertTrue(ch["challenge_token"])

        code, wl, _ = self._req(
            "POST",
            "/api/auth/wallet-link",
            cookie=cookie_alpha,
            body={
                "cardano_address": "addr1q9alphaoperatorpayout0000000000000000000000000000000",
                "challenge_token": ch["challenge_token"],
                "default_designer_handle": "@alphalab",
            },
        )
        self.assertEqual(code, 200)
        self.assertEqual(wl["user"]["default_designer_handle"], "@alphalab")
        self.assertTrue(wl["user"]["operator_pkh"])

        # 4. Operator A registers a dedicated printer node (auto-owned by Operator A)
        code, reg_a, _ = self._req(
            "POST",
            "/api/printers",
            cookie=cookie_alpha,
            body={
                "machine_id": "OP-ALPHA-X1C",
                "display_name": "Alpha Private X1C",
                "region_code": "US-EAST",
                "bond_ada": 600,
                "supported_materials": ["PLA", "PETG", "ABS", "ASA"],
            },
        )
        self.assertEqual(code, 201)
        self.assertEqual(reg_a["printer"]["owner_user_id"], me_alpha["user"]["user_id"])

        # 5. Operator B signs in via Dev Google -> cannot mutate Operator A's private printer (403)!
        code, gb, sc_beta = self._req(
            "POST",
            "/api/auth/dev-google",
            body={"email": "op_beta@gmail.com", "display_name": "Beta Maker", "intended_role": "operator"},
        )
        self.assertEqual(code, 200)
        cookie_beta = self._cookie_pair(sc_beta)

        code, blocked_mats, _ = self._req(
            "POST",
            "/api/printers/OP-ALPHA-X1C/materials",
            cookie=cookie_beta,
            body={"supported_materials": ["PLA"]},
        )
        self.assertEqual(code, 403)
        self.assertIn("another operator", blocked_mats["error"].lower())

        code, blocked_topup, _ = self._req(
            "POST",
            "/api/printers/OP-ALPHA-X1C/topup",
            cookie=cookie_beta,
            body={"added_ada": 50},
        )
        self.assertEqual(code, 403)

        # Anonymous caller also blocked (401) from mutating Operator A's owned printer
        code, anon_blocked, _ = self._req(
            "POST",
            "/api/printers/OP-ALPHA-X1C/materials",
            body={"supported_materials": ["PLA"]},
        )
        self.assertEqual(code, 401)

        # Multi-tenant scope=mine hides OP-ALPHA-X1C from Operator B, shows it to Operator A
        code, beta_fleet, _ = self._req("GET", "/api/printers?scope=mine", cookie=cookie_beta)
        self.assertEqual(code, 200)
        self.assertNotIn("OP-ALPHA-X1C", [p["machine_id"] for p in beta_fleet["printers"]])

        code, alpha_fleet, _ = self._req("GET", "/api/printers?scope=mine", cookie=cookie_alpha)
        self.assertEqual(code, 200)
        self.assertIn("OP-ALPHA-X1C", [p["machine_id"] for p in alpha_fleet["printers"]])

        # Operator A succeeds mutating their own printer (200)
        code, ok_mats, _ = self._req(
            "POST",
            "/api/printers/OP-ALPHA-X1C/materials",
            cookie=cookie_alpha,
            body={"supported_materials": ["PLA", "PETG", "ASA", "TPU"]},
        )
        self.assertEqual(code, 200)
        self.assertIn("TPU", ok_mats["printer"]["supported_materials"])

        # 6. Signed-in Buyer places order -> GET /api/my-orders returns it; buyer without operator role gets 403 on operator endpoints
        code, buyer_login, sc_buyer = self._req(
            "POST",
            "/api/auth/dev-google",
            body={"email": "shopper@gmail.com", "display_name": "Jane Buyer", "intended_role": "buyer"},
        )
        self.assertEqual(code, 200)
        cookie_buyer = self._cookie_pair(sc_buyer)

        code, role_denied, _ = self._req(
            "POST",
            "/api/printers/ADOSIA-PRINTER-01/topup",
            cookie=cookie_buyer,
            body={"added_ada": 10},
        )
        self.assertEqual(code, 403)
        self.assertEqual(role_denied.get("role_required"), "operator")

        code, buyer_order, _ = self._req(
            "POST",
            "/api/orders",
            cookie=cookie_buyer,
            body={
                "item_type": "kit",
                "kit_id": "waterproof-edc-survival-capsule",
                "material": "PETG",
                "machine_id": "OP-ALPHA-X1C",
                "shipping_zip": "10001",
            },
        )
        self.assertEqual(code, 201)
        self.assertEqual(buyer_order["order"]["buyer_name"], "Jane Buyer")

        code, my_ords, _ = self._req("GET", "/api/my-orders", cookie=cookie_buyer)
        self.assertEqual(code, 200)
        self.assertEqual(len(my_ords["orders"]), 1)
        self.assertEqual(my_ords["orders"][0]["order_id"], buyer_order["order"]["order_id"])

        # Role upgrade via POST /api/auth/enable-role
        code, upgraded, _ = self._req(
            "POST",
            "/api/auth/enable-role",
            cookie=cookie_buyer,
            body={"role": "designer"},
        )
        self.assertEqual(code, 200)
        self.assertIn("designer", upgraded["user"]["roles"])

        # Logout clears cookie
        code, out, sc_clear = self._req("POST", "/api/auth/logout", cookie=cookie_buyer)
        self.assertEqual(code, 200)
        self.assertIn("Max-Age=0", sc_clear)


class TestCompetitiveBiddingAndUberJobPool(unittest.TestCase):
    """Verify Price + Delivery Time sorting, elevated bond-slash risk on cheap/fast bids, and Uber-style Open Job Pool."""

    def setUp(self) -> None:
        self._tmp = tempfile.TemporaryDirectory()
        root = Path(self._tmp.name)
        self.server = run_server(
            host="127.0.0.1",
            port=0,
            data_dir=root / "data",
            models_dir=root / "models",
        )
        self.port = self.server.server_address[1]
        self.thread = threading.Thread(target=self.server.serve_forever, daemon=True)
        self.thread.start()

    def tearDown(self) -> None:
        self.server.shutdown()
        self.server.server_close()
        self._tmp.cleanup()

    def _req(self, method: str, path: str, body=None):
        data = None
        hdrs = {}
        if isinstance(body, (dict, list)):
            data = json.dumps(body).encode("utf-8")
            hdrs["Content-Type"] = "application/json"
        req = urlrequest.Request(f"http://127.0.0.1:{self.port}{path}", data=data, headers=hdrs, method=method)
        try:
            with urlrequest.urlopen(req, timeout=10) as resp:
                return resp.status, json.loads(resp.read().decode("utf-8"))
        except urlerror.HTTPError as exc:
            return exc.code, json.loads(exc.read().decode("utf-8"))

    def test_price_delivery_ranking_elevated_bond_slash_and_uber_pool(self) -> None:
        # 1. Register an aggressive cheap+fast node (0.75x rate, 24h SLA -> 3.25x bond slash risk!)
        code, cheap_node = self._req(
            "POST",
            "/api/printers",
            body={
                "machine_id": "CHEAP-FAST-01",
                "display_name": "Tampa Speed Farm",
                "region_code": "US-EAST",
                "postal_code": "33602",
                "bond_ada": 1500,
                "price_multiplier": 0.75,
                "turnaround_hours": 24,
                "supported_materials": ["PLA", "PETG", "ABS", "ASA", "TPU"],
            },
        )
        self.assertEqual(code, 201)
        self.assertEqual(cheap_node["printer"]["price_multiplier"], 0.75)
        self.assertEqual(cheap_node["printer"]["turnaround_hours"], 24)
        self.assertEqual(cheap_node["printer"]["slash_multiplier"], 3.25)

        # 2. Auto-Match sorted by cheapest/best_value selects CHEAP-FAST-01 over standard nodes
        code, cheap_ord = self._req(
            "POST",
            "/api/orders",
            body={
                "item_type": "kit",
                "kit_id": "waterproof-edc-survival-capsule",
                "material": "PETG",
                "machine_id": "auto",
                "sort_strategy": "cheapest",
                "buyer_region": "US",
                "shipping_zip": "33605",
            },
        )
        self.assertEqual(code, 201)
        self.assertEqual(cheap_ord["order"]["machine_id"], "CHEAP-FAST-01")
        self.assertEqual(cheap_ord["order"]["slash_multiplier"], 3.25)
        self.assertEqual(cheap_ord["order"]["turnaround_hours"], 24)

        # Compare price vs a standard 1.00x node (ADOSIA-PRINTER-02)
        code, std_ord = self._req(
            "POST",
            "/api/orders",
            body={
                "item_type": "kit",
                "kit_id": "waterproof-edc-survival-capsule",
                "material": "PETG",
                "machine_id": "ADOSIA-PRINTER-02",
                "buyer_region": "US",
                "shipping_zip": "33605",
            },
        )
        self.assertEqual(code, 201)
        self.assertLess(cheap_ord["order"]["total_usd"], std_ord["order"]["total_usd"])
        self.assertGreater(cheap_ord["order"]["slash_multiplier"], std_ord["order"]["slash_multiplier"])

        # 3. Missing deadline on CHEAP-FAST-01 triggers the elevated 3.25x ADA bond slash!
        self._req("POST", f"/api/orders/{cheap_ord['order']['order_id']}/simulate-pay")
        code, slashed = self._req("POST", f"/api/orders/{cheap_ord['order']['order_id']}/slash")
        self.assertEqual(code, 200)
        self.assertEqual(slashed["slash_multiplier"], 3.25)
        expected_min_slash = round((cheap_ord["order"]["total_usd"] * 3.25) / self.server.app.ada_usd, 1)
        self.assertGreaterEqual(slashed["slashed_ada"], expected_min_slash - 1.0)

        # 4. Update pricing live via POST /api/printers/{id}/pricing
        code, upd = self._req(
            "POST",
            "/api/printers/ADOSIA-PRINTER-02/pricing",
            body={"price_multiplier": 0.85, "turnaround_hours": 24, "postal_code": "78701"},
        )
        self.assertEqual(code, 200)
        self.assertEqual(upd["printer"]["price_multiplier"], 0.85)
        self.assertEqual(upd["printer"]["slash_multiplier"], 2.85)

        # 5. Uber-style Open Maker Pool: Broadcast -> Pool list -> Atomic Claim -> Double-Claim Blocked -> Pay -> Release -> Re-Claim
        code, pool_ord = self._req(
            "POST",
            "/api/orders",
            body={
                "item_type": "kit",
                "kit_id": "waterproof-edc-survival-capsule",
                "material": "PETG",
                "machine_id": "POOL",
                "buyer_region": "US",
                "shipping_zip": "78702",
            },
        )
        self.assertEqual(code, 201)
        self.assertTrue(pool_ord.get("awaiting_operator_claim"))
        self.assertEqual(pool_ord["order"]["fulfillment_status"], "open_for_claim")
        self.assertEqual(pool_ord["order"]["payment_status"], "awaiting_operator")
        p_oid = pool_ord["order"]["order_id"]

        code, pool_list = self._req("GET", "/api/orders/pool")
        self.assertEqual(code, 200)
        self.assertIn(p_oid, [o["order_id"] for o in pool_list["orders"]])

        # Operator claims job -> locks to ADOSIA-PRINTER-02 & creates direct payment invoice
        code, claimed = self._req("POST", f"/api/orders/{p_oid}/claim", body={"machine_id": "ADOSIA-PRINTER-02"})
        self.assertEqual(code, 200)
        self.assertEqual(claimed["order"]["machine_id"], "ADOSIA-PRINTER-02")
        self.assertEqual(claimed["order"]["payment_status"], "pending")
        self.assertTrue(claimed["payment"]["bolt11"])

        # Second operator racing to claim same job gets blocked cleanly (400)
        code, double_claim = self._req("POST", f"/api/orders/{p_oid}/claim", body={"machine_id": "ADOSIA-PRINTER-01"})
        self.assertEqual(code, 400)

        # Buyer pays via Visa/Card -> Operator A releases queued job to Uber Pool -> Operator B claims it!
        code, paid = self._req("POST", f"/api/orders/{p_oid}/pay-card", body={"card_method": "visa"})
        self.assertEqual(code, 200)
        self.assertEqual(paid["order"]["payment_status"], "paid")

        code, released = self._req("POST", f"/api/orders/{p_oid}/release")
        self.assertEqual(code, 200)
        self.assertEqual(released["order"]["fulfillment_status"], "open_for_claim")
        self.assertEqual(released["order"]["released_from"], "ADOSIA-PRINTER-02")

        code, reclaimed = self._req("POST", f"/api/orders/{p_oid}/claim", body={"machine_id": "ADOSIA-PRINTER-01"})
        self.assertEqual(code, 200)
        self.assertEqual(reclaimed["order"]["machine_id"], "ADOSIA-PRINTER-01")
        self.assertEqual(reclaimed["order"]["payment_status"], "paid")


class TestSecurityAndRoyaltySolvency(unittest.TestCase):
    """Verify security hardening (XSS/SSRF/PII/CSRF/prod-auth) and pre-job Wallet B + bond-backed royalties."""

    def setUp(self) -> None:
        self._tmp = tempfile.TemporaryDirectory()
        root = Path(self._tmp.name)
        self.server = run_server(
            host="127.0.0.1",
            port=0,
            data_dir=root / "data",
            models_dir=root / "models",
        )
        self.port = self.server.server_address[1]
        self.thread = threading.Thread(target=self.server.serve_forever, daemon=True)
        self.thread.start()

    def tearDown(self) -> None:
        self.server.shutdown()
        self.server.server_close()
        self._tmp.cleanup()

    def _req(self, method: str, path: str, body=None, headers=None):
        data = None
        hdrs = dict(headers or {})
        if isinstance(body, (dict, list)):
            data = json.dumps(body).encode("utf-8")
            hdrs.setdefault("Content-Type", "application/json")
        elif isinstance(body, (bytes, bytearray)):
            data = bytes(body)
        req = urlrequest.Request(f"http://127.0.0.1:{self.port}{path}", data=data, headers=hdrs, method=method)
        try:
            with urlrequest.urlopen(req, timeout=10) as resp:
                return resp.status, json.loads(resp.read().decode("utf-8")), dict(resp.headers)
        except urlerror.HTTPError as exc:
            raw = exc.read().decode("utf-8", errors="ignore")
            parsed = json.loads(raw) if raw.startswith("{") else {"raw": raw}
            return exc.code, parsed, dict(exc.headers)

    def test_security_hardening_and_prejob_royalty_solvency(self) -> None:
        # 1. Security headers on API responses
        code, health, hdrs = self._req("GET", "/api/health")
        self.assertEqual(code, 200)
        self.assertEqual(hdrs.get("X-Content-Type-Options"), "nosniff")
        self.assertEqual(hdrs.get("X-Frame-Options"), "DENY")
        self.assertIn("active_printers", health)

        # 2. Stored XSS prevention: SVG upload and spoofed PNG bytes must be rejected (400)
        svg_xss = b'<svg xmlns="http://www.w3.org/2000/svg" onload="alert(1)"></svg>'
        code, err, _ = self._req(
            "POST",
            "/api/icons/upload?filename=evil.svg",
            body=svg_xss,
            headers={"Content-Type": "application/octet-stream"},
        )
        self.assertEqual(code, 400)
        self.assertIn("SVG", err.get("error", ""))

        code, err2, _ = self._req(
            "POST",
            "/api/icons/upload?filename=fake.png",
            body=b"<html><script>alert(1)</script></html>",
            headers={"Content-Type": "application/octet-stream"},
        )
        self.assertEqual(code, 400)

        # 3. SSRF protection: cloud metadata IP (169.254.169.254) blocked on printer test & Cardano sync
        code, ssrf1, _ = self._req(
            "POST",
            "/api/printers/test-connection",
            body={"printer_driver": "octoprint", "printer_endpoint": "http://169.254.169.254/latest/meta-data/"},
        )
        self.assertEqual(code, 400)
        self.assertIn("Blocked", ssrf1.get("error", ""))

        code, ssrf2, _ = self._req(
            "POST",
            "/api/cardano/sync",
            body={"provider": "kupo", "endpoint_url": "http://169.254.169.254/"},
        )
        self.assertEqual(code, 400)
        self.assertIn("Blocked", ssrf2.get("error", ""))

        # 4. Pre-job Wallet B royalty solvency gate & bond-backed unpaid royalty slash
        code, reg, _ = self._req(
            "POST",
            "/api/printers",
            body={
                "machine_id": "LOW-WALLETB-01",
                "display_name": "Low Wallet B Node",
                "region_code": "US-EAST",
                "operator_pkh": "ab" * 28,
                "bond_ada": 600,
                "royalty_wallet_ada": 1.0,
                "supported_materials": ["PLA", "PETG"],
            },
        )
        self.assertEqual(code, 201)
        self.assertEqual(reg["printer"]["available_royalty_ada"], 1.0)

        # Direct order to LOW-WALLETB-01 must fail because kit royalty + oracle + gas > 1.0 ADA
        code, blocked_ord, _ = self._req(
            "POST",
            "/api/orders",
            body={
                "item_type": "kit",
                "kit_id": "waterproof-edc-survival-capsule",
                "material": "PETG",
                "machine_id": "LOW-WALLETB-01",
                "buyer_name": "Alice Secret",
                "shipping_address": "123 Hidden Lane",
                "shipping_zip": "78702",
            },
        )
        self.assertEqual(code, 400)
        self.assertIn("Wallet B", blocked_ord.get("error", ""))

        # Open Pool order redacts buyer PII & rejects claim from underfunded Wallet B printer
        code, pool_ord, _ = self._req(
            "POST",
            "/api/orders",
            body={
                "item_type": "kit",
                "kit_id": "waterproof-edc-survival-capsule",
                "material": "PETG",
                "machine_id": "POOL",
                "buyer_name": "Alice Secret",
                "shipping_address": "123 Hidden Lane",
                "shipping_zip": "78702",
            },
        )
        self.assertEqual(code, 201)
        p_oid = pool_ord["order"]["order_id"]

        code, pool_list, _ = self._req("GET", "/api/orders/pool")
        self.assertEqual(code, 200)
        entry = next(o for o in pool_list["orders"] if o["order_id"] == p_oid)
        self.assertEqual(entry["buyer_name"], "Verified Buyer")
        self.assertEqual(entry["shipping_address"], "")
        self.assertEqual(entry["shipping_zip"], "787**")

        # Unpaid dispute must be rejected (400)
        code, bad_disp, _ = self._req(
            "POST",
            f"/api/orders/{p_oid}/dispute",
            body={"kind": "print_defect", "reason": "Never paid"},
        )
        self.assertEqual(code, 400)

        # Claim by LOW-WALLETB-01 blocked until Wallet B is topped up
        code, bad_claim, _ = self._req("POST", f"/api/orders/{p_oid}/claim", body={"machine_id": "LOW-WALLETB-01"})
        self.assertEqual(code, 400)
        self.assertIn("Wallet B", bad_claim.get("error", ""))

        code, topup, _ = self._req("POST", "/api/printers/LOW-WALLETB-01/royalty-topup", body={"added_ada": 25.0})
        self.assertEqual(code, 200)
        self.assertGreaterEqual(topup["printer"]["available_royalty_ada"], 26.0)

        code, ok_claim, _ = self._req("POST", f"/api/orders/{p_oid}/claim", body={"machine_id": "LOW-WALLETB-01"})
        self.assertEqual(code, 200)
        code, paid, _ = self._req("POST", f"/api/orders/{p_oid}/pay-card", body={"card_method": "visa"})
        self.assertEqual(code, 200)

        # Slash unpaid royalty from operator's locked ADA bond -> 1.5x to designer_pkh + 0.5x to Cardano Treasury
        code, rslash, _ = self._req("POST", f"/api/orders/{p_oid}/slash-royalty")
        self.assertEqual(code, 200)
        self.assertGreater(rslash["designer_payout_ada"], 0)
        self.assertGreater(rslash["treasury_ada"], 0)
        self.assertLess(rslash["printer"]["bond_ada"], 600.0)
        self.assertEqual(rslash["order"]["defect_status"], "royalty_slashed_from_bond")

        # 5. Production mode locks down /api/auth/dev-google (403) and ADOSIA_REQUIRE_AUTH locks down /api/orders (401)
        import os

        prev_env = os.environ.get("ADOSIA_ENV")
        prev_req = os.environ.get("ADOSIA_REQUIRE_AUTH")
        try:
            os.environ["ADOSIA_ENV"] = "production"
            os.environ["ADOSIA_REQUIRE_AUTH"] = "1"
            code, dev_blocked, _ = self._req(
                "POST",
                "/api/auth/dev-google",
                body={"email": "attacker@example.com", "intended_role": "operator"},
            )
            self.assertEqual(code, 403)

            code, pii_blocked, _ = self._req("GET", "/api/orders")
            self.assertEqual(code, 401)
        finally:
            if prev_env is None:
                os.environ.pop("ADOSIA_ENV", None)
            else:
                os.environ["ADOSIA_ENV"] = prev_env
            if prev_req is None:
                os.environ.pop("ADOSIA_REQUIRE_AUTH", None)
            else:
                os.environ["ADOSIA_REQUIRE_AUTH"] = prev_req

    def test_catalog_explicit_storefront_fields_and_non_admin_official_guard(self) -> None:
        from spacefab.stl_catalog import ModelCatalog, infer_safety_guardrails
        import base64

        # 1. Explicit empty [] required_materials & "" fit_check_prompt must NOT fall back to keyword heuristics
        g_balloon = infer_safety_guardrails(
            "Balloon Car Toy",
            "Indoor desk balloon car toy for kids",
            explicit_req=[],
            explicit_fit="",
        )
        self.assertEqual(g_balloon["required_materials"], [])
        self.assertEqual(g_balloon["fit_check_prompt"], "")

        g_barbell = infer_safety_guardrails(
            "1:12 Scale Barbell Set",
            "Mini bar 183 mm dollhouse gym prop",
            explicit_req=[],
            explicit_fit="",
        )
        self.assertEqual(g_barbell["fit_check_prompt"], "")

        # 2. Single designs read all 4 storefront fields from _catalog/catalog.json
        with tempfile.TemporaryDirectory() as tmp:
            mdir = Path(tmp)
            (mdir / "solar-clamp.stl").write_bytes(ASCII_CUBE_STL)
            cat_dir = mdir / "_catalog"
            cat_dir.mkdir(parents=True, exist_ok=True)
            (cat_dir / "catalog.json").write_text(
                json.dumps(
                    {
                        "models": [
                            {
                                "id": "solar-clamp",
                                "name": "Solar Clamp 25mm",
                                "file": "solar-clamp.stl",
                                "category": "Outdoor",
                                "material": "PETG",
                                "size_mm": [20.0, 20.0, 20.0],
                                "volume_cm3": 4.0,
                                "triangles": 12,
                                "required_materials": ["PETG", "ASA", "ABS"],
                                "fit_check_prompt": "Confirm your rail is 25 mm OD before ordering.",
                                "hardware_needed": ["2x M4x16 bolt", "2x M4 locknut"],
                                "print_notes": "Print flat on flange, 4 perimeters.",
                            }
                        ]
                    }
                ),
                encoding="utf-8",
            )
            cat = ModelCatalog(mdir)
            single = cat.get_single_item("solar-clamp")
            self.assertEqual(single["required_materials"], ["PETG", "ASA", "ABS"])
            self.assertEqual(single["fit_check_prompt"], "Confirm your rail is 25 mm OD before ordering.")
            self.assertEqual(single["hardware_needed"], ["2x M4x16 bolt", "2x M4 locknut"])
            self.assertEqual(single["print_notes"], "Print flat on flange, 4 perimeters.")

        # 3. Public designer cannot spoof is_ra_official=True without ADOSIA_ADMIN_TOKEN
        b64_cube = base64.b64encode(ASCII_CUBE_STL).decode("ascii")
        code, pub, _ = self._req(
            "POST",
            "/api/designer/publish",
            body={
                "publish_type": "single",
                "name": "Spoof Attempt Part",
                "filename": "spoof.stl",
                "stl_base64": b64_cube,
                "is_ra_official": True,
                "royalty_ada": 2.0,
            },
        )
        self.assertEqual(code, 201)
        self.assertFalse(pub["item"]["is_ra_official"])

    def test_wsgi_passenger_adapter(self) -> None:
        import io
        from spacefab.wsgi import create_wsgi_app

        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            env_f = root / ".env"
            env_f.write_text("CARDANO_NETWORK=preprod\n", encoding="utf-8")
            wsgi_app = create_wsgi_app(
                data_dir=root / "data",
                models_dir=root / "models",
                env_file=env_f,
            )

            def call_wsgi(method: str, path: str, qs: str = "", body: bytes = b"", ctype: str = ""):
                captured = {}

                def start_response(status, headers):
                    captured["status"] = status
                    captured["headers"] = dict(headers)

                environ = {
                    "REQUEST_METHOD": method,
                    "PATH_INFO": path,
                    "QUERY_STRING": qs,
                    "SERVER_NAME": "staging.adosia.io",
                    "SERVER_PORT": "443",
                    "wsgi.url_scheme": "https",
                    "wsgi.input": io.BytesIO(body),
                    "CONTENT_LENGTH": str(len(body)) if body else "",
                    "CONTENT_TYPE": ctype,
                    "REMOTE_ADDR": "203.0.113.10",
                }
                chunks = list(wsgi_app(environ, start_response))
                return captured["status"], captured["headers"], b"".join(chunks)

            st, hdrs, raw = call_wsgi("GET", "/api/health")
            self.assertTrue(st.startswith("200 "))
            self.assertEqual(hdrs.get("X-Content-Type-Options"), "nosniff")
            self.assertTrue(json.loads(raw.decode("utf-8"))["ok"])

            st_idx, _, raw_idx = call_wsgi("GET", "/")
            self.assertTrue(st_idx.startswith("200 "))
            self.assertIn(b"Adosia Space Fab", raw_idx)

            payload = json.dumps({"email": "wsgi-test@adosia.io", "intended_role": "operator"}).encode("utf-8")
            st_ml, _, raw_ml = call_wsgi("POST", "/api/auth/magic-link", body=payload, ctype="application/json")
            self.assertTrue(st_ml.startswith("200 "))
            ml_json = json.loads(raw_ml.decode("utf-8"))
            self.assertTrue(ml_json["dev_verify_url"].startswith("https://staging.adosia.io/api/auth/magic-verify?token="))

            # Zero-result search telemetry logs query + count for catalog gap analysis
            st_z1, _, _ = call_wsgi("GET", "/api/catalog", qs="q=espresso+dosing+funnel")
            st_z2, _, _ = call_wsgi("GET", "/api/catalog", qs="q=Espresso%20Dosing%20Funnel")
            self.assertTrue(st_z1.startswith("200 ") and st_z2.startswith("200 "))
            st_exp, _, raw_exp = call_wsgi("GET", "/api/admin/zero-searches")
            self.assertTrue(st_exp.startswith("200 "))
            z_rows = json.loads(raw_exp.decode("utf-8"))["zero_searches"]
            self.assertEqual(z_rows[0]["query"], "espresso dosing funnel")
            self.assertEqual(z_rows[0]["count"], 2)


if __name__ == "__main__":
    unittest.main()
