# Adosia Space Fab - riverArk USD Checkout + Cardano ADA Bond

> Open-source contribution to **Adosia** by `@adosiawolf` on behalf of **RiverArk Systems, Inc.** (MIT License).

A zero-friction 3D printing storefront, model catalog, Cardano Ed25519 shipping oracle, and Space Printer operator bridge pairing:

- **USD buyer checkout & instant settlement** via the [riverArk API v1](https://ark.riverark.io/docs) (`POST /api/v1/invoices` → Strike USD directly to the printer operator's own Strike account, zero custody, zero MTLs).
- **Cardano ADA operator bonds & CIP-68 reputation** governed by [`../printer-bond/`](../printer-bond/) (Plutus V3 / Aiken), letting 3D printer operators earn ADA staking yield on their collateral while proving fulfillment reliability for AI-generated 3D models.

## Quick Start

```bash
cd riverark-space-fab
pip install -r requirements.txt
python3 -m spacefab --port 8787
```

Open **http://127.0.0.1:8787**:

1. **Drop Claude-generated `.stl` files** directly into the upload dropzone (or into `models/`) - pure-Python STL analysis computes bounding box, volume ($cm^3$), filament grams, print hours, and an exact USD quote with interactive 3D preview.
2. **Checkout in USD via riverArk** - renders a client-side BOLT11 QR code (using riverArk's zero-dependency alphanumeric QR encoder), **Pay with Cash App**, **Pay with Strike**, **Pay with Bitcoin Lightning**, live countdown, auto-polling, and a **Sandbox Simulate Payment** button when testing without a live Strike key.
3. **Go Live with a real riverArk API key** - in the *Printer Operators & ADA Bonds* tab, paste an operator's 16-letter riverArk API key from `ark.riverark.io/api-keys` (verified via `GET /api/v1/ping` for `Create Invoice`, `View Invoice`, `Cancel Invoice`).
4. **Dispatch & Ship** - paid orders automatically queue for the printer driver (`sim`, **OctoPrint**, or **Klipper / Moonraker**). Submitting a carrier tracking number generates a real **Ed25519 Plutus V3 attestation** (`RecordShipments`) whose message bytes match `printer-bond/lib/printer_bond/types.ak` byte-for-byte.

## Standalone Space Printer Bridge Daemon

Run on a Raspberry Pi / print host connected to OctoPrint or Klipper/Moonraker:

```bash
python3 -m spacefab.printer_bridge \
  --hub http://127.0.0.1:8787 \
  --machine-id ADOSIA-PRINTER-01 \
  --driver octoprint \
  --endpoint http://octopi.local \
  --api-key YOUR_OCTOPRINT_KEY
```

## Run Tests

```bash
python3 -m unittest discover -s tests -v
```
