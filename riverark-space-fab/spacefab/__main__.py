"""CLI entry point: `python3 -m spacefab`."""

from __future__ import annotations

import argparse
from pathlib import Path

from .cardano_bond import DEFAULT_ADA_USD
from .server import run_server


def main() -> None:
    parser = argparse.ArgumentParser(
        description="Adosia Space Fab - riverArk USD Checkout + Cardano ADA Bond"
    )
    parser.add_argument("--host", default="127.0.0.1")
    parser.add_argument("--port", type=int, default=8787)
    parser.add_argument("--data-dir", default="data")
    parser.add_argument("--models-dir", default="models")
    parser.add_argument("--ada-usd", type=float, default=DEFAULT_ADA_USD)
    args = parser.parse_args()

    srv = run_server(
        host=args.host,
        port=args.port,
        data_dir=Path(args.data_dir),
        models_dir=Path(args.models_dir),
        ada_usd=args.ada_usd,
    )
    print(f"Adosia Space Fab running at http://{args.host}:{args.port}")
    print(f"  Drop .stl files or kits into: {Path(args.models_dir).resolve()}")
    print(f"  Cardano Oracle Ed25519 vkey: {srv.app.oracle.vkey_hex}")  # type: ignore[attr-defined]
    try:
        srv.serve_forever()
    except KeyboardInterrupt:
        print("\nShutting down.")
        srv.server_close()


if __name__ == "__main__":
    main()
