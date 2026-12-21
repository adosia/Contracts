#!/usr/bin/env python3
"""Parameterize & deploy Adosia's Aiken Plutus V3 Printer Bond blueprint.

Applies immutable `BondParams` (`oracle_vkey`, `treasury_script_hash`,
`min_bond_lovelace`, `cooldown_ms`) to `printer-bond/plutus.json` via
`aiken blueprint apply`, then derives the Preprod & Mainnet script addresses
and CIP-68 Policy ID.

Usage:
  python3 scripts/deploy_blueprint.py \
    --oracle-vkey <64-hex-ed25519-vkey> \
    --treasury-hash <56-hex-burn-or-treasury-script-hash> \
    --min-bond-ada 200 \
    --cooldown-days 7
"""

from __future__ import annotations

import argparse
import json
import shutil
import subprocess
import sys
from pathlib import Path
from typing import Optional

# Reuse exact Plutus CBOR encoder & Bech32 helpers from riverark-space-fab
ROOT = Path(__file__).resolve().parents[2]
sys.path.insert(0, str(ROOT / "riverark-space-fab"))
from spacefab.cardano_cbor import (  # noqa: E402
    derive_base_script_address,
    encode_bond_params_cbor,
    extract_stake_key_hash,
)


def _run_aiken(aiken_bin: str, args: list, cwd: Path) -> str:
    proc = subprocess.run([aiken_bin, *args], cwd=str(cwd), capture_output=True, text=True)
    if proc.returncode != 0:
        raise RuntimeError(f"aiken {' '.join(args)} failed:\n{proc.stderr or proc.stdout}")
    return proc.stdout.strip()


def deploy_blueprint(
    project_dir: Path,
    oracle_vkey: str,
    min_bond_ada: float = 200.0,
    cooldown_days: float = 7.0,
    cooldown_minutes: Optional[float] = None,
    protocol_stake_address: str = "",
    aiken_bin: str = "aiken",
) -> dict:
    min_bond_lovelace = int(round(min_bond_ada * 1_000_000))
    if cooldown_minutes is not None:
        cooldown_ms = int(round(cooldown_minutes * 60 * 1000))
    else:
        cooldown_ms = int(round(cooldown_days * 24 * 3600 * 1000))
    protocol_stake_key_hash = extract_stake_key_hash(protocol_stake_address)
    params_cbor_hex = encode_bond_params_cbor(
        oracle_vkey_hex=oracle_vkey,
        min_bond_lovelace=min_bond_lovelace,
        cooldown_ms=cooldown_ms,
        protocol_stake_key_hash_hex=protocol_stake_key_hash,
    ).hex()

    out_blueprint = project_dir / "plutus.deployed.json"
    _run_aiken(
        aiken_bin,
        [
            "blueprint",
            "apply",
            "-i",
            "plutus.json",
            "-o",
            str(out_blueprint),
            "-m",
            "printer_bond",
            "-v",
            "printer_bond",
            params_cbor_hex,
        ],
        cwd=project_dir,
    )

    policy_id = _run_aiken(
        aiken_bin,
        ["blueprint", "policy", "-i", str(out_blueprint), "-m", "printer_bond", "-v", "printer_bond"],
        cwd=project_dir,
    )
    preprod_enterprise_addr = _run_aiken(
        aiken_bin,
        ["blueprint", "address", "-i", str(out_blueprint), "-m", "printer_bond", "-v", "printer_bond"],
        cwd=project_dir,
    )
    mainnet_enterprise_addr = _run_aiken(
        aiken_bin,
        ["blueprint", "address", "--mainnet", "-i", str(out_blueprint), "-m", "printer_bond", "-v", "printer_bond"],
        cwd=project_dir,
    )
    preprod_addr = derive_base_script_address(policy_id, protocol_stake_key_hash, mainnet=False)
    mainnet_addr = derive_base_script_address(policy_id, protocol_stake_key_hash, mainnet=True)

    manifest = {
        "contract": "adosia/printer_bond",
        "plutus_version": "v3",
        "slash_sink": "cardano_conway_treasury_donation (CIP-1694)",
        "staking_mode": "protocol_delegated" if protocol_stake_key_hash else "enterprise_unstaked",
        "params": {
            "oracle_vkey": oracle_vkey,
            "min_bond_lovelace": min_bond_lovelace,
            "cooldown_ms": cooldown_ms,
            "protocol_stake_key_hash": protocol_stake_key_hash,
            "protocol_stake_address": protocol_stake_address.strip(),
            "params_cbor_hex": params_cbor_hex,
        },
        "policy_id": policy_id,
        "script_hash": policy_id,
        "preprod_address": preprod_addr,
        "mainnet_address": mainnet_addr,
        "preprod_enterprise_address": preprod_enterprise_addr,
        "mainnet_enterprise_address": mainnet_enterprise_addr,
        "blueprint_path": str(out_blueprint),
    }
    (project_dir / "deployment.json").write_text(json.dumps(manifest, indent=2) + "\n", encoding="utf-8")
    return manifest


def main() -> None:
    parser = argparse.ArgumentParser(description="Parameterize Adosia Printer Bond Plutus V3 blueprint")
    parser.add_argument("--oracle-vkey", required=True, help="64-hex Ed25519 oracle verification key")
    parser.add_argument("--min-bond-ada", type=float, default=200.0)
    parser.add_argument("--cooldown-days", type=float, default=7.0)
    parser.add_argument(
        "--cooldown-minutes",
        type=float,
        default=None,
        help="Optional override in minutes (Preprod testing only; Mainnet uses 7 days)",
    )
    parser.add_argument(
        "--protocol-stake-address",
        default="",
        help="Adosia protocol staking credential (stake_test1..., stake1..., addr_test1..., addr1..., or 56-hex stake key hash)",
    )
    parser.add_argument("--aiken-bin", default=shutil.which("aiken") or "aiken")
    args = parser.parse_args()

    project_dir = Path(__file__).resolve().parents[1]
    manifest = deploy_blueprint(
        project_dir=project_dir,
        oracle_vkey=args.oracle_vkey,
        min_bond_ada=args.min_bond_ada,
        cooldown_days=args.cooldown_days,
        cooldown_minutes=args.cooldown_minutes,
        protocol_stake_address=args.protocol_stake_address,
        aiken_bin=args.aiken_bin,
    )
    print(json.dumps(manifest, indent=2))


if __name__ == "__main__":
    main()
