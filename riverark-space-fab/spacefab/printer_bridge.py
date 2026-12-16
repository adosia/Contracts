"""Space Printer Operator Bridge.

Dispatches paid riverArk print jobs to:
  - `sim`       : Local file queue (`print-queue/`) for testing without hardware
  - `octoprint` : OctoPrint REST API (`POST /api/files/local`)
  - `moonraker` : Klipper / Moonraker API (`POST /server/files/upload` + print start)

Can also be run standalone on a Raspberry Pi / Space Printer host:
  python3 -m spacefab.printer_bridge --hub http://127.0.0.1:8787 --machine-id ADOSIA-PRINTER-01
"""

from __future__ import annotations

import argparse
import json
import mimetypes
import time
import uuid
from pathlib import Path
from typing import Any, Dict, Optional
from urllib import request as urlrequest


def _multipart_encode(field_name: str, filename: str, data: bytes, extra_fields: Optional[Dict[str, str]] = None):
    boundary = f"----AdosiaSpaceFab{uuid.uuid4().hex}"
    body = bytearray()
    for k, v in (extra_fields or {}).items():
        body.extend(f"--{boundary}\r\n".encode())
        body.extend(f'Content-Disposition: form-data; name="{k}"\r\n\r\n{v}\r\n'.encode())
    ctype = mimetypes.guess_type(filename)[0] or "application/octet-stream"
    body.extend(f"--{boundary}\r\n".encode())
    body.extend(
        f'Content-Disposition: form-data; name="{field_name}"; filename="{filename}"\r\n'.encode()
    )
    body.extend(f"Content-Type: {ctype}\r\n\r\n".encode())
    body.extend(data)
    body.extend(f"\r\n--{boundary}--\r\n".encode())
    return f"multipart/form-data; boundary={boundary}", bytes(body)


def dispatch_print_job(
    order: Dict[str, Any],
    stl_path: Path,
    driver: str = "sim",
    endpoint: str = "",
    api_key: str = "",
    queue_dir: Optional[Path] = None,
) -> Dict[str, Any]:
    """Send a paid STL print job to the configured 3D printer backend."""
    drv = (driver or "sim").strip().lower()
    job_filename = f"{order['order_id']}_{stl_path.name}"
    stl_bytes = stl_path.read_bytes()

    if drv == "octoprint":
        if not endpoint:
            raise ValueError("OctoPrint endpoint URL is required.")
        content_type, body = _multipart_encode(
            "file", job_filename, stl_bytes, {"select": "true", "print": "true"}
        )
        req = urlrequest.Request(
            f"{endpoint.rstrip('/')}/api/files/local",
            data=body,
            headers={
                "Content-Type": content_type,
                "X-Api-Key": api_key,
            },
            method="POST",
        )
        with urlrequest.urlopen(req, timeout=20) as resp:
            raw = resp.read().decode("utf-8", errors="replace")
        return {
            "driver": "octoprint",
            "print_job_id": f"octo:{job_filename}",
            "response": raw[:300],
        }

    if drv == "moonraker":
        if not endpoint:
            raise ValueError("Moonraker endpoint URL is required.")
        content_type, body = _multipart_encode(
            "file", job_filename, stl_bytes, {"print": "true"}
        )
        headers = {"Content-Type": content_type}
        if api_key:
            headers["X-Api-Key"] = api_key
        req = urlrequest.Request(
            f"{endpoint.rstrip('/')}/server/files/upload",
            data=body,
            headers=headers,
            method="POST",
        )
        with urlrequest.urlopen(req, timeout=20) as resp:
            raw = resp.read().decode("utf-8", errors="replace")
        return {
            "driver": "moonraker",
            "print_job_id": f"klipper:{job_filename}",
            "response": raw[:300],
        }

    # Default: local simulator queue directory
    qdir = Path(queue_dir or Path("print-queue"))
    qdir.mkdir(parents=True, exist_ok=True)
    target = qdir / job_filename
    target.write_bytes(stl_bytes)
    manifest = qdir / f"{order['order_id']}.json"
    manifest.write_text(
        json.dumps(
            {
                "order_id": order["order_id"],
                "machine_id": order["machine_id"],
                "model_id": order["model_id"],
                "material": order["material"],
                "quantity": order["quantity"],
                "stl_file": str(target),
                "dispatched_at": int(time.time()),
            },
            indent=2,
        ),
        encoding="utf-8",
    )
    return {
        "driver": "sim",
        "print_job_id": f"sim:{order['order_id']}",
        "queued_path": str(target),
    }


def _run_daemon(hub: str, machine_id: str, driver: str, endpoint: str, api_key: str, poll_sec: int) -> None:
    hub = hub.rstrip("/")
    seen = set()
    print(f"[space-printer-bridge] Watching {hub} for machine_id={machine_id} (driver={driver})")
    while True:
        try:
            url = f"{hub}/api/orders?machine_id={machine_id}"
            with urlrequest.urlopen(url, timeout=10) as resp:
                payload = json.loads(resp.read().decode("utf-8"))
            for order in payload.get("orders", []):
                oid = order["order_id"]
                if (
                    order["payment_status"] == "paid"
                    and order["fulfillment_status"] == "queued"
                    and oid not in seen
                ):
                    stl_url = f"{hub}/api/models/{order['model_id']}/stl"
                    tmp = Path(f"/tmp/{oid}.stl")
                    with urlrequest.urlopen(stl_url, timeout=20) as sresp:
                        tmp.write_bytes(sresp.read())
                    result = dispatch_print_job(
                        order, tmp, driver=driver, endpoint=endpoint, api_key=api_key
                    )
                    # Notify hub that printing started
                    req = urlrequest.Request(
                        f"{hub}/api/orders/{oid}/dispatch",
                        data=json.dumps({"print_job_id": result["print_job_id"]}).encode("utf-8"),
                        headers={"Content-Type": "application/json"},
                        method="POST",
                    )
                    with urlrequest.urlopen(req, timeout=10):
                        pass
                    seen.add(oid)
                    print(f"[space-printer-bridge] Dispatched {oid} -> {result['print_job_id']}")
        except Exception as exc:
            print(f"[space-printer-bridge] Poll error: {exc}")
        time.sleep(poll_sec)


def main() -> None:
    parser = argparse.ArgumentParser(description="Adosia Space Printer Operator Bridge")
    parser.add_argument("--hub", default="http://127.0.0.1:8787")
    parser.add_argument("--machine-id", required=True)
    parser.add_argument("--driver", choices=["sim", "octoprint", "moonraker"], default="sim")
    parser.add_argument("--endpoint", default="")
    parser.add_argument("--api-key", default="")
    parser.add_argument("--poll-seconds", type=int, default=5)
    args = parser.parse_args()
    _run_daemon(args.hub, args.machine_id, args.driver, args.endpoint, args.api_key, args.poll_seconds)


if __name__ == "__main__":
    main()
