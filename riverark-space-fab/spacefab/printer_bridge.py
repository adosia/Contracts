"""Live 3D Printer Hardware Bridge: Bambu Lab, Anycubic LAN, PrusaLink, OctoPrint, Klipper/Moonraker & Manual Slicer.

Zero extra third-party pip dependencies:
  - `manual`       : Any Slicer / STL Bundle Download (Anycubic Slicer Next, OrcaSlicer, PrusaSlicer, Creality, Qidi, Elegoo)
  - `bambu`        : Direct LAN-mode implicit FTPS (port 990) + pure-Python MQTT 3.1.1 over TLS (port 8883)
  - `anycubic_lan` : Anycubic Kobra 3 / Kobra S1 LAN Mode (local HTTP upload + LAN MQTT port 8883/1883)
  - `prusalink`    : PrusaLink REST API v1 (`GET /api/v1/info`, `PUT /api/v1/files/usb/{file}`) for MK4/MK4S/XL/Core One
  - `octoprint`    : OctoPrint REST API (`GET /api/printer`, `POST /api/files/local`)
  - `moonraker`    : Klipper / Moonraker REST API (`GET /printer/info`, `POST /server/files/upload`) - incl. Anycubic w/ Rinkhals
  - `sim`          : Local print-queue simulator for testing without attached hardware

Standalone Space Printer host daemon:
  python3 -m spacefab.printer_bridge --hub http://127.0.0.1:8787 --machine-id ADOSIA-PRINTER-01 --driver bambu ...
"""

from __future__ import annotations

import argparse
import ftplib
import json
import mimetypes
import socket
import ssl
import struct
import time
import uuid
from pathlib import Path
from typing import Any, Dict, Optional, Tuple
from urllib import error as urlerror
from urllib import request as urlrequest


# ---------------------------------------------------------------------------
# Bambu Lab LAN Mode (Implicit FTPS port 990 + Pure-Python MQTT 3.1.1 TLS 8883)
# ---------------------------------------------------------------------------


class _ImplicitFTP_TLS(ftplib.FTP_TLS):
    """FTPS client supporting implicit TLS on port 990 (required by Bambu Lab X1/P1/A1)."""

    def __init__(self, *args: Any, **kwargs: Any):
        ctx = ssl.create_default_context()
        ctx.check_hostname = False
        ctx.verify_mode = ssl.CERT_NONE
        kwargs.setdefault("context", ctx)
        super().__init__(*args, **kwargs)
        self._sock = None

    @property
    def sock(self):
        return self._sock

    @sock.setter
    def sock(self, value):
        if value is not None and not isinstance(value, ssl.SSLSocket):
            value = self.context.wrap_socket(value)
        self._sock = value

    def ntransfercmd(self, cmd: str, rest: Optional[int] = None):
        conn, size = ftplib.FTP.ntransfercmd(self, cmd, rest)
        if self._prot_p:
            # Reuse the control-channel TLS session (required by Bambu's vsftpd)
            conn = self.context.wrap_socket(
                conn, server_hostname=self.host, session=self.sock.session
            )
        return conn, size


def _mqtt_encode_len(length: int) -> bytes:
    out = bytearray()
    while True:
        byte = length % 128
        length //= 128
        if length > 0:
            byte |= 0x80
        out.append(byte)
        if length == 0:
            break
    return bytes(out)


def _mqtt_str(s: str) -> bytes:
    b = s.encode("utf-8")
    return struct.pack("!H", len(b)) + b


def _bambu_mqtt_connect(host: str, access_code: str, timeout: int = 8) -> ssl.SSLSocket:
    ctx = ssl.create_default_context()
    ctx.check_hostname = False
    ctx.verify_mode = ssl.CERT_NONE
    raw_sock = socket.create_connection((host, 8883), timeout=timeout)
    tls_sock = ctx.wrap_socket(raw_sock, server_hostname=host)
    tls_sock.settimeout(timeout)

    client_id = f"adosia-{uuid.uuid4().hex[:8]}"
    var_header = _mqtt_str("MQTT") + bytes([0x04, 0xC2, 0x00, 0x3C])  # MQTT 3.1.1, user+pass+clean, 60s
    payload = _mqtt_str(client_id) + _mqtt_str("bblp") + _mqtt_str(access_code)
    remaining = var_header + payload
    packet = bytes([0x10]) + _mqtt_encode_len(len(remaining)) + remaining
    tls_sock.sendall(packet)

    resp = tls_sock.recv(4)
    if len(resp) < 4 or resp[0] != 0x20 or resp[3] != 0x00:
        code = resp[3] if len(resp) >= 4 else -1
        tls_sock.close()
        raise RuntimeError(f"Bambu MQTT CONNACK rejected (code={code}). Check LAN Access Code.")
    return tls_sock


def _bambu_mqtt_publish(
    host: str,
    serial: str,
    access_code: str,
    message: Dict[str, Any],
    timeout: int = 8,
) -> None:
    tls_sock = _bambu_mqtt_connect(host, access_code, timeout=timeout)
    try:
        topic = f"device/{serial}/request"
        body = json.dumps(message).encode("utf-8")
        var_header = _mqtt_str(topic) + body
        pkt = bytes([0x30]) + _mqtt_encode_len(len(var_header)) + var_header
        tls_sock.sendall(pkt)
        # Clean DISCONNECT packet
        tls_sock.sendall(bytes([0xE0, 0x00]))
    finally:
        tls_sock.close()


def _bambu_upload_ftps(host: str, access_code: str, filename: str, data: bytes, timeout: int = 20) -> str:
    ftp = _ImplicitFTP_TLS()
    ftp.connect(host=host, port=990, timeout=timeout)
    try:
        ftp.login(user="bblp", passwd=access_code)
        ftp.prot_p()
        import io
        ftp.storbinary(f"STOR /{filename}", io.BytesIO(data))
        return f"/{filename}"
    finally:
        try:
            ftp.quit()
        except Exception:
            ftp.close()


def _parse_host(endpoint: str) -> str:
    cleaned = (endpoint or "").strip()
    cleaned = cleaned.replace("https://", "").replace("http://", "").split("/")[0]
    return cleaned.split(":")[0]


# ---------------------------------------------------------------------------
# Live Connection Diagnostics (Bambu LAN, OctoPrint, Klipper/Moonraker, Sim)
# ---------------------------------------------------------------------------


def test_printer_connection(
    driver: str,
    endpoint: str = "",
    api_key: str = "",
    bambu_serial: str = "",
    bambu_access_code: str = "",
) -> Dict[str, Any]:
    """Probe a live 3D printer and return firmware / temperature / connectivity telemetry."""
    drv = (driver or "sim").strip().lower()

    if drv in ("sim", "manual"):
        label = "Ready (Manual / Any Slicer)" if drv == "manual" else "Ready (Simulator)"
        detail = (
            "Manual Slicer mode active - download ready-to-slice .ZIP STL bundles in Fulfillment & slice in Anycubic Slicer Next, OrcaSlicer, PrusaSlicer, or Bambu Studio."
            if drv == "manual"
            else "Local print-queue simulator ready - paid orders write STL + manifest to print-queue/."
        )
        return {
            "ok": True,
            "driver": drv,
            "state": label,
            "details": detail,
        }

    if drv == "anycubic_lan":
        raw_ep = (endpoint or "").strip()
        if not raw_ep:
            return {
                "ok": False,
                "driver": "anycubic_lan",
                "error": "Anycubic LAN Mode requires Printer IP or local URL (e.g. 192.168.1.55 or http://192.168.1.55:8080).",
            }
        host = _parse_host(raw_ep)
        # Try local Anycubic LAN HTTP status endpoint first if URL/port is reachable, else probe LAN MQTT 8883/1883
        http_base = raw_ep.rstrip("/") if raw_ep.startswith(("http://", "https://")) else f"http://{raw_ep}"
        try:
            headers = {"Accept": "application/json"}
            if api_key or bambu_access_code:
                headers["X-Api-Key"] = api_key or bambu_access_code
            req = urlrequest.Request(f"{http_base}/api/info", headers=headers)
            with urlrequest.urlopen(req, timeout=5) as resp:
                info = json.loads(resp.read().decode("utf-8", errors="replace") or "{}")
            model_name = info.get("model") or info.get("printer") or "Anycubic Kobra LAN"
            return {
                "ok": True,
                "driver": "anycubic_lan",
                "state": "Online (Anycubic LAN)",
                "details": f"{model_name} verified on {http_base}" + (f" · SN {bambu_serial}" if bambu_serial else ""),
            }
        except Exception:
            pass
        for port in (8883, 1883):
            try:
                with socket.create_connection((host, port), timeout=5):
                    return {
                        "ok": True,
                        "driver": "anycubic_lan",
                        "state": "Online (Anycubic LAN MQTT)",
                        "details": f"Anycubic LAN MQTT port {port} reachable on {host}"
                        + (f" · SN {bambu_serial}" if bambu_serial else "")
                        + " (Tip: for full Fluidd/Mainsail control on Kobra 2 Pro/3/S1, Rinkhals also works via Klipper/Moonraker).",
                    }
            except Exception:
                continue
        return {
            "ok": False,
            "driver": "anycubic_lan",
            "error": f"Anycubic LAN unreachable on {host} (tried HTTP /api/info and MQTT ports 8883/1883). Enable LAN Mode on the Kobra screen or switch to Manual / Any Slicer.",
        }

    if drv == "prusalink":
        if not endpoint or not api_key:
            return {
                "ok": False,
                "driver": "prusalink",
                "error": "PrusaLink requires Printer URL (e.g. http://192.168.1.60) and PrusaLink API Key.",
            }
        base = endpoint.rstrip("/")
        headers = {"X-Api-Key": api_key, "Accept": "application/json"}
        try:
            req = urlrequest.Request(f"{base}/api/v1/info", headers=headers)
            with urlrequest.urlopen(req, timeout=6) as resp:
                info = json.loads(resp.read().decode("utf-8", errors="replace") or "{}")
            printer_state = "IDLE"
            temps = {}
            try:
                sreq = urlrequest.Request(f"{base}/api/v1/status", headers=headers)
                with urlrequest.urlopen(sreq, timeout=6) as sresp:
                    sdata = json.loads(sresp.read().decode("utf-8", errors="replace") or "{}")
                    pr = sdata.get("printer") or {}
                    printer_state = pr.get("state") or "IDLE"
                    if "temp_nozzle" in pr:
                        temps["nozzle_c"] = pr.get("temp_nozzle")
                    if "temp_bed" in pr:
                        temps["bed_c"] = pr.get("temp_bed")
            except Exception:
                pass
            name = info.get("name") or info.get("hostname") or "PrusaLink"
            return {
                "ok": True,
                "driver": "prusalink",
                "state": printer_state,
                "temps": temps,
                "details": f"PrusaLink {name} (SN {info.get('serial', 'n/a')}) · {printer_state}",
            }
        except Exception as exc:
            return {"ok": False, "driver": "prusalink", "error": f"PrusaLink error: {exc}"}

    if drv == "bambu":
        host = _parse_host(endpoint)
        if not host or not bambu_access_code:
            return {
                "ok": False,
                "driver": "bambu",
                "error": "Bambu Lab LAN mode requires Printer IP/Host and 8-digit LAN Access Code.",
            }
        try:
            sock = _bambu_mqtt_connect(host, bambu_access_code, timeout=6)
            sock.sendall(bytes([0xE0, 0x00]))
            sock.close()
            # Also verify FTPS port 990 login
            ftp = _ImplicitFTP_TLS()
            ftp.connect(host=host, port=990, timeout=6)
            ftp.login(user="bblp", passwd=bambu_access_code)
            ftp.quit()
            return {
                "ok": True,
                "driver": "bambu",
                "state": "Online (LAN Mode)",
                "details": f"Bambu MQTT (8883) + FTPS (990) verified on {host}"
                + (f" · SN {bambu_serial}" if bambu_serial else ""),
            }
        except Exception as exc:
            return {"ok": False, "driver": "bambu", "error": f"Bambu LAN unreachable: {exc}"}

    if drv == "octoprint":
        if not endpoint or not api_key:
            return {
                "ok": False,
                "driver": "octoprint",
                "error": "OctoPrint requires Endpoint URL (e.g. http://octopi.local) and API Key.",
            }
        base = endpoint.rstrip("/")
        try:
            req = urlrequest.Request(
                f"{base}/api/version",
                headers={"X-Api-Key": api_key, "Accept": "application/json"},
            )
            with urlrequest.urlopen(req, timeout=6) as resp:
                ver = json.loads(resp.read().decode("utf-8"))
            printer_state = "Connected"
            temps = {}
            try:
                preq = urlrequest.Request(
                    f"{base}/api/printer",
                    headers={"X-Api-Key": api_key, "Accept": "application/json"},
                )
                with urlrequest.urlopen(preq, timeout=6) as presp:
                    pdata = json.loads(presp.read().decode("utf-8"))
                    printer_state = pdata.get("state", {}).get("text", "Operational")
                    t = pdata.get("temperature", {})
                    if "tool0" in t:
                        temps["nozzle_c"] = t["tool0"].get("actual")
                    if "bed" in t:
                        temps["bed_c"] = t["bed"].get("actual")
            except Exception:
                pass
            return {
                "ok": True,
                "driver": "octoprint",
                "state": printer_state,
                "temps": temps,
                "details": f"OctoPrint {ver.get('server', '')} · {printer_state}",
            }
        except Exception as exc:
            return {"ok": False, "driver": "octoprint", "error": f"OctoPrint error: {exc}"}

    if drv == "moonraker":
        if not endpoint:
            return {
                "ok": False,
                "driver": "moonraker",
                "error": "Moonraker requires Endpoint URL (e.g. http://mainsailos.local).",
            }
        base = endpoint.rstrip("/")
        headers = {"Accept": "application/json"}
        if api_key:
            headers["X-Api-Key"] = api_key
        try:
            req = urlrequest.Request(f"{base}/printer/info", headers=headers)
            with urlrequest.urlopen(req, timeout=6) as resp:
                info = json.loads(resp.read().decode("utf-8")).get("result", {})
            return {
                "ok": True,
                "driver": "moonraker",
                "state": info.get("state", "ready"),
                "details": f"Klipper {info.get('software_version', '')} · {info.get('state', 'ready')}",
            }
        except Exception as exc:
            return {"ok": False, "driver": "moonraker", "error": f"Moonraker error: {exc}"}

    return {"ok": False, "driver": drv, "error": f"Unsupported printer driver: {drv}"}


# ---------------------------------------------------------------------------
# Multipart Upload Helper & Print Dispatch
# ---------------------------------------------------------------------------


def _multipart_encode(
    field_name: str,
    filename: str,
    data: bytes,
    extra_fields: Optional[Dict[str, str]] = None,
) -> Tuple[str, bytes]:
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
    artifact_path: Path,
    driver: str = "sim",
    endpoint: str = "",
    api_key: str = "",
    bambu_serial: str = "",
    bambu_access_code: str = "",
    queue_dir: Optional[Path] = None,
) -> Dict[str, Any]:
    """Send a paid 3D print job (.3mf / .gcode / .stl) to the configured printer backend."""
    drv = (driver or "sim").strip().lower()
    job_filename = f"{order['order_id']}_{artifact_path.name}"
    raw_bytes = artifact_path.read_bytes()

    if drv == "bambu":
        host = _parse_host(endpoint)
        if not host or not bambu_serial or not bambu_access_code:
            raise ValueError("Bambu LAN dispatch requires printer IP, serial number, and LAN access code.")
        remote_path = _bambu_upload_ftps(host, bambu_access_code, job_filename, raw_bytes)
        # Send official Bambu LAN MQTT project_file command if .3mf/.gcode
        mqtt_triggered = False
        if job_filename.lower().endswith((".3mf", ".gcode")):
            cmd = {
                "print": {
                    "sequence_id": str(int(time.time())),
                    "command": "project_file",
                    "param": "Metadata/plate_1.gcode",
                    "subtask_name": order["order_id"],
                    "url": f"ftp://{remote_path}",
                    "timelapse": False,
                    "bed_leveling": True,
                    "flow_cali": True,
                    "vibration_cali": False,
                    "layer_inspect": False,
                    "use_ams": False,
                }
            }
            _bambu_mqtt_publish(host, bambu_serial, bambu_access_code, cmd)
            mqtt_triggered = True
        return {
            "driver": "bambu",
            "print_job_id": f"bambu:{job_filename}",
            "remote_path": remote_path,
            "mqtt_started": mqtt_triggered,
        }

    if drv == "anycubic_lan":
        raw_ep = (endpoint or "").strip()
        if not raw_ep:
            raise ValueError("Anycubic LAN endpoint IP/URL is required.")
        is_gcode = job_filename.lower().endswith((".gcode", ".gco", ".g", ".3mf"))
        http_base = raw_ep.rstrip("/") if raw_ep.startswith(("http://", "https://")) else f"http://{raw_ep}"
        content_type, body = _multipart_encode(
            "file",
            job_filename,
            raw_bytes,
            {
                "print": "true" if is_gcode else "false",
                "serial": bambu_serial or "",
                "order_id": order["order_id"],
            },
        )
        headers = {"Content-Type": content_type}
        if api_key or bambu_access_code:
            headers["X-Api-Key"] = api_key or bambu_access_code
        req = urlrequest.Request(
            f"{http_base}/api/files/upload",
            data=body,
            headers=headers,
            method="POST",
        )
        with urlrequest.urlopen(req, timeout=20) as resp:
            raw = resp.read().decode("utf-8", errors="replace")
        return {
            "driver": "anycubic_lan",
            "print_job_id": f"anycubic:{job_filename}",
            "auto_started": is_gcode,
            "response": raw[:300],
        }

    if drv == "prusalink":
        if not endpoint or not api_key:
            raise ValueError("PrusaLink endpoint URL and API key are required.")
        is_gcode = job_filename.lower().endswith((".gcode", ".gco", ".g", ".bgcode"))
        headers = {
            "X-Api-Key": api_key,
            "Content-Type": "application/octet-stream",
            "Print-After-Upload": "?1" if is_gcode else "?0",
        }
        req = urlrequest.Request(
            f"{endpoint.rstrip('/')}/api/v1/files/usb/{job_filename}",
            data=raw_bytes,
            headers=headers,
            method="PUT",
        )
        with urlrequest.urlopen(req, timeout=20) as resp:
            raw = resp.read().decode("utf-8", errors="replace")
        return {
            "driver": "prusalink",
            "print_job_id": f"prusalink:{job_filename}",
            "auto_started": is_gcode,
            "response": raw[:300],
        }

    if drv == "octoprint":
        if not endpoint:
            raise ValueError("OctoPrint endpoint URL is required.")
        is_gcode = job_filename.lower().endswith((".gcode", ".gco", ".g"))
        content_type, body = _multipart_encode(
            "file",
            job_filename,
            raw_bytes,
            {"select": "true", "print": "true" if is_gcode else "false"},
        )
        req = urlrequest.Request(
            f"{endpoint.rstrip('/')}/api/files/local",
            data=body,
            headers={"Content-Type": content_type, "X-Api-Key": api_key},
            method="POST",
        )
        with urlrequest.urlopen(req, timeout=20) as resp:
            raw = resp.read().decode("utf-8", errors="replace")
        return {
            "driver": "octoprint",
            "print_job_id": f"octo:{job_filename}",
            "auto_started": is_gcode,
            "response": raw[:300],
        }

    if drv == "moonraker":
        if not endpoint:
            raise ValueError("Moonraker endpoint URL is required.")
        is_gcode = job_filename.lower().endswith((".gcode", ".gco", ".g"))
        content_type, body = _multipart_encode(
            "file", job_filename, raw_bytes, {"print": "true" if is_gcode else "false"}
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
            "auto_started": is_gcode,
            "response": raw[:300],
        }

    # Default: local simulator queue directory
    qdir = Path(queue_dir or Path("print-queue"))
    qdir.mkdir(parents=True, exist_ok=True)
    target = qdir / job_filename
    target.write_bytes(raw_bytes)
    manifest = qdir / f"{order['order_id']}.json"
    manifest.write_text(
        json.dumps(
            {
                "order_id": order["order_id"],
                "machine_id": order["machine_id"],
                "model_id": order["model_id"],
                "material": order["material"],
                "color": order.get("color", "obsidian"),
                "layer_height": order.get("layer_height", "0.20"),
                "infill_pct": order.get("infill_pct", 20),
                "supports": bool(order.get("supports")),
                "quantity": order["quantity"],
                "artifact_file": str(target),
                "dispatched_at": int(time.time()),
            },
            indent=2,
        ),
        encoding="utf-8",
    )
    return {
        "driver": "manual" if drv == "manual" else "sim",
        "print_job_id": f"{'manual' if drv == 'manual' else 'sim'}:{order['order_id']}",
        "queued_path": str(target),
    }


def _run_daemon(args: argparse.Namespace) -> None:
    hub = args.hub.rstrip("/")
    seen = set()
    print(f"[space-printer-bridge] Watching {hub} for machine_id={args.machine_id} (driver={args.driver})")
    probe = test_printer_connection(
        driver=args.driver,
        endpoint=args.endpoint,
        api_key=args.api_key,
        bambu_serial=args.bambu_serial,
        bambu_access_code=args.bambu_access_code,
    )
    print(f"[space-printer-bridge] Hardware check: {probe}")
    while True:
        try:
            url = f"{hub}/api/orders?machine_id={args.machine_id}"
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
                        order=order,
                        artifact_path=tmp,
                        driver=args.driver,
                        endpoint=args.endpoint,
                        api_key=args.api_key,
                        bambu_serial=args.bambu_serial,
                        bambu_access_code=args.bambu_access_code,
                    )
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
        time.sleep(args.poll_seconds)


def main() -> None:
    parser = argparse.ArgumentParser(description="Adosia Space Printer Live Hardware Bridge")
    parser.add_argument("--hub", default="http://127.0.0.1:8787")
    parser.add_argument("--machine-id", required=True)
    parser.add_argument("--driver", choices=["manual", "sim", "bambu", "anycubic_lan", "prusalink", "octoprint", "moonraker"], default="manual")
    parser.add_argument("--endpoint", default="", help="Printer IP (Bambu) or URL (OctoPrint/Moonraker)")
    parser.add_argument("--api-key", default="", help="OctoPrint or Moonraker API key")
    parser.add_argument("--bambu-serial", default="", help="Bambu Lab printer serial number")
    parser.add_argument("--bambu-access-code", default="", help="Bambu Lab 8-digit LAN access code")
    parser.add_argument("--poll-seconds", type=int, default=5)
    args = parser.parse_args()
    _run_daemon(args)


if __name__ == "__main__":
    main()
