"""Zero-dependency WSGI adapter for DreamHost Phusion Passenger, Gunicorn, and uWSGI."""

from __future__ import annotations

import email.message
import io
import os
from http import HTTPStatus
from pathlib import Path
from typing import Any, Callable, Dict, Iterable, List, Optional, Tuple

from .cardano_bond import DEFAULT_ADA_USD
from .server import SpaceFabApp, make_handler


def load_dotenv_file(env_path: Path) -> None:
    """Load KEY=VALUE pairs from a .env file without overriding already-set environment variables."""
    if not env_path.is_file():
        return
    for raw_line in env_path.read_text(encoding="utf-8").splitlines():
        line = raw_line.strip()
        if not line or line.startswith("#") or "=" not in line:
            continue
        key, val = line.split("=", 1)
        key = key.strip()
        val = val.strip()
        if len(val) >= 2 and val[0] == val[-1] and val[0] in ("'", '"'):
            val = val[1:-1]
        if key and key not in os.environ:
            os.environ[key] = val


def _headers_from_environ(environ: Dict[str, Any]) -> email.message.Message:
    hdrs = email.message.Message()
    for k, v in environ.items():
        if not v:
            continue
        if k == "CONTENT_TYPE":
            hdrs["Content-Type"] = str(v)
        elif k == "CONTENT_LENGTH":
            hdrs["Content-Length"] = str(v)
        elif k.startswith("HTTP_"):
            name = "-".join(part.capitalize() for part in k[5:].split("_"))
            hdrs[name] = str(v)
    if "Host" not in hdrs and environ.get("SERVER_NAME"):
        host = str(environ["SERVER_NAME"])
        port = str(environ.get("SERVER_PORT") or "")
        scheme = str(environ.get("wsgi.url_scheme") or "http")
        if port and not ((scheme == "http" and port == "80") or (scheme == "https" and port == "443")):
            host = f"{host}:{port}"
        hdrs["Host"] = host
    if "X-Forwarded-Proto" not in hdrs and environ.get("wsgi.url_scheme"):
        hdrs["X-Forwarded-Proto"] = str(environ["wsgi.url_scheme"])
    return hdrs


def create_wsgi_app(
    data_dir: Optional[Path] = None,
    models_dir: Optional[Path] = None,
    ada_usd: Optional[float] = None,
    env_file: Optional[Path] = None,
) -> Callable[[Dict[str, Any], Callable[..., Any]], Iterable[bytes]]:
    """Build a PEP 3333 WSGI callable wrapping SpaceFabApp & its full HTTP Handler."""
    base_dir = Path(__file__).resolve().parent.parent
    if env_file:
        load_dotenv_file(Path(env_file))
    else:
        load_dotenv_file(base_dir / ".env")
        load_dotenv_file(base_dir.parent / ".env")

    resolved_data = Path(
        data_dir or os.environ.get("ADOSIA_DATA_DIR") or (base_dir / "data")
    ).resolve()
    resolved_models = Path(
        models_dir or os.environ.get("ADOSIA_MODELS_DIR") or (base_dir / "models")
    ).resolve()
    resolved_ada = float(ada_usd if ada_usd is not None else os.environ.get("ADOSIA_ADA_USD") or DEFAULT_ADA_USD)

    app = SpaceFabApp(data_dir=resolved_data, models_dir=resolved_models, ada_usd=resolved_ada)
    # Pre-warm default PETG/PLA catalog snapshots once at WSGI preload so all workers respond instantaneously
    if os.environ.get("ADOSIA_PREWARM_CATALOG", "1").strip().lower() not in ("0", "false", "no"):
        try:
            app.catalog._get_quoted_snapshot(material="PETG", layer_height="0.20", infill_pct=20, supports=False, quantity=1, shipping_method="usps_ground")
            app.catalog._get_quoted_snapshot(material="PLA", layer_height="0.20", infill_pct=20, supports=False, quantity=1, shipping_method="usps_ground")
        except Exception:
            pass
    base_handler_cls = make_handler(app)

    class _WSGIHandler(base_handler_cls):
        def __init__(self, environ: Dict[str, Any]):
            self.command = str(environ.get("REQUEST_METHOD") or "GET").upper()
            path_info = str(environ.get("PATH_INFO") or "/")
            qs = str(environ.get("QUERY_STRING") or "")
            self.path = f"{path_info}?{qs}" if qs else path_info
            self.request_version = str(environ.get("SERVER_PROTOCOL") or "HTTP/1.1")
            self.headers = _headers_from_environ(environ)
            remote_addr = str(environ.get("REMOTE_ADDR") or "127.0.0.1")
            remote_port = int(environ.get("REMOTE_PORT") or 0) if str(environ.get("REMOTE_PORT") or "").isdigit() else 0
            self.client_address = (remote_addr, remote_port)
            self.rfile = environ.get("wsgi.input") or io.BytesIO(b"")
            self.wfile = io.BytesIO()
            self._status_code = 200
            self._status_phrase = "OK"
            self._resp_headers: List[Tuple[str, str]] = []

        def send_response(self, code: int, message: Optional[str] = None) -> None:
            self._status_code = int(code)
            try:
                self._status_phrase = message or HTTPStatus(self._status_code).phrase
            except ValueError:
                self._status_phrase = message or "OK"

        def send_header(self, keyword: str, value: str) -> None:
            self._resp_headers.append((str(keyword), str(value)))

        def end_headers(self) -> None:
            return

        def send_error(self, code: int, message: Optional[str] = None, explain: Optional[str] = None) -> None:
            self.send_response(int(code), message)
            body = f"{int(code)} {self._status_phrase}".encode("utf-8")
            self.send_header("Content-Type", "text/plain; charset=utf-8")
            self.send_header("Content-Length", str(len(body)))
            self.wfile.write(body)

    def wsgi_application(environ: Dict[str, Any], start_response: Callable[..., Any]) -> Iterable[bytes]:
        handler = _WSGIHandler(environ)
        method = handler.command
        if method == "GET":
            handler.do_GET()
        elif method == "HEAD":
            handler.do_GET()
            handler.wfile = io.BytesIO()
        elif method == "POST":
            handler.do_POST()
        else:
            handler.send_error(HTTPStatus.METHOD_NOT_ALLOWED)

        body = handler.wfile.getvalue()
        status_str = f"{handler._status_code} {handler._status_phrase}"
        # Ensure Content-Length is present for WSGI servers
        has_cl = any(k.lower() == "content-length" for k, _ in handler._resp_headers)
        if not has_cl and method != "HEAD":
            handler._resp_headers.append(("Content-Length", str(len(body))))
        start_response(status_str, handler._resp_headers)
        return [body]

    wsgi_application.spacefab_app = app  # type: ignore[attr-defined]
    return wsgi_application
