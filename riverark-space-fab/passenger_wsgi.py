"""DreamHost Phusion Passenger WSGI entrypoint for Adosia Space Fab.

Place or symlink this file at ~/staging.adosia.io/passenger_wsgi.py (or point DreamHost
Passenger directly to this directory). Automatically activates ./venv if present.
"""

from __future__ import annotations

import os
import sys
from pathlib import Path

APP_ROOT = Path(__file__).resolve().parent

# DreamHost Passenger Python virtualenv re-exec pattern (skipped when launched directly via Gunicorn)
if "gunicorn" not in os.path.basename(sys.argv[0]).lower():
    for venv_cand in (APP_ROOT / "venv" / "bin" / "python3", APP_ROOT.parent / "venv" / "bin" / "python3"):
        if venv_cand.is_file() and Path(sys.executable).resolve() != venv_cand.resolve():
            os.execl(str(venv_cand), str(venv_cand), *sys.argv)

if str(APP_ROOT) not in sys.path:
    sys.path.insert(0, str(APP_ROOT))

from spacefab.wsgi import create_wsgi_app  # noqa: E402

application = create_wsgi_app(
    data_dir=Path(os.environ.get("ADOSIA_DATA_DIR") or (APP_ROOT / "data")),
    models_dir=Path(os.environ.get("ADOSIA_MODELS_DIR") or (APP_ROOT / "models")),
)
