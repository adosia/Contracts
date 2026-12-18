#!/usr/bin/env bash
# Deploy Adosia Space Fab + STL/Kit Catalog to DreamHost Managed VPS (Proxy Server + Gunicorn + systemd --user)
# Usage:
#   ./scripts/deploy_dreamhost.sh <ssh_user@ssh_host> [domain] [port]
# Example:
#   ./scripts/deploy_dreamhost.sh dh_abc123@vps12345.dreamhostps.com staging.adosia.io 8787

set -euo pipefail

if [ $# -lt 1 ]; then
  echo "Usage: $0 <ssh_user@ssh_host> [domain] [port]"
  exit 1
fi

REMOTE="$1"
SITE_DIR="${2:-staging.adosia.io}"
PORT="${3:-8787}"
SSH_KEY="${SSH_KEY:-$HOME/.ssh/spacefab_staging_ed25519}"
SSH_OPTS="-o StrictHostKeyChecking=accept-new"
if [ -f "$SSH_KEY" ]; then
  SSH_OPTS="$SSH_OPTS -i $SSH_KEY"
fi
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
APP_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"

echo "==> 1/5 Ensuring remote directories on $REMOTE:~/$SITE_DIR ..."
ssh $SSH_OPTS "$REMOTE" "mkdir -p ~/$SITE_DIR/data ~/$SITE_DIR/models ~/.config/systemd/user"

echo "==> 2/5 Syncing Space Fab application code ..."
rsync -az -e "ssh $SSH_OPTS" --delete \
  --exclude 'data/' \
  --exclude 'models/' \
  --exclude '.env' \
  --exclude 'venv/' \
  --exclude '__pycache__/' \
  --exclude '*.pyc' \
  --exclude '.git/' \
  "$APP_DIR/" "$REMOTE:~/$SITE_DIR/"

if [ -d "$APP_DIR/models" ]; then
  echo "==> 3/5 Syncing STL & multi-part kit catalog (models/) ..."
  rsync -az -e "ssh $SSH_OPTS" --info=progress2 "$APP_DIR/models/" "$REMOTE:~/$SITE_DIR/models/"
else
  echo "==> 3/5 No local models/ directory found; skipping model sync."
fi

echo "==> 4/5 Installing virtualenv + Gunicorn + systemd --user service on $REMOTE ..."
ssh $SSH_OPTS "$REMOTE" bash -s -- "$SITE_DIR" "$PORT" <<'REMOTE_EOF'
set -euo pipefail
SITE_DIR="$1"
PORT="$2"
APP_ROOT="$HOME/$SITE_DIR"
cd "$APP_ROOT"

if [ ! -d venv ]; then
  python3 -m venv venv
fi
./venv/bin/pip install --upgrade pip >/dev/null
./venv/bin/pip install -r requirements.txt gunicorn

if [ ! -f .env ]; then
  ADMIN_TOK="$(./venv/bin/python3 -c 'import secrets; print(secrets.token_hex(24))')"
  SESS_SEC="$(./venv/bin/python3 -c 'import secrets; print(secrets.token_hex(32))')"
  cat > .env <<EOF
ADOSIA_ENV=staging
ADOSIA_REQUIRE_AUTH=1
ADOSIA_REQUIRE_ONCHAIN_BOND=0
ADOSIA_BLOCK_PRIVATE_NET=1
ADOSIA_ADMIN_TOKEN=$ADMIN_TOK
ADOSIA_SESSION_SECRET=$SESS_SEC
CARDANO_PROVIDER=koios
CARDANO_NETWORK=preprod
SPACEFAB_DOMAIN=$SITE_DIR
EOF
  chmod 600 .env
  echo "Created fresh staging .env (ADOSIA_ADMIN_TOKEN=$ADMIN_TOK)"
fi

# Enable systemd user lingering so the service stays alive after SSH logout & reboot
loginctl enable-linger "$USER" 2>/dev/null || loginctl enable-linger 2>/dev/null || true

SVC_FILE="$HOME/.config/systemd/user/spacefab-staging.service"
cat > "$SVC_FILE" <<EOF
[Unit]
Description=Adosia Space Fab Staging ($SITE_DIR)
After=network.target

[Service]
WorkingDirectory=$APP_ROOT
Environment="PATH=$APP_ROOT/venv/bin:/usr/local/bin:/usr/bin:/bin"
ExecStart=$APP_ROOT/venv/bin/gunicorn --workers 2 --threads 4 --timeout 120 --bind 127.0.0.1:$PORT passenger_wsgi:application
ExecReload=/bin/kill -s HUP \$MAINPID
KillMode=mixed
TimeoutStopSec=5
Restart=on-failure
RestartSec=3

[Install]
WantedBy=default.target
EOF

systemctl --user daemon-reload
systemctl --user enable spacefab-staging.service
systemctl --user restart spacefab-staging.service
sleep 2
systemctl --user --no-pager status spacefab-staging.service || true
curl -fsS "http://127.0.0.1:$PORT/api/health" && echo ""
REMOTE_EOF

echo "==> 5/5 Checking public HTTPS health at https://$SITE_DIR/api/health ..."
curl -fsSL "https://$SITE_DIR/api/health" || echo "(Public HTTPS pending DreamHost Proxy Server / SSL setup - local 127.0.0.1:$PORT is live)"
