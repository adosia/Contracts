#!/usr/bin/env bash
# Deploy Adosia Space Fab + STL/Kit Catalog to DreamHost Shared/Managed VPS (Passenger WSGI)
# Usage:
#   ./scripts/deploy_dreamhost.sh <ssh_user@ssh_host> [remote_site_dir]
# Example:
#   ./scripts/deploy_dreamhost.sh dh_abc123@staging.adosia.io staging.adosia.io

set -euo pipefail

if [ $# -lt 1 ]; then
  echo "Usage: $0 <ssh_user@ssh_host> [remote_site_dir]"
  exit 1
fi

REMOTE="$1"
SITE_DIR="${2:-staging.adosia.io}"
SCRIPT_DIR="$(cd "$(dirname "$0")" && pwd)"
APP_DIR="$(cd "$SCRIPT_DIR/.." && pwd)"

echo "==> 1/5 Ensuring remote directories on $REMOTE:~/$SITE_DIR ..."
ssh "$REMOTE" "mkdir -p ~/$SITE_DIR/tmp ~/$SITE_DIR/public ~/$SITE_DIR/data ~/$SITE_DIR/models"

echo "==> 2/5 Syncing Space Fab application code ..."
rsync -az --delete \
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
  rsync -az --info=progress2 "$APP_DIR/models/" "$REMOTE:~/$SITE_DIR/models/"
else
  echo "==> 3/5 No local models/ directory found; skipping model sync."
fi

echo "==> 4/5 Setting up Python virtualenv & staging .env on remote ..."
ssh "$REMOTE" bash -s -- "$SITE_DIR" <<'REMOTE_EOF'
set -euo pipefail
SITE_DIR="$1"
cd ~/"$SITE_DIR"

if [ ! -d venv ]; then
  python3 -m venv venv
fi
./venv/bin/pip install --upgrade pip >/dev/null
./venv/bin/pip install -r requirements.txt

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

mkdir -p tmp public
touch tmp/restart.txt
echo "Passenger restart triggered (tmp/restart.txt)."
REMOTE_EOF

echo "==> 5/5 Verifying https://$SITE_DIR/api/health ..."
curl -fsSL "https://$SITE_DIR/api/health" || echo "(Health check pending DNS/SSL propagation - retry in 1-2 minutes)"
