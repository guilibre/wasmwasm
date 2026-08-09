#!/usr/bin/env bash

set -euo pipefail

if [ $# -ne 1 ]; then
    echo "Usage: ./deploy_backend.bash user@server-ip" >&2
    exit 1
fi

TARGET=$1
REMOTE_DIR=${REMOTE_DIR:-backwasm}
WALLET=vendor/wallet

fail() {
    echo "Error: $1" >&2
    exit 1
}

cd "$(dirname "${BASH_SOURCE[0]}")/backend"

[ -f .env.production ] || fail "backend/.env.production not found. Copy .env.production.example and fill it in."
[ -f "$WALLET/tnsnames.ora" ] || fail "backend/vendor/wallet/tnsnames.ora not found. Extract the wallet zip into backend/vendor/wallet."

while IFS= read -r line || [ -n "$line" ]; do
    line=${line%$'\r'}
    if [[ $line =~ ^([A-Za-z_][A-Za-z0-9_]*)=(.*)$ ]]; then
        export "${BASH_REMATCH[1]}=${BASH_REMATCH[2]}"
    fi
done < .env.production

for name in DB_TNS_ALIAS DB_USER DB_PASSWORD JWT_SECRET FRONTEND_ORIGIN DOMAIN; do
    [ -n "${!name:-}" ] || fail "$name is empty in backend/.env.production."
done
[[ $DB_PASSWORD =~ ^[A-Za-z0-9]+$ ]] || fail "DB_PASSWORD must contain only letters and numbers."
grep -qi "^[[:space:]]*$DB_TNS_ALIAS[[:space:]]*=" "$WALLET/tnsnames.ora" ||
    fail "$DB_TNS_ALIAS is not in $WALLET/tnsnames.ora."

echo "==> Checking the server"
ssh "$TARGET" REMOTE_DIR="$REMOTE_DIR" bash -s <<'REMOTE'
set -euo pipefail
if [ "$(uname -m)" != x86_64 ]; then
    echo "The server must be x86_64, but it is $(uname -m)." >&2
    exit 1
fi
if ! docker compose version > /dev/null 2>&1 || ! docker info > /dev/null 2>&1; then
    echo "Docker is missing or this user cannot use it. Run server_setup.bash first." >&2
    exit 1
fi
mkdir -p "$REMOTE_DIR/vendor"
expected=$(cd "$REMOTE_DIR" && pwd -P)
current=$(docker ps --filter publish=443 --format '{{.Label "com.docker.compose.project.working_dir"}}' | head -n 1)
if [ -n "$current" ] && [ "$current" != "$expected" ]; then
    echo "Another deployment is running in $current. Run again with REMOTE_DIR=$current." >&2
    exit 1
fi
REMOTE

echo "==> Building the images"
sed -i 's|?/network/admin|/opt/oracle/wallet|' "$WALLET/sqlnet.ora"
docker build -t backwasm:latest .
docker build -t backwasm-migrate:latest db

echo "==> Running migrations"
docker run --rm --user root --entrypoint bash \
    -e TNS_ADMIN=/opt/oracle/wallet -e DB_TNS_ALIAS -e DB_USER -e DB_PASSWORD \
    -v "$PWD/$WALLET:/opt/oracle/wallet:ro" -v "$PWD/db:/opt/backwasm/db:ro" \
    backwasm-migrate:latest /opt/backwasm/db/migrate.sh

echo "==> Sending files"
docker save backwasm:latest | gzip | ssh "$TARGET" 'gunzip | docker load'
scp -q docker-compose.yml Caddyfile "$TARGET:$REMOTE_DIR/"
scp -q -r "$WALLET" "$TARGET:$REMOTE_DIR/vendor/"
scp -q -p .env.production "$TARGET:$REMOTE_DIR/.env"

echo "==> Starting"
ssh "$TARGET" "cd '$REMOTE_DIR' && chmod 600 .env && docker compose up -d --remove-orphans"

for _ in {1..20}; do
    if curl -fsS -m 10 "https://$DOMAIN/public/patches" > /dev/null 2>&1; then
        echo "Backend is online: https://$DOMAIN"
        exit 0
    fi
    sleep 3
done

ssh "$TARGET" "cd '$REMOTE_DIR' && docker compose logs --tail 40" || true
fail "the backend did not answer at https://$DOMAIN/public/patches."
