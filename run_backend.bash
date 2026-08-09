#!/usr/bin/env bash

set -euo pipefail

JOBS=${1:-0}

cd "$(dirname "${BASH_SOURCE[0]}")/backend"

if [ ! -f .env ]; then
    echo "backend/.env not found. Copy backend/.env.example to backend/.env and fill it in." >&2
    exit 1
fi

while IFS= read -r line || [ -n "$line" ]; do
    line=${line%$'\r'}
    if [[ $line =~ ^[[:space:]]*([A-Za-z_][A-Za-z0-9_]*)=(.*)$ ]]; then
        name=${BASH_REMATCH[1]}
        value=${BASH_REMATCH[2]}
        if [[ $value =~ ^\"(.*)\"$ || $value =~ ^\'(.*)\'$ ]]; then
            value=${BASH_REMATCH[1]}
        fi
        export "$name=$value"
    fi
done < .env

USES_LOCAL_DB=false
if [[ ${DB_CONNECT_STRING:-} =~ ^(//)?(localhost|127\.0\.0\.1)[:/] ]]; then
    USES_LOCAL_DB=true
fi

if $USES_LOCAL_DB; then
    if command -v docker > /dev/null; then
        COMPOSE=(docker compose -f docker-compose.dev.yml)
    elif command -v podman > /dev/null; then
        COMPOSE=(podman compose -f docker-compose.dev.yml)
    else
        echo "docker or podman is required to run the local database." >&2
        exit 1
    fi
    "${COMPOSE[@]}" up -d --build oracle-dev
else
    echo "DB_CONNECT_STRING is not local: skipping database startup and migrations."
fi

if [ ! -f build/CMakeCache.txt ]; then
    cmake -S . -B build -DCMAKE_BUILD_TYPE=Release
fi

if [ "$JOBS" -gt 0 ]; then
    cmake --build build --parallel "$JOBS"
else
    cmake --build build
fi

if $USES_LOCAL_DB; then
    "${COMPOSE[@]}" exec -T oracle-dev bash /opt/backwasm/db/migrate.sh < /dev/null
fi

exec ./build/backwasm
