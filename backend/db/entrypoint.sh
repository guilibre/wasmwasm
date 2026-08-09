#!/bin/bash
set -euo pipefail

MARKER="$ORACLE_BASE/oradata/.backwasm_setup_done"
START_SCRIPT="$ORACLE_BASE/startPrebuilt.sh"

if [ ! -f "$START_SCRIPT" ]; then
    START_SCRIPT="$ORACLE_BASE/$RUN_FILE"
fi

run_sql() {
    {
        cat <<'SQL'
WHENEVER OSERROR EXIT FAILURE
WHENEVER SQLERROR EXIT FAILURE
ALTER SESSION SET CONTAINER = FREEPDB1;
SQL
        cat
        printf '\nEXIT SUCCESS\n'
    } | sqlplus -s -L / as sysdba
}

is_open() {
    run_sql 2> /dev/null <<< "SELECT open_mode FROM v\$pdbs WHERE name = 'FREEPDB1';" |
        grep -q "READ WRITE"
}

setup() {
    until is_open; do
        sleep 2
    done
    for file in /opt/oracle/scripts/setup/*.sql; do
        if ! run_sql <<< "@$file"; then
            echo "Setup script $file failed." >&2
            return 1
        fi
    done
    touch "$MARKER"
    echo "Backwasm setup finished."
}

if [ ! -f "$MARKER" ]; then
    setup < /dev/null &
fi

exec "$START_SCRIPT"
