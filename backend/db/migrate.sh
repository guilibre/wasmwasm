#!/bin/bash
set -euo pipefail

export NLS_LANG=AMERICAN_AMERICA.AL32UTF8

MIGRATIONS_DIR="$(dirname "${BASH_SOURCE[0]}")/migrations"
SETUP_MARKER="$ORACLE_BASE/oradata/.backwasm_setup_done"
TIMEOUT_SECONDS=${MIGRATE_TIMEOUT_SECONDS:-900}

connect() {
    if [ -n "${DB_TNS_ALIAS:-}" ]; then
        sqlplus -s -L "$DB_USER/\"$DB_PASSWORD\"@$DB_TNS_ALIAS"
    else
        sqlplus -s -L / as sysdba
    fi
}

run_sql() {
    {
        cat <<'SQL'
WHENEVER OSERROR EXIT FAILURE
WHENEVER SQLERROR EXIT FAILURE
SET DEFINE OFF HEADING OFF FEEDBACK OFF PAGESIZE 0
SQL
        if [ -z "${DB_TNS_ALIAS:-}" ]; then
            echo "ALTER SESSION SET CONTAINER = FREEPDB1;"
        fi
        echo "ALTER SESSION SET CURRENT_SCHEMA = backwasm;"
        cat
        printf '\nEXIT SUCCESS\n'
    } | connect
}

is_open() {
    run_sql 2> /dev/null <<< "SELECT open_mode FROM v\$pdbs WHERE name = 'FREEPDB1';" |
        grep -q "READ WRITE"
}

if [ -z "${DB_TNS_ALIAS:-}" ]; then
    echo "Waiting for the database..."
    until [ -f "$SETUP_MARKER" ] && is_open; do
        if [ "$SECONDS" -ge "$TIMEOUT_SECONDS" ]; then
            echo "The database was not ready after ${TIMEOUT_SECONDS}s. Check the oracle-dev container logs." >&2
            exit 1
        fi
        sleep 2
    done
fi

run_sql <<'SQL'
DECLARE
    ledger_count NUMBER;
    table_count NUMBER;
    credit_count NUMBER;
BEGIN
    SELECT COUNT(*) INTO ledger_count FROM all_tables
    WHERE owner = 'BACKWASM' AND table_name = 'SCHEMA_MIGRATIONS';
    IF ledger_count = 0 THEN
        SELECT COUNT(*) INTO table_count FROM all_tables
        WHERE owner = 'BACKWASM' AND table_name = 'PATCHES';
        SELECT COUNT(*) INTO credit_count FROM all_tab_columns
        WHERE owner = 'BACKWASM' AND table_name = 'PATCHES'
        AND column_name = 'ORIGIN_OWNER';
        EXECUTE IMMEDIATE 'CREATE TABLE schema_migrations (
            version VARCHAR2(100) PRIMARY KEY,
            applied_at TIMESTAMP DEFAULT SYS_EXTRACT_UTC(SYSTIMESTAMP) NOT NULL
        )';
        IF table_count > 0 THEN
            EXECUTE IMMEDIATE
                'INSERT INTO schema_migrations (version) VALUES (''001_schema'')';
        END IF;
        IF credit_count > 0 THEN
            EXECUTE IMMEDIATE
                'INSERT INTO schema_migrations (version) VALUES (''002_patch_credits'')';
        END IF;
        COMMIT;
    END IF;
END;
/
SQL

applied=$(run_sql <<< 'SELECT version FROM schema_migrations;' | tr -d ' \t\r')

for file in "$MIGRATIONS_DIR"/*.sql; do
    version=$(basename "$file" .sql)
    if [[ ! $version =~ ^[0-9]{3}_[a-z0-9_]+$ ]]; then
        echo "Invalid migration name: $file" >&2
        exit 1
    fi
    if grep -Fxq "$version" <<< "$applied"; then
        continue
    fi
    echo "Applying migration $version"
    if ! run_sql <<SQL
@$file
INSERT INTO schema_migrations (version) VALUES ('$version');
COMMIT;
SQL
    then
        echo "Migration $version failed." >&2
        exit 1
    fi
done

echo "Database is up to date."
