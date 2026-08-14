#!/bin/bash

set -eu

MIGRATION_DIR="$PWD/db/migrations"

# migration管理テーブルを作成
docker run --rm \
    --env-file .env.local \
    postgres:18 \
    psql \
    -v ON_ERROR_STOP=1 \
    -c "
        CREATE TABLE IF NOT EXISTS schema_migrations (
            version VARCHAR(255) PRIMARY KEY,
            applied_at TIMESTAMPTZ NOT NULL DEFAULT CURRENT_TIMESTAMP
        );
    "

for file in "$MIGRATION_DIR"/*.sql; do

    version=$(basename "$file")

    applied=$(
        docker run --rm \
            --env-file .env.local \
            postgres:18 \
            psql \
            -tAc "
                SELECT 1
                FROM schema_migrations
                WHERE version = '$version';
            "
    )

    if [ "$applied" = "1" ]; then
        echo "Skip: $version"
        continue
    fi

    echo "Applying: $version"

    docker run --rm \
        --env-file .env.local \
        -v "$MIGRATION_DIR:/migrations:ro" \
        postgres:18 \
        psql \
        -v ON_ERROR_STOP=1 \
        -f "/migrations/$version"

    docker run --rm \
        --env-file .env.local \
        postgres:18 \
        psql \
        -v ON_ERROR_STOP=1 \
        -c "
            INSERT INTO schema_migrations(version)
            VALUES ('$version');
        "

done