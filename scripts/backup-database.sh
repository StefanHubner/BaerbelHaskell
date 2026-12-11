#!/usr/bin/env bash
# Writes today's SQL dump into the directory; dumps older than two weeks go once it is complete.
set -euo pipefail
database=$1
directory=$2
dump="$directory/baerbel-$(date +%F).sql"
pg_dump --dbname="$database" --file="$dump.part"
mv -- "$dump.part" "$dump"
find "$directory" -name 'baerbel-*.sql' -mtime +14 -delete
