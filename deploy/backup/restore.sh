#!/bin/bash
# Put a backup back. It REPLACES the current database and the current files.
#
#   bash deploy/backup/restore.sh /folder/of/the/backups/ccfatigue_2026-12-31_03-00-00
set -euo pipefail

backup="$(cd "${1:?Give the folder of one backup.}" && pwd)"
cd "$(dirname "$0")/../.."

# Check the backup before we delete anything.
docker compose up -d database
# "< /dev/null": without it, Docker takes the answer to the question below.
until docker compose exec -T database sh -c 'pg_isready -q -U "$POSTGRES_USER"' \
  < /dev/null; do
  sleep 1
done
docker compose exec -T database pg_restore --list \
  < "$backup/database.dump" > /dev/null
tar -tzf "$backup/storage.tar.gz" > /dev/null

echo "This replaces the current database and files with $backup"
read -r -p "Write yes to continue: " answer
[ "$answer" = "yes" ] || exit 1

docker compose stop backend
docker compose exec -T database sh -c '
  database="${POSTGRES_DB:-$POSTGRES_USER}"
  dropdb -U "$POSTGRES_USER" --force --if-exists --maintenance-db=template1 "$database"
  createdb -U "$POSTGRES_USER" --maintenance-db=template1 "$database"' < /dev/null
docker compose exec -T database sh -c \
  'pg_restore -U "$POSTGRES_USER" -d "${POSTGRES_DB:-$POSTGRES_USER}" --exit-on-error' \
  < "$backup/database.dump"
docker compose run --rm -T --no-deps backend \
  sh -c 'find /storage -mindepth 1 -delete && tar -C /storage -xzf -' \
  < "$backup/storage.tar.gz"
docker compose up -d backend
echo "The backup is restored."
