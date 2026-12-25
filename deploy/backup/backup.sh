#!/bin/bash
# Save the database and the uploaded files together, and delete the old backups.
#
#   bash deploy/backup/backup.sh /folder/of/the/backups
#
# The folder must be on another machine (for example a network drive), or be copied to
# one. It must already exist: if the drive is not connected, the backup stops with an
# error instead of filling the disk of the server.
set -euo pipefail
KEEP_DAYS=30

folder="$(cd "${1:?Give the folder of the backups.}" && pwd)"
cd "$(dirname "$0")/../.."
umask 077 # the backups contain emails: only this user can read them

name="ccfatigue_$(date +%Y-%m-%d_%H-%M-%S)"
partial="$folder/partial_$name"
mkdir "$partial"
trap 'rm -rf "$partial"' EXIT

# The database is first: a file is always written before its row in the database, so
# all the files of this copy will be in the archive.
docker compose exec -T database sh -c \
  'pg_dump -U "$POSTGRES_USER" -d "${POSTGRES_DB:-$POSTGRES_USER}" -Fc' \
  > "$partial/database.dump"

# 1 means that somebody changed an upload during the copy, which is normal.
docker compose exec -T backend tar -C /storage -czf - . > "$partial/storage.tar.gz" ||
  [ $? -eq 1 ]

# Read the two files again: an unreadable backup is worse than an error message.
docker compose exec -T database pg_restore --list \
  < "$partial/database.dump" > /dev/null
tar -tzf "$partial/storage.tar.gz" > /dev/null

mv "$partial" "$folder/$name"
# Only after a good backup, so the old ones stay if the new ones fail.
find "$folder" -maxdepth 1 -type d -name 'ccfatigue_20*' -mtime "+$KEEP_DAYS" \
  -exec rm -rf {} +
echo "Backup done: $folder/$name"
