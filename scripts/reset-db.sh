#!/usr/bin/env bash
set -euo pipefail
if [[ $# != 2 || $1 != --confirm ]]; then
  echo 'Reset requires --confirm followed by the database file path.' >&2
  echo 'Usage: scripts/reset-db.sh --confirm DATABASE_PATH' >&2
  echo 'This deletes the selected database and its SQLite sidecars.' >&2
  exit 1
fi
path=$2
if [[ -z $path || $path == :memory: || -d $path ]]; then
  echo 'Expected a database file path.' >&2
  exit 1
fi
rm -f -- "$path" "$path-wal" "$path-shm"
printf 'Reset %s. Palaver will create the current baseline on startup.\n' "$path"
