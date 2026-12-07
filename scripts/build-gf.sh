#!/usr/bin/env bash
set -euo pipefail

: "${GF:?Set GF to a GF 3.12 executable}"
if ! command -v "$GF" >/dev/null; then
  printf 'GF is not an executable: %s\n' "$GF" >&2
  exit 1
fi
RGL_DIR=${RGL_DIR:-"$HOME/code/gf-rgl"}
if [ ! -f "$RGL_DIR/src/api/Syntax.gf" ]; then
  printf 'RGL_DIR must name an RGL source checkout: %s\n' "$RGL_DIR" >&2
  exit 1
fi
GF_BUILD_DIR=${GF_BUILD_DIR:-build/gf}
GFO_DIR=${GFO_DIR:-build/gfo}

# All grammars share the GFO cache, so only one build may run at a time.
# The kernel releases the lock when this script and its children exit.
mkdir -p build "$GF_BUILD_DIR" "$GFO_DIR"
exec 9>build/gf.lock
if command -v flock >/dev/null; then lock_build() { flock -n 9; }
else lock_build() { lockf -s -t 0 9; }
fi
if ! lock_build; then
  printf 'Another GF build is running (build/gf.lock is locked).\n' >&2
  exit 1
fi

# GF checks the PGF's timestamp but does not track its list of concretes.
# Keep the GFO cache and link the declared sources into a fresh directory.
pgf_stage=$(mktemp -d "$GF_BUILD_DIR/.pgf.XXXXXXXX")
trap 'rm -rf "$pgf_stage"' EXIT

# Compile only the transitive dependencies of the declared application
# modules, caching them in GFO_DIR. Do not mix a checkout's sources with a
# potentially older RGL distribution from dist/.
GF_PATHS=(
  "gf"
  "gf/Shared"
  "gf/Learning"
  "gf/Interlinear"
  "$RGL_DIR/src/abstract"
  "$RGL_DIR/src/api"
  "$RGL_DIR/src/common"
  "$RGL_DIR/src/english"
  "$RGL_DIR/src/german"
  "$RGL_DIR/src/scandinavian"
  "$RGL_DIR/src/swedish"
  "$RGL_DIR/src/finnish"
  "$RGL_DIR/src/chinese"
  "$RGL_DIR/src/czech"
  "$RGL_DIR/src/french"
  "$RGL_DIR/src/romance"
  "$RGL_DIR/src/prelude"
)

IFS=:
GF_PATH="${GF_PATHS[*]}"
unset IFS
if [ -n "${GF_LIB_PATH:-}" ]; then GF_PATH="$GF_PATH:$GF_LIB_PATH"; fi

build_pgf() {
  local grammar_name=$1
  local sources_file=$2
  local sources=()

  while IFS= read -r source_file || [ -n "$source_file" ]; do
    case "$source_file" in
      ""|\#*) continue ;;
      *) sources+=("$source_file") ;;
    esac
  done < "$sources_file"

  if [ "${#sources[@]}" -eq 0 ]; then
    printf 'No GF sources declared in %s\n' "$sources_file" >&2
    exit 1
  fi

  # Release compiler intermediates between story concretes. Their RGL records
  # are substantially larger than the learning grammar; linking the cached GFOs
  # afterward avoids retaining all nine source compilations in one process.
  if [ "$grammar_name" = PalaverStories ]; then
    for source_file in "${sources[@]}"; do
      "$GF" --quiet --batch -c --gfo-dir="$GFO_DIR" --path="$GF_PATH" "$source_file"
    done
  fi

  "$GF" --quiet \
    --gfo-dir="$GFO_DIR" \
    --path="$GF_PATH" \
    --make \
    --output-dir="$pgf_stage" \
    --name="$grammar_name" \
    "${sources[@]}"
}

case "${1:-}" in
  --everyday)
    build_pgf PalaverEveryday gf/everyday-gf-sources.txt
    ;;
  --response)
    build_pgf PalaverResponse gf/response-gf-sources.txt
    ;;
  --address)
    build_pgf PalaverAddress gf/address-gf-sources.txt
    ;;
  --stories)
    build_pgf PalaverStories gf/story-gf-sources.txt
    ;;
  "")
    build_pgf PalaverLexicon gf/learning-gf-sources.txt
    build_pgf PalaverResponse gf/response-gf-sources.txt
    build_pgf PalaverAddress gf/address-gf-sources.txt
    build_pgf PalaverEveryday gf/everyday-gf-sources.txt
    build_pgf PalaverStories gf/story-gf-sources.txt
    ;;
  *) printf 'Usage: %s [--response|--address|--everyday|--stories]\n' "$0" >&2; exit 2 ;;
esac

for pgf in "$pgf_stage"/*.pgf; do
  mv "$pgf" "$GF_BUILD_DIR/"
  printf 'Wrote %s/%s\n' "$GF_BUILD_DIR" "${pgf##*/}"
done
