#!/usr/bin/env bash
set -euo pipefail

pgf_dir=${GF_BUILD_DIR:-build/gf}
gfo_dir=${GFO_DIR:-build/gfo}
tmp_dir=$(mktemp -d)
trap 'rm -rf "$tmp_dir"' EXIT

# Reproduce an upgrade with all modules cached and a newer, English-only PGF.
"$GF" --quiet --make --gfo-dir="$gfo_dir" --path="$gfo_dir" \
  --output-dir="$tmp_dir" "$gfo_dir/PalaverAddressEng.gfo"
GF_BUILD_DIR="$tmp_dir" bash scripts/build-gf.sh --address
cmp "$pgf_dir/PalaverAddress.pgf" "$tmp_dir/PalaverAddress.pgf"
