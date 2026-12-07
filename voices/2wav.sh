#!/usr/bin/env bash
set -euo pipefail

if (( $# < 2 || $# > 3 )); then
    echo "Usage: $0 <input-file> <start-time> [output.wav]" >&2
    exit 1
fi

input="$1"
start="$2"
output="${3:-clip.wav}"

ffmpeg -hide_banner -n \
    -ss "$start" \
    -i "$input" \
    -t 10 \
    -map 0:a:0 \
    -ac 1 \
    -c:a pcm_s16le \
    -f wav \
    "$output"
