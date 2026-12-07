#!/usr/bin/env bash
set -euo pipefail

repo="$(cd -- "$(dirname -- "$0")/.." && pwd)"
exporter="$1"
[[ $exporter == /* ]] || exporter="$PWD/$exporter"
export GF_BUILD_DIR
GF_BUILD_DIR="$(cd -- "${GF_BUILD_DIR:-$repo/build/gf}" && pwd)"
export palaver_datadir="$repo"
caller="$(mktemp -d)"
trap 'rm -rf -- "$caller"' EXIT
cd "$caller"
export TTS_CONFIG="voice setup/test voices.json"
mkdir "voice setup" bin
printf '%s\n' '{"schema_version":1,"voices":{"fi":"reference.wav"}}' > "$TTS_CONFIG"

"$exporter" --output manifest.jsonl
python3 - <<'PY'
import json
from pathlib import Path

languages = {json.loads(row)["language"] for row in Path("manifest.jsonl").read_text().splitlines()}
if languages != {"fi"}:
    raise SystemExit(f"Expected the configured Finnish voice, got {languages}")
PY

# Run the real launcher, substituting the model worker and app. The readiness
# handshake waits until the worker has recorded the config argument.
export TTS_FIXTURE="$caller"
export PATH="$caller/bin:$PATH"
export TTS_PYTHON="$caller/bin/worker"
mkfifo ready
cat > bin/cabal <<'CABAL'
#!/usr/bin/env bash
case "$1" in
  build) exit 0 ;;
  list-bin) type -P true ;;
  *) exit 1 ;;
esac
CABAL
cat > bin/worker <<'WORKER'
#!/usr/bin/env bash
set -eu
case "$1" in
  -c) echo test-token ;;
  -m)
    [[ $# == 5 && $2 == workers.tts && $3 == serve && $4 == --config && -r $5 ]]
    printf '%s\n' "$5" > "$TTS_FIXTURE/argument"
    echo ready > "$TTS_FIXTURE/ready" ;;
  -) read -rt 5 line <> "$TTS_FIXTURE/ready" && [[ $line == ready ]] ;;
  *) exit 1 ;;
esac
WORKER
chmod +x bin/*
bash "$repo/scripts/run-with-tts.sh"
[[ $(cat argument) == "$caller/$TTS_CONFIG" ]]
