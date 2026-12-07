#!/usr/bin/env bash
set -euo pipefail

if [[ -n ${TTS_CONFIG:-} && $TTS_CONFIG != /* ]]; then
  export TTS_CONFIG="$PWD/$TTS_CONFIG"
fi

script_directory="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")" && pwd)"
cd "$script_directory/.."
tts_python="${TTS_PYTHON:-$PWD/.venv-tts/bin/python}"
if [[ ! -x "$tts_python" ]]; then
  echo "Set TTS_PYTHON to the tested Python interpreter, or install .venv-tts." >&2
  exit 1
fi

cabal build exe:palaver
palaver_binary="$(cabal list-bin exe:palaver)"
# Direct execution needs the data-file root normally supplied by cabal run.
# Keep the app as our direct child so cleanup can terminate and reap it.
export palaver_datadir="$PWD"
export PALAVER_TTS_TOKEN
PALAVER_TTS_TOKEN="$("$tts_python" -c 'import secrets; print(secrets.token_urlsafe(32))')"
export PALAVER_TTS_URL="http://127.0.0.1:8765"
export HF_HUB_OFFLINE=1

worker_pid=""
app_pid=""
cleanup() {
  trap - EXIT INT TERM
  if [[ -n "$app_pid" ]]; then
    kill "$app_pid" 2>/dev/null || true
    wait "$app_pid" 2>/dev/null || true
  fi
  if [[ -n "$worker_pid" ]]; then
    kill "$worker_pid" 2>/dev/null || true
    wait "$worker_pid" 2>/dev/null || true
  fi
}
trap cleanup EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

"$tts_python" -m workers.tts serve --config "${TTS_CONFIG:-workers/tts/config.json}" &
worker_pid=$!

"$tts_python" - "$worker_pid" <<'PY'
import json
import os
import sys
import time
import urllib.request
from urllib.error import URLError

pid = int(sys.argv[1])
deadline = time.monotonic() + 300
opener = urllib.request.build_opener(urllib.request.ProxyHandler({}))
request = urllib.request.Request(
    os.environ["PALAVER_TTS_URL"] + "/health",
    headers={"Authorization": "Bearer " + os.environ["PALAVER_TTS_TOKEN"]},
)
while time.monotonic() < deadline:
    try:
        os.kill(pid, 0)
    except ProcessLookupError:
        sys.exit("Speech worker exited during startup; see its setup error above.")
    try:
        with opener.open(request, timeout=2) as response:
            health = json.loads(response.read(8193))
        if health.get("schema_version") == 1 and health.get("ready") is True:
            break
    except (URLError, TimeoutError, ValueError):
        pass
    time.sleep(1)
else:
    sys.exit("Speech worker did not become ready within five minutes.")
PY

"$palaver_binary" &
app_pid=$!
wait "$app_pid"
