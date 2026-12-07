import argparse
import html
import json
import logging
import os
from pathlib import Path

from .engine import ROOT, load_cache
from .server import serve


def bake(cache, manifests, report):
    rows = []
    for manifest in manifests:
        with Path(manifest).open(encoding="utf-8") as source:
            for line_number, line in enumerate(source, 1):
                origin = f"{manifest}:{line_number}"
                try:
                    record = json.loads(line)
                    origin = record["id"]
                    if not isinstance(origin, str):
                        raise ValueError("id must be text")
                    wav, key, _ = cache.render(record["language"], record["text"])
                    rows.append((record, wav, key))
                except Exception as error:
                    raise RuntimeError(f"{origin}: {error}") from error
    report = Path(report).resolve()
    report.parent.mkdir(parents=True, exist_ok=True)
    with report.open("w", encoding="utf-8") as output:
        output.write('<!doctype html><html lang="en"><meta charset="utf-8">'
                     '<title>Palaver audio review</title><h1>Palaver audio review</h1>')
        for record, wav, key in rows:
            link = wav.resolve().as_uri()
            output.write(
                f'<section><h2>{html.escape(record["id"])}</h2>'
                f'<p lang="{html.escape(record["language"], quote=True)}">'
                f'{html.escape(record["text"])}</p><p>{html.escape(record["language"])}</p>'
                f'<audio controls src="{html.escape(link, quote=True)}"></audio>'
                f'<p><code>{key}</code></p></section>')
        output.write("</html>")


def main():
    parser = argparse.ArgumentParser(description="Palaver offline-asset speech worker")
    parser.add_argument("command", choices=("serve", "bake"))
    parser.add_argument("--config", default=os.environ.get("TTS_CONFIG") or str(ROOT / "workers/tts/config.json"))
    parser.add_argument("--manifest", action="append", default=[])
    parser.add_argument("--report", default="build/speech/review.html")
    args = parser.parse_args()
    if args.command == "bake" and not args.manifest:
        parser.error("bake requires at least one --manifest")
    token = os.environ.get("PALAVER_TTS_TOKEN", "")
    if args.command == "serve" and not token:
        parser.error("serve requires PALAVER_TTS_TOKEN")
    logging.basicConfig(level=logging.INFO)
    try:
        cache = load_cache(args.config)
        if args.command == "serve":
            serve(cache, token)
        else:
            bake(cache, args.manifest, args.report)
    except Exception as error:
        parser.exit(1, f"Speech worker failed: {error}\n")


if __name__ == "__main__":
    main()
