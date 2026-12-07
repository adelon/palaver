# Palaver

Palaver is an experimental language-learning app using Haskell, Grammatical Framework (GF), and htmx.
It has demo courses for Czech, English, Finnish, French, German and Swedish, and a Mandarin writing course.
There are guided lessons, vocabulary review, short everyday exchanges, interlinear stories, and Hanzi writing practice.
On macOS, there's speech synthesis via Chatterbox (you need to bring your own sample WAV for each language).

## Build and run

You need GHC 9.6.7, Cabal, GF 3.12, and a source checkout of the
GF Resource Grammar Library (RGL).
This revision should work: [`33c990991`](https://github.com/GrammaticalFramework/gf-rgl/tree/33c9909919eba6a43a05ec5f7c46f45a0d4c81bf).
Compiling the grammars from scratch with GF 3.12.0 needs up to ~15 GiB of memory.

Set the paths, build the grammars and app, then open `http://localhost:3000`.

```sh
export GF=/path/to/gf
export RGL_DIR=/path/to/gf-rgl
make build && cabal run palaver
```

| Variable | Default | Purpose |
| --- | --- | --- |
| `GF` | required by `make` | GF compiler |
| `RGL_DIR` | `~/code/gf-rgl` | RGL source checkout |
| `GF_LIB_PATH` | unset | extra directories for GF's module search path, separated by `:` |
| `GF_BUILD_DIR` | `build/gf` | compiled grammars (`.pgf`), written by `make build` and read by every program and test |
| `GFO_DIR` | `build/gfo` | GF's cache of compiled modules |
| `PALAVER_HOST` | `127.0.0.1` | Listen address. Use `0.0.0.0` for all IPv4 interfaces. |
| `PORT` | `3000` | HTTP port |
| `DB_PATH` | `palaver.sqlite3` | SQLite database |
| `PALAVER_TTS_URL` | unset: no speech | speech worker on a loopback address, e.g. `http://127.0.0.1:8765` |
| `PALAVER_TTS_TOKEN` | unset | token the app sends to the speech worker; required with `PALAVER_TTS_URL` |

## Speech (macOS)

On macOS, there's a Python worker that runs Chatterbox on MLX for speech synthesis.

1. Create the worker's environment:
   `python3.11 -m venv .venv-tts && .venv-tts/bin/pip install -r requirements-macos.lock.txt`.
   To use a different interpreter, set `TTS_PYTHON`.
2. Download the model and tokenizer before starting the offline worker.

   ```sh
   .venv-tts/bin/hf download mlx-community/chatterbox-6bit
   .venv-tts/bin/hf download mlx-community/S3TokenizerV2
   ```

3. Save a voice sample for each language as `voices/de-neutral.wav`,
   `voices/fi-neutral.wav`, `voices/fr-neutral.wav` and `voices/sv-neutral.wav`.
   You can use the helper script `bash voices/2wav.sh RECORDING START OUTPUT.wav` to extract a 10-second mono clip from a longer recording (requires ffmpeg).
4. Run `bash scripts/run-with-tts.sh`. This starts the worker on port 8765, waits
   until it responds, then starts the app with a fresh token.

Voices and model settings are in `workers/tts/config.json`. Generated audio is
cached in `.cache/palaver-tts`. To render all audio in advance and listen to it:

```sh
cabal run palaver-speech-export   # write the utterances to build/speech/manifest.jsonl
.venv-tts/bin/python -m workers.tts bake --manifest build/speech/manifest.jsonl
open build/speech/review.html
```

By default, the exporter covers each course language that has a voice in
`workers/tts/config.json` (currently German, Finnish, French and Swedish).
To choose the languages yourself, pass `--languages fi,sv`; this doesn't read
the config file. The exporter, launcher and worker all read `TTS_CONFIG`.
They resolve relative config paths from the current directory. For a single
bake, use `--config PATH` to override it. The exporter needs the compiled
grammars. The Python environment is only needed for baking.

## Upgrading the database

Stop the server, install the new build and start it again.
Palaver applies any pending database migrations on startup.
Learners keep their browser sessions, the words they've been introduced to,
unit placements, completed lessons and review history.
A lesson, review or unit check that was in progress ends if the new build can't
resume it, which can happen when the server executable, grammars, exercise
scripts or stroke data change. Opening its link takes the learner to the course list.

See [the schema notes](schema/README.md) for how the schema, migrations and saved runs work.

## Courses

Course definitions live in [the curriculum modules](src/Palaver/Content/Curriculum/). A *cue* is the language the learner uses for instructions and meanings.

Run `make content-check` to validate all courses. `palaver-content-check` also supports HTML previews (`--preview COURSE CUE|all FILE`) and JSON reports (`--json FILE`).

## Tests

`make check` builds the app and runs the Haskell, browser and content checks.
The browser checks need Chrome or Chromium. Set `CHROME_BIN` if it isn't found.

## License

The glossing grammar, which is adapted from the Resource Grammar Library, is licensed under the BSD option of the RGL's [dual license](gf/licenses/GF-RGL-LICENSE).
The remaining Haskell and GF sources are licensed under the [BSD 3-Clause License](LICENSE).
Bundled licenses are in [assets/](assets/) and [static/licenses/](static/licenses/).
