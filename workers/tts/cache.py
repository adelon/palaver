"""Pure request normalization and atomic disk-cache publication."""
import hashlib
import json
import os
from pathlib import Path
import tempfile
import time
import unicodedata

MAX_TEXT = 400
MAX_WAV = 8 * 1024 * 1024


class InvalidSpeechInput(ValueError):
    pass


def normalize_text(text):
    if not isinstance(text, str) or len(text) > MAX_TEXT:
        raise InvalidSpeechInput("invalid_text")
    # Reject lone surrogates accepted by JSON escape decoding.
    try:
        text.encode("utf-8")
    except UnicodeError as error:
        raise InvalidSpeechInput("invalid_text") from error
    normalized = " ".join(unicodedata.normalize("NFC", text).split())
    if not normalized or len(normalized) > MAX_TEXT:
        raise InvalidSpeechInput("invalid_text")
    return normalized


def canonical_json(value):
    return json.dumps(value, ensure_ascii=False, sort_keys=True,
                      separators=(",", ":"), allow_nan=False).encode("utf-8")


def digest(data):
    return hashlib.sha256(data).hexdigest()


def publish(path, contents):
    temporary = None
    try:
        with tempfile.NamedTemporaryFile(dir=path.parent, delete=False) as output:
            temporary = Path(output.name)
            output.write(contents)
        os.replace(temporary, path)
    finally:
        if temporary is not None:
            temporary.unlink(missing_ok=True)


class SpeechCache:
    def __init__(self, directory, recipe, voices, generate):
        self.directory = Path(directory)
        self.directory.mkdir(parents=True, exist_ok=True)
        self.recipe = recipe
        self.voices = voices
        self.generate = generate

    def render(self, language, text):
        if not isinstance(language, str) or language not in self.voices:
            raise InvalidSpeechInput("unsupported_language")
        text = normalize_text(text)
        recipe = dict(self.recipe, language=language, text=text,
                      voice_sha256=self.voices[language])
        key = digest(canonical_json(recipe))
        wav_path = self.directory / f"{key}.wav"
        if wav_path.is_file():
            if not 0 < wav_path.stat().st_size <= MAX_WAV:
                raise RuntimeError("invalid cached WAV size")
            return wav_path, key, True
        started = time.perf_counter()
        wav, sample_rate, duration = self.generate(language, text)
        if not 0 < len(wav) <= MAX_WAV:
            raise RuntimeError("invalid generated WAV size")
        sidecar = dict(recipe=recipe, sample_rate=sample_rate, duration=duration,
                       generation_seconds=time.perf_counter() - started)
        publish(self.directory / f"{key}.json", canonical_json(sidecar))
        publish(wav_path, wav)
        return wav_path, key, False
