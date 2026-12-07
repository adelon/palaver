"""The only module that knows the Chatterbox/MLX API."""
import io
from importlib.metadata import version
import json
import math
import os
from pathlib import Path

from .cache import SpeechCache, digest

ROOT = Path(__file__).resolve().parents[2]
GENERATION_KEYS = {"exaggeration", "cfg_weight", "temperature",
                   "repetition_penalty", "min_p", "top_p", "max_new_tokens"}
TOKENIZER = "mlx-community/S3TokenizerV2"
TOKENIZER_FILES = ["model.safetensors", "config.json"]


def load_cache(config_path):
    # Must precede Hub and model imports; this worker never acquires assets.
    os.environ["HF_HUB_OFFLINE"] = "1"
    config = json.loads(Path(config_path).read_text(encoding="utf-8"))
    if config.get("schema_version") != 1:
        raise ValueError("unsupported configuration schema")
    generation = config["generation"]
    if set(generation) != GENERATION_KEYS:
        raise ValueError("generation must specify exactly the documented settings")
    if any(isinstance(v, bool) or not isinstance(v, (int, float)) or
           not math.isfinite(v) for v in generation.values()):
        raise ValueError("generation settings must be finite numbers")
    if (not 0 <= generation["exaggeration"] <= 1 or generation["cfg_weight"] < 0
            or generation["temperature"] <= 0 or generation["repetition_penalty"] <= 0
            or not 0 <= generation["min_p"] <= 1 or not 0 < generation["top_p"] <= 1
            or type(generation["max_new_tokens"]) is not int
            or generation["max_new_tokens"] <= 0):
        raise ValueError("invalid generation settings")
    if type(config["seed"]) is not int or config["seed"] < 0:
        raise ValueError("seed must be a nonnegative integer")
    if not isinstance(config["profile"], str) or not config["profile"]:
        raise ValueError("profile must be nonempty")
    if not isinstance(config["voices"], dict) or not config["voices"]:
        raise ValueError("configure at least one voice")

    import numpy as np
    import soundfile as sf
    import mlx.core as mx
    from huggingface_hub import snapshot_download
    from mlx_audio.utils import DEFAULT_ALLOW_PATTERNS
    from mlx_audio.tts.utils import load_model
    from mlx_audio.tts.models.chatterbox.chatterbox import SUPPORTED_LANGUAGES

    references = {}
    voice_hashes = {}
    for language, filename in config["voices"].items():
        if language not in SUPPORTED_LANGUAGES:
            raise ValueError(f"unsupported configured language: {language}")
        path = ROOT / filename
        contents = path.read_bytes()
        samples, rate = sf.read(io.BytesIO(contents), dtype="float32")
        if samples.ndim != 1 or samples.size == 0 or rate <= 0 or not np.isfinite(samples).all():
            raise ValueError(f"invalid mono reference: {path}")
        references[language] = (samples, rate)
        voice_hashes[language] = digest(contents)

    # Match the installed loaders: a usable model cache need not contain the
    # repository's README, example recordings, or other non-model assets.
    model_path = Path(snapshot_download(
        config["model"], allow_patterns=DEFAULT_ALLOW_PATTERNS, local_files_only=True))
    tokenizer_path = Path(snapshot_download(
        TOKENIZER, allow_patterns=TOKENIZER_FILES, local_files_only=True))
    if not (tokenizer_path / "model.safetensors").is_file():
        raise ValueError("S3 tokenizer weights missing; prepare the local model assets first")
    model = load_model(str(model_path))
    # The installed adapter resolves this same local ref in post_load_hook.
    if Path(snapshot_download(TOKENIZER, allow_patterns=TOKENIZER_FILES,
                              local_files_only=True)) != tokenizer_path:
        raise RuntimeError("tokenizer snapshot changed during startup")
    conditionals = {
        language: model.prepare_conditionals(mx.array(samples), rate,
                                             exaggeration=generation["exaggeration"])
        for language, (samples, rate) in references.items()
    }
    recipe = {
        "revision": 1, "profile": config["profile"],
        "model": {"repository": config["model"], "snapshot": model_path.name},
        "tokenizer": {"repository": TOKENIZER, "snapshot": tokenizer_path.name},
        "lock_sha256": digest((ROOT / "requirements-macos.lock.txt").read_bytes()),
        "packages": {name: version(name) for name in ("mlx", "mlx-audio", "numpy", "soundfile")},
        "generation": generation, "seed": config["seed"],
    }

    def generate(language, text):
        mx.random.seed(config["seed"])
        chunks = [
            np.asarray(result.audio, dtype=np.float32).reshape(-1)
            for result in model.generate(text=text, lang_code=language,
                                         conds=conditionals[language],
                                         verbose=False, **generation)
        ]
        if not chunks:
            raise RuntimeError("model returned no audio")
        audio = np.concatenate(chunks)
        rate = model.sample_rate
        if audio.size == 0 or rate <= 0 or not np.isfinite(audio).all():
            raise RuntimeError("model returned invalid audio")
        duration = audio.size / rate
        if duration > 60:
            raise RuntimeError("generated audio exceeds 60 seconds")
        peak = float(np.max(np.abs(audio)))
        if peak > 0.99:
            audio *= 0.99 / peak
        output = io.BytesIO()
        sf.write(output, audio, rate, format="WAV", subtype="PCM_16")
        return output.getvalue(), rate, duration

    return SpeechCache(ROOT / config["cache_dir"], recipe, voice_hashes, generate)
