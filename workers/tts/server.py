"""Serial loopback HTTP adapter; inference stays on the main thread."""
import hmac
from http.server import BaseHTTPRequestHandler, HTTPServer
import json
import logging
from .cache import InvalidSpeechInput


def serve(cache, token, port=8765):
    if not token or not token.isascii() or any(c.isspace() for c in token):
        raise ValueError("PALAVER_TTS_TOKEN must be a nonempty ASCII token")

    class Handler(BaseHTTPRequestHandler):
        def setup(self):
            super().setup()
            self.connection.settimeout(5)

        def reply(self, status, body, media="application/json", extra=()):
            self.send_response(status)
            self.send_header("Content-Type", media)
            self.send_header("Content-Length", str(len(body)))
            for name, value in extra:
                self.send_header(name, value)
            self.end_headers()
            try:
                self.wfile.write(body)
            except (BrokenPipeError, ConnectionResetError, TimeoutError):
                pass  # Publication already completed; a disconnected client is harmless.

        def error(self, status, code):
            self.reply(status, json.dumps({"error": code}).encode())

        def authenticated(self):
            supplied = self.headers.get("Authorization", "").encode("utf-8")
            if hmac.compare_digest(supplied, ("Bearer " + token).encode("ascii")):
                return True
            self.error(401, "unauthorized")
            return False

        def do_GET(self):
            if not self.authenticated():
                return
            if self.path != "/health":
                self.error(404, "not_found")
                return
            self.reply(200, json.dumps({"schema_version": 1, "ready": True,
                                       "languages": sorted(cache.voices)}).encode())

        def do_POST(self):
            if not self.authenticated():
                return
            if self.path != "/synthesize":
                self.error(404, "not_found")
                return
            try:
                length = int(self.headers.get("Content-Length", ""))
                if not 0 < length <= 8192 or self.headers.get("Transfer-Encoding"):
                    raise ValueError()
                if self.headers.get_content_type() != "application/json":
                    raise ValueError()
                body = self.rfile.read(length)
                if len(body) != length:
                    raise ValueError()
                request = json.loads(body.decode("utf-8"))
                if (not isinstance(request, dict)
                        or set(request) != {"schema_version", "language", "text"}
                        or type(request["schema_version"]) is not int
                        or request["schema_version"] != 1):
                    raise ValueError()
            except (ValueError, UnicodeError, TimeoutError):
                self.error(400, "invalid_request")
                return
            try:
                path, key, hit = cache.render(request["language"], request["text"])
            except InvalidSpeechInput as error:
                code = str(error) if str(error) == "unsupported_language" else "invalid_text"
                self.error(422, code)
                return
            except Exception:
                logging.exception("Speech synthesis failed")
                self.error(500, "synthesis_failed")
                return
            self.reply(200, path.read_bytes(), "audio/wav",
                       (("X-Palaver-TTS-Key", key),
                        ("X-Palaver-TTS-Cache", "hit" if hit else "miss")))

    with HTTPServer(("127.0.0.1", port), Handler) as server:
        logging.info("Speech worker ready on 127.0.0.1:%s", port)
        server.serve_forever()
