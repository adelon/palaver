from datetime import datetime, timedelta
from urllib.parse import urlparse
import http.server
import io
import json
import os
import pathlib
import shutil
import socket
import sqlite3
import subprocess
import threading
import time
import urllib.error
import urllib.request
import wave

ROOT = pathlib.Path(__file__).resolve().parents[2]


class SpeechFixture:
    """Record requests and return a short silent WAV; no live synthesis."""

    def __init__(self, artifacts):
        self.requests = []
        self.artifacts = artifacts
        self.token = "palaver-browser-speech-fixture"
        buffer = io.BytesIO()
        with wave.open(buffer, "wb") as wav:
            wav.setparams((1, 2, 16000, 0, "NONE", "not compressed"))
            wav.writeframes(b"\0\0" * 1600)
        fixture = self

        class Handler(http.server.BaseHTTPRequestHandler):
            def reply(self, body, content_type):
                self.send_response(200)
                self.send_header("Content-Type", content_type)
                self.send_header("Content-Length", str(len(body)))
                self.end_headers()
                self.wfile.write(body)

            def authorized(self):
                if self.headers.get("Authorization") != "Bearer " + fixture.token:
                    self.send_error(403)
                    return False
                return True

            def do_GET(self):
                if self.authorized() and self.path == "/health":
                    self.reply(json.dumps({"schema_version": 1, "ready": True, "languages": ["de", "sv", "fi", "fr", "en"]}).encode(), "application/json")

            def do_POST(self):
                if not self.authorized():
                    return
                if self.path != "/synthesize":
                    self.send_error(404)
                    return
                payload = json.loads(self.rfile.read(int(self.headers["Content-Length"])))
                fixture.requests.append((payload["language"], payload["text"]))
                self.reply(buffer.getvalue(), "audio/wav")

            def log_message(self, *_):
                pass

        self.server = http.server.ThreadingHTTPServer(("127.0.0.1", 0), Handler)
        self.url = f"http://127.0.0.1:{self.server.server_port}"
        self.thread = threading.Thread(target=self.server.serve_forever, daemon=True)
        self.thread.start()

    def close(self):
        self.server.shutdown()
        self.server.server_close()
        self.thread.join()
        (self.artifacts / "speech-requests.json").write_text(json.dumps(self.requests, ensure_ascii=False, indent=2), encoding="utf-8")


def start_server(port, db_path, log_file, speech):
    env = os.environ.copy()
    env.update(
        {
            "PORT": str(port),
            "DB_PATH": str(db_path),
            "PALAVER_TTS_URL": speech.url,
            "PALAVER_TTS_TOKEN": speech.token,
        }
    )
    return subprocess.Popen(
        ["cabal", "run", "exe:palaver"],
        cwd=ROOT,
        env=env,
        stdout=log_file,
        stderr=subprocess.STDOUT,
        text=True,
    )


def start_chrome(chrome_path, debug_port, artifacts, log_file):
    profile_dir = artifacts / "chrome-profile"
    return subprocess.Popen(
        [
            chrome_path,
            "--headless=new",
            "--hide-scrollbars",
            "--disable-gpu",
            "--disable-audio-output",
            "--no-first-run",
            "--no-default-browser-check",
            f"--remote-debugging-port={debug_port}",
            f"--user-data-dir={profile_dir}",
            "about:blank",
        ],
        stdout=log_file,
        stderr=subprocess.STDOUT,
        text=True,
    )


def age_review_history(database, run_url, minutes):
    """Make reviews due while preserving their recorded intervals."""
    offset = timedelta(minutes=minutes)

    def earlier(timestamp):
        return (datetime.fromisoformat(timestamp.replace("Z", "+00:00")) - offset).strftime("%Y-%m-%dT%H:%M:%S.%fZ")

    def schedule_earlier(encoded):
        if encoded is None:
            return None
        schedule = json.loads(encoded)
        for key in ("dueAt", "lastReviewAt"):
            schedule[key] = earlier(schedule[key])
        return json.dumps(schedule, separators=(",", ":"))

    with sqlite3.connect(database) as db:
        learner_id, = db.execute("SELECT learner_id FROM runs WHERE run_id = ?",
                            (urlparse(run_url).path.rsplit("/", 1)[-1],)).fetchone()
        # Shift both schedules and their event history, keeping intervals intact.
        for table, column in (("introductions", "introduced_at"),
                              ("unit_placements", "placed_at"),
                              ("course_activity", "last_activity_at"),
                              ("review_events", "reviewed_at")):
            for row, timestamp in db.execute(f"SELECT rowid, {column} FROM {table} WHERE learner_id = ?", (learner_id,)).fetchall():
                db.execute(f"UPDATE {table} SET {column} = ? WHERE rowid = ?", (earlier(timestamp), row))
        for row, schedule in db.execute("SELECT rowid, schedule FROM review_schedules WHERE learner_id = ?", (learner_id,)).fetchall():
            db.execute("UPDATE review_schedules SET schedule = ? WHERE rowid = ?", (schedule_earlier(schedule), row))
        for row, before, after in db.execute("SELECT rowid, before_schedule, after_schedule FROM review_events WHERE learner_id = ?", (learner_id,)).fetchall():
            db.execute("UPDATE review_events SET before_schedule = ?, after_schedule = ? WHERE rowid = ?",
                       (schedule_earlier(before), schedule_earlier(after), row))
        created, = db.execute("SELECT created_at FROM learners WHERE learner_id = ?", (learner_id,)).fetchone()
        db.execute("UPDATE learners SET created_at = ? WHERE learner_id = ?", (earlier(created), learner_id))


def content_report(artifacts):
    report_path = artifacts / "content-report.json"
    subprocess.run(["cabal", "run", "exe:palaver-content-check", "--offline", "--", "--json", str(report_path)],
                   cwd=ROOT, check=True, timeout=180)
    return json.loads(report_path.read_text())


def wait_for_chrome_target(debug_port, chrome, chrome_log):
    url = f"http://127.0.0.1:{debug_port}/json/list"
    deadline = time.time() + 20
    while time.time() < deadline:
        if chrome.poll() is not None:
            raise RuntimeError(f"Chrome exited early. Log:\n{tail(chrome_log)}")
        try:
            with urllib.request.urlopen(url, timeout=0.5) as response:
                targets = json.loads(response.read().decode("utf-8"))
            for target in targets:
                ws_url = target.get("webSocketDebuggerUrl")
                if target.get("type") == "page" and ws_url:
                    return ws_url
        except (urllib.error.URLError, TimeoutError, json.JSONDecodeError):
            pass
        time.sleep(0.1)
    raise TimeoutError(f"timed out waiting for Chrome. Log:\n{tail(chrome_log)}")


def wait_for_http(url, process, log_path):
    deadline = time.time() + 60
    while time.time() < deadline:
        if process.poll() is not None:
            raise RuntimeError(f"server exited early. Log:\n{tail(log_path)}")
        try:
            with urllib.request.urlopen(url, timeout=0.5) as response:
                if response.status < 500:
                    return
        except urllib.error.URLError:
            pass
        time.sleep(0.2)
    raise TimeoutError(f"timed out waiting for server. Log:\n{tail(log_path)}")


def find_chrome():
    candidates = [
        os.environ.get("CHROME_BIN"),
        shutil.which("google-chrome"),
        shutil.which("chromium"),
        shutil.which("chrome"),
        "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
        "/Applications/Chromium.app/Contents/MacOS/Chromium",
    ]
    for candidate in candidates:
        if candidate and pathlib.Path(candidate).exists():
            return candidate
    raise RuntimeError("Chrome/Chromium was not found; set CHROME_BIN to run browser checks")


def free_port():
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as sock:
        sock.bind(("127.0.0.1", 0))
        return sock.getsockname()[1]


def terminate_process(process):
    if process is None or process.poll() is not None:
        return
    process.terminate()
    try:
        process.wait(timeout=5)
    except subprocess.TimeoutExpired:
        process.kill()
        process.wait(timeout=5)


def tail(path, max_bytes=6000):
    try:
        data = pathlib.Path(path).read_bytes()
    except OSError:
        return "<log unavailable>"
    return data[-max_bytes:].decode("utf-8", "replace")
