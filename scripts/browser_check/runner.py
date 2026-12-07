import argparse
import os
import pathlib
import sys
import tempfile
from .cdp import BrowserSession
from .fixtures import (
    SpeechFixture, content_report, find_chrome, free_port, start_chrome, start_server,
    terminate_process, wait_for_chrome_target, wait_for_http,
)
from .courses import (
    check_course_navigation, check_course_switching, check_cue_routes,
    check_session_branching, check_unit_checks,
)
from .practice import check_mixed_practice, check_vocabulary
from .lessons import (
    check_cafe_course, check_french_course, check_lesson_flow, check_mandarin_course,
    check_replies, check_swedish_phrases,
)
from .exercises import (
    check_error_recovery, check_matching, check_stories, check_study_audio,
    check_writing_retry,
)
from .actions import set_cue


def main():
    groups = check_groups()
    parser = argparse.ArgumentParser(description="Check representative learner interactions with and without JavaScript.")
    selection = parser.add_mutually_exclusive_group()
    for group in groups:
        selection.add_argument("--" + group, dest="group", action="store_const", const=group)
    args = parser.parse_args()
    checks = groups[args.group] if args.group else [check for group in groups.values() for check in group]
    artifacts = pathlib.Path(os.environ.get("BROWSER_CHECK_ARTIFACT_DIR") or tempfile.mkdtemp(prefix="palaver-browser-check-"))
    artifacts.mkdir(parents=True, exist_ok=True)
    port = free_port()
    debug_port = free_port()
    db_path = artifacts / "browser-check.sqlite3"
    base_url = f"http://127.0.0.1:{port}"
    chrome_path = find_chrome()

    server_log = open(artifacts / "server.log", "w", encoding="utf-8")
    chrome_log = open(artifacts / "chrome.log", "w", encoding="utf-8")
    speech = SpeechFixture(artifacts)
    server = None
    chrome = None
    try:
        server = start_server(port, db_path, server_log, speech)
        wait_for_http(base_url + "/", server, artifacts / "server.log")
        chrome = start_chrome(chrome_path, debug_port, artifacts, chrome_log)
        ws_url = wait_for_chrome_target(debug_port, chrome, artifacts / "chrome.log")
        browser = BrowserSession(ws_url)
        try:
            browser.content_report = content_report(artifacts)
            browser.database = db_path
            browser.speech = speech
            browser.enable()
            for enhanced in (True, False):
                browser.set_script_execution_enabled(enhanced)
                for check in checks:
                    print(f"browser-check: {check.__name__} ({'JS' if enhanced else 'no JS'})", flush=True)
                    browser.clear_cookies()
                    browser.set_viewport(1280, 900)
                    set_cue(browser, base_url, "en")
                    check(browser, base_url, enhanced)
        except Exception:
            try:
                browser.capture_screenshot(artifacts / "failure.png")
            except Exception as exc:
                print(f"browser-check: could not capture failure: {exc}", file=sys.stderr)
            print(f"browser-check: failure artifacts in {artifacts}", file=sys.stderr)
            raise
        finally:
            browser.close()
    finally:
        terminate_process(chrome)
        terminate_process(server)
        speech.close()
        server_log.close()
        chrome_log.close()

    print(f"browser-check: OK, artifacts in {artifacts}")


def check_groups():
    return {
        "course-navigation": [check_course_navigation, check_course_switching],
        "lesson-flow": [check_lesson_flow, check_cafe_course, check_swedish_phrases],
        "error-recovery": [check_error_recovery, check_writing_retry],
        "sessions": [check_session_branching, check_cue_routes, check_french_course],
        "vocabulary": [check_vocabulary],
        "practice": [check_mixed_practice],
        "unit-checks": [check_unit_checks],
        "content-flows": [check_mandarin_course, check_replies, check_matching,
                          check_stories, check_study_audio],
    }
