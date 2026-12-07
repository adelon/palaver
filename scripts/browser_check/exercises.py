import json
from .actions import (
    change_exercise, choose_by_shortcut, match_selector, match_words, next_task, require,
    session_complete, set_cue, start_lesson,
)


def check_study_audio(browser, base_url, enhanced):
    speech = browser.speech
    for course, language, expected in [("a1-de", "de", "Hallo"), ("a1-fi", "fi", "Hei")]:
        browser.clear_cookies()
        browser.navigate(base_url + "/courses/" + course)
        browser.click_and_wait('form[action$="/first-contact/start"] button')
        run_url = browser.location()
        require(browser.exists('form[data-speech-form] input[name=position][value="0"]'), "introduction audio addresses the visible step")
        if enhanced:
            browser.evaluate('document.querySelector("[data-speech-form]").addEventListener("submit", () => { window.studySpeechSubmitted = true; }, { once: true })')
            browser.evaluate('document.querySelector("[data-speech-form] button").focus()')
            browser.call("Input.dispatchKeyEvent", {"type": "keyDown", "key": "Enter", "code": "Enter", "windowsVirtualKeyCode": 13, "text": "\r", "unmodifiedText": "\r"})
            browser.call("Input.dispatchKeyEvent", {"type": "keyUp", "key": "Enter", "code": "Enter", "windowsVirtualKeyCode": 13})
            browser.wait_until('window.studySpeechSubmitted && !document.querySelector("[data-speech-form] button").disabled', "study audio response")
            require(browser.evaluate('document.querySelector("[data-speech-status]").textContent !== document.querySelector("[data-speech-form]").dataset.speechUnavailable'), "valid WAV reaches the browser audio control")
            require(browser.location() == run_url, "enhanced playback preserves the study card")
        else:
            browser.click_and_wait('[data-speech-form] button')
            require(browser.location().endswith("/speech"), "native form opens the WAV response")
            browser.navigate(run_url)
        require(speech.requests and speech.requests[-1] == (language, expected), "worker receives the current GF study form")
        require(browser.exists('form[action$="/continue"] input[name=position][value="0"]'), "listening does not advance the lesson")


def check_stories(browser, base_url, enhanced):
    for course, lesson, cue, first_answer in [
        ("a1-en", "the-mitten", "fr", "a mitten"),
        ("a1-fi", "kukko-ja-kana", "en", "saunaan"),
    ]:
        set_cue(browser, base_url, cue)
        start_lesson(browser, base_url, course, lesson)
        seen_questions = 0
        index = 0
        while browser.exists("#story-active-beat"):
            require(browser.evaluate('Number(document.querySelector("#story-active-beat input[name=beat]").value)') == index,
                    "story passage advances once")
            require(browser.count(".story-transcript > li") == index, "saved story transcript retains earlier passages")
            if browser.exists("#story-active-beat .story-choice"):
                seen_questions += 1
                require(browser.count("#story-active-beat .interlinear-cell__gloss") == 0,
                        "question withholds interlinear answer glosses")
                if seen_questions == 1:
                    choices = browser.enabled_button_values("#story-active-beat .story-choice")
                    require(first_answer in choices, "known story contrast is present")
                    wrong = next(choice for choice in choices if choice != first_answer)
                    change_exercise(browser, '.story-choice[value=' + json.dumps(wrong) + ']')
                    require(browser.exists(".story-choice--tried"), "story retry identifies the chosen form")
                    saved_url = base_url + browser.evaluate('document.querySelector("#exercise form").getAttribute("action")').removesuffix("/submit")
                    browser.navigate(saved_url)
                    require(browser.exists(".story-choice--tried"), "story retry survives reload")
                    if course == "a1-en":
                        set_cue(browser, base_url, "de")
                        browser.navigate(saved_url)
                        require(browser.evaluate('document.documentElement.lang') == "fr", "the complete story keeps its frozen cue language")
                    if enhanced:
                        button = '.story-choice[value=' + json.dumps(first_answer) + ']'
                        choose_by_shortcut(browser, button)
                    else:
                        change_exercise(browser, '.story-choice[value=' + json.dumps(first_answer) + ']')
                else:
                    change_exercise(browser, 'form:has(input[name="story-action"][value="reveal"]) button')
                require(not browser.exists("#story-active-beat .story-blank"), "answered/revealed passage is fully readable")
            change_exercise(browser, 'form:has(input[name="story-action"][value="continue"]) button')
            index += 1
        next_task(browser)
        require(session_complete(browser), "story completes through the shared lesson runtime")


def check_error_recovery(browser, base_url, enhanced):
    start_lesson(browser, base_url, "a1-sv", "first-contact")
    selector = "button[data-match-side=left]"
    browser.evaluate("document.querySelector(" + json.dumps(selector) + ").form.elements.csrf.value = 'expired'")
    if enhanced:
        change_exercise(browser, selector)
        require(browser.active_element_matches('#exercise [role=alert]'), "recoverable error receives keyboard focus")
        browser.evaluate("""document.addEventListener("htmx:before:request", event => {
            event.detail.ctx.fetch = async () => new Response("<html><body>Unexpected page</body></html>", {status:503});
        }, {once:true});
        document.addEventListener("htmx:finally:request", () => { window.strayFinished = true }, {once:true});""")
        browser.click(selector)
        browser.wait_until("window.strayFinished === true", "unmarked error response")
        require(browser.exists('#exercise [role=alert]'), "unmarked error keeps the current exercise")
    else:
        browser.click_and_wait(selector)
        require(not browser.exists("#exercise"), "ordinary form receives a full error page")
        browser.click_and_wait('main a[href^="/attempts/"]')
    change_exercise(browser, selector)
    require(browser.count('[data-match-side=left][aria-pressed=true]') == 1, "corrected action succeeds after recovery")


def check_writing_retry(browser, base_url, enhanced):
    if not enhanced:
        return
    start_lesson(browser, base_url, "mandarin-writing", "phrasebook-writing")
    browser.wait_until('document.querySelector("[data-script-reveal]")?.disabled === false', "writing asset loaded")
    browser.click("[data-script-reveal]")
    browser.wait_until('document.querySelector("[data-script-ready]")?.hidden === false', "writing report frozen")
    browser.evaluate("""document.addEventListener("htmx:before:request", event => {
      event.detail.ctx.fetch = async () => new Response('<div id="exercise">generic replacement</div>',
        {status:413,headers:{"X-Palaver-Htmx-Error":"true"}});
    }, {once:true});""")
    browser.click("[data-script-choice]")
    browser.wait_until('document.querySelector("[data-script-reconcile]")?.hidden === false', "413 offers navigation")
    require(browser.exists("[data-script-form]"), "marked size error keeps the frozen writing result")
    require(browser.evaluate('document.querySelector("[data-script-retry]").hidden'), "identical oversized payload cannot be retried")
    browser.evaluate("window.writingBeforeReload = true")
    browser.click("[data-script-reconcile]")
    browser.wait_until('!window.writingBeforeReload && document.querySelector("[data-script-reveal]")?.disabled === false', "reload restores the open exercise")
    browser.click("[data-script-reveal]")
    browser.wait_until('document.querySelector("[data-script-ready]")?.hidden === false', "new report ready after navigation")
    # Let the server save the report, then substitute a success body from a different attempt.
    browser.evaluate("""document.addEventListener("htmx:before:request", event => {
      const ctx = event.detail.ctx, fetchResponse = ctx.fetch;
      ctx.fetch = async (...args) => {
        const saved = await fetchResponse(...args);
        if (!saved.ok) return saved;
        return new Response('<div id="exercise"><span data-script-completed="true" data-script-attempt="other"></span></div>');
      };
    }, {once:true});""")
    browser.click("[data-script-choice]")
    browser.wait_until('document.querySelector("[data-script-retry]:not([hidden]):enabled") !== null', "unconfirmed save offers retry")
    require(browser.exists("[data-script-form]"), "mismatched receipt keeps the frozen writing result")
    change_exercise(browser, "[data-script-retry]")
    require(browser.exists('[data-script-completed=true]'), "retry receives the matching saved receipt")


def check_matching(browser, base_url, enhanced):
    browser.clear_cookies()
    start_lesson(browser, base_url, "a1-sv", "first-contact")
    answers = {"Hello": "Hej", "Goodbye": "Hej då", "Thank you": "Tack"}
    before = browser.evaluate('Array.from(document.querySelectorAll(".match-item"), e => e.value)')
    first = browser.visible_text('[data-match-side=left] .match-item__label')
    choose = choose_by_shortcut if enhanced else change_exercise
    choose(browser, match_selector(browser, "left", first))
    require(browser.count('[data-match-side=left][aria-pressed=true]') == 1, "first choice is selected")
    if enhanced:
        require(browser.active_element_matches('[data-match-side=right]:not(:disabled)'), "focus moves to the other column")
    wrong = next(answer for cue, answer in answers.items() if cue != first)
    choose(browser, match_selector(browser, "right", wrong))
    require(browser.count(".match-item:disabled") == 0, "wrong pair earns no progress")
    browser.navigate(browser.location())
    require(browser.count('[data-match-side=left][aria-pressed=true]') == 1, "selection survives reload")
    choose(browser, match_selector(browser, "right", answers[first]))
    require(browser.count(".match-item:disabled") == 2, "only the correct pair becomes disabled")
    require("1 / 3" in browser.visible_text("#exercise-feedback"), "incremental progress")
    browser.navigate(browser.location())
    require(browser.count(".match-item:disabled") == 2, "partial matching survives reload")
    require(browser.evaluate('Array.from(document.querySelectorAll(".match-item"), e => e.value)') == before, "column order is frozen")
    if enhanced:
        right_label = browser.visible_text("[data-match-side=right]:not(:disabled) .match-item__label")
        cue = next(label for label, translation in answers.items() if translation == right_label)
        change_exercise(browser, match_selector(browser, "right", right_label))
        choose_by_shortcut(browser, match_selector(browser, "left", cue))
        require(browser.count(".match-item:disabled") == 4, "a key matches a pointer selection from the right")
    match_words(browser, answers)
    require(browser.exists('input[name=answer]'), "matching advances to the next task")
