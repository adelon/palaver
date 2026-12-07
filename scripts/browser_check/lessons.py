import json
from .actions import (
    change_exercise, match_words, next_task, produce_answer, require, session_complete,
    set_cue, start_lesson, start_review, submit_answer,
)


def check_answer_bounds(browser):
    field = 'document.querySelector("input[name=answer]")'
    for text in ["a" * 512, "𠮷" * 512, "a𠮷" * 256]:
        for suffix, valid in [("", True), ("a", False)]:
            browser.evaluate(field + ".value = " + json.dumps(text + suffix))
            require(browser.evaluate(field + ".checkValidity()") == valid, "answer length in code points")
            if not valid:
                browser.click('form:has(input[name=answer]) button[type=submit]')
                require(browser.evaluate(field + ".matches(':invalid')"), "native validation blocks submission")
    browser.evaluate(field + ".value = ''; " + field + ".focus()")
    browser.call("Input.imeSetComposition", {"text": "字", "selectionStart": 1, "selectionEnd": 1})
    browser.call("Input.insertText", {"text": "字"})
    require(browser.evaluate(field + ".value") == "字", "IME commits one character")
    browser.evaluate(field + ".value = ''")


def check_lesson_flow(browser, base_url, enhanced):
    for course, cue in [("a1-de", "en"), ("mandarin-writing", "fr")]:
        browser.clear_cookies()
        set_cue(browser, base_url, cue)
        start_lesson(browser, base_url, course, "cafe-orders")
        require(not browser.exists('#exercise form[action$="/reveal"]'), "study needs no reveal")
        model = browser.visible_text(".model-answer .production-source").strip()
        browser.click_and_wait('form:has(input[name=completion][value=study]) button')
        require(browser.exists('input[name=answer]') and not browser.exists(".model-answer"), "study leads directly to concealed recall")
        require(not browser.exists('#exercise input[name=completion]'), "guided recall has no Continue or Skip bypass")
        check_answer_bounds(browser)
        submit_answer(browser, "<unreviewed answer>")
        require(browser.exists("#exercise-feedback") and browser.exists('input[name=answer]'), "unknown input remains available for retry")
        browser.navigate(browser.location())
        require(browser.evaluate('document.querySelector("input[name=answer]").value') == "<unreviewed answer>", "unknown answer survives reload")
        require(browser.count("unreviewed") == 0, "saved input is escaped")
        submit_answer(browser, model)
        require(browser.exists('#exercise a.button'), "checked recall gives feedback before advancing")
        require(not browser.exists(".submitted-answer") and model in browser.visible_text(".model-answer"), "feedback shows an identical answer once and does not repeat an earlier retry")
        next_task(browser)
        require(browser.exists(".study-example"), "next case starts with study")
        browser.click_and_wait('form:has(input[name=completion][value=study]) button')
        change_exercise(browser, 'form[action$="/reveal"] button')
        require(browser.exists('input[name=completion][value=assisted]') and not browser.exists('input[name=answer]'), "reveal offers assisted completion and closes independent input")
        if enhanced:
            require(browser.evaluate('document.activeElement.matches(".model-answer")'), "reveal focuses the disclosed model")
        browser.click_and_wait('form:has(input[name=completion][value=assisted]) button')
        require(browser.exists(".study-example"), "assisted completion advances without a redundant confirmation")
    browser.clear_cookies()
    browser.navigate(base_url)


def check_swedish_phrases(browser, base_url, enhanced):
    browser.clear_cookies()
    start_lesson(browser, base_url, "a1-sv", "things-one")
    match_words(browser, {"a fox": "en räv", "a dog": "en hund", "a cat": "en katt"})
    for article in ("en", "en", "en"):
        change_exercise(browser, f'button[name=answer][value={article}]')
        next_task(browser)
    check_answer_bounds(browser)
    submit_answer(browser, "en rvä")
    require(browser.evaluate('document.querySelector("input[name=answer]").value') == "en rvä", "production draft retained")
    require(browser.visible_text("#exercise-feedback strong") == "räv", "production has a focused spelling hint")
    if enhanced:
        browser.wait_until('document.activeElement.id === "production-answer"', "production retry focus")
    browser.navigate(browser.location())
    require(browser.evaluate('document.querySelector("input[name=answer]").value') == "en rvä", "production draft survives reload")
    submit_answer(browser, "räv")
    require("Add:" in browser.visible_text("#exercise-feedback"), "missing-word hint")
    submit_answer(browser, "ett hus")
    require("something else" in browser.visible_text("#exercise-feedback"), "different meaning is distinguished")
    submit_answer(browser, "en rav")
    require("Standard spelling" in browser.visible_text("#exercise"), "Swedish mark omission is accepted explicitly")
    require(browser.visible_text(".production-answer") == "en räv", "accepted omission shows the standard spelling")
    require(browser.count(".production-history__item") == 4, "history includes retries and accepted spelling")
    next_task(browser)
    require(session_complete(browser), "Swedish animal lesson completed")
    start_lesson(browser, base_url, "a1-sv", "things-two")
    match_words(browser, {"a car": "en bil", "a house": "ett hus", "a book": "en bok", "an apple": "ett äpple"})
    for article in ("en", "ett", "en", "ett"):
        change_exercise(browser, f'button[name=answer][value={article}]')
        next_task(browser)
    submit_answer(browser, "<draft>")
    change_exercise(browser, 'form[action$="/reveal"] button')
    require("Your answer: <draft>" in browser.visible_text("#exercise"), "reveal keeps the saved response")
    require(browser.count("draft") == 0 and browser.count("#exercise-feedback") == 0, "draft is escaped and obsolete feedback removed")
    if enhanced:
        browser.wait_until('document.activeElement.matches(".production-answer")', "production reveal focus")
    browser.click_and_wait('form:has(input[name=completion][value=assisted]) button')
    start_lesson(browser, base_url, "a1-sv", "simple-descriptions")
    match_words(browser, {"red": "röd", "cold": "kall", "the fox": "räven", "the dog": "hunden", "the house": "huset"})
    for correct, wrong, sentence in (("röd", "rött", "räven är röd"), ("kallt", "kall", "huset är kallt")):
        change_exercise(browser, f'button[name=answer][value="{wrong}"]')
        require("Try another form" in browser.visible_text("#exercise-feedback"), "cloze gives retry feedback")
        browser.navigate(browser.location())
        require(browser.exists(f'button.cloze-choice--tried[value="{wrong}"]'), "cloze choice survives reload")
        change_exercise(browser, f'button[name=answer][value="{correct}"]')
        require(sentence in browser.visible_text("#exercise-feedback"), "cloze completion shows the sentence")
        next_task(browser)
    produce_answer(browser, "Raven ar rod.")
    check_swedish_descriptions(browser, enhanced)
    require(session_complete(browser), "Swedish cloze/production and description lesson completed")
    cue = "cmn-Hans"
    set_cue(browser, base_url, cue)
    start_lesson(browser, base_url, "a1-sv", "simple-descriptions")
    finish_matching(browser)
    for correct in ("röd", "kallt"):
        change_exercise(browser, f'button[name=answer][value="{correct}"]')
        next_task(browser)
    produce_answer(browser, "Räven är röd.")
    check_swedish_descriptions(browser, enhanced)
    require(session_complete(browser), "localized description lesson completed: " + cue)


def finish_matching(browser):
    keys = browser.evaluate('Array.from(document.querySelectorAll("[data-match-side=left]:not(:disabled)"), e => e.value)')
    require(bool(keys), "matching activity precedes descriptions")
    for key in keys:
        for side in ("left", "right"):
            change_exercise(browser, f'[data-match-side={side}][value={json.dumps(key)}]')
    next_task(browser)


def check_swedish_descriptions(browser, enhanced):
    for sentence, assisted in [("Bilen är röd.", True), ("Huset är rött.", False),
        ("Huset är kallt.", False), ("Räven är röd.", False),
        ("Bilen är kall.", True), ("Äpplet är rött.", False)]:
        check_description(browser, enhanced, sentence, assisted)


def check_description(browser, enhanced, sentence, assisted=False):
    browser.evaluate('document.querySelector("input[name=whole]").value = "<draft>"')
    change_exercise(browser, 'button[name=action][value="submit.whole"]')
    require(browser.evaluate('document.querySelector("input[name=whole]").value') == "<draft>", "description preserves rejected input")
    require(browser.count("draft") == 0, "description escapes input")
    browser.navigate(browser.location())
    require(browser.evaluate('document.querySelector("input[name=whole]").value') == "<draft>", "description draft and history survive reload")
    if assisted:
        browser.set_viewport(375, 812)
        browser.click('.interaction-steps > summary')
        require(browser.evaluate("document.documentElement.scrollWidth <= document.documentElement.clientWidth"),
                "the Swedish sentence builder fits a narrow screen with its steps open")
        browser.set_viewport(1280, 900)
        for slot, draft in [("subject", "first draft"), ("adjective", "adjective draft"), ("subject", "second draft")]:
            browser.evaluate(f'document.querySelector("input[name={slot}]").value = ' + json.dumps(draft))
            change_exercise(browser, f'button[value="submit.{slot}"]')
        change_exercise(browser, 'button[value="hint.subject.1"]')
        browser.navigate(browser.location())
        for field, expected in [("whole", "<draft>"), ("subject", "second draft"), ("adjective", "adjective draft")]:
            require(browser.evaluate(f'document.querySelector("input[name={field}]").value') == expected,
                    f"description restores the latest {field} draft after a hint and reload")
        require(browser.evaluate('document.querySelector(".interaction-steps").open'), "requested help stays open after submission")
        require(browser.count('.interaction-steps .interaction-material--prose') > 0, "description provides localized help")
        change_exercise(browser, 'button[value="model.subject"]')
        require(browser.evaluate('document.querySelector("input[name=adjective]").checkVisibility()'), "next field stays accessible after a demonstrated subject")
        if enhanced:
            browser.wait_until('document.activeElement.id === "interaction-adjective"', "description step focus")
        change_exercise(browser, 'button[value="hint.adjective.1"]')
        change_exercise(browser, 'button[value="hint.adjective.2"]')
        change_exercise(browser, 'button[value="model.remaining"]')
    else:
        browser.evaluate('document.querySelector("input[name=whole]").value = ' + json.dumps(sentence))
        if enhanced:
            browser.evaluate('document.querySelector("input[name=whole]").focus()')
            browser.mark_exercise()
            browser.call("Input.dispatchKeyEvent", {"type": "keyDown", "key": "Enter", "code": "Enter", "windowsVirtualKeyCode": 13, "text": "\r"})
            browser.call("Input.dispatchKeyEvent", {"type": "keyUp", "key": "Enter", "code": "Enter", "windowsVirtualKeyCode": 13})
            browser.wait_until('document.querySelector(\'form[action$="/interaction/finish"]\') !== null', "description keyboard answer")
        else:
            change_exercise(browser, 'button[name=action][value="submit.whole"]')
    require(browser.visible_text(".interaction-workbench") == sentence, "description displays the composed written sentence")
    browser.click_and_wait('form[action$="/interaction/finish"] button')
    require(not browser.exists('#exercise > a.button'), "one Continue moves to the next task or session summary")


def check_cafe_course(browser, base_url, enhanced):
    for course, target, cue, wrong, alternate in [
        ("a1-en", "en", "de", "a glass of tea please", "A cup of tea!"),
        ("mandarin-writing", "cmn-Hans", "en", "请给我一杯茶，用玻璃杯", "一杯茶，用茶杯。"),
    ]:
        browser.clear_cookies()
        set_cue(browser, base_url, cue)
        browser.navigate(base_url + "/courses/" + course)
        start_lesson(browser, base_url, course, "cafe-orders")
        for index in range(3):
            require(browser.count(".model-answer") == 1, "cafe study shows its model immediately")
            require(not browser.exists('button[name=rating]'), "cafe study has no compulsory rating")
            model = browser.visible_text(".model-answer .production-source").strip()
            browser.click_and_wait('form:has(input[name=completion][value=study]) button')
            require(browser.count(".model-answer") == 0, "cafe recall conceals the model")
            require(browser.count('#exercise p[lang="cmn-Latn-pinyin"]') == 0, "target pinyin does not disclose recall")
            if index == 0:
                submit_answer(browser, wrong)
                require(browser.exists('input[name=answer]') and browser.exists("#exercise-feedback"), "wrong drink permits a retry")
                browser.navigate(browser.location())
                require(browser.evaluate('document.querySelector("input[name=answer]").value') == wrong, "retry retains the submitted answer across reload")
                submit_answer(browser, "unreviewed answer")
                require(browser.exists('input[name=answer]'), "unknown answer stays available for comparison")
                produce_answer(browser, model)
            elif index == 1:
                submit_answer(browser, alternate)
                require(browser.exists('#exercise a.button'), "an accepted variant can complete recall")
                if alternate != model:
                    require(alternate in browser.visible_text(".submitted-answer"), "feedback retains the learner's accepted variant")
                next_task(browser)
            else:
                submit_answer(browser, "unreviewed answer")
                change_exercise(browser, 'form[action$="/reveal"] button')
                require("unreviewed answer" in browser.visible_text("#exercise"), "reveal preserves the unknown response")
                browser.click_and_wait('form:has(input[name=completion][value=assisted]) button')
        require(session_complete(browser), "three study/practice pairs finish the cafe lesson")
        browser.navigate(base_url + "/courses/" + course + "/vocabulary")
        require(all(browser.exists(f'.vocabulary-collection[open] [data-vocabulary-item="named:{word}"]')
                    for word in ("water", "tea", "coffee")), "the cafe's three drinks share the Vocabulary collection")
        browser.click_and_wait('[data-vocabulary-next] button')
        for _ in range(3):
            change_exercise(browser, 'form[action$="/reveal"] button')
            change_exercise(browser, 'button[name=rating][value=good]')
            next_task(browser)
        require(session_complete(browser), "drink recall finishes separately from ordering practice")
        browser.navigate(base_url + "/courses/" + course)
        start_review(browser, base_url, course)
        submit_answer(browser, "unreviewed answer")
        change_exercise(browser, 'form[action$="/reveal"] button')
        require("unreviewed answer" in browser.visible_text("#exercise"), "review compares the original response")
        require(browser.count('button[name=rating]') == 4, "unknown review uses existing self-assessment")
        change_exercise(browser, 'button[name=rating][value=good]')
        next_task(browser)
        require(session_complete(browser), "cafe completion enrolls one construction memory")


def check_replies(browser, base_url, enhanced):
    for course, question, models, study_cue, review_cue in [
        ("a1-sv", "Har du en bok?", ("ja", "nej"), "en", "fr"),
        ("mandarin-writing", "你有书吗？", ("有", "没有"), "en", "de"),
    ]:
        browser.clear_cookies()
        set_cue(browser, base_url, study_cue)
        start_lesson(browser, base_url, course, "everyday-replies")
        for index, model in enumerate(models):
            require(question in browser.visible_text("#exercise"), "reply study retains its question")
            require(browser.visible_text(".model-answer .production-source").strip() == model, "study shows the contextual reply immediately")
            require(not browser.exists('form[action$="/reveal"]'), "study requires no reveal screen")
            require(not browser.exists('button[name=rating]'), "study cannot grade a disclosed answer")
            require("&+" not in browser.visible_text("#exercise"), "GF binding markers never reach a learner")
            browser.navigate(browser.location())
            require(browser.visible_text(".model-answer .production-source").strip() == model, "study survives reload")
            browser.click_and_wait('form:has(input[name=completion][value=study]) button')
        require(session_complete(browser), "two study cards complete in two Continue actions")

        set_cue(browser, base_url, review_cue)
        browser.navigate(base_url + "/courses/" + course)
        start_review(browser, base_url, course)
        seen = set()
        for _ in models:
            require(browser.evaluate("document.documentElement.lang") == review_cue, "reply review uses its chosen cue language")
            require(question in browser.visible_text("#exercise"), "review retains the antecedent question")
            require(browser.count(".model-answer") == 0, "review conceals the reply before reveal")
            change_exercise(browser, 'form[action$="/reveal"] button')
            seen.add(browser.visible_text(".model-answer .production-source").strip())
            change_exercise(browser, 'button[name=rating][value=good]')
            next_task(browser)
        require(seen == set(models) and session_complete(browser), "both reply objectives reviewed without incidental vocabulary cards")


def check_mandarin_course(browser, base_url, enhanced):
    set_cue(browser, base_url, "en")
    def type_answer(answer):
        browser.evaluate('document.querySelector("input[name=answer]").value = ' + json.dumps(answer))
        change_exercise(browser, 'form[action$="/submit"] button[type=submit]')

    start_lesson(browser, base_url, "mandarin-writing", "echo-possession")
    require(browser.count(".model-answer") == 1, "the first construction card teaches its reply immediately")
    require("你有书吗？" in browser.visible_text("#exercise"), "contextual question visible")
    require(not browser.exists('form[action$="/reveal"]'), "study needs no reveal action")
    browser.click_and_wait('form:has(input[name=completion][value=study]) button')
    type_answer("对")
    require("Couldn’t check this wording" in browser.visible_text("#exercise"), "unknown feedback is honest")
    aid_path = browser.evaluate('document.querySelector("form[action$=submit]").getAttribute("action").slice(0,-7)')
    browser.navigate(base_url + aid_path)
    require(browser.evaluate('document.querySelector("input[name=answer]").value') == "对", "unknown response retained after reopening")
    type_answer("有")
    next_task(browser)
    require(session_complete(browser), "guided lesson complete")
    browser.navigate(base_url + "/courses/mandarin-writing")
    start_review(browser, base_url, "mandarin-writing")
    while browser.visible_text("#exercise h1") == "Recall the meaning":
        change_exercise(browser, 'form[action$="/reveal"] button')
        change_exercise(browser, 'button[name=rating][value=good]')
        next_task(browser)
    require("你有书吗" in browser.visible_text("#exercise"), "review retains its question")
    type_answer("对")
    change_exercise(browser, 'form[action$="/reveal"] button')
    require("Your answer: 对" in browser.visible_text("#exercise"), "fallback displays pre-reveal response")
    require(browser.visible_text("#exercise fieldset legend") == "How close was your answer to the one shown?", "rating compares the saved answer with the one shown")
    require("Couldn’t check this wording" not in browser.visible_text("#exercise"), "reveal clears obsolete retry feedback")
    change_exercise(browser, 'button[name=rating][value=good]')
    require(browser.visible_text("#exercise h1") == "Practice complete" and browser.exists('#exercise a.button'), "fallback completes after the explicit rating")

    for lesson, examples in (
        ("echo-more-things", [("你有苹果吗？", "有", "yǒu")]),
        ("echo-membership", [("你是学生吗？", "是", "shì")]),
        ("echo-property", [("你累吗？", "很累", "hěn lèi"), ("你冷吗？", "很冷", "hěn lěng")]),
    ):
        start_lesson(browser, base_url, "mandarin-writing", lesson)
        for question, reply, pinyin in examples:
            require(question in browser.visible_text("#exercise"), "Mandarin question punctuation and context")
            require(browser.count(".model-answer") == 1, "study supplies the short reply before recall")
            require(not browser.exists('form[action$="/reveal"]'), "study advances without a reveal step")
            require(reply in browser.visible_text(".model-answer"), "Mandarin model reply")
            browser.click_and_wait('form:has(input[name=completion][value=study]) button')
            require(browser.count(".model-answer") == 0, "independent reply conceals the model")
            type_answer("累" if reply == "很累" else reply)
            if reply == "很累":
                require("appropriate positive reply" in browser.visible_text("#exercise"), "bare adjective is a valid alternative")
                require("does not use the form requested" in browser.visible_text("#exercise"), "hen pattern has an explicit objective")
                type_answer(reply)
            next_task(browser)
        require(session_complete(browser), "Mandarin lesson completed")
    browser.navigate(base_url + "/courses/mandarin-writing/reference")
    browser.click('[data-lesson-reference="first-contact"] > summary')
    require("To begin a polite question" in browser.visible_text("body"), "phrasebook preserves the scope of qingwen")


def check_french_course(browser, base_url, enhanced):
    for lesson, familiar, formal in (("address-coming", "Tu viens", "Vous venez"), ("address-working", "Tu travailles", "Vous travaillez")):
        start_lesson(browser, base_url, "a1-fr", lesson)
        for choice, question in (("Familiar", familiar), ("Respectful", formal)):
            require(question in browser.visible_text("#exercise"), "French recognition precedes recall")
            require(browser.count(".model-answer") == 0, "recognition model concealed")
            context = "one person" if lesson == "address-coming" else "Du sprichst eine Person an"
            require(context in browser.visible_text("#exercise"), "recognition preserves singular context")
            if lesson == "address-coming" and choice == "Respectful":
                spoken = browser.visible_text('.communication-context .production-source[lang="fr"]')
                listen = ".communication-context [data-speech-form] button"
                before = len(browser.speech.requests)
                if enhanced:
                    browser.click(listen)
                    browser.wait_until(f"!document.querySelector({json.dumps(listen)}).disabled", "French question playback")
                else:
                    page = browser.location()
                    browser.click_and_wait(listen)
                    browser.navigate(page)
                require(browser.speech.requests[before:] == [("fr", spoken)], "Listen sends the displayed French question to the speech worker")
            change_exercise(browser, f'button[name=answer][value={choice}]')
            next_task(browser)
        if lesson == "address-coming":
            aid_path = browser.evaluate('document.querySelector("form[action$=reveal]").getAttribute("action").slice(0,-7)')
            set_cue(browser, base_url, "de")
            browser.navigate(base_url + aid_path)
            require(browser.evaluate("document.documentElement.lang") == "en", "active cue stays frozen")
        change_exercise(browser, 'form[action$="/reveal"] button')
        require(familiar in browser.visible_text(".model-answer"), "French familiar model")
        browser.click_and_wait('form:has(input[name=completion][value=assisted]) button')
        expected_cue = "en" if lesson == "address-coming" else "de"
        require(browser.evaluate("document.documentElement.lang") == expected_cue, "later attempts retain their session's cue")
        change_exercise(browser, 'form[action$="/reveal"] button')
        require(formal in browser.visible_text(".model-answer"), "French formal model")
        browser.click_and_wait('form:has(input[name=completion][value=assisted]) button')
        require(session_complete(browser), "French lesson complete")
    browser.navigate(base_url + "/courses/a1-fr")
    start_review(browser, base_url, "a1-fr")
    saw_construction = False
    for _ in range(3):
        construction = "Stelle die Frage auf Französisch" in browser.visible_text("#exercise h1")
        change_exercise(browser, 'form[action$="/reveal"] button')
        if construction:
            saw_construction = True
            model = browser.visible_text(".model-answer")
            require(any(text in model for text in ("Tu viens", "Vous venez", "Tu travailles", "Vous travaillez")), "published French family review")
        change_exercise(browser, 'button[name=rating][value=good]')
        next_task(browser)
    require(saw_construction and session_complete(browser), "French vocabulary and construction review complete")
