from urllib.parse import urlparse
from .fixtures import age_review_history
from .actions import (
    change_exercise, home_courses, match_words, next_task, open_course_section,
    produce_answer, require, review_available, session_complete, set_cue, start_lesson,
    start_review, submit_answer,
)


def check_course_navigation(browser, base_url, enhanced):
    browser.clear_cookies()
    set_cue(browser, base_url, "en")
    browser.navigate(base_url + "/courses/a1-de")
    browser.click_and_wait("[data-course-primary]")
    browser.click_and_wait('form[action$="/continue"] button')
    resume = browser.location()
    # A fresh browser session drops session-only cookies.
    for cookie in browser.call("Network.getCookies", {"urls": [base_url]})["cookies"]:
        if cookie["session"]:
            browser.call("Network.deleteCookies", {"name": cookie["name"], "url": base_url})
    for destination in ("", "/vocabulary", "/practice", ""):
        browser.navigate(base_url + "/courses/a1-de" + destination)
    require(browser.evaluate('document.querySelector("[data-course-primary]").href') == resume, "a returning learner resumes the same lesson")
    browser.navigate(base_url + '/courses/a1-de')
    start_review(browser, base_url, "a1-de")
    change_exercise(browser, 'form[action$="/reveal"] button')
    change_exercise(browser, 'button[name=rating][value=good]')
    next_task(browser)
    require(session_complete(browser), "a vocabulary review can finish while a lesson remains unfinished")
    require(browser.evaluate('document.querySelector(".session-next a").href') == resume, "review completion offers the existing lesson, without starting a conflicting one")
    browser.click_and_wait(".session-next a")
    browser.navigate(base_url + "/courses/a1-de")
    browser.click_and_wait("[data-course-primary]")
    while browser.exists(".study-expression"):
        browser.click_and_wait('form[action$="/continue"] button')
    match_words(browser, {"Hello": "Hallo", "Goodbye": "Auf Wiedersehen", "Thank you": "Danke"})
    produce_answer(browser, "Hallo")
    produce_answer(browser, "Auf Wiedersehen")
    require(session_complete(browser), "a complete first lesson reaches the completion screen")
    require(browser.exists('.session-next form[action$="/everyday-replies/start"]'), "completion directly offers the next named lesson")
    browser.navigate(browser.location())
    browser.click_and_wait(".session-next button")
    require(browser.exists(".model-answer"), "next lesson starts without returning to the catalog")
    active_attempt = browser.location()
    set_cue(browser, base_url, "fr")
    browser.navigate(base_url + "/courses/a1-de")
    require(browser.evaluate('document.querySelector("progress").value') == 1, "course retains completed core lessons when the cue changes")
    browser.click_and_wait("[data-course-primary]")
    require(browser.location() == active_attempt and browser.evaluate("document.documentElement.lang") == "en", "resume retains the current attempt and its frozen cue")
    browser.clear_cookies()
    browser.navigate(base_url)


def check_session_branching(browser, base_url, enhanced):
    browser.clear_cookies()
    set_cue(browser, base_url, "en")
    browser.navigate(base_url + "/courses/a1-de")
    browser.click_and_wait("[data-course-primary]")
    main_run = browser.location()
    browser.click_and_wait('form[action$="/continue"] button')
    step = browser.evaluate('document.querySelector("input[name=step]").value')

    start_lesson(browser, base_url, "a1-de", "things-one")
    optional_run = browser.location()
    first_choice = browser.evaluate('document.querySelector("[data-match-side=left]").value')
    change_exercise(browser, "[data-match-side=left]")
    set_cue(browser, base_url, "fi")
    browser.navigate(base_url + "/courses/a1-de")
    require(browser.evaluate('document.querySelector("[data-course-primary]").href') == main_run, "optional work does not replace the course recommendation")
    require(browser.evaluate('document.querySelector(".course-paused [data-resume-lesson=things-one]").href') == optional_run, "an unsupported new cue cannot hide an existing specialist session")
    browser.navigate(base_url + '/courses/a1-de')
    browser.click_and_wait(".course-paused [data-resume-lesson=things-one]")
    require(browser.evaluate("document.documentElement.lang") == "en", "specialist resume retains its original cue")
    require(browser.evaluate('document.querySelector("[aria-pressed=true][data-match-side]").value') == first_choice, "the pending matching selection survives branching")
    browser.navigate(base_url + "/courses/a1-de")
    browser.click_and_wait("[data-course-primary]")
    require(browser.evaluate('document.querySelector("input[name=step]").value') == step, "the exact unfinished introduction survives branching")
    require(browser.evaluate("document.documentElement.lang") == "en", "introductions use the session cue")
    while browser.exists(".study-expression"):
        browser.click_and_wait('form[action$="/continue"] button')
    require(browser.evaluate("document.documentElement.lang") == "en", "a newly prepared attempt keeps the same cue")

    start_lesson(browser, base_url, "a1-de", "everyday-replies")
    require(browser.evaluate("document.documentElement.lang") == "fi", "a new branch uses the current preference")
    for _ in range(2):
        browser.click_and_wait('form:has(input[name=completion][value=study]) button')
    require(session_complete(browser), "the branch can finish independently")
    require(browser.evaluate('document.querySelector(".session-next a").href') == main_run, "branch completion returns directly to the unfinished course lesson")
    browser.click_and_wait(".session-next a")
    require(browser.exists(".match-board") and browser.evaluate("document.documentElement.lang") == "en", "returning to the course preserves its task and cue")
    set_cue(browser, base_url, "fr")
    start_lesson(browser, base_url, "a1-de", "everyday-replies")
    replay_run = browser.location()
    require(browser.evaluate("document.documentElement.lang") == "fr", "a replay is a new session in the current cue")
    browser.navigate(base_url + '/courses/a1-de')
    require(browser.count(".course-paused a") == 2, "unfinished replay and optional activity remain discoverable")
    abandon = f'form[action="{replay_run.removeprefix(base_url)}/abandon"]'
    open_course_section(browser, abandon)
    browser.click_and_wait(abandon + " button")
    require(not browser.exists(".course-paused [data-resume-lesson=everyday-replies]") and browser.exists(".course-paused [data-resume-lesson=things-one]"), "ending a replay affects only that session")
    require(browser.evaluate('document.querySelector("[data-course-primary]").href') == main_run, "ending a branch does not end the course lesson")

    start_review(browser, base_url, "a1-de")
    review_run = browser.location()
    require(browser.evaluate("document.documentElement.lang") == "fr", "a new review uses the current cue")
    if browser.exists('input[name=answer]'):
        submit_answer(browser, "unreviewed browser fixture")
    change_exercise(browser, 'form[action$="/reveal"] button')
    change_exercise(browser, 'button[name=rating][value=good]')
    next_task(browser)
    set_cue(browser, base_url, "cs")
    browser.navigate(review_run)
    require(browser.evaluate("document.documentElement.lang") == "fr", "the next review card retains its session cue")
    browser.navigate(base_url + "/courses/a1-de")
    require(browser.evaluate('document.querySelector("[data-practice-link]").href') == review_run, "review and course sessions have independent resume actions")
    require(browser.evaluate('document.querySelector("[data-course-primary]").href') == main_run, "review does not replace the course recommendation")
    browser.clear_cookies()
    browser.navigate(base_url)


def check_course_switching(browser, base_url, enhanced):
    browser.clear_cookies()
    set_cue(browser, base_url, "en")
    browser.navigate(base_url)
    require(not browser.exists("#active-courses"), "new learner has no active courses")
    browser.navigate(base_url)
    for course, lesson, cases in [("a1-de", "cafe-orders", 3), ("a1-fr", "name-exchange", 3), ("mandarin-writing", "hotel-room", 2)]:
        start_lesson(browser, base_url, course, lesson)
        for _ in range(cases):
            model = browser.visible_text(".model-answer .production-source").strip()
            browser.click_and_wait('form:has(input[name=completion][value=study]) button')
            produce_answer(browser, model)
        require(session_complete(browser), "lesson completes through ordinary study and recall")
        browser.navigate(base_url + "/courses/" + course)
        ref = f'[data-lesson-reference="{lesson}"]'
        open_course_section(browser, ref)
        require(browser.count(ref + " > .example") == cases, "reference contains the studied cases")
        browser.click(ref + " > summary")
        browser.navigate(base_url + "/courses/" + course)
        start_review(browser, base_url, course)
        review_url = browser.location()
        require(browser.exists('form[action$="/reveal"] button') and not browser.exists(".model-answer")
                and not browser.exists('button[name=rating]'), "review begins with its model and ratings hidden")
        browser.navigate(base_url + "/courses/" + course)
        abandon = f'form[action="{urlparse(review_url).path}/abandon"]'
        open_course_section(browser, abandon)
        browser.click_and_wait(abandon + ' button')
        require(review_available(browser, base_url, course), "ending the ungraded check leaves its review cards available")
        if course == "a1-de":
            check_returning_learner(browser, base_url)
    browser.navigate(base_url)
    require(home_courses(browser, "active-courses") == ["mandarin-writing", "a1-fr", "a1-de"], "active courses are ordered by activity")
    for course in ("a1-de", "a1-fr", "mandarin-writing"):
        browser.navigate(base_url + "/courses/" + course)
        require(review_available(browser, base_url, course), "switching courses retains each prepared review")
    browser.navigate(base_url)
    require(home_courses(browser, "active-courses") == ["mandarin-writing", "a1-fr", "a1-de"], "reference and course browsing do not reorder activity")
    browser.navigate(base_url)


def check_returning_learner(browser, base_url):
    root = base_url + "/courses/a1-de"
    browser.navigate(root + "/vocabulary")
    browser.click_and_wait('[data-vocabulary-next] button')
    review_url = browser.location()
    for _ in range(3):
        change_exercise(browser, 'form[action$="/reveal"] button')
        change_exercise(browser, 'button[name=rating][value=again]')
        next_task(browser)
    require(session_complete(browser), "returning learner has three actual word reviews")
    age_review_history(browser.database, review_url, 20)
    start_lesson(browser, base_url, "a1-de", "cafe-availability")
    browser.click_and_wait('form:has(input[name=completion][value=study]) button')
    saved_lesson = browser.location()
    require(browser.exists('input[name=answer]'), "returning learner pauses at a real lesson question")
    prompt = browser.visible_text('.communication-context')
    browser.navigate(root + "/vocabulary")
    require(browser.visible_text('[data-vocabulary-next] h2') == "Scheduled reviews due: 3", "three reviewed words are now due")
    browser.navigate(browser.location())
    browser.navigate(root + "/practice")
    require(browser.exists('[data-practice-next] form[action$="/practice/start"]'), "returning learner has eligible mixed practice")
    browser.navigate(browser.location())
    browser.navigate(root)
    require(browser.evaluate('document.querySelector("[data-course-primary]").href') == saved_lesson, "returning learner resumes the saved course lesson")
    require("Scheduled reviews due: 3" in browser.visible_text('[data-vocabulary-link]'), "Learn shows the same due vocabulary count")
    browser.navigate(root)
    browser.click_and_wait('[data-course-primary]')
    require(browser.exists('input[name=answer]') and browser.visible_text('.communication-context') == prompt,
            "Vocabulary and Practice browsing preserve the exact lesson question")


def check_cue_routes(browser, base_url, enhanced):
    browser.clear_cookies()
    set_cue(browser, base_url, "fr")
    start_lesson(browser, base_url, "a1-sv", "things-one")
    attempt_url = browser.evaluate('document.querySelector("#exercise form").action').removesuffix("/submit")
    set_cue(browser, base_url, "cs")
    browser.navigate(attempt_url)
    require(browser.evaluate("document.documentElement.lang") == "fr", "saved matching attempt keeps its original cue")
    match_words(browser, {"un renard": "en räv", "un chien": "en hund", "un chat": "en katt"})
    require(browser.evaluate("document.documentElement.lang") == "fr", "the next attempt keeps the session cue")
    change_exercise(browser, 'button[name=answer][value=ett]')
    article_url = browser.evaluate('document.querySelector("#exercise form").action').removesuffix("/submit")
    browser.navigate(article_url)
    require(browser.exists('button[name=answer][value=ett][aria-pressed=true]'), "wrong article is retained after reload")
    for article in ("en", "en", "en"):
        change_exercise(browser, f'button[name=answer][value={article}]')
        next_task(browser)
    submit_answer(browser, "en rvä")
    produce_answer(browser, "en rav")
    start_lesson(browser, base_url, "a1-sv", "things-one")
    require(browser.evaluate("document.documentElement.lang") == "cs", "a new replay adopts the current cue preference")
    browser.navigate(base_url + "/courses/a1-sv")
    open_course_section(browser, 'form[action$="/abandon"]')
    browser.click_and_wait('form[action$="/abandon"] button')
    browser.navigate(base_url + "/courses/a1-sv")
    require(browser.evaluate('document.querySelector("progress").value') == 0, "optional noun completion does not advance the main course")
    browser.navigate(base_url + "/")
    require(browser.visible_text('a[href="/courses/a1-sv"] strong') == "0%", "optional learning activates a course without advancing its main sequence")
    set_cue(browser, base_url, "fi")
    require(browser.visible_text('a[href="/courses/a1-sv"] strong') == "0%", "cue changes do not change the course position")
    browser.navigate(base_url + "/courses/a1-sv")
    require(browser.evaluate('document.querySelector("progress").value') == 0, "home and course progress agree after changing cue")


def check_unit_checks(browser, base_url, enhanced):
    report = browser.content_report
    course = next(course for course in report["courses"] if course["course"] == "a1-de")
    cid = course["course"]
    cue = "en"
    root = base_url + "/courses/" + cid
    opening = "first-contact"
    browser.clear_cookies()
    set_cue(browser, base_url, cue)
    browser.navigate(root)
    require(browser.count('form[action*="/checks/"]') == 1, "a fresh learner can check only the opening unit")
    for unit in (opening, "conversation", "about-you", "cafe", "places", "shopping", "time", "practical"):
        browser.navigate(root)
        selector = f'form[action$="/checks/{unit}/start"] button'
        require(browser.exists(selector), "the next authored unit offers a check")
        if unit == "cafe":
            browser.navigate(root)
            start_lesson(browser, base_url, cid, "cafe-orders")
            lesson_url = browser.location()
            browser.navigate(root)
        if unit == "practical":
            start_lesson(browser, base_url, cid, "hotel-room")
            last_lesson_url = browser.location()
            browser.navigate(root)
        browser.click_and_wait(selector)
        check_url = browser.location()
        browser.navigate(root)
        require(browser.evaluate('document.querySelector("[data-course-primary]").href') == check_url, "Learn resumes the current check from its primary action")
        browser.click_and_wait('[data-course-primary]')
        require(not browser.exists('.lesson-help') and not browser.exists('form[action$="/reveal"]'), "a check exposes neither answer-bearing help nor reveal")
        browser.mark_exercise()
        browser.evaluate('const input = document.querySelector("input[name=answer]"); input.value = "unreviewed unit-check wording"; input.focus()')
        browser.call("Input.dispatchKeyEvent", {"type": "keyDown", "key": "Enter", "code": "Enter", "windowsVirtualKeyCode": 13, "text": "\r"})
        browser.call("Input.dispatchKeyEvent", {"type": "keyUp", "key": "Enter", "code": "Enter", "windowsVirtualKeyCode": 13})
        browser.wait_until('document.querySelector("#exercise") !== null && !document.querySelector("#exercise").hasAttribute("data-browser-check-pending")', "keyboard check submission")
        require(browser.exists('input[name=answer]'), "unknown check wording remains retryable")
        browser.navigate(browser.location())
        require(browser.evaluate('document.querySelector("input[name=answer]").value') == "unreviewed unit-check wording", "an unknown check response survives reload")
        if unit == "cafe":
            first = course["unitChecks"][unit][0]["presentations"][cue]
            wrong = next(answer for answer, result in first["answers"].items() if result == "conflicting")
            submit_answer(browser, wrong)
            require(not browser.exists('.model-answer'), "check feedback does not disclose an answer")
            next_task(browser)
            require(browser.exists('.session-completion form[action$="/learn"]'), "a failed check offers the relevant lesson")
            browser.navigate(browser.location())
            browser.click_and_wait('form[action$="/learn"] button')
            require(browser.location() == lesson_url, "revisiting resumes the existing lesson")
            browser.navigate(root)
            browser.click_and_wait(selector)
            check_url = browser.location()
            set_cue(browser, base_url, "sv" if course["target"] != "sv" else "fr")
            browser.navigate(check_url)
            require(browser.evaluate('document.documentElement.lang') == cue, "the check keeps its starting cue")
        for exercise in course["unitChecks"][unit]:
            model = exercise["presentations"][cue]["model"]["utterance"]["text"]
            if exercise["task"].get("item") == "lexical:PoliteAttention_Phrase":
                require(browser.count('.communication-context p') >= 2, "a potentially ambiguous phrase keeps its use visible")
                require(not browser.exists('.model-answer'), "the phrase model remains hidden during assessment")
            produce_answer(browser, model)
        require(browser.exists('.session-completion') and not browser.exists('form[action$="/learn"]'), "independent responses pass the whole unit")
        if unit == "cafe":
            browser.navigate(browser.location())
            set_cue(browser, base_url, cue)
            browser.navigate(root)
            require(browser.exists('#course-next form[action$="/locations/start"]'), "placement leads directly to the next unit")
            require(browser.exists(f'a[href="{urlparse(lesson_url).path}"]'), "placement preserves the other unfinished lesson")
            browser.click('.course-unit[data-course-unit="cafe"] > summary')
            browser.navigate(root + "/vocabulary")
            for item in ("water", "tea", "coffee", "ask-for-bill"):
                require(browser.exists(f'.vocabulary-collection[open] [data-vocabulary-item="named:{item}"]'),
                        "demonstrated vocabulary remains available after placement")
    browser.navigate(browser.location())
    for display_cue in course["cues"]:
        set_cue(browser, base_url, display_cue)
        browser.navigate(root)
        require(browser.evaluate('document.querySelector("progress").value === document.querySelector("progress").max'), "placed units cover the complete course")
        require(browser.count('[data-course-primary]') == 1
                and browser.exists(f'[data-course-primary][href="/courses/{cid}/practice"]'), "Learn recommends Practice after the course is complete")
        require(not browser.exists('form[action*="/checks/"]'), "a completed course offers no further placement checks")
        require(browser.exists(f'.course-paused a[href="{urlparse(last_lesson_url).path}"]')
                and browser.exists(f'.course-paused a[href="{urlparse(lesson_url).path}"]'), "course completion retains both saved lessons")
    browser.navigate(root)
    browser.navigate(last_lesson_url)
    for _ in range(2):
        model = browser.visible_text(".model-answer .production-source").strip()
        browser.click_and_wait('form:has(input[name=completion][value=study]) button')
        produce_answer(browser, model)
    browser.navigate(browser.location())
    set_cue(browser, base_url, cue)
    start_review(browser, base_url, cid)
    for _ in range(3):
        if browser.exists('input[name=answer]'):
            submit_answer(browser, "unreviewed completion fixture")
        change_exercise(browser, 'form[action$="/reveal"] button')
        change_exercise(browser, 'button[name=rating][value=good]')
        next_task(browser)
