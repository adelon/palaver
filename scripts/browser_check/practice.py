import json
from .actions import (
    change_exercise, match_words, next_task, open_course_section, open_lesson,
    produce_answer, require, review_available, session_complete, set_cue, start_lesson,
    start_review,
)


def check_mixed_practice(browser, base_url, enhanced):
    for course, target in [("a1-de", "de"), ("mandarin-writing", "cmn-Hans")]:
        root = base_url + "/courses/" + course

        browser.clear_cookies()
        cue = "en"
        set_cue(browser, base_url, cue)
        browser.navigate(root + "/vocabulary")
        models = browser.evaluate('Object.fromEntries(Array.from(document.querySelectorAll(".vocabulary-entry"), e => '
            '[e.querySelector(".vocabulary-entry__meaning p").textContent, e.querySelector("dt").textContent]))')

        def finish_session():
            seen = set()
            for _ in range(10):
                if session_complete(browser):
                    break
                if browser.exists('[data-match-side=left]'):
                    seen.add("matching")
                    match_words(browser, models)
                elif browser.exists('input[name=answer]'):
                    seen.add("production")
                    prompt = browser.visible_text('#exercise .production-source')
                    require(prompt in models, "mixed production uses vocabulary already taught")
                    produce_answer(browser, models[prompt])
                else:
                    seen.add("recall")
                    change_exercise(browser, 'form[action$="/reveal"] button')
                    change_exercise(browser, 'button[name=rating][value=good]')
                    next_task(browser)
            require(session_complete(browser), "a mixed session has a bounded, reachable end")
            return seen

        start_lesson(browser, base_url, course, "first-contact")
        finish_session()
        start_lesson(browser, base_url, course, "everyday-replies")
        lesson_url = browser.location()
        if target == "de":
            start_review(browser, base_url, course)
            review_url = browser.location()
        for index in range(2):
            browser.navigate(root + "/practice")
            browser.click_and_wait('[data-practice-next] button')
            practice_url = browser.location()
            if target == "de" and index == 0:
                for _ in range(2):
                    browser.navigate(root + "/vocabulary")
                    browser.click_and_wait('[data-vocabulary-next] button')
                    finish_session()
                browser.navigate(root + "/vocabulary")
                require(browser.exists('[data-vocabulary-next] .vocabulary-preview'), "Vocabulary cleared the fresh review queue")
                browser.navigate(root + "/practice")
                require(not browser.exists('form[action$="/review"]'), "a saved review takes the place of a fresh start")
                browser.click_and_wait('[data-review-resume]')
                require(browser.location() == review_url, "Practice resumes the frozen review after Vocabulary clears the queue")
                finish_session()
            other_cue = "fr"
            set_cue(browser, base_url, other_cue)
            browser.navigate(root + "/practice")
            require(browser.evaluate('document.querySelector("[data-practice-next] a").href') == practice_url, "Practice resumes its saved session")
            browser.click_and_wait('[data-practice-next] a')
            require(browser.evaluate('document.documentElement.lang') == cue, "mixed practice keeps the cue in which it started")
            seen = finish_session()
            require("matching" in seen, "mixed practice includes covered exercises")
            if target == "de" and index == 1:
                require("recall" not in seen, "a new mixed run leaves future reviews alone")
            else:
                require("recall" in seen, "the saved mixed plan includes its scheduled recalls")
            require(browser.exists(f'.session-next a[href={json.dumps(lesson_url.removeprefix(base_url))}]'), "practice completion resumes the unfinished course lesson")
            set_cue(browser, base_url, cue)
        browser.navigate(root)
        require(browser.evaluate('document.querySelector("[data-course-primary]").href') == lesson_url, "mixed practice preserves course position")
        require(not review_available(browser, base_url, course), "the shared review queue is caught up")
        browser.navigate(root + '/practice')
        require(browser.exists('[data-practice-next] form'), "caught-up learners can still start useful mixed practice")
        if target == "de":
            browser.navigate(root + '/practice')
            browser.navigate(root + '/reference/first-contact#reference-first-contact')
    browser.clear_cookies()
    browser.navigate(base_url)


def check_vocabulary(browser, base_url, enhanced):
    speech = browser.speech
    for course, target in [("a1-de", "de"), ("mandarin-writing", "cmn-Hans")]:
        root = base_url + "/courses/" + course
        vocabulary_url = root + "/vocabulary"

        browser.clear_cookies()
        cue = "en"
        set_cue(browser, base_url, cue)
        browser.navigate(root)
        open_lesson(browser, base_url, course, "cafe-preferences")
        preference_run = browser.location()
        require(browser.exists('input[name=step][value="study:named:coffee"]'), "a new lesson prepares its missing word directly")
        browser.click_and_wait('form[action$="/continue"] button')
        require(browser.exists('input[name=step][value="study:named:tea"]'), "preparation is a short sequence of the lesson's actual words")
        browser.navigate(vocabulary_url)
        require(browser.exists('.vocabulary-collection[open] [data-vocabulary-item="named:coffee"]')
                and not browser.exists('.vocabulary-collection[open] [data-vocabulary-item="named:tea"]'),
                "lesson preparation enrolls only its acknowledged word immediately")
        other_cue = "fr"
        set_cue(browser, base_url, other_cue)
        browser.navigate(root)
        browser.click_and_wait('.course-paused [data-resume-lesson="cafe-preferences"]')
        require(browser.location() == preference_run and browser.evaluate("document.documentElement.lang") == cue,
                "resuming word preparation keeps the lesson and its original cue")
        require(browser.exists('input[name=step][value="study:named:tea"]'), "preparation resumes the exact outstanding word")
        browser.navigate(browser.location())
        browser.click_and_wait('form[action$="/continue"] button')
        require(browser.exists('.study-example'), "word preparation leads directly to contextual teaching")
        set_cue(browser, base_url, cue)
        browser.navigate(root)
        opening = 'form[action$="/cafe-orders/start"]'
        open_course_section(browser, opening)
        browser.click_and_wait(opening + " button")
        require(browser.exists('input[name=step][value="introduce:named:water"]'), "a second lesson retains only its unseen word")
        browser.click_and_wait('form[action$="/continue"] button')
        require(browser.exists('.study-example'), "already introduced drinks are not taught again")

        browser.clear_cookies()
        set_cue(browser, base_url, cue)
        browser.navigate(vocabulary_url)
        if target == "de":
            if enhanced:
                browser.click(".vocabulary-entry [data-speech-form] button")
                browser.wait_until('document.querySelector(".vocabulary-entry [data-speech-status]").textContent !== "" && !document.querySelector(".vocabulary-entry [data-speech-form] button").disabled', "vocabulary audio")
            else:
                browser.click_and_wait(".vocabulary-entry [data-speech-form] button")
                browser.navigate(vocabulary_url)
            require(speech.requests[-1] == ("de", "Hallo"), "browsing audio uses the curated target form")
            browser.navigate(base_url)
            require(not browser.exists("#active-courses"), "listening to a collection entry does not enroll vocabulary")
            browser.navigate(vocabulary_url)

        browser.click_and_wait('[data-vocabulary-next] button')
        study_url = browser.location()
        require(browser.exists(".study-expression"), "new words are taught before recall")
        browser.click_and_wait('form[action$="/continue"] button')
        saved_step = browser.evaluate('document.querySelector("input[name=step]").value')
        other_cue = "fr"
        set_cue(browser, base_url, other_cue)
        browser.navigate(vocabulary_url)
        require(browser.evaluate('document.querySelector("[data-vocabulary-next] a").href') == study_url, "unfinished vocabulary resumes before another session is offered")
        browser.click_and_wait('[data-vocabulary-next] a')
        require(browser.evaluate("document.documentElement.lang") == cue, "vocabulary keeps its session cue")
        require(browser.evaluate('document.querySelector("input[name=step]").value') == saved_step, "vocabulary resumes its exact study card")
        for _ in range(2):
            browser.click_and_wait('form[action$="/continue"] button')
        require(session_complete(browser), "a three-word study batch has a clear end")
        require(browser.exists('.session-completion a[href$="/vocabulary"]'), "vocabulary completion returns to its own destination")
        set_cue(browser, base_url, cue)
        browser.navigate(base_url + "/courses/" + course)
        browser.click_and_wait('[data-course-primary]')
        lesson_url = browser.location()
        require(browser.exists('input[name=step][value="introduce:lexical:ThanksResponse_Phrase"]'), "Learn omits the three words already studied in Vocabulary")
        browser.navigate(vocabulary_url)
        require(browser.count('.vocabulary-collection[open] .vocabulary-entry') == 3, "studied words share the collection's learning state")
        browser.navigate(vocabulary_url)
        browser.click_and_wait('[data-vocabulary-next] button')
        require(browser.exists('#exercise form[action$="/reveal"]'), "introduced words become recall cards")
        review_url = browser.location()
        browser.navigate(vocabulary_url)
        browser.click_and_wait('[data-vocabulary-next] a')
        require(browser.location() == review_url, "vocabulary review resumes its saved card")
        for _ in range(3):
            change_exercise(browser, 'form[action$="/reveal"] button')
            change_exercise(browser, 'button[name=rating][value=good]')
            next_task(browser)
        require(session_complete(browser), "vocabulary review has a clear end")
        browser.navigate(base_url + "/courses/" + course)
        require(browser.evaluate('document.querySelector("[data-course-primary]").href') == lesson_url, "vocabulary leaves the unfinished course lesson intact")
        require(not review_available(browser, base_url, course), "course review sees the same completed word assessments")
        browser.navigate(vocabulary_url)
        require(browser.exists('[data-vocabulary-next] .vocabulary-preview'), "caught-up review offers the next vocabulary batch")
        start_lesson(browser, base_url, course, "cafe-bill")
        bill_run = browser.location()
        bill = browser.visible_text('.study-example .production-source')
        browser.click_and_wait('form:has(input[name=completion][value=study]) button')
        require(browser.exists('input[name=answer]'), "contextual study leads directly to required recall")
        browser.navigate(vocabulary_url)
        require(browser.exists('.vocabulary-collection[open] [data-vocabulary-item="named:ask-for-bill"]'),
                "contextual study enrolls a fixed expression before the lesson is finished")
        browser.click_and_wait('[data-vocabulary-next] button')
        require(browser.exists('input[name=answer]'), "Vocabulary reuses the phrase's communicative recall")
        produce_answer(browser, bill)
        require(session_complete(browser), "one new phrase has one review, without a duplicate word card")
        browser.navigate(bill_run)
        require(browser.exists('input[name=answer]'), "vocabulary review preserves the required course exercise")
        produce_answer(browser, bill)
        require(session_complete(browser), "the contextual lesson remains completable after vocabulary review")
        browser.navigate(vocabulary_url)
        if target == "de":
            # Learn answers from the visible collection, as a learner can. Typed
            # phrase recall must not use reveal-and-rate to claim unaided recall.
            models = browser.evaluate('Object.fromEntries(Array.from(document.querySelectorAll(".vocabulary-entry"), e => '
                '[e.querySelector(".vocabulary-entry__meaning p").textContent, e.querySelector("dt").textContent]))')
            remaining_phrases = set(browser.evaluate('''["ask-time", "ask-for-help"].map(item =>
                document.querySelector('[data-vocabulary-item="named:' + item + '"] .vocabulary-entry__meaning p').textContent)'''))
            recalled_phrases = set()
            for _ in range(24):
                if not browser.exists('[data-vocabulary-next] form'):
                    break
                study = browser.exists('[data-vocabulary-next] .vocabulary-preview')
                browser.click_and_wait('[data-vocabulary-next] button')
                for _ in range(3):
                    if session_complete(browser):
                        break
                    if study:
                        browser.click_and_wait('form[action$="/continue"] button')
                    elif browser.exists('input[name=answer]'):
                        prompt = browser.visible_text('.communication-context .production-source')
                        require(prompt in models, "a phrase recall uses the same meaning as its vocabulary entry")
                        recalled_phrases.add(prompt)
                        produce_answer(browser, models[prompt])
                    else:
                        change_exercise(browser, 'form[action$="/reveal"] button')
                        change_exercise(browser, 'button[name=rating][value=good]')
                        next_task(browser)
                require(session_complete(browser), "each vocabulary batch remains bounded")
                browser.navigate(vocabulary_url)
            require(recalled_phrases == remaining_phrases,
                    f"the remaining time and help expressions share Vocabulary recall: {recalled_phrases} vs {remaining_phrases}")
            require(not browser.exists('[data-vocabulary-next] form'), "a fully caught-up collection offers no empty session")
            require(browser.exists(f'[data-vocabulary-next] a[href="/courses/{course}"]'), "caught-up Vocabulary leads back to Learn")
            browser.navigate(vocabulary_url)
    browser.clear_cookies()
    browser.navigate(base_url)
