import json


def home_courses(browser, group):
    return browser.evaluate('Array.from(document.querySelectorAll(' + json.dumps("#" + group + " .course-summary__link") + '), e => e.pathname.split("/").pop())')


def session_complete(browser):
    return browser.exists(".session-completion")


def set_cue(browser, base_url, cue):
    browser.navigate(base_url + "/")
    browser.evaluate('document.querySelector("select[name=language]").value = ' + json.dumps(cue))
    if browser.evaluate('document.documentElement.classList.contains("js")'):
        browser.evaluate('document.documentElement.setAttribute("data-browser-check-navigation", "pending")')
        browser.evaluate('document.querySelector("select[name=language]").dispatchEvent(new Event("change", {bubbles: true}))')
        browser.wait_until('document.readyState === "complete" && !document.documentElement.hasAttribute("data-browser-check-navigation")', "language selection")
    else:
        browser.click_and_wait('form[action="/preferences"] button')
    require(browser.evaluate("document.documentElement.lang") == cue, "language selection persists")


def match_words(browser, answers):
    cues = browser.evaluate('Array.from(document.querySelectorAll("[data-match-side=left]:not(:disabled) .match-item__label"), e => e.textContent)')
    require(bool(cues), "matching has remaining pairs")
    for cue in cues:
        require(cue in answers, "known matching cue: " + cue)
        change_exercise(browser, match_selector(browser, "left", cue))
        change_exercise(browser, match_selector(browser, "right", answers[cue]))
    next_task(browser)


def match_selector(browser, side, label):
    key = browser.evaluate('Array.from(document.querySelectorAll("[data-match-side=' + side + ']:not(:disabled)"))'
        '.find(e => e.querySelector(".match-item__label").textContent === ' + json.dumps(label) + ')?.value')
    require(key is not None, f"matching {side} expression {label}")
    return f'[data-match-side={side}][value={json.dumps(key)}]'


def produce_answer(browser, answer):
    submit_answer(browser, answer)
    require(browser.exists('#exercise a.button'), "production accepted")
    next_task(browser)


def submit_answer(browser, answer):
    browser.evaluate('document.querySelector("input[name=answer]").value = ' + json.dumps(answer))
    change_exercise(browser, 'form[action$="/submit"] button[type=submit]')


def choose_by_shortcut(browser, selector):
    key = browser.evaluate('document.querySelector(' + json.dumps(selector) + ').dataset.shortcut')
    browser.mark_exercise()
    browser.call("Input.dispatchKeyEvent", {"type": "keyDown", "key": key, "code": "Digit" + key, "windowsVirtualKeyCode": 48 + int(key)})
    browser.call("Input.dispatchKeyEvent", {"type": "keyUp", "key": key, "code": "Digit" + key, "windowsVirtualKeyCode": 48 + int(key)})
    browser.wait_until('document.querySelector("#exercise") !== null && !document.querySelector("#exercise").hasAttribute("data-browser-check-pending")', "keyboard choice transition")


def open_lesson(browser, base_url, course, lesson):
    """Open teaching; isolated later-lesson scenarios first establish placement."""
    browser.navigate(base_url + "/courses/" + course)
    selector = f'form[action$="/{lesson}/start"]'
    saved = f'a[data-resume-lesson="{lesson}"]'
    if browser.exists(saved):
        open_course_section(browser, saved)
        browser.click_and_wait(saved)
    elif browser.exists(selector):
        open_course_section(browser, selector)
        browser.click_and_wait(selector + " button")
    else:
        prepare_lesson_through_checks(browser, base_url, course, lesson)


def start_lesson(browser, base_url, course, lesson):
    open_lesson(browser, base_url, course, lesson)
    while not browser.exists("#exercise"):
        old = browser.evaluate('document.querySelector("input[name=step]").value')
        browser.click('form[action$="/continue"] button')
        browser.wait_until('document.querySelector("#exercise") !== null || (document.querySelector("input[name=step]") && document.querySelector("input[name=step]").value !== ' + json.dumps(old) + ')', "lesson introduction")


def prepare_lesson_through_checks(browser, base_url, cid, lesson):
    """Pass earlier units, then leave the target unit check at the requested lesson."""
    course = next(course for course in browser.content_report["courses"] if course["course"] == cid)
    checks = {unit: [{"lesson": entry["lesson"],
                      "models": {cue: material["model"]["utterance"]["text"]
                                 for cue, material in entry["presentations"].items()}}
                     for entry in entries] for unit, entries in course["unitChecks"].items()}
    root = base_url + "/courses/" + cid
    url = browser.evaluate('''(async () => {
      const checks = ''' + json.dumps(checks) + ''';
      const lesson = ''' + json.dumps(lesson) + ''';
      const root = ''' + json.dumps(root) + ''';
      const parse = text => new DOMParser().parseFromString(text, "text/html");
      async function get(url) {
        const response = await fetch(url);
        if (!response.ok) throw new Error("Fixture GET failed: " + response.status);
        return {doc: parse(await response.text()), url: response.url};
      }
      async function post(page, selector, fields = {}) {
        const form = page.doc.querySelector(selector);
        if (!form) throw new Error("Missing fixture form: " + selector);
        const body = new URLSearchParams(new FormData(form));
        for (const [key, value] of Object.entries(fields)) body.set(key, value);
        const response = await fetch(new URL(form.getAttribute("action"), page.url), {method: "POST", body});
        if (!response.ok) throw new Error("Fixture POST failed: " + response.status);
        return {doc: parse(await response.text()), url: response.url};
      }
      async function reviewEarlierUnits() {
        let page = await get(root + "/practice");
        // Placement supplies first reviews. Settle those fixture cards so the
        // scenario can inspect the new lesson's own review effects precisely.
        for (let batch = 0; batch < 40; batch++) {
          if (!page.doc.querySelector('form[action$="/review"]')) return;
          page = await post(page, 'form[action$="/review"]');
          const run = page.url;
          for (let card = 0; card < 10 && page.doc.querySelector('#exercise'); card++) {
            if (page.doc.querySelector('input[name="answer"]'))
              page = await post(page, '#exercise form:has(input[name="answer"])', {answer: "unreviewed fixture answer"});
            page = await post(page, 'form[action$="/reveal"]');
            page = await post(page, 'form:has(button[name="rating"])', {rating: "good"});
            page = await get(run);
          }
          if (!page.doc.querySelector('.session-completion')) throw new Error("Fixture review did not finish");
          page = await get(root + "/practice");
        }
        throw new Error("Fixture reviews did not settle");
      }
      let page = await get(root);
      for (let count = 0; count < Object.keys(checks).length; count++) {
        const form = page.doc.querySelector('form[action*="/checks/"]');
        if (!form) throw new Error("No available check for " + lesson);
        const unit = form.getAttribute("action").split("/").at(-2);
        const entries = checks[unit];
        page = await post(page, 'form[action*="/checks/"]');
        const run = page.url;
        const cue = page.doc.documentElement.lang;
        for (const entry of entries) {
          if (entry.lesson === lesson) {
            page = await post(page, 'form[action$="/learn"]');
            if (count > 0) await reviewEarlierUnits();
            return page.url;
          }
          page = await post(page, '#exercise form:has(input[name="answer"])',
            {answer: entry.models[cue]});
          if (!page.doc.querySelector('#exercise a.button')) throw new Error("Fixture check answer did not advance");
          page = await get(run);
        }
        if (!page.doc.querySelector('.session-completion') || page.doc.querySelector('form[action$="/learn"]'))
          throw new Error("Fixture check did not pass");
        page = await get(root);
      }
      throw new Error("Lesson has no reachable check: " + lesson);
    })()''')
    browser.navigate(url)


def open_course_section(browser, selector):
    """Open the outline containing an activity through its native controls."""
    if selector.startswith('[data-lesson-reference=') and not browser.exists(selector):
        browser.click_and_wait('.course-nav a[href$="/reference"]')
    browser.evaluate('''(() => {
      const node = document.querySelector(''' + json.dumps(selector) + ''');
      if (!node) throw new Error("Missing course activity");
      const ancestors = [];
      for (let parent = node.parentElement; parent; parent = parent.parentElement) {
        if (parent.tagName === "DETAILS" && !parent.open) ancestors.unshift(parent);
      }
      for (const details of ancestors) details.querySelector(":scope > summary").click();
    })()''')


def change_exercise(browser, selector):
    browser.mark_exercise()
    browser.click(selector)
    browser.wait_until('document.querySelector("#exercise") !== null && !document.querySelector("#exercise").hasAttribute("data-browser-check-pending")', "exercise transition")


def next_task(browser):
    browser.click_and_wait('#exercise a.button')


def review_available(browser, base_url, course):
    """Inspect the learner's Practice page without disturbing open Reference topics."""
    url = json.dumps(base_url + "/courses/" + course + "/practice")
    return browser.evaluate("""(async () => {
      const response = await fetch(""" + url + """);
      if (!response.ok) throw new Error("Practice query failed: " + response.status);
      const page = new DOMParser().parseFromString(await response.text(), "text/html");
      return page.querySelector('form[action$="/review"]') !== null;
    })()""")


def start_review(browser, base_url, course):
    browser.navigate(base_url + "/courses/" + course + "/practice")
    browser.click_and_wait('form[action$="/review"] button')


def require(condition, message):
    if not condition:
        raise RuntimeError(message)
