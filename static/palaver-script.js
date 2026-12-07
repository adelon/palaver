(() => {
  "use strict";

  // Transient results outlive #exercise swaps, but never a full page reload.
  const pending = new Map();
  const mounted = new Map();
  const requests = new WeakMap();
  let bundle;
  function loadBundle(url) {
    if (!bundle) bundle = fetch(url, { credentials: 'same-origin' })
      .then(response => {
        if (!response.ok) throw new Error('Character data unavailable');
        return response.json();
      }).catch(error => { bundle = null; throw error; });
    return bundle;
  }
  const find = (panel, part) => panel.querySelector(`[data-script-${part}]`);
  const alive = session => session.panel.isConnected && mounted.get(session.panel) === session;
  const setFieldValue = (form, name, text) => { const input = form.elements.namedItem(name); if (input) input.value = text; };

  function showReady(session, report, focus = false) {
    const panel = session.panel;
    session.report = report;
    find(panel, 'reveal').hidden = true;
    find(panel, 'load-retry').hidden = true;
    find(panel, 'status').textContent = '';
    find(panel, 'ready').hidden = false;
    const summary = find(panel, 'summary');
    const label = report.outcome === panel.dataset.scriptQuizOutcome ? panel.dataset.scriptQuizLabel : panel.dataset.scriptRevealLabel;
    summary.textContent = `${label}. ${panel.dataset.scriptMistakesLabel.replace('{count}', report.totalMistakes)}`;
    setFieldValue(session.form, 'outcome', report.outcome);
    setFieldValue(session.form, 'totalMistakes', report.totalMistakes);
    if (focus) summary.focus({ preventScroll: true });
  }
  function freezeReport(session, outcome, totalMistakes) {
    if (!alive(session) || session.report) return;
    const report = Object.freeze({ outcome, totalMistakes });
    // Set this before cancelling: late quiz callbacks cannot revise a result.
    session.report = report;
    session.writer.cancelQuiz();
    session.writer.showCharacter({ duration: 0 });
    showReady(session, report, true);
  }
  function renderPending(session, entry) {
    showReady(session, entry.payload);
    for (const [name, text] of Object.entries(entry.payload)) setFieldValue(session.form, name, text);
    session.panel.querySelectorAll('[data-script-choice]').forEach(button => { button.disabled = true; });
    const retry = find(session.panel, 'retry');
    retry.hidden = entry.fatal;
    retry.disabled = entry.inFlight;
    find(session.panel, 'reconcile').hidden = !entry.fatal;
    find(session.panel, 'save-status').textContent = entry.inFlight
      ? session.panel.dataset.scriptSaving : entry.fatal
        ? session.panel.dataset.scriptConflict : session.panel.dataset.scriptSaveError;
  }
  async function start(session) {
    const panel = session.panel;
    find(panel, 'status').textContent = panel.dataset.scriptLoading;
    find(panel, 'load-retry').hidden = true;
    try {
      const data = (await loadBundle(panel.dataset.scriptAsset))[panel.dataset.scriptCharacter];
      if (!alive(session) || session.report) return;
      if (!data?.strokes?.length || data.strokes.length !== data.medians?.length) throw new Error('Missing character');
      const cell = find(panel, 'cell');
      const size = Math.max(1, cell.clientWidth);
      session.writer = HanziWriter.create(cell, panel.dataset.scriptCharacter, {
        width: size, height: size, padding: 16,
        showCharacter: false,
        showOutline: panel.dataset.scriptAuthored === 'true',
        outlineColor: '#DDDDDD',
        showHintAfterMisses: 1,
        strokeHighlightSpeed: 1.5,
        markStrokeCorrectAfterMisses: false,
        acceptBackwardsStrokes: false,
        charDataLoader: () => data
      });
      await session.writer.quiz({
        onMistake: result => {
          if (alive(session) && !session.report) session.mistakes = result.totalMistakes;
        },
        onComplete: result => freezeReport(session, panel.dataset.scriptQuizOutcome, result.totalMistakes)
      });
      if (!alive(session) || session.report) return;
      find(panel, 'status').textContent = '';
      find(panel, 'reveal').disabled = false;
    } catch (_) {
      if (!alive(session)) return;
      bundle = null;
      session.writer?.destroy();
      session.writer = null;
      find(panel, 'status').textContent = panel.dataset.scriptLoadError;
      find(panel, 'load-retry').hidden = false;
    }
  }
  function acknowledged(panel, entry) {
    const d = panel?.dataset;
    const p = entry.payload;
    return d?.scriptCompleted === 'true' && d.scriptAttempt === entry.attempt &&
      d.scriptOutcome === p.outcome && d.scriptMistakes === String(p.totalMistakes) &&
      d.scriptCompletion === p.completion && (d.scriptRating || '') === (p.rating || '');
  }
  function refresh() {
    // Dispose only detached nodes. A vetoed swap never tears down a live quiz.
    for (const [panel, session] of mounted) {
      if (!panel.isConnected) {
        mounted.delete(panel);
        session.writer?.destroy();
        session.listeners.abort();
      }
    }
    document.querySelectorAll('[data-script-attempt]').forEach(panel => {
      const attempt = panel.dataset.scriptAttempt;
      const entry = pending.get(attempt);
      if (panel.dataset.scriptCompleted === 'true') {
        if (entry && acknowledged(panel, entry)) pending.delete(attempt);
        return;
      }
      if (mounted.has(panel)) return;
      const session = { panel, form: find(panel, 'form'), writer: null, report: null, mistakes: 0, listeners: new AbortController() };
      mounted.set(panel, session);
      find(panel, 'interactive').hidden = false;
      find(panel, 'load-retry').addEventListener('click', () => start(session), { signal: session.listeners.signal });
      find(panel, 'reveal').addEventListener('click', () => freezeReport(session, panel.dataset.scriptRevealOutcome, session.mistakes), { signal: session.listeners.signal });
      if (entry) {
        // Restore the frozen result without mounting a second quiz.
        find(panel, 'cell').textContent = panel.dataset.scriptCharacter;
        renderPending(session, entry);
      } else {
        find(panel, 'ready').hidden = true;
        find(panel, 'reveal').hidden = false;
        find(panel, 'reveal').disabled = true;
        start(session);
      }
    });
  }
  // Capture before htmx serializes the ordinary form. No per-stroke requests.
  document.addEventListener('submit', event => {
    const form = event.target;
    if (!form.matches?.('[data-script-form]')) return;
    const panel = form.closest('[data-script-attempt]');
    const session = mounted.get(panel);
    if (!session?.report) { event.preventDefault(); event.stopImmediatePropagation(); return; }
    const attempt = panel.dataset.scriptAttempt;
    let entry = pending.get(attempt);
    if (entry?.inFlight || entry?.fatal) { event.preventDefault(); event.stopImmediatePropagation(); return; }
    if (!entry) {
      const completion = form.elements.namedItem('completion').value;
      const rating = event.submitter?.dataset.scriptChoice;
      if (form.elements.namedItem('rating') !== null && !Array.from(form.querySelectorAll('[data-script-choice]')).some(choice => choice.dataset.scriptChoice === rating)) {
        event.preventDefault(); event.stopImmediatePropagation(); return;
      }
      const payload = Object.freeze({ ...session.report, completion,
        ...(form.elements.namedItem('rating') !== null ? { rating } : {}) });
      entry = { attempt, payload, inFlight: false, fatal: false };
      pending.set(attempt, entry);
    }
    for (const [name, text] of Object.entries(entry.payload)) setFieldValue(form, name, text);
  }, true);
  document.addEventListener('htmx:before:request', event => {
    const ctx = event.detail?.ctx;
    const panel = ctx?.sourceElement?.closest?.('[data-script-attempt]');
    if (!ctx?.sourceElement?.matches?.('[data-script-form]')) return;
    const entry = pending.get(panel.dataset.scriptAttempt);
    if (!entry || entry.inFlight || entry.fatal) { event.preventDefault(); return; }
    requests.set(ctx, entry);
    entry.inFlight = true;
    renderPending(mounted.get(panel), entry);
  });
  const navigationRequired = status => [400, 401, 403, 404, 409, 410, 413, 422].includes(status);
  function failed(entry, fatal = false) {
    entry.inFlight = false;
    entry.fatal = fatal;
    for (const session of mounted.values()) {
      if (alive(session) && session.panel.dataset.scriptAttempt === entry.attempt) renderPending(session, entry);
    }
  }
  document.addEventListener('htmx:before:swap', event => {
    const ctx = event.detail?.ctx;
    const entry = ctx && requests.get(ctx);
    if (!entry) return;
    const status = ctx.response?.status;
    const response = new DOMParser().parseFromString(ctx.text || '', 'text/html');
    const marker = response.querySelector('[data-script-completed="true"]');
    if (status >= 200 && status < 300 && acknowledged(marker, entry)) return;
    event.preventDefault();
    failed(entry, navigationRequired(status));
  });
  document.addEventListener('htmx:finally:request', event => {
    const ctx = event.detail?.ctx;
    const entry = ctx && requests.get(ctx);
    // Includes transport errors, cancelled swaps, and non-swapping responses.
    if (entry && pending.has(entry.attempt) && entry.inFlight) {
      failed(entry, navigationRequired(ctx.response?.status));
    }
  });
  document.addEventListener('htmx:after:swap', refresh);
  document.addEventListener('DOMContentLoaded', () => {
    refresh();
    new MutationObserver(() => {
      if ([...mounted.keys()].some(panel => !panel.isConnected)) refresh();
    }).observe(document.body, { childList: true, subtree: true });
  });
  window.addEventListener('pagehide', () => {
    for (const session of mounted.values()) {
      session.writer?.destroy();
      session.listeners.abort();
    }
    mounted.clear();
  });
  window.addEventListener('pageshow', refresh);
})();
