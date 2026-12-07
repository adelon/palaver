(() => {
  "use strict";

  document.documentElement.classList.add("js");

  const editableTags = new Set(["INPUT", "TEXTAREA", "SELECT"]);

  const composingAnswerInputs = new WeakSet();
  document.addEventListener("compositionstart", (event) => {
    if (event.target.matches?.(".production-form input[name=answer], .interaction-form input[data-interaction-check]")) {
      composingAnswerInputs.add(event.target);
    }
  });
  document.addEventListener("compositionend", (event) => {
    composingAnswerInputs.delete(event.target);
  });
  document.addEventListener("keydown", (event) => {
    if (event.key === "Enter" && event.target.matches?.(".production-form input[name=answer], .interaction-form input[data-interaction-check]") &&
        (event.isComposing || composingAnswerInputs.has(event.target))) {
      event.preventDefault();
      event.stopImmediatePropagation();
    }
  }, true);

  document.addEventListener("keydown", (event) => {
    const input = event.target;
    if (event.key !== "Enter" || event.defaultPrevented || event.altKey || event.ctrlKey ||
        event.metaKey || event.shiftKey || !input.matches?.(".interaction-form input[data-interaction-check]")) return;
    const button = Array.from(input.form.elements).find((element) =>
      element instanceof HTMLButtonElement && element.name === "action" &&
      element.value === input.dataset.interactionCheck);
    if (button) {
      event.preventDefault();
      input.form.requestSubmit(button);
    }
  });

  document.addEventListener("change", (event) => {
    const select = event.target;
    if (!(select instanceof HTMLSelectElement) || !select.matches("[data-auto-submit]")) {
      return;
    }

    select.form?.requestSubmit();
  });

  document.addEventListener("htmx:before:swap", (event) => {
    const response = event.detail?.ctx?.response;
    if (
      !response ||
      response.status < 400 ||
      response.headers.get("X-Palaver-Htmx-Error") === "true"
    ) {
      return;
    }

    event.preventDefault();
  });

  // One transient playback session. Exercise state remains entirely server-owned.
  const speechAudio = new Audio();
  let speechSession = null;
  let speechRequest = 0;

  function speechStatus(session, message) {
    session.form.querySelector("[data-speech-status]").textContent = message;
  }

  function clearSpeech() {
    speechRequest += 1;
    speechAudio.pause();
    speechAudio.removeAttribute("src");
    if (speechSession) {
      speechSession.controller?.abort();
      speechSession.button.disabled = false;
      speechStatus(speechSession, "");
      if (speechSession.url) URL.revokeObjectURL(speechSession.url);
    }
    speechSession = null;
  }

  async function playSpeech(session, request) {
    if (speechSession !== session || request !== speechRequest || !session.form.isConnected) return;
    try {
      speechAudio.currentTime = 0;
      await speechAudio.play();
      if (speechSession === session && request === speechRequest) speechStatus(session, "");
    } catch (error) {
      if (speechSession !== session || request !== speechRequest) return;
      speechStatus(session, error.name === "NotAllowedError"
        ? session.form.dataset.speechReady : session.form.dataset.speechUnavailable);
    }
  }

  document.addEventListener("submit", async (event) => {
    const form = event.target;
    if (!(form instanceof HTMLFormElement) || !form.matches("[data-speech-form]")) return;
    event.preventDefault();
    if (speechSession?.form === form && speechSession.url) {
      await playSpeech(speechSession, speechRequest);
      return;
    }
    clearSpeech();
    const request = speechRequest;
    const session = { form, button: form.querySelector("button"), controller: new AbortController(), url: null };
    speechSession = session;
    session.button.disabled = true;
    speechStatus(session, form.dataset.speechPreparing);
    try {
      const response = await fetch(form.action, {
        method: "POST", body: new URLSearchParams(new FormData(form)),
        credentials: "same-origin", signal: session.controller.signal
      });
      if (!response.ok || response.headers.get("Content-Type")?.split(";")[0] !== "audio/wav") {
        throw new Error("Audio request failed");
      }
      const blob = await response.blob();
      if (request !== speechRequest || speechSession !== session || !form.isConnected) return;
      session.url = URL.createObjectURL(blob);
      speechAudio.src = session.url;
      await playSpeech(session, request);
    } catch (error) {
      if (request === speechRequest && speechSession === session && error.name !== "AbortError") {
        speechStatus(session, form.dataset.speechUnavailable);
      }
    } finally {
      session.button.disabled = false;
      if (speechSession === session) session.controller = null;
    }
  });

  document.addEventListener("htmx:before:swap", (event) => {
    const target = event.detail?.ctx?.target;
    // Check after all before-swap listeners have had the chance to veto it.
    queueMicrotask(() => {
      if (event.defaultPrevented || !speechSession) return;
      const form = speechSession.form;
      if (!form.isConnected || (target instanceof Element &&
          (target.contains(form) || target === form.closest("#exercise")))) clearSpeech();
    });
  });
  window.addEventListener("pagehide", clearSpeech);

  document.addEventListener("htmx:after:swap", (event) => {
    const target = event.detail?.ctx?.target;
    const completionAction = swappedElement(target, "[data-focus-after-swap]");
    if (completionAction instanceof HTMLElement) {
      completionAction.focus({ preventScroll: true });
      return;
    }

    const interaction = swappedElement(target, ".interaction-form");
    if (interaction instanceof HTMLElement) {
      const focus = swappedElement(target, ".interaction-form [data-interaction-focus]") ||
        interaction.querySelector("input[data-interaction-check], input[type=radio]") ||
        swappedElement(target, "#interaction-feedback");
      focus?.focus({ preventScroll: true });
      return;
    }

    const productionInput = swappedElement(target, "#production-answer");
    if (productionInput instanceof HTMLElement) {
      productionInput.focus({ preventScroll: true });
      return;
    }

    const feedback = swappedElement(target, "#exercise-feedback");
    if (feedback instanceof HTMLElement) {
      feedback.focus({ preventScroll: true });
    }
  });

  document.addEventListener("DOMContentLoaded", focusFragmentHeading);
  window.addEventListener("load", () => {
    if (window.location.hash === "#story-active-beat") {
      // Run after the browser has handled the fragment, which suppresses
      // native autofocus. Preserve the scroll position at the new beat.
      window.requestAnimationFrame(() => {
        const action = document.querySelector(".story-beat--active [autofocus]");
        if (action instanceof HTMLElement) {
          action.focus({ preventScroll: true });
        }
      });
    }
  });

  document.addEventListener("keydown", (event) => {
    if (event.target instanceof Element && event.target.closest("[data-speech-form]")) return;
    const returnToCourse = document.querySelector("[data-lesson-success-return]");
    if (
      returnToCourse instanceof HTMLAnchorElement &&
      (event.key === "Enter" || event.key === "Escape") &&
      !event.defaultPrevented &&
      !event.altKey &&
      !event.ctrlKey &&
      !event.metaKey &&
      !event.shiftKey
    ) {
      event.preventDefault();
      returnToCourse.click();
      return;
    }

    if (
      event.defaultPrevented ||
      event.altKey ||
      event.ctrlKey ||
      event.metaKey ||
      event.shiftKey ||
      !/^[1-9]$/.test(event.key)
    ) {
      return;
    }

    const activeElement = document.activeElement;
    if (activeElement && editableTags.has(activeElement.tagName)) {
      return;
    }

    const exercise = document.getElementById("exercise");
    if (!exercise) {
      return;
    }

    if (
      activeElement &&
      activeElement !== document.body &&
      activeElement !== document.documentElement &&
      !exercise.contains(activeElement)
    ) {
      return;
    }

    const button = shortcutButton(exercise, event.key);
    if (!button) {
      return;
    }

    event.preventDefault();
    button.click();
  });

  function shortcutButton(exercise, key) {
    const matchSide = activeMatchSide(exercise);
    if (matchSide) {
      return exercise.querySelector(
        `[data-match-side="${matchSide}"][data-shortcut="${key}"]:not(:disabled)`,
      );
    }

    return exercise.querySelector(`[data-shortcut="${key}"]:not(:disabled)`);
  }

  function activeMatchSide(exercise) {
    if (!exercise.querySelector("[data-match-side]")) {
      return null;
    }

    const selectedItem = exercise.querySelector(
      '[data-match-side][aria-pressed="true"]:not(:disabled)',
    );
    if (!selectedItem) {
      return "left";
    }

    return selectedItem.dataset.matchSide === "left" ? "right" : "left";
  }

  function swappedElement(target, selector) {
    if (target instanceof Element && target.isConnected) {
      if (target.matches(selector)) {
        return target;
      }

      const nestedElement = target.querySelector(selector);
      if (nestedElement) {
        return nestedElement;
      }
    }

    return document.querySelector(selector);
  }

  function focusFragmentHeading() {
    if (window.location.hash !== "#lesson-complete") {
      return;
    }

    const heading = document.getElementById("lesson-complete");
    if (heading instanceof HTMLElement) {
      heading.focus({ preventScroll: true });
    }
  }
})();
