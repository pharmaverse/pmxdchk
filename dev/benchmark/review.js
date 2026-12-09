"use strict";

// The review form of a case. Drafts stay in this browser. Submitting opens
// GitHub's new-discussion composer with the answers filled in: the page holds
// no credentials, so the reviewer still selects "Start discussion" there.
// Submitting or skipping then moves on through the review queue.
(() => {
  const form = document.querySelector(".review-form");
  if (!form) return;
  form.hidden = false;

  // Browsers and proxies reject very long links; a longer review opens with
  // the title only and the text is shown here to paste.
  const LINK_LIMIT = 8000;
  const name = form.dataset.benchmark;
  const version = form.dataset.version;
  const draftKey = "pmxdchk-benchmark-review:" + name;
  // What was reviewed is kept by version: a reworked case is offered again.
  const doneKey = "pmxdchk-benchmark-reviewed:" + name + "@" + version;
  const questions = Array.from(form.querySelectorAll(".review-question"));
  const comments = form.elements.comments;
  const feedback = form.querySelector(".review-feedback");
  const prepared = form.querySelector(".review-prepared");

  const answer = (fieldset) => {
    const checked = fieldset.querySelector("input:checked");
    return checked ? checked.value : "";
  };
  const approved = () => questions.every((q) => answer(q) === "Agree");

  try {
    const saved = JSON.parse(window.localStorage.getItem(draftKey) || "{}");
    questions.forEach((q) => q.querySelectorAll("input").forEach((input) => {
      input.checked = saved[input.name] === input.value;
    }));
    if (typeof saved.comments === "string") comments.value = saved.comments;
  } catch (error) { /* Start from an empty form. */ }

  const save = () => {
    const draft = { comments: comments.value };
    questions.forEach((q) => {
      draft[q.querySelector("input").name] = answer(q);
    });
    try { window.localStorage.setItem(draftKey, JSON.stringify(draft)); }
    catch (error) { /* The draft lives only in the form. */ }
  };
  form.addEventListener("change", save);
  form.addEventListener("input", save);

  const show = (message, isError) => {
    feedback.textContent = message;
    feedback.classList.toggle("is-error", Boolean(isError));
    feedback.hidden = false;
  };

  const leave = (outcome) => {
    try { window.localStorage.setItem(doneKey, outcome); }
    catch (error) { /* The queue then moves on by position alone. */ }
    window.location.href = form.dataset.nextUrl;
  };

  const cell = (text) => text.replace(/\|/g, "\\|").replace(/\s+/g, " ").trim();

  const body = () => {
    const page = window.location.href.split("#")[0].split("?")[0];
    const rows = questions.map((q) => {
      const prompt = q.querySelector(".review-prompt").textContent;
      return "| **" + cell(q.dataset.label) + ":** " + cell(prompt) + " | " +
        answer(q) + " |";
    });
    return [
      "Review of the [" + name + "](" + page + ") benchmark case, version " +
        version + ".",
      "",
      "| Question | Answer |",
      "| --- | --- |",
      ...rows,
      "| **Overall** | " + (approved() ? "Approve" : "Not approve") + " |",
      "",
      "### Comments",
      "",
      comments.value.trim() || "None.",
      "",
    ].join("\n");
  };

  const composer = (title, text) => {
    const url = new URL(form.dataset.reviewUrl);
    url.searchParams.set("title", title);
    if (text) url.searchParams.set("body", text);
    return url.href;
  };

  form.addEventListener("submit", (event) => {
    event.preventDefault();
    const missing = questions.find((q) => !answer(q));
    if (missing) {
      show("Answer every question before submitting.", true);
      missing.querySelector("input").focus();
      return;
    }
    if (!approved() && !comments.value.trim()) {
      show("Say why you disagree in your comments before submitting.", true);
      comments.focus();
      return;
    }
    const title = "Review: " + name;
    const text = body();
    let url = composer(title, text);
    const tooLong = url.length > LINK_LIMIT;
    if (tooLong) url = composer(title, "");
    const tab = window.open(url, "_blank");
    if (!tab) {
      show("Your browser blocked the new tab. Open GitHub from this link: " +
        url, true);
      return;
    }
    tab.opener = null;
    if (!tooLong) {
      leave("submitted");
      return;
    }
    try { window.localStorage.setItem(doneKey, "submitted"); }
    catch (error) { /* Nothing to keep. */ }
    prepared.querySelector("textarea").value = text;
    prepared.hidden = false;
    show("Your review is longer than a prefilled link allows, so GitHub " +
      "opened with the title only. Paste the text below into the " +
      "discussion, select Start discussion, then go to the next case.");
  });

  form.querySelector(".review-skip").addEventListener("click", () => {
    leave("skipped");
  });
})();
