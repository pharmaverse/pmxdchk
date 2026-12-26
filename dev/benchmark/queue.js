"use strict";

// The review queue: sends the reviewer to the next case that still needs
// reviews and that they have not reviewed or skipped. What was done is kept
// in this browser; a GitHub username, asked for once, also leaves out the
// cases whose published reviews are theirs. A case that was reworked since
// their review comes first. The status of the cases is that of status.js.
(() => {
  const box = document.querySelector(".queue");
  const userKey = "pmxdchk-benchmark-reviewer";
  const doneKey = "pmxdchk-benchmark-reviewed:";
  const after = new URLSearchParams(window.location.search).get("after");

  const read = (key) => {
    try { return window.localStorage.getItem(key); } catch (error) { return null; }
  };
  const names = (reviews) => reviews.map((r) => r.reviewer.toLowerCase());

  const go = (cases, user) => {
    user = user.toLowerCase();
    const start = cases.findIndex((item) => item.id === after) + 1;
    const order = cases.slice(start).concat(cases.slice(0, start));
    // Only navigation within this round, never evidence of publication.
    const roundKey = "pmxdchk-benchmark-round";
    const key = (item) => item.id + "@" + item.version;
    const seen = new Set();
    try {
      if (start) {
        const previous = JSON.parse(window.sessionStorage.getItem(roundKey) || "[]");
        previous.forEach((id) => seen.add(id));
        seen.add(key(cases[start - 1]));
      }
      window.sessionStorage.setItem(roundKey, JSON.stringify([...seen]));
    } catch (error) { /* Fall back to advancing by position. */ }
    // Older "submitted" marks only meant that the composer had opened.
    const skipped = (item) =>
      read(doneKey + item.id + "@" + item.version) === "skipped" ||
      (item.version === 1 && read(doneKey + item.id) === "skipped");
    const open = order.filter((item) => {
      return item.id !== after && !seen.has(key(item)) &&
        item.status !== "Approved" && !skipped(item) && !names(item.current).includes(user);
    });
    const next = (start && !seen.size && open[0]) ||
      open.find((item) => names(item.reviews).includes(user)) ||
      open.find((item) => item.status === "In review") ||
      open[0];
    if (next) {
      window.location.replace("../../" + next.id + ".html#your-review");
      return;
    }
    box.querySelector(".queue-ask").hidden = true;
    box.querySelector(".queue-done").hidden = false;
  };

  Benchmark.ready.then((data) => {
    const user = read(userKey);
    if (user !== null) {
      go(data.cases, user);
      return;
    }
    const ask = box.querySelector(".queue-ask");
    ask.hidden = false;
    ask.addEventListener("submit", (event) => {
      event.preventDefault();
      const name = ask.elements.user.value.trim().replace(/^@/, "");
      try { window.localStorage.setItem(userKey, name); }
      catch (error) { /* Asked again next time. */ }
      go(data.cases, name);
    });
  });
})();
