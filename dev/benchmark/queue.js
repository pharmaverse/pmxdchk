"use strict";

// The review queue: sends the reviewer to the next case that still needs
// reviews and that they have not reviewed or skipped. What was done is kept
// in this browser; a GitHub username, asked for once, also leaves out the
// cases whose published reviews are theirs. A case that was reworked since
// their review comes first.
(() => {
  const queue = JSON.parse(document.getElementById("queue-data").textContent);
  const box = document.querySelector(".queue");
  const userKey = "pmxdchk-benchmark-reviewer";
  const doneKey = "pmxdchk-benchmark-reviewed:";
  const after = new URLSearchParams(window.location.search).get("after");

  const read = (key) => {
    try { return window.localStorage.getItem(key); } catch (error) { return null; }
  };

  const go = () => {
    const user = (read(userKey) || "").toLowerCase();
    const start = queue.findIndex((item) => item.id === after) + 1;
    const order = queue.slice(start).concat(queue.slice(0, start));
    // Marks written before cases had versions are those of version 1.
    const done = (item) => read(doneKey + item.id + "@" + item.version) ||
      (item.version === 1 && read(doneKey + item.id));
    const open = order.filter((item) => {
      return item.status !== "Approved" && !done(item) &&
        !item.reviewers.includes(user);
    });
    const next = open.find((item) => item.earlier.includes(user)) || open[0];
    if (next) {
      window.location.replace("../../" + next.id + ".html#your-review");
      return;
    }
    box.querySelector(".queue-ask").hidden = true;
    box.querySelector(".queue-done").hidden = false;
  };

  if (read(userKey) !== null) {
    go();
    return;
  }
  const ask = box.querySelector(".queue-ask");
  ask.hidden = false;
  ask.addEventListener("submit", (event) => {
    event.preventDefault();
    const name = ask.elements.user.value.trim().replace(/^@/, "");
    try { window.localStorage.setItem(userKey, name); }
    catch (error) { /* Asked again next time. */ }
    go();
  });
})();
