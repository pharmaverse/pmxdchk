"use strict";

// Run with node --test dev/benchmark/review.test.js. No GitHub writes.
const test = require("node:test");
const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const vm = require("node:vm");

function run(script, storage, element, context = {}) {
  const window = {
    location: { href: "https://example.org/demo.html", search: context.search || "" },
    sessionStorage: {
      getItem: (key) => storage.get(key) ?? null,
      setItem: (key, value) => storage.set(key, value),
    },
    localStorage: {
      getItem: (key) => storage.get(key) ?? null,
      setItem: (key, value) => storage.set(key, value),
    },
    open: () => ({}),
  };
  vm.runInNewContext(fs.readFileSync(path.join(__dirname, script), "utf8"), {
    window, document: { querySelector: () => element }, URL, URLSearchParams,
    ...context,
  });
  return window;
}

function review(storage, version) {
  const events = {};
  const comments = { value: "" };
  const input = { name: "situation", value: "Agree", checked: false };
  const question = {
    dataset: { label: "Situation" },
    querySelectorAll: () => [input],
    querySelector: (key) => key === ".review-prompt" ? { textContent: "OK?" } : input,
  };
  const prepared = { hidden: true, querySelector: () => ({}) };
  const form = {
    dataset: {
      version, benchmark: "demo",
      reviewUrl: "https://github.com/example/project/discussions/new",
      nextUrl: "review/next/?after=demo",
    },
    elements: { comments },
    querySelectorAll: () => [question],
    querySelector: (key) => key === ".review-prepared" ? prepared : {
      addEventListener: () => {}, classList: { toggle: () => {} },
    },
    addEventListener: (key, fn) => { events[key] = fn; },
  };
  const window = run("review.js", storage, form);
  return { input, comments, events, window, prepared };
}

test("an old draft cannot answer a reworked case", () => {
  const storage = new Map([
    ["pmxdchk-benchmark-review:demo", JSON.stringify({ comments: "old" })],
  ]);
  assert.equal(review(storage, "1").comments.value, "old");
  assert.equal(review(storage, "2").comments.value, "");
});

test("opening GitHub preserves a draft and does not publish it", () => {
  const storage = new Map();
  const page = review(storage, "2");
  page.input.checked = true;
  page.comments.value = "check the sample";
  page.events.input();
  page.events.submit({ preventDefault() {} });
  assert.equal(storage.has("pmxdchk-benchmark-reviewed:demo@2"), false);
  assert.equal(page.prepared.hidden, false);
  assert.equal(page.window.location.href, "https://example.org/demo.html");
  assert.equal(review(storage, "2").comments.value, page.comments.value);
  assert.equal(review(storage, "3").comments.value, "");
});

async function next(cases, storage = new Map(), after = "", reviewer = "reviewer") {
  storage.set("pmxdchk-benchmark-reviewer", reviewer);
  const window = run("queue.js", storage, { querySelector: () => ({}) }, {
    search: after ? "?after=" + after : "",
    Benchmark: { ready: Promise.resolve({ cases, known: true }) },
  });
  let url;
  window.location.replace = (target) => { url = target; };
  await Promise.resolve();
  return url;
}

test("seek a second opinion, excluding current reviewers and skipped cases", async () => {
  const item = { version: 1, current: [], reviews: [], status: "Not reviewed" };
  const waiting = { ...item, status: "In review", current: [{ reviewer: "other" }] };
  const cases = [
    { ...item, id: "new" },
    { ...waiting, id: "mine", current: [{ reviewer: "Reviewer" }] },
    { ...waiting, id: "skip" },
    { ...waiting, id: "second" },
  ];
  const storage = new Map([
    ["pmxdchk-benchmark-reviewed:skip@1", "skipped"],
    ["pmxdchk-benchmark-reviewed:second@1", "submitted"],
  ]);
  assert.match(await next(cases, storage), /second\.html/);
  cases.push({ ...item, id: "reworked", version: 2, reviews: [{ reviewer: "Reviewer" }] });
  assert.match(await next(cases, storage), /reworked\.html/);
});

test("pending publications cannot trap an anonymous reviewer in a loop", async () => {
  const item = { version: 1, current: [], reviews: [], status: "In review" };
  const cases = [
    { ...item, id: "a" }, { ...item, id: "b" },
    { ...item, id: "c", status: "Not reviewed" },
  ];
  const storage = new Map();
  assert.match(await next(cases, storage, "", ""), /a\.html/);
  assert.match(await next(cases, storage, "a", ""), /b\.html/);
  assert.match(await next(cases, storage, "b", ""), /c\.html/);
  assert.equal(await next(cases, storage, "c", ""), undefined);
  assert.match(await next(cases, storage, "", ""), /a\.html/);
});
