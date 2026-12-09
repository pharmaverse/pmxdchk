"use strict";

// The review status of the cases, worked out in the browser. The pages are
// built without it. A workflow saves the published reviews to a file on the
// benchmark-reviews branch whenever one is published, and every page reads
// that file here, so a review shows without the website being built again.
//
// A review is a discussion titled "Review: <case>" whose text holds the row
// "| **Overall** | Approve |" or "Not approve", as the form writes it. Only
// that, its author, its date, and its address are used.
const Benchmark = (() => {
  const TITLE = /^Review: ([a-z0-9-]+)$/;
  const OVERALL = /\| \*\*Overall\*\* \| (Approve|Not approve) \|/;
  const VERSION = /benchmark case, version ([0-9]+)\./;

  async function json(url) {
    const response = await fetch(url, { cache: "no-cache" });
    if (!response.ok) throw new Error(url + ": " + response.status);
    return response.json();
  }

  // A review that names no version is of version 1.
  function readReviews(discussions, repository) {
    return discussions.map((item) => {
      const title = TITLE.exec(item.title || "");
      const overall = OVERALL.exec(item.body || "");
      const version = VERSION.exec(item.body || "");
      const url = String(item.url || "");
      if (!title || !overall || !item.login ||
          !url.startsWith(repository + "/discussions/")) return null;
      return {
        case: title[1], version: version ? Number(version[1]) : 1,
        reviewer: String(item.login), decision: overall[1],
        created: String(item.createdAt || ""), url,
      };
    }).filter(Boolean);
  }

  // A case passes when enough reviewers approve it and nobody disagrees. The
  // latest review of each reviewer is the one that counts.
  function statusOf(reviews, required) {
    const latest = new Map();
    reviews.slice().sort((a, b) => (a.created < b.created ? -1 : 1))
      .forEach((review) => latest.set(review.reviewer.toLowerCase(), review));
    const decisions = Array.from(latest.values(), (review) => review.decision);
    if (decisions.length === 0) return "Not reviewed";
    if (decisions.includes("Not approve")) return "Needs rework";
    return decisions.length >= required ? "Approved" : "In review";
  }

  // Without the reviews the pages still work: the status is then unknown.
  async function load(root) {
    const config = await json(root + "cases.json");
    let reviews = [];
    let known = true;
    try {
      reviews = readReviews(await json(config.reviews), config.repository);
    } catch (error) {
      known = false;
    }
    const cases = config.cases.map((item) => {
      const all = reviews.filter((review) => review.case === item.id);
      // Only reviews of the current version count: a reworked case is
      // reviewed again.
      const current = all.filter((review) => review.version === item.version);
      return {
        id: item.id, version: item.version, reviews: all, current,
        status: known ? statusOf(current, config.required) : "Unknown",
      };
    });
    return { reviews, cases, known };
  }

  const root = document.body.dataset.root;
  return { ready: load(root === undefined ? "" : root) };
})();

// Fill in what the pages leave open: the status of each case, the counts by
// status, the reviewers, and the reviews of the case of a case page.
(() => {
  const element = (tag, text, attributes) => {
    const node = document.createElement(tag);
    if (text !== undefined) node.textContent = text;
    Object.entries(attributes || {}).forEach(([name, value]) => {
      node.setAttribute(name, value);
    });
    return node;
  };
  const table = (head, rows) => {
    const node = element("table");
    const header = node.createTHead().insertRow();
    head.forEach((text) => header.appendChild(element("th", text)));
    const body = node.createTBody();
    rows.forEach((cells) => {
      const row = body.insertRow();
      cells.forEach((cell) => {
        const td = row.insertCell();
        if (cell instanceof Node) td.appendChild(cell);
        else td.textContent = cell;
      });
    });
    return node;
  };
  const note = (text) => element("p", text, { class: "small" });

  function reviewers(box, reviews) {
    const people = new Map();
    reviews.forEach((review) => {
      const key = review.reviewer.toLowerCase();
      if (!people.has(key)) people.set(key, { name: review.reviewer, all: [] });
      people.get(key).all.push(review);
    });
    if (people.size === 0) {
      box.replaceChildren(note("No review has been published yet."));
      return;
    }
    const rows = Array.from(people.values())
      .sort((a, b) => b.all.length - a.all.length)
      .map((person) => [
        element("a", person.name, {
          href: "https://github.com/" + encodeURIComponent(person.name),
        }),
        new Set(person.all.map((review) => review.case)).size,
        person.all.length,
        person.all.filter((review) => review.decision === "Approve").length,
        person.all.filter((review) => review.decision !== "Approve").length,
      ]);
    box.replaceChildren(table(
      ["Reviewer", "Cases reviewed", "Reviews", "Approve", "Not approve"], rows
    ));
  }

  // The reviews of a case, latest first. A review of an earlier version no
  // longer counts and says so.
  function caseReviews(box, item) {
    if (!item || item.reviews.length === 0) return;
    const rows = item.reviews.slice()
      .sort((a, b) => (a.created < b.created ? 1 : -1))
      .map((review) => [
        review.reviewer,
        review.decision + (review.version === item.version
          ? "" : " (version " + review.version + ")"),
        review.created.slice(0, 10),
        element("a", "Discussion", { href: review.url }),
      ]);
    const parts = [table(["Reviewer", "Decision", "Date", "Review"], rows)];
    if (item.reviews.length > item.current.length) {
      parts.push(note(
        "The case was reworked after the reviews of an earlier version. " +
        "They are kept and do not count for its status."
      ));
    }
    box.replaceChildren(...parts);
  }

  Benchmark.ready.then((data) => {
    const byId = new Map(data.cases.map((item) => [item.id, item]));
    document.querySelectorAll("[data-status]").forEach((chip) => {
      const item = byId.get(chip.dataset.status);
      const status = item ? item.status : "Unknown";
      chip.textContent = status;
      chip.className = "chip " + status.toLowerCase().replace(/ /g, "-");
    });
    document.querySelectorAll("[data-count]").forEach((count) => {
      count.textContent = data.known ? data.cases.filter((item) => {
        return item.status === count.dataset.count;
      }).length : "?";
    });
    const people = document.getElementById("reviewers");
    if (people) {
      if (data.known) reviewers(people, data.reviews);
      else people.replaceChildren(note("The reviews could not be read."));
    }
    const mine = document.getElementById("case-reviews");
    if (mine) caseReviews(mine, byId.get(mine.dataset.case));
  }).catch(() => {
    document.querySelectorAll("[data-status]").forEach((chip) => {
      chip.textContent = "Unknown";
    });
  });
})();
