"use strict";
const entries = Array.from(document.querySelectorAll(".entry"));
const search = document.getElementById("query");
const status = document.getElementById("status");
const previous = document.getElementById("previous");
const next = document.getElementById("next");
const searchable = entries.map(entry => {
  const fields = Array.from(entry.querySelectorAll("[data-search]"), field => field.textContent);
  fields.push(entry.querySelector("time").dateTime);
  return fields.join("\n");
});

let matches = [];
let position = -1;
let active = null;
let pattern = null;
let pending = null;

function restoreEntry() {
  if (!active) return;
  active.classList.remove("current");
  active.removeAttribute("aria-current");
  for (const field of active.querySelectorAll("[data-search]")) {
    if (field.querySelector("mark")) field.textContent = field.textContent;
  }
}

function showMatch(index) {
  if (!matches.length) return;
  restoreEntry();
  position = (index + matches.length) % matches.length;
  active = entries[matches[position]];
  active.classList.add("current");
  active.setAttribute("aria-current", "true");

  for (const field of active.querySelectorAll("[data-search]")) {
    const value = field.textContent;
    const fragment = document.createDocumentFragment();
    let last = 0;
    for (const match of value.matchAll(pattern)) {
      fragment.append(value.slice(last, match.index));
      const marker = document.createElement("mark");
      marker.textContent = match[0];
      fragment.append(marker);
      last = match.index + match[0].length;
    }
    if (last) {
      fragment.append(value.slice(last));
      field.replaceChildren(fragment);
    }
  }

  status.textContent = (position + 1).toLocaleString() + " of " + matches.length.toLocaleString() + " matches";
  const header = document.querySelector(".masthead");
  const target = window.scrollY + active.getBoundingClientRect().top - header.offsetHeight - 14;
  window.scrollTo({top: Math.max(0, target), behavior: "instant"});
}

function findMatches() {
  clearTimeout(pending);
  pending = null;
  restoreEntry();
  active = null;
  matches = [];
  position = -1;
  const query = search.value.trim();
  if (query) {
    const literal = query.replace(/[.*+?^${}()|[\]\\]/g, "\\$&");
    const plain = new RegExp(literal, "iu");
    pattern = new RegExp(literal, "giu");
    for (let i = 0; i < searchable.length; i++) {
      if (plain.test(searchable[i])) matches.push(i);
    }
  }
  previous.disabled = next.disabled = matches.length < 2;
  status.textContent = query ? "No matches" : "";
  if (matches.length) showMatch(0);
}

search.addEventListener("input", () => {
  clearTimeout(pending);
  pending = setTimeout(findMatches, 90);
});
search.addEventListener("keydown", event => {
  if (event.key === "Enter") {
    event.preventDefault();
    if (pending !== null) findMatches();
    else showMatch(position + (event.shiftKey ? -1 : 1));
  } else if (event.key === "Escape") {
    search.value = "";
    findMatches();
  }
});
previous.addEventListener("click", () => showMatch(position - 1));
next.addEventListener("click", () => showMatch(position + 1));
