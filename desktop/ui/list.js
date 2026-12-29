// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

// The list of projects (BT-7347): what runs, what was open last, a search over
// both, and what one can do with a project. It knows neither the desktop app
// nor how anything is done, so that another page can show the same list: it
// takes the projects as data and tells its owner what was asked for.
//
// A project:
//   id, name        what it is known by; `shows_id` if the id tells more
//   path            its folder, for a person to read
//   running, open   whether it runs, and whether it is open in a window
//   version         while it runs, if known: { short, full, differs }
//   last_open       when it was last open, in seconds since 1970, or null
//   started         while it runs, since when, in the same way
//   no_application  while it runs without the project's application: why, "" if
//                   nothing failed; or null
//   stopped_idle    whether it stopped by itself because nobody used it
//   busy            what is being done with it ("starting"), or nothing
//   lost            whether its open window has lost the connection
//   failure         what failed, or nothing: { message, helps: ["browser", …] }

const RECENT = 3;

const LABELS = {
  start: "Start without opening",
  stop: "Stop",
  folder: "Show the folder",
  hide: "Remove from the list",
  browser: "Open in the browser",
  retry: "Try again",
  restart: "Stop and start again",
  log: "Show the log",
};

// `ask`, one question at a time: the next one waits for the answer.
export function oneByOne(ask) {
  let last = Promise.resolve();
  return (question) => {
    const answer = last.then(() => ask(question));
    last = answer.catch(() => {});
    return answer;
  };
}

const DAY = 24 * 60 * 60 * 1000;

// When something last was, `seconds` since 1970, as one says it at `now`.
export function when(seconds, now = new Date()) {
  if (seconds == null) return "";
  const then = new Date(seconds * 1000);
  const midnight = (date) =>
    new Date(date.getFullYear(), date.getMonth(), date.getDate());
  // Rounded: a day on which the clock changes has 23 or 25 hours.
  const days = Math.round((midnight(now) - midnight(then)) / DAY);
  if (days <= 0) return "today";
  if (days === 1) return "yesterday";
  if (days === 2) return "2 days ago";
  if (days < 7) return then.toLocaleDateString("en", { weekday: "long" });
  if (days < 14) return "last week";
  if (days < 31) return `${Math.floor(days / 7)} weeks ago`;
  const year =
    then.getFullYear() === now.getFullYear() ? {} : { year: "numeric" };
  return then.toLocaleDateString("en", { month: "long", ...year });
}

// How long something runs since `seconds`, from one hour on: so one that was
// forgotten stands out, and one that was just started doesn't.
export function ranFor(seconds, now = new Date()) {
  if (seconds == null) return "";
  const hours = Math.floor((now - seconds * 1000) / (60 * 60 * 1000));
  if (hours < 1) return "";
  if (hours < 24) return `${hours} h`;
  const days = Math.floor(hours / 24);
  return days === 1 ? "1 day" : `${days} days`;
}

// What stands at the end of a project's row.
export function side(project, now) {
  if (project.busy) return `${project.busy}…`;
  if (project.lost) return "connection lost";
  if (!project.running) {
    return [project.stopped_idle && "stopped when idle", when(project.last_open, now)]
      .filter(Boolean)
      .join(" · ");
  }
  return [
    project.open && "open",
    project.no_application != null && "without its application",
    ranFor(project.started, now),
    project.version?.short,
  ]
    .filter(Boolean)
    .join(" · ");
}

// What else one can do with a project, and what may help if something failed.
export function acts(project) {
  return project.running ? ["stop", "folder"] : ["start", "folder", "hide"];
}

export function helps(project) {
  return (project.failure?.helps ?? []).filter(
    (help) => help !== "restart" || project.running,
  );
}

// What failed, as the page about it alone says it: "Did not open: it runs …" of
// `shop` is "shop did not open", and the reason below.
export function told({ name, failure }) {
  const [, what, why] = failure.message.match(/^Did (not [^:]+): (.*)$/s) ?? [];
  if (!why) return { title: `${name} did not open`, why: failure.message };
  return { title: `${name} did ${what}`, why: why[0].toUpperCase() + why.slice(1) };
}

// The buttons that may help, drawn as `looks` in turn and then as links.
export function helpButtons(project, looks) {
  return helps(project).map((help, i) => button(looks[i] ?? "link", LABELS[help], help));
}

// The ways to a first project, for a page without one. What a button `does` is
// named as in `index.html`.
export function firstButtons() {
  return [
    ["btn go", "folder", "Open a folder…"],
    ["btn", "new", "New project…"],
  ].map(([look, does, text]) => {
    const element = el("button", look, text);
    element.type = "button";
    element.dataset.does = does;
    return element;
  });
}

// Whether a failure still says something about its project: not once that has
// started, stopped, opened or closed since. The first look notes how it is.
export function stillHolds(failed, { running, open }) {
  failed.running ??= running;
  failed.open ??= open;
  return failed.running === running && failed.open === open;
}

// The projects that fit `query`: those that run, and the others, the one that
// was open last first. `more` counts the ones left out while the list is folded.
// The stopped project `offered` stands before all while nothing is searched.
export function sections(projects, query, folded, offered = null) {
  const text = query.trim().toLowerCase();
  const fits = ({ name, path, id, shows_id }) =>
    [name, path, shows_id && id]
      .filter(Boolean)
      .some((part) => part.toLowerCase().includes(text));
  const isFirst = ({ id, running }) => !text && id === offered && !running;
  const first = projects.filter(isFirst);
  const found = projects.filter((project) => fits(project) && !isFirst(project));
  const stopped = found
    .filter((project) => !project.running)
    .sort((a, b) => (b.last_open ?? 0) - (a.last_open ?? 0));
  const shown = folded && !text ? stopped.slice(0, RECENT) : stopped;
  return {
    first,
    running: found.filter((project) => project.running),
    stopped: shown,
    title: text ? "Stopped" : "Recent",
    more: stopped.length - shown.length,
  };
}

function el(tag, className, text) {
  const element = document.createElement(tag);
  if (className) element.className = className;
  if (text) element.textContent = text;
  return element;
}

function button(className, text, act) {
  const element = el("button", className, text);
  element.type = "button";
  element.dataset.act = act;
  return element;
}

function drawRow(project) {
  const li = el("li", "row");
  li.dataset.id = project.id;

  const main = button("main", "", "open");
  // The search field keeps the focus, and picks with the arrow keys.
  main.tabIndex = -1;
  const runs = project.no_application == null ? " runs" : " half";
  const state = project.failure ? " wrong" : project.running ? runs : "";
  main.append(el("span", `dot${state}`), el("span", "name", project.name));
  const path = [project.path, project.shows_id && project.id]
    .filter(Boolean)
    .join(" · ");
  const pathEl = el("span", "path");
  pathEl.append(el("bdi", "", path));
  pathEl.title = path;
  const sideEl = el("span", "side", side(project));
  if (project.running && !project.busy) {
    sideEl.classList.toggle(
      "amber",
      Boolean(project.lost || project.version?.differs),
    );
    const since = project.started && new Date(project.started * 1000);
    sideEl.title = [
      project.no_application && `Its application isn't running: ${project.no_application}`,
      since &&
        `Runs since ${since.toLocaleString("en", { dateStyle: "long", timeStyle: "short" })}`,
      project.version && `Beamtalk ${project.version.full}`,
    ]
      .filter(Boolean)
      .join("\n");
  } else if (project.stopped_idle && !project.busy) {
    sideEl.title = "It stopped by itself because nobody used it.";
  }
  main.append(pathEl, sideEl);
  li.append(main);

  if (project.failure) {
    const more = el("div", "more");
    more.append(el("p", "bad", project.failure.message));
    const row = el("div", "acts");
    row.append(...helpButtons(project, ["btn"]));
    if (row.children.length > 0) more.append(row);
    li.append(more);
  }
  const more = el("div", "more acts");
  more.dataset.acts = "";
  more.hidden = true;
  if (project.running && project.version?.differs) {
    more.append(el("span", "mute", "Runs another version than this app."));
  }
  more.append(...acts(project).map((act) => button("link", LABELS[act], act)));
  li.append(more);
  return li;
}

// Show projects in `box`, a list, with `field` as their search. `act(name,
// project)` is called for what is asked for: "open" or a name in `LABELS`.
// `away()` is called for Escape when there is nothing left to clear, and `off()`
// says whether the keys are not for the list now. Answers `show(projects)`, which
// draws them, `offer(id)`, which puts a stopped project first and picks it, and
// `reset()`, which empties the search.
export function projectList({ field, box, act, away = () => {}, off = () => false }) {
  const said = el("div", "sr");
  said.setAttribute("role", "status");
  box.after(said);

  let projects = [];
  let folded = true;
  let picked = null;
  let offered = null;
  let actsShown = false;
  // Rows by id, with what they were drawn from: one that is as before stays the
  // same element, so that a click on it arrives while others change.
  let rows = new Map();

  const shownRows = () => [...box.querySelectorAll(".row")];
  const project = (id) => projects.find((one) => one.id === id);

  function draw() {
    const { first, running, stopped, title, more } = sections(
      projects,
      field.value,
      folded,
      offered,
    );
    const next = new Map();
    const item = (one) => {
      const from = JSON.stringify([one, side(one)]);
      const before = rows.get(one.id);
      const li = before?.from === from ? before.li : drawRow(one);
      next.set(one.id, { from, li });
      return li;
    };
    const items = [];
    if (first.length > 0) {
      items.push(el("li", "group", "Last open"), ...first.map(item));
    }
    if (running.length > 0) {
      items.push(el("li", "group", "Running"), ...running.map(item));
    }
    if (stopped.length > 0) {
      items.push(el("li", "group", title), ...stopped.map(item));
    }
    if (more > 0) {
      const li = el("li");
      li.append(button("group", `› ${more} more`, "unfold"));
      items.push(li);
    }
    if (items.length === 0 && field.value) {
      items.push(
        el("li", "group", "No project of this name. Open its folder instead."),
      );
    }
    rows = next;
    const same = (a, b) =>
      a === b || (!a?.dataset.id && !b.dataset.id && a?.textContent === b.textContent);
    const now = [...box.children];
    if (now.length !== items.length || !items.every((li, i) => same(now[i], li))) {
      const hadFocus = box.contains(document.activeElement);
      box.replaceChildren(...items);
      if (hadFocus && !box.contains(document.activeElement)) field.focus();
    }
    if (!rows.has(picked)) picked = shownRows()[0]?.dataset.id ?? null;
    mark();
  }

  function mark() {
    for (const li of shownRows()) {
      const on = li.dataset.id === picked;
      li.classList.toggle("on", on);
      li.querySelector("[data-acts]").hidden = !(on && actsShown);
    }
  }

  function pick(id) {
    picked = id;
    mark();
    const li = shownRows().find((row) => row.dataset.id === id);
    li?.scrollIntoView({ block: "nearest" });
    const one = project(id);
    said.textContent = one ? [one.name, side(one)].filter(Boolean).join(", ") : "";
  }

  function move(by) {
    const all = shownRows();
    const at = all.findIndex((li) => li.dataset.id === picked);
    if (at + by === all.length && folded && !field.value) {
      folded = false;
      draw();
      return pick(shownRows()[at + by]?.dataset.id ?? picked);
    }
    const to = all[Math.min(Math.max(at + by, 0), all.length - 1)];
    if (to) pick(to.dataset.id);
  }

  function showActs(shown) {
    actsShown = shown;
    pick(picked);
  }

  // The buttons below the picked row, which → and ← go through.
  const buttons = () => [
    ...box.querySelectorAll(".row.on .more:not([hidden]) button"),
  ];

  function onKey(event) {
    if (event.isComposing || event.metaKey || event.ctrlKey || event.altKey) return;
    if (off() || document.querySelector("dialog[open]")) return;
    // After a click on what failed, nothing has the focus.
    const inField = event.target === field || event.target === document.body;
    const at = buttons().indexOf(event.target);
    if (!inField && at < 0) return;
    if (inField) field.focus();
    const atEnd =
      field.selectionStart === field.value.length &&
      field.selectionEnd === field.value.length;
    if (event.key === "ArrowDown" || event.key === "ArrowUp") {
      field.focus();
      move(event.key === "ArrowDown" ? 1 : -1);
    } else if (event.key === "ArrowRight" && (!inField || atEnd)) {
      if (!actsShown) showActs(true);
      else buttons()[Math.min(at + 1, buttons().length - 1)]?.focus();
    } else if (event.key === "ArrowLeft" && at > 0) {
      buttons()[at - 1].focus();
    } else if (event.key === "ArrowLeft" && at === 0) {
      field.focus();
    } else if (event.key === "ArrowLeft" && atEnd && actsShown) {
      showActs(false);
    } else if (event.key === "Enter" && inField) {
      if (project(picked)) act("open", project(picked));
    } else if (event.key === "Escape") {
      field.focus();
      if (at < 0) {
        const clear = !field.value && !actsShown;
        reset();
        showActs(false);
        if (clear) away();
      }
    } else {
      return;
    }
    event.preventDefault();
  }

  function reset() {
    field.value = "";
    draw();
  }

  field.addEventListener("input", () => {
    picked = null;
    draw();
  });
  document.addEventListener("keydown", onKey);
  // A click leaves the focus where it is, in the field, but what failed can be
  // selected and copied.
  box.addEventListener("mousedown", (event) => {
    if (!event.target.closest(".bad")) event.preventDefault();
  });
  box.addEventListener("contextmenu", (event) => {
    // There the system's own menu, with Copy, is of more use.
    if (event.target.closest(".bad")) return;
    const id = event.target.closest(".row")?.dataset.id;
    event.preventDefault();
    if (!id) return;
    picked = id;
    showActs(true);
  });
  box.addEventListener("click", (event) => {
    const name = event.target.closest("[data-act]")?.dataset.act;
    if (!name) return;
    if (name === "unfold") {
      folded = false;
      return draw();
    }
    const id = event.target.closest(".row").dataset.id;
    pick(id);
    act(name, project(id));
  });

  return {
    show(next) {
      projects = next;
      draw();
    },
    offer(id) {
      offered = id;
      picked = id ?? picked;
    },
    reset,
  };
}
