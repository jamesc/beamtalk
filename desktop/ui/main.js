// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

// The app's own window (`src/list_window.rs`): the list of projects (`list.js`)
// over the app's commands, and what is being opened or failed. It talks to the
// Rust side only through `pickerIpc` (`tauri-bridge.js`, loaded first).

import { firstButtons, helpButtons, oneByOne, projectList, stillHolds, told } from "./list.js";

const { invoke, listen } = window.pickerIpc;

const REFRESH_EVERY_MS = 3000;
// Several events at once end in one refresh.
const REFRESH_SOON_MS = 150;
const NOT_AT_FIRST_MS = 400;

const byId = (id) => document.getElementById(id);
const field = byId("find");
const box = byId("rows");
// Both stand in the list and in what the window alone tells.
const write = (what, text) => {
  for (const one of document.querySelectorAll(`[data-${what}]`)) one.textContent = text;
};
const asks = byId("ask");

const onMac = navigator.platform.startsWith("Mac");
document.body.classList.toggle("mac", onMac);
const key = (letter) => (onMac ? `⌘${letter}` : `Ctrl+${letter}`);
byId("folder-key").textContent = key("O");

// What this window knows about projects besides what `list_workspaces` tells,
// by id: what is being done, what failed, whose connection is lost, and what is
// about to open.
const busy = new Map();
const opens = new Set();
const failures = new Map();
const lost = new Set();

// The window as the Rust side shows it: at all, and over a project's window.
let shown = true;
let over = false;
// The project that the window alone tells about, and whether the list is open
// over that.
let about = null;
let panel = false;
// What `tell` has drawn, and whether that is there instead of the list.
let drawn = null;
let telling = false;

let workspaces = null;
// Whether they could be read at all.
let known = false;
const list = projectList({ field, box, act, away, off: () => telling && !panel });

const withState = (one) => ({
  ...one,
  busy: busy.get(one.id),
  failure: failures.get(one.id)?.failure,
  lost: one.open && lost.has(one.id),
});

function draw() {
  if (!workspaces) return;
  list.show(workspaces.map(withState));
  tell(over ? null : message());
}

const another = `Another project: click the name at the top left, or press ${key("P")}.`;

// What the window alone says instead of the list, or null.
function message() {
  if (!known) return null;
  // One that failed and was then taken off the list is nothing to tell about.
  if (workspaces.length === 0 && !busy.has(about) && !failures.has(about)) {
    return {
      now: "No project",
      title: "No projects yet",
      text: "Open the folder of a Beamtalk project. The app starts it and shows its code and its live objects.",
      acts: firstButtons,
      hint: "A program that you start with `beamtalk run .` appears by itself.",
    };
  }
  if (!about) return null;
  const project = withState(
    workspaces.find(({ id }) => id === about) ?? { id: about, name: about },
  );
  if (project.busy) {
    const what = project.busy[0].toUpperCase() + project.busy.slice(1);
    return { now: project.name, title: `${what} ${project.name}…`, hint: another };
  }
  if (!project.failure) return null;
  const { title, why } = told(project);
  return {
    now: project.name,
    title,
    text: why,
    bad: true,
    acts: () => helpButtons(project, ["btn go", "btn"]),
    hint: another,
  };
}

// Draw what `message` says, or the list alone.
function tell(said) {
  telling = Boolean(said);
  if (!said) panel = false;
  document.body.classList.toggle("told", telling);
  document.body.classList.toggle("panel", panel);
  document.body.classList.toggle("over", over);
  byId("now").setAttribute("aria-expanded", String(panel));
  const { acts, ...words } = said ?? {};
  const now = JSON.stringify([words, acts?.().map((one) => one.textContent)]);
  if (now === drawn) return;
  drawn = now;
  byId("now").textContent = `${said?.now ?? ""} ▾`;
  byId("message-title").textContent = said?.title ?? "";
  byId("message-text").textContent = said?.text ?? "";
  byId("message-text").classList.toggle("bad", Boolean(said?.bad));
  // What stands between backticks is code.
  const parts = (said?.hint ?? "").split("`").map((part, i) =>
    i % 2 ? Object.assign(document.createElement("code"), { textContent: part }) : part,
  );
  byId("message-hint").replaceChildren(...parts);
  byId("message-acts").replaceChildren(...(acts?.() ?? []));
  focus();
}

function focus() {
  const first = telling && !panel ? byId("message-acts").firstElementChild : field;
  if (first) first.focus();
  else document.activeElement?.blur();
}

// Open the list over what the window tells, or put it away.
function togglePanel(open = !panel) {
  if (!telling || panel === open) return;
  panel = open;
  list.reset();
  draw();
  focus();
}

function away() {
  if (over) invoke("put_away");
  else togglePanel(false);
}

// ⌘P in this window; the menu has the key on macOS.
const projectsKey = () => (over ? away() : togglePanel());

// How high the page is over a project's window, for the window to be so too: as
// all of the list, and with room for a question. It doesn't jump at each letter
// of a search.
let height = 0;
const scroll = document.querySelector(".scroll");
function fit() {
  if (!over || !shown) return;
  const around = byId("panel").offsetHeight - scroll.clientHeight;
  const below = parseFloat(getComputedStyle(scroll).paddingBottom);
  const rows = box.getBoundingClientRect().bottom - scroll.getBoundingClientRect().top;
  const list = around + rows + scroll.scrollTop + below;
  const now = Math.ceil(Math.max(list, asks.open ? asks.offsetHeight + 48 : 0));
  if (now === height || (field.value && now < height)) return;
  height = now;
  invoke("fit", { height });
}
const sizes = new ResizeObserver(fit);
for (const one of [box, asks, ...scroll.querySelectorAll(".note")]) sizes.observe(one);

const say = (text) => write("says", text);

let refreshing = false;
let again = false;
let soon = null;

function refreshSoon() {
  soon ??= setTimeout(() => {
    soon = null;
    refresh();
  }, REFRESH_SOON_MS);
}

// One at a time: a call that comes meanwhile runs it once more.
async function refresh() {
  if (refreshing) {
    again = true;
    return;
  }
  refreshing = true;
  const before = new Set(failures.values());
  try {
    show(await invoke("list_workspaces"), before);
  } catch (error) {
    workspaces ??= [];
    draw();
    say(`The projects can't be listed: ${error}`);
  } finally {
    refreshing = false;
    if (again) {
      again = false;
      refreshSoon();
    }
  }
}

// `before` are the failures from before the list was asked for.
function show(view, before) {
  workspaces = view.workspaces;
  known = true;
  for (const one of workspaces) {
    if (!one.open) lost.delete(one.id);
    const failed = failures.get(one.id);
    if (!before.has(failed)) continue;
    if (!stillHolds(failed, one)) failures.delete(one.id);
  }
  write("missing", view.missing ?? "");
  const { wanted, offered } = view;
  if (offered) list.offer(offered);
  // Such as the question before it stops.
  if (busy.has(wanted) && !opens.has(wanted)) {
    draw();
    say("The project can't be opened while it is busy. Pick it in the list when that is done.");
  } else if (wanted) {
    act("open", { id: wanted });
  } else {
    draw();
  }
}

// Do something with the project `id`, one thing at a time; `what` it is stands
// in its row meanwhile. A failure stays while a `quiet` thing is done, unless
// it is that thing's own: `quiet` is its name.
async function run(id, what, work, quiet) {
  if (busy.has(id)) return;
  busy.set(id, what);
  if (!quiet || failures.get(id)?.of === quiet) failures.delete(id);
  say("");
  draw();
  try {
    await work();
  } catch (error) {
    const failure = error?.message ? error : { message: String(error), helps: [] };
    failures.set(id, { failure, of: quiet });
  } finally {
    busy.delete(id);
    draw();
    await refresh();
  }
}

// The window alone tells about a project that is being opened in it, or not.
async function open(workspaceId, again = false) {
  opens.add(workspaceId);
  try {
    await invoke(again ? "restart" : "attach", { workspaceId });
  } finally {
    opens.delete(workspaceId);
  }
  about = null;
  list.offer(null);
  list.reset();
}

// Ask in this window. What has the focus, and Escape, is *Cancel*. Two projects
// may have a question at once, and an answer is for the one that it names. Nobody
// can answer in a window that is put away: that is *Cancel* too.
const ask = oneByOne(({ title, message }) => {
  if (!shown) return false;
  byId("ask-title").textContent = title;
  byId("ask-text").textContent = message;
  asks.returnValue = "";
  asks.showModal();
  byId("ask-no").focus();
  return new Promise((resolve) => {
    asks.addEventListener("close", () => resolve(asks.returnValue === "yes"), {
      once: true,
    });
  });
});

// Whether the project may stop: the person is asked if something would be lost.
async function mayStop(workspaceId) {
  const question = await invoke("stop_question", { workspaceId });
  return !question || ask(question);
}

function act(name, { id }) {
  const workspaceId = id;
  switch (name) {
    case "open":
    case "retry":
      if (!over) {
        about = id;
        panel = false;
      }
      return run(id, "opening", () => open(id));
    case "start":
      return run(id, "starting", () => invoke("start", { workspaceId }));
    // It may ask first, and says when it begins to stop.
    case "stop":
      return run(
        id,
        "",
        async () => (await mayStop(id)) && invoke("stop", { workspaceId }),
        name,
      );
    case "restart":
      return run(
        id,
        "",
        async () => {
          if (!(await mayStop(id))) return;
          failures.delete(id);
          await open(id, true);
        },
        name,
      );
    case "browser":
      return run(
        id,
        "opening",
        () => invoke("open_in_browser", { workspaceId }),
        name,
      );
    case "folder":
      return run(id, "", () => invoke("show_folder", { workspaceId }), name);
    case "log":
      return run(id, "", () => invoke("show_log", { workspaceId }), name);
    case "hide":
      return run(id, "", () => invoke("hide", { workspaceId }));
  }
}

// Ask for a project with `command` and open it.
async function choose(command) {
  let id;
  try {
    id = await invoke(command);
  } catch (error) {
    return say(String(error));
  }
  if (!id) return;
  list.reset();
  await refresh();
  await act("open", { id });
}

const chooseFolder = () => choose("choose_folder");
document.addEventListener("click", (event) => {
  const { does, act: name } = event.target.closest?.("button")?.dataset ?? {};
  if (does === "folder") chooseFolder();
  else if (does === "new") choose("new_project");
  else if (event.target.closest?.("#message-acts") && name) act(name, { id: about });
  else if (event.target.closest?.("#now")) togglePanel();
  else if (panel && !event.target.closest?.("#panel, dialog")) togglePanel(false);
});
field.addEventListener("input", () => say(""));

// A page can call the list at any moment. What opens, starts or stops something
// does nothing at first, so that it isn't hit by a key or a click that was meant
// for the page.
let shownAt = 0;
const tooSoon = () => over && performance.now() - shownAt < NOT_AT_FIRST_MS;
for (const type of ["mousedown", "click", "keydown"]) {
  addEventListener(
    type,
    (event) => {
      if (type === "keydown" && !["Enter", " "].includes(event.key)) return;
      if (type === "keydown" && event.key === " " && event.target === field) return;
      if (!tooSoon()) return;
      event.preventDefault();
      event.stopPropagation();
    },
    true,
  );
}

document.addEventListener("keydown", (event) => {
  const held = (onMac ? event.metaKey : event.ctrlKey) && !event.shiftKey && !event.altKey;
  if (asks.open) return;
  if (held && event.key.toLowerCase() === "o") {
    event.preventDefault();
    chooseFolder();
  } else if (held && event.key.toLowerCase() === "p") {
    event.preventDefault();
    projectsKey();
  } else if (event.key === "Escape" && telling && panel && event.target !== field) {
    togglePanel(false);
  }
});

// The menu's *Open a Folder…* and *Projects…*, on macOS.
listen("open-a-folder", chooseFolder);
listen("projects-key", projectsKey);

// The window was shown or hidden. There may be a project to open, which the list
// says (`wanted`), or one that did not open while it was hidden.
listen("list-shown", ({ payload }) => {
  ({ visible: shown, over } = payload);
  if (!shown) return asks.open && asks.close("");
  shownAt = performance.now();
  height = 0;
  if (payload.failed) about = payload.failed;
  panel = false;
  list.reset();
  draw();
  focus();
  fit();
  refresh();
});

listen("attach-progress", ({ payload }) => {
  if (!busy.has(payload.workspace_id)) return;
  busy.set(
    payload.workspace_id,
    ["starting", "stopping", "downloading"].includes(payload.stage) ? payload.stage : "opening",
  );
  draw();
});

listen("connection-state-changed", ({ payload }) => {
  if (payload.state.kind === "connected") lost.delete(payload.workspace_id);
  else lost.add(payload.workspace_id);
  refreshSoon();
});

refresh();
setInterval(() => shown && refreshSoon(), REFRESH_EVERY_MS);
