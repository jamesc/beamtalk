// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

// The app's first window: the list of projects (`list.js`) over the app's
// commands. It talks to the Rust side only through `pickerIpc`
// (`tauri-bridge.js`, loaded first).

import { oneByOne, projectList, stillHolds } from "./list.js";

const { invoke, listen } = window.pickerIpc;

const REFRESH_EVERY_MS = 3000;
// Several events at once end in one refresh.
const REFRESH_SOON_MS = 150;

const byId = (id) => document.getElementById(id);
const header = document.querySelector("header");
const field = byId("find");
const box = byId("rows");
const none = byId("none");
const says = byId("says");
const missing = byId("missing");
const asks = byId("ask");

const onMac = navigator.platform.startsWith("Mac");
byId("folder-key").textContent = onMac ? "⌘O" : "Ctrl+O";

// What this window knows about projects besides what `list_workspaces` tells,
// by id: what is being done, what failed, whose connection is lost, and what is
// about to open.
const busy = new Map();
const opens = new Set();
const failures = new Map();
const lost = new Set();

let workspaces = [];
const list = projectList({ field, box, act });

function draw() {
  list.show(
    workspaces.map((one) => ({
      ...one,
      busy: busy.get(one.id),
      failure: failures.get(one.id)?.failure,
      lost: one.open && lost.has(one.id),
    })),
  );
}

function say(text, bad = true) {
  says.textContent = text;
  says.hidden = !text;
  says.classList.toggle("bad", bad);
}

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
    say(`The projects can't be listed: ${error}`);
  } finally {
    refreshing = false;
    if (again) {
      again = false;
      refreshSoon();
    }
  }
}

let wasEmpty = null;

// `before` are the failures from before the list was asked for.
function show(view, before) {
  workspaces = view.workspaces;
  for (const one of workspaces) {
    if (!one.open) lost.delete(one.id);
    const failed = failures.get(one.id);
    if (!before.has(failed)) continue;
    if (!stillHolds(failed, one)) failures.delete(one.id);
  }
  missing.textContent = view.missing ?? "";
  missing.hidden = !view.missing;
  const empty = workspaces.length === 0;
  header.hidden = empty;
  box.hidden = empty;
  none.hidden = !empty;
  if (empty !== wasEmpty) (empty ? byId("folder-first") : field).focus();
  wasEmpty = empty;
  draw();
  const { wanted } = view;
  if (!wanted) return;
  // Such as the question before it stops.
  if (busy.has(wanted) && !opens.has(wanted)) {
    say("The project can't be opened while it is busy. Pick it in the list when that is done.");
  } else {
    run(wanted, "opening", () => open(wanted));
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

async function open(workspaceId) {
  opens.add(workspaceId);
  try {
    await invoke("attach", { workspaceId });
  } finally {
    opens.delete(workspaceId);
  }
  list.reset();
}

// Ask in this window. What has the focus, and Escape, is *Cancel*. Two projects
// may have a question at once, and an answer is for the one that it names.
const ask = oneByOne(({ title, message }) => {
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

// Whether the project has stopped: the person may be asked, and say no.
async function stop(workspaceId) {
  const question = await invoke("stop", { workspaceId, sure: false });
  if (!question) return true;
  if (!(await ask(question))) return false;
  await invoke("stop", { workspaceId, sure: true });
  return true;
}

function act(name, { id }) {
  const workspaceId = id;
  switch (name) {
    case "open":
      return run(id, "opening", () => open(id));
    case "start":
      return run(id, "starting", () => invoke("start", { workspaceId }));
    // It may ask first, and says when it begins to stop.
    case "stop":
      return run(id, "", () => stop(id), name);
    case "restart":
      return run(
        id,
        "",
        async () => {
          if (!(await stop(id))) return;
          failures.delete(id);
          await open(id);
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
  say("");
  list.reset();
  await refresh();
  await run(id, "opening", () => open(id));
}

const chooseFolder = () => choose("choose_folder");
byId("folder").addEventListener("click", chooseFolder);
byId("folder-first").addEventListener("click", chooseFolder);
byId("new").addEventListener("click", () => choose("new_project"));
field.addEventListener("input", () => say(""));
document.addEventListener("keydown", (event) => {
  const held = onMac ? event.metaKey : event.ctrlKey;
  if (asks.open) return;
  if (held && event.key.toLowerCase() === "o") {
    event.preventDefault();
    chooseFolder();
  }
});

// The menu's *Open a Folder…*, on macOS.
listen("open-a-folder", chooseFolder);

// `beamtalk ide --app`, while the app runs: the list says which project.
listen("open-the-wanted", refresh);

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
setInterval(refreshSoon, REFRESH_EVERY_MS);
