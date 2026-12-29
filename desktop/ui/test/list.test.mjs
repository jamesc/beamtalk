// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { test } from "node:test";

import {
  acts,
  firstButtons,
  helpButtons,
  helps,
  oneByOne,
  projectList,
  ranFor,
  sections,
  side,
  stillHolds,
  told,
  when,
} from "../list.js";
import { page } from "./dom.mjs";

const NOW = new Date(2026, 11, 28, 9, 0); // a Monday
const ago = (days) => new Date(2026, 11, 28 - days, 23, 0) / 1000;

const version = (short, differs = false) => ({ short, full: short, differs });
const running = (name, more = {}) => ({
  id: name,
  name,
  path: `~/src/${name}`,
  running: true,
  open: false,
  shows_id: false,
  version: version("0.12.0"),
  last_open: null,
  ...more,
});
const stopped = (name, days, more = {}) =>
  running(name, { running: false, version: null, last_open: ago(days), ...more });

test("a question waits for the answer to the one before", async () => {
  const asked = [];
  const ask = oneByOne(
    (name) => new Promise((resolve) => asked.push({ name, resolve })),
  );
  const [first, second] = [ask("first"), ask("second")];
  await new Promise(setImmediate);
  assert.deepEqual(asked.map(({ name }) => name), ["first"]);
  asked[0].resolve(true);
  assert.equal(await first, true);
  await new Promise(setImmediate);
  assert.deepEqual(asked.map(({ name }) => name), ["first", "second"]);
  asked[1].resolve(false);
  assert.equal(await second, false);
});

test("a time is said as a person says it", () => {
  const said = (days) => when(ago(days), NOW);
  assert.equal(when(null, NOW), "");
  assert.deepEqual(
    [0, 1, 2, 3, 6, 7, 13, 14, 30].map(said),
    [
      "today",
      "yesterday",
      "2 days ago",
      "Friday",
      "Tuesday",
      "last week",
      "last week",
      "2 weeks ago",
      "4 weeks ago",
    ],
  );
  assert.equal(said(70), "October");
  assert.equal(said(400), "November 2025");
  assert.equal(said(-1), "today");
});

test("a row ends with what matters now", () => {
  assert.equal(side(running("a")), "0.12.0");
  assert.equal(side(running("a", { open: true })), "open · 0.12.0");
  assert.equal(side(running("a", { open: true, version: null })), "open");
  assert.equal(side(running("a", { open: true, lost: true })), "connection lost");
  assert.equal(side(stopped("a", 1), NOW), "yesterday");
  assert.equal(side(stopped("a", 1, { busy: "starting" }), NOW), "starting…");
});

test("one that runs for long, or that stopped by itself, says so", () => {
  const before = (hours) => NOW / 1000 - hours * 60 * 60;
  assert.deepEqual(
    [0, 0.9, 1, 23.9, 24, 47, 72].map((hours) => ranFor(before(hours), NOW)),
    ["", "", "1 h", "23 h", "1 day", "1 day", "3 days"],
  );
  assert.equal(ranFor(null, NOW), "");
  const forgotten = running("a", { started: before(72) });
  assert.equal(side(forgotten, NOW), "3 days · 0.12.0");
  assert.equal(side({ ...forgotten, open: true }, NOW), "open · 3 days · 0.12.0");
  assert.equal(
    side(stopped("a", 1, { stopped_idle: true }), NOW),
    "stopped when idle · yesterday",
  );
});

test("one whose application isn't running says so, and only while it is open", () => {
  const why = { no_application: "SHOP_DB is not set" };
  assert.equal(side(running("a", why), NOW), "without its application · 0.12.0");
  assert.equal(
    side(running("a", { open: true, no_application: "" }), NOW),
    "open · without its application · 0.12.0",
  );
  assert.equal(side(running("a", { no_application: null }), NOW), "0.12.0");
  assert.equal(side(stopped("a", 1, why), NOW), "yesterday");
});

test("the three opened last are shown, and more when asked or searched", () => {
  const projects = [
    running("run"),
    ...[5, 1, 3, 2, 4].map((days) => stopped(`s${days}`, days)),
  ];
  const names = (query, folded) => {
    const found = sections(projects, query, folded);
    return [found.title, found.stopped.map(({ name }) => name).join(" "), found.more];
  };
  assert.deepEqual(names("", true), ["Recent", "s1 s2 s3", 2]);
  assert.deepEqual(names("", false), ["Recent", "s1 s2 s3 s4 s5", 0]);
  assert.deepEqual(names("S", true), ["Stopped", "s1 s2 s3 s4 s5", 0]);
  assert.deepEqual(names("s5", true), ["Stopped", "s5", 0]);
});

test("a search looks at name, path and an id that is shown", () => {
  const find = (project, query) => {
    const found = sections([project], query, true);
    return found.running.length === 1;
  };
  const shop = running("shop", { id: "staging", path: "~/work/Shop" });
  assert.ok(find(shop, "SHOP") && find(shop, "work"));
  assert.ok(!find(shop, "staging"));
  assert.ok(find({ ...shop, shows_id: true }, "stag"));
  assert.ok(!find({ ...shop, path: null }, "work"));
});

test("what one can do depends on whether it runs", () => {
  assert.deepEqual(acts(running("a")), ["stop", "folder"]);
  assert.deepEqual(acts(stopped("a", 1)), ["start", "folder", "hide"]);
  const failure = { message: "", helps: ["browser", "restart", "log"] };
  assert.deepEqual(helps(running("a", { failure })), failure.helps);
  assert.deepEqual(helps(stopped("a", 1, { failure })), ["browser", "log"]);
});

test("a failure goes when its project starts, stops, opens or closes", () => {
  for (const open of [false, true]) {
    const failed = {};
    const now = { running: true, open };
    assert.ok(stillHolds(failed, now) && stillHolds(failed, now));
    assert.ok(!stillHolds(failed, { ...now, open: !open }));
    assert.ok(!stillHolds(failed, { ...now, running: false }));
  }
});

// The list on a page, with the ways to use it.
function shown(projects, more = {}) {
  const { field, box } = page();
  const asked = [];
  const list = projectList({
    field,
    box,
    act: (name, project) => asked.push(`${name} ${project.id}`),
    away: () => asked.push("away"),
    ...more,
  });
  list.show(projects);
  const texts = (selector) => box.querySelectorAll(selector).map((e) => e.textContent);
  return {
    list,
    field,
    box,
    asked,
    texts,
    names: () => texts(".name").join(" "),
    picked: () => box.querySelector(".row.on")?.dataset.id,
    acts: () => texts(".row.on .more:not([hidden]) button"),
    focused: () => document.activeElement,
    key: (key, more = {}) => document.activeElement.fire("keydown", { key, ...more }),
    type(text) {
      field.value = text;
      field.fire("input");
    },
    click: (text) =>
      box
        .querySelectorAll("button")
        .find((b) => b.textContent.startsWith(text))
        .fire("click"),
  };
}

const some = () => [
  running("factory"),
  running("counter", { version: version("0.11.0", true) }),
  ...[1, 2, 3, 4, 5].map((days) => stopped(`s${days}`, days)),
];

test("arrows pick, Enter opens, a click too", () => {
  const page = shown(some());
  assert.deepEqual(page.texts("li.group"), ["Running", "Recent"]);
  assert.equal(page.picked(), "factory");
  page.key("ArrowUp");
  assert.equal(page.picked(), "factory");
  assert.ok(page.key("ArrowDown"));
  assert.equal(page.picked(), "counter");
  page.key("Enter");
  page.click("s2");
  assert.deepEqual(page.asked, ["open counter", "open s2"]);
  assert.equal(page.focused(), page.field);
});

test("one that is offered stands first and is picked, until it runs", () => {
  const page = shown(some());
  page.list.offer("s4");
  page.list.show(some());
  assert.deepEqual(page.texts("li.group"), ["Last open", "Running", "Recent"]);
  assert.equal(page.names(), "s4 factory counter s1 s2 s3");
  assert.equal(page.picked(), "s4");
  page.key("Enter");
  assert.deepEqual(page.asked, ["open s4"]);
  page.type("factory");
  assert.equal(page.names(), "factory");
  page.type("");
  page.list.show([...some().filter(({ id }) => id !== "s4"), running("s4")]);
  assert.equal(page.names(), "factory counter s4 s1 s2 s3");
});

test("typing searches and picks the first that fits", () => {
  const page = shown(some());
  page.key("ArrowDown");
  page.type("s");
  assert.equal(page.picked(), "factory"); // ~/src
  page.type("s4");
  assert.equal(page.names(), "s4");
  assert.equal(page.picked(), "s4");
  page.type("nothing like it");
  assert.deepEqual(page.texts("li"), [
    "No project of this name. Open its folder instead.",
  ]);
  assert.ok(page.key("Enter"));
  assert.deepEqual(page.asked, []);
  page.key("Escape");
  assert.equal(page.field.value, "");
  assert.equal(page.picked(), "factory");
});

test("→ shows what else there is and goes through it, ← goes back", () => {
  const page = shown(some());
  assert.deepEqual(page.acts(), []);
  page.key("ArrowDown");
  page.key("ArrowRight");
  assert.deepEqual(page.acts(), ["Stop", "Show the folder"]);
  assert.match(page.texts(".row.on")[0], /Runs another version than this app\./);
  // It follows the picked row.
  page.key("ArrowDown");
  assert.deepEqual(page.acts(), [
    "Start without opening",
    "Show the folder",
    "Remove from the list",
  ]);
  page.key("ArrowRight");
  page.key("ArrowRight");
  assert.equal(page.focused().textContent, "Show the folder");
  assert.ok(!page.key("Enter"), "Enter presses the button");
  page.key("ArrowLeft");
  page.key("ArrowLeft");
  assert.equal(page.focused(), page.field);
  page.key("ArrowLeft");
  assert.deepEqual(page.acts(), []);
});

test("→ and ← move the cursor in a text first", () => {
  const page = shown(some());
  page.type("s4");
  page.field.cursor = 0;
  assert.ok(!page.key("ArrowRight"));
  assert.deepEqual(page.acts(), []);
  page.field.cursor = undefined;
  assert.ok(!page.key("ArrowLeft"));
  assert.ok(page.key("ArrowRight"));
  assert.equal(page.acts().length, 3);
});

test("keys with a modifier or of an input method are left alone", () => {
  const page = shown(some());
  assert.ok(!page.key("ArrowDown", { ctrlKey: true }));
  assert.ok(!page.key("Enter", { isComposing: true }));
  assert.deepEqual(page.asked, []);
  assert.equal(page.picked(), "factory");
});

test("a right click shows a row's actions", () => {
  const page = shown(some());
  const row = page.box.querySelectorAll(".row")[2];
  assert.ok(row.querySelector(".name").fire("contextmenu"));
  assert.equal(page.picked(), "s1");
  page.click("Remove from the list");
  assert.deepEqual(page.asked.at(-1).split(" ")[0], "hide");
});

test("the rest unfolds by a click or by going down", () => {
  const all = "factory counter s1 s2 s3 s4 s5";
  const clicked = shown(some());
  assert.equal(clicked.names(), "factory counter s1 s2 s3");
  clicked.click("› 2 more");
  assert.equal(clicked.names(), all);

  const page = shown(some());
  for (let i = 0; i < 5; i++) page.key("ArrowDown");
  assert.equal(page.names(), all);
  assert.equal(page.picked(), "s4");
});

test("a failure stands in its row with what may help", () => {
  const failure = { message: "Did not open.", helps: ["browser", "restart", "log"] };
  const page = shown([running("a", { failure })]);
  assert.deepEqual(page.texts(".bad"), ["Did not open."]);
  assert.equal(page.box.querySelectorAll(".dot.wrong").length, 1);
  // Its text can be selected; a click elsewhere leaves the focus in the field.
  assert.ok(!page.box.querySelector(".bad").fire("mousedown"));
  assert.ok(page.box.querySelector(".main").fire("mousedown"));
  page.click("Stop and start again");
  assert.deepEqual(page.asked, ["restart a"]);
});

test("a click on what failed takes neither the keys nor the menu with Copy", () => {
  const failure = { message: "Did not open.", helps: [] };
  const page = shown([running("a", { failure }), running("b")]);
  assert.ok(!page.box.querySelector(".bad").fire("contextmenu"));
  document.body.focus();
  assert.ok(!page.key("c", { ctrlKey: true }));
  assert.equal(page.focused(), document.body);
  page.key("ArrowDown");
  assert.equal(page.focused(), page.field);
  assert.equal(page.picked(), "b");
});

test("the list has no keys while a question is open", () => {
  const page = shown([running("a")]);
  const question = document.createElement("dialog");
  question.dataset.open = "";
  document.body.append(question);
  document.body.focus();
  page.key("Enter");
  assert.deepEqual(page.asked, []);
});

test("Escape first clears what is there, and then puts the list away", () => {
  const page = shown(some());
  page.type("count");
  page.key("ArrowRight", {});
  page.key("Escape");
  assert.equal(page.field.value, "");
  assert.deepEqual([page.acts(), page.asked], [[], []]);
  page.key("Escape");
  assert.deepEqual(page.asked, ["away"]);
});

test("the keys do nothing while something else stands in the list's place", () => {
  let off = true;
  const page = shown([running("a")], { off: () => off });
  document.body.focus();
  page.key("Enter");
  assert.equal(page.focused(), document.body);
  assert.deepEqual(page.asked, []);
  off = false;
  page.key("Enter");
  assert.deepEqual(page.asked, ["open a"]);
});

test("what failed is said about the project by its name", () => {
  const say = (message) => told({ name: "shop", failure: { message } });
  assert.deepEqual(say("Did not open: it runs Beamtalk 0.11.0."), {
    title: "shop did not open",
    why: "It runs Beamtalk 0.11.0.",
  });
  assert.deepEqual(say("Did not open in the browser: no: port"), {
    title: "shop did not open in the browser",
    why: "No: port",
  });
  assert.deepEqual(say("Beamtalk is missing."), {
    title: "shop did not open",
    why: "Beamtalk is missing.",
  });
});

test("the ways to a first project do what the list's own buttons do", () => {
  page();
  const html = readFileSync(new URL("../index.html", import.meta.url), "utf8");
  const inTheList = [...html.matchAll(/data-does="(\w+)"/g)].map(([, does]) => does);
  assert.deepEqual(firstButtons().map(({ dataset }) => dataset.does), inTheList);
});

test("what may help first stands out, the rest are links", () => {
  shown([]);
  const project = stopped("a", 1, { failure: { helps: ["browser", "restart", "log"] } });
  const drawn = helpButtons(project, ["btn go"]).map((b) => [b.className, b.dataset.act]);
  assert.deepEqual(drawn, [["btn go", "browser"], ["link", "log"]]);
});

test("a row stays the same element while nothing about it changes", () => {
  const page = shown(some());
  page.key("ArrowDown");
  const row = (id) => page.box.querySelectorAll(".row").find((r) => r.dataset.id === id);
  const [factory, counter] = [row("factory"), row("counter")];
  const next = some();
  next[0].open = true;
  page.list.show(next);
  assert.notEqual(row("factory"), factory);
  assert.equal(row("counter"), counter);
  assert.equal(page.picked(), "counter");
  // The picked one is gone: the first is picked.
  page.list.show(next.filter(({ id }) => id !== "counter"));
  assert.equal(page.picked(), "factory");
});

test("a button that goes away gives the focus back to the search", () => {
  const page = shown(some());
  page.key("ArrowRight");
  page.key("ArrowRight");
  assert.equal(page.focused().textContent, "Stop");
  page.list.show([stopped("factory", 0), ...some().slice(1)]);
  assert.equal(page.focused(), page.field);
});
