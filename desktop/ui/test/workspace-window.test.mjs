// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

import assert from "node:assert/strict"
import { readFileSync } from "node:fs"
import { test } from "node:test"

const script = readFileSync(new URL("../../src-tauri/src/workspace_window.js", import.meta.url), "utf8")

// The script in a page at `pathname`: what it listens to, the page's root, and where
// the window went: "back", "forward", an address or nowhere.
function run(platform, { pathname = "/next", root = { dataset: {} } } = {}) {
  const page = { listeners: [], document: { documentElement: root }, went: null }
  const history = {
    back: () => (page.went = "back"),
    forward: () => (page.went = "forward"),
  }
  const names = ["addEventListener", "navigator", "history", "document", "location", "open"]
  new Function(...names, "KeyboardEvent", script)(
    (type, listener) => page.listeners.push({ type, listener }),
    { platform },
    history,
    page.document,
    { pathname },
    (address) => (page.went = address),
    class {
      constructor(type, init) {
        Object.assign(this, { type, ...init })
      }
    },
  )
  page.fire = (type, event) => {
    for (const each of page.listeners) if (each.type === type) each.listener(event)
  }
  return page
}

function press(platform, keys, writingIn = null, pathname = "/next") {
  const page = run(platform, { pathname })
  const event = {
    target: { closest: (selector) => (selector.includes(writingIn) ? {} : null) },
    ctrlKey: false,
    shiftKey: false,
    altKey: false,
    metaKey: false,
    preventDefault() {
      this.defaultPrevented = true
    },
    ...keys,
  }
  page.fire("keydown", event)
  // The key does nothing else, exactly if it did something here.
  assert.equal(event.defaultPrevented ?? false, page.went !== null)
  return page.went
}

test("the browser's keys go back and forward", () => {
  assert.equal(press("Linux x86_64", { altKey: true, key: "ArrowLeft" }), "back")
  assert.equal(press("Linux x86_64", { altKey: true, key: "ArrowRight" }), "forward")
  assert.equal(press("Linux x86_64", { altKey: true, shiftKey: true, key: "ArrowLeft" }), null)
})

test("on macOS only the menu has the keys, so that one press is one step", () => {
  assert.equal(press("MacIntel", { metaKey: true, key: "[" }), null)
  assert.equal(press("MacIntel", { altKey: true, key: "ArrowLeft" }), null)
})

// What the menu says, while `writingIn` has the focus: where the window went, and what
// key the editor got instead.
function menu(steps, key, writingIn = null) {
  const page = run("MacIntel")
  let got = null
  page.document.activeElement = {
    closest: (selector) => (selector.includes(writingIn) ? {} : null),
    dispatchEvent: (event) => (got = event),
  }
  page.fire("beamtalk:go", { detail: { steps, key } })
  return [page.went, got && `${got.type} ${got.metaKey ? "Cmd" : ""}${got.key}`]
}

test("the menu goes back and forward, and leaves its keys to an editor", () => {
  assert.deepEqual(menu(-1, true), ["back", null])
  assert.deepEqual(menu(1, false), ["forward", null])
  assert.deepEqual(menu(-1, true, ".cm-editor"), [null, "keydown Cmd["])
  assert.deepEqual(menu(1, true, "textarea"), [null, "keydown Cmd]"])
  // A click on the item always goes.
  assert.deepEqual(menu(-1, false, ".cm-editor"), ["back", null])
})

test("a key pressed while writing does not leave the page", () => {
  assert.equal(press("Linux x86_64", { altKey: true, key: "ArrowLeft" }, "textarea"), null)
  assert.equal(press("Linux x86_64", { altKey: true, key: "ArrowLeft" }, "input"), null)
})

test("the page is told that it is in the app", () => {
  assert.equal(run("Linux x86_64").document.documentElement.dataset.app, "")
  // Even if it is not there yet when the script runs.
  const early = run("Linux x86_64", { root: null })
  early.document.documentElement = { dataset: {} }
  early.fire("DOMContentLoaded")
  assert.equal(early.document.documentElement.dataset.app, "")
})

test("Ctrl+P asks for the list of projects, also while writing", () => {
  const list = "beamtalk-app:projects"
  const key = { ctrlKey: true, key: "p" }
  assert.equal(press("Linux x86_64", key), list)
  assert.equal(press("Win32", key, ".cm-editor", "/next/code/Counter"), list)
  assert.equal(press("Linux x86_64", { ...key, shiftKey: true, key: "P" }), null)
  // On macOS the menu has the key, and Ctrl+P is "line up".
  assert.equal(press("MacIntel", key), null)
})

test("at the old screens Ctrl+P still prints a value", () => {
  assert.equal(press("Linux x86_64", { ctrlKey: true, key: "p" }, null, "/classic"), null)
  const shifted = { ctrlKey: true, shiftKey: true, key: "P" }
  assert.equal(press("Linux x86_64", shifted, null, "/classic"), "beamtalk-app:projects")
})
