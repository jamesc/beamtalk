// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

import assert from "node:assert/strict"
import { readFileSync } from "node:fs"
import { test } from "node:test"

const script = readFileSync(new URL("../../src-tauri/src/workspace_window.js", import.meta.url), "utf8")

// Where the key took the window: "back", "forward" or nowhere.
function press(platform, event, writingIn = null) {
  let handler
  let went = null
  const history = {
    back: () => (went = "back"),
    forward: () => (went = "forward"),
  }
  const listen = (_type, added) => (handler = added)
  new Function("addEventListener", "navigator", "history", script)(listen, { platform }, history)
  const target = { closest: (selector) => (selector.includes(writingIn) ? {} : null) }
  handler({ target, preventDefault() {}, ...event })
  return went
}

test("the browser's keys go back and forward", () => {
  assert.equal(press("MacIntel", { metaKey: true, key: "[" }), "back")
  assert.equal(press("MacIntel", { metaKey: true, key: "]" }), "forward")
  assert.equal(press("Linux x86_64", { altKey: true, key: "ArrowLeft" }), "back")
  assert.equal(press("Linux x86_64", { altKey: true, key: "ArrowRight" }), "forward")
  assert.equal(press("Linux x86_64", { altKey: true, shiftKey: true, key: "ArrowLeft" }), null)
})

test("a key pressed while writing does not leave the page", () => {
  assert.equal(press("MacIntel", { metaKey: true, key: "[" }, ".cm-editor"), null)
  assert.equal(press("Linux x86_64", { altKey: true, key: "ArrowLeft" }, "textarea"), null)
  assert.equal(press("Linux x86_64", { altKey: true, key: "ArrowLeft" }, "input"), null)
})
