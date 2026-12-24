// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// What was run in the Workspace panel of /next, to bring back with ↑ and ↓
// (BT-7090): whole texts as they were typed. The text being written when the first
// one is brought back is the newest step, so ↓ returns to it. All of it is kept in
// the browser tab, the step shown and that text too.

import { PAST, readTab, writeTab } from "./tab_store"

// The most texts kept.
const KEPT = 100

export function inputHistory() {
  // `at` is the step shown: `past.length` is the text being written.
  const { past, ...kept } = JSON.parse(readTab(PAST)) || { past: [], at: 0, written: "" }
  let { at, written } = kept

  const go = (step) => {
    at = step
    writeTab(PAST, JSON.stringify({ past, at, written }))
  }

  return {
    add(text) {
      if (text.trim() !== "" && text !== past.at(-1)) {
        past.push(text)
        past.splice(0, past.length - KEPT)
      }
      go(past.length)
    },
    // The text before or after the one shown, or null when there is none.
    prev(shown) {
      if (at === 0) return null
      if (at === past.length) written = shown
      go(at - 1)
      return past[at]
    },
    next() {
      if (at === past.length) return null
      go(at + 1)
      return at === past.length ? written : past[at]
    },
    // The text was changed: it is the one being written now.
    leave() {
      if (at !== past.length) go(past.length)
    },
  }
}
