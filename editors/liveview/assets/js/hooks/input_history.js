// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// What was run from an input, to bring back with ↑ and ↓ (BT-7090). Kept in the
// browser tab, whole texts as they were typed. The text being written when the
// first one is brought back is the newest step, so ↓ returns to it.

import { readTab, writeTab } from "./tab_store"

// The most texts kept.
const KEPT = 100

export function inputHistory(key) {
  const past = JSON.parse(readTab(key) || "[]")
  // The step shown: `past.length` is the text being written.
  let at = past.length
  let written = ""

  return {
    add(text) {
      if (text.trim() !== "" && text !== past.at(-1)) {
        past.push(text)
        past.splice(0, past.length - KEPT)
        writeTab(key, JSON.stringify(past))
      }
      at = past.length
    },
    // The text before or after the one shown, or null when there is none.
    prev(shown) {
      if (at === 0) return null
      if (at === past.length) written = shown
      at -= 1
      return past[at]
    },
    next() {
      if (at === past.length) return null
      at += 1
      return at === past.length ? written : past[at]
    },
    // The input got its text some other way.
    leave() {
      at = past.length
    },
  }
}
