// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// What /next keeps in this browser tab, most of it for the Workspace panel, still there
// after the page is loaded again. It belongs to the person signed in: someone else who
// signs in in the same tab finds nothing. A browser can refuse storage, or have no
// room: the text is then only on the page.

const OWNER = "work:owner"
export const TEXT = "work:text"
export const PAST = "work:past"
export const QUESTION = "work:question"
// What the box of the panel does: "run" or "ask".
export const BOX = "work:box"
// What was typed on the page without a connection (typed_text.js).
export const TYPED = "page:typed"

export function readTab(key) {
  try {
    return window.sessionStorage.getItem(key)
  } catch {
    return null
  }
}

export function writeTab(key, text) {
  try {
    window.sessionStorage.setItem(key, text)
  } catch {}
}

// Forget what is kept unless it is `owner`'s.
export function openTab(owner) {
  if (readTab(OWNER) === owner) return
  try {
    for (const key of [TEXT, PAST, QUESTION, BOX, TYPED]) window.sessionStorage.removeItem(key)
  } catch {}
  writeTab(OWNER, owner)
}
