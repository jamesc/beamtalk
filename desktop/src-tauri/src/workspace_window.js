// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

// Runs in every page of a workspace window, before the page's own scripts.

// The project's name in the IDE is a link to the app's list of projects, which only
// the app has: the page shows it as one by this mark.
const mark = () => {
  if (document.documentElement) document.documentElement.dataset.app = ""
}
mark()
if (!document.documentElement) addEventListener("DOMContentLoaded", mark)

// The key of the same list. On macOS it is in the app's menu. The old screens
// print a value with Ctrl+P, so there it takes Shift too.
addEventListener("keydown", (event) => {
  if (event.defaultPrevented || navigator.platform.startsWith("Mac")) return
  if (!event.ctrlKey || event.altKey || event.metaKey || event.key.toLowerCase() !== "p") return
  const atNext = /^\/next(\/|$)/.test(location.pathname)
  if (event.shiftKey === atNext) return
  event.preventDefault()
  open("beamtalk-app:projects")
})

// A browser goes back and forward with Alt and an arrow; a window of the app has no such
// key of its own. Not while the person writes: an editor uses the keys itself, and leaving
// would drop the text.
const WRITING = ".cm-editor, textarea, input"
const go = (steps) => (steps < 0 ? history.back() : history.forward())
addEventListener("keydown", (event) => {
  if (event.defaultPrevented || navigator.platform.startsWith("Mac")) return
  if (!event.altKey || event.ctrlKey || event.metaKey || event.shiftKey) return
  if (event.target.closest?.(WRITING)) return
  if (event.key === "ArrowLeft") go(-1)
  else if (event.key === "ArrowRight") go(1)
  else return
  event.preventDefault()
})

// On macOS the app's menu has the keys, and sends this (`menu.rs`). Its item may be
// chosen with the mouse at any time; its key goes to an editor that has the focus.
addEventListener("beamtalk:go", ({ detail: { steps, key } }) => {
  const writing = key && document.activeElement?.closest?.(WRITING)
  if (!writing) return go(steps)
  const pressed = { key: steps < 0 ? "[" : "]", metaKey: true, bubbles: true, cancelable: true }
  document.activeElement.dispatchEvent(new KeyboardEvent("keydown", pressed))
})
