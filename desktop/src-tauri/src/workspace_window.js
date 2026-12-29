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

// A browser goes back and forward
// with these keys; a window of the app has no button for it either. Not while the
// person writes: an editor uses the keys itself, and leaving would drop the text.
addEventListener("keydown", (event) => {
  if (event.defaultPrevented || event.shiftKey) return
  if (event.target.closest?.(".cm-editor, textarea, input")) return
  const mac = navigator.platform.startsWith("Mac")
  const held = mac
    ? event.metaKey && !event.ctrlKey && !event.altKey
    : event.altKey && !event.ctrlKey && !event.metaKey
  if (!held) return
  if (event.key === (mac ? "[" : "ArrowLeft")) history.back()
  else if (event.key === (mac ? "]" : "ArrowRight")) history.forward()
  else return
  event.preventDefault()
})
