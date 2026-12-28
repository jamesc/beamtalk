// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

// Runs in every page of a workspace window. A browser goes back and forward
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
