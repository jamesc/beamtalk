// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// AskAbout — the button that comes up at a text selected on the page of `/next` or in the
// list of its panel, and takes the text along with the next question to the agent (BT-7346).
// ⌘J or Ctrl+J does the same. With nothing selected, the key takes what is open on the page.
//
// Nothing goes to the server before the click or the key.

import { copied } from "./code_paint"

// How long a selection has to stay as it is, so that the button doesn't flicker along.
const SETTLED_MS = 200
const GAP = 6
// Where a tap could miss, or the system shows a menu and handles of its own at the selection:
// the button stands at the lower edge instead.
const TAPPED = "(max-width: 900px), (pointer: coarse)"

// The selected text and where it stands, or null if there is none to ask about.
function selected() {
  const selection = document.getSelection()
  if (!selection || selection.rangeCount === 0 || selection.isCollapsed) return null
  // The browser counts what is selected in a field as the selection of the page.
  if (document.activeElement?.matches("input, textarea")) return null
  const range = selection.getRangeAt(0)
  const node = range.commonAncestorContainer
  const inside = node.nodeType === Node.ELEMENT_NODE ? node : node.parentElement
  if (!inside?.closest("#page, #work-log")) return null
  // An editor draws only the lines in view, but it knows all of them.
  const view = inside.closest(".cm-wrap")?.cmView
  const { from, to } = view?.state.selection.main ?? {}
  const text = view ? view.state.sliceDoc(from, to) : (copied(selection) ?? selection.toString())
  if (text.trim() === "") return null
  return { text, from: inside.closest("[data-from]")?.dataset.from ?? "", range, inside }
}

export const AskAbout = {
  mounted() {
    const tapped = window.matchMedia(TAPPED)
    this.stop = new AbortController()
    const { signal } = this.stop
    const hide = () => {
      this.found = null
      this.el.hidden = true
    }

    const place = () => {
      const { range, inside } = this.found
      const seen = inside.closest("#page, #work-log").getBoundingClientRect()
      const end = [...range.getClientRects()].at(-1)
      // Scrolled away, or taken off the page by a patch.
      if (!end || end.bottom < seen.top || end.top > seen.bottom) {
        this.el.hidden = true
        return
      }
      this.el.hidden = false
      const { offsetWidth: width, offsetHeight: height } = this.el
      const middle = tapped.matches ? (seen.left + seen.right) / 2 : end.right
      const left = Math.min(middle - width / 2, seen.right - width - GAP)
      const low = seen.bottom - height - GAP
      // At the lower edge, unless it would lie on what is selected.
      const top = tapped.matches
        ? end.bottom > low ? seen.top + GAP : low
        : Math.min(end.bottom + GAP, window.innerHeight - height - GAP)
      this.el.style.left = `${Math.max(left, seen.left + GAP, GAP)}px`
      this.el.style.top = `${top}px`
    }

    const look = () => {
      this.found = selected()
      if (this.found) place()
      else hide()
    }

    let pressed = false
    const soon = () => {
      clearTimeout(this.timer)
      if (!pressed) this.timer = setTimeout(look, SETTLED_MS)
    }
    document.addEventListener(
      "selectionchange",
      () => {
        if (document.getSelection()?.isCollapsed) {
          clearTimeout(this.timer)
          hide()
        } else soon()
      },
      { signal },
    )
    // While the mouse still selects, the button would be in its way.
    const down = ({ target }) => (pressed = !this.el.contains(target))
    const up = () => {
      pressed = false
      soon()
    }
    window.addEventListener("pointerdown", down, { signal, capture: true })
    window.addEventListener("pointerup", up, { signal, capture: true })
    window.addEventListener("pointercancel", up, { signal, capture: true })
    const moved = () => this.found && place()
    window.addEventListener("scroll", moved, { signal, capture: true, passive: true })
    window.addEventListener("resize", moved, { signal })

    const ask = (found) => {
      // One more than goes along, so that the server can say that it was cut.
      const text = [...found.text].slice(0, Number(this.el.dataset.most) + 1).join("")
      this.pushEvent("agent_about", { what: "text", text, from: found.from })
      clearTimeout(this.timer)
      document.getSelection()?.removeAllRanges()
      hide()
    }
    // The press must not end the selection before the click counts.
    this.el.addEventListener("pointerdown", (event) => event.preventDefault())
    this.el.addEventListener("mousedown", (event) => event.preventDefault())
    this.el.addEventListener("click", () => this.found && ask(this.found))

    window.addEventListener(
      "keydown",
      (event) => {
        if (event.defaultPrevented || event.repeat || event.key?.toLowerCase() !== "j") return
        if (!(event.metaKey || event.ctrlKey) || event.altKey || event.shiftKey) return
        event.preventDefault()
        const found = selected()
        if (found) ask(found)
        // A text that can't go along, as in the box, is not what is open on the page.
        else if (document.getSelection()?.isCollapsed ?? true)
          this.pushEvent("agent_about", { what: "here" })
      },
      { signal },
    )
  },
  destroyed() {
    clearTimeout(this.timer)
    this.stop.abort()
  },
}
