// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// SplitDrag — the divider beside the Workspace panel (BT-2576), which moves the panel's
// left edge:
//
//   <div phx-hook="SplitDrag" data-split="next-work" data-var="--work-w"
//        data-min="320" data-min-other="620" tabindex="0"></div>
//
// The panel's width is a CSS custom property on the root element, moved here without the
// server. `localStorage` keeps it, and the page reads it from there before it is drawn
// (root.html.heex). The arrow keys move the divider too, and a double click takes the
// saved width away.

// Clamp `n` into the inclusive `[lo, hi]` box. When the available range is
// degenerate (lo > hi, e.g. a tiny viewport) the lower bound wins.
const clamp = (n, lo, hi) => Math.max(lo, Math.min(hi, n))

const STEP = 20

export const SplitDrag = {
  mounted() {
    this.key = "bt.split." + this.el.dataset.split
    this.varName = this.el.dataset.var
    this.min = parseInt(this.el.dataset.min, 10)
    this.minOther = parseInt(this.el.dataset.minOther, 10)
    this.root = document.documentElement
    // Null when not dragging.
    this.drag = null

    this.onMove = (e) => {
      e.preventDefault()
      this.to(e.clientX)
    }
    this.onUp = () => this.end()
    this.el.addEventListener("mousedown", (e) => this.start(e))
    this.el.addEventListener("keydown", (e) => this.step(e))
    this.el.addEventListener("dblclick", () => this.reset())
  },

  // A reconnect can destroy the hook while it is dragged: the listeners and the class of
  // the page must go then, too.
  destroyed() {
    this.end()
  },

  step(e) {
    const by = { ArrowLeft: -STEP, ArrowRight: STEP }[e.key]
    if (!by) return
    e.preventDefault()
    const rect = this.el.getBoundingClientRect()
    this.begin()
    this.to(rect.left + rect.width / 2 + by)
    this.end()
  },

  reset() {
    this.write(null)
    this.root.style.removeProperty(this.varName)
  },

  start(e) {
    if (e.button !== 0) return
    e.preventDefault()
    this.begin()
    document.body.classList.add("col-resizing")
    document.addEventListener("mousemove", this.onMove)
    document.addEventListener("mouseup", this.onUp)
  },

  begin() {
    const { width, right } = this.root.getBoundingClientRect()
    this.drag = { hi: Math.max(this.min, width - this.minOther), end: right, size: null }
  },

  to(pointer) {
    this.drag.size = Math.round(clamp(this.drag.end - pointer, this.min, this.drag.hi))
    this.root.style.setProperty(this.varName, `${this.drag.size}px`)
  },

  end() {
    if (!this.drag) return
    document.body.classList.remove("col-resizing")
    document.removeEventListener("mousemove", this.onMove)
    document.removeEventListener("mouseup", this.onUp)
    if (this.drag.size !== null) this.write(`${this.drag.size}px`)
    this.drag = null
  },

  write(value) {
    try {
      if (value === null) window.localStorage.removeItem(this.key)
      else window.localStorage.setItem(this.key, value)
    } catch {
      // No storage: the width holds until the page is loaded again.
    }
  },
}
