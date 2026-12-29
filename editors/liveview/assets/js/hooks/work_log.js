// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// WorkLog — the list that grows in `/next`'s panel: what was run (BT-7041) and the
// conversation with the agent (BT-7277), in one. It shows its end when something marked
// `data-end` comes there, and stays there while the reader does.

export const WorkLog = {
  mounted() {
    this.ends = this.marked()
    this.end()
    this.atEnd = true
    // Another width or height puts the end elsewhere.
    // A scroll event that comes between a new size and its observer says nothing about the
    // reader, who is where they were.
    const size = () => `${this.el.clientWidth} ${this.el.clientHeight}`
    this.el.addEventListener("scroll", () => size() === this.size && this.look())
    this.sizes = new ResizeObserver(() => {
      this.size = size()
      if (this.atEnd && this.el.clientHeight > 0) this.end()
    })
    this.sizes.observe(this.el)
  },
  destroyed() {
    this.sizes.disconnect()
  },
  beforeUpdate() {
    this.look()
  },
  // Not shown, it has no end.
  look() {
    const { scrollTop, scrollHeight, clientHeight } = this.el
    if (clientHeight > 0) this.atEnd = scrollHeight - scrollTop - clientHeight < 24
  },
  updated() {
    const ends = this.marked()
    if (this.atEnd || ends.some((id) => !this.ends.includes(id))) this.end()
    this.ends = ends
  },
  // What runs now can stand above what the agent does.
  marked() {
    return [...this.el.querySelectorAll(":scope > [data-end]")].map((element) => element.id)
  },
  end() {
    this.el.scrollTop = this.el.scrollHeight
    // One that is higher than the list is read from its first line.
    const last = this.el.lastElementChild
    const above = last && this.el.getBoundingClientRect().top - last.getBoundingClientRect().top
    if (last?.dataset.end != null && above > 0) this.el.scrollTop -= above + 8
  },
}
