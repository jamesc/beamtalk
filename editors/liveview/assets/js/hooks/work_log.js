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
    this.el.addEventListener("scroll", () => this.look())
    // Another width or height puts the end elsewhere.
    this.sizes = new ResizeObserver(() => {
      this.size = this.sized()
      this.show()
    })
    this.sizes.observe(this.el)
  },
  destroyed() {
    this.sizes.disconnect()
  },
  beforeUpdate() {
    this.look()
  },
  sized() {
    return `${this.el.clientWidth} ${this.el.clientHeight}`
  },
  // Not shown, it has no end. Between a new size, as when it is unfolded, and its observer
  // the place says nothing about the reader, who is where they were.
  look() {
    const { scrollTop, scrollHeight, clientHeight } = this.el
    if (clientHeight > 0 && this.sized() === this.size)
      this.atEnd = scrollHeight - scrollTop - clientHeight < 24
  },
  updated() {
    this.show()
  },
  show() {
    // What comes while the list isn't shown is still new once it is.
    if (this.el.clientHeight === 0) return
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
