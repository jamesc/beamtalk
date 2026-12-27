// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// WorkLog — a list that grows in `/next`'s panel: what was run (BT-7041), and the
// conversation with the agent (BT-7277). It shows its end when something marked
// `data-end` comes there, and stays there while the reader does.

export const WorkLog = {
  mounted() {
    this.last = this.el.lastElementChild?.id
    this.end()
  },
  beforeUpdate() {
    const { scrollTop, scrollHeight, clientHeight } = this.el
    this.atEnd = scrollHeight - scrollTop - clientHeight < 24
  },
  updated() {
    const last = this.el.lastElementChild?.id
    if (this.atEnd || (last !== this.last && this.el.lastElementChild?.dataset.end != null)) this.end()
    this.last = last
  },
  end() {
    this.el.scrollTop = this.el.scrollHeight
    // One that is higher than the list is read from its first line.
    const last = this.el.lastElementChild
    const above = last && this.el.getBoundingClientRect().top - last.getBoundingClientRect().top
    if (last?.dataset.end != null && above > 0) this.el.scrollTop -= above + 8
  },
}
