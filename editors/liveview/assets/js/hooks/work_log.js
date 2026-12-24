// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// WorkLog — the list of what was run in `/next`'s Workspace panel (BT-7041): it
// shows its end when a run starts, and stays there while the reader does.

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
    if (this.atEnd || (last === "entry-now" && last !== this.last)) this.end()
    this.last = last
  },
  end() {
    this.el.scrollTop = this.el.scrollHeight
  },
}
