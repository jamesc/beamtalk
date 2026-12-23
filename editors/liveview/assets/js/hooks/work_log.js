// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// WorkLog — the list of what was run in `/next`'s Workspace panel (BT-7041):
// it shows its end when an entry is added.

export const WorkLog = {
  mounted() {
    this.last = null
    this.end()
  },
  updated() {
    this.end()
  },
  end() {
    const last = this.el.lastElementChild?.id
    if (last !== this.last) this.el.scrollTop = this.el.scrollHeight
    this.last = last
  },
}
