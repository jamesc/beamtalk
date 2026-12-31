// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// AgentWaits — while `/next` is in the background and the agent waits for an answer, the
// page's title says so first, where a narrow tab still shows it (BT-7346). The desktop app
// reads the title and puts a sign on the Dock or the taskbar (`desktop/src-tauri/src/waits.rs`,
// whose test compares the text). In a narrow window, where the Workspace is folded most of the
// time, it opens for each new question.

const WAITS = "● Waiting for you · "

export const AgentWaits = {
  mounted() {
    this.stop = new AbortController()
    const { signal } = this.stop
    // Without the server nobody knows whether it still waits.
    this.look = () =>
      this.show(!this.lost && this.el.dataset.waits === "true" && !document.hasFocus())
    window.addEventListener("focus", this.look, { signal })
    window.addEventListener("blur", this.look, { signal })
    this.look()
    this.open()
  },
  updated() {
    this.look()
    this.open()
  },
  disconnected() {
    this.lost = true
    this.look()
  },
  reconnected() {
    this.lost = false
    this.look()
  },
  destroyed() {
    this.stop.abort()
    this.show(false)
  },
  open() {
    const asks = this.el.dataset.asks.split(" ").filter(Boolean)
    if (asks.some((id) => !this.asked?.includes(id)) && window.btNarrow())
      this.pushEvent("work_show", {})
    this.asked = asks
  },
  show(waits) {
    // LiveView puts this in front of each title it sets later.
    const title = document.querySelector("title")
    if (waits) title.dataset.prefix = WAITS
    else delete title.dataset.prefix
    const plain = document.title.startsWith(WAITS)
      ? document.title.slice(WAITS.length)
      : document.title
    const now = waits ? WAITS + plain : plain
    if (now !== document.title) document.title = now
  },
}
