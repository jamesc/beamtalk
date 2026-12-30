// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// BranchLook — asks the server to look which Git branch is checked out when the person
// comes back to the page, and every few seconds while they are in another window with the
// page still in sight, as with a terminal beside it (BT-7484). Not while they are on the
// page: then nobody types in a terminal. After a while elsewhere it stops until they return.

const EVERY_MS = 3000
const AT_MOST = 200

export const BranchLook = {
  mounted() {
    this.stop = new AbortController()
    const { signal } = this.stop
    this.look = () => {
      if (!this.lost && document.visibilityState === "visible") this.pushEvent("look_at_branch", {})
    }
    this.back = () => {
      clearInterval(this.timer)
      this.look()
    }
    this.away = () => {
      clearInterval(this.timer)
      let left = AT_MOST
      this.timer = setInterval(() => {
        if (left-- > 0) this.look()
        else clearInterval(this.timer)
      }, EVERY_MS)
    }
    window.addEventListener("focus", this.back, { signal })
    window.addEventListener("blur", this.away, { signal })
    document.addEventListener("visibilitychange", this.look, { signal })
    if (!document.hasFocus()) this.away()
  },
  disconnected() {
    this.lost = true
  },
  reconnected() {
    this.lost = false
  },
  destroyed() {
    clearInterval(this.timer)
    this.stop.abort()
  },
}
