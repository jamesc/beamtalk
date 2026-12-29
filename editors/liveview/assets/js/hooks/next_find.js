// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// NextFind — the keyboard in `/next`'s "Go to anything": ↑ and ↓ move through the
// results while the caret stays in the box, Enter opens the marked one. The
// search itself is the server's; without this hook Enter opens the first result.

import { focusPage } from "./next_page"

export const NextFind = {
  mounted() {
    this.input = this.el.querySelector("input")
    this.input.focus()
    this.onKey = (event) => {
      const hits = [...document.querySelectorAll("#find-hits .hit")]
      const at = hits.findIndex((hit) => hit.classList.contains("on"))
      if (event.key === "ArrowDown" || event.key === "ArrowUp") {
        event.preventDefault()
        if (hits.length === 0) return
        const next = (at + (event.key === "ArrowDown" ? 1 : hits.length - 1)) % hits.length
        hits[at]?.classList.remove("on")
        hits[next].classList.add("on")
        hits[next].scrollIntoView({ block: "nearest" })
      } else if (event.key === "Enter" && at > 0) {
        event.preventDefault()
        hits[at].click()
      }
    }
    this.input.addEventListener("keydown", this.onKey)
  },

  destroyed() {
    focusPage()
  },
}
