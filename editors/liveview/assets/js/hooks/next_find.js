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
    const marked = (hits) => hits.findIndex((hit) => hit.classList.contains("on"))
    const all = () => [...document.querySelectorAll("#find-hits .hit")]
    const mark = (hits, next) => {
      hits[marked(hits)]?.classList.remove("on")
      hits[next].classList.add("on")
    }
    // What is found in the text comes later, and the server knows of no mark but the first.
    this.next = 0
    this.input.addEventListener("input", () => (this.next = 0))
    this.observer = new MutationObserver(() => {
      const hits = all()
      if (this.next > 0 && hits[this.next] && marked(hits) !== this.next) mark(hits, this.next)
    })
    this.observer.observe(document.getElementById("find-hits"), {
      subtree: true,
      childList: true,
      attributeFilter: ["class"],
    })
    this.onKey = (event) => {
      const hits = all()
      const at = marked(hits)
      if (event.key === "ArrowDown" || event.key === "ArrowUp") {
        event.preventDefault()
        if (hits.length === 0) return
        this.next = (at + (event.key === "ArrowDown" ? 1 : hits.length - 1)) % hits.length
        mark(hits, this.next)
        hits[this.next].scrollIntoView({ block: "nearest" })
      } else if (event.key === "Enter" && at > 0) {
        event.preventDefault()
        hits[at].click()
      }
    }
    this.input.addEventListener("keydown", this.onKey)
  },

  destroyed() {
    this.observer.disconnect()
    focusPage()
  },
}
