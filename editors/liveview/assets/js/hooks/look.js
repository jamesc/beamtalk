// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// Look — the settings page's buttons for light or dark and for the size of the text
// (BT-7483). `data-look` and `data-size` on a button are what a click on it chooses:
//
//   <div phx-hook="Look" phx-update="ignore"><button data-look="dark">Dark</button>…</div>
//
// Kept in a cookie of this browser. `btLook` (root.html.heex) reads it before the page is
// drawn, and again here. The server knows nothing of it.

const YEAR = 60 * 60 * 24 * 365
const USUAL = { look: "system", size: "normal" }

export const Look = {
  mounted() {
    this.show(window.btLook())
    this.el.addEventListener("click", ({ target }) => {
      const button = target.closest("button")
      if (!button) return
      const name = button.dataset.look ? "look" : "size"
      const value = button.dataset[name]
      const age = value === USUAL[name] ? 0 : YEAR
      document.cookie = `bt_${name}=${value}; path=/; max-age=${age}; samesite=lax`
      this.show(window.btLook())
    })
  },

  show(now) {
    for (const button of this.el.querySelectorAll("button")) {
      const on = now.look === button.dataset.look || now.size === button.dataset.size
      button.classList.toggle("on", on)
      button.setAttribute("aria-pressed", String(on))
    }
  },
}
