// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// KeyboardShortcuts — a LiveView hook that turns Cmd/Ctrl chords into actions. They are
// declared on the element as JSON, keyed by the lowercased key after `mod+`, which means
// "Cmd on macOS / Ctrl elsewhere":
//
//   <form phx-hook="KeyboardShortcuts" id="..." data-shortcuts='{"mod+s":"submit"}'>
//
// An event that another handler already claimed (`defaultPrevented`) is skipped. Each value
// is the action fired when the chord matches; the chord's default browser action (e.g. the
// Save dialog for ⌘S) is prevented either way:
//
//   "submit" — request-submit the hook element's form (or its closest form), which carries
//              the form's field values, as a bare pushEvent could not.
//   any other string — pushed as a server event with an empty payload.
//
// Listening is scoped to the element by default ; add
// `data-scope="window"` to listen on the whole page.

function isMod(ev) {
  // Treat both Cmd (mac) and Ctrl (everywhere else) as the modifier. We don't
  // require *exactly* one so a user with Ctrl held on macOS still triggers it,
  // but we DO reject Alt/Shift so plain editing chords don't misfire.
  return (ev.metaKey || ev.ctrlKey) && !ev.altKey && !ev.shiftKey
}

export const KeyboardShortcuts = {
  mounted() {
    this.bindings = this.parseBindings()
    this.target = this.el.dataset.scope === "window" ? window : this.el
    this.onKeyDown = (ev) => this.handleKeyDown(ev)
    this.target.addEventListener("keydown", this.onKeyDown)
  },

  // Re-read bindings on patch so the server can re-key shortcuts live.
  updated() {
    this.bindings = this.parseBindings()
  },

  destroyed() {
    if (this.target && this.onKeyDown) {
      this.target.removeEventListener("keydown", this.onKeyDown)
    }
  },

  parseBindings() {
    const raw = this.el.dataset.shortcuts
    if (!raw) return {}
    try {
      const parsed = JSON.parse(raw)
      return parsed && typeof parsed === "object" ? parsed : {}
    } catch (_err) {
      // A malformed data-shortcuts must not break key handling for the page.
      return {}
    }
  },

  handleKeyDown(ev) {
    if (ev.defaultPrevented || !ev.key || !isMod(ev)) return
    const action = this.bindings["mod+" + ev.key.toLowerCase()]
    if (typeof action !== "string") return
    ev.preventDefault()

    if (action === "submit") this.el.closest("form")?.requestSubmit()
    else this.pushEvent(action, {})
  },
}
