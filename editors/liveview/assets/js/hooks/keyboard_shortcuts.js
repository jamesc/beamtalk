// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// KeyboardShortcuts — a LiveView hook that turns Cmd/Ctrl chords into actions,
// so the cockpit's editor and Workspace expose the same shortcuts the spike's
// React app bound by hand (⌘S compile, ⌘D do-it, ⌘P print-it, ⌘I inspect-it —
// see `spikes/cockpit-ux-spike/app.jsx`).
//
// The bindings are declared on the element as JSON, keyed by the lowercased key
// with a `mod+` prefix meaning "Cmd on macOS / Ctrl elsewhere". A key WITHOUT
// the prefix (e.g. "escape") matches the bare key with no Cmd/Ctrl/Alt held:
//
//   <form phx-hook="KeyboardShortcuts" id="..."
//         data-shortcuts='{"mod+s":"submit","escape":"tab_close_active"}'>
//
// Events another handler already claimed (`defaultPrevented`) are skipped, so
// e.g. Escape dismissing CodeMirror's autocomplete or the omni-search popover
// (both preventDefault) never ALSO fires a bare "escape" binding. LiveView's
// own `phx-window-keydown` dismissals never preventDefault, so bare-key chords
// additionally defer to any mounted `[phx-window-keydown][phx-key]` element
// claiming the same key (see `claimedByWindowKeydown`).
//
// Each value is the action fired when the chord matches; the chord's default
// browser action (e.g. the Save dialog for ⌘S) is prevented either way:
//
//   "submit" — request-submit the hook element's form (or its closest form).
//              This carries the form's field values through the normal
//              phx-submit, which a bare pushEvent could not. ⌘S = "Save Method"
//              uses this so the class/selector/source ride along.
//   "submit:<action>" — set the form's hidden `action` input to <action>, then
//              request-submit. This is how the Workspace dock's ⌘D/⌘P/⌘I
//              (do_it / print_it / inspect_it) ride the SAME eval form submit as
//              the buttons, carrying the entered code (or selection) along — a
//              bare pushEvent could not. The form must contain
//              `<input type="hidden" name="action">` for the value to ride.
//   any other string — pushed as a `phx-` server event name with an empty
//              payload (for parameterless actions a later pane wires up).
//
// Listening is scoped to the element by default (so panes can bind overlapping
// chords without colliding); add `data-scope="window"` to listen globally for
// an editor-wide chord like ⌘S.

function isMod(ev) {
  // Treat both Cmd (mac) and Ctrl (everywhere else) as the modifier. We don't
  // require *exactly* one so a user with Ctrl held on macOS still triggers it,
  // but we DO reject Alt/Shift so plain editing chords don't misfire.
  return (ev.metaKey || ev.ctrlKey) && !ev.altKey && !ev.shiftKey
}

function isPlain(ev) {
  // A bare-key chord like "escape": no Cmd/Ctrl/Alt held. Shift is allowed so
  // the binding still fires with a stray Shift down (none of the bare keys we
  // bind are shift-sensitive).
  return !ev.metaKey && !ev.ctrlKey && !ev.altKey
}

export function claimedByWindowKeydown(key) {
  // LiveView surfaces that dismiss on a bare key (the New Class modal, the
  // Senders/Implementors popover, the settings dropdown) mount an element with
  // `phx-window-keydown` + `phx-key` only while they are open. Their dismiss
  // can't be seen via `defaultPrevented` (LiveView never preventDefaults it),
  // and it can't be checked server-side either: LiveView's own window listener
  // registered before this hook's, so the dismiss event from the SAME
  // keystroke is processed first and has already cleared the "is it open"
  // assign by the time our event arrives. The DOM at keypress time is the
  // reliable signal — if any mounted element claims this key, the press means
  // "dismiss that surface", not the bare-key chord. A closed <details> stays
  // mounted and has nothing to dismiss.
  return Array.from(
    document.querySelectorAll("[phx-window-keydown][phx-key]")
  ).some(
    (el) =>
      !el.matches("details:not([open])") &&
      (el.getAttribute("phx-key") || "").toLowerCase() === key,
  )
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
    if (ev.defaultPrevented || !ev.key) return
    const key = ev.key.toLowerCase()
    const chord = isMod(ev) ? "mod+" + key : isPlain(ev) ? key : null
    if (!chord) return
    const action = this.bindings[chord]
    // The `data-scope="window"` hook fires on every keydown anywhere on the
    // page, so only pay for the DOM scan once a binding actually matches.
    if (!action) return
    if (chord === key && claimedByWindowKeydown(key)) return
    ev.preventDefault()

    if (typeof action !== "string") return
    if (action === "submit" || action.startsWith("submit:")) {
      const form =
        this.el.tagName === "FORM" ? this.el : this.el.closest("form")
      if (!form) return
      // "submit:<action>" sets a hidden `action` input so the chord rides the
      // same form submit as the matching button (the Workspace dock's
      // ⌘D/⌘P/⌘I → do_it/print_it/inspect_it). Plain "submit" leaves it alone.
      const colon = action.indexOf(":")
      if (colon !== -1) {
        const value = action.slice(colon + 1)
        const hidden = form.querySelector('input[name="action"]')
        if (hidden) hidden.value = value
      }
      form.requestSubmit()
      return
    }

    // Otherwise push the mapped server event. `this.el` is the hook element,
    // which the server uses as the default event target.
    this.pushEvent(action, {})
  },
}
