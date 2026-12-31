// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// CmEditor — a CodeMirror 6 code editor LiveView hook (BT-2538), for a method that
// is edited and for the boxes that take code. CodeMirror owns the text, selection,
// history, scrolling and syntax highlighting. Highlighting comes from the shared
// regex highlighter (bt_highlight.js).
//
// LiveView form integration — CodeMirror is NOT a form control, so the posted
// value must still come from a real field. Expected DOM (rendered by the
// LiveView): a hidden <textarea> that stays the form field, plus an ignored host
// div that CodeMirror mounts into:
//
//   <div id="…" phx-hook="CmEditor"
//        data-placeholder="…">                  (optional)
//     <textarea name="source" phx-update="ignore" hidden>…server value…</textarea>
//     <div class="cm-host" id="…-cm" phx-update="ignore"></div>
//   </div>
//
// The hidden <textarea> keeps its `name` and is marked
// `phx-update="ignore"`, so it is the hook's to own: CodeMirror is the source of
// truth, and on every edit we mirror the doc into that textarea and dispatch
// `input` (driving phx-change where the form wants it). Marking it ignore is
// essential — otherwise an unrelated server re-render makes morphdom reset the
// textarea to the last server value, silently reverting the editor and sending a
// stale value on submit. `phx-update="ignore"` on the CodeMirror host likewise keeps
// morphdom off its DOM. Other content is loaded by re-keying the element, which
// mounts it again; only the Workspace panel's text is set by the server.
//
// ⌘S is NOT bound here: it is on the surrounding <form>'s KeyboardShortcuts hook, and
// a keydown inside the editor bubbles up to it.

import { closeCompletion } from "@codemirror/autocomplete"
import { EditorSelection, EditorState, Prec } from "@codemirror/state"
import {
  EditorView,
  keymap,
  drawSelection,
  highlightActiveLine,
  placeholder as placeholderExt,
} from "@codemirror/view"
import { defaultKeymap, history, historyKeymap, indentWithTab } from "@codemirror/commands"
import { indentUnit } from "@codemirror/language"
import { beamtalkHighlighting } from "./bt_highlight"
import { backendCompletion, completionQuery, takeCompletion } from "./cm_autocomplete"
import { backendHover, hoverQuery } from "./cm_hover"
import { backendLint, lintQuery, refreshLint } from "./cm_lint"
import { gotoDefinition, gotoQuery } from "./cm_goto"
import { wrapUnderIndent } from "./cm_wrap"
import { inputHistory } from "./input_history"
import { TEXT, openTab, readTab, writeTab } from "./tab_store"
import { focusPage } from "./next_page"

// Whether the cursor is in the row that position `edge` is in, as shown: a long
// line has several. Where one of them ends the next begins, and `assoc` says in
// which of the two the cursor is.
function inRow(view, { head, assoc }, edge) {
  const [one, other] = [view.coordsAtPos(head, assoc || 1), view.coordsAtPos(edge)]
  return !!one && !!other && Math.abs(one.top - other.top) < view.defaultLineHeight / 2
}

export const CmEditor = {
  mounted() {
    this.field = this.el.querySelector("textarea")
    // Mount into the dedicated host. NOT `[phx-update=ignore]` — the textarea
    // also carries that attribute (so morphdom can't revert it), and it comes
    // first in the DOM, so the attribute selector would mount CodeMirror into the
    // textarea. Fail loud rather than silently mounting into `this.el`: the
    // wrapper is NOT phx-update=ignore, so every server patch would overwrite the
    // editor — an intermittent corruption far harder to diagnose than this error.
    this.host = this.el.querySelector(".cm-host")
    if (!this.field || !this.host) {
      console.error("CmEditor: expected a <textarea> and a .cm-host inside", this.el)
      return
    }

    // Which editor asks (BT-4463): the server resolves "next" to the class and side of the
    // method that is edited. The boxes that take code have none.
    this.tabId = this.el.dataset.tabId || null
    // Completion from the running system (BT-2544).
    const autocomplete = this.el.dataset.autocomplete === "true"
    const placeholderText = this.el.dataset.placeholder || ""

    const extensions = [
      history(),
      drawSelection(),
      indentUnit.of("  "),
      EditorState.tabSize.of(2),
      // Tab indents; Enter stays a newline, unless the box runs what is written.
      keymap.of([...defaultKeymap, ...historyKeymap, indentWithTab]),
      beamtalkHighlighting(),
      highlightActiveLine(),
      EditorView.updateListener.of((u) => this.onUpdate(u)),
    ]
    if (this.el.dataset.wrap === "true") extensions.push(wrapUnderIndent())
    if (placeholderText) extensions.push(placeholderExt(placeholderText))
    if (this.el.dataset.label) {
      extensions.push(EditorView.contentAttributes.of({ "aria-label": this.el.dataset.label }))
    }
    // Where the text is a message to an object, what is asked about it is asked with
    // the object's name, or `self`, in front of its first line (data-receiver). What is asked
    // is about one line: `before` has the lines above it, and a completion, which
    // has none, is for the line of the cursor.
    const receiver = this.el.dataset.receiver
    const ask = (event, payload, reply) => {
      const { doc, selection } = this.view.state
      const first = "before" in payload || doc.lineAt(selection.main.head).number === 1
      const part = payload.before ? "before" : "code"
      const named = receiver && first ? { [part]: `${receiver} ${payload[part]}` } : {}
      this.pushEvent(event, { ...payload, ...named }, reply)
    }
    // The boxes of /next that run what is written: Enter and ⌘/Ctrl-Enter run, and
    // the default keymap makes a new line on Shift-Enter. Ahead of the completion
    // list's own Enter, which `takeCompletion` stands in for.
    if (this.el.dataset.run === "true") {
      // One press does one thing: a key held down neither runs what it has just
      // completed nor runs the text twice.
      let held = false
      this.host.addEventListener("keydown", (event) => (held = event.repeat), true)
      // The box of the Workspace says that Enter sent the text: an unfinished one
      // then gets a new line, there, and does not run (BT-7358).
      const byEnter = this.el.querySelector("input[name=enter]")
      const run = (view, enter = false) => {
        const form = this.el.closest("form")
        // Nor does a second press, before the server has cleared the text.
        if (!held && !form.classList.contains("phx-submit-loading")) {
          if (byEnter) byEnter.value = enter
          this.enteredAt = view.state.selection
          form.requestSubmit()
          if (byEnter) byEnter.value = ""
        }
        closeCompletion(view)
        return true
      }
      const enter = (view) => {
        // A touch keyboard has no Shift-Enter: there Enter is the new line.
        if (window.matchMedia("(pointer: coarse)").matches) return false
        return takeCompletion(view) || run(view, true)
      }
      extensions.push(
        Prec.highest(
          keymap.of([
            { key: "Enter", run: enter },
            { key: "Mod-Enter", run: (view) => run(view) },
            // Mod is Command on Apple devices, and the label says Control.
            { key: "Ctrl-Enter", run: (view) => run(view) },
          ]),
        ),
      )
    }
    // The Workspace panel, the one place the server sets the text of.
    if (this.el.id === "work-cm") {
      // What is not run yet is still there after the page is loaded again.
      openTab(this.el.dataset.owner)
      this.field.value = readTab(TEXT) || this.field.value
      // ↑ in the first row and ↓ in the last one walk through what was run. The
      // completion list has the arrows first, and elsewhere they move the cursor.
      this.past = inputHistory()
      const recall = (view, edge, text) => {
        const { main } = view.state.selection
        if (!main.empty || !inRow(view, main, edge)) return false
        const found = text()
        this.recalling = true
        if (found !== null) this.setText(found)
        this.recalling = false
        return found !== null
      }
      extensions.unshift(
        keymap.of([
          { key: "ArrowUp", run: (v) => recall(v, 0, () => this.past.prev(v.state.doc.toString())) },
          { key: "ArrowDown", run: (v) => recall(v, v.state.doc.length, this.past.next) },
        ]),
      )
      let sent = ""
      this.el.closest("form").addEventListener("submit", () => (sent = this.field.value))
      this.handleEvent("work_set", ({ text }) => {
        // Emptied: what was sent runs now.
        if (text === "") this.past.add(sent)
        this.setText(text)
        this.view.focus()
      })
      // What Enter sent is not finished. Text typed since then goes on after the
      // new line, which begins as far in as the line that it ends.
      this.handleEvent("work_newline", () => {
        const { state } = this.view
        const { from, to } = (this.enteredAt || state.selection).main
        const insert = "\n" + state.doc.lineAt(from).text.match(/^\s*/)[0]
        const changes = state.changes({ from, to, insert })
        this.view.dispatch({
          changes,
          selection: EditorSelection.create(
            // `map` would select the new line that a selected text was replaced with, and
            // the next key would delete it.
            state.selection.ranges.map((range) =>
              range.from === from && range.to === to
                ? EditorSelection.cursor(changes.mapPos(to, 1))
                : range.map(changes, 1),
            ),
            state.selection.mainIndex,
          ),
          scrollIntoView: true,
        })
        // LiveView took the focus away to send. Without it the browser still has the cursor
        // on the old line, and the next key would go there.
        this.view.focus()
      })
      // An example goes below what is written, once: a second click finds it there.
      this.handleEvent("work_add", ({ text }) => {
        const written = this.view.state.doc.toString()
        if (written.trim() === "") this.setText(text)
        else if (!`\n${written}`.endsWith(`\n${text}`)) {
          this.setText(written + (written.endsWith("\n") ? "" : "\n") + text)
        }
        this.view.focus()
      })
    }
    // A message picked from the list beside the box of an object.
    this.el.addEventListener("bt:write", ({ detail }) => {
      this.setText(detail.text, detail.at)
      this.view.focus()
    })
    // Backend-driven autocomplete (BT-2544): candidates come from the live image
    // via the `complete` LiveView event.
    if (autocomplete) extensions.push(backendCompletion(completionQuery(ask, this.tabId)))
    // Live-image hover (BT-2555): signature + doc-comment tooltips sourced from
    // the live session via the `hover` event, which runs no user code (`:read`).
    extensions.push(backendHover(hoverQuery(ask, this.tabId)))
    // Live parse-only diagnostics (BT-2556): error/warning squiggles sourced
    // from the live compiler via the `diagnostics` event. The source debounces (idle
    // delay) so typing never floods the workspace; the op runs no user code (`:read`,
    // parse-only). data-lint-mode (BT-2569) selects the grammar: a method that is
    // edited sets "method" (`=>` is not a valid top-level token); without it the
    // server takes "expression". A message without its receiver does not parse on its
    // own.
    if (!receiver) {
      const lintMode = this.el.dataset.lintMode || null
      extensions.push(backendLint(lintQuery(this.pushEvent.bind(this), lintMode, this.tabId)))
      this.handleEvent("lint_refresh", () => this.view && refreshLint(this.view))
    }
    // Ctrl/Cmd-click go-to-definition (BT-2666): modifier-click a class name or a
    // selector send to open its definition / implementor(s). The server resolves it
    // (the `goto_definition` event).
    extensions.push(gotoDefinition(gotoQuery(ask)))

    this.view = new EditorView({
      state: EditorState.create({
        doc: this.field.value,
        // Kept text is gone on with where it ends.
        selection: { anchor: this.past ? this.field.value.length : 0 },
        extensions,
      }),
      parent: this.host,
    })
    // Expose the view on the wrapper for debugging and the Playwright e2e suite
    // (which dispatches a doc-replace transaction to set editor contents
    // deterministically — there is no <textarea> value to fill any more).
    this.el.cmView = this.view
    // Opened by a click, to type in: unless something else is typed in already, such
    // as the filter that shows this editor again.
    if (this.el.dataset.focus === "true" && !document.activeElement?.closest("input, textarea, [contenteditable=true]")) {
      this.view.focus()
    }

    // LiveView sends a text once nothing was typed for a while (phx-debounce), and at once
    // on `blur`, which the hidden field never gets. What leads away takes the focus first,
    // except a step back or forward: it changes the address first.
    this.sendNow = () => this.field.dispatchEvent(new Event("blur"))
    this.host.addEventListener("focusout", this.sendNow)
    window.addEventListener("phx:navigate", this.sendNow)
  },

  destroyed() {
    if (this.sendNow) window.removeEventListener("phx:navigate", this.sendNow)
    if (this.view) this.view.destroy()
    if (this.el) delete this.el.cmView
    if (this.el?.dataset.focus === "true") focusPage()
  },

  onUpdate(update) {
    if (update.docChanged) this.syncField(update)
    if (this.enteredAt) this.enteredAt = this.enteredAt.map(update.changes)
  },

  setText(text, at = text.length) {
    this.view.dispatch({
      changes: { from: 0, to: this.view.state.doc.length, insert: text },
      selection: { anchor: at },
      scrollIntoView: true,
    })
  },

  // Mirror the editor doc into the form field and fire `input` so LiveView's
  // change tracking (phx-change / phx-debounce) and form submit see it.
  syncField(update) {
    this.field.value = update.state.doc.toString()
    if (this.past) {
      writeTab(TEXT, this.field.value)
      if (!this.recalling) this.past.leave()
    }
    this.field.dispatchEvent(new Event("input", { bubbles: true }))
  },
}
