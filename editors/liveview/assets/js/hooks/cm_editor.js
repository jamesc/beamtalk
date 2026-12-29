// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// CmEditor — a CodeMirror 6 code editor LiveView hook (BT-2538). Replaces the
// transparent-textarea-over-<pre> overlay (the old CodeEditor + SelectionTracker
// hooks): CodeMirror owns the text, selection, history, scrolling and syntax
// highlighting in one real editor, which fixes the caret/highlight drift of the
// overlay. Highlighting comes from the shared regex highlighter (bt_highlight.js).
//
// LiveView form integration — CodeMirror is NOT a form control, so the posted
// value must still come from a real field. Expected DOM (rendered by the
// LiveView): a hidden <textarea> that stays the form field, plus an ignored host
// div that CodeMirror mounts into:
//
//   <div id="…" phx-hook="CmEditor"
//        data-select-event="select_workspace"   (optional: report selection)
//        data-placeholder="…">                  (optional)
//     <textarea name="expr" phx-update="ignore" hidden>…server value…</textarea>
//     <div class="cm-host" id="…-cm" phx-update="ignore"></div>
//   </div>
//
// The hidden <textarea> keeps its `name` (expr / source) and is marked
// `phx-update="ignore"`, so it is the hook's to own: CodeMirror is the source of
// truth, and on every edit we mirror the doc into that textarea and dispatch
// `input` (driving phx-change where the form wants it). Marking it ignore is
// essential — otherwise an unrelated server re-render makes morphdom reset the
// textarea to the last server value, silently reverting the editor and sending a
// stale value on submit. The existing `eval` / `save_method` / `edit_source`
// handlers and the LiveView tests driving `render_submit(%{expr: …})` are
// unaffected (they read the form param / DOM value the hook keeps current).
// `phx-update="ignore"` on the CodeMirror host likewise keeps morphdom off its
// DOM. Server→editor pushes aren't needed: the server only ever echoes the
// submitted value (which the editor already holds), and surfaces that load
// distinct content (the method-editor tabs) by re-keying the element to remount.
//
// Keyboard chords (⌘D/⌘P/⌘I/⌘S) are intentionally NOT bound here: they live on
// the surrounding <form>'s KeyboardShortcuts hook and a keydown inside the editor
// bubbles up to it, so the same chords work whether or not focus is in the editor.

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
import { inlineResultsField, addInlineResult } from "./inline_results"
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

    this.selectEvent = this.el.dataset.selectEvent || null
    // Tab-id stamp (BT-2549): the method editor re-keys this element per active
    // tab, so `data-tab-id` captures the tab THIS editor instance edits. We send
    // it with every selection push; the server ignores any push whose stamp ≠ the
    // active tab, so a `select_source` the departing editor dispatched just before
    // `destroyed()` can't re-populate `:edit_selection` with stale coordinates
    // after a tab switch. Absent (Workspace editor) → null, which that handler
    // doesn't read.
    this.tabId = this.el.dataset.tabId || null
    this.lastSelection = null
    this.hadSelection = false
    // Opt-in to inline eval results (BT-2542). Only the Workspace editor sets
    // data-inline-results; the REPL input (BT-2543) shows results in its own
    // scrollback, and it diverges further (Enter submits, ↑/↓ recall history), so
    // it ships as a sibling hook (repl_input.js) rather than a flag here.
    this.inlineResults = this.el.dataset.inlineResults === "true"
    // Opt-in to backend-driven autocomplete (BT-2544). The Workspace editor sets
    // data-autocomplete; the method-editor tabs can adopt it by adding the same
    // attribute (the completion source is editor-agnostic — it round-trips the
    // current line to the live image). Never enabled for a read-only editor.
    const autocomplete = this.el.dataset.autocomplete === "true"
    const readOnly = this.field.readOnly || this.el.dataset.readonly === "true"
    const placeholderText = this.el.dataset.placeholder || ""

    const extensions = [
      history(),
      drawSelection(),
      indentUnit.of("  "),
      EditorState.tabSize.of(2),
      // ⌘D/⌘P/⌘I are NOT bound here: they're the Workspace's Do-it/Print-it/
      // Inspect-it chords, handled by the form's KeyboardShortcuts hook when the
      // keydown bubbles out of the editor. defaultKeymap has no Mod-d/p/i binding
      // (selectNextOccurrence lives in @codemirror/search, which we don't bundle),
      // so these chords pass straight through. Tab indents; Enter stays a newline.
      keymap.of([...defaultKeymap, ...historyKeymap, indentWithTab]),
      beamtalkHighlighting(),
      EditorView.editable.of(!readOnly),
      EditorState.readOnly.of(readOnly),
      EditorView.updateListener.of((u) => this.onUpdate(u)),
    ]
    // Active-line highlighting tracks the editing cursor, so it only makes sense
    // where there is one. A read-only pane (docs viewer, native viewer,
    // class-definition source) mounts with its cursor defaulted to line 1, which
    // would otherwise paint that line with a permanent, meaningless highlight.
    if (!readOnly) extensions.push(highlightActiveLine())
    if (this.el.dataset.wrap === "true") extensions.push(wrapUnderIndent())
    if (placeholderText) extensions.push(placeholderExt(placeholderText))
    if (this.el.dataset.label) {
      extensions.push(EditorView.contentAttributes.of({ "aria-label": this.el.dataset.label }))
    }
    if (this.inlineResults) extensions.push(inlineResultsField)
    // Where the text is a message to an object, what is asked about it is asked with
    // the object's name in front of its first line (data-receiver). What is asked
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
    // via the `complete` LiveView event. Read-only editors never complete.
    if (autocomplete && !readOnly) {
      extensions.push(backendCompletion(completionQuery(ask)))
    }
    // Live-image hover (BT-2555): signature + doc-comment tooltips sourced from
    // the live session via the `hover` event. Always enabled — even on a
    // read-only editor — because hover runs no user code (`:read` capability),
    // so an Observer hovers too, and the method-editor tabs get it for free.
    extensions.push(backendHover(hoverQuery(ask, this.tabId)))
    // Live parse-only diagnostics (BT-2556): error/warning squiggles sourced
    // from the live compiler via the `diagnostics` event. Only for editable
    // editors — a read-only buffer has nothing to fix, so squiggles would just
    // be noise. The source debounces (idle delay) so typing never floods the
    // workspace; the op runs no user code (`:read`, parse-only).
    // data-lint-mode (BT-2569) selects the parse grammar the backend analyses the
    // buffer under. The method-editor *method* tabs set "method" (the buffer is a
    // bare method body — `=>` is not a valid top-level token, so the default
    // script grammar false-positives); the Workspace editor + the :def tab leave
    // it unset → "expression" on the server. Re-read per mount, so a tab switch
    // (which re-keys this element) picks up the new tab's mode.
    // BT-2670: a native (.erl) buffer uses lint-mode "erlang" — the backend's
    // parse-only diagnostics analyse Beamtalk, not Erlang, so live-linting an
    // Erlang buffer would just emit false squiggles. Skip the backend lint there;
    // the authoritative diagnostics come from the `Compile & Reload` (save) round
    // trip, which runs the real `erlc` and surfaces structured errors inline.
    // A message without its receiver does not parse on its own either.
    if (!readOnly && !receiver && this.el.dataset.lintMode !== "erlang") {
      const lintMode = this.el.dataset.lintMode || null
      extensions.push(backendLint(lintQuery(this.pushEvent.bind(this), lintMode, this.tabId)))
      this.handleEvent("lint_refresh", () => this.view && refreshLint(this.view))
    }
    // Ctrl/Cmd-click go-to-definition (BT-2666): modifier-click a class name or a
    // selector send to open its definition / implementor(s). Skipped for native
    // (.erl) buffers — the server resolves against the Beamtalk live image, so a
    // class/selector lookup there would just no-op — and for read-only panes
    // (docs / native viewers), keeping those panes unaffected per the AC. The
    // resolution is server-side (the `goto_definition` event), so it works the
    // same in the Workspace editor and the method-editor tabs.
    if (!readOnly && this.el.dataset.lintMode !== "erlang") {
      extensions.push(gotoDefinition(gotoQuery(ask)))
    }
    // Backend autocomplete is likewise Beamtalk-aware, so it is skipped above for
    // native buffers via the `autocomplete && !readOnly` gate only when the host
    // sets it; native editors do not request completion.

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

    // Print it inserts the result inline (BT-2542): the server pushes the
    // rendered result here after eval; we drop it as a collapsible block widget
    // after the evaluated region. Only registered for the Workspace editor.
    if (this.inlineResults) {
      this.handleEvent("ws_insert_result", (payload) => this.insertInlineResult(payload))
    }
  },

  destroyed() {
    if (this.view) this.view.destroy()
    if (this.el) delete this.el.cmView
    if (this.el?.dataset.focus === "true") focusPage()
  },

  onUpdate(update) {
    if (update.docChanged) this.syncField(update)
    if (this.enteredAt) this.enteredAt = this.enteredAt.map(update.changes)
    if (this.selectEvent && (update.selectionSet || update.docChanged)) {
      this.reportSelection(update)
    }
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

  // Anchor a `→ result` block widget after the evaluated region: the end of the
  // selection if one is active (we evaluated the selection), else the end of the
  // buffer (we evaluated the whole buffer). Anchoring at the END of that line's
  // doc position lets the block widget render on the line(s) below it. No doc
  // edit happens, so the eval path (which reads the mirrored textarea text) never
  // sees the result and "evaluate buffer" stays pure code.
  insertInlineResult(payload) {
    if (!this.view || !payload || typeof payload.text !== "string") return
    // push_event is page-wide; honour the server's element-id target so only the
    // intended editor inserts even if a second editor also registered the handler.
    if (payload.target && payload.target !== this.el.id) return
    const state = this.view.state
    const main = state.selection.main
    // Prefer the server-echoed anchor (the evaluated selection's end at submit
    // time) so a cursor move during the eval round-trip can't misplace the
    // result; fall back to the live selection/buffer end. Clamp in case the doc
    // shrank while waiting.
    const fallback = main.empty ? state.doc.length : main.to
    const raw = payload.anchor != null ? payload.anchor : fallback
    const anchor = Math.min(Math.max(raw, 0), state.doc.length)
    const pos = state.doc.lineAt(anchor).to
    // Scroll to the widget position (not the cursor): this is a pure-effect
    // transaction with no selection move, so `scrollIntoView: true` would target
    // the unchanged cursor and leave a result below the fold unrevealed.
    this.view.dispatch({
      effects: [addInlineResult.of({ pos, text: payload.text }), EditorView.scrollIntoView(pos)],
    })
  },

  reportSelection(update) {
    const range = update.state.selection.main
    // Skip cursor-only moves (range.empty): they'd push text:"" to the server on
    // every keystroke — a no-op re-render (only the "evaluates buffer/selection"
    // label). Still send ONE empty report when collapsing a prior non-empty
    // selection, so `ws_selection` is cleared and eval falls back to the buffer.
    if (range.empty && !this.hadSelection) return
    this.hadSelection = !range.empty
    const text = update.state.sliceDoc(range.from, range.to)
    const key = range.from + ":" + range.to + ":" + text
    if (key === this.lastSelection) return
    this.lastSelection = key
    this.pushEvent(this.selectEvent, {
      text,
      start: range.from,
      end: range.to,
      tab_id: this.tabId,
    })
  },
}
