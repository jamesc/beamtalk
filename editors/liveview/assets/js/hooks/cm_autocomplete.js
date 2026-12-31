// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// Backend-driven autocomplete for the CodeMirror editors (BT-2544).
// Completion candidates come from the LIVE IMAGE, not a client-side guess: a
// CodeMirror `CompletionSource` round-trips the current line up to the caret to
// the LiveView (`complete` event), which dispatches the term-returning `complete`
// op on the attached workspace (receiver-aware, binding-aware — the same engine
// the CLI REPL uses, BT-783). The op runs no user code (pure reflection/index),
// so it is safe for the Observer role (`:read` capability).
//
// `cm_editor.js` passes a `requestCompletions` callback that resolves to the
// server-ranked candidates. We keep the server's order via a descending `boost` so CodeMirror does not re-sort
// alphabetically and lose the ranking.

import {
  acceptCompletion,
  autocompletion,
  completionKeymap,
  selectedCompletion,
} from "@codemirror/autocomplete"
import { keymap } from "@codemirror/view"
import { Prec } from "@codemirror/state"

// Identifier / selector characters of the token being completed. Beamtalk
// selectors are alnum + underscore (keyword `:` parts complete one part at a
// time, and the trailing `:` is part of the candidate the backend returns).
const TOKEN = /[A-Za-z0-9_]*/

// A command, such as `:test`, begins its line and is replaced with its colon.
const COMMAND = /^\s*:[\w-]*/

// Build the autocompletion extension(s). `requestCompletions(linePrefix)` must
// return a Promise of the candidates for the line up to the caret: strings, or
// `{label, detail}`.
//
// Returns an ARRAY: the completion config plus the completion keymap at HIGH
// precedence, so when the popup is open Enter/Tab accept the selection and ↑/↓
// move it — winning over the host editor's own Enter binding (a newline in the
// Workspace, a submit in the REPL). When no completion is active those bindings
// return false and fall through to the host keymap, so normal editing is
// unaffected. `override` REPLACES CodeMirror's default sources: the backend is
// the only source of truth, so there is no client-side word list to drift from
// the live image.
export function backendCompletion(requestCompletions) {
  const config = autocompletion({
    override: [
      async (context) => {
        // The backend infers receiver + prefix from the line up to the caret
        // (BT-783): `s` → bare prefix; `Integer ` → all of Integer's selectors;
        // `Integer fa` → selectors of Integer matching `fa`.
        const line = context.state.doc.lineAt(context.pos)
        const linePrefix = context.state.sliceDoc(line.from, context.pos)

        // The word under the caret tells CodeMirror which range to replace.
        const command = context.matchBefore(COMMAND)
        const word = command
          ? { from: command.to - command.text.trimStart().length, to: command.to }
          : context.matchBefore(TOKEN)
        const atTokenStart = word && word.from === word.to

        // Implicit (typing) activation: only fire when there is a token being
        // typed, or right after a receiver-trailing space (the "all selectors of
        // the receiver" case). An explicit invoke (Ctrl-Space) always fires.
        // So does the name of a package, which begins with a quote.
        if (
          !context.explicit &&
          atTokenStart &&
          !/\s$|\bPackage\s+\w+:\s*"$/.test(linePrefix)
        ) {
          return null
        }

        // Pass `context` so the query settles on abort (more typing supersedes
        // this query, or the editor is destroyed on LiveView disconnect) instead
        // of leaking a pending Promise when the server reply never arrives.
        const candidates = await requestCompletions(linePrefix, context)
        if (!candidates || candidates.length === 0) return null

        // Empty prefix (receiver-trailing space) inserts at the caret; otherwise
        // replace the token under the caret with the chosen candidate.
        const from = word ? word.from : context.pos

        return {
          from,
          options: candidates.map((candidate, i) => ({
            // A command comes with one line of help.
            ...(typeof candidate === "string" ? { label: candidate } : candidate),
            // Preserve the server's ranking: first candidate gets the highest
            // boost so CodeMirror keeps the backend order.
            boost: candidates.length - i,
          })),
        }
      },
    ],
  })

  return [config, Prec.high(keymap.of(completionKeymap))]
}

// For an editor where Enter runs the text: take the chosen candidate, and answer
// whether there was one to take. One that is already typed in full would change
// nothing, so it is not taken and the same Enter runs. So does an Enter pressed
// before the list has settled (it is new, or behind what was typed since): whoever
// types on without looking means the text as it stands.
export function takeCompletion(view) {
  const { state } = view
  const label = selectedCompletion(state)?.label
  const head = state.selection.main.head
  if (label && state.sliceDoc(Math.max(0, head - label.length), head) === label) return false
  return acceptCompletion(view)
}

// Wrap a hook's `pushEvent` into the `(linePrefix, context) => Promise<string[]>`
// contract the source expects. The LiveView `complete` handler replies
// `{completions: [...]}` on the same event (a `{:reply, …}` from `handle_event`),
// resolving the callback. A reply that arrives but carries no session / an
// unreachable workspace resolves to `[]` (the handler still replies `[]`).
//
// The reply callback only fires if a reply actually arrives — if the channel
// drops mid-flight it never does, which would leak a pending Promise per
// in-flight request. CodeMirror's `CompletionContext` fires an `abort` event
// when it abandons the query (the user types more, or the editor is destroyed —
// which is exactly what happens to the hook on a LiveView disconnect), so we
// settle to `[]` on abort and the Promise can't hang. `context.aborted` is a
// boolean getter, NOT a Promise, so we register the event listener rather than
// `.then()`-ing it.
//
// `tabId` (BT-7578) says which text it is, so that the server knows what `self` is there:
// the class of the method that is edited, or the object that a message goes to.
export function completionQuery(pushEvent, tabId = null) {
  return (linePrefix, context) =>
    new Promise((resolve) => {
      if (context) context.addEventListener("abort", () => resolve([]))
      pushEvent("complete", tabId ? { code: linePrefix, tab_id: tabId } : { code: linePrefix }, (reply) => {
        resolve((reply && reply.completions) || [])
      })
    })
}
