// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// Beamtalk syntax highlighting for CodeMirror 6 (BT-2538). A CodeMirror
// `ViewPlugin` that tokenizes the document with a regex grammar and paints the
// tokens as decorations using the `.tok-*` classes (assets/css/app.css). Those
// classes resolve the per-theme `--t-*` variables, so the TweaksPanel keeps
// working unchanged.
//
// The grammar (`RULES`/`RESERVED`) is in `bt_tokenize.js`, which `/next` shares
// for the code it shows. A fixture generated from the compiler's lexer checks it
// (ADR 0169 Decision 7).
//
// Beamtalk specifics vs classic Smalltalk:
//   - comments are // line and /// doc (NOT double-quoted; there are no block
//     comments, BT-5229)
//   - strings are "double quoted" with {interpolation}
//   - single quotes are reserved for #'quoted symbols'
//   - method bodies use  selector => body
//   - field access via self.field   - assignment :=   - early return ^
//   - async send suffix !   - symbols #name   - maps and lists
//
// This deliberately replaces an earlier TextMate-grammar-via-WASM approach: for
// the small snippets these editors hold, running oniguruma in WASM (~250 KB
// gzipped, more than CodeMirror itself, async first paint) was disproportionate.
// The regex tokenizer is synchronous, adds ~nothing to the bundle, and reuses
// rules we already maintain. If the editor ever needs real structural features
// (folding, smart indent, structural autocomplete), the CodeMirror-native answer
// is a Lezer grammar, not TextMate.
//
// The whole document is tokenized on each change (these are small buffers), so
// multi-line tokens (strings) match correctly in one pass.

import { RangeSetBuilder } from "@codemirror/state"
import { Decoration, ViewPlugin } from "@codemirror/view"
import { CLASSES, tokenize } from "./bt_tokenize"

const MARKS = {}
for (const cls of CLASSES) MARKS[cls] = Decoration.mark({ class: "tok-" + cls })

function computeDecorations(view) {
  const builder = new RangeSetBuilder()
  for (const t of tokenize(view.state.doc.toString())) {
    if (t.to > t.from && MARKS[t.cls]) builder.add(t.from, t.to, MARKS[t.cls])
  }
  return builder.finish()
}

// CodeMirror extension: Beamtalk highlighting via the shared regex grammar.
export function beamtalkHighlighting() {
  return ViewPlugin.fromClass(
    class {
      constructor(view) {
        this.decorations = computeDecorations(view)
      }

      update(update) {
        if (update.docChanged) this.decorations = computeDecorations(update.view)
      }
    },
    { decorations: (plugin) => plugin.decorations },
  )
}
