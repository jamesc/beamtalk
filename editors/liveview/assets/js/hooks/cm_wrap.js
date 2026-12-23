// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// Long lines in an editor wrap under their own indent, as the code shown in
// `/next` does (ADR 0169 Decision 7). `data-wrap="true"` on the editor's element
// turns it on.

import { RangeSetBuilder } from "@codemirror/state"
import { Decoration, EditorView, ViewPlugin } from "@codemirror/view"

function lineIndent(text) {
  return text.length - text.trimStart().length
}

function indents(view) {
  const builder = new RangeSetBuilder()
  for (const { from, to } of view.visibleRanges) {
    for (let at = from; at <= to; ) {
      const line = view.state.doc.lineAt(at)
      const style = `--i:${lineIndent(line.text)}`
      builder.add(line.from, line.from, Decoration.line({ attributes: { style } }))
      at = line.to + 1
    }
  }
  return builder.finish()
}

export function wrapUnderIndent() {
  return [
    EditorView.lineWrapping,
    ViewPlugin.fromClass(
      class {
        constructor(view) {
          this.decorations = indents(view)
        }

        update(update) {
          if (update.docChanged || update.viewportChanged) this.decorations = indents(update.view)
        }
      },
      { decorations: (plugin) => plugin.decorations },
    ),
  ]
}
