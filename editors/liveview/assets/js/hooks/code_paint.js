// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// Colours and copies the Beamtalk code shown in `/next` (ADR 0169 Decision 7).
//
// The server sends each line as real text in a `.ln` element, with real links.
// Colour is painted over that text with the CSS Custom Highlight API: named sets
// of ranges, styled by `::highlight(bt-<class>)` in next.css. Nothing is added to
// the page, so a LiveView patch cannot undo it and a link stays one element. A
// browser without the API shows the same code in one colour.

import { CLASSES, tokenize } from "./bt_tokenize"

// The Beamtalk of `root`: our blocks, and the examples in a text. Erlang (`.erl`) comes
// with its colours, and an example or a file in another language (`.other`) has none.
const BLOCKS = ".bt-code:not(.erl, .other), pre.doc-code:not(.other)"

function textNodes(el) {
  const walker = document.createTreeWalker(el, NodeFilter.SHOW_TEXT, {
    // A diff's mark (`.mk`) is not code.
    acceptNode: (node) =>
      node.parentElement.closest(".mk") ? NodeFilter.FILTER_REJECT : NodeFilter.FILTER_ACCEPT,
  })
  const nodes = []
  while (walker.nextNode()) nodes.push(walker.currentNode)
  return nodes
}

// The texts to tokenize in one block, each a list of lines. A diff holds two: the
// new code (kept and added lines) and the old (kept and removed ones), so a
// string that a removed line opens does not colour the lines after it.
export function sides(block) {
  const lines = [...block.querySelectorAll(".ln")]
  if (lines.length === 0) return [[block]]
  if (!block.classList.contains("diff")) return [lines]
  return [
    lines.filter((line) => line.dataset.side !== "remove"),
    lines.filter((line) => line.dataset.side !== "add"),
  ]
}

function paintLines(lines, add) {
  const pieces = []
  let source = ""
  for (const [n, line] of lines.entries()) {
    if (n > 0) source += "\n"
    for (const node of textNodes(line)) {
      pieces.push({ node, from: source.length, to: source.length + node.data.length })
      source += node.data
    }
  }
  let at = 0
  for (const token of tokenize(source)) {
    while (at < pieces.length && pieces[at].to <= token.from) at += 1
    // A token can run over several text nodes: a link, or a string over lines.
    for (let k = at; k < pieces.length && pieces[k].from < token.to; k += 1) {
      const { node, from, to } = pieces[k]
      add(token.cls, node, Math.max(token.from, from) - from, Math.min(token.to, to) - from)
    }
  }
}

// What is in closed steps is not on the page. WebKit moves a range there to the next text
// that is, so the first line of an answer took the colour of a class (BT-7482).
const CLOSED = "details:not([open]) > :not(summary)"

// Code in something closed is left out, so this has to run again when it opens.
export function paint(root) {
  if (!globalThis.CSS?.highlights || typeof Highlight === "undefined") return
  const sets = new Map(CLASSES.map((cls) => [cls, new Highlight()]))
  for (const block of root.querySelectorAll(BLOCKS)) {
    if (block.closest(CLOSED)) continue
    const [first, second] = sides(block)
    const add = (cls, node, from, to) => {
      if (to <= from || !sets.has(cls)) return
      const range = new StaticRange({
        startContainer: node,
        startOffset: from,
        endContainer: node,
        endOffset: to,
      })
      sets.get(cls).add(range)
    }
    paintLines(first, add)
    // Kept lines are in both; the second pass colours the removed ones only.
    if (second) {
      paintLines(second, (cls, node, from, to) => {
        if (node.parentElement.closest(".ln").dataset.side === "remove") add(cls, node, from, to)
      })
    }
  }
  for (const [cls, set] of sets) CSS.highlights.set("bt-" + cls, set)
}

// What the selection covers of a String that is shown with its lines
// (`next/workspace.ex`), as Beamtalk prints it, or null if it covers other text too.
// The arrow before the String does not count: a triple click selects it as well.
function copiedString(selection, range, inside) {
  const around = inside?.closest(".string-lines")
  const strings = around
    ? [around]
    : [...(inside?.querySelectorAll(".string-lines") ?? [])].filter((s) => range.intersectsNode(s))
  if (strings.length !== 1) return null

  const part = document.createRange()
  part.selectNodeContents(strings[0])
  if (range.compareBoundaryPoints(Range.START_TO_START, part) > 0)
    part.setStart(range.startContainer, range.startOffset)
  if (range.compareBoundaryPoints(Range.END_TO_END, part) < 0)
    part.setEnd(range.endContainer, range.endOffset)
  const text = part.toString()
  const letters = (s) => s.replace(/\s/g, "")
  const all = letters(selection.toString())
  if (all !== letters(text) && all !== "→" + letters(text)) return null
  return text.replaceAll("\n", "\\n")
}

// What a copy of the selection gives, or null for the browser's own. For code, that
// is the code it covers, line by line, as the file has it. The browser's
// own copy adds a line for every element and turns an empty line into two.
export function copied(selection) {
  if (!selection || selection.rangeCount === 0 || selection.isCollapsed) return null
  const range = selection.getRangeAt(0)
  const common = range.commonAncestorContainer
  const inside = common.nodeType === 1 ? common : common.parentElement
  const string = copiedString(selection, range, inside)
  if (string !== null) return string
  const block = inside?.closest(".bt-code")
  if (!block) return null

  const lines = []
  for (const line of block.querySelectorAll(".ln")) {
    if (!range.intersectsNode(line)) continue
    let text = ""
    for (const node of textNodes(line)) {
      if (!range.intersectsNode(node)) continue
      const from = node === range.startContainer ? range.startOffset : 0
      const to = node === range.endContainer ? range.endOffset : node.data.length
      text += node.data.slice(from, to)
    }
    lines.push(text)
  }
  return lines.join("\n")
}
