// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// The Beamtalk token grammar, for everything in the browser that colours code:
// the CodeMirror editors (`bt_highlight.js`) and the code shown in `/next`
// (`code_paint.js`). No CodeMirror import, so a page can use it on plain text
// and a test can run it in Node.
//
// The compiler's lexer is the authority on what a token is (ADR 0169 Decision 7).

// Reserved (pseudo-variable) identifiers — coloured `.tok-reserved`.
const RESERVED = new Set(["self", "super", "nil", "true", "false", "thisContext"])

// The ordered token grammar. Each rule's `^`-anchored regex is matched against
// the remaining source; the first hit wins. `_string`/`field`/`ident` get
// special post-classification in `tokenize` below.
const RULES = [
  { cls: "comment", re: /^\/\/[^\n]*/ }, // // line comment
  { cls: "_string", re: /^"(?:\\.|[^"\\])*"/ }, // "double quoted string"
  {
    cls: "symbol",
    re: /^#(?:'(?:''|[^'])*'|\{|\(|[A-Za-z_][\w]*[:]?|[-+*/~<>=&|@%,?!]+)/,
  }, // #sym #{ #(
  { cls: "field", re: /^\.[A-Za-z_]\w*/ }, // .field (after self/obj)
  { cls: "number", re: /^\d+r[0-9A-Za-z]+/ }, // radix
  { cls: "number", re: /^\d+(?:\.\d+)?(?:e-?\d+)?/ }, // int / float
  { cls: "arrow", re: /^=>/ }, // method body arrow
  { cls: "match", re: /^->/ }, // pattern / association arrow
  { cls: "assign", re: /^:=/ }, // assignment
  { cls: "return", re: /^\^/ }, // early return
  { cls: "keyword", re: /^[A-Za-z_]\w*:/ }, // keyword message part  foo:
  { cls: "ident", re: /^[A-Za-z_]\w*/ }, // identifier (resolved below)
  { cls: "send", re: /^!/ }, // async send suffix
  { cls: "cascade", re: /^;/ }, // cascade
  // pipeline `|>` (ADR 0145): one token, ahead of `binary`, which would
  // otherwise take `|` and `>` as binary characters and run them into a
  // following operator (`|>-`).
  { cls: "pipe", re: /^\|>/ },
  { cls: "binary", re: /^(?:=:=|=\/=|\/=|==|\*\*|\+\+|<=|>=|[-+*/<>=~&|@%?])+/ },
  { cls: "punct", re: /^[\[\]{}().|]/ },
  { cls: "ws", re: /^\s+/ },
  { cls: "other", re: /^./ },
]

// Sticky (`y`) variants of the rules so the tokenizer scans in true O(n):
// matching at an explicit `lastIndex` avoids the per-character `src.slice(i)`
// (O(n²)) a `^`-anchored `.match()` would force here. The leading `^` anchor is
// dropped — `y` already pins the match to `lastIndex`.
//
// These compiled regexes live at module scope and `tokenize` mutates their
// `lastIndex`, so a single `tokenize` call must run to completion before another
// starts. JS's single-threaded execution guarantees that (no two generators
// interleave mid-call), so this is safe — but it's why the regexes aren't shared
// across concurrent tokenizations.
const STICKY_RULES = RULES.map((rule) => ({
  cls: rule.cls,
  re: new RegExp(rule.re.source.replace(/^\^/, ""), "y"),
}))

export const CLASSES = [
  "comment",
  "string",
  "interp",
  "symbol",
  "number",
  "keyword",
  "reserved",
  "global",
  "var",
  "field",
  "binary",
  "assign",
  "return",
  "arrow",
  "match",
  "send",
  "cascade",
  "pipe",
  "punct",
]

// Split a "double-quoted string" token into `.tok-string` runs with `.tok-interp`
// spans lifted out for `{interpolation}`, as non-overlapping ranges.
function* stringRanges(start, text) {
  let i = 0
  let segStart = 0
  while (i < text.length) {
    if (text[i] === "{") {
      const end = text.indexOf("}", i)
      if (end > i) {
        if (i > segStart) yield { from: start + segStart, to: start + i, cls: "string" }
        yield { from: start + i, to: start + end + 1, cls: "interp" }
        i = end + 1
        segStart = i
        continue
      }
    }
    i += 1
  }
  if (segStart < text.length) {
    yield { from: start + segStart, to: start + text.length, cls: "string" }
  }
}

// Walk the source with the RULES, yielding {from, to, cls} ranges (identifiers
// resolve to reserved/global/var; `.field` splits into a punct dot + field name).
export function* tokenize(src) {
  let i = 0
  const n = src.length
  while (i < n) {
    let matched = false
    for (const rule of STICKY_RULES) {
      rule.re.lastIndex = i
      const m = rule.re.exec(src)
      if (!m) continue
      const text = m[0]
      const start = i
      i += text.length
      matched = true
      if (rule.cls === "ws" || rule.cls === "other") {
        // no decoration for whitespace / unclassified single chars
      } else if (rule.cls === "_string") {
        yield* stringRanges(start, text)
      } else if (rule.cls === "field") {
        yield { from: start, to: start + 1, cls: "punct" }
        yield { from: start + 1, to: i, cls: "field" }
      } else if (rule.cls === "ident") {
        const cls = RESERVED.has(text) ? "reserved" : /^[A-Z]/.test(text) ? "global" : "var"
        yield { from: start, to: i, cls }
      } else {
        yield { from: start, to: i, cls: rule.cls }
      }
      break
    }
    // Defensive guard against an infinite loop: advance past a char no rule
    // claimed. With the current rules this never actually fires — `ws` (`\s+`,
    // and `\s` includes the line terminators `.` skips in non-dotall mode) plus
    // `other` (`/^./`) together match every code unit — but it keeps the scan
    // safe if the rule set ever stops being total.
    if (!matched) i += 1
  }
}
