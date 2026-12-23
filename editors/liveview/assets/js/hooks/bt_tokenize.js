// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0
//
// The Beamtalk token grammar, for everything in the browser that colours code:
// the CodeMirror editors (`bt_highlight.js`) and the code shown in `/next`
// (`code_paint.js`). No CodeMirror import, so a page can use it on plain text
// and a test can run it in Node.
//
// The compiler's lexer is the authority on what a token is (ADR 0169 Decision 7):
// `editors/github-chrome/test/colours.test.js` holds `tokenize` to a fixture the
// lexer generates. Change the lexer's fixture first, then this.

const RESERVED = new Set(["self", "super", "nil", "true", "false"])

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
  "directive",
  "punct",
]

// Tried in order at the current place; the first that matches is the token.
// Sticky, so each match starts exactly there. Strings are not here: they hold
// code of their own (`string` below).
const RULES = [
  ["space", /\s+/y],
  ["comment", /\/\/[^\r\n]*/y],
  ["string", /\$(?:\\[^]|[\uD800-\uDBFF][\uDC00-\uDFFF]|[^])/y], // a character: $a
  ["symbol", /#'(?:''|[^'])*'/y],
  ["symbol", /#[A-Za-z_]\w*(?::(?!=)(?:[A-Za-z_]\w*:(?!=))*(?:[A-Za-z_]\w*)?)?/y],
  ["punct", /#[{([]/y],
  ["symbol", /#[-+*/<>=~%&?,\\]+/y],
  ["keyword", /[A-Za-z_]\w*:(?![:=])/y],
  ["name", /[A-Za-z_]\w*/y],
  ["match", /->/y],
  ["number", /-?\d+(?:r[0-9A-Za-z]+|(?:\.\d+)?(?:[eE][+-]?\d+)?)/y],
  ["assign", /:=/y],
  ["arrow", /=>/y],
  ["pipe", /\|>/y],
  ["return", /\^/y],
  ["cascade", /;/y],
  ["send", /!/y],
  ["directive", /(?<!\w)@(?:primitive|intrinsic|expect|unchecked)\b/y],
  ["punct", /(?<=\w)@/y], // the package of a class: json@Parser
  ["punct", /\.\.\.|::|[()[\]{}.|:#]|,(?![-+*/<>=~%&?,\\])/y],
  ["binary", /=:=|=\/=|<<|>>|[-+*/<>=~%&?,\\]+/y],
]

// How deep strings inside interpolations are followed; the text of one deeper
// down is coloured as a string only.
const MAX_DEPTH = 20

// The coloured parts of `src` as `{from, to, cls}`, in order, without overlap.
export function tokenize(src) {
  const out = []
  let at = 0
  while (at < src.length) at = code(src, at, out, 0)
  return out
}

// Colours code from `at` to the end or, inside an interpolation, to the `}` that
// closes it. Answers where it stopped.
function code(src, at, out, depth) {
  let open = 0
  while (at < src.length) {
    if (src[at] === '"') {
      const kept = out.length
      const end = string(src, at, out, depth)
      if (end !== null) {
        at = end
        continue
      }
      if (depth > 0) return src.length
      // Not closed: a string to the end of its line, as the lexer resumes there.
      out.length = kept
      const line = src.indexOf("\n", at)
      const stop = line === -1 ? src.length : line
      out.push({ from: at, to: stop, cls: "string" })
      at = stop
      continue
    }
    if (depth > 0 && open === 0 && src[at] === "}") return at
    const [cls, to] = token(src, at)
    if (cls === "punct") {
      if (src[to - 1] === "{") open += 1
      else if (src[at] === "}") open -= 1
    }
    if (cls !== null) out.push({ from: at, to, cls })
    at = to
  }
  return at
}

// The token at `at`: its class, or null for none, and its end.
function token(src, at) {
  for (const [rule, re] of RULES) {
    re.lastIndex = at
    if (!re.test(src)) continue
    const to = re.lastIndex
    if (rule === "space") return [null, to]
    return [rule === "name" ? nameClass(src, at, to) : rule, to]
  }
  return [null, at + 1]
}

function nameClass(src, from, to) {
  if (src[from - 1] === "." && src.slice(from - 3, from) !== "...") return "field"
  const name = src.slice(from, to)
  if (RESERVED.has(name)) return "reserved"
  return /^[A-Z]/.test(name) ? "global" : "var"
}

// Colours the string that opens at `at`, with the code in its interpolations.
// Answers its end, or null when nothing closes it.
function string(src, at, out, depth) {
  let from = at
  let i = at + 1
  while (i < src.length) {
    const c = src[i]
    if (c === "\\") {
      i += 2
    } else if (c === '"') {
      if (src[i + 1] !== '"') {
        out.push({ from, to: i + 1, cls: "string" })
        return i + 1
      }
      i += 2
    } else if (c === "{" && depth < MAX_DEPTH) {
      if (i > from) out.push({ from, to: i, cls: "string" })
      out.push({ from: i, to: i + 1, cls: "interp" })
      const close = code(src, i + 1, out, depth + 1)
      if (close >= src.length) return null
      out.push({ from: close, to: close + 1, cls: "interp" })
      from = i = close + 1
    } else {
      i += 1
    }
  }
  return null
}
