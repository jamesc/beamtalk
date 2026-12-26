// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

// The two colourers of Beamtalk code that cannot call the compiler's lexer, held
// to a fixture the lexer generates (ADR 0169 Decision 7;
// crates/beamtalk-core/tests/colour_fixture.rs):
//
// - the LiveView IDE's browser tokenizer, exactly;
// - the VS Code TextMate grammar, by the category this extension reduces its
//   scopes to. The grammar knows more than the lexer (which name is declared,
//   which word is a modifier), so only what both name is compared.
//
// They are tested here because this package runs the grammar in Node already.

import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { createRequire } from "node:module";
import { test } from "node:test";
import { tokenize } from "../../liveview/assets/js/hooks/bt_tokenize.js";
import { createTokenizer } from "../src/tokenize.js";

const require = createRequire(import.meta.url);
const read = (path) => readFileSync(new URL(path, import.meta.url), "utf8");
const { cases } = JSON.parse(
  read("../../../crates/beamtalk-core/tests/fixtures/colour_cases.json"),
);
const grammar = await createTokenizer({
  wasm: readFileSync(require.resolve("vscode-oniguruma/release/onig.wasm")),
  grammar: JSON.parse(read("../../vscode/syntaxes/beamtalk.tmLanguage.json")),
});

test("the fixture has cases", () => assert.ok(cases.length > 0));

for (const { source, spans } of cases) {
  test(`browser: ${JSON.stringify(source)}`, () => {
    const actual = [...tokenize(source)].map(({ from, to, cls }) => [cls, source.slice(from, to)]);
    assert.deepEqual(actual, spans);
  });
}

// Every character of a span of these classes has the category on the right.
const CATEGORY = {
  comment: ["comment", "heading"],
  string: ["string"],
  interp: ["keyword"],
  symbol: ["constant"],
  number: ["constant"],
  reserved: ["constant"],
  global: ["type"],
  assign: ["keyword"],
  return: ["keyword"],
  pipe: ["keyword"],
  directive: ["keyword"],
};

for (const { source, spans } of cases) {
  test(`grammar: ${JSON.stringify(source)}`, (t) => {
    // The tokenizer gives up on a line after `LIMITS.lineTimeLimitMs`, and the
    // first line also compiles the grammar: on a busy machine it ran out. The
    // limits have tests of their own (tokenize.test.js), so no time passes here.
    t.mock.method(Date, "now", () => 0);
    const categories = characterCategories(source);
    let at = 0;
    const wrong = [];
    for (const [cls, text] of spans) {
      const from = source.indexOf(text, at);
      at = from + text.length;
      if (!CATEGORY[cls]) continue;
      for (let i = from; i < at; i += 1) {
        if (source[i] === "\n" || CATEGORY[cls].includes(categories[i])) continue;
        // An escape inside a string has a colour of its own in the grammar.
        if (cls === "string" && categories[i] === "keyword") continue;
        wrong.push(`${JSON.stringify(text)} is ${cls} but ${categories[i]} at ${i - from}`);
        break;
      }
    }
    assert.deepEqual(wrong, []);
  });
}

function characterCategories(source) {
  const lines = source.split("\n");
  const out = new Array(source.length).fill(null);
  let start = 0;
  grammar.tokenizeLines(lines, true).forEach((tokens, i) => {
    for (const [from, to, category] of tokens) out.fill(category, start + from, start + to);
    start += lines[i].length + 1;
  });
  return out;
}
