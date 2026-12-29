// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

import assert from "node:assert/strict";
import { readFileSync } from "node:fs";
import { createRequire } from "node:module";
import { test } from "node:test";
import { LIMITS } from "../src/protocol.js";
import { createTokenizer } from "../src/tokenize.js";

const require = createRequire(import.meta.url);
const tokenizer = await createTokenizer({
  wasm: readFileSync(require.resolve("vscode-oniguruma/release/onig.wasm")),
  grammar: JSON.parse(
    readFileSync(new URL("../../vscode/syntaxes/beamtalk.tmLanguage.json", import.meta.url))
  ),
});

/** Returns `[text, category]` pairs for one line. */
function categorised(line, continuous = true) {
  const [tokens] = tokenizer.tokenizeLines([line], continuous);
  return tokens.map(([start, end, category]) => [line.slice(start, end), category]);
}

test("comments, strings, symbols and numbers", () => {
  const pairs = categorised('x := #foo -> "hi" + 42 // note');
  assert.deepEqual(
    pairs.filter(([, c]) => c !== "keyword"),
    [
      ["#foo", "constant"],
      ['"hi"', "string"],
      ["42", "constant"],
      ["// note", "comment"],
    ]
  );
});

test("class definition names the class and superclass as types", () => {
  const pairs = categorised("Object subclass: Counter");
  assert.ok(pairs.some(([t, c]) => t === "Counter" && c === "type"), JSON.stringify(pairs));
  assert.ok(pairs.some(([t, c]) => t === "Object" && c === "type"), JSON.stringify(pairs));
});

for (const keyword of ["state:", "field:"]) {
  test(`${keyword} declarations are keywords, not selector keywords`, () => {
    const pairs = categorised(`  ${keyword} count :: Integer = 0`);
    assert.deepEqual(pairs[0], [keyword, "keyword"]);
    assert.ok(pairs.some(([t, c]) => t === "Integer" && c === "type"), JSON.stringify(pairs));
  });
}

// ADR 0153 removed class variables: `classState:` is no longer a declaration,
// so it must not be highlighted as one (BT-5732).
test("classState: is not a declaration keyword", () => {
  const pairs = categorised("  classState: count :: Integer = 0");
  assert.notDeepEqual(pairs[0], ["classState:", "keyword"], JSON.stringify(pairs));
});

test("late slot declarations", () => {
  const pairs = categorised("  late state: engine :: WorkflowEngine");
  assert.deepEqual(pairs.slice(0, 2), [
    ["late", "keyword"],
    ["state:", "keyword"],
  ]);
  assert.deepEqual(categorised("  late := 1")[0], [":=", "keyword"]);
});

test("internal slot declarations", () => {
  for (const modifiers of [["internal"], ["internal", "late"], ["late", "internal"]]) {
    const pairs = categorised(`  ${modifiers.join(" ")} state: engine :: WorkflowEngine`);
    assert.deepEqual(
      pairs.slice(0, modifiers.length + 1),
      [...modifiers, "state:"].map((word) => [word, "keyword"]),
    );
  }
});

test("class header modifiers and native: module", () => {
  const pairs = categorised("abstract sealed typed Value subclass: Uuid native: beamtalk_uuid");
  for (const word of ["abstract", "sealed", "typed", "subclass:", "native:"]) {
    assert.ok(pairs.some(([t, c]) => t.trim() === word && c === "keyword"), `${word}: ${JSON.stringify(pairs)}`);
  }
  assert.ok(pairs.some(([t, c]) => t === "Uuid" && c === "type"));
  assert.deepEqual(categorised("declare native: lists"), [
    ["declare", "keyword"],
    ["native:", "keyword"],
  ]);
});

test("method modifiers, with a unary method name", () => {
  const keywordMethod = categorised("  class internal sealed attachMany: xs => xs");
  for (const word of ["class", "internal", "sealed"]) {
    assert.ok(keywordMethod.some(([t, c]) => t.includes(word) && c === "keyword"), word);
  }
  assert.ok(keywordMethod.some(([t, c]) => t === "attachMany:" && c === "entity"));
  const unary = categorised("  class sealed empty -> Binary => Binary new");
  assert.ok(unary.some(([t, c]) => t === "empty" && c === "entity"), JSON.stringify(unary));
});

test("modifier words are not keywords mid-line or as assignment targets", () => {
  assert.deepEqual(categorised("  class := x"), [[":=", "keyword"]]);
  assert.ok(!categorised("  x class sealed").some(([, c]) => c === "keyword"));
});

test("type aliases and protocol definitions", () => {
  const alias = categorised("internal type RestartStrategy = #permanent | #transient");
  assert.deepEqual(alias.slice(0, 3).map(([t, c]) => [t.trim(), c]), [
    ["internal", "keyword"],
    ["type", "keyword"],
    ["RestartStrategy", "type"],
  ]);
  const protocol = categorised("Protocol define: Comparable");
  assert.ok(protocol.some(([t, c]) => t === "define:" && c === "keyword"), JSON.stringify(protocol));
});

test("```beamtalk fences in doc comments are highlighted as code", () => {
  const lines = [
    "  /// Example:",
    "  /// ```beamtalk",
    '  /// x := #foo -> "hi"   // => 2',
    "  /// ```",
    "  count => self.count",
  ];
  const tokens = tokenizer.tokenizeLines(lines, true);
  const at = (i) => tokens[i].map(([s, e, c]) => [lines[i].slice(s, e).trim(), c]);
  assert.deepEqual(at(1), [["/// ```beamtalk", "comment"]]);
  assert.deepEqual(at(2), [
    ["///", "comment"],
    [":=", "keyword"],
    ["#foo", "constant"],
    ["->", "keyword"],
    ['"hi"', "string"],
    ["// => 2", "comment"],
  ]);
  assert.deepEqual(at(3), [["/// ```", "comment"]]);
  assert.ok(at(4).some(([t, c]) => t === "self" && c === "constant"), "code after the fence");
});

test("an unclosed doc fence ends at the first non-/// line", () => {
  const lines = ["/// ```beamtalk", "/// x foo", "Object subclass: Foo"];
  const tokens = tokenizer.tokenizeLines(lines, true);
  const last = tokens[2].map(([s, e, c]) => [lines[2].slice(s, e), c]);
  assert.deepEqual(last[0], ["Object", "type"]);
});

test("prose in doc comments stays a comment", () => {
  assert.deepEqual(categorised("/// Answers `Result ok: nil` on success."), [
    ["/// Answers `Result ok: nil` on success.", "comment"],
  ]);
});

test("self and nil are constants", () => {
  const pairs = categorised("self foo ifNil: [nil]");
  assert.ok(pairs.some(([t, c]) => t === "self" && c === "constant"));
  assert.ok(pairs.some(([t, c]) => t === "nil" && c === "constant"));
});

test("continuous mode carries strings across lines", () => {
  const lines = ['"start', 'still string" x'];
  const [, second] = tokenizer.tokenizeLines(lines, true);
  assert.deepEqual(second[0], [0, 'still string"'.length, "string"]);
  const [, fresh] = tokenizer.tokenizeLines(lines, false);
  assert.notDeepEqual(fresh[0], second[0]);
});

test("offsets are UTF-16 indices", () => {
  const line = '"héllo 🎉" foo';
  const [tokens] = tokenizer.tokenizeLines([line], true);
  assert.equal(line.slice(tokens[0][0], tokens[0][1]), '"héllo 🎉"');
});

// --- bounds (BT-5194) -------------------------------------------------------

test("every line is tokenized under the per-line time limit", async (t) => {
  // vscode-textmate stops a line once `Date.now()` passes its time limit; a
  // clock that jumps a second per read makes every line run out at once.
  let clock = 0;
  t.mock.method(Date, "now", () => (clock += 1000));
  const unbounded = await tokenizerWithClock(() => 0);
  const [tokens] = unbounded.tokenizeLines(['x := "never coloured"'], true);
  assert.deepEqual(tokens, [], "a line out of time must not be tokenized to the end");
});

/** A tokenizer whose request-budget clock is `now`. */
function tokenizerWithClock(now) {
  return createTokenizer({
    wasm: readFileSync(require.resolve("vscode-oniguruma/release/onig.wasm")),
    grammar: JSON.parse(
      readFileSync(new URL("../../vscode/syntaxes/beamtalk.tmLanguage.json", import.meta.url))
    ),
    now,
  });
}

test("an over-long line gets no tokens", () => {
  const long = `"${"x".repeat(LIMITS.maxLineLength)}"`;
  assert.deepEqual(tokenizer.tokenizeLines([long, '"short"'], true), [[], [[0, 7, "string"]]]);
});

test("lines after the request budget runs out get no tokens", async () => {
  const lines = ["x := 1", "y := 2"];
  const inTime = await tokenizerWithClock(() => 0);
  const done = inTime.tokenizeBlocks([{ lines, continuous: true }]);
  assert.ok(done.blocks[0].every((t) => t.length > 0));
  assert.deepEqual(done.incomplete, []);

  // The first read sets the deadline; every later read is past it.
  let reads = 0;
  const late = await tokenizerWithClock(() => (reads++ === 0 ? 0 : LIMITS.requestBudgetMs + 1));
  assert.deepEqual(late.tokenizeBlocks([{ lines, continuous: true }]), {
    blocks: [[[], []]],
    incomplete: [0],
  });
});
