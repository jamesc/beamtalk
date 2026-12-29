// Copyright 2026 James Casey
// SPDX-License-Identifier: Apache-2.0

// BT-7398: the package of `json@Parser` is highlighted as a namespace, both in
// an expression and in a type, including the type of a slot, whose rule matches
// the name and the type at once. The patterns come from the grammar itself and
// run through the real Oniguruma engine, as in `pipelineGrammar.test.ts`.

import { readFileSync } from "node:fs";
import * as path from "node:path";
import { beforeAll, describe, expect, it } from "vitest";
import * as oniguruma from "vscode-oniguruma";

const GRAMMAR_PATH = path.resolve(__dirname, "../../syntaxes/beamtalk.tmLanguage.json");

interface TmPattern {
  name?: string;
  match?: string;
  captures?: Record<string, { name: string }>;
}

function loadPatterns(): TmPattern[] {
  const grammar = JSON.parse(readFileSync(GRAMMAR_PATH, "utf8")) as {
    patterns: { include: string }[];
    repository: Record<string, { patterns: TmPattern[] }>;
  };
  // From the class definitions on, in the grammar's order.
  const names = grammar.patterns.map((p) => p.include.slice(1));
  return names
    .slice(names.indexOf("operators"))
    .flatMap((name) => grammar.repository[name].patterns)
    .filter((p) => p.match !== undefined);
}

describe("package qualifier TextMate grammar (BT-7398)", () => {
  let scanner: oniguruma.OnigScanner;
  let patterns: TmPattern[];

  beforeAll(async () => {
    const wasmPath = path.resolve(
      __dirname,
      "../../node_modules/vscode-oniguruma/release/onig.wasm"
    );
    await oniguruma.loadWASM(readFileSync(wasmPath).buffer);
    patterns = loadPatterns();
    scanner = new oniguruma.OnigScanner(patterns.map((p) => p.match as string));
  });

  /** Every scoped piece of `line`, as `[text, scope]`. */
  function scopes(line: string): [string, string][] {
    const found: [string, string][] = [];
    let from = 0;
    for (;;) {
      const result = scanner.findNextMatchSync(line, from);
      if (!result) {
        return found;
      }
      const pattern = patterns[result.index];
      result.captureIndices.forEach((range, i) => {
        const scope = i === 0 ? pattern.name : pattern.captures?.[i]?.name;
        if (scope && range.length > 0) {
          found.push([line.slice(range.start, range.end), scope]);
        }
      });
      from = Math.max(result.captureIndices[0].end, from + 1);
    }
  }

  const QUALIFIED = [
    ["json", "entity.name.namespace.beamtalk"],
    ["@", "punctuation.separator.namespace.beamtalk"],
    ["Parser", "entity.name.type.class.beamtalk"],
  ];

  for (const line of [
    "json@Parser new",
    "parse: p :: json@Parser -> Nil",
    "field: p :: json@Parser",
    "state: p :: json@Parser = nil",
    "p :: json@Parser -> p",
  ]) {
    it(`scopes the package in \`${line}\``, () => {
      const all = scopes(line);
      const start = all.findIndex(([text]) => text === "json");
      expect(all.slice(start, start + 3)).toEqual(QUALIFIED);
    });
  }

  it("leaves an unqualified type as it was", () => {
    expect(scopes("field: p :: Parser").at(-1)).toEqual([
      "Parser",
      "entity.name.type.class.beamtalk",
    ]);
  });
});
