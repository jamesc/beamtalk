# Docs accuracy audit 2: `docs/learning/` prose (BT-6324)

Audit of the prose (not the runnable code blocks) of the learning guide.

**What was read.** Every line of the 28 files in `docs/learning/`
(`README.md` and chapters `01` to `27`), including the exercise hints and the
`btskip`-marked blocks, plus the fixtures `fixtures/counter.bt` and
`fixtures/stack.bt`. Each factual claim was checked against `stdlib/src/*.bt`,
`crates/` (parser, lexer, CLI), `runtime/`, `docs/beamtalk-language-features.md`,
or by running it in `beamtalk repl --ephemeral` / `beamtalk check` (binary
`0.9.0-edge+f5bae88`, five commits behind the audited `main`, `d0b5948`).
Chapter 25 was checked against the `jamesc/beamtalk-http` package source
(`src/httpclient.bt`, `src/httpresponse.bt`, default branch, shallow clone).
All relative links and `#anchors` were resolved by a script.

**What was not read or not verified.**

- The unmarked ` ```beamtalk ` blocks were not re-run by hand: `just test-learn`
  runs them in CI.
- Exercise hints in ` ```text ` blocks were read and spot-checked, not all run.
- The `btskip` blocks of chapter 22 (`Node current actors`, `Workspace load:`,
  `Workspace test`, `Workspace bind:as:`) were checked only against the selectors
  in `stdlib/src/{node,workspace}.bt`, not run.
- The Erlang snippet in chapter 16 § 3 was checked against the exports of
  `beamtalk_native_api`, not run.
- The other fixtures in `docs/learning/fixtures/` were not read.
- External links (`https://...`) were not fetched.

**Line numbers** are those of `origin/main` at `d0b5948`, before this PR.

**Result:** 30 WRONG, 8 STALE, 5 CONTRADICTION, 0 LINK (43 findings). All 43
are fixed in this PR. One product bug is listed at the end.

## Findings

### README.md

1. **STALE** — `README.md:6-8`
   - Claim: "A few chapters (22, 25, and 27) are documentation-only and not executable."
   - Evidence: `just test-learn` runs 7 of the 11 blocks of chapter 22 and the
     one block of chapter 27; only chapter 25 has every block marked `btskip`
     (`scripts/ci/doc-skip-budget.txt`).
   - Replacement: "Chapter 25 is not executable: its examples need the separate
     `beamtalk-http` package. A few blocks in other chapters are marked as
     illustrative and are not run."
2. **STALE** — `README.md:120`
   - Claim: class chapters are "10–14, 16, 18, 24".
   - Evidence: chapter 17 is written as BUnit `TestCase` classes too.
   - Replacement: "(chapters 10–14, 16–18, 24)".

### 01-getting-started.md

3. **WRONG** — `01-getting-started.md:18-22`
   - Claim: the REPL prompt is `bt>`.
   - Evidence: `PROMPT` is `"> "` (`crates/beamtalk-cli/src/commands/repl/mod.rs:844`);
     the REPL prints `> `.
   - Replacement: show the prompt as `>`.
4. **CONTRADICTION** — `01-getting-started.md:44-48` (against chapter 22)
   - Claim: "`Transcript show:` prints a string to the console … in scripts
     you'll use Transcript".
   - Evidence: `stdlib/src/transcript.bt` and chapter 22: Transcript is the
     REPL's shared log; elsewhere `show:` is a Logger `notice` event, and
     programs should use `Console` or `Logger`.
   - Replacement: "`Transcript show:` writes a string to the REPL's shared log,
     the Transcript. … Outside the REPL `Transcript show:` becomes a Logger
     event; a program that prints uses `Console printLine:` (chapter 22 has the
     details)".

### 03-variables.md

5. **WRONG** — `03-variables.md:102`
   - Claim: `self.x := 42` is "valid for `Actor subclass:` and `Object subclass:`".
   - Evidence: an `Object subclass:` with `state:` fails to compile ("cannot
     have instance data declarations"); `docs/beamtalk-language-features.md`
     § Object's Three Roles.
   - Replacement: "valid for `Actor subclass:`, but rejected at compile time for
     `Value subclass:` … An `Object subclass:` cannot declare slots at all".
6. **WRONG** — `03-variables.md:110`
   - Claim: constant symbols are `#lowerCamelCase` or `#UPPER_SNAKE` "(both seen in stdlib)".
   - Evidence: no `#UPPER_SNAKE` symbol occurs in `stdlib/src/*.bt`; the second
     style there is `#snake_case` (error kinds such as `#does_not_understand`).
   - Replacement: "`#lowerCamelCase` (`#oneForOne`) or `#snake_case` (error
     kinds such as `#does_not_understand`); both are seen in stdlib".

### 04-messages.md

7. **WRONG** — `04-messages.md:47`, `:76`
   - Claim: `=` is a binary message, in the equality precedence row.
   - Evidence: `3 = 3` is a parse error in the REPL ("'=' is not an operator in
     Beamtalk; use '=:=' …"); `=` is not in `binary_binding_power`
     (`crates/beamtalk-core/src/source_analysis/parser/mod.rs`).
   - Replacement: list `=:=` instead of `=`; equality row `== =:= /= =/=`, plus
     "There is no `=` operator: the parser rejects it and suggests `=:=` or `==`."

### 05-arithmetic-and-comparison.md

8. **WRONG** — `05-arithmetic-and-comparison.md:78`, `:110`
   - Claim: "`=` alias for `=:=` (legacy; lint warns on `x = true` / `x = false`)".
   - Evidence: as finding 7; `=` does not parse.
   - Replacement: "There is no `=` operator: the parser rejects it and suggests
     `=:=` or `==`"; equality row `== =:= /= =/=`.
9. **WRONG** — `05-arithmetic-and-comparison.md:128-133`
   - Claim: "Object identity (same object in memory): `x == x`".
   - Evidence: the same page defines `==` as loose equality with Integer/Float
     coercion; there is no identity operator, and the language reference calls
     `=:=` the identity test (`beamtalk-language-features.md` § Union Types).
   - Replacement: "There is no separate identity operator. BEAM values have no
     address to compare, so strict equality `=:=` is the closest thing:" with
     the example `x =:= x // => true`.

### 06-strings.md

10. **WRONG** — `06-strings.md:25`
    - Claim: an interpolated expression is converted "via `printString`".
    - Evidence: `"x: {#foo}"` answers `"x: foo"` and `"Hello, {name}!"` inserts
      the String without quotes; `printString` would give `#foo` / `"Alice"`.
    - Replacement: "converted to a string via `displayString` (a String is
      inserted as-is, without quotes; `#foo` is inserted as `foo`)".
11. **WRONG** — `06-strings.md:85-89`
    - Claim: "Repeat a string using `*`: `"ab" * 3`".
    - Evidence: `"ab" * 3` raises "String does not understand '*'"; the method
      is `String>>repeat:` (`stdlib/src/string.bt:364`).
    - Replacement: "Repeat a string with `repeat:` (there is no `*` on String)",
      with a runnable `"ab" repeat: 3 // => "ababab"`.
12. **WRONG** — `06-strings.md:174`
    - Claim: "There is no multi-line string literal syntax."
    - Evidence: a string literal may span lines (`beamtalk-language-features.md`
      § Source text and literal limits); in the REPL `s := "line 1⏎line 2"` gives
      a 13-character string containing a newline.
    - Replacement: "A string literal may span lines: a line break inside the
      quotes is part of the string. You can also build the text with `++` and
      `"\n"` …".
13. **CONTRADICTION** — `06-strings.md:184-186` (against line 48)
    - Claim: the escape table is `\n \r \t \\ \" \0`, "any other `\x` is a
      compile error".
    - Evidence: line 48 of the same page uses `\{`; the lexer's table also has
      `\{` and `\}` (`escaped_char`, `crates/beamtalk-core/src/source_analysis/lexer.rs`).
    - Replacement: add "and `\{` / `\}` (literal braces, see interpolation above)".

### 07-blocks.md

14. **WRONG** — `07-blocks.md:62-63`, `:72`
    - Claim: outer variables "are captured by reference"; "The block sees the
      current value of captured variables".
    - Evidence: `factor := 2. mul := [:n | n * factor]. factor := 3. mul value: 5`
      answers `10`; a block "captures the values of the locals it reads when it
      is created" (`beamtalk-language-features.md` § non-local return in stored closures).
    - Replacement: "A block captures the values that outer variables have when
      the block is created." / "Reassigning a captured variable afterwards does
      not change the block: it keeps the value from when it was made." The
      example now reassigns `factor` and shows the unchanged result.

### 08-control-flow.md

15. **WRONG** — `08-control-flow.md:112`
    - Claim: "`to:collect:` — build an array from a range".
    - Evidence: `1 to: 3 collect: [...]` raises "Integer does not understand
      'to:collect:'"; the example sends `collect:` to an `Interval` and answers a
      List `#(...)`.
    - Replacement: "`collect:` on a range (`1 to: 5` answers an `Interval`)
      builds a List:".

### 09-collections.md

16. **STALE** — `09-collections.md:52-54`
    - Claim: "Methods like `add:`, `sort`, and `reversed` are available on `List`".
    - Evidence: `#[3, 1] sort` and `#[3, 1] reversed` answer Arrays; only `add:`
      is missing on Array ("Array does not understand 'add:'").
    - Replacement: "Array is immutable and fixed-size, so it has no `add:`
      (`sort` and `reversed` answer a new Array). To grow a sequence, use a
      `List` (`#(...)`)."
17. **WRONG** — `09-collections.md:232-233`
    - Claim: ranges "can also be collected into arrays".
    - Evidence: `(1 to: 3) collect: [:n | n]` answers `#(1, 2, 3)`, a List (the
      example's own expected values are List literals).
    - Replacement: "collected into Lists".
18. **WRONG** — `09-collections.md:251`, `:254`
    - Claim: summary `Bag withAll: #[...]`, `Set withAll: #[...]`.
    - Evidence: `Bag withAll: #[1, 1]` warns "Argument 1 of 'withAll:' on Bag
      expects List(E), got Array" (a failure under `--warnings-as-errors`); the
      page's own examples pass Lists.
    - Replacement: `Bag withAll: #(...)`, `Set withAll: #(...)`.

### 10-value-classes.md

19. **WRONG** — `10-value-classes.md:11-13`
    - Claim: "Use `Object subclass:` when you want the same immutable style with
      snapshot semantics but … runtime rather than compile-time enforcement."
    - Evidence: as finding 5; `Object subclass:` cannot declare `field:` or `state:`.
    - Replacement: "An `Object subclass:` cannot hold data at all (a `field:` or
      `state:` declaration is a compile error), so a data record is always a
      `Value subclass:`."

### 11-actors.md

20. **WRONG** — `11-actors.md:129-131`, `:155-156`
    - Claim: `initialize` runs automatically after spawn only in the REPL; "In
      compiled code (including BUnit tests), call it explicitly", "see the Stack
      example in chapter 13".
    - Evidence: chapter 13's `StackTest` `setUp` only sends `Stack spawn`, and
      `testNewStackIsEmpty` passes in `just test-learn` because `initialize` set
      `items` to `#()`; in the REPL `Stack spawn` then `size` answers `0`.
    - Replacement: "It runs automatically after `spawn` / `spawnWith:`, in the
      REPL and in compiled code (including BUnit tests) alike." / "BUnit tests
      rely on the same automatic call (see the Stack example in chapter 13,
      whose `setUp` only spawns)."
21. **WRONG** — `11-actors.md:193`
    - Claim: a two-actor deadlock "is detected as a `#timeout` error after 5 seconds".
    - Evidence: a cycle of synchronous calls raises `deadlock_detected` at once
      (`beamtalk_actor_send.erl`, "Sync send would deadlock"); `#timeout` after
      5000ms is for a call that is simply not answered
      (`beamtalk-language-features.md` § Deadlock Prevention).
    - Replacement: "Beamtalk detects such a cycle of synchronous calls at once
      and raises `#deadlock_detected`. A call that is simply not answered raises
      `#timeout` after the default 5000ms."

### 12-error-handling.md

22. **STALE** — `12-error-handling.md:52-60`, `:302`
    - Claim: `Error` has two subclasses, `RuntimeError` and `TypeError`;
      `RuntimeError` covers "only runtime dispatch errors".
    - Evidence: `stdlib/src` also has `InstantiationError`, `BEAMError`,
      `ExitError`, `ThrowError`; `runtime_error.bt` lists `immutable_value`,
      `index_out_of_bounds`, `class_not_found`; `[1/0] on: Error do: [:e | e class]`
      answers `TypeError`.
    - Replacement: tree with `RuntimeError`, `TypeError` (incl. bad arithmetic),
      `InstantiationError`, `BEAMError` (`ExitError`, `ThrowError`); "only runtime
      dispatch and mutation errors"; summary line lists all four.
23. **WRONG** — `12-error-handling.md:127`
    - Claim: `[file := File open: path] ensure: [file close]`.
    - Evidence: `File` has no one-argument `open:` (only `open:do:`,
      `open:mode:`, `open:mode:do:`, `stdlib/src/file.bt`).
    - Replacement: `handle := (File open: path mode: #read) unwrap` then
      `[handle readAll] ensure: [handle close]`.

### 13-testing.md

24. **WRONG** — `13-testing.md:43`, `:49`, `:81-82`
    - Claim: `assert:` checks the value is "truthy", `deny:` "falsy".
    - Evidence: `assert: condition :: Boolean` / `deny: condition :: Boolean`
      (`stdlib/src/test_case.bt`); there is no truthiness.
    - Replacement: "passes if the Boolean is true (there is no truthiness)" /
      "passes if the Boolean is false"; table rows "Is `true`" / "Is `false`".
25. **WRONG** — `13-testing.md:224-237`
    - Claim: `///` doc tests are "run automatically by the doc test runner";
      example `Object subclass: Greeter` … `g := Greeter new` …
      `// => Hello, Alice!`.
    - Evidence: the runner is `beamtalk test-docs --doc-comments`; `// =>` is the
      REPL display form, so a String is `"Hello, Alice!"`; an `Object subclass:`
      is not instantiable with `new` (language reference § Key differences).
    - Replacement: "`beamtalk test-docs --doc-comments` extracts and runs them",
      "each written in the REPL's display form (a String shows with its
      quotes)"; `Value subclass: Greeter`; `// => "Hello, Alice!"`.

### 15-type-annotations.md

26. **CONTRADICTION** — `15-type-annotations.md:6-8`, `:22-24`, `:101-103`, `:166-167`, `:177-182`, `:213-214`, `:248-249`, `:259-262` (against chapter 27)
    - Claim: "type checking is not yet enforced at compile time"; annotations
      "serve as documentation and will drive future tooling"; "Type checking is
      planned for a future release"; `typed` only "store[s] type metadata".
    - Evidence: chapter 27 and `beamtalk-language-features.md` § Typed Class
      Diagnostics: the checker reports mismatches as warnings and `typed` adds
      missing-annotation and Dynamic-inference warnings. `beamtalk check` on an
      untyped class with `foo: x :: Integer` and `self foo: "a"` warns
      "Argument 1 of 'foo:' on Untyped expects Integer, got String".
    - Replacement: "The compiler type-checks annotations and reports a mismatch
      as a **warning**, never an error (chapter 27 covers the checker).
      Annotations have no effect at runtime."; `typed` "opts the class into
      thorough checking: the compiler also warns about missing parameter, return
      and slot annotations, and about expressions it can only infer as
      `Dynamic`"; matching edits to the summary and exercise answers.
27. **WRONG** — `15-type-annotations.md:157-162`
    - Claim: table row for plain `Object subclass:` "Annotations: Optional,
      ignored", "Future checking: Not eligible".
    - Evidence: as finding 26: annotations in untyped classes are checked.
    - Replacement: rows "Annotations: Optional; checked, mismatches warn /
      Expected; checked, mismatches warn", "Missing annotations: Fine / Warning",
      "Runtime behavior: Identical / Identical".
28. **WRONG** — `15-type-annotations.md:235-236`
    - Claim: exercise asks for "a `typed Object subclass: Temperature` with a
      `degrees :: Float` slot" (its hint uses `typed Value subclass:`).
    - Evidence: as finding 5; an `Object subclass:` cannot declare a slot.
    - Replacement: "Write a `typed Value subclass: Temperature` …".

### 16-beam-interop.md

29. **WRONG** — `16-beam-interop.md:25-27`
    - Claim: selector-mapping labels "Unary after proxy" (for the one-argument
      `reverse:`), "Multi-keyword", "Two `with:` keywords" (for `pow: 2 with: 3`,
      which has one `with:`).
    - Evidence: the examples themselves.
    - Replacement: "No arguments (unary): `Erlang erlang node → erlang:node()`",
      "One argument", "Two arguments", "Two arguments".

### 17-otp-supervisors.md

30. **STALE** — `17-otp-supervisors.md:48-49`, `:122-124`
    - Claim: the `CounterApp` and `PersistentWorker` blocks are "not run as a
      doctest".
    - Evidence: neither block carries a `btskip` marker, so `just test-learn` runs both.
    - Replacement: drop the parentheticals.
31. **WRONG** — `17-otp-supervisors.md:217`, `:219`
    - Claim: `MyApp supervise` and `MyApp current` return a "supervisor pid".
    - Evidence: `class supervise -> Result(Self, Error)`, `class current -> Self | Nil`
      (`stdlib/src/supervisor.bt`); the page's own tests send `supervise unwrap`.
    - Replacement: "`Result` holding the supervisor"; "supervisor or `nil`".
32. **WRONG** — `17-otp-supervisors.md:187`, `:266`
    - Claim: `pool := WorkerPool supervise` then `pool startChild`.
    - Evidence: as finding 31, `supervise` answers a `Result`.
    - Replacement: `pool := WorkerPool supervise unwrap`.
33. **STALE** — `17-otp-supervisors.md:252-257`
    - Claim: summary `childSpecs => #[ … ]` (an Array).
    - Evidence: `childSpecs -> List` (`stdlib/src/supervisor.bt:213`); the page's
      `CounterApp` answers `#(spec)`.
    - Replacement: `childSpecs => #( … )`.

### 18-file-io.md

34. **CONTRADICTION** — `18-file-io.md:4-5`, `:148` (against the page's own summary, lines 175, 192-195)
    - Claim: "All operations return `Result` values".
    - Evidence: `exists:`, `isFile:`, `isDirectory:` answer `Boolean`; `cwd`,
      `tempDirectory` answer `String` (`stdlib/src/file.bt`).
    - Replacement: "Operations that can fail return `Result` values … The queries
      `exists:`, `isFile:`, `isDirectory:`, `cwd` and `tempDirectory` answer a
      plain Boolean or String."

### 22-workspace-bindings.md

35. **WRONG** — `22-workspace-bindings.md:20-21`
    - Claim: `Transcript show:` writes a non-String "as its `printString`".
    - Evidence: `Transcript show: #foo` writes `foo`; `transcript.bt`: "anything
      else as its `displayString`".
    - Replacement: "anything else as its `displayString`, so `#foo` shows as `foo`".
36. **WRONG** — `22-workspace-bindings.md:181`
    - Claim: `classes includes: Integer // likely not — classes are names`.
    - Evidence: `Workspace classes -> List(Behaviour)`; in the REPL it answers
      class objects (`#(Stack, Counter, Point)`), only user-loaded ones.
    - Replacement: `// false: only user-loaded classes are listed`.

### 24-reflection.md

37. **WRONG** — `24-reflection.md:83-84`
    - Claim: `c fieldAt: #count put: 42` on a `Counter`.
    - Evidence: the `Counter` fixture's slot is `value`
      (`docs/learning/fixtures/counter.bt`).
    - Replacement: `c fieldAt: #value put: 42`, `c fieldAt: #value → 42`.
38. **CONTRADICTION** — `24-reflection.md:87`, `:185` (against chapter 10)
    - Claim: on a value object `fieldAt:put:` returns "a new copy with the
      updated field".
    - Evidence: `(Point x: 1 y: 2) fieldAt: #x put: 99` raises "Cannot call
      'fieldAt:put:' on Point (immutable value)" (`immutable_value`), as chapter 10
      and the language reference say.
    - Replacement: "Value objects are immutable: `fieldAt:put:` on one raises
      `immutable_value` (chapter 10). Use the `with*:` setters to get an updated
      copy."; summary "update field (actors); raises immutable_value (values)".

### 25-http.md (checked against `jamesc/beamtalk-http`)

39. **WRONG** — `25-http.md:56`, `:59-66`, `:147-148`, `:181`
    - Claim: `bodyAsJson` returns a `Dictionary`; `data at: #name`, `user at: #id`.
    - Evidence: `bodyAsJson -> Result(JsonValue, Error)` (`src/httpresponse.bt`);
      JSON object keys parse as Strings (chapter 20).
    - Replacement: "returns a `Result` … JSON object keys are Strings";
      `resp bodyAsJson unwrap`; `data at: "name"`, `user at: "id"`.
40. **STALE** — `25-http.md:27-28`, `:54-55`, `:179-180`, `:186-190`
    - Claim: `body` is a String; headers are "header tuples"; the options keys
      are `#body`, `#headers`, `#timeout`.
    - Evidence: `field: body :: String | Binary`, `field: headers ::
      List(List(String | Binary))`; `RequestOptions` also has `?#maxBodyBytes =>
      Integer | #unlimited` (`src/httpclient.bt`).
    - Replacement: "String (Binary if not UTF-8)"; "list of `#(name, value)`
      pairs"; add `#maxBodyBytes → Integer or #unlimited`.

### 27-generics-and-protocols.md

41. **WRONG** — `27-generics-and-protocols.md:16`, `:24`, `:67`
    - Claim: `File read: "config.json"` answering `Result(String, IOError)`.
    - Evidence: there is no `File read:` and no `IOError` class;
      `File readAll: -> Result(String, Error)` (`stdlib/src/file.bt:49`).
    - Replacement: `File readAll: "config.json"`, `Result(String, Error)`.
42. **STALE** — `27-generics-and-protocols.md:34-45`, `:110`
    - Claim: `Result` is declared `sealed Value subclass: Result(T, E)` with
      `sealed unwrap` calling `(Erlang beamtalk_result) unwrapError:`.
    - Evidence: `sealed typed Value subclass: Result(T, E) native: beamtalk_result`
      with an `isOk` field; `unwrap` and `map:` are not individually `sealed`;
      `unwrap` sends `self unwrapError:` (`stdlib/src/result.bt:39-42`, `:195`, `:223`).
    - Replacement: the excerpt now matches `result.bt`.
43. **WRONG** — `27-generics-and-protocols.md:161-166`, `:181-182`, `:340-348`
    - Claim: `Protocol define: Collection(E)` as an example protocol; "Generic
      protocol type" `Collection(Object)`; "`Array` also conforms to
      `Collection(E)` because it has `size`, `do:` …".
    - Evidence: `Collection(E)` is the stdlib's abstract class
      (`abstract typed Value subclass: Collection(E)`), and
      `sealed typed Collection(E) subclass: Array(E)` makes Array a subclass,
      not a structural conformer.
    - Replacement: the example protocol is renamed `Container(E)`; the type
      comment reads "Generic class type (Collection(E) is the stdlib's abstract
      collection class)"; the exercise asks about `Container(E)` and notes that
      `Collection(E)` is a class Array subclasses.

## Product bugs (not fixed here)

1. **Actor `fieldAt:put:` accepts an undeclared field name.** On a `Counter`
   actor (one slot, `value`), `c fieldAt: #count put: 1` answers `1` and adds the
   field: `c fieldNames` then answers `#(#count, #value)` and `c fieldAt: #count`
   answers `1`. A typo in a field name silently creates state instead of raising.
   Nothing in `Object>>fieldAt:put:` (`stdlib/src/object.bt:370-376`) or the
   language reference documents this.

## Observed outside this area

- `1 -> 2` at the REPL fails with "Code generation failed: unsupported feature:
  binary operator: ->", although the parser gives `->` a binding power
  ("Association creation", `parser/mod.rs`). No learning-guide page uses `->`
  outside `match:` arms.
