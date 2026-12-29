# Beamtalk Language Features

Language features for Beamtalk. See [beamtalk-principles.md](beamtalk-principles.md) for design philosophy and [beamtalk-syntax-rationale.md](beamtalk-syntax-rationale.md) for syntax design decisions.

**Status:** v0.11.0 — implemented features are stable, including generics, protocols, union types, control flow narrowing, the `typed` class modifier, FFI type inference, package management with qualified `pkg@Class` names, native Erlang sources in packages, named actor registration, and Result-shaped supervisor lifecycles. See [ADR 0068](ADR/0068-parametric-types-and-protocols.md) for the type system design.

**Syntax note:** Beamtalk uses a modernised Smalltalk syntax: `//` comments (not `"..."`), standard math precedence (not left-to-right), and optional statement terminators (newlines work).

---

## Table of Contents

- [String Encoding and UTF-8](#string-encoding-and-utf-8)
- [Core Syntax](#core-syntax)
  - [Cascades](#cascades)
  - [Pipelines (`|>`) (ADR 0145)](#pipelines--adr-0145)
  - [Class-Side Methods (ADR 0048)](#class-side-methods-adr-0048)
  - [Doc Comments (`///`)](#doc-comments-)
  - [Erlang FFI](#erlang-ffi)
  - [Loading Code into the Workspace](#loading-code-into-the-workspace)
- [Gradual Typing (ADR 0025)](#gradual-typing-adr-0025)
- [Parametric Types — Generics (ADR 0068)](#parametric-types--generics-adr-0068)
- [Structural Protocols (ADR 0068)](#structural-protocols-adr-0068)
  - [Printable Protocol and Display Methods](#printable-protocol-and-display-methods)
- [Traits (ADR 0127)](#traits-adr-0127)
  - [Which mechanism to use](#which-mechanism-to-use)
  - [Reflection](#reflection)
- [Union Types and Narrowing (ADR 0068)](#union-types-and-narrowing-adr-0068)
  - [Named Type Aliases (`type` Declarations) (ADR 0108)](#named-type-aliases-type-declarations-adr-0108)
  - [Shape Types (ADR 0147)](#shape-types-adr-0147)
- [Control Flow and Mutations](#control-flow-and-mutations)
- [Actor Message Passing](#actor-message-passing)
- [Server — OTP Interop (ADR 0065)](#server--otp-interop-adr-0065)
- [Supervision Trees (ADR 0059)](#supervision-trees-adr-0059)
- [Named Actor Registration (ADR 0079)](#named-actor-registration-adr-0079)
- [Pattern Matching](#pattern-matching)
- [Live Patching](#live-patching)
  - [Saving live edits back to disk — `compile:source:`, ChangeLog, and `flush` (ADR 0082)](#saving-live-edits-back-to-disk--compilesource-changelog-and-flush-adr-0082)
  - [Removing methods — `removeSelector:` and `removeSelector:ifAbsent:` (ADR 0112)](#removing-methods--removeselector-and-removeselectorifabsent-adr-0112)
    - [ChangeLog](#changelog)
  - [Live Re-Checking on Reload (ADR 0105)](#live-re-checking-on-reload-adr-0105)
- [Same-File Extension Methods (`>>`)](#same-file-extension-methods-)
- [Workspace and Reflection API](#workspace-and-reflection-api)
- [Actor Observability and Tracing (ADR 0069)](#actor-observability-and-tracing-adr-0069)
- [Application Telemetry Events (ADR 0069 amendment)](#application-telemetry-events-adr-0069-amendment)
- [Announcements — Typed Events (ADR 0093)](#announcements--typed-events-adr-0093)
- [Distribution — Location-Transparent Actors (ADR 0126)](#distribution--location-transparent-actors-adr-0126)
- [Not Yet Supported](#not-yet-supported)
- [Namespace and Class Visibility](#namespace-and-class-visibility)
  - [Visibility and Access Control (ADR 0071)](#visibility-and-access-control-adr-0071)
- [Smalltalk + BEAM Mapping](#smalltalk--beam-mapping)
- [Standard Library](#standard-library)

---

## String Encoding and UTF-8

**Beamtalk strings are UTF-8 by default.** This follows modern BEAM conventions and matches Elixir's approach. String is a subclass of Binary (`Collection > Binary > String`) — see [Binary — Byte-Level Data](#binary--byte-level-data) for byte-level operations inherited by String.

### String Types

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Double-quoted strings - UTF-8 binaries
name := "Alice"
greeting := "Hello, 世界! 🌍"

// String interpolation (ADR 0023)
message := "Welcome, {name}!"
emoji := "Status: {status} ✓"

// Escape sequences inside strings (ADR 0138):
//   \r   carriage return (U+000D)
//   \n   line feed (U+000A)
//   \t   horizontal tab (U+0009)
//   \\   backslash
//   \"   double quote ("" doubling still works too)
//   \0   NUL (U+0000) — exactly one char, no C-style octal continuation
//   ""   doubled delimiter → literal double-quote character
//   \{   literal { — backslash consumed (prevents interpolation)
//   \}   literal } — backslash consumed
// A backslash before anything else is a compile error pointing at the
// backslash: "\q" → unknown escape '\q' … (use '\\' for a literal backslash).
// Symbol literals (#'…') have no backslash handling: #'a\nb' is backslash-n.
// Character literals share the same escape table (BT-5182): $\n, $\t, $\r,
// $\\, $\", $\0 (NUL, as "\0" is), $\{ and $\}. Any other $\x is the same
// unknown-escape compile error; write the character itself instead ($q, $').
quote := """"                    // 1-char string containing "
dialog := "She said ""hello"""  // → She said "hello"
crlf := "\r\n"                   // 1 grapheme — byte-identical to (Character value: 13) asString ++ (Character value: 10) asString

// In Erlang, strings are tagged tuples holding UTF-8 binaries:
//   "hello"  →  {beamtalk_string, <<"hello">>}
```

**Source text and literal limits (BT-5182).** A source file may start with a UTF-8 byte-order mark, which is ignored, and may use CRLF line endings; the `\r` is never part of a comment's text. A string literal may span lines, including lines that look like a class or protocol definition (`Object subclass: Foo`, `Protocol define: P`, at column 1), so a string can hold class source. Only in a file that leaves a string open at its end (some string is missing its closing `"`) does recovery stop every string at the next such definition line, so one missing quote cannot swallow the definitions after it (BT-5726). A string holding such a line gets a warning, because that is also what a missing quote looks like when later quotes happen to pair up. In the REPL, such a string can be typed line by line or pasted: while the input read as written leaves a string open, the REPL waits for the closing `"` with a `.."> ` continuation prompt (BT-5778), and Ctrl+C cancels the entry after a genuine missing quote. A string with no closing `"` is reported as `unterminated string literal starting at line L, column C` (or, when a definition line comes first, `string literal starting at line L, column C is not closed before the definition on line M`), covering only the line it opens on; parsing resumes on the next line, so the definitions after a missing quote still compile and still show in the editor. Block comments (`/* */`) do not exist: a `/*` is reported as `block comments are not supported; use `//` on each line`, covering the `/*` to the end of its line, and parsing resumes on the next line (BT-5229). Integer literals have no size limit: `100000000000000000000` and `16rFFFFFFFFFFFFFFFFFF` are BEAM bignums, up to 10,000 digits, and a `-` written directly before a radix literal is part of it (`-16rFF` is -255). Brackets and other nested constructs (`( )`, `[ ]` blocks, `{ }`, `#( )`, `#[ ]`, `#{ }`, `<< >>`, string interpolation, type annotations, patterns, a right-associative `**` chain) nest at most 64 levels deep, counting the statement itself as one level (so a value inside 63 nested `( )` or `[ ]` parses, and inside 64 does not), and one expression's tree at most 512 levels (which also caps a flat chain such as `a + b + c ...`). Past the limit the construct is reported once, as `Expression nesting is too deep (maximum 64 levels)` at its first token past the limit; the rest of it, up to its matching closer, is skipped, and parsing goes on after it. Brackets left unclosed are reported where the input ends, once for each kind of missing closer, not once per bracket (BT-5181, BT-5779). The CLI, the language server and MCP all parse with these limits and report the same diagnostic.

### Character Encoding

| Beamtalk | Erlang/BEAM | Notes |
|----------|-------------|-------|
| `"hello"` | `{beamtalk_string, <<"hello">>}` | Tagged UTF-8 binary (BT-4173) |
| `"Hi, {name}"` | `{beamtalk_string, <<"Hi, ", Name/binary>>}` | Interpolated UTF-8 (ADR 0023) |
| Grapheme cluster | Via `:string` module | `"👨‍👩‍👧‍👦"` is one grapheme, multiple codepoints |
| `$a` | `97` (codepoint) | Character literal = Unicode codepoint |

### Character Methods

Character-typed receivers dispatch through the Character method table, so methods like `asString`, `printString`, `uppercase`, `lowercase`, and `class` return Character-appropriate values. This applies to character literals (`$A`), the `Character value:` class factory, chained `uppercase`/`lowercase` sends, `ifTrue:ifFalse:` conditionals whose outcome is statically Character, and single-block `ifTrue:`/`ifFalse:`/`and:`/`or:` sends whose literal receiver takes a Character-answering block — all statically Character-typed forms. A two-branch conditional is transparent when a literal condition takes the known branch, or when both branches agree (a non-constant condition with mixed branches stays Integer-dispatched). A single-block send is transparent only when its receiver is the literal that runs the block (`true ifTrue:`, `false ifFalse:`, `true and:`, `false or:`): on the other path it answers a Boolean (`false ifTrue: [$A]` answers `false`, not `nil`), so a non-constant receiver stays Integer-dispatched:

```beamtalk
$A asInteger              // => 65
$A asString               // => "A"
$A printString            // => "$A"
$A uppercase              // => $A
$A lowercase              // => $a
$A class                  // => Character
$A respondsTo: #uppercase // => true
Character value: 65       // => $A
(Character value: 10) asString   // => "\n"  // LF, not "10"
$a uppercase asString            // => "A"
(true ifTrue: [Character value: (48 + 6)] ifFalse: [0]) asString  // => "6"
(true and: [$A]) printString     // => "$A"
(false ifTrue: [$A]) class       // => False
```

**A Character is an Integer code point at run time.** There is no run-time tag that tells `$a` from `97`. The forms listed above are Character-typed because the compiler sees them; once the value is stored and read back somewhere the compiler cannot see its type, it dispatches as an `Integer`, so `class` answers `Integer` and `printString` shows the number. This is the case for:

- a local assigned from a Character (`x := $a` then `x class`), in a method and in the REPL;
- an element read from a collection (`#($a) first`), a `Dictionary` value, or a block parameter in `do:`;
- a method parameter, a field or a method result declared `:: Character` or `-> Character`: a declared type is not enforced at run time and does not change dispatch, so the value still dispatches as an `Integer`;
- a value returned from a send the compiler cannot type as a Character, and the result of any user method, even one that answers `$a`.

A `String` is not a collection of Characters: `"abc" first`, `"abc" at: 1` and `"abc" do:` answer one-grapheme `String`s, not Characters or code points.

To get the Character view back, pass the code point through `Character value:`, which is Character-typed wherever it is written:

```beamtalk
x := $a
x class                          // => Integer
x printString                    // => "97"
(Character value: x) class       // => Character
(Character value: x) printString // => "$a"
#($a) first printString          // => "97"
(Character value: #($a) first) printString // => "$a"
"abc" first class                // => String
```

Pinned by `stdlib/test/character_dispatch_limits_test.bt`; see also [Known Limitations](known-limitations.md#a-character-is-an-integer-once-its-type-is-out-of-sight).

### String Operations (Grapheme-Aware)

String operations respect Unicode grapheme clusters (user-perceived characters):

```beamtalk
// Length in graphemes, not bytes
"Hello" length        // => 5
"世界" length          // => 2  // not 6 bytes
"👨‍👩‍👧‍👦" length        // => 1  // family emoji is 1 grapheme, 7 codepoints

// Slicing by grapheme
"Hello" at: 1         // => "H"
"世界" at: 1           // => "世"

// First / last grapheme
"Hello" first         // => "H"
"Hello" last          // => "o"
"über" first          // => "ü"  // one grapheme, two UTF-8 bytes

// Iteration over graphemes
"Hello" do: [:char | Transcript show: char]

// Case conversion (locale-aware)
"HELLO" lowercase     // => "hello"
"Content-TYPE" asciiLowercase  // => "content-type"  // only A-Z fold; non-ASCII untouched
"straße" uppercase    // => "STRASSE"  // German ß → SS
```

**Regular expressions are code-point-based on Strings (BT-5030).** A `String` pattern (`matchesRegex:`, `allMatches:`, `replaceAllRegex:with:`, `Regex from:`, ...) compiles in Unicode mode, so indexes and lengths inside a match count code points, not bytes (`.` matches one code point, not one grapheme: use `\X` for a whole grapheme such as `e` plus a combining accent):

```beamtalk
"héllo" allMatches: "."                    // => #("h", "é", "l", "l", "o")
"héllo wörld" allMatches: "\\w+"            // => #("héllo", "wörld")
"ÉCOLE" matchesRegex: "école" options: #(#caseless)  // => true
```

Before BT-5030 the same calls ran in byte mode: `.` matched one byte, so the first two raised `parse_error` ("Match boundary splits a multi-byte character") or, for `\w`, split words at every non-ASCII letter, and caseless matching ignored non-ASCII case. `\d` now also matches non-ASCII decimal digits; write `[0-9]` when only ASCII digits are wanted. A bare Erlang binary pattern passed through the FFI keeps byte semantics. `startsWith:`, `endsWith:` and `includesSubstring:` compare bytes, and `words` splits on ASCII whitespace only, while `indexOf:`, `take:` and `drop:` count graphemes (see the class docs).

### Inherited Byte-Level Methods

String inherits byte-level methods from Binary. These provide unambiguous byte access regardless of grapheme semantics:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `Binary (raw bytes, not String)` vs `"hel"`) -->
```beamtalk
// Byte access (inherited from Binary)
"hello" byteAt: 0      // => 104  // byte value, 0-based
"hello" toBytes size   // => 5  // byte count — `size` itself counts graphemes
"café" toBytes size    // => 5  // bytes — more than 4 graphemes due to UTF-8

// Byte-level slicing returns Binary, not String
"hello" part: 0 size: 3  // => Binary (raw bytes, not String)

// Byte-level concatenation returns Binary
"hello" concat: " world"  // => Binary (use ++ for String concatenation)

// Byte list conversion
"hello" toBytes        // => #(104, 101, 108, 108, 111)
```

See [Binary — Byte-Level Data](#binary--byte-level-data) for the full Binary API.

### BEAM Mapping

| Beamtalk | Erlang | Notes |
|----------|--------|-------|
| `"string"` | `{beamtalk_string, <<"string">>}` | Tagged binary, not charlist |
| `"世界"` | `{beamtalk_string, <<228,184,150,231,149,140>>}` | UTF-8 encoded bytes |
| String operations | `:string` module | Grapheme-aware (`:string.length/1`) |
| `$x` | Integer codepoint | `$a` = 97, `$世` = 19990 |
| Charlist (legacy) | `[104,101,108,108,111]` | Via Erlang interop |

### Why UTF-8 by Default?

1. **Modern web/API standard** - JSON, HTTP, REST APIs all use UTF-8
2. **Compact for ASCII** - 1 byte per ASCII character (most code/English text)
3. **Elixir compatibility** - Seamless interop with Elixir libraries
4. **BEAM convention** - Erlang's `:string` module is Unicode-aware
5. **Agent/LLM-friendly** - AI models output UTF-8; easy integration

### Legacy Charlist Support

Charlists are Erlang lists of integer codepoints. Beamtalk uses binaries for strings, but you can convert when needed for Erlang interop via `binary_to_list` / `list_to_binary`.

---

## Core Syntax

**One class per file.** A `.bt` file declares exactly one class, and the file name must match the class (`counter.bt` declares `Counter`); `beamtalk check` and `Workspace load:` reject a file with several classes or a mismatched name. Examples in this document often show several classes in one block to save space; put each in its own file.

### Actor Definition

```beamtalk
Actor subclass: Counter
  state: value = 0

  increment => self.value := self.value + 1
  decrement => self.value := self.value - 1
  getValue => self.value
  incrementBy: delta => self.value := self.value + delta
```

### A Spawned Actor Has No Supervisor

`spawn`, `spawnWith:`, `spawnAs:` and `spawnWith:as:` start an actor that has no supervisor and isn't linked to its creator. That holds for a `native:` actor too. If it crashes, the crash is logged and the actor stays gone: nothing restarts it, and the process that created it carries on. A later synchronous send to it raises an `actor_dead` error.

- **To have it restarted**, make it a child of a supervisor: list it in a `Supervisor subclass:`'s `childSpecs` and start the tree with `supervise`, or start it under a `DynamicSupervisor` (see [Supervision Trees](#supervision-trees-adr-0059)).
- **To be told when it stops**, write `self watch: job then: #ended:reason:` in an actor (see [When Another Actor Ends](#when-another-actor-ends)). A `Server` that wants the raw message uses `monitor` on the actor, or `spawnMonitored` / `spawnMonitoredWith:` to create the monitor together with the process. The `spawnMonitored` forms are described under [Actor Lifecycle Hooks](#actor-lifecycle-hooks).

### When the Other Actor Is Gone (`ConcurrencyError`)

A send to an actor that is gone or doesn't answer raises a `ConcurrencyError`, a subclass of `RuntimeError`. Catch it around a send when the other actor may be gone:

```beamtalk
gone := Counter spawn
gone stop
[gone getValue] on: ConcurrencyError do: [:_ | 0]
// => 0
```

**Don't write `on: Error do:` for this.** It also catches a misspelt message (`does_not_understand`) and every error of the receiver, and hides them. `ConcurrencyError` lets both through.

| `e kind` | What happened |
|---|---|
| `actor_dead` | the actor has stopped or crashed |
| `no_such_process` | no process has the name that the actor was looked up by |
| `name_not_registered` | `named:` found nothing under that name |
| `node_down` | the other node can't be reached; the actor may still run |
| `timeout` | an actor, a supervisor (`stopWithin:`) or another node didn't answer in time; the work may still be done |

- **Any other `timeout` is a plain `Error`**: a program that ran too long (`OS run:timeout:`), `Parallel all:timeout:`, a class that is still loading.
- **Also not included:** `deadlock_detected`, which is a bug in the program, and `stale_handle`, a supervisor that isn't running any more.
- **Questions:** the `Result error:` that `self ask:then:` brings holds the same exception, and `timeoutError` of its `PendingCall` answers one. Ask `result error isKindOf: ConcurrencyError`.
- **Other nodes:** the class is the same for a local and a remote actor, and also for an error that a remote actor passes on.

### Actor Lifecycle Hooks

Actors support two optional lifecycle hooks:

- **`initialize`** — called automatically after `spawn`, before the actor is returned to the caller. Use it to set up resources or compute derived state.
- **`terminate: reason`** — called automatically during graceful shutdown (`stop`) and supervisor-initiated shutdown (cascade or direct `aSupervisor terminate: aClass`). Use it to clean up resources. The `reason` parameter indicates why the actor is stopping (e.g., `#normal`, `#shutdown`).

```beamtalk
Actor subclass: ResourceActor
  state: handle = nil

  initialize =>
    self.handle := Resource open

  terminate: reason =>
    self.handle isNil ifFalse: [self.handle close]

  doWork => self.handle process
```

**Key behaviour:**

| Aspect | `initialize` | `terminate:` |
|--------|--------------|--------------|
| Called on | `spawn` / `spawnWith:` | `stop`, `stopWith:`, supervisor shutdown (`rest_for_one`/`one_for_all` cascade, direct `terminate:`), linked exit |
| Error effect | Spawn fails with `InstantiationError`; its `reason` is the original error | Shutdown proceeds anyway |
| Called on `kill`? | N/A | No — `kill` bypasses `terminate:` |
| Side effect | — | Overriding `terminate:` causes the actor to trap exits (`process_flag(trap_exit, true)`); actors without an override keep untrapped link semantics |
| Actor state | Accessible via `self.field` | Accessible via `self.field` |

Both hooks are optional — actors without them work normally.

**When `initialize` raises** — the caller of the spawn gets an `InstantiationError`. Its `hint` shows the original error as text, and its `reason` answers the error itself: the exception object if a Beamtalk error was raised, with its class, `message` and `reason`, otherwise the Erlang term (`#badarith`). So a caller can tell "port in use" from "permission denied" without reading text:

```beamtalk
Actor subclass: PortListener
  state: port = 80

  initialize => Error signal: "cannot listen" reason: #eaddrinuse
```

```beamtalk
e := [PortListener spawn] on: InstantiationError do: [:ex | ex]
e reason message   // => "cannot listen"
e reason reason    // => #eaddrinuse
(PortListener spawnAs: #web) error reason reason   // => #eaddrinuse
```

It is the same for `spawnWith:`, `spawnMonitored`, `spawnAs:` and its variants, a spawn on another node (`spawnOn:`), and the forms that answer a `Result`. If a supervisor does not start because a child's `initialize` raised, the `reason` of the supervisor's own error (`#supervisor_start_failed`, or `#child_start_failed` from a pool) is the child's original error. `spawnMonitoredAsync` has no error to raise: the failure arrives in the `#DOWN` message.

A field that `initialize` left without a value of its type is such a failure too. A key given to `spawnWith:` that the class does not declare is not: it is the caller's mistake, so the spawn raises the `#unknown_field` error itself.

**Stopping with a reason** — `stop` stops an actor with reason `#normal`. `stopWith: reason` (and `stopWith: reason timeout: ms`) stops it with any reason you choose; `terminate:` receives exactly that reason, and so does every `onExit:` block. This lets an actor route its cleanup on *why* it stopped, OTP-style:

```beamtalk
Server subclass: Connection
  handleInfo: msg =>
    msg == #tcp_closed ifTrue: [self stopWith: {#shutdown, #peer_closed}]

  terminate: reason =>
    reason =:= #normal ifTrue: [^nil]
    // e.g. {shutdown, peer_closed}, {shutdown, read_timeout}, or an error
    self logClose: reason
```

- Sent to `self` from inside one of the actor's own methods, the stop takes effect **after the current message has been handled** — a pending caller still gets its reply — then the actor terminates. (The same applies to `self stop`.) From another process it is `gen_server:stop/3`: the call returns once the actor has terminated (default timeout 5 seconds), and stopping an already-stopped actor succeeds silently.
- `#normal`, `#shutdown` and `{shutdown, term}` tuples are **clean** stops: no crash report, and a `#transient` supervised child is not restarted. Any other reason — a Symbol like `#boom`, an exception — is a **crash**: it is logged, a `#transient` child is restarted, and any process linked to the actor (its supervisor, for a supervised child — `spawn`, `spawnWith:`, `spawnAs:` and `spawnWith:as:` do not link the actor to its creator) receives the exit signal, as with any OTP process exit.
- Stopping itself from `initialize` (`self stop` or `self stopWith:`) makes the `spawn` fail, since the actor is gone before it is handed back.
- A stop requested earlier in a method still happens if the method then raises: the caller gets the error, then the actor stops.

**Spawn with a monitor (BT-4104).** `Worker spawnMonitored` and `Worker spawnMonitoredWith: initArgs` answer a `{actor, ref}` Tuple (`at: 1` / `at: 2`) whose monitor is created atomically with the process. A separate `X spawn` followed by `monitor` reports `{#DOWN, ref, #process, pid, #noproc}` for an actor that exits straight after `initialize` (for example a `continueWith:` step ending in `stopWith: #normal`); `spawnMonitored` delivers the real reason (`#normal` here). Failures raise `instantiation_error` like `spawn`, leaving no stray monitor. The actor is not linked, and supervisor classes do not support these selectors (OTP has no atomic supervisor start plus monitor).

**The monitor belongs to the process that runs the spawn.** That is the sender, for a static send (`Worker spawnMonitored`) and a dynamic one (`cls spawnMonitored`, `perform:`) alike, and for a class method the sender calls: sent from an actor or Server method, the `#DOWN` reaches that process's `handleInfo:`. Linked and named-and-monitored variants are follow-ups.

**Spawn with a monitor, without waiting (BT-4477).** `Worker spawnMonitoredAsync` and `Worker spawnMonitoredAsyncWith: initArgs` answer the same `{actor, ref}` Tuple as `spawnMonitored`, but at once: the caller does not wait for the new actor's `init/1` or `initialize`. A process that starts a short-lived worker per request (an HTTP/2 connection with one process per stream) pays no start-up wait in its own loop. The monitor is still created atomically with the process, so a worker that ends immediately delivers its real reason, never `#noproc`.

- An `initialize` or `init/1` failure cannot be raised to the caller, which has already moved on. It arrives as the `{#DOWN, ref, #process, pid, reason}` message.
- Messages sent to the actor before `initialize` finishes queue in its mailbox and are handled after it, as with any actor.
- The actor is not linked, the monitor belongs to the process that runs the spawn (same rule as `spawnMonitored`), and supervisor classes and `native:` actors do not support it. A non-Dictionary `initArgs` and an abstract class still raise at the call.
- Only the monitored form exists: the `#DOWN` is the only way the caller learns of a failed start. A plain asynchronous `spawn` can follow if needed.

**Initialization chaining** — `initialize` methods defined on ancestors run automatically, parent-first, before the child's own `initialize`. State threads through each call so the child sees the parent's mutations. Do **not** write `super initialize` yourself — the compiler warns on redundant `super initialize` sends inside an Actor's `initialize`. After the full chain runs, any typed `state:` field without a default (on the child or any ancestor, including cross-file parents) must have been assigned, or the actor crashes with `UninitializedStateError` naming the owning class. See [ADR 0078](ADR/0078-actor-initialize-inheritance.md).

**When a superclass changes in a running system** (a reload, `>>`, a new superclass), its subclasses follow without being recompiled, unless it becomes [another kind of class](known-limitations.md#a-superclass-that-becomes-another-kind-of-class) or an inherited field becomes `late`; a workspace then compiles them again. Each actor start reads which `initialize` methods run and which fields must be assigned, and whether the actor traps exits because a class above it has a `terminate:` or an `onLinkedExit:reason:`. An actor that is already running has done its `initialize`, and keeps trapping exits or not as when it started: a `terminate:` that a superclass gains later runs at `stop`, but at a supervisor's shutdown only for actors started after the change.

### Secret State and Selectors (BT-4567)

An actor holding secrets (tokens, PKCE verifiers, passwords) can keep them out of OTP status output and crash reports by declaring them with two class-side methods:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Actor subclass: SessionStore
  state: verifier :: String | Nil = nil

  /// State slots redacted in the formatted state of status and crash reports.
  class secretState -> List(Symbol) => #(#verifier)

  /// Messages whose arguments and replies are redacted in formatted status, sys logs and crash reports.
  class secretSelectors -> List(Symbol) => #(#create:boundTo:, #consume:boundTo:)
```

Every actor has a compiled `format_status/1` that applies the declarations:

| Where | What is redacted |
|-------|------------------|
| `sys:get_status` state, and a crash report's state | each `secretState` slot's value becomes `"[redacted]"`; other slots are unchanged |
| a crash report's last message | a send of a `secretSelectors` selector keeps its selector, but its arguments become `"[redacted]"` (also for `perform:` of that selector) |
| `sys:get_status` logged events and a crash report's log (with `sys:log` on) | incoming secret sends, the reply to a secret call, and the state in each entry, as above |
| the same logged events, last message and mailbox, when `secretSelectors` lists `#handleInfo:` | every plain message (see below) |
| `inspect` (the Inspector), and the REPL, MCP and workspace views of an actor's state | each `secretState` slot's value becomes `"[redacted]"`; for a `native:` actor, each slot its backing module exports (see below) |
| the separate `proc_lib` crash report a crashing actor also writes | secret sends still queued in its mailbox (`messages`), and in its process dictionary (`dictionary`) secret-selector entries in the pending `continueWith:` queue and in the messages that the actor sent itself later (`(self after: ms) look`), the reason of a watched actor's end for a secret selector (`watch:then:`), and secret slots in any actor state still held there, redacted as above by a logger filter the runtime installs |
| a supervisor's reports about a child (start, crash, restart, failed start), the report of a supervisor that itself crashes, and the Inspector's view of a supervisor | in the child's start arguments (`withArgs:`, `startChild:`), the value given for each `secretState` slot becomes `"[redacted]"`, by the same filter (BT-6768). This includes `startChild:` requests still queued when a dynamic supervisor crashes |
| the same logged events, last message and mailbox, for the answer to `self ask:then:` or of a `PendingCall` | nothing needs declaring: the answer becomes `"[redacted]"` in every actor, because the message does not say which selector it answers ([ADR 0168](ADR/0168-pending-calls.md)) |
| the caller of a send that fails (dead actor, timeout, unreachable node) | nothing needs declaring: the `actor_dead`, `timeout` or `node_down` error names the selector and holds no arguments, for any selector, and the dispatch telemetry events and traces of that send leave the request out. If the actor crashed, its own crash reason is still in those events and traces, with any value that reason carries (see below). Erlang code that uses `gen_server:call` on the actor's pid itself gets OTP's exit reason, which holds the whole request |

- **Another node gets the redacted report (BT-6958).** OTP also sends a log event to the node that started the process: a release's `remote_console`, any `erl -remsh`, an attached IDE. The runtime redacts the event before it leaves this node, so that node needs neither the classes nor any filter. If it cannot do that (an OTP release that changed its logger), it logs a warning at start and sends such events to no other node; this node's log has them, redacted. For a moment while the runtime starts, and after OTP stopped its forwarding process for overload (off by default), events meant for another node can be lost. They are never sent unredacted, and this node's log has them.
- Both methods default to `#()` on `Actor`, which leaves status output as it is, except for the answers of pending calls. A subclass's lists **add to** its superclass's.
- The body must be a **literal list of symbols**: the compiler reads it at compile time and bakes it into the actor module, so no user code runs while OTP formats a status or crash report. Anything else is a compile error. A `secretState` name that is not a state slot, or a `secretSelectors` name the class does not understand, is a compile warning. Calling `SessionStore secretState` still answers the class's own list.
- **Plain messages (BT-6762).** A message sent with `aServer pid send: msg`, `Timer send:to:after:` or `monitor` has no selector to list. (`self watch:then:` has: list the method that it names.) List `#handleInfo:` in `secretSelectors` to redact all of them for that server: `{#loaded, definition}` shows as `{#loaded, "[redacted]"}`, a Value shows its class name in the same form, a message that is a bare symbol (`#tick`) is unchanged, and anything else (a String, a List, a tuple that does not start with a symbol) shows only `"[redacted]"`. It applies to every plain message, so one nobody thought to list is covered too.
- **This protects logs and views; it is not an access control.** Anyone with Erlang access to the node (a remote shell, `observer`, or FFI calls such as `Erlang sys get_state:`) can read an actor's memory. `sys:get_state`, `sys:log(Pid, get)`, `sys:log(Pid, print)`, `sys:log_to_file`, `sys:trace`, and the raw process dictionary and debug terms that `sys:get_status` returns beside the formatted status all show raw values, and with `sys:log` on that debug term holds the whole raw log. Don't print or log those results for an actor with secrets.
- The crash **reason** and its stacktrace are not redacted by these declarations in the actor's own `gen_server` crash report, or in the dispatch telemetry and trace of the send that failed. The `proc_lib` report and a supervisor's reports redact only a value stored under a secret slot's name in a Dictionary there. Don't raise an error whose message or value carries a secret. A raw Erlang error inside a method (a failed match, a `function_clause`) can also carry slot values in its reason or stacktrace.
- Native actors (`native:`, ADR 0056) are not covered: their backing gen_server is hand-written, so declaring either method on one is a warning. Implement `format_status/1` in the backing module instead. To redact its state in the Inspector and the `inspect` views, and its start arguments in a supervisor's reports, export `'__beamtalk_secrets'/0` from the backing module. Only values under a listed key of a Dictionary are found, so a state kept in an Erlang record is shown as it is; see [Native Erlang Integration](beamtalk-native-erlang.md#key-rules).
- **A `printString` that hides a field does not protect a crash log.** A crash log writes a value as its raw Erlang term, not its `printString`. Declare the field in the value's `class secretFields`: it is then redacted wherever the value is, also in a slot, a message or a crash reason that these two lists do not name (see [Secret Fields of a Value](#secret-fields-of-a-value-bt-6812)).
- A supervisor class declares no secrets, so its own start arguments (`superviseWith:`) are not covered. Don't log or inspect a supervisor that is started with a secret under a name no child's `secretState` lists.
- Declare both methods in the class's own file (in the class body, or as a same-file `SessionStore class >> secretState => ...`). The compiler bakes the list in from that file; a `class >> secretState` in another file is a compile error (cross-file extension methods were removed, ADR 0152).
- `fieldAt:` and an actor's own accessors answer the real value.

### Hibernating Idle Actors (BT-6858)

An actor that waits keeps the heap its last work left behind, garbage included. A program with many waiting actors can get that memory back: a class asks for its actors to hibernate after being idle for a while.

```beamtalk
Actor subclass: WaitingWorkflow
  state: step = 0

  /// Hibernate after five idle seconds.
  class hibernateAfter -> Timeout => 5000

  advance => self.step := self.step + 1

WaitingWorkflow hibernateAfter
// => 5000
Actor hibernateAfter
// => #infinity
```

A hibernating actor has had a full garbage collection, and its heap holds only its live data. Any message wakes it, and it keeps its state. The value is OTP's `hibernate_after`: the time restarts with each message, so a busy actor never hibernates.

- **The value** is a literal: a whole number of milliseconds from 0 to 4294967295, or `#infinity` (never), the default. The compiler reads it at compile time, as it does `secretState`, so no user code runs when an actor starts. Anything else, `60 * 1000` included, is a compile error. A subclass inherits the value, and can turn it off with `#infinity`.
- **What it saves.** 10,000 idle actors that had done some work took 21.0 KiB each, and 1.4 KiB each when hibernating (OTP 28, `runtime/perf/bench_hibernate.escript`). How much you save depends on the garbage your actors leave: an actor with a large live state keeps that state.
- **What it costs.** In the same measurement the first message to a hibernating actor took about 9 µs instead of 4 µs, and one that did some work about 25 µs instead of 13 µs, since the heap has to grow again. Going into hibernation costs a full collection.
- **When not to use it.** Leave the default for an actor that gets messages all the time, for a few long-lived actors whose memory does not matter, and for one with a large live state, which every hibernation copies. Don't choose a time shorter than the usual gap between two messages, or the actor pays for hibernating again and again: seconds are a better start than milliseconds.
- **Every way to start an actor** uses it: `spawn`, `spawnWith:`, the monitored and named variants, `spawnOn:`, a supervisor's children, and the generated `start_link/1,2` that an Erlang or Elixir host calls. A `native:` class that declares or inherits a number needs a backing module that exports `start_link/2`, otherwise it cannot start; see [Native Erlang Integration](beamtalk-native-erlang.md#key-rules).
- **Reload.** The value is taken when an actor starts, because a running `gen_server` cannot change it. A reload that changes it applies to actors started afterwards, restarts by a supervisor included; running actors keep the value they started with. Replacing the code of a class does not depend on it: hibernating actors are migrated and run the new methods like any other. A migration wakes them, and they hibernate again once they have been idle for the same time.
- **Everything else wakes it as a message does:** a `continueWith:` step, a timer, the answer of a `PendingCall`, a monitor's `#DOWN`, `sys:suspend`, and looking at the actor with `inspect` or `sys:get_state`. An actor that waits inside a method, for the reply to a send, is not idle and does not hibernate.

### Secret Fields of a Value (BT-6812)

A `Value` that carries a secret names the field in `class secretFields`. The field's value then shows as `"[redacted]"` wherever an instance is shown:

```beamtalk
typed Value subclass: ApiKey
  field: owner :: String
  field: key :: String

  class secretFields -> List(Symbol) => #(#key)

apiKey := ApiKey owner: "ann" key: "s3cret"
apiKey printString
// => "ApiKey(key: ""[redacted]"", owner: ""ann"")"
apiKey key
// => "s3cret"
```

| Where | What is redacted |
|-------|------------------|
| the default `printString`, and with it `displayString`, string interpolation, `Transcript show:` and the REPL, MCP and workspace display | the secret fields, also of a value inside another value or a collection |
| error messages that quote a value (a type error, a failed match or binary construction, an unknown key, the reason of a failed spawn) | the same |
| every log event: crash reports of actors, supervisors and plain processes, and whatever else is logged | the secret fields of each value in the message, its arguments and its metadata, at any depth and as a dictionary key too |
| `sys:get_status` of an actor | the same, in its state, its last messages and its log, also when the actor declares no secrets itself |
| the Inspector, and the `inspect` op of the REPL, MCP and workspace | the field is listed, with `"[redacted]"` as its value |

- **Nothing else changes.** Reading the field, `fieldAt:`, `==`, `=:=`, `hash`, `match:`, `withKey:`, `asJson` and what is sent to another node all use the real value. Building a value, reading a field and sending a message cost what they did before: the list is read only when a value is shown.
- The body must be a **literal list of symbols**, since the compiler reads it. Anything else is a compile error, and so is a name that is not a field of the class or a superclass. A subclass's list **adds to** its superclass's. On an Actor it is a compile error that points to `class secretState`, and on any other class that is not a `Value` it is an error too.
- **What cannot be known is hidden.** The class is looked up when the value is shown, so a hot reload that changes the list applies at once, also to values built before it. If the class was removed, its code is not loaded, or it exists only on another node, every field shows as `"[redacted]"`. So does a field the class no longer declares: it may be the secret one under its old name. A class that `ClassBuilder` gives a `secretFields` method hides all its fields, because the compiler never read that list. Past one million terms the rest of a logged term is replaced as well.
- **A class that overrides `printString` decides its own text.** The override can read the real field, so a `printString` that includes it shows the secret in the REPL, in interpolated strings and in anything that logs that text. The declaration still protects crash logs and the Inspector, which do not use `printString`.
- **This protects logs and views; it is not an access control.** Any code that holds the value can read the field. A secret that code puts into a String of its own (`"key is {k key}"`), or passes to a function by itself, is an ordinary String and is not redacted. OTP's raw views (`sys:get_state`, `sys:log(Pid, get)`, `sys:trace`, and the process dictionary and debug terms that `sys:get_status` answers beside the formatted status) show raw values, as for an actor's secrets, and so does the `sys:get_status` of a hand-written gen_server or an OTP supervisor. Their crash reports are redacted.

### Three Class Kinds (ADR 0067)

Beamtalk has three class kinds with distinct data keywords and construction protocols:

| Class Kind | Data Keyword | Semantics | Construction | Instance Process |
|------------|-------------|-----------|--------------|-----------------|
| **Value** | `field:` | Immutable data slots, `self.slot :=` is compile error | `new` / `new:` / keyword ctor | No |
| **Actor** | `state:` (permitted, not required) | Mutable process state, `self.slot :=` persists via gen_server | `spawn` / `spawnWith:` | Yes |
| **Object** | *(none)* | No Beamtalk-managed data; often class-methods-only, but can have instances with runtime-backed state (ETS, handles) | Custom constructors | No |

```beamtalk
// Value — immutable data, no process (ADR 0042)
Value subclass: Point
  field: x = 0
  field: y = 0

  // Methods return new instances (immutable)
  plus: other => Point new: #{#x => (self.x + other x), #y => (self.y + other y)}
  printString => "Point({self.x}, {self.y})"

// Actor — process with mailbox
Actor subclass: Counter
  state: count = 0

  // Methods mutate state via message passing
  increment => self.count := self.count + 1
  getCount => self.count

// Object — no Beamtalk-managed data; commonly class-methods-only
Object subclass: MathHelper
  class factorial: n =>
    n <= 1
      ifTrue: [1]
      ifFalse: [n * (self factorial: n - 1)]
```

**Key differences:**

| Aspect | Value (`Value subclass:`) | Actor (`Actor subclass:`) | Object (`Object subclass:`) |
|--------|--------------------------|---------------------------|----------------------------|
| Data keyword | `field:` | `state:` | *(none — compile error)* |
| Instantiation | `Point new` or `Point x: 3 y: 4` | `Counter spawn` or `Counter spawnWith: #{count => 0}` | Not instantiable with `new` (instances only from a `native:`/runtime constructor) |
| Runtime | Plain Erlang map | BEAM process (gen_server) | Class methods; instance methods only for runtime-backed instances |
| Mutation | Immutable — methods return new instances | Mutable — methods modify state | N/A |
| Message passing | N/A (direct function calls) | Sync messages (gen_server:call) | N/A |
| Equality | Structural (by value) | Identity (by process) | N/A |
| Use cases | Data structures, coordinates, money | Services, stateful entities, concurrent tasks | FFI namespaces, protocol providers, abstract bases |

**Class hierarchy:**
```text
ProtoObject (minimal — identity, DNU)
  └─ Object (protocol provider — reflection, equality, error handling)
       ├─ Symbol, Pid, Exception (primitives and runtime types)
       ├─ Value (immutable value objects — field:)
       │    ├─ Point, Color (value types)
       │    ├─ Number (abstract)
       │    │    └─ Integer, Float
       │    ├─ Collection(E) (abstract)
       │    │    ├─ Binary
       │    │    │    └─ String
       │    │    └─ Set(E), Bag(E), Queue(E), Interval
       │    └─ TestCase (BUnit test base)
       └─ Actor (process-based — state: + spawn)
            └─ Counter, Server (actors)
```

**Why this matters:**
- **Clarity**: The data keyword tells you the mutability contract — `field:` = fixed, `state:` = changeable — without looking up the class hierarchy
- **Safety**: Using the wrong keyword is a compile error, not a silent runtime footgun
- **Performance**: Value types avoid process overhead for simple data
- **BEAM alignment**: `field:` maps to Erlang maps, `state:` maps to gen_server state

### Object's Three Roles

`Object subclass:` cannot have instance data (`field:` or `state:` is a compile error). Object serves three purposes:

1. **Protocol provider** — common methods inherited by all Value and Actor subclasses: `isNil`, `respondsTo:`, `printString`, `hash`, `error:`, `yourself`, `show:`, `showCr:` (debug output to Transcript)
2. **FFI namespace** — zero-overhead class-method wrappers around Erlang modules and OTP primitives (e.g., `Json`, `System`, `File`). No instances, no process
3. **Abstract extension point** — framework contracts designed for subclassing, where subclasses define methods but hold no data (e.g., `Supervisor`, `DynamicSupervisor`)

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// FFI namespace — wraps Erlang modules as class methods
Object subclass: Json
  class parse: str => // ... Erlang FFI
  class stringify: obj => // ... Erlang FFI

// Abstract extension point — designed for subclassing
abstract Object subclass: Supervisor
  childSpecs => self subclassResponsibility
```

### Sendability Tiers (ADR 0103)

Because a BEAM send *copies* the term, whether a value survives crossing a
process boundary depends on its class kind. The type checker derives a
**sendability tier** for every inferred type and warns (advisory only, per ADR
0100) when a value's tier is too weak for the boundary it crosses. No new
annotations are required for the common case — the class kind *is* the
annotation.

| Tier | What it is | Boundary behaviour |
|---|---|---|
| `Sendable` | Value kinds, primitives, symbols, `Reference` | copies perfectly — always fine |
| `SendableRef` | Actor kinds and the builtin `Pid` | copies the reference; identity preserved (hover-visible; no v1 diagnostic) |
| `HandleScoped(#scope)` | Object kinds wrapping a scoped runtime handle | `#process` handles warn when sent; `#node` handles are silent in v1 |
| `Unknown` | `Dynamic` / untyped FFI / unclassified Object | silent (nothing to grade on) |

A `Value` composes structurally, inheriting the **weakest** tier of its fields,
and generic collections inherit their element tier (`List(Port)` is
`HandleScoped`). The builtin table classifies the canonical hazards directly:
`Pid` → `SendableRef`, `Port`/`FileHandle` → `HandleScoped(#process)`,
`Reference` → `Sendable`, `Subscription` → `HandleScoped(#node)`.

**Checked boundaries** (a `HandleScoped(#process)` value warns): actor message
arguments, `spawnWith:` initial-state maps, blocks sent to actors (including
`Timer every:do:` and postfix `!` casts), and Announcement payloads. Local
blocks (`do:`, `collect:`, `ifTrue:`) and self-sends do not warn.

#### Declaring handle scope

A user `Object subclass:` that wraps runtime state may declare its scope with a
class-side `handleScope:` clause. The value is symbol-valued and the set is
open (`#process` and `#node` ship first); undeclared Object kinds stay
`Unknown` (silent).

```beamtalk
// node-global handle: fine to send within the node, not across nodes
sealed typed Object subclass: MetricsTable
  handleScope: #node
```

`handleScope:` is only meaningful on `Object`-kind classes (a `Value`/`Actor`
declaration is an advisory no-op). A companion lint nudges FFI-wrapping
(`native:`) Object classes that carry instance behaviour but declare no scope.
Suppress a sendability finding with `@expect sendability`.

Header clauses are parsed in a fixed order — write them as:
`modifiers` → `Superclass subclass: Name(TypeParams)` → `native: module` →
`handleScope: #scope`. In particular `native:` must precede `handleScope:`;
reversing them (`handleScope: #process native: pb`) silently drops the
`native:` clause (it falls into the class body).

### Wrong Keyword Errors

The compiler enforces keyword/class-kind rules with clear error messages:

<!-- retired-syntax: shows compile errors for invalid class bodies on purpose -->
<!-- btskip: does not run as written: Use 'field:' for Value subclass 'BadValue' data declarations, not 'sta -->
```beamtalk
// state: on a Value — compile error
Value subclass: BadValue
  state: x = 0
// error: use 'field:' for Value subclass data declarations, not 'state:'

// field: on an Actor — compile error
Actor subclass: BadActor
  field: x = 0
// error: use 'state:' for Actor subclass data declarations, not 'field:'

// Any data declaration on an Object — compile error
Object subclass: BadObject
  state: x = 0
// error: Object subclass cannot have instance data declarations;
//   use 'Value subclass:' for immutable data or 'Actor subclass:' for mutable state
```

### Class Modifiers

Class definitions support optional modifier keywords before the superclass:

| Modifier | Meaning | Example |
|----------|---------|---------|
| `sealed` | Cannot be subclassed by user code | `sealed Object subclass: Stream` |
| `abstract` | Must be subclassed; cannot be instantiated directly | `abstract Object subclass: Supervisor` |
| `typed` | All fields and methods require type annotations (ADR 0025) | `typed Actor subclass: TypedAccount` |

Modifiers can be combined: `sealed typed Collection subclass: Array`.

Most stdlib classes are `sealed` — this prevents user code from subclassing built-in types like `Integer`, `String`, `Array`, `Result`, and `Stream`. If you need custom behaviour, compose with these types rather than subclassing them.

**Method-level `sealed`.** A `sealed` method cannot be overridden in a subclass. Write it only in a class that can be subclassed (an open or `abstract` class), where it protects one method of an otherwise extensible class: `sealed area => ...` or `class sealed make => ...`. Overriding one is a compile error wherever the superclass is defined: the same file, another file, or a package you depend on. The error names the class that seals the method. A `ClassBuilder` refuses it when the class is registered. If you reload a superclass with a newly sealed method while a loaded subclass overrides it, the reload succeeds, the running override keeps answering, and a warning names the subclass; the subclass does not compile again until the method is renamed or removed. In a `sealed` class that is not `abstract` it is redundant: the class cannot be subclassed, so none of its methods can be overridden. Every method of such a class counts as sealed whether or not it carries the keyword (class metadata, `beamtalk doc` and hover report it as sealed), and `beamtalk lint` reports the keyword as ``redundant `sealed` `` (suppress with `@expect lint`). An `abstract sealed` class (the stdlib's `Boolean`, which has the internal subclasses `True` and `False`) is exempt from both rules: only the methods that carry the keyword are sealed, and the lint stays quiet.

**Performance:** Sealed actor classes benefit from a direct-call optimization — self-sends within the class emit direct function calls instead of dynamic dispatch, since the compiler knows no subclass can override the method. This is automatic and requires no user intervention.

### Self-Sends and Overrides (BT-3666)

A `self` send is late-bound on the *receiver*, as in every Smalltalk: an inherited (or trait-flattened, ADR 0127) method that does `self foo` runs the `foo` of the receiver's class, so a subclass override is reached. This is what makes the template-method pattern work.

```beamtalk
Actor subclass: Report
  title -> String => "Report"
  render -> String => "== " ++ self title ++ " =="

Report subclass: SalesReport
  title -> String => "Sales"

// SalesReport spawn render  => "== Sales =="
```

This holds for instance-side sends on actors and value classes, for class-side sends (`class foo` / `self foo` inside a class method), and for a protocol's provided methods flattened into a class whose subclass overrides a required selector.

`super` is the exception by design — it is always bound to the superclass of the class that *contains* the method. A `sealed` class cannot be subclassed, so its instance-side self-sends are compiled as direct calls (no lookup); class-side self-sends take the guarded direct call described below, sealed or not. Inside a class method, `super foo` resolves against the superclass's *class* methods (the metaclass chain), not its instance methods, and the compiler checks it there: a selector only the superclass's instances understand is reported as not understood (BT-4001). The lookup starts at the superclass and never consults the sending class, so `super peek: x` reaches the superclass's `peek:`, never the sending class's own; a same-file `>>` method counts as one of its class's methods, so `super` finds a superclass method whether its class body or a same-file `>>` defined it. The superclass method runs with the live receiver. When no class method on the chain answers the selector, `self` and `super` sends from a class method fall through to the class object's own protocol (`Class` → `Behaviour` → …), exactly as an outside send to the class does: `self name`, `super name` and `super superclass` answer what `C name` and `C superclass` answer, for the receiving class (BT-4252).

Implementation notes: an actor self-send dispatches through the module named by the instance's own `'__class_mod__'` state key (a per-send map lookup); a class-side self-send to a selector the class defines, sealed or not, calls the compiled method directly when the receiver is the defining class and nothing shadows it (`beamtalk_class_dispatch:class_self_direct_ok/4`), and otherwise walks the class hierarchy from the receiving class (`beamtalk_class_dispatch:class_self_send/3`). A class-side self-send runs where its calling method runs: in the caller ([ADR 0142](ADR/0142-class-process-owns-only-class-state.md), [ADR 0153](ADR/0153-remove-class-variables.md)). Every path passes the real class reference as `self` (BT-4037 retired the old `nil`). Only `self foo` late-binds. A class literal always denotes that class: naming the class explicitly (`Base foo`) runs `Base`'s `foo` with `self` bound to `Base`, even inside a class method that a subclass `C` inherits and is running, exactly as the same send does from anywhere else and as in Smalltalk. So inside `foo`, `self name` answers `#Base`, and `Base new` builds a `Base`; `self` sends nested inside it late-bind from `Base`, not `C` ([BT-4317](https://linear.app/beamtalk/issue/BT-4317)). When the running receiver is `Base` itself, the send calls the method directly in the current process, behind the same guard; otherwise it is the ordinary class send to `Base`, in the same process. Nothing is threaded through class-side self-sends. A selector declared `class sealed` cannot be overridden; its sends compile to the same guarded direct call as any other own selector.

**Cost:** every non-sealed actor self-send does a `maps:get('__class_mod__', State, Module)` lookup (tens of nanoseconds). A class-side `self foo` is a guarded direct call, sealed or not: when the receiver is the defining class itself and no runtime-installed method (ADR 0084) shadows `foo`, it calls the compiled `class_foo` directly after one `persistent_term` read of the shadow flag (`class_self_direct_ok/4`); when the receiver is a subclass it walks the class hierarchy (microseconds). Sealing the class or the selector no longer changes this (ADR 0142).

### Value subclass: in Depth

`Value subclass:` defines an immutable value object. All slots are set at construction time; there is no mutation.

#### Construction forms

Three forms create instances — all produce equivalent results:

```beamtalk
// 1. new — all slots get their declared defaults
p := Point new                       // => Point(0, 0)

// 2. new: — provide a map of slot values; missing keys keep defaults
p := Point new: #{#x => 3, #y => 4}  // => Point(3, 4)

// 3. Keyword constructor — auto-generated from slot names
p := Point x: 3 y: 4                 // => Point(3, 4)
```

The keyword constructor form (`Point x: 3 y: 4`) is preferred for readability. The argument order follows the order the slots were declared.

The compiler checks a literal map given to `new:` like the keyword form: a key that names no field, a missing field without a default, and a value that doesn't fit the field's declared type are reported. A map that comes in through a variable is not checked. A key that names no field is reported only when the class is written by name (`Mouse new: ...`, not `self new: ...`) and has fields.

```beamtalk
Value subclass: Mouse
  field: name :: String

Mouse new: #{#name => "Tilly"}       // => _
// Mouse new: #{#name => 5}          // ⚠️ Field 'name' of 'new:' on Mouse expects String, got Integer
```

#### with*: functional setters

Each slot automatically gets a `with<SlotName>:` method that returns a **new instance** with that slot changed. The original object is unchanged.

```beamtalk
p  := Point x: 1 y: 2
p2 := p withX: 10       // new object: x=10, y=2
p  x                     // => 1  // original unchanged
p2 x                     // => 10
p2 y                     // => 2

// Chaining
p3 := (Point new withX: 5) withY: 7   // x=5, y=7
p4 := Point new withX: 5 |> withY: 7  // the same, as a pipeline
```

Chain `with*:` setters by nesting or with a [pipeline](#pipelines--adr-0145)
(`|>`), not with a cascade: `p withX: 5; withY: 7` sends both messages to `p`
and keeps only the last update (see [Cascades](#cascades)).

The `with<SlotName>:` selector is built by uppercasing only the *first* letter of the slot name. Two slots whose names differ only by the case of their first letter (e.g. `x` and `X`) would generate the same setter selector — this is a compile error:

```beamtalk
// Compile error — rejected before the code runs:
// Value subclass: Weird
//   field: x = 0
//   field: X = 0   ← error: both `x` and `X` produce the setter `withX:`
```

#### Immutability enforcement

Direct slot mutation is illegal in value types:

- **Compile-time:** `self.x := newX` inside a `Value subclass:` method is a compile error (`Cannot assign to slot`).
- **Runtime:** `fieldAt:put:` raises `immutable_value` (use `with*:` instead).

<!-- btskip: does not run as written: Cannot call 'fieldAt:put:' on Point (immutable value) -->
```beamtalk
// Compile error — rejected before the code runs:
// Value subclass: BadPoint
//   field: x = 0
//   badSetX: v => self.x := v   ← error: Cannot assign to slot

// Runtime error:
p := Point x: 1 y: 2
p fieldAt: #x put: 99   // raises: immutable_value
```

#### No `-> Nil` methods

A value method answers something: it cannot change its receiver, so one declared
`-> Nil` could only be there for a side effect, and is a compile error:

```text
method `log:` returns Nil on a Value type — Value types should not have
side-effecting void methods; consider `Object subclass:` instead
```

A method that may have no answer declares a union (`-> String | Nil`), and one
that works through effects belongs on an `Object subclass:`. Exempt are
class-side methods, `subclassResponsibility` placeholders, methods taking a
`Block` (the block has the effects) and `TestCase` subclasses
([ADR 0042](ADR/0042-immutable-value-objects-actor-mutable-state.md)).

#### Value equality

Value objects compare by **structural equality**: two objects with the same class and the same slot values are equal (`==`).

```beamtalk
p1 := Point x: 3 y: 4
p2 := Point x: 3 y: 4
p1 == p2    // => true

p3 := Point x: 9 y: 9
p1 == p3    // => false

// with*: result equals a freshly constructed object
(p1 withX: 10) == (Point x: 10 y: 4)   // => true
```

This compares the **representation**, and cannot be changed: the equality operators are not overridable (see [Equality operators cannot be overridden](#equality-operators-cannot-be-overridden)). A value type whose logical value differs from its stored form — one that is not canonicalised, or that carries a field outside its identity — should override `equals:` and say so in its class documentation.

A `Value` built before a [hot reload](beamtalk-tooling.md#values-built-before-a-reload) changed its class's fields is read in the new shape, but compares and hashes by the fields it was built with.

#### Value objects in collections

Value objects work seamlessly with all collection methods:

```beamtalk
points := #((Point x: 1 y: 1), (Point x: 2 y: 2), (Point x: 3 y: 3))

// collect: transforms elements
points collect: [:p | p x]           // => #(1, 2, 3)

// select: filters elements
points select: [:p | p x > 1]        // => #(Point(2, 2), Point(3, 3))

// inject:into: folds
points inject: 0 into: [:sum :p | sum + p x]   // => 6
```

#### Reflection

```beamtalk
p := Point x: 3 y: 4
p fieldAt: #x          // => 3
p fieldAt: #y          // => 4
p fieldNames size      // => 2  // contains #x and #y; order is not guaranteed
p class                // => Point
Point superclass       // => Value

// Full chain from self up to (and including) Object (or Object class for metaclass receivers)
Counter superclassChain        // => #(Counter, Actor, Object)
Object superclassChain         // => #(Object)
Counter class superclassChain  // => #(Counter class, Actor class, Object class)
```

`liveName` answers a class's registered name, or `nil` once the class has been removed or renamed (BT-6291). Unlike `name`, it does not raise `class_not_found` for such a class. A metaclass answers its class's name, without ` class`.

```beamtalk
Integer liveName        // => #Integer
Integer class liveName  // => #Integer
```

Class objects order by name (BT-6521). `<`, `<=`, `>` and `>=` on a class or metaclass compare `name`, so `Beamtalk allClasses sort` answers the classes in name order. A metaclass sorts by its own name (`Integer class`), just after its class. For live classes the operators agree with `==` and `hash`: two class objects have equal names only when they are the same class. `sort`, `max` and `min` on elements that do not understand their ordering selector (`<` for `sort` and `min`, `>` for `max`) raise `does_not_understand` with a hint that names the operation and the fix: use `sort:` with a comparison block.

```beamtalk
Integer < String          // => true
Integer <= Integer        // => true
String > Integer          // => true
```

### Message Sends

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Unary message
counter increment

// Binary message (standard math precedence: 2 + 3 * 4 = 14)
2 + 3 * 4

// Keyword message
dict at: #name put: "hello"

// Cascade - multiple messages to same receiver
Transcript show: "Hello"; cr; show: "World"

// Pipeline - each message to the previous result
(Point x: 1 y: 2) withX: 5 |> withY: 10
```

### Cascades

A cascade sends every message to the **same receiver** and answers the last
message's result:

```beamtalk
Transcript show: "Hello"; cr; show: "World"
// ≡  Transcript show: "Hello".  Transcript cr.  Transcript show: "World"
```

The cascade's receiver is the receiver of its first message, and `;` fans out
to it whatever it is: an actor, a value, a class, an Erlang term or a
`Dynamic` value. That is the right meaning for anything whose messages act on
the receiver in place, such as an actor, a `ClassBuilder`, an `Ets` table or
`Transcript`.

### Showing an actor on the Transcript

`Transcript show:`, `showCr:` and the console render an actor the way
`displayString`, string interpolation and the REPL do (ADR 0094,
[BT-5894](https://linear.app/beamtalk/issue/BT-5894)): through its
`printString`, so an override is shown, also when the actor is nested in a
collection.

- An actor with no override shows `Actor(Class, pid)`.
- A `printString` that raises, answers a non-String, or does not answer in
  time, a dead actor, and an exhausted budget all show `Actor(Class, pid)`.
  The Transcript never hangs on them.
- All actors in one `show:` share a single 250 ms budget; once spent, the
  remaining actors show the label without being messaged.
- `Transcript show: self` inside the actor's own method runs the override
  in-process on the current state. It sends nothing, so it cannot deadlock.
  That in-process override is the actor's own code and is not time-limited.

The rule lives in `beamtalk_actor_print`, shared with the REPL result encoder.

Each cascade part after a `;` is exactly one message. A further message on the
same line, as in `x foo; size reversed`, is a parse error rather than a send to
`size`'s result: write `(x size) reversed`, or put the next statement on a new
line ([BT-4508](https://linear.app/beamtalk/issue/BT-4508)).

**A cascade on a value drops every update but the last.** A value's "update"
messages (`with*:` setters, `Dictionary at:put:`, `Integer max:`) answer a new
value and leave the receiver alone. A cascade sends the next message to the
original receiver, not to that new value, so the earlier results are thrown
away:

```beamtalk
p := Point x: 1 y: 2
p withX: 5; withY: 10      // => Point(1, 10)  // the withX: result was dropped
p withX: 5 |> withY: 10    // => Point(5, 10)  // the pipeline sends withY: to the copy
```

To chain messages on the previous result, use a [pipeline](#pipelines--adr-0145)
(`|>`), the nested form `(p withX: 5) withY: 10`, or temp locals.

The compiler warns about this shape with **`cascade-drops-update`**
([ADR 0145](ADR/0145-cascade-pipeline-semantics.md) § 3), at each dropped
message:

```text
warning: the result of `withX:` is discarded
  note: `Point` is a value: `withX:` answers a new value and leaves the receiver
        unchanged, and a cascade sends `withY:` to the receiver, not to that result
  help: to send `withY:` to the result, use a pipeline: `p withX: … |> withY: …`
```

It fires only when all of these hold:

- the cascade's receiver is statically typed as a value class (a
  `Value subclass:` or a built-in value such as `Integer`, `String`, `List`
  or `Dictionary`);
- a message before the last one resolves to a method defined on a value
  class, not on `Object`;
- that method's declared return type is `Self` or its defining class (type
  arguments ignored), so it answers an updated copy.

`Dynamic` and union-typed receivers, actors, `Object` instances, messages that
answer some other type (`printString`, `size`) and methods inherited from
`Object` (`yourself`, `show:`) stay silent. REPL bindings carry no static
type, so a cascade on a REPL variable does not warn; the same cascade inside a
method with a typed parameter does. When the next message is binary, the help
suggests the nested form instead, because a pipeline stage cannot start with a
binary message.

A cascade that fans out on a value on purpose (for a side effect of each
message) can keep its meaning: silence one with `@expect cascade_drops_update`
on the statement, or a whole package with `cascade-drops-update = "off"` under
`[diagnostics]` in `beamtalk.toml`:

<!-- btskip: shows `@expect` directives, which need an enclosing method -->
```beamtalk
@expect cascade_drops_update
0 max: 1; max: 2
```

The same bug without a cascade is a statement whose copy nobody uses. A
non-final statement that is a plain send on a value receiver answering an
updated copy (`p withX: 5.` on its own line) leaves `p` unchanged, so the
**`discarded-update`** warning flags it with the same predicate
(BT-4522): ``the result of `withX:` is discarded``, with the help "assign the
result (`p := p withX: …`) or chain with `|>`" (a receiver that cannot be
reassigned, such as `self`, gets "use the result (assign it, return it, or pass it on)"). The last statement of a
body or block is its value and is never flagged, nor is a send whose result is
used (assigned, passed, returned, or the receiver of another send). A
pipeline statement is flagged once, at its last stage. A cascade statement
keeps `cascade-drops-update`, so no span is reported twice. Binary sends
are flagged too, except pure ones such as `n + 1.` on plain operands, which
keep the `effect_free` lint. An operator, `min:` or `max:` sent to a number stays silent when it
may run a user class's method: the receiver is a `Number`, or nothing says that the argument is
a built-in number (`n + u.`). `Dynamic` and union receivers, actors and
non-value classes stay silent. A method whose body answers its own receiver
on every path (BT-4739) is not an update either: a value cannot mutate itself
(`TestCase` can assign its own slots, so a body with `self.x := …` always
counts as an update), so `store: v`, `send: data` or `checkHeaders: h` that ends in `self` (or
`^ self`) works through a side effect or only to raise, and a call to it is
never flagged unless a subclass override supplies the same selector with a body that does not answer its receiver: the call may then reach an update, so it warns (BT-4788). Every `^` in such a body must return `self` or raise
(`^ self error: "…"`). A method that ends in a new value (`self withX: 1`),
has a `^` that answers something else, or is a bare `@primitive` still counts
as an update. To discard a result on purpose, assign it to an
underscore-prefixed local (`_ := p withX: 3.`); an assigned result is never
flagged. Silence one with `@expect discarded_update`,
or a package with `discarded-update = "off"` under `[diagnostics]`.

### Pipelines (`|>`) (ADR 0145)

The pipeline operator `|>` sends each message to the **previous result**.
`recv m1 |> m2 |> m3` is exactly `((recv m1) m2) m3`, and is defined by that
rewrite: there is no new runtime behaviour, the compiler sees the nested
sends, and it works the same on values, actors and `Dynamic` receivers. It is
the chaining counterpart of the cascade's fan-out
([ADR 0145](ADR/0145-cascade-pipeline-semantics.md)):

```beamtalk
p := Point x: 1 y: 2
p withX: 5 |> withY: 10            // => Point(5, 10)  // same as (p withX: 5) withY: 10

// Collection pipelines
#(1, 2, 3, 4) select: [:x | x isEven]
  |> collect: [:x | x * 10]
  |> inject: 0 into: [:sum :x | sum + x]   // => 60

// Mixed unary and keyword stages
#{#b => 2, #a => 1} |> keys sort |> at: 1   // => #a
```

A deep chain of functional updates no longer needs nested parentheses:

<!-- btskip: method-body code shown outside a method -->
```beamtalk
// Before
self store: ((((st withWebsock: websock)
  withWebsockState: websock)
  withWebsocketOptions: opts)
  withRespState: #upgraded)

// After
self store: (st withWebsock: websock
  |> withWebsockState: websock
  |> withWebsocketOptions: opts
  |> withRespState: #upgraded)
```

#### Stages

The part before the first `|>` is an ordinary expression (`recv m1`, or just
`recv`: `st |> withX: 1` is `st withX: 1`). Each stage after a `|>` runs up to
the next `|>` or the end of the expression, and is parsed as an ordinary
keyword expression whose receiver is the previous stage's value:

```text
stage := unary-message+ binary-tail? keyword-message? | keyword-message
```

So a stage is a whole message chain, not one message. Each one means exactly
what the same text means with the previous value written in front of it:

| Stage | Means |
|---|---|
| `x \|> keys sort` | `(x keys) sort` |
| `x \|> sort at: 1` | `(x sort) at: 1` |
| `x \|> size + 1` | `(x size) + 1` |
| `x \|> inject: 0 into: [...]` | `x inject: 0 into: [...]` |

This differs from a cascade part, which is a single message. `|>` binds looser
than keyword messages, like `;`. A stage the previous result does not
understand raises `does_not_understand`, exactly as the nested form would, and
the type checker reports it at that stage. Reflected source
(`(MyClass >> #sel) source`) and `beamtalk fmt` keep the `|>` as written.

#### Where `|>` is allowed

A pipeline may appear anywhere a full keyword expression parses: a statement,
the right-hand side of an assignment, a `^` value, inside parentheses (and so
in a block body), in string interpolation
(`"total: {orders select: [...] |> size}"`), in a `match:` arm body, in a map
value, and in a list, array or tuple literal element.

The one place that needs parentheses is a **keyword argument**, which is parsed
at binary level for every keyword message:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
d at: #k put: (p withX: 1 |> withY: 2)   // the pipeline is the argument
d at: #k put: p |> withY: 2               // sends withY: to the result of at:put:
```

Map keys also need parentheses, as they do for any keyword message.

#### Errors

| Code | Error |
|---|---|
| `p withX: 5 \|> withY: 10; withZ: 3` | cannot mix cascade `;` and pipeline `\|>` in one expression; parenthesise the part you mean |
| `p withX: 5 \|>` (end of input) | expected a message after `\|>` |
| `p withX: 5 \|> 10` | expected a message after `\|>`, with the hint "`\|>` sends a message to the previous result; it does not apply a function" |
| `d at: #k \|> + 1` | a pipeline stage cannot start with a binary message; write `(…) + …` |
| `p withX: 5 \|> withY: 10!` | Cast (!) has no return value and cannot be used in an expression, with the hint "bind the pipeline's result to a local, then cast to it on the next line" |
| `x := 1. \|> negated` (a `\|>` where a statement starts, or a leading-`\|>` line typed on its own at the REPL) | a statement cannot start with `\|>` |

- **`;` and `|>` do not mix** without parentheses, because both readings are
  plausible. Write `(a m1 |> m2) m3; m4`, or bind the pipeline to a local.
- **A stage cannot start with a binary message** (`+`, `->`, `>>`). Unary
  binds tighter than binary, so `|> size + 1` already chains; for a binary
  send to a keyword stage's result, parenthesise the left side:
  `(d at: #k) + 1`.
- **A pipeline cannot end in `!`**, just as a cascade cannot.
- **`|>` is not a selector.** It cannot be defined as a method. `| >` with a
  space is a `|` followed by a binary `>`.

#### Layout and the REPL

In a source file a line that **starts** with `|>` continues the expression
above, by the same rule that lets a line starting with a keyword part continue
(see [Splitting a Message Send Across Lines](#splitting-a-message-send-across-lines)):
`|>` can never begin a statement, so the continuation is unambiguous.

In the REPL the line above is already complete, and runs, when you press
Enter. So at the REPL, either end each line with `|>` (a line that ends in
`|>` is incomplete, and the REPL waits for the next line), or wrap the whole
pipeline in parentheses:

```text
> #(3, 1, 2) |>
..>   sort |>
..>   at: 1
// => 1
> (#(3, 1, 2)
..>   |> sort
..>   |> at: 1)
// => 1
```

A leading-`|>` line typed on its own at the REPL is the error "a statement
cannot start with `|>`", with a hint that says to do one of these instead.

#### For Elixir and Gleam users

The value on the left flows into the step on the right, as in Elixir and
Gleam. The one difference is where it lands: in Elixir and Gleam it becomes
the first argument of a function; in Beamtalk it becomes the **receiver of a
message**. A Smalltalk receiver sits where an Elixir first argument sits, so
the shapes line up one for one (each row is a separate stage, not one chain):

| Elixir | Gleam | Beamtalk |
|---|---|---|
| `orders \|> Enum.filter(&paid?/1)` | `orders \|> list.filter(is_paid)` | `orders select: [:o \| o isPaid]` |
| `\|> Enum.map(& &1.amount)` | `\|> list.map(fn(o) { o.amount })` | `\|> collect: [:o \| o amount]` |
| `\|> Enum.sum()` | `\|> int.sum` | `\|> sum` |
| `\|> Map.put(:a, 1)` | `\|> dict.insert("a", 1)` | `\|> at: #a put: 1` |

The function name (`Enum.map`) becomes a selector on the value (`collect:`),
and the module disappears because the value's class decides which method runs.
Idiomatic Beamtalk does not pipe the head: `orders select: …` already sends to
`orders`, and Elixir needs `orders |> Enum.filter(…)` only because
`Enum.filter` is a function. There is no capture syntax (Elixir's `&`, Gleam's
`_`) for putting the value anywhere but the receiver; when it must be an
argument, use `then:`, a temp local or the nested form.

#### `then:` — the value as an argument

`Object >> then: aBlock` answers `aBlock value: self`, named after Elixir's
`Kernel.then/2`. It puts the piped value somewhere other than the receiver of
the next message:

```beamtalk
3 then: [:x | x * x]                                     // => 9
#(1, 2, 3) collect: [:x | x * 2] |> then: [:xs | xs size * 10]   // => 30
#(2, 4, 6) |> then: [:xs | xs inject: 0 into: [:a :b | a + b]] |> printString   // => "12"
```

It is an ordinary message, so it also works without `|>`. Put `|>` in front of
a `then:` that follows a keyword message: `xs inject: 0 into: [...] then: [...]`
is one `inject:into:then:` send. Unlike `ifNotNil:`, `then:` is not inlined by
the compiler, and it is not `sealed`. That has these consequences:

- **Types.** Its `aBlock` parameter is deliberately untyped, so a class with
  its own `then:` (a promise, a parser combinator's `then: next :: Parser`)
  overrides it without an override-compatibility warning. The type checker
  does not read that signature for a literal block: it types the block's
  parameter as the receiver's type and answers the block's result type, so a
  pipeline after `then:` keeps its types and completion.
- **A class's own `then:` wins.** A promise type that defines `then:` keeps
  its meaning.
- **Captured locals.** A block passed to `then:` that assigns a captured local
  is an escaping block ([ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md)), a
  compile error: "`t` is assigned in a block passed to `then:`, which is not a
  construct the compiler threads it through". Bind the result to a temp local
  instead (`total := 3 then: [:x | x + 1]`). Reading a captured local is fine.
- **Actors.** On an actor receiver `then:` is a synchronous call and the block
  runs in the **actor's** process, not the caller's. A block that sends back to
  the calling actor fails with `deadlock_detected` or a call timeout. A send to
  the block's argument (the actor itself) is a self-send in the actor's own
  process and answers. To run the block in the caller, as Elixir's `then`
  always does, bind the value to a temp local and use it directly.
- **Classes.** A class method runs in the caller, a constructor included
  ([ADR 0142](ADR/0142-class-process-owns-only-class-state.md),
  [ADR 0167](ADR/0167-remove-the-per-class-process.md)), and so does a block
  passed to it.
- **Proxies.** `TimeoutProxy` forwards `then:` to its target, so the target's
  own `then:` runs if it has one, and a block that sends back to the proxy
  from the target's process can deadlock or time out. A proxy that forwards
  through `doesNotUnderstand:args:` alone (such as the `TransparentProxy` example)
  answers `then:` itself, with the proxy as the block's argument, unless it
  forwards `then:` explicitly.

### Message Precedence (high to low)
1. Unary messages: `3 factorial`
2. Binary messages: `3 + 4` (with standard math precedence within binary)
3. Keyword messages: `dict at: #name`

Parentheses around a send's receiver or argument only group: when they are
redundant they mean nothing, so `(self) foo`, `(MyClass) + 1` and
`xs do: ([:x | t := t + x])` compile and run exactly like `self foo`,
`MyClass + 1` and `xs do: [:x | t := t + x]`: the compiled behaviour is the
same with or without them. Reflected method source
(`(MyClass >> #sel) source`) is the text as written and keeps them — a method
written `summed: a => (a * 2) + 1` reflects as exactly that — so the IDE method
editor shows what is on disk. Source files are never rewritten to drop them:
`beamtalk fmt`, and a workspace flush of a method edited in the REPL or IDE,
keep the parentheses as written.

The exception is `super`, which is not a value: it only names where a send's
method lookup starts, so it is valid only as the direct receiver of a message
(`super printString`, `super at: 1 put: x`, `(super printString) size`). Every
other use is a compile error inside a method body, instance or class side:
`(super) printString`, `x := super`, `^ super`, `super` as an argument or a
collection element, `super.count` (fields are read through `self`), and a
cascade on `super` (`super a; b`; send each message to `super` separately). To
use the receiver itself as a value, write `self`
([BT-4251](https://linear.app/beamtalk/issue/BT-4251),
[BT-4258](https://linear.app/beamtalk/issue/BT-4258)). A cast to `super`
(`super foo!`) is a compile error too: `super` runs the parent class's method
in the current process, synchronously, so there is no mailbox to post to. Send
it without `!`, or cast to `self` (`self foo!`)
([BT-4318](https://linear.app/beamtalk/issue/BT-4318)).

### Splitting a Message Send Across Lines

A newline acts as a statement separator (see "Core Syntax" above), so whether
a message send can be split across lines — receiver on one line, message on
the next — depends on whether the following line could validly begin a *new*
statement on its own:

<!-- btskip: syntax sketch, not a complete evaluable program -->
```beamtalk
// Keyword messages split fine: a bare keyword part (`inject:`) can never
// start a statement on its own, so it unambiguously continues the receiver
// above, no matter how it's indented.
result := #(1, 2, 3)
  inject: 0
  into: [:a :b | a + b]

// A unary selector chained after something else on the same line also
// splits fine, because only the *continuation* keyword moves to its own line:
result := "abc" asList
  collect: [:ch | ch uppercase]
```

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// A unary selector alone on its own line, immediately after its intended
// receiver, does NOT continue it — it parses as a new statement instead:
result := "abc"
  asList        // parsed as its own statement, not `"abc" asList`
```

This is intentional, not a bug: a bare identifier like `asList` is itself a
valid statement (e.g. a variable reference), so the parser cannot safely
rejoin it with the line above without risking silently swallowing a genuinely
separate statement that happens to start with a unary-looking name. Keyword
parts don't have this ambiguity — `bar:` alone can never be a complete
statement — which is why only keyword-message continuation is safe to infer
automatically.

**Keep a unary selector on the same line as its receiver.** If the identifier
that follows fails to resolve, the diagnostic hints at this — join the two
lines instead of chasing a phantom spelling mistake.

### Binary Operators

Binary operators follow standard math precedence (highest to lowest):

#### Exponentiation (highest precedence)
- `**` - Power: `2 ** 10` → `1024` (right-associative)

#### Multiplicative
- `*` - Multiplication: `3 * 4` → `12`
- `/` - Division: `10 / 2` → `5.0` (`/` always answers a Float)
- `%` - Modulo/Remainder of two Integers: `17 % 5` → `2`

#### Additive
- `+` - Addition: `3 + 4` → `7`
- `-` - Subtraction: `10 - 3` → `7`
- `++` - Concatenation of two Strings or two Lists: `"Hello" ++ " World"` → `"Hello World"`; a class can define its own (see [Overloading `++`](#overloading-))

##### The type of a number operation

A declared return type cannot depend on the argument, so the type checker has one rule for a message between two numbers. `+ - *` compute their result from both operands, and `min:` / `max:` answer one of them:

| Operands | `+ - *` | `min:` `max:` |
|---|---|---|
| `Integer` and `Integer` | `Integer` | `Integer` |
| `Integer` and `Float` | `Float` | `Integer \| Float` |
| `Float` and `Float` | `Float` | `Float` |
| `Number` and `Float` | `Float` | `Number` |
| `Number` and `Integer` or `Number` | `Number` | `Number` |

So a method declared `-> Integer` may answer `3 max: 5` but not `3 + 2.5`, nor `3 + n` with `n :: Number`. `/` always answers a `Float` for an `Integer` or `Float` receiver. A `Character` counts as an `Integer`, and a union operand gives the union over its members.

- A `Dynamic` argument says nothing, so the send has its declared type: `3 + x` is an `Integer`, `3 max: x` a `Number`.
- An argument that is not a number makes `+ - * /` answer the declared type of its reflected method, described next. `min:` and `max:` keep their declared `Number`.
- A class that overrides one of these methods keeps the type it declares, when the receiver's static type is that class. A receiver known only as a `Number` is taken to be an `Integer` or a `Float`, so `n + 2.5` is a `Float` even if `n` holds a user subclass of `Number` at run time.

Every other number method has the type it declares. `**` and `raisedTo:` on an `Integer` stay `Number`, because `2 ** -1` is the `Float` `0.5`.

##### Number-on-the-left coercion (`plusFromNumber:` etc.)

`+ - * /` are receiver-dispatched messages, so a value type can overload them as the receiver — `aVector + 5` works because `Vector` defines `+`. That says nothing about `5 + aVector`: a numeric literal (or other statically-numeric receiver) on the **left**, with a non-numeric value type on the right. For that shape, Beamtalk dispatches to a **reflected method** on the right operand instead of crashing, named by a `<verb>FromNumber:` convention:

| Operator | Reflected method |
|---|---|
| `+` | `plusFromNumber:` |
| `-` | `minusFromNumber:` |
| `*` | `timesFromNumber:` |
| `/` | `divFromNumber:` |
| `<` | `lessThanFromNumber:` |
| `<=` | `lessOrEqualFromNumber:` |
| `>` | `greaterThanFromNumber:` |
| `>=` | `greaterOrEqualFromNumber:` |

The four comparison selectors follow the same convention with their own guidance (see [Comparison](#comparison) below). A value type opts in per operator by declaring the method it wants to support, alongside its ordinary receiver-dispatch operators:

```beamtalk
Value subclass: Vector
  field: components :: List = #()

  + other :: Number -> Vector => Vector components: (self.components collect: [:c | c + other])
  - other :: Number -> Vector => Vector components: (self.components collect: [:c | c - other])

  plusFromNumber:  n :: Number -> Vector => Vector components: (self.components collect: [:c | n + c])
  timesFromNumber: n :: Number -> Vector => Vector components: (self.components collect: [:c | n * c])
  minusFromNumber: n :: Number -> Vector => Vector components: (self.components collect: [:c | n - c])
```

```beamtalk
aVector := Vector components: #(1, 2, 3)
aVector + 5   // => Vector(components: #(6, 7, 8))  // receiver-dispatch `+`, unchanged
5 + aVector   // => Vector(components: #(6, 7, 8))  // dispatches to `aVector plusFromNumber: 5`
```

**Operand order matters — easy to get backwards for a non-commutative operator.** The reflected method's *receiver* (`self`) is the value that was on the **right** of the original expression; its *parameter* is the value that was on the **left**. `5 - aVector` sends `aVector minusFromNumber: 5`, computing `n - self` (`5` minus each component) — not `self - n`. `aVector - 5` (ordinary receiver-dispatch `-`, unchanged) computes the opposite: each component minus `5`. These are genuinely different computations, not the same subtraction read backwards:

```beamtalk
aVector := Vector components: #(1, 2, 3)
aVector - 5   // => Vector(components: #(-4, -3, -2))  // each component minus 5 (self - n)
5 - aVector   // => Vector(components: #(4, 3, 2))  // 5 minus each component (n - self)
```

**When an operator doesn't apply, implement it anyway — to reject with intent.** Not every reflected operator makes sense for every type: `5 / aVector` ("a number divided by a vector") rarely has an obvious meaning the way `5 * aVector` (scale) does, and a point-like type (e.g. `Temperature`) may sensibly support `+` but not `*`. Omitting the method leaves `does_not_understand` to fire on a selector — `divFromNumber:` — that the caller never typed, which is harder to connect back to their own `5 / aVector` than an ordinary DNU is. Implementing the method anyway, with a body that rejects explicitly, is better:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
divFromNumber: n :: Number -> Vector =>
  self error: "Cannot divide a number by a Vector — did you mean (aVector / n)?"
```

A type author who commits to number-on-the-left arithmetic at all typically implements all four reflected methods — some as real arithmetic, the rest as deliberate rejections — not a variable subset.

**Missing hook: `does_not_understand`, with a hint.** A type that implements no reflected method at all still fails safely — `5 + aThing` raises an ordinary `does_not_understand` rather than crashing with a raw BEAM `badarith`. Because `plusFromNumber:` is a selector *synthesized* by this mechanism rather than one the caller ever typed, the error carries an added hint naming the original operator:

```beamtalk
5 + "not a vector"
// => ERROR: String does not understand 'plusFromNumber:'
// => ERROR: '+' cannot combine a number with String — the right operand must be a number, or a value whose class implements 'plusFromNumber:'
```

This is receiver-dispatch's mirror image, not a new arithmetic mechanism: no `generality`/coercion tower, no `perform:`-based reflective retry — each reflected method is an ordinary, fully-typed method, so static typing (covariant-return refinement) and compile-time DNU checking work on it exactly as they do on `+`/`-`/`*`/`/` themselves. A type that never implements number-on-the-left arithmetic pays no cost for it: a statically-typed call site (`total + delta`, both operands' types known at compile time) compiles to the identical bare arithmetic instruction whether or not this mechanism exists. The comparison operators (`< > <= >=`) take the same convention, with their hooks above; see [Comparison](#comparison). See [ADR 0116](ADR/0116-number-on-the-left-arithmetic-coercion.md) for the full double-dispatch design, the rejected alternatives (a Smalltalk-style `generality` tower, `perform:`-based retry), and the zero-cost measurement for the statically-typed case.

##### Overloading `++`

`++` is a message to its receiver, like `+ - * /`. `String` and `List` define it (sealed, and compiled in place), and a class of your own can define it too, on the instance or the class side. The receiver decides at run time, so it does not matter whether its type is known. In a chain, the answer of each step is the receiver of the next:

```beamtalk
Value subclass: Route
  field: stops :: List = #()

  ++ stop -> Route => Route stops: (self.stops add: stop)
```

```beamtalk
aRoute := Route stops: #("Oslo")
aRoute ++ "Bergen" ++ "Voss"   // => Route(stops: #("Oslo", "Bergen", "Voss"))
"a" ++ "b" ++ "c"              // => "abc"
```

A receiver whose class has no `++` raises `does_not_understand`, with a hint on how to make text of it. That includes `nil`, a number, a `Symbol` and a raw `Binary`:

```beamtalk
nothing := nil
nothing ++ "x"   // => ERROR: UndefinedObject does not understand '++'
```

A `String` or `List` on the left takes only its own kind on the right: `"a" ++ aRoute` raises a `type_error`, and there is no reflected method for it.

##### Defining a selector the compiler compiles in place

The compiler compiles some messages in place for the built-in classes: `+ - * /`, `%`, `**`, `++`, the comparisons, `>>`, `ifTrue:`, `whileTrue:`, `repeat`, `value`, `do:`, `inject:into:` and the other collection messages. That is only a faster way to run the built-in method. It applies where the receiver's type is known or has been tested; any other receiver is sent the message, so a class may define these selectors like any other. The same holds for `->`, which no built-in class defines:

```beamtalk
Value subclass: Angle
  field: degrees :: Integer = 0

  % other :: Integer -> Angle => Angle degrees: self.degrees % other
  -> other -> List => #(self.degrees, other)
```

```beamtalk
anAngle := Angle degrees: 370
anAngle % 360         // => Angle(degrees: 10)
anAngle -> "north"    // => #(370, "north")
2.5 % 2               // => ERROR: Float does not understand '%'
```

The exceptions are the equality operators (a compile error to define, [see below](#equality-operators-cannot-be-overridden)), the `nil` tests (`isNil`, `notNil`, `ifNil:`, `ifNotNil:` and their two-armed forms), `class`, `perform:withArguments:timeout:`, and `self error:`: these are compiled in place for every receiver, and a class's own method is not called.

Two limits apply to a block literal passed to such a selector. It must take as many parameters as the built-in method gives it, whatever the receiver is: `r select: [1]` and `r inject: 0 into: [:x | x]` are compile errors. And a block that assigns a captured variable, passed to a collection message other than `do:`, raises `stateful_block_dispatch` if the receiver's class defines its own `inject:into:` or another of these messages.

#### Comparison
- `<` - Less than: `3 < 5` → `true`
- `>` - Greater than: `5 > 3` → `true`
- `<=` - Less than or equal: `3 <= 3` → `true`
- `>=` - Greater than or equal: `5 >= 3` → `true`

Comparisons are messages sent to the **receiver**, which decides. `Integer`, `Float`, `Character`, `String` and `Symbol` define them (numbers numerically, characters by codepoint, strings and symbols by codepoint, lexicographically); a value type can define its own (`aMoney < bMoney` reaches `Money>><`). A receiver whose class defines no ordering raises `does_not_understand` — including the non-object primitives `nil`, `true`/`false`, lists and tuples, and a raw `Binary` (a bare BEAM binary; a `String` is the tagged string term at run time, so it reaches `String>><`, BT-5261):

```beamtalk
#apple < #banana   // => true
x := nil
x < 5              // => ERROR: UndefinedObject does not understand '<'
```

This holds however the receiver is typed: an untyped local or parameter, an `:: Integer | Nil` field that holds `nil`, or an `:: Integer` parameter or field that was handed a wrong value. A declared type is not enforced at run time (a `Dynamic` argument, an FFI result or a cast can violate it), and the BEAM's `<` is a total order that never raises, so trusting a declaration would answer `nil > 10` with `true`. Only a receiver whose kind the compiler *proves* (a literal, `self` in `Integer`/`Float`/`Character`/`String`) compiles to the bare comparison instruction. Every other receiver is checked at run time with one inline type test: a `:: Integer`-style or `:: String` parameter or field is tested for its declared kind, anything else for a number or character. A receiver that fails the test is sent the operator as a message, so it raises `does_not_understand` (or reaches its own overload). There is no "total order over every value" to fall back on.

`==`, `=:=`, `/=` and `=/=` are unaffected: Erlang equality never term-orders, so a wrong-kind value answers `false` (`true` for the inequalities), not a wrong ordering.

**A number on the left orders only against a number** (ADR 0116 addendum, BT-5176). When the receiver of `<`, `<=`, `>` or `>=` is a number (an `Integer`, a `Float`, or a `Character`, which is a codepoint) and the argument is not, the argument is sent a reflected hook, with the number as its parameter, the way `5 + aVector` sends `plusFromNumber:`:

| Expression | Sent to the right operand | The hook answers |
|---|---|---|
| `n < x`  | `x lessThanFromNumber: n`       | `n < x`  |
| `n <= x` | `x lessOrEqualFromNumber: n`    | `n <= x` |
| `n > x`  | `x greaterThanFromNumber: n`    | `n > x`  |
| `n >= x` | `x greaterOrEqualFromNumber: n` | `n >= x` |

This covers every send: an inlined `5 < x`, `perform:`, and the methods built on the four operators (`max:`, `min:`, `between:and:`). An argument whose class has no hook raises `does_not_understand` for the hook, with a hint naming the operator typed, instead of answering by the BEAM's term order (`3 <= nil` used to be `true`, `3 max: nil` used to be `nil`):

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
3 <= nil
// => ERROR: UndefinedObject does not understand 'lessOrEqualFromNumber:'
// => ERROR: '<=' cannot order a number against UndefinedObject — the right operand must be a number, or a value whose class implements 'lessOrEqualFromNumber:'

aMoney := (Money new) withCents: 500   // Money as defined below
499 < aMoney     // => true    (aMoney lessThanFromNumber: 499)
3 == nil         // => false  // equality stays total
nil < 3          // => ERROR: UndefinedObject does not understand '<'
```

`nil < 3` and `3 < nil` now fail the same way, so one `on: RuntimeError do:` handler covers both (and `3 + nil`).

Collection `max` / `min` follow the same rule: all numbers, all Strings or all Symbols compare natively, and any other mix is folded pairwise with the dispatched `>` / `<`, so `#(3, nil) max` raises as `3 max: nil` does. A value type that should compare with numbers implements the hooks:

```beamtalk
Value subclass: Money
  field: cents :: Integer = 0

  < other :: Money -> Boolean => self.cents < other cents   // aMoney < bMoney

  lessThanFromNumber:       n :: Number -> Boolean => n <  self.cents
  lessOrEqualFromNumber:    n :: Number -> Boolean => n <= self.cents
  greaterThanFromNumber:    n :: Number -> Boolean => n >  self.cents
  greaterOrEqualFromNumber: n :: Number -> Boolean => n >= self.cents
```

- **Write the body against the type's own state, never by flipping the operator on `self`.** `lessThanFromNumber: n => self > n` looks equivalent and is a trap: when the class takes `>` from `uses: Comparable`, that `>` starts with `self < n` and then sends `n < self`, which sends `lessThanFromNumber:` again. It never terminates if the class's `<` accepts a number; if `<` takes only its own kind, `self < n` fails first with a `does_not_understand` from `n cents`.
- **Implement all four or none.** `max:` needs `greaterThanFromNumber:`, `min:` needs `lessThanFromNumber:`, and `between:and:` needs the two inclusive ones. A type for which ordering against a number has no meaning implements none, and the hinted `does_not_understand` is the right error. (Unlike the arithmetic hooks, which are independent, the four orderings stand or fall together.)
- **`n` arrives unconverted**: an `Integer` or a `Float` (a `Character` on the left arrives as its codepoint). The BEAM has no NaN or infinite float, so the number side never brings an unordered value; a type that has one answers `false` from each hook.

Only an argument the compiler *proves* is a number (a number or character literal, `self` in `Integer`/`Float`/`Character`) skips the test; a declared argument (`n :: Integer`) is tested, since a declaration is not enforced at run time.

**A `String` or `Symbol` on the left orders only against its own kind** (BT-5213). Any other argument raises a `type_error` (`TypeError`) naming both classes. There is no hook to implement, unlike the number side, and a `Symbol` does not order against a `String` (or the reverse), although both have text:

<!-- btskip: does not run as written: Symbol>><: cannot order a Symbol against String -->
```beamtalk
"apple" < "banana"   // => true
#apple < #banana     // => true
"a" < 5
// => ERROR: String>><: cannot order a String against Integer
// => ERROR: '<' cannot order a String against Integer — the argument must be a String
#a <= nil
// => ERROR: Symbol>><=: cannot order a Symbol against UndefinedObject
// => ERROR: '<=' cannot order a Symbol against UndefinedObject — the argument must be a Symbol
#a < "a"             // => ERROR: TypeError (convert first: #a asString < "a")
```

This covers every send, inlined or dynamic (`perform:`). A `Character` argument is named `Integer` in the error, since a `Character` is a codepoint integer at run time. Only a `String` argument the compiler proves (a `String` literal, `self` in `String`) skips the test. Default `sort` (List and Array) follows the same rule as `max`/`min`: a list of only numbers, only Strings or only Symbols sorts natively, and anything else is sorted by sending `<`, so a user type's `<` is honoured and `#(3, nil) sort` raises (BT-5732). A list of Lists, Tuples or Booleans raises too, since they have no `<`: sort those with `sort:` and a block (`pairs sort: [:a :b | a first <= b first]`). `sort:` with a block orders by the block alone. `Dictionary` and `Set` promise no order at all: sort their keys or elements first. The compiler warns when it can see a mismatch (the argument's static type is known and is not the receiver's kind, e.g. `5 < nil`, `#a < 5`); an untyped or generic argument stays silent. The warning is stricter than the run-time rule for `Character`: `$a < 1` is warned about, but at run time it orders the codepoint numerically.

##### Arithmetic and comparison on fields: annotate numeric state

Arithmetic and comparison operators are messages, so `self.count + 1` must
dispatch to the object's `+` when `count` holds a `Point` or `Money`. The
compiler emits the bare Erlang arithmetic instruction only when it *knows* the
operand is a primitive; otherwise it adds a runtime type test that sends the
message to objects. For a field, "knows" means the declared type: a field
annotated `:: Integer`, `:: Float` or `:: Number` takes the bare fast path for
arithmetic. A comparison is bare only on a receiver the compiler *proves* (a
literal, `self` in a builtin class); on a field declared `:: Integer`,
`:: Float`, `:: Number`, `:: Character` or `:: String` it gets one inline test
for the declared kind, because a declaration is not enforced at run time
(BT-4823; see Comparison above). A union with `Nil` (`:: Integer | Nil`) stays
bare for arithmetic only; its comparisons get the general runtime test so a
`nil` raises instead of term-ordering. An **untyped** field always gets the runtime test,
whatever its default, because writers outside the class can store any object in
it (BT-3925):

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Actor subclass: Counter
  state: count = 0                       // untyped: guarded
  increment => self.count := self.count + 1

c := Counter spawnWith: #{#count => aPoint}
c increment                              // sends Point>>+, no badarith

Actor subclass: FastCounter
  state: count :: Integer = 0            // annotated: bare arithmetic
  increment => self.count := self.count + 1
```

The test is cheap (the BT-3925 counter benchmark measured no slowdown, see
`docs/development/benchmarks.md`), but annotating numeric state with
`:: Integer` is the documented way to get the bare instruction.

#### Equality (lowest of the arithmetic/comparison operators; `>>` and `->` bind looser still)
- `=:=` - Strict equality (Erlang `=:=`): `5 =:= 5` → `true`
- `==` - Loose equality (Erlang `==`): `5 == 5.0` → `true`
- `/=` - Loose inequality (Erlang `/=`): `5 /= 6` → `true`
- `=/=` - Strict inequality (Erlang `=/=`): `5 =/= 6` → `true`

Note: bare `=` is **not** a valid Beamtalk operator — it has no entry in the parser's precedence table, so `x = y` fails to parse. Use `=:=` for strict equality or `==` for loose (numeric-coercing) equality.

##### Equality operators cannot be overridden

Unlike the arithmetic (`+ - * / % **`), concatenation (`++`) and ordering (`< > <= >=`) operators, which are dispatched as messages so a value type can overload them, all four equality operators are lowered directly to the corresponding Erlang BIF at codegen time (ADR 0002). There is no method lookup, so a class-level `=:=` / `=/=` / `==` / `/=` method could never be called. **Declaring one is a compile error** (BT-2997). A *dynamic* send — `x perform: #'==' withArguments: #(y)`, `x respondsTo: #'=='` — works on every receiver (integers, pids, references, value objects, actors): it reaches `ProtoObject`'s declarations, whose bodies are the same BIFs (BT-3919).

<!-- btskip: does not run as written: '=:=' cannot be overridden — this method can never be called. Per ADR  -->
```beamtalk
Value subclass: Money
  field: cents :: Integer = 0
  =:= other :: Money -> Boolean => self.cents =:= other cents
  // error: `=:=` cannot be overridden — this method can never be called
```

Use **`equals:`** instead. It is declared on `Object`, defaults to `=:=`, and is an ordinary message send, so overriding it works:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Fractions stored unnormalised: 1/2 and 2/4 are different terms…
half := Fraction numer: 1 denom: 2
twoQuarters := Fraction numer: 2 denom: 4

half =:= twoQuarters      // => false  (structural — compares representation)
half equals: twoQuarters  // => true   (dispatches to Fraction>>equals:)
```

This is a deliberate limit, not a gap to be closed. The keyed containers decide identity inside the VM, below anything the language can dispatch — `Dictionary` by Erlang map keys, `Set` by a comparison with `=:=` in the runtime — as do `lists:member/2`, `ets`, and receive-pattern matching. An override the compiler honoured would still be invisible to all of them, so `a =:= b` could report `true` while a `Set` holding both still reported size 2. A class that needs content-based membership must normalise its representation rather than redefine the operator.

Both containers use `=:=` for identity, so they agree with each other and with `List>>includes:` — `Set new add: 1 |> add: 1.0` holds two elements, matching a `Dictionary` keyed on `1` and `1.0`. What they cannot do is consult a user-defined `equals:`.

##### `hash` cannot be defined

For the same reason, **declaring `hash` is a compile error**, on either side of a class, in a `>>` method or extension, in a protocol, and in a `ClassBuilder` (which refuses it at `register`). `x hash` is compiled to Erlang's `phash2` of the value, and `Set`, `Dictionary` and `List>>unique` never ask an object for one. `Object>>hash` is `sealed`, and `x perform: #hash` answers the same as `x hash`. A class that wants a key of its own gives the method another name, such as `cacheKey`, or stores its data in one normal form. A class compiled before this rule still loads. A value class compiled that way still runs its own `hash` for `perform: #hash` until it is recompiled.

Several selectors are compiled inline, so a direct send never asks an actor: `yourself`, `class`, `hash`, `isNil`, `notNil`, `ifNil:`, `respondsTo:`, `=:=`, `=/=`, `==` and `/=`. Sent to an actor through `perform:`, they are answered the same way, from the reference you hold. This works for a stopped or unreachable actor too.

So a class can't define one of them either, nor `ifNotNil:`, `ifNil:ifNotNil:` or `ifNotNil:ifNil:`: the method would only be reached by `perform:`. It is a compile error in the same places as `hash`, and so is a field of a value class that would get such a getter (`field: class`) or constructor (`field: ifNil`). A protocol may still *require* one. A proxy is no exception: `aProxy class` answers the proxy's own class. Give the method its own name, such as `targetClass`.

No other instance method name is taken by the compiler. A method or field may be called `new`, `module_info` or `class_total`: it is an ordinary message to an instance, and has nothing to do with `new` sent to the class. To make instances your own way, define a class method with a name of its own, such as `class withDefaults => self new: #{…}`.

<!-- btskip: does not run as written: `hash` cannot be defined -->
```beamtalk
Value subclass: Money
  field: cents :: Integer = 0
  hash -> Integer => self.cents
  // error: `hash` cannot be defined
```

##### What honours `equals:`

| | Compares with |
|---|---|
| `includes:` on `Collection`, `List`, `Array`, `Dictionary` (searches values); `List>>indexOf:`; `TestCase>>assert:equals:` | `equals:` |
| `Set` elements, `Dictionary` *keys*, `List>>unique`, `List>>withoutDuplicatesBy:` keys | `=:=` |

The line is searching versus keying: a linear search can afford to ask each element, while membership in a keyed container — or deduplication — needs an order or a hash that a user-defined `equals:` cannot supply. This is the same constraint Java's `equals`/`hashCode` contract expresses.

An `equals:` override must agree with `=:=` wherever `=:=` holds: it may only make *more* values equal, never fewer. The searches rely on that to try raw equality first and dispatch only on a miss, and so does an `equals:` send to a primitive receiver (`Integer`, `Binary`, `String`, `Symbol`, …): a raw hit answers `true` without dispatch, and a raw miss answers `false` without dispatch unless the receiver's class chain overrides `equals:`.

Where the two notions of equality are genuinely different questions, prefer a domain-specific name to overriding `equals:` — `DateTime` keeps `equals:` structural and offers `sameInstant:` for instant-based comparison.

#### Short-circuit boolean operators (`and:`/`or:`)

`and` and `or` are **not** binary operators. They are keyword messages that take blocks for short-circuit evaluation:
<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Short-circuit AND - second block only evaluated if first is true
result := condition and: [self expensiveCheck]

// Short-circuit OR - second block only evaluated if first is false  
result := condition or: [self fallbackValue]
```

### Field Access and Assignment

Direct field access within actors using dot notation:

<!-- btskip: method-body code shown outside a method -->
```beamtalk
// Read field
current := self.value

// Write field
self.value := 10

// Explicit assignment
self.value := self.value + 1
self.count := self.count - delta
self.total := self.total * factor
```

**Note:** `self.field` compiles to direct map access, not a message send. For external access to another actor's state, use message sends.

**Undeclared fields are a compile error.** `self.x`, read or written, must name a field (`field:` or `state:`) declared on the class or an ancestor; otherwise the compiler reports ``unknown field `x` on `Helper` `` rather than failing at run time with "key not found". When the class has a unary method `x` the hint says "did you mean `self x`?" (a common slip: `self.msgId` for `self msgId`), otherwise it suggests a close field name. Classes whose fields are not fully known stay exempt: a superclass whose definition the compiler cannot see, `native:` classes, `TestCase` subclasses (fixture fields are set in `setUp`), and a class whose own superclass chain sends `fieldAt:put:` or `perform:` (it can add a field at run time; a sender elsewhere does not count).

**Parenthesized assignment:** A field assignment used as an operand (the receiver or argument of a send, an element of a literal, an assigned value) must be wrapped in parentheses. There, `(self.x := 5)` answers the assigned value:

<!-- btskip: method-body code shown outside a method -->
```beamtalk
// Assignment as expression (returns 6)
(self.x := 5) + 1

// Field assignments as sequential statements
self.x := 5
self.y := self.x + 1
self.y
```

Parentheses only matter in operand position. Around a whole statement they change nothing. (In a `Value subclass:` method a field assignment `self.x := …` is a compile error, parenthesised or not; use `self withX: newValue` to build a new instance.)

**Limitation:** In an actor instance method a block reads and writes the actor's fields live, wherever it is made and run (see [Actor Blocks See Live State](#actor-blocks-see-live-state)). In a value-type method, field assignments (`self.x :=`) in stored closures are still a compile error — they require control-flow context for state threading. A closure that assigns an outer local may not be stored at all: a block may assign a captured variable only where it is written directly as the argument of a control-flow construct or a compiler-known collection message (`do:`, `inject:into:`, `on:do:`, ...), and a block that is stored, returned, placed in a collection literal or passed to any other method is rejected at the assignment ([ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md), see [What Works and What Doesn't](#what-works-and-what-doesnt)). Have the block answer the new value and assign it where the block is called.

<!-- btskip: method-body code shown outside a method -->
```beamtalk
// ❌ ERROR in a value-type method; works in an actor instance method (ADR 0137)
nestedBlock := [:m | self.x := m]

// ✅ Field mutation in control flow blocks
true ifTrue: [self.x := 5]

// ✅ Local variable mutation in a control-flow block
count := 0
10 timesRepeat: [count := count + 1]   // count => 10
```

### Blocks (Closures)

<!-- btskip: method-body code shown outside a method -->
```beamtalk
// Block with no arguments
[self doSomething]

// Block with arguments
[:x :y | x + y]

// Block with local variables
[:x | temp := x * 2. temp + 1]
```

**Passing a non-block callable (`asBlock`).** A `Block`-typed stdlib parameter accepts a real block only (ADR 0160); an object that merely answers `value:` is rejected with `type_error`. Wrap it, `[thunk value]` or `[:x | memo value: x]`, or convert it with `asBlock` (BT-6200): `#(1, 2, 3) collect: #squared asBlock`, `#(5, 5, 6) collect: memo asBlock`. `Symbol>>asBlock` answers `[:x | x perform: self]` and raises `type_error` for a non-unary selector; `Object>>asBlock` answers `[:x | self value: x]` and raises `type_error` at conversion time if the receiver does not understand `value:`; `Block>>asBlock` answers the block. `asBlock` is always one-argument; wrap a zero- or two-argument callable by hand.

**Scoping:** a variable first assigned inside a block is local to that block —
`temp` above is invisible outside it — and nested blocks see their enclosing
blocks' locals. Assigning a variable declared *outside* the block (a captured
local) is a separate rule: it compiles only where the block is written directly
as the argument of a control-flow construct or a compiler-known collection
message (see [Control Flow and Mutations](#control-flow-and-mutations) and
[ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md)).

**Non-local returns:** `^` inside a block returns from the *enclosing method*, not just from the block. This is the standard Smalltalk non-local return semantics and enables clean early-exit patterns:

```beamtalk
Value subclass: Finder
  firstPositive: items =>
    items do: [:x | x > 0 ifTrue: [^x]]
    nil   // returned only if no positive element found

Value subclass: Validator
  validate: x =>
    x isNil ifTrue: [^"missing"]
    x isEmpty ifTrue: [^"empty"]
    "ok"
```

`^` at the top level of a method body is an early return (the method exits immediately). `^` inside a block argument causes the *method* to exit with that value.

The type checker checks every `^` — a top-level early return, one inside a block, one in a match arm — against the method's declared return type (BT-5283). That includes a `^` in a block the method returns or stores: `^` always answers the home method, so `-> Block` with `[:x | ^x]` where `x` is an `Integer` warns that the body returns `Integer`.

Propagating a `Result`'s error is not a mismatch (BT-5290). Where a `Result(T, E)` variable `x` can only be the error variant, the checker treats `^x` as `Result(Never, E)`, which fits any declared `Result(U, E')` whose `E'` accepts `E`. So `x isError ifTrue: [^x]` type-checks in a `-> Result(U, E)` method for any `T` and `U`. The narrowing covers:

- the true block of `x isError ifTrue:` (and `ifTrue:ifFalse:`), and the false block of `x isOk ifFalse:` / `x ok ifFalse:`, including `^x` nested anywhere inside that block;
- the error block of `x ifError: [:e | ...]` and of `x ifOk: [...] ifError: [:e | ...]`.

It ends at any reassignment of `x`, including one inside a nested block, and it does not hold anywhere in a block (such as a `do:` body) that rebinds `x`, or in any block of a send whose other block (receiver or argument) rebinds it (`do:separatedBy:`, `[...] whileTrue: [...]`, an `on:do:` handler that retries), since a later run could return the rebound value. The arms of a two-armed conditional (`ifTrue:ifFalse:`) are exclusive, so a write in one does not affect the other. Known gap: a block stored earlier and run inside the guarded block (`b := [x := ...]` before the guard, then `b value. ^x` inside it) is not seen, so that `^x` is still treated as the error variant. It does not reach the rest of the method after the guard. A `^x` anywhere else (no guard, `isOk ifTrue:`, the `ifOk:` block) is checked with the full `Result(T, E)` type, so a mismatched success type is still reported. `x` must be a local: `self.res isError ifTrue: [^self.res]` is not narrowed, because a send in the block could reassign the field. Copy it to a local first (`res := self.res`). The narrowing only changes how `^x` is checked: inside the block `x` keeps its `Result(T, E)` type, so `x error` answers `E` and `x valueOr: d` answers `T` as before. A mismatched error type is reported with the declared success type, e.g. `body returns Result(Tuple, String)` for a `-> Result(Tuple, Integer)` method.

A local a loop writes keeps every type the loop can give it, at the loop head as well as after it (BT-5298). A block that may run more than once (a `do:` or `collect:` body, both blocks of `[...] whileTrue: [...]`, a block passed to any method that may call it repeatedly) starts each later run with the values an earlier run left in the method's locals, so the checker infers its body with each outer local it writes typed as the join of its type before the block and every type the body leaves it with. In

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
refused := nil
items do: [:each |
  (refused notNil and: [each =:= "x"]) ifTrue: [^Result error: refused]
  refused := each]
```

`refused` is `String | Nil` at the early return, and `notNil` narrows it to `String`, so the method type-checks as `-> Result(Integer, String)`. Two repeatable blocks of one send run interleaved, so each also sees the other's writes: a `whileTrue:` condition sees its body's, a `do:separatedBy:` separator sees the body's. If a chain of dependent locals (`p := a. a := b. b := c. c := each`) is too long for the checker to follow in three passes, the locals still changing enter the block as `Dynamic`, never narrower than a later run could see. A block that runs at most once per send keeps its plain entry types: the arms of `ifTrue:`, `ifFalse:`, `ifNil:`, `ifNotNil:` and their two-armed forms, `and:`, `or:`, `ifOk:`, `ifError:`, `ifOk:ifError:`, `then:`, an `on:do:` or `ensure:` block and its handler or cleanup, the blocks of the lookups (`at:ifAbsent:`, `at:ifAbsentPut:`, `at:ifPresent:`, `at:ifPresent:ifAbsent:`, `removeKey:ifAbsent:`), `Result tryDo:`, and a block literal receiving `value`, `value:` and the rest of that family. A cascade on a block literal (`[...] value; value`) runs it once per message, so it is repeatable. Annotating the local (`refused :: String | Nil := nil`) is still allowed and states the same type.

Guard clauses like `Validator>>validate:` above compile to plain branches, with no non-local-return frame. A method whose only block `^`s are early returns from inlined conditionals at its top level (`ifTrue:`, `ifFalse:`, `ifNil:`, `ifNotNil:` and their two-branch forms) compiles them as if written `x isNil ifTrue: ["missing"] ifFalse: [...]`. A receiver that turns out not to be a Boolean is still sent `ifTrue:` with a block that returns from the method. For an `ifTrue:`/`ifFalse:` guard whose receiver might not be a Boolean, this holds when the block is just `^` and a literal, a variable or a field of `self`. Other guard blocks compile this way only when the receiver is a Boolean by construction: `true`, `false`, an `==`/`=:=`/`/=`/`=/=` comparison, or a `<`/`>`/`<=`/`>=` comparison whose left operand is a number, string or character literal or a parameter typed `:: Integer`, `Float`, `Number`, `Character` or `String` that the method never rebinds (codegen compiles that comparison to the bare Erlang comparison, which never sends). A one-branch guard may also have any other condition the type checker types `Boolean`, such as `(self isDone: n) ifTrue: [^self finish: n]` with `isDone: n -> Boolean`, or `m >= 0` on a local inferred `Integer`. The type must rest on declared return types: a method without `-> Type` may be overridden to answer anything, so annotate the methods a condition uses. The returned send is then a tail call, so a method that ends in `^self again: m` recurses in constant stack. As after any tail call, the method is then missing from a stack trace taken in the one it called. Any other block `^`, including one inside a real closure (`do:`, `detect:`, a stored block), needs the non-local-return throw/catch, and the method then compiles every `^` that way.

### Abstract and Stub Methods

Empty method bodies are a **compile-time error**. Use one of these two explicit forms instead:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// Abstract interface contract — must be overridden by subclasses
area => self subclassResponsibility

// Work-in-progress stub — not yet implemented
processPayment => self notImplemented
```

| Method | Purpose | Error message |
|--------|---------|---------------|
| `subclassResponsibility` | Abstract method; subclass must override | ``"`area` is abstract in Shape: Blob must define it"`` when it is the method's whole body; otherwise `"This method is abstract and must be overridden by a subclass"` |
| `notImplemented` | Work-in-progress stub | `"Method not yet implemented"` |

Both methods raise a runtime error with a clear message. The distinction is intent: `subclassResponsibility` signals an interface contract, while `notImplemented` marks incomplete work.

**Abstract methods are checked at compile time (BT-6635).** A method whose whole body is `self subclassResponsibility` (or `^ self subclassResponsibility`) is abstract. A class that is not marked `abstract` and inherits an abstract method, instance or class side, without defining it gets a warning naming the method and the class that declared it, for a `Basket` with no builder: "`Basket` does not define `class withAll:`, which `Collection` declares abstract". Define the method, or mark the class `abstract` if it is only a base for others. The warning is in the `inheritance` category, so `--warnings-as-errors` (and the stdlib build) makes it an error. A method that raises `subclassResponsibility` only on some paths has a real default and is not abstract.

### Class-Side Methods (ADR 0048)

Methods prefixed with `class` belong to the class itself, not to instances. They are called on the class name directly.

```beamtalk
Object subclass: MathUtils
  class factorial: n =>
    n <= 1
      ifTrue: [1]
      ifFalse: [n * (self factorial: n - 1)]

  class fibonacci: n =>
    n <= 1
      ifTrue: [n]
      ifFalse: [(self fibonacci: n - 1) + (self fibonacci: n - 2)]

MathUtils factorial: 10    // => 3628800
MathUtils fibonacci: 10    // => 55
```

Common uses:
- **Factory methods:** `Counter spawn`, `Point x: 3 y: 4` (auto-generated from `field:` declarations)
- **FFI namespaces:** `File readAll: path`, `Json parse: str` — class methods wrapping Erlang modules
  **Where a class method runs (ADR 0142, ADR 0153, ADR 0167).** In the process that sends it, like a function in an Erlang module. A class has no process and no state of its own. The constructors `new`, `new:`, `startLink` and `startLink:` are no exception, and neither is a class method installed as a runtime fun (ADR 0084, such as one from `ClassBuilder classMethods:`). It makes no difference how the method is reached: a literal send, a class in a variable, a send to the metaclass (`Counter class make`), `perform:`, `Beamtalk classNamed:`, a class passed as an argument, or an Erlang caller of `class_send`. `sealed` and `class sealed` play no part.

  So `self()`, the process dictionary and the mailbox are the caller's, two callers run the same method at the same time, and there is no timeout. What the method creates belongs to the caller and **ends with it**: an ETS table, a port, a socket, a link, a monitor or a timer.

  (`spawn`, `spawnWith:`, `spawnAs:` and `spawnWith:as:` start the actor from the caller, not linked to it. The `TestCase` run selectors `runAll`, `run:` and `run:replay:` run the tests in a process of their own, which the caller waits for: up to 5 minutes by default, then a `timeout` error.)

  **To keep a table, a port or a link**, create it in an Actor's `initialize`. The actor owns it for as long as it runs, does one thing after the other, and can be supervised. `SessionStore` in [Creating a Table](#creating-a-table) is an example. A class that needs state or a queue delegates to an Actor in the same way.

  Two tools find a class method that creates such a resource by mistake: a lint, and for constructors also a check while the program runs.

  - **`class-method-process-resource`** — the method runs in the caller, and the call creates a resource tied to the calling process (`ets:new`, `erlang:open_port`, `spawn_link`, `link`, `monitor`, `register`, `erlang:send_after`/`start_timer`, `timer:send_after`/`send_interval`/`apply_interval`/`apply_repeatedly`) or acts on the calling process itself (`self()`, the process dictionary, `process_flag`, `unlink`, `demonitor`). The resource is the caller's, and dies with it. The fix is to move ownership to an Actor (create the resource in its `initialize`). Suppress with `@expect class_method_process_resource`, or package-wide with `class-method-process-resource = "off"`.

  For an ordinary class method the lint sees direct calls only: a helper that does the FFI is not followed, and the `Ets` constructors are not flagged, because a table that the caller owns is what they are for.

  **In a constructor the lint looks further (BT-7199).** There it also reports `Ets new:type:`, `private:`, `protected:` and `newOrExisting:type:`, and it follows helpers of the same package: class methods, methods of a non-actor object whose type the compiler knows, and functions in your `native/*.erl`. `startLink` and `startLink:` may link a process to their caller, which is what they are for.

  **What the lint can't see.** It stays silent when it cannot decide, so no warning is no proof:
    - a receiver whose type the compiler doesn't know, or a method, or one that it sends to `self`, that a subclass overrides;
    - a block that is stored or passed to a method of your own. It may run in another process;
    - a helper of one class that reaches the resource only through another class, or, in another file, through a native function or a method defined outside its class body (`Helper >> open => …`), or that also sends `delete` to some other object;
    - calls to other packages and to OTP modules (`gen_tcp`, `file`, `digraph`), and an Erlang `fun`;
    - in the REPL, helpers of a class that was compiled earlier;
    - `ClassBuilder classMethods:` blocks.

  It also stays silent when the same method, or the same native function, gives such a resource up again (`ets:delete/1`, `port_close`, `cancel_timer`, `Ets delete`). The development check finds some of the rest.

  **The development check.** A build without `--optimize`, and a class compiled in the REPL's workspace, checks each `new`, `new:`, `startLink` and `startLink:` when it runs, and a `Value`'s generated `new`, or its generated constructor over the public fields, when a field default that it fills in runs code. When one leaves a link, a port, a monitor or an ETS table with the calling process, a warning is logged with the class, the selector and what was left; in a workspace it is in `workspace.log`. The process that a `startLink` or `startLink:` answers may be linked. `beamtalk release`, an escript and `--optimize` builds contain no check. What it can't see:
    - a constructor that nobody ran, or one that raised;
    - a timer;
    - who made a link: one that another process makes to the caller at the same moment is reported as the constructor's;
    - whose table it is, if another process makes one while a `new` or `new:` runs: the count of tables is of the whole node, so the check can then name a table that the caller already owned. A `startLink` or `startLink:` is never blamed for such a table.
- **Supervisor lifecycle:** `class supervise`, `class current` (configuration such as `childSpecs` and `strategy` is instance-side, ADR 0135)
- **Singleton access:** `class current` — ask the runtime for the named Actor that is the singleton (see [A class has no state](#a-class-has-no-state-adr-0153) below)

**`error:` on a class object.** A class object is an `Object`, so a class with no class-side `error:` answers `error:` with `Object>>error:`: `Integer error: "x"` raises a `user_error` (its `errorClass` is `#'Integer class'`), whether the class is written literally, held in a variable or reached with `perform:`, and so does `self error: "x"` in its class methods. A class that defines a class-side `error:` (`Result class>>error:`, `Logger class>>error:`) receives the send instead, by every route: `Result error: #x` builds a `Result`. Inside such a method, `self error: m` sends to that same class-side `error:` again, so `class error: m => self error: m` recurses instead of raising. To raise from it, use `super error: m` (which reaches `Object>>error:`) or `Error signal: m`.

#### A class has no state (ADR 0153)

A class holds no state. There is no `classState:`, no `late classState:` and no `self.x` in a class method; each is a compile error ("a class has no slots"), with no deprecation period. `state:` (per-instance actor state) and `field:` (per-instance immutable data) are the only slots. Pick the replacement by what the state was for:

| Use | Replacement |
|---|---|
| Mutable shared state, a singleton | A named Actor |
| A counter | `AtomicCounter` |
| A cache | `Ets`, or an Actor's `state:` |
| A literal constant | A class method: `class limit => 100` |
| A value that is expensive to build | `PersistentTerm at: key ifAbsentPut: [...]` |

The full old-to-new table is in the [CHANGELOG](../CHANGELOG.md) entry for ADR 0153.

**A singleton is a named Actor**, and `current` asks the runtime each time it is called:

```beamtalk
Actor subclass: Registry
  state: entries = #{}

  class current -> Registry => (self named: #registry) unwrap

  register: key as: value => self.entries := self.entries at: key put: value
  lookup: key => self.entries at: key ifAbsent: [nil]
```

The application's supervisor starts the actor under that name (a `SupervisionSpec` with a `name`), so it is restarted if it dies. In a script or at the REPL, start it once with `Registry spawnAs: #registry`.

**A shared counter** is an `AtomicCounter`, created once and looked up by name from any process:

```beamtalk
AtomicCounter new: #ordersCreated    // once, at application start
(AtomicCounter named: #ordersCreated) increment
```

### Programmatic Class Creation (ClassBuilder) (ADR 0038 / ADR 0084)

`Object subclass: Counter …` is the grammar form, but a class can also be built
**programmatically** by cascading messages to a `ClassBuilder` and ending with
`register`. This is a first-class user API (the same protocol the compiler emits
for the grammar form): `register` returns the new, dispatchable class object.

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// Build a class in one cascade. register returns the canonical class object.
account := Object classBuilder
  name: #Account;
  superclass: Object;
  fields: #{ #balance => 0 };
  methods: #{ #balance => [:inst | inst fieldAt: #balance] };
  classMethods: #{ #open => [:self | 1] };
  register

account new balance        // => 0
Account open               // => 1  (also reachable by name — the name IS the class)
```

`register` is the last message to a builder, whether the class is registered or
refused: the builder is an actor, and it stops. To try again after a refusal,
make a new one with `classBuilder`.

Each block value is **compiler-lowered** into the same dispatchable fun a
file-defined method produces, so `super` /
`self` resolve — it is not a naive runtime closure. Class methods built this way
are callable and reflectable (ADR 0084).

**`super` in a method block.** In a `methods:`, `addMethod:body:`,
`classMethods:` or `addClassMethod:body:` block of a `classBuilder … register`
cascade, `super` starts above the class being built, not above the class the
block is written in. The block's first parameter is the receiver. As with any
`super`, the cascade must be inside a method (the REPL's top level rejects it).
It needs a literal `name:` symbol in the same cascade: a `super` in an instance-method block
of a cascade with a computed name is a compile error. A block stored in a
variable first, or given to a builder outside such a cascade, is an ordinary
closure, and its `super` belongs to the method that wrote it.

**Inherited methods.** A built class inherits its superclass's methods, following
a reload of the superclass. A `printString` or `displayString` a
superclass writes wins over `Object`'s, as in a file-defined subclass.

**Incremental piece API.** A class can be assembled one piece at a time before
`register` — the "browser" use case. The `add*` setters write the same maps the
bulk setters do, and `removeMethod:` / `removeClassMethod:` drop a piece:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
Object classBuilder
  name: #Tally;
  superclass: Object;
  addField: #count default: 0;
  addMethod: #answer body: [:inst | 42];
  addClassMethod: #tally body: [:self | 15];
  register

Tally new answer           // => 42
Tally tally                // => 15
```

**Instantiation.** A purely programmatic (module-less) builder class instantiates
with `new` / `new:`, exactly like a compiled value type:

```beamtalk
point := Object classBuilder name: #P; superclass: Object; fields: #{ #x => 0, #y => 0 }; register
point new: #{ #x => 3, #y => 4 }     // => P  // fields seeded from the map
```

**Redefining a class.** `register` with the name of an existing class replaces it, also for
code that is compiled already: its subclasses, and callers that name the class or have a parameter
of its type, run the new methods from then on. `superclass:` can name another superclass than the
class had; its subclasses then inherit from there. A superclass that is missing, or that is the class
itself or below it, is refused and nothing changes. Loading the class from source takes it back.

**Actors.** A `ClassBuilder` class below `Actor` or `Supervisor` can't be started, since it has no
code to run a process: `spawn` raises an error. Define a class in source below it and spawn that one.

**Metadata parity.** Optional setters bring a builder-defined class to `:help`
parity with a file-defined one — `methodSignatures:` / `classMethodSignatures:`,
`methodDocs:` / `classMethodDocs:`, `methodReturnTypes:` / `classMethodReturnTypes:`,
`classDoc:`, `meta:`, and `isConstructible:`. The class-side method bodies are
also auto-indexed for `SystemNavigation` source-text queries.

**Class-side live edit.** A registered class's class method can be live-edited
with the same `>>` patcher used for instance methods (see *Live Patching* and
*Same-File Extension Methods* below), e.g. `Counter class >> limit => 100`.
The class-side dispatch path picks up the new class method immediately (ADR 0084).
Installing a runtime `classMethods:` fun over a selector the class's current compiled
module already exports is accepted, with a warning in the log (naming the class, the
selector and the module): from then on every send runs the fun, the `self` sends of the
class's own compiled methods included, until a reload of the class brings the compiled
method back (ADR 0166).
Separately, a runtime class-method fun (a builder `classMethods:` fun) is
removable: `X class removeSelector: #sel` takes it back (BT-4438; see
*Removing methods* below). To add or replace a method on a running class from
Erlang, send `compile:source:` through the executor; there is no Erlang
call that installs a bare fun as a class method (BT-6239).
This does not apply to a `>>` live edit like the one above: that recompiles the
class, so `removeSelector:` removes the edited method outright.

> The grammar form (`Object subclass: …`) remains the idiomatic way to define a
> class in source. The programmatic builder is for tooling, REPL exploration, and
> metaprogramming where the class shape is computed rather than written out.

### Doc Comments (`///`)

Triple-slash comments (`///`) are structured documentation parsed into the AST and queryable at runtime via `Beamtalk help:`. They support Markdown formatting and a `## Examples` convention with fenced code blocks.

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
/// Counter — A simple incrementing actor.
///
/// Demonstrates actor state and message passing.
///
/// ## Examples
/// ```beamtalk
/// c := Counter spawn
/// c increment   // => 1
/// ```
Actor subclass: Counter
  state: value = 0

  /// Increment the counter by 1 and return the new value.
  ///
  /// ## Examples
  /// ```beamtalk
  /// Counter spawn increment   // => 1
  /// ```
  increment => self.value := self.value + 1
```

Query documentation at runtime:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `"== Counter < Actor ==\n  incr` vs `"== Counter < Actor ==\nInstan`) -->
```beamtalk
Beamtalk help: Counter
// => "== Counter < Actor ==\n  increment\n  ..."

Beamtalk help: Counter selector: #increment
// => "== Counter >> increment ==\n  increment\n\nIncrement the counter by 1..."
```

Doc comments flow from source → AST → compiled BEAM module → runtime. They are not stripped at compilation. The `## Examples` blocks are the source for `Beamtalk help:` output and can be verified by the test framework.

#### Documenting Parameters (`## Arguments` / `## Options`)

The signature carries the declared shape; the `///` comment carries the human-readable meaning. Parameter names are inferred from the signature — never repeat them with `@param`/`@returns` tags ([ADR 0008](ADR/0008-doc-comments-and-api-documentation.md), Resolved Question 3). Document parameters with conventional Markdown headings:

- `## Arguments` — one bullet per parameter: name in backticks, type in parentheses, then what it means.
- `## Options` — for a parameter that takes an option list (a `List` of tuples, in the Erlang style) or a flag list (a `List` of symbols): one bullet per key or flag, each with what it means (and, for a keyed option, its type and default).

The recipe for an option list:

1. Declare a named `type` alias for the option shape so the signature stays readable.
2. Type each parameter as `name :: Type` and give the method a `-> ReturnType`.
3. Under `## Options`, list one bullet per key with its type and default value.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
/// A single fetch option: a key tuple of name plus value.
type FetchOption = Tuple(Symbol, String | Integer | Boolean)

Object subclass: Fetcher
  /// Fetch a URL with options.
  ///
  /// ## Arguments
  /// - `url` (String) — the URL to fetch.
  ///
  /// ## Options
  /// - `#timeout` (Integer, default `5000`) — request timeout in milliseconds.
  /// - `#retries` (Integer, default `3`) — times to retry on failure.
  /// - `#agent` (String, default `"beamtalk"`) — User-Agent header value.
  ///
  /// ## Examples
  /// ```beamtalk
  /// Fetcher fetch: "https://example.com" options: #({#timeout, 1000})
  /// ```
  class fetch: url :: String options: opts :: List(FetchOption) -> String =>
    opts isEmpty ifTrue: [url] ifFalse: [url]
```

**Flag lists.** When every option is a bare on/off flag, declare the alias as a union of symbol literals and type the parameter `List(Alias)`. Each bullet under `## Options` names one flag; there is no per-flag type or default. The parameter itself is still required — describe the empty case as "pass `#()` for none", never as a default, and offer a shorter selector without the list when callers commonly pass no flags. `Regex class>>from:options:` is the stdlib example:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
/// A single PCRE compile flag.
type RegexOption = #caseless | #multiline | #dotall | #extended | #ungreedy

sealed typed Value subclass: Regex native: beamtalk_regex
  /// Compile a regex pattern with PCRE options (class method).
  ///
  /// ## Arguments
  /// - `pattern` (String) — the PCRE pattern to compile.
  /// - `opts` (List(RegexOption)) — compile flags; pass `#()` for none.
  ///
  /// ## Options
  /// - `#caseless` — case-insensitive matching.
  /// - `#multiline` — `^` and `$` match at line breaks.
  class from: pattern :: String options: opts :: List(RegexOption) -> Result(Regex, Error) =>
    self delegate
```

Document the flags once, on the canonical method, and point other methods that take the same alias at it in prose (for example `String>>matchesRegex:options:` says "See `Regex class>>from:options:` for the option list") rather than copying the bullets. (Method-level `@see Class>>selector` is not parsed by the help/LSP/MCP surfaces, so don't use it for this.) When the flags are interpreted by native Erlang code, the runtime's accepted set must be tested against the alias members — `beamtalk_regex_tests` does this for `RegexOption` by reading the alias from the stdlib app's `type_aliases` metadata.

This mirrors the Erlang (`-type` + `-doc`), Gleam (`///`), and Elixir (`## Options`) idiom: the type alias is the machine-checked shape, the bullet list is the prose. A list literal passed to a `List(E)` parameter has each element checked against `E`: `options: #(#bogus)` warns `Element 1 of argument 2 of 'from:options:' on Regex expects RegexOption (…), got #bogus`, as does a non-symbol element or a tuple of the wrong shape. Only a list literal written at the call site is checked element by element — a list built at runtime, or held in a variable typed plain `List(Symbol)`, reaches the method unchecked — so the native implementation must still validate what it receives.

### Method Category Dividers (`// === Name ===`)

A `// === Name ===` comment placed between methods introduces a **method category** — a named group used across all surfaces: the LSP outline (`documentSymbol`), VS Code breadcrumbs/sticky-scroll, LSP folding ranges (`textDocument/foldingRange`), REPL `:help` grouped method listing, and MCP `docs` structured output.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Value subclass: Point
  field: x :: Integer
  field: y :: Integer

  // === Accessing ===

  /// The X coordinate.
  x -> Integer => self.x

  /// The Y coordinate.
  y -> Integer => self.y

  // === Arithmetic ===

  /// Add two points.
  + other :: Point -> Point =>
    Point x: self.x + other x y: self.y + other y
```

**Format:** a leading `//` line comment whose trimmed text is `=+ <name> =+`, where the leading and trailing `=` runs are the same length (3 or more) and `<name>` is non-empty. Triple-slash (`///`) comments are not recognized as dividers. A `=`-bordered comment that looks like a divider but doesn't parse as one (mismatched `=` run lengths, too-short runs, `///` instead of `//`) is flagged by `beamtalk lint` as a near-miss (BT-3240). A class with no dividers keeps the existing flat outline — no behavior change.

Methods following a divider belong to that category until the next divider or end of class. Instance-side and class-side methods are merged in true source order (not grouped by side). The REPL falls back to the flat alphabetical listing when grouping can't be trusted (no on-disk `.bt` file, no dividers, or unflushed `>>` patches). The stdlib uses this convention throughout (BT-2601, BT-2626, BT-3237, BT-3239, BT-3240).

### Erlang FFI

Beamtalk provides direct access to all Erlang modules via the `Erlang` gateway object (ADR 0028). Send a unary message with the module name to get a proxy, then send messages as normal:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `current node atom` vs `btdocs_8175@localhost`) -->
```beamtalk
// Call any Erlang module function
Erlang lists reverse: #(3, 2, 1)      // => #(1, 2, 3)
Erlang erlang node                     // => current node atom
Erlang maps merge: #{#a => 1} with: #{#b => 2}

// Store a module proxy for repeated use
proxy := Erlang crypto
proxy strong_rand_bytes: 16            // => random binary
```

The `(Erlang module)` pattern is used throughout the stdlib to wrap Erlang functions as Beamtalk class methods:

<!-- btskip: re-declares a stdlib class for illustration -->
```beamtalk
// How File.readAll: is implemented — a thin wrapper.
// The `{ok, _} | {error, _}` tuples beamtalk_file returns become a Result
// at the FFI boundary (see "Result conversion" below), so the return type
// is Result(String, Error), not a bare String.
Object subclass: File
  class readAll: path :: String -> Result(String, Error) =>
    (Erlang beamtalk_file) readAll: path
```

> A class that delegates *wholesale* to one Erlang module can declare the module on `subclass:` and replace each body with `=> self delegate` instead of hand-writing the FFI call — see [`native:` for stateless Objects](beamtalk-native-erlang.md#native-stateless-objects--native-for-object). `Stream` (`native: beamtalk_stream`) is the worked example.

**Keyword mapping:** The Erlang function name is taken from the **first keyword** (with its colon removed); the remaining keyword *values* follow as positional arguments. `Erlang maps merge: a with: b` calls `maps:merge(A, B)` (not `maps:merge_with` — only the first keyword names the function). Unary selectors map directly: `Erlang erlang node` calls `erlang:node()`.

**Result conversion (ADR 0076):** Erlang functions that return `{ok, Value}` or `{error, Reason}` tuples are automatically converted to `Result` objects at the FFI boundary. This means FFI calls use the same error-handling idiom as native Beamtalk code:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `Result ok: "Hello, world!\n"` vs `Result error: enoent`) -->
```beamtalk
// FFI calls returning ok/error tuples become Result objects
result := Erlang file read_file: "/tmp/hello.txt"
result              // => Result ok: "Hello, world!\n"
result value        // => "Hello, world!\n"

// Use Result combinators directly on FFI returns
result map: [:content | content size]
// => Result ok: 14

// Error path
result := Erlang file read_file: "/nonexistent"
result              // => Result error: enoent
result isError      // => true

// Chain FFI calls with andThen:
(Erlang file read_file: "/tmp/config.json")
  andThen: [:content | Erlang json decode: content]
  |> mapError: [:e | "Config load failed: " ++ e message]

// Bare ok atoms (e.g. file:write_file/2) become Result ok: nil
Erlang file write_file: "/tmp/out.txt" with: "data"
// => Result ok: nil
```

**Conversion rules:**
- `{ok, Value}` becomes `Result ok: Value`
- `{error, Reason}` becomes a `Result error:` holding an Exception that wraps `Reason` (read the raw term back with `error reason`, see "The raw error term" below)
- Bare `ok` atom becomes `Result ok: nil`
- Bare `error` atom becomes a `Result error:` holding an Exception whose `reason` is `nil`
- Tuples with 3+ elements, non-ok/error tuples, and non-tuple values pass through unchanged

**Inferred type of an FFI Result (BT-4023):** because the boundary always wraps the error reason, the spec reader types the error side as an Exception, never as the spec's reason type. `{ok, T} | {error, R}` and `ok | {error, R}` infer `Result(T, Exception)` and `Result(Nil, Exception)` whatever `R` is (an atom, a `posix()` enumeration, `term()`). The one refinement is a `#beamtalk_error{}` reason, which always wraps to an `Error` subclass and so infers `Result(T, Error)`. The rule lives in one place, `beamtalk_spec_reader:format_result_type/2`.

**Lone `ok`/`error` return specs (ADR 0121, type inference):** A non-union Erlang return spec of `-> ok.` or `-> error.` — including annotated forms like `-> Result :: ok.` — is now recognized as `Result(Nil, Exception)` or `Result(Dynamic, Exception)` respectively, matching the runtime coercion that `coerce_result/1` already applies. Previously these lone atoms fell through to `Symbol` in the type inference, creating a static/dynamic type mismatch.

**Opting out of Result conversion (BT-3836):** Result conversion is unconditional for FFI returns, which is wrong for a Beamtalk-owned module whose functions return *user data* (`Ets` hands back whatever value was stored, so a stored `#ok` must stay `#ok`). Such a module exports `beamtalk_ffi_raw_results/0` returning `true`, and `beamtalk_erlang_proxy` then passes its results through unchanged. Only opt out when none of the module's functions signal success or failure with `ok` / `{ok, _}` / `{error, _}` returns, since the opt-out removes the conversion for those too. Give the marker the spec `-> true`: the compiler reads it and calls the module without the proxy (BT-7108). The opt-out does not change inferred types: the spec reader (ADR 0121) still infers `Result` for an `-> ok` or `ok | error` spec, so an opted-out module must not give its exported functions such return specs, or the inferred type and the runtime value will disagree.

**Atom-enum precedence (type inference):** When the spec reader maps a pure-atom union type containing atoms beyond `ok`/`error`, it infers a singleton union rather than applying ADR-0076 Result recognition. Unions whose atoms are a subset of `{ok, error}` and lone `ok`/`error` atoms infer as `Result`. For example, a spec of `text | json | xml` infers `#text | #json | #xml`, while `ok | error` or a bare `ok` infers `Result`.

> **⚠️ Type/runtime mismatch for enums containing `ok`/`error`.** Type inference and runtime coercion use different rules. A spec like `ok | error | pending` infers the singleton union `#ok | #error | #pending` at the type level, but runtime `ok`/`error` coercion (`coerce_result/1`) is unconditional and spec-unaware: at runtime a bare `ok` still arrives as `Result ok: nil` and a bare `error` as `Result error: nil`. So code that matches the inferred `#ok`/`#error` singletons passes the type checker but **never matches at runtime** for those branches. When a spec uses `ok` or `error` as semantic enum members, handle those call-site branches as `Result`, not as the inferred singleton (only the non-`ok`/`error` members — here `#pending` — arrive as singletons).

**`undefined` stays `#undefined`:** Erlang `undefined` in an FFI return type spec maps to the singleton `#undefined` (a `Symbol`), not `Nil`. The FFI boundary does not coerce `undefined` → `nil` — callsites that want nil semantics must convert explicitly.

**Scope:** Conversion applies only to FFI calls via `Erlang module method: args`. Messages received from Erlang processes via `receive` or actor mailboxes remain raw Tuples. Use `Result fromTuple:` to explicitly convert those:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Converting a Tuple received from a message
tuple := receiveMessage  // raw {ok, data} Tuple from Erlang process
result := Result fromTuple: tuple
result value  // => data
```

**Migration from Tuple-based FFI code:**

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Before (Tuple-based, pre-ADR-0076 — FFI returned raw Tuples):
result := Erlang file read_file: path
result isOk ifTrue: [result unwrap] ifFalse: ["error"]  // Tuple methods

// After (Result-based):
result := Erlang file read_file: path
result ifOk: [:content | content] ifError: [:e | "error"]
// Or simply:
result value  // => ERROR: on  // error
```

**Error handling — wrap by default (ADR 0101):** every FFI call is *safe by default*. The boundary treats the two channels a BEAM function can use independently, and they are mutually exclusive per call (a function either returns or raises):

| Outcome of the call | Channel | Beamtalk result | Handle with |
|---------------------|---------|-----------------|-------------|
| *returns* `{ok, V}` / `{error, R}` | return value | a `Result(V, R)` **value** | `isOk` / `value` / `andThen:` |
| *raises* `error:Reason` (`badarg`, `{badkey,_}`, `function_clause`, …) | exception | a **raised** `#beamtalk_error{}` | `on:do:` / `ensure:`, or bubbles to the REPL |
| *raises* `exit:Reason` | exception | **propagates** unwrapped (an enclosing `on:do:` catches it as `erlang_exit`) | supervision / let-it-crash |
| *raises* `throw:Term` | exception | **passes through** unchanged | `^` / Beamtalk exceptions |

The guarantee: **a user never sees a raw Erlang error tuple.** A `badarg` becomes a structured `#beamtalk_error{}` (kind `type_error`) with a hint, not a bare `{badarg, [...]}` — most visible at the REPL, where the abstraction is most exposed. `exit:`/`throw:` are deliberately *not* wrapped, so `(Erlang erlang) exit: #killed` still terminates the process with reason `killed`.

**Same function, both channels.** Because the channels are orthogonal, one function can use both: `File readAll:` *returns* a `Result error:` for the modeled missing-file case, but *raises* a `#beamtalk_error{}` if called with a non-String path. The rule is **`Result` for expected/recoverable outcomes the API models, exceptions for misuse/faults.** Wrapping changes no return type — a raised `#beamtalk_error{}` is invisible to the type system, so `Result` stays the only type-visible error channel.

A raised FFI `error:` is catchable as `Error`: `TypeError` for `badarg`, `RuntimeError` otherwise. Raised `exit:` and `throw:` are catchable as `ExitError` and `ThrowError` (both subclasses of `BEAMError`). The handler block parameter is typed from the exception class argument, so `e` in `on: TypeError do: [:e | ...]` is inferred as `TypeError` (not `Dynamic`):

```beamtalk
[Erlang erlang error: #badarg] on: TypeError do: [:e | e message]
// => "Type error in 'error' on ErlangModule"
// e is typed as TypeError — `e message` type-checks without warnings
```

**The raw error term (`Exception>>reason`, BT-3954).** `message` is a rendered string. To match on the underlying Erlang term, ask for `reason`. It returns the `R` of an FFI `{error, R}` (the exception that `Result error:` wraps) or the reason of a raw `error:`/`exit:`/`throw:` caught via `on:do:`, as an atom or tuple. FFI values pass through the usual boundary coercions first, so a charlist reason arrives as a `String`. When no underlying term was recorded, as for `Error signal:` and `self error:`, `reason` returns `nil`. Stdlib natives follow the same rule (BT-3970, BT-4236): a failure that comes from Erlang/OTP keeps its term after it is classified into a `kind`, so `(File readAll: "missing.txt") error` is a `#file_not_found` whose `reason` is `#enoent`, a failed `Json parse:` keeps the parser's term (e.g. `#unexpected_end`), and an invalid `Regex from:` pattern keeps `re:compile`'s `{ErrCharlist, Position}`, the same term `Erlang re compile:` answers (element 1 is OTP's charlist, a `List`, not a `String`). The one non-OTP case is `Result unwrap` on a plain error value, whose `reason` is that value. Only a `Result error:` produced at the FFI boundary holds an Exception. A `Result error: #sym` built in Beamtalk holds the value itself, so read it with `error`, not `error reason`:

```beamtalk
(Erlang string to_integer: "abc") ifError: [:e | e reason]
// => #no_integer
[Erlang erlang error: #econnreset] on: Exception do: [:e | e reason]
// => #econnreset
[#(1, "x") sum] on: TypeError do: [:e | e reason]
// => #badarith  // classified as type_error, original term still available
[Error signal: "boom"] on: Error do: [:e | e reason]
// => nil
(File readAll: "missing.txt") error reason
// => #enoent  // classified as file_not_found, posix term still available
```

**Carrying a reason: `signal:reason:` (BT-4159).** Beamtalk exceptions have no instance fields, so to attach machine-readable data when signalling, use the class-side `signal: message reason: term`. The term can be any value; `reason` answers it in `on:do:` (type `Object | Nil`, so narrow with `isKindOf:` or match), it survives propagation across processes, and uncaught reports print it as a `Reason:` line. There is no separate `error:reason:`; `Error signal: msg reason: term` is the equivalent.

```beamtalk
[Error signal: "closed" reason: #econnreset] on: Error do: [:e | e reason]
// => #econnreset
```

**Structured details (`Exception>>details`, BT-4174).** Natives that know more than the message says record it as structured details: `details` answers a `Dictionary` keyed by Symbol (empty when nothing was recorded), so read the value with `at:` instead of parsing the English `message`. For example, `Binary asString` on invalid UTF-8 answers `Result error:` holding a `parse_error` whose `#offset` is the byte offset of the first invalid sequence. A nested Beamtalk error stored in the details answers as an Exception and an absent (Erlang `undefined`) value as `nil`. Other values are the recorded terms as-is, without the FFI boundary coercions `reason` gets. Natives record text details (a File error's `#path`, `rename:to:`'s `#from`/`#to`) as `String`s, so `(File readAll: "missing.txt") error details at: #path` equals `"missing.txt"` (BT-4229).

```beamtalk
(Binary fromBytes: #(104, 101, 255)) asString error details at: #offset
// => 2
[Error signal: "boom"] on: Error do: [:e | e details]
// => #{}
```

**Re-raising unchanged: `pass` vs `signal` (BT-4057).** `e signal` on a caught exception raises a fresh `error` with a new stacktrace, so a caught `ExitError` or `ThrowError` comes back out as an error. `e pass` re-raises with the original Erlang class (`error`, `exit` or `throw`), reason and call sites, so an outer handler (or the process) sees the original failure: `exit: #normal` still ends the process normally. It re-raises the stacktrace captured when the exception was caught, with each frame's argument values reduced to its arity, as `e stackTrace` shows them. On an exception that was never caught (`Exception new pass`), `pass` behaves like `signal`.

**Where a class-side signal raises (BT-4115, BT-4270).** `Error signal: m`, `MyError signal`, `Error signal: m reason: r` and `Exception signalKind:class:selector:hint:` sent to a class *literal* raise in the calling process: when the compiler sees that the class method resolves to one of `Exception`'s class-side signal primitives, which need nothing from the class but its name, the call site raises through the primitive directly, without a class send. The exception is the same as a dynamic send (`cls signal: m`) raises. The shortcut is checked at run time, with the same static call key as other static class sends ([ADR 0142](ADR/0142-class-process-owns-only-class-state.md) §2, BT-4316): it is taken only while the send still resolves to `Exception`'s compiled primitive. A `class signal:` override (in a subclass, or added later by hot reload) or a runtime class-method fun that replaces it takes the ordinary class send instead, so the override runs, also from call sites compiled before it. An override on an *ancestor* of the receiving class counts as that ancestor's method, so it takes the ordinary class send too, and runs with the receiving class as `self` (BT-4307). `e stackTrace` builds its `StackFrame` objects each time it is read, not when the exception is caught, so class names are resolved at read time.

<!-- btskip: does not run as written: shutdown -->
```beamtalk
[(Erlang erlang) exit: #shutdown] on: Exception do: [:e | e pass]  // exits with #shutdown
```

In an actor's `!` cast, `handleInfo:` or `continueWith:` step, an `exit` with reason `#normal` or `#shutdown` stops the actor with that raw reason (so `onExit:` receives `#normal`, not an `{Exception, Stacktrace}` tuple); every other failure crashes with `{Exception, Stacktrace}` as described in ADR 0134. `{shutdown, Term}` is deliberately excluded and still crashes the actor. Known limitation: hand-written Erlang (runtime-path) actors still normalise every failure to an error.

For an FFI Result `r`, `r error` is an Exception (the type checker infers `Result(T, Exception)`, see "Inferred type of an FFI Result" above) and `r error reason` is the raw Erlang term. Comparing the Exception itself to a Symbol, as in `r error =:= #closed`, is always false, so the compiler warns: ``comparing an Exception to a Symbol with `=:=` is always false; use `r error reason` ``, with the hint ``did you mean `r error reason =:= #closed`?``. The warning covers `=:=`, `==`, `=/=` and `/=` (the negated forms are always true) in either operand order, for any `Exception`-typed expression compared with a Symbol literal. For an `Error`-typed value the hint also suggests `kind`, since a structured Beamtalk error usually records no raw `reason`. Silence a deliberate comparison with `@expect type`.

A `native:` method's wrapped error carries the Beamtalk `Class`/selector (e.g. `Type error in 'take:' on Stream`), whereas inline `(Erlang …)` FFI carries the Erlang-facing `ErlangModule` context (e.g. `Type error in 'atom_to_list' on ErlangModule`) — a documented limitation, since the proxy knows the MFA but not the calling class.

### Type Specs for Native Modules

When writing native Erlang modules that implement Beamtalk class methods, prefer the exported Dialyzer-facing types for `Result` and wrapped error values instead of bare `map()`. These types are primarily useful for Erlang `-spec` annotations and Dialyzer; Beamtalk's spec importer may resolve them to `Dictionary` in generated Beamtalk signatures rather than `Result(...)` / `Exception`.

| Type | Description |
|------|-------------|
| `beamtalk_result:t()` | Any Result (unparameterized) |
| `beamtalk_result:t(OkType, ErrType)` | Result with known ok/error types |
| `beamtalk_error:t()` | Exception tagged map (the wrapped error visible to Beamtalk) |

**Example specs:**

```erlang
-module(beamtalk_mylib).
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% Unparameterized — any Result
-spec 'readConfig:'(binary()) -> beamtalk_result:t().
'readConfig:'(Path) ->
    case file:read_file(Path) of
        {ok, Bin} ->
            beamtalk_result:from_tagged_tuple({ok, Bin});
        {error, Reason} ->
            Err0 = beamtalk_error:new(io_error, 'MyLib', 'readConfig:'),
            Err1 = beamtalk_error:with_details(Err0, #{path => Path, reason => Reason}),
            beamtalk_result:from_tagged_tuple({error, Err1})
    end.

%% Parameterized — precise ok/error types for Dialyzer
-spec 'parse:'(binary()) -> beamtalk_result:t(map(), beamtalk_error:t()).
'parse:'(Data) -> ...
```

These types are defined in:
- `runtime/apps/beamtalk_stdlib/src/beamtalk_result.erl` — `t/0` and `t/2`
- `runtime/apps/beamtalk_runtime/src/beamtalk_error.erl` — `t/0` and `error/0`

### FFI Collection Element Types

The spec importer carries **collection element types** from Erlang `-spec`
attributes (ADR 0075 amendment), so iterating an FFI-typed list binds block
parameters to the element type instead of `Dynamic`:

| Erlang spec | Imported Beamtalk type |
|-------------|------------------------|
| `[integer()]` | `List(Integer)` |
| `[{atom(), pos_integer(), atom()}]` | `List(Tuple(Symbol, Integer, Symbol))` |
| `{atom(), binary()}` | `Tuple(Symbol, Binary)` |
| `[term()]` / `tuple()` | `List` / `Tuple` (uninformative elements collapse to the bare type) |

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// allSendsIn/1 is specced [{atom(), pos_integer(), atom()}]:
sends := (Erlang beamtalk_method_source_scan) allSendsIn: source
sends do: [:s |
  // s is Tuple(Symbol, Integer, Symbol) — no annotation needed
  selector := s at: 1   // inferred Symbol
  arity := s at: 2       // inferred Integer
]
```

**Literal-index tuple access:** Sending `at:` with a *literal* integer index to
a value of a known `Tuple(T1, …, Tn)` type infers the element type at that
1-based index:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
pair := someTupleTyped     // Tuple(Symbol, Integer)
pair at: 1                  // inferred Symbol
pair at: 2                  // inferred Integer
```

A non-literal index (`pair at: i`) or an out-of-range literal falls back to
`Dynamic` — no false-positive warning. An untyped `tuple()` spec (unknown
arity) stays bare `Tuple`, so `at:` on it remains `Dynamic` as before.

### Number Literals

Integers and floats have three spellings beyond plain decimal digits. All of them are
ordinary `Integer` and `Float` values at run time; the spelling only matters in source.

**Radix integers** are written `<radix>r<digits>`: the radix is a decimal number from 2 to
36, and the digits are `0`-`9` and `A`-`Z` (upper or lower case) for that radix. A `-`
written directly in front is part of the literal.

```beamtalk
16rFF       // => 255
2r1010      // => 10
36rZZ       // => 1295
-16rFF      // => -255
16rFF + 1   // => 256
```

Radix integers have no practical size limit, like decimal ones (`16rFFFFFFFFFFFFFFFFFF` is
4722366482869645213695, a BEAM bignum); a literal over 10,000 characters is rejected. A radix outside 2-36 (`37r1`), a digit that is not
valid in the radix (`16rG`) and a missing digit (`16r`) are compile errors.

**Exponent floats** are a decimal number, an `e` or `E`, an optional `+` or `-`, and at
least one digit. A literal with an exponent is always a `Float`, even with no decimal
point:

```beamtalk
2.5e3 == 2500.0 // => true
1e-3 == 0.001   // => true
1e3 == 1000.0   // => true
1e3 class       // => Float
```

A float prints in the shortest form that reads back as the same number, and which form that
is depends on the value: `1e2` prints `100.0`, while `1e3` and `1000.0` both print `1.0e3`.

An exponent with no digits (`1e`) is a compile error, and so is a literal that overflows a
64-bit float (`1e309`: "Float literal out of range").

**`Float` has no NaN and no infinity on the BEAM.** Erlang floats are always finite, so
arithmetic that would overflow or be undefined raises an error instead of producing an
unordered or infinite value. For that reason `Float` has no `isNaN`, `isInfinite` or
`Float infinity` (removed in BT-6405; they only ever answered `false` or raised). To test
for overflow, catch the error; for an unbounded limit use a `#infinity` Symbol where an API
takes one (for example a supervisor's `shutdown`).

`beamtalk fmt` keeps the spelling you wrote (`16rFF` stays `16rFF`, `1e-3` stays `1e-3`).

### List Cons Literal

`#(head | tail)` builds a list by prepending to an existing list, the expression form of
Erlang's `[H | T]`. Several heads may come before the `|`, and the tail is any unary
expression (parenthesise a binary or keyword send). The tail list is not changed:

```beamtalk
tail := #(1, 2, 3)
#(0 | tail)        // => #(0, 1, 2, 3)
#(1, 2 | #(3, 4))  // => #(1, 2, 3, 4)
#(1 | #())         // => #(1)
```

The same form is a pattern, in a `match:` arm and on the left of `:=`: see
[List Patterns](#list-patterns-bt-5301).

### Tuple Literals (ADR 0136)

`{e1, e2, ...}` builds a raw Erlang tuple (class `Tuple`). It is the expression
form of the `{a, b}` tuple pattern, and the value is exactly the Erlang term:
symbols and `true`/`false`/`nil` are atoms, so `{#active, false}` is Erlang's
`{active, false}`. This makes FFI option lists read like the Erlang docs:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
(Erlang gen_tcp) listen: port with: #(#binary, {#active, false}, {#reuseaddr, true}, {#backlog, 1024})

pair := {#backlog, opts at: #backlog}   // elements are keyword-level expressions
{#ok, 1} =:= (Tuple withAll: #(#ok, 1)) // => true
{#a, 1} at: 2                           // => 1  // inferred Integer
single := {#ok}                          // 1-tuple
empty := {}                              // 0-tuple
opts := #({#local, path}, {#nodelay, true},)  // trailing comma is allowed
```

- Elements are separated by `,` — Smalltalk's `{a. b}` brace-array form is a
  syntax error (`.` separates statements). A cascade or assignment inside an
  element needs parentheses, as in a list.
- At the start of a statement, `{a, b} := x` is still a destructuring
  assignment; `{a, b} size` is an expression. `{a, b} := {b, a}` swaps.
- A tuple literal infers the positional type `Tuple(T1, …, Tn)`, so `at:` with a
  literal index is typed (see above). `{}` infers as bare `Tuple`.
- The same positional type can be written as an annotation — parameter, return,
  `state:` and local — with any number of element types (`Tuple()` is bare
  `Tuple`). An annotated tuple behaves exactly like an inferred one:

  <!-- btskip: method or declaration shown without its enclosing class -->
  ```beamtalk
  marker -> Tuple(Symbol, Reference | Nil) => {#emitted, self.spanContext}

  countOf: entry :: Tuple(Symbol, Integer) -> Integer => entry at: 2   // inferred Integer
  ```

  `Tuple(A, B)` is assignable to bare `Tuple`, and a bare `Tuple` (or `Dynamic`)
  flows into `Tuple(A, B)` gradually. Element types are checked slot by slot, and
  an arity mismatch between two positional tuple types (`Tuple(A, B)` vs
  `Tuple(A, B, C)`) is a type error.
- **`{#ok, x}` is a `Tuple`, not a `Result`.** FFI `ok`/`error` conversion
  (ADR 0076) applies only to values *returned* from Erlang; arguments pass
  through unchanged. Use `Result ok:` / `Result error:` to build a `Result`.
- To interpolate a tuple literal in a string, add a space: `"pair: { {a, b} }"`.
  `"{{...}}"` is rejected as a mistaken literal-brace escape.
- The `#()` List literal takes arbitrary expressions as elements, unlike
  Smalltalk's literal-only arrays: `#(code)` with a bound variable, or
  `#((Point x: 1 y: 1))`, evaluates its elements.
- Tuple literals are not supported inside `when:` guards (nor are list literals).
- Caveat: a tuple whose first element is a runtime tag atom (`#beamtalk_object`,
  `#beamtalk_supervisor`) is misclassified by the runtime's class lookup. This
  is not new — `Tuple withAll:` behaves the same.

### FFI Type Stub Files (ADR 0075 Phase 2)

When the auto-extracted Erlang `-spec` types are missing or imprecise for a module, you can provide hand-written type stubs in a project's `stubs/` directory. Each `.bt` file there uses `declare native:` to declare type signatures for Erlang module functions:

<!-- btskip: syntax sketch, not a complete evaluable program -->
```beamtalk
/// Type declarations for Erlang module `lists`.
declare native: lists
  reverse: list :: List(T) -> List(T)
  seq: from :: Integer to: to :: Integer -> List(Integer)
  member: elem :: T in: list :: List(T) -> Boolean
```

Stub signatures use the same syntax as Protocol method signatures — parameter names with optional `:: Type` annotations and an optional `-> ReturnType` — but never have a `=>` body. Unary functions use a bare name:

<!-- btskip: does not run as written: 'declare native:' is only valid in stubs/ directory -->
```beamtalk
declare native: erlang
  node -> Symbol
  self -> Pid
```

The types may name your protocols and type aliases, `Engine & Named` or `Conf` for `type Conf = #{#engine => Engine}`, and an argument is checked against them as in a send to a method.

`declare` is a contextual keyword — it remains a legal identifier everywhere else.

**Build integration:** `beamtalk build` and `beamtalk lint` automatically scan the project's `stubs/` directory (no `beamtalk.toml` config needed). Stub declarations merge into the FFI type registry at **function/arity granularity**: a stub for `lists:reverse/1` overrides only that entry; `lists:nth/2`, not declared in the stub, still uses the auto-extracted type from the `.beam` file.

**Version-drift detection:** A stub function/arity that doesn't exist in the corresponding `.beam` module's real exports produces a warning anchored to the stub file, so stubs stay in sync with the Erlang modules they describe.

**Restrictions:**
- `declare native:` is only valid in `stubs/` — using it in `src/` is a hard compile error.
- Stubs resolve in three layers: the project's own `stubs/`, the bundled stubs of its dependencies, then the distribution stubs.

**Generating stubs:** Use `beamtalk generate stubs` to bootstrap stub files from `.beam` abstract code:

```bash
beamtalk generate stubs lists maps string
# Output: stubs/lists.bt, stubs/maps.bt, stubs/string.bt
```

### Loading Code into the Workspace

Beamtalk source files are loaded into the live workspace via the `Workspace` class-side facade (there is no `:load` REPL command). Loaded classes are immediately available — existing actors pick up new code on next dispatch.

<!-- btskip: reads files that a checkout does not have -->
```beamtalk
// Load one file (works from compiled code and MCP too)
Workspace load: "examples/counter.bt"
// => #(Counter)

// Recompile every changed file of the project (needs beamtalk.toml);
// the REPL shortcut is `:sync`
Workspace sync

// Reload a specific class from its source file
Counter reload
// => Counter  (recompiled and hot-swapped)
```

`Workspace load:` takes a single file; a directory raises an error. Use `Workspace sync` to load a whole project.

Each of them shows the warnings and hints of the files it compiles, those that `beamtalk build` shows, with the file and the line. A file that did not change is not compiled again, so its warnings are not repeated.

See [Workspace and Reflection API](#workspace-and-reflection-api) for the full `Workspace` facade interface.

---

## Gradual Typing (ADR 0025)

Beamtalk supports **optional type annotations** and **typed classes**. Type checks are compile-time warnings (not hard errors), so interactive workflows remain fast.

### Typed Class Syntax

```beamtalk
typed Actor subclass: TypedAccount
  state: balance :: Integer = 0
  state: owner :: String = ""

  deposit: amount :: Integer -> Integer =>
    self.balance := self.balance + amount
    self.balance

  balance -> Integer => self.balance
```

### `late` Slots (ADR 0124)

**A nilable slot is not automatically a `late` candidate.** The question
`late` answers is narrow: is this slot acquired exactly once, by an
explicit lifecycle call, and correct for as long as it stays assigned —
never whether its type merely *permits* `nil`. Most nilable slots in real
Beamtalk code use `nil` to mean something else, and converting them to
`late` would be wrong. Exdura's timer manager resolves its dependencies by
name on **every** read, deliberately, so that a supervisor restart of
either dependency is picked up automatically instead of leaving a stale
reference behind:

```beamtalk
typed Actor subclass: TimerManager
  // (ADR 0079) instead of passing live refs, since neither exists yet
  // when the child spec is built. `engine`/`eventStore` resolve fresh by
  // name in that case, so a `rest_for_one` restart of either is picked up
  // automatically instead of leaving a nil/stale field.
  state: engine :: WorkflowEngine | Nil = nil
  state: eventStore :: EventStore | Nil = nil
```

An ordinary method (`currentEngine`/`currentEventStore`, on the sibling
`ExduraClient`) does the by-name lookup on every call. If `engine` were
converted to `late state: engine :: WorkflowEngine` and assigned once from
a resolved reference, a later restart of `WorkflowEngine` would leave the
stale pid behind, unnoticed — exactly the failure this slot exists to
avoid, and exactly what `late` cannot express: a `late` slot is
absent-or-assigned, never "assigned, but now to the wrong thing." So the
distinguishing question is never *"can this hold `nil`?"* — it is **"would
a stale, already-assigned value here be wrong?"** If yes, the slot stays
nilable and keeps resolving fresh in an ordinary method, the way
`currentEngine` does — that method stays a method, not a slot kind; `late`
has no "recompute on every read" mode and does not try to. Convert only a
slot in the other shape: acquired exactly once by an
explicit lifecycle call (open a subprocess, start a listener, attach a
resource) and correct for the rest of that resource's life — Symphony's
`CodexClient proc` below.

`late` is a declaration-level modifier on `state:` for a slot
in that second shape — legitimately unassigned after `initialize`, acquired
later by an explicit lifecycle call — instead of being declared nilable and
nil-checked at every read:

```beamtalk
typed Actor subclass: CodexClient
  late state: proc :: Subprocess   // not `proc :: Subprocess | Nil = nil`
  state: workspacePath :: String

  launch -> Nil =>
    self.proc := Subprocess open: "/bin/bash" args: #() dir: self.workspacePath
```

The modifier precedes the declaration keyword, matching the class-header
modifier position (`sealed typed Actor subclass: …`). It requires a type
annotation, and that type must not admit `Nil` and must have no default
value — a `late` slot has exactly two states, absent and assigned, and its
declared type is always non-nilable. **Five compile-time Errors govern
where `late` may appear:**

1. `late field:` on a `Value` — a Value is fully constructed and never
   reassigned (below).
2. `late state:` with no type annotation — the point of
   `late` is a non-nilable *declared* type, and an untyped slot already
   defaults to `nil` with no check.
3. `late state:` on a type that admits `nil` — a syntactic
   `T | Nil`, but also `Object` and `ProtoObject` (`nil` is an instance of
   both), `Dynamic` (which accepts every value unchecked), and any alias
   or protocol that admits `nil`. A slot whose type already admits `nil`
   is never in the state `late` describes.
4. `late state:` with a default value — a slot with a
   default is never unset.
5. `late state:` on a `native:` Actor, or `late state:`/`field:` on
   `Object` — already errors before `late` is even considered (ADR 0056
   forbids `state:` on a `native:` Actor; ADR 0067 gives `Object` no
   instance data at all), and `late` does not change that.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
late state: x            // error (2): requires a type annotation
late state: x :: T | Nil // error (3): drop `late` or narrow the type to exclude nil
late state: x :: Object  // error (3): `nil` is an `Object`, so the type admits nil
late state: x :: T = v   // error (4): a slot with a default is never unset
```

`late` is rejected on a Value's `field:` (error 1) — a Value is fully
constructed by `new`/`new:`/its keyword constructor and never reassigned,
so "assigned later" has no meaning; make the field optional
(`| Nil = nil`) or hold the resource in an Actor instead. Outside
declaration position `late` stays an ordinary identifier (`late := 1`) or
method name.

**Slot kinds and `fieldKinds`/`allFieldKinds`.** Every declared slot has a
*kind* — `#eager` (the default, no modifier) or `#late` — reflectable via
`Behaviour>>fieldKinds` (this class's own slots only) and `allFieldKinds`
(this class's plus every inherited slot, the flattened chain, mirroring
`fieldNames`/`allFieldNames`):

```beamtalk
CodexClient fieldKinds
// => #{#proc => #late, #workspacePath => #eager}
```

This draws the identical instance-vs-declared line `fieldNames`/
`allFieldNames` already draw (ADR 0035): **`Cls fieldKinds`/
`Cls allFieldKinds` answer the declared schema** — a `late` slot is always
listed there, assigned or not — while **an instance's `fieldNames` answers
the keys actually present in its state map**, so an unassigned `late` slot
is *not* listed there. That is why `c fieldNames` silently omitting `#proc`
and `c hasField: #proc` answering `false` read as the same fact seen from
two angles, not a contradiction: one reports declared shape, the other
reports assignment.

A `late` slot is excluded from the post-`initialize` definite-assignment
check. Reading it before assignment raises `UninitializedStateError` —
and "before assignment" means exactly that its key is absent from the
state map. Presence — not value — is assignment: if an open-world writer
(`spawnWith:` with a non-literal map, `fieldAt:put:`, `perform:`) has
planted a `nil` there without going through ordinary `self.slot :=`
assignment, the key is present and the read answers `nil`, exactly as
`hasField:` reports it assigned (BT-4061). `late` does not make a
non-nilable declared type sound against those writers; it makes the direct
read and `hasField:` agree on what "assigned" means. `self.slot` (or
`fieldAt: #slot`) is the raising direct read; `hasField: #slot` is the
non-raising presence test to ask first — `Object`'s `hasField:`/
`clearField:` (ADR 0035's `field`-prefixed reflection family) make a
`late` slot usable, not just declarable: `hasField:` answers whether it is
currently assigned, and `clearField:` returns it to unassigned so it can be
acquired again (`maps:remove`, not a sentinel value):

```beamtalk
typed Actor subclass: CodexClient
  late state: proc :: Subprocess
  state: workspacePath :: String

  launch -> Nil =>
    self.proc := Subprocess open: "/bin/bash" args: #() dir: self.workspacePath

  stopProcess -> Nil =>
    (self hasField: #proc)
      ifTrue: [self clearField: #proc]
    nil
```

`hasField:` and `clearField:` are declared on `Object`, so they answer for
every receiver, not only `late`-slot actors: `hasField:` on a `Value`
answers whether the named field is declared, and on a primitive (`Integer`,
`String`, …) always answers `false` — never raises. `clearField:` on a
`Value` is the same "Cannot modify slot on value type" error `fieldAt:put:`
already raises, since a `Value` is fully constructed and never reassigned.
A class has no slots (ADR 0153), so none of these reflection sends reach a
class: `SomeClass fieldAt: #x`, `fieldAt:put:`, `hasField:` and `clearField:`
raise `does_not_understand`, as does `self fieldAt: #x` inside a class method.
Read a class's constant with its class method (`SomeClass x`). A class that
defines a class method of one of those names answers it on every route.

**Supplying a `late` slot via `spawnWith:` counts as assigned** — this is
legitimate dependency injection (substituting a value for a slot normally
acquired by a lifecycle call), not a violation of "absent until assigned":
see the `spawnWith:`-injection clause beside the `spawnWith:` key-checking
rule in [Actor Message Passing](#actor-message-passing) below.
**Converting a slot between eager and `late` (or back) is a shape
change and bumps `shapeVersion:`** — see
[Chain and reconcile semantics](#chain-and-reconcile-semantics) for the
reconcile-table row and the reload-time tooling finding that flags a flip
landing without a version bump.

**Unguarded late-slot reads in lifecycle hooks.** A direct `self.slot` read
of a `late` slot inside `terminate:` or `handleInfo:` (or one level of
self-send from either) that isn't guarded by `(self hasField: #slot)
ifTrue: [...]` produces a compile-time warning (`unguarded-late-read`
diagnostic category). In `terminate:` a raised error is swallowed
(`terminate/2`'s dispatch is `try`-wrapped), so an `UninitializedStateError`
from an unguarded read there never surfaces and the cleanup is silently
skipped. In `handleInfo:` the error crashes the server (ADR 0134), so an
unguarded read turns an ordinary message into a crash and restart. The
fix is the `hasField:` guard shown above, not a suppression — like
`definite-assignment`, there is no site-level `@expect` category for this
diagnostic. Per-project severity is configurable via the `[diagnostics]`
table (`unguarded-late-read` key — see the
[Package Management guide](beamtalk-packages.md#diagnostics-section)).

### Definite Assignment (ADR 0124)

The compiler checks, at a class's construction site, that every declared,
typed, non-nilable, no-default, non-`late` slot is guaranteed a real value —
the same predicate ADR 0078's runtime backstop already used for Actors, now
also checked statically, and now for Values too.

**The predicate.** A `state:`/`field:` slot *requires definite assignment*
when it carries a type annotation, has no default value, its declared type
does not admit `Nil` (resolving [aliases](#named-type-aliases-type-declarations-adr-0108)
and intersection/negation operators), and it is not declared `late`:

<!-- btskip: syntax sketch, not a complete evaluable program -->
```beamtalk
state: count :: Integer            // requires assignment
state: label :: String | Nil       // no — Nil is a valid value
state: count :: Integer = 0        // no — has a default
state: count                       // no — untyped, defaults to nil
late state: proc :: Subprocess     // no — declared assigned later (see above)
```

**Where it reports: the construction site, not the declaration.** A
declaration alone is not enough evidence — the slot might be supplied at
every real call site — so the diagnostic fires on `Cls spawn` / `Cls new`,
or a literal-map `Cls spawnWith: #{...}` / `Cls new: #{...}` that omits the
slot; only a *literal* map is inspected, the same boundary the `spawnWith:`
key-checking rule above uses:

<!-- btskip: does not run as written: Cannot call 'spawn' on Connection -->
```beamtalk
typed Actor subclass: Connection
  state: socket :: Socket
  state: retries :: Integer = 0

Connection spawn
//         ^ warning: `Connection` declares `socket :: Socket` with no
//           default, and no `initialize` in its chain assigns it.
//           `Connection spawn` supplies no `socket`, so it may raise
//           `UninitializedStateError`
```

**The four fixes**, named in the diagnostic's hint: supply the slot at the
construction site, give it a default value, widen its type to admit `Nil`,
or declare it `late` (Actors only, since `late field:` is rejected on a
Value — see above).

**The Actor/Value asymmetry.** For an `Actor subclass:`, this diagnostic is
an early warning in front of ADR 0078's existing runtime check — a spawn it
flags was already going to raise `UninitializedStateError`, just later, at
spawn time instead of at compile time. **For a `Value subclass:`, it is the
*only* check there is** — Values have no `initialize` and no
post-construction runtime validation, so `StoredSnapshot new` on a
typed-no-default field silently yields an instance holding `nil` behind a
declared non-nilable type, with nothing to catch it at runtime. That makes
the default `Warning` severity a real gap, not merely an advisory one, for a
Value-heavy codebase — see escalation below.

**The deserialization limit.** A Value built by deserialization has no
construction site at all:

```beamtalk
typed Value subclass: StoredSnapshot
  field: state :: ReplaySnapshot   // typed, no default

  class fromBinary: content :: Binary -> StoredSnapshot =>
    result :: StoredSnapshot := Binary deserialize: content
    result
```

`Binary deserialize:` is not `new`/`new:`, so the check never inspects this
site — the local type annotation on `result` is an assertion at a
type-erasure boundary, not something the checker can verify, and nothing is
reported here (consistent with the open-world silence of
[ADR 0100](ADR/0100-open-world-diagnostic-policy.md) where knowledge is
absent). A class in this position should default the field or widen it to
`| Nil`.

**Severity and `@expect`.** The diagnostic is `Warning` when the checker's
knowledge is complete — the ancestor chain is fully known, no ancestor is
`native:`, and (for Actors) no `fieldAt:put:`/`perform:` write anywhere in
the class is invisible to the must-analysis — and `Hint` otherwise. There is
**no dedicated `@expect` category** for this diagnostic, by design: `late`
is the language construct that opts a slot out, not an annotation that
silences a warning about it. A test that deliberately constructs an
instance with the slot left unassigned suppresses the diagnostic with
`@expect all`.

**Escalating to `Error`.** Per-project severity is
[ADR 0100](ADR/0100-open-world-diagnostic-policy.md) Rule 3's `[diagnostics]`
table (`definite-assignment = "error"` in `beamtalk.toml` — see the
[Package Management guide](beamtalk-packages.md#diagnostics-section)).
Because a Value's `Warning` has no runtime backstop, a Value-heavy codebase
has more reason to make that escalation than an Actor-heavy one — provided
the bare-`new`-override check is in place: a class that defines its own
`class new`/`new:` already exempts that construction site, the same as any
other override of the auto-generated constructor.

### Annotation Forms

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// Unary return annotation
getBalance -> Integer => self.balance

// Keyword parameter annotation
deposit: amount :: Integer => self.balance := self.balance + amount

// Binary parameter + return annotation
+ other :: Number -> Number => other

// Multiple keyword parameters with annotations
sum: left :: Integer with: right :: Integer -> Integer => left + right

// Union type annotations parse (full checking is phased in)
maybeName: flag :: Boolean -> Integer | String =>
  ^flag ifTrue: [1] ifFalse: ["none"]

// Self return type — resolves to the static receiver class at call sites
// (only valid in return position, not parameters)
select: block :: Block(E, Boolean) -> Self =>
  self species withAll: (self inject: #() into: [:acc :each |
    (block value: each) ifTrue: [acc addFirst: each] ifFalse: [acc]
  ]) reversed

// At call sites, Self resolves to the static receiver type:
// (aList select: [:each | each > 0])  — inferred return type: List(Integer)
// (aSet select: [:each | each > 0])   — inferred return type: Set(Integer)

// Self(R) — the receiver's class with new type arguments (see below)
collect: block :: Block(E, R) -> Self(R) =>
  self species withAll: (self inject: #() into: [:acc :each |
    acc addFirst: (block value: each)
  ]) reversed

// Self also substitutes inside nested generic return types
class named: name :: Symbol -> Result(Self, Error) => ...
// (Counter named: #c) — inferred return type: Result(Counter, Error)

// On parameterised receivers, Self preserves type arguments:
// (Box(Integer) new) someMethod — where someMethod -> Result(Self, Error)
//   inferred return type: Result(Box(Integer), Error)

// Self class — the receiver's metatype, i.e. the class object (ADR 0083).
class -> Self class => @intrinsic "class"
// (Counter new) class — inferred type: the metatype-of-Counter (rendered
// `Counter class`). Sends are routed class-side: `(Counter new) class new`
// infers a Counter instance, and `(Counter new) class instanceCount`
// type-checks against Counter's class-side methods.

// <ClassName> class — a named class metatype annotation.
// Valid in any type position (fields, parameters, return types, locals).
// Resolves to the metatype-of-<ClassName> (a tracked type, ADR 0083), so
// class-side methods on that class resolve without false DNU warnings, and a
// class value flows with type through variables, collections, and FFI returns.
// The metatype is name-only — the class object is unparameterized (ADR 0068),
// so there is no `List(E) class`, only `List class`. Type-erased at runtime.
field: actorClass :: Actor class | nil = nil
// After `actorClass isNil ifTrue: [^nil]`, actorClass is narrowed to
// `Actor class` — class-side methods like `isSupervisor` type-check.

// Class literal inference: a bare class literal (`Counter`) infers as the
// metatype `Counter class`, so class values stored in variables, collections,
// or returned from FFI calls route class-side sends correctly without annotation.
klass := Counter            // inferred Counter class (the metatype)
klass new                   // inferred Counter (an instance)
klass instanceCount         // resolves class-side method

// Metatype subtyping: `C class <: Class <: Behaviour <: Object`, so a class
// value satisfies `:: Class` / `:: Behaviour` parameters and `List(Behaviour)`
// FFI returns. `new` on a *concrete* class metatype infers an
// instance of that class; on an *abstract* class (e.g. `Collection`,
// `Behaviour`) it stays Dynamic — instantiating an abstract class is an error.

// <Protocol> class — a protocol metatype annotation (ADR 0144). For a
// protocol `P`, `P class` is the class object of *any* class conforming to
// `P`: `C class <: P class` iff `C conformsTo: P` (the same structural check,
// open-world rules included). Sends resolve against `P`'s `class`
// requirements (typed from their declared signatures), then the class-object
// protocol every class answers (`name`, `printString`, `respondsTo:`, …).
// `new` infers `P` unless `P` declares `class new`. A value that
// *is* a protocol object is typed `:: Protocol`. See Class Method Requirements.
field: transport :: Transport class = TCPTransport
// `self.transport send: s data: d` is checked against `Transport`'s
// `class send:data:` requirement and typed `Result(Nil, Object)`.

// Block parameter annotations — accepted by the parser and preserved by
// `beamtalk fmt`. A union (or `&`/`\` chain) needs grouping parens so its
// `|` doesn't swallow the block's own `|` parameter separator.
#(1, 2, 3) collect: [:x :: Integer | x + 1]
self run: [:x :: (Integer | String) | x]
```

**`Self(T)` — the receiver's class with new type arguments.** A method on a generic class may declare `-> Self(T1, …, Tn)`: the receiver's own class, with the *declaring* class's type parameters replaced, in order, by `T1…Tn`. `Collection(E)` declares `collect:` and both `parallelCollect:` forms `Block(E, R) -> Self(R)`, so mapping changes the element type and keeps the class: a `List(Integer)` collected to strings is a `List(String)`, a `Set(Integer)` a `Set(String)`, and a `Dictionary(K, V)` (which extends `Collection(V)`) a `Dictionary(K, R)` — a receiver parameter the declaring class's parameter does not land in keeps its argument. A receiver class that fixes the parameter (`Interval` extends `Collection(Integer)`) has nowhere to put `R`, so the result is the declaring class re-parameterised, `Collection(R)`; `Interval` overrides `collect:` to say `List(R)`. A class with no type parameters that inherits the declaring class unparameterised (`Tuple`, `String`) answers its own class, as plain `Self` does. An untyped block gives `Dynamic` for `R`. Inside the declaring method the body is checked against the declaring class re-parameterised (`Collection(R)`), and an override's return type must fit `Self(…)` as it resolves for the overriding class (`List>>collect: -> List(R)`, `Interval>>collect: -> List(R)`, `String>>collect: -> String`). `Self(…)` is only allowed as the whole return type of an instance method on a generic class, with one argument per type parameter: in a parameter, field, local, protocol, class-side method or nested type (`Self(R) | Nil`) it is an error, as are `Self(…)` on a class with no type parameters and the wrong number of arguments.

A `-> Self class` method must answer the receiver's own class or a subclass of it: `species -> Self class => List` on a class that is not a `List` is an error, because a subclass's receiver would get the wrong class back. Declare the class it answers instead (`species -> List class => List`).

### Current Semantics

- Type mismatch diagnostics are warnings, never compile-stopping errors. The exceptions are a `-> Self class` method that answers a class outside its own hierarchy (see above), a destructuring pattern that is certain to fail (the wrong number of elements, or a literal of the wrong kind), and [match exhaustiveness](#match-expression): a `matchExhaustive:` that is not proven exhaustive, and a `match:` with constructor arms (`Result ok:`) that leaves out a variant.
- Invalid annotation forms (e.g., `Self` in parameter position) are errors.
- `typed` classes require parameter/return annotations on non-primitive methods.
- Data annotations (`field: x :: Integer = 0` on Value, `state: x :: Integer = 0` on Actor) are checked for defaults and assignments. When a type annotation is present, the default value is optional (`field: x :: Integer` / `state: x :: Integer`) — the type annotation is the contract, and `nil` is used internally.
- Local variable annotations (`name :: Type := expr`) declare the binding's type at type-erasure boundaries. See [Local Variable Type Annotations](#local-variable-type-annotations) below.
- Complex annotations (e.g., unions/generics) are parsed and accepted; deeper checking is phased in.
- Block parameter annotations (`[:x :: Integer | ...]`) type the parameter and win over any inferred type (BT-4102); an annotation unrelated to the expected parameter type warns. A union, `&` or `\` type goes in parentheses, `[:x :: (Integer | String) | ...]`, because the first `|` ends the block's parameters; without them it is a compile error that shows how to write it (BT-7098). Without an annotation, parameter types are inferred from the enclosing message signature, from a method's declared `-> Block(P, R)` return type (block literal as the tail expression or a top-level `^`), or from an annotated local (`f :: Block(P, R) := [:x | ...]`). Block literals inside `#{...}`/`#(...)` literals get no push-down; annotate their parameters. A method-local or class-level type variable in a method or block parameter annotation (`foo: x :: E`, `[:y :: E | ...]`) resolves through the enclosing method's substitution, which inside the method body is the identity: `E` is a rigid placeholder, the same type a `-> E` return annotation names, so it flows between parameters, block parameters and the return type without warnings. It is never `Dynamic`, never the callee's binding for a same-named variable, and is treated as compatible with any type in mismatch checks (BT-4210).
- Override and protocol-conformance return types are checked: a subclass method whose return type is incompatible with the parent's declared return type now warns, and a `uses:` provision whose return type is incompatible with the protocol's declaration now warns (BT-4175). Parameter types were already checked. An override's parameter may be wider than the parent's and its return type narrower, never the other way round. A class and a protocol compare by conformance: a parent's `Circle` parameter may become `Drawable` when `Circle` conforms, and a parent's `-> Drawable` may become `-> Circle`.
- `Self` in return position resolves to the static receiver class. Using `Self` as a parameter type is an error (unsound with subclassing).

### Names a Variable Cannot Have

`nil`, `true`, `false`, `self` and `super` have a fixed meaning. As the name of a local variable, a method or block parameter, or a variable in a pattern, they are a compile error (BT-7322); only `nil` may stand in a `match:` arm, where it tests for `nil`. A variable named `nil`, `true`, `false` or `super` could never be read back. One named `self` could, but only in part: `self name` would go to the variable, while `self.name` would still read a field of the method's receiver.

```beamtalk
nil := 5
// => ERROR: `nil` cannot be the name of a local variable
[:true | true] value: 5
// => ERROR: `true` cannot be the name of a block parameter
```

A block parameter may be `self`: a method given to a [`ClassBuilder`](#programmatic-class-creation-classbuilder-adr-0038--adr-0084) as a block takes its receiver that way (`[:self | self name]`). In any other block, use another name, because of that same split. A field may have any of the five names, because it is always read through its receiver (`self.nil`).

### Local Variable Type Annotations

Local variables can carry a type annotation using `name :: Type := expr`. The declared type overrides the inferred type of the right-hand side, which is useful at type-erasure boundaries (FFI returns, deserialization, untyped APIs). The annotation is erased at codegen — there is no runtime effect.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
x :: Integer := 42
dict :: Dictionary := Binary deserialize: content
name :: String | nil := dictionary at: "name"
r :: Result(Integer, Error) := computeSomething
```

Supported type forms: simple (`Integer`), parametric (`Result(T, E)`), and union (`String | nil`).

**Type checking:** The compiler warns when the RHS type is unrelated to the declared type (e.g., `x :: Integer := "hello"`). Narrowing assertions — where the declared type is more specific than the inferred type, or the right-hand side is `Dynamic` or `Object` — are accepted (BT-2015), but nothing checks them at runtime: `n :: Integer := opts at: #max` is an **unchecked cast**, and if the claim is wrong the failure shows up later and somewhere else. They are visible in two places (BT-4719):

- `beamtalk type-coverage` reports them as their own category: a narrowing-cast count per class and in total, and each one listed under `--detail`. They are not subtracted from the coverage percentage.
- An annotation written through a [type alias](#named-type-aliases-type-declarations-adr-0108) is judged by what the alias stands for: `n :: Count := …` with `type Count = Integer` is counted and linted like `n :: Integer := …`.
- An opt-in `narrowing-cast` lint flags each one. It is **off by default**, so no package gains a warning until it opts in: set `narrowing-cast = "lint"` (or `"hint"`, `"warn"`, `"error"`) under `[diagnostics]` in `beamtalk.toml`. No `@expect` category suppresses it; `@expect all` does.

Redundant annotations (`ex :: Exchange := self exchange`, the "Redundant type annotation" lint) and widening annotations (`status :: Integer | Nil := nil`) are not narrowing casts and behave as before. `Dynamic` and `Never` RHS types are always accepted. Checked casts are a separate design question (BT-4772).

### Dynamic Type Visibility (ADR 0077)

When the compiler cannot determine an expression's type, it infers `Dynamic`. Beamtalk makes Dynamic visible so you can see exactly where the compiler lacks type information and why.

#### Dynamic with Reasons

Each `Dynamic` type carries a reason explaining why the type could not be determined:

| Reason | Description | What to fix |
|--------|-------------|-------------|
| unannotated parameter | Parameter has no type annotation | Add `:: Type` to the parameter |
| unannotated return | Method has no return type and body could not be inferred | Add `-> Type` return annotation |
| dynamic receiver | Receiver is Dynamic, so message send result is Dynamic | Fix the receiver's type first |
| ambiguous control flow | Control flow produces incompatible types | Add type annotations to branches |
| untyped FFI | Erlang FFI call with no spec or all-Dynamic spec | Add `-spec` to the Erlang module |
| unresolved selector | The receiver's class is known but no visible method answers the selector, and the checker cannot enumerate the class's whole method surface (a `doesNotUnderstand:args:` override, or an ancestor it cannot see). When it can prove the method is absent it reports does-not-understand instead, and the result is not warned on again | Check the selector spelling; use `@expect type` if the class answers it dynamically |
| *(none)* | Fallback — no specific reason available | Shown as plain `Dynamic` |

#### LSP Hover

When hovering over an expression in the editor, the LSP shows the inferred type including Dynamic with its reason:

```text
Identifier: `handler` — Type: Dynamic (unannotated return)
Identifier: `result` — Type: Dynamic (dynamic receiver)
Identifier: `data` — Type: Dynamic (unannotated parameter)
Identifier: `count` — Type: Integer
```

When the reason is Unknown, the hover shows just `Type: Dynamic`. Previously, Dynamic expressions showed no type information at all — the type line was omitted entirely.

### Unknown Type Names

A name in a type annotation must be a class, protocol, type alias or type parameter. One that is none of these is reported as `unknown type`, with a suggestion when a known name is close, in every class, typed or not (BT-6523). Without the warning, a typo would make the annotation an unknown type, which the checker accepts anywhere, so the method would silently be untyped. Every position is checked: `type` alias bodies, superclass and `uses:` type arguments, state, parameters, returns, block parameters, typed locals and the parts of a composite type (`List(Strng)`, `Strng | Nil`, `Block(Strng, Integer)`).

```beamtalk
Value subclass: Tag
  label: s :: Strng -> String => s   // warning: unknown type `Strng`
                                     //          (did you mean `String`?)
```

A class defined in another file of the package or in a dependency is known. In a package (a directory with a `beamtalk.toml`), a name that none of them declares is reported even when the package has only one class; a file compiled without its project is not checked for unknown names when it sees no other class. The warning belongs to the `unresolved_class` category, so `@expect unresolved_class` suppresses it for a class that exists only at runtime. A superclass that none of them declares is reported in the same category (``Unknown superclass `Vlaue`, so `Kid` is compiled as an actor``).

### Typed Class Diagnostics

`typed` classes opt into thorough type checking. In addition to requiring parameter and return annotations on methods, `typed` classes produce warnings for:

#### Missing State Field Annotations

State fields without type annotations produce a warning:

```beamtalk
typed Actor subclass: BankAccount
  state: balance = 0          // warning: Missing type annotation for state field
                               //          `balance` in typed class `BankAccount`
  state: owner :: String = ""  // OK — annotated
```

#### Dynamic Inference Warnings

When an expression in a `typed` class infers as Dynamic (for a root-cause reason like `unannotated parameter` or `unannotated return`), the compiler warns. Propagated reasons like `dynamic receiver` are not warned on separately since the root cause already has its own warning.

```beamtalk
typed Actor subclass: BankAccount
  process: handler =>
    handler doWork    // warning: expression inferred as Dynamic in typed class
                      //          `BankAccount` (unannotated parameter)
```

### Suppressing Type Warnings with `@expect type`

When Dynamic dispatch is intentional (e.g., a method that deliberately accepts any object), suppress the warning with `@expect type` on the preceding line:

```beamtalk
typed Actor subclass: BankAccount
  process: handler =>
    @expect type
    handler doWork    // no warning — suppressed
```

`@expect type` suppresses all type-related warnings on the next expression, including type mismatches, does-not-understand hints, and Dynamic inference warnings. `@expect all` also works as a broader suppression.

A directive that matches nothing is reported as stale. The exception is a file checked without the types of Erlang functions, as `lint`, `check` and `build` check a `.bt` file outside any package: there a `type`, `dnu` or `all` directive (and the other categories that rest on inferred types) is never called stale, because the finding it suppresses may need those types. Likewise a directive that lists several categories is stale only when every one of them was checked: `build` does not judge `@expect dead_assignment, dnu` around a block, since only `lint` looks for that dead assignment.

A directive is not an expression. Write it on a line of its own, before the expression it applies to: `@expect type nil` on one line, or `x := @expect type`, is a compile error. So is a method whose whole body is a directive, and, at the prompt, a directive with no expression or definition below it (the error: `@expect` needs an expression or a definition below it).

---

## Parametric Types — Generics (ADR 0068)

Beamtalk supports **declaration-site parametric types** (generics) with compile-time substitution. Type parameters use **parenthesis syntax** — `Result(T, E)` — keeping `<` reserved exclusively as a binary message (comparison operator). All generic type information is erased at runtime (zero cost).

### Declaring a Generic Class

Classes declare type parameters in parentheses after the class name. The list must name at least one parameter, and each starts with an uppercase letter: `Object subclass: Foo()` is a parse error (``empty type parameter list; write `Foo` ``), as is `Box(t)`. Protocols follow the same rule (`Protocol define: Greeter()`).

<!-- btskip: re-declares a stdlib class for illustration -->
```beamtalk
sealed Value subclass: Result(T, E)
  field: okValue :: T = nil
  field: errReason :: E = nil

  unwrap -> T =>
    self.isOk ifTrue: [
      self.okValue
    ] ifFalse: [(Erlang beamtalk_result) unwrapError: self.errReason]

  map: block :: Block(T, R) -> Result(R, E) =>
    self.isOk ifTrue: [Result ok: (block value: self.okValue)] ifFalse: [self]

  andThen: block :: Block(T, Result(R, E)) -> Result(R, E) =>
    self.isOk ifTrue: [block value: self.okValue] ifFalse: [self]
```

Type parameters are bare uppercase identifiers (by convention single letters: `T`, `E`, `K`, `V`, `R`). They appear in:
- Field type annotations: `field: okValue :: T`
- Method parameter types: `block :: Block(T, R)`
- Method return types: `-> T`, `-> Result(R, E)`
- Nested generic types: `Block(T, Result(R, E))`

### Using Generic Types

When using a generic class as a type annotation, concrete types replace the parameters:

<!-- btskip: reads files that a checkout does not have -->
```beamtalk
// Annotating a variable
result :: Result(String, Error) := File readAll: "config.json"
result unwrap    // Type checker knows: -> String

// Annotating a method parameter
processResult: r :: Result(Integer, Error) -> Integer =>
  r unwrap + 1   // r unwrap is Integer, Integer has '+'

// Annotating state
Actor subclass: Cache(K, V)
  state: store :: Dictionary(K, V) = Dictionary new
```

### Type Inference Through Generics

The type checker performs **positional substitution**: when it encounters `Result(String, Error)`, it maps `T -> String`, `E -> Error`, and substitutes through all method signatures:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
r :: Result(Integer, Error) := computeSomething
r unwrap          // Return type T -> Integer
r map: [:v | v asString]   // Block param T -> Integer, return Result(String, Error)
r error           // Return type E -> Error
```

When concrete type parameters are unknown, they fall back to `Dynamic`:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
r := someMethod        // someMethod returns bare Result (no type params)
r unwrap               // -> Dynamic (T is unknown)
r unwrap + 1           // No warning — Dynamic bypasses checking
```

### Constructor Type Inference

For named constructors (`ok:`, `error:`, `new`), the compiler infers type parameters from the argument types:

```beamtalk
r := Result ok: 42                  // Inferred: Result(Integer, Dynamic)
r unwrap                            // -> Integer

r2 := Result error: #file_not_found // Inferred: Result(Dynamic, Symbol)
r2 error                            // -> Symbol
```

### Generic Inheritance

When a generic class extends another, the type parameter mapping must be explicit:

<!-- btskip: re-declares a stdlib class for illustration -->
```beamtalk
// Array passes its E to Collection's E
Collection(E) subclass: Array(E)

// IntArray fixes E to Integer
Collection(Integer) subclass: IntArray

// SortedArray passes E through
Array(E) subclass: SortedArray(E)
```

A superclass written without type arguments leaves its parameters `Dynamic` in what the subclass inherits. The same name links nothing: `Collection subclass: Bag(E)` inherits `Dynamic` elements, `Collection(E) subclass: Bag(E)` elements of type `E`. The compiler gives a hint for a generic class written the first way.

### Block Type Parameters

`Block(...)` is special-cased — the last type parameter is always the return type:

- `Block(R)` — zero-argument block returning `R`
- `Block(A, R)` — one-argument block with arg type `A`, returning `R`
- `Block(A, B, R)` — two-argument block, returning `R`

### Design Constraints

- **Type erasure**: All type information is compile-time only. Zero runtime cost.
- **Warnings, not errors**: Type mismatches produce warnings, never block compilation.
- **Covariant type arguments**: a generic's type arguments are compared slot by slot, covariantly: a `List(Integer)` is accepted where a `List(Number)` is expected. A `Block`'s result (its last slot) is covariant too.
- **Lenient `Block` parameters**: a `Block`'s parameter slots accept both directions. A `Block(Object, Boolean)` is accepted where a `Block(Integer, Boolean)` is expected (the sound, contravariant direction), and so is a `Block(Integer, Boolean)` where a `Block(Object, Boolean)` is expected. The second direction is kept on purpose. Several stdlib slots are declared loose because what they pass really is that wide: `to:by:do:` takes `Block(Number, Object)` because a `Float` step yields `Float`s, and `Tuple do:`, `BindingsView do:` and `Actor onExit:` really pass `Object`. A caller that knows better writes `[:i :: Integer | ...]`, and rejecting that would force a cast. TypeScript makes the same trade-off for method parameters. A parameter slot that holds a shape (`{#name: String}`) is the exception: it is checked contravariantly only (ADR 0147).
- **`on:do:` handlers follow the exception class**: in `receiver on: X do: handler`, when `X` is statically a class (a class reference such as `TypeError`, or an expression whose type is a known class's metaclass), the handler's parameter type is `X`'s instance type, so an untyped handler parameter is inferred as `X` (`[:e | e message]` gives `e :: TypeError`). Otherwise (a variable of unknown type, a kind symbol) the parameter type is `Exception`, which every caught value is, and an untyped parameter stays `Dynamic`. A handler parameter declared as `X`, a superclass of `X` (`Error`, `Exception`, `Object`) or a subclass of `X` is accepted. One declared with an unrelated class (`on: TypeError do: [:e :: RuntimeError | ...]`, or `[:e :: Integer | ...]`) warns, naming both classes: that handler never receives what it declares. The same check applies to a handler that is not a block literal but is typed `Block(P, R)`. Beamtalk has no exception sets, so `on: A, B do:` is not a static class and its handler parameter type is `Exception`. The rule applies to `Block>>on:do:` only, with a receiver that is a `Block` or a nilable one (`Block(R) | Nil`): when the receiver is statically something other than a `Block` (another class, or a union with another class), such as a user class whose own `on:do:` is an event or subscription API, its handler is typed from that method's declared signature and not checked against an exception class. A receiver of unknown type still gets the inference but not the warning. The handler's argument is always an `Exception`, because the runtime wraps every caught error, including a raw Erlang `error:`, `exit:` or `throw:`, before calling it (see [Erlang FFI](#erlang-ffi) below).
- **Parenthesis syntax**: `Result(T, E)` not `Result<T, E>` — keeps `<` as a pure binary message.

### Dialyzer Spec Generation

`List(E)` and `Block(...)` annotations expand to `[E]` and `fun((A) -> R)` in the generated Dialyzer specs; `Dictionary` and `Set` become `map()`, `Tuple` becomes `tuple()`, and any other generic class (`Result(T, E)`, `Array(E)`) maps to `any()`:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
processResult: r :: Result(Integer, Error) -> Integer => r unwrap + 1
```

Generates:
```erlang
-spec 'processResult:'(any()) -> integer().
```

Unresolved type parameters map to `any()` in Dialyzer specs.

**Named type alias emission.** When a module declares `type` aliases (ADR 0108), codegen emits matching named Erlang `-type` attributes into the compiled module. Method annotations referencing an alias name emit `user_type` references in their `-spec` attributes instead of `any()`:

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
type RestartStrategy = #temporary | #transient | #permanent

Actor subclass: Worker
  run: s :: RestartStrategy => // ...
```

Generates:

```erlang
-type restart_strategy() :: 'temporary' | 'transient' | 'permanent'.
-spec run(restart_strategy()) -> any().
```

The `-type` name is the alias name in `snake_case`, the same convention as module names, except that a name Erlang already defines as a built-in type gets a `bt__` prefix (`Timeout` → `bt__timeout()`), since `erl_lint` refuses to redefine one. (The bare `(restart_strategy())` form omits the parameter name — both it and the named form `(S :: restart_strategy())` are valid Erlang specs; codegen emits the bare form, matching typical `erlc` output.) Only aliases that some spec in the module refers to are emitted.

**Parametric and recursive aliases** (ADR 0164 §6). A parametric alias becomes a parametric `-type`, and a reference passes its arguments. A parameter the Erlang body does not use is written `_V`, because `Dictionary(K, V)` maps to `map()` and loses `V`. A recursive alias becomes a recursive `-type`:

```beamtalk
type Table(V) = Dictionary(String, V)
// => "Table"
type Nested = Integer | String | List(Nested)
// => "Nested"

Object subclass: Shapes
  count: t :: Table(Integer) -> Integer => t size
  flat: n :: Nested -> Nested => n
```

Generates:

```erlang
-type table(_V) :: map().
-type nested() :: integer() | binary() | [nested()].
-spec 'count:'(table(integer())) -> integer().
-spec 'flat:'(nested()) -> nested().
```

Cross-package alias references (an annotation referencing an alias exported by a dependency) are not yet resolved in codegen — they still fall through to `any()`.

### REPL Type Display

The REPL displays generic type information when available:

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> :help Result unwrap
== Result >> unwrap ==
[sealed]
  unwrap -> T
...
```

`:help` shows the signature as declared, with the class's type parameters (`T`) unsubstituted.

---

## Structural Protocols (ADR 0068)

Protocols define named message sets. A class conforms to a protocol if it responds to all required messages — no `implements:` declaration needed. This is Smalltalk's duck-typing philosophy made explicit.

### Defining a Protocol

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Protocol define: Displayable
  /// Return a human-readable string representation.
  asString -> String
  /// Return a developer-oriented representation (for debugging/REPL).
  printString -> String

Protocol define: Collection(E)
  /// The number of elements in this collection.
  size -> Integer

  /// Iterate over each element.
  do: block :: Block(E, Object)

  /// Transform each element, returning a new collection of the same kind.
  collect: block :: Block(E, Object) -> Self

  /// Return elements matching the predicate.
  select: block :: Block(E, Boolean) -> Self
```

Protocol bodies use **class-body style** — method signatures without `=>` implementations. Doc comments are supported on each required method.

**Stdlib protocol names are reserved.** A package cannot declare a protocol named `Printable`, `Comparable`, `Enumerable`, `JsonRepresentable` or `JsonMappable`: the build, `check`, `test`, REPL `Workspace load:` / `:sync` and the editor all report "`Printable` is a stdlib protocol; rename your protocol". Use the stdlib protocol itself (`x :: Printable`), or pick another name.

A protocol body may also carry **provided** methods — a signature with `=>` and a body, flattened into every class that names the protocol in a `uses:` line. That is a **trait**, covered in full in [§ Traits](#traits-adr-0127) below. The stdlib's own `Comparable` (`stdlib/src/comparable.bt`) is one: it requires only `<`, and provides `>`, `<=`, `>=`, `between:and:`, `min:`, `max:`.

### Using Protocols as Types

Protocol names are used in type annotations the same way as class names — the compiler resolves the name and determines whether to perform nominal (class) or structural (protocol) checking:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// Structural/protocol type — Printable guarantees asString
display: thing :: Printable =>
  Transcript show: thing asString

// Generic protocol type
printAll: items :: Collection(Object) =>
  items do: [:each | Transcript show: each asString]
```

A protocol-typed value is still an object. A send to it resolves against the protocol's own selectors (required and provided) first, then against the methods every object answers (`printString`, `respondsTo:`, `class`, …). Either way the declared return type flows through and the arguments are checked against the declared parameter types: with `size -> Integer` required by `Sized`, `s size` on an `s :: Sized` infers `Integer`; `c between: a and: b` on a `Comparable` infers `Boolean` (`Self` is the protocol, and a generic protocol's type parameters come from the receiver's type arguments, so `xs elements` on an `Enumerable(Integer)` is a `List(Integer)`); `thing printString` infers `String`. Any other selector is a does-not-understand (`Printable does not understand 'frobnicate'`).

### Automatic Conformance

Conformance is structural and automatic — no `implements:` declaration needed:

<!-- btskip: syntax sketch, not a complete evaluable program -->
```beamtalk
// String has asString -> conforms to Printable
// Integer has asString -> conforms to Printable
display: "hello"           // String conforms to Printable
display: 42                // Integer conforms to Printable
```

Classes that override `doesNotUnderstand:args:` conform to every protocol (they can respond to any message).

The checker tests conformance wherever a protocol, or a union with one such as `Printable | Nil`, is the declared type of a place a value goes to: a method argument (on either side of the class, including sends to `self` and `super`), an argument of a typed Erlang call, a method's return value (also one declared `-> P1 & P2`), a slot and its default, a typed local, and a value under a key of a map shape. An override's parameter and return types are compared with the parent's in the same way. The warning names the missing methods. It is the same for a protocol of the same file, of another file of the package, of a dependency and of the standard library. A value whose class the checker cannot know completely (a `Dynamic` value, a class with an unknown parent) is not reported.

### Protocol Composition

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// Require multiple protocols
sort: items :: Collection(Object) & Comparable => ...
```

> **Removed (BT-5354):** protocol `extending:` (`Protocol define: Sortable extending: Comparable`) no longer exists — ADR 0068 amended. Using it is a compile error that points to intersection types. Write `Sortable & Comparable` (as in the `Collection(Object) & Comparable` example above) where a value must satisfy both protocols.

### Class Method Requirements (BT-1611)

Protocols can require class-side methods using the `class` prefix, the same syntax as class definitions:

```beamtalk
Protocol define: Serializable
  asString -> String
  class fromString: aString :: String -> Self
```

A class conforms to `Serializable` only if it has both the instance method `asString` and the class method `fromString:`. This is useful for factory methods, singleton patterns, and other class-level contracts.

**Classes as strategies: `P class` (ADR 0144).** To hold a *class* that implements a protocol's class-side contract — a class passed around as a strategy — type it `P class`. It denotes the class object of any class conforming to `P`:

```text
C class <: P class      iff      C conformsTo: P
```

```beamtalk
Protocol define: Transport
  class send: socket :: Object data: data :: Object -> Result(Nil, Object)
  class close: socket :: Object -> Result(Nil, Object)

Value subclass: Socket
  field: socket :: Object
  field: transport :: Transport class = TCPTransport   // any conforming class

  send: data :: Object -> Result(Nil, Object) =>
    result := self.transport send: self.socket data: data  // checked, typed
    result isOk ifTrue: [self countSent: data]               // `isOk` on Result
    result
```

- Assigning or passing a class that does not conform warns, naming the missing selectors: `Integer class does not conform to Transport class` / `missing: class send:data:, class close:`. Classes the checker cannot see completely (a `doesNotUnderstand:args:` override, a cross-file superclass) conform, as for `:: P`.
- A send to a `P class` value resolves against `P`'s `class` requirements, using their declared parameter and return types, then against the class-object protocol (`Class` → `Behaviour` → `Object`). Anything else is reported as not understood.
- `P class` flows into `:: Class`, `:: Behaviour` and `:: Object`; the reverse is a narrowing and warns. `P class | Nil` narrows after `isNil` checks, `P class & Q class` requires both, and `P class` flows into `Q class` when every selector in `Q`'s type (required and provided on the instance side, required on the class side) is also in `P`'s.
- Like every metatype, `P class` is name-only: `Collection class` is valid, `Collection(E) class` is not. The type is erased at run time; class-side sends through it stay dynamic sends.

### Type Parameters Take No Bound

A type parameter (`Logger(T)`) accepts any type argument. A protocol bound on the parameter (`Logger(T :: Printable)`) was removed (BT-5347) and is a parse error: *bounded type parameters were removed (BT-5347); annotate the parameter or method argument with the protocol instead*. Put the protocol on the value that needs it:

<!-- btskip: re-declares a stdlib class for illustration -->
```beamtalk
Actor subclass: Logger(T)
  log: item :: Printable =>
    Transcript show: item asString
```

Giving type arguments to a class or protocol that has no type parameters (`Integer(String)`) still warns, and so does giving a generic one the wrong number: `Result(Integer)` warns ``` `Result` takes 2 type arguments but was given 1 ```. The bare name (`Result`) does not warn; `Tuple` and `Block` take any number. Annotations, superclass arguments and `uses:` are all checked.

### Runtime Protocol Queries

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Integer conformsTo: #Printable
=> true

> Integer conformsTo: #NonExistentProtocol
=> false

> Integer protocols
=> #(#Comparable, #Printable)

> Protocol requiredMethods: #Printable
=> #(#asString, #printString)

> Protocol conformingClasses: #Printable
=> #(Array, Bag, Binary, Block, Boolean, Character, ...)
```

`conformsTo:` returns `false` for unknown or non-protocol names — a class cannot conform to something that is not a registered protocol.

### Diagnostic Philosophy

Protocol conformance issues are **warnings, never errors**:

| Situation | Severity |
|---|---|
| Protocol conformance unverifiable | Warning |
| Missing method for protocol | Warning |
| Namespace collision (class + protocol same name) | Error (structural) |

## Traits (ADR 0127)

A **trait** is a `Protocol define:` body that carries at least one **provided**
method — a signature with `=>` and a body, alongside the protocol's ordinary
required signatures (no `=>`). There is no separate `Trait define:` keyword;
a trait is just a protocol with provisions, and it is used exactly like any
other protocol.

<!-- btskip: does not run as written: 'Comparable' is a stdlib protocol; rename your protocol -->
```beamtalk
// stdlib/src/comparable.bt
Protocol define: Comparable
  /// Required — the using class must implement this.
  < other :: Self -> Boolean

  // Provided — derived from `<`, flattened into every user.
  > other :: Self -> Boolean => (self < other) not and: [other < self]
  <= other :: Self -> Boolean => (self < other) or: [(other < self) not]
  >= other :: Self -> Boolean => (self < other) not
  between: min :: Self and: max :: Self -> Boolean =>
    atLeastMin := self >= min
    atMostMax := self <= max
    atLeastMin and: [atMostMax]
  min: other :: Self -> Self => (self < other) ifTrue: [self] ifFalse: [other]
  max: other :: Self -> Self => (self < other) ifTrue: [other] ifFalse: [self]
```

A class receives a trait's provisions by naming it in a `uses:` line at the
top of its body, immediately after the header and before any `state:`/
`field:` declaration or method:

<!-- btskip: re-declares a stdlib class for illustration -->
```beamtalk
sealed typed Value subclass: DateTime native: beamtalk_datetime
  uses: Comparable

  < other :: DateTime -> Boolean => self delegate
  // Gained from Comparable: `>`, `<=`, `>=`, `between:and:`, `min:`, `max:`.
```

`Self` in a trait's signature is substituted with the using class at
flattening time, so `Comparable>>max: other :: Self -> Self` becomes
`DateTime>>max: other :: DateTime -> DateTime` on `DateTime` — exactly the
signature a hand-written method would declare.

### Composing more than one trait, and `excluding:`/`overriding:`

The full grammar of a `uses:` line:

```
uses: [package@]ProtocolName[(TypeArgs)] [excluding: #(#sel, …)] [overriding: #(#sel, …)]
```

A bare `uses: ProtocolName` resolves by first-definition-wins: the current file, then the rest of the package, then its dependencies, and last the stdlib's own traits (`Comparable`, `Enumerable`) — so any package can `uses: Enumerable(E)` without declaring a dependency, and a package's own same-named protocol takes precedence. A qualified `uses: pkg@ProtocolName` resolves only against that package's protocols, so two dependencies that each export a same-named protocol can be composed without ambiguity.

One trait per `uses:` line — several traits are several lines:

```beamtalk
typed Actor subclass: WorkerPool
  uses: Enumerable(Worker)
  state: workers :: List(Worker) = #()

  elements -> List(Worker) => self.workers
```

`excluding:` drops one or more of a trait's provisions (Pharo's `-`), keeping
the class's own or inherited version instead:

<!-- btskip: fragment: the class's required `elements` and the rest of its body are elided -->
```beamtalk
typed Object subclass: Ets(K, V) native: beamtalk_ets
  // This class answers `size` / `isEmpty` / `isNotEmpty` from the table
  // itself, not from a `values` snapshot — `Enumerable`'s provisions are
  // dropped before they can conflict.
  uses: Enumerable(V) excluding: #(#size, #isEmpty, #isNotEmpty)
```

`overriding:` acknowledges that a trait's provision replaces a method the
class would otherwise **inherit** from its superclass — required because a
trait provision never silently overrides an inherited method:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Record subclass: AuditRecord
  uses: Describable overriding: #(#printString)
```

Leaving out `overriding:` there is a **compile error** naming both sides and
both fixes:

```
error: Describable provides `printString`, which AuditRecord would otherwise
       inherit from Record.
  hint: to use Describable's version, write
          uses: Describable overriding: #(#printString)
        to keep Record's version, write
          uses: Describable excluding: #(#printString)
```

`printString` and `displayString` inherited from `Object`/`Value` are
exempt (they're cosmetic defaults every class is expected to replace); every
other inherited selector — including `equals:` — needs `overriding:`. A trait
cannot provide `hash`, `isNil` or another selector that the compiler answers
itself, which [no class may define](#hash-cannot-be-defined).

Two traits providing the same selector to one class is a compile error
unless the class defines that selector itself or one `uses:` line excludes
it:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Value subclass: Report
  uses: Labelled
  uses: Describable
  // error: `printString` is provided by both Labelled and Describable in Report.
  //   Define `printString` in Report, or exclude one:
  //     uses: Describable excluding: #(#printString)
```

### Precedence

Flattening applies, highest precedence first: **class body → trait provision
→ inherited**. A class's own method always wins over a trait's provision,
and a trait's provision — once acknowledged where needed (`overriding:`
above) — wins over what the class would otherwise inherit. This is exactly
what a hand-written method in the class body would mean; after flattening,
there is nothing trait-shaped left for the type checker, dispatch, `super`,
or hot reload to know about.

### Requirements

Every required selector of a used trait must resolve on the class — from the
class body, another used trait's provisions, or the superclass chain —
or it's a compile error naming the missing selector:

<!-- btskip: does not run as written: Version uses Comparable but does not implement required '<' -->
```beamtalk
Value subclass: Version
  uses: Comparable
  field: major = 0
// error: Version uses Comparable but does not implement required `<`
//   hint: Comparable requires `< other :: Self -> Boolean`
```

`uses:` on a protocol with **no** provisions is a hint, not an error or
warning — it only checks the protocol's requirements at the class
definition ("assert conformance here"); conformance itself stays structural
(ADR 0068).

### Which mechanism to use

Beamtalk has two ways to share behaviour, and each answers a different
question:

| Mechanism | Answers | Example |
|---|---|---|
| **Superclass** (`X subclass: Y`) | "What *is* this?" — shares representation, state, and a place in the class hierarchy | `Integer`/`Float` are `Number`s |
| **Protocol with provisions** (`uses:`) | "What *capability* does this have?" — derived from a few required methods, usable across unrelated classes and class kinds | `DateTime`, `Duration`, `Uuid`, `String` all `uses: Comparable` despite sharing no common ancestor below `Object` |

A superclass spends the class's *one* superclass slot and claims a kinship
("`DateTime` is-a `Magnitude`") that may not be true — `DateTime`, a
`Duration`, and a `Uuid` share only that they can be ordered, not what they
*are*. A protocol with provisions gives capabilities their own home and
works across the class-kind wall (an `Actor` can use a trait a `Value` also
uses, `Enumerable` above being one). A method added to a class you do not own
is not a fourth mechanism: cross-file extension methods were removed
([ADR 0152](ADR/0152-remove-cross-file-extension-methods.md)), so write the
operation on a class of your own that takes the value (`Shout of: aString`).

### Traits across the class kinds

An **Actor** wanting enumeration over what it holds needs its trait's
provisions to work by **snapshot**, not an internal iterator — a block
passed through a self-send to an actor loses `^` and captured-local writes
(BT-3580). `Enumerable(E)` (`stdlib/src/enumerable.bt`) is written this way:
its one requirement is `elements -> List(E)`, and every provision
(`size`, `isEmpty`, `isNotEmpty`, `do:`, `inject:into:`, `select:`,
`collect:`, `reject:`, `detect:`, `detect:ifNone:`, `anySatisfy:`,
`allSatisfy:`, `noneSatisfy:`, `includes:`, `count:`) forwards to the
matching `List` primitive over that snapshot — no block ever crosses a
self-send, so every provision runs in the *caller's* process regardless of
whether the receiver is a `Value` or an `Actor`.

`Collection` does not `uses: Enumerable` itself (its own `select:`/
`collect:` already answer `Self` via the species pattern, richer than
`Enumerable`'s plain `List(E)`), but gains `elements -> List(E) => self
asList` so every `List`, `Set`, `Array`, … **conforms** to `Enumerable`
structurally, with no `uses:` needed.

**Subclassing `Collection` or using `Enumerable`.** A `Collection` subclass
must define `size`, `do:`, `printString` and the class-side builder
`class withAll:`, which takes a `List` of elements and answers an instance of
the class. `collect:`, `select:`, `reject:` and `parallelCollect:` answer the
receiver's own class by sending `self species withAll:`, so a class that
cannot be built from a list of elements must override all of them (as
`Interval` and `Dictionary` do). There is no default builder: the compiler
warns about a concrete `Collection` subclass with no `class withAll:`, and if
one reaches run time anyway, `collect:` raises `subclassResponsibility`
(BT-6635). A class that only wants iteration, with derived results as a plain
`List`, should `uses: Enumerable` and define `elements` instead.

```beamtalk
Collection subclass: Basket
  field: items :: List = #()
  class withAll: list :: List -> Basket => self new: #{#items => list}
  size -> Integer => self.items size
  do: block :: Block -> Nil => self.items do: block
  printString -> String => "Basket"

((Basket withAll: #(1, 2, 3)) collect: [:x | x * 2]) class  // => Basket
```

Provisions are **instance-side only** in v1 (`class sel … =>` in a protocol
is rejected). An `Object subclass:` (no instances) that composes a trait is
not an error, but gets nothing useful from it: the provisions flatten onto a
class that will never be instantiated. Class-side provisions are a post-v1
item, tracked in BT-3595.

### Reflection

```beamtalk
DateTime usedProtocols                        // => #(#Comparable)
DateTime usesProtocol: #Comparable             // => true
DateTime usesProtocol: #Printable              // => false
Protocol providedMethods: #Comparable          // => #(#>, #<=, #>=, #between:and:, #min:, #max:)
Protocol usersOf: #Comparable                  // => #(DateTime, Duration, String, Uuid)
(DateTime >> #between:and:) origin             // => #Comparable
(DateTime >> #<) origin                        // => nil  // class's own method
```

`usedProtocols` is distinct from `protocols` (ADR 0068's structural
conformance query, § Runtime Protocol Queries above): a class can
structurally conform to a protocol it never `uses:`, and `usedProtocols`
answers only what it actually composes via `uses:`. `allUsedProtocols`
walks the superclass chain too. `CompiledMethod >> origin` names the
protocol a method was flattened from, or `nil` for a method the class wrote
itself.

Editing a loaded protocol file's provisions and reloading it
(`ProtocolName reload`) atomically recompiles and
hot-swaps every loaded, source-backed user together — all-or-nothing: if any
user's recompile fails against the edited protocol, nothing installs and the
error names the failing user (ADR 0127 §11). `:sync` brings the workspace to what
is on disk instead: it loads the changed protocol, then every class that uses it.
A class that no longer compiles keeps its old methods, is reported as an error and
is tried again at the next sync.

At the REPL, `Describable >> summary => …` adds or replaces a provision in the
protocol's own source, and `Describable removeSelector: #summary` removes one.
Both run through the same all-or-nothing re-expansion of every user, are
recorded in the ChangeLog against the protocol (so `Workspace flush` writes the
protocol file), and are refused for stdlib protocols. This is a live-image
edit only: put a provision in a `.bt` file by writing it inside the
`Protocol define:` body.

### Two-Protocol String Model (Debug / Display)

Beamtalk follows a **two-string-protocol** model (ADR 0094), mirroring Rust's `Debug` / `Display` split:

- **`printString` = Debug.** The self-describing, structural representation used by the REPL, logs, and any *other* `printString` that nests this object. It is the **REPL default** — evaluating an expression shows its `printString`. It is *derived* by default, so you rarely override it.
- **`displayString` = Display.** The human-facing representation. It is the hook the **language** pulls during **string interpolation** — every `{...}` segment renders its value via `displayString`. It **defaults to `printString`**; you *override* it when a value has a natural human form (e.g. `Money` → `$10.50`).
- **`inspect`** is the **navigable-inspector verb** (ADR 0095): `anObject inspect` opens an `Inspector` cursor (`Inspector on: self`), *not* a string. The cursor drills into fields (`at:`/`fields`/`path`), `refresh`es a snapshot, renders a `printString` text tree, and serialises to the MCP/browser wire form (`asDictionaries`/`asDictionary`). For the **structural Debug string** — formerly the `inspect` result — use `printString`. (Repurposed in ADR 0095 Phase 3, [BT-2504](https://linear.app/beamtalk/issue/BT-2504); the redesign ADR 0094 deferred.)

`String` demonstrates the Debug/Display split directly: `"hi" printString` → `"\"hi\""` (quoted, Debug) while `"hi" displayString` → `hi` (plain, Display).

#### Default `printString` forms by class kind

The `a`/`an` article prefix (the old `a Point` / ungrammatical `a Integer` default) is **removed entirely**. The default `printString` now takes one of four visually distinct forms, one per kind of thing:

| Class kind | Default `printString` | Example |
|------------|-----------------------|---------|
| **Value** (immutable data) | `ClassName(field: value, ...)` — class-headed, **labelled** fields, in sorted field order | `Point(x: 3, y: 4)`; no fields → `Point()` |
| **Actor** (live process) | `Actor(ClassName, pid)` — kind-headed, **positional** | `Actor(Counter, 0.123.0)` |
| **Supervisor** (supervising process) | `Supervisor(ClassName, pid)` / `DynamicSupervisor(ClassName, pid)` | `Supervisor(WebApp, 0.200.0)` |
| **Object** (plain reference) | bare `ClassName`, or a class-defined form | `FileHandle`, or e.g. `#Pid<0.123.0>` for raw primitives |

An Actor class may override `printString`, and the REPL, MCP `evaluate` and a release's `bin/<name> rpc` then show the override's text (e.g. `printString => "Ticker#{self.n}"` displays as `Ticker#1`). To display an actor, the REPL sends it `printString` with a short timeout; if the actor is dead, does not answer in time, or its `printString` raises an error or answers something that is neither a String nor a Binary, the display falls back to `Actor(ClassName, pid)`, read from the reference itself.

Value forms carry `field:` **labels** while process forms are **positional**; the process heads (`Actor` / `Supervisor` / `DynamicSupervisor`) are **reserved kind words** no user Value class may shadow, so the two shapes are unambiguous. Raw platform primitives (`Pid`, `Port`, `Reference`, `Tuple`) keep their Erlang-native `#Pid<…>` / `#Port<…>` rendering — they *are* Erlang terms.

Nested `Value` fields expand recursively (so `Line(from: Point(x: 0, y: 0), to: Point(x: 3, y: 4))` shows in full), each rendered via its own `printString` (Debug form — strings stay quoted), bounded by depth (default 5), width, and total-length caps; truncated positions render as `...`. The length cap also bounds the work of printing, except in a `Dictionary`: its keys decide its order, so every key is rendered before the cap is applied, and dictionaries nested as keys can still be slow to print. A nested value whose class overrides `printString` shows the override's text at any depth, so an override can hide a field; one that raises, does not answer in time or prints its own holder shows as `ClassName(...)`, never as its fields. The override runs in a process of its own.

**An override hides a field from printed text only.** The Inspector lists every field of a value, and a crash log writes the raw value, not its `printString`. To hide a field in all of them, name it in `class secretFields` (see [Secret Fields of a Value](#secret-fields-of-a-value-bt-6812)).

### Printable Protocol and Display Methods

The `Printable` protocol is the standard contract for objects that can represent themselves as strings. It requires two methods:

- **`asString`** — a human-readable representation (for end-user display)
- **`printString`** — a developer-oriented (Debug) representation (for debugging, logging, and REPL display)

Most stdlib classes conform automatically because `Object` provides a default `printString` (the bare class name, or the structural `ClassName(field: value, ...)` form for `Value` subclasses) and most subclasses implement `asString`. Custom classes only need to implement these two methods to conform:

```beamtalk
Value subclass: Point
  field: x = 0
  field: y = 0

  // Human-readable
  asString -> String => "({self.x}, {self.y})"

  // Developer-readable (REPL display)
  printString -> String => "Point({self.x}, {self.y})"
```

`displayString` is **not** part of `Printable` (deferred per ADR 0094 §5), and `inspect` is not part of any protocol — so the two-protocol changes leave protocol conformance unaffected.

The related display methods on `Object` are:

| Method | Behaviour |
|--------|-----------|
| `asString` | Human-readable string conversion (override per class) |
| `printString` | **Debug** representation — self-describing, structural; the REPL default and what nested rendering uses |
| `displayString` | **Display** representation — the string-interpolation `{...}` hook; defaults to `printString`, override for a natural human form |
| `inspect` | Opens an `Inspector` cursor on the receiver (`Inspector on: self`) — a navigable, drillable view (ADR 0095). For the structural Debug string, use `printString`. |
| `show: value` | Write `value` to `Transcript` (returns `self`) |
| `showCr: value` | Write `value` to `Transcript` followed by newline (returns `self`) |

`show:` and `showCr:` are convenience methods on `Object` that delegate to the `Transcript` class-side facade (ADR 0129). Inside an interactive workspace the output goes to the REPL's transcript; everywhere else (`beamtalk run`, `beamtalk test`, releases) it is one plain `Logger` notice per call in the `[beamtalk, user, transcript]` domain, so they are always safe to call and return `self`. It is the program's output, not a log message: the node's log level (`Logger logLevel:`, `logger_level` in `sys.config`) does not drop it. Programs should prefer `Logger` or `Console`; `Transcript recent` and `Transcript clear` are workspace-only and raise `no_workspace` elsewhere:

```beamtalk
// Cascaded output
Transcript show: "Hello"; cr; show: "World"

// show:/showCr: on any object — nil-safe
42 show: "value: "
42 showCr: "hello world"
```

`Transcript show:` accepts any `Printable` value, so custom classes that conform to `Printable` work directly with `Transcript show:` without manual `asString` conversion.

### Navigable Inspector (ADR 0095)

`printString` renders an object to *one* string. The **Inspector** lets you *navigate into* it — drill through fields, render across surfaces (REPL text tree, MCP/browser wire form), and re-snapshot live actor state. `anObject inspect` is the shorthand for `Inspector on: anObject`; it returns a cursor, **not** a string.

```beamtalk
i := (Point x: 3 y: 4) inspect      // an Inspector cursor (#value kind)
i fields                            // the drillable InspectorField records (x, y)
i at: #x                            // Result(Inspector) — a child cursor on the value 3
(i at: #x) unwrap subject           // => 3
i printString                       // an indented text tree (Inspector(Point) + fields)
```

**One polymorphic class, four `kind`s.** A single `Inspector` carries a `kind` tag rather than a subclass per kind — classification lives in the runtime shim:

| `kind` | Subject | Fields are… |
|--------|---------|-------------|
| `#value` | an immutable `Value` (or scalar) | its slots, in ADR 0094 sort order (`#slot`) |
| `#actor` | a live actor | a lazy, timeout-guarded `sys:get_state` snapshot of its state |
| `#collection` | `List`/`Array`/`Set`/`Dictionary`/`Bag` | a **window** (page size 50) of `#element` / `#association` fields |
| `#foreign` | a non-Beamtalk OTP process | best-effort `process_info` + a guarded state snapshot (`#processInfo`) |

A wedged, dead, or non-`sys` actor degrades to a single `#status: #unavailable` field — it never crashes.

**Navigation is immutable.** Every navigation message returns a *new* cursor, so a UI can hold several at once:

| Message | Returns |
|---------|---------|
| `fields` | `List(InspectorField)` — the current window of drillable fields |
| `at: key` | `Result(Inspector)` — a child cursor on that field's value (`#no_such_field` on a miss) |
| `parent` / `root` | the parent cursor / the top of the drill path (`nil` parent at the root) |
| `path` | the breadcrumb of drilled keys from the root |
| `refresh` | a fresh cursor on a newly-captured snapshot (the original is unchanged) |
| `size` | the cheap full element count (for `#collection`), else the field count |
| `page: n` | `Result(Inspector, Error)` — a cursor on the `n`-th window (1-based) of a large collection; an error (`#not_a_collection`) on a non-collection |
| `printString` / `printStringExpanded: depth` | the indented text tree (depth 1 = immediate fields) |
| `asDictionaries` / `asDictionary` | the typed cross-surface wire form (one dict per field / the cursor envelope) |

Each `InspectorField` is an immutable `Value` record with `name` (the navigation key), `label`, `value`, `kind`, and `drillable` (`isLeaf` is its negation).

**`evaluate:` is values-only.** On a `#value` cursor, `i evaluate: "self x + self y"` compiles and runs the expression with `self` bound to the inspected value, returning a `Result` — failures are `Result error:`, never a raise. The one exception is a `^` (non-local return) from a block captured elsewhere and run by the expression: it is control flow, not a failure, so `evaluate:` re-raises it to its home method (BT-3735). If the home method has already returned (a stale `^`), nothing catches it and the enclosing eval/dispatch boundary reports it as a structured error. On an `#actor` cursor it returns `Result error:` with kind `#actor_eval_unsupported` (actor evaluate-in-context is a deferred §7 follow-up). Live updates are **poll-only**: re-issue `refresh`.

```beamtalk
i := (Point x: 3 y: 4) inspect
(i evaluate: "self x * 10") unwrap        // => 30
(i evaluate: "self nonesuch") isError     // => true  // a Result error:, not a crash
```

**Deferred §7 seams** (not in v1): actor evaluate-in-context (live routing), per-class `inspectorFields` custom views, `sealedFromInspection`, and push live updates (poll-only for now).

---

## Union Types and Narrowing (ADR 0068)

### Union Types

Union types express that a value may be one of several types:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// All members must respond to the message
x :: Integer | String := getValue
x asString             // Both Integer and String have asString
x size                 // Warning: Integer does not respond to 'size'
x + 1                  // Warning: String does not respond to '+'
```

The nullable pattern (`String | nil`) is the most common union — Beamtalk's Option/Maybe type:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
name :: String | nil := dictionary at: "name"
name size              // Warning: Nil does not respond to 'size'
```

Similarly, `false` in type position resolves to `False` — used for Erlang FFI patterns:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
entry :: Tuple | false := ErlangLists keyfind: key
```

**Singleton members.** Singleton symbol types (`#foo`, a subtype of `Symbol`) may appear in any type position — including unions — to express a closed set of atom values:

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// a parameter that is an Integer or the sentinel #infinity
withTimeout: ms :: Integer | #infinity => ...

// a closed enum of singletons
restart: policy :: #temporary | #transient | #permanent => ...
```

A singleton receiver resolves methods against `Symbol`'s protocol — `#infinity asString` infers `String`, and an unknown selector produces a DNU hint naming the singleton (e.g. `#infinity does not understand 'frobnicate'`). Equality comparisons (`=:=`, `==`, `/=`, `=/=`) are excluded from this redirect so statically-decidable comparison hints still fire.

Discriminate a singleton union with `=:=` (identity) and the branches narrow — see [Control Flow Narrowing](#control-flow-narrowing).

### Difference and Intersection Types (`\` / `&`)

Beyond `|` (union), type annotations support two more set-theoretic operators ([ADR 0102](ADR/0102-set-theoretic-type-operators.md)):

- **`\` (difference)** — "T without U". Written `Base \ Excluded`, it expresses a co-finite set: every value of `Base` except the named ones. Today this is only meaningful for symbol singletons subtracted from `Symbol` (or from a smaller `\`-chain) — nominal-class difference (e.g. `Object \ Number`) is not yet defined.
- **`&` (intersection)** — the general form of the class/protocol composition ADR 0068 already specified (`Collection(Object) & Comparable`). Class ∩ class reduces via the hierarchy (the narrower class, or `Never` for unrelated sealed classes); class ∩ protocol is the interesting, irreducible case.

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// "any Symbol except #north" — a co-finite atom set
tag :: Symbol \ #north := #south

// chained difference — left-associative, same as subtracting a union:
// equivalent to "any Symbol except {#north, #south}"
heading :: Symbol \ #north \ #south := #east

// union binds looser than difference: `Integer | Symbol \ #foo` is
// `Integer | (Symbol \ #foo)`, not `(Integer | Symbol) \ #foo`
withSentinel: ms :: Integer | Symbol \ #infinity => ...

// intersection: class ∩ protocol (ADR 0068's operator, now general)
describe: value :: Integer & Printable -> String => value asString

// chained intersection — left-associative, same tier as `\`
requires: value :: A & B & C => ...
```

**Precedence** (lowest-binding to highest), all only inside a type annotation — `&` and `\` have this meaning only inside a type annotation; neither is an operator in value position:

| Operator | Meaning | Binding |
|---|---|---|
| `\|` | union | lowest |
| `&` | intersection | middle |
| `\` | difference | middle (left-assoc, same tier as `&`) |
| _(atomic type)_ | class name / singleton / generic | highest |

So `Integer | Symbol \ #foo` parses as `Integer | (Symbol \ #foo)` — `\` binds tighter than `|`. Within one operator, chains are left-associative: `Symbol \ #a \ #b` parses as `(Symbol \ #a) \ #b`, and `A & B & C` parses as `(A & B) & C`.

**Grouping parentheses.** `(...)` is a grouping operator inside a type annotation, just as in value expressions (in addition to its generic-argument use, `Result(T, E)`). A group wraps any annotation — unions, `&`/`\` chains, generics — and groups nest. Grouping is purely syntactic: the parenthesised annotation is the same annotation, so `(Integer)` means `Integer`, and `(A | B) | C` is the same flat three-member union as `A | B | C`.

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// subtract a whole union in one step — equivalent to the chain
// `Symbol \ #a \ #b`, which the algebra normalises to the same result
tag :: Symbol \ (#a | #b) := #c

// a grouped difference as a union member (parens redundant here — `\`
// already binds tighter than `|` — but allowed)
withSentinel: ms :: Integer | (Symbol \ #infinity) => ...
```

Grouping is also how you mix `&` and `\` in one annotation: **mixing them in the same chain without parentheses is a deliberate parse error**, not a left-associative fallback — `A & B \ #c` is rejected with "Cannot mix `&` and `\` in a type annotation without parentheses; parenthesise to disambiguate", because `(A & B) \ #c` and `A & (B \ #c)` differ and neither reading is obviously the intended one. Parenthesise the reading you mean:

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// intersect first, then subtract
narrow -> (A & B) \ #c => ...

// subtract first, then intersect
narrow -> A & (B \ #c) => ...
```

A doubled backslash `\\` in type position — the natural typo for `\` — gets a targeted diagnostic (``Unexpected `\\` in type annotation; did you mean `\` (type difference)?``) instead of a confusing generic parse error.

Difference types show up in [Control Flow Narrowing](#control-flow-narrowing) too: the false branch of a singleton equality test (`x =:= #foo`) narrows `x` to `Symbol \ #foo`, and hover displays that co-finite type directly.

#### When to write `&` or `\`

Most code never needs either operator: the checker infers them for you (see the last part of this section). Write one by hand in two cases.

**`&` — a parameter that must satisfy a class *and* a protocol.** `Collection(Object) & Comparable` ([ADR 0068](ADR/0068-parametric-types-and-protocols.md) § Protocol Composition) accepts a value only if it is a collection *and* conforms to `Comparable`:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
countOrdered: items :: Collection(Object) & Comparable -> Integer => items size
```

At a call site the checker tests both halves. `self countOrdered: "abc"` compiles (a `String` is a `Collection` and is `Comparable`). `self countOrdered: 42` is rejected with an `Argument 1 of 'countOrdered:' … expects Collection(Object) & Comparable, got Integer` diagnostic, and `self countOrdered: #(1, 2)` is rejected because `List does not conform to protocol Comparable`. The wording of these messages may change. Both halves count: with a parameter `n :: Integer & Comparable`, `"seven"` and `3.5` are rejected (each is `Comparable` but not an `Integer`), and an argument whose class does not conform to the protocol is rejected even when it passes the class half. Inside the method, `items` is typed as the intersection and answers what any of its members answers: `items size` (from `Collection`) and `items < other` (from `Comparable`) are accepted, and `items frobnicate` draws a `does not understand` warning. The rule also covers a `&` or `\` combined with a union, through aliases at any depth: with `(Symbol \ #north) | Nil`, `#north` is rejected while `#south` and `nil` are accepted, and with `(Integer | String) & Comparable`, `3` and `"s"` are accepted while `3.5` is rejected. An alias to a protocol counts as that protocol on either side of `&` (`Animal & Noisy` with `type Noisy = Barker` requires `Barker`). Use a plain protocol type when only one half matters; `&` earns its keep when a class constraint and a protocol constraint both do. Two unrelated sealed classes intersect to `Never`, so `Integer & String` is never useful.

**`\` — documenting a symbol set with members ruled out.** Only symbol singletons can be subtracted, and only from `Symbol` (or from an earlier `\`-chain). `Object \ Number` is not defined; see the limit above.

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
describeHeading: heading :: Symbol \ #north -> String => heading asString
```

At a call site, `self describeHeading: #south` compiles, while `self describeHeading: #north` is rejected with `Argument 1 of 'describeHeading:' … expects Symbol \ #north, got #north`. A plain `Symbol` is rejected the same way, because it might be `#north`; a value a guard has already narrowed (see the next example) is accepted. An untyped (`Dynamic`) argument is accepted, as for any other parameter type, and is flagged by the "Dynamic in typed class" lint inside a `typed` class. The same rule applies when a value flows into an annotated local: a plain `Symbol` draws a `Type mismatch` warning until a guard has narrowed it. For a closed set of tags, prefer a [`type` alias](#named-type-aliases-type-declarations-adr-0108) of a union; reach for `\` when the set is *open* and you want to exclude a few reserved members (`type PublicTag = Symbol \ (#reserved | #internal)`).

**What the checker infers.** The same operators appear in inferred types and diagnostics, so you can read them without having written them:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
stopOrGo: signal :: Symbol -> String =>
  signal =:= #stop ifTrue: [^"stopped"]
  rest :: Symbol \ #stop := signal   // narrowed by the guard, so this is accepted
  rest asString

incrementIfInteger: x :: Object -> Integer =>
  (x isKindOf: Integer) ifFalse: [^0]
  x + 1                              // x is Integer for the rest of the method
```

- After `signal =:= #stop ifTrue: [^...]` (or `==`), `signal` is `Symbol \ #stop` for the rest of the method. Annotating a local with a *narrower* type than the checker knows, such as `kept :: #stop := signal` after the guard, reports `Type mismatch: declared as #stop, got Symbol \ #stop`.
- After `(x isKindOf: Foo) ifTrue: [^...]`, the checker tracks the rest of the method as `T \ Foo`. It appears in diagnostics (for example ``comparison can never be true: `Object \ Integer` is never a `Integer` ``) but it is a display of the narrowing, not a type you can usefully annotate by hand.
- A `match:` over a closed singleton union reports what its arms left out, again as a residual: with arms for `#north`, `#south` and `#east` only, a scrutinee typed `#north | #south | #east | #west` gets the advisory warning ``non-exhaustive match: `#west` is not handled (residual type: `#west`)``. Add the missing arm or a `_ ->` wildcard.

The examples above are compiled with the rest of the stdlib tests, in `stdlib/test/set_theoretic_docs_examples_test.bt`. The residual warning is a warning, so it is pinned separately in `test-package-compiler/cases/set_theoretic_operators/main.bt`. See [ADR 0102](ADR/0102-set-theoretic-type-operators.md) for the operators and [ADR 0068](ADR/0068-parametric-types-and-protocols.md) for protocols.

### Named Type Aliases (`type` Declarations) (ADR 0108)

A `type` declaration names an existing type annotation for reuse across signatures:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
/// How a supervised child restarts after exit.
type RestartStrategy = #temporary | #transient | #permanent

type OptionalString = String | Nil
type JsonKey = String | Symbol
type Timeout = Integer | #infinity
type PublicTag = Symbol \ (#reserved | #internal)
type PrintableInt = Integer & Printable

// A union too long for one line may lead with its own `|`, which is how
// `beamtalk fmt` writes it: `type Kind =` alone, then `| member` lines.
type Kind =
  | #does_not_understand | #arity_mismatch | #immutable_value | #runtime_error
  | #index_out_of_bounds | #empty_collection | #empty_queue | #not_found
```

**Transparent, not nominal.** `RestartStrategy` and `#temporary | #transient | #permanent` are the same type — a reference to the alias expands to its right-hand-side annotation everywhere type annotations are resolved: parameter types, return types, typed locals, both sides of `|`/`\`/`&`, [narrowing](#control-flow-narrowing), and `match:`/`matchExhaustive:` exhaustiveness. Two aliases with the same expansion are interchangeable, and there is no runtime tag distinguishing them — a `RestartStrategy` value *is* the atom `temporary`, exactly the value a hand-written union annotation would carry. A `type` declaration is erased entirely at compile time: no BEAM module, no runtime object, no live process.

**A file may declare only aliases.** A source file with `type` declarations and no class or protocol is valid. `beamtalk build`, `check`, `test`, the REPL package load (`:sync`, `Workspace load:`) and MCP `load_project` all accept it, and the other files of the package resolve its aliases. Stdlib keeps each alias beside the one class it belongs to, but nothing requires that.

```beamtalk
type Direction = #north | #south | #east | #west

Object subclass: Compass
  heading: h :: Direction =>
    h matchExhaustive: [
      #north -> 0;
      #south -> 180;
      #east  -> 90;
      #west  -> 270
    ]

  defaultHeading -> Direction => #north
```

**`type` is a contextual keyword.** It is recognized only at top-level declaration position via a three-token lookahead (`type` + uppercase identifier + `=`). It remains a legal identifier everywhere else — `type := 5`, `foo type`, `type printString` are all unaffected.

**Exhaustiveness is inherited, not new.** Because an alias reference expands to its structural annotation before any checker runs, the [advisory `match:` warning and asserted `matchExhaustive:` error](#match-expression) apply exactly as they would to the spelled-out union — no new exhaustiveness machinery. Adding a member to the alias declaration makes every `matchExhaustive:` over it non-exhaustive in one edit:

<!-- btskip: does not run as written: cannot verify 'matchExhaustive:' is exhaustive — scrutinee type 'Dynam -->
```beamtalk
heading match: [
  #north -> 0;
  #south -> 180;
  #east  -> 90
]
// ⚠ Warning: non-exhaustive match: `#west` is not handled (residual type: `#west`)

heading matchExhaustive: [
  #north -> 0;
  #south -> 180;
  #east  -> 90
]
// ⛔ Error: non-exhaustive matchExhaustive: `#west` is not handled (residual type: `#west`)
```

A value outside the named union is flagged the same way an inline union would be:

```beamtalk
p :: RestartStrategy := #premanent
// ⚠ Warning: Type mismatch: declared as RestartStrategy
//    (#temporary | #transient | #permanent), got #premanent
```

**Exported by default, like classes and protocols.** A `type` declaration is visible to any package that depends on the declaring one, unless marked `internal`:

```beamtalk
internal type ParserState = Integer | String
```

An `internal` alias is package-private, following the same model as [class- and method-level `internal`](#visibility-and-access-control-adr-0071) (ADR 0071): usable within the declaring package, a compile error to reference from outside it. Because aliases are transparent, referencing an internal alias from a *public* signature is also a compile error even within the same package (the same "leaked visibility" rule 0071 already applies to internal classes) — and so is reaching one through the expansion of a public alias, since a public alias has no "internal signature" escape hatch of its own:

```beamtalk
internal type Priv = Integer
type Pub = Priv | String
// ⛔ Error: Internal type alias 'Priv' appears in the expansion of
//    public type alias 'Pub'
```

**Constraints:**

- Single-letter names are rejected at parse time — reserved for [ADR 0068's implicit method-local type parameters](#parametric-types--generics-adr-0068): `type T = Integer | Nil` is a declaration error.
- Alias names share the class/protocol namespace: declaring an alias with the same name as an existing class or protocol (or vice versa) is a compile error.
- Two aliases whose names differ only in capitals and underscores (`MyType` and `My_type`) cannot be used in one class, also when they come from different files: both would become the Erlang type `my_type()`. This is a compile error; rename one of them. At the REPL, declaring one while the other is loaded is an error too.
- The RHS accepts any type annotation: unions (`|`), singletons (`#foo`), generics (`List(Integer)`), difference (`\`), intersection (`&`), and combinations of these.
- Aliases may reference other aliases. An alias whose references lead back to itself, directly or through other aliases (in other files too), is *recursive*, and is checked at declaration time (ADR 0164 §3): every cycle must pass through a type constructor such as `List(…)`, `Block(…)` or a map-shape field (`type Loop = Loop | Integer` → ``type alias cycle: `Loop` → `Loop` is not guarded by a type constructor``; `|`, `&`, `\` and other aliases do not guard); a recursive reference passes the referring alias's own parameters, written bare (`Tree(T)`, not `Tree(List(T))` or a bare `Tree`); nothing recursive may appear on the right of `\` or as a direct operand of `&` or `\`; and a recursive body cannot use `Self`.
- A parametric alias declares its parameters like a class does: `type Option(T) = T | Nil`, `type Table(V) = Dictionary(String, V)` (ADR 0164). A parameter starts with an uppercase letter (`type Box(t) = …` is an error: ``type parameter `t` of `Box` must start with an uppercase letter``), and a list must name at least one (`type Foo() = …` is an error; write `type Foo = …`). The declaration is checked: a duplicate parameter, a parameter with the name of a class, protocol or alias, and a parameter given type arguments (`type Apply(F, T) = F(T)`) are errors, and a parameter the right-hand side never uses is a warning. A reference substitutes its arguments into the body: `Option(Integer)` means `Integer | Nil`. A bare `Option`, or a missing argument, makes the parameter `Dynamic`, so a bare `Option` means `Dynamic | Nil`; an extra argument is ignored. A missing or an extra argument is a warning (``type alias `Option` takes 1 type argument but was given 2``); a bare `Option` is not.
- A recursive alias without parameters is supported (ADR 0164 §4): `type Nested = Integer | String | List(Nested)`. A reference to one is resolved lazily, and the checker unfolds it one level at a time where it needs to look inside, so `#(1, #("two"))` is a `Nested` and `#(#sym)` is not. A value of a recursive alias behaves as its one-level unfolding everywhere else too: a send to it is checked against every member (`n size` warns that `Integer` does not understand `size`), `isNil`, `isKindOf:`, `match:` and `matchExhaustive:` narrow it (an `l :: List` arm binds `l` as `List(Nested)`, and `l first` answers `Nested`), and it is checked when passed as an argument, returned, stored in a slot or passed where a protocol is expected. Diagnostics name the alias with its one level (`Nested (Integer | String | List(Nested))`), and so does hover. When every arm of a `match:` or `matchExhaustive:` is a `nil`, `x :: C`, `_` or variable pattern, an `x :: C` arm covers a member `C(…)` whatever its type arguments; an arm that destructures (`#(h | t)`, `Result ok: v`) leaves a generic member to the `List` and `Result` checks instead. The Dialyzer `-type` of a recursive alias is recursive too (`-type nested() :: integer() | binary() | [nested()]`). Two recursive aliases with the same structure are interchangeable even when declared independently. A recursive alias *with* parameters (`type Tree(T) = T | List(Tree(T))`) is not supported yet, and is rejected with ``type alias cycle: `Tree` → `Tree`: recursive type aliases with parameters are not supported yet``. An `internal` recursive alias cannot appear in any signature the package exports (an internal class's or an internal method's included): an exported signature spells out internal aliases, and a recursive one has no finite spelling. Make the alias public instead.

```beamtalk
type Nested = Integer | String | List(Nested)
// => "Nested"
n :: Nested := #(1, #("two"))
// => #(1, #("two"))
```

- Doc comments (`///`) above a `type` declaration are preserved and shown by `Beamtalk help: <Alias>` and LSP hover.

**Erlang interop.** Codegen emits a named Erlang `-type` attribute for each alias declared in a module, and method `-spec` attributes reference it via `user_type` instead of expanding to `any()`. Erlang/Elixir consumers of a compiled Beamtalk module see idiomatic Dialyzer types (e.g. `-type restart_strategy() :: 'temporary' | 'transient' | 'permanent'.`), parametric and recursive ones included. The Erlang name is the alias's name in snake_case, so `MyType` and `My_type` are one Erlang type: declaring both in one file, using both in one class, or loading both in a workspace is an error that names the two aliases. See [Dialyzer Spec Generation](#dialyzer-spec-generation) for details.

**REPL echo.** Declaring an alias at the REPL echoes its name as a String. An alias has no runtime value, so there is nothing else to show:

```beamtalk
type Direction = #north | #south | #east | #west
// => "Direction"
```

**Redefining an alias.** Declaring an alias again at the REPL replaces it, after the same declaration checks a new alias gets: a redefinition that would make an unguarded cycle (`type Nested = Nested | Integer`) is rejected and the old definition stays. A loaded class that uses the alias, directly or through another alias, is checked again against the new definition, and any new warning shows up with the workspace's other findings. That includes a change of parameter count: after `type Opt(T) = T | Nil` becomes `type Opt(T, E) = T | E | Nil`, a method annotated `Opt(Integer)` warns that `Opt` takes 2 type arguments but was given 1. A reference the checker resolved against the old definition is never mixed with the new one: it reads as `Dynamic` ("type alias redefined") until the code that holds it is compiled again.

**Tooling.** The LSP offers completions, go-to-definition, find-references, and hover for alias names in `.bt` files, a recursive alias's references to itself included. Inside a parametric alias's declaration it does the same for the parameters: go-to-definition on the `V` in `Dictionary(String, V)` reaches the `V` of `type Table(V)`, and completion offers `V`. Hover, completion and `:help` show an alias's head with its parameters (`type Table(V) = Dictionary(String, V)`). In the REPL, `type` declarations are accepted as input and persist for the rest of the session; declaring `type Direction = ...` at the prompt echoes the declared name as a String (`"Direction"`) — an alias is erased at compile time and has no runtime value, so the REPL echoes its name (a class definition, by contrast, echoes the class itself); `:help <Alias>` and `Beamtalk help: <Alias>` render the declaration, its expansion, and any doc comment. Stdlib-declared type aliases (e.g. `RestartStrategy`, `Timeout`) are available automatically in a fresh REPL session — `::` typed locals referencing them resolve without a prior declaration, and `Beamtalk help: RestartStrategy` ends with `Declared in: stdlib`. In a project's workspace, the prompt, the IDE's run box and MCP `evaluate` also know the aliases of the project and those its dependencies export (not their `internal` ones); a changed alias counts once its file is loaded. A session-declared `type` with the same name shadows the stdlib alias. The System Browser and the VS Code Workspace Explorer sidebar list declared aliases in a "Type Aliases" section alongside Classes and Protocols; the sidebar shows a parametric alias as `Table(V)` and marks a recursive one. `browse-type-aliases` rows carry `params` and `recursive` for the same purpose. See [`docs/development/surface-parity.md`](development/surface-parity.md) for the full cross-surface matrix.

### Shape Types (ADR 0147)

A **shape** is a structural type for a dictionary whose symbol keys each have
their own value type. It is written like the map literal it describes and is
usable anywhere a type is: annotations, `type` aliases, generic arguments and
unions.

<!-- btskip: does not run as written: 'Point' is already defined as a class — type aliases share the class/p -->
```beamtalk
type Point = #{#x => Integer, #y => Integer}

p :: Point := #{#x => 1, #y => 2}
p at: #x                          // Integer
p at: #z ifAbsent: [0]            // ⚠ `#z` is not a key of Point
q :: Point := #{#x => 1}          // ⚠ missing required key `#y`
```

**Required and optional keys.** `#k => T` is a required key. `?#k => T` is an
optional key: it may be missing. Optional is a property of the key, not the
value: `?#k => T` means the key may be absent, while `#k => T | Nil` means it
is present and may hold `nil`.

```beamtalk
type WebSocketOptions = #{
  ?#maxFrameSize => Integer,
  ?#compress => Boolean,
  ?#deflateOptions => Dictionary(Symbol, Object)
}
```

**Closed and open.** A shape is closed by default: a key it does not name is a
warning. A trailing `...` makes it open, so other keys may be present
(`#{#kind => Symbol, ...}`). Use an open shape for maps that flow through
layers that add their own keys.

**Subtyping with `Dictionary`.** Shapes are covariant in their value types,
because dictionaries are immutable.

- A shape is assignable to another shape when every required key of the target
  is required in the source with an assignable type, and every source key the
  target does not name is allowed only if the target is open.
- A **closed** shape is assignable to `Dictionary(Symbol, V)` when every field
  type is assignable to `V`. So `Dictionary(Symbol, Object)` accepts every
  closed shape. A generic helper over symbol-keyed maps should be annotated
  `Dictionary(Symbol, Object)`, not with a particular shape alias.
- An **open** shape is assignable to `Dictionary(K, V)` only when `K` and `V`
  accept `Object` (or are `Dynamic`), because its unnamed entries are
  `Object`-keyed and `Object`-valued. It does **not** widen to
  `Dictionary(Symbol, Object)`; use bare `Dictionary` for a parameter that
  must take open shapes.
- Bare `Dictionary` (and a `Dictionary` with a `Dynamic` argument) is
  assignable to any shape, silently, so `Dictionary new` keeps working where a
  shape is expected. A fully typed `Dictionary(Symbol, Object)` is not; assert
  it with an annotated local, which is an unchecked narrowing cast.

**Literal inference.** A map literal whose keys are all symbol literals infers
a closed shape, nested literals inferring nested shapes. `opts := #{#body => "ok", #timeout => 5000}`
has type `#{#body => String, #timeout => Integer}`, so passing `opts` to a
shape-typed parameter is checked key by key. Any other literal infers
`Dictionary(K, V)`.

**Shape-aware operations.** Only these use the per-key types, and the key must
have a singleton symbol type (a literal `#k`, or a local bound to one):

| Operation | Required key | Optional key | Key not in shape |
|---|---|---|---|
| `at: #k` | `T` | `T` (raises at run time if absent) | closed: warning; open: `Object` |
| `at: #k ifAbsent: [b]` | `T` | `T \| B` | closed: warning; open: `Object \| B` |
| `at: #k ifPresent: [:v \| ...]` | block gets `T` | block gets `T` | closed: warning; open: block gets `Object` |
| map pattern `#{#k => v}` | `v :: T` | `v :: T` | closed: warning; open: `v :: Object` |
| `at: #k put: v` | shape with `#k => typeof(v)`, required | same | shape gains `#k`, required |

Every other message (`keys`, `do:`, `collect:`, `removeKey:`, `merge:`, ...)
treats the shape as `Dictionary(K, V)`. On a union receiver (`S | Nil`) a
keyed read answers the union of each member's result.

**Diagnostics** are warnings (ADR 0100), and name the offending key: a literal
checked against a shape reports a missing required key, an unknown key in a
closed shape, or a wrong value type. A misspelt key gets a suggestion:
`#maxFramSize` against a closed `#maxFrameSize` reports
``key `#maxFramSize` is not named by the closed expected shape — did you mean `#maxFrameSize`?``
when the target key is optional, and ``missing required key `#maxFrameSize` — did you misspell it as `#maxFramSize`?``
when it is required.

**FFI mapping.** The spec reader maps Erlang map types with atom keys to
shapes: `k := T` becomes `#k => T`, `k => T` becomes `?#k => T`, and a general
key field (`atom() => term()`) adds a trailing `...`. Maps with no atom keys
stay `Dictionary`. `(Erlang uri_string) parse: url` therefore answers a closed
shape with seven optional keys, or the error tuple. Value types are whatever
the spec reader already produced, so `unicode:chardata()` fields stay loose.

**Runtime.** None. Shapes are erased like every other annotation, a shape in a
signature still emits `map()` in the Erlang `-spec`, and a shape-typed value is
an ordinary `Dictionary`. A shape is a claim about maps the program builds
itself (options, config) or that a trusted FFI spec describes. It does not
validate anything: keep runtime validators for value ranges and for callers
that build the map dynamically.

**Class metadata.** A shape field is recorded as `Dictionary` in class
metadata (BT-4788): the metadata is stored as atoms, which are limited to 255
bytes, and a shape's text can exceed that. Code in the defining package sees
the shape; a package that reads the class from its compiled metadata sees
`Dictionary`, so a key the shape would have checked is not checked there.
Declare a [type alias](#named-type-aliases-type-declarations-adr-0108) in the package's own source if its users
need the shape.

**What to shape.** Shape leaf option sets (`WebSocketOptions`). Keep shared or
generic option bags, and any map whose keys are added at runtime, as
`Dictionary(Symbol, Object)`.

**External data.** Do not use shapes for JSON or YAML. Their keys are strings
(shapes take symbol keys only) and their types are erased, so a shape over
decoded data is an unchecked claim that looks like a guarantee. Parse external
data into [`Value` classes](#value-subclass-in-depth) at the boundary instead.

**Tooling.** Redefining a shape alias re-checks its use sites through the same
hot-reload trigger as any alias. The LSP offers key completion after `at: #`
on a shape-typed receiver and hover showing a key's type. In the REPL,
`type Point = #{...}` echoes `"Point"` and `Beamtalk help: Point` shows the expansion.

### Control Flow Narrowing

When the type checker recognises a type-testing pattern followed by `ifTrue:` / `ifFalse:`, it narrows the variable's type inside the block scope:

<!-- btskip: shows `@expect` directives, which need an enclosing method -->
```beamtalk
// class identity check — narrows to exact class
process: x :: Object =>
  x class =:= Integer ifTrue: [
    x + 1          // x is Integer here — has '+'
  ]
  x + 1            // x is Object here — no narrowing outside the block

// kind check — narrows to class including subclasses
process: x :: Object =>
  (x isKindOf: Number) ifTrue: [
    x abs           // x is Number here
  ]

// early return narrows the rest of the method
validate: x :: Object =>
  x isNil ifTrue: [^nil]
  x doSomething    // x is non-nil for the remainder

// isKindOf: guard-and-return also narrows the rest of the method (BT-2825)
render: coll :: Printable | Nil -> String =>
  coll isNil ifTrue: [^""]
  (coll isKindOf: List) ifFalse: [^""]
  items :: List := coll   // no `@expect type` needed — coll is List here
  items inject: "" into: [:acc :item | acc ++ item asString]
```

**Supported narrowing patterns:**

| Pattern | Narrows to | Scope |
|---|---|---|
| `x class =:= Foo ifTrue: [...]` | `x` is `Foo` in true block | True block only |
| `(x isKindOf: Foo) ifTrue: [...]` | `x` is `Foo` in true block | True block only |
| `(x isKindOf: Foo) ifFalse: [...]` | `x` is `T \ Foo` in false block | False block only |
| `(x isKindOf: Foo) ifFalse: [^...]` | `x` is `Foo` after the statement | Rest of method |
| `(x isKindOf: Foo) ifTrue: [^...]` | `x` is `T \ Foo` after the statement | Rest of method |
| `(x isKindOf: Foo) ifTrue: [^...] ifFalse: [...]` | `x` is `T \ Foo` after the statement | Rest of method |
| `x isNil ifTrue: [^...]` | `x` is non-nil after the statement | Rest of method |
| `x isNil ifTrue: [self error: "..."]` | `x` is non-nil after the statement | Rest of method |
| `x isNil ifFalse: [...]` | `x` is non-nil in false block | False block |
| `x isNil ifFalse: [^...]` | `x` is nil after the statement | Rest of method |
| `x isNil ifTrue: [^...] ifFalse: [...]` | `x` is non-nil in false block | False block |
| `x ifNotNil: [:v \| ...]` | `v` is non-nil in block | Block only |
| `x ifNil: [...] ifNotNil: [:v \| ...]` | `v` is non-nil in notNil block | NotNil block |
| `x notNil ifTrue: [...]` / `x notNil ifFalse: [^...]` | same as `x isNil` with the branches swapped: `x` is non-nil in the true block / after the statement | True block / rest of method |
| `x notNil and: [...]` | `x` is non-nil in block, including nested block-argument positions | Block only |
| `x isNil or: [...]` | `x` is non-nil in the block (it runs only when `x isNil` was false) | Block only |
| `(a isNil or: [b isNil]) ifTrue: [^...]` | every tested var is non-nil after the statement | Rest of method |
| `(a isNil or: [b isNil]) ifFalse: [...]` | every tested var is non-nil in false block | False block |
| `(a notNil and: [b notNil]) ifFalse: [^...]` | every tested var is non-nil after the statement | Rest of method |
| `(a notNil and: [b notNil]) ifTrue: [...]` | every tested var is non-nil in true block | True block |
| `(p and: [x notNil]) ifTrue: [...]` (`p` is any condition the checker does not read) | `x` is non-nil in true block | True block |
| `(x isNil or: [p]) ifTrue: [^...]` / `(x isNil or: [p]) ifFalse: [...]` | `x` is non-nil after the statement / in the false block | Rest of method / false block |
| `(x notNil and: [k isKindOf: Foo]) ifTrue: [...]` | `x` is non-nil and `k` is `Foo` in true block | True block |
| `(x notNil and: [y notNil and: [p]]) ifTrue: [...]` | `x` and `y` are non-nil in true block | True block |
| `x isNil not ifTrue: [...]`, `(k isKindOf: Integer) not ifTrue: [^...]`, `(a isNil or: [b isNil]) not ifTrue: [...]` | `not` swaps the true and false facts, so each narrows as its un-negated dual would; it composes with `and:` / `or:` in either position | True block / rest of method |
| `[x notNil] whileTrue: [...]`, `[n notNil and: [p]] whileTrue: [...]`, `[n isNil] whileFalse: [...]` | the condition block's last expression narrows the start of the loop body, as `ifTrue:` / `ifFalse:` would, also for a variable the loop assigns: until the assignment. A `self.<field>` test narrows until a self-send or a write to the field, as in a branch arm (BT-4713, BT-4788, BT-7336) | Loop body |
| `[x isNil] whileTrue: [...]`, `[x notNil] whileFalse: [...]` | the opposite of what the body starts with: `x` is non-nil after the statement (BT-7336) | Rest of method |
| `(x := self next) notNil ifTrue: [...]`, `[(x := self next) notNil] whileTrue: [...]` | same as a test of `x` itself, for every test in this table (BT-7336) | As for the test of `x` |
| `c := x notNil. c ifTrue: [...]` (also `ifFalse:`, `not`, `and:` / `or:`, `whileTrue:`, post-guard) | a local assigned a condition stands for what that condition proves. Dropped when the local or any variable it tests is reassigned, when a block assigns either, and for `self.<field>` tests; an alias never proves more than the inline test (BT-4714) | Branch arms / loop body / method remainder, as for the inline test |
| `(p or: [x notNil]) ifTrue: [...]`, `(x notNil or: [p]) ifTrue: [...]`, `(x isNil and: [p]) ifFalse: [...]` | **no narrowing** — the other side may have decided the answer | — |
| `x =:= #sym ifTrue: [^...]` | `x` is `T \ #sym` after the statement | Rest of method |
| `x == #sym ifTrue: [^...]` | `x` is `T \ #sym` after the statement | Rest of method |
| `(x respondsTo: #sel) ifFalse: [^...]` | `x` narrows post-guard | Rest of method |
| `(x =:= false) ifTrue: [^...]` | `x` is `T \ False` after the statement | Rest of method |
| `(x == true) ifTrue: [^...]` | `x` is `T \ True` after the statement | Rest of method |
| `(x =:= false) ifTrue: [...] ifFalse: [...]` | `x` is `False` in the true block, `T \ False` in the false block | Each block |
| `(x =:= nil) ifFalse: [...]` / `(x =:= nil) ifTrue: [^...]` | same as `x isNil` | False block / rest of method |
| `(x =/= nil) ifTrue: [...]` / `(x =/= nil) ifFalse: [^...]` | same as `x notNil`: `x` is non-nil in the true block / after the statement | True block / rest of method |
| `x isError ifTrue: [...]`, `x isOk ifFalse: [...]`, `x ifError: [:e \| ...]`, the `ifError:` block of `x ifOk:ifError:` | a local `x :: Result(T, E)` is known to be the error variant, so `^x` fits any `Result(U, E)` return; sends on `x` are typed as before (BT-5290) | That block only |

**Known gaps (accepted, BT-4788).** The checker misses these on purpose; each is a missed warning or a wider type, never a crash.

- **Self-sends and `self.<field>` narrowing.** A send to `self` or `super` drops the field narrowings before the next statement, since the callee may reassign the field. The checker does not see a self-send that happens through an alias (`me := self. me reset`), through a block stored and run later, through a block that runs more than once (a self-send late in a loop body is not seen by an earlier statement of the next pass; a direct `self.f := ...` there is), or through a method that catches the exception internally. A field narrowing may survive these. Narrow into a local (`f := self.f`) when the value must stay stable.
- **Tail `match:`.** An arm that is a bare `^expr` leaves the method, so it contributes `Never` to the `match:`; a `match:` that is the method's last statement gets those `^` types back in its return type. That holds only for the bare, unparenthesised tail `match:`. If it is parenthesised, wrapped in `^`, assigned, or nested in another expression, the `^` types are not restored, so a mismatch against the declared return type can go unreported. Collecting `^` types for the whole body conflicts with the `then: [:x | ^x]` → `Never` rule and needs its own design.

The diverging-guard pattern (`isNil ifTrue: [self error: "..."]`) recognises any block whose body infers as `Never` — including calls to `error:`, `notImplemented`, or any `-> Never` method — not just non-local returns (`^`). Narrowing also works on `self.field` reads: inside `self.field isNil ifFalse: [...]`, the field narrows to non-nil within the block.

**`notNil and:` (BT-2872):** `x notNil and: [...]` narrows `x` to non-nil for the whole block argument — not just where `x` is a further send's receiver, but in any nested position, including as an argument to a binary send inside a further-nested block (`local notNil and: [local > 0 and: [5 >= local]]` narrows `local` inside `5 >= local` too). The narrowing does not survive past the block — a later unguarded use of `x` after the `and:` send is unaffected.

**Mixed `and:` / `or:` chains (BT-4710):** every condition has two sets of facts — what is true of each variable when it answers `true`, and when it answers `false`. A single test (`isNil`, `notNil`, `isKindOf:`, …) contributes its own narrowing. `a and: [b]` is true only when both are, so it carries both sides' true facts (`b` is checked under `a`'s); it is false when *either* is, so only a variable both sides narrow stays narrowed, to the union of the two types. `or:` is the dual. `c not` answers the same two sets swapped (BT-4711). A part the checker does not understand (a plain `Boolean`, a multi-statement block, a call) contributes no facts but does not stop the rest of the chain from narrowing. `ifTrue:`, `ifFalse:`, `ifTrue:ifFalse:`, early return, the lazy `and:` / `or:` blocks and the loops all read the same facts.

**Loops (BT-4713, BT-7336):** the condition of `whileTrue:` / `whileFalse:` is evaluated again before every run of the body, so what its last expression proves holds at the start of each run, whatever the previous one assigned. That makes the usual loop that reads until `nil` check without an annotation:

```beamtalk
parents := #{"leaf" => "branch", "branch" => "root"}
size := 0
node := parents at: "leaf" ifAbsent: [nil]     // String | Nil
[node notNil] whileTrue: [
  size := size + node size                     // node is a String here
  node := parents at: node ifAbsent: [nil]     // String | Nil again, from here on
]
size                                           // => 10
node                                           // => nil
```

The test is applied to every type the variable can have when the loop starts over, not only to the one it had before the loop, so `[line notNil]` leaves in a value of another type that the body assigns. An assignment anywhere in the body ends the narrowing for the statements after it, including one in a nested block or a `match:` arm; an inner block that runs more than once and assigns the variable never sees the narrowed type. The statement after the loop starts with the opposite of the condition, since a `^` or an error in the body leaves the method rather than only the loop. This holds only for a loop that is a statement of its own, not for one in a cascade or inside another expression. Both blocks must be written in place: a condition or body held in a variable is not read. Of `[(a := self next) notNil and: [(b := self next) notNil]] whileTrue: [...]` only `a` is narrowed, because an assignment in the block of an `and:` / `or:` drops what is known of that variable.

**Combined nil-guards (BT-4107):** an `or:`-chain of `isNil` tests narrows *every* tested variable — `(a isNil or: [b isNil]) ifTrue: [^nil]` proves both `a` and `b` non-nil afterwards (`or:` is false only when both disjuncts are false), and both are non-nil inside the `ifFalse:` arm. Dually, `(a notNil and: [b notNil]) ifFalse: [^nil]` proves both non-nil afterwards, and both are non-nil inside the `ifTrue:` arm. The complementary directions are disjunctive and never narrow: an `or:` guard that holds (or an `and:` guard that fails) only proves *some* variable is nil, not which. As a consequence, a lone `a notNil` test narrows too (`ifFalse: [^...]` post-guard, `ifTrue:` in-branch).

**`isKindOf:` guard-and-return (BT-2825):** the same diverging-guard treatment `isNil` gets also applies to `isKindOf:` — `(x isKindOf: Foo) ifFalse: [^default]` proves `x` is `Foo` for the rest of the method, and `(x isKindOf: Foo) ifTrue: [^default]` proves `x` is `T \ Foo`. This also closes a related gap: when `x`'s declared type is a Protocol (e.g. `Printable`) and `Foo` is a concrete class, the narrowed type collapses to the bare `Foo` — a runtime `isKindOf: Foo` check is a stronger proof than the protocol annotation, so the narrowed value is assignable to a `Foo`-typed local without an `@expect type` escape hatch.

**`nil` equality (BT-4712):** `x =:= nil` and `x == nil` narrow exactly like `x isNil`; `x =/= nil` and `x /= nil` narrow like `x notNil`. Either operand order works (`nil =:= x`), and the tests narrow inside `and:` / `or:` blocks too. `nil` is the only instance of `UndefinedObject`, so the equality test and `isNil` are the same fact.

**Boolean-literal equality (BT-4638):** `x =:= false` and `x =:= true` (also `==`, and either operand order) narrow exactly like `x isKindOf: False` / `x isKindOf: True`, because `true` and `false` are the only instances of the sealed classes `True` and `False`. `(x =:= false) ifTrue: [^0]` removes `False` from `x` afterwards (`Integer | False` becomes `Integer`). The negated spellings `/=` and `=/=` are not narrowed. Testing a variable whose *inferred* type can never be that boolean also produces the "comparison can never be true" hint: after `n := 3`, `(n =:= false)` reports that `Integer` is never a `False`. As with `isKindOf:`, a declared (annotated) type does not fire the hint, since annotations are unverified promises and a defensive guard against them is legitimate.

**Singleton-equality guard-and-return (BT-3369):** the same diverging-guard treatment extends to singleton-equality checks — `x == #undefined ifTrue: [^false]` proves `x` is not `#undefined` for the rest of the method, narrowing to `T \ #undefined`. Both `==` and `=:=` are accepted (they are provably equivalent for atom/symbol comparisons). `respondsTo:` guards also carry forward: `(x respondsTo: #foo) ifFalse: [^default]` narrows `x` post-guard.

### Conditional Return Type Inference

`ifTrue:ifFalse:` on `Boolean` (and `True`/`False`) is declared as `Block(R), Block(R) -> R` — the type checker unifies both arms to a common return type. The result of a conditional expression is now statically typed rather than `Dynamic`:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
x := condition ifTrue: [42] ifFalse: [0]
// x is inferred as Integer (not Dynamic)

result isOk ifTrue: [result unwrap] ifFalse: [default]
// inferred as the common type of both arms
```

The solo forms — `ifTrue: [...]` and `ifFalse: [...]` — can't unify to a bare `R` the way the two-armed form does: `Boolean>>ifTrue:`/`ifFalse:` are deliberately declared with no return type, because on an unnarrowed `Boolean` receiver the checker can't statically prove whether `True` or `False` handles the send, and the sibling override (e.g. `False>>ifTrue:`) never invokes the block — it returns `self` instead. Rather than collapsing all the way to `Dynamic`, a solo send infers the union of that `Boolean` self-branch and the block's own return type (BT-2868):

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
flag :: Boolean := x > y
flag ifTrue: [1]
// inferred as Boolean | Integer, not Dynamic

flag ifFalse: ["no"]
// inferred as Boolean | String
```

A receiver already narrowed to exactly `True` or `False` (e.g. inside an `x isKindOf:`-style guard, or after control-flow narrowing) is unaffected — `True>>ifTrue:`/`False>>ifFalse:` declare concrete `-> R` return types and resolve normally, without the extra `Boolean` union member.

`ifNil:ifNotNil:` (and `ifNotNil:ifNil:`) on nullable receivers also infers a branch-union return type — `typeof(nilBranch) | typeof(notNilBranch)`. A branch containing a non-local return (`^`) contributes `Never`, leaving only the surviving branch's type:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
name :: String | nil := dictionary at: "name"
result := name ifNil: ["unknown"] ifNotNil: [:n | n size]
// result is inferred as String | Integer

value := name ifNil: [^nil] ifNotNil: [:n | n]
// value is inferred as String (nil branch contributes Never, skipped)
```

The solo forms — `ifNil: [...]` and `ifNotNil: [:v | ...]` — infer the same way, unioning the block's return type with the "self" branch (executed when the nil-check doesn't match):

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
name :: String | nil := dictionary at: "name"
name ifNil: ["unknown"]
// inferred as String (T | R, where T = String and R = String both dedup)

count :: Integer | nil := dictionary at: "count"
count ifNil: ["none"]
// inferred as Integer | String (T | R)

name ifNotNil: [:n | n size]
// inferred as Integer | Nil (R | Nil)
```

### Union + Narrowing Compose

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
name :: String | nil := dictionary at: "name"
name isNil ifTrue: [^"unknown"]
name size              // name is narrowed to String — nil eliminated by early return
```

---

## Control Flow and Mutations

Beamtalk supports Smalltalk-style control flow via messages to booleans and blocks, with full mutation support via a universal state-threading protocol ([ADR 0041](ADR/0041-universal-state-threading-block-protocol.md)).

### How It Works

The compiler uses a two-tier optimization for block mutations:

- **Tier 1 (stdlib control flow):** `whileTrue:`, `do:`, `collect:`, `timesRepeat:`, etc. — inlined tail-recursive loops with versioned state variables. Zero overhead.
- **Tier 2 (user-defined methods):** All other methods accepting blocks — universal `{Result, StateAcc}` protocol. Pure blocks have no overhead; stateful blocks pay ~65ns per invocation.

**Local variable mutations** work in the blocks of control-flow messages (the table below, conditionals, `on:do:`/`ensure:`, `Result tryDo:`), written directly as the message's argument, in every method kind and in the REPL, including when the construct is an operand of a larger expression. A block that assigns a captured local and escapes (stored, returned, or passed to any other method, the actor's own methods included) is a compile error ([ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md), which amends ADR 0041's "local mutations work in all blocks"; see [What Works and What Doesn't](#what-works-and-what-doesnt)). The Tier 2 protocol remains inside the stdlib's own collection messages for dynamic receivers. **Field mutations** (`self.x :=`) in an actor instance method work in every block, stored or not ([Actor Blocks See Live State](#actor-blocks-see-live-state)). In value-type methods they require control-flow context and are a compile error in stored closures.

### Control Flow Constructs

These message sends are Tier 1 optimized — the compiler generates inlined tail-recursive loops with zero overhead:

| Construct | Example | Mutations Allowed |
|-----------|---------|-------------------|
| `ifTrue:` / `ifFalse:` / `ifTrue:ifFalse:` / `ifFalse:ifTrue:` | `flag ifFalse: [n := 0] ifTrue: [n := 1]` | ✅ |
| `whileTrue:` / `whileFalse:` | `[count < 10] whileTrue: [count := count + 1]` | ✅ |
| `whileTrue` / `whileFalse` (unary: the receiver block is condition and body, so it runs at least once) | `[self.count := self.count + 1. self.count < 10] whileTrue` | ✅ (below) |
| `timesRepeat:` | `5 timesRepeat: [sum := sum + n]` | ✅ |
| `to:do:` | `1 to: 10 do: [:n \| total := total + n]` | ✅ |
| `to:by:do:` (any `Number` step; the block parameter is a `Number`, or an `Integer` for a statically-`Integer` step) | `1 to: 2 by: 0.5 do: [:x \| total := total + x]` | ✅ |
| `do:`, `collect:`, `select:`, `reject:` | `items do: [:x \| sum := sum + x]` | ✅ |
| `inject:into:` | `items inject: 0 into: [:acc :x \| acc + x]` | ✅ |

`to:by:do:` accepts a Float step, while `to:by:` (the [Interval](#interval--arithmetic-sequences) constructor) accepts only an Integer step and raises `TypeError` otherwise ([BT-5217](https://linear.app/beamtalk/issue/BT-5217)). So `1 to: 2 by: 0.5 do: [...]` loops over 1, 1.5 and 2.0, but `(1 to: 2 by: 0.5) do: [...]` raises. The start of `to:do:` and `to:by:do:` must be an Integer: only `Integer` defines them, so `1.5 to: 3 do: [...]` raises `does_not_understand` ([BT-5235](https://linear.app/beamtalk/issue/BT-5235)).

The unary `[...] whileTrue` / `[...] whileFalse` is the keyword loop with an empty body (`[...] whileTrue: []`), so its receiver follows the rule for a `whileTrue:` condition ([BT-4313](https://linear.app/beamtalk/issue/BT-4313)). A local written in a `whileTrue:`/`whileFalse:` condition threads in every method kind and at the REPL, the unary forms included, whatever the condition or body does ([BT-4602](https://linear.app/beamtalk/issue/BT-4602)): `count := 0. [count := count + 1. count < 10] whileTrue` leaves `count` at 10. The condition runs once more than the body. The one exception is a keyword loop whose body is not a block literal (`[count := count + 1. count < 10] whileTrue: aBlock`): the loop runs its condition as a closure, so a local written in it is a compile error ([BT-4062](https://linear.app/beamtalk/issue/BT-4062)); wrap the block value in a literal (`whileTrue: [aBlock value]`).

A loop condition may also be held in a variable (`more := [queue hasNext]. more whileTrue: [...]`). The receiver of `whileTrue:` / `whileFalse:` is evaluated once and the block it answers runs on every turn; so is an argument that is not a block literal. A stored block keeps the values its locals had when it was created, so it never sees a local that the loop body assigns: in `c := [x < 3]. c whileTrue: [x := x + 1]` the condition is always `true`. The compiler warns about this shape; write such a condition inline, `[x < 3] whileTrue: [x := x + 1]` ([BT-6751](https://linear.app/beamtalk/issue/BT-6751)).

A condition must answer `true` or `false`. A loop, or a method of `List`, `Array`, `String` or `Stream` that tests its block's answer (`select:`, `detect:`, `sort:` and the like), and `Arbitrary filter:`, raises a `type_error` that names the message and the value for any other answer ([BT-7072](https://linear.app/beamtalk/issue/BT-7072)). A conditional sends its message to the value instead, so `5 ifTrue: [...]` is a `does_not_understand`, and so is the condition of a collection method written with one, such as `Set select:`. A block that assigns a captured variable runs in a loop at the call site, so there every collection raises the `type_error`.

```beamtalk
#(1, 2) select: [:x | x + 1]
// => ERROR: The condition of 'select:' must answer true or false, got 2 (Integer)
```

A `repeat` sent to a block literal is the loop `[true] whileTrue: [...]` ([BT-4589](https://linear.app/beamtalk/issue/BT-4589)), so its receiver is a loop body: the locals and REPL bindings it writes are carried from one iteration to the next, and are visible after a `^` ends the loop. An error that ends it follows the protected-region rule like any other loop.

The type checker types `repeat`, `[true] whileTrue: [...]` and `[false] whileFalse: [...]` as `Never` ([BT-6660](https://linear.app/beamtalk/issue/BT-6660)): such a loop never answers, and is left only by a `^` or an exception. A method declared `-> Integer` may therefore end in `[... ifTrue: [^n]] repeat`.

`ifFalse:ifTrue:` is the two-branch conditional with the arms in the other order ([BT-4991](https://linear.app/beamtalk/issue/BT-4991)): `c ifFalse: [a] ifTrue: [b]` answers what `c ifTrue: [b] ifFalse: [a]` answers. With at least one literal block argument, and none that takes parameters, the compiler treats it as that `ifTrue:ifFalse:` (creating a block runs nothing, so the arguments are still evaluated in the order written), so inlining, narrowing, local threading and `^` inside a block behave exactly as they do for `ifTrue:ifFalse:` (a `^` in one arm still uses the non-local-return throw/catch, as it does there). This holds for an untyped receiver too: the inline `case` sends the message only for a value that is not a Boolean. It does not apply to a `self`, `super` or class-reference receiver, or to the first message of a cascade; those, and a send whose two arguments are both not literal blocks, are ordinary sends, which `Boolean` answers. A receiver that is not a Boolean is sent `ifFalse:ifTrue:` as written, and the type checker resolves it under that selector, so a `Boolean | C` receiver loses the Boolean narrowing inside the arms.

### Local Variable Mutations

```beamtalk
// Simple counter
count := 0
[count < 10] whileTrue: [count := count + 1]
// count is now 10

// Multiple variables
sum := 0
product := 1
i := 1
[i <= 5] whileTrue: [
    sum := sum + i
    product := product * i
    i := i + 1
]
// sum = 15, product = 120, i = 6

// Collection iteration
numbers := #(1, 2, 3, 4, 5)
total := 0
numbers do: [:n | total := total + n]
// total = 15

// With index
result := 0
1 to: 10 do: [:n | result := result + n]
// result = 55 (sum of 1..10)
```

**The rule** ([ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md)): a block may assign a variable it captured only where the compiler lowers the block in place, that is, as the block literal written directly as the argument (or, for `value` and the loops, the receiver) of a control construct or a compiler-known collection message. A block that **escapes**, by being stored in a variable, returned, placed in a collection literal, or passed to any other method (a user-defined method, a class or actor, a stdlib method outside the known list), may read captured variables but not assign them. The compiler reports the assignment, names how the block escapes, and lists the messages that do thread assignments. The idiom is to have the block answer the new value and assign it where the block is called:

<!-- btskip: does not run as written: 't' is assigned in a block passed to 'twice:', which is not a construc -->
```beamtalk
// ❌ ERROR: `t` is assigned in a block passed to `twice:`, which is not a
//    construct the compiler threads it through
t := 0
Twice twice: [t := t + 1]

// ✅ The block answers the value; the caller assigns it
t := Twice twice: [t + 1]

// ✅ A construct the compiler threads
2 timesRepeat: [t := t + 1]
```

This departs from Pharo, where `Twice twice: [t := t + 1]` answers 2: it relies on a heap shared between a block and its home method, which the BEAM does not have (see `docs/beamtalk-principles.md` §4). Reads of captured variables, and `^` from any block, are unaffected. The same diagnostic is reported by `beamtalk build`, the REPL, the LSP and MCP.

**Your own collection classes.** The collection messages above (`do:`, `inject:into:`, `collect:`, `select:`, `detect:ifNone:`, `anySatisfy:`, …) thread a writing block literal for any receiver that implements `do:`, including your own class or actor: the compiler runs the block in place as a fold over the receiver's `do:`, whether that `do:` forwards to an inner `List` or walks by hand, and whether the other messages are the stdlib's or absent (ADR 0133, BT-3903). The exception is an actor's `self do:` (or `super do:`, or any of these messages) from inside its own method: that is a message to the actor's own method, so the block escapes and writing a captured local in it is a compile error (BT-3918). Every message but `do:` is checked first, at run time, against the receiver's class, and the write threads only when the class defines no collection message of its own: the sent message must resolve to the stdlib's own method, or to a provision of a stdlib trait such as `Enumerable` (judged by where the method comes from, not by the class that `uses:` it), **and** none of the collection messages above except `do:` may be a method outside the stdlib. The stdlib's `collect:`, `select:`, `count:`, `eachWithIndex:` and `do:separatedBy:` run through `self inject:into:` (and `reject:` through `select:`), so a class with its own `inject:into:` would have that override run by the plain send but skipped by the in-place fold. Any such override in the class or a package-local trait makes a writing send of any of these messages raise `stateful_block_dispatch` rather than silently running the fold over `do:` in its place; a receiver that does not respond to the message raises `does_not_understand`, as the plain send does (BT-3916). To thread a write through such a class, `uses: Enumerable` (the stdlib's provisions thread), define only `do:`, or compute the value without assigning from the block. A block passed to a message of your own (`orders sumOf: [:o | total := ...]`) is not covered; return the value from the block instead.

### Field Mutations

Mutations to actor state (`self.field`) work the same way:

```beamtalk
Actor subclass: Counter
  state: value = 0
  state: count = 0

  // Field mutation in control flow
  increment =>
    [self.value < 10] whileTrue: [
      self.value := self.value + 1
    ]
    self.value

  // Multiple fields
  incrementBoth =>
    [self.value < 10] whileTrue: [
      self.value := self.value + 1
      self.count := self.count + 1
    ]
```

### Mixed Mutations

Local variables and fields can be mutated together:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
processItems =>
    total := 0
    self.processed := 0
    
    self.items do: [:item |
        total := total + item
        self.processed := self.processed + 1
    ]
    
    ^total
```

### What Works and What Doesn't

**A `sort:` comparator may not assign a captured local** (BT-6034). `lists:sort/2` chooses the order and the number of comparisons, so a write made inside the comparator would depend on an unspecified call order, and the comparator must answer a plain boolean, so there is no channel to hand the write back. The compiler reports the assignment in every scope (actor, class, value type, script, REPL). Reads of captured variables are fine. Compute the value outside the sort, or fold with `inject:into:` or a loop:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// ❌ ERROR: `n` is assigned in a block used as the comparator of `sort:`
n := 0
items sort: [:a :b | n := n + 1. a < b]

// ✅ the number of elements is known without counting comparisons
n := items size
items sort: [:a :b | a < b]
```

**A block that assigns a captured local may not escape** ([ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md), which made ADR 0131 §6's error the permanent rule). A block literal that assigns a local of the enclosing method (a *Tier 2 block value*, ADR 0041) may only be written where the compiler lowers it in place: as the block of a control-flow message (`whileTrue:`, `do:`, `inject:into:`, the conditionals, `on:do:`/`ensure:` with both blocks written in place, `Result tryDo:`, `[...] value`, and the handlers of a `Dictionary`'s `at:ifAbsent:`, `at:ifPresent:` and `at:ifPresent:ifAbsent:` in a method body, a conditional or `on:do:` block, or a loop or fold body). A block that escapes is a compile error in every context (class, value-type and actor methods, and the REPL), reported at the assignment and naming the shape:

| Shape | Message |
|---|---|
| `f := [t := t + 1]` | `` `t` is assigned in a block stored in `f` `` |
| `^[t := t + 1]` | `` `t` is assigned in a block returned from `run` `` |
| `self forEach: [:o \| t := t + o]` | `` `t` is assigned in a block passed to `forEach:`, which is not a construct the compiler threads it through `` |
| `self do: [:x \| t := t + x]` (in an actor) | `` `t` is assigned in a block passed to `self do:`, which runs the actor's own `do:` method rather than the collection loop the compiler threads it through `` |
| `Erlang lists foreach: [:e \| t := t + e] with: xs` | `` `t` is assigned in a block passed to Erlang `lists` `foreach:with:`, which calls it as a plain fun `` |
| `#([t := t + 1])` | `` `t` is assigned in a block placed in a collection literal `` |
| `xs collect: [:x \| [t := t + x]]` | `` `t` is assigned in a block answered by the block of a collection operation `` |
| `b ensure: [t := 9]` (`b` a block value) | `` `t` is assigned in a block of an `ensure:` whose blocks are not all written in place, which the compiler runs as a closure and does not thread it through `` |

A message with two blocks (`ifTrue:ifFalse:`, `ifFalse:ifTrue:`, `ifNil:ifNotNil:`, `ifNotNil:ifNil:`, `do:separatedBy:`) needs only the block that assigns the local written in place. The other one may be any expression that answers a block: `c ifTrue: [t := 1] ifFalse: b` and `c ifTrue: [t := 1] ifFalse: (self handlerFor: x)` keep the write. The expression is evaluated once, after the receiver and before a block runs, as in any other send, and what is not a block, or takes another number of arguments, raises the usual error (BT-7062). A literal block that assigns a local and takes the wrong number of arguments (`c ifTrue: [:p | t := 1] ifFalse: b`) is a compile error, in a message with one block too (`c ifTrue: [:p | t := 1]`, `c and: [:p | t := 1. true]`; BT-7068).

An `on:do:` or `ensure:` threads a write only when its protected block and its handler or cleanup are both block literals: with a block value in either position (`b ensure: [t := 9]`, `[t := 9] ensure: c`) the compiler runs the literal block as a closure, so the write is the same error (BT-4430). Wrap the block value in a literal (`[b value] ensure: [t := 9]`); a `^` in such a block still returns from the method. This is the language rule, not a gap ([ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md), amendment BT-4430): `on:do:` and `ensure:` are in place only when both operands are block literals. An actor field write in such a block is fine (`b ensure: [self.n := 9]`): it writes the actor's live state. A stored block is an error however it is used later, a `value` send included; so is a self-send to a `sealed` method of an actor's own class, which ADR 0131 §6 (BT-3755) exempted and ADR 0133 retires, and so is a collection message (`do:`, `inject:into:`, ...) an actor sends to `self` or `super` inside its own method, which is a message to its own method rather than the inlined collection loop (BT-3918). A block literal that assigns a captured local and is passed as an Erlang FFI argument (`Erlang lists foreach: [:e \| t := t + e] with: xs`) is the same compile error (BT-3917): Erlang calls it as a plain fun and the write would be dropped. Return the value from the block and use the call's result instead (ADR 0041 §Erlang Interop Boundary); a block that only reads captured variables is fine. The same holds for value-type object state: a block that assigns `self.field` in a value-type method and escapes is the same compile error, reported at the assignment as `self.field` (BT-3922; a `Value` subclass reports `Cannot assign to slot` instead, since value types are immutable). An actor field write in an escaping block is legal: the block writes the live state at home (ADR 0137). Reading captured variables and `^` inside an escaping block are unaffected, and so are writes to the block's own parameters and locals.

**An actor block that reads a field may escape** (ADR 0137; this retires the BT-3952 restriction of ADR 0133's amendment). In an actor instance method a block reads the actor's fields as they are when it runs, not when it was made; see [Actor Blocks See Live State](#actor-blocks-see-live-state). The local-threading rows listed in `validators/local_threading/` remain until BT-3913 lowers them.

These lookup handlers are lowered inline, behind a runtime check that the receiver is a `Dictionary`: a handler that writes an outer local sent to anything else (an `Ets`, a value-type instance with its own `at:ifAbsent:`, a user class) raises `stateful_block_dispatch`, or `does_not_understand` if it has no such method, instead of dropping the write. A receiver statically known not to be a `Dictionary` (`self`/`super` outside one, or an inferred type that is a known other class such as `Ets`) keeps the compile error. In a closure that is not inlined (a stored block, a block passed to another method) the enclosing block escapes, and in the REPL the handler is still a compile error.

```text
error: `count` is assigned in a block passed to `new:`, which is not a construct the compiler threads it through
  = the block
  = a block that is stored, returned, or passed to a method the compiler does not lower in place
    may read captured variables but not assign them (ADR 0133). The messages that thread
    assignments, with the block written directly as the argument, are the control constructs
    (ifTrue:, ..., value:value:value:) and the collection messages (do:, ..., at:ifPresent:ifAbsent:)
  help: return the new value from the block and assign it where it is called:
        `count := ... new: [... count + 1]`
```

The note's list is generated from `crates/beamtalk-core/src/state_threading_selectors.rs`, the one list codegen reads.

<!-- btskip: does not run as written: 'count' is assigned in a block passed to 'ap:', which is not a constru -->
```beamtalk
// ❌ ERROR: `ap:` is not a construct the compiler threads the block through
count := 0
CvA ap: [count := count + 1]

// ✅ Return the value instead
count := CvA ap: [count + 1]

// ✅ Or use a control-flow message that threads locals
10 timesRepeat: [count := count + 1]
```

A block that escapes the method without being sent — returned via `^`, implicit last expression, stored in a field, or placed in a collection literal — is the same error. A method whose last statement is a local assignment answers the assigned value (class, value-type and actor methods alike), so a block stored there is returned too; it is reported as stored:

```text
error: `count` is assigned in a block returned from `makeCounter`
  help: once the block has left this scope, no later call of it can hand `count` back:
        keep the state in a field (`self.count := self.count + 1`) or return the new value
        from the block and assign it where the block is called
```

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// ❌ ERROR: escaping stateful block
makeCounter =>
    count := 0
    ^[count := count + 1]      // returned — compile error

// ❌ ERROR: stored in a field
storeBlock =>
    count := 0
    self.block := [count := count + 1]

// ❌ ERROR: placed in a collection literal
listOfBlocks =>
    count := 0
    #([count := count + 1])
```

**What works where** ([ADR 0131](ADR/0131-outer-local-rebinds-as-threaded-value-preludes.md)). A construct whose blocks write a local of the enclosing method (a *local-threading producer*) answers its value and keeps those writes. The writes are returned alongside the value and rebound in the enclosing frame, so the construct can sit wherever an expression can, not only as a statement. The constructs are the loops and collection messages in the table above (`do:`, `collect:`, `flatMap:`, `takeWhile:`, `dropWhile:`, `partition:`, `inject:into:`, `eachWithIndex:`, `do:separatedBy:`, `keysAndValuesDo:`, `doWithKey:`, `anySatisfy:`, `allSatisfy:`, `detect:`, `detect:ifNone:`), the conditionals (`ifTrue:`, `ifNil:`, `and:`/`or:`, ...), `on:do:`/`ensure:`, `Result tryDo:`, a block literal sent `value`, and `Dictionary at:ifAbsent:`, `at:ifPresent:` and `at:ifPresent:ifAbsent:`. The positions that work are:

- a statement, the right-hand side of an assignment, a `^` value, the value of a field write (`self.f := ...`) and the operands of a send or binary operator, in class methods, value-type methods and actor methods, and as an operand in the REPL
- a statement or value inside the arm of a conditional, the protected body or handler of `on:do:`/`ensure:`, or the body of a loop or fold, for the combinations listed below as accepted by the compiler

```beamtalk
// An operand-position construct: `+` sees the collect: result, and `t` keeps the writes
t := 0
n := (#(1, 2, 3) collect: [:x | t := t + x]) size + t
// n = 3 + 6 = 9, t = 6

// A sibling that reads the local before a later sibling rebinds it reads the old value
t := 0
r := t + ([t := t + 1. 1] on: Error do: [:e | 0])
// r = 0 + 1 = 1, t = 1
```

Specific forms:

- **Method-body operand positions**: `r := xs collect: [:x | count := count + x]`, `#[xs do: [...], t]`, `^xs do: [...]`
- **Nested loop and fold bodies**: `items do: [:x | result := xs collect: [:y | t := t + y]]`; a conditional whose arm writes an outer local, inside a loop or fold body
- **`do:`** answers `nil` and keeps its writes; **`eachWithIndex:`** and **`do:separatedBy:`** likewise answer `nil` and keep the writes of their blocks; a **`detect:ifNone:`** whose `ifNone:` handler writes an outer local keeps them
- **`keysAndValuesDo:` / `doWithKey:`** (on a `Dictionary`) answer `nil` and keep their writes. **`anySatisfy:` / `allSatisfy:`** answer their boolean and keep their writes, and stop at the first decisive element like the non-writing form: the block runs up to and including that element, so `n := n + 1` counts only the elements up to the match and the later elements are never visited (`#(1, nil) anySatisfy: [:x | n := n + 1. x > 0]` answers `true` after one visit). **`detect:` / `detect:ifNone:`** (class and value-type methods) answer the first match, or the `ifNone:` result, and keep the writes of the search block and of the handler; the search block stops at the first match the same way

In a value-type method, a `do:`, `collect:` or `inject:into:` that writes a field (`self.m := ...`) may sit inside the arm of a conditional (`c ifTrue: [xs do: [:e | self.m := self.m + e]]`): the arm is a frame whose fold hands its updated `self` to the statements after the conditional (BT-3844, BT-3854). In the block of any other list operation (`select:`, `flatMap:`, `eachWithIndex:`, `do:separatedBy:`, …) a field write is a compile error, whether or not the block also assigns a local (BT-7162).
- **Conditionals**: `c ifTrue: [t := t + 1] ifFalse: [0]` and the rest of the family, at method-root sites in all three method kinds and at operand sites in the REPL
- **Evaluated block literals**: `[t := t + 1] value`, and with arguments `[:y | t := y] value: 5` or `[:a :b | t := a + b] value: 2 value: 3`, wherever a conditional is a producer, in all three method kinds: the block is an arm that always runs. The arguments are evaluated first, in order, and the writes are visible to the operands and statements after the send: `{[:y | t := y] value: 5, t}` is `{5, 5}` ([BT-4263](https://linear.app/beamtalk/issue/BT-4263)). A block literal sent a `value` selector of another arity is applied and raises the usual wrong-number-of-arguments error
- **REPL arms**: in the REPL, the arms of a conditional, the blocks of an `on:do:`/`ensure:`, the block of a `Result tryDo:` and an evaluated block (`[...] value`, `[:k | ...] value: x`) are producer frames too: a loop, fold, conditional, exception construct or `[...] value`/`value:` send at a statement, an assignment's value or an operand of an arm statement keeps its writes (`[x ifTrue: [(xs inject: 0 into: [:a :e | t := t + e. a + e]) + 1]] on: Error do: [:e | 0]`); an evaluated block counts only when the send's arity matches the block's, and a mismatched `[t := t + 1] value: 1` in an arm raises the usual wrong-number-of-arguments error
- **`on:do:` and `ensure:`**: `[t := t + 1] ensure: [u := u + 1]` in any producer position; the protected body, handler and cleanup are arms of the producer
- **`Result tryDo:`**: `r := Result tryDo: [t := t + 1. 1 / 0]`, the Tier 2 twin of the one-argument `tryDo:`; the receiver must be the literal `Result` class reference. A `tryDo:` sent to any other receiver keeps its dynamic send, and a writing block passed to it is the "block writes outer local" error
- **`Dictionary at:ifAbsent:`, `at:ifPresent:`, `at:ifPresent:ifAbsent:`**: `d at: #k ifAbsent: [t := t + 1. 0]`, `d at: #k ifPresent: [:v | t := t + v. v]` and `d at: #k ifPresent: [:v | t := t + v. v] ifAbsent: [u := u + 1. 0]` in statement, assignment, operand, `^`, conditional-arm, `on:do:` body and handler positions, and in loop and fold bodies (`keys do: [:k | d at: k ifAbsent: [misses := misses + 1. 0]]`; in an actor method the value of an assignment or an operand directly in a fold body is still a compile error, as for a conditional). The handler is lowered inline behind a runtime check that the receiver is a `Dictionary`; any other receiver (an `Ets`, a user class) raises `stateful_block_dispatch`, or `does_not_understand` if it has no such method, instead of dropping the write, and a receiver statically known not to be a `Dictionary` is a compile error. A lookup in a closure that is not inlined or in the REPL is still a compile error. `at:ifAbsentPut:` and `removeKey:ifAbsent:` handlers are not producers (the §6 error): an immutable `Dictionary` does not define them, so write `at:ifAbsent:` and then `at:put:`

**The protected-region rule.** A local written inside the block of an `on:do:` or `Result tryDo:` that then raises is *discarded*: after the handler runs, the local has the value it had on entering the block. Writes made before entering the block are kept, and writes made by the handler itself (and by an `ensure:` cleanup) are kept. This holds in every method kind and in the REPL. An actor's fields follow the same rule: `self.x := ...` in a block of `on:do:` or `Result tryDo:` that then raises is undone, with a kept block (`Result tryDo: blk`) too, and whether or not the block also writes a local.

```beamtalk
t := 0
(Result tryDo: [t := t + 1. 1 / 0]) isError   // => true
t                                             // => 0  // the write inside the raising block is discarded
```

This is a deliberate departure from Pharo, where temporaries are shared cells and a write made before the raise survives. On BEAM the protected region's locals are a value that is returned only when the block completes. A block that does not raise keeps all its writes.

**`match:` arms.** A `match:` arm is an expression, not a block, but it is the same frame a conditional's block is ([BT-3947](https://linear.app/beamtalk/issue/BT-3947), closing [BT-3875](https://linear.app/beamtalk/issue/BT-3875)): a `match:` whose arm assigns an outer local (`x match: [#a -> (t := t + 1); _ -> 0]`) is a local-threading producer wherever a conditional would be (a statement, an assignment's value, an operand, a loop body, a conditional or `match:` arm), in class, value-type and actor methods and in the REPL, and the write comes back. It stays a compile error where it is not a producer: a write in a guard (`x when: [(t := 1) > 0] -> ...`), or a `match:` that is the subject of another `match:`; bind the value there (`t := x match: [#a -> t + 1; _ -> t]`).

**Position errors.** A construct that writes an outer local is accepted as a statement wherever it sits. At any other position it is accepted only where a producer lowers it — a method-root operand site, a frame site, or a REPL site — and is otherwise rejected rather than allowed to drop the write:

```text
error: `detect:ifNone:` writes outer local `t`, but as a statement inside a conditional arm in an actor method
       the write is not threaded back (BT-3913)
```

The rewrite is the same as for the §6 error: bind the construct's value to a local, or hoist it out of the nesting. What stays an error: a construct as a cascade part, a conditional's receiver, an interpolation or a `match:` subject (there is no statement boundary for the write to come back through); a statement inside a `whileTrue:`/`whileFalse:` condition block whose loop body is not a block literal; a `detect:ifNone:` with a stored search block; a `^` whose value is a loop or fold inside a plain closure in an actor method (`^xs do: [...]` inside a `detect:ifNone:` handler or sort block; class and value-type methods accept this shape); a value-bearing site in an actor fold body (the producer does not lower one, BT-3797); and a `match:` arm write where the `match:` is not a producer (a guard write, or a `match:` at no producer site). These are permanent restrictions, not gaps: the 733-shape oracle reports zero silent drops. A loop or fold that writes a local of its own conditional arm (`c ifTrue: [m := 0. s := xs inject: 0 into: [:a :e | m := m + e. a + e]. ...]`) is accepted as a statement or as the whole value of an assignment in that arm, when the conditional is at the method root of an actor or value-type method and is an `ifTrue:` / `ifFalse:` / `ifNil:` / `ifNotNil:` conditional in any of their keyword combinations (BT-4367). Limits of the lowering remain, none a designed restriction: in a class method the same shape is rejected (the class-method arm does not lower it, and compiles to wrong answers if let through); the loop at an operand or array-literal site of an arm is rejected (`r := 1 + (xs inject: ...)`, `#[(xs collect: ...)]`); the arms of `and:` / `or:` and the handlers of a dictionary lookup (`at:ifAbsent:`, `at:ifPresent:ifAbsent:`) are rejected; and a conditional nested in a loop or a fold keeps its own rules. A conditional (`ifTrue:` … `ifNil:ifNotNil:`, `and:`, `or:`), `on:do:`, `ensure:` or `match:` nested in such an arm that writes one of the arm's locals threads the write back as a statement, as an assignment's value or as the arm's value, in actor and value-type methods (BT-4460, which also lets a loop inside it write the arm's locals); in a class method it does as a statement or the arm's value. Hoist the writing loop to a statement and capture the pure fold value to get a rewrite that works everywhere.

**Assignments used as values.** A local assignment whose value is used by the expression around it, rather than standing as its own statement, rebinds the local like any other assignment ([BT-3910](https://linear.app/beamtalk/issue/BT-3910), ADR 0131 §1). That covers an operand (`x := (t := t + 1) + 1`), a collection-literal or interpolated element (`#[t, (t := 7), t]`), the value of another assignment or of `^` (`x := t := 7`, `^t := 7`), and a message receiver, including a conditional's or a cascade's (`(t := t + 1) > 0 ifTrue: [...]`), in methods, in loop and fold bodies and in the REPL alike. The value of the assignment is the assigned value, and a sibling that is read before it sees the old value:

```beamtalk
#[t, (t := 7), t]    // with t = 0: #[0, 7, 7]
```

A block literal among the siblings is made after all of them, with the locals as they are then. So a block sees what a later argument of the same message (or a later element of the same collection) assigns, although a block made in an earlier statement keeps the value from when it was made (BT-7162):

```beamtalk
y := 1. h := [:p :q | p value]. h value: [y] value: (y := -1)    // => -1
y := 1. b := [y]. y := -1. b value    // => 1
```

`^t := e` returns `e` after rebinding `t`. Nothing runs after the return that could read `t`, so the write is dead and `beamtalk lint` warns (`dead_returned_assignment`) and suggests `^e`.

**An `ensure:` cleanup cannot read a local its protected block wrote if the block can exit early.** When the protected block leaves by a `^` (`[^t := t + 1] ensure: [t printString]`, and equally `[t := t + 1. ^t] ensure: [t printString]`, a `^` in a block nested in it, or evaluating a block value that may hold one) or by an error raised after the write, the cleanup runs over the locals the protected block was entered with and would read the old `t`. A cleanup that reads a local the protected block writes is therefore a compile error whenever something after the write may exit that way: a `^`, any message send (an arithmetic operator included), a destructuring assignment or `match:`, or the next iteration of a loop or fold body. This is a deliberate restriction ([ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md), Consequences), not a gap to be closed: lowering it would need a new runtime mechanism. The check over-approximates: anything after the write that may raise counts, even inside an `on:do:` (in the protected block) that catches it, so `[[t := 9. 1 / 0] on: Error do: [:e | 0]] ensure: [log record: t]` is rejected although the cleanup would see 9. A write that is the last thing the protected block does is seen. Assign the local after the `ensure:` (or compute its value outside the protected block), keep the `^` out of the protected block, or do not read the local in the cleanup:

<!-- btskip: method-body code shown outside a method -->
```beamtalk
// ❌ ERROR: if `self work` raises, the cleanup would see the old `count`
[count := count + 1. self work] ensure: [log record: count]

// ✅ Assign outside the protected block
count := count + 1
[self work] ensure: [log record: count]

// ✅ The write is the last thing the protected block does
result := nil
[result := self work] ensure: [log record: result]
```

An actor's fields are not affected: an `ensure:` cleanup reads them live.

**A `^` in a stored closure answers what the closure captured.** A block that is not run where it is written (stored in a local, passed to a method, ...) captures the values of the locals it reads when it is created. A `^` in such a block that reads a local the method assigns after the block is created, or inside the body of a loop or fold that creates it, may answer the old value, so it is rejected conservatively as a compile error ([BT-4003](https://linear.app/beamtalk/issue/BT-4003)); at the REPL, so is one that reads any workspace binding (a later input may assign it). The rule treats every such block as escaping (as ADR 0133 does for a block passed to a user method), so it also rejects a block that is in fact run before the assignment and would answer right: `t := 0. self withFallback: [^t]. t := 5` is an error even if `withFallback:` runs the block at once. Pass the current value in as an argument (`[:v | ^v] value: t`) or write the block where it is run.

**A stored loop condition does not see the loop's writes.** For the same reason, `below := [x < 3]. below whileTrue: [x := x + 1]` never ends: `below` keeps the `x` it captured. Write the condition where it is run, `[x < 3] whileTrue: [x := x + 1]`. A stored or passed condition block fits a loop whose end does not depend on a local the body assigns, such as `[queue hasNext]` on an actor.

**A `^` at the REPL ends the input.** A REPL input is a method body: a `^` that runs in place, at the root of the input, in a conditional arm, in an evaluated or protected block (`value`, `on:do:`, `ensure:`), or in the body of a loop or collection operation (`#(1, 2) do: [:x | ^x]`, `[n < 3] whileTrue: [^10]`), ends the input with its value, as it ends a method ([BT-4288](https://linear.app/beamtalk/issue/BT-4288), [BT-4312](https://linear.app/beamtalk/issue/BT-4312)). The bindings written before the `^` keep their values, and the rest of the input does not run:

```beamtalk
w := 0
#(1, 2, 3) do: [:x | w := w + x. x == 2 ifTrue: [^w]]   // => 3
w                                                        // => 3
3 timesRepeat: [^8]. w := 99                             // => 8  // w is still 3
k := 1. ^7. k := 2                                       // => 7  // k is 1
true ifTrue: [^3]. 5                                     // => 3
```

An `ensure:` cleanup that such a `^` runs on its way out keeps its writes, as in a method: `w := 0`, then `[^5] ensure: [w := 9]` answers 5 and leaves `w` at 9. The same holds for an actor's fields: a field an `ensure:` cleanup writes while a method's `^` unwinds is kept.

Such a `^` inside the value of a top-level assignment (`r := true ifTrue: [^3]`, `r := #(1, 2) do: [:x | ^x]`) is a compile error: a method never assigns `r`, but the workspace would bind it to the input's value. Drop the `^` and assign the value (in a loop, answer it with `detect:ifNone:` or `inject:into:`), or leave the assignment out and let the `^` answer the input. The rule is deliberately conservative: it rejects such a `^` in every statement of the input, including a statement that is not the last of a multi-statement input (`r := true ifTrue: [^3]. r`), where the throw would already end the input before `r` is assigned and so give method semantics. It does not depend on where the statement sits in the input. A loop with a `^` in its body held in a block that is not run where it is written (`b := [#(1, 2) do: [:x | ^x]]`, or such a block passed to a method) is a compile error too: the block may run in a later input, after the one that created it has ended, so nothing could catch the `^`. A `^` in a stored closure outside any loop (`b := [:x | ^x]`) answers its value where it stands, as the closure's value.

### Actor Blocks See Live State

In an actor instance method (ADR 0137) a block that reads or writes `self.field`, or sends to `self`, sees and changes the actor's current state, wherever the block is made and wherever it runs: a loop body, an `on:do:` or `ensure:` body, a block with a `^`, a block stored in a field and run by a later message, or a block passed to one of the actor's own methods.

```beamtalk
Actor subclass: Counter
  state: n = 0
  state: onTick = nil

  twice: aBlock =>
    aBlock value
    aBlock value

  addTwice =>
    self twice: [self.n := self.n + 1]
    self.n                      // 2

  arm => self.onTick := [self.n := self.n + 10]
  tick =>
    self.onTick value
    self.n                      // 10, then 20
```

A block *at home* (running in the actor's own process, inside one of its messages) reads and writes the live fields. A block that has been carried *away* to another process (handed to another actor, or run by a task) reads the fields as they were when the block was created; a **write** from there raises `actor_state_unreachable`, and a send to `self` from there is an ordinary message to the actor. `on:do:` restores the actor's fields to their values on entry to the protected block when it handles an error; `ensure:` cleanups see every write the protected block made before it ended; a `^` stores its writes before it leaves. Blocks that **assign a captured local** are still governed by ADR 0133's rule above.

One older rejection remains: the local-threading rows listed at the end of the [Capturing Variables](#what-works-and-what-doesnt) discussion. In an actor method, a loop or collection operation whose block sends to `self` or writes a field works as an operand anywhere: inside the body of another one (`#(1, 2) do: [:x | x + (self.items inject: 0 into: [:b :y | b + self bump])]` sends `bump` four times and answers each sum, [BT-4287](https://linear.app/beamtalk/issue/BT-4287)), and as the receiver of a conditional (`((xs inject: 0 into: [...]) > 3) ifTrue: [...]`, `and:`, `or:`, `ifNil:`), a dictionary lookup's key, a cascade message's argument, or an argument of a `super` send, `error:`, `fieldAt:put:`, a block invocation (`[:z | z] value: ...`), a cast or a self-send that also takes a block literal ([BT-4310](https://linear.app/beamtalk/issue/BT-4310); these were compile errors before). Field writes in stored closures of value-type methods stay a compile error. Those messages say so when they fire.

### Why This Design?

| Property | ✅ Benefit |
|----------|-----------|
| **Universal** | Local variable mutations work in every control-flow block — no whitelist; a block with no way back is a compile error, not a lost write |
| **Smalltalk-like** | Natural iteration patterns work; a user-defined HOM takes a block that answers a value (ADR 0133) |
| **Safe** | In value-type methods, field mutations in stored closures are caught at compile time; in actors they see live state (ADR 0137) |
| **Good DX** | Clear errors with fix suggestions |
| **BEAM-idiomatic** | Compiles to tail recursion + state threading |
| **Performant** | Stdlib hot paths are zero overhead (Tier 1); user HOMs ~65ns (Tier 2) |

### Error Messages

In a value-type method, a field assignment inside a stored closure is a compile error that suggests moving the mutation into a method of its own:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
addToSum: item => self.sum := self.sum + item
```

The same assignment in an actor instance method compiles and writes the live field.

---

## Actor Message Passing

Beamtalk uses **sync-by-default** actor message passing (ADR 0043). The `.` message send operator uses `gen_server:call`, which blocks the caller until the actor processes the message and returns a value. This is the same natural synchronous feel as Smalltalk, while preserving full process isolation and fault tolerance.

### Default: Sync with Direct Return

```beamtalk
// Load the Counter actor
Workspace load: "examples/getting-started/src/counter.bt"

// Spawn an actor — returns a reference
c := Counter spawn

// Messages to actors return values directly
c increment             // => 1
c increment             // => 2
c getValue              // => 2
```

The method's return value is the reply. A sync method can instead **defer** its reply with `self deferReply` (OTP `{noreply, State}` + `gen_server:reply/2`) and answer the caller later; see [Deferred Replies](#deferred-replies-deferreply). An actor that must not wait for an answer asks with `(self ask: agent then: #answered:) run: prompt`; see [When the Answer Comes Later](#when-the-answer-comes-later).

### REPL and Compiled Code

Actor sends behave identically in REPL and compiled code — both return values directly:

```text
> c := Counter spawn
Actor(Counter, _)

> c increment
1

> c increment
2

> c getValue
2
```

### Explicit Async Cast (`!`)

For fire-and-forget scenarios, use the `!` (bang) operator, which uses `gen_server:cast` and returns immediately:

```beamtalk
// Fire-and-forget — does not block; the statement evaluates to nil
c increment!
```

The `!` is **postfix** — it terminates the send it follows; it is not an infix
operator. A cast (`receiver selector!`) is a statement, not an expression. It is
legal as a bare statement, including as the last statement of a method or block,
and it evaluates to `nil`: a method or block that ends in a cast answers `nil`,
the same as an empty block. A cast anywhere its value would be used (an
assignment right-hand side, an argument, parentheses, a cascade, a `^` return,
or the end of a pipeline) is a compile error: "Cast (!) has no return value and
cannot be used in an expression. Use . for a synchronous call."

Use `!` when you intentionally don't need the result and don't want to block.

An error raised by a method sent with `!` has no caller to go to, so it
crashes the actor, as in OTP (ADR 0134): `terminate:` runs with the error as
its reason, `onExit:` observers receive it, and a supervisor restarts the
actor according to its policy. If a failure is expected and should not stop
the actor, handle it inside the method with `on:do:`. A sync send (`.`) is
unaffected: its error is returned to the caller and the actor carries on.

A cast that the actor has **no method for** is different (ADR 0172). None of the
actor's code ran, and the mistake is the sender's. It is an error in the log, with
the class and the selector, and the actor carries on with its state:

```text
[error] Counter does not understand 'incremnt', sent with !. It had no effect
```

- The compiler checks a cast like the same send without `!`: a wrong name, a
  wrong number of arguments or a wrong type gets the same diagnostic. If it
  doesn't know the receiver's type, it says nothing.
- `worker perform: name!` is a cast of `name`.
- A class that has or inherits a `doesNotUnderstand:args:` gets the message there. An
  error raised in it crashes the actor.
- An unknown message sent *inside* the method crashes the actor, like any other
  error there. So does an unknown step of `continueWith:`.
- A `Pid` is not an actor reference. `aPid foo!` has no effect: it is a
  compile-time hint, and an error in the log.
- `beamtalk test` fails a test during which such a cast was logged. See
  [Messages that nobody understands](#messages-that-nobody-understands).

`self foo!` inside an actor's own method is a real cast to the actor's own
mailbox: `foo` runs after the current message finishes, and its field writes
are kept. It does not run inline, so the rest of the current method does not
see its effects.

A send to a local bound to `self` (`other := self. other setX: 7`) works
like a self-send on the live state (ADR 0137): it runs against the actor's
current fields and its writes are kept, whether `self` got there by
assignment, as an argument, via `yourself`, or out of a collection. It is an
ordinary send, not a statically resolved self-send, so it pays the dispatch
cost; prefer `self` directly where that matters.

### Deadlock Prevention

Because `.` sends block the caller (gen_server:call), two actors calling each other would deadlock. A cycle of synchronous calls (A calls B, B calls A) is detected immediately through the call stack and raises `#deadlock_detected`. A call that is simply not answered raises `#timeout` after the default **5000ms**:

<!-- btskip: method-body code shown outside a method -->
```beamtalk
// DeadlockA calls DeadlockB, which calls DeadlockA — detected at once, no 5s wait
self should: [a callPeer] raise: #deadlock_detected
```

Design actor interactions to avoid circular synchronous calls. Use `!` (cast) when an actor needs to notify another without expecting a response.

### Custom Timeouts

The default `.` send timeout is 5000ms. For actors that may take longer (database queries, HTTP calls), use `withTimeout:` to create a timeout proxy:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Wrap an actor with a custom timeout (milliseconds)
slowDb := db withTimeout: 30000
slowDb query: sql              // forwarded with 30s timeout
slowDb stop                    // stop the proxy when done

// Infinite timeout (use with care — blocks indefinitely)
infDb := db withTimeout: #infinity
infDb query: sql
infDb stop
```

`withTimeout:` returns a `TimeoutProxy` — a lightweight actor that forwards ordinary messages to the target via `doesNotUnderstand:args:` using the specified timeout. Lifecycle messages such as `stop` apply to the proxy itself, not the target. This is pure message passing with no special syntax or reserved keywords.

**Lifecycle:** The proxy is a separate actor process. Capture the reference and call `stop` when finished to avoid leaking processes.

### Static Typing of Actor Protocols (ADR 0104)

An `Actor subclass:`'s public method set *is* its message protocol — the checker types actor sends exactly as ordinary method sends, with no parallel channel type and no new syntax. Four typing rules apply (all advisory per [ADR 0100](ADR/0100-open-world-diagnostic-policy.md), and static-only — no runtime, codegen, or wire change):

1. **A sync send types as the method's return.** `c increment` on a `Counter` whose `increment` declares (or infers) `-> Integer` types as `Integer`, and forwards its declared/inferred return to callers:

   ```beamtalk
   c := Counter spawn
   c increment          // :: Integer — the method's declared/inferred return
   ```

2. **A bare cast (`!`) types as `Nil`.** It is checked like the same send without `!`. The fire-and-forget `gen_server:cast` has no synchronous reply, so a cast *statement* evaluates to `Nil` regardless of the target method's return type. (Using a cast's value in an assignment, return, or argument is already a compile error — see **Explicit Async Cast** above). One consequence: a method declaring a non-`Nil` return whose body *ends* in a bare cast now warns "body returns Nil" — usually a genuine bug where a mutator returns nothing:

   <!-- btskip: method or declaration shown without its enclosing class -->
   ```beamtalk
   c increment!         // :: Nil — no reply is awaited

   // ⚠️ Method 'bump' declares return type Integer, but body returns Nil
   bump -> Integer => c increment!
   ```

3. **`spawnWith:` keys are checked against `state:` slots.** The keys of a literal init-state map are validated against the actor's declared `state:` slots; an unknown key is a Warning (a provably-failing construction, not merely an unresolved selector) with a typo suggestion naming the nearest slot. When a slot is typed, the literal value's type is checked against it too:

   <!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
   ```beamtalk
   Counter spawnWith: #{#count => 0}     // :: Counter — key `count` is a declared slot
   Counter spawnWith: #{#cuont => 0}     // ⚠️ unknown state key `cuont` — did you mean `count`?
   ```

   Only a *literal* map is inspected; a `spawnWith:` argument flowing in through a variable is not key-checked. The rule fires only for `Actor subclass:` receivers.

   **Supplying a `late` slot by key counts as assigned.** `spawn`'s `init/1` merges the declared defaults with the caller's map, caller winning, so `CodexClient spawnWith: #{#proc => aFakeSubprocess}` puts `proc` in the state map even though it is declared `late` — this is legitimate dependency injection (substituting a value for a slot normally acquired by a lifecycle call), not a violation of `late`'s "absent until assigned" contract, and it also satisfies the [Definite Assignment](#definite-assignment-adr-0124) construction-site check the same way supplying any other unassigned slot does. See [`late` Slots](#late-slots-adr-0124) above.

4. **`withTimeout:` is transparent; cross-process DNU grades like a local send.** `withTimeout:` returns a value typed as the *wrapped* actor (not the opaque `TimeoutProxy`), so forwarded calls resolve the wrapped class's real return types. A timeout raises rather than returning, so method return types are unchanged. An unknown selector on a statically-known actor gets the same knowledge-graded [ADR 0100](ADR/0100-open-world-diagnostic-policy.md) diagnostic as a local send — the process boundary is invisible to the checker:

   <!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
   ```beamtalk
   (db withTimeout: 30000) query: sql    // resolves query:'s real return, not Dynamic

   logger := Logger spawn
   logger logg: "hi"                     // ⚠️ Logger does not understand 'logg:' — did you mean 'log:'?
   ```

See [ADR 0104](ADR/0104-typed-actor-protocols.md) for the full rationale, prior art, and the metaclass-aware constructor inference (ADR 0083) that types `spawn` / `spawnWith:`.

### BEAM Mapping

| Beamtalk | BEAM |
|----------|------|
| `.` send (sync) | `gen_server:call` — blocks until reply |
| `!` send (async cast) | `gen_server:cast` — returns immediately |
| Timeout | `gen_server:call` default 5000ms timeout |
| `withTimeout:` | Proxy wrapping `gen_server:call/3` with custom timeout |

### Caller-Process Class Method Dispatch

A class method runs in the caller's process ([Class-Side Methods](#class-side-methods-adr-0048)), so a long-running class method (batch processing, report generation) does not block other messages to the class, and no special send is needed. `perform:withArguments:` follows the same rule:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
MyClass computeReport                              // runs in the caller
MyClass perform: #add:to: withArguments: #(3, 7)   // so does this
```

`performLocally:withArguments:` is removed (ADR 0153); use `perform:withArguments:`.

### PersistentTerm: build-once computed constants (ADR 0153)

`PersistentTerm` is a sealed, class-side facade over Erlang's `persistent_term`, beside `ProcessDictionary`. It holds a value that is expensive to build and read many times, such as a lookup table. There is no `at:put:`.

```beamtalk
Object subclass: HpackHuffman
  class tables -> Tuple =>
    PersistentTerm at: #hpack_huffman_tables ifAbsentPut: [self buildTables]
```

| Method | Answers |
|---|---|
| `PersistentTerm at: key ifAbsentPut: block` | The stored value. On a miss it runs `block`, stores the result and answers it |
| `PersistentTerm at: key ifAbsent: block` | The stored value, or the block's value. Stores nothing |
| `PersistentTerm includesKey: key` | Whether a value is stored (a stored `nil` counts) |
| `PersistentTerm erase: key` | `true` if a value was removed. **Forces a global GC** |

Rules:

- **Build-once only.** Reads copy nothing; `erase:` makes the VM scan every process heap. Use an Actor or `Ets` for anything that changes.
- **One build per key; the first value wins (BT-5191).** A miss takes a node-local lock for its key, reads again, and only then runs the block and stores. A process that misses while another is building waits and answers the stored value without running its own block, so every caller answers the one stored value and nothing is replaced. Hits take no lock. A block that hangs holds up every other caller of that key for up to 60 s, after which each waiter raises a `runtime_error` (if the builder dies, the next waiter builds); a block that asks for its own key, directly or through another process that waits on it, raises a `runtime_error`. A raising block stores nothing and is run again on the next call.
- **Do not store a pid, port, actor, class, `Ets` handle or block.** On a miss, a value that is itself a pid, an actor or a class raises a `type_error` naming the key; store a registered name and look the process up. A process identity nested inside a larger value is not detected.
- **Keys are node-global; namespacing is by convention only.** Two packages that use the same key share one value: whichever builds first wins and the other silently gets it. Prefix every key with your package name (`#mypkg_tables`). The helper stores under `{beamtalk_persistent_term, Key}`, so a key cannot collide with the runtime's own `persistent_term` keys.
- **Nothing is cleared on reload.** A value stays until `erase:` or the node stops. When its shape changes, change the key (`#mypkg_tables_v2`); in the REPL, `PersistentTerm erase:` rebuilds it on the next read. This is a deliberate exception to principles §4: after the builder method is edited at the REPL the stored value is stale, while `beamtalk run` builds it fresh.
- **Tests.** The store is node-global: a test class that uses fixed keys overrides `class serial -> Boolean => true`, or uses keys unique to the test.

### Passing Blocks Through Class Methods

*See also:* `class-method-process-resource` flags process-tied resources created in a class method that runs in the caller (see [Class-Side Methods](#class-side-methods-adr-0048)).

**Class methods run in the caller, and so do their blocks ([ADR 0142](ADR/0142-class-process-owns-only-class-state.md), [ADR 0153](ADR/0153-remove-class-variables.md)).** A class has no state and no process of its own, so a class method, a constructor included, runs in the caller's process, however it is reached: statically, through a variable, `perform:`, `Beamtalk classNamed:`, or a class passed as an argument. A block passed into it runs where it was written (inside an actor, that is at home in the [ADR 0137](ADR/0137-actor-closures-see-live-state.md) sense), `self()` and the process dictionary are the caller's, links, monitors, timers and FFI resources it creates belong to the caller, there is no `class_send` timeout, an `exit` inside the method exits the caller, and messaging the same class from inside does not raise `dispatch_error`. Calls are not serialised: two callers run the method at once. `self` is still the class object (the real class reference, even for an inherited method), so `self new`, `self new:`, `self spawn`, `self spawnWith:`, `self class` and class-side self-sends behave as in any other class method (BT-4029). This matters most when building a `Collection` subclass: implementing `do:` by delegating to a class-side helper works, and so does a helper that reaches back into its own class.

```beamtalk
Object subclass: Driver
  class run: aBlock over: aList -> Nil =>
    aList do: [:x | aBlock value: x]    // aBlock runs in the caller
    nil

Collection subclass: Batch
  field: items :: List = #()
  class withAll: list :: List -> Batch => self new: #{#items => list}
  size -> Integer => self.items size

  do: block :: Block -> Nil =>
    Driver run: block over: self.items
    nil

  printString -> String => "Batch"
```

Sends to a class from its own methods:

- **Re-entrant class sends.** A block can message the class whose method it was passed to, and a class method, a constructor included, can message its own class: no process waits for itself. A class method or a constructor can also remove its own class. The class is gone then, but unless the removal is the last thing that the method does, `removeFromSystem` raises a `runtime_error`: code that still runs can't be unloaded. In a constructor of a development build it always raises, because the development check runs after the body.
- **Naming a class sends to that class.** `Base foo` inside a class method that a subclass `C` inherits runs `Base`'s `foo` with `self` bound to `Base`, not to `C` ([BT-4317](https://linear.app/beamtalk/issue/BT-4317)).

Non-local return (`^`) from such a block unwinds the enclosing method, as anywhere else.

For state shared between callers, use an Actor, `AtomicCounter`, `Ets` or `PersistentTerm`; see [A class has no state](#a-class-has-no-state-adr-0153).

**Hot-patching and direct calls.** A literal send of a class method the class defines or inherits compiles to a *guarded* direct call. While nothing that the call relies on has changed since the node started, a class module calls the method after one check of the class's guard ([ADR 0166](ADR/0166-type-guided-guarded-sends.md), decision 6b). After such a change (until the node restarts), and always in code typed at the prompt or in a script, it reads one `persistent_term` key for that call target, holding the class reference the method receives, which the runtime installs only while the class's direct-call flag holds (`beamtalk_class_shadow_flags:direct_call_ok/2`, which a runtime class-method fun on the class turns off: the fun, not the compiled method, answers), a dynamic send would run that same compiled method in the caller and the method is still exported; otherwise it falls back to the ordinary class send, which answers what a dynamic send answers. For an inherited method the call goes to the class that defines it, with the class you named as `self`; when that class, or one between the two, comes to define the selector, the send runs that method instead. A few methods inherited from `Actor`, `Supervisor`, `DynamicSupervisor` and `TestCase` are answered by the runtime, so sends of methods inherited from those four stay ordinary class sends. Reloading a class, re-parenting it, `removeSelector:`, a runtime class-method fun or the removal of the class all erase the flag and those keys, so code compiled earlier follows the change without being recompiled. A reload erases them while the old code is still current, so a static send of a method the reload dropped answers what a dynamic send answers, never `undef`. The key also names the class, so after `renameTo:` (or when a removed class's module name is reused) a call site that still names the old class does not reach the new one. A descendant's flag is erased just after an ancestor's change is written, so for a moment a descendant's static send can still run in the caller: the same window a reload has for its own new code.

The `new`/`new:` direct-construction verdicts of `Value` classes are baked into each compiled module, and the runtime checks them against the class's ancestors. If a class gains a class-side `new` or `new:`, also at run time through `ClassBuilder classMethods:`, its subclasses use it from the next send, without being recompiled.

**Errors.**

| Error kind | Raised when |
|---|---|
| `abi_mismatch` | The loader refuses a compiled class module built for a different runtime ABI (every module compiled before ADR 0153 included): recompile. See below. |
| `restart_required` | The loader refuses a new version of a stdlib class that changes a method which compiled code runs in place of a send. See below. |

**Class-module ABI.** Every compiled class module records the runtime ABI it was built for as `module_abi` (currently `10`) in `__beamtalk_meta/0`. The loader (class registration, hot reload, and the release upgrade preflight) refuses a module whose `module_abi` is missing or differs from the running runtime's, with a structured `abi_mismatch` error that names the module and says to recompile. Every module compiled before ADR 0153 declares no `module_abi` (it declared `class_var_abi` instead) and is refused this way, not with an `undef` from a deleted runtime module. This gate is the backstop behind the build stamp: a normal build is invalidated when `BEAMTALK_VERSION` changes, so a stale BEAM rarely reaches it. Hot upgrades across a release that changed the ABI are not supported: recompile every package (`beamtalk clean --all`, then `beamtalk build`) and restart the node. A refused load leaves the class's current code and its actors as they are, and a send to a class that never loaded names the refusal. The loader checks a module when it is loaded, not the ones that already run.

**Stdlib methods that need a restart.** A running node loads a new version of any class of yours, and of the stdlib with one exception. The compiler runs some stdlib methods in place, without a send: the loops of `Integer`, `List` and `Dictionary`, folds whose block assigns a captured variable (`count:`, `inject:into:` and the like, on any collection), arithmetic, comparisons, `++`, conditionals such as `ifTrue:` and `ifNil:`, the messages of a `Block`, and reads of a receiver declared a `List` (`first`, `rest`, `isEmpty`, `size`) or a `Tuple` (`at:`, `size`). A new `List>>do:` would answer some call sites and not others, so a stdlib module that changes the source of such a method is refused with a structured `restart_required` error that names the method. The running version stays in place. To use the new one, restart the node or the workspace from the new build. A change to comment lines only, or to any other method, loads. The list is derived from the compiler and is in `runtime/apps/beamtalk_runtime/include/beamtalk_inlined_methods.hrl` ([BT-7071](https://linear.app/beamtalk/issue/BT-7071)).

### Actor-to-Actor Coordination

Because `.` sends are synchronous, when an actor method calls another actor internally, the caller **waits** for the nested call to complete before continuing. The sync barrier pattern (explicit round-trip queries) is generally no longer needed:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// With sync-by-default: bus notify: calls receive: on each subscriber
// synchronously. When notify: returns, all subscribers have processed it.
bus notify: "hello".
col eventCount          // => 1 (already processed)
```

The sync barrier pattern is only needed when using `!` (cast) sends internally:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// If bus uses `!` internally to forward to subscriber:
bus notify: "hello".    // bus sends subscriber ! receive: "hello" internally
col events.             // barrier: ensures col processed the cast message
col eventCount          // => 1 (now correctly reflects the event)
```

---

## Server — OTP Interop (ADR 0065)

`Server` is an **abstract** subclass of `Actor` for BEAM-level OTP interop. The class hierarchy expresses the abstraction boundary:

```text
Object
  └── Actor           # Beamtalk objects — messages, state, Timer
        └── Server    # BEAM processes — handleInfo:, raw OTP interop (abstract)
```

- **`Actor`** — Beamtalk-level: message-passing, state, Timer API, lifecycle (`initialize`, `terminate:`). Most users, most of the time.
- **`Server`** — BEAM-level: raw message handling (`handleInfo:`) and linked-exit handling (`onLinkedExit:reason:`).

### Defining a Server

Use `Server subclass:` when you need to receive raw Erlang messages (from ports, sockets and libraries, or about a process that is no actor). For a message later, or about the end of another actor, a plain `Actor` is enough: see [Messages to Itself, Later](#messages-to-itself-later) and [When Another Actor Ends](#when-another-actor-ends). All existing Actor methods continue to work — Server inherits everything from Actor.

```beamtalk
Server subclass: PeriodicWorker
  state: count = 0

  initialize =>
    Timer send: #tick to: self after: 1000

  handleInfo: msg =>
    msg match: [
      #tick -> self tick;
      _ -> nil
    ]

  tick =>
    self.count := self.count + 1
    Timer send: #tick to: self after: 1000

  getValue => self.count
```

`Timer send:to:after:` delivers the message to the server's mailbox exactly as `erlang:send/2` would, so it arrives in `handleInfo:` (see § Message Timers).

A `match:` arm body is an expression, so an arm that needs more than one statement calls a method (`#tick -> self tick`). Do not write `#tick -> [ ... ]`: that arm answers the block itself without running it (a block that writes a field or sends to `self` fails to compile; see § Match Expression).

### handleInfo: Semantics

- Defined on `Server` with a **default no-op** implementation — messages are ignored unless you override it.
- **Error handling:** an error raised in `handleInfo:` crashes the server, as in OTP (ADR 0134): `terminate:` runs with the error as its reason, `onExit:` observers receive it, a crash report is logged, and a supervisor applies its restart policy. A method sent with `!` and a `continueWith:` step behave the same way (see § Explicit Async Cast and § Continuations); a sync call is the only send whose error goes back to a caller. Unmatched messages are still harmless: the default `handleInfo:` ignores everything, and a `match:` over the message should end with a `_ -> nil` arm so an unexpected message does not raise `#pattern_mismatch`.
- Sending `handleInfo:` to a plain `Actor` raises `doesNotUnderstand` — only Server subclasses have this method.
- **Sending a raw message:** `aServer pid send: msg` (`Pid>>send:`, `erlang:send/2`) puts `msg` in the server's mailbox, where `handleInfo:` receives it. It is not a method call: it is asynchronous, answers `nil`, and sending to a dead pid is a silent no-op. Use `Reference new` (`erlang:make_ref/0`) for a unique tag to correlate replies or timers, and `self processLabel: term` (`proc_lib:set_label/1`) to name an actor's process in observer and crash reports; `self processLabel` reads it back (`nil` when unset).
- **Reading the backlog:** `aServer pid mailboxSize` answers how many messages wait for the server, or `nil` once it has ended. It is a snapshot, taken without the server's help, so a busy server answers too. The node of a pid on another node is asked, and `node_down` or `timeout` raised if it cannot answer, as for `isAlive`.
- **Lint `handleinfo-no-catch-all`** (ADR 0134): a `handleInfo:` whose body is a `match:` with no catch-all arm warns at compile time, because `match:` with no matching arm raises `#pattern_mismatch` on every message no arm names, and that error crashes the server. Add `_ -> nil` as the last arm to ignore unexpected messages. A tuple-pattern arm (`{tag, payload}`) is not a catch-all. Configure it under `[diagnostics]` as `handleinfo-no-catch-all`; it has no dedicated `@expect` category.

  <!-- btskip: method or declaration shown without its enclosing class -->
  ```beamtalk
  handleInfo: msg =>
    msg match: [
      {#tick, n} -> self.count := self.count + n;
      _ -> nil
    ]
  ```

### onLinkedExit:reason: Semantics

By default a `Server` that traps exits (see `Actor>>terminate:`) treats a linked process's `EXIT` like an untrapped link would: a non-`#normal` reason stops the server with that reason, and `#normal` is ignored. A server that links worker processes on purpose (for example `Erlang erlang spawn_link:`) can handle their exits itself by overriding `onLinkedExit: source reason: reason`:

- Defined on `Server` with a **default no-op**. Overriding it (in the class or any ancestor other than `Server`) is the opt-in; there is no class-side flag.
- **All** non-parent `EXIT`s — normal (`reason` is `#normal`) and abnormal — go to the hook, and only to the hook: they are never also delivered to `handleInfo:`. `EXIT` from the server's parent (supervisor/spawner) stays with the `gen_server` loop: `terminate:` runs and the server stops.
- Overriding the hook makes the server trap exits; no `terminate:` override is needed.
- **Error handling** is the same as `handleInfo:` (ADR 0134): a raise crashes the server. `continueWith:` and `stopWith:` work from the hook.
- **`source` is a `Pid | Port`**: a trapping server also receives `EXIT` from linked ports (`open_port`, `gen_tcp`/`ssl` sockets), so annotate the parameter `Pid | Port`.
- **Hot reload**: whether a server traps exits is decided when it starts, so adding the override, in the class or in one above it, applies to servers started after the change (same as `terminate:`). A server that traps exits already, for a `terminate:`, uses the new hook at once. Once the override is removed, exits are handled as in a server without one.
- **Server-only.** Plain ``Actor`s` keep the default behaviour and never receive the hook.

  <!-- btskip: sketch with `...` placeholders instead of method bodies -->
  ```beamtalk
  Server subclass: StreamHost
    state: resets = 0
    onLinkedExit: _source :: Pid | Port reason: reason :: Object =>
      reason == #normal ifFalse: [self.resets := self.resets + 1]
  ```

### Migration: Actor to Server

Promoting an Actor to a Server is a one-word change. All existing methods continue to work:

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// Before
Actor subclass: MyThing
  // ...

// After — all existing methods still work, handleInfo: now available
Server subclass: MyThing
  handleInfo: msg => ...
```

### Messages to Itself, Later

An actor sends itself a message after a delay with `(self after: ms) message` (ADR 0172). It arrives at the method, as any message does, so a plain `Actor` is enough: no `Server`, no `handleInfo:`, no block.

```beamtalk
Actor subclass: Watch
  state: looks = 0
  state: next :: Timer | Nil = nil

  look =>
    self.looks := self.looks + 1
    self.next := (self after: 500) look      // answers a Timer

  pause => self.next cancel

  note: text at: place => Transcript showCr: "{text} at {place}"

  later => (self after: (Duration seconds: 5)) note: "tea" at: 4
```

- The message is checked as a send to `self`: a wrong name, number or type of arguments shows as for `self look`. Completion, "senders of" and rename find it.
- The delay (Integer milliseconds or a `Duration`) and the arguments are evaluated now; only the message is later.
- The method runs as for a cast (`!`): its answer is dropped, `self deferReply` isn't possible, and an error in it crashes the actor.
- `cancel` is final. It answers `true` if the message had not reached the method yet, even when it was in the mailbox already, and `false` after that. Only the actor itself can use `cancel` and `isActive` of such a timer; another process gets an `unsupported_operation` error.
- It holds a selector and no code. After any number of hot reloads, and after a state migration, it arrives at the newest method. If a reload removed the method, the message is logged as one that the actor doesn't know, and the actor carries on.
- It carries neither the trace context nor the session author of the message that set it.
- An actor that ends takes its messages to come along.
- `SupervisionNode>>status` lists the selectors an actor waits for, as `#waitsFor`.
- For a selector in `secretSelectors`, the arguments are redacted in crash reports. `sys:get_status/1` and `process_info/2` show the process dictionary as it is, so pass a key and not a secret.

The two sends are compiled as one, so there is nothing that `self after: ms` alone could answer:

| Written | What happens |
|---|---|
| `self after: 500` alone, in a variable, as an argument, or with a cascade | compile error |
| `(self after: 500) look!` | compile error, with a fix that removes the `!` |
| `(self after: 500) pid`, or `kill`, `monitor`, `isAlive`, `class`, `respondsTo:`, … | compile error: these are no messages to the actor. Neither are `continueWith:` and `deferReply`. `stop` is allowed |
| `(self after: 500) perform: name` | the name is checked when the timer is set, by the same rules |
| `self after: 500 \|> look` | the same as `(self after: 500) look` |
| `(worker after: 500) look` | raises: only for `self` |

It is for the literal `self` in an instance method of an `Actor` subclass, or a block in one. On the class side, in a script and in the REPL there is no actor to send it to: use `Timer after:do:`.

### When Another Actor Ends

An actor is told that another one has ended with `self watch: job then: #ended:reason:` (ADR 0172). The message arrives at the method that you name, so a plain `Actor` is enough: no `Server`, no `handleInfo:`, no `#DOWN` tuple.

```beamtalk
Actor subclass: Crew
  state: jobs = #()

  start: job =>
    self.jobs := self.jobs add: job
    self watch: job then: #ended:reason:      // answers a Reference

  ended: job reason: reason =>
    self.jobs := self.jobs reject: [:each | each =:= job]
    reason kind =:= #crashed ifTrue: [Transcript showCr: "{job} crashed: {reason error message}"]

  jobs => self.jobs
```

The method gets the actor, the same reference that you gave to `watch:`, and an `ExitReason`:

| `reason kind` | The actor |
|---|---|
| `#normal` | stopped by itself or by `stop` |
| `#shutdown` | was stopped by its supervisor, or with `stopWith: #shutdown` or `stopWith: {#shutdown, why}` |
| `#crashed` | ended with an error, or with any other reason. `reason error` is the exception |
| `#killed` | was stopped by `kill`, or because it didn't end in time |
| `#gone` | had ended before the watch started. Nobody knows why any more |
| `#disconnected` | is on another node, and the connection to it is lost. It may still run |

`reason error` is `nil` unless the actor crashed. `reason raw` is the reason as Erlang gave it.

- The compiler checks the method that `then:` names: that the actor has it, that it takes two arguments, and their types. Completion, "senders of", go to definition, hover and rename know the name. A computed selector is checked for its form when the watch starts.
- The message always comes, once per watch: also for an actor that has ended already (`#gone`). An actor watched twice gives two messages.
- What the other actor sent before its end comes first.
- The method runs as for a cast (`!`): its answer is dropped, `self deferReply` isn't possible, and an error in it crashes the actor.
- `aReference demonitor` ends the watch, and is final: the message doesn't come, even when it was in the mailbox already. Only the actor itself can do it.
- The watch holds a selector and no code. It goes on through any number of hot reloads and a state migration, and the message arrives at the newest method. If a reload removed the method, the message is logged as one that the actor doesn't know, and the actor carries on.
- It is about the process, not the name. When a supervisor restarts the actor, watch the new one.
- `SupervisionNode>>status` lists the selectors an actor waits for, as `#waitsFor`.
- For a selector in `secretSelectors`, the reason is redacted in crash reports.
- An actor can't watch itself: clean up in `terminate:`.

It is for `self` in an instance method of an `Actor` subclass. Sent to another actor (`worker watch: job then: …`), or from a process that isn't the actor, it raises `unsupported_operation`. Outside an actor use `job onExit: [:reason | …]`.

To hear of it **and** end together, link the actors instead (`spawnLinked`). A `Server` that watches many processes that aren't actors keeps using `monitor` and `handleInfo:`.

### When the Answer Comes Later

An ordinary send keeps the sender inside its method until the answer comes. When that takes minutes, the sender serves nobody else meanwhile, and it is killed if its class is reloaded twice. `(self ask: agent then: #answered:) run: prompt` (ADR 0172) sends the same message and goes on at once. The answer arrives at the method that you name, as a `Result`:

```beamtalk
Actor subclass: Reviewer
  state: call = nil
  state: limit = nil
  state: outcome = "none"

  review: prompt with: agent =>
    self stopWaiting
    self.call := (self ask: agent then: #answered:) run: prompt
    self.limit := (self after: 600000) tooSlow

  answered: answer =>
    self stopWaiting
    answer
      ifOk: [:text | self.outcome := "done: {text}"]
      ifError: [:e | self.outcome := "failed: {e message}"]

  tooSlow =>
    self.outcome := "gave up: {self.call timeoutError hint}"
    self stopWaiting

  stopWaiting =>
    self.call ifNotNil: [:open | open cancel]
    self.limit ifNotNil: [:timer | timer cancel]

  outcome => self.outcome
```

- **The message** is written as an ordinary send and checked as one to the actor that you ask: its name, its arguments and their types. Completion, hover, "senders of" and rename know it too. Any actor can be asked: compiled or `native:`, one with a name, or one on another node.
- **The answer** is a `Result(T, Exception)`, where `T` is what the asked method answers. The compiler checks the method that `then:` names against it.
- **A failure is an answer.** `Result error:` holds the exception that the ordinary send would have raised: the actor's own error, `does_not_understand`, `actor_dead`, `no_such_process` or `node_down`, also when the actor had ended before.
- **More arguments** for the method that gets the answer: `(self ask: agent then: #answered:for: withArguments: #(ticket)) run: prompt`. They come after the answer, and never leave this actor.
- **No limit of its own.** If the actor lives on and never answers, nothing comes. Set a limit with `self after:`, as above, and cancel it when the answer is here: it would else end the next question. For the same reason `perform:withArguments:timeout:` can't ask: it is an error.
- **It answers a `PendingCall`.** Its `cancel` stops waiting, and is final: the answer doesn't come, even when it was in the mailbox already. The other actor isn't told and may still do the work. `timeoutError` is the error that an ordinary send would raise now, and its `hint` says so if a failed migration has suspended the actor. Only the actor that asked can `cancel`.
- The method runs as for a cast (`!`): it waits its turn, its answer is dropped, `self deferReply` isn't possible, and an error in it crashes the actor.
- The question goes on through any number of hot reloads and a state migration, and the answer arrives at the newest method. If a reload removed the method, the answer is logged as a message that the actor doesn't know, and the actor carries on. Pass data, not blocks: a block is code of the class that wrote it.
- The other actor can call back meanwhile, since this one isn't waiting inside a method.
- The answer is hidden in every actor's crash log, with nothing to declare. The further arguments are for a selector in `secretSelectors`.
- What an actor doesn't answer by a message, such as `stop` or `pid`, can't be asked for, and an actor can't ask itself. A mistake in the call raises at once: `unsupported_operation`, or `type_error` for something that is no actor.

It is for `self` in an instance method of an `Actor` subclass. The two sends are compiled as one, so `self ask: agent then: #answered:` alone is a compile error, as are a cascade on it and a `!`.

### Timer Lifecycle

Timer processes (`Timer every:do:` and `Timer after:do:`) are **linked to the calling process** via `spawn_link`. This means:

- When the actor dies, linked Timer processes die automatically — no orphaned ticks
- `cancel` still works for explicit lifecycle control
- An error in a Timer block does not end the Timer. It is logged as a warning with its stack trace; a block that fails at every tick is logged the 1st, 2nd, 4th, 8th time and so on, with the count
- A block belongs to the version of the class that made it, and only the last two versions are kept. Once its class was loaded again twice, or removed, the block can't run any more, and the log says so. A block that is running at that moment is killed, with its Timer and the process that set it; so is one that is inside a method of another class whose version is dropped. Set the Timer again after a reload, or use a message timer (below), which holds no block

```beamtalk
Actor subclass: Ticker
  state: count = 0

  initialize =>
    Timer every: 1000 do: [self tick!]   // async cast: the block runs away, so it messages the actor

  tick => self.count := self.count + 1
  getValue => self.count
```

A timer block runs in a process of the timer's own, away from the actor (ADR 0137): a
field read there sees the value from when the block was made, a field write
raises `actor_state_unreachable`, and a self-send is an ordinary message to
the actor. Prefer the `!` cast: a synchronous `self tick` from the timer
works, but it delays the timer's next tick until the actor answers.

`cancel` never waits for a block: it answers `true` if it stopped a firing that
had not started, `false` if there was nothing left to stop. A repeating timer
cancelled while its block runs answers `true`, and the block finishes but does
not run again.

No `state:` for the timer reference, no `terminate:` cleanup needed — the link handles it.

### Message Timers

For a message at a method, use `(self after: ms) look` (above). When a `Server` wants a raw message in `handleInfo:`, or the target is another process, deliver the message directly with a **message timer**:

<!-- btskip: method-body code shown outside a method -->
```beamtalk
t := Timer send: #tick to: self after: 1000          // one-shot; answers a Timer
t := Timer send: {#readTimeout, tag} to: self after: (Duration seconds: 5)
t := Timer send: #tick to: self every: 1000          // repeating
t cancel                                             // => Boolean
t isActive                                           // => Boolean
```

- `to:` takes an Actor (including a Server) or a `Pid`. The message is delivered exactly as `erlang:send/2` would deliver it: a Server receives it in `handleInfo:`, and a plain Actor ignores it.
- The delay is Integer milliseconds or a `Duration`, as for `after:do:`, up to 4294967295 ms.
- A one-shot message timer maps to `erlang:send_after/3`, with no extra process; `cancel` is `erlang:cancel_timer/1` and answers `true` only if the message had not been sent yet. `isActive` is `erlang:read_timer/1`. A target on another node uses a small process instead, because `send_after/3` only accepts local targets.
- A repeating message timer runs in a small process that is **not** linked to the caller. It stops on `cancel`, or when the target dies, so a supervisor-restarted named Server does not inherit the old ticks. Ticks follow fixed deadlines and do not drift; ticks missed while the system was busy are skipped, not replayed. Because the timer is not tied to its creator, a caller that targets another process owns the Timer: keep it and `cancel` it, or it runs for as long as the target lives.
- A timer whose target has died does nothing, as in OTP.
- A message sent just before `cancel` may already be in the mailbox. When a stale tick matters, tag the message with a fresh `Reference new` (`{#tick, ref}`), keep the current tag in state, and ignore messages carrying an old one.

```beamtalk
Server subclass: Poller
  state: timer = nil

  initialize => self.timer := Timer send: #poll to: self every: 5000

  handleInfo: msg =>
    msg match: [
      #poll -> self poll;
      _ -> nil
    ]

  poll => nil

  pause => self.timer cancel
```

### Continuations (`continueWith:`)

`self continueWith: #selector` (or `self continueWith: #sel: withArguments: #(arg)`) asks the actor to run a follow-up step **after the current message has been handled and before any other message in its mailbox**. It is OTP's `{noreply, State, {continue, Term}}` / `handle_continue/2`. Neither alternative gives this ordering: `self foo` is a direct call that runs immediately, and `self pid send: #foo` (a raw message for `handleInfo:`) queues behind everything already in the mailbox.

```beamtalk
Server subclass: Connection
  state: sock = nil

  handleInfo: msg =>
    msg match: [
      {#ready, s} -> self onReady: s;
      _ -> nil
    ]

  onReady: s =>
    self.sock := s
    self continueWith: #handleConnection   // runs before any queued #tcp message

  // Set up the socket here, before the first #tcp message is handled.
  handleConnection => self.sock
```

Both methods are defined on `Actor` and answer `#ok`.

- **Where it works:** any of the actor's own methods, including `initialize`, `handleInfo:`, sync methods, `!` casts, and helper methods they call. A request made in a nested self-send joins the same queue.
- **Ordering:** several requests in one message run in request order. A continuation that requests more queues them **after** the ones already waiting. All of them run before the next mailbox message.
- **Sync methods:** the caller gets its reply first, then the continuation runs. Its state changes are visible to the next message.
- **Arguments:** `continueWith:` takes a unary selector. `continueWith:withArguments:` takes a `List` whose size must match the selector's arity. A non-Symbol selector raises `type_error` at the call site, and a wrong argument count raises `arity_mismatch`. Whether the actor understands the selector is checked only when the step runs.
- **Stop wins:** if the same message also calls `self stopWith:` (in either order), the actor stops and no queued continuation runs. A continuation that itself calls `self stopWith:` stops the actor after that step, and the rest of the queue is dropped.
- **Errors:** if a sync method that requested continuations fails with an error, the caller gets the error and the continuations it requested are dropped. An error inside a continuation is handled exactly like an error in a `!` cast or `handleInfo:` (ADR 0134): it crashes the actor, so no later step runs; `terminate:` and `onExit:` see the error.
- **`initialize`:** a continuation requested in `initialize` runs after `spawn` returns, before any later message (OTP `{continue, _}` after `init/1`). Startup ends when `initialize` returns: `spawn`, `spawnWith:` and supervisor child starts do not wait for the continuation chain, and only `initialize` itself counts against the 5-second initialization timeout. An error in such a continuation is not a spawn failure — `spawn` has already returned — but it crashes the running actor like any other continuation error. This is where slow setup, or a supervised child's first call to its parent, belongs.
- **Starvation:** the continue chain runs before every other message, including system messages such as supervisor shutdown. A continuation that re-requests itself forever starves the mailbox, as in OTP.
- **Only on `self`:** `actor continueWith: #x` sent from another process (by a send or `!`) raises `invalid_continuation` in the caller.

### Deferred Replies (`deferReply`)

`self deferReply` takes the reply token of the sync call being handled and returns a `ReplyTo`. The method returns without answering: the caller stays blocked until the token is answered with `reply:` or `replyError:`, from any later method of the same actor (`handleInfo:`, another sync method, a `continueWith:` step). It is OTP's `{noreply, State}` with the `From` kept for `gen_server:reply/2`, and it is how a Server implements a blocking read or a flow-control wait without a `receive`.

```beamtalk
Server subclass: Connection
  state: waiting :: Dictionary(Integer, ReplyTo) = #{}

  readData: streamId :: Integer -> Binary =>
    self.waiting := self.waiting at: streamId put: self deferReply
    nil   // ignored: the caller is answered later

  onDataFrame: streamId :: Integer data: data :: Binary =>
    (self.waiting at: streamId) reply: data
    self.waiting := self.waiting removeKey: streamId
```

- **A value:** `ReplyTo` can be stored in state (a field, a `Dictionary`, a `List`). Many callers can be parked at once and answered in any order. `reply: value` makes the caller's send return `value`; `replyError: anError` makes it raise. Both answer `#ok`.
- **Return value ignored:** after deferring, the method's return value is neither encoded nor delivered. A `typed` class needs no `@expect`: the checker skips the return-type check of a method whose body sends `self deferReply` (a conditional deferral also skips it for the non-deferred path).
- **Raise after deferring:** the caller gets that error instead of hanging, unless the method had already answered its `ReplyTo` (then the caller keeps that answer). Either way the method's state change is rolled back as for any failed sync call.
- **Silent no-ops:** replying to a caller that already timed out or died does nothing. So does a second reply to the same caller (the first wins): it is never sent, so nothing reaches the caller's mailbox or `handleInfo:`, and it answers `#ok` like the first. This is counted on the actor's own node only: a `reply:` made on another node, with a handle passed to it, is always sent, and does not count against a later one.
- **Stopping:** if the actor stops (`stopWith:`, `kill`, a crash) with callers parked, they raise `actor_dead`. `terminate:` may still `reply:` to rescue them.
- **`continueWith:`:** composes; defer in the method and reply from the step.
- **Only on `self`, in a call:** `actor deferReply` from another process (a send, `!` or `perform:`) raises `invalid_defer`, as does `self deferReply` from a cast, `handleInfo:`, a continuation, or any code with no sync call in flight. A helper that a sync method calls may defer the outer caller.
- **Cost:** one process-dictionary put/erase per sync call; nothing otherwise.

### Pending Calls (`PendingCall`)

`PendingCall send:to:` and `answerIn:` ([ADR 0168](ADR/0168-pending-calls.md)) are **deprecated**: use `(self ask: worker then: #answered:) add: 3 to: 4` ([When the Answer Comes Later](#when-the-answer-comes-later)), which needs no `handleInfo:`. An editor offers to rewrite such a call; what `handleInfo:` did with the answer moves to the method `answered:`. They go on working. The class stays: it is what `ask:then:` answers.

`send:to:` sends the same request as an ordinary send and returns at once; the answer arrives in `handleInfo:`. It is the caller's side of what `deferReply` is for the receiver, and OTP's `gen_server:send_request/2`.

```beamtalk
typed Server subclass: Asker
  state: call :: PendingCall | Nil = nil
  state: outcome :: String = "none"

  ask: worker :: Actor -> Nil =>
    call := PendingCall send: #add:to: to: worker withArguments: #(3, 4)
    Timer send: {#tooSlow, call} to: self after: (Duration seconds: 600)
    self.call := call
    nil

  handleInfo: msg :: Object -> Nil =>
    call := self.call
    call isNil ifTrue: [^nil]
    (call answerIn: msg) match: [
      Result ok: value -> self finish: "done: {value}";
      Result error: e -> self finish: "failed: {e message}";
      _ -> msg =:= {#tooSlow, call} ifTrue: [
        call cancel
        self finish: "gave up: {call timeoutError hint}"
      ]
    ]
    nil

  finish: outcome :: String -> Nil =>
    self.call := nil
    self.outcome := outcome
    nil
```

- **`send:to:` and `send:to:withArguments:`** take the selector, the actor and a `List`. The receiver is any actor: compiled or `native:`, named, on another node, or behind `withTimeout:`. They raise only for a mistake in the call itself: something that is not an actor (`type_error`), the sender itself (`invalid_pending_call`), an argument that can't go to another node (`not_serialisable`), or a selector that is answered in the caller, such as `stop` or `pid` (`unsupported_operation`).
- **`answerIn: msg`** answers `nil` when `msg` is about something else, so one `handleInfo:` can hold many calls. Otherwise it answers `Result ok:` with the value, or `Result error:` with the exception the ordinary send would have raised, also when the receiver was already dead.
- **No timeout of its own.** Use a `Timer`, as above. `cancel` guarantees that no answer reaches `handleInfo:` afterwards; the receiver is not told and may still do the work. `timeoutError` is the error an ordinary send would raise now, and its `hint` says so if a failed migration has suspended the receiver.
- **Reloads:** the call goes on across any number of reloads and a state migration of the sender's class, and the newest code gets the answer. Pass data, not blocks: a block is code of the sender's class.
- **Only the process that made a call can use it.** `answerIn:` and `cancel` raise `invalid_pending_call` in another process, and a call can't be sent to another node.
- **Only a `Server` gets the answer.** The lint `pending-call-unanswered` warns about a `PendingCall send:` in an actor class that is no `Server`, or in a `Server` with no `handleInfo:` in it, an ancestor or a known subclass. It says nothing in an abstract `Server`, a `native:` actor or a class that is no actor.
- **Hidden in crash logs:** the answer of a pending call is redacted in every actor's status and crash reports, with nothing to declare.

### BEAM Mapping

| Beamtalk | BEAM |
|----------|------|
| `Server subclass:` | gen_server with `handle_info/2` dispatch |
| `self deferReply` / `replyTo reply:` | `{noreply, State}` / `gen_server:reply(From, _)` |
| `PendingCall send:to:` / `answerIn:` / `cancel` | `gen_server:send_request/2` / `check_response/2` / `receive_response(_, 0)` |
| `handleInfo: msg` | `handle_info(Msg, State)` callback |
| `self continueWith: #sel` | `{noreply, State, {continue, _}}` + `handle_continue/2` |
| `(self after: ms) look` | `erlang:send_after/3`, and a table of what is to come in the actor |
| `self watch: job then: #ended:reason:` | `erlang:monitor/3` with a tag, and the same table |
| `(self ask: agent then: #answered:) run: x` | `gen_server:send_request/2` / `check_response/3` with a collection of requests, and the same table |
| `Actor subclass:` | gen_server with `handle_info/2` ignore stub |
| Timer `spawn_link` | Timer process linked to calling process |

---

## Supervision Trees (ADR 0059)

Beamtalk provides declarative OTP supervision trees via `Supervisor subclass:` and `DynamicSupervisor subclass:`. This is the Beamtalk idiom for "let it crash" fault tolerance — define which actors should be restarted automatically, and how.

### Static Supervisor

Subclass `Supervisor` and override `childSpecs` to return a list of actor classes (or `SupervisionSpec` values for per-child configuration). The supervisor starts all children at startup using OTP `one_for_one` strategy by default.

> **Important:** supervisor configuration (`childSpecs`, `strategy`, `maxRestarts`, `restartWindow`; `childClass`, `maxChildren`, `childShutdown` on `DynamicSupervisor`) is **instance-side** ([ADR 0135](ADR/0135-supervisor-instances-and-start-arguments.md)). The runtime sends each setting to the supervisor being started, from inside its own OTP `init/1`: `self` is that supervisor and `self args` its start args. Reading `self args` and passing `self` as a value are fine; **sending a message to `self`** (`self count`, `self which: X`) fails the start with `#supervisor_start_failed` and a hint, because the supervisor is still starting. See [Instance configuration and start args](#instance-configuration-and-start-args-adr-0135).

```beamtalk
Supervisor subclass: WebApp
  childSpecs => #(DatabasePool, HTTPRouter, MetricsCollector)
```

Start the supervisor with `supervise`. It registers under its class name so it can be found from anywhere. `supervise` and `terminate:` both return `Result` values ([ADR 0080](ADR/0080-supervisor-lifecycle-result.md)) — use `unwrap` at boot / in the REPL, or `ifOk:ifError:` / `andThen:` for recoverable flows:

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
// Boot-style: crash on failure (application boot, test setup, REPL exploration)
app := (WebApp supervise) unwrap
// => Supervisor(WebApp, _)

// Idempotent — second call also returns a successful Result wrapping the
// already-running supervisor, without restarting
(WebApp supervise) isOk
// => true

// Recoverable form — branch on the Result explicitly
(WebApp supervise)
  ifOk:    [:sup | sup count]
  ifError: [:e | Logger error: e message]

// Find the running instance by class name (no reference needed — returns the
// bare supervisor or nil, unchanged from pre-ADR-0080 semantics)
WebApp current
// => Supervisor(WebApp, _)
```

Inspect and manage children:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
app count                                 // => 3  (number of running children)
app children                              // => the 3 running child objects, in declaration order
(app which: DatabasePool) unwrap           // => Actor(DatabasePool, _)  (running child instance)
(app terminate: HTTPRouter) unwrap        // gracefully stop a single child; Result(Nil, Error)
app stop                                  // stop the supervisor and all children (unchanged — Nil)

// After stop:
WebApp current                            // => nil
```

`terminate:` is **idempotent** — terminating a child that is already gone returns `Result ok: nil`, not an error (see [idempotent-startup convention](#supervisor-idempotent-startup-convention-adr-0080) below).

`which:` and `terminate:` find a child by its class, including one declared `withId:`. When several children share the class, both return `Result error:` with kind `#ambiguous_child` (and `terminate:` terminates nothing); use the by-id API below then.

**By id (BT-3966).** Every child spec has an OTP id: the class name by default, or the `withId:` value (a Symbol or an Integer). These methods work on any supervisor instance — the `supervise` singleton, a `spawn`/`spawnWith:` instance, or a nested supervisor reached through `childWithId:` or `children`:

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
Supervisor subclass: ServerSupervisor
  strategy => #restForOne
  childSpecs => #(
    (Listener supervisionSpec withId: #listener withRestart: #permanent),
    (AcceptorPoolSupervisor supervisionSpec withId: #acceptorPool withRestart: #permanent))

server := ServerSupervisor spawn
server whichChildren collect: [:c | c id]       // => #(#listener, #acceptorPool)
listener := (server childWithId: #listener) unwrap
(server terminateChild: #acceptorPool) unwrap   // suspend
(server restartChild: #acceptorPool) unwrap     // resume => the new AcceptorPoolSupervisor
(server terminateChild: #acceptorPool) unwrap
(server deleteChild: #acceptorPool) unwrap      // drop the spec for good
```

| Method | Returns | Errors |
|--------|---------|--------|
| `children` | `List(Object)`: the running children, in declaration order | raises `#stale_handle` |
| `whichChildren` | `List(SupervisorChild)`: one per spec, in declaration order, incl. restarting/stopped | raises `#stale_handle` |
| `childWithId: id` | `Result`: the running child, or `ok: nil` if the spec's child is restarting/stopped | `#child_not_found`, `#type_error`, `#stale_handle` |
| `terminateChild: id` | `Result ok: nil`; idempotent for an unknown or already-gone id | `#terminate_failed`, `#type_error`, `#stale_handle` |
| `restartChild: id` | `Result`: the newly started child | `#child_not_found`, `#child_running`, `#child_start_failed`, `#type_error`, `#stale_handle` |
| `deleteChild: id` | `Result ok: nil` | `#child_not_found`, `#child_running`, `#type_error`, `#stale_handle` |

A `SupervisorChild` is a value with `id`, `child` (nil unless running), `status` (`#running`, `#restarting` or `#stopped`), `type` (`#worker` or `#supervisor`) and `childClass` (nil for a non-Beamtalk module), plus `isRunning` and `isSupervisor`.

> **`restartChild:` needs a `#permanent` or `#transient` child.** The default restart policy is `#temporary`, and OTP removes a temporary child's spec as soon as it terminates, so `restartChild:` on it returns `#child_not_found` (and `terminateChild:` on it again returns `ok: nil`). Declare `withRestart: #permanent` on children you suspend and resume.

**Breaking (BT-3966):** `Supervisor>>children` used to return the child ids as Symbols. It now returns the running child objects, the same as `DynamicSupervisor>>children`; use `whichChildren collect: [:c | c id]` for the ids.

`DynamicSupervisor` has `children -> List(C)`: its live children (restarting ones left out, order unspecified). It copies the whole child list out of the supervisor in one message, O(n) in the number of children, so use it for bulk operations (drain, broadcast) and `startChild:name:` + `ChildClass named:` to find one child. `simple_one_for_one` children have no ids, so `DynamicSupervisor` has no `whichChildren`/`childWithId:`/`restartChild:`/`deleteChild:`; its `terminateChild:` takes the child object.

### Configuration Defaults

Override these instance methods in your subclass to customise restart behaviour:

| Method | Default | Description |
|--------|---------|-------------|
| `childSpecs` | (required) | The children of a static `Supervisor` |
| `strategy` | `#oneForOne` | OTP restart strategy (`#oneForOne`, `#oneForAll`, `#restForOne`) |
| `maxRestarts` | `10` | Max restarts before supervisor gives up |
| `restartWindow` | `60` | Time window (seconds) for `maxRestarts` |
| `childClass` | (required) | The child class of a `DynamicSupervisor` |
| `maxChildren` | `#infinity` | `DynamicSupervisor` child limit |
| `childShutdown` | `nil` | `DynamicSupervisor` child shutdown timeout |
| `initialize` | no-op | Hook run once after a top-level start, in the caller |
| `args` | — | The start args (`nil` for `supervise`); not overridden |

```beamtalk
Supervisor subclass: CriticalApp
  childSpecs => #(Database, Cache)
  strategy => #oneForAll       // restart all if any child crashes
  maxRestarts => 3             // give up after 3 crashes in 60 seconds
```

<a id="instance-configuration-and-start-args-adr-0135"></a>

### Instance configuration and start args (ADR 0135)

Configuration is a property of a running supervisor, so it lives on the instance side and is read **from the supervisor being started**, inside its OTP `init/1`. `self` is that supervisor's handle and `self args` its start args, so the same class can be configured differently per instance. `supervise` starts with `nil` args; a supervisor started as a `DynamicSupervisor` child with `startChild: args` gets `args`. OTP restarts replay the same args, so a restarted supervisor recomputes the same configuration. `sup args` also works from outside (it raises `#stale_handle` for a stopped supervisor).

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
DynamicSupervisor(Handler) subclass: ConnectionSupervisor
  childClass => self args at: #handler
  maxChildren => self args at: #numConnections
  childShutdown => self args at: #shutdownTimeout

DynamicSupervisor(ConnectionSupervisor) subclass: ServerPools
  childClass => ConnectionSupervisor

pools := ServerPools supervise unwrap
small := (pools startChild: #{#handler => Echo, #numConnections => 10, #shutdownTimeout => 5000}) unwrap
small maxChildren        // => 10
(small args at: #handler) // => Echo
```

Rules for configuration methods:

- **Do not send messages to `self`.** They run inside the supervisor's own `init/1`; a message to the supervisor is a call to itself, which OTP rejects (`calling_self`). The start fails with `#supervisor_start_failed` and the hint "configuration methods run inside the supervisor's init; use `self args` and return specs, do not send messages to `self`". Passing `self` *as a value* (for example in a child's args, so the child can reach its parent) is the intended use.
- **Never synchronously call a supervisor from code it is waiting on**: its configuration methods, those of its nested supervisor children, or the `initialize` of any actor child. The supervisor is blocked in that child's start function during the initial start, every OTP restart and every `startChild:`, so a call to it or an ancestor hangs (from a child's `initialize`, until the 5 s start timeout, which fails the start). The compiler cannot check this.
- **Each setting is a separate send**, so expensive work (reading files, say) belongs in `childSpecs` only.
- **Arg lifetime:** args are replayed on every restart, so any pid or handle in them must outlive the child (an ancestor's handle does; a caller's pid or a socket does not).
- A configuration method that raises, or returns an invalid value (`maxChildren`, `childShutdown`), fails the start once with `#supervisor_start_failed` (or fails the parent's start for a nested supervisor), carrying the error's hint.

The post-start hook is the instance-side `initialize` (it was `class initialize: sup`). It runs once per top-level start, in the caller's process after the supervisor has started, so `self` is the supervisor and messages to it work. If it raises, the supervisor is stopped and the start fails: `spawn` and `spawnWith:` re-raise the error, while `supervise`, `spawnAs:` and `spawnWith:as:` answer `Result error:` with kind `#supervisor_start_failed` (as `Actor spawnAs:` does). Concurrent `supervise` calls on one class are served in arrival order; one that waits too long behind a start that does not finish also answers `#supervisor_start_failed`. Only `class supervisionPolicy` stays class-side. The old class-side forms (`class children`, `class strategy`, …, `class initialize:`) are compile errors with a fix-it: drop `class`, rename `class children` to `childSpecs`, and use `self` for `sup` in `initialize`.

**For Erlang/Elixir developers.** Every OTP concept has a direct counterpart (rows marked † arrive with BT-3966):

| OTP / Elixir | Beamtalk |
|---|---|
| `supervisor:start_link(Mod, Args)` | `MySup spawnWith: args` (`spawn` passes `nil`) |
| `supervisor:start_link({local, N}, Mod, Args)` | `MySup spawnWith: args as: #n` |
| `whereis(N)` | `MySup named: #n` |
| `Mod:init(Args)` | the configuration methods, reading `self args` |
| `{ok, {#{strategy, intensity, period}, Children}}` | `strategy`, `maxRestarts`, `restartWindow`, `childSpecs` |
| `self()` inside `init/1` | `self` inside those methods |
| child spec map; Elixir `{Mod, Arg}` | `Mod supervisionSpec withId: … withArgs: …` |
| `simple_one_for_one` + template | `DynamicSupervisor` + `childClass` |
| Elixir `max_children`; child `shutdown` | `maxChildren`; `childShutdown`, `withShutdown:` |
| `which_children`, `terminate_child`, `restart_child`, `delete_child` | `whichChildren`, `terminateChild:`, `restartChild:`, `deleteChild:` † |
| "never call yourself from `init`" | the same rule; OTP's `calling_self` becomes `#supervisor_start_failed` with a hint |

Three deliberate differences:

1. `init/1` is split into one method per setting, so a subclass overrides `strategy` alone and inherits the rest. Each method is a separate send, so expensive work belongs in `childSpecs` only, not repeated in several settings.
2. `supervise` (idempotent "ensure it is running") has no OTP counterpart; it serves REPL re-evaluation and the `[application]` boot path.
3. `initialize` runs after start in the caller, where an Erlang programmer would put code after `start_link` returns.

<a id="instances-and-arguments-adr-0135"></a>

### Instances and arguments (ADR 0135)

**`supervise` ensures, `spawn` creates.** `supervise` makes sure the one class-named instance is running (registered under the class's module, found by `current`, idempotent). The spawn family makes a new instance per call, so one class can run any number of trees — one per server, per tenant, per test:

| Message (class side) | Registration | Returns |
|---|---|---|
| `supervise` | the class name, idempotent | `Result(Self, Error)` |
| `spawn` / `spawnWith: args` | none (anonymous) | `Self`; raises `#supervisor_start_failed` |
| `spawnAs: name` / `spawnWith: args as: name` | `name` | `Result(Self, Error)`; a taken name is `#name_registered` |
| `named: name` | lookup + class check | `Result(Self, Error)`: `#name_not_registered`, `#wrong_class`, `#type_error` |
| `current` | lookup by class name | `Self` or `nil` (the `supervise` instance only) |

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
a := AcceptorSupervisor spawnWith: cfg1
b := AcceptorSupervisor spawnWith: cfg2
a == b                                    // => false
AcceptorSupervisor current                // => nil   (spawned instances are not "current")
(a args at: #port)                        // => cfg1's port
a stop                                    // b keeps running

http := (ServerSupervisor spawnWith: cfg as: #http_server) unwrap
(ServerSupervisor named: #http_server) unwrap == http   // => true
```

Names are atoms: take them from a bounded, statically known set ([ADR 0079](ADR/0079-named-actor-registration.md)), never from runtime data.

- **Starts run in the caller and are unlinked.** All of these start the tree in the calling process and then unlink it, like `Actor spawn`: a supervisor that exhausts its restart intensity dies alone, without taking its caller down. Configuration may therefore send to its own class while the tree starts, also when one of that class's own class methods makes the start (`class make => self spawnWith: …`). To tie a supervisor's lifetime to something, nest it (below) or `stop` it.
- **`initialize` runs once per top-level start** (each `supervise` that started the instance, each spawn), in the caller; never for a nested instance or an OTP restart.
- **Discoverable.** `Node current supervisors` and `Node current processes` list an anonymous top-level instance while it runs and drop it after `stop`.

**Nesting with `supervisionSpec`.** A supervisor class answers `supervisionSpec` like an actor class: type `#supervisor`, shutdown `#infinity`, restart from `class supervisionPolicy` (default `#permanent`). `withId:`, `withArgs:` (the child's `self args`), `withRestart:`, `withShutdown:` and `withName:` (registers the child under a bounded name) apply; `withClassMethod:` and `scope: #global` fail the parent's start with a `#type_error`. Child ids may be Symbols or **Integers**, which suit generated pools and mint no atoms:

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
Supervisor subclass: AcceptorPoolSupervisor
  childSpecs =>
    ((1 to: (self args at: #numAcceptors)) collect: [:i |
      AcceptorSupervisor supervisionSpec withId: i withArgs: #{#id => i, #parent => self}]) asList

pool := AcceptorPoolSupervisor spawnWith: #{#numAcceptors => 3}
pool count       // => 3
(pool whichChildren collect: [:c | c id])    // => #(1, 2, 3)
```

A bare supervisor class in `childSpecs` means `X supervisionSpec`, so it is an **anonymous** child: two parents that nest the same bare class run side by side, and `InnerSup current` does not find a nested instance (use `parent which: InnerSup`). A `DynamicSupervisor` whose child class is a supervisor starts a new anonymous child per `startChild` / `startChild: args`, and `startChild: args name: n` registers it.

**The parent handle and the hang rule.** Passing `self` in a child's args (`#parent => self` above) is how a child reaches its parent; replaying it on restart is safe because a child never outlives its parent. **Never synchronously call a supervisor from code it is waiting on**: its configuration methods and those of its nested supervisor children (a call to an ancestor there hangs; a call to `self` fails fast), and the `initialize` of any actor child (a call back stalls 5 s, then fails the start with a hint naming this rule). The same goes for a call from that `initialize` to whoever is starting the supervisor or calling `startChild:` (an owner actor that passed `#owner => self`), which is blocked in that start too. This holds during the initial start, every OTP restart and every `DynamicSupervisor startChild:`. A continuation the child requests in `initialize` (`self continueWith:`) runs after its start has returned, so that is the place for a child's first call to its parent.

**A child's `initialize` completes before its start returns.** Every supervised actor child starts like `spawnWith:`: the supervisor waits for the child's `initialize` before starting the next child (children start in order, as in OTP) and before its own start returns. An `initialize` that raises fails the start: `spawn` raises, and `supervise`/`spawnAs:` answer `Result error:`, with kind `#supervisor_start_failed` and the child's error in the hint (for `startChild`, `#child_start_failed`), instead of the child crash-looping after the start reported success. This is OTP's `init/1` returning `{stop, Reason}`. On an OTP restart a failing `initialize` fails that restart, which counts against `maxRestarts`. A slow `initialize` delays the whole tree's start, and one that takes over 5 s fails it, so put slow or parent-dependent setup in a `continueWith:` step:

```beamtalk
Actor subclass: Listener
  state: port = 0
  state: parent = nil

  initialize =>
    self bind: self.port          // a raise here fails the supervisor's start
    self continueWith: #register  // runs after the start has returned

  register => self.parent count   // safe: the parent is no longer waiting
```

### Actor Supervision Policy

Each actor class declares its OTP restart policy via `class supervisionPolicy`:

```beamtalk
Actor subclass: DatabasePool
  class supervisionPolicy => #permanent   // always restart on crash

Actor subclass: RequestHandler
  class supervisionPolicy => #transient   // restart only on abnormal exit

Actor subclass: BackgroundJob
  class supervisionPolicy => #temporary   // never restart (default)
```

A subclass inherits the policy: a subclass of `DatabasePool` is restarted too, unless it declares its own. An overridden `class supervisionSpec` is inherited in the same way.

### SupervisionSpec — Per-Child Overrides

Use `SupervisionSpec` when you need to override a child's restart policy, provide startup arguments, or set a custom shutdown timeout:

```beamtalk
Supervisor subclass: WebApp
  childSpecs =>
    #(DatabasePool,
      (HTTPRouter supervisionSpec withRestart: #transient),
      (MetricsCollector supervisionSpec withId: #metrics withArgs: #{#port => 9090}))
```

Use `withShutdown:` to set how long a child gets to stop when its supervisor shuts it down — for children that need time to drain connections or flush state. The value is a `ShutdownTimeout`: an Integer (milliseconds, at most 4294967295), `#infinity` (wait as long as it takes) or `#brutalKill` (kill at once; `terminate:` does not run). The default is 5000ms for workers and `#infinity` for nested supervisors. On shutdown the supervisor sends the child `exit(Pid, shutdown)`; a child that has not exited within the timeout is killed, and `onExit:` observers see the reason `#killed`. Only an actor that overrides `terminate:` traps exits, so only such an actor uses the time — any other actor exits as soon as it is told to. `stop` waits for the shutdown to finish, so a long timeout (or `#infinity`) can block the caller of `stop` that long. Any other value makes `supervise` return `Result error:` with kind `#supervisor_start_failed`.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
HttpServer supervisionSpec withShutdown: 30000        // 30s graceful shutdown
SessionCache supervisionSpec withShutdown: #brutalKill // no cleanup needed
```

Use `withName:` (and the `withName:withRestart:` / `withName:withArgs:` / `withName:withRestart:withArgs:` combinators) to have the supervisor register the child atomically under a Symbol name on each restart. Named specs emit a `#spawnAs:` / `#spawnWith:as:` startFn so re-registration happens in the same OTP call that starts the process — held `Actor named:` references survive restarts (see [ADR 0079](ADR/0079-named-actor-registration.md) and the Actor Named Registration section below). `name` and `classMethod` cannot be combined on the same spec.

```beamtalk
Supervisor subclass: WebApp
  childSpecs =>
    #((Counter supervisionSpec withName: #counter withRestart: #permanent))
```

### Dynamic Supervisor

Subclass `DynamicSupervisor` to manage pools of actors started at runtime. Override `childClass` to declare which actor class the pool manages.

```beamtalk
DynamicSupervisor(Worker) subclass: WorkerPool
  childClass => Worker
```

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
pool := (WorkerPool supervise) unwrap
// => DynamicSupervisor(WorkerPool, _)

// Start children dynamically — startChild returns Result(C, Error) where C is
// the DynamicSupervisor's child class parameter (Worker here)
w1 := pool startChild unwrap        // => Actor(Worker, _)
w2 := pool startChild unwrap        // => Actor(Worker, _)
pool count                          // => 2

// Start a child with custom init args — args is passed to the child's init/1
// the same way ActorClass spawnWith: args would
w3 := (pool startChild: #{#label => "y"}) unwrap   // => Actor(Worker, _)

// Recoverable variant — useful when a failing init should not abort the caller
pool startChild
  ifOk:    [:w | w process: 21]
  ifError: [:e | Logger warning: e message]
pool count                          // => 4

// Terminate a specific child — idempotent (Ok(nil) even if already gone)
(pool terminateChild: w1) unwrap    // => nil
pool count                          // => 3

// Stop the whole pool (unchanged — Nil, let-it-crash teardown)
pool stop
WorkerPool current                  // => nil
```

**Capping the pool with `maxChildren`.** Override `maxChildren` (default `#infinity`) to bound the number of live children — the Beamtalk equivalent of Elixir `DynamicSupervisor`'s `max_children`. Once the pool holds that many children (`count`, plus any child whose automatic restart is pending), `startChild`, `startChild:` and `startChild:name:` return `Result error:` with kind `#max_children` (the error's details carry the limit) instead of starting a child; terminating a child frees a slot. Automatic restarts of existing children are never refused. The value must be a non-negative Integer or `#infinity` — anything else makes `supervise` return `Result error:` with kind `#supervisor_start_failed` (or, for a pool nested under a static `Supervisor`, fails the parent's start) — and is read from the instance each time the supervisor (re)starts, so it may depend on `self args`.

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
DynamicSupervisor(Worker) subclass: ConnectionPool
  childClass => Worker
  maxChildren -> Integer => 2

pool := (ConnectionPool supervise) unwrap
w := pool startChild unwrap        // => Actor(Worker, _)
pool startChild unwrap             // => Actor(Worker, _)
pool startChild error kind         // => #max_children
(pool terminateChild: w) unwrap    // => nil
pool startChild isOk               // => true
```

The limit is checked by the calling process just before the start, so it is exact when a single process starts children (e.g. one acceptor per pool) — concurrent starters racing past the check can briefly overshoot it by up to the number of racers.

**Graceful child shutdown with `childShutdown`.** Override `childShutdown` to set how long each child gets to stop when the pool is stopped (by `stop`, or by a parent supervisor) — a pool-wide analogue of the `shutdown:` option Elixir `DynamicSupervisor` takes per child. It takes the same `ShutdownTimeout` values as `SupervisionSpec withShutdown:` (an Integer in milliseconds, `#infinity` or `#brutalKill`). The default, `nil`, keeps the child class's own `supervisionSpec` value: 5000ms (the OTP default) for an actor, or `#infinity` for a supervisor. A child that overrides `terminate:` gets the full time to finish; one that overruns is killed (`onExit:` reason `#killed`). All children are told to stop at once and share one deadline. Keep `#infinity` for a supervisor child class: a finite value can kill it while it is still stopping its own children (the runtime logs a warning). The value applies to every child of the pool — OTP's `simple_one_for_one` keeps a single child spec for all dynamic children, so there is no per-`startChild:` override; the value is per pool instance, so compute it from `self args` (or use a separate pool class) for children that need a different timeout. An invalid value makes `supervise` return `Result error:` with kind `#supervisor_start_failed`.

```beamtalk
DynamicSupervisor(Connection) subclass: ConnectionPool
  childClass => Connection
  childShutdown -> Integer => 15000   // let in-flight requests finish
```

**Automatic restart replays per-child args.** OTP tracks the exact args each dynamically-started child was started with. A child started via `startChild: args` that later crashes under a `#permanent` or `#transient` restart policy comes back with those same args, not blank defaults. A child started via the no-arg `startChild` restarts the same way. Restart re-runs `init/1` from scratch — it does not resume the child's prior runtime state.

**Named dynamic children — identity that survives restart.** `startChild:` alone gives you a pid, and a `simple_one_for_one`-restarted child comes back as a *different*, unlabelled pid — there is no `which:` on `DynamicSupervisor` to rediscover it, and `children` answers unlabelled handles in unspecified order (see below). `startChild: args name: aSymbol` closes that gap by combining args-replay with [named actor registration](ADR/0079-named-actor-registration.md): the child starts under `{local, aSymbol}` registration, and because OTP replays each dynamic child's own start args (including the name) on automatic restart, a crashed named child re-registers under the same name every time.

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
DynamicSupervisor(Monitor) subclass: CheckRegistry
  childClass => Monitor

pool := (CheckRegistry supervise) unwrap
m := (pool startChild: #{#check => "db"} name: #dbCheck) unwrap
// => Actor(Monitor, _)

// ... time passes; #dbCheck's process crashes and OTP restarts it ...

current := (Monitor named: #dbCheck) unwrap   // re-resolves to the NEW pid
current isAlive                                // => true
```

`aSymbol` should come from a bounded, statically-known namespace (e.g. a fixed set of configured checks/workers) — the same atom-exhaustion guidance that applies to `Actor>>spawnAs:` applies here, since names are Erlang atoms.

**Why no `which: id` method on `DynamicSupervisor`.** Static `Supervisor>>which:` (below) works because OTP's plain `one_for_one` gives every statically-declared child a stable childspec id. `DynamicSupervisor`'s `simple_one_for_one` children are anonymous — matched only by pid — and `supervisor:which_children/1` is a documented performance cliff at scale (it copies the whole child list out of the supervisor process in one message). `startChild:name:` + `Actor named:` gives "find this dynamic child again by a stable identity, surviving restart" without either limitation: a `whereis/1`-backed point lookup, not a full-list scan. This differs from `DynamicSupervisor>>count`, which only reports an aggregate number with no per-child identity at all.

### Nested Supervisors

Supervisors can be nested — include another supervisor class in `childSpecs`:

```beamtalk
Supervisor subclass: AppRoot
  childSpecs => #(DatabaseSupervisor, WebTierSupervisor, MetricsSupervisor)
```

A nested supervisor class goes through its `supervisionSpec` like any child (type `#supervisor`, shutdown `#infinity`, restart `#permanent` by default), so it is an anonymous child linked into the tree; use `X supervisionSpec withId: … withArgs: …` to give it an id or start args, and nest several of one class (see [Instances and arguments](#instances-and-arguments-adr-0135)). The outer supervisor shuts down inner supervisors (and all their children) gracefully on `stop`.

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
root := (AppRoot supervise) unwrap
root count                          // => 3
(root which: DatabaseSupervisor) unwrap  // => Supervisor(DatabaseSupervisor, _)
```

### Lifecycle API returns Result (ADR 0080)

Supervisor lifecycle methods that can fail at a startup / registry boundary return a `Result`:

| Method | Signature | Error `kind`s |
|--------|-----------|---------------|
| `Supervisor class>>supervise` | `-> Result(Self, Error)` | `#supervisor_start_failed`, `#stale_handle` |
| `Supervisor class>>spawnAs: n` / `spawnWith: args as: n` (both bases) | `-> Result(Self, Error)` | `#name_registered`, `#reserved_name`, `#type_error`, `#supervisor_start_failed` |
| `Supervisor class>>named: n` (both bases) | `-> Result(Self, Error)` | `#name_not_registered`, `#wrong_class`, `#type_error` |
| `Supervisor>>terminate: aClass` | `-> Result(Nil, Error)` | `#terminate_failed`, `#stale_handle` |
| `Supervisor>>which: aClass` | `-> Result(Object, Error)` | `#ambiguous_child`, `#stale_handle` |
| `DynamicSupervisor class>>supervise` | `-> Result(Self, Error)` | `#supervisor_start_failed`, `#stale_handle` |
| `DynamicSupervisor>>startChild` / `startChild: args` | `-> Result(C, Error)` | `#child_start_failed`, `#max_children`, `#stale_handle` |
| `DynamicSupervisor>>startChild: args name: aSymbol` | `-> Result(C, Error)` | `#child_start_failed`, `#max_children`, `#name_registered`, `#reserved_name`, `#stale_handle` |
| `DynamicSupervisor>>terminateChild: child` | `-> Result(Nil, Error)` | `#terminate_failed`, `#stale_handle` |

`stop`, `current`, `children`, and `count` do not return a `Result` — they are teardown / lookup / inspection operations over an already-valid handle and follow let-it-crash semantics (teardown) or nil-on-miss (lookup), matching the rules established in [ADR 0079](ADR/0079-named-actor-registration.md) for the parallel `Actor` surface.

This mirrors `Actor spawnAs:` / `Class named:` from the [Actor Named Registration](#actor-named-registration-adr-0079) section — both APIs speak `Result` at registry / lifecycle boundaries so call sites that chain actor spawns and supervisor operations stay on a single error idiom.

Errors carry structured `beamtalk_error` values (ADR 0015) with a Symbol `kind` and a human-readable `message`. REPL display shows them as `Result error: <kind> error in '<selector>' on <Class>` followed by a `Hint:` line, so they are greppable in logs and aggregatable in metrics.

<a id="supervisor-idempotent-startup-convention-adr-0080"></a>

### Idempotent-startup convention

Across every supervisor lifecycle method, **an operation returns a successful `Result` when the caller's target end state is already in effect**, regardless of whether this call or a prior one established it. The rule is "does the target state hold *now*?" — not "did this call change the input?"

| Method | Target state | Idempotent case |
|--------|--------------|-----------------|
| `supervise` | "this supervisor is running" | OTP `{already_started, Pid}` → `Result ok: sup` |
| `startChild` / `startChild:` | "a child of the configured class is running" | fresh start → `Result ok: child` |
| `terminate:` / `terminateChild:` | "this child is not running" | OTP `{error, not_found}` → `Result ok: nil` |

This matters in practice: you can call `WebApp supervise` at every entry point of your application without branching on "is this the first call?" — the second caller gets the already-running supervisor back in the `ok` branch. Similarly, a cleanup path that calls `app terminate: StaleChild` succeeds whether the child was still alive or already gone, so you never have to swallow a raise to express "stop it if it's running."

`Error` is reserved for outcomes the caller cannot trivially ignore:
- `#supervisor_start_failed` — `start_link` returned a non-`already_started` reason (init crash, config error, resource exhaustion).
- `#child_start_failed` — child's `init/1` raised, or the supervisor rejected the spec. As for `#supervisor_start_failed`, `details` carries the child's own error as `cause`, or, when there is none, the `reason`: `#system_limit` when the node is at its process limit.
- `#terminate_failed` — `supervisor:terminate_child/2` returned a reason other than `not_found`.
- `#stale_handle` — the supervisor is not running, or exited while the call was under way (killed, stopped, or out of restarts). `details` carries `reason` (`#noproc` for one already gone). No handle call leaks the raw exit.
- `#node_down` — the handle names a supervisor on another node that cannot be reached (down, partitioned, or too slow to answer). The supervisor may still be running, so this is not a stale handle; `details` carries `node` and `reason` (`#nodedown`, `#noconnection` or `#timeout`). Every supervisor handle call (`args`, `count`, `stop`, the child calls above) reports it the same way, where a local handle would report `#stale_handle`.
- `#resource_error` — the handle names a supervisor on a node that is at its process limit, so that it could not be asked; `details` carries `node` and `reason` (`#system_limit`).

`isAlive` and `stop` are sealed on `Supervisor` and `DynamicSupervisor`: the runtime answers them on a handle without a method lookup, so overriding either is a compile error. `isAlive` on a remote supervisor asks its node, as it does for an actor, and raises `#node_down` (as above, `reason` `#noconnection` or `#timeout`) when that node cannot answer.

### Call-site patterns

**Boot-style: crash on failure.** Use `unwrap` at application boot, test setup, and in the REPL — the resulting exception carries the structured error payload.

<!-- btskip: supervisor children are placeholders the example does not define -->
```beamtalk
app  := (WebApp supervise) unwrap
pool := (WorkerPool supervise) unwrap
w    := pool startChild unwrap
```

**Recoverable: branch on the Result.** Use `ifOk:ifError:` (or `andThen:` / `mapError:`) when a failure should be logged or retried rather than crashing the caller.

<!-- btskip: syntax sketch, not a complete evaluable program -->
```beamtalk
(WebApp supervise)
  ifOk:    [:sup | Logger info: "app started with " ++ sup count asString ++ " children"]
  ifError: [:e   | Logger error: e message]

pool startChild
  ifOk:    [:worker | worker process: job]
  ifError: [:e      | Logger warning: "worker start failed: " ++ e message]
```

**Idempotent terminate.** `terminate:` / `terminateChild:` naturally express "make sure this child is gone" — no special-casing required.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Before ADR 0080 — had to swallow Error because not_found raised
[app terminate: Counter] on: Error do: [:_e | nil]

// After — idempotent: returns Result ok: nil whether fresh terminate or already gone
(app terminate: Counter) unwrap
// real failures still surface as Result error: terminate_failed error
(app terminate: Counter) ifError: [:e | Logger warning: e message]
```

See [ADR 0080](ADR/0080-supervisor-lifecycle-result.md) §Migration Path for the full mechanical rewrite guide and common gotchas (chained sends on the return value, type-narrowing in tests, REPL display changes).

### BEAM Mapping

| Beamtalk | BEAM |
|----------|------|
| `Supervisor subclass:` | `-behaviour(supervisor)` with `one_for_one` |
| `DynamicSupervisor(C) subclass:` | `-behaviour(supervisor)` with `simple_one_for_one` |
| `supervise` | `supervisor:start_link({local, Module}, Module, nil)`, in the caller, then `unlink` |
| `spawn` / `spawnWith: args` | `supervisor:start_link(Module, Args)`, in the caller, then `unlink` |
| `spawnAs: n` / `spawnWith: args as: n` | `supervisor:start_link({local, N}, Module, Args)`, then `unlink` |
| `named: n` | `whereis(N)` plus a class check |
| `current` | `whereis(Module)` |
| nested `X supervisionSpec` | child spec `{beamtalk_supervisor, start_supervisor_child, [Module, Args]}` → `Module:start_link(Args)` |
| `count` | `supervisor:count_children/1` (active count) |
| `children` | `supervisor:which_children/1` (running child objects; ids via `whichChildren`) |
| `which: Class` | find child by module in `which_children` result |
| `withShutdown:` | `shutdown` field in child spec (default 5000ms workers, infinity supervisors; `#brutalKill` → `brutal_kill`) |
| `childShutdown` | `shutdown` field of the `simple_one_for_one` child spec |
| configuration methods | `Module:init(Args)`, run in the supervisor process |
| `args` | the `Args` passed to `init/1` |
| `stop` | `gen_server:stop/1` |

### Actor Named Registration (ADR 0079)

Actors can be registered under a Symbol name so they can be looked up without passing a reference around, and so supervised restarts stay addressable. Named lookups are **class-checked** — `Counter named: #counter` only returns the registered process if it is a `Counter` (or subclass).

<!-- btskip: does not run as written: name_registered error in 'spawnAs' on Actor -->
```beamtalk
// Atomic spawn + register — prefer this when the name is known up front
c := (Counter spawnAs: #counter) unwrap
c := (Counter spawnWith: #{#count => 10} as: #counter) unwrap

// Register an already-spawned actor (not atomic w.r.t. spawn)
(c registerAs: #counter) map: [:a | a increment]

// Typed lookup — Result(Self, Error), so `Counter named:` narrows to Counter
engine := (WorkflowEngine named: #engine) unwrap
(HTTPRouter named: #counter)
// => Result error: wrong_class error in 'named:' on HTTPRouter
//    Hint: Name 'counter' is registered to a Counter, not a HTTPRouter

// Instance queries
c registeredName    // => #counter  (or nil if unnamed)
c isRegistered      // => true

// Idempotent release
c unregister        // => ok

// Discover all currently-registered Beamtalk actors
Actor allRegistered       // => #(Actor(TranscriptStream, registered, Transcript), Actor(Counter, registered, counter))
```

**Restart survival.** When a named actor is started under a supervisor (via `SupervisionSpec withName:`), the runtime dispatches sends through the registered name, not the snapshot pid. Held `Counter named: #counter` references continue to work after a supervisor restart because the name is re-registered atomically in the restarted process's `gen_server:start_link({local, Name}, ...)` call.

Errors are surfaced as `Result` values (or raised as `#beamtalk_error{}` on direct send):

| Kind | When |
|------|------|
| `name_registered` | another process is already registered under the name |
| `name_not_registered` | `named:` lookup found nothing |
| `wrong_class` | `named:` lookup found a process of a different class |
| `reserved_name` | name is in the OTP kernel / stdlib blocklist |
| `no_such_process` | send through a `{registered, Name}` proxy whose name has vanished |

See [ADR 0079](ADR/0079-named-actor-registration.md) for the full design and exposure table.

### Introspecting the Live Supervision Tree (ADR 0092)

Where supervision *syntax* declares a tree, **`Node current processes`** lets you
walk the *live* one — the dynamic counterpart to `Node current actors`, and the
process-structure twin of `SystemNavigation`. It returns a navigable
`SupervisionTree` snapshot of the running OTP supervision tree, built as a thin
wrapper over `supervisor:which_children` (no new bookkeeping process).

<!-- btskip: example output is illustrative and differs from a live run (e.g. `the snapshot root SupervisionN` vs `#SupervisionNode<#beamtalkSupe`) -->
```beamtalk
tree := Node current processes unwrap   // == ProcessNavigation default tree
tree root                          // => the snapshot root SupervisionNode
tree size                          // => total node count
tree do: [:node | Transcript showCr: node printString]
tree select: [:node | node isSupervisor]
tree findClass: Counter            // => every running Counter as SupervisionNodes
tree nodesOfKind: #beamtalkActor   // => List(SupervisionNode)
```

Each `SupervisionNode` is an immutable record:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
node pid               // => a Pid | nil   (nil for a child mid-restart)
node registeredName    // => Symbol | nil
node kind              // => #beamtalkSupervisor | #beamtalkActor
                       //    | #otpSupervisor | #otpProcess | #restarting
node behaviourClass    // => Class | nil   (nil for foreign OTP processes)
node childCount        // => Integer       (live children; supervisors only)
node strategy          // => Symbol | nil  (#oneForOne … ; supervisors only)
node restartIntensity  // => Dictionary | nil  (configured #{#maxRestarts, #window})
node children          // => List(SupervisionNode)
node parent            // => SupervisionNode | nil
node isSupervisor      // => Boolean
node isBeamtalk        // => Boolean
node status            // => Dictionary | nil   (LAZY — see below)
```

The `kind` field drives rendering: a Beamtalk class badge for `#beamtalkActor` /
`#beamtalkSupervisor` (with `behaviourClass` populated), a foreign-process badge
for `#otpSupervisor` / `#otpProcess`. A child OTP is currently restarting carries
`kind => #restarting` and `pid => nil` — the snapshot never crashes on a process
caught mid-restart.

**Snapshot semantics.** Construction freezes the tree once; iterating it never
re-enters OTP, so a walk is internally consistent and can never deadlock or block
on a busy process. Construction itself is *not* atomic, so the snapshot is a
best-effort point-in-time view — re-call `Node current processes` to refresh. A node
whose pid has since died is detected lazily: `node status` returns `nil` rather
than raising.

**Lazy state.** `node status` is *not* captured at snapshot time. Calling it
issues a timeout-guarded `sys:get_status` against the node's pid *then* —
returning a `Dictionary` for an alive, `sys`-compliant process, or `nil` for one
that is dead, timed out, or not `sys`-compliant.

**Scopes and scale.** `ProcessNavigation default` (what `Node current processes`
wraps) filters runtime plumbing; `ProcessNavigation system` shows everything,
including runtime internals — a privileged view (ADR 0091). A `from:` constructor
roots a walk at a `Supervisor` handle or a `Pid`, returning a `Result` (the root
may be dead, `stale_handle`, or on another node, `unsupported_operation`: the
walk covers the local node only). A `simple_one_for_one` `DynamicSupervisor` with more children than
the cap is reported `truncated` with its `childCount` instead of materialising
every child; full expansion is not exposed in Beamtalk yet (Erlang: `beamtalk_process_navigation:from(Root, Limit)`).

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
ProcessNavigation system tree size                 // everything, incl. infra
(ProcessNavigation from: aSup) unwrap tree         // a rooted subtree
(ProcessNavigation from: aStoppedSup)              // => Result error: stale_handle error in 'from:' on ProcessNavigation
```

See [ADR 0092](ADR/0092-supervision-tree-introspection.md) for the full design.

---

## Named Actor Registration (ADR 0079)

Named actor registration gives a process a **stable identity** (a `Symbol`) that survives supervised restarts. A name-resolving proxy re-resolves the name on every message send, so a held reference keeps working even when the underlying actor is restarted with a fresh pid.

Under the hood this maps directly to OTP's process registry (`erlang:register/2`, `gen_server:start_link({local, Name}, ...)`), so registered Beamtalk actors show up in `observer`, `recon`, and `erlang:registered/0` with the names you chose.

### API Surface

| Method | Kind | Returns | Semantics |
|--------|------|---------|-----------|
| `Class spawnAs: name` | class-side | `Result(Self, Error)` | Atomic spawn + register: the name is registered during process startup, as by `gen_server:start_link({local, Name}, ...)`, but the new actor is then unlinked from the caller, so it outlives the process that started it. |
| `Class spawnWith: initArgs as: name` | class-side | `Result(Self, Error)` | Same as `spawnAs:` but with initialization arguments. |
| `Class named: name` | class-side | `Result(Self, Error)` | Look up a registered actor. `Self` resolves to the receiver class at the call site, so `Counter named:` returns a `Counter`. |
| `Actor allRegistered` | class-side | `List(Actor)` | Enumerates currently-registered Beamtalk actors. Excludes raw OTP-registered processes (`kernel_sup`, `logger`, …). |
| `actor registerAs: name` | instance | `Result(Self, Error)` | Register an already-spawned actor. Non-atomic — prefer `spawnAs:` when the name is known up front. |
| `actor unregister` | instance | `Symbol` | `#ok`. Idempotent — unregistering an unregistered actor is not an error. |
| `actor registeredName` | instance | `Symbol` or `nil` | Currently-registered name, or `nil`. |
| `actor isRegistered` | instance | `Boolean` | Whether the actor currently has a registered name. |

Supervised children gain naming through `SupervisionSpec withName:`, which tells the runtime to start the child with `{local, Name}` registration so the name is re-established every time the supervisor restarts the child:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
EventStore supervisionSpec withName: #eventStore withRestart: #permanent
```

### Errors

Registration returns `Result(Self, Error)` rather than raising — callers branch explicitly on outcome:

| Condition | Result |
|-----------|--------|
| `spawnAs:` / `registerAs:` — duplicate registration | `Result error: name_registered error` |
| `spawnAs:` / `registerAs:` — name is in the reserved list | `Result error: reserved_name error` |
| `spawnAs:` / `registerAs:` — non-Symbol name | `Result error: Type error in 'spawnAs' on Actor` |
| `Class named:` — no actor registered under this name | `Result error: name_not_registered error` |
| `Class named:` — name is registered but the actor is not a `Class` or subclass | `Result error: wrong_class error` |
| Send to a proxy whose name is *not currently registered* (the target died or was unregistered after lookup) | Raises `beamtalk_error no_such_process` |

The asymmetry is deliberate: `named:` returns a Result because name-absence is an expected outcome the caller must branch on; sending to a vanished proxy raises because the caller has already committed to a send.

### Worked Example — Migrating from `Supervisor which:`

#### Before named registration

The pre-ADR pattern uses a supervisor-local lookup (`which:`) and an `initialize` hook to re-wire dependencies after each restart:

```beamtalk
typed Supervisor subclass: ExduraSupervisor
  strategy -> SupervisionStrategy => #restForOne
  childSpecs -> List(SupervisionSpec) =>
    storeSpec := EventStore supervisionSpec withRestart: #permanent
    poolSpec := ActivityWorkerPool supervisionSpec withRestart: #permanent
    engineSpec := WorkflowEngine supervisionSpec withRestart: #permanent
    #(storeSpec, poolSpec, engineSpec)

  // Runs after the initial start to cache pids (not after restarts).
  initialize -> Nil =>
    store := (self which: EventStore) unwrap
    pool := (self which: ActivityWorkerPool) unwrap
    engine := (self which: WorkflowEngine) unwrap
    engine initWithStore: store pool: pool
    nil
```

#### After named registration

Naming each child eliminates the `initialize` hook, and the supervisor strategy is freed from the rewire-on-restart constraint:

```beamtalk
typed Supervisor subclass: ExduraSupervisor
  strategy -> SupervisionStrategy => #oneForOne
  childSpecs -> List(SupervisionSpec) => #(
    EventStore supervisionSpec withName: #eventStore withRestart: #permanent,
    ActivityWorkerPool supervisionSpec withName: #workerPool withRestart: #permanent,
    WorkflowEngine supervisionSpec withName: #workflowEngine withRestart: #permanent
  )
  // No initialize hook — WorkflowEngine looks up its dependencies by name.
```

`WorkflowEngine` now calls `(Actor named: #eventStore) unwrap` at use-time — automatically picking up the current pid across restarts — and cross-tree consumers (HTTP handlers, REPL workspaces, tests) can reach supervised actors directly without routing through the supervisor.

### Proxy Semantics

`Class named:` returns a lightweight **name-resolving proxy**. The proxy does not cache a pid; each message send re-resolves the name via the Erlang runtime. This is the key restart-survival property:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
engine := (WorkflowEngine named: #workflowEngine) unwrap
engine runWorkflow: w1    // resolves #workflowEngine, sends to that pid
// (#workflowEngine crashes; the supervisor restarts it under the same name)
engine runWorkflow: w2    // re-resolves #workflowEngine, sends to the NEW pid
```

A few caveats the proxy intentionally does *not* paper over:

- **`watch:then:`, `monitor` and `onExit:` are pid-level** — they watch the *current* pid, not the name. A monitor does not re-arm when the supervisor restarts the process under the same name. A future "watch a name" API can be added separately; for now, prefer `isAlive` polling via the proxy when you need restart-aware liveness.
- **Equality is identity-shape-based.** Two proxies with the same name are equal. A proxy and a direct-pid reference are **not equal**, even if they currently resolve to the same pid — the whole point of a name proxy is to be a *different kind of reference*.
- **`unregister` makes the proxy dead.** After unregistering, further sends through a proxy raise `#no_such_process` even if the underlying actor is still running. Re-register under a new name if you want to keep routing messages through a name-resolving proxy.

### Reserved Names

A static blocklist of OTP-kernel atoms is rejected at registration time, regardless of whether the corresponding process is currently running. Attempting `spawnAs: #logger` or `spawnAs: #kernel_sup` returns `Result error: reserved_name error`.

The reserved set covers:

- OTP kernel and stdlib processes: `application_controller`, `code_server`, `erl_prim_loader`, `erl_signal_server`, `error_logger`, `erts_code_purger`, `file_server_2`, `global_group`, `global_group_check`, `global_name_server`, `inet_db`, `init`, `kernel_refc`, `kernel_safe_sup`, `kernel_sup`, `logger`, `logger_handler_watcher`, `logger_proxy`, `logger_std_h_default`, `logger_sup`, `net_kernel`, `net_sup`, `rex`, `socket_registry`, `standard_error`, `standard_error_sup`, `standard_error_writer`, `user`, `user_drv`, `user_drv_reader`, `user_drv_writer`.
- Any atom prefixed with `beamtalk_` (reserves the namespace for runtime infrastructure).

See `beamtalk_actor_registry:reserved_name/1` in the runtime for the authoritative list and the policy rationale (ADR 0079 §Errors).

### Scope

Registration is local (per-node) by default. `spawnAs: name scope: #global`, `named: name scope: #global` and `SupervisionSpec withName: n scope: #global` register cluster-wide through OTP `global` (ADR 0126). Pluggable `{via, Module, Term}` scopes are not supported.

### BEAM Mapping

| Beamtalk | BEAM |
|----------|------|
| `Class spawnAs: #foo` | `gen_server:start_link({local, foo}, Module, #{})`, then `unlink` |
| `Class spawnWith: args as: #foo` | `gen_server:start_link({local, foo}, Module, args)`, then `unlink` |
| `actor registerAs: #foo` | `erlang:register(foo, Pid)` |
| `actor unregister` | Beamtalk-wrapped idempotent `erlang:unregister(foo)` — Beamtalk catches the `badarg` raw Erlang raises when the name is absent and returns `ok`, so repeated/unnecessary unregisters are safe |
| `Class named: #foo` | `erlang:whereis(foo)` + Beamtalk class check via `'$beamtalk_actor'` process-dict marker |
| `Actor allRegistered` | `erlang:registered/0` filtered by the process-dict marker |
| Proxy send (`proxy foo`) | `gen_server:call(foo, ...)` — name-resolved per send |
| `SupervisionSpec withName:` | Child MFA uses `{beamtalk_actor_registry, spawnAs, [Name, Module, ...]}` so the supervisor re-registers the name on every restart |

---

## Pattern Matching

Smalltalk lacks pattern matching - this is a major ergonomic addition.

### Match Expression

The `match:` keyword message takes a block of pattern arms separated by `;`:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Basic match with literals
x match: [1 -> "one"; 2 -> "two"; _ -> "other"]

// Variable binding in patterns
42 match: [n -> n + 1]
// => 43

// Symbol matching
status match: [#ok -> "success"; #error -> "failure"; _ -> "unknown"]

// String matching
greeting match: ["hello" -> "hi"; _ -> "huh?"]

// Guard clauses with when:
x match: [
  n when: [n > 100] -> "big";
  n when: [n > 10] -> "medium";
  _ -> "small"
]

// Negative number patterns
temp match: [-1 -> "minus one"; 0 -> "zero"; _ -> "other"]

// Match on computed expression
(3 + 4) match: [7 -> "correct"; _ -> "wrong"]

// Array destructuring in match arms (BT-1296)
#[10, 20] match: [
  #[h, t] -> h + t;
  _ -> 0
]
// => 30

// Dict/map destructuring in match arms (BT-1296)
#{#event => "click", #x => 5} match: [
  #{#event => evName} -> evName;
  _ -> "unknown"
]
// => "click"

// `nil` as a map value matches only nil; test for a boolean with `_ :: True`
#{#name => "Ada", #left => nil, #admin => true} match: [
  #{#left => nil, #admin => _ :: True} -> "active admin";
  #{#left => nil} -> "active";
  _ -> "left"
]
// => "active admin"

// Nested array patterns
#[#[1, 2], 3] match: [
  #[#[a, b], c] -> a + b + c;
  _ -> 0
]
// => 6

// Literals inside an array pattern
#["add", 2, #ok] match: [
  #["sub", n, _] -> 0 - n;
  #["add", n, #ok] -> n;
  _ -> 0
]
// => 2

// Constructor patterns (Result ok:/error: only in this release)
(Result ok: 42) match: [
  Result ok: v    -> v;
  Result error: _ -> 0
]
// => 42

// The sub-pattern after `ok:` / `error:` may be a variable, `_`, a literal,
// or a nested tuple `{a, b}` / map `#{#k => v}` pattern (BT-5277). Array
// (`#[...]`) and binary sub-patterns are not supported there. Such a
// sub-pattern does not cover the variant on its own: add `Result ok: _`
// (or `_`) for the values it does not match (BT-5725).
(Result ok: {3, 4}) match: [
  Result ok: {a, b} -> a + b;
  Result ok: _      -> -1;
  Result error: _   -> 0
]
// => 7

// Binary patterns (BT-663; BT-4096, BT-4097, BT-4143)
(Binary fromBytes: #(3, 104, 105, 33, 99)) match: [
  <<n:8, payload:n/binary, rest/binary>> -> payload toBytes;
  _ -> #()
]
// => #(104, 105, 33): a size may be a literal, a variable bound by an
// earlier segment, a parameter/local, or a parenthesized arithmetic
// expression over them (no message sends: bind `p size` to a local first).
(Binary fromBytes: #(10, 9)) match: [
  <<0:1, v:7, rest/binary>> -> v;
  _ -> -1
]
// => 10  // integer literal values match exactly.
(Binary fromBytes: #(234, 7)) match: [
  <<_:3, v:5, rest/bits>> -> v;
  _ -> -1
]
// => 10  // bits/bitstring match possibly-unaligned bits.
(Binary fromBytes: #(234)) match: [
  <<_:3, rest/bits>> -> rest class;
  _ -> nil
]
// => Bitstring  // an unaligned tail is a Bitstring (ADR 0141); use
// bitSize/toBits on it, not the byte protocol. An aligned tail is a Binary.
(Binary fromBytes: #(0, 65)) match: [
  <<c/utf16, rest/binary>> -> c;
  _ -> -1
]
// => 65  // utf16/utf32 decode 2-/4-byte big-endian code units.
(Binary fromBytes: #(18, 52, 7)) match: [
  <<v:2/unit:8, rest/binary>> -> v;
  _ -> -1
]
// => 4660  // unit: multiplies the size — 2 units of 8 bits read 16 bits.
(Binary fromBytes: #(63, 248, 0, 0, 0, 0, 0, 0)) match: [
  <<1.5/float, rest/binary>> -> rest size;
  _ -> -1
]
// => 0  // float literal values match exactly, like integers.
"hi" match: [
  <<"hi", rest/binary>> -> rest size;
  _ -> -1
]
// => 0  // string literal values match exact bytes (UTF-8 for non-ASCII);
// <<$A>> matches byte 65. With a utf type a string matches per
// character instead: <<"hi"/utf16>> matches bytes #(0, 104, 0, 105).

// Binary construction (ADR 0143): the same <<...>> in expression position
// builds a binary, so a built value matches back with the same segments.
payload := Binary fromBytes: #(104, 105)
len := payload size
frame := <<16:8, len:24, payload/binary>>
frame toBytes
// => #(16, 0, 0, 2, 104, 105)
frame match: [
  <<16:8, n:24, rest:n/binary>> -> rest toBytes;
  _ -> #()
]
// => #(104, 105)

// Nil pattern — matches nil exactly (BT-2854, ADR 0107)
value := nil
value match: [
  nil -> "was nil";
  s :: String -> s;
  _ -> "other"
]
// => "was nil"

// Type patterns — bind and test runtime class (BT-2855, ADR 0107)
x := "hello"
x match: [
  nil -> "nil";
  s :: String -> s size;
  n :: Integer -> n + 1;
  _ -> "other"
]
// => 5

// Guard scoped over the type-pattern binding
x := 42
x match: [
  n :: Integer when: [n > 100] -> "big";
  n :: Integer -> "small";
  _ -> "other"
]
// => "small"

// Mixing type patterns with literal and wildcard patterns
x := "hi"
x match: [
  nil -> 0;
  s :: String -> s size;
  _ -> -1
]
// => 2
```

**Binary patterns** match bytes and bits: `<<first:8, _/binary>>` binds the first byte, `<<_:8, rest/binary>>` the tail. A segment is `value`, `value:size`, `value/specifiers`, or `value:size/specifiers`. The specifiers are joined with `-` and name a type, `integer` (the default), `float`, `binary`/`bytes`, `bits`/`bitstring`, `utf8`, `utf16`, or `utf32`, plus `signed`/`unsigned`, `big`/`little`/`native`, and `unit:N` (1 to 256). A size is an integer literal, a variable, or a parenthesized expression. In a pattern, a size must be a guard expression, because the BEAM evaluates it during the match: literals, variables and `+`, `-`, `*` over them. A message send (`body:(p size - 1)/binary`), a field read, or any other operator (`/`, which always answers a float; a comparison; `%`) in a pattern size is a compile error at that expression (BT-5285). The hint says to bind the value to a variable before the match (or, when the size uses a variable bound by the same pattern, to split the match in two): `room := p size - 1`, then `<<pad:8, body:(room - pad)/binary, _tail:pad/binary>>`. A construction size has no such limit (see below). It counts units: the unit is 1 bit for `integer`, `float` and `bits`, and 8 bits for `binary`, so `v:2/unit:8` reads 16 bits and `p:3/binary` reads 3 bytes. Without a size, an integer is 8 bits, a float is 64, and a `binary`/`bits` segment takes the rest. A size may name a variable bound by an earlier segment of the same pattern (`<<n:8, payload:n/binary>>`), a parameter, or a local. A size that names an earlier segment of the *same* binary, or a size expression, is only supported when the binary pattern is the whole arm pattern — match the enclosing value first, then the binary. A binary nested inside a tuple in a `match:` arm is matched after the tuple, so its sizes may name a variable the tuple or an earlier nested binary binds (`{n, <<head:n/binary, _/binary>>}`). Destructuring assignment does not accept nested patterns (an annotated element `x :: T` is not nested). A binary pattern matches a `String` subject by its UTF-8 bytes, whether it is the whole arm pattern or nested inside a tuple (`{#ok, <<71, 69, 84, 32, rest/binary>>}` matches `{#ok, "GET /x"}`); `/binary` segments always bind a `Binary` (BT-4173, BT-4223). A `/bitstring` (`/bits`) segment binds whatever the bits are: a `Binary` when they are a whole number of bytes, otherwise a [`Bitstring`](#bitstring--unaligned-bits) (ADR 0141), which understands only bit-level messages (`bitSize`, `toBits`, `concat:`, `asBinary`). A type pattern `b :: Bitstring` matches exactly the unaligned values; `b :: Binary` never matches one. Every `_` in a pattern is a fresh anonymous variable, so `{#a, _, x, _}` compiles.

**Binary segment values and checks** (BT-4097, BT-4143, BT-4376). Besides a variable or `_`, a segment value may be a literal, which must match exactly:

- An **integer** literal, optionally negative (`<<0:1, v:7>>`, `<<-1:8/signed>>`). An integer literal of any size is accepted (BT-5239): `<<100000000000000000000:72>>` matches a 72-bit bignum, and it warns when it does not fit its segment, as a small value does. In a `float` segment, a bignum a float equals exactly (`100000000000000000000/float`) is folded to that float. A bignum no float equals exactly (`1180591620717411303425/float`, 2^70 + 1) stays an integer: a construction converts it at run time with the BEAM's `float/1` (the result need not be the nearest float, and differs between OTP versions), while a pattern arm never matches and warns, so write the float you mean in a pattern. A size or `unit:` beyond `i64` is a compile error ("binary segment size … is too large").
- A **float** literal (`<<1.5/float>>`). An integer or character literal in a `float` segment is read as a float, as `erlc` does: `<<1/float>>` matches `1.0`.
- A **character** literal, which is its code point (`<<$A>>` matches byte 65; `<<c/utf8>>` binds a code point).
- A **string** literal. With no specifiers it stands for its UTF-8 bytes (`<<"hi", rest/binary>>`; `<<"é">>` matches the two bytes `#(195, 169)`). Here Beamtalk differs from `erlc`, which turns each character into one byte, so in Erlang `<<"é">>` is the single byte 233. With `utf8`, `utf16` or `utf32` the string matches one encoded character at a time (`<<"hi"/utf16>>` matches `#(0, 104, 0, 105)`). Any other type, size, signedness, endianness or unit on a string literal is a compile error, as in `erlc` ("a literal string in a binary pattern must not have a type or a size").

These segment rules are compile errors, with `erlc`'s wording: a negative literal size; a size or `unit:` on a `utf8`/`utf16`/`utf32` segment; a `unit:` without a size on an `integer` or `float` segment (a sizeless `binary` or `bits` segment may take one: `rest/binary-unit:16` matches a tail whose bit length is a multiple of 16); and a `unit:` that conflicts with the one the type implies. `bits`/`bitstring` imply unit 1 and `bytes` implies unit 8, so `x:2/bits-unit:8` is "conflict in unit specification for bit field: '8' and '1'", while `bytes-unit:8` and `binary-unit:N` are accepted.

An arm that can never match is a **warning**, as it is in `erlc`. Examples: a literal that does not fit its segment (`<<300>>` in the default 8 bits, or `<<-1:8>>` in an unsigned segment); an integer literal in a `binary`/`bits` segment; a float literal in a non-`float` segment; and a float size other than 16, 32 or 64 bits (size × unit). A non-ASCII character literal (U+0080 to U+00FF) in an 8-bit integer segment (the default size, or an explicit size × unit of 8 such as `$é:8`) also warns: `<<$é>>` matches the single byte 233 (its code point), not the UTF-8 bytes that `<<"é">>` matches, so write `"é"` or `$é/utf8` instead. To silence one of these warnings, use `@expect`. `--warnings-as-errors` turns them into errors.

**Binary construction** (ADR 0143, BT-4346/4347/4348). `<<...>>` where an expression is expected builds a binary, with the same segment grammar as a binary pattern: `<<v:4, p/binary>>`, `<<s:8/unit:2>>`, `<<1.5/float>>`, `<<$A>>`, `<<"hi">>`, `<<h:16/big-unsigned-integer>>`. A leading `<<` opens a construction; `<<` is not a binary operator, so an infix `a << b` is a parse error. Every pattern example above reads as construction, so build-then-match round-trips:

```beamtalk
v := 4660
<<v:16/little>> toBytes                       // => #(52, 18)
<<-2:16/signed>> toBytes                      // => #(255, 254)
<<1.5:32/float>> toBytes                      // => #(63, 192, 0, 0)
<<"é">> toBytes                               // => #(195, 169)   // UTF-8 bytes
<<"hi"/utf16>> toBytes                        // => #(0, 104, 0, 105)
name := "hé"
<<name/binary>> toBytes                       // => #(104, 195, 169)
<<(name size):8, name/binary>> toBytes        // => #(2, 104, 195, 169)
<<1:3>> class                                 // => Bitstring
(<<7:3, 10:5>> match: [<<f:3, w:5>> -> {f, w}; _ -> nil])   // => {7, 10}
```

- **Segment values.** A segment value is a variable, a literal (integer, optionally negative; float; character; string), or a **parenthesised expression** for anything else: `<<(payload size):16>>`, `<<(a + b):4>>`. A field access or send must be parenthesised too: `<<(self.len):8>>`, since `<<self.len:8>>` is a parse error with a "parenthesize" hint (`name:` lexes as a keyword, so `<<x size:8>>` would read as the send `x size: 8`). Sizes follow the pattern syntax (an integer literal, a variable, or a parenthesised expression), but unlike a pattern size, a construction size may be any expression, sends included: `<<p:(p size - 1)/binary>>` (BT-5285). It is evaluated before the binary is built.
- **Evaluation order.** Segment values and sizes are evaluated left to right, each value before its own size, before the binary is built. An assignment or a send with side effects in one segment is seen by the segments after it: with `t := 0`, `<<t:8, (t := t + 1):8, t:8>>` builds `#(0, 1, 1)`. This holds in actor methods and loops too (`<<(self next):8, (self next):8>>`).
- **String values.** A string literal with no specifiers is its UTF-8 bytes, as in patterns (`<<"é">>` is `#(195, 169)`; in Erlang it would be the single byte 233); with `utf8`/`utf16`/`utf32` it is encoded one character at a time. A `String` held in a variable contributes its UTF-8 bytes in a `binary`/`bytes`/`bits` segment. A type or size on a string *literal* (`<<"hi"/binary>>`) is a **compile error**, "a literal string in a binary construction must not have a type or a size", because it can never build (`erlc` only warns and raises `badarg` at run time). Write `<<"hi">>`, or bind the string to a variable first.
- **Literal checks.** The same checks as patterns, worded for construction. A literal that does not fit its segment warns and is truncated to its low bits, exactly as a variable holding that value would be (`<<(-1):4>>` warns "...is truncated to 15"). A float literal in a non-float segment, an integer literal in a `binary` segment, and a float size other than 16, 32 or 64 bits warn ("binary construction will fail"). The error rows (negative literal size, size or unit on `utf*`, `unit:` without a size on `integer`/`float`, conflicting `unit:`) are errors in both directions.
- **Result type.** Construction always builds bytes, never text: the result is a `Binary` when the total bit size is a multiple of 8 and a [`Bitstring`](#bitstring--unaligned-bits) otherwise (`<<1:3>>`), never a `String` (use `asString` to decode). Statically the type checker answers `Binary` when every segment's size is known and the sum is a multiple of 8 (a `float` segment always counts as whole bytes: it is 16, 32 or 64 bits or fails), `Bitstring` when the known sum is not, and `Bitstring | Binary` when a variable size or a `bits` value leaves alignment unknown. Narrow a union with a `:: Binary` arm: `bin match: [b :: Binary -> b toBytes; _ -> nil]`.
- **Run-time failures.** A value of the wrong kind for its segment (a non-integer in an `integer` segment, a non-binary in a `binary` segment), a negative or non-integer variable size, or a `binary` size larger than the value raises the BEAM's `badarg`, which surfaces as an `argument_error` `#beamtalk_error{}` whose message names the segment's 1-based position in the source, its type and the offending value (`<<16:8, v/binary>>` with `v := 1`: `binary construction: segment 2 of type 'binary': expected a binary but got: 1`). A string literal counts as one segment, however many bytes it builds. A scalar value (number, Symbol, `nil`/`true`/`false`, String, Binary) shows as its `printString`, cut to its first 32 bytes; a collection, Value Object or other compound value shows as its depth-limited Erlang term (`[1,2]`), so the error path never runs a user `printString`; a value whose class overrides `printString` shows none of its fields, as `Tok(...)` or, inside another value, `{'Tok','...'}`. `details` records `segment`, `segment_type`, `failure` (`#type` for a value of the wrong kind, `#size` for a bad size, or OTP's other reasons such as `#short` and `#unit`) and `value` (the offending size for a `#size` failure, the segment value otherwise). A construction the BEAM compiler can already see will fail (e.g. a size bound to `0 - 1` or to `#(-1) first`) raises the plain "invalid argument" instead.

**An arm body is an expression, not a block.** `pattern -> [ ... ]` answers the block as a value and does **not** run its statements: `1 match: [1 -> [2 + 3]; _ -> [0]]` answers a `Block`, not `5`. A zero-parameter block body alongside non-block arms warns (`MatchArmBlock`: "this `match:` arm answers a Block without running it"); a match whose every arm is a block literal is read as an intentional dispatch table and stays silent. In an actor or `Server` method, such a block that writes a field or sends to `self` (`#tick -> [self.count := self.count + 1]`) is additionally a compile error. For an arm that needs several statements, call a method (`#tick -> self tick`), or evaluate the block in place (`#tick -> [ ... ] value`). A single field write can be the arm itself (`{#tick, n} -> self.count := self.count + n`). Suppress a deliberate block-valued arm with `@expect match_arm_block`, or the whole package with `match-arm-block = "off"` under `[diagnostics]`.

**A name first assigned in an arm is local to the match.** An arm body is not a
block, so a name that was not bound before the `match:` and is assigned inside
an arm does not exist after it: `x match: [#a -> zz := 1; _ -> 0]` warns
(`Assignment to `zz` inside a match arm has no effect`) and `--warnings-as-errors`
rejects it. An arm that assigns a local bound before the match threads the write
back (see What Works and What Doesn't). Bind the match's answer instead:
`timeout := value match: [...]`.

**Type patterns** test the runtime class of the scrutinee and bind the value to the named variable, narrowed to that class. Subsequent arms see the scrutinee type narrowed by difference (e.g. after a `s :: String` arm, the remaining arms see the type minus `String`). The same holds for `nil`, a symbol or a type pattern inside a tuple pattern, where the other elements match anything: with `pair :: Tuple(Symbol, String | Nil)`, an arm `{e, path}` after `{_, nil}` binds `path` as a `String`. An arm with a `when:` guard narrows nothing, and neither does one where two elements decide (`{#a, nil}` lets `{#b, nil}` through).

**Supported classes (ADR 0107):** a class without subclasses is tested for its exact class. Supported classes: `String`, `Integer`, `Float`, `List`, `Dictionary`, `Boolean` (uses the `is_boolean/1` BIF; `True`/`False` use exact atom guards — all three are stdlib primitives tested by a BIF/atom guard rather than a user-class hierarchy check), `True`, `False`, `Symbol`, `Nil`, `UndefinedObject`, `Block`, `Pid`, `Reference`, `Port`, `Bitstring` (ADR 0141: `is_bitstring` and not `is_binary`, so it never matches a `Binary`), user-defined `Value` subclasses, `Actor` subclasses, and `Supervisor`/`DynamicSupervisor` subclasses (BT-2870).

**Classes with subclasses (ADR 0107 Phase B, BT-4319):** `binding :: Shape` where `Shape` has subclasses `Circle`/`Square` matches per `isKindOf:` — instances of `Shape` and of every subclass match, and the binding is narrowed to `Shape`. The arm looks the value's class up in the live class table at run time, so subclasses declared in other files or added by hot reload are matched too. Abstract classes work the same way. Put the most specific arm first; an arm for a subclass after its base class's arm is unreachable. This is how to dispatch over an exception hierarchy:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
ex match: [
  h :: HTTPError -> self protocolError: h;       // also HTTPError414, …
  t :: TransportError -> self protocolError: t;
  _ -> self internalError: ex
]
```

Two things to know. A class with no visible subclass tests its exact class first and, only for an instance of a different user class, falls back to the same runtime lookup — so a subclass declared in another package or loaded later by hot reload still matches, without changing the arm. And `when:` guards stay comparison/arithmetic-only (they compile to BEAM guards): a guard may hold only literals, variables, parentheses and the operators `>`, `<`, `>=`, `<=`, `=:=`, `/=`, `=/=`, `+`, `-`, `*`, `/`. A guard that sends any other message, such as `_ when: [e isKindOf: HTTPError] -> …` or `m when: [m type =:= "broadcast"] -> …`, is a compile error that points at the send; use the type pattern, test inside the arm body, or bind the value before `match:`. An `abstract` class with no subclass visible to the compiling package is still rejected ("is abstract; type patterns require a concrete subclass"), even if its concrete subclasses live in a downstream package.

**`Binary` was the first subclass-aware pattern (BT-4228).** `Binary` is `sealed` and `String` is its only subclass, so `b :: Binary` is accepted and compiles to a closed, constant-time *subclass-aware* test: it matches a bare binary (valid UTF-8 or not) **or** a `String`, agreeing with `isKindOf: Binary`. To tell bytes from text, put the `String` arm first:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
value match: [
  s :: String -> #text;
  b :: Binary -> #bytes;   // only bare binaries reach here
  _ -> #other
]
```

For exhaustiveness checking, a `b :: Binary` arm covers a `String` member of the scrutinee type, but a `Binary` member is not treated as a closed leaf (so `matchExhaustive:` over a `Binary | Nil` scrutinee cannot be proven; use `match:`).

**Type patterns nest, and `_ :: T` binds nothing (BT-5294).** `x :: T` is a sub-pattern of a tuple, map, `Result ok:`/`error:` constructor, or array pattern, so "a pair whose second element is an `Integer`" is one arm: `info match: [{_, port :: Integer} -> port; _ -> 0]`, `r match: [Result ok: n :: Integer -> n; _ -> 0]`, `#[h :: Integer, t]`. `_ :: T` tests the class without naming the value: `error match: [_ :: ExitError -> #exit; _ -> #error]`. In a `match:` arm a nested test is the same runtime class test as a top-level `x :: T` (in a `:=` destructuring, `x :: T` stays an unchecked annotation, BT-5284). The shape (tuple size, constructor tag, map keys) matches first; then each type test runs in source order, left to right; then the arm's `when:` guard runs with every binding in scope (the type checker narrows each nested `x :: T` to `T` inside the arm, like a top-level `x :: T` arm, BT-5332), so a guard such as `n > 5` never sees a value the type test rejected. Where the scrutinee's type at a nested position is known (tuple element, map-shape value, `Result ok:`/`error:` payload), the binding is the intersection of that type and `T`, so `{#ok, l :: List}` over a `Tuple(Symbol, List(Integer))` binds `List(Integer)` (BT-5336); an unknown or `Object` position, or one disjoint from `T`, binds the bare `T` (an `Object` pattern stays unchecked). A miss at any step falls through to the next arm. It nests in a `#( ... )` list pattern too, element or tail: `#(n :: Integer | rest)` (BT-5301). Not supported: a type pattern in a pattern that also nests a binary pattern, or as a `nil`/`true`/`false` annotation.

Four runtime-representation nuances (see ADR 0107 Implementation for the full codegen rationale):
- **`Supervisor`/`DynamicSupervisor` subclasses use a distinct runtime shape.** A live supervisor reference is a 4-tuple tagged `'beamtalk_supervisor'` (not `'beamtalk_object'` like Actor subclasses, and not a tagged map like Value subclasses). `x :: MySupervisorSubclass` compiles to a tuple-tag check accepting `'beamtalk_supervisor'` at `element(1)` before comparing `element(2)` against the class name (BT-2870).
- **`Character` is not a supported type pattern.** It compiles to a plain Erlang integer with no runtime tag distinguishing it from `Integer`, so `x :: Character` could never be told apart from `x :: Integer` at runtime — use `x :: Integer` instead.
- **Static-only handle classes warn in type patterns (BT-4797).** `EtsTid`, `IoDevice` and `ZlibStream` exist only statically (BT-4717, BT-4774): no run-time value is ever tagged with them, so `x :: EtsTid` can never match. A type-pattern arm naming one of these classes draws an advisory warning. Use `_` or match the underlying representation instead. `isKindOf:` sends are not flagged.
- **`Dictionary` has no `'$beamtalk_class'` tag** — it's a bare Erlang map, unlike tagged `Value`/sealed-class instances (which are also maps, but with a class tag). `x :: Dictionary` is fully supported, but compiles to a different check shape under the hood (a nested map-key test) so it doesn't false-positive on every other map-backed value.
- **A `Symbol` type pattern excludes `nil` and booleans.** `nil`, `true`/`false`, and symbols are all plain Erlang atoms with no distinguishing runtime tag, so `nil match: [s :: Symbol -> ...]` does **not** match, and a `Symbol` arm can never accidentally shadow a `nil ->` or `b :: Boolean` arm regardless of arm order.
- **Bare `true`/`false` are not valid patterns.** Unlike `nil`, `true`/`false` are not reserved pattern keywords — a bare `true ->` arm would otherwise silently parse as a variable binding (`Pattern::Variable`) that matches *any* value, not a boolean-literal test, and — tried first in arm order — would always win. This is rejected with a compile-time diagnostic (BT-2883); use `x :: True` / `x :: False` (exact literal) or `x :: Boolean` (either) instead.
- **Constructor pattern keyword bindings (`Result ok: v`) apply the same `nil`/`true`/`false` rules, but the `true`/`false` fix-it differs.** `Result ok: nil` tests the wrapped value is nil (`Pattern::Nil`), same as top-level `nil`. `Result ok: true`/`Result ok: false` are rejected with a compile-time diagnostic (BT-2884), same as top-level bare `true`/`false` — and the diagnostic points at binding a variable and testing it in a guard clause: `Result ok: v when: [v =:= true]` / `Result ok: v when: [v =:= false]` (the type pattern `Result ok: b :: True` works too, BT-5294).
- **The same rules hold inside a pattern (BT-7319).** As the value of a map pattern, or as an element of a tuple, array or list pattern, `nil` matches only `nil`, and a bare `true`/`false` is the same compile error as for a whole arm: write `#{#open => _ :: True}` or `#{#open => x :: True}`. A binary segment is never `nil` or a boolean, so all three are an error there.
- **A destructuring assignment does not test for `nil` or a boolean.** `nil`, `true` or `false` as a map value, an element or a `...rest` name on the left of `:=` is a compile error (`'nil' cannot be a variable in a destructuring assignment`), and `x :: True` there is a trusted annotation, not a test (BT-5284). Bind a variable and compare it, or use a `match:` arm. The one exception is `nil` anywhere in a list pattern with a tail, such as `#(nil | t) := xs` or `#({nil, x} | t) := xs`, which matches as an arm does.

**Supported pattern types:**

| Pattern | Example | Description |
|---------|---------|-------------|
| Wildcard | `_` | Matches anything |
| Literal integer | `42` | Exact integer match |
| Literal float | `3.14` | Exact float match |
| Literal string | `"hello"` | Exact string match |
| Literal symbol | `#ok` | Exact symbol match |
| Literal character | `$a` | Exact character match |
| Negative number | `-1` | Negative integer/float match |
| Variable | `x` | Binds matched value to name |
| Tuple | `{a, b}` | Destructure tuple in assignment and match arms (`{a, b}` is also a tuple literal expression — see Tuple Literals). A whole-arm or destructure tuple pattern does not match an actor reference, `String` or supervisor handle of its size, like `x :: Tuple` |
| Array | `#[a, b]` | Match and destructure an Array by exact size (in `:=`, a List of that size too, BT-5831); nested arrays supported; in a `match:` arm an element is a variable, `_`, a literal or `nil`, a type pattern (`x :: T`; `_ :: True` for a boolean) or an array pattern, and a tuple, list, map, binary or constructor pattern there is a compile error (bind the element and match it in the arm's body); element names must be distinct in destructuring (BT-5052) |
| List | `#()`, `#(a, b)`, `#(h \| t)`, `#(a, b \| rest)` | Match a List: without `\|`, exactly that many elements; with it, at least that many, the tail binding the rest. Elements and tail are full patterns, so lists nest (`#(a \| #(b \| t))`). See [List Patterns](#list-patterns-bt-5301) (BT-5301) |
| Array rest | `#[a, ...rest]`, `#(a, ..._)` | Destructure at least the first elements, bind remaining to a sub-sequence of the source's kind: an Array source gives an Array, a List source a List (destructuring assignment only); the rest name must not repeat an element name (BT-5050) |
| Dict/Map | `#{#k => v}`, `#{?#k => v}`, `#{?"k" => v = 0}` | Match a Dictionary containing key `#k`, bind value to `v`; partial match (other keys ignored). A value is a variable, `_`, `x :: T`, or in an arm a literal, `nil` or, for a required key, [another map pattern](#maps-inside-maps-adr-0173) (ADR 0173). A `?` key is optional: absent binds `nil` or the `= literal` default. See [Optional Map Keys](#optional-map-keys-adr-0155) (ADR 0155) |
| Constructor | `Result ok: v` | Match sealed type by constructor (Phase 1: Result only) |
| Binary | `<<n:8, payload:n/binary>>` | Match bytes/bits; sizes may name earlier segments, params/locals, or parenthesized exprs; `bits` for unaligned tails; `utf8`/`utf16`/`utf32` and `unit:N`; integer, float, character and string literal values; a misfit literal warns (BT-663, BT-4096, BT-4097, BT-4143, BT-4376) |
| Nil | `nil` | Matches `nil` exactly; narrows subsequent arms to exclude `Nil` (BT-2854, ADR 0107) |
| Type | `x :: String` | Bind `x` and test runtime class; `x` is narrowed to the named class in the arm body and guard. A class with subclasses matches its subclasses' instances too (`isKindOf:` semantics, BT-4319); a class without subclasses matches exactly that class; sealed `Binary` is subclass-aware — see restrictions below (BT-2855, ADR 0107) |

**Exhaustiveness checking (BT-1299):** `match:` on a sealed type with constructor patterns must cover all known variants or include a wildcard `_` arm, or the compiler emits an error:

<!-- btskip: does not run as written: Non-exhaustive match: on sealed type 'Result' — missing arm: error:. -->
```beamtalk
// Compile error: missing error: arm
r match: [Result ok: v -> v + 1]

// Fine: all variants covered
r match: [Result ok: v -> v + 1; Result error: _ -> 0]

// Fine: wildcard suppresses the check
r match: [Result ok: v -> v + 1; _ -> 0]

// Compile error: `ok: 0` leaves every other `ok:` value unmatched
r match: [Result ok: 0 -> #zero; Result error: _ -> #failed]
```

An arm covers a variant only when its nested pattern matches every value of that variant (BT-5725): a variable or `_` does; a literal, tuple, map or nested constructor (`Result ok: 0`, `Result ok: {a, b}`) does not, so the variant still needs an arm such as `Result ok: v`. A type pattern (`Result ok: n :: Integer`) covers the variant only when the scrutinee's type already guarantees it — `r :: Result(Integer, Error)`, or a payload type that is a subclass (or a union of subclasses) of the pattern's class. Over an untyped scrutinee it is the same compile error, naming the variant and the type pattern.

**Advisory singleton-union exhaustiveness (BT-2745, ADR 0102):** when the type checker knows a `match:` scrutinee is a closed union of `#symbol` singletons, it emits a **warning** (never an error) for any uncovered members:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// direction :: #north | #south | #east | #west
direction match: [
  #north -> 0;
  #south -> 180;
  #east  -> 90
]
// ⚠ Warning: non-exhaustive match: `#west` is not handled (residual type: `#west`)
```

This check is advisory — it fires only when the scrutinee type is a union of pure `#symbol` singletons (not `Dynamic`, open `Symbol`, or mixed unions). An unguarded `_ ->` wildcard silences the warning; guarded arms do not count as coverage.

**Asserted exhaustiveness — `matchExhaustive:` (BT-2763, ADR 0106):** `matchExhaustive:` is an opt-in, stricter variant of `match:` that *asserts* exhaustiveness. It parses identically to `match:` (same patterns, guards, and destructuring), but the check runs at **error** severity instead of warning:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// direction :: #north | #south | #east | #west

// Compile error: matchExhaustive: proves this is NOT exhaustive
direction matchExhaustive: [
  #north -> 0;
  #south -> 180;
  #east  -> 90
]
// ⛔ Error: non-exhaustive matchExhaustive: `#west` is not handled (residual type: `#west`)

// Fine: all four members covered — silent, no diagnostic
direction matchExhaustive: [
  #north -> 0;
  #south -> 180;
  #east  -> 90;
  #west  -> 270
]

// Fine: an unguarded wildcard is still full coverage
direction matchExhaustive: [
  #north -> 0;
  _      -> -1
]
```

If the scrutinee's type is **not** a closed union of `#symbol` singletons (`Dynamic`, a bare/open `Symbol`, or a mixed union), nor a closed `Known | Nil` union (or small closed union of concrete leaf classes; when every arm is a `nil`, `Type`, `_` or variable pattern, whatever their type arguments: an `l :: List` arm covers `List(Integer)`) covered by `nil`/`Type` patterns (ADR 0107), `matchExhaustive:` cannot verify the assertion and fails loudly rather than staying silent:

<!-- btskip: does not run as written: cannot verify 'matchExhaustive:' is exhaustive — scrutinee type 'Dynam -->
```beamtalk
x matchExhaustive: [#ok -> 1; _ -> 0]
// ⛔ Error: cannot verify `matchExhaustive:` is exhaustive — scrutinee type
//    `Dynamic` is not a closed union of symbol singletons, `nil`, or
//    concrete leaf classes, nor a `List` or `Result`
```

**`Result` is a closed pair (BT-5278).** A `Result(T, E)` scrutinee is accepted when the arms are `Result ok:` / `Result error:` constructor patterns: `ok:` and `error:` are the two variants, exactly as for plain `match:`. A missing variant is the usual compile error (`Non-exhaustive match: on sealed type \`Result\``), an arm after both variants are covered is flagged as unreachable, and a variant matched only by a refutable nested pattern (`Result ok: {a, b}`, or a type pattern that `T`/`E` does not guarantee) is an error because the checker cannot prove it total — add `Result ok: v` or a `_` arm. The same rule applies to plain `match:` (see Exhaustiveness checking above):

<!-- btskip: does not run as written: cannot verify 'matchExhaustive:' is exhaustive — scrutinee type 'Dynam -->
```beamtalk
r matchExhaustive: [
  Result ok: v    -> v;
  Result error: _ -> 0
]
```

Plain `match:`'s advisory warning behaviour is unchanged by `matchExhaustive:` — the two checks are independent, and only the keyword you write selects between them.

**Guard expressions** support: `>`, `<`, `>=`, `<=`, `=:=`, `=/=`, `/=`, `+`, `-`, `*`, `/`

A guard cannot send a message, and a guard that cannot be evaluated is false: the arm falls through to the next one, as when `n + 1` meets a non-number. An ordering guard (`<`, `>`, `<=`, `>=`) answers only where the same comparison outside a guard answers. It compares two numbers (a `Character` is a codepoint, so `$a < 98` holds), two `String`s, or two `Symbol`s. Any other pair raises outside a guard (`nil > 5`, `"a" < 5`, `#a < "a"`, a list or a tuple), so the arm falls through instead of ordering by the BEAM's term order (BT-5355). A guard never sends a message, so it differs from a body in two places, just as `+` does: a value type's own `<` (`Duration`, `DateTime`, a user `Value`) is not sent, and a number on the left does not send the argument its reflected hook (`lessThanFromNumber:` …). Such a guard falls through; compare those values in the arm body.

The type checker warns "this guard never matches" (BT-5362) when an operand's static type can never be a number, `String` or `Symbol` (for example a `Duration` or a `Boolean`), or when the two operands are of different orderable kinds (`Integer < String`). `Dynamic` and wider types such as `Object` stay silent.

```beamtalk
nil match: [n when: [n > 5] -> #big; _ -> #other]        // => #other
{"b", "a"} match: [{a, b} when: [a > b] -> #desc; _ -> #other]   // => #desc
{1, #x} match: [{a, b} when: [a < b] -> #asc; _ -> #other]       // => #other
```

### Destructuring in Match Arms

Pattern matching can bind variables in match arms:

```beamtalk
// Variable captures the matched value
42 match: [x -> x + 1]
// => 43

// Variable binding with guard
10 match: [x when: [x > 100] -> "big"; x when: [x > 5] -> "medium"; _ -> "small"]
// => "medium"

// Tuple destructuring in match arms
t := {#ok, 42}
t match: [{#ok, v} -> v; {#error, _} -> 0]
// => 42
```

**Destructured locals are typed (BT-4487):** in a destructuring assignment, a plain-variable element of a tuple pattern takes the type of the matching position of a `Tuple(A, B)` right-hand side, the same as `t at: i` with a literal index. An `Object`, `Dynamic` or unresolved-generic position stays `Dynamic`. A right-hand side that is not a same-arity tuple (a bare `Tuple`, a different arity, a mixed union) binds `Dynamic`. A narrower declared type than the position can prove draws the usual type-mismatch warning, so narrow first with `isKindOf:`.

**Annotated elements (BT-5284):** a tuple, array or map destructuring element may carry `name :: Type`, the same `::` form as the match-arm type pattern: `{_, sid :: Integer, es :: Boolean} := frame`, `#[a :: Integer, b] := xs`, `#{#id => i :: Integer} := m`. Here the annotation is the declared type of the local, trusted exactly like `x :: T := expr`: it is not a runtime class test (a match arm's `x :: T` is), so a value of another class still binds. A tuple position whose type is known and clashes with the annotation draws the usual assignment type-mismatch warning. A `#( ... )` list destructure takes them too (`#(n :: Integer | t) := xs`, `#(a :: Integer, b) := xs`, BT-5301). Annotations on a `...rest` element are not supported.

**One length rule for `:=` and `match:` (BT-5831):** a tuple, array or list pattern needs exactly as many elements as it names, in a destructuring assignment exactly as in a `match:` arm. `{a, b} := t`, `#[a, b] := xs` and `#(a, b) := xs` each need exactly two elements. To keep a prefix, end the pattern with a rest element: `#(a, b, ...rest) := xs` binds the remainder, and `#(a, b, ..._) := xs` discards it; either needs at least two elements. When the right-hand side's length is known at compile time (a tuple, list or array literal without a spread, or a `Tuple(A, B, C)` type), a mismatch is a compile error (`Destructuring pattern needs exactly 2 elements, but the value has 3`). Otherwise it raises `#pattern_mismatch` at runtime, before any element is bound. The kind of value is checked the same way (BT-5843): a tuple pattern reads a Tuple, a positional `#[...]`/`#(...)` pattern a List or an Array, and a cons or empty `#(...)` pattern a List. A literal of another kind is a compile error (`#(a, b) := {1, 2}` reports `Destructuring pattern reads a List or an Array, but the value is a Tuple`). A value whose type is `Tuple`, `List` or `Array` (or a union of one of those with `Nil`) of another kind draws a warning in category `type` instead, because a declared type is trusted, not tested: a caller may still pass a value of the kind the pattern reads. A value of unknown type is checked at runtime.

**Pattern failures (BT-3943):** a destructuring assignment whose tuple size, literal slot, array or list length does not match, and a `match:` with no matching arm, raise a structured `#pattern_mismatch` error (class `RuntimeError`, the offending value in the error details). A map destructure with a missing key raises `#key_error` instead.

```beamtalk
[{#ok, _v} := {#error, 42}] on: Error do: [:e | e kind]
// => #pattern_mismatch
```

### Maps Inside Maps (ADR 0173)

In a `match:` arm, the value of a required key may itself be a map pattern, to
any depth. The arm matches only if every level does, and a value on the way that
is `nil`, or not a map, is a miss like any other:

```beamtalk
pull := #{"head" => #{"sha" => "c1", "repo" => nil}}
pull match: [#{"head" => #{"sha" => sha :: String}} -> sha; _ -> "none"]
// => "c1"
pull match: [#{"head" => #{"repo" => #{"full_name" => name}}} -> name; _ -> "none"]
// => "none"
```

What has to be there together goes into one pattern. What may be missing by
itself gets a `match:` of its own, as above, where the missing `repo` doesn't
cost the `sha`.

- **Other keys are ignored** at every level, so `#{"head" => #{}}` matches any map
  under `"head"`, not only an empty one.
- **Type tests run after the whole shape has matched**, in source order, and then
  the `when:` guard, which sees the variables of every level.
- **Only a map may stand there.** For a list, tuple, array or `Result ok:` as the
  value, bind the value and match it in the arm's body.
- **Not in `:=`.** Take the inner map apart in a second statement:
  `#{"head" => head} := pull`, then `#{"sha" => sha} := head`.
- **An optional key** may stand beside a nested map, but not inside one, and its
  own value can't be a map pattern. See the next section.

### Optional Map Keys (ADR 0155)

A map-pattern key marked with a leading `?` is optional. When the key is absent,
the pattern still matches and binds `nil`, or the default written after the
value as `= literal`. This works for symbol and string keys alike, in `match:`
arms and in destructuring, and uses the same `?` that marks an optional key in a
[shape type](ADR/0147-map-shape-types.md):

```beamtalk
#{#host => host, ?#port => port = 80, ?#path => path} := #{#host => "a"}
port
// => 80
path
// => nil

#{"id" => 1} match: [
  #{"id" => id, ?"priority" => p :: Integer} -> {id, p};
  _ -> #nomatch
]
// => {1, nil}
```

- **Optional means absent, not nil.** A key that is present binds its value,
  even `nil`. The default replaces only a missing key, as `at:ifAbsent:` does.
- **A type test runs only on a present value.** In a `match:` arm,
  `?"n" => n :: Integer` matches when the key is absent (`n` is `nil`, or the
  default) or holds an `Integer`. A present value of another class, `nil`
  included, falls through to the next arm. In a destructure, `x :: T` stays a
  trusted annotation (BT-5284), as for a required key.
- **Destructuring never raises on an optional key.** A missing *required* key
  still raises `#key_error`.
- **The value must be a `Dictionary`.** A pattern with an optional key does not
  match a value object, an array, or any other tagged map. A destructure of one
  raises `#pattern_mismatch`.
- **A default is a scalar constant:** a number (negative too), string, symbol,
  character, `nil`, `true`, `false`, `#()` or `#{}`. For a computed default,
  bind the key without one and use `ifNil:`.
- **The value of an optional key** is a variable, `x :: T` or `_ :: T`. A literal,
  `nil` or a map pattern as its value is a compile error, and `?#k => _` warns that it has no effect.
- **Top level only.** An optional key may appear only in a map pattern that is
  the whole arm pattern or the whole destructuring target. In a map nested
  inside a map, tuple, list or `Result ok:` pattern it is a compile error.
- A key cannot be both required and optional in one pattern.

A whole-arm map pattern with only required keys, and a destructure, also accept
a `Value` that has those fields. A field added by a
[hot reload](beamtalk-tooling.md#values-built-before-a-reload) after the
instance was built has its default.

**Types.** An optional binding has the type a required binding would have,
joined with `Nil`, or with the default's type when there is one. Over
`#{?#port => Integer}`, `?#port => p` binds `Integer | Nil` and
`?#port => p = 80` binds `Integer`. Over an untyped `Dictionary` the binding
stays `Dynamic`, but `?"n" => n :: Integer` binds `Integer | Nil` (or `Integer`
with a fitting default). A default that does not fit the `:: T` warns. An
optional key that no closed shape names is always absent, and warns.

**Lowering.** Required keys stay in the native Erlang map pattern. An optional
key is one `maps:get/3` with its constant default, or one `maps:find/2` when it
carries a type test. No closure is built and nothing is dispatched, so a pattern
costs less than the equivalent `at:ifAbsent:` lookups.

### One Value by Its Path (BT-7323)

To read one value out of nested data, send `atPath:ifAbsent:` instead of matching.
The path is a list of keys, one below the other:

```beamtalk
pull := #{"head" => #{"sha" => "4a81", "repo" => nil}, "labels" => #("bug", "ui")}
pull atPath: #("head", "sha") ifAbsent: [""]
// => "4a81"
pull atPath: #("base", "sha") ifAbsent: [""]
// => ""
pull atPath: #("head", "repo", "full_name") ifAbsent: [""]
// => ""
pull atPath: #("head", "repo") ifAbsent: [""]
// => nil
pull atPath: #("labels", 2) ifAbsent: [""]
// => "ui"
```

- `Dictionary` and `List` understand it, and the path goes through both. In a
  `List` an Integer is an index from 1, as for `at:`.
- **Absent** is a key or index that isn't there, and any value on the way that is
  neither a `Dictionary` nor a `List`: `nil`, a String, an `Array`, a value object.
- **The last value is answered as it is**, also when it is `nil`, as
  `at:ifAbsent:` does.
- An empty path answers the receiver. For the value or `nil`, write `ifAbsent: [nil]`.
- The block can't assign a local of the enclosing method, unlike the one of
  `at:ifAbsent:`: assign what the send answers.
- **Type:** along a path written as a list literal, the checker follows the
  receiver's type (a [shape](ADR/0147-map-shape-types.md), `Dictionary(K, V)`,
  `List(E)`, `JsonValue`) and adds the type of the block. Any other path, or a
  receiver whose type doesn't say what it holds, answers `Dynamic`. A Symbol key
  that a closed shape doesn't have draws the same warning as in `at:ifAbsent:`; a
  key of another kind, such as a String, is absent without a warning. A receiver
  that is itself a union (`Dictionary(K, V) | Nil`) isn't followed and answers
  `Dynamic`: test it for `nil` first. A union further down the path is followed.

Use a path for one value. Use a map pattern for parts that belong together, or when
what is inside chooses the arm.

### List Patterns (BT-5301)

`#( ... )` is a pattern as well as a literal: the pattern form of the list literal and of its
cons form `#(head | tail)` ([List Cons Literal](#list-cons-literal), ADR 0012). It matches a
`List` (an Erlang list) and nothing else: not an Array, a Tuple, a String or `nil`.

| Pattern | Matches |
|---------|---------|
| `#()` | the empty list |
| `#(a)`, `#(a, b)` | a list of exactly one, two, ... elements |
| `#(h \| t)` | a list of at least one element; `t` is the rest (possibly `#()`) |
| `#(a, b \| rest)` | a list of at least two elements |

Elements and the tail are full patterns: literals, tuples, maps, nested lists
(`#(a | #(b | t))`, `#(#(x, y) | _)`) and `x :: T`.

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
pairUp: xs acc: acc =>
  xs match: [
    #() -> acc reversed;
    #(a) -> (acc addFirst: {a}) reversed;
    #(a, b | rest) -> self pairUp: rest acc: (acc addFirst: {a, b})
  ]

sum: xs :: List(Integer) -> Integer =>
  xs matchExhaustive: [
    #() -> 0;
    #(h | t) -> h + (self sum: t)
  ]
```

Over a `List(T)` scrutinee an element binds `T` and a tail binds `List(T)`. In a `match:` arm a
nested `x :: T` is a runtime class test, like any nested type pattern (BT-5294).

**Exhaustiveness.** `matchExhaustive:` over a `List` scrutinee proves the arms cover every
length: `#()` plus `#(h | t)` is exhaustive, and so is `#()`, `#(a)`, `#(a, b | rest)`. Only an
unguarded arm whose elements are all variables or `_` counts; a missing shape is a compile
error that names it (`` `#()` ``, `` `#(_)` ``, `` `#(_, _ | _)` ``), and an arm after full
coverage warns as unreachable.

**Destructuring.** A cons or empty pattern on the left of `:=` matches the same way and raises
`#pattern_mismatch` when the value is not a list of that shape:

```beamtalk
#(h | t) := #(10, 20, 30)      // h = 10, t = #(20, 30)
#(a | #(b | t)) := #(4, 5, 6)  // a = 4, b = 5, t = #(6)
xs := #()
#(h | t) := xs  // => ERROR: pattern_mismatch
```

A fixed-length `#(a, b) := xs` needs exactly two elements, annotated or not, the same as a
`match:` arm (BT-5831). Unlike a cons pattern it reads a List or an Array (`#(a, b) := #[1, 2]`
binds both); any other value raises `#pattern_mismatch`. To keep a prefix, end it in `...rest` or
`..._` (`#(a :: Integer, ...rest) := xs`). As elsewhere in destructuring, `x :: T` is a trusted
annotation, not a runtime test (BT-5284). A cons or empty destructure may nest tuple, list and map
patterns; an array, binary or constructor pattern inside one is a compile error (match the
value with `match:` instead). The positional form takes no nested patterns, like `#[a, b] :=`.
In a `match:` arm a list pattern takes its tail with `|`; `...rest` there is rejected.

### Rest Patterns in Destructuring (BT-1251)

The `...identifier` syntax in array destructuring captures remaining elements:

```beamtalk
#[first, ...rest] := #[1, 2, 3, 4, 5]
// first = 1, rest = #[2, 3, 4, 5]

#[a, b, ...tail] := #[10, 20, 30, 40]
// a = 10, b = 20, tail = #[30, 40]

#[...all] := #[1, 2, 3]
// all = #[1, 2, 3]

#[head, ..._] := #[1, 2, 3]
// head = 1 (rest discarded)
```

The rest element must be the last in the pattern. Rest patterns are supported in destructuring assignment only — they are not yet supported in `match:` arms.

**Rest over a List (BT-5346).** `...rest` slices the value it destructures and keeps its kind: an Array gives an Array, a List gives a List. This holds for both `#[...]` and `#(...)` patterns, so the pattern brackets do not decide the result.

```beamtalk
#(a, ...rest) := #(1, 2, 3)    // a = 1, rest = #(2, 3)
#(a, ...rest) := #[1, 2, 3]    // a = 1, rest = #[2, 3]
#[a, ...rest] := #(1, 2, 3)    // a = 1, rest = #(2, 3)
#(a, b, ...rest) := #(1, 2)    // rest = #()
```

A rest pattern needs at least as many elements as the slots before `...`; a shorter source raises `#pattern_mismatch` (a literal one is a compile error). A source that is neither a List nor an Array (`#(...rest) := 42`) raises `#pattern_mismatch` too (BT-5831). Without a rest element the pattern needs an exact length, see [Destructuring in Match Arms](#destructuring-in-match-arms) (BT-5831).

**Duplicate names in destructuring patterns (BT-5052, BT-5050).** Every element and rest name in a destructuring array pattern must be distinct. `#[a, a] := #[1, 2]` and `#[a, ...a] := #[1, 2, 3]` are compile errors ("Variable 'a' is bound multiple times in pattern"). Nested arrays are covered: `#[a, #[b, a]] := ...` is also an error. `match:` arms are unaffected — `#[a, a] -> ...` still matches only when both elements are equal.

> **Note:** Tuple destructuring works in both assignment (`{x, y} := expr`) and `match:` arms. A tuple pattern may end with a trailing comma (`{x, y,} := expr`), like the tuple literal it mirrors. `collect:` with pattern blocks is not yet supported.

### Value of a Destructuring Assignment (BT-3889)

A destructuring assignment evaluates to its right-hand side, as `x := expr` evaluates to `expr`. Destructuring is a statement, so this is the value of a body whose last statement it is: a method (class, value-type and actor methods alike), a block, a conditional arm, a protected block (`on:do:`, `ensure:`), and the element, accumulator or key a `collect:`, `inject:into:` or `groupBy:` body answers:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
swap => {a, b} := self pair       // answers the pair, not nil

#(1, 3) collect: [:x | #(_a, _b) := #(x, 2)]
// => #(#(1, 2), #(3, 2))
```

A destructure that ends a predicate block (`select:`, `detect:`, `allSatisfy:` and the like) passes its right-hand side, a list, tuple or map, as the predicate, so it raises like any other non-boolean predicate. A `groupBy:` is a fold like `collect:` ([BT-3897](https://linear.app/beamtalk/issue/BT-3897), lowered by BT-3912): in an actor method or at the REPL its block may bind a local, write a field or send to `self`, and the grouped dictionary is the value wherever the `groupBy:` sits.

In an actor method, an evaluated block literal (`[...] value`, `[:k | ...] value: x`, `value:value:`) that binds a local, writes a field or sends to `self` answers its value wherever it sits, and its writes are visible to the operands and statements after it: `{[:y | self.count := y] value: 5, self.count}` is `{5, 5}` ([BT-3982](https://linear.app/beamtalk/issue/BT-3982)). Its arguments are evaluated first, in order. One that assigns a local of its own answers its value inside a `to:do:`, `timesRepeat:`, `whileTrue:` or `whileFalse:` body or condition too ([BT-3947](https://linear.app/beamtalk/issue/BT-3947); BT-3948 had made it a compile error in an actor method), and one whose block writes an outer local is a local-threading producer like a conditional (see [Capturing Variables](#what-works-and-what-doesnt); [BT-4263](https://linear.app/beamtalk/issue/BT-4263) for the `value:` family). Class and value-type methods answer the value everywhere.

The REPL displays the same value. Destructuring is not an expression, so it cannot appear as an operand (`r := ({a, b} := pair)` is a compile error).

### Patterns in Real Code

These sites come from the downstream adoption of the pattern features
(BT-5221; verdicts in `docs/research/feature-adoption-2026.md`). Each is
quoted from a public package so the forms shown are ones that compile and run.

**A closed set, asserted.** exdura declares the lifecycle states once as a
`type` alias, and each wait loop uses `matchExhaustive:`, so adding a state
breaks every loop at compile time. This is the form the package documents in
`src/workflow/workflow_status.bt`; its loops in `workflow_handle.bt` have the
same arms with the bodies adapted to the loop:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
type WorkflowStatus = #running | #completed | #failed | #cancelled | #continued_as_new

exec status matchExhaustive: [
  #running -> nil;
  #completed -> exec result;
  #failed -> self error: "failed";
  #cancelled -> self error: "cancelled";
  #continued_as_new -> nil
]
```

**`Result` constructor patterns** replace an `isOk ifTrue:` ladder when both
branches use the value or the error (`jamesc/beamtalk-catalina`, `src/socket.bt`):

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
send: data :: Object -> Result(Nil, Object) =>
  result := self.transport send: self.socket data: data
  self isTraced
    ifTrue: [
      result match: [
        Result ok: _ -> self untimed: #send measurements: #{#data => data};
        Result error: reason -> self event: #send_error measurements: #{
          #data => data,
          #error => reason
        }
      ]
    ]
  result
```

**Type, `nil` and wildcard arms** replace an `isKindOf:` ladder
(`jamesc/beamtalk-liquid`, `src/liquid/renderer.bt`):

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
class stringify: value :: Object | Nil -> String =>
  value match: [
    nil -> "";
    s :: String -> s;
    items :: List -> items inject: "" into: [:acc :: String :each :: Object |
      acc ++ (self stringify: each)
    ];
    _ -> value displayString
  ]
```

**A binary pattern whose size is computed from an earlier segment** parses a
padded HTTP/2 DATA frame. The size expression `room - padLength` uses only
locals and segments, as the size rules above require; the `_` arm is the only
place a malformed frame can be reported, because a failed binary match carries
no position or reason (`jamesc/beamtalk-mint`, `src/mint_h2frame.bt`):

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
room := payload size - 1
payload match: [
  <<padLength:8, body:(room - padLength)/binary, _padding:padLength/binary>> -> {#ok, {#data, sid, (self flagSet: flags bit: 0), body}};
  _ -> {#error, "DATA frame with invalid padding length"}
]
```

**Map destructuring of an always-complete map, typed by a shape.** The shim's
token map has every key, with `nil` for a part the provider did not send, so a
map pattern fits and the shape type checks literals at call sites. It does not
check the map the shim returns, which arrives as `Dynamic`
(`jamesc/beamtalk-oauth`, `src/oauth_flows.bt`):

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
type TokenResponse = #{
  #access_token => String | Nil,
  #token_type => String | Nil,
  #expires_in => Integer | Nil,
  #refresh_token => String | Nil,
  #scope => String | Nil,
  #id_token_claims => Dictionary | Nil,
  #id_token => String | Nil
}

class tokenSetFrom: toks :: TokenResponse obtainedAt: sentAt :: Integer -> TokenSet =>
  #{#access_token => accessToken, #token_type => tokenType, #expires_in => expiresIn, #refresh_token => refreshToken, #scope => scope, #id_token_claims => claims, #id_token => idToken} := toks
  // ... builds the TokenSet from the bound names
```

Where the forms did not fit, the adopters kept the older code: a map pattern
required every listed key, so API nodes with optional keys kept `at:ifAbsent:`
(now covered by [optional keys](#optional-map-keys-adr-0155), ADR 0155); a
`match:` arm is a single expression, so a multi-statement
arm becomes a helper method; and an `isError ifTrue: [^x]` guard stays when
matching would nest the happy path.

---

## Live Patching

Hot code reload via message sends — no dedicated `patch` syntax needed.

```beamtalk
// Canonical Counter (already running in the workspace)
Actor subclass: Counter
  state: value = 0
  increment => self.value := self.value + 1
  getValue => self.value

// Replace a single method — existing instances pick it up immediately
Counter >> increment =>
  Logger info: "incrementing"
  self.value := self.value + 1

// Redefine the class to add state — new instances get the updated shape
Actor subclass: Counter
  state: value = 0
  state: lastModified = nil
  increment =>
    self.value := self.value + 1
    self.lastModified := DateTime now
  getValue => self.value
```

Live patching works on the **class side** too (ADR 0084): `ClassName class >> sel
=> body` installs or replaces a class method on a registered class, and class-side
dispatch resolves the new method immediately.

```beamtalk
Object subclass: Registry
  class current => nil

// Live-edit the class method — subsequent class-side sends pick it up
Registry class >> current => "live"
Registry current        // => "live"

// Add a brand-new class-side selector
Registry class >> reset => 0
Registry reset          // => 0
```

> The `>>` live-edit path recompiles the class's recorded source, so it applies
> to classes defined in source (inline `Object subclass:` or files loaded with `Workspace load:`).
> Purely-programmatic `ClassBuilder` classes have no recorded source; supply their
> class methods up front via `classMethods:` / `addClassMethod:body:` instead.

**Typed sends and reload.** A send whose receiver has a static type naming a
`Value` or `Object` class, sealed or open (`p :: Point`, or `self` inside
`Point`'s own methods), compiles to a guarded direct call: when the receiver's
class tag is exactly `Point` it calls `Point`'s compiled module, and any other
receiver (a subclass instance, or a value the annotation lied about) takes the
ordinary dynamic send. A built-in receiver with its own representation
(`n :: Integer`, `xs :: List`, `d :: Dictionary`, and likewise `Float`,
`Symbol`, `True`, `False`, `UndefinedObject`, `Block`, `Tuple`, `Reference`,
`Port`) compiles to a direct call guarded by the same representation test the
dynamic send routes on (`is_integer`, `is_list`, a map with no class tag, …).
`String` and `Pid` receivers do the same for every selector except the few the
dynamic send answers outside their module, which stay dynamic: the byte-level
selectors `String` shares with `Binary` (`byteAt:`, `asHex`, …). The exact list is the
`special_selectors` of the `String` row in the routing fixture
(`tagged_map_routing_conformance.json`), which the runtime conformance tests
check against `beamtalk_primitive`. A method added to
`String` never moves any other selector: it is looked up inside `String`'s
module, so a typed call site sees it at once. `Binary`, `Boolean`,
`Bitstring` and `Character` receivers, abstract classes, `Object`, `Value`,
actors, and the supervisor and exception families always send
dynamically. The result is always what a dynamic send answers
([ADR 0025](ADR/0025-gradual-typing-and-protocols.md) amendment). Live patches
(`Point >> sel => …`), `removeSelector:` and a reload into the same
module all reach typed call sites at once, because they act inside that
module. Two development-time operations do not until the calling code is
recompiled, because the call site names the module the compiler saw:

- redefining the class in the REPL so that it lands in a *different* module:
  stale typed call sites keep reaching the old module;
- `removeFromSystem`: a stale typed call site raises a raw `undef` error
  instead of `does_not_understand`;
- redefining the class under a different superclass that changes how it is
  dispatched (for example, into the `Exception` family): stale typed call
  sites keep calling the class module's `dispatch/3` directly.

Built-in receivers have no such caveat: a stdlib class can be neither removed
nor redefined into another module, and a live patch of it acts inside its
module's `dispatch/3`.

### Saving live edits back to disk — `compile:source:`, ChangeLog, and `flush` (ADR 0082)

Live patches go into memory; they reach the `.bt` source file only when you
**flush**. Between the patch and the flush, every in-memory mutation is recorded
in the workspace **ChangeLog** — the pending-changes view, dirty-state tracker,
and undo store rolled into one ([ADR 0082](ADR/0082-method-level-edit-save-and-changelog.md)).

The model has three layers: in-memory class state (hot-reloaded BEAM), the
ChangeLog (per-workspace append-only log; persists across workspace restart),
and the `.bt` files on disk. Every successful live patch updates memory **and**
appends a ChangeEntry. `Workspace flush` walks pending entries and splices each
patched body back into its source file via byte-span replacement — no AST
re-print, no whole-file reformat — atomically (`<file>.tmp` + rename) with
external-edit conflict detection.

#### The patcher primitives

| Method | Intent | Logs? | Used by |
|--------|--------|-------|---------|
| `aClass >> sel => body` (parser sugar) | durable | yes | humans at the REPL |
| `aClass compile: #sel source: "body"` | durable | yes | MCP `save_method`, browser "Save", REPL editor |
| `aClass tryCompile: #sel source: "body"` | ephemeral (auto-prunes) | yes | MCP `try_method`, agent spikes |
| `Workspace newClass: source at: path` | durable, `kind: #'new-class'` | yes | MCP `save_class` and LSP `beamtalk.saveClass` (via the `save-class` op), browser "New File" |

`>>` and `compile:source:` are equivalent in effect — both install the new
method and append a durable ChangeEntry. The keyword form takes the body as a
**String value** so tools (MCP, LSP, browser editors) don't have to escape
quotes or multi-line bodies back into source. `tryCompile:source:` installs in
memory like `compile:source:` but tags the entry as ephemeral — successful
spikes are promoted by re-calling `compile:source:` with the same body. The
side follows the receiver, as with `removeSelector:`: `Counter compile: #sel
source: "..."` installs an instance-side method and `Counter class compile:
#sel source: "..."` a class-side one (the ChangeLog entry is tagged class side);
`tryCompile:source:` follows the same rule (BT-5165). Every
successful in-memory mutation logs unconditionally, including spikes and
patches against dependency classes (which are not flushable). The
audit trail is exhaustive on purpose.

A method keeps the `///` doc comment and the `@expect` above it when the new text has
none, in the running class (`:help`) and in the file. A comment in the new text replaces
the old one: write it inside the source String, or at the prompt on lines of its own
before `Counter >> increment => ...`. To delete a doc comment, edit the file.

`//` comments inside the method are saved with it: in its header, in its body and after
its last statement. A `//` comment above the header is not part of the method. The save
leaves it out and warns, unless the comment already stands there in the file.

#### Canonical patch → changes → flush round trip

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Counter >> increment => self.value := self.value + 1
=> "Counter>>increment"             // memory patched
> Workspace changes notEmpty
=> true
> Workspace changes dirtyMethods
=> #{#Counter => Set(#increment)}   // per-class set of dirty selectors
> Workspace flush
=> _                                // FlushResult; quiet on success
> Workspace changes isEmpty
=> true                             // flushed entries drop out of the active view
```

`Workspace changes` returns a [`ChangeLog`](#changelog) object (see below).
`Workspace flush` returns a `FlushResult`, a value that answers `flushed`, `files`,
`newClasses`, `removedClasses`, `skipped` and `conflicts`. A non-empty
`conflicts` list means the listed entries remain pending and require manual
reconciliation; as a rule nothing else is written either. An edit whose file is gone
is the exception: it is listed, and the other files are written, unless the flush also
removes a class or renames something in that file. A non-empty `skipped` list names durable work that is still only
in memory, each entry with its `#reason`: `"destructive"` for a pending
destructive (Tier 2) entry — see
[Destructive flush](#destructive-flush--flushincludingdestructive-and-confirmdestructive-adr-0113)
below — `"made after the rename of …"` for an edit that waits for a pending rename,
`"not flushable (…)"` for an edit that has no file to go to (see
[Flushability](#flushability--what-flush-writes)), or `"new class not flushed"`
for an edit of a new class that a filter picked without the class itself.

A flush and an edit never run at the same time. An edit sent while a flush is running
waits, and the next flush writes it; a flush waits for the edits sent before it. That is
short: 200 changed methods in 50 files take about 60 ms, and each renamed class adds
about 57 ms or more, because it is compiled under its new path.

Edits made to a class from `newClass:at:` before its first flush are written with
it: the file gets the class as you last left it.

#### Targeted flush

```beamtalk
Workspace flush                                   // every durable + flushable entry
Workspace flush: Counter                          // entries targeting one class, also from before it was renamed to Counter
Workspace flush: #'new-class'                     // entries of one kind
Workspace flush: #{ #file => "src/counter.bt" }   // entries against one file
Workspace changes flushKinds: #(#agent)           // only agent-authored entries
Workspace changes flushKinds: #(#agent, #'new-class')  // both filters AND together
```

#### External-edit conflict — patch, edit on disk, flush

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Counter >> increment => self.value := self.value + 2   // memory patched
=> "Counter>>increment"
// ... another editor (or `git pull`) modifies examples/getting-started/src/counter.bt on disk ...
> Workspace flush
=> _   // FlushResult with conflicts: #(#{#file => "examples/getting-started/src/counter.bt",
       //                                  #reason => "external_edit", ...})
       // The patch stays pending; memory is still ahead of disk.
```

When flush detects an external edit, the offending entries stay in the log and
the user picks the recovery path:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Workspace changes clear                           // drop the pending ChangeLog entries
                                                  //   (already-installed patches stay in memory
                                                  //    until workspace restart — use `revert:` to
                                                  //    actually re-install the prior method body)
Workspace changes revert: anEntry                 // undo one change (e.g. re-install the prior body)
Workspace changes revertAll: entries              // undo several in one step, e.g. every edit an agent made
// or open the file, reconcile by hand, then:
Workspace flush                                   // retry once disk matches expectations
```

#### Ephemeral spike → promote → flush

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Counter tryCompile: #doubled source: "doubled => self.value * 2"
=> Counter                          // memory patched, ChangeEntry logged as ephemeral
> (Counter spawn) doubled
=> 0                                // works — agent decides to keep it
> Counter compile: #doubled source: "doubled => self.value * 2"
=> Counter                          // promoted: durable ChangeEntry layered on top
> Workspace flush
=> _                                // disk gains the new method
```

The earlier ephemeral entry remains in the log for audit and is auto-pruned on
the next workspace restart.

#### Creating a brand-new class file

<!-- btskip: REPL transcript: lines begin with `> `, so it is not evaluable source -->
```beamtalk
> Workspace newClass: "Object subclass: Greeter\n  greet => ""hello""" at: "src/greeter.bt"
=> #(Greeter)                        // compiled and installed in memory
> Workspace flush
=> _                                // writes src/greeter.bt
```

`newClass:at:` raises a loud, specific error (no silent fallback) if `path`
already exists, lies outside the project tree, the declared class name does
not match the path basename (ADR 0040 one-class-per-file convention), or a
class of that name is already loaded.

#### Removing methods — `removeSelector:` and `removeSelector:ifAbsent:` (ADR 0112)

`removeSelector:` completes `Behaviour`'s patch/create/remove trio alongside
`compile:source:` and `newClass:at:`: it drops a method from the receiver's
own method table (instance-side) or the receiver's metaclass's method table
(class-side), then logs a durable `kind: #'remove-method'` ChangeEntry —
exactly the ChangeLog participation a patch gets, just deleting text instead
of replacing it.

<!-- btskip: syntax sketch, not a complete evaluable program -->
```beamtalk
sealed removeSelector: aSelector :: Symbol -> Behaviour
sealed removeSelector: aSelector :: Symbol ifAbsent: absentBlock :: Block(T) -> Behaviour | T
```

<!-- btskip: does not run as written: Counter does not define #ofSize: locally -->
```beamtalk
Counter removeSelector: #increment          // instance-side: touches instance_methods
Counter class removeSelector: #ofSize:      // class-side: touches class_methods
```

**Receiver side follows the existing `Counter` vs `Counter class` convention**
already used to pick a side for live `>>` definitions — there is no
boolean parameter. Both forms return the receiver (`Behaviour`) on success, so
removals chain the same way patches do: `Counter removeSelector: #a; removeSelector: #b`.

**A class object stands for its class name** (BT-6443, BT-6468, BT-6479). Every edit
(`removeSelector:`, `removeSelector:ifAbsent:`, `renameSelector:to:`,
`renameSelector:to:ifAbsent:`, `compile:source:`, `tryCompile:source:`, `renameTo:`)
acts on the class that holds the name *now*, so a class object kept across a
removal and redefinition edits the new class. When no class holds the name, the
edit raises a structured `class_not_found` naming it, never `noproc`, and the
`ifAbsent:` block does not run (it is for an absent *selector*, not an absent
class). Reads through a class object (`name`, `superclass`, `allSuperclasses`,
`subclasses`, `allSubclasses`, `methods`, `allMethods`, `localMethods`,
`includesSelector:`, `instVarNames`, `doc`, `sourceFile`, ...) answer for the class that
holds the name. A read already under way when the class is removed answers `[]` / `false` /
`nil` (`Counter class superclass` answers `Class`, as for a root class); a message sent after
the removal is covered below.
`shapeVersion` needs the class itself and raises `class_not_found` when none holds the name.
A class object holds its name and nothing else ([ADR 0167](ADR/0167-remove-the-per-class-process.md) §2),
so an object kept from before a reload or a removal and redefinition is `==` to a
fresh one and has the same `hash`.

A message sent through a class object after its class has been removed (one held in a
variable, or in a list from an earlier `allSubclasses`) raises `class_not_found` naming the
class, or reaches the new class once the name is defined again; `liveName` answers `nil`.

**A class object does not follow a rename** (BT-6712). After `Foo renameTo: #Bar` no class is
called `Foo`, so every message to `Foo` raises `class_not_found`, whether the code says `Foo` or
uses a class object kept from before; the error's hint says `Foo was renamed to Bar`. This holds
for reads (`name`, `methods`), edits and `new` alike, and `liveName` answers `nil`. Use `Bar`, or
the class that `renameTo:` answers. A message already on its way when the rename happens is still
answered. When a new class `Foo` is defined later, the kept object stands for that class and is
`==` to it. The kept object is never `==` to `Bar`.

A file keeps the old name until the rename is flushed. A class loaded from a file that says
`Foo subclass: Baz` after the rename is a subclass of `Bar`, and stays one when a new class `Foo`
is defined and `Baz` is edited. The next flush writes `Bar` in the file. If the pending
renames don't do that, `Workspace changes` lists the new definition of `Baz` as an unsaved edit.

**A class's name in code is that same object** (BT-6713), a constant: using it looks nothing up. So
`Foo` where no class `Foo` exists is not an error by itself: `x := Foo`, `Foo == Foo`, `Foo hash`
and `Foo class` answer. What needs the class raises `class_not_found`: every message sent to it,
and a message that takes it as an argument and works on it, such as `x isKindOf: Foo`,
`Bar inheritsFrom: Foo`, `Beamtalk help: Foo`, `supervisor which: Foo` and `[…] on: Foo do: […]`
(checked before the block runs). Three messages also work for a class that is gone:
`SystemNavigation isRemoved: Foo` asks just that, `Logger disableDebug: Foo` turns its debug target
off, and `Workspace flush: Foo` flushes the entries it left in the ChangeLog (without any, it
raises). At the REPL prompt a name is looked up first, wherever it stands, so `Foo` alone still
raises `class_not_found` there, and so do these three messages. To flush the entries of a class that
is gone, type `:flush Foo` or `Workspace flush: #Foo`. These only report its removal as
skipped; `:flush-destructive Foo` or `Workspace flush: #Foo confirmDestructive: true` applies that
too. A rename is recorded under the new name: after `Foo renameTo: #Bar`, `:flush-destructive Bar`
applies it. `Logger disableAllDebug` turns its debug target off, with all others.

A comparison sends nothing to `Foo`: `x class == Foo` answers `false` when no class `Foo` exists,
also when `Foo` has been renamed. The compiler warns ``Unresolved class `Foo` `` about such a name.

A subclass that is defined while its superclass is being renamed becomes a subclass of the renamed class.

Because dispatch always walks the class chain live (ADR 0032 — no flattened
method-table cache), removing an overriding method instantly re-exposes
whatever the superclass defines, with no restart and no cache to invalidate:

```beamtalk
Value subclass: Base
  describe => "base"

Base subclass: Counter
  describe => "counter"

Counter new describe           // => "counter"
Counter removeSelector: #describe
Counter new describe           // => "base"  // no restart needed
```

`removeSelector:` removes a method defined on the receiving class itself,
including one added by a live `>>` patch or folded in from a same-file `>>`;
there is no separate extension layer to remove from (ADR 0152).

On the class side, `removeSelector:` also removes a runtime class-method fun
(ADR 0084), such as a `ClassBuilder` `classMethods:` fun. It checks the runtime
fun first, then the compiled class method: the order dispatch resolves them.
Removing the fun drops the selector, so the send falls through to an inherited
method or `does_not_understand`. A static send compiled while the fun was
installed takes the change on its next call. `X class includesSelector: #sel`
answers `true` while such a fun is installed (BT-4438). Erlang code cannot
install a bare fun as a class method any more (BT-6239); to add or replace a
method on a running class, send `compile:source:` through the executor.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Counter answer                          // => #fromBuilderFun
Counter class removeSelector: #answer
Counter answer                          // raises does_not_understand
```

**The bare form raises; `removeSelector:ifAbsent:` is the paired escape
hatch** — mirroring `Dictionary>>at:ifAbsent:` and Pharo's own
`removeSelector:`/`removeSelector:ifAbsent:` pairing. A selector that is
absent locally — never defined, already removed, or only *inherited* — raises
a structured error with kind `selector_not_found`, deliberately distinct from
`does_not_understand` (the message `removeSelector:` itself was understood
and executed; only its argument had nothing to act on):

```beamtalk
[Counter removeSelector: #bogus] on: Error do: [:e | e kind]
// => #selector_not_found

Counter removeSelector: #bogus ifAbsent: ["not found"]
// => "not found"

// #printString is inherited from Object, not local to Counter, so it still
// raises — includesSelector: distinguishes "responds to" from "defines locally".
Counter includesSelector: #printString    // => false
Counter removeSelector: #printString  // => ERROR: selector_not_found
```

`removeSelector:ifAbsent:`'s block runs only on absence and its value is
returned instead of the receiver.

> **Process semantics note.** Like every `Behaviour` tower primitive,
> `removeSelector:ifAbsent:` runs in the *caller's* process (the Class →
> Behaviour chain-walk fallthrough), and so does the `absentBlock`; see
> [Passing Blocks Through Class Methods](#passing-blocks-through-class-methods).

**`removeSelector:` needs the class's recorded source.** On a stdlib class (or
any class with no recorded source) it raises `runtime_error` ("Class source not
available …") and removes nothing, like `compile:source:` on a stdlib class
(see [Flushability](#flushability--what-flush-writes) below):

```beamtalk
[Integer removeSelector: #printString] on: Error do: [:e | e kind]
// => #runtime_error
Integer includesSelector: #printString   // => true
```

See [ADR 0112](ADR/0112-method-level-removal-language-primitive.md) for the
full design, including dangling-sender risk,
and the `side` field's role in the ChangeLog schema.

#### `autoflush`

For users who want write-through editor semantics, flip a single workspace
setting:

```beamtalk
Workspace autoflush       // => false  // default
Workspace autoflush: true // => true  // every successful durable patch flushes immediately
```

Autoflush persists across workspace restarts. It is **best-effort**, not
transactional — a flush failure under autoflush (external-edit conflict, write
write error) leaves memory ahead of disk and the entry pending in the log. The BEAM
module install is not rolled back because live actors may hold references to
the new closures. The failure is only logged (`Autoflush reported conflicts —
pending entries remain in the log`); the patch call itself still succeeds.

Ephemeral patches via `tryCompile:source:` are never autoflushed.

Autoflush waits while an edit is pending that was made on a connection without
`save` access, such as an agent's on `beamtalk-mcp --access read,change`: a flush
writes everything that is pending, so it would write that edit too. Your own edits
wait with it. Once it is saved (`Workspace flush`), undone
(`Workspace changes revert: anEntry`) or replaced by your own edit of the same
method, the next edit is written at once again, with all that waited. On such a
connection, `Workspace flush` and `Workspace autoflush: true` raise
`permission_denied`. That prevents accidents; it is no protection from code that
means to write files, since evaluated code can write them itself.

#### Changing a class definition

A definition without methods (the header and the `state:` or `field:` lines) typed
for a class that has a source file changes that much of the class and keeps its
methods. The answer is `Counter redefined, 3 methods kept`, and it names what the new
definition leaves out, such as `internal` or the default value of a field. Expressions
may follow the definition in the same text; the answer then comes as a warning. A text
with an expression before a definition is an error, and nothing of it runs. So is one
without a class definition that has an expression after a protocol or a `Foo >> bar`
method definition. The change
is logged like a method patch: `flush` writes the header and fields into the file and
nothing else, and `revert:` brings the old definition back. If the class does not
compile with the new definition, nothing changes; methods that no longer fit the new
fields give warnings.

`flush` does not write the change, and the answer warns about it, when the file
declares a field below a method, or when the definition in the file is not one the
class has had (the file was edited since it was loaded). In the second case, load the
file and repeat the change.

A text that also defines methods, and any definition of a class without a source
file, replace the whole class.

#### Flushability — what `flush` writes

A class is **flushable** iff its `sourceFile` is non-nil **and** lies inside the
current project's source tree. `Workspace flush` writes only entries where
`intent = durable AND flushable = true`. Other entries are reported: under
`#conflicts` for external-edit / target-exists errors, or, for a durable edit
that cannot be written, under `#skipped` with the reason in brackets
(`"not flushable (dynamic)"`):

- **Stdlib classes** (`Integer`, `String`, ...) — read-only in the workspace.
  `compile:source:`, `tryCompile:source:` and `>>` on a stdlib class raise
  ("built-in methods are read-only in the workspace"); nothing is installed or
  logged.
- **Dependency classes** — `sourceFile` outside the project tree. Same shape.
  Flush never writes into the dependency cache (reproducible-build guarantee).
- **Dynamic classes** ([ADR 0038](ADR/0038-subclass-classbuilder-protocol.md)
  `ClassBuilder`) — `sourceFile = nil`. Same shape.

#### ChangeLog

`Workspace changes` returns a `ChangeLog` object (analogous to Pharo's
`Smalltalk changes`). All pending-state queries live on this object, not on the
`Workspace` facade itself.

| Method | Returns | Description |
|--------|---------|-------------|
| `size` | `Integer` | Active (live, re-appliable) entries |
| `isEmpty` / `notEmpty` | `Boolean` | "Is anything dirty?" is `Workspace changes notEmpty` |
| `do: block` | `Nil` | Iterate active entries |
| `select: block` | `List` | Filter **all** entries (reaches orphans, prior-epoch, and shadowed entries too) |
| `dirtyMethods` | `Dictionary` | `#{Class => Set(selectors)}` for the active set |
| `revert: anEntry` | class, or `nil` for a new class | Undo the most recent active change to that entry's method or class: re-install the prior body (itself a durable patch), remove what was added, or restore what was removed, renamed or redefined. Undoing a `tryCompile:source:` throws the trial away: a saved edit under it that is not flushed yet comes back and stays pending |
| `clear` | `ChangeLog` | Discard every pending entry without writing to disk (memory keeps the patches until restart) |
| `flushKinds: kinds` | `FlushResult` | Flush only entries matching a Set of `#instance` / `#class` / `#'new-class'` / `#'remove-method'` / `#'remove-class'` / `#'rename-class'` / `#'rename-method'` / `#'class-def'` / `#human` / `#agent` symbols (both dimensions AND together) |
| `allEntries` | `List(ChangeEntry)` | Every logged entry, including prior-epoch, orphan, shadowed, and clean entries |
| `activeEntries` | `List(ChangeEntry)` | The default view: current-epoch, non-orphaned entries, collapsed to the latest entry per `(class, selector)` and filtered to those still differing from disk — one row per method that has a net change |

Each `ChangeEntry` carries the patch's body, prior body, byte span, class,
selector, intent (`durable` / `ephemeral`), flushable flag, `authorKind`
(`#human` / `#agent`), source-file reference, and `turn`: the id of the question
to the IDE's agent that the patch was made for, or `nil`. `loggedAt` is when it was logged. Bodies are stored as plain
`.bt` files under `<workspace>/changes/sources/`; metadata lives in
`<workspace>/changes/changes.jsonl`. `cat`, `less`, `diff`, and `beamtalk fmt` all
work on the source files directly.

Repeated patches to one method — or a patch followed by a `revert:`, which is
itself a patch (ADR 0082 "Undo") — append multiple entries for the same
`(class, selector)`. The default view keeps only the latest (the one
`Workspace flush` would apply) and marks the rest *shadowed*; `e isShadowed`
identifies them, and `select:` still reaches them for audit.

The latest entry is also compared against the current on-disk body: if it
matches (the method was reverted back to its on-disk state) the entry is *clean*
(`e isClean`) and drops out of the default view — there is no net change to
flush. Each entry that *does* differ carries `e diff`, the net on-disk→in-memory
unified diff (lines prefixed `  ` / `- ` / `+ `). So `Workspace changes` answers
"what differs from disk", not "everything I touched this session"; the audit
trail of every entry stays in `allEntries` / `select:`.

An edit of a class whose file is outside the project, such as a dependency's, has no
file to be written to. Loading that file replaces the edit, so it drops out of
`Workspace changes` too, and the load says which edits it replaced. They stay in
`allEntries`. An edit that a flush can still write to a file of the project is kept, and
so is a rename.

Loading a file of the project also retires the edits of its classes that have nothing left
to write: one that was undone, and one that the file has already. They don't come back as
unsaved changes when the file changes later. If you added a method live and the file has got
a method of that name since, a flush reports an external edit when the two texts differ, and
has nothing to write when they are the same.

The ChangeLog persists across workspace restart. On restart, the workspace
assigns a fresh `epoch` and excludes prior-epoch entries from the active view
(their memory state is gone). The underlying audit log keeps them; reach them
via `Workspace changes select: [:e | e isOrphan]`.

#### REPL and tooling shortcuts

Every operation above is reachable via the REPL meta-commands, MCP tools, LSP
`executeCommand` handlers, and browser actions. These are all thin front-ends
over the Beamtalk language — see [REPL shortcuts](#repl-shortcuts--commands-are-thin-wrappers)
below and the [Tooling guide](beamtalk-tooling.md#changelog-and-flush-adr-0082)
for the surface tables.

### Live Re-Checking on Reload (ADR 0105)

A live edit doesn't just change the class being patched — it can invalidate
every existing caller in the image. Every save above (`>>`, class-body
redefinition, `Workspace load:`) triggers an **incremental re-check of known
dependents**: the compiler re-checks the callers `beamtalk_xref` (ADR 0087)
already knows about, using the same type checker that runs at compile time,
and publishes what it finds as live diagnostics — no rebuild, no manual
"find senders" required.

<!-- btskip: reads files that a checkout does not have -->
```beamtalk
Workspace load: "counter.bt"
counter := Counter spawn
counter getCount + 1          // => 1

// ... change `getCount -> Integer` to `getCount -> String`, save
// (a plain `Counter >> getCount -> String => ...` live patch) ...

⚠ reload check: Counter>>getCount signature changed;
   2 callers re-checked, 1 stale
   Dashboard>>refresh (line 14): `+` expects a number, `getCount` now returns String
```

Only genuinely-affected callers surface. If `StatsView>>render` also calls
`getCount` but only stringifies the result, it re-checks *clean* against the
new signature and stays silent — the header's "2 re-checked, 1 stale" is its
only trace.

A **removed** selector is a `does_not_understand` waiting to happen, reported
at `Hint` severity (ADR 0100 Rule 1 — a single closed-complete receiver):

```text
ℹ reload check: Counter>>reset was removed; 1 caller re-checked, 1 stale
   AdminPanel>>onClick (line 9): Counter does not understand 'reset'
   (Hint severity per ADR 0100 Rule 1 — single closed receiver)
```

A `state:`/`field:` slot added, removed, or retyped re-checks `spawnWith:`
and `new:` call sites and the changed slots' generated accessors the same way, under a
`shape_change` classification.

**Advisory, never blocking.** The reload already happened — a finding informs,
it never vetoes. Findings are workspace-session state (LSP diagnostics,
REPL/workspace-UI notices), never persisted, and never fail a build; they
disappear on workspace restart. **Clearing is by replacement**: every
re-check of a caller replaces *all* of its findings attributed to that
changed class with the fresh result — clean or different — so back-to-back
reloads of the same method never leave a stale finding sitting alongside a
current one (supersession), and a later reload that fixes the callee clears
the caller's finding with no edit to the caller at all.

Two related, on-demand operations round out the surface:

- **Pre-save advisory** — `aClass precheckCompile: #selector source: "..."`
  compiles a *pending* edit and reports would-be-stale dependents without
  installing it, so an editor can warn before you save. Never touches the
  live image, the ChangeLog, or the findings store.
- **`Workspace recheckImage`** (also `:recheck image`) — the "complete but
  unbounded" whole-image sweep kept out of the automatic per-reload trigger:
  re-checks every live class the workspace has a recorded source for and
  returns a `checked`/`stale`/`findings` report, on demand.

<!-- btskip: example output is illustrative and differs from a live run (e.g. `a Dictionary shaped like the r` vs `#{#capNote => #undefined, #che`) -->
```beamtalk
(Counter precheckCompile: #getCount source: "getCount -> String => self.value printString")
// => a Dictionary shaped like the reload_check report — findings without installing

Workspace recheckImage
// => _  (checked/stale summary across the whole live image)
```

The dependent lookup is keyed by selector *and* the receiver's inferred type
(ADR 0115): a candidate sender is dropped before it is ever re-checked when
its recorded receiver type could not dispatch to the changed class — an
unrelated class hierarchy, a protocol the changed class does not conform to,
or the wrong side (a `Counter class` receiver is a dependent of a change to
`Counter`'s class-side methods, never its instance-side ones).

Narrowing is permissive by construction: a send the compiler could not type
(`dynamic`), a send indexed by the runtime live-patch path (which has no
type-checker access and records `dynamic` unconditionally), a row compiled
before ADR 0115, and a receiver type that resolves to no loaded class or
protocol are all kept as candidates. Those still re-check and let
the checker's own type inference decide relevance — a `size` sender on an
unrelated class simply re-checks clean. Fan-out is capped per reload (with a
"N more not checked" note), now as a backstop over the narrowed pool rather
than over every syntactic sender of the selector; one level of fan-out only,
not transitive; and proxy-routed calls (ADR 0104 §4 forwarding) are invisible
to xref, so a proxy-wrapped caller can go unflagged — see
[ADR 0105](ADR/0105-live-image-recheck-on-reload.md) and
[ADR 0115](ADR/0115-xref-receiver-type-key.md) for the full mechanism,
severity rules, and accepted gaps.

### Shape Versioning (ADR 0123)

Reload's structural fallback (add a defaulted field, drop a removed one,
matching by name) handles additive changes for free — it always has. What it
cannot express is a **rename**, a **retype**, or a field **derived** from
others: dropping one field and adding another loses data instead of
transforming it. `shapeVersion:` and `migrateFromVN:` are the two additions
that let a class author say, in ordinary Beamtalk, how a live instance's
state gets from one shape to the next — the same problem hot reload,
persistence, and cross-node distribution all share, solved once.

#### `shapeVersion:` — declaring a version

A class declares its shape version with a **class-header clause**, on its
own line before any `state:`/`field:` lines — the same position
`handleScope:` occupies:

```beamtalk
Actor subclass: Cart
  shapeVersion: 2
  state: items :: List = #()
  state: total :: Integer = 0
```

- The argument is a **positive integer literal** — the compiler must read it
  without evaluating code.
- **Absent means `shapeVersion: 1`.** Every class that predates this feature
  is implicitly at version 1; nothing in an existing corpus needs to change.
- At most one `shapeVersion:` per class, and it is **not inherited**:
  versions and migration chains are per **concrete** class, over the
  flattened (inherited-fields-included) field set — because that is what an
  instance's actual state map holds. A subclass's chain is only the
  `migrateFromVN:` methods *it* defines; to reuse an ancestor's step, call it
  explicitly (`Base migrateFromV1: old`).
- `Cart shapeVersion` reads it back (`Behaviour >> shapeVersion`, sealed,
  defaults to `1` when undeclared):

```beamtalk
Cart shapeVersion
// => 2

Counter shapeVersion    // no shapeVersion: clause declared
// => 1
```

- `native:` classes cannot declare `shapeVersion:` (or `migrateFromVN:`) at
  all — they compile to a facade with no generated `init/1`/`code_change/3`
  to carry a version (ADR 0056); the compiler rejects it.

#### `class migrateFromVN:` — one method per step

A migration from shape *N* to shape *N+1* is a **class-side method**,
`migrateFromVN:`, taking the old fields as a `Dictionary` and returning the
new fields as a `Dictionary`:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
Actor subclass: Cart
  shapeVersion: 2
  state: items :: List = #()
  state: total :: Integer = 0

  /// v1 had only `items`; v2 caches their sum.
  class migrateFromV1: old :: Dictionary -> Dictionary =>
    old at: #total put: (old at: #items) sum
```

A rename the structural fallback cannot express (it would drop `owner` and
default `ownerName` instead of carrying the value across):

```beamtalk
Actor subclass: Account
  shapeVersion: 3
  state: balance :: Integer = 0
  state: ownerName :: String = ""

  class migrateFromV2: old :: Dictionary -> Dictionary =>
    (old at: #ownerName put: (old at: #owner)) removeKey: #owner
```

A `Value`, retyping a field (integer cents → float amount) and adding one:

```beamtalk
Value subclass: Money
  shapeVersion: 2
  field: amount :: Float = 0.0
  field: currency :: Symbol = #USD

  class migrateFromV1: old :: Dictionary -> Dictionary =>
    (old at: #amount put: (old at: #cents) / 100.0) removeKey: #cents
```

Rules, all checked statically:

- Recognised only on the **class side**, with exactly one parameter; `N`
  must be a positive integer.
- A method with `N ≥ shapeVersion` is a **warning** — unreachable, since the
  chain never runs a step at or past the current version:

  ```beamtalk
  Actor subclass: Cart
    shapeVersion: 2
    class migrateFromV7: old => old
  // ⚠️ warning: `migrateFromV7:` is unreachable — Cart's shapeVersion is 2
  ```

- **Gaps are fine.** A missing step is a no-op on the dictionary — the
  structural fallback runs once, after the *whole* chain, against the final
  declared shape. Consequently a hook sees the **raw** dictionary left by the
  hooks before it, and a key introduced at an earlier un-hooked step may be
  absent: guard with `at:ifAbsent:` / `includesKey:` when reading such a key.
- **No class-side state.** A class has no state of its own (ADR 0153), so a
  migration has no class variable to read. Use a class method for a
  constant (`self taxRate`).

- The return type, when annotated, must be `Dictionary`.
- A declaration error is likewise static:

  <!-- btskip: syntax sketch, not a complete evaluable program -->
  ```beamtalk
  Actor subclass: Cart
    shapeVersion: "two"
  // ⛔ error: Expected a positive integer literal after 'shapeVersion:'

  Actor subclass: Cart
    shapeVersion: 2
    shapeVersion: 3
  // ⛔ error: duplicate shapeVersion: declaration (already 2)
  ```

**Ordinary sends are allowed inside a hook, so a migration is not pure** — it
just needs no process context (no live instance), which is
what makes it callable standalone at the REPL, before any instance depends
on it:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Cart migrateFromV1: #{#items => #(3, 4)}
// => #{#items => #(3, 4), #total => 7}

Cart migrateShape: #{#items => #(3, 4)} from: 1     // whole chain + reconcile
// => #{#items => #(3, 4), #total => 7}
```

`migrateShape:from:` (sealed, `Behaviour >> migrateShape:from:`) runs the
**full** chain from a given version to the class's current `shapeVersion`,
then reconciles against the declared fields — the identical operation a
reload performs, exposed for standalone testing. It is idempotent at the
current version (`migrateShape:from:` with `aVersion = shapeVersion` runs
reconcile only, unchanged):

<!-- btskip: example output is illustrative and differs from a live run (e.g. `#{#items => #(3, 4), #total =>` vs `#{}`) -->
```beamtalk
Cart migrateShape: #{#items => #(3, 4), #total => 7} from: 2
// => #{#items => #(3, 4), #total => 7}     // already current — unchanged
```

#### Chain and reconcile semantics

For a reload (or any `migrateShape:from:` call) from version `V` to the
class's current `T`:

1. For each `K` in `V, V+1, …, T-1`: if a `migrateFromVK:` exists, apply it
   to the running dictionary; otherwise that step is a no-op.
2. **Reconcile** against the declared field list (the flattened one,
   inherited fields included). A declared field present in the dictionary is
   kept, whether or not it is `late` (see [`late` Slots](#late-slots-adr-0124));
   absent gets its declared default; absent with no default is `nil` on an
   untyped class and a **failure** on a `typed` one (a migration may not
   leave a typed slot unset, same rule ADR 0078 enforces after
   `initialize`) — **except** a declared-but-absent `late` field (ADR 0124
   §8), which is never defaulted or failed: it simply **stays absent** from
   the reconciled dictionary, on both a `typed` and an untyped class (`late`
   slots declare no default in the first place, so this check runs before
   the has-default/typed-no-default rules above, not as a fallback from
   them). An undeclared key is dropped with a warning.
3. Downgrading (`T < V`) runs reconcile only — `migrateToVN:` downgrade
   hooks are reserved, not defined.

Changing a slot between eager and `late` (or back) is a **shape change** —
it changes what an absent key means to the reconcile step above — and bumps
`shapeVersion:` the same way adding, removing, or retyping a slot does; the
reload-time tooling findings ([ADR 0123](ADR/0123-versioned-state-migration.md)
§4) flag a flip that lands without a version bump the same way they flag a
dropped or retyped field.

Every live actor's state map carries one internal key,
`'__shape_version__'`, written by `init/1` (absent means `1`) and updated to
the class's current version on a successful migration — never visible
through `fieldNames`, `printString`, the Inspector, or any other
reflection surface, exactly like every other internal key.

#### Suspend on failure, not resume-on-old-state or kill

If a `migrateFromVN:` hook raises, the actor is **left suspended** — not
resumed with its old-shaped state under the new code (which is what the
structural-only fallback used to do), and not killed:

<!-- btskip: does not run as written: Cart has no source file; stdlib classes cannot be reloaded -->
```beamtalk
Cart reload
// => Cart
```

The reload reports an `instances_suspended` finding with `error` severity (the suspended pids are in its `pids`):

```text
1 instance(s) of Cart suspended: Cart class >> migrateFromV1: raised Dictionary does not understand 'item' — fix the hook and reload again, or stop them via Node current actors
```

The suspended instance's state is intact and inspectable — but not through
an ordinary message send: `anActor inspect` (see
[Navigable Inspector](#navigable-inspector-adr-0095)) is itself a send, so
it lands in the actor's mailbox like any other and cannot be answered while
suspended. `sys:get_state`/`sys:get_status` are OTP **debug** messages, not
`gen_server` calls — they bypass the mailbox entirely, which is what makes a
suspended actor's state genuinely readable (via the Erlang FFI gateway, or
external tools — `observer`, `recon`). Fixing the hook and reloading again
**re-suspends idempotently** and, on success, resumes the actor at the new
shape:

<!-- btskip: does not run as written: Cart has no source file; stdlib classes cannot be reloaded -->
```beamtalk
Cart reload            // migrateFromV1: still raises
// => Cart
Erlang maps get: #items from: (Erlang sys get_state: cart pid)
// => #(3, 4)     // state survives, still v1-shaped — an ordinary send to
                   // `cart` would time out instead; `sys:get_state` bypasses
                   // the mailbox

// ... fix the hook, save ...

Cart reload             // migrateFromV1: now succeeds
// => Cart
cart getTotal            // now answers on the new shape
// => 7
```

A synchronous caller of the suspended actor waits out its timeout until the
author fixes the hook (or kills the instance) — the actor never silently
continues on a wrong-shaped map, and nothing is lost in the meantime. The
error is a `#timeout` like any other, and its hint says why there is no answer:

```text
Cart <0.412.0> is suspended because its migration failed during a reload: Cart class >> migrateFromV1: raised Dictionary does not understand 'item'. Fix it and reload Cart, or end the actor with 'kill'
```

Instances also stay suspended when their class is redefined as one that is no
actor, such as a `Value`, or when a superclass is: there is no code that could run
them. They go on when the class is an actor again. The reply to the redefinition
says how many there are, and the hint of the `#timeout` gives this reason.

A registered actor is shown by its name. What the hook raised can quote field
values, so for a class with `secretState` the hint and the finding name the hook
only, and the error log names the class, the hook and the kind of error. Finding the reason adds at most 0.2 seconds to a call that has already timed
out. If the actor is on a node that can't be asked, or that runs an older version,
the caller gets the general timeout error. A cast (`!`) has no waiting caller, so
it is not told: the message stays in the actor's mailbox until the actor is
upgraded.

#### Busy actors

A reload upgrades all live instances of the class and its subclasses in
parallel (at most 50 migrations at once) and waits at most 5 seconds for all of
them together. An actor still in one of its methods by then does not hold the
reload up. The reload reports it in an `instances_busy` finding with `warning`
severity: `migrated` is the number upgraded, `pids` are the ones still busy.

```text
2 instance(s) of Cart too busy to upgrade during the reload (98 upgraded) — each is upgraded as soon as it is free
```

Such an actor finishes its method on the old code and is then upgraded, before
it handles any message that arrived after the reload asked for the upgrade.
Messages that were already waiting in its mailbox come first: an Erlang process
takes them in order, and the request cannot jump the queue. They run the **new**
methods on the **old** state, so a method that reads a field added by the reload
can fail for them. If that matters, reload while the actor has no backlog.

An actor may wait for a message that it sent itself with `(self after: ms) look`, for
the end of another actor with `self watch: job then: #ended:reason:`, or for an answer with
`(self ask: agent then: #answered:) run: prompt` (ADR 0172). If the
reload removes that method from the class, the message will only be
logged as an error when it comes. The reload says so at once, in an `instances_waiting`
finding with `warning` severity that names the selectors; `pids` are the actors that wait.
The answer of the reload shows it as a warning too, so you see it in the REPL.

If the node is at its process limit, a reload may not be able to start the processes
that upgrade the instances. It then upgrades none of them, suspends none, and reports
them in an `instances_not_upgraded` finding with `error` severity. They keep answering,
with the new methods on their **old** state, so a method that reads a field added by the
reload can fail. An instance that an earlier failed migration suspended stays suspended.
To upgrade them, end some processes and send `Counter reload`: it runs the migration even
though the file has not changed. `:sync` does not, because it skips unchanged files.
`reload` loads the file's version, so flush unsaved edits of the class first
(`Workspace flush`). A class without a file is upgraded by defining it again.

The migration methods of these instances run at the same time, while the other
instances are suspended. A `migrateFromVN:` method must therefore not send a
message to another instance that is being upgraded and wait for its answer. Two
that wait for each other both fail, and both instances stay suspended. With more
than 50 instances a one-way wait can fail too, because the instance asked may
still be waiting for its turn. The error names this rule.

See
[ADR 0123](ADR/0123-versioned-state-migration.md) for the full design,
including the runtime-only versioned envelope (`pack/1`/`unpack/1`) that the
persistence and distribution ADRs will consume — not yet exposed as a
Beamtalk-callable method — and the reload-time tooling findings (§4).

---

## Same-File Extension Methods (`>>`)

The `>>` syntax defines a method on a class from outside its body (ADR 0066, narrowed by [ADR 0152](ADR/0152-remove-cross-file-extension-methods.md)). It is valid only where the class's source is at hand: in the file that defines the class, or as a live edit at the REPL or from the IDE / MCP (`save_method`, `Class compile:source:`). A `>>` definition in a file that does not define its target class is a compile error; see *Cross-file extensions were removed* below.

A method body, in a class or an extension, sees only `self`, its parameters, its own locals and `true`/`false`/`nil`. Top-level bindings and REPL variables are not visible inside it: pass them as arguments or store them in a field (BT-4665).

```beamtalk
// pt.bt — Pt is defined in this file
Value subclass: Pt
  field: x :: Integer = 0

  getX => self.x

// Instance method
Pt >> isZero => self.x =:= 0

// Class-side method
Pt class >> make => Pt x: 9

// Keyword method with typed parameter
Pt >> extra: n :: Integer => self.x + n

// Binary method
Pt >> + other :: Pt => Pt x: self.x + other getX
```

### Type annotations on extensions

Same-file extensions support the same `-> ReturnType` annotation as regular methods.
Additionally, extensions accept `:: -> ReturnType` as a visual separator between
the selector and return type — especially useful on unary methods where there
are no parameters to carry `::` annotations.

```beamtalk
// Standard return type syntax (same as inside a class)
Pt >> doubled -> Pt => Pt x: self.x * 2

// Extension-style: `:: ->` separates selector from return type
Pt >> negated :: -> Pt => Pt x: 0 - self.x

// Typed parameters with :: -> return type
Pt >> shiftBy: n :: Integer :: -> Pt => Pt x: self.x + n
```

Both forms are equivalent — the return type flows to the type checker identically.
The `:: ->` form is preferred for unary extensions; the `->` form is preferred
when parameters already have `::` annotations (to avoid consecutive `::` tokens).

### One file is one compilation unit for its class

An extension written in the target class's own file (`Pt >> extra: n => ...`
or `Pt class >> make => ...` next to `Value subclass: Pt`) is part of `Pt`.
The compiler folds it into the class before analysis and codegen, in `beamtalk
build`, `run`, `test` and the REPL alike. A folded method is an ordinary method
of the class: it gets a dispatch arm, static and direct calls, type checking and
reflection, and it is not treated as an extension by browse or LSP grouping.

- Defining the same selector in the class body and in a same-file extension
  (instance or class side) is a duplicate method definition, the same error as
  defining it twice in the body. There is no last-one-wins.
- On a `native:` actor, an instance-side same-file extension is a compile error
  (instance sends go to the backing `gen_server`). A class-side one folds into
  the facade module.
- Reloading the file replaces the whole class, folded methods included, so no
  stale row survives a reload.

### Cross-file extensions were removed (ADR 0152)

A `Class >> selector => ...` or `Class class >> selector => ...` in a file that does not define `Class` (including another file of the same package, and `pkg@Class >> ...`) is a compile error:

```text
error: `String >> shout` adds a method to String, which is not defined in this file; cross-file extension methods were removed (ADR 0152)
```

There is no deprecation period. What stays: a `>>` in the file that defines the class (above), a live `Foo >> sel => ...` / `Foo class >> sel => ...` at the REPL, IDE / MCP `save_method` and `Class compile:source:`, and the `Foo >> #sel` reflection operator, which answers a `CompiledMethod` and is not a definition.

Lookup is therefore closed: the receiver's compiled method, then each ancestor's compiled method (on the class side, the class methods; ADR 0084 runtime class-method funs count as the class's own methods), then `doesNotUnderstand:args:`. There is no extension step on either side, so loading a package cannot change which method answers a send to an existing class. The `doesNotUnderstand:args:` step is the same for a `Value`, an `Actor` and a supervisor handle, for a direct send and for `perform:`, and an inherited override counts. A `super` send of a selector no superclass defines raises `does_not_understand` without consulting the override.

Migration:

- **You own the class:** put the method in the class's file, in the body or as a same-file `>>`.
- **You do not own the class:** write the operation on a class of your own that takes the value (`Shout of: aString` instead of `aString shout`). To override behaviour, subclass (if the class is not sealed) or wrap.
- **JSON for a foreign class:** convert at the boundary with a `using:` converter in the holder's `JsonMapping` (`mapField:to:using:`) instead of giving the foreign class an `asJson`.

See [ADR 0152](ADR/0152-remove-cross-file-extension-methods.md) for the full design and migration table.

---

## Workspace and Reflection API

Beamtalk exposes system reflection and workspace operations as typed message
sends to **class-side facades** (ADR 0040, ADR 0129). `Beamtalk`, `Workspace`,
`Transcript` and `SystemNavigation` are ordinary sealed, stateless classes:
every operation is a `class sealed` method sent to the class itself, there is no
instance to construct, and `Beamtalk new` (etc.) is a compile error. They are
not injected names, so they resolve exactly like `Integer` does and mean the same
thing in the REPL, `beamtalk run`, `beamtalk test` and releases. There is no
`current`, `default` or singleton accessor to call first.

| Facade | Purpose | Needs a workspace? |
|--------|---------|--------------------|
| [`Beamtalk`](#beamtalk--system-reflection) | Class registry, help, release reflection | No |
| [`Workspace`](#workspace--project-operations) | Loading, testing, bindings, flush/change log | Yes (except `isAvailable`) |
| [`Transcript`](#transcript--the-repls-shared-log) | REPL shared log; day-0 output convenience | Only `recent` / `clear` |
| [`SystemNavigation`](#systemnavigation--cross-class-code-queries) | Cross-class code queries | No |

Facts about the BEAM node or the running program are on `Node` and `Program`, and
logging control is on `Logger`; none of these are on `Beamtalk`.

### `Beamtalk` — System reflection

Provides access to the class registry, documentation and release provenance.
Analogous to Smalltalk's `Smalltalk` global. Works everywhere, with no workspace.

| Method | Returns | Description |
|--------|---------|-------------|
| `version` | `String` | Beamtalk version string |
| `allClasses` | `List(Class)` | All registered classes (class objects) |
| `classNamed: #Name` | `Class` or `nil` | Look up a class by name (Symbol or String) |
| `help: aClass` | `String` | Class documentation: name, superclass, method signatures. Accepts a class, a Symbol or a String |
| `help: aClass selector: #sel` | `String` | Documentation for a specific method |
| `erlangHelp: "module"` | `String` | Type signatures and EEP-48 docs for an Erlang module |
| `erlangHelp: "module" selector: #fun` | `String` | Documentation for one function of an Erlang module |
| `releaseInfo` | `Dictionary` | This node's release provenance; `#{#release => nil}` on a non-release node (never an error) |
| `shapeManifest` | `Dictionary` | `className -> #{#version, #fields, #migrations}` for every registered project class (ADR 0125 §3.4) |
| `codeMark` | `CodeMark` | A mark of the code loaded now; only for `codeChangedSince:` |
| `codeChangedSince: mark` | `Boolean` | Whether code was loaded since the mark was taken |

```beamtalk
Beamtalk version
// => "_"

Beamtalk allClasses includes: Integer
// => true

Beamtalk classNamed: #Counter
// => Counter  // or nil if not loaded

Beamtalk help: Integer
// => "== Integer < Number ==\n_"

Beamtalk help: Integer selector: #+
// => "== Integer >> + ==\n_"
```

A long-running engine that holds processes or blocks can ask whether a reload may be behind a loss.
Code that has been replaced twice is purged: a process still running it is ended, and a block made by
it raises `badfun`. Take the mark no later than you start the process or obtain the block, and keep
it as long as you hold that: one taken anew at each step can miss a reload.

```beamtalk
mark := Beamtalk codeMark
Beamtalk codeChangedSince: mark
// => false
Object subclass: MarkProbe
Beamtalk codeChangedSince: mark
// => true
```

The mark moves before the load's own call returns: for every class load and removal, including a
`code:load_file` or release upgrade of a compiled class, and for a native Erlang module that
`Workspace` loads or removes. A native module loaded by other means does not move it.
Reloading a protocol moves it only through the classes that use it. It may answer
`true` although nothing you use changed, and is always `true` for a mark taken during a load. A mark
means nothing on another node or after a restart.

`aClass beamModuleName` answers the BEAM module that holds a class's compiled code, or `nil`. It is
for tools; the compiler chooses the name.

`Beamtalk` has no namespace-snapshot accessor. Use `Beamtalk classNamed:` / `Beamtalk allClasses`
for the class registry, or `SystemNavigation` for queries over it.

**Logging and debug control are on `Logger`, not `Beamtalk`** (ADR 0129 §3,
BT-3653). The selectors are unchanged and, like `Logger info:`, need no
workspace:

| Method | Returns | Description |
|--------|---------|-------------|
| `Logger logLevel` / `Logger logLevel: level` | `LogLevel \| #all \| #none` / `Nil` | Read / set the OTP primary log level |
| `Logger logFormat` / `Logger logFormat: format` | `LogFormat` / `Nil` | Read / set the log output format |
| `Logger debugTargets` | `List(Symbol)` | Debug targets available to enable |
| `Logger enableDebug: target` / `Logger disableDebug: target` | `Nil` | Turn debug logging on or off for a target; see [Debug targets](beamtalk-tooling.md) |
| `Logger activeDebugTargets` | `List(Symbol)` | Targets with debug logging currently on |
| `Logger disableAllDebug` | `Nil` | Turn all debug logging off |

### `Workspace` — Project operations

Provides file loading, testing, bindings and the flush/change-log loop. Scoped to
the running workspace: every selector raises a structured `no_workspace` error where
no workspace runs (e.g. `beamtalk test`); `Workspace isAvailable` asks without
raising. It works under `beamtalk run`, `workspace` and `release` modes.

Facts about the BEAM node or the running program are **not** on `Workspace`
(ADR 0129 amendment): node introspection lives on [`Node`](#node-introspection-adr-0129-amendment)
and the root supervisor on `Program rootSupervisor`.

| Method | Returns | Description |
|--------|---------|-------------|
| `isAvailable` | `Boolean` | True iff a workspace is running on this node. Never raises |
| `load: "path"` | `List(Behaviour)` or Error | Compile and load one `.bt` file; a directory raises `eisdir` (use `sync` for a project) |
| `newClass: source at: path` | `List(Behaviour)` | Create a brand-new class from source at `path`; logs a `kind: #'new-class'` ChangeEntry (ADR 0082) |
| `moveClass: AClass to: "path"` | `Behaviour` | Move a class's declaration to another file (ADR 0114) |
| `classes` | `List(Behaviour)` | All loaded user classes (those with a recorded source file) |
| `testClasses` | `List(Behaviour)` | Loaded classes that inherit from `TestCase` |
| `bindings` | `BindingsView` | Live, write-through view of the `bind:as:` entries (see [Sessions and binding layers](#sessions-and-binding-layers-adr-0081)) |
| `bind: value as: #Name` | `Nil` | Register a value under a name for REPL evals. Refuses any registered class name (`name_conflict`) |
| `unbind: #Name` | `Nil` | Remove a registered name; raises if it is not found |
| `currentSession` | `Session` or `nil` | The calling process's REPL session (same value as `Session current`); `nil` outside a REPL eval |
| `sessions` | `List(Session)` | All live REPL sessions as `Session` values |
| `sync` | `Dictionary` | Incrementally compile the project's changed files (`:sync`) |
| `recheckImage` | `Dictionary` | Whole-image type re-check, with `checked` / `stale` / `findings` (ADR 0105) |
| `test` | `TestResult` | Run all loaded test classes |
| `test: AClass` | `TestResult` | Run a specific test class |
| `changes` | `ChangeLog` | Pending in-memory changes (ADR 0082) — see [Saving live edits back to disk](#saving-live-edits-back-to-disk--compilesource-changelog-and-flush-adr-0082) |
| `flush` | `FlushResult` | Write every durable + flushable ChangeEntry back to its source file (ADR 0082) |
| `flush: filter` | `FlushResult` | Flush a subset (Class / Symbol kind / `#{#file => path}`) |
| `flush: filter confirmDestructive: bool` | `FlushResult` | Flush a subset, confirming destructive entries (ADR 0113) |
| `flushIncludingDestructive` | `FlushResult` | Flush including destructive entries (ADR 0113) |
| `autoflush` | `Boolean` | Workspace setting (default `false`); persists across restarts |
| `autoflush: enabled` | `Boolean` | Toggle write-through: every durable patch immediately flushes (best-effort) |
| `startSupervisor: AClass` / `stopSupervisor: AClass` | `Supervisor` / `Nil` | Attach / stop a supervisor under the workspace supervisor |
| `dependencies` | `Dictionary(String, Package)` | Direct dependency packages of the workspace |

<!-- btskip: reads files that a checkout does not have -->
```beamtalk
Workspace isAvailable
// => true  // false under `beamtalk test`, where every other selector raises no_workspace

Workspace load: "examples/counter.bt"
// => #(Counter)  (Counter is now registered)

Workspace classes includes: Counter
// => true

Workspace testClasses includes: CounterTest
// => true

(Workspace test: CounterTest) failed
// => 0  (all tests pass)

Node current actors unwrap size
// => 3  (number of live actors; see Node introspection below)
```

### Text and bytes (`Console`)

Text is UTF-8. Every launcher (`beamtalk run`, `beamtalk test`, releases, the escript) boots the node with `-kernel standard_io_encoding unicode`, so `Console printLine: "café"` writes the UTF-8 bytes `63 61 66 c3 a9` to a pipe, a file or a terminal alike, and `Console readLine` decodes UTF-8 from stdin. `String` is text; `Binary` is bytes. Files are byte-oriented: `File readBinary:` / `writeBinary:` move bytes unchanged, and decoding to a `String` is an explicit, checked step (`File readAll:` and `Binary asString` answer an error `Result` for invalid UTF-8). `Binary split:` cuts bytes at a separator without decoding them. File names follow the same rule: `File listDirectory:` and `File readLink:` answer an error `Result` carrying the raw bytes for a name that is not valid UTF-8, never a shortened list. `File isFile:` and `isDirectory:` follow symbolic links; `File isSymlink:`, `readLink:`, `entryType:` and `info:` look at the link itself (`info:` answers a `FileInfo` with `type`, `size`, `isExecutable`, `mode`, `inode` and `device`). `File makeLink:to:` (hard) and `makeSymlink:to:` create links; the first argument is the new name. `File delete:`, `deleteAll:` and `rename:to:` act on a link itself and never on its target, unless the path is written with a trailing `/`, which names what the link points at (`deleteAll: "link/"` then deletes the target's contents). A path names the file whose name is the UTF-8 bytes of the `String`, whatever the locale, so non-ASCII names work under `LANG=C`.

**Arguments, environment variables and file names.** These are UTF-8 too, whatever the locale: every launcher boots the node with `+fnu`, so a program started with no locale (`LC_ALL=C`, a minimal container, cron, ssh) gets the same text as one started in a UTF-8 terminal. Bytes that are not valid UTF-8:

- A program argument cannot be a `String`, so the program ends with `invalid_argument` ("Program argument is not valid UTF-8") and exit status 1 before `main:` runs. `beamtalk run` refuses it itself, with exit status 2.
- An environment variable is read as Latin-1: the bytes `61 ff` answer `"aÿ"`.
- A file name is an error `Result` carrying the bytes, as above.
- The current directory must have a UTF-8 path. In one that has not, Erlang/OTP fails while it starts, prints an error report and does not exit. The same happens to any Erlang program in a UTF-8 locale.

On macOS and Windows Erlang uses Unicode for these by default, so there the locale never mattered.

**Reading input.** `Console readLine` answers one line of stdin with its newline stripped, or `nil` at end of input. `Console readAll` answers everything left on stdin as one `String`, line endings kept, or `""` at end of input. Use `readAll` for a program that consumes piped input as a whole (a filter, a parser): it reads through the same io server in large chunks, several times faster than joining `readLine` results, and it can follow `readLine` calls, answering what they left. `Console linesDo: [:line | ...]` runs a block with each line left on stdin. It answers the same lines as a `readLine` loop. On a pipe or a terminal the block runs with each line as soon as it arrives (`tail -f log | program`), at about the speed of that loop. When stdin is redirected from a file (`program < file`), it reads a megabyte at a time, several times faster (on Windows, line by line). What it has read past the current line stays with the calling process, so a block may call `readLine` itself, and after a block that leaves early (`^`, an exception) `readLine`, `readAll` and `linesDo:` in that process go on with the following line. Under the REPL stdin is closed, so `readLine` answers `nil`, `readAll` answers `""` and `linesDo:` runs no block. So do they in a release started with `foreground`, and in a program started without an input (`< /dev/null`, `< NUL`, a scheduled task) by `beamtalk run`, as an escript, or by a release's `eval` or `rpc`, and always under `beamtalk test`. On Windows, start an escript by its `.cmd` file for that: with `escript name < NUL`, what the program prints after its first read is lost.

**Asking for a terminal.** `Console isTerminal`, `isErrorTerminal` and `isInputTerminal` answer whether stdout, stderr and stdin are a terminal rather than a pipe or a file; each can be redirected alone. `Console columns` answers the width of the terminal the program writes to, or `nil` without one. Use them to write colours or progress lines for a person only, and to ask a question only when someone can answer:

```beamtalk
esc := (Character value: 27) asString
bold := [:text | Console isTerminal ifTrue: [esc ++ "[1m" ++ text ++ esc ++ "[0m"] ifFalse: [text]]
Console printLine: (bold value: "done")
```

They answer for the program's own streams under `beamtalk run`, as an escript and in a release. A release started with `foreground` has an empty stdin, so `isInputTerminal` is `false` there. Code in a REPL or under `beamtalk run --connect` runs in the workspace's node, which cannot know the caller's terminal: the three answer `false` and `columns` answers `nil`.

**Writing bytes.** `Console print:` and `printLine:` write *text*, so a `Binary` that is not valid UTF-8 cannot go through them. Use `Console writeBytes:` for an image, gzip data or a binary protocol: it writes the `Binary` to stdout unchanged, whatever its byte values, and returns `nil`. A `String` is a `Binary`, so `writeBytes:` writes its UTF-8 bytes; any other value raises `type_error`. There is no byte path for stderr.

```beamtalk
Console writeBytes: (Binary fromBytes: #(104, 105, 10))
// => nil
```

`writeBytes:` switches the device to latin1 (a byte pass-through) for the one write and then restores the previous encoding. The switch, write and restore run in a helper process under a node-local lock, so a caller that is killed mid-write cannot leave stdout in latin1 and concurrent `writeBytes:` calls take turns. Text another process prints during the write is written as latin1: code points up to U+00FF come out as single non-UTF-8 bytes, and a code point above U+00FF cannot be encoded, so that other write may fail with an `io_error`. The lock is node-wide, so a device that never answers stalls every `writeBytes:` caller. In the REPL the capture device refuses the switch and re-encodes as UTF-8, so a byte above 0x7F is not written unchanged there: use `writeBytes:` from `beamtalk run` programs and scripts.

**Invalid UTF-8 on input.** Not detected yet. When a stdin line is not valid UTF-8 the BEAM decodes it as latin1 before `Console readLine` sees it, so `0xFF` reads as `ÿ` and the result is a valid but wrong `String`. This is a limitation of stdin only: the shared `user` io device does not give the raw bytes. Read input that may not be UTF-8 as bytes instead, from a file with `File readBinary:` or from a socket, and decode it explicitly: `Binary asString` answers an error `Result` naming the bad offset, and `Binary asStringLossy` replaces each invalid sequence with U+FFFD and always answers a `String`.

**Windows.** Piped and redirected output is UTF-8 bytes on every platform; the reader decodes it. The console's own code page is a property of the console, not of the process, and Beamtalk does not change it (a deliberate choice for now: no `SetConsoleOutputCP` in the CLI, no `chcp` around the BEAM in the `.cmd` launcher; it will be revisited if a Windows user reports a problem): on a legacy code page (conhost with an OEM page) non-ASCII output can be shown wrongly even though the bytes are right. Run `chcp 65001` first, or use Windows Terminal. Windows PowerShell 5.1 decodes a native command's output with `[Console]::OutputEncoding`, so set `[Console]::OutputEncoding = [Text.UTF8Encoding]::new()` before running `beamtalk run`; PowerShell 7 needs nothing.

### `Transcript` — The REPL's shared log

`Transcript` is a sealed, stateless class-side facade (ADR 0129 §5). It has no
instance, no stream protocol and no capture API. Its behaviour depends on whether
an interactive workspace is running:

| Selector | In an interactive workspace | Elsewhere (`run`, `test`, releases) |
|----------|-----------------------------|-------------------------------------|
| `show: value` | Appends the value's text to the workspace transcript | One Logger `notice` event, domain `[beamtalk, user, transcript]` |
| `cr` | Appends a newline | No-op |
| `showCr: value` | `show:` then `cr` | One Logger event |
| `recent` | The buffered lines (`List(String)`) | Raises `no_workspace` |
| `clear` | Empties the buffer | Raises `no_workspace` |

```beamtalk
Transcript showCr: "Hello"
Transcript show: "a"; cr; show: "b"
Transcript recent
```

Outside a workspace the Logger route prints plain text, one line per event, so two
consecutive `show:` sends are two events, not one line. Each send writes to stdout
before it returns, as `Console` does: no line is dropped, what one process prints
through the two stays in order, and a reader that doesn't keep up slows the program
down. A process started from another node (from a remote shell, say) prints here in
the same way, and also sends each line to that node, to the process's group leader, so
it appears where `Console` output does. So `bin/<name> rpc` prints on its stdout what
the entry, and the processes it starts, print through `Transcript`. The printing
process does not wait for that node: a reader there that has stopped, or gone, does not
hold up the program, and what it has not yet read waits on that node. Silencing or redirecting the output is
ordinary Logger configuration on the transcript domain, on the node that prints; it
covers both copies. (A release whose `sys.config` gives `beamtalk_transcript_log`
another handler module sends the other node's copy through OTP's `logger_proxy`, whose
queue drops events when very many wait.)

**Guidance:** `Transcript` exists for newcomers and REPL use. Programs should use
`Logger` (structured logging, ADR 0064) for diagnostics and `Console` for plain
stdout/stderr. The `show:` / `showCr:` convenience methods on `Object` delegate to
`Transcript`. There is no `showLine:`; use `showCr:`.

### Node introspection (ADR 0129 amendment)

Reads of *node* state are per-node queries on `Node` (ADR 0126), not `Workspace`
selectors. Every one answers a `Result` on every receiver, including
`Node current`, so a selector has one return type; a peer is reached via `erpc`
and its failures come back as `Error` values (`node_down`, `timeout`,
`resource_error`, `insecure_distribution`, `remote_code_mismatch`), never raised. They work in every
boot context, including `beamtalk test`.

| Method | Returns | Description |
|--------|---------|-------------|
| `aNode actors` | `Result(List(Actor), Error)` | Every live actor on the node (runtime-owned actor registry) |
| `aNode actorsOf: AClass` | `Result(List(Actor), Error)` | Live actors of the class or a subclass |
| `aNode actorAt: pidStr` | `Result(Actor \| Nil, Error)` | The live actor with that pid string, or `nil` |
| `aNode processes` | `Result(SupervisionTree, Error)` | The node's `default`-scope supervision tree (ADR 0092) |
| `aNode supervisors` | `Result(List(Supervisor), Error)` | Root application supervisor plus workspace-attached ones |
| `aNode shapeSkew` | `Result(Integer, Error)` | Classes whose shape version differs from this node's (ADR 0126 §8) |
| `Node connected` | `List(Node)` | Visible connected peers (replaces `Workspace nodes`) |

`aNode actors` lists **every** live actor, whereas `Actor allRegistered` /
`Actor allRegisteredOn: aNode` list only the **name-registered** ones (`Actor named:`).
The root supervisor and the declared supervisor class are program/manifest facts:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `Result ok: #(...)` vs `Result ok: #(Actor(Counter, 0.`) -->
```beamtalk
Node current actors unwrap size          // every live actor on this node
Node current actorsOf: Counter           // => Result ok: #(...)
Node connected collect: [:n | n shapeSkew unwrap]
Program rootSupervisor                   // running application's root supervisor, or nil
(Package named: "my_app") supervisorClass  // declared [application] supervisor class, or nil
(Package named: "my_app") repository       // the address of its source in beamtalk.toml, or nil
```

### Class-based reload via `Behaviour >> reload`

Every class records the source file it was compiled from. You can reload a class
directly via a message send — no file path needed:

| Method | Returns | Description |
|--------|---------|-------------|
| `sourceFile` | `String` or `nil` | Path the class was compiled from; `nil` for stdlib/dynamic classes |
| `reload` | `self` | Recompile from `sourceFile`, hot-swap BEAM module |

<!-- btskip: example output is illustrative and differs from a live run (e.g. `"examples/counter.bt"` vs `nil`) -->
```beamtalk
Counter sourceFile
// => "examples/counter.bt"

Counter reload
// => Counter  (recompiled and hot-swapped)

Integer sourceFile
// => nil  // stdlib built-in, no source file

Integer reload
// => Error: Integer has no source file — stdlib classes cannot be reloaded
```

Hot-swap semantics follow BEAM conventions: live actors running the old code
continue their current message; the next dispatch uses the new code.

#### `removeFromSystem` — removing a whole class (BT-785, ADR 0113)

`removeFromSystem` tears a class down entirely: stops its live actors and
what its constructors made, purges the BEAM module, and purges every derived
registry (xref, protocol conformance, compiler cache, workspace
source). It is a hard, unconditional refusal for stdlib classes and
classes with subclasses — there is no in-memory-but-non-flushable
escape hatch.

It also refuses while any supervisor still holds a child of the class (a
static child spec, a `DynamicSupervisor` child, or a child started through a
`withClassMethod:` factory), including supervisors nested anywhere in a tree
and a `transient` child that has exited normally but whose spec remains
([BT-4936](https://linear.app/beamtalk/issue/BT-4936)). The error names the
supervisor and the child, and nothing is stopped or removed. Remove the child
from the supervisor first (`terminateChild:` then `deleteChild:`), then remove
the class. Unsupervised actors of the class are stopped as before.

A constructor of the class that is still running is waited for, for 5 seconds.
Then `removeFromSystem` raises a `timeout` error, and the class stays. Its
unsupervised actors have been stopped by then. Remove the class again once the
constructor has ended.

If a process still runs a method of the class, the class is removed all the same
and the removal is in the ChangeLog, but its code can't be unloaded.
`removeFromSystem` then raises an error that says so.

<!-- btskip: does not run as written: Cannot remove stdlib class 'Integer' -->
```beamtalk
Counter removeFromSystem   // => nil  // Counter class removed; refuses if Counter has subclasses
Integer removeFromSystem   // => Error: cannot remove stdlib class
```

A protocol is different: it is edited in its source file for now. `removeFromSystem`
takes a protocol of your own out of the running system, and says which file still declares
it. Nothing is recorded, so a flush doesn't touch the file, and edits of the protocol that
weren't saved are dropped. `Workspace sync` loads the protocol again, and says so, for as
long as the file declares it.

A successful removal of a class also logs a durable `kind: #'remove-class'` ChangeEntry
(ADR 0113 Phase 1) — the same audit-trail-is-unconditional rule every other
in-memory mutation follows. Flushing that entry deletes the class's `.bt`
file, which is why it needs its own confirmation gesture — see
[Destructive flush — `flushIncludingDestructive` and `confirmDestructive`](#destructive-flush--flushincludingdestructive-and-confirmdestructive-adr-0113)
below.

For removing a single method while keeping the class, see
[`removeSelector:` / `removeSelector:ifAbsent:`](#removing-methods--removeselector-and-removeselectorifabsent-adr-0112)
above.

A pending (unflushed) `#'remove-class'` entry is revertable, same as any other
ChangeLog entry: `Workspace changes revert: anEntry` recompiles and reinstalls
the whole class from the entry's recorded prior source, reusing the same
install path `newClass:at:` uses (ADR 0113 Phase 3). Before reinstalling, the
runtime checks that nobody else changed the file; if it was edited externally
(another session, git, an editor) while the removal sat pending, `revert:`
raises a structured error instead of silently discarding the external edit —
the class stays removed and the original entry stays pending (BT-3213). Your
own unsaved edits of the class from before the removal are no external edit:
the class comes back with them, and they are pending again (BT-7156). Once
flushed — the `.bt` file actually deleted — the entry is pruned from the
active view and `revert:` has nothing left to act on; recovering a flushed
removal is git's job. The class's older unsaved edits go with it: they are no
longer pending, and `revert:` can't undo them. `removeSelector:`'s `#'remove-method'` entries are
revertable the same way (they re-install the removed method's recorded prior
body).

#### Renaming a class or method — `renameTo:`, `renameSelector:to:`, and `moveClass:to:` (ADR 0114)

`renameTo:` (class rename) and `renameSelector:to:` / `renameSelector:to:ifAbsent:`
(method rename) give a class or method a new identity in place — unlike
`removeFromSystem` + `newClass:at:`, which would lose instance identity,
in-place undo, and any automatic reference fixing. Both compute their
rewrite sites from the same xref infrastructure `SystemNavigation` exposes
above (`referencesTo:`, `sendersOf:`, `implementorsOf:`) rather than a new
query, follow `removeSelector:`'s established shape (sealed class-side
methods, return the receiver for chaining, raise a structured
`#beamtalk_error{}` — reusing `removeSelector:`'s `selector_not_found` kind —
on an absent source, paired with an `ifAbsent:` escape hatch), and — like
`removeFromSystem` — never touch disk on their own; the resulting entry
needs its own confirmed destructive flush (below) to reach disk.

<!-- btskip: syntax sketch, not a complete evaluable program -->
```beamtalk
sealed renameTo: aNewName :: Symbol -> Behaviour
sealed renameSelector: aSelector :: Symbol to: aNewSelector :: Symbol -> Behaviour
sealed renameSelector: aSelector :: Symbol to: aNewSelector :: Symbol
    ifAbsent: absentBlock :: Block(T) -> Behaviour | T
```

**Receiver and side**, for `renameSelector:to:`, mirrors `removeSelector:`:
`Counter renameSelector: #a to: #b` touches the instance-side table,
`Counter class renameSelector: #a to: #b` touches the class-side table.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Counter renameTo: #Accumulator
Counter renameSelector: #increment to: #incrementBy
Counter class renameSelector: #ofSize: to: #withCapacity:
```

Classes and protocols of the standard library can't be removed, renamed or moved.
`renameTo:` and `moveClass:to:` take only a class. Protocols and `type` aliases of your own
are renamed and moved in their source file for now: change it and load it again.

A live rename changes classes only. When a protocol or a `type` alias uses the class,
`renameTo:` is refused, and so is undoing a rename when one uses the new name; the error
names them. That includes an alias typed at the prompt: type it again without the class first.
Undoing a rename changes only what the rename changed. When other code uses the
new name too, whether it began to since the rename or did so before, the undo is refused and
names that code. If that code means this class, rename the class back instead, which changes
it too. If not, take the name out of it first.

A collision with an existing name is refused, loudly, the same way
`removeFromSystem` refuses a name it can't act on:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Counter renameTo: #Accumulator
// => Error: cannot rename Counter to Accumulator — Accumulator already exists

Counter renameSelector: #increment to: #decrement
// => Error: Counter already defines #decrement locally — refusing to overwrite

Counter renameSelector: #bogus to: #anything
// => Error: selector_not_found

Counter renameSelector: #bogus to: #anything ifAbsent: ["not found"]
// => "not found"
```

The new name is checked again once the rename holds its locks, so a class
another session loads under that name while the rename waits is refused
rather than overwritten (BT-5829). Reverting a `rename-class` entry likewise
refuses when a class already has the name it would restore.

**A rename is complete or refused.** A class with a source is compiled again under its new name,
also when it has no file because it was typed at the prompt. A class made with
`Object classBuilder` has no source, and its definition moves to the new name as it is. When a
compiled class's source isn't available, `renameTo:` raises an error and nothing changes. Undoing
a rename follows the same rule: it is refused when the class was redefined the other way since.

**ClassBuilder replaces the source too.** When `Object classBuilder … register` redefines a class
that was loaded or typed, that class no longer has a source: `Counter >> increment => …` is then
refused, since patching the old source would undo the redefinition. Load the file again to go
back to it.

**The old name is free after a rename.** A new class under it shares no code with the renamed
one: load a file that defines `Counter` after `Counter renameTo: #Accumulator`, and there are
two classes, each with its own methods, actors and unsaved edits. This is so in either order,
after a flush and after a restart. Two things made before the rename still go by the old name:

- a value (an instance of a `Value` class) holds the name of its class: what it answers is not
  defined until there is a new `Counter`, and then it is one;
- an actor goes on running, belongs to the renamed class and is removed and updated with it
  (also when the class is loaded again, from any file),
  but a reference to it from before the rename answers the old name to `class`.

**No class is its own superclass.** A definition or a rename that would put a class below itself
is refused with an error, and nothing changes. This counts the old name of a renamed class: after
`Counter renameTo: #Tally`, `Counter subclass: Tally` names `Tally` itself.

**A class that its file no longer defines stays.** When you change `Counter` to `Tally` in
`counter.bt` and load the file, `Tally` is new and `Counter` is still there, unchanged. The load
warns: `Counter is no longer defined in src/counter.bt; it stays in this workspace until you
remove it (Counter removeFromSystem)`. To keep the actors, use `renameTo:` instead.

`renameSelector:to:` renames the definition and every `self`/`super` send it
can prove reaches it, or nothing. When one of those sends cannot be rewritten
the rename is refused before anything changes, rather than leaving that send
on the old selector to raise `does_not_understand` (BT-5819, BT-5832). That
happens when the send is in source the rename cannot rewrite: a default method
of a protocol the class `uses:`, or a live patch not yet in the class's tracked
source. It also happens when the compiler cannot answer, and with no compiler
the refusal is `no_workspace`. Update that send first, then rename.

**`renameTo:` rewrites every in-project reference it can find, immediately, in
memory** — constructor/message sends, type annotations (including generic
parameters like `List(Counter)`), superclass declarations, the types and default
values of fields, and same-file `>>` declarations. `referencesTo:` finds those in
methods, and the compiler those in class declarations. A class live-patched via `>>` since its last full compile is a
real, accepted residual-risk gap here (`referencesTo:`'s reference-indexing
channel is unconditionally empty for live patches), the same category of
accepted risk `removeSelector:`'s dangling senders already carry, just
concretely named.

A protocol or a `type` alias that uses the class refuses the rename, and the error names
it: a live rename changes classes only. Rename the class in the files then, for example
with the editor's Rename Symbol, and run `Workspace sync`.

The reference positions come from the compiler's syntax tree, not from a text
match, so the class's name inside a string literal, a `//` or `///` comment, or
a `#Counter` symbol is left as written. A symbol is data, and it may name
anything, so a class rename never rewrites it; the language server's rename
behaves the same way. `renameSelector:to:` likewise rewrites only the sends the
compiler finds, never a selector named in a string, comment or symbol. Both
runtime renames and the language server's rename run the cases in
`runtime/apps/beamtalk_runtime/test/fixtures/rename_references_conformance.json`.

**`renameSelector:to:` auto-rewrites only structurally-safe `self`/`super`
sends — not every textual sender `sendersOf:` finds.** `sendersOf: #sel`
returns every send of that selector name anywhere in the project, regardless
of which class's implementation the sender actually meant to call —
auto-rewriting all of them would risk silently corrupting unrelated, working
code that happens to share a selector name. `renameSelector:to:` therefore
splits the results into two tiers, reported on the resulting ChangeEntry:

- **Confirmed (`sites`, rewritten):** the definition itself, plus every
  `self`/`super` send whose owner is the renamed class or a transitive
  subclass — **only when no class in that subclass tree also implements the
  same selector on the same side** (an override anywhere in the hierarchy
  means a `self`/`super` send could be intercepted before reaching this
  class's implementation, so none of that selector's `self`/`super` sites are
  safe to auto-rewrite, not even ones on the class itself).
- **Candidate (`candidate_sites`, reported for review, never auto-rewritten):**
  every send through an arbitrary-expression receiver, every FFI call site,
  every field whose default value sends the selector (`self` and `super` have no
  meaning there, so its receiver is always another object),
  every `self`/`super` send whose owner falls outside the renamed class's
  hierarchy, and — when the selector is overridden anywhere in the subclass
  tree — every `self`/`super` send for that selector regardless of owner.

`candidate_sites` is exactly `removeSelector:`'s dangling-sender risk made
visible rather than silent: nothing there is rewritten or written by flush,
but a caller inspecting the returned `ChangeEntry` (`Workspace changes` —
below) sees both counts and can patch the review list manually via
`compile:source:`, the same way any other live patch is made.

**`Workspace moveClass: aClass to: aNewPath`** relocates a class's `.bt` file
without changing its name — the pure file-move counterpart to `renameTo:`,
useful when only where a class lives on disk should change:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Workspace moveClass: Counter to: "src/math/counter.bt"
```

**Refusal is decided per primitive**, by whether the in-memory effect alone
is safe against a class the project doesn't own the *callers* of:

| Primitive | Stdlib | Dynamic (`ClassBuilder`) | Dependency |
|---|---|---|---|
| `renameTo:` | Refuses | Allowed, not flushable | Refuses |
| `renameSelector:to:` | Refuses (no stored source) | Refuses (no stored source) | Refuses (no stored source) |

`renameTo:` refuses a stdlib or dependency class outright — the xref index
only covers in-project source, so its site-discovery can never be complete
for a class whose callers might live outside the project.
`renameSelector:to:` needs the class's stored source, so a stdlib, dependency or `ClassBuilder` class is refused with "Class source not available".

A successful rename logs a durable `kind: #'rename-class'` /
`#'rename-method'` ChangeEntry — the same audit-trail-is-unconditional rule
`removeFromSystem` follows — carrying the multi-file `sites` list flush will
apply and (for `rename-method`) the `candidate_sites` review list above. Both
kinds join `removeFromSystem` in Tier 2 (below): flushing rewrites every
confirmed site across however many files it spans (a class rename also moves
the `.bt` file itself), which is why it needs its own confirmation gesture.
Like a pending class removal, a pending rename entry is revertable —
`Workspace changes revert: anEntry` splices every one of the entry's own
recorded `sites` back to its own prior body, at its own recorded location,
rather than re-running `renameTo:`/`renameSelector:to:` (which would
re-compute site discovery against post-rename state and could disagree with
what the original rename actually touched).

#### Destructive flush — `flushIncludingDestructive` and `confirmDestructive` (ADR 0113)

Every flushable ChangeEntry classifies into one of two tiers:

| Tier | Entries | File survives? | Gate |
|------|---------|-----------------|------|
| 1 | patches, `newClass:at:`, `removeSelector:` (`#'remove-method'`) | Yes — excising a recorded span leaves the file in place, mechanically identical to a patch | None — `Workspace flush` applies it directly |
| 2 | `removeFromSystem` (`#'remove-class'`), `renameTo:` / `Workspace moveClass:to:` (`#'rename-class'`), `renameSelector:to:` (`#'rename-method'`) | No — a class removal deletes the `.bt` file; a rename rewrites one or more files (a class rename also moves the file itself) | Explicit `confirmDestructive` |

`Workspace flush` (no argument) applies only Tier 1. A pending Tier 2 entry is
left pending and reported in the summary's `#skipped` field
(`#{#seq, #class, #reason => "destructive"}`), distinct from a conflict:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Counter removeFromSystem                          // memory step: unconditional, as above
Workspace flush
=> _   // FlushResult with skipped: #(#{#reason => "destructive", ...})
       // Counter.bt is untouched; the removal stays pending.
```

An edit made after a pending rename waits for it. After
`Counter renameSelector: #a to: #b`, or `renameTo:` and `moveClass:to:`, a
plain `Workspace flush` lists a later edit that builds on the rename under
`skipped`, with the reason `made after the rename of …`.
`Workspace flushIncludingDestructive` writes the rename and the edit, in the
order they were made. `revert:` goes back the same way: undo the edit first,
then the rename.

Reaching Tier 2 always requires an explicit gesture — never a workspace
setting or environment variable:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Workspace flushIncludingDestructive               // unscoped: applies every pending
                                                    //   Tier 1 + Tier 2 entry
Workspace flush: Counter confirmDestructive: true  // scoped to one class
Workspace changes flushKinds: #( #'remove-class' ) confirmDestructive: true
                                                    // scoped to one kind
```

`flushIncludingDestructive` is a bare unary selector rather than a keyword
message — once the call is unscoped there is no class/kind/file argument left
to attach a `confirmDestructive:` keyword to. The scoped two-keyword forms
(`flush:confirmDestructive:`, `flushKinds:confirmDestructive:`) compose
`confirmDestructive` as one more independent filter dimension on top of the
existing `flush:` / `flushKinds:` mechanisms, the same way `flushKinds:`
already composes entry-kind and author-kind filters.

`autoflush: true` never implies `confirmDestructive: true` — Tier 1 still
autoflushes immediately; a class removal always needs its own, separate
confirmation regardless of the `autoflush` setting. Class-removal deletion is
staged (same-filesystem rename, then unlink) so a crash between the two steps
leaves a recoverable file, never a partial or silent loss; a re-flush finishes
the delete. See [ADR 0113](ADR/0113-destructive-workspace-operations.md) for
the full design, including the external-edit conflict table and delete
atomicity — and [ADR 0114](ADR/0114-class-and-method-rename.md) for how
`renameTo:`/`renameSelector:to:` extend this same tier and gate to genuinely
multi-file staging.

**Editor integration (LSP):** flush uses typed `workspace/applyEdit` resource
operations for structural file changes: a `Workspace newClass:at:` flush emits
a `CreateFile` operation (BT-3212), and a `remove-class` Tier 2 destructive
flush emits a `DeleteFile` operation (BT-3209), so the editor can distinguish
file creation and deletion from ordinary content edits. Both fire regardless of
whether the file was open in the editor. A `rename-method` flush emits a
`TextDocumentEdit` per confirmed site (BT-3275); a `rename-class` flush emits
whole-document `TextEdit`s (through the `changes` map) for cross-file reference
rewrites and a custom
`beamtalk-lsp/documentMoved` notification (`{oldUri, newUri}`) for the moved
declaration file — replacing the `RenameFile` op that silently no-ops in VS
Code when the old path is already gone (BT-3285). Ordinary method patches
continue to use the generic `TextEdit` shape. Ordinary patches, `rename-class`
reference rewrites and `rename-method` sites are all gated on the file being open.

### `Program` — This running program (ADR 0099 §2)

`Program` names the running program in every execution context. Besides
`commandName` and `exit` / `exit:`, `Program package` returns the program's
root `Package` (`Package named: <root package>`), so a program can reach its own
manifest facts without hard-coding its name:

<!-- btskip: does not run as written: This program has no root package -->
```beamtalk
Program package version
```

Every launcher records the root package as the `beamtalk_runtime` app-env key
`root_package` from the Rust-parsed `beamtalk.toml` (`beamtalk repl`,
`beamtalk run` script and service modes, `beamtalk workspace create`, the
escript bootstrap; `beamtalk release` writes it into `sys.config`) and loads the
package's `.app`. It never returns `nil`; it raises a structured error instead:

| Kind | When |
|------|------|
| `no_program_package` | No project (bare `beamtalk repl`) |
| `ambiguous_program_package` | `beamtalk test` runs several packages at once (a single package under test is the root) |
| `package_not_loaded` | The root package's `.app` is not on the code path (run `beamtalk build`) |

`Package classes` reads the `classes` list of the package's `.app`, which
`beamtalk build` writes. A workspace `sync` (`load-project`, `Workspace sync`,
`:sync`) refreshes that in-memory list from the live class registry, so a class
added to the project's `src/` appears in `Package classes` after the sync
without a rebuild. A class defined only by evaluating source in the REPL is
listed once it is synced from a file; the `.app` file on disk is only rewritten
by `beamtalk build`.

#### `Program exit:` / `System halt:` (ADR 0099 §3, BT-3634)

`Program exit: N` triggers a graceful shutdown (`init:stop(N)`) when the program
owns the node. `System halt: N` is an immediate stop that flushes Logger handlers
first.

| Context | `Program exit: N` | `System halt: N` |
|---------|-------------------|-------------------|
| `beamtalk run` (script) | Stops with exit status `N` | Immediate halt with status `N` |
| `beamtalk run .` while the service starts | Stops with exit status `N` | Raises `unsupported` |
| Running `beamtalk run .` service | As in a workspace: ends only the session; an actor raises `program_exit_outside_entry` | Raises `unsupported` |
| Release `foreground` / `eval` | Stops with exit status `N` | Immediate halt with status `N` |
| Escript | Stops with exit status `N` | Immediate halt with status `N` |
| Actor in a node-owning context | Stops the node gracefully | Immediate halt |
| Workspace (actor send) | Raises `program_exit_outside_entry` | Raises `unsupported` |
| `beamtalk test` | Raises `#program_exit` with `status` | Raises `unsupported` |
| Release console REPL | Ends this session; the release node keeps running | Allowed (the release owns the node) |

While a service starts, `Program exit: N` on the start's own call chain (the
root supervisor's and its children's `childSpecs` and `initialize`) is a
deliberate end: `beamtalk run .` prints the errors logged during the start
(`Logger error:`) and exits `N`. With status `0` it prints one line, since the
service is not running. An error that stops the start is reported the same way,
as a crash, with exit status `1`. A `Program exit:` from an actor is not on
that call chain.

### `SystemNavigation` — Cross-class code queries

`SystemNavigation` provides Smalltalk-style live-image queries over the loaded
class registry. It is a stateless class-side facade (ADR 0129): every query is a
`class sealed` method sent to the class itself — there is no instance to
construct, and `SystemNavigation new` is a compile error. The class is a plain
value, so `nav := SystemNavigation` and `nav actorClasses` work too.

| Method | Returns | Description |
|--------|---------|-------------|
| `allClasses` | `List(Behaviour)` | All registered classes (class objects) |
| `actorClasses` | `List(Behaviour)` | Classes whose superclass chain includes `Actor`, sorted alphabetically |
| `dnuHandlers` | `List(Behaviour)` | Classes that locally override `doesNotUnderstand:args:`, sorted alphabetically |
| `implementorsOf: #sel` | `List(Behaviour)` | Classes that define the given selector |
| `sendersOf: #sel` | `List(Dictionary)` | `#{#class, #selector, #line}` for every method body that sends `#sel` |
| `messagesSentBy: aMethod` | `List(Dictionary)` | `#{#selector, #line}` for every message send in `aMethod`'s body — the outgoing-call dual of `sendersOf:`. `aMethod` must be a `CompiledMethod` (e.g. `Counter >> #increment`). Excludes Erlang FFI sends |
| `referencesTo: aClass` | `List(Dictionary)` | `#{#class, #selector, #line}` for every method body that references the class name |
| `announcementsSentBy: aClass` | `List(Behaviour)` | Distinct `Announcement` subclasses that `aClass` statically emits via `announce:` / `announceAndWait:` / `announceAndWait:timeout:`, sorted by name — the publisher-side dual of `AnnouncementNavigation`. Advisory: only constructor-call arguments (`announce: (PriceChanged newPrice: 42)`) resolve; `Dynamic`/indirect arguments are skipped |
| `announcementSitesSentBy: aClass` | `List(Dictionary)` | `#{#class, #selector, #line, #announcementClass}` for every resolvable announcement emission within `aClass` — the site-level form of `announcementsSentBy:` |
| `ffiSitesFor: aSpec` | `List(Dictionary)` | `#{#class, #selector, #line}` for every method body that calls Erlang `module:function` (optionally arity-qualified, e.g. `"lists:reverse/1"`) |
| `fieldReadersOf: #slot in: aClass` | `List(Dictionary)` | `#{#class, #selector, #line}` for every method that reads field/class var `#slot` while scanning `aClass` + subclasses on instance and class sides |
| `fieldWritersOf: #slot in: aClass` | `List(Dictionary)` | `#{#class, #selector, #line}` for every method that writes field/class var `#slot` while scanning `aClass` + subclasses on instance and class sides |
| `methodsMatching: aRegex` | `List(Dictionary)` | `#{#class, #selector}` for every method whose source matches the regex |
| `selectorsMatching: pattern` | `List(Symbol)` | Selectors matching a case-insensitive substring (e.g., `"print"`) |
| `classesInPackage: aPackage` | `List(Behaviour)` | Class objects belonging to package `aPackage` (Symbol or String; ADR 0070) |
| `subclassesOf: aClass in: aPackage` | `List(Behaviour)` | Subclasses of `aClass` that live in package `aPackage` (`allSubclasses` filtered by package) |

Body-based queries (`sendersOf:`, `referencesTo:`, `ffiSitesFor:`,
`methodsMatching:`, `announcementsSentBy:`, `announcementSitesSentBy:`, and the
selector audits on `SelectorAudit`) scan instance-side and class-side method bodies.
They don't list uses in a class declaration: its superclass, or the type or default
value of a field (`field: made = Counter new`).
`fieldReadersOf:in:` and `fieldWritersOf:in:` scan `aClass` + subclasses on
instance/class sides. Each result's `#class` field is the class object for an
instance-side hit and the metaclass object (`Counter class`) for a class-side
hit.

`announcementsSentBy:` is a deliberately *advisory* static analysis of a dynamic
language — the publisher-side dual of `AnnouncementNavigation`'s runtime
subscription queries. It resolves an `announce:` argument to its `Announcement`
subclass only when the argument is a constructor call on a bare class reference
(`announce: (PriceChanged newPrice: 42)` or `announce: PriceChanged new`). A
`Dynamic`-typed or indirect argument (`announce: someVar`, `perform:`-style
dispatch) is unresolvable by construction and is silently skipped, so the result
is discoverability, never a sound or exhaustive emission contract.

<!-- btskip: example output is illustrative and differs from a live run (e.g. `#(Object, Integer, String, ...` vs `#(Array, Bag, Binary, Bindings`) -->
```beamtalk
nav := SystemNavigation

nav implementorsOf: #printString
// => #(Object, Integer, String, ...)

nav sendersOf: #increment
// => #(#{#class => CounterTest, #selector => #testIncrement, #line => 12}, ...)

nav referencesTo: Counter
// => #(#{#class => CounterTest, #selector => #setUp, #line => 5}, ...)

nav methodsMatching: (Regex from: "printString") unwrap
// => #(#{#class => Object, #selector => #printString}, ...)

nav selectorsMatching: "print"
// => #(#printString, #printOn:, ...)

nav messagesSentBy: (Counter >> #increment)
// => #(#{#selector => #+, #line => 2}, ...)

nav announcementsSentBy: PriceTracker
// => #(PriceChanged, ...)  (distinct Announcement subclasses PriceTracker emits)

nav announcementSitesSentBy: PriceTracker
// => #(#{#class => PriceTracker, #selector => #notify, #line => 4, #announcementClass => PriceChanged}, ...)

SelectorAudit unimplementedSelectors
// => #()  (empty = no typos in the loaded registry)

SelectorAudit unusedSelectors
// => #(#{#class => MyLib, #selector => #helperNoOneCalls}, ...)

nav actorClasses
// => #(Actor, ClassBuilder, MyActor, ...)

nav dnuHandlers
// => #(ErlangModule, ProtoObject, TimeoutProxy, ...)

nav classesInPackage: #stdlib
// => #(Actor, Array, ...)

nav subclassesOf: Number in: #stdlib
// => #(Character, Float, Integer)

nav fieldReadersOf: #value in: Counter
// => #(#{#class => Counter, #selector => #getValue, #line => 5}, ...)

nav fieldWritersOf: #value in: Counter
// => #(#{#class => Counter, #selector => #increment, #line => 3}, ...)

nav ffiSitesFor: "lists:reverse"
// => #(#{#class => MyList, #selector => #reversed, #line => 7}, ...)
```

### `SelectorAudit` — System-wide selector audits

`SelectorAudit` holds the two audits that read the whole class registry for
selector mismatches. Like `SystemNavigation` it is a stateless class-side
facade (ADR 0129): send the query to the class, there is no instance. They
moved here from `SystemNavigation` (BT-6268), which no longer answers them.

| Method | Returns | Description |
|--------|---------|-------------|
| `unimplementedSelectors` | `List(Dictionary)` | Selectors sent but defined nowhere — a typo-finder lint. Each row is `#{#selector, #sites}`, with `#{#class, #selector, #line}` sites |
| `unusedSelectors` | `List(Dictionary)` | Selectors defined but sent nowhere — dead-method candidates. Each row is `#{#class, #selector}` |

The examples above show both queries.

### Sessions and binding layers (ADR 0081)

A free identifier in a REPL expression (`x`, `answer`, `Counter`) resolves through
**three tiers**, in this order:

| Tier | Owner | Source | Accessor |
|------|-------|--------|----------|
| 1. **Session locals** | the session (per connection) | `x := 42` typed in the shell | `Session current bindings` |
| 2. **Workspace bindings** | the workspace (shared) | `Workspace bind: v as: #name` entries | `Workspace bindings` |
| 3. **Class registry** | the runtime | every loaded class (`Counter`, `Integer`, `Transcript`, `Beamtalk`, `Workspace`) | `Beamtalk allClasses` |

An earlier tier **shadows** a later one: a local named `answer` hides a workspace
binding of the same name. A name found in no tier raises
`undefined_variable`.

Only tiers 1 and 2 are REPL-specific. Method bodies and batch-compiled code (a
`.bt` file under `beamtalk run`, `beamtalk test` or a release) use **only the class
registry**, so `Transcript`, `Beamtalk`, `Workspace` and `SystemNavigation` resolve
there exactly as `Integer` does. They are classes, not entries in a binding layer,
so `Workspace bindings` does not list them.

#### `Session` — a first-class session value

`Session` is a factory, mirroring `Date today` / `Smalltalk current`: two
class-side methods return a session *value* you then message. There is **no**
class-side operation mirror (no `Session bindings`). Workspace-wide bindings are
workspace state, reached via `Workspace bindings`.

| Class method | Returns | Description |
|--------------|---------|-------------|
| `Session current` | `Session` or `nil` | The calling process's session; `nil` outside a REPL eval (compiled code has no session) |
| `Session withId: anId` | `Session` or `nil` | Look up a session by its protocol id; `nil` if unknown or no longer alive |

| Instance method | Returns | Description |
|-----------------|---------|-------------|
| `bindings` | `BindingsView` | Live view of this session's locals (the `x := 42` layer) |
| `resolve: #name` | `Object` | Resolve a name the way bare-name lookup does (locals → workspace bindings → classes). Shares the one resolver with bare-name lookup, so it raises `undefined_variable` for a name that resolves nowhere — exactly as typing the bare name would |
| `clear` | `nil` | Clear this session's locals (workspace bindings remain) |
| `id` | `String` | Stable session identifier (matches the protocol session id) |

<!-- btskip: example output is illustrative and differs from a live run (e.g. `#(#x)` vs `#(_b, w, points, numbers, gree`) -->
```beamtalk
x := 42
// => 42

Session current bindings keys
// => #(#x)

Session current bindings at: #x
// => 42

Session current resolve: #Transcript
// => Transcript  // the class, from the class registry

Session current resolve: #notDefinedAnywhere
// => Error: Undefined variable: notDefinedAnywhere

Session current clear
// => nil
```

Outside a REPL eval (e.g. in a `.bt` file run via `beamtalk run`), `Session
current` returns `nil`. Guard with `ifNotNil:` rather than a predicate:

```beamtalk
Session current ifNotNil: [:s | s clear]
```

#### `BindingsView` — a live, write-through Dictionary view

Both `Session current bindings` and `Workspace bindings` return a `BindingsView`:
a small Dictionary-protocol value (`at:`, `at:put:`, `removeKey:`,
`includesKey:`, `keys`, `values`, `size`, `do:`) backed by live state. `at:put:`
returns the value put; `removeKey:` returns `nil`.

```beamtalk
// Session-local write — DEFERRED to end of eval, visible on the NEXT line:
Session current bindings at: #y put: 99
// => 99
y
// => 99

// Workspace-binding write — SYNCHRONOUS (routes through bind:as:),
// visible immediately on the next line:
Workspace bindings at: #answer put: 42
// => 42
answer
// => 42
```

**One documented asymmetry under the shared type:** session-local writes are
deferred to the end of the current eval (the eval worker holds a state
snapshot), so a same-expression read-back sees the *old* value; workspace-binding
writes hit shared ETS immediately. `bind:as:` and `Workspace bindings at:put:` refuse
to shadow any registered class name (`name_conflict`), whether the class comes from the
stdlib, the project or a dependency. A class defined *after* a binding of the same name
wins instead: the stale binding is removed (and a warning logged) so the class is never
hidden:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Workspace bindings at: #Workspace put: nil
// => Error: Workspace is a class name and cannot be shadowed by a binding
```

#### Cross-session access (read-only)

`Session withId:` returns another session by id — used by tooling (LSP, VS Code)
to read the user's session from a separate completion session. Cross-session
**reads** are allowed; **writes** raise `cross_session_mutation_unsupported`:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `cross-session READ, allowed` vs `#()`) -->
```beamtalk
// Pick a session that is NOT this one — session ordering is not guaranteed, so
// `sessions first` could be the current session, where a write would succeed
// (self-session) rather than raise. Tooling normally already knows the target id.
myId    := Session current id
otherId := (Workspace sessions collect: [:s | s id]) detect: [:each | each /= myId]
other   := Session withId: otherId

other bindings keys          // => cross-session READ, allowed
other bindings at: #x put: 9 // => Error: Cannot mutate another session's bindings
```

### REPL shortcuts (`:` commands) are thin wrappers

The REPL `:` commands are convenience aliases that desugar to the native message sends:

| REPL shortcut | Beamtalk native equivalent |
|---------------|---------------------------|
| `:sync` | `Workspace sync` |
| `:unload Counter` | *(removes the class; no single message-send form)* |
| `:test` | `Workspace test` |
| `:test CounterTest` | `Workspace test: CounterTest` |
| `:help Counter` | `Beamtalk help: Counter` |
| `:help Counter increment` | `Beamtalk help: Counter selector: #increment` |
| `:changes` | `Workspace changes` |
| `:dirty` | `Workspace changes dirtyMethods` |
| `:flush` | the `flush` operation (same effect as `Workspace flush`) |
| `:flush Counter` | the `flush` operation scoped to a class (`Workspace flush: Counter`) |
| `:flush #'new-class'` | the `flush` operation scoped to an entry kind (`Workspace flush: #'new-class'`) |
| `:flush #increment` | the `flush` operation scoped to a method selector (`Workspace flush: #increment`) |
| `:flush Counter>>#increment` | the `flush` operation scoped to one method of one class |
| `:flush #{ #file => "path" }` | the `flush` operation scoped to a file (`Workspace flush: #{ #file => "path" }`) |

The native forms work from compiled code, scripts, and actor methods — not just
the REPL.

---

## Actor Observability and Tracing (ADR 0069)

The `Tracing` class provides actor observability and performance telemetry. It is a sealed, class-only facade (like `System` and `Logger`) — all methods are class-side, there are no instances. See [ADR 0069](ADR/0069-actor-observability-and-tracing.md) for the full design. To emit your own application events, use `Telemetry` ([Application Telemetry Events](#application-telemetry-events-adr-0069-amendment)).

Tracing is opt-in, at two levels. While both are off (the default) an actor send does no tracing work beyond reading one flag ([ADR 0069 amendment, BT-5984](ADR/0069-actor-observability-and-tracing.md#amendment-2026-12-12-aggregates-are-opt-in-bt-5984)):

- **Aggregate stats** — per-class, per-method exact call counts and durations. Turned on with `Tracing enableStats` (or the app env `{beamtalk_runtime, tracing_stats, true}` at boot). They are recorded directly on the send path and do not depend on the opt-in actor-dispatch telemetry events ([below](#application-telemetry-events-adr-0069-amendment)). While they are off `stats`, `statsFor:`, `slowMethods:`, `hotMethods:` and `errorMethods:` answer empty (`#{}` or `[]`, never an error).
- **Detailed trace events** — individual call/return/error records captured to a ring buffer, plus per-actor aggregates. Requires explicit `Tracing enable`, which implies `enableStats`.

`bottlenecks:`, `healthFor:` and `systemHealth` read live process state, so they work with both levels off.

### Finding What Is Slow: `Tracing profile:`

Start here. `Tracing profile: [ ... ]` turns the per-class stats on for one block, runs it, puts the stats back as they were (also when the block raises), and answers a `TracingProfile`: the block's value, its wall time and the methods that cost the most.

<!-- btskip: does not run as written: Undefined function: bt@counter>>spawn -->
```beamtalk
c := Counter spawn
profile := Tracing profile: [10 timesRepeat: [c increment]. c getValue]
profile value
// => 10
profile
// => Profile: 0.412 ms wall, value 10
//      method                            calls    total us     mean us  errors
//      Counter>>increment                   10         212      21.200       0
//      Counter>>getValue                     1          18      18.000       0
profile methods first
// => #{#class => "Counter", #selector => #increment, #calls => 10, #total_us => 212, #mean_us => 21.2, #errors => 0}

// The 3 most expensive methods instead of 10
Tracing profile: [workload run] top: 3
```

- `methods` is a list of dictionaries, ordered by total time then call count, at most `top` (default 10). `errors` counts calls that raised or timed out. `profile asDictionary` is `#{#value, #wall_ms, #methods}`, the shape the MCP `profile` tool returns.
- Only what ran during the block is counted. Earlier activity is excluded, and stats that were already on stay on with their numbers untouched. A block that raises restores the stats, then re-raises.
- Profiles may overlap (nested, or from several processes). Each one reports everything that ran on the node in its own window.
- Only actor sends are counted. A block passed to `profile:` can read variables of the surrounding code but not assign them (ADR 0133): return the value from the block instead.
- A non-Block argument raises `type_error`; `top:` must be a positive Integer.
- The same report is available from MCP (`profile`, and `profile: true` on the `test` tool) and the CLI (`beamtalk test --profile`, in `--format json` as `profile`). See [surface parity](development/surface-parity.md).

### Tracing Lifecycle

```beamtalk
// Record only the per-class aggregates (cheap; no per-actor rows or events)
Tracing enableStats
// => nil

// Check if stats are recorded
Tracing isStatsEnabled
// => true

// Stop recording them (stats, hotMethods: etc. then answer empty)
Tracing disableStats
// => nil

// Enable detailed trace capture (implies enableStats)
Tracing enable
// => nil

// Check if tracing is active
Tracing isEnabled
// => true

// Disable trace capture (class aggregates continue if stats are on;
// per-actor detail is dropped)
Tracing disable
// => nil

// Clear all trace events and aggregate stats
Tracing clear
// => nil
```

### Aggregate Stats (Opt-In)

Aggregate stats are collected for every actor dispatch while stats are on (`Tracing enableStats`, or `Tracing enable`), even when trace capture is disabled. They are off by default. They include call counts, total duration, min/max/average times, and error counts. Stats are keyed by class: one `"class:<Class>"` entry per class with per-method figures. While tracing is enabled, `stats` additionally holds one entry per pid with live actors' per-actor detail.

<!-- btskip: example output is illustrative and differs from a live run (e.g. `#{...}  (Dictionary keyed by "` vs `#{}`) -->
```beamtalk
// All stats: class entries while stats are on, plus per-actor entries while tracing is enabled
Tracing stats
// => #{...}  (Dictionary keyed by "class:<Class>", and by pid while enabled)

// Stats for a specific actor (only collected while tracing is enabled;
// answers #{} when tracing or stats are off)
Tracing statsFor: myCounter
// => #{...}
```

### Trace Event Queries

When trace capture is enabled, individual call events are recorded to a ring buffer. These are available for querying even after the actor has stopped.

<!-- btskip: example output is illustrative and differs from a live run (e.g. `#(...)` vs `#()`) -->
```beamtalk
// All captured events (newest first)
Tracing traces
// => #(...)

// Events for a specific actor
Tracing tracesFor: myCounter
// => #(...)

// Events for a specific actor + method
Tracing tracesFor: myCounter selector: #increment
// => #(...)
```

### Analysis Methods

Analysis methods compute rankings from aggregate stats. Each takes a limit parameter for the number of results.

<!-- btskip: example output is illustrative and differs from a live run (e.g. `#(...)` vs `#()`) -->
```beamtalk
// Top N methods by average duration (slowest first)
Tracing slowMethods: 10
// => #(...)

// Top N methods by call count (most called first)
Tracing hotMethods: 10
// => #(...)

// Top N methods by error + timeout rate
Tracing errorMethods: 5
// => #(...)

// Top N actors by message queue length (live snapshot over every
// registered actor, whether or not tracing is enabled)
Tracing bottlenecks: 5
// => #(...)
```

### Live Health

Health methods provide point-in-time snapshots of actor and VM state.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Per-actor health: queue depth, memory, reductions, status
Tracing healthFor: myCounter
// => #{"queue_depth" => 0, "memory_kb" => 10, "status" => #waiting, ...}

// VM overview: schedulers, memory, process count, run queues
Tracing systemHealth
// => #{"scheduler_count" => 8, "process_count" => 42, ...}
```

For a single answer, or for a process that is not an actor, ask the `Pid` or `System`. The `Pid` methods answer a snapshot, or `nil` for a process that has ended. For a pid on another node they ask that node, and raise `node_down` or `timeout` if it cannot answer.

| Method | Returns | Description |
|--------|---------|-------------|
| `actor pid mailboxSize` | `Integer \| Nil` | Messages that wait |
| `actor pid memory` | `Integer \| Nil` | Bytes the process uses, without large binaries |
| `actor pid stackTrace` | `List(StackFrame) \| Nil` | Where the process is now, as `Exception>>stackTrace` lists it |
| `System memory` | `Integer` | Bytes Beamtalk uses in total |
| `System processCount` | `Integer` | Processes on this node |
| `System processorCount` | `Integer` | Processors Beamtalk can use |

```beamtalk
Pid current mailboxSize       // => _
System processCount > 1       // => true
```

### Configuration

The trace event ring buffer has a configurable capacity (default 100,000 events). When full, the oldest events are evicted.

```beamtalk
// Query current buffer capacity
Tracing maxEvents
// => 100000

// Set buffer capacity
Tracing maxEvents: 50000
// => nil
```

### Typical Workflow

<!-- btskip: does not run as written: Undefined function: bt@counter>>spawn -->
```beamtalk
// 1. Create an actor
c := Counter spawn

// 2. Turn on the per-class aggregates (off by default; `Tracing enable` implies this)
Tracing enableStats
10 timesRepeat: [c increment]
(Tracing stats at: "class:Counter") at: "methods"
// => #{"increment" => #{"calls" => 10, ...}, ...}

// 3. Enable trace capture for detailed events
Tracing enable

// 4. Exercise the actor some more
5 timesRepeat: [c increment]

// 5. Query detailed traces
Tracing tracesFor: c selector: #increment
// => #(#{"selector" => "increment", "duration_us" => 38, ...}, ...)

// 6. Find bottlenecks
Tracing slowMethods: 5
// => #(...)

// 7. Clean up
Tracing disable
Tracing clear
```

### Propagated Context (Advanced)

Actor messages automatically carry a propagated context map across boundaries. This is invisible to Beamtalk code — no user action is required. The context enables distributed tracing when OpenTelemetry is added as a project dependency: parent/child span correlation across actor calls works immediately with no Beamtalk changes. See [ADR 0069](ADR/0069-actor-observability-and-tracing.md) for details.

### Relationship to Logging (ADR 0064)

`Tracing` and `Logger` address complementary observability concerns:

| Concern | API | ADR |
|---------|-----|-----|
| **What is happening** — log messages, debug output | `Logger info:`, `Logger enableDebug:` | [ADR 0064](ADR/0064-runtime-logging-control-and-observability-api.md) |
| **How fast is it happening** — timing, call counts, bottlenecks | `Tracing stats`, `Tracing slowMethods:` | [ADR 0069](ADR/0069-actor-observability-and-tracing.md) |

Log output goes to `workspace.log` in a workspace and to stderr in a program (`beamtalk run Class selector`, an escript); `beamtalk test` shows the log of the tests that fail. See [Where log output goes](beamtalk-tooling.md).

Runtime logging configuration lives on class-side `Logger` (BT-3653, [ADR 0129](ADR/0129-class-side-system-facades.md)): `Logger logLevel:`, `Logger logFormat:`, `Logger enableDebug:` / `disableDebug:`, `Logger debugTargets`, `Logger activeDebugTargets`, `Logger disableAllDebug` and `Logger loggerInfo`. These moved from `Beamtalk` with no shim.

---

## Application Telemetry Events (ADR 0069 amendment)

`Telemetry` lets Beamtalk code emit, and attach to, ordinary events on the BEAM [`telemetry`](https://hexdocs.pm/telemetry) bus, the library Phoenix, Ecto and Thousand Island use. Erlang and Elixir handlers, LiveDashboard, StatsD exporters and `opentelemetry_telemetry` see a Beamtalk event exactly as they would one emitted from Erlang. Like `Tracing`, it is a sealed class-side facade with no instances. `Tracing` observes actor dispatch; `Telemetry` is the event bus for your own application events. See the [ADR 0069 amendment](ADR/0069-actor-observability-and-tracing.md#amendment-2026-10-21-application-events-bt-4025).

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// Emit one event
Telemetry execute: #(#myapp, #cache, #miss)
  measurements: #{#count => 1}
  metadata: #{#key => "user:1"}
// => nil

// Time a block: emits [myapp, query, start] and [myapp, query, stop]
Telemetry span: #(#myapp, #query) metadata: #{#table => #users} do: [3 + 4]
// => 7
```

- **Event names** are a non-empty List of Symbols (`#(#myapp, #cache, #miss)`), passed to `telemetry` as the atom list `[myapp, cache, miss]`. There is no dotted shorthand. Any other value raises a `TypeError` (`#type_error`).
- **Measurements** are a Dictionary with Symbol keys; **metadata** is any Dictionary. Both are passed through unchanged.
- **`span:metadata:do:`** answers the block's value. The `start` event carries `#monotonic_time` and `#system_time`; `stop` carries `#monotonic_time` and `#duration` (native time units) and the same metadata. If the block raises, the span emits `exception`, whose metadata adds `#kind`, `#reason` and `#stacktrace`, and re-raises the original error unchanged (in a cast or `handleInfo:` the actor still crashes, ADR 0134). A `^` out of the block is a normal return: the span emits `stop`. All three events share one `#telemetry_span_context` reference. The block is passed to another method, so it cannot assign the method's locals ([ADR 0133](ADR/0133-scope-of-captured-variable-mutation-in-blocks.md)); use its value instead.

### Attaching handlers

```beamtalk
seen := Ets new: #seen type: #set
(Telemetry attach: #auditMisses to: #(#myapp, #cache, #miss) do: [:event :measurements :metadata |
  seen at: #last put: metadata]) unwrap
Telemetry execute: #(#myapp, #cache, #miss) measurements: #{#count => 1} metadata: #{#key => "k"}
(seen at: #last) at: #key
// => "k"
Telemetry detach: #auditMisses
// => nil
```

- `attach:to:do:` answers `Result ok: nil`, or `Result error:` with kind `#handler_exists` when the id is already attached. `attach:toAll:do:` takes a List of event names. Handler ids are Symbols or Strings. `detach:` is idempotent.
- The handler runs **synchronously in the emitting process**, so keep it short (hand work to an actor if it is slow).
- If a handler raises, `telemetry` logs the error and **detaches** it; the emitter is not affected.
- A handler is not re-entered by an emit it causes itself (for example a handler on `#(#beamtalk, #actor, #dispatch, #stop)` that sends to an actor), so it cannot recurse without bound.
- The runtime's actor-dispatch events (`#(#beamtalk, #actor, #dispatch, #start)`, `#stop`, `#exception`) are **opt-in** ([ADR 0069 amendment, BT-4113](ADR/0069-actor-observability-and-tracing.md#amendment-2026-10-28-dispatch-events-are-opt-in-bt-4113)): every actor send would pay for them otherwise. Attaching a handler to one of them through `Telemetry` turns them on, and detaching the last such handler turns them off again; `Tracing enable` also turns them on. Erlang or Elixir code that attaches with `telemetry:attach/4` must set the app env `{beamtalk_runtime, dispatch_telemetry, true}` or call `beamtalk_telemetry:enable_dispatch_events/0`. The `Tracing` aggregates do not depend on them. The actor start and stop events (`#(#beamtalk, #actor, #lifecycle, #start)` and `#stop`) are opt-in in the same way ([ADR 0069 amendment, BT-4997](ADR/0069-actor-observability-and-tracing.md#amendment-2026-11-17-lifecycle-startstop-events-are-opt-in-bt-4997)): a `Telemetry` handler on one of them turns them on; Erlang or Elixir code sets the app env `{beamtalk_runtime, lifecycle_telemetry, true}` or calls `beamtalk_telemetry:enable_lifecycle_events/0`. `Tracing`, its aggregates and the `ActorSpawned` / `ActorStopped` announcements do not depend on them; the `#kill` event is always emitted.
- The handler block belongs to the code that created it: after redefining that class, attach the handler again.
- The runtime's own handler ids (the ones `Tracing` relies on) are reserved: `attach:` and `detach:` refuse them with `#reserved_name`.
- Exporters (StatsD, Prometheus, OpenTelemetry) are still attached in Erlang. Attaching from Beamtalk is mainly for tests and in-image consumers.

### Skipping work nobody listens to

`Telemetry hasHandlers: eventPrefix` answers whether any handler (Beamtalk, Erlang or Elixir) is attached to an event whose name starts with `eventPrefix`, like Elixir libraries' `:telemetry.list_handlers/1` check. An emitter can use it to skip a span's timestamps and metadata when nobody listens. `eventPrefix` is a non-empty List of Symbols, as for `span:`.

```beamtalk
Telemetry hasHandlers: #(#myapp, #nobodyListens)
// => false
```

`Telemetry` is `native: beamtalk_telemetry`: each method is a `self delegate` pass-through to the runtime module ([`native:` for stateless Objects](beamtalk-native-erlang.md#native-stateless-objects--native-for-object)), so a wrapped error names `Telemetry` and the selector. An emit costs about 0.2–0.4 µs more than a raw `telemetry:execute/3` (`docs/development/benchmarks.md`).

---

## Announcements — Typed Events (ADR 0093)

Announcements are Beamtalk's **typed publish/subscribe substrate** — a first-class
Observer pattern. One part of a program (or the runtime itself) says *"X
happened"* by announcing a typed event; other parts react by subscribing to that
event's class. It is Pharo's `Announcements` + `SystemAnnouncer`, adapted to the
BEAM: subscriptions are process-rooted and cleaned up by `monitor`, dispatch runs
caller-side off concurrent ETS reads (no central bottleneck), and crashing
handlers are isolated. See [ADR 0093](ADR/0093-announcements-event-substrate.md)
for the full design.

The substrate lives in the **core image** (stdlib + runtime), not an optional
package, because the *system* publishes through it — so it is always available,
no dependency to add.

### Events — subclass `Announcement`

An **announcement** is an immutable, typed payload describing a fact. Subclass
`Announcement` and add `field:` slots for the event's data. Because
`Announcement` is a `Value`, you get keyword-constructor ergonomics and `field:`
accessors for free:

```beamtalk
Announcement subclass: PriceChanged
  field: newPrice :: Number = 0

event := PriceChanged newPrice: 42
event newPrice    // => 42
event class       // => PriceChanged
```

### Announcer — a per-instance dispatcher

`Announcer new` mints a fresh dispatcher handle (an opaque identity handle, like
`Pid`). Subscribe with `when:do:`, publish with `announce:`:

Run the block below inside one method, one test or one REPL input: a subscription lives only as long as the process that made it (see the Liveness note under *Announcements vs `telemetry`*).

<!-- btskip: example output is illustrative and differs from a live run (e.g. `true` vs `false`) -->
```beamtalk
a := Announcer new

// Subscribe: returns a Subscription token. The handler block receives the event.
sub := a when: PriceChanged do: [:e | Transcript showCr: "now " ++ e newPrice printString]
sub class       // => Subscription
sub isActive    // => true

// Publish asynchronously (fire-and-forget). Every matching subscriber runs.
a announce: (PriceChanged newPrice: 42)    // prints "now 42"

// Stop listening.
sub unsubscribe
sub isActive    // => false
```

### Subscription protocol

| Message | Meaning |
|---|---|
| `when: aClass do: aBlock` | Evaluate `aBlock` with the event on each announcement of `aClass` (or a subclass). |
| `when: aClass send: sel to: receiver` | Send `sel` to `receiver` with the event as the sole argument. |
| `when: aClass doOnce: aBlock` | Deliver exactly once, then auto-unsubscribe. Consumed atomically under concurrent announcers. |
| `announce: anEvent` | Publish asynchronously — returns immediately. Each subscription's handler runs one announcement at a time, in the order one sender announced them; a slow handler delays only its own subscription (ADR 0093, BT-6007). |
| `announceAndWait: anEvent` | Publish synchronously — block until every handler completes (default 5 s timeout). |
| `announceAndWait: anEvent timeout: ms` | Synchronous publish with a custom per-handler timeout (Integer milliseconds or a `Duration`). |
| `unsubscribe: receiver` | Remove every subscription `receiver` holds on this announcer. |

Each `when:…` returns a **distinct** `Subscription` — a process may hold several
to the same class, and re-subscribing never silently replaces an earlier one.

### Synchronous vs asynchronous

`announce:` is asynchronous: it returns immediately. Each subscription's handler
runs in that subscription's own delivery process, one announcement at a time and
in the order one sender announced them, so a slow or crashing handler never
blocks the publisher or other subscriptions (ADR 0093, BT-6007).
`announceAndWait:` is synchronous — it waits for every handler,
with per-handler fault isolation and a timeout, so a wedged handler can never
hang the caller:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
a announceAndWait: (PriceChanged newPrice: 99)
// returns only after all handlers have run (or timed out)
```

A subscription made **inside** a block handler belongs to the outer
subscription, not to the single event: it survives after the handler returns,
keeps receiving later announcements, and ends when the outer subscription ends
(`unsubscribe:`, the outer subscriber's death, or a `doOnce` outer's one event).
A handler that subscribes on every event therefore adds one subscription per
event for the life of the outer one (ADR 0093, BT-6021).

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
a when: Login do: [:e |
  a when: Click do: [:c | Transcript show: "click after login"]]
// each Login adds a Click subscription that lives until the Login
// subscription ends — subscribe once, or unsubscribe, to avoid piling up
```

A crashing handler is logged and isolated — other subscribers still run, and the
announcer is unaffected:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
a when: PriceChanged do: [:e | e boom]   // this handler will crash
a announce: (PriceChanged newPrice: 1)
// other subscribers still run; the crash is logged, not propagated
```

### MRO matching — subscribe to a superclass

Dispatch walks the event's superclass chain at announce time, so subscribing to a
**superclass** receives every subclass event. Delivery is de-duplicated per
subscription:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
Announcement subclass: UIEvent
UIEvent subclass: ButtonClicked
  field: buttonId :: String = ""

a when: UIEvent do: [:e | Transcript showCr: "ui event"]
a announce: (ButtonClicked buttonId: "submit")   // matches — "ui event"
```

### SystemAnnouncer — watch the runtime live

`SystemAnnouncer current` is the singleton bus the **runtime itself** publishes
onto. System facilities announce well-known discrete events; a tool subscribes
once and filters by event class instead of wiring bespoke notification channels:

As with any subscription, it lives only as long as the process that made it: at the REPL, subscribe and trigger the event in one input (see the Liveness note under *Announcements vs `telemetry`*).

<!-- btskip: does not run as written: Undefined function: bt@counter>>spawn -->
```beamtalk
SystemAnnouncer current when: ActorSpawned do: [:e |
  Transcript showCr: e actorClass asString
]
Counter spawn    // the subscription fires: prints "Counter"
```

The system event classes (all `Announcement` subclasses):

| Event | Fields | Announced when |
|---|---|---|
| `ActorSpawned` | `actorClass`, `pid` | a Beamtalk actor starts |
| `ActorStopped` | `actorClass`, `pid`, `reason` | an actor stops |
| `ClassLoaded` | `className` | a class is loaded into the image |
| `ClassRemoved` | `className` | a class is removed |
| `BindingChanged` | `name`, `value`, `sessionId` | a workspace variable is assigned |
| `FlushCompleted` | `files` | `Workspace flush` finishes writing source files |
| `ObjectStateChanged` | `pid`, `actorClass`, `changedSlots` | a *watched* actor commits a state write (opt-in via `beamtalk_object_watch`) |
| `SupervisionChildAdded` | (see ADR 0092) | a supervised child is added |
| `SupervisionChildCrashed` | (see ADR 0092) | a supervised child crashes |
| `SupervisionChildNameHeld` | `supervisor`, `childId`, `childClass`, `name`, `holderNode` | a supervised `scope: #global` child is not started because another node holds its name (ADR 0126, BT-5729) |
| `NodeUp` | `node` | a visible node connects (ADR 0126 §8; hidden nodes never announce) |
| `NodeDown` | `node`, `reason` | a visible node's connection is lost (`reason` is OTP's `nodedown_reason`, or `#unknown`) |

`SystemAnnouncer` is **async-only**: `announceAndWait:` raises
an `Error` of kind `#unsupported_operation`, because the shared system bus can have many subscribers
and a synchronous gather would be an unbounded process storm under rapid system
events. Use `announce:` for the system bus, or a per-instance `Announcer` when
you need synchronous dispatch.

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
[SystemAnnouncer current announceAndWait: anEvent] on: Error do: [:e | e kind]
// => unsupported_operation
```

### Introspection — the third navigation sibling

The bus is **navigable**, alongside `SystemNavigation` (static classes) and
`ProcessNavigation` (the live supervision tree). There are two levels.

**Object-knows-itself** — a live `Announcer` inspects its own subscriptions:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `a List of SubscriptionNode sna` vs `#()`) -->
```beamtalk
a subscriptions          // => a List of SubscriptionNode snapshots
a subscribersOf: PriceChanged   // => subscriptions to exactly PriceChanged
a subscriptionCount      // => total live subscriptions on the bus
```

**Navigator-discovers-system** — `AnnouncementNavigation` queries the graph:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `distinct event types in use` vs `#(ActorSpawned, ActorStopped, `) -->
```beamtalk
AnnouncementNavigation default subscribersOf: ActorSpawned
AnnouncementNavigation default announcedClasses    // => distinct event types in use
AnnouncementNavigation of: anAnnouncer             // scope to one announcer
```

Each query returns a read-only snapshot of immutable `SubscriptionNode` value
records (`announcementClass`, `announcer`, `subscriber`, `handlerKind`, `once`).
To *act* on a subscription you cross back to the live `Subscription` token or the
`Announcer` — the read-vs-mutate rule shared by all three navigators:

<!-- btskip: does not run as written: 'first': List is empty -->
```beamtalk
node := (a subscribersOf: PriceChanged) first
node announcementClass   // => PriceChanged
node subscriber          // => a Pid
node handlerKind         // => #do      (one of #do | #send | #doOnce)
node once                // => false
```

### Announcements vs `telemetry` (ADR 0069)

Beamtalk has two event buses; reach for the right one. **Measure** with
`telemetry` (spans, counters, durations — [Actor Observability and
Tracing](#actor-observability-and-tracing-adr-0069)); **react** with
Announcements (typed domain events you subscribe to in app logic):

| | `telemetry` (ADR 0069) | Announcements (ADR 0093) |
|---|---|---|
| Purpose | Measurement — spans, counters | Typed domain events you react to |
| Event identity | string list `[beamtalk, actor, dispatch]` | `Announcement` subclass (typed, MRO) |
| Delivery | sync, fire-and-forget | async or sync; isolated; monitored |
| Liveness | none (module-fun handlers) | `monitor`-based per subscriber |

> **Liveness note.** A subscription is bound to the *subscribing* process and
> auto-removed when that process dies — no manual cleanup leaks. In the REPL each
> turn evaluates in a fresh worker process, so a subscription made at one prompt
> is gone by the next; subscribe, announce, and observe within a single
> expression (or from a long-lived actor) when you need a subscription to persist.
>
> **Per-instance isolation.** Each `Announcer new` mints an independent
> dispatcher — subscriptions on announcer A are never matched by an `announce:`
> on announcer B, even for the same event class. `SystemAnnouncer` is the
> canonical multi-subscriber bus for system-wide events. Cross-node delivery to
> a *connected* node works. The optional
> [`beamtalk-announcements`](https://github.com/jamesc/beamtalk-announcements)
> package adds `RecordingAnnouncer` (a test double that records instead of
> dispatching) and `AnnouncementTelemetry` (re-emits announcements as
> `telemetry` events). Partition tolerance and replay are planned for that
> package (BT-4600).

---

## Distribution — Location-Transparent Actors (ADR 0126)

Beamtalk actors are **location-transparent**: the same `.` (sync) and `!`
(cast) sends that work between local actors work identically against an actor
running on another BEAM node in the cluster. There is no special "remote actor" type — an `Actor`
reference is an `Actor` reference, whether the process behind it lives here or
across the network.

A runnable three-node example, with a CI end-to-end run, is
[`examples/cluster`](../examples/cluster/README.md): a coordinator farms jobs
out to two worker nodes, loses one mid-call, and reassigns the work.

Distribution builds directly on the supervision, announcement, and
value-object machinery described earlier in this document; see
[ADR 0126](ADR/0126-distribution-location-transparent-actors.md) for the full
design, including the failure-mode analysis and security model this section
summarizes.

### `Node` — a first-class value

`Node` wraps a BEAM node identity (`name@host`). It is a **value, not a
proxy**: two `Node`s are equal iff their names are equal, and constructing
one never touches the network.

<!-- btskip: example output is illustrative and differs from a live run (e.g. `Node(nonode@nohost)` vs `Node(btdocs_8175@localhost)`) -->
```beamtalk
Node current                                    // => Node(nonode@nohost)
worker := (Node named: #'worker@localhost') unwrap
worker name                                     // => #'worker@localhost'
Node connected                                  // => #()  // visible connected nodes
worker connect                                  // => Result ok: Node(worker@localhost)
worker isConnected                              // => true
worker disconnect                               // => true
```

> **`disconnect` does not keep the node away.** The next send to an actor on
> that node (or `connect`/`ping`) reconnects it automatically (ADR 0126 §9, item 4;
> not when the node runs with `-kernel dist_auto_connect never`), and `NodeUp`
> fires again. Use it to drop a connection, not to fence a node
> off.

`connect` (and `ping`, which auto-connects) apply a security policy (see
Security, below): a same-host connection always succeeds; an off-host
connection is refused with `kind = insecure_distribution` unless this node
runs TLS distribution. Deciding whether a host is this host takes a name
lookup, which is bounded at 2 seconds per address family: a host that has not
resolved by then is treated as off-host. `Node named:` only validates the `name@host` shape and
never touches the network, so it always succeeds for a well-formed name —
reachability is only proven by `connect`/`ping`.

### Remote spawn and lookup

Every actor spawn/lookup class-side selector gains an `on:` variant that
targets a specific `Node`. Syntax, return types, and error kinds mirror the
local form exactly — remote spawn always answers a `Result`, because
reaching another node is an expected failure (ADR 0060), not a programming
error:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
worker := (Node named: #'worker@localhost') unwrap
c := (Counter spawnOn: worker) unwrap
c node                                          // => Node(worker@localhost)
c isRemote                                      // => true
c increment                                     // an ordinary sync send — works identically to a local actor
```

| Selector | Local form | Remote form |
|----------|-----------|-------------|
| Anonymous spawn | `spawn` | `spawnOn: node` |
| Anonymous spawn with state args | `spawnWith: args` | `spawnWith: args on: node` |
| Named + registered spawn | `spawnAs: name` | `spawnAs: name on: node` |
| Lookup by registered name | `named: name` | `named: name on: node` |
| List every registered actor | `allRegistered` | `allRegisteredOn: node` |

**Remote spawn is not idempotent.** A timeout after the far-side spawn
actually succeeded leaves an unowned actor running on the target node — the
spawning session has no way to tell "it never happened" from "it happened,
but the reply was lost". A named spawn (`spawnAs:on:`) retried after
`name_registered` can be recovered with `named:on:`; an anonymous `spawnOn:`
has no such recovery — retry only when idempotency doesn't matter, or use a
named spawn.

**Remote spawn creates no link and no local tracking.** The spawned actor is
never linked back to the spawning process (a link across a node boundary
would turn every partition into a local crash), and the spawning workspace
does not track it — `ActorSpawned` fires on the *target* node, not the
caller's. The actor outlives the spawning session until something else stops
it.

### Cluster-unique names — `scope: #global`

A node-local registered name (`spawnAs:`, ADR 0079) is only visible on the
node that registered it. Requesting `scope: #global` instead registers the
name **cluster-wide**, backed by OTP's `global` module:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
leader := (Scheduler spawnAs: #scheduler scope: #global) unwrap
// from any node in the cluster:
s := (Scheduler named: #scheduler scope: #global) unwrap
s tick
```

`scope: #global` is opt-in — the default stays node-local — and comes with
real operational cost, not just a lookup convenience:

> **Mesh side effects.** `global` keeps a fully connected mesh between every
> node that uses it, and OTP 25+ enables `prevent_overlapping_partitions` by
> default: on partial connectivity, `global` actively **disconnects** nodes to
> restore a consistent view. A program using `scope: #global` will observe
> `NodeDown` events **caused by `global` itself**, not by an actual network
> failure — don't assume every `NodeDown` means a real partition. `global`
> also inherits the full-mesh registry's known scaling limits (every node
> locks the global name table during a registration) — reach for it
> deliberately, not as the default choice for cluster-wide lookup.

> **Connect waits for `global`.** `Node connect` waits up to 5 s for OTP's
> `global` to sync names with the new peer, so a `scope: #global` name
> registered right after `connect` is normally visible from the peer at once.
> If the sync times out, `connect` logs it and answers `ok` anyway.

> **Registration is bounded.** Registering a global name waits for `global`'s
> cluster-wide lock, which another node may be holding. `spawnAs:scope: #global`
> waits at most 5 seconds for it; if the lock is not free by then the new
> actor is stopped and the result is an `Error` tagged `timeout`, whose
> `details` name the requested name. A supervised `withName:scope: #global`
> child in that situation is not started (a warning is logged), like one
> whose name is held on another node.

When a netsplit heals and the same global name was registered on both sides,
Beamtalk's own resolver keeps the registrant on the node whose name sorts
lower (it does not compare start times: they come from different hosts'
clocks, which need not agree) and stops the other with a `#globalNameConflict`
reason — never OTP's default `exit(Pid, kill)`, so the losing actor's
`terminate` still runs and its `ActorStopped` announcement carries the reason.
The one exception: a Beamtalk actor beats a process that is not one (an
actor started by an older runtime during a rolling upgrade, say).

A supervised `scope: #global` child whose name is held on another node — it
lost a heal conflict, or another node's supervisor started first — stays down
rather than restart-looping: its start is ignored, a warning is logged, and
`SupervisionChildNameHeld` is announced with the child's id and the holder's
node. Under `one_for_one` its siblings are unaffected. Nothing watches the
name: the child stays down until a later `restartChild:` finds it free. While
the name is still held, `restartChild:` answers `Result error:` with kind
`#name_registered`, whose `details` `node` is the holder's `Node` (the
announcement's `holderNode`). A start that is ignored because `global`'s
registration lock timed out is only logged, and `restartChild:` answers
`Result ok: nil` for it. A DynamicSupervisor whose child class names its
child (`withName:`, with or without `scope: #global`) starts it only with
the no-arg `startChild`; `startChild:` and `startChild:name:` answer
`#child_start_failed`, whose hint says the child takes no args. When a
`#global` pool child's name is held on another node, `startChild` answers the
same `#name_registered` error and adds no child (no `SupervisionChildAdded`,
no `maxChildren` slot used).

```beamtalk
SystemAnnouncer current when: SupervisionChildNameHeld do: [:e |
  e holderNode ifNotNil: [:holder |
    Transcript showCr: e name asString ++ " is held on "
      ++ holder name asString
  ]
]
```

### The wire — what crosses a node boundary, and what doesn't

A send to a remote actor is encoded before it leaves the sender and decoded
on arrival — transparently, with no change to the sending code. Every
argument and result is walked and classified:

| What you send | Crosses the wire as |
|----------------|---------------------|
| Numbers, Strings, Symbols, `Value` subclasses, `Node` | Copied, `Value` instances enveloped (version-tagged, ADR 0123/0125) |
| Actors, `Pid` | Allowed — pids are node-qualified natively; a registered-name reference is rewritten to carry its origin node |
| A class object (e.g. `Counter`) | Rewritten to a by-name reference, resolved against the **receiving** node's own class registry — a class object never crosses as a remote process reference. One that skips the wire (an FFI or `rpc`/`erpc` result, a raw Erlang message) is its name too, so it is `==` to this node's class of that name and a message to it runs here; if this node has no such class, the message raises `class_not_found` (ADR 0167). From a peer on an earlier release, an object nested deeper than the result itself or an `{ok, _}` payload is not `==` to this node's class, but messages work. Decoding a wire reference to a class not registered on the receiving node raises `class_not_found` |
| A metaclass object (e.g. `Counter class`) | Rewritten to a by-name metaclass reference (`{'$beamtalk_metaclass_ref', Name}`) and resolved to the **receiving** node's own metaclass of that name, exactly as a class object is (BT-5939); the same holds for one that skips the wire. A class not registered on the receiving node raises `class_not_found`. Nodes from before BT-5939 are not supported: they cannot exchange class or metaclass objects with this release (ADR 0158 D2 amendment) |
| Blocks (closures) | Allowed, like Erlang funs — see the caveat below |
| `IoDevice`, `ZlibStream` (`handleScope: #process`) | **Rejected** at encode time: `kind = not_serialisable` |
| `Ets`, `AtomicCounter`, `Timer` (`handleScope: #node`) | **Rejected** at encode time: `kind = not_serialisable` — a handle that names a resource on *this* node is meaningless on another |
| `Port`, `FileHandle`, `Subscription` | Flagged by the compile-time sendability check only. The wire passes them as raw terms, and they do not work on the far node |
| An unassigned `late` slot | Travels as absent; the receiver's first read raises `UninitializedStateError` (kind `#uninitialized_state_error`) |

**A block whose defining class isn't loaded (at the same version) on the node
where it runs raises `kind = remote_code_mismatch`** there — for a block
invoked during the call that received it, that's the callee, relayed back to
the sender like any other callee error; for a block stored and invoked
later, it surfaces wherever it's eventually invoked.

**Version skew is handled per message, not per connection.** An older
envelope is migrated forward through the receiving class's `migrateFromVN:`
chain; a **newer** envelope than the receiver knows is refused *before* any
migration runs, with `kind = shape_version_ahead`. Two directions of that
refusal have distinct consequences:

- **Request direction:** the sync send's reply is the error — the receiving
  actor's state is untouched, it never saw the message.
- **Reply direction — the undecodable-reply caveat:** if the *caller* can't
  decode the reply (a returned Value is newer than the caller knows), **the
  method has already run and the callee's state has already changed** — the
  caller raises `shape_version_ahead` (`details = #{direction => reply}`),
  but the actor it called is not rolled back. This is a second
  possibly-executed failure mode alongside the timeout caveat below; the ADR
  0125 rule (upgrade the *receiving* side of a class first) avoids it for
  requests, and for replies means upgrading a Value's *callers* first.

> **The timeout-vs-`node_down` caveat.** The ordinary 5000 ms sync-send
> timeout (ADR 0043) applies unchanged across the network. Erlang only
> detects a silent partition after `net_ticktime` (default 60 s) — so during
> a real partition, a sync send will normally raise `timeout` **before**
> anything raises `node_down`. These mean different things: `timeout` says
> "no answer arrived in time" (the call may still be running, or may already
> have completed on the far side — a timed-out call is at-most-once-*reply*,
> not at-most-once-*execution*, identical to a local `gen_server:call`
> timeout); `node_down` says "the runtime has confirmed the node is gone".
> Don't treat a `timeout` as proof the remote actor never ran.

**Lifecycle selectors on a remote actor (BT-5192).** `isAlive`, `kill` and
`stop` follow the same rule: when the actor's node cannot be reached they raise
`node_down` (or `timeout` when it does not answer in time), never an answer
that guesses. `isAlive` asks the actor's node (up to 5 seconds) and answers
`true` or `false` from there (an actor found with `named:on:` whose node cannot
be reached raises `node_down` too, rather than answering `false`), and
`aPid isAlive` does the same for a pid of another node; `kill`
raises `node_down` when the kill signal is
lost; `stop` raises `node_down` instead of `actor_dead`. Across a partition
the actor may well still be running.

The class depends only on what happened, never on the selector or on whether
tracing is on (BT-5729): a node
whose connection is gone is `node_down`, a node that does not answer in time
(a partition the net tick has not noticed yet, or an overloaded node) is
`timeout`, and a name not registered on a live node is `no_such_process`.
A node at its process limit has no room for the process that answers a query
(`isAlive` of a pid, looking up a name, the queries on `Node`): that is a
`resource_error`, whose `details` name the `node`, and it can pass.
That holds for a remote pid and for an actor found with `named:on:`, whose
name is looked up on its node first.

### Cluster events

Node membership and shape-version skew are observed through the ordinary
[Announcements](#announcements--typed-events-adr-0093) substrate, not a
polling API — subscribe to the event class you care about:

```beamtalk
SystemAnnouncer current when: NodeUp do: [:e |
  Transcript showCr: "joined: " ++ e node name asString
]
SystemAnnouncer current when: NodeDown do: [:e |
  Transcript showCr: "lost " ++ e node name asString ++ " (" ++ e reason asString ++ ")"
]
SystemAnnouncer current when: NodeShapeSkew do: [:e |
  Transcript showCr: e node name asString ++ ": " ++ e className asString
    ++ " local v" ++ e localVersion printString ++ " remote v" ++ e remoteVersion printString
]
SystemAnnouncer current when: NodeVersionSkew do: [:e |
  Transcript showCr: e node name asString ++ " runs Beamtalk "
    ++ e remoteBeamtalkVersion printString ++ " wire v" ++ e remoteWireVersion printString
]
```

- **`NodeUp`** / **`NodeDown`** fire for every visible node join/leave
  (`NodeDown` carries a `reason` Symbol). Only *visible* nodes announce —
  hidden (tooling) nodes never produce an event. Announcements stay
  node-local (ADR 0093): each node announces its own view of membership,
  never a cluster-wide broadcast.
- **`NodeShapeSkew`** is an early-warning announcement, not a per-message
  guard: when a node connects, and again whenever a class reloads while
  peers stay connected, this node compares its own `Beamtalk shapeManifest`
  against each connected peer's and announces one event per class whose
  version differs. A peer too slow to answer, or at its process limit, is
  asked again a few times while it stays connected. Only handlers already subscribed get an event,
  so subscribe before connecting; `aNode shapeSkew` answers the count at any
  time. A skew is announced once per connection: again only if
  the class matches and then skews again, its versions change, or the peer
  reconnects. It **never refuses the connection** — doing so would make
  ADR 0125's rolling-upgrade procedure impossible — it only makes skew
  visible before the first send actually fails on it (the per-message check
  above is the real safety net). `aNode shapeSkew` (below) surfaces the same
  information as a point-in-time, queryable snapshot rather than only a
  live event stream. The count is kept on both sides: when one node reloads
  a class, both it and the peer update their counts, and each announces
  `NodeShapeSkew` if the class's skew is new to it. A class removed on
  either node (`removeFromSystem`) is no longer shared, so it drops out of
  both counts. A peer on an earlier Beamtalk release does not learn of such
  a removal: its count, and this node's count of a class it removes, keep
  the class until the nodes reconnect. Classes that change together, as in
  a bulk load, are re-checked together: one round trip per peer, not one
  per class. A re-check starts after a short window (at most half a second
  from the first change) unless one is still running against that peer;
  changes made meanwhile wait for it to finish, which can take as long as
  the remote-call timeout for a slow peer. A peer that disconnects drops
  out of the count.
- **`NodeVersionSkew`** is announced once per connect (best-effort) when
  the peer runs a different wire-format version (`localWireVersion` /
  `remoteWireVersion`) or Beamtalk version (`localBeamtalkVersion` /
  `remoteBeamtalkVersion`). A peer too old to report its versions is
  announced too, with `nil` remote fields. A peer too slow to answer, or at
  its process limit, is not: the failure is logged as a warning, because
  neither is evidence of skew.
  Like `NodeShapeSkew`, it **never refuses the connection**: a Beamtalk
  version mismatch is the normal state of a rolling upgrade. The
  per-message `wire_version_unsupported` check stays the safety net.

**Supervision-tree introspection reaches across nodes too:**
`ProcessNavigation on: aNode` snapshots the *target* node's `default`-scope
supervision tree via `erpc` (the same walk `ProcessNavigation default` runs
locally, executed remotely) and returns `Result(ProcessNavigation, Error)` —
every `SupervisionNode` in the result carries a `node` field naming which
node it came from:

<!-- btskip: does not run as written: Cannot send 'on:' to ProcessNavigation (node is unreachable) -->
```beamtalk
(ProcessNavigation on: worker) unwrap tree nodesOfKind: #beamtalkActor
```

`aNode shapeSkew` answers a node's current shape-skew count (how many classes
differ in version from this node's own); mapping it over `Node connected`
gives the cross-surface `nodes` operation reached identically from the REPL,
MCP, and LiveView surfaces (see
[`docs/development/surface-parity.md`](development/surface-parity.md)).
The per-node queries `aNode actors`, `actorsOf:`, `actorAt:`, `processes` and
`supervisors` reach a peer via `erpc` and answer `Result` values; a down peer
yields an `Error` tagged `node_down`, never a raise.

### Security model

`connect` (and anything that connects as a side effect: `ping`, a remote
spawn, `shapeManifest`) applies a host policy: a same-host connection is
always allowed; an off-host connection is refused with `kind =
insecure_distribution` unless this node runs TLS distribution
(`-proto_dist inet_tls`). This guard is advisory for the *language* surface,
not an enforcement boundary — raw `net_kernel` calls via `Erlang` FFI, and
Erlang's own auto-connect on a send to a remote pid, bypass it. There is no
cookie API at the language level (the cookie is a VM-level `-setcookie`
concern, ADR 0020/0058).

Only *visible* nodes participate in distribution transparency (spawn,
lookup, cluster events); a **hidden** node (`-hidden`) never appears in
`Node connected`, never fires `NodeUp`/`NodeDown`, and is excluded from
shape-skew checks — hidden nodes are for tooling that observes or attaches
to a cluster without joining it as a peer. Beamtalk's own attach front (ADR
0097) starts as a hidden node (BT-3616), so attaching to a cluster never fires
`NodeUp` on its members.

---

## Not Yet Supported

Forms the documentation or an ADR describes that the compiler does not accept or honour
yet, in one place. The Today column says whether each one is rejected with a diagnostic or
quietly ignored.

| Form | Today | Reference |
|------|-------|-----------|
| Trait `aliasing:` clause (`uses: T aliasing: #{#new => #old}`) | Reserved. The parser consumes it for recovery and rejects it. | [ADR 0127](ADR/0127-traits-for-behavioural-reuse.md) |
| Recursive aliases with parameters (`type Tree(T) = T \| List(Tree(T))`) | Checked (guarded, regular) but rejected with a diagnostic. A recursive alias without parameters is supported (ADR 0164). | [Named Type Aliases](#named-type-aliases-type-declarations-adr-0108) |
| Rest patterns in `match:` arms (`#[a, ...rest] -> ...`) | Supported in destructuring assignment only; in a `match:` arm the compiler reports "not yet supported". | [Rest Patterns in Destructuring](#rest-patterns-in-destructuring-bt-1251) |

## Namespace and Class Visibility

Within a package (and the REPL workspace), Beamtalk uses a **flat namespace** — all
classes are visible to each other, with no `import` or `export` declarations. Across
packages, dependencies are declared in `beamtalk.toml` and a dependency's classes are
referenced by their short name, with qualified `package@Class` names available to
resolve collisions ([ADR 0070](ADR/0070-package-namespaces-and-dependencies.md)). The
original v0.1 flat-global-namespace decision is [ADR 0031](ADR/0031-flat-namespace-for-v01.md)
(superseded by ADR 0070).

### How loading works

When you load a file with `Workspace load: "path/to/file.bt"`:

1. The file is compiled to a BEAM module named `bt@class_name` (ADR 0016)
2. The module's `on_load` hook registers each class with the class registry
3. If a class with the same name already exists (from a previous load), the new
   definition **hot-reloads** the class — existing actors continue to run with the
   new code on their next message
4. The class records its source file path for future `reload` calls

<!-- btskip: reads files that a checkout does not have -->
```beamtalk
// Works from compiled code too
(Workspace load: "examples/counter.bt")
// => #(Counter)

c := Counter spawn
c increment
// => 1

// Reload by class name (class-based, not file-based)
Counter reload
// => Counter
```

### Class collision warnings

If two files from **different packages** define the same class name, the BEAM module
atoms differ (e.g. `bt@counter` vs `bt@other_pkg@counter`), and Beamtalk emits a
warning to alert you to the collision:

```text
Workspace load: "my_app/counter.bt"
// => #(Counter)

Workspace load: "other_pkg/counter.bt"
// => #(Counter)
// warning: Class 'Counter' redefined (was bt@counter, now bt@other_pkg@counter)
```

The second definition wins — the class is hot-reloaded with the new implementation.

### Naming conventions

To avoid collisions, use **package-specific prefixes** for classes that might conflict:

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// ❌ Too generic — likely to collide with other packages
Object subclass: Logger ...

// ✓ Package-scoped name — unlikely to collide
Object subclass: MyAppLogger ...
```

### Protected stdlib class names

Beamtalk's standard library classes (e.g., `Integer`, `String`, `Array`, `Actor`,
`Object`, `Boolean`) are **protected** against redefinition in user code. There
are two layers of protection:

**Compile-time warning** — fires for all stdlib class names (`stdlib/src/*.bt`):

<!-- btskip: re-declares a stdlib class for illustration -->
```beamtalk
// ❌ Compile-time warning: Class name `Integer` conflicts with a stdlib class.
//    Loading will fail because stdlib class names are protected.
Value subclass: Integer
  field: x = 0
```

**Runtime load-time error** — fires for fully-featured stdlib classes that are
backed by `stdlib/src/*.bt` source files and loaded under the `bt@stdlib@*` module
prefix. Attempting to load user code that redefines one of these returns a
structured error:

```text
Workspace load: "my_integers.bt"
// => Error: Cannot redefine stdlib class 'Integer'
//    Hint: Choose a different name. `Integer` is a protected stdlib class name.
```

If you need to customise stdlib behaviour, wrap the value instead of redefining it (most stdlib value classes, `Integer` among them, are sealed and cannot be subclassed):

```beamtalk
// ✓ Wrapping is fine
Value subclass: SafeInteger
  field: n :: Integer = 0

  divSafe: divisor :: Integer -> Number =>
    divisor =:= 0 ifTrue: [^0]
    self.n / divisor
```


### Namespace

Within a package, class names must be unique. Across packages, the namespace and
dependency system ([ADR 0070](ADR/0070-package-namespaces-and-dependencies.md)) makes
each declared dependency's classes available by their short name; collisions between
dependencies are a compile error, resolved with qualified `package@Class` names. See the
[Package Management guide](beamtalk-packages.md) for `beamtalk.toml`, dependencies, and
qualified names. [ADR 0031](ADR/0031-flat-namespace-for-v01.md) (superseded by ADR 0070)
records the original v0.1 flat-namespace decision.

#### Package-Qualified Superclass

A class definition may name its superclass as `package@Class`, which picks the class from
that package even when two dependencies define a class with the same short name:

```beamtalk
stdlib@Value subclass: Celsius
  degrees => 21
```

`json@Parser subclass: LenientParser` is the same form with a dependency named `json`.
The qualified name is the same class as the short name (`stdlib@Integer == Integer`), so
the subclass inherits exactly as it would from the short name. In a package
(a directory with a `beamtalk.toml`), a qualifier that is neither the current package,
`stdlib` nor a declared dependency is a compile error (`Unknown package 'json' in
superclass reference 'json@Parser'`), and so is a class of another package (`Class
'json@Parser' not found`). When the compiler doesn't know which package the superclass is
from, as for one defined at the prompt, its package is checked when the subclass is loaded. A
superclass that isn't loaded yet is accepted, and its package is checked when it arrives. A
single file compiled with no manifest has no package set, so an undeclared qualifier is not
reported there.

### Visibility and Access Control (ADR 0071)

Beamtalk classes and methods are **public by default** — visible to any package. The `internal` modifier restricts visibility to the defining package only. Enforcement is **compile-time only**, with zero runtime overhead.

**Core principle:** Visibility controls *dependency*, not *knowledge*. Internal classes and methods are fully visible to browsing, reflection, and documentation tools — you just cannot name them in compiled code from outside the package. The REPL's `:help <Class>` and `:help <Class> <selector>` (and `Beamtalk help:`) work on internal items normally.

#### Class-Level `internal`

Mark a class as `internal` to hide it from other packages:

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// Public (default) — available to any package
Actor subclass: HttpClient
  get: url => ...

// Internal — only visible within this package
internal Actor subclass: ConnectionPool
  state: connections = #{}

  acquire => ...
  release: conn => ...
```

Cross-package references to internal classes produce a compile error (`E0401`):

```text
Class 'ConnectionPool' is internal to package 'http' and cannot be referenced from 'my_app'
  help: 'ConnectionPool' is declared 'internal' in package 'http'
```

#### Method-Level `internal`

Mark individual methods as `internal` to hide implementation helpers on public classes:

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
Actor subclass: HttpClient
  state: config = #{}

  // Public — part of the package API
  get: url => ...
  post: url body: body => ...

  // Internal — implementation details, not callable from outside the package
  internal buildHeaders: request => ...
  internal retryWithBackoff: block maxAttempts: n => ...
```

When the compiler can determine the receiver type (via type annotations, literal class references, or type inference), cross-package sends to internal methods produce a compile error (`E0403`):

```text
Method 'buildHeaders:' is internal to package 'http' and cannot be called from 'my_app'
  help: 'buildHeaders:' is declared 'internal' in 'HttpClient'
```

For untyped dynamic sends where the receiver type is unknown, no enforcement — the message send succeeds at runtime, consistent with the "visibility controls dependency, not knowledge" principle.

#### Internal Fields

Mark a field as `internal` when it holds the implementation of a public class. This works for `field:` of a `Value` and for `state:` of an `Actor`:

```beamtalk
typed Value subclass: Template
  field: name :: String = "none"
  internal field: nodes :: List(String) = #()

  class parse: source :: String -> Template =>
    self name: "parsed" nodes: (source split: " ")

  size -> Integer => self.nodes size
```

Only the package that declares the field can name it. Another package gets an error for:

- the methods that Beamtalk generates for the field: the getter `nodes`, the copier `withNodes:`, and the constructor `name:nodes:` that takes every field (`E0403`)
- `self.nodes` in a subclass (`E0404`)
- the key `#nodes` in `Template new: #{...}`, or in the `spawnWith: #{...}` of an actor (`E0404`)
- a subclass that declares a field with the same name (`E0404`)

A field that is public in a class stays public in its subclasses: declaring it again as `internal` is an error in every package.

```text
Method 'nodes' is internal to package 'templates' and cannot be called from 'my_app'
  help: The field 'nodes' is declared 'internal' in 'Template'
```

Since nobody else can name the field, its type can be an internal class: `internal field: nodes :: List(Node)` is no `E0402`.

**Creating an instance.** If every internal field has a default value, the class also gets a public constructor that takes the public fields only:

```beamtalk
(Template name: "x") size         // => 0
(Template parse: "a b c") size    // => 3
```

If an internal field has no default value, another package can't create an instance with `new`, `new:` or a generated constructor. Give the field a default (`= nil` for a type like `Node | Nil`), or offer a class method like `parse:`:

```text
'Template' cannot be created from 'my_app' with 'name:': its field 'nodes' is internal to package 'templates' and has no default
  help: In 'templates', give 'nodes' a default value in 'Template', or write a class method that creates the instance
```

A method that you write yourself wins over a generated one. With a method `nodes` in `Template`, `aTemplate nodes` is public again and answers what that method answers.

As with methods, the compiler checks what it knows: not `perform:`, `fieldAt:` or a receiver without a type, and nothing at the prompt. `printString`, the Inspector and `:help` show an internal field like any other. So `internal` doesn't protect a secret: use [`secretState`](#secret-state-and-selectors-bt-4567) or [`secretFields`](#secret-fields-of-a-value-bt-6812) for that.

`internal` can be combined with `late`, in either order; `beamtalk fmt` writes `internal late state:`.

Beamtalk before 0.12.0 can't read `internal field:` and `internal state:`. A package that uses them sets `min-beamtalk = "0.12.0"` in its `beamtalk.toml`.

#### Combining Modifiers

`internal` composes with all existing class modifiers in any order:

<!-- btskip: sketch with `...` placeholders instead of method bodies -->
```beamtalk
// Internal abstract base — must be subclassed within the package
internal abstract Actor subclass: InternalAbstractBase
  state: label = "base"
  getLabel => self.label
  compute => self subclassResponsibility

// Internal sealed — cannot be subclassed, even within the package
internal sealed Actor subclass: InternalSealedCache
  state: data = 0
  store: val => self.data := val
  retrieve => self.data

// Internal typed — type annotations required on methods
internal typed Actor subclass: InternalTypedConfig
  state: setting :: Integer = 0
  getSetting -> Integer => self.setting
  setSetting: val :: Integer -> Integer => self.setting := val

// Modifier order is flexible
abstract internal Actor subclass: AlsoValid
  ...
```

| Combination | Valid? | Notes |
|-------------|--------|-------|
| `internal sealed` | Yes | Prevents subclassing even within the package |
| `internal abstract` | Yes | Internal base class, must be subclassed within the package |
| `internal typed` | Yes | Internal class with type annotation requirements |
| Stacking order | Any | `internal` can appear anywhere in the modifier list |

#### Library Author Patterns

A typical package exposes a few public classes and hides implementation details:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
// json/src/parser.bt — Public API
Object subclass: Parser
  /// Parse a JSON string into a Beamtalk value.
  parse: input :: String => ...

// json/src/parser_state.bt — Internal implementation
internal Value subclass: ParserState
  field: position = 0
  field: buffer = ""

// json/src/token_buffer.bt — Internal implementation
internal Value subclass: TokenBuffer
  field: tokens = #()
```

**Leaked visibility** — if an internal class appears in the public signature of a public method, the compiler emits a hard error (`E0402`). This prevents accidentally exposing implementation types:

```text
Internal class 'TokenBuffer' appears in public signature of 'Parser >> tokenize:'
  help: 'TokenBuffer' is declared 'internal' — make it public, or change the type
```

All methods on an internal class are effectively internal. The method-level modifier is only meaningful on public classes. The check applies equally to a same-file `>>` method (`Parser >> tokenize: …`) and to a live `>>` patch.

The files of the package's `test/` folder are left out of this check: nothing outside the package can use what they declare, so a test class or a fixture may name the package's internal classes in its signatures and fields. An internal class of another package stays an error there too (`E0401`).

#### Metadata

Visibility is recorded in `__beamtalk_meta/0` as a compile-time constant atom (`public` or `internal`); internal fields are listed under `internal_fields`. Tooling (LSP, REPL completions) uses this field to filter internal items from cross-package suggestions while still showing them in `:help` output.

`__beamtalk_meta/0` also carries toolchain provenance keys (`beamtalk_version` and `otp_release` as binary strings) when the module was compiled by a known toolchain (ADR 0098). Workspace attach and tooling use these to detect stale modules without re-reading the on-disk build stamp.

See [ADR 0071](ADR/0071-class-visibility-internal-modifier.md) for the full design, including edge cases (subclassing, protocol conformance, extension methods, `perform:` dynamic sends) and the enforcement model.

---

## Smalltalk + BEAM Mapping

| Smalltalk/Newspeak Concept | Beamtalk/BEAM Mapping |
|----------------------------|----------------------|
| Value object | `Value subclass:` with `field:` — plain Erlang map (no process) |
| Actor | `Actor subclass:` with `state:` — BEAM process (gen_server) |
| Module/utility class | `Object subclass:` — no Beamtalk-managed data; class methods or runtime-backed instances |
| Class | Module + constructor function |
| Instance variable (immutable) | `field:` — value map field |
| Instance variable (mutable) | `state:` — gen_server state map field |
| Field access (`self.x`) | `maps:get('x', State)` |
| Field write (`self.x := v`) | `maps:put('x', v, State)` (Actor only; compile error on Value) |
| `.` message send | `gen_server:call` — sync, blocks for result |
| `!` message send | `gen_server:cast` — async fire-and-forget |
| Block | Erlang fun (closure) |
| Image | Running node(s) |
| Workspace | Connected REPL to live node (`Workspace` class-side facade) |
| Class browser | REPL introspection: `Beamtalk allClasses`, `Beamtalk help: Class` |

---

## Standard Library

131 classes implemented and tested (`stdlib/src/*.bt`). For detailed API documentation, see [API Reference](https://www.beamtalk.dev/apidocs/).

**Core types:**

| Class | Description |
|-------|-------------|
| **Integer**, **Float**, **Number** | Arbitrary precision arithmetic |
| **String**, **Symbol**, **Character** | UTF-8 text (String is a subclass of Binary), interned symbols, Unicode characters |
| **Boolean**, **True**, **False** | Boolean values with control flow |
| **Nil** (UndefinedObject) | Null object pattern |
| **Block** | First-class closures |

**Collections:**

| Class | Description |
|-------|-------------|
| **Binary** | Byte-level data — Collection subclass, parent of String ([ADR 0086](ADR/0086-string-subclass-of-binary.md)) |
| **Array** | Fixed-size indexed collection — O(log n) `at:`/`at:put:`, canonical value equality regardless of edit history ([ADR 0090](ADR/0090-array-canonical-representation.md)) |
| **List** | Linked list with fast prepend (`#()` syntax) |
| **Dictionary** | Key-value map |
| **Set** | Unordered unique elements — O(log n) `includes:`; `add:` and `remove:` copy the elements |
| **Bag** | Multiset — allows duplicate elements, counts occurrences |
| **Tuple** | Fixed-size heterogeneous container |
| **Queue** | O(1) amortised FIFO queue — a `Collection`: `do:`, `collect:`, `select:`, `inject:into:` and the rest iterate front first; `collect:`/`select:`/`reject:` answer a new Queue |
| **Interval** | Arithmetic sequence (`1 to: 10`, `1 to: 10 by: 2`) |
| **Stream** | Lazy, closure-based sequences ([ADR 0021](ADR/0021-streams-and-io-design.md)) |
| **Ets** | Shared in-memory tables (BEAM ETS wrapper) |

**Actors and concurrency:**

| Class | Description |
|-------|-------------|
| **Actor** | Base class for all actors (BEAM processes) |
| **Server** | Abstract Actor subclass for BEAM-level OTP interop (`handleInfo:`) ([ADR 0065](ADR/0065-complete-otp-primitives-actor-lifecycle.md)) |
| **Supervisor**, **DynamicSupervisor** | OTP supervision trees ([ADR 0059](ADR/0059-supervision-tree-syntax.md)) |
| **AtomicCounter** | Lock-free shared counter |
| **Timer** | Periodic and one-shot timers (linked to calling process via `spawn_link`) |
| **Parallel** | Block-based fan-out/join combinators (`all:`, `all:timeout:`, `any:`) — spawns one linked+monitored process per block, blocks the caller, returns plain `Result` values; no awaitable future/promise value is ever exposed (BT-2974) |
| **Pid**, **Reference**, **Port** | BEAM primitive types (`aPid mailboxSize`, `memory`, `stackTrace`: what a process has waiting, uses and is doing) |

**Error handling:**

| Class | Description |
|-------|-------------|
| **Result** | Typed success/error for expected failures ([ADR 0060](ADR/0060-result-type-hybrid-error-handling.md)) |
| **Error**, **RuntimeError**, **TypeError** | Error hierarchy |
| **ConcurrencyError** | The actor is gone or didn't answer; a `RuntimeError` |
| **BEAMError**, **ExitError**, **ThrowError** | BEAM exception wrappers |
| **Exception** | Base exception type |

**I/O and system:**

| Class | Description |
|-------|-------------|
| **File**, **FileHandle** | File system operations |
| **Subprocess**, **ReactiveSubprocess** | OS process execution; `close` ends the program and its actor ([ADR 0051](ADR/0051-subprocess-execution.md)) |
| **OS**, **System** | Platform info and system operations (`System findExecutable: "git"` → the program's path or `nil`; `System processorCount` → how many processors Beamtalk can use; `System memory` and `processCount` → bytes in use and processes running) |
| **Json** | Data serialisation (JSON) |
| **JsonMapping**, **JsonMappable** | Declarative JSON field mapping (BT-2819) — see [§ JsonMapping](#jsonmapping--declarative-json-field-mapping) |
| **Regex** | Regular expression matching |
| **DateTime**, **Time**, **Duration** | Date/time operations (`DateTime>>weekday` → ISO Monday=1..Sunday=7; `DateTime>>toLocal` → the same instant in the machine's time zone) |
| **Random** | Random number generation; `Random secureBytes: 32` → bytes for keys and tokens (nothing else in `Random` is safe for secrets) |
| **Digest** | Cryptographic hash functions, HMAC and constant-time comparison (`constantTimeEqual:to:`) |

**Networking** (in [`beamtalk-http`](https://github.com/jamesc/beamtalk-http)):

| Class | Description |
|-------|-------------|
| **HTTPServer**, **HTTPClient** | HTTP server and client |
| **HTTPRouter**, **HTTPRoute**, **HTTPRouteBuilder** | Declarative HTTP routing |
| **HTTPRequest**, **HTTPResponse** | Request/response objects |

**Data formats** (in [`beamtalk-yaml`](https://github.com/jamesc/beamtalk-yaml)):

| Class | Description |
|-------|-------------|
| **Yaml** | YAML parsing and serialisation — not part of stdlib; add it as a package dependency ([Package Management guide](beamtalk-packages.md)) |

**Observability:**

| Class | Description |
|-------|-------------|
| **Tracing** | Actor observability and performance telemetry — opt-in aggregates (`enableStats`) + opt-in trace capture ([ADR 0069](ADR/0069-actor-observability-and-tracing.md)) |

**Reflection and meta:**

| Class | Description |
|-------|-------------|
| **Class**, **Metaclass**, **ClassBuilder** | Class reflection and dynamic class creation |
| **Behaviour** | Shared behaviour protocol |
| **CompiledMethod** | Method introspection |
| **StackFrame** | Stack trace inspection |
| **TestCase**, **TestResult**, **TestRunner** | BUnit test framework — TestCase is a Value subclass with functional setUp ([ADR 0014](ADR/0014-beamtalk-test-framework.md)) |

### Binary — Byte-Level Data

Binary is a sealed Collection subclass for byte-level data. String is a subclass of Binary that adds grapheme-aware text operations. The class hierarchy is `Collection > Binary > String` ([ADR 0086](ADR/0086-string-subclass-of-binary.md)).

On BEAM, a Binary is a bare Erlang `binary()`, while a String is the tagged
tuple `{beamtalk_string, Bin}` holding UTF-8 bytes (BT-4173). Representation
is by construction: `Binary fromBytes:` answers a Binary even when the bytes
happen to be valid UTF-8, and a String literal answers a String. The runtime
never sniffs bytes to decide — `class` answers the construction type, and
dispatch follows the class.

**A String never equals a Binary, even with the same bytes.** `"abc" ==
(Binary fromBytes: #(97, 98, 99))` is `false` (in either order, and for
`=:=`), their hashes differ, a `Dictionary` keyed by `"abc"` does not find the
Binary, and a `Set` holds both. Convert first: `aBinary asString` (validated,
answers a Result) or `asStringUnchecked`. Because the mismatch fails quietly —
bytes from Erlang looked up in a String-keyed Dictionary just come back
absent — the compiler gives a `binary-string-compare` hint (BT-4257) when a
value that is provably a raw Binary meets a `String`-typed value in `==`,
`/=`, `=:=` or `=/=`, as the key of a `Dictionary(String, V)` `at:`,
`at:ifAbsent:`, `at:put:`, `includesKey:` or `removeKey:`, or as the argument
of a `Set(String)` `includes:` or `add:`:

```
hint[binary-string-compare]: a Binary never equals a String, even with the same bytes
  = help: convert the Binary first with `asString` (validated, answers a Result) or `asStringUnchecked`
```

"Provably a raw Binary" means built by a Binary-only producer — `Binary
fromBytes:`/`fromIolist:`/`withAll:`/`serialize:`/`empty`, a `Digest` hash,
`<<...>>`, `unwrap` of what `File readBinary:`, `FileHandle read:` or
`FileHandle readAll` answers, or `concat:`/`part:size:` of one of those — or a
local last assigned from one. A value merely *typed* `Binary` (a parameter, a field, a
method result) may be a String (String is a subclass of Binary), so it never
triggers the hint, and neither does `Dynamic`. For the same reason a
`Dictionary(Binary, V)` probed with a String is not reported. Suppress the
hint with `@expect binary_string_compare`, or package-wide with
`binary-string-compare = "off"` under `[diagnostics]` in `beamtalk.toml`.

<!-- btskip: example output is illustrative and differs from a live run (e.g. `Binary (bytes 2, 3, 4)` vs `""`) -->
```beamtalk
// Construction
bin := Binary fromBytes: #(104, 101, 108, 108, 111)
bin := Binary fromIolist: #("hello", " ", "world")
bin := Binary empty                  // canonical empty binary (<<>>)
bin := <<104, 101, 108, 108, 111>>   // bit syntax, see Binary construction (ADR 0143)

// Byte access (1-based, Collection protocol) — elements are byte Integers
bin := Binary fromBytes: #(104, 101, 108)
bin at: 1                    // => 104
bin size                     // => 3  // byte count

// Byte access (0-based, Erlang-compatible)
bin byteAt: 0                // => 104  // byte value

// Zero-copy slicing
bin := Binary fromBytes: #(1, 2, 3, 4, 5)
bin part: 1 size: 3          // => Binary (bytes 2, 3, 4)

// Concatenation
a := Binary fromBytes: #(1, 2)
b := Binary fromBytes: #(3, 4)
a concat: b                  // => Binary (1, 2, 3, 4)

// Byte list conversion
bin toBytes                   // => #(1, 2, 3, 4, 5)
Binary fromBytes: #(65, 66)  // => Binary

// UTF-8 decoding (Binary → String) answers a Result uniformly (BT-4169)
((Binary fromBytes: #(104, 101, 108, 108, 111)) asString) unwrap  // => "hello"
(Binary fromBytes: #(104, 101, 108, 108, 111)) asStringUnchecked   // => "hello"

// Invalid UTF-8: asString answers `Result error:` with the byte offset
((Binary fromBytes: #(255, 254)) asString) isError                // => true
((Binary fromBytes: #(255, 254)) asString) error message          // => "Invalid UTF-8 at byte offset 0"

// Lossy decoding: U+FFFD for each invalid sequence, always a String
(Binary fromBytes: #(104, 105)) asStringLossy                     // => "hi"
(Binary fromBytes: #(97, 255, 98)) asStringLossy size             // => 3

// Serialization (class methods)
etf := Binary serialize: #(1, 2, 3)
Binary deserialize: etf               // => #(1, 2, 3)
Binary deserializeWithUsed: etf       // => #(value, bytesConsumed)

// Collection protocol — Binary is a collection of byte Integers
bin := Binary fromBytes: #(65, 66, 67, 68, 69)
bin collect: [:b | b]         // => Binary (65, 66, 67, 68, 69)
bin select: [:b | b /= 67]    // => Binary (65, 66, 68, 69)
bin includes: 66              // => true
bin isEmpty                   // => false

// Byte-level substring search (BT-4190)
data := Binary fromBytes: #(1, 2, 3, 4, 5, 3, 4)
needle := Binary fromBytes: #(3, 4)
data includesSubstring: needle   // => true
data indexOf: needle             // => 3  // 1-based byte index of first match
data indexOf: (Binary fromBytes: #(9, 9))  // => nil  // not found
(Binary fromBytes: #()) includesSubstring: (Binary fromBytes: #())  // => true
(Binary fromBytes: #()) indexOf: (Binary fromBytes: #())            // => nil
```

**Method override table (Binary vs String):**

| Method | On Binary | On String |
|--------|-----------|-----------|
| `at: index` | byte Integer (1-based) | grapheme String (1-based) |
| `size` | byte count | grapheme count (alias for `length`) |
| `byteAt: offset` | byte value (0-based) | inherited — byte value (0-based) |
| `do: block` | iterate bytes, answers nil | iterate graphemes |
| `collect:` / `select:` / `reject:` | byte-level, answer Binary | grapheme-level, answer String |
| `includes:` / `detect:` / `anySatisfy:` / `allSatisfy:` | byte-level (Integer elements) | grapheme-level (String elements) |
| `part: offset size: n` | byte-level slice, returns Binary | inherited — byte-level slice, returns Binary |
| `concat:` | byte concatenation, returns Binary | inherited — byte concatenation, returns Binary |
| `asString` | `Result ok:` String, or `Result error:` with offset | no-op, returns self |
| `asStringUnchecked` | unchecked cast to String | no-op, returns self |
| `asStringLossy` | UTF-8 decode, U+FFFD for each invalid sequence | inherited — same decode |
| `includesSubstring:` | byte-level substring test | grapheme-level substring test |
| `indexOf:` | 1-based byte index or `nil` | 1-based grapheme index or `nil` |

(`byteSize` was removed in BT-4173 — `size` is the byte count on Binary.)

#### Binary vs String at Runtime

A Binary and a String holding the same bytes are different values with
different classes: `"hi"` is `{beamtalk_string, <<"hi">>}` (class String)
while `Binary fromBytes: #(104, 105)` is `<<"hi">>` (class Binary), even
though both render as `"hi"`. `class` answers the construction type, and
dynamic dispatch of `size`, `at:`, `do:`, and the Collection protocol follows
the class — byte-level on Binary, grapheme-aware on String:

```beamtalk
bytes := Binary fromBytes: #(255, 254, 253)
bytes class name    // => #Binary
bytes size          // => 3  // bytes, not graphemes
bytes printString   // => "<<FF FE FD>>"  // hex — never raw invalid UTF-8

text := Binary fromBytes: #(104, 105)
text class name     // => #Binary  // construction type — never sniffed
text size           // => 2
text at: 1          // => 104  // byte Integer, not "h"
```

Equality is representation-strict: `"a" =:= (Binary fromBytes: #(97))` is
false, and so is `==` — a String never equals a Binary. Convert explicitly
(`asString` / `asStringUnchecked`) before comparing across the two.

The byte/text distinction also holds at the boundaries: FFI calls and file
reads answer Binary for bytes (`Erlang file read_file:`, `File readBinary:`),
while text entry points (string literals, `File readAll:`, JSON string leaves)
answer String. Native code validates untrusted bytes with UTF-8 checks before
constructing a String; only `asStringUnchecked` skips validation, and only
callers that already know the bytes are text may use it.

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// Byte loop over Binary data — elements are Integers throughout
checksum: data =>
  (0 to: data size - 1) inject: 0 into: [:acc :i | acc + (data byteAt: i)]
```

### Bitstring — Unaligned Bits

A `Bitstring` is a sequence of bits that is not a whole number of bytes
([ADR 0141](ADR/0141-bitstring-sealed-class-for-unaligned-bitstrings.md)). The
class follows the value's shape, as in Erlang: a BEAM bitstring whose bit size
is a multiple of 8 is a binary (`Binary`, or `String`), and any other bitstring
is a `Bitstring`. `Bitstring` is a sealed sibling of `Binary`, not its
superclass or subclass, so `isKindOf: Binary` and `:: Binary` are false for it.
Bitstrings come from binary patterns: a `/bitstring` (or `/bits`) segment
binds whatever bits are left.

```beamtalk
tail := (Binary fromBytes: #(234)) match: [<<_:3, rest/bitstring>> -> rest]
tail class                // => Bitstring
tail bitSize              // => 5
tail toBits               // => #(0, 1, 0, 1, 0)  // most significant bit first
tail printString          // => "<<10:5>>"  // Erlang notation
tail asBinary isError     // => true  // kind #unaligned_bitstring
(Binary fromBytes: #(1, 2)) bitSize   // => 16
```

| Selector | Answer |
|---|---|
| `bitSize` | number of bits (also on `Binary`: 8 × byte count) |
| `toBits` | `List(Integer)` of 0/1, most significant bit first |
| `concat:` | the joined bits — a `Binary` when byte-aligned, else a `Bitstring`; a `String` argument joins by its bytes. `Binary>>concat:` stays bytes-only: a `Bitstring` argument is a `type_error`, so join bits from the Bitstring side |
| `asBinary` | always `Result error:` of kind `#unaligned_bitstring`; no silent padding or truncation |
| `printString` / `displayString` | Erlang notation, e.g. `<<2:3>>` |
| `=:=`, `==`, `hash` | structural equality, inherited |

The byte protocol of `Binary` and `Collection` is deliberately not understood:
`size`, `do:`, `at:`, `byteAt:`, `part:size:`, `toBytes`, `includesSubstring:`,
`indexOf:`, `asString`, `asStringUnchecked`, `asBase64`, `asBase64Url`, `asHex`,
`collect:`, `select:`, `inject:into:`, `isEmpty`, `includes:`, and the rest.
Each raises a structured `does_not_understand` whose hint names the bit size:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
tail size
// => does_not_understand: Bitstring does not understand 'size'
//    Hint: a Bitstring is not byte-aligned (5 bits); use 'bitSize'/'toBits',
//    or 'asBinary' to check alignment
```

### Accessing an Empty Collection

Element accessors and subsequence operations differ deliberately on an empty
collection ([BT-3021](https://linear.app/beamtalk/issue/BT-3021)):

**Element accessors raise `empty_collection`.** `first`, `last`, and `at:` have
no element to answer, and `nil` would be indistinguishable from a stored `nil`:

```beamtalk
#() first  // => ERROR: empty_collection
#() last  // => ERROR: empty_collection
#() at: 1  // => ERROR: empty_collection
"" first  // => ERROR: empty_collection
"" at: 1  // => ERROR: empty_collection
#[] first  // => ERROR: empty_collection
#[] last  // => ERROR: empty_collection
(Array withAll: #()) at: 1  // => ERROR: empty_collection
(Binary fromBytes: #()) at: 1  // => ERROR: empty_collection
(1 to: 0) first  // => ERROR: empty_collection
#() max  // => ERROR: empty_collection  // also min, average
```

`Queue` predates this kind and keeps its own `empty_queue` for compatibility,
but classifies as a `RuntimeError` like the rest of the family, so a single
`on: RuntimeError do:` covers both.

`empty_collection` is a `RuntimeError`, so it can be caught on its own —
crucially, *separately* from a genuine typo, which raises
`does_not_understand`:

<!-- btskip: fragment: uses names or state defined elsewhere (placeholder variables or classes) -->
```beamtalk
[orders first] on: RuntimeError do: [:e | e kind =:= #empty_collection]
```

**Ordered vs. unordered: `first`/`last` vs. `anyOne`**
([BT-3027](https://linear.app/beamtalk/issue/BT-3027)). Only collections with
a defined iteration order — `Array`, `List`, `Interval`, `String`, `Binary` —
have `first`/`last`. `Set`, `Bag`, and `Dictionary` are unordered and
deliberately do **not** have `first`/`last`: either name would misleadingly
promise an ordering guarantee the collection does not make. Sending `first` or
`last` to one of them raises `does_not_understand`, exactly like any other
unimplemented selector — it is not treated as an empty-collection condition:

```beamtalk
Set new first  // => ERROR: does_not_understand
(Bag withAll: #(1, 2)) last  // => ERROR: does_not_understand
```

Instead they answer `anyOne` — *some* element with no ordering guarantee (the
answer may differ between calls), raising `empty_collection` when there is
nothing to answer. `anyOne` is defined once on the abstract `Collection`
class in terms of `do:`, so every collection has it, but it is most useful on
the unordered three:

```beamtalk
(Set new add: 1) anyOne           // => 1
Set new anyOne  // => ERROR: empty_collection
(Bag withAll: #(1, 1, 2)) anyOne  // => 1  // or 2 — no ordering guarantee
#{#a => 1} anyOne                 // => 1  // a *value*, consistent with do:
```

If you specifically want the order `asList` currently answers in, convert
first: `aSet asList first`. That order is an implementation detail, not a
contract, and may change in a later version — prefer `anyOne` when any single
element will do.

**The order of a `Set`.** `do:`, `collect:`, `asList`, `printString` and
`Json generate:` go through the elements of a Set in no promised order. Where
the order matters, sort first: `aSet asList sort`, or `sort:` with a block for
elements that have no `<`. An Exdura workflow has to do the same steps again on
replay, so sort a Set there before you go through it, as you do with the keys of
a Dictionary. For a set that keeps its elements in order, use `SortedSet` from
the `collections` package.

```beamtalk
(Set withAll: #(3, 1, 2)) asList sort  // => #(1, 2, 3)
```

**Large sets.** `includes:` stays fast however large a Set is, but `add:` and
`remove:` copy the elements. Build a large Set in one go, with
`Set withAll: aList` or `aList asSet`, not by adding one element at a time. A
Set holds at most 16,777,215 elements; a larger one raises `resource_error`.

**Subsequence operations stay total** and answer the empty collection. `rest`,
`take:`, and `drop:` all have a well-defined answer on empty, so they never
raise — which keeps recursive idioms working without a guard at every step:

```beamtalk
#() rest                   // => #()
#() take: 3                // => #()
#() drop: 3                // => #()
#() sum                    // => 0  // identity element, unlike max/min
```

An out-of-range index into a *non-empty* collection is a different condition
again, and raises `index_out_of_bounds`:

```beamtalk
#(1, 2, 3) at: 9  // => ERROR: index_out_of_bounds
#(1, 2, 3) at: 0  // => ERROR: index_out_of_bounds  // index < 1 is malformed
```

**`Interval>>at:` always raises `index_out_of_bounds`, never
`empty_collection`, for any out-of-range index** — including on an empty
interval. This differs from `first`/`last` (which do raise
`empty_collection` on an empty interval): `at:` is a bounds-checked keyed
accessor like `Array>>at:`, and `empty_collection` is reserved for no-argument
accessors (`first`, `last`, `anyOne`) where there is no index to blame:

```beamtalk
(1 to: 10) at: 1     // => 1
(1 to: 10) at: 11  // => ERROR: index_out_of_bounds
(1 to: 0) at: 1  // => ERROR: index_out_of_bounds  // not empty_collection
```

### Lookups That Find Nothing

A lookup on a *non-empty* collection can still fail, and each way it fails gets
its own kind ([BT-3025](https://linear.app/beamtalk/issue/BT-3025)). None of
them is `does_not_understand` — the receiver understands the selector, so
reporting a dispatch failure would send the reader hunting for a typo.

**`detect:` raises `not_found`** when the search runs to completion with no
element matching. `detect:ifNone:` is the non-raising alternative:

```beamtalk
#(1, 2, 3) detect: [:x | x > 10]  // => ERROR: not_found
#(1, 2, 3) detect: [:x | x > 10] ifNone: [0] // => 0
```

Every receiver agrees ([BT-3028](https://linear.app/beamtalk/issue/BT-3028)) —
`List`, `Set`, `Bag`, `Dictionary`, `Interval`, `String`, and `Stream`.
`detect:` answers `E`, and `E` has no in-band way to say "nothing matched", so
the raise is the honest encoding; reach for `detect:ifNone:` whenever a miss is
expected:

```beamtalk
#(1, 2, 3) asSet detect: [:x | x > 10]  // => ERROR: not_found
(1 to: 3) detect: [:x | x > 10]  // => ERROR: not_found
(Stream on: #(1, 2, 3)) detect: [:n | n > 10]  // => ERROR: not_found

(1 to: 3) detect: [:x | x > 10] ifNone: [0] // => 0
```

The error names the *receiver's* class, so a no-match on a Set reports `Set`
rather than the abstract `Collection` the shared implementation lives on. An
empty receiver is just the degenerate no-match case and raises `not_found` too,
not `empty_collection` — `detect:` is a search, not an element accessor.

**`List from:to:` raises `index_out_of_bounds`** for a start index below 1,
matching `at:`. Its other edge cases stay total — an end below the start is an
empty range, and an end past the last index is clamped:

```beamtalk
#(1, 2, 3) from: 0 to: 2  // => ERROR: index_out_of_bounds
#(1, 2, 3) from: 3 to: 1   // => #()  // empty range, not an error
#(1, 2, 3) from: 2 to: 99  // => #(2, 3)  // clamped
```

`not_found` is a `RuntimeError`, like `empty_collection` and
`index_out_of_bounds`, so `on: RuntimeError do:` catches the whole family and
`e kind` discriminates within it.

### Interval — Arithmetic Sequences

An `Interval` represents an arithmetic sequence of integers without materialising a list. Create one with `to:` or `to:by:` on any `Integer`:

```beamtalk
1 to: 10                    // => (1 to: 10)  // 10 elements: 1, 2, ..., 10
1 to: 10 by: 2             // => (1 to: 10 by: 2)  // 5 elements: 1, 3, 5, 7, 9
10 to: 1 by: -1            // => (10 to: 1 by: -1)  // 10 elements: 10, 9, ..., 1

(1 to: 10) size            // => 10
(1 to: 10) first           // => 1
(1 to: 10) last            // => 10
(1 to: 10) at: 5            // => 5  // bounds-checked; out-of-range raises
                             // index_out_of_bounds (see "Accessing an Empty
                             // Collection" above), never empty_collection
(1 to: 10) includes: 5     // => true

// Interval supports the full Collection protocol:
(1 to: 5) inject: 0 into: [:sum :x | sum + x]   // => 15
(1 to: 10) select: [:x | x isEven]              // => #(2, 4, 6, 8, 10)
(1 to: 5) collect: [:x | x * x]                 // => #(1, 4, 9, 16, 25)
```

A step of `0` raises, and a step or limit that is `nil` or not a number raises `TypeError`. An `Interval` holds integers only, so `to:by:` also raises `TypeError` ("Interval step must be an Integer") for a step that is a number but not an Integer, such as `1 to: 2 by: 0.5` or `1 to: 10 by: 2.0` ([BT-5217](https://linear.app/beamtalk/issue/BT-5217)). Likewise `to:` and `to:by:` raise `TypeError` ("Interval limit must be an Integer") for a limit that is not an Integer, such as `1 to: 2.5` ([BT-5245](https://linear.app/beamtalk/issue/BT-5245)); `to:do:` and `to:by:do:` still take any number as the limit. In typed code the `to:by:do:` block parameter is `Integer` when the start and the step are both statically `Integer`, and `Number` otherwise ([BT-5246](https://linear.app/beamtalk/issue/BT-5246)).

`(a to: b) do: [...]` and `(a to: b by: s) do: [...]` with a literal block that writes a captured variable or a field compile to the same counted loop as `a to: b do: [...]`: no `Interval` is built. The answers and errors are those of the `Interval`, and a hot-loaded replacement of `Interval>>do:` or `Integer>>to:` takes effect the next time the loop is entered ([BT-6689](https://linear.app/beamtalk/issue/BT-6689)).

The counted loop `to:by:do:` is not an `Interval` and takes any `Number` step: `1 to: 2 by: 0.5 do: [:x | ...]` runs with `x` = 1, 1.5, 2.0. Its block is declared `Block(Number, Object)`, so the type checker treats the loop variable as a `Number` ([BT-5216](https://linear.app/beamtalk/issue/BT-5216)), except when the start and the step are both statically `Integer`, where it is an `Integer` ([BT-5246](https://linear.app/beamtalk/issue/BT-5246)). A step of `0` or `0.0` raises, and a step or limit that is `nil` or not a number raises `TypeError`; the compiled counted-loop path raises the same errors. See [Control Flow Constructs](#control-flow-constructs).

### Bag(E) — Multisets

`Bag(E)` is an unordered collection that allows duplicate elements. It is backed by a `Dictionary(E, Integer)` mapping elements to occurrence counts. Like other collections, Bag is immutable — mutating operations return a new Bag.

```beamtalk
Bag new class                           // => Bag
(Bag new add: 1) occurrencesOf: 1      // => 1

b := Bag withAll: #(1, 2, 1, 3, 1)
b size                                  // => 5  // total occurrences
b occurrencesOf: 1                      // => 3
b includes: 2                           // => true
b includes: 9                           // => false

// Bag mutating operations return new Bags:
b2 := b add: 2                         // one more occurrence of 2
b2 occurrencesOf: 2                    // => 2
b3 := b add: 4 withCount: 5           // add 5 occurrences of 4
b4 := b remove: 1                      // remove one occurrence of 1
b4 occurrencesOf: 1                    // => 2

// do: iterates each element once per occurrence:
(Bag withAll: #(1, 1, 2)) inject: 0 into: [:sum :x | sum + x]  // => 4

// Bag is unordered, so it has no first/last — use anyOne for a single
// element (no ordering guarantee), or sort first for a fixed one (aBag asList sort first):
(Bag withAll: #(1, 1, 2)) anyOne        // => 1  // or 2, no ordering guarantee
Bag new anyOne  // => ERROR: empty_collection
```

`Set` and `Dictionary` are unordered the same way and follow the same rule —
see "Accessing an Empty Collection" above for the full `first`/`last`/`anyOne`
split.

`Bag collect:`, `select:` and `reject:` with a stateful (outer-local–writing) block raise `stateful_block_dispatch`. Use `asList` first if you need to filter with side-effects.

### Stream — Lazy Pipelines

Stream is Beamtalk's universal interface for sequential data. A single, sealed, closure-based type that unifies collection processing, file I/O, and generators under one protocol.

Operations are either **lazy** (return a new Stream) or **terminal** (force evaluation and return a result). Nothing computes until a terminal operation pulls elements through.

#### Constructors

<!-- btskip: reads files that a checkout does not have -->
```beamtalk
// Infinite stream starting from a value, incrementing by 1
Stream from: 1                     // 1, 2, 3, 4, ...

// Infinite stream with custom step function
Stream from: 1 by: [:n | n * 2]   // 1, 2, 4, 8, ...

// Stream from a collection (List, String, Set)
Stream on: #(1, 2, 3)             // wraps collection lazily

// Collection shorthand — List, String, and Set respond to `stream`
#(1, 2, 3) stream                  // same as Stream on: #(1, 2, 3)
"hello" stream                     // Stream over characters
(Set new add: 1) stream            // Stream over set elements

// Dictionary iteration — use doWithKey: instead of stream
#{#a => 1} doWithKey: [:k :v | Transcript show: k]

// File streaming — lazy, constant memory
(File lines: "data.csv") unwrap     // Stream of lines
File open: "data.csv" do: [:handle |
  handle lines take: 10           // block-scoped handle
]
```

#### Lazy Operations

Lazy operations return a new Stream without evaluating anything:

| Method | Description | Example |
|--------|-------------|---------|
| `select:` | Filter elements matching predicate | `s select: [:n \| n > 2]` |
| `collect:` | Transform each element | `s collect: [:n \| n * 10]` |
| `reject:` | Exclude elements matching predicate | `s reject: [:n \| n isEven]` |
| `drop:` | Skip first N elements | `s drop: 5` |

```beamtalk
// Build a pipeline — nothing computes yet
s := Stream from: 1
s := s select: [:n | n isEven]
s := s collect: [:n | n * n]
// s is still a Stream — no values computed
```

#### Terminal Operations

Terminal operations force evaluation and return a concrete result:

| Method | Description | Example |
|--------|-------------|---------|
| `take:` | First N elements as List | `s take: 5` → `#(2, 4, 6, 8, 10)` |
| `asList` | Materialize entire stream to List | `s asList` → `#(1, 2, 3)` |
| `do:` | Iterate with side effects, return nil | `s do: [:n \| Transcript show: n]` |
| `inject:into:` | Fold/reduce with initial value | `s inject: 0 into: [:sum :n \| sum + n]` |
| `detect:` | First matching element; raises `not_found` if none | `s detect: [:n \| n > 10]` |
| `detect:ifNone:` | First matching element, or the default if none | `s detect: [:n \| n > 10] ifNone: [0]` |
| `anySatisfy:` | True if any element matches | `s anySatisfy: [:n \| n > 2]` |
| `allSatisfy:` | True if all elements match | `s allSatisfy: [:n \| n > 0]` |

```beamtalk
// Terminal forces computation through the pipeline
((Stream from: 1) select: [:n | n isEven]) take: 5
// => #(2, 4, 6, 8, 10)

(Stream on: #(1, 2, 3, 4)) inject: 0 into: [:sum :n | sum + n]
// => 10
```

#### printString — Pipeline Inspection

Stream's `printString` shows pipeline structure, not values — keeping the REPL inspectable even for lazy data:

```beamtalk
(Stream from: 1) printString
// => "Stream(from: 1)"

(Stream on: #(1, 2, 3)) printString
// => "Stream(on: [...])"

((Stream from: 1) select: [:n | n isEven]) printString
// => "Stream(from: 1) | select: [...]"
```

#### Eager vs Lazy — The Boundary

Collections keep their **eager** methods (`select:`, `collect:`, `do:`, etc.) for simple cases. The `stream` message is the explicit opt-in to **lazy** evaluation:

<!-- btskip: example output is illustrative and differs from a live run (e.g. `Stream  (unevaluated — call as` vs `Stream(on: [...]) | select: [.`) -->
```beamtalk
// Eager — List methods return a List immediately
#(1, 2, 3, 4, 5) select: [:n | n > 2]
// => #(3, 4, 5)  // a List

// Lazy — stream methods return a Stream (unevaluated)
(#(1, 2, 3, 4, 5) stream) select: [:n | n > 2]
// => Stream  (unevaluated — call asList or take: to materialize)
```

The receiver makes the boundary visible: you always know whether you're working with a Collection (eager) or a Stream (lazy).

#### File Streaming

`File lines:` returns a `Result` holding a lazy Stream of lines — constant memory, safe for large files:

<!-- btskip: reads files that a checkout does not have -->
```beamtalk
// Read lines lazily
(File lines: "data.csv") unwrap do: [:line | Transcript show: line]

// Pipeline composition
(File lines: "app.log") unwrap select: [:l | l includes: "ERROR"]

// Block-scoped handle for explicit lifecycle control
File open: "data.csv" do: [:handle |
  handle lines take: 10
]
// handle closed automatically when block exits
```

On Linux, `File lines:` and `File open:do:` on a named pipe or a terminal (`/dev/stdin`) answer each line as soon as it arrives. On macOS and Windows the lines come in chunks, once the writer has filled a read buffer or closed the pipe. For a program's own stdin, prefer `Console linesDo:`.

**Across processes:** another process can consume a file-backed Stream while the process that created it is alive, but only one process at a time. To hand the data on without that dependency, materialize first: `(File lines: "data.csv") unwrap take: 100` returns a List. Collection-backed Streams have no such restriction.

#### File I/O and Directory Operations

`File` provides class methods for reading, writing, and managing files and directories. Both relative and absolute paths are accepted; security relies on OS-level permissions (ADR 0063).

| Method | Returns | Description |
|--------|---------|-------------|
| `File exists: path` | `Boolean` | A file (not a directory) is at the path; `entryType:` answers for any entry |
| `File readAll: path` | `Result(String, Error)` | Read entire file contents |
| `File writeAll: path contents: text` | `Result(Nil, Error)` | Write text to file (create/overwrite) |
| `File appendAll: path contents: text` | `Result(Nil, Error)` | Append text to file (create if needed) |
| `File writeNew: path contents: text` | `Result(Nil, Error)` | Create a file only if nothing is at the path (`already_exists` otherwise); `writeNewBinary:contents:` for bytes |
| `File writeNew: path contents: text mode: 8r600` | `Result(Nil, Error)` | The same, with the given permissions from the start; `writeNewBinary:contents:mode:` for bytes |
| `File info: path` | `Result(FileInfo, Error)` | `type`, `size`, `isExecutable`, `mode`, `inode` and `device`, links not followed |
| `File size: path` | `Result(Integer, Error)` | Size in bytes, links followed; a directory is an `io_error` |
| `File makeLink: newPath to: existingPath` | `Result(Nil, Error)` | Hard link: a second name for a file |
| `File makeSymlink: linkPath to: target` | `Result(Nil, Error)` | Symbolic link holding `target` as given |
| `File setMode: path mode: 8r600` | `Result(Nil, Error)` | Set the permissions |
| `File isFile: path` | `Boolean` | Test if path is a regular file |
| `File isDirectory: path` | `Boolean` | Test if path is a directory |
| `File mkdir: path` | `Result(Nil, Error)` | Create a directory (parent must exist) |
| `File mkdirAll: path` | `Result(Nil, Error)` | Create directory and all parents |
| `File listDirectory: path` | `Result(List(String), Error)` | List entry names in a directory |
| `File delete: path` | `Result(Nil, Error)` | Delete a file or empty directory (a symbolic link is removed, not its target) |
| `File deleteAll: path` | `Result(Nil, Error)` | Recursively delete a directory tree |
| `File rename: from to: to` | `Result(Nil, Error)` | Rename/move a file or directory |
| `File syncDirectory: path` | `Result(Nil, Error)` | Force a directory's entries to disk, so a rename or new file survives a power cut |
| `File absolutePath: path` | `Result(String, Error)` | Resolve path to absolute |
| `File parentDirectory: path` | `String` | The path without its last part (`"."` for a bare name) |
| `File fileName: path` | `String` | The last part of a path |
| `File extension: path` | `String` | The extension of the last part, with its dot, or `""` |
| `File tempDirectory` | `String` | OS temporary directory path |
| `File open: path mode: mode` | `Result(FileHandle, Error)` | Open a handle the caller must close |
| `File open: path mode: mode do: block` | `Result(R, Error)` | Block-scoped handle, closed on exit |
| `File openHandles` | `Array` | Outstanding `open:mode:` handles: `#[path, mode, owner]` |

```beamtalk
File writeAll: "output.txt" contents: "hello"
(File readAll: "output.txt") unwrap     // => "hello"
File mkdirAll: "target/data/logs"
(File listDirectory: "target/data") unwrap  // => #("logs")
File rename: "output.txt" to: "target/data/output.txt"
File delete: "target/data/output.txt"
File deleteAll: "target/data"
```

**Creating a file only once.** `writeNew:contents:` tests and creates in one step, so of many processes exactly one succeeds. Another process can see the file before all of its contents are written. It does not create missing parent directories. A path that ends in a slash never creates a file: `already_exists` if the directory is there, else `io_error`.

**Permissions.** A mode is an Integer in octal, such as `8r640`. With `writeNew:contents:mode:` the file never exists with other permissions and appears complete, so a secret is never readable by others. A bit that the system cannot apply is an `unsupported` error, never ignored.

**Replacing a file.** `rename:to:` over an existing file takes one step: another process sees the old file or the new one, also when the node is killed. On Windows this uses the `beamtalk-exec` helper that comes with Beamtalk. Without the helper the log has a warning, and a node that is killed at that moment can leave the old file beside its place as `erl-<hex>-<hex>.tmp`.

**Surviving a power cut.** Write a new file, `sync` its handle, `rename:to:` it over the old one, then `syncDirectory:` the directory.

| | Linux | macOS | Windows |
|---|---|---|---|
| `writeNew:contents:` | yes | yes | yes |
| `writeNew:contents:mode:`, `setMode:mode:` | yes, except the sticky bit | yes, except the sticky bit | `unsupported` error |
| `File info:`'s `mode` | permission bits | permission bits | `nil` |
| `syncDirectory:` | `fsync` | `F_FULLFSYNC`, which also empties the drive's cache | `unsupported` error |

On Linux and macOS, `writeNew:contents:mode:` needs a file system with permissions and hard links; FAT and some network shares answer `unsupported`.

#### Incremental File I/O — FileHandle

`File open:mode:` and `File open:mode:do:` give you a `FileHandle` for reading
and writing against the file's *current position*, instead of whole-file
class methods. This is what an append-only log wants: one open handle, an
explicit `sync` per record. The path must be a regular file (or a link to one): a
directory, a named pipe or a device is an `io_error`.

| Mode | Behaviour |
|------|-----------|
| `#read` | Read only; the file must exist |
| `#write` | Truncate or create, write only |
| `#append` | Create if absent; every write lands at end-of-file |
| `#readWrite` | Create if absent; existing contents kept |

Write-capable modes create missing parent directories.

| Method | Returns | Description |
|--------|---------|-------------|
| `handle read: n` | `Binary` | Up to `n` bytes from the current position |
| `handle readAll` | `Binary` | From the current position to end-of-file |
| `handle write: data` | `nil` | Write a String or Binary |
| `handle writeLine: data` | `nil` | Write followed by a newline |
| `handle position` | `Integer` | Current byte offset |
| `handle seek: offset` | `Integer` | Move to an absolute offset, returns it |
| `handle flush` | `nil` | Push buffered writes to the OS |
| `handle sync` | `nil` | fsync — force data to physical storage |
| `handle close` | `nil` | Close the handle (idempotent) |
| `handle isOpen` | `Boolean` | Whether the handle is still open |
| `handle lines` | `Stream(String)` | Lazy lines from the current position, which moves past each line answered |

Every method returns a `Result` except `isOpen`, which answers a Boolean, and
`lines`, which answers a Stream — with no Result to carry an error, `lines`
raises on a closed or write-only handle instead.

<!-- btskip: reads files that a checkout does not have -->
```beamtalk
// Block scope — the handle is closed however the block exits
(File open: "events.log" mode: #append do: [:handle |
  handle writeLine: "an event".
  handle sync
]) unwrap

// Caller-owned handle — you close it
handle := (File open: "data.bin" mode: #read) unwrap
(handle seek: 16) unwrap
header := (handle read: 4) unwrap
handle close
```

Reading past end-of-file is not an error: `read:` returns a binary shorter than
requested, and an empty binary once the handle is at end-of-file.

**Closed handles error, they don't crash.** Every operation on a closed handle
returns a structured `Result error:`, as does a read on a `#write` handle or a
write on a `#read` handle:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
(File open: "notes.txt" mode: #read do: [:handle |
  handle close.
  handle read: 1        // => Result error: FileHandle is closed
]) unwrap
```

Handles are process-scoped values (`HandleScoped(#process)`): they can be held
across calls but not sent to another actor. The descriptor underneath is a BEAM
process, so it keeps working wherever the handle is held on this node — but it
does not survive crossing a node boundary.

A handle from `open:mode:` is yours to close, but you are not the only backstop.
Beamtalk registers it against an *owner* and closes an owner's outstanding
handles when the owner dies. The rule is the same under the REPL,
`beamtalk run`, `beamtalk test` and a release, and whether the send is static
(`File open: p mode: m`) or dynamic (`File perform: #open:mode: ...`):

1. At the REPL, the **session** owns it, so the handle survives from one
   statement to the next.
2. Otherwise the **calling process** owns it — an actor, a supervisor worker,
   or the plain process a test method or `beamtalk run` script executes in.

The underlying descriptor lives exactly as long as its owner, no longer and no
shorter. `File openHandles` lists every outstanding handle as
`#[path, mode, owner]` for diagnostics. Still, reach for `open:mode:do:`
whenever a block scope will do — it needs no owner at all.

**Open blocks run in your own process.** `open:do:` and `open:mode:do:` are
lowered at the call site (ADR 0109), so only the open itself touches the `File`
class — the block, and the close that follows it, run where you called from.
A block may therefore message `File` again, holds no shared resource, and is
under no time limit:

```beamtalk
// Fine — the block is running in your process, not inside File
File open: "a.txt" mode: #read do: [:h | File exists: "b.txt"]
```

#### Side-Effect Timing ⚠️

Side effects in lazy pipelines run at **terminal** time, not at definition time:

```beamtalk
// This prints NOTHING — the pipeline is just a recipe
s := (Stream on: #(1, 2, 3)) collect: [:n | Transcript show: n. n * 2]

// This is when printing actually happens
s asList
// Transcript shows: 1, 2, 3
// => #(2, 4, 6)
```

If you need immediate side effects, use the eager collection method (`List do:`) or call a terminal operation right away.

### JSON of a Collection

`Json generate:` writes a collection as the array of its elements, in the order of `asList`; a `Dictionary` becomes an object. The rule is a method, `Collection>>asJson`, so your own `Collection` subclass follows it, and overrides `asJson` where another form fits better (a sorted map would answer a Dictionary). All elements are written out: `(1 to: 1000000)` gives a million numbers, and a `Bag` repeats each element as often as it occurs; write `aBag counts` for the short form. A `Tuple` and a `Stream` have no JSON form and raise a `type_error`: a Stream may never end, so send it `take:` first. For the same reason, a `Collection` of your own that never ends needs its own `asJson`.

```beamtalk
Json generate: #[1, (Queue withAll: #(2, 3))]  // => "[1,[2,3]]"
Json generate: (Stream from: 1)                // => ERROR: type_error
```

### JsonMapping — Declarative JSON Field Mapping

`JsonMapping` describes which fields of an object go on the wire, under which key, and through which optional converter block. `encode:` applies the mapping and answers a Dictionary. Unmapped fields are omitted.

`JsonMappable` is a protocol: implement class-side `jsonMapping -> JsonMapping` and `asJson` is provided. `Json generate:` finds it through the ordinary `asJson` hook, so nested mapped objects convert recursively. A hand-written `asJson` in the class body wins (ADR 0127 §3a). A `Collection` subclass already inherits an `asJson`, so there it needs `uses: JsonMappable overriding: #(#asJson)`.

```beamtalk
Value subclass: Issue
  uses: JsonMappable
  field: issueId = ""
  field: title = ""
  field: secret = "x"

  class jsonMapping -> JsonMapping =>
    JsonMapping new
      |> mapField: #issueId to: "issue_id"
      |> mapField: #title
```

`mapField:to:using:` takes a converter block for custom encoding. Chain entries with `|>`, not a cascade — `JsonMapping` is a Value and a cascade drops every update but the last (ADR 0145). A duplicate key in `mapField:to:` raises at build time; a field missing from the object raises at encode time. Works on Actors as well as Values.

Rules (BT-5191):

- **Built once per class.** `asJson` encodes with `JsonMapping forClass: self class`: `class jsonMapping` runs once, is validated, and is cached until any class is loaded, reloaded or removed. It must answer the same mapping every time.
- **nil.** A nil (converted) value is emitted as `null`. `|> omittingNil` answers a mapping that leaves such keys out.
- **Inheritance.** A subclass inherits `asJson` and the parent's `class jsonMapping`. If it declares fields of its own, `asJson` raises a `user_error` naming them; override `class jsonMapping` (`super jsonMapping |> mapField: #extra`, or `super jsonMapping` to keep them off on purpose).
- **Secrets.** On an Actor, a mapped `secretState` slot (inherited ones included) is emitted as `"[redacted]"`, as in `sys:get_status`. A `Value`'s `secretFields` are not redacted in JSON: leave the field out of `class jsonMapping` to keep it off the wire. A converter on a secret slot's entry is the explicit opt-out: it receives the real value, so *any* converter on a secret slot (even `[:v | v asString]`) puts the secret on the wire. If the secret metadata cannot be read, `encode:` raises a `runtime_error`.
- **Validation.** `encode:` validates the entries however they were built (`withEntries:` included): each needs a Symbol `#field`, a String or Symbol `#key` and a Block or nil `#using`, with no repeated key.
- **Errors and cycles.** A converter's error is re-signalled as the same exception (class and kind kept) with a message naming the field and key. `encode:` is shallow; `Json generate:` encodes converter results and nested `asJson` objects, and raises a `type_error` on a cycle.

### Diagnostic Suppression (`@expect`)

The `@expect` directive suppresses a specific category of diagnostic on the immediately following expression. It is a first-class language construct (not a comment) parsed as an expression in any expression list. Directives stacked above one expression all apply to it. A directive is no part of what a method does: a method whose body is `self delegate` still delegates with an `@expect` above it.

<!-- btskip: shows `@expect` directives, which need an enclosing method -->
```beamtalk
@expect dnu
someObject unknownMessage   // DNU hint suppressed

@expect type
42 + "hello"                // type warning suppressed

@expect type
42 unknownMethod            // also suppresses method-not-found (DNU) hints

@expect unused
x := computeSomething       // unused-variable warning suppressed

@expect all
anything                    // any diagnostic suppressed (discouraged — use a specific category)

@expect unresolved_ffi, type
(Erlang some_module) someCall   // suppresses both categories on this one expression
```

**Combined form (BT-3387):** A single `@expect` can list more than one category, separated by commas, to suppress every listed category on the same following expression or declaration — useful when one expression genuinely triggers two independent diagnostics at once (e.g. an FFI call to an unknown module — outside the known-OTP list, the `beamtalk_*` modules, and the package's own dependency/native modules — whose return type is also inferred as `Dynamic`). The directive is only reported stale if *none* of its listed categories match a real diagnostic and the run checked every one of them; if at least one does, the directive is satisfied even though another listed category turned out unnecessary.

**Suppression categories:**

| Category | Suppresses |
|----------|-----------|
| `dnu` | Does-not-understand hints |
| `type` | Type mismatch warnings *and* method-not-found (DNU) hints |
| `unused` | Unused variable warnings |
| `type_annotation` | Missing or redundant type annotation warnings in typed classes |
| `inheritance` | Nothing today: the sealed-class/sealed-method constraint violations are errors, which no category suppresses (see below). Kept so existing directives parse; such a directive reports `@expect cannot suppress an error`. `actor_new` is the same: `Actor new` is always an error |
| `visibility` | A name or message that reaches an `internal` class or method from outside its package (see [Visibility and Access Control](#visibility-and-access-control-adr-0071)) |
| `unresolved_class` | A class name the compiler cannot find in the compilation unit, in an expression or a type annotation (`unknown type`); suppress it when the class exists at runtime |
| `unresolved_ffi` | An `Erlang module` reference whose module the compiler does not know (suppress it when the module exists at runtime) |
| `arity_mismatch` | An Erlang FFI call whose argument count differs from the function's arity |
| `sendability` | A block that captures a process-bound handle, or a value from code not loaded at the same version on the far node, and is sent to another process or node (`remote_code_mismatch` at run time) |
| `match_arm_block` | A `match:` arm whose body is a bare block literal, which answers the Block as a value and never runs its statements (skipped when every arm is a block) |
| `binary_string_compare` | A hint: a `Binary` compared to a `String`, or used as a key of a `Dictionary(String, V)` / element of a `Set(String)`, which is always false or a miss (ADR 0086) |
| `class_method_process_resource` | A class-side method that runs in the caller's process (ADR 0142) directly creates a resource tied to the caller (`ets:new`, `open_port`, `link`, `monitor`, timers, …) or acts on the caller (`self()`, the process dictionary, `process_flag`) (BT-4302). In a constructor (`new`, `new:`, `startLink`, `startLink:`) also through a helper of the same package (BT-7199) |
| `cascade_drops_update` | A non-final cascade message on a value receiver that answers an updated copy, which the cascade discards (`p withX: 5; withY: 10`, ADR 0145 § 3, BT-4512) |
| `discarded_update` | A non-final statement-level send on a value receiver that answers an updated copy, which is thrown away (`p withX: 5.` alone, ADR 0145 § 3, BT-4522) |
| `ffi_nested_string` | A `String` nested in a collection argument (`List(String)`, `Dictionary` keys/values, `Tuple`) to a stock Erlang call reaches it tagged; an Erlang comparison against raw binaries misses (BT-4243, see [Strings at the FFI boundary](beamtalk-native-erlang.md#strings-at-the-ffi-boundary)) |
| `actor_state_abroad` | A block that touches its actor's state where it runs outside the actor's process (ADR 0137) *(lint-only, see below)* |
| `dead_assignment` | `beamtalk lint`'s "assignment inside an escaping block" check *(lint-only, see below)* |
| `lint` | Style/redundancy findings: `beamtalk lint`'s unnecessary-parentheses, redundant trailing `^`, cascade-candidate, … passes, plus the unreachable-code / shadowed-variable / unattached-doc-comment advisories *(lint-only, see below)* |
| `all` | Any diagnostic on the following expression *(discouraged — use a specific category)* |

**Errors are not suppressible (BT-5725):** `@expect` removes warnings, hints and lints, never an error. No category, not even `all`, removes a diagnostic of error severity, whatever its category: an error stops compilation, so hiding it would only move the failure to a later stage with a different message, or let broken code through. Examples are the class-side `self.x` error ("a class has no slots", ADR 0153), which carries the `type` category, a sealed-class violation (`inheritance`), and a misplaced `Foo >> sel` definition: one whose class is not defined in the same file (ADR 0152), one on a protocol, or an instance-side one on a same-file `native:` actor (BT-5184). A directive whose only matching diagnostics are errors leaves them in place and reports `@expect cannot suppress an error` (a warning) instead of "stale". (A directive inside a protocol's provided method is never reported stale, because whether its diagnostics exist depends on which classes use the protocol, so it gets no such warning either.) To test a runtime guard behind a compile-time error, reach it through a dynamic send such as `Counter perform: #new`. Raising a soft category to `"error"` in `[diagnostics]` happens after `@expect`, so such a diagnostic can still be suppressed.

**Lint-only categories (`dead_assignment`, `lint`, `actor_state_abroad`):** the diagnostics these suppress are produced only by `beamtalk lint`'s dedicated passes, which `beamtalk build`/`beamtalk test`, the LSP, and the REPL never run. Those surfaces therefore leave such a directive alone — neither satisfied nor reported stale — and only `beamtalk lint` validates it (BT-3384). `@expect lint` exists for test fixtures that deliberately pin a codegen shape the style lint would otherwise tell you to rewrite (e.g. a trailing `^` whose explicit-return lowering is the thing under test); ordinary code should just take the lint's advice.

**`@expect type` for method-not-found diagnostics:**

`@expect type` suppresses DNU hints unconditionally. A common use-case is type-erasure boundaries where `Result.unwrap` (or any other method returning `Object`) causes the type system to lose track of the concrete type:

<!-- btskip: shows `@expect` directives, which need an enclosing method -->
```beamtalk
// Result.unwrap returns Object — the type system cannot verify 'size' exists
@expect type
self assert: someResult unwrap size equals: 10
```

This is preferred over `@expect dnu` at type-erasure boundaries because it communicates *why* the diagnostic appears: a type-system limitation, not intentional dynamic dispatch.

**Declaration-level `@expect`:** In addition to suppressing diagnostics on expressions, `@expect` can be placed before `uses:` lines, `state:`/`field:` declarations and method definitions inside a class body, and above a method written outside it (`Counter >> make => ...`). There it must be alone on its line and indented no deeper than the method; otherwise it belongs to the body above. An `@expect` at column 0 ends the class or protocol body above it when a definition follows: above a `Foo >> m` it is that method's, and above a class, protocol or `type` definition it covers that definition. A directive at the top of a file always covers whatever comes next, never something further down. For a class or protocol that is the header line and what is reported about the definition as a whole, not its members (put an `@expect` on each member that needs one); for a `type` alias it is the whole declaration. Below a class, but not a protocol, it can also cover a statement at column 0. On a method's header line, `a => @expect type. n foo` covers the statement that follows it. A `(` at column 0 below a class or protocol header, a `uses:` line, a `type` alias, a `state:` field or a protocol signature starts a statement; type parameters are written on the line of the name. This suppresses diagnostics that fire on the declaration itself:

<!-- btskip: re-declares a stdlib class for illustration -->
```beamtalk
typed Object subclass: Collection(E)
  @expect type
  first => (Erlang erlang) hd: self asErlangList   // polymorphic return — suppress missing-annotation warning
```

Declaration-level `@expect` supports the same categories, combined-category lists, and stale-directive rules as expression-level `@expect`.

**Unknown categories are parse errors:** Writing an unknown category (e.g. `@expect selfcapture`) is rejected at parse time with an error listing the valid names. This prevents typos from silently suppressing nothing.

**Stale directives:** If `@expect` does not suppress any diagnostic (because no matching diagnostic exists on the following expression or declaration), the compiler emits a warning to prevent directives from silently becoming out of date.

`@expect` works inside method bodies, inside block bodies (e.g., `ifTrue: [...]`, `collect: [...]`, `whileTrue: [...]`), on declarations in class definitions, inside `Protocol define:` bodies (above a provided method, to suppress a provision diagnostic published in the protocol file — `beamtalk build` and `beamtalk lint` only; BT-3671), and at module scope (BT-2010).

**Where `@expect` is evaluated (BT-2851):** `@expect` directives are matched and applied by a single function, `apply_expect_directives`, called at the end of both diagnostic pipelines:

- `beamtalk lint` — after parsing, lint passes, and semantic analysis (`collect_diagnostics` in the CLI's `lint` command).
- `beamtalk build` / `beamtalk test` / the LSP — after semantic analysis and all post-analysis passes (`compute_project_diagnostics`, the unified pipeline from BT-2009).

"Stale" means: for a given `@expect` directive, *this specific diagnostic run* produced no diagnostic of a matching category whose span falls inside the annotated expression or declaration. Both pipelines share the same semantic-analysis entry points and the same matching logic, so a diagnostic that either surface can produce is treated identically by both — an `@expect` is not stale on one surface and legitimate on the other for the same diagnostic.

This includes Erlang FFI argument-type diagnostics (`@expect type` on a call like `Erlang lists reverse: 42`): both `beamtalk lint` and `beamtalk build`/`beamtalk test` type-check FFI calls against the same native-type registry, populated by the same extractor (`extract_type_specs`) from OTP/dependency `.beam` files. Earlier, lint read that registry only from an on-disk cache (`_build/type_cache/`) written by a *previous* `beamtalk build`; on a project that had never been built, the cache read returned nothing, lint silently skipped the FFI argument-type check, and any `@expect type` added to suppress the corresponding build-time diagnostic was then reported "stale @expect" by lint. Lint now calls the same live extractor build does — which still reads the on-disk cache as a fast path when it is fresh — so both surfaces populate the registry identically regardless of build order.

### Pragma Annotations (`@primitive` and `@intrinsic`)

The standard library uses pragma annotations to declare methods whose implementations are provided by the compiler or runtime rather than written in Beamtalk code.

There are two pragma forms:

| Pragma | Syntax | Purpose |
|--------|--------|---------|
| `@primitive` | Bare (no selector) | **Selector-based dispatch**, selector inferred from the enclosing method. Equivalent to `@primitive "sel"` where `sel` is the method's own selector. Preferred form. |
| `@primitive "selector"` | Quoted selector | Same selector-based dispatch, but with an **explicit selector override** — used when the runtime function name differs from the method selector (e.g. class-side aliases like `signal => @primitive "classSignal"`). |
| `@intrinsic name` | Unquoted identifier | **Structural intrinsic** — the compiler generates specialized code inline. Used for spawning, block evaluation, control flow, reflection, etc. |

Both forms are semantically equivalent at the compiler level (they produce the same AST node), but the naming convention distinguishes their intent:

**`@primitive` (bare or quoted)** — runtime-dispatched method implementations. A bare `@primitive` infers its selector from the method, so the explicit string is only needed for genuine renames:
<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// In stdlib/src/integer.bt — bare form, selector inferred ('+' and 'asString')
+ other => @primitive
asString => @primitive

// In stdlib/src/exception.bt — explicit override (method 'signal' → runtime 'classSignal')
class signal -> Never => @primitive "classSignal"
```

**`no_user_code` (stdlib only).** A selector-based `@primitive` may end with the word `no_user_code` on the same line. It promises the primitive never runs user code for any argument, so the compiler can skip the state-threading bracket around the call in an actor method (ADR 0137 §4):

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// In stdlib/src/list.bt
size -> Integer => @primitive no_user_code
isEmpty -> Boolean => @primitive no_user_code
```

The promise is checked when the stdlib is built (`beamtalk build-stdlib` fails on a bad mark): the class must be `sealed`, the pragma selector-based (not `@intrinsic`, not an explicit quoted selector), and every parameter a primitive type or a sealed value type (a block or an open class could run user code). It is for stdlib authors; `stdlib/src/` is its only use, and the stdlib tests run through it. See [actor-state-cell.md](development/actor-state-cell.md).

**`@unchecked(param)` (stdlib only, ADR 0160 §9).** The stdlib's typed parameters get a generated argument type check at method entry and at the call sites that bypass the callee. `@unchecked(param)` opts one parameter out of that check while its declared type stays for the compile-time checker and block inference. There is **one spelling for both body kinds**: it is a property of the method head, written after the return type (if any) and before `=>`, so a `@primitive` body and a Beamtalk body write it the same way:

<!-- btskip: stdlib method-signature sketch (pragmas and a primitive body), not evaluable source -->
```beamtalk
// A primitive body: `5 + aMoney` reaches `Money>>plusFromNumber:` (ADR 0116)
/// unchecked(other): the reflected `*FromNumber:` hooks accept user numeric types (ADR 0116)
+ other :: Number -> Number @unchecked(other) => @primitive

// A Beamtalk body
/// unchecked(aBlock): evaluated only when the receiver is true; `false and: 42` stays accepted
and: aBlock :: Block(Boolean) -> Boolean @unchecked(aBlock) =>
  self ifTrue: aBlock ifFalse: [false]
```

Grammar: `@unchecked(` *parameter-name* `)`, zero or more, in the method head after the optional `-> Type`. A method with several unchecked parameters repeats the marker: `@unchecked(i) @unchecked(v)` (Beamtalk has no list comma). The name must be one of the method's own parameters: `@unchecked(other)` on a method with no parameter `other`, a repeated name, or a malformed marker is a compile error. A marker on a user class compiles but has no effect, since only stdlib methods get generated checks.

`just lint-unchecked-params` requires every unchecked parameter to carry a reason in the `///` block directly above the method, as a line `/// unchecked(param): <reason>`.

**`@intrinsic` (unquoted)** — compiler structural intrinsics:
<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// In stdlib/src/block.bt
value => @intrinsic blockValue
whileTrue: bodyBlock => @intrinsic whileTrue

// In stdlib/src/value.bt
class sealed new -> Self => @intrinsic basicNew

// In stdlib/src/object.bt
hash -> Integer => @intrinsic hash
```

The structural intrinsics in use: `blockValue`, `blockValue1`–`blockValue3`, `blockValueWithArguments`, `whileTrue`, `whileFalse`, `unaryWhileTrue`, `unaryWhileFalse`, `repeat`, `onDo`, `ensure`, `basicNew`, `basicNewWith`, `hash`, `respondsTo`, `fieldNames`, `fieldAt`, `fieldAtPut`, `hasField`, `clearField`, `dynamicSend`, `dynamicSendWithArgs`, `error`, `erlangModuleLookup`, `erlangApply`, `classBuilderRegister`, and the logger intrinsics `loggerInfo`, `loggerWarn`, `loggerError`, `loggerDebug` with their `...Meta` forms. `timesRepeat:`, `to:do:` and `to:by:do:` are ordinary Beamtalk methods, not intrinsics.

**`Actor>>spawn`/`spawnWith:` (BT-3072).** Unlike the intrinsics above, `spawn`/`spawnWith:` are *not* `@intrinsic` — `actor.bt` declares real FFI bodies (`(Erlang beamtalk_actor_ffi) doSpawn: self`). The compiler's static `Counter spawn` / `self spawn` call sites still lower directly to the class module's `spawn/0,1` (one call to `beamtalk_actor_start:spawn_instance/4`) and to `class_self_spawn` — the declared body is the documented source of behaviour for the dynamic dispatch path, mirroring `spawnAs:`/`spawnWith:as:`'s existing FFI-body shape. See `stdlib/src/actor.bt`.

**`Actor>>new`/`new:` (BT-3074).** Also not `@intrinsic` — `actor.bt` declares real bodies that send `Exception signalKind:class:selector:hint:` (BT-3042), the general-purpose pure-Beamtalk way to raise a named error kind with a hint. Both are found by the ordinary class-side look-up ([ADR 0170](ADR/0170-constructors-by-ordinary-look-up.md)). For `new` it then runs the generated `new/0` of the actor's module, one call to `beamtalk_actor_start:refuse_new/1`, which raises the same error; for `new:` it runs the declared body. The type checker correctly proves these bodies diverge via the class-side keyword send to `Exception signalKind:class:selector:hint:` (BT-3075 unified the type-string resolver).

**Relationship to `native:` (ADR 0101).** `@primitive` and `@intrinsic` cover native BEAM *value types* and compiler *substrate*. A third mechanism, the class-level `native:` declaration with `=> self delegate` bodies, covers whole-class **delegation** to a single Erlang module (a stateless `Object` such as `Stream`, or an `Actor` gen_server). Pick by what the method needs: guarded dispatch → `@primitive`; the dispatch act itself (`==`, `class`, `perform:`, actor lifecycle) → `@intrinsic`; pure pass-through to one module → `native:`. See [`native:` for stateless Objects](beamtalk-native-erlang.md#native-stateless-objects--native-for-object).

**`whileTrue:`/`whileFalse:`/`repeat`/`on:do:`/`ensure:` via `perform:` (BT-2908).** These five structural intrinsics have real semantics only at the call-site interception the compiler recognizes for a literal message send (e.g. `[cond] whileTrue: [body]` written directly in source). Reaching the compiled method body through any other dispatch path — `perform:`, `perform:withArguments:`, or other generic/dynamic sends — used to resolve to a placeholder and raise a misleading `does_not_understand` naming the wrong (internal) selector. This is now handled the same way BT-2812/BT-2888 handle it for `value*`/`do:`/`collect:`/etc.: a **Tier 1** (pure) condition/receiver/handler/cleanup block gets a real generic implementation — a runtime loop for `whileTrue:`/`whileFalse:`/`repeat`, a runtime `try`/`catch` for `on:do:`/`ensure:` — since neither needs the block's literal AST, only its (opaque, already-evaluated) fun value. A **Tier 2** (stateful, ADR-0041) block reached this way raises a clear `#stateful_block_dispatch` error instead, since a generically-dispatched call site has no live `StateAcc` to thread mutations through. `respondsTo:` returns `true` for these selectors either way, since the method genuinely is defined.

---

### Ets — Shared In-Memory Tables

`Ets` wraps OTP ets tables: either shared between actors without message-passing overhead, or private to one actor.

| Constructor | Name | Who may read / write | Use for |
|---|---|---|---|
| `Ets new: #name type: t` | node-global | any process / any process | State shared between actors |
| `Ets newOrExisting: #name type: t` | node-global | any process / any process | Shared state that may already exist |
| `Ets private: t` | none | owner only / owner only | One actor's internal state, secrets |
| `Ets protected: t` | none | any process / owner only | One writer, many concurrent readers |

#### Creating a Table

```beamtalk
// Create a named public table
cache := Ets new: #myCache type: #set

// Table types
Ets new: #t1 type: #set          // one entry per key (unordered)
Ets new: #t2 type: #orderedSet   // one entry per key (sorted keys)
Ets new: #t3 type: #bag          // multiple entries per key, values differ
Ets new: #t4 type: #duplicateBag // multiple identical entries per key

// Look up an existing named table from another actor
cache := Ets named: #myCache

// Unnamed tables, owned by the caller
secrets := Ets private: #set      // only this process may use it
board := Ets protected: #set      // others may read, only this process writes
```

A named table's name is global to the node, so a second instance of the same actor cannot create the same name again (`already_exists`). Unnamed tables avoid that: create one per actor in `initialize` and keep it in a field typed `:: Ets`. They have no name, so `Ets named:` cannot find them. Using one from a process its protection forbids, or calling `delete` from any process but the owner, raises `access_denied`, not a raw `badarg`. At the REPL, a named table (`new:type:`, `newOrExisting:type:`) belongs to the session, so it stays usable across inputs and is deleted when the session ends (see [Table Lifecycle](#table-lifecycle)); an unnamed table (`private:`, `protected:`) belongs to the short-lived process that evaluated the input and is deleted when that input finishes, so create it in the actor that uses it. Printing or inspecting an `Ets` never shows its entries.

```beamtalk
Actor subclass: SessionStore
  state: table :: Ets

  initialize -> Nil =>
    self.table := Ets private: #set
    nil

  remember: id state: s => self.table at: id put: s
  claim: id => self.table removeKey: id ifAbsent: [nil]
```

#### Reading and Writing

```beamtalk
cache at: "key" put: 42         // => _  // insert or update
cache at: "key"                 // => 42
cache at: "missing"             // => nil  // not an error
cache at: "missing" ifAbsent: [0]  // => 0  // evaluate block when absent
cache at: "key" ifPresent: [:v | v + 1]  // => 43  // evaluate block if present; nil if absent
cache at: "key" ifPresent: [:v | v * 10] ifAbsent: [0]  // => 420  // one lookup; a stored nil is present
cache includesKey: "key"        // => true
cache includesKey: "other"      // => false
cache includes: 42              // => true  // scan values
```

#### Iteration and Snapshots

`Ets` conforms to `Enumerable(V)`, so collection messages work over a point-in-time snapshot of values:

```beamtalk
cache do: [:v | Transcript show: v printString]  // => _
(cache select: [:v | v > 10]) size  // => 1
(cache collect: [:v | v * 2]) first  // => 84

// Key/value iteration (doWithKey: is an alias of keysAndValuesDo:)
cache keysAndValuesDo: [:k :v | Transcript show: k printString ++ " => " ++ v printString]  // => _
cache doWithKey: [:k :v | Transcript show: k]  // => _

// Snapshot to Dictionary
d := cache asDictionary          // => #{"key" => 42}

// Snapshot values to List
vs := cache values               // => _
vs first                         // => 42
```

#### Atomic Operations

For `#set` and `#orderedSet` tables only (raises `unsupported_table_type` on bag tables):

```beamtalk
cache at: "hits" increment: 1   // => _  // atomic add via ets:update_counter; missing key starts at 0
cache at: "key" update: [:v | (v ifNil: [0]) + 1]  // => _  // atomic read-modify-write (CAS loop)
```

`at:update:` runs an optimistic compare-and-swap loop: the block receives the current value (`nil` if missing) and must be side-effect-free, since it may run more than once under contention.

#### Other Operations

```beamtalk
cache size                      // => 2  // number of entries
cache isEmpty                   // => false
cache isNotEmpty                // => true
cache keys size                 // => 2  // List of all keys (order unspecified for #set)
cache removeKey: "key"          // => _  // delete entry; no-op if key is absent
cache removeKey: "key" ifAbsent: [nil]  // => nil  // atomically remove and answer the value (ets:take)
cache removeAll                 // => _  // remove all entries, keep the table
cache delete                    // => _  // destroy the table; frees all memory
```

#### Cross-Actor Sharing

Tables made with `new:type:` are process-owned but publicly readable and writable. Create a named table in one actor, then retrieve it from another:

```beamtalk
// Actor A — create the table
cache := Ets new: #requestCache type: #set
cache at: "token" put: "abc123"

// Actor B — retrieve by name
cache := Ets named: #requestCache
cache at: "token"               // => "abc123"
```

#### Table Lifecycle

The owning process (the one that called `Ets new:type:`, `private:` or `protected:`) holds the table. When that process terminates, the table is automatically deleted by the OTP runtime. Only the owning actor should call `delete` on the table — other actors should request deletion by messaging the owner. A named table is public, so ETS does not stop another process deleting it; a `private:`/`protected:` table raises `access_denied` on a `delete` from any process but the owner. A `delete` of a table that is already gone raises `stale_table`, for named and unnamed tables alike. Call `delete` explicitly in the owner to release memory before the process exits.

At the REPL and through MCP `evaluate`, every input runs in a short-lived worker process, so it would be the owner of a table it creates. A named table is instead inherited by the session when the worker exits (an ETS `heir`, BT-6225): `t := Ets new: #cache type: #set` in one input and `t at: "a" put: 1` in the next work, and the table is deleted when the session ends. A `private:`/`protected:` table is not handed on: its protection ties it to the evaluating process.

---

### Queue — O(1) Amortised FIFO Queue

`Queue` wraps Erlang's `:queue` module, providing O(1) amortised enqueue and dequeue. It is a value type: each mutation returns a new `Queue` rather than modifying the receiver. Use `Queue` instead of `List` when O(1) amortised head/tail access matters.

#### Creating a Queue

```beamtalk
q := Queue new        // empty queue
```

#### Enqueueing and Dequeueing

```beamtalk
q2 := q enqueue: 1
q3 := q2 enqueue: 2
result := q3 dequeue         // => {1, _}
value := result at: 1       // => 1
rest := result at: 2        // => _  // the queue holding [2]
```

`dequeue` returns a `Tuple` of `{value, newQueue}`. Raises `empty_queue` if the queue is empty.

#### Iterating a Queue

`Queue` is a `Collection`, so it answers `do:`, `collect:`, `select:`, `reject:`, `detect:ifNone:`, `inject:into:` and `includes:`, iterating front first. `collect:`, `select:` and `reject:` answer a new `Queue` in the same order. `Queue withAll:` builds a queue from a list (or any `Collection`), and `asList` answers the elements front first (BT-6407).

```beamtalk
q := Queue withAll: #(1, 2, 3, 4)
(q collect: [:x | x * 10]) asList           // => #(10, 20, 30, 40)
(q select: [:x | x isEven]) asList          // => #(2, 4)
q inject: 0 into: [:acc :x | acc + x]       // => 10
```

#### Other Operations

<!-- btskip: does not run as written: empty_queue error in 'peek' on Queue -->
```beamtalk
q peek                        // => front element without removing (raises empty_queue if empty)
q isEmpty                     // => true  // or false
q size                        // => number of elements (O(n))
```

---

### AtomicCounter — Lock-Free Shared Counter

`AtomicCounter` provides a named integer counter backed by Erlang's `atomics`. Increments and decrements are atomic and safe for concurrent access from multiple actors without message-passing overhead.

#### Creating a Counter

```beamtalk
c := AtomicCounter new: #requests     // create named counter starting at 0
c := AtomicCounter named: #requests   // look up existing counter from another actor
```

#### Atomic Operations

```beamtalk
c increment                    // atomically add 1, return new value
c incrementBy: 5               // atomically add N, return new value
c decrement                    // atomically subtract 1, return new value
c decrementBy: 3               // atomically subtract N, return new value
c compareAndSet: 7 to: 8       // atomically set 8 if the value is 7, return whether it was
c value                        // instantaneous read; may observe a stale value under concurrent updates or reset
c reset                        // set to 0, return nil (not atomic with concurrent increments/decrements)
c delete                       // delete the counter, return nil
```

#### Cross-Actor Sharing

```beamtalk
// Actor A — create
c := AtomicCounter new: #hits

// Actor B — look up by name and increment
c := AtomicCounter named: #hits
c increment
```

#### Counter Lifecycle

A counter belongs to the runtime, not to the process that created it: it lives until `delete` or until the node stops. After `delete` the counter is stale, and any operation on it raises `stale_counter`, until `new:` creates a counter with the same name again. The stale counter can then use the new one, but not delete it: `delete` only deletes the counter it was sent to.

The value is a signed 64-bit integer. An operation that would leave that range raises `argument_error` and leaves the counter unchanged.

---

### TestCase — BUnit Testing

`TestCase` is a `Value subclass:` — setUp returns a new self with fields set (functional pattern), matching Erlang's EUnit and Elixir's ExUnit. The test runner threads the setUp return value to each test method. Each test gets a fresh copy, so tests cannot corrupt state for each other.

A test asserts with `self assert:equals:` and the other assertion methods. A `// =>` comment in a `TestCase` method is not checked, and the compiler warns about it; `// =>` asserts only in `.btscript` expression tests and documentation examples.

<!-- btskip: illustrative BUnit test class: it uses classes the page does not define -->
```beamtalk
TestCase subclass: CounterTest
  field: counter = nil

  setUp => self.counter := Counter spawn

  testIncrement =>
    self.counter increment.
    self assert: (self.counter getValue) equals: 1
```

For multiple fields, chain the assignments — the LAST statement is what the runner threads through as `self`:

<!-- btskip: illustrative BUnit test class: it uses classes the page does not define -->
```beamtalk
TestCase subclass: IntegrationTest
  field: db = nil
  field: cache = nil

  setUp =>
    self.db := DB connect
    self.cache := Cache spawn

  testLookup =>
    self.cache at: "key" put: "value".
    self assert: (self.cache at: "key") equals: "value"
```

**Key points:**
- Declare test instance variables with `field:` (not `state:`) since TestCase is a Value subclass
- `self.field := value` in the LAST statement of `setUp` returns the updated self — this is a special case for value-type field assignment (BT-833/BT-900), not the general rule that an assignment evaluates to the assigned value.
- Each test method receives the setUp'd value as `self` — mutations to actor references work normally, but `self` itself is immutable

**Any statement after the last `self.field := value` silently drops that field** (BT-3391) — `setUp`'s return value is always its last expression's value, and only a trailing field assignment (or bare `self`) evaluates to the updated self. Adding one more line after your last assignment — a `super setUp` call, a log line, an unrelated local — makes `setUp` return THAT statement's value instead, and every field set above it reads back as its default in every test method, with no compile or runtime error:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
setUp =>
  self.db := DB connect
  self.cache := Cache spawn
  Transcript show: "set up".   // <- adding this line breaks self.db and self.cache!
```

Fix it by ending with an explicit trailing `self`:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
setUp =>
  self.db := DB connect
  self.cache := Cache spawn
  Transcript show: "set up".
  self   // <- carries both field mutations forward
```

`beamtalk build`/`beamtalk lint` warn when a `setUp` mutates a field — via `self.field := value` or a `with<Field>:` send — and its last statement isn't a bare `self`, another field assignment, a `with<Field>:` send (or a chain of them, nested or written as a `|>` pipeline), or a cascade on `self` whose only `with<Field>:` message is its last.

A cascade on `self` with more than one `with<Field>:` message does not return the updated self either ([ADR 0145](ADR/0145-cascade-pipeline-semantics.md)). A cascade sends every message to the original receiver, so on a value each `with*:` returns its own copy and the cascade's value is the last message's result alone — every `with*:` before the last is silently dropped. The general `cascade-drops-update` warning reports this at each dropped message (here, `withCounter:`), so the `setUp` check adds no second warning of its own for this shape — also when `setUp` ends in a local bound to such a cascade (BT-4573). One `@expect cascade_drops_update` on the statement silences it. If `cascade-drops-update` cannot prove every dropped message (for example, one is a hand-written `with*:` method with no `-> Self` return annotation), the `setUp` warning above still fires. Turning `cascade-drops-update` off under `[diagnostics]` opts the project into fan-out cascades on values, so this shape then gets no warning at all. Chain the sends with a [pipeline](#pipelines--adr-0145) instead, so each one applies to the previous result:

<!-- btskip: method or declaration shown without its enclosing class -->
```beamtalk
// Wrong — `self withCounter: 1; withDb: 2` keeps only `db`; `counter` stays at its default
setUp => self withCounter: 1; withDb: 2

// Right — each send receives the copy the previous one returned
setUp => self withCounter: 1 |> withDb: 2

// Also right — the nested form the pipeline stands for
setUp => (self withCounter: 1) withDb: 2
```

Chained `with*:` setters (`self withCounter: (Counter spawn)`) remain a valid alternative to `self.field := value` — each `with*:` call itself returns the fully updated self, so the chain's own last call already carries every field set through. This only holds when the `with*:` chain is itself the trailing statement of `setUp`: like a bare `self.field := value`, its self-preserving return value only threads through when nothing follows it — the same trap applies, and `beamtalk lint` (BT-3391/BT-3395) warns for both forms.

#### Suite-Level Setup — setUpOnce / tearDownOnce

For expensive fixtures shared across all tests in a class (database connections, ETS tables, supervisor trees), override `setUpOnce` and `tearDownOnce`. These run once per class, not once per test.

`setUpOnce` returns a fixture value accessible in each test method via `self suiteFixture`:

<!-- btskip: illustrative BUnit test class: it uses classes the page does not define -->
```beamtalk
TestCase subclass: DatabaseTest
  setUpOnce => Database connect: "test_db"
  tearDownOnce => self suiteFixture close

  testQuery =>
    result := self suiteFixture query: "SELECT 1"
    self assert: result equals: 1

  testInsert =>
    self suiteFixture execute: "INSERT INTO t VALUES (1)"
    self assert: (self suiteFixture query: "SELECT count(*) FROM t") equals: 1
```

**Lifecycle order:** `setUpOnce → (setUp → test → tearDown)* → tearDownOnce`

**Key points:**
- `setUpOnce` returns the fixture value (any type). The default returns `nil`.
- `tearDownOnce` accesses the fixture via `self suiteFixture` for cleanup.
- `self suiteFixture` answers `nil` inside `setUp`: the runner injects the fixture before each test method, after `setUp` has run. Read it in the test methods and in `tearDownOnce`.
- `tearDownOnce` runs even if tests fail.
- An error in `tearDown` or `tearDownOnce` does not change a test's result. It is logged as a warning (`beamtalk test --show-logs`).
- If `setUpOnce` raises an error, all tests in the class fail with a clear message.
- Per-test `setUp`/`tearDown` still run for each test, providing both shared and per-test state.

#### Messages That Nobody Understands

A cast (`worker foo!`) that the actor has no method for is an error in the log, and
the actor carries on. So that a test doesn't pass over one, `beamtalk test` fails a
test during which it was logged. The message belongs to the test that started the
actor, also when tests run in parallel. A cast that arrives after the test has
ended is too late to be seen, so send the actor an ordinary message after it: its
answer shows that the cast has arrived.

An actor that `setUpOnce` starts belongs to the class and not to one test. A cast
that it has no method for is in the log, and fails no test.

A test that does it on purpose names the selector first:

<!-- btskip: illustrative BUnit test class: it uses classes the page does not define -->
```beamtalk
testAnOldWorkerIgnoresNews =>
  self allowUnknownCast: #news:
  self.worker perform: #news: withArguments: #(1)!
  self assert: self.worker count equals: 0
```

`allowUnknownCast:` doesn't check that the cast was sent. Only `beamtalk test` fails
such a test. In the REPL, and over MCP, the error is in the log.

#### Waiting for a Condition — waitUntil:

`self waitUntil: [condition]` runs the block every few milliseconds until it answers `true`, for up to 20 seconds; `self waitUntil: [condition] timeout: limit` takes the limit in milliseconds or as a `Duration`. When the limit is reached the test fails, saying how long it waited. An error raised by the block fails the test at once, as itself. Where there is a reply or an exit to wait for, wait for that instead: call the actor, or monitor it.

```beamtalk
TestCase subclass: WaitingTest

  testTimerFires =>
    fired := AtomicCounter new: #waitingTestFired
    Timer after: 10 do: [fired increment]
    self waitUntil: [fired value =:= 1]
    fired delete
```

#### Property Tests — Generated Cases

A property test states a law and lets the runner look for a value that breaks it ([ADR 0163](ADR/0163-property-based-testing-in-bunit.md)). `self forAll: anArbitrary check: [:value | ...]` runs the block on generated values, 100 by default, and fails with the smallest value it can find. An `Arbitrary` is built with the class-side constructors of `Arbitrary` and can be tried in the REPL with `sample:seed:` (the same seed always gives the same values):

```beamtalk
(Arbitrary integerFrom: 1 to: 6) sample: 5 seed: 42
// => #(5, 2, 3, 5, 4)
((Arbitrary listOf: Arbitrary byte maxSize: 3) sample: 2 seed: 1) allSatisfy: [:l | l class =:= List]
// => true
((Arbitrary integerFrom: 1 to: 3) map: [:n | n * 10]) sample: 4 seed: 7
// => _
```

`map:`, `bind:` and `filter:` reshape an `Arbitrary`. `Arbitrary oneOf:`, `elements:`, `frequency:`, `listOf:`, `tuple:`, `dictionaryOf:to:` and `recursive:base:` build structure from other Arbitraries; `Arbitrary constant:` is a fixed value. Every `Arbitrary`'s simplest value is its all-zero choice (`0`, `false`, `""`, the empty list, the first element), which is what a failure shrinks toward, so put the simplest alternative first.

```beamtalk
TestCase subclass: ListLawsTest

  class propertyCases -> Dictionary => #{#testConcatLength => 200}

  testReverseTwice =>
    self forAll: (Arbitrary listOf: Arbitrary integer) check: [:xs | xs reversed reversed =:= xs]

  testConcatLength =>
    self forAll: (Arbitrary listOf: Arbitrary integer) and: (Arbitrary listOf: Arbitrary integer) check: [:a :b |
      self assert: (a ++ b) size equals: a size + b size]

  testEvenSquaresAreEven =>
    self forAll: Arbitrary integer check: [:n |
      self assume: n isEven.
      (n * n) isEven]
```

A case **fails** when the block raises (a failed `assert:`, `does_not_understand`, any error) or answers `false`; any other answer passes, so a block can end on an assertion or on a plain Boolean. `self assume: cond` discards the case instead of failing it; discards from `assume:` and `filter:` are counted together, and a property that discards more than 10 cases per accepted case fails with a message naming which one. `forAll:and:check:` takes two Arbitraries; use `Arbitrary tuple:` for more. `class propertyCases` sets the case count per selector, and `class propertyCaseLimits` (default 1,000 ms) the deadline for one case, so a case that hangs fails at that case with a replay token.

**`setUp` runs once per property test, not once per case.** A case that changes shared state (an actor made in `setUp`, a registered name, a table, a file) must reset it at its start, inside the block, or build what it needs there. Each case runs in its own worker process, which is killed when the case ends, so linked processes and ports are cleaned up. `spawn` and `spawnAs:` don't link the actor they start, so a kill does not reach it. An unnamed one is left running. A named one (`spawnAs:`, `registerAs:`, a `Supervisor`) that the case started is stopped after the case, so that the next case can take the name. `forAll:check:ensure:` takes a third block that runs after every case (and every shrink), in the test process, with the generated value, for the rest of what a kill does not reach: an unnamed actor, a file, or a name the case gave to a process it did not start. It runs before the named actors are stopped.

"Started by the case" means started by the case's process, or by one that it started, `Parallel` and `fork` included. A class method the case calls, or an announcement handler it triggers, runs on the case's behalf, so what it starts before the case ends counts too. A case that starts something asynchronously must wait for it: what a handler starts after the case has ended is not stopped. An actor that another longer-lived actor or server (one made in `setUp`, or already running) starts for the case stays, as does one started on another node. A lazily started singleton that the case is the first to use is stopped too, so keep no reference to it outside the case.

```beamtalk
TestCase subclass: NamedActorPropertyTest

  testEachCaseCanTakeTheName =>
    self forAll: Arbitrary integer check: [:n |
      (Counter spawnAs: #prop_counter) isOk
    ]

(NamedActorPropertyTest run: #testEachCaseCanTakeTheName)
// => _
```

```beamtalk
TestCase subclass: FileRoundTripTest

  testWriteThenRead =>
    path := File tempDirectory ++ "/bunit-prop-doc.txt"
    self forAll: Arbitrary string
      check: [:text |
        (File writeAll: path contents: text) unwrap
        self assert: (File readAll: path) unwrap equals: text]
      ensure: [:text | File delete: path]
```

**Reading a failure.** The base seed is 0, so the same cases run every time, and a failure prints the case, the shrunk value and a replay token (here the buggy law `xs reversed =:= xs`):

```text
FAIL ListLawsTest testReverseOnce: property falsified at case 1 of 100 (base seed 0); shrunk in 15 steps to:
    #(0, 1)
  failure: the block answered false
  replay: beamtalk test --property-replay "ListLawsTest>>testReverseOnce#1=p1.AQAAAQABAAA"
```

`beamtalk test --property-replay TOKEN` (or `ListLawsTest run: #testReverseOnce replay: TOKEN` in the REPL) runs exactly that case. `beamtalk test --property-seed random --property-cases 10000` explores further; see [Parallel Test Runner](beamtalk-tooling.md#parallel-test-runner) for all the options. Before the fix merges, write the shrunk value as an example test (a literal, not the token). Generators for a library's own types live in that library's `test/` folder. See [Testing Strategy](development/testing-strategy.md#4c-bunit-property-tests-adr-0163) for seeds in CI and how properties relate to the other test tools.

#### Stateful Properties — A Command List

To test something that keeps state (an actor, a codec table, a value threaded through calls), generate a *program*: a list of commands as plain data. The check folds the program through the system and through a model, and compares each reply with the model's. There is no state-machine class ([ADR 0163](ADR/0163-property-based-testing-in-bunit.md) decision 4); four plain methods do the job:

- **`next: model after: command`** is the model's step. It answers the new model and the reply the command should get. Both the generator and the check call it, so the model is written once.
- **`commandIn: model`** answers the `Arbitrary` of the commands allowed in that state. This is where a precondition goes: here, `#dequeue` only when the model is not empty.
- **`commands: n in: model`** draws one command, steps the model and recurses with `bind:`. Every command is drawn in the state the earlier ones leave. Shrinking replays this generator, so a shrunk program is always valid. If every command is allowed in every state, `Arbitrary listOf: aCommand` is enough.
- **The check** folds the program and asserts `{i, command, reply}` against `{i, command, expected}`, so a failure names its step.

```beamtalk
TestCase subclass: QueueModelTest

  /// The model's step: the new model and the reply the command should get.
  next: model after: command =>
    {kind, arg} := command
    kind =:= #enqueue
      ifTrue: [{model add: arg, nil}]
      ifFalse: [{model rest, model first}]

  /// The commands allowed in `model`: `#dequeue` only when it is not empty.
  commandIn: model =>
    enqueue := (Arbitrary integerFrom: 0 to: 9) map: [:x | {#enqueue, x}]
    model isEmpty
      ifTrue: [enqueue]
      ifFalse: [Arbitrary oneOf: {enqueue, Arbitrary constant: {#dequeue, nil}}]

  /// `n` commands, each drawn in the model state the earlier ones leave.
  commands: n in: model =>
    n =:= 0
      ifTrue: [Arbitrary constant: #()]
      ifFalse: [
        (self commandIn: model) bind: [:command |
          (self commands: n - 1 in: ((self next: model after: command) at: 1))
            map: [:more | more addFirst: command]]]

  /// The system's step: the reply and the new queue.
  run: command on: q =>
    {kind, arg} := command
    kind =:= #enqueue ifTrue: [^{nil, q enqueue: arg}]
    q dequeue

  program => (Arbitrary integerFrom: 0 to: 20) bind: [:n | self commands: n in: #()]

  testQueueMatchesModel =>
    self forAll: self program check: [:commands |
      q := Queue new
      model := #()
      1 to: commands size do: [:i |
        command := commands at: i
        {model, expected} := self next: model after: command
        {got, q} := self run: command on: q
        self assert: {i, command, got} equals: {i, command, expected}]
      self assert: q asList equals: model]
```

A failure prints the shrunk program. If the queue and the model disagreed on which end a dequeue takes, this test would fail with:

```text
FAIL QueueModelTest testQueueMatchesModel: property falsified at case 2 of 100 (base seed 0); shrunk in 17 steps to:
    #({#enqueue, 0}, {#enqueue, 1}, {#dequeue, nil})
  failure: Expected {3, {#dequeue, nil}, 1}, got {3, {#dequeue, nil}, 0}
  replay: beamtalk test --property-replay "QueueModelTest>>testQueueMatchesModel#1=p1.AwAAAQE"
```

The generator can be sampled like any other:

```beamtalk
((QueueModelTest new commands: 3 in: #()) sample: 1 seed: 5) first size
// => 3
```

If the system is an actor, spawn it inside the check block and stop it in an `ensure:` around the steps: `spawn` starts an unlinked actor, which the case's worker does not take down with it. `forAll:check:ensure:` cannot stop it, because its block gets the generated program, not the actor.

```text
stack := BoundedStack spawn
[...the steps...] ensure: [stack stop]
```

#### Shared Tests — Abstract Test Cases

To run one list of tests against several subjects, write the tests once on an `abstract` `TestCase` subclass with a hook the subclasses answer, and give each subject a concrete subclass. A test class runs its own `test*` methods and those it inherits from every superclass below `TestCase` (as well as an inherited `setUp`/`tearDown`/`setUpOnce`/`tearDownOnce`); an `abstract` test class is never run itself.

```beamtalk
// stdlib/test/fixtures/stack_contract_test.bt
abstract TestCase subclass: StackContractTest
  subject => self subclassResponsibility

  testPushPop =>
    s := self subject new
    s push: 1
    self assert: s pop equals: 1

// stdlib/test/list_stack_test.bt
StackContractTest subclass: ListStackTest
  subject => ListStack
```

A shared base class can sit in any file: another file under `test/` (subdirectories included), `test/fixtures/`, `src/`, or a dependency package. `beamtalk test` runs every subclass however many classes lie between it and `TestCase`, also when you ask for one file (`beamtalk test test/list_stack_test.bt` compiles the base it needs).

Which classes run:

- An inherited `test*` method runs once in **each** concrete class that inherits it. A base with its own `test*` methods therefore runs them itself too, unless it is marked `abstract`.
- A class with no `test*` method, own or inherited, is not run, so a base that only holds `setUp` and helpers does not show up as an empty case.
- Give a base class a name no other test file in the package declares.

#### Parallel Test Execution

By default, `beamtalk test` runs test classes concurrently (`--jobs 0` = auto, uses BEAM scheduler count). Each class runs in its own process.

Test classes that touch global state (persistent_term, registered process names, global ETS tables) must opt out by overriding `serial`:

```beamtalk
TestCase subclass: TracingTest

  class serial -> Boolean => true

  setUp => Tracing clear. Tracing disable
  testEnable => self assert: Tracing enable equals: nil
```

Serial classes run alone after all concurrent classes complete.

Use `--jobs 1` for fully sequential execution, or `--jobs N` to limit concurrency.

From the REPL, use `TestRunner runAll: maxJobs` to control concurrency programmatically:

```beamtalk
TestRunner runAll: 4        // run up to 4 classes concurrently
TestRunner runAll            // sequential (default from REPL)
```

---

See [Tooling](beamtalk-tooling.md) for CLI tools, REPL, VS Code extension, and testing framework.
