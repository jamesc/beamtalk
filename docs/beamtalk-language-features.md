# Beamtalk Language Features

Language features for Beamtalk. See [beamtalk-principles.md](beamtalk-principles.md) for design philosophy and [beamtalk-syntax-rationale.md](beamtalk-syntax-rationale.md) for syntax design decisions.

**Status:** v0.11.2 — implemented features are stable, including generics, protocols, union types, control flow narrowing, the `typed` class modifier, FFI type inference, package management with qualified `pkg@Class` names, native Erlang sources in packages, named actor registration, and Result-shaped supervisor lifecycles. See [ADR 0068](ADR/0068-parametric-types-and-protocols.md) for the type system design.

**Syntax note:** Beamtalk uses a modernised Smalltalk syntax: `//` comments (not `"..."`), standard math precedence (not left-to-right), and optional statement terminators (newlines work).

The guide is one page per subject. Every heading it had as a single file is listed under
[Where each section is](#where-each-section-is), so an older link to a section of this file still leads there.

<a id="table-of-contents"></a>

## Pages

| Page | What is in it |
|---|---|
| **[Start Here: a Program, an Actor and Its Tests](guide-start.md)** | What most tasks need first: `main:`, reading a file, what an error does to an actor, a test |
| [You Would Write This, Beamtalk Has That](guide-has-that.md) | What is often written by hand, and what exists for it |
| [Classes and Values](guide-classes-and-values.md) | The kinds of class, fields, class-side methods, extensions and doc comments |
| [Messages and Operators](guide-messages.md) | Sending messages, cascades, pipelines, precedence and operators |
| [Blocks and Control Flow](guide-blocks-and-control-flow.md) | Closures, conditionals, loops, and variables changed inside a block |
| [Text and Numbers](guide-text-and-numbers.md) | Strings, characters, UTF-8, binaries and number literals |
| [Collections and JSON](guide-collections.md) | Lists, tuples, intervals, bags, queues, streams, shared tables and JSON |
| [Patterns and Destructuring](guide-pattern-matching.md) | `match:`, destructuring, optional keys and values by path |
| [Types](guide-types.md) | Annotations, typed classes, `late` slots and what the checker reports |
| [Generics, Protocols and Traits](guide-generics-protocols-traits.md) | Type parameters, structural protocols, shared behaviour |
| [Unions, Aliases and Shapes](guide-unions-and-shapes.md) | Union types, narrowing, named aliases and shape types |
| [Actors](guide-actors.md) | Definition, messages, timeouts, names and what an actor may send |
| [Servers, Timers and Later Answers](guide-servers-and-timers.md) | `Server`, `handleInfo:`, timers, monitors and deferred replies |
| [Supervision](guide-supervision.md) | Supervisors, restart policy, child specs and the live tree |
| [Calling Erlang](guide-erlang.md) | The FFI, its type stubs and collection element types |
| [Changing Running Code](guide-live-code.md) | Loading, live patching, saving edits, re-checking and shape versions |
| [Workspace and Reflection](guide-workspace-and-reflection.md) | `Beamtalk`, `Workspace`, `Program`, code queries and sessions |
| [Watching a Running System](guide-observability.md) | Tracing, telemetry events and announcements |
| [Several Nodes](guide-distribution.md) | `Node`, remote actors, cluster names and the security model |
| [Names and Visibility](guide-names-and-visibility.md) | How classes load, namespaces, protected names and `internal` |
| [Tests and Warnings](guide-tests-and-warnings.md) | `TestCase`, `@expect` and compiler pragmas |

## Not Yet Supported

Forms the documentation or an ADR describes that the compiler does not accept or honour
yet, in one place. The Today column says whether each one is rejected with a diagnostic or
quietly ignored.

| Form | Today | Reference |
|------|-------|-----------|
| Trait `aliasing:` clause (`uses: T aliasing: #{#new => #old}`) | Reserved. The parser consumes it for recovery and rejects it. | [ADR 0127](ADR/0127-traits-for-behavioural-reuse.md) |
| Recursive aliases with parameters (`type Tree(T) = T \| List(Tree(T))`) | Checked (guarded, regular) but rejected with a diagnostic. A recursive alias without parameters is supported (ADR 0164). | [Named Type Aliases](guide-unions-and-shapes.md#named-type-aliases-type-declarations-adr-0108) |
| Rest patterns in `match:` arms (`#[a, ...rest] -> ...`) | Supported in destructuring assignment only; in a `match:` arm the compiler reports "not yet supported". | [Rest Patterns in Destructuring](guide-pattern-matching.md#rest-patterns-in-destructuring-bt-1251) |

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
| **JsonMapping**, **JsonMappable** | Declarative JSON field mapping (BT-2819) — see [§ JsonMapping](guide-collections.md#jsonmapping--declarative-json-field-mapping) |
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

## Where each section is

- <a id="string-encoding-and-utf-8"></a>[String Encoding and UTF-8](guide-text-and-numbers.md#string-encoding-and-utf-8)
  - <a id="string-types"></a>[String Types](guide-text-and-numbers.md#string-types)
  - <a id="character-encoding"></a>[Character Encoding](guide-text-and-numbers.md#character-encoding)
  - <a id="character-methods"></a>[Character Methods](guide-text-and-numbers.md#character-methods)
  - <a id="string-operations-grapheme-aware"></a>[String Operations (Grapheme-Aware)](guide-text-and-numbers.md#string-operations-grapheme-aware)
  - <a id="inherited-byte-level-methods"></a>[Inherited Byte-Level Methods](guide-text-and-numbers.md#inherited-byte-level-methods)
  - <a id="beam-mapping"></a>[BEAM Mapping](guide-text-and-numbers.md#beam-mapping)
  - <a id="why-utf-8-by-default"></a>[Why UTF-8 by Default?](guide-text-and-numbers.md#why-utf-8-by-default)
  - <a id="legacy-charlist-support"></a>[Legacy Charlist Support](guide-text-and-numbers.md#legacy-charlist-support)
- <a id="core-syntax"></a>[Core Syntax](guide-classes-and-values.md#core-syntax)
  - <a id="actor-definition"></a>[Actor Definition](guide-actors.md#actor-definition)
  - <a id="a-spawned-actor-has-no-supervisor"></a>[A Spawned Actor Has No Supervisor](guide-actors.md#a-spawned-actor-has-no-supervisor)
  - <a id="when-the-other-actor-is-gone-concurrencyerror"></a>[When the Other Actor Is Gone (`ConcurrencyError`)](guide-actors.md#when-the-other-actor-is-gone-concurrencyerror)
  - <a id="actor-lifecycle-hooks"></a>[Actor Lifecycle Hooks](guide-actors.md#actor-lifecycle-hooks)
  - <a id="secret-state-and-selectors-bt-4567"></a>[Secret State and Selectors (BT-4567)](guide-actors.md#secret-state-and-selectors-bt-4567)
  - <a id="hibernating-idle-actors-bt-6858"></a>[Hibernating Idle Actors (BT-6858)](guide-actors.md#hibernating-idle-actors-bt-6858)
  - <a id="secret-fields-of-a-value-bt-6812"></a>[Secret Fields of a Value (BT-6812)](guide-classes-and-values.md#secret-fields-of-a-value-bt-6812)
  - <a id="three-class-kinds-adr-0067"></a>[Three Class Kinds (ADR 0067)](guide-classes-and-values.md#three-class-kinds-adr-0067)
  - <a id="objects-three-roles"></a>[Object's Three Roles](guide-classes-and-values.md#objects-three-roles)
  - <a id="sendability-tiers-adr-0103"></a>[Sendability Tiers (ADR 0103)](guide-actors.md#sendability-tiers-adr-0103)
    - <a id="declaring-handle-scope"></a>[Declaring handle scope](guide-actors.md#declaring-handle-scope)
  - <a id="wrong-keyword-errors"></a>[Wrong Keyword Errors](guide-classes-and-values.md#wrong-keyword-errors)
  - <a id="class-modifiers"></a>[Class Modifiers](guide-classes-and-values.md#class-modifiers)
  - <a id="self-sends-and-overrides-bt-3666"></a>[Self-Sends and Overrides (BT-3666)](guide-classes-and-values.md#self-sends-and-overrides-bt-3666)
  - <a id="value-subclass-in-depth"></a>[Value subclass: in Depth](guide-classes-and-values.md#value-subclass-in-depth)
    - <a id="construction-forms"></a>[Construction forms](guide-classes-and-values.md#construction-forms)
    - <a id="with-functional-setters"></a>[with*: functional setters](guide-classes-and-values.md#with-functional-setters)
    - <a id="immutability-enforcement"></a>[Immutability enforcement](guide-classes-and-values.md#immutability-enforcement)
    - <a id="no---nil-methods"></a>[No `-> Nil` methods](guide-classes-and-values.md#no---nil-methods)
    - <a id="value-equality"></a>[Value equality](guide-classes-and-values.md#value-equality)
    - <a id="value-objects-in-collections"></a>[Value objects in collections](guide-classes-and-values.md#value-objects-in-collections)
    - <a id="reflection"></a>[Reflection](guide-classes-and-values.md#reflection)
  - <a id="message-sends"></a>[Message Sends](guide-messages.md#message-sends)
  - <a id="cascades"></a>[Cascades](guide-messages.md#cascades)
  - <a id="showing-an-actor-on-the-transcript"></a>[Showing an actor on the Transcript](guide-actors.md#showing-an-actor-on-the-transcript)
  - <a id="pipelines--adr-0145"></a>[Pipelines (`|>`) (ADR 0145)](guide-messages.md#pipelines--adr-0145)
    - <a id="stages"></a>[Stages](guide-messages.md#stages)
    - <a id="where--is-allowed"></a>[Where `|>` is allowed](guide-messages.md#where--is-allowed)
    - <a id="errors"></a>[Errors](guide-messages.md#errors)
    - <a id="layout-and-the-repl"></a>[Layout and the REPL](guide-messages.md#layout-and-the-repl)
    - <a id="for-elixir-and-gleam-users"></a>[For Elixir and Gleam users](guide-messages.md#for-elixir-and-gleam-users)
    - <a id="then--the-value-as-an-argument"></a>[`then:` — the value as an argument](guide-messages.md#then--the-value-as-an-argument)
  - <a id="message-precedence-high-to-low"></a>[Message Precedence (high to low)](guide-messages.md#message-precedence-high-to-low)
  - <a id="splitting-a-message-send-across-lines"></a>[Splitting a Message Send Across Lines](guide-messages.md#splitting-a-message-send-across-lines)
  - <a id="binary-operators"></a>[Binary Operators](guide-messages.md#binary-operators)
    - <a id="exponentiation-highest-precedence"></a>[Exponentiation (highest precedence)](guide-messages.md#exponentiation-highest-precedence)
    - <a id="multiplicative"></a>[Multiplicative](guide-messages.md#multiplicative)
    - <a id="additive"></a>[Additive](guide-messages.md#additive)
      - <a id="the-type-of-a-number-operation"></a>[The type of a number operation](guide-messages.md#the-type-of-a-number-operation)
      - <a id="number-on-the-left-coercion-plusfromnumber-etc"></a>[Number-on-the-left coercion (`plusFromNumber:` etc.)](guide-messages.md#number-on-the-left-coercion-plusfromnumber-etc)
      - <a id="overloading-"></a>[Overloading `++`](guide-messages.md#overloading-)
      - <a id="defining-a-selector-the-compiler-compiles-in-place"></a>[Defining a selector the compiler compiles in place](guide-messages.md#defining-a-selector-the-compiler-compiles-in-place)
    - <a id="comparison"></a>[Comparison](guide-messages.md#comparison)
      - <a id="arithmetic-and-comparison-on-fields-annotate-numeric-state"></a>[Arithmetic and comparison on fields: annotate numeric state](guide-messages.md#arithmetic-and-comparison-on-fields-annotate-numeric-state)
    - <a id="equality-lowest-of-the-arithmeticcomparison-operators--and---bind-looser-still"></a>[Equality (lowest of the arithmetic/comparison operators; `>>` and `->` bind looser still)](guide-messages.md#equality-lowest-of-the-arithmeticcomparison-operators--and---bind-looser-still)
      - <a id="equality-operators-cannot-be-overridden"></a>[Equality operators cannot be overridden](guide-messages.md#equality-operators-cannot-be-overridden)
      - <a id="hash-cannot-be-defined"></a>[`hash` cannot be defined](guide-messages.md#hash-cannot-be-defined)
      - <a id="what-honours-equals"></a>[What honours `equals:`](guide-messages.md#what-honours-equals)
    - <a id="short-circuit-boolean-operators-andor"></a>[Short-circuit boolean operators (`and:`/`or:`)](guide-messages.md#short-circuit-boolean-operators-andor)
  - <a id="field-access-and-assignment"></a>[Field Access and Assignment](guide-classes-and-values.md#field-access-and-assignment)
  - <a id="blocks-closures"></a>[Blocks (Closures)](guide-blocks-and-control-flow.md#blocks-closures)
  - <a id="abstract-and-stub-methods"></a>[Abstract and Stub Methods](guide-classes-and-values.md#abstract-and-stub-methods)
  - <a id="class-side-methods-adr-0048"></a>[Class-Side Methods (ADR 0048)](guide-classes-and-values.md#class-side-methods-adr-0048)
    - <a id="a-class-has-no-state-adr-0153"></a>[A class has no state (ADR 0153)](guide-classes-and-values.md#a-class-has-no-state-adr-0153)
  - <a id="programmatic-class-creation-classbuilder-adr-0038--adr-0084"></a>[Programmatic Class Creation (ClassBuilder) (ADR 0038 / ADR 0084)](guide-classes-and-values.md#programmatic-class-creation-classbuilder-adr-0038--adr-0084)
  - <a id="doc-comments-"></a>[Doc Comments (`///`)](guide-classes-and-values.md#doc-comments-)
    - <a id="documenting-parameters--arguments---options"></a>[Documenting Parameters (`## Arguments` / `## Options`)](guide-classes-and-values.md#documenting-parameters--arguments---options)
  - <a id="method-category-dividers---name-"></a>[Method Category Dividers (`// === Name ===`)](guide-classes-and-values.md#method-category-dividers---name-)
  - <a id="erlang-ffi"></a>[Erlang FFI](guide-erlang.md#erlang-ffi)
  - <a id="type-specs-for-native-modules"></a>[Type Specs for Native Modules](guide-erlang.md#type-specs-for-native-modules)
  - <a id="ffi-collection-element-types"></a>[FFI Collection Element Types](guide-erlang.md#ffi-collection-element-types)
  - <a id="number-literals"></a>[Number Literals](guide-text-and-numbers.md#number-literals)
  - <a id="list-cons-literal"></a>[List Cons Literal](guide-collections.md#list-cons-literal)
  - <a id="tuple-literals-adr-0136"></a>[Tuple Literals (ADR 0136)](guide-collections.md#tuple-literals-adr-0136)
  - <a id="ffi-type-stub-files-adr-0075-phase-2"></a>[FFI Type Stub Files (ADR 0075 Phase 2)](guide-erlang.md#ffi-type-stub-files-adr-0075-phase-2)
  - <a id="loading-code-into-the-workspace"></a>[Loading Code into the Workspace](guide-live-code.md#loading-code-into-the-workspace)
- <a id="gradual-typing-adr-0025"></a>[Gradual Typing (ADR 0025)](guide-types.md#gradual-typing-adr-0025)
  - <a id="typed-class-syntax"></a>[Typed Class Syntax](guide-types.md#typed-class-syntax)
  - <a id="late-slots-adr-0124"></a>[`late` Slots (ADR 0124)](guide-types.md#late-slots-adr-0124)
  - <a id="definite-assignment-adr-0124"></a>[Definite Assignment (ADR 0124)](guide-types.md#definite-assignment-adr-0124)
  - <a id="annotation-forms"></a>[Annotation Forms](guide-types.md#annotation-forms)
  - <a id="current-semantics"></a>[Current Semantics](guide-types.md#current-semantics)
  - <a id="names-a-variable-cannot-have"></a>[Names a Variable Cannot Have](guide-types.md#names-a-variable-cannot-have)
  - <a id="local-variable-type-annotations"></a>[Local Variable Type Annotations](guide-types.md#local-variable-type-annotations)
  - <a id="dynamic-type-visibility-adr-0077"></a>[Dynamic Type Visibility (ADR 0077)](guide-types.md#dynamic-type-visibility-adr-0077)
    - <a id="dynamic-with-reasons"></a>[Dynamic with Reasons](guide-types.md#dynamic-with-reasons)
    - <a id="lsp-hover"></a>[LSP Hover](guide-types.md#lsp-hover)
  - <a id="unknown-type-names"></a>[Unknown Type Names](guide-types.md#unknown-type-names)
  - <a id="typed-class-diagnostics"></a>[Typed Class Diagnostics](guide-types.md#typed-class-diagnostics)
    - <a id="missing-state-field-annotations"></a>[Missing State Field Annotations](guide-types.md#missing-state-field-annotations)
    - <a id="dynamic-inference-warnings"></a>[Dynamic Inference Warnings](guide-types.md#dynamic-inference-warnings)
  - <a id="suppressing-type-warnings-with-expect-type"></a>[Suppressing Type Warnings with `@expect type`](guide-types.md#suppressing-type-warnings-with-expect-type)
- <a id="parametric-types--generics-adr-0068"></a>[Parametric Types — Generics (ADR 0068)](guide-generics-protocols-traits.md#parametric-types--generics-adr-0068)
  - <a id="declaring-a-generic-class"></a>[Declaring a Generic Class](guide-generics-protocols-traits.md#declaring-a-generic-class)
  - <a id="using-generic-types"></a>[Using Generic Types](guide-generics-protocols-traits.md#using-generic-types)
  - <a id="type-inference-through-generics"></a>[Type Inference Through Generics](guide-generics-protocols-traits.md#type-inference-through-generics)
  - <a id="constructor-type-inference"></a>[Constructor Type Inference](guide-generics-protocols-traits.md#constructor-type-inference)
  - <a id="generic-inheritance"></a>[Generic Inheritance](guide-generics-protocols-traits.md#generic-inheritance)
  - <a id="block-type-parameters"></a>[Block Type Parameters](guide-generics-protocols-traits.md#block-type-parameters)
  - <a id="design-constraints"></a>[Design Constraints](guide-generics-protocols-traits.md#design-constraints)
  - <a id="dialyzer-spec-generation"></a>[Dialyzer Spec Generation](guide-generics-protocols-traits.md#dialyzer-spec-generation)
  - <a id="repl-type-display"></a>[REPL Type Display](guide-generics-protocols-traits.md#repl-type-display)
- <a id="structural-protocols-adr-0068"></a>[Structural Protocols (ADR 0068)](guide-generics-protocols-traits.md#structural-protocols-adr-0068)
  - <a id="defining-a-protocol"></a>[Defining a Protocol](guide-generics-protocols-traits.md#defining-a-protocol)
  - <a id="using-protocols-as-types"></a>[Using Protocols as Types](guide-generics-protocols-traits.md#using-protocols-as-types)
  - <a id="automatic-conformance"></a>[Automatic Conformance](guide-generics-protocols-traits.md#automatic-conformance)
  - <a id="protocol-composition"></a>[Protocol Composition](guide-generics-protocols-traits.md#protocol-composition)
  - <a id="class-method-requirements-bt-1611"></a>[Class Method Requirements (BT-1611)](guide-generics-protocols-traits.md#class-method-requirements-bt-1611)
  - <a id="type-parameters-take-no-bound"></a>[Type Parameters Take No Bound](guide-generics-protocols-traits.md#type-parameters-take-no-bound)
  - <a id="runtime-protocol-queries"></a>[Runtime Protocol Queries](guide-generics-protocols-traits.md#runtime-protocol-queries)
  - <a id="diagnostic-philosophy"></a>[Diagnostic Philosophy](guide-generics-protocols-traits.md#diagnostic-philosophy)
- <a id="traits-adr-0127"></a>[Traits (ADR 0127)](guide-generics-protocols-traits.md#traits-adr-0127)
  - <a id="composing-more-than-one-trait-and-excludingoverriding"></a>[Composing more than one trait, and `excluding:`/`overriding:`](guide-generics-protocols-traits.md#composing-more-than-one-trait-and-excludingoverriding)
  - <a id="precedence"></a>[Precedence](guide-generics-protocols-traits.md#precedence)
  - <a id="requirements"></a>[Requirements](guide-generics-protocols-traits.md#requirements)
  - <a id="which-mechanism-to-use"></a>[Which mechanism to use](guide-generics-protocols-traits.md#which-mechanism-to-use)
  - <a id="traits-across-the-class-kinds"></a>[Traits across the class kinds](guide-generics-protocols-traits.md#traits-across-the-class-kinds)
  - <a id="reflection-1"></a>[Reflection](guide-generics-protocols-traits.md#reflection)
  - <a id="two-protocol-string-model-debug--display"></a>[Two-Protocol String Model (Debug / Display)](guide-generics-protocols-traits.md#two-protocol-string-model-debug--display)
    - <a id="default-printstring-forms-by-class-kind"></a>[Default `printString` forms by class kind](guide-generics-protocols-traits.md#default-printstring-forms-by-class-kind)
  - <a id="printable-protocol-and-display-methods"></a>[Printable Protocol and Display Methods](guide-generics-protocols-traits.md#printable-protocol-and-display-methods)
  - <a id="navigable-inspector-adr-0095"></a>[Navigable Inspector (ADR 0095)](guide-generics-protocols-traits.md#navigable-inspector-adr-0095)
- <a id="union-types-and-narrowing-adr-0068"></a>[Union Types and Narrowing (ADR 0068)](guide-unions-and-shapes.md#union-types-and-narrowing-adr-0068)
  - <a id="union-types"></a>[Union Types](guide-unions-and-shapes.md#union-types)
  - <a id="difference-and-intersection-types---"></a>[Difference and Intersection Types (`\` / `&`)](guide-unions-and-shapes.md#difference-and-intersection-types---)
    - <a id="when-to-write--or-"></a>[When to write `&` or `\`](guide-unions-and-shapes.md#when-to-write--or-)
  - <a id="named-type-aliases-type-declarations-adr-0108"></a>[Named Type Aliases (`type` Declarations) (ADR 0108)](guide-unions-and-shapes.md#named-type-aliases-type-declarations-adr-0108)
  - <a id="shape-types-adr-0147"></a>[Shape Types (ADR 0147)](guide-unions-and-shapes.md#shape-types-adr-0147)
  - <a id="control-flow-narrowing"></a>[Control Flow Narrowing](guide-unions-and-shapes.md#control-flow-narrowing)
  - <a id="conditional-return-type-inference"></a>[Conditional Return Type Inference](guide-unions-and-shapes.md#conditional-return-type-inference)
  - <a id="union--narrowing-compose"></a>[Union + Narrowing Compose](guide-unions-and-shapes.md#union--narrowing-compose)
- <a id="control-flow-and-mutations"></a>[Control Flow and Mutations](guide-blocks-and-control-flow.md#control-flow-and-mutations)
  - <a id="how-it-works"></a>[How It Works](guide-blocks-and-control-flow.md#how-it-works)
  - <a id="control-flow-constructs"></a>[Control Flow Constructs](guide-blocks-and-control-flow.md#control-flow-constructs)
  - <a id="local-variable-mutations"></a>[Local Variable Mutations](guide-blocks-and-control-flow.md#local-variable-mutations)
  - <a id="field-mutations"></a>[Field Mutations](guide-blocks-and-control-flow.md#field-mutations)
  - <a id="mixed-mutations"></a>[Mixed Mutations](guide-blocks-and-control-flow.md#mixed-mutations)
  - <a id="what-works-and-what-doesnt"></a>[What Works and What Doesn't](guide-blocks-and-control-flow.md#what-works-and-what-doesnt)
  - <a id="actor-blocks-see-live-state"></a>[Actor Blocks See Live State](guide-blocks-and-control-flow.md#actor-blocks-see-live-state)
  - <a id="why-this-design"></a>[Why This Design?](guide-blocks-and-control-flow.md#why-this-design)
  - <a id="error-messages"></a>[Error Messages](guide-blocks-and-control-flow.md#error-messages)
- <a id="actor-message-passing"></a>[Actor Message Passing](guide-actors.md#actor-message-passing)
  - <a id="default-sync-with-direct-return"></a>[Default: Sync with Direct Return](guide-actors.md#default-sync-with-direct-return)
  - <a id="repl-and-compiled-code"></a>[REPL and Compiled Code](guide-actors.md#repl-and-compiled-code)
  - <a id="explicit-async-cast-"></a>[Explicit Async Cast (`!`)](guide-actors.md#explicit-async-cast-)
  - <a id="deadlock-prevention"></a>[Deadlock Prevention](guide-actors.md#deadlock-prevention)
  - <a id="custom-timeouts"></a>[Custom Timeouts](guide-actors.md#custom-timeouts)
  - <a id="static-typing-of-actor-protocols-adr-0104"></a>[Static Typing of Actor Protocols (ADR 0104)](guide-actors.md#static-typing-of-actor-protocols-adr-0104)
  - <a id="beam-mapping-1"></a>[BEAM Mapping](guide-actors.md#beam-mapping)
  - <a id="caller-process-class-method-dispatch"></a>[Caller-Process Class Method Dispatch](guide-actors.md#caller-process-class-method-dispatch)
  - <a id="persistentterm-build-once-computed-constants-adr-0153"></a>[PersistentTerm: build-once computed constants (ADR 0153)](guide-actors.md#persistentterm-build-once-computed-constants-adr-0153)
  - <a id="passing-blocks-through-class-methods"></a>[Passing Blocks Through Class Methods](guide-actors.md#passing-blocks-through-class-methods)
  - <a id="actor-to-actor-coordination"></a>[Actor-to-Actor Coordination](guide-actors.md#actor-to-actor-coordination)
- <a id="server--otp-interop-adr-0065"></a>[Server — OTP Interop (ADR 0065)](guide-servers-and-timers.md#server--otp-interop-adr-0065)
  - <a id="defining-a-server"></a>[Defining a Server](guide-servers-and-timers.md#defining-a-server)
  - <a id="handleinfo-semantics"></a>[handleInfo: Semantics](guide-servers-and-timers.md#handleinfo-semantics)
  - <a id="onlinkedexitreason-semantics"></a>[onLinkedExit:reason: Semantics](guide-servers-and-timers.md#onlinkedexitreason-semantics)
  - <a id="migration-actor-to-server"></a>[Migration: Actor to Server](guide-servers-and-timers.md#migration-actor-to-server)
  - <a id="messages-to-itself-later"></a>[Messages to Itself, Later](guide-servers-and-timers.md#messages-to-itself-later)
  - <a id="when-another-actor-ends"></a>[When Another Actor Ends](guide-servers-and-timers.md#when-another-actor-ends)
  - <a id="when-the-answer-comes-later"></a>[When the Answer Comes Later](guide-servers-and-timers.md#when-the-answer-comes-later)
  - <a id="timer-lifecycle"></a>[Timer Lifecycle](guide-servers-and-timers.md#timer-lifecycle)
  - <a id="message-timers"></a>[Message Timers](guide-servers-and-timers.md#message-timers)
  - <a id="continuations-continuewith"></a>[Continuations (`continueWith:`)](guide-servers-and-timers.md#continuations-continuewith)
  - <a id="deferred-replies-deferreply"></a>[Deferred Replies (`deferReply`)](guide-servers-and-timers.md#deferred-replies-deferreply)
  - <a id="pending-calls-pendingcall"></a>[Pending Calls (`PendingCall`)](guide-servers-and-timers.md#pending-calls-pendingcall)
  - <a id="beam-mapping-2"></a>[BEAM Mapping](guide-servers-and-timers.md#beam-mapping)
- <a id="supervision-trees-adr-0059"></a>[Supervision Trees (ADR 0059)](guide-supervision.md#supervision-trees-adr-0059)
  - <a id="static-supervisor"></a>[Static Supervisor](guide-supervision.md#static-supervisor)
  - <a id="configuration-defaults"></a>[Configuration Defaults](guide-supervision.md#configuration-defaults)
  - <a id="instance-configuration-and-start-args-adr-0135"></a>[Instance configuration and start args (ADR 0135)](guide-supervision.md#instance-configuration-and-start-args-adr-0135)
  - <a id="instances-and-arguments-adr-0135"></a>[Instances and arguments (ADR 0135)](guide-supervision.md#instances-and-arguments-adr-0135)
  - <a id="actor-supervision-policy"></a>[Actor Supervision Policy](guide-supervision.md#actor-supervision-policy)
  - <a id="supervisionspec--per-child-overrides"></a>[SupervisionSpec — Per-Child Overrides](guide-supervision.md#supervisionspec--per-child-overrides)
  - <a id="dynamic-supervisor"></a>[Dynamic Supervisor](guide-supervision.md#dynamic-supervisor)
  - <a id="nested-supervisors"></a>[Nested Supervisors](guide-supervision.md#nested-supervisors)
  - <a id="lifecycle-api-returns-result-adr-0080"></a>[Lifecycle API returns Result (ADR 0080)](guide-supervision.md#lifecycle-api-returns-result-adr-0080)
  - <a id="idempotent-startup-convention"></a><a id="supervisor-idempotent-startup-convention-adr-0080"></a>[Idempotent-startup convention](guide-supervision.md#idempotent-startup-convention)
  - <a id="call-site-patterns"></a>[Call-site patterns](guide-supervision.md#call-site-patterns)
  - <a id="beam-mapping-3"></a>[BEAM Mapping](guide-supervision.md#beam-mapping)
  - <a id="actor-named-registration-adr-0079"></a>[Actor Named Registration (ADR 0079)](guide-supervision.md#actor-named-registration-adr-0079)
  - <a id="introspecting-the-live-supervision-tree-adr-0092"></a>[Introspecting the Live Supervision Tree (ADR 0092)](guide-supervision.md#introspecting-the-live-supervision-tree-adr-0092)
- <a id="named-actor-registration-adr-0079"></a>[Named Actor Registration (ADR 0079)](guide-actors.md#named-actor-registration-adr-0079)
  - <a id="api-surface"></a>[API Surface](guide-actors.md#api-surface)
  - <a id="errors-1"></a>[Errors](guide-actors.md#errors)
  - <a id="worked-example--migrating-from-supervisor-which"></a>[Worked Example — Migrating from `Supervisor which:`](guide-actors.md#worked-example--migrating-from-supervisor-which)
    - <a id="before-named-registration"></a>[Before named registration](guide-actors.md#before-named-registration)
    - <a id="after-named-registration"></a>[After named registration](guide-actors.md#after-named-registration)
  - <a id="proxy-semantics"></a>[Proxy Semantics](guide-actors.md#proxy-semantics)
  - <a id="reserved-names"></a>[Reserved Names](guide-actors.md#reserved-names)
  - <a id="scope"></a>[Scope](guide-actors.md#scope)
  - <a id="beam-mapping-4"></a>[BEAM Mapping](guide-actors.md#beam-mapping-1)
- <a id="pattern-matching"></a>[Pattern Matching](guide-pattern-matching.md#pattern-matching)
  - <a id="match-expression"></a>[Match Expression](guide-pattern-matching.md#match-expression)
  - <a id="destructuring-in-match-arms"></a>[Destructuring in Match Arms](guide-pattern-matching.md#destructuring-in-match-arms)
  - <a id="maps-inside-maps-adr-0173"></a>[Maps Inside Maps (ADR 0173)](guide-pattern-matching.md#maps-inside-maps-adr-0173)
  - <a id="optional-map-keys-adr-0155"></a>[Optional Map Keys (ADR 0155)](guide-pattern-matching.md#optional-map-keys-adr-0155)
  - <a id="one-value-by-its-path-bt-7323"></a>[One Value by Its Path (BT-7323)](guide-pattern-matching.md#one-value-by-its-path-bt-7323)
  - <a id="list-patterns-bt-5301"></a>[List Patterns (BT-5301)](guide-pattern-matching.md#list-patterns-bt-5301)
  - <a id="rest-patterns-in-destructuring-bt-1251"></a>[Rest Patterns in Destructuring (BT-1251)](guide-pattern-matching.md#rest-patterns-in-destructuring-bt-1251)
  - <a id="value-of-a-destructuring-assignment-bt-3889"></a>[Value of a Destructuring Assignment (BT-3889)](guide-pattern-matching.md#value-of-a-destructuring-assignment-bt-3889)
  - <a id="patterns-in-real-code"></a>[Patterns in Real Code](guide-pattern-matching.md#patterns-in-real-code)
- <a id="live-patching"></a>[Live Patching](guide-live-code.md#live-patching)
  - <a id="saving-live-edits-back-to-disk--compilesource-changelog-and-flush-adr-0082"></a>[Saving live edits back to disk — `compile:source:`, ChangeLog, and `flush` (ADR 0082)](guide-live-code.md#saving-live-edits-back-to-disk--compilesource-changelog-and-flush-adr-0082)
    - <a id="the-patcher-primitives"></a>[The patcher primitives](guide-live-code.md#the-patcher-primitives)
    - <a id="canonical-patch--changes--flush-round-trip"></a>[Canonical patch → changes → flush round trip](guide-live-code.md#canonical-patch--changes--flush-round-trip)
    - <a id="targeted-flush"></a>[Targeted flush](guide-live-code.md#targeted-flush)
    - <a id="external-edit-conflict--patch-edit-on-disk-flush"></a>[External-edit conflict — patch, edit on disk, flush](guide-live-code.md#external-edit-conflict--patch-edit-on-disk-flush)
    - <a id="ephemeral-spike--promote--flush"></a>[Ephemeral spike → promote → flush](guide-live-code.md#ephemeral-spike--promote--flush)
    - <a id="creating-a-brand-new-class-file"></a>[Creating a brand-new class file](guide-live-code.md#creating-a-brand-new-class-file)
    - <a id="removing-methods--removeselector-and-removeselectorifabsent-adr-0112"></a>[Removing methods — `removeSelector:` and `removeSelector:ifAbsent:` (ADR 0112)](guide-live-code.md#removing-methods--removeselector-and-removeselectorifabsent-adr-0112)
    - <a id="autoflush"></a>[`autoflush`](guide-live-code.md#autoflush)
    - <a id="changing-a-class-definition"></a>[Changing a class definition](guide-live-code.md#changing-a-class-definition)
    - <a id="flushability--what-flush-writes"></a>[Flushability — what `flush` writes](guide-live-code.md#flushability--what-flush-writes)
    - <a id="changelog"></a>[ChangeLog](guide-live-code.md#changelog)
    - <a id="repl-and-tooling-shortcuts"></a>[REPL and tooling shortcuts](guide-live-code.md#repl-and-tooling-shortcuts)
  - <a id="live-re-checking-on-reload-adr-0105"></a>[Live Re-Checking on Reload (ADR 0105)](guide-live-code.md#live-re-checking-on-reload-adr-0105)
  - <a id="shape-versioning-adr-0123"></a>[Shape Versioning (ADR 0123)](guide-live-code.md#shape-versioning-adr-0123)
    - <a id="shapeversion--declaring-a-version"></a>[`shapeVersion:` — declaring a version](guide-live-code.md#shapeversion--declaring-a-version)
    - <a id="class-migratefromvn--one-method-per-step"></a>[`class migrateFromVN:` — one method per step](guide-live-code.md#class-migratefromvn--one-method-per-step)
    - <a id="chain-and-reconcile-semantics"></a>[Chain and reconcile semantics](guide-live-code.md#chain-and-reconcile-semantics)
    - <a id="suspend-on-failure-not-resume-on-old-state-or-kill"></a>[Suspend on failure, not resume-on-old-state or kill](guide-live-code.md#suspend-on-failure-not-resume-on-old-state-or-kill)
    - <a id="busy-actors"></a>[Busy actors](guide-live-code.md#busy-actors)
- <a id="same-file-extension-methods-"></a>[Same-File Extension Methods (`>>`)](guide-classes-and-values.md#same-file-extension-methods-)
  - <a id="type-annotations-on-extensions"></a>[Type annotations on extensions](guide-classes-and-values.md#type-annotations-on-extensions)
  - <a id="one-file-is-one-compilation-unit-for-its-class"></a>[One file is one compilation unit for its class](guide-classes-and-values.md#one-file-is-one-compilation-unit-for-its-class)
  - <a id="cross-file-extensions-were-removed-adr-0152"></a>[Cross-file extensions were removed (ADR 0152)](guide-classes-and-values.md#cross-file-extensions-were-removed-adr-0152)
- <a id="workspace-and-reflection-api"></a>[Workspace and Reflection API](guide-workspace-and-reflection.md#workspace-and-reflection-api)
  - <a id="beamtalk--system-reflection"></a>[`Beamtalk` — System reflection](guide-workspace-and-reflection.md#beamtalk--system-reflection)
  - <a id="workspace--project-operations"></a>[`Workspace` — Project operations](guide-workspace-and-reflection.md#workspace--project-operations)
  - <a id="text-and-bytes-console"></a>[Text and bytes (`Console`)](guide-workspace-and-reflection.md#text-and-bytes-console)
  - <a id="transcript--the-repls-shared-log"></a>[`Transcript` — The REPL's shared log](guide-workspace-and-reflection.md#transcript--the-repls-shared-log)
  - <a id="node-introspection-adr-0129-amendment"></a>[Node introspection (ADR 0129 amendment)](guide-workspace-and-reflection.md#node-introspection-adr-0129-amendment)
  - <a id="class-based-reload-via-behaviour--reload"></a>[Class-based reload via `Behaviour >> reload`](guide-workspace-and-reflection.md#class-based-reload-via-behaviour--reload)
    - <a id="removefromsystem--removing-a-whole-class-bt-785-adr-0113"></a>[`removeFromSystem` — removing a whole class (BT-785, ADR 0113)](guide-workspace-and-reflection.md#removefromsystem--removing-a-whole-class-bt-785-adr-0113)
    - <a id="renaming-a-class-or-method--renameto-renameselectorto-and-moveclassto-adr-0114"></a>[Renaming a class or method — `renameTo:`, `renameSelector:to:`, and `moveClass:to:` (ADR 0114)](guide-workspace-and-reflection.md#renaming-a-class-or-method--renameto-renameselectorto-and-moveclassto-adr-0114)
    - <a id="destructive-flush--flushincludingdestructive-and-confirmdestructive-adr-0113"></a>[Destructive flush — `flushIncludingDestructive` and `confirmDestructive` (ADR 0113)](guide-workspace-and-reflection.md#destructive-flush--flushincludingdestructive-and-confirmdestructive-adr-0113)
  - <a id="program--this-running-program-adr-0099-2"></a>[`Program` — This running program (ADR 0099 §2)](guide-workspace-and-reflection.md#program--this-running-program-adr-0099-2)
    - <a id="program-exit--system-halt-adr-0099-3-bt-3634"></a>[`Program exit:` / `System halt:` (ADR 0099 §3, BT-3634)](guide-workspace-and-reflection.md#program-exit--system-halt-adr-0099-3-bt-3634)
  - <a id="systemnavigation--cross-class-code-queries"></a>[`SystemNavigation` — Cross-class code queries](guide-workspace-and-reflection.md#systemnavigation--cross-class-code-queries)
  - <a id="selectoraudit--system-wide-selector-audits"></a>[`SelectorAudit` — System-wide selector audits](guide-workspace-and-reflection.md#selectoraudit--system-wide-selector-audits)
  - <a id="sessions-and-binding-layers-adr-0081"></a>[Sessions and binding layers (ADR 0081)](guide-workspace-and-reflection.md#sessions-and-binding-layers-adr-0081)
    - <a id="session--a-first-class-session-value"></a>[`Session` — a first-class session value](guide-workspace-and-reflection.md#session--a-first-class-session-value)
    - <a id="bindingsview--a-live-write-through-dictionary-view"></a>[`BindingsView` — a live, write-through Dictionary view](guide-workspace-and-reflection.md#bindingsview--a-live-write-through-dictionary-view)
    - <a id="cross-session-access-read-only"></a>[Cross-session access (read-only)](guide-workspace-and-reflection.md#cross-session-access-read-only)
  - <a id="repl-shortcuts--commands-are-thin-wrappers"></a>[REPL shortcuts (`:` commands) are thin wrappers](guide-workspace-and-reflection.md#repl-shortcuts--commands-are-thin-wrappers)
- <a id="actor-observability-and-tracing-adr-0069"></a>[Actor Observability and Tracing (ADR 0069)](guide-observability.md#actor-observability-and-tracing-adr-0069)
  - <a id="finding-what-is-slow-tracing-profile"></a>[Finding What Is Slow: `Tracing profile:`](guide-observability.md#finding-what-is-slow-tracing-profile)
  - <a id="tracing-lifecycle"></a>[Tracing Lifecycle](guide-observability.md#tracing-lifecycle)
  - <a id="aggregate-stats-opt-in"></a>[Aggregate Stats (Opt-In)](guide-observability.md#aggregate-stats-opt-in)
  - <a id="trace-event-queries"></a>[Trace Event Queries](guide-observability.md#trace-event-queries)
  - <a id="analysis-methods"></a>[Analysis Methods](guide-observability.md#analysis-methods)
  - <a id="live-health"></a>[Live Health](guide-observability.md#live-health)
  - <a id="configuration"></a>[Configuration](guide-observability.md#configuration)
  - <a id="typical-workflow"></a>[Typical Workflow](guide-observability.md#typical-workflow)
  - <a id="propagated-context-advanced"></a>[Propagated Context (Advanced)](guide-observability.md#propagated-context-advanced)
  - <a id="relationship-to-logging-adr-0064"></a>[Relationship to Logging (ADR 0064)](guide-observability.md#relationship-to-logging-adr-0064)
- <a id="application-telemetry-events-adr-0069-amendment"></a>[Application Telemetry Events (ADR 0069 amendment)](guide-observability.md#application-telemetry-events-adr-0069-amendment)
  - <a id="attaching-handlers"></a>[Attaching handlers](guide-observability.md#attaching-handlers)
  - <a id="skipping-work-nobody-listens-to"></a>[Skipping work nobody listens to](guide-observability.md#skipping-work-nobody-listens-to)
- <a id="announcements--typed-events-adr-0093"></a>[Announcements — Typed Events (ADR 0093)](guide-observability.md#announcements--typed-events-adr-0093)
  - <a id="events--subclass-announcement"></a>[Events — subclass `Announcement`](guide-observability.md#events--subclass-announcement)
  - <a id="announcer--a-per-instance-dispatcher"></a>[Announcer — a per-instance dispatcher](guide-observability.md#announcer--a-per-instance-dispatcher)
  - <a id="subscription-protocol"></a>[Subscription protocol](guide-observability.md#subscription-protocol)
  - <a id="synchronous-vs-asynchronous"></a>[Synchronous vs asynchronous](guide-observability.md#synchronous-vs-asynchronous)
  - <a id="mro-matching--subscribe-to-a-superclass"></a>[MRO matching — subscribe to a superclass](guide-observability.md#mro-matching--subscribe-to-a-superclass)
  - <a id="systemannouncer--watch-the-runtime-live"></a>[SystemAnnouncer — watch the runtime live](guide-observability.md#systemannouncer--watch-the-runtime-live)
  - <a id="introspection--the-third-navigation-sibling"></a>[Introspection — the third navigation sibling](guide-observability.md#introspection--the-third-navigation-sibling)
  - <a id="announcements-vs-telemetry-adr-0069"></a>[Announcements vs `telemetry` (ADR 0069)](guide-observability.md#announcements-vs-telemetry-adr-0069)
- <a id="distribution--location-transparent-actors-adr-0126"></a>[Distribution — Location-Transparent Actors (ADR 0126)](guide-distribution.md#distribution--location-transparent-actors-adr-0126)
  - <a id="node--a-first-class-value"></a>[`Node` — a first-class value](guide-distribution.md#node--a-first-class-value)
  - <a id="remote-spawn-and-lookup"></a>[Remote spawn and lookup](guide-distribution.md#remote-spawn-and-lookup)
  - <a id="cluster-unique-names--scope-global"></a>[Cluster-unique names — `scope: #global`](guide-distribution.md#cluster-unique-names--scope-global)
  - <a id="the-wire--what-crosses-a-node-boundary-and-what-doesnt"></a>[The wire — what crosses a node boundary, and what doesn't](guide-distribution.md#the-wire--what-crosses-a-node-boundary-and-what-doesnt)
  - <a id="cluster-events"></a>[Cluster events](guide-distribution.md#cluster-events)
  - <a id="security-model"></a>[Security model](guide-distribution.md#security-model)
- <a id="namespace-and-class-visibility"></a>[Namespace and Class Visibility](guide-names-and-visibility.md#namespace-and-class-visibility)
  - <a id="how-loading-works"></a>[How loading works](guide-names-and-visibility.md#how-loading-works)
  - <a id="class-collision-warnings"></a>[Class collision warnings](guide-names-and-visibility.md#class-collision-warnings)
  - <a id="naming-conventions"></a>[Naming conventions](guide-names-and-visibility.md#naming-conventions)
  - <a id="protected-stdlib-class-names"></a>[Protected stdlib class names](guide-names-and-visibility.md#protected-stdlib-class-names)
  - <a id="namespace"></a>[Namespace](guide-names-and-visibility.md#namespace)
    - <a id="package-qualified-superclass"></a>[Package-Qualified Superclass](guide-names-and-visibility.md#package-qualified-superclass)
  - <a id="visibility-and-access-control-adr-0071"></a>[Visibility and Access Control (ADR 0071)](guide-names-and-visibility.md#visibility-and-access-control-adr-0071)
    - <a id="class-level-internal"></a>[Class-Level `internal`](guide-names-and-visibility.md#class-level-internal)
    - <a id="method-level-internal"></a>[Method-Level `internal`](guide-names-and-visibility.md#method-level-internal)
    - <a id="combining-modifiers"></a>[Combining Modifiers](guide-names-and-visibility.md#combining-modifiers)
    - <a id="library-author-patterns"></a>[Library Author Patterns](guide-names-and-visibility.md#library-author-patterns)
    - <a id="metadata"></a>[Metadata](guide-names-and-visibility.md#metadata)
  - <a id="binary--byte-level-data"></a>[Binary — Byte-Level Data](guide-text-and-numbers.md#binary--byte-level-data)
    - <a id="binary-vs-string-at-runtime"></a>[Binary vs String at Runtime](guide-text-and-numbers.md#binary-vs-string-at-runtime)
  - <a id="bitstring--unaligned-bits"></a>[Bitstring — Unaligned Bits](guide-text-and-numbers.md#bitstring--unaligned-bits)
  - <a id="accessing-an-empty-collection"></a>[Accessing an Empty Collection](guide-collections.md#accessing-an-empty-collection)
  - <a id="lookups-that-find-nothing"></a>[Lookups That Find Nothing](guide-collections.md#lookups-that-find-nothing)
  - <a id="interval--arithmetic-sequences"></a>[Interval — Arithmetic Sequences](guide-collections.md#interval--arithmetic-sequences)
  - <a id="bage--multisets"></a>[Bag(E) — Multisets](guide-collections.md#bage--multisets)
  - <a id="stream--lazy-pipelines"></a>[Stream — Lazy Pipelines](guide-collections.md#stream--lazy-pipelines)
    - <a id="constructors"></a>[Constructors](guide-collections.md#constructors)
    - <a id="lazy-operations"></a>[Lazy Operations](guide-collections.md#lazy-operations)
    - <a id="terminal-operations"></a>[Terminal Operations](guide-collections.md#terminal-operations)
    - <a id="printstring--pipeline-inspection"></a>[printString — Pipeline Inspection](guide-collections.md#printstring--pipeline-inspection)
    - <a id="eager-vs-lazy--the-boundary"></a>[Eager vs Lazy — The Boundary](guide-collections.md#eager-vs-lazy--the-boundary)
    - <a id="file-streaming"></a>[File Streaming](guide-collections.md#file-streaming)
    - <a id="file-io-and-directory-operations"></a>[File I/O and Directory Operations](guide-collections.md#file-io-and-directory-operations)
    - <a id="incremental-file-io--filehandle"></a>[Incremental File I/O — FileHandle](guide-collections.md#incremental-file-io--filehandle)
    - <a id="side-effect-timing-"></a>[Side-Effect Timing ⚠️](guide-collections.md#side-effect-timing-)
  - <a id="json-of-a-collection"></a>[JSON of a Collection](guide-collections.md#json-of-a-collection)
  - <a id="jsonmapping--declarative-json-field-mapping"></a>[JsonMapping — Declarative JSON Field Mapping](guide-collections.md#jsonmapping--declarative-json-field-mapping)
  - <a id="diagnostic-suppression-expect"></a>[Diagnostic Suppression (`@expect`)](guide-tests-and-warnings.md#diagnostic-suppression-expect)
  - <a id="pragma-annotations-primitive-and-intrinsic"></a>[Pragma Annotations (`@primitive` and `@intrinsic`)](guide-tests-and-warnings.md#pragma-annotations-primitive-and-intrinsic)
  - <a id="ets--shared-in-memory-tables"></a>[Ets — Shared In-Memory Tables](guide-collections.md#ets--shared-in-memory-tables)
    - <a id="creating-a-table"></a>[Creating a Table](guide-collections.md#creating-a-table)
    - <a id="reading-and-writing"></a>[Reading and Writing](guide-collections.md#reading-and-writing)
    - <a id="iteration-and-snapshots"></a>[Iteration and Snapshots](guide-collections.md#iteration-and-snapshots)
    - <a id="atomic-operations"></a>[Atomic Operations](guide-collections.md#atomic-operations)
    - <a id="other-operations"></a>[Other Operations](guide-collections.md#other-operations)
    - <a id="cross-actor-sharing"></a>[Cross-Actor Sharing](guide-collections.md#cross-actor-sharing)
    - <a id="table-lifecycle"></a>[Table Lifecycle](guide-collections.md#table-lifecycle)
  - <a id="queue--o1-amortised-fifo-queue"></a>[Queue — O(1) Amortised FIFO Queue](guide-collections.md#queue--o1-amortised-fifo-queue)
    - <a id="creating-a-queue"></a>[Creating a Queue](guide-collections.md#creating-a-queue)
    - <a id="enqueueing-and-dequeueing"></a>[Enqueueing and Dequeueing](guide-collections.md#enqueueing-and-dequeueing)
    - <a id="iterating-a-queue"></a>[Iterating a Queue](guide-collections.md#iterating-a-queue)
    - <a id="other-operations-1"></a>[Other Operations](guide-collections.md#other-operations-1)
  - <a id="atomiccounter--lock-free-shared-counter"></a>[AtomicCounter — Lock-Free Shared Counter](guide-collections.md#atomiccounter--lock-free-shared-counter)
    - <a id="creating-a-counter"></a>[Creating a Counter](guide-collections.md#creating-a-counter)
    - <a id="atomic-operations-1"></a>[Atomic Operations](guide-collections.md#atomic-operations-1)
    - <a id="cross-actor-sharing-1"></a>[Cross-Actor Sharing](guide-collections.md#cross-actor-sharing-1)
    - <a id="counter-lifecycle"></a>[Counter Lifecycle](guide-collections.md#counter-lifecycle)
  - <a id="testcase--bunit-testing"></a>[TestCase — BUnit Testing](guide-tests-and-warnings.md#testcase--bunit-testing)
    - <a id="suite-level-setup--setuponce--teardownonce"></a>[Suite-Level Setup — setUpOnce / tearDownOnce](guide-tests-and-warnings.md#suite-level-setup--setuponce--teardownonce)
    - <a id="messages-that-nobody-understands"></a>[Messages That Nobody Understands](guide-tests-and-warnings.md#messages-that-nobody-understands)
    - <a id="waiting-for-a-condition--waituntil"></a>[Waiting for a Condition — waitUntil:](guide-tests-and-warnings.md#waiting-for-a-condition--waituntil)
    - <a id="property-tests--generated-cases"></a>[Property Tests — Generated Cases](guide-tests-and-warnings.md#property-tests--generated-cases)
    - <a id="stateful-properties--a-command-list"></a>[Stateful Properties — A Command List](guide-tests-and-warnings.md#stateful-properties--a-command-list)
    - <a id="shared-tests--abstract-test-cases"></a>[Shared Tests — Abstract Test Cases](guide-tests-and-warnings.md#shared-tests--abstract-test-cases)
    - <a id="parallel-test-execution"></a>[Parallel Test Execution](guide-tests-and-warnings.md#parallel-test-execution)
