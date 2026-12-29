# Names and Visibility

Part of the [language guide](beamtalk-language-features.md): how classes load, namespaces, protected names and `internal`.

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

A receiver of a union type, such as `HttpClient | Nil`, is refused as well if one of its classes has the method as an internal one. The message then names that class: `Method 'buildHeaders:' of 'HttpClient' is internal …`. Where the type is narrowed, for example in `client isNil ifFalse: [...]` or a `match:` arm, only what is left counts.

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
- the key `#nodes` in `Template new: #{...}`, or in the `spawnWith: #{...}` of an actor, or in a map pattern: `#{#nodes => n} := aTemplate` (`E0404`)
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

As with methods, the compiler checks what it knows: not `perform:`, `fieldAt:` or a receiver without a type, and nothing at the prompt. `printString`, the Inspector and `:help` show an internal field like any other. So `internal` doesn't protect a secret: use [`secretState`](guide-actors.md#secret-state-and-selectors-bt-4567) or [`secretFields`](guide-classes-and-values.md#secret-fields-of-a-value-bt-6812) for that.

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
