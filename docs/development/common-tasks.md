# Common Development Tasks

Step-by-step guides for common tasks in the Beamtalk codebase.

## Looking Up Beamtalk Syntax

Do this before you write `.bt` code or a call into Erlang. Read at least three places that do what you want to do, and follow their pattern. If there is none, read the [language guide](../beamtalk-language-features.md). For the last word on what parses, see the parser's tests in `crates/beamtalk-core/src/source_analysis/parser/`. What stands in none of these doesn't exist: ask.

```bash
grep -r "state:.*::" stdlib/src/ --include="*.bt" | head                   # fields with types
grep -rE "ifTrue:|whileTrue:" stdlib/test/ --include="*.bt" | head         # control structures
grep -rE "@primitive|\(Erlang " stdlib/src/ --include="*.bt" | head        # calls into Erlang
grep -rlE "beamtalk_http|beamtalk_file" runtime/apps/ --include="*.erl"    # the Erlang side
```

`@load` is a directive in test files. In the REPL it is `Workspace load:`.

## Adding a New AST Node

1. Define type in `crates/beamtalk-core/src/ast/mod.rs`
2. Add parsing in `crates/beamtalk-core/src/source_analysis/`
3. Add semantic checks in `crates/beamtalk-core/src/semantic_analysis/` (type checking in `type_checker/`) if needed
4. Add Core Erlang generation in `crates/beamtalk-codegen/src/core_erlang/`
5. Add snapshot tests in `test-package-compiler/cases/`

## Adding a CLI Command

1. Add command enum variant in `crates/beamtalk-cli/src/main.rs`
2. Implement handler function
3. Add integration test
4. Update `--help` documentation

## Adding a New Standard Library Feature

**Follow this example-driven workflow:**

1. **Define the class** in `stdlib/src/YourClass.bt`
   - Include comprehensive documentation
   - Use `@primitive` pragmas (bare, or `@primitive "selector"` when the runtime name differs) for methods backed by runtime dispatch (see [ADR 0007](../ADR/0007-compilable-stdlib-with-primitive-injection.md))
   - Pure Beamtalk methods need no pragma — they compile directly
   - Provide usage examples in comments
   - Subdirectories under `stdlib/src/` are allowed and purely editorial —
     see [Stdlib source layout](#stdlib-source-layout) below

### Stdlib source layout

`stdlib/src/` may be grouped into subdirectories (`collections/`, `actors/`, …).
The build walks it recursively, so a nested class compiles, documents, installs
and loads exactly like a top-level one — a flat and a nested tree produce
byte-identical `beamtalk_stdlib.app` output.

**Subdirectories never affect module names.** `stdlib/src/array.bt`
compiles to `bt@stdlib@array`, not `bt@stdlib@collections@array`. This
deliberately diverges from user packages, where `src/util/math.bt` becomes
`util@math`.

The reason is that stdlib's class→module mapping is a *closed-form function of
the class name*, with no path and no lookup table involved:

- `value_type_codegen::compiled_module_name` (packages use a two-pass
  `class_module_index`; stdlib falls through to `bt@stdlib@{snake}`)
- `PrimitiveBindingTable::runtime_module_for_class`
- `beamtalk_primitive:module_for_value/1` — dispatches on `is_integer(X)`, so
  no class name is even available to look up

Folding directories into the atom would couple that hot dispatch path to a
cosmetic layout choice, and turn every future file move into an ABI change.

Two consequences:

- **Class file names must be unique across all subdirectories**, and unique
  *after case-folding* — `to_module_name` lowercases, so `beamerror.bt` and
  `Beamerror.bt` both yield `bt@stdlib@beamerror`. `build-stdlib` fails with a
  duplicate-module error rather than silently clobbering a module in `ebin/`.
- Moving a class between subdirectories is free at build time, but does
  invalidate any `stdlib/src/...` paths written in docs and comments. Update
  those in the same change.

2. **Implement runtime support** (for primitive methods only)
   - Add dispatch clause in the appropriate runtime module (e.g., `runtime/apps/beamtalk_runtime/src/beamtalk_primitive.erl`)
   - Runtime modules provide type checking and structured errors
   - Add intrinsic name mapping in the compiler's intrinsic registry (one line)
   - For pure Beamtalk methods, skip this step — the compiler handles them directly

3. **Create test fixtures** in `tests/repl-protocol/fixtures/`
   - Create simple, reusable classes demonstrating the feature
   - Keep fixtures minimal and focused

4. **Write REPL-protocol tests** in `tests/repl-protocol/cases/`
   - Test primitives first
   - Use `@load` directive to load fixtures for actor tests
   - Cover edge cases and error conditions

5. **Create runnable example** in `examples/`
   - Show how users would actually use the feature
   - Include step-by-step REPL session walkthrough
   - Explain what's happening under the hood
   - Document BEAM mapping and generated code

6. **Run tests after EVERY change**
   ```bash
   just test-stdlib     # Bootstrap expression tests (~14s)
   just test-bunit      # BUnit TestCase tests
   just test-repl-protocol        # REPL integration tests (~50s)
   ```

7. **Update `stdlib/src/README.md`**
   - Add to class hierarchy or core classes section
   - Update BEAM mapping table
   - Update implementation status table

**Example from BT-176 (ProtoObject):**
- ✅ Class: `stdlib/src/proto_object.bt` — pragma declarations + pure Beamtalk methods
- ✅ Runtime: `runtime/apps/beamtalk_runtime/src/beamtalk_primitive.erl` — dispatch for ProtoObject methods
- ✅ Tests: `stdlib/test/` BUnit tests for the class
- ✅ Docs: Updated `stdlib/src/README.md` with class hierarchy

### Changing a stdlib signature needs a two-step build

The compiler type-checks a stdlib file against the class metadata generated by the *previous* build, not against the edit you just made: `beamtalk build-stdlib` writes it to `crates/beamtalk-core/src/semantic_analysis/class_hierarchy/generated_builtins.rs`, which is checked in and compiled into the compiler. So changing a method's signature and one of its callers in the same build checks the caller against the old signature.

When a stdlib change renames a selector or changes a parameter or return type that other stdlib code calls:

1. Add the new signature and keep the old one working. Run `just build` so the metadata is regenerated.
2. Move the callers to the new signature (and remove the old one, if it is going away). Run `just build` again, then `just test-stdlib`.

Commit the regenerated `generated_builtins.rs` with the change. A single build is enough when no stdlib code calls the changed signature.

## Updating Erlang Dependencies

`runtime/rebar.lock` is committed and CI fails (`lint` job, "Check runtime/rebar.lock is up to date") when `rebar3 lock` would change it. Dependabot has no rebar3 ecosystem, so nothing bumps it automatically: to update, run `rebar3 upgrade <dep>` (or edit `runtime/rebar.config`) then `rebar3 lock` in `runtime/` and commit both files. The rebar3 plugins (`covertool`, `erlfmt`) are not recorded in the lock; they are pinned to exact versions in `rebar.config` and bumped by hand.

## Validating Generated Dialyzer Specs

Beamtalk generates `-spec` attributes from type annotations (e.g. `:: Integer`, `-> String`). Since Core Erlang compilation does not preserve specs in BEAM debug_info, a separate validation pipeline verifies that generated specs are well-formed.

### Quick check

```bash
just dialyzer-specs    # Compile stdlib → extract specs → Dialyzer validation
```

### How it works

1. `beamtalk build --stdlib-mode` compiles `.bt` sources to `.core` files with `'spec'` attributes
2. `scripts/validate_specs.escript` extracts those spec terms, constructs Erlang abstract forms with the actual type expressions, compiles to BEAM with `debug_info`, and runs Dialyzer
3. Dialyzer validates that all type expressions in the specs are well-formed (unknown types, malformed tuples, etc. are caught)

### Integration tests

```bash
cargo test --test spec_validation -- --ignored    # Round-trip tests + negative test
```

The integration tests in `crates/beamtalk-cli/tests/spec_validation.rs` verify:
- `.bt` with type annotations → Core Erlang → Dialyzer validation passes
- Correct type mappings (Integer→integer, String→binary, etc.)
- Invalid spec types are detected (negative test)

### Adding new type mappings

When adding a new type to `spec_codegen.rs`:

1. Add the mapping in `simple_type_to_spec()`
2. Add a unit test in the `tests` module
3. Run `just dialyzer-specs` to verify the generated spec is valid
4. Run `cargo test --test spec_validation -- --ignored` for the full round-trip

## Adding or Changing a Justfile Recipe (BT-6048)

A recipe with more than one line of real work has **one** body that runs on Linux,
macOS and Windows. Do not write a `[windows]` twin in PowerShell.

- Put the body in `scripts/ci/just_recipes.py` (a subcommand) and keep the Justfile
  line a dispatch: `@{{py}} -I scripts/ci/just_recipes.py NAME ARGS`. `{{py}}` is
  `python` on Windows and `python3` elsewhere (the Windows runner's `python3` can be the
  Store stub). Pass an optional value as `--name=VALUE`, never as a bare `''`: Windows
  PowerShell 5.1 drops an empty argument. Add a unit test in
  `scripts/ci/test_just_recipes.py` (`just test-just-recipes`).
- A recipe that only works with bash, escript or npm: `just_recipes.py unix-only NAME cmd [--and cmd]...`
  runs it on Unix and prints `NAME: skipped on Windows (covered by Linux CI)` on Windows.
- A `[windows]` twin is allowed only when the two forms differ in something a recipe body
  cannot express, namely the dependency list. Each remaining twin has a comment saying
  why (`ci`, `ci-changed`, `fmt-check`, `dialyzer-specs`, `run-dialyzer-specs`). The Windows `ci` list is
  checked against the Unix one: see `[[windows_ci_skips]]` in `scripts/ci/ci-recipes.toml`.
- EUnit modules that must run on macOS and Windows too (paths, git, line endings) carry
  `-beamtalk_path_sensitive(true).`; see `testing-strategy.md`.
- A PR that touches test recipes: dispatch `ci-platforms.yml` on the branch and wait for
  macOS and Windows.

## Changing an Agent Skill

Most agent skills live in a repository of their own, [`jamesc/skills`](https://github.com/jamesc/skills), because they serve other projects too. `scripts/setup-cloud.sh` clones it to `.claude/skills-repo` and links the skills (both ignored by git); `/sync-skills` sends changes back to it.

A skill that is about Beamtalk only is in this repository, in `.claude/skills/<name>/SKILL.md`, and is changed by a pull request here: `walk-through` (use the IDE and Willow as somebody who built neither, and file what is wrong or unclear).

## Debugging Compilation

1. Use `BEAMTALK_CODEGEN_DIAGNOSTICS=1` to print codegen decisions (see `debugging.md` § Codegen Diagnostics)
2. Check generated `.core` files in the `build/` directory (`build/bt@<name>.core` for a single-file build)
3. Use `erlc +debug_info` for BEAM debugging
4. Inspect BEAM files with `:beam_lib.chunks/2`

## Example-Driven Development

**When implementing new language features, ALWAYS follow this pattern:**

1. **Create a runnable example** in `examples/` showing the feature in use
2. **Create test fixtures** in `tests/repl-protocol/fixtures/` if testing classes/actors
3. **Write REPL-protocol tests** in `tests/repl-protocol/cases/` that load and use the fixtures
4. **Run REPL-protocol tests** to verify end-to-end functionality: `just test-repl-protocol`
5. **Iterate** until all tests pass

**Why this matters:**
- Examples provide immediate validation that your feature actually works
- REPL-protocol tests catch integration issues that unit tests miss
- Test fixtures can be reused across multiple test files
- Users get working examples to learn from

**A feature is done when a user can use it in the REPL,** not when its internals are finished. Check before you call it complete:

- [ ] It works in the REPL, and one or two lines show it
- [ ] Error messages are friendly and say what to do (`self`, not `Self`), and none is a raw tuple
- [ ] An example in `examples/` or in the documentation shows real use
- [ ] The ways it can fail are tested and give helpful output

## Using @load for Stateful Tests

The REPL-protocol test infrastructure supports loading class definitions with the `@load` directive:

```beamtalk
// tests/repl-protocol/cases/my_test.btscript
// @load tests/repl-protocol/fixtures/my_class.bt

instance := MyClass spawn
instance someMethod
// => expected_result
```

**How it works:**
1. Test parser extracts `// @load <path>` directives
2. REPL compiles each file via the compiler daemon
3. Classes are loaded into the REPL session
4. Test expressions can spawn and use those classes

**Best practices:**
- Put reusable classes in `tests/repl-protocol/fixtures/`
- Keep examples in `examples/` for user learning
- Use `@load` for any test requiring actor/class definitions
- Run REPL-protocol tests after every compiler change
- **ALWAYS add `// =>` assertions** - An expression without one isn't run, and the suite fails and names the line

## REPL-Protocol Response Verification Rules

**Rule 1: Every expression MUST have a `// =>` assertion**

```beamtalk
// ✅ GOOD - Verifies response
42 + 3
// => 45

// ❌ BAD - Not run, and the suite fails
42 + 3
```

**Rule 2: Test deterministic values, document non-deterministic ones**

```beamtalk
// ✅ GOOD - Primitives have deterministic output
42 class
// => Integer

"hello" == "hello"
// => true

// ⚠️ NON-DETERMINISTIC - Can't match exact PID
// Instead, test what CAN be verified:
Counter spawn           // Just verify no error
c class                 // Can't test - 'c' wasn't assigned with => assertion
```

**Rule 3: For non-deterministic objects, test their METHODS**

```beamtalk
// Can't easily test spawn result, but CAN test methods:
x := 42
// => 42

x + 1  
// => 43

// For actors: Test the behavior, not the object identity
// Use runtime tests for full stateful actor testing
```

**Rule 4: Use runtime tests for complex actor scenarios**

REPL-protocol tests are best for:
- ✅ Primitive operations (arithmetic, strings, booleans)  
- ✅ Class loading and compilation
- ✅ Message syntax and parsing
- ⚠️ Limited for: Stateful actor interactions (use `runtime/apps/beamtalk_runtime/test/*.erl` instead)

Example: `runtime/apps/beamtalk_runtime/test/beamtalk_actor_tests.erl` has comprehensive tests for:
- doesNotUnderstand with proxies
- Concurrent message sends
- State mutations

**Summary:** Add `// =>` assertions for every deterministic result. For actor state tests, use runtime EUnit tests where you have full control.

## `Nil` vs `UndefinedObject` — the two spellings

Beamtalk has **one** nil class with **two** names:

| Name              | Where it appears                                                                 |
| ----------------- | -------------------------------------------------------------------------------- |
| `UndefinedObject` | Canonical class-hierarchy spelling. Used internally by the type checker, BEAM FFI specs, protocol registry, `InferredType::known(...)`, `is_assignable_to` lookups, `Debug` output for `InferredType`, and the stdlib class definition (`stdlib/src/undefined_object.bt`). |
| `Nil`             | Source-sympathetic surface spelling. What users type in annotations (`:: Nil`, `-> Nil`) and read back in user-facing messages: diagnostics, hover, signature help, code-action inserts, and REPL output. (Beamtalk does not yet support union type annotations in `.bt` source — `Foo \| Nil` is how the compiler _renders_ a nullable inference, not something you can write as a type.) |

The two are aliased: the type resolver canonicalises `Nil`/`nil` → `UndefinedObject` during annotation resolution (`type_resolver.rs`), and `WellKnownClass::is_nil_class()` treats both as the nil type.

**When rendering an `InferredType`, pick the right method for the audience:**

- `InferredType::display_name()` — canonical. Use for internal bookkeeping (method-resolution keys, hierarchy enrichment) where the string must round-trip through `is_type_compatible` / `is_assignable_to`.
- `InferredType::display_for_diagnostic()` — source-sympathetic. Use for anything the user reads: diagnostic messages, hover contents, signature-help labels, code-action insert text, signature display in `display_signature()`.
- `InferredType::class_name_for_diagnostic(name)` — when you have a bare `EcoString` / `&str` (e.g., union-member names in a hint), use this helper to apply the same `UndefinedObject → Nil` rewrite.

The `Debug` derive on `InferredType` keeps the canonical `UndefinedObject` spelling so test failures and logs stay unambiguous.

**History:** The canonical-vs-surface split is enforced at the rendering boundary because renaming the class in the hierarchy would break BEAM FFI and stdlib protocols (BT-2016 documents the alias history; BT-2066 fixed the rendering regression that leaked `UndefinedObject` into diagnostics during the BT-2044 narrowing epic).
