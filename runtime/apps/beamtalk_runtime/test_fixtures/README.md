# Beamtalk Runtime Test Fixtures

This directory contains Beamtalk source files compiled for use in runtime unit tests.

## Overview

**Location:** `runtime/apps/beamtalk_runtime/test_fixtures/` (BT-239 reorganization, BT-287 umbrella)  
**Purpose:** Pre-compiled BEAM bytecode for `beamtalk_codegen_simulation_tests.erl`  
**Build:** Automatically compiled by `compile_fixtures.escript` via rebar3 pre-hook before eunit

## Directory Structure

```
runtime/apps/beamtalk_runtime/test_fixtures/
├── compile_fixtures.escript  # Compiles fixtures before tests (portable)
├── logging_counter.bt   # Super keyword test fixture
├── arithmetic_actor.bt  # Counter-shaped actor + a real divide: method (BT-3093)
├── rectangle_actor.bt   # Two-keyword message dispatch (BT-3093)
├── box_actor.bt         # Three-keyword message dispatch (BT-3093)
├── spawner_actor.bt     # Actor-spawns-actor from a compiled method (BT-3093)
├── shadow_actor.bt      # Param name shadows an instance var (BT-3093)
├── coordinate_actor.bt  # Multiple instance vars, one keyword message (BT-3093)
├── bif_fallback_test_case.bt  # Real TestCase subclass for the BIF-fallback path (BT-3251)
├── init_hook_counter.bt # Actor with `initialize`, for hot-reload field migration (BT-3532)
├── typed_field_counter.bt # Actor with typed-no-default field, for hot-reload field migration (BT-3532)
├── shape_hook_cart.bt   # Class-side migrateFromV1: hook (BT-3535, ADR 0123 Phase 1 spike)
├── shape_hook_raising_cart.bt # migrateFromV1: hook that always raises (BT-3535)
├── secret_vault_actor.bt # Actor declaring secretState/secretSelectors, for format_status/1 (BT-4567)
├── secret_inbox_server.bt # Server listing #handleInfo: in secretSelectors, for plain messages (BT-6762)
├── secret_worker.bt    # Actor with a secret start argument, for supervisor reports (BT-6768)
├── secret_native_actor.bt # `native:` actor whose backing module declares a secret start argument (BT-6768)
├── secret_api_key.bt   # Value declaring secretFields, for logs, views and error texts (BT-6812)
├── secret_key_holder.bt # Actor without secrets that holds and fails on a SecretApiKey (BT-6812)
├── fuse_actor.bt       # Actor that ends with an error in several ways, for the list of crashes (BT-7386)
├── hibernating_actor.bt # Actor with `class hibernateAfter`, for every start path (BT-6858)
├── hibernating_native_actor.bt # `native:` actor whose backing module takes the option (BT-6858)
├── hibernating_native_refused.bt # `native:` actor whose backing module does not (BT-6858)
├── hibernating_native_heir.bt # The same, but it only inherits the option (BT-6858)
└── README.md           # This file
```

**Note:** `counter.bt` fixture consolidated to `tests/repl-protocol/fixtures/counter.bt` (BT-239)

## Building Fixtures

Fixtures are compiled automatically by rebar3 before running tests:

```bash
# From repository root
just test-runtime  # Auto-compiles fixtures via pre-hook

# Or manually
escript ./runtime/apps/beamtalk_runtime/test_fixtures/compile_fixtures.escript
```

The script:
1. Compiles `tests/repl-protocol/fixtures/counter.bt` (unified fixture)
2. Compiles each `.bt` file listed in `compile_fixtures.escript`'s
   `LocalFixtures` list (currently `logging_counter`, `arithmetic_actor`,
   `rectangle_actor`, `box_actor`, `spawner_actor`, `shadow_actor`,
   `coordinate_actor`) to a module named `bt@<basename>`
3. Copies resulting `.beam` files to `runtime/_build/*/test/`

Add a new fixture by dropping a `<name>.bt` file in this directory and
appending its basename to `LocalFixtures` in `compile_fixtures.escript` —
no other wiring needed.

## Fixtures

### counter.bt (Unified Fixture - BT-239)

**Source:** `tests/repl-protocol/fixtures/counter.bt`  
**Syntax:** Modern class syntax (`Actor subclass: Counter`)

A simple counter actor with:
- `increment` - increments value by 1, returns new value
- `decrement` - decrements value by 1, returns new value  
- `getValue` - returns current value

Used by `beamtalk_codegen_simulation_tests.erl` to test real compiled code generation,
including `spawn/0` and `spawn/1` that return `#beamtalk_object{}` records.

**Consolidation:** Previously duplicated in `tests/fixtures/counter.bt`, now unified
with the REPL-protocol fixture to reduce maintenance and confusion (BT-239).

### logging_counter.bt (BT-108)

**Source:** `runtime/apps/beamtalk_runtime/test_fixtures/logging_counter.bt`  
**Purpose:** Super keyword testing

Demonstrates super keyword for superclass method dispatch in inheritance hierarchy.

Inheritance: `Object -> Counter -> LoggingCounter`

Methods:
- `increment` - increments logCount, calls `super increment`, returns value
- `getValue` - calls `super getValue` (tests super with different method)
- `getLogCount` - returns current logCount (new method added by subclass)

State variables:
- `value` - inherited from Counter
- `logCount` - tracks number of increment calls (new in LoggingCounter)

Used by `beamtalk_codegen_simulation_tests.erl` super keyword tests to verify:
- Super dispatch calls parent class methods
- State is maintained correctly across super calls
- Child can add new methods alongside overridden ones
- Super works with unary, keyword, and property access

### arithmetic_actor.bt, rectangle_actor.bt, box_actor.bt, spawner_actor.bt, shadow_actor.bt, coordinate_actor.bt (BT-3093)

Added migrating `beamtalk_codegen_simulation_tests.erl` off hand-written
"simulated compiler output" fixtures (state maps with a `'__methods__'` funs
table claiming to mirror compiled Beamtalk) onto real compiled dispatch,
per the Consistency-Test Disposition Rule
(`docs/development/architecture-principles.md` § 7) and the BT-239
precedent:

- `arithmetic_actor.bt` — a Counter-shaped actor (`value`, `increment`,
  `getValue`) plus a real `divide:` method, used for cascade/error-handling/
  actor-interaction/instance-var-persistence tests that need a spawnable
  actor beyond what the shared `counter.bt` exposes.
- `rectangle_actor.bt` / `box_actor.bt` — two- and three-keyword message
  dispatch (`width:height:`, `width:height:depth:`).
- `spawner_actor.bt` — spawns an `ArithmeticActor` from inside a compiled
  method body, proving actor-to-actor `ClassName spawn`.
- `shadow_actor.bt` — a method parameter shares a name with an instance
  variable, verifying the parameter shadows state.
- `coordinate_actor.bt` — multiple instance variables mutated by one
  two-keyword message.

`beamtalk_codegen_simulation_tests.erl`'s module doc and the
`counter_module_state/1` doc comment explain what stayed simulated and why
(the async future-cast protocol tested there has no compiled `.bt` source
construct that reaches it). That simulated path runs on `test_actor_host`, a
test-only gen_server stand-in; the interpretive path in `beamtalk_actor` that
it replaced was deleted in BT-4871. Compiled actors are the only production
actors.

### bif_fallback_test_case.bt (BT-3251)

**Source:** `runtime/apps/beamtalk_runtime/test_fixtures/bif_fallback_test_case.bt`
**Purpose:** A real, compiled `TestCase` subclass for `beamtalk_test_case`'s
test run (`execute_tests/5` and `run_timed/4`, with `FlatMethods` from
`class_test_plan/1`, i.e. outside a gen_server `handle_call`). An earlier "BIF
fallback" path
used to call `Module:module_info(exports)` directly, which always raises
`undef` on a genuinely Beamtalk-compiled (`bt@...`) module (AGENTS.md: Core
Erlang codegen goes through `compile:forms(..., [from_core | Opts])`, which
never runs the `sys_pre_expand` pass that injects `module_info/0,1`).
Hand-written `.erl` stubs like `runtime/apps/beamtalk_stdlib/test/bt@tc_stub.erl`
get `module_info` auto-injected by the ordinary `erlc` pipeline, so they
can't reproduce the bug — this fixture can.

Has `setUp`/`tearDown` and `setUpOnce`/`tearDownOnce` so the regression test
(`runtime/apps/beamtalk_stdlib/test/beamtalk_test_case_stdlib_tests.erl`)
exercises `check_lifecycle_methods/2` and `check_suite_lifecycle_methods/2`,
not just method discovery. (Since BT-3786 that path no longer reads module
exports at all: tests and lifecycle methods come from
`beamtalk_test_case:class_test_plan/1`, the same class-hierarchy source the
runner uses, so inherited tests are seen.) `setUp`/`setUpOnce`
set observable state (a field, a suite fixture map) rather than returning
`nil`, so both test methods assert on it — a `nil`-returning `setUp` is
rejected by `is_valid_setUp_result/2` and falls back to the pre-setUp
instance either way, so it wouldn't prove `check_lifecycle_methods/2` (vs.
`check_suite_lifecycle_methods/2`) actually ran on this path.

**Note:** unlike the other fixtures here (consumed only by
`beamtalk_codegen_simulation_tests.erl` in `beamtalk_runtime`'s own EUnit
scope), this fixture's `.beam` is copied into `beamtalk_stdlib`'s test build
dir instead, since that's the app `beamtalk_test_case` and its regression
test both live in. See `copy_to_build_dirs/4` in `compile_fixtures.escript`.

### init_hook_counter.bt (BT-3532)

**Source:** `runtime/apps/beamtalk_runtime/test_fixtures/init_hook_counter.bt`
**Purpose:** Hot-reload field migration regression fixture

An actor with an `initialize` method — the shape whose generated `init/1`
returns `{ok, State, {continue, initialize}}` (3-tuple, plus lifecycle
telemetry) instead of the plain `{ok, Map}`. Used by
`beamtalk_hot_reload_tests.erl` to prove `migrate_fields/3` calls
`Module:init(#{'__skip_initialize__' => true})` — which always returns the
2-tuple — rather than the bare `init(#{})` that used to make field
migration silently no-op for any such class.

### typed_field_counter.bt (BT-3532)

**Source:** `runtime/apps/beamtalk_runtime/test_fixtures/typed_field_counter.bt`
**Purpose:** Hot-reload field migration regression fixture

A `typed` actor with a typed-no-default field and no `initialize` method —
proves the same generated-`init/1` guarded branch as `init_hook_counter.bt`
is selected by a typed-no-default field alone (ADR 0078's
`chain_has_typed_no_default`), independent of `initialize`.

### shape_hook_cart.bt (BT-3535)

**Source:** `runtime/apps/beamtalk_runtime/test_fixtures/shape_hook_cart.bt`
**Purpose:** ADR 0123 Phase 1 spike — migration-hook regression fixture

An actor with a class-side `migrateFromV1:` method, computing `total` from
`itemCount` (`* 10`) — a value `beamtalk_hot_reload`'s structural fallback's
plain default (`0`) could never produce. Used by
`beamtalk_hot_reload_tests.erl` to prove `beamtalk_hot_reload:code_change/3`
invokes the hook via `beamtalk_object_class:local_call/3`
(`maybe_apply_migration_hook/3`) — both via a direct `code_change/3` call
with a hand-built pre-migration state, and via a live actor's real
suspend/change_code/resume cycle (`sys:get_state/1` afterward). The
new-vs-old module code question this fixture alone can't answer (it is
loaded once, never swapped) is answered by the real two-version `:load`
reload in `tests/repl-protocol/cases/hot_reload_shape_hook.btscript`.

### shape_hook_raising_cart.bt (BT-3535)

**Source:** `runtime/apps/beamtalk_runtime/test_fixtures/shape_hook_raising_cart.bt`
**Purpose:** ADR 0123 Phase 1 spike — migration-hook failure regression fixture

A sibling of `shape_hook_cart.bt` whose `migrateFromV1:` always raises
(`self error:`). Proves `maybe_apply_migration_hook/3` does not swallow a
raising hook: it propagates through `code_change/3` into the existing
BT-3534 suspend-on-failure path (`beamtalk_hot_reload:trigger_code_changes/2`), leaving the actor
suspended with its state intact rather than resumed on top of a
partially-migrated map.

## References

- Runtime tests: `runtime/apps/beamtalk_runtime/test/beamtalk_codegen_simulation_tests.erl`
- REPL-protocol fixtures: `tests/repl-protocol/fixtures/`
- REPL-protocol test cases: `tests/repl-protocol/cases/*.btscript`
