# ADR 0170: Constructors Found by the Ordinary Look-up, and One Spawn Function

## Status
Proposed (2026-12-23), BT-7018. To be built after 0.10.0. Not to be merged before the owner has decided the [open questions](#open-questions-for-the-owner).

Would amend ADR 0013 (how `new` is dispatched) and ADR 0167 §4 (the special case for `new` / `new:`).

## Context

### One name, two jobs

An ordinary class method `foo` compiles to `class_foo(ClassSelf, …)`. `new` and `new:` are different. Every value or object module also gets a generated `new/0` and `new/1`, which take no class argument. The name `new` then stands for two things:

- **allocating**: build the instance map with its declared defaults;
- **the message**: what the class answers to `new`, which a class may define itself, inherit, get from an extension, or get at run time from a `ClassBuilder`.

Because every class has its own `new/0`, an ordinary look-up would stop there and never see an inherited constructor. So the compiler and the runtime carry extra facts to tell the two apart: `defines_user_class_new0`, `defines_user_class_new1`, `inherits_user_class_new`, `chain_has_user_new1`, `has_class_new_in_chain`, `direct_constructors`. There are separate rules for `new` and `new:`, and for each route (literal class, class in a variable, `self new`). Each bug below is a route where a rule was missing.

| Bug | What went wrong |
|---|---|
| BT-4029 | `self new` in a class method that was called directly: the function had no class to work with |
| BT-4479 | `Sub new` ignored a `class new` inherited from a user class |
| BT-4588 | `new` / `new:` ignored a constructor added to an ancestor by an extension |
| BT-4738 | `self new` skipped an inherited `class new`, after BT-4479 had fixed `Sub new` |
| BT-7015 | A class's own `class new` that sends to `self` or `super` fails: the generated `new/0` passes `undefined` as self (PR #7134) |
| BT-6859 (open) | A `new:` added to a superclass at run time is not found by a subclass |
| Found while writing this | An instance method named `new` compiles to `new/1`, the name of the generated `new:` |

Two of them, run on main:

```beamtalk
Announcer subclass: JobEvents
  class new -> Self =>
    Logger info: "new job events"
    super new

JobEvents subclass: MoreEvents

Value subclass: InstNew
  field: x :: Integer = 0
  new -> Integer => 42
```

| Send | Answer today | Should be |
|---|---|---|
| `JobEvents new` | internal error (`function_clause`) | a JobEvents |
| `MoreEvents new` | a MoreEvents | a MoreEvents |
| `InstNew new` | `InstNew(x: <unassigned>)` | `InstNew(x: 0)` |
| `InstNew new: #{#x => 5}` | `42` | `InstNew(x: 5)` |

### Spawn wrappers

`spawn` is a method in `actor.bt`, but each actor module also gets `spawn/0,1`, `spawn_monitored/0,1`, `spawn_monitored_async/0,1`, and a `new/0,1` that only raise. For ordinary actors the bodies differ in two atoms, the class and the module: check the argument, call `beamtalk_actor:safe_spawn*`, wrap the pid, translate a start failure. Abstract actors get raising bodies, and `native:` actors get bodies that start the backing module. `actor.bt` also defines the raising `new` and `new:`, and the two texts are kept in step by hand.

### What limits the solution

- **Hot code loading always works, in a release too.** This is the owner's rule, not something to trade.
- **A send to a known class must not get slower.**
- **`Value` seals `new` and `new:`**, and a plain `Object` class cannot be instantiated (ADR 0129 §6). A class that defines its own `new` makes its instance another way, as `Announcer` does. The compiler refuses both an override in a subclass and an extension (`Cannot override sealed method`). So no user class needs both its own `new` and an allocator. This decides the design below. The seal holds for user code; the standard library may break it, and these classes below `Value` do: `List`, `Set`, `Tuple`, `Array`, `Queue` and `Random` make native values, and `Arbitrary`, `DateTime`, `Duration`, `Regex`, `Uuid` and `Random new:` raise with a hint. None of them calls `super new`, so none needs the allocator.
- The state to design for is the one after BT-6714: a class has no process. `spawn` runs in the caller, and only a constructor that is not proven safe runs in the class's constructor owner (ADR 0167 §4).

## Decision

### 1. `new` and `new:` are found like any class method

A send of `new` or `new:` uses the one class-side look-up: the class's own method, an extension, a run-time method, or an inherited one. A user's method that is found is called with the class as `self`. Nothing asks "is this the user's `new` or the generated one?" any more.

The issue asks for a separately named allocator, like Smalltalk's `basicNew`. **It turns out not to be needed.** What a module's `new/0` means is clear from where the look-up ended:

| The look-up of `new` ends at | What runs | The module's `new/0` is |
|---|---|---|
| a user's method, own or inherited | that method, with the class as `self` | not used by any send |
| `Value`'s own method (`@intrinsic basicNew`) | the class's `new/0` | always the allocator, because `Value` seals `new` |
| nothing (a plain `Object` class in a variable) | the class's `new/0` | what it is today |
| nothing, class made with `ClassBuilder` | the generic instance, as today | there is no module |

So the confusion was in the look-up, not in the name. `new/0` keeps its name and its body.

`new:` follows the same table. Where it is not a user's method, the runtime asks what the module's `new/1` is:

- **a checked merge** (check the arguments against the fields, merge them into the defaults): the module also exports `'__new_unchecked'/1`, the same without the check. The send then runs one shared runtime function that checks and merges over `new/0`.
- **anything else**: the send calls the module's own `new/1`, as today. So `Queue new: #{}`, `Integer new: #{}` and other classes that cannot be built from a map raise what they raise today, and `Dictionary new:` answers its map.

Modules compiled today already carry this mark, so no new fact is needed: in the standard library, 74 modules have both functions, and 39 have only a `new/1` of another kind.

An instance method named `new` compiles to the name `new/1`, and today it suppresses `new/0` and `'__new_unchecked'/1` too. The compiler will always generate these two for a class that can be built from a map. Then such a method does no harm, once the class is compiled again.

```
> JobEvents new
// runs its own `new` with self = JobEvents, and `super new` runs Announcer's
> InstNew new: #{#x => 5}
// InstNew(x: 5)
> Counter new
// ERROR: Use spawn instead
> Point new: #{#q => 5}
// ERROR: unknown field `q`
```

### 2. Known classes are still built directly

The ordinary route alone would make a literal `Foo new` more than ten times slower, and a class in a variable about twice as slow (see [Measurements](#measurements)). So the direct paths stay, but all of them ask one question:

> Does the look-up of this selector end at no user's method (only at `Value`'s own, or at nothing), and is the class not abstract?

This needs no published fact about user constructors.

- **Literal `Foo new`.** The call site does not change: one read of the class's call map with the key `{Module, new, Tag}`, then a direct call. The runtime gives the key out when the answer is yes, and takes it away when any class in the chain changes, as for every other class method.
- **Literal `Foo new: #{…}`.** Gets the same kind of guard, with its own key `{Module, 'new:', Tag}`, then the shared check-and-merge. The key is given out only for a module whose `new/1` is a checked merge. Today it always takes the slow route.
- **Class in a variable.** Keeps today's memo per class and selector, filled from the question above.
- **`self new` and `self new:`** keep their direct paths (BT-5986), and `self new:` keeps skipping the check when the compiler has proved the keys (BT-6058).

An abstract class's `new/0` stays a plain builder, because its subclasses build on it. The raise for `Shape new` stays in the runtime.

The compiler keeps its own query "does a class in this chain define `new`?" for the error on `Foo new` where `Foo` is a plain `Object` class. The runtime's versions of it go.

### 3. One function starts an actor

`beamtalk_actor_start:spawn_instance(Class, Module, Args, Variant)` holds the argument check, the start, the wrapping and the error translation, once. `Variant` is `plain`, `monitored` or `monitored_async`. Supervisors already work this way: `beamtalk_supervisor:class_start/4` is their one entry, and nothing changes for them.

An actor module keeps its `spawn*` functions, each one a single call:

```erlang
spawn() -> beamtalk_actor_start:spawn_instance('Counter', 'bt@app@counter', #{}, plain).
```

- `Counter spawn` with a literal class compiles as today, to a call of that function.
- An abstract actor's functions call one raising function instead, so the normal path pays for no check. The dynamic route checks for abstract as today.
- A `native:` actor uses the same entry, which knows about backing modules. Its monitored forms raise from there.
- **Linking** follows the one rule that ordinary actors have today, for `native:` actors too: a started actor is not linked to its caller, except in a supervised child's factory (`withClassMethod:`), where the caller is the supervisor and the link is what makes the restart work. The monitored forms never link.
- `new/0,1` of an actor become one call to a runtime function that raises.

### 4. Erlang callers

The documented way stays the send:

```erlang
{ok, Counter} = beamtalk_native_api:class_named('Counter'),
Actor = beamtalk_native_api:send(Counter, spawn, []).
```

`'bt@app@point':new()`, `new(Map)`, `'bt@app@counter':spawn()` and `spawn(Map)` **keep working and mean what they mean today**, limits included: `sub:new()` from Erlang does not see a constructor that `Sub` only inherits. They are real functions, so Dialyzer, Xref and stack traces see them.

| Function | Body after the change |
|---|---|
| `new/0` | as today: the class's instance with its defaults, or the class's own `class new` |
| `new/1` | one call to the shared check-and-merge, over the module's `new/0`. Generated for the same classes as today |
| `spawn*` | one call to `spawn_instance` |

Every `new/1` that is not a checked merge today keeps its body: primitives, opaque `native:` classes and `Tuple`-like collections raise, and `Dictionary`'s answers its argument. `'__new_unchecked'/1`, the twin without the check, also stays; `self new:` uses it (BT-6058).

### 5. Modules from before the change

| Module | Runtime | Result |
|---|---|---|
| before | after | works, at the same speed. Call sites, keys and `new/0` are the same as today, also where a subclass collects its parent's defaults with `Parent:new()` |
| after, mixed with classes from before | after | works. A new call site needs only the old class's `new/0` |
| after | before | the module calls two runtime functions that do not exist there. See below |

Most of the change is in the runtime, so classes compiled before get the correct look-up without being compiled again.

A module from a newer compiler in an older running node is the hard direction. The proposal is to **ship in two releases**:

1. **Release N** has the runtime side: the look-up, `spawn_instance`, the shared check-and-merge, and a `module_abi` check that accepts **7 and 8**. The compiler still emits modules with 7.
2. **Release N+1** has the compiler side and emits 8.

The numbers count from 0.10.0. `module_abi` is 6 on main today; BT-6714 raises it to 7 before 0.10.0, for another reason. **Release N must come after that change**: a range that reached back to 6 would accept modules that the runtime after BT-6714 cannot run.

Then neighbouring releases load each other's modules in both directions. A runtime older than N refuses a module with 8 with a clear `abi_mismatch`, by the check it has now, and keeps the running class. Without the new number it would accept the module, and `spawn` would fail with `undef`.

An exact 8 would make the new runtime refuse every existing module, so the check becomes a range. The compiler, the runtime and the upgrade check of `beamtalk release` take it from one place, with a test that the values agree, as there is for the number today. A `beamtalk release` upgrade restarts the node (ADR 0125 §2), so there runtime and modules change together.

### Fit with ADR 0167 §4 and stage 3

- **§4 stays, with one rule less.** `new` becomes a class method like `startLink`: the owner is needed when the method found is not proven safe. The separate `instantiate` kind goes. The proof for `new` moves from `direct_constructors` to the list that the other constructors use. The generated `new/0` runs in the caller, as now, field defaults that run code included, and keeps its development check.
- **More constructors can be proven.** `new` is left out of two of the proven shapes only because its direct path has no `self`. That reason goes away.
- **Stage 3 (BT-6716) is not decided here and does not block this.** If owners go, `needs_owner` and the owner module are deleted, and nothing about `new` is left to change. If they stay, `new` follows the same rule as the others. The call counts that stage 3 waits for do not change: they count user-written constructors either way.

## Measurements

Main at 9523db2c, OTP 28.5, 4 virtual CPUs on a shared host, release-speed build. Scripts and method: `benchmarks/constructors/README.md`. "Proposed" is a prototype: today's generated code, rewritten, with the runtime functions in a bench module.

Time per send, median over 5 code layouts of 7 rounds. Reductions do not vary between runs; times do.

| Send | Today, ns (range over layouts) | Proposed | Reductions, today → proposed |
|---|--:|--:|--:|
| `Foo new`, literal class | 27 (21-40) | same code | 3 → 3 |
| `Foo new: #{…}`, literal class | 354 (307-483) | **171** (132-231) | 58 → 33 |
| `Foo new`, class in a variable | 216 (193-282) | same steps, not measured | 26 |
| `Foo new: #{…}`, class in a variable | 358 (300-499) | same steps, not measured | 56 |

An earlier run of the literal `new:` gave 325 → 137 ns.

What the ordinary route costs **without** the direct paths of §2:

| Send | Today, ns | Ordinary class method only, ns |
|---|--:|--:|
| `Foo new`, literal class | 27 | 478 |
| `Foo new`, class in a variable | 216 | 468 |
| `Foo new: #{…}`, class in a variable | 358 | 624 |

From Erlang, best of 7: `'bt@app@point':new()` 21 ns before and 19 after, `new(Map)` 232 and 239. Between runs these moved by more than that, so read them as equal.

**Spawn.** Starting and stopping an actor took 7 to 12 µs. Differences of up to 13% appeared between two runs of the *same* code, and the order of the variants changed from run to run. So no time difference between the variants can be claimed. Reductions are exact:

| `Counter spawn stop`, literal class | Reductions |
|---|--:|
| today | 118 |
| thin `spawn/0` (proposed) | 119 |
| call site calls the runtime function with class and module | 118 |
| call site passes only the class; module and abstract flag are looked up | 129 |

For comparison, today's spawn with the class in a variable takes 262.

**Compiled standard library**: 137 modules, 12 with spawn functions (7 actor classes, and 5 protocols that have no use for them).

| | Today | Thin (proposed) | No `new/1` or `spawn*` at all |
|---|--:|--:|--:|
| All `.beam` files, bytes | 3 766 128 | −0.4% | −1.2% |
| BEAM code in them, bytes | 411 236 | −2.6% | −5.3% |
| The 12 modules, `.beam`, bytes | 363 576 | −4.1% | −5.7% |
| The 12 modules, BEAM code, bytes | 59 992 | −16% | −21% |

A small actor (one field, one method) goes from 12 092 to 10 724 bytes. Core Erlang to BEAM on one core took 5.7 to 7.6 s and got 3% to 8% faster over four runs of slightly different variants. That is too noisy for a figure; it did not get slower. The time that the Beamtalk compiler itself saves was not measured. **Size and compile time are not reasons for this decision.**

**Compatibility.** `compat.sh` loads classes and callers from before and after the change into one running node and makes 17 or 18 sends and Erlang calls per mix. The runtime is today's with the two new functions beside it. All 104 checks are right:

- everything from before;
- classes after, callers from before;
- only a parent class after; only a subclass after;
- new call sites, classes from before;
- everything after.

**What this does not show.** The runtime side of §1 and §2 is not built: the look-up, giving out the key by the new question, and taking it back on a reload or an extension. The literal `new:` row guards with the `new` key that today's runtime gives out, in place of a key of its own, which costs the same read. The mixes cover plain `Value` classes and one actor, not abstract parents, `native:` classes, a class with its own `class new`, or the `module_abi` range. `self new` was not measured. All of these are conditions in [Implementation](#implementation).

## Prior Art

- **Smalltalk.** The split is Smalltalk's own. In Pharo `new` is `^ self basicNew initialize`, and `basicNew` allocates and is [not meant to be overridden](https://scg.unibe.ch/download/lectures/sma/SMA-03-Metaclasses-Gt.pdf). The split exists so that a class can override `new` and still allocate. A Beamtalk class never needs both: `Value` seals `new`, and its defaults are declared with its fields. So we take the ordinary look-up from Smalltalk, and not the second name.
- **Ruby** separates `allocate` from `new`, as messages. Extension authors [often have to block `allocate`](https://bugs.ruby-lang.org/issues/21963) for native types, which is a reason not to add such a message.
- **Newspeak.** A class header [names its own factory message](https://mzimmerm.github.io/2023/10/newspeak-a-few-notes). Beamtalk's keyword constructors play that part. Removing `new` would be a different language.
- **Elixir** generates `__struct__/0` and `/1` per struct and keeps [construction from a run-time value](https://elixir.hexdocs.pm/structs.html) in one library function, `Kernel.struct/2`. That is the shape of `new/0` and the shared check-and-merge here.
- **Erlang/OTP** starts every process of a kind through one function that takes the module (`gen_server:start_link/3`), and modules usually export a thin `start_link` over it. §3 is that. The manual [discourages `$handle_undefined_function`](https://www.erlang.org/doc/apps/kernel/error_handler.md) in ordinary code and says that Dialyzer and Xref do not support it. That is why §4 keeps real functions.

## User Impact

- **Newcomer:** nothing to learn. `Point new` and `Counter spawn` answer what they did. A `class new` that calls `super new` works instead of failing with an internal error.
- **Smalltalk developer:** `class new` is overridden and inherited like any method. They may look for `basicNew`; `Value new` stays sealed, with the error that proposes a constructor of another name.
- **Erlang developer:** existing calls work as before. In a stack trace a failed spawn has one more runtime function; the error still names the class.
- **Operator:** modules load across neighbouring releases in both directions. A module that is too new for a node is refused with a clear error.
- **Tools:** `new` and `spawn` have one meaning and one source, so there is less to special-case in completion and senders. The function names in a compiled module do not change.

## Alternatives Considered

What each does to the bugs. "Fixed" means a rule was added for that route; "cannot happen" means there is no second meaning to confuse.

| Bug | A: ordinary look-up (proposed) | B: today, bugs fixed | C: A, with a separately named allocator |
|---|---|---|---|
| BT-4029 | cannot happen: a user's method always gets its class | fixed | as A |
| BT-4479 | cannot happen: one look-up | fixed by a fact and a chain walk | as A |
| BT-4588 | cannot happen: extensions are in the look-up | fixed by a rule for extensions | as A |
| BT-4738 | cannot happen: `self new` asks the same look-up | fixed by a second rule for `self` | as A |
| BT-7015 | cannot happen for a send: the method is called with its class. The Erlang entry `new/0` needs the fix of PR #7134 | fixed by PR #7134 | as A |
| BT-6859 | cannot happen: run-time methods are in the look-up | open, needs one more rule | as A |
| Instance method `new` | cannot happen once the class is compiled again: the checked merge does not use `new/1` | open, needs its own fix | as A |

### B: keep today's design and fix the bugs

Cheapest now, no compatibility work. Five of the bugs are fixed or have a fix in review. But each fix added a rule, and the next route or source of methods needs its own again: BT-4738 is BT-4479 on another route, and BT-6859 is still open. Literal `new:` would keep its slow route, unless it gets a guard of its own.

### C: a separately named allocator, as the issue proposes

Each class gets `'__allocate'/0`, and `new` means only the message. The names then say what they do, and a later wish to open `Value new` would find the allocator ready. Two versions of it were built as prototypes (commits e628a882 and 51815ea2). It fixes nothing that A does not fix, and it costs:

- a new call site cannot build a class compiled before the change directly, because the guard names a function that is not there. That send drops from about 30 to about 220 ns until the class is compiled again, against the owner's rule;
- a new subclass of an old parent fails with `undef`, unless the runtime answers `'__allocate'` for old modules;
- one more function in every value class.

If `Value new` is ever opened to overriding, this is the alternative to take up again.

### D: no generated function, defaults kept as data

The runtime builds instances from the field table, as for a `ClassBuilder` class. Nothing is generated. But a default can be any expression, so such classes still need generated code, and there would be two mechanisms. A literal `Foo new` is one constant map today, at 3 reductions. Not measured.

### E: no `new/1` or `spawn` function in modules at all

`'$handle_undefined_function'/2` would answer a direct Erlang call with the send. It saves less than another percent of the library. It lost because such a call took about 340 ns instead of 22 in a prototype (commit e628a882), Dialyzer and Xref would report it, and actor call sites compiled before would get slower.

### Spawn: pass only the class

The call site would follow a class that moves to another module without being compiled again. It costs 11 reductions more per spawn, and today's call sites do not do it either.

### Ship in one release

Simpler, and enough if modules only ever move forward together with the runtime. But a running node could not load a module from the next compiler, and the owner's rule says hot loading always works.

## Steelman Analysis

**For B:**
- **Operator:** "It is tested, the bugs are fixed, and nobody outside sees the difference. You are changing how every object in my system is made."
- **Newcomer:** "`new` already works for every class I write."

**For C:**
- **Smalltalk purist:** "`basicNew` and `new` are two ideas. Give them two names, and nobody has to know that `Value` is sealed to understand the code."
- **Language designer:** "You rely on a seal. The day someone removes it, the old confusion is back."

**For D and E:**
- **Smalltalk purist:** "A class knows its slots. Allocating from its description is what the VM does in Smalltalk. No module should need a special function."
- **Language designer:** "If the thin functions are only for old callers, you will keep them forever. Remove them once and be done."

**Tension.** The purist wants two names, or no functions at all; the BEAM developer wants the functions that callers use to stay. The BEAM side wins here because hot loading and speed are rules. The designer's point is real: a test has to hold that `Value new` and `new:` stay sealed. The operator's point is why this waits until after 0.10.0. What decides against B is that its bugs come from the design: seven reports have one cause.

## Consequences

### Positive
- One rule for what `new` does, on every route. The seven reports above cannot come back.
- A `class new` can use `self` and `super` like any class method.
- Classes compiled before get the correct look-up too.
- Literal `Foo new: #{…}` takes about half the time.
- Error texts and start logic for actors live in one place.
- `module_abi` becomes a range, so later changes need not break hot loading.

### Negative
- Two releases instead of one.
- While modules with 7 are accepted, the runtime functions they call must stay: `class_self_new/3`, `class_self_new_declared/3`, `new_declared/4`, `class_self_spawn*`, `resolve_is_abstract_or_raise/2`, `safe_spawn*`. The deciding *rules* go; the *entry points* do not. A test has to pin that list.
- The design relies on `Value new` and `new:` being sealed. Opening them later means alternative C.
- The name `new/0` still has two bodies, depending on the class. Only Erlang callers can meet the second one.
- A direct Erlang call still ignores an inherited constructor.
- `new` still has direct paths of its own for speed. It is free of special rules, not of special treatment.

### Neutral
- `Foo new` where `Foo` is a plain `Object` class stays a compile error, and `Value new` stays sealed.
- Keyword constructors (`Point x: 1 y: 2`) are unchanged.

## Implementation

Sizes are S, M, L as used for issues. Every step passes the full test suites by itself.

**Step 0 (S): prove the riskiest part first.** On a branch, one `Value` and one actor through the real compiler and runtime: the guard key is given out by the look-up of §2 and taken back on a reload and on an extension. Stop here if `benchmarks/constructors` shows a literal row slower than main.

**Release N, runtime** (after BT-6714's change to `module_abi`)
1. (M) `spawn_instance/4`, the shared check-and-merge, one raising function. The ABI range, in the loader and in `release/upgrade.rs`.
2. (M) All look-ups of `new` through the one rule. Places that read or probe a module's constructor today and have to change: `beamtalk_class_dispatch`, `beamtalk_class_shadow_flags:static_call_ref/4`, `beamtalk_class_instantiation` (among them `compute_is_constructible`, which knows actors by an exported `spawn/0`), `beamtalk_class_dispatch_caller:module_gone/2`, `beamtalk_value_shape`, `beamtalk_shape_migration`, `beamtalk_test_case`. A line in `just lint-banned-patterns` then keeps direct calls and probes of a module's `new` to one runtime module. This step fixes BT-6859 by itself.

**Release N+1, compiler**

3. (S) Thin spawn functions: `gen_server/spawn.rs`, `native_facade.rs`, `actor_codegen.rs`.
4. (M) `new/0` always generated, thin `new/1`, the guard for literal `new:`, `MODULE_ABI` 8: `value_type_codegen`, `dispatch_codegen/class_send.rs`, `class_meta.rs`.
5. (S) Delete the rules that nothing reads any more: `inherits_user_class_new`, `chain_has_user_new1`, `has_class_new_in_chain`, the `instantiate` kind of `beamtalk_class_constructor`. `defines_user_class_new0` and the compiler's chain query stay for the `Object` error.

Conditions for steps 2 and 4:
- every bug above has a test on every route: literal, variable, `self`, `super`, `perform:`, from Erlang;
- `Queue new: #{}`, `Integer new: #{}` and `Dictionary new:` answer or raise what they do today, on modules from before and after the change;
- a supervised child whose factory answers `SomeNativeActor spawn` is restarted after a crash, with the class written literally and in a variable;
- the mixes of §5 are tested with modules built by the previous release, among them an abstract parent, a parent in the standard library, a keyword constructor, a `native:` actor, and a class with its own `class new`;
- `benchmarks/constructors`, with rows for `self new`, `self new:` and keyword constructors added, shows no row slower than before, and the reductions of known-class sends are no higher, apart from the one for `spawn`.

## Migration Path

No source has to change. Erlang code can stay as it is; `beamtalk_native_api:send/3` is still the better call, because it sees inherited constructors.

One behaviour changes. A `native:` actor started with a literal class, outside a supervised child's factory, is linked to the caller today and will not be: it no longer dies with the process that started it. This follows from the owner's decision for BT-6706, which was about started actors in general and did not name this case, and from the language reference, which already says it for both. ADR 0167 §3 did it for a class held in a variable. BT-7047 is to fix the literal case on its own; if it lands first, nothing changes here.

## Open Questions for the Owner

1. **One ordinary look-up for `new` (A), rather than fixing today's design (B)?** Recommended: yes. Seven reports have one cause, and one of the linked issues is still open.
2. **Without a separately named allocator, although BT-7018 proposes one?** Recommended: yes, leave it out, as long as `Value new` and `new:` stay sealed. It fixes nothing more, and new call sites would be slow on classes compiled before. If you expect to open `Value new`, choose C now.
3. **Two releases, with `module_abi` as a range?** Recommended: yes. It is the only way found here in which a running node can also load modules from the next compiler. One release is simpler, but then such a module is refused.
4. **May `spawn` with a literal class cost one reduction more (119 instead of 118)?** Recommended: yes. No time difference could be measured. If not, the call site calls the runtime function directly, at 118, and the thin function stays for Erlang.
5. **Before or after stage 3 of ADR 0167 (BT-6716)?** Recommended: independent, but better before. It removes the rules for `new` that stage 3 would otherwise have to handle.

## References
- Related issues: BT-7018; BT-4029, BT-4479, BT-4588, BT-4738, BT-7015, BT-6859; BT-5986, BT-6058; BT-6706, BT-6714, BT-6716, BT-7047
- Related ADRs: ADR 0013, ADR 0125, ADR 0129 §6, ADR 0153, ADR 0166 §6a, ADR 0167 §4
- Measurements and prototype: `benchmarks/constructors/`
