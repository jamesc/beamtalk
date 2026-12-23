# ADR 0170: Constructors as Ordinary Class Methods over an Allocator, and One Spawn Function

## Status
Proposed (2026-12-23), BT-7018. To be built after 0.10.0. Not to be merged before the owner has decided the [open questions](#open-questions-for-the-owner).

Would amend ADR 0013 (how `new` compiles) and ADR 0167 §4 (the special case for `new` / `new:`).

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
- `Value` seals `new` and `new:`, and a plain `Object` class cannot be instantiated (ADR 0129 §6). So a class that defines its own `new` never needs the allocator: it makes its instance another way, as `Announcer` does.
- The state to design for is the one after BT-6714: a class has no process. `spawn` runs in the caller, and only a constructor that is not proven safe runs in the class's constructor owner (ADR 0167 §4).

## Decision

### 1. An allocator with a name of its own

For each class that can have instances, or whose subclasses can, the compiler generates `'__allocate'/0`. It answers the instance with its declared defaults: the body that `new/0` has today. It never means "send `new`", and it checks nothing. The allocator of a user `Value`'s subclass calls its parent's allocator and adds its own fields.

- Its arity is 0, so no instance method can collide with it. Those take at least `Self`.
- What `new/1` does (check the arguments against the fields, merge) moves to one runtime function that takes the class, the defaults and the arguments.
- It is not a message. Beamtalk code sees no new selector. `Value new` and `new:` keep their bodies `@intrinsic basicNew` and `@intrinsic basicNewWith`, which now mean "the receiver's allocator" and "the allocator, then check and merge".
- The few classes with another shape keep it, moved to where it belongs. `Dictionary` gets a `class new:` of its own, as `List`, `Set`, `Tuple` and `Array` have. `Integer` and the other primitives, and opaque `native:` classes, get no allocator, and the runtime raises. The native error keeps its hint with the real constructors, which moves into the class's metadata.

### 2. `new` and `new:` are found like any class method

A send of `new` or `new:` uses the one class-side look-up: the class's own method, an extension, a run-time method, or an inherited one. A method that is found is called with the class as `self`. Nothing asks "is this the user's `new` or the generated one?" any more.

When the look-up finds nothing, a class made with `ClassBuilder` gets its generic instance, and a plain `Object` class in a variable answers what it answers today. That is one rule at the end of the look-up, not one per route.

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

### 3. Known classes are still built directly

The ordinary route alone would make `Foo new` about 13 times slower for a literal class and about twice as slow for a class in a variable (see [Measurements](#measurements)). So the direct paths stay, but all of them ask the look-up one question:

> Does `new` sent to this class end at `Value`'s own method, is the class not abstract, and does its module have an allocator?

Because `Value` seals `new`, this needs no published fact about user constructors, only the name of the class that the look-up ended at.

- **Literal class.** The call site keeps today's shape: one read of the class's call map, then a direct call. Its key names the allocator: `{Module, '__allocate', Tag}`. The runtime puts the key there when the answer is yes, and it goes when any class in the chain changes, as for every other class method.
- **Literal class, `new:`.** Gets the same guard, then the shared check-and-merge. Today it always takes the slow route.
- **Class in a variable.** Keeps today's one memo per class and selector, filled from the question above.
- **`self new` and `self new:`** keep their direct paths (BT-5986), and `self new:` keeps skipping the check when the compiler has proved the keys (BT-6058). Their verdicts come from the same question.

The compiler keeps its own query "does a class in this chain define `new`?" for the error on `Foo new` where `Foo` is a plain `Object` class. The runtime's versions of it go.

### 4. One function starts an actor

`beamtalk_actor_start:spawn_instance(Class, Module, Args, Variant)` holds the argument check, the start, the wrapping and the error translation, once. `Variant` is `plain`, `monitored` or `monitored_async`. Supervisors already work this way: `beamtalk_supervisor:class_start/4` is their one entry, and nothing changes for them.

An actor module keeps its `spawn*` functions, each one a single call:

```erlang
spawn() -> beamtalk_actor_start:spawn_instance('Counter', 'bt@app@counter', #{}, plain).
```

- `Counter spawn` with a literal class compiles as today, to a call of that function.
- An abstract actor's functions call one raising function instead, so the normal path pays for no check. The dynamic route checks for abstract as today.
- A `native:` actor uses the same entry, which knows about backing modules. Its monitored forms raise from there.
- `new/0,1` of an actor become one call to a runtime function that raises.

### 5. Erlang callers

The documented way stays the send:

```erlang
{ok, Counter} = beamtalk_native_api:class_named('Counter'),
Actor = beamtalk_native_api:send(Counter, spawn, []).
```

`'bt@app@point':new()`, `new(Map)`, `'bt@app@counter':spawn()` and `spawn(Map)` **keep working, at the same speed**, and Dialyzer, Xref and stack traces still see a real function. They are thin:

| Function | Body after the change |
|---|---|
| `new/0` | the module's allocator; for a class with its own `class new`, that method with the class as `self` |
| `new/1` | the shared check-and-merge over the allocator; not generated if the class has an instance method `new` |
| `spawn*` | one call to `spawn_instance` |

This is what they mean today, limits included: `sub:new()` from Erlang does not see a constructor that `Sub` only inherits. What changes is that **no Beamtalk send depends on them any more**. They exist for Erlang code and for modules compiled before the change.

### 6. Modules from before the change

| Module | Runtime | Result |
|---|---|---|
| before | after | works, at the same speed. `Foo new` sites keep their key `{Module, new, Tag}`, given out on the answer of §3 while the module exports `new/0`. A subclass that collects its parent's defaults with `Parent:new()` gets the allocator, also when the parent is abstract |
| after | after | works |
| after, with a parent from before | after | works. The subclass asks the parent for `'__allocate'/0`. The parent's `'$handle_undefined_function'/2`, which every class module has (ADR 0166 §6a), answers with its `new/0` |
| after | before | the module calls runtime functions that do not exist there. See below |

A module from a newer compiler in an older running node is the hard direction. The proposal is to **ship in two releases**:

1. **Release N** has the runtime side only: `spawn_instance`, the shared check-and-merge, the answer for `'__allocate'`, and a `module_abi` check that accepts **6 and 7**. The compiler still emits today's modules, with 6.
2. **Release N+1** has the compiler side and emits 7.

Then neighbouring releases load each other's modules in both directions. A runtime older than N refuses a module with 7 with a clear `abi_mismatch`, by the check it has now, and keeps the running class. Without the new number it would accept the module, and `spawn` would fail with `undef`.

An exact 7 would make the new runtime refuse every existing module, so the check becomes a range. The compiler, the runtime and the upgrade check of `beamtalk release` take it from one place, with a test that the values agree, as there is for the number today. A `beamtalk release` upgrade restarts the node (ADR 0125 §2), so there runtime and modules change together.

### Fit with ADR 0167 §4 and stage 3

- **§4 stays, with one rule less.** `new` becomes a class method like `startLink`: the owner is needed when the method found is not proven safe. The separate `instantiate` kind goes. The proof for `new` moves from `direct_constructors` to the list that the other constructors use. The allocator runs in the caller, as the generated `new/0` does now, field defaults that run code included, and keeps its development check.
- **More constructors can be proven.** `new` is left out of two of the proven shapes only because its direct path has no `self`. That reason goes away.
- **Stage 3 (BT-6716) is not decided here and does not block this.** If owners go, `needs_owner` and the owner module are deleted, and nothing about `new` is left to change. If they stay, `new` follows the same rule as the others. The call counts that stage 3 waits for do not change: they count user-written constructors either way.

## Measurements

Main at 9523db2c, OTP 28.5, 4 virtual CPUs on a shared host, release-speed build. Scripts and method: `benchmarks/constructors/README.md`. "Proposed" is a prototype: today's generated code, rewritten, with the runtime functions in a bench module.

Time per send, median over 5 code layouts of 7 rounds. Reductions do not vary between runs; times do.

| Send | Today, ns (range over layouts) | Proposed, ns | Today, reductions | Proposed, reductions |
|---|--:|--:|--:|--:|
| `Foo new`, literal class | 31 (24-39) | 21 (16-26) | 3 | 3 |
| `Foo new: #{…}`, literal class | 325 (279-479) | **137** (122-191) | 58 | 33 |
| `Foo new`, class in a variable | 226 (182-283) | not measured, same steps (§3) | 26 | - |
| `Foo new: #{…}`, class in a variable | 345 (285-391) | not measured, same steps (§3) | 56 | - |
| `'bt@app@point':new()` from Erlang, best of 7 | 27 | 23 | - | - |

Both columns of the first row do the same work, so its difference is not a gain to count on.

What the ordinary route costs **without** the direct paths of §3:

| Send | Today, ns | Ordinary class method only, ns |
|---|--:|--:|
| `Foo new`, literal class | 31 | 457 |
| `Foo new`, class in a variable | 226 | 493 |
| `Foo new: #{…}`, class in a variable | 345 | 615 |

**Spawn.** Starting and stopping an actor took 7 to 10 µs. Differences of up to 7% appeared between two runs of the *same* code, and the order of the variants changed from run to run. So no time difference between the variants can be claimed. Reductions are exact:

| `Counter spawn stop`, literal class | Reductions |
|---|--:|
| today | 118 |
| thin `spawn/0` (proposed) | 119 |
| call site calls the runtime function with class and module | 118 |
| call site passes only the class; module and abstract flag are looked up | 129 |

For comparison, today's spawn with the class in a variable takes 262.

**Compiled standard library**: 137 modules, 12 with spawn functions (7 actor classes, and 5 protocols that have no use for them).

| | Today | Thin (proposed) | None, not even for Erlang |
|---|--:|--:|--:|
| All `.beam` files, bytes | 3 766 128 | −0.6% | −1.2% |
| BEAM code in them, bytes | 411 236 | −2.7% | −5.3% |
| The 12 modules, `.beam`, bytes | 363 576 | −4.1% | −5.7% |
| The 12 modules, BEAM code, bytes | 59 992 | −16% | −21% |

A small actor (one field, one method) goes from 12 092 to 10 724 bytes. Core Erlang to BEAM on one core took 6.2 to 7.6 s and got 3% faster in one run (with no functions) and 8% in another (thin). That is too noisy for a figure; it did not get slower. The time that the Beamtalk compiler itself saves was not measured. **Size and compile time are not reasons for this decision.**

**Compatibility**, 14 sends and calls per mix (`compat.sh`). Today's runtime here has the new runtime functions beside it, as release N would.

| Mix | With today's runtime | With `'__allocate'` answered for old modules |
|---|---|---|
| Everything compiled before | all right | all right |
| Classes after the change, callers before | all right | all right |
| Only a parent class after | all right | all right |
| Only a subclass after | the subclass's `new` fails with `undef` | all right |
| New call sites, classes put back to before | all right | all right |

**What this does not show.** The prototype puts the guard key of the literal rows in place by hand, so giving it out and taking it back on a reload is not shown. The mixes cover plain `Value` classes and one actor, not abstract parents, `native:` classes, a class with its own `class new`, or the `module_abi` range. `self new` was not measured. All of these are conditions in [Implementation](#implementation).

## Prior Art

- **Smalltalk.** The split is Smalltalk's own. In Pharo `new` is `^ self basicNew initialize`, and `basicNew` allocates and is [not meant to be overridden](https://scg.unibe.ch/download/lectures/sma/SMA-03-Metaclasses-Gt.pdf). We take the split. We do not take `initialize`, because a `Value` is immutable and its defaults are declared with its fields. We do not make `basicNew` a message either, because no class that may override `new` has anything to allocate.
- **Ruby** separates `allocate` from `new`, as messages. Extension authors [often have to block `allocate`](https://bugs.ruby-lang.org/issues/21963) for native types, which is a reason to keep ours private.
- **Newspeak.** A class header [names its own factory message](https://mzimmerm.github.io/2023/10/newspeak-a-few-notes). Beamtalk's keyword constructors play that part. Removing `new` would be a different language.
- **Elixir** generates `__struct__/0` and `/1` per struct and keeps [construction from a run-time value](https://elixir.hexdocs.pm/structs.html) in one library function, `Kernel.struct/2`. That is the shape of §1: a small generated function under a reserved name, everything else shared.
- **Erlang/OTP** starts every process of a kind through one function that takes the module (`gen_server:start_link/3`), and modules usually export a thin `start_link` over it. §4 is that. The manual [discourages `$handle_undefined_function`](https://www.erlang.org/doc/apps/kernel/error_handler.md) in ordinary code and says that Dialyzer and Xref do not support it. That is why §5 keeps real functions.

## User Impact

- **Newcomer:** nothing to learn. `Point new` and `Counter spawn` answer what they did. A `class new` that calls `super new` works instead of failing with an internal error.
- **Smalltalk developer:** `class new` is overridden and inherited like any method. They may miss `basicNew`; `Value new` stays sealed, with the error that proposes a constructor of another name.
- **Erlang developer:** existing calls work as before. In a stack trace a failed spawn has one more runtime function; the error still names the class.
- **Operator:** modules load across neighbouring releases in both directions. A module that is too new for a node is refused with a clear error.
- **Tools:** `new` and `spawn` have one meaning and one source, so there is less to special-case in completion and senders. The names in a compiled module do not change, apart from the new `'__allocate'/0`.

## Alternatives Considered

What each does to the bugs. "Fixed" means a rule was added for that route; "cannot happen" means there is no second meaning to confuse.

| Bug | A: allocator (proposed) | B: today, bugs fixed | C: `new/0` is only the allocator |
|---|---|---|---|
| BT-4029 | cannot happen: every constructor gets its class | fixed | cannot happen |
| BT-4479 | cannot happen: one look-up | fixed by a fact and a chain walk | cannot happen |
| BT-4588 | cannot happen: extensions are in the look-up | fixed by a rule for extensions | cannot happen |
| BT-4738 | cannot happen: `self new` asks the same look-up | fixed by a second rule for `self` | cannot happen |
| BT-7015 | cannot happen: the method is called with its class | fixed by passing the class object (PR #7134) | cannot happen |
| BT-6859 | cannot happen: run-time methods are in the look-up | open, needs one more rule | cannot happen |
| Instance method `new` | cannot happen: no send uses `new/1` | open, needs its own fix | stays, unless `new/1` goes too |

### B: keep today's design and fix the bugs

Cheapest now, no compatibility work. Five of the bugs are fixed or have a fix in review. But each fix added a rule, and the next route or source of methods needs its own again: BT-4738 is BT-4479 on another route, and BT-6859 is still open. Literal `new:` would keep its slow route, unless it gets a guard of its own.

### C: keep the name `new/0`, but only as the allocator

`new/0` becomes the allocator, and every message `new` goes through the look-up. This is A with one function less, at the same speed. But then `'bt@app@job_events':new()`, from Erlang and from modules compiled before, silently skips the user's constructor and answers an empty instance. To avoid that, `new/0` must sometimes be the user's method, and then the runtime has to ask again which one it is.

### D: no generated function, defaults kept as data

The runtime builds instances from the field table, as for a `ClassBuilder` class. Nothing is generated. But a default can be any expression, so such classes still need generated code, and there would be two mechanisms. A literal `Foo new` is one constant map today, at 3 reductions. Not measured.

### E: no `new` or `spawn` function in modules at all

This was the first version of this ADR (its prototype is at commit e628a882 of PR branch `claude/bt-7018-constructor-adr`). `'$handle_undefined_function'/2` would answer `my_class:new()` with the send. It saves about another half percent of the library. It lost because such a call took 339 ns instead of 22, Dialyzer and Xref report it, call sites compiled before get slower, and today's runtime loads such a module without complaint and then builds instances **without their fields**. It would also have made `Parent:new()` raise for an abstract parent, which breaks subclasses compiled before.

### Spawn: pass only the class

The call site would follow a class that moves to another module without being compiled again. It costs 11 reductions more per spawn, and today's call sites do not do it either.

### Ship in one release

Simpler, and enough if modules only ever move forward together with the runtime. But a running node could not load a module from the next compiler, and the owner's rule says hot loading always works.

## Steelman Analysis

**For B:**
- **Operator:** "It is tested, the bugs are fixed, and nobody outside sees the difference. You are changing how every object in my system is made."
- **Newcomer:** "`new` already works for every class I write."

**For C:**
- **Language designer:** "One function fewer. If a class wants its constructor to run, send `new`; calling the module directly was never documented."

**For D and E:**
- **Smalltalk purist:** "A class knows its slots. Allocating from its description is what the VM does in Smalltalk. No module should need a special function."
- **Language designer:** "If the thin functions are only for old callers, you will keep them forever. Remove them once and be done."

**For a public `basicNew`:**
- **Smalltalk purist:** "You have the split now, so let me use it."

**Tension.** The BEAM developer wants real functions, the purist wants none. The BEAM side wins here because hot loading and speed are rules. The operator's point is why this waits until after 0.10.0. What decides against B is that its bugs come from the design: seven reports have one cause.

## Consequences

### Positive
- One rule for what `new` does, on every route. The seven reports above cannot come back.
- A `class new` can use `self` and `super` like any class method.
- Literal `Foo new: #{…}` takes less than half the time.
- Error texts and start logic for actors live in one place.
- `module_abi` becomes a range, so later changes need not break hot loading.

### Negative
- Two releases instead of one.
- While modules with 6 are accepted, the runtime functions they call must stay: `class_self_new/3`, `class_self_new_declared/3`, `new_declared/4`, `class_self_spawn*`, `resolve_is_abstract_or_raise/2`, `safe_spawn*`. The deciding *rules* go; the *entry points* do not. A test has to pin that list.
- Three generated functions per value class remain, now `'__allocate'/0`, `new/0` and `new/1`. The gain is in clarity, not in size.
- A direct Erlang call still ignores an inherited constructor.
- `new` still has direct paths of its own for speed. It is free of special rules, not of special treatment.

### Neutral
- `Foo new` where `Foo` is a plain `Object` class stays a compile error, and `Value new` stays sealed.
- Keyword constructors (`Point x: 1 y: 2`) are unchanged; they use the allocator where they used `new/0`.
- One result changes: `Foo new: #{…}` where `Foo` or an ancestor defines `class new` but no `new:`. Today it runs the user's `new` and merges into its result. After the change it does what §2 says for a class without a `new:`.

## Implementation

Sizes are S, M, L as used for issues. Every step passes the full test suites by itself.

**Step 0 (S): prove the riskiest part first.** On a branch, one `Value` and one actor through the real compiler and runtime: the guard key is given out by the look-up of §3 and taken back on a reload and on an extension. Stop here if `benchmarks/constructors` shows a literal row slower than main.

**Release N, runtime**
1. (M) `spawn_instance/4`, the shared check-and-merge, one raising function. `'__allocate'` answered for old modules. The ABI range, in the loader and in `release/upgrade.rs`.
2. (M) All look-ups of `new` through the one rule. Places that read or probe a module's constructor today and have to change: `beamtalk_class_dispatch`, `beamtalk_class_shadow_flags:static_call_ref/4`, `beamtalk_class_instantiation` (among them `compute_is_constructible`, which knows actors by an exported `spawn/0`), `beamtalk_class_dispatch_caller:module_gone/2`, `beamtalk_value_shape`, `beamtalk_shape_migration`, `beamtalk_test_case`. A line in `just lint-banned-patterns` then keeps `Module:new()` and `function_exported(_, new, _)` out of the runtime.

**Release N+1, compiler**

3. (S) Thin spawn functions: `gen_server/spawn.rs`, `native_facade.rs`, `actor_codegen.rs`.
4. (M) `'__allocate'/0`, thin `new/0,1`, the new guard key, the guard for literal `new:`, `Dictionary class new:`, `MODULE_ABI` 7: `value_type_codegen`, `dispatch_codegen/class_send.rs`, `class_meta.rs`.
5. (S) Delete the rules that nothing reads any more: `inherits_user_class_new`, `chain_has_user_new1`, `has_class_new_in_chain`, the `instantiate` kind of `beamtalk_class_constructor`. `defines_user_class_new0` and the compiler's chain query stay for the `Object` error.

Conditions for step 4:
- every bug above has a test on every route: literal, variable, `self`, `super`, `perform:`, from Erlang;
- the mixes of §6 are tested with modules built by the previous release, among them an abstract parent, a parent in the standard library, a keyword constructor, a `native:` actor, and a class with its own `class new`;
- `benchmarks/constructors`, with rows for `self new`, `self new:` and keyword constructors added, shows no row slower than before, and the reductions of known-class sends are no higher, apart from the one for `spawn`.

## Migration Path

No source has to change, except where the result named under Neutral matters: a class that relies on `Foo new: #{…}` running its own `class new` should define `class new:`. Erlang code can stay as it is; `beamtalk_native_api:send/3` is still the better call, because it sees inherited constructors.

A `native:` actor started with a literal class is no longer linked to the caller, if question 6 is accepted.

## Open Questions for the Owner

1. **A separate allocator (A), rather than fixing today's design (B)?** Recommended: yes. Seven reports have one cause, and one of them is still open.
2. **Should thin `new` and `spawn` functions stay in the modules for Erlang callers and old modules?** Recommended: yes. Without them, direct calls get about 15 times slower and old call sites slow down. The price is about 0.5% of the library's size.
3. **Two releases, with `module_abi` as a range?** Recommended: yes. It is the only way found here in which a running node can also load modules from the next compiler. One release is simpler, but then such a module is refused.
4. **May `spawn` with a literal class cost one reduction more (119 instead of 118)?** Recommended: yes. The time could not be measured. If not, the call site calls the runtime function directly, at 118, and the thin function stays for Erlang.
5. **Should `basicNew` become a message, as in Smalltalk?** Recommended: no. `Value new` is sealed and plain `Object` classes have no instances (ADR 0129 §6), so no constructor could use it.
6. **Should `spawn` of a `native:` actor link to the caller?** Today a literal class links and a class in a variable does not. Recommended: never link, as for other actors. A supervisor is the way to tie an actor's life to something else.
7. **Before or after stage 3 of ADR 0167 (BT-6716)?** Recommended: independent, but better before. It removes the rules for `new` that stage 3 would otherwise have to handle.

## References
- Related issues: BT-7018; BT-4029, BT-4479, BT-4588, BT-4738, BT-7015, BT-6859; BT-5986, BT-6058; BT-6714, BT-6716
- Related ADRs: ADR 0013, ADR 0125, ADR 0129 §6, ADR 0153, ADR 0166 §6a, ADR 0167 §4
- Measurements and prototype: `benchmarks/constructors/`
