# ADR 0170: Constructors as Ordinary Class Methods over an Allocator, and One Spawn Function

## Status
Proposed (2026-12-23), BT-7018. To be built after 0.10.0. Not to be merged before the owner has decided the [open questions](#open-questions-for-the-owner).

Would amend ADR 0013 (how `new` compiles) and ADR 0167 §4 (the special case for `new` / `new:`).

## Context

### One name, two jobs

An ordinary class method `foo` compiles to `class_foo(ClassSelf, …)`. `new` and `new:` are different. Every value or object module gets a generated `new/0` and `new/1`, which take no class argument. The one name `new` then stands for two things:

- **allocating**: build the instance map with its declared defaults;
- **the message**: what the class answers to `new`, which a class may define itself, inherit, get from an extension, or get at run time from a `ClassBuilder`.

Because every class has its own generated `new/0`, an ordinary look-up would always stop there and never see an inherited constructor. So the compiler and the runtime carry extra facts to tell the two apart: `defines_user_class_new0`, `defines_user_class_new1`, `inherits_user_class_new`, `chain_has_user_new1`, `has_class_new_in_chain`, `direct_constructors`, with separate rules for `new` and `new:` and for each route (literal class, class in a variable, `self new`). Each bug below is one route where a rule was missing.

| Bug | What went wrong |
|---|---|
| BT-4029 | `self new` in a class method that was called directly: the function had no class to work with |
| BT-4479 | `Sub new` ignored a `class new` inherited from a user class |
| BT-4588 | `new` / `new:` ignored a constructor added to an ancestor by an extension |
| BT-4738 | `self new` skipped an inherited `class new`, after BT-4479 had fixed `Sub new` |
| BT-7015 | A class's own `class new` that sends to `self` fails: the generated `new/0` passes `undefined` as self (PR #7134) |
| BT-6859 (open) | A `new:` added to a superclass at run time is not found by a subclass |
| Found while writing this | An instance method named `new` compiles to `new/1`, the name of the generated `new:`. `InstNew new` then answers an instance with an unassigned field, and `InstNew new: #{#x => 5}` answers what the instance method answers |

The last one, on main:

```beamtalk
Value subclass: InstNew
  field: x :: Integer = 0
  new -> Integer => 42
```

```
InstNew new                  // answers InstNew(x: <unassigned>), should be InstNew(x: 0)
InstNew new: #{#x => 5}      // answers 42, should be InstNew(x: 5)
```

### Spawn wrappers

`spawn` is a method in `actor.bt`, but each actor module also gets `spawn/0,1`, `spawn_monitored/0,1`, `spawn_monitored_async/0,1`, and a `new/0,1` that only raise. The bodies differ between actors in two atoms, the class and the module. All they do is call `beamtalk_actor:safe_spawn*`, wrap the pid, and translate a start failure. `actor.bt` also defines the raising `new` and `new:`, and the two texts are kept in step by hand.

### What limits the solution

- **Hot code loading always works, in a release too.** This is the owner's rule, not something to trade.
- **A send to a known class must not get slower.**
- The state to design for is the one after BT-6714: a class has no process. `spawn` runs in the caller, and only a constructor that is not proven safe runs in the class's constructor owner (ADR 0167 §4).

## Decision

### 1. An allocator with a name of its own

The compiler generates one function per class that can have instances: `'__allocate'/0`. It answers the instance with its declared defaults, exactly the body of today's `new/0`. It is never overridden and never means "send `new`". A subclass of a user `Value` calls its parent's allocator and adds its own fields, as `new/0` does now.

- The arity is 0, so no instance method can collide with it: those take at least `Self`.
- `new/0`, `new/1` and `'__new_unchecked'/1` are no longer generated. What `new/1` does (check the arguments against the fields, merge) moves to one runtime function that takes the class, the defaults and the arguments.
- A class that cannot have instances (`Integer`, an opaque `native:` class) gets no allocator. The runtime raises one structured error for all of them.
- An abstract class keeps an allocator, because its subclasses call it. `basicNew` checks for abstract.

### 2. `new` and `new:` are ordinary class methods

`basicNew` and `basicNew:` are the messages for the allocator, defined once on `Object`'s class side. `new` and `new:` are normal methods over them:

```beamtalk
// object.bt
class sealed basicNew -> Self => @intrinsic basicNew
class sealed basicNew: initArgs :: Object -> Self => @intrinsic basicNewWith
class new -> Self => self basicNew
class new: initArgs :: Object -> Self => self basicNew: initArgs

// value.bt: still sealed, as today
class sealed new -> Self => self basicNew
class sealed new: initArgs :: Object -> Self => self basicNew: initArgs
```

`Actor` keeps its `new` and `new:`, which raise, and there `basicNew` raises too.

What a class answers to `new` is now what the one class-side look-up finds: its own method, an extension, a run-time method, or an inherited one. Nothing asks "is this the user's `new` or the generated one?" any more, so the facts listed above can go.

What a user writes gets simpler, because `super new` and `self basicNew` both work (today the first fails with an internal error and the second with "does not understand"):

```beamtalk
Object subclass: Ticket
  class new -> Self =>
    TicketLog recordNew: self
    super new

Ticket subclass: UrgentTicket
```

```
> UrgentTicket new
// runs Ticket's `new` with self = UrgentTicket, answers an UrgentTicket
> Counter new
// instantiation_error: Use spawn instead
> Integer basicNew
// instantiation_error: Integer has no instances to create
```

### 3. Known classes are still built directly

The ordinary route alone would make `Foo new` about 13 times slower for a literal class and about twice as slow for a class in a variable (see [Measurements](#measurements)). So the direct paths stay, but both ask **the ordinary look-up**, and only one question: *does `new` sent to this class end at a method that is just the allocator?*

- **Literal class.** The call site keeps today's shape: one read of the class's call map, then a direct call. Its key names the allocator: `{Module, '__allocate', Tag}`. The runtime puts the key there only when the look-up answers yes, and removes it when any class in the chain changes, as for every other class method.
- **Literal class, `new:`.** Gets the same guard and then the shared check-and-merge function. Today it always takes the slow route.
- **Class in a variable.** Keeps today's one memo per class and selector. What fills it is the look-up, not the special facts.
- **A class with its own `class new`** is called as any class method, with the class as `self`.

### 4. One function starts an actor

`beamtalk_actor_start:spawn_instance(Class, Module, Variant, Args)` replaces all generated `spawn*` functions. `Variant` is `plain`, `monitored` or `monitored_async`. It holds the argument check, the start, the wrapping and the error translation, once.

- `Counter spawn` with a literal class calls it with the class **and the module**. Passing only the class and finding the module at run time cost about 5% more per spawn, above the noise.
- A class in a variable goes through `beamtalk_class_dispatch_caller:spawn_actor/4`, which checks for a removal in progress and finds the module, and then calls the same function.
- A `native:` actor uses it too; `safe_spawn` already knows about backing modules. Its monitored forms raise from here.
- Supervisor classes are not touched. They already have what this section proposes: one runtime entry, `beamtalk_supervisor:class_start/4`, that takes the class, the module and the selector.
- An actor module keeps what OTP calls: `start_link/1,2`, `init/1` and the other callbacks.
- Hot loading is unaffected: the module is an atom, and `gen_server` calls its current code.

### 5. Erlang callers

The documented way to construct from Erlang stays the send:

```erlang
{ok, Counter} = beamtalk_native_api:class_named('Counter'),
Actor = beamtalk_native_api:send(Counter, spawn, []).
```

Code that calls `'bt@app@point':new()` or `'bt@app@counter':spawn()` **keeps working**. Every class module already exports `'$handle_undefined_function'/2` (ADR 0166 §6a). The runtime function behind it learns ten more names and arities: `new/0,1`, `spawn/0,1`, the monitored forms, `'__new_unchecked'/1`, and `'__allocate'/0`. It answers each with the ordinary send, or with the allocator for the last two. Old modules have the hook too, so a new subclass can ask an old parent for its allocator. Two things change for such code:

- `my_class:new()` now honours a constructor that the class inherits. Today it does not.
- It costs about 340-410 ns instead of 20-30 ns, and Dialyzer and Xref report an unknown function, because neither knows this hook.

`erlang:function_exported(M, new, 0)` becomes `false`.

### 6. Modules from before the change

`module_abi` goes from 6 to 7, and **the runtime accepts 6 and 7**. Today it accepts exactly one number.

| Module | Runtime | Result |
|---|---|---|
| before (6) | before | as today |
| before (6) | after | works. Its call sites find no `new` key and take the ordinary send. Calls it makes to `new/0` or `spawn/0` of a new module go through the hook. An allocation of an old class uses its `new/0`, unless that class has its own `class new` |
| after (7) | after | works |
| after (7) | before | **refused with `abi_mismatch`**, by the check that exists today |

The last row is why the number has to change. In the prototype, today's runtime accepted a module without a generated `new/0` and answered `CbPoint new` with **an instance that has no fields**, and no error. A new subclass of an old class lost only its own field. A refusal keeps the running class as it is.

Why a range: with one exact number, the new runtime would refuse every module compiled before, and hot loading would break. Support for 6 can be dropped when some later change has to raise the lower bound anyway. The compiler and the upgrade check of `beamtalk release` get the same range from one place, with a test that the Rust and Erlang values agree, as `module_abi_matches_the_runtime_header` does for the number today.

Releases ship upgrades that restart the node (ADR 0125 §2), so runtime and modules change together there. Loading a module into a running release follows the table.

### Fit with ADR 0167 §4 and stage 3

- **§4 stays, with one rule less.** `new` becomes a class method like `startLink`: the owner is needed when the method found is not proven safe. The separate `instantiate` kind, with its own rules for `new` and `new:`, goes. The allocator always runs in the caller, as the generated `new/0` does now, field defaults that run code included.
- **More constructors can be proven.** `new` is excluded from two of the proven shapes only because its direct path has no `self`. That reason goes away.
- **Stage 3 (BT-6716) is not decided here and does not block this.** If owners go, `needs_owner` and the owner module are deleted, and nothing about `new` is left to change. If they stay, `new` uses the same rule as the other constructors. Doing this first makes stage 3 smaller, and its call counts then cover user-written constructors only.

## Measurements

Main at 9523db2c, OTP 28.5, 4 virtual CPUs, release-speed build. Scripts and method: `benchmarks/constructors/README.md`. "Proposed" is a prototype: today's generated code, rewritten, with the runtime functions in a bench module.

Time per send, median over 5 code layouts of 9 rounds each. Reductions do not vary.

| Send | Today, ns | Proposed, ns | Today, reductions | Proposed, reductions |
|---|--:|--:|--:|--:|
| `Foo new`, literal class | 30 (second run of the same code: 31) | 22 | 3 | 3 |
| `Foo new: #{…}`, literal class | 291 | **134** | 58 | 33 |
| `Foo new`, class in a variable | 193 | not measured: same steps as today (§3) | 26 | - |
| `Foo new: #{…}`, class in a variable | 299 | not measured: same steps as today (§3) | 56 | - |

What the ordinary route costs **without** the direct paths of §3:

| Send | Today, ns | Ordinary class method only, ns |
|---|--:|--:|
| `Foo new`, literal class | 30 | 407 |
| `Foo new`, class in a variable | 193 | 424 |
| `Foo new: #{…}`, class in a variable | 299 | 552 |

Spawn and stop, literal class, median over 4 layouts of 25 rounds:

| Variant | ns | Range over layouts | Reductions |
|---|--:|--:|--:|
| today | 7359 | 7214-7612 | 118 |
| today, second run of the same code | 7257 | 7221-7680 | 118 |
| one function, class and module passed (proposed) | 7424 | 7271-7878 | 118 |
| one function, class only | 7730 | 7443-8058 | 129 |

With the class in a variable, spawn and stop takes 9066 ns today, against 7080 ns for a literal class in the same run.

Compiled standard library (137 modules, 12 with generated spawn functions: actors, and protocols and `ClassBuilder`, whose spawn functions go as well), generated functions removed:

| | Today | Without them | Change |
|---|--:|--:|--:|
| All `.beam` files, bytes | 3 766 128 | 3 722 608 | −1.2% |
| Machine-independent code in them, bytes | 411 236 | 389 533 | −5.3% |
| The 12 modules with spawn functions, `.beam`, bytes | 363 576 | 342 968 | −5.7% |
| The 12 modules with spawn functions, code, bytes | 59 992 | 47 367 | −21% |
| Core Erlang to BEAM, one core, best of 3 | 7.62 s | 7.41 s | −2.7% |

A small actor (one field, one method) goes from 12 092 to 10 212 bytes, 16% less. The size and compile-time gains are real but small; they are not the reason for this decision. The time the Beamtalk compiler itself saves was not measured.

**Differences below the noise are not claims.** `Foo new` with a literal class runs the same instructions in both columns, and the spawn rows of the same code differ by 100 ns.

**Compatibility**, 14 sends and calls per mix (`compat.sh`):

| Mix | Today's runtime | Runtime with the change |
|---|---|---|
| Everything compiled before | all right | all right |
| Classes after the change, callers before | instances without fields; `spawn` fails with `undef` | all right |
| Only a parent class after the change | parent without fields; subclass fails with `undef` | all right |
| Only a subclass after the change | subclass without its own field | all right |
| New call sites, classes put back to before | all right | all right |

The "runtime with the change" is a patch of three expressions in two runtime modules, plus the bench module. The mixes cover `Value` classes and an actor. They do not cover a class with its own `class new`, a `native:` class or the `module_abi` range; those are the tests that have to come first (see [Implementation](#implementation)).

## Prior Art

- **Smalltalk.** The split is Smalltalk's own: `Behavior>>new` is `^ self basicNew initialize`, and `basicNew` allocates and is [not meant to be overridden](https://scg.unibe.ch/download/lectures/sma/SMA-03-Metaclasses-Gt.pdf). We take the split and the name. We do not take `initialize`: a `Value` is immutable, its defaults are declared with its fields, and an actor's `initialize` runs in its own process.
- **Ruby** separates `allocate` from `new`. It also shows the trap of a public allocator: types that need set-up had to [disable `allocate`](https://bugs.ruby-lang.org/issues/21963) one by one. Ours has less to go wrong, because the allocator always sets every declared default.
- **Newspeak** has [no fixed `new`](https://mzimmerm.github.io/2023/10/newspeak-a-few-notes): a class header names its own factory message. Beamtalk's keyword constructors play that part. Removing `new` altogether is a different language.
- **Elixir** generates `__struct__/0` and `/1` per struct and keeps [construction from a run-time value](https://elixir.hexdocs.pm/structs.html) in one library function, `Kernel.struct/2`. That is the shape of §1: a small generated function under a reserved name, everything else shared.
- **Erlang/OTP** starts every process of a kind through one function that takes the module (`gen_server:start_link/3`). §4 is that. The OTP manual [discourages `$handle_undefined_function`](https://www.erlang.org/doc/apps/kernel/error_handler.md) in ordinary code and says that Dialyzer and Xref do not support it, which is why §5 keeps it for compatibility and not as the documented interface.

## User Impact

- **Newcomer:** nothing to learn. `Point new` and `Counter spawn` answer what they did. A constructor that calls `super new` works.
- **Smalltalk developer:** `new` over `basicNew` is what they expect, and `class new` can be overridden and inherited like any method. `Value new` stays sealed, with the error that proposes a constructor of another name.
- **Erlang developer:** existing calls work, slower and with a Dialyzer warning. In a stack trace, a failed spawn shows one runtime function instead of the actor's `spawn/0`; the error still names the class.
- **Operator:** loading old modules into a new runtime works. Loading a new module into an old runtime is refused with a clear error instead of building broken instances.
- **Tools:** `new` and `basicNew` are visible methods with source, so completion, hover and senders need no synthetic entries for them.

## Alternatives Considered

What each does to the bugs. "Fixed" means a rule was added for that route; "cannot happen" means there is no second meaning to confuse.

| Bug | A: allocator (proposed) | B: today, bugs fixed | C: `new/0` is only the allocator |
|---|---|---|---|
| BT-4029 | cannot happen: every constructor gets its class | fixed | cannot happen |
| BT-4479 | cannot happen: one look-up | fixed by a fact and a chain walk | cannot happen |
| BT-4588 | cannot happen: extensions are in the look-up | fixed by a rule for extensions | cannot happen |
| BT-4738 | cannot happen: `self new` is an ordinary self-send | fixed by a second rule for `self` | cannot happen |
| BT-7015 | cannot happen: no function without a self | fixed by passing the class object (PR #7134) | cannot happen |
| BT-6859 | cannot happen: run-time methods are in the look-up | open, needs one more rule | cannot happen |
| Instance method `new` | cannot happen: no generated `new/1` | open, needs a name change | **stays**, unless `new/1` goes too |

### B: keep today's design and fix the bugs

Cheapest now, no compatibility work. Five of the bugs above are fixed or have a fix in review. But each fix added a rule, and the next route or the next source of methods needs its own again: BT-4738 is BT-4479 on another route, and BT-6859 is still open. It also leaves literal `new:` at 291 ns, unless it gets a guard of its own.

### C: keep the name `new/0`, but only as the allocator

`new/0` becomes the allocator and every message `new` goes through the class-method look-up. This is A without the new name, so it has the same speed. It fails on the outside: `'bt@app@ticket':new()` from Erlang, and from every module compiled before, would silently skip the user's constructor. The name would go on saying one thing and doing another. A's new name turns that into the hook, which does the right thing.

### D: no generated function, defaults kept as data

The runtime builds instances from the field table, as it does for a `ClassBuilder` class. Nothing is generated and nothing needs a name. But a default can be any expression, so classes with such defaults still need generated code, and there would be two mechanisms. A literal `Foo new` is one constant map today, at 3 reductions; a table read and a merge would be slower. Not measured.

### Spawn: keep the wrappers

No change for Erlang callers and a readable `spawn/0` in stack traces. It costs 1 to 2 KB per actor module and keeps error texts in two languages in step by hand.

### Spawn: pass only the class

Follows a class that moves to another module, without recompiling the call site. It costs about 5% per spawn, which breaks the rule for known classes, and today's call sites do not do it either.

## Steelman Analysis

**For B:**
- **Operator:** "It is tested, the bugs are fixed, and nobody has asked for `basicNew`. You are changing how every object in my system is made."
- **BEAM developer:** "`counter:spawn()` is a real function that my tools understand. Your hook is one that the OTP manual tells me not to use."

**For C:**
- **Language designer:** "The same semantics with one name less. Only the look-up was wrong, not the name."

**For D:**
- **Smalltalk purist:** "A class knows its slots. Allocating from its description is what the VM does in Smalltalk, and then no module needs a special function."

**Tension.** The BEAM developer's point has the most weight. It is met half way: calls keep working, but tools warn. The operator's point is why this waits until after 0.10.0. What decides against B is that its bugs come from the design: seven reports have one cause.

## Consequences

### Positive
- One rule for what `new` does, on every route. The seven reports above cannot come back.
- `super new` and `self basicNew` work in a constructor.
- Literal `Foo new: #{…}` takes less than half the time.
- Eight generated functions fewer per actor, and one or two fewer per value class.
- `module_abi` becomes a range, so later changes of this kind need not break hot loading.

### Negative
- Direct Erlang calls to `new` and `spawn` get slower and draw tool warnings.
- The runtime carries support for ABI 6 modules until the lower bound moves.
- `basicNew` is visible, so code can skip a class's own `new`. The result has all defaults, but not what the constructor would have added.
- A class in a variable still needs a memo for speed, so `new` is not free of special treatment, only of special rules.

### Neutral
- `Foo new` where `Foo` is a plain `Object` class stays a compile error. Sent to a variable it answers an instance, as today.
- Keyword constructors (`Point x: 1 y: 2`) are unchanged; they use the allocator where they used `new/0`.
- `new/0,1` in a compiled module were never a documented interface.

## Implementation

Each step passes the full test suites by itself. The runtime comes first, so that no step produces modules the runtime cannot run.

1. **Runtime accepts both.** The allocator calls with fallback to `new/0`, the shared `new:` function, `spawn_instance/4`, the hook's new names, the ABI range 6 to 7. Every place that calls `Module:new()` for the defaults (`beamtalk_value_shape`, `beamtalk_class_instantiation`, `beamtalk_shape_migration`, `beamtalk_test_case`) uses the allocator.
2. **Spawn.** Codegen emits `spawn_instance` calls and stops generating the wrappers (`gen_server/spawn.rs`, `native_facade.rs`, `actor_codegen.rs`).
3. **Constructors.** Codegen emits `'__allocate'/0` and drops `new/0,1` (`value_type_codegen`, `dispatch_codegen/class_send.rs`), `object.bt` and `value.bt` as in §2, `MODULE_ABI` 7. Steps 2 and 3 go into the same release, so that 7 has one meaning.
4. **Delete the special rules**: the facts in `hierarchy_queries.rs` and `class_meta.rs`, most of `beamtalk_class_constructor`, the `new` clause of `beamtalk_class_shadow_flags` (kept for ABI 6 keys only as "no"), the synthetic index entries.

Tests that must exist before step 3 lands:
- each bug above on every route: literal, variable, `self`, `super`, `perform:`, from Erlang;
- the compatibility table of §6, with real modules compiled by the last release, including classes with their own `class new`;
- `benchmarks/constructors` on the real implementation: the literal rows and the rows with a class in a variable no slower than before.

## Migration Path

No source has to change. Erlang code that calls a class module's `new` or `spawn` directly should move to `beamtalk_native_api:send/3`. A class method that a user named `basicNew` now collides with a sealed method, and the compiler says so.

One behaviour changes for `native:` actors if question 7 is accepted: a literal spawn no longer links the actor to the caller.

## Open Questions for the Owner

1. **A separate allocator (A), rather than fixing today's design (B)?** Recommended: yes. The seven reports have one cause.
2. **Is `basicNew` a public message?** Recommended: yes, sealed, documented as "for use in constructors". Hiding it would need a visibility rule of its own, and the instance it gives always has its defaults.
3. **Does `Value new` stay sealed?** Recommended: yes. The current error message explains the choice, and this ADR does not need to change it.
4. **Does `Object` get an ordinary `new`?** Recommended: yes. Then `super new` works in every class, and `ClassBuilder` classes need no rule of their own. The compile error for a literal `Foo new` on a plain `Object` class stays.
5. **How long do direct Erlang calls (`my_class:new()`) work?** Recommended: without an end date. The hook is needed for old modules in any case, and keeping the names costs a few clauses.
6. **`module_abi` as a range?** Recommended: yes, 6 to 7. An exact 7 would break hot loading of existing modules, and staying at 6 would let an old runtime build instances without fields.
7. **Should `spawn` of a `native:` actor link to the caller?** Today a literal class links and a class in a variable does not. Recommended: never link, as for other actors. `startLink` and supervisors are the ways to link.
8. **Before or after stage 3 of ADR 0167 (BT-6716)?** Recommended: before. It removes the `new` rules that stage 3 would otherwise have to handle.

## References
- Related issues: BT-7018; BT-4029, BT-4479, BT-4588, BT-4738, BT-7015, BT-6859; BT-6714, BT-6716; BT-3070, BT-3072
- Related ADRs: ADR 0013, ADR 0125, ADR 0153, ADR 0166 §6a, ADR 0167 §4
- Measurements and prototype: `benchmarks/constructors/`
