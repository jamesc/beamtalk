# ADR 0170: Constructors Found by the Ordinary Look-up, and One Spawn Function

## Status
Accepted (2026-12-24), BT-7018. Implemented: part (a), §1 and §2, by BT-7080 to BT-7084; part (b), §3, by BT-7085, with `module_abi` 9. The owner's answers are under [Decided questions](#decided-questions).

> **Amended by [ADR 0167](0167-remove-the-per-class-process.md) stage 3 (BT-7200, BT-7201, 2026-12-27).** Owners are gone, so every constructor runs in the caller and nothing is proven. The published `direct_constructors` is gone too: a send of `new` calls the module directly when the look-up ends at the generated constructor, or at a compiled `class new` of the class itself (`beamtalk_class_dispatch:lookup_direct_constructor/3`). Where the text below asks whether a constructor is proven safe, the answer no longer matters.

Amends ADR 0013 §3 (how `new` is dispatched) and ADR 0167 §4 (the special case for `new` / `new:`).

## Context

### One name, two jobs

An ordinary class method `foo` compiles to `class_foo(ClassSelf, …)`. `new` and `new:` are different. Every value or object module also gets a generated `new/0` and `new/1`, which take no class argument. The name `new` then stands for two things:

- **allocating**: build the instance map with its declared defaults;
- **the message**: what the class answers to `new`, which a class may define itself, inherit, get from an extension, or get at run time from a `ClassBuilder`.

Because every class has its own `new/0`, an ordinary look-up would stop there and never see an inherited constructor. So the compiler and the runtime carry extra facts to tell the two apart: `defines_user_class_new0`, `defines_user_class_new1`, `inherits_user_class_new`, `chain_has_user_new1`, `has_class_new_in_chain`, `direct_constructors`. There are separate rules for `new` and `new:`, and for each route (literal class, class in a variable, `self new`). Each bug below is a place where a rule was missing. **All of them are fixed on main now**, the last two by PR #7199 while this was being written.

| Bug | What went wrong |
|---|---|
| BT-4029 | `self new` in a class method that was called directly: the function had no class to work with |
| BT-4479 | `Sub new` ignored a `class new` inherited from a user class |
| BT-4588 | `new` / `new:` ignored a constructor added to an ancestor by an extension |
| BT-4738 | `self new` skipped an inherited `class new`, after BT-4479 had fixed `Sub new` |
| BT-7015 | A class's own `class new` that sent to `self` or `super` failed: the generated `new/0` passed `undefined` as self (fixed by PR #7134) |
| BT-6859 | A `new:` added to a superclass at run time was not found by a subclass |
| BT-7046 | An instance method named `new` or `new:` took the name of a generated constructor. A unary `new` is a compile error now |

So this decision is not about a bug that users meet today. It is about whether the next route or source of methods needs its own rule again, and about the one send that is still slow, a literal `Foo new: #{…}`.

### Spawn wrappers

`spawn` is a method in `actor.bt`, but each actor module also gets `spawn/0,1`, `spawn_monitored/0,1`, `spawn_monitored_async/0,1`, and a `new/0,1` that only raise. For ordinary actors the bodies differ in two atoms, the class and the module: check the argument, call `beamtalk_actor:safe_spawn*`, wrap the pid, translate a start failure. Abstract actors get raising bodies, and `native:` actors get bodies that start the backing module. `actor.bt` also defines the raising `new` and `new:`, and the two texts are kept in step by hand.

### What limits the solution

- **Hot code loading always works, in a release too.** This is the owner's rule, not something to trade. It is about loading a changed class into a running node. Which compiler versions a node accepts modules from is a separate question, answered today by an exact number (see [§5](#5-modules-from-another-compiler-version)).
- **A send to a known class must not get slower.**
- **`Value` seals `new` and `new:`**, and a plain `Object` class cannot be instantiated (ADR 0129 §6). A class that defines its own `new` makes its instance another way, as `Announcer` does. The compiler refuses both an override in a subclass and an extension (`Cannot override sealed method`). So no user class needs both its own `new` and an allocator. This decides the design below. The seal holds for user code; the standard library may break it, and these classes below `Value` do: `List`, `Set`, `Tuple`, `Array`, `Queue` and `Random` make native values, and `Arbitrary`, `DateTime`, `Duration`, `Regex`, `Uuid` and `Random new:` raise with a hint. None of them calls `super new`, so none needs the allocator.
- A class has no process (BT-6714, done). `spawn` runs in the caller, and only a constructor that is not proven safe runs in the class's constructor owner (ADR 0167 §4).

## Decision

### 1. `new` and `new:` are found like any class method

A send of `new` or `new:` uses the one class-side look-up: the class's own method, an extension, a run-time method, or an inherited one. A user's method that is found is called with the class as `self`. Nothing asks "is this the user's `new` or the generated one?" any more.

The issue asks for a separately named allocator, like Smalltalk's `basicNew`. **It turns out not to be needed.** What a module's `new/0` means is clear from where the look-up ended:

| The look-up of `new` ends at | What runs | The module's `new/0` is |
|---|---|---|
| a user's method, own or inherited | that method, with the class as `self` | for an own method: a call of that method, used as a short cut when the method is proven (§2) |
| `Value`'s own method (`@intrinsic basicNew`) | the class's `new/0` | the allocator, because `Value` seals `new` |
| nothing (a plain `Object` class in a variable) | the class's `new/0` | what it is today |
| nothing, class made with `ClassBuilder` | the generic instance, as today | there is no module |
| anything, but the class is **abstract** | the error "Cannot call 'new' on …", as today | not used |

So the confusion was in the look-up, not in the name. `new/0` keeps its name and its body.

`new:` follows the same table with the class's `new/1`, which stays as it is: a checked merge over `new/0` for most classes, the argument itself for `Dictionary`, an error for primitives and opaque `native:` classes. So `Queue new: #{}`, `Integer new: #{}` and `Dictionary new: #{…}` answer or raise what they do today, and `Dictionary` gets no `class new:` and keeps its direct path.

**Instance methods** need no rule. An instance method of any class compiles to a function `__method_<selector>` (BT-7074), so one called `new` or `new:` has nothing to do with the class's `new/0` and `new/1`.

**Abstract classes keep refusing `new` and `new:`**, also when they define or inherit a `class new`, and also when the send is made through the metaclass (`x class new`). The compiler already refuses a literal `Shape new`, and the language reference says that an abstract class cannot be instantiated directly. The alternative is that a user's method which is found runs, and only the allocator refuses. That is closer to "an ordinary method", and it would allow an abstract class to pick a subclass in its `class new`. But an abstract subclass of `Announcer` would then answer instances of itself through the inherited constructor. Opening this later breaks nobody; closing it later would. The owner decided for this ([decided question 4](#decided-questions)).

**Not decided: `self new` in a class method of an abstract class.** It builds an instance of the abstract class, as it did before, although `new` from outside is refused.

**When the seal was not there at compile time.** The compiler refuses a `new` below `Value` in a subclass, and an extension or a `ClassBuilder` that adds one is refused too. But the runtime does not refuse a compiled module, so an override that was compiled before the seal would keep running. Its `super new` would reach `Value`'s method, which calls the class's `new/0`, which calls the override again. Such a module, made by hand, never came to an end, on main as well as on the prototype. An override of `new:` alone has a smaller fault: such a module has no `new/1`, so `super new:` has nothing right to call, and today's fallback to `new/0` drops the argument. So `Value`'s own `new` first reads the published fact `defines_user_class_new0`, and its `new:` reads `defines_user_class_new1`. When the fact is true for the receiving class, the method raises an `instantiation_error` that names the class and says to compile it again. A subclass that only inherits an old override of `new:` has a `new/1` of its own, so its `super new:` gets the right answer and there is no error. With an old override of `new`, the subclass's `new/0` builds on its parent's, so it ends in the parent's error. Modules publish both facts today.

**One old override is not caught:** a `class new` that calls `super new: …`, on a class without its own `class new:`. `Value`'s `new:` reads `defines_user_class_new1`, which is false. It then calls the class's `new/1`, which begins with `new/0`, and that is the override again. Such a module, made by hand, does not come to an end on main or on the prototype. This decision leaves that as it is. `new:` cannot simply read `defines_user_class_new0` as well, because `Queue new: #{}` has that fact too and must keep its answer. The remedy is to compile the module again: the compiler then refuses the override.

```
> Point new: #{#x => 5}
// Point(x: 5, y: 0)
> Counter new
// ERROR: Use spawn instead
> Point new: #{#q => 5}
// ERROR: unknown field `q`
```

### 2. Known classes are still built directly

The ordinary route alone would make a literal `Foo new` more than ten times slower, and a class in a variable about three times as slow (see [Measurements](#measurements)). So the direct paths stay, but all of them ask one question. A send is built directly when the class is not abstract and the look-up of this selector ends

- **at no user's method** (at `Value`'s own, or at nothing), or
- **at the class's own compiled `class new`, and the compiler has proved that it may run in the caller.** Its `new/0` calls it. These are `Set`, `Array`, `Queue`, `Random` and `Reference` in the standard library, and they are built directly today.

The second case needs one published fact, the `new` entry of `direct_constructors`, which modules carry today. It stays, and the runtime keeps reading it. The facts about an *inherited* constructor, and the walks over them, go. `defines_user_class_new0` and `defines_user_class_new1`, which speak of the class itself, stay for the error in §1. The runtime keeps the answer per class and selector, as it does today, and drops it whenever a class changes.

`Announcer` is not one of these: its `class new` is not proven, because the function that it calls is not on the safe list, so it runs in its constructor owner today (about 5.5 µs). That stays so here. Putting that function on the list is a separate, small change.

- **Literal `Foo new`.** The call site does not change: one read of the class's call map with the key `{Module, new, Tag}`, then a direct call. The runtime gives the key out when the answer is yes, and takes it away when any class in the chain changes, as for every other class method.
- **Literal `Foo new: #{…}`.** Gets the same guard with its own key `{Module, 'new:', Tag}`, then a direct call of the class's `new/1`. The key is not given out for a class with a `class new` of its own and no `class new:`, because what that answers need not be a map (`Reference`). An argument that is not written as a map is tested first. Today this send always takes the slower route.
- **Class in a variable.** Keeps today's memo per class and selector, filled from the question above.
- **`self new` and `self new:`** keep their direct paths (BT-5986), and `self new:` keeps skipping the check when the compiler has proved the keys (BT-6058).

An abstract class's `new/0` stays a plain builder, because its subclasses build on it. The refusal stays in the runtime.

The compiler keeps its own query "does a class in this chain define `new`?" for the error on `Foo new` where `Foo` is a plain `Object` class. The runtime's versions of it go.

### 3. One function starts an actor

`beamtalk_actor_start:spawn_instance(Class, Module, InitArgs, Selector)` holds the argument check, the start, the wrapping and the error translation, once. **This part fixes none of the bugs above and does not depend on §1 and §2**, so it is a step of its own (§5). `Selector` is the spawn that was sent (`spawn`, `'spawnWith:'`, `spawnMonitored`, …): it says how to start, and an error names it. Supervisors already work this way: `beamtalk_supervisor:class_start/4` is their one entry, and nothing changes for them.

An actor module keeps its `spawn*` functions, each one a single call:

```erlang
spawn() -> beamtalk_actor_start:spawn_instance('Counter', 'bt@app@counter', #{}, spawn).
```

- `Counter spawn` with a literal class compiles as today, to a call of that function. It must not call `spawn_instance` itself: a class that is reloaded as abstract gets raising functions, and a call site that passed them by would still start it.
- An abstract actor's functions call one raising function instead, `refuse_spawn/3`, so the normal path pays for no check. The dynamic route checks for abstract as today.
- A `native:` actor uses the same entry, which knows about backing modules. Its monitored forms call `refuse_spawn/3` too: a backing module's own `start_link` has no atomic monitor.
- **Linking** follows the one rule that all actors have today (BT-6706, BT-7047): a started actor is not linked to its caller, except in a supervised child's factory (`withClassMethod:`), where the caller is the supervisor and the link is what makes the restart work. The monitored forms never link.
- `new/0,1` of an actor become one call to a runtime function that raises, `refuse_new/1`.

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
| `new/1` | as today, and generated for the same classes |
| `spawn*` | one call to `spawn_instance` |

### 5. Modules from another compiler version

**Who loads such a module?** In normal use, nobody:

- A build with another Beamtalk version compiles everything again, dependencies and saved workspace classes included. ADR 0153 says of the check at load that "a normal build never reaches the gate".
- The REPL, the editor and a saved class use the compiler that came with the node, also if the client is of another version (BT-7416). A command of another version doesn't compile a project whose workspace runs.
- An upgrade with `beamtalk release` restarts the node (ADR 0125 §2.1).

What is left is a `.beam` file copied by hand, a release put together from stale parts, or Erlang code that loads one. For those, the runtime accepts exactly one `module_abi` (ADR 0130 §3, ADR 0153). It went from 5 to 6 (BT-6713) and from 6 to 7 (BT-6714) without a range. Loading a *changed class* into a running node, the owner's rule, does not depend on any of this.

So the change is built in two independent parts:

| Part | `module_abi` | Why |
|---|---|---|
| **(a)** §1 and §2: the look-up, and the guard for literal `new:` | not changed (7 when this was written, 8 since BT-7120) | works in both directions, see below |
| **(b)** §3: thin spawn functions | raised by one, exact | the modules call a runtime function that an older runtime does not have. Without the new number the first `spawn` would fail with `undef` |

Part (a) in both directions, run with the prototype:

- **Older module, new runtime.** Works at the same speed. Call sites, keys, `new/0` and `new/1` are the same as today. The deciding code is in the runtime, so such classes use the one look-up without being compiled again.
- **Newer module, older runtime.** A literal `new:` asks `beamtalk_class_shadow_flags:static_call_target/4` for the key `{Module, 'new:', Tag}`. The function is there. It does not know the key and answers `false`, and the call site sends the message as today. The answer is right, and the send is slower until the runtime is the new one: about 610 ns in place of 310.

**Decided: (a) alone, in one release; (b) as its own issue, together with the next change that has to raise `module_abi` anyway.** The bugs were all in the part that (a) replaces. A range of accepted versions was the first idea; it is [an alternative](#accept-a-range-of-module_abi) now.

### Fit with ADR 0167 §4 and stage 3

- **§4 stays, with one rule less.** `new` becomes a class method like `startLink`: the owner is needed when the method found is not proven safe. The separate `instantiate` kind does two things today: it falls back to the generated constructor, and it refuses abstract classes. The first follows from the look-up, the second becomes one check on a send of `new` or `new:`.
- **The proof for `new` stays where it is**, in `direct_constructors`. Moving it to the list that the other constructors use would be tidier, but stage 3 may delete that list, and modules carry the entry already. The generated `new/0` runs in the caller, as now, field defaults that run code included, and keeps its development check.
- **Stage 3 (BT-6716) is not decided here, and the order does not matter.** If owners go, `needs_owner` and the owner module are deleted, every constructor runs in the caller, and the proof is no longer asked for. Nothing that part (a) builds is thrown away then. If they stay, `new` follows the same rule as the others. The call counts that stage 3 waits for do not change: they count user-written constructors either way.

## Measurements

Main at b22cda24 (after PR #7199), OTP 28.5, 4 virtual CPUs on a shared host. "Prototype" is part (a) in the real compiler and runtime: branch `claude/bt-7018-step0-prototype`, commit 8c5c0ed7. Scripts and method: `benchmarks/constructors/README.md`.

Main and prototype took turns, 4 runs each of 3 code layouts and 7 rounds. The times are medians over the 12 layouts. Single layouts of the same code can differ by a factor of two, so only the large differences mean something. Reductions do not vary.

| Send | Main, ns | Prototype, ns | Reductions, main → prototype |
|---|--:|--:|--:|
| `Foo new`, literal class | 39 | 43 | 3 → 3 |
| `Foo new`, class in a variable | 160 | 162 | 19 → 19 |
| `Foo new: #{…}`, literal class | 312 | **212** | 51 → **33** |
| `Foo new: #{…}`, class in a variable | 335 | 350 | 49 → 49 |
| `Dictionary new: #{…}`, literal class | 150 | **21** | 21 → **3** |
| `Dictionary new: #{…}`, class in a variable | 159 | 161 | 19 → 19 |
| `Set new` (its own proven `class new`), literal class | 149 | 148 | 24 → 24 |
| `Set new`, class in a variable | 164 | 162 | 22 → 22 |
| `Announcer new` (its own, not proven: runs in the owner), literal class | 5347 | 5461 | 77 → 77 |
| `Announcer new`, class in a variable | 5286 | 5387 | 75 → 75 |
| `self new`, through a class method | 201 | 207 | 17 → 17 |
| `self new: #{…}`, through a class method | 172 | 195 | 14 → 14 |

- **No send of `new` or `new:` got slower that can be told from the noise**, and none takes more reductions. The same code run twice differs by as much as the slower-looking rows do. The reductions of `Announcer new` are the caller's only, so its time was compared in three more pairs of runs: 5.2 to 5.4 µs on main, 5.1 to 5.5 µs on the prototype.
- Two earlier versions of the prototype were 0.5 to 1 µs slower there. The owner must keep today's short cut: a class's own `class new` runs through its `new/0`, without a second look-up. The benchmark rows for `Announcer` are there to catch that.
- A literal `new:` compiled by the prototype and run on **main's runtime** answers the same, but takes about 610 ns and 74 reductions, because it asks for its key each time.

What the ordinary route costs **without** the direct paths of §2, on main:

| Send | Main, ns | Ordinary class method only, ns |
|---|--:|--:|
| `Foo new`, literal class | 39 | 475 |
| `Foo new`, class in a variable | 160 | 492 |
| `Foo new: #{…}`, class in a variable | 335 | 741 |

**Behaviour of the prototype.** All 12 403 BUnit tests that are not skipped and all 239 stdlib tests pass. Of the 17 887 runtime tests, 9 fail, in 3 modules: they build classes by hand with the facts that go, or without the methods that the facts describe. One of 2 291 compiler tests fails, the one that pins a literal `new:` to the slower route; the slow corpus tier was not run. Sends that were compared by hand on both builds gave the same answer or the same error text: abstract classes with a `class new` of their own, inherited or none, `Dictionary new:`, `Reference new:`, a `new:` with an argument that is not a map, a `new:` added to a superclass at run time, and a run-time `new` over `Set`.

**Not built:** the error for an override from before the seal (§1).

**Mixes.** `compat.sh` loads classes and callers compiled before and after the change into one running node, in six mixes, with 17 sends and Erlang calls each. With the prototype, on main's runtime and on its own, all 204 checks are right. With thin spawn functions (part b) beside main's runtime, all 102 are. The mixes cover plain `Value` classes and one actor. Abstract parents, `native:` classes and a class with its own `class new` are conditions in [Implementation](#implementation).

**Spawn (part b)** is measured on main's generated code, rewritten. Starting and stopping an actor took 10 to 13 µs, and two runs of the same code differ as much as the variants do. Reductions are exact:

| `Counter spawn stop`, literal class | Reductions |
|---|--:|
| main | 118 |
| thin `spawn/0` (chosen) | 119 |
| call site calls the runtime function with class and module | 118 |
| call site passes only the class; module and abstract flag are looked up | 129 |

For comparison, today's spawn with the class in a variable takes 230.

**Compiled standard library**: 138 modules, 7 of them actors.

| | Main | Thin `spawn*` (part b) | No `new/1` or `spawn*` at all |
|---|--:|--:|--:|
| All `.beam` files, bytes | 3 760 480 | −0.2% | −0.9% |
| BEAM code in them, bytes | 384 072 | −1.2% | −4.1% |
| The 7 actor modules, `.beam`, bytes | 298 492 | −2.5% | −3.6% |
| The 7 actor modules, BEAM code, bytes | 39 019 | −12% | −16% |

Core Erlang to BEAM on one core took 7.0 s, with and without thin functions. Part (a) adds a few bytes at each literal `new:`. **Size and compile time are not reasons for this decision.**

## Prior Art

- **Smalltalk.** The split is Smalltalk's own. In Pharo `new` is `^ self basicNew initialize`, and `basicNew` allocates and is [not meant to be overridden](https://scg.unibe.ch/download/lectures/sma/SMA-03-Metaclasses-Gt.pdf). The split exists so that a class can override `new` and still allocate. A Beamtalk class never needs both: `Value` seals `new`, and its defaults are declared with its fields. So we take the ordinary look-up from Smalltalk, and not the second name.
- **Ruby** separates `allocate` from `new`, as messages. Extension authors [often have to block `allocate`](https://bugs.ruby-lang.org/issues/21963) for native types, which is a reason not to add such a message.
- **Newspeak.** A class header [names its own factory message](https://mzimmerm.github.io/2023/10/newspeak-a-few-notes). Beamtalk's keyword constructors play that part. Removing `new` would be a different language.
- **Elixir** generates `__struct__/0` and `/1` per struct and keeps [construction from a run-time value](https://elixir.hexdocs.pm/structs.html) in one library function, `Kernel.struct/2`. That is the shape of `new/0` and the shared check-and-merge here.
- **Erlang/OTP** starts every process of a kind through one function that takes the module (`gen_server:start_link/3`), and modules usually export a thin `start_link` over it. §3 is that. The manual [discourages `$handle_undefined_function`](https://www.erlang.org/doc/apps/kernel/error_handler.md) in ordinary code and says that Dialyzer and Xref do not support it. That is why §4 keeps real functions.

## User Impact

- **Newcomer:** nothing to learn, and no answer changes.
- **Smalltalk developer:** `class new` is overridden and inherited like any method. They may look for `basicNew`; `Value new` stays sealed, with the error that proposes a constructor of another name.
- **Erlang developer:** existing calls work as before. In a stack trace a failed spawn has one more runtime function; the error still names the class.
- **Operator:** nothing changes with part (a). Part (b) raises `module_abi`, as the last two changes of that number did: a module from another version is refused with a clear error, and a normal build or upgrade never meets that.
- **Tools:** `new` and `spawn` have one meaning and one source, so there is less to special-case in completion and senders. The function names in a compiled module do not change.

## Alternatives Considered

What each does to the bugs. "Fixed" means a rule was added for that route; "cannot happen" means there is no second meaning to confuse.

| Bug | A: ordinary look-up (chosen) | B: today, bugs fixed | C: A, with a separately named allocator |
|---|---|---|---|
| BT-4029 | cannot happen: a user's method always gets its class | fixed | as A |
| BT-4479 | cannot happen: one look-up | fixed by a fact and a chain walk | as A |
| BT-4588 | cannot happen: extensions are in the look-up | fixed by a rule for extensions | as A |
| BT-4738 | cannot happen: `self new` asks the same look-up | fixed by a second rule for `self` | as A |
| BT-7015 | cannot happen for a send: the method is called with its class. The short cut through `new/0` needs the fix of PR #7134 | fixed by PR #7134 | as A |
| BT-6859 | cannot happen: run-time methods are in the look-up | fixed by a rule in two chain walks | as A |
| BT-7046 | fixed in the compiler; A does not change it | fixed in the compiler | as A |

### B: keep today's design and fix the bugs

No cost and no risk now: every known bug is fixed. This is a real choice, and stronger than when BT-7018 was filed. Literal `new:` could get the same guard here, for the same gain, as a small change of its own.

What stays is the shape that made the bugs. Each fix added a rule: a published fact, a walk up the chain, or an exception for extensions or run-time methods. BT-4738 was BT-4479 on another route. BT-6859 was BT-4588 with another source of methods. The next route or source needs its own again, and the person who adds it has to know that.

### C: a separately named allocator, as the issue proposes

Each class gets `'__allocate'/0`, and `new` means only the message. The names then say what they do, and a later wish to open `Value new` would find the allocator ready. Two versions of it were built as prototypes (commits e628a882 and 51815ea2). It fixes nothing that A does not fix, and it costs:

- a new call site cannot build a class compiled before the change directly, because the guard names a function that is not there. That send goes from about 40 to about 160 ns until the class is compiled again, against the rule that known sends must not get slower;
- a new subclass of an old parent fails with `undef`, unless the runtime answers `'__allocate'` for old modules;
- one more function in every value class.

If `Value new` is ever opened to overriding, this is the alternative to take up again.

### D: no generated function, defaults kept as data

The runtime builds instances from the field table, as for a `ClassBuilder` class. Nothing is generated. But a default can be any expression, so such classes still need generated code, and there would be two mechanisms. A literal `Foo new` is one constant map today, at 3 reductions. Not measured.

### E: no `new/1` or `spawn` function in modules at all

`'$handle_undefined_function'/2` would answer a direct Erlang call with the send. It saves less than another percent of the library. It lost because such a call took about 340 ns instead of 22 in an earlier prototype (commit e628a882), Dialyzer and Xref would report it, and actor call sites compiled before would get slower.

Every class module has had a `'$handle_undefined_function'/2` since ADR 0166 §6a. It answers calls of class methods that a reload removed, and raises `undef` for everything else. This alternative would extend that function and not add one. The reasons against it are the same.

### Spawn: pass only the class

The call site would follow a class that moves to another module without being compiled again. It costs 11 reductions more per spawn, and today's call sites do not do it either.

### Accept a range of `module_abi`

The runtime would accept its own number and the one before, and the change would ship in two releases: first the runtime, then the compiler. Then a running node could also load modules from the next compiler version, and part (b) would not make a node refuse older modules.

It would amend ADR 0130 §3 and ADR 0153, which make the check exact on purpose. Its cost does not end with this change: for as long as a number is in the window, every runtime function that such modules call has to stay, with a test for that list, and every change to compiled code has to be thought through for both. Nobody was found who loads such a module in normal use (§5), and part (a) works without it. If hot upgrades between releases without a restart are wanted one day (ADR 0125 §2.1 defers them), the range belongs to that work.

## Steelman Analysis

**For B:**
- **Operator:** "It is tested, every bug is fixed, and nobody outside sees a difference. You are changing how every object in my system is made, for tidiness."
- **Newcomer:** "`new` already works for every class I write."

**For C:**
- **Smalltalk purist:** "`basicNew` and `new` are two ideas. Give them two names, and nobody has to know that `Value` is sealed to understand the code."
- **Language designer:** "You rely on a seal. The day someone removes it, the old confusion is back."

**For D and E:**
- **Smalltalk purist:** "A class knows its slots. Allocating from its description is what the VM does in Smalltalk. No module should need a special function."
- **Language designer:** "If the thin functions are only for old callers, you will keep them forever. Remove them once and be done."

**For the range of `module_abi`:**
- **Operator:** "I want to patch a running node with a module that my newer build machine made. Today it says no."

**Tension.** The purist wants two names, or no functions at all; the BEAM developer wants the functions that callers use to stay. The BEAM side wins here because speed is a rule and the functions are already there. The designer's point is real: a test has to hold that `Value new` and `new:` stay sealed on every route. The operator's first point is why this waits until after 0.10.0, and why the spawn part is a step of its own. The operator is right that nothing is broken today. What speaks against B is only that its bugs came from the design: six of the seven reports have one cause.

## Consequences

### Positive
- One rule for what `new` does, on every route and for every source of methods. It is in the runtime, so classes compiled before use it too. The first six reports above cannot come back in a send. BT-7046 is a rule of the compiler and stays one.
- Literal `Foo new: #{…}` takes about a third less time, and `Dictionary new: #{…}` about a seventh of today's.
- An error in place of an endless loop for an override that was compiled before the seal, except for the one case named in §1.
- Part (a) needs no new `module_abi`, and nothing has to be compiled again for it.
- With part (b), error texts and start logic for actors live in one place.

### Negative
- It changes how every object is made, and fixes nothing that is broken today.
- The design relies on `Value new` and `new:` being sealed. Opening them later means alternative C.
- The name `new/0` still has two bodies, depending on the class. The runtime uses the second one for the five proven constructors, and Erlang callers can meet it.
- Three published facts about user constructors stay: `direct_constructors`, the proof that a class's own `class new` may run in the caller, and `defines_user_class_new0` and `defines_user_class_new1`, which the error in §1 reads.
- A direct Erlang call still ignores an inherited constructor.
- `new` still has direct paths of its own for speed. It is free of special rules, not of special treatment. The refusal for abstract classes is one of those too.
- Part (b) raises `module_abi`, so everything is compiled again once. Every new version does that anyway.
- Nine runtime tests build classes by hand with the facts that go. They have to be rewritten to describe the class by its methods.

### Neutral
- `Foo new` where `Foo` is a plain `Object` class stays a compile error, and `Value new` stays sealed.
- Keyword constructors (`Point x: 1 y: 2`) are unchanged.

## Implementation

Sizes are S, M, L as used for issues. Every step passes the full test suites by itself.

**Step 0 (done): the prototype.** The look-up, the memo, the key for `new:` and the literal call site are built in the real compiler and runtime, on the branch `claude/bt-7018-step0-prototype`. Results are under [Measurements](#measurements).

**Part (a), one release, `module_abi` unchanged**
1. (M) All look-ups of `new` and `new:` through the one rule. Places that read or probe a module's constructor today and have to change or be checked, all in `runtime/apps/beamtalk_runtime/src` unless noted: `beamtalk_class_dispatch`, `beamtalk_class_shadow_flags:static_call_ref/4`, `beamtalk_class_constructor`, `beamtalk_class_instantiation` (among them `compute_is_constructible`, which knows actors by an exported `spawn/0`), `beamtalk_class_dispatch_caller:module_gone/2`, `beamtalk_value_shape`, `beamtalk_shape_migration`, and `runtime/apps/beamtalk_stdlib/src/beamtalk_test_case.erl`. A line in `just lint-banned-patterns` then keeps direct calls and probes of a module's `new` to one runtime module.
2. (S) The compiler: the guard for literal `new:` (`dispatch_codegen/class_send.rs`).
3. (S) `Value`'s own `new` raises for a class that publishes its own `class new`, and its `new:` for one that publishes its own `class new:` (§1).
4. (S) Delete the rules that nothing reads any more: `inherits_user_class_new`, `chain_has_user_new1`, `has_class_new_in_chain`, the `instantiate` kind of `beamtalk_class_constructor`. `direct_constructors`, `defines_user_class_new0`, `defines_user_class_new1` and the compiler's chain query stay.

**Part (b), its own issue, with the next change that raises `module_abi`**

5. (M, done) `spawn_instance/4`, the raising functions, thin spawn functions: `gen_server/spawn.rs`, `native_facade.rs`, `actor_codegen.rs`. `MODULE_ABI` up by one, to 9, together with BT-7074.

Conditions for part (a):
- every bug above has a test on every route: literal, variable, `self`, `super`, `perform:`, from Erlang;
- **the seal on every route** is one named test: a subclass, an extension and a `ClassBuilder` that try to give a `Value` class its own `new` or `new:` are refused, and a compiled module whose `new` calls `super new`, or whose `new:` calls `super new:`, ends in the error of §1, within a time limit. A `new` that calls `super new:` is the limit named in §1 and is not part of the test. A subclass that inherits the override is part of the test: `new:` answers the right instance, `new` ends in the error;
- an abstract class is refused, with a `class new` of its own, with an inherited one, and with none;
- `Queue new: #{}`, `Integer new: #{}` and `Dictionary new:` answer or raise what they do today, on modules from before and after the change;
- a reload that adds or removes a `class new` or the word `abstract` takes the keys away, also in subclasses;
- `compat.sh` with modules from the previous release, among them an abstract parent, a parent in the standard library, a keyword constructor and a class with its own `class new`;
- `benchmarks/constructors` shows no row slower than before, and no more reductions for any send of `new` or `new:`.

For part (b):
- a supervised child whose factory answers `SomeNativeActor spawn` is restarted after a crash, with the class written literally and in a variable;
- a class reloaded as abstract is not started by a call site compiled before;
- `spawn` with a literal class costs at most one reduction more.

## Implementation Tracking

**Epic:** BT-7079
**Status:** Implemented (part (a) 2026-12-24, part (b) 2026-12-26)

| Issue | Part | What | Step above | Blocked by |
|---|---|---|---|---|
| BT-7080 | (a) | Tests that pin constructor behaviour before anything changes | conditions | - |
| BT-7081 | (a) | One look-up in the runtime decides `new` and `new:` | 1 | BT-7080 |
| BT-7082 | (a) | Direct path for a literal `new:` | 2 | BT-7081 |
| BT-7083 | (a) | The error for an override compiled before the seal | 3 | BT-7081 |
| BT-7084 | (a) | Delete the rules that nothing reads any more | 4 | BT-7081, BT-7082, BT-7083 |
| BT-7085 | (b) | `spawn_instance/4` and thin spawn functions | 5 | the next change that raises `module_abi` (BT-7074) |

## Migration Path

No source has to change, and every send answers what it does today. One exception: an override that was compiled before the seal raises an error if it is an override of `new` that calls `super new`, where it looped for ever, or an override of `new:` that calls `super new:`, where it lost its argument. An old `new` that calls `super new:` still loops, as today (§1). A subclass that only inherits such an override of `new` raises the error too. One that only inherits an override of `new:` still gets its instance.

Erlang code can stay as it is; `beamtalk_native_api:send/3` is still the better call, because it sees inherited constructors.

## Decided Questions

The owner accepted the ADR with these answers on 2026-12-24.

1. **One ordinary look-up for `new` (A), or keep today's design (B)?** *Decided:* A, after 0.10.0. Since PR #7199 every known bug is fixed, so A is there to prevent the next one and to make the rules fewer.
2. **A separately named allocator, as BT-7018 proposes?** *Decided:* no, as long as `Value new` and `new:` stay sealed. If they are ever opened, alternative C is taken up again.
3. **A range of `module_abi` over two releases?** *Decided:* no. Part (a) is built alone, `module_abi` stays as it is, and the check stays exact.
4. **May an abstract class answer `new` or `new:` with a constructor of its own, or an inherited one?** *Decided:* no, it keeps refusing both.
5. **Thin spawn functions (part b)?** *Decided:* yes, but only together with the next change that raises `module_abi` anyway. They fix no bug. `spawn` with a literal class then costs 119 reductions in place of 118.

Stage 3 of ADR 0167 (BT-6716) can come before or after part (a): part (a) neither needs it nor builds anything that it would delete.

## References
- Related issues: BT-7018; BT-4029, BT-4479, BT-4588, BT-4738, BT-7015, BT-6859, BT-7046; BT-5986, BT-6058; BT-6706, BT-6714, BT-6716, BT-7047
- Related ADRs: ADR 0013, ADR 0125, ADR 0129 §6, ADR 0153, ADR 0166 §6a, ADR 0167 §4
- Measurements and prototype: `benchmarks/constructors/`
