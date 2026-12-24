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
| BT-7015 | A class's own `class new` that sent to `self` or `super` failed: the generated `new/0` passed `undefined` as self (fixed by PR #7134) |
| BT-6859 (open) | A `new:` added to a superclass at run time is not found by a subclass |
| Found while writing this | An instance method named `new` compiles to `new/1`, the name of the generated `new:` |

The last one, run on main:

```beamtalk
Value subclass: InstNew
  field: x :: Integer = 0
  new -> Integer => 42
```

| Send | Answer today | Should be |
|---|---|---|
| `InstNew new` | `InstNew(x: <unassigned>)` | `InstNew(x: 0)` |
| `InstNew new: #{#x => 5}` | `42` | `InstNew(x: 5)` |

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

**A class with an instance method named `new`** is the one exception. That method compiles to `new/1`, and today the generated `new/0`, `new/1` and `'__new_unchecked'/1` (the merge without the check) are then left out. The compiler will always generate `new/0` and `'__new_unchecked'/1`, and the runtime, which knows each class's own instance methods, will build `new:` for such a class with the check and that merge. A module compiled before has neither function. For it, `new` and `new:` both answer the generic instance, whose unnamed fields are `<unassigned>`, until the class is compiled again. That is what `new` does today; `new:` stops running the instance method. A build with a new Beamtalk version compiles every class again (§5), so this affects only a module that got into the node some other way.

**Abstract classes keep refusing `new` and `new:`**, also when they define or inherit a `class new`. The compiler already refuses a literal `Shape new`, and the language reference says that an abstract class cannot be instantiated directly. The alternative is that a user's method which is found runs, and only the allocator refuses. That is closer to "an ordinary method", and it would allow an abstract class to pick a subclass in its `class new`. But an abstract subclass of `Announcer` would then answer instances of itself through the inherited constructor. Opening this later breaks nobody; closing it later would. It is [open question 4](#open-questions-for-the-owner).

**When the seal was not there at compile time.** The compiler refuses a `new` below `Value` in a subclass, and an extension or a `ClassBuilder` that adds one is refused too. But the runtime does not refuse a compiled module, so an override that was compiled before the seal would keep running. Its `super new` would reach `Value`'s method, which calls the class's `new/0`, which calls the override again. Such a module, made by hand, never came to an end, on main as well as on the prototype. So `Value`'s own method will first read the published fact `defines_user_class_new0`. When it is true, it raises an `instantiation_error` that names the class and says to compile it again. No new fact is needed.

```
> InstNew new: #{#x => 5}
// InstNew(x: 5)
> Counter new
// ERROR: Use spawn instead
> Point new: #{#q => 5}
// ERROR: unknown field `q`
```

### 2. Known classes are still built directly

The ordinary route alone would make a literal `Foo new` more than ten times slower, and a class in a variable about three times as slow (see [Measurements](#measurements)). So the direct paths stay, but all of them ask one question. A send is built directly when the class is not abstract and the look-up of this selector ends

- **at no user's method** (at `Value`'s own, or at nothing), or
- **at the class's own `class new`, and the compiler has proved that it may run in the caller.** Its `new/0` calls it. These are `Set`, `Array`, `Queue`, `Random` and `Reference` in the standard library, and they are built directly today.

The second case needs one published fact, the `new` entry of `direct_constructors`, which modules carry today. It stays, and the runtime keeps reading it. The facts about *whose* constructor it is, and the walks over them, go. The runtime keeps the answer per class and selector, as it does today, and drops it whenever a class changes.

`Announcer` is not one of these: its `class new` is not proven, because the function that it calls is not on the safe list, so it runs in its constructor owner today (about 5.5 µs). That stays so here. Putting that function on the list is a separate, small change.

- **Literal `Foo new`.** The call site does not change: one read of the class's call map with the key `{Module, new, Tag}`, then a direct call. The runtime gives the key out when the answer is yes, and takes it away when any class in the chain changes, as for every other class method.
- **Literal `Foo new: #{…}`.** Gets the same guard with its own key `{Module, 'new:', Tag}`, then a direct call of the class's `new/1`. The key is not given out for a class with an instance method `new`, nor for one with a `class new` of its own and no `class new:`: what that answers need not be a map (`Reference`). An argument that is not written as a map is tested first. Today this send always takes the slower route.
- **Class in a variable.** Keeps today's memo per class and selector, filled from the question above.
- **`self new` and `self new:`** keep their direct paths (BT-5986), and `self new:` keeps skipping the check when the compiler has proved the keys (BT-6058).

An abstract class's `new/0` stays a plain builder, because its subclasses build on it. The refusal stays in the runtime.

The compiler keeps its own query "does a class in this chain define `new`?" for the error on `Foo new` where `Foo` is a plain `Object` class. The runtime's versions of it go.

### 3. One function starts an actor

`beamtalk_actor_start:spawn_instance(Class, Module, Args, Variant)` holds the argument check, the start, the wrapping and the error translation, once. **This part fixes none of the bugs above and does not depend on §1 and §2**, so it is a step of its own (§5). `Variant` is `plain`, `monitored` or `monitored_async`. Supervisors already work this way: `beamtalk_supervisor:class_start/4` is their one entry, and nothing changes for them.

An actor module keeps its `spawn*` functions, each one a single call:

```erlang
spawn() -> beamtalk_actor_start:spawn_instance('Counter', 'bt@app@counter', #{}, plain).
```

- `Counter spawn` with a literal class compiles as today, to a call of that function. It must not call `spawn_instance` itself: a class that is reloaded as abstract gets raising functions, and a call site that passed them by would still start it.
- An abstract actor's functions call one raising function instead, so the normal path pays for no check. The dynamic route checks for abstract as today.
- A `native:` actor uses the same entry, which knows about backing modules. Its monitored forms raise from there.
- **Linking** follows the one rule that all actors have today (BT-6706, BT-7047): a started actor is not linked to its caller, except in a supervised child's factory (`withClassMethod:`), where the caller is the supervisor and the link is what makes the restart work. The monitored forms never link.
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
| `new/1` | as today, and generated for the same classes |
| `spawn*` | one call to `spawn_instance` |

### 5. Modules from another compiler version

**Who loads such a module?** In normal use, nobody:

- A build with another Beamtalk version compiles everything again, dependencies and saved workspace classes included. ADR 0153 says of the check at load that "a normal build never reaches the gate".
- The REPL, the editor and a saved class use the compiler that came with the node. A node refuses a client of another version.
- An upgrade with `beamtalk release` restarts the node (ADR 0125 §2.1).

What is left is a `.beam` file copied by hand, a release put together from stale parts, or Erlang code that loads one. For those, the runtime accepts exactly one `module_abi` (ADR 0130 §3, ADR 0153). It went from 5 to 6 (BT-6713) and from 6 to 7 (BT-6714) without a range. Loading a *changed class* into a running node, the owner's rule, does not depend on any of this.

So the change is built in two independent parts:

| Part | `module_abi` | Why |
|---|---|---|
| **(a)** §1 and §2: the look-up, and the guard for literal `new:` | stays 7 | works in both directions, see below |
| **(b)** §3: thin spawn functions | raised by one, exact | the modules call a runtime function that an older runtime does not have. Without the new number the first `spawn` would fail with `undef` |

Part (a) in both directions, run with the prototype:

- **Older module, new runtime.** Works at the same speed. Call sites, keys, `new/0` and `new/1` are the same as today. The deciding code is in the runtime, so such classes get the right look-up without being compiled again, apart from those with an instance method `new` (§1).
- **Newer module, older runtime.** A literal `new:` asks `beamtalk_class_shadow_flags:static_call_target/4` for the key `{Module, 'new:', Tag}`. The function is there. It does not know the key and answers `false`, and the call site sends the message as today. The answer is right, and the send is slower until the runtime is the new one: about 600 ns in place of 340.

**Recommendation: (a) alone, in one release; (b) as its own issue, together with the next change that has to raise `module_abi` anyway.** The bugs are all in (a). A range of accepted versions was the first idea; it is [an alternative](#accept-a-range-of-module_abi) now.

### Fit with ADR 0167 §4 and stage 3

- **§4 stays, with one rule less.** `new` becomes a class method like `startLink`: the owner is needed when the method found is not proven safe. The separate `instantiate` kind does two things today: it falls back to the generated constructor, and it refuses abstract classes. The first follows from the look-up, the second becomes one check on a send of `new` or `new:`.
- **The proof for `new` stays where it is**, in `direct_constructors`. Moving it to the list that the other constructors use would be tidier, but stage 3 may delete that list, and modules carry the entry already. The generated `new/0` runs in the caller, as now, field defaults that run code included, and keeps its development check.
- **Stage 3 (BT-6716) is not decided here, and the order does not matter.** If owners go, `needs_owner` and the owner module are deleted, every constructor runs in the caller, and the proof is no longer asked for. Nothing that part (a) builds is thrown away then. If they stay, `new` follows the same rule as the others. The call counts that stage 3 waits for do not change: they count user-written constructors either way.

## Measurements

Main at 6788b8f0, OTP 28.5, 4 virtual CPUs on a shared host. "Prototype" is part (a) in the real compiler and runtime: branch `claude/bt-7018-step0-prototype`, commit ce1e7973. Scripts and method: `benchmarks/constructors/README.md`.

Main and prototype took turns, 4 runs each of 3 code layouts and 7 rounds. The times are medians over the 12 layouts. Single layouts differ by up to a factor of two between runs, so only the large differences mean something. Reductions do not vary.

| Send | Main, ns | Prototype, ns | Reductions, main → prototype |
|---|--:|--:|--:|
| `Foo new`, literal class | 39 | 34 | 3 → 3 |
| `Foo new`, class in a variable | 188 | 156 | 19 → 19 |
| `Foo new: #{…}`, literal class | 342 | **220** | 51 → **33** |
| `Foo new: #{…}`, class in a variable | 389 | 363 | 49 → 49 |
| `Dictionary new: #{…}`, literal class | 203 | **29** | 21 → **3** |
| `Dictionary new: #{…}`, class in a variable | 195 | 163 | 19 → 19 |
| `Set new` (its own proven `class new`), literal class | 151 | 149 | 24 → 24 |
| `Set new`, class in a variable | 165 | 161 | 22 → 22 |
| `Announcer new` (its own, not proven: runs in the owner), literal class | 5673 | 6038 | 76 → 76 |
| `Announcer new`, class in a variable | 5661 | 5866 | 74 → 74 |
| `self new`, through a class method | 244 | 217 | 17 → 17 |
| `self new: #{…}`, through a class method | 166 | 168 | 14 → 14 |

- **No send of `new` or `new:` got slower that can be told from the noise.** Three more runs of the two `Announcer` rows alone, taking turns, gave 5.5 to 5.6 µs on main and 5.5 to 5.9 µs on the prototype. Its reductions are the caller's only. A first version of the prototype looked the method up twice in the owner and was 1 µs slower there; the look-up has to be remembered, as it now is.
- A literal `new:` compiled by the prototype and run on **main's runtime** answers the same, but takes about 605 ns and 74 reductions, because it asks for its key each time.

What the ordinary route costs **without** the direct paths of §2, on main:

| Send | Main, ns | Ordinary class method only, ns |
|---|--:|--:|
| `Foo new`, literal class | 39 | 531 |
| `Foo new`, class in a variable | 188 | 586 |
| `Foo new: #{…}`, class in a variable | 389 | 754 |

**Behaviour of the prototype.** All 12 377 BUnit tests and 239 stdlib tests pass. Of the 17 792 runtime tests, 10 fail: they build classes by hand with the facts that go, or without the methods that the facts describe. One of 2 286 compiler tests fails (the slow corpus tier was not run): the one that pins a literal `new:` to the slower route. Checked by hand on both builds:

- the `new:` of `InstNew` answers `InstNew(x: 5)` on the prototype, and 42 on main;
- a `new:` added to a superclass at run time is found by the subclass on the prototype (BT-6859), and raises on main;
- abstract classes, `Queue new:`, `Integer new:`, `Reference new:` and `new:` with an argument that is not a map raise the same error text on both.

The BUnit and stdlib suites ran on a version of the prototype that let an abstract class run its own `class new`; nothing in them depends on that. The one runtime test that does was run again after the refusal was put back.

**Not built:** the generated functions for a class with an instance method `new`, and the error for an override from before the seal (§1).

**Mixes.** `compat.sh` loads classes and callers compiled before and after the change into one running node, in six mixes, with 17 sends and Erlang calls each. With the prototype, on main's runtime and on its own, all 204 checks are right. With thin spawn functions (part b) beside main's runtime, all 102 are. The mixes cover plain `Value` classes and one actor. Abstract parents, `native:` classes and a class with its own `class new` are conditions in [Implementation](#implementation).

**Spawn (part b)** is measured on main's generated code, rewritten. Starting and stopping an actor took 10 to 12 µs, and two runs of the same code differ as much as the variants do. Reductions are exact:

| `Counter spawn stop`, literal class | Reductions |
|---|--:|
| main | 118 |
| thin `spawn/0` (proposed) | 119 |
| call site calls the runtime function with class and module | 118 |
| call site passes only the class; module and abstract flag are looked up | 129 |

For comparison, today's spawn with the class in a variable takes 230.

**Compiled standard library**: 138 modules, 12 with spawn functions (7 actor classes, and 5 protocols that have no use for them).

| | Main | Thin `spawn*` (part b) | No `new/1` or `spawn*` at all |
|---|--:|--:|--:|
| All `.beam` files, bytes | 3 790 264 | −0.4% | −1.2% |
| BEAM code in them, bytes | 403 225 | −2.4% | −5.5% |
| The 12 modules, `.beam`, bytes | 367 220 | −4.1% | −5.6% |
| The 12 modules, BEAM code, bytes | 61 678 | −16% | −21% |

Core Erlang to BEAM on one core took 8.3 s, and 8.1 s with thin functions. That is within the noise. Part (a) adds a few bytes at each literal `new:`. **Size and compile time are not reasons for this decision.**

## Prior Art

- **Smalltalk.** The split is Smalltalk's own. In Pharo `new` is `^ self basicNew initialize`, and `basicNew` allocates and is [not meant to be overridden](https://scg.unibe.ch/download/lectures/sma/SMA-03-Metaclasses-Gt.pdf). The split exists so that a class can override `new` and still allocate. A Beamtalk class never needs both: `Value` seals `new`, and its defaults are declared with its fields. So we take the ordinary look-up from Smalltalk, and not the second name.
- **Ruby** separates `allocate` from `new`, as messages. Extension authors [often have to block `allocate`](https://bugs.ruby-lang.org/issues/21963) for native types, which is a reason not to add such a message.
- **Newspeak.** A class header [names its own factory message](https://mzimmerm.github.io/2023/10/newspeak-a-few-notes). Beamtalk's keyword constructors play that part. Removing `new` would be a different language.
- **Elixir** generates `__struct__/0` and `/1` per struct and keeps [construction from a run-time value](https://elixir.hexdocs.pm/structs.html) in one library function, `Kernel.struct/2`. That is the shape of `new/0` and the shared check-and-merge here.
- **Erlang/OTP** starts every process of a kind through one function that takes the module (`gen_server:start_link/3`), and modules usually export a thin `start_link` over it. §3 is that. The manual [discourages `$handle_undefined_function`](https://www.erlang.org/doc/apps/kernel/error_handler.md) in ordinary code and says that Dialyzer and Xref do not support it. That is why §4 keeps real functions.

## User Impact

- **Newcomer:** nothing to learn. `Point new` and `Counter spawn` answer what they did. An instance method that happens to be called `new` no longer breaks the class.
- **Smalltalk developer:** `class new` is overridden and inherited like any method. They may look for `basicNew`; `Value new` stays sealed, with the error that proposes a constructor of another name.
- **Erlang developer:** existing calls work as before. In a stack trace a failed spawn has one more runtime function; the error still names the class.
- **Operator:** nothing changes with part (a). Part (b) raises `module_abi`, as the last two changes of that number did: a module from another version is refused with a clear error, and a normal build or upgrade never meets that.
- **Tools:** `new` and `spawn` have one meaning and one source, so there is less to special-case in completion and senders. The function names in a compiled module do not change.

## Alternatives Considered

What each does to the bugs. "Fixed" means a rule was added for that route; "cannot happen" means there is no second meaning to confuse.

| Bug | A: ordinary look-up (proposed) | B: today, bugs fixed | C: A, with a separately named allocator |
|---|---|---|---|
| BT-4029 | cannot happen: a user's method always gets its class | fixed | as A |
| BT-4479 | cannot happen: one look-up | fixed by a fact and a chain walk | as A |
| BT-4588 | cannot happen: extensions are in the look-up | fixed by a rule for extensions | as A |
| BT-4738 | cannot happen: `self new` asks the same look-up | fixed by a second rule for `self` | as A |
| BT-7015 | cannot happen for a send: the method is called with its class. The short cut through `new/0` needs the fix of PR #7134 | fixed by PR #7134 | as A |
| BT-6859 | cannot happen: run-time methods are in the look-up | open, needs one more rule | as A |
| Instance method `new` | cannot happen once the class is compiled again | open, needs its own fix | as A |

### B: keep today's design and fix the bugs

Cheapest now. Five of the bugs are fixed. But each fix added a rule, and the next route or source of methods needs its own again: BT-4738 is BT-4479 on another route, and BT-6859 is still open. Literal `new:` would keep its slow route, unless it gets a guard of its own.

### C: a separately named allocator, as the issue proposes

Each class gets `'__allocate'/0`, and `new` means only the message. The names then say what they do, and a later wish to open `Value new` would find the allocator ready. Two versions of it were built as prototypes (commits e628a882 and 51815ea2). It fixes nothing that A does not fix, and it costs:

- a new call site cannot build a class compiled before the change directly, because the guard names a function that is not there. That send drops from about 40 to about 160 ns until the class is compiled again, against the rule that known sends must not get slower;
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
- **Operator:** "It is tested, the bugs are fixed, and nobody outside sees the difference. You are changing how every object in my system is made."
- **Newcomer:** "`new` already works for every class I write."

**For C:**
- **Smalltalk purist:** "`basicNew` and `new` are two ideas. Give them two names, and nobody has to know that `Value` is sealed to understand the code."
- **Language designer:** "You rely on a seal. The day someone removes it, the old confusion is back."

**For D and E:**
- **Smalltalk purist:** "A class knows its slots. Allocating from its description is what the VM does in Smalltalk. No module should need a special function."
- **Language designer:** "If the thin functions are only for old callers, you will keep them forever. Remove them once and be done."

**For the range of `module_abi`:**
- **Operator:** "I want to patch a running node with a module that my newer build machine made. Today it says no."

**Tension.** The purist wants two names, or no functions at all; the BEAM developer wants the functions that callers use to stay. The BEAM side wins here because speed is a rule and the functions are already there. The designer's point is real: a test has to hold that `Value new` and `new:` stay sealed on every route. The operator's first point is why this waits until after 0.10.0, and why the spawn part is a step of its own. What decides against B is that its bugs come from the design: seven reports have one cause.

## Consequences

### Positive
- One rule for what `new` does, on every route. The seven reports above cannot come back in a class that is compiled with the change. For classes compiled before, all but the last are covered too, because the rule is in the runtime.
- Literal `Foo new: #{…}` takes about a third less time.
- An error in place of an endless loop for an override that was compiled before the seal.
- Part (a) needs no new `module_abi`, and nothing has to be compiled again for it.
- With part (b), error texts and start logic for actors live in one place.

### Negative
- The design relies on `Value new` and `new:` being sealed. Opening them later means alternative C.
- The name `new/0` still has two bodies, depending on the class. The runtime uses the second one for the five proven constructors, and Erlang callers can meet it.
- One published fact about user constructors stays: the proof that a class's own `class new` may run in the caller.
- A direct Erlang call still ignores an inherited constructor.
- `new` still has direct paths of its own for speed. It is free of special rules, not of special treatment. The refusal for abstract classes is one of those too.
- Part (b) raises `module_abi`, so everything is compiled again once. Every new version does that anyway.
- About ten runtime tests build classes by hand with the facts that go. They have to be rewritten to describe the class by its methods.

### Neutral
- `Foo new` where `Foo` is a plain `Object` class stays a compile error, and `Value new` stays sealed.
- Keyword constructors (`Point x: 1 y: 2`) are unchanged.

## Implementation

Sizes are S, M, L as used for issues. Every step passes the full test suites by itself.

**Step 0 (done): the prototype.** The look-up, the memo, the key for `new:` and the literal call site are built in the real compiler and runtime, on the branch `claude/bt-7018-step0-prototype`. Results are under [Measurements](#measurements).

**Part (a), one release, `module_abi` unchanged**
1. (M) All look-ups of `new` and `new:` through the one rule. Places that read or probe a module's constructor today and have to change or be checked, all in `runtime/apps/beamtalk_runtime/src` unless noted: `beamtalk_class_dispatch`, `beamtalk_class_shadow_flags:static_call_ref/4`, `beamtalk_class_constructor`, `beamtalk_class_instantiation` (among them `compute_is_constructible`, which knows actors by an exported `spawn/0`), `beamtalk_class_dispatch_caller:module_gone/2`, `beamtalk_value_shape`, `beamtalk_shape_migration`, and `runtime/apps/beamtalk_stdlib/src/beamtalk_test_case.erl`. A line in `just lint-banned-patterns` then keeps direct calls and probes of a module's `new` to one runtime module. This step fixes BT-6859 by itself.
2. (S) The compiler: the guard for literal `new:` (`dispatch_codegen/class_send.rs`), and `new/0` and `'__new_unchecked'/1` also for a class with an instance method `new` (`value_type_codegen`).
3. (S) `Value`'s own method raises for a class that publishes its own `class new` (§1).
4. (S) Delete the rules that nothing reads any more: `inherits_user_class_new`, `chain_has_user_new1`, `has_class_new_in_chain`, the `instantiate` kind of `beamtalk_class_constructor`. `direct_constructors`, `defines_user_class_new0` and the compiler's chain query stay.

**Part (b), its own issue, with the next change that raises `module_abi`**

5. (M) `spawn_instance/4`, one raising function, thin spawn functions: `gen_server/spawn.rs`, `native_facade.rs`, `actor_codegen.rs`. `MODULE_ABI` up by one.

Conditions for part (a):
- every bug above has a test on every route: literal, variable, `self`, `super`, `perform:`, from Erlang;
- **the seal on every route** is one named test: a subclass, an extension and a `ClassBuilder` that try to give a `Value` class its own `new` or `new:` are refused, and a compiled module that has one anyway ends in the error of §1, within a time limit;
- an abstract class is refused, with a `class new` of its own, with an inherited one, and with none;
- `Queue new: #{}`, `Integer new: #{}` and `Dictionary new:` answer or raise what they do today, on modules from before and after the change;
- a reload that adds or removes a `class new`, an instance method `new` or the word `abstract` takes the keys away, also in subclasses;
- `compat.sh` with modules from the previous release, among them an abstract parent, a parent in the standard library, a keyword constructor and a class with its own `class new`;
- `benchmarks/constructors` shows no row slower than before, and no more reductions for any send of `new` or `new:`.

For part (b):
- a supervised child whose factory answers `SomeNativeActor spawn` is restarted after a crash, with the class written literally and in a variable;
- a class reloaded as abstract is not started by a call site compiled before;
- `spawn` with a literal class costs at most one reduction more.

## Migration Path

No source has to change. Three answers change:

- A value class with an instance method `new` gets working constructors (table in [Context](#context)).
- A `new:` that is added to a superclass at run time is found by its subclasses (BT-6859).
- An override of `Value new` that was compiled before the seal raises an error, where it could loop for ever.

Erlang code can stay as it is; `beamtalk_native_api:send/3` is still the better call, because it sees inherited constructors.

If the owner chooses that an abstract class may answer `new` with a `class new` of its own (question 4), that is a fourth change: `Fac new` then answers what the method answers, where today the compiler and the runtime refuse it.

## Open Questions for the Owner

1. **One ordinary look-up for `new` (A), rather than fixing today's design (B)?** Recommended: yes. Seven reports have one cause, and two of them are still open.
2. **Without a separately named allocator, although BT-7018 proposes one?** Recommended: yes, leave it out, as long as `Value new` and `new:` stay sealed. It fixes nothing more, and new call sites would be slow on classes compiled before. If you expect to open `Value new`, choose C now.
3. **The constructors (part a) alone, with `module_abi` unchanged and the check left exact, rather than a range over two releases?** Recommended: yes. Part (a) works in both directions without a new number, and in normal use nobody loads a module from another compiler version.
4. **Does an abstract class with a `class new` of its own, or an inherited one, keep refusing `new`?** Recommended: yes, as today. The compiler and the language reference say so now, and it can be opened later without breaking anyone. If you prefer "a method that is found runs", the compiler's check and the reference change too, and an abstract subclass of `Announcer` can then be instantiated.
5. **Do the thin spawn functions (part b) at all, as a later issue of their own?** Recommended: yes, but only together with the next change that raises `module_abi` anyway. They fix no bug. They put the start of an actor in one place and make the 12 standard modules with spawn functions 4% smaller. `spawn` with a literal class then costs 119 reductions in place of 118; no time difference could be measured.

Stage 3 of ADR 0167 (BT-6716) is not a question any more: part (a) neither needs it nor builds anything that it would delete, so either can come first.

## References
- Related issues: BT-7018; BT-4029, BT-4479, BT-4588, BT-4738, BT-7015, BT-6859; BT-5986, BT-6058; BT-6706, BT-6714, BT-6716, BT-7047
- Related ADRs: ADR 0013, ADR 0125, ADR 0129 §6, ADR 0153, ADR 0166 §6a, ADR 0167 §4
- Measurements and prototype: `benchmarks/constructors/`
