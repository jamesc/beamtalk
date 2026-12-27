%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_derived_cache).

%%% **DDD Context:** Object System Context

-moduledoc """
Memo table for facts *derived* from `beamtalk_class_metadata` rows: answers
that are a pure function of the class table but cost more than one ETS read
to compute (a superclass-chain walk, a CamelCase → snake_case module-name
conversion), and sit on hot dispatch paths.

Added for BT-4064: a dynamic send to a tagged-map Value instance used to
rebuild the class's module name from strings and walk its superclass chain
(to rule out `Exception`) on **every** send, ~1 µs per getter. With this
cache the steady-state cost is one `persistent_term` read and one
ETS read.

## API

* `fetch/2` — generic memo: `fetch(Key, Compute)` returns the cached value
  for `Key`, or runs `Compute()` and caches its result.
* `fetch/3` — the same, with a `Valid` check applied to a cached value
  before it is served (for facts that also depend on state this cache does
  not track, such as whether a module is loaded). A hit that fails it is
  recomputed and the entry overwritten.
* `inherits_from/2` — cached `beamtalk_class_registry:inherits_from/2`,
  the shared hierarchy helper for standalone hierarchy checks (BT-4065:
  class references, `isKindOf:`, `Result`). The Value send path does not
  call it: it memoises its Exception bit as part of its own
  `{tagged_class_dispatch, Class}` entry, so one hit answers everything.

Keys are caller-chosen terms; namespace them with a leading tag
(`{inherits_from, Class, Ancestor}`, `{tagged_class_dispatch, Class}`,
`{instance_method_info, Class, Selector}`, `{class_object, Class}`,
`{defining_method, Class, Selector}`, `{signal_match, ErrorClass, Filter}`
(whether a signalled `ErrorClass` is caught by `on: Filter do:`,
`beamtalk_exception_handler:matches_class/2`, BT-6688), `{is_kind_of, Class, Behaviour}`,
`[ClassName | Selector]` (the class-method owner memo: a cons cell, so it
collides with no tagged key; every class send held in a variable builds and
copies it, and a tagged tuple would cost two heap words more per send, BT-5267),
`{inherited_target, Class, Selector}`, `{super_owner, Class, Selector}`, `{class_super, Class, Selector}`, `{declared_fields, Class}`, `{actor_chain, Class}` (which `initialize` methods an
actor's start runs and what else its chain decides, `beamtalk_actor_chain:facts/1`,
BT-7119), `{declared_fast, Class, Keys}` (BT-6058),
`module_to_class_map` (a bare atom: the whole module -> class-name map),
`{module_class, Module}` (one module's `{ok, Class} | not_found` answer behind
`beamtalk_class_registry:class_name_for_module/1`, derived from the map;
`not_found` is cached on purpose, unlike `inherits_from/2`'s unregistered
names: foreign modules (`lists`, `gen_server`, supervisor callbacks) are the
common miss, and a miss that bypassed the cache would copy the whole map. The
rows are bounded by the distinct module atoms asked about and flushed by the
next class write),
`{direct_constructor, ClassName, Selector}`, `{plain_constructor, Class, Selector}`,
`{json_mapping, Class}` (a `JsonMappable` class's validated `JsonMapping`,
`beamtalk_json_mapping:cached/2`, BT-5191)).
`direct_constructor` is the verdict for a direct call of `new`/`new:`
(`beamtalk_class_dispatch:lookup_direct_constructor/3`): the class, its tag
and the module whose `new/0`/`new/1` may build in the caller, or `error`,
before the per-send `direct_call_ok/2` and export checks.
`declared_fields` is the full declared field set (own, inherited and `late`
names) that `beamtalk_class_instantiation:check_init_args/5` validates a
`new:`/`spawnWith:` map against (BT-4281); only a completed superclass walk
is cached, never its `BaseState`-derived `not_found` fallback.
`instance_method_info` is `beamtalk_method_resolver:instance_method_info/2`,
the dispatch-time method lookup behind
`beamtalk_primitive:runtime_instance_method/2`; `class_object` is the
first-class class object `beamtalk_primitive:class_of_object_by_name/1`
answers; `defining_method`
is the send-path hierarchy resolution behind `beamtalk_dispatch:lookup/5`;
`is_kind_of` is `Object>>isKindOf:`'s decided answer for an instance of
`Class` (`beamtalk_behaviour_intrinsics:objectIsKindOf/2`, BT-4221); the `[ClassName | Selector]` owner
memo is the class-side twin of `defining_method`, the defining class and
module a dynamic class-side send runs in the caller
(`beamtalk_class_dispatch:class_send/3`, ADR 0142 §2), or its `decline`
(cached too, flushed by the next class write).
The `instance_method_info` key caches
misses too (a selector no class in the chain defines, e.g. a DNU
or `respondsTo:` probe), so the table holds up to one row per class and
selector atom sent through that path; selectors are existing atoms, and the
next class write flushes them all. The `defining_method` key caches hits
only; a miss re-walks so errors keep their exact shape.
`super_owner` (BT-6570) is the owner a `super` send of `Selector` from
`Class` reaches (`beamtalk_dispatch:super_target/2`), tagged `value` when a
value-context send may call its state-less `dispatch/3` directly; like
`defining_method` it caches hits only and re-checks the owner's `dispatch/4`
export on a hit.
`class_super` (BT-7055) is its class-side twin, the class and module whose class
method a class-side `super` send of `Selector` in `Class` reaches
(`beamtalk_class_dispatch:class_super_dispatch/4`). It caches hits only too, and
needs no export check: the call into the module loads a purged one.
`inherited_target` (BT-4280, BT-4260) is the verdict a compiled class's
default dispatch arm asks first (`beamtalk_dispatch:inherited_target/2`):
`{compiled, Owner, Module}` when an inherited send may call the owner's
compiled `State`-threading method directly (an actor's `dispatch/4` arm),
`{value, Owner, Module}` when it may call the owner's state-less `dispatch/3`
directly (a value-type `dispatch/3` arm), else `slow`. All are cached (an
unregistered class is not), and a `compiled` hit re-checks the module's
`dispatch/4` export (a `value` hit needs no check; its remote call loads it).

## Warm tier (BT-5987)

A hit used to cost one generation read plus one `ets:lookup/2`, which copies
the stored value out of the table. A key that is fetched a second time in
the same generation is now also *promoted* into `persistent_term` under
`{beamtalk_class_derived_cache, warm, Key}` as `{Generation, Value}`. Steady state is then
`persistent_term:get` (no copy) + `persistent_term:get` of the generation (BT-6629): no ETS
access at all. A warm entry is served only when its generation equals the
current one, exactly the rule ETS entries follow, so every invalidation
argument below holds unchanged for it.

Cost model for the rewrite: `invalidate/0` writes **no** `persistent_term`
(it only bumps the counter), so class writes and hot reload cost what they did
before. A stale warm entry is replaced lazily, by the first fetch of that key
after the write that found it in ETS again. Replacing a `persistent_term`
value triggers a global GC: about 0.1 to 0.3 ms on an idle node (see
`beamtalk_class_shadow_flags`), but the writer waits until every process has
been scanned, so on a busy node with many processes it is milliseconds to
hundreds of them, and puts are serialised, so even a put of a new key can wait
behind a GC in flight (BT-6104). The fetcher is a dispatch path, so it never
writes the entry itself: it is served from ETS, and one short-lived process at
a time writes the promotion (`promote_off_caller/4`). A promotion is therefore
visible shortly after the fetch that earned it, not at once. At the node's process
limit that process cannot start: the key stays ETS-only until a fetch that finds
room (BT-6884). The one write a
fetcher still makes is the rare same-generation repair after a failed `Valid`
check. The number of rewrites after one class
write is the number of *distinct hot keys* the program touches next, each
paid once (concurrent fetchers of one key do not rewrite an entry that already
holds the current generation): a key fetched only once per generation is never
promoted. The tier holds at most `?MAX_PROMOTED` keys. The count is a budget,
not an exact tally (two processes promoting one new key at once count it
twice) and keys are never erased, so the keys of classes that are created and
then destroyed stay counted: once the budget is spent the tier degrades to
ETS-only for keys not already promoted, which costs speed, never correctness.

## Invalidation

Every write that can change a class's `module`, `superclass` or published
method records — `beamtalk_class_metadata:publish/3` (registration, hot
reload, redefinition, rename), `publish_update/2` (instance-side method
records, every `beamtalk_class_publish:publish_reflection/1`: `remove_class_method`;
instance variables, which the `declared_fields` memo reads) and
`delete/1` (removal), plus the
(re)creation of the metadata table itself — calls `invalidate/0` *after* the
write has landed. So do the class-side writes the `class_method_owner` memo
reads: `publish/3` and `publish_update/2` (an ADR 0084 fun's selector, the
process-bound selectors and the constructor facts, BT-4409 and BT-4479).
Invalidation is global, not per class: a derived fact about
class C can depend on any of C's ancestors' rows, and class writes are rare
(load / reload time), so a global flush is both correct and cheap.

Correctness against concurrent readers comes from a generation, not
from the flush. A reader takes the generation *before* it reads the
metadata it derives from and stores the entry tagged with that generation; a
hit requires the stored generation to equal the current one. If a write
lands while a reader is computing, the writer's bump makes the reader's
entry stale on arrival, so a computation that saw pre-write data can never
be served after the write. The `ets:delete_all_objects/1` in `invalidate/0`
only reclaims memory.

Every tier (the ETS rows, the warm entries and the per-process memos outside
this module) is tagged with one generation, the memo generation below (BT-6629).
It is a small negative integer in `persistent_term`, so reading it is one BIF
and the ETS tier, the warm tier and `fetch_cold` each cost that one read.

The `atomics` ref in `persistent_term` under `?DERIVED_CACHE_GEN_KEY` (written
once, at first `new/0`; never updated, so no global GC) no longer holds the
generation that anything reads. Slot 1, the retired counter, is still bumped by
`invalidate/0`, for a hot code upgrade: a caller module (`beamtalk_dispatch`,
`beamtalk_class_instantiation`) inlines the warm-tier hit rule from the
`.hrl`, so after an in-place load it can still run the old rule, which compares
a warm entry's tag against slot 1. An entry the old version stored is tagged
with a counter value and must not outlive a class write there. The new rule
cannot serve one (its generation is negative, the counter's values are not),
and an old caller cannot serve a new entry (negative, never equal to the
counter). Drop slot 1 and its bump in a later release, once no node can run an
old caller. The other slots are live: slot 2 counts the warm-tier keys, slot 3
is the promotion claim, slot 4 the time of the last `invalidate/0` and slot 5
the time of the last promotion (BT-6608); they are read only when a stale or
missing warm entry is being promoted, never on a hit.

## The memo generation (BT-6608)

`generation/0` is the tag every per-process memo outside this module carries
(the Value send path, `beamtalk_default_method`) and, since BT-6629, the one
this module's own ETS and warm tiers carry. It is a small negative integer in
`persistent_term` under `?DERIVED_CACHE_GENERATION_KEY`. A hit reads one BIF
(`persistent_term:get/2`, ~11 ns). The retired counter cost two
(`persistent_term:get/2` for the ref, then `atomics:get/2`): about 40% of an
untyped Value send's cost was that read (ADR 0166, Decision 3). Replacing a
`persistent_term` value whose old value is an immediate does no global GC, so
the advance itself is a few microseconds for every process on the node.

What it costs a writer (the trade for the send path's saving). An
`invalidate/0` used to be an `atomics:add/3` and an ETS flush, about 9 us.
Now it also waits for the advance, and two things in that wait grow with how
busy the node's schedulers are: the spawned helper has to be scheduled, and
the `persistent_term:put/2` returns only once every scheduler has passed a
thread-progress point. Measured on a 4-vCPU container: about 10 us on an idle
node, about 250 to 400 us with every scheduler busy (a no-op
`spawn_monitor/1` round trip 90 to 170 us, the put 150 to 200 us). Loading the
runtime and the whole stdlib takes as long as before.

`persistent_term` puts are also serialised, so the advance can queue behind a
global GC already in flight, and the warm tier's promotions are such GCs (one
per hot key after each invalidation). So no promotion starts within
`?PROMOTION_QUIET_MS` of an `invalidate/0`: the writes of a burst (a reload, a
project sync) do not alternate with GCs, and a key is promoted by its first
fetch after the window. Writes that keep coming faster than the window would
otherwise switch the warm tier off for as long as they last, so one promotion
still starts when none has for `?PROMOTION_MAX_GAP_MS`. (In the node's first
100 ms both times read 0, so promotions wait then too: harmless.) With two processes fetching 50 hot keys in a loop and
1,000 (50,000) other processes, 200 invalidations 2 ms apart took a median of
720 us (692 us) each without the window and 598 us (383 us) with it. A write
that lands after the window can still wait for the one promotion in flight.
(On a node upgraded in place from a version whose counter array has no slots 4
and 5, there is no window.)

`invalidate/0` advances it, after the write has landed and before it flushes
ETS: a reader that read the old value stores an entry that is stale on arrival,
whether it lands before or after the flush.

Each advance puts a value the key never had before (`advance_memo_generation/0`),
so writers need no lock: a value is visible over one stretch of time only, and an
entry or memo tagged with the value that is visible now was derived after every
write that has returned. The values are negative, so none equals a counter value
(those are non-negative) still held by an entry or memo written by an older version
of this module before a hot code upgrade. They say nothing about order: two
concurrent writers can put theirs in either order, so compare with `=:=` only.

The advance runs in a short-lived process that `invalidate/0` waits for, so it
completes even if the caller dies. On a node at its process limit there is no room
for one, and the caller puts the value itself (BT-6917): a class write whose
metadata has landed must never leave the old generation behind. `pause/0` and the
process that ends a pause always put it themselves.

After a hot code upgrade from a version without the key, `generation/0`
answers `undefined` until the next `invalidate/0` creates it, or the first `fetch`
after this version has counted a class load (`resume/0`): memoise nothing,
every send takes the slow path, and `fetch/2,3` and `fetch_cold/2,3` compute on
every call (BT-6629, they used to be unaffected). A class load or reload, which
is what an upgrade is followed by, creates it.

While a class module's `-on_load` runs, its class's row is published but its new code is not
current yet, so an answer that asks the module comes from the code being replaced. The cache
is paused then (`pause/0`, `beamtalk_code_switch`): there is no generation, as after the hot
upgrade above, so nothing is stored and a hit still costs the same reads (BT-6956).

Facts that also depend on code-loading state (whether a module is loaded)
are not tracked by this invalidation; callers that cache such facts must
re-validate them on a hit with `fetch/3` (see
`beamtalk_primitive:tagged_class_dispatch/1`).

**Only the `beamtalk_class_metadata` API may write the metadata table.** A
raw `ets:insert`/`ets:delete` on it bypasses `invalidate/0`; code that must
do one (test fixtures restoring a snapshot) has to call `invalidate/0`
itself. The two tables are created together by `beamtalk_class_metadata:new/0`,
so they share an owner and heir and are lost together.
""".

-include("beamtalk_class_derived_cache.hrl").

-export([
    new/0,
    invalidate/0,
    pause/0,
    resume/0,
    is_paused/0,
    delete_module_code/1,
    fetch/2,
    fetch/3,
    fetch_cold/2,
    fetch_cold/3,
    generation/0,
    fetch_registered/3,
    inherits_from/2
]).

%% `fetch/2` is a hot dispatch path (BT-4300's in-caller class send): inline
%% its `fetch/3` body and the trivial validity check.
-compile({inline, [fetch_valid/3]}).

-define(TABLE, beamtalk_class_derived_cache).
-define(GEN_KEY, ?DERIVED_CACHE_GEN_KEY).
%% BT-5987: slot 1 of the counter array is the generation, slot 2 counts the
%% keys promoted into `persistent_term` (the warm tier, see the moduledoc).
-define(GEN_SLOT, ?DERIVED_CACHE_GEN_SLOT).
-define(PROMOTED_SLOT, 2).
%% 1 while a promotion is in flight, else 0 (`promote_off_caller/4`).
-define(PROMOTING_SLOT, 3).
%% When the last `invalidate/0` ran, in ms since the node started (BT-6608).
-define(INVALIDATED_AT_SLOT, 4).
%% No promotion starts this soon after an `invalidate/0` (BT-6608): a burst of
%% class writes must not alternate with the global GCs promotions cost, since
%% each write's memo-generation put would queue behind one.
-define(PROMOTION_QUIET_MS, 100).
%% When the last promotion started, in ms since the node started (BT-6608).
-define(PROMOTED_AT_SLOT, 5).
%% ... but one promotion still starts if none has for this long, so writes
%% that keep coming do not switch the warm tier off.
-define(PROMOTION_MAX_GAP_MS, 1000).
%% Upper bound on warm-tier keys. A key is only ever replaced, never erased
%% (an erase is a global GC too), so this bounds the literal area a node that
%% creates many short-lived classes can accumulate. Keys past it stay ETS-only.
-define(MAX_PROMOTED, 4096).
-define(PT_KEY(Key), ?DERIVED_CACHE_WARM_KEY(Key)).
%% The loads of class modules (`pause/0`): an `atomics` array, so that it depends on no process.
%% How many have started, and how many of those had their code switched when that was last looked
%% at. The caches are paused while the two differ. A count to lower at the end of each load would
%% be wrong for good once a process that has to lower it is killed.
-define(LOADS_KEY, {beamtalk_class_derived_cache, loads}).
-define(STARTED_SLOT, 1).
-define(SETTLED_SLOT, 2).
%% Held while that array is made.
-define(LOADS_LOCK, beamtalk_class_derived_cache_loads).
%% In the process dictionary of an `-on_load` that has paused the caches.
-define(PAUSED_BY_LOAD, {beamtalk_class_derived_cache, paused}).
%% The name of the process that ends the pauses (`settler/0`).
-define(SETTLER, beamtalk_class_derived_cache_settler).
%% Versions up to 0.11 had such a count of pauses here (`old_version_paused/0`).
-define(OLD_PAUSES_KEY, {beamtalk_class_derived_cache, pauses}).

-doc """
Ensure the cache table and generation counter exist (idempotent).

Called from `beamtalk_class_metadata:new/0`, so the table is created by the
same process, at the same time, and with the same heir as the metadata table.
""".
-spec new() -> ok.
new() ->
    ensure_generation(),
    %% Only when missing: `new/0` runs in every publish, and an
    %% advance flushes every memo on the node. A recreated metadata table
    %% invalidates (`beamtalk_class_metadata:new/0`), which advances it.
    ok =
        case ?DERIVED_CACHE_GENERATION of
            undefined ->
                advance_memo_generation();
            _ ->
                ok
        end,
    beamtalk_ets_heir:ensure_shared_table(?TABLE, [
        set, public, named_table, {read_concurrency, true}
    ]).

-doc """
Invalidate every cached entry. Call *after* the metadata write that makes
them stale has landed (see the moduledoc).
""".
-spec invalidate() -> ok.
invalidate() ->
    case persistent_term:get(?GEN_KEY, undefined) of
        undefined ->
            ok;
        Ref ->
            %% Nothing reads slot 1 any more (BT-6629); it is bumped so a
            %% caller module not yet upgraded in place cannot serve a warm
            %% entry an older version stored (see the moduledoc).
            atomics:add(Ref, ?GEN_SLOT, 1),
            note_invalidated(Ref)
    end,
    %% Advance first, then flush: an entry stored after the flush by a reader
    %% that read the old generation is stale on arrival. Advance whether or not
    %% the counter array exists: a memo may be tagged with this generation.
    ok = advance_memo_generation(),
    try
        ets:delete_all_objects(?TABLE),
        ok
    catch
        error:badarg -> ok
    end.

-doc """
Cache nothing while the calling process, the `-on_load` of a class module, is under way, and
until the module's new code is current. See `beamtalk_code_switch`.

There is no generation meanwhile, so `fetch` and every per-process memo compute each time. An
answer whose computation began before the pause is stale on arrival afterwards.

`system_limit` when the node has no room for the process that ends the pause (`resume/0`). The
caches stay paused then, until a reader finds room for it.

The `beamtalk_code_switch` of versions up to 0.11 calls this from a process of its own, for an
`-on_load` that waits for it: that is as good.
""".
-spec pause() -> ok | system_limit.
pause() ->
    case loads() of
        system_limit ->
            system_limit;
        Loads ->
            %% First: the settler takes a load it counts to be marked.
            put(?PAUSED_BY_LOAD, true),
            ok = atomics:add(Loads, ?STARTED_SLOT, 1),
            ok = put_generation(),
            resume()
    end.

-doc """
Make sure that a pause ends: start the process that ends it, unless there is one.

`pause/0` calls this, and so do `fetch` and `is_paused/0` when they find the caches paused. The
process may have been killed, and nothing is lost with it: what it does can be found out again
at any time. It is right to call this too early or too often, as the `beamtalk_code_switch` of
versions up to 0.11 does.

Do not call it from another module: in those versions it ends one pause at once, and on a node that
is being upgraded that version can still be there.
""".
-spec resume() -> ok | system_limit.
resume() ->
    case unsettled() andalso whereis(?SETTLER) =:= undefined of
        true ->
            case beamtalk_late_spawn:attempt(fun() -> spawn(fun settler/0) end) of
                {ok, _Pid} -> ok;
                system_limit -> system_limit
            end;
        false ->
            ok
    end.

%% Paused, or a settler was killed after it noted the loads and before it put a generation.
-spec unsettled() -> boolean().
unsettled() ->
    paused() orelse
        (?DERIVED_CACHE_GENERATION =:= undefined andalso
            persistent_term:get(?LOADS_KEY, undefined) =/= undefined).

-doc """
Return the cached value for `Key`, computing it with `Compute` on a miss.

`Compute` returns `{cache, Value}` to have `Value` stored, or
`{nocache, Value}` for an answer that must not be memoised (e.g. one derived
from a class that has no metadata row yet, whose later registration is the
event that would invalidate it — but whose current answer came from the code
path, not the class table). Without the cache table or counter (before
`new/0`, or mid-teardown) every call computes.
""".
-spec fetch(term(), fun(() -> {cache | nocache, Value})) -> Value.
fetch(Key, Compute) ->
    ?DERIVED_CACHE_WARM(Key, Value, Value, fetch_valid(Key, Compute, always)).

-doc """
`fetch/2` without the warm tier (BT-5987): a hit is one ETS read and the key
is never promoted into `persistent_term`.

For a caller that pins its per-call read budget. The in-caller class-send
owner memo (`[ClassName | Selector]`, BT-5267) reads exactly the generation and
the defining class's derived flag from `persistent_term`
(`beamtalk_class_in_caller_tests`).
""".
-spec fetch_cold(term(), fun(() -> {cache | nocache, Value})) -> Value.
fetch_cold(Key, Compute) ->
    case ?DERIVED_CACHE_GENERATION of
        undefined ->
            compute_only(Compute);
        Gen ->
            fetch_ets(Key, Gen, Compute, always, cold)
    end.

-doc """
`fetch_cold/2` with a validity check on hits, like `fetch/3`: a cached value
for which `Valid(Value)` is false is recomputed and the ETS row overwritten.
Neither a hit nor a repair touches the warm tier, so a repair on a caller's
path never pays the global GC of a `persistent_term:put/2` (BT-6104).

For a fact whose validity is checked on every read against state that changes
without a class write (e.g. the loaded-module list), so repairs are frequent.
""".
-spec fetch_cold(term(), fun(() -> {cache | nocache, Value}), fun((Value) -> boolean())) -> Value.
fetch_cold(Key, Compute, Valid) ->
    case ?DERIVED_CACHE_GENERATION of
        undefined ->
            compute_only(Compute);
        Gen ->
            fetch_ets(Key, Gen, Compute, Valid, cold)
    end.

-doc """
`fetch/2` with a validity check on hits: a cached value for which
`Valid(Value)` is false is recomputed (and, if `Compute` says `cache`,
overwritten), so a stale entry is repaired once rather than re-derived on
every call. `Valid` is applied to cached values only, never to a value
`Compute` has just produced.
""".
-spec fetch(term(), fun(() -> {cache | nocache, Value}), fun((Value) -> boolean())) -> Value.
fetch(Key, Compute, Valid) ->
    fetch_valid(Key, Compute, Valid).

%% `fetch/3`, where `always` stands for a validity check that holds for every
%% value (`fetch/2`), so a hit calls no fun.
-spec fetch_valid(term(), fun(() -> {cache | nocache, Value}), fun((Value) -> boolean()) | always) ->
    Value.
fetch_valid(Key, Compute, Valid) ->
    %% Read the generation before computing (see the moduledoc).
    case ?DERIVED_CACHE_GENERATION of
        undefined ->
            compute_only(Compute);
        Gen ->
            case persistent_term:get(?PT_KEY(Key), undefined) of
                {Gen, Value} when Valid =:= always ->
                    Value;
                {Gen, Value} ->
                    case Valid(Value) of
                        true -> Value;
                        false -> recompute(Key, Gen, Compute, warm)
                    end;
                _ ->
                    fetch_ets(Key, Gen, Compute, Valid, warm)
            end
    end.

%% There is no generation. If that is a pause, see to it that it ends.
-spec compute_only(fun(() -> {cache | nocache, Value})) -> Value.
compute_only(Compute) ->
    _ = resume(),
    {_, Value} = Compute(),
    Value.

%% The ETS tier: a hit promotes the key into the warm tier.
-spec fetch_ets(
    term(),
    integer(),
    fun(() -> {cache | nocache, Value}),
    term(),
    warm | cold
) -> Value.
fetch_ets(Key, Gen, Compute, Valid, Tier) ->
    try ets:lookup(?TABLE, Key) of
        [{_, Gen, Value}] when Valid =:= always ->
            promote(Tier, Key, Gen, Value),
            Value;
        [{_, Gen, Value}] ->
            case Valid(Value) of
                true ->
                    promote(Tier, Key, Gen, Value),
                    Value;
                false ->
                    recompute(Key, Gen, Compute, Tier)
            end;
        _ ->
            compute_and_store(Key, Gen, Compute)
    catch
        error:badarg -> element(2, Compute())
    end.

%% A hit that failed its `Valid` check: recompute, and overwrite both tiers so
%% the repair is paid once.
-spec recompute(
    term(), integer(), fun(() -> {cache | nocache, Value}), warm | cold
) ->
    Value.
recompute(Key, Gen, Compute, Tier) ->
    case Compute() of
        {cache, Value} ->
            try
                ets:insert(?TABLE, {Key, Gen, Value})
            catch
                error:badarg -> ok
            end,
            Tier =:= warm andalso store_warm(Key, Gen, Value),
            Value;
        {nocache, Value} ->
            Value
    end.

%% Promote an ETS hit into the warm tier. Skipped when the entry already holds
%% this generation: another process promoted it, and a rewrite would only cost a
%% global GC (an older-generation process must never overwrite a newer entry).
-spec promote(warm | cold, term(), integer(), term()) -> ok.
promote(cold, _Key, _Gen, _Value) ->
    ok;
promote(warm, Key, Gen, Value) ->
    case persistent_term:get(?PT_KEY(Key), undefined) of
        {Gen, _} ->
            ok;
        Held ->
            %% The counter array holds the promotion budget and claim. Without
            %% it (never expected: `new/0` makes it before the generation) the
            %% tier is ETS-only.
            case persistent_term:get(?GEN_KEY, undefined) of
                undefined -> ok;
                Ref -> promote_held(Held, Key, Gen, Ref, Value)
            end
    end.

-spec promote_held(term(), term(), integer(), atomics:atomics_ref(), term()) -> ok.
promote_held(undefined, Key, Gen, Ref, Value) ->
    %% A new key. With the budget spent it will never be admitted, so do not
    %% spawn and copy `Value` for it on every hit: the tier degrades to
    %% ETS-only, as the moduledoc says.
    case atomics:get(Ref, ?PROMOTED_SLOT) >= ?MAX_PROMOTED of
        true -> ok;
        false -> promote_off_caller(Key, Gen, Ref, Value)
    end;
promote_held(_Stale, Key, Gen, Ref, Value) ->
    promote_off_caller(Key, Gen, Ref, Value).

%% Make the promotion in another process, never in the caller (BT-6104).
%%
%% The caller is a dispatch path, and `persistent_term:put/2` can block it:
%% replacing or erasing a term is a global GC that returns only once every
%% process has been scanned (milliseconds to hundreds of them on a busy node),
%% and puts are serialised, so even a put of a *new* key waits behind a GC
%% still in flight. A connection handler stalled over 100 ms in its first send
%% after a class load, long enough for a test that waits 100 ms for it to stop
%% to fail. The caller already has its answer from ETS; the entry is a
%% speed-up it can do without.
%%
%% One promotion is in flight at a time (`?PROMOTING_SLOT`): a hot key is
%% fetched thousands of times while its entry is being written, and each of
%% those fetches must not spawn a process and copy `Value` into it. A caller
%% that loses the claim does nothing; its key is promoted by a later fetch.
-spec promote_off_caller(term(), integer(), atomics:atomics_ref(), term()) -> ok.
promote_off_caller(Key, Gen, Ref, Value) ->
    case promotion_quiet(Ref) of
        true -> ok;
        false -> claim_and_promote(Key, Gen, Ref, Value)
    end.

-spec claim_and_promote(term(), integer(), atomics:atomics_ref(), term()) -> ok.
claim_and_promote(Key, Gen, Ref, Value) ->
    %% `badarg`: a counter array made by an older version of this module (two
    %% slots, kept across an in-place code load: `persistent_term` survives it)
    %% has no `?PROMOTING_SLOT`. Promotion is an optimisation, so such a node
    %% runs ETS-only until it restarts.
    try atomics:compare_exchange(Ref, ?PROMOTING_SLOT, 0, 1) of
        ok -> start_promotion(Key, Gen, Ref, Value);
        _Claimed -> ok
    catch
        error:badarg -> ok
    end.

%% Start the promotion for a caller that holds `?PROMOTING_SLOT`. The new process
%% releases the slot, so when it does not start (the node is at its process limit,
%% BT-6884) the caller must: the slot is one for the whole node, and one left
%% claimed ends promotion for good. The key stays in ETS, which has answered the
%% caller already, and a later fetch promotes it.
-spec start_promotion(term(), integer(), atomics:atomics_ref(), term()) -> ok.
start_promotion(Key, Gen, Ref, Value) ->
    Promote = fun() ->
        try
            promote_current(Key, Gen, Ref, Value)
        catch
            %% An optimisation: a failure leaves the key in ETS only.
            _:_ -> ok
        after
            atomics:put(Ref, ?PROMOTING_SLOT, 0)
        end
    end,
    try spawn(Promote) of
        _Pid -> note_promoted(Ref)
    catch
        error:system_limit -> atomics:put(Ref, ?PROMOTING_SLOT, 0)
    end.

%% The off-caller half of `promote/5`. The caller read `Gen` before it read
%% `Value`, and the spawn made the write later still, so check again what the
%% synchronous path checked: `Gen` must still be current (a class write since then
%% makes the entry stale on arrival), and the entry must not already hold it (a
%% rewrite is only another global GC). An entry of any other generation is stale.
-spec promote_current(term(), integer(), atomics:atomics_ref(), term()) -> ok.
promote_current(Key, Gen, Ref, Value) ->
    case ?DERIVED_CACHE_GENERATION of
        Gen ->
            case persistent_term:get(?PT_KEY(Key), undefined) of
                {Gen, _} -> ok;
                _ -> store_warm(Key, Gen, Ref, Value)
            end;
        _Newer ->
            ok
    end.

%% Put `{Gen, Value}` in the warm tier, replacing whatever is there (a repair
%% after a failed `Valid` check must overwrite an entry of the same generation).
%% A new key is admitted only below `?MAX_PROMOTED`; an existing key is always
%% replaced. `Gen` is the generation read before `Value` was derived, so a write
%% that lands now makes the entry stale on arrival.
-spec store_warm(term(), integer(), term()) -> ok.
store_warm(Key, Gen, Value) ->
    case persistent_term:get(?GEN_KEY, undefined) of
        undefined -> ok;
        Ref -> store_warm(Key, Gen, Ref, Value)
    end.

-spec store_warm(term(), integer(), atomics:atomics_ref(), term()) -> ok.
store_warm(Key, Gen, Ref, Value) ->
    PtKey = ?PT_KEY(Key),
    case persistent_term:get(PtKey, undefined) of
        undefined ->
            case atomics:add_get(Ref, ?PROMOTED_SLOT, 1) =< ?MAX_PROMOTED of
                true -> persistent_term:put(PtKey, {Gen, Value});
                false -> atomics:sub(Ref, ?PROMOTED_SLOT, 1)
            end;
        _ ->
            persistent_term:put(PtKey, {Gen, Value})
    end.

-doc """
`code:delete/1` for a module whose code a per-process memo may be calling
(BT-5988): the value-dispatch memo in `beamtalk_primitive` skips the
`function_exported/3` probe, so a deletion that does not bump the generation
would leave a warm sender calling a deleted `dispatch/3` (a raw `undef`, or a
silent autoload of a `.beam` on the code path).

Bumps the generation before the delete (so a sender that re-resolves in the
window sees a consistent answer) and after it (so a memo written in the
window is dropped). Every deletion of a class module goes through here.
Returns `code:delete/1`'s answer.
""".
-spec delete_module_code(module()) -> boolean().
delete_module_code(Module) ->
    ok = invalidate(),
    Deleted = code:delete(Module),
    ok = invalidate(),
    Deleted.

-doc """
The current memo generation, or `undefined` before `new/0`.

Every `invalidate/0` changes it, so a caller that memoises a derived fact
somewhere cheaper than this module's ETS table (BT-4416: a per-process memo
on the `equals:` send path, where one ETS read is most of the cost) can tag
the memo with the generation read *before* computing it and treat a
mismatch as a miss. A hot path reads it inline with
`?DERIVED_CACHE_GENERATION` (`beamtalk_class_derived_cache.hrl`), one
`persistent_term:get/2` (BT-6608, see the moduledoc).
""".
-spec generation() -> integer() | undefined.
generation() ->
    ?DERIVED_CACHE_GENERATION.

-doc """
Give the memo generation a value it never had, creating it if it is missing (see
the moduledoc). Returns once the new value is visible.
""".
-spec advance_memo_generation() -> ok.
advance_memo_generation() ->
    case beamtalk_late_spawn:attempt(fun() -> spawn_monitor(fun put_generation/0) end) of
        {ok, {Pid, MRef}} ->
            receive
                {'DOWN', MRef, process, Pid, normal} ->
                    ok;
                {'DOWN', MRef, process, Pid, Reason} ->
                    %% Never expected; a write that could not advance the generation
                    %% must not return as if it had.
                    erlang:error({memo_generation_not_advanced, Reason})
            end;
        system_limit ->
            put_generation()
    end.

%% Put a new generation, or `undefined` while the caches are paused. No lock is needed: each
%% put is followed by a look at the loads, and each change of their numbers by a put, so the
%% last put agrees with them. A generation that shows for a moment during a pause is gone when
%% the pause ends, and its value is never used again: also when a settler is killed before its
%% put, since a writer compares the numbers, and not only whether they make a pause.
%%
%% A cache whose entries carry another generation must ask `is_paused/0`: such a moment would let
%% it keep an old answer.
-spec put_generation() -> ok.
put_generation() ->
    Counts = counts(),
    Generation =
        case Counts of
            {Same, Same} -> unused_generation();
            _ -> undefined
        end,
    ok = persistent_term:put(?DERIVED_CACHE_GENERATION_KEY, Generation),
    case counts() of
        Counts -> ok;
        _ -> put_generation()
    end.

%% A generation this node never had. Versions before BT-6917 took the current value
%% minus one: the offset keeps clear of the ones they reached counting from -1, and
%% the gaps (2^16) of the ones they reach after a downgrade. An immediate, so that
%% replacing it costs no global GC, for the node's first 2^42 values.
-spec unused_generation() -> neg_integer().
unused_generation() ->
    -((1 bsl 40) + (erlang:unique_integer([positive, monotonic]) bsl 16)).

-doc "Whether a load has paused the caches (`pause/0`). If so, see to it that the pause ends.".
-spec is_paused() -> boolean().
is_paused() ->
    case paused() of
        true ->
            _ = resume(),
            true;
        false ->
            false
    end.

-spec paused() -> boolean().
paused() ->
    {Started, Settled} = counts(),
    Started =/= Settled.

%% How many loads have started, and how many of those are settled.
-spec counts() -> {integer(), integer()}.
counts() ->
    case persistent_term:get(?LOADS_KEY, undefined) of
        undefined ->
            case old_version_paused() of
                true -> {1, 0};
                false -> {0, 0}
            end;
        Loads ->
            %% In this order: `started` never falls, and `settled` never passes it.
            Settled = atomics:get(Loads, ?SETTLED_SLOT),
            {atomics:get(Loads, ?STARTED_SLOT), Settled}
    end.

%% Whether a version up to 0.11 has paused the caches, on a node upgraded while it runs.
-spec old_version_paused() -> boolean().
old_version_paused() ->
    case persistent_term:get(?OLD_PAUSES_KEY, undefined) of
        undefined -> false;
        Pauses -> atomics:get(Pauses, 1) > 0
    end.

%% Made by the first pause, not by `new/0`: a node that has been upgraded to this version while
%% it runs does not call that again. A process of its own makes it: a caller can have a name
%% already, and the name keeps two of them from making one each.
-spec loads() -> atomics:atomics_ref() | system_limit.
loads() ->
    case persistent_term:get(?LOADS_KEY, undefined) of
        undefined ->
            case beamtalk_late_spawn:attempt(fun() -> spawn_monitor(fun make_loads/0) end) of
                {ok, {Pid, Ref}} ->
                    receive
                        {'DOWN', Ref, process, Pid, _} -> loads()
                    end;
                system_limit ->
                    system_limit
            end;
        Loads ->
            Loads
    end.

-spec make_loads() -> ok.
make_loads() ->
    case claim_name(?LOADS_LOCK) andalso persistent_term:get(?LOADS_KEY, undefined) of
        undefined ->
            Loads = atomics:new(2, [{signed, true}]),
            %% Where such a version has paused, a load can be under way that is not counted here,
            %% and the process that would have ended its pause can be gone.
            old_version_was_here() andalso atomics:put(Loads, ?STARTED_SLOT, 1),
            persistent_term:put(?LOADS_KEY, Loads);
        _ ->
            ok
    end.

-spec claim_name(atom()) -> boolean().
claim_name(Name) ->
    try
        register(Name, self())
    catch
        error:badarg -> false
    end.

%% The process that ends the pauses, one at a time on the node.
-spec settler() -> ok.
settler() ->
    case loads() of
        system_limit ->
            ok;
        Loads ->
            case claim_name(?SETTLER) of
                true ->
                    ok = settle(Loads),
                    unregister(?SETTLER),
                    %% A pause that began meanwhile may have seen the name.
                    _ = resume(),
                    ok;
                false ->
                    ok
            end
    end.

-spec settle(atomics:atomics_ref()) -> ok.
settle(Loads) ->
    Started = atomics:get(Loads, ?STARTED_SLOT),
    ok = await_loads(whereis(code_server)),
    ok = atomics:put(Loads, ?SETTLED_SLOT, Started),
    ok = put_generation(),
    case paused() of
        true -> settle(Loads);
        false -> ok
    end.

%% Return once the code server has made the switch for every `-on_load` that had paused the
%% caches. Another one, which may take long, is not waited for.
%%
%% It makes the switch when it handles the `'DOWN'` message of the process that ran the
%% `-on_load`. When it no longer monitors that process the message is in its queue, so it answers
%% a later call only after the switch. The module itself does not tell: one that is unloaded at
%% once, or loaded again with the same code, looks as it did before.
-spec await_loads(pid()) -> ok.
await_loads(CodeServer) ->
    OnLoads = [Pid || Pid <- monitored(CodeServer), await_on_load(Pid, CodeServer)],
    ok = await_unmonitored(OnLoads, CodeServer),
    _ = code:root_dir(),
    ok.

%% Wait for the end of `Pid`, if it runs an `-on_load` that has paused the caches. The code server
%% also monitors clients that load a module themselves; those can live on, and answer `false`.
-spec await_on_load(pid(), pid()) -> boolean().
await_on_load(Pid, CodeServer) ->
    case erlang:process_info(Pid, [parent, {dictionary, ?PAUSED_BY_LOAD}]) of
        [{parent, CodeServer}, {_, Paused}] ->
            case Paused =:= true orelse old_version_was_here() of
                true ->
                    Ref = erlang:monitor(process, Pid),
                    receive
                        {'DOWN', Ref, process, Pid, _} -> true
                    end;
                false ->
                    false
            end;
        [{parent, _}, _] ->
            false;
        undefined ->
            true
    end.

%% A version up to 0.11 paused from another process than the `-on_load`, which has no mark then.
-spec old_version_was_here() -> boolean().
old_version_was_here() ->
    persistent_term:get(?OLD_PAUSES_KEY, undefined) =/= undefined.

-spec await_unmonitored([pid()], pid()) -> ok.
await_unmonitored(Pids, CodeServer) ->
    Monitored = monitored(CodeServer),
    case lists:any(fun(Pid) -> lists:member(Pid, Monitored) end, Pids) of
        true ->
            erlang:yield(),
            await_unmonitored(Pids, CodeServer);
        false ->
            ok
    end.

-spec monitored(pid()) -> [pid()].
monitored(CodeServer) ->
    {monitors, Monitors} = erlang:process_info(CodeServer, monitors),
    [Pid || {process, Pid} <- Monitors, is_pid(Pid)].

-doc """
Cached `beamtalk_class_registry:inherits_from/2`: true if `Class` is
`Ancestor` or a (transitive) subclass of it, per `beamtalk_class_metadata`.

Only answers for a registered `Class` (one with a superclass in its
metadata row) are cached, so probing arbitrary names cannot grow the table.
""".
-spec inherits_from(atom(), atom()) -> boolean().
inherits_from(Class, Ancestor) ->
    %% The warm hit is inline, so it builds no fun (BT-6688: every raise asks).
    ?DERIVED_CACHE_WARM(
        {inherits_from, Class, Ancestor}, Value, Value, inherits_from_slow(Class, Ancestor)
    ).

-spec inherits_from_slow(atom(), atom()) -> boolean().
inherits_from_slow(Class, Ancestor) ->
    fetch_registered({inherits_from, Class, Ancestor}, Class, fun() ->
        beamtalk_class_registry:inherits_from(Class, Ancestor)
    end).

-doc """
`fetch/2` for a fact about `Class`, cached only while `Class` is registered
(has a superclass in its metadata row), so asking about arbitrary names cannot
grow the table. `Compute` answers the bare value.
""".
-spec fetch_registered(term(), atom(), fun(() -> Value)) -> Value.
fetch_registered(Key, Class, Compute) ->
    fetch(Key, fun() ->
        Cacheable =
            case beamtalk_class_metadata:lookup_superclass(Class) of
                {ok, _} -> cache;
                not_found -> nocache
            end,
        {Cacheable, Compute()}
    end).

%%====================================================================
%% Internal
%%====================================================================

%% Record when this `invalidate/0` ran, for `promotion_quiet/1`. An array
%% made by an older version of this module has no such slot (`badarg`).
-spec note_invalidated(atomics:atomics_ref()) -> ok.
note_invalidated(Ref) ->
    try
        atomics:put(Ref, ?INVALIDATED_AT_SLOT, node_ms())
    catch
        error:badarg -> ok
    end.

%% Whether no promotion should start now: an `invalidate/0` ran within
%% `?PROMOTION_QUIET_MS` (a promotion's global GC could make the next one's
%% memo-generation put wait), and one has started within
%% `?PROMOTION_MAX_GAP_MS` (so writes that keep coming do not switch the warm
%% tier off). Only a delay: the key is promoted by a later fetch. An array
%% made by an older version of this module has no such slots (`badarg`).
-spec promotion_quiet(atomics:atomics_ref()) -> boolean().
promotion_quiet(Ref) ->
    try
        Now = node_ms(),
        Now - atomics:get(Ref, ?INVALIDATED_AT_SLOT) < ?PROMOTION_QUIET_MS andalso
            Now - atomics:get(Ref, ?PROMOTED_AT_SLOT) < ?PROMOTION_MAX_GAP_MS
    catch
        error:badarg -> false
    end.

%% Record when a promotion started, for `promotion_quiet/1`.
-spec note_promoted(atomics:atomics_ref()) -> ok.
note_promoted(Ref) ->
    try
        atomics:put(Ref, ?PROMOTED_AT_SLOT, node_ms())
    catch
        error:badarg -> ok
    end.

%% Milliseconds since the node started: non-negative, so it fits the unsigned
%% counter array.
-spec node_ms() -> non_neg_integer().
node_ms() ->
    erlang:convert_time_unit(
        erlang:monotonic_time() - erlang:system_info(start_time), native, millisecond
    ).

-spec compute_and_store(term(), integer(), fun(() -> {cache | nocache, Value})) -> Value.
compute_and_store(Key, Gen, Compute) ->
    case Compute() of
        {cache, Value} ->
            try
                ets:insert(?TABLE, {Key, Gen, Value})
            catch
                error:badarg -> ok
            end,
            Value;
        {nocache, Value} ->
            Value
    end.

-spec ensure_generation() -> ok.
ensure_generation() ->
    case persistent_term:get(?GEN_KEY, undefined) of
        undefined ->
            Ref = atomics:new(5, [{signed, false}]),
            %% Masked so the shifted value always fits the unsigned 64-bit cell.
            atomics:put(
                Ref, ?GEN_SLOT, (erlang:unique_integer([positive]) band 16#FFFFFFFF) bsl 32
            ),
            persistent_term:put(?GEN_KEY, Ref);
        _ ->
            ok
    end.
