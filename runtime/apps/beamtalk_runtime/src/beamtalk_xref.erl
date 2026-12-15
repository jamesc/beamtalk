%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_xref).
-behaviour(gen_server).

%%% **DDD Context:** Runtime Context

-moduledoc """
Cross-reference index gen_server for SystemNavigation queries (ADR 0087).

Owns four ETS tables that maintain a runtime-resident `selector → sites` /
`class → references` index, populated at class-load time via
`register_class/2`. Reads (`senders_of/1`, `references_to/1`,
`implementors_of/1`, `defined_selectors/2`) hit ETS directly and do not
serialize through the gen_server; each filters rows to the owning class's
current generation. Writes serialize through the gen_server so per-class
generation bumps stay atomic.

Phase 1 provides the skeleton: tables, API contract, supervisor
wiring. Subsequent phases land producers (codegen → `register_class/0`,
lifecycle hooks) and read-path migration in `SystemNavigation`. Phase 4
adds the atomic install protocol: a whole-class (re)register
inserts the new generation's rows, publishes the gen bump in one ETS write,
and reclaims the superseded generation's rows via an async sweep — readers
filter by `current_gen` throughout, so they never observe a partially-built
or stale generation.

Restart (BT-6346): the tables have no heir and die with this process. `init/1`
rebuilds them from the class's xref inputs (ADR 0158), which hold exactly what each class
published (`method_xref`, `state_var_xref`), so a crash never leaves a loaded
class unindexed and nothing is repopulated at read time. The rebuild runs inside
`init/1`, so writers (`gen_server:call`s) queue behind it, and the rows become
visible all at once when `xref_class_gen` is published (see `init/1`).

Storage layout (all `protected, named_table, {read_concurrency, true}`):
- `beamtalk_xref_methods` (bag): per-method definitions. ADR 0127 §12 adds a
  `protocol` `provenance` value plus an `origin` field (the protocol name)
  for a method flattened from a trait's provision — `CompiledMethod origin`
  and the `removeSelector:`/`renameSelector:to:` refusals on a
  protocol-provided selector read it via `method_origin/3`.
- `beamtalk_xref_senders` (bag): selector → call sites
- `beamtalk_xref_references` (bag): class → reference sites
- `xref_class_gen` (set): class → current generation
- `xref_gen_epoch` (set): one `{epoch, N}` row, bumped before every write
  to `xref_class_gen` (see `read_stable/2`)
- `beamtalk_xref_state_vars` (set): {class, var name} → declaration line.
  Unlike the method tables, this has no generation/sweep
  machinery: instance variables are never hot-patched one at a time (there
  is no per-variable counterpart to `purge_method/3`) — they only ever
  change via a whole-class (re)register, so `register_state_vars/2` simply
  replaces a class's rows outright. No `current_gen` filtering is needed on
  the read side, but see that function's own doc for the (narrower, biased
  toward stale-hit-over-false-miss) guarantee its insert-before-delete
  ordering actually provides against a concurrent `state_var_line/2` reader.

See also: docs/ADR/0087-maintained-xref-index-for-system-navigation.md
""".

-include_lib("kernel/include/logger.hrl").
%% ADR 0115 Phase 3: ?MAX_HIERARCHY_DEPTH, for the ancestor-chain
%% walk `hierarchy_related_classes/1` composes from the registry's existing
%% primitives.
-include("beamtalk.hrl").

%% API — write path
-export([
    start_link/0,
    register_class/2,
    purge_class/1,
    purge_method/3,
    register_state_vars/2,
    safe_xref/1
]).

%% API — read path
-export([
    senders_of/1,
    senders_of/2,
    hierarchy_related_classes/1,
    senders_of_bt/1,
    references_to/1,
    references_to_bt/1,
    implementors_of/1,
    implementorsOf/1,
    defined_selectors/2,
    definedSelectors/0,
    allSends/0,
    allSentSelectors/0,
    callers_of_native_module/1,
    ffiSites/3,
    method_info/3,
    method_origin/3,
    state_var_line/2,
    loaded_unindexed_classes/0
]).

%% API — xref-entry construction helpers (ADR 0087 Phase 4)
-export([
    build_method_entry/5
]).

%% gen_server callbacks
-export([
    init/1,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    terminate/2,
    code_change/3
]).

%% Table names
-define(METHODS_TABLE, beamtalk_xref_methods).
-define(SENDERS_TABLE, beamtalk_xref_senders).
-define(REFERENCES_TABLE, beamtalk_xref_references).
-define(CLASS_GEN_TABLE, xref_class_gen).
%% One-row `set`: `{epoch, N}`, bumped before every change to
%% `xref_class_gen` so a whole-index reader detects a racing publish with two
%% O(1) reads instead of two full copies of `xref_class_gen` (BT-4071).
-define(GEN_EPOCH_TABLE, xref_gen_epoch).
-define(STATE_VARS_TABLE, beamtalk_xref_state_vars).

%% The generation every rebuilt class is published under. A purge-then-register
%% also restarts a class at gen 1 (`next_gen/1`), so the first write after the
%% rebuild takes it to 2 and the sweep reclaims these rows like any other.
-define(REBUILD_GEN, 1).

%% Bound on `read_stable/1` revalidation retries (Phase 4). Converges
%% in 0-1 retries in practice; the bound only caps spin under a write storm.
-define(READ_STABLE_RETRIES, 100).

%%====================================================================
%% Types
%%====================================================================

-type class_name() :: atom().
-type selector() :: atom().
-type class_side() :: boolean().
-type gen() :: pos_integer().
-type source_status() :: indexed | unindexed_runtime_fun | synthetic.
%% `protocol` (ADR 0127 §12): a method flattened into the class from a
%% `uses:`d trait's provision. Its companion `origin` field (below) names the
%% protocol; every other provenance leaves `origin` `undefined`.
-type provenance() :: class_body | class_builder | protocol.
-type recv_kind() :: self_recv | super_recv | erlang_ffi | other.

%% ADR 0115 Phase 2: a message send's receiver, projected onto
%% either a resolved class-or-protocol name or `dynamic` (unresolved). Same
%% atom space for both — `beamtalk_protocol_registry:is_protocol/1`
%% disambiguates a nominal class from a structural protocol at read time
%% (Phase 3), since the type checker's `Known{class_name}` represents both
%% identically. A class-object (metaclass) receiver (`InferredType::Meta{C}`)
%% renders as `'<C> class'` — the same convention
%% `beamtalk_class_registry:class_object_tag/1` already uses — rather than
%% falling into `dynamic` by omission.
-type name() :: atom().
%% A `Union`/`Intersection`-typed receiver whose members *all*
%% resolved to a single `name()` each (write path: `project_composed` in
%% `crates/.../gen_server/methods.rs`) — never a partial member list; a
%% union/intersection with even one unresolvable member coarsens to
%% `dynamic` in its entirety at write time, per Constraint 2 ("cannot be
%% narrowed and must never be excluded" — a partial list would let the read
%% path wrongly exclude a real dependent typed as the dropped member). Read
%% path (`is_relevant/5`): `{union, Names}` is relevant iff *any* member is
%% relevant (the receiver could be any one of them at runtime); `{intersection,
%% Names}` iff *all* members are relevant (the receiver must simultaneously
%% satisfy every one).
-type recv_type() :: name() | {union, [name()]} | {intersection, [name()]} | dynamic.

-type send_entry() :: #{
    selector := selector(),
    line := pos_integer(),
    recv_kind => recv_kind(),
    %% For `erlang_ffi` sends, the native (Erlang) module the call targets
    %% (the `M` in `(Erlang M) fun: …`). `undefined` for non-FFI sends and for
    %% FFI chains whose module receiver is not a static `Erlang <module>` form.
    %% Backs the reverse "callers of a native module" query.
    target_module => module() | undefined,
    %% ADR 0115 Phase 2: the receiver's compile-time-resolved
    %% class/protocol name, or `dynamic`. Populated only by the compile-time
    %% write path (`build_method_xref_entry` in
    %% `crates/.../gen_server/methods.rs`) — the runtime live-patch path
    %% (`build_method_entry/5` below) always emits `dynamic`, matching its
    %% existing `references => []` precedent (ADR 0115 Constraint 4).
    recv_type => recv_type()
}.

-type reference_entry() :: #{
    class := class_name(),
    line := pos_integer()
}.

-type method_xref_entry() :: #{
    class_side := class_side(),
    selector := selector(),
    line := pos_integer(),
    sends => [send_entry()],
    references => [reference_entry()],
    source_status => source_status(),
    provenance => provenance(),
    synthetic_origin => pos_integer() | undefined,
    %% ADR 0127 §12: the protocol name, present (and non-`undefined`) only
    %% when `provenance =:= protocol`. Baked by codegen alongside
    %% `provenance` for a flattened method (ADR 0127 §10); absent for every
    %% other provenance.
    origin => atom() | undefined
}.

-type method_info() :: #{
    owner := class_name(),
    line := pos_integer(),
    source_status := source_status(),
    provenance := provenance(),
    %% ADR 0127 §12: see `method_xref_entry()`'s `origin` field above — the
    %% same value, carried through to the stored row. `CompiledMethod
    %% origin` (`method_origin/3`) reads this.
    origin => atom() | undefined,
    gen := gen()
}.

%% One row baked by codegen's `build_state_var_xref_list`
%% (`crates/beamtalk-codegen/src/core_erlang/gen_server/methods.rs`) per
%% declared instance variable (`state:`/`field:`) — just a name and its
%% 1-based declaration line. No `sends`/`references`/`source_status`
%% channel like `method_xref_entry()`: instance variables don't send, aren't
%% referenced from elsewhere, and (per the module doc) are never hot-patched
%% independently of a whole-class reload, so there is no provenance to track.
-type state_var_xref_entry() :: #{
    name := atom(),
    line := pos_integer()
}.

-type site() :: #{
    owner := class_name(),
    class_side := class_side(),
    method := selector(),
    line := pos_integer(),
    recv_kind => recv_kind(),
    %% For `erlang_ffi` send sites, the native module targeted.
    %% Absent / `undefined` for non-FFI sites.
    target_module => module() | undefined,
    %% ADR 0115 Phase 2: the receiver's compile-time-resolved
    %% class/protocol name, or `dynamic`. Absent on legacy (unmigrated) rows
    %% — `senders_of/2`'s Phase 3 read path defaults a missing key to
    %% "always relevant", identically to how `recv_kind`/`target_module` are
    %% already defaulted for legacy rows.
    recv_type => recv_type(),
    gen := gen()
}.

%% A site reduced to the fields `SystemNavigation` consumes — the internal
%% `gen` / `recv_kind` bookkeeping is dropped at the BT boundary.
-type bt_row() :: #{
    owner := class_name(),
    class_side := class_side(),
    method := selector(),
    line := pos_integer()
}.

%% A Beamtalk call site into a native module, reduced to the fields the
%% "Callers" view consumes: the calling class, whether the call is in
%% a class-side method, and the calling method selector. One row per distinct
%% `{owner, class_side, method}` — a method that calls the module many times
%% contributes a single row. `line` is the first FFI call site within the
%% method (best-effort goto anchor).
-type native_caller_row() :: #{
    owner := class_name(),
    class_side := class_side(),
    method := selector(),
    line := pos_integer()
}.

%% An implementor reduced to the fields `SystemNavigation implementorsOf:`
%% consumes: the defining class and whether the definition is class-side. The
%% BT layer maps this onto the class object (instance-side) or the metaclass
%% object (class-side) — there is no line or sent-selector channel.
-type impl_row() :: #{
    owner := class_name(),
    class_side := class_side()
}.

%% A defined-selector row reduced to the fields `SystemNavigation
%% selectorsMatching:` consumes: the defining class, the side, and the selector
%% name. The pattern filter runs BT-side over `selector`.
-type selector_row() :: #{
    owner := class_name(),
    class_side := class_side(),
    selector := selector()
}.

%% The receiver tag the BT layer matches on (`#self` / `#super` / `#erlang_ffi`
%% / `#other`). It is the FFI-facing spelling produced by
%% `beamtalk_interface:allSendsIn:`, NOT the internal `recv_kind()`
%% (`self_recv | ...`); `recv_kind_to_bt/1` maps between them so the indexed and
%% source-scan fallback paths feed `SystemNavigation` the same atoms.
-type bt_recv_kind() :: self | super | erlang_ffi | other.

%% A send site reduced to the fields `SelectorAudit unimplementedSelectors`
%% consumes: the *sent* selector, the containing method's owner / side /
%% selector / line, and the receiver tag (for the FFI + DNU exclusions). This is
%% a `bt_row()` plus the `sent` selector and `recv` tag — the senders table is
%% keyed by the sent selector, so the aggregate walk carries it back out
%% Identical rationale to the sibling _bt reads above.
-type send_row() :: #{
    sent := selector(),
    owner := class_name(),
    class_side := class_side(),
    method := selector(),
    line := pos_integer(),
    recv := bt_recv_kind()
}.

-export_type([
    method_xref_entry/0,
    method_info/0,
    state_var_xref_entry/0,
    site/0,
    bt_row/0,
    native_caller_row/0,
    impl_row/0,
    selector_row/0,
    send_row/0,
    bt_recv_kind/0,
    source_status/0,
    provenance/0,
    recv_kind/0,
    recv_type/0
]).

-record(state, {}).

%%====================================================================
%% API — write path
%%====================================================================

-doc "Start the xref gen_server.".
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc """
Register all per-method xref rows for a class. Synchronous.

Whole-class (re)load follows the ADR 0087 §Atomicity protocol: the new
generation's rows are inserted first, then the generation is published in
`xref_class_gen` in one ETS write (the atomic publish), then the superseded
generation's rows are reclaimed by an async sweep. Readers filter by the
published `current_gen`, so an observer always sees a complete generation —
either the pre-register one or the fully-built post-register one — and never
an empty or partially-built view. No `purge_class/1` is required between
re-registers; the sweep handles stale rows.
""".
-spec register_class(class_name(), [method_xref_entry()]) -> ok.
register_class(Class, MethodXref) when is_atom(Class), is_list(MethodXref) ->
    gen_server:call(?MODULE, {register_class, Class, MethodXref}).

-doc """
Replace all state-var (instance-variable) declaration-line rows for a class
Synchronous.

Unlike `register_class/2`, this has no generation/sweep protocol: a class's
instance variables only ever change as a whole (a full class reload), never
one at a time (there is no `put_state_var/3`). It still isn't a single atomic
swap, though — `state_var_line/2` reads are direct ETS lookups outside this
gen_server's serialization, so a concurrent reader can genuinely run between
this handler's own separate ETS calls. What the implementation guarantees
instead: new rows are inserted *before* any now-stale ones are deleted, so a
key retained across registrations (the common case — most reloads don't drop
a field) is only ever overwritten, never absent; a reader can only ever
observe an old-but-still-registered value or the new one, never a false
`undefined`. A key genuinely dropped from the new set is deleted only after
the new set is fully installed, so the narrow window there biases toward a
stale hit over a false miss too.

A no-op call with an empty list clears the class's rows (matching
`register_class/2`'s empty-list handling at its `register_xref/2` call site
in `beamtalk_object_class`, which skips the call entirely for `[]`).
""".
-spec register_state_vars(class_name(), [state_var_xref_entry()]) -> ok.
register_state_vars(Class, StateVarXref) when is_atom(Class), is_list(StateVarXref) ->
    gen_server:call(?MODULE, {register_state_vars, Class, StateVarXref}).

-doc """
Remove all rows belonging to a class from every xref table.
Synchronous. Idempotent — purging an unknown class is a no-op.
""".
-spec purge_class(class_name()) -> ok.
purge_class(Class) when is_atom(Class) ->
    gen_server:call(?MODULE, {purge_class, Class}).

-doc """
Remove the xref rows for a single method without touching siblings.

Used for method-level *removal* — e.g. `removeSelector:` (ADR 0112) drops a method, so
its `{Class, ClassSide, Selector}` method row plus every sender / reference row
owned by that method must be purged while sibling methods on the same class
stay intact. Synchronous. Idempotent —
purging an unknown method is a no-op.

Does not bump the class's generation: removal leaves no new rows to publish,
and the surviving siblings keep their existing generation.
""".
-spec purge_method(class_name(), class_side(), selector()) -> ok.
purge_method(Class, ClassSide, Selector) when
    is_atom(Class), is_boolean(ClassSide), is_atom(Selector)
->
    gen_server:call(?MODULE, {purge_method, Class, ClassSide, Selector}).

-doc """
Run a `beamtalk_xref` gen_server call best-effort.

The xref index is advisory tooling state; class hot patches and class removal
must not crash if it is unavailable. Tolerates a missing (`noproc`),
unreachable (`nodedown`) or stopping (`normal`/`shutdown`) `beamtalk_xref` via
`beamtalk_call_failure:tolerate_gone/3`, degrading to a no-op. Other
exits/errors propagate. The one `safe_xref/1`; callers in other modules use
this one.
""".
-spec safe_xref(fun(() -> ok)) -> ok.
safe_xref(Fun) ->
    beamtalk_call_failure:tolerate_gone(Fun, ok, #{stopping => true}).

%%====================================================================
%% API — xref-entry construction helpers
%%====================================================================

-doc """
Build a single `method_xref_entry()` from a method's source text (ADR 0087
Phase 4).

This is the *runtime* counterpart to the compile-time `build_method_xref_entry`
in `crates/.../gen_server/methods.rs`: it re-parses the one method's `Source`
via the existing compiler AST FFI walkers (`find_all_sends_in_source/1` for
sent selectors + receiver kind, `find_references_to_in_source/2` — there is no
runtime "all references" walker, so class references are left empty for live
edits; the class-reference channel is fully populated only at compile time).

Used by the entry points that re-index a single method (`beamtalk_class_builder`).

`Source` is the method's bare body text; the method-relative definition line is
1 (the signature is the first source line). When the compiler app is absent or
`Source` is empty / unparseable, returns an entry with empty `sends` /
`references` rather than failing — the index degrades gracefully to an entry
that names the method but records no sends. `SourceStatus` is the caller-chosen tag (`indexed` for a
sourced patch, `unindexed_runtime_fun` for a sourceless one).
`Provenance` records which mutation path produced the entry.
""".
-spec build_method_entry(class_side(), selector(), binary(), source_status(), provenance()) ->
    method_xref_entry().
build_method_entry(ClassSide, Selector, Source, SourceStatus, Provenance) when
    is_boolean(ClassSide), is_atom(Selector), is_atom(SourceStatus), is_atom(Provenance)
->
    Sends =
        case SourceStatus of
            unindexed_runtime_fun -> [];
            _ -> sends_from_source(Source)
        end,
    #{
        class_side => ClassSide,
        selector => Selector,
        line => 1,
        sends => Sends,
        references => [],
        source_status => SourceStatus,
        provenance => Provenance
    }.

-doc """
Extract `send_entry()` rows from a method's source via the compiler AST FFI.

A no-op (empty list) when the source is not a binary, is empty, the compiler
app is not loaded, or the walker reports an error. Maps the FFI's `recv`
receiver tag (`self | super | erlang_ffi | other`) onto the xref `recv_kind`
(`self_recv | super_recv | erlang_ffi | other`) and converts the binary
selector to an atom.

Security: `Source` is attacker-influenceable (live `>>` patches flow user text here), so the selector is converted with
`binary_to_existing_atom` — never `binary_to_atom` — to avoid growing the
global atom table from untrusted input (mirrors `beamtalk_repl_ops_nav`). A
selector that has no existing atom (e.g. a send to a never-yet-seen message)
is dropped from the index; it will be picked up once the atom exists. The
255-byte guard is redundant with `existing_atom` but kept as a cheap fast-path
reject for over-long inputs.
""".
-spec sends_from_source(term()) -> [send_entry()].
sends_from_source(Source) when is_binary(Source), Source =/= <<>> ->
    %% `function_exported/3` is false for a module that is not loaded yet, which
    %% in interactive code-loading mode is the case until something calls the
    %% facade (BT-4938). Loading it first makes the guard mean "available".
    _ = code:ensure_loaded(beamtalk_compiler),
    case erlang:function_exported(beamtalk_compiler, find_all_sends_in_source, 1) of
        false ->
            [];
        true ->
            case beamtalk_compiler:find_all_sends_in_source(Source) of
                {ok, Hits} -> lists:filtermap(fun send_hit_to_entry/1, Hits);
                {error, _} -> []
            end
    end;
sends_from_source(_Source) ->
    [].

-define(MAX_ATOM_BYTES, 255).

-spec send_hit_to_entry(map()) -> {true, send_entry()} | false.
send_hit_to_entry(#{selector := SelBin, line := Line} = Hit) when
    is_binary(SelBin), byte_size(SelBin) =< ?MAX_ATOM_BYTES
->
    %% binary_to_existing_atom (not binary_to_atom): the source is untrusted, so
    %% we must not let it mint new atoms. A send whose selector is not yet an
    %% atom anywhere is simply not indexed (dropped via the badarg catch).
    try binary_to_existing_atom(SelBin, utf8) of
        Selector ->
            {true, #{
                selector => Selector,
                line => Line,
                recv_kind => recv_to_recv_kind(maps:get(recv, Hit, other)),
                target_module => target_module_atom(maps:get(target_module, Hit, <<>>)),
                %% ADR 0115 Phase 2, Constraint 4: the runtime
                %% live-patch path has no type-checker access and this ADR
                %% does not add one — every send it indexes gets `dynamic`
                %% unconditionally, matching the existing `references => []`
                %% precedent for the identical reason.
                recv_type => dynamic
            }}
    catch
        error:badarg -> false
    end;
send_hit_to_entry(_Hit) ->
    false.

-spec recv_to_recv_kind(atom()) -> recv_kind().
recv_to_recv_kind(self) -> self_recv;
recv_to_recv_kind(super) -> super_recv;
recv_to_recv_kind(erlang_ffi) -> erlang_ffi;
recv_to_recv_kind(_) -> other.

-doc """
Intern the FFI `target_module` binary the compiler reports onto a module atom
for the reverse callers index, or `undefined` for non-FFI sends and
unresolvable FFI chains.

`binary_to_existing_atom` (never `binary_to_atom`): the compiler source is
untrusted, so we must not let it mint new atoms. A native module the BT side
calls is generally already loaded (hence its atom exists); if it is not yet an
atom the send is still indexed but carries no module attribution — the callers
query for that module returns empty. This does NOT self-heal when the module is
later loaded: the stored `target_module = undefined` is only corrected by
re-indexing the calling class (recompile / reload).
""".
-spec target_module_atom(term()) -> module() | undefined.
target_module_atom(Bin) when is_binary(Bin), Bin =/= <<>>, byte_size(Bin) =< ?MAX_ATOM_BYTES ->
    try
        binary_to_existing_atom(Bin, utf8)
    catch
        error:badarg -> undefined
    end;
target_module_atom(_) ->
    undefined.

%%====================================================================
%% API — read path
%%====================================================================

-doc """
Return all sites that send `Selector`. Direct ETS lookup — does not
go through the gen_server.

There is no fallback here: an empty result means "no known senders". The index
is complete for every loaded class (D12 of the SystemNavigation design), also
after a restart of this process, which rebuilds it in `init/1` (BT-6346).

Phase 4: rows are filtered to each owner class's current
generation. Because `register_class/2` installs under a
new generation without synchronously purging the old one (the sweep is
async), the bag can transiently hold stale rows from an earlier
generation. Filtering by the owner's `current_gen` guarantees a reader
never observes a stale site.
""".
-spec senders_of(selector()) -> [site()].
senders_of(Selector) when is_atom(Selector) ->
    case ets:whereis(?SENDERS_TABLE) of
        undefined ->
            [];
        _ ->
            {Snapshot, Sites} = read_stable(all, fun() ->
                [Site || {_Sel, Site} <- ets:lookup(?SENDERS_TABLE, Selector)]
            end),
            live_gen_sites(Sites, Snapshot)
    end.

-doc """
Receiver-type-aware extension of `senders_of/1` (ADR 0115 Phase 3):
filters `Selector`'s candidate sender sites to those whose `recv_type` could
actually dispatch to `ChangedClass`, rather than the unsound exact-match a
naive filter would apply. Never excludes a site whose relatedness cannot be
determined — the whole point of this filter is to narrow `senders_of/1`'s
already-correct-but-unfiltered result, never to silently drop a real
dependent (ADR 0115 Constraint 1 / Constraint 2).

`ChangedClass` names either the class itself (an **instance-side** change —
a plain `class_name()` such as `'Counter'`) or its class-object (a
**class-side** change — the same `'<C> class'` tag `recv_type` itself uses
for a `Meta{C}` receiver, e.g. `'Counter class'`, per the compile-time write
path's convention). This lets one two-argument signature carry the "which side
changed" axis Amendment 3's relatedness test needs, without a third
parameter or a wider tuple type — `senders_of/2` and `recv_type` already
share one atom-space convention (reusing the write path's
`beamtalk_class_registry:class_object_tag/1`), so extending it to
`ChangedClass` is reuse, not new vocabulary.

Relevance, per site (folded once per call, never re-evaluated per query —
Amendment 1):

- No `recv_type` field at all (unmigrated legacy row) → always relevant.
- `recv_type: dynamic` → always relevant (Constraint 2 — nothing rules out
  any class).
- `recv_type: T` whose class-object-ness (whether it carries the `' class'`
  suffix) disagrees with `ChangedClass`'s → never relevant. A `Meta{C}`
  (class-object) receiver only ever dispatches through the metaclass chain
  (class-side methods); a plain instance-typed receiver only ever dispatches
  through the instance chain. Conflating the two would be unsound in the
  *unsafe* direction (Amendment 3, spike §1e) — this is a hard boundary, not
  a soft default.
- Otherwise, `T` (with any `' class'` suffix stripped, on both `T` and
  `ChangedClass`) is tested for relatedness to `ChangedClass`'s base name:
  protocol-conformant (`beamtalk_protocol_registry:conforms_to/2`) if `T` is
  a registered protocol, hierarchy-related (`hierarchy_related_classes/1`
  membership) if `T` is a registered class, or — Amendment 2 — **relevant**
  if `T` resolves to neither (an unloaded protocol module, a native/alias
  display name that slipped past Phase 2's write-time coarsening, or a
  genuinely unknown name). The spike
  (`docs/internal/adr-0115-phase1-spike-findings.md` §4) found the ADR's own
  three-clause sketch silently *excluded* this case instead — a correctness
  bug, not a precision gap.

**Amendment 1 — memoization.** `is_protocol/1` and `conforms_to/2` (the
protocol branch) cost 59-135 µs/call (spike §3) with no memoisation of their
own; re-evaluating them per site turns an all-protocol-typed 70-site query
into a 3.3-16.3 ms outlier — a 100-400x regression on the hot-reload path
this ADR exists to speed up. The fold below carries a `#{name() =>
boolean()}` cache keyed by the (suffix-stripped) receiver name, built once
per call and shared across every site — a repeat `recv_type` (the
overwhelmingly common case: a handful of nominal/protocol types shared by
many call sites) costs one cache hit instead of one registry round trip.
""".
-spec senders_of(selector(), class_name()) -> [site()].
senders_of(Selector, ChangedClass) when is_atom(Selector), is_atom(ChangedClass) ->
    AllSites = senders_of(Selector),
    {BaseChanged, ChangedIsClassSide} = split_class_object_tag(ChangedClass),
    Related = hierarchy_related_classes(BaseChanged),
    {KeptRev, _Cache} = lists:foldl(
        fun(Site, {Acc, Cache}) ->
            case is_relevant(Site, BaseChanged, ChangedIsClassSide, Related, Cache) of
                {true, Cache1} -> {[Site | Acc], Cache1};
                {false, Cache1} -> {Acc, Cache1}
            end
        end,
        {[], #{}},
        AllSites
    ),
    lists:reverse(KeptRev).

-doc """
`{ChangedClass} ∪ ancestors(ChangedClass) ∪ subclasses(ChangedClass)` — the
set of class names a `ChangedClass`-typed (or subtype/supertype-typed)
receiver could actually be at runtime, per ADR 0115 Constraint 1's
chain-walk-dispatch soundness argument (an exact-class filter would silently
drop every subclass-inherited or ancestor-narrowed dependent).

Composed entirely from already-shipped hierarchy primitives — no new
traversal: `beamtalk_class_registry:all_subclasses/1`'s existing transitive
`direct_subclasses/1` closure for the descendant half, and
`beamtalk_hierarchy:walk_or_warn/4` (the same generic
depth-guarded superclass-chain walker `beamtalk_class_dispatch:
find_class_side_method/3` already uses) over `beamtalk_class_metadata:
lookup_superclass/1` reads for the ancestor half — pure ETS, no
`gen_server:call`.

The descendant half was a full-table `ets:match/2` per node in the subtree
(O(N²) in loaded-class count for a root-class change, ~500 µs at the
109-class stdlib scale measured in spike §2) until
`beamtalk_class_metadata:match_subclasses/1` gained a reverse-edge index
(`beamtalk_class_subclass_index`, an `ordered_set` keyed on
`{Superclass, Class}`): now one
bound-prefix `ets:select/2` per node, so the closure's scan count no longer
tracks loaded-class count.
""".
-spec hierarchy_related_classes(class_name()) -> sets:set(class_name()).
hierarchy_related_classes(ChangedClass) ->
    sets:from_list(
        [ChangedClass | ancestor_classes(ChangedClass)] ++
            beamtalk_class_registry:all_subclasses(ChangedClass),
        [{version, 2}]
    ).

%% Every strict ancestor of `ClassName` (order not significant — set
%% membership is all `hierarchy_related_classes/1` needs). A thin
%% `beamtalk_hierarchy:walk_or_warn/4` wrapper over
%% `beamtalk_class_metadata:lookup_superclass/1`, riding the accumulator
%% inside the walked node per the walker's own documented pattern (see e.g.
%% `beamtalk_behaviour_intrinsics:walk_hierarchy/3`).
-spec ancestor_classes(class_name()) -> [class_name()].
ancestor_classes(ClassName) ->
    StepFun = fun({Ancestor, Acc}, _Depth) ->
        case Ancestor of
            none -> {found, Acc};
            _ -> {next, {class_superclass_or_none(Ancestor), [Ancestor | Acc]}}
        end
    end,
    StartNode = {class_superclass_or_none(ClassName), []},
    Ctx = #{start => ClassName, node_name => fun({Ancestor, _Acc}) -> Ancestor end},
    case beamtalk_hierarchy:walk_or_warn(StartNode, StepFun, hierarchy_related_classes, Ctx) of
        {found, Acc} -> Acc;
        {cycle, {_LastAncestor, Acc}} -> Acc
    end.

-spec class_superclass_or_none(class_name()) -> class_name() | none.
class_superclass_or_none(ClassName) ->
    case beamtalk_class_metadata:lookup_superclass(ClassName) of
        {ok, Super} -> Super;
        not_found -> none
    end.

%% ADR 0115 Phase 3: fold state for `is_relevant/5` — memoises the
%% hierarchy/protocol relatedness decision for a given (suffix-stripped)
%% receiver name, since it is invariant across every site in one
%% `senders_of/2` call sharing that name (Amendment 1).
-type relevance_cache() :: #{name() => boolean()}.

%% One fold step of `senders_of/2`'s filter. `BaseChanged`/`ChangedIsClassSide`
%% and `Related` are fixed for the whole fold (computed once by
%% `senders_of/2`); only `Cache` threads.
-spec is_relevant(site(), class_name(), boolean(), sets:set(class_name()), relevance_cache()) ->
    {boolean(), relevance_cache()}.
is_relevant(Site, BaseChanged, ChangedIsClassSide, Related, Cache) ->
    case maps:find(recv_type, Site) of
        error ->
            %% Legacy row (pre-ADR-0115-Phase-2, or a class that hasn't
            %% reloaded since Phase 2 shipped): always relevant, identically to how
            %% `recv_kind`/`target_module` already default for legacy rows.
            {true, Cache};
        {ok, dynamic} ->
            {true, Cache};
        {ok, {union, Names}} ->
            %% Relevant iff *any* member is — the receiver could be
            %% any one of the union's members at runtime.
            union_relevant(Names, BaseChanged, ChangedIsClassSide, Related, Cache);
        {ok, {intersection, Names}} ->
            %% Relevant iff *every* member is — the receiver must
            %% simultaneously satisfy all of them.
            intersection_relevant(Names, BaseChanged, ChangedIsClassSide, Related, Cache);
        {ok, T} ->
            member_relevant(T, BaseChanged, ChangedIsClassSide, Related, Cache)
    end.

%% Shared single-name relevance test `is_relevant/5`'s plain-`T` clause and
%% both composed-type folds below reduce to, member-by-member: strip
%% any `' class'` class-object tag, apply Amendment 3's side check, then
%% `relatedness/4`.
-spec member_relevant(name(), class_name(), boolean(), sets:set(class_name()), relevance_cache()) ->
    {boolean(), relevance_cache()}.
member_relevant(T, BaseChanged, ChangedIsClassSide, Related, Cache) ->
    {BaseT, SiteIsClassSide} = split_class_object_tag(T),
    case SiteIsClassSide =:= ChangedIsClassSide of
        false ->
            %% Amendment 3: a class-object (`Meta{C}`) receiver only ever
            %% dispatches through the metaclass (class-side) chain, and a
            %% plain instance-typed receiver only through the instance
            %% chain — never collapse the two.
            {false, Cache};
        true ->
            relatedness(BaseT, BaseChanged, Related, Cache)
    end.

%% OR-fold over a `{union, Names}` member list — short-circuits on
%% the first relevant member (no need to evaluate, or cache, the rest), still
%% threading `Cache` through whatever prefix it did evaluate.
-spec union_relevant([name()], class_name(), boolean(), sets:set(class_name()), relevance_cache()) ->
    {boolean(), relevance_cache()}.
union_relevant([], _BaseChanged, _ChangedIsClassSide, _Related, Cache) ->
    {false, Cache};
union_relevant([T | Rest], BaseChanged, ChangedIsClassSide, Related, Cache) ->
    case member_relevant(T, BaseChanged, ChangedIsClassSide, Related, Cache) of
        {true, Cache1} -> {true, Cache1};
        {false, Cache1} -> union_relevant(Rest, BaseChanged, ChangedIsClassSide, Related, Cache1)
    end.

%% AND-fold over an `{intersection, Names}` member list —
%% short-circuits on the first irrelevant member.
-spec intersection_relevant(
    [name()], class_name(), boolean(), sets:set(class_name()), relevance_cache()
) ->
    {boolean(), relevance_cache()}.
intersection_relevant([], _BaseChanged, _ChangedIsClassSide, _Related, Cache) ->
    {true, Cache};
intersection_relevant([T | Rest], BaseChanged, ChangedIsClassSide, Related, Cache) ->
    case member_relevant(T, BaseChanged, ChangedIsClassSide, Related, Cache) of
        {false, Cache1} ->
            {false, Cache1};
        {true, Cache1} ->
            intersection_relevant(Rest, BaseChanged, ChangedIsClassSide, Related, Cache1)
    end.

-spec relatedness(name(), class_name(), sets:set(class_name()), relevance_cache()) ->
    {boolean(), relevance_cache()}.
relatedness(T, BaseChanged, Related, Cache) ->
    case maps:find(T, Cache) of
        {ok, Result} ->
            {Result, Cache};
        error ->
            Result = compute_relatedness(T, BaseChanged, Related),
            {Result, Cache#{T => Result}}
    end.

%% Amendment 1's actual cost: `is_protocol/1` gates the branch and
%% `conforms_to/2` (59-135 µs/call, spike §3) does the real work — both land
%% inside `relatedness/4`'s cache, so this runs at most once per distinct `T`
%% per `senders_of/2` call, never once per site.
-spec compute_relatedness(name(), class_name(), sets:set(class_name())) -> boolean().
compute_relatedness(T, BaseChanged, Related) ->
    case beamtalk_protocol_registry:is_protocol(T) of
        true ->
            beamtalk_protocol_registry:conforms_to(BaseChanged, T);
        false ->
            case is_known_class(T) of
                true ->
                    sets:is_element(T, Related);
                false ->
                    %% Amendment 2 (spike §4): `T` names neither a registered
                    %% protocol nor a registered class — an unloaded protocol
                    %% module (intermittent, reload-order-dependent) or a
                    %% genuinely unknown name. The ADR's own three-clause
                    %% sketch fell through to `sets:is_element/2` here, which
                    %% silently excludes an unresolvable name instead of
                    %% treating it as unnarrowable — a correctness bug per
                    %% Constraint 2 ("cannot be narrowed and must never be
                    %% excluded"), not a hypothetical.
                    true
            end
    end.

-spec is_known_class(class_name()) -> boolean().
is_known_class(Name) ->
    beamtalk_class_metadata:lookup_superclass(Name) =/= not_found.

%% Split a `recv_type`/`ChangedClass` name into its base class name and
%% whether it carried the `' class'` class-object-tag suffix
%% (`beamtalk_class_registry:class_object_tag/1`'s own convention, reused —
%% not reinvented — by the compile-time write path for `Meta{C}` receivers).
%% `class_side_key_parse/1` is the one reader of that key convention.
-spec split_class_object_tag(name()) -> {name(), boolean()}.
split_class_object_tag(Name) ->
    %% `Name` is already an atom (a compiler-emitted `recv_type` or a
    %% caller-supplied `ChangedClass`), never raw external text.
    beamtalk_class_registry:class_side_key_parse(Name).

-doc """
Resolve the senders of `Selector` with the ADR 0087 miss-policy applied,
returning the partition `SystemNavigation sendersOf:` needs to assemble a
correct result without re-parsing every method (Phase 3).

The return map has two keys:

- `indexed` — the sender sites drawn from the ETS index, with **stale rows
  dropped** on two axes: (1) `senders_of/1` already filters to each owner's
  current generation (Phase 4), so a re-register can never surface a
  site from a superseded generation here; and (2) this function additionally
  discards any site whose `owner` class is no longer reported as loaded by
  `beamtalk_class_registry`. Each surviving row is shaped `#{owner := atom(),
  class_side := boolean(), method := atom(), line := pos_integer()}` for the BT
  side to map onto `#{#class, #selector, #line}` records.

- `fallback_classes` — the class names that the registry reports as loaded,
  that have **no rows in the index at all** (an index miss, per ADR 0087
  §Authoritativeness: "the class is not considered loaded until xref has the
  rows"), *and that actually define methods*. The method gate matters: an empty
  base/protocol class (e.g. `Error`, `Printable`'s sub-hierarchy) genuinely has
  nothing to index and nothing to scan, so flagging it would be pure noise — a
  real miss is a class with methods the index should have but does not. The BT
  side source-scans exactly these classes. One miss-policy `?LOG_WARNING`
  (`domain => [beamtalk, runtime]`, `reason => xref_miss`) is emitted here per
  class so the gap surfaces from the runtime context rather than the stdlib
  one. A loaded, *indexed* class that simply has zero senders of `Selector` is
  correct and never appears here.

The loaded set is read from the fast loaded-class ETS index
(`beamtalk_class_registry:loaded_class_entries/0`) — a single ETS scan,
not the O(loaded-classes) `gen_server:call` walk `live_class_entries/0` used to
do. The indexed set is the distinct owners present in the methods table. The
stale drop and miss partition are pure ETS / set work; only the (typically
empty) miss candidate set incurs the per-class method-count `gen_server:call`,
so the cost is bounded by the miss count rather than the workspace size.
""".
-spec senders_of_bt(selector()) ->
    #{indexed := [bt_row()], fallback_classes := [class_name()]}.
senders_of_bt(Selector) when is_atom(Selector) ->
    bt_site_result(sendersOf, fun() -> senders_of(Selector) end).

-doc """
Return all sites that reference `Class` (type annotations, class
literals, etc.). Direct ETS lookup, filtered to each owner's current
generation (Phase 4 — see `senders_of/1`).
""".
-spec references_to(class_name()) -> [site()].
references_to(Class) when is_atom(Class) ->
    case ets:whereis(?REFERENCES_TABLE) of
        undefined ->
            [];
        _ ->
            {Snapshot, Sites} = read_stable(all, fun() ->
                [Site || {_Cls, Site} <- ets:lookup(?REFERENCES_TABLE, Class)]
            end),
            live_gen_sites(Sites, Snapshot)
    end.

-doc """
Resolve the references to `Class` with the ADR 0087 miss-policy applied,
returning the partition `SystemNavigation referencesTo:` needs.

Identical in shape and semantics to `senders_of_bt/1` — the references channel
is baked into the index by codegen alongside senders (one `references` row per
class mention, including type annotations such as `List(Counter)`). The return
map has the same two keys:

- `indexed` — reference sites drawn straight from the ETS index, with **stale
  rows dropped** (a site whose `owner` class is no longer loaded is silently
  discarded). Each surviving row is a `bt_row()` the BT side maps onto the
  `#{#class, #selector, #line}` record shape, byte-for-byte identical to the
  legacy source-scan path.
- `fallback_classes` — the loaded-but-unindexed, method-bearing classes the BT
  side must source-scan. One `xref_miss` `?LOG_WARNING` is emitted here per
  class. See `senders_of_bt/1` for the full miss-policy rationale.
""".
-spec references_to_bt(class_name()) ->
    #{indexed := [bt_row()], fallback_classes := [class_name()]}.
references_to_bt(Class) when is_atom(Class) ->
    bt_site_result(referencesTo, fun() -> references_to(Class) end).

-doc """
Return all `{Class, ClassSide}` pairs that implement `Selector`.
Direct ETS lookup via `match_object` on the methods bag, filtered to each
class's current generation (Phase 4) so a stale row left by an
un-swept reload never reports a phantom implementor.
""".
-spec implementors_of(selector()) -> [{class_name(), class_side()}].
implementors_of(Selector) when is_atom(Selector) ->
    case ets:whereis(?METHODS_TABLE) of
        undefined ->
            [];
        _ ->
            %% Pull the full {Key, Info} rows (not just the key fields) so the
            %% per-row `gen` is available for the current-generation filter,
            %% under a stable gen snapshot so a concurrent reload cannot make
            %% the rows and the gens disagree.
            {Snapshot, Rows} = read_stable(all, fun() ->
                ets:match_object(?METHODS_TABLE, {{'_', '_', Selector}, '_'})
            end),
            lists:usort([
                {Cls, CS}
             || {{Cls, CS, _Sel}, Info} <- Rows, is_live_gen(Cls, Info, Snapshot)
            ])
    end.

-doc """
The implementors of `Selector` as `impl_row()`s (`#{owner, class_side}`), one per
loaded class that defines `Selector` on either side. Bound by
`SystemNavigation implementorsOf:`.

`implementorsOf:` does not parse source: it asks which classes *define* the
selector, which is exactly the methods-table channel. Rows whose owner class is
no longer loaded are dropped (stale). Rows are in the sorted
`{Class, Side}` order of `implementors_of/1`.
""".
-spec implementorsOf(selector()) -> [impl_row()].
implementorsOf(Selector) when is_atom(Selector) ->
    Loaded = loaded_class_set(),
    [
        #{owner => Cls, class_side => CS}
     || {Cls, CS} <- implementors_of(Selector), sets:is_element(Cls, Loaded)
    ].

-doc """
Return the selectors defined on `Class` for the given side
(`ClassSide = true` for class-side methods, `false` for instance-side).

Filtered to `Class`'s current generation (Phase 4): a selector
that only survives in a stale, un-swept generation is not reported.
""".
-spec defined_selectors(class_name(), class_side()) -> [selector()].
defined_selectors(Class, ClassSide) when is_atom(Class), is_boolean(ClassSide) ->
    case ets:whereis(?METHODS_TABLE) of
        undefined ->
            [];
        _ ->
            %% `Class` is fixed; capture its generation and the matching rows
            %% under one stable snapshot so a concurrent reload cannot strand
            %% the filter on a generation whose rows the fetch missed or whose
            %% rows the sweep removed mid-read.
            {Snapshot, Rows} = read_stable({class, Class}, fun() ->
                ets:match_object(?METHODS_TABLE, {{Class, ClassSide, '_'}, '_'})
            end),
            lists:usort([
                Sel
             || {{_Cls, _CS, Sel}, Info} <- Rows, is_live_gen(Class, Info, Snapshot)
            ])
    end.

-doc """
Every defined-selector row across the whole index, as `selector_row()`s
(`#{owner, class_side, selector}`). Bound by `SystemNavigation selectorsMatching:`,
which walks the universe of defined selectors and filters by substring BT-side.

Rows whose owner class is no longer loaded, or that survive only in a stale,
un-swept generation, are dropped. Row order is the ETS bag order.
""".
-spec definedSelectors() -> [selector_row()].
definedSelectors() ->
    case ets:whereis(?METHODS_TABLE) of
        undefined ->
            [];
        _ ->
            Loaded = loaded_class_set(),
            %% Full {Key, Info} rows under one stable snapshot so the per-row
            %% `gen` is available for the current-generation filter.
            {Snapshot, Rows} = read_stable(all, fun() ->
                ets:match_object(?METHODS_TABLE, {{'_', '_', '_'}, '_'})
            end),
            [
                #{owner => Cls, class_side => CS, selector => Sel}
             || {{Cls, CS, Sel}, Info} <- Rows,
                sets:is_element(Cls, Loaded),
                is_live_gen(Cls, Info, Snapshot)
            ]
    end.

-doc """
Return every send site across the whole index as a flat list of `send_row()`
(`beamtalk_xref:allSends/0`). `SelectorAudit unimplementedSelectors` groups every send
by its sent selector and reports the sites of any selector defined nowhere, so
this returns the whole senders universe (not a single key's lookup).

Each row carries the `sent` selector (the table key), the containing method's
`owner` / `class_side` / `method` / `line`, and the `recv` tag (mapped to the
`#self` / `#super` / `#erlang_ffi` / `#other` spelling) so the Beamtalk side can
apply the FFI and `doesNotUnderstand:` exclusions. Rows whose owner class is no
longer loaded, or whose `gen` is stale, are dropped; the audit re-checks each
owner's liveness itself, so a class removed after this read is dropped there.
Rows keep ETS bag order.
""".
-spec allSends() -> [send_row()].
allSends() ->
    Loaded = loaded_class_name_set(),
    case ets:whereis(?SENDERS_TABLE) of
        undefined ->
            [];
        _ ->
            {Snapshot, Rows} = read_stable(all, fun() ->
                ets:tab2list(?SENDERS_TABLE)
            end),
            [
                site_to_send_row(Sent, Site)
             || {Sent, Site} <- Rows,
                sets:is_element(maps:get(owner, Site), Loaded),
                is_live_gen(maps:get(owner, Site), Site, Snapshot)
            ]
    end.

-doc """
Return the distinct set of *sent* selectors across the whole index
(`beamtalk_xref:allSentSelectors/0`), the set `SelectorAudit unusedSelectors` needs to
compute `allDefinedSelectors − allSentSelectors`.

Erlang-FFI sends are excluded: an `Erlang module …` chain carries an Erlang
function name, not a Beamtalk selector, and counting it would spuriously mark a
same-named Beamtalk selector as used. Rows whose owner class is no longer loaded
or whose generation is stale are dropped.
""".
-spec allSentSelectors() -> [selector()].
allSentSelectors() ->
    Loaded = loaded_class_name_set(),
    case ets:whereis(?SENDERS_TABLE) of
        undefined ->
            [];
        _ ->
            {Snapshot, Rows} = read_stable(all, fun() ->
                ets:tab2list(?SENDERS_TABLE)
            end),
            lists:usort([
                Sent
             || {Sent, Site} <- Rows,
                maps:get(recv_kind, Site, other) =/= erlang_ffi,
                sets:is_element(maps:get(owner, Site), Loaded),
                is_live_gen(maps:get(owner, Site), Site, Snapshot)
            ])
    end.

-spec loaded_class_name_set() -> sets:set(class_name()).
loaded_class_name_set() ->
    Entries = beamtalk_class_registry:loaded_class_entries(),
    sets:from_list([Name || {Name, _Pid} <- Entries], [{version, 2}]).

-doc """
Return the Beamtalk methods that call into native (Erlang) module `Module` via
the `(Erlang <module>) …` FFI bridge — the reverse of "go to native source"
Backs the "Callers" affordance on the IDE's native-module viewer.

Unlike the BT-facing `_bt` reads, this is a direct ETS read (like
`senders_of/1`): the senders table already records every `erlang_ffi` send with
its `target_module`, so the callers of a module are exactly the live FFI send
sites whose `target_module` matches. Rows are filtered to each owner's current
generation (stale-row drop) and de-duplicated to one
`native_caller_row()` per `{owner, class_side, method}` — a method that calls
the module many times yields a single row anchored at its first FFI call line.

Returns `[]` for a module with no Beamtalk callers (the quiet/empty state) and
for the sentinel atom an unresolved module name decodes to.
""".
-spec callers_of_native_module(module()) -> [native_caller_row()].
callers_of_native_module(Module) when is_atom(Module) ->
    dedup_caller_rows([Site || {_Sent, Site} <- live_ffi_sites(Module)]).

%% The live `erlang_ffi` send sites whose `target_module` is `Module`, stale
%% rows (an un-swept reload) already dropped. Shared by
%% `callers_of_native_module/1` and `ffiSites/3`.
-spec live_ffi_sites(module()) -> [{selector(), site()}].
live_ffi_sites(Module) ->
    case ets:whereis(?SENDERS_TABLE) of
        undefined ->
            [];
        _ ->
            {Snapshot, Rows} = read_stable(all, fun() ->
                %% O(total sends): the senders table is keyed by sent selector,
                %% not target_module, so this read scans the whole table — unlike
                %% senders_of/1 / references_to/1 which do keyed O(callers) lookups.
                %% Fine for the user-triggered "Callers" button and for
                %% `ffiSitesFor:` (queried system-wide; design D16 in
                %% docs/development/system-navigation-native-wrappers.md).
                ets:tab2list(?SENDERS_TABLE)
            end),
            [
                {Sent, Site}
             || {Sent, Site} <- Rows,
                maps:get(recv_kind, Site, other) =:= erlang_ffi,
                maps:get(target_module, Site, undefined) =:= Module,
                is_live_gen(maps:get(owner, Site), Site, Snapshot)
            ]
    end.

-doc """
Return the call sites of the native function `Module:Function` (constrained to
`Arity` unless it is `any`) as `bt_row()` maps, for `SystemNavigation
ffiSitesFor:`.

FFI call sites are `erlang_ffi` send rows (see `callers_of_native_module/1`).
The Erlang function name is the first keyword of the stored selector and the
arity is its keyword count (a unary selector is arity 0; a binary selector
never names an Erlang function). `Module` and `Function` arrive as binaries
from Beamtalk (a bare or tagged `String`, or an atom). A module name that is not an existing atom cannot be
the target of any indexed site and yields `[]`; the function name is compared
as a binary (it need not be an atom).

Rows come back in no particular order: the Beamtalk caller regroups them into
the class / method walk order of the legacy scan.
""".
-spec ffiSites(
    binary() | atom() | tuple(), binary() | atom() | tuple(), non_neg_integer() | any
) -> [bt_row()].
ffiSites(Module, Function, Arity) ->
    case existing_atom(Module) of
        {ok, ModAtom} ->
            FunName = beamtalk_text:to_binary(Function),
            [
                site_to_bt_row(Site)
             || {Sent, Site} <- live_ffi_sites(ModAtom),
                %% The module-name send `Erlang lists` is itself an `erlang_ffi`
                %% row (recv_type `Erlang class`) whose selector is the module
                %% name, not a function call.
                maps:get(recv_type, Site, dynamic) =/= 'Erlang class',
                ffi_selector_matches(Sent, FunName, Arity)
            ];
        _ ->
            []
    end.

%% The module name as an atom, only when that atom already exists: an index row
%% can only carry a module atom that was interned when it was stored.
-spec existing_atom(binary() | atom() | tuple()) -> {ok, atom()} | error.
existing_atom(Name) ->
    try
        {ok, binary_to_existing_atom(beamtalk_text:to_binary(Name))}
    catch
        error:badarg -> error
    end.

%% Does the stored send selector name `FunName` at `Arity`?
-spec ffi_selector_matches(selector(), binary(), non_neg_integer() | any) -> boolean().
ffi_selector_matches(Selector, FunName, Arity) ->
    case binary:split(atom_to_binary(Selector), <<":">>, [global]) of
        %% Unary: `foo` is Erlang `foo/0`. A binary selector (`+`) is not an
        %% identifier and names no Erlang function.
        [FunName] ->
            is_identifier(FunName) andalso (Arity =:= any orelse Arity =:= 0);
        %% Keyword: `foo:bar:` is `foo/2`.
        [FunName | Rest] when Rest =/= [] ->
            Arity =:= any orelse Arity =:= length(Rest);
        _ ->
            false
    end.

-spec is_identifier(binary()) -> boolean().
is_identifier(<<C, _/binary>>) when C >= $a, C =< $z; C >= $A, C =< $Z; C =:= $_ -> true;
is_identifier(_) -> false.

%% Collapse FFI send sites to one `native_caller_row()` per calling method,
%% keeping the earliest call line as the goto anchor. Sorted for a stable,
%% reproducible order in the UI / tests.
-spec dedup_caller_rows([site()]) -> [native_caller_row()].
dedup_caller_rows(Sites) ->
    Folded = lists:foldl(
        fun(Site, Acc) ->
            #{owner := Owner, class_side := ClassSide, method := Method, line := Line} = Site,
            Key = {Owner, ClassSide, Method},
            case Acc of
                #{Key := ExistingLine} when ExistingLine =< Line ->
                    Acc;
                _ ->
                    Acc#{Key => Line}
            end
        end,
        #{},
        Sites
    ),
    Rows = [
        #{owner => Owner, class_side => ClassSide, method => Method, line => Line}
     || {{Owner, ClassSide, Method}, Line} <- maps:to_list(Folded)
    ],
    lists:sort(
        fun(#{owner := O1, method := M1}, #{owner := O2, method := M2}) ->
            {O1, M1} =< {O2, M2}
        end,
        Rows
    ).

-doc """
Return the `method_info()` record for a method, or `undefined` if the
class+selector+side triple is not registered.

Used by the LSP `nav-query` op to surface the method-header line
number to `textDocument/implementation` consumers. Direct ETS
lookup — does not go through the gen_server.

Phase 4: `?METHODS_TABLE` is a bag, and `register_class/2`
installs under a new generation without synchronously
purging the old one (the sweep is async). Multiple rows can therefore
share `{Class, ClassSide, Selector}`. The lookup is filtered to `Class`'s
current generation: the live row wins over any un-swept predecessor, and
a selector that survives *only* in a stale generation (it was dropped by
the latest `register_class/2`) correctly reads as `undefined`.
""".
-spec method_info(class_name(), class_side(), selector()) -> method_info() | undefined.
method_info(Class, ClassSide, Selector) when
    is_atom(Class), is_boolean(ClassSide), is_atom(Selector)
->
    case ets:whereis(?METHODS_TABLE) of
        undefined ->
            undefined;
        _ ->
            {Snapshot, Rows} = read_stable({class, Class}, fun() ->
                ets:lookup(?METHODS_TABLE, {Class, ClassSide, Selector})
            end),
            case [Info || {_Key, Info} <- Rows, is_live_gen(Class, Info, Snapshot)] of
                [] -> undefined;
                [Info | _] -> Info
            end
    end.

-doc """
Return the protocol `Class`'s `{ClassSide, Selector}` method was flattened
from (ADR 0127 §12), or `nil` if it has no `protocol` provenance row — either
because the class wrote it itself, or because the selector isn't indexed at
all. Backs `CompiledMethod origin` (read lazily by
`beamtalk_compiled_method_ops`, never at `CompiledMethod` construction, so
method resolution for dispatch makes no xref read -- BT-4071) and, indirectly via `beamtalk_behaviour_intrinsics`, the
`removeSelector:`/`renameSelector:to:` refusals on a protocol-provided
selector (ADR 0127 §11).

Thin wrapper over `method_info/3`: same generation-filtered, `badarg`-safe
ETS read, reduced to the one field these two callers need. Returns `nil`
(the Beamtalk null value), not `undefined`, so callers can hand the result
straight to Beamtalk without a conversion step.
""".
-spec method_origin(class_name(), class_side(), selector()) -> atom() | nil.
method_origin(Class, ClassSide, Selector) ->
    case method_info(Class, ClassSide, Selector) of
        undefined ->
            nil;
        Info ->
            case maps:get(origin, Info, undefined) of
                %% `undefined` covers both a legacy row (registered before
                %% ADR 0127 added the `origin` key) and a row that carries
                %% the key with an explicit `undefined` value (every
                %% non-`protocol` provenance) — both mean "not
                %% trait-provided".
                undefined -> nil;
                Origin -> Origin
            end
    end.

-doc """
Return the 1-based declaration line of `Class`'s instance variable `Name`, or
`undefined` if unregistered — e.g. a class compiled before this
feature landed, a runtime-built `ClassBuilder` class (no compiler to derive a
line from), or simply not a real field on the class.

Used by the `\"methods\"` REPL op (`beamtalk_repl_ops_dev:list_state_vars_for_ws/1`)
so the VS Code Workspace Explorer sidebar's field goto
(`beamtalk.navigateToStateVar`) can jump to the real declaration instead of a
source-text regex guess. Direct ETS lookup on a `set` table — no generation
filtering needed, see the module doc for why.
""".
-spec state_var_line(class_name(), atom()) -> pos_integer() | undefined.
state_var_line(Class, Name) when is_atom(Class), is_atom(Name) ->
    case ets:whereis(?STATE_VARS_TABLE) of
        undefined ->
            undefined;
        _ ->
            case ets:lookup(?STATE_VARS_TABLE, {Class, Name}) of
                [] -> undefined;
                [{_Key, Line}] -> Line
            end
    end.

%%====================================================================
%% Internal: read helpers (miss-policy)
%%====================================================================

-doc """
The names of the currently loaded classes, from the loaded-class ETS index
(pure ETS, no per-class messaging). Used to drop rows of classes that are gone.
""".
-spec loaded_class_set() -> sets:set(class_name()).
loaded_class_set() ->
    sets:from_list(
        [Name || {Name, _Pid} <- beamtalk_class_registry:loaded_class_entries()],
        [{version, 2}]
    ).

-doc """
Compute the ADR 0087 miss partition shared by every `_bt` read API:
the set of loaded class names (for stale-dropping indexed rows) and the list of
loaded-but-unindexed, method-bearing classes the BT side must fall back to
source-scanning.

`Query` names the navigation query for the per-class `xref_miss` warning so the
gap surfaces with the right context (`sendersOf` / `referencesTo` /
`unimplementedSelectors` / `unusedSelectors`). One warning is emitted per fallback
class. The method gate (a per-pid `gen_server:call`) runs only for the loaded
set minus the indexed set, which is empty in steady state — so the cost is
bounded by the miss count, not the workspace size, exactly as the original
`senders_of_bt/1` partition was.
""".
-spec miss_partition(atom()) -> {sets:set(class_name()), [class_name()]}.
miss_partition(Query) ->
    %% The loaded-class set comes from the fast ETS loaded-class index
    %% (`beamtalk_class_registry:loaded_class_entries/0`) — a single ETS scan
    %% plus cheap local `is_process_alive/1` filtering — NOT the old
    %% `live_class_entries/0` walk that issued one `gen_server:call` per loaded
    %% class to fetch its name + module. This keeps the shared miss partition
    %% O(loaded-classes) *pure-ETS*, with no per-class messaging.
    Entries = beamtalk_class_registry:loaded_class_entries(),
    Loaded = sets:from_list([Name || {Name, _Pid} <- Entries], [{version, 2}]),
    Indexed = indexed_class_set(),
    %% Index miss: loaded, absent from the index, and actually defines methods.
    %% The `class_defines_methods/1` gate is the only remaining `gen_server:call`,
    %% and it runs ONLY for the loaded-minus-indexed set, which is empty in
    %% steady state — so the cost is bounded by the miss count, not the
    %% workspace size.
    FallbackClasses = unindexed_method_bearing(Entries, Indexed),
    lists:foreach(fun(Class) -> log_xref_miss(Class, Query) end, FallbackClasses),
    {Loaded, FallbackClasses}.

-doc """
The loaded, method-bearing classes that have no row in the index: the set
`miss_partition/1` hands the BT side as `fallback_classes`, read without the
per-class `xref_miss` warning. In steady state it is `[]`; a class listed here is
one the writer did not index (BT-6289, step 0 of the SystemNavigation wrappers
design), so a navigation query does not see its sends. A restart of this
process does not add to it: `init/1` rebuilds every indexed class from `beamtalk_class_xref_inputs`
(BT-6346), so the set is the same before and after a crash.

Step 1 (BT-6292) closed the one known entry, a `ClassBuilder` class built from
`methods:` (runtime funs, no source text): `beamtalk_class_builder` now emits
`unindexed_runtime_fun` rows for it, so this set is `[]` for every loaded class
the writer handles. A non-empty answer means a writer missed a class (for
example a pre-ADR-0087 beam, which also logs a load-time warning).
""".
-spec loaded_unindexed_classes() -> [class_name()].
loaded_unindexed_classes() ->
    unindexed_method_bearing(beamtalk_class_registry:loaded_class_entries(), indexed_class_set()).

-spec unindexed_method_bearing([{class_name(), pid()}], sets:set(class_name())) ->
    [class_name()].
unindexed_method_bearing(Entries, Indexed) ->
    [
        Name
     || {Name, Pid} <- Entries,
        not sets:is_element(Name, Indexed),
        class_defines_methods(Pid)
    ].

-doc """
Whether the class behind `Pid` defines at least one method (instance- or
class-side). Used to gate the miss-policy fallback so empty base/protocol
classes are not flagged as index misses (they have nothing to scan).

A dead or unresponsive class process counts as "no methods" — a class we cannot
interrogate is not a useful source-scan target.
""".
-spec class_defines_methods(pid()) -> boolean().
class_defines_methods(Pid) ->
    try
        beamtalk_object_class_read:instance_methods_safe(Pid) =/= [] orelse
            beamtalk_object_class_read:local_class_method_selectors_safe(Pid) =/= []
    catch
        _:_ -> false
    end.

-doc """
The set of class names that currently have at least one row in the methods
table — i.e. classes that have been through `register_class/2`. A class in this
set is "indexed" for miss-policy purposes even if all its rows are
`unindexed_runtime_fun` (a sourceless stub still counts as present).
""".
-spec indexed_class_set() -> sets:set(class_name()).
indexed_class_set() ->
    case ets:whereis(?CLASS_GEN_TABLE) of
        undefined ->
            sets:new([{version, 2}]);
        _ ->
            %% `xref_class_gen` holds exactly one `{Class, Gen}` row per
            %% registered class — the authoritative "has this class been
            %% indexed" set.
            Classes = [Class || {Class, _Gen} <- ets:tab2list(?CLASS_GEN_TABLE)],
            sets:from_list(Classes)
    end.

%%====================================================================
%% Internal: generation filtering (Phase 4)
%%====================================================================

-doc """
Current generation for `Class`, or `0` when the class has never been
registered. `xref_class_gen` is a `set` table, so the lookup is O(1) and a
registered class always has exactly one row.
""".
-spec current_gen(class_name()) -> non_neg_integer().
current_gen(Class) ->
    case ets:whereis(?CLASS_GEN_TABLE) of
        undefined ->
            0;
        _ ->
            case ets:lookup(?CLASS_GEN_TABLE, Class) of
                [] -> 0;
                [{_, Gen}] -> Gen
            end
    end.

%% A snapshot of the per-class generation table: class → current gen.
-type gen_snapshot() :: #{class_name() => gen()}.

-doc """
Run `Fetch` against ETS under a *stable* generation snapshot, returning
`{Snapshot, Result}`.

`Scope` names the classes whose generations the caller filters by:
`{class, Class}` for a read about one class (`method_info/3`,
`defined_selectors/2`), or `all` for a read whose rows can belong to any
class. The snapshot only covers that scope, so a one-class read costs two
O(1) lookups rather than copying `xref_class_gen` (BT-4071: `method_info/3`
used to copy the whole table twice per call).

The lock-free atomicity protocol (ADR 0087 §Atomicity). Writers insert a new
generation's rows BEFORE publishing the gen bump, and the async sweep only
ever reclaims *strictly older* generations. So if no publish to an in-scope
class completed while `Fetch` ran, then:

- every row carrying a snapshot gen was already installed before the fetch
  began (insert-before-publish), so the fetch cannot miss a live row; and
- no row carrying a snapshot gen was swept during the fetch (the sweep that
  removes generation `G` only runs once `G` is no longer current, i.e. only
  after a later publish — which the check would have seen).

How "no publish completed" is checked depends on the scope:

- `{class, Class}`: `Class`'s generation and the `xref_gen_epoch` counter
  are read before and after `Fetch` (four O(1) reads); only that class's gen
  is consulted by the caller's filter. The epoch catches a purge plus
  re-register mid-fetch, which restarts the class at the same gen.
- `all`: the `xref_gen_epoch` counter is read before and after `Fetch` plus
  one copy of `xref_class_gen` taken between `Fetch` and the second epoch
  read. Writers bump the epoch *before* touching `xref_class_gen`
  (`publish_gen/2`, `do_purge_class/1`), so a gen change visible in that copy
  was preceded by an epoch bump that either landed before the first epoch read
  (its rows were inserted before the fetch) or makes the two epoch reads
  differ (retry). A purge deletes the gen row before the data rows, so a copy
  that still shows the class predates the purge's row deletes.

If a publish raced us we retry, up to `?READ_STABLE_RETRIES` times. Retries
converge almost immediately because the fetch is a single ETS read while each
racing write is a full gen_server round-trip; the bound only guards against a
pathological write storm and caps CPU spin. On the (practically unreachable)
final attempt we accept the fetch paired with a snapshot taken *before* it.
`Fetch` MUST be side-effect-free (it may run several times).
""".
-spec read_stable({class, class_name()} | all, fun(() -> T)) -> {gen_snapshot(), T} when
    T :: term().
read_stable(Scope, Fetch) ->
    case ets:whereis(?CLASS_GEN_TABLE) of
        undefined ->
            {#{}, Fetch()};
        _ ->
            read_stable_loop(Scope, Fetch, ?READ_STABLE_RETRIES)
    end.

-spec read_stable_loop({class, class_name()} | all, fun(() -> T), non_neg_integer()) ->
    {gen_snapshot(), T}
when
    T :: term().
read_stable_loop(Scope, Fetch, 0) ->
    %% Exhausted retries — pin the snapshot BEFORE the fetch. Because writers
    %% insert a generation's rows before publishing its gen bump, a fetch taken
    %% at or after this snapshot observes a superset of every row the snapshot's
    %% generations had installed, so filtering by it can only drop rows from
    %% *later* generations, never miss one of its own. Pairing with a
    %% *post*-fetch snapshot instead could race a publish and filter the older
    %% fetch as if its rows were stale, yielding a false empty/partial view.
    %% Reachable only under a sustained write storm.
    Snapshot = gen_snapshot(Scope),
    Result = Fetch(),
    {Snapshot, Result};
read_stable_loop({class, _} = Scope, Fetch, Retries) ->
    %% The epoch is compared too: a purge followed by a re-register restarts
    %% the class at gen 1, so equal gens alone could hide both (ABA).
    Before = {gen_epoch(), gen_snapshot(Scope)},
    Result = Fetch(),
    case {gen_epoch(), gen_snapshot(Scope)} of
        Before -> {element(2, Before), Result};
        _ -> read_stable_loop(Scope, Fetch, Retries - 1)
    end;
read_stable_loop(all, Fetch, Retries) ->
    EpochBefore = gen_epoch(),
    Result = Fetch(),
    Snapshot = gen_snapshot(all),
    case gen_epoch() of
        EpochBefore -> {Snapshot, Result};
        _ -> read_stable_loop(all, Fetch, Retries - 1)
    end.

-spec gen_snapshot({class, class_name()} | all) -> gen_snapshot().
gen_snapshot({class, Class}) ->
    #{Class => current_gen(Class)};
gen_snapshot(all) ->
    maps:from_list(ets:tab2list(?CLASS_GEN_TABLE)).

%% The `xref_gen_epoch` counter (0 when the table is absent, e.g. mid-restart).
-spec gen_epoch() -> non_neg_integer().
gen_epoch() ->
    try
        ets:lookup_element(?GEN_EPOCH_TABLE, epoch, 2, 0)
    catch
        error:badarg -> 0
    end.

%% Bump `xref_gen_epoch`. Called by the owning gen_server *before* every write
%% to `xref_class_gen` (see `read_stable/2`). Creates the table if it is
%% missing: a `beamtalk_xref` hot-upgraded in place from a version without it
%% keeps its old tables (`code_change/3` runs no `init/1`), and the writer is
%% this gen_server, which owns the tables.
-spec bump_gen_epoch() -> ok.
bump_gen_epoch() ->
    case ets:whereis(?GEN_EPOCH_TABLE) of
        undefined -> ?GEN_EPOCH_TABLE = new_gen_epoch_table();
        _ -> ok
    end,
    _ = ets:update_counter(?GEN_EPOCH_TABLE, epoch, 1, {epoch, 0}),
    ok.

-spec new_gen_epoch_table() -> atom().
new_gen_epoch_table() ->
    Tab = ets:new(?GEN_EPOCH_TABLE, [set, protected, named_table, {read_concurrency, true}]),
    true = ets:insert(Tab, {epoch, 0}),
    Tab.

-doc """
Whether `Info`/site map's `gen` is the live generation for `Class` per the
captured `Snapshot`. A row with no `gen` field (legacy / hand-rolled) is
treated as gen `0`, and an unregistered class as gen `0`, so such a row only
survives before any real registration has bumped the counter.
""".
-spec is_live_gen(class_name(), map(), gen_snapshot()) -> boolean().
is_live_gen(Class, Info, Snapshot) ->
    maps:get(gen, Info, 0) =:= maps:get(Class, Snapshot, 0).

-doc """
Filter a list of sender / reference `site()` maps to the rows whose `gen`
matches their `owner`'s generation in the captured `Snapshot`, dropping stale
rows left behind by an un-swept reload.
""".
-spec live_gen_sites([site()], gen_snapshot()) -> [site()].
live_gen_sites(Sites, Snapshot) ->
    [Site || Site <- Sites, is_live_gen(maps:get(owner, Site), Site, Snapshot)].

-doc "Project a full `site()` down to the `bt_row()` fields the BT layer needs.".
-spec site_to_bt_row(site()) -> bt_row().
site_to_bt_row(Site) ->
    #{
        owner => maps:get(owner, Site),
        class_side => maps:get(class_side, Site),
        method => maps:get(method, Site),
        line => maps:get(line, Site)
    }.

-doc """
Apply the ADR 0087 miss-partition and stale-drop to a lazily-fetched `Sites`
list, returning the two-key result map `senders_of_bt/1` and
`references_to_bt/1` both need.  Centralises the stale-drop list comprehension
so the two call sites cannot drift from each other.

`FetchSites` is a zero-arity thunk.  Calling it inside this function, *after*
`miss_partition/1` takes the loaded-class snapshot, keeps the read order
consistent with every other `*_bt` entry point (snapshot first, then sites).
""".
-spec bt_site_result(atom(), fun(() -> [site()])) ->
    #{indexed := [bt_row()], fallback_classes := [class_name()]}.
bt_site_result(Op, FetchSites) ->
    {Loaded, FallbackClasses} = miss_partition(Op),
    IndexedRows = [
        site_to_bt_row(Site)
     || Site <- FetchSites(), sets:is_element(maps:get(owner, Site), Loaded)
    ],
    #{indexed => IndexedRows, fallback_classes => FallbackClasses}.

-doc """
Project a sent-selector / `site()` pair onto the `send_row()` the BT
`unimplementedSelectors` walk consumes: the `bt_row()` fields plus the `sent`
selector (the senders-table key) and the FFI-facing `recv` tag.
""".
-spec site_to_send_row(selector(), site()) -> send_row().
site_to_send_row(Sent, Site) ->
    #{
        sent => Sent,
        owner => maps:get(owner, Site),
        class_side => maps:get(class_side, Site),
        method => maps:get(method, Site),
        line => maps:get(line, Site),
        recv => recv_kind_to_bt(maps:get(recv_kind, Site, other))
    }.

-doc """
Map the internal `recv_kind()` back to the FFI-facing tag the BT layer matches
on. The inverse of `recv_to_recv_kind/1`: the index stores `self_recv` /
`super_recv` (to avoid clashing with the bare `self` atom), but
`SystemNavigation` compares against `#self` / `#super` / `#erlang_ffi` —
exactly what `beamtalk_interface:allSendsIn:` returns on the source-scan
fallback path — so the two paths feed identical atoms.
""".
-spec recv_kind_to_bt(recv_kind()) -> bt_recv_kind().
recv_kind_to_bt(self_recv) -> self;
recv_kind_to_bt(super_recv) -> super;
recv_kind_to_bt(erlang_ffi) -> erlang_ffi;
recv_kind_to_bt(_) -> other.

-doc """
Emit the ADR 0087 miss-policy warning for an index miss on `Class` under the
navigation query `Query`. A class loaded by the registry but absent from the
index is a defect (the index should grow atomically with the class registry);
the warning surfaces the gap so it self-heals at read time rather than hiding.
""".
-spec log_xref_miss(class_name(), atom()) -> ok.
log_xref_miss(Class, Query) ->
    ?LOG_WARNING(#{
        event => xref_miss,
        class => Class,
        query => Query,
        reason => xref_miss,
        domain => [beamtalk, runtime]
    }),
    ok.

%%====================================================================
%% gen_server callbacks
%%====================================================================

init([]) ->
    beamtalk_logging_config:set_domain(runtime),

    %% BT-6346: the index is rebuilt from the classes' xref inputs (ADR 0158) before this
    %% process finishes `init/1`, so a restart after a crash never leaves a
    %% loaded class unindexed (D12 of the SystemNavigation design; there is no
    %% read-time scan to refill it, D11). The rows' inputs are read first, so the
    %% window in which the tables exist but are not yet complete is only the
    %% inserts below.
    Inputs = rebuild_inputs(),

    %% Create the six ETS tables, owned by this process. There is no heir: the
    %% tables die with the process and the next `init/1` rebuilds them.
    %%
    %% Visibility is all-or-nothing, and it is `xref_class_gen` that decides it.
    %% Every reader drops a row whose `gen` is not its owner's published
    %% generation, so the data rows below are invisible until `xref_class_gen`
    %% exists and holds their class. That table is created last and filled by one
    %% `ets:insert/2` of a list (atomic and isolated), so a reader sees no index
    %% (the same as before the restart finished) or the whole one, never a part.
    %% Writers (`register_class/2` and the rest) are `gen_server:call`s, so they
    %% queue behind `init/1` and cannot interleave with the rebuild.
    BagOpts = [bag, protected, named_table, {read_concurrency, true}],
    SetOpts = [set, protected, named_table, {read_concurrency, true}],
    ?METHODS_TABLE = ets:new(?METHODS_TABLE, BagOpts),
    ?SENDERS_TABLE = ets:new(?SENDERS_TABLE, BagOpts),
    ?REFERENCES_TABLE = ets:new(?REFERENCES_TABLE, BagOpts),
    %% `set`, not `bag` — `register_state_vars/2` replaces a class's
    %% rows outright rather than versioning them, so at most one row per
    %% {Class, Name} ever exists.
    ?STATE_VARS_TABLE = ets:new(?STATE_VARS_TABLE, SetOpts),
    ?GEN_EPOCH_TABLE = new_gen_epoch_table(),
    Started = erlang:monotonic_time(microsecond),
    Indexed = rebuild_index(Inputs),
    ?CLASS_GEN_TABLE = ets:new(?CLASS_GEN_TABLE, SetOpts),
    ok = bump_gen_epoch(),
    true = ets:insert(?CLASS_GEN_TABLE, [{Class, ?REBUILD_GEN} || Class <- Indexed]),
    Elapsed = erlang:monotonic_time(microsecond) - Started,

    ?LOG_INFO("xref started", #{
        tables => [
            ?METHODS_TABLE,
            ?SENDERS_TABLE,
            ?REFERENCES_TABLE,
            ?CLASS_GEN_TABLE,
            ?STATE_VARS_TABLE,
            ?GEN_EPOCH_TABLE
        ],
        rebuilt_classes => length(Indexed),
        rebuild_us => Elapsed
    }),
    {ok, #state{}}.

handle_call({register_class, Class, MethodXref}, _From, State) ->
    %% ADR 0087 §Atomicity, steps (1)-(4). Compute the next generation
    %% WITHOUT publishing it, insert the new rows under it, THEN publish the
    %% gen bump in one ETS write. Readers filter by `current_gen`, so until
    %% the publish they see the previous (consistent) generation and after it
    %% the fully-built new generation — never a partially-built view, and
    %% never an empty one. The old-gen rows are reclaimed asynchronously.
    NewGen = next_gen(Class),
    insert_method_xref_rows(Class, MethodXref, NewGen),
    publish_gen(Class, NewGen),
    schedule_sweep(Class, NewGen),
    {reply, ok, State};
handle_call({register_state_vars, Class, StateVarXref}, _From, State) ->
    %% Insert the new rows *before* removing any
    %% now-stale ones, rather than delete-then-insert. `state_var_line/2` is a
    %% direct ETS lookup outside this gen_server's serialization, so a
    %% concurrent reader can run between two separate ETS calls in this
    %% handler — delete-then-insert would let it observe a real gap where
    %% *every* row for a reloading class is momentarily absent (not just an
    %% old-vs-new value swap). Insert-first means a key retained across
    %% registrations is simply overwritten (a single atomic `ets:insert`),
    %% never absent; only a key genuinely dropped from the new set is deleted
    %% at all, and only after the new set already covers everything else. A
    %% reader hitting that one narrow window sees the old (soon-superseded)
    %% value rather than `undefined` — never a false negative for a still-
    %% current field. Still no generation protocol needed (see the module
    %% doc): instance variables are never hot-patched one at a time.
    OldNames = [Name || [Name] <- ets:match(?STATE_VARS_TABLE, {{Class, '$1'}, '_'})],
    NewNames = sets:from_list([Name || #{name := Name} <- StateVarXref], [{version, 2}]),
    Rows = state_var_rows(Class, StateVarXref),
    true = ets:insert(?STATE_VARS_TABLE, Rows),
    [
        ets:delete(?STATE_VARS_TABLE, {Class, Name})
     || Name <- OldNames, not sets:is_element(Name, NewNames)
    ],
    {reply, ok, State};
handle_call({purge_class, Class}, _From, State) ->
    do_purge_class(Class),
    {reply, ok, State};
handle_call({purge_method, Class, ClassSide, Selector}, _From, State) ->
    delete_method_rows(Class, ClassSide, Selector),
    {reply, ok, State};
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

handle_cast({sweep, Class, _RequestedGen}, State) ->
    %% ADR 0087 §Atomicity step (4): reclaim rows left under a generation
    %% older than the published one. Pure memory hygiene — readers already
    %% ignore these rows via the `current_gen` filter, so a delayed or dropped
    %% sweep is never a correctness problem.
    %%
    %% The keep-gen is re-read here rather than taken from the cast payload:
    %% several writes to the same class can enqueue several sweep casts, and an
    %% earlier sweep must not delete rows belonging to a generation a later
    %% write has since published. Re-reading the live `current_gen` makes every
    %% sweep converge on "keep only the current generation", which is always
    %% safe regardless of cast ordering.
    sweep_stale_gens(Class, current_gen(Class)),
    {noreply, State};
handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info(_Info, State) ->
    {noreply, State}.

terminate(_Reason, _State) ->
    %% ETS tables are owned by this process; they die automatically. The
    %% supervisor restart runs `init/1`, which rebuilds them from the class
    %% rows (BT-6346); nothing is repopulated at read time.
    ok.

code_change(OldVsn, State, Extra) ->
    beamtalk_hot_reload:code_change(OldVsn, State, Extra).

%%====================================================================
%% Internal: rebuild on restart (BT-6346)
%%====================================================================

-doc """
The xref inputs of every loaded class, read from `beamtalk_class_xref_inputs`.

The class's xref inputs (`beamtalk_class_metadata:lookup_xref_inputs/1`, ADR 0158)
are exactly what `beamtalk_class_publish` handed to `register_class/2` and
`register_state_vars/2` at publish, so replaying them reproduces the index: the
same lines, class references, synthetic accessors and provenance. A class with no
method rows is not indexed (as at publish, where `register_xref/2` is a no-op for
`[]`). The classes are the loaded ones (`loaded_class_entries/0`), so a class whose
process is dead and waits for its auto-restart is not replayed; its rows come back
when it restarts and publishes. Missing tables read as an empty node.
""".
-spec rebuild_inputs() -> [{class_name(), [method_xref_entry()], [map()]}].
rebuild_inputs() ->
    [
        {Class, MethodXref, StateVarXref}
     || {Class, _Pid} <- beamtalk_class_registry:loaded_class_entries(),
        {ok, MethodXref, StateVarXref} <- [beamtalk_class_metadata:lookup_xref_inputs(Class)]
    ].

-doc """
Insert every class's rows under generation `?REBUILD_GEN` and return the classes
that have method rows, i.e. the ones that get an `xref_class_gen` row. The rows
stay invisible to readers until that table is published (see `init/1`).
""".
-spec rebuild_index([{class_name(), [method_xref_entry()], [map()]}]) -> [class_name()].
rebuild_index(Inputs) ->
    StateVarRows = lists:append([state_var_rows(C, SV) || {C, _, SV} <- Inputs]),
    true = ets:insert(?STATE_VARS_TABLE, StateVarRows),
    lists:foldl(
        fun
            ({_Class, [], _}, Acc) ->
                Acc;
            ({Class, MethodXref, _}, Acc) ->
                ok = insert_method_xref_rows(Class, MethodXref, ?REBUILD_GEN),
                [Class | Acc]
        end,
        [],
        Inputs
    ).

-spec state_var_rows(class_name(), [map()]) -> [{{class_name(), atom()}, term()}].
state_var_rows(Class, StateVarXref) ->
    [{{Class, Name}, Line} || #{name := Name, line := Line} <- StateVarXref].

%%====================================================================
%% Internal: generation management
%%====================================================================

-doc """
Compute the next per-class generation WITHOUT publishing it. On first
registration the next generation is 1, otherwise `current + 1`.

ADR 0087 §Atomicity separates computing the new generation (this) from
publishing it (`publish_gen/2`): rows are inserted under the new gen first,
and only then is the gen made visible to readers, so there is no instant at
which `current_gen` points at a half-built generation.
""".
-spec next_gen(class_name()) -> gen().
next_gen(Class) ->
    case ets:lookup(?CLASS_GEN_TABLE, Class) of
        [] -> 1;
        [{_, Current}] -> Current + 1
    end.

-doc """
Publish `Gen` as `Class`'s current generation in one ETS write — the atomic
publish step (ADR 0087 §Atomicity step 3). After this returns, readers
filtering by `current_gen` observe the just-installed rows.
""".
-spec publish_gen(class_name(), gen()) -> ok.
publish_gen(Class, Gen) ->
    ok = bump_gen_epoch(),
    true = ets:insert(?CLASS_GEN_TABLE, {Class, Gen}),
    ok.

-doc """
Asynchronously reclaim rows for `Class` carrying a generation other than
`KeepGen` (ADR 0087 §Atomicity step 4). Cast to self so the synchronous
write call returns to the caller immediately; the sweep is memory hygiene,
not a correctness step (readers already filter stale gens out).
""".
-spec schedule_sweep(class_name(), gen()) -> ok.
schedule_sweep(Class, KeepGen) ->
    gen_server:cast(?MODULE, {sweep, Class, KeepGen}),
    ok.

-doc """
Delete every row for `Class` whose `gen` is not `KeepGen`, across all three
index tables. Runs inside the gen_server (the tables are `protected`), so it
never races a concurrent write to the same class.

`methods` rows are matched by their `{Class, _, _}` key with the owner gen
inside the value map; `senders` / `references` rows are keyed by selector /
referenced class with the owner + gen inside the value map. All three use a
`select_delete` guard `owner =:= Class andalso gen < KeepGen`.

The guard is `<` (strictly older), not `=/=`: when several writes to the
same class enqueue several sweep casts, an earlier sweep re-reads the live
`current_gen` (see `handle_cast`), but a row carrying a *newer* generation
than the one this sweep computed must never be deleted. Bounding deletion to
strictly-older generations makes every sweep idempotent and order-insensitive
— it only ever reclaims rows a later generation has already superseded.
""".
-spec sweep_stale_gens(class_name(), gen()) -> ok.
sweep_stale_gens(Class, KeepGen) ->
    %% Methods: key carries the class; value carries the gen.
    _ = ets:select_delete(
        ?METHODS_TABLE,
        [
            {
                {{Class, '_', '_'}, #{gen => '$1'}},
                [{'<', '$1', {const, KeepGen}}],
                [true]
            }
        ]
    ),
    StaleSiteSpec = [
        {
            {'_', #{owner => '$1', gen => '$2'}},
            [{'=:=', '$1', {const, Class}}, {'<', '$2', {const, KeepGen}}],
            [true]
        }
    ],
    _ = ets:select_delete(?SENDERS_TABLE, StaleSiteSpec),
    _ = ets:select_delete(?REFERENCES_TABLE, StaleSiteSpec),
    ok.

%%====================================================================
%% Internal: write helpers
%%====================================================================

-doc """
Insert all rows for a class's method_xref list under the given generation.
Each entry contributes one row to `methods`, plus one row per send to
`senders`, plus one row per reference to `references`.
""".
-spec insert_method_xref_rows(class_name(), [method_xref_entry()], gen()) -> ok.
insert_method_xref_rows(Class, MethodXref, Gen) ->
    lists:foreach(
        fun(Entry) -> insert_one_method(Class, Entry, Gen) end,
        MethodXref
    ),
    ok.

-spec insert_one_method(class_name(), method_xref_entry(), gen()) -> ok.
insert_one_method(Class, Entry, Gen) ->
    ClassSide = maps:get(class_side, Entry, false),
    Selector = maps:get(selector, Entry),
    Line = maps:get(line, Entry),
    SourceStatus = maps:get(source_status, Entry, indexed),
    Provenance = maps:get(provenance, Entry, class_body),
    Origin = maps:get(origin, Entry, undefined),

    MethodInfo = #{
        owner => Class,
        line => Line,
        source_status => SourceStatus,
        provenance => Provenance,
        origin => Origin,
        gen => Gen
    },
    true = ets:insert(?METHODS_TABLE, {{Class, ClassSide, Selector}, MethodInfo}),

    Sends = maps:get(sends, Entry, []),
    lists:foreach(
        fun(Send) ->
            SendSelector = maps:get(selector, Send),
            Site = #{
                owner => Class,
                class_side => ClassSide,
                method => Selector,
                line => maps:get(line, Send, Line),
                recv_kind => maps:get(recv_kind, Send, other),
                target_module => maps:get(target_module, Send, undefined),
                %% A `Send` map from a pre-ADR-0115 compiled module
                %% (or the runtime live-patch path) carries no `recv_type`
                %% key at all — defaulting to `dynamic` here, exactly like
                %% `recv_kind`/`target_module` already default for legacy
                %% rows, resolves identically to `senders_of/2`'s (ADR 0115
                %% Phase 3) "always relevant" read-time default for a
                %% genuinely absent key — both routes agree.
                recv_type => maps:get(recv_type, Send, dynamic),
                gen => Gen
            },
            true = ets:insert(?SENDERS_TABLE, {SendSelector, Site})
        end,
        Sends
    ),

    References = maps:get(references, Entry, []),
    lists:foreach(
        fun(Ref) ->
            RefClass = maps:get(class, Ref),
            Site = #{
                owner => Class,
                class_side => ClassSide,
                method => Selector,
                line => maps:get(line, Ref, Line),
                gen => Gen
            },
            true = ets:insert(?REFERENCES_TABLE, {RefClass, Site})
        end,
        References
    ),
    ok.

-doc """
Delete all rows belonging to a class from every table, including the
class's generation counter. Idempotent.

`senders` and `references` are keyed by selector / referenced class, so
the class-owner predicate lives inside the value map. ETS match_spec
maps support partial-key pattern matching (`#{owner => '$1'}`), so we
use `select_delete` with a guard on the owner field rather than the
non-existent literal-map `match_delete` form.
""".
-spec do_purge_class(class_name()) -> ok.
do_purge_class(Class) ->
    %% Bump the epoch, then drop the generation row BEFORE any data row: a
    %% `read_stable/2` snapshot that still shows `Class` was taken before every
    %% row delete below, hence after its fetch, so it never pairs a live gen
    %% with a half-purged fetch.
    ok = bump_gen_epoch(),
    true = ets:delete(?CLASS_GEN_TABLE, Class),
    %% Methods are keyed by {Class, ClassSide, Selector} — direct key match.
    true = ets:match_delete(?METHODS_TABLE, {{Class, '_', '_'}, '_'}),
    %% Senders / references — match on the value map's owner field.
    _ = ets:select_delete(
        ?SENDERS_TABLE,
        [{{'_', #{owner => '$1'}}, [{'=:=', '$1', {const, Class}}], [true]}]
    ),
    _ = ets:select_delete(
        ?REFERENCES_TABLE,
        [{{'_', #{owner => '$1'}}, [{'=:=', '$1', {const, Class}}], [true]}]
    ),
    %% State-var rows are keyed by {Class, Name} — direct match.
    true = ets:match_delete(?STATE_VARS_TABLE, {{Class, '_'}, '_'}),
    ok.

-doc """
Delete rows for one specific method (Class, ClassSide, Selector).
Senders / references entries for the method are scrubbed by matching
the value map's owner + class_side + method fields via `select_delete`.
""".
-spec delete_method_rows(class_name(), class_side(), selector()) -> ok.
delete_method_rows(Class, ClassSide, Selector) ->
    true = ets:match_delete(?METHODS_TABLE, {{Class, ClassSide, Selector}, '_'}),
    MatchSpec = [
        {
            {'_', #{owner => '$1', class_side => '$2', method => '$3'}},
            [
                {'=:=', '$1', {const, Class}},
                {'=:=', '$2', {const, ClassSide}},
                {'=:=', '$3', {const, Selector}}
            ],
            [true]
        }
    ],
    _ = ets:select_delete(?SENDERS_TABLE, MatchSpec),
    _ = ets:select_delete(?REFERENCES_TABLE, MatchSpec),
    ok.
