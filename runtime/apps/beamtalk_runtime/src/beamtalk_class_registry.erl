%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_registry).

%%% **DDD Context:** Object System Context

-moduledoc """
Class registry and hierarchy management for Beamtalk.

Provides stateless lookup and hierarchy functions for the class system.
These functions are used across many
runtime modules (dispatch, primitive, stdlib, beamtalk_interface, REPL).

Extracted from `beamtalk_object_class` for single-responsibility.

## Responsibilities

- Whether a class exists, and which there are, from the metadata rows
- Class hierarchy ETS table management
- Inheritance queries (inherits_from/2)
- Class-redefinition collision-warning tracking (record/drain)
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([
    class_exists/1,
    all_class_names/0,
    live_class_entries/0,
    live_code_entries/0,
    user_classes/0,
    resolve_class_object/1,
    backing_module/1,
    ensure_pg_started/0,
    ensure_class_warnings_table/0,
    record_class_collision_warning/3,
    drain_class_warnings_by_names/1,
    record_pending_load_error/2,
    drain_pending_load_errors_by_names/1,
    pending_load_error/1,
    clear_pending_load_errors_by_names/1,
    validate_class_update/3,
    is_stdlib_module/1,
    is_bootstrap_stub_module/1,
    is_builtin_module/1,
    class_name_for_module/1,
    module_to_class_map/0,
    inherits_from/2,
    direct_subclasses/1,
    all_subclasses/1,
    class_object_tag/1,
    class_side_key_parse/1,
    get_method_return_type/2,
    get_class_method_return_type/2,
    await_removal/1,
    is_deliberate_stop/1,
    ensure_rename_tables/0,
    ensure_pending_errors_table/0,
    forget_renames_to/1,
    mark_renaming/3,
    clear_renaming/2,
    unfinished_renames/0,
    await_rename/1,
    await_rename/2,
    rename_wait_deadline/0,
    rename_in_flight/1,
    record_rename/2,
    current_name/1,
    renamed_names/0,
    forget_renames_from/1,
    forget_renames_to_gone/0,
    meta_backing_module/1,
    ensure_static_call_keys_table/0,
    record_static_call_tag/1,
    forget_static_call_tag/1,
    static_call_key_tags/0
]).

-ifdef(TEST).
-export([
    drain_class_warnings_by_qualified_names/1
]).
-endif.

-export_type([
    class_entry/0,
    user_class_entry/0
]).

-type class_name() :: atom().
%% A rename record a rename has seen: its key and its token, the identity of the record
%% (`{Earlier, Target, Token}` in `beamtalk_class_renames`; BT-6486).
-type rename_ref() :: {class_name(), integer()}.

%%====================================================================
%% Class Lookup
%%====================================================================

-doc """
Whether a class has the name `ClassName`: its row is there (`beamtalk_class_metadata`).

One `persistent_term` read when it has (`beamtalk_class_metadata:is_published/1`), and no message,
so it is safe anywhere. A class that is being defined exists once
its row is written, one that is being removed until its row is dropped, and one that is being
renamed under both names until the old row goes. So while a rename is in progress a reader may find
the class under both names, and never under neither. When the rename has answered, or the next
registrar has finished one that was cut off, only the new name is there (BT-7073).
It does not follow a finished rename: `current_name/1` does.
""".
-spec class_exists(class_name()) -> boolean().
class_exists(ClassName) ->
    beamtalk_class_metadata:is_published(ClassName).

-doc """
Wait until no removal of `ClassName` is running: `ok`, or `{error, timeout}` when one still is
after `class_removal_wait_ms` (`beamtalk_class_removal:await/1`, woken by the removal).

The class's constructor owner does not wait: a removal stops it, and the wait would last to the
deadline. Nor does the removal's own process.
""".
-spec await_removal(class_name()) -> ok | {error, timeout}.
await_removal(ClassName) ->
    case beamtalk_constructor_owner:is_owner_of(ClassName) of
        true -> ok;
        false -> beamtalk_class_removal:await(ClassName)
    end.

%% How long (ms, monotonic) a define waits for a rename of its superclass that is in flight
%% (BT-6492, BT-6501).
-define(RENAME_WAIT_MS, 1000).

-doc """
Wait until no rename of `ClassName` is in flight (`mark_renaming/3`), bounded by the rename
wait (one second, monotonic): `ok` at once when there is none, `ok` once it has finished, or
`{error, timeout}`. A rename has finished when the class holds its new name, the new name's
row is published and the old name's row and records are settled (`clear_renaming/2`).
""".
-spec await_rename(class_name()) -> ok | {error, timeout}.
await_rename(ClassName) ->
    await_rename(ClassName, rename_wait_deadline()).

-doc """
`await_rename/1` bounded by the monotonic `Deadline` (ms) instead of a fresh rename wait: a
caller that waits for several renames in turn (a ClassBuilder define following its
superclass through renames, BT-6558) takes one `rename_wait_deadline/0` for all of them.
""".
-spec await_rename(class_name(), integer()) -> ok | {error, timeout}.
await_rename(ClassName, Deadline) ->
    beamtalk_class_removal:await_mark(
        {rename, ClassName}, fun() -> renamer(ClassName) end, Deadline
    ).

-doc "The monotonic deadline (ms) of a rename wait that starts now (one second).".
-spec rename_wait_deadline() -> integer().
rename_wait_deadline() ->
    erlang:monotonic_time(millisecond) + ?RENAME_WAIT_MS.

-doc """
The names of the classes on this node: those with a row (`class_exists/1`). The rows are
node-local, so a connected peer's classes are never among them (BT-5192).
""".
-spec all_class_names() -> [class_name()].
all_class_names() ->
    [Name || {Name, _Module} <- live_class_entries()].

-doc """
Every class on this node with its module, in no particular order. One ETS read and no message,
so it is safe anywhere (BT-3820).
""".
-type class_entry() :: {class_name(), module()}.
-spec live_class_entries() -> [class_entry()].
live_class_entries() ->
    beamtalk_class_metadata:foldl_modules(fun(Entry, Acc) -> [Entry | Acc] end, []).

-doc "`live_class_entries/0` with the module that the older actors of a class run (BT-7130).".
-spec live_code_entries() -> [class_entry()].
live_code_entries() ->
    beamtalk_class_metadata:foldl_code_modules(fun(Entry, Acc) -> [Entry | Acc] end, []).

-doc """
The class objects of the classes that have a source file, so without the standard library and
the classes a `ClassBuilder` made.
""".
-type user_class_entry() :: beamtalk_class_object:class_object().
-spec user_classes() -> [user_class_entry()].
user_classes() ->
    [
        beamtalk_class_object:new(Name)
     || {Name, Module} <- live_class_entries(),
        beamtalk_reflection:source_file_from_module(Module) =/= nil
    ].

-doc """
Resolve a class name atom to a class object, or
`undefined` if the class is not registered.

Promoted from `beamtalk_behaviour_intrinsics:atom_to_class_object/1`'s body
(ADR 0126 Phase 0.5 finding (e), Amendment section). `atom_to_class_object/1`
is now a thin wrapper over this, converting `undefined` to the Beamtalk `nil`
sentinel it has always returned; this function stays in this module's own
`undefined`-for-absent convention.

Also `beamtalk_wire:decode/1`'s resolve step for a `{'\$beamtalk_class_ref',
ClassName}` (ADR 0126 §5.1/§5.5): a class object rewritten to a by-name
reference on encode is resolved back to **this** (the receiving) node's class
of the same name here, never a reference into the sending node.
""".
-spec resolve_class_object(class_name()) -> beamtalk_class_object:class_object() | undefined.
resolve_class_object(ClassName) when is_atom(ClassName) ->
    case class_exists(ClassName) of
        false -> undefined;
        true -> beamtalk_class_object:new(ClassName)
    end.

-doc """
The backing Erlang module of a loaded class, or `undefined` when the class is
unknown. Never raises. The one place that turns a class
name into the module a `#beamtalk_object{}` for an actor needs.
""".
-spec backing_module(class_name()) -> module() | undefined.
backing_module(ClassName) ->
    case beamtalk_class_metadata:lookup_module(ClassName) of
        {ok, Module} -> Module;
        not_found -> undefined
    end.

%%====================================================================
%% Process Group & ETS Bootstrap
%%====================================================================

-doc """
Ensure the node-local `pg` scope (`beamtalk_local_pg`) is started.
It holds the spawn-family supervisor-instance group (classes are enumerated from
the metadata rows, not a group).
""".
-spec ensure_pg_started() -> ok.
ensure_pg_started() ->
    beamtalk_local_pg:ensure_started().

-doc """
Ensure the class collision warnings ETS table exists.
Stores collision warnings keyed by {Package, ClassName}.
Uses bag type so multiple warnings per class are all captured.
Uses try/catch to handle concurrent creation race (TOCTOU safe).
Keyed by {Package | undefined, ClassName} so that draining warnings for one
package doesn't affect another's.
Uses {heir, ...} to prevent table loss when owner dies.
""".
-spec ensure_class_warnings_table() -> ok.
ensure_class_warnings_table() ->
    beamtalk_ets_heir:ensure_shared_table(beamtalk_class_warnings, [
        bag, public, named_table, {write_concurrency, true}
    ]).

-doc """
Record a class collision warning keyed by {Package, ClassName}.
Called by beamtalk_object_class when update_class detects a module mismatch.
Package is extracted from NewModule (the replacing module) so that
warnings can be drained per-package during selective reloads.
""".
-spec record_class_collision_warning(atom(), atom(), atom()) -> ok.
record_class_collision_warning(ClassName, OldModule, NewModule) ->
    ensure_class_warnings_table(),
    Package = beamtalk_module_name:package_of(NewModule),
    ets:insert(beamtalk_class_warnings, {{Package, ClassName}, OldModule, NewModule}),
    ok.

-doc """
Drain collision warnings for the given class names after a file load.
Called by the REPL load handler after loading a file, to collect
warnings and surface them to the client. Removes entries from the table.
Drains ALL packages for each class name.

Non-atomic (`match_object` then `delete_object`) — a concurrent
insert landing between the two survives. Acceptable
here because "ALL packages for a class name" is inherently a wider,
best-effort sweep (the caller already can't pin down which package's warning
it wants); a warning added mid-drain is picked up by the next drain instead of
being dropped.
""".
-spec drain_class_warnings_by_names([atom()]) -> [{atom(), atom(), atom()}].
drain_class_warnings_by_names(ClassNames) ->
    case ets:info(beamtalk_class_warnings) of
        undefined ->
            [];
        _ ->
            lists:flatmap(
                fun(ClassName) ->
                    %% Key is {Package, ClassName}. Use match_object
                    %% to drain all packages for this class name. Unlike the old
                    %% ets:take/2, this is not atomic — concurrent inserts between
                    %% match and delete may survive (which is correct behavior).
                    Pattern = {{'_', ClassName}, '_', '_'},
                    Matches = ets:match_object(beamtalk_class_warnings, Pattern),
                    lists:foreach(
                        fun(Entry) ->
                            ets:delete_object(beamtalk_class_warnings, Entry)
                        end,
                        Matches
                    ),
                    [{CN, OldMod, NewMod} || {{_Pkg, CN}, OldMod, NewMod} <- Matches]
                end,
                ClassNames
            )
    end.

-ifdef(TEST).
-doc """
Drain collision warnings for the given {Package, ClassName} pairs.
Package-aware drain that only removes warnings for the specified
package, leaving other packages' warnings intact. Test-only (BT-4903): no production
caller.

Atomic (`ets:take/2`) — stronger than
`drain_class_warnings_by_names/1`'s match-then-delete, since the package
context here is precise enough that a concurrent insert for the same
{Package, ClassName} key should not silently survive the drain.
""".
-spec drain_class_warnings_by_qualified_names([{binary() | undefined, atom()}]) ->
    [{atom(), atom(), atom()}].
drain_class_warnings_by_qualified_names(QualifiedNames) ->
    case ets:info(beamtalk_class_warnings) of
        undefined ->
            [];
        _ ->
            lists:flatmap(
                fun({Package, ClassName}) ->
                    %% ets:take/2 atomically removes and returns entries (OTP 21+).
                    [
                        {CN, OldMod, NewMod}
                     || {{_Pkg, CN}, OldMod, NewMod} <-
                            ets:take(beamtalk_class_warnings, {Package, ClassName})
                    ]
                end,
                QualifiedNames
            )
    end.
-endif.

-doc """
Record a structured error to be surfaced after a failed module load.
Called by beamtalk_object_class when update_class detects stdlib shadowing.
The error is keyed by class name (atom) and drained by the REPL load handler
after code:load_binary returns {error, _} due to on_load failure.
""".
-spec record_pending_load_error(atom(), #beamtalk_error{}) -> ok.
record_pending_load_error(ClassName, Error) ->
    ensure_pending_errors_table(),
    ets:insert(beamtalk_pending_load_errors, {ClassName, Error}),
    ok.

-doc """
The error parked for `ClassName` by the last load that was refused, left in place. A load that
passes the `module_abi` gate clears it.
""".
-spec pending_load_error(atom()) -> {ok, #beamtalk_error{}} | none.
pending_load_error(ClassName) ->
    try ets:lookup(beamtalk_pending_load_errors, ClassName) of
        [{_, Error}] -> {ok, Error};
        [] -> none
    catch
        error:badarg -> none
    end.

-doc """
Drain pending load errors for the given class names.
Called by the REPL load handler after a failed code:load_binary,
to retrieve any structured stdlib_shadowing errors for the attempted classes.
Removes entries from the table (atomically via ets:take/2).
""".
-spec drain_pending_load_errors_by_names([atom()]) -> [{atom(), #beamtalk_error{}}].
drain_pending_load_errors_by_names(ClassNames) ->
    case ets:info(beamtalk_pending_load_errors) of
        undefined ->
            [];
        _ ->
            lists:flatmap(
                fun(ClassName) ->
                    [{CN, Err} || {CN, Err} <- ets:take(beamtalk_pending_load_errors, ClassName)]
                end,
                ClassNames
            )
    end.

-doc """
Discard any pending load errors for the given class names (BT-3773).
Called by every loader immediately before its own `code:load_binary/3`, so the
drain that follows a failed load only sees errors parked by that attempt, assuming
no other process loads the same class at the same time (the clear, load and drain
sequence is not atomic across concurrent loaders; the worst case is a degraded
error detail, never half-applied state).
Paths that trigger the same `-on_load` gate but never drain
(`beamtalk_module_activation`, code-server autoload) otherwise leave an entry
behind that a later, unrelated failure of the same class would be blamed on.
Covers every parked kind (`abi_mismatch`, `restart_required`, `stdlib_shadowing`).
""".
-spec clear_pending_load_errors_by_names([atom()]) -> ok.
clear_pending_load_errors_by_names(ClassNames) ->
    case ets:info(beamtalk_pending_load_errors) of
        undefined ->
            ok;
        _ ->
            lists:foreach(
                fun(ClassName) -> ets:delete(beamtalk_pending_load_errors, ClassName) end,
                ClassNames
            )
    end.

-doc """
Validate a class update for stdlib shadowing and cross-module redefinition.
Rejects updates where a user module tries to shadow a stdlib class.
Emits a warning when a class is redefined from a different module.
Returns ok if the update is permitted, {error, Error} if it must be rejected.
""".
-spec validate_class_update(atom(), atom(), map()) -> ok | {error, #beamtalk_error{}}.
validate_class_update(ClassName, OldModule, ClassInfo) ->
    NewModule = maps:get(module, ClassInfo, OldModule),
    case is_stdlib_module(OldModule) andalso not is_stdlib_module(NewModule) of
        true ->
            Error0 = beamtalk_error:new(stdlib_shadowing, ClassName),
            Error1 = beamtalk_error:with_hint(
                Error0,
                <<"Choose a different class name. Stdlib class names are protected.">>
            ),
            ?LOG_WARNING("Rejected stdlib class shadowing attempt", #{
                class => ClassName,
                stdlib_module => OldModule,
                user_module => NewModule,
                domain => [beamtalk, runtime]
            }),
            record_pending_load_error(ClassName, Error1),
            {error, Error1};
        false ->
            case OldModule =:= NewModule of
                false ->
                    %% Bootstrap stubs (Class, Metaclass, ClassBuilder) are intentionally
                    %% replaced by compiled stdlib modules during startup. This is expected
                    %% behaviour, not a collision — suppress the warning.
                    case is_bootstrap_stub_module(OldModule) andalso is_stdlib_module(NewModule) of
                        true ->
                            ?LOG_DEBUG("Bootstrap stub replaced by stdlib module", #{
                                class => ClassName,
                                stub => OldModule,
                                stdlib => NewModule,
                                domain => [beamtalk, runtime]
                            });
                        false ->
                            ?LOG_WARNING("Class redefined from different module", #{
                                class => ClassName,
                                old_module => OldModule,
                                new_module => NewModule,
                                domain => [beamtalk, runtime]
                            }),
                            record_class_collision_warning(ClassName, OldModule, NewModule)
                    end;
                true ->
                    ok
            end,
            ok
    end.

-doc """
Returns true if the given module atom belongs to the Beamtalk stdlib.
Stdlib modules have the prefix 'bt@stdlib@'.

Delegates to `beamtalk_module_name:is_stdlib_module/1`, the single
authority for this check (was byte-identical to
`beamtalk_behaviour_intrinsics:is_stdlib_module_name/1`).
""".
-spec is_stdlib_module(atom()) -> boolean().
is_stdlib_module(Module) ->
    beamtalk_module_name:is_stdlib_module(Module).

-doc """
Resolve a compiled BEAM module atom to its Beamtalk class name via the class
metadata table.

Authoritative — unlike the snake_case→CamelCase string heuristic
(`beamtalk_module_name:snake_to_class/1`), this reads each class's actual
registered name rather than guessing one from its module name, so it cannot
mis-capitalize acronym-cased classes (`bt@stdlib@beamerror` heuristically
re-capitalizes to `'Beamerror'`, but the real class is `'BEAMError'`).

Returns `not_found` when no registered class has this module, not an error —
callers should fall back to the string heuristic in that case, exactly as
`beamtalk_workspace_project_sync:module_to_class_name_map/0` already does in bulk.

Independent of the number of loaded classes on a warm read: the answer is
its own small row in `beamtalk_class_derived_cache` (key
`{module_class, Module}`, `not_found` cached too), so a hit is one ETS lookup
of a single `{ok, Name} | not_found` term. Every class write that can change
a row's module flushes the cache (the same `invalidate/0` the whole-map entry
relies on); the first read of a module afterwards derives its row from
`module_to_class_map/0`, which pays one ETS fold shared by every module until
the next class write. To resolve many modules at once, fetching that map once
(`module_to_class_map/0`) avoids even the per-module row.

A persistent_term copy of the map was rejected: replacing it triggers a global
GC, and a class load rewrites it once per class (hundreds at boot).
""".
-spec class_name_for_module(atom()) -> {ok, class_name()} | not_found.
class_name_for_module(Module) when is_atom(Module) ->
    beamtalk_class_derived_cache:fetch({module_class, Module}, fun() ->
        Answer =
            case maps:find(Module, module_to_class_map()) of
                {ok, Name} -> {ok, Name};
                error -> not_found
            end,
        {cache, Answer}
    end);
class_name_for_module(_) ->
    not_found.

-doc """
The full module→class-name map, built from the class metadata table in a
single pass and memoised in `beamtalk_class_derived_cache` (key
`module_to_class_map`; every class metadata write that can change a row's
module flushes it, so a reload or new class is seen on the next call).
`class_name_for_module/1` is a lookup in this map; use the map directly to
resolve many modules at once (e.g. `beamtalk_stack_frame:wrap/1`).

A class that `ClassBuilder` redefined has the module it had, which its older actors run.
Backed by `beamtalk_class_metadata:foldl_code_modules/2`, a plain
`read_concurrency: true` ETS fold.
""".
-spec module_to_class_map() -> #{atom() => class_name()}.
module_to_class_map() ->
    beamtalk_class_derived_cache:fetch(module_to_class_map, fun() ->
        {cache,
            beamtalk_class_metadata:foldl_code_modules(
                fun({Name, Mod}, Acc) -> Acc#{Mod => Name} end,
                #{}
            )}
    end).

-doc """
Returns true if the given module atom is a bootstrap stub.
Bootstrap stubs are hand-written modules that register placeholder classes
(Class, Metaclass, ClassBuilder) before the compiled stdlib loads.
They are intentionally replaced during stdlib initialization.
""".
-spec is_bootstrap_stub_module(atom()) -> boolean().
is_bootstrap_stub_module(beamtalk_class_bt) -> true;
is_bootstrap_stub_module(beamtalk_metaclass_bt) -> true;
is_bootstrap_stub_module(beamtalk_class_builder_bt) -> true;
is_bootstrap_stub_module(_) -> false.

-doc """
Whether `Module` is that of a class that comes with Beamtalk: a stdlib module, or a
bootstrap stub, whose module is not named like a stdlib module.
""".
-spec is_builtin_module(atom()) -> boolean().
is_builtin_module(Module) ->
    is_stdlib_module(Module) orelse is_bootstrap_stub_module(Module).

-doc """
Ensure the pending load errors ETS table exists.
Uses {heir, ...} to prevent table loss when owner dies.
""".
-spec ensure_pending_errors_table() -> ok.
ensure_pending_errors_table() ->
    beamtalk_ets_heir:ensure_shared_table(beamtalk_pending_load_errors, [
        set, public, named_table, {write_concurrency, true}
    ]).

%%====================================================================
%% Hierarchy Queries
%%====================================================================

-doc """
Check if a class inherits from a given ancestor (walks superclass chain).

Uses ETS hierarchy table for O(1) lookups per level instead of
gen_server calls. No process messaging needed — pure ETS reads.

Returns true if ClassName is equal to or a subclass of Ancestor.
Returns false if the class is not in the hierarchy table (safe during bootstrap).
Used by beamtalk_exception_handler for hierarchy-aware matching, and (via
`beamtalk_class_derived_cache:inherits_from/2`) by `isKindOf:`.

Walked with `beamtalk_hierarchy:walk_or_warn/4`, bounded by
`?MAX_HIERARCHY_DEPTH` like every other ancestor walk: a superclass cycle in
the metadata answers `false` (with a warning) rather than looping forever on
a hot dispatch path.

""".
-spec inherits_from(class_name() | none, class_name()) -> boolean().
inherits_from(ClassName, Ancestor) ->
    Step = fun(Name, _Depth) ->
        case beamtalk_class_metadata:lookup_superclass(Name) of
            _ when Name =:= Ancestor -> {found, true};
            {ok, Super} -> {next, Super};
            not_found -> not_found
        end
    end,
    case beamtalk_hierarchy:walk_or_warn(ClassName, Step, inherits_from, #{ancestor => Ancestor}) of
        {found, true} -> true;
        not_found -> false;
        {cycle, _} -> false
    end.

-doc """
Return sorted list of direct subclass names for a given class.

Queries the ETS hierarchy table for all classes whose superclass
matches the given class name. Returns sorted atom list for deterministic output.
""".
-spec direct_subclasses(class_name()) -> [class_name()].
direct_subclasses(ClassName) ->
    lists:sort(beamtalk_class_metadata:match_subclasses(ClassName)).

-doc """
Return sorted list of all subclass names recursively.

Walks the hierarchy tree depth-first, collecting all transitive
subclasses. Returns sorted atom list for deterministic output.

Each class is visited once, so a superclass cycle in the metadata, which the registrar
refuses to make (BT-7131), would end the walk and not loop. That matters because it also
runs inside the registrar, for the warnings about subclasses that a change does not reach.
""".
-spec all_subclasses(class_name()) -> [class_name()].
all_subclasses(ClassName) ->
    lists:sort(all_subclasses_acc([ClassName], #{ClassName => true}, [])).

-doc "Accumulator helper for all_subclasses/1; walks hierarchy depth-first.".
-spec all_subclasses_acc([class_name()], #{class_name() => true}, [class_name()]) ->
    [class_name()].
all_subclasses_acc([], _Seen, Acc) ->
    Acc;
all_subclasses_acc([Current | Rest], Seen, Acc) ->
    Children = [C || C <- direct_subclasses(Current), not is_map_key(C, Seen)],
    Seen1 = lists:foldl(fun(C, S) -> S#{C => true} end, Seen, Children),
    all_subclasses_acc(Children ++ Rest, Seen1, Children ++ Acc).

%%====================================================================
%% Class Object Identity
%%====================================================================

-doc """
The class-side *key* of a class name: `'Point'` -> `'Point class'`.

An opaque atom for naming the class side of a class in a key (a static-call key,
the xref index, a shadow-flag key, a log-config entry). It is **not** how a class
object is built or recognised: a class object is a tagged tuple
(`beamtalk_class_object`, ADR 0158 D2) and nothing tests its name for a suffix.
`class_side_key_parse/1` is the one inverse, for the stores that persist the key.
""".
-spec class_object_tag(atom()) -> atom().
class_object_tag(ClassName) when is_atom(ClassName) ->
    %% BT-4758: memoised per class in `persistent_term` (one read, no atom-table
    %% hash or list building on the hot class-send path). The tag is a pure
    %% function of the name, so concurrent first calls store the same term (a
    %% no-op) and a stale entry can never be wrong. Adding a key never triggers
    %% a global GC; entries are never erased, matching the atom they hold.
    Key = {?MODULE, class_object_tag, ClassName},
    case persistent_term:get(Key, undefined) of
        undefined ->
            % elp:fixme W0023 intentional atom creation
            Tag = list_to_atom(atom_to_list(ClassName) ++ " class"),
            persistent_term:put(Key, Tag),
            Tag;
        Tag ->
            Tag
    end.

-doc """
Split a key built by `class_object_tag/1` into its class name and whether it
names the class side: `'Point class'` -> `{'Point', true}`, `'Point'` ->
`{'Point', false}`. The inverse of `class_object_tag/1` for stores that persist
the key (xref, log config, the REPL's class-side doc lookups); never a test on a
runtime value (a class object is recognised by its tag, `beamtalk_class_object`).
A binary is parsed without minting atoms (`error` when its base is unknown).
""".
-spec class_side_key_parse(atom() | binary()) -> {atom(), boolean()} | error.
class_side_key_parse(Key) when is_atom(Key) ->
    %% The base atom is derived from one already in the table, so this mints at
    %% most one atom per key.
    {Base, IsClassSide} = split_class_side_key(atom_to_binary(Key, utf8)),
    % elp:fixme W0023 intentional atom creation, one per class key
    {binary_to_atom(Base, utf8), IsClassSide};
class_side_key_parse(Key) when is_binary(Key) ->
    %% Caller input: never mints an atom, so an unknown name is `error`.
    {Base, IsClassSide} = split_class_side_key(Key),
    try binary_to_existing_atom(Base, utf8) of
        BaseAtom -> {BaseAtom, IsClassSide}
    catch
        error:badarg -> error
    end.

-spec split_class_side_key(binary()) -> {binary(), boolean()}.
split_class_side_key(Key) ->
    Size = byte_size(Key) - 6,
    case Size > 0 andalso binary:part(Key, Size, 6) =:= <<" class">> of
        true -> {binary:part(Key, 0, Size), true};
        false -> {Key, false}
    end.

%%====================================================================
%% Renames
%%====================================================================

-doc """
Ensure the tables of renames exist (idempotent): `beamtalk_class_renames`, the records that lead
from an old name to the class's current one, and `beamtalk_class_renaming`, the marks of the
renames in flight.
""".
-spec ensure_rename_tables() -> ok.
ensure_rename_tables() ->
    beamtalk_ets_heir:ensure_shared_table(beamtalk_class_renames, [
        set, public, named_table, {read_concurrency, true}
    ]),
    beamtalk_ets_heir:ensure_shared_table(beamtalk_class_renaming, [
        set, public, named_table, {read_concurrency, true}
    ]).

-doc """
Mark `ClassName` as being renamed to `NewName` by the live process `Pid` (BT-6501): a define of
a subclass waits for it (`await_rename/2`). Set before the rename changes anything and cleared
(`clear_renaming/2`) once it is over. A mark whose process is dead holds nobody up; it tells the
next registrar what to finish (`unfinished_renames/0`).
""".
-spec mark_renaming(class_name(), class_name(), pid()) -> ok.
mark_renaming(ClassName, NewName, Pid) ->
    ensure_rename_tables(),
    ets:insert(beamtalk_class_renaming, {ClassName, NewName, Pid}),
    ok.

-doc """
Clear the mark `mark_renaming/3` set for `ClassName` by `Pid` (idempotent). Only that mark: a
class that took the old name while the rename was finishing, and began a rename of its own,
keeps its mark.
""".
-spec clear_renaming(class_name(), pid()) -> ok.
clear_renaming(ClassName, Pid) ->
    ensure_rename_tables(),
    ets:match_delete(beamtalk_class_renaming, {ClassName, '_', Pid}),
    beamtalk_class_removal:wake({rename, ClassName}).

-doc """
The marks of renames that a killed registrar left (`mark_renaming/3`), as
`{OldName, NewName, DeadPid}`. The next registrar finishes them.
""".
-spec unfinished_renames() -> [{class_name(), class_name(), pid()}].
unfinished_renames() ->
    [
        Mark
     || {_Name, _NewName, Pid} = Mark <- ets:tab2list(beamtalk_class_renaming),
        not is_process_alive(Pid)
    ].

-doc """
Whether a rename of `ClassName` is in flight (`mark_renaming/3`, by a live process). Never
blocks.
""".
-spec rename_in_flight(class_name()) -> boolean().
rename_in_flight(ClassName) ->
    renamer(ClassName) =/= none.

%% The live process renaming `ClassName`, or `none`. A mark whose process is dead is stale.
-spec renamer(class_name()) -> pid() | none.
renamer(ClassName) ->
    ensure_rename_tables(),
    case ets:lookup(beamtalk_class_renaming, ClassName) of
        [{ClassName, _NewName, Pid}] ->
            case is_process_alive(Pid) of
                true -> Pid;
                false -> none
            end;
        [] ->
            none
    end.

-doc """
Drop the rename records that lead away from `ClassName`: a class holds the name now
(`beamtalk_class_registrar` calls this once its row is there), so an earlier class's rename
away from it is history. A record left behind would lead an object of this class to the
renamed one once this class is removed.
""".
-spec forget_renames_from(class_name()) -> ok.
forget_renames_from(ClassName) ->
    try ets:delete(beamtalk_class_renames, ClassName) of
        true -> ok
    catch
        error:badarg -> ok
    end.

-doc """
Whether the exit `Reason` of a process is a deliberate stop rather than a crash: `normal`,
`shutdown` or `{shutdown, _}`, what `gen_server:stop/1` and a supervisor's shutdown use.
""".
-spec is_deliberate_stop(term()) -> boolean().
is_deliberate_stop(normal) -> true;
is_deliberate_stop(shutdown) -> true;
is_deliberate_stop({shutdown, _}) -> true;
is_deliberate_stop(_) -> false.

-doc """
A class removed on purpose is gone (BT-6479): the rename records that lead to its name go with
it, so a later, unrelated class under that name is not what an old class object resolves to.
""".
-spec forget_renames_to(class_name()) -> ok.
forget_renames_to(ClassName) ->
    %% Skipped while a class holds the name: the records then lead to that class.
    case class_exists(ClassName) of
        true ->
            ok;
        false ->
            try
                true = ets:match_delete(beamtalk_class_renames, {'_', ClassName, '_'}),
                ok
            catch
                error:badarg -> ok
            end
    end.

-doc """
`forget_renames_to/1` for every name that no class holds: what a registrar killed right after it
removed a class has not done.
""".
-spec forget_renames_to_gone() -> ok.
forget_renames_to_gone() ->
    lists:foreach(
        fun forget_renames_to/1,
        lists:usort(ets:select(beamtalk_class_renames, [{{'_', '$1', '_'}, [], ['$1']}]))
    ).

%% The records are the caller's snapshot (`renames_leading_to/1`), not read here.
-spec move_renames([rename_ref()], class_name(), class_name()) -> ok.
move_renames(Refs, OldName, NewName) ->
    ensure_rename_tables(),
    %% Compare-and-swap on the record's token, not only on its target: a record dropped since
    %% the snapshot (a class was defined under the earlier name) stays dropped,
    %% and a record written again for the same name since is another record, and stays.
    _ = [
        ets:select_replace(beamtalk_class_renames, [
            {{K, OldName, Token}, [], [{{K, NewName, Token}}]}
        ])
     || {K, Token} <- Refs
    ],
    ok.

-doc """
The names whose rename record leads to `Name` (BT-6486).
""".
-spec renames_leading_to(class_name()) -> [rename_ref()].
renames_leading_to(Name) ->
    ensure_rename_tables(),
    [{Earlier, Token} || [Earlier, Token] <- ets:match(beamtalk_class_renames, {'$1', Name, '$2'})].

-doc """
Record that the class named `OldName` is now named `NewName` (BT-6479), keyed by the
old name so a class object that holds `OldName` can follow the rename. Written by both
renames, in place (`beamtalk_class_registrar:rename/2`) and by a new process
(`beamtalk_class_refactor:classRenameTo/3`). Dropped when a class is defined as `OldName`
again (`forget_renames_from/1`).
""".
-spec record_rename(class_name(), class_name()) -> ok.
record_rename(OldName, NewName) when OldName =/= NewName ->
    ok = move_renames(renames_leading_to(OldName), OldName, NewName),
    ets:insert(beamtalk_class_renames, {OldName, NewName, erlang:unique_integer([monotonic])}),
    ok;
record_rename(Name, Name) ->
    ok.

-doc """
The name a class object that holds `HeldName` stands for now (BT-6479), or `not_found`.

A class object stands for its name, and follows a rename:

1. a class holds `HeldName` (it has a row, also one that an in-flight rename has not moved
   yet): `HeldName`. A different class
   defined under the old name after a rename wins here, once its row is there (BT-6512);
2. else the rename record leads from `HeldName` to the class's current name (a chain of
   renames is followed; the end must hold a class);
3. else `not_found`, which a read answers empty and an edit raises as `class_not_found`.

Read-only and by name: no pid of the class object is consulted.
""".
-spec current_name(class_name()) -> {ok, class_name()} | not_found.
current_name(HeldName) ->
    follow_rename(HeldName, HeldName, 0).

%% How many renames `current_name/1` follows before it gives up.
-define(MAX_RENAME_HOPS, 64).

-spec follow_rename(class_name(), class_name(), non_neg_integer()) ->
    {ok, class_name()} | not_found.
follow_rename(Name, _Held, Depth) when Depth > ?MAX_RENAME_HOPS ->
    %% A cycle cannot be recorded (a class that takes a name drops the record from it:
    %% `forget_renames_from/1`),
    %% so this is a backstop, not a path.
    ?LOG_WARNING("Rename record chain too long", #{
        class => Name, domain => [beamtalk, runtime]
    }),
    not_found;
follow_rename(Name, Held, Depth) ->
    case class_exists(Name) of
        true ->
            {ok, Name};
        false ->
            case rename_target(Name) of
                {ok, Next} when Next =/= Held -> follow_rename(Next, Held, Depth + 1);
                _ -> not_found
            end
    end.

-doc """
The old names of renamed classes that no class has now, each with the class it stands for
(`current_name/1`).
""".
-spec renamed_names() -> [{class_name(), class_name()}].
renamed_names() ->
    Old =
        try
            ets:select(beamtalk_class_renames, [{{'$1', '_', '_'}, [], ['$1']}])
        catch
            error:badarg -> []
        end,
    [
        {Name, Current}
     || Name <- Old, {ok, Current} <- [current_name(Name)], Current =/= Name
    ].

-spec rename_target(class_name()) -> {ok, class_name()} | not_found.
rename_target(Name) ->
    try ets:lookup(beamtalk_class_renames, Name) of
        [{_, Next, _Token}] -> {ok, Next};
        [] -> not_found
    catch
        error:badarg -> not_found
    end.

%%====================================================================
%% Backing-Module → Class Reverse Index
%%====================================================================

-doc """
Extract the native backing-module atom from a class's `__beamtalk_meta/0` map
(ADR 0056), or `none` if the class is not native-backed (no `backing_module`
key, or a non-atom / `undefined` / `none` value).

Single authority for this guard: the write side
(`beamtalk_class_publish:publish_class/5`, whose caller already holds
the class's `Meta` map) and the read side
(`beamtalk_repl_ops_browse_native:delegate_rows_for_class_name/2`, which re-derives
one class's backing module for its per-class isolation check) both call this
instead of each re-implementing the same three-way guard.
""".
-spec meta_backing_module(map()) -> atom() | none.
meta_backing_module(Meta) ->
    case maps:get(backing_module, Meta, none) of
        M when is_atom(M), M =/= none, M =/= undefined -> M;
        _ -> none
    end.

%%====================================================================
%% Return-Type Lookup (ADR 0045)
%%====================================================================

-doc """
Look up the return type for an instance method, walking the superclass chain.

Returns `{ok, TypeAtom}` if the method has a Simple return-type annotation anywhere
in the hierarchy, or `{error, not_found}` if none is found.

Absence means "dynamic" — the REPL should not rely on a specific type.
Chain walking follows the same superclass order as method dispatch.
""".
-spec get_method_return_type(atom(), atom()) -> {ok, atom() | tuple()} | {error, not_found}.
get_method_return_type(ClassName, Selector) ->
    walk_return_type(ClassName, Selector, fun beamtalk_class_metadata:lookup_method_return_type/2).

-doc """
Look up the return type for a class-side method, walking the superclass chain.

Same semantics as `get_method_return_type/2` but consults `class_method_return_types`.
""".
-spec get_class_method_return_type(atom(), atom()) -> {ok, atom() | tuple()} | {error, not_found}.
get_class_method_return_type(ClassName, Selector) ->
    walk_return_type(
        ClassName, Selector, fun beamtalk_class_metadata:lookup_class_method_return_type/2
    ).

%% Shared superclass-chain walk behind both lookups above. Each level is read from the class's
%% row; a class that is not there ends the walk.
-spec walk_return_type(
    atom(),
    atom(),
    fun((atom(), atom()) -> {ok, atom() | tuple()} | not_found)
) -> {ok, atom() | tuple()} | {error, not_found}.
walk_return_type(none, _Selector, _Lookup) ->
    {error, not_found};
walk_return_type(ClassName, Selector, Lookup) ->
    case class_exists(ClassName) of
        false ->
            {error, not_found};
        true ->
            case Lookup(ClassName, Selector) of
                {ok, _} = Found ->
                    Found;
                not_found ->
                    case beamtalk_class_metadata:lookup_superclass(ClassName) of
                        not_found -> {error, not_found};
                        {ok, Super} -> walk_return_type(Super, Selector, Lookup)
                    end
            end
    end.

%%====================================================================
%% Static Call Key Index (BT-4316)
%%====================================================================

-define(STATIC_CALL_KEYS, beamtalk_class_static_call_keys).

-doc """
Ensure the static call key index exists (idempotent): a `set` of `{Tag}`, one
row per class tag whose per-class static call key
(`beamtalk_class_shadow_flags:static_calls_key/1`, BT-4442) may be installed.
`beamtalk_class_shadow_flags` records and forgets rows only under that tag's
lock. The index exists only so
`beamtalk_class_shadow_flags:erase_all_static_call_keys/0` can enumerate the
tags without scanning every `persistent_term`. Public, heir-protected like
`beamtalk_class_metadata:new/0`'s tables.
""".
-spec ensure_static_call_keys_table() -> ok.
ensure_static_call_keys_table() ->
    beamtalk_ets_heir:ensure_shared_table(?STATIC_CALL_KEYS, [
        set, public, named_table, {write_concurrency, true}
    ]).

-doc """
Record that the class tagged `Tag` may have a per-class static call key.
Called by `beamtalk_class_shadow_flags` under the tag lock, before it puts
the key.
""".
-spec record_static_call_tag(atom()) -> ok.
record_static_call_tag(Tag) ->
    ensure_static_call_keys_table(),
    true = ets:insert(?STATIC_CALL_KEYS, {Tag}),
    ok.

-doc """
Forget `Tag`'s row (no-op when absent, or when the index does not exist yet).
Called under the tag lock by `beamtalk_class_shadow_flags` once it has erased
the class's per-class static call key.
""".
-spec forget_static_call_tag(atom()) -> ok.
forget_static_call_tag(Tag) ->
    try ets:delete(?STATIC_CALL_KEYS, Tag) of
        true -> ok
    catch
        error:badarg -> ok
    end.

-doc """
Every class tag recorded as possibly holding a per-class static call key;
`[]` when the index does not exist yet. Used by
`beamtalk_class_shadow_flags:erase_all_static_call_keys/0` when
`beamtalk_class_registrar` starts again.
""".
-spec static_call_key_tags() -> [atom()].
static_call_key_tags() ->
    try ets:select(?STATIC_CALL_KEYS, [{{'$1'}, [], ['$1']}]) of
        Tags -> Tags
    catch
        error:badarg -> []
    end.
