%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_instantiation).

%%% **DDD Context:** Object System Context

-moduledoc """
Instance creation logic for Beamtalk classes.

Handles the spawn and new protocols for creating class instances.
Contains the logic for compiled class instantiation, abstract
class validation, and constructibility checks.

Extracted from `beamtalk_object_class` for single-responsibility.
Called by `beamtalk_object_class` gen_server handle_call clauses.

## Responsibilities

- Actor spawn protocol (spawn/spawnWith:)
- Value type instantiation protocol (new/new:)
- Constructibility checking (is_constructible)
- Abstract class error construction
""".

-include("beamtalk.hrl").
-include("beamtalk_class_derived_cache.hrl").
-include_lib("kernel/include/logger.hrl").

%% BT-5986: the verdict read is on every compiled `new`; keep it a local fetch.
-compile(
    {inline, [
        plain_constructor/2,
        selector_of/1,
        constructor_selector/1,
        plain_new/2,
        run_plain_new/2,
        run_unchecked_new/2,
        declared_fields/2,
        declared_fast/2
    ]}
).

-export([
    handle_spawn/4,
    parent_new/1,
    parent_init/2,
    nearest_compiled_superclass/1,
    handle_named_spawn/4,
    named_spawn_result/3,
    declared_fields/2,
    handle_new/3,
    class_self_new/3,
    class_self_new_declared/3,
    new_declared/4,
    basic_new/2,
    plain_constructor/2,
    declared_fast/2,
    class_self_spawn/3,
    class_self_spawn/4,
    class_self_spawn_monitored/4,
    class_self_spawn_monitored_async/4,
    class_self_spawn_as/4,
    class_self_spawn_with/5,
    is_constructible/2,
    compute_is_constructible/1,
    abstract_class_error/2,
    resolve_is_abstract_or_raise/2,
    resolve_module_or_raise/2,
    resolve_spawn_module_or_raise/3,
    resolve_qualified_spawn_module_or_raise/4,
    check_init_args/5,
    check_spawn_args/5,
    %% ADR 0123 §3: shared with beamtalk_shape_migration's reconcile step —
    %% a Value class has no init/1, so its declared-field defaults are
    %% derived from new/0 instead (AGENTS.md: no duplicate implementations).
    ancestor_compiled_defaults/1,
    default_instance/1
]).

-type class_name() :: atom().
%% A spawn's compiled entry point and public selectors: `plain` is
%% `Module:spawn/0,1` (`spawn`/`spawnWith:`), `monitored` is
%% `Module:spawn_monitored/0,1` (`spawnMonitored`/`spawnMonitoredWith:`,
%% BT-4104), `monitored_async` is `Module:spawn_monitored_async/0,1`
%% (`spawnMonitoredAsync`/`spawnMonitoredAsyncWith:`, BT-4477).
-type spawn_variant() :: plain | monitored | monitored_async.

%%====================================================================
%% Spawn Protocol
%%====================================================================

-doc """
Handle the spawn protocol for actor creation.

Actor spawn via dynamic class dispatch: `beamtalk_class_dispatch_caller:spawn_actor/4`
calls it in the process that sent `spawn`/`spawnWith:` (ADR 0167 §3), on a module whose
code is loaded. Answers the actor, or the error to raise.

The actor is not linked to the sender, `native:` or not, so an actor started from a
short-lived process does not die with it. A `native:` class's facade that an older build
compiled links it (BT-7047); that link is dropped here. It stays linked in a supervised child's factory (`?BT_SUPERVISOR_SPAWN_CONTEXT_KEY`),
where the sender is the supervisor (`beamtalk_actor:safe_spawn/2` has the same rule).
""".
-spec handle_spawn(list(), class_name(), atom(), boolean()) ->
    {ok, #beamtalk_object{}} | {error, term()}.
handle_spawn(Args, ClassName, Module, IsAbstract) ->
    Start = fun() -> do_handle_spawn(plain, Args, ClassName, Module, IsAbstract) end,
    case
        IsAbstract orelse
            get(?BT_SUPERVISOR_SPAWN_CONTEXT_KEY) =:= true orelse
            beamtalk_actor_start:native_backing_module(Module) =:= none
    of
        true -> Start();
        false -> beamtalk_actor_start:start_unlinked(Start)
    end.

-spec spawn_function(spawn_variant()) -> spawn | spawn_monitored | spawn_monitored_async.
spawn_function(plain) -> spawn;
spawn_function(monitored) -> spawn_monitored;
spawn_function(monitored_async) -> spawn_monitored_async.

-spec spawn_selector(spawn_variant(), list()) -> atom().
spawn_selector(plain, []) -> spawn;
spawn_selector(plain, _) -> 'spawnWith:';
spawn_selector(monitored, []) -> spawnMonitored;
spawn_selector(monitored, _) -> 'spawnMonitoredWith:';
spawn_selector(monitored_async, []) -> spawnMonitoredAsync;
spawn_selector(monitored_async, _) -> 'spawnMonitoredAsyncWith:'.

%% BT-4443: every spawn that reaches a class's own `Module:spawn/0,1` /
%% `Module:spawn_monitored/0,1` from the runtime — the dynamic route
%% (`beamtalk_class_dispatch_caller:spawn_actor/4` → `handle_spawn/4`), a
%% class-method `self spawn…` and the `Actor>>spawnMonitored` shims — checks
%% the class's spawnable kind first (`beamtalk_supervisor:spawn_kind/1`, the
%% one hierarchy walk shared with the shadowed static route,
%% `resolve_spawn_module_or_raise/3`). A Value or Object class has no spawn
%% family, so it raises the same structured `does_not_understand` as that
%% route instead of an `undef` caught from `erlang:apply/3`. Checked before
%% the abstract flag: an abstract Value class does not understand `spawn`
%% either. `unknown` (an ancestor chain that cannot be followed) decides
%% nothing and keeps the pre-check behaviour, as on the shadowed route. On
%% the dynamic route `class_send/3` has already asked `spawn_kind/1` (through
%% `is_supervisor/1`); this second ask stops at the first deciding ancestor
%% (one or two ETS reads for an `Actor` subclass), and a wait for the class to
%% load may lie between the two.
%%
%% The unshadowed static route (`Point spawn` compiled to `Point:spawn/0`)
%% never reaches this function, and the type checker's class-side
%% does-not-understand is only a lint, not a build error, so it is not enough
%% on its own: codegen pins that direct call only for a class it cannot prove
%% is a non-actor, and resolves the module of a class it knows is a Value or
%% Object class at call time through `resolve_spawn_module_or_raise/3`
%% instead, which raises the same error
%% (`DispatchCodegen::spawn_module_resolved_at_runtime`).
-spec do_handle_spawn(spawn_variant(), list(), class_name(), atom(), boolean()) ->
    {ok, #beamtalk_object{} | {#beamtalk_object{}, reference()}} | {error, term()}.
do_handle_spawn(Variant, Args, ClassName, Module, IsAbstract) ->
    case beamtalk_supervisor:spawn_kind(ClassName) of
        none ->
            {error, not_spawnable_error(ClassName, spawn_selector(Variant, Args))};
        _ ->
            case beamtalk_class_metadata:is_module_less(ClassName) of
                true ->
                    {error, module_less_spawn_error(ClassName, spawn_selector(Variant, Args))};
                false ->
                    do_handle_spawn_checked(Variant, Args, ClassName, Module, IsAbstract)
            end
    end.

-spec do_handle_spawn_checked(spawn_variant(), list(), class_name(), atom(), boolean()) ->
    {ok, #beamtalk_object{} | {#beamtalk_object{}, reference()}} | {error, term()}.
do_handle_spawn_checked(Variant, Args, ClassName, _Module, true) ->
    {error, abstract_class_error(ClassName, spawn_selector(Variant, Args))};
do_handle_spawn_checked(Variant, Args, ClassName, Module, false) ->
    Function = spawn_function(Variant),
    try
        SpawnResult =
            case Args of
                [] ->
                    erlang:apply(Module, Function, []);
                [InitArgs] ->
                    erlang:apply(Module, Function, [InitArgs]);
                _ ->
                    WithSelector = spawn_selector(Variant, Args),
                    Error1 = beamtalk_error:new(type_error, ClassName, WithSelector),
                    Error2 = beamtalk_error:with_hint(
                        Error1,
                        iolist_to_binary([
                            atom_to_binary(WithSelector), <<" expects a Dictionary argument">>
                        ])
                    ),
                    beamtalk_error:raise(Error2)
            end,
        case SpawnResult of
            #beamtalk_object{} = Obj ->
                {ok, Obj};
            {#beamtalk_object{}, MonRef} = Monitored when is_reference(MonRef) ->
                {ok, Monitored};
            {ok, Pid} ->
                Obj = #beamtalk_object{
                    class = ClassName,
                    class_mod = Module,
                    pid = Pid
                },
                {ok, Obj};
            SpawnError ->
                SpawnError
        end
    catch
        error:CaughtError ->
            {error, CaughtError}
    end.

%%====================================================================
%% New Protocol
%%====================================================================

-doc """
Handle the new protocol for value type instantiation.

ADR 0013: Value types support new/new:. Actor classes should use
`handle_spawn/4` via class_send.

Compiled classes go through the compiled path (`Module:new/0,1`).

ADR 0082: A class built purely programmatically via `ClassBuilder`
has a *module name* (defaulting to the class name) but **no loaded BEAM module**
behind it — compilation is "persist + optimise", never a prerequisite for using
a class. When the module is not loaded, build a generic, module-free instance: a
tagged map `#{'$beamtalk_class' => ClassName, Field => Default, ...}`, identical
in shape to the compiled value-type representation, so behaviour is unchanged
across `flush`+reload (no visible change on flush). The same path serves both
the external `X new` (`beamtalk_class_constructor`) and the `self new`
(`class_self_new`) cases.
""".
-spec handle_new(list(), class_name(), atom()) -> {ok, term()} | {error, term()}.
handle_new(Args, ClassName, Module) ->
    case is_module_loaded_with_new(ClassName, Module) of
        true ->
            handle_new_compiled(Args, ClassName, Module);
        false ->
            handle_new_generic(Args, ClassName)
    end.

-doc """
Returns true when `Module` is a loaded BEAM module exporting `new/0`.

This discriminates the compiled instantiation path from the generic
module-free path. `code:ensure_loaded/1` triggers lazy load so
`function_exported/3` sees a freshly-loaded module; a module-less builder class
(module name with no `.beam` behind it) fails to load and falls through to the
generic path.
""".
-spec is_module_loaded_with_new(atom(), atom()) -> boolean().
is_module_loaded_with_new(Class, Module) when is_atom(Module) ->
    beamtalk_primitive:ensure_class_module_loaded(Class, Module) andalso
        erlang:function_exported(Module, new, 0);
is_module_loaded_with_new(_, _) ->
    false.

-doc """
Look up a class's `is_abstract` flag by name for the generic `new` path.

Unlike `resolve_is_abstract_or_raise/2`, this does not raise on a metadata
miss: `handle_new_generic/2` is reached from a dynamic `X new` too (via
`handle_new/4`), which answers `{error, ...}` / `{ok, ...}` tuples. A miss is
reported as `not_found` so the caller can fail toward *rejecting*
instantiation (via `class_metadata_missing_error/2`), not toward silently
permitting it — the same "never guess `false` on a miss" rule
`resolve_is_abstract_or_raise/2` and `lookup_is_abstract/1` document, just
expressed via a return value instead of a raise since this call site cannot
raise.
""".
-spec class_is_abstract(class_name()) -> {ok, boolean()} | not_found.
class_is_abstract(ClassName) ->
    beamtalk_class_metadata:lookup_is_abstract(ClassName).

-doc """
Build a generic, module-free instance for a class with no loaded module.

The instance is a tagged map carrying `$beamtalk_class` plus every declared
field set to its default value (inherited fields included), with any `new:`
initialiser map merged on top. This is the same shape a compiled value type's
`new/0`/`new/1` produces, so a builder-built class behaves identically before
and after it is flushed to a compiled module (ADR 0006 unified dispatch,
ADR 0082 memory-first model).

A module-less builder class with no abstract modifier is, by construction,
instantiable — there is no `new/0` to probe for the legacy non-constructible
pattern.

Abstract classes are screened twice: the external `X new` path is rejected by
`beamtalk_class_constructor` before reaching here, and the `self new` path
(`class_self_new`, which does not pre-screen) is caught here via a name-keyed
`beamtalk_class_metadata:lookup_is_abstract/1` lookup, which stays correct
when `class_self_new` runs somewhere other than the owning class's own gen_server
(e.g. `beamtalk_supervisor:start_child_via_class_method/4`, which runs the
class method in the supervisor process). Both produce the same
`instantiation_error`.
""".
-spec handle_new_generic(list(), class_name()) ->
    {ok, map()} | {error, term()}.
handle_new_generic(Args, ClassName) ->
    Selector =
        case Args of
            [] -> 'new';
            _ -> 'new:'
        end,
    case class_is_abstract(ClassName) of
        {ok, true} ->
            {error, abstract_class_error(ClassName, Selector)};
        not_found ->
            {error, class_metadata_missing_error(ClassName, Selector)};
        {ok, false} ->
            Defaults = generic_field_defaults(ClassName),
            try
                Result =
                    case Args of
                        [] ->
                            build_generic_instance(ClassName, Defaults, #{});
                        [InitMap] when is_map(InitMap) ->
                            build_generic_instance(ClassName, Defaults, InitMap);
                        _ ->
                            Error1 = beamtalk_error:new(type_error, ClassName, 'new:'),
                            Error2 = beamtalk_error:with_hint(
                                Error1, <<"new: expects a Dictionary argument">>
                            ),
                            beamtalk_error:raise(Error2)
                    end,
                {ok, Result}
            catch
                error:Error ->
                    {error, Error}
            end
    end.

-doc """
Construct the generic instance map: class tag + defaults + new: overrides.

An initialiser key outside the declared fields raises `#unknown_field` via
`check_init_args/5`, matching the compiled `new/1` (BT-4030). The
`$beamtalk_class` tag always wins so it cannot be overwritten by a
stray initialiser key.
""".
-spec build_generic_instance(class_name(), map(), map()) -> map().
build_generic_instance(ClassName, Defaults, InitMap) ->
    Checked = check_init_args(ClassName, 'new:', Defaults, InitMap, []),
    Merged = maps:merge(Defaults, Checked),
    Merged#{beamtalk_tagged_map:class_key() => ClassName}.

-doc """
Validate a `new:`/`spawnWith:` initialiser map against the declared fields.

The allowed set is the class's full declared field set — own, inherited,
and `late` (which never appears in a state map) — resolved at runtime from
the class metadata (see `declared_fields/2`), so no compile-time ancestor
knowledge is needed and a standalone-compiled subclass still accepts
inherited keys. Returns `InitArgs` unchanged when every key is declared
(or listed in `ExtraAllowed`, e.g. the init-ack protocol key actor
`init/1` passes). Otherwise raises a structured `#unknown_field` error
naming the first undeclared key (alphabetically, for determinism) and
carrying the full sorted declared set in `details` (`#{key => Key,
declared => Declared}`), mirroring the compile-time diagnostic for
literal dicts. Elixir `struct!/2` parity.

Single validation home for all three instantiation paths (no duplicate
implementations): generated value-type `new/1`, generated actor `init/1`
(through `check_spawn_args/5`; leaf call only — parent-helper calls carry the
leaf's keys and skip), and `build_generic_instance/3`.

Non-map `InitArgs` passes through untouched — each caller already handles
that shape itself (`spawn/1` and `handle_new_generic/2` raise `type_error`;
`new/1` lets `maps:merge/2` fail as before).

A `BaseState` that is not a map means the class's own `new` answers a value
with no fields to set (`Reference`), so `new:` raises `instantiation_error`.
""".
-spec check_init_args(class_name(), atom(), term(), term(), [atom()]) -> term().
check_init_args(Class, Selector, BaseState, InitArgs, ExtraAllowed) when
    is_map(BaseState), is_map(InitArgs)
->
    Declared = declared_fields(Class, BaseState),
    %% BT-5986: the all-declared case (every valid call) is one membership
    %% test per key, with no key list built or sorted; only a failure sorts the
    %% undeclared keys, so the error still names the first one alphabetically.
    Undeclared = maps:fold(
        fun(Key, _, Acc) ->
            case lists:member(Key, Declared) orelse lists:member(Key, ExtraAllowed) of
                true -> Acc;
                false -> [Key | Acc]
            end
        end,
        [],
        InitArgs
    ),
    case Undeclared of
        [] ->
            InitArgs;
        _ ->
            [Bad | _] = lists:sort(Undeclared),
            SortedDeclared = lists:usort(Declared),
            Error0 = beamtalk_error:new(unknown_field, Class, Selector),
            Error1 = beamtalk_error:with_message(
                Error0,
                %% `~tp` for the key: initialiser keys are user data and
                %% need not be atoms.
                beamtalk_error:format_text("Unknown field `~tp` for class `~ts`", [Bad, Class])
            ),
            Error2 = beamtalk_error:with_hint(
                Error1,
                iolist_to_binary([
                    "Declared fields: ",
                    lists:join(
                        ", ", [io_lib:format("~p", [F]) || F <- SortedDeclared]
                    )
                ])
            ),
            Error3 = beamtalk_error:with_details(
                Error2, #{key => Bad, declared => SortedDeclared}
            ),
            beamtalk_error:raise(Error3)
    end;
check_init_args(Class, 'new:', BaseState, _InitArgs, _ExtraAllowed) when not is_map(BaseState) ->
    beamtalk_error:raise(no_new_with_args_error(Class));
check_init_args(_Class, _Selector, _BaseState, InitArgs, _ExtraAllowed) ->
    InitArgs.

-spec no_new_with_args_error(class_name()) -> #beamtalk_error{}.
no_new_with_args_error(Class) ->
    Error0 = beamtalk_error:new(instantiation_error, Class, 'new:'),
    Error1 = beamtalk_error:with_message(
        Error0,
        beamtalk_error:format_text(
            "~ts new: cannot be used: ~ts new answers a value with no fields to set",
            [Class, Class]
        )
    ),
    beamtalk_error:with_hint(
        Error1, beamtalk_error:format_text("Use `~ts new` to make one", [Class])
    ).

-doc """
`check_init_args/5` for a generated actor's `init/1`: an undeclared key ends the
start with the `#unknown_field` error as its reason, marked by
`beamtalk_error:as_config_rejection/1`. The spawner raises that error as itself, since
the caller passed the key; an `#unknown_field` raised by the class's own code arrives
with a stacktrace and without the mark, and is a failed start (BT-6936).

An `exit`, because its reason is then the start's `{error, Reason}` unchanged, for
`gen_server` and for `beamtalk_actor_start:async_init_and_loop/2` alike.
""".
-spec check_spawn_args(class_name(), atom(), map(), term(), [atom()]) -> term().
check_spawn_args(Class, Selector, BaseState, InitArgs, ExtraAllowed) ->
    try
        check_init_args(Class, Selector, BaseState, InitArgs, ExtraAllowed)
    catch
        error:#{error := #beamtalk_error{kind = unknown_field} = Error} ->
            exit(beamtalk_error:as_config_rejection(Error))
    end.

-doc """
Full declared field set for `Class`: own, inherited, and `late` names.

Walks the superclass chain over ETS-only metadata reads
(`lookup_instance_variables/1`, `lookup_superclass/1`, plus each level's
own `__beamtalk_meta/0` `fields` when it has published none) — deliberately
no `gen_server:call`, which issued from an actor's `init/1` while the spawning class
server runs a class method that spawns would deadlock the two
against each other (the same reason `beamtalk_class_publish:publish_reflection/1` exists). A
level's published variables come from the same compiled meta `fields` list
its registration passed in, so preferring them rejects no valid name.

Every level of a class being instantiated is registered by the time this
runs: a module's `on_load` `register_class/0` re-raises failures instead
of swallowing them, so a loaded module implies a published row — and the
leaf validates after its parent chain has run, so every ancestor module is
loaded too. A missing level for a stateless root (`Actor`, `Object`,
`Value`, `ProtoObject` — verified field-free) simply terminates the walk,
covering suites that spawn fixtures without booting stdlib. Any other
missing level (or a chain cycling past `?MAX_HIERARCHY_DEPTH`) degrades
the whole walk to the base state's own keys: fail-open on the actor
inheritance path (whose merged state already carries the user keys, so
nothing is rejected) and default-complete on the base and value paths
(whose states hold exactly their own defaults).

The walk's answer is memoised per class in `beamtalk_class_derived_cache`
under `{declared_fields, Class}` (BT-4281): every `new:`/`spawnWith:` with
a map used to re-walk the chain. Only a completed walk (`{ok, Fields}`) is
cached; the `not_found` fallback depends on `BaseState`, so it is
recomputed every time. Every input of the walk is written by a path that
invalidates the cache — `module`/`superclass` by `publish/3`
(load, hot reload, redefinition), `instance_variables`
by `publish/3` and `publish_update/2` — so a reload is seen on the next call. A level's
compiled `__beamtalk_meta/0` is read only when it has published no
instance variables: during a reload's `-on_load` the old code is still
current, so that read would answer the old `fields` (see
`own_declared_fields/1`).
""".
-spec declared_fields(class_name(), map()) -> [term()].
declared_fields(Class, BaseState) ->
    Walked =
        ?DERIVED_CACHE_WARM(
            {declared_fields, Class},
            Hit,
            Hit,
            declared_fields_fetch(Class)
        ),
    case Walked of
        {ok, Fields} ->
            Fields;
        not_found ->
            maps:keys(BaseState) -- beamtalk_tagged_map:internal_fields()
    end.

-spec declared_fields_fetch(class_name()) -> {ok, [term()]} | not_found.
declared_fields_fetch(Class) ->
    beamtalk_class_derived_cache:fetch({declared_fields, Class}, fun() ->
        case declared_fields_walk(Class) of
            {ok, _} = Walked -> {cache, Walked};
            not_found -> {nocache, not_found}
        end
    end).

%% The superclass-chain walk behind `declared_fields/2`: ride the names
%% accumulated so far inside the walked node (`{Class, Acc}`, the walker's
%% documented accumulator pattern). A cycle answers `not_found`, so the caller
%% falls back to the state keys. Deliberately `walk_ancestors/3`, not
%% `walk_or_warn/4`: `declared_fields/2` does not cache `not_found`, so a
%% warning would repeat on every `new:`/`spawnWith:` of a cyclic class (the
%% walk was silent before this was a shared walker, too).
-spec declared_fields_walk(class_name()) -> {ok, [term()]} | not_found.
declared_fields_walk(Class) ->
    StepFun = fun({Level, Acc}, _Depth) ->
        case own_declared_fields(Level) of
            {ok, Names} ->
                Acc2 = Names ++ Acc,
                case beamtalk_class_metadata:lookup_superclass(Level) of
                    {ok, none} -> {found, {ok, Acc2}};
                    {ok, Super} -> {next, {Super, Acc2}};
                    not_found -> not_found
                end;
            not_found when
                Level =:= 'Actor';
                Level =:= 'Object';
                Level =:= 'Value';
                Level =:= 'ProtoObject'
            ->
                %% Stateless roots (verified: no `state:` in their stdlib
                %% sources) whose stdlib module simply hasn't loaded yet — e.g.
                %% eunit suites spawning fixtures without booting stdlib:
                %% contribute nothing and terminate. Their ancestors are roots
                %% or `none`, equally stateless, so ending here loses no names.
                %% (A missing NON-root level still aborts the whole walk to the
                %% state-keys fallback — skipping it would fail closed on that
                %% level's inherited keys.)
                {found, {ok, Acc}};
            not_found ->
                not_found
        end
    end,
    case beamtalk_hierarchy:walk_ancestors({Class, []}, StepFun, ?MAX_HIERARCHY_DEPTH) of
        {found, Walked} -> Walked;
        not_found -> not_found;
        {max_depth_exceeded, _} -> not_found
    end.

%% One level's own declared names. The published instance variables are the
%% source of truth whenever the level has published them: every compiled
%% registration passes its own `__beamtalk_meta/0` map in `ClassInfo`, and
%% the registrar publishes its `fields` (which always include
%% `late` slots), so they already equal the new module's meta. The compiled
%% meta is read only for a level with no published row yet.
%%
%% Never union the two (BT-4281 review): during a hot reload's `-on_load`
%% the OLD code is still current, so `read_meta/1` answers the old `fields`.
%% A walk racing that window would union a removed field back in and memoise
%% it under the post-invalidation generation, accepting the removed key
%% until some unrelated class write.
-spec own_declared_fields(class_name()) -> {ok, [term()]} | not_found.
own_declared_fields(Class) ->
    case beamtalk_class_metadata:lookup_instance_variables(Class) of
        {ok, IVars} ->
            {ok, IVars};
        not_found ->
            case compiled_meta_fields(Class) of
                [] -> not_found;
                MetaFields -> {ok, MetaFields}
            end
    end.

-spec compiled_meta_fields(class_name()) -> [term()].
compiled_meta_fields(Class) ->
    case beamtalk_class_metadata:lookup_module(Class) of
        {ok, Module} ->
            case beamtalk_class_metadata:read_meta(Module) of
                {ok, Meta} ->
                    case maps:get(fields, Meta, []) of
                        L when is_list(L) -> L;
                        _ -> []
                    end;
                not_available ->
                    []
            end;
        not_found ->
            []
    end.

-doc """
Collect field defaults for a module-less class, including inherited fields.

The current class's own defaults are read from the class's metadata row, which
holds them (ADR 0158), whether this runs inside the
class's own gen_server (the external `X new` handler) or in the caller (a
`self new` in a class method, ADR 0153 §5, BT-5161): no process hop, and never
a silently empty answer from a busy class. Inherited fields
are gathered by walking the superclass chain via the registry: a compiled
ancestor with `new/0` contributes its instance map's user fields; a module-less
ancestor contributes its own cached field defaults. Own fields shadow inherited
ones, mirroring the compiled value-type `maps:merge(ParentState, Own)` order.
""".
-spec generic_field_defaults(class_name()) -> map().
generic_field_defaults(ClassName) ->
    Own = beamtalk_class_metadata:lookup_field_defaults(ClassName),
    Inherited = inherited_field_defaults(ClassName),
    maps:merge(Inherited, Own).

-doc """
What the compiled `new/0` of `ClassName` starts from when its superclass is not in the module it
was compiled against (`beamtalk_superclass_module`, BT-7099): the inherited fields with their
defaults. A superclass that has a module is asked for its `new/0`, as the compiled code does.
""".
-spec parent_new(class_name()) -> map().
parent_new(ClassName) ->
    {Super, Module} = superclass_with_module(ClassName),
    case is_module_loaded_with_new(Super, Module) of
        true ->
            Module:new();
        false ->
            %% The caller matches a tagged map, and puts its own tag.
            (inherited_field_defaults(ClassName))#{?BT_CLASS_TAG_KEY => Super}
    end.

-doc """
What the compiled `init/1` of the actor class `ClassName` starts from, under the same condition:
the state of the nearest superclass that has an `init/1`, with the fields of the `ClassBuilder`
classes below that one. `InitArgs` holds `?BT_SKIP_INITIALIZE_KEY`, so no `initialize` runs.
""".
-spec parent_init(class_name(), map()) -> {ok, map()} | {error, term()}.
parent_init(ClassName, InitArgs) ->
    case superclass_with_module(ClassName) of
        {none, _} ->
            {ok, #{}};
        {'Actor', _} ->
            {ok, #{}};
        {Super, Module} ->
            HasInit =
                beamtalk_primitive:ensure_class_module_loaded(Super, Module) andalso
                    erlang:function_exported(Module, init, 1),
            case HasInit of
                true ->
                    Module:init(InitArgs);
                false ->
                    maybe
                        {ok, State} ?= parent_init(Super, InitArgs),
                        {ok, maps:merge(State, ancestor_builder_defaults(Super))}
                    end
            end
    end.

-doc """
The module of the nearest class above `ClassName` that has one, loaded, and the classes made with
`ClassBuilder` below it. `none` when a class on the way is gone or its module can't be loaded.
""".
-spec nearest_compiled_superclass(class_name()) -> {ok, module(), [class_name()]} | none.
nearest_compiled_superclass(ClassName) ->
    nearest_compiled_superclass(ClassName, []).

-spec nearest_compiled_superclass(class_name(), [class_name()]) ->
    {ok, module(), [class_name()]} | none.
nearest_compiled_superclass(ClassName, ModuleLess) ->
    maybe
        {ok, Super} ?= beamtalk_class_metadata:lookup_superclass(ClassName),
        {ok, Module} ?= beamtalk_class_metadata:lookup_module(Super),
        case beamtalk_primitive:ensure_class_module_loaded(Super, Module) of
            true -> {ok, Module, ModuleLess};
            false when Module =:= Super -> nearest_compiled_superclass(Super, [Super | ModuleLess]);
            false -> none
        end
    else
        _ -> none
    end.

-spec superclass_with_module(class_name()) -> {class_name() | none, module()}.
superclass_with_module(ClassName) ->
    Super =
        case beamtalk_class_metadata:lookup_superclass(ClassName) of
            {ok, S} -> S;
            not_found -> none
        end,
    case beamtalk_class_metadata:lookup_module(Super) of
        {ok, Module} -> {Super, Module};
        not_found -> {Super, Super}
    end.

-doc "Gather inherited field defaults by walking the superclass chain.".
-spec inherited_field_defaults(class_name()) -> map().
inherited_field_defaults(ClassName) ->
    SuperName =
        case beamtalk_class_metadata:lookup_superclass(ClassName) of
            {ok, S} -> S;
            _ -> none
        end,
    collect_ancestor_defaults(SuperName).

%% Fold each ancestor's default field values into one map, nearest ancestor
%% first, by riding the accumulator inside the walked node (`{Name, Acc}`).
%% A cycle answers the defaults gathered so far (and warns, via
%% `walk_or_warn/4`).
-spec collect_ancestor_defaults(class_name() | none) -> map().
collect_ancestor_defaults(none) ->
    #{};
collect_ancestor_defaults(Start) ->
    StepFun = fun({Name, Acc}, _Depth) ->
        collect_ancestor_level(Name, beamtalk_class_metadata:lookup_superclass(Name), Acc)
    end,
    Ctx = #{node_name => fun({Name, _Acc}) -> Name end},
    case beamtalk_hierarchy:walk_or_warn({Start, #{}}, StepFun, collect_ancestor_defaults, Ctx) of
        {found, Defaults} -> Defaults;
        {cycle, {_CycleName, Partial}} -> Partial;
        not_found -> #{}
    end.

-spec collect_ancestor_level(
    class_name(), {ok, beamtalk_class_metadata:superclass()} | not_found, map()
) ->
    {found, map()} | {next, {class_name(), map()}}.
collect_ancestor_level(Name, Super, Acc) ->
    Module =
        case beamtalk_class_metadata:lookup_module(Name) of
            {ok, M} -> M;
            _ -> Name
        end,
    AncestorDefaults =
        case is_module_loaded_with_new(Name, Module) of
            true ->
                ancestor_compiled_defaults(Module);
            false ->
                ancestor_builder_defaults(Name)
        end,
    %% Closer ancestors shadow farther ones: keep what we already have (Acc),
    %% only filling in fields the ancestor introduces.
    NextAcc = maps:merge(AncestorDefaults, Acc),
    case Super of
        {ok, none} -> {found, NextAcc};
        {ok, Next} -> {next, {Next, NextAcc}};
        not_found -> {found, NextAcc}
    end.

-doc """
What the generated `new/0` of `Module` answers, with no look-up of `new`: for code that has the
module of a class whose constructor is known to be the generated one, as `Value` seals `new`.
Runtime code calls and probes a module's `new` in this module only
(`scripts/ci/lint-banned-patterns.sh`, ADR 0170).
""".
-spec default_instance(module()) -> term().
default_instance(Module) ->
    Module:new().

-doc "Read a compiled ancestor's default field values from its `new/0` map.".
-spec ancestor_compiled_defaults(atom()) -> map().
ancestor_compiled_defaults(Module) ->
    try erlang:apply(Module, new, []) of
        Instance when is_map(Instance) ->
            maps:without(beamtalk_tagged_map:internal_fields(), Instance);
        _ ->
            #{}
    catch
        Kind:Reason:ST ->
            ?LOG_DEBUG(
                "ancestor ~p:new/0 failed while collecting field defaults: ~p:~p",
                [Module, Kind, Reason],
                #{stacktrace => ST, domain => [beamtalk, runtime]}
            ),
            #{}
    end.

-doc """
A module-less ancestor's field defaults, read from its metadata row (BT-5161),
which holds them. No
`gen_server:call` into the ancestor: a `self new` now runs in the caller (ADR
0153 §5), so a busy ancestor, or a caller that is the ancestor's own process,
must neither stall it nor silently lose the defaults. An ancestor with no row
(gone) contributes none.
""".
-spec ancestor_builder_defaults(class_name()) -> map().
ancestor_builder_defaults(Name) ->
    beamtalk_class_metadata:lookup_field_defaults(Name).

handle_new_compiled(Args, ClassName, Module) ->
    try
        Result =
            case Args of
                [] ->
                    erlang:apply(Module, new, []);
                [InitMap] when is_map(InitMap) ->
                    case erlang:function_exported(Module, new, 1) of
                        true ->
                            erlang:apply(Module, new, [InitMap]);
                        false ->
                            erlang:apply(Module, new, [])
                    end;
                _ ->
                    %% `new:` with a non-map argument. Whether the class can be
                    %% built at all picks the error, so it is asked here, on this
                    %% rare path, and not on every `new`.
                    case is_constructible(ClassName, Module) of
                        false ->
                            erlang:apply(Module, new, []);
                        true ->
                            refuse_non_map_init(ClassName, Module)
                    end
            end,
        {ok, Result}
    catch
        error:Error ->
            {error, Error}
    end.

%% `new:` with a non-map argument, on a class that `new` can build: either the
%% argument is wrong, or no argument would do (`check_init_args/5`).
-spec refuse_non_map_init(class_name(), module()) -> no_return().
refuse_non_map_init(ClassName, Module) ->
    case erlang:apply(Module, new, []) of
        Default when is_map(Default) ->
            Error1 = beamtalk_error:new(type_error, ClassName, 'new:'),
            Error2 = beamtalk_error:with_hint(
                Error1, <<"new: expects a Dictionary argument">>
            ),
            beamtalk_error:raise(Error2);
        _ ->
            beamtalk_error:raise(no_new_with_args_error(ClassName))
    end.

%%====================================================================
%% Class Method Self-Send
%%====================================================================

-doc """
Create a new instance from within a class method (bypasses gen_server).

When a class method calls `self new` or `self new:`, the codegen
routes here instead of through `module:new()` → `gen_server:call()` which
would deadlock since the class method is already executing inside handle_call.
""".
-spec class_self_new(class_name(), atom(), list()) -> term().
class_self_new(ClassName, Module, Args) ->
    %% BT-5986: one derived verdict read decides whether the class-level checks
    %% below can be skipped; anything but `{plain, Module}` for the module the
    %% call site resolved takes the unchanged slow path.
    case plain_constructor(ClassName, selector_of(Args)) of
        {plain, Module} ->
            case plain_new(Module, Args) of
                {ok, Instance} -> Instance;
                slow -> class_self_new_slow(ClassName, Module, Args)
            end;
        _ ->
            class_self_new_slow(ClassName, Module, Args)
    end.

-doc """
BT-6058: `self new: #{#a => ..., #b => ...}` where the compiler saw a map
literal whose every key is an atom literal (`Keys`, the literal's keys).

The compiler proves the keys are *static*; whether they are *declared* depends
on the receiving class (`self` may be a subclass) and on its current
definition (hot reload, redefinition), so the declared-field proof is
`declared_fast/2`: one generation-keyed verdict per `{Class, Keys}`, read like
the plain-constructor verdict (a warm hit is BIFs only). A `{fast, Module}`
verdict skips `class_self_new/3`'s module resolution and
`check_init_args/5`: it calls the generated `Module:__new_unchecked/1`.

Anything else — a class that changed, an undeclared key, a slow class, a
module that does not (any longer) export `__new_unchecked/1` — runs exactly the
call the compiler emitted before this change
(`class_self_new(Class, resolve_module_or_raise(Class, 'new:'), [Map])`), so
an undeclared key raises the same structured `unknown_field` error naming the
same first key.
""".
-spec class_self_new_declared(class_name(), [atom()], map()) -> term().
class_self_new_declared(ClassName, Keys, InitMap) when is_map(InitMap) ->
    case declared_fast(ClassName, Keys) of
        {fast, Module} ->
            case erlang:function_exported(Module, '__new_unchecked', 1) of
                true -> run_unchecked_new(Module, InitMap);
                false -> class_self_new_checked(ClassName, InitMap)
            end;
        slow ->
            class_self_new_checked(ClassName, InitMap)
    end.

%% The fast `self new:`: `Module:__new_unchecked/1` with the error wrapping
%% `run_plain_new/2` gives `Module:new/0,1` (a direct call, no argument list).
-spec run_unchecked_new(module(), map()) -> term().
run_unchecked_new(Module, InitMap) ->
    try
        Module:'__new_unchecked'(InitMap)
    catch
        error:Error ->
            error(beamtalk_exception_handler:ensure_wrapped(Error))
    end.

-spec class_self_new_checked(class_name(), map()) -> term().
class_self_new_checked(ClassName, InitMap) ->
    class_self_new(ClassName, resolve_module_or_raise(ClassName, 'new:'), [InitMap]).

-doc """
BT-6058: the keyword constructor of a sub-subclass with its own class-side
`new` (`class x: a y: b`, auto-generated) builds `#{x => A, y => B}` for its
own class and calls its own module's `new/1`. (BT-6691: any other sub-subclass
builds its instance from the parent's `new/0` and never comes here.) `Module`
is that module and `Keys` the literal's keys: when
`declared_fast/2` says every key is declared for `ClassName` and the verdict's
module is `Module`, call `Module:__new_unchecked/1`; otherwise `Module:new/1`,
the call the generated code made before.
""".
-spec new_declared(class_name(), module(), [atom()], map()) -> term().
new_declared(ClassName, Module, Keys, InitMap) when is_map(InitMap) ->
    case declared_fast(ClassName, Keys) of
        {fast, Module} ->
            case erlang:function_exported(Module, '__new_unchecked', 1) of
                true -> Module:'__new_unchecked'(InitMap);
                false -> Module:new(InitMap)
            end;
        _ ->
            Module:new(InitMap)
    end.

-doc """
BT-6058: `{fast, Module}` when, as of the current derived-cache generation,
`ClassName` has a plain-constructor verdict for `new:` (`plain_constructor/2`) and every
atom in `Keys` is one of its declared fields (`declared_fields/2`'s walk); else
`slow`.

Cached per `{ClassName, Keys}`, so a hit is two `persistent_term:get`. Every input is written by a path that already invalidates the
cache (see `plain_constructor/2` and the `declared_fields/2` walk), so a hot
reload or redefinition that removes a key's field makes the next call `slow`,
and one that adds it makes it `fast`. A class whose declared fields cannot be
walked (`not_found`) or that has no plain verdict is never cached. Whether
`Module` is loaded and exports `__new_unchecked/1` is not cached: callers probe
it on every call.
""".
-spec declared_fast(class_name(), [atom()]) -> {fast, module()} | slow.
declared_fast(ClassName, Keys) ->
    ?DERIVED_CACHE_WARM(
        {declared_fast, ClassName, Keys},
        Verdict,
        Verdict,
        compute_declared_fast(ClassName, Keys)
    ).

-spec compute_declared_fast(class_name(), [atom()]) -> {fast, module()} | slow.
compute_declared_fast(ClassName, Keys) ->
    beamtalk_class_derived_cache:fetch({declared_fast, ClassName, Keys}, fun() ->
        case plain_constructor(ClassName, 'new:') of
            {plain, Module} ->
                case declared_fields_fetch(ClassName) of
                    {ok, Declared} ->
                        case lists:all(fun(Key) -> lists:member(Key, Declared) end, Keys) of
                            true -> {cache, {fast, Module}};
                            false -> {cache, slow}
                        end;
                    not_found ->
                        {nocache, slow}
                end;
            slow ->
                {nocache, slow}
        end
    end).

-doc """
BT-5986: the "plain constructor" verdict of a class and `new` or `new:`, `{plain, Module}` or
`slow`.

`{plain, Module}` says that, as of the current `beamtalk_class_derived_cache` generation,
`Module` is the class's own module and the selector reaches no user's method except the class's
own compiled `class new` (`beamtalk_class_dispatch:constructor_answer/2`, ADR 0170 §1). A
compiled `self new`/`self new:` on such a class needs none of the per-object work of
`class_self_new_slow/3`: it calls `Module:new/0,1`, which still validates the init map
(`check_init_args/5`). The `slow` verdict is cached too; a class with no metadata row is not
(`nocache`), so a later registration is seen at once.

Every input is a `beamtalk_class_metadata` write, which invalidates the derived cache, so a hot
reload, redefinition, removal or newly installed constructor flips the verdict on the next call.
Facts the generation does not track (whether `Module` is loaded and exports `new/0,1`) are
checked by `plain_new/2` on every call.
""".
-spec plain_constructor(class_name(), new | 'new:') -> {plain, module()} | slow.
plain_constructor(ClassName, Selector) ->
    %% The warm-tier hit is read here, by BIFs only (`beamtalk_class_derived_cache.hrl`);
    %% a miss is the ordinary `fetch/2`.
    ?DERIVED_CACHE_WARM(
        {plain_constructor, ClassName, Selector},
        Verdict,
        Verdict,
        compute_plain_constructor(ClassName, Selector)
    ).

-spec compute_plain_constructor(class_name(), new | 'new:') -> {plain, module()} | slow.
compute_plain_constructor(ClassName, Selector) ->
    beamtalk_class_derived_cache:fetch({plain_constructor, ClassName, Selector}, fun() ->
        case beamtalk_class_metadata:lookup_module(ClassName) of
            {ok, Module} when is_atom(Module) ->
                {cache,
                    case beamtalk_class_dispatch:constructor_answer(ClassName, Selector) of
                        user -> slow;
                        _ -> {plain, Module}
                    end};
            _ ->
                {nocache, slow}
        end
    end).

-spec selector_of(list()) -> new | 'new:'.
selector_of([]) -> new;
selector_of([_]) -> 'new:'.

%% The constructor whose verdict names the module of a send that instantiates the class. The
%% spawn family has none of its own.
-spec constructor_selector(atom()) -> new | 'new:'.
constructor_selector('new:') -> 'new:';
constructor_selector(_Selector) -> new.

%% The fast `new`: the same calls `handle_new_compiled/4` makes for `[]` and
%% `[Map]`, with the same exported-function probes and error wrapping.
%% `slow` for a module that is not loaded with `new/0` (so the slow path
%% loads it, or builds the generic instance) and for any other argument shape
%% (so its structured `type_error` is raised there).
-spec plain_new(module(), list()) -> {ok, term()} | slow.
plain_new(Module, Args) ->
    case erlang:function_exported(Module, new, 0) of
        false ->
            slow;
        true ->
            case Args of
                [] ->
                    {ok, run_plain_new(Module, [])};
                [InitMap] when is_map(InitMap) ->
                    case erlang:function_exported(Module, new, 1) of
                        true -> {ok, run_plain_new(Module, [InitMap])};
                        false -> {ok, run_plain_new(Module, [])}
                    end;
                _ ->
                    slow
            end
    end.

-spec run_plain_new(module(), list()) -> term().
run_plain_new(Module, Args) ->
    try
        erlang:apply(Module, new, Args)
    catch
        error:Error ->
            error(beamtalk_exception_handler:ensure_wrapped(Error))
    end.

-spec class_self_new_slow(class_name(), atom(), list()) -> term().
class_self_new_slow(ClassName, Module, Args) ->
    Selector = selector_of(Args),
    case beamtalk_class_dispatch:constructor_answer(ClassName, Selector) of
        user ->
            %% BT-4738: the method that `Sub new` runs, here in this process.
            ClassSelf = beamtalk_class_object:new(ClassName),
            beamtalk_class_dispatch:class_self_send(ClassSelf, Selector, Args);
        _ ->
            new_or_raise(Args, ClassName, Module)
    end.

-spec new_or_raise(list(), class_name(), atom()) -> term().
new_or_raise(Args, ClassName, Module) ->
    case handle_new(Args, ClassName, Module) of
        {ok, Result} -> Result;
        {error, Error} -> error(beamtalk_exception_handler:ensure_wrapped(Error))
    end.

-doc """
What `Value`'s own `new` (`Args` is `[]`) and `new:` do: build the instance of the class with
its generated constructor (ADR 0170 §1). No look-up is made: this is where the look-up of the
receiving class, or a `super new`, has ended.

`Value` seals both, so a class that has one of its own (as it publishes) was compiled before the
seal. Its generated constructor calls that method, whose `super new` ends here again, and it has
no `new/1` when it has a `new:`: it is refused instead.
""".
-spec basic_new(class_name(), list()) -> term().
basic_new(ClassName, Args) ->
    Selector = selector_of(Args),
    Module = resolve_module_or_raise(ClassName, Selector),
    Overridden =
        case Selector of
            new -> beamtalk_class_metadata:lookup_defines_user_class_new0(ClassName);
            'new:' -> beamtalk_class_metadata:lookup_defines_user_class_new1(ClassName)
        end,
    case Overridden =/= true andalso plain_new(Module, Args) of
        false -> beamtalk_error:raise(sealed_constructor_error(ClassName, Selector));
        {ok, Instance} -> Instance;
        slow -> new_or_raise(Args, ClassName, Module)
    end.

-spec sealed_constructor_error(class_name(), new | 'new:') -> #beamtalk_error{}.
sealed_constructor_error(Class, Selector) ->
    Error = beamtalk_error:with_message(
        beamtalk_error:new(instantiation_error, Class, Selector),
        beamtalk_error:format_text(
            "~ts cannot be instantiated: it was compiled with a class method `~ts` of its own, "
            "which `Value` seals",
            [Class, Selector]
        )
    ),
    beamtalk_error:with_hint(
        Error,
        beamtalk_error:format_text(
            "Compile ~ts again, and give its constructor another name", [Class]
        )
    ).

-doc """
Spawn an actor from within a class method (bypasses gen_server).

When a class method calls `self spawn` or `self spawnWith:`, the
codegen routes here instead of through `module:spawn()` → `gen_server:call()`
which would deadlock.
""".
-spec class_self_spawn(class_name(), atom(), list()) -> term().
class_self_spawn(ClassName, Module, Args) ->
    class_self_spawn(ClassName, Module, false, Args).

-doc """
Spawn with explicit abstract class flag (used by runtime self-instantiation).

The IsAbstract parameter may come from codegen-generated class methods. Normalize to boolean defensively — undefined or
any non-true value is treated as false (non-abstract).
""".
-spec class_self_spawn(class_name(), atom(), boolean() | term(), list()) -> term().
class_self_spawn(ClassName, Module, IsAbstract0, Args) ->
    class_self_spawn_variant(plain, ClassName, Module, IsAbstract0, Args).

-doc """
BT-4104: `self spawnMonitored` / `self spawnMonitoredWith:` from a class
method, and the `Actor>>spawnMonitored`/`spawnMonitoredWith:` FFI shims.

Calls the compiled `Module:spawn_monitored/0,1` and answers its
`{Actor, MonitorRef}` pair; raises `instantiation_error` on failure, like
`class_self_spawn/4`. The monitor belongs to the process running this.
""".
-spec class_self_spawn_monitored(class_name(), atom(), boolean() | term(), list()) ->
    {#beamtalk_object{}, reference()}.
class_self_spawn_monitored(ClassName, Module, IsAbstract0, Args) ->
    class_self_spawn_variant(monitored, ClassName, Module, IsAbstract0, Args).

-doc """
BT-4477: `self spawnMonitoredAsync` / `self spawnMonitoredAsyncWith:` from a
class method, and the `Actor>>spawnMonitoredAsync`/`spawnMonitoredAsyncWith:`
FFI shims.

Calls the compiled `Module:spawn_monitored_async/0,1` and answers its
`{Actor, MonitorRef}` pair without waiting for the actor's `init/1` or
`initialize`; an `initialize` failure arrives as the monitor's `'DOWN'`, not
as a raise here. Other failures raise `instantiation_error`, like
`class_self_spawn_monitored/4`.
""".
-spec class_self_spawn_monitored_async(class_name(), atom(), boolean() | term(), list()) ->
    {#beamtalk_object{}, reference()}.
class_self_spawn_monitored_async(ClassName, Module, IsAbstract0, Args) ->
    class_self_spawn_variant(monitored_async, ClassName, Module, IsAbstract0, Args).

-spec class_self_spawn_variant(spawn_variant(), class_name(), atom(), boolean() | term(), list()) ->
    term().
class_self_spawn_variant(Variant, ClassName, Module, IsAbstract0, Args) ->
    IsAbstract = IsAbstract0 =:= true,
    case do_handle_spawn(Variant, Args, ClassName, Module, IsAbstract) of
        {ok, Result} ->
            Result;
        {error, Error} ->
            Wrapped = beamtalk_exception_handler:ensure_wrapped(Error),
            error(Wrapped)
    end.

-doc """
Spawn a named actor from within a class method (bypasses gen_server).

When a class method calls `self spawnAs: name`, the codegen routes
here so that ClassName/Module come from the class row rather than a
gen_server:call on the current class — which would deadlock.

Returns a Beamtalk `Result` directly (matching `Actor>>spawnAs:` which has
return type `Result(Self, Error)`) so `unwrap` / `onError:` chaining works
the same as for external `ClassName spawnAs:` calls.
""".
-spec class_self_spawn_as(class_name(), atom(), boolean() | term(), term()) ->
    beamtalk_result:t().
class_self_spawn_as(ClassName, Module, IsAbstract0, Name) ->
    do_class_self_named_spawn(ClassName, Module, IsAbstract0, #{}, Name, 'spawnAs:').

-doc """
Spawn a named actor with init args from within a class method.

`self spawnWith: InitArgs as: Name` equivalent. See
`class_self_spawn_as/4` for the deadlock-avoidance rationale.
""".
-spec class_self_spawn_with(class_name(), atom(), boolean() | term(), term(), term()) ->
    beamtalk_result:t().
class_self_spawn_with(ClassName, Module, IsAbstract0, InitArgs, Name) ->
    do_class_self_named_spawn(ClassName, Module, IsAbstract0, InitArgs, Name, 'spawnWith:as:').

-doc """
Start a named actor for a dynamic `spawnAs:` / `spawnWith:as:`, as `handle_spawn/4` does for
the unnamed ones (ADR 0167 §3). `{error, Reason}` is the start's own reason:
`named_spawn_result/3` makes the error of it.
""".
-spec handle_named_spawn(list(), class_name(), atom(), boolean()) ->
    {ok, #beamtalk_object{}} | {error, term()}.
handle_named_spawn([Name], ClassName, Module, IsAbstract) ->
    start_named(ClassName, Module, IsAbstract, #{}, Name, 'spawnAs:');
handle_named_spawn([InitArgs, Name], ClassName, Module, IsAbstract) ->
    start_named(ClassName, Module, IsAbstract, InitArgs, Name, 'spawnWith:as:').

-spec do_class_self_named_spawn(
    class_name(), atom(), boolean() | term(), term(), term(), atom()
) -> beamtalk_result:t().
do_class_self_named_spawn(ClassName, Module, IsAbstract0, InitArgs, Name, Selector) ->
    IsAbstract = IsAbstract0 =:= true,
    %% BT-4492: same spawnable-kind check as `do_handle_spawn/5` (BT-4443),
    %% before the abstract flag; `unknown` decides nothing. Returned as a
    %% `Result` error, like the abstract branch. The class-reference forms
    %% `X spawnAs:` / `X spawnWith:as:` need no check here: they are Actor
    %% class-side methods, so a Value or Object class gets the ordinary
    %% `does_not_understand` from class-side dispatch.
    case beamtalk_supervisor:spawn_kind(ClassName) of
        none ->
            beamtalk_result:from_tagged_tuple(
                {error, not_spawnable_error(ClassName, Selector)}
            );
        _ ->
            do_class_self_named_spawn_checked(
                ClassName, Module, IsAbstract, InitArgs, Name, Selector
            )
    end.

-spec do_class_self_named_spawn_checked(
    class_name(), atom(), boolean(), term(), term(), atom()
) -> beamtalk_result:t().
do_class_self_named_spawn_checked(ClassName, Module, IsAbstract, InitArgs, Name, Selector) ->
    named_spawn_result(
        ClassName, Selector, start_named(ClassName, Module, IsAbstract, InitArgs, Name, Selector)
    ).

-doc "The `Result` of a named spawn, from what `handle_named_spawn/4` answered.".
-spec named_spawn_result(class_name(), atom(), {ok, #beamtalk_object{}} | {error, term()}) ->
    beamtalk_result:t().
named_spawn_result(_ClassName, _Selector, {ok, _} = Started) ->
    beamtalk_result:from_tagged_tuple(Started);
named_spawn_result(ClassName, Selector, {error, #beamtalk_error{} = Err}) ->
    beamtalk_result:from_tagged_tuple(
        {error, Err#beamtalk_error{class = ClassName, selector = Selector}}
    );
named_spawn_result(ClassName, Selector, {error, Reason}) ->
    beamtalk_result:from_tagged_tuple(
        {error, beamtalk_actor_ffi:generic_spawn_error(ClassName, Selector, Reason)}
    ).

-spec start_named(class_name(), atom(), boolean(), term(), term(), atom()) ->
    {ok, #beamtalk_object{}} | {error, term()}.
start_named(ClassName, Module, IsAbstract, InitArgs, Name, Selector) ->
    case IsAbstract of
        true ->
            {error, abstract_class_error(ClassName, Selector)};
        false ->
            %% beamtalk_actor_registry:'spawnAs'/3 (safe_spawn_named) always
            %% links — it doubles as the real OTP supervisor child MFA for
            %% named children (ADR 0079), where that link is the
            %% restart mechanism. For *this* call site, the caller is
            %% normally a class method body executing `self spawnAs:`/
            %% `self spawnWith:as:` in its caller — not a supervisor, so the
            %% link must not survive: a later kill of the actor must not take
            %% the caller down with it.
            %% BT-3992: the link is severed inside the start, before this
            %% process stops trapping exits — `spawnAs` returns once
            %% `initialize` has returned, so continuations it requested run
            %% concurrently with us, and one that stops the actor right after
            %% the start must not take this process down.
            %%
            %% The exception is a
            %% `SupervisionSpec withClassMethod:` child whose
            %% factory calls `self spawnAs:`/`self spawnWith:as:` — that body
            %% runs directly inside the real OTP supervisor process via
            %% `beamtalk_supervisor:start_child_via_class_method/4` (no
            %% process boundary in between), so unlinking here would break
            %% the supervisor's restart mechanism exactly like it would for
            %% plain `self spawn`/`self spawnWith:` (see
            %% `beamtalk_actor:safe_spawn/2`'s doc). That function marks the
            %% context via `?BT_SUPERVISOR_SPAWN_CONTEXT_KEY`;
            %% `spawn_named_for_caller/4` stays linked only when it is set.
            case beamtalk_actor_registry:spawn_named_for_caller(local, Name, Module, InitArgs) of
                {ok, Pid} ->
                    {ok, #beamtalk_object{class = ClassName, class_mod = Module, pid = Pid}};
                {error, _} = Error ->
                    Error
            end
    end.

%%====================================================================
%% Constructibility
%%====================================================================

%% The explicit builder value in the class row (`ClassBuilder isConstructible:`),
%% else what the module says.
-spec is_constructible(class_name(), atom()) -> boolean().
is_constructible(ClassName, Module) ->
    case beamtalk_class_metadata:lookup_is_constructible(ClassName) of
        {ok, Explicit} -> Explicit;
        unknown -> compute_is_constructible(Module)
    end.

-doc """
Compute whether a class is constructible via new/new:.

Asked only when `new:` gets a non-map argument, to pick between two errors
(`handle_new_compiled/3`); nothing caches the answer.

Returns false for:
- Actors (have spawn/0 — must use spawn/spawnWith:)
- Classes without new/0
- Classes whose new/0 raises an error (e.g., primitive types)

Returns true for:
- Classes that export new/0 but not spawn/0 AND new/0 succeeds (value types)

Abstract classes are normally rejected before this (`beamtalk_class_constructor`);
on the in-process `class_self_new/3` path an abstract class's raising `new/0`
makes this answer `false`.
""".
-spec compute_is_constructible(atom()) -> boolean().
compute_is_constructible(Module) ->
    case erlang:function_exported(Module, spawn, 0) of
        true ->
            false;
        false ->
            case erlang:function_exported(Module, new, 0) of
                false ->
                    false;
                true ->
                    try erlang:apply(Module, new, []) of
                        _ -> true
                    catch
                        error:_ -> false
                    end
            end
    end.

%%====================================================================
%% Error Construction
%%====================================================================

-doc "Build a structured instantiation_error for abstract classes.".
-spec abstract_class_error(atom(), atom()) -> #beamtalk_error{}.
abstract_class_error(ClassName, Selector) ->
    Error1 = beamtalk_error:new(instantiation_error, ClassName, Selector),
    beamtalk_error:with_hint(
        Error1, <<"Abstract classes cannot be instantiated. Subclass it first.">>
    ).

-doc """
Build a structured internal_error for a class-metadata lookup miss during
instantiation (ADR 0109 amendment) — a resolved `ClassName` with no
`beamtalk_class_metadata` row, which should never happen for a class already
live enough to be dispatching. `internal_error` (not `instantiation_error`,
which `abstract_class_error/2` uses): this is a runtime/dispatch bug, not a
user mistake like instantiating an abstract class.
""".
-spec class_metadata_missing_error(atom(), atom()) -> #beamtalk_error{}.
class_metadata_missing_error(ClassName, Selector) ->
    Error1 = beamtalk_error:new(internal_error, ClassName, Selector),
    beamtalk_error:with_hint(
        Error1,
        <<"Internal error: class metadata unavailable for this class. Please report this as a bug.">>
    ).

-doc """
Resolve a class's own compiled module for a class-method self-send
(ADR 0109 amendment).

Codegen calls this from the instantiation intrinsics with a `ClassName` derived
from `ClassSelf` (closure-captured, correct in whatever process a block runs).
Deliberately does **not** read `ClassSelf.class_mod`
(a class object carries none since ADR 0158 D2) — that field is not reliably "the calling class's own
module": at the inherited-class-method dispatch site
(`beamtalk_class_dispatch:apply_class_method_in_context/6`), `ClassSelf` is
constructed with `class_mod = DefiningModule` (the ancestor whose code is
executing), while `class` is the calling subclass's own tag. Using
`class_mod` for instantiation would construct an instance of the wrong
class's module (e.g. `Point new: Map` building a bare `Value`-shaped map with
no `x`/`y` fields, discovered as a regression by this amendment's own test run).
`beamtalk_class_metadata:lookup_module/1` is name-keyed and always returns a
class's own module regardless of which dispatch path resolved `ClassName`.

Raises a structured `internal_error` (`class_metadata_missing_error/2`) if the
metadata row is missing, rather than guessing — the row is written
unconditionally at the same point that establishes the class's other identity,
so a genuine miss means this call resolved a class name before its own
metadata was visible: a bug worth surfacing loudly.
""".
-spec resolve_module_or_raise(class_name(), atom()) -> module().
resolve_module_or_raise(ClassName, Selector) ->
    case plain_constructor(ClassName, constructor_selector(Selector)) of
        %% BT-5986: the verdict's module is the metadata row's module, so a
        %% warm class resolves without the metadata read.
        {plain, Module} ->
            Module;
        slow ->
            case beamtalk_class_metadata:lookup_module(ClassName) of
                {ok, Module} ->
                    Module;
                not_found ->
                    Wrapped = beamtalk_exception_handler:ensure_wrapped(
                        class_metadata_missing_error(ClassName, Selector)
                    ),
                    error(Wrapped)
            end
    end.

-doc """
Resolve the module for a spawn-family send to an unqualified, shadowed class
reference (BT-4278, BT-4404), and check the runtime class can take the call
shape codegen emitted.

A shadowed class name is one last-wins runtime class, so the class that wins
at call time need not be the kind the compiler saw in its own package's
`ClassInfo`. Codegen fixes two things at compile time from that `ClassInfo`:
whether the send is an actor spawn (`Module:spawn/0,1` /
`Module:spawn_monitored/0,1`) or a supervisor start
(`beamtalk_supervisor:class_start/4`). `Kind` names which one was emitted:

- `actor` needs a non-supervisor `Actor` subclass;
- `supervisor` needs a `Supervisor` or `DynamicSupervisor` subclass.

Raises (never answers a module that would then fail with a raw `undef` or a
confused supervisor start):

- `class_not_found` when the class has no metadata row — unlike the
  `ClassSelf` path (`resolve_module_or_raise/2`), a class reference can reach
  a miss in ordinary situations (the class was removed after compiling the
  caller), so it is not reported as an internal bug;
- `does_not_understand` when the class is neither an actor nor a supervisor
  (a Value or Object class has no spawn family at all);
- `instantiation_error` when the class is the other spawnable kind (an actor
  where a supervisor start was compiled, or vice versa).

An ancestor chain that cannot be followed (`beamtalk_supervisor:spawn_kind/1`
answers `unknown`: an ancestor row removed, renamed or not loaded yet) is not
treated as a mismatch: the module is answered and the emitted call runs as it
did before this check.
""".
-spec resolve_spawn_module_or_raise(class_name(), atom(), actor | supervisor) -> module().
resolve_spawn_module_or_raise(ClassName, Selector, Kind) ->
    case beamtalk_class_metadata:lookup_module(ClassName) of
        {ok, Module} ->
            case beamtalk_supervisor:spawn_kind(ClassName) of
                Kind ->
                    case beamtalk_class_metadata:is_module_less(ClassName) of
                        true -> raise_wrapped(module_less_spawn_error(ClassName, Selector));
                        false -> Module
                    end;
                unknown ->
                    %% An incomplete ancestor chain (an ancestor row removed,
                    %% renamed or not loaded yet) decides nothing: keep the
                    %% pre-check behaviour and let the emitted call run.
                    Module;
                none ->
                    raise_wrapped(not_spawnable_error(ClassName, Selector));
                Other ->
                    raise_wrapped(spawn_kind_mismatch_error(ClassName, Selector, Kind, Other))
            end;
        not_found ->
            raise_wrapped(
                beamtalk_error:with_hint(
                    beamtalk_error:new(class_not_found, ClassName, Selector),
                    <<"The class is not loaded; it may have been removed after this code was compiled">>
                )
            )
    end.

-doc """
As `resolve_spawn_module_or_raise/3`, for a spawn that names the package of the class
(`json@Counter spawn`). One name has one class in a node, so the loaded `Counter` can be
another package's, and that one must not be started: `class_not_found` names `json@Counter`.
""".
-spec resolve_qualified_spawn_module_or_raise(
    binary(), class_name(), atom(), actor | supervisor
) -> module().
resolve_qualified_spawn_module_or_raise(Package, ClassName, Selector, Kind) ->
    case is_class_of_package(ClassName, Package) of
        true ->
            resolve_spawn_module_or_raise(ClassName, Selector, Kind);
        false ->
            Qualified = <<Package/binary, "@", (atom_to_binary(ClassName, utf8))/binary>>,
            raise_wrapped(
                beamtalk_error:with_hint(
                    beamtalk_error:with_message(
                        beamtalk_error:new(class_not_found, ClassName, Selector),
                        beamtalk_error:format_text(
                            "Class '~ts' not found (while resolving '~ts')", [Qualified, Selector]
                        )
                    ),
                    beamtalk_error:format_text(
                        "The loaded class ~ts is not from package '~ts'", [ClassName, Package]
                    )
                )
            )
    end.

%% A class that is not loaded counts as the package's: the caller raises for it. The module of a
%% class typed at the prompt or made with ClassBuilder names no package. Such a class is the
%% root package's, or the package's that it was redefined from.
-spec is_class_of_package(class_name(), binary()) -> boolean().
is_class_of_package(ClassName, Package) ->
    case beamtalk_class_metadata:lookup_module(ClassName) of
        {ok, Module} ->
            case beamtalk_module_name:package_of(Module) of
                undefined ->
                    beamtalk_package:root_package_name() =:= Package orelse
                        lists:member(ClassName, beamtalk_package:classes(Package));
                Owner ->
                    Owner =:= Package
            end;
        not_found ->
            true
    end.

%% The structured error for a spawn-family send to a class that is neither an
%% Actor nor a Supervisor (`beamtalk_supervisor:spawn_kind/1` answers `none`),
%% shared by every spawn route (BT-4404, BT-4443).
-spec not_spawnable_error(class_name(), atom()) -> #beamtalk_error{}.
not_spawnable_error(ClassName, Selector) ->
    beamtalk_error:with_hint(
        beamtalk_error:new(does_not_understand, ClassName, Selector),
        <<"Only Actor and Supervisor classes can be spawned">>
    ).

%% An actor or a supervisor is a process that runs the class's module, and a class made with
%% ClassBuilder has none.
-spec module_less_spawn_error(class_name(), atom()) -> #beamtalk_error{}.
module_less_spawn_error(ClassName, Selector) ->
    beamtalk_error:with_hint(
        beamtalk_error:with_message(
            beamtalk_error:new(instantiation_error, ClassName, Selector),
            beamtalk_error:format_text(
                "~ts can't be started: an actor or supervisor class made with ClassBuilder "
                "has no code to run a process",
                [ClassName]
            )
        ),
        beamtalk_error:format_text(
            "Define it in source instead: `Actor subclass: ~ts`. A class in source can have a "
            "ClassBuilder class as its superclass",
            [ClassName]
        )
    ).

-spec spawn_kind_mismatch_error(
    class_name(), atom(), actor | supervisor, actor | supervisor
) ->
    #beamtalk_error{}.
spawn_kind_mismatch_error(ClassName, Selector, Expected, Actual) ->
    Name = atom_to_binary(ClassName, utf8),
    Hint = iolist_to_binary([
        <<"This send was compiled as ">>,
        call_shape_phrase(Expected),
        <<", but the loaded ">>,
        Name,
        <<" is ">>,
        kind_phrase(Actual),
        <<" (more than one package declares ">>,
        Name,
        <<"). Qualify the class with its package (pkg@">>,
        Name,
        <<") to pick one.">>
    ]),
    beamtalk_error:with_details(
        beamtalk_error:with_hint(
            beamtalk_error:new(instantiation_error, ClassName, Selector),
            Hint
        ),
        #{expected_kind => Expected, actual_kind => Actual}
    ).

call_shape_phrase(actor) -> <<"an actor spawn">>;
call_shape_phrase(supervisor) -> <<"a supervisor start">>.

kind_phrase(actor) -> <<"an Actor">>;
kind_phrase(supervisor) -> <<"a Supervisor">>.

-spec raise_wrapped(#beamtalk_error{}) -> no_return().
raise_wrapped(Error) ->
    error(beamtalk_exception_handler:ensure_wrapped(Error)).

-doc """
Resolve a class's `is_abstract` flag for a class-method self-send
(ADR 0109 amendment).

Codegen calls this from `self spawn`/`self spawnWith:`/`self spawnAs:`/
`self spawnWith:as:` with a `ClassName` derived from `ClassSelf` (closure-
captured, correct in whatever process a block runs)
rather than the identity of the executing process.

Raises a structured `internal_error` (`class_metadata_missing_error/2`) — not
`abstract_class_error/2`, which would misleadingly claim the class *is*
abstract — if the metadata row is missing, rather than silently defaulting to
`true` or `false`: the row is written unconditionally at the same point that
establishes the class's other identity, so a genuine miss here means this call
resolved a class name before its own metadata was visible — a bug worth
surfacing loudly, not smoothing over with a guess in either direction.
""".
-spec resolve_is_abstract_or_raise(class_name(), atom()) -> boolean().
resolve_is_abstract_or_raise(ClassName, Selector) ->
    case beamtalk_class_metadata:lookup_is_abstract(ClassName) of
        {ok, IsAbstract} ->
            IsAbstract;
        not_found ->
            Wrapped = beamtalk_exception_handler:ensure_wrapped(
                class_metadata_missing_error(ClassName, Selector)
            ),
            error(Wrapped)
    end.
