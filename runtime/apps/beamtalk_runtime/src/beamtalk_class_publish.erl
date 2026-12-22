%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_publish).

%%% **DDD Context:** Object System Context

-moduledoc """
Outbound publication of a class's facts to the rest of the runtime.

A class gen_server (`beamtalk_object_class`) owns its state, but several other
contexts read facts *about* the class without messaging it. This module holds
the writers for those facts, none of which touch the `#class_state{}` record:

* the unified `beamtalk_class_metadata` ETS row, published whole in one insert
  (`publish_class/5`, used by `init/1`, the reload path and rename;
  `publish_reflection/1` for every later change, BT-5938); the row is the
  only store of these facts, with no process-dictionary copy (ADR 0158);
* the `beamtalk_xref` cross-reference index (`register_xref/2`,
  `register_state_var_xref/2`, `refresh_xref/2`);
* the compiler-server registration (`notify_compiler_server_register/2`) and the
  `ClassLoaded`/`ClassRemoved` system announcements
  (`announce_class_lifecycle/2`).

`publish_reflection/1` and `notify_hot_patch/1` take a `reflection_view()`, a
plain map of the class fields they read that `beamtalk_object_class` builds with
`reflection_view/1`, so the private `#class_state{}` record is never shared.
""".

-include_lib("kernel/include/logger.hrl").

-export([
    register_xref/2,
    warn_if_unindexed/2,
    register_state_var_xref/2,
    refresh_xref/2,
    xref_inputs/1,
    purge_xref_method/3,
    announce_class_lifecycle/2,
    notify_compiler_server_register/2,
    publish_class/5,
    warn_stale_subclass_constructors/3,
    is_runtime_fun_info/1,
    publish_reflection/1,
    method_record/4,
    notify_hot_patch/1
]).

-type class_name() :: atom().
-type selector() :: atom().

-type reflection_view() :: #{
    name := class_name(),
    module := atom(),
    superclass := class_name() | none,
    is_sealed := boolean(),
    is_abstract := boolean(),
    is_typed := boolean(),
    is_internal := boolean(),
    shape_version := pos_integer(),
    doc := binary() | none,
    fields := [atom()],
    field_defaults := map(),
    instance_methods := #{selector() => map()},
    class_methods := #{selector() => map()},
    method_return_types := #{selector() => term()},
    class_method_return_types := #{selector() => term()},
    method_source := #{selector() => binary()},
    method_signatures := #{selector() => binary()},
    method_docs := #{selector() => binary()},
    class_method_source := #{selector() => binary()},
    class_method_signatures := #{selector() => binary()},
    class_method_docs := #{selector() => binary()},
    %% BT-6484: `init/1` of a first start (`beamtalk_object_class:start/2`) sets it, so
    %% the row is published unacknowledged (`beamtalk_class_metadata:is_acknowledged/1`).
    first_start => boolean()
}.
-type xref_inputs() :: {MethodXref :: [map()], StateVarXref :: [map()]}.
-export_type([reflection_view/0, xref_inputs/0]).

%%====================================================================
%% xref index and lifecycle announcements
%%====================================================================

-doc """
The xref inputs a `ClassInfo` carries: `{method_xref, state_var_xref}`, each `[]`
when absent. The one reader of those two keys. A class publishes them to their own
table (`publish_class/5`) and forwards the same pair to `beamtalk_xref`
(`register_xref/2`, `register_state_var_xref/2`), so the index and what a restart
rebuilds it from cannot differ (BT-6346).
""".
-spec xref_inputs(map()) -> xref_inputs().
xref_inputs(ClassInfo) ->
    {maps:get(method_xref, ClassInfo, []), maps:get(state_var_xref, ClassInfo, [])}.

-doc """
Drop one method from the index and from the stored xref inputs it is rebuilt
from, together (BT-6346). The stored inputs go first: a rebuild that raced the purge would otherwise
restore the method.
""".
-spec purge_xref_method(class_name(), boolean(), atom()) -> ok.
purge_xref_method(ClassName, ClassSide, Selector) ->
    ok = beamtalk_class_metadata:drop_xref_method(ClassName, ClassSide, Selector),
    beamtalk_xref:safe_xref(fun() ->
        beamtalk_xref:purge_method(ClassName, ClassSide, Selector)
    end).

-doc """
Forward a class's per-method xref rows to `beamtalk_xref` (ADR 0087 Phase 2).

A no-op when `MethodXref` is empty (hand-coded stub classes, or classes
compiled before the codegen baked the field). The call is synchronous so the
index is populated before the class process finishes starting. `beamtalk_xref`
may legitimately be absent (e.g. minimal embedded runtimes, or during its own
supervisor restart), in which case we log at debug level and continue. The
class's xref inputs are already stored (`publish_class/5`), and `beamtalk_xref:init/1`
replays them when it starts (BT-6346), so nothing is lost.
""".
-spec register_xref(class_name(), [map()]) -> ok.
register_xref(_ClassName, []) ->
    ok;
register_xref(ClassName, MethodXref) ->
    case erlang:whereis(beamtalk_xref) of
        undefined ->
            ?LOG_DEBUG(#{
                event => xref_not_running,
                class => ClassName,
                reason => "beamtalk_xref not registered; skipping index population",
                domain => [beamtalk, runtime]
            }),
            ok;
        _Pid ->
            ok = beamtalk_xref:register_class(ClassName, MethodXref)
    end.

-doc """
Forward a class's per-instance-variable declaration-line rows to
`beamtalk_xref`, the state-var analogue of `register_xref/2`.

A no-op when `StateVarXref` is empty — a hand-coded stub class, a class
compiled before this feature landed, or a `ClassBuilder`-built class with no
compiler to derive lines from. Same `beamtalk_xref`-absent guard as
`register_xref/2`.
""".
-spec register_state_var_xref(class_name(), [map()]) -> ok.
register_state_var_xref(_ClassName, []) ->
    ok;
register_state_var_xref(ClassName, StateVarXref) ->
    case erlang:whereis(beamtalk_xref) of
        undefined ->
            ?LOG_DEBUG(#{
                event => xref_not_running,
                class => ClassName,
                reason => "beamtalk_xref not registered; skipping state-var index population",
                domain => [beamtalk, runtime]
            }),
            ok;
        _Pid ->
            ok = beamtalk_xref:register_state_vars(ClassName, StateVarXref)
    end.

-doc """
Log one `?LOG_WARNING` when a method-bearing class arrives with no xref rows
(BT-6292, D12 of the SystemNavigation design; owner decision: warn, never
refuse). That is a `ClassInfo` without `method_xref`, such as a beam built before
ADR 0087. The class still loads; it is listed by
`beamtalk_xref:loaded_unindexed_classes/0`.
""".
-spec warn_if_unindexed(class_name(), map()) -> ok.
warn_if_unindexed(ClassName, ClassInfo) ->
    case maps:get(method_xref, ClassInfo, []) of
        [] ->
            case has_methods(ClassInfo) of
                true ->
                    ?LOG_WARNING(#{
                        event => class_loaded_unindexed,
                        class => ClassName,
                        reason =>
                            "method-bearing class loaded with no xref rows (no method_xref in ClassInfo)",
                        domain => [beamtalk, runtime]
                    });
                false ->
                    ok
            end;
        _ ->
            ok
    end.

-spec has_methods(map()) -> boolean().
has_methods(ClassInfo) ->
    lists:any(
        fun(Key) ->
            case maps:get(Key, ClassInfo, #{}) of
                M when is_map(M) -> map_size(M) > 0;
                _ -> false
            end
        end,
        [instance_methods, class_methods]
    ).

-doc """
Refresh a class's xref rows on redefinition (ADR 0087 Phase 2).

Purges the class's existing rows before re-registering, because Phase 1's
`register_class/2` only inserts (the multi-generation sweep of stale rows lands
in Phase 4). Purging first keeps the index consistent with the new
class definition — e.g. when a bootstrap stub's `unindexed_runtime_fun` rows are
replaced by the compiled class's `indexed` rows. A no-op when `beamtalk_xref`
is not running.
""".
-spec refresh_xref(class_name(), [map()]) -> ok.
refresh_xref(ClassName, MethodXref) ->
    case erlang:whereis(beamtalk_xref) of
        undefined ->
            ok;
        _Pid ->
            ok = beamtalk_xref:purge_class(ClassName),
            register_xref(ClassName, MethodXref)
    end.

-doc """
Announce a class-lifecycle system event (`'ClassLoaded'` | `'ClassRemoved'`) on
the `SystemAnnouncer` bus (ADR 0093 §2).

The announcements bus is a `beamtalk_runtime_sup` worker started *after*
`beamtalk_bootstrap`, so during early stdlib bootstrap (and on a minimal
embedded runtime) it may not be running yet. The call therefore goes through
`beamtalk_announcements:system_announce_safe/2`, which skips a missing bus and
swallows any failure: announcing is a best-effort observability side effect and
must never fail or delay class load/teardown. The typed event payload is built
and dispatched caller-side, fire-and-forget.
""".
-spec announce_class_lifecycle('ClassLoaded' | 'ClassRemoved', class_name()) -> ok.
announce_class_lifecycle(EventClass, ClassName) ->
    beamtalk_announcements:system_announce_safe(EventClass, #{className => ClassName}).

%%====================================================================
%% Compiler server
%%====================================================================

-doc """
ADR 0050 Phase 3: notify the compiler server of a class (re)registration —
shared by the on_load registration path (`handle_call({start, …})`) and the
hot-reload/redefinition path (`handle_call({update_class, …})`), which both
call this with the class's fresh `__beamtalk_meta/0` map.

Cast is fire-and-forget — silently dropped if the compiler server is not
running. `beamtalk_compiler` is not started at all in release/escript mode
(ADR 0099 §4 / ADR 0125 §1.5's default), and the hot-reload path is hit by
ordinary stdlib bootstrap too (the metaclass-tower stubs are registered,
then `update_class`'d when their compiled `.bt` modules load) — not just
live hot-reload — so an `undef` here must never crash the class process.
""".
-spec notify_compiler_server_register(class_name(), map()) -> ok.
notify_compiler_server_register(ClassName, Meta) ->
    try
        beamtalk_compiler_server:register_class(ClassName, Meta)
    catch
        error:undef ->
            %% `include-compiler = false` is the release/escript default
            %% (ADR 0125 §1.2), so this fires for every class at every boot
            %% in the common case — expected steady state, not an
            %% operational concern, hence ?LOG_DEBUG rather than
            %% ?LOG_WARNING (matching the sibling `update_class` guard just
            %% above, which treats the same "compiler server may be absent"
            %% condition the same way).
            ?LOG_DEBUG(#{
                event => register_class_undef,
                class => ClassName,
                reason => "beamtalk_compiler_server:register_class/2 not available",
                domain => [beamtalk, runtime]
            }),
            ok
    end.

%%====================================================================
%% Metadata row and process-dictionary caches
%%====================================================================

-doc """
Publish the class's whole metadata row in one `ets:insert` (BT-5908): identity,
selectors, the facts derived from `Meta` (direct constructors, constants,
caller-safe primitives, process-bound selectors, the native backing module and its
reverse index, ADR 0056), field defaults, reflection,
flags, doc, plus the per-method records and runtime class-method funs that sit
in their own tables (`beamtalk_class_metadata:publish/3` orders those around the
row). `Mode` is `create` for `init/1` and `reload` for `apply_class_info/2`.
A `View` with `first_start => true` (a first start's `init/1`) publishes the row
unacknowledged (BT-6484, `beamtalk_class_metadata:is_acknowledged/1`).

`ExplicitConstructible` is the `ClassBuilder isConstructible:` value, `undefined`
when none was set; it rides in the same insert, so a reader never sees the new
row without it (BT-6240). `XrefInputs` (`xref_inputs/1`) goes to its own table,
ahead of the row, and is what `beamtalk_xref` rebuilds from (BT-6346).

A concurrent reader sees the previous row or the new one whole. The derived
cache and the class's static call keys are invalidated once, after the row
lands.
""".
-spec publish_class(
    create | reload, reflection_view(), map(), boolean() | undefined, xref_inputs()
) -> ok.
publish_class(
    Mode, #{name := ClassName} = View, Meta, ExplicitConstructible, {MethodXref, StateVarXref}
) ->
    #{
        module := Module,
        superclass := Superclass,
        is_abstract := IsAbstract,
        instance_methods := InstanceMethods,
        class_methods := ClassMethods,
        fields := Fields
    } = View,
    {DefinesNew1, DefinesNew0} = defines_user_class_new_facts(Meta),
    beamtalk_class_metadata:publish(ClassName, Mode, #{
        module => Module,
        selectors => maps:keys(ClassMethods),
        superclass => Superclass,
        is_abstract => IsAbstract,
        instance_methods => maps:keys(InstanceMethods),
        instance_variables => Fields,
        method_return_types => maps:get(method_return_types, View),
        class_method_return_types => maps:get(class_method_return_types, View),
        is_sealed => maps:get(is_sealed, View),
        is_typed => maps:get(is_typed, View),
        is_internal => maps:get(is_internal, View),
        shape_version => maps:get(shape_version, View),
        direct_constructors => direct_constructors_fact(Meta),
        defines_user_class_new1 => DefinesNew1,
        defines_user_class_new0 => DefinesNew0,
        process_bound_selectors => process_bound_selectors_fact(Meta),
        constant_class_methods => constant_class_methods_fact(Meta),
        caller_safe_primitives => caller_safe_primitives_fact(Meta),
        doc => maps:get(doc, View),
        field_defaults => maps:get(field_defaults, View),
        is_constructible => ExplicitConstructible,
        first_start => maps:get(first_start, View, false),
        method_xref => MethodXref,
        state_var_xref => StateVarXref,
        backing_module => beamtalk_class_registry:meta_backing_module(Meta),
        method_records => #{
            instance => method_records(instance, InstanceMethods, View),
            class => method_records(class, ClassMethods, View)
        },
        runtime_funs => maps:filter(
            fun(_Selector, Info) -> is_runtime_fun_info(Info) end, ClassMethods
        )
    }).

%% The compiled `direct_constructors` eligibility set: only `new`/`new:` are
%% kept. Meta without the key (dynamic classes, older modules) is `[]`, so a
%% reload that makes a class ineligible takes effect immediately.
-spec direct_constructors_fact(map()) -> [selector()].
direct_constructors_fact(Meta) ->
    case maps:get(direct_constructors, Meta, []) of
        L when is_list(L) -> [S || S <- L, S =:= new orelse S =:= 'new:'];
        _ -> []
    end.

%% The class's own `defines_user_class_new1` (BT-4409) and
%% `defines_user_class_new0` (BT-4479) facts; Meta without a key is `undefined`
%% (unknown), so `chain_has_user_new1/1` fails closed.
-spec defines_user_class_new_facts(map()) ->
    {boolean() | undefined, boolean() | undefined}.
defines_user_class_new_facts(Meta) ->
    Fact = fun(Key) ->
        case maps:get(Key, Meta, undefined) of
            B when is_boolean(B) -> B;
            _ -> undefined
        end
    end,
    {Fact(defines_user_class_new1), Fact(defines_user_class_new0)}.

%% The class's certified literal class-side bodies (BT-4363, BT-4504): only
%% `Selector => constant_value()` entries; `#{}` when absent.
-spec constant_class_methods_fact(map()) ->
    #{selector() => beamtalk_class_metadata:constant_value()}.
constant_class_methods_fact(Meta) ->
    case maps:get(constant_class_methods, Meta, #{}) of
        M when is_map(M) ->
            maps:filter(
                fun(K, V) -> is_atom(K) andalso beamtalk_class_metadata:is_constant_value(V) end,
                M
            );
        _ ->
            #{}
    end.

%% The class's caller-safe signal primitives (BT-4493): only `Selector =>
%% Primitive` atom entries; `#{}` when absent.
-spec caller_safe_primitives_fact(map()) -> #{selector() => atom()}.
caller_safe_primitives_fact(Meta) ->
    case maps:get(caller_safe_class_primitives, Meta, #{}) of
        M when is_map(M) ->
            maps:filter(fun(K, V) -> is_atom(K) andalso is_atom(V) end, M);
        _ ->
            #{}
    end.

%% The generated process-bound selector list (ADR 0142 §1 rule 3, ADR 0153 §5):
%% the one input to where a class method runs. `undefined` (unknown) when the
%% module carries none, never a runtime copy.
-spec process_bound_selectors_fact(map()) -> [selector()] | undefined.
process_bound_selectors_fact(Meta) ->
    case maps:get(process_bound_class_selectors, Meta, undefined) of
        L when is_list(L) -> [S || S <- L, is_atom(S)];
        _ -> undefined
    end.

-doc """
Warn when `ClassName` has just gained a class-side `new:` that its subclasses'
baked `direct_constructors` verdicts do not know about (BT-4126).

A subclass's `new:` verdict is baked only when no ancestor defined a
class-side `new:` at its compile time (Rust's `chain_has_user_new_init`).
Since BT-4409 the chain is also decided at run time: a dynamic `new:` builds
in the caller only while `beamtalk_class_metadata:chain_has_user_new1/1`
finds no ancestor publishing a user `new:` (nor an ancestor's runtime-fun
`new:`), so if `ClassName` *gains* one (by a compiled reload or a ClassBuilder
runtime fun), its subclasses route through it at once, without being
recompiled. This warning is therefore informational: it names the subclasses
whose baked verdict no longer matches their ancestors, which a recompile
brings back in line. Losing a `new:` needs no warning.

"Has a class-side `new:`" is read from the class-method map, which for a
compiled class is the module's `class_method_info` (user primary methods only,
no synthesized `new:`) and for a ClassBuilder class includes the installed fun.
`class_new:/2` exports cannot be used because `erlang:function_exported/3`
answers `false` while a reloading module's `on_load` is still running, which
is when a reload arrives.
""".
-spec warn_stale_subclass_constructors(class_name(), map(), map()) -> ok.
warn_stale_subclass_constructors(ClassName, OldClassMethods, NewClassMethods) ->
    GainedNew =
        not maps:is_key('new:', OldClassMethods) andalso maps:is_key('new:', NewClassMethods),
    Stale =
        case GainedNew of
            true ->
                [
                    Sub
                 || Sub <- beamtalk_class_registry:all_subclasses(ClassName),
                    lists:member('new:', beamtalk_class_metadata:lookup_direct_constructors(Sub))
                ];
            false ->
                []
        end,
    case Stale of
        [] ->
            ok;
        _ ->
            ?LOG_WARNING(
                "Class ~p gained a class-side new:, but subclasses ~p "
                "were compiled without it and still build new: directly, "
                "bypassing the override. Recompile them.",
                [ClassName, Stale],
                #{
                    class => ClassName,
                    stale_direct_constructors => Stale,
                    domain => [beamtalk, runtime]
                }
            )
    end.

-spec is_runtime_fun_info(term()) -> boolean().
is_runtime_fun_info(Info) ->
    is_map(Info) andalso maps:is_key(block, Info).

-doc """
Mirror this class's reflection state into its metadata row (BT-3826).

Publishes the local instance-method selectors, declared instance variables,
both return-type maps, the flags, the class doc, the class-method selector set
and runtime-fun gate, and the per-method records, so `instance_methods_safe/1`,
`instance_variables_safe/1`, `has_method/2` and
`beamtalk_class_registry:get_method_return_type/2` can answer for this class
without a `gen_server:call` -- which, issued from inside another class's
handler, deadlocks two busy classes against each other.

Called after every state change to those facts that is not a registration or a
reload: `remove_class_method`, `set_doc` and
`set_method_doc`. BT-5938 (ADR 0158 D1): the row lands whole in one
`ets:insert/2` (`beamtalk_class_metadata:publish_update/2`), so a concurrent
reader sees the previous row or the new one, never a mix.
""".
-spec publish_reflection(reflection_view()) -> ok.
publish_reflection(
    #{name := ClassName, instance_methods := InstanceMethods, class_methods := ClassMethods} = View
) ->
    %% BT-5938: one whole-row insert (see `beamtalk_class_metadata:publish_update/2`).
    beamtalk_class_metadata:publish_update(ClassName, #{
        selectors => maps:keys(ClassMethods),
        instance_methods => maps:keys(InstanceMethods),
        instance_variables => maps:get(fields, View),
        method_return_types => maps:get(method_return_types, View),
        class_method_return_types => maps:get(class_method_return_types, View),
        is_sealed => maps:get(is_sealed, View),
        is_typed => maps:get(is_typed, View),
        is_internal => maps:get(is_internal, View),
        shape_version => maps:get(shape_version, View),
        doc => maps:get(doc, View),
        method_records => #{
            instance => method_records(instance, InstanceMethods, View),
            class => method_records(class, ClassMethods, View)
        },
        runtime_funs => maps:filter(
            fun(_Selector, Info) -> is_runtime_fun_info(Info) end, ClassMethods
        )
    }).

%% `selector => #{info, source, signature, doc}` for one side of a class.
-spec method_records(instance | class, #{selector() => map()}, reflection_view()) ->
    #{selector() => beamtalk_class_metadata:method_record()}.
method_records(Side, Methods, View) ->
    maps:map(fun(Sel, Info) -> method_record(Side, Sel, Info, View) end, Methods).

-spec method_record(instance | class, selector(), map(), reflection_view()) ->
    beamtalk_class_metadata:method_record().
method_record(instance, Sel, Info, #{
    method_source := Source, method_signatures := Sigs, method_docs := Docs
}) ->
    #{
        info => Info,
        source => maps:get(Sel, Source, <<"">>),
        signature => maps:get(Sel, Sigs, nil),
        doc => maps:get(Sel, Docs, nil)
    };
method_record(class, Sel, Info, #{
    class_method_source := Source,
    class_method_signatures := Sigs,
    class_method_docs := Docs
}) ->
    #{
        info => Info,
        source => maps:get(Sel, Source, <<"">>),
        signature => maps:get(Sel, Sigs, nil),
        doc => maps:get(Sel, Docs, nil)
    }.

-doc """
Notify the compiler server of a hot-patch.

ADR 0050 Phase 3: `__beamtalk_meta/0` is stale after hot-patching (it reflects
compile-time metadata only).  This function synthesizes a minimal metadata map
from the current live class state (a `reflection_view()`) and casts it to the compiler server.
The compiler server replaces the class entry wholesale.
Fire-and-forget — silently dropped if the server is not running.
""".
-spec notify_hot_patch(reflection_view()) -> ok.
notify_hot_patch(#{
    name := ClassName,
    module := Module,
    superclass := Superclass,
    is_sealed := IsSealed,
    is_abstract := IsAbstract,
    instance_methods := InstanceMethods,
    class_methods := ClassMethods,
    fields := Fields,
    method_return_types := MethodReturnTypes,
    class_method_return_types := ClassMethodReturnTypes
}) ->
    %% Build selector→arity maps from the live instance_methods and class_methods.
    %% param_types uses atom `none` (not empty list) per ADR 0050 format.
    MethodInfo = maps:map(
        fun(Sel, #{arity := Arity} = Info) ->
            %% Return types are cleared for hot-patched selectors — the compiler
            %% will treat them as dynamic (none).
            #{
                arity => Arity,
                return_type => maps:get(Sel, MethodReturnTypes, none),
                param_types => none,
                is_sealed => maps:get(is_sealed, Info, false)
            }
        end,
        InstanceMethods
    ),
    ClassMethodInfo = maps:map(
        fun(Sel, #{arity := Arity} = Info) ->
            #{
                arity => Arity,
                return_type => maps:get(Sel, ClassMethodReturnTypes, none),
                param_types => none,
                is_sealed => maps:get(is_sealed, Info, false)
            }
        end,
        ClassMethods
    ),
    %% Normalize superclass: class_state uses `none` for root classes, but
    %% __beamtalk_meta/0 uses `nil`.  Keep the cache consistent with the meta format.
    SuperclassOut =
        case Superclass of
            none -> nil;
            S -> S
        end,
    Meta = #{
        class => ClassName,
        superclass => SuperclassOut,
        module => Module,
        meta_version => 2,
        is_sealed => IsSealed,
        is_abstract => IsAbstract,
        fields => Fields,
        method_info => MethodInfo,
        class_method_info => ClassMethodInfo
    },
    %% Guard: the compiler app may not be present in all deployments.
    %% beamtalk_runtime does not formally depend on beamtalk_compiler.
    case erlang:function_exported(beamtalk_compiler_server, register_class, 2) of
        true -> beamtalk_compiler_server:register_class(ClassName, Meta);
        false -> ok
    end.
