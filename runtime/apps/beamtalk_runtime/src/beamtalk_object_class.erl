%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_object_class).

%%% **DDD Context:** Object System Context

-moduledoc """
The operations on a class, by its name.

A class is its row (`beamtalk_class_metadata`, ADR 0167): it has no process. A definition, a
redefinition and a rename are requests to `beamtalk_class_registrar`, the one writer; the
queries read the row. Class methods run in the caller (`beamtalk_class_dispatch`) or in the
class's constructor owner; instances are made by `beamtalk_class_instantiation`.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

%% API
-export([
    start/2,
    new/1,
    new/2,
    methods/1,
    superclass/1,
    method/2,
    has_method/2,
    has_method_local/2,
    remove_class_method/2,
    instance_variables/1,
    is_sealed/1,
    is_typed/1,
    is_abstract/1,
    is_internal/1,
    is_constructible/1,
    shape_version/1,
    module_name/1,
    module_name_safe/1,
    class_send/3,
    class_send/4,
    local_call/3,
    update_class/2,
    local_class_methods/1,
    local_instance_methods/1,
    is_field_reflection_selector/1,
    %% ADR 0114: a dynamic (ClassBuilder) class's `renameTo:`.
    rename/2
]).

%% BT-5047: used by the specs of the modules split out of this one.
-export_type([class_name/0, selector/0]).

-type class_name() :: atom().
-type selector() :: atom().

%%====================================================================
%% API
%%====================================================================

-doc """
Define the class `ClassName` from `ClassInfo`, or answer
`{error, {already_started, ClassName}}` when there is one. `{error, _}` leaves no class behind.
""".
-spec start(class_name(), map()) -> {ok, class_name()} | {error, term()}.
start(ClassName, ClassInfo) ->
    beamtalk_class_registrar:create(ClassName, ClassInfo).

-doc """
Rename a dynamic (`ClassBuilder`, no source) class from `OldName` to `NewName`.

Backs `classRenameTo`'s dynamic-class row (ADR 0114 § "Refusal vs flushability"). A dynamic
class has no source to recompile, so nothing creates a new class under `NewName` the way an
ordinary class's rename does (`beamtalk_class_refactor:classRenameTo/2`).

## What moves to `NewName`

All of it in one request to `beamtalk_class_registrar`, so by the time this answers:

- the class's row, with the facts that move with it (constructors, process-bound
  selectors, the explicit `isConstructible:` value);
- a rename record from `OldName` (and every record that led to `OldName`) to `NewName`,
  so a class object that holds `OldName` follows the class;
- its `uses:` list (`beamtalk_protocol_registry`) and what its constructors made
  (`beamtalk_constructor_owner`);
- the superclass of every subclass (BT-6544). A subclass that is defined later, by a
  definition that still names `OldName`, gets the renamed class too, as long as no other
  class has taken `OldName` (`beamtalk_class_registrar`).

What the rename does not touch: other classes' source that names `OldName`
(`beamtalk_class_refactor:classRenameTo/2` rewrites that), and, as a known, accepted gap,
the native-backing-module index and the compiler server's class cache. Both come from the
class's compiled meta, which a dynamic class does not have.

Answers `{error, {already_registered, NewName}}` when a class holds `NewName`, and
`{error, {class_not_found, OldName}}` when there is no class `OldName`.
""".
-spec rename(class_name(), class_name()) -> {ok, class_name()} | {error, term()}.
rename(OldName, NewName) ->
    name_missing_class(OldName, beamtalk_class_registrar:rename(OldName, NewName)).

-doc """
Redefine an existing class. `{ok, Fields}` with its instance variables, or
`{error, {class_not_found, ClassName}}`.

A module whose `module_abi` differs from the running runtime's is refused with a
structured `abi_mismatch` (ADR 0130), and the class keeps its current definition. The gate
does **not** roll back: a caller that has loaded the new module code before this keeps that
code loaded.

A definition that may be of a new class goes to `beamtalk_class_registrar:register/2`.
""".
-spec update_class(class_name(), map()) -> {ok, [atom()]} | {error, term()}.
update_class(ClassName, ClassInfo) ->
    name_missing_class(ClassName, beamtalk_class_registrar:update(ClassName, ClassInfo)).

-spec name_missing_class(class_name(), {ok, T} | {error, term()}) -> {ok, T} | {error, term()}.
name_missing_class(ClassName, {error, class_not_found}) -> {error, {class_not_found, ClassName}};
name_missing_class(_ClassName, Answer) -> Answer.

-doc "Create a new instance of this class.".
-spec new(class_name()) -> {ok, term()} | {error, term()}.
new(Class) ->
    new(Class, []).

-doc """
Create a new instance with initialization arguments, in the class's constructor owner or in
the calling process (`beamtalk_class_dispatch_caller:construct/4`), and answer the reply.
More than one argument is a `type_error`: no constructor takes them.
""".
-spec new(class_name(), list()) -> {ok, term()} | {error, term()}.
new(Class, [_, _ | _]) ->
    Error = beamtalk_error:new(
        type_error, Class, 'new:', <<"new: expects a Dictionary argument">>
    ),
    {error, beamtalk_exception_handler:ensure_wrapped(Error)};
new(Class, Args) ->
    Selector =
        case Args of
            [] -> 'new';
            _ -> 'new:'
        end,
    beamtalk_class_dispatch_caller:construct(Class, Selector, Args, default).

-doc "Get the class's own instance-method selectors, from its row (BT-6240).".
-spec methods(class_name()) -> [selector()].
methods(Class) ->
    beamtalk_object_class_read:instance_methods_safe(Class).

-doc "Get local class-side method selectors (not inherited), from the class row.".
-spec local_class_methods(class_name()) -> [selector()].
local_class_methods(Class) ->
    beamtalk_object_class_read:local_class_method_selectors_safe(Class).

-doc "Get local instance-side method selectors (not inherited), from the class row.".
-spec local_instance_methods(class_name()) -> [selector()].
local_instance_methods(Class) ->
    beamtalk_object_class_read:instance_methods_safe(Class).

-doc "Get the superclass name, from the class row.".
-spec superclass(class_name()) -> class_name() | none.
superclass(Class) ->
    beamtalk_object_class_read:superclass_safe(Class).

-doc """
Get the module name, from the class row (`undefined` for a class with none). Raises
`class_not_found` when there is no class of that name.
""".
-spec module_name(class_name()) -> atom().
module_name(Class) ->
    beamtalk_object_class_read:module_safe(Class).

-doc "`module_name/1`.".
-spec module_name_safe(class_name()) -> atom().
module_name_safe(Class) ->
    module_name(Class).

-doc """
Send a message to a class object synchronously (ADR 0013 Phase 1).

Delegates to beamtalk_class_dispatch.
""".
-spec class_send(class_name(), atom(), list()) -> term().
class_send(ClassName, Selector, Args) ->
    beamtalk_class_dispatch:class_send(ClassName, Selector, Args).

-doc """
`class_send/3` with an explicit bound on the send's waits (BT-4556). Delegates to `beamtalk_class_dispatch:class_send/4`, whose doc says
which sends the bound applies to.
""".
-spec class_send(class_name(), atom(), list(), timeout()) -> term().
class_send(ClassName, Selector, Args, Timeout) ->
    beamtalk_class_dispatch:class_send(ClassName, Selector, Args, Timeout).

-doc """
Execute a class method in the caller's process. The shape-migration runner's
entry point (`beamtalk_shape_migration`); it once backed
`performLocally:withArguments:`, removed by ADR 0153 (BT-5155).

Resolves `Selector` through the class-method chain starting at the receiving
class (`beamtalk_class_dispatch:find_class_method_from_class/2`), so a subclass override wins and an inherited method is
found (BT-4300), then calls DefiningModule:class_<Selector>(Receiver, Args...)
directly. The receiver class object
is passed as `ClassSelf`. A class has no state of its own (ADR 0153), so there is
nothing to snapshot: the call is an ordinary in-caller class send.

Used by the shape-migration runner for `migrateFromVN:` steps (ADR 0123 §3).

Raises beamtalk_error if the receiver is not a class object, or if the
class does not define the requested method.
""".
-spec local_call(term(), atom(), list()) -> term().
local_call(Receiver, Selector, Args) when
    ?IS_CLASS_OBJECT(Receiver), is_atom(Selector), is_list(Args)
->
    ClassName = beamtalk_class_object:name(Receiver),
    FunName = beamtalk_class_dispatch:class_method_fun_name(Selector),
    case local_call_module(ClassName, Selector, FunName, length(Args) + 1) of
        {ok, Module} ->
            erlang:apply(Module, FunName, [Receiver | Args]);
        not_found ->
            Error = beamtalk_error:new(
                does_not_understand,
                ClassName,
                Selector,
                <<"Class does not understand this message">>
            ),
            beamtalk_error:raise(Error)
    end;
local_call(Receiver, Selector, _Args) ->
    ClassName =
        case Receiver of
            #beamtalk_object{class = C} -> C;
            _ -> erlang
        end,
    %% The selector being applied, when it is one (ADR 0153 removed
    %% `performLocally:withArguments:`, which used to be named here).
    ErrorSelector =
        case is_atom(Selector) of
            true -> Selector;
            false -> undefined
        end,
    Error = beamtalk_error:new(
        type_error,
        ClassName,
        ErrorSelector,
        <<"Receiver is not a class object">>
    ),
    beamtalk_error:raise(Error).

%% The module whose compiled `FunName/Arity` answers a class-side `Selector`
%% sent to the class tagged `Tag`: the defining class the class-method chain
%% walk reaches from the receiving class (BT-4300), or `not_found` when no
%% class in the chain defines it or its definition has no compiled export
%% (an ADR 0084 runtime fun, which `local_call/3` has never applied).
-spec local_call_module(atom(), atom(), atom(), arity()) -> {ok, module()} | not_found.
local_call_module(ClassName, Selector, FunName, Arity) ->
    case beamtalk_class_dispatch:find_class_method_from_class(Selector, ClassName) of
        {ok, _DefiningClass, Module} ->
            _ = code:ensure_loaded(Module),
            case erlang:function_exported(Module, FunName, Arity) of
                true -> {ok, Module};
                false -> not_found
            end;
        not_found ->
            not_found
    end.

-doc """
Get a compiled method object.
Delegates to beamtalk_method_resolver.
""".
-spec method(class_name() | tuple(), selector()) -> compiled_method() | 'nil'.
method(ClassRef, Selector) ->
    beamtalk_method_resolver:resolve(ClassRef, Selector).

-doc """
Check if a class is internal (ADR 0071). Message-free; see `class_flag/2`.
""".
-spec is_internal(class_name()) -> boolean().
is_internal(Class) ->
    class_flag(Class, is_internal).

-doc """
Check if a class has a method (does not walk hierarchy).
First checks the class's row (its instance methods, compiled and hot-patched),
then falls back to the module's has_method/1. The fallback is needed for
abstract/value-type classes (e.g., Behaviour) where @primitive methods appear
in the compiled module but may not be in the row.
""".
-spec has_method(class_name(), selector()) -> boolean().
has_method(Class, Selector) ->
    probe_local_method(Class, Selector, false, fun(_ModuleName) -> has_method end).

-doc """
Check if a class has a method **locally** — like `has_method/2`, but never
follows a compiled `has_method/1`'s own superclass delegation.

`has_method/2`'s module fallback answers via the class's compiled
`has_method/1`, which — for an actor class
(`SuperclassDelegation::Dynamic`) — itself walks the live hierarchy and
answers `true` for any *inherited* selector too, not just one this exact
class defines. That breaks `beamtalk_dispatch:compute_step/2`'s
per-node-probe contract: `compute_step` does its own node-by-node
ancestor walk on top of the per-level answer, and expects that answer to mean
"does *this* class define `Selector`" so it can attribute `MethodOwner`
correctly and invoke the right class's `dispatch/4`. Calling `has_method/2`
there made every level stop at the first ancestor's *dynamic* self-answer,
so `invoke_method` dispatched to the wrong owner, which fell through to its
own default case and re-entered the walk one level up via `super/5` —
compounding the hierarchy walk into O(depth²) for the common
unoverridden-selector case instead of the documented O(depth).

Falls back to `ModuleName:has_method/1` when the module has no
`has_method_local/1` export (compiled without one, or a hand-written
runtime class) — correctness is unaffected (a class's `has_method/1` is
always a superset of what it should answer locally), only the O(depth²)
compounding for such a class isn't avoided.
""".
-spec has_method_local(class_name(), selector()) -> boolean().
has_method_local(Class, Selector) ->
    probe_local_method(Class, Selector, true, fun(ModuleName) ->
        case erlang:function_exported(ModuleName, has_method_local, 1) of
            true -> has_method_local;
            false -> has_method
        end
    end).

%% Shared body behind has_method/2 and has_method_local/2: a hit in the
%% class's row (its instance methods, compiled or
%% hot-patched) means "locally installed" for both; otherwise fall back to a
%% module-level probe whose function name `ResolveFun` picks — `has_method/2`
%% always probes `has_method/1`, `has_method_local/2` prefers
%% `has_method_local/1` when the module exports it. `EnsureLoaded`
%% preserves `has_method/2`'s existing behavior of not force-loading the
%% module — only `has_method_local/2` needs it loaded up front, since it must
%% see whether the newer `has_method_local/1` export exists before deciding
%% which function to probe.
-spec probe_local_method(
    class_name(), selector(), boolean(), fun((atom()) -> atom())
) -> boolean().
probe_local_method(Class, Selector, EnsureLoaded, ResolveFun) ->
    case local_method_defined(Class, Selector) of
        false ->
            case module_name_safe(Class) of
                undefined ->
                    false;
                ModuleName ->
                    case EnsureLoaded of
                        true ->
                            _ = beamtalk_primitive:ensure_class_module_loaded(
                                Class, ModuleName
                            );
                        false ->
                            ok
                    end,
                    Fun = ResolveFun(ModuleName),
                    case erlang:function_exported(ModuleName, Fun, 1) of
                        true ->
                            try
                                ModuleName:Fun(Selector)
                            catch
                                Kind:Reason:ST ->
                                    ?LOG_DEBUG(
                                        "~p check failed for ~p:~p: ~p:~p",
                                        [Fun, ModuleName, Selector, Kind, Reason],
                                        #{stacktrace => ST, domain => [beamtalk, runtime]}
                                    ),
                                    false
                            end;
                        false ->
                            false
                    end
            end;
        true ->
            true
    end.

%% Does the class's own instance-method table (compiled or hot-patched) hold
%% `Selector`? Answered from the published selector list (BT-3826).
-spec local_method_defined(class_name(), selector()) -> boolean().
local_method_defined(Class, Selector) ->
    lists:member(Selector, beamtalk_object_class_read:instance_methods_safe(Class)).

-doc """
Remove a class-side runtime fun (a ClassBuilder `classMethods:` fun, BT-4438).

The selector is dropped from the class, so dispatch falls through to an
inherited method or DNU. Answers `absent` when `Selector` has no runtime fun on
this class.
""".
-spec remove_class_method(class_name(), selector()) -> removed | absent.
remove_class_method(ClassName, Selector) ->
    case beamtalk_class_registrar:remove_class_method(ClassName, Selector) of
        {error, Reason} ->
            beamtalk_error:raise(beamtalk_class_registrar:request_error(ClassName, Reason));
        Answer ->
            Answer
    end.

-doc "Get instance variable names, from the class row.".
-spec instance_variables(class_name()) -> [atom()].
instance_variables(Class) ->
    beamtalk_object_class_read:instance_variables_safe(Class).

-doc "Check if a class is sealed (cannot be subclassed). Message-free; see `class_flag/2`.".
-spec is_sealed(class_name()) -> boolean().
is_sealed(Class) ->
    class_flag(Class, is_sealed).

-doc """
Return the class's declared shape version (ADR 0123 §1) — the compiled
`shapeVersion: N` header clause or the `ClassBuilder shapeVersion:` builder
keyword, default `1`. `Behaviour >> shapeVersion`
(`beamtalk_behaviour_intrinsics:classShapeVersion/1`) reads the same flag through a class
object. Message-free; see `class_flag/2`.
""".
-spec shape_version(class_name()) -> pos_integer().
shape_version(Class) ->
    class_flag(Class, shape_version).

-doc "Check if a class is typed (all fields and methods require type annotations). Message-free; see `class_flag/2`.".
-spec is_typed(class_name()) -> boolean().
is_typed(Class) ->
    class_flag(Class, is_typed).

-doc "Check if a class is abstract (cannot be instantiated). Message-free; see `class_flag/2`.".
-spec is_abstract(class_name()) -> boolean().
is_abstract(Class) ->
    beamtalk_object_class_read:read_published(
        Class, fun beamtalk_class_metadata:lookup_is_abstract/1
    ).

-doc """
Check if a class can be instantiated via new/new:. Returns false for actors
(use spawn), abstract classes and sealed primitives.

Answered on demand, nothing cached (BT-6237): the explicit
`ClassBuilder isConstructible:` value in the class row, else what the module
says (`beamtalk_class_instantiation:is_constructible/2`).
""".
-spec is_constructible(class_name()) -> boolean().
is_constructible(Class) ->
    not is_abstract(Class) andalso
        beamtalk_class_instantiation:is_constructible(Class, module_name_safe(Class)).

-doc """
Read a class flag from the metadata row its owner publishes (`beamtalk_class_publish:publish_class/5`).

The row is the only store for the flag (BT-6240).
""".
-spec class_flag(
    class_name(), is_sealed | is_typed | is_internal | shape_version
) -> term().
class_flag(Class, Flag) ->
    beamtalk_object_class_read:read_published(
        Class, fun(ClassName) -> beamtalk_class_metadata:lookup_flag(ClassName, Flag) end
    ).

-doc """
Is `Selector` an instance-field reflection selector (`hasField:`,
`clearField:`, `fieldAt:`, `fieldAt:put:`)? A class has no fields (ADR 0153
decision 7), so a class object does not understand these unless it defines a
class method of that name: the `Class` protocol fallthrough
(`beamtalk_class_dispatch:try_class_chain_fallthrough/3`) and `respondsTo:`
(`beamtalk_primitive:class_responds_to/2`) refuse them.
""".
-spec is_field_reflection_selector(atom()) -> boolean().
is_field_reflection_selector('hasField:') -> true;
is_field_reflection_selector('clearField:') -> true;
is_field_reflection_selector('fieldAt:') -> true;
is_field_reflection_selector('fieldAt:put:') -> true;
is_field_reflection_selector(_Selector) -> false.
