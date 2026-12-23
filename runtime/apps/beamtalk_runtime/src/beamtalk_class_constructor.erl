%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_constructor).

%%% **DDD Context:** Object System Context

-moduledoc """
What a class-side constructor send (`new`, `new:`, `startLink`, `startLink:`) runs, and
whether that needs the class's constructor owner (ADR 0167 §4).

`needs_owner/3` decides the process and `run/4` runs the constructor in the calling process,
whichever that is: the owner (`beamtalk_constructor_owner`), or the caller for a send that
runs no unproven user code. The caller side of the send is
`beamtalk_class_dispatch_caller:construct/5`.
""".

-include("beamtalk.hrl").

-export([is_constructor/1, needs_owner/3, run/5]).

-type class_name() :: atom().
%% `instantiate`: `new` and `new:` sent to the class, which fall back to the constructor
%% the compiler generates, or to the generic instance of a `ClassBuilder` class.
%% `class_method`: the class method of that name and nothing else (`startLink`,
%% `startLink:`, and any of the four sent to the metaclass).
-type kind() :: instantiate | class_method.
-export_type([kind/0]).

-doc "Whether `Selector` is one of the four constructor selectors.".
-spec is_constructor(atom()) -> boolean().
is_constructor(new) -> true;
is_constructor('new:') -> true;
is_constructor(startLink) -> true;
is_constructor('startLink:') -> true;
is_constructor(_Selector) -> false.

-doc """
Whether the send runs a user-written constructor that is not proven to create nothing tied
to the process that runs it. A doubt (a fact the class never published) answers `true`,
which costs a hop and never loses a resource. The proven ones answer `false` for a
`class_method` only: `beamtalk_class_dispatch` has already run a proven `instantiate` in the
caller. A class method that is no constructor never needs the owner (ADR 0153 §5).
""".
-spec needs_owner(kind(), class_name(), atom()) -> boolean().
needs_owner(class_method, ClassName, Selector) ->
    is_constructor(Selector) andalso
        case beamtalk_class_dispatch:find_class_side_method_from_class(Selector, ClassName) of
            not_found -> false;
            {method, _, _} -> not is_proven(ClassName, Selector)
        end;
needs_owner(instantiate, ClassName, new) ->
    is_shadowed(ClassName, new) orelse
        beamtalk_class_metadata:inherits_user_class_new(ClassName) orelse
        (beamtalk_class_metadata:lookup_defines_user_class_new0(ClassName) =/= false andalso
            not beamtalk_class_metadata:is_module_less(ClassName));
needs_owner(instantiate, ClassName, 'new:') ->
    is_shadowed(ClassName, 'new:') orelse
        beamtalk_class_metadata:chain_has_user_new1(ClassName) orelse
        (beamtalk_class_metadata:lookup_defines_user_class_new1(ClassName) =/= false andalso
            not beamtalk_class_metadata:is_module_less(ClassName)).

%% The compiler's verdict. `new` is always on the published process-bound list; its verdict
%% is the `new` entry of `direct_constructors`.
-spec is_proven(class_name(), atom()) -> boolean().
is_proven(ClassName, new) ->
    beamtalk_class_metadata:lookup_direct_constructor(ClassName, new) =/= error;
is_proven(ClassName, Selector) ->
    case beamtalk_class_dispatch:process_bound_selectors(ClassName) of
        {ok, ProcessBound} -> not lists:member(Selector, ProcessBound);
        unknown -> false
    end.

-doc """
Run the constructor in the calling process and answer `{ok, Result}` or `{error, _}`, which
`beamtalk_class_dispatch` turns into the send's result. Nothing is raised: a non-local return
and a script exit are answered as errors, which the caller throws again
(`beamtalk_class_dispatch:class_reply/1`). `{error, not_found}`: a `class_method` that
the class does not have. The class is read from its row now, so a constructor that waited for
a reload runs the new code.

`moved`: nothing ran, because the class at `ClassPid` has been renamed or removed since its
name `ClassName` was resolved. The facts read under that name are then no answer about the class,
and the send resolves it again.
""".
-spec run(kind(), atom(), list(), class_name(), pid()) ->
    {ok, term()} | {error, term()} | moved.
run(class_method, Selector, Args, ClassName, ClassPid) ->
    case beamtalk_class_dispatch:run_class_method(Selector, Args, ClassName) of
        no_method -> unless_moved(ClassName, ClassPid, fun() -> {error, not_found} end);
        Reply -> Reply
    end;
run(instantiate, Selector, Args, ClassName, ClassPid) ->
    case beamtalk_class_metadata:lookup_is_abstract(ClassName) of
        {ok, true} ->
            {error, beamtalk_class_instantiation:abstract_class_error(ClassName, Selector)};
        _ ->
            instantiate(Selector, Args, ClassName, ClassPid)
    end.

%% `Answer()`, for an answer that follows from facts the class does not have, unless they may
%% be missing because the class has another name now
%% (`beamtalk_class_registry:renamed_from/2`) or no row at all.
-spec unless_moved(class_name(), pid(), fun(() -> T)) -> T | moved.
unless_moved(ClassName, ClassPid, Answer) ->
    case beamtalk_class_registry:renamed_from(ClassName, ClassPid) of
        {ok, _NewName} ->
            moved;
        no ->
            case beamtalk_class_metadata:is_published(ClassName) of
                true -> Answer();
                false -> moved
            end
    end.

-spec instantiate(atom(), list(), class_name(), pid()) ->
    {ok, term()} | {error, term()} | moved.
instantiate(Selector, Args, ClassName, ClassPid) ->
    Module =
        case beamtalk_class_metadata:lookup_module(ClassName) of
            {ok, Published} -> Published;
            not_found -> undefined
        end,
    %% The class can have moved to a module that is still loading since the send was made, and
    %% `has_class_side/3` asks what that module exports. This waits for the load.
    beamtalk_class_metadata:is_code_loaded(ClassName, Module) orelse code:ensure_loaded(Module),
    case has_class_side(Selector, ClassName, Module) of
        true ->
            case beamtalk_class_dispatch:run_class_method(Selector, Args, ClassName) of
                no_method ->
                    unless_moved(ClassName, ClassPid, fun() ->
                        case Selector of
                            %% The fact was stale: the generated constructor.
                            new ->
                                generated(Args, ClassName, Module);
                            'new:' ->
                                {error, beamtalk_error:new(does_not_understand, ClassName, 'new:')}
                        end
                    end);
                Reply ->
                    Reply
            end;
        false ->
            unless_moved(ClassName, ClassPid, fun() -> generated(Args, ClassName, Module) end)
    end.

%% Whether a class method answers the send, and not the generated constructor: an ADR 0084
%% runtime fun of the class (BT-4409); for `new`, the `new` a class with none of its own
%% inherits (BT-4479; its own is what the generated `new/0` calls); for `new:`, one
%% anywhere in the chain (`List new: #(1, 2, 3)`).
-spec has_class_side(atom(), class_name(), module() | undefined) -> boolean().
has_class_side(new, ClassName, _Module) ->
    is_shadowed(ClassName, new) orelse beamtalk_class_metadata:inherits_user_class_new(ClassName);
has_class_side('new:', ClassName, Module) ->
    is_shadowed(ClassName, 'new:') orelse has_class_new_in_chain(ClassName, Module).

%% The `new/0` or `new/1` the compiler generated, or the generic instance of a class with no
%% module. `handle_new/3` answers an `error`; the rest is caught here.
-spec generated(list(), class_name(), module() | undefined) -> {ok, term()} | {error, term()}.
generated(Args, ClassName, Module) ->
    try
        beamtalk_class_instantiation:handle_new(Args, ClassName, Module)
    catch
        _Class:Reason -> {error, Reason}
    end.

-doc """
Whether an ADR 0084 runtime class-method fun of `ClassName` answers the constructor
`Selector` (BT-4409). The raw shadow flag (`beamtalk_class_shadow_flags:is_shadowed/1`, one
`persistent_term` read) pre-screens the common unshadowed class. Only the class's own funs
count: an ancestor's `new:` fun is found by `beamtalk_class_metadata:chain_has_user_new1/1`.
""".
-spec is_shadowed(class_name(), atom()) -> boolean().
is_shadowed(ClassName, Selector) ->
    beamtalk_class_shadow_flags:is_shadowed(ClassName) andalso
        beamtalk_class_metadata:lookup_class_method_fun(ClassName, Selector) =/= error.

-doc """
Check whether `class_new:/2` is exported anywhere in the superclass chain.

Walks the ETS hierarchy table from `ClassName` upward.  Returns `true` as soon as
a module exporting `class_new:'/2` is found, `false` if none is found in the chain.
This correctly supports inherited `class new:` constructors: a subclass that does
not override `class new:` will still route through the parent's implementation.

We use `function_exported/3` rather than checking the `classMethods` metadata map
because the metadata includes auto-generated `new:` entries for all classes,
making it impossible to distinguish user-defined from auto-generated with a map
key check alone.
""".
-spec has_class_new_in_chain(class_name(), atom()) -> boolean().
has_class_new_in_chain(ClassName, Module) ->
    %% Each ancestor's module comes from its published row. An ancestor with no row (gone)
    %% ends the chain.
    StepFun = fun
        (Name, 0) ->
            step_class_new(Module, Name);
        (Name, _Depth) ->
            case beamtalk_class_metadata:lookup_module(Name) of
                {ok, AncestorModule} -> step_class_new(AncestorModule, Name);
                not_found -> not_found
            end
    end,
    beamtalk_hierarchy:walk_ancestors(ClassName, StepFun, ?MAX_HIERARCHY_DEPTH) =:= {found, true}.

-spec step_class_new(atom(), class_name()) -> beamtalk_hierarchy:step_result(true).
step_class_new(Module, Name) ->
    case erlang:function_exported(Module, 'class_new:', 2) of
        true ->
            {found, true};
        false ->
            case beamtalk_class_metadata:lookup_superclass(Name) of
                {ok, Super} -> {next, Super};
                not_found -> {next, none}
            end
    end.
