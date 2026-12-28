%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_dispatch).

%%% **DDD Context:** Object System Context

-moduledoc """
Class method dispatch for Beamtalk class objects.

Decides who answers a class send and runs it in the caller (ADR 0167 §3), or hands it to the
route it has of its own (`beamtalk_class_dispatch_caller`). Also provides helpers for class
method execution including test execution detection and result unwrapping.

ADR 0032 Phase 0: class chain fallthrough.
When a class-side message is not found in user-defined class methods,
dispatch falls through to 'Class' instance methods via beamtalk_dispatch:lookup/5.
""".

-include("beamtalk.hrl").
-include("beamtalk_class_derived_cache.hrl").
-include_lib("kernel/include/logger.hrl").

%% BT-5021: slack added to `?BT_INITIALIZE_TIMEOUT` so the structured
%% init-timeout reply of a constructor reaches its caller first (ms).
-define(BT_INSTANTIATION_CALL_MARGIN, 2000).

-export([
    class_send/3,
    class_send/4,
    lookup_direct_constructor/3,
    class_super_dispatch/4,
    constructor_answer/2,
    class_self_send/3,
    class_self_direct_ok/4,
    class_self_dispatch_local/4,
    undefined_class_function/4,
    class_object_send/4,
    metaclass_object_send/3,
    unwrap_class_call/1,
    class_method_fun_name/1,
    is_test_execution_selector/1,
    class_understands_class_selector/2,
    class_dnu_override/1,
    dnu_forward_owner/2,
    class_object_understands/2,
    find_class_method_from_class/2,
    in_caller_owner/2,
    class_method_body/2
]).

%% BT-5047: what `beamtalk_class_dispatch_self`, `_recovery` and `_caller` (split out of
%% this module) call back into. Exported for the split only; each is an existing
%% private helper of this module, internal to the dispatch family and not a
%% supported API for other runtime modules. (`find_class_method_from_class/2` is
%% already exported above.)
-export([
    apply_class_method_in_context/6,
    class_side_dispatch_found/5,
    class_side_dispatch_found/6,
    find_class_side_method_from_class/2,
    is_supervisor_start/1,
    find_class_super_method/2,
    try_class_chain_fallthrough/3,
    require_not_removed/3,
    class_method_call_timeout/1,
    class_reply/1,
    instantiation_call_timeout/1,
    local_session_context/0,
    missing_class_error/1,
    no_class_error/2,
    raise_undefined_class/1,
    require_class_of_package/3,
    no_class_hint/2,
    process_bound_selectors/1,
    raise_class_gone/2,
    raise_class_loading/3,
    raise_class_unavailable/3,
    raised_reply/3,
    run_class_method/3
]).

%% BT-5047: used by the specs of the modules split out of this one.
-export_type([
    selector/0, class_name/0, call_timeout/0, verdict/0, class_side_found/0, class_method_outcome/0
]).
-type selector() :: atom().
-type class_name() :: atom().
%% The bound on what a class send waits for (`class_send/4`): `default` picks the default of
%% the route the send takes, such as `class_method_call_timeout/1`.
-type call_timeout() :: timeout() | default.

%% ADR 0142 (BT-4300): the in-caller class-send path is one call into the
%% compiled method, plus the guard and memo reads; its helpers are inlined so
%% the hop costs no extra reductions.
-compile(
    {inline, [
        in_caller_owner/2,
        in_caller_declined/6,
        class_method_owner/2,
        in_caller_or/5
    ]}
).
%% The owner memo's key is the improper list `[ClassName | Selector]` (`class_method_owner/2`).
-dialyzer({no_improper_lists, class_method_owner/2}).
%% The selectors a supervisor class answers by starting a tree, never by its method body
%% (`class_object_send/4`, `in_caller_owner/2`).
-define(IS_SUPERVISOR_START(Selector),
    (Selector =:= supervise orelse Selector =:= spawn orelse Selector =:= 'spawnWith:' orelse
        Selector =:= 'spawnAs:' orelse Selector =:= 'spawnWith:as:')
).
%% ADR 0142 §2 (BT-4300): a class method the caller may run itself: the
%% receiving class, its metaclass tag and module, the defining class and
%% module, and the compiled function name (`class_method_owner/2`).
-type owner() :: {owner, class_name(), atom(), module(), class_name(), module(), atom()}.
%% What the class-method memo records (`class_method_owner/2`): `owner()`'s
%% fields plus the defining class's metaclass tag, the key of its derived flag
%% (`beamtalk_class_shadow_flags:direct_call_ok/2`, read per send, BT-5267).
%% One flat tuple: the memo hit copies it out of ETS on every send.
-type memo_owner() ::
    {owner, class_name(), atom(), module(), class_name(), module(), atom(), atom()}.
%% `decline`: a class method defines the selector but it is process-bound (ADR
%% 0142 §1 rule 3), or the class is unknown or unready: see
%% `class_send_dispatch/5`.
%% `{test_run, ClassName}`: a run selector `TestCase` defines, answered by
%% `beamtalk_class_dispatch_caller:run_tests/4` and never by its body.
%% `{named_spawn, ClassName}`: `spawnAs:` or `spawnWith:as:` as `Actor` defines it, answered
%% by `beamtalk_class_dispatch_caller:spawn_actor/4`, the start in the caller.
%% `{class_chain, ClassName}`: no class in the chain defines it (the `Class`
%% protocol, `Foo superclass`, `Foo name`, or a selector nothing understands), so
%% the answer is the `Class` chain (BT-4073).
-type verdict() ::
    memo_owner()
    | {test_run, class_name()}
    | {named_spawn, class_name()}
    | {class_chain, class_name()}
    | decline.
-export_type([owner/0]).
%% What the memo of a class-side `super` send records (`class_super_method/2`): the defining
%% class and module, the compiled function name and the key of the class's derived flag.
-type super_owner() :: {super_owner, class_name(), module(), atom(), atom()}.
%% What the class-side chain walk (`find_class_side_method/3`) finds first: a
%% class method in a class's table (compiled or ADR 0084 runtime fun).
-type class_side_found() :: {method, class_name(), module()} | not_found.

-doc """
Send a message to a class object synchronously (ADR 0013 Phase 1). The receiver is the class's
name (a class literal in compiled code, `class_object_send/4`).

The method runs in the caller (ADR 0142, ADR 0167 §3), so a class that is removed
while it runs does not end it. A constructor (`new`, `new:`, `startLink`, `startLink:`) that is
not proven to need no process of its own runs in the class's constructor owner
(`beamtalk_class_dispatch_caller:construct/4`).

A class whose code is loading is waited for, and a name that no class has raises
`class_not_found`. Nothing of the send has run before that, so it is never made twice.
""".
-spec class_send(class_name(), atom(), list()) -> term().
class_send(Class, Selector, Args) ->
    class_send(Class, Selector, Args, default).

-doc """
`class_send/3` with an explicit bound on what the send waits for (BT-4556). `default` keeps the
default of the send's route. `Timeout` bounds:

- the wait for the class's module to load (BT-6804). Running out of it raises that the class is
  loading;
- a constructor that runs in the class's constructor owner, and a `spawn`
  (`instantiation_call_timeout/1`, `beamtalk_class_dispatch_caller`);
- a `TestCase` run (`beamtalk_class_dispatch_caller:run_tests/4`).

Any other class method runs in the caller and has no bound of its own. Supervisor starts
(`supervise`, ...) keep their own route.
""".
-spec class_send(class_name(), atom(), list(), call_timeout()) -> term().
class_send(undefined, Selector, _Args, _Timeout) ->
    Error = beamtalk_error:new(class_not_found, unknown, Selector),
    beamtalk_error:raise(Error);
class_send(ClassName, Selector, Args, Timeout) ->
    class_object_send(ClassName, Selector, Args, Timeout).

-doc """
Send `Selector` to the class object that holds `HeldName` (ADR 0167 §2).

It goes to the class that has the name now; with none it raises `class_not_found`. It does
not follow a rename: after `Foo renameTo: #Bar` an object held as `Foo` fails, as the word
`Foo` in code does. Whether a class has the name is asked only when the memo of who answers
the send (`class_method_owner/2`) has no answer: every write that takes a name away flushes it.

`liveName` is answered from the class rows (`beamtalk_class_object:live_name/1`): `nil` for a
removed or renamed class, where any other send raises.
""".
-spec class_object_send(class_name(), selector(), list(), call_timeout()) -> term().
class_object_send(HeldName, 'liveName', [], _Timeout) ->
    beamtalk_class_object:live_name(beamtalk_class_object:new(HeldName));
%% ADR 0135 §1: `supervise` and the spawn family on a Supervisor or
%% DynamicSupervisor class start the tree in the caller, through
%% `beamtalk_supervisor:class_start/4`.
class_object_send(ClassName, Selector, Args, Timeout) when ?IS_SUPERVISOR_START(Selector) ->
    case supervisor_start_target(ClassName) of
        {ok, Module} ->
            beamtalk_supervisor:class_start(ClassName, Module, Selector, Args);
        error ->
            class_send_plain(ClassName, Selector, Args, Timeout)
    end;
class_object_send(ClassName, Selector, Args, Timeout) ->
    class_send_plain(ClassName, Selector, Args, Timeout).

%% `{ok, Module}` when `ClassName` is a Supervisor or
%% DynamicSupervisor class (ETS reads only), else `error`.
-spec supervisor_start_target(class_name()) -> {ok, module()} | error.
supervisor_start_target(ClassName) ->
    case
        beamtalk_supervisor:is_supervisor(ClassName) andalso
            beamtalk_class_metadata:lookup_module(ClassName)
    of
        {ok, _Module} = Found -> Found;
        _ -> error
    end.

-spec class_send_plain(class_name(), atom(), list(), call_timeout()) -> term().
class_send_plain(ClassName, 'new', [], Timeout) ->
    %% an eligible Value builds in the caller via a direct
    %% `Module:new()` call — the same call `handle_new_compiled` would make,
    %% minus the checks. Anything ineligible goes to `instantiate/4`.
    case lookup_direct_constructor(ClassName, 'new', []) of
        {ok, Module} -> erlang:apply(Module, new, []);
        error -> instantiate(ClassName, 'new', [], Timeout)
    end;
class_send_plain(ClassName, 'new:', [Arg], Timeout) ->
    %% same for `new:` with a map argument, via `Module:new/1`. A non-map
    %% argument never builds directly (see `lookup_direct_constructor/3`).
    %% BT-4475: either way, a class whose own explicit class-side `new:` needs
    %% no process that outlives the caller (codegen leaves `new:` out of its
    %% published process-bound selectors) runs that class method in the
    %% caller, behind the same guard as every in-caller class method.
    %% Anything else goes to `instantiate/4`.
    case lookup_direct_constructor(ClassName, 'new:', [Arg]) of
        {ok, Module} ->
            erlang:apply(Module, new, [Arg]);
        error ->
            in_caller_or(ClassName, 'new:', [Arg], Timeout, fun() ->
                instantiate(ClassName, 'new:', [Arg], Timeout)
            end)
    end;
%% ADR 0167 §3: the actor is started by the caller, as a static `Counter spawn` is, and is not
%% linked to it. The same holds for a `native:` class (BT-6743).
class_send_plain(ClassName, spawn, [], Timeout) ->
    beamtalk_class_dispatch_caller:spawn_actor(ClassName, spawn, [], Timeout);
class_send_plain(ClassName, 'spawnWith:', [Map], Timeout) ->
    beamtalk_class_dispatch_caller:spawn_actor(ClassName, 'spawnWith:', [Map], Timeout);
%% ADR 0032 Phase 2: 8 of the originally planned 12 hardcoded selector
%% clauses were removed here (methods, superclass, class_name, module_name,
%% printString, class, subclasses, allSubclasses); they now dispatch through the
%% Class/Behaviour chain via the catch-all below.
%%
%% The remaining 4 instantiation selectors (new, new:, spawn, spawnWith:) retain
%% explicit clauses because `new`/`new:` must route to the constructor
%% and `spawn`/`spawnWith:` to the start of the actor, not to a class method. Moving
%% them to the Behaviour/Class chain is future work (ADR 0032 Phase 4+). Real
%% class-method bodies for all four live on actor.bt (`class sealed new`/`new:`/`spawn`/`spawnWith:`), but this
%% routing deliberately does not use them — those bodies are the documented,
%% xref-visible definition of dynamic-dispatch behaviour, not the code path
%% an external `Counter spawn` actually runs today.
class_send_plain(ClassName, Selector, Args, Timeout) ->
    %% ADR 0142 §2 (BT-4300), ADR 0153 §5: a class method sent a selector
    %% that is not process-bound runs in the caller, an ADR 0084 runtime fun
    %% included (BT-5161).
    in_caller_or(ClassName, Selector, Args, Timeout, dispatch).

%% `new` and `new:` when no direct call answers them (ADR 0167 §4): in the class's
%% constructor owner when they run user code that is not proven to create nothing, else here.
-spec instantiate(class_name(), selector(), list(), call_timeout()) -> term().
instantiate(ClassName, Selector, Args, Timeout) ->
    class_reply(
        beamtalk_class_dispatch_caller:construct(ClassName, Selector, Args, Timeout)
    ).

%% The one in-caller rule of a class send (ADR 0142 §2-§3, ADR 0153 §5): the
%% owner memo names a class method the caller may run and the defining class's
%% body route (`beamtalk_class_shadow_flags:body_route/2`) is not `not_ready`.
%% Otherwise the send is declined to `Otherwise`: `dispatch`
%% (`class_send_dispatch/5`, with `Timeout` and the memo's verdict)
%% or a fun. BT-5267: the memo is matched flat and no tuple or closure is
%% built on the hot path (two `persistent_term` reads: the memo's generation
%% and the defining class's derived flag).
-spec in_caller_or(
    class_name(), selector(), list(), call_timeout(), dispatch | fun(() -> term())
) -> term().
in_caller_or(ClassName, Selector, Args, Timeout, Otherwise) ->
    case Verdict = class_method_owner(ClassName, Selector) of
        {owner, ClassName, _Tag, _Module, DefiningClass, DefiningModule, FunName, DefiningTag} ->
            case beamtalk_class_shadow_flags:body_route(DefiningTag, DefiningClass) of
                not_ready ->
                    in_caller_declined(ClassName, Selector, Args, Timeout, Otherwise, Verdict);
                Route ->
                    %% Run the method in the caller (ADR 0142 §3). `ClassSelf`
                    %% is the receiving class's reference, even for an
                    %% inherited method.
                    %% ADR 0153 §5 (BT-5161): a runtime fun shadows the
                    %% compiled export wherever the method runs; `compiled` is
                    %% `body_route/2`'s derived-flag answer that none does
                    %% (BT-5267), `lookup` means the raw `runtime_fun` flag is
                    %% raised, so ask the fun store directly.
                    ClassSelf = beamtalk_class_object:new(ClassName),
                    Outcome =
                        case Route of
                            compiled ->
                                apply_class_method_body(
                                    compiled,
                                    ClassSelf,
                                    Args,
                                    ClassName,
                                    DefiningClass,
                                    DefiningModule,
                                    Selector,
                                    FunName
                                );
                            lookup ->
                                apply_class_method_body(
                                    class_method_fun_body(DefiningClass, Selector),
                                    ClassSelf,
                                    Args,
                                    ClassName,
                                    DefiningClass,
                                    DefiningModule,
                                    Selector,
                                    FunName
                                )
                        end,
                    %% Adapted as the other routes adapt the same outcome, so every
                    %% error has the value it has there.
                    case Outcome of
                        {ok, Result} ->
                            Result;
                        _ ->
                            class_method_result(
                                ClassName, Selector, Args, outcome_reply(Outcome)
                            )
                    end
            end;
        _Declined ->
            in_caller_declined(ClassName, Selector, Args, Timeout, Otherwise, Verdict)
    end.

%% `Verdict` is the memo's answer: `class_send_dispatch/5` reads the walk's outcome off it
%% instead of walking again.
-spec in_caller_declined(
    class_name(),
    selector(),
    list(),
    call_timeout(),
    dispatch | fun(() -> term()),
    verdict()
) -> term().
in_caller_declined(ClassName, Selector, Args, Timeout, dispatch, {named_spawn, _}) ->
    beamtalk_class_dispatch_caller:spawn_actor(ClassName, Selector, Args, Timeout);
in_caller_declined(ClassName, Selector, Args, Timeout, dispatch, Verdict) ->
    class_send_dispatch(ClassName, Selector, Args, Timeout, Verdict);
in_caller_declined(_ClassName, _Selector, _Args, _Timeout, Otherwise, _Verdict) ->
    Otherwise().

-doc """
ADR 0142 §1-§2 (BT-4300): may the caller run `Selector` sent to the class
`ClassName` itself? `{owner, ClassName, Tag, Module, DefiningClass,
DefiningModule, FunName}` when all of these hold, else `decline` (take
`class_send_dispatch/5`):

- `class_method_owner/2` (memoised) resolves the defining class: the
  selector is not process-bound (the generated list, ADR 0153 §5) and a class
  method answers it;
- the runtime is ready (`beamtalk_class_shadow_flags:is_ready/0`);
- it is not the start of a supervisor, which `class_object_send/4` answers.

An ADR 0084 runtime fun does not decline (ADR 0153 §5, BT-5161):
`in_caller_or/6` applies it from the fun store, for the receiving class's
own methods as for an ancestor's. "Not shadowed" is a condition of the static
call keys only, checked by `beamtalk_class_shadow_flags:static_call_target/4`
on top of this answer.

The memo stays consistent with class-metadata writes through the derived-fact
cache's generation counter (`beamtalk_class_derived_cache`): an answer derived
before a write is never served after the write's invalidation. Nothing here
relies on a derived flag having been erased. As for every metadata-driven path,
a hot reload's new code is current a moment before the registrar publishes
the new metadata.

Exported for `beamtalk_class_shadow_flags:static_call_target/4` (BT-4316),
which installs a static call key only while this answer names the call
site's own class, module and function and nothing shadows that function.
""".
-spec in_caller_owner(class_name(), selector()) -> owner() | decline.
in_caller_owner(ClassName, Selector) when ?IS_SUPERVISOR_START(Selector) ->
    %% The dynamic send starts a supervisor before it asks the memo (BT-6690).
    case supervisor_start_target(ClassName) of
        {ok, _Module} -> decline;
        error -> in_caller_memo_owner(ClassName, Selector)
    end;
in_caller_owner(ClassName, Selector) ->
    in_caller_memo_owner(ClassName, Selector).

-spec in_caller_memo_owner(class_name(), selector()) -> owner() | decline.
in_caller_memo_owner(ClassName, Selector) ->
    %% Readiness only, never the derived flag (BT-5267): this runs under a tag
    %% lock in `static_call_ref/4`, and must take no lock itself.
    case class_method_owner(ClassName, Selector) of
        {owner, ClassName, Tag, Module, DefiningClass, DefiningModule, FunName, _DefiningTag} ->
            case beamtalk_class_shadow_flags:is_ready() of
                true -> {owner, ClassName, Tag, Module, DefiningClass, DefiningModule, FunName};
                false -> decline
            end;
        _Declined ->
            decline
    end.

-doc """
The class-method owner memo, `[ClassName | Selector]` in
`beamtalk_class_derived_cache` (ADR 0142 §2, the BT-4109 `resolve_owner`
pattern of `beamtalk_dispatch`). Keyed by the class name (ADR 0167 §2): every write that
gives the name to another class, or takes it away, is a metadata write, which flushes the
cache. The key has no leading tag (BT-5267): it is built and copied out of ETS on every
send, and an improper list, the smallest pair there is, collides with no other key.

Derived by the one class-side walk, `find_class_side_method/3`: at the receiving class and each ancestor, a
the class's methods from its published selector list, which includes ADR 0084
runtime funs, so a runtime fun at an ancestor counts as that ancestor's method
(and is applied from the fun store by `apply_class_method_body/7`).

`decline` is memoised too (process-bound selector, no class method in the
chain or a fact unpublished): the next metadata
write flushes it. A class with no metadata row is never memoised. Every input is a class-metadata row field whose
writers invalidate the cache after the write lands: `publish/3` and `publish_update/2` (selectors, superclass,
module, process-bound selectors).

""".
-spec class_method_owner(class_name(), selector()) -> verdict().
class_method_owner(ClassName, Selector) ->
    %% BT-5987: `fetch_cold/2` keeps this send path's read budget at the
    %% generation plus the definer's flag (BT-5267).
    beamtalk_class_derived_cache:fetch_cold(
        [ClassName | Selector],
        fun() -> compute_class_method_owner(ClassName, Selector) end
    ).

-spec raise_class_loading(class_name(), selector(), timeout()) -> no_return().
raise_class_loading(ClassName, Selector, Timeout) ->
    Error = beamtalk_error:new(
        timeout, ClassName, Selector, <<"Send the message again once the class has loaded">>
    ),
    Message = beamtalk_error:format_text("~ts is still loading after ~tp ms", [ClassName, Timeout]),
    beamtalk_error:raise(beamtalk_error:with_message(Error, Message)).

-spec compute_class_method_owner(class_name(), selector()) ->
    {cache | nocache, verdict()}.
compute_class_method_owner(ClassName, Selector) ->
    case process_bound_selectors(ClassName) of
        {ok, ProcessBound} ->
            {cache, derive_class_method_owner(ClassName, Selector, ProcessBound)};
        unknown ->
            %% No generated list: every selector is process-bound (ADR 0142
            %% §1 rule 3). Cached only while the class has a row, whose later
            %% publication of the list flushes it.
            case beamtalk_class_metadata:lookup_methods(ClassName) of
                {ok, _, _} -> {cache, derive_class_method_owner(ClassName, Selector, all)};
                not_found -> {nocache, decline}
            end
    end.

-doc """
The process-bound selector list (ADR 0142 §1 rule 3) a class's sends are
routed by. A compiled class publishes its own generated list. A module-less
class (`beamtalk_class_metadata:is_module_less/1`: built at run time by
`ClassBuilder`) has no generated module and so no list of its own: it answers with
the union of the lists its ancestors published, so its ADR 0084 runtime funs
run in the caller like any other class method (ADR 0153 §5, BT-5161). The
union, not the nearest ancestor's list: a list may leave out a selector only
for its own class (BT-4475's own-class `new:` exemption is not inherited), so
any ancestor naming a selector keeps it process-bound. `unknown` when no
ancestor published one. A class with a module that published nothing (one
compiled before the list existed) stays `unknown`. Reads metadata rows only;
every row write flushes the memo built from it (`beamtalk_class_derived_cache`
invalidates globally, so an ancestor's write is seen).
""".
-spec process_bound_selectors(class_name()) -> {ok, [selector()]} | unknown.
process_bound_selectors(ClassName) ->
    case beamtalk_class_metadata:lookup_process_bound_selectors(ClassName) of
        {ok, _} = Found ->
            Found;
        unknown ->
            case beamtalk_class_metadata:is_module_less(ClassName) of
                true -> ancestors_process_bound_selectors(ClassName, [ClassName], []);
                false -> unknown
            end
    end.

%% The union of the process-bound lists `ClassName`'s ancestors published
%% (see `process_bound_selectors/1`), `unknown` when none did. `Seen` guards
%% the walk against a malformed (cyclic) chain.
-spec ancestors_process_bound_selectors(class_name(), [class_name()], [[selector()]]) ->
    {ok, [selector()]} | unknown.
ancestors_process_bound_selectors(ClassName, Seen, Acc) ->
    case beamtalk_class_metadata:lookup_superclass(ClassName) of
        {ok, Superclass} when is_atom(Superclass), Superclass =/= none ->
            case lists:member(Superclass, Seen) of
                true ->
                    union_or_unknown(Acc);
                false ->
                    Acc1 =
                        case beamtalk_class_metadata:lookup_process_bound_selectors(Superclass) of
                            {ok, Selectors} -> [Selectors | Acc];
                            unknown -> Acc
                        end,
                    ancestors_process_bound_selectors(Superclass, [Superclass | Seen], Acc1)
            end;
        _ ->
            union_or_unknown(Acc)
    end.

-spec union_or_unknown([[selector()]]) -> {ok, [selector()]} | unknown.
union_or_unknown([]) -> unknown;
union_or_unknown(Lists) -> {ok, lists:usort(lists:append(Lists))}.

-spec derive_class_method_owner(class_name(), selector(), [selector()] | all) ->
    verdict().
derive_class_method_owner(ClassName, Selector, ProcessBound) ->
    %% One walk answers every verdict (BT-6237): who defines the selector,
    %% then whether that definer's method may run in the caller.
    case find_class_side_method_from_class(Selector, ClassName) of
        {method, 'TestCase' = DefiningClass, DefiningModule} ->
            case is_test_execution_selector(Selector) of
                %% Before the list is asked: a class an older build compiled still
                %% names the run selectors in its own.
                true ->
                    {test_run, ClassName};
                false ->
                    method_verdict(
                        ClassName, Selector, ProcessBound, DefiningClass, DefiningModule
                    )
            end;
        {method, 'Actor', _} when Selector =:= 'spawnAs:'; Selector =:= 'spawnWith:as:' ->
            %% Not asked of the list either, for the same reason.
            {named_spawn, ClassName};
        {method, DefiningClass, DefiningModule} ->
            method_verdict(ClassName, Selector, ProcessBound, DefiningClass, DefiningModule);
        not_found ->
            %% No class in the chain defines it: only the `Class` chain answers
            %% (BT-4073). A class with no metadata row yet is still registering, so
            %% nothing is settled about it.
            case beamtalk_class_metadata:lookup_methods(ClassName) of
                {ok, _Module, _Selectors} -> {class_chain, ClassName};
                not_found -> decline
            end
    end.

-spec method_verdict(class_name(), selector(), [selector()] | all, class_name(), module()) ->
    verdict().
method_verdict(ClassName, Selector, ProcessBound, DefiningClass, DefiningModule) ->
    case ProcessBound =:= all orelse lists:member(Selector, ProcessBound) of
        true -> decline;
        false -> owner_of(ClassName, DefiningClass, DefiningModule, Selector)
    end.

-spec owner_of(class_name(), class_name(), module(), selector()) -> verdict().
owner_of(ClassName, DefiningClass, DefiningModule, Selector) ->
    case beamtalk_class_metadata:lookup_module(ClassName) of
        {ok, Module} ->
            {owner, ClassName, receiver_tag(ClassName), Module, DefiningClass, DefiningModule,
                class_method_fun_name(Selector), receiver_tag(DefiningClass)};
        not_found ->
            decline
    end.

-doc """
Resolve a dynamic `new`/`new:` send to a direct module call, if eligible.

ADR 0170 §2: eligible when the class is not abstract and the look-up of the selector
(`constructor_answer/2`) ends at no user's method, or, for `new`, at the class's own compiled
`class new` that the compiler proved may run in the caller (the `new` entry of the
`direct_constructors` that the module publishes). Per send,
`beamtalk_class_shadow_flags:direct_call_ok/2` must hold (the class has no ADR 0084 runtime
fun; BT-4409) and the module must export `new` at the right arity (`new/0` for `new`, `new/1`
for `new:` with a map argument). A non-map `new:` argument is never eligible: the constructor
route raises the `new: expects a Dictionary argument` error, or what an unconstructible class
raises.

The look-up is made at run time, so a class that is reloaded with a constructor is honoured by
its loaded subclasses without compiling them again, and dropping it brings the direct call back.

The class's tag and module (or the decline) are memoised per class name and
selector in `beamtalk_class_derived_cache` (`{direct_constructor, ClassName,
Selector}`), flushed by every class-metadata write; `direct_call_ok/2` (one
`persistent_term` read) and the export check run on every send. The export
check only sees loaded code, so a class whose module nobody has touched yet
takes the constructor route once (which loads it) before going direct.

`beamtalk_class_shadow_flags:static_call_target/4` installs a static `new`
call key only while this answers `{ok, Module}` for the call site's module
(BT-4409): one rule for both paths.
""".
-spec lookup_direct_constructor(class_name(), selector(), list()) ->
    {ok, module()} | error.
lookup_direct_constructor(ClassName, new, []) ->
    lookup_direct_constructor_module(ClassName, new, 0);
lookup_direct_constructor(ClassName, 'new:', [Map]) when is_map(Map) ->
    lookup_direct_constructor_module(ClassName, 'new:', 1);
lookup_direct_constructor(_ClassName, _Selector, _Args) ->
    error.

-spec lookup_direct_constructor_module(class_name(), selector(), arity()) ->
    {ok, module()} | error.
lookup_direct_constructor_module(ClassName, Selector, Arity) ->
    case direct_constructor_owner(ClassName, Selector) of
        {ok, Tag, Module} ->
            case
                beamtalk_class_shadow_flags:direct_call_ok(Tag, ClassName) andalso
                    erlang:function_exported(Module, new, Arity)
            of
                true -> {ok, Module};
                false -> error
            end;
        error ->
            error
    end.

%% The memoised part of `lookup_direct_constructor/3` (see its doc).
-spec direct_constructor_owner(class_name(), selector()) -> {ok, atom(), module()} | error.
direct_constructor_owner(ClassName, Selector) ->
    beamtalk_class_derived_cache:fetch(
        {direct_constructor, ClassName, Selector},
        fun() -> compute_direct_constructor_owner(ClassName, Selector) end
    ).

-spec compute_direct_constructor_owner(class_name(), selector()) ->
    {cache | nocache, {ok, atom(), module()} | error}.
compute_direct_constructor_owner(ClassName, Selector) ->
    %% Remembered only for a class that is there, so sends to arbitrary names cannot grow
    %% the cache.
    case beamtalk_class_metadata:is_published(ClassName) of
        true -> {cache, direct_constructor_owner_of(ClassName, Selector)};
        false -> {nocache, error}
    end.

-spec direct_constructor_owner_of(class_name(), selector()) -> {ok, atom(), module()} | error.
direct_constructor_owner_of(ClassName, Selector) ->
    maybe
        {ok, Module} ?= beamtalk_class_metadata:lookup_module(ClassName),
        {ok, false} ?= beamtalk_class_metadata:lookup_is_abstract(ClassName),
        true ?= builds_directly(Selector, ClassName),
        {ok, receiver_tag(ClassName), Module}
    else
        _ -> error
    end.

-spec builds_directly(selector(), class_name()) -> boolean().
builds_directly(new, ClassName) ->
    case constructor_answer(ClassName, new) of
        allocator -> true;
        own -> beamtalk_class_metadata:lookup_direct_constructor(ClassName, new) =/= error;
        user -> false
    end;
builds_directly('new:', ClassName) ->
    %% The generated `new/1` merges into what `new/0` answers. For a class with a `class new`
    %% of its own that need not be a map (`Reference`). One that it inherits is not in its `new/0`.
    constructor_answer(ClassName, 'new:') =:= allocator andalso
        constructor_answer(ClassName, new) =/= own.

-doc """
What `new` or `new:` sent to the class runs (ADR 0170 §1), by the one class-side look-up
(`find_class_side_method_from_class/2`). Every route of a constructor asks this: the direct
call, the constructor owner, and `self new`.

- `user`: a method that a user wrote, own or inherited, compiled, an extension or a run-time
  fun. It runs like any class method.
- `own`: the class's own compiled `class new`. Its module's `new/0` calls it.
- `allocator`: no user's method. The look-up ends at `Value`'s, or at `Actor`'s `new`, which is
  what the module's generated `new/0` or `new/1` does, or at nothing. `Actor`'s `new:` counts as
  a user's: it runs, and refuses.

The class that has the method says whether it is a user's (`defines_user_class_new0` and
`defines_user_class_new1`, which the compiler publishes); a class that says nothing has a
user's method.

Read from the class rows each time, never remembered here. A write lands in the row a moment
before the remembered answers go. The constructor route reads the class's module from the row
first: with an older answer it could build a plain instance of a class that has just begun to
inherit a constructor. The direct call and `self new` remember a verdict of their own.
""".
-spec constructor_answer(class_name(), selector()) -> allocator | own | user.
constructor_answer(ClassName, Selector) ->
    case find_class_side_method_from_class(Selector, ClassName) of
        not_found ->
            allocator;
        {method, DefiningClass, _Module} ->
            IsFun =
                beamtalk_class_metadata:lookup_class_method_fun(DefiningClass, Selector) =/= error,
            case IsFun orelse defines_user_constructor(DefiningClass, Selector) of
                false -> allocator;
                true when not IsFun, DefiningClass =:= ClassName, Selector =:= new -> own;
                true -> user
            end
    end.

-spec defines_user_constructor(class_name(), selector()) -> boolean().
defines_user_constructor(ClassName, new) ->
    beamtalk_class_metadata:lookup_defines_user_class_new0(ClassName) =/= false;
defines_user_constructor(ClassName, 'new:') ->
    beamtalk_class_metadata:lookup_defines_user_class_new1(ClassName) =/= false.

-doc """
A class-side `super` send (BT-4001): `super Selector` in a class method (or
ClassBuilder class-method fun) of `ClassName`.

The lookup starts at `ClassName`'s superclass and never consults
`ClassName` itself, so its own class methods are not reached: a class method
that sends `super peek:` runs the superclass's method instead of recursing
into itself.

`ClassSelf` is the live receiver (the calling method's own `ClassSelf`), so
the found method runs with the receiver's real reference, and nothing is
looked up to rebuild it (BT-4301). Returns the plain result (ADR 0130 §3).
When no ancestor defines `Selector`, the class-object protocol answers
(`class_self_protocol_fallthrough/4`, BT-4252), else a structured
`does_not_understand` is raised.
""".
-spec class_super_dispatch(class_name(), selector(), list(), beamtalk_class_object:class_object()) ->
    term() | no_return().
class_super_dispatch(ClassName, Selector, Args, ClassSelf) when
    ?IS_CLASS_OBJECT(ClassSelf),
    is_list(Args)
->
    case class_super_method(ClassName, Selector) of
        {super_owner, DefiningClass, DefiningModule, FunName, DefiningTag} ->
            Body =
                case beamtalk_class_shadow_flags:body_route(DefiningTag, DefiningClass) of
                    compiled -> compiled;
                    _ -> class_method_body(DefiningClass, Selector)
                end,
            beamtalk_class_dispatch_self:unwrap_self_dispatch_outcome(
                ClassName,
                Selector,
                apply_class_method_body(
                    Body,
                    ClassSelf,
                    Args,
                    ClassName,
                    DefiningClass,
                    DefiningModule,
                    Selector,
                    FunName
                )
            );
        Found ->
            class_side_dispatch_found(ClassName, Selector, Args, Found, ClassSelf, false)
    end.

%% The method a class-side `super Selector` in `ClassName` reaches, remembered under
%% `{class_super, ClassName, Selector}` in `beamtalk_class_derived_cache` (BT-7055), like the
%% owner of an instance-side `super` (`beamtalk_dispatch:super_target/2`). The walk reads rows
%% only, and every row write flushes the cache, so a method that is added, removed or redefined
%% anywhere in the chain is seen by the next send. Which body runs is asked per send
%% (`body_route/2` and the call into the module), so new code of a module needs no flush.
%% The warm read is inline: a hit makes no call and builds no fun.
-spec class_super_method(class_name(), selector()) -> super_owner() | class_side_found().
class_super_method(ClassName, Selector) ->
    ?DERIVED_CACHE_WARM(
        {class_super, ClassName, Selector}, Found, Found, fetch_class_super(ClassName, Selector)
    ).

-spec fetch_class_super(class_name(), selector()) -> super_owner() | class_side_found().
fetch_class_super(ClassName, Selector) ->
    beamtalk_class_derived_cache:fetch(
        {class_super, ClassName, Selector},
        fun() ->
            case find_class_super_method(Selector, ClassName) of
                {method, DefiningClass, DefiningModule} = Found ->
                    {cache,
                        case is_test_run(DefiningClass, Selector) of
                            true ->
                                Found;
                            false ->
                                {super_owner, DefiningClass, DefiningModule,
                                    class_method_fun_name(Selector), receiver_tag(DefiningClass)}
                        end};
                %% Hits only, as for `super_owner`: a miss goes on to the `Class` protocol,
                %% which costs far more than the walk.
                not_found ->
                    {nocache, not_found}
            end
        end
    ).

-doc """
Apply what a class-side chain walk found (`find_class_side_method/3`) for a
self-send, a builder self-send or a `super` send: a class method through
`class_self_dispatch_chain/5`, and `not_found` falls through to the class-object
protocol there.
""".
-spec class_side_dispatch_found(
    class_name(), selector(), list(), class_side_found(), beamtalk_class_object:class_object()
) -> term() | no_return().
class_side_dispatch_found(ClassName, Selector, Args, Found, ClassSelf) ->
    class_side_dispatch_found(ClassName, Selector, Args, Found, ClassSelf, true).

-doc """
`class_side_dispatch_found/5` with `Forward` (BT-5270), see
`beamtalk_class_dispatch_self:class_self_dispatch_chain/6`.
""".
-spec class_side_dispatch_found(
    class_name(),
    selector(),
    list(),
    class_side_found(),
    beamtalk_class_object:class_object(),
    boolean()
) -> term() | no_return().
class_side_dispatch_found(ClassName, Selector, Args, {method, Owner, Module}, ClassSelf, Forward) ->
    beamtalk_class_dispatch_self:class_self_dispatch_chain(
        ClassName, Selector, Args, {ok, Owner, Module}, ClassSelf, Forward
    );
class_side_dispatch_found(ClassName, Selector, Args, not_found, ClassSelf, Forward) ->
    beamtalk_class_dispatch_self:class_self_dispatch_chain(
        ClassName, Selector, Args, not_found, ClassSelf, Forward
    ).

-doc """
The ancestor a class-side `super Selector` from `ClassName` resolves to: the
class-side chain walk (`find_class_side_method/3`) from `ClassName`'s
superclass.
""".
-spec find_class_super_method(selector(), class_name()) -> class_side_found().
find_class_super_method(Selector, ClassName) ->
    find_class_side_method(Selector, superclass_from_ets(ClassName), ClassName).

-doc "Whether a supervisor class answers `Selector` by starting its tree.".
-spec is_supervisor_start(selector()) -> boolean().
is_supervisor_start(Selector) -> ?IS_SUPERVISOR_START(Selector).

-doc """
The class-side chain walk from `ClassName` itself: what an external
send, a class-side self-send and `respondsTo:` of `Selector` to `ClassName`
resolve to (`find_class_side_method/3`).
""".
-spec find_class_side_method_from_class(selector(), class_name()) -> class_side_found().
find_class_side_method_from_class(Selector, ClassName) ->
    find_class_side_method(Selector, ClassName, ClassName).

-doc """
The one class-side method lookup, walked from `StartName` up the superclass
chain: `{method, Class, Module}` for the first class whose published selector
list (compiled class methods, or ADR 0084 runtime funs) has `Selector`, else
`not_found`. A class without a row yet (`beamtalk_class_metadata:is_published/1`) ends the walk as a
missing class does.

Shared by every class-side lookup: the external send
(`run_class_method/3`), the in-caller owner memo
(`derive_class_method_owner/3`), the class-side self-send
(`class_self_send/3`, `class_self_dispatch_local/4`), `super`
(`class_super_dispatch/4`, from the superclass), `local_call/3`
(`find_class_method_from_class/2`) and `respondsTo:`
(`class_understands_class_selector/2`). `ClassName` names the receiving class
in the cycle warning.
""".
-spec find_class_side_method(selector(), class_name() | none, class_name()) ->
    class_side_found().
find_class_side_method(Selector, StartName, ClassName) ->
    %% Asked once for the walk, not at every class that lacks the selector.
    HasTwoNames = has_two_names(Selector),
    StepFun = fun(AncestorName, _Depth) ->
        case beamtalk_class_metadata:lookup_methods(AncestorName) of
            {ok, AncestorModule, Selectors} ->
                IsHere =
                    lists:member(Selector, Selectors) orelse
                        (HasTwoNames andalso find_twin(Selector, Selectors) =/= error),
                case IsHere of
                    true -> {found, {method, AncestorName, AncestorModule}};
                    false -> {next, superclass_from_ets(AncestorName)}
                end;
            not_found ->
                not_found
        end
    end,
    case
        beamtalk_hierarchy:walk_or_warn(
            StartName, StepFun, find_class_side_method, #{start => ClassName}
        )
    of
        {found, Found} -> Found;
        not_found -> not_found;
        {cycle, _} -> not_found
    end.

%% The class-side *key* the shadow flags and static-call keys use
%% (`beamtalk_class_registry:class_object_tag/1`); never a receiver test.
-spec receiver_tag(class_name()) -> atom().
receiver_tag(ClassName) ->
    beamtalk_class_registry:class_object_tag(ClassName).

-doc """
Virtual class-side self-send (BT-3666): `self Selector` from inside a class
method, when the selector is not bound statically to a direct call.

`ClassSelf` is the calling method's own `ClassSelf`, the receiving class's
reference, passed as is.

Walks the class side from the receiving class itself
(`find_class_side_method/3`) and applies the found
`DefiningModule:class_<Selector>` (or runtime class-method fun) in the
caller's process via `apply_class_method_in_context/6`.

The receiving class is the class named by `ClassSelf`, which for an inherited
class method is a subclass of the class whose code is running. Starting at
that class means an override of `Selector` (or a subclass-only implementation
of a template-method hook) is found before the inherited definition, exactly
as an instance-side self-send resolves. A class-side `super`, builder or
compiled, uses `class_super_dispatch/4` instead, which never consults the
receiving class itself.

Returns the plain result (ADR 0130 §3). When no class in the chain defines
`Selector`, the class-object protocol answers
(`self name`, `self superclass`: `class_self_protocol_fallthrough/4`,
BT-4252), else a structured `does_not_understand` is raised.
""".
-spec class_self_send(beamtalk_class_object:class_object(), selector(), list()) ->
    term() | no_return().
class_self_send(ClassSelf, Selector, Args) when ?IS_CLASS_OBJECT(ClassSelf) ->
    ClassName = beamtalk_class_object:name(ClassSelf),
    class_side_dispatch_found(
        ClassName, Selector, Args, find_class_side_method_from_class(Selector, ClassName), ClassSelf
    ).

-doc """
Guard for the compiled class-side self-send fast path (BT-3666).

A class-side `self foo` (where the class itself defines `foo`, sealed or not:
BT-4301 retired the unguarded sealed form) compiles to
`case class_self_direct_ok(element(2, ClassSelf), 'Cls class', 'Cls', foo) of
true -> class_foo(ClassSelf, ...) ; false -> class_self_send(ClassSelf, ...)
end`, behind one inline read of the derived key
(`persistent_term:get('Cls class', false)`, ADR 0166 Decision 4,
`beamtalk_class_shadow_flags:derived_key/1`) that answers `true` without calling
this function; this guard is the miss arm (and `TestCase`'s only path), which
installs the key. The direct call is only equivalent to the walk when the receiving class
is exactly the compiling class (`ReceiverName =:= ClassName`: `element(2,
ClassSelf)` is the class name, ADR 0158 D2) AND nothing would
shadow the compiled method that the walk honours: a runtime-installed
class-method fun (ADR 0084, gated by the per-class `has_runtime_class_methods`
flag). The
`TestCase` run-selector guard (`test_spawn`) is preserved by declining.

Costs one `persistent_term` read for the defining-class receiver (BT-3700: a
derived per-class flag in `beamtalk_class_shadow_flags` folds the runtime-fun flag
and readiness; BT-3669/BT-3676 had three reads); a
subclass receiver short-circuits on the first clause. It asks
`shadow_free/2`, which since ADR 0153 answers exactly as `direct_call_ok/2`:
a self-send runs wherever its calling method already runs.
""".
-spec class_self_direct_ok(atom(), atom(), class_name(), selector()) -> boolean().
class_self_direct_ok(ClassName, Tag, ClassName, Selector) ->
    case ClassName =:= 'TestCase' andalso is_test_execution_selector(Selector) of
        true ->
            false;
        false ->
            %% Shadow flags not initialised yet (early bootstrap), or a
            %% shadow present, declines: the walk is always a correct answer.
            %% One persistent_term read of the derived flag (BT-3700).
            beamtalk_class_shadow_flags:shadow_free(Tag, ClassName)
    end;
class_self_direct_ok(_ReceiverName, _ClassTag, _ClassName, _Selector) ->
    false.

-doc """
ADR 0084: Dispatch a class-method self-send that may resolve to the
class's OWN runtime-installed class method.

Class-method funs created by the programmatic `ClassBuilder` are
anonymous funs with no `class_<sel>` module export, so a self-send inside such a
fun cannot use the compiled direct-call path. It routes here instead.

Checks the class's own runtime class-method fun (the retrieval store)
first, and only then walks the class-method chain from `ClassName` itself (its own compiled method,
then inherited ones). Compiled code also reaches it as the fallback of an
explicit own-class reference's guarded direct call (`Base foo` in a `Base`
class method, BT-4301), which binds `foo` to `Base` whatever the receiver.

Returns the raw result; when no definition is found the class-object
protocol answers (`class_self_protocol_fallthrough/4`, BT-4252), else a
structured `does_not_understand` is raised. No `gen_server` hop: the local lookup is the same
ETS read the dispatch hot path already uses.

`ClassSelf` is the calling fun's own `ClassSelf`: the live receiver, which can
be a subclass of `ClassName`, so the found method runs with the receiver's
real reference (BT-4301: passed in, not rebuilt
from a tag). Like `class_self_send/3` it starts at `ClassName` itself, so it
is not `super`: a class-side `super` uses `class_super_dispatch/4`.
""".
-spec class_self_dispatch_local(
    class_name(), selector(), list(), beamtalk_class_object:class_object()
) ->
    term() | no_return().
class_self_dispatch_local(ClassName, Selector, Args, ClassSelf) when
    ?IS_CLASS_OBJECT(ClassSelf),
    is_list(Args)
->
    beamtalk_class_dispatch_self:class_self_dispatch_local(ClassName, Selector, Args, ClassSelf).

-doc """
ADR 0166 §6a: what every compiled class module's
`'$handle_undefined_function'/2` calls with its own `Module` and `ClassName`.
A call to a `class_<sel>` the module no longer exports (a reload removed the
class method while older code still self-sends it) becomes the class-side send
it stood for; anything else raises `undef` as before. See
`beamtalk_class_dispatch_self:undefined_class_function/4`.
""".
-spec undefined_class_function(module(), class_name(), atom(), list()) -> term() | no_return().
undefined_class_function(Module, ClassName, FunName, Args) ->
    beamtalk_class_dispatch_self:undefined_class_function(Module, ClassName, FunName, Args).

-doc """
Dispatch a class method call (the main logic for the catch-all clause).

`Verdict` is the class-method memo's answer:

- `{class_chain, ClassName}` (BT-4073): no local or inherited class method and no
  runtime-installed class-method fun has the selector, so the `Class`/`Behaviour` method runs;
- `{test_run, _}` runs the tests and `{named_spawn, _}` starts the actor (ADR 0167 §3);
- anything else settles nothing yet: a constructor goes to `construct/4`, and any other
  selector to `settled_send/4`.
""".
-spec class_send_dispatch(class_name(), selector(), list(), call_timeout(), verdict()) -> term().
class_send_dispatch(ClassName, Selector, Args, _Timeout, {class_chain, _}) ->
    class_chain_send(ClassName, Selector, Args);
class_send_dispatch(ClassName, Selector, Args, Timeout, {test_run, _}) ->
    class_reply(beamtalk_class_dispatch_caller:run_tests(ClassName, Selector, Args, Timeout));
class_send_dispatch(ClassName, Selector, Args, Timeout, {named_spawn, _}) ->
    beamtalk_class_dispatch_caller:spawn_actor(ClassName, Selector, Args, Timeout);
class_send_dispatch(ClassName, Selector, Args, Timeout, _Verdict) ->
    case beamtalk_class_constructor:is_constructor(Selector) of
        true ->
            %% `startLink` and `startLink:` (`new` and `new:` have their own clauses of
            %% `class_send_plain/4`): not proven to create nothing, so the class's
            %% constructor owner runs them (ADR 0167 §4).
            class_method_result(
                ClassName,
                Selector,
                Args,
                beamtalk_class_dispatch_caller:construct(
                    ClassName, Selector, Args, Timeout
                )
            );
        false ->
            settled_send(ClassName, Selector, Args, Timeout)
    end.

%% A send that the memo did not settle: no class has the name, its module is still loading, or
%% the runtime is not up. A class method runs here once its module's code is loaded.
-spec settled_send(class_name(), selector(), list(), call_timeout()) -> term().
settled_send(ClassName, Selector, Args, Timeout) ->
    case class_method_owner(ClassName, Selector) of
        {Route, _} = Verdict when
            Route =:= class_chain; Route =:= test_run; Route =:= named_spawn
        ->
            %% The class was defined since the memo was asked.
            class_send_dispatch(ClassName, Selector, Args, Timeout, Verdict);
        _OwnerOrDecline ->
            class_method_result(
                ClassName,
                Selector,
                Args,
                beamtalk_class_dispatch_caller:run_method(ClassName, Selector, Args, Timeout)
            )
    end.

-doc """
Run a class-object send through the `Class` chain in the caller
(`try_class_chain_fallthrough/3`), raising `does_not_understand` on `ClassName`
when the chain does not define `Selector` either.
""".
-spec class_chain_send(class_name(), selector(), list()) -> term().
class_chain_send(ClassName, Selector, Args) ->
    %% ADR 0032 Phase 0: Class objects are instances of 'Class'; fall through to
    %% Class instance methods before raising does_not_understand.
    ClassSelf = beamtalk_class_object:new(ClassName),
    case try_class_chain_fallthrough(ClassSelf, Selector, Args) of
        {ok, Result} ->
            Result;
        not_found ->
            case dnu_forward_owner(ClassName, Selector) of
                {ok, _Owner, _Module} ->
                    %% BT-5270: the class (or a superclass's class side) defines
                    %% `class doesNotUnderstand:args:`; the unknown message goes
                    %% there, as an instance-side unknown message does. Not
                    %% process-bound, so it runs in the caller like any class method.
                    class_object_send(
                        ClassName, 'doesNotUnderstand:args:', [Selector, Args], default
                    );
                none ->
                    Error = class_send_error(ClassName, Selector),
                    %% `class` alone reads like an instance of it was the receiver.
                    beamtalk_error:raise(
                        beamtalk_error:with_details(Error, #{side => class})
                    )
            end
    end.

%% The `does_not_understand` of a class. That of `spawnMonitored` and its variants says which
%% classes can be spawned, as that of `spawn` does (`beamtalk_class_instantiation`).
-spec class_send_error(class_name(), selector()) -> #beamtalk_error{}.
class_send_error(ClassName, Selector) ->
    IsSpawn = lists:member(Selector, [
        spawnMonitored, 'spawnMonitoredWith:', spawnMonitoredAsync, 'spawnMonitoredAsyncWith:'
    ]),
    case IsSpawn andalso beamtalk_supervisor:spawn_kind(ClassName) =:= none of
        true ->
            beamtalk_class_instantiation:not_spawnable_error(ClassName, Selector);
        false ->
            beamtalk_error:new(
                does_not_understand,
                ClassName,
                Selector,
                <<"Class does not understand this message">>
            )
    end.

-doc """
The one does-not-understand override rule (BT-5270): where an unknown `Selector`
sent to `ClassName` is forwarded, `{ok, DefiningClass, Module}` of the class
side `doesNotUnderstand:args:` that answers it (on the class itself or a
superclass's class side), else `none` (raise the structured
`does_not_understand`). Never forwards the override's own selector, so a missing
override cannot recurse. Reads the class-method tables only, so the
instance-side default on `ProtoObject` (which `Class` inherits) is not an
override. Used by the external send (`class_chain_send/4`) and the class-side
self-send (`beamtalk_class_dispatch_self:class_self_unknown/5`).
""".
-spec dnu_forward_owner(class_name(), selector()) -> {ok, class_name(), module()} | none.
dnu_forward_owner(_ClassName, 'doesNotUnderstand:args:') ->
    none;
dnu_forward_owner(ClassName, _Selector) ->
    case find_class_side_method_from_class('doesNotUnderstand:args:', ClassName) of
        {method, Owner, Module} -> {ok, Owner, Module};
        not_found -> none
    end.

-doc """
Does the class side of `ClassName` define `doesNotUnderstand:args:` (BT-5270),
on the class itself or a superclass's class side?
""".
-spec class_dnu_override(class_name()) -> boolean().
class_dnu_override(ClassName) ->
    find_class_side_method_from_class('doesNotUnderstand:args:', ClassName) =/= not_found.

%% The class exists but its constructor owner could not run this send (`Reason`, in the
%% details). Not `class_not_found`, which is kept for a class that is gone.
-spec raise_class_unavailable(
    class_name(),
    selector(),
    {constructor_owner, term()} | {constructor_owner_not_started, term()}
) ->
    no_return().
raise_class_unavailable(ClassName, Selector, Reason) ->
    Message =
        case Reason of
            {constructor_owner, _} ->
                <<"The process that runs the class's constructors ended before it answered; the constructor may have run">>;
            {constructor_owner_not_started, noproc} ->
                <<"The process that runs the class's constructors could not be started (the runtime is not up, or is stopping); the constructor did not run">>;
            {constructor_owner_not_started, Why} ->
                beamtalk_error:format_text(
                    "The process that runs the class's constructors could not be started (~tp); the constructor did not run",
                    [Why]
                )
        end,
    Error0 = beamtalk_error:with_message(
        beamtalk_error:new(class_unavailable, ClassName, Selector), Message
    ),
    beamtalk_error:raise(beamtalk_error:with_details(Error0, #{reason => Reason})).

%% Raise `class_not_found` when a removal has taken `ClassName` since `Generation` was read. One
%% that is running is waited for (BT-6499): the class still has its row until the removal
%% returns, and one that is given up leaves the class there (BT-6713). A removal that is still
%% running after the wait counts as done.
-spec require_not_removed(class_name(), integer(), selector()) -> ok.
require_not_removed(ClassName, Generation, Selector) ->
    case beamtalk_class_removal:changed_since(ClassName, Generation) of
        true ->
            _ = beamtalk_class_registry:await_removal(ClassName),
            case
                beamtalk_class_removal:removed_since(ClassName, Generation) orelse
                    beamtalk_class_removal:in_progress(ClassName)
            of
                true -> raise_class_gone(ClassName, Selector);
                false -> ok
            end;
        false ->
            ok
    end.

-spec raise_class_gone(class_name(), selector()) -> no_return().
raise_class_gone(ClassName, Selector) ->
    beamtalk_error:raise(no_class_error(ClassName, Selector)).

-doc """
The `class_not_found` of a send to `Name`, or of a message that takes the class `Name` as an
argument (`Selector` is then `undefined`), when no class has the name. When the class was
renamed, the hint and the details (`renamed_to`) give its name now. When its module was refused
at load, the hint says why.
""".
-spec no_class_error(atom(), selector() | undefined) -> #beamtalk_error{}.
no_class_error(Name, Selector) ->
    Error = beamtalk_error:new(class_not_found, Name, Selector),
    case beamtalk_class_registry:current_name(Name) of
        {ok, NewName} when NewName =/= Name ->
            beamtalk_error:with_details(
                beamtalk_error:with_hint(
                    Error, beamtalk_error:format_text("~ts was renamed to ~ts", [Name, NewName])
                ),
                #{renamed_to => NewName}
            );
        _ ->
            beamtalk_error:with_hint(
                Error,
                no_class_hint(
                    Name,
                    <<"No class has this name: it was removed, or it is not loaded on this node">>
                )
            )
    end.

-doc """
The error behind an `undef` with this stacktrace when a compiled send called the module of a class
that isn't there (BT-7120): the `class_not_found` that a send which looks the class up raises.
A class can also have lost its code only; the hint then says so. `none` for every other `undef`:
the module is there, or it was no class method.
""".
-spec missing_class_error(term()) -> {ok, #beamtalk_error{}} | none.
missing_class_error([{Module, FunName, [ClassSelf | _], _} | _]) when
    is_atom(Module), ?IS_CLASS_OBJECT(ClassSelf)
->
    Name = beamtalk_class_object:name(ClassSelf),
    case atom_to_binary(FunName) of
        <<"class_", Selector/binary>> ->
            case {erlang:module_loaded(Module), beamtalk_class_registry:class_exists(Name)} of
                {true, _} ->
                    none;
                {false, false} ->
                    {ok, no_class_error(Name, binary_to_atom(Selector))};
                {false, true} ->
                    Hint = module_not_loaded_hint(Name, Name, Module),
                    {ok, beamtalk_error:new(class_not_found, Name, binary_to_atom(Selector), Hint)}
            end;
        _ ->
            none
    end;
missing_class_error(_Stacktrace) ->
    none.

-doc """
Raise `class_not_found` for a class name that is written in the source and that no class has: at
the REPL prompt, or as the filter of an `on:do:`. Compiled code calls this. The hint says how to
define the class, or, when its module was refused at load, why.
""".
-spec raise_undefined_class(atom()) -> no_return().
raise_undefined_class(Name) ->
    Define = beamtalk_error:format_text("Define ~ts with: Object subclass: ~ts", [Name, Name]),
    beamtalk_error:raise(
        beamtalk_error:with_hint(
            beamtalk_error:new(class_not_found, Name), no_class_hint(Name, Define)
        )
    ).

-doc """
Raises `class_not_found` for `Package@Name` when the loaded class `Name` is not `Package`'s
(BT-7121). A node has one class per name, so a send to the bare name would reach the other
package's class.
""".
-spec require_class_of_package(binary(), atom(), atom()) -> ok.
require_class_of_package(Package, Name, Selector) ->
    case is_class_of_package(Name, Package) of
        true ->
            ok;
        false ->
            NotFound = beamtalk_error:format_text("Class '~ts@~ts' not found", [Package, Name]),
            Message =
                case Selector of
                    undefined ->
                        NotFound;
                    _ ->
                        beamtalk_error:format_text(
                            "~ts (while resolving '~ts')", [NotFound, Selector]
                        )
                end,
            Hint = beamtalk_error:format_text(
                "The loaded class ~ts is not from package '~ts'", [Name, Package]
            ),
            Error = beamtalk_error:with_message(
                beamtalk_error:new(class_not_found, Name, Selector), Message
            ),
            beamtalk_error:raise(beamtalk_error:with_hint(Error, Hint))
    end.

-doc """
Whether the class `Name` is `Package`'s.

A class whose module names no package was typed at the prompt or redefined with `ClassBuilder`: it
is the root package's, or that of the package whose class it replaced. A dependency's protocol
that is redefined at the prompt counts as the root package's. A name no class has is left to the
send or reference that follows, which reports it.
""".
-spec is_class_of_package(atom(), binary()) -> boolean().
is_class_of_package(Name, Package) ->
    case beamtalk_class_metadata:lookup_module(Name) of
        {ok, Module} ->
            %% All protocols share one module, which names no package.
            Defining = beamtalk_protocol_registry:defining_module(Name, Module),
            case beamtalk_module_name:package_of(Defining) of
                undefined ->
                    beamtalk_package:root_package_name() =:= Package orelse
                        lists:member(Name, beamtalk_package:classes(Package));
                Owner ->
                    Owner =:= Package
            end;
        not_found ->
            true
    end.

-doc """
The hint for a class name that no class has: `Otherwise`, unless its module was refused at load
or a release removed the class.
""".
-spec no_class_hint(atom(), binary()) -> term().
no_class_hint(Name, Otherwise) ->
    case beamtalk_class_registry:pending_load_error(Name) of
        {ok, #beamtalk_error{kind = abi_mismatch, message = Message, hint = Hint}} ->
            beamtalk_error:format_text("Its module was refused at load. ~ts. ~ts", [
                beamtalk_error:render_text(Message), beamtalk_error:render_text(Hint)
            ]);
        _ ->
            beamtalk_error:removed_class_hint(Name, Otherwise)
    end.

-doc """
BT-5021: the bound of a constructor or a `spawn` send. Either may start an actor, whose
`initialize` may take up to the initialize timeout and then answers a structured error, so the
default is that timeout plus a margin: the error reaches the caller before its own wait ends.
An explicit timeout is honoured.
""".
-spec instantiation_call_timeout(call_timeout()) -> timeout().
instantiation_call_timeout(default) ->
    beamtalk_actor_start:initialize_timeout() + ?BT_INSTANTIATION_CALL_MARGIN;
instantiation_call_timeout(Timeout) ->
    Timeout.

-doc """
The default bound on the waits of a class send (BT-4556 exposes an override through
`class_send/4`): for a class that is loading, and for a constructor that runs in
the class's constructor owner, which can do arbitrary I/O. Test selectors get 5 minutes
because a full suite can run hundreds of tests sequentially.
""".
-spec class_method_call_timeout(selector()) -> timeout().
class_method_call_timeout(Selector) ->
    case is_test_execution_selector(Selector) of
        true -> 300000;
        false -> 60000
    end.

-doc """
Interpret a class method's reply as the send's result: `{ok, Result}`, `{error, _}` for what
the method raised, or `no_method` when the class side has none, so the `Class` chain answers.
""".
-spec class_method_result(
    class_name(), selector(), list(), {ok, term()} | {error, term()} | no_method
) -> term().
class_method_result(ClassName, Selector, Args, no_method) ->
    class_chain_send(ClassName, Selector, Args);
class_method_result(_ClassName, _Selector, _Args, Reply) ->
    class_reply(Reply).

-doc """
Interpret a class method's reply other than `no_method` (which each
send answers its own way: the `Class` chain for a class send, the `Metaclass`
chain for a metaclass send).
""".
-spec class_reply(term()) -> term().
class_reply({ok, Result}) ->
    %% ADR 0135 §1: no supervisor post-dispatch hook here any more.
    %% `supervise` and the spawn family start in the caller
    %% (`class_send/3` -> `beamtalk_supervisor:class_start/4`), which
    %% runs the instance-side `initialize` itself.
    Result;
class_reply({error, {beamtalk_script_exit, _} = ScriptExit}) ->
    %% ADR 0099 §3: a connected `Program exit: N` raised inside
    %% the dispatched class method surfaces here as an error reply. Re-raise it as the `{beamtalk_script_exit, N}` *throw*
    %% in the caller's (eval/dispatch worker's) process, so that worker
    %% reports the status and ends the session — instead of
    %% unwrap_class_call/1 wrapping it as an ordinary method failure.
    throw(ScriptExit);
class_reply({error, Nlr}) when ?IS_NLR(Nlr) ->
    %% A `^` inside a block that this class method ran on our
    %% behalf. The matching catch frame is ours, also when a constructor owner
    %% ran the method. Re-throw so the enclosing method unwinds; without this the
    %% raw `{'$bt_nlr', ...}` tuple surfaces to user code as an error value.
    %% A metaclass receiver (`SomeClass class class`, which
    %% `beamtalk_behaviour_intrinsics:classClass/1` tags `'Metaclass'`) needs
    %% it for the same reason.
    throw(Nlr);
class_reply(Other) ->
    unwrap_class_call(Other).

-doc """
Send a message to a metaclass object (ADR 0036): `{'$beamtalk_metaclass', Name}`, the
metaclass of the class `Name`, resolved by name as `class_object_send/4` resolves a class
object.

A selector that a class method of `Name` defines, its own or inherited, is the class send
`Name Selector`: `x class class withAll: y` makes the same collection as `x class withAll: y`.
Any other selector is answered by the `Metaclass` chain (`Metaclass`, `Class`, `Behaviour`,
`Object`, `ProtoObject`) with the metaclass object as the receiver.

Both run in the caller, like a class send (ADR 0142, ADR 0167): `beamtalk_class_dispatch_caller`
says which class sends have a route of their own.

`liveName` is answered from the class rows (BT-6291), so a removed class's metaclass answers
`nil`.
""".
-spec metaclass_object_send(class_name(), selector(), list()) -> term().
metaclass_object_send(HeldName, 'liveName', []) ->
    beamtalk_class_object:live_name(beamtalk_class_object:new_meta(HeldName));
metaclass_object_send(ClassName, Selector, Args) ->
    case beamtalk_class_constructor:is_constructor(Selector) of
        true when Selector =:= new; Selector =:= 'new:' ->
            %% A class with no such class method has only the generated constructor, which is
            %% not the metaclass's.
            case
                find_class_side_method_from_class(Selector, ClassName) =:= not_found andalso
                    beamtalk_class_registry:class_exists(ClassName)
            of
                true -> metaclass_chain_send(ClassName, Selector, Args);
                false -> metaclass_construct(ClassName, Selector, Args)
            end;
        true ->
            metaclass_construct(ClassName, Selector, Args);
        false ->
            case class_method_owner(ClassName, Selector) of
                {class_chain, _} -> metaclass_chain_send(ClassName, Selector, Args);
                _ClassMethod -> class_object_send(ClassName, Selector, Args, default)
            end
    end.

-spec metaclass_construct(class_name(), selector(), list()) -> term().
metaclass_construct(ClassName, Selector, Args) ->
    case beamtalk_class_dispatch_caller:construct(ClassName, Selector, Args, default) of
        no_method -> metaclass_chain_send(ClassName, Selector, Args);
        Reply -> class_reply(Reply)
    end.

%% A send that no class method answers: the `Metaclass` chain, or `does_not_understand`.
-spec metaclass_chain_send(class_name(), selector(), list()) -> term().
metaclass_chain_send(ClassName, Selector, Args) ->
    Self = beamtalk_class_object:new_meta(ClassName),
    case beamtalk_dispatch:lookup(Selector, Args, Self, #{}, 'Metaclass') of
        {reply, Result, _NewState} ->
            Result;
        {error, #beamtalk_error{kind = does_not_understand}} ->
            Error = beamtalk_error:new(
                does_not_understand,
                ClassName,
                Selector,
                beamtalk_error:removed_method_hint(
                    'Metaclass', Selector, <<"Metaclass does not understand this message">>
                )
            ),
            beamtalk_error:raise(Error);
        {error, #beamtalk_error{kind = class_not_found}} ->
            %% 'Metaclass' process not registered — graceful fallback.
            Error = beamtalk_error:new(does_not_understand, 'Metaclass', Selector),
            beamtalk_error:raise(Error);
        {error, Error} ->
            %% A real error from a method in the chain. Wrap idempotently.
            beamtalk_exception_handler:reraise(Error)
    end.

-doc """
Read this process's session context (`beamtalk_session_pid` /
`beamtalk_session_id` / `beamtalk_session_meta` / `beamtalk_entry_group_leader`)
for explicit propagation into a class-method call.

ADR 0081: the eval worker seeds these keys
(`beamtalk_repl_shell:seed_session_context/3`). A constructor can run in the
class's constructor owner (ADR 0167 §4), so it needs the caller's context there — including the origin metadata so `Session current kind`
reports the real client surface rather than `unknown`. We read our own keys
cheaply with `get/1` and pass them in the message tuple, avoiding a
`process_info(CallerPid, dictionary)` full-dictionary copy on the receiving
side.

The fourth element is the *entry group leader* — the IO sink a
connected `beamtalk run … --connect` dispatch wants its `Console` output to
reach. It is seeded only by `beamtalk_repl_eval:do_dispatch/5` (the `run-entry`
op) and is `undefined` everywhere else, including ordinary REPL `eval`, so no
other dispatch path changes where its output goes. Carrying it alongside the
session context makes it propagate transitively: a class method that calls
*another* class method re-emits the key it was seeded with, so nested output
keeps streaming to the same client.

Returns `{undefined, undefined, undefined, undefined}` when this process has no
seeded context (the common non-REPL case).
""".
-spec local_session_context() ->
    {pid() | undefined, binary() | undefined, map() | undefined, pid() | undefined}.
local_session_context() ->
    {
        get(beamtalk_session_pid),
        get(beamtalk_session_id),
        session_meta_with_author(),
        get(beamtalk_entry_group_leader)
    }.

%% BT-5842: the session metadata, carrying the session author this process acts
%% for, so a process-bound class method an actor or forked block calls records
%% that author too. A process with session metadata already carries its own.
-spec session_meta_with_author() -> map() | undefined.
session_meta_with_author() ->
    case {beamtalk_refactor_support:session_author(), get(beamtalk_session_meta)} of
        {undefined, Meta} -> Meta;
        %% ADR 0169: a request that may not save. The mark goes along next to the author.
        {{no_save, undefined}, Meta} when is_map(Meta) -> Meta#{may_save => false};
        {{no_save, undefined}, _NoMeta} -> #{may_save => false};
        {{no_save, _}, #{kind := <<"mcp">>} = Meta} -> Meta#{may_save => false};
        {{no_save, Author}, Meta} when is_map(Meta) -> Meta#{author => Author, may_save => false};
        {{no_save, Author}, _NoMeta} -> #{author => Author, may_save => false};
        %% Its kind says already that it is an agent's (ADR 0169).
        {_Author, #{kind := <<"mcp">>} = Meta} -> Meta;
        {Author, Meta} when is_map(Meta) -> Meta#{author => Author};
        {Author, _NoMeta} -> #{author => Author}
    end.

-doc """
Unwrap a class method's reply for use in class_send.

Translates {ok, Value} → Value, {error, Error} → re-raise as exception.
Handles both raw #beamtalk_error{} records and already-wrapped Exception
maps (from raise/1 inside the method). Uses reraise/1 (which wraps
idempotently).
""".
-spec unwrap_class_call(term()) -> term().
unwrap_class_call({ok, Value}) ->
    Value;
unwrap_class_call({error, Error}) ->
    beamtalk_exception_handler:reraise(Error).

-doc """
Run the class method `Selector` of the class `ClassName`, its own or inherited, in the calling process
and answer its reply, `{ok, Result}` or `{error, _}`, or `no_method` when the class side has
none, so nothing ran. Nothing is raised. Never for a `TestCase` run selector, which has a
route of its own (`beamtalk_class_dispatch_caller:run_tests/4`).
""".
-spec run_class_method(selector(), list(), class_name()) ->
    {ok, term()} | {error, term()} | no_method.
run_class_method(Selector, Args, ClassName) ->
    case find_class_side_body(Selector, length(Args), ClassName, not_found) of
        {{method, DefiningClass, DefiningModule}, Body} ->
            outcome_reply(
                apply_class_method_body(
                    Body,
                    beamtalk_class_object:new(ClassName),
                    Args,
                    ClassName,
                    DefiningClass,
                    DefiningModule,
                    Selector,
                    class_method_fun_name(Selector)
                )
            );
        not_found ->
            no_method
    end.

%% The method `run_class_method/3` runs, with its body. The two are read one after the other,
%% and a rename of the defining class, or a removal of the method, can come between them: the
%% body is gone then, and the method is looked up again. `Missing` is the method of the last
%% lookup, which had no body: found again, it is a broken class, and running it says so.
-spec find_class_side_body(selector(), arity(), class_name(), class_side_found()) ->
    not_found | {class_side_found(), {runtime_fun, fun()} | compiled}.
find_class_side_body(Selector, Arity, ClassName, Missing) ->
    case find_class_side_method_from_class(Selector, ClassName) of
        {method, DefiningClass, DefiningModule} = Found ->
            Body = class_method_body(DefiningClass, Selector),
            case Found =:= Missing orelse has_body(Body, DefiningModule, Selector, Arity) of
                true -> {Found, Body};
                false -> find_class_side_body(Selector, Arity, ClassName, Found)
            end;
        not_found ->
            not_found
    end.

-spec has_body({runtime_fun, fun()} | compiled, module(), selector(), arity()) -> boolean().
has_body({runtime_fun, _}, _DefiningModule, _Selector, _Arity) ->
    true;
has_body(compiled, DefiningModule, Selector, Arity) ->
    erlang:function_exported(DefiningModule, class_method_fun_name(Selector), Arity + 1).

-doc """
The reply a class method's outcome becomes (`{ok, Result}` or `{error, _}`),
whatever process ran it: `run_class_method/3` and the in-caller `in_caller_or/7`
(ADR 0142) share it, and `class_method_result/4` interprets it, so a method raises
the same value on either path. A foreign `^`
keeps its `{error, Nlr}` shape so the `?IS_NLR` re-throw in
`class_reply/1` sees it.
""".
-spec outcome_reply(
    {ok, term()}
    | {nlr_relay, term(), list()}
    | {error, #beamtalk_error{} | undef_in_body | {raised, atom(), term(), list()}}
) -> {ok, term()} | {error, term()}.
outcome_reply({ok, _} = Reply) ->
    Reply;
outcome_reply({nlr_relay, Nlr, _ST}) ->
    {error, Nlr};
outcome_reply({error, #beamtalk_error{}} = Reply) ->
    Reply;
outcome_reply({error, undef_in_body}) ->
    {error, undef};
outcome_reply({error, {raised, Class, Error, ST}}) ->
    raised_reply(Class, Error, ST).

-doc """
The reply that a raise in a class method or constructor becomes: `{error, Exception}`, wrapped
here, where its class is known, as it is on the instance side. A raw `timeout` or `noproc` that
a body threw or exited with would read as the runtime's own reason (BT-6959). The exception
carries the stacktrace of the process that ran the body (`raw_stacktrace`), so the caller's trace
shows where it happened (BT-4829); one that already has a stacktrace keeps it.

A `^` and a script exit are control flow and stay raw: `class_reply/1` throws them again.
""".
-spec raised_reply(atom(), term(), list()) -> {error, term()}.
raised_reply(throw, {beamtalk_script_exit, _} = ScriptExit, _ST) ->
    {error, ScriptExit};
raised_reply(throw, Nlr, _ST) when ?IS_NLR(Nlr) ->
    {error, Nlr};
raised_reply(Class, Error, ST) ->
    {error, beamtalk_exception_handler:ensure_wrapped(Class, Error, ST)}.

%% ADR 0110: `{nlr_relay, Nlr, ST}` is a foreign `^` (non-local
%% return) relaying out of the class method — the relayed NLR tuple plus its
%% stacktrace. It is kept distinct from `{error, {raised, ...}}` so
%% `outcome_reply/1` relays it unwrapped and the caller re-throws it as a `^`.
-type class_method_outcome() ::
    test_spawn
    | {ok, term()}
    | {nlr_relay, term(), list()}
    | {error, #beamtalk_error{}}
    | {error, undef_in_body}
    | {error, {raised, atom(), term(), list()}}.

-doc """
Shared core of class-method dispatch.

Handles the TestCase `test_spawn` guard, applies the method to `ClassSelf`
(the receiving class's real reference, built by the caller), and classifies any
errors into the structured variants in `class_method_outcome()`, which
`beamtalk_class_dispatch_self:class_self_dispatch_chain/6` adapts for a self-send.

`{ok, Raw}` carries the method's bare result (ADR 0130 §3).
Stacktraces are preserved in the `{raised, ...}` variant so callers
that need to re-raise (e.g. self-dispatch) get the original trace.
""".
-spec apply_class_method_in_context(
    selector(), list(), class_name(), beamtalk_class_object:class_object(), class_name(), atom()
) -> class_method_outcome().
apply_class_method_in_context(
    Selector, Args, ClassName, ClassSelf, DefiningClass, DefiningModule
) ->
    %% For test execution (runAll, run:) inherited from TestCase,
    %% answer `test_spawn`, which the self-dispatch caller translates to a
    %% structured error.
    case is_test_run(DefiningClass, Selector) of
        true ->
            test_spawn;
        false ->
            apply_class_method_body(
                ClassSelf,
                Args,
                ClassName,
                DefiningClass,
                DefiningModule,
                Selector,
                class_method_fun_name(Selector)
            )
    end.

%% Whether `Selector` as `DefiningClass` defines it runs tests, which no class method can do.
-spec is_test_run(class_name(), selector()) -> boolean().
is_test_run(DefiningClass, Selector) ->
    DefiningClass =:= 'TestCase' andalso is_test_execution_selector(Selector).

-doc """
Apply the method `DefiningClass` defines for `Selector` to `ClassSelf`: its
ADR 0084 runtime fun when one is installed, else the compiled `FunName`
export. Shared by `apply_class_method_in_context/6` and the in-caller path
(`in_caller_or/6`, ADR 0142).
""".
-spec apply_class_method_body(
    beamtalk_class_object:class_object(),
    list(),
    class_name(),
    class_name(),
    atom(),
    selector(),
    atom()
) -> class_method_outcome().
apply_class_method_body(
    ClassSelf, Args, ClassName, DefiningClass, DefiningModule, Selector, FunName
) ->
    apply_class_method_body(
        class_method_body(DefiningClass, Selector),
        ClassSelf,
        Args,
        ClassName,
        DefiningClass,
        DefiningModule,
        Selector,
        FunName
    ).

%% `apply_class_method_body/7` with the body already chosen.
-spec apply_class_method_body(
    {runtime_fun, fun()} | compiled,
    beamtalk_class_object:class_object(),
    list(),
    class_name(),
    class_name(),
    atom(),
    selector(),
    atom()
) -> class_method_outcome().
apply_class_method_body(
    Body, ClassSelf, Args, ClassName, DefiningClass, DefiningModule, Selector, FunName
) ->
    %% ADR 0130 §3: a runtime fun and a compiled `class_<sel>` export share one
    %% calling convention, `(ClassSelf, Args...)`, and one set of exits.
    try
        case Body of
            {runtime_fun, Fun} -> apply(Fun, [ClassSelf | Args]);
            compiled -> erlang:apply(DefiningModule, FunName, [ClassSelf | Args])
        end
    of
        Raw ->
            {ok, Raw}
    catch
        %% ADR 0099 §3: a connected `Program exit: N` raised inside a
        %% class method is a control-flow signal, not a method failure. Pass it
        %% through unchanged (no error log) so class_send_dispatch/3 can re-raise
        %% it to the eval/dispatch worker that reports the status.
        throw:({beamtalk_script_exit, _} = ScriptExit):ScriptST ->
            {error, {raised, throw, ScriptExit, ScriptST}};
        %% A `^` non-local return that unwound through this class method
        %% belongs to a method frame in the *calling* process. Pass it through
        %% unlogged so class_send_dispatch/3 can re-throw it there.
        %% ADR 0110: tagged as its own outcome variant (not
        %% {error, {raised, ...}}) so it is relayed unwrapped.
        throw:Nlr:NlrST when ?IS_NLR(Nlr) ->
            {nlr_relay, Nlr, NlrST};
        error:undef:ST ->
            %% The method itself can be missing too: `class_method_undef/7` answers that.
            InBody = is_dispatch_undef(DefiningModule, FunName, ST) =:= false,
            case InBody andalso missing_class_error(ST) of
                {ok, Missing} ->
                    Exception = beamtalk_exception_handler:ensure_wrapped(error, Missing, ST),
                    log_relayed_raise(
                        class_method_failed_format(Body), ClassName, Selector, error, Exception, ST
                    ),
                    {error, {raised, error, Exception, ST}};
                _ ->
                    class_method_undef(
                        Body, ClassName, DefiningClass, DefiningModule, Selector, FunName, ST
                    )
            end;
        ErrClass:Error:ErrST ->
            case
                is_stale_export_dnu(
                    Body,
                    DefiningClass,
                    DefiningModule,
                    Selector,
                    FunName,
                    length(Args) + 1,
                    ErrClass,
                    Error
                )
            of
                true ->
                    %% BT-6632: the same answer, unlogged, as `classify_undef/6`
                    %% gave this race, naming the class the message went to.
                    Receiver = beamtalk_class_object:name(ClassSelf),
                    Hint = method_not_found_hint(Receiver, DefiningClass, Selector),
                    {error, beamtalk_error:new(does_not_understand, Receiver, Selector, Hint)};
                false ->
                    log_relayed_raise(
                        class_method_failed_format(Body),
                        ClassName,
                        Selector,
                        ErrClass,
                        Error,
                        ErrST
                    ),
                    {error, {raised, ErrClass, Error, ErrST}}
            end
    end.

%% Is this raise the `does_not_understand` of a reload race, where this apply
%% reached a `class_<sel>` its module does not export? The module's
%% `'$handle_undefined_function'/2` answered it (ADR 0166 §6a), naming the
%% module's own class. A missing export means no method body ran, so no other
%% raise is taken for it.
-spec is_stale_export_dnu(
    {runtime_fun, fun()} | compiled,
    class_name(),
    atom(),
    selector(),
    atom(),
    arity(),
    atom(),
    term()
) -> boolean().
is_stale_export_dnu(
    compiled,
    DefiningClass,
    DefiningModule,
    Selector,
    FunName,
    Arity,
    error,
    #{
        error := #beamtalk_error{
            kind = does_not_understand, class = DefiningClass, selector = Selector
        }
    }
) ->
    not erlang:function_exported(DefiningModule, FunName, Arity);
is_stale_export_dnu(
    _Body, _DefiningClass, _DefiningModule, _Selector, _FunName, _Arity, _ErrClass, _Error
) ->
    false.

-doc """
Which body a class-side `Selector` resolved to `DefiningClass` runs: its ADR
0084 runtime-installed fun, which shadows the compiled export, or the
compiled export. The retrieval store is keyed by the resolved
`DefiningClass`, so this works identically for own and inherited methods,
and is gated so compile-time-only classes pay no extra read on the dispatch
hot path. The one rule behind `apply_class_method_body/7` and
`beamtalk_class_shadow_flags`' static call keys (BT-4270), which name a
compiled function only while this answers `compiled`.
""".
-spec class_method_body(class_name(), selector()) -> {runtime_fun, fun()} | compiled.
class_method_body(DefiningClass, Selector) ->
    %% One `persistent_term` read first (BT-5161): the `runtime_fun` raw flag
    %% is raised before a class's fun gate opens and cleared only after it
    %% closes (`beamtalk_class_metadata:publish_update/2`,
    %% `publish/3`), so while it is clear the gated fun
    %% lookup would answer `error`. A class with no funs, which is every
    %% compiled class on the in-caller hot path, pays no ETS read.
    case beamtalk_class_shadow_flags:is_shadowed(DefiningClass) of
        false -> compiled;
        true -> class_method_fun_body(DefiningClass, Selector)
    end.

%% `class_method_body/2` once the raw `runtime_fun` flag is known raised: the
%% gated fun store's answer (BT-5267: the in-caller `lookup` route, which has
%% read the flag already).
-spec class_method_fun_body(class_name(), selector()) -> {runtime_fun, fun()} | compiled.
class_method_fun_body(DefiningClass, Selector) ->
    case beamtalk_class_metadata:lookup_class_method_fun(DefiningClass, Selector) of
        {ok, #{block := Fun}} -> {runtime_fun, Fun};
        error -> class_method_twin_fun_body(DefiningClass, Selector)
    end.

%% The fun registered under the selector's other name (`registered_twin/2`).
-spec class_method_twin_fun_body(class_name(), selector()) -> {runtime_fun, fun()} | compiled.
class_method_twin_fun_body(DefiningClass, Selector) ->
    maybe
        %% First, so a compiled method of a class with runtime funs reads no row here.
        true ?= has_two_names(Selector),
        {ok, _Module, Selectors} ?= beamtalk_class_metadata:lookup_methods(DefiningClass),
        {ok, Twin} ?= registered_twin(Selector, Selectors),
        {ok, #{block := Fun}} ?=
            beamtalk_class_metadata:lookup_class_method_fun(DefiningClass, Twin),
        {runtime_fun, Fun}
    else
        _ -> compiled
    end.

%% The one clause the two bodies treat differently. A fun has no module export
%% to mismatch, so an `undef` there is always raised from inside the fun body
%% (`undef_in_body`); a compiled export can be missing itself, which
%% `classify_undef/6` tells apart.
-spec class_method_undef(
    {runtime_fun, fun()} | compiled, class_name(), class_name(), atom(), selector(), atom(), list()
) -> class_method_outcome().
class_method_undef(
    {runtime_fun, _}, ClassName, _DefiningClass, _DefiningModule, Selector, _FunName, ST
) ->
    ?LOG_ERROR(
        "Runtime class method ~p:~p raised undef internally",
        [ClassName, Selector],
        #{
            class => ClassName,
            selector => Selector,
            stacktrace => ST,
            domain => [beamtalk, runtime]
        }
    ),
    {error, undef_in_body};
class_method_undef(compiled, ClassName, DefiningClass, DefiningModule, Selector, FunName, ST) ->
    classify_undef(ClassName, DefiningClass, DefiningModule, Selector, FunName, ST).

-spec class_method_failed_format({runtime_fun, fun()} | compiled) -> string().
class_method_failed_format({runtime_fun, _}) -> "Runtime class method ~p:~p failed";
class_method_failed_format(compiled) -> "Class method ~p:~p failed".

-doc """
Log a class method's raise before it is relayed to the caller as
`{raised, ...}` (BT-4115).

A deliberate Beamtalk signal (`is_beamtalk_signal/2`) is logged at debug: the
calling process re-raises it and owns reporting it, and `?LOG_DEBUG`'s level
check skips building an event for every caught `Error signal:`. Anything else
(a runtime error such as does_not_understand or type_error, badarith,
badmatch, function_clause, a failed FFI call, a raw throw or exit) is a failure
inside the class method and is logged at error with its
stacktrace: the relay re-raises with the caller's stacktrace, so this event is
the only record of where in the class method it failed.
""".
-spec log_relayed_raise(string(), class_name(), selector(), atom(), term(), list()) -> ok.
log_relayed_raise(Format, ClassName, Selector, ErrClass, Error, ErrST) ->
    case is_beamtalk_signal(ErrClass, Error) of
        true ->
            ?LOG_DEBUG(
                Format,
                [ClassName, Selector],
                #{
                    class => ClassName,
                    selector => Selector,
                    reason => beamtalk_error:format_reason(ErrClass, Error),
                    stacktrace => ErrST,
                    domain => [beamtalk, runtime]
                }
            );
        false ->
            ?LOG_ERROR(
                Format,
                [ClassName, Selector],
                #{
                    class => ClassName,
                    selector => Selector,
                    reason => beamtalk_error:format_reason(ErrClass, Error),
                    stacktrace => ErrST,
                    domain => [beamtalk, runtime]
                }
            )
    end,
    ok.

-doc """
Is this raise a deliberate Beamtalk signal? Only an `error` carrying the marker
set by `beamtalk_exception_handler:raise_signal/1` (see
`beamtalk_exception_handler:is_signal/1`) counts. A runtime error such as
does_not_understand or type_error has the same wrapped exception shape but no
marker, so it logs at error.
""".
-spec is_beamtalk_signal(atom(), term()) -> boolean().
is_beamtalk_signal(error, Error) -> beamtalk_exception_handler:is_signal(Error);
is_beamtalk_signal(_ErrClass, _Error) -> false.

-spec classify_undef(class_name(), class_name(), atom(), selector(), atom(), list()) ->
    {error, #beamtalk_error{}} | {error, undef_in_body}.
classify_undef(ClassName, DefiningClass, DefiningModule, Selector, FunName, ST) ->
    case is_dispatch_undef(DefiningModule, FunName, ST) of
        {true, module_not_loaded} when DefiningModule =:= DefiningClass ->
            %% A module-less (`ClassBuilder`) class has no module: the method
            %% was a runtime fun, removed after this send resolved it (the
            %% lock-free window `do_remove_class_method/2` documents, which an
            %% in-caller send can now reach for the class's own funs, ADR 0153
            %% §5). It is not understood any more, not a load failure.
            Hint = method_not_found_hint(ClassName, DefiningClass, Selector),
            {error, beamtalk_error:new(does_not_understand, ClassName, Selector, Hint)};
        {true, module_not_loaded} ->
            Hint = module_not_loaded_hint(ClassName, DefiningClass, DefiningModule),
            {error, beamtalk_error:new(class_not_found, ClassName, Selector, Hint)};
        {true, method_not_found} ->
            Hint = method_not_found_hint(ClassName, DefiningClass, Selector),
            {error, beamtalk_error:new(does_not_understand, ClassName, Selector, Hint)};
        false ->
            %% undef was raised inside the method body, not at dispatch.
            ?LOG_ERROR(
                "Class method ~p:~p raised undef internally",
                [ClassName, Selector],
                #{
                    class => ClassName,
                    selector => Selector,
                    stacktrace => ST,
                    domain => [beamtalk, runtime]
                }
            ),
            {error, undef_in_body}
    end.

-spec module_not_loaded_hint(class_name(), class_name(), atom()) -> binary().
module_not_loaded_hint(ClassName, DefiningClass, DefiningModule) ->
    case ClassName =:= DefiningClass of
        true ->
            beamtalk_error:chars_to_binary(
                io_lib:format(
                    "Class '~ts' is not registered - the module '~ts' may have failed to load",
                    [ClassName, DefiningModule]
                )
            );
        false ->
            beamtalk_error:chars_to_binary(
                io_lib:format(
                    "Class '~ts' inherits this method from '~ts' - that class's module '~ts' may have failed to load",
                    [ClassName, DefiningClass, DefiningModule]
                )
            )
    end.

-spec method_not_found_hint(class_name(), class_name(), selector()) -> binary().
method_not_found_hint(ClassName, DefiningClass, Selector) ->
    case ClassName =:= DefiningClass of
        true ->
            beamtalk_error:chars_to_binary(
                io_lib:format(
                    "Class method '~ts' not found on '~ts' (arity mismatch or undefined selector)",
                    [Selector, ClassName]
                )
            );
        false ->
            beamtalk_error:chars_to_binary(
                io_lib:format(
                    "Class method '~ts' inherited from '~ts' not found on '~ts' (arity mismatch or undefined selector)",
                    [Selector, DefiningClass, ClassName]
                )
            )
    end.

-doc """
Walk the class-method tables from `ClassName` itself up the superclass chain:
`{ok, DefiningClass, Module}` for the first
class whose published selector list (compiled methods and ADR 0084 runtime
funs) has `Selector`. Used by
`beamtalk_object_class:local_call/3`, which applies only compiled exports.
A thin adaptation of `find_class_side_method/3`, the one class-side lookup.

Uses the ETS hierarchy and class-methods tables only (no `gen_server:call`),
so it is safe from inside a class's own `handle_call`. The walk itself (depth
guard, advance-to-superclass) is `beamtalk_hierarchy:walk_or_warn/4`.
""".
-spec find_class_method_from_class(selector(), class_name()) ->
    {ok, class_name(), atom()} | not_found.
find_class_method_from_class(Selector, ClassName) ->
    case find_class_side_method(Selector, ClassName, ClassName) of
        {method, DefiningClass, Module} -> {ok, DefiningClass, Module};
        not_found -> not_found
    end.

-doc "Read the superclass name from the hierarchy table (no gen_server call).".
-spec superclass_from_ets(class_name()) -> class_name() | none.
superclass_from_ets(ClassName) ->
    case beamtalk_class_metadata:lookup_superclass(ClassName) of
        {ok, Super} -> Super;
        not_found -> none
    end.

-doc """
Is `Receiver` a class object whose own class side understands `Selector`
(`class_understands_class_selector/2`)? Answers `false` for any other value,
including a class object that only reaches `Selector` through the generic
`Class`/`Behaviour`/`Object` protocol.

BT-4075: guards the `error:` intrinsic. `Object>>error:` raises, but a class
object with a class-side `error:` (`Result class>>error:`, `Logger
class>>error:`) must receive the send instead, so codegen asks this before
raising when the receiver is not statically known to be an instance.
""".
-spec class_object_understands(term(), selector()) -> boolean().
class_object_understands(Receiver, Selector) when ?IS_CLASS_OBJECT(Receiver) ->
    class_understands_class_selector(beamtalk_class_object:name(Receiver), Selector);
class_object_understands(_Receiver, _Selector) ->
    false.

-doc """
Test whether `ClassName`'s own metaclass tag understands `Selector`
— a local or inherited class method, or a local runtime-installed (ADR 0084) class
method.

Backs `beamtalk_object_ops:responds_to_result/3`'s `respondsTo:` on a
class-object receiver, and agrees with the
`{class_chain, _}` verdict (BT-4073): `false` means that no class method answers. `SomeClass respondsTo: #sel` previously always
answered against the generic `'Class'` protocol only, because a
class's metaclass tag (`'SomeClass class'`) is virtual — never registered
as its own class in `beamtalk_class_registry`/`beamtalk_class_metadata` —
so the existing hierarchy-walk reflection helper
(`beamtalk_behaviour_intrinsics:classCanUnderstandFromName/2`) cannot be
pointed at it directly: there is no such class row to walk from. This
function instead re-implements "does dispatch find this selector" directly
against `ClassName`'s own tables, in the send's own
priority order (local, then the inherited chain walked by
`find_class_side_method/3`) without actually invoking anything.

Local and inherited class methods are checked against `ClassName` itself (the real registry entry) since class methods
belong to the class, not a separate metaclass registry row. Returns `false`
— not an error — for an unregistered `ClassName`, since every per-class
lookup this function makes already degrades to `not_found`/`error` for a
missing class; the generic-protocol fallback the caller applies next still
answers correctly (`Class`/`Behaviour`/`Object` messages are independent of
whether `ClassName` itself is currently registered).
""".
-spec class_understands_class_selector(class_name(), selector()) -> boolean().
class_understands_class_selector(ClassName, Selector) ->
    has_local_class_method(ClassName, Selector) orelse
        (find_class_side_method(Selector, superclass_from_ets(ClassName), ClassName) =/=
            not_found).

-doc """
Does `ClassName` itself (not an ancestor) define `Selector` as a
class method — either a compiled/static one (`lookup_methods/1`'s local
selector list) or a runtime-installed one (ADR 0084,
`lookup_class_method_fun/2`)? Mirrors the same two lookups
`class_self_dispatch_local/4` already checks for a self-send, so
`respondsTo:` agrees with what a `self sel` from inside another class
method would actually resolve.
""".
-spec has_local_class_method(class_name(), selector()) -> boolean().
has_local_class_method(ClassName, Selector) ->
    case beamtalk_class_metadata:lookup_class_method_fun(ClassName, Selector) of
        {ok, _Info} ->
            true;
        error ->
            case beamtalk_class_metadata:lookup_methods(ClassName) of
                {ok, _Module, Selectors} ->
                    lists:member(Selector, Selectors) orelse
                        registered_twin(Selector, Selectors) =/= error;
                not_found ->
                    false
            end
    end.

-doc """
Convert a class method selector to its module function name.
Class methods are generated with a 'class_' prefix, e.g.
`class defaultValue => 42` becomes `class_defaultValue/1`.
(Zero-arg selector: arity 0 + ClassSelf => arity 1.)

Uses list_to_atom rather than list_to_existing_atom because the class_
prefixed atom may not yet be in the atom table (e.g. when the module is
not loaded or the method is absent).  Atom exhaustion is not a concern:
selectors are bound atoms from user programs, so the class_ versions are
equally bounded.  If the resulting function does not exist in the module,
erlang:apply will raise undef, which `apply_class_method_body/8` handles.

A selector built at runtime (e.g. via `perform:` with a
dynamically-assembled selector) can exceed Erlang's 255-byte atom limit even
though no *compile-time* selector ever does — `list_to_atom` on the raw
`"class_" ++ Selector` string would then crash with `system_limit` instead of
producing a name. This mirrors the compile-time guard in the Rust codegen's
`safe_class_method_fn_name` (`crates/beamtalk-codegen/src/core_erlang/selector_mangler.rs`)
byte-for-byte — same 255-byte threshold on `"class_" ++ Selector`, same
FNV-1a 64-bit hash, same `"class_kw_<16-hex-digits>"` naming scheme — so a
selector that is long at compile time and the *same* selector text
constructed at runtime via `perform:` produce the identical atom.
""".
-spec class_method_fun_name(selector()) -> atom().
class_method_fun_name(Selector) ->
    %% BT-4771: memoised per selector in `persistent_term` (the `class_` name is
    %% a pure function of the selector, so a stale or racing entry is never
    %% wrong). Saves an `atom_to_binary` + `binary_to_atom` round trip on every
    %% class send. Adding a key never triggers a global GC.
    Key = {?MODULE, class_method_fun_name, Selector},
    case persistent_term:get(Key, undefined) of
        undefined ->
            FunName = derive_class_method_fun_name(Selector),
            persistent_term:put(Key, FunName),
            FunName;
        FunName ->
            FunName
    end.

-doc """
The other name of the class method `Selector` in `Selectors`, if it is there.

A selector whose function name does not fit in an atom has two names: the one in
the source, and its hash (`kw_<16-hex>`). Both give one `class_method_fun_name/1`.
The compiler uses the source name in sends and in `__beamtalk_meta/0` whenever it
fits in an atom. Before BT-6797 it used the hash in sends of a class literal and for
generated keyword constructors, from 250 bytes on. A module compiled then still
finds, and is found by, one compiled since.

Any other selector has one name, and is answered by the length and prefix test alone.
""".
-spec registered_twin(selector(), [selector()]) -> {ok, selector()} | error.
registered_twin(Selector, Selectors) ->
    case has_two_names(Selector) of
        true -> find_twin(Selector, Selectors);
        false -> error
    end.

-spec find_twin(selector(), [selector()]) -> {ok, selector()} | error.
find_twin(Selector, Selectors) ->
    FunName = class_method_fun_name(Selector),
    IsTwin = fun(Other) ->
        Other =/= Selector andalso has_two_names(Other) andalso
            class_method_fun_name(Other) =:= FunName
    end,
    case lists:search(IsTwin, Selectors) of
        {value, Twin} -> {ok, Twin};
        false -> error
    end.

%% Whether `Selector` is a hashed selector, or long enough for its function name to be
%% hashed (`class_` is 6 bytes of the 255 an atom can have). A selector that only looks
%% like a hash passes too: `find_twin/2` compares the function names.
-spec has_two_names(selector()) -> boolean().
has_two_names(Selector) ->
    case atom_to_binary(Selector, utf8) of
        <<"kw_", _:16/binary>> -> true;
        SelectorBin -> byte_size(SelectorBin) > 255 - byte_size(<<"class_">>)
    end.

-spec derive_class_method_fun_name(selector()) -> atom().
derive_class_method_fun_name(Selector) ->
    SelectorBin = atom_to_binary(Selector, utf8),
    Combined = <<"class_", SelectorBin/binary>>,
    case byte_size(Combined) =< 255 of
        true ->
            % elp:fixme W0023 intentional atom creation
            binary_to_atom(Combined, utf8);
        false ->
            Hash = fnv1a_64(SelectorBin),
            HashHex = io_lib:format("~16.16.0b", [Hash]),
            % elp:fixme W0023 intentional atom creation
            list_to_atom(lists:flatten(["class_kw_", HashHex]))
    end.

%% Deterministic FNV-1a 64-bit hash — bit-for-bit identical to the Rust
%% `fnv1a_64` in `crates/beamtalk-cerl-doc/src/hash.rs` (same offset basis,
%% same prime, same 64-bit wraparound). No external dependency; ~20 lines is
%% not worth pulling in a hashing library for.
-spec fnv1a_64(binary()) -> non_neg_integer().
fnv1a_64(Data) when is_binary(Data) ->
    fnv1a_64(Data, 16#cbf29ce484222325).

-spec fnv1a_64(binary(), non_neg_integer()) -> non_neg_integer().
fnv1a_64(<<>>, Hash) ->
    Hash;
fnv1a_64(<<Byte, Rest/binary>>, Hash) ->
    H1 = Hash bxor Byte,
    H2 = (H1 * 16#0100000001b3) band 16#ffffffffffffffff,
    fnv1a_64(Rest, H2).

-doc """
Check if a class method selector is a test execution command.

`runAll`, `run:` and `run:replay:` are `TestCase`'s: a send runs the tests from the
caller (`beamtalk_class_dispatch_caller:run_tests/4`). `runAll:` and `run:method:` are
`TestRunner`'s class methods (`TestCase` defines neither), which run in the caller like any
other.
""".
-spec is_test_execution_selector(selector()) -> boolean().
is_test_execution_selector(runAll) -> true;
is_test_execution_selector('runAll:') -> true;
is_test_execution_selector('run:') -> true;
is_test_execution_selector('run:replay:') -> true;
is_test_execution_selector('run:method:') -> true;
is_test_execution_selector(_) -> false.

-doc """
Classify an `undef` error as either a dispatch-level failure or one
raised from inside the method body.

When `erlang:apply(Module, Fun, Args)` is called and Module:Fun/Arity does
not exist, the top stacktrace frame is `{Module, Fun, ActualArgs, []}`.
If the undef originated from code inside the method, the top frame belongs
to some other module/function.

Returns:
  `{true, module_not_loaded}` — Module is not loaded; class failed to load.
  `{true, method_not_found}`  — Module is loaded but Fun/Arity is not exported.
  `false`                     — undef was raised from inside the method body.
""".
-spec is_dispatch_undef(atom(), atom(), list()) ->
    {true, module_not_loaded | method_not_found} | false.
is_dispatch_undef(Module, FunName, [{Module, FunName, _, _} | _]) ->
    case code:is_loaded(Module) of
        false -> {true, module_not_loaded};
        _ -> {true, method_not_found}
    end;
is_dispatch_undef(_Module, _FunName, _ST) ->
    false.

%%% ============================================================================
%%% Internal Functions — ADR 0032 Phase 0
%%% ============================================================================

-doc """
Try dispatching through the Class chain (ADR 0032 Phase 0).

When a class-side message is not found in user-defined class methods,
fall through to instance methods of 'Class'. This implements the
Smalltalk metaclass protocol: every class object is an instance of 'Class'.

ClassSelf has the metaclass tag (e.g., 'Counter class') so methods in
'Class' receive the correct self when invoked.

Returns {ok, Result} if the method is found in the Class chain.
Returns not_found if 'Class' does not understand the selector (does_not_understand).
Re-raises any other error (type_error, arity_mismatch, etc.) from Class methods
so callers see real errors rather than a misleading DNU on the original class.

NOTE: NewState from Class methods is intentionally dropped. Class has no
persistent instance state in Phase 0-1; if stateful Class methods are added
in Phase 2+, this must be revisited.
""".
-spec try_class_chain_fallthrough(beamtalk_class_object:class_object(), atom(), list()) ->
    {ok, term()} | not_found.
try_class_chain_fallthrough(ClassSelf, Selector, Args) ->
    case beamtalk_object_class:is_field_reflection_selector(Selector) of
        true ->
            %% ADR 0153 decision 7 (BT-5155): a class object has no fields, so
            %% the instance-field reflection selectors are not part of its
            %% protocol, although `Object` (an ancestor of `Class`) defines
            %% them for instances. Not found here means does-not-understand on
            %% every route, matching `dispatch_class_method/5`.
            not_found;
        false ->
            class_chain_lookup(ClassSelf, Selector, Args)
    end.

-spec class_chain_lookup(beamtalk_class_object:class_object(), atom(), list()) ->
    {ok, term()} | not_found.
class_chain_lookup(ClassSelf, Selector, Args) ->
    %% Class objects have no mutable instance state; use an empty map.
    %% The Class methods receive ClassSelf (with its metaclass tag) as self.
    case beamtalk_dispatch:lookup(Selector, Args, ClassSelf, #{}, 'Class') of
        {reply, Result, _NewState} ->
            {ok, Result};
        {error, #beamtalk_error{kind = does_not_understand}} ->
            %% Method not found anywhere in the Class chain — tell caller to raise DNU.
            not_found;
        {error, #beamtalk_error{kind = class_not_found}} ->
            %% 'Class' process not registered (pre-Phase 2 or process died) — graceful fallback.
            not_found;
        {error, Error} ->
            %% A real error from a Class method (type_error, arity_mismatch, etc.).
            %% Error may be a raw #beamtalk_error{} or an already-wrapped Exception map
            %% (dispatch/4 catches and returns wrapped exceptions as {error, Wrapped, State}).
            %% Use reraise for idempotent wrapping before re-raising.
            beamtalk_exception_handler:reraise(Error)
    end.
