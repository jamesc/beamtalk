%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_dispatch).

%%% **DDD Context:** Object System Context

-moduledoc """
Class method dispatch for Beamtalk class objects.

Handles class-level message sending protocol, translating Beamtalk messages
to gen_server calls. Also provides helpers for class method execution
including test execution detection and result unwrapping.

ADR 0032 Phase 0: class chain fallthrough.
When a class-side message is not found in user-defined class methods,
dispatch falls through to 'Class' instance methods via beamtalk_dispatch:lookup/5.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

%% BT-5021: slack added to `?BT_INITIALIZE_TIMEOUT` so the structured
%% init-timeout reply of a constructor reaches its caller first (ms).
-define(BT_INSTANTIATION_CALL_MARGIN, 2000).

%% White-box test of a class-method call to the class process.
-ifdef(TEST).
-export([class_method_call/4]).
-endif.

-export([
    class_send/3,
    class_send/4,
    handle_class_self_call/1,
    lookup_direct_constructor/3,
    class_super_dispatch/4,
    inherited_class_new/1,
    class_self_send/3,
    class_self_direct_ok/4,
    class_self_dispatch_local/4,
    undefined_class_function/4,
    class_object_send/4,
    metaclass_object_send/3,
    unwrap_class_call/1,
    class_method_fun_name/1,
    is_test_execution_selector/1,
    handle_class_method_call/5,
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
    find_class_super_method/2,
    handle_class_self_call/2,
    try_class_chain_fallthrough/3,
    await_removal/1,
    class_method_call_timeout/1,
    class_reply/1,
    class_send_with_recovery/3,
    instantiation_call_timeout/1,
    local_class_alive/1,
    local_session_context/0,
    name_before_call/1,
    process_bound_selectors/1,
    raise_class_gone/2,
    raise_class_loading/3,
    raise_class_unavailable/3,
    run_class_method/3,
    started_class_name/3
]).

%% BT-5047: used by the specs of the modules split out of this one.
-export_type([
    selector/0, class_name/0, call_timeout/0, verdict/0, class_side_found/0, class_method_outcome/0
]).
-type selector() :: atom().
-type class_name() :: atom().
%% The bound on a class-process `class_method_call`: `default` picks the
%% per-selector default (`class_method_call_timeout/1`), anything else is
%% passed to `gen_server:call/3` unchanged (BT-4556).
-type call_timeout() :: timeout() | default.

%% ADR 0142 (BT-4300): the in-caller class-send path is one call into the
%% compiled method, plus the guard and memo reads; its helpers are inlined so
%% the hop costs no extra reductions.
-compile(
    {inline, [
        in_caller_owner/2,
        in_caller_declined/6,
        class_method_owner/4,
        in_caller_or/7,
        send_in_caller_or/6
    ]}
).
%% The owner memo's key is the improper list `[ClassName | Selector]` (`class_method_owner/4`).
-dialyzer({no_improper_lists, class_method_owner/4}).
%% ADR 0142 §2 (BT-4300): a class method the caller may run itself: the
%% receiving class, its metaclass tag and module, the defining class and
%% module, and the compiled function name (`class_method_owner/4`).
-type owner() :: {owner, class_name(), atom(), module(), class_name(), module(), atom()}.
%% What the class-method memo records (`class_method_owner/4`): `owner()`'s
%% fields plus the defining class's metaclass tag, the key of its derived flag
%% (`beamtalk_class_shadow_flags:direct_call_ok/2`, read per send, BT-5267).
%% One flat tuple: the memo hit copies it out of ETS on every send.
-type memo_owner() ::
    {owner, class_name(), atom(), module(), class_name(), module(), atom(), atom()}.
%% `decline`: a class method defines the selector but it is process-bound (ADR
%% 0142 §1 rule 3), or the class is unknown or unready: take the class process.
%% `{test_run, ClassName}`: a run selector `TestCase` defines, answered by
%% `beamtalk_class_dispatch_caller:run_tests/5` and never by its body.
%% `{named_spawn, ClassName}`: `spawnAs:` or `spawnWith:as:` as `Actor` defines it, answered
%% by `beamtalk_class_dispatch_caller:spawn_actor/4`, the start in the caller.
%% `{class_chain, ClassName}`: no class in the chain defines it (the `Class`
%% protocol, `Foo superclass`, `Foo name`, or a selector nothing understands), so
%% the answer is the `Class` chain in the caller, and the class process need not
%% be asked (BT-4073).
-type verdict() ::
    memo_owner()
    | {test_run, class_name()}
    | {named_spawn, class_name()}
    | {class_chain, class_name()}
    | decline.
-export_type([owner/0]).
%% What the class-side chain walk (`find_class_side_method/3`) finds first: a
%% class method in a class's table (compiled or ADR 0084 runtime fun).
-type class_side_found() :: {method, class_name(), module()} | not_found.

-doc """
Send a message to a class object synchronously (ADR 0013 Phase 1).

Dispatches messages to the class gen_server, translating the Beamtalk
message protocol ({Selector, Args}) to the class process message format.
Unwraps {ok, Value} / {error, Error} results for seamless integration.

## A class that is killed or removed during the send (BT-6472)

A send that waits on the class process (`class_method_call/4`) answers the method's
result or a structured `#beamtalk_error{}`, never the raw `gen_server:call` exit
(`{killed | normal | shutdown, {gen_server, call, ...}}`) of a class that goes away
under it. The class is named by the pid before the call, and when the call exits
because that process ended:

- **Removed** (a removal began or ended since the call started, or no class holds the
  name any more): raises `class_not_found`. A removal is a removal even when the old
  process is still being stopped.
- **Killed** (the class still exists): a kill is not a removal (BT-6467), so the name is
  resolved again with `beamtalk_class_registry:recover_class/1`, which waits for the
  restart as `lookup` does, and the call is made once more on the new process. At the
  restart limit it raises the class's down error (`beamtalk_class_restart_limit:limit_error/2`,
  BT-6442). If the restarted class ends under the retried call too, it raises
  `class_not_found`: there is one retry.

**One retry, not exactly-once.** A reply is never retried, and the retry is the only one. An explicit
`Timeout` bounds each attempt, so a send that is retried can wait up to twice that plus the restart. The call is
repeated only when the exit says the class process ended before it answered, with
`noproc` (never reached; `class_send_with_recovery/3` restarts and retries) or the `'DOWN'`
of the very process called. A class killed while it runs the method is told apart from a
class killed before it took the message by no signal the caller sees, so the method of a
class killed mid-run may run again on the restarted class. The same holds for a method whose
own exit is `normal`, `shutdown` or `killed` (the class process does not catch it, so it ends the
process with that reason): the caller cannot tell it from an external one. A method that ended
in any other error is never retried, and neither is an instantiation: a constructor (`new`, `new:`,
`startLink`, `startLink:`; `beamtalk_class_dispatch_caller:construct/5`) and `spawn` and `spawnWith:`
(`beamtalk_class_dispatch_caller:spawn_actor/4`) keep their own routes.
""".
-spec class_send(pid() | atom(), atom(), list()) -> term().
class_send(ClassPid, Selector, Args) ->
    class_send(ClassPid, Selector, Args, default).

-doc """
`class_send/3` with an explicit bound on the wait for the class process
(BT-4556): when the send of a class method goes through the class gen_server
(ADR 0142 declined to run it in the caller), `Timeout` replaces the default
`class_method_call` timeout (`class_method_call_timeout/1`: 60 s, 5 min for
test execution); `default` keeps it. The bound is per attempt: a send that meets a kill or a removal and is
retried (`class_send/3`) can wait up to twice `Timeout` plus the restart. It also bounds the
wait for a class that is still in its first start (BT-6781), which comes before the call and
so can add one more `Timeout`; running out of it raises that the class is loading. A send
that runs in the caller has no other wait to bound, except a `TestCase` run, bounded like
a class method (`beamtalk_class_dispatch_caller:run_tests/5`). The instantiation selectors
(`new`, `new:`, `spawn`, `spawnWith:`, `spawnAs:`, `spawnWith:as:`) honour an explicit `Timeout` and have their own
default (`instantiation_call_timeout/1`); supervisor starts (`supervise`, ...) keep their
own route.
""".
-spec class_send(pid() | atom(), atom(), list(), call_timeout()) -> term().
class_send(undefined, Selector, _Args, _Timeout) ->
    Error = beamtalk_error:new(class_not_found, unknown, Selector),
    beamtalk_error:raise(Error);
%% BT-4723: generated code passes the class's own name when its registry
%% lookup found no process, so the error names the class.
class_send(ClassName, Selector, _Args, _Timeout) when is_atom(ClassName) ->
    Error = beamtalk_error:new(class_not_found, ClassName, Selector),
    beamtalk_error:raise(Error);
%% BT-6291: `Behaviour liveName` answers from the pid's reverse-index row and
%% never reaches the class process, so it must not take the generic route: a
%% removed class has no process to answer, and that route would raise
%% `class_not_found` (or restart a crashed class) instead of answering `nil`.
%% Not process-bound, so it is not one of `class_send_plain/5`'s selectors.
class_send(ClassPid, 'liveName', [], _Timeout) when is_pid(ClassPid) ->
    beamtalk_object_class_read:live_name(ClassPid);
%% BT-5274 (ADR 0126 §5.1/§5.5): a class send never runs in a peer's class
%% process. A class object holds a name, never a pid (`class_object_send/4`); a bare
%% foreign pid has no name to resolve, so it is refused instead of falling
%% through to a remote `gen_server:call`.
class_send(ClassPid, Selector, _Args, _Timeout) when node(ClassPid) =/= node() ->
    beamtalk_error:raise(foreign_class_pid_error(ClassPid, Selector));
class_send(ClassPid, Selector, Args, Timeout) when is_pid(ClassPid) ->
    class_send_to(ClassPid, indexed_name(ClassPid), Selector, Args, Timeout).

%% The name of the class at `ClassPid`, or `undefined` for one that has not started, or is
%% gone (one ETS read).
-spec indexed_name(pid()) -> class_name() | undefined.
indexed_name(ClassPid) ->
    case beamtalk_class_registry:class_name_for_pid(ClassPid) of
        {ok, ClassName} -> ClassName;
        not_found -> undefined
    end.

-doc """
Send `Selector` to the class object that holds `HeldName` (ADR 0167 §2).

A send means the class a read of the same object means
(`beamtalk_class_object:current_name/1`): a class that holds the name wins; otherwise the
rename record leads on, so an object held from before `Foo renameTo: #Bar` answers as `Bar`
does; otherwise `class_not_found`. The common case, a live class, costs the name's
`whereis` and nothing else: the restart of a class that is down and the rename record are
looked at only when no process has the name
(`beamtalk_class_dispatch_recovery:send_by_name/3`).

`liveName` is answered from the class rows (`beamtalk_class_object:live_name/1`): `nil` for a
removed class, where any other send raises.
""".
-spec class_object_send(class_name(), selector(), list(), call_timeout()) -> term().
class_object_send(HeldName, 'liveName', [], _Timeout) ->
    beamtalk_class_object:live_name(beamtalk_class_object:new(HeldName));
class_object_send(HeldName, Selector, Args, Timeout) ->
    case beamtalk_class_registry:whereis_class(HeldName) of
        ClassPid when is_pid(ClassPid) ->
            class_send_to(ClassPid, HeldName, Selector, Args, Timeout);
        undefined ->
            beamtalk_class_dispatch_recovery:send_by_name(HeldName, Selector, fun(
                ClassPid, ClassName
            ) ->
                class_send_to(ClassPid, ClassName, Selector, Args, Timeout)
            end)
    end.

%% A class send to the local process `ClassPid` of the class `ClassName` (`undefined`: not
%% known yet, see `indexed_name/1`).
%%
%% ADR 0135 §1: `supervise` and the spawn family on a Supervisor or
%% DynamicSupervisor class start the tree in the caller, through
%% `beamtalk_supervisor:class_start/4`, never in the class gen_server (which
%% would queue every other send to the class behind the start and deadlock
%% any child that messages the class while it starts).
-spec class_send_to(pid(), class_name() | undefined, selector(), list(), call_timeout()) ->
    term().
class_send_to(ClassPid, ClassName, Selector, Args, Timeout) when
    Selector =:= supervise;
    Selector =:= spawn;
    Selector =:= 'spawnWith:';
    Selector =:= 'spawnAs:';
    Selector =:= 'spawnWith:as:'
->
    case supervisor_start_target(ClassName) of
        {ok, Module} ->
            beamtalk_supervisor:class_start(ClassName, Module, Selector, Args);
        error ->
            class_send_plain(ClassPid, ClassName, Selector, Args, Timeout)
    end;
class_send_to(ClassPid, ClassName, Selector, Args, Timeout) ->
    class_send_plain(ClassPid, ClassName, Selector, Args, Timeout).

%% `class_not_found` for a class send aimed at a class process on another node
%% (BT-5274). The pid alone names no class, so nothing can be resolved here.
-spec foreign_class_pid_error(pid(), selector()) -> #beamtalk_error{}.
foreign_class_pid_error(ClassPid, Selector) ->
    beamtalk_error:with_details(
        beamtalk_error:with_hint(
            beamtalk_error:new(class_not_found, unknown, Selector),
            beamtalk_error:format_text(
                "the class process ~p is on node ~p, not this one; a class reference "
                "from another node resolves by name on this node (send to the class "
                "object, not its pid)",
                [ClassPid, node(ClassPid)]
            )
        ),
        #{node => node(ClassPid)}
    ).

%% `{ok, Module}` when `ClassName` is a Supervisor or
%% DynamicSupervisor class (ETS reads only), else `error`.
-spec supervisor_start_target(class_name() | undefined) -> {ok, module()} | error.
supervisor_start_target(undefined) ->
    error;
supervisor_start_target(ClassName) ->
    case
        beamtalk_supervisor:is_supervisor(ClassName) andalso
            beamtalk_class_metadata:lookup_module(ClassName)
    of
        {ok, _Module} = Found -> Found;
        _ -> error
    end.

-spec class_send_plain(pid(), class_name() | undefined, atom(), list(), call_timeout()) ->
    term().
%% Self-call for instantiation selectors — bypass gen_server to avoid deadlock.
%% When a class method sends new/new:/spawn/spawnWith: to its own class (ClassPid == self()),
%% gen_server:call(self(), ...) would deadlock. Instead, perform instantiation directly
%% using class metadata from the process dictionary (set during init).
class_send_plain(ClassPid, _ClassName, 'new', Args, _Timeout) when ClassPid =:= self() ->
    beamtalk_class_dispatch_recovery:handle_self_instantiation(new, 'new', Args);
class_send_plain(ClassPid, _ClassName, 'new:', Args, _Timeout) when ClassPid =:= self() ->
    beamtalk_class_dispatch_recovery:handle_self_instantiation(new, 'new:', Args);
class_send_plain(ClassPid, _ClassName, spawn, Args, _Timeout) when ClassPid =:= self() ->
    beamtalk_class_dispatch_recovery:handle_self_instantiation(spawn, spawn, Args);
class_send_plain(ClassPid, _ClassName, 'spawnWith:', Args, _Timeout) when ClassPid =:= self() ->
    beamtalk_class_dispatch_recovery:handle_self_instantiation(spawn, 'spawnWith:', Args);
class_send_plain(ClassPid, ClassName, 'new', [], Timeout) ->
    %% an eligible Value builds in the caller via a direct
    %% `Module:new()` call — the same call `handle_new_compiled` would make,
    %% minus the checks. Anything ineligible goes to `instantiate/4`.
    case lookup_direct_constructor(ClassName, 'new', []) of
        {ok, Module} -> erlang:apply(Module, new, []);
        error -> instantiate(ClassPid, 'new', [], Timeout)
    end;
class_send_plain(ClassPid, ClassName, 'new:', [Arg], Timeout) ->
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
            send_in_caller_or(ClassPid, ClassName, 'new:', [Arg], Timeout, fun() ->
                instantiate(ClassPid, 'new:', [Arg], Timeout)
            end)
    end;
%% ADR 0167 §3: the actor is started by the caller, as a static `Counter spawn` is, and is not
%% linked to it. (A static spawn of a `native:` class does link its actor to the caller.)
class_send_plain(ClassPid, _ClassName, spawn, [], Timeout) ->
    beamtalk_class_dispatch_caller:spawn_actor(ClassPid, spawn, [], Timeout);
class_send_plain(ClassPid, _ClassName, 'spawnWith:', [Map], Timeout) ->
    beamtalk_class_dispatch_caller:spawn_actor(ClassPid, 'spawnWith:', [Map], Timeout);
%% ADR 0032 Phase 2: 8 of the originally planned 12 hardcoded selector
%% clauses were removed here (methods, superclass, class_name, module_name,
%% printString, class, subclasses, allSubclasses); they now dispatch through the
%% Class/Behaviour chain via the catch-all below.
%%
%% The remaining 4 instantiation selectors (new, new:, spawn, spawnWith:) retain
%% explicit clauses because `new`/`new:` must route to the constructor
%% and `spawn`/`spawnWith:` to the start in the caller, not to class_method_call. Moving
%% them to the Behaviour/Class chain is future work (ADR 0032 Phase 4+). Real
%% class-method bodies for all four live on actor.bt (`class sealed new`/`new:`/`spawn`/`spawnWith:`), but this
%% routing deliberately does not use them — those bodies are the documented,
%% xref-visible definition of dynamic-dispatch behaviour, not the code path
%% an external `Counter spawn` actually runs today.
%% Every other selector aimed at the class's own gen_server from
%% inside that gen_server: the class-object protocol answers in place when the
%% class itself does not understand the selector
%% (`class_send_from_own_process/2`, BT-4262). Otherwise
%% `gen_server:call(self(), ...)` would not hang — it
%% exits with `{calling_self, {gen_server, call, [...]}}`, a raw tuple that
%% says nothing about what the caller did wrong. The commonest way to get here
%% is a block running inside a class method that messages its own class:
%%
%%     File open: p mode: #read do: [:h | File exists: q]
%%
%% Report it the way `handle_metaclass_self_call/2` already reports
%% the metaclass equivalent. No working path changes: the alternative was an
%% exit, not a successful call.
class_send_plain(ClassPid, ClassName, Selector, Args, Timeout) ->
    %% ADR 0142 §2 (BT-4300), ADR 0153 §5: a class method sent a selector
    %% that is not process-bound runs in the caller, an ADR 0084 runtime fun
    %% included (BT-5161). Checked before the self-call guard: an in-caller call has no
    %% gen_server to deadlock on, so a block re-entering its class answers.
    %% BT-4771: liveness is probed once for the whole send and handed to both
    %% the in-caller check and the via-process path below.
    Alive = local_class_alive(ClassPid),
    in_caller_or(ClassPid, ClassName, Selector, Args, Alive, Timeout, via_process).

%% `new` and `new:` when no direct call answers them (ADR 0167 §4): in the class's
%% constructor owner when they run user code that is not proven to create nothing, else here.
-spec instantiate(pid(), selector(), list(), call_timeout()) -> term().
instantiate(ClassPid, Selector, Args, Timeout) ->
    class_reply(
        beamtalk_class_dispatch_caller:construct(ClassPid, instantiate, Selector, Args, Timeout)
    ).

%% Is `ClassPid` a live process on this node? The one liveness probe of a
%% class send (see `class_send_plain/5`).
-spec local_class_alive(pid()) -> boolean().
local_class_alive(ClassPid) ->
    node(ClassPid) =:= node() andalso is_process_alive(ClassPid).

%% Run `Selector` in the caller when `in_caller_owner/2` names its owner
%% (ADR 0142 §2-§3), else `Otherwise()`: the one in-caller step of both the
%% general class-method clause and the `new:` clause (BT-4475).
-spec send_in_caller_or(
    pid(), class_name() | undefined, selector(), list(), call_timeout(), fun(() -> term())
) -> term().
send_in_caller_or(ClassPid, ClassName, Selector, Args, Timeout, Otherwise) ->
    in_caller_or(
        ClassPid, ClassName, Selector, Args, local_class_alive(ClassPid), Timeout, Otherwise
    ).

%% The one in-caller rule of a class send (ADR 0142 §2-§3, ADR 0153 §5): the
%% owner memo names a class method the caller may run and the defining class's
%% body route (`beamtalk_class_shadow_flags:body_route/2`) is not `not_ready`.
%% Otherwise the send is declined to `Otherwise`: `via_process`
%% (`class_send_via_process/5`, with `Timeout` and the memo's verdict)
%% or a fun. BT-5267: the memo is matched flat and no tuple or closure is
%% built on the hot path (two `persistent_term` reads: the memo's generation
%% and the defining class's derived flag).
-spec in_caller_or(
    pid(),
    class_name() | undefined,
    selector(),
    list(),
    boolean(),
    call_timeout(),
    via_process | fun(() -> term())
) -> term().
in_caller_or(ClassPid, HeldName, Selector, Args, Alive, Timeout, Otherwise) ->
    %% Alive before the memo is consulted: a send to a dead incarnation takes
    %% the crash recovery path and never derives a memo from a class mid-init.
    case Verdict = Alive andalso class_method_owner(ClassPid, HeldName, Selector, Timeout) of
        {owner, ClassName, _Tag, _Module, DefiningClass, DefiningModule, FunName, DefiningTag} ->
            case beamtalk_class_shadow_flags:body_route(DefiningTag, DefiningClass) of
                not_ready ->
                    in_caller_declined(ClassPid, Selector, Args, Timeout, Otherwise, Verdict);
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
                    %% Adapted exactly as the class-process path adapts the
                    %% same outcome, so every error has the value it has there.
                    case Outcome of
                        {ok, Result} ->
                            Result;
                        _ ->
                            class_method_result(
                                ClassPid, Selector, Args, outcome_reply(Outcome)
                            )
                    end
            end;
        _DeclineOrDead ->
            in_caller_declined(ClassPid, Selector, Args, Timeout, Otherwise, Verdict)
    end.

%% `Verdict` is the memo's answer (`false` for a dead or remote class): the
%% via-process route reads the walk's outcome off it instead of walking again.
-spec in_caller_declined(
    pid(),
    selector(),
    list(),
    call_timeout(),
    via_process | fun(() -> term()),
    boolean() | verdict()
) -> term().
in_caller_declined(ClassPid, Selector, Args, Timeout, via_process, {named_spawn, _}) ->
    beamtalk_class_dispatch_caller:spawn_actor(ClassPid, Selector, Args, Timeout);
in_caller_declined(ClassPid, Selector, Args, Timeout, via_process, Verdict) ->
    class_send_via_process(ClassPid, Selector, Args, Timeout, Verdict);
in_caller_declined(_ClassPid, _Selector, _Args, _Timeout, Otherwise, _Verdict) ->
    Otherwise().

%% Today's routing for a send the caller may not run itself (ADR 0142 §2).
%% `Verdict` is the class-method memo's answer for this send (`false`: the class
%% is dead or remote), so the class-side walk is not repeated here.
-spec class_send_via_process(pid(), selector(), list(), call_timeout(), boolean() | verdict()) ->
    term().
%% There is no unguarded direct call here (BT-4301): `in_caller_owner/2`
%% already ran every class method the caller may run, so anything left is a
%% process-bound selector, a selector no class method answers (the `Class`
%% protocol), or a send made before the runtime is ready. Only a class's send to itself
%% takes the first clause below.
class_send_via_process(ClassPid, Selector, Args, _Timeout, Verdict) when ClassPid =:= self() ->
    class_send_from_own_process(Selector, Args, Verdict);
class_send_via_process(ClassPid, Selector, Args, Timeout, Verdict) ->
    class_send_with_recovery(ClassPid, Selector, fun(P) ->
        %% The restarted pid of a crash-recovery retry is a different process:
        %% ask the memo about it afresh. The first attempt reuses the send's
        %% verdict. (BT-6495: `retry_after_class_exit/6`, the retry of a send that
        %% is already in `class_method_call/4`, takes no verdict at all: it is the
        %% via-process route, and the process runs any class method correctly, so
        %% the memo could only choose a faster in-caller run, never a different
        %% answer. A class method bound to the class process may therefore run twice
        %% when its class is killed mid-send: see ADR 0162.)
        PVerdict =
            case P =:= ClassPid of
                true ->
                    Verdict;
                false ->
                    local_class_alive(P) andalso
                        class_method_owner(P, indexed_name(P), Selector, Timeout)
            end,
        class_send_dispatch(P, Selector, Args, Timeout, PVerdict)
    end).

-doc """
ADR 0142 §1-§2 (BT-4300): may the caller run `Selector` sent to the class
`ClassName` itself? `{owner, ClassName, Tag, Module, DefiningClass,
DefiningModule, FunName}` when all of these hold, else `decline` (take
`class_send_via_process/5`):

- the class is local and alive;
- `class_method_owner/4` (memoised) resolves the defining class: the
  selector is not process-bound (the generated list, ADR 0153 §5) and the
  class-process lookup would answer it with a class method;
- the runtime is ready (`beamtalk_class_shadow_flags:is_ready/0`).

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
in_caller_owner(ClassName, Selector) ->
    %% Alive before the memo is consulted: a send to a dead incarnation takes
    %% the crash recovery path and never derives a memo from a class mid-init.
    %% Readiness only, never the derived flag (BT-5267): this runs under a tag
    %% lock in `static_call_ref/4`, and must take no lock itself. Nor may it wait for
    %% a class that is starting (BT-6781): the registrar takes that lock to publish the row.
    %% It declines, and the dynamic send waits with no lock held.
    ClassPid = beamtalk_class_registry:whereis_class(ClassName),
    case
        is_pid(ClassPid) andalso local_class_alive(ClassPid) andalso
            class_method_owner(ClassPid, ClassName, Selector, nowait)
    of
        {owner, ClassName, Tag, Module, DefiningClass, DefiningModule, FunName, _DefiningTag} ->
            case beamtalk_class_shadow_flags:is_ready() of
                true -> {owner, ClassName, Tag, Module, DefiningClass, DefiningModule, FunName};
                false -> decline
            end;
        _DeclineOrDead ->
            decline
    end.

-doc """
The class-method owner memo, `[ClassName | Selector]` in
`beamtalk_class_derived_cache` (ADR 0142 §2, the BT-4109 `resolve_owner`
pattern of `beamtalk_dispatch`). Keyed by the class name (ADR 0167 §2): every write that
gives the name to another class, or takes it away, is a metadata write, which flushes the
cache. The key has no leading tag (BT-5267): it is built and copied out of ETS on every
send, and an improper list, the smallest pair there is, collides with no other key.

`ClassPid` is the class's process, asked only on a miss. `ClassName` is `undefined` for a
class that the pid index does not know yet (a send to a pid of a class that is starting):
it is waited for as below, and the memo is then read under its name.

Derived by walking the chain exactly as the class process does
(`handle_class_method_call/5`), through the one class-side walk
`find_class_side_method/3`: at the receiving class and each ancestor, a
the class's methods from its published selector list, which includes ADR 0084
runtime funs, so a runtime fun at an ancestor counts as that ancestor's method
(and is applied from the fun store by `apply_class_method_body/7`).

`decline` is memoised too (process-bound selector, no class method in the
chain or a fact unpublished): the next metadata
write flushes it. A pid with no registered class, or a class with no metadata
row, is never memoised. Every input is a class-metadata row field whose
writers invalidate the cache after the write lands: `publish/3` and `publish_update/2` (selectors, superclass,
module, process-bound selectors).

A class process holds its registered name before `beamtalk_class_registrar` publishes the
class, so a send can reach one that is not there yet (BT-6781). Its chain walk would find nothing, since readers
by name do not see that class yet (`beamtalk_class_metadata:is_published/1`), and the
send would answer `does_not_understand` for a method the class has. So on a memo miss the
caller first waits for the start (`started_class_name/3`), for at most `Wait`, the send's
timeout; a hit costs nothing more. With `nowait` such a class answers `decline`, for a caller that holds a lock the start needs.
""".
-spec class_method_owner(
    pid(), class_name() | undefined, selector(), call_timeout() | nowait
) -> verdict().
class_method_owner(ClassPid, undefined, Selector, Wait) ->
    case awaited_class_name(ClassPid, Selector, Wait) of
        {ok, ClassName} -> class_method_owner(ClassPid, ClassName, Selector, Wait);
        not_found -> decline
    end;
class_method_owner(ClassPid, ClassName, Selector, Wait) ->
    %% BT-5987: `fetch_cold/2` keeps this send path's read budget at the
    %% generation plus the definer's flag (BT-5267).
    beamtalk_class_derived_cache:fetch_cold(
        [ClassName | Selector],
        fun() -> compute_class_method_owner(ClassPid, ClassName, Selector, Wait) end
    ).

-spec compute_class_method_owner(pid(), class_name(), selector(), call_timeout() | nowait) ->
    {cache | nocache, verdict()}.
compute_class_method_owner(ClassPid, ClassName, Selector, Wait) ->
    case awaited_class_name(ClassPid, Selector, Wait) of
        {ok, ClassName} ->
            compute_class_method_owner_of(ClassName, Selector);
        {ok, NewName} ->
            %% Renamed since the send resolved its name: the class goes on answering, and
            %% nothing is remembered under a name it no longer has.
            {_, Verdict} = compute_class_method_owner_of(NewName, Selector),
            {nocache, Verdict};
        not_found ->
            {nocache, decline}
    end.

-spec awaited_class_name(pid(), selector(), call_timeout() | nowait) ->
    {ok, class_name()} | not_found.
awaited_class_name(ClassPid, _Selector, nowait) ->
    published_class_name(ClassPid);
awaited_class_name(ClassPid, Selector, default) ->
    started_class_name(ClassPid, Selector, class_method_call_timeout(Selector));
awaited_class_name(ClassPid, Selector, Timeout) ->
    started_class_name(ClassPid, Selector, Timeout).

%% The name of the class at `ClassPid` once the class is there (BT-6781). A class process
%% holds its registered name a moment before `beamtalk_class_registrar` publishes the class;
%% `beamtalk_class_registrar:sync/1` answers after the request that does. `not_found` when the
%% class died, is being removed or is the calling process. A class that is still not there
%% after `Timeout` raises a `timeout` that says so.
%%
%% Never call it holding a tag lock (`beamtalk_class_shadow_flags:with_tag_lock/2`), which the
%% registrar takes to publish the row: `in_caller_owner/2` runs under it, so it does not wait.
-spec started_class_name(pid(), selector(), timeout()) -> {ok, class_name()} | not_found.
started_class_name(ClassPid, Selector, Timeout) ->
    case published_class_name(ClassPid) of
        {ok, _} = Found ->
            Found;
        not_found ->
            case is_starting(ClassPid) of
                true -> await_started_class_name(ClassPid, Selector, Timeout);
                false -> not_found
            end
    end.

-spec await_started_class_name(pid(), selector(), timeout()) -> {ok, class_name()} | not_found.
await_started_class_name(ClassPid, Selector, Timeout) ->
    case beamtalk_class_registrar:sync(Timeout) of
        {error, timeout} -> raise_class_loading(ClassPid, Selector, Timeout);
        _ -> published_class_name(ClassPid)
    end.

%% Whether a class pid with no row is a class being started: it holds a class's
%% registered name, and no removal of that class (which drops the row too) is running.
-spec is_starting(pid()) -> boolean().
is_starting(ClassPid) ->
    case beamtalk_class_registry:registered_class_name(ClassPid) of
        unknown -> false;
        ClassName -> not beamtalk_class_removal:in_progress(ClassName)
    end.

-spec raise_class_loading(pid(), selector(), timeout()) -> no_return().
raise_class_loading(ClassPid, Selector, Timeout) ->
    ClassName = beamtalk_class_registry:registered_class_name(ClassPid),
    Error = beamtalk_error:new(
        timeout, ClassName, Selector, <<"Send the message again once the class has loaded">>
    ),
    Message = beamtalk_error:format_text("~ts is still loading after ~tp ms", [ClassName, Timeout]),
    beamtalk_error:raise(beamtalk_error:with_message(Error, Message)).

-spec published_class_name(pid()) -> {ok, class_name()} | not_found.
published_class_name(ClassPid) ->
    case beamtalk_class_registry:class_name_for_pid(ClassPid) of
        {ok, ClassName} = Found ->
            case beamtalk_class_metadata:is_published(ClassName) of
                true -> Found;
                false -> not_found
            end;
        not_found ->
            not_found
    end.

-spec compute_class_method_owner_of(class_name(), selector()) ->
    {cache | nocache, verdict()}.
compute_class_method_owner_of(ClassName, Selector) ->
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
            %% (the BT-4073 skip). A class with no metadata row yet is still
            %% registering, so it takes the class process.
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

Eligible when the class's baked `direct_constructors` lists the selector, the
class names a module and has no runtime-installed class-method funs (the
`beamtalk_class_metadata:lookup_direct_constructor/2` gates),
`beamtalk_class_shadow_flags:direct_call_ok/2` holds for the class (no ADR
0084 runtime fun; BT-4409), and the module exports `new` at the right
arity (`new/0` for `new`, `new/1` for `new:` with a map argument). For `new:`,
no ancestor may define a user class-side `new:`
(`beamtalk_class_metadata:chain_has_user_new1/1`, from the facts the
ancestors publish). A non-map `new:` argument is never eligible: the
gen_server path reproduces the legacy `IsConstructible = false` fallback and
the `new: expects a Dictionary argument` error there.

The class's own verdict is generated metadata (Rust's `direct_constructors`),
never re-derived here: the baked `new:` entry only says the class's own
synthesized `new:` is eligible (Rust also folds in the chain as it was at
compile time, which can only keep it off). The chain is decided at run time
(BT-4409), so an ancestor reloaded with a user `new:` is honoured by an
already-loaded descendant without recompiling it, and dropping it again
brings the fast path back. `new` needs no chain check because `new/0` is
itself the override slot (a custom `new` compiles to, or delegates from, it),
so the direct call and the gen_server path reach the same function either
way.

The class's tag and module (or the decline) are memoised per class name and
selector in `beamtalk_class_derived_cache` (`{direct_constructor, ClassName,
Selector}`), flushed by every class-metadata write; `direct_call_ok/2` (one
`persistent_term` read) and the export check run on every send. The export
check only sees loaded code, so a class whose module nobody has touched yet
takes one gen_server fallback (which loads it) before going direct.

`beamtalk_class_shadow_flags:static_call_target/4` installs a static `new`
call key only while this answers `{ok, Module}` for the call site's module
(BT-4409): one rule for both paths.
""".
-spec lookup_direct_constructor(class_name() | undefined, selector(), list()) ->
    {ok, module()} | error.
lookup_direct_constructor(undefined, _Selector, _Args) ->
    error;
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
    case beamtalk_class_metadata:lookup_direct_constructor(ClassName, Selector) of
        {ok, Module} ->
            case
                (Selector =:= 'new:' andalso
                    beamtalk_class_metadata:chain_has_user_new1(ClassName)) orelse
                    (Selector =:= new andalso
                        beamtalk_class_metadata:inherits_user_class_new(ClassName))
            of
                true -> error;
                false -> {ok, receiver_tag(ClassName), Module}
            end;
        error ->
            error
    end.

-doc """
A send to a class from inside that class's own process (BT-4262).

When only the `Class` chain can answer `Selector` (no
local, inherited or runtime-installed class method:
the `{class_chain, _}` memo
verdict, the external send's own check), the class process's own lookup would miss and fall
through to the class-object protocol (`Class -> Behaviour ->
...`). That protocol runs as instance methods of the class object, not as a
class method, so it answers here, in this process, through
`class_self_protocol_fallthrough/4`: the same path a class-side `self`
send takes (BT-4252). This is what lets a Beamtalk-bodied protocol method
that sends to its receiver (`Class>>printString => self name asString`)
answer when it runs in the class process.

The instance-field reflection sends (`hasField:`, `clearField:`,
`fieldAt:`, `fieldAt:put:`) are not part of that protocol (ADR 0153
decision 7, BT-5155): unless the class defines one as a class method, the
fallthrough refuses them and the send raises `does_not_understand`.

A selector the class itself understands would run one of its own class
methods re-entrantly, which has no safe route, so it still raises the
structured `dispatch_error` (`handle_class_self_call/1`). So does a protocol
primitive that changes the class (`removeFromSystem`, `renameTo:`, `doc:`,
...): `beamtalk_behaviour_intrinsics` refuses it up front, before any side
effect.
""".
-spec class_send_from_own_process(selector(), list(), boolean() | verdict()) ->
    term() | no_return().
class_send_from_own_process(Selector, Args, {class_chain, ClassName}) ->
    ClassSelf = beamtalk_class_object:new(ClassName),
    beamtalk_class_dispatch_self:class_self_protocol_fallthrough(
        ClassName, Selector, Args, ClassSelf
    );
class_send_from_own_process(Selector, _Args, _Verdict) ->
    handle_class_self_call(Selector).

%% The name of the class whose process this is, from the pid reverse index
%% (`'the class'` if none), for an error raised in that process.
-spec own_class_name() -> atom().
own_class_name() ->
    case beamtalk_object_class_read:own_class_name() of
        undefined -> 'the class';
        ClassName -> ClassName
    end.

-doc """
Report a class-method self-send that would deadlock.

The four instantiation selectors are short-circuited above; anything else
sent to a class from inside that class's own process has no safe route, so
raise a structured `dispatch_error` naming the deadlock instead of letting
`gen_server:call/2` exit with an opaque `calling_self` tuple.
""".
-spec handle_class_self_call(selector()) -> no_return().
handle_class_self_call(Selector) ->
    handle_class_self_call(Selector, <<>>).

%% `handle_class_self_call/1` with `Note` appended to the hint (a binary; empty
%% for none).
-spec handle_class_self_call(selector(), binary()) -> no_return().
handle_class_self_call(Selector, Note) ->
    ClassName = own_class_name(),
    Error0 = beamtalk_error:new(dispatch_error, ClassName, Selector),
    %% Built with atom_to_binary rather than io_lib:format on purpose. A badarg
    %% escaping from *inside* error construction is especially nasty here: the
    %% FFI boundary treats it as a genuine badarg, retries the whole call with
    %% charlist-coerced arguments, and the caller ends up seeing an unrelated
    %% type_error from whichever guard the coerced arguments happen to miss.
    Error1 = beamtalk_error:with_hint(
        Error0,
        iolist_to_binary([
            <<"Sending '">>,
            atom_to_binary(Selector, utf8),
            <<"' to '">>,
            atom_to_binary(ClassName, utf8),
            <<
                "' from inside one of its own class methods would deadlock "
                "(gen_server:call to self). This usually means a block passed to a "
                "class method is messaging that same class again; read what you "
                "need before the call, or hold the resource yourself instead of "
                "using the block form."
            >>,
            Note
        ])
    ),
    beamtalk_error:raise(Error1).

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
    class_side_dispatch_found(
        ClassName, Selector, Args, find_class_super_method(Selector, ClassName), ClassSelf, false
    ).

-doc """
Run the nearest ancestor's class-side `new` for `ClassName` in this process
(BT-4738): what a class-side `self new` does when `ClassName` has no `new` of
its own and inherits a user `class new` (`beamtalk_class_metadata:inherits_user_class_new/1`).
The receiver (`self`) stays `ClassName`'s class object. `skip` when the chain
walk finds no `new` (a stale fact), so the caller falls back to the synthesized
constructor, like an external `new` (`beamtalk_class_constructor`).
""".
-spec inherited_class_new(class_name()) -> {ok, term()} | skip.
inherited_class_new(ClassName) ->
    case find_class_super_method(new, ClassName) of
        not_found ->
            skip;
        Found ->
            case beamtalk_class_registry:resolve_class_object(ClassName) of
                undefined ->
                    skip;
                ClassSelf ->
                    {ok, class_side_dispatch_found(ClassName, new, [], Found, ClassSelf)}
            end
    end.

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
(`handle_class_method_call/5`), the in-caller owner memo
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
                %% A class that is down is unavailable, not absent (BT-6490): a send that
                %% reaches it raises the restart-limit error, whether or not it holds the
                %% selector. A class whose process is only restarting is not down.
                ok = beamtalk_class_registry:raise_if_down(AncestorName),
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

A send that no class-side method can answer skips the class process (BT-4073):
when the memo's verdict is `{class_chain, ClassName}` (no local or inherited
class method and no runtime-installed class-method fun for the selector, found
by the one walk `derive_class_method_owner/3` makes and caches), the
`Class`/`Behaviour` method runs in the caller straight away, exactly as it
would after the gen_server replied `{error, not_found}`. A `{test_run, _}` verdict runs the
tests for the caller, and a `{named_spawn, _}` one starts the actor there, without the class
process either (ADR 0167 §3).

A class with no metadata row yet (still registering), a pid with no registered
class, or a dead class process has no such verdict and takes the gen_server
path, so registration races and crash recovery (`class_send_with_recovery/3`)
are unchanged.
""".
-spec class_send_dispatch(pid(), selector(), list(), call_timeout(), boolean() | verdict()) ->
    term().
class_send_dispatch(ClassPid, Selector, Args, _Timeout, {class_chain, ClassName}) ->
    class_chain_send(ClassPid, ClassName, Selector, Args);
class_send_dispatch(ClassPid, Selector, Args, Timeout, {test_run, ClassName}) ->
    class_reply(
        beamtalk_class_dispatch_caller:run_tests(ClassPid, ClassName, Selector, Args, Timeout)
    );
class_send_dispatch(ClassPid, Selector, Args, Timeout, {named_spawn, _ClassName}) ->
    beamtalk_class_dispatch_caller:spawn_actor(ClassPid, Selector, Args, Timeout);
class_send_dispatch(ClassPid, Selector, Args, Timeout, _Verdict) ->
    case beamtalk_class_constructor:is_constructor(Selector) of
        true ->
            %% `startLink` and `startLink:` (`new` and `new:` have their own clauses of
            %% `class_send_plain/5`): not proven to create nothing, so the class's
            %% constructor owner runs them (ADR 0167 §4).
            class_method_result(
                ClassPid,
                Selector,
                Args,
                beamtalk_class_dispatch_caller:construct(
                    ClassPid, class_method, Selector, Args, Timeout
                )
            );
        false ->
            class_method_call(ClassPid, Selector, Args, Timeout)
    end.

-doc """
Run a class-object send through the `Class` chain in the caller
(`try_class_chain_fallthrough/3`), raising `does_not_understand` on `ClassName`
when the chain does not define `Selector` either. Shared by the gen_server
path's `{error, not_found}` reply and the BT-4073 skip.
""".
-spec class_chain_send(pid(), class_name(), selector(), list()) -> term().
class_chain_send(ClassPid, ClassName, Selector, Args) ->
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
                    class_send_to(
                        ClassPid, ClassName, 'doesNotUnderstand:args:', [Selector, Args], default
                    );
                none ->
                    Error = beamtalk_error:new(
                        does_not_understand,
                        ClassName,
                        Selector,
                        <<"Class does not understand this message">>
                    ),
                    beamtalk_error:raise(Error)
            end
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

-doc "Ask the class process to run a class method (`class_method_call`).".
-spec class_method_call(pid(), selector(), list(), call_timeout()) -> term().
class_method_call(ClassPid, Selector, Args, default) ->
    class_method_call(ClassPid, Selector, Args, class_method_call_timeout(Selector));
class_method_call(ClassPid, Selector, Args, Timeout) ->
    %% Try user-defined class methods before raising does_not_understand.
    %% ADR 0081: pass the caller's session context explicitly in the
    %% message instead of having the class gen_server copy our whole process
    %% dictionary via `process_info/2`. We read our own two keys cheaply with
    %% `get/1` here and the receiving clause seeds from the tuple.
    %% BT-4556: running out of `Timeout` waiting for this class process raises
    %% the structured `timeout` error an actor send raises, not the raw
    %% `gen_server:call` exit. Only this call's own timeout is translated: the
    %% `[ClassPid | _]` match leaves any other exit unchanged.
    %% BT-6472: the class is named, and its removals counted, before the call: once the
    %% process has gone its reverse-index row may be gone too.
    Name = name_before_call(ClassPid),
    Generation = removal_generation(Name),
    {LivePid, Reply} =
        try
            {ClassPid, class_process_call(ClassPid, class_method_call, Selector, Args, Timeout)}
        catch
            exit:{timeout, {gen_server, call, [ClassPid | _]}} ->
                raise_class_timeout(ClassPid, Selector, Timeout);
            exit:{Gone, {gen_server, call, [ClassPid | _]}} when
                Gone =:= killed; Gone =:= normal; Gone =:= shutdown
            ->
                retry_after_class_exit(ClassPid, Name, Generation, Selector, Args, Timeout)
        end,
    class_method_result(LivePid, Selector, Args, Reply).

%% The class `ClassPid` is for, from its reverse-index row, or from the record a
%% removal leaves when it takes the row (BT-6776).
-spec name_before_call(pid()) -> class_name() | undefined.
name_before_call(ClassPid) ->
    case beamtalk_object_class_read:class_name_or_undefined(ClassPid) of
        undefined ->
            case beamtalk_class_registry:removed_class_name(ClassPid) of
                {ok, Removed} -> Removed;
                not_found -> undefined
            end;
        Name ->
            Name
    end.

-spec removal_generation(class_name() | undefined) -> non_neg_integer().
removal_generation(undefined) -> 0;
removal_generation(ClassName) -> beamtalk_class_removal:generation(ClassName).

-doc """
The class process ended under a `class_method_call` (BT-6472; the rule is on
`class_send/3`): raise `class_not_found` when the class was removed, else resolve the
name again, which waits for a restart, and call the restarted process once. Answers the
pid that replied with its reply.
""".
-spec retry_after_class_exit(
    pid(), class_name() | undefined, non_neg_integer(), selector(), list(), timeout()
) -> {pid(), term()}.
retry_after_class_exit(_ClassPid, undefined, _Generation, Selector, _Args, _Timeout) ->
    raise_class_gone(unknown, Selector);
retry_after_class_exit(ClassPid, ClassName, Generation, Selector, Args, Timeout) ->
    ok = require_not_removed(ClassName, Generation, Selector),
    case beamtalk_class_registry:recover_class(ClassName) of
        {ok, NewPid} when NewPid =/= ClassPid ->
            %% A removal can begin between the check and the resolve, and the resolve then
            %% answers the process being stopped: check again.
            ok = require_not_removed(ClassName, Generation, Selector),
            try
                {NewPid, class_process_call(NewPid, class_method_call, Selector, Args, Timeout)}
            catch
                exit:{timeout, {gen_server, call, [NewPid | _]}} ->
                    raise_class_timeout(NewPid, Selector, Timeout);
                exit:{Gone, {gen_server, call, [NewPid | _]}} when
                    Gone =:= killed; Gone =:= normal; Gone =:= shutdown; Gone =:= noproc
                ->
                    ok = require_not_removed(ClassName, Generation, Selector),
                    raise_class_gone(ClassName, Selector)
            end;
        {error, Reason} when
            element(1, Reason) =:= restart_limit;
            Reason =:= in_class_process;
            Reason =:= unregistered_alive;
            Reason =:= killed
        ->
            %% BT-6495: the class still exists, so `class_not_found` would be wrong.
            beamtalk_class_dispatch_recovery:raise_not_recovered(ClassName, Selector, Reason);
        _NotRestarted ->
            %% A removal can mark the class between the first check and the resolve
            %% (BT-6499): the class is gone once the removal returns.
            ok = require_not_removed(ClassName, Generation, Selector),
            raise_class_gone(ClassName, Selector)
    end.

%% BT-6495: the class exists but this send cannot reach a process for it now. Not
%% `class_not_found` (that is kept for a class that is gone); `Reason` is the registry's
%% answer, in the details.
-spec raise_class_unavailable(
    class_name(),
    selector(),
    in_class_process
    | unregistered_alive
    | killed
    | {constructor_owner, term()}
    | {constructor_owner_not_started, term()}
) ->
    no_return().
raise_class_unavailable(ClassName, Selector, Reason) ->
    Message =
        case Reason of
            in_class_process ->
                <<"Class has no process and cannot be restarted from inside a class process">>;
            unregistered_alive ->
                <<"Class is being renamed or reloaded and has no registered process yet">>;
            killed ->
                <<"Class was killed again as fast as it restarted">>;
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

-spec require_not_removed(class_name(), non_neg_integer(), selector()) -> ok.
require_not_removed(ClassName, Generation, Selector) ->
    case beamtalk_class_removal:changed_since(ClassName, Generation) of
        true ->
            ok = await_removal(ClassName),
            raise_class_gone(ClassName, Selector);
        false ->
            ok
    end.

%% BT-6499: a class whose removal is in flight still has its row, so `class_not_found` is
%% answered once the removal returns, never at its mark (a read after the answer would
%% otherwise still find the class). A class process does not wait: the removal may be
%% stopping it, and the wait would last to the deadline. Nor does the class's constructor
%% owner, which a removal stops too.
-spec await_removal(class_name()) -> ok.
await_removal(ClassName) ->
    case
        beamtalk_class_registry:in_class_process() orelse
            beamtalk_constructor_owner:is_owner_of(ClassName)
    of
        false ->
            _ = beamtalk_class_removal:await(ClassName),
            ok;
        true ->
            ok
    end.

-spec raise_class_gone(class_name() | unknown, selector()) -> no_return().
raise_class_gone(ClassName, Selector) ->
    beamtalk_error:raise(
        beamtalk_error:new(
            class_not_found,
            ClassName,
            Selector,
            <<"Class was removed or its process ended while the message was sent">>
        )
    ).

-doc """
The one `gen_server:call` that asks a class process to run a class method:
`Tag` is `class_method_call` (`Target sel`) or `metaclass_method_call`
(`Target class sel`), which the class process answers identically
(`beamtalk_object_class:handle_call/3`). ADR 0081: the caller's session context
travels in the message instead of the class gen_server copying our whole process
dictionary via `process_info/2`. A timeout leaves as the raw `gen_server:call`
exit; `class_method_call/4` translates it (BT-4556), the metaclass send does not.
""".
-spec class_process_call(
    pid(), class_method_call | metaclass_method_call, selector(), list(), timeout()
) ->
    term().
class_process_call(ClassPid, Tag, Selector, Args, Timeout) ->
    gen_server:call(ClassPid, {Tag, Selector, Args, local_session_context()}, Timeout).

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
Raise the structured `timeout` error for a class method the class process did
not answer within `Timeout` milliseconds (BT-4556).
""".
-spec raise_class_timeout(pid(), selector(), timeout()) -> no_return().
raise_class_timeout(ClassPid, Selector, Timeout) ->
    case is_loading(ClassPid) of
        true -> raise_class_loading(ClassPid, Selector, Timeout);
        false -> raise_class_busy(ClassPid, Selector, Timeout)
    end.

%% Whether the class is being started, or has put requests off until its module is
%% loaded (BT-6804).
-spec is_loading(pid()) -> boolean().
is_loading(ClassPid) ->
    case published_class_name(ClassPid) of
        {ok, _} -> beamtalk_object_class:is_waiting_for_code(ClassPid);
        not_found -> is_starting(ClassPid)
    end.

-spec raise_class_busy(pid(), selector(), timeout()) -> no_return().
raise_class_busy(ClassPid, Selector, Timeout) ->
    %% The registry's pid index only: `class_name_safe/1` falls back to a
    %% `gen_server:call` into the class process, which has just shown it is
    %% busy.
    ClassName =
        case beamtalk_class_registry:class_name_for_pid(ClassPid) of
            {ok, Name} -> Name;
            not_found -> unknown
        end,
    Error = beamtalk_error:new(
        timeout,
        ClassName,
        Selector,
        <<"The class method may legitimately take longer: send it with a longer timeout">>
    ),
    Message = beamtalk_error:format_text("Class process did not answer within ~tp ms", [Timeout]),
    Error1 = beamtalk_error:with_message(Error, Message),
    beamtalk_exception_handler:reraise(Error1).

-doc """
The default bound on a class-process `class_method_call` (BT-4556 exposes an
override through `class_send/4`). Class methods can do arbitrary I/O (HTTP,
file, database), so the default must accommodate network latency; test
selectors get 5 minutes because a full suite can run hundreds of tests
sequentially.
""".
-spec class_method_call_timeout(selector()) -> timeout().
class_method_call_timeout(Selector) ->
    case is_test_execution_selector(Selector) of
        true -> 300000;
        false -> 60000
    end.

-doc """
Interpret a class method's reply (`{ok, Result}`, `{error, _}`), from the
class process or from `in_caller_or/6` (ADR 0142), as the send's result.
""".
-spec class_method_result(pid(), selector(), list(), term()) -> term().
class_method_result(ClassPid, Selector, Args, {error, not_found}) ->
    %% BT-3820: resolve the name from the metadata ETS rows, not by calling back
    %% into ClassPid. The `class_method_call` above already waited for the class
    %% process; a second `gen_server:call` here re-queues behind whatever else
    %% the class process is serving and times out when it is busy.
    class_chain_send(
        ClassPid, beamtalk_object_class_read:class_name_safe(ClassPid), Selector, Args
    );
class_method_result(_ClassPid, _Selector, _Args, Reply) ->
    class_reply(Reply).

-doc """
Interpret a class method's reply other than `{error, not_found}` (which each
send answers its own way: the `Class` chain for a class send, the `Metaclass`
chain for a metaclass send). Shared by both, so a method raises the same value
whichever tag asked.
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
    %% the dispatched class method surfaces here as the class gen_server's
    %% error reply. Re-raise it as the `{beamtalk_script_exit, N}` *throw*
    %% in the caller's (eval/dispatch worker's) process, so that worker
    %% reports the status and ends the session — instead of
    %% unwrap_class_call/1 wrapping it as an ordinary method failure.
    throw(ScriptExit);
class_reply({error, Nlr}) when ?IS_NLR(Nlr) ->
    %% A `^` inside a block that this class method ran on our
    %% behalf. The matching catch frame is in *our* process — the class
    %% gen_server had no frame holding that token, so its reply is the only
    %% way the signal can get back here. Re-throw so the enclosing method
    %% unwinds as it would have without the process hop; without this the
    %% raw `{'$bt_nlr', ...}` tuple surfaces to user code as an error value.
    %% A metaclass receiver (`SomeClass class class`, which
    %% `beamtalk_behaviour_intrinsics:classClass/1` tags `'Metaclass'`) needs
    %% it for the same reason.
    throw(Nlr);
class_reply(Other) ->
    unwrap_class_call(Other).

-doc """
Send a message to a metaclass object (ADR 0036).

Routes messages on metaclass objects (`{'$beamtalk_metaclass', Name}`) through:
  1. `{metaclass_method_call, Selector, Args, SessionCtx}` to the class
     gen_server via `gen_server:call/2` — resolves user-defined class methods
     (e.g. `withAll:`) via the superclass chain (ADR-0036 Phase 2). `SessionCtx`
     carries the caller's session context explicitly.
  2. Fallthrough to `beamtalk_dispatch:lookup/5` starting at 'Metaclass', which
     walks the Metaclass → Class → Behaviour → Object → ProtoObject chain for
     built-in messages (`new`, `class`, etc.).

The process is the described class's (virtual tag approach, ADR 0013), resolved by name
as `class_object_send/4` resolves it, and the receiver the methods see is the metaclass
object of the class that answers.
""".
-spec metaclass_object_send(class_name(), selector(), list()) -> term().
%% `self class <msg>` inside a class method can reach `metaclass_send_to/4` with
%% Pid =:= self() (the class gen_server calling itself). A plain
%% gen_server:call on the instantiation selectors would deadlock; short-circuit
%% the spawn/new family via the process-dictionary-backed helpers used by
%% `self new` / `self spawnAs:`, and raise a clear error for everything else.
%% BT-6291: `liveName` is answered from the class rows, as for a class
%% object (`class_object_send/4`), so a removed class's metaclass answers `nil`. It sends
%% no message, so `self class liveName` inside the class's own process answers too.
metaclass_object_send(HeldName, 'liveName', []) ->
    beamtalk_class_object:live_name(beamtalk_class_object:new_meta(HeldName));
metaclass_object_send(HeldName, Selector, Args) ->
    case beamtalk_class_registry:whereis_class(HeldName) of
        ClassPid when is_pid(ClassPid) ->
            metaclass_send_to(ClassPid, HeldName, Selector, Args);
        undefined ->
            beamtalk_class_dispatch_recovery:send_by_name(HeldName, Selector, fun(
                ClassPid, ClassName
            ) ->
                metaclass_send_to(ClassPid, ClassName, Selector, Args)
            end)
    end.

-spec metaclass_send_to(pid(), class_name(), selector(), list()) -> term().
metaclass_send_to(ClassPid, _ClassName, Selector, Args) when ClassPid =:= self() ->
    beamtalk_class_dispatch_recovery:handle_metaclass_self_call(Selector, Args);
metaclass_send_to(ClassPid, ClassName, Selector, Args) ->
    %% Wrap in crash recovery, same as class_send.
    class_send_with_recovery(ClassPid, Selector, fun(P) ->
        %% The class can have been renamed when the recovery calls this again.
        Name =
            case indexed_name(P) of
                undefined -> ClassName;
                Current -> Current
            end,
        metaclass_send_dispatch(P, Selector, Args, beamtalk_class_object:new_meta(Name))
    end).

-doc "Dispatch a metaclass method call (the main logic for `metaclass_object_send/3`).".
-spec metaclass_send_dispatch(
    pid(), atom(), list(), beamtalk_class_object:metaclass_object()
) -> term().
metaclass_send_dispatch(Pid, Selector, Args, Self) ->
    %% ADR-0036 Phase 2: Use metaclass_method_call so that
    %% `self species withAll: x` and similar dynamic class-side sends find
    %% user-defined class methods (e.g. `withAll:`) via the proper handler.
    %% Falls through to the Metaclass chain for built-in messages (`new`, `class`, etc.).
    %% Carry the caller's session context explicitly (see
    %% class_send_dispatch/3) so the class gen_server need not copy our dictionary.
    Outcome =
        case beamtalk_class_constructor:is_constructor(Selector) of
            true ->
                beamtalk_class_dispatch_caller:construct(
                    Pid, class_method, Selector, Args, default
                );
            false ->
                class_process_call(Pid, metaclass_method_call, Selector, Args, 60000)
        end,
    case Outcome of
        {error, not_found} ->
            case beamtalk_dispatch:lookup(Selector, Args, Self, #{}, 'Metaclass') of
                {reply, Result, _NewState} ->
                    Result;
                {error, #beamtalk_error{kind = does_not_understand}} ->
                    ClassName = beamtalk_class_object:name(Self),
                    Error = beamtalk_error:new(
                        does_not_understand,
                        ClassName,
                        Selector,
                        <<"Metaclass does not understand this message">>
                    ),
                    beamtalk_error:raise(Error);
                {error, #beamtalk_error{kind = class_not_found}} ->
                    %% 'Metaclass' process not registered — graceful fallback.
                    Error = beamtalk_error:new(does_not_understand, 'Metaclass', Selector),
                    beamtalk_error:raise(Error);
                {error, Error} ->
                    %% A real error from a method in the chain. Wrap idempotently.
                    beamtalk_exception_handler:reraise(Error)
            end;
        Reply ->
            class_reply(Reply)
    end.

-doc """
Read this process's session context (`beamtalk_session_pid` /
`beamtalk_session_id` / `beamtalk_session_meta` / `beamtalk_entry_group_leader`)
for explicit propagation into a class-method call.

ADR 0081: the eval worker seeds these keys
(`beamtalk_repl_shell:seed_session_context/3`). Class-method dispatch hops to
the class gen_server, so factory methods like `Session current` need the
caller's context there — including the origin metadata so `Session current kind`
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
    Meta = get(beamtalk_session_meta),
    case beamtalk_refactor_support:session_author() of
        undefined -> Meta;
        Author when is_map(Meta) -> Meta#{author => Author};
        Author -> #{author => Author}
    end.

-doc """
Unwrap a class gen_server call result for use in class_send.

Translates {ok, Value} → Value, {error, Error} → re-raise as exception.
Handles both raw #beamtalk_error{} records and already-wrapped Exception
maps (from raise/1 inside handle_call). Uses reraise/1 (which wraps
idempotently).
""".
-spec unwrap_class_call(term()) -> term().
unwrap_class_call({ok, Value}) ->
    Value;
unwrap_class_call({error, Error}) ->
    beamtalk_exception_handler:reraise(Error).

-doc """
Handle a class method call from the gen_server.

User-defined class method dispatch.
For test execution (runAll, run:), spawns in a separate process
to avoid gen_server deadlock.

ADR 0032 Phase 1: Receives local class_methods (not flattened table).
Walks the superclass chain if the method is not found locally.

A class method is read back by both `class_method_call` (an ordinary
`Target sel` send) and `metaclass_method_call` (`Target class sel`), which
both funnel through this same function
(`beamtalk_object_class:dispatch_class_method/5`). Past the local table, the
superclass chain is walked by `find_class_side_method/3`.

Scope: this covers *external* sends (`Target sel` / `Target class sel`). A
`self someSelector` send from inside another class method of the same
class — `class_self_send/3` / `class_self_dispatch_local/4`, above —
walks the same chain through `find_class_side_method/3`.

Returns {reply, Result} or test_spawn or {error, not_found}.
""".
-spec handle_class_method_call(
    selector(),
    list(),
    class_name(),
    atom(),
    #{selector() => term()}
) -> {reply, term()} | test_spawn | {error, not_found}.
handle_class_method_call(Selector, Args, ClassName, Module, LocalClassMethods) ->
    case
        maps:is_key(Selector, LocalClassMethods) orelse
            registered_twin(Selector, LocalClassMethods) =/= error
    of
        true ->
            %% Local class method found — invoke directly: the receiving class
            %% is its own defining class, in `Module`.
            invoke_class_method(
                Selector, Args, beamtalk_class_object:new(ClassName), ClassName, Module
            );
        false ->
            %% Not found locally — walk the superclass chain.
            case find_inherited_or_limit(Selector, ClassName) of
                {method, DefiningClass, DefiningModule} ->
                    invoke_class_method(
                        Selector,
                        Args,
                        beamtalk_class_object:new(ClassName),
                        DefiningClass,
                        DefiningModule
                    );
                not_found ->
                    {error, not_found};
                {down, LimitError} ->
                    %% A down superclass is unavailable (BT-6490). This runs in the
                    %% receiving class's own `gen_server`, so the error is a reply: a raise
                    %% would crash the live subclass and spend its restart slots.
                    {reply, {error, LimitError}}
            end
    end.

%% The superclass walk of `handle_class_method_call/5`, with the restart-limit error of a down
%% ancestor (BT-6490) as a value.
-spec find_inherited_or_limit(selector(), class_name()) ->
    class_side_found() | {down, #beamtalk_error{}}.
find_inherited_or_limit(Selector, ClassName) ->
    case
        beamtalk_class_restart_limit:catch_down(fun() ->
            find_class_side_method(Selector, superclass_from_ets(ClassName), ClassName)
        end)
    of
        {ok, Found} -> Found;
        {down, _} = Down -> Down
    end.

-doc """
Run the class method `Selector` of the class `ClassName`, its own or inherited, in the calling process
and answer the reply of the class process, `{ok, Result}` or `{error, _}`, or `no_method`
when the class side has none, so nothing ran. Nothing is raised. For a constructor
(`beamtalk_class_constructor`): never for a `TestCase` run selector.
""".
-spec run_class_method(selector(), list(), class_name()) ->
    {ok, term()} | {error, term()} | no_method.
run_class_method(Selector, Args, ClassName) ->
    case find_class_side_body(Selector, length(Args), ClassName, not_found) of
        {ok, {{method, DefiningClass, DefiningModule}, Body}} ->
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
        {ok, not_found} ->
            no_method;
        {down, LimitError} ->
            {error, LimitError}
    end.

%% The method `run_class_method/3` runs, with its body. The two are read one after the other,
%% and a rename of the defining class, or a removal of the method, can come between them: the
%% body is gone then, and the method is looked up again. `Missing` is the method of the last
%% lookup, which had no body: found again, it is a broken class, and running it says so.
-spec find_class_side_body(selector(), arity(), class_name(), class_side_found()) ->
    {ok, not_found | {class_side_found(), {runtime_fun, fun()} | compiled}}
    | {down, #beamtalk_error{}}.
find_class_side_body(Selector, Arity, ClassName, Missing) ->
    case
        beamtalk_class_restart_limit:catch_down(fun() ->
            find_class_side_method_from_class(Selector, ClassName)
        end)
    of
        {ok, {method, DefiningClass, DefiningModule} = Found} ->
            Body = class_method_body(DefiningClass, Selector),
            case Found =:= Missing orelse has_body(Body, DefiningModule, Selector, Arity) of
                true -> {ok, {Found, Body}};
                false -> find_class_side_body(Selector, Arity, ClassName, Found)
            end;
        NotFoundOrDown ->
            NotFoundOrDown
    end.

-spec has_body({runtime_fun, fun()} | compiled, module(), selector(), arity()) -> boolean().
has_body({runtime_fun, _}, _DefiningModule, _Selector, _Arity) ->
    true;
has_body(compiled, DefiningModule, Selector, Arity) ->
    erlang:function_exported(DefiningModule, class_method_fun_name(Selector), Arity + 1).

-doc """
Invoke a class method (local or inherited), handling test execution specially.

The method runs as it is: no class-variable home is installed around it, and
nothing is read back afterwards (ADR 0153: a class has no class variables).
""".
-spec invoke_class_method(
    selector(),
    list(),
    beamtalk_class_object:class_object(),
    class_name(),
    atom()
) ->
    {reply, term()} | test_spawn.
invoke_class_method(
    Selector,
    Args,
    ClassSelf,
    DefiningClass,
    DefiningModule
) ->
    ClassName = beamtalk_class_object:name(ClassSelf),
    case
        apply_class_method_in_context(
            Selector, Args, ClassName, ClassSelf, DefiningClass, DefiningModule
        )
    of
        test_spawn -> test_spawn;
        Outcome -> {reply, outcome_reply(Outcome)}
    end.

-doc """
The reply a class method's outcome becomes (`{ok, Result}` or `{error, _}`),
whatever process ran it: the class process's `invoke_class_method/5` and the
in-caller `in_caller_or/6` (ADR 0142) share it, and `class_method_result/4`
interprets it, so a method raises the same value on either path. A foreign `^`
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
%% An `error` carries the class process's own stacktrace across the relay inside
%% the wrapped exception (`raw_stacktrace`), so the caller's trace shows where
%% it happened (BT-4829); an exception that already has one keeps it. `exit` and
%% `throw` keep their raw reason, which the caller wraps as before.
outcome_reply({error, {raised, error, Error, ST}}) ->
    {error, beamtalk_exception_handler:ensure_wrapped(error, Error, ST)};
outcome_reply({error, {raised, _ErrClass, Error, _ST}}) ->
    {error, Error}.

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
(the receiving class's real reference, built by the caller: never from
`self()` unless the caller is the class's own gen_server), and classifies any
errors into the structured variants in `class_method_outcome()`. Both
`invoke_class_method/5` (gen_server path) and `class_self_dispatch_chain/5`
(self-send path) adapt the outcome to their own caller shapes.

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
    %% return a spawn request so the caller (gen_server) can handle noreply.
    %% The self-dispatch caller translates this to a structured error.
    case is_test_execution_selector(Selector) andalso DefiningClass =:= 'TestCase' of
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
            class_method_undef(
                Body, ClassName, DefiningClass, DefiningModule, Selector, FunName, ST
            );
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
class-object receiver, and the `{class_chain, _}` verdict's decision to skip the
class process (BT-4073), so a `false` here must mean the class process's own
lookup would answer `{error, not_found}`. `SomeClass respondsTo: #sel` previously always
answered against the generic `'Class'` protocol only, because a
class's metaclass tag (`'SomeClass class'`) is virtual — never registered
as its own class in `beamtalk_class_registry`/`beamtalk_class_metadata` —
so the existing hierarchy-walk reflection helper
(`beamtalk_behaviour_intrinsics:classCanUnderstandFromName/2`) cannot be
pointed at it directly: there is no such class row to walk from. This
function instead re-implements "does dispatch find this selector" directly
against `ClassName`'s own tables, mirroring `handle_class_method_call/5`'s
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
erlang:apply will raise undef, which invoke_class_method already handles.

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
The other name of the class method `Selector` in `Selectors` (a list, or the keys of
a map), if it is there.

A selector whose function name does not fit in an atom has two names: the one in
the source, and its hash (`kw_<16-hex>`). Both give one `class_method_fun_name/1`.
The compiler uses the source name in sends and in `__beamtalk_meta/0` whenever it
fits in an atom. Before BT-6797 it used the hash in sends of a class literal and for
generated keyword constructors, from 250 bytes on. A module compiled then still
finds, and is found by, one compiled since.

Any other selector has one name, and is answered by the length and prefix test alone.
""".
-spec registered_twin(selector(), [selector()] | #{selector() => term()}) ->
    {ok, selector()} | error.
registered_twin(Selector, Selectors) ->
    case has_two_names(Selector) of
        true when is_map(Selectors) -> find_twin(Selector, maps:keys(Selectors));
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
These selectors need special handling to avoid gen_server deadlock.

`runAll`, `run:` and `run:replay:` are `TestCase`'s: a send runs the tests from the
caller (`beamtalk_class_dispatch_caller:run_tests/5`), a metaclass send answers
`test_spawn` in the class process, and `beamtalk_test_case:execute_tests/5` runs them
either way. `runAll:` and `run:method:` are `TestRunner`'s class methods (`TestCase`
defines neither), which run in the caller like any other; a class an older build
compiled still sends its own methods of these names to its class process, with the long
test timeout.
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
%%% Internal Functions — Class Process Crash Recovery
%%% ============================================================================

-doc """
Execute a class_send operation with automatic crash detection and recovery.

Wraps a gen_server call in a try/catch. If the target class process
has crashed (noproc), looks up the class name from the pid reverse index,
attempts auto-restart via `beamtalk_class_registry:restart_class/1`, and
retries the operation with the new pid. If restart fails, raises a clear error.

Only attempts recovery once to avoid infinite loops.
""".
-spec class_send_with_recovery(pid(), selector(), fun((pid()) -> term())) -> term().
class_send_with_recovery(ClassPid, Selector, Action) ->
    try
        Action(ClassPid)
    catch
        exit:{noproc, {gen_server, call, _}} ->
            beamtalk_class_dispatch_recovery:handle_class_crash_recovery(
                ClassPid, Selector, Action
            );
        exit:{noproc, _} ->
            beamtalk_class_dispatch_recovery:handle_class_crash_recovery(ClassPid, Selector, Action)
    end.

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
