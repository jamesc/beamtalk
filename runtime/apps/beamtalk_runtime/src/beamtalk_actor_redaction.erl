%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Actor System Context

-module(beamtalk_actor_redaction).
-moduledoc """
Redaction of an actor's secret state and secret messages in its
`format_status/1` (BT-4567).

An actor class declares what is secret with two class-side methods,
`class secretState` (state slot names) and `class secretSelectors` (message
selectors). The compiler reads both at compile time and bakes them into the
actor module's generated `'__beamtalk_secrets'/0`, which answers
`{Slots, Selectors}` for the class and all its superclasses (each class's
function appends its own lists to its superclass's, through
`merge_secrets/3`). Every compiled actor module exports
`format_status/1`, which calls `format_status/2` here with its own module.

No user code runs on this path: `'__beamtalk_secrets'/0` is compiled
constant data, so redaction cannot raise, hang or leak through a user
method. If anything here fails anyway, `format_status/2` fails closed: the
state, message and log are all replaced.

## What is redacted

`format_status/1` is called by `sys:get_status/1` (keys `state`, `log`) and
by `gen_server`'s crash report (keys `state`, `message`, `reason`, `log`).

- `state`: each secret slot's value becomes `<<"[redacted]">>`.
- `message`: a send of a secret selector keeps its selector but its
  arguments become `<<"[redacted]">>`.
- `log`: each `sys` log entry is redacted the same way: incoming sends,
  states, continuations, and the reply to a secret call. A reply whose
  incoming call is no longer in the log (the log is a bounded ring) is also
  redacted, since it may have answered a secret call.
- `reason` is left as is, apart from the next point.
- the secret fields of a `Value` (`class secretFields`), wherever it is in any of
  these, a class without secrets of its own included
  (`beamtalk_value_redaction`, BT-6812).

A crashing actor also gets a `proc_lib` crash report, which does not go
through `format_status/1`. The logger primary filter crash_report_filter/2
(installed when the runtime starts, BT-4666) redacts it instead: secret
sends still queued in its `messages` (the mailbox); and, in its
`dictionary`, secret-selector entries in the pending `continueWith:` queue
and secret slots in any actor state still held there (defense in depth:
every crash path uninstalls the state cell before re-raising).

A supervisor's reports name a child's start arguments (BT-6768). The same
filter redacts the values of the child class's secret slots there; see
"Start arguments" below.

Beamtalk's own views of a live actor (the Inspector, the REPL / MCP /
workspace `inspect` op) redact the secret slots with redact_process_state/2
(BT-6762), a `native:` actor's by the slots its backing module exports
(BT-6798).

The declarations protect logs and views; they are not an access control.
Anyone with Erlang access to the node can read the actor's memory:
`sys:get_state/1`, `sys:log(Pid, get)`, `sys:log(Pid, print)`, `sys:trace/2`,
`sys:log_to_file/2` and `erlang:process_info/2` show raw values (OTP gives
them no hook), and so do the process dictionary and `Debug` terms that
`sys:get_status/1` returns next to the formatted status: with `sys:log` on,
the debug term holds the raw log. Only the formatted part (the "State" and
"Logged events" data) is redacted.

## Message shapes

The request shapes recognised are those `beamtalk_actor`'s send helpers
put on the wire:

- sync call: `{Selector, Args, PropCtx}` (or `{Selector, Args}`), and
  `{'$beamtalk_wire', V, call, Selector, WireArgs, PropCtx}` from another node;
- fire-and-forget cast: `{cast, Selector, Args, PropCtx}` (or without
  `PropCtx`), and `{'$beamtalk_wire', V, cast, Selector, WireArgs, PropCtx}`;
- continuation: `{continue, {'$bt_continue', [{Selector, Args}]}}`.

A `perform:` send naming a secret selector, at any depth of nested
`perform:` forms, is treated as a send of that selector.

## Plain messages (BT-6762)

A plain message (one that reaches a `Server`'s `handleInfo:`) has no selector
of its own. An actor marks all of them secret by listing `#handleInfo:` in
`class secretSelectors`. Each one then shows as redact_plain/1 makes it: a
message that is a bare atom is kept, a tuple keeps its first element if that
is an atom (`{loaded, <<"[redacted]">>}`), a tagged Value keeps its class name
in the same form, and anything else is `<<"[redacted]">>`.

A crash report's last message has no envelope that tells a plain message from
a call's request (`{loaded, [Secret]}` has the shape of `{Selector, Args}`),
so with `#handleInfo:` listed anything without a known envelope is redacted
as a plain message.

## Answers of pending calls (ADR 0168)

The answer of a `PendingCall` reaches its sender as `{[alias | Ref], Reply}`. The
sender can't tell which selectors of the receiver are secret, so the reply is
`<<"[redacted]">>` in every actor's status, log and crash report, also when its
class declares no secrets. A death notice (`'DOWN'`) can't be told from an ordinary
monitor's, so it is a plain message.

## The end of a watched actor (ADR 0172)

The notice of `self watch: actor then: selector` names the selector and holds the
exit reason, which is `<<"[redacted]">>` if the selector is secret. It is no plain
message: `#handleInfo:` says nothing about it.

## Start arguments (BT-6768)

A child's start arguments (`supervisionSpec withArgs:`, `startChild:`) are a
map keyed by slot name, so they hold the values of secret slots. OTP writes
them out in a supervisor's `progress`, `child_terminated`, `start_error`,
`shutdown` and `shutdown_error` reports, as the child's `mfargs`, and in the
report of a supervisor that itself crashes, as its state.

The class is found from the start MFA: every shape `beamtalk_supervisor`
builds has the child's module as an argument, a capped pool's inside its
parameter map. In such a report the value under a secret slot's name is
redacted in every map, so in the reason too: a stack frame of a failed start
can hold the arguments. A `native:` actor's module has no secret metadata of
its own; its backing module's `'__beamtalk_secrets'/0` is used, where the
slots are the secret keys of the start arguments.

Arguments a supervisor passes on that are not keyed by slot name, and the
arguments of a child that is itself a supervisor, are not covered: a
supervisor class declares no secret state.

A `startChild:` request still queued in the mailbox of a dynamic supervisor that
crashes names no class. Its `proc_lib` report does: the pool's process
dictionary, which the report lists, holds the child class (BT-6798).
""".

-include("beamtalk.hrl").
-include("beamtalk_supervisor_internal.hrl").

-export([inherited_secrets/1]).
-export([format_status/2, merge_secrets/3, redact_actor_state/1, redacted/0, secret_slots/1]).
-export([
    declares_secrets/1,
    class_has_secrets/1,
    module_has_secrets/1,
    may_name_secrets/2,
    project_may_have_secrets/0,
    slots_to_show/1,
    redact_process_state/2,
    redact_start_failure/2,
    redact_supervisor_state/1
]).
-export([install_crash_report_filter/0, crash_report_filter/2]).

-define(REDACTED, ?BT_REDACTED).

%% BT-6762: listed in `class secretSelectors`, marks every plain message secret.
-define(PLAIN_MESSAGE_SELECTOR, 'handleInfo:').

%% How much of a crash's reason `may_name_secrets/2` looks through.
-define(MAX_REASON_TERMS, 20_000).
-define(BYTES_PER_TERM, 16).
%% To print one takes far longer than its size says.
-define(BIG_INTEGER, (1 bsl 256)).

%% BT-4666: the logger primary filter that redacts `proc_lib` crash reports.
-define(CRASH_FILTER_ID, beamtalk_actor_secrets).

-type secrets() :: {Slots :: [atom()], Selectors :: [atom()]}.
-export_type([secrets/0]).

-doc "The value that stands in for a redacted term.".
-spec redacted() -> binary().
redacted() -> ?REDACTED.

-doc """
The state slots `Module`'s class (with its ancestors) declares in
`class secretState`, from its compiled `'__beamtalk_secrets'/0`. Loads the
module if needed. A module without that function (a class with no secrets,
or not an actor) has none. Fails closed: a module that cannot be loaded, or
metadata of the wrong shape, raises rather than answer `[]` (BT-5191,
`JsonMapping` redaction).
""".
-spec secret_slots(module()) -> [atom()].
secret_slots(Module) ->
    case code:ensure_loaded(Module) of
        {module, Module} -> ok;
        {error, Why} -> erlang:error({secret_metadata_unavailable, Module, Why})
    end,
    case erlang:function_exported(Module, '__beamtalk_secrets', 0) of
        false ->
            [];
        true ->
            case Module:'__beamtalk_secrets'() of
                {Slots, Selectors} when is_list(Slots), is_list(Selectors) -> Slots;
                Other -> erlang:error({malformed_secret_metadata, Module, Other})
            end
    end.

-doc """
Whether the actor class of `Module` declares a secret slot, in `class secretState`
or, for a `native:` actor, in its backing module. Yes if that cannot be read.
""".
-spec declares_secrets(module()) -> boolean().
declares_secrets(Module) ->
    try
        loaded_module_slots(Module) =/= []
    catch
        _:_ -> true
    end.

-doc """
Whether the text of an error may quote a secret. `Class` is the actor that it ended, and
`Reason` the raw reason.

An error's text can come from any code that a secret was handed to, and a stack doesn't
show who handed it on: a tail call leaves no frame, and a deep stack is cut. So this is
yes as soon as any class outside the standard library declares secret slots, selectors or
fields. It is also yes if

- `Class`, the class of an error in `Reason`, or an actor module that it names declares any,
  which counts for the standard library's, too;
- the error may be from another node, whose classes aren't known here: the class or a module
  that `Reason` names isn't, or it has a pid of another node;
- `Reason` holds the request of a failed call or the arguments in a frame of a stack;
- something can't be read, or `Reason` is too big to look through.

For a view that shows less than the log (`beamtalk_actor_crash`, BT-7386); never raises.
""".
-spec may_name_secrets(atom(), term()) -> boolean().
may_name_secrets(Class, Reason) ->
    try
        names_secret([Reason], ?MAX_REASON_TERMS) orelse
            class_has_secrets(Class) orelse
            project_has_secrets()
    catch
        _:_ -> true
    end.

%% An error on the class side names the metaclass.
-spec instance_side(atom()) -> atom().
instance_side(Class) ->
    case string:split(atom_to_binary(Class), <<" class">>, trailing) of
        [Name, <<>>] -> binary_to_existing_atom(Name);
        _ -> Class
    end.

-doc """
Whether a class of the project, or of a package it uses, declares anything secret, or that
can't be told. Then the text of any error may quote a secret. Never raises.
""".
-spec project_may_have_secrets() -> boolean().
project_may_have_secrets() ->
    try
        project_has_secrets()
    catch
        _:_ -> true
    end.

-doc """
The slots that the class named `Name` has now and doesn't declare secret, for values of its
actors that were read before. None if that can't be told, as for a class that is no longer
there. A slot that has another name by now isn't one of them. Never raises.
""".
-spec slots_to_show(binary()) -> [atom()].
slots_to_show(Name) ->
    try
        Class = binary_to_existing_atom(Name),
        {ok, Module} = beamtalk_class_metadata:lookup_module(Class),
        case has_unread_secrets(Class) of
            true ->
                [];
            false ->
                Secret = loaded_module_slots(Module),
                Slots = beamtalk_behaviour_intrinsics:classAllFieldNamesByName(Class),
                [Slot || Slot <- Slots, not lists:member(Slot, Secret)]
        end
    catch
        _:_ -> []
    end.

-spec project_has_secrets() -> boolean().
project_has_secrets() ->
    beamtalk_class_metadata:foldl_modules(
        fun({Class, Module}, Found) ->
            Found orelse
                (not beamtalk_module_name:is_stdlib_module(Module) andalso
                    class_has_secrets(Class))
        end,
        false
    ) orelse
        %% An actor or a value of a class that was redefined or removed since is of the
        %% module that it was made with.
        lists:any(
            fun(Module) ->
                beamtalk_module_name:is_class_module(Module) andalso
                    not beamtalk_module_name:is_stdlib_module(Module) andalso
                    module_has_secrets(Module)
            end,
            %% Not `code:all_loaded/0`, which waits for the code server.
            erlang:loaded()
        ).

-doc """
Whether the class module `Module`, or the native module behind it, declares secret slots,
selectors or fields. Yes also if that can't be read, as for a class whose superclass was
removed: its `'__beamtalk_secrets'/0` calls the superclass's module, which is gone (BT-7436).
""".
-spec module_has_secrets(module()) -> boolean().
module_has_secrets(Module) ->
    try
        has_secrets(Module) orelse
            (case backing_module(Module) of
                none -> false;
                Native -> has_secrets(Native)
            end) orelse
            (case beamtalk_class_metadata:read_meta_detailed(Module) of
                {ok, Meta} -> maps:get(secret_fields, Meta, []) =/= [];
                none -> false
            end)
    catch
        _:_ -> true
    end.

-doc """
Whether `Class` declares secret slots, selectors or fields, or inherits them. Yes also if that
can't be read. Raises if the class isn't known here.
""".
-spec class_has_secrets(atom()) -> boolean().
class_has_secrets(Class) ->
    {ok, Module} = beamtalk_class_metadata:lookup_module(Class),
    %% A class made with `ClassBuilder` may have lists that the compiler never read.
    has_unread_secrets(Class) orelse
        module_has_secrets(Module) orelse
        beamtalk_value_redaction:declares_secrets(Class).

%% `false` for an atom that names no loaded module.
-spec has_secrets(atom()) -> boolean().
has_secrets(Module) ->
    erlang:function_exported(Module, '__beamtalk_secrets', 0) andalso
        Module:'__beamtalk_secrets'() =/= {[], []}.

%% The terms still to look at, and how many more there may be.
-spec names_secret([term()], integer()) -> boolean().
names_secret([], _Left) ->
    false;
names_secret(_Terms, Left) when Left =< 0 ->
    true;
names_secret([Term | Rest], Left) when is_atom(Term) ->
    has_secrets(Term) orelse
        (beamtalk_module_name:is_class_module(Term) andalso
            not erlang:module_loaded(Term)) orelse
        names_secret(Rest, Left - 1);
names_secret([[Head | Tail] | Rest], Left) ->
    names_secret([Head, Tail | Rest], Left - 1);
names_secret([{Behaviour, call, [_, _ | _]} | _], _Left) when
    Behaviour =:= gen_server; Behaviour =:= gen_statem
->
    true;
names_secret([{Module, Function, [_ | _], Location} | _], _Left) when
    is_atom(Module), is_atom(Function), is_list(Location)
->
    true;
names_secret([#beamtalk_error{class = Failed} = Error | Rest], Left) ->
    %% The runtime says `unknown` where it has only a process, such as one that is gone.
    (Failed =/= undefined andalso Failed =/= unknown andalso
        class_has_secrets(instance_side(Failed))) orelse
        names_secret([tuple_to_list(Error) | Rest], Left - 1);
names_secret([Term | Rest], Left) when is_tuple(Term) ->
    names_secret([tuple_to_list(Term) | Rest], Left - 1);
names_secret([Term | Rest], Left) when is_map(Term) ->
    map_size(Term) > Left orelse names_secret([maps:to_list(Term) | Rest], Left - 1);
names_secret([Term | _], _Left) when is_integer(Term), abs(Term) >= ?BIG_INTEGER ->
    true;
names_secret([Term | Rest], Left) when is_bitstring(Term) ->
    names_secret(Rest, Left - 1 - byte_size(Term) div ?BYTES_PER_TERM);
names_secret([Term | Rest], Left) when is_pid(Term) ->
    node(Term) =/= node() orelse names_secret(Rest, Left - 1);
names_secret([_Leaf | Rest], Left) ->
    names_secret(Rest, Left - 1).

-doc """
An actor's state map with its secret slots redacted, for Beamtalk's own views
of a live actor (BT-6762). The class is the one the state map names; a state
without one (a `native:` or foreign process) and a class with no secrets pass
unchanged. Never raises: if the metadata cannot be read, every slot is
redacted.
""".
-spec redact_actor_state(term()) -> term().
redact_actor_state(#{?BT_CLASS_MOD_KEY := Module} = State) when is_atom(Module) ->
    try
        redact_state(State, secret_slots(Module))
    catch
        _:_ -> redact_state(State, beamtalk_tagged_map:user_field_keys(State))
    end;
redact_actor_state(State) ->
    State.

-doc """
The state of the local process `Pid`, as `sys:get_state/1` answers it, with its
secret slots redacted, for Beamtalk's own views of it (BT-6798). A state that
names its class is redacted as in redact_actor_state/1. Any other state is
redacted by the slots that the process's callback module exports in
`'__beamtalk_secrets'/0` (a `native:` actor's backing module), in every map in
it, so that a `gen_statem`'s `{StateName, Data}` is covered. A module that
exports none leaves the state unchanged. Never raises: if the module or its
metadata cannot be read, the whole state is replaced.
""".
-spec redact_process_state(pid(), term()) -> term().
redact_process_state(_Pid, #{?BT_CLASS_MOD_KEY := Module} = State) when is_atom(Module) ->
    redact_actor_state(State);
redact_process_state(Pid, State) ->
    try
        {Module, _Function, _Arity} = proc_lib:translate_initial_call(Pid),
        Redacted = redact_slots(State, exported_slots(Module)),
        %% A process that has ended no longer names its module.
        case is_process_alive(Pid) of
            true -> Redacted;
            false -> ?REDACTED
        end
    catch
        _:_ -> ?REDACTED
    end.

-doc """
`'__beamtalk_secrets'/0` helper: append a class's own secret slots and
selectors to its superclass's `{Slots, Selectors}`.
""".
-spec merge_secrets(secrets(), [atom()], [atom()]) -> secrets().
merge_secrets({ParentSlots, ParentSelectors}, OwnSlots, OwnSelectors) ->
    {ParentSlots ++ OwnSlots, ParentSelectors ++ OwnSelectors}.

-doc """
What `'__beamtalk_secrets'/0` of `ClassName` starts from when its superclass is not in the module it
was compiled against (`beamtalk_superclass_module`, BT-7099): the secrets of the nearest superclass
that has a module.

Raises, so that the caller redacts everything, when a list can't be known: the superclass is gone, or
a class made with `ClassBuilder` in between has a `secretState` or `secretSelectors` of its own, which
the compiler never read.
""".
-spec inherited_secrets(atom()) -> secrets().
inherited_secrets(ClassName) ->
    case beamtalk_class_instantiation:nearest_compiled_superclass(ClassName) of
        {ok, Module, ModuleLess} ->
            case lists:any(fun has_unread_secrets/1, ModuleLess) of
                true -> erlang:error({secret_metadata_unavailable, ClassName, ModuleLess});
                false -> module_secrets(Module)
            end;
        none ->
            erlang:error({secret_metadata_unavailable, ClassName, no_superclass})
    end.

-spec has_unread_secrets(atom()) -> boolean().
has_unread_secrets(ClassName) ->
    lists:any(
        fun(Selector) ->
            beamtalk_class_metadata:lookup_class_method_fun(ClassName, Selector) =/= error
        end,
        [secretState, secretSelectors]
    ).

%% `Actor` itself has no such function.
-spec module_secrets(module()) -> secrets().
module_secrets(Module) ->
    case erlang:function_exported(Module, '__beamtalk_secrets', 0) of
        true -> Module:'__beamtalk_secrets'();
        false -> {[], []}
    end.

-doc """
The body of every compiled actor's `format_status/1`. Reads `Module`'s
compiled secret metadata and redacts `Status`. When the class declares no
secrets, only the answers of pending calls are redacted. Never raises: on any
failure the state, message and log are all replaced.
""".
-spec format_status(module(), map()) -> map().
format_status(Module, Status) ->
    maps:map(
        fun(_Key, Value) -> beamtalk_value_redaction:redact(Value) end,
        redact_declared(Module, Status)
    ).

-spec redact_declared(module(), map()) -> map().
redact_declared(Module, Status) ->
    try Module:'__beamtalk_secrets'() of
        {Slots, Selectors} when is_list(Slots), is_list(Selectors) ->
            redact_status(Status, Slots, Selectors);
        _Malformed ->
            %% An exception in an `of` clause is not caught below.
            fail_closed(Status)
    catch
        _:_ -> fail_closed(Status)
    end.

-spec redact_status(map(), [atom()], [atom()]) -> map().
redact_status(Status, Slots, Selectors) ->
    try
        maps:map(
            fun
                (state, State) -> redact_state(State, Slots);
                (message, Msg) -> redact_msg(Msg, Selectors);
                (log, Log) when is_list(Log) -> redact_log(Log, Slots, Selectors);
                (_Key, Value) -> Value
            end,
            Status
        )
    catch
        _:_ -> fail_closed(Status)
    end.

-spec fail_closed(map()) -> map().
fail_closed(Status) ->
    maps:map(
        fun
            (state, _) -> ?REDACTED;
            (message, _) -> ?REDACTED;
            (log, _) -> [];
            (_Key, Value) -> Value
        end,
        Status
    ).

%%% proc_lib crash reports (BT-4666)

-doc """
Install the logger primary filter that redacts the `proc_lib` crash report
of a crashing actor (see crash_report_filter/2). Called once when the
runtime application starts; installing it again is a no-op. It is never
removed: actors can outlive the runtime application, and their crash reports
must stay redacted.
""".
-spec install_crash_report_filter() -> ok.
install_crash_report_filter() ->
    case logger:add_primary_filter(?CRASH_FILTER_ID, {fun ?MODULE:crash_report_filter/2, []}) of
        ok -> ok;
        {error, {already_exist, _}} -> ok
    end.

-doc """
Logger primary filter for the reports OTP writes about an actor that do not
go through its `format_status/1`.

The `proc_lib` crash report (`label => {proc_lib, crash}`) lists the process's
mailbox (`messages`) and process dictionary (`dictionary`) raw.

A queued answer of a pending call is redacted in every actor's report. For an
actor whose class declares secrets, a queued send of a secret selector keeps its
selector but its arguments become `<<"[redacted]">>`, as in format_status/2; so do
secret-selector entries in the pending `continueWith:` queue and in the table of
messages to come (`beamtalk_actor_waits`) in the dictionary, and secret slots in the actor-state
cell if one is still installed, or in a map in `error_info`. The actor is
found by the report's `initial_call`, `{Module, init, _}`, and its compiled
`'__beamtalk_secrets'/0`; no user code runs.

In every event, also one that is not a crash report, the secret fields of the
values in it are redacted (`beamtalk_value_redaction:redact_event/1`, BT-6812).
An event with nothing to redact passes unchanged.

A supervisor's reports (`label => {supervisor, _}`, and the `gen_server`
report of a supervisor that crashes) have the children's start arguments
redacted; see "Start arguments" in the module doc.

The filter never raises: logger removes a primary filter that crashes. If
redacting an actor's report fails, its `messages` and `dictionary` are
replaced (fail closed), and in a supervisor's report the arguments and the
reason.
""".
-spec crash_report_filter(logger:log_event(), term()) -> logger:filter_return().
crash_report_filter(Event, _Extra) ->
    Actors =
        case redact_actor_report(Event) of
            ignore -> Event;
            Redacted -> Redacted
        end,
    case beamtalk_value_redaction:redact_event(Actors) of
        Event -> ignore;
        Shown -> Shown
    end.

-spec redact_actor_report(logger:log_event()) -> logger:log_event() | ignore.
redact_actor_report(
    #{msg := {report, #{label := {proc_lib, crash}, report := [Info | Linked]} = Report}} = Event
) when is_list(Info) ->
    case actor_module(Info) of
        supervisor ->
            case redact_supervisor_info(Info) of
                Info -> ignore;
                Redacted -> Event#{msg := {report, Report#{report := [Redacted | Linked]}}}
            end;
        none ->
            ignore;
        Module ->
            case redact_crash_info(Module, Info) of
                Info -> ignore;
                Redacted -> Event#{msg := {report, Report#{report := [Redacted | Linked]}}}
            end
    end;
redact_actor_report(
    #{msg := {report, #{label := {supervisor, _}, report := Items} = Report}} = Event
) when is_list(Items) ->
    case redact_supervisor_report(Items) of
        Items -> ignore;
        Redacted -> Event#{msg := {report, Report#{report := Redacted}}}
    end;
%% OTP's `supervisor` keeps its state, child specs included, in a `#state{}`
%% record and has no `format_status/1`. Any other server with a `#state{}` that
%% names no such class passes unchanged, after one walk of its state.
redact_actor_report(
    #{msg := {report, #{label := {gen_server, terminate}, state := State} = Report}} = Event
) when element(1, State) =:= state ->
    case redact_supervisor_crash(Report) of
        Report -> ignore;
        Redacted -> Event#{msg := {report, Redacted}}
    end;
redact_actor_report(_Event) ->
    ignore.

%% The compiled actor module behind a crash report, from its
%% `{initial_call, {Module, init, _}}` (gen_server's `'$initial_call'`), or
%% `none` for a process that is not a loaded Beamtalk actor.
%% `supervisor` for an OTP supervisor, whose callback module is `F` there.
-spec actor_module(list()) -> module() | supervisor | none.
actor_module(Info) ->
    case lists:keyfind(initial_call, 1, Info) of
        {initial_call, {supervisor, _Callback, _}} ->
            supervisor;
        {initial_call, {Module, init, _}} when is_atom(Module) ->
            case erlang:function_exported(Module, '__beamtalk_secrets', 0) of
                true -> Module;
                false -> none
            end;
        _ ->
            none
    end.

-spec redact_crash_info(module(), list()) -> list().
redact_crash_info(Module, Info) ->
    try
        case Module:'__beamtalk_secrets'() of
            {Slots, Selectors} when is_list(Slots), is_list(Selectors) ->
                [redact_info_item(Item, Slots, Selectors) || Item <- Info]
        end
    catch
        _:_ -> fail_closed_info(Info)
    end.

-spec redact_info_item(term(), [atom()], [atom()]) -> term().
redact_info_item({messages, Messages}, _Slots, Selectors) when is_list(Messages) ->
    {messages, [redact_msg(Msg, Selectors) || Msg <- Messages]};
redact_info_item({dictionary, Dict}, Slots, Selectors) when is_list(Dict) ->
    {dictionary, [redact_dict_entry(Entry, Slots, Selectors) || Entry <- Dict]};
redact_info_item({error_info, Error}, Slots, _Selectors) ->
    {error_info, redact_slots(Error, Slots)};
redact_info_item(Item, _Slots, _Selectors) ->
    Item.

%% Pending continuations to a secret selector, messages to come of one
%% (`beamtalk_actor_waits`), and secret slots in actor
%% state still held in the dictionary (the cell). Every crash path uninstalls the cell
%% before re-raising, so it is normally gone by the time proc_lib reports;
%% redacting it anyway keeps the secretState guarantee from resting on that.
-spec redact_dict_entry(term(), [atom()], [atom()]) -> term().
redact_dict_entry({?PENDING_CONTINUE_KEY, Queue}, _Slots, Selectors) when is_list(Queue) ->
    {?PENDING_CONTINUE_KEY, [redact_request(Step, Selectors) || Step <- Queue]};
redact_dict_entry({?BT_WAITS_KEY, Table}, _Slots, Selectors) when is_map(Table) ->
    {?BT_WAITS_KEY, #{Ref => redact_request(Entry, Selectors) || Ref := Entry <- Table}};
redact_dict_entry(Entry, Slots, _Selectors) ->
    beamtalk_actor_state:map_cell_entry(Entry, fun(State) -> redact_state(State, Slots) end).

-spec fail_closed_info(list()) -> list().
fail_closed_info(Info) ->
    [
        case Item of
            {messages, _} -> {messages, ?REDACTED};
            {dictionary, _} -> {dictionary, ?REDACTED};
            _ -> Item
        end
     || Item <- Info
    ].

%%% Start arguments (BT-6768)

-doc """
Why a `native:` actor's backing module `Backing` failed to start, for the
caller, with its secret start arguments redacted: a stack frame of the failed
`init/1` can hold them, and a start failure is printed and logged. Never
raises.
""".
-spec redact_start_failure(module(), term()) -> term().
redact_start_failure(Backing, Reason) ->
    try
        redact_slots(Reason, exported_slots(Backing))
    catch
        _:_ -> ?REDACTED
    end.

-doc """
A supervisor's own state (what `sys:get_state/1` answers) with its children's
secret start arguments redacted, for Beamtalk's own views of the process. Any
other term passes unchanged. Never raises.
""".
-spec redact_supervisor_state(term()) -> term().
redact_supervisor_state(State) when element(1, State) =:= state ->
    try
        redact_slots(State, mentioned_slots(State))
    catch
        _:_ -> ?REDACTED
    end;
redact_supervisor_state(State) ->
    State.

-spec redact_supervisor_report(list()) -> list().
redact_supervisor_report(Items) ->
    try
        redact_slots(Items, lists:usort(lists:flatmap(fun report_item_slots/1, Items)))
    catch
        _:_ -> [fail_closed_supervisor_item(Item) || Item <- Items]
    end.

%% Only the start MFA and the reason are searched, not the arguments
%% themselves, so a child without secrets costs a few lookups.
-spec report_item_slots(term()) -> [atom()].
report_item_slots({Key, Child}) when Key =:= offender; Key =:= started ->
    case lists:keyfind(mfargs, 1, Child) of
        {mfargs, {M, F, Args}} -> mfa_slots(M, F, Args);
        _ -> []
    end;
report_item_slots({reason, Reason}) ->
    %% A failed start of a nested supervisor: the child whose arguments the
    %% reason holds is not this report's own child.
    mentioned_slots(Reason);
report_item_slots(_Item) ->
    [].

-spec fail_closed_supervisor_item(term()) -> term().
fail_closed_supervisor_item({Key, Child}) when
    is_list(Child), (Key =:= offender orelse Key =:= started)
->
    {Key, lists:keystore(mfargs, 1, Child, {mfargs, ?REDACTED})};
fail_closed_supervisor_item({Key, _}) when Key =:= offender; Key =:= started; Key =:= reason ->
    {Key, ?REDACTED};
fail_closed_supervisor_item(Item) ->
    Item.

-spec redact_supervisor_crash(map()) -> map().
redact_supervisor_crash(Report) ->
    try
        %% Only inside these values: a slot may be named like a report key. All
        %% are searched: a child still being started is only in the last message.
        Values = maps:with([state, last_message, reason, log], Report),
        Slots = mentioned_slots(maps:values(Values)),
        maps:merge(Report, maps:map(fun(_Key, Value) -> redact_slots(Value, Slots) end, Values))
    catch
        _:_ ->
            maps:merge(Report, #{
                state => ?REDACTED, last_message => ?REDACTED, reason => ?REDACTED, log => []
            })
    end.

%% A crashed supervisor's `proc_lib` report: a queued `start_child` request and
%% the reason can hold start arguments. A pool's queued request names no class;
%% its dictionary holds the child class.
-spec redact_supervisor_info(list()) -> list().
redact_supervisor_info(Info) ->
    try
        Slots = lists:usort(
            pool_child_slots(Info) ++
                mentioned_slots([
                    Value
                 || {Key, Value} <- Info, Key =:= messages orelse Key =:= error_info
                ])
        ),
        [
            case Item of
                {Key, Value} when Key =:= messages; Key =:= error_info ->
                    {Key, redact_slots(Value, Slots)};
                _ ->
                    Item
            end
         || Item <- Info
        ]
    catch
        _:_ ->
            [
                case Item of
                    {messages, _} -> {messages, ?REDACTED};
                    {error_info, {Class, _, _}} -> {error_info, {Class, ?REDACTED, []}};
                    _ -> Item
                end
             || Item <- Info
            ]
    end.

%% The secret slots of a crashed pool's child class, from the entry that
%% `beamtalk_supervisor:dynamic_init/3` keeps in its process dictionary.
-spec pool_child_slots(list()) -> [atom()].
pool_child_slots(Info) ->
    {dictionary, Dict} = lists:keyfind(dictionary, 1, Info),
    case lists:keyfind(?CHILD_CLASS_KEY, 1, Dict) of
        {_, {_Class, Module}} -> loaded_module_slots(Module);
        {_, {_Class, Module, _Kind}} -> loaded_module_slots(Module);
        false -> []
    end.

%% As `module_slots/1` for a class's module, but that module and a native actor's
%% backing module are loaded first. One that can't be is an error, not "no secrets".
-spec loaded_module_slots(module()) -> [atom()].
loaded_module_slots(Module) ->
    {module, Module} = code:ensure_loaded(Module),
    case backing_module(Module) of
        none -> ok;
        Backing -> {module, Backing} = code:ensure_loaded(Backing)
    end,
    module_slots(Module).

%% The module that a loaded class's metadata names as its native backing module.
-spec backing_module(module()) -> module() | none.
backing_module(Module) ->
    case erlang:function_exported(Module, '__beamtalk_meta', 0) of
        true -> beamtalk_class_registry:meta_backing_module(Module:'__beamtalk_meta'());
        false -> none
    end.

%% The secret slots of every class whose module is named by an MFA or a stack
%% frame anywhere in `Term`.
-spec mentioned_slots(term()) -> [atom()].
mentioned_slots(Term) ->
    lists:usort(mentioned_slots(Term, [])).

-spec mentioned_slots(term(), [atom()]) -> [atom()].
mentioned_slots([Head | Tail], Acc) ->
    mentioned_slots(Tail, mentioned_slots(Head, Acc));
mentioned_slots(Map, Acc) when is_map(Map) ->
    maps:fold(fun(_Key, Value, In) -> mentioned_slots(Value, In) end, Acc, Map);
mentioned_slots({M, F, Args}, Acc) when is_atom(M), is_atom(F), is_list(Args) ->
    mentioned_slots(Args, mfa_slots(M, F, Args) ++ Acc);
mentioned_slots({M, F, Args, Where}, Acc) when is_atom(M), is_atom(F), is_list(Args) ->
    mentioned_slots([Where | Args], mfa_slots(M, F, Args) ++ Acc);
mentioned_slots(Tuple, Acc) when is_tuple(Tuple) ->
    mentioned_slots(tuple_to_list(Tuple), Acc);
mentioned_slots(_Term, Acc) ->
    Acc.

%% The secret slots of the classes a start MFA names: its own module, and any
%% module among its arguments. A capped pool's template MFA is in the
%% parameter map `beamtalk_supervisor_capacity:wrap_capped_child_spec/3` builds.
-spec mfa_slots(term(), term(), term()) -> [atom()].
mfa_slots(M, _F, [#{m := InnerM, f := InnerF, args := InnerArgs} | Extra]) ->
    module_slots(M) ++ mfa_slots(InnerM, InnerF, InnerArgs) ++ args_slots(Extra);
mfa_slots(M, _F, Args) ->
    module_slots(M) ++ args_slots(Args).

-spec args_slots(term()) -> [atom()].
args_slots([Arg | Rest]) -> module_slots(Arg) ++ args_slots(Rest);
args_slots(_) -> [].

%% Never loads a module: an atom argument need not name one, and a child that
%% was started has its module loaded.
-spec module_slots(term()) -> [atom()].
module_slots(Module) when is_atom(Module) ->
    case erlang:function_exported(Module, '__beamtalk_secrets', 0) of
        true ->
            exported_slots(Module);
        false ->
            case backing_module(Module) of
                none -> [];
                Backing -> exported_slots(Backing)
            end
    end;
module_slots(_Arg) ->
    [].

-spec exported_slots(module()) -> [atom()].
exported_slots(Module) ->
    case erlang:function_exported(Module, '__beamtalk_secrets', 0) of
        true -> secret_slots(Module);
        false -> []
    end.

%% `Term` with the value under each name in `Slots` redacted in every map at
%% any depth.
-spec redact_slots(term(), [atom()]) -> term().
redact_slots(Term, []) ->
    Term;
redact_slots([Head | Tail], Slots) ->
    [redact_slots(Head, Slots) | redact_slots(Tail, Slots)];
redact_slots(Map, Slots) when is_map(Map) ->
    maps:map(
        fun(Key, Value) ->
            case lists:member(Key, Slots) of
                true -> ?REDACTED;
                false -> redact_slots(Value, Slots)
            end
        end,
        Map
    );
redact_slots(Tuple, Slots) when is_tuple(Tuple) ->
    list_to_tuple(redact_slots(tuple_to_list(Tuple), Slots));
redact_slots(Term, _Slots) ->
    Term.

%%% State

-spec redact_state(term(), [atom()]) -> term().
redact_state(State, []) ->
    State;
redact_state(State, Slots) when is_map(State) ->
    lists:foldl(
        fun(Slot, Acc) ->
            case Acc of
                #{Slot := _} -> Acc#{Slot := ?REDACTED};
                _ -> Acc
            end
        end,
        State,
        Slots
    );
redact_state(State, _Slots) ->
    State.

%%% Messages

-spec redact_msg(term(), [atom()]) -> term().
redact_msg({[alias | Ref] = Tag, _Reply}, _Selectors) when is_reference(Ref) ->
    {Tag, ?REDACTED};
redact_msg(Msg, []) ->
    Msg;
%% ADR 0172: names a selector, holds no arguments.
redact_msg({?BT_LATER_TAG, Ref, Sel} = Msg, _Selectors) when is_reference(Ref), is_atom(Sel) ->
    Msg;
%% The end of a watched actor. The reason can hold values, and becomes an argument
%% of the selector.
redact_msg({{?BT_ENDED_TAG, Sel} = Tag, Ref, process, Who, Reason}, Selectors) when
    is_reference(Ref), is_atom(Sel)
->
    {Tag, Ref, process, Who, redact_args(Sel, Reason, Selectors)};
redact_msg({'$gen_call', From, Call}, Selectors) ->
    {'$gen_call', From, redact_request(Call, Selectors)};
redact_msg({'$gen_cast', Cast}, Selectors) ->
    {'$gen_cast', redact_request(Cast, Selectors)};
redact_msg({continue, {?BT_CONTINUE_TAG, Queue}}, Selectors) when is_list(Queue) ->
    {continue, {?BT_CONTINUE_TAG, [redact_request(Step, Selectors) || Step <- Queue]}};
redact_msg(Msg, Selectors) ->
    case lists:member(?PLAIN_MESSAGE_SELECTOR, Selectors) of
        true -> redact_plain(Msg);
        false -> redact_request(Msg, Selectors)
    end.

%% BT-6762: a plain message to an actor that lists `#handleInfo:`. Keeps only
%% what names the kind of message, never a part of its content.
-spec redact_plain(term()) -> term().
redact_plain(Msg) when is_atom(Msg) ->
    Msg;
redact_plain({beamtalk_string, _}) ->
    ?REDACTED;
redact_plain(Msg) when is_tuple(Msg), tuple_size(Msg) > 1, is_atom(element(1, Msg)) ->
    {element(1, Msg), ?REDACTED};
redact_plain(#{?BT_CLASS_TAG_KEY := Class}) when is_atom(Class) ->
    {Class, ?REDACTED};
redact_plain(_Msg) ->
    ?REDACTED.

-spec redact_request(term(), [atom()]) -> term().
redact_request({?BT_WIRE_TAG, V, Kind, Sel, WireArgs, Ctx}, Ss) when is_atom(Sel) ->
    {?BT_WIRE_TAG, V, Kind, Sel, redact_args(Sel, WireArgs, Ss), Ctx};
redact_request({cast, Sel, Args, Ctx}, Ss) when is_atom(Sel), is_list(Args) ->
    {cast, Sel, redact_args(Sel, Args, Ss), Ctx};
redact_request({cast, Sel, Args}, Ss) when is_atom(Sel), is_list(Args) ->
    {cast, Sel, redact_args(Sel, Args, Ss)};
redact_request({Sel, Args, Ctx}, Ss) when is_atom(Sel), is_list(Args) ->
    {Sel, redact_args(Sel, Args, Ss), Ctx};
redact_request({Sel, Args}, Ss) when is_atom(Sel), is_list(Args) ->
    {Sel, redact_args(Sel, Args, Ss)};
redact_request(Other, _Ss) ->
    Other.

-spec redact_args(atom(), term(), [atom()]) -> term().
redact_args(Sel, Args, Selectors) ->
    case is_secret_send(Sel, Args, Selectors) of
        true -> ?REDACTED;
        false -> Args
    end.

-doc """
Whether a send of `Sel` with `Args` is a send of a secret selector: `Sel`
itself is secret, or `Sel` is a `perform:` form that names a secret selector
at any depth (`beamtalk_actor:performed_selector/2`).
""".
-spec is_secret_send(atom(), term(), [atom()]) -> boolean().
is_secret_send(Sel, Args, Selectors) ->
    lists:member(Sel, Selectors) orelse
        lists:member(beamtalk_actor:performed_selector(Sel, Args), Selectors).

%%% sys log

-spec redact_log(list(), [atom()], [atom()]) -> list().
redact_log(Log, Slots, Selectors) ->
    {Redacted, _Calls} = lists:mapfoldl(
        fun(Event, Calls) -> redact_event(Event, Calls, Slots, Selectors) end,
        #{},
        Log
    ),
    Redacted.

%% `Calls` maps the `From` of each call seen so far in the log to whether
%% it was a secret send, so the matching `out` event's reply can be redacted.
-spec redact_event(term(), map(), [atom()], [atom()]) -> {term(), map()}.
redact_event({in, {'$gen_call', From, Call} = Msg}, Calls, _Slots, Selectors) ->
    {{in, redact_msg(Msg, Selectors)}, Calls#{From => is_secret_call(Call, Selectors)}};
redact_event({in, Msg}, Calls, _Slots, Selectors) ->
    {{in, redact_msg(Msg, Selectors)}, Calls};
redact_event({in, Msg, From}, Calls, _Slots, Selectors) ->
    {{in, redact_msg(Msg, Selectors), From}, Calls#{From => is_secret_call(Msg, Selectors)}};
redact_event({out, Reply, From, State}, Calls, Slots, Selectors) ->
    {{out, redact_reply(Reply, From, Calls, Selectors), From, redact_state(State, Slots)}, Calls};
redact_event({out, Reply, From}, Calls, _Slots, Selectors) ->
    {{out, redact_reply(Reply, From, Calls, Selectors), From}, Calls};
redact_event({noreply, State}, Calls, Slots, _Selectors) ->
    {{noreply, redact_state(State, Slots)}, Calls};
redact_event({continue, _} = Msg, Calls, _Slots, Selectors) ->
    {redact_msg(Msg, Selectors), Calls};
redact_event(Event, Calls, _Slots, _Selectors) ->
    {Event, Calls}.

-spec is_secret_call(term(), [atom()]) -> boolean().
is_secret_call(Call, Selectors) ->
    Call =/= redact_request(Call, Selectors).

%% A reply to a secret call is redacted, and so is a reply whose call has
%% already dropped out of the bounded log, since it may have been secret.
-spec redact_reply(term(), term(), map(), [atom()]) -> term().
redact_reply(Reply, _From, _Calls, []) ->
    Reply;
redact_reply(Reply, From, Calls, _Selectors) ->
    case Calls of
        #{From := false} -> Reply;
        _ -> ?REDACTED
    end.
