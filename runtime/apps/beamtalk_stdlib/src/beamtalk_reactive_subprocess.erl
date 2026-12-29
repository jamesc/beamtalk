%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_reactive_subprocess).
-behaviour(gen_server).

%%% **DDD Context:** Actor System Context

-moduledoc """
OTP gen_server for push-mode subprocess delivery.

Each `beamtalk_reactive_subprocess` process owns one port to the
`beamtalk_exec` Rust helper binary and manages exactly one child subprocess
(ChildId = 0).

Unlike `beamtalk_subprocess` (pull model), this gen_server casts each
stdout/stderr line to a registered `notify` actor as data arrives.
The gen_server never blocks waiting for callers; it has no buffer queues and
no deferred-reply slots.

== State Map ==

```erlang
#{
  port           => port(),
  child_id       => 0,
  notify         => #beamtalk_object{},   % SubprocessDelegate actor
  self_ref       => #beamtalk_object{},   % this gen_server as a Beamtalk object
  stdout_pending => binary(),             % partial line fragment
  stderr_pending => binary(),             % partial line fragment
  exit_code      => nil | non_neg_integer(),
  port_closed    => boolean(),
  stdin_dropped  => binary(),             % only once the exec port dropped a write
  stdin_waiters  => queue:queue(From),     % writeLine: callers awaiting stdin_queued
  stdin_unwritten => queue:queue(From),    % queued, awaiting stdin_written/failed
  opener_watch   => {reference(), reference()} % until the opener takes the answer
}
```

== The opener ==

`open…` runs in the caller, and this server is linked to its supervisor, not to
that caller. So the server monitors the caller until the caller has taken the
answer to `open…`, and stops, ending the program, if the caller dies first
(BT-6788). After that the subprocess does not depend on its opener.

== SubprocessDelegate Protocol ==

The `notify` actor must implement:
* `subprocessLine:from:` — called for each stdout line
* `subprocessStderrLine:from:` — called for each stderr line
* `subprocessExit:from:` — called when the subprocess exits

== Selectors ==

* `{'writeLine:', [Data]}` — append newline and write to subprocess stdin
* `{exitCode, []}` — returns nil while running, integer after exit
* `{close, []}` — send kill command to helper, close port, end this process
  (BT-7379); a later send is answered by `'__beamtalk_after_end'/1`

`readLine`, `lines`, `stderrLines`, `readStderrLine` are absent by design
(DNU enforced structurally — no methods = no runtime guard needed).

== References ==

* ADR 0051 "Subprocess Execution" — push tier design
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% Public API
-export([start_link/1]).
-ifdef(TEST).
-export([start/1, start_subprocess/2]).
-endif.
%% Class-side constructors (ADR 0101): called via FFI from the compiled
%% `bt@stdlib@reactive_subprocess` native facade's class methods.
-export([open/3, open/5, openClean/5]).

%% gen_server callbacks
-export([format_status/1, '__beamtalk_secrets'/0, '__beamtalk_after_end'/1]).
-export([
    init/1,
    handle_continue/2,
    handle_call/3,
    handle_cast/2,
    handle_info/2,
    code_change/3,
    terminate/2
]).

%%% ============================================================================
%%% Types
%%% ============================================================================

-type config() :: #{
    executable := binary(),
    args => [binary()],
    env => #{binary() => binary() | nil},
    cleanEnv => #{binary() => binary()},
    dir => binary(),
    notify := #beamtalk_object{},
    %% Who waits for the child to be started (`start_subprocess/2`).
    opener => {pid(), reference()}
}.

%%% ============================================================================
%%% Class-side constructors (ADR 0101)
%%% ============================================================================

-doc """
Open a reactive subprocess (push mode), delivering lines to `Notify`.

Called via FFI from `ReactiveSubprocess open:args:notify:` (the `native:` facade
has no class-side `self delegate`). Validates arguments and spawns the child
under `beamtalk_reactive_subprocess_sup` (supervisor-isolated), so a bad
argument raises a structured `type_error` and a spawn failure surfaces as
`Result error:` — neither crashes the caller. Returns
`Result ok: proc` on success.
""".
-spec open(term(), term(), term()) -> beamtalk_result:t().
open(Command, Args, Notify) when is_record(Notify, beamtalk_object) ->
    Executable = unwrap_text_arg(Command, 'open:args:notify:'),
    ArgsList = beamtalk_subprocess_port:bt_array_to_list(
        'ReactiveSubprocess', Args, 'open:args:notify:', undefined
    ),
    BinArgs = beamtalk_subprocess_port:normalize_args(
        'ReactiveSubprocess', ArgsList, 'open:args:notify:', undefined
    ),
    start_subprocess(
        #{executable => Executable, args => BinArgs, notify => Notify}, 'open:args:notify:'
    );
open(_Command, _Args, _Notify) ->
    beamtalk_error:raise_type_error('ReactiveSubprocess', 'open:args:notify:', undefined).

-doc """
Open a reactive subprocess with environment and working directory.

Class-side constructor for `ReactiveSubprocess open:args:env:dir:notify:`; see
`open/3` for the validation/spawn contract. `Env` is added to the inherited
environment.
""".
-spec open(term(), term(), term(), term(), term()) -> beamtalk_result:t().
open(Command, Args, Env, Dir, Notify) ->
    open_with_env(env, 'open:args:env:dir:notify:', Command, Args, Env, Dir, Notify).

-doc """
As `open/5`, but `Env` is the child's whole environment (BT-6730).

Class-side constructor for `ReactiveSubprocess open:args:cleanEnv:dir:notify:`.
""".
-spec openClean(term(), term(), term(), term(), term()) -> beamtalk_result:t().
openClean(Command, Args, Env, Dir, Notify) ->
    open_with_env(cleanEnv, 'open:args:cleanEnv:dir:notify:', Command, Args, Env, Dir, Notify).

open_with_env(Key, Selector, Command, Args, Env, Dir, Notify) when
    is_map(Env), is_record(Notify, beamtalk_object)
->
    Executable = unwrap_text_arg(Command, Selector),
    BinDir = unwrap_text_arg(Dir, Selector),
    ArgsList = beamtalk_subprocess_port:bt_array_to_list(
        'ReactiveSubprocess', Args, Selector, undefined
    ),
    BinArgs = beamtalk_subprocess_port:normalize_args(
        'ReactiveSubprocess', ArgsList, Selector, undefined
    ),
    EnvMap = maps:without([?BT_CLASS_TAG_KEY], Env),
    BinEnv = beamtalk_subprocess_port:normalize_env(
        'ReactiveSubprocess', Key, EnvMap, Selector, undefined
    ),
    start_subprocess(
        #{
            executable => Executable,
            args => BinArgs,
            Key => BinEnv,
            dir => BinDir,
            notify => Notify
        },
        Selector
    );
open_with_env(_Key, Selector, _Command, _Args, _Env, _Dir, _Notify) ->
    beamtalk_error:raise_type_error('ReactiveSubprocess', Selector, undefined).

%% BT-4173: command/dir arrive tagged from Beamtalk — unwrap to bytes.
unwrap_text_arg(Value, Selector) ->
    beamtalk_text:unwrap_or_raise(Value, 'ReactiveSubprocess', Selector, undefined).

-doc """
Start a supervised beamtalk_reactive_subprocess gen_server.

Returns `Result ok: subprocessObject` on success, `Result error:` if the
process cannot be started (e.g. binary not found, permission denied).

The supervisor starts one child at a time, so `init/1` does not wait for the
helper: the server confirms the start in `handle_continue/2` and tells this
process, which waits outside the supervisor (BT-6770). A helper that does not
answer then holds up only its own `open`. This process tells the server when it
has taken the answer (`await_confirmed/2`).
""".
-spec start_subprocess(map(), atom()) -> beamtalk_result:t().
start_subprocess(Config, Selector) ->
    Ref = make_ref(),
    %% `noproc`: the supervisor is not running, before the runtime application
    %% has started it or while it stops.
    Child0 = beamtalk_call_failure:tolerate_gone(
        fun() ->
            beamtalk_reactive_subprocess_sup:start_child(Config#{opener => {self(), Ref}})
        end,
        {error, supervisor_not_running},
        #{stopping => true}
    ),
    Started =
        case Child0 of
            {ok, Child} -> await_confirmed(Child, Ref);
            {error, _} = StartError -> StartError
        end,
    case Started of
        {ok, Pid} ->
            beamtalk_result:from_tagged_tuple(
                {ok, #beamtalk_object{
                    class = 'ReactiveSubprocess',
                    class_mod = 'bt@stdlib@reactive_subprocess',
                    pid = Pid
                }}
            );
        {error, #beamtalk_error{} = Err} ->
            %% A failed start names `spawnWith:`; name what the caller sent.
            beamtalk_result:from_tagged_tuple({error, Err#beamtalk_error{selector = Selector}});
        {error, supervisor_not_running} ->
            Err0 = beamtalk_error:new(runtime_error, 'ReactiveSubprocess', Selector),
            Err1 = beamtalk_error:with_message(
                Err0,
                <<"cannot start a subprocess: the runtime is not up, or is stopping">>
            ),
            beamtalk_result:from_tagged_tuple(
                {error, beamtalk_error:with_details(Err1, #{reason => supervisor_not_running})}
            );
        {error, Reason0} ->
            %% A stack frame of the failed start can hold the environment (BT-6798).
            Reason = beamtalk_actor_redaction:redact_start_failure(?MODULE, Reason0),
            Err = beamtalk_subprocess_port:start_crashed(
                'ReactiveSubprocess', Selector, "Failed to start reactive subprocess", Reason
            ),
            beamtalk_result:from_tagged_tuple({error, Err})
    end.

%% The server's answer, or its exit reason if it dies without one. It answers
%% within `confirm_start/4`'s own time limit, so this needs none. `claimed`
%% ends the server's watch on this process.
-spec await_confirmed(pid(), reference()) -> {ok, pid()} | {error, term()}.
await_confirmed(Pid, Ref) ->
    MRef = erlang:monitor(process, Pid),
    receive
        {Ref, Answer} ->
            erlang:demonitor(MRef, [flush]),
            case Answer of
                ok ->
                    Pid ! {Ref, claimed},
                    {ok, Pid};
                {error, _} ->
                    Answer
            end;
        {'DOWN', MRef, process, Pid, Reason} ->
            {error, Reason}
    end.

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc """
Start a linked reactive subprocess gen_server.

Config must contain `executable` (binary path or name on PATH) and
`notify` (#beamtalk_object{}).
Optional keys: `args` ([binary()]), `env` (#{binary() => binary()}), `dir` (binary()).
""".
-spec start_link(config()) -> {ok, pid()} | {error, term()}.
start_link(Config) ->
    gen_server:start_link(?MODULE, Config, []).

-ifdef(TEST).
-doc "Start an unlinked reactive subprocess gen_server (tests only).".
-spec start(config()) -> {ok, pid()} | {error, term()}.
start(Config) ->
    gen_server:start(?MODULE, Config, []).
-endif.

%%% ============================================================================
%%% gen_server callbacks
%%% ============================================================================

-doc """
Open the exec port and send it the start. With an `opener` waiting for the
answer, `handle_continue/2` confirms it, so that a supervisor starting this
server does not wait for the helper. Without one the server's own start is the
only answer, so it is confirmed here and a program that does not start fails
it.
""".
-spec init(config()) -> {ok, map()} | {ok, map(), {continue, term()}} | {stop | error, term()}.
init(Config) ->
    beamtalk_logging_config:set_domain(stdlib),
    try validated_config(Config) of
        {Valid, Notify} -> open_port_and_start(Valid, Notify, Config)
    catch
        %% A bad `spawnWith:` config is the caller's error, not a failed start.
        error:#{error := #beamtalk_error{} = Err} ->
            {stop, beamtalk_error:as_config_rejection(Err)}
    end.

%% `open…` has already validated its arguments; `spawnWith:` has not.
validated_config(Config) ->
    Class = 'ReactiveSubprocess',
    %% `opener` is `start_subprocess/2`'s own, never an option.
    Options =
        case Config of
            #{opener := {Pid, Ref}} when is_pid(Pid), is_reference(Ref) ->
                maps:remove(opener, Config);
            _ ->
                Config
        end,
    Valid = beamtalk_subprocess_port:validate_config(Class, [notify], Options),
    case Config of
        #{notify := Notify} ->
            {Valid, Notify};
        _ ->
            beamtalk_error:raise_type_error(
                Class, 'spawnWith:', <<"Missing required config key: notify">>
            )
    end.

open_port_and_start(Valid, Notify, Config) ->
    case beamtalk_subprocess_port:open_exec('ReactiveSubprocess') of
        {ok, Port} -> start_on_port(Port, Valid, Notify, Config);
        {error, Missing} -> {error, Missing}
    end.

start_on_port(Port, #{executable := Executable, args := Args} = Valid, Notify, Config) ->
    Options = maps:with([env, clean_env, dir], Valid),
    ChildId = 0,
    beamtalk_exec_port:start_child(Port, ChildId, Executable, Args, Options),
    SelfRef = #beamtalk_object{
        class = 'ReactiveSubprocess',
        class_mod = 'bt@stdlib@reactive_subprocess',
        pid = self()
    },
    State = #{
        port => Port,
        child_id => ChildId,
        notify => Notify,
        self_ref => SelfRef,
        stdout_pending => <<>>,
        stderr_pending => <<>>,
        exit_code => nil,
        port_closed => false
    },
    %% A crash report prints this term, so it holds no argument and no
    %% variable's value.
    Start = maps:with([executable, dir], Valid),
    case Config of
        #{opener := {OpenerPid, Ref} = Opener} ->
            Watch = {Ref, erlang:monitor(process, OpenerPid)},
            {ok, State#{opener_watch => Watch}, {continue, {confirm_start, Start, Opener}}};
        _ ->
            case confirm_start(Start, State, none) of
                ok -> {ok, State};
                {error, Err} -> {stop, Err}
            end
    end.

-doc """
Confirm the start and tell the opener. Runs before any other message is
handled. A failed start stops the server with `{shutdown, Error}`, which is no
crash, as does an opener that dies during the wait; `terminate/2` ends the
program and closes the port.
""".
-spec handle_continue(term(), map()) -> {noreply, map()} | {stop, term(), map()}.
handle_continue({confirm_start, Start, {Pid, Ref}}, #{opener_watch := {Ref, MRef}} = State) ->
    case confirm_start(Start, State, MRef) of
        ok ->
            Pid ! {Ref, ok},
            {noreply, State};
        {error, opener_down} ->
            {stop, {shutdown, opener_down}, State};
        {error, Err} = Refused ->
            Pid ! {Ref, Refused},
            {stop, {shutdown, Err}, State}
    end.

%% `OpenerMRef` is the monitor on the waiting opener, or `none`.
-spec confirm_start(map(), map(), reference() | none) ->
    ok | {error, #beamtalk_error{} | opener_down}.
confirm_start(#{executable := Executable} = Start, #{port := Port, child_id := ChildId}, MRef) ->
    case
        beamtalk_subprocess_port:confirm_start_unless_down(
            'ReactiveSubprocess', Port, ChildId, Start, MRef
        )
    of
        ok ->
            ?LOG_INFO("ReactiveSubprocess spawned", #{
                executable => Executable, child_id => ChildId
            }),
            ok;
        {error, _} = Refused ->
            Refused
    end.

-doc "Dispatch sync calls.".
-spec handle_call(term(), term(), map()) ->
    {reply, term(), map()} | {noreply, map()} | {stop, normal, nil, map()}.
handle_call(Msg, From, State) ->
    dispatch_call(beamtalk_subprocess_port:enter_call(Msg), From, State).

-spec dispatch_call(term(), term(), map()) ->
    {reply, term(), map()} | {noreply, map()} | {stop, normal, nil, map()}.
dispatch_call({'writeLine:', [Data]}, From, State) ->
    handle_writeLine(Data, From, State);
dispatch_call({exitCode, []}, _From, State) ->
    {reply, maps:get(exit_code, State, nil), State};
dispatch_call({close, []}, _From, State) ->
    handle_close(State);
dispatch_call(Msg, _From, State) ->
    ?LOG_WARNING("Unknown call", beamtalk_subprocess_port:unknown_call_meta(Msg)),
    Err0 = beamtalk_error:new(does_not_understand, 'ReactiveSubprocess'),
    Err1 =
        case Msg of
            {Sel, _Args} when is_atom(Sel) ->
                beamtalk_error:with_selector(Err0, Sel);
            _ ->
                Err0
        end,
    {reply, {error, Err1}, State}.

-doc "Ignore casts.".
-spec handle_cast(term(), map()) -> {noreply, map()}.
handle_cast(_Msg, State) ->
    ok = beamtalk_actor:clear_propagated_author(),
    {noreply, State}.

-doc """
Handle port data and port exit. A port event is no session's message, so the
notifications it causes go out without the session author an earlier
`writeLine:` carried in (BT-5842).
""".
-spec handle_info(term(), map()) -> {noreply, map()} | {stop, term(), map()}.
handle_info({Ref, claimed}, #{opener_watch := {Ref, MRef}} = State) ->
    erlang:demonitor(MRef, [flush]),
    {noreply, maps:remove(opener_watch, State)};
handle_info({'DOWN', MRef, process, _, _}, #{opener_watch := {_, MRef}} = State) ->
    {stop, {shutdown, opener_down}, State};
handle_info(Msg, State) ->
    ok = beamtalk_actor:clear_propagated_author(),
    handle_port_info(Msg, State).

-spec handle_port_info(term(), map()) -> {noreply, map()}.
handle_port_info({Port, {data, _Packet}}, #{port := Port, port_closed := true} = State) ->
    %% Port was closed — discard any queued data arriving after close.
    {noreply, State};
handle_port_info({Port, {data, Packet}}, #{port := Port} = State) ->
    case erlang:binary_to_term(Packet, [safe]) of
        {stdout, _ChildId, Data} ->
            push_lines(stdout, Data, State);
        {stderr, _ChildId, Data} ->
            push_lines(stderr, Data, State);
        {exit, _ChildId, Code} ->
            ?LOG_INFO("ReactiveSubprocess exited", #{exit_code => Code}),
            %% Flush pending partial lines, then notify the delegate.
            S0 = push_pending(stdout, fail_pending_writes(State)),
            S1 = push_pending(stderr, S0),
            (try
                beamtalk_exec_port:close(Port)
            catch
                _:_ -> ok
            end),
            NewState = S1#{exit_code => Code, port_closed => true},
            cast_notify(NewState, 'subprocessExit:from:', [Code]),
            {noreply, NewState};
        Event ->
            {noreply,
                beamtalk_subprocess_port:handle_stdin_event('ReactiveSubprocess', Event, State)}
    end;
handle_port_info({Port, {exit_status, _N}}, #{port := Port, port_closed := true} = State) ->
    %% Port was already closed cleanly via the {exit} handler — discard.
    {noreply, State};
handle_port_info({Port, {exit_status, _N}}, #{port := Port} = State) ->
    %% beamtalk_exec binary itself exited unexpectedly.
    ?LOG_WARNING("ReactiveSubprocess exec port exited unexpectedly"),
    S0 = push_pending(stdout, fail_pending_writes(State)),
    S1 = push_pending(stderr, S0),
    NewState = S1#{port_closed => true},
    cast_notify(NewState, 'subprocessExit:from:', [maps:get(exit_code, NewState, nil)]),
    {noreply, NewState};
handle_port_info(_Msg, State) ->
    {noreply, State}.

-doc """
Redact what `writeLine:` writes from `sys:get_status` and crash reports
(BT-6730): callers send secrets that way. A `native:` class cannot declare
`class secretSelectors`, so its backing module does it here.
""".
-spec format_status(map()) -> map().
format_status(Status) ->
    beamtalk_actor_redaction:format_status(?MODULE, Status).

-doc """
The `{Slots, Selectors}` metadata a compiled actor bakes in. Exported for the
runtime's crash and supervisor report filter, which looks it up by this module.
The slots are the start config keys that hold the child's environment, which
a supervisor's reports would print (BT-6768). The state does not keep it.
""".
-spec '__beamtalk_secrets'() -> beamtalk_actor_redaction:secrets().
'__beamtalk_secrets'() ->
    {[env, cleanEnv, clean_env], ['writeLine:']}.

-doc """
What a send answers once this server has ended (BT-7379), see
`beamtalk_actor_send:after_end/3`.
""".
-spec '__beamtalk_after_end'(atom()) -> beamtalk_actor_send:after_end().
'__beamtalk_after_end'(Selector) ->
    beamtalk_subprocess_port:after_end('ReactiveSubprocess', Selector).

-doc "No-op hot reload.".
-spec code_change(term(), map(), term()) -> {ok, map()}.
code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

-doc "Clean up the port and child when the gen_server stops.".
-spec terminate(term(), map()) -> ok.
terminate(_Reason, State) ->
    beamtalk_subprocess_port:cleanup_port(State).

%%% ============================================================================
%%% Internal handlers
%%% ============================================================================

-doc "Write Data + newline to subprocess stdin.".
-spec handle_writeLine(iodata() | beamtalk_string:t(), term(), map()) ->
    {reply, {error, #beamtalk_error{}}, map()} | {noreply, map()}.
%% BT-5248/BT-5259: reply is the port's answer; a dead port errors and is torn
%% down like an unexpected exit_status.
handle_writeLine(Data, From, State) ->
    case beamtalk_subprocess_port:handle_write_line('ReactiveSubprocess', Data, From, State) of
        {port_dead, Err, S0} ->
            NewState = (push_pending(stderr, push_pending(stdout, S0)))#{port_closed => true},
            cast_notify(NewState, 'subprocessExit:from:', [maps:get(exit_code, NewState, nil)]),
            {reply, {error, Err}, NewState};
        Result ->
            Result
    end.

-doc """
Kill the subprocess, close the exec port, fail the waiting writers, and stop.
The port can be closed already, as for `beamtalk_subprocess`.
""".
-spec handle_close(map()) -> {stop, normal, nil, map()}.
handle_close(State) ->
    case maps:get(port_closed, State, false) of
        true ->
            {stop, normal, nil, State};
        false ->
            #{port := Port, child_id := ChildId} = State,
            beamtalk_subprocess_port:kill_and_close(Port, ChildId),
            {stop, normal, nil, (fail_pending_writes(State))#{port_closed => true}}
    end.

-doc "Fail the `writeLine:` callers still awaiting the port's answer.".
-spec fail_pending_writes(map()) -> map().
fail_pending_writes(State) ->
    beamtalk_subprocess_port:fail_pending_writes('ReactiveSubprocess', State).

%%% ============================================================================
%%% Internal helpers
%%% ============================================================================

-doc """
Push complete lines from Data to the notify actor.

Combines the pending fragment with new data, splits on newlines, and casts
each complete line to the notify actor. Stores the remainder as new pending.
""".
-spec push_lines(stdout | stderr, binary(), map()) -> {noreply, map()}.
push_lines(stdout, Data, #{stdout_pending := Pending} = State) ->
    {Lines, Remainder} = beamtalk_subprocess_port:flush_and_collect(Pending, Data),
    lists:foreach(
        %% BT-4173: pushed lines are Strings (bytes pass through unchecked —
        %% push delivery has no failure channel, as in beamtalk_subprocess).
        fun(Line) ->
            cast_notify(State, 'subprocessLine:from:', [
                beamtalk_primitive:string_from_binary(Line)
            ])
        end,
        Lines
    ),
    {noreply, State#{stdout_pending => Remainder}};
push_lines(stderr, Data, #{stderr_pending := Pending} = State) ->
    {Lines, Remainder} = beamtalk_subprocess_port:flush_and_collect(Pending, Data),
    lists:foreach(
        fun(Line) ->
            cast_notify(State, 'subprocessStderrLine:from:', [
                beamtalk_primitive:string_from_binary(Line)
            ])
        end,
        Lines
    ),
    {noreply, State#{stderr_pending => Remainder}}.

-doc """
Flush any pending partial line and push it to the notify actor.

Called on subprocess exit: the final output may not end with a newline.
""".
-spec push_pending(stdout | stderr, map()) -> map().
push_pending(stdout, #{stdout_pending := <<>>} = State) ->
    State;
push_pending(stdout, #{stdout_pending := Partial} = State) ->
    cast_notify(State, 'subprocessLine:from:', [
        beamtalk_primitive:string_from_binary(Partial)
    ]),
    State#{stdout_pending => <<>>};
push_pending(stderr, #{stderr_pending := <<>>} = State) ->
    State;
push_pending(stderr, #{stderr_pending := Partial} = State) ->
    cast_notify(State, 'subprocessStderrLine:from:', [
        beamtalk_primitive:string_from_binary(Partial)
    ]),
    State#{stderr_pending => <<>>}.

-doc """
Cast a message to the notify actor.

Appends self_ref as the `from:` argument so the delegate knows which
ReactiveSubprocess sent the event.
""".
-spec cast_notify(map(), atom(), list()) -> ok.
cast_notify(#{notify := Notify, self_ref := SelfRef}, Selector, Args) ->
    %% The record already carries the notify actor's class (BT-4949), so the
    %% send does not look it up from the pid.
    beamtalk_actor:cast_send_known(
        Notify#beamtalk_object.pid, Notify#beamtalk_object.class, Selector, Args ++ [SelfRef]
    ).
