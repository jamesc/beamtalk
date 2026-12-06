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
  stdin_unwritten => queue:queue(From)     % queued, awaiting stdin_written/failed
}
```

== SubprocessDelegate Protocol ==

The `notify` actor must implement:
* `subprocessLine:from:` — called for each stdout line
* `subprocessStderrLine:from:` — called for each stderr line
* `subprocessExit:from:` — called when the subprocess exits

== Selectors ==

* `{'writeLine:', [Data]}` — append newline and write to subprocess stdin
* `{exitCode, []}` — returns nil while running, integer after exit
* `{close, []}` — send kill command to helper, close port

`readLine`, `lines`, `stderrLines`, `readStderrLine` are absent by design
(DNU enforced structurally — no methods = no runtime guard needed).

== References ==

* ADR 0051 "Subprocess Execution" — push tier design
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% Public API
-export([start_link/1, start/1]).
%% Class-side constructors (ADR 0101): called via FFI from the compiled
%% `bt@stdlib@reactive_subprocess` native facade's class methods.
-export([open/3, open/5]).

%% gen_server callbacks
-export([
    init/1,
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
    env => #{binary() => binary()},
    dir => binary(),
    notify := #beamtalk_object{}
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
`Result error:` — neither crashes the calling class process. Returns
`Result ok: proc` on success.
""".
-spec open(term(), term(), term()) -> beamtalk_result:t().
open(Command, Args, Notify) when is_record(Notify, beamtalk_object) ->
    Executable = unwrap_text_arg(Command, 'open:args:notify:'),
    ArgsList = beamtalk_subprocess_port:bt_array_to_list(
        'ReactiveSubprocess', Args, 'open:args:notify:'
    ),
    BinArgs = beamtalk_subprocess_port:normalize_args(
        'ReactiveSubprocess', ArgsList, 'open:args:notify:'
    ),
    start_subprocess(
        #{executable => Executable, args => BinArgs, notify => Notify}, 'open:args:notify:'
    );
open(_Command, _Args, _Notify) ->
    beamtalk_error:raise_type_error('ReactiveSubprocess', 'open:args:notify:', undefined).

-doc """
Open a reactive subprocess with environment and working directory.

Class-side constructor for `ReactiveSubprocess open:args:env:dir:notify:`; see
`open/3` for the validation/spawn contract.
""".
-spec open(term(), term(), term(), term(), term()) -> beamtalk_result:t().
open(Command, Args, Env, Dir, Notify) when is_map(Env), is_record(Notify, beamtalk_object) ->
    Executable = unwrap_text_arg(Command, 'open:args:env:dir:notify:'),
    BinDir = unwrap_text_arg(Dir, 'open:args:env:dir:notify:'),
    ArgsList = beamtalk_subprocess_port:bt_array_to_list(
        'ReactiveSubprocess', Args, 'open:args:env:dir:notify:'
    ),
    BinArgs = beamtalk_subprocess_port:normalize_args(
        'ReactiveSubprocess', ArgsList, 'open:args:env:dir:notify:'
    ),
    EnvMap = maps:without([?BT_CLASS_TAG_KEY], Env),
    BinEnv = beamtalk_subprocess_port:normalize_env(
        'ReactiveSubprocess', EnvMap, 'open:args:env:dir:notify:'
    ),
    start_subprocess(
        #{
            executable => Executable,
            args => BinArgs,
            env => BinEnv,
            dir => BinDir,
            notify => Notify
        },
        'open:args:env:dir:notify:'
    );
open(_Command, _Args, _Env, _Dir, _Notify) ->
    beamtalk_error:raise_type_error('ReactiveSubprocess', 'open:args:env:dir:notify:', undefined).

%% BT-4173: command/dir arrive tagged from Beamtalk — unwrap to bytes.
unwrap_text_arg(Value, Selector) ->
    beamtalk_text:unwrap_or_raise(Value, 'ReactiveSubprocess', Selector, undefined).

-doc """
Start a supervised beamtalk_reactive_subprocess gen_server.

Returns `Result ok: subprocessObject` on success, `Result error:` if the
process cannot be started (e.g. binary not found, permission denied).
""".
-spec start_subprocess(map(), atom()) -> beamtalk_result:t().
start_subprocess(Config, Selector) ->
    case beamtalk_reactive_subprocess_sup:start_child(Config) of
        {ok, Pid} ->
            beamtalk_result:from_tagged_tuple(
                {ok, #beamtalk_object{
                    class = 'ReactiveSubprocess',
                    class_mod = 'bt@stdlib@reactive_subprocess',
                    pid = Pid
                }}
            );
        {error, Reason} ->
            Err0 = beamtalk_error:new(runtime_error, 'ReactiveSubprocess', Selector),
            Err1 = beamtalk_error:with_message(
                Err0,
                beamtalk_error:chars_to_binary(
                    io_lib:format("Failed to start reactive subprocess: ~tp", [Reason])
                )
            ),
            %% BT-4236: keep the supervisor's term for `Exception>>reason`.
            Err2 = beamtalk_error:with_details(Err1, #{reason => Reason}),
            beamtalk_result:from_tagged_tuple({error, Err2})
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

-doc "Start an unlinked reactive subprocess gen_server (useful in tests).".
-spec start(config()) -> {ok, pid()} | {error, term()}.
start(Config) ->
    gen_server:start(?MODULE, Config, []).

%%% ============================================================================
%%% gen_server callbacks
%%% ============================================================================

-doc "Open the exec port, spawn the child subprocess, and store self-reference.".
-spec init(config()) -> {ok, map()} | {stop, term()}.
init(Config) ->
    beamtalk_logging_config:set_domain(stdlib),
    Executable = maps:get(executable, Config),
    Args = maps:get(args, Config, []),
    Options = maps:with([env, dir], Config),
    Notify = maps:get(notify, Config),
    Port = beamtalk_subprocess_port:open(),
    ChildId = 0,
    beamtalk_subprocess_port:spawn_child(Port, ChildId, Executable, Args, Options),
    ?LOG_INFO("ReactiveSubprocess spawned", #{executable => Executable, child_id => ChildId}),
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
    {ok, State}.

-doc "Dispatch sync calls.".
-spec handle_call(term(), term(), map()) -> {reply, term(), map()} | {noreply, map()}.
%% Every call starts without the session author an earlier call carried in, so
%% a bare 2-tuple call never runs under it (BT-5857); the 3-tuple clause then
%% restores the author its own context carries.
handle_call(Msg, From, State) ->
    ok = beamtalk_actor:clear_propagated_author(),
    dispatch_call(Msg, From, State).

-spec dispatch_call(term(), term(), map()) -> {reply, term(), map()} | {noreply, map()}.
%% Strip propagated context from 3-tuple messages (ADR 0069 Phase 2b)
dispatch_call({Selector, Args, PropCtx}, From, State) when is_map(PropCtx) ->
    beamtalk_actor:restore_propagated_ctx(PropCtx),
    dispatch_call({Selector, Args}, From, State);
dispatch_call({'writeLine:', [Data]}, From, State) ->
    handle_writeLine(Data, From, State);
dispatch_call({exitCode, []}, _From, State) ->
    {reply, maps:get(exit_code, State, nil), State};
dispatch_call({close, []}, _From, State) ->
    handle_close(State);
dispatch_call(Msg, _From, State) ->
    Meta =
        case Msg of
            {Selector, Args} when is_atom(Selector), is_list(Args) ->
                #{selector => Selector, arity => length(Args)};
            _ ->
                #{message_kind => unknown_call}
        end,
    ?LOG_WARNING("Unknown call", Meta),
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
-spec handle_info(term(), map()) -> {noreply, map()}.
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
                beamtalk_subprocess_port:close(Port)
            catch
                _:_ -> ok
            end),
            NewState = S1#{exit_code => Code, port_closed => true},
            cast_notify(NewState, 'subprocessExit:from:', [Code]),
            {noreply, NewState};
        {stdin_queued, _ChildId} ->
            %% BT-5248: the oldest writeLine: was accepted; it waits on for
            %% the writer thread's report (BT-5269).
            {noreply, beamtalk_subprocess_port:write_queued('ReactiveSubprocess', State)};
        {stdin_written, _ChildId} ->
            %% BT-5269: the oldest queued line is in the child's stdin pipe.
            {noreply, beamtalk_subprocess_port:write_written(State)};
        {stdin_failed, _ChildId, Reason} ->
            %% BT-5269: the child exited or closed its stdin before taking the
            %% oldest queued line: it and every line queued behind it raise,
            %% and so does every later writeLine:.
            ?LOG_WARNING("ReactiveSubprocess stdin write failed", #{
                reason => Reason, domain => [beamtalk, stdlib]
            }),
            {noreply, beamtalk_subprocess_port:write_failed('ReactiveSubprocess', Reason, State)};
        {error, _ChildId, write_stdin, Reason} ->
            %% A line was not delivered (the child is not reading its input,
            %% or closed it): that writeLine: raises, and so does every later
            %% one, since the stream the child sees is broken (BT-5248).
            ?LOG_WARNING("ReactiveSubprocess stdin write dropped", #{
                reason => Reason, domain => [beamtalk, stdlib]
            }),
            {noreply, beamtalk_subprocess_port:write_dropped('ReactiveSubprocess', Reason, State)};
        {error, _ChildId, Command, Reason} ->
            ?LOG_WARNING("ReactiveSubprocess command refused by exec port", #{
                command => Command, reason => Reason, domain => [beamtalk, stdlib]
            }),
            {noreply, State};
        _Other ->
            {noreply, State}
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

-doc "No-op hot reload.".
-spec code_change(term(), map(), term()) -> {ok, map()}.
code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

-doc "Clean up the port and child when the gen_server stops.".
-spec terminate(term(), map()) -> ok.
terminate(_Reason, State) ->
    case maps:get(port_closed, State, false) of
        true ->
            ok;
        false ->
            Port = maps:get(port, State),
            ChildId = maps:get(child_id, State),
            (try
                beamtalk_subprocess_port:kill_child(Port, ChildId)
            catch
                _:_ -> ok
            end),
            (try
                beamtalk_subprocess_port:close(Port)
            catch
                _:_ -> ok
            end),
            ok
    end.

%%% ============================================================================
%%% Internal handlers
%%% ============================================================================

-doc "Write Data + newline to subprocess stdin.".
-spec handle_writeLine(iodata() | beamtalk_string:t(), term(), map()) ->
    {reply, {error, #beamtalk_error{}}, map()} | {noreply, map()}.
%% BT-4173: lines arrive tagged from Beamtalk — unwrap to bytes.
handle_writeLine({beamtalk_string, B}, From, State) when is_binary(B) ->
    handle_writeLine(B, From, State);
handle_writeLine(_Data, _From, #{stdin_dropped := Reason} = State) ->
    %% BT-5195: an earlier line could not be delivered (the child is not
    %% reading its input, or closed it), so the stream it sees is broken.
    Err = beamtalk_subprocess_port:stdin_dropped_error('ReactiveSubprocess', Reason),
    {reply, {error, Err}, State};
handle_writeLine(Data, From, State) ->
    #{port := Port, child_id := ChildId, port_closed := PortClosed} = State,
    case PortClosed of
        true ->
            Err = beamtalk_error:new(port_closed, 'ReactiveSubprocess', 'writeLine:'),
            {reply, {error, Err}, State};
        false ->
            try iolist_to_binary(Data) of
                Bin ->
                    Line = <<Bin/binary, $\n>>,
                    %% BT-5248/BT-5259: reply is the port's answer; a dead port errors
                    %% and is torn down like an unexpected exit_status.
                    case
                        beamtalk_subprocess_port:submit_write(
                            'ReactiveSubprocess', Port, ChildId, Line, From, State
                        )
                    of
                        {port_dead, Err, S0} ->
                            S1 = push_pending(stderr, push_pending(stdout, S0)),
                            NewState = S1#{port_closed => true},
                            cast_notify(
                                NewState, 'subprocessExit:from:', [
                                    maps:get(exit_code, NewState, nil)
                                ]
                            ),
                            {reply, {error, Err}, NewState};
                        Noreply ->
                            Noreply
                    end
            catch
                error:badarg ->
                    Err = beamtalk_error:new(type_error, 'ReactiveSubprocess', 'writeLine:'),
                    {reply, {error, Err}, State}
            end
    end.

-doc "Kill subprocess and close the exec port.".
-spec handle_close(map()) -> {reply, nil, map()}.
handle_close(State) ->
    case maps:get(port_closed, State, false) of
        true ->
            {reply, nil, State};
        false ->
            #{port := Port, child_id := ChildId} = State,
            (try
                beamtalk_subprocess_port:kill_child(Port, ChildId)
            catch
                _:_ -> ok
            end),
            (try
                beamtalk_subprocess_port:close(Port)
            catch
                _:_ -> ok
            end),
            {reply, nil, (fail_pending_writes(State))#{port_closed => true}}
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
