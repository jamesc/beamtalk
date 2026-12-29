%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_subprocess).
-behaviour(gen_server).

%%% **DDD Context:** Actor System Context

-moduledoc """
OTP gen_server for interactive subprocess management (ADR 0051, ADR 0056).

Each `beamtalk_subprocess` process owns one port to the `beamtalk_exec`
Rust helper binary and manages exactly one child subprocess (ChildId = 0).
stdout and stderr data are buffered independently in OTP queues; callers
block via deferred `gen_server:reply/2` until a complete line is available.

Native backing gen_server for the Subprocess class (ADR 0056). The compiled
facade module (`bt@stdlib@subprocess`) handles class/instance dispatch;
this module only exports `start_link/1` and gen_server callbacks.

== State Map ==

```erlang
#{
  port          => port(),      % beamtalk_exec port
  child_id      => 0,           % fixed — one child per gen_server
  {stdout, buffer}  => queue:queue(binary()),  % complete buffered lines
  {stdout, pending} => binary(),              % partial line fragment
  {stdout, waiting} => From | {timer, From, TimerRef} | undefined,
  {stderr, buffer}  => queue:queue(binary()),  % complete buffered lines
  {stderr, pending} => binary(),              % partial line fragment
  {stderr, waiting} => From | {timer, From, TimerRef} | undefined,
  exit_code     => nil | non_neg_integer(),
  port_closed   => boolean(),
  child_exited  => boolean(),
  stdin_dropped => binary(),    % only once the exec port dropped a write
  stdin_waiters => queue:queue(From),   % writeLine: callers awaiting stdin_queued
  stdin_unwritten => queue:queue(From)  % queued, awaiting stdin_written/failed
}
```

== Selectors ==

* `{'writeLine:', [Data]}` — append newline and write to subprocess stdin
* `{readLine, []}` — deferred reply; blocks until a stdout line or EOF
* `{'readLine:', [Timeout]}` — like readLine but returns nil after Timeout ms
* `{readStderrLine, []}` — deferred reply; blocks until a stderr line or EOF
* `{'readStderrLine:', [Timeout]}` — like readStderrLine but returns nil after Timeout ms
* `{lines, []}` — returns a Stream whose generator calls readLine via gen_server:call
* `{stderrLines, []}` — returns a Stream whose generator calls readStderrLine via gen_server:call
* `{exitCode, []}` — returns nil while running, integer after exit
* `{close, []}` — send kill command to helper, close port, end this process

`close` ends the server (BT-7379), so nothing is left of a program its user is
done with. A send that comes later is answered by `'__beamtalk_after_end'/1`,
in the sender. A program that ended by itself keeps its server, which holds the
output and the exit code, until `close` or `stop`.

== References ==

* ADR 0051 "Subprocess Execution" — Tier 2 design
* ADR 0056 "Native Erlang-Backed Actors" — native: + self delegate
* ADR 0021 "Streams and I/O" — Stream generator pattern
* `beamtalk_exec_port` — low-level port commands
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% Public API
-export([open/2, open/3, open/4, openClean/4]).
-export([start_link/1]).
-ifdef(TEST).
-export([start/1]).
-endif.

%% gen_server callbacks
-export([format_status/1, '__beamtalk_secrets'/0, '__beamtalk_after_end'/1]).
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

-type channel() :: stdout | stderr.

-type config() :: #{
    executable := binary(),
    args => [binary()],
    env => #{binary() => binary() | nil},
    cleanEnv => #{binary() => binary()},
    dir => binary()
}.

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc """
Start a linked subprocess gen_server.

Config must contain `executable` (binary path or name on PATH).
Optional keys: `args` (Beamtalk Array or Erlang list of binaries),
`env` (#{binary() => binary() | nil}, added to the inherited environment, `nil`
removing a variable) or `cleanEnv` (no `nil`, the whole environment), `dir` (binary()).

Called by the native facade's `spawn/1` via `spawnWith:`.
""".
-spec start_link(config()) -> {ok, pid()} | {error, term()}.
start_link(Config) ->
    gen_server:start_link(?MODULE, Config, []).

-ifdef(TEST).
-doc "Start an unlinked subprocess gen_server (tests only).".
-spec start(config()) -> {ok, pid()} | {error, term()}.
start(Config) ->
    gen_server:start(?MODULE, Config, []).
-endif.

-doc """
Class-side constructor for `Subprocess open:args:` (ADR 0101). See `start_result/2`.
""".
-spec open(term(), term()) -> beamtalk_result:t().
open(Command, Args) ->
    start_result('open:args:', #{executable => Command, args => Args}).

-doc "Class-side constructor for `Subprocess open:args:dir:`.".
-spec open(term(), term(), term()) -> beamtalk_result:t().
open(Command, Args, Dir) ->
    start_result('open:args:dir:', #{executable => Command, args => Args, dir => Dir}).

-doc "Class-side constructor for `Subprocess open:args:env:dir:`.".
-spec open(term(), term(), term(), term()) -> beamtalk_result:t().
open(Command, Args, Env, Dir) ->
    start_result('open:args:env:dir:', #{
        executable => Command, args => Args, env => Env, dir => Dir
    }).

-doc "Class-side constructor for `Subprocess open:args:cleanEnv:dir:` (BT-6730).".
-spec openClean(term(), term(), term(), term()) -> beamtalk_result:t().
openClean(Command, Args, Env, Dir) ->
    start_result('open:args:cleanEnv:dir:', #{
        executable => Command, args => Args, cleanEnv => Env, dir => Dir
    }).

%% Not `spawnWith:`, which raises a failed start (BT-6882): the start is linked
%% but trapped, so it is a `Result error:` that says what failed and does not
%% take the caller down.
-spec start_result(atom(), map()) -> beamtalk_result:t().
start_result(Selector, Config) ->
    case beamtalk_actor_start:safe_start_native(?MODULE, Config, none, linked) of
        {ok, Pid} ->
            beamtalk_result:from_tagged_tuple(
                {ok, #beamtalk_object{
                    class = 'Subprocess', class_mod = 'bt@stdlib@subprocess', pid = Pid
                }}
            );
        {error, #beamtalk_error{} = Err} ->
            %% Config checks are shared with `spawnWith:`; name what the caller sent.
            beamtalk_result:from_tagged_tuple(
                {error, Err#beamtalk_error{selector = Selector}}
            );
        {error, Reason} ->
            Err = beamtalk_subprocess_port:start_crashed(
                'Subprocess', Selector, "Failed to start subprocess", Reason
            ),
            beamtalk_result:from_tagged_tuple({error, Err})
    end.

%%% ============================================================================
%%% gen_server callbacks
%%% ============================================================================

-doc """
Validate config, open the exec port and start the child subprocess. A program
that does not start fails the start with a structured error.

Accepts raw Beamtalk values from `spawnWith:`: the `args` field may be a
Beamtalk Array (tagged map) which is coerced to an Erlang list. The `env`
field has its `$beamtalk_class` key stripped if present.
""".
-spec init(config()) -> {ok, map()} | {stop | error, term()}.
init(Config) ->
    ok = beamtalk_logging_config:set_domain(stdlib),
    try beamtalk_subprocess_port:validate_config('Subprocess', [], Config) of
        #{executable := Executable, args := Args} = ValidConfig ->
            Options = maps:with([env, clean_env, dir], ValidConfig),
            case beamtalk_subprocess_port:open_exec('Subprocess') of
                {ok, Port} ->
                    ChildId = 0,
                    beamtalk_exec_port:start_child(Port, ChildId, Executable, Args, Options),
                    start_state(Executable, Port, ChildId, Options);
                {error, Missing} ->
                    {error, Missing}
            end
    catch
        %% A bad `spawnWith:` config is the caller's error, not a failed start.
        error:#{error := #beamtalk_error{} = Err} ->
            {stop, beamtalk_error:as_config_rejection(Err)}
    end.

start_state(Executable, Port, ChildId, Options) ->
    Start = maps:merge(#{executable => Executable}, maps:with([dir], Options)),
    case beamtalk_subprocess_port:confirm_start('Subprocess', Port, ChildId, Start) of
        {error, Err} ->
            {stop, Err};
        ok ->
            ?LOG_INFO("Subprocess spawned", #{
                executable => Executable, child_id => ChildId, domain => [beamtalk, stdlib]
            }),
            State = #{
                port => Port,
                child_id => ChildId,
                {stdout, buffer} => queue:new(),
                {stdout, pending} => <<>>,
                {stdout, waiting} => undefined,
                {stderr, buffer} => queue:new(),
                {stderr, pending} => <<>>,
                {stderr, waiting} => undefined,
                exit_code => nil,
                child_exited => false,
                port_closed => false
            },
            {ok, State}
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
dispatch_call({readLine, []}, From, State) ->
    read_line_for(stdout, From, infinity, State);
dispatch_call({'readLine:', [Timeout]}, From, State) when is_integer(Timeout), Timeout > 0 ->
    read_line_for(stdout, From, Timeout, State);
dispatch_call({readStderrLine, []}, From, State) ->
    read_line_for(stderr, From, infinity, State);
dispatch_call({'readStderrLine:', [Timeout]}, From, State) when is_integer(Timeout), Timeout > 0 ->
    read_line_for(stderr, From, Timeout, State);
dispatch_call({lines, []}, _From, State) ->
    Pid = self(),
    Stream = make_readline_stream(Pid, stdout),
    {reply, Stream, State};
dispatch_call({stderrLines, []}, _From, State) ->
    Pid = self(),
    Stream = make_readline_stream(Pid, stderr),
    {reply, Stream, State};
dispatch_call({exitCode, []}, _From, State) ->
    {reply, maps:get(exit_code, State, nil), State};
dispatch_call({close, []}, _From, State) ->
    handle_close(State);
dispatch_call(Msg, _From, State) ->
    ?LOG_WARNING("Unknown call", beamtalk_subprocess_port:unknown_call_meta(Msg)),
    {reply, {error, unknown_call}, State}.

-doc "Ignore casts.".
-spec handle_cast(term(), map()) -> {noreply, map()}.
handle_cast(_Msg, State) ->
    ok = beamtalk_actor:clear_propagated_author(),
    {noreply, State}.

-doc "Handle port data, timeouts, and port exit.".
-spec handle_info(term(), map()) -> {noreply, map()}.
handle_info(Msg, State) ->
    ok = beamtalk_actor:clear_propagated_author(),
    handle_port_info(Msg, State).

-spec handle_port_info(term(), map()) -> {noreply, map()}.
handle_port_info({Port, {data, Packet}}, #{port := Port} = State) ->
    case erlang:binary_to_term(Packet, [safe]) of
        {stdout, _ChildId, Data} ->
            buffer_and_maybe_reply(stdout, Data, State);
        {stderr, _ChildId, Data} ->
            buffer_and_maybe_reply(stderr, Data, State);
        {exit, _ChildId, Code} ->
            ?LOG_INFO("Subprocess exited", #{exit_code => Code, domain => [beamtalk, stdlib]}),
            %% `exit` is the child's last event: beamtalk-exec sends it once
            %% the output pipes close, or after a bounded drain if a
            %% grandchild holds them (BT-5195), and drops anything later.
            %% Flush any partial line and close the port now.
            (try
                beamtalk_exec_port:close(Port)
            catch
                _:_ -> ok
            end),
            {noreply,
                close_readers(
                    (fail_pending_writes(State))#{exit_code => Code, child_exited => true}
                )};
        Event ->
            {noreply, beamtalk_subprocess_port:handle_stdin_event('Subprocess', Event, State)}
    end;
handle_port_info({Port, {exit_status, _N}}, #{port := Port, port_closed := true} = State) ->
    %% Port was already closed cleanly via the {exit} handler.  OTP delivers
    %% {exit_status} even for ports closed by port_close/1, so this is normal
    %% on the happy path — discard without logging.
    {noreply, State};
handle_port_info({Port, {exit_status, _N}}, #{port := Port} = State) ->
    %% beamtalk_exec binary itself exited unexpectedly — treat all channels as EOF.
    ?LOG_WARNING("Exec port exited unexpectedly", #{domain => [beamtalk, stdlib]}),
    {noreply, close_readers(fail_pending_writes(State))};
handle_port_info({read_timeout, Channel}, State) ->
    WaitKey = {Channel, waiting},
    case maps:get(WaitKey, State, undefined) of
        undefined ->
            %% Timer fired after data already arrived — ignore
            {noreply, State};
        {timer, From, _TimerRef} ->
            gen_server:reply(From, nil),
            {noreply, State#{WaitKey => undefined}};
        _Other ->
            {noreply, State}
    end;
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
`beamtalk_actor_send:after_end/3`. There is no more output, so a read answers
`nil` and a stream is empty, as at the end of a program's output.
""".
-spec '__beamtalk_after_end'(atom()) -> beamtalk_actor_send:after_end().
'__beamtalk_after_end'(Selector) when
    Selector =:= readLine;
    Selector =:= 'readLine:';
    Selector =:= readStderrLine;
    Selector =:= 'readStderrLine:'
->
    {ok, nil};
'__beamtalk_after_end'(lines) ->
    {ok, beamtalk_stream:make_stream(fun() -> done end, stream_name(stdout))};
'__beamtalk_after_end'(stderrLines) ->
    {ok, beamtalk_stream:make_stream(fun() -> done end, stream_name(stderr))};
'__beamtalk_after_end'(Selector) ->
    beamtalk_subprocess_port:after_end('Subprocess', Selector).

-doc "No-op hot reload — state schema is stable.".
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
%% BT-5248: the reply is the port's answer (queued or dropped).
%% BT-5259: a dead port is an error reply and the same teardown as an
%% unexpected exit_status, not a gen_server crash.
handle_writeLine(Data, From, State) ->
    case beamtalk_subprocess_port:handle_write_line('Subprocess', Data, From, State) of
        {port_dead, Err, S0} -> {reply, {error, Err}, close_readers(S0)};
        Result -> Result
    end.

-doc "Fail the `writeLine:` callers still awaiting the port's answer.".
-spec fail_pending_writes(map()) -> map().
fail_pending_writes(State) ->
    beamtalk_subprocess_port:fail_pending_writes('Subprocess', State).

-doc """
Kill the subprocess, close the exec port, answer whoever waits, and stop. The
port can be closed already: the program has ended, or this server was closed by
the code before BT-7379, which left it running.
""".
-spec handle_close(map()) -> {stop, normal, nil, map()}.
handle_close(State) ->
    case maps:get(port_closed, State, false) of
        true ->
            {stop, normal, nil, State};
        false ->
            #{port := Port, child_id := ChildId} = State,
            S0 = fail_pending_writes(State),
            beamtalk_subprocess_port:kill_and_close(Port, ChildId),
            {stop, normal, nil, close_readers(S0)}
    end.

-doc """
Tear the readers down once the port is gone: flush both channels' partial
lines, mark the port closed, and answer any waiting reader (EOF, or the line
just flushed).
""".
-spec close_readers(map()) -> map().
close_readers(State) ->
    S0 = flush_pending(stdout, State),
    S1 = flush_pending(stderr, S0),
    S2 = maybe_reply_eof(stdout, S1#{port_closed => true}),
    maybe_reply_eof(stderr, S2).

-doc """
Deferred-reply read for Channel (stdout or stderr).

Returns a buffered line immediately if one is available.
If the buffer is empty and the port is closed, returns nil (EOF).
Otherwise defers the reply: stashes From (with optional timer) in state;
`handle_info` or the timeout message will deliver the final reply.
""".
-spec read_line_for(channel(), term(), infinity | pos_integer(), map()) ->
    {reply, binary() | nil, map()} | {noreply, map()}.
read_line_for(Channel, From, Timeout, State) ->
    BufKey = {Channel, buffer},
    WaitKey = {Channel, waiting},
    Buffer = maps:get(BufKey, State),
    PortClosed = maps:get(port_closed, State, false),
    ExistingWaiter = maps:get(WaitKey, State, undefined),
    case queue:is_empty(Buffer) of
        false ->
            {{value, Line}, Rest} = queue:out(Buffer),
            %% BT-4173: lines answer Strings. Subprocess bytes pass through
            %% unchecked (`readLine` has no failure channel); Binary-mode
            %% reads are byte-exact for untrusted output.
            {reply, beamtalk_primitive:string_from_binary(Line), State#{BufKey => Rest}};
        true when PortClosed ->
            %% EOF — no more data will arrive
            {reply, nil, State};
        true when ExistingWaiter =/= undefined ->
            %% Single-consumer: reject concurrent readLine callers (ADR 0051)
            {reply, {error, read_in_progress}, State};
        true when Timeout =:= infinity ->
            %% Defer reply until data arrives via handle_info
            {noreply, State#{WaitKey => From}};
        true ->
            %% Defer with a timer; timeout message delivers nil
            TimerRef = erlang:send_after(Timeout, self(), {read_timeout, Channel}),
            {noreply, State#{WaitKey => {timer, From, TimerRef}}}
    end.

%%% ============================================================================
%%% Internal helpers
%%% ============================================================================

-doc "Buffer incoming data and reply to any waiting caller.".
-spec buffer_and_maybe_reply(channel(), binary(), map()) -> {noreply, map()}.
buffer_and_maybe_reply(Channel, Data, State) ->
    BufKey = {Channel, buffer},
    PendKey = {Channel, pending},
    WaitKey = {Channel, waiting},
    Buffer = maps:get(BufKey, State),
    Pending = maps:get(PendKey, State, <<>>),
    {Lines, Remainder} = beamtalk_subprocess_port:flush_and_collect(Pending, Data),
    NewBuffer = queue:join(Buffer, queue:from_list(Lines)),
    case maps:get(WaitKey, State, undefined) of
        undefined ->
            {noreply, State#{BufKey => NewBuffer, PendKey => Remainder}};
        Waiter ->
            case queue:is_empty(NewBuffer) of
                false ->
                    {{value, Line}, Rest} = queue:out(NewBuffer),
                    reply_to_waiter(Waiter, Line),
                    {noreply, State#{
                        BufKey => Rest,
                        PendKey => Remainder,
                        WaitKey => undefined
                    }};
                true ->
                    %% Data arrived but no complete lines yet — keep waiting
                    {noreply, State#{BufKey => NewBuffer, PendKey => Remainder}}
            end
    end.

-doc """
Flush any partial line from the pending buffer into the line queue.

Called on subprocess exit: the final output may not end with a newline.
Without this, partial data (e.g., `printf "hello"`) would be silently lost.
""".
-spec flush_pending(channel(), map()) -> map().
flush_pending(Channel, State) ->
    PendKey = {Channel, pending},
    BufKey = {Channel, buffer},
    case maps:get(PendKey, State, <<>>) of
        <<>> ->
            State;
        Partial ->
            Buffer = maps:get(BufKey, State),
            NewBuffer = queue:in(Partial, Buffer),
            State#{BufKey => NewBuffer, PendKey => <<>>}
    end.

-doc """
Reply to any waiting caller: buffered data if available, nil (EOF) if empty.

Called when the subprocess exits or the port closes. If the buffer has data
(e.g., a partial line flushed by `flush_pending/2`), reply with the first
line instead of nil — otherwise the data would be silently lost.
""".
-spec maybe_reply_eof(channel(), map()) -> map().
maybe_reply_eof(Channel, State) ->
    WaitKey = {Channel, waiting},
    BufKey = {Channel, buffer},
    case maps:get(WaitKey, State, undefined) of
        undefined ->
            State;
        Waiter ->
            Buffer = maps:get(BufKey, State),
            case queue:is_empty(Buffer) of
                true ->
                    reply_to_waiter(Waiter, nil),
                    State#{WaitKey => undefined};
                false ->
                    {{value, Line}, Rest} = queue:out(Buffer),
                    reply_to_waiter(Waiter, Line),
                    State#{WaitKey => undefined, BufKey => Rest}
            end
    end.

-doc "Reply to a waiting caller, cancelling any pending timer.".
-spec reply_to_waiter(term(), term()) -> ok.
reply_to_waiter({timer, From, TimerRef}, Value) ->
    erlang:cancel_timer(TimerRef),
    gen_server:reply(From, tag_line(Value));
reply_to_waiter(From, Value) ->
    gen_server:reply(From, tag_line(Value)).

%% BT-4173: line replies answer Strings; nil (EOF) passes through.
-spec tag_line(binary() | nil) -> beamtalk_string:t() | nil.
tag_line(nil) -> nil;
tag_line(Line) when is_binary(Line) -> beamtalk_primitive:string_from_binary(Line).

-doc """
Build a Stream whose generator calls readLine or readStderrLine via gen_server:call.

The generator executes in the caller's process (correct for Streams per ADR 0021).
Each step sends a sync message to the actor to get the next line.
Returns done when the subprocess sends nil (EOF), or has ended.
""".
-spec make_readline_stream(pid(), channel()) -> map().
make_readline_stream(Pid, Channel) ->
    CallKey =
        case Channel of
            stdout -> {readLine, []};
            stderr -> {readStderrLine, []}
        end,
    Gen = make_readline_gen(Pid, CallKey),
    beamtalk_stream:make_stream(Gen, stream_name(Channel)).

-spec stream_name(channel()) -> binary().
stream_name(stdout) -> <<"Subprocess.lines">>;
stream_name(stderr) -> <<"Subprocess.stderrLines">>.

-doc "Recursive generator: calls gen_server, returns done on nil.".
-spec make_readline_gen(pid(), term()) -> fun(() -> {binary(), fun()} | done).
make_readline_gen(Pid, CallKey) ->
    fun() ->
        try gen_server:call(Pid, CallKey, infinity) of
            nil -> done;
            Line -> {Line, make_readline_gen(Pid, CallKey)}
        catch
            exit:Reason:Stack ->
                case beamtalk_call_failure:callee_ended(Reason) of
                    true -> done;
                    false -> erlang:raise(exit, Reason, Stack)
                end
        end
    end.
