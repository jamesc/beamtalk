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
* `{close, []}` — send kill command to helper, close port

== References ==

* ADR 0051 "Subprocess Execution" — Tier 2 design
* ADR 0056 "Native Erlang-Backed Actors" — native: + self delegate
* ADR 0021 "Streams and I/O" — Stream generator pattern
* `beamtalk_exec_port` — low-level port commands
""".

-include_lib("kernel/include/logger.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% Public API
-export([start_link/1, start/1]).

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

-type channel() :: stdout | stderr.

-type config() :: #{
    executable := binary(),
    args => [binary()],
    env => #{binary() => binary()},
    dir => binary()
}.

%%% ============================================================================
%%% Public API
%%% ============================================================================

-doc """
Start a linked subprocess gen_server.

Config must contain `executable` (binary path or name on PATH).
Optional keys: `args` (Beamtalk Array or Erlang list of binaries),
`env` (#{binary() => binary()}), `dir` (binary()).

Called by the native facade's `spawn/1` via `spawnWith:`.
""".
-spec start_link(config()) -> {ok, pid()} | {error, term()}.
start_link(Config) ->
    gen_server:start_link(?MODULE, Config, []).

-doc "Start an unlinked subprocess gen_server (useful in tests).".
-spec start(config()) -> {ok, pid()} | {error, term()}.
start(Config) ->
    gen_server:start(?MODULE, Config, []).

%%% ============================================================================
%%% gen_server callbacks
%%% ============================================================================

-doc """
Validate config, open the exec port and spawn the child subprocess.

Accepts raw Beamtalk values from `spawnWith:`: the `args` field may be a
Beamtalk Array (tagged map) which is coerced to an Erlang list. The `env`
field has its `$beamtalk_class` key stripped if present.
""".
-spec init(config()) -> {ok, map()} | {stop, term()}.
init(Config) ->
    ok = beamtalk_logging_config:set_domain(stdlib),
    case validate_config(Config) of
        {ok, #{executable := Executable, args := Args} = ValidConfig} ->
            Options = maps:with([env, dir], ValidConfig),
            Port = beamtalk_exec_port:open(),
            ChildId = 0,
            beamtalk_exec_port:spawn_child(Port, ChildId, Executable, Args, Options),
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
            {ok, State};
        {error, Reason} ->
            {stop, config_error(Reason)}
    end.

-doc """
Translate a `validate_config/1` reason into a `#beamtalk_error{}` so a bad
`spawnWith:` config reaches the caller as a structured error, not a bare tuple.
""".
-spec config_error(term()) -> #beamtalk_error{}.
config_error({missing_key, Key}) ->
    config_type_error(<<"Missing required config key: ", (atom_to_binary(Key, utf8))/binary>>);
config_error({type_error, Field, Expected}) ->
    config_type_error(
        iolist_to_binary([
            <<"Config key ">>,
            atom_to_binary(Field, utf8),
            <<" ">>,
            config_expectation(Expected)
        ])
    ).

%% Beamtalk-facing wording for the reasons `validate_config/1` returns.
-spec config_expectation(atom()) -> binary().
config_expectation(expected_binary) -> <<"must be a String">>;
config_expectation(expected_binary_elements) -> <<"must be a List of Strings">>;
config_expectation(expected_binary_keys_and_values) -> <<"must be a Dictionary of Strings">>;
config_expectation(expected_list_or_array) -> <<"must be a List or Array">>;
config_expectation(invalid_array) -> <<"must be a valid Array">>;
config_expectation(expected_map) -> <<"must be a Dictionary">>.

%% A missing or ill-typed config key is reported as a `type_error`, like every
%% other `Subprocess` argument problem.
-spec config_type_error(binary()) -> #beamtalk_error{}.
config_type_error(Hint) ->
    beamtalk_error:new(type_error, 'Subprocess', 'spawnWith:', Hint).

-doc "Dispatch sync calls.".
-spec handle_call(term(), term(), map()) ->
    {reply, term(), map()} | {noreply, map()}.
%% Every call starts without the session author an earlier call carried in, so
%% a bare 2-tuple call never runs under it (BT-5860); the 3-tuple clause then
%% restores the author its own context carries.
handle_call(Msg, From, State) ->
    ok = beamtalk_actor:clear_propagated_author(),
    dispatch_call(Msg, From, State).

-spec dispatch_call(term(), term(), map()) ->
    {reply, term(), map()} | {noreply, map()}.
%% Strip propagated context from 3-tuple messages (ADR 0069 Phase 2b)
dispatch_call({Selector, Args, PropCtx}, From, State) when is_map(PropCtx) ->
    beamtalk_actor:restore_propagated_ctx(PropCtx),
    dispatch_call({Selector, Args}, From, State);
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
    ?LOG_WARNING("Unknown call", #{message => Msg, domain => [beamtalk, stdlib]}),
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
            S0 = flush_pending(stdout, fail_pending_writes(State)),
            S1 = flush_pending(stderr, S0),
            (try
                beamtalk_exec_port:close(Port)
            catch
                _:_ -> ok
            end),
            NewState = S1#{exit_code => Code, child_exited => true, port_closed => true},
            S2 = maybe_reply_eof(stdout, NewState),
            S3 = maybe_reply_eof(stderr, S2),
            {noreply, S3};
        {stdin_queued, _ChildId} ->
            %% BT-5248: the oldest writeLine: was accepted; it waits on for
            %% the writer thread's report (BT-5269).
            {noreply, beamtalk_subprocess_port:write_queued('Subprocess', State)};
        {stdin_written, _ChildId} ->
            %% BT-5269: the oldest queued line is in the child's stdin pipe.
            {noreply, beamtalk_subprocess_port:write_written(State)};
        {stdin_failed, _ChildId, Reason} ->
            %% BT-5269: the child exited or closed its stdin before taking the
            %% oldest queued line: it and every line queued behind it raise,
            %% and so does every later writeLine:.
            ?LOG_WARNING("Subprocess stdin write failed", #{
                reason => Reason, domain => [beamtalk, stdlib]
            }),
            {noreply, beamtalk_subprocess_port:write_failed('Subprocess', Reason, State)};
        {error, _ChildId, write_stdin, Reason} ->
            %% A line was not delivered (the child is not reading its input,
            %% or closed it): that writeLine: raises, and so does every later
            %% one, since the stream the child sees is broken (BT-5248).
            ?LOG_WARNING("Subprocess stdin write dropped", #{
                reason => Reason, domain => [beamtalk, stdlib]
            }),
            {noreply, beamtalk_subprocess_port:write_dropped('Subprocess', Reason, State)};
        {error, _ChildId, Command, Reason} ->
            ?LOG_WARNING("Subprocess command refused by exec port", #{
                command => Command, reason => Reason, domain => [beamtalk, stdlib]
            }),
            {noreply, State};
        _Other ->
            {noreply, State}
    end;
handle_port_info({Port, {exit_status, _N}}, #{port := Port, port_closed := true} = State) ->
    %% Port was already closed cleanly via the {exit} handler.  OTP delivers
    %% {exit_status} even for ports closed by port_close/1, so this is normal
    %% on the happy path — discard without logging.
    {noreply, State};
handle_port_info({Port, {exit_status, _N}}, #{port := Port} = State) ->
    %% beamtalk_exec binary itself exited unexpectedly — treat all channels as EOF.
    ?LOG_WARNING("Exec port exited unexpectedly", #{domain => [beamtalk, stdlib]}),
    S0 = flush_pending(stdout, fail_pending_writes(State)),
    S1 = flush_pending(stderr, S0),
    NewState = S1#{port_closed => true},
    S2 = maybe_reply_eof(stdout, NewState),
    S3 = maybe_reply_eof(stderr, S2),
    {noreply, S3};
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

-doc "No-op hot reload — state schema is stable.".
-spec code_change(term(), map(), term()) -> {ok, map()}.
code_change(_OldVsn, State, _Extra) ->
    {ok, State}.

-doc "Clean up the port and child when the gen_server stops.".
-spec terminate(term(), map()) -> ok.
terminate(_Reason, State) ->
    cleanup_port(State),
    ok.

%%% ============================================================================
%%% Config validation (moved from dispatch/3)
%%% ============================================================================

-doc """
Validate and normalize the config map from spawnWith:.

Coerces Beamtalk Arrays to Erlang lists, strips $beamtalk_class from env,
and validates types. Returns {ok, CleanConfig} or {error, Reason}.
""".
-spec validate_config(map()) -> {ok, config()} | {error, term()}.
validate_config(Config) when is_map(Config) ->
    %% BT-4173: paths arrive tagged from Beamtalk — unwrap to bytes.
    case text_bytes(maps:get(executable, Config, undefined)) of
        {ok, Executable} ->
            validate_config_args(Config, Executable);
        undefined ->
            {error, {missing_key, executable}};
        error ->
            {error, {type_error, executable, expected_binary}}
    end;
validate_config(_Other) ->
    {error, {type_error, config, expected_map}}.

%% Unwrap one text value to bytes; `undefined` and junk stay distinct so
%% callers can tell "missing" from "wrong type".
text_bytes(undefined) -> undefined;
text_bytes(Value) -> beamtalk_text:unwrap(Value).

-doc "Validate and coerce the args field.".
-spec validate_config_args(map(), binary()) -> {ok, config()} | {error, term()}.
validate_config_args(Config, Executable) ->
    RawArgs = maps:get(args, Config, []),
    case coerce_args(RawArgs) of
        {ok, ArgsList} ->
            case normalize_text_list(ArgsList) of
                {ok, BinArgs} ->
                    validate_config_env(Config, Executable, BinArgs);
                error ->
                    {error, {type_error, args, expected_binary_elements}}
            end;
        {error, _} = Err ->
            Err
    end.

normalize_text_list(List) ->
    normalize_text_list(List, []).

normalize_text_list([], Acc) ->
    {ok, lists:reverse(Acc)};
normalize_text_list([H | T], Acc) ->
    case beamtalk_text:unwrap(H) of
        {ok, B} -> normalize_text_list(T, [B | Acc]);
        error -> error
    end.

-doc "Validate and clean the env field.".
-spec validate_config_env(map(), binary(), [binary()]) -> {ok, config()} | {error, term()}.
validate_config_env(Config, Executable, ArgsList) ->
    Base = #{executable => Executable, args => ArgsList},
    case maps:get(env, Config, undefined) of
        undefined ->
            maybe_add_dir(Config, Base);
        Env when is_map(Env) ->
            CleanEnv = maps:without([?BT_CLASS_TAG_KEY], Env),
            case normalize_text_env(CleanEnv) of
                {ok, BinEnv} ->
                    maybe_add_dir(Config, Base#{env => BinEnv});
                {error, _} = Err ->
                    Err
            end;
        _Other ->
            {error, {type_error, env, expected_map}}
    end.

-doc "Optionally add the dir field.".
-spec maybe_add_dir(map(), config()) -> {ok, config()} | {error, term()}.
maybe_add_dir(Config, Base) ->
    case text_bytes(maps:get(dir, Config, undefined)) of
        undefined ->
            {ok, Base};
        {ok, Dir} ->
            {ok, Base#{dir => Dir}};
        error ->
            {error, {type_error, dir, expected_binary}}
    end.

-doc "Coerce a Beamtalk Array (tagged map) or plain list to an Erlang list.".
-spec coerce_args(term()) -> {ok, list()} | {error, term()}.
coerce_args(#{?BT_CLASS_TAG_KEY := 'Array', 'data' := Data} = Arr) when is_map(Data) ->
    {ok, beamtalk_tagged_map:array_to_list(Arr)};
coerce_args(#{?BT_CLASS_TAG_KEY := 'Array'}) ->
    {error, {type_error, args, invalid_array}};
coerce_args(List) when is_list(List) ->
    {ok, List};
coerce_args(_Other) ->
    {error, {type_error, args, expected_list_or_array}}.

-doc "Validate env keys/values are text and unwrap each to bytes.".
-spec normalize_text_env(map()) -> {ok, map()} | {error, term()}.
normalize_text_env(Env) ->
    try
        {ok,
            maps:from_list([
                {unwrap_text_entry(K), unwrap_text_entry(V)}
             || {K, V} <- maps:to_list(Env)
            ])}
    catch
        error:bad_text -> {error, {type_error, env, expected_binary_keys_and_values}}
    end.

unwrap_text_entry(Value) ->
    case beamtalk_text:unwrap(Value) of
        {ok, Bin} -> Bin;
        error -> error(bad_text)
    end.

%%% ============================================================================
%%% Internal handlers
%%% ============================================================================

-doc "Write Data + newline to subprocess stdin.".
-spec handle_writeLine(iodata() | beamtalk_string:t(), term(), map()) ->
    {reply, {error, #beamtalk_error{}}, map()} | {noreply, map()}.
%% BT-4173: a String arrives tagged — unwrap to bytes (a tuple is not iodata).
handle_writeLine({beamtalk_string, Bin}, From, State) when is_binary(Bin) ->
    handle_writeLine(Bin, From, State);
handle_writeLine(_Data, _From, #{stdin_dropped := Reason} = State) ->
    %% BT-5195: an earlier line could not be delivered (the child is not
    %% reading its input, or closed it), so the stream it sees is broken.
    Err = beamtalk_subprocess_port:stdin_dropped_error('Subprocess', Reason),
    {reply, {error, Err}, State};
handle_writeLine(Data, From, State) ->
    #{port_closed := PortClosed, child_exited := ChildExited} = State,
    case PortClosed orelse ChildExited of
        true ->
            Err = beamtalk_error:new(port_closed, 'Subprocess', 'writeLine:'),
            {reply, {error, Err}, State};
        false ->
            try iolist_to_binary(Data) of
                Bin -> submit_line(<<Bin/binary, $\n>>, From, State)
            catch
                error:badarg ->
                    Err = beamtalk_error:new(type_error, 'Subprocess', 'writeLine:'),
                    {reply, {error, Err}, State}
            end
    end.

%% BT-5248: the reply is the port's answer (queued or dropped).
%% BT-5259: a dead port is an error reply and the same teardown as an
%% unexpected exit_status, not a gen_server crash.
submit_line(Line, From, #{port := Port, child_id := ChildId} = State) ->
    case beamtalk_subprocess_port:submit_write('Subprocess', Port, ChildId, Line, From, State) of
        {port_dead, Err, S0} ->
            S1 = flush_pending(stdout, S0),
            S2 = flush_pending(stderr, S1),
            S3 = maybe_reply_eof(stdout, S2#{port_closed => true}),
            {reply, {error, Err}, maybe_reply_eof(stderr, S3)};
        Noreply ->
            Noreply
    end.

-doc "Fail the `writeLine:` callers still awaiting the port's answer.".
-spec fail_pending_writes(map()) -> map().
fail_pending_writes(State) ->
    beamtalk_subprocess_port:fail_pending_writes('Subprocess', State).

-doc "Kill subprocess and close the exec port.".
-spec handle_close(map()) -> {reply, nil, map()}.
handle_close(State) ->
    case maps:get(port_closed, State, false) of
        true ->
            {reply, nil, State};
        false ->
            #{port := Port, child_id := ChildId} = State,
            S0 = flush_pending(stdout, fail_pending_writes(State)),
            S1 = flush_pending(stderr, S0),
            beamtalk_exec_port:kill_child(Port, ChildId),
            beamtalk_exec_port:close(Port),
            NewState = S1#{port_closed => true},
            S2 = maybe_reply_eof(stdout, NewState),
            S3 = maybe_reply_eof(stderr, S2),
            {reply, nil, S3}
    end.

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
Returns done when the subprocess sends nil (EOF).
""".
-spec make_readline_stream(pid(), channel()) -> map().
make_readline_stream(Pid, Channel) ->
    CallKey =
        case Channel of
            stdout -> {readLine, []};
            stderr -> {readStderrLine, []}
        end,
    Desc =
        case Channel of
            stdout -> <<"Subprocess.lines">>;
            stderr -> <<"Subprocess.stderrLines">>
        end,
    Gen = make_readline_gen(Pid, CallKey),
    beamtalk_stream:make_stream(Gen, Desc).

-doc "Recursive generator: calls gen_server, returns done on nil.".
-spec make_readline_gen(pid(), term()) -> fun(() -> {binary(), fun()} | done).
make_readline_gen(Pid, CallKey) ->
    fun() ->
        case gen_server:call(Pid, CallKey, infinity) of
            nil -> done;
            Line -> {Line, make_readline_gen(Pid, CallKey)}
        end
    end.

-doc "Kill child and close the exec port during shutdown.".
-spec cleanup_port(map()) -> ok.
cleanup_port(State) ->
    case maps:get(port_closed, State, false) of
        true ->
            ok;
        false ->
            Port = maps:get(port, State),
            ChildId = maps:get(child_id, State),
            (try
                beamtalk_exec_port:kill_child(Port, ChildId)
            catch
                _:_ -> ok
            end),
            (try
                beamtalk_exec_port:close(Port)
            catch
                _:_ -> ok
            end),
            ok
    end.
