%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_subprocess_port).

%%% **DDD Context:** Actor System Context

-moduledoc """
Shared low-level port utilities for subprocess gen_servers.

Provides line-splitting, argument validation, and `writeLine:` bookkeeping shared
by `beamtalk_subprocess` (pull) and `beamtalk_reactive_subprocess` (push).
Keeping shared logic here avoids coupling the two state machines to each
other while keeping both DRY.

== Exports ==

* `split_lines/1` — split binary on newlines, return {Lines, Remainder}
* `flush_and_collect/2` — prepend pending fragment, split on newlines
* `bt_array_to_list/4` — coerce Beamtalk Array to Erlang list
* `validate_config/3` — validate a `spawnWith:` config (both classes)
* `normalize_args/4`, `normalize_env/5` — validate text args/env and unwrap to bytes
  (the raising form both classes use; `Hint` is the error hint, or `undefined`)
* `open_exec/1` — the port to `beamtalk-exec`, or an error that says it is missing
* `start_crashed/4` — the error of a server that did not start, naming why
* `enter_call/1` — the `handle_call` prelude (clear the author, restore the context)
* `unknown_call_meta/1` — the log metadata of a call the server does not know
* `handle_write_line/4` — the `writeLine:` call: unwrap, sticky drop, closed check, submit
* `handle_stdin_event/3` — answer parked callers from an exec-port event
* `kill_and_close/2`, `cleanup_port/1` — tear the child and port down, best effort
* `after_end/2` — what a send to an ended server answers
* `submit_write/6` — write a line to stdin and park the `writeLine:` caller
* `write_queued/2`, `write_written/1`, `write_failed/3`, `write_dropped/3`,
  `fail_pending_writes/2` — answer parked callers from the port's events
""".

-include_lib("beamtalk_runtime/include/beamtalk_sentinel_tags.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

%% How long a start waits for the exec binary's answer.
-define(START_TIMEOUT_MS, 5000).

-type start() :: #{executable := binary(), dir => binary(), _ => _}.

-type config() :: #{
    executable := binary(),
    args := [binary()],
    env => #{binary() => binary() | nil},
    clean_env => #{binary() => binary()},
    dir => binary()
}.
-export_type([config/0]).

-export([
    flush_and_collect/2,
    bt_array_to_list/4,
    validate_config/3,
    normalize_args/4,
    normalize_env/5,
    start_crashed/4,
    open_exec/1,
    confirm_start/4,
    confirm_start/5,
    confirm_start_unless_down/5,
    enter_call/1,
    unknown_call_meta/1,
    handle_write_line/4,
    handle_stdin_event/3,
    kill_and_close/2,
    cleanup_port/1,
    after_end/2,
    submit_write/6,
    write_queued/2,
    write_written/1,
    write_failed/3,
    write_dropped/3,
    stdin_dropped_error/2,
    fail_pending_writes/2
]).

%% Exported for white-box tests only (no production caller).
-ifdef(TEST).
-export([
    split_lines/1,
    await_write/2
]).
-endif.

%%% ============================================================================
%%% Line splitting
%%% ============================================================================

-doc """
Split binary data on newlines.

Returns {CompleteLines, PartialRemainder} where CompleteLines is the list
of lines without trailing newlines, and PartialRemainder is the data after
the last newline (may be <<>> if data ends with a newline).
""".
-spec split_lines(binary()) -> {[binary()], binary()}.
split_lines(Data) ->
    case binary:split(Data, <<"\n">>, [global]) of
        [Remainder] ->
            %% No newlines — entire data is a partial line
            {[], Remainder};
        Parts ->
            %% Last element is the remainder after the last newline (may be <<>>)
            {Lines, [Remainder]} = lists:split(length(Parts) - 1, Parts),
            {[strip_cr(L) || L <- Lines], Remainder}
    end.

-doc "Strip trailing \\r from a line (normalises Windows \\r\\n → \\n).".
-spec strip_cr(binary()) -> binary().
strip_cr(<<>>) ->
    <<>>;
strip_cr(Bin) ->
    case binary:last(Bin) of
        $\r -> binary:part(Bin, 0, byte_size(Bin) - 1);
        _ -> Bin
    end.

-doc """
Prepend Pending to Data then split on newlines.

Combines the buffered partial fragment with newly arrived data before
splitting. Returns {CompleteLines, NewPending}.
""".
-spec flush_and_collect(binary(), binary()) -> {[binary()], binary()}.
flush_and_collect(Pending, Data) ->
    Combined = <<Pending/binary, Data/binary>>,
    split_lines(Combined).

%%% ============================================================================
%%% Input validators
%%% ============================================================================

-doc """
Coerce a Beamtalk Array (tagged map or plain list) to an Erlang list.

Array literals in Beamtalk method call arguments compile to plain Erlang
lists; Array values returned from collection operations are tagged maps.
Raises `type_error` via `beamtalk_error` on invalid input.
""".
-spec bt_array_to_list(atom(), term(), atom(), term()) -> list().
bt_array_to_list(
    _Class, #{?BT_CLASS_TAG_KEY := 'Array', 'data' := Data} = Arr, _Selector, _Hint
) when
    is_map(Data)
->
    beamtalk_tagged_map:array_to_list(Arr);
bt_array_to_list(Class, #{?BT_CLASS_TAG_KEY := 'Array'}, Selector, Hint) ->
    beamtalk_error:raise_type_error(Class, Selector, Hint);
bt_array_to_list(_Class, List, _Selector, _Hint) when is_list(List) ->
    List;
bt_array_to_list(Class, _Other, Selector, Hint) ->
    beamtalk_error:raise_type_error(Class, Selector, Hint).

-doc "Validate text args and unwrap each to its bytes for the exec port.".
-spec normalize_args(atom(), list(), atom(), term()) -> [binary()].
normalize_args(Class, Args, Selector, Hint) when is_list(Args) ->
    [beamtalk_text:unwrap_or_raise(A, Class, Selector, Hint) || A <- Args].

-doc """
Validate a text env map and unwrap keys/values to bytes.

`Key` is the option the map was given as. In `env`, a `nil` value stays `nil`:
it removes that variable from the child's inherited environment. A `cleanEnv`
inherits nothing, so there `nil` is a `type_error` like any other non-String.
""".
-spec normalize_env(atom(), env | cleanEnv, map(), atom(), term()) ->
    #{binary() => binary() | nil}.
normalize_env(Class, Key, Env, Selector, Hint) when is_map(Env) ->
    maps:from_list([
        {
            beamtalk_text:unwrap_or_raise(K, Class, Selector, Hint),
            env_value(
                Class, Key, V, Selector, Hint
            )
        }
     || {K, V} <- maps:to_list(Env)
    ]).

-spec env_value(atom(), env | cleanEnv, term(), atom(), term()) -> binary() | nil.
env_value(_Class, env, nil, _Selector, _Hint) ->
    nil;
env_value(Class, _Key, Value, Selector, Hint) ->
    beamtalk_text:unwrap_or_raise(Value, Class, Selector, Hint).

%%% ============================================================================
%%% Config validation
%%% ============================================================================

-doc """
Validate and normalize a `spawnWith:` config map, for both subprocess classes.

Coerces Beamtalk Arrays to Erlang lists, strips $beamtalk_class from env,
unwraps text to bytes and answers only `executable`, `args`, `env` or
`clean_env` (the exec port's name for `cleanEnv`), and `dir`. `ClassKeys` are
the keys the class reads besides those every subprocess takes. A key that is in
neither raises an `argument_error` naming it (BT-6933). A missing or ill-typed
key, or both `env` and `cleanEnv`, raises a `type_error` whose hint names it.
""".
-spec validate_config(atom(), [atom()], term()) -> config() | no_return().
validate_config(Class, ClassKeys, Config) when is_map(Config) ->
    %% First, so that a misspelt `executable` is reported as such and not as a
    %% missing one.
    Known = [executable, args, env, cleanEnv, dir] ++ ClassKeys,
    nil = beamtalk_option_keys:check(Class, 'spawnWith:', Known, Config),
    Executable =
        case maps:get(executable, Config, undefined) of
            undefined -> config_error(Class, <<"Missing required config key: executable">>);
            Exe -> config_text(Class, Exe, executable, <<"must be a String">>)
        end,
    RawArgs = bt_array_to_list(
        Class,
        maps:get(args, Config, []),
        'spawnWith:',
        config_hint(args, <<"must be a List or Array">>)
    ),
    Args = normalize_args(
        Class, RawArgs, 'spawnWith:', config_hint(args, <<"must be a List of Strings">>)
    ),
    Base = #{executable => Executable, args => Args},
    WithEnv =
        case Config of
            #{env := _, cleanEnv := _} ->
                config_error(Class, <<"Give config key env or cleanEnv, not both">>);
            #{cleanEnv := CleanEnv} ->
                Base#{clean_env => config_env(Class, CleanEnv, cleanEnv)};
            #{env := Env} ->
                Base#{env => config_env(Class, Env, env)};
            _ ->
                Base
        end,
    case maps:get(dir, Config, undefined) of
        undefined -> WithEnv;
        Dir -> WithEnv#{dir => config_text(Class, Dir, dir, <<"must be a String">>)}
    end;
validate_config(Class, _ClassKeys, _Other) ->
    config_error(Class, config_hint(config, <<"must be a Dictionary">>)).

config_env(Class, Env, Key) when is_map(Env) ->
    normalize_env(
        Class,
        Key,
        maps:without([?BT_CLASS_TAG_KEY], Env),
        'spawnWith:',
        config_hint(Key, <<"must be a Dictionary of Strings">>)
    );
config_env(Class, _Other, Key) ->
    config_error(Class, config_hint(Key, <<"must be a Dictionary">>)).

%% BT-4173: paths arrive tagged from Beamtalk — unwrap to bytes.
config_text(Class, Value, Key, Expectation) ->
    beamtalk_text:unwrap_or_raise(Value, Class, 'spawnWith:', config_hint(Key, Expectation)).

-spec config_hint(atom(), binary()) -> binary().
config_hint(Key, Expectation) ->
    <<"Config key ", (atom_to_binary(Key, utf8))/binary, " ", Expectation/binary>>.

-spec config_error(atom(), binary()) -> no_return().
config_error(Class, Hint) ->
    beamtalk_error:raise_type_error(Class, 'spawnWith:', Hint).

%%% ============================================================================
%%% Failed starts
%%% ============================================================================

-doc """
The `runtime_error` of a server that stopped while starting with a `Reason`
that is no Beamtalk error, such as a `beamtalk-exec` that is not installed
(BT-6933). The message is `Prefix` and the reason without its stack trace, which
is also what `Exception>>reason` answers (BT-6835); the details keep both.
`Reason` must be redacted already.
""".
-spec start_crashed(atom(), atom(), string(), term()) -> #beamtalk_error{}.
start_crashed(Class, Selector, Prefix, Reason) ->
    Why = beamtalk_exception_handler:start_cause(Reason),
    Err0 = beamtalk_error:new(runtime_error, Class, Selector),
    Err1 = beamtalk_error:with_message(
        Err0, beamtalk_error:format_text("~ts: ~tp", [Prefix, Why])
    ),
    Err2 = beamtalk_error:with_details(Err1, #{reason => Reason}),
    beamtalk_error:with_start_cause(Err2, Reason).

%%% ============================================================================
%%% Shared gen_server steps
%%% ============================================================================

-doc """
Open the port to `beamtalk-exec`. A machine without it, where an escript may run
(BT-6927), is a `runtime_error` that says what is missing. So is a release that
was moved to another platform (BT-7278).
""".
-spec open_exec(atom()) -> {ok, port()} | {error, #beamtalk_error{}}.
open_exec(Class) ->
    try
        {ok, beamtalk_exec_port:open()}
    catch
        error:{exec_not_found, _} ->
            {Message, Hint} = helper_missing(beamtalk_exec_port:other_platform()),
            {error, Err} = start_refused(Class, Message),
            {error, beamtalk_error:with_hint(Err, Hint)}
    end.

-spec helper_missing(none | binary()) -> {binary(), binary()}.
helper_missing(none) ->
    {
        <<"starting a program needs Beamtalk on this machine: its helper 'beamtalk-exec' was not found">>,
        <<"An escript does not contain it: use `OS run:`, or install Beamtalk and put its bin directory on PATH.">>
    };
helper_missing(OtherPlatform) ->
    {
        <<"cannot start a program: ", OtherPlatform/binary>>,
        <<"Build the release on the platform it runs on, or install Beamtalk here and put its bin directory on PATH.">>
    }.

-doc """
After `beamtalk_exec_port:start_child/5`, wait for the binary to say whether
the program started (BT-6882, BT-6730).

`Start` holds the `executable` and, when one was given, the `dir`, which the
error names; it holds no argument and no environment. A program that did not
start is a `runtime_error` whose details are `program` and `reason`
(`not_found`, `not_executable`, `bad_directory` or `failed`). So are a binary
that exits without answering (BT-6883), one too old to know `start`, and one
that does not answer in time. No event of the child is consumed. Call it from
the process that owns `Port`. The error's selector is `spawnWith:`; a
constructor with another name renames it.
""".
-spec confirm_start(atom(), port(), non_neg_integer(), start()) ->
    ok | {error, #beamtalk_error{}}.
confirm_start(Class, Port, ChildId, Start) ->
    confirm_start(Class, Port, ChildId, Start, ?START_TIMEOUT_MS).

-doc "`confirm_start/4` with the time to wait for the answer.".
-spec confirm_start(atom(), port(), non_neg_integer(), start(), timeout()) ->
    ok | {error, #beamtalk_error{}}.
confirm_start(Class, Port, ChildId, Start, Timeout) ->
    %% `none` matches no `'DOWN'`, so this never answers `opener_down`.
    case await_start(Class, Port, ChildId, Start, none, Timeout) of
        {error, #beamtalk_error{}} = Refused -> Refused;
        ok -> ok
    end.

-doc """
`confirm_start/4` that gives up with `{error, opener_down}` when the monitor
`MRef`, on whoever waits for this start, fires first (BT-6788). `MRef = none`
watches nobody.
""".
-spec confirm_start_unless_down(
    atom(), port(), non_neg_integer(), start(), reference() | none
) ->
    ok | {error, #beamtalk_error{} | opener_down}.
confirm_start_unless_down(Class, Port, ChildId, Start, MRef) ->
    await_start(Class, Port, ChildId, Start, MRef, ?START_TIMEOUT_MS).

await_start(Class, Port, ChildId, Start, MRef, Timeout) ->
    receive
        {'DOWN', MRef, process, _, _} ->
            {error, opener_down};
        {Port, {data, Packet}} ->
            case erlang:binary_to_term(Packet, [safe]) of
                {started, ChildId} ->
                    ok;
                {start_failed, ChildId, Why, Reason} ->
                    start_failed(Class, Start, Why, Reason);
                {error, ChildId, start, _Reason} ->
                    start_refused(
                        Class, <<"beamtalk-exec is out of date: it cannot start a program">>
                    );
                _Other ->
                    start_refused(Class, <<"beamtalk-exec gave an unexpected answer">>)
            end;
        {Port, {exit_status, _Status}} ->
            start_refused(Class, <<"beamtalk-exec exited before starting the process">>)
    after Timeout ->
        start_refused(Class, <<"beamtalk-exec did not answer">>)
    end.

start_failed(Class, #{executable := Program} = Start, Why, Reason) ->
    What =
        case Why of
            not_found ->
                Reason;
            not_executable ->
                <<"not executable">>;
            bad_directory ->
                Dir = maps:get(dir, Start, <<>>),
                <<"cannot use the directory '", Dir/binary, "': ", Reason/binary>>;
            failed ->
                Reason
        end,
    {error, Err} = start_refused(
        Class, <<"cannot start '", Program/binary, "': ", What/binary>>
    ),
    {error, beamtalk_error:with_details(Err, #{program => Program, reason => Why})}.

start_refused(Class, Message) ->
    Err0 = beamtalk_error:new(runtime_error, Class, 'spawnWith:'),
    {error, beamtalk_error:with_message(Err0, Message)}.

-doc """
The `handle_call` prelude both subprocess servers share: every call starts
without the session author an earlier call carried in, so a bare 2-tuple call
never runs under it (BT-5857, BT-5860); a 3-tuple call then restores the
context it carries (ADR 0069 Phase 2b). Answers the bare `{Selector, Args}`.
""".
-spec enter_call(term()) -> term().
enter_call(Msg) ->
    ok = beamtalk_actor:clear_propagated_author(),
    strip_ctx(Msg).

strip_ctx({Selector, Args, PropCtx}) when is_map(PropCtx) ->
    beamtalk_actor:restore_propagated_ctx(PropCtx),
    {Selector, Args};
strip_ctx(Msg) ->
    Msg.

-doc """
The log metadata of a call neither server knows: its selector and arity, never
its arguments (`perform:withArguments:` can carry a `writeLine:` line).
""".
-spec unknown_call_meta(term()) -> map().
unknown_call_meta({Selector, Args}) when is_atom(Selector), length(Args) >= 0 ->
    #{selector => Selector, arity => length(Args), domain => [beamtalk, stdlib]};
unknown_call_meta(_Msg) ->
    #{message_kind => unknown_call, domain => [beamtalk, stdlib]}.

-doc """
Write `Data` plus a newline to the child's stdin for the caller `From`.

A String arrives tagged and is unwrapped to bytes (a tuple is not iodata). An
earlier dropped line makes every later one raise (BT-5195); a closed port or
exited child raises `port_closed`; non-iodata raises `type_error`. Otherwise the
line is submitted (see `submit_write/6`), whose `{port_dead, Err, State}` result
the owner finishes by tearing its readers down.
""".
-spec handle_write_line(atom(), term(), term(), map()) ->
    {reply, {error, #beamtalk_error{}}, map()}
    | {noreply, map()}
    | {port_dead, #beamtalk_error{}, map()}.
handle_write_line(Class, {beamtalk_string, Bin}, From, State) when is_binary(Bin) ->
    handle_write_line(Class, Bin, From, State);
handle_write_line(Class, _Data, _From, #{stdin_dropped := Reason} = State) ->
    {reply, {error, stdin_dropped_error(Class, Reason)}, State};
handle_write_line(Class, Data, From, #{port := Port, child_id := ChildId} = State) ->
    case maps:get(port_closed, State, false) orelse maps:get(child_exited, State, false) of
        true ->
            {reply, {error, beamtalk_error:new(port_closed, Class, 'writeLine:')}, State};
        false ->
            try iolist_to_binary(Data) of
                Bin -> submit_write(Class, Port, ChildId, <<Bin/binary, $\n>>, From, State)
            catch
                error:badarg ->
                    {reply, {error, beamtalk_error:new(type_error, Class, 'writeLine:')}, State}
            end
    end.

-doc """
Answer the parked `writeLine:` callers from an exec-port event: `stdin_queued`,
`stdin_written`, `stdin_failed`, and a dropped `write_stdin` (BT-5248,
BT-5269). Any other `error` the port reports for a refused command is logged;
every other event leaves the state alone.
""".
-spec handle_stdin_event(atom(), term(), map()) -> map().
handle_stdin_event(Class, {stdin_queued, _ChildId}, State) ->
    write_queued(Class, State);
handle_stdin_event(_Class, {stdin_written, _ChildId}, State) ->
    write_written(State);
handle_stdin_event(Class, {stdin_failed, _ChildId, Reason}, State) ->
    ?LOG_WARNING("~ts stdin write failed", [Class], #{
        reason => Reason, domain => [beamtalk, stdlib]
    }),
    write_failed(Class, Reason, State);
handle_stdin_event(Class, {error, _ChildId, write_stdin, Reason}, State) ->
    ?LOG_WARNING("~ts stdin write dropped", [Class], #{
        reason => Reason, domain => [beamtalk, stdlib]
    }),
    write_dropped(Class, Reason, State);
handle_stdin_event(Class, {error, _ChildId, Command, Reason}, State) ->
    ?LOG_WARNING("~ts command refused by exec port", [Class], #{
        command => Command, reason => Reason, domain => [beamtalk, stdlib]
    }),
    State;
handle_stdin_event(_Class, _Other, State) ->
    State.

-doc "Kill the child, then close the exec port; each is best effort.".
-spec kill_and_close(port(), non_neg_integer()) -> ok.
kill_and_close(Port, ChildId) ->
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
    ok.

-doc "Kill the child and close the port at shutdown, unless already closed.".
-spec cleanup_port(map()) -> ok.
cleanup_port(State) ->
    case maps:get(port_closed, State, false) of
        true -> ok;
        false -> kill_and_close(maps:get(port, State), maps:get(child_id, State))
    end.

-doc """
What `Selector` answers once the server of `Class` has ended (BT-7379), as far
as both classes agree. `close` is done, and a line can't be written. The exit
code went with the server: `nil` would say that the program still runs, so it is
an error that says when to ask.
""".
-spec after_end(atom(), atom()) -> beamtalk_actor_send:after_end().
after_end(_Class, close) ->
    {ok, nil};
after_end(Class, 'writeLine:') ->
    {error, beamtalk_error:new(port_closed, Class, 'writeLine:')};
after_end(Class, exitCode) ->
    {error,
        beamtalk_error:with_hint(
            beamtalk_error:actor_dead(Class, exitCode),
            <<"`close` ends the actor, and its exit code is gone then: ask for `exitCode` before `close`">>
        )};
after_end(_Class, _Selector) ->
    none.

%%% ============================================================================
%%% Parked writeLine: callers
%%% ============================================================================

-doc """
Send `Line` to the child's stdin and park `From` until the port answers
(BT-5259).

`port_command` raises `badarg` when the exec port has already died. That must
not crash the owning gen_server: the caller gets a structured `port_closed`
error (with the raise reason in its details) and parked writers are failed.
The result is `{port_dead, Err, State}`: the owner then tears down its readers
and marks the port closed, exactly as for an unexpected `exit_status`.
""".
-spec submit_write(atom(), port(), non_neg_integer(), binary(), term(), map()) ->
    {noreply, map()} | {port_dead, #beamtalk_error{}, map()}.
submit_write(Class, Port, ChildId, Line, From, State) ->
    try beamtalk_exec_port:write_stdin(Port, ChildId, Line) of
        true -> {noreply, await_write(From, State)}
    catch
        error:Reason ->
            Err = beamtalk_error:with_details(
                beamtalk_error:new(port_closed, Class, 'writeLine:'),
                #{reason => Reason}
            ),
            %% The caller finishes the teardown (readers, EOF, port_closed),
            %% as its exit_status handler does.
            {port_dead, Err, fail_pending_writes(Class, State)}
    end.

-doc """
Park `From`, a `writeLine:` caller, until the exec port says whether its line
reached the child's stdin pipe (BT-5248, BT-5269).

A write is answered in two steps, each in order. The command thread answers
every `write_stdin` once: `stdin_queued` when it was accepted (the caller
moves to `stdin_unwritten`), `error` when it was dropped (the caller raises).
The writer thread then answers each queued write once: `stdin_written` when
the line is in the pipe (the caller gets `nil`), or `stdin_failed` when the
child exited or closed its stdin first (that caller and every one queued
behind it raise). So no caller is told `nil` for a line that was then lost
before reaching the pipe.
""".
-spec await_write(term(), map()) -> map().
await_write(From, State) ->
    State#{stdin_waiters => queue:in(From, stdin_waiters(State))}.

-doc """
The oldest parked write was queued by the exec port: its caller waits on for
the writer thread's report. If the writer thread has already failed, the line
will never be written, so the caller raises now.
""".
-spec write_queued(atom(), map()) -> map().
write_queued(Class, State) ->
    case queue:out(stdin_waiters(State)) of
        {{value, From}, Rest} ->
            S1 = State#{stdin_waiters => Rest},
            case S1 of
                #{stdin_dropped := Reason} ->
                    %% Not sent by beamtalk-exec (no write is queued after a
                    %% refusal or `stdin_failed`); guards a protocol violation.
                    gen_server:reply(From, {error, line_not_written_error(Class, Reason)}),
                    S1;
                _ ->
                    S1#{stdin_unwritten => queue:in(From, stdin_unwritten(S1))}
            end;
        {empty, _} ->
            State
    end.

-doc "The oldest queued write is in the child's stdin pipe: its caller gets `nil`.".
-spec write_written(map()) -> map().
write_written(State) ->
    case queue:out(stdin_unwritten(State)) of
        {{value, From}, Rest} ->
            gen_server:reply(From, nil),
            State#{stdin_unwritten => Rest};
        {empty, _} ->
            State
    end.

-doc """
The writer thread could not write the oldest queued line (the child exited or
closed its stdin, BT-5269): it and every line queued behind it are lost, so
each of their callers gets the `runtime_error` a dropped line gets. Every
later `writeLine:` raises too.
""".
-spec write_failed(atom(), binary(), map()) -> map().
write_failed(Class, Reason, State) ->
    Err = line_not_written_error(Class, Reason),
    lists:foreach(
        fun(From) -> gen_server:reply(From, {error, Err}) end,
        queue:to_list(stdin_unwritten(State))
    ),
    mark_stdin_dropped(Reason, State#{stdin_unwritten => queue:new()}).

-doc """
The `runtime_error` a `writeLine:` raises once the exec port has dropped a
write: kind and hint (`Reason` from the port) shared by the dropped call and
every later one.
""".
-spec stdin_dropped_error(atom(), binary()) -> #beamtalk_error{}.
stdin_dropped_error(Class, Reason) ->
    beamtalk_error:new(
        runtime_error, Class, 'writeLine:', <<"stdin write failed: ", Reason/binary>>
    ).

-doc """
The oldest parked write was dropped: its caller gets a `runtime_error` saying
the line was not written. Every later `writeLine:` raises too.
""".
-spec write_dropped(atom(), binary(), map()) -> map().
write_dropped(Class, Reason, State) ->
    S1 =
        case queue:out(stdin_waiters(State)) of
            {{value, From}, Rest} ->
                gen_server:reply(From, {error, line_not_written_error(Class, Reason)}),
                State#{stdin_waiters => Rest};
            {empty, _} ->
                State
        end,
    mark_stdin_dropped(Reason, S1).

%% The error a writeLine: whose own line was lost raises.
line_not_written_error(Class, Reason) ->
    beamtalk_error:with_message(
        stdin_dropped_error(Class, Reason),
        <<"writeLine: failed: the line was not written">>
    ).

%% Sticky: the first loss's reason is kept for every later writeLine:.
mark_stdin_dropped(Reason, State) ->
    case maps:is_key(stdin_dropped, State) of
        true -> State;
        false -> State#{stdin_dropped => Reason}
    end.

-doc """
The port is gone (child exited, or closed) before it answered the parked
writes: their callers get `port_closed`, since nothing confirms those lines
reached the child.
""".
-spec fail_pending_writes(atom(), map()) -> map().
fail_pending_writes(Class, State) ->
    lists:foreach(
        fun(From) ->
            gen_server:reply(From, {error, beamtalk_error:new(port_closed, Class, 'writeLine:')})
        end,
        queue:to_list(stdin_waiters(State)) ++ queue:to_list(stdin_unwritten(State))
    ),
    State#{stdin_waiters => queue:new(), stdin_unwritten => queue:new()}.

-spec stdin_waiters(map()) -> queue:queue(term()).
stdin_waiters(State) ->
    maps:get(stdin_waiters, State, queue:new()).

-spec stdin_unwritten(map()) -> queue:queue(term()).
stdin_unwritten(State) ->
    maps:get(stdin_unwritten, State, queue:new()).
