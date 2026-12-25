%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_report).

%%% **DDD Context:** Object System Context

-moduledoc """
What the node of `beamtalk test` tells the command while the tests run
(BT-7169, BT-7142): which class and test starts and ends, what each test logs,
and the result of the run. The other end is `commands/test/monitor.rs`.

## The records

A record is `Mark`, a JSON object and a newline, written to the node's stdout
in one request, so it never mixes with what a program prints through Erlang's
I/O. `Mark` is random and new for each run: nothing a test prints is taken for a
record, whatever it looks like. A record is ASCII, so the encoding of stdout does
not matter. It may follow text without a newline on the same line.

## Whose log line it is

Each test has a group leader of its own, the *relay*, which forwards to the
group leader it replaces. Every process inherits the group leader of the process
that spawns it, however it is spawned, and a constructor owner takes its
caller's, so a log event names its test by the group leader of the process that
logged it. That holds for a process that outlives its test, and for one whose
parent is gone. A capture or a property's mark
(`beamtalk_property_cleanup`) that a test puts in front has the relay as its own
group leader, so the chain is followed. A relay lives as long as the node: a
process may write through it at any time.

What a class runs outside its tests (`setUpOnce`, `tearDownOnce`) has a relay of
the class. An event of a process that no test started belongs to no test and
goes to stderr like the log of any other program.

Tests that a test runs (`TestRunner run:`) are part of that test and are not
reported on their own.

Without `start/2` (a workspace, `test-docs`, an escript) everything here does
nothing and the group leaders stay as they are.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([start/2, result/1]).
%% Around what runs.
-export([in_class/2, in_native_module/2, start_test/2, enter_test/1, end_test/2]).
%% Called by name: the log's diversion and the relay's loop.
-export([keep/2, relay/0]).

-define(MARK_KEY, {?MODULE, mark}).
%% In a relay's process dictionary: what it is the relay of.
-define(SCOPE_KEY, '$beamtalk_test_scope').
%% A test's capture in a property's mark in a capture ... is not deeper.
-define(MAX_CHAIN, 16).

-type scope() :: {class, atom()} | {test, atom(), atom()}.
-type relay() :: pid() | none.
-export_type([relay/0]).

-doc """
Report this node's run, each record led by `Mark`. With `keep` the log of a test
goes to the command as records; with `live` it goes to stderr as it is written.
""".
-spec start(binary(), keep | live) -> ok.
start(Mark, Log) when is_binary(Mark) ->
    persistent_term:put(?MARK_KEY, Mark),
    case Log of
        keep -> beamtalk_stderr_handler:divert(fun ?MODULE:keep/2);
        live -> ok
    end.

-doc "Report the result of the run, and the text of its profile if it has one.".
-spec result(beamtalk_test_runner:test_result()) -> ok.
result(Result) ->
    Profile =
        case Result of
            #{profile := Report} ->
                beamtalk_primitive:ensure_utf8(beamtalk_tracing:profile_text(Report));
            _ ->
                null
        end,
    _ = emit(#{
        event => result,
        result => beamtalk_test_runner:result_to_json(Result),
        profileText => Profile
    }),
    ok.

-doc "Run `Fun`, which answers the TestResult of `ClassName`, as that class's run.".
-spec in_class(atom(), fun(() -> Result)) -> Result when
    Result :: beamtalk_test_runner:test_result().
in_class(ClassName, Fun) ->
    case new_scope({class, ClassName}) of
        none ->
            Fun();
        Relay ->
            #{total := Total, passed := Passed, failed := Failed, skipped := Skipped} =
                Result = with_group_leader(Relay, Fun),
            _ = emit(#{
                event => class_end,
                class => ClassName,
                total => Total,
                passed => Passed,
                failed => Failed,
                skipped => Skipped
            }),
            Result
    end.

-doc """
Run `Fun`, which answers `eunit:test/2`'s result for the native test module
`Module`. The command takes the counts from the output that comes before the end.
""".
-spec in_native_module(module(), fun(() -> ok | error | {error, term()})) -> boolean().
in_native_module(Module, Fun) ->
    Passed =
        case new_scope({class, Module}) of
            none -> Fun() =:= ok;
            Relay -> with_group_leader(Relay, Fun) =:= ok
        end,
    _ = emit(#{event => native_end, class => Module, ok => Passed}),
    Passed.

-doc """
The relay of a test that is about to start, for `enter_test/1` in the test's
process and `end_test/2` in the runner's.
""".
-spec start_test(atom(), atom()) -> relay().
start_test(ClassName, Selector) ->
    new_scope({test, ClassName, Selector}).

-doc "Make this process, and all it will start, part of the test of `Relay`.".
-spec enter_test(relay()) -> ok.
enter_test(none) ->
    ok;
enter_test(Relay) ->
    true = group_leader(Relay, self()),
    ok.

-doc """
Report the outcome of the test of `Relay`: with the reason of a failure, so that a
run which ends early can still show it.
""".
-spec end_test(relay(), beamtalk_test_case:test_outcome()) -> ok.
end_test(none, _Outcome) ->
    ok;
end_test(Relay, Outcome) ->
    Record = (scope_json(scope(Relay)))#{event => test_end, status => element(1, Outcome)},
    _ = emit(
        case element(1, Outcome) of
            fail -> Record#{message => beamtalk_primitive:ensure_utf8(element(3, Outcome))};
            _ -> Record
        end
    ),
    ok.

-doc """
The diversion of the log (`beamtalk_stderr_handler:divert/1`), called in the
process that logs: send `Text` to the command if `Event` belongs to a test.
Answers whether it did; otherwise the event goes to stderr.
""".
-spec keep(logger:log_event(), unicode:chardata()) -> boolean().
keep(#{meta := Meta}, Text) ->
    case scope(maps:get(gl, Meta, undefined)) of
        none ->
            false;
        Scope ->
            Log = beamtalk_primitive:ensure_utf8(unicode:characters_to_binary(Text)),
            emit((scope_json(Scope))#{event => log, text => Log}) =:= ok
    end.

-doc """
A relay's loop: hand each I/O request to the group leader that was replaced,
which answers the caller itself. That is read at each request, because the end
of an output capture resets it. A waiting relay hibernates, so that it is small
and survives a reload of this module.
""".
-spec relay() -> no_return().
relay() ->
    receive
        {io_request, _, _, _} = Request -> group_leader() ! Request;
        _ -> ok
    end,
    erlang:hibernate(?MODULE, relay, []).

%%====================================================================
%% Internal
%%====================================================================

%% A relay for `Scope`, started and reported; `none` when the run is not
%% reported, or this process already runs in the scope of another test.
-spec new_scope(scope()) -> relay().
new_scope(Scope) ->
    case is_reported() andalso opens(Scope, scope(group_leader())) of
        true ->
            _ = emit((scope_json(Scope))#{event => start}),
            %% The scope is in place before anything can log under the relay.
            Parent = self(),
            Ref = make_ref(),
            Relay = spawn(fun() ->
                put(?SCOPE_KEY, Scope),
                Parent ! Ref,
                relay()
            end),
            receive
                Ref -> Relay
            end;
        false ->
            none
    end.

opens({class, _}, none) -> true;
opens({test, ClassName, _}, {class, ClassName}) -> true;
opens(_, _) -> false.

%% The scope that a group leader stands for, itself or through the ones that
%% it forwards to.
-spec scope(pid() | undefined) -> scope() | none.
scope(GroupLeader) ->
    scope(GroupLeader, ?MAX_CHAIN).

scope(Pid, Left) when is_pid(Pid), node(Pid) =:= node(), Left > 0 ->
    case erlang:process_info(Pid, [{dictionary, ?SCOPE_KEY}, group_leader]) of
        [{_, undefined}, {group_leader, Pid}] -> none;
        [{_, undefined}, {group_leader, Next}] -> scope(Next, Left - 1);
        [{_, Scope}, _] -> Scope;
        undefined -> none
    end;
scope(_, _) ->
    none.

scope_json({class, ClassName}) -> #{class => ClassName};
scope_json({test, ClassName, Selector}) -> #{class => ClassName, test => Selector}.

with_group_leader(Relay, Fun) ->
    Previous = group_leader(),
    true = group_leader(Relay, self()),
    try
        Fun()
    after
        group_leader(Previous, self())
    end.

is_reported() ->
    persistent_term:get(?MARK_KEY, undefined) =/= undefined.

%% Written by the process that has something to report, which waits until it is
%% written: nothing is dropped however much a test logs. `io:request/2` because
%% `io:put_chars/2` raises when stdout is closed.
-spec emit(map()) -> ok | {error, term()}.
emit(Record) ->
    User = whereis(user),
    case persistent_term:get(?MARK_KEY, undefined) of
        Mark when is_binary(Mark), is_pid(User), User =/= self() ->
            io:request(User, {put_chars, unicode, [Mark, json:encode(Record, fun ascii/2), $\n]});
        _ ->
            {error, not_reported}
    end.

ascii(Text, _Encode) when is_binary(Text) -> json:encode_binary_escape_all(Text);
ascii(null, _Encode) ->
    <<"null">>;
ascii(Atom, Encode) when is_atom(Atom), not is_boolean(Atom) ->
    ascii(atom_to_binary(Atom, utf8), Encode);
ascii(Other, Encode) ->
    json:encode_value(Other, Encode).
