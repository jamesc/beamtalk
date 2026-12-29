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
that spawns it, however it is spawned, so a log event names its test by the group
leader of the process that logged it. That holds for a process that outlives its test, and for one whose
parent is gone. A capture or a property's mark
(`beamtalk_property_cleanup`) that a test puts in front has the relay as its own
group leader, so the chain is followed. A relay lives as long as the node: a
process may write through it at any time.

What a class runs outside its tests (`setUpOnce`, `tearDownOnce`) has a relay of
the class. An event of a process that no test started belongs to no test and
goes to stderr like the log of any other program.

## A cast that nobody understands

It is an error in the log, and the actor that got it carries on (ADR 0172 §5). So
that no test passes over one, the relay keeps those of its test
(`beamtalk_unknown_cast:report_to/1`), and `judge/2` fails a test that would have
passed. A test that means it names the selector with `allowUnknownCast:`.
An actor that `setUpOnce` started has the relay of the class, so a cast to it is
only in the log: it can't be told which test sent it.

Tests that a test runs (`TestRunner run:`) are part of that test and are not
reported on their own.

Without `start/2` (a workspace, `test-docs`, an escript) everything here does
nothing and the group leaders stay as they are.
""".

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([start/2, result/1]).
%% Around what runs.
-export([in_class/2, in_native_module/2, start_test/2, enter_test/1, judge/2, end_test/2]).
%% From inside a test.
-export([allow_unknown_cast/1]).
%% Called by name: the log's diversion, the report of a cast, and the relay's loop.
-export([keep/2, unknown_cast/1, relay/0]).

-define(MARK_KEY, {?MODULE, mark}).
%% In a relay's process dictionary: what it is the relay of.
-define(SCOPE_KEY, '$beamtalk_test_scope').
%% ... the casts that nobody understood, newest first, and the selectors allowed.
-define(UNKNOWN_CASTS_KEY, '$beamtalk_test_unknown_casts').
-define(ALLOWED_CASTS_KEY, '$beamtalk_test_allowed_casts').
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
    ok = beamtalk_unknown_cast:report_to(fun ?MODULE:unknown_cast/1),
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
The outcome of the test of `Relay`: a failure if it would have passed although a
cast that nobody understood was logged in it. What an actor logs after the test
has ended is too late.
""".
-spec judge(relay(), beamtalk_test_case:test_outcome()) -> beamtalk_test_case:test_outcome().
judge(Relay, {pass, Selector} = Passed) when is_pid(Relay) ->
    case ask(Relay, unknown_casts) of
        [] -> Passed;
        Casts -> {fail, Selector, unknown_casts_text(Casts)}
    end;
judge(_Relay, Outcome) ->
    Outcome.

-doc "Casts of `Selector` that nobody understands don't fail the calling test.".
-spec allow_unknown_cast(atom()) -> ok.
allow_unknown_cast(Selector) ->
    with_relay(group_leader(), {allow, Selector}).

-doc "Keep a cast that nobody understood, for the test in which it was logged.".
-spec unknown_cast(beamtalk_unknown_cast:report()) -> ok.
unknown_cast(#{class := Class, selector := Selector}) ->
    with_relay(group_leader(), {unknown_cast, Class, Selector}).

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
        {io_request, _, _, _} = Request ->
            group_leader() ! Request;
        {?MODULE, From, Ref, Request} ->
            From ! {Ref, answer(Request)};
        _ ->
            ok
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

%% The scope that a group leader stands for.
-spec scope(pid() | undefined) -> scope() | none.
scope(GroupLeader) ->
    case find_relay(GroupLeader, ?MAX_CHAIN) of
        {_Relay, Scope} -> Scope;
        none -> none
    end.

%% The relay that a group leader is, itself or through the ones that it forwards
%% to, and its scope.
-spec find_relay(pid() | undefined, non_neg_integer()) -> {pid(), scope()} | none.
find_relay(Pid, Left) when is_pid(Pid), node(Pid) =:= node(), Left > 0 ->
    case erlang:process_info(Pid, [{dictionary, ?SCOPE_KEY}, group_leader]) of
        [{_, undefined}, {group_leader, Pid}] -> none;
        [{_, undefined}, {group_leader, Next}] -> find_relay(Next, Left - 1);
        [{_, Scope}, _] -> {Pid, Scope};
        undefined -> none
    end;
find_relay(_, _) ->
    none.

%% Tell the relay of `GroupLeader`, if there is one, and wait until it knows: the
%% test may ask for the casts as soon as the caller goes on.
-spec with_relay(pid(), term()) -> ok.
with_relay(GroupLeader, Request) ->
    case find_relay(GroupLeader, ?MAX_CHAIN) of
        {Relay, _Scope} -> ask(Relay, Request);
        none -> ok
    end.

%% Ask a relay, which lives as long as the node.
ask(Relay, Request) ->
    Ref = make_ref(),
    Relay ! {?MODULE, self(), Ref, Request},
    receive
        {Ref, Answer} -> Answer
    end.

%% In the relay.
answer({unknown_cast, Class, Selector}) ->
    _ = put(?UNKNOWN_CASTS_KEY, [{Class, Selector} | own(?UNKNOWN_CASTS_KEY)]),
    ok;
answer({allow, Selector}) ->
    _ = put(?ALLOWED_CASTS_KEY, [Selector | own(?ALLOWED_CASTS_KEY)]),
    ok;
answer(unknown_casts) ->
    Allowed = own(?ALLOWED_CASTS_KEY),
    lists:usort([
        Cast
     || {_, Selector} = Cast <- own(?UNKNOWN_CASTS_KEY), not lists:member(Selector, Allowed)
    ]).

own(Key) ->
    case get(Key) of
        undefined -> [];
        List -> List
    end.

-spec unknown_casts_text([{atom(), atom()}, ...]) -> binary().
unknown_casts_text([{_, First} | _] = Casts) ->
    Each = lists:join(", ", [
        io_lib:format("~ts does not understand '~ts'", [Class, Selector])
     || {Class, Selector} <- Casts
    ]),
    beamtalk_error:chars_to_binary([
        "a message sent with ! or by a timer had no effect: ",
        Each,
        io_lib:format(
            ". A test that means it says self allowUnknownCast: ~ts",
            [beamtalk_primitive:print_string(First)]
        )
    ]).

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
