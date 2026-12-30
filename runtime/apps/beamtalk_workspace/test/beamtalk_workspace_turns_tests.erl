%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_turns_tests).
-moduledoc """
Each edit is recorded with the question to the IDE's agent that it was made for, or with none
(ADR 0169 Decision 4, BT-7372). The requests come over the WebSocket, as an agent's do.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include("beamtalk_ws_state.hrl").

-import(beamtalk_edited_project, [in_project/2, load/2, request/4, eval/3]).

-define(AGENT, [read, change]).
-define(PERSON, [read, change, save]).
-define(KEY, <<"key-1">>).
-define(OTHER_KEY, <<"key-2">>).

turns_test_() ->
    {setup, fun beamtalk_edited_project:setup/0, fun beamtalk_edited_project:cleanup/1, fun(Ctx) ->
        [
            {Name, fun() -> in_project(Ctx, fun(C) -> with_turns(C, Test) end) end}
         || {Name, Test} <- [
                {"every kind of edit has the question", fun every_kind_of_edit/1},
                {"so has one that evaluated code makes elsewhere or later", fun made_elsewhere/1},
                {"others who edit at the same time have none", fun others_have_none/1},
                {"an agent can't open a question itself", fun only_an_ide/1},
                {"two IDEs keep their questions apart", fun two_keys/1},
                {"a call that began before the question has none", fun older_call/1},
                {"nor has one that does not say when it began", fun call_without_a_time/1},
                {"nor one after the answer", fun after_the_answer/1},
                {"nor one after the IDE is gone", fun the_ide_is_gone/1},
                {"nor one of a connection that may save", fun with_save/1},
                {"the question is still there after a restart of the log", fun after_a_restart/1},
                {"one question is undone and nothing else", fun undo_one_question/1},
                {"a class defined by evaluating is told by question", fun defined_by_evaluating/1},
                {"an entry of before has no question", fun an_older_entry/1}
            ]
        ]
    end}.

with_turns(Ctx, Test) ->
    beamtalk_test_boot:ensure_server(beamtalk_workspace_turns),
    try
        Test(Ctx)
    after
        beamtalk_test_proc:stop_registered(beamtalk_workspace_turns)
    end.

%%% Helpers

%% As the IDE does it, over distribution.
open(Key, Turn) ->
    open(Key, Turn, self()).

open(Key, Turn, Owner) ->
    {value, #{<<"turn">> := Turn}} = beamtalk_repl_ops:request(
        <<"agent-turn">>, #{<<"key">> => Key, <<"turn">> => Turn, <<"owner">> => Owner}, self()
    ),
    ok.

close(Key) ->
    {value, #{<<"turn">> := null}} =
        beamtalk_repl_ops:request(<<"agent-turn">>, #{<<"key">> => Key}, self()),
    ok.

%% A request of a connection that authenticated with `Key`, of a call that begins now.
send(Key, Ctx, Op, Params) ->
    send(Key, ?AGENT, Ctx, Op, Params#{call_began_ms => os:system_time(millisecond)}).

send(Key, Grant, #{shell := Shell}, Op, Params) ->
    State = #ws_state{
        authenticated = true,
        session_id = <<"edited-project">>,
        session_pid = Shell,
        peer = {{127, 0, 0, 1}, 54321},
        request_jobs = true,
        grant = Grant,
        turns = Key
    },
    Frame = iolist_to_binary(json:encode(Params#{op => Op, id => Op})),
    {ok, _} = beamtalk_ws_handler:websocket_handle({text, Frame}, State),
    case Op of
        <<"eval">> -> ?awaitMessage({eval_done, _, _, _}, 5000);
        _ -> ?awaitMessage({request_job_done, _, _}, 5000)
    end,
    ok.

edit(Selector, Body) ->
    #{
        class => <<"HoldMine">>,
        selector => Selector,
        source => <<Selector/binary, " => ", Body/binary>>
    }.

code(Code) ->
    #{code => Code}.

%% The question of each entry, oldest first.
turns(#{shell := Shell}) ->
    [Turn || #{<<"turn">> := Turn} <- entries(Shell)].

entries(Shell) ->
    {value, #{<<"entries">> := Entries}} = request([read], Shell, <<"changes">>, #{}),
    Entries.

%% The questions that are worked on.
open_turns(#{shell := Shell}) ->
    {value, #{<<"open_turns">> := Open}} = request([read], Shell, <<"changes">>, #{}),
    Open.

%% The classes that were defined for each question without an entry.
defined(#{shell := Shell}) ->
    {value, #{<<"defined_classes">> := Defined}} = request([read], Shell, <<"changes">>, #{}),
    Defined.

%%% Tests

every_kind_of_edit(#{tmp := Tmp} = Ctx) ->
    open(?KEY, <<"q1">>),
    New = #{
        source => <<"Value subclass: HoldNew\n  v => 1\n">>,
        path => unicode:characters_to_binary(filename:join([Tmp, "src", "HoldNew.bt"]))
    },
    [
        begin
            Before = length(turns(Ctx)),
            send(?KEY, Ctx, Op, Params),
            Turns = turns(Ctx),
            ?assert(length(Turns) > Before, Params),
            ?assertEqual([<<"q1">>], lists:usort(Turns), Params)
        end
     || {Op, Params} <- [
            {<<"save-method">>, edit(<<"m1">>, <<"10">>)},
            {<<"try-method">>, edit(<<"m2">>, <<"20">>)},
            {<<"save-class">>, New},
            {<<"eval">>, code(<<"HoldMine compile: #m3 source: \"m3 => 30\"">>)},
            {<<"eval">>, code(<<"HoldMine removeSelector: #m4">>)},
            {<<"eval">>, code(<<"HoldMine renameSelector: #m5 to: #m9">>)},
            {<<"eval">>, code(<<"HoldYours removeFromSystem">>)}
        ]
    ].

%% Also when the question is answered by then, and another one is open.
made_elsewhere(Ctx) ->
    ok = load(Ctx, ["HoldEditor", "HoldTest", "HoldEvent"]),
    lists:foreach(
        fun({N, Code}) ->
            Turn = integer_to_binary(N),
            open(?KEY, Turn),
            send(?KEY, Ctx, <<"eval">>, code(Code)),
            open(?KEY, <<"next">>),
            beamtalk_test_wait:until(fun() -> length(turns(Ctx)) >= N end),
            ?assertEqual(Turn, lists:last(turns(Ctx)), Code)
        end,
        lists:enumerate([
            <<"[HoldMine compile: #m1 source: \"m1 => 11\"] fork">>,
            <<"Timer after: 200 do: [HoldMine compile: #m2 source: \"m2 => 22\"]">>,
            <<"HoldEditor spawn edit">>,
            <<"HoldTest runAll">>,
            <<
                "a := Announcer new. "
                "a when: HoldEvent do: [:e | HoldMine compile: #m7 source: \"m7 => 77\"]. "
                "a announce: HoldEvent new"
            >>
        ])
    ).

others_have_none(Ctx) ->
    open(?KEY, <<"q1">>),
    send(undefined, Ctx, <<"save-method">>, edit(<<"m1">>, <<"10">>)),
    send(?KEY, Ctx, <<"save-method">>, edit(<<"m2">>, <<"20">>)),
    {ok, _, _, _} = eval(?PERSON, Ctx, <<"HoldMine compile: #m3 source: \"m3 => 30\"">>),
    send(<<"unknown">>, Ctx, <<"save-method">>, edit(<<"m4">>, <<"40">>)),
    ?assertEqual([null, <<"q1">>, null, null], [json_nil(T) || T <- turns(Ctx)]).

only_an_ide(#{shell := Shell} = Ctx) ->
    Params = #{key => ?KEY, turn => <<"q1">>, owner => self()},
    ?assertMatch(
        {error, #beamtalk_error{kind = permission_denied}},
        request(?AGENT, Shell, <<"agent-turn">>, Params)
    ),
    %% Nor does what comes over a socket name a process.
    Text = Params#{owner => <<"<0.1.0>">>},
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_argument}},
        request([admin], Shell, <<"agent-turn">>, Text)
    ),
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_argument}},
        request([admin], Shell, <<"agent-turn">>, maps:remove(owner, Params))
    ),
    %% One that an entry could not hold is refused, and not left out without a word.
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}},
            beamtalk_repl_ops:request(
                <<"agent-turn">>,
                #{<<"key">> => ?KEY, <<"turn">> => Turn, <<"owner">> => self()},
                self()
            )
        )
     || Turn <- [binary:copy(<<"q">>, 257), <<255>>]
    ],
    ?assertEqual([], open_turns(Ctx)).

two_keys(Ctx) ->
    open(?KEY, <<"q1">>),
    open(?OTHER_KEY, <<"q2">>),
    send(?KEY, Ctx, <<"save-method">>, edit(<<"m1">>, <<"10">>)),
    send(?OTHER_KEY, Ctx, <<"save-method">>, edit(<<"m2">>, <<"20">>)),
    ?assertEqual([<<"q1">>, <<"q2">>], lists:sort(open_turns(Ctx))),
    close(?KEY),
    ?assertEqual([<<"q2">>], open_turns(Ctx)),
    send(?OTHER_KEY, Ctx, <<"save-method">>, edit(<<"m3">>, <<"30">>)),
    ?assertEqual([<<"q1">>, <<"q2">>, <<"q2">>], turns(Ctx)).

%% Only the first definition is no entry. One that has gone since is told no more.
defined_by_evaluating(Ctx) ->
    Define = code(<<"Object subclass: HoldEvaluated\n  v => 1">>),
    send(?KEY, Ctx, <<"eval">>, code(<<"Object subclass: HoldBefore\n  v => 1">>)),
    ?assertEqual(#{}, defined(Ctx)),
    open(?KEY, <<"q1">>),
    send(?KEY, Ctx, <<"eval">>, Define),
    ?assertEqual([], turns(Ctx)),
    ?assertEqual(#{<<"q1">> => [<<"HoldEvaluated">>]}, defined(Ctx)),
    open(?KEY, <<"q2">>),
    send(?KEY, Ctx, <<"eval">>, code(<<"Object subclass: HoldEvaluated\n  v => 2">>)),
    ?assertEqual([<<"q2">>], turns(Ctx)),
    ?assertEqual(#{<<"q1">> => [<<"HoldEvaluated">>]}, defined(Ctx)),
    send(?KEY, Ctx, <<"remove-class">>, #{class => <<"HoldEvaluated">>}),
    ?assertEqual(#{}, defined(Ctx)).

older_call(Ctx) ->
    Began = os:system_time(millisecond) - 1,
    open(?KEY, <<"q1">>),
    Params = edit(<<"m1">>, <<"10">>),
    send(?KEY, ?AGENT, Ctx, <<"save-method">>, Params#{call_began_ms => Began}),
    ?assertEqual([null], [json_nil(T) || T <- turns(Ctx)]).

call_without_a_time(Ctx) ->
    open(?KEY, <<"q1">>),
    send(?KEY, ?AGENT, Ctx, <<"save-method">>, edit(<<"m1">>, <<"10">>)),
    ?assertEqual([null], [json_nil(T) || T <- turns(Ctx)]).

after_the_answer(Ctx) ->
    open(?KEY, <<"q1">>),
    close(?KEY),
    send(?KEY, Ctx, <<"save-method">>, edit(<<"m1">>, <<"10">>)),
    ?assertEqual([null], [json_nil(T) || T <- turns(Ctx)]).

the_ide_is_gone(Ctx) ->
    Ide = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    open(?KEY, <<"q1">>, Ide),
    Now = fun() -> beamtalk_workspace_turns:current(?KEY, os:system_time(millisecond)) end,
    ?assertEqual(<<"q1">>, Now()),
    Ide ! stop,
    beamtalk_test_wait:until(fun() -> Now() =:= undefined end),
    send(?KEY, Ctx, <<"save-method">>, edit(<<"m1">>, <<"10">>)),
    ?assertEqual([null], [json_nil(T) || T <- turns(Ctx)]).

%% A hosted agent's connection never may, so such a one is not it.
with_save(Ctx) ->
    ok = beamtalk_workspace_meta:set_setting(autoflush, false),
    open(?KEY, <<"q1">>),
    Params = (edit(<<"m1">>, <<"10">>))#{call_began_ms => os:system_time(millisecond)},
    send(?KEY, ?PERSON, Ctx, <<"save-method">>, Params),
    ?assertEqual([null], [json_nil(T) || T <- turns(Ctx)]).

after_a_restart(#{id := WorkspaceId} = Ctx) ->
    open(?KEY, <<"q1">>),
    send(?KEY, Ctx, <<"save-method">>, edit(<<"m1">>, <<"10">>)),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_changelog),
    {ok, _} = beamtalk_workspace_changelog:start_link(#{workspace_id => WorkspaceId}),
    ?assertEqual([<<"q1">>], turns(Ctx)).

undo_one_question(Ctx) ->
    open(?KEY, <<"q1">>),
    send(?KEY, Ctx, <<"save-method">>, edit(<<"m1">>, <<"10">>)),
    send(?KEY, Ctx, <<"save-method">>, edit(<<"m2">>, <<"20">>)),
    open(?KEY, <<"q2">>),
    send(?KEY, Ctx, <<"save-method">>, edit(<<"m2">>, <<"21">>)),
    send(?KEY, Ctx, <<"save-method">>, edit(<<"m3">>, <<"30">>)),
    Undo = fun(Turn) ->
        {ok, Answer, _, _} = eval(
            ?PERSON,
            Ctx,
            <<
                "Workspace changes revertAll: (Workspace changes select: "
                "[:e | e isActive and: [e turn =:= \"",
                Turn/binary,
                "\"]])"
            >>
        ),
        Answer
    end,
    %% The later question edited `m2` again, so that stays.
    ?assertMatch(#{reverted := 1, left := [#{selector := m2}]}, Undo(<<"q1">>)),
    Values = <<"#(HoldMine new m1, HoldMine new m2, HoldMine new m3)">>,
    ?assertMatch({ok, [1, 21, 30], _, _}, eval(?PERSON, Ctx, Values)),
    %% And what the question before had made of it comes back.
    ?assertMatch(#{reverted := 2, left := []}, Undo(<<"q2">>)),
    ?assertMatch({ok, [1, 20, 1], _, _}, eval(?PERSON, Ctx, Values)).

an_older_entry(Ctx) ->
    send(?KEY, Ctx, <<"save-method">>, edit(<<"m1">>, <<"10">>)),
    [Entry] = beamtalk_workspace_changelog:entries(),
    Json = json:decode(iolist_to_binary(beamtalk_workspace_changelog_codec:entry_to_json(Entry))),
    ?assertNot(maps:is_key(<<"turn">>, Json)).

json_nil(nil) -> null;
json_nil(Turn) -> Turn.
