%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_ops_permit_tests).
-moduledoc """
A hosted agent saves with a permit and in no other way: what somebody allowed, once, and nothing
else (ADR 0169 Amendment 6, BT-7490).
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-import(beamtalk_edited_project, [in_project/2, request/4]).

-define(AGENT, [read, change]).
-define(PERSON, [read, change, save]).
-define(IDE, [read, change, save, admin]).
-define(KEY, <<"key-1">>).

permit_test_() ->
    {setup, fun beamtalk_edited_project:setup/0, fun beamtalk_edited_project:cleanup/1, fun(Ctx) ->
        [
            {Name, fun() -> in_project(Ctx, fun(C) -> with_turns(C, Test) end) end}
         || {Name, Test} <- [
                {"what was allowed is saved, once", fun saved_once/1},
                {"without a permit nothing is", fun without/1},
                {"an agent can't permit itself anything", fun only_an_ide/1},
                {"a permit ends with its question", fun ends_with_the_question/1},
                {"with the IDE", fun ends_with_the_ide/1},
                {"and after a minute", fun(_) -> ends_with_time() end},
                {"it is of one agent", fun of_one_agent/1},
                {"another change since stops the save", fun changed_since/1},
                {"a second one waits for the first", fun one_at_a_time/1},
                {"so does one that was undone", fun undone_since/1},
                {"a file is saved alone", fun file_alone/1},
                {"code isn't", fun code_not_alone/1},
                {"the plan says what is somebody else's", fun somebody_elses/1},
                {"also when that was only a try", fun somebody_elses_try/1},
                {"or was taken out and put back", fun somebody_elses_again/1},
                {"and what goes", fun removals/1},
                {"a wrong permit is refused", fun wrong_permit/1}
            ]
        ]
    end}.

with_turns(Ctx, Test) ->
    ok = beamtalk_workspace_meta:set_setting(autoflush, false),
    beamtalk_test_boot:ensure_server(beamtalk_workspace_turns),
    try
        open(?KEY, <<"q1">>),
        Test(Ctx)
    after
        beamtalk_test_proc:stop_registered(beamtalk_workspace_turns)
    end.

%%% Helpers

open(Key, Turn) ->
    ok = beamtalk_workspace_turns:open(Key, Turn, self()).

%% A request that the agent makes for this question, as `beamtalk_ws_handler` takes it.
agent(Turn, #{shell := Shell}, Op, Params) ->
    beamtalk_refactor_support:without_save(fun() ->
        beamtalk_refactor_support:in_turn(Turn, fun() ->
            case beamtalk_repl_ops:check_access(Op, ?AGENT) of
                ok -> request(?PERSON, Shell, Op, Params);
                {error, _} = Refusal -> Refusal
            end
        end)
    end).

agent(Ctx, Op, Params) ->
    agent(<<"q1">>, Ctx, Op, Params).

person(#{shell := Shell}, Op, Params) ->
    request(?PERSON, Shell, Op, Params).

method(Class, Selector, Value) ->
    #{class => Class, selector => Selector, source => <<Selector/binary, " => ", Value/binary>>}.

edit(Ctx, Selector, Value) ->
    {value, _} = agent(Ctx, <<"save-method">>, method(<<"HoldMine">>, Selector, Value)),
    ok.

file(Ctx, Path, Text) ->
    {value, _} = agent(Ctx, <<"save-file">>, #{path => Path, text => Text}),
    ok.

plan(#{shell := Shell}, Params) ->
    {value, #{<<"entries">> := Entries} = Plan} = request([read], Shell, <<"plan-save">>, Params),
    {Entries, Plan}.

%% As the IDE does it once somebody allowed what the plan says.
permit(Ctx, Params) ->
    {Entries, _} = plan(Ctx, Params),
    Named = #{atom_to_binary(K) => V || K := V <- Params},
    permit(Ctx, ?KEY, <<"q1">>, Named#{<<"entries">> => ids(Entries)}).

permit(#{shell := Shell}, Key, Turn, Operation) ->
    request(?IDE, Shell, <<"agent-permit">>, #{
        key => Key, turn => Turn, kind => <<"save">>, operation => Operation
    }).

ids(Entries) ->
    [[Epoch, Seq] || #{<<"epoch">> := Epoch, <<"seq">> := Seq} <- Entries].

use(Ctx) ->
    agent(Ctx, <<"use-permit">>, #{kind => <<"save">>}).

on_disk(#{tmp := Tmp}, Name) ->
    case file:read_file(filename:join([Tmp | Name])) of
        {ok, Text} -> Text;
        {error, enoent} -> none
    end.

mine(Ctx) ->
    on_disk(Ctx, ["src", "HoldMine.bt"]).

assert_refused(Answer) ->
    ?assertMatch({error, #beamtalk_error{kind = permission_denied}}, Answer).

%%% Tests

saved_once(Ctx) ->
    edit(Ctx, <<"m1">>, <<"10">>),
    {value, #{<<"kind">> := <<"save">>}} = permit(Ctx, #{}),
    ?assertMatch({value, #{<<"flushed">> := 1, <<"conflicts">> := []}}, use(Ctx)),
    ?assertMatch({match, _}, re:run(mine(Ctx), "m1 => 10")),
    edit(Ctx, <<"m2">>, <<"20">>),
    Before = mine(Ctx),
    assert_refused(use(Ctx)),
    ?assertEqual(Before, mine(Ctx)).

without(Ctx) ->
    edit(Ctx, <<"m1">>, <<"10">>),
    Before = mine(Ctx),
    assert_refused(use(Ctx)),
    assert_refused(agent(Ctx, <<"flush">>, #{})),
    %% Whoever works on no question has none.
    {value, _} = permit(Ctx, #{}),
    assert_refused(person(Ctx, <<"use-permit">>, #{kind => <<"save">>})),
    ?assertEqual(Before, mine(Ctx)).

only_an_ide(Ctx) ->
    edit(Ctx, <<"m1">>, <<"10">>),
    {Entries, _} = plan(Ctx, #{}),
    Params = #{
        key => ?KEY,
        turn => <<"q1">>,
        kind => <<"save">>,
        operation => #{<<"entries">> => ids(Entries)}
    },
    assert_refused(agent(Ctx, <<"agent-permit">>, Params)),
    assert_refused(person(Ctx, <<"agent-permit">>, Params)),
    assert_refused(use(Ctx)).

ends_with_the_question(Ctx) ->
    edit(Ctx, <<"m1">>, <<"10">>),
    {value, _} = permit(Ctx, #{}),
    open(?KEY, <<"q2">>),
    assert_refused(use(Ctx)),
    assert_refused(agent(<<"q2">>, Ctx, <<"use-permit">>, #{kind => <<"save">>})),
    %% Nor is there one for a question that is over.
    ?assertMatch({error, #beamtalk_error{kind = invalid_argument}}, permit(Ctx, #{})),
    ok = beamtalk_workspace_turns:close(?KEY),
    ?assertMatch({error, #beamtalk_error{kind = invalid_argument}}, permit(Ctx, #{})).

ends_with_the_ide(Ctx) ->
    edit(Ctx, <<"m1">>, <<"10">>),
    Ide = spawn(fun() ->
        receive
            stop -> ok
        end
    end),
    ok = beamtalk_workspace_turns:open(?KEY, <<"q1">>, Ide),
    {value, _} = permit(Ctx, #{}),
    ok = beamtalk_test_proc:shutdown(Ide),
    beamtalk_test_wait:until(fun() -> beamtalk_workspace_turns:open_turns() =:= [] end),
    assert_refused(use(Ctx)).

%% Asked of the module, since a test can't wait for a minute.
ends_with_time() ->
    From = {self(), make_ref()},
    open(?KEY, <<"q1">>),
    Before = erlang:monotonic_time(millisecond),
    {reply, ok, Permits} =
        beamtalk_workspace_turns:handle_call({permit, ?KEY, <<"q1">>, save, all}, From, #{}),
    After = erlang:monotonic_time(millisecond),
    #{{<<"q1">>, save} := {all, Until}} = Permits,
    ?assert(Until >= Before + 60_000 andalso Until =< After + 60_000),
    Use = fun(Ends) ->
        {reply, Reply, Left} = beamtalk_workspace_turns:handle_call(
            {use_permit, <<"q1">>, save}, From, #{{<<"q1">>, save} => {all, Ends}}
        ),
        ?assertEqual(#{}, Left),
        Reply
    end,
    ?assertEqual({ok, all}, Use(After + 50_000)),
    ?assertEqual(none, Use(Before)).

of_one_agent(Ctx) ->
    edit(Ctx, <<"m1">>, <<"10">>),
    open(<<"key-2">>, <<"q2">>),
    {value, _} = permit(Ctx, #{}),
    assert_refused(agent(<<"q2">>, Ctx, <<"use-permit">>, #{kind => <<"save">>})),
    ?assertMatch({value, #{<<"flushed">> := 1}}, use(Ctx)).

changed_since(Ctx) ->
    Before = mine(Ctx),
    edit(Ctx, <<"m1">>, <<"10">>),
    [
        begin
            {value, _} = permit(Ctx, #{}),
            Change(),
            assert_refused(use(Ctx)),
            ?assertEqual(Before, mine(Ctx))
        end
     || Change <- [
            %% The same method again, and another one.
            fun() -> edit(Ctx, <<"m1">>, <<"11">>) end,
            fun() ->
                {value, _} = person(
                    Ctx, <<"save-method">>, method(<<"HoldYours">>, <<"m1">>, <<"7">>)
                )
            end
        ]
    ].

undone_since(Ctx) ->
    edit(Ctx, <<"m1">>, <<"10">>),
    edit(Ctx, <<"m2">>, <<"20">>),
    {[_, #{<<"seq">> := Seq}], _} = plan(Ctx, #{}),
    {value, _} = permit(Ctx, #{}),
    {value, _} = person(Ctx, <<"revert-entries">>, #{seqs => [Seq]}),
    Before = mine(Ctx),
    assert_refused(use(Ctx)),
    ?assertEqual(Before, mine(Ctx)).

file_alone(Ctx) ->
    edit(Ctx, <<"m1">>, <<"10">>),
    file(Ctx, <<"docs/a.md">>, <<"A\n">>),
    file(Ctx, <<"docs/b.md">>, <<"B\n">>),
    Before = mine(Ctx),
    {[#{<<"files">> := [<<"docs/a.md">>], <<"kind">> := <<"file">>, <<"class">> := null}], _} =
        plan(Ctx, #{file => <<"docs/a.md">>}),
    {value, _} = permit(Ctx, #{file => <<"docs/a.md">>}),
    %% What else changes isn't part of it.
    edit(Ctx, <<"m1">>, <<"11">>),
    ?assertMatch({value, #{<<"flushed">> := 1}}, use(Ctx)),
    ?assertEqual(<<"A\n">>, on_disk(Ctx, ["docs", "a.md"])),
    ?assertEqual(none, on_disk(Ctx, ["docs", "b.md"])),
    ?assertEqual(Before, mine(Ctx)),
    ok = file:delete(filename:join([maps:get(tmp, Ctx), "docs", "a.md"])).

code_not_alone(#{shell := Shell} = Ctx) ->
    edit(Ctx, <<"m1">>, <<"10">>),
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}},
            request([read], Shell, <<"plan-save">>, #{file => File}),
            File
        )
     || File <- [<<"src/HoldMine.bt">>, <<"docs/none.md">>, <<>>, 7]
    ].

somebody_elses(Ctx) ->
    {value, _} = person(Ctx, <<"save-method">>, method(<<"HoldYours">>, <<"m1">>, <<"7">>)),
    {value, _} = person(Ctx, <<"save-method">>, method(<<"HoldMine">>, <<"m1">>, <<"8">>)),
    %% On top of somebody's change that isn't saved.
    edit(Ctx, <<"m1">>, <<"9">>),
    edit(Ctx, <<"m2">>, <<"20">>),
    edit(Ctx, <<"m2">>, <<"21">>),
    {Entries, _} = plan(Ctx, #{}),
    ?assertEqual(
        [
            {<<"HoldYours">>, <<"m1">>, null, []},
            {<<"HoldMine">>, <<"m1">>, <<"q1">>, [null]},
            {<<"HoldMine">>, <<"m2">>, <<"q1">>, [<<"q1">>]}
        ],
        [
            {Class, Selector, Turn, Under}
         || #{
                <<"class">> := Class,
                <<"selector">> := Selector,
                <<"turn">> := Turn,
                <<"on_top_of">> := Under
            } <- Entries
        ]
    ).

one_at_a_time(Ctx) ->
    edit(Ctx, <<"m1">>, <<"10">>),
    file(Ctx, <<"docs/a.md">>, <<"text\n">>),
    {value, _} = permit(Ctx, #{}),
    ?assertMatch(
        {error, #beamtalk_error{kind = permission_denied}}, permit(Ctx, #{file => <<"docs/a.md">>})
    ),
    %% What was allowed first is what happens.
    ?assertMatch({value, #{<<"flushed">> := 2}}, use(Ctx)),
    file(Ctx, <<"docs/d.md">>, <<"more\n">>),
    ?assertMatch({value, _}, permit(Ctx, #{file => <<"docs/d.md">>})),
    ok = file:delete(filename:join([maps:get(tmp, Ctx), "docs", "a.md"])).

somebody_elses_try(Ctx) ->
    {ok, _, _, _} = person(Ctx, <<"try-method">>, method(<<"HoldMine">>, <<"m1">>, <<"4711">>)),
    edit(Ctx, <<"m1">>, <<"4711 + 1">>),
    ?assertMatch(
        {[#{<<"turn">> := <<"q1">>, <<"on_top_of">> := [null]}], _}, plan(Ctx, #{})
    ).

somebody_elses_again(Ctx) ->
    {value, _} = person(Ctx, <<"save-method">>, method(<<"HoldMine">>, <<"m9">>, <<"4711">>)),
    {ok, _, _, _} = agent(Ctx, <<"eval">>, #{code => <<"HoldMine removeSelector: #m9">>}),
    edit(Ctx, <<"m9">>, <<"4711 + 1">>),
    ?assertMatch(
        {[#{<<"turn">> := <<"q1">>, <<"on_top_of">> := [null]}], _}, plan(Ctx, #{})
    ),
    %% Once it is in the file, that is over.
    {value, _} = permit(Ctx, #{}),
    ?assertMatch({value, #{<<"flushed">> := 1}}, use(Ctx)),
    edit(Ctx, <<"m9">>, <<"5">>),
    ?assertMatch({[#{<<"on_top_of">> := []}], _}, plan(Ctx, #{})).

removals(Ctx) ->
    edit(Ctx, <<"m1">>, <<"10">>),
    {ok, _, _, _} = agent(Ctx, <<"eval">>, #{code => <<"HoldMine removeSelector: #m4">>}),
    {ok, _, _, _} = agent(Ctx, <<"eval">>, #{code => <<"HoldYours removeFromSystem">>}),
    Removes = fun(Entries) ->
        [{maps:get(<<"kind">>, E), maps:get(<<"removes">>, E)} || E <- Entries]
    end,
    {Some, #{<<"skipped">> := [#{<<"reason">> := <<"destructive">>}]}} = plan(Ctx, #{}),
    ?assertEqual([{<<"instance">>, false}, {<<"remove-method">>, true}], Removes(Some)),
    {All, #{<<"skipped">> := []}} = plan(Ctx, #{confirm_destructive => true}),
    ?assertEqual({<<"remove-class">>, true}, lists:last(Removes(All))),
    %% The class goes only if that was allowed.
    {value, _} = permit(Ctx, #{}),
    ?assertMatch({value, #{<<"flushed">> := 2}}, use(Ctx)),
    ?assertNotEqual(none, on_disk(Ctx, ["src", "HoldYours.bt"])),
    {value, _} = permit(Ctx, #{confirm_destructive => true}),
    ?assertMatch({value, #{<<"removedClasses">> := 1}}, use(Ctx)),
    ?assertEqual(none, on_disk(Ctx, ["src", "HoldYours.bt"])).

wrong_permit(Ctx) ->
    [
        ?assertMatch(
            {error, #beamtalk_error{kind = invalid_argument}},
            permit(Ctx, ?KEY, <<"q1">>, Operation),
            Operation
        )
     || Operation <- [
            #{},
            <<"all">>,
            #{<<"entries">> => [1]},
            #{<<"entries">> => [], <<"confirm_destructive">> => <<"true">>},
            #{<<"entries">> => [], <<"file">> => <<"docs/none.md">>}
        ]
    ].
