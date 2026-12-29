%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_commands_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
What a `:` line means (`command` op, BT-7358), over the fixture that the
terminal's table is tested with too.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

fixture() ->
    beamtalk_test_corpus:load_json_fixture([
        "runtime", "apps", "beamtalk_workspace", "test", "fixtures", "repl_commands.json"
    ]).

commands_match_the_fixture_test() ->
    ?assertEqual(maps:get(<<"commands">>, fixture()), beamtalk_repl_commands:commands()),
    ?assertEqual(
        #{<<"kind">> => <<"commands">>, <<"commands">> => beamtalk_repl_commands:commands()},
        beamtalk_repl_commands:answer(<<":help">>)
    ).

lines_match_the_fixture_test_() ->
    [
        {Line, ?_assertEqual(Answer, beamtalk_repl_commands:answer(Line))}
     || #{<<"line">> := Line, <<"answer">> := Answer} <- maps:get(<<"cases">>, fixture())
    ].

%% The IDE's box still parses `:help` by itself, tested with these cases.
help_of_the_box_test_() ->
    #{<<"cases">> := Cases} = beamtalk_test_corpus:load_json_fixture([
        "crates", "beamtalk-cli", "tests", "fixtures", "help_command_cases.json"
    ]),
    [
        {Args,
            ?_assertMatch(
                #{<<"requests">> := [Request]} when
                    map_get(<<"op">>, Request) =:= <<"erlang-help">> orelse
                        map_get(<<"code">>, Request) =:= map_get(<<"expression">>, Case),
                beamtalk_repl_commands:answer(<<":help ", Args/binary>>)
            )}
     || #{<<"args">> := Args} = Case <- Cases
    ].

%% Every form of every command is answered, and only as its row says.
every_form_is_answered_test() ->
    [
        ?assertMatch(#{<<"kind">> := Kind, <<"command">> := Name}, answer(Kind, Form))
     || #{<<"name">> := Name, <<"aliases">> := Aliases, <<"kind">> := Kind} <-
            beamtalk_repl_commands:commands(),
        Form <- [Name | Aliases]
    ].

%% A bare `:help` lists the commands, so it is asked with a topic.
answer(<<"run">>, Form) when Form =:= <<":help">>; Form =:= <<":h">>; Form =:= <<":?">> ->
    beamtalk_repl_commands:answer(<<Form/binary, " Counter">>);
answer(_Kind, Form) ->
    beamtalk_repl_commands:answer(Form).

%% The requests are ops, and no command asks for one that needs `save` or `admin`.
requests_are_known_ops_test() ->
    [
        ?assert(lists:member(beamtalk_repl_op_table:access(Op), [{ok, read}, {ok, change}]))
     || #{<<"answer">> := #{<<"requests">> := Requests}} <- maps:get(<<"cases">>, fixture()),
        #{<<"op">> := Op} <- Requests
    ].

op_test() ->
    Op = fun(Params) ->
        beamtalk_repl_commands:handle_term(
            <<"command">>,
            Params,
            beamtalk_test_repl:make_msg(<<"command">>, <<"c-1">>, undefined),
            self()
        )
    end,
    ?assertMatch({value, #{<<"kind">> := <<"client">>}}, Op(#{<<"line">> => <<" :q ">>})),
    ?assertMatch(
        {error, #beamtalk_error{kind = invalid_argument}}, Op(#{<<"line">> => <<"1 + 1">>})
    ),
    ?assertMatch({error, #beamtalk_error{kind = invalid_argument}}, Op(#{<<"line">> => 3})),
    ?assertMatch({error, #beamtalk_error{kind = invalid_argument}}, Op(#{})).
