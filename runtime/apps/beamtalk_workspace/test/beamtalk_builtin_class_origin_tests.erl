%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_builtin_class_origin_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
The class lists tell the classes that come with Beamtalk from those of the project
(BT-6975).
""".

-include_lib("eunit/include/eunit.hrl").

origin_test_() ->
    {setup, fun setup/0, fun teardown/1, [
        {"browse-classes: only the session's class is the project's", fun browse_classes/0},
        {"list-classes: the filters agree", fun list_classes/0}
    ]}.

%% The whole stdlib, and one class defined in a session, without a file.
setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Object'),
    ok = beamtalk_test_wait:class('Future'),
    {ok, _, _, _, _} = beamtalk_repl_eval:do_eval(
        "Value subclass: Bt6975Mine\n  one => 1", beamtalk_repl_state:new()
    ),
    ok.

teardown(ok) ->
    _ = application:stop(beamtalk_compiler),
    ok.

browse_classes() ->
    #{<<"value">> := Rows} = json:decode(
        beamtalk_repl_ops_browse:handle(<<"browse-classes">>, #{}, message(), self())
    ),
    ?assertEqual([{<<"Bt6975Mine">>, <<"project">>}], [
        {Name, Origin}
     || #{<<"name">> := Name, <<"source_origin">> := Origin} <- Rows, Origin =/= <<"stdlib">>
    ]),
    [Future] = [Row || #{<<"name">> := <<"Future">>} = Row <- Rows],
    ?assertEqual(<<"stdlib">>, maps:get(<<"package">>, Future)).

list_classes() ->
    ?assertEqual([<<"Bt6975Mine">>], names(#{<<"filter">> => <<"user">>})),
    ?assertEqual([<<"Bt6975Mine">>], [
        Name
     || #{<<"name">> := Name, <<"source_origin">> := Origin} <- rows(#{}), Origin =/= <<"stdlib">>
    ]),
    Builtin = names(#{<<"filter">> => <<"stdlib">>}),
    ?assert(lists:member(<<"Future">>, Builtin)),
    ?assertEqual(lists:sort([<<"Bt6975Mine">> | Builtin]), lists:sort(names(#{}))).

names(Params) ->
    [Name || #{<<"name">> := Name} <- rows(Params)].

rows(Params) ->
    #{<<"class_list">> := Rows} = json:decode(
        beamtalk_repl_ops_dev:handle(<<"list-classes">>, Params, message(), self())
    ),
    Rows.

message() ->
    beamtalk_test_repl:make_msg(<<"t">>, <<"t1">>, undefined).
