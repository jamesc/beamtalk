%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_builtin_class_origin_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
The class lists tell the classes that come with Beamtalk from those of the project
(BT-6975).
""".

-include_lib("eunit/include/eunit.hrl").

-define(MINE, <<"Bt6975Mine">>).
%% A class the bootstrap stubs first, a protocol, a plain class.
-define(BUILTIN, [<<"Class">>, <<"Printable">>, <<"Integer">>]).

origin_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(Before) ->
        [
            {"browse-classes", fun() -> only_mine_is_new(Before, fun browse_classes/0) end},
            {"list-classes", fun() -> only_mine_is_new(Before, fun list_classes/0) end},
            {"nav-symbols", fun() -> only_mine_is_new(Before, fun nav_symbols/0) end},
            {"nav-symbols: the methods of each side", fun symbols_of_each_side/0},
            {"the filters of list-classes", fun list_classes_filters/0},
            {"nav-query: the messages a protocol requires", fun required_methods/0},
            {"browse-method-source of a protocol", fun method_source/0}
        ]
    end}.

%% The whole stdlib, and one class defined in a session, without a file. Answers the
%% names of the project classes an earlier suite left behind.
setup() ->
    beamtalk_test_boot:compiler(),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    %% The suites of the protocols empty the protocol registry of the node.
    ok = beamtalk_test_boot:reload_stdlib_modules(),
    ok = beamtalk_test_boot:boot_real_stdlib('Printable'),
    ok = beamtalk_test_wait:class('Integer'),
    Before = project_names(browse_classes()),
    {ok, _, _, _, _} = beamtalk_repl_eval:do_eval(
        "Value subclass: Bt6975Mine\n  one => 1", beamtalk_repl_state:new()
    ),
    Before.

teardown(_) ->
    _ = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName('Bt6975Mine'),
    _ = application:stop(beamtalk_compiler),
    ok.

only_mine_is_new(Before, List) ->
    Rows = List(),
    ?assertEqual([?MINE], project_names(Rows) -- Before),
    ?assertEqual(
        [{Name, <<"stdlib">>} || Name <- ?BUILTIN],
        [{Name, origin(Name, Rows)} || Name <- ?BUILTIN]
    ).

browse_classes() ->
    #{<<"value">> := Rows} = answer(beamtalk_repl_ops_browse, <<"browse-classes">>, #{}),
    Rows.

list_classes() ->
    list_classes(#{}).

list_classes(Params) ->
    #{<<"class_list">> := Rows} = answer(beamtalk_repl_ops_dev, <<"list-classes">>, Params),
    Rows.

nav_symbols() ->
    #{<<"value">> := #{<<"classes">> := Rows}} = answer(
        beamtalk_repl_ops_nav_symbols, <<"nav-symbols">>, #{}
    ),
    Rows.

symbols_of_each_side() ->
    [Row] = [R || #{<<"name">> := <<"Integer">>} = R <- nav_symbols()],
    Shown = fun(Side) ->
        [
            Sel
         || #{<<"selector">> := Sel, <<"class_side">> := S} <- maps:get(<<"methods">>, Row),
            S =:= Side
        ]
    end,
    [
        ?assertEqual(
            [atom_to_binary(Sel) || Sel <- beamtalk_xref:defined_selectors('Integer', Side)],
            Shown(Side)
        )
     || Side <- [false, true]
    ],
    ?assertNotEqual([], Shown(false)).

list_classes_filters() ->
    User = names(list_classes(#{<<"filter">> => <<"user">>})),
    Builtin = names(list_classes(#{<<"filter">> => <<"stdlib">>})),
    ?assert(lists:member(?MINE, User)),
    ?assertEqual([], ?BUILTIN -- Builtin),
    ?assertEqual(lists:sort(names(list_classes())), lists:sort(User ++ Builtin)).

required_methods() ->
    #{<<"value">> := #{<<"sites">> := [_ | _] = Rows}} = answer(
        beamtalk_repl_ops_nav, <<"nav-query">>, #{
            <<"kind">> => <<"required_methods">>, <<"class">> => <<"Printable">>
        }
    ),
    ?assertEqual([<<"stdlib">>], lists:usort([O || #{<<"source_origin">> := O} <- Rows])).

method_source() ->
    #{<<"value">> := Row} = answer(beamtalk_repl_ops_browse, <<"browse-method-source">>, #{
        <<"class">> => <<"Printable">>,
        <<"selector">> => <<"asString">>,
        <<"side">> => <<"instance">>
    }),
    ?assertMatch(#{<<"source_origin">> := <<"stdlib">>, <<"package">> := <<"stdlib">>}, Row).

project_names(Rows) ->
    [Name || #{<<"name">> := Name, <<"source_origin">> := <<"project">>} <- Rows].

names(Rows) ->
    [Name || #{<<"name">> := Name} <- Rows].

origin(Name, Rows) ->
    [Origin] = [O || #{<<"name">> := N, <<"source_origin">> := O} <- Rows, N =:= Name],
    Origin.

answer(Module, Op, Params) ->
    Message = beamtalk_test_repl:make_msg(<<"t">>, <<"t1">>, undefined),
    json:decode(Module:handle(Op, Params, Message, self())).
