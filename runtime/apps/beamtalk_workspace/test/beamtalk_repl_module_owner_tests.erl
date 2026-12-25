%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_module_owner_tests).

%%% **DDD Context:** REPL Session Context

-moduledoc """
Tests for `beamtalk_repl_module_owner`: which module a loaded class is compiled into, and what
a load says about the classes its file no longer defines.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-define(A, 'Bt6614OwnerA').
-define(B, 'Bt6614OwnerB').
-define(USUAL, <<"bt@bt6614_owner_a">>).
-define(SECOND, <<"bt@bt6614_owner_a__2">>).
-define(THIRD, <<"bt@bt6614_owner_a__3">>).

owner_test_() ->
    {setup, fun beamtalk_test_boot:registry/0, fun(Stop) -> Stop() end, [
        case_("a class gets its usual module", fun usual/0),
        case_("a module of another class is not taken", fun taken/0),
        case_("a rename compiles into the module it has", fun rename/0),
        case_("a free name is not a loaded module", fun loaded/0),
        case_("a class stays in its numbered module", fun stays/0),
        case_("a class called like a numbered module", fun looks_numbered/0),
        case_("a renamed class loaded from its own file stays", fun same_file/0),
        case_("a class stays in the module that an actor runs", fun running/0),
        case_("an install into another class's module is refused", fun refused/0),
        case_("the classes that a file no longer defines", fun left/0)
    ]}.

case_(Name, Fun) ->
    {Name, {setup, fun() -> ok end, fun(_) -> clean() end, fun(_) -> Fun end}}.

clean() ->
    [beamtalk_class_registrar:remove(C) || C <- [?A, ?B]],
    [
        beamtalk_test_module:unload(binary_to_atom(M))
     || M <- [?USUAL, ?SECOND, <<"bt@bt6614_owner_b">>]
    ].

in(Class, Module) ->
    {ok, Class} = beamtalk_class_builder:register(#{
        className => Class,
        superclassRef => 'Object',
        moduleName => binary_to_atom(Module),
        meta => #{module_abi => beamtalk_module_abi:abi(), superclass => 'Object'}
    }).

%% The module of a class with the source file `Path`.
loaded(Module, Path) ->
    ok = beamtalk_test_module:load(binary_to_atom(Module), [
        io_lib:format("-module('~ts').\n-beamtalk_source([~p]).\n", [
            Module, unicode:characters_to_binary(Path)
        ])
    ]).

module_for(Class, Replaced, Path) ->
    beamtalk_repl_module_owner:module_for(?USUAL, [name(Class)], Replaced, Path).

name(Class) -> atom_to_binary(Class).

usual() ->
    ?assertEqual(?USUAL, module_for(?A, [], undefined)),
    in(?A, ?USUAL),
    ?assertEqual(?USUAL, module_for(?A, [], undefined)).

taken() ->
    in(?B, ?USUAL),
    ?assertEqual(?SECOND, module_for(?A, [], undefined)),
    ?assertEqual(?SECOND, module_for(?A, [], "")).

rename() ->
    in(?B, ?USUAL),
    ?assertEqual(?USUAL, module_for(?A, [name(?B)], undefined)).

loaded() ->
    in(?B, ?USUAL),
    loaded(?SECOND, "a.bt"),
    ?assertEqual(?THIRD, module_for(?A, [], undefined)).

%% Its actors run that module, so it stays when the usual one is free again.
stays() ->
    in(?B, ?USUAL),
    in(?A, ?SECOND),
    ?assertEqual(?SECOND, module_for(?A, [], undefined)),
    ok = beamtalk_class_registrar:remove(?B),
    ?assertEqual(?SECOND, module_for(?A, [], undefined)),
    ok = beamtalk_class_registrar:remove(?A),
    ?assertEqual(?USUAL, module_for(?A, [], undefined)).

looks_numbered() ->
    in(?B, ?SECOND),
    ?assertEqual(
        ?SECOND, beamtalk_repl_module_owner:module_for(?SECOND, [name(?B)], [], undefined)
    ),
    ?assertEqual(?USUAL, module_for(?A, [], undefined)).

%% `A` was renamed from `B`, and the flush wrote its file under the new name.
same_file() ->
    File = filename:absname("bt6614_owner.bt"),
    loaded(?SECOND, File),
    in(?A, ?SECOND),
    ?assertEqual(
        ?SECOND, beamtalk_repl_module_owner:module_for(<<"bt@other">>, [name(?A)], [], File)
    ),
    ?assertEqual(
        <<"bt@other">>,
        beamtalk_repl_module_owner:module_for(<<"bt@other">>, [name(?A)], [], File ++ "x")
    ).

%% `A` was renamed and has no file, or it was typed and its file is loaded now.
running() ->
    Other = <<"bt@bt6614_owner_b">>,
    Module = binary_to_atom(Other),
    ok = beamtalk_test_module:load(Module, [
        "-module('bt@bt6614_owner_b').\n-export([init/1]).\n"
        "init(_) -> put('$beamtalk_actor', 'Bt6614OwnerA'), {ok, none}.\n"
    ]),
    in(?A, Other),
    ?assertEqual(?USUAL, module_for(?A, [], undefined)),
    {ok, Pid} = gen_server:start(Module, [], []),
    ?assertEqual(Other, module_for(?A, [], undefined)),
    %% A file of the project, and one of a dependency.
    ok = meck:new(beamtalk_workspace_meta, [passthrough]),
    try
        meck:expect(beamtalk_workspace_meta, get_package_name, fun() -> <<"app">> end),
        In = fun(Usual) ->
            beamtalk_repl_module_owner:module_for(Usual, [name(?A)], [], undefined)
        end,
        ?assertEqual(Other, In(<<"bt@app@bt6614_owner_a">>)),
        ?assertEqual(<<"bt@dep@bt6614_owner_a">>, In(<<"bt@dep@bt6614_owner_a">>))
    after
        meck:unload(beamtalk_workspace_meta)
    end,
    %% ClassBuilder redefines it: the actor still runs the module, and no other class gets that.
    {ok, ?A} = beamtalk_class_builder:register(#{className => ?A, superclassRef => 'Object'}),
    ?assertEqual(Other, module_for(?A, [], undefined)),
    ?assertEqual(
        <<Other/binary, "__2">>,
        beamtalk_repl_module_owner:module_for(Other, [name(?B)], [], undefined)
    ),
    beamtalk_test_proc:kill_and_wait(Pid),
    ?assertEqual(?USUAL, module_for(?A, [], undefined)).

refused() ->
    in(?B, ?USUAL),
    Module = binary_to_atom(?USUAL),
    ?assertEqual(ok, beamtalk_repl_module_owner:check(Module, [name(?B)], [])),
    ?assertEqual(ok, beamtalk_repl_module_owner:check(Module, [name(?A)], [name(?B)])),
    ?assertMatch(
        {error, #beamtalk_error{kind = runtime_error}},
        beamtalk_repl_module_owner:check(Module, [name(?A)], [])
    ).

left() ->
    File = filename:absname("bt6614_owner.bt"),
    loaded(?USUAL, File),
    in(?B, ?USUAL),
    Load = fun(Path, Class) ->
        beamtalk_refactor_support:collect_changelog_warnings(fun() ->
            beamtalk_repl_module_owner:loading_file(Path, [name(Class)], fun() -> {ok, loaded} end)
        end)
    end,
    {{ok, loaded}, [Warning]} = Load(File, ?A),
    ?assertMatch(
        {0, _}, binary:match(Warning, <<"Bt6614OwnerB is no longer defined in ">>)
    ),
    ?assertNotEqual(nomatch, binary:match(Warning, <<"Bt6614OwnerB removeFromSystem">>)),
    ?assertEqual({{ok, loaded}, []}, Load(File ++ "x", ?A)),
    ?assertEqual({{ok, loaded}, []}, Load(File, ?B)),
    ?assertEqual({{ok, loaded}, []}, Load(undefined, ?A)).
