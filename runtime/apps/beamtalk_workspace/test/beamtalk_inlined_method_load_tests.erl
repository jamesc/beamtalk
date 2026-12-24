%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_inlined_method_load_tests).

-moduledoc """
BT-7071: a stdlib module in which a method differs that compiled code runs in
place of a send is refused, with the running version left as it is. Every other
change of a stdlib module loads.

Each case compiles a changed copy of the real stdlib source and loads it over the
stdlib module.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('List'),
    [
        ok = beamtalk_test_boot:wait_for_class(C, 50)
     || C <- ['List', 'Integer', 'Set', 'Collection', 'UndefinedObject', 'Array']
    ],
    ok.

load_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
        {"a loop", fun() ->
            refused(
                "list",
                'List',
                ['do:'],
                <<"do: block :: Block(E, Object) -> Nil => @primitive">>,
                <<"do: block :: Block(E, Object) -> Nil => self reversed do: block">>
            )
        end},
        {"an operator", fun() ->
            refused(
                "integer",
                'Integer',
                ['+'],
                <<"+ other :: Number -> Integer @unchecked(other) => @primitive">>,
                <<"+ other :: Number -> Integer @unchecked(other) => other">>
            )
        end},
        {"a conditional", fun() ->
            refused(
                "undefined_object",
                'UndefinedObject',
                [isNil],
                <<"isNil -> Boolean => true">>,
                <<"isNil -> Boolean => false">>
            )
        end},
        {"an override of an inherited one", fun() ->
            refused(
                "set",
                'Set',
                ['count:'],
                <<"  isEmpty -> Boolean =>">>,
                <<"  count: block :: Block(E, Boolean) -> Integer => 0\n\n  isEmpty -> Boolean =>">>
            )
        end},
        {"the same module again loads", fun() ->
            [
                loads(Name, <<"=>">>, <<"=>">>, fun() -> ?assertEqual(6, send([1, 2, 3], sum)) end)
             || Name <- ["list", "integer", "collection"]
            ]
        end},
        {"a refusal in a batch leaves every class whole", fun refused_in_a_batch/0},
        {"a user class with the same selectors loads", fun user_class/0},
        {"the class over a stand-in without sources loads", fun over_a_stand_in/0},
        {"any other method of the class loads", fun() ->
            loads(
                "integer",
                <<"isEven -> Boolean => (self % 2) =:= 0">>,
                <<"isEven -> Boolean => (self % 2) =:= 1">>,
                fun() -> ?assertEqual(true, send(3, isEven)) end
            )
        end},
        {"a comment in a method compiled code runs in place loads", fun() ->
            loads(
                "collection",
                <<"  count: block :: Block(E, Boolean) -> Integer =>\n">>,
                <<
                    "  count: block :: Block(E, Boolean) -> Integer =>\n"
                    "    // One more for each true.\n"
                >>,
                fun() -> ok end
            )
        end}
    ]}.

%% The load fails, the error names the methods, and the old module still runs.
refused(Name, Class, Selectors, From, To) ->
    {Module, Path, _Original, Changed, Classes} =
        beamtalk_interval_do_hot_load_tests:changed_stdlib(Name, From, To),
    Before = running(Module, Class),
    _ = code:purge(Module),
    {error, Error} = beamtalk_repl_loader_reload:install_reload_result(
        {ok, compiled, Changed, Classes, Module}, Path
    ),
    ?assertMatch(
        #beamtalk_error{
            kind = restart_required, class = Class, details = #{selectors := Selectors}
        },
        Error
    ),
    Text = iolist_to_binary(beamtalk_error:format(Error)),
    [
        ?assertNotEqual(nomatch, binary:match(Text, Part))
     || Part <- [
            <<(atom_to_binary(Class))/binary, ">>", (atom_to_binary(hd(Selectors)))/binary>>,
            <<"needs a restart">>
        ]
    ],
    ?assertEqual(Before, running(Module, Class)),
    ?assertEqual(6, send([1, 2, 3], sum)).

%% All that a load replaces: the code, the class's row and its methods.
running(Module, Class) ->
    {
        Module:module_info(md5),
        beamtalk_class_metadata:snapshot(Class),
        beamtalk_class_metadata:lookup_method_records(Class, instance),
        beamtalk_class_metadata:lookup_method_records(Class, class)
    }.

%% Of a batch, a module is loaded or it is not: none is left between the two.
refused_in_a_batch() ->
    loads(
        "integer",
        <<"isEven -> Boolean => (self % 2) =:= 0">>,
        <<"isEven -> Boolean => (self % 2) =:= 1">>,
        fun() ->
            refused(
                "list",
                'List',
                ['do:'],
                <<"do: block :: Block(E, Object) -> Nil => @primitive">>,
                <<"do: block :: Block(E, Object) -> Nil => self reversed do: block">>
            ),
            loads(
                "set",
                <<"isEmpty -> Boolean => @primitive no_user_code">>,
                <<"isEmpty -> Boolean => self size =:= 7">>,
                fun() ->
                    Set = beamtalk_set:from_list([]),
                    ?assertEqual({true, false}, {send(3, isEven), send(Set, isEmpty)})
                end
            )
        end
    ).

%% Tests insert such rows; there is no running method to compare with.
over_a_stand_in() ->
    Module = 'bt@stdlib@array',
    {Module, Original, Path} = code:get_object_code(Module),
    ok = beamtalk_test_class_row:insert('Array', Module, [], 'Collection', false),
    ?assertEqual(#{}, beamtalk_class_metadata:lookup_method_records('Array', instance)),
    load(Module, Path, Original),
    ?assertNotEqual(#{}, beamtalk_class_metadata:lookup_method_records('Array', instance)).

user_class() ->
    Module = 'bt@bt7071_pkg@bt7071_loop',
    Load = fun(Answer) ->
        Source = <<
            "Object subclass: Bt7071Loop\n\n"
            "  do: block => ",
            Answer/binary,
            "\n\n  + other => ",
            Answer/binary,
            "\n\n  count: block => ",
            Answer/binary,
            "\n"
        >>,
        {ok, Result} = beamtalk_compiler:compile(
            Source, #{module_name => atom_to_binary(Module)}
        ),
        {ok, Module, Binary} = beamtalk_compiler:compile_core_erlang(maps:get(core_erlang, Result)),
        load(Module, "bt7071_loop.beam", Binary),
        ok = beamtalk_test_boot:wait_for_class('Bt7071Loop', 50),
        beamtalk_message_dispatch:send(Module:new(), '+', [0])
    end,
    try
        ?assertEqual([1, 2], [Load(<<"1">>), Load(<<"2">>)])
    after
        beamtalk_test_class:stop('Bt7071Loop'),
        beamtalk_test_module:unload(Module)
    end.

loads(Name, From, To, Fun) ->
    {Module, Path, Original, Changed, _Classes} =
        beamtalk_interval_do_hot_load_tests:changed_stdlib(Name, From, To),
    try
        load(Module, Path, Changed),
        Fun()
    after
        load(Module, Path, Original)
    end.

load(Module, Path, Binary) ->
    _ = code:purge(Module),
    ?assertEqual({module, Module}, code:load_binary(Module, Path, Binary)).

send(Receiver, Selector) ->
    beamtalk_message_dispatch:send(Receiver, Selector, []).
