%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_native_function_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
The Erlang code behind a `self delegate` method: finding it in a file, and the
`selected_function` of `browse-native-source` for every native class of the standard
library.
""".

-include_lib("eunit/include/eunit.hrl").

-define(FILE_TEXT, <<
    "-module(m).\n"
    "%% open(Path) -> in a comment.\n"
    "open(Path) -> open(Path, #{}).\n"
    "open(Path,\n"
    "    #{mode := Mode, size := {A, B}}) when A > 0; B > 0 ->\n"
    "    \"open(X, Y, Z) -> no.\",\n"
    "    ?OPEN(Path, Mode);\n"
    "open(<<P, _/binary>>, []) ->\n"
    "    P.\n"
    "'at:put:'() -> ok.\n"
    "handle_info({close, Port}, State) -> {noreply, Port, State}.\n"
    "handle_call({flush, []}, _From, State) ->\n"
    "    {reply, ok, State};\n"
    "handle_call({'write:', Args}, _From, State) ->\n"
    "    case Args of\n"
    "        [] -> {reply, empty, State};\n"
    "        _ -> {reply, ok, State}\n"
    "    end;\n"
    "handle_call(Msg, From, State) ->\n"
    "    dispatch(Msg, From, State).\n"
    "dispatch({flush, []}, _From, State) -> State;\n"
    "dispatch({close,\n"
    "        []}, _From, State) ->\n"
    "    State.\n"
>>).

function_test_() ->
    [
        ?_assertEqual(
            place(Name, Arity, Lines), beamtalk_native_function:function(?FILE_TEXT, Name, Arity)
        )
     || {Name, Arity, Lines} <- [
            {<<"open">>, 1, {3, 3}},
            {<<"open">>, 2, {4, 9}},
            {<<"open">>, 3, none},
            {<<"at:put:">>, 0, {10, 10}},
            {<<"closed">>, 1, none}
        ]
    ].

clause_test_() ->
    [
        ?_assertEqual(
            place(Name, 3, Lines), beamtalk_native_function:clause(?FILE_TEXT, Selector)
        )
     || {Selector, Name, Lines} <- [
            %% `handle_call` comes before a function it hands on to.
            {<<"flush">>, <<"handle_call">>, {12, 13}},
            {<<"write:">>, <<"handle_call">>, {14, 18}},
            %% Not the `{close, Port}` of `handle_info`.
            {<<"close">>, <<"dispatch">>, {22, 24}},
            {<<"open">>, none, none}
        ]
    ].

text_and_bytes_test() ->
    Latin1 = <<"%% coding: latin-1\n%% caf", 16#E9, "\n">>,
    Text = <<"%% coding: latin-1\n%% café\n"/utf8>>,
    ?assertEqual(Text, beamtalk_native_function:read_text(Latin1)),
    ?assertEqual({ok, Latin1}, beamtalk_native_function:file_bytes(Text)),
    ?assertEqual(error, beamtalk_native_function:file_bytes(<<Text/binary, "%% ∞\n"/utf8>>)),
    Utf8 = <<"%% café ∞\n"/utf8>>,
    ?assertEqual(Utf8, beamtalk_native_function:read_text(Utf8)),
    ?assertEqual({ok, Utf8}, beamtalk_native_function:file_bytes(Utf8)),
    %% It is not the UTF-8 that it should be: shown all the same.
    ?assertEqual(<<"%% é"/utf8>>, beamtalk_native_function:read_text(<<"%% ", 16#E9>>)).

place(_Name, _Arity, none) ->
    none;
place(Name, Arity, {From, To}) ->
    #{name => Name, arity => Arity, line => From, end_line => To}.

text_that_is_not_erlang_test() ->
    [
        ?assertEqual(none, beamtalk_native_function:function(Text, <<"open">>, 1))
     || Text <- [<<>>, <<"open(">>, <<"open(X) -> \"never closed">>, <<"open(", 255, ") -> 1.">>]
    ].

stdlib_test_() ->
    {setup, fun boot/0, fun(_) -> ok end, [
        {"every native method of the standard library has its Erlang", fun every_native_method/0},
        {"the side counts", fun side/0},
        {"a method written in Beamtalk is not one", fun ordinary/0},
        {"only an actor's method has a clause", fun clause_of_an_actor/0},
        {"a native class names its Erlang module", fun the_class_names_its_module/0},
        {"a wrong side is refused", fun wrong_side/0}
    ]}.

boot() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:reload_stdlib_modules(),
    ok = beamtalk_test_boot:boot_real_stdlib('Tracing'),
    ok = beamtalk_test_wait:class('Workspace').

%% The compiler decides which function a delegate calls (`native_delegate_body_doc` in
%% beamtalk-codegen). This holds the lookup to it over all that it compiled: a method
%% whose function is not found is one that the two disagree about.
every_native_method() ->
    Methods = lists:usort([
        {Class, ClassSide, Method}
     || #{owner := Class, class_side := ClassSide, method := Method, recv_kind := self_recv} <-
            beamtalk_xref:senders_of(delegate),
        lists:prefix("bt@stdlib@", atom_to_list(beamtalk_runtime_api:module_name(Class)))
    ]),
    ?assert(length(Methods) > 300),
    ?assertEqual([], [M || M <- Methods, not found(M)]).

found({Class, ClassSide, Method}) ->
    Source = native_source(Class, side(ClassSide), Method),
    #{<<"backing_module">> := Module, <<"selected_function">> := Function} = Source,
    case Function of
        #{<<"name">> := Name, <<"arity">> := Arity} ->
            %% An actor's clause can be in a function of its own module only.
            erlang:function_exported(binary_to_atom(Module), binary_to_atom(Name), Arity) orelse
                maps:get(
                    kind,
                    beamtalk_repl_ops_browse_native:native_meta_of(
                        beamtalk_runtime_api:module_name(Class)
                    )
                ) =:= actor;
        null ->
            false
    end.

side(true) -> <<"class">>;
side(false) -> <<"instance">>.

side() ->
    ?assertMatch(
        #{<<"name">> := <<"enable">>, <<"arity">> := 0},
        maps:get(<<"selected_function">>, native_source('Tracing', <<"class">>, enable))
    ),
    ?assertEqual(
        null, maps:get(<<"selected_function">>, native_source('Tracing', <<"instance">>, enable))
    ),
    ?assert(delegates('Tracing', <<"class">>, enable)).

ordinary() ->
    ?assertNot(delegates('Integer', <<"instance">>, isInteger)),
    ?assert(delegates('AtomicCounter', <<"instance">>, increment)),
    ?assert(delegates('Subprocess', <<"instance">>, readLine)).

%% The module of `XrefIndex` is a server, but the class is no actor: its methods call
%% functions, whatever messages the server takes.
clause_of_an_actor() ->
    #{<<"clauses">> := Clauses, <<"selected_clause">> := Clause} =
        native_source('XrefIndex', <<"instance">>, register_class),
    ?assert(lists:any(fun(#{<<"selector">> := S}) -> S =:= <<"register_class">> end, Clauses)),
    ?assertEqual(null, Clause).

%% An actor's module is the one its process runs; another class's is one it calls.
the_class_names_its_module() ->
    [
        ?assertMatch(
            {value, #{<<"native">> := true, <<"backing_module">> := Module}},
            beamtalk_repl_ops_browse:handle_term(
                <<"browse-class-definition">>, #{<<"class">> => Class}, undefined, self()
            )
        )
     || {Class, Module} <- [
            {<<"Subprocess">>, <<"beamtalk_subprocess">>}, {<<"Tracing">>, <<"beamtalk_tracing">>}
        ]
    ].

wrong_side() ->
    ?assertMatch(
        {error, _}, ask(#{<<"class">> => <<"Tracing">>, <<"side">> => <<"left">>})
    ).

delegates(Class, Side, Selector) ->
    {value, #{<<"native_delegate">> := Native}} = beamtalk_repl_ops_browse:handle_term(
        <<"browse-method-source">>, params(Class, Side, Selector), undefined, self()
    ),
    Native.

native_source(Class, Side, Selector) ->
    {value, Source} = ask(params(Class, Side, Selector)),
    Source.

params(Class, Side, Selector) ->
    #{
        <<"class">> => atom_to_binary(Class),
        <<"side">> => Side,
        <<"selector">> => atom_to_binary(Selector)
    }.

ask(Params) ->
    beamtalk_repl_ops_browse:handle_term(<<"browse-native-source">>, Params, undefined, self()).
