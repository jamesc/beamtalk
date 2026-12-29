%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_near_names_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
The names near a misspelt one, and the words that give them (BT-7377).

`near_names_conformance.json` is read by the compiler's tests too (`near_names.rs`), so
the two sides give the same names in the same words.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

corpus() ->
    Path = filename:join([
        filename:dirname(?FILE), "fixtures", "near_names_conformance.json"
    ]),
    {ok, Text} = file:read_file(Path),
    json:decode(Text).

near_names_match_the_corpus_test() ->
    #{<<"near">> := Cases} = corpus(),
    ?assertNotEqual([], Cases),
    [
        ?assertEqual({Target, Near}, {Target, beamtalk_near_names:near(Target, Candidates)})
     || #{<<"target">> := Target, <<"candidates">> := Given, <<"near">> := Near} <- Cases,
        Candidates <- [Given, lists:reverse(Given), Given ++ Given]
    ].

messages_match_the_corpus_test() ->
    #{<<"messages">> := Cases} = corpus(),
    ?assertNotEqual([], Cases),
    [
        ?assertEqual(Text, beamtalk_near_names:with_near(message(Case), Near))
     || #{<<"near">> := Near, <<"text">> := Text} = Case <- Cases
    ].

message(#{<<"class">> := Class, <<"selector">> := null}) ->
    text(beamtalk_error:new(class_not_found, binary_to_atom(Class)));
message(#{<<"class">> := Class, <<"selector">> := Selector, <<"class_side">> := false}) ->
    text(beamtalk_error:does_not_understand(binary_to_atom(Class), binary_to_atom(Selector)));
message(#{<<"class">> := Class, <<"selector">> := Selector, <<"class_side">> := true}) ->
    text(
        beamtalk_error:class_does_not_understand(binary_to_atom(Class), binary_to_atom(Selector))
    ).

text(#beamtalk_error{message = Message}) -> beamtalk_error:render_text(Message).

%% A program that catches the error pays nothing: only showing it looks for names.
the_names_are_looked_for_when_the_error_is_shown_test() ->
    Pid = spawn(fun() -> ok end),
    Looked = fun(Fun) ->
        Find = {beamtalk_near_names, find, 1},
        1 = erlang:trace_pattern(Find, true, [call_count]),
        try
            _ = Fun(),
            {call_count, Count} = erlang:trace_info(Find, call_count),
            Count > 0
        after
            erlang:trace_pattern(Find, false, [call_count])
        end
    end,
    _ = code:ensure_loaded(beamtalk_near_names),
    [
        begin
            {Raise, Wrapped} = {Make, beamtalk_exception_handler:wrap(Make())},
            ?assertNot(
                Looked(fun() ->
                    try
                        beamtalk_error:raise(Raise())
                    catch
                        error:Caught ->
                            _ = beamtalk_exception_handler:dispatch(message, [], Caught),
                            _ = beamtalk_exception_handler:dispatch(hint, [], Caught),
                            _ = beamtalk_exception_handler:dispatch('details', [], Caught)
                    end
                end)
            ),
            ?assert(
                Looked(fun() ->
                    beamtalk_exception_handler:dispatch('printString', [], Wrapped)
                end)
            )
        end
     || Make <- [
            fun() -> beamtalk_error:does_not_understand('Integer', iszero) end,
            fun() -> beamtalk_error:class_does_not_understand('Integer', nwe) end,
            fun() -> beamtalk_class_dispatch:no_class_error('Intger', undefined) end
        ]
    ],
    ?assertNot(Looked(fun() -> beamtalk_error:actor_dead('Account', balance, Pid) end)).

the_names_of_a_text_are_given_with_it_test() ->
    ?assertMatch(
        {<<"Integer has no `nosuch`.">>, none},
        beamtalk_error:format_with_near(beamtalk_error:does_not_understand('Integer', nosuch))
    ),
    Error = beamtalk_error:with_message(
        beamtalk_error:new(class_not_found, 'Bt7377Missing'), <<"No.">>
    ),
    Signalled = beamtalk_error:with_details(Error, #{signal_reason => why}),
    ?assertEqual(
        {beamtalk_error:format(Signalled), none}, beamtalk_error:format_with_near(Signalled)
    ).

%% A hint that is there for the case that nothing is near.
a_near_name_stands_in_for_the_hint_test() ->
    Error = beamtalk_error:new(class_not_found, 'Bt7377Missing'),
    Marked = beamtalk_error:with_near(Error, {class, 'Bt7377Missing'}, <<"Define it">>),
    ?assertEqual(
        <<"No class is called `Bt7377Missing`.\nHint: Define it">>, beamtalk_error:format(Marked)
    ),
    %% The mark is not the program's business.
    Wrapped = beamtalk_exception_handler:wrap(Marked),
    ?assertEqual(#{}, beamtalk_exception_handler:dispatch('details', [], Wrapped)).

%% A hint about just this error stays, and no guess is put beside it.
a_hint_that_knows_better_stays_test() ->
    Error = beamtalk_error:new(does_not_understand, 'Integer', iszero, <<"Ask the zero">>),
    ?assertEqual(<<"Integer has no `iszero`.\nHint: Ask the zero">>, beamtalk_error:format(Error)).

an_ended_actor_is_named_test() ->
    Pid = spawn(fun() -> ok end),
    Id = beamtalk_primitive:identity_inner(Pid),
    ?assertEqual(
        <<"This Account has ended (", Id/binary, ").">>,
        beamtalk_error:format(beamtalk_error:actor_dead('Account', balance, Pid))
    ),
    ?assertEqual(
        <<"This actor has ended (", Id/binary, ").">>,
        beamtalk_error:format(beamtalk_error:actor_dead(unknown, balance, Pid))
    ).

%% An error text never fails, whatever the class registry says.
an_unknown_class_has_no_near_selectors_test() ->
    ?assertEqual([], beamtalk_near_names:find({selector, 'NoSuchClassBt7377', instance, foo})),
    ?assertEqual([], beamtalk_near_names:find({selector, 'NoSuchClassBt7377', class, foo})).
