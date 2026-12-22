%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Object System Context

-module(beamtalk_value_print_tests).

-moduledoc """
EUnit tests for `beamtalk_value_print` (BT-6787): the bound, the shared budget
and the elided fallback, against module-less classes whose `printString` is a
fun. The containers and the REPL are covered end to end by
`stdlib/test/nested_print_string_test.bt` and
`nested_print_string_reload.btscript`.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

value(Class) ->
    #{?BT_CLASS_TAG_KEY => Class, secret => {beamtalk_string, <<"s3cret">>}}.

holder(Item) ->
    #{?BT_CLASS_TAG_KEY => 'BtVpHolder', item => Item}.

start_class(Name, Print) ->
    beamtalk_test_class:start(Name, #{
        name => Name,
        module => Name,
        superclass => none,
        instance_methods => #{'printString' => #{block => Print, arity => 0}},
        class_methods => #{}
    }).

value_print_test_() ->
    {setup,
        fun() ->
            beamtalk_test_boot:registry(),
            [
                start_class('BtVpText', fun(_) -> {beamtalk_string, <<"text">>} end),
                start_class('BtVpNotText', fun(_) -> 42 end),
                start_class('BtVpRaises', fun(_) -> error(boom) end),
                start_class('BtVpLoops', fun(_) -> spin() end),
                start_class('BtVpAllocates', fun(_) -> grow([]) end),
                start_class('BtVpDictionary', fun(_) ->
                    _ = erlang:put(bt_vp_leak, true),
                    {beamtalk_string, <<"wrote">>}
                end),
                start_class('BtVpWraps', fun(#{item := Item}) ->
                    {beamtalk_string, <<"<", (beamtalk_primitive:print_string(Item))/binary, ">">>}
                end)
            ]
        end,
        fun(Pids) -> [beamtalk_test_class:stop(Pid) || Pid <- Pids] end, [
            {"an override's text is used in a field and in a collection",
                ?_assertEqual(
                    <<"#(BtVpHolder(item: text), text)">>,
                    beamtalk_primitive:print_string([
                        holder(value('BtVpText')), value('BtVpText')
                    ])
                )},
            {"a failed override is elided and shows no field", fun() ->
                [
                    ?assertEqual(
                        <<"BtVpHolder(item: ", (atom_to_binary(Class))/binary, "(...))">>,
                        beamtalk_object_printer:structural_from_state(holder(value(Class)))
                    )
                 || Class <- ['BtVpNotText', 'BtVpRaises', 'BtVpLoops', 'BtVpAllocates']
                ]
            end},
            {"many overrides that never return share one budget", fun() ->
                Loops = [value('BtVpLoops') || _ <- lists:seq(1, 40)],
                Start = erlang:monotonic_time(millisecond),
                Text = beamtalk_primitive:print_string(holder(Loops)),
                ?assert(erlang:monotonic_time(millisecond) - Start < 3000),
                ?assertEqual(40, length(binary:matches(Text, <<"BtVpLoops(...)">>)))
            end},
            {"the budget of one print does not leak into the next", fun() ->
                _ = beamtalk_primitive:print_string([value('BtVpLoops')]),
                ?assertEqual(
                    <<"#(text)">>, beamtalk_primitive:print_string([value('BtVpText')])
                )
            end},
            {"a caller's bound leaves the text around a loop time to finish",
                ?_assertEqual(
                    {ok, <<"BtVpHolder(item: BtVpLoops(...))">>},
                    beamtalk_value_print:run_bounded(
                        fun() ->
                            beamtalk_object_printer:structural_from_state(
                                holder(value('BtVpLoops'))
                            )
                        end,
                        2000
                    )
                )},
            {"an override runs outside the caller's process", fun() ->
                ?assertEqual(
                    <<"#(wrote)">>, beamtalk_primitive:print_string([value('BtVpDictionary')])
                ),
                ?assertEqual(undefined, erlang:get(bt_vp_leak))
            end},
            {"no worker reply is left in the caller's mailbox", fun() ->
                _ = beamtalk_primitive:print_string([value('BtVpLoops'), value('BtVpText')]),
                ?assertEqual({messages, []}, erlang:process_info(self(), messages))
            end},
            {"a displayed Array or Set takes no part of its elements' bound", fun() ->
                %% Five overrides inside each other is the cap, so the innermost
                %% shows only if the container is not counted as one more.
                Five = lists:foldl(
                    fun(_, Item) -> #{?BT_CLASS_TAG_KEY => 'BtVpWraps', item => Item} end,
                    1,
                    lists:seq(1, 5)
                ),
                ?assertEqual(
                    <<"#(#[<<<<<1>>>>>], Set(<<<<<1>>>>>))">>,
                    beamtalk_primitive:display_string([
                        beamtalk_array:from_list([Five]),
                        #{?BT_CLASS_TAG_KEY => 'Set', elements => [Five]}
                    ])
                )
            end},
            {"a plain Dictionary is displayed by value, not as a raw term",
                ?_assertEqual(
                    <<"#{#a => text}">>,
                    beamtalk_primitive:display_string(#{a => value('BtVpText')})
                )}
        ]}.

spin() ->
    spin().

grow(Acc) ->
    grow([lists:seq(1, 1000) | Acc]).
