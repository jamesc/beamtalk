%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_inlined_method_tests).

-moduledoc """
BT-6689: the flag that sends an inlined call site back to the ordinary sends once
a method it stands in for is replaced. The end-to-end test, over real stdlib
modules and compiled call sites, is `beamtalk_interval_do_hot_load_tests`.
""".

-include_lib("eunit/include/eunit.hrl").

-define(FLAGS, [
    beamtalk_inlined_method:flag_key(F)
 || F <- [interval_do, interval_walk, set_walk, bag_walk]
]).
-define(BASELINE(Class), {beamtalk_inlined_method, baseline, Class}).

%% The test starts from a node that has published none of the watched classes,
%% and leaves the node's own baselines and flag as they were.
setup() ->
    Keys =
        ?FLAGS ++
            [?BASELINE(C) || C <- ['Integer', 'Number', 'Interval', 'Set', 'Bag', 'Dictionary']],
    Saved = [{K, persistent_term:get(K)} || K <- Keys, persistent_term:get(K, absent) =/= absent],
    lists:foreach(fun persistent_term:erase/1, Keys),
    {Keys, Saved}.

teardown({Keys, Saved}) ->
    lists:foreach(fun persistent_term:erase/1, Keys),
    lists:foreach(fun({K, V}) -> persistent_term:put(K, V) end, Saved).

note_publish_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"first publish is the baseline", fun() ->
            publish_all(),
            ?assertNot(replaced())
        end},
        {"identical source again", fun() ->
            publish_all(),
            publish_all(),
            ?assertNot(replaced())
        end},
        {"another method of the class may change", fun() ->
            publish_all(),
            publish('Interval', #{'do:' => <<"do">>, printString => <<"new">>}, #{}),
            ?assertNot(replaced())
        end},
        {"another class may change", fun() ->
            publish('Bag', #{'do:' => <<"a">>}, #{}),
            publish('Bag', #{'do:' => <<"b">>}, #{}),
            ?assertNot(replaced())
        end},
        {"a changed method", fun() ->
            publish_all(),
            publish('Interval', #{'do:' => <<"other">>}, #{}),
            ?assert(replaced())
        end},
        {"a changed Integer>>to:", fun() ->
            publish_all(),
            publish('Integer', #{'to:' => <<"other">>, 'to:by:' => <<"by">>}, #{}),
            ?assert(replaced())
        end},
        {"only what iterates an Interval ends its native walk", fun() ->
            publish_all(),
            publish('Integer', #{'to:' => <<"other">>, 'to:by:' => <<"by">>}, #{}),
            ?assertNot(beamtalk_inlined_method:is_replaced(interval_walk)),
            publish('Interval', #{'do:' => <<"other">>}, #{}),
            ?assert(beamtalk_inlined_method:is_replaced(interval_walk))
        end},
        {"a changed Set>>do: ends the walk of a Set only", fun() ->
            publish('Set', #{'do:' => <<"do">>}, #{}),
            ?assertNot(beamtalk_inlined_method:is_replaced(set_walk)),
            publish('Set', #{'do:' => <<"other">>}, #{}),
            ?assert(beamtalk_inlined_method:is_replaced(set_walk)),
            ?assertNot(beamtalk_inlined_method:is_replaced(bag_walk)),
            ?assertNot(replaced())
        end},
        {"each method that iterates a Bag ends its walk", fun() ->
            lists:foreach(
                fun({Class, Selector}) ->
                    persistent_term:erase(beamtalk_inlined_method:flag_key(bag_walk)),
                    publish(Class, #{Selector => <<"a">>}, #{}),
                    ?assertNot(beamtalk_inlined_method:is_replaced(bag_walk)),
                    publish(Class, #{Selector => <<"b">>}, #{}),
                    ?assertEqual(
                        {Class, true}, {Class, beamtalk_inlined_method:is_replaced(bag_walk)}
                    )
                end,
                [{'Bag', 'do:'}, {'Dictionary', 'doWithKey:'}, {'Integer', 'timesRepeat:'}]
            )
        end},
        {"a removed method", fun() ->
            publish_all(),
            publish('Interval', #{}, #{}),
            ?assert(replaced())
        end},
        {"a new method that shadows an inherited one", fun() ->
            publish_all(),
            publish('Interval', #{'do:' => <<"do">>}, #{'new:' => <<"new">>}),
            ?assert(replaced())
        end},
        {"restoring the method leaves the flag raised", fun() ->
            publish_all(),
            publish('Interval', #{}, #{}),
            publish_all(),
            ?assert(replaced())
        end}
    ]}.

publish_all() ->
    publish('Number', #{'runToBy:step:do:' => <<"run">>}, #{}),
    publish('Integer', #{'to:' => <<"to">>, 'to:by:' => <<"by">>}, #{}),
    publish('Interval', #{'do:' => <<"do">>}, #{}).

publish(Class, Instance, ClassSide) ->
    Records = fun(Sources) ->
        maps:map(
            fun(_, S) -> #{info => #{}, source => S, signature => nil, doc => nil} end, Sources
        )
    end,
    ok = beamtalk_inlined_method:note_publish(
        Class, #{instance => Records(Instance), class => Records(ClassSide)}
    ).

replaced() ->
    beamtalk_inlined_method:is_replaced(interval_do).

flag_key_matches_shared_fixture_test() ->
    %% The Rust side asserts the same cases in
    %% `counted_loops::interval_do::guard_key_matches_shared_fixture`.
    Cases = beamtalk_test_corpus:load_json_fixture([
        "runtime",
        "apps",
        "beamtalk_runtime",
        "test",
        "fixtures",
        "inlined_method_flag_key_conformance.json"
    ]),
    ?assert(length(Cases) > 0),
    lists:foreach(
        fun(#{<<"family">> := Family, <<"key">> := Key}) ->
            ?assertEqual(
                list_to_tuple([binary_to_atom(K, utf8) || K <- Key]),
                beamtalk_inlined_method:flag_key(binary_to_atom(Family, utf8))
            )
        end,
        Cases
    ).
