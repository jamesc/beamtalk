%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Object System Context

-module(beamtalk_print_limit_tests).

-moduledoc """
The length cap of `printString` bounds the work, also for values nested through
collections in fields (BT-6818), and leaves the text as it was. The work is
counted, not timed: a leaf class's `printString` counts its calls.
""".
-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%% More leaves than 10,000 bytes can show (`leaf, ` is 6 bytes), far fewer than
%% the 50^5 places the leaf is held at.
-define(MAX_RENDERS, 2000).

holder(Item) ->
    #{?BT_CLASS_TAG_KEY => 'BtPlHolder', item => Item}.

leaf() ->
    #{?BT_CLASS_TAG_KEY => 'BtPlLeaf'}.

string(Text) ->
    {beamtalk_string, unicode:characters_to_binary(Text)}.

set(Elements) ->
    beamtalk_set:from_list(Elements).

result(IsOk, Value) ->
    #{
        ?BT_CLASS_TAG_KEY => 'Result',
        'isOk' => IsOk,
        'okValue' => Value,
        'errReason' => Value
    }.

%% Each element once, but the first twice.
bag([First | _] = Elements) ->
    Counts = maps:from_keys(Elements, 1),
    #{?BT_CLASS_TAG_KEY => 'Bag', counts => Counts#{First := 2}}.

start_class(Name, Methods) ->
    beamtalk_test_class:start(Name, #{
        name => Name,
        %% Loaded, so that its fields show (BT-6812).
        module => ?MODULE,
        superclass => 'Value',
        fields => [item],
        instance_methods => Methods,
        class_methods => #{}
    }).

print_limit_test_() ->
    {setup,
        fun() ->
            ok = beamtalk_test_boot:boot_real_stdlib('Value'),
            Print = fun(_) ->
                count_render(),
                string("leaf")
            end,
            [
                start_class('BtPlHolder', #{}),
                start_class('BtPlLeaf', #{'printString' => #{block => Print, arity => 0}})
            ]
        end,
        fun(Classes) ->
            _ = persistent_term:erase(?MODULE),
            [beamtalk_test_class:stop(Class) || Class <- Classes]
        end,
        [
            {atom_to_list(Name), fun() -> assert_bounded(Wrap) end}
         || {Name, Wrap} <- wrappers()
        ] ++
            [
                {"a cut text agrees with the whole one, at every length", fun() ->
                    [assert_cuts(Term) || Term <- terms()]
                end},
                {"a Result with no room left answers its label alone", fun() ->
                    ?assertEqual(
                        <<"Result ok: ">>,
                        beamtalk_primitive:print_string(result(true, holder(1)), 3)
                    )
                end},
                {"the cap cuts a value nested in a collection where it did", fun() ->
                    %% The first item fits, the second is cut by the holder's cap.
                    Item = holder([string(lists:duplicate(100, $x)) || _ <- lists:seq(1, 60)]),
                    One = beamtalk_primitive:print_string(Item),
                    ?assert(byte_size(One) < 10000),
                    Whole = <<"BtPlHolder(item: #(", One/binary, ", ", One/binary, "))">>,
                    ?assertEqual(
                        <<(binary:part(Whole, 0, 10000))/binary, "...">>,
                        beamtalk_primitive:print_string(holder([Item, Item]))
                    )
                end}
            ]}.

%% The places a collection holds one value at.
wrappers() ->
    Copies = fun(Value) -> lists:duplicate(50, Value) end,
    %% Ten a level for `Result` and `Bag`: without a limit handed through them
    %% the work is 10^5 and more, which still ends, so the count can fail.
    Few = fun(Value) -> lists:duplicate(10, Value) end,
    [
        {list, Copies},
        {improper_list, fun(Value) -> Copies(Value) ++ Value end},
        {tuple, fun(Value) -> list_to_tuple(Copies(Value)) end},
        {array, fun(Value) -> beamtalk_array:from_list(Copies(Value)) end},
        {set, fun(Value) -> set([{I, Value} || I <- lists:seq(1, 50)]) end},
        {dictionary, fun(Value) -> maps:from_keys(lists:seq(1, 50), Value) end},
        {list_of_lists, fun(Value) -> [Copies(Value)] end},
        {result_ok, fun(Value) -> result(true, Few(Value)) end},
        {result_error, fun(Value) -> result(false, Few(Value)) end},
        %% Fewer elements: making a Bag hashes each, which walks all of it.
        {bag, fun(Value) -> bag([{N, Value} || N <- lists:seq(1, 10)]) end}
    ].

%% 50 copies of one value, five levels deep.
assert_bounded(Wrap) ->
    Counter = counters:new(1, []),
    {Pid, Ref} = spawn_monitor(fun() ->
        %% Built here: a copy sent to a process loses the sharing, and is 50^5 big.
        Nested = lists:foldl(fun(_, Value) -> holder(Wrap(Value)) end, leaf(), lists:seq(1, 5)),
        receive
            go -> exit({printed, beamtalk_primitive:print_string(Nested)})
        end
    end),
    persistent_term:put(?MODULE, {Counter, Pid}),
    Pid ! go,
    receive
        {'DOWN', Ref, process, Pid, Reason} ->
            ?assertMatch({printed, _}, Reason),
            {printed, Text} = Reason,
            ?assertEqual(10003, byte_size(Text)),
            ?assert(counters:get(Counter, 1) > 0)
    end.

%% Ends the print that renders too much, so that it fails instead of running on.
count_render() ->
    case persistent_term:get(?MODULE, undefined) of
        undefined ->
            ok;
        {Counter, Printer} ->
            ok = counters:add(Counter, 1, 1),
            counters:get(Counter, 1) > ?MAX_RENDERS andalso exit(Printer, too_many_renders)
    end.

assert_cuts(Term) ->
    Whole = beamtalk_primitive:print_string(Term),
    Size = byte_size(Whole),
    [
        begin
            Text = beamtalk_primitive:print_string(Term, Max),
            case Size =< Max of
                true ->
                    ?assertEqual(Whole, Text);
                false ->
                    ?assert(byte_size(Text) > Max),
                    ?assertEqual(binary:part(Whole, 0, Max), binary:part(Text, 0, Max))
            end
        end
     || Max <- lists:seq(0, Size + 1)
    ].

%% Every container, in each other and holding values, strings with characters of
%% two bytes, and Dictionary keys that print alike or start alike.
terms() ->
    Flat = [
        [],
        [1, string("aéé"), foo],
        [1, 2 | string("é")],
        {ok, string("éa")},
        set([1, 2, 3]),
        beamtalk_array:from_list([1, leaf(), nil]),
        #{},
        #{1 => a, 10 => b, 12 => string("é"), 2 => c},
        #{string("k") => 2, <<"k">> => 1, string("kk") => 0},
        #{string("k") => string("éb"), <<"k">> => string("éa")},
        #{[1, 2] => x, [1] => y, holder(1) => z},
        holder(string("ééé")),
        result(true, string("éé")),
        result(false, [1, holder(2)]),
        result(false, holder(1)),
        bag([holder(1)]),
        bag([string("é"), 1, {a, b}]),
        leaf()
    ],
    Flat ++
        lists:append([
            [holder(Term), [Term, 7, Term], {Term, holder([Term])}, #{b => Term, a => holder(Term)}]
         || Term <- Flat
        ]).
