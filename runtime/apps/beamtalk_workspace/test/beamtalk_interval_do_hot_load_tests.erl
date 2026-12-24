%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_interval_do_hot_load_tests).

-moduledoc """
BT-6689: `(a to: b) do: [...]` compiles to a counted loop that sends neither
`Integer>>to:` nor `Interval>>do:`. When one of them is hot-loaded over *after*
the call site was compiled and has run, the next execution must run the new one.

Each case compiles a changed copy of the real stdlib source and loads it over
the stdlib module, runs call sites compiled before that, and puts the original
module back.

BT-6656: the same for the walks of a Set and a Bag that stand in for their `do:`,
and BT-7064 for that of a Queue.
""".

-include_lib("eunit/include/eunit.hrl").

-export([changed_stdlib/3]).

-define(SITE, 'bt@bt6689_pkg@bt6689_site').
-define(SITE_SOURCE, <<
    "Object subclass: Bt6689Site\n"
    "\n"
    "  inPlace: n =>\n"
    "    seen := #()\n"
    "    (1 to: n) do: [:i | seen := seen add: i]\n"
    "    seen\n"
    "\n"
    "  byStep: n =>\n"
    "    seen := #()\n"
    "    (1 to: n by: 1) do: [:i | seen := seen add: i]\n"
    "    seen\n"
    "\n"
    "  held: n =>\n"
    "    seen := #()\n"
    "    interval := 1 to: n\n"
    "    interval do: [:i | seen := seen add: i]\n"
    "    seen\n"
    "\n"
    "  set: n =>\n"
    "    seen := #()\n"
    "    (Set withAll: #(1, 2, n)) do: [:i | seen := seen add: i]\n"
    "    seen\n"
    "\n"
    "  bag: n =>\n"
    "    seen := #()\n"
    "    (Bag withAll: #(1, 1, n)) do: [:i | seen := seen add: i]\n"
    "    seen\n"
    "\n"
    "  queue: n =>\n"
    "    seen := #()\n"
    "    (Queue withAll: #(1, 2, n)) do: [:i | seen := seen add: i]\n"
    "    seen\n"
    "\n"
    "  setInject: n =>\n"
    "    (Set withAll: #(1, 2, n)) inject: #() into: [:seen :i | seen add: i]\n"
    "\n"
    "  bagInject: n =>\n"
    "    (Bag withAll: #(1, 1, n)) inject: #() into: [:seen :i | seen add: i]\n"
    "\n"
    "  intervalInject: n =>\n"
    "    (1 to: n) inject: #() into: [:seen :i | seen add: i]\n"
    "\n"
    "  queueInject: n =>\n"
    "    (Queue withAll: #(1, 2, n)) inject: #() into: [:seen :i | seen add: i]\n"
>>).

setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Interval'),
    {ok, Result} = beamtalk_compiler:compile(
        ?SITE_SOURCE, #{module_name => atom_to_binary(?SITE)}
    ),
    {ok, ?SITE, Binary} = beamtalk_compiler:compile_core_erlang(maps:get(core_erlang, Result)),
    {module, ?SITE} = code:load_binary(?SITE, "bt6689_site.beam", Binary),
    ok = beamtalk_test_boot:wait_for_class('Bt6689Site', 50),
    ok = beamtalk_test_boot:wait_for_class('Set', 50),
    ok = beamtalk_test_boot:wait_for_class('Bag', 50),
    ok = beamtalk_test_boot:wait_for_class('Queue', 50),
    clear_flag().

%% Nothing lowers the flag at run time, so a case that raised it would leave the
%% rest of the node on the ordinary sends.
teardown(_) ->
    clear_flag().

clear_flag() ->
    lists:foreach(
        fun(Family) -> persistent_term:erase(beamtalk_inlined_method:flag_key(Family)) end,
        [interval_do, interval_walk, set_walk, bag_walk, queue_walk]
    ).

hot_load_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        {"Interval>>do: replaced", fun interval_do_replaced/0},
        {"Integer>>to: replaced", fun integer_to_replaced/0},
        {"Integer>>to:by: replaced", fun integer_to_by_replaced/0},
        {"Set>>do: replaced", fun set_do_replaced/0},
        {"Bag>>do: replaced", fun bag_do_replaced/0},
        {"Queue>>do: replaced", fun queue_do_replaced/0},
        {"Queue>>asList replaced", fun queue_as_list_replaced/0},
        {"Interval reloaded unchanged", fun interval_reloaded_unchanged/0}
    ]}.

interval_do_replaced() ->
    ?assertEqual([1, 2, 3], site('inPlace:')),
    with_stdlib_change(
        "interval",
        <<"self.from runToBy: self.to step: self.step do: block">>,
        <<"self.to runToBy: self.from step: self.step negated do: block">>,
        fun() ->
            [
                ?assertEqual({S, [3, 2, 1]}, {S, site(S)})
             || S <- ['inPlace:', 'byStep:', 'held:', 'intervalInject:']
            ]
        end
    ),
    [?assertEqual({S, [1, 2, 3]}, {S, site(S)}) || S <- ['inPlace:', 'byStep:', 'held:']].

integer_to_replaced() ->
    ?assertEqual([1, 2, 3], site('inPlace:')),
    with_stdlib_change(
        "integer",
        <<"Interval new: #{#from => self, #to => stop, #step => 1}">>,
        <<"Interval new: #{#from => self, #to => stop * 2, #step => 1}">>,
        fun() ->
            [?assertEqual({S, [1, 2, 3, 4, 5, 6]}, {S, site(S)}) || S <- ['inPlace:', 'held:']]
        end
    ).

integer_to_by_replaced() ->
    ?assertEqual([1, 2, 3], site('byStep:')),
    with_stdlib_change(
        "integer",
        <<"Interval new: #{#from => self, #to => stop, #step => step}">>,
        <<"Interval new: #{#from => self, #to => stop, #step => step + 1}">>,
        fun() -> ?assertEqual([1, 3], site('byStep:')) end
    ).

set_do_replaced() ->
    ?assertEqual([1, 2, 3], site('set:')),
    with_stdlib_change(
        "set",
        <<"do: block :: Block(E, Object) -> Nil => @primitive">>,
        <<"do: block :: Block(E, Object) -> Nil => self asList reversed do: block">>,
        fun() ->
            [?assertEqual({S, [3, 2, 1]}, {S, site(S)}) || S <- ['set:', 'setInject:']]
        end
    ).

bag_do_replaced() ->
    ?assertEqual([1, 1, 3], site('bag:')),
    with_stdlib_change(
        "bag",
        <<"count timesRepeat: [block value: elem]">>,
        <<"block value: elem">>,
        fun() -> [?assertEqual({S, [1, 3]}, {S, site(S)}) || S <- ['bag:', 'bagInject:']] end
    ).

%% BT-7064
queue_do_replaced() ->
    queue_replaced(<<"self asList do: block">>, <<"self asList reversed do: block">>, [3, 2, 1]).

%% `Queue>>do:` goes through `asList`, so replacing that changes it too.
queue_as_list_replaced() ->
    queue_replaced(<<"asList -> List(E) => self delegate">>, <<"asList -> List(E) => #(9)">>, [9]).

queue_replaced(From, To, Expected) ->
    Sites = ['queue:', 'queueInject:'],
    [?assertEqual({S, [1, 2, 3]}, {S, site(S)}) || S <- Sites],
    with_stdlib_change("queue", From, To, fun() ->
        [?assertEqual({S, Expected}, {S, site(S)}) || S <- Sites]
    end).

%% Loading the same source again keeps the counted loop.
interval_reloaded_unchanged() ->
    with_stdlib_change("interval", <<"=>">>, <<"=>">>, fun() ->
        ?assertNot(beamtalk_inlined_method:is_replaced(interval_do)),
        ?assertEqual([1, 2, 3], site('inPlace:'))
    end).

site(Selector) ->
    beamtalk_message_dispatch:send(?SITE:new(), Selector, [3]).

%% Run `Fun` with the stdlib class in `Name`.bt loaded from its source with
%% `From` replaced by `To`, then load the original module again.
with_stdlib_change(Name, From, To, Fun) ->
    {Module, Path, Original, Binary, _Classes} = changed_stdlib(Name, From, To),
    try
        load(Module, Path, Binary),
        Fun()
    after
        load(Module, Path, Original)
    end.

%% The stdlib class in `Name`.bt compiled from its source with `From` replaced by
%% `To`, next to the module that is installed.
changed_stdlib(Name, From, To) ->
    Module = list_to_atom("bt@stdlib@" ++ Name),
    {Module, Original, Path} = code:get_object_code(Module),
    {ok, Source} = file:read_file(
        filename:join([beamtalk_test_corpus:project_root(), "stdlib", "src", Name ++ ".bt"])
    ),
    Changed = binary:replace(Source, From, To),
    ?assert(From =:= To orelse Changed =/= Source),
    {ok, Binary, Classes, Module} = beamtalk_repl_compiler:compile_file(
        binary_to_list(Changed), "stdlib/src/" ++ Name ++ ".bt", true, atom_to_binary(Module)
    ),
    {Module, Path, Original, Binary, Classes}.

load(Module, Path, Binary) ->
    _ = code:purge(Module),
    {module, Module} = code:load_binary(Module, Path, Binary).
