%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_lent_names_tests).

-moduledoc """
EUnit tests for `beamtalk_workspace_lent_names` (BT-7371): the objects that the IDE
lends to its agent.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-define(LENT, beamtalk_workspace_lent_names).

lent_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun a_name_gives_its_value/0,
        fun a_name_goes_with_its_owner/0,
        fun an_owner_that_has_ended_keeps_nothing/0,
        fun one_owner_does_not_take_what_another_has/0,
        fun the_oldest_goes_first/0,
        fun all_are_lent_or_none/0,
        fun a_secret_field_is_not_lent/0,
        fun names_are_found_by_the_resolver_and_listed_nowhere/0,
        fun a_binding_cannot_take_a_name_over/0,
        fun the_table_can_not_be_read_from_outside/0,
        fun without_the_server_all_are_gone/0
    ]}.

setup() ->
    ok = beamtalk_test_proc:stop_registered(?LENT),
    {ok, _} = ?LENT:start_link(),
    ok.

cleanup(_) ->
    beamtalk_test_proc:stop_registered(?LENT).

%% A name of the form that the IDE makes. `N` has two digits.
name(N) ->
    iolist_to_binary(io_lib:format("asked_k7q2m9x4ab~2..0b", [N])).

atom(N) ->
    binary_to_atom(name(N)).

a_name_gives_its_value() ->
    ok = ?LENT:lend(self(), [{name(1), #{a => 1}}, {name(2), nil}]),
    ?assertEqual({ok, #{a => 1}}, ?LENT:lookup(atom(1))),
    ?assertEqual({ok, nil}, ?LENT:lookup(atom(2))),
    ?assertEqual(gone, ?LENT:lookup(atom(3))),
    ?assertEqual(error, ?LENT:lookup(counter)),
    ?assertEqual(error, ?LENT:lookup(asked_k7q2)).

a_name_goes_with_its_owner() ->
    Owner = beamtalk_test_proc:spawn_idle(),
    ok = ?LENT:lend(Owner, [{name(1), one}]),
    ok = ?LENT:lend(self(), [{name(2), two}]),
    beamtalk_test_proc:kill_and_wait(Owner),
    beamtalk_test_wait:until(fun() -> ?LENT:lookup(atom(1)) =:= gone end),
    ?assertEqual({ok, two}, ?LENT:lookup(atom(2))).

an_owner_that_has_ended_keeps_nothing() ->
    ok = ?LENT:lend(beamtalk_test_proc:dead_pid(), [{name(1), one}]),
    beamtalk_test_wait:until(fun() -> ?LENT:lookup(atom(1)) =:= gone end).

one_owner_does_not_take_what_another_has() ->
    Owner = beamtalk_test_proc:spawn_idle(),
    ok = ?LENT:lend(Owner, [{name(1), one}]),
    ?assertMatch(
        {error, #beamtalk_error{kind = not_lent}},
        ?LENT:lend(self(), [{name(2), two}, {name(1), other}])
    ),
    ?assertEqual({ok, one}, ?LENT:lookup(atom(1))),
    ?assertEqual(gone, ?LENT:lookup(atom(2))),
    beamtalk_test_proc:kill_and_wait(Owner).

the_oldest_goes_first() ->
    [ok = ?LENT:lend(self(), [{name(N), N}]) || N <- lists:seq(1, 20)],
    %% One that is lent again is the newest.
    ok = ?LENT:lend(self(), [{name(1), again}]),
    ok = ?LENT:lend(self(), [{name(21), 21}]),
    ?assertEqual({ok, again}, ?LENT:lookup(atom(1))),
    ?assertEqual(gone, ?LENT:lookup(atom(2))),
    ?assertEqual({ok, 3}, ?LENT:lookup(atom(3))),
    ?assertEqual({ok, 21}, ?LENT:lookup(atom(21))).

all_are_lent_or_none() ->
    ?assertMatch(
        {error, #beamtalk_error{kind = not_lent}},
        ?LENT:lend(self(), [{name(1), one}, {<<"counter">>, two}])
    ),
    ?assertMatch(
        {error, #beamtalk_error{}}, ?LENT:lend(self(), [{<<(name(1))/binary, "\n">>, one}])
    ),
    ?assertEqual(gone, ?LENT:lookup(atom(1))).

%% A value whose class is not known has all of its fields hidden.
a_secret_field_is_not_lent() ->
    Value = #{'$beamtalk_class' => 'NoSuchClassLent', key => <<"s3cret">>},
    ok = ?LENT:lend(self(), [{name(1), [Value]}]),
    ?assertEqual({ok, [Value#{key := ?BT_REDACTED}]}, ?LENT:lookup(atom(1))),
    ?assertMatch(
        {error, #beamtalk_error{kind = not_lent}},
        ?LENT:lend(self(), [{name(2), two}, {name(3), ?BT_REDACTED}])
    ),
    ?assertEqual(gone, ?LENT:lookup(atom(2))),
    %% A long list is lent whole.
    Long = lists:seq(1, 1_100_000),
    ok = ?LENT:lend(self(), [{name(4), Long}]),
    ?assertEqual({ok, Long}, ?LENT:lookup(atom(4))).

names_are_found_by_the_resolver_and_listed_nowhere() ->
    Resolve = fun beamtalk_workspace_interface_primitives:resolve_name/2,
    ok = ?LENT:lend(self(), [{name(1), one}]),
    ?assertEqual(one, Resolve(#{}, atom(1))),
    ?assertEqual(mine, Resolve(#{atom(1) => mine}, atom(1))),
    ?assertNot(
        is_map_key(atom(1), beamtalk_workspace_interface_primitives:get_session_bindings())
    ),
    ?assertBtError(undefined_variable, Resolve(#{}, atom(2))),
    Text = beamtalk_error:format(?LENT:gone_error(atom(2))),
    ?assertMatch({_, _}, binary:match(iolist_to_binary(Text), <<"has taken it back">>)).

a_binding_cannot_take_a_name_over() ->
    ok = ?LENT:lend(self(), [{name(1), one}]),
    nil = beamtalk_workspace_interface_primitives:bind(other, atom(1)),
    ?assertEqual(one, beamtalk_workspace_interface_primitives:resolve_name(#{}, atom(1))),
    nil = beamtalk_workspace_interface_primitives:unbind(atom(1)).

the_table_can_not_be_read_from_outside() ->
    ok = ?LENT:lend(self(), [{name(1), one}]),
    [Table] = [T || T <- ets:all(), ets:info(T, name) =:= ?LENT],
    ?assertEqual(private, ets:info(Table, protection)).

without_the_server_all_are_gone() ->
    ok = ?LENT:lend(self(), [{name(1), one}]),
    ok = beamtalk_test_proc:stop_registered(?LENT),
    ?assertEqual(gone, ?LENT:lookup(atom(1))),
    ?assertMatch(
        {error, #beamtalk_error{kind = not_lent}}, ?LENT:lend(self(), [{name(1), one}])
    ).

busy_error_test() ->
    Text = beamtalk_error:format(?LENT:busy_error(atom(1))),
    ?assertMatch({_, _}, binary:match(iolist_to_binary(Text), <<"Try again">>)).

%% The compiler has to know them as variables, also one that is gone.
mentioned_test() ->
    One = name(1),
    Source = <<"x := ", One/binary, " foo: [", One/binary, "] bar: asked_k7 baz: my", One/binary>>,
    ?assertEqual([One], ?LENT:mentioned(Source)),
    ?assertEqual([], ?LENT:mentioned(<<"counter increment. \"é\" size"/utf8>>)),
    ?assertEqual([One, <<"y">>], beamtalk_repl_compiler:known_vars(Source, #{y => 1})).
