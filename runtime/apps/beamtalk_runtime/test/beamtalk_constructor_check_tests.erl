%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_constructor_check_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
The development check of a constructor (ADR 0167 §4). The classes are
compiled by `beamtalk build` without `--optimize`, so these tests cover the generated code too.

They run on a node of their own. The check compares the number of ETS tables of the whole node, so
it misses a table when another process deletes one meanwhile, and names an older one when another
process creates one (its documented limits). On the node of the suite, others do both.
On this one only the tests do, so each waits until the processes it started that own a table are gone.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").

%% Called on the node of the tests.
-export([setup/0]).

-define(CLASS, 'CheckedConstructor').

setup() ->
    ok = beamtalk_test_boot:boot_real_stdlib('Collection'),
    ok = beamtalk_test_class:ensure_fixture_loaded(
        'CheckedDefaultValue', 'bt@checked_default_value'
    ),
    ok = beamtalk_test_class:ensure_fixture_loaded('CheckedItems', 'bt@checked_items'),
    ok = beamtalk_test_class:ensure_fixture_loaded('CheckedStartLink', 'bt@checked_start_link'),
    ok = beamtalk_test_class:ensure_fixture_loaded(?CLASS, 'bt@checked_constructor').

%% The warnings of the check logged by `Fun`, which runs in a process of its own: what it
%% creates ends with that process.
warnings(Fun) ->
    beamtalk_test_log:with_capture(warning, fun() ->
        {Pid, Ref} = spawn_monitor(fun() ->
            _ = Fun(),
            ok
        end),
        receive
            {'DOWN', Ref, process, Pid, Reason} -> ?assertEqual(normal, Reason)
        end,
        [
            {Class, Selector, [Kind || {Kind, _} <- Left], message(Event)}
         || #{meta := #{class := Class, selector := Selector, left := Left}} = Event <-
                beamtalk_test_log:drain()
        ]
    end).

message(#{msg := {Format, Args}}) ->
    unicode:characters_to_binary(io_lib:format(Format, Args)).

%% What `check/4` logs for the constructor `new:` that did `Create`.
checked(Create) ->
    checked('new:', Create).

checked(Selector, Create) ->
    warnings(fun() ->
        Before = beamtalk_constructor_check:snapshot(Selector),
        Answer = Create(),
        beamtalk_constructor_check:check(?CLASS, Selector, Before, Answer)
    end).

send(Class, Selector, Args) ->
    beamtalk_class_dispatch:class_send(
        Class, Selector, Args
    ).

check_test_() ->
    {setup, fun start_node/0, fun peer:stop/1, fun(Peer) ->
        [
            {Title, fun() -> peer:call(Peer, erlang, apply, [Test, []]) end}
         || {Title, Test} <- tests()
        ]
    end}.

start_node() ->
    {ok, Peer, _Node} = peer:start_link(#{
        connection => standard_io, args => ["-pa" | code:get_path()]
    }),
    ok = peer:call(Peer, ?MODULE, setup, [], 60000),
    Peer.

tests() ->
    [
        {"nothing is logged for a constructor that leaves nothing", fun() ->
            ?assertEqual([], checked(fun() -> make_ref() end)),
            ?assertEqual([], warnings(fun() -> send(?CLASS, new, []) end)),
            ?assertEqual([], warnings(fun() -> send(?CLASS, 'new:', [[1, 2]]) end))
        end},
        {"a linked process", fun() ->
            ?assertMatch(
                [{?CLASS, 'new:', [link], _}],
                checked(fun start_linked/0)
            )
        end},
        {"a port", fun() ->
            ?assertMatch(
                [{?CLASS, 'new:', [link], _}], checked(fun() -> {ok, _} = gen_udp:open(0) end)
            )
        end},
        {"a monitor", fun() ->
            ?assertMatch(
                [{?CLASS, 'new:', [monitor], _}],
                checked(fun() -> erlang:monitor(process, whereis(kernel_sup)) end)
            )
        end},
        {"an ETS table, named in the message with the class and selector", fun() ->
            [{?CLASS, 'new:', [table], Message}] = checked(fun() -> ets:new(left_here, []) end),
            [
                ?assertNotEqual({Part, nomatch}, {Part, binary:match(Message, Part)})
             || Part <- [<<"CheckedConstructor class >> new:">>, <<"ETS table left_here">>]
            ]
        end},
        {"what the caller had before is not reported", fun() ->
            ?assertEqual(
                [],
                warnings(fun() ->
                    _ = ets:new(before, []),
                    _ = erlang:monitor(process, whereis(kernel_sup)),
                    beamtalk_constructor_check:check(
                        ?CLASS, new, beamtalk_constructor_check:snapshot(), nil
                    )
                end)
            )
        end},
        {"a constructor that leaves a table is caught, however it is sent", fun() ->
            Items = send('CheckedItems', new, []),
            [
                ?assertMatch([{?CLASS, 'new:', [table], _}], warnings(Send))
             || Send <- [
                    fun() -> send(?CLASS, 'new:', [Items]) end,
                    fun() ->
                        'bt@checked_constructor':'class_new:'(undefined, Items)
                    end
                ]
            ]
        end},
        {"a Value whose field default creates a table is caught", fun() ->
            ?assertMatch(
                [{'CheckedDefaultValue', new, [table], _}],
                warnings(fun() -> send('CheckedDefaultValue', new, []) end)
            )
        end},
        {"a process that a startLink answers is meant to be linked", fun() ->
            Answers = [
                fun(Pid) -> Pid end,
                fun(Pid) -> {ok, Pid} end,
                fun(Pid) -> #beamtalk_object{class = 'Counter', class_mod = counter, pid = Pid} end,
                fun(Pid) ->
                    Name = beamtalk_test_unique:atom("checked_named_actor"),
                    true = register(Name, Pid),
                    #beamtalk_object{
                        class = 'Counter',
                        class_mod = counter,
                        pid = {registered, Name}
                    }
                end,
                fun(Pid) -> {beamtalk_supervisor, 'Tree', tree, Pid} end,
                fun(Pid) ->
                    beamtalk_result:from_tagged_tuple(
                        {ok, {beamtalk_supervisor, 'Tree', tree, Pid}}
                    )
                end
            ],
            [
                begin
                    Create = fun() -> Answer(start_linked()) end,
                    ?assertEqual([], checked(Selector, Create)),
                    ?assertMatch([{?CLASS, 'new:', [link], _}], checked('new:', Create))
                end
             || Selector <- [startLink, 'startLink:'], Answer <- Answers
            ],
            ?assertMatch(
                [{?CLASS, startLink, [link], _}],
                checked(startLink, fun() ->
                    _ = start_linked(),
                    nil
                end)
            ),
            ?assertEqual([], warnings(fun() -> stop(send('CheckedStartLink', startLink, [])) end))
        end},
        {"a table that the caller of a startLink owns is not the new process's", fun() ->
            StartOwner = fun() ->
                Caller = self(),
                Pid = spawn_link(fun() ->
                    _ = ets:new(of_the_new_process, []),
                    Caller ! {ready, self()},
                    receive
                        never -> ok
                    end
                end),
                receive
                    {ready, Pid} -> Pid
                end
            end,
            ?assertEqual(
                [],
                warnings(fun() ->
                    _ = ets:new(of_the_caller, []),
                    Before = beamtalk_constructor_check:snapshot(startLink),
                    Pid = StartOwner(),
                    ok = beamtalk_constructor_check:check(?CLASS, startLink, Before, Pid),
                    stop(Pid)
                end)
            ),
            %% The generated code tells the check which constructor it is.
            ?assertMatch(
                [{'CheckedStartLink', 'startLink:', [table], <<_/binary>>}],
                [
                    Warning
                 || {_, _, _, Message} = Warning <- warnings(fun() ->
                        _ = ets:new(of_the_caller, []),
                        stop(send('CheckedStartLink', 'startLink:', [t]))
                    end),
                    binary:match(Message, <<"of_the_caller">>) =:= nomatch
                ]
            )
        end},
        {"a startLink: that leaves a table besides the process is caught", fun() ->
            ?assertMatch(
                [{'CheckedStartLink', 'startLink:', [table], _}],
                warnings(fun() -> stop(send('CheckedStartLink', 'startLink:', [t])) end)
            )
        end},
        {"each resource is reported once, by the innermost constructor that leaves it", fun() ->
            ?assertMatch(
                [
                    {'CheckedStartLink', 'startLink:', [table], _},
                    {'CheckedStartLink', new, [link], _}
                ],
                warnings(fun() ->
                    made = send('CheckedStartLink', new, []),
                    {links, Links} = process_info(self(), links),
                    [stop(Pid) || Pid <- Links]
                end)
            )
        end},
        {"another resource like a reported one is reported too", fun() ->
            Monitor = fun() ->
                Before = beamtalk_constructor_check:snapshot(),
                _ = erlang:monitor(process, whereis(kernel_sup)),
                beamtalk_constructor_check:check(?CLASS, new, Before, nil)
            end,
            ?assertMatch(
                [{?CLASS, new, [monitor], _}, {?CLASS, new, [monitor], _}],
                warnings(fun() -> [Monitor(), Monitor()] end)
            )
        end},
        %% White-box: reads what the check remembers, which must not grow in a process that lives long.
        {"what is gone is not remembered, and a reported table is not reported again", fun() ->
            Leave = fun(Name) ->
                Before = beamtalk_constructor_check:snapshot(),
                Table = ets:new(Name, []),
                Pid = start_linked(),
                ok = beamtalk_constructor_check:check(?CLASS, new, Before, nil),
                {Table, Pid}
            end,
            Test = self(),
            Warnings = warnings(fun() ->
                {First, Pid} = Leave(first),
                true = ets:delete(First),
                stop(Pid),
                {Second, _} = Leave(second),
                _ = Leave(third),
                Test ! {remembered, Second, get('$beamtalk_constructor_reported')}
            end),
            ?assertMatch(
                [
                    {?CLASS, new, [link, table], _},
                    {?CLASS, new, [link, table], _},
                    {?CLASS, new, [link, table], _}
                ],
                Warnings
            ),
            receive
                {remembered, Second, Remembered} ->
                    ?assertEqual(4, length(Remembered)),
                    ?assert(lists:member({table, {second, Second}}, Remembered))
            after 0 -> error(not_sent)
            end
        end},
        {"a named table that is made again after a deletion is reported again", fun() ->
            Leave = fun() ->
                Before = beamtalk_constructor_check:snapshot(),
                _ = ets:new(left_named, [named_table]),
                beamtalk_constructor_check:check(?CLASS, new, Before, nil)
            end,
            ?assertMatch(
                [{?CLASS, new, [table], _}, {?CLASS, new, [table], _}],
                warnings(fun() ->
                    ok = Leave(),
                    true = ets:delete(left_named),
                    ok = Leave()
                end)
            )
        end},
        {"the check in a class that 0.11 compiled still works", fun() ->
            ?assertMatch(
                [{?CLASS, new, [table], _}],
                warnings(fun() ->
                    Before = beamtalk_constructor_check:snapshot(),
                    _ = ets:new(left_here, []),
                    beamtalk_constructor_check:check(?CLASS, new, Before)
                end)
            )
        end}
    ].

%% Waits for the end: a process that is killed may own a table, and when that one goes during the check
%% of a later test, the check misses the new table (BT-7531).
stop(Pid) ->
    beamtalk_test_proc:kill_and_wait(Pid).

%% A linked process that ends with the calling one, whose normal exit does not end it.
start_linked() ->
    Parent = self(),
    spawn_link(fun() ->
        Ref = erlang:monitor(process, Parent),
        receive
            {'DOWN', Ref, process, Parent, _} -> ok
        end
    end).
