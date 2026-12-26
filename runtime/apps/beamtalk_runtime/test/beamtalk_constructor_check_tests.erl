%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_constructor_check_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
The development check of a constructor that runs in the caller (ADR 0167 §4). The classes are
compiled by `beamtalk build` without `--optimize`, so these tests cover the generated code too.
""".

-include_lib("eunit/include/eunit.hrl").

-define(CLASS, 'CheckedConstructor').

setup() ->
    ok = beamtalk_test_boot:boot_real_stdlib('Collection'),
    ok = beamtalk_test_class:ensure_fixture_loaded(
        'CheckedDefaultValue', 'bt@checked_default_value'
    ),
    ok = beamtalk_test_class:ensure_fixture_loaded('CheckedItems', 'bt@checked_items'),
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

%% What `check/3` logs for a constructor that did `Create`.
checked(Create) ->
    warnings(fun() ->
        Before = beamtalk_constructor_check:snapshot(),
        _ = Create(),
        beamtalk_constructor_check:check(?CLASS, 'new:', Before)
    end).

send(Class, Selector, Args) ->
    beamtalk_class_dispatch:class_send(
        Class, Selector, Args
    ).

check_test_() ->
    {setup, fun setup/0, fun(_) -> ok end, [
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
                        ?CLASS, new, beamtalk_constructor_check:snapshot()
                    )
                end)
            )
        end},
        {"a proven constructor that leaves a table is caught, however it is sent", fun() ->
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
        {"nothing is logged in a constructor owner, which keeps what it creates", fun() ->
            Class = beamtalk_test_class:start('CheckedInOwner', #{
                superclass => none,
                module => beamtalk_leaky_constructor_helper,
                class_methods => #{},
                meta => #{
                    class_method_info => #{new => #{arity => 0}},
                    defines_user_class_new0 => true,
                    direct_constructors => []
                }
            }),
            try
                Parent = self(),
                ?assertEqual(
                    [],
                    warnings(fun() ->
                        Parent ! {ran_in, beamtalk_class_dispatch:class_send(Class, new, [])}
                    end)
                ),
                {ok, Owner} = beamtalk_constructor_owner:lookup('CheckedInOwner'),
                receive
                    {ran_in, RanIn} -> ?assertEqual(Owner, RanIn)
                end
            after
                beamtalk_test_class:stop(Class)
            end
        end}
    ]}.

%% A linked process that ends with the calling one, whose normal exit does not end it.
start_linked() ->
    Parent = self(),
    spawn_link(fun() ->
        Ref = erlang:monitor(process, Parent),
        receive
            {'DOWN', Ref, process, Parent, _} -> ok
        end
    end).
