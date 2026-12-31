%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_running_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
EUnit tests for `beamtalk_workspace_running` (BT-7572): the rows of what runs, whose child
each is, and what needs a look.

This module is also the callback module of the actors and of the supervisors.
""".

-behaviour(gen_server).

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-export([init/1, handle_call/3, handle_cast/2, start_actor/2, start_foreign/1]).

-define(ACTOR, 'Bt7572Worker').
-define(SUPERVISOR, 'Bt7572Shop').

%% White-box: plants the `'$beamtalk_actor'` process-dictionary marker of a compiled actor.
init({actor, Class}) ->
    erlang:put('$beamtalk_actor', Class),
    {ok, #{}};
init({supervisor, Children}) ->
    {ok, {#{intensity => 100, period => 1}, Children}};
init(foreign) ->
    {ok, #{}}.

handle_call(spawn_one, _From, State) ->
    {reply, start_actor([], ?ACTOR), State};
%% As the generated `handle_call` of an actor does.
handle_call({wait_in, Parent}, From, State) ->
    ok = beamtalk_actor:install_call_from(From),
    Parent ! {in, self()},
    receive
        go_on -> ok
    end,
    false = beamtalk_actor:uninstall_call_from(),
    {reply, ok, State}.

handle_cast({wait_in, Parent}, State) ->
    Parent ! {in, self()},
    receive
        go_on -> {noreply, State}
    end;
handle_cast({work, Parent}, State) ->
    _ = lists:foldl(fun(N, Sum) -> N + Sum end, 0, lists:seq(1, 2000000)),
    Parent ! {worked, self()},
    {noreply, State};
handle_cast(nothing, State) ->
    {noreply, State}.

start_actor([], Class) ->
    gen_server:start_link(?MODULE, {actor, Class}, []);
start_actor(Name, Class) ->
    gen_server:start_link({local, Name}, ?MODULE, {actor, Class}, []).

start_foreign(Name) ->
    gen_server:start_link({local, Name}, ?MODULE, foreign, []).

child(Id) -> #{id => Id, start => {?MODULE, start_actor, [[], ?ACTOR]}}.

with_supervisor(Children, Fun) ->
    beamtalk_class_metadata:new(),
    beamtalk_test_class_row:insert(?SUPERVISOR, ?MODULE, undefined, 'Supervisor', undefined),
    {ok, Sup} = supervisor:start_link(?MODULE, {supervisor, Children}),
    try
        Fun(Sup)
    after
        beamtalk_test_proc:shutdown(Sup),
        beamtalk_test_class_row:delete(?SUPERVISOR)
    end.

with_actor(Fun) ->
    {ok, Pid} = start_actor([], ?ACTOR),
    try
        Fun(Pid)
    after
        beamtalk_test_proc:kill_and_wait(Pid)
    end.

row(Pid, #{rows := Rows}) ->
    case [Row || #{pid := P} = Row <- Rows, P =:= Pid] of
        [Row] -> Row;
        [] -> none
    end.

text(Pid) -> list_to_binary(pid_to_list(Pid)).

children_have_their_supervisor_test() ->
    Name = beamtalk_test_unique:atom("bt7572_named"),
    Foreign = beamtalk_test_unique:atom("bt7572_foreign"),
    Inner = #{
        id => inner,
        type => supervisor,
        start => {supervisor, start_link, [?MODULE, {supervisor, [child(deep)]}]}
    },
    Children = [
        child(one),
        #{id => named, start => {?MODULE, start_actor, [Name, ?ACTOR]}},
        #{id => foreign, start => {?MODULE, start_foreign, [Foreign]}},
        Inner
    ],
    with_supervisor(Children, fun(Sup) ->
        Pids = #{Id => Pid || {Id, Pid, _, _} <- supervisor:which_children(Sup)},
        #{one := One, named := Named, foreign := Other, inner := InnerSup} = Pids,
        [{deep, Deep, _, _}] = supervisor:which_children(InnerSup),
        Running = beamtalk_workspace_running:read(default),
        SupText = text(Sup),
        ?assertMatch(
            #{kind := supervisor, class := ?SUPERVISOR, parent := null, name := null},
            row(Sup, Running)
        ),
        ?assertMatch(
            #{kind := actor, class := ?ACTOR, parent := SupText, name := null, waits := false},
            row(One, Running)
        ),
        NameText = atom_to_binary(Name),
        ?assertMatch(#{kind := actor, name := NameText}, row(Named, Running)),
        ?assertMatch(
            #{kind := process, class := null, module := ?MODULE, parent := SupText},
            row(Other, Running)
        ),
        InnerText = text(InnerSup),
        ?assertMatch(#{kind := supervisor, parent := SupText}, row(InnerSup, Running)),
        ?assertMatch(#{kind := actor, parent := InnerText}, row(Deep, Running))
    end).

%% Neither one started by hand nor one that an actor started has a supervisor.
others_have_none_test() ->
    with_supervisor([child(one)], fun(Sup) ->
        [{one, One, _, _}] = supervisor:which_children(Sup),
        {ok, Started} = gen_server:call(One, spawn_one),
        with_actor(fun(Alone) ->
            Running = beamtalk_workspace_running:read(default),
            ?assertMatch(#{kind := actor, parent := null}, row(Started, Running)),
            ?assertMatch(#{kind := actor, parent := null}, row(Alone, Running))
        end)
    end).

%% A supervisor in the middle of something, such as a slow start of a child, answers nobody.
a_supervisor_is_not_asked_test() ->
    with_supervisor([child(one)], fun(Sup) ->
        [{one, One, _, _}] = supervisor:which_children(Sup),
        ok = sys:suspend(Sup),
        try
            SupText = text(Sup),
            ?assertMatch(
                #{parent := SupText}, row(One, beamtalk_workspace_running:read(default))
            )
        after
            ok = sys:resume(Sup)
        end
    end).

messages_that_wait_need_a_look_test() ->
    with_actor(fun(Busy) ->
        with_actor(fun(Idle) ->
            ok = gen_server:cast(Busy, {wait_in, self()}),
            ?awaitMessage({in, Busy}),
            BusyText = text(Busy),
            %% It does something, and nobody waits for it.
            Alone = beamtalk_workspace_running:read(default),
            ?assertMatch(#{waits := false, doing := <<_/binary>>}, row(Busy, Alone)),
            ?assertNot(lists:member(BusyText, maps:get(look, Alone))),

            [ok = gen_server:cast(Busy, nothing) || _ <- [1, 2, 3]],
            Running = beamtalk_workspace_running:read(default),
            ?assertMatch(#{waits := true, queue_depth := 3}, row(Busy, Running)),
            ?assertMatch(#{waits := false, queue_depth := 0, doing := null}, row(Idle, Running)),
            ?assert(lists:member(BusyText, maps:get(look, Running))),
            ?assertNot(lists:member(text(Idle), maps:get(look, Running))),
            Busy ! go_on
        end)
    end).

the_five_largest_use_the_most_memory_test() ->
    with_actor(fun(Pid) ->
        #{actors := Count, memory := Memory, most_memory := Most} =
            Running = beamtalk_workspace_running:read(default),
        Own = [Row || #{kind := actor} = Row <- maps:get(rows, Running)],
        ?assertEqual(Count, length(Own)),
        ?assertEqual(Memory, lists:sum([M || #{memory := M} <- Own])),
        #{memory := Bytes} = row(Pid, Running),
        ?assert(Bytes > 0),
        ?assertEqual(min(5, Count), length(Most)),
        Of = #{Text => M || #{pid_text := Text, memory := M} <- Own},
        Sizes = [maps:get(Text, Of) || Text <- Most],
        ?assertEqual(lists:sublist(lists:reverse(lists:sort(maps:values(Of))), 5), Sizes)
    end).

%% What the runtime starts is in the wider scope only, and never in the numbers.
the_system_scope_has_the_runtime_too_test() ->
    Class = 'Bt7572System',
    beamtalk_test_fake_native:with_system_native([Class], fun(Pid) ->
        Sup = whereis(beamtalk_workspace_sup),
        Default = beamtalk_workspace_running:read(default),
        ?assertEqual(none, row(Pid, Default)),
        ?assertEqual(none, row(Sup, Default)),
        System = beamtalk_workspace_running:read(system),
        SupText = text(Sup),
        ?assertMatch(
            #{kind := actor, class := Class, system := true, parent := SupText},
            row(Pid, System)
        ),
        ?assertMatch(
            #{kind := supervisor, class := null, name := <<"beamtalk_workspace_sup">>},
            row(Sup, System)
        ),
        ?assertEqual(maps:get(actors, Default), maps:get(actors, System)),
        ?assertNot(lists:member(text(Pid), maps:get(most_memory, System)))
    end).

%% White-box: moves the times in the opaque `seen` back, instead of waiting that long.
ago(Ms, #{seen := #{calls := Calls, work := #{at := At} = Work} = Seen}) ->
    Seen#{
        calls := #{Pid => Call#{since := Since - Ms} || Pid := #{since := Since} = Call <- Calls},
        work := Work#{at := At - Ms}
    }.

how_long_a_call_takes_is_known_from_two_readings_test() ->
    with_actor(fun(Actor) ->
        Ask = fun() -> gen_server:send_request(Actor, {wait_in, self()}) end,
        First = Ask(),
        ?awaitMessage({in, Actor}),
        One = beamtalk_workspace_running:read(default),
        ?assertMatch(#{for_ms := 0, at_least := true, long := false}, row(Actor, One)),
        Two = beamtalk_workspace_running:read(default, ago(3000, One)),
        ?assertMatch(#{for_ms := For, long := false} when For >= 3000, row(Actor, Two)),
        ?assertNot(lists:member(text(Actor), maps:get(look, Two))),
        Three = beamtalk_workspace_running:read(default, ago(3000, Two)),
        #{for_ms := Long} = Row = row(Actor, Three),
        ?assert(Long >= 6000),
        %% It needs a look although nothing waits for it.
        ?assertMatch(#{at_least := true, long := true, waits := false}, Row),
        ?assert(lists:member(text(Actor), maps:get(look, Three))),

        %% The next call begins anew, in the same method.
        Actor ! go_on,
        {reply, ok} = gen_server:receive_response(First, 5000),
        Second = Ask(),
        ?awaitMessage({in, Actor}),
        Four = beamtalk_workspace_running:read(default, ago(3000, Three)),
        ?assertMatch(#{for_ms := 0, at_least := false, long := false}, row(Actor, Four)),
        Actor ! go_on,
        {reply, ok} = gen_server:receive_response(Second, 5000),
        Idle = beamtalk_workspace_running:read(default, ago(3000, Four)),
        ?assertMatch(#{for_ms := null, long := false}, row(Actor, Idle))
    end).

%% Nobody waits for the answer of a cast, so that alone never needs a look.
a_cast_is_the_same_while_nothing_runs_test() ->
    with_actor(fun(Actor) ->
        Wait = fun() ->
            ok = gen_server:cast(Actor, {wait_in, self()}),
            ?awaitMessage({in, Actor})
        end,
        Wait(),
        One = beamtalk_workspace_running:read(default),
        Two = beamtalk_workspace_running:read(default, ago(60000, One)),
        ?assertMatch(#{for_ms := For, long := false} when For >= 60000, row(Actor, Two)),
        ?assertNot(lists:member(text(Actor), maps:get(look, Two))),
        %% A message that arrives isn't work.
        [ok = gen_server:cast(Actor, nothing) || _ <- [1, 2, 3]],
        Three = beamtalk_workspace_running:read(default, Seen = ago(1000, Two)),
        ?assertMatch(#{for_ms := For, waits := true} when For >= 61000, row(Actor, Three)),
        %% The next cast stands at the same place, and is another one.
        Actor ! go_on,
        Wait(),
        ?assertMatch(#{for_ms := 0}, row(Actor, beamtalk_workspace_running:read(default, Seen)))
    end).

who_works_the_most_test() ->
    with_actor(fun(Actor) ->
        with_actor(fun(Idle) ->
            One = beamtalk_workspace_running:read(default),
            ?assertMatch(#{busiest := [], over_ms := null}, One),
            ok = gen_server:cast(Actor, {work, self()}),
            ?awaitMessage({worked, Actor}),
            Two = beamtalk_workspace_running:read(default, ago(4000, One)),
            #{busiest := Busiest, over_ms := Over} = Two,
            ?assert(Over >= 4000),
            ?assert(length(Busiest) =< 5),
            ActorText = text(Actor),
            [Percent] = [P || #{pid_text := T, percent := P} <- Busiest, T =:= ActorText],
            ?assert(Percent > 0 andalso Percent =< 100),
            ?assertEqual([], [B || #{pid_text := T} = B <- Busiest, T =:= text(Idle)]),
            %% Too soon to measure again: what was measured stays.
            ?assertMatch(
                #{busiest := Busiest, over_ms := Over},
                beamtalk_workspace_running:read(default, maps:get(seen, Two))
            ),
            %% Nobody has looked for a while.
            ?assertMatch(
                #{busiest := [], over_ms := null},
                beamtalk_workspace_running:read(default, ago(100000, Two))
            )
        end)
    end).

what_another_node_has_seen_is_of_no_use_test() ->
    with_actor(fun(_) ->
        Seen = ago(4000, beamtalk_workspace_running:read(default)),
        ?assertMatch(
            #{over_ms := null},
            beamtalk_workspace_running:read(default, Seen#{node := another})
        )
    end).
