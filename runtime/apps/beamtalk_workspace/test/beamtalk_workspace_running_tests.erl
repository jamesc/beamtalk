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
    {reply, start_actor([], ?ACTOR), State}.

handle_cast({wait_in, Parent}, State) ->
    Parent ! {in, self()},
    receive
        go_on -> {noreply, State}
    end;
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
