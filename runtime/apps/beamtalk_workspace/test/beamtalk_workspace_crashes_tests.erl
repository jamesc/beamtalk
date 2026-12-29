%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_crashes_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
EUnit tests for `beamtalk_workspace_crashes` (BT-7386): the list of the actors that
crashed last. What it says of one crash is in `beamtalk_actor_crash_tests`.

This module is also the callback module of the actor that crashes and of its supervisor.
""".

-behaviour(gen_server).

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

-export([init/1, handle_call/3, handle_cast/2, start_child/2]).

-define(CRASHES, beamtalk_workspace_crashes).
-define(CLASS, 'Bt7386Fuse').

%% White-box: plants the `'$beamtalk_actor'` process-dictionary marker of a compiled actor.
init({actor, Class}) ->
    erlang:put('$beamtalk_actor', Class),
    {ok, #{}};
init({supervisor, Names}) ->
    Children = [
        #{id => Name, start => {?MODULE, start_child, [Name, ?CLASS]}}
     || Name <- Names
    ],
    {ok, {#{intensity => 100, period => 1}, Children}}.

handle_call(ping, _From, State) ->
    {reply, pong, State}.

handle_cast(blow, _State) ->
    error(blown).

start_child(Name, Class) ->
    gen_server:start_link({local, Name}, ?MODULE, {actor, Class}, []).

crashes_test_() ->
    {foreach, fun setup/0, fun cleanup/1, [
        fun the_last_crash_is_first/0,
        fun a_normal_end_and_a_kill_are_not_listed/0,
        fun an_actor_started_again_is_one_entry/0,
        fun other_reasons_of_one_entry_are_counted/0,
        fun two_children_of_a_supervisor_are_two_entries/0,
        fun the_list_is_short/0,
        fun a_later_declaration_hides_the_texts_from_before/0,
        fun a_storm_is_counted_and_not_described/0,
        fun a_subscriber_is_told_and_not_flooded/0,
        fun an_ended_subscriber_is_forgotten/0,
        fun an_actor_of_the_runtime_is_not_listed/0,
        fun a_new_list_takes_the_handler_over/0,
        fun it_takes_its_handler_along/0,
        fun without_the_process_the_list_is_empty/0
    ]}.

setup() ->
    ok = beamtalk_test_class:forget_secrets(),
    ok = beamtalk_test_proc:stop_registered(?CRASHES),
    {ok, Pid} = ?CRASHES:start_link(),
    %% One of the tests kills it.
    true = unlink(Pid),
    ok.

cleanup(_) ->
    beamtalk_test_proc:stop_registered(?CRASHES).

the_last_crash_is_first() ->
    ?assertEqual(#{entries => [], left_out => 0}, ?CRASHES:list()),
    First = crash_one(),
    Second = crash_one(),
    ?assertMatch(
        [
            #{id := 2, count := 1, pids := [Second], supervised := false, name := nil},
            #{id := 1, count := 1, pids := [First], class := <<"Bt7386Fuse">>}
        ],
        entries()
    ),
    [#{at := At} | _] = entries(),
    ?assert(abs(At - erlang:system_time(millisecond)) < 5000).

a_normal_end_and_a_kill_are_not_listed() ->
    ok = gen_server:stop(actor()),
    ok = gen_server:stop(actor(), shutdown, 1000),
    ok = beamtalk_test_proc:kill_and_wait(actor()),
    ?assertEqual([], entries()).

an_actor_started_again_is_one_entry() ->
    with_supervisor([bt7386_a], fun() ->
        Pids = [crash_child(bt7386_a) || _ <- lists:seq(1, 3)],
        Shown = lists:reverse(Pids),
        ?assertMatch(
            [#{id := 3, count := 3, pids := Shown, supervised := true, name := <<"bt7386_a">>}],
            entries()
        )
    end).

other_reasons_of_one_entry_are_counted() ->
    Child = #{supervisor => bt7386_sup, name => <<"bt7386_a">>},
    Note = fun(N, Said) -> note(N, maps:merge(Child, Said)) end,
    Note(1, #{reason => <<"no file">>}),
    ?assertMatch([#{count := 1, other_reasons := 0}], entries()),
    Note(2, #{reason => <<"blown">>}),
    Note(3, #{reason => <<"blown">>}),
    ?assertMatch([#{reason := <<"blown">>, count := 3, other_reasons := 1}], entries()),
    Note(4, #{reason => <<"no file">>}),
    ?assertMatch([#{reason := <<"no file">>, count := 4, other_reasons := 1}], entries()),
    %% Of hidden ones only the kind can differ.
    Note(5, #{reason => hidden}),
    Note(6, #{reason => hidden, error => <<"TypeError">>}),
    ?assertMatch([#{reason := hidden, count := 6, other_reasons := 3}], entries()),
    [Note(N, #{reason => integer_to_binary(N)}) || N <- lists:seq(7, 40)],
    ?assertMatch([#{count := 40, other_reasons := 20}], entries()).

two_children_of_a_supervisor_are_two_entries() ->
    with_supervisor([bt7386_a, bt7386_b], fun() ->
        _ = crash_child(bt7386_a),
        _ = crash_child(bt7386_b),
        _ = crash_child(bt7386_a),
        ?assertMatch(
            [
                #{name := <<"bt7386_a">>, count := 2},
                #{name := <<"bt7386_b">>, count := 1}
            ],
            entries()
        )
    end).

the_list_is_short() ->
    [note(N) || N <- lists:seq(1, 25)],
    Entries = entries(),
    ?assertEqual(20, length(Entries)),
    ?assertMatch([#{id := 25} | _], Entries),
    ?assertMatch(#{id := 6}, lists:last(Entries)).

a_later_declaration_hides_the_texts_from_before() ->
    note(1, #{held => [{<<"value">>, <<"3">>}]}),
    ?assertMatch([#{reason := <<"blown">>, held := [_]}], entries()),
    _ = beamtalk_test_class:fixture('bt@secret_vault_actor'),
    try
        ?assertMatch([#{error := <<"Error">>, reason := hidden, held := []}], entries()),
        %% One from after it has its secrets replaced already.
        note(2, #{reason => hidden, held => [{<<"value">>, <<"3">>}]}),
        ?assertMatch([#{held := [_]}, #{held := []}], entries())
    after
        beamtalk_test_class:forget_secrets()
    end.

%% More than two seconds' worth, so that a new second in between changes nothing.
a_storm_is_counted_and_not_described() ->
    Pids = [actor() || _ <- lists:seq(1, 200)],
    Refs = [{monitor(process, Pid), Pid} || Pid <- Pids],
    [gen_server:cast(Pid, blow) || Pid <- Pids],
    [beamtalk_test_proc:await_down(Ref, Pid) || {Ref, Pid} <- Refs],
    #{entries := [#{id := Last} | _] = Entries, left_out := LeftOut} = ?CRASHES:list(),
    ?assertEqual(20, length(Entries)),
    ?assertEqual(200, Last + LeftOut),
    ?assert(LeftOut > 0).

a_subscriber_is_told_and_not_flooded() ->
    ok = ?CRASHES:subscribe(self()),
    ok = ?CRASHES:subscribe(self()),
    [note(N) || N <- lists:seq(1, 10)],
    ?awaitMessage(beamtalk_crashes_changed),
    _ = entries(),
    ?assertEqual(0, told()),
    %% The second that follows ends, and the rest is told in one message.
    ?CRASHES ! tell_again,
    _ = entries(),
    ?assertEqual(1, told()),
    ?CRASHES ! tell_again,
    _ = entries(),
    ?assertEqual(0, told()).

an_ended_subscriber_is_forgotten() ->
    Subscriber = beamtalk_test_proc:spawn_idle(),
    ok = ?CRASHES:subscribe(Subscriber),
    Watching = fun() ->
        {monitored_by, Pids} = process_info(Subscriber, monitored_by),
        lists:member(whereis(?CRASHES), Pids)
    end,
    ok = beamtalk_test_wait:until(Watching),
    ok = beamtalk_test_proc:kill_and_wait(Subscriber),
    note(1),
    ?assertMatch([_], entries()).

an_actor_of_the_runtime_is_not_listed() ->
    %% `proc_lib` notes the name of the process that starts one.
    {ok, Pid} = beamtalk_test_proc:in_fresh_process(fun() ->
        true = register(beamtalk_workspace_sup, self()),
        gen_server:start(?MODULE, {actor, ?CLASS}, [])
    end),
    _ = crash(Pid),
    ?assertEqual([], entries()).

a_new_list_takes_the_handler_over() ->
    ok = beamtalk_test_proc:kill_and_wait(whereis(?CRASHES)),
    {ok, _} = ?CRASHES:start_link(),
    Pid = crash_one(),
    ?assertMatch([#{pids := [Pid]}], entries()).

it_takes_its_handler_along() ->
    ?assertMatch({ok, _}, logger:get_handler_config(?CRASHES)),
    ok = beamtalk_test_proc:stop_registered(?CRASHES),
    ?assertMatch({error, _}, logger:get_handler_config(?CRASHES)).

without_the_process_the_list_is_empty() ->
    ok = beamtalk_test_proc:stop_registered(?CRASHES),
    ?assertEqual(#{entries => [], left_out => 0}, ?CRASHES:list()),
    ?assertEqual(ok, ?CRASHES:subscribe(self())).

%%% Helpers

entries() ->
    maps:get(entries, ?CRASHES:list()).

actor() ->
    {ok, Pid} = gen_server:start(?MODULE, {actor, ?CLASS}, []),
    Pid.

crash_one() ->
    crash(actor()).

%% The pid as the list shows it. The report is written before the process ends.
crash(Pid) ->
    MRef = monitor(process, Pid),
    gen_server:cast(Pid, blow),
    beamtalk_test_proc:await_down(MRef, Pid),
    list_to_binary(pid_to_list(Pid)).

crash_child(Name) ->
    Pid = beamtalk_test_wait:value(
        fun() ->
            case whereis(Name) of
                undefined -> none;
                Child -> {ok, Child}
            end
        end,
        2000
    ),
    pong = gen_server:call(Pid, ping),
    crash(Pid).

with_supervisor(Names, Fun) ->
    {ok, Sup} = supervisor:start_link(?MODULE, {supervisor, Names}),
    try
        Fun()
    after
        beamtalk_test_proc:stop(Sup)
    end.

%% A crash that no process had, past the limit of a second.
note(N) ->
    note(N, #{}).

note(N, Said) ->
    Crash = #{
        pid => integer_to_binary(N),
        supervisor => nil,
        class => <<"Fuse">>,
        name => nil,
        error => <<"Error">>,
        reason => <<"blown">>,
        place => nil,
        held => []
    },
    gen_server:cast(?CRASHES, {crashed, N, maps:merge(Crash, Said)}).

%% How many messages have come.
told() ->
    receive
        beamtalk_crashes_changed -> 1 + told()
    after 0 -> 0
    end.
