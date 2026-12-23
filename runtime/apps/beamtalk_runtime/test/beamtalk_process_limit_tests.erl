%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_process_limit_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
What a node at its process limit still does (BT-6884).

The tests run on a peer with a low `+P`. Each takes every free process slot
(`at_limit/3`), so `spawn` really raises `system_limit`, does one thing, and then frees
the slots to check that the node has recovered.

The peer is a hidden node, so `beamtalk_node_monitor` opens no connection entry for it and
spawns no reload checks for the classes these tests define: the full process table then
holds only what a test puts there.
""".

-include_lib("eunit/include/eunit.hrl").
-include("beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% Called on the peer.
-export([
    promotion/0,
    caches_resume/0,
    class_process/0,
    constructor_owner/0,
    child_start/0,
    named_spawn/0,
    native_observer/0,
    bounded_print/0,
    init/1,
    start_worker/0
]).

process_limit_test_() ->
    {timeout, 60,
        {setup,
            fun() ->
                {ok, Peer, Node} = beamtalk_dist_test_helper:start_peer(
                    "bt6884_limit", #{extra_args => ["+P", "1024", "-hidden"]}
                ),
                {Peer, Node}
            end,
            fun({Peer, _Node}) -> beamtalk_dist_test_helper:stop_peer(Peer) end, fun({_Peer, Node}) ->
                [
                    {Title, fun() ->
                        ?assertEqual(ok, rpc:call(Node, ?MODULE, Test, [], 4000))
                    end}
                 || {Title, Test} <- [
                        {"a cache hit answers, and keys are promoted again afterwards", promotion},
                        {"a pause of the caches ends", caches_resume},
                        {"a class process that needs a helper answers an error and lives on",
                            class_process},
                        {"a constructor whose owner cannot start says that it did not run",
                            constructor_owner},
                        {"child_start_failed names the limit in its details", child_start},
                        {"a named spawn names the limit in its details", named_spawn},
                        {"a native actor that has started stays started", native_observer},
                        {"a bounded print answers error at once", bounded_print}
                    ]
                ]
            end}}.

promotion() ->
    Fetch = fun(Key) -> beamtalk_class_derived_cache:fetch(Key, fun() -> {cache, value} end) end,
    Setup = fun() ->
        %% Two in a row, so no quiet window holds the next one back: within a second of a
        %% promotion, another starts only once the window after the last class load is over.
        ok = await_promoted(key(), Fetch),
        ok = await_promoted(key(), Fetch),
        Key = key(),
        value = Fetch(Key),
        Key
    end,
    %% Many hits: the first may find the promotion made in `Setup` not quite over.
    Hits = fun(Key) -> lists:usort([Fetch(Key) || _ <- lists:seq(1, 100)]) end,
    {Key, Values} = at_limit(0, Setup, Hits),
    ?assertEqual([value], Values),
    await_promoted(Key, Fetch).

key() ->
    {process_limit_test, make_ref()}.

await_promoted(Key, Fetch) ->
    beamtalk_test_wait:until(fun() ->
        value = Fetch(Key),
        persistent_term:get({beamtalk_class_derived_cache, warm, Key}, undefined) =/= undefined
    end).

%% A class load pauses the caches, and nobody would end the pause later (BT-6956).
caches_resume() ->
    Resume = fun(ok) -> outcome(fun(ok) -> beamtalk_class_derived_cache:resume() end, ok) end,
    {ok, Outcome} = at_limit(0, fun beamtalk_class_derived_cache:pause/0, Resume),
    ?assertEqual(ok, Outcome()),
    ?assertNot(beamtalk_class_derived_cache:is_paused()),
    ?assert(is_integer(beamtalk_class_derived_cache:generation())),
    ok.

class_process() ->
    %% A class whose module is not loaded: each request waits for the load in a helper.
    Setup = fun() ->
        class("Bt6884Lazy", #{module => bt6884_no_such_module}, #{
            foo => #{block => fun(_Self) -> foo end, arity => 0}
        })
    end,
    Send = fun({_Name, Class}) ->
        beamtalk_class_dispatch:class_method_call(Class, foo, [], 2000)
    end,
    {{Name, Class} = Receiver, Outcome} = at_limit(0, Setup, fun(C) -> outcome(Send, C) end),
    ?assertBtErrorMatch(
        #beamtalk_error{kind = resource_error, details = #{reason := system_limit}}, Outcome()
    ),
    ?assertEqual(Class, beamtalk_class_registry:whereis_class(Name)),
    ?assertNot(beamtalk_object_class:is_waiting_for_code(Class)),
    ?assertEqual(foo, Send(Receiver)),
    ok.

constructor_owner() ->
    Setup = fun() ->
        class("Bt6884Built", #{}, #{
            'new:' => #{block => fun(_Self, Arg) -> Arg end, arity => 1}
        })
    end,
    Send = fun({_Name, Class}) -> beamtalk_object_class:class_send(Class, 'new:', [built]) end,
    {Receiver, Outcome} = at_limit(0, Setup, fun(C) -> outcome(Send, C) end),
    ?assertBtErrorMatch(
        #beamtalk_error{
            kind = class_unavailable,
            details = #{reason := {constructor_owner_not_started, system_limit}}
        },
        Outcome()
    ),
    ?assertEqual(built, Send(Receiver)),
    ok.

child_start() ->
    {ok, Sup} = supervisor:start_link(?MODULE, pool),
    {Sup, {error, Reason}} = at_limit(
        0, fun() -> Sup end, fun(Pool) -> supervisor:start_child(Pool, []) end
    ),
    Error = beamtalk_supervisor_errors:start_failed_error(
        child_start_failed, 'Pool', startChild, Reason
    ),
    ?assertMatch(
        #beamtalk_error{kind = child_start_failed, details = #{reason := system_limit}}, Error
    ),
    ?assertMatch({ok, _}, supervisor:start_child(Sup, [])),
    ok = gen_server:stop(Sup).

named_spawn() ->
    Spawn = fun(Name) ->
        beamtalk_class_instantiation:named_spawn_result(
            'Counter',
            'spawnAs:',
            beamtalk_class_instantiation:handle_named_spawn([Name], 'Counter', test_counter, false)
        )
    end,
    Setup = fun() -> beamtalk_test_unique:atom("bt6884_named") end,
    {Name, Outcome} = at_limit(0, Setup, fun(N) -> outcome(Spawn, N) end),
    ?assertBtErrorMatch(
        #beamtalk_error{kind = resource_error, details = #{reason := system_limit}}, Outcome()
    ),
    ?assertEqual(undefined, whereis(Name)),
    ok.

native_observer() ->
    ?assert(is_pid(whereis(beamtalk_announcements))),
    {_, Started} = at_limit(
        0, fun erlang:self/0, fun(Pid) -> beamtalk_actor_start:native_started(Pid) end
    ),
    ?assertEqual(ok, Started),
    ok.

bounded_print() ->
    %% The call is cut off long before the print's own timeout.
    Print = fun(Text) -> beamtalk_value_print:run_bounded(fun() -> Text end, 60000) end,
    Setup = fun() -> text end,
    ?assertEqual({text, error}, at_limit(0, Setup, Print)),
    %% Room for the watchdog, none for its worker.
    ?assertEqual({text, error}, at_limit(1, Setup, Print)),
    ?assertEqual({ok, text}, Print(text)),
    ok.

%%% Helpers

init(pool) ->
    {ok,
        {#{strategy => simple_one_for_one}, [
            #{id => worker, start => {?MODULE, start_worker, []}}
        ]}}.

start_worker() ->
    {ok, proc_lib:spawn_link(fun hold/0)}.

class(Prefix, Info, ClassMethods) ->
    Name = beamtalk_test_unique:atom(Prefix),
    {ok, Class} = beamtalk_class_registrar:register(Name, Info#{
        superclass => none, instance_methods => #{}, class_methods => ClassMethods
    }),
    {Name, Class}.

%% What `Fun(Arg)` did, as a fun that does it again, for an assertion after `at_limit/3`.
%% An error is wrapped as `on:do:` hands it to a Beamtalk handler.
outcome(Fun, Arg) ->
    try Fun(Arg) of
        Answer -> fun() -> Answer end
    catch
        error:Reason ->
            Wrapped = beamtalk_exception_handler:ensure_wrapped(Reason),
            fun() -> error(Wrapped) end
    end.

%% `{Arg, Fun(Arg)}` for `Arg = Setup()`, with room for only `Free` more processes on this
%% node while `Fun` runs. Another process of the node can end and make room meanwhile: such
%% a run proves nothing, so it is done again, with a new `Setup()`.
at_limit(Free, Setup, Fun) ->
    at_limit(Free, Setup, Fun, 50).

at_limit(_Free, _Setup, _Fun, 0) ->
    error(limit_never_held);
at_limit(Free, Setup, Fun, Attempts) ->
    Arg = Setup(),
    {Freed, Held} = lists:split(Free, take_all([])),
    ok = free(Freed),
    try {Fun(Arg), take_all([])} of
        {Result, Room} when length(Room) =< Free ->
            ok = free(Room ++ Held),
            {Arg, Result};
        {_, Room} ->
            ok = free(Room ++ Held),
            at_limit(Free, Setup, Fun, Attempts - 1)
    catch
        Class:Reason:Stack ->
            ok = free(Held),
            erlang:raise(Class, Reason, Stack)
    end.

take_all(Held) ->
    try spawn(fun hold/0) of
        Pid -> take_all([Pid | Held])
    catch
        error:system_limit -> Held
    end.

free(Pids) ->
    Monitors = [monitor(process, Pid) || Pid <- Pids],
    [exit(Pid, kill) || Pid <- Pids],
    [
        receive
            {'DOWN', Ref, process, _, _} -> ok
        end
     || Ref <- Monitors
    ],
    ok.

hold() ->
    receive
        never -> ok
    end.
