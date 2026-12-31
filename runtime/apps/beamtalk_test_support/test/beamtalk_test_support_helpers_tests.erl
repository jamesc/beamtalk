%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_test_support_helpers_tests).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc "Self-tests for the BT-4677 shared helpers.".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

%% Called in a peer node.
-export([tables_of_a_class_change/0, class_tables_not_made_again/0]).

until_returns_ok_when_true_test() ->
    ?assertEqual(ok, beamtalk_test_wait:until(fun() -> true end, 100)).

until_polls_test() ->
    Counter = counters:new(1, []),
    ?assertEqual(
        ok,
        beamtalk_test_wait:until(
            fun() ->
                counters:add(Counter, 1, 1),
                counters:get(Counter, 1) >= 3
            end,
            2000,
            1
        )
    ).

until_times_out_test() ->
    ?assertError(
        {wait_timeout, {predicate, false}}, beamtalk_test_wait:until(fun() -> false end, 30)
    ).

dead_waits_on_monitor_test() ->
    Pid = beamtalk_test_proc:spawn_idle(),
    Pid ! stop,
    ?assertEqual(ok, beamtalk_test_wait:dead(Pid)),
    %% Already dead: returns immediately.
    ?assertEqual(ok, beamtalk_test_wait:dead([Pid], 100)).

dead_times_out_test() ->
    Pid = beamtalk_test_proc:spawn_idle(),
    ?assertError({wait_timeout, {alive, [Pid]}}, beamtalk_test_wait:dead(Pid, 20)),
    ok = beamtalk_test_proc:kill_and_wait(Pid).

kill_and_wait_test() ->
    Pid = beamtalk_test_proc:spawn_idle(),
    ?assertEqual(ok, beamtalk_test_proc:kill_and_wait(Pid)),
    ?assertNot(is_process_alive(Pid)),
    ?assertEqual(ok, beamtalk_test_proc:kill_and_wait(Pid)).

stop_plain_and_otp_and_junk_test() ->
    Plain = beamtalk_test_proc:spawn_idle(),
    ?assertEqual(ok, beamtalk_test_proc:stop(Plain)),
    ?assertNot(is_process_alive(Plain)),
    {ok, Srv} = gen_server:start(beamtalk_test_support_dummy_server, [], []),
    ?assertEqual(ok, beamtalk_test_proc:stop(Srv)),
    ?assertNot(is_process_alive(Srv)),
    ?assertEqual(ok, beamtalk_test_proc:stop(not_a_pid)).

sync_test() ->
    {ok, Srv} = gen_server:start(beamtalk_test_support_dummy_server, [], []),
    ?assertEqual(ok, beamtalk_test_wait:sync(Srv)),
    ok = beamtalk_test_proc:stop(Srv).

await_down_test() ->
    Pid = beamtalk_test_proc:spawn_idle(),
    MRef = monitor(process, Pid),
    Pid ! stop,
    ?assertEqual(ok, beamtalk_test_proc:await_down(MRef, Pid)).

tmp_dir_and_rm_rf_test() ->
    Dir = beamtalk_test_fs:tmp_dir("selftest"),
    ?assert(filelib:is_dir(Dir)),
    Nested = filename:join([Dir, "a", "b"]),
    ok = filelib:ensure_path(Nested),
    ok = file:write_file(filename:join(Nested, "f.txt"), <<"x">>),
    ?assertEqual(ok, beamtalk_test_fs:rm_rf(Dir)),
    ?assertNot(filelib:is_file(Dir)),
    ?assertEqual(ok, beamtalk_test_fs:rm_rf(Dir)).

with_tmp_home_restores_home_test() ->
    Old = os:getenv("HOME"),
    Seen = beamtalk_test_fs:with_tmp_home(fun(Dir) ->
        ?assertEqual(Dir, os:getenv("HOME")),
        ?assert(filelib:is_dir(Dir)),
        Dir
    end),
    ?assertEqual(Old, os:getenv("HOME")),
    ?assertNot(filelib:is_file(Seen)).

with_tmp_home_restores_on_crash_test() ->
    Old = os:getenv("HOME"),
    ?assertError(boom, beamtalk_test_fs:with_tmp_home(fun() -> error(boom) end)),
    ?assertEqual(Old, os:getenv("HOME")).

assert_bt_error_test() ->
    Err = #beamtalk_error{kind = does_not_understand, class = 'Integer', selector = foo},
    ?assertBtError(does_not_understand, 'Integer', foo, beamtalk_error:raise(Err)),
    ?assertBtErrorResult(does_not_understand, 'Integer', foo, {error, Err}).

registry_and_runtime_test() ->
    Teardown = beamtalk_test_boot:registry(),
    ?assert(is_function(Teardown, 0)),
    ?assertEqual(ok, Teardown()),
    %% Idempotent.
    Teardown2 = beamtalk_test_boot:registry(),
    ?assertEqual(ok, Teardown2()).

%% Without the runtime, a change of a class runs in its caller, which then owns each table that it
%% has to make. A runtime that starts while that process lives takes the table as it is, and is
%% without it once the process ends: no class can be loaded any more. So `registry/0` makes
%% them. `beamtalk_class_assumptions` is not one of them (see its doc).
%% In a node of its own, since here an earlier module may have made them.
registry_leaves_no_class_table_to_a_test_process_test_() ->
    in_a_peer(fun(Peer) ->
        ?_assertEqual([], peer:call(Peer, ?MODULE, tables_of_a_class_change, []))
    end).

%% An earlier module can leave some of the class tables and take the others with it. A registrar
%% that then makes the missing one takes it down each time it is killed.
registry_makes_each_missing_class_table_test_() ->
    in_a_peer(fun(Peer) ->
        ?_assertEqual([], peer:call(Peer, ?MODULE, class_tables_not_made_again, []))
    end).

in_a_peer(Test) ->
    {setup,
        fun() ->
            {ok, Peer, _Node} = peer:start_link(#{
                connection => standard_io, args => ["-pa" | code:get_path()]
            }),
            Peer
        end,
        fun peer:stop/1, Test}.

%% The class tables that `registry/0` does not make again, or leaves to its caller.
class_tables_not_made_again() ->
    _ = beamtalk_test_boot:registry(),
    [
        Table
     || Table <- beamtalk_test_class_row:class_tables(),
        begin
            %% White-box: loses one of the tables, as the end of its owner does.
            ets:delete(Table),
            _ = beamtalk_test_boot:registry(),
            lists:member(ets:info(Table, owner), [undefined, self()])
        end
    ].

%% The tables that a process owns after it has defined, changed, renamed and removed classes.
tables_of_a_class_change() ->
    _ = beamtalk_test_boot:registry(),
    undefined = whereis(beamtalk_runtime_sup),
    [Parent, Child, Renamed] = ['BtSupportParent', 'BtSupportChild', 'BtSupportRenamed'],
    Parent = beamtalk_test_class:start(Parent, #{superclass => none}),
    Child = beamtalk_test_class:start(Child, #{superclass => Parent}),
    {ok, [x]} = beamtalk_class_registrar:update(Parent, #{superclass => none, fields => [x]}),
    {ok, Renamed} = beamtalk_class_registrar:rename(Parent, Renamed),
    ok = beamtalk_test_class:stop(Child),
    ok = beamtalk_test_class:stop(Renamed),
    [Table || Table <- ets:all(), ets:info(Table, owner) =:= self()].

class_start_stop_wait_test() ->
    Teardown = beamtalk_test_boot:registry(),
    try
        Name = 'BtTestSupportSelfClass',
        Class = beamtalk_test_class:start(Name, #{
            superclass => none, module => beamtalk_test_support_dummy_server, meta => #{}
        }),
        ?assertEqual(ok, beamtalk_test_wait:class(Name)),
        ?assertEqual(Name, Class),
        ?assertEqual(ok, beamtalk_test_class:stop(Class)),
        ?assertError({class_not_registered, Name}, beamtalk_test_wait:class(Name, 30))
    after
        Teardown()
    end.

%% BT-4899: throwaway-module loader.

%% Subclasses go before their superclass, which refuses to go while it has any; a class
%% that was there before stays.
remove_since_removes_only_later_classes_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    [Kept, Parent, Child] = [
        beamtalk_test_unique:atom(Label)
     || Label <- ["Bt6158Kept", "Bt6158Parent", "Bt6158Child"]
    ],
    Start = fun(Name, Superclass) ->
        beamtalk_test_class:start(Name, #{name => Name, superclass => Superclass})
    end,
    try
        _ = Start(Kept, 'Object'),
        Before = beamtalk_test_class:live_names(),
        _ = Start(Parent, 'Object'),
        _ = Start(Child, Parent),
        ?assertEqual(
            lists:sort([Parent, Child]), lists:sort(beamtalk_test_class:live_names() -- Before)
        ),
        ?assertEqual(ok, beamtalk_test_class:remove_since(Before)),
        ?assertEqual([], beamtalk_test_class:live_names() -- Before),
        ?assert(lists:member(Kept, beamtalk_test_class:live_names()))
    after
        lists:foreach(fun beamtalk_test_class:stop/1, [Child, Parent, Kept]),
        ok = beamtalk_capability:clear()
    end.

%% A class's module from before a rename, and that of an evaluation, stay loaded until this. A
%% fixture's, which is on the code path, isn't touched (BT-7498).
remove_since_unloads_modules_without_a_class_test() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    undefined = whereis(beamtalk_eval_module_pool),
    {module, Fixture} = code:ensure_loaded('bt@counter'),
    Left = beamtalk_test_unique:atom("bt@bt7498_left"),
    Evaluated = beamtalk_module_name:repl_eval_module(1 bsl 40 + erlang:phash2(Left)),
    Text = fun(Name) -> io_lib:format("-module(~p).\n-export([f/0]).\nf() -> ok.\n", [Name]) end,
    [ok = beamtalk_test_module:load(Name, Text(Name)) || Name <- [Left, Evaluated]],
    ?assert(lists:member(Left, beamtalk_test_class:classless_modules())),
    ok = beamtalk_test_class:remove_since(beamtalk_test_class:live_names()),
    ?assertEqual(
        [false, false, true], [erlang:module_loaded(M) || M <- [Left, Evaluated, Fixture]]
    ),
    ?assertNot(erlang:check_old_code(Left)).

module_load_source_and_unload_test() ->
    Name = beamtalk_test_unique:atom("bt4899_src"),
    Src = io_lib:format("-module(~p).\n-export([f/0]).\nf() -> ok.\n", [Name]),
    ok = beamtalk_test_module:load(Name, Src),
    ?assertEqual(ok, Name:f()),
    ok = beamtalk_test_module:unload(Name),
    ?assertNot(erlang:module_loaded(Name)),
    %% Idempotent.
    ?assertEqual(ok, beamtalk_test_module:unload(Name)).

module_with_module_unloads_after_fun_raises_test() ->
    Name = beamtalk_test_unique:atom("bt4899_with"),
    Forms = [{attribute, 1, module, Name}],
    ?assertEqual(ok, beamtalk_test_module:with_module(Name, Forms, fun() -> ok end)),
    ?assertNot(erlang:module_loaded(Name)),
    ?assertError(
        boom,
        beamtalk_test_module:with_module(Name, Forms, fun() ->
            ?assert(erlang:module_loaded(Name)),
            error(boom)
        end)
    ),
    ?assertNot(erlang:module_loaded(Name)).

module_meta_module_test() ->
    Name = beamtalk_test_unique:atom("bt4899_meta"),
    Meta = #{class => 'Foo', fields => [a, b]},
    Name = beamtalk_test_module:meta_module(Name, Meta),
    try
        ?assertEqual(Meta, Name:'__beamtalk_meta'())
    after
        beamtalk_test_module:unload(Name)
    end.

%% BT-4899: log capture.

log_capture_awaits_matching_event_test() ->
    beamtalk_test_log:with_capture(error, fun() ->
        logger:error("bt4899 first"),
        logger:error("bt4899 second"),
        {ok, Event} = beamtalk_test_log:await(
            fun
                (#{msg := {string, Msg}}) -> lists:prefix("bt4899 sec", Msg);
                (_) -> false
            end,
            1000
        ),
        ?assertMatch(#{level := error}, Event),
        ?assertEqual(
            timeout, beamtalk_test_log:await(fun(#{msg := {string, "nope"}}) -> true end, 20)
        )
    end).

log_capture_restores_level_and_handler_test() ->
    #{level := Before} = logger:get_primary_config(),
    HandlersBefore = logger:get_handler_ids(),
    ?assertError(
        boom, beamtalk_test_log:with_capture(all, fun() -> error(boom) end)
    ),
    ?assertEqual(Before, maps:get(level, logger:get_primary_config())),
    ?assertEqual(HandlersBefore, logger:get_handler_ids()).

%% BT-4899: process / repl helpers.

proc_dead_pid_and_shutdown_test() ->
    Dead = beamtalk_test_proc:dead_pid(),
    ?assertNot(is_process_alive(Dead)),
    Pid = beamtalk_test_proc:spawn_idle(),
    ?assertEqual(ok, beamtalk_test_proc:shutdown(Pid)),
    ?assertNot(is_process_alive(Pid)),
    ?assertEqual(ok, beamtalk_test_proc:shutdown(Dead)).

repl_assert_error_response_test() ->
    Json = iolist_to_binary(
        json:encode(#{<<"status">> => [<<"done">>, <<"error">>], <<"error">> => <<"x">>})
    ),
    ?assertMatch(#{<<"error">> := <<"x">>}, beamtalk_test_repl:assert_error_response(Json)).

%%% BT-5038: ?awaitMessage / ?assertNoMessage / with_extension / unlinking kill

flush_mailbox() ->
    receive
        _ -> flush_mailbox()
    after 0 -> ok
    end.

await_message_binds_pattern_variables_test() ->
    self() ! {worker_ready, 42, ignored},
    ?awaitMessage({worker_ready, Id, _}),
    ?assertEqual(42, Id),
    self() ! {again, Id},
    ?awaitMessage({again, Id}, 100).

await_message_timeout_names_pattern_and_shows_mailbox_test() ->
    %% EUnit runs this module's tests in one process, so exit signals and
    %% messages left by earlier tests (trapped `'EXIT'`s) may be in the mailbox:
    %% start from an empty one so the expected mailbox is exactly ours.
    flush_mailbox(),
    self() ! {unrelated, mail},
    try
        ?awaitMessage({never_sent, _Pid}, 10),
        ?assert(false)
    catch
        error:{await_message_timeout, Info} ->
            ?assertEqual("{ never_sent , _Pid }", proplists:get_value(pattern, Info)),
            ?assertEqual(10, proplists:get_value(timeout_ms, Info)),
            ?assertEqual([{unrelated, mail}], proplists:get_value(mailbox, Info))
    after
        receive
            {unrelated, mail} -> ok
        after 0 -> ok
        end
    end.

assert_no_message_test() ->
    ?assertNoMessage({ghost, _}, 10),
    self() ! {ghost, 1},
    ?assertError({unexpected_message, _}, ?assertNoMessage({ghost, _}, 10)).

kill_and_wait_survives_linked_victim_test() ->
    Pid = spawn_link(fun() ->
        receive
            stop -> ok
        end
    end),
    ?assertEqual(ok, beamtalk_test_proc:kill_and_wait(Pid)),
    ?assertNot(is_process_alive(Pid)).

%%% BT-7468: what a slow test waits for

%% The process that holds the test up is named with its stack, and so is the part of the test. The
%% idle ones that wait at one place are one entry, however many the node has: they can't push it out.
stall_report_names_the_part_and_the_process_test() ->
    Idle = [
        spawn(fun() -> beamtalk_test_wait:until(fun() -> false end, 60000) end)
     || _ <- lists:seq(1, 100)
    ],
    Holder = spawn(fun held_up/0),
    AtPlace = fun({Pid, Module}) ->
        {current_stacktrace, Stack} = erlang:process_info(Pid, current_stacktrace),
        lists:keymember(Module, 1, Stack)
    end,
    beamtalk_test_wait:until(fun() ->
        lists:all(AtPlace, [{Holder, ?MODULE} | [{P, beamtalk_test_wait} || P <- Idle]])
    end),
    Now = erlang:monotonic_time(millisecond),
    Report = lists:flatten(
        beamtalk_test_stall:report(self(), #{
            phases => [{clean_up, Now - 100}, {load, Now - 400}],
            cpu => 7,
            start => Now - 400,
            places => #{{test, "a_module:a_call/1 line 5"} => 31}
        })
    ),
    [exit(P, kill) || P <- [Holder | Idle]],
    [
        ?assertNotEqual({Part, nomatch}, {Part, string:find(Report, Part)}, Report)
     || Part <- [
            "load: 300 ms",
            "clean_up: ",
            " 7 ms of CPU time",
            "31 times test at a_module:a_call/1 line 5",
            pid_to_list(Holder),
            "beamtalk_test_support_helpers_tests:held_up/0",
            " more like it"
        ]
    ],
    ?assert(length(string:split(Report, "beamtalk_test_wait:poll/3", all)) < 20, Report).

held_up() ->
    receive
        go_on -> ok
    end.

stall_disk_times_a_write_test() ->
    Text = lists:flatten(beamtalk_test_stall:disk()),
    ?assertNotEqual(nomatch, string:find(Text, "to write one and sync it (ok)"), Text).

stall_watch_answers_what_the_test_answers_test() ->
    ?assertEqual(
        done,
        beamtalk_test_stall:watch(60000, fun(Phase) ->
            ok = Phase(load),
            done
        end)
    ),
    ?assertError(oops, beamtalk_test_stall:watch(60000, fun(_) -> error(oops) end)).
