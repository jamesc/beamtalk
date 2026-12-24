%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_builder_shared_superclass_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
BT-5858: concurrent `ClassBuilder` registrations of sibling subclasses of one
superclass do not refuse each other with the workspace's busy error, while an
edit, rename or removal of the superclass still excludes them.

BT-5956, BT-5957: a registration is an edit of `beamtalk_workspace_edit_executor`,
and so is every edit, rename and removal. The siblings queue behind each other
(a registration in flight is the executor's running edit), an edit of the
superclass queues behind a registration in flight, and a registration that waits
past its deadline behind a running edit of the superclass is refused with the
busy error. The class lock these tests used to hold is gone.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

shared_superclass_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        fun sibling_registrations_do_not_refuse_each_other/0,
        fun registration_refused_while_superclass_held_exclusively/0,
        fun superclass_edit_waits_for_registration/0,
        fun registration_refused_when_the_executor_stays_busy/0,
        fun registration_deadline_counts_from_its_start/0,
        fun an_edit_behind_a_redefinition_finds_no_old_source/0,
        fun a_redefinition_keeps_what_it_tells_the_compiler/0
    ]}.

setup() ->
    beamtalk_test_boot:registry(),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    {ok, Executor} = beamtalk_workspace_edit_executor:start_link(),
    unlink(Executor),
    beamtalk_workspace_callback:install(beamtalk_workspace_callback_impl),
    {ok, _} = beamtalk_class_builder:register(#{
        className => 'BT5858Super', superclassRef => 'Object'
    }),
    Executor.

teardown(Executor) ->
    application:unset_env(beamtalk_workspace, registration_deadline_ms),
    beamtalk_workspace_callback:uninstall(),
    lists:foreach(
        fun(Name) ->
            beamtalk_test_class:stop(Name)
        end,
        ['BT5858Super', 'BT5858ChildA', 'BT5858ChildB']
    ),
    beamtalk_test_proc:stop(Executor).

child(Name) ->
    beamtalk_class_builder:register(#{
        className => Name, superclassRef => 'BT5858Super', builderPid => self()
    }).

%% One registration is mid-flight (the executor's running edit, as `register/1`
%% runs it); a sibling registration still succeeds. Before
%% BT-5858 the superclass lock was exclusive and the sibling got the busy error;
%% under the single writer (BT-5956) it queues behind the one in flight and
%% registers once that finishes.
sibling_registrations_do_not_refuse_each_other() ->
    Holder = hold_registration(<<"BT5858ChildA">>, <<"BT5858Super">>),
    Self = self(),
    Sibling = spawn(fun() -> Self ! {sibling, self(), child('BT5858ChildB')} end),
    ok = wait_executor_queued(Sibling, 200),
    Holder ! release,
    receive
        {sibling, Sibling, Result} -> ?assertMatch({ok, _}, Result)
    after 5000 -> error(sibling_never_registered)
    end.

%% Many sibling registrations at once all succeed.
concurrent_siblings_all_register_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        fun() ->
            Self = self(),
            Names = [list_to_atom("BT5858Sib" ++ integer_to_list(N)) || N <- lists:seq(1, 12)],
            [
                spawn_link(fun() -> Self ! {registered, Name, child(Name)} end)
             || Name <- Names
            ],
            Results = [
                receive
                    {registered, Name, R} -> R
                after 10000 -> timeout
                end
             || Name <- Names
            ],
            ?assertEqual([], [R || R <- Results, not (is_tuple(R) andalso element(1, R) =:= ok)]),
            lists:foreach(
                fun beamtalk_test_class:stop/1,
                Names
            )
        end
    ]}.

%% A superclass edit/rename/removal is the executor's running edit: the
%% registration is refused with the busy error once its deadline passes, and
%% nothing is installed.
registration_refused_while_superclass_held_exclusively() ->
    ok = application:set_env(beamtalk_workspace, registration_deadline_ms, 50),
    Self = self(),
    _ = spawn(fun() ->
        beamtalk_workspace_edit_executor:run(#{keys => [<<"BT5858Super">>]}, fun() ->
            Self ! {holding, self()},
            receive
                release -> ok
            end
        end)
    end),
    %% The edit runs in a job: that is the pid to release.
    Holder =
        receive
            {holding, Job} -> Job
        after 5000 -> error(holder_timeout)
        end,
    ?assertMatch({error, #beamtalk_error{kind = load_error}}, child('BT5858ChildA')),
    ?assertNot(beamtalk_class_registry:class_exists('BT5858ChildA')),
    Holder ! release.

%% An edit of the superclass (a rename or removal) waits for an in-flight
%% registration, so it lands wholly after it.
superclass_edit_waits_for_registration() ->
    Self = self(),
    Registering = hold_registration(<<"BT5858ChildA">>, <<"BT5858Super">>),
    Editor = spawn(fun() ->
        beamtalk_workspace_edit_executor:run(#{keys => [<<"BT5858Super">>]}, fun() ->
            Self ! {edited, self()}
        end)
    end),
    %% Wait until the editor is really queued behind the registration, so the
    %% ordering below is exercised and the test cannot pass vacuously.
    ok = wait_executor_queued(Editor, 200),
    receive
        {edited, _} -> error(edited_during_registration)
    after 0 -> ok
    end,
    Registering ! release,
    receive
        {edited, _} -> ok
    after 5000 -> error(edit_never_ran)
    end.

%% BT-5956: the 5 s deadline. A registration queued behind an edit that does not
%% finish within its deadline is refused with the busy error, removed from the
%% queue, and installs nothing.
registration_refused_when_the_executor_stays_busy() ->
    ok = application:set_env(beamtalk_workspace, registration_deadline_ms, 50),
    Holder = hold_registration(<<"BT5858ChildA">>, <<"BT5858Super">>),
    ?assertMatch({error, #beamtalk_error{kind = load_error}}, child('BT5858ChildB')),
    ?assertNot(beamtalk_class_registry:class_exists('BT5858ChildB')),
    ?assertEqual([], beamtalk_workspace_edit_executor:queued()),
    Holder ! release.

%% BT-6558: the registration's deadline counts from when the registration began
%% (`StartedAt`), so time it already spent (waiting for a rename of its superclass)
%% comes off it and the whole registration stays inside the builder's 5 s call. One
%% that has spent its whole budget does not queue: behind a running edit it is
%% refused at once with the busy error, not after another full deadline.
registration_deadline_counts_from_its_start() ->
    Holder = hold_registration(<<"BT5858ChildA">>, <<"BT5858Super">>),
    Spent = erlang:monotonic_time(millisecond) - 10000,
    Before = erlang:monotonic_time(millisecond),
    ?assertError(
        #{error := #beamtalk_error{kind = load_error}},
        beamtalk_workspace_callback:with_free_class_edit_lock(
            ['BT5858ChildB'], fun() -> error(ran_after_its_deadline) end, Spent
        )
    ),
    %% Refused without queueing (the default deadline is 4500 ms).
    ?assert(erlang:monotonic_time(millisecond) - Before < 2000),
    ?assertEqual([], beamtalk_workspace_edit_executor:queued()),
    Holder ! release.

%% BT-7105: a redefinition with ClassBuilder drops the class's source under the lock. A patch
%% that waits behind it would otherwise compile the source of the class that is gone.
an_edit_behind_a_redefinition_finds_no_old_source() ->
    ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    {ok, Workspace} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"bt7105">>,
        project_path => undefined,
        created_at => erlang:system_time(second),
        mode => run
    }),
    {ok, _} = child('BT5858ChildA'),
    ok = beamtalk_workspace_meta:set_class_source(<<"BT5858ChildA">>, <<"old">>),
    ?assertEqual(<<"old">>, beamtalk_workspace_meta:get_class_source(<<"BT5858ChildA">>)),
    Holder = hold_registration(<<"BT5858ChildB">>, <<"BT5858Super">>),
    Self = self(),
    Redefining = spawn(fun() -> Self ! {redefined, child('BT5858ChildA')} end),
    ok = wait_executor_queued(Redefining, 200),
    Patching = spawn(fun() ->
        beamtalk_workspace_edit_executor:run(#{keys => [<<"BT5858ChildA">>]}, fun() ->
            Self ! {found, beamtalk_workspace_meta:get_class_source(<<"BT5858ChildA">>)}
        end)
    end),
    ok = wait_executor_queued(Patching, 200),
    %% What the redefining process would do after its edit comes too late for the patch.
    true = erlang:suspend_process(Redefining),
    Holder ! release,
    receive
        {found, Source} -> ?assertEqual(undefined, Source)
    after 5000 -> error(edit_never_ran)
    end,
    true = erlang:resume_process(Redefining),
    receive
        {redefined, Result} -> ?assertMatch({ok, _}, Result)
    after 5000 -> error(never_redefined)
    end,
    beamtalk_test_proc:stop(Workspace).

%% BT-7105: with a `meta` map the registration itself tells the compiler of the class, and that
%% stays; without one, what the compiler had of the class goes.
a_redefinition_keeps_what_it_tells_the_compiler() ->
    beamtalk_test_boot:compiler(),
    Meta = #{
        class => 'BT5858ChildA',
        superclass => 'BT5858Super',
        module_abi => beamtalk_module_abi:abi()
    },
    {ok, _} = beamtalk_class_builder:register(#{
        className => 'BT5858ChildA',
        superclassRef => 'BT5858Super',
        builderPid => self(),
        meta => Meta
    }),
    ?assertMatch(#{'BT5858ChildA' := _}, beamtalk_compiler_server:get_classes()),
    {ok, _} = child('BT5858ChildA'),
    ?assertNot(is_map_key('BT5858ChildA', beamtalk_compiler_server:get_classes())).

%% A registration in flight: the executor edit a `ClassBuilder` registration
%% runs (`with_free_class_edit_lock/3`), parked inside its body until released.
%% The edit runs in an install job, so the pid returned is the job's: send it
%% `release`.
hold_registration(ClassKey, _SuperKey) ->
    Self = self(),
    Ref = make_ref(),
    _Submitter = spawn(fun() ->
        beamtalk_workspace_callback:with_free_class_edit_lock(
            [binary_to_atom(ClassKey)],
            fun() ->
                Self ! {holding, Ref, self()},
                receive
                    release -> ok
                end
            end
        )
    end),
    receive
        {holding, Ref, Job} -> Job
    after 5000 -> error(holder_timeout)
    end.

wait_executor_queued(_Pid, 0) ->
    error(not_queued_on_executor);
wait_executor_queued(Pid, N) ->
    case lists:member(Pid, beamtalk_workspace_edit_executor:queued()) of
        true ->
            ok;
        false ->
            %% sleep: polling until the executor has queued the registration
            timer:sleep(5),
            wait_executor_queued(Pid, N - 1)
    end.
