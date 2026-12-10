%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_builder_shared_superclass_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
BT-5858: concurrent `ClassBuilder` registrations of sibling subclasses of one
superclass do not refuse each other with the workspace's busy error, while an
edit, rename or removal of the superclass (which holds its lock exclusively)
still excludes them.

BT-5956: a registration is an edit of `beamtalk_workspace_edit_executor`. The
siblings no longer share a key: they queue behind each other (a registration in
flight is an executor edit), and a registration that waits past its deadline
is refused with the busy error. The superclass's class lock is still taken in
the edit body, because rename/`removeFromSystem` are not on the executor yet.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

shared_superclass_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        fun sibling_registrations_do_not_refuse_each_other/0,
        fun registration_refused_while_superclass_held_exclusively/0,
        fun superclass_edit_waits_for_registration/0,
        fun registration_refused_when_the_executor_stays_busy/0
    ]}.

setup() ->
    beamtalk_test_boot:registry(),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_class_lock),
    {ok, Pid} = beamtalk_workspace_class_lock:start_link(),
    unlink(Pid),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    {ok, Executor} = beamtalk_workspace_edit_executor:start_link(),
    unlink(Executor),
    beamtalk_workspace_callback:install(beamtalk_workspace_callback_impl),
    {ok, _} = beamtalk_class_builder:register(#{
        className => 'BT5858Super', superclassRef => 'Object'
    }),
    {Pid, Executor}.

teardown({Pid, Executor}) ->
    application:unset_env(beamtalk_workspace, registration_deadline_ms),
    beamtalk_workspace_callback:uninstall(),
    lists:foreach(
        fun(Name) ->
            case beamtalk_class_registry:whereis_class(Name) of
                undefined -> ok;
                P -> beamtalk_test_proc:stop(P)
            end
        end,
        ['BT5858Super', 'BT5858ChildA', 'BT5858ChildB']
    ),
    beamtalk_test_proc:stop(Executor),
    beamtalk_test_proc:stop(Pid).

child(Name) ->
    beamtalk_class_builder:register(#{
        className => Name, superclassRef => 'BT5858Super', builderPid => self()
    }).

%% One registration is mid-flight (an executor edit holding the superclass's
%% lock as `register/1` does); a sibling registration still succeeds. Before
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
                fun(Name) ->
                    beamtalk_test_proc:stop(beamtalk_class_registry:whereis_class(Name))
                end,
                Names
            )
        end
    ]}.

%% A superclass edit/rename/removal holds its key exclusively: the registration
%% is refused with the busy error and nothing is installed.
registration_refused_while_superclass_held_exclusively() ->
    Self = self(),
    Holder = spawn(fun() ->
        beamtalk_workspace_class_lock:with_class(<<"BT5858Super">>, fun() ->
            Self ! {holding, self()},
            receive
                release -> ok
            end
        end)
    end),
    receive
        {holding, Holder} -> ok
    after 5000 -> error(holder_timeout)
    end,
    ?assertMatch({error, #beamtalk_error{kind = load_error}}, child('BT5858ChildA')),
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class('BT5858ChildA')),
    Holder ! release.

%% An exclusive take of the superclass (a rename or removal) waits for an
%% in-flight registration, so it lands wholly after it.
superclass_edit_waits_for_registration() ->
    Self = self(),
    Registering = hold_registration(<<"BT5858ChildA">>, <<"BT5858Super">>),
    Editor = spawn(fun() ->
        beamtalk_workspace_class_lock:with_class(<<"BT5858Super">>, fun() ->
            Self ! {edited, self()}
        end)
    end),
    %% Wait until the editor is really queued behind the registration, so the
    %% ordering below is exercised and the test cannot pass vacuously.
    ok = wait_queued(<<"BT5858Super">>, Editor, 200),
    receive
        {edited, Editor} -> error(edited_during_registration)
    after 0 -> ok
    end,
    Registering ! release,
    receive
        {edited, Editor} -> ok
    after 5000 -> error(edit_never_ran)
    end.

%% BT-5956: the 5 s deadline. A registration queued behind an edit that does not
%% finish within its deadline is refused with the busy error, removed from the
%% queue, and installs nothing.
registration_refused_when_the_executor_stays_busy() ->
    ok = application:set_env(beamtalk_workspace, registration_deadline_ms, 50),
    Holder = hold_registration(<<"BT5858ChildA">>, <<"BT5858Super">>),
    ?assertMatch({error, #beamtalk_error{kind = load_error}}, child('BT5858ChildB')),
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class('BT5858ChildB')),
    ?assertEqual([], beamtalk_workspace_edit_executor:queued()),
    Holder ! release.

%% A registration in flight: the executor edit a `ClassBuilder` registration
%% runs (`with_free_class_edit_lock/3`), parked inside its body until released.
%% The edit runs in an install job, so the pid returned is the job's: send it
%% `release`.
hold_registration(ClassKey, SuperKey) ->
    Self = self(),
    Ref = make_ref(),
    _Submitter = spawn(fun() ->
        beamtalk_workspace_callback:with_free_class_edit_lock(
            [binary_to_atom(ClassKey)],
            [binary_to_atom(SuperKey)],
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

wait_queued(Key, _Pid, 0) ->
    error({not_queued, Key});
wait_queued(Key, Pid, N) ->
    case lists:member(Pid, beamtalk_workspace_class_lock:queued(Key)) of
        true ->
            ok;
        false ->
            %% sleep: polling until the lock server has queued the editor
            timer:sleep(5),
            wait_queued(Key, Pid, N - 1)
    end.
