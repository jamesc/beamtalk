%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_class_builder_shared_superclass_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
BT-5858: `ClassBuilder` registrations under one superclass hold its edit lock
shared, so concurrent registrations of sibling subclasses do not refuse each
other with the workspace's busy error, while an edit, rename or removal of the
superclass (which holds it exclusively) still excludes them.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

shared_superclass_test_() ->
    {foreach, fun setup/0, fun teardown/1, [
        fun sibling_registrations_do_not_refuse_each_other/0,
        fun registration_refused_while_superclass_held_exclusively/0,
        fun superclass_edit_waits_for_registration/0
    ]}.

setup() ->
    beamtalk_test_boot:registry(),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_class_lock),
    {ok, Pid} = beamtalk_workspace_class_lock:start_link(),
    unlink(Pid),
    beamtalk_workspace_callback:install(beamtalk_workspace_callback_impl),
    {ok, _} = beamtalk_class_builder:register(#{
        className => 'BT5858Super', superclassRef => 'Object'
    }),
    Pid.

teardown(Pid) ->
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
    beamtalk_test_proc:stop(Pid).

child(Name) ->
    beamtalk_class_builder:register(#{
        className => Name, superclassRef => 'BT5858Super', builderPid => self()
    }).

%% One registration is mid-flight holding the superclass's lock (as it does
%% inside `register/1`); a sibling registration still succeeds. Before BT-5858
%% the superclass lock was exclusive and the sibling got the busy error.
sibling_registrations_do_not_refuse_each_other() ->
    Self = self(),
    Holder = spawn(fun() ->
        beamtalk_workspace_class_lock:with_free([<<"BT5858ChildA">>], [<<"BT5858Super">>], fun() ->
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
    ?assertMatch({ok, _}, child('BT5858ChildB')),
    Holder ! release.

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
    Registering = spawn(fun() ->
        beamtalk_workspace_class_lock:with_free([<<"BT5858ChildA">>], [<<"BT5858Super">>], fun() ->
            Self ! {holding, self()},
            receive
                release -> ok
            end
        end)
    end),
    receive
        {holding, Registering} -> ok
    after 5000 -> error(holder_timeout)
    end,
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
