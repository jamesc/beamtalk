%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_sigterm_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
BT-5755: unit tests for the `erl_signal_server` handler that aborts staged
flush files on SIGTERM. The end-to-end SIGTERM case lives in
`beamtalk_workspace_staging_tests` (it runs in a peer node, so it adds nothing
to this node's coverage); these call the handler's callbacks directly.
""".

-include_lib("eunit/include/eunit.hrl").

%%% handle_event/2

sigterm_aborts_staged_files_and_closes_staging_test() ->
    with_server(fun(Dir) ->
        Path = filename:join(Dir, "a.bt"),
        {ok, Tmp} = beamtalk_workspace_staging:stage(Path, <<"half">>),
        ?assert(filelib:is_regular(Tmp)),
        ?assertEqual({ok, []}, beamtalk_workspace_sigterm:handle_event(sigterm, [])),
        ?assertNot(filelib:is_regular(Tmp)),
        ?assertEqual([], beamtalk_workspace_staging:staged()),
        %% Staging is closed from then on.
        ?assertEqual(
            {error, {write, workspace_stopping}},
            beamtalk_workspace_staging:stage(Path, <<"later">>)
        )
    end).

sigterm_with_no_staging_server_is_harmless_test() ->
    ?assertEqual(undefined, whereis(beamtalk_workspace_staging)),
    ?assertEqual({ok, []}, beamtalk_workspace_sigterm:handle_event(sigterm, [])).

other_signals_leave_staging_alone_test() ->
    with_server(fun(Dir) ->
        Path = filename:join(Dir, "a.bt"),
        {ok, Tmp} = beamtalk_workspace_staging:stage(Path, <<"half">>),
        lists:foreach(
            fun(Signal) ->
                ?assertEqual({ok, []}, beamtalk_workspace_sigterm:handle_event(Signal, []))
            end,
            [sighup, sigusr1, sigquit, sigchld, {sigterm, extra}, "sigterm", not_a_signal]
        ),
        ?assert(filelib:is_regular(Tmp)),
        ?assertEqual([Tmp], beamtalk_workspace_staging:staged()),
        %% Staging is still open: a further stage succeeds.
        {ok, Tmp2} = beamtalk_workspace_staging:stage(filename:join(Dir, "b.bt"), <<"x">>),
        ?assert(filelib:is_regular(Tmp2))
    end).

%%% Other gen_event callbacks

callbacks_keep_their_no_op_contracts_test() ->
    ?assertEqual({ok, []}, beamtalk_workspace_sigterm:init([])),
    ?assertEqual({ok, ok, []}, beamtalk_workspace_sigterm:handle_call(anything, [])),
    ?assertEqual({ok, ok, []}, beamtalk_workspace_sigterm:handle_call({a, b}, [])),
    ?assertEqual({ok, []}, beamtalk_workspace_sigterm:handle_info(anything, [])),
    ?assertEqual({ok, []}, beamtalk_workspace_sigterm:handle_info({'EXIT', self(), normal}, [])),
    ?assertEqual(ok, beamtalk_workspace_sigterm:terminate(normal, [])),
    ?assertEqual(ok, beamtalk_workspace_sigterm:terminate({error, boom}, [])).

%%% install/0 and uninstall/0

install_and_uninstall_round_trip_test() ->
    with_handler_restored(fun() ->
        ok = beamtalk_workspace_sigterm:uninstall(),
        ?assertEqual(0, installed_count()),
        %% Uninstalling again is a no-op.
        ok = beamtalk_workspace_sigterm:uninstall(),
        ?assertEqual(0, installed_count()),
        ok = beamtalk_workspace_sigterm:install(),
        ?assertEqual(1, installed_count()),
        %% Installed once, however many times it is asked for.
        ok = beamtalk_workspace_sigterm:install(),
        ?assertEqual(1, installed_count()),
        %% It goes in front of OTP's own handler.
        ?assertMatch([beamtalk_workspace_sigterm | _], gen_event:which_handlers(erl_signal_server))
    end).

%%% Helpers

installed_count() ->
    length([
        H
     || H <- gen_event:which_handlers(erl_signal_server), H =:= beamtalk_workspace_sigterm
    ]).

%% Leave the signal server as found, whatever the test did to the handler.
with_handler_restored(Fun) ->
    WasInstalled = installed_count() > 0,
    try
        Fun()
    after
        case WasInstalled of
            true -> ok = beamtalk_workspace_sigterm:install();
            false -> ok = beamtalk_workspace_sigterm:uninstall()
        end
    end.

with_server(Fun) ->
    Dir = beamtalk_test_fs:tmp_dir("bt5755"),
    {ok, Pid} = beamtalk_workspace_staging:start_link(),
    unlink(Pid),
    try
        Fun(Dir)
    after
        beamtalk_test_proc:stop(Pid),
        beamtalk_test_fs:rm_rf(Dir)
    end.
