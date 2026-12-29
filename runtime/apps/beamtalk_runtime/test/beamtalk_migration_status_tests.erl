%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_migration_status_tests).

%%% **DDD Context:** Hot Reload Context

-moduledoc """
The cases of `beamtalk_migration_status:timeout_error/3` that need no reload. The
workspace's `beamtalk_repl_loader_shape_recheck_tests` runs it through real ones.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export(['__beamtalk_secrets'/0]).

plain(Dest) ->
    beamtalk_error:actor_timeout(unknown, peer, Dest).

timeout_error(Dest) ->
    beamtalk_migration_status:timeout_error(Dest, peer, unknown).

%% A slow actor, a dead one, a name nobody holds, and a node that isn't there all
%% give the error they always did.
plain_error_when_no_migration_explains_it_test() ->
    Dead = beamtalk_test_proc:dead_pid(),
    [
        ?assertEqual(plain(Dest), timeout_error(Dest))
     || Dest <- [self(), Dead, {bt_no_such_actor, node()}, {bt_no_such_actor, 'bt_gone@127.0.0.1'}]
    ].

%% An older node doesn't have the function, or answers something else.
plain_error_when_the_node_does_not_know_test_() ->
    [
        ?_test(begin
            ok = meck:new(beamtalk_call_failure, [passthrough, no_link]),
            try
                ok = meck:expect(beamtalk_call_failure, erpc, fun(_, _, _, _, _) -> Answer end),
                ?assertEqual(plain(self()), timeout_error(self()))
            after
                meck:unload(beamtalk_call_failure)
            end
        end)
     || Answer <- [
            {error, {other, undef}}, {error, timeout}, {ok, {failed, x}}, {ok, {later, 'A', nil}}
        ]
    ].

%% The actor lost its name while it was looked at: the name the caller used stands in.
actor_without_its_name_test() ->
    ok = meck:new(beamtalk_call_failure, [passthrough, no_link]),
    try
        ok = meck:expect(beamtalk_call_failure, erpc, fun(_, _, _, _, _) ->
            {ok, {upgrading, 'Cart', nil}}
        end),
        #beamtalk_error{hint = {beamtalk_string, Hint}} =
            timeout_error({bt_renamed_actor, node()}),
        ?assertMatch(<<"Cart bt_renamed_actor is being upgraded", _/binary>>, Hint)
    after
        meck:unload(beamtalk_call_failure)
    end.

%% The migration is running: a registered actor is named by its name.
running_migration_test() ->
    Test = self(),
    {Pid, Mon} = spawn_monitor(fun() ->
        true = register(bt_migrating_actor, self()),
        {ok, done} = beamtalk_migration_status:track('Cart', fun() ->
            Test ! {migrating, self()},
            receive
                finish -> {ok, done}
            end
        end),
        Test ! {migrated, self()},
        receive
            stop -> ok
        end
    end),
    receive
        {migrating, Pid} -> ok
    end,
    [
        begin
            #beamtalk_error{kind = timeout, class = 'Cart', details = Details} =
                Error = timeout_error(Dest),
            ?assertMatch(#{cause := migration_running}, Details),
            ?assertNotEqual(
                nomatch,
                binary:match(
                    beamtalk_error:format(Error), <<"Cart bt_migrating_actor is being upgraded">>
                )
            )
        end
     || Dest <- [Pid, {bt_migrating_actor, node()}]
    ],
    Pid ! finish,
    receive
        {migrated, Pid} -> ok
    end,
    ?assertEqual(plain(Pid), timeout_error(Pid)),
    Pid ! stop,
    receive
        {'DOWN', Mon, process, Pid, normal} -> ok
    end.

%% A failed actor that someone resumed by hand is not suspended, so not explained so.
failed_but_not_suspended_test() ->
    {ok, failed} = beamtalk_migration_status:track('Cart', fun() ->
        {error, x} = beamtalk_migration_status:track('Cart', fun() -> {error, x} end),
        ?assertEqual(none, beamtalk_migration_status:read(self())),
        {ok, failed}
    end),
    ?assertEqual(none, beamtalk_migration_status:read(self())).

%% A long reason is cut, and one that isn't a structured error isn't printed.
failure_text_test() ->
    Long = beamtalk_error:new(runtime_error, 'Cart', x, binary:copy(<<"é"/utf8>>, 2000)),
    Text = beamtalk_migration_status:failure_text(
        {left_suspended, {error, Long#beamtalk_error{message = Long#beamtalk_error.hint}}}
    ),
    ?assertEqual(603, string:length(Text)),
    ?assertEqual(
        <<"migration failed (the reason is in the log)">>,
        beamtalk_migration_status:failure_text({badmatch, #{password => <<"hunter2">>}})
    ).

%% BT-6798: the log keeps the whole reason for a class without secrets; for one
%% with secrets, or that cannot be read, it keeps no value.
log_reason_test_() ->
    Raised = beamtalk_error:new(type_error, 'Cart', x, <<"hunter2">>),
    Failed = beamtalk_error:with_details(
        beamtalk_error:new(shape_migration_failed, 'Cart', 'migrateFromV1:', <<"raised hunter2">>),
        #{reason => {error, #{error => Raised}}}
    ),
    Hidden = #{class => 'Cart', selector => 'migrateFromV1:', error => type_error},
    [
        ?_assertEqual({error, Failed}, beamtalk_migration_status:log_reason(lists, {error, Failed}))
        | [
            ?_assertEqual(Expected, beamtalk_migration_status:log_reason(Module, Reason))
         || {Module, Reason, Expected} <- [
                {?MODULE, Failed, Hidden},
                {?MODULE, {error, Failed}, Hidden},
                {bt_no_such_module, Failed, Hidden},
                {?MODULE, {'EXIT', {{badmatch, hunter2}, []}}, #{error => badmatch}},
                {?MODULE, #{password => hunter2}, #{error => unknown}}
            ]
        ]
    ].

'__beamtalk_secrets'() -> {[password], []}.
