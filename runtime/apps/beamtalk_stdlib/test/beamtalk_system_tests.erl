%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_system_tests).

%%% **DDD Context:** Object System Context

-moduledoc """
EUnit tests for beamtalk_system module.

Tests getEnv:/1, getEnv:default:/2, setEnv:value:/2, unsetEnv:/1,
osPlatform/0, osFamily/0, architecture/0, hostname/0, erlangVersion/0,
pid/0, uniqueId/0, and type error paths.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

%%% ============================================================================
%%% getEnv:/1
%%% ============================================================================

get_env_set_variable_test() ->
    os:putenv("BT_TEST_ENV_VAR", "hello"),
    ?assertEqual({beamtalk_string, <<"hello">>}, beamtalk_system:getEnv(<<"BT_TEST_ENV_VAR">>)),
    os:unsetenv("BT_TEST_ENV_VAR").

get_env_unset_variable_returns_nil_test() ->
    os:unsetenv("BT_TEST_UNSET_VAR"),
    ?assertEqual(nil, beamtalk_system:getEnv(<<"BT_TEST_UNSET_VAR">>)).

get_env_non_binary_name_test() ->
    ?assertBtError(type_error, beamtalk_system:getEnv(not_a_string)).

%%% ============================================================================
%%% getEnv:default:/2
%%% ============================================================================

get_env_default_set_variable_test() ->
    os:putenv("BT_TEST_ENV_VAR2", "world"),
    ?assertEqual(
        {beamtalk_string, <<"world">>},
        beamtalk_system:getEnv(<<"BT_TEST_ENV_VAR2">>, <<"fallback">>)
    ),
    os:unsetenv("BT_TEST_ENV_VAR2").

get_env_default_unset_returns_default_test() ->
    os:unsetenv("BT_TEST_UNSET_VAR2"),
    ?assertEqual(
        {beamtalk_string, <<"fallback">>},
        beamtalk_system:getEnv(<<"BT_TEST_UNSET_VAR2">>, <<"fallback">>)
    ).

get_env_default_non_binary_name_test() ->
    ?assertBtError(type_error, beamtalk_system:getEnv(42, <<"fallback">>)).

get_env_default_non_binary_default_test() ->
    ?assertBtError(type_error, beamtalk_system:getEnv(<<"NAME">>, 42)).

%%% ============================================================================
%%% setEnv:value:/2
%%% ============================================================================

set_env_value_sets_variable_test() ->
    ?assertEqual(true, beamtalk_system:setEnv(<<"BT_TEST_SET">>, <<"val1">>)),
    ?assertEqual({beamtalk_string, <<"val1">>}, beamtalk_system:getEnv(<<"BT_TEST_SET">>)),
    os:unsetenv("BT_TEST_SET").

set_env_value_overwrites_existing_test() ->
    os:putenv("BT_TEST_OVERWRITE", "old"),
    ?assertEqual(true, beamtalk_system:setEnv(<<"BT_TEST_OVERWRITE">>, <<"new">>)),
    ?assertEqual({beamtalk_string, <<"new">>}, beamtalk_system:getEnv(<<"BT_TEST_OVERWRITE">>)),
    os:unsetenv("BT_TEST_OVERWRITE").

set_env_value_non_binary_name_test() ->
    ?assertBtError(type_error, beamtalk_system:setEnv(42, <<"value">>)).

set_env_value_non_binary_value_test() ->
    ?assertBtError(type_error, beamtalk_system:setEnv(<<"name">>, 42)).

%%% ============================================================================
%%% unsetEnv:/1
%%% ============================================================================

unset_env_removes_variable_test() ->
    os:putenv("BT_TEST_UNSET", "to_remove"),
    ?assertEqual(true, beamtalk_system:unsetEnv(<<"BT_TEST_UNSET">>)),
    ?assertEqual(nil, beamtalk_system:getEnv(<<"BT_TEST_UNSET">>)).

unset_env_nonexistent_returns_true_test() ->
    os:unsetenv("BT_TEST_NEVER_SET"),
    ?assertEqual(true, beamtalk_system:unsetEnv(<<"BT_TEST_NEVER_SET">>)).

unset_env_non_binary_name_test() ->
    ?assertBtError(type_error, beamtalk_system:unsetEnv(42)).

%%% ============================================================================
%%% setEnv/2 and unsetEnv/1 shims
%%% ============================================================================

set_env_shim_test() ->
    ?assertEqual(true, beamtalk_system:setEnv(<<"BT_TEST_SHIM_SET">>, <<"val">>)),
    ?assertEqual({beamtalk_string, <<"val">>}, beamtalk_system:getEnv(<<"BT_TEST_SHIM_SET">>)),
    os:unsetenv("BT_TEST_SHIM_SET").

unset_env_shim_test() ->
    os:putenv("BT_TEST_SHIM_UNSET", "bye"),
    ?assertEqual(true, beamtalk_system:unsetEnv(<<"BT_TEST_SHIM_UNSET">>)),
    ?assertEqual(nil, beamtalk_system:getEnv(<<"BT_TEST_SHIM_UNSET">>)).

%%% ============================================================================
%%% osPlatform/0
%%% ============================================================================

os_platform_returns_binary_test() ->
    V = beamtalk_system:osPlatform(),
    ?assertMatch({beamtalk_string, _}, V).

os_platform_non_empty_test() ->
    V = beamtalk_system:osPlatform(),
    ?assert(byte_size(element(2, V)) > 0).

%%% ============================================================================
%%% osFamily/0
%%% ============================================================================

os_family_returns_binary_test() ->
    V = beamtalk_system:osFamily(),
    ?assertMatch({beamtalk_string, _}, V).

os_family_known_value_test() ->
    V = beamtalk_system:osFamily(),
    ?assert(V =:= {beamtalk_string, <<"unix">>} orelse V =:= {beamtalk_string, <<"win32">>}).

%%% ============================================================================
%%% architecture/0
%%% ============================================================================

architecture_returns_binary_test() ->
    V = beamtalk_system:architecture(),
    ?assertMatch({beamtalk_string, _}, V).

architecture_non_empty_test() ->
    V = beamtalk_system:architecture(),
    ?assert(byte_size(element(2, V)) > 0).

%%% ============================================================================
%%% hostname/0
%%% ============================================================================

hostname_returns_binary_test() ->
    V = beamtalk_system:hostname(),
    ?assertMatch({beamtalk_string, _}, V).

hostname_non_empty_test() ->
    V = beamtalk_system:hostname(),
    ?assert(byte_size(element(2, V)) > 0).

%% `inet:gethostname/0` is specced to always succeed, so the catch branch in
%% `hostname/0` can only be reached by injecting a failure. Every other `inet`
%% function passes through to the real module.
hostname_failure_result_raises_runtime_error_test() ->
    with_gethostname(fun() -> {error, einval} end, fun() ->
        %% `{ok, _} = {error, einval}` fails to match, so the reason is a badmatch.
        ?assertBtErrorWith(
            runtime_error,
            'System',
            hostname,
            fun(Error) ->
                ?assertEqual(
                    {beamtalk_string, <<"Could not resolve hostname from OS">>},
                    Error#beamtalk_error.hint
                ),
                ?assertMatch(
                    #{class := error, reason := {badmatch, {error, einval}}},
                    Error#beamtalk_error.details
                )
            end,
            beamtalk_system:hostname()
        )
    end).

hostname_failure_throw_raises_runtime_error_test() ->
    with_gethostname(fun() -> throw(resolver_down) end, fun() ->
        ?assertBtErrorWith(
            runtime_error,
            'System',
            hostname,
            fun(Error) ->
                ?assertMatch(
                    #{class := throw, reason := resolver_down},
                    Error#beamtalk_error.details
                )
            end,
            beamtalk_system:hostname()
        )
    end).

with_gethostname(Fun, Body) ->
    ok = meck:new(inet, [unstick, passthrough, no_link]),
    try
        ok = meck:expect(inet, gethostname, Fun),
        Body()
    after
        meck:unload(inet)
    end.

%%% ============================================================================
%%% erlangVersion/0
%%% ============================================================================

erlang_version_returns_binary_test() ->
    V = beamtalk_system:erlangVersion(),
    ?assertMatch({beamtalk_string, _}, V).

erlang_version_non_empty_test() ->
    V = beamtalk_system:erlangVersion(),
    ?assert(byte_size(element(2, V)) > 0).

%%% ============================================================================
%%% pid/0
%%% ============================================================================

pid_positive_test() ->
    V = beamtalk_system:pid(),
    ?assert(V > 0).

%%% ============================================================================
%%% getEnv/1 and getEnv/2 shims (FFI dispatch via first selector keyword)
%%% ============================================================================

get_env_shim_set_variable_test() ->
    os:putenv("BT_TEST_ENV_SHIM", "shim_value"),
    try
        ?assertEqual(
            {beamtalk_string, <<"shim_value">>}, beamtalk_system:getEnv(<<"BT_TEST_ENV_SHIM">>)
        )
    after
        os:unsetenv("BT_TEST_ENV_SHIM")
    end.

get_env_shim_unset_returns_nil_test() ->
    os:unsetenv("BT_TEST_UNSET_SHIM"),
    ?assertEqual(nil, beamtalk_system:getEnv(<<"BT_TEST_UNSET_SHIM">>)).

get_env_shim_default_set_variable_test() ->
    os:putenv("BT_TEST_ENV_SHIM2", "value2"),
    try
        ?assertEqual(
            {beamtalk_string, <<"value2">>},
            beamtalk_system:getEnv(<<"BT_TEST_ENV_SHIM2">>, <<"fallback">>)
        )
    after
        os:unsetenv("BT_TEST_ENV_SHIM2")
    end.

get_env_shim_default_unset_returns_default_test() ->
    os:unsetenv("BT_TEST_UNSET_SHIM2"),
    %% Unset: the default passes through as given (raw in, raw out).
    ?assertEqual(
        {beamtalk_string, <<"fallback">>},
        beamtalk_system:getEnv(<<"BT_TEST_UNSET_SHIM2">>, <<"fallback">>)
    ).

%%% ============================================================================
%%% uniqueId/0
%%% ============================================================================

unique_id_returns_positive_integer_test() ->
    V = beamtalk_system:uniqueId(),
    ?assert(is_integer(V)),
    ?assert(V > 0).

unique_id_monotonic_test() ->
    A = beamtalk_system:uniqueId(),
    B = beamtalk_system:uniqueId(),
    C = beamtalk_system:uniqueId(),
    ?assert(B > A),
    ?assert(C > B).

%%% ============================================================================
%%% halt/0, halt:/1, halt/1 — error paths (non-node-owning context)
%%%
%%% With no workspace recorded (the test environment) or a shared workspace,
%%% no program owns the node, so all halt calls safely raise
%%% #beamtalk_error{kind=unsupported} instead of halting the VM. A program-owned
%%% node (run-mode, escript, release) halts, which EUnit cannot exercise.
%%% ============================================================================

halt_in_shared_workspace_raises_unsupported_test() ->
    Prev = beamtalk_capability:recorded(),
    beamtalk_capability:set(#{mode => workspace, include_compiler => true, node_owning => false}),
    try
        ?assertBtError(unsupported, beamtalk_system:halt(0))
    after
        case Prev of
            none -> beamtalk_capability:clear();
            {ok, Caps} -> beamtalk_capability:set(Caps)
        end
    end.

halt_zero_raises_unsupported_test() ->
    ?assertBtError(unsupported, beamtalk_system:halt()).

halt_colon_valid_code_raises_unsupported_test() ->
    ?assertBtError(unsupported, beamtalk_system:halt(0)).

halt_colon_out_of_range_negative_raises_invalid_argument_test() ->
    ?assertBtError(invalid_argument, beamtalk_system:halt(-1)).

halt_colon_out_of_range_too_large_raises_invalid_argument_test() ->
    ?assertBtError(invalid_argument, beamtalk_system:halt(256)).

halt_colon_non_integer_raises_type_error_test() ->
    ?assertBtError(type_error, beamtalk_system:halt(not_an_integer)).

%%% ============================================================================
%%% platform_name/1 (exported under TEST)
%%% ============================================================================

platform_name_darwin_test() ->
    ?assertEqual(<<"darwin">>, beamtalk_system:platform_name(darwin)).

platform_name_linux_test() ->
    ?assertEqual(<<"linux">>, beamtalk_system:platform_name(linux)).

platform_name_nt_test() ->
    ?assertEqual(<<"win32">>, beamtalk_system:platform_name(nt)).

platform_name_other_atom_test() ->
    ?assertEqual(<<"freebsd">>, beamtalk_system:platform_name(freebsd)).

%%% ============================================================================
%%% maxOpenFiles (BT-6941)
%%% ============================================================================

max_open_files_unknown_test_() ->
    [
        ?_assertEqual(nil, beamtalk_system:max_open_files(OsType, CheckIo))
     || {OsType, CheckIo} <- [
            {{win32, nt}, [[{name, erts_poll}, {max_fds, 1024}]]},
            {{unix, linux}, [[{name, erts_poll}]]},
            {{unix, linux}, []},
            {{unix, linux}, undefined}
        ]
    ].

%%% ============================================================================
%%% Non-ASCII names and values (BT-5737)
%%%
%%% `os:getenv/1` returns code points in a Unicode VM (`+fnu`, always on
%%% Windows) and raw bytes in a Latin-1 VM (`+fnl`, no UTF-8 locale). The
%%% encoding is fixed at VM boot, so each mode is checked in its own fresh node.
%%% ============================================================================

-define(NON_ASCII_VALUE, <<"日本語-é-€"/utf8>>).
%% Not a limit that a machine has by itself.
-define(OPEN_FILES, 200).
-define(NON_ASCII_NAME, <<"BT_TEST_ENV_日本"/utf8>>).

non_ascii_env_test_() ->
    Modes =
        case os:type() of
            %% Windows has no byte-oriented environment: `+fnl` is not a mode.
            {win32, _} -> [{"unicode VM (+fnu)", "+fnu"}];
            _ -> [{"unicode VM (+fnu)", "+fnu"}, {"latin1 VM (+fnl)", "+fnl"}]
        end,
    [
        {Title,
            {setup, fun() -> start_env_node(Flag) end, fun stop_env_node/1, fun(Peer) ->
                [
                    %% BT-6941. Asked here, as this node is one that a test starts anyway.
                    {"maxOpenFiles is the limit the node was started under", fun() ->
                        Expected =
                            case os:type() of
                                {unix, _} -> ?OPEN_FILES;
                                _ -> nil
                            end,
                        ?assertEqual(
                            Expected, peer:call(Peer, beamtalk_system, maxOpenFiles, [])
                        )
                    end},
                    {"getEnv: returns a non-ASCII value the OS holds", fun() ->
                        put_os_env(Peer, <<"BT_TEST_NA_GET">>, ?NON_ASCII_VALUE),
                        ?assertEqual(
                            {beamtalk_string, ?NON_ASCII_VALUE},
                            peer:call(Peer, beamtalk_system, getEnv, [<<"BT_TEST_NA_GET">>])
                        )
                    end},
                    {"getEnv:default: returns a non-ASCII value, not the default", fun() ->
                        put_os_env(Peer, <<"BT_TEST_NA_DEFAULT">>, ?NON_ASCII_VALUE),
                        ?assertEqual(
                            {beamtalk_string, ?NON_ASCII_VALUE},
                            peer:call(Peer, beamtalk_system, getEnv, [
                                <<"BT_TEST_NA_DEFAULT">>, <<"fallback">>
                            ])
                        )
                    end},
                    {"setEnv:value: then getEnv: round-trips a non-ASCII name and value", fun() ->
                        ?assertEqual(
                            true,
                            peer:call(Peer, beamtalk_system, setEnv, [
                                ?NON_ASCII_NAME, ?NON_ASCII_VALUE
                            ])
                        ),
                        ?assertEqual(
                            {beamtalk_string, ?NON_ASCII_VALUE},
                            peer:call(Peer, beamtalk_system, getEnv, [?NON_ASCII_NAME])
                        ),
                        ?assertEqual(
                            true, peer:call(Peer, beamtalk_system, unsetEnv, [?NON_ASCII_NAME])
                        ),
                        ?assertEqual(
                            nil, peer:call(Peer, beamtalk_system, getEnv, [?NON_ASCII_NAME])
                        )
                    end},
                    {"setEnv:value: stores the OS-native form in the node's environment", fun() ->
                        true = peer:call(Peer, beamtalk_system, setEnv, [
                            <<"BT_TEST_NA_OS">>, ?NON_ASCII_VALUE
                        ]),
                        ?assertEqual(
                            peer:call(Peer, os, getenv, [
                                peer:call(Peer, erlang, binary_to_list, [<<"BT_TEST_NA_OS">>])
                            ]),
                            os_form(Peer, ?NON_ASCII_VALUE)
                        )
                    end}
                ]
            end}}
     || {Title, Flag} <- Modes
    ].

non_ascii_env_native_vm_test() ->
    %% The test VM itself, whatever encoding it booted with.
    Name = <<"BT_TEST_NA_NATIVE">>,
    ?assertEqual(true, beamtalk_system:setEnv(Name, ?NON_ASCII_VALUE)),
    ?assertEqual({beamtalk_string, ?NON_ASCII_VALUE}, beamtalk_system:getEnv(Name)),
    ?assertEqual(
        {beamtalk_string, ?NON_ASCII_VALUE}, beamtalk_system:getEnv(Name, <<"fallback">>)
    ),
    beamtalk_system:unsetEnv(Name).

%% On Unix a shell starts it, under a limit of `?OPEN_FILES` open files.
start_env_node(Flag) ->
    Args = [Flag | lists:append([["-pa", P] || P <- code:get_path()])],
    Options = #{
        name => peer:random_name("bt5737"),
        connection => standard_io,
        args => Args,
        wait_boot => 60000
    },
    {ok, Peer, _Node} = peer:start_link(
        case os:type() of
            {unix, _} ->
                Erl = filename:join([code:root_dir(), "bin", "erl"]),
                Limited = "ulimit -n " ++ integer_to_list(?OPEN_FILES) ++ " && exec \"$0\" \"$@\"",
                Options#{exec => {"/bin/sh", ["-c", Limited, Erl]}};
            _ ->
                Options
        end
    ),
    Peer.

stop_env_node(Peer) ->
    peer:stop(Peer).

%% The string an OS-level environment entry holds, in the node's native form.
os_form(Peer, Bin) ->
    case peer:call(Peer, file, native_name_encoding, []) of
        utf8 -> unicode:characters_to_list(Bin);
        latin1 -> binary_to_list(Bin)
    end.

%% Put a variable into the node's environment the way the OS would hand it over:
%% code points in a Unicode VM, UTF-8 bytes in a Latin-1 one.
put_os_env(Peer, Name, Value) ->
    true = peer:call(Peer, os, putenv, [binary_to_list(Name), os_form(Peer, Value)]).

non_ascii_env_invalid_utf8_name_does_not_crash_test() ->
    %% Not valid UTF-8: reaches the OS as raw bytes rather than raising.
    Name = <<255, 254, "BT_TEST_BAD_UTF8">>,
    ?assertEqual(true, beamtalk_system:setEnv(Name, <<"v">>)),
    ?assertEqual({beamtalk_string, <<"v">>}, beamtalk_system:getEnv(Name)),
    beamtalk_system:unsetEnv(Name).
