%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_large_class_reload_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
A changed class of 200 KB reloads with the default install limits (BT-6764).

The generated module carries every method's source. Written a segment per byte,
compiling it took several times the 512 MB an install job may use, so the reload
was refused and the class kept its old code.

The source is mostly comments: they cost what code does as embedded text, and
nothing after that. One load and one changed reload are enough: each is an
install job of its own, with its own limit.
""".

-include_lib("eunit/include/eunit.hrl").

-define(CLASS, "LargeReloadSample").
-define(METHODS, 40).

reload_test_() ->
    {setup, fun start/0, fun stop/1, fun(_) -> fun a_large_class_reloads/0 end}.

fixture_opts() ->
    #{
        workspace_id => <<"large_class_reload_test_ws">>,
        restart => [beamtalk_workspace_shape_store, beamtalk_workspace_findings_store]
    }.

start() ->
    ok = beamtalk_test_recheck_fixtures:setup(fixture_opts()),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    {ok, _} = beamtalk_workspace_install_job_sup:start_link(),
    {ok, _} = beamtalk_workspace_edit_executor:start_link(),
    ok.

stop(_) ->
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup),
    beamtalk_test_recheck_fixtures:teardown(fixture_opts()).

a_large_class_reloads() ->
    ?assertEqual(undefined, application:get_env(beamtalk_workspace, install_job_max_heap_mb)),
    Path = filename:join(
        beamtalk_test_fs:base_dir(), ["large_reload_", beamtalk_test_unique:id(), ".bt"]
    ),
    try
        reload(Path, 1),
        reload(Path, 2)
    after
        file:delete(Path)
    end.

reload(Path, Rev) ->
    Source = source(Rev),
    ?assert(byte_size(Source) >= 200 * 1024),
    ok = file:write_file(Path, Source),
    ?assertMatch({ok, [_]}, beamtalk_repl_loader_reload:reload_class_file(Path)),
    %% The new code is live, and reflection answers the source as written, less
    %% the class body's indent.
    ?assertEqual(Rev, eval("(" ++ ?CLASS ++ " new) step1")),
    ?assertEqual(
        re:replace(method(1, Rev), "^  ", "", [multiline, global, {return, binary}]),
        iolist_to_binary([
            beamtalk_primitive:string_to_binary(eval("(" ++ ?CLASS ++ " >> #step1) source")),
            "\n"
        ])
    ).

eval(Expression) ->
    {ok, Value, _, _, _} = beamtalk_repl_eval:do_eval(Expression, beamtalk_repl_state:new()),
    Value.

source(Rev) ->
    iolist_to_binary([
        "Value subclass: ", ?CLASS, "\n\n", [[method(N, Rev), "\n"] || N <- lists:seq(1, ?METHODS)]
    ]).

method(N, Rev) ->
    Comment = <<"    // A line of prose, with a \"quote\", a \\ and an accent: café.\n"/utf8>>,
    iolist_to_binary([
        io_lib:format("  step~b -> Integer =>\n", [N]),
        binary:copy(Comment, 80),
        io_lib:format("    ~b\n", [Rev])
    ]).
