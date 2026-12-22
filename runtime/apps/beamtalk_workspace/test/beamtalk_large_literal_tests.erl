%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_large_literal_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
A 200 KB string literal compiles within the default install limit (BT-6786).

Written a segment per byte, the scan of the generated code alone took several
times the 512 MB an install job may use. The literal appears in a class that is
reloaded, and in REPL expressions, whose text the generated module also carries.
An eval has no heap limit of its own, so these run one in a process given the
install job's.
""".

-include_lib("eunit/include/eunit.hrl").

-define(CLASS, "LargeLiteralSample").
%% 200 KB: `?COUNT' of `?SENTENCE', which has what a Core Erlang string escapes.
%% A Beamtalk literal reads each of its two escapes as one character.
-define(SENTENCE, "A line of text with a \\\\ and a tab\\t in it. ").
-define(COUNT, 4700).
%% The default of `install_job_max_heap_mb`.
-define(LIMIT_MB, 512).

literal_test_() ->
    {setup, fun start/0, fun stop/1, [
        {timeout, 30, fun a_class_with_a_large_literal_reloads/0},
        {timeout, 30, fun a_large_repl_expression_evaluates/0},
        {timeout, 30, fun a_large_class_builder_block_registers/0}
    ]}.

fixture_opts() ->
    #{
        workspace_id => <<"large_literal_test_ws">>,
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

a_class_with_a_large_literal_reloads() ->
    ?assertEqual(undefined, application:get_env(beamtalk_workspace, install_job_max_heap_mb)),
    Path = filename:join(
        beamtalk_test_fs:base_dir(), ["large_literal_", beamtalk_test_unique:id(), ".bt"]
    ),
    Text = text(),
    Pattern = binary:copy(<<"pattern. ">>, 200),
    try
        ok = file:write_file(Path, [
            "Value subclass: ",
            ?CLASS,
            "\n\n",
            "  class blob => \"",
            Text,
            "\"\n\n",
            "  text => \"",
            Text,
            "\"\n\n",
            "  pieces => #(\"",
            Text,
            "\", \"short\")\n\n",
            "  interpolated: n => \"",
            Text,
            "{n}\"\n\n",
            %% A pattern keeps a segment per byte, so it is only large enough
            %% to be past where an expression changes form.
            "  matches => \"",
            Pattern,
            "\" match: [\"",
            Pattern,
            "\" -> 1; _ -> 0]\n"
        ]),
        ?assertMatch({ok, [_]}, beamtalk_repl_loader_reload:reload_class_file(Path)),
        ?assertEqual(size_of_text(), eval(["(", ?CLASS, " new) text size"])),
        ?assertEqual(size_of_text(), eval([?CLASS, " blob size"])),
        ?assertEqual(size_of_text(), eval(["(", ?CLASS, " new) pieces first size"])),
        ?assertEqual(size_of_text() + 1, eval(["((", ?CLASS, " new) interpolated: 7) size"])),
        ?assertEqual(1, eval(["(", ?CLASS, " new) matches"]))
    after
        file:delete(Path)
    end.

a_large_repl_expression_evaluates() ->
    Text = text(),
    ?assertEqual(size_of_text(), limited(fun() -> eval(["\"", Text, "\" size"]) end)).

a_large_class_builder_block_registers() ->
    Text = text(),
    Name = "LargeBuilderSample",
    ?assertEqual(
        size_of_text(),
        limited(fun() ->
            _ = eval([
                "Object classBuilder name: #",
                Name,
                "; methods: #{#text => [:self | \"",
                Text,
                "\"]}; register"
            ]),
            eval(["(", Name, " new) text size"])
        end)
    ).

text() ->
    binary:copy(<<?SENTENCE>>, ?COUNT).

size_of_text() ->
    ?COUNT * (length(?SENTENCE) - 2).

eval(Expression) ->
    Text = unicode:characters_to_list(Expression),
    {ok, Value, _, _, _} = beamtalk_repl_eval:do_eval(Text, beamtalk_repl_state:new()),
    Value.

%% Runs `Fun` in a process that is killed past the install job's heap limit.
limited(Fun) ->
    Words = ?LIMIT_MB * 1024 * 1024 div erlang:system_info(wordsize),
    {_, Ref} = spawn_opt(fun() -> exit({done, Fun()}) end, [
        monitor,
        {max_heap_size, #{size => Words, kill => true, error_logger => false}}
    ]),
    receive
        {'DOWN', Ref, process, _, {done, Result}} -> Result;
        {'DOWN', Ref, process, _, Reason} -> {failed, Reason}
    end.
