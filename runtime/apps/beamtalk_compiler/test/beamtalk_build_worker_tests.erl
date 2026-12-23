%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_build_worker_tests).

-moduledoc """
Tests for beamtalk_build_worker (ADR 0022, Phase 3).

Tests the batch compiler worker's in-memory compilation pipeline,
file I/O, and parallel worker management.
""".

-include_lib("eunit/include/eunit.hrl").

temp_file_matches_shared_conformance_fixture_test() ->
    #{<<"written">> := Written} = beamtalk_test_corpus:load_json_fixture([
        "tests", "conformance", "beam_temp_name_conformance.json"
    ]),
    ?assert(length(Written) > 0),
    lists:foreach(
        fun(#{<<"beam">> := Beam, <<"pid">> := Pid, <<"temp">> := Temp}) ->
            ?assertEqual(
                binary_to_list(Temp),
                beamtalk_build_worker:temp_file(binary_to_list(Beam), integer_to_list(Pid))
            )
        end,
        Written
    ).

%%% ---------------------------------------------------------------
%%% compile_core_erlang/1 — pure function, no port or binary needed
%%% ---------------------------------------------------------------

compile_core_erlang_test_() ->
    beamtalk_test_core_erlang:compile_tests(
        fun beamtalk_build_worker:compile_core_erlang/1,
        #{valid => test_build_worker_mod, unbound_var => bt_bw_unbound_var, warn => bt_bw_warn_test}
    ).

%% Compiled module is loadable and executable.
compile_core_erlang_loadable_test() ->
    CoreErlang = valid_core_erlang_source(),
    {ok, ModuleName, Binary} = beamtalk_build_worker:compile_core_erlang(CoreErlang),
    {module, ModuleName} = code:load_binary(ModuleName, "", Binary),
    Result = ModuleName:hello(),
    beamtalk_test_module:unload(ModuleName),
    ?assertEqual(world, Result).

%% Core Erlang that scans and parses but fails compile:forms (exports foo/0,
%% defines bar/0) → {error, Errors, _Warnings} → covers compile_core_forms line 313.
compile_core_erlang_compile_error_test() ->
    CoreErlang =
        <<
            "module 'bt_bw_compile_err' ['foo'/0]\n"
            "  attributes []\n"
            "  'bar'/0 = fun () -> 'world'\n"
            "end\n"
        >>,
    Result = beamtalk_build_worker:compile_core_erlang(CoreErlang),
    ?assertMatch({error, {core_compile_error, _}}, Result).

%% Review finding (#3997): beamtalk_build_worker and beamtalk_compiler_server
%% both drop Warnings on the error path, reasoning (in each
%% one's own comment) that Warnings is unconditionally [] whenever Errors
%% is non-empty for this from_core pipeline — because core_lint_module is
%% literally the FIRST pass in core_passes(non_verified_core), before
%% sys_core_prepare/sys_core_fold/anything else that can emit a warning,
%% and compile:forms aborts on its first failing pass. Pins that OTP
%% behavior directly (independent of the beamtalk_build_worker wrapper,
%% which doesn't expose Warnings) with a module shaped to trigger BOTH a
%% core_lint error (foo/1's unbound 'State') AND a sys_core_fold warning
%% (bar/0's discarded call result) if the pipeline reached the later pass
%% — so a future OTP pass-order change that made this assumption false
%% would fail this test, not silently lose warning information in
%% production.
compile_forms_error_implies_no_warnings_test() ->
    CoreErlang = error_and_would_be_warning_core_erlang_source(),
    CoreErlangStr = binary_to_list(CoreErlang),
    {ok, Tokens, _} = core_scan:string(CoreErlangStr),
    {ok, CoreModule} = core_parse:parse(Tokens),
    %% compile:forms kept: pins OTP's own from_core error/warning return shape.
    Result = compile:forms(CoreModule, [
        from_core, binary, return_errors, return_warnings, debug_info, clint
    ]),
    ?assertMatch({error, [_ | _], []}, Result).

%% Core Erlang that combines the two shapes above (unbound_var_core_erlang_source
%% / warning_core_erlang_source) into ONE module: foo/1 has an unbound
%% variable (core_lint error); bar/0 discards a call's result via a `do'
%% sequence (a sys_core_fold warning, IF that pass ever ran).
error_and_would_be_warning_core_erlang_source() ->
    <<
        "module 'bt_bw_err_and_warn' ['foo'/1, 'bar'/0]\n"
        "  attributes []\n"
        "  'foo'/1 = fun (X) ->\n"
        "    let Y = call 'erlang':'+' (X, State)\n"
        "    in Y\n"
        "  'bar'/0 =\n"
        "    fun () ->\n"
        "        do\n"
        "            call 'erlang':'+' (1, 2)\n"
        "        'ok'\n"
        "end\n"
    >>.

%%% ---------------------------------------------------------------
%%% compile_core_file/2 — reads file, compiles, writes .beam
%%% ---------------------------------------------------------------

compile_core_file_test_() ->
    {setup, fun setup_temp_dir/0, fun cleanup_temp_dir/1, fun(TmpDir) ->
        [
            {"compiles a valid .core file to .beam", fun() -> compile_core_file_valid(TmpDir) end},
            {"a reader of the old .beam never sees part of the new one", fun() ->
                compile_core_file_replaces_whole_file(TmpDir)
            end},
            {"returns error for missing .core file", fun() -> compile_core_file_missing(TmpDir) end},
            {"returns error for invalid .core content", fun() ->
                compile_core_file_invalid(TmpDir)
            end}
        ]
    end}.

compile_core_file_valid(TmpDir) ->
    CoreFile = filename:join(TmpDir, "test_build_worker_mod.core"),
    OutDir = filename:join(TmpDir, "ebin"),
    ok = filelib:ensure_dir(filename:join(OutDir, "dummy")),
    ok = file:write_file(CoreFile, valid_core_erlang_source()),
    {ok, test_build_worker_mod} = beamtalk_build_worker:compile_core_file(CoreFile, OutDir),
    BeamFile = filename:join(OutDir, "test_build_worker_mod.beam"),
    ?assert(filelib:is_regular(BeamFile)).

%% A reader that opened the file before the rebuild still reads all of the old one: the
%% rebuild puts a new file in its place instead of truncating the one being read.
compile_core_file_replaces_whole_file(TmpDir) ->
    CoreFile = filename:join(TmpDir, "test_build_worker_mod.core"),
    OutDir = filename:join(TmpDir, "replace_ebin"),
    ok = filelib:ensure_dir(filename:join(OutDir, "dummy")),
    ok = file:write_file(CoreFile, valid_core_erlang_source()),
    BeamFile = filename:join(OutDir, "test_build_worker_mod.beam"),
    Old = binary:copy(<<"old">>, 10000),
    ok = file:write_file(BeamFile, Old),
    {ok, Reader} = file:open(BeamFile, [read, raw, binary]),
    {ok, First} = file:read(Reader, 10),
    {ok, test_build_worker_mod} = beamtalk_build_worker:compile_core_file(CoreFile, OutDir),
    {ok, Rest} = file:read(Reader, byte_size(Old)),
    ok = file:close(Reader),
    ?assertEqual(Old, <<First/binary, Rest/binary>>),
    ?assertMatch({ok, <<"FOR1", _/binary>>}, file:read_file(BeamFile)),
    %% No temporary file is left behind.
    ?assertEqual({ok, ["test_build_worker_mod.beam"]}, file:list_dir(OutDir)).

compile_core_file_missing(TmpDir) ->
    OutDir = filename:join(TmpDir, "ebin"),
    ok = filelib:ensure_dir(filename:join(OutDir, "dummy")),
    Result = beamtalk_build_worker:compile_core_file("/nonexistent/file.core", OutDir),
    ?assertEqual(error, Result).

compile_core_file_invalid(TmpDir) ->
    CoreFile = filename:join(TmpDir, "bad.core"),
    OutDir = filename:join(TmpDir, "ebin"),
    ok = filelib:ensure_dir(filename:join(OutDir, "dummy")),
    ok = file:write_file(CoreFile, <<"not core erlang">>),
    Result = beamtalk_build_worker:compile_core_file(CoreFile, OutDir),
    ?assertEqual(error, Result).

%% Core Erlang that passes scan/parse but fails core_lint (unbound variable)
%% exercises the {error, {core_compile_error, ...}} arm of compile_core_file/2
%% and the `describe_compile_error({core_compile_error, ...})` clause (line 334).
compile_core_file_compile_error_test_() ->
    {setup, fun setup_temp_dir/0, fun cleanup_temp_dir/1, fun(TmpDir) ->
        fun() ->
            CoreFile = filename:join(TmpDir, "unbound_var.core"),
            OutDir = filename:join(TmpDir, "ebin"),
            ok = filelib:ensure_dir(filename:join(OutDir, "dummy")),
            ok = file:write_file(CoreFile, unbound_var_core_erlang_source()),
            Result = beamtalk_build_worker:compile_core_file(CoreFile, OutDir),
            ?assertEqual(error, Result),
            BeamFile = filename:join(OutDir, "bt_bw_unbound_var.beam"),
            ?assertNot(filelib:is_regular(BeamFile))
        end
    end}.

%% A regular file at the output-dir path makes file:write_file/2 fail with
%% enotdir, exercising the {error, WriteReason} arm of compile_core_file/2
%% (lines 210, 217).
compile_core_file_write_error_test_() ->
    {setup, fun setup_temp_dir/0, fun cleanup_temp_dir/1, fun(TmpDir) ->
        fun() ->
            CoreFile = filename:join(TmpDir, "test_build_worker_mod.core"),
            ok = file:write_file(CoreFile, valid_core_erlang_source()),
            BlockingFile = filename:join(TmpDir, "blocking_dir"),
            ok = file:write_file(BlockingFile, <<>>),
            Result = beamtalk_build_worker:compile_core_file(CoreFile, BlockingFile),
            ?assertEqual(error, Result)
        end
    end}.

%%% ---------------------------------------------------------------
%%% compile_modules/2 — parallel worker pool
%%% ---------------------------------------------------------------

compile_modules_test_() ->
    {setup, fun setup_temp_dir/0, fun cleanup_temp_dir/1, fun(TmpDir) ->
        [
            {"compiles multiple .core files in parallel", fun() ->
                compile_modules_batch(TmpDir)
            end},
            {"returns error for invalid output directory", fun() ->
                compile_modules_bad_outdir()
            end},
            {"handles mix of valid and invalid files", fun() -> compile_modules_mixed(TmpDir) end}
        ]
    end}.

compile_modules_batch(TmpDir) ->
    OutDir = filename:join(TmpDir, "batch_out"),
    CoreFile1 = filename:join(TmpDir, "mod_a.core"),
    CoreFile2 = filename:join(TmpDir, "mod_b.core"),
    ok = file:write_file(CoreFile1, core_erlang_module(mod_a)),
    ok = file:write_file(CoreFile2, core_erlang_module(mod_b)),
    {ok, Modules} = beamtalk_build_worker:compile_modules(OutDir, [CoreFile1, CoreFile2]),
    ?assertEqual(2, length(Modules)),
    ?assert(lists:member(mod_a, Modules)),
    ?assert(lists:member(mod_b, Modules)).

compile_modules_bad_outdir() ->
    %% Create a regular file — compile_modules can't create a directory inside a file
    TmpDir = setup_temp_dir(),
    try
        BlockingFile = filename:join(TmpDir, "not_a_dir"),
        ok = file:write_file(BlockingFile, <<>>),
        BadOutDir = filename:join(BlockingFile, "ebin"),
        Result = beamtalk_build_worker:compile_modules(BadOutDir, ["dummy.core"]),
        ?assertEqual(error, Result)
    after
        cleanup_temp_dir(TmpDir)
    end.

compile_modules_mixed(TmpDir) ->
    OutDir = filename:join(TmpDir, "mixed_out"),
    GoodFile = filename:join(TmpDir, "good.core"),
    BadFile = filename:join(TmpDir, "bad.core"),
    ok = file:write_file(GoodFile, core_erlang_module(good)),
    ok = file:write_file(BadFile, <<"not valid core erlang">>),
    %% Should return error since one file failed
    Result = beamtalk_build_worker:compile_modules(OutDir, [GoodFile, BadFile]),
    ?assertEqual(error, Result).

%%% ---------------------------------------------------------------
%%% compile_modules/3 — extra compile options (BT-5993 dev profile)
%%% ---------------------------------------------------------------

compile_modules_extra_opts_test_() ->
    {setup, fun setup_temp_dir/0, fun cleanup_temp_dir/1, fun(TmpDir) ->
        [
            {"no_ssa_opt compiles a loadable module that behaves the same", fun() ->
                OutDir = filename:join(TmpDir, "extra_ok_out"),
                CoreFile = filename:join(TmpDir, "bt_bw_extra_ok.core"),
                ok = file:write_file(CoreFile, core_erlang_module(bt_bw_extra_ok)),
                ?assertEqual(
                    {ok, [bt_bw_extra_ok]},
                    beamtalk_build_worker:compile_modules(OutDir, [CoreFile], [no_ssa_opt])
                ),
                {ok, Bin} = file:read_file(filename:join(OutDir, "bt_bw_extra_ok.beam")),
                {module, bt_bw_extra_ok} = code:load_binary(bt_bw_extra_ok, "", Bin),
                Result = bt_bw_extra_ok:hello(),
                beamtalk_test_module:unload(bt_bw_extra_ok),
                ?assertEqual(ok, Result)
            end},
            {"an option outside the allowed set is rejected before anything compiles", fun() ->
                OutDir = filename:join(TmpDir, "extra_bad_out"),
                CoreFile = filename:join(TmpDir, "bt_bw_extra_bad.core"),
                ok = file:write_file(CoreFile, core_erlang_module(bt_bw_extra_bad)),
                ?assertEqual(
                    error,
                    beamtalk_build_worker:compile_modules(OutDir, [CoreFile], [{outdir, "/x"}])
                ),
                ?assertNot(filelib:is_regular(filename:join(OutDir, "bt_bw_extra_bad.beam")))
            end}
        ]
    end}.

%%% ---------------------------------------------------------------
%%% handle_read_specs/1 — {read_specs, BeamFiles} command
%%% ---------------------------------------------------------------

%% Empty file list still emits a result-ok line.
handle_read_specs_empty_test() ->
    ?assertEqual(ok, beamtalk_build_worker:handle_read_specs([])).

%% A readable .beam exercises the {ok, Specs} branch and a missing .beam
%% exercises the per-module {error, Reason} warning branch. The batch still
%% completes with result-ok (per-module errors are warnings, not fatal).
%% We compile a real .beam to a temp dir rather than using code:which/1, which
%% returns the atom `cover_compiled` for cover-instrumented modules.
handle_read_specs_mixed_test_() ->
    {setup, fun setup_temp_dir/0, fun cleanup_temp_dir/1, fun(TmpDir) ->
        fun() ->
            OutDir = filename:join(TmpDir, "specs_ebin"),
            ok = filelib:ensure_dir(filename:join(OutDir, "dummy")),
            CoreFile = filename:join(TmpDir, "test_build_worker_mod.core"),
            ok = file:write_file(CoreFile, valid_core_erlang_source()),
            {ok, _} = beamtalk_build_worker:compile_core_file(CoreFile, OutDir),
            BeamFile = filename:join(OutDir, "test_build_worker_mod.beam"),
            ?assert(filelib:is_regular(BeamFile)),
            %% A path under TmpDir that we never create exercises the per-module
            %% {error, Reason} branch without hardcoding an absolute path.
            MissingBeam = filename:join(TmpDir, "missing.beam"),
            Result = beamtalk_build_worker:handle_read_specs([BeamFile, MissingBeam]),
            ?assertEqual(ok, Result)
        end
    end}.

%% A non-list argument makes read_specs_batch/1 raise inside lists:map, which
%% the handler's try/catch turns into a result-error line.
handle_read_specs_crash_caught_test() ->
    ?assertEqual(ok, beamtalk_build_worker:handle_read_specs(not_a_list)).

%%% ---------------------------------------------------------------
%%% main/0 — run in a node of its own, as the CLI does
%%% ---------------------------------------------------------------

%% A file name that is no string crashes the compile worker. The node must end
%% with an error: left running, it keeps its stdout open and the build hangs.
main_ends_the_node_when_a_worker_crashes_test_() ->
    {setup, fun setup_temp_dir/0, fun cleanup_temp_dir/1, fun(TmpDir) ->
        fun() ->
            {Status, Output} = run_main(io_lib:format("{~tp,[{no_path}]}.~n", [TmpDir])),
            ?assertEqual(1, Status),
            ?assertNotEqual(nomatch, string:find(Output, "the build worker crashed"))
        end
    end}.

run_main(Request) ->
    Port = open_port({spawn_executable, os:find_executable("erl")}, [
        {args, [
            "-noshell",
            "-pa",
            filename:join(code:lib_dir(beamtalk_compiler), "ebin"),
            "-s",
            "beamtalk_build_worker",
            "main"
        ]},
        exit_status,
        stderr_to_stdout,
        binary
    ]),
    {os_pid, OsPid} = erlang:port_info(Port, os_pid),
    port_command(Port, unicode:characters_to_binary(Request)),
    collect_port(Port, OsPid, <<>>).

collect_port(Port, OsPid, Acc) ->
    receive
        {Port, {data, Data}} -> collect_port(Port, OsPid, <<Acc/binary, Data/binary>>);
        {Port, {exit_status, Status}} -> {Status, Acc}
    after 4000 ->
        _ = os:cmd("kill -9 " ++ integer_to_list(OsPid)),
        {still_running, Acc}
    end.

%% Paths outside Latin-1 (`~s` raised badarg on them, BT-6945). The directory
%% does not exist: a node with Latin-1 file names could not create it.
compile_core_file_error_names_a_non_latin1_path_test_() ->
    {setup, fun setup_temp_dir/0, fun cleanup_temp_dir/1, fun(TmpDir) ->
        fun() ->
            Dir = filename:join(TmpDir, [26085, 26412]),
            Missing = filename:join(Dir, "missing.core"),
            ?assertEqual(error, beamtalk_build_worker:compile_core_file(Missing, TmpDir)),
            Core = filename:join(TmpDir, "test_build_worker_mod.core"),
            ok = file:write_file(Core, valid_core_erlang_source()),
            ?assertEqual(error, beamtalk_build_worker:compile_core_file(Core, Dir))
        end
    end}.

%%% ---------------------------------------------------------------
%%% Helpers
%%% ---------------------------------------------------------------

setup_temp_dir() ->
    TmpDir = filename:join([
        binary_to_list(element(2, beamtalk_file:'tempDirectory'())),
        "beamtalk_build_worker_test_" ++
            beamtalk_test_unique:id()
    ]),
    ok = filelib:ensure_dir(filename:join(TmpDir, "dummy")),
    TmpDir.

cleanup_temp_dir(TmpDir) ->
    remove_dir_recursive(TmpDir).

remove_dir_recursive(Dir) ->
    case file:list_dir(Dir) of
        {ok, Files} ->
            lists:foreach(
                fun(F) ->
                    Path = filename:join(Dir, F),
                    case filelib:is_dir(Path) of
                        true -> remove_dir_recursive(Path);
                        false -> file:delete(Path)
                    end
                end,
                Files
            ),
            file:del_dir(Dir),
            ok;
        {error, _} ->
            ok
    end.

valid_core_erlang_source() ->
    beamtalk_test_core_erlang:valid_source(test_build_worker_mod).

unbound_var_core_erlang_source() ->
    beamtalk_test_core_erlang:unbound_var_source(bt_bw_unbound_var).

warning_core_erlang_source() ->
    beamtalk_test_core_erlang:warning_source(bt_bw_warn_test).

%% Generate a Core Erlang module with a given name.
core_erlang_module(Name) ->
    NameBin = atom_to_binary(Name, utf8),
    <<"module '", NameBin/binary,
        "' ['hello'/0]\n"
        "  attributes []\n"
        "  'hello'/0 = fun () -> 'ok'\n"
        "end\n">>.
