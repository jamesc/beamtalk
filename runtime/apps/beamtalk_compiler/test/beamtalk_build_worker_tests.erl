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
%%% The version of the protocol (BT-7337)
%%% ---------------------------------------------------------------

protocol_matches_shared_conformance_fixture_test() ->
    #{
        <<"first_line">> := FirstLine,
        <<"compile">> := #{
            <<"output_dir">> := OutDir, <<"files">> := CoreFiles, <<"request">> := Compile
        },
        <<"read_specs">> := #{<<"files">> := BeamFiles, <<"request">> := ReadSpecs},
        <<"module">> := #{<<"name">> := Name, <<"pid">> := Pid, <<"line">> := ModuleLine},
        <<"specs_module">> := #{
            <<"name">> := SpecsName, <<"specs">> := Specs, <<"line">> := SpecsLine
        },
        <<"results">> := Results
    } = beamtalk_test_corpus:load_json_fixture([
        "tests", "conformance", "build_worker_protocol_conformance.json"
    ]),
    Strings = fun(Files) -> [binary_to_list(File) || File <- Files] end,
    ?assertEqual(
        <<FirstLine/binary, "\n">>, list_to_binary(beamtalk_build_worker:version_line())
    ),
    ?assertEqual(
        {compile, binary_to_list(OutDir), Strings(CoreFiles)},
        beamtalk_build_worker:parse_request(Compile)
    ),
    ?assertEqual(
        {read_specs, Strings(BeamFiles)}, beamtalk_build_worker:parse_request(ReadSpecs)
    ),
    ?assertEqual(
        <<ModuleLine/binary, "\n">>,
        list_to_binary(
            beamtalk_build_worker:module_line(binary_to_atom(Name), integer_to_list(Pid))
        )
    ),
    ?assertEqual(
        <<SpecsLine/binary, "\n">>,
        iolist_to_binary(beamtalk_build_worker:specs_line(SpecsName, Specs))
    ),
    [
        ?assertEqual(
            <<
                (maps:get(atom_to_binary(Result), maps:get(atom_to_binary(Kind), Results)))/binary,
                "\n"
            >>,
            list_to_binary(beamtalk_build_worker:result_line(Kind, Result))
        )
     || Kind <- [compile, read_specs], Result <- [ok, error]
    ].

%% The program finds the other version in the answer. Nothing is compiled for it. A case isn't
%% named by its request: the random directory in it differs in each run, and the nightly
%% compares the names of two runs.
a_request_of_another_build_compiles_nothing_test_() ->
    {setup, fun setup_temp_dir/0, fun cleanup_temp_dir/1, fun(TmpDir) ->
        CoreFile = filename:join(TmpDir, "test_build_worker_mod.core"),
        OutDir = filename:join(TmpDir, "ebin"),
        Compile = io_lib:format("{~tp,[~tp]}", [OutDir, CoreFile]),
        ReadSpecs = "{read_specs,[]}",
        Version = beamtalk_build_worker:version_line(),
        [
            {Name, fun() ->
                ok = file:write_file(CoreFile, valid_core_erlang_source()),
                Line = unicode:characters_to_binary([Request, ".\n"]),
                ?assertEqual(Answer, beamtalk_build_worker:handle_request(Line)),
                ?assertNot(filelib:is_file(OutDir))
            end}
         || {Name, Request, Answer} <- [
                {"compile, version 2", ["{build_worker,2,", Compile, "}"], Version},
                {"read_specs, version 2", ["{build_worker,2,", ReadSpecs, "}"], Version},
                {"a later request, version 2", "{build_worker,2,{a,later,request}}", Version},
                %% From before the version: the result line that such a program waits for.
                {"compile, no version", Compile, "beamtalk-compile-result-error\n"},
                {"read_specs, no version", ReadSpecs, "beamtalk-specs-result-error\n"}
            ]
        ]
    end}.

%% A program from before the version shows what the worker wrote to stderr. `run_main/1' leaves
%% stdin open, so a second request ends the node: a file name that is no string crashes it.
an_older_program_is_told_what_to_do_test_() ->
    {setup, fun setup_temp_dir/0, fun cleanup_temp_dir/1, fun(TmpDir) ->
        fun() ->
            {_Status, Output} = run_main(
                io_lib:format("{read_specs,[]}.~n{build_worker,1,{~tp,[{no_path}]}}.~n", [TmpDir])
            ),
            lists:foreach(
                fun(Part) -> ?assertNotEqual(nomatch, string:find(Output, Part)) end,
                ["older than its runtime", "beamtalk_build_worker.beam", "just build"]
            )
        end
    end}.

%% The version comes first here too, so the program doesn't take the refusal for a runtime of
%% another build. The second request ends the node, as above.
input_that_is_no_request_is_refused_with_the_version_test_() ->
    {setup, fun setup_temp_dir/0, fun cleanup_temp_dir/1, fun(TmpDir) ->
        fun() ->
            {_Status, Output} = run_main(
                io_lib:format("no request.~n{build_worker,1,{~tp,[{no_path}]}}.~n", [TmpDir])
            ),
            %% A Windows node ends its lines with `\r\n'.
            Lines = [string:trim(L) || L <- binary:split(Output, <<"\n">>, [global])],
            ?assertMatch(
                [<<"beamtalk-worker-protocol:1">>, <<"beamtalk-compile-result-error">> | _], Lines
            ),
            ?assertNotEqual(nomatch, string:find(Output, "Invalid input format"))
        end
    end}.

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
%%% compile_core_file/2 — reads file, compiles, stages the .beam
%%% ---------------------------------------------------------------

compile_core_file_test_() ->
    {setup, fun setup_temp_dir/0, fun cleanup_temp_dir/1, fun(TmpDir) ->
        [
            {"stages the beam of a valid .core file", fun() -> compile_core_file_valid(TmpDir) end},
            {"leaves the old .beam to the CLI", fun() ->
                compile_core_file_keeps_the_old_beam(TmpDir)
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
    Staged = beamtalk_build_worker:staged_beam(OutDir, test_build_worker_mod),
    ?assertMatch({ok, <<"FOR1", _/binary>>}, file:read_file(Staged)).

%% The worker doesn't touch the beam that a running node may load: on Windows it could not
%% replace it in one step (BT-7325).
compile_core_file_keeps_the_old_beam(TmpDir) ->
    CoreFile = filename:join(TmpDir, "test_build_worker_mod.core"),
    OutDir = filename:join(TmpDir, "replace_ebin"),
    ok = filelib:ensure_dir(filename:join(OutDir, "dummy")),
    ok = file:write_file(CoreFile, valid_core_erlang_source()),
    BeamFile = filename:join(OutDir, "test_build_worker_mod.beam"),
    ok = file:write_file(BeamFile, <<"old">>),
    {ok, test_build_worker_mod} = beamtalk_build_worker:compile_core_file(CoreFile, OutDir),
    ?assertEqual({ok, <<"old">>}, file:read_file(BeamFile)).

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
            ?assertEqual({ok, []}, file:list_dir(OutDir))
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
    ?assertEqual(error, Result),
    %% Nor is the good one's staged beam left behind.
    ?assertEqual({ok, []}, file:list_dir(OutDir)).

%%% ---------------------------------------------------------------
%%% Results of compiled code (BT-7052)
%%% ---------------------------------------------------------------

%% A `case' that gives two values, the second of which nothing reads. `f' is the
%% smallest function that OTP miscompiles with `no_ssa_opt'; `g' is the shape of a method
%% with `#(a | r) := l. a' (whether it goes wrong depends on the variable names).
unused_case_value_test() ->
    Core =
        <<
            "module 'bt_bw_unused_value' ['f'/1, 'g'/2] attributes []\n"
            "'f'/1 = fun (M) ->\n"
            "  let <Ok, N> = case M of\n"
            "    <{'ok', F}> when 'true' -> <'yes', F>\n"
            "    <_X> when 'true' -> <'none', 'nil'>\n"
            "  end in {Ok}\n"
            "'g'/2 = fun (Self, L) ->\n"
            "  let <A, R> = case L of\n"
            "    <[A|R]> when 'true' -> <A, R>\n"
            "    <_X> when 'true' ->\n"
            "      let E = call 'beamtalk_error':'new'('pattern_mismatch', 'Object')\n"
            "      in let D = call 'beamtalk_error':'with_details'(E, ~{'value' => L}~)\n"
            "      in call 'beamtalk_error':'raise'(D)\n"
            "  end in A\n"
            "end\n"
        >>,
    {ok, Mod, Bin} = beamtalk_build_worker:compile_core_erlang(Core),
    ?assertEqual({yes}, call_loaded(Mod, Bin, f, [{ok, 1}])),
    ?assertEqual({none}, call_loaded(Mod, Bin, f, [error])),
    ?assertEqual(1, call_loaded(Mod, Bin, g, [self, [1, 2, 3]])).

%% Beamtalk programs with a wrong result in a default build before BT-7052, and
%% others that bind several values at once. Every build compiles with the options
%% of this worker, so what holds here holds for `build', `run', `test' and a
%% project that the REPL loads.
program_results_test_() ->
    {setup, fun beamtalk_test_boot:compiler/0, [
        {lists:flatten(io_lib:format("~ts, x = ~tp", [Source, X])), fun() ->
            Module = <<"bt_bw_program_results">>,
            {ok, Core, _Warnings, _} =
                beamtalk_compiler:compile_expression(Source, Module, [<<"x">>]),
            {ok, Mod, Bin} = beamtalk_build_worker:compile_core_erlang(Core),
            {Result, _Bindings} = call_loaded(Mod, Bin, eval, [#{x => X}]),
            ?assertEqual(Expected, Result)
        end}
     || {Source, Cases} <- programs(),
        {X, Expected} <- Cases
    ]}.

programs() ->
    N = fun(V) -> #{n => V} end,
    [
        %% The program of the issue: guards that fall through.
        {
            <<
                "x match: [#{?#n => n :: Integer} when: [n =:= nil] -> #absent; "
                "#{?#n => n :: Integer} when: [n > 5] -> #big; "
                "#{?#n => n :: Integer} -> #small; _ -> #other]"
            >>,
            [{N(2), small}, {N(9), big}, {#{}, absent}, {N(a), other}, {3, other}]
        },
        %% Optional keys whose variable the arm does not read.
        {
            <<"x match: [#{?#n => n :: Integer} -> #int; _ -> #other]">>,
            [{N(2), int}, {#{}, int}, {N(a), other}]
        },
        {
            <<"x match: [#{?#n => n :: Integer = 7} -> #int; _ -> #other]">>,
            [{N(2), int}, {#{}, int}, {N(a), other}]
        },
        {
            <<"x match: [#{?#n => n :: Integer, ?#m => m :: Integer} -> n; _ -> #other]">>,
            [{N(2), 2}, {#{n => 2, m => 3}, 2}, {#{m => a}, other}]
        },
        {
            <<"x match: [#{#k => k, ?#n => n :: Integer} -> k; _ -> #other]">>,
            [{#{k => 1, n => 2}, 1}, {#{k => 1}, 1}, {#{k => 1, n => a}, other}]
        },
        %% List destructuring that reads only some of its variables.
        {<<"[:l | #(a | r) := l. a] value: x">>, [{[1, 2, 3], 1}]},
        {<<"[:l | #(a | r) := l. r] value: x">>, [{[1, 2, 3], [2, 3]}]},
        {<<"[:l | #(a | _r) := l. a] value: x">>, [{[1, 2, 3], 1}]},
        {<<"[:l | #(a | _) := l. a] value: x">>, [{[1, 2, 3], 1}]},
        {<<"[:l | #(_ | r) := l. r] value: x">>, [{[1, 2, 3], [2, 3]}]},
        {<<"[:l | #(a, b | _r) := l. b] value: x">>, [{[1, 2, 3], 2}]},
        %% A `match:` in an arm, and an arm that falls through after binding.
        {
            <<
                "x match: [#(a, b) when: [a > 1] -> (b match: [#(c, d) -> c; q -> #inner]); "
                "#(a, b) -> a; _ -> #none]"
            >>,
            [{[3, [7, 8]], 7}, {[3, 4], inner}, {[1, 2], 1}, {[], none}]
        },
        %% Locals written in the branches of a conditional, one of them read.
        {
            <<
                "[:y | a := 1. b := 2. y > 3 ifTrue: [a := y. b := y + 1] "
                "ifFalse: [a := 5. b := 6]. a] value: x"
            >>,
            [{9, 9}, {1, 5}]
        },
        %% Dead code after `+' in a loop: OTP 29 crashes on this without
        %% `ssa_opt_trim_unreachable'.
        {
            <<
                "[:n | i := 0. r := 0. [i < 2] whileTrue: "
                "[t := 10. r := n + t. i := i + 1]. r] value: x"
            >>,
            [{3, 13}]
        }
    ].

call_loaded(Mod, Bin, Function, Args) ->
    {module, Mod} = code:load_binary(Mod, "", Bin),
    try
        apply(Mod, Function, Args)
    after
        beamtalk_test_module:unload(Mod)
    end.

%%% ---------------------------------------------------------------
%%% handle_read_specs/1 — {read_specs, BeamFiles} command
%%% ---------------------------------------------------------------

%% An empty file list succeeds.
handle_read_specs_empty_test() ->
    ?assertEqual(ok, beamtalk_build_worker:handle_read_specs([])).

%% A readable .beam exercises the {ok, Specs} branch and a missing .beam
%% exercises the per-module {error, Reason} warning branch. The batch still
%% succeeds (per-module errors are warnings, not fatal).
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
            ok = file:rename(
                beamtalk_build_worker:staged_beam(OutDir, test_build_worker_mod), BeamFile
            ),
            %% A path under TmpDir that we never create exercises the per-module
            %% {error, Reason} branch without hardcoding an absolute path.
            MissingBeam = filename:join(TmpDir, "missing.beam"),
            Result = beamtalk_build_worker:handle_read_specs([BeamFile, MissingBeam]),
            ?assertEqual(ok, Result)
        end
    end}.

%% A non-list argument makes read_specs_batch/1 raise inside lists:map, which
%% the handler's try/catch turns into an error result.
handle_read_specs_crash_caught_test() ->
    ?assertEqual(error, beamtalk_build_worker:handle_read_specs(not_a_list)).

%%% ---------------------------------------------------------------
%%% main/0 — run in a node of its own, as the CLI does
%%% ---------------------------------------------------------------

%% A file name that is no string crashes the compile worker. The node must end
%% with an error: left running, it keeps its stdout open and the build hangs.
main_ends_the_node_when_a_worker_crashes_test_() ->
    {setup, fun setup_temp_dir/0, fun cleanup_temp_dir/1, fun(TmpDir) ->
        fun() ->
            {Status, Output} = run_main(
                io_lib:format("{build_worker,1,{~tp,[{no_path}]}}.~n", [TmpDir])
            ),
            ?assertEqual(1, Status),
            ?assertNotEqual(nomatch, string:find(Output, "the build worker crashed"))
        end
    end}.

%% Not a port of its own, which can lose the output on Windows (BT-7118).
run_main(Request) ->
    Args = [
        "-noshell",
        "-pa",
        filename:join(code:lib_dir(beamtalk_compiler), "ebin"),
        "-s",
        "beamtalk_build_worker",
        "main"
    ],
    {ok, Status, Stdout, Stderr} = beamtalk_exec_port:run(
        unicode:characters_to_binary(os:find_executable("erl")),
        [unicode:characters_to_binary(Arg) || Arg <- Args],
        #{input => unicode:characters_to_binary(Request), timeout => 4000}
    ),
    {Status, <<Stdout/binary, Stderr/binary>>}.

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
