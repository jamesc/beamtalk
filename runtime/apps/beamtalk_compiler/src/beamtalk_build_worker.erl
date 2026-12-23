%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_build_worker).

%%% **DDD Context:** Compilation (Anti-Corruption Layer)

-moduledoc """
Batch compiler worker for `beamtalk build' (ADR 0022, Phase 3).

Compiles in memory (the former `compile.escript' backend was removed in BT-5198).
Uses `beamtalk_core_text:parse/1' → `compile:forms/2'
to compile Core Erlang to BEAM bytecode without temporary files.
Includes `debug_info' for hot code reload support.

Also supports spec reading for ADR 0075 (Erlang FFI Type Definitions).

Protocol:
  INPUT:  Erlang term on stdin, one of:
    {OutputDir, [CoreFile1, CoreFile2, ...]}  — compile Core Erlang
    {OutputDir, [CoreFile1, ...], dev} — same, in the dev profile: without most
        of the SSA optimiser, about half of the BEAM compile (BT-5993, see
        `profile_opts/1')
    {read_specs, [BeamFile1, BeamFile2, ...]} — read specs from .beam files
  OUTPUT (compile):
    "beamtalk-compile-module:<module_name>" for each compiled module
    "beamtalk-compile-result-ok" on success
    "beamtalk-compile-result-error" on failure
    Compilation errors/warnings printed to stderr
  OUTPUT (read_specs):
    "beamtalk-specs-module:<module_name>:<erlang_term>" per module
    "beamtalk-specs-result-ok" on success
    "beamtalk-specs-result-error" on failure
  END: the parent keeps stdin open until it has read the result line, then
    closes it, and the node exits with 0. If stdin closes earlier, the parent
    is gone (killed), and with it the project build lock: the node halts at
    once, without writing what it was compiling (BT-7019).
""".

-export([main/0]).

-ifdef(TEST).
-export([
    compile_core_erlang/1,
    compile_core_erlang/2,
    compile_core_file/2,
    compile_core_file/3,
    compile_modules/2,
    compile_modules/3,
    handle_read_specs/1,
    temp_file/2
]).
-endif.

%% How much of the SSA optimiser a compile runs, see `profile_opts/1'.
-type profile() :: optimized | dev.

-spec main() -> no_return().
main() ->
    ok = io:setopts([binary, {encoding, utf8}]),
    %% The loop runs in a process of its own, watched from here. Once the node has
    %% booted, `init' ignores the death of the process that runs `-s', so a crash
    %% (also of a linked compile worker) would leave an idle node that keeps stdout
    %% open, and the CLI would wait for its result for ever.
    {Loop, Ref} = spawn_monitor(fun compile_loop/0),
    receive
        {'DOWN', Ref, process, Loop, normal} ->
            halt(0);
        {'DOWN', Ref, process, Loop, Reason} ->
            io:put_chars(
                standard_error,
                io_lib:format("Error: the build worker crashed: ~tp~n", [Reason])
            ),
            halt(1)
    end.

compile_loop() ->
    Loop = self(),
    %% How many requests have no result yet.
    Pending = atomics:new(1, []),
    spawn_link(fun() -> read_requests(Loop, Pending) end),
    compile_loop(Pending).

compile_loop(Pending) ->
    receive
        eof ->
            ok;
        {request, Line} ->
            ResultLine = handle_request(Line),
            %% Before the result line: the parent may close stdin once it has it.
            ok = atomics:sub(Pending, 1, 1),
            io:put_chars(ResultLine),
            compile_loop(Pending)
    end.

%% Reads stdin also while a request is being worked on, to notice at once that
%% the parent is gone.
read_requests(Loop, Pending) ->
    case io:get_line("") of
        Line when is_binary(Line) ->
            ok = atomics:add(Pending, 1, 1),
            Loop ! {request, Line},
            read_requests(Loop, Pending);
        _EofOrError ->
            case atomics:get(Pending, 1) of
                0 -> Loop ! eof;
                %% No flush: nobody reads the output any more.
                _ -> erlang:halt(1, [{flush, false}])
            end
    end.

%% Do what one input line asks for and return the result line.
handle_request(Line) ->
    Chars = unicode:characters_to_list(Line),
    case erl_scan:string(Chars) of
        {ok, Tokens, _} ->
            case erl_parse:parse_term(Tokens) of
                {ok, {read_specs, BeamFiles}} ->
                    case handle_read_specs(BeamFiles) of
                        ok -> "beamtalk-specs-result-ok\n";
                        error -> "beamtalk-specs-result-error\n"
                    end;
                {ok, {OutDir, CoreFiles}} ->
                    handle_compile(OutDir, CoreFiles, optimized);
                {ok, {OutDir, CoreFiles, Profile}} ->
                    handle_compile(OutDir, CoreFiles, Profile);
                {error, _} ->
                    invalid_input()
            end;
        {error, _, _} ->
            invalid_input()
    end.

invalid_input() ->
    io:put_chars(standard_error, "Error: Invalid input format\n"),
    "beamtalk-compile-result-error\n".

%% Handle {OutDir, CoreFiles[, Profile]}: compile, report one line per module
%% and return the result line.
handle_compile(OutDir, CoreFiles, Profile) ->
    case compile_modules(OutDir, CoreFiles, Profile) of
        {ok, ModuleNames} ->
            lists:foreach(
                fun(ModuleName) ->
                    io:put_chars("beamtalk-compile-module:" ++ atom_to_list(ModuleName) ++ "\n")
                end,
                ModuleNames
            ),
            "beamtalk-compile-result-ok\n";
        error ->
            "beamtalk-compile-result-error\n"
    end.

%% The `compile' options each build profile adds to the fixed set (BT-5993).
%%
%% `dev' leaves out the passes of `beam_ssa_opt' one by one and keeps three:
%% `ssa_opt_live', which removes dead code, and the two that convert the code to the
%% form it works on and back (`ssa_opt_linearize', `ssa_opt_blockify').
%%
%% Never use `no_ssa_opt', which skips all of them (BT-7052). The passes before
%% `beam_ssa_opt' leave phi nodes that nothing reads, for example for the unused `N'
%% in `let <Ok, N> = case ... in Ok'. The register allocator
%% (`beam_ssa_pre_codegen') takes such a phi to be live for zero instructions, so it
%% can give a live phi of the same block the same register, and the copy for the dead
%% one then overwrites the live value: valid Core Erlang computes a wrong result. OTP
%% 28 and 29 both do this.
%%
%% A pass that this list does not name runs, so a pass that a later OTP adds or
%% renames costs build time, not correctness. A name that this OTP does not know has
%% no effect.
-spec profile_opts(profile()) -> [atom()].
profile_opts(optimized) ->
    [];
profile_opts(dev) ->
    [
        no_ssa_opt_alias,
        no_ssa_opt_bc_size,
        no_ssa_opt_bs_create_bin,
        no_ssa_opt_bs_ensure,
        no_ssa_opt_bsm,
        no_ssa_opt_bsm_shortcut,
        no_ssa_opt_coalesce_phis,
        no_ssa_opt_cse,
        no_ssa_opt_dead,
        no_ssa_opt_deoptimize_update_tuple,
        no_ssa_opt_destructive_update,
        no_ssa_opt_element,
        no_ssa_opt_float,
        no_ssa_opt_get_tuple_element,
        no_ssa_opt_is_between,
        no_ssa_opt_merge_blocks,
        no_ssa_opt_merge_updates,
        no_ssa_opt_ne,
        no_ssa_opt_no_reuse,
        no_ssa_opt_ranges,
        no_ssa_opt_record,
        no_ssa_opt_redundant_br,
        no_ssa_opt_sink,
        no_ssa_opt_split_blocks,
        no_ssa_opt_sw,
        no_ssa_opt_tail_literals,
        no_ssa_opt_tail_phis,
        no_ssa_opt_trim_unreachable,
        no_ssa_opt_try,
        no_ssa_opt_tuple_size,
        no_ssa_opt_type_continue,
        no_ssa_opt_type_finish,
        no_ssa_opt_type_start,
        no_ssa_opt_unfold_literals,
        no_ssa_opt_update_tuple
    ].

%% Handle {read_specs, BeamFiles} command via beamtalk_spec_reader.
%%
%% Emits one line per module: "beamtalk-specs-module:<module>:<erlang_term>"
%% where <erlang_term> is a printable Erlang term of the spec list, followed
%% by an export-only entry for each exported function without a spec
%% (`beamtalk_spec_reader:add_export_only_entries/2', BT-4574).
-spec handle_read_specs([file:filename()]) -> ok | error.
handle_read_specs(BeamFiles) ->
    try
        %% `read_specs_batch/1' preserves input order, so each result pairs
        %% with the `.beam' it came from.
        Results = lists:zip(BeamFiles, beamtalk_spec_reader:read_specs_batch(BeamFiles)),
        lists:foreach(
            fun
                ({BeamFile, {ModName, {ok, SpecsOnly}}}) ->
                    Specs = beamtalk_spec_reader:add_export_only_entries(BeamFile, SpecsOnly),
                    %% Encode specs as an Erlang term string on one line
                    TermStr = io_lib:format("~0tp", [Specs]),
                    io:put_chars([
                        "beamtalk-specs-module:",
                        ModName,
                        ":",
                        TermStr,
                        "\n"
                    ]);
                ({_BeamFile, {ModName, {error, Reason}}}) ->
                    io:put_chars(
                        standard_error,
                        io_lib:format("Warning: ~ts: ~tp~n", [ModName, Reason])
                    )
            end,
            Results
        ),
        ok
    catch
        Class:Reason:Stack ->
            io:put_chars(
                standard_error,
                io_lib:format(
                    "Error reading specs: ~tp:~tp~n~tp~n",
                    [Class, Reason, Stack]
                )
            ),
            error
    end.

-ifdef(TEST).
compile_modules(OutDir, CoreFiles) ->
    compile_modules(OutDir, CoreFiles, optimized).
-endif.

compile_modules(OutDir, CoreFiles, Profile) ->
    case lists:member(Profile, [optimized, dev]) of
        true ->
            compile_modules_checked(OutDir, CoreFiles, Profile);
        false ->
            io:put_chars(
                standard_error,
                io_lib:format("Error: unknown build profile ~p~n", [Profile])
            ),
            error
    end.

compile_modules_checked(OutDir, CoreFiles, Profile) ->
    case filelib:ensure_dir(filename:join(OutDir, "dummy")) of
        ok ->
            Workers = start_compiler_workers(OutDir, Profile),
            ok = producer_loop(CoreFiles, Workers),
            collect_results(length(CoreFiles), {true, []});
        {error, Reason} ->
            io:put_chars(
                standard_error,
                io_lib:format("Error creating output directory: ~p~n", [Reason])
            ),
            error
    end.

collect_results(0, {Result, Modules}) ->
    case Result of
        true -> {ok, Modules};
        false -> error
    end;
collect_results(ExpectedCount, {Result, Modules}) when ExpectedCount > 0 ->
    receive
        {compiled, ModuleName} ->
            collect_results(ExpectedCount - 1, {Result, [ModuleName | Modules]});
        failed ->
            collect_results(ExpectedCount - 1, {false, Modules})
    end.

producer_loop([], 0) ->
    ok;
producer_loop([], Workers) ->
    receive
        {work_please, _} -> producer_loop([], Workers - 1)
    end;
producer_loop([CoreFile | CoreFiles], Workers) ->
    receive
        {work_please, Worker} ->
            erlang:send(Worker, {module, CoreFile}),
            producer_loop(CoreFiles, Workers)
    end.

start_compiler_workers(OutDir, Profile) ->
    Parent = self(),
    NumSchedulers = erlang:system_info(schedulers),
    SpawnWorker = fun(_) ->
        erlang:spawn_link(fun() -> worker_loop(Parent, OutDir, Profile) end)
    end,
    Workers = [SpawnWorker(I) || I <- lists:seq(1, NumSchedulers)],
    length(Workers).

worker_loop(Parent, OutDir, Profile) ->
    erlang:send(Parent, {work_please, self()}),
    receive
        {module, CoreFile} ->
            case compile_core_file(CoreFile, OutDir, Profile) of
                {ok, ModuleName} ->
                    erlang:send(Parent, {compiled, ModuleName}),
                    worker_loop(Parent, OutDir, Profile);
                error ->
                    erlang:send(Parent, failed),
                    worker_loop(Parent, OutDir, Profile)
            end
    end.

%% Compile a single .core file using in-memory compilation.
%% Reads the file, compiles via beamtalk_core_text:parse/1 and compile:forms,
%% and writes the resulting .beam file to OutDir.
-ifdef(TEST).
compile_core_file(CoreFile, OutDir) ->
    compile_core_file(CoreFile, OutDir, optimized).
-endif.

compile_core_file(CoreFile, OutDir, Profile) ->
    case file:read_file(CoreFile) of
        {ok, CoreErlangBin} ->
            case compile_core_erlang(CoreErlangBin, Profile) of
                {ok, ModuleName, BeamBinary} ->
                    BeamFile = filename:join(
                        OutDir,
                        atom_to_list(ModuleName) ++ ".beam"
                    ),
                    case write_beam(BeamFile, BeamBinary) of
                        ok ->
                            {ok, ModuleName};
                        {error, WriteReason} ->
                            io:put_chars(
                                standard_error,
                                io_lib:format(
                                    "Error writing ~ts: ~p~n",
                                    [BeamFile, WriteReason]
                                )
                            ),
                            error
                    end;
                {error, Reason} ->
                    io:put_chars(
                        standard_error,
                        io_lib:format(
                            "Error compiling ~ts: ~ts~n",
                            [CoreFile, describe_compile_error(Reason)]
                        )
                    ),
                    error
            end;
        {error, ReadReason} ->
            io:put_chars(
                standard_error,
                io_lib:format(
                    "Error reading ~ts: ~p~n",
                    [CoreFile, ReadReason]
                )
            ),
            error
    end.

%% Replace `BeamFile` in one step, so another process that loads from the same directory
%% (a running `beamtalk test`) reads the old file or the new one, never part of one. On
%% Windows OTP's rename moves the old file away first, so a reader can find none for a
%% moment. The temporary name does not end in `.beam`, so nothing takes it for a module.
-spec write_beam(file:filename(), binary()) -> ok | {error, term()}.
write_beam(BeamFile, BeamBinary) ->
    Tmp = temp_file(BeamFile, os:getpid()),
    Written =
        case file:write_file(Tmp, BeamBinary) of
            ok -> file:rename(Tmp, BeamFile);
            {error, _} = Error -> Error
        end,
    _ = Written =:= ok orelse file:delete(Tmp),
    Written.

%% The pid tells the CLI whose file this is, so that it can remove the one a killed worker
%% left. Pinned to `tests/conformance/beam_temp_name_conformance.json'.
-spec temp_file(file:filename(), string()) -> file:filename().
temp_file(BeamFile, OsPid) ->
    BeamFile ++ ".tmp-" ++ OsPid.

%% Compile Core Erlang to BEAM bytecode in memory.
%%
%% Accepts a binary — the legacy text wire (ADR 0022).
%%
%% Includes `debug_info' so hot code reload works on the resulting BEAM
%% module.
-ifdef(TEST).
-spec compile_core_erlang(binary()) ->
    {ok, atom(), binary()} | {error, term()}.
compile_core_erlang(CoreErlangBin) when is_binary(CoreErlangBin) ->
    compile_core_erlang(CoreErlangBin, optimized).
-endif.

-spec compile_core_erlang(binary(), profile()) ->
    {ok, atom(), binary()} | {error, term()}.
compile_core_erlang(CoreErlangBin, Profile) when is_binary(CoreErlangBin) ->
    case beamtalk_core_text:parse(CoreErlangBin) of
        {ok, CoreModule} -> compile_core_forms(CoreModule, Profile);
        {error, _} = Error -> Error
    end.

%% Internal: shared `compile:forms/2' arm used by both wire shapes.
%% Includes `debug_info' (this is the build path).
%%
%% `clint' is passed explicitly for documentation purposes, but is
%% a no-op today — `core_lint' already runs unconditionally on the
%% `from_core' pipeline this call takes (see `beamtalk_compile_diagnostics'
%% moduledoc for the full explanation of why `clint'/`clint0' only matter on
%% the `verified_core' branch, which compiling from Core Erlang never
%% reaches). `strong_validation'/`basic_validation' were evaluated and are
%% NOT applicable here: both skip code generation entirely, which this build
%% path requires (it must produce a `.beam' binary, not just diagnostics).
%%
%% `return_warnings' replaces `report_warnings' — the latter prints
%% via `io:fwrite' to the compiling process's default group leader, which
%% lands on stdout, not stderr. `return_warnings' hands the warning terms back instead, printed
%% here explicitly to `standard_error' via
%% `beamtalk_compile_diagnostics:print_warnings/1' so they reach the
%% developer instead of being silently dropped by the Rust CLI's stdout
%% parser. `compile_core_erlang/1''s `{ok, atom(), binary()} | {error, term()}'
%% return contract is unchanged — warnings are a side effect (printed), not
%% a return value, matching every existing caller/test's 3-tuple match.
compile_core_forms(CoreModule, Profile) ->
    case
        compile:forms(
            CoreModule,
            [
                from_core,
                binary,
                return_errors,
                return_warnings,
                debug_info,
                clint
                | profile_opts(Profile)
            ]
        )
    of
        {ok, ModuleName, Binary} ->
            {ok, ModuleName, Binary};
        {ok, ModuleName, Binary, Warnings} ->
            beamtalk_compile_diagnostics:print_warnings(Warnings),
            {ok, ModuleName, Binary};
        {error, Errors, _Warnings} ->
            %% Warnings deliberately NOT printed here (unlike the two `ok'
            %% arms above). Review finding (#3997): could one of them be
            %% about the SAME function an error also names, so dropping it
            %% loses real information? No — verified both by reading
            %% `compile.erl''s pass list and empirically: `core_lint_module'
            %% is literally the first pass in
            %% `core_passes(non_verified_core)' (before `sys_core_prepare',
            %% `sys_core_fold', or anything else that can emit a warning),
            %% and `compile:forms' aborts the whole pipeline on its first
            %% failing pass — so a `core_lint' failure means no later pass
            %% ever runs, and `Warnings' is unconditionally `[]' whenever
            %% `Errors' is non-empty for this pipeline. `_Warnings' is kept
            %% bound (not `_') on purpose, matching the sibling clause in
            %% `beamtalk_compiler_server.erl', and
            %% `compile_core_erlang_error_warnings_are_always_empty_test/0'
            %% below pins the invariant so a future OTP pass-order change
            %% would fail CI instead of silently losing information here.
            {error,
                {core_compile_error, #{
                    message => beamtalk_compile_diagnostics:format_errors(Errors),
                    raw => Errors
                }}}
    end.

%% Render a `compile_core_erlang/1' error `Reason' for stderr. The
%% `core_compile_error' shape (compile:forms failures — by definition an
%% internal-compiler-error at this pipeline stage) gets the
%% human-readable `sys_messages'-formatted text carrying the offending
%% variable/function name; every other shape (scan/parse errors, which are
%% already compact) falls back to a plain term dump.
describe_compile_error({core_compile_error, #{message := Message}}) ->
    Message;
describe_compile_error(Reason) ->
    unicode:characters_to_binary(io_lib:format("~p", [Reason])).
