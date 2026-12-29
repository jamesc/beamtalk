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
  INPUT:  Erlang term on stdin: {build_worker, Version, Request}, with Request one of:
    {OutputDir, [CoreFile1, CoreFile2, ...]}  — compile Core Erlang
    {read_specs, [BeamFile1, BeamFile2, ...]} — read specs from .beam files
  FIRST LINE of the output, before any work: "beamtalk-worker-protocol:<Version>",
    with this worker's own version. If the request has another one, the parent is
    from another build (BT-7337): the worker does nothing more, and the parent says
    so. The shape of the request around Request and that of this line must never
    change. Whoever changes anything else here raises `?PROTOCOL_VERSION', and
    the one in `build_worker_protocol.rs'; both are pinned to
    `tests/conformance/build_worker_protocol_conformance.json'.
  OUTPUT (compile):
    "beamtalk-compile-module:<module_name>:<pid>" for each compiled module. Its
      beam is in OutputDir as `<module_name>.beam.tmp-<pid>': the parent moves
      it into place, once the whole batch has compiled (`stage_beam/2')
    "beamtalk-compile-result-ok" on success
    "beamtalk-compile-result-error" on failure
    Compilation errors/warnings printed to stderr
  OUTPUT (read_specs):
    "beamtalk-specs-module:<module_name>:<erlang_term>" per module
    "beamtalk-specs-result-ok" on success
    "beamtalk-specs-result-error" on failure
  OUTPUT (input that is no request): the reason on stderr and, after the first line,
    "beamtalk-compile-result-error", whatever the parent meant to ask
  END: the parent keeps stdin open until it has read the result line, then
    closes it, and the node exits with 0. If stdin closes earlier, the parent
    is gone (killed), and with it the project build lock: the node halts at
    once, without writing what it was compiling (BT-7019).
""".

-export([main/0]).

-ifdef(TEST).
-export([
    compile_core_erlang/1,
    compile_core_file/2,
    compile_modules/2,
    handle_read_specs/1,
    handle_request/1,
    module_line/2,
    parse_request/1,
    result_line/2,
    specs_line/2,
    staged_beam/2,
    temp_file/2,
    version_line/0
]).
-endif.

-define(PROTOCOL_VERSION, 1).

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
            beamtalk_compile_diagnostics:write_stderr("Error: the build worker crashed: ~tp~n", [
                Reason
            ]),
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

%% Do what one input line asks for and return the last line of the answer.
-spec handle_request(binary()) -> iodata().
handle_request(Line) ->
    case parse_request(Line) of
        {read_specs, BeamFiles} ->
            io:put_chars(version_line()),
            result_line(read_specs, handle_read_specs(BeamFiles));
        {compile, OutDir, CoreFiles} ->
            io:put_chars(version_line()),
            handle_compile(OutDir, CoreFiles);
        other_version ->
            version_line();
        {no_version, ResultLine} ->
            beamtalk_compile_diagnostics:write_stderr(
                "Error: this Beamtalk program is older than its runtime, so they can't work "
                "together.~n  runtime: ~ts~nIn a source checkout run `just build' (for a program "
                "in dist/ also `just dist'), otherwise install Beamtalk again.~n",
                [code:which(?MODULE)]
            ),
            ResultLine;
        invalid ->
            io:put_chars(version_line()),
            beamtalk_compile_diagnostics:write_stderr("Error: Invalid input format~n", []),
            result_line(compile, error)
    end.

%% A bare request is from a program built before the protocol had a version. It knows no
%% version line, so it gets the result line that it waits for, and shows what is on stderr.
-spec parse_request(binary()) ->
    {read_specs, term()}
    | {compile, term(), term()}
    | other_version
    | {no_version, string()}
    | invalid.
parse_request(Line) ->
    case erl_scan:string(unicode:characters_to_list(Line)) of
        {ok, Tokens, _} ->
            case erl_parse:parse_term(Tokens) of
                {ok, {build_worker, ?PROTOCOL_VERSION, {read_specs, BeamFiles}}} ->
                    {read_specs, BeamFiles};
                {ok, {build_worker, ?PROTOCOL_VERSION, {OutDir, CoreFiles}}} ->
                    {compile, OutDir, CoreFiles};
                {ok, {build_worker, Version, _}} when Version =/= ?PROTOCOL_VERSION ->
                    other_version;
                {ok, {read_specs, _}} ->
                    {no_version, result_line(read_specs, error)};
                {ok, {_OutDir, _CoreFiles}} ->
                    {no_version, result_line(compile, error)};
                _ ->
                    invalid
            end;
        {error, _, _} ->
            invalid
    end.

-spec version_line() -> string().
version_line() ->
    "beamtalk-worker-protocol:" ++ integer_to_list(?PROTOCOL_VERSION) ++ "\n".

%% The last line of an answer.
-spec result_line(compile | read_specs, ok | error) -> string().
result_line(compile, ok) -> "beamtalk-compile-result-ok\n";
result_line(compile, error) -> "beamtalk-compile-result-error\n";
result_line(read_specs, ok) -> "beamtalk-specs-result-ok\n";
result_line(read_specs, error) -> "beamtalk-specs-result-error\n".

%% Handle {OutDir, CoreFiles}: compile, report one line per module
%% and return the result line.
handle_compile(OutDir, CoreFiles) ->
    case compile_modules(OutDir, CoreFiles) of
        {ok, ModuleNames} ->
            lists:foreach(
                fun(ModuleName) -> io:put_chars(module_line(ModuleName, os:getpid())) end,
                lists:usort(ModuleNames)
            ),
            result_line(compile, ok);
        error ->
            result_line(compile, error)
    end.

-spec module_line(module(), string()) -> string().
module_line(ModuleName, OsPid) ->
    "beamtalk-compile-module:" ++ atom_to_list(ModuleName) ++ ":" ++ OsPid ++ "\n".

%% Handle {read_specs, BeamFiles} command via beamtalk_spec_reader.
%%
%% Emits one line per module: "beamtalk-specs-module:<module>:<erlang_term>"
%% where <erlang_term> is a printable Erlang term of the spec list, followed
%% by an export-only entry for each exported function without a spec
%% (`beamtalk_spec_reader:add_export_only_entries/2', BT-4574). An entry also names
%% the process-tied calls that its function reaches (`add_process_calls/2', BT-7199).
-spec handle_read_specs([file:filename()]) -> ok | error.
handle_read_specs(BeamFiles) ->
    try
        %% `read_specs_batch/1' preserves input order, so each result pairs
        %% with the `.beam' it came from.
        Results = lists:zip(BeamFiles, beamtalk_spec_reader:read_specs_batch(BeamFiles)),
        lists:foreach(
            fun
                ({BeamFile, {ModName, {ok, SpecsOnly}}}) ->
                    Specs = beamtalk_spec_reader:add_process_calls(
                        BeamFile,
                        beamtalk_spec_reader:add_export_only_entries(BeamFile, SpecsOnly)
                    ),
                    %% Encode specs as an Erlang term string on one line
                    TermStr = io_lib:format("~0tp", [Specs]),
                    io:put_chars(specs_line(ModName, TermStr));
                ({_BeamFile, {ModName, {error, Reason}}}) ->
                    beamtalk_compile_diagnostics:write_stderr("Warning: ~ts: ~tp~n", [
                        ModName, Reason
                    ])
            end,
            Results
        ),
        ok
    catch
        Class:Reason:Stack ->
            beamtalk_compile_diagnostics:write_stderr(
                "Error reading specs: ~tp:~tp~n~tp~n",
                [Class, Reason, Stack]
            ),
            error
    end.

-spec specs_line(unicode:chardata(), unicode:chardata()) -> unicode:chardata().
specs_line(ModName, Specs) ->
    ["beamtalk-specs-module:", ModName, ":", Specs, "\n"].

compile_modules(OutDir, CoreFiles) ->
    case filelib:ensure_dir(filename:join(OutDir, "dummy")) of
        ok ->
            Workers = start_compiler_workers(OutDir),
            ok = producer_loop(CoreFiles, Workers),
            case collect_results(length(CoreFiles), {true, []}) of
                {ok, ModuleNames} ->
                    {ok, ModuleNames};
                {error, ModuleNames} ->
                    %% Nobody moves these into place.
                    lists:foreach(
                        fun(ModuleName) -> file:delete(staged_beam(OutDir, ModuleName)) end,
                        ModuleNames
                    ),
                    error
            end;
        {error, Reason} ->
            beamtalk_compile_diagnostics:write_stderr("Error creating output directory: ~p~n", [
                Reason
            ]),
            error
    end.

collect_results(0, {Result, Modules}) ->
    case Result of
        true -> {ok, Modules};
        false -> {error, Modules}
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

start_compiler_workers(OutDir) ->
    Parent = self(),
    NumSchedulers = erlang:system_info(schedulers),
    SpawnWorker = fun(_) ->
        erlang:spawn_link(fun() -> worker_loop(Parent, OutDir) end)
    end,
    Workers = [SpawnWorker(I) || I <- lists:seq(1, NumSchedulers)],
    length(Workers).

worker_loop(Parent, OutDir) ->
    erlang:send(Parent, {work_please, self()}),
    receive
        {module, CoreFile} ->
            case compile_core_file(CoreFile, OutDir) of
                {ok, ModuleName} ->
                    erlang:send(Parent, {compiled, ModuleName}),
                    worker_loop(Parent, OutDir);
                error ->
                    erlang:send(Parent, failed),
                    worker_loop(Parent, OutDir)
            end
    end.

%% Compile a single .core file using in-memory compilation.
%% Reads the file, compiles via beamtalk_core_text:parse/1 and compile:forms,
%% and stages the resulting .beam file in OutDir.
compile_core_file(CoreFile, OutDir) ->
    case file:read_file(CoreFile) of
        {ok, CoreErlangBin} ->
            case compile_core_erlang(CoreErlangBin) of
                {ok, ModuleName, BeamBinary} ->
                    Staged = staged_beam(OutDir, ModuleName),
                    case stage_beam(Staged, with_source(CoreFile, BeamBinary)) of
                        ok ->
                            {ok, ModuleName};
                        {error, WriteReason} ->
                            beamtalk_compile_diagnostics:write_stderr(
                                "Error writing ~ts: ~p~n",
                                [Staged, WriteReason]
                            ),
                            error
                    end;
                {error, Reason} ->
                    beamtalk_compile_diagnostics:write_stderr(
                        "Error compiling ~ts: ~ts~n",
                        [CoreFile, describe_compile_error(Reason)]
                    ),
                    error
            end;
        {error, ReadReason} ->
            beamtalk_compile_diagnostics:write_stderr(
                "Error reading ~ts: ~p~n",
                [CoreFile, ReadReason]
            ),
            error
    end.

%% The CLI leaves the source it compiled beside the `.core' file, unless it is one of the
%% standard library (`beam_compiler/source_chunk.rs').
-spec with_source(file:filename(), binary()) -> binary().
with_source(CoreFile, BeamBinary) ->
    SourceFile = filename:rootname(CoreFile, ".core") ++ ".source",
    case file:read_file(SourceFile) of
        {ok, Source} ->
            _ = file:delete(SourceFile),
            beamtalk_source_chunk:add(BeamBinary, Source);
        {error, _} ->
            BeamBinary
    end.

%% Only the CLI moves the file over the old beam (`BeamCompiler::publish'), so that a node
%% that loads from the same directory finds the old one or the new one at every moment. It
%% can do that in one step on Windows too. `file:rename/2' cannot: OTP moves the old file
%% away first there, and a call of a module that loads just then ends in `undef' (BT-7325).
-spec stage_beam(file:filename(), binary()) -> ok | {error, term()}.
stage_beam(Staged, BeamBinary) ->
    Written = file:write_file(Staged, BeamBinary),
    _ = Written =:= ok orelse file:delete(Staged),
    Written.

%% The temporary name does not end in `.beam', so nothing takes it for a module.
-spec staged_beam(file:filename(), module()) -> file:filename().
staged_beam(OutDir, ModuleName) ->
    temp_file(filename:join(OutDir, atom_to_list(ModuleName) ++ ".beam"), os:getpid()).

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
-spec compile_core_erlang(binary()) ->
    {ok, atom(), binary()} | {error, term()}.
compile_core_erlang(CoreErlangBin) when is_binary(CoreErlangBin) ->
    case beamtalk_core_text:parse(CoreErlangBin) of
        {ok, CoreModule} -> compile_core_forms(CoreModule);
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
%%
%% Never add an option that switches passes of the compiler off (`no_ssa_opt',
%% `no_ssa_opt_*', `no_copt', ...), however much build time it saves (BT-7052). OTP
%% tests its passes together, and Core Erlang that is valid breaks without some:
%% - `no_ssa_opt' (used here for default builds from BT-5993 to BT-7052) computes
%%   wrong results on OTP 28 and 29. It keeps phi nodes that nothing reads, for
%%   example for the unused `N' in `let <Ok, N> = case ... in Ok'.
%%   `beam_ssa_pre_codegen' can give such a phi the register of a live phi of the
%%   same block, and the copy for the unused one overwrites the live value.
%% - Switching the passes off one by one, with the pass that removes those phi nodes
%%   kept, crashes `beam_ssa_pre_codegen' on OTP 29 for ordinary loops unless
%%   `ssa_opt_trim_unreachable' is kept too, and other choices crash as well.
compile_core_forms(CoreModule) ->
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
