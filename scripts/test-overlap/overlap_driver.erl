%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(overlap_driver).

-moduledoc """
Per-test footprint and mutation driver for the test-overlap report (BT-6068).

Runs inside a BEAM node that already has the runtime (and, for BUnit, the
compiled test classes) on its code path; `scripts/test-overlap/run.sh` builds
that command line. Not part of any product or CI test run.

A test's *footprint* over the slice is two sets:

  * lines: `{Module, Line}` executed in the slice's Erlang modules, from
    `cover` (only the slice modules are cover-compiled, so the rest of the
    runtime runs at full speed);
  * funs: `{Module, Function, Arity}` called in the slice's compiled Beamtalk
    class modules (`bt@stdlib@list`, ...), from `call_count` tracing. Those
    modules are built from Core Erlang with no abstract code, so `cover`
    cannot instrument them; a call count per function gives the same answer
    at method granularity. A send the compiler inlines at the call site
    (`count:` on a literal list becomes `lists:filter/2` + `length/1`) never
    enters the class module and is not in this set.

Modes (first argument after `-extra`):

  eunit  OutFile CoverMods CountMods TestBeamDirs...
  bunit  OutFile CoverMods CountMods LoadTermsFile ClassTermsFile
  mutate-eunit OutFile FootprintFile MutMods CoreMods CoreDir
  mutate-bunit OutFile FootprintFile MutMods CoreMods CoreDir LoadTermsFile ClassTermsFile

`CoverMods`, `CountMods`, `MutMods` and `CoreMods` are comma-separated module
names (`-` for none). `MutMods` are mutated from their abstract code;
`CoreMods` are compiled class modules mutated from `CoreDir/<module>.core`.
Output is JSON lines, one object per test (or per mutant).
""".

-export([main/0]).

%% Wall-clock cap for one test unit (one EUnit function/generator or one BUnit
%% method). A mutant that loops is reported as killed with reason `timeout`.
-define(UNIT_TIMEOUT_MS, 60000).
-define(MUTANT_UNIT_TIMEOUT_MS, 60000).

%% Functions every compiled class module has. Calling them says nothing about
%% which selector a test exercised (and the driver calls `module_info` itself),
%% so they are neither recorded nor mutated.
-define(INFRA_FUNS, [
    module_info,
    dispatch,
    has_method,
    has_method_local,
    '__beamtalk_meta',
    '__is_slot',
    register_class,
    superclass
]).

main() ->
    Args = init:get_plain_arguments(),
    try
        run(Args),
        halt(0)
    catch
        Class:Reason:Stack ->
            io:format(standard_error, "overlap_driver failed: ~p:~p~n~p~n", [Class, Reason, Stack]),
            halt(2)
    end.

run(["eunit", Out, Cover, Count | BeamDirs]) ->
    Mods = eunit_modules(BeamDirs),
    instrument(mods(Cover), mods(Count)),
    with_out(Out, fun(Fd) ->
        emit_meta(Fd, mods(Cover), mods(Count)),
        eunit_footprints(Fd, Mods, mods(Cover), mods(Count))
    end);
run(["bunit", Out, Cover, Count, LoadTerms, ClassTerms]) ->
    Classes = bunit_boot(LoadTerms, ClassTerms),
    instrument(mods(Cover), mods(Count)),
    with_out(Out, fun(Fd) ->
        emit_meta(Fd, mods(Cover), mods(Count)),
        bunit_footprints(Fd, Classes, mods(Cover), mods(Count))
    end);
run(["mutate-eunit", Out, Footprints, MutMods, CoreMods, CoreDir]) ->
    Tests = read_footprints(Footprints, <<"eunit">>),
    with_out(Out, fun(Fd) ->
        mutate(Fd, eunit, Tests, mods(MutMods)),
        mutate_core(Fd, eunit, Tests, mods(CoreMods), CoreDir)
    end);
run(["mutate-bunit", Out, Footprints, MutMods, CoreMods, CoreDir, LoadTerms, ClassTerms]) ->
    _ = bunit_boot(LoadTerms, ClassTerms),
    Tests = read_footprints(Footprints, <<"bunit">>),
    with_out(Out, fun(Fd) ->
        mutate(Fd, bunit, Tests, mods(MutMods)),
        mutate_core(Fd, bunit, Tests, mods(CoreMods), CoreDir)
    end).

mods(Csv) ->
    [list_to_atom(M) || M <- string:tokens(Csv, ","), M =/= "-"].

with_out(Out, Fun) ->
    {ok, Fd} = file:open(Out, [write, {encoding, utf8}]),
    try
        Fun(Fd)
    after
        file:close(Fd)
    end.

emit(Fd, Map) ->
    ok = file:write(Fd, [json:encode(Map), $\n]).

%%% ---------------------------------------------------------------------------
%%% Instrumentation
%%% ---------------------------------------------------------------------------

instrument(CoverMods, CountMods) ->
    {ok, _} = cover:start(),
    lists:foreach(
        fun(M) ->
            Beam = code:which(M),
            is_list(Beam) orelse error({no_beam_for, M}),
            {ok, M} = cover:compile_beam(Beam)
        end,
        CoverMods
    ),
    lists:foreach(fun(M) -> {module, M} = code:ensure_loaded(M) end, CountMods),
    arm_count_mods(CountMods),
    ok.

%% Starts `call_count` on the compiled class modules; starting it again zeroes
%% the counters. This runs before every test, not once: a test that reloads a
%% class module (hot reload, bootstrap) drops the patterns set on the old code.
arm_count_mods(CountMods) ->
    lists:foreach(
        fun(M) -> _ = erlang:trace_pattern({M, '_', '_'}, true, [call_count]) end,
        CountMods
    ).

reset(CoverMods, CountMods) ->
    lists:foreach(fun(M) -> ok = cover:reset(M) end, CoverMods),
    arm_count_mods(CountMods).

snapshot(CoverMods, CountMods) ->
    Lines = maps:from_list([{atom_to_binary(M), covered_lines(M)} || M <- CoverMods]),
    Funs = lists:append([called_funs(M) || M <- CountMods]),
    #{lines => maps:filter(fun(_, L) -> L =/= [] end, Lines), funs => Funs}.

%% The universe: every executable line of the cover modules and every function
%% of the call-count modules.
emit_meta(Fd, CoverMods, CountMods) ->
    Lines = maps:from_list([
        {atom_to_binary(M), begin
            {ok, Rows} = cover:analyse(M, calls, line),
            lists:usort([L || {{_, L}, _} <- Rows, L > 0])
        end}
     || M <- CoverMods
    ]),
    Funs = lists:usort([
        iolist_to_binary(io_lib:format("~s:~s/~b", [M, F, A]))
     || M <- CountMods, {F, A} <- method_funs(M)
    ]),
    emit(Fd, #{kind => <<"meta">>, lines => Lines, funs => Funs}).

covered_lines(M) ->
    case cover:analyse(M, calls, line) of
        {ok, Rows} -> lists:usort([L || {{_, L}, N} <- Rows, N > 0, L > 0]);
        _ -> []
    end.

called_funs(M) ->
    lists:usort([
        iolist_to_binary(io_lib:format("~s:~s/~b", [M, F, A]))
     || {F, A} <- method_funs(M),
        called({M, F, A})
    ]).

method_funs(M) ->
    [FA || {F, _} = FA <- M:module_info(functions), is_method_fun(F)].

%% Not infrastructure and not a compiler-made `-name/N-anonymous-K-` closure.
is_method_fun(F) ->
    not lists:member(F, ?INFRA_FUNS) andalso hd(atom_to_list(F)) =/= $-.

called(MFA) ->
    case erlang:trace_info(MFA, call_count) of
        {call_count, N} when is_integer(N), N > 0 -> true;
        _ -> false
    end.

%%% ---------------------------------------------------------------------------
%%% Running one unit with a timeout
%%% ---------------------------------------------------------------------------

%% Runs Fun in its own process. Answers {Result, Millis} where Result is
%% `ok`, `fail` or `timeout`.
timed(Fun, Timeout) ->
    T0 = erlang:monotonic_time(microsecond),
    {Pid, Ref} = spawn_monitor(fun() -> exit({unit_result, Fun()}) end),
    Result =
        receive
            {'DOWN', Ref, process, Pid, {unit_result, R}} -> R;
            {'DOWN', Ref, process, Pid, _Crash} -> fail
        after Timeout ->
            exit(Pid, kill),
            receive
                {'DOWN', Ref, process, Pid, _} -> ok
            end,
            timeout
        end,
    {Result, (erlang:monotonic_time(microsecond) - T0) / 1000.0}.

%%% ---------------------------------------------------------------------------
%%% EUnit
%%% ---------------------------------------------------------------------------

eunit_modules(BeamDirs) ->
    Beams = lists:append([filelib:wildcard(filename:join(D, "*.beam")) || D <- BeamDirs]),
    Mods = lists:usort([list_to_atom(filename:basename(B, ".beam")) || B <- Beams]),
    [M || M <- Mods, eunit_units(M) =/= []].

%% The module's test units: `{M, F}` for a simple test, `{generator, M, F}`
%% for a `_test_` generator (run as one unit).
eunit_units(M) ->
    case code:ensure_loaded(M) of
        {module, M} ->
            lists:sort(
                lists:filtermap(
                    fun
                        ({F, 0}) ->
                            Name = atom_to_list(F),
                            case {lists:suffix("_test", Name), lists:suffix("_test_", Name)} of
                                {true, _} -> {true, {M, F}};
                                {_, true} -> {true, {generator, M, F}};
                                _ -> false
                            end;
                        (_) ->
                            false
                    end,
                    M:module_info(exports)
                )
            );
        _ ->
            []
    end.

eunit_run(Spec) ->
    case eunit:test(Spec, [no_tty]) of
        ok -> ok;
        _ -> fail
    end.

unit_name({generator, M, F}) -> unit_name({M, F});
unit_name({M, F}) -> iolist_to_binary(io_lib:format("~s:~s", [M, F])).

%% Pass 1 runs each module whole; pass 2 re-runs, unit by unit, only the
%% modules whose pass-1 footprint over the slice is not empty.
eunit_footprints(Fd, Mods, CoverMods, CountMods) ->
    lists:foreach(
        fun(M) ->
            reset(CoverMods, CountMods),
            {Res, Ms} = timed(fun() -> eunit_run(M) end, 10 * ?UNIT_TIMEOUT_MS),
            Snap = snapshot(CoverMods, CountMods),
            emit(Fd, Snap#{
                layer => <<"eunit">>,
                kind => <<"module">>,
                test => atom_to_binary(M),
                result => Res,
                ms => Ms,
                units => length(eunit_units(M))
            }),
            case Snap of
                #{lines := L, funs := []} when map_size(L) =:= 0 -> ok;
                _ -> eunit_unit_footprints(Fd, M, CoverMods, CountMods)
            end
        end,
        Mods
    ).

eunit_unit_footprints(Fd, M, CoverMods, CountMods) ->
    lists:foreach(
        fun(Unit) ->
            reset(CoverMods, CountMods),
            {Res, Ms} = timed(fun() -> eunit_run(Unit) end, ?UNIT_TIMEOUT_MS),
            Snap = snapshot(CoverMods, CountMods),
            emit(Fd, Snap#{
                layer => <<"eunit">>,
                kind => <<"test">>,
                test => unit_name(Unit),
                file => atom_to_binary(M),
                result => Res,
                ms => Ms
            })
        end,
        eunit_units(M)
    ).

%%% ---------------------------------------------------------------------------
%%% BUnit
%%% ---------------------------------------------------------------------------

%% Mirrors the eval command `beamtalk test` builds (commands/test/execution.rs):
%% start the stdlib, register the workspace callback, load the compiled
%% modules, and read the list of test classes.
bunit_boot(LoadTerms, ClassTerms) ->
    {ok, _} = application:ensure_all_started(beamtalk_stdlib),
    _ = beamtalk_workspace_callback:register_if_loaded(beamtalk_workspace_callback_impl),
    {ok, LoadModules} = file:consult(LoadTerms),
    lists:foreach(fun beamtalk_test_runner:ensure_loaded_or_warn/1, LoadModules),
    {ok, Classes} = file:consult(ClassTerms),
    Classes.

bunit_plan(Class) ->
    try beamtalk_test_case:class_test_plan(Class) of
        {TestMethods, Flat, Module} -> {ok, TestMethods, Flat, Module}
    catch
        _:_ -> error
    end.

bunit_source(Module) ->
    try proplists:get_value(beamtalk_source, Module:module_info(attributes)) of
        [Src | _] when is_list(Src); is_binary(Src) -> filename:basename(iolist_to_binary(Src));
        _ -> atom_to_binary(Module)
    catch
        _:_ -> atom_to_binary(Module)
    end.

%% One class at a time, serially, with the suite lifecycle (setUpOnce /
%% tearDownOnce) run once around the class, as the real runner does. The
%% footprint of a method is what executes between the reset before it and the
%% snapshot after it, so it includes that method's setUp and tearDown.
bunit_footprints(Fd, Classes, CoverMods, CountMods) ->
    lists:foreach(
        fun(Class) ->
            case bunit_plan(Class) of
                {ok, TestMethods, Flat, Module} ->
                    Source = bunit_source(Module),
                    Run = fun(SuiteFixture) ->
                        [
                            bunit_one(
                                Fd,
                                Class,
                                Module,
                                Method,
                                Flat,
                                SuiteFixture,
                                Source,
                                CoverMods,
                                CountMods
                            )
                         || Method <- TestMethods
                        ]
                    end,
                    {_, _} = timed(
                        fun() ->
                            _ = beamtalk_test_case:run_suite_lifecycle(
                                Class, Module, Flat, TestMethods, Run
                            ),
                            ok
                        end,
                        30 * ?UNIT_TIMEOUT_MS
                    );
                error ->
                    io:format(standard_error, "skip class ~p: no test plan~n", [Class])
            end
        end,
        Classes
    ).

bunit_one(Fd, Class, Module, Method, Flat, SuiteFixture, Source, CoverMods, CountMods) ->
    reset(CoverMods, CountMods),
    {Res, Ms} = timed(
        fun() -> bunit_run(Class, Module, Method, Flat, SuiteFixture) end, ?UNIT_TIMEOUT_MS
    ),
    Snap = snapshot(CoverMods, CountMods),
    emit(Fd, Snap#{
        layer => <<"bunit">>,
        kind => <<"test">>,
        test => bunit_name(Class, Method),
        file => Source,
        result => Res,
        ms => Ms
    }),
    {{skip, Method, <<"overlap driver">>}, 0}.

bunit_name(Class, Method) ->
    iolist_to_binary(io_lib:format("~s>>~s", [Class, Method])).

bunit_run(Class, Module, Method, Flat, SuiteFixture) ->
    case beamtalk_test_case:run_test_method(Class, Module, Method, Flat, SuiteFixture) of
        {pass, _} -> ok;
        {skip, _, _} -> ok;
        _ -> fail
    end.

%%% ---------------------------------------------------------------------------
%%% Mutation
%%% ---------------------------------------------------------------------------

%% FootprintFile is the merged JSON-lines output of the footprint runs. Answers
%% [{Name, LinesByModule, Funs}] for the tests of one layer that passed
%% unmutated.
read_footprints(File, Layer) ->
    {ok, Bin} = file:read_file(File),
    Rows = [json:decode(L) || L <- binary:split(Bin, <<"\n">>, [global]), L =/= <<>>],
    [
        {Name, Lines, Funs}
     || #{
            <<"layer">> := L,
            <<"kind">> := <<"test">>,
            <<"test">> := Name,
            <<"result">> := <<"ok">>,
            <<"lines">> := Lines,
            <<"funs">> := Funs
        } <- Rows,
        L =:= Layer,
        map_size(Lines) > 0 orelse Funs =/= []
    ].

mutate(Fd, Layer, Tests, MutMods) ->
    lists:foreach(
        fun(M) ->
            {M, OrigBin, File} = code:get_object_code(M),
            Forms = abstract_forms(File),
            Sites = mutation_sites(Forms),
            io:format(standard_error, "~p: ~b mutation sites~n", [M, length(Sites)]),
            try
                lists:foreach(fun(Site) -> mutate_one(Fd, Layer, Tests, M, Forms, Site) end, Sites)
            after
                {module, M} = code:load_binary(M, File, OrigBin)
            end
        end,
        MutMods
    ).

abstract_forms(BeamFile) ->
    {ok, {_, [{abstract_code, {raw_abstract_v1, Forms}}]}} =
        beam_lib:chunks(BeamFile, [abstract_code]),
    Forms.

mutate_one(Fd, Layer, Tests, M, Forms, {Id, Line, Desc, {FnName, From, To}}) ->
    Hit = [
        Name
     || {Name, Lines, _Funs} <- Tests,
        lists:any(fun(L) -> L >= From andalso L =< To end, maps:get(atom_to_binary(M), Lines, []))
    ],
    Base = #{
        layer => atom_to_binary(Layer),
        kind => <<"mutant">>,
        module => atom_to_binary(M),
        mutant => Id,
        line => Line,
        function => FnName,
        from => From,
        to => To,
        op => Desc,
        reached_by => length(Hit)
    },
    run_mutant(Fd, Layer, Base, M, Hit, fun() ->
        compile:forms(apply_mutation(Forms, Id), [binary, return_errors])
    end).

%% Loads the mutant built by Compile and runs the tests that reach it.
run_mutant(Fd, _Layer, Base, _M, [], _Compile) ->
    emit(Fd, Base#{status => <<"not_reached">>, killed_by => [], survived => []});
run_mutant(Fd, Layer, Base, M, Hit, Compile) ->
    case Compile() of
        {ok, M, Bin} ->
            {module, M} = code:load_binary(M, "mutant", Bin),
            Results = [{Name, run_named(Layer, Name)} || Name <- Hit],
            emit(Fd, Base#{
                status => <<"run">>,
                killed_by => [N || {N, R} <- Results, R =/= ok],
                timed_out => [N || {N, timeout} <- Results],
                survived => [N || {N, ok} <- Results]
            });
        _ ->
            emit(Fd, Base#{status => <<"invalid">>, killed_by => [], survived => []})
    end.

%%% Compiled class modules have no abstract code, so they are mutated from
%%% their Core Erlang: one mutant per method function, its body replaced by
%%% the atom '$mutant'. That breaks the selector as the class answers it,
%%% whichever Erlang function or BIF the method maps to.

mutate_core(Fd, Layer, Tests, CoreMods, CoreDir) ->
    lists:foreach(
        fun(M) ->
            {M, OrigBin, File} = code:get_object_code(M),
            Core = read_core(filename:join(CoreDir, atom_to_list(M) ++ ".core")),
            Defs = [
                {cerl:fname_id(N), cerl:fname_arity(N)}
             || {N, _} <- cerl:module_defs(Core)
            ],
            Sites = [FA || {F, _} = FA <- Defs, is_method_fun(F)],
            io:format(standard_error, "~p: ~b method mutants~n", [M, length(Sites)]),
            try
                lists:foreach(fun(FA) -> mutate_core_one(Fd, Layer, Tests, M, Core, FA) end, Sites)
            after
                {module, M} = code:load_binary(M, File, OrigBin)
            end
        end,
        CoreMods
    ).

read_core(File) ->
    {ok, Bin} = file:read_file(File),
    {ok, Tokens, _} = core_scan:string(unicode:characters_to_list(Bin)),
    {ok, Core} = core_parse:parse(Tokens),
    Core.

mutate_core_one(Fd, Layer, Tests, M, Core, {F, A}) ->
    FunName = iolist_to_binary(io_lib:format("~s:~s/~b", [M, F, A])),
    Hit = [Name || {Name, _Lines, Funs} <- Tests, lists:member(FunName, Funs)],
    Base = #{
        layer => atom_to_binary(Layer),
        kind => <<"mutant">>,
        module => atom_to_binary(M),
        mutant => iolist_to_binary(io_lib:format("~s/~b", [F, A])),
        line => 0,
        function => iolist_to_binary(io_lib:format("~s/~b", [F, A])),
        from => 0,
        to => 0,
        op => <<"method body -> '$mutant'">>,
        reached_by => length(Hit)
    },
    run_mutant(Fd, Layer, Base, M, Hit, fun() ->
        Defs = [
            case {cerl:fname_id(N), cerl:fname_arity(N)} of
                {F, A} -> {N, cerl:update_c_fun(Fun, cerl:fun_vars(Fun), cerl:c_atom('$mutant'))};
                _ -> Def
            end
         || {N, Fun} = Def <- cerl:module_defs(Core)
        ],
        %% The class is already registered; a mutant must not register it again.
        Attrs = [
            Attr
         || {Key, _} = Attr <- cerl:module_attrs(Core), cerl:concrete(Key) =/= on_load
        ],
        Mutated = cerl:update_c_module(
            Core, cerl:module_name(Core), cerl:module_exports(Core), Attrs, Defs
        ),
        compile:forms(Mutated, [from_core, binary, return_errors])
    end).

run_named(eunit, Name) ->
    [M, F] = binary:split(Name, <<":">>),
    Mod = binary_to_atom(M),
    Fun = binary_to_atom(F),
    Spec =
        case lists:suffix("_test_", atom_to_list(Fun)) of
            true -> {generator, Mod, Fun};
            false -> {Mod, Fun}
        end,
    {Res, _} = timed(fun() -> eunit_run(Spec) end, ?MUTANT_UNIT_TIMEOUT_MS),
    Res;
run_named(bunit, Name) ->
    [C, S] = binary:split(Name, <<">>">>),
    Class = binary_to_atom(C),
    Method = binary_to_atom(S),
    {Res, _} = timed(
        fun() ->
            {ok, _TestMethods, Flat, Module} = bunit_plan(Class),
            Self = self(),
            _ = beamtalk_test_case:run_suite_lifecycle(
                Class,
                Module,
                Flat,
                [Method],
                fun(SuiteFixture) ->
                    Self ! {mutant_result, bunit_run(Class, Module, Method, Flat, SuiteFixture)},
                    [{{skip, Method, <<"overlap driver">>}, 0}]
                end
            ),
            receive
                {mutant_result, R} -> R
            after 0 -> fail
            end
        end,
        ?MUTANT_UNIT_TIMEOUT_MS
    ),
    Res.

%%% Mutation operators. A site is {Id, Line, Description, {Function, From, To}};
%%% ids are the position of the site in a fixed traversal of the module's
%%% function forms, so the EUnit node and the BUnit node enumerate the same
%%% mutants. A mutant is run against every test that executed any line of the
%%% enclosing function (From..To): a mutated guard or clause head has no
%%% `cover` line of its own.
%%%
%%%   swap   relational / arithmetic operator replaced by its neighbour
%%%   int    integer literal N replaced by N + 1
%%%   bool   atom `true` replaced by `false` and the reverse
%%%   body   a function clause's body replaced by the atom '$mutant'

mutation_sites(Forms) ->
    {_, {_, _, Sites}} = walk(Forms, {0, -1, []}),
    lists:reverse(Sites).

apply_mutation(Forms, Id) ->
    {Mutated, _} = walk(Forms, {0, Id, []}),
    Mutated.

walk(Forms, Acc0) ->
    lists:mapfoldl(
        fun
            ({function, Anno, Name, Arity, _} = Form, Acc) ->
                From = erl_anno:line(Anno),
                To = erl_syntax_lib:fold(fun(N, Max) -> max(node_line(N), Max) end, From, Form),
                Fn = {iolist_to_binary(io_lib:format("~s/~b", [Name, Arity])), From, To},
                {Tree, Acc1} = erl_syntax_lib:mapfold(
                    fun(Node, A) -> visit(Node, Fn, A) end, Acc, Form
                ),
                {erl_syntax:revert(Tree), Acc1};
            (Form, Acc) ->
                {Form, Acc}
        end,
        Acc0,
        Forms
    ).

node_line(Node) ->
    try erl_anno:line(erl_syntax:get_pos(Node)) of
        L when is_integer(L) -> L;
        _ -> 0
    catch
        _:_ -> 0
    end.

visit(Node, Fn, {Next, Target, Sites} = Acc) ->
    case mutant_of(Node) of
        none ->
            {Node, Acc};
        {Desc, Replacement} ->
            Acc1 = {Next + 1, Target, [{Next, node_line(Node), Desc, Fn} | Sites]},
            case Next =:= Target of
                true -> {erl_syntax:copy_attrs(Node, Replacement), Acc1};
                false -> {Node, Acc1}
            end
    end.

mutant_of(Node) ->
    case erl_syntax:type(Node) of
        infix_expr ->
            Op = erl_syntax:operator_name(erl_syntax:infix_expr_operator(Node)),
            case swap(Op) of
                none ->
                    none;
                New ->
                    {
                        iolist_to_binary(io_lib:format("swap ~s -> ~s", [Op, New])),
                        erl_syntax:infix_expr(
                            erl_syntax:infix_expr_left(Node),
                            erl_syntax:operator(New),
                            erl_syntax:infix_expr_right(Node)
                        )
                    }
            end;
        integer ->
            N = erl_syntax:integer_value(Node),
            {
                iolist_to_binary(io_lib:format("int ~b -> ~b", [N, N + 1])),
                erl_syntax:integer(N + 1)
            };
        atom ->
            case erl_syntax:atom_value(Node) of
                true -> {<<"bool true -> false">>, erl_syntax:atom(false)};
                false -> {<<"bool false -> true">>, erl_syntax:atom(true)};
                _ -> none
            end;
        clause ->
            %% Only clauses with a real position (function, case, fun, ...).
            case node_line(Node) of
                L when L > 0 ->
                    {
                        <<"body -> '$mutant'">>,
                        erl_syntax:clause(
                            erl_syntax:clause_patterns(Node),
                            erl_syntax:clause_guard(Node),
                            [erl_syntax:atom('$mutant')]
                        )
                    };
                _ ->
                    none
            end;
        _ ->
            none
    end.

swap('<') -> '=<';
swap('=<') -> '<';
swap('>') -> '>=';
swap('>=') -> '>';
swap('==') -> '/=';
swap('/=') -> '==';
swap('=:=') -> '=/=';
swap('=/=') -> '=:=';
swap('+') -> '-';
swap('-') -> '+';
swap('andalso') -> 'orelse';
swap('orelse') -> 'andalso';
swap(_) -> none.
