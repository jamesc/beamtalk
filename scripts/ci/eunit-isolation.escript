#!/usr/bin/env escript
%% -*- erlang -*-
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0
%%
%% EUnit test-isolation check (BT-4934).
%%
%% The default `rebar3 eunit` run uses one fixed module order in one node, so a
%% test module that relies on state another module left behind (a registered
%% class, a running standalone `beamtalk_announcements`, an app started by an
%% earlier module) passes there and fails alone or in another order. This
%% script runs the suites in the orders that expose those dependencies.
%%
%% Usage (from runtime/, after `just build-stdlib`; use `just test-isolation`):
%%
%%   eunit-isolation.escript alone   [--jobs N] [--only M1,M2]
%%   eunit-isolation.escript reverse [--part P] [--shard I/N] [--only M1,M2]
%%   eunit-isolation.escript random  [--seed S] [--part P] [--shard I/N] [--only M1,M2]
%%   eunit-isolation.escript forward [--only M1,M2]       (control: sorted order)
%%   eunit-isolation.escript culprit VICTIM [--jobs N]    (who pollutes VICTIM?)
%%   eunit-isolation.escript groups  [--groups N] [--group I] [--check-cases DIR] [--cover DIR]
%%                                                         (node groups, BT-6078)
%%
%% `--part runtime|stdlib` (reverse, random, forward, alone) runs one of the two
%% nodes' suites: `runtime` is the runtime+workspace+compiler+test_support node,
%% `stdlib` the stdlib one.
%% `--shard I/N` (reverse, random, forward; I is 1..N) runs
%% only the modules `erlang:phash2(Module, N)` puts in shard I, in each node, in that mode's order: N jobs each run a
%% shard (BT-6158). The shards together run every module once. A module is only
%% ordered against the modules of its own shard, so a state leak from a module of
%% another shard is not looked for; `--part` and `--shard` cut the pairs the same way.
%% A failure in reverse, random, forward or alone ends with the commands that
%% reproduce it: the seed (random), the module alone, and `culprit`.
%%
%% Any mode takes `--skip-prepare` to reuse the existing `_build/test` instead of
%% running rebar3 first (debugging only: it must be up to date).
%% `--module-limit SECONDS` (reverse, random, forward) replaces the 5 minutes after
%% which a node is stopped because the module it is at does not finish. The report
%% then names that module and the last test it started.
%%
%% Modes:
%%   alone    every suite in its own fresh `erl` node, N nodes at a time. Also
%%            prints `DIRTY after M: ...` for a suite that leaves a bare-started
%%            `beamtalk_*` server, or classes with no runtime app, behind
%%            (the things that make a later module's runtime start fail).
%%   reverse  every suite, in one node per group, in reverse module order.
%%            A module that leaves actors running fails (`LEAK after M: ...`), here
%%            and in random, forward and groups. One that leaves class modules
%%            without a class is only named (`CLASS MODULES left by M: ...`).
%%   random   as reverse, in a shuffled order; the seed is printed, and
%%            `--seed S` reproduces it.
%%   forward  as reverse, in sorted order (a control for the other two).
%%   culprit  VICTIM is a module that fails in reverse/random order but passes
%%            alone: runs `[X, VICTIM]` in a fresh node for every other module X
%%            and lists the X after which VICTIM fails, i.e. who leaves state behind.
%%
%%   groups   the whole suite as N fresh nodes at once (N = the number of cores, on
%%            Windows one fewer, or `--groups N` / EUNIT_ISOLATION_GROUPS). A module goes to group
%%            `erlang:phash2(ModuleName, N)`: no timing file, and a new module does
%%            not move any other. rebar3 starts once, for the compile. Each node has
%%            its own working directory (`_build/isolation/group_I/cwd`) for the
%%            files the test sys.config writes by relative path. A failure prints
%%            the group, the module and the command that reruns that group:
%%            `--group I` runs only group I of N. `--check-cases DIR` compares the
%%            test cases the nodes ran with the surefire XML of a `rebar3 eunit` run
%%            made with BEAMTALK_EUNIT_SUREFIRE_DIR=DIR (same count, same names),
%%            and a mismatch fails the run. `--cover DIR` instruments, in every node, the
%%            modules `rebar3 eunit --cover` does, and writes each node's data to
%%            `DIR/eunit_group_I.coverdata`, for the caller to merge (`just
%%            coverage-runtime`, BT-7231). The result and times are also written to
%%            `_build/isolation/groups-summary.md` for the CI job summary, and each
%%            node's output to `_build/isolation/group_I/node.log`. This is
%%            `just test-runtime` on every platform (BT-6084); the nightly also
%%            runs the suite in one node (`just test-runtime-one-node`).
%%
%% The suites are the modules `runtime/rebar.config.script` computes for
%% `rebar3 eunit` (`beamtalk_eunit_modules`, derived from `eunit_tests`,
%% `EunitApps` and `EunitExcluded`) and for `rebar3 eunit --dir=apps/beamtalk_stdlib/test`.
%% This script has no discovery of its own. In `alone`/`reverse`/`random`/`forward`
%% the "group" mirrors the normal run: the runtime+workspace+compiler+test_support
%% suites share a node, stdlib suites run in a second one (`just test-runtime`).
%% `--only` takes a suite name or a `M_tests` companion of one.
%%
%% Each node gets the environment `just test-runtime` uses
%% (BEAMTALK_NO_FILE_LOG=1, BEAMTALK_NO_FOREGROUND_PRUNE=1, cover off without `--cover`), the
%% rebar3 `test` profile's code paths and the EUnit `sys.config`. rebar3 is run
%% once up front only to compile the test profile and the test fixtures (a
%% rebar3 invocation costs ~45s, far too much to pay per module).
%%
%% Prints a table (module, tests, failures, time) and exits non-zero when any
%% module fails. Failure detail follows the table.

-mode(compile).

-define(NODE_TIMEOUT_MS, 900000).
%% The limit of `reverse`, `random` and `forward`, which run the suite in one node: no module
%% goes this long without finishing. The node as a whole has no limit but the job's, so a
%% growing suite does not reach one (BT-7091). The slowest module takes 1.5 minutes on a CI
%% runner and 2.5 on a slow machine (2026-12-24). `--module-limit SECONDS` replaces it.
-define(MODULE_LIMIT_MS, 300000).
%% EUnit's `verbose` line of a test, and its result when it is on the same line.
-define(TEST_LINE, "^ *(\\w+:(?: ?\\d+:)? .+?)\\.\\.\\.((?:\\[[\\d.]+ s\\] )?(?:ok|\\*[^*\\n]+\\*))?").
%% A node group runs about a quarter of the suite, in 3 to 6 minutes on a CI runner
%% (2026-12-23), so 12 minutes is enough for four groups or more and is below the limit
%% of `test-runtime`: a node that hangs is reported with its output, not cut off with the
%% job. `otp-window-runtime` builds first in its 20 minutes, so it can be cut off; the
%% uploaded `node.log` then holds the output so far. Fewer groups (a machine with fewer cores) are larger and get more, up to 30.
%% Windows takes about three times as long: a third of the suite ran 14 minutes. Its 30
%% minutes for three groups and the build before them end within the nightly job's 50.
group_timeout_ms(Groups) ->
    case os:type() of
        {win32, _} -> max(30, 90 div Groups);
        _ -> min(30, max(12, 48 div Groups))
    end * 60000.

main(Args) ->
    {Mode, Opts} = parse_args(Args),
    ok = file:set_cwd(runtime_root()),
    case Mode of
        groups -> main_groups(Opts);
        _ -> main_orders(Mode, Opts)
    end.

main_orders(Mode, Opts) ->
    Seed = seed(Mode, Opts),
    Only = maps:get(only, Opts, all),
    Groups =
        case maps:get(order, Opts, undefined) of
            undefined ->
                {RuntimeMods, StdlibMods} = module_set(),
                check_names(RuntimeMods ++ StdlibMods, Only),
                Part = maps:get(part, Opts, all),
                Shard = maps:get(shard, Opts, all),
                [
                    {runtime, shard(only(RuntimeMods, Only), Shard)}
                 || Part =:= all orelse Part =:= runtime
                ] ++
                    [
                        {stdlib, shard(only(StdlibMods, Only), Shard)}
                     || Part =:= all orelse Part =:= stdlib
                    ];
            %% An explicit order (from `--print-order`, minimised by hand or by a
            %% delta-debugging driver) runs exactly these modules, in this order,
            %% in one node: reproduces an order dependency with fewer modules.
            Order ->
                %% Distinct report directory per order, so concurrent minimisation
                %% runs do not delete each other's results.
                [{list_to_atom("custom_" ++ integer_to_list(erlang:phash2(Order))), Order}]
        end,
    Total = lists:sum([length(M) || {_, M} <- Groups]),
    erlang:put(isolation_part, maps:get(part, Opts, all)),
    erlang:put(isolation_shard, maps:get(shard, Opts, all)),
    Total > 0 orelse fail("no EUnit modules found (--only filter too narrow?)"),
    maps:get(print_order, Opts, false) andalso print_order(Mode, Groups, Seed),
    maps:get(skip_prepare, Opts, false) orelse prepare(),
    Paths = code_paths(),
    Start = erlang:monotonic_time(millisecond),
    Results =
        case Mode of
            culprit ->
                culprit(maps:get(victim, Opts), lists:append([M || {_, M} <- Groups]), Paths,
                    maps:get(jobs, Opts, default_jobs()));
            alone ->
                Jobs = maps:get(jobs, Opts, default_jobs()),
                io:format("Mode: alone, ~b modules, ~b parallel nodes~n", [Total, Jobs]),
                run_alone(lists:append([M || {_, M} <- Groups]), Paths, Jobs);
            _ ->
                io:format("Mode: ~s, ~b modules~n", [Mode, Total]),
                Mode =:= random andalso io:format("Seed: ~b~n", [Seed]),
                lists:append([
                    run_ordered(order(Mode, Mods, Seed), Paths, Group,
                        maps:get(module_limit, Opts, ?MODULE_LIMIT_MS))
                 || {Group, Mods} <- Groups, Mods =/= []
                ])
        end,
    Elapsed = erlang:monotonic_time(millisecond) - Start,
    report(Mode, Seed, Results, Elapsed).

%%% ── arguments ────────────────────────────────────────────────────────────

parse_args(["culprit", Victim | Rest]) ->
    {culprit, (parse_opts(Rest, #{}))#{victim => Victim}};
parse_args([ModeStr | Rest]) when
    ModeStr =:= "alone";
    ModeStr =:= "reverse";
    ModeStr =:= "random";
    ModeStr =:= "forward";
    ModeStr =:= "groups"
->
    {list_to_atom(ModeStr), parse_opts(Rest, #{})};
parse_args(_) ->
    fail("usage: eunit-isolation.escript alone|reverse|random|forward|groups|culprit VICTIM [--jobs N] [--groups N] [--group I] [--check-cases DIR] [--cover DIR] [--skip-prepare] [--seed S] [--part runtime|stdlib] [--shard I/N] [--only M1,M2] [--module-limit SECONDS]").

parse_opts([], Acc) ->
    Acc;
parse_opts(["--skip-prepare" | Rest], Acc) ->
    parse_opts(Rest, Acc#{skip_prepare => true});
parse_opts(["--module-limit", S | Rest], Acc) ->
    parse_opts(Rest, Acc#{module_limit => list_to_integer(S) * 1000});
parse_opts(["--print-order" | Rest], Acc) ->
    parse_opts(Rest, Acc#{print_order => true});
parse_opts(["--order", L | Rest], Acc) ->
    parse_opts(Rest, Acc#{order => string:tokens(L, ",")});
parse_opts(["--jobs", N | Rest], Acc) ->
    parse_opts(Rest, Acc#{jobs => list_to_integer(N)});
parse_opts(["--seed", S | Rest], Acc) ->
    parse_opts(Rest, Acc#{seed => list_to_integer(S)});
parse_opts(["--groups", N | Rest], Acc) ->
    parse_opts(Rest, Acc#{groups => list_to_integer(N)});
parse_opts(["--group", I | Rest], Acc) ->
    parse_opts(Rest, Acc#{group => list_to_integer(I)});
parse_opts(["--check-cases", Dir | Rest], Acc) ->
    parse_opts(Rest, Acc#{check_cases => filename:absname(Dir)});
parse_opts(["--cover", Dir | Rest], Acc) ->
    parse_opts(Rest, Acc#{cover => filename:absname(Dir)});
parse_opts(["--part", P | Rest], Acc) when P =:= "runtime"; P =:= "stdlib"; P =:= "all" ->
    parse_opts(Rest, Acc#{part => list_to_atom(P)});
parse_opts(["--shard", Spec | Rest], Acc) ->
    parse_opts(Rest, Acc#{shard => parse_shard(Spec)});
parse_opts(["--only", L | Rest], Acc) ->
    parse_opts(Rest, Acc#{only => string:tokens(L, ",")});
parse_opts([Other | _], _) ->
    fail("unknown argument: " ++ Other).

%% `--shard I/N`: shard I of N, I from 1; held as the 0-based group `phash2` gives.
parse_shard(Spec) ->
    case string:tokens(Spec, "/") of
        [I, N] ->
            try {list_to_integer(I), list_to_integer(N)} of
                {SI, SN} when SN >= 1, SI >= 1, SI =< SN -> {SI - 1, SN};
                _ -> fail("--shard I/N needs 1 <= I <= N, got " ++ Spec)
            catch
                error:badarg -> fail("--shard I/N needs two integers, got " ++ Spec)
            end;
        _ ->
            fail("--shard I/N needs two integers, got " ++ Spec)
    end.

%% `--print-order`: print each group's module order for this mode and seed, one
%% `ORDER <group> <m1,m2,...>` line per group, and stop. Feed a (sub)list back
%% with `forward --order m1,m2,...` to reproduce or minimise a failure.
print_order(Mode, Groups, Seed) ->
    lists:foreach(
        fun({Group, Mods}) ->
            io:format("ORDER ~s ~s~n", [Group, string:join(order(Mode, Mods, Seed), ",")])
        end,
        Groups
    ),
    halt(0).

seed(random, #{seed := S}) -> S;
seed(random, _) -> erlang:phash2({os:system_time(), self()}, 1 bsl 31);
seed(_, _) -> undefined.

default_jobs() ->
    case os:getenv("EUNIT_ISOLATION_JOBS") of
        false -> max(1, min(4, erlang:system_info(logical_processors_available)));
        V -> list_to_integer(V)
    end.

%%% ── discovery ────────────────────────────────────────────────────────────

%% This script lives in <repo>/scripts/ci; the runtime umbrella is <repo>/runtime.
runtime_root() ->
    Script = filename:absname(escript:script_name()),
    filename:join([filename:dirname(filename:dirname(filename:dirname(Script))), "runtime"]).

%% The EUnit suites, as `{RuntimeAndWorkspaceAndCompilerSuites, StdlibSuites}`:
%% the `beamtalk_eunit_modules` runtime/rebar.config.script derives from the same
%% values as `eunit_tests`. The script is evaluated here the way rebar3 evaluates
%% it (CONFIG and SCRIPT bound), so rebar3 does not start to learn the list and
%% there is no second copy of the discovery rule.
module_set() ->
    case proplists:get_value(beamtalk_eunit_modules, rebar_config()) of
        #{runtime := R, stdlib := S} ->
            {[atom_to_list(M) || M <- R], [atom_to_list(M) || M <- S]};
        Other ->
            fail(io_lib:format("rebar.config.script gave no beamtalk_eunit_modules: ~p", [Other]))
    end.

rebar_config() ->
    ConfigFile = filename:join(runtime_root(), "rebar.config"),
    Script = ConfigFile ++ ".script",
    {ok, Config} = file:consult(ConfigFile),
    case file:script(Script, [{'CONFIG', Config}, {'SCRIPT', Script}]) of
        {ok, Evaluated} ->
            Evaluated;
        {error, Reason} ->
            fail(io_lib:format("cannot evaluate rebar.config.script: ~p", [Reason]))
    end.

%% `--shard I/N`: the modules of shard I. The same hash as the node groups', so a
%% module's shard depends on its name only.
shard(Mods, all) -> Mods;
shard(Mods, {I, N}) -> [M || M <- Mods, group_of(M, N) =:= I].

%% `--only` names suites; the name of a suite's `M_tests` companion (which EUnit
%% runs with M) selects M.
only(Mods, all) ->
    Mods;
only(Mods, Names) ->
    [M || M <- Mods, lists:member(M, Names) orelse lists:member(M ++ "_tests", Names)].

%% A name that is no suite would otherwise be left out without a word, and the
%% run would pass with fewer tests than were asked for.
check_names(_Mods, all) ->
    ok;
check_names(Mods, Names) ->
    case [N || N <- Names, only(Mods, [N]) =:= []] of
        [] -> ok;
        Unknown -> fail("--only names no EUnit suite: " ++ lists:join(", ", Unknown))
    end.

%%% ── preparation ──────────────────────────────────────────────────────────

%% Compile the rebar3 `test` profile (src with -DTEST, test dirs, meck) and the
%% fixtures the eunit pre-hook builds. `--module` of an existing tiny suite is
%% the cheapest way to make rebar3 do exactly what a normal eunit run does.
prepare() ->
    io:format("Preparing test build (rebar3 eunit, one module)...~n"),
    {Status, Out} = cmd("rebar3", ["eunit", "--cover=false", "--module=beamtalk_wire_tests"], []),
    case Status of
        0 -> ok;
        _ -> fail("rebar3 eunit preparation failed:\n" ++ binary_to_list(Out))
    end.

code_paths() ->
    Libs = filelib:wildcard("_build/test/lib/*"),
    Ebins = [filename:absname(filename:join(L, "ebin")) || L <- Libs],
    Tests = [
        filename:absname(filename:join(L, "test"))
     || L <- Libs, filelib:is_dir(filename:join(L, "test"))
    ],
    Ebins ++ Tests.

%% What `rebar3 eunit --cover` instruments: the modules of the project's own apps, without
%% `cover_excl_mods` (the compiled Beamtalk modules, which cover cannot read).
cover_beams() ->
    Excluded = proplists:get_value(cover_excl_mods, rebar_config(), []),
    [
        filename:absname(Beam)
     || Beam <- filelib:wildcard("_build/test/lib/beamtalk_*/ebin/*.beam"),
        not lists:member(list_to_atom(filename:basename(Beam, ".beam")), Excluded)
    ].

%%% ── ordering ─────────────────────────────────────────────────────────────

order(forward, Mods, _) ->
    Mods;
order(reverse, Mods, _) ->
    lists:reverse(Mods);
order(random, Mods, Seed) ->
    rand:seed(exsss, {Seed, Seed, Seed}),
    [M || {_, M} <- lists:sort([{rand:uniform(), M} || M <- Mods])].

%%% ── node groups (BT-6078) ───────────────────────────────────────────────

main_groups(Opts) ->
    N = maps:get(groups, Opts, default_groups()),
    N >= 1 orelse fail("--groups must be at least 1"),
    {RuntimeMods, StdlibMods} = module_set(),
    check_names(RuntimeMods ++ StdlibMods, maps:get(only, Opts, all)),
    All = lists:sort(only(RuntimeMods, maps:get(only, Opts, all)) ++ only(StdlibMods, maps:get(only, Opts, all))),
    Groups0 = [{I, [M || M <- All, group_of(M, N) =:= I]} || I <- lists:seq(0, N - 1)],
    Groups =
        case maps:get(group, Opts, all) of
            all -> Groups0;
            G when G >= 0, G < N -> [{G, Mods} || {I, Mods} <- Groups0, I =:= G];
            G -> fail(io_lib:format("--group ~b is outside 0..~b", [G, N - 1]))
        end,
    Total = lists:sum([length(M) || {_, M} <- Groups]),
    Total > 0 orelse fail("no EUnit modules found (--only filter too narrow?)"),
    PrepStart = erlang:monotonic_time(millisecond),
    maps:get(skip_prepare, Opts, false) orelse prepare(),
    PrepMs = erlang:monotonic_time(millisecond) - PrepStart,
    Paths = code_paths(),
    io:format("Mode: groups, ~b modules in ~b node groups at once~n", [Total, length(Groups)]),
    [io:format("  group ~b/~b: ~b modules~n", [I, N, length(Mods)]) || {I, Mods} <- Groups],
    Start = erlang:monotonic_time(millisecond),
    Cover =
        case Opts of
            #{cover := CoverDir} ->
                ok = filelib:ensure_dir(filename:join(CoverDir, "x")),
                %% Of a run with more groups: the caller merges whatever is there.
                [ok = file:delete(F) || F <- filelib:wildcard(cover_file(CoverDir, "*"))],
                {CoverDir, cover_beams()};
            #{} ->
                none
        end,
    Results = run_groups(Groups, N, Paths, Cover),
    Elapsed = erlang:monotonic_time(millisecond) - Start,
    Check =
        case maps:get(check_cases, Opts, undefined) of
            undefined -> not_requested;
            RefDir -> check_cases(RefDir, [I || {I, _} <- Groups], maps:get(group, Opts, all) =/= all)
        end,
    write_summary(N, Groups, Results, Elapsed, PrepMs, Check),
    report(groups, undefined, Results, Elapsed, Check).

cover_file(Dir, Group) -> filename:join(Dir, "eunit_group_" ++ Group ++ ".coverdata").

%% The module name decides the group, nothing else: erlang:phash2/2 is portable
%% across OTP versions and runs, so a module keeps its group until N changes.
group_of(Mod, N) -> erlang:phash2(Mod, N).

default_groups() ->
    case os:getenv("EUNIT_ISOLATION_GROUPS") of
        false ->
            Cores =
                case erlang:system_info(logical_processors_available) of
                    C when is_integer(C), C >= 1 -> C;
                    _ -> max(1, erlang:system_info(schedulers))
                end,
            %% With a node on every core of the 4-core Windows runner, tests ran into EUnit's
            %% limit of 5 s and the suite took longer than with 3 nodes (2026-12-27).
            case os:type() of
                {win32, _} -> max(1, Cores - 1);
                _ -> Cores
            end;
        V ->
            list_to_integer(V)
    end.

%% One fresh node per group, all at once. Each result carries its group; the
%% results come in group order, the progress lines as each group ends.
run_groups(Groups, N, Paths, Cover) ->
    Parent = self(),
    Running = maps:from_list([
        {
            spawn_monitor(fun() ->
                Parent ! {group_done, self(), run_group(I, N, Mods, Paths, Cover)}
            end),
            I
        }
     || {I, Mods} <- Groups, Mods =/= []
    ]),
    lists:append([Rs || {_, Rs} <- lists:sort(await_groups(Running, N))]).

await_groups(Running, _N) when map_size(Running) =:= 0 ->
    [];
await_groups(Running, N) ->
    receive
        {group_done, Pid, Rs} ->
            [{Pid, MRef} = Key] = [K || {P, _} = K <- maps:keys(Running), P =:= Pid],
            erlang:demonitor(MRef, [flush]),
            {I, Rest} = maps:take(Key, Running),
            progress_group(I, N, Rs),
            [{I, Rs} | await_groups(Rest, N)];
        {'DOWN', MRef, process, Pid, Why} when is_map_key({Pid, MRef}, Running) ->
            I = maps:get({Pid, MRef}, Running),
            fail(io_lib:format("node group ~b runner died: ~p", [I, Why]))
    end.

run_group(I, N, Mods, Paths, Cover) ->
    Tag = "group_" ++ integer_to_list(I),
    Opts = #{cwd => true, timeout_ms => group_timeout_ms(N)},
    Rs =
        case Cover of
            none ->
                run_node(Mods, Paths, Tag, Opts);
            {Dir, Beams} ->
                File = cover_file(Dir, integer_to_list(I)),
                Rs0 = run_node(Mods, Paths, Tag, Opts#{cover => {File, Beams}}),
                %% The node exports last, so without the file it stopped early. Failed tests
                %% are reported as such; passed ones must not hide that data is missing.
                filelib:is_regular(File) orelse
                    lists:any(fun(#{failures := F}) -> F > 0 end, Rs0) orelse
                    fail(io_lib:format("node group ~b wrote no cover data; see ~ts", [
                        I, filename:join(report_dir(Tag), "node.log")
                    ])),
                Rs0
        end,
    [R#{group => I, groups => N} || R <- leaks_fail(report_dir(Tag), Rs)].

progress_group(I, N, Rs) ->
    Failed = [M || #{module := M, failures := F} <- Rs, F > 0],
    io:format(
        "  group ~b/~b done: ~b modules, ~b failed~n",
        [I, N, length(Rs), length(Failed)]
    ).

%% Prints, for a failed module, where it ran and how to run just that group again.
repro_lines(#{module := M, group := I, groups := N}) ->
    io_lib:format(
        "  ~s: group ~b of ~b\n"
        "    rerun the group:  just test-isolation groups --groups ~b --group ~b\n"
        "    rerun the module: just test-isolation alone --only ~s\n"
        "    its files:        runtime/_build/isolation/group_~b/ (node.log; cwd/ holds what the node wrote)\n",
        [M, I, N, N, I, M, I]
    );
repro_lines(#{module := M}) ->
    io_lib:format("  ~s\n", [M]).

%% The commands that reproduce a failure of an ordered mode (BT-6051): the same
%% order again (the seed, for random), each failed module alone, and `culprit`,
%% which names the module that leaves the state behind.
order_repro(Mode, Seed, Failed) ->
    Part =
        case erlang:get(isolation_part) of
            P when P =:= runtime; P =:= stdlib -> io_lib:format(" --part ~s", [P]);
            _ -> ""
        end,
    Shard =
        case erlang:get(isolation_shard) of
            {SI, SN} -> io_lib:format(" --shard ~b/~b", [SI + 1, SN]);
            _ -> ""
        end,
    Again =
        case Seed of
            undefined -> io_lib:format("just test-isolation ~s~s~s", [Mode, Part, Shard]);
            _ -> io_lib:format("just test-isolation ~s --seed ~b~s~s", [Mode, Seed, Part, Shard])
        end,
    [
        io_lib:format("  same order again:  ~s~n", [Again]),
        [
            io_lib:format(
                "  ~s~n    alone:   just test-isolation alone --only ~s~n"
                "    culprit: just test-isolation culprit ~s~n",
                [M, M, M]
            )
         || #{module := M} <- Failed
        ]
    ].

%% The cases a `rebar3 eunit` run ran (surefire XML in RefDir, written because
%% BEAMTALK_EUNIT_SUREFIRE_DIR was set) against the cases the node groups ran
%% (the XML each node wrote). Names are the `name` attribute of each `<testcase>`;
%% the lists are compared as multisets, so a case counted twice shows. With
%% `--group I` only some groups ran, so only the count of what ran is shown.
check_cases(RefDir, GroupIds, Partial) ->
    Ref = case_names(RefDir),
    Ran = lists:sort(lists:append([
        case_names(report_dir("group_" ++ integer_to_list(I))) || I <- GroupIds
    ])),
    Ref =/= [] orelse fail("--check-cases: no surefire XML in " ++ RefDir ++ " (run `rebar3 eunit` with BEAMTALK_EUNIT_SUREFIRE_DIR set first)"),
    case Partial of
        true ->
            {partial, length(Ran), length(Ref)};
        false ->
            Missing = Ref -- Ran,
            Extra = Ran -- Ref,
            case {Missing, Extra} of
                {[], []} -> {ok, length(Ran)};
                _ -> {mismatch, length(Ref), length(Ran), Missing, Extra}
            end
    end.

case_names(Dir) ->
    lists:sort(lists:append([
        begin
            {ok, Xml} = file:read_file(F),
            case re:run(Xml, "<testcase[^>]*?\\sname=\"([^\"]*)\"", [global, {capture, [1], binary}]) of
                {match, Ms} -> [N || [N] <- Ms];
                nomatch -> []
            end
        end
     || F <- filelib:wildcard(filename:join(Dir, "TEST-*.xml"))
    ])).

check_lines(not_requested) ->
    "case check: not requested (--check-cases DIR)";
check_lines({ok, N}) ->
    io_lib:format("case check: OK, ~b cases, the same names as the rebar3 run", [N]);
check_lines({partial, Ran, Ref}) ->
    io_lib:format("case check: not compared (one group ran: ~b cases of ~b in the rebar3 run)", [Ran, Ref]);
check_lines({mismatch, Ref, Ran, Missing, Extra}) ->
    io_lib:format(
        "case check: MISMATCH, rebar3 run ~b cases, node groups ~b~n"
        "  ~b only in the rebar3 run (first 20):~n~s"
        "  ~b only in the node groups (first 20):~n~s",
        [Ref, Ran, length(Missing), name_lines(Missing), length(Extra), name_lines(Extra)]
    ).

name_lines(Names) ->
    [["    ", unescape(N), "\n"] || N <- lists:sublist(Names, 20)].

%% Markdown for the CI job summary: what ran, how long, and whether it agrees
%% with the rebar3 run. Written even when the run fails.
write_summary(N, Groups, Results, ElapsedMs, PrepMs, Check) ->
    Tests = lists:sum([T || #{tests := T} <- Results]),
    Failed = [R || R = #{failures := F} <- Results, F > 0],
    Rows = [
        io_lib:format(
            "| ~b | ~b | ~b | ~b | ~.1f |~n",
            [
                I,
                length(Mods),
                lists:sum([T || #{group := G, tests := T} <- Results, G =:= I]),
                length([x || #{group := G, failures := F} <- Results, G =:= I, F > 0]),
                lists:sum([Ms || #{group := G, time_ms := Ms} <- Results, G =:= I]) / 1000
            ]
        )
     || {I, Mods} <- Groups
    ],
    Md = [
        "### EUnit node groups\n\n",
        io_lib:format(
            "~b groups at once, ~b modules, ~b tests, ~b modules failed, **wall time ~.1fs** "
            "(plus ~.1fs for the one rebar3 start that compiles the test build)~n~n",
            [N, length(Results), Tests, length(Failed), ElapsedMs / 1000, PrepMs / 1000]
        ),
        io_lib:format("~s~n~n", [check_lines(Check)]),
        "| group | modules | tests | failed modules | summed module time (s) |\n",
        "|---|---|---|---|---|\n",
        Rows
    ],
    File = filename:absname(filename:join(["_build", "isolation", "groups-summary.md"])),
    ok = filelib:ensure_dir(File),
    ok = file:write_file(File, Md).

%%% ── running nodes ────────────────────────────────────────────────────────

node_env() ->
    [
        {"BEAMTALK_NO_FILE_LOG", "1"},
        {"BEAMTALK_NO_FOREGROUND_PRUNE", "1"}
    ].

%% One fresh node per module, at most Jobs at a time. Each module gets its own
%% report directory and its own working directory is the runtime root (as in a
%% rebar3 run).
run_alone(Mods, Paths, Jobs) ->
    Parent = self(),
    Pending = [{M, make_ref()} || M <- Mods],
    pool(Pending, Jobs, 0, [], Parent, Paths).

pool([], _Jobs, 0, Acc, _Parent, _Paths) ->
    Acc;
pool([{M, Ref} | Rest], Jobs, Running, Acc, Parent, Paths) when Running < Jobs ->
    spawn_link(fun() -> Parent ! {done, Ref, run_node([M], Paths, M)} end),
    pool(Rest, Jobs, Running + 1, Acc, Parent, Paths);
pool(Pending, Jobs, Running, Acc, Parent, Paths) ->
    receive
        {done, _Ref, Rs} ->
            progress(Rs),
            pool(Pending, Jobs, Running - 1, Rs ++ Acc, Parent, Paths)
    end.

%% Runs `[X, Victim]` in a fresh node for every other module X; returns one
%% result per X whose run made the victim fail (and is then reported as failing
%% under X's name, so the table lists the polluters). Prints each polluter.
culprit(Victim0, Mods, Paths, Jobs) ->
    %% A `M_tests` companion names the suite M that runs it.
    Victim =
        case lists:member(Victim0, Mods) of
            true -> Victim0;
            false -> lists:foldl(fun(M, V) -> case M ++ "_tests" of Victim0 -> M; _ -> V end end, Victim0, Mods)
        end,
    lists:member(Victim, Mods) orelse fail("unknown module: " ++ Victim0),
    Others = [M || M <- Mods, M =/= Victim],
    io:format("Mode: culprit for ~s, ~b candidates, ~b parallel nodes~n", [Victim, length(Others), Jobs]),
    Parent = self(),
    Pending = [{X, make_ref()} || X <- Others],
    culprit_pool(Pending, Jobs, 0, [], Parent, Paths, Victim).

culprit_pool([], _Jobs, 0, Acc, _Parent, _Paths, _Victim) ->
    Acc;
culprit_pool([{X, Ref} | Rest], Jobs, Running, Acc, Parent, Paths, Victim) when Running < Jobs ->
    spawn_link(fun() ->
        Rs = run_node([X, Victim], Paths, "culprit_" ++ Victim ++ "_after_" ++ X),
        Parent ! {culprit_done, Ref, X, Rs}
    end),
    culprit_pool(Rest, Jobs, Running + 1, Acc, Parent, Paths, Victim);
culprit_pool(Pending, Jobs, Running, Acc, Parent, Paths, Victim) ->
    receive
        {culprit_done, _Ref, X, Rs} ->
            Acc1 =
                case [R || R = #{module := M, failures := F} <- Rs, M =:= Victim, F > 0] of
                    [] ->
                        Acc;
                    [R | _] ->
                        io:format("  ~s fails after ~s~n", [Victim, X]),
                        [R#{module => X ++ " (then " ++ Victim ++ ")"} | Acc]
                end,
            culprit_pool(Pending, Jobs, Running - 1, Acc1, Parent, Paths, Victim)
    end.

progress(Rs) ->
    [io:format("  ~-60s ~s~n", [M, status_word(R)]) || R = #{module := M} <- Rs],
    ok.

status_word(#{failures := 0, crashed := false}) -> "ok";
status_word(_) -> "FAILED".

run_ordered(Mods, Paths, Group, ModuleLimit) ->
    io:format("Group ~s: ~b modules in one node~n", [Group, length(Mods)]),
    Rs = run_node(Mods, Paths, atom_to_list(Group), #{module_limit => ModuleLimit}),
    leaks_fail(report_dir(atom_to_list(Group)), Rs).

%% After each module of a node that runs several, which actor instances (by class) are alive that
%% were not after the previous module. The module fails (BT-7331): what it leaves running
%% breaks later modules that expect no actors (the actor lists, the tracing scans), and
%% those would be named instead.
leaks_fail(Dir, Rs) ->
    {Checked, _} = lists:mapfoldl(
        fun(R = #{module := Mod}, Prev) ->
            Live =
                case file:consult(filename:join(Dir, Mod ++ ".leaks")) of
                    {ok, [L]} when is_list(L) -> L;
                    _ -> Prev
                end,
            {leak_fails(Mod, Live -- Prev, R), Live}
        end,
        [],
        Rs
    ),
    name_module_leavers(Dir, Rs),
    Checked.

%% Names each module after which more class modules without a class are loaded than before it. No
%% test fails for them, but the more a node has, the slower its later suites (BT-7498).
name_module_leavers(Dir, Rs) ->
    _ = lists:foldl(
        fun(#{module := Mod}, Prev) ->
            case file:consult(filename:join(Dir, Mod ++ ".modules")) of
                {ok, [Now]} when is_list(Now) ->
                    case Now -- Prev of
                        [] -> ok;
                        New -> io:format("  CLASS MODULES left by ~s: ~b, e.g. ~tw~n", [Mod, length(New), hd(New)])
                    end,
                    Now;
                _ ->
                    Prev
            end
        end,
        [],
        Rs
    ),
    ok.

leak_fails(_Mod, [], R) ->
    R;
leak_fails(Mod, New, R = #{failures := F, detail := Detail}) ->
    Counts = [{C, length([X || X <- New, X =:= C])} || C <- lists:usort(New)],
    io:format("  LEAK after ~s: ~w~n", [Mod, Counts]),
    R#{
        failures := F + 1,
        detail := iolist_to_binary([
            Detail,
            io_lib:format(
                "\n--- leak report ---\n~s left actors running, by class: ~w~n"
                "Seen in one module as well: just test-isolation forward --only ~s~n",
                [Mod, Counts, Mod]
            )
        ])
    }.

%% Runs Mods in order inside a single fresh node. The node loops over the
%% modules and writes one surefire XML report per module, so the table has
%% per-module counts in every mode. A node that dies part-way (a suite that
%% halts the VM, an OOM, the timeout) marks every module that never reported as
%% crashed.
run_node(Mods, Paths, Tag) ->
    run_node(Mods, Paths, Tag, #{}).

%% Opts: `cover` (`{File, Beams}`: instrument Beams before the first suite, export to File
%% after the last), `cwd` (a per-node working directory, created under the report
%% directory; default the runtime root, as in a rebar3 run), and either `timeout_ms`
%% for the whole node or `module_limit` for each module. With `module_limit` EUnit also
%% prints every test as it starts, so the report can name the one that did not end.
run_node(Mods, Paths, Tag, Opts) ->
    Dir = report_dir(Tag),
    %% Start from an empty report directory: a `.status` or XML file left by an
    %% earlier run would make a node that died before reporting look green.
    _ = file:del_dir_r(Dir),
    ok = filelib:ensure_dir(filename:join(Dir, "x")),
    Cwd =
        case maps:get(cwd, Opts, false) of
            false ->
                ".";
            true ->
                C = filename:join(Dir, "cwd"),
                ok = filelib:ensure_dir(filename:join(C, "x")),
                C
        end,
    PROBE = "Probe = fun() -> Bare = [N || N <- registered(), lists:prefix(\"beamtalk\", atom_to_list(N)), P <- [whereis(N)], is_pid(P), (case process_info(P, dictionary) of {dictionary, D} -> (case proplists:get_value('$ancestors', D) of [A | _] when is_pid(A) -> not is_process_alive(A); _ -> false end); _ -> false end)], Heirless = lists:sort([T || T <- ets:all(), is_atom(T), lists:prefix(\"beamtalk\", atom_to_list(T)), ets:info(T, heir) =:= none]), {lists:sort(Bare), Heirless} end",
    ModuleLimit = maps:get(module_limit, Opts, none),
    Verbose =
        case ModuleLimit of
            none -> "";
            _ -> "verbose, "
        end,
    {CoverStart, CoverEnd} =
        case maps:get(cover, Opts, none) of
            none ->
                {"", ""};
            {File, Beams} ->
                %% In a file: Linux limits one argument, as `-eval` is, to 128 KiB.
                List = filename:join(Dir, "cover-beams.term"),
                ok = file:write_file(List, unicode:characters_to_binary(io_lib:format("~0tp.~n", [Beams]))),
                {
                    io_lib:format(
                        "{ok, [Beams]} = file:consult(~p), {ok, _} = cover:start(), "
                        "[] = [E || E <- cover:compile_beam(Beams), element(1, E) =/= ok], ",
                        [List]
                    ),
                    io_lib:format("ok = cover:export(~p), ", [File])
                }
        end,
    Eval = lists:flatten(
        io_lib:format(
            "Dir = ~p, Mods = ~p, ~s, "
            "Scan = fun() -> lists:sort([C || {P, C, _} <- beamtalk_actor_scan:scan_actors_by_pid(), "
            "                                 (catch beamtalk_workspace_actors:is_system(P)) =/= true]) end, "
            %% An actor that is stopping as the module ends gets a second for it.
            "put(live, []), "
            "Settled = fun Again(Now, N) -> "
            "  case Now -- get(live) of "
            "    [_ | _] when N > 0 -> timer:sleep(50), Again(Scan(), N - 1); "
            "    _ -> Now "
            "  end end, ~s"
            "lists:foreach(fun(M) -> "
            "  io:format(user, \"~~n===== ~~s =====~~n\", [M]), "
            "  T0 = erlang:monotonic_time(millisecond), "
            "  R = (catch eunit:test(M, [~s{report, {eunit_surefire, [{dir, Dir}]}}])), "
            "  T1 = erlang:monotonic_time(millisecond), "
            "  ok = file:write_file(filename:join(Dir, atom_to_list(M) ++ \".dirty\"), "
            "         io_lib:format(\"~~p.~~n\", [(catch Probe())])), "
            "  Live = (catch Settled(Scan(), 20)), "
            "  is_list(Live) andalso put(live, Live), "
            "  ok = file:write_file(filename:join(Dir, atom_to_list(M) ++ \".leaks\"), "
            "         io_lib:format(\"~~p.~~n\", [Live])), "
            "  ok = file:write_file(filename:join(Dir, atom_to_list(M) ++ \".modules\"), "
            "         io_lib:format(\"~~0p.~~n\", [(catch beamtalk_test_class:classless_modules())])), "
            %% Last: with it the module has finished, scans included.
            "  ok = file:write_file(filename:join(Dir, atom_to_list(M) ++ \".status\"), "
            "         io_lib:format(\"~~p.~~n~~p.~~n\", [R, T1 - T0])) "
            "end, Mods), ~shalt(0).",
            [Dir, [list_to_atom(M) || M <- Mods], PROBE, CoverStart, Verbose, CoverEnd]
        )
    ),
    %% In a file: Windows would have to quote it, and limits a whole command line to 32 KiB.
    %% The path is an atom below, so that the argument has no double quote in it.
    Script = filename:join(Dir, "node.eval"),
    ok = file:write_file(Script, unicode:characters_to_binary(Eval)),
    Args = lists:append([["-pa", P] || P <- Paths]) ++
        [
            "-noshell",
            "-noinput",
            "-config",
            %% Absolute: a node group's working directory is not the runtime root.
            filename:absname("apps/beamtalk_runtime/test/sys.config"),
            "-eval",
            lists:flatten(io_lib:format("ok = file:eval(~tp).", [list_to_atom(Script)]))
        ],
    T0 = erlang:monotonic_time(millisecond),
    %% Written as it arrives: a job cut off at its own limit still has every node's log.
    {ok, Log} = file:open(filename:join(Dir, "node.log"), [write, raw]),
    Deadline =
        case ModuleLimit of
            none ->
                End = T0 + maps:get(timeout_ms, Opts, ?NODE_TIMEOUT_MS),
                fun() -> End end;
            _ ->
                fun() -> last_finished(Dir, T0) + ModuleLimit end
        end,
    {Status, Out} = cmd("erl", Args, node_env(), Cwd, Deadline, fun(D) -> ok = file:write(Log, D) end),
    ok = file:close(Log),
    Wall = erlang:monotonic_time(millisecond) - T0,
    Rs0 = [collect(M, Dir, Out, Wall, length(Mods)) || M <- Mods],
    Rs =
        case {Status, ModuleLimit} of
            {timed_out, L} when is_integer(L) -> name_the_stuck(Rs0, Out, L);
            _ -> Rs0
        end,
    case Mods of
        [Only] -> [leak_verdict(Dir, Only, R) || R <- Rs];
        _ -> Rs
    end.

%% When the node last finished a module (it writes `M.status` then), as a monotonic
%% time in ms; `Start` before the first.
last_finished(Dir, Start) ->
    Offset = erlang:time_offset(millisecond),
    lists:max([
        Start
        | [
            mtime(F) * 1000 - Offset
         || F <- filelib:wildcard(filename:join(Dir, "*.status"))
        ]
    ]).

mtime(File) ->
    {ok, Info} = file:read_file_info(File, [{time, posix}]),
    element(6, Info).

%% The node was stopped because nothing finished. The first module without a result is the
%% one it was at, the others were not reached. If all have one, the node did not halt.
name_the_stuck(Rs, Out, Limit) ->
    case lists:splitwith(fun(#{crashed := C}) -> not C end, Rs) of
        {Finished, [Stuck = #{module := M} | Rest]} ->
            Section = section_of(M, Out),
            Why = io_lib:format("~s did not finish within ~b s", [M, Limit div 1000]),
            Test = last_test(Section),
            io:format("  STOPPED: ~s; last test started: ~ts~n", [Why, Test]),
            Detail = [
                Why, ", so the node was stopped.\nLast test started: ", Test,
                "\n--- node output ---\n", tail(without_passed(Section), 8000)
            ],
            Finished ++ [Stuck#{time_ms := Limit, detail := iolist_to_binary(Detail)}] ++
                [R#{time_ms := 0, not_reached => true, detail := ""} || R <- Rest];
        {Finished, []} ->
            #{module := M, failures := F, detail := Detail} = Last = lists:last(Finished),
            Why = io_lib:format("the node did not halt within ~b s after its last module, ~s", [Limit div 1000, M]),
            io:format("  STOPPED: ~s~n", [Why]),
            lists:droplast(Finished) ++
                [Last#{failures := F + 1, detail := iolist_to_binary([Detail, "\n", Why, "\n"])}]
    end.

%% The last test that EUnit's `verbose` output names, `module:line: name...`. If its
%% result follows, the module hangs after it: in a set-up, a clean-up or a generator.
last_test(Section) ->
    case re:run(Section, ?TEST_LINE, [global, multiline, {capture, [1, 2], binary}]) of
        {match, Ms} ->
            case lists:last(Ms) of
                [Test, <<>>] -> Test;
                [Test, _Result] -> [Test, " (it ended: a set-up or clean-up after it did not)"]
            end;
        nomatch ->
            "none"
    end.

%% A module run alone that leaves a bare-started server behind fails: the next
%% module's `ensure_all_started(beamtalk_runtime)` would fail with
%% `already_started`.
leak_verdict(Dir, Mod, R = #{failures := F, detail := Detail}) ->
    case dirty_issues(Dir, Mod) of
        [] ->
            R;
        Servers ->
            io:format("  LEAKED SERVERS after ~s: ~w~n", [Mod, Servers]),
            R#{
                failures := F + 1,
                detail := iolist_to_binary([
                    Detail,
                    io_lib:format(
                        "\n--- leak report ---\n~s left bare-started servers running: ~w~n",
                        [Mod, Servers]
                    )
                ])
            }
    end.

%% Single-module (alone) runs only: what the module left behind in a fresh node,
%% registered `beamtalk_*` servers whose starter (the first `$ancestors`
%% entry, a pid) is dead, i.e. started with a bare `start_link` by a test process
%% that has since exited. They survive that exit (a normal exit signal does not
%% kill a process that is not trapping exits) and make the next module's
%% `ensure_all_started(beamtalk_runtime)` fail with `already_started`.
dirty_issues(Dir, Mod) ->
    case file:consult(filename:join(Dir, Mod ++ ".dirty")) of
        {ok, [{Bare, _Heirless}]} ->
            Bare;
        _ ->
            []
    end.

report_dir(Tag) ->
    filename:absname(filename:join(["_build", "isolation", Tag])).

collect(Mod, Dir, Out, Wall, NMods) ->
    StatusFile = filename:join(Dir, Mod ++ ".status"),
    Section = tail(without_passed(section_of(Mod, Out)), 8000),
    case file:consult(StatusFile) of
        {ok, [R, Ms]} ->
            {Tests, Fails, Detail} = read_surefire(Dir, Mod),
            Ok = R =:= ok,
            %% eunit reports `error` for cancelled (setup/teardown timeout) as well as
            %% failed tests; surefire may count neither, so never show "0 failures"
            %% for a module whose eunit run did not return ok.
            #{
                module => Mod,
                tests => Tests,
                failures =>
                    case Ok of
                        true -> Fails;
                        false -> max(Fails, 1)
                    end,
                time_ms => Ms,
                crashed => false,
                detail =>
                    case Ok of
                        true when Fails =:= 0 -> "";
                        _ -> iolist_to_binary([Detail, "\n--- node output ---\n", Section])
                    end
            };
        _ ->
            #{
                module => Mod,
                tests => 0,
                failures => 1,
                time_ms => Wall div max(1, NMods),
                crashed => true,
                detail => iolist_to_binary([
                    "the node exited before this module reported (VM halt, crash or timeout)\n",
                    "--- node output (tail) ---\n",
                    tail(Out, 6000)
                ])
            }
    end.

%% Without the lines of the passed tests that `verbose` names.
without_passed(Section) ->
    re:replace(Section, "^ +\\w+:.*\\.\\.\\.(\\[[\\d.]+ s\\] )?ok\\n", "", [global, multiline, {return, binary}]).

%% Output between this module's "===== M =====" marker and the next one.
section_of(Mod, Out) ->
    Marker = iolist_to_binary(["===== ", Mod, " ====="]),
    case binary:split(Out, Marker) of
        [_, After] ->
            case binary:split(After, <<"\n===== ">>) of
                [Mine | _] -> Mine;
                _ -> After
            end;
        _ ->
            tail(Out, 4000)
    end.

tail(Bin, N) when byte_size(Bin) > N -> binary:part(Bin, byte_size(Bin) - N, N);
tail(Bin, _) -> Bin.

%% Counts from the surefire XML eunit wrote for the module (and its `_tests`
%% companion, which eunit:test/2 on a module atom also runs).
read_surefire(Dir, Mod) ->
    Files = [
        F
     || F <- [
            filename:join(Dir, "TEST-" ++ Mod ++ ".xml"),
            filename:join(Dir, "TEST-" ++ Mod ++ "_tests.xml")
        ],
        filelib:is_regular(F)
    ],
    Xmls = [X || F <- lists:usort(Files), {ok, X} <- [file:read_file(F)]],
    Tests = lists:sum([attr(X, "tests") || X <- Xmls]),
    Fails = lists:sum([attr(X, "failures") + attr(X, "errors") || X <- Xmls]),
    Detail = [failure_text(X) || X <- Xmls],
    {Tests, Fails, Detail}.

attr(Xml, Name) ->
    case re:run(Xml, "<testsuite[^>]*\\s" ++ Name ++ "=\"(\\d+)\"", [{capture, [1], list}]) of
        {match, [V]} -> list_to_integer(V);
        nomatch -> 0
    end.

failure_text(Xml) ->
    case
        re:run(
            Xml,
            "<testcase[^>]*name=\"([^\"]*)\"[^>]*>\\s*<(failure|error)[^>]*>(.*?)</(failure|error)>",
            [global, dotall, {capture, [1, 3], binary}]
        )
    of
        {match, Ms} ->
            [["FAILED ", N, ":\n", unescape(Body), "\n"] || [N, Body] <- Ms];
        nomatch ->
            []
    end.

unescape(B) ->
    lists:foldl(
        fun({From, To}, Acc) -> binary:replace(Acc, From, To, [global]) end,
        B,
        [{<<"&lt;">>, <<"<">>}, {<<"&gt;">>, <<">">>}, {<<"&quot;">>, <<"\"">>}, {<<"&amp;">>, <<"&">>}]
    ).

%%% ── report ───────────────────────────────────────────────────────────────

report(Mode, Seed, Results, ElapsedMs) ->
    report(Mode, Seed, Results, ElapsedMs, not_requested).

report(Mode, Seed, Results, ElapsedMs, Check) ->
    Sorted = lists:sort(fun(#{module := A}, #{module := B}) -> A =< B end, Results),
    io:format("~n~-60s ~8s ~9s ~9s~n", ["module", "tests", "failures", "time"]),
    io:format("~s~n", [lists:duplicate(89, $-)]),
    lists:foreach(
        fun(R = #{module := M, tests := T, failures := F, time_ms := Ms, crashed := C}) ->
            Mark =
                case {F, C} of
                    {0, false} -> "";
                    {_, true} when is_map_key(not_reached, R) -> "  NOT REACHED";
                    {_, true} -> "  CRASHED";
                    _ -> "  FAILED"
                end,
            io:format("~-60s ~8b ~9b ~8.1fs~s~n", [M, T, F, Ms / 1000, Mark])
        end,
        Sorted
    ),
    Failed = [R || R = #{failures := F} <- Sorted, F > 0],
    TotalTests = lists:sum([T || #{tests := T} <- Sorted]),
    io:format("~s~n", [lists:duplicate(89, $-)]),
    io:format(
        "~b modules, ~b tests, ~b modules failed, wall time ~.1fs~n",
        [length(Sorted), TotalTests, length(Failed), ElapsedMs / 1000]
    ),
    Mode =:= groups andalso io:format("~s~n", [check_lines(Check)]),
    CheckFailed =
        case Check of
            {mismatch, _, _, _, _} -> true;
            _ -> false
        end,
    case {Failed, CheckFailed} of
        {[], false} ->
            io:format("OK: every module passes (~s)~n", [Mode]),
            halt(0);
        {[], true} ->
            io:format("FAILED (~s): every module passes but the case check does not~n", [Mode]),
            halt(1);
        _ ->
            io:format("~n===== failure detail =====~n"),
            {NotReached, Ran} = lists:partition(fun(R) -> is_map_key(not_reached, R) end, Failed),
            [io:format("~n--- ~s ---~n~s~n", [M, D]) || #{module := M, detail := D} <- Ran],
            Mode =:= groups andalso
                io:format(
                    "~n===== where the failures ran =====~n~s"
                    "  the suite in one node: just test-runtime-one-node~n~s",
                    [[repro_lines(R) || R <- Failed], annotations(Failed)]
                ),
            Mode =/= groups andalso Mode =/= culprit andalso
                io:format("~n===== reproduce locally (from runtime/) =====~n~s", [order_repro(Mode, Seed, Ran)]),
            io:format(
                "~nFAILED (~s~s): ~s~s~n",
                [
                    Mode,
                    case Seed of
                        undefined -> "";
                        S -> io_lib:format(", seed ~b", [S])
                    end,
                    string:join([M || #{module := M} <- Ran], " "),
                    case NotReached of
                        [] -> "";
                        _ -> io_lib:format(" (~b modules after it not reached)", [length(NotReached)])
                    end
                ]
            ),
            halt(1)
    end.

%% Under GitHub Actions, one `::error::` annotation per failed module, as
%% eunit-failure-summary.sh writes one per failed test of a `rebar3 eunit` run.
annotations(Failed) ->
    case os:getenv("GITHUB_ACTIONS") of
        Off when Off =:= false; Off =:= "" ->
            [];
        _ ->
            [
                io_lib:format("::error title=EUnit failed::~s (group ~b of ~b)~n", [M, I, N])
             || #{module := M, group := I, groups := N} <- Failed
            ]
    end.

%%% ── helpers ──────────────────────────────────────────────────────────────

%% Runs an executable with env, returns {ExitStatus, Output} (stderr merged),
%% killing it after ?NODE_TIMEOUT_MS; the status is then `timed_out`.
cmd(Exe, Args, Env) ->
    End = erlang:monotonic_time(millisecond) + ?NODE_TIMEOUT_MS,
    cmd(Exe, Args, Env, ".", fun() -> End end, fun(_) -> ok end).

%% `Deadline` answers the monotonic time in ms at which to kill it, and is asked again
%% when that has come. `Sink` gets each piece of the output as it arrives.
cmd(Exe, Args, Env, Cwd, Deadline, Sink) ->
    {Path, PathArgs} = executable(Exe),
    %% `hide`: without it OTP starts the program on Windows with no console, where `chcp` in a
    %% test's `cmd.exe` changes nothing. With it the node shares this one's, as under rebar3.
    Port = open_port(
        {spawn_executable, Path},
        [exit_status, stderr_to_stdout, hide, binary, {args, PathArgs ++ Args}, {env, Env}, {cd, Cwd}]
    ),
    collect_port(Port, [], Deadline(), Deadline, Sink).

%% The program to start for Exe, and the arguments before its own. On Windows rebar3 is a
%% `.cmd` file, which only cmd.exe can run.
executable(Exe) ->
    Path = os:find_executable(Exe),
    Path =/= false orelse fail("executable not found: " ++ Exe),
    case string:lowercase(filename:extension(Path)) of
        Ext when Ext =:= ".cmd"; Ext =:= ".bat" ->
            {os:find_executable("cmd"), ["/c", filename:nativename(Path)]};
        _ ->
            {Path, []}
    end.

kill(OsPid) ->
    Command =
        case os:type() of
            {win32, _} -> "taskkill /F /T /PID ";
            _ -> "kill -9 "
        end,
    os:cmd(Command ++ integer_to_list(OsPid)).

collect_port(Port, Acc, End, Deadline, Sink) ->
    Left = max(0, End - erlang:monotonic_time(millisecond)),
    receive
        {Port, {data, D}} ->
            Sink(D),
            collect_port(Port, [D | Acc], End, Deadline, Sink);
        {Port, {exit_status, S}} ->
            {S, iolist_to_binary(lists:reverse(Acc))}
    after Left ->
        case Deadline() of
            Later when Later > End ->
                collect_port(Port, Acc, Later, Deadline, Sink);
            _ ->
                {os_pid, Pid} = erlang:port_info(Port, os_pid),
                kill(Pid),
                catch port_close(Port),
                Sink(<<"\n(timed out)\n">>),
                {timed_out, iolist_to_binary(lists:reverse([<<"\n(timed out)\n">> | Acc]))}
        end
    end.

fail(Msg) ->
    io:format(standard_error, "eunit-isolation: ~s~n", [Msg]),
    halt(2).
