%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_sync_file_operations_tests).

-moduledoc """
How often a sync asks the file system (BT-7291). On a busy machine one question can take
100 ms, so a few too many for each file make a sync of a large project wait for minutes.

Each case syncs a project of `?FEW` classes and the same project with `?MORE` more, and
compares: what a sync costs for each file, and what it costs whatever the number of files.
A bound that fails is a question that is asked again: hand on what `scan/2` found.
""".

-include_lib("eunit/include/eunit.hrl").

-define(FEW, 4).
-define(MORE, 6).
%% 31 below `/tmp`. More where the temporary directory is deeper: each one above it is looked at.
-define(PER_SYNC, 70).

file_operations_test_() ->
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun case_setup/0, fun case_teardown/1, [
            with(fun nothing_changed/1),
            with(fun one_file_changed/1),
            with(fun everything_changed/1),
            with(fun a_file_that_was_just_written/1)
        ]}}.

with(Case) ->
    {name, Name} = erlang:fun_info(Case, name),
    fun(Ctx) -> {atom_to_list(Name), fun() -> Case(Ctx) end} end.

suite_setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Value'),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl).

suite_teardown(_) ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear().

case_setup() ->
    Test = self(),
    %% The table lives as long as its owner, as in a workspace.
    Owner = spawn(fun() ->
        ok = beamtalk_workspace_native_build:ensure_table(),
        Test ! {table_ready, self()},
        receive
            stop -> ok
        end
    end),
    receive
        {table_ready, Owner} -> ok
    end,
    #{project := Project} =
        Workspace = beamtalk_test_fs:start_project_workspace("sync_operations", "bt7291"),
    Id = beamtalk_test_unique:id(),
    Native = list_to_atom("bt7291_native_" ++ Id),
    Ctx = Workspace#{id => Id, owner => Owner, native => Native},
    %% The classes' names are only looked for in a project with a native module.
    NativeFile = ["native/", atom_to_list(Native), ".erl"],
    write(Project, NativeFile, ["-module(", atom_to_list(Native), ").\n"]),
    %% As old as the classes: each sync of its first two seconds would read it once more.
    ok = file:change_time(
        filename:join(Project, lists:flatten(NativeFile)), {{2020, 1, 1}, {0, 0, 0}}
    ),
    [write_class(Ctx, N, 1) || N <- lists:seq(1, ?FEW)],
    ?assertEqual({?FEW + 1, 0}, sync(Ctx)),
    Ctx.

case_teardown(#{owner := Owner, native := Native} = Workspace) ->
    beamtalk_test_module:unload(Native),
    beamtalk_test_fs:stop_project_workspace(Workspace),
    ok = beamtalk_test_proc:kill_and_wait(Owner).

%%% Cases

%% One look at each file: whether it is there, is a link, and has the same time.
nothing_changed(Ctx) ->
    {Few, More} = few_and_more(Ctx, fun() -> ok end, 0),
    assert_bound(1, Few, More),
    ?assertEqual([], [Op || {read_file, Path, _} = Op <- More, is_source(Path)]),
    %% Not one of them waits for the file server.
    ?assertEqual([], [Op || {_, Path, server} = Op <- More, is_source(Path)]).

%% The files that didn't change cost no more for it.
one_file_changed(Ctx) ->
    Version = counters:new(1, []),
    Change = fun() ->
        ok = counters:add(Version, 1, 1),
        write_class(Ctx, 1, 1 + counters:get(Version, 1))
    end,
    {Few, More} = few_and_more(Ctx, Change, 1),
    Changed = class_file(1),
    Others = fun(Ops) -> [Op || {_, Path, _} = Op <- Ops, not is_named(Changed, Path)] end,
    ?assertEqual(?MORE, length(Others(More)) - length(Others(Few))),
    ?assertEqual([], [Op || {read_file, Path, _} = Op <- Others(More), is_source(Path)]).

%% Loading a file asks more: it is read, its package is looked up, and its folder is listed for
%% the name that the disk has for it. That was 22 operations when this was written.
everything_changed(Ctx) ->
    Version = counters:new(1, []),
    Change = fun() ->
        ok = counters:add(Version, 1, 1),
        [
            write_class(Ctx, N, 1 + counters:get(Version, 1))
         || N <- lists:seq(1, ?FEW + ?MORE), is_written(Ctx, N)
        ]
    end,
    {Few, More} = few_and_more(Ctx, Change, all),
    assert_bound(28, Few, More).

%% A file can change again without another time in its first two seconds, so until then its
%% content is compared too: once, and once more for the class names.
a_file_that_was_just_written(#{project := Project} = Ctx) ->
    Path = filename:join([Project, "src", class_file(1)]),
    write_class(Ctx, 1, 2),
    ok = file:change_time(Path, calendar:local_time()),
    ?assertEqual({1, ?FEW}, sync(Ctx)),
    {{0, _}, Ops} = counted_sync(Ctx),
    ?assert(length([read || {read_file, P, _} <- Ops, is_named(class_file(1), P)]) =< 2).

%%% Helpers

%% The operations of a sync after `Change` with `?FEW` classes, and with `?MORE` more.
%% `Reloaded` is how many files the sync is to load: `all` or a number.
few_and_more(Ctx, Change, Reloaded) ->
    Ops = fun(Files) ->
        _ = Change(),
        {{Loaded, _}, Operations} = counted_sync(Ctx),
        ?assertEqual(
            case Reloaded of
                all -> Files;
                _ -> Reloaded
            end,
            Loaded
        ),
        Operations
    end,
    Few = Ops(?FEW),
    [write_class(Ctx, N, 1) || N <- lists:seq(?FEW + 1, ?FEW + ?MORE)],
    ?assertEqual({?MORE, ?FEW + 1}, sync(Ctx)),
    {Few, Ops(?FEW + ?MORE)}.

assert_bound(PerFile, Few, More) ->
    Each = (length(More) - length(Few)) / ?MORE,
    ?assert(Each =< PerFile, {Each, operations_for_each_file, count(More)}),
    PerSync = length(Few) - Each * ?FEW,
    ?assert(PerSync =< ?PER_SYNC, {PerSync, operations_for_each_sync, count(Few)}).

count(Ops) ->
    maps:to_list(maps:groups_from_list(fun(Op) -> Op end, Ops)).

%% The file operations on the project and on the directories above it. The file server
%% serves others too.
counted_sync(#{project := Project} = Ctx) ->
    {Result, Ops} = beamtalk_test_trace:file_operations(fun() -> sync(Ctx) end),
    {Result, [
        {Name, unicode:characters_to_list(Shown), Way}
     || {Name, Path, Way} <- Ops,
        Shown <- [
            case Path of
                undefined -> "";
                _ -> Path
            end
        ],
        is_named(filename:basename(Project), Shown) orelse
            lists:prefix(unicode:characters_to_list(Shown), Project)
    ]}.

is_named(Name, Path) ->
    string:find(Path, Name) =/= nomatch.

is_source(Path) ->
    filename:extension(Path) =:= ".bt".

%% How many files the sync loaded, and how many it left alone.
sync(#{project := Project}) ->
    {ok, #{errors := [], changed_count := Changed, unchanged_count := Unchanged}} =
        beamtalk_workspace_project_sync:sync_project(Project, #{}),
    {Changed, Unchanged}.

class_file(N) ->
    "ops_" ++ integer_to_list(N) ++ "_class.bt".

is_written(#{project := Project}, N) ->
    filelib:is_regular(filename:join([Project, "src", class_file(N)])).

write_class(#{project := Project, id := Id}, N, Version) ->
    write(Project, ["src/", class_file(N)], [
        "Object subclass: Bt7291X",
        Id,
        "X",
        integer_to_list(N),
        "\n",
        "  class version => ",
        integer_to_list(Version),
        "\n"
    ]),
    %% Old enough that its time tells the version.
    ok = file:change_time(
        filename:join([Project, "src", class_file(N)]), {{2020, 1, 1}, {0, 0, Version}}
    ).

write(Project, Name, Text) ->
    Path = filename:join(Project, lists:flatten(Name)),
    ok = filelib:ensure_dir(Path),
    ok = file:write_file(Path, Text).
