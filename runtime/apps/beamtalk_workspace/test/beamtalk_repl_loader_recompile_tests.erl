%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_repl_loader_recompile_tests).

-moduledoc """
Subclasses are compiled again when a load changes what their code fixes about the classes above
them, and only then (BT-7127, BT-7128). `superclass_changes_kind.btscript` has the same for
definitions at the prompt.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

recompile_test_() ->
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun case_setup/0, fun beamtalk_test_fs:stop_project_workspace/1, [
            fun chain_is_compiled_once/1,
            fun sync_compiles_once_at_its_end/1,
            fun sync_loads_a_class_after_all_above_it/1,
            fun sync_reports_and_tries_again/1,
            fun ordinary_change_compiles_nothing/1,
            fun live_instance_of_a_value/1,
            fun subclass_without_a_source/1,
            fun stopped_sync_is_made_up_for/1,
            fun load_leaves_what_takes_too_long/1,
            fun failed_subclass_is_tried_by_a_sync/1,
            fun other_load_only_logs/1,
            fun release_activation_leaves_gone_classes/1,
            fun unknown_superclass_arrives/1,
            fun superclass_of_a_class_builder_is_loaded/1,
            fun subclass_that_is_new_between_two_changes/1,
            fun class_moves_away_from_a_changed_superclass/1,
            fun change_at_the_end_of_a_sync_is_kept/1,
            fun change_between_two_files_of_a_sync/1,
            fun change_during_the_compile_of_a_subclass/1,
            fun change_during_the_compile_of_another_class/1,
            fun renamed_class_is_still_to_be_compiled/1,
            fun class_that_was_given_up_fits_again/1,
            fun change_that_stops_at_a_class_between/1
        ]}}.

suite_setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Value'),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl).

suite_teardown(_) ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear().

%% Names for the classes `A` above `B` above `C`.
case_setup() ->
    Workspace = beamtalk_test_fs:start_project_workspace("recompile", "bt7128"),
    ok = beamtalk_test_fs:stop_edits(),
    Id = beamtalk_test_unique:id(),
    Workspace#{a => "Ra" ++ Id, b => "Rb" ++ Id, c => "Rc" ++ Id}.

%% Both classes above `C` change with `A`: `C` is compiled once, after `B`.
chain_is_compiled_once(Ctx = #{a := A, b := B, c := C}) ->
    {"a chain, one file loaded", fun() ->
        [write(Ctx, Name, Text) || {Name, Text} <- chain(Ctx, "Actor")],
        sync(Ctx),
        Path = write(Ctx, A, ["Value subclass: ", A, "\n  one => 1\n"]),
        Loads = loads_during([A, B, C], fun() -> {ok, _} = load_file(Path) end),
        ?assertEqual([A, B, C], Loads),
        ?assertEqual(1, answer(C)),
        %% Nobody edited them: there is nothing to undo or to save.
        ?assertEqual([], beamtalk_workspace_changelog:entries())
    end}.

%% Two superclasses in one load, of which one is below the other; the lowest class is not in it.
sync_compiles_once_at_its_end(Ctx = #{a := A, b := B, c := C}) ->
    {"several superclasses, a sync", fun() ->
        [write(Ctx, Name, Text) || {Name, Text} <- chain(Ctx, "Actor")],
        sync(Ctx),
        write(Ctx, A, ["Value subclass: ", A, "\n  one => 1\n"]),
        write(Ctx, B, [A, " subclass: ", B, "\n  two => 22\n"]),
        Loads = loads_during([A, B, C], fun() -> ?assertEqual([], sync(Ctx)) end),
        ?assertEqual([A, B, C], Loads),
        ?assertEqual(1, answer(C)),
        ?assertEqual([], loads_during([A, B, C], fun() -> sync(Ctx) end))
    end}.

%% The file of the class between has not changed, so the sync does not read it. The order of the
%% names must not matter, so the ends of the chain change places.
sync_loads_a_class_after_all_above_it(Ctx = #{a := First, b := B, c := Last}) ->
    {"a class and one two levels below it, a sync", [
        fun() ->
            Chain = Ctx#{a := Top, c := Low},
            [write(Ctx, Name, Text) || {Name, Text} <- chain(Chain, "Actor")],
            ?assertEqual([], sync(Ctx)),
            write(Ctx, Top, ["Value subclass: ", Top, "\n  one => 1\n"]),
            write(Ctx, Low, [B, " subclass: ", Low, "\n  field: n = 3\n  three => self.n\n"]),
            Loads = loads_during([Top, B, Low], fun() -> ?assertEqual([], sync(Ctx)) end),
            ?assertEqual([Top, Low, B], Loads),
            ?assertEqual(1, answer(Low)),
            [ok = file:delete(source(Ctx, Name)) || Name <- [Top, B, Low]],
            ?assertEqual([], sync(Ctx))
        end
     || {Top, Low} <- [{First, Last}, {Last, First}]
    ]}.

sync_reports_and_tries_again(Ctx = #{a := A, b := B}) ->
    {"a subclass that does not compile, a sync", fun() ->
        write(Ctx, A, ["Actor subclass: ", A, "\n  one => 1\n"]),
        Kid = write(Ctx, B, [A, " subclass: ", B, "\n  state: n = 0\n"]),
        sync(Ctx),
        write(Ctx, A, ["Value subclass: ", A, "\n  one => 1\n"]),
        [#{<<"message">> := Message, <<"path">> := Path} | _] = sync(Ctx),
        ?assertEqual(Kid, binary_to_list(iolist_to_binary(Path))),
        ?assertMatch({_, _}, binary:match(Message, <<"keeps the code compiled for its old">>)),
        ?assertMatch({_, _}, binary:match(Message, <<"sync again">>)),
        %% The file has not changed, and is tried again, until it compiles.
        ?assertMatch([_ | _], sync(Ctx)),
        write(Ctx, B, [A, " subclass: ", B, "\n  field: n = 0\n"]),
        ?assertEqual([], sync(Ctx)),
        ?assertEqual(1, answer(B))
    end}.

ordinary_change_compiles_nothing(Ctx = #{a := A, b := B, c := C}) ->
    {"a change that subclasses follow by themselves", fun() ->
        [write(Ctx, Name, Text) || {Name, Text} <- chain(Ctx, "Value")],
        sync(Ctx),
        Path = write(Ctx, A, ["Value subclass: ", A, "\n  field: f = 7\n  one => self.f\n"]),
        ?assertEqual([A], loads_during([A, B, C], fun() -> {ok, _} = load_file(Path) end)),
        ?assertEqual(7, answer(C))
    end}.

%% As the instances of the redefined class itself, it is left suspended with its state
%% (ADR 0123), and goes on when the class is an actor again.
live_instance_of_a_value(Ctx = #{a := A, c := C}) ->
    {"a live instance of a class that is a value now", fun() ->
        [write(Ctx, Name, Text) || {Name, Text} <- chain(Ctx, "Actor")],
        sync(Ctx),
        #beamtalk_object{pid = Pid} =
            Live = beamtalk_message_dispatch:send(class_object(C), spawn, []),
        ?assertEqual(1, beamtalk_message_dispatch:send(Live, one, [])),
        #beamtalk_object{pid = Top} = beamtalk_message_dispatch:send(class_object(A), spawn, []),
        #beamtalk_object{pid = Top2} = beamtalk_message_dispatch:send(class_object(A), spawn, []),
        {{ok, _}, Warnings} = beamtalk_test_log:quietly(fun() ->
            beamtalk_refactor_support:collect_changelog_warnings(fun() ->
                load_file(write(Ctx, A, ["Value subclass: ", A, "\n  one => 1\n"]))
            end)
        end),
        ?assertMatch({status, Pid, _, [_, suspended | _]}, sys:get_status(Pid)),
        %% The reply says so, and a call that got no answer (BT-7179).
        [ABin, CBin] = [list_to_binary(Name) || Name <- [A, C]],
        Suspended = lists:sort([W || W <- Warnings, binary:match(W, <<"suspended">>) =/= nomatch]),
        ?assertEqual(
            [
                <<"1 live instance of ", CBin/binary, " is suspended, because ", CBin/binary,
                    " is no longer an actor class. It resumes once ", CBin/binary,
                    " is one again. To end it, use 'kill'">>,
                <<"2 live instances of ", ABin/binary, " are suspended, because ", ABin/binary,
                    " is no longer an actor class. They resume once ", ABin/binary,
                    " is one again. To end them, use 'kill'">>
            ],
            Suspended
        ),
        [
            ?assertBtErrorHintContains(
                timeout,
                ClassName,
                one,
                <<" is suspended because ", Name/binary, " is no longer an actor class">>,
                beamtalk_actor:sync_send(Actor, one, [], 20)
            )
         || {Actor, Name} <- [{Pid, CBin}, {Top, ABin}],
            ClassName <- [binary_to_atom(Name)]
        ],
        {ok, _} = load_file(write(Ctx, A, ["Actor subclass: ", A, "\n  one => 11\n"])),
        ?assertEqual(11, beamtalk_message_dispatch:send(Live, one, [])),
        ?assertEqual(2, beamtalk_message_dispatch:send(Live, two, [])),
        [ok = beamtalk_test_proc:stop(Actor) || Actor <- [Pid, Top, Top2]]
    end}.

subclass_without_a_source(Ctx = #{a := A, b := B, c := C}) ->
    {"a subclass whose source is not known", fun() ->
        [write(Ctx, Name, Text) || {Name, Text} <- chain(Ctx, "Actor")],
        sync(Ctx),
        ok = beamtalk_workspace_meta:remove_class_source(list_to_binary(C)),
        Path = write(Ctx, A, ["Value subclass: ", A, "\n  one => 1\n"]),
        {{_, Warnings}, Loads} = installs_during([A, B, C], fun() ->
            beamtalk_refactor_support:collect_changelog_warnings(fun() ->
                {ok, _} = load_file(Path)
            end)
        end),
        ?assertEqual([A, B], Loads),
        Names = list_to_binary(C),
        ?assertMatch([_], [W || W <- Warnings, binary:match(W, Names) =/= nomatch])
    end}.

%% The sync is stopped after it loaded the superclass.
stopped_sync_is_made_up_for(Ctx = #{a := A, b := B, c := C}) ->
    {"a sync that was stopped", fun() ->
        [write(Ctx, Name, Text) || {Name, Text} <- chain(Ctx, "Actor")],
        sync(Ctx),
        Path = write(Ctx, A, ["Value subclass: ", A, "\n  one => 1\n"]),
        Wait = beamtalk_repl_loader_support:new_load_wait(),
        {ok, _} = beamtalk_repl_loader_support:with_load_wait(Wait, fun() -> load_file(Path) end),
        beamtalk_repl_loader_support:end_load_wait(Wait),
        Loads = loads_during([A, B, C], fun() -> sync(Ctx) end),
        ?assertEqual([B, C], Loads -- [A]),
        ?assertEqual(1, answer(C)),
        ?assertEqual([], beamtalk_class_heritage:stale())
    end}.

%% An edit is ended after a time, so the load stops before that, names the rest, and the next
%% sync compiles them.
load_leaves_what_takes_too_long(Ctx = #{a := A, b := B, c := C}) ->
    {"more subclasses than there is time for", fun() ->
        [write(Ctx, Name, Text) || {Name, Text} <- chain(Ctx, "Actor")],
        sync(Ctx),
        Path = write(Ctx, A, ["Value subclass: ", A, "\n  one => 1\n"]),
        {{_, Warnings}, Loads} = beamtalk_test_boot:with_app_env(
            beamtalk_workspace, install_job_deadline_ms, 1, fun() ->
                installs_during([A, B, C], fun() ->
                    beamtalk_refactor_support:collect_changelog_warnings(fun() ->
                        {ok, _} = load_file(Path)
                    end)
                end)
            end
        ),
        ?assertEqual([A], Loads),
        Names = iolist_to_binary([": ", B, ", ", C, "."]),
        ?assertMatch([_], [W || W <- Warnings, binary:match(W, Names) =/= nomatch]),
        ?assertEqual([], sync(Ctx)),
        ?assertEqual(1, answer(C))
    end}.

failed_subclass_is_tried_by_a_sync(Ctx = #{a := A, b := B}) ->
    {"a subclass that did not compile, one file loaded", fun() ->
        write(Ctx, A, ["Actor subclass: ", A, "\n  one => 1\n"]),
        write(Ctx, B, [A, " subclass: ", B, "\n  state: n = 0\n"]),
        sync(Ctx),
        {ok, _} = load_file(write(Ctx, A, ["Value subclass: ", A, "\n  one => 1\n"])),
        ?assertMatch([_ | _], sync(Ctx))
    end}.

%% A release can load a new module without the workspace, and may have no compiler.
other_load_only_logs(Ctx = #{a := A, b := B, c := C}) ->
    {"a load that is not the workspace's", fun() ->
        [write(Ctx, Name, Text) || {Name, Text} <- chain(Ctx, "Actor")],
        sync(Ctx),
        Warned = fun(Name, Change) ->
            Events = beamtalk_test_log:with_capture(fun() ->
                {ok, _} = Change(),
                beamtalk_test_log:drain()
            end),
            [
                Subclasses
             || #{level := warning, meta := #{class := Class, subclasses := Subclasses}} <- Events,
                Class =:= list_to_atom(Name)
            ]
        end,
        Load = fun(Name, Super) ->
            {Module, Beam} = compile(Ctx, Name, [Super, " subclass: ", Name, "\n  one => 1\n"]),
            Warned(Name, fun() ->
                {module, Module} = code:load_binary(Module, "nofile", Beam),
                {ok, Module}
            end)
        end,
        Build = fun(Name) ->
            beamtalk_class_builder:register(#{
                className => list_to_atom(Name), superclassRef => 'Value'
            })
        end,
        ?assertEqual([], Load(A, "Actor")),
        %% Modules are loaded in any order.
        Late = A ++ "late",
        ?assertEqual([], Load(A ++ "kid", Late)),
        ?assertEqual([], Load(Late, "Actor")),
        %% No build knew a class that `ClassBuilder` makes.
        Built = A ++ "built",
        ?assertEqual([], Load(B ++ "kid", Built)),
        ?assertEqual([[list_to_atom(B ++ "kid")]], Warned(Built, fun() -> Build(Built) end)),
        %% Nor one that gets the name of a missing superclass. Its own subclass is not concerned.
        [Before, After] = [A ++ "before", A ++ "after"],
        {ok, _} = Build(Before),
        ?assertEqual([], Load(C ++ "own", Before)),
        ?assertEqual([], Load(C ++ "kid", After)),
        ?assertEqual(
            [[list_to_atom(C ++ "kid")]],
            Warned(After, fun() ->
                beamtalk_class_registrar:rename(list_to_atom(Before), list_to_atom(After))
            end)
        ),
        ?assertEqual([[list_to_atom(B), list_to_atom(C)]], Load(A, "Value")),
        %% Compiled code calls the module of a class directly.
        {ok, KidModule} = beamtalk_class_metadata:lookup_module(list_to_atom(C)),
        ?assertBtErrorHintContains(
            instantiation_error,
            _,
            _,
            iolist_to_binary([
                "its superclass ", A, " was an actor and is not one any more. Load the class again"
            ]),
            KidModule:spawn()
        )
    end}.

%% The application activates its modules at every start, a restart too (BT-7176).
release_activation_leaves_gone_classes(Ctx = #{a := A, b := B}) ->
    {"a restart of the application", fun() ->
        Ebin = filename:join(maps:get(project, Ctx), "ebin"),
        ok = filelib:ensure_path(Ebin),
        Modules = [
            begin
                {Module, Beam} = compile(Ctx, Name, ["Value subclass: ", Name, "\n  one => 1\n"]),
                ok = file:write_file(filename:join(Ebin, atom_to_list(Module) ++ ".beam"), Beam),
                Module
            end
         || Name <- [A, B]
        ],
        true = code:add_patha(Ebin),
        try
            Activate = fun() -> beamtalk_module_activation:activate_modules(Modules, #{}) end,
            ?assertEqual({ok, []}, Activate()),
            ?assertEqual([1, 1], [answer(Name) || Name <- [A, B]]),
            _ = beamtalk_message_dispatch:send(class_object(B), removeFromSystem, []),
            ?assertEqual({ok, []}, Activate()),
            ?assertEqual(1, answer(A)),
            ?assertNot(beamtalk_class_registry:class_exists(list_to_atom(B)))
        after
            code:del_path(Ebin)
        end
    end}.

unknown_superclass_arrives(Ctx = #{a := A, b := B, c := C}) ->
    {"a class loaded before its superclass", fun() ->
        [{_, _}, {_, TextB}, {_, TextC}] = chain(Ctx, "Value"),
        {ok, _} = load_file(write(Ctx, B, TextB)),
        {ok, _} = load_file(write(Ctx, C, TextC)),
        PathA = write(Ctx, A, ["Value subclass: ", A, "\n  one => 1\n"]),
        ?assertEqual([A, B, C], loads_during([A, B, C], fun() -> {ok, _} = load_file(PathA) end)),
        ?assertEqual(1, answer(C))
    end}.

%% `ClassBuilder` only logs that the subclasses were compiled for something else. The load of a
%% file that then changes nothing more compiles them: of the same class, or of one between.
superclass_of_a_class_builder_is_loaded(Ctx = #{a := A, b := B, c := C}) ->
    Build = fun() -> build(A, 'Value') end,
    {"a class of ClassBuilder, then its file", fun() ->
        [{_, TextA}, {_, TextB}, {_, TextC}] = chain(Ctx, "Value"),
        {ok, _} = load_file(write(Ctx, B, TextB)),
        {ok, _} = load_file(write(Ctx, C, TextC)),
        _ = Build(),
        PathA = write(Ctx, A, TextA),
        ?assertEqual([A, B, C], loads_during([A, B, C], fun() -> {ok, _} = load_file(PathA) end)),
        ?assertEqual(1, answer(C)),
        %% That is made up for now.
        ?assertEqual([A], loads_during([A, B, C], fun() -> {ok, _} = load_file(PathA) end)),
        {ok, _} = load_file(write(Ctx, A, ["Actor subclass: ", A, "\n  one => 1\n"])),
        _ = Build(),
        PathB = source(Ctx, B),
        ?assertEqual([B, C], loads_during([A, B, C], fun() -> {ok, _} = load_file(PathB) end)),
        %% A sync makes up for it too.
        {ok, _} = load_file(write(Ctx, A, ["Actor subclass: ", A, "\n  one => 1\n"])),
        ?assertEqual([], sync(Ctx)),
        _ = Build(),
        Loads = loads_during([A, B, C], fun() -> ?assertEqual([], sync(Ctx)) end),
        ?assertEqual([B, C], Loads)
    end}.

%% `C` is compiled for what `ClassBuilder` made of `A`, and `B` for what `A` was before and is again.
subclass_that_is_new_between_two_changes(Ctx = #{a := A, b := B, c := C}) ->
    Build = fun(Super) -> build(A, Super) end,
    TextA = ["Value subclass: ", A, "\n  one => 1\n"],
    TextC = [A, " subclass: ", C, "\n  three => 3\n"],
    Start = fun() ->
        PathA = write(Ctx, A, TextA),
        {ok, _} = load_file(PathA),
        {ok, _} = load_file(write(Ctx, B, [A, " subclass: ", B, "\n  two => 2\n"])),
        _ = Build('Actor'),
        PathA
    end,
    {"a new subclass between two changes of its superclass", fun() ->
        PathA = Start(),
        PathC = write(Ctx, C, TextC),
        %% It is new, and `B` is compiled for the same.
        ?assertEqual([C, B], loads_during([A, B, C], fun() -> {ok, _} = load_file(PathC) end)),
        ?assertEqual([A, B, C], loads_during([A, B, C], fun() -> {ok, _} = load_file(PathA) end)),
        ?assertEqual([1, 1], [answer(B), answer(C)]),
        %% The second change is `ClassBuilder`'s too: `A` is what both were compiled for.
        _ = Build('Actor'),
        _ = Build('Value'),
        Loads = loads_during([A, B, C], fun() -> {ok, _} = load_file(PathA) end),
        ?assertEqual([A], Loads)
    end}.

%% `C` was compiled for what `B` got from `A`, and `B` is no longer below `A` when it is loaded.
class_moves_away_from_a_changed_superclass(Ctx0) ->
    %% Each has its own classes.
    Start = fun(Id) ->
        Ctx = maps:map(
            fun
                (Key, Name) when Key =:= a; Key =:= b; Key =:= c -> Name ++ Id;
                (_, Value) -> Value
            end,
            Ctx0
        ),
        [write(Ctx, Name, Text) || {Name, Text} <- chain(Ctx, "Value")],
        ?assertEqual([], sync(Ctx)),
        Ctx
    end,
    Actor = fun(Ctx, Name) -> write(Ctx, Name, ["Actor subclass: ", Name, "\n  one => 1\n"]) end,
    {"a class that gets another superclass", [
        {"by a load", fun() ->
            Ctx = #{a := A, b := B, c := C} = Start("x"),
            _ = build(A, 'Actor'),
            PathB = Actor(Ctx, B),
            Loads = loads_during([A, B, C], fun() -> {ok, _} = load_file(PathB) end),
            ?assertEqual([B, C], Loads)
        end},
        {"by ClassBuilder", fun() ->
            Ctx = #{a := A, b := B, c := C} = Start("y"),
            _ = build(A, 'Actor'),
            _ = build(B, 'Actor'),
            ?assertEqual([C], loads_during([C], fun() -> [] = sync(Ctx) end))
        end},
        {"by the sync that changes the superclass", fun() ->
            Ctx = #{a := A, b := B, c := C} = Start("z"),
            _ = Actor(Ctx, A),
            _ = Actor(Ctx, B),
            Loads = loads_during([A, B, C], fun() -> [] = sync(Ctx) end),
            %% The two are loaded in any order.
            ?assertMatch([_, _, C], Loads),
            ?assertEqual([A, B, C], lists:sort(Loads))
        end}
    ]}.

%% The compiles at the end of a sync are an edit each, so `ClassBuilder` can come between them.
change_at_the_end_of_a_sync_is_kept(Ctx = #{a := A, b := B, c := C}) ->
    {"ClassBuilder between two compiles of a sync", fun() ->
        [write(Ctx, Name, Text) || {Name, Text} <- chain(Ctx, "Actor")],
        ?assertEqual([], sync(Ctx)),
        _ = write(Ctx, A, ["Value subclass: ", A, "\n  one => 1\n"]),
        Low = list_to_atom(C),
        ok = meck:new(beamtalk_repl_loader_changelog_entries, [passthrough, no_link]),
        try
            %% Asked for the file of `C` right before that is compiled, when `B` is done.
            ok = meck:expect(beamtalk_repl_loader_changelog_entries, class_source_file, fun(Key) ->
                case Key =:= atom_to_binary(Low) andalso get(built) =:= undefined of
                    true ->
                        _ = put(built, true),
                        _ = build(A, 'Actor');
                    false ->
                        ok
                end,
                meck:passthrough([Key])
            end),
            ?assertEqual([], sync(Ctx))
        after
            meck:unload(beamtalk_repl_loader_changelog_entries)
        end,
        %% `C` was compiled after the change.
        ?assertEqual([B], loads_during([B, C], fun() -> [] = sync(Ctx) end))
    end}.

%% `ClassBuilder` changes `A` when the sync has loaded `B`, whose file is not read again.
change_between_two_files_of_a_sync(Ctx = #{a := A, b := B, c := C}) ->
    {"ClassBuilder between two files of a sync", fun() ->
        [write(Ctx, Name, Text) || {Name, Text} <- chain(Ctx, "Actor")],
        ?assertEqual([], sync(Ctx)),
        [_, {_, TextB}, _] = chain(Ctx, "Value"),
        [
            write(Ctx, Name, [Text, "  four => 4\n"])
         || {Name, Text} <- [{A, ["Value subclass: ", A, "\n  one => 1\n"]}, {B, TextB}]
        ],
        Low = list_to_atom(B),
        ok = meck:new(beamtalk_repl_loader_activate, [passthrough, no_link]),
        try
            ok = meck:expect(beamtalk_repl_loader_activate, activate_module, fun(M, Cs, P, N) ->
                ok = meck:passthrough([M, Cs, P, N]),
                case get(built) =:= undefined andalso beamtalk_class_metadata:lookup_module(Low) of
                    {ok, M} ->
                        _ = put(built, true),
                        _ = build(A, 'Actor'),
                        ok;
                    _ ->
                        ok
                end
            end),
            Loads = loads_during([A, B, C], fun() -> ?assertEqual([], sync(Ctx)) end),
            %% `C` was compiled for an actor all along.
            ?assertEqual([A, B, B], Loads)
        after
            meck:unload(beamtalk_repl_loader_activate)
        end,
        ?assertEqual([], beamtalk_class_heritage:stale())
    end}.

%% `ClassBuilder` runs beside the edits, so it can change `A` while `B` is compiled for the old one.
change_during_the_compile_of_a_subclass(Ctx = #{a := A, b := B}) ->
    {"ClassBuilder while a subclass is compiled", fun() ->
        [write(Ctx, Name, Text) || {Name, Text} <- chain(Ctx, "Actor")],
        ?assertEqual([], sync(Ctx)),
        ok = meck:new(beamtalk_compiler, [passthrough, no_link]),
        try
            ok = meck:expect(beamtalk_compiler, compile, fun(Source, Options) ->
                Compiled = meck:passthrough([Source, Options]),
                _ = get(built) =:= undefined andalso build(A, 'Value'),
                _ = put(built, true),
                Compiled
            end),
            PathB = source(Ctx, B),
            ?assertEqual([B, B], loads_during([A, B], fun() -> {ok, _} = load_file(PathB) end))
        after
            meck:unload(beamtalk_compiler)
        end,
        ?assertEqual([], beamtalk_class_heritage:stale())
    end}.

%% `C` is not below `A` when that changes: it is new, or has another superclass until its install.
change_during_the_compile_of_another_class(Ctx = #{a := A, b := B}) ->
    Typed = fun(_, Text) ->
        {ok, _, _, _, _} = beamtalk_repl_eval:do_eval(Text, beamtalk_repl_state:new())
    end,
    NewClass = fun(Name, Text) ->
        {ok, _} = beamtalk_repl_loader_newclass:new_class(
            list_to_binary(Text), list_to_binary(source(Ctx, Name))
        )
    end,
    File = fun(Name, Text) -> {ok, _} = load_file(write(Ctx, Name, Text)) end,
    Case = fun(Id, First, Define) ->
        {Id, fun() ->
            C = A ++ Id,
            {ok, _} = load_file(write(Ctx, A, ["Actor subclass: ", A, "\n  one => 1\n"])),
            _ = First(C),
            Text = lists:flatten([A, " subclass: ", C, "\n  three => 3\n"]),
            Loads = loads_during([C], fun() ->
                while_compiling(fun() -> build(A, 'Value') end, fun() -> Define(C, Text) end)
            end),
            ?assertEqual([C, C], Loads),
            Instance = beamtalk_message_dispatch:send(class_object(C), new, []),
            ?assertEqual(3, beamtalk_message_dispatch:send(Instance, three, [])),
            ?assertEqual([], beamtalk_class_heritage:stale())
        end}
    end,
    New = fun(_) -> ok end,
    Moved = fun(C) ->
        {ok, _} = load_file(write(Ctx, B, ["Actor subclass: ", B, "\n  two => 2\n"])),
        Typed(C, lists:flatten([B, " subclass: ", C, "\n  three => 3\n"])),
        %% A change of the superclass it had is no news of the one it gets.
        _ = build(B, 'Value')
    end,
    {"ClassBuilder while a class is compiled that is not below", [
        Case("typed", New, Typed),
        Case("made", New, NewClass),
        Case("file", New, File),
        Case("moved", Moved, Typed)
    ]}.

renamed_class_is_still_to_be_compiled(Ctx = #{a := A, b := B, c := C}) ->
    {"a class and the changed one are renamed, another is removed", fun() ->
        [write(Ctx, Name, Text) || {Name, Text} <- chain(Ctx, "Actor")],
        ?assertEqual([], sync(Ctx)),
        _ = build(A, 'Value'),
        [LowA, LowB, LowC] = [list_to_atom(Name) || Name <- [A, B, C]],
        ?assertEqual([{LowB, LowA}, {LowC, LowA}], beamtalk_class_heritage:stale()),
        [NewA, NewB] = [list_to_atom(Name ++ "new") || Name <- [A, B]],
        {ok, _} = beamtalk_class_registrar:rename(LowB, NewB),
        {ok, _} = beamtalk_class_registrar:rename(LowA, NewA),
        ?assertEqual([{NewB, NewA}, {LowC, NewA}], beamtalk_class_heritage:stale()),
        ok = beamtalk_class_registrar:remove(LowC),
        ?assertEqual([{NewB, NewA}], beamtalk_class_heritage:stale())
    end}.

%% `B` has no source, so it can't be compiled. Its code is right again when `A` is what it was.
class_that_was_given_up_fits_again(Ctx = #{a := A, b := B}) ->
    {"a superclass changes back after a subclass was given up", fun() ->
        write(Ctx, A, ["Actor subclass: ", A, "\n  one => 1\n"]),
        write(Ctx, B, [A, " subclass: ", B, "\n  two => 2\n"]),
        ?assertEqual([], sync(Ctx)),
        ok = beamtalk_workspace_meta:remove_class_source(list_to_binary(B)),
        Load = fun(Super) ->
            Path = write(Ctx, A, [Super, " subclass: ", A, "\n  one => 1\n"]),
            {_, Warnings} = beamtalk_refactor_support:collect_changelog_warnings(fun() ->
                {ok, _} = load_file(Path)
            end),
            [W || W <- Warnings, binary:match(W, list_to_binary(B)) =/= nomatch]
        end,
        ?assertMatch([_], Load("Value")),
        ?assertEqual([], Load("Actor"))
    end}.

%% Run `Fun`, and `Change` once in it, after the compiler has compiled something.
while_compiling(Change, Fun) ->
    ok = meck:new(beamtalk_compiler, [passthrough, no_link]),
    Once = fun(Args) ->
        Compiled = meck:passthrough(Args),
        _ = get(changed) =:= undefined andalso Change(),
        _ = put(changed, true),
        Compiled
    end,
    try
        ok = meck:expect(beamtalk_compiler, compile, fun(S, O) -> Once([S, O]) end),
        ok = meck:expect(beamtalk_compiler, compile_expression, fun(S, M, K, O) ->
            Once([S, M, K, O])
        end),
        Fun()
    after
        meck:unload(beamtalk_compiler)
    end.

%% `B` hides a field of `A`, so only `B` is compiled for whether that is late.
change_that_stops_at_a_class_between(Ctx = #{a := A, b := B, c := C}) ->
    {"a field that a class between has too", fun() ->
        Top = fun(Late, Default) ->
            write(Ctx, A, [
                "Actor subclass: ",
                A,
                "\n  ",
                Late,
                "state: f :: Integer",
                Default,
                "\n  one => 1\n"
            ])
        end,
        _ = Top("late ", ""),
        _ = write(Ctx, B, [A, " subclass: ", B, "\n  state: f :: Integer = 2\n  two => self.f\n"]),
        _ = write(Ctx, C, [B, " subclass: ", C, "\n  three => self.f\n"]),
        ?assertEqual([], sync(Ctx)),
        PathA = Top("", " = 1"),
        ?assertEqual([A, B], loads_during([A, B, C], fun() -> {ok, _} = load_file(PathA) end))
    end}.

%%% Helpers

%% As `ClassBuilder` defines a class.
build(Name, Super) ->
    beamtalk_test_log:quietly(fun() ->
        {ok, _} = beamtalk_class_builder:register(#{
            className => list_to_atom(Name), superclassRef => Super
        })
    end).

compile(Ctx, Name, Text) ->
    Path = write(Ctx, Name, Text),
    {ok, Beam, _Classes, Module} = beamtalk_repl_compiler:compile_file(
        binary_to_list(iolist_to_binary(Text)), Path, false, undefined
    ),
    {Module, Beam}.

chain(#{a := A, b := B, c := C}, Base) ->
    [
        {A, [Base, " subclass: ", A, "\n  one => 1\n"]},
        {B, [A, " subclass: ", B, "\n  two => 2\n"]},
        {C, [B, " subclass: ", C, "\n  three => 3\n"]}
    ].

source(#{project := Project}, Name) -> filename:join([Project, "src", Name ++ ".bt"]).

write(Ctx, Name, Text) ->
    Path = source(Ctx, Name),
    ok = file:write_file(Path, Text),
    Path.

%% The errors of a sync.
sync(#{project := Project}) ->
    {ok, #{errors := Errors}} = beamtalk_workspace_project_sync:sync_project(Project, #{}),
    Errors.

load_file(Path) -> beamtalk_repl_loader_reload:reload_class_file(Path).

class_object(Class) -> beamtalk_class_registry:resolve_class_object(list_to_atom(Class)).

%% `one` of a new instance of a value class.
answer(Class) ->
    Instance = beamtalk_message_dispatch:send(class_object(Class), new, []),
    beamtalk_message_dispatch:send(Instance, one, []).

%% Which of `Classes` were installed while `Fun` ran, in order, each as often as it was. `Fun` runs
%% in another process, and so do the installs, as no edit executor is running.
loads_during(Classes, Fun) ->
    {_, Loads} = installs_during(Classes, Fun),
    Loads.

installs_during(Classes, Fun) ->
    Names = [list_to_binary(C) || C <- Classes],
    {Result, Calls} = beamtalk_test_trace:calls_during(
        Fun, [{beamtalk_workspace_install_journal, install, 2}]
    ),
    {Result, [
        binary_to_list(Name)
     || {_, install, [#{classes := Installed}, _]} <- Calls,
        Name <- beamtalk_repl_loader_support:class_keys(Installed),
        lists:member(Name, Names)
    ]}.
