%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_edit_interleaving_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
BT-5957 (ADR 0157, stage A2): a generated interleaving corpus for the edit
executor.

The class lock this replaced had a race test per interleaving it was found to
get wrong (BT-5415, BT-5724, BT-5743, BT-5844, BT-5850, BT-5858). With one
writer there is no per-interleaving mechanism to test, so this corpus checks
the property they all shared instead: whatever order edits from several
submitters land in, **the class table, the stored source and the ChangeLog
agree afterwards**.

Each seed is one scenario: a fresh set of classes (two actors, one that is
renamed and its referencing class, a protocol with a user) and four
submitters, each running a short script drawn from the seed of method saves,
file loads, protocol installs, a class rename and `ClassBuilder`
registrations. The submitters start together and race for the executor. The
scripts are a pure function of the seed, so a failure names the seed and its
scripts; the interleaving itself is the scheduler's, so a failing seed may need
a few reruns to reproduce.

After every submitter has finished, for every class of the scenario:

* **Class table and stored source.** A class is live exactly when it has
  stored source (the renamed class's old name has neither), and every selector
  the scenario can have added is live in the image exactly when it is in the
  stored source. A lost method, a stored source an install did not follow, or a
  half-finished rename shows here.
* **Protocol.** The version of the protocol's stored source is the version its
  user's stored source was flattened from.
* **Registrations.** A `ClassBuilder` registration answered `{ok, _}` exactly
  when the class is registered.
* **ChangeLog.** Sequence numbers are unique and increasing; every successful
  method save and the successful rename has an entry.
* **Executor.** The queue is empty and the next edit runs at once.

`BT_CORPUS_SEEDS` (default 8) sets how many seeds run; the CI tier uses the
default, a soak uses more. `BT_CORPUS_SEED` runs one seed, to reproduce a failure.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-define(SUBMITTERS, 4).
-define(OPS_PER_SUBMITTER, 5).
-define(DEFAULT_SEEDS, 8).

corpus_test_() ->
    {setup, fun setup/0, fun teardown/1, fun(Fixture) ->
        [
            {
                lists:flatten(io_lib:format("seed ~b", [Seed])),
                {timeout, 300, fun() -> run_seed(Fixture, Seed) end}
            }
         || Seed <- seeds()
        ]
    end}.

seeds() ->
    case os:getenv("BT_CORPUS_SEED") of
        false -> seed_range();
        One -> [list_to_integer(One)]
    end.

seed_range() ->
    N =
        case os:getenv("BT_CORPUS_SEEDS") of
            false -> ?DEFAULT_SEEDS;
            Text -> list_to_integer(Text)
        end,
    lists:seq(1, N).

%%% Fixture

setup() ->
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    beamtalk_test_boot:compiler(),
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    ProjDir = filename:join(
        beamtalk_test_fs:base_dir(), "bt-corpus-" ++ beamtalk_test_unique:id()
    ),
    ok = filelib:ensure_path(ProjDir),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"corpus_ws">>,
        project_path => list_to_binary(ProjDir),
        created_at => erlang:system_time(second),
        mode => run
    }),
    beamtalk_compiler_server:clear_classes(),
    ChangelogWs = beamtalk_test_fs:start_changelog_workspace(),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup),
    {ok, Sup} = beamtalk_workspace_install_job_sup:start_link(),
    {ok, Executor} = beamtalk_workspace_edit_executor:start_link(),
    persistent_term:put({?MODULE, classes_before}, live_class_names()),
    #{proj_dir => ProjDir, changelog_ws => ChangelogWs, sup => Sup, executor => Executor}.

teardown(#{changelog_ws := ChangelogWs, sup := Sup, executor := Executor}) ->
    Before = persistent_term:get({?MODULE, classes_before}, []),
    lists:foreach(
        fun(Name) -> stop_class(Name) end,
        [N || N <- live_class_names(), not lists:member(N, Before)]
    ),
    persistent_term:erase({?MODULE, classes_before}),
    beamtalk_test_proc:shutdown(Executor),
    beamtalk_test_proc:shutdown(Sup),
    beamtalk_test_fs:stop_changelog_workspace(ChangelogWs),
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear(),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    ok.

live_class_names() ->
    [Name || {Name, _Module, _Pid} <- beamtalk_class_registry:live_class_entries()].

stop_class(Name) ->
    case beamtalk_class_registry:whereis_class(Name) of
        undefined ->
            ok;
        Pid ->
            try
                gen_server:stop(Pid, normal, 5000)
            catch
                _:_ -> ok
            end
    end.

%%% One scenario

run_seed(#{proj_dir := ProjDir}, Seed) ->
    Names = names(Seed),
    Scripts = scripts(Seed, Names),
    Dir = filename:join(ProjDir, "seed" ++ integer_to_list(Seed)),
    ok = filelib:ensure_path(Dir),
    Paths = write_initial_files(Dir, Names),
    State = beamtalk_repl_state:new(),
    lists:foreach(
        fun(Key) ->
            {ok, _, _} = beamtalk_repl_loader:handle_load(
                maps:get(Key, Paths), State, beamtalk_repl_compiler:build_class_indexes()
            )
        end,
        [proto, a, b, rename, ref, user]
    ),
    Results = race(Scripts, Names, Paths, State),
    try
        check(Seed, Names, Scripts, Results)
    catch
        Class:Reason:Stack ->
            erlang:raise(
                Class,
                {corpus_failure, #{seed => Seed, scripts => Scripts, results => Results}, Reason},
                Stack
            )
    after
        cleanup(Names)
    end.

names(Seed) ->
    Tag = "Bt5957C" ++ integer_to_list(Seed),
    #{
        tag => Tag,
        a => Tag ++ "A",
        b => Tag ++ "B",
        rename => Tag ++ "R",
        renamed => Tag ++ "RenamedR",
        ref => Tag ++ "Ref",
        user => Tag ++ "User",
        proto => Tag ++ "Proto"
    }.

%%% Sources

actor_source(Name, Extra) ->
    iolist_to_binary([
        "Actor subclass: ", Name, "\n  state: v = 1\n\n  base -> Integer =>\n    0\n", Extra
    ]).

%% The class that is renamed is a value class: the class that references it
%% makes one with `new`, which an actor refuses.
value_source(Name, Extra) ->
    iolist_to_binary(["Value subclass: ", Name, "\n  base -> Integer =>\n    0\n", Extra]).

class_source(Class, #{ref := Class} = Names, Extra) -> ref_source(Names, Extra);
class_source(Class, _Names, Extra) -> actor_source(Class, Extra).

file_method(Selector) ->
    iolist_to_binary(["\n  ", Selector, " -> Integer =>\n    7\n"]).

ref_source(#{ref := Ref, rename := R}, Extra) ->
    iolist_to_binary([
        "Value subclass: ", Ref, "\n  make -> ", R, " => ", R, " new\n", Extra
    ]).

proto_source(#{proto := P}, Version) ->
    iolist_to_binary([
        "Protocol define: ", P, "\n  greet -> String => \"v", integer_to_list(Version), "\"\n"
    ]).

user_source(#{user := U, proto := P}) ->
    iolist_to_binary(["Value subclass: ", U, "\n  uses: ", P, "\n"]).

write_initial_files(Dir, #{a := A, b := B, rename := R} = Names) ->
    Files = [
        {proto, "proto.bt", proto_source(Names, 0)},
        {a, "a.bt", actor_source(A, <<>>)},
        {b, "b.bt", actor_source(B, <<>>)},
        {rename, "r.bt", value_source(R, <<>>)},
        {ref, "ref.bt", ref_source(Names, <<>>)},
        {user, "user.bt", user_source(Names)}
    ],
    maps:from_list([
        begin
            Path = filename:join(Dir, File),
            ok = file:write_file(Path, Source),
            {Key, Path}
        end
     || {Key, File, Source} <- Files
    ]).

%% Replace a file's content in one step, so a load that reads it concurrently
%% sees the old or the new content, never half of it.
write_file_atomically(Path, Content) ->
    Temp = Path ++ "." ++ beamtalk_test_unique:id() ++ ".tmp",
    ok = file:write_file(Temp, Content),
    ok = file:rename(Temp, Path).

%%% Generated scripts

%% The ops: `{save, Class, Selector}` (to the two actors and the class that is
%% renamed), `{load, Class, Selector}` (the file of one of the two actors or of
%% the class that references the renamed one is rewritten to define `Selector`
%% and loaded; the renamed class's own file is never loaded after the start,
%% since that would define its old name again),
%% `{proto, Version}`, `{rename, From, To}` (at most one per scenario) and
%% `{register, ClassName}`. Selectors are unique across the scenario, so a
%% lost method is attributable.
scripts(Seed, Names) ->
    Rand0 = rand:seed_s(exsss, {Seed, Seed * 7 + 1, Seed * 13 + 5}),
    {Scripts, _} = lists:mapfoldl(
        fun(Submitter, Rand) ->
            {Ops, Rand1} = lists:mapfoldl(
                fun(OpIndex, R) -> gen_op(Names, Submitter, OpIndex, R) end,
                Rand,
                lists:seq(1, ?OPS_PER_SUBMITTER)
            ),
            {Ops, Rand1}
        end,
        Rand0,
        lists:seq(1, ?SUBMITTERS)
    ),
    ensure_one_rename(Scripts, Names).

gen_op(Names, Submitter, OpIndex, Rand) ->
    Id = Submitter * 10 + OpIndex,
    {Pick, Rand1} = rand:uniform_s(13, Rand),
    {Target, Rand2} = rand:uniform_s(3, Rand1),
    SaveClass = lists:nth(Target, [maps:get(a, Names), maps:get(b, Names), maps:get(rename, Names)]),
    LoadClass = lists:nth(Target, [maps:get(a, Names), maps:get(b, Names), maps:get(ref, Names)]),
    Op =
        if
            Pick =< 6 -> {save, SaveClass, "s" ++ integer_to_list(Id)};
            Pick =< 8 -> {load, LoadClass, "f" ++ integer_to_list(Id)};
            Pick =< 10 -> {proto, Id};
            Pick =< 11 -> {rename, maps:get(rename, Names), maps:get(renamed, Names)};
            true -> {register, maps:get(tag, Names) ++ "Built" ++ integer_to_list(Id)}
        end,
    {Op, Rand2}.

%% At most one rename per scenario: drop later ones to a save of the same class,
%% and make sure each scenario has one, so every seed races a rename.
ensure_one_rename(Scripts, Names) ->
    {Fixed, Seen} = lists:mapfoldl(
        fun(Script, SeenAcc) ->
            lists:mapfoldl(
                fun
                    ({rename, From, _To} = Op, false) ->
                        _ = From,
                        {Op, true};
                    ({rename, From, _To}, true) ->
                        {
                            {save, From,
                                "s9" ++ integer_to_list(erlang:phash2({From, make_ref()}, 90))},
                            true
                        };
                    (Op, SeenInner) ->
                        {Op, SeenInner}
                end,
                SeenAcc,
                Script
            )
        end,
        false,
        Scripts
    ),
    case Seen of
        true ->
            Fixed;
        false ->
            [First | Rest] = Fixed,
            [
                [{rename, maps:get(rename, Names), maps:get(renamed, Names)} | tl(First)]
                | Rest
            ]
    end.

%%% Running

race(Scripts, Names, Paths, State) ->
    Parent = self(),
    Pids = [
        spawn_link(fun() ->
            receive
                go -> ok
            end,
            Parent ! {done, self(), [run_op(Op, Names, Paths, State) || Op <- Script]}
        end)
     || Script <- Scripts
    ],
    [Pid ! go || Pid <- Pids],
    [
        receive
            {done, Pid, Results} -> Results
        after 240000 -> error({submitter_timeout, Pid})
        end
     || Pid <- Pids
    ].

%% The op, with what it answered: `{Op, ok | {error, Reason}}`. A raise is an
%% outcome (a structured refusal), not a failure of the harness.
run_op({save, Class, Selector} = Op, _Names, _Paths, State) ->
    Result = beamtalk_repl_loader_methods:install_method(
        list_to_binary(Class),
        list_to_binary(Selector),
        list_to_binary([Selector, " => 1"]),
        durable,
        <<"corpus">>,
        human,
        [],
        State
    ),
    {Op, answer(Result)};
run_op({load, Class, Selector} = Op, Names, Paths, State) ->
    Path = path_of(Class, Names, Paths),
    write_file_atomically(Path, class_source(Class, Names, file_method(Selector))),
    {Op,
        answer(
            guarded(fun() ->
                beamtalk_repl_loader:handle_load(
                    Path, State, beamtalk_repl_compiler:build_class_indexes()
                )
            end)
        )};
run_op({proto, Version} = Op, Names, Paths, _State) ->
    Path = maps:get(proto, Paths),
    write_file_atomically(Path, proto_source(Names, Version)),
    {Op, answer(guarded(fun() -> beamtalk_repl_loader_reload:reload_class_file(Path) end))};
run_op({rename, From, To} = Op, _Names, _Paths, _State) ->
    Result = guarded(fun() ->
        case beamtalk_class_registry:whereis_class(list_to_atom(From)) of
            undefined ->
                {error, class_not_found};
            Pid ->
                {ok,
                    beamtalk_class_refactor:classRenameTo(
                        beamtalk_class_registry:class_object_from_pid(Pid), list_to_atom(To)
                    )}
        end
    end),
    {Op, answer(Result)};
run_op({register, ClassName} = Op, Names, _Paths, _State) ->
    Result = guarded(fun() ->
        beamtalk_class_builder:register(#{
            className => list_to_atom(ClassName),
            superclassRef => list_to_atom(maps:get(a, Names)),
            builderPid => self()
        })
    end),
    {Op, answer(Result)}.

path_of(Class, #{a := A, b := B, ref := Ref}, Paths) ->
    case Class of
        A -> maps:get(a, Paths);
        B -> maps:get(b, Paths);
        Ref -> maps:get(ref, Paths)
    end.

%% Run `Fun`, turning a raise into an `{error, _}` answer.
guarded(Fun) ->
    try
        Fun()
    catch
        Class:Reason -> {error, refusal(Class, Reason)}
    end.

%% A structured refusal raised as `error(#{error := #beamtalk_error{}})` is its
%% error; anything else is reported with its class.
refusal(error, #{error := #beamtalk_error{} = Error}) -> Error;
refusal(Class, Reason) -> {Class, Reason}.

%% `ok` for any answer that is a success tuple, otherwise `{error, Reason}`.
answer(Result) when is_tuple(Result), element(1, Result) =:= ok -> ok;
answer({error, _} = Error) ->
    Error;
answer(Result) when is_tuple(Result), element(1, Result) =:= error ->
    %% `{error, Reason, ...}`: the REPL state that follows is not evidence.
    {error, element(2, Result)};
answer(Other) ->
    {error, {unexpected, Other}}.

%%% Checks

check(Seed, Names, Scripts, Results) ->
    Ops = lists:append(Results),
    Succeeded = [Op || {Op, ok} <- Ops],
    RenameDone = lists:any(
        fun
            ({rename, _, _}) -> true;
            (_) -> false
        end,
        Succeeded
    ),
    ?assertEqual(ok, probe_executor(Seed)),
    check_classes(Names, Scripts, RenameDone),
    check_protocol(Names),
    check_registrations(Ops),
    check_changelog(Succeeded, Names).

%% The executor has nothing queued and runs the next edit at once.
probe_executor(_Seed) ->
    ?assertEqual([], beamtalk_workspace_edit_executor:queued()),
    case beamtalk_workspace_edit_executor:run(#{keys => []}, fun() -> probed end) of
        {ok, probed} -> ok;
        Other -> {not_idle, Other}
    end.

%% Class table <-> stored source <-> live methods, for every class of the scenario.
check_classes(Names, Scripts, RenameDone) ->
    #{a := A, b := B, rename := R, renamed := Renamed, ref := Ref, user := U} = Names,
    Selectors = lists:usort(
        ["base", "make"] ++
            [S || {save, _, S} <- lists:append(Scripts)] ++
            [S || {load, _, S} <- lists:append(Scripts)]
    ),
    {RLive, RGone} =
        case RenameDone of
            true -> {Renamed, R};
            false -> {R, Renamed}
        end,
    lists:foreach(fun(Class) -> check_class(Class, Selectors) end, [A, B, RLive, Ref]),
    %% The name a rename left is neither live nor has stored source.
    ?assertEqual(undefined, beamtalk_class_registry:whereis_class(list_to_atom(RGone))),
    ?assertEqual(undefined, beamtalk_workspace_meta:get_class_source(list_to_binary(RGone))),
    %% The user of the protocol is live and has source.
    ?assert(is_pid(beamtalk_class_registry:whereis_class(list_to_atom(U)))),
    ?assertNotEqual(undefined, beamtalk_workspace_meta:get_class_source(list_to_binary(U))).

check_class(Class, Selectors) ->
    Pid = beamtalk_class_registry:whereis_class(list_to_atom(Class)),
    ?assert(is_pid(Pid)),
    Source = stored_source(Class),
    lists:foreach(
        fun(Selector) ->
            Live = is_map(
                beamtalk_object_class_read:compiled_method_safe(
                    Pid, instance, list_to_atom(Selector)
                )
            ),
            Stored = defines(Source, Selector),
            ?assertEqual({Class, Selector, Live}, {Class, Selector, Stored})
        end,
        Selectors
    ).

%% The tracked source of protocol `Name`.
protocol_source(Name) ->
    #{source := Source} = beamtalk_repl_loader_support:live_protocol_source(Name),
    Source.

stored_source(Class) ->
    case beamtalk_workspace_meta:get_class_source(list_to_binary(Class)) of
        undefined -> error({no_stored_source, Class});
        Source -> unicode:characters_to_binary(Source)
    end.

%% Whether `Source` defines method `Selector` (a line starting with it, then
%% `=>` or `->`).
defines(Source, Selector) ->
    re:run(Source, "(^|\\n)[ \\t]*" ++ Selector ++ "[ \\t]*(=>|->)", [{capture, none}]) =:= match.

%% The user's live `greet` is the provision of the protocol version the
%% protocol's stored source has (the fan-out recompiled it from that source).
check_protocol(#{proto := P, user := U}) ->
    ProtoSource = unicode:characters_to_binary(protocol_source(list_to_binary(P))),
    {match, [Version]} = re:run(ProtoSource, "\"v([0-9]+)\"", [{capture, all_but_first, binary}]),
    Pid = beamtalk_class_registry:whereis_class(list_to_atom(U)),
    ?assert(is_pid(Pid)),
    #{'__source__' := GreetSource} = beamtalk_object_class_read:compiled_method_safe(
        Pid, instance, greet
    ),
    ?assertNotEqual(
        {Version, nomatch},
        {Version,
            binary:match(
                unicode:characters_to_binary(GreetSource), <<"\"v", Version/binary, "\"">>
            )}
    ).

%% A registration answered ok exactly when the class is registered.
check_registrations(Ops) ->
    lists:foreach(
        fun
            ({{register, ClassName}, Answer}) ->
                Registered = is_pid(beamtalk_class_registry:whereis_class(list_to_atom(ClassName))),
                ?assertEqual({ClassName, Answer =:= ok}, {ClassName, Registered});
            (_) ->
                ok
        end,
        Ops
    ).

%% Sequence numbers are unique and increasing, and every successful save and the
%% successful rename has an entry.
check_changelog(Succeeded, #{rename := R, renamed := Renamed}) ->
    Entries = beamtalk_workspace_changelog:entries(),
    Seqs = [beamtalk_workspace_changelog:entry_seq(E) || E <- Entries],
    ?assertEqual(lists:usort(Seqs), Seqs),
    Saved = [
        {Class, Selector}
     || {save, Class, Selector} <- Succeeded
    ],
    lists:foreach(
        fun({Class, Selector}) ->
            Classes = [list_to_binary(Class)] ++ [list_to_binary(Renamed) || Class =:= R],
            Found = [
                E
             || E <- Entries,
                lists:member(beamtalk_workspace_changelog:entry_class(E), Classes),
                to_binary(beamtalk_workspace_changelog:entry_selector(E)) =:=
                    list_to_binary(Selector)
            ],
            ?assertNotEqual({Class, Selector, []}, {Class, Selector, Found})
        end,
        Saved
    ),
    case [Op || {rename, _, _} = Op <- Succeeded] of
        [] ->
            ok;
        _ ->
            Kinds = [beamtalk_workspace_changelog:entry_kind(E) || E <- Entries],
            ?assert(lists:member('rename-class', Kinds))
    end.

to_binary(undefined) -> <<>>;
to_binary(Value) when is_atom(Value) -> atom_to_binary(Value, utf8);
to_binary(Value) when is_binary(Value) -> Value.

cleanup(Names) ->
    #{a := A, b := B, rename := R, renamed := Renamed, ref := Ref, user := U, tag := Tag} = Names,
    Built = [
        atom_to_list(N)
     || N <- live_class_names(), lists:prefix(Tag ++ "Built", atom_to_list(N))
    ],
    lists:foreach(
        fun(Class) -> stop_class(list_to_atom(Class)) end,
        [A, B, R, Renamed, Ref, U | Built]
    ).
