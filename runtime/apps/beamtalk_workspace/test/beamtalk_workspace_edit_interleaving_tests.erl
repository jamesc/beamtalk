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
removed, one that is renamed and its referencing class, a protocol with a user)
and four submitters, each running a short script drawn from the seed of method
saves and removals, file loads, protocol installs, a class rename, class removals
and `ClassBuilder` registrations (BT-7208). About one edit in four is interrupted
as a shell does it, before or after its job claimed the commit. The submitters
start together and race for the executor. The scripts are a pure function of the
seed, so a failure names the seed and its scripts; the interleaving itself is the
scheduler's, so a failing seed may need a few reruns to reproduce.

After every submitter has finished, for every class of the scenario:

* **Class table and stored source.** A class is live exactly when it has
  stored source (the renamed class's old name has neither), and every selector
  the scenario can have added is live in the image exactly when it is in the
  stored source. A lost method, a stored source an install did not follow, or a
  half-finished rename shows here. A class that is gone has no loaded module
  either, and a class or method whose removal landed is gone unless a later load
  can have brought it back.
* **Protocol.** The version of the protocol's stored source is the version its
  user's stored source was flattened from.
* **Registrations.** A `ClassBuilder` registration answered `{ok, _}` exactly
  when the class is registered.
* **ChangeLog.** Sequence numbers are unique and increasing; the rename and every
  method save and class removal that landed has an entry, and one that did not land has
  none. A method removal that landed has retired the entry of the save, which never
  reached the file: a flush would write the method there.
* **Interrupts.** An edit whose interrupt answered `cancelled` counts as not landed in
  all of these checks, one that answered `committed` as landed.
* **Executor.** The queue is empty and the next edit runs at once.

`BT_CORPUS_SEEDS` (default 8) sets how many seeds run and `BT_CORPUS_FIRST` (default 1)
the first of them; the CI tier uses the defaults, and the nightly (`just test-edits-soak`)
more seeds, new ones each night. `BT_CORPUS_SEED` runs one seed, to reproduce a failure.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-define(SUBMITTERS, 4).
-define(OPS_PER_SUBMITTER, 5).
-define(DEFAULT_SEEDS, 8).

%% BT-7208: the seed alone gives the scripts, or a failure could not be repeated.
scripts_are_a_function_of_the_seed_test() ->
    Scripts = fun() -> [scripts(Seed, names(Seed)) || Seed <- lists:seq(1, 200)] end,
    ?assertEqual(Scripts(), Scripts()).

%% A workspace for each scenario: one that ran for hundreds of them would compile each edit with
%% the protocols of all, and archive the first ones' ChangeLog entries (it keeps a limited number).
corpus_test_() ->
    ok = announce(seeds()),
    [
        {setup, fun setup/0, fun teardown/1, fun(Fixture) ->
            {
                lists:flatten(io_lib:format("seed ~b", [Seed])),
                {timeout, 300, fun() -> run_seed(Fixture, Seed) end}
            }
        end}
     || Seed <- seeds()
    ].

seeds() ->
    case os:getenv("BT_CORPUS_SEED") of
        false ->
            First = number(os:getenv("BT_CORPUS_FIRST"), 1),
            lists:seq(First, First + number(os:getenv("BT_CORPUS_SEEDS"), ?DEFAULT_SEEDS) - 1);
        One ->
            [list_to_integer(One)]
    end.

number(false, Default) -> Default;
number(Text, _Default) -> list_to_integer(Text).

%% A soak names its seeds before it runs them, for a run that is ended half-way.
announce(Seeds) ->
    os:getenv("BT_CORPUS_SEEDS") =/= false andalso
        io:format(user, "edit corpus: seeds ~b to ~b~n", [hd(Seeds), lists:last(Seeds)]),
    ok.

%% How to run `Seed` again.
repeat(Seed) ->
    lists:flatten(
        io_lib:format("BT_CORPUS_SEED=~b just test-isolation alone --only ~s", [Seed, ?MODULE])
    ).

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
    persistent_term:put(
        {?MODULE, classes_before}, beamtalk_class_registry:live_class_entries()
    ),
    #{proj_dir => ProjDir, changelog_ws => ChangelogWs, sup => Sup, executor => Executor}.

teardown(#{changelog_ws := ChangelogWs, sup := Sup, executor := Executor}) ->
    Before = persistent_term:get({?MODULE, classes_before}, []),
    lists:foreach(
        fun({Name, Module}) ->
            beamtalk_test_class:stop(Name),
            beamtalk_class_lifecycle:class_removed(Name, Module)
        end,
        beamtalk_class_registry:live_class_entries() -- Before
    ),
    beamtalk_compiler_server:clear_classes(),
    persistent_term:erase({?MODULE, classes_before}),
    beamtalk_test_proc:shutdown(Executor),
    beamtalk_test_proc:shutdown(Sup),
    beamtalk_test_fs:stop_changelog_workspace(ChangelogWs),
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear(),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    ok.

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
        [proto, a, b, gone, rename, ref, user]
    ),
    GoneModule = beamtalk_object_class:module_name(list_to_atom(maps:get(gone, Names))),
    Results = race(Scripts, Names, Paths, State),
    try
        check(Seed, Names#{gone_module => GoneModule}, Scripts, Results)
    catch
        Class:Reason:Stack ->
            %% In full: EUnit shortens the term it prints.
            io:format(user, "~nedit corpus: seed ~b failed. Repeat it with~n  ~s~n~p~n", [
                Seed, repeat(Seed), #{results => Results, reason => Reason}
            ]),
            erlang:raise(Class, {corpus_failure, repeat(Seed), Scripts, Reason}, Stack)
    end.

names(Seed) ->
    Tag = "Bt5957C" ++ integer_to_list(Seed),
    #{
        tag => Tag,
        a => Tag ++ "A",
        b => Tag ++ "B",
        gone => Tag ++ "Gone",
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

write_initial_files(Dir, #{a := A, b := B, gone := Gone, rename := R} = Names) ->
    Files = [
        {proto, "proto.bt", proto_source(Names, 0)},
        {a, "a.bt", actor_source(A, <<>>)},
        {b, "b.bt", actor_source(B, <<>>)},
        {gone, "gone.bt", actor_source(Gone, <<>>)},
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

%% The ops:
%%   {save, Class, Selector}     a method of an actor, the class that is removed or the one
%%                               that is renamed
%%   {load, Class, Selector}     the file of an actor, of the class that is removed or of the one
%%                               that references the renamed class is rewritten to define
%%                               `Selector` and loaded. The renamed class's own file is never
%%                               loaded after the start: that would define its old name again.
%%   {proto, Version}
%%   {remove, Class, Selector}   a method that an earlier op saves. If another submitter does,
%%                               it may not be there yet, and the removal is refused.
%%   {remove_class, Class}
%%   {rename, From, To}          exactly one per scenario
%%   {register, ClassName}
%%   {interrupt, When, Op}       `Op`, interrupted once it is `submitted`, while its job runs
%%                               `before` the commit, or `'after'` the commit
%% Selectors are unique across the scenario, so a lost method is attributable.
scripts(Seed, Names) ->
    Rand = rand:seed_s(exsss, {Seed, Seed * 7 + 1, Seed * 13 + 5}),
    Slots = [
        [Submitter * 10 + Index || Index <- lists:seq(1, ?OPS_PER_SUBMITTER)]
     || Submitter <- lists:seq(1, ?SUBMITTERS)
    ],
    {Scripts, #{renames := Renames}} = lists:mapfoldl(
        fun(Ids, Acc) -> lists:mapfoldl(fun(Id, A) -> gen_op(Names, Id, A) end, Acc, Ids) end,
        #{rand => Rand, saved => [], renames => false},
        Slots
    ),
    case {Renames, Scripts} of
        {true, _} -> Scripts;
        %% Every seed races a rename.
        {false, [[_ | Ops] | Rest]} -> [[rename_op(Names) | Ops] | Rest]
    end.

rename_op(#{rename := From, renamed := To}) -> {rename, From, To}.

%% `saved`: the methods that the ops before this one save. `renames`: whether one renames.
gen_op(Names, Id, #{rand := Rand0, saved := Saved, renames := Renames} = Acc) ->
    #{a := A, b := B, gone := Gone, rename := R, ref := Ref, tag := Tag} = Names,
    {Pick, Rand1} = rand:uniform_s(18, Rand0),
    {Target, Rand2} = rand:uniform_s(4, Rand1),
    {Interrupt, Rand3} = rand:uniform_s(12, Rand2),
    Text = integer_to_list(Id),
    Save = {save, lists:nth(Target, [A, B, Gone, R]), "s" ++ Text},
    Op =
        if
            Pick =< 6 -> Save;
            Pick =< 8 -> {load, lists:nth(Target, [A, B, Gone, Ref]), "f" ++ Text};
            Pick =< 10 -> {proto, Id};
            Pick =< 13, Saved =/= [] -> method_removal(lists:nth(1 + Id rem length(Saved), Saved));
            Pick =< 13 -> Save;
            Pick =< 15 -> {remove_class, Gone};
            Pick =< 16, Renames -> Save;
            Pick =< 16 -> rename_op(Names);
            true -> {register, Tag ++ "Built" ++ Text}
        end,
    Next = Acc#{
        rand => Rand3,
        saved => [Op || element(1, Op) =:= save] ++ Saved,
        renames => Renames orelse element(1, Op) =:= rename
    },
    case Interrupt of
        1 -> {{interrupt, submitted, Op}, Next};
        2 -> {{interrupt, before, Op}, Next};
        3 -> {{interrupt, 'after', Op}, Next};
        _ -> {Op, Next}
    end.

method_removal({save, Class, Selector}) -> {remove, Class, Selector}.

%% The ops of all scripts, without their interrupts.
ops(Scripts) ->
    [plain(Op) || Op <- lists:append(Scripts)].

plain({interrupt, _When, Op}) -> Op;
plain(Op) -> Op.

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
run_op({interrupt, When, Op}, Names, Paths, State) ->
    {Op, run_interrupted(When, fun() -> run_op(Op, Names, Paths, State) end)};
run_op({remove, Class, Selector} = Op, _Names, _Paths, _State) ->
    Result = guarded(fun() ->
        case beamtalk_class_registry:resolve_class_object(list_to_atom(Class)) of
            undefined ->
                {error, class_not_found};
            Object ->
                {ok, beamtalk_class_refactor:classRemoveSelector(Object, list_to_atom(Selector))}
        end
    end),
    {Op, answer(Result)};
run_op({remove_class, Class} = Op, _Names, _Paths, _State) ->
    Result = guarded(fun() ->
        {ok, beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(list_to_atom(Class))}
    end),
    {Op, answer(Result)};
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
        case beamtalk_class_registry:resolve_class_object(list_to_atom(From)) of
            undefined ->
                {error, class_not_found};
            Class ->
                {ok, beamtalk_class_refactor:classRenameTo(Class, list_to_atom(To))}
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

%% Run `Fun` as an eval that is interrupted: ask what became of its edit, then kill it. What
%% counts is that answer: `ok` for an edit that was committed. An edit that was over before the
%% interrupt has its own.
run_interrupted(When, Fun) ->
    Self = self(),
    {Worker, Mon} = spawn_monitor(fun() -> Self ! {answer, self(), Fun()} end),
    Verdict = interrupt(When, Worker),
    exit(Worker, kill),
    receive
        {'DOWN', Mon, process, Worker, _} -> ok
    end,
    %% The job goes on without its caller. This edit runs after it.
    {ok, over} = beamtalk_workspace_edit_executor:run(#{keys => []}, fun() -> over end),
    receive
        {answer, Worker, {_Op, Answer}} when Verdict =:= none -> Answer;
        {answer, Worker, _} -> verdict(Verdict)
    after 0 -> verdict(Verdict)
    end.

verdict(committed) -> ok;
verdict(cancelled) -> {error, cancelled}.

%% Interrupt the worker's edit at `When`. The scheduler may be late, and the answer says what
%% became of the edit. `none`: it is over.
interrupt(When, Worker) ->
    case reached(When, Worker) andalso beamtalk_workspace_install_job:interrupt(Worker) of
        Verdict when Verdict =:= cancelled; Verdict =:= committed ->
            Verdict;
        _ ->
            case is_process_alive(Worker) of
                true ->
                    erlang:yield(),
                    interrupt(When, Worker);
                false ->
                    none
            end
    end.

reached(submitted, _Worker) ->
    true;
reached(When, Worker) ->
    %% White-box: only the job knows that it runs and when it has claimed, and asking it with `interrupt/1` cancels.
    case ets:lookup(beamtalk_install_job_commits, Worker) of
        [{Worker, _Job, committed}] -> true;
        [{Worker, Job, pending}] -> When =:= before andalso is_pid(Job);
        _ -> false
    end.

path_of(Class, #{a := A, b := B, gone := Gone, ref := Ref}, Paths) ->
    case Class of
        A -> maps:get(a, Paths);
        B -> maps:get(b, Paths);
        Gone -> maps:get(gone, Paths);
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
    check_removals(Names, Succeeded),
    check_protocol(Names),
    check_registrations(Ops),
    check_changelog(Ops, Names).

%% The executor has nothing queued and runs the next edit at once.
probe_executor(_Seed) ->
    ?assertEqual([], beamtalk_workspace_edit_executor:queued()),
    case beamtalk_workspace_edit_executor:run(#{keys => []}, fun() -> probed end) of
        {ok, probed} -> ok;
        Other -> {not_idle, Other}
    end.

%% Class table <-> stored source <-> live methods, for every class of the scenario.
check_classes(Names, Scripts, RenameDone) ->
    #{a := A, b := B, gone := Gone, rename := R, renamed := Renamed, ref := Ref, user := U} =
        Names,
    Selectors = lists:usort(
        ["base", "make"] ++
            [S || {save, _, S} <- ops(Scripts)] ++
            [S || {load, _, S} <- ops(Scripts)]
    ),
    {RLive, RGone} =
        case RenameDone of
            true -> {Renamed, R};
            false -> {R, Renamed}
        end,
    lists:foreach(fun(Class) -> check_class(Class, Selectors) end, [A, B, RLive, Ref]),
    %% The name a rename left is neither live nor has stored source.
    check_gone(RGone),
    case beamtalk_class_registry:class_exists(list_to_atom(Gone)) of
        true ->
            check_class(Gone, Selectors);
        false ->
            check_gone(Gone),
            ?assertEqual({Gone, false}, {Gone, erlang:module_loaded(maps:get(gone_module, Names))})
    end,
    %% The user of the protocol is live and has source.
    ?assert(beamtalk_class_registry:class_exists(list_to_atom(U))),
    ?assertNotEqual(undefined, beamtalk_workspace_meta:get_class_source(list_to_binary(U))).

check_gone(Class) ->
    ?assertEqual(
        {Class, false, undefined},
        {
            Class,
            beamtalk_class_registry:class_exists(list_to_atom(Class)),
            beamtalk_workspace_meta:get_class_source(list_to_binary(Class))
        }
    ).

%% A removal that landed: the method is gone, since nothing else defines its selector and it
%% was saved once, before. The class is gone if no load brought it back.
check_removals(#{gone := Gone, rename := R, renamed := Renamed}, Succeeded) ->
    lists:foreach(
        fun({Class, Selector}) ->
            Live = [
                C
             || C <- [Class] ++ [Renamed || Class =:= R],
                beamtalk_class_registry:class_exists(list_to_atom(C)),
                is_map(
                    beamtalk_object_class_read:compiled_method_safe(
                        list_to_atom(C), instance, list_to_atom(Selector)
                    )
                )
            ],
            ?assertEqual({removed, Class, Selector, []}, {removed, Class, Selector, Live})
        end,
        [{Class, Selector} || {remove, Class, Selector} <- Succeeded]
    ),
    Removed = lists:member({remove_class, Gone}, Succeeded),
    Loaded = [Op || {load, Class, _} = Op <- Succeeded, Class =:= Gone] =/= [],
    case {Removed, Loaded} of
        {true, false} -> check_gone(Gone);
        {false, _} -> ?assert(beamtalk_class_registry:class_exists(list_to_atom(Gone)));
        {true, true} -> ok
    end.

check_class(Class, Selectors) ->
    ClassName = list_to_atom(Class),
    ?assert(beamtalk_class_registry:class_exists(ClassName)),
    Source = stored_source(Class),
    lists:foreach(
        fun(Selector) ->
            Live = is_map(
                beamtalk_object_class_read:compiled_method_safe(
                    ClassName, instance, list_to_atom(Selector)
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
    ClassName = list_to_atom(U),
    ?assert(beamtalk_class_registry:class_exists(ClassName)),
    #{'__source__' := GreetSource} = beamtalk_object_class_read:compiled_method_safe(
        ClassName, instance, greet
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
                Registered = beamtalk_class_registry:class_exists(list_to_atom(ClassName)),
                ?assertEqual({ClassName, Answer =:= ok}, {ClassName, Registered});
            (_) ->
                ok
        end,
        Ops
    ).

%% Sequence numbers are unique and increasing, and the entries are those of the edits that landed.
check_changelog(Ops, #{gone := Gone, rename := R, renamed := Renamed}) ->
    Entries = beamtalk_workspace_changelog:entries(),
    Seqs = [beamtalk_workspace_changelog:entry_seq(E) || E <- Entries],
    ?assertEqual(lists:usort(Seqs), Seqs),
    Of = fun(Class, Selector, Among) ->
        Classes = [list_to_binary(Class)] ++ [list_to_binary(Renamed) || Class =:= R],
        [
            beamtalk_workspace_changelog:entry_kind(E)
         || E <- Among,
            lists:member(beamtalk_workspace_changelog:entry_class(E), Classes),
            to_binary(beamtalk_workspace_changelog:entry_selector(E)) =:= list_to_binary(Selector)
        ]
    end,
    Pending = beamtalk_workspace_changelog:active_entries(),
    lists:foreach(
        fun
            ({{save, Class, Selector} = Op, Answer}) ->
                Expected = lists:duplicate(landed(Answer), instance),
                ?assertEqual({Op, Expected}, {Op, Of(Class, Selector, Entries)});
            ({{remove, Class, Selector} = Op, ok}) ->
                ?assertEqual({Op, []}, {Op, Of(Class, Selector, Pending)});
            (_) ->
                ok
        end,
        Ops
    ),
    ?assertEqual(
        {remove_class, lists:sum([landed(Answer) || {{remove_class, _}, Answer} <- Ops])},
        {remove_class, length(of_kind('remove-class', Gone, Entries))}
    ),
    ?assertEqual(
        {rename, lists:sum([landed(Answer) || {{rename, _, _}, Answer} <- Ops])},
        {rename,
            length(
                of_kind('rename-class', R, Entries) ++ of_kind('rename-class', Renamed, Entries)
            )}
    ).

landed(ok) -> 1;
landed({error, _}) -> 0.

of_kind(Kind, Class, Entries) ->
    [
        E
     || E <- Entries,
        beamtalk_workspace_changelog:entry_kind(E) =:= Kind,
        beamtalk_workspace_changelog:entry_class(E) =:= list_to_binary(Class)
    ].

to_binary(undefined) -> <<>>;
to_binary(Value) when is_atom(Value) -> atom_to_binary(Value, utf8);
to_binary(Value) when is_binary(Value) -> Value.
