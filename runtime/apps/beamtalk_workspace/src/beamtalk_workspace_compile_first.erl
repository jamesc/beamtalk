%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_compile_first).

%%% **DDD Context:** Workspace Context

-moduledoc """
Compiles the files of a sync before the first of them is loaded, so that the loads can follow
right after one another (BT-7297, BT-7303).

Between two loads the actors run, and changed classes that need each other don't fit together until
the last one is loaded. A compile in between makes that time long.

Each file is compiled for what will be loaded when its turn comes (`batch_ahead`): the files before
it, and not those that did not compile. That is a prediction, and nothing here installs anything. The
load of the file uses the result only while the prediction holds (`fits/5`): the same source, the
same files that failed, the same type aliases of the REPL (which are no edits), and no edit in
between but the loads of this sync. Each of those has to do what was predicted: it puts its classes
into the module that the file gives them (`arrived/1`), and takes no protocol away. Otherwise the
load compiles the file, as if there was no result.

Our own compiler is one process and takes one file at a time. The Erlang compiler, which takes
longer, runs in a few processes side by side, the workers. They run at low priority, so that the
actors of the workspace go first. For few files the sync does it all itself. With many that is slow:
all results are in its heap, which each compile makes it walk through.

Both compilers have to be kept busy (BT-7469). So the sync asks ours for some files more than the
workers can take, and a process of its own, the foreman, gives a worker the next of them at once, also
while the sync waits for our compiler. It is linked to the sync, and the workers to it, so all
end with the sync.
""".

-export([start/2, compile/3, finish/1, stop/1, workers/2, fits/5, target/1, arrived/1, beam/2]).
%% Spawned.
-export([foreman/3, work/3]).

-export_type([compiled/0]).

%% One file, compiled.
-type compiled() :: #{
    source := binary(),
    %% The options that decide what the compiler makes of the source.
    asked := asked(),
    %% The type aliases of the REPL, from before the compile.
    aliases := [binary()],
    answer := term(),
    beam => beamtalk_compiler_server:compiled_ahead(),
    %% The edits of the workspace that may have started when the file is loaded.
    edits => beamtalk_workspace_edit_executor:edits()
}.
-type asked() :: #{module_name => binary(), source_path => binary(), batch_failed => [binary()]}.

-record(pool, {
    %% None: the sync compiles all itself.
    foreman :: none | {pid(), Monitor :: reference()},
    %% How many files the foreman may have at a time.
    most :: non_neg_integer(),
    %% The results come to this alias of the sync, and with it as their tag. None come after `stop/1`.
    tag :: reference(),
    aliases :: [binary()],
    %% The files that the foreman has.
    given = #{} :: #{Path :: string() => []},
    done = #{} :: #{string() => compiled()}
}).
-opaque pool() :: #pool{}.
-export_type([pool/0]).

%% A few files are compiled sooner than processes for them help.
-define(FEWEST_FILES, 3).
-define(MOST_WORKERS, 4).
%% How many files wait for each worker. A file can take our compiler as long as the workers need for
%% a few small ones.
-define(WAITING_PER_WORKER, 2).

-doc "For a load of `Files` files, on a node with `Schedulers` schedulers. To be ended with `stop/1`.".
-spec start(non_neg_integer(), pos_integer()) -> pool().
start(Files, Schedulers) ->
    Aliases = beamtalk_compiler_server:get_aliases(),
    Tag = alias(),
    Foreman =
        case workers(Files, Schedulers) of
            0 -> none;
            Workers -> spawn_opt(?MODULE, foreman, [self(), Tag, Workers], [link, monitor])
        end,
    #pool{
        foreman = Foreman,
        most = workers(Files, Schedulers) * (1 + ?WAITING_PER_WORKER),
        tag = Tag,
        aliases = Aliases
    }.

-doc """
One for each scheduler, at most four. None for few files.

They run at low priority, so the actors go first also when each scheduler has one (BT-7365). For a
project of 520 files the Erlang compiler takes about seven times as long as ours, so more than four
would still have work, but that is not measured (BT-7469), and each takes memory.
""".
-spec workers(non_neg_integer(), pos_integer()) -> non_neg_integer().
workers(Files, _Schedulers) when Files < ?FEWEST_FILES -> 0;
workers(_Files, Schedulers) -> min(?MOST_WORKERS, Schedulers).

-doc """
Compile the file at `Path`. `Ask` asks our compiler, and answers the source with the options and the
answer, or an error for a file that never got there. When the Erlang compiler is still to come, this
returns as soon as the foreman has it.
""".
-spec compile(string(), fun(() -> {ok, binary(), map(), term()} | {error, term()}), pool()) ->
    {ok | {error, term()}, pool()}.
compile(Path, Ask, #pool{aliases = Aliases} = Pool) ->
    Asked =
        try
            Ask()
        catch
            %% Such as a compiler that takes too long. The load asks again, and reports it.
            _:_ -> {error, no_answer}
        end,
    case Asked of
        {ok, Source, Options, Answer} ->
            Compiled = #{
                source => Source, asked => asked(Options), aliases => Aliases, answer => Answer
            },
            case Answer of
                %% Not kept: it can be one of the compiler and not of the file, such as when its
                %% port ended. The load asks again.
                {error, _} = Error -> {Error, Pool};
                _ -> {ok, core_compile(Path, core_erlang(Answer), add(Path, Compiled, Pool))}
            end;
        {error, _} = Error ->
            {Error, Pool}
    end.

-doc "Wait for what is still running, and answer all files that were compiled.".
-spec finish(pool()) -> #{string() => compiled()}.
finish(#pool{given = Given, done = Done}) when map_size(Given) =:= 0 -> Done;
finish(Pool) -> finish(wait(Pool)).

-doc "End the processes of the pool, also when the sync goes no further. Any pool since `start/2` will do.".
-spec stop(pool()) -> ok.
stop(#pool{foreman = none, tag = Tag}) ->
    _ = unalias(Tag),
    ok;
stop(#pool{foreman = {Pid, Monitor}, tag = Tag}) ->
    true = unlink(Pid),
    true = exit(Pid, shutdown),
    true = demonitor(Monitor, [flush]),
    _ = unalias(Tag),
    ok = forget(Pid, Tag).

-doc """
Whether the compile of `Source` with `Options` would give this result again. To be asked in the
edit that loads the file. `Edits` and `Aliases`: the edits that have started, and the type aliases
of the REPL, now.
""".
-spec fits(compiled(), binary(), map(), beamtalk_workspace_edit_executor:edits(), [binary()]) ->
    boolean().
fits(
    #{source := Source, asked := Asked, edits := Edits, aliases := Aliases},
    Source,
    Options,
    Edits,
    Aliases
) when
    Edits =/= none
->
    asked(Options) =:= Asked;
fits(_Compiled, _Source, _Options, _Edits, _Aliases) ->
    false.

-doc "The module that this file was compiled for, and its classes, or its protocols if it has none.".
-spec target(compiled()) -> {binary() | none, [binary()]}.
target(#{answer := Answer}) ->
    case Answer of
        {ok, #{module_name := Module, classes := Classes}} ->
            {Module, beamtalk_repl_loader_support:class_keys(Classes)};
        {ok, class_definition, #{module_name := Module, classes := Classes}} ->
            {Module, beamtalk_repl_loader_support:class_keys(Classes)};
        {ok, protocol_definition, #{module_name := Module, protocols := Protocols}} ->
            {Module, Protocols};
        _ ->
            {none, []}
    end.

-doc """
Whether the classes of this file, which was loaded, are in the module that the files after it were
compiled for. They are not when an earlier load, or an actor that started or ended, changed which
module is free for them (`beamtalk_repl_module_owner`).
""".
-spec arrived(compiled()) -> boolean().
arrived(#{answer := {ok, protocol_definition, _}}) ->
    true;
arrived(Compiled) ->
    {Module, Classes} = target(Compiled),
    lists:all(fun(Class) -> beamtalk_repl_module_owner:is_in(Class, Module) end, Classes).

-doc "What the Erlang compiler made of `CoreErlang`, if that is the text of this file.".
-spec beam(compiled() | none, binary()) -> beamtalk_compiler_server:compiled_ahead() | none.
beam(#{answer := Answer, beam := Beam}, CoreErlang) ->
    case core_erlang(Answer) of
        CoreErlang -> Beam;
        _ -> none
    end;
beam(_, _CoreErlang) ->
    none.

%%% Internal

-spec asked(map()) -> asked().
asked(Options) ->
    maps:with([module_name, source_path, batch_failed], Options).

-spec core_erlang(term()) -> binary() | none.
core_erlang({ok, #{core_erlang := CoreErlang}}) -> CoreErlang;
core_erlang({ok, protocol_definition, #{core_erlang := CoreErlang}}) -> CoreErlang;
core_erlang(_) -> none.

-spec add(string(), compiled(), pool()) -> pool().
add(Path, Compiled, #pool{done = Done} = Pool) ->
    Pool#pool{done = Done#{Path => Compiled}}.

-spec core_compile(string(), binary() | none, pool()) -> pool().
core_compile(_Path, none, Pool) ->
    Pool;
core_compile(Path, CoreErlang, #pool{foreman = none} = Pool) ->
    with_beam(Path, beamtalk_compiler:compile_core_erlang_ahead(CoreErlang), Pool);
core_compile(Path, CoreErlang, #pool{most = Most, given = Given} = Pool) when
    map_size(Given) >= Most
->
    core_compile(Path, CoreErlang, wait(Pool));
core_compile(Path, CoreErlang, #pool{foreman = {Foreman, _}, given = Given} = Pool) ->
    Foreman ! {compile, Path, CoreErlang},
    Pool#pool{given = Given#{Path => []}}.

%% Wait for the result of one file.
-spec wait(pool()) -> pool().
wait(#pool{tag = Tag, foreman = {Foreman, Monitor}, given = Given} = Pool) ->
    receive
        {Tag, Path, Beam} when is_map_key(Path, Given) ->
            with_beam(Path, Beam, Pool#pool{given = maps:remove(Path, Given)});
        %% It was killed, and this process traps exits. The loads compile what it had.
        {'DOWN', Monitor, process, Foreman, _} ->
            Pool#pool{foreman = none, given = #{}}
    end.

-doc "Gives the files that `Sync` sends to `Workers` processes, each as soon as one is free.".
-spec foreman(pid(), reference(), pos_integer()) -> no_return().
foreman(Sync, Tag, Workers) ->
    %% A worker that is killed is one file without a result.
    _ = process_flag(trap_exit, true),
    foreman_loop(Sync, Tag, Workers, #{}).

-spec foreman_loop(pid(), reference(), non_neg_integer(), #{reference() => string()}) ->
    no_return().
foreman_loop(Sync, Tag, Free, Running) ->
    receive
        {compile, Path, CoreErlang} when Free > 0 ->
            {_, Monitor} = spawn_opt(
                ?MODULE, work, [Tag, Path, CoreErlang], [link, monitor, {priority, low}]
            ),
            foreman_loop(Sync, Tag, Free - 1, Running#{Monitor => Path});
        {'DOWN', Monitor, process, _, Reason} ->
            {Path, Running1} = maps:take(Monitor, Running),
            _ = Reason =:= normal orelse (Tag ! {Tag, Path, none}),
            foreman_loop(Sync, Tag, Free + 1, Running1);
        {'EXIT', Sync, _} ->
            %% Not `normal`: that would not end the workers.
            exit(shutdown);
        {'EXIT', _Worker, _} ->
            foreman_loop(Sync, Tag, Free, Running)
    end.

-spec work(reference(), string(), binary()) -> ok.
work(Tag, Path, CoreErlang) ->
    Beam =
        try
            beamtalk_compiler:compile_core_erlang_ahead(CoreErlang)
        catch
            %% It goes wrong again in the load, which reports it.
            _:_ -> none
        end,
    Tag ! {Tag, Path, Beam},
    ok.

%% What the foreman and the workers of a pool that ended have sent.
-spec forget(pid(), reference()) -> ok.
forget(Foreman, Tag) ->
    receive
        {Tag, _, _} -> forget(Foreman, Tag);
        %% When this process traps exits.
        {'EXIT', Foreman, _} -> forget(Foreman, Tag)
    after 0 -> ok
    end.

-spec with_beam(string(), beamtalk_compiler_server:compiled_ahead() | none, pool()) -> pool().
with_beam(_Path, none, Pool) ->
    Pool;
with_beam(Path, Beam, #pool{done = Done} = Pool) ->
    #{Path := Compiled} = Done,
    add(Path, Compiled#{beam => Beam}, Pool).
