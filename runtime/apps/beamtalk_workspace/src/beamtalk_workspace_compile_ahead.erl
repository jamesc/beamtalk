%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_compile_ahead).

%%% **DDD Context:** Workspace Context

-moduledoc """
The Erlang compiler's work for the next files of a sync, done side by side (BT-7297).

A sync loads its files one after another, and each is compiled when its turn comes, against the
classes that are loaded at that moment. That stays as it is. This server works ahead of it: it has
the Core Erlang of the next few files made, and compiles that in a few processes at once. When
the load of a file has its own Core Erlang, it asks here (`take/2`) before it starts the Erlang
compiler.

It only gets an answer for **the very same text**. So nothing here has to be right about the
classes that will be loaded by then: a file that was made ahead with something else, because it was
edited, or a class above it failed to load, has another text, and is compiled as if this server
weren't there. A text with an error is left to the load, and the warnings of the Erlang compiler
come with the module, for the load to log. Nothing is loaded, logged or written here.

The server ends with the process that started it, and its processes end with the server. They run
at low priority, so that the actors of the workspace go first.
""".

-behaviour(gen_server).

-export([start/2, reached/3, take/2, stop/1, workers/1]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2, terminate/2]).
%% Spawned.
-export([run_step/1]).

-export_type([ahead/0]).

-type ahead() :: pid() | none.
%% Makes the Core Erlang of a file, with the options of the load (`reached/3`).
-type make() :: fun((File :: string(), Options :: map()) -> {ok, binary()} | none).
-type compiled() :: beamtalk_compiler_server:compiled_ahead().
-type index() :: pos_integer().
-type entry() ::
    {queued, hash(), binary()}
    | {running, hash(), pid(), [gen_server:from()]}
    | {done, hash(), compiled()}.
-type hash() :: binary().

-record(state, {
    files :: tuple(),
    make :: make(),
    owner :: reference(),
    workers :: pos_integer(),
    %% The file that is being loaded, and the options it is compiled with.
    reached = 1 :: index(),
    options = #{} :: map(),
    %% The next file to make the Core Erlang of, one at a time: the compiler is one process.
    next = 2 :: index(),
    maker = none :: none | {pid(), index()},
    entries = #{} :: #{index() => entry()}
}).

%% A few files are compiled sooner than this server helps.
-define(FEWEST_FILES, 3).
-define(MOST_WORKERS, 4).
%% How many files per worker may be ready or in the making: enough that a large one doesn't stop
%% the others, few enough to hold little memory.
-define(AHEAD_PER_WORKER, 3).

-doc """
Start for a load of `Files`, in the order in which they are loaded. `none` when there are too few
of them, or the node has one scheduler: there is nothing to do side by side then.
""".
-spec start([string()], make()) -> ahead().
start(Files, Make) ->
    case workers(erlang:system_info(schedulers_online)) of
        Workers when Workers > 0, length(Files) >= ?FEWEST_FILES ->
            {ok, Pid} = gen_server:start(?MODULE, {self(), Files, Make, Workers}, []),
            Pid;
        _ ->
            none
    end.

-doc "Half of the schedulers, and at most four; none when there is only one.".
-spec workers(pos_integer()) -> non_neg_integer().
workers(Schedulers) ->
    min(?MOST_WORKERS, Schedulers div 2).

-doc """
The load of the file at `Index` begins, with the compile options `Options`. What was made for the
files before it is dropped.
""".
-spec reached(ahead(), index(), map()) -> ok.
reached(none, _Index, _Options) -> ok;
reached(Ahead, Index, Options) -> gen_server:cast(Ahead, {reached, Index, Options}).

-doc """
What the Erlang compiler made of `CoreErlang`, the text of the file whose load began last.
Waits for it when it is being compiled. `none`: compile it.
""".
-spec take(ahead(), binary()) -> compiled() | none.
take(none, _CoreErlang) ->
    none;
take(Ahead, CoreErlang) ->
    try
        gen_server:call(Ahead, {take, hash(CoreErlang)}, infinity)
    catch
        exit:_ -> none
    end.

-doc "Returns when no process of the server is left.".
-spec stop(ahead()) -> ok.
stop(none) ->
    ok;
stop(Ahead) ->
    try
        gen_server:stop(Ahead)
    catch
        exit:_ -> ok
    end.

%%% gen_server

init({Owner, Files, Make, Workers}) ->
    process_flag(trap_exit, true),
    {ok, #state{
        files = list_to_tuple(Files),
        make = Make,
        owner = monitor(process, Owner),
        workers = Workers
    }}.

handle_call({take, Hash}, From, #state{reached = Index, entries = Entries} = State) ->
    case Entries of
        #{Index := {done, Hash, Compiled}} ->
            {reply, Compiled, State#state{entries = maps:remove(Index, Entries)}};
        #{Index := {running, Hash, Pid, Waiting}} ->
            Entry = {running, Hash, Pid, [From | Waiting]},
            {noreply, State#state{entries = Entries#{Index := Entry}}};
        #{} ->
            {reply, none, go_on(drop([Index], State))}
    end.

handle_cast({reached, Index, Options}, #state{next = Next, entries = Entries} = State) ->
    Passed = [Earlier || Earlier <- maps:keys(Entries), Earlier < Index],
    State1 = drop(Passed, State),
    {noreply, go_on(State1#state{reached = Index, options = Options, next = max(Next, Index + 1)})}.

handle_info({'EXIT', Pid, Result}, #state{maker = {Pid, Index}} = State) ->
    {noreply, go_on(made(Index, Result, State#state{maker = none}))};
handle_info({'EXIT', Pid, Result}, #state{entries = Entries} = State) ->
    case [{I, Hash, W} || {I, {running, Hash, P, W}} <- maps:to_list(Entries), P =:= Pid] of
        [{Index, Hash, Waiting}] ->
            {noreply, go_on(compiled(Index, Hash, Waiting, Result, State))};
        [] ->
            {noreply, State}
    end;
handle_info({'DOWN', Owner, process, _Pid, _Reason}, #state{owner = Owner} = State) ->
    {stop, normal, State}.

terminate(_Reason, #state{maker = Maker, entries = Entries}) ->
    lists:foreach(
        fun kill/1,
        [Pid || {Pid, _Index} <- [Maker]] ++
            [Pid || {running, _Hash, Pid, _Waiting} <- maps:values(Entries)]
    ).

%%% Internal

%% Start what there is room for.
-spec go_on(#state{}) -> #state{}.
go_on(State) -> make_next(compile_next(State)).

-spec make_next(#state{}) -> #state{}.
make_next(
    #state{maker = none, next = Next, reached = Reached, workers = Workers, files = Files} = State
) when Next =< tuple_size(Files), Next =< Reached + Workers * ?AHEAD_PER_WORKER ->
    #state{make = Make, options = Options} = State,
    File = element(Next, Files),
    State#state{maker = {run(fun() -> Make(File, Options) end), Next}, next = Next + 1};
make_next(State) ->
    State.

-spec made(index(), term(), #state{}) -> #state{}.
made(Index, {result, {ok, CoreErlang}}, #state{reached = Reached, entries = Entries} = State) when
    Index >= Reached
->
    State#state{entries = Entries#{Index => {queued, hash(CoreErlang), CoreErlang}}};
made(_Index, _TooLateOrNone, State) ->
    State.

-spec compile_next(#state{}) -> #state{}.
compile_next(#state{entries = Entries, workers = Workers} = State) ->
    Running = length([running || {running, _, _, _} <- maps:values(Entries)]),
    case lists:sort([{I, Hash, Core} || {I, {queued, Hash, Core}} <- maps:to_list(Entries)]) of
        [{Index, Hash, Core} | _] when Running < Workers ->
            Pid = run(fun() -> beamtalk_compiler:compile_core_erlang_ahead(Core) end),
            compile_next(State#state{entries = Entries#{Index := {running, Hash, Pid, []}}});
        _ ->
            State
    end.

-spec compiled(index(), hash(), [gen_server:from()], term(), #state{}) -> #state{}.
compiled(Index, Hash, Waiting, Result, #state{entries = Entries} = State) ->
    Answer =
        case Result of
            {result, {ok, _Module, _Binary, _Warnings} = Compiled} -> Compiled;
            _ -> none
        end,
    lists:foreach(fun(From) -> gen_server:reply(From, Answer) end, Waiting),
    case {Waiting, Answer} of
        {[], {ok, _, _, _}} -> State#state{entries = Entries#{Index := {done, Hash, Answer}}};
        _ -> State#state{entries = maps:remove(Index, Entries)}
    end.

-spec drop([index()], #state{}) -> #state{}.
drop(Indexes, #state{entries = Entries} = State) ->
    lists:foreach(fun kill/1, [
        Pid
     || {running, _Hash, Pid, _Waiting} <- maps:values(maps:with(Indexes, Entries))
    ]),
    State#state{entries = maps:without(Indexes, Entries)}.

%% A process of its own for each step: its garbage goes with it, and it can be killed.
-spec run(fun(() -> term())) -> pid().
run(Fun) ->
    spawn_opt(?MODULE, run_step, [Fun], [link, {priority, low}]).

-doc false.
-spec run_step(fun(() -> term())) -> no_return().
run_step(Fun) ->
    %% What goes wrong here goes wrong again in the load, which reports it.
    exit(
        try
            {result, Fun()}
        catch
            _:_ -> none
        end
    ).

%% Returns when it is dead.
-spec kill(pid()) -> ok.
kill(Pid) ->
    exit(Pid, kill),
    receive
        {'EXIT', Pid, _} -> ok
    end.

-spec hash(binary()) -> hash().
hash(CoreErlang) -> crypto:hash(sha256, CoreErlang).
