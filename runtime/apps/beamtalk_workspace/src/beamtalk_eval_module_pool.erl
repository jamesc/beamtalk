%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_eval_module_pool).

%%% **DDD Context:** REPL Session Context

-moduledoc """
The names of the modules that evaluations are compiled to (BT-7286).

Every evaluation, of any session and of the Inspector's `evaluate:`, is compiled to a
module of its own, `beamtalk_repl_eval_<N>`. A name is an atom, which the VM never frees,
so names are used again. This server hands them out, so two evaluations never have the
same name while one of them runs: `with_name/1` holds a name for the calling process, and
the name comes back when the function returns or the process ends.

## When a name is used again

The VM keeps two versions of a module, the current and the old one. Loading a third ends
every process that still runs the old one, and makes the blocks (funs) of it unusable. So:

  1. The first `?MAX_NAMES` evaluations each get a new name. Nothing is replaced.
  2. After that, a name whose module has no blocks is used again first. Nothing can still
     refer to such a module once its evaluation is over.
  3. Only when there is none, the name of a module with blocks is used again, the one that
     has been out of use longest first. The VM can't tell whether a variable, an actor
     or a timer still holds such a block (`erlang:check_process_code/2` doesn't see it).

Before a name is used again, its old code is purged softly. If a process still runs it, a
forked one for example, the name goes to the end of the queue and the next one is tried.
So an evaluation never ends a process. What can happen is that a block stops working: one
whose evaluation has been followed by `?MAX_NAMES` others or more that made blocks. Calling
it raises an error that says so (`beamtalk_exception_handler`).

If all names are taken, new ones are made. The number of names is therefore at most
`?MAX_NAMES` plus the evaluations and processes that run at the same time.

## Without the server

A node that has not started it (some tests), or the moment of a restart, gets a name from
another range that is never used again. A restarted server finds the names in use in the
process dictionaries of their holders, and the rest in the list of loaded modules. It does
not know how long those have been out of use, nor which have blocks. So once the names have
reached their bound, a block from before the restart can be replaced earlier than step 3 says.

## Why an evaluation ended

The loader also tells this server which processes a class load is about to end
(`note_ending/2`), so that the shell can give that as the reason instead of the heap limit:
the exit reason is `killed` for both.
""".

-behaviour(gen_server).

-include_lib("kernel/include/logger.hrl").

-export([start_link/0, start_link/1]).
-export([with_name/1, load/2]).
-export([note_ending/2, forget_ending/1, ending/1]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

%% A module of an evaluation takes about 3 KB of code memory, or more for a long input.
-define(MAX_NAMES, 10000).
%% Names made without the server start here. The server never hands these out.
-define(UNMANAGED_BASE, (1 bsl 40)).
-define(CALL_TIMEOUT_MS, 5000).
-define(MAX_ENDINGS, 100).
%% The names the process holds, with what it loaded under each.
-define(HELD_KEY, '$beamtalk_eval_modules').

%% `none`: nothing was loaded. `blocks`: the module has at least one block.
-type loaded() :: none | plain | blocks.
%% Where a held name came from: never loaded, or the queue it was taken from.
-type origin() :: new | plain | blocks.
-type lease() :: {reference(), origin()}.

-type state() :: #{
    max := pos_integer(),
    next := non_neg_integer(),
    %% Names below `next` that nothing was loaded under (the input did not compile).
    unloaded := [atom()],
    plain := queue:queue(atom()),
    blocks := queue:queue(atom()),
    leases := #{atom() => lease()},
    endings := [{pid(), binary()}]
}.

-doc "Start the server, registered locally under this module's name.".
-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    start_link(#{}).

-doc "`start_link/0` with the number of names (`max_names`) given, for tests.".
-spec start_link(#{max_names => pos_integer()}) -> {ok, pid()} | {error, term()}.
start_link(Opts) when is_map(Opts) ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, Opts, []).

-doc """
Run `Fun` with a module name that no other evaluation has until it returns. `Fun` loads
the module with `load/2`.
""".
-spec with_name(fun((atom()) -> Result)) -> Result.
with_name(Fun) ->
    Name = acquire([]),
    try
        Fun(Name)
    after
        release(Name)
    end.

-doc "Load `Binary` as the module `Name`, which the calling process holds.".
-spec load(atom(), binary()) -> {module, atom()} | {error, term()}.
load(Name, Binary) ->
    hold(Name, contents(Binary)),
    code:load_binary(Name, "", Binary).

-doc """
Record that `Pids` are about to be ended by a load, for the reason `Text`. Take back the
ones that survived with `forget_ending/1`.
""".
-spec note_ending([pid()], binary()) -> ok.
note_ending(Pids, Text) ->
    call({note_ending, Pids, Text}, ok).

-doc "Take back `note_ending/2` for `Pids`.".
-spec forget_ending([pid()]) -> ok.
forget_ending(Pids) ->
    gen_server:cast(?MODULE, {forget_ending, Pids}).

-doc "The reason recorded for the end of `Pid`, once.".
-spec ending(pid()) -> {ok, binary()} | none.
ending(Pid) ->
    call({ending, Pid}, none).

%%% The holder's side

%% `Busy` are the names tried so far, the last one first: a process still runs their old code.
%% The purge runs here, not in the server: it asks every process of the node.
-spec acquire([atom()]) -> atom().
acquire(Busy) ->
    case call({acquire, self(), Busy}, unmanaged) of
        unmanaged ->
            Name = beamtalk_module_name:repl_eval_module(
                ?UNMANAGED_BASE + erlang:unique_integer([positive])
            ),
            ok = hold(Name, none),
            Name;
        {Kind, Name} ->
            %% Before the purge, which can take a while: a server that restarts
            %% meanwhile finds the name here.
            ok = hold(Name, none),
            case Kind =:= new orelse code:soft_purge(Name) of
                true ->
                    Name;
                false ->
                    _ = let_go(Name),
                    acquire([Name | Busy])
            end
    end.

-spec release(atom()) -> ok.
release(Name) ->
    gen_server:cast(?MODULE, {release, Name, let_go(Name)}).

-spec let_go(atom()) -> loaded().
let_go(Name) ->
    {Loaded, Held} = maps:take(Name, get(?HELD_KEY)),
    put(?HELD_KEY, Held),
    Loaded.

-spec hold(atom(), loaded()) -> ok.
hold(Name, Loaded) ->
    Held =
        case get(?HELD_KEY) of
            undefined -> #{};
            Map -> Map
        end,
    put(?HELD_KEY, Held#{Name => Loaded}),
    ok.

%% A module without a table of funs can't have made one.
-spec contents(binary()) -> plain | blocks.
contents(Binary) ->
    case beam_lib:chunks(Binary, ["FunT"], [allow_missing_chunks]) of
        {ok, {_, [{"FunT", missing_chunk}]}} -> plain;
        _ -> blocks
    end.

%% `Default` when the server isn't there, ends during the call or is late.
-spec call(term(), Default) -> term() when Default :: term().
call(Request, Default) ->
    try
        gen_server:call(?MODULE, Request, ?CALL_TIMEOUT_MS)
    catch
        exit:{_Reason, {gen_server, call, _}} -> Default
    end.

%%% gen_server callbacks

-doc false.
-spec init(map()) -> {ok, state()}.
init(Opts) ->
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    Held = #{Name => {monitor(process, Pid), blocks} || {Pid, Name} <- held_names()},
    Loaded = [M || {M, _} <- code:all_loaded(), is_managed(M)],
    Known = maps:keys(Held) ++ Loaded,
    {ok, #{
        max => maps:get(max_names, Opts, ?MAX_NAMES),
        next => lists:max([-1 | [index(Name) || Name <- Known]]) + 1,
        unloaded => [],
        plain => queue:new(),
        blocks => queue:from_list([Name || Name <- Loaded, not is_map_key(Name, Held)]),
        leases => Held,
        endings => []
    }}.

-doc false.
handle_call({acquire, Pid, Busy}, _From, State0) ->
    State1 =
        case Busy of
            [] -> State0;
            [Last | _] -> give_back(Last, blocks, State0)
        end,
    {Kind, Name, Origin, State} = take(Busy, State1),
    #{leases := Leases} = State,
    Lease = {monitor(process, Pid), Origin},
    {reply, {Kind, Name}, State#{leases := Leases#{Name => Lease}}};
handle_call({note_ending, Pids, Text}, _From, #{endings := Endings} = State) ->
    New = [{Pid, Text} || Pid <- Pids],
    {reply, ok, State#{endings := lists:sublist(New ++ Endings, ?MAX_ENDINGS)}};
handle_call({ending, Pid}, _From, #{endings := Endings} = State) ->
    case lists:keytake(Pid, 1, Endings) of
        {value, {Pid, Text}, Rest} -> {reply, {ok, Text}, State#{endings := Rest}};
        false -> {reply, none, State}
    end;
handle_call(Request, _From, State) ->
    ?LOG_WARNING("unexpected call: ~p", [Request]),
    {reply, {error, unknown_request}, State}.

-doc false.
handle_cast({release, Name, Loaded}, State) ->
    {noreply, give_back(Name, Loaded, State)};
handle_cast({forget_ending, Pids}, #{endings := Endings} = State) ->
    {noreply, State#{endings := [E || {Pid, _} = E <- Endings, not lists:member(Pid, Pids)]}};
handle_cast(_Msg, State) ->
    {noreply, State}.

-doc false.
%% The holder ended without giving its name back. What it loaded isn't known.
handle_info({'DOWN', Ref, process, _Pid, _Reason}, #{leases := Leases} = State) ->
    case [Name || Name := {LeaseRef, _} <- Leases, LeaseRef =:= Ref] of
        [Name] -> {noreply, give_back(Name, blocks, State)};
        [] -> {noreply, State}
    end;
handle_info(_Msg, State) ->
    {noreply, State}.

%%% Internals

-spec take([atom()], state()) -> {new | used, atom(), origin(), state()}.
take(_Busy, #{unloaded := [Name | Rest]} = State) ->
    {new, Name, new, State#{unloaded := Rest}};
take(_Busy, #{next := Next, max := Max} = State) when Next < Max ->
    take_next(State);
take(Busy, State) ->
    case {head(plain, State), head(blocks, State)} of
        {{value, Name}, _} ->
            {used, Name, plain, drop_head(plain, State)};
        {empty, {value, Name}} ->
            %% A name that comes round again: all of them are busy.
            case lists:member(Name, Busy) of
                true -> take_next(State);
                false -> {used, Name, blocks, drop_head(blocks, State)}
            end;
        {empty, empty} ->
            take_next(State)
    end.

-spec take_next(state()) -> {new, atom(), new, state()}.
take_next(#{next := Next} = State) ->
    {new, beamtalk_module_name:repl_eval_module(Next), new, State#{next := Next + 1}}.

-spec head(plain | blocks, state()) -> {value, atom()} | empty.
head(Kind, State) ->
    queue:peek(maps:get(Kind, State)).

-spec drop_head(plain | blocks, state()) -> state().
drop_head(Kind, State) ->
    maps:update_with(Kind, fun queue:drop/1, State).

%% A name nobody holds here is not one of this server's: it was made without it.
-spec give_back(atom(), loaded(), state()) -> state().
give_back(Name, Loaded, #{leases := Leases} = State0) ->
    case maps:take(Name, Leases) of
        {{Ref, Origin}, Rest} ->
            true = demonitor(Ref, [flush]),
            State = State0#{leases := Rest},
            case {Loaded, Origin} of
                {none, new} ->
                    maps:update_with(unloaded, fun(Names) -> [Name | Names] end, State);
                {none, _} ->
                    maps:update_with(Origin, fun(Q) -> queue:in_r(Name, Q) end, State);
                _ ->
                    maps:update_with(Loaded, fun(Q) -> queue:in(Name, Q) end, State)
            end;
        error ->
            State0
    end.

-spec held_names() -> [{pid(), atom()}].
held_names() ->
    [
        {Pid, Name}
     || Pid <- processes(),
        {_, #{} = Held} <- [process_info(Pid, {dictionary, ?HELD_KEY})],
        Name <- maps:keys(Held),
        is_managed(Name)
    ].

-spec is_managed(atom()) -> boolean().
is_managed(Module) ->
    case beamtalk_module_name:repl_eval_index(Module) of
        {ok, N} -> N < ?UNMANAGED_BASE;
        error -> false
    end.

-spec index(atom()) -> non_neg_integer().
index(Module) ->
    {ok, N} = beamtalk_module_name:repl_eval_index(Module),
    N.
