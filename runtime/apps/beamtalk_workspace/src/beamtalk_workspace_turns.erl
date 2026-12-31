%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_turns).

%%% **DDD Context:** Workspace Context

-moduledoc """
Which question a hosted agent works on now (ADR 0169 Decision 4).

The IDE gives each program it starts for its agent a key, which `beamtalk-mcp` sends when it
connects (`turns` in `auth`), and tells the workspace with `open/3` which question the agent
works on before it sends that question, and with `close/1` that it is answered. A request on
such a connection is made for the question that is open when it arrives, and so are the edits
it makes, also later and in processes that it starts (`beamtalk_refactor_support:in_turn/2`).

It is right or it says nothing (`current/2`). A connection without a key has no question, nor
has a request that comes between two questions. One tool call can send several requests, and go
on after its question has ended. So a request says when its call began, and has no question
when that was before this one was opened. Both times are the machine's: a hosted agent runs
on the workspace's.

The question ends with the process that opened it, so an IDE that is gone leaves none open. A
restart of this server forgets all of them.

The IDE does it with the operation `agent-turn`. That one is `admin`, which no agent has, and takes a
process, which only a client over distribution can send. So a connection can't name a question
for itself. That is no protection: code that an agent evaluates can call these functions.

**Permits (Amendment 6).** The agent's connections may not save. When the person allowed one save,
the IDE puts down here what they allowed (`permit/4`, the operation `agent-permit`, `admin` too), and
the agent's tool has it carried out with `use-permit`, which takes it (`use_permit/1`). So what
happens is what stands here, and nothing that the agent sends. A permit is for one use, belongs to
the question that is open, ends with it, and after a minute. Until then there is no second one of its
kind: `use_permit/1` couldn't tell them apart.

A new class whose definition is evaluated is no entry of the ChangeLog, so undoing a question
leaves it. This server remembers which question it was evaluated for (`defined/0`), so that the IDE can
say so. Like the class it is gone when the workspace restarts.
""".

-behaviour(gen_server).

-export([start_link/0, open/3, close/1, current/2, open_turns/0, define/1, defined/0]).
-export([permit/4, use_permit/1]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

-define(TABLE, ?MODULE).
%% A bag of `{Turn, ClassName}`.
-define(DEFINED, beamtalk_workspace_turns_defined).

-type key() :: binary().
-type turn() :: binary().
%% What is permitted. Only the module that carries it out knows more about it.
-type operation() :: term().
-type permits() :: #{{turn(), Kind :: atom()} => {operation(), UsableUntil :: integer()}}.

-export_type([key/0, turn/0]).

-define(PERMIT_MS, 60_000).

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc """
From now on the connections with `Key` work on `Turn`, until another one is opened, `close/1`,
or the end of `Owner`.
""".
-spec open(key(), turn(), pid()) -> ok.
open(Key, Turn, Owner) when
    is_binary(Key), Key =/= <<>>, is_binary(Turn), Turn =/= <<>>, is_pid(Owner)
->
    gen_server:call(?MODULE, {open, Key, Turn, Owner}).

-doc "The questions that an agent works on now, of whichever IDE.".
-spec open_turns() -> [turn()].
open_turns() ->
    try
        ets:select(?TABLE, [{{'_', '$1', '_', '_'}, [], ['$1']}])
    catch
        error:badarg -> []
    end.

-doc "The connections with `Key` work on no question.".
-spec close(key()) -> ok.
close(Key) when is_binary(Key) ->
    gen_server:call(?MODULE, {close, Key}).

-doc """
The question that a request which arrives now is made for, if that is certain. `Began` is when
the tool call that sent it began, in milliseconds of the machine's clock, as the client says.
""".
-spec current(key() | undefined, term()) -> turn() | undefined.
current(Key, Began) when is_binary(Key), is_integer(Began) ->
    try ets:lookup(?TABLE, Key) of
        [{_, Turn, OpenedAt, _}] when Began >= OpenedAt -> Turn;
        _ -> undefined
    catch
        error:badarg -> undefined
    end;
current(_Key, _Began) ->
    undefined.

-doc """
Allow the agent of `Key` to have `Operation` carried out once, while it works on `Turn`. `closed` if
it doesn't any more, and `unused` if another permit of this kind is.
""".
-spec permit(key(), turn(), atom(), operation()) -> ok | {error, closed | unused}.
permit(Key, Turn, Kind, Operation) when is_binary(Key), is_binary(Turn), is_atom(Kind) ->
    gen_server:call(?MODULE, {permit, Key, Turn, Kind, Operation}).

-doc "Take the permit of this kind that the question of this request has.".
-spec use_permit(atom()) -> {ok, operation()} | none.
use_permit(Kind) when is_atom(Kind) ->
    case beamtalk_refactor_support:turn() of
        undefined -> none;
        Turn -> gen_server:call(?MODULE, {use_permit, Turn, Kind})
    end.

-doc "The caller defined these classes, and no entry says so. Kept if it did so for a question.".
-spec define([binary()]) -> ok.
define(ClassNames) ->
    case beamtalk_refactor_support:turn() of
        undefined ->
            ok;
        Turn ->
            try
                gen_server:call(?MODULE, {define, Turn, ClassNames})
            catch
                %% The class is there all the same.
                exit:_ -> ok
            end
    end.

-doc """
The classes that were defined for each question without an entry. One that has a file since, or
is gone, is left out.
""".
-spec defined() -> #{turn() => [binary()]}.
defined() ->
    try
        maps:groups_from_list(
            fun({Turn, _Name}) -> Turn end,
            fun({_Turn, Name}) -> Name end,
            [Defined || {_Turn, Name} = Defined <- ets:tab2list(?DEFINED), only_evaluated(Name)]
        )
    catch
        error:badarg -> #{}
    end.

-spec only_evaluated(binary()) -> boolean().
only_evaluated(Name) ->
    case beamtalk_repl_errors:safe_to_existing_atom(Name) of
        {ok, Class} ->
            beamtalk_class_registry:class_exists(Class) andalso
                beamtalk_repl_loader_changelog_entries:class_source_file(Name) =:= nil;
        {error, _} ->
            false
    end.

-spec init([]) -> {ok, permits()}.
init([]) ->
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    _ = ets:new(?TABLE, [named_table, protected, set, {read_concurrency, true}]),
    _ = ets:new(?DEFINED, [named_table, protected, bag]),
    {ok, #{}}.

handle_call({open, Key, Turn, Owner}, _From, Permits) ->
    ok = forget(Key),
    true = ets:insert(?TABLE, {Key, Turn, now_ms(), erlang:monitor(process, Owner)}),
    {reply, ok, of_open(Permits)};
handle_call({close, Key}, _From, Permits) ->
    ok = forget(Key),
    {reply, ok, of_open(Permits)};
handle_call({permit, Key, Turn, Kind, Operation}, _From, Permits) ->
    case ets:lookup(?TABLE, Key) of
        [{_, Turn, _, _}] ->
            Now = erlang:monotonic_time(millisecond),
            case Permits of
                #{{Turn, Kind} := {_, Until}} when Now < Until ->
                    {reply, {error, unused}, Permits};
                _ ->
                    {reply, ok, Permits#{{Turn, Kind} => {Operation, Now + ?PERMIT_MS}}}
            end;
        _ ->
            {reply, {error, closed}, Permits}
    end;
handle_call({use_permit, Turn, Kind}, _From, Permits) ->
    case maps:take({Turn, Kind}, Permits) of
        {{Operation, Until}, Rest} ->
            Reply =
                case erlang:monotonic_time(millisecond) < Until of
                    true -> {ok, Operation};
                    false -> none
                end,
            {reply, Reply, Rest};
        error ->
            {reply, none, Permits}
    end;
handle_call({define, Turn, ClassNames}, _From, Permits) ->
    true = ets:insert(?DEFINED, [{Turn, Name} || Name <- ClassNames]),
    {reply, ok, Permits}.

handle_cast(_Msg, Permits) ->
    {noreply, Permits}.

handle_info({'DOWN', Ref, process, _Owner, _Reason}, Permits) ->
    true = ets:match_delete(?TABLE, {'_', '_', '_', Ref}),
    {noreply, of_open(Permits)};
handle_info(_Info, Permits) ->
    {noreply, Permits}.

%% The permits of questions that are open.
-spec of_open(permits()) -> permits().
of_open(Permits) ->
    Open = open_turns(),
    maps:filter(fun({Turn, _Kind}, _) -> lists:member(Turn, Open) end, Permits).

-spec forget(key()) -> ok.
forget(Key) ->
    case ets:take(?TABLE, Key) of
        [{_, _, _, Ref}] ->
            _ = erlang:demonitor(Ref, [flush]),
            ok;
        [] ->
            ok
    end.

%% The clock that other programs on this machine read, not the node's own.
-spec now_ms() -> integer().
now_ms() ->
    os:system_time(millisecond).
