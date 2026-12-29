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

A new class whose definition is evaluated is no entry of the ChangeLog, so undoing a question
leaves it. This server remembers which question it was evaluated for (`defined/0`), so that the IDE can
say so. Like the class it is gone when the workspace restarts.
""".

-behaviour(gen_server).

-export([start_link/0, open/3, close/1, current/2, open_turns/0, define/1, defined/0]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

-define(TABLE, ?MODULE).
%% A bag of `{Turn, ClassName}`.
-define(DEFINED, beamtalk_workspace_turns_defined).

-type key() :: binary().
-type turn() :: binary().

-export_type([key/0, turn/0]).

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

-spec init([]) -> {ok, no_state}.
init([]) ->
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    _ = ets:new(?TABLE, [named_table, protected, set, {read_concurrency, true}]),
    _ = ets:new(?DEFINED, [named_table, protected, bag]),
    {ok, no_state}.

handle_call({open, Key, Turn, Owner}, _From, State) ->
    ok = forget(Key),
    true = ets:insert(?TABLE, {Key, Turn, now_ms(), erlang:monitor(process, Owner)}),
    {reply, ok, State};
handle_call({close, Key}, _From, State) ->
    {reply, forget(Key), State};
handle_call({define, Turn, ClassNames}, _From, State) ->
    true = ets:insert(?DEFINED, [{Turn, Name} || Name <- ClassNames]),
    {reply, ok, State}.

handle_cast(_Msg, State) ->
    {noreply, State}.

handle_info({'DOWN', Ref, process, _Owner, _Reason}, State) ->
    true = ets:match_delete(?TABLE, {'_', '_', '_', Ref}),
    {noreply, State};
handle_info(_Info, State) ->
    {noreply, State}.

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
