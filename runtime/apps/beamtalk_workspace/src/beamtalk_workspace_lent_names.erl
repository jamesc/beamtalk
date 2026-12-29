%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_lent_names).

%%% **DDD Context:** Workspace Context

-moduledoc """
The objects that the IDE lends to its agent, by name (ADR 0169, BT-7371).

The person points at a live object in the Inspector, and the agent, whose session is
another one, gets a name for it: `asked_` and 12 random letters and digits, made by
the IDE (`beamtalk_repl_ops:lend/2`). Code that is evaluated in any session of this
workspace can use the name: `beamtalk_workspace_interface_primitives:resolve_name/2`
asks here for a name of this form.

Lent names are not `bind:as:` names, on purpose:

  - **They are listed nowhere.** `Workspace bindings`, a session's names and the
    completion don't have them. The table is private to this process, so that a
    name has to be known to be used.
  - **Nobody else can give one a meaning.** This process is asked before the
    `bind:as:` names, and it refuses a name that is lent already.
  - **They go by themselves.** Each belongs to an owner, a process of the IDE that ends
    with a conversation, if not before. It is monitored, so its names are gone when the
    conversation is, and also after a crash of the IDE or a lost connection.

An owner has at most `?MAX_NAMES`; the oldest goes first. A value is copied into the
table, and again for each use. The IDE lends no big ones (`BtAttach.Agent.Lent`), and one
that would grow by being copied is refused here (`beamtalk_eval_limits`). An actor is only referred to, and
can end while its name is lent.

A name that was taken back is never given again, and resolves to an error that says
what happened (`gone_error/1`).

This process runs in workspace mode only. Without it every lent name is gone.
""".

-behaviour(gen_server).

-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-export([start_link/0, lend/2, lookup/1, mentioned/1, gone_error/1, busy_error/1]).
-export([init/1, handle_call/3, handle_cast/2, handle_info/2]).

%% More than what the IDE lends at most has (`BtAttach.Agent.Lent`): past it a part of a
%% value would be replaced as if it was secret.
-define(MAX_NODES, 20_000_000).
-define(MAX_NAMES, 20).
-define(CALL_TIMEOUT_MS, 5000).
-define(NAME, "asked_[a-z0-9]{12}").

-type names() :: [Newest :: atom()].
-type state() :: #{table := ets:table(), owners := #{pid() => names()}}.

-spec start_link() -> {ok, pid()} | {error, term()}.
start_link() ->
    gen_server:start_link({local, ?MODULE}, ?MODULE, [], []).

-doc """
Lend each value under its name for as long as `Owner` lives: all of them or, with an
error, none. To lend a name again to its own owner gives it the new value.

The secret fields of a value, and of the values in it, are replaced before
(`beamtalk_value_redaction`), and what is nothing but such a field is refused: the page
that the person pointed at doesn't show them either. An actor is lent as it is, and
answers its messages.
""".
-spec lend(pid(), [{binary(), term()}]) -> ok | {error, #beamtalk_error{}}.
lend(Owner, Given) when is_pid(Owner), is_list(Given), length(Given) =< ?MAX_NAMES ->
    Lent = [{Name, without_secrets(Value)} || {Name, Value} <- Given],
    maybe
        true ?=
            lists:all(fun({Name, _Value}) -> is_lent_name(Name) end, Lent) orelse
            refused(<<"This is no name for a lent object">>),
        false ?=
            lists:any(fun({_Name, Value}) -> Value =:= ?BT_REDACTED end, Lent) andalso
            refused(<<"This is a secret field">>),
        ok ?= beamtalk_eval_limits:try_copies(Lent),
        case call({lend, Owner, [{binary_to_atom(Name), Value} || {Name, Value} <- Lent]}) of
            ok -> ok;
            taken -> refused(<<"This name is lent already">>);
            busy -> refused(<<"The workspace is busy">>);
            not_running -> refused(<<"This workspace can't lend objects">>)
        end
    end.

-spec without_secrets(term()) -> term().
without_secrets(Value) ->
    beamtalk_value_redaction:redact(Value, ?MAX_NODES).

-doc """
The object that is lent under `Name`. `gone` for a name of this form that isn't lent
(any more), `busy` if there was no answer in time, and `error` for any other name.
""".
-spec lookup(atom()) -> {ok, term()} | gone | busy | error.
lookup(Name) ->
    case is_lent_name(atom_to_binary(Name)) of
        true ->
            case call({lookup, Name}) of
                {ok, _} = Found -> Found;
                busy -> busy;
                _ -> gone
            end;
        false ->
            error
    end.

-doc """
The names of this form in a source text, lent or not. The compiler has to know them as
variables, so that one that is gone gives the error that says so.
""".
-spec mentioned(binary()) -> [binary()].
mentioned(Source) ->
    case re:run(Source, "\\b" ?NAME "\\b", [global, {capture, first, binary}]) of
        {match, Found} -> lists:usort(lists:append(Found));
        nomatch -> []
    end.

-doc "The error for a name of this form that isn't lent.".
-spec gone_error(atom()) -> #beamtalk_error{}.
gone_error(Name) ->
    beamtalk_repl_errors:make(
        undefined_variable,
        'REPL',
        <<
            (atom_to_binary(Name))/binary,
            " is gone: the IDE lent this object and has taken it back"
        >>,
        <<
            "It was lent for one conversation, and the oldest of more than ",
            (integer_to_binary(?MAX_NAMES))/binary,
            " go first. The person can point at the object again with \"Ask about this\"."
        >>
    ).

-doc "The error for a name of this form when the process that has them doesn't answer.".
-spec busy_error(atom()) -> #beamtalk_error{}.
busy_error(Name) ->
    beamtalk_repl_errors:make(
        timeout,
        'REPL',
        <<(atom_to_binary(Name))/binary, " could not be read in time. Try again">>
    ).

-spec is_lent_name(binary()) -> boolean().
is_lent_name(Name) ->
    re:run(Name, "\\A" ?NAME "\\z", [{capture, none}]) =:= match.

-spec refused(binary()) -> {error, #beamtalk_error{}}.
refused(Message) ->
    {error, beamtalk_repl_errors:make(not_lent, 'REPL', Message)}.

-spec call(term()) -> term().
call(Request) ->
    try
        gen_server:call(?MODULE, Request, ?CALL_TIMEOUT_MS)
    catch
        %% Without the arguments of the call, which hold the value.
        exit:{timeout, _} -> busy;
        exit:_ -> not_running
    end.

%%% gen_server callbacks

-doc false.
-spec init([]) -> {ok, state()}.
init([]) ->
    logger:set_process_metadata(#{domain => [beamtalk, runtime]}),
    %% The values are in the table and not in the state, which reports of a crash show.
    {ok, #{table => ets:new(?MODULE, [set, private]), owners => #{}}}.

-doc false.
handle_call({lend, Owner, Lent}, _From, #{table := Table, owners := Owners} = State) ->
    Own = maps:get(Owner, Owners, []),
    Names = [Name || {Name, _Value} <- Lent],
    case [Name || Name <- Names, not lists:member(Name, Own), ets:member(Table, Name)] of
        [] ->
            %% One that has ended already sends its `DOWN` at once.
            is_map_key(Owner, Owners) orelse erlang:monitor(process, Owner),
            true = ets:insert(Table, Lent),
            {Kept, Old} = keep(lists:reverse(Names) ++ (Own -- Names)),
            take_back(Table, Old),
            {reply, ok, State#{owners := Owners#{Owner => Kept}}};
        _ ->
            {reply, taken, State}
    end;
handle_call({lookup, Name}, _From, #{table := Table} = State) ->
    case ets:lookup(Table, Name) of
        [{Name, Value}] -> {reply, {ok, Value}, State};
        [] -> {reply, gone, State}
    end;
handle_call(_Request, _From, State) ->
    {reply, {error, unknown_request}, State}.

-doc false.
handle_cast(_Message, State) ->
    {noreply, State}.

-doc false.
handle_info({'DOWN', _Ref, process, Owner, _Reason}, #{table := Table, owners := Owners} = State) ->
    take_back(Table, maps:get(Owner, Owners, [])),
    {noreply, State#{owners := maps:remove(Owner, Owners)}};
handle_info(_Message, State) ->
    {noreply, State}.

-spec keep(names()) -> {names(), names()}.
keep(Names) when length(Names) > ?MAX_NAMES -> lists:split(?MAX_NAMES, Names);
keep(Names) -> {Names, []}.

-spec take_back(ets:table(), names()) -> ok.
take_back(Table, Names) ->
    lists:foreach(fun(Name) -> ets:delete(Table, Name) end, Names).
