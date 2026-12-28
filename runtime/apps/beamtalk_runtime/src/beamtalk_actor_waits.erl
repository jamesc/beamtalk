%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_actor_waits).

%%% **DDD Context:** Actor System Context

-moduledoc """
What an actor waits for, and the messages that arrive for it (ADR 0172 §7).

`(self after: 500) look: x` sends a message to the actor itself, later. The
actor keeps a table of such messages in its process dictionary, next to the
steps of `continueWith:`:

| What is sent | Entry |
|---|---|
| `{'$bt_later', Ref, Selector}`, by `erlang:send_after/3` | `Ref => {Selector, Args}` |

The message names a selector and holds no code, no arguments and no trace
context. So it can wait through any number of reloads and state migrations,
and the arguments never leave the process.

- **It arrives** in the actor's `handle_info/2`, which asks `intercept/3` (a
  `Server`) or `arrived/2` (any other actor, through
  `beamtalk_actor:handle_info/2`). The entry is taken out and the class's own
  `handle_cast/2` is called: the method runs exactly as for a cast. The call
  names the module, so it is the newest version of the class that runs.
- **It was cancelled**: `cancel/1` takes the entry out, so cancelling is final
  also for a message that is in the mailbox already. A message without an entry
  is dropped.

An actor that never uses this has no table and pays nothing.

The table is in the process dictionary, which `beamtalk_actor_redaction` shows
in a crash report with the arguments of secret selectors redacted. The raw
dictionary (`sys:get_status/1`, `process_info/2`) shows them.
""".

-include("beamtalk.hrl").

-export([later/3, cancel/1, is_waiting/1]).
-export([selectors/1, without_method/2]).
-export([arrived/2, intercept/3, arriving/0]).

%% Set while the method of such a message runs.
-define(ARRIVING_KEY, '$bt_arriving').

%% A message to come: the entry's key, the selector and its arguments.
-type table() :: #{reference() => {Selector :: atom(), Args :: list()}}.
-export_type([table/0]).

-doc """
The selectors of the messages to come, sorted and each once, from another process's dictionary.
""".
-spec selectors([term()]) -> [atom()].
selectors(ProcDict) ->
    case lists:keyfind(?BT_WAITED_SELECTORS_KEY, 1, ProcDict) of
        {_, Counts} -> selectors_of(Counts);
        false -> []
    end.

-doc """
The actors of `Pids`, all of class `ClassName`, that wait for a message which the
class has no method for, each with those selectors. For a reload that removed the
method: the message will only be logged. None, if the class has a
`doesNotUnderstand:args:` of its own that gets it: an actor's dispatch runs no
inherited one. Reads one entry of each actor's dictionary, and asks no actor.
""".
-spec without_method(beamtalk_object_class:class_name(), [pid()]) -> [{pid(), [atom(), ...]}].
without_method(ClassName, Pids) ->
    Waiting = [
        {Pid, Missing}
     || Pid <- Pids,
        {ok, Counts} <- [beamtalk_process_dictionary:read(Pid, ?BT_WAITED_SELECTORS_KEY)],
        Missing <- [
            [
                Selector
             || Selector <- selectors_of(Counts),
                not beamtalk_dispatch:responds_to(Selector, ClassName)
            ]
        ],
        Missing =/= []
    ],
    case
        Waiting =/= [] andalso
            beamtalk_object_class:has_method_local(ClassName, 'doesNotUnderstand:args:')
    of
        true -> [];
        false -> Waiting
    end.

-spec selectors_of(#{atom() => pos_integer()}) -> [atom()].
selectors_of(Counts) -> lists:sort(maps:keys(Counts)).

-doc """
Send `Selector` with `Args` to the calling actor in `Ms` milliseconds. Answers
the entry's key, for `cancel/1`, and the Erlang timer. The caller has checked
that it runs in the actor (`beamtalk_timer:later/4`).
""".
-spec later(non_neg_integer(), atom(), list()) -> {reference(), TRef :: reference()}.
later(Ms, Selector, Args) ->
    Ref = make_ref(),
    TRef = erlang:send_after(Ms, self(), {?BT_LATER_TAG, Ref, Selector}),
    _ = put(?BT_WAITS_KEY, (table())#{Ref => {Selector, Args}}),
    _ = put(?BT_WAITED_SELECTORS_KEY, maps:update_with(Selector, fun(N) -> N + 1 end, 1, waited())),
    {Ref, TRef}.

-doc """
Take the entry `Ref` out, so that its message has no effect any more. `false`
if there was none: the message has come, or was cancelled before.
""".
-spec cancel(reference()) -> boolean().
cancel(Ref) ->
    take(Ref) =/= none.

-doc "Whether the message of the entry `Ref` is still to come.".
-spec is_waiting(reference()) -> boolean().
is_waiting(Ref) ->
    is_map_key(Ref, table()).

-doc """
What a `Server`'s `handle_info/2` asks first: the result of a message that this
module sent, or else what `beamtalk_actor_chain:linked_exit/3` answers.
""".
-spec intercept(term(), map(), beamtalk_object_class:class_name()) ->
    {noreply, map()}
    | {noreply, map(), term()}
    | {stop, term(), map()}
    | {hook, term(), term()}
    | pass.
intercept({?BT_LATER_TAG, Ref, _Selector}, State, _Class) when is_reference(Ref) ->
    arrived(Ref, State);
intercept(Msg, State, Class) ->
    beamtalk_actor_chain:linked_exit(Msg, State, Class).

-doc """
The message of the entry `Ref` is here: run its method as for a cast, in the
newest version of the actor's class. Dropped if it was cancelled.
""".
-spec arrived(reference(), map()) ->
    {noreply, map()} | {noreply, map(), term()} | {stop, term(), map()}.
arrived(Ref, #{?BT_CLASS_MOD_KEY := Module} = State) ->
    case take(Ref) of
        {Selector, Args} ->
            %% The empty context: a timer carries neither the trace nor the
            %% session author of the message that set it. One that sets itself
            %% again would carry them for ever.
            _ = put(?ARRIVING_KEY, later),
            Result = Module:handle_cast({cast, Selector, Args, #{}}, State),
            _ = erase(?ARRIVING_KEY),
            Result;
        none ->
            {noreply, State}
    end.

-doc "What sent the message that the calling actor handles: `later`, or a `cast`.".
-spec arriving() -> later | cast.
arriving() ->
    case get(?ARRIVING_KEY) of
        undefined -> cast;
        Source -> Source
    end.

-spec take(reference()) -> {atom(), list()} | none.
take(Ref) ->
    case maps:take(Ref, table()) of
        {Entry, Rest} when map_size(Rest) =:= 0 ->
            _ = erase(?BT_WAITS_KEY),
            _ = erase(?BT_WAITED_SELECTORS_KEY),
            Entry;
        {{Selector, _Args} = Entry, Rest} ->
            _ = put(?BT_WAITS_KEY, Rest),
            Counts =
                case waited() of
                    #{Selector := 1} = Counts0 -> maps:remove(Selector, Counts0);
                    #{Selector := N} = Counts0 -> Counts0#{Selector := N - 1}
                end,
            _ = put(?BT_WAITED_SELECTORS_KEY, Counts),
            Entry;
        error ->
            none
    end.

-spec table() -> table().
table() ->
    case get(?BT_WAITS_KEY) of
        undefined -> #{};
        Table -> Table
    end.

-spec waited() -> #{atom() => pos_integer()}.
waited() ->
    case get(?BT_WAITED_SELECTORS_KEY) of
        undefined -> #{};
        Counts -> Counts
    end.
