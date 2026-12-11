%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Object System Context

-module(beamtalk_actor_state).
-moduledoc """
Single owner of the actor-state cell and of every access to it (ADR 0137
§1, §3, §4).

## The cell

While one of an actor's `gen_server` callbacks runs user code, the actor's
state map is installed in the calling process's dictionary under one key (the
*cell*), tagged with the owning actor: `{Owner, Map}` where `Owner` is the
`#beamtalk_object{pid}` the map belongs to. The tag lets `at_home/1` tell
apart the host actor's own state from another actor's state that nested
`super_send/5` or `call_foreign/3` machinery stored in this process (ADR 0137
§2, §5). The cell exists only inside a callback: `install/1` plants it on
entry, `take/0` reads the map back as the callback's new state on a normal
exit, and `uninstall/1` restores whatever was there before (an enclosing
callback's cell, or nothing) on every exit. Between callbacks the
`gen_server` state is the only copy.

## At home and away

A block is *at home* when a callback of its own actor is running in the
current process: `Self#beamtalk_object.pid =:= self()` with the cell
installed *and owned by that same actor*. At home `get/2`, `put/3`, `has/2`
and `clear/2` read and write the cell. Away (another process, a `Timer`,
after the callback returned, or while the cell holds another actor's state
for a nested away `super_send/5`) the 3-arity `get/3` and `has/3` answer from
the creation-time `capture/2` map, and any write raises
`actor_state_unreachable`. Pid equality is the test (not the class name)
because a restarted actor is a new process: a block from the old process is
not at home in the new one.

## Callback contract

A callback returns the cell only on a normal exit; on an exception it returns
(or stops with) the state it was called with. `adapt/1` is the adapter for
code that answers `{reply, R, NewState}` (native methods): it stores
`NewState` in the cell so the callback can `take/0` it. `protect/1` is the
rollback for runtime catchers that continue after an error: it restores the
cell to its value at entry before re-raising. A `^` that reaches its actor
method commits the cell, not the copy the throw carries (`commit/2`, ADR 0146).

## Callee contract (ADR 0156)

A compiled actor instance method is a cell-mode method, always: it stores the
`State` argument it is given to the cell on entry, reads and writes fields in
the cell, and answers `{reply, R, take()}`. The `State` argument is therefore
only the entry value; no compiled code threads a state of its own. Every
runtime path that calls a compiled method (`call_foreign/3`, `super_send/5`,
`beamtalk_dispatch:invoke_resolved/6`) can rely on the answer being the cell.
A module that does not follow the contract declares an older `module_abi` and
the load gate (`beamtalk_module_abi`) refuses it, so no class of the contract
ever inherits from one of the older kind.

## Dependencies

It depends on `beamtalk_error` and `beamtalk_tagged_map`, and on
`beamtalk_dispatch` and `beamtalk_actor` only for `super_send/5` and
`refresh/2`, which call them.
""".

-include("beamtalk.hrl").

-export([
    install/1,
    take/0,
    uninstall/1,
    snapshot/0,
    restore/2,
    installed/0,
    cell_owner/0,
    store/1,
    adapt/1,
    get/2,
    get/3,
    view/2,
    commit/2,
    refresh/2,
    call_foreign/3,
    super_send/5,
    put/3,
    has/2,
    has/3,
    clear/2,
    capture/2,
    protect/1,
    map_cell_entry/2
]).

-export_type([cell/0, capture/0, adapted/0]).

-define(CELL, '$bt_actor_state').

-type cell() :: {pid() | tuple(), map()} | undefined.
-type capture() :: none | map().
-type adapted() :: {reply, term()} | noreply.

%%====================================================================
%% Callback entry points
%%====================================================================

-doc """
Install `State` as the cell, owned by the calling process's actor, and answer
what was there before (`undefined`, or an enclosing callback's cell) for
`uninstall/1`.
""".
-spec install(map()) -> cell().
install(State) when is_map(State) ->
    Old = erlang:get(?CELL),
    erlang:put(?CELL, {self(), State}),
    Old.

-doc """
The cell's current map: the callback's new state on a normal exit. Raises
`actor_state_unreachable` when no cell is installed.
""".
-spec take() -> map().
take() ->
    case erlang:get(?CELL) of
        {_, State} when is_map(State) -> State;
        _ -> raise_no_cell(take)
    end.

-doc """
BT-4666: apply `Fun` to the actor state map a process-dictionary entry holds:
the cell (`{Key, {Owner, Map}}`). Any other entry is answered unchanged. Lets
`beamtalk_actor_redaction`'s crash-report filter redact secret slots in
state still held in the dictionary, without knowing the key or its shape.
""".
-spec map_cell_entry(term(), fun((map()) -> map())) -> term().
map_cell_entry({?CELL, {Owner, State}}, Fun) when is_map(State) ->
    {?CELL, {Owner, Fun(State)}};
map_cell_entry(Entry, _Fun) ->
    Entry.

-doc "Restore the value `install/1` returned: erase the cell, or put the enclosing one back.".
-spec uninstall(cell()) -> ok.
uninstall(undefined) ->
    erlang:erase(?CELL),
    ok;
uninstall({_, _} = Old) ->
    erlang:put(?CELL, Old),
    ok.

-doc """
The cell as it is now (`undefined` outside a callback): the catch boundary of an
`on:do:` inside a block takes one on entry (ADR 0137 §5) and `restore/2`s it when
an error is caught, so the handler sees the state from before the protected region.
""".
-spec snapshot() -> cell().
snapshot() ->
    erlang:get(?CELL).

-doc """
Put the cell back to a `snapshot/0` (an error caught inside a block discards the
writes of its region) — but only at home. Away from home the cell holds another
actor's state (or nothing): an `on:do:` in a block running there must not roll
back writes that are not its own actor's (BT-4122), so it leaves the cell alone.
The handler still sees the right fields: away it reads the block's capture.
""".
-spec restore(#beamtalk_object{}, cell()) -> ok.
restore(Self, Snapshot) ->
    case at_home(Self) of
        {true, _} -> uninstall(Snapshot);
        false -> ok
    end.

-doc "True when a callback's cell is installed in this process.".
-spec installed() -> boolean().
installed() ->
    erlang:get(?CELL) =/= undefined.

-doc """
The actor that owns the installed cell (`undefined` when no cell is
installed). Fast paths that dispatch on the cell's presence (a self-send
while already inside a callback) compare this against the receiver so a cell
holding another actor's state — stored by a nested away `super_send/5` —
never serves as the receiver's own state.
""".
-spec cell_owner() -> pid() | tuple() | undefined.
cell_owner() ->
    case erlang:get(?CELL) of
        {Owner, State} when is_map(State) -> Owner;
        _ -> undefined
    end.

-doc """
Store `State` in the cell, keeping the current owner (the actor whose state
the cell holds); with no cell installed, the calling process's actor becomes
the owner. Generated bracket stores and `call_foreign/3` go through here so a
store made while another actor's state is installed (a nested away
`super_send/5`) keeps that actor's ownership instead of claiming the state
for the host process.
""".
-spec store(map()) -> ok.
store(State) when is_map(State) ->
    Owner =
        case erlang:get(?CELL) of
            {Current, CurrentState} when is_map(CurrentState) -> Current;
            _ -> self()
        end,
    erlang:put(?CELL, {Owner, State}),
    ok.

-doc """
Adapter for code that answers `{reply, R, NewState}` or `{noreply, NewState}`:
a native method, or a compiled one, whose answer is the cell (it ended with
`take/0`), so storing it changes nothing. Stores the state in the cell and
answers the result without it; the callback then returns `take/0`.

There is no clause for an error answer, `{error, Reason, State}`: the cell is
the one home of the fields, so an error never stores its entry state back (the
cell keeps what the callee wrote before it raised; ADR 0156). The caller
raises the error itself.
""".
-spec adapt({reply, term(), map()} | {noreply, map()}) -> adapted().
adapt({reply, Result, NewState}) when is_map(NewState) ->
    store(NewState),
    {reply, Result};
adapt({noreply, NewState}) when is_map(NewState) ->
    store(NewState),
    noreply.

%%====================================================================
%% Access helpers (Self receivers)
%%====================================================================

-doc "Read field `Name` at home; raises `actor_state_unreachable` away.".
-spec get(#beamtalk_object{}, atom()) -> term().
get(Self, Name) ->
    maps:get(Name, home_cell(Self, Name, read), nil).

-doc "Read field `Name`: the cell at home, else the creation-time `Capture` (raises when `none`).".
-spec get(#beamtalk_object{}, atom(), capture()) -> term().
get(Self, Name, Capture) ->
    case at_home(Self) of
        {true, State} -> maps:get(Name, State, nil);
        false -> maps:get(Name, away_capture(Self, Name, Capture), nil)
    end.

-doc """
The state map a block's reads see: the cell at home, else the creation-time
`Capture` (raises `actor_state_unreachable` when `none`).
""".
-spec view(#beamtalk_object{}, capture()) -> map().
view(Self, Capture) ->
    case at_home(Self) of
        {true, State} -> State;
        false -> away_capture(Self, '_', Capture)
    end.

-doc """
ADR 0146: the state an actor method commits when a `^` of its own reaches its
NLR boundary (`{'reply', Value, commit(Self, Carried)}`). The cell is the one
place the actor's fields live, so at home the commit is the cell as it stands:
a cleanup's writes made while the `^` unwound are there, and the throw's own
`__local__` keys are dead at the method boundary, so none is merged back (as
`refresh/2` would). Away (an away `super_send/5` runs the method in another
process, or no callback of this actor is running here) there is no cell of this
actor's, and the commit is `Carried` unchanged, so `super_send/5`'s
illegal-write check still sees what the method answered. Ownership is
`at_home/1`'s; nothing compares two state maps to decide it.
""".
-spec commit(#beamtalk_object{}, term()) -> term().
commit(Self, Carried) ->
    case at_home(Self) of
        {true, Cell} -> Cell;
        false -> Carried
    end.

-doc """
Run a `dispatch/4` exit that is not a compiled Beamtalk method (ADR 0137 §2): a
native method, the inherited `Object`/`ProtoObject`
walk, `doesNotUnderstand:`. The code behind it is Erlang that does not bracket
what it calls, and it may run one of this actor's blocks (a stored block handed to
`perform:withArguments:`) or send back to `self`, which reads and writes the cell.
So `State` is stored to the cell first and `Fun` is applied to `Args`. Always on,
in every build.

What the answer carries is checked against the cell, never reconciled by guesswork:

  * the cell is unchanged since entry: the answer passes through;
  * the fun answers the exact state it was given and the cell changed: nothing in
    the callee advanced its own state, so the cell holds the only writes (a block it
    ran wrote them) and the answer carries the cell's state instead;
  * the fun answers a different state and the cell changed to something else: both
    changed and neither is the other's ancestor, so it raises `actor_state_conflict`
    rather than lose either set of writes (an answer equal to the cell is not a
    conflict: a compiled callee that stored and then threaded the same version).

Invariant (ADR 0156, one home): a compiled callee is a cell-mode method. It
stores the `State` it was given to the cell on entry and answers the cell
(`take/0`) on exit, so a compiled callee's answer always equals the cell and
passes the checks above untouched. Only a native method answers a `NewState`
of its own, so "answer equals entry, cell changed" can only mean a block that
native method ran wrote the field.
""".
-spec call_foreign(map(), fun(), [term()]) -> term().
call_foreign(State, Fun, Args) when is_map(State), is_function(Fun, length(Args)) ->
    store(State),
    reflect_cell(State, apply(Fun, Args)).

-spec reflect_cell(map(), term()) -> term().
reflect_cell(Entry, {reply, Result, Answered}) when is_map(Answered) ->
    {reply, Result, reflect_state(Entry, Answered)};
reflect_cell(Entry, {noreply, Answered}) when is_map(Answered) ->
    {noreply, reflect_state(Entry, Answered)};
reflect_cell(Entry, {error, Reason, Answered}) when is_map(Answered) ->
    {error, Reason, reflect_state(Entry, Answered)};
reflect_cell(_Entry, Answer) ->
    Answer.

-spec reflect_state(map(), map()) -> map().
reflect_state(Entry, Answered) ->
    case erlang:get(?CELL) of
        {_, Cell} when is_map(Cell), Cell =/= Entry, Cell =/= Answered, Answered =:= Entry ->
            Cell;
        {_, Cell} when is_map(Cell), Cell =/= Entry, Cell =/= Answered ->
            raise_conflict(Entry);
        _ ->
            Answered
    end.

-spec raise_conflict(map()) -> no_return().
raise_conflict(Entry) ->
    Class = maps:get(?BT_CLASS_TAG_KEY, Entry, unknown),
    Error0 = beamtalk_error:new(actor_state_conflict, Class),
    Error1 = beamtalk_error:with_message(
        Error0,
        beamtalk_error:chars_to_binary(
            io_lib:format(
                "~ts's state was changed twice by one call: a block it ran wrote a field "
                "and the method also answered a different state",
                [Class]
            )
        )
    ),
    beamtalk_error:raise(
        beamtalk_error:with_hint(
            Error1,
            <<
                "A native method that runs a block must read the block's "
                "writes back from the cell before it answers."
            >>
        )
    ).

-doc """
`Acc` with its fields replaced by the cell, keeping the codegen-internal
`__local__` scratch keys it carries (`beamtalk_actor:strip_local_temps/1` names
them). The state an `ensure:` cleanup of a failed body starts from: the cell
holds the state at entry plus the writes the body made before the error. Away
from home (no cell) `Acc` unchanged.
""".
-spec refresh(#beamtalk_object{}, map()) -> map().
refresh(Self, Acc) ->
    case at_home(Self) of
        {true, Cell} -> cell_over(Cell, Acc);
        false -> Acc
    end.

-doc """
A `super` send from a block: run the superclass method of `Class` for `Selector`
against the cell at home (storing its new state back, answering its value);
away, against the creation-time `Capture`, where a method that changes state
raises `actor_state_unreachable` (a block abroad cannot write the actor).
""".
-spec super_send(#beamtalk_object{}, capture(), atom(), atom(), [term()]) -> term().
super_send(Self, Capture, Class, Selector, Args) ->
    case at_home(Self) of
        {true, State} ->
            %% `super_reply/5` re-raises an `{error, E}` answer, in either shape
            %% (BT-4208, BT-4592).
            {reply, Result, NewState} =
                beamtalk_dispatch:super_reply(Selector, Args, Self, State, Class),
            store(NewState),
            Result;
        false ->
            State = away_capture(Self, Selector, Capture),
            %% The superclass method is a cell-mode method: it stores `State` to
            %% this process's cell on entry and answers the cell on exit. Tag
            %% that cell with the block owner, so a block of the host actor
            %% running inside the call is away (its `at_home/1` sees another
            %% owner's state) and reads its creation-time capture instead of
            %% another actor's fields. The host's own cell is restored
            %% afterwards, whether the call answers, raises or is left by a `^`.
            Saved = snapshot(),
            erlang:put(?CELL, {owner_of(Self), State}),
            try beamtalk_dispatch:super_reply(Selector, Args, Self, State, Class) of
                {reply, Result, State} -> Result;
                {reply, _Result, _Changed} -> raise_unreachable(Self, Selector, write)
            after
                uninstall(Saved)
            end
    end.

-doc "Write field `Name` at home; raises `actor_state_unreachable` away.".
-spec put(#beamtalk_object{}, atom(), term()) -> ok.
put(Self, Name, Value) ->
    State = home_cell(Self, Name, write),
    store(State#{Name => Value}).

-doc "Whether field `Name` is present, at home; raises `actor_state_unreachable` away.".
-spec has(#beamtalk_object{}, atom()) -> boolean().
has(Self, Name) ->
    maps:is_key(Name, home_cell(Self, Name, read)).

-doc "`has/2` with the creation-time `Capture` fallback away from home.".
-spec has(#beamtalk_object{}, atom(), capture()) -> boolean().
has(Self, Name, Capture) ->
    case at_home(Self) of
        {true, State} -> maps:is_key(Name, State);
        false -> maps:is_key(Name, away_capture(Self, Name, Capture))
    end.

-doc "Remove field `Name` at home; raises `actor_state_unreachable` away.".
-spec clear(#beamtalk_object{}, atom()) -> ok.
clear(Self, Name) ->
    State = home_cell(Self, Name, write),
    store(maps:remove(Name, State)).

-doc """
The map a block literal binds at creation: the cell at home, else `Outer` (the
enclosing block's own capture, `none` when there is none).
""".
-spec capture(#beamtalk_object{}, capture()) -> capture().
capture(Self, Outer) ->
    case at_home(Self) of
        {true, State} -> State;
        false -> Outer
    end.

%%====================================================================
%% Rollback
%%====================================================================

-doc """
Run `Fun`; on any exception other than a `^` non-local-return throw
(`?IS_NLR`) restore the cell to its value at entry and re-raise. Like `restore/2`
it rolls back only a cell this process's own actor owns (BT-4122): with no cell
installed, or another actor's state installed (a block run away from home), the
cell is left alone.
""".
-spec protect(fun(() -> T)) -> T when T :: term().
protect(Fun) ->
    Snap = erlang:get(?CELL),
    try
        Fun()
    catch
        throw:Nlr:Stack when ?IS_NLR(Nlr) ->
            erlang:raise(throw, Nlr, Stack);
        Class:Reason:Stack ->
            case Snap of
                {Owner, _} when Owner =:= self() -> uninstall(Snap);
                _ -> ok
            end,
            erlang:raise(Class, Reason, Stack)
    end.

%%====================================================================
%% Internal
%%====================================================================

-spec at_home(#beamtalk_object{}) -> {true, map()} | false.
at_home(#beamtalk_object{pid = Pid}) when Pid =:= self() ->
    case erlang:get(?CELL) of
        {Owner, State} when is_map(State), Owner =:= Pid -> {true, State};
        _ -> false
    end;
at_home(#beamtalk_object{}) ->
    false.

-spec cell_over(map(), map()) -> map().
cell_over(Cell, Acc) ->
    Fields = beamtalk_actor:strip_local_temps(Acc),
    maps:merge(Cell, maps:without(maps:keys(Fields), Acc)).

-spec owner_of(#beamtalk_object{}) -> pid() | tuple().
owner_of(#beamtalk_object{pid = Pid}) -> Pid.

-spec home_cell(#beamtalk_object{}, atom(), read | write) -> map().
home_cell(Self, Name, Mode) ->
    case at_home(Self) of
        {true, State} -> State;
        false -> raise_unreachable(Self, Name, Mode)
    end.

-spec away_capture(#beamtalk_object{}, atom(), capture()) -> map().
away_capture(_Self, _Name, Capture) when is_map(Capture) -> Capture;
away_capture(Self, Name, none) -> raise_unreachable(Self, Name, read).

-spec raise_unreachable(#beamtalk_object{}, atom(), read | write) -> no_return().
raise_unreachable(#beamtalk_object{class = Class}, Name, Mode) ->
    Verb =
        case Mode of
            read -> "read";
            write -> "written"
        end,
    Message = beamtalk_error:chars_to_binary(
        io_lib:format("~ts's state field ~ts cannot be ~ts from this process", [Class, Name, Verb])
    ),
    Hint = beamtalk_error:chars_to_binary(
        io_lib:format(
            "A block that accesses ~ts's state ran outside ~ts's own process (it was sent "
            "to another actor, a Timer or a Future, or run after the method returned). "
            "A block can read ~ts's fields anywhere, as the values they had when the block "
            "was made, but can only write them inside ~ts's own methods: send ~ts a message "
            "instead.",
            [Class, Class, Class, Class, Class]
        )
    ),
    Error0 = beamtalk_error:new(actor_state_unreachable, Class),
    Error1 = beamtalk_error:with_message(Error0, Message),
    Error2 = beamtalk_error:with_details(Error1, #{field => Name}),
    beamtalk_error:raise(beamtalk_error:with_hint(Error2, Hint)).

-spec raise_no_cell(atom()) -> no_return().
raise_no_cell(Operation) ->
    Error0 = beamtalk_error:new(actor_state_unreachable, unknown, Operation),
    Error1 = beamtalk_error:with_message(
        Error0, <<"no actor callback is running in this process, so there is no actor state">>
    ),
    beamtalk_error:raise(Error1).
