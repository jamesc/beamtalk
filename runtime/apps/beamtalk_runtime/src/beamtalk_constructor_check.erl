%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_constructor_check).

%%% **DDD Context:** Object System Context

-moduledoc """
The development check of a constructor (ADR 0167 §4).

A class-side constructor runs in the caller, so what it ties to its process ends with the
caller. In a build that is not optimised, codegen (`constructor_check.rs`) puts `snapshot/0` and
`check/4` around the body of a constructor (`new`, `new:`, `startLink`, `startLink:`), and
around the generated `new` of a `Value` class whose field defaults run code. When the
constructor left a link, a monitor or an ETS table with its process, `check/4` logs a warning
that names the class, the selector and the resource.

`startLink` and `startLink:` are meant to link: the process that they answer may stay linked to
the caller. When a constructor sends another one, a resource is reported once, by the inner one.
So what was reported stays in the process dictionary while the resource exists.

No call to this module is in an optimised build (`beamtalk release`, an escript,
`--optimize`) or in the stdlib. The module itself is part of the runtime everywhere, so a class
from a development build can still be loaded into a release.

## Limits

- `ets_count` is of the whole node. When another process creates a table meanwhile, a table
  that the caller made before, outside a constructor, is reported too; when another process deletes one, a new table
  is missed.
- `links` also grows when another process links to the caller meanwhile.
- A timer is not seen, and nothing is checked when the constructor raises.

`beamtalk_constructor_sweep` tests the constructors of the stdlib and of the example packages
without these limits.
""".

-include_lib("kernel/include/logger.hrl").
-include("beamtalk.hrl").

-export([snapshot/0, check/3, check/4, linked_answer/2, owned_tables/0]).

-export_type([snapshot/0]).

-type tie() :: {link | monitor | table, term()}.

-opaque snapshot() ::
    {Process :: [{links | monitors, list()}], Tables :: non_neg_integer(), Reported :: [tie()]}.

%% The resources that a check in this process has reported.
-define(REPORTED, '$beamtalk_constructor_reported').

-doc "What the calling process is tied to now, for `check/4`.".
-spec snapshot() -> snapshot().
snapshot() ->
    {process_info(self(), [links, monitors]), erlang:system_info(ets_count), reported()}.

-doc """
Warn when the constructor `Selector` of `ClassName`, which has just run in the calling process
and answered `Answer`, left something there that `snapshot/0` did not see.
""".
-spec check(atom(), atom(), snapshot(), term()) -> ok.
check(ClassName, Selector, {ProcessBefore, TablesBefore, ReportedBefore}, Answer) ->
    ProcessNow = process_info(self(), [links, monitors]),
    TablesNow = erlang:system_info(ets_count),
    case new_ties(ProcessBefore, ProcessNow) ++ new_tables(TablesBefore, TablesNow) of
        [] ->
            ok;
        New ->
            Reported = reported(),
            %% What a constructor that this one sent has reported, and every table that any did:
            %% `new_tables/2` names all that the process owns.
            Known = (Reported -- ReportedBefore) ++ [Tie || {table, _} = Tie <- Reported],
            case (New -- Known) -- linked_answer(Selector, Answer) of
                [] ->
                    ok;
                Left ->
                    _ = put(?REPORTED, Left ++ still_there(Reported, ProcessNow)),
                    warn(ClassName, Selector, Left)
            end
    end.

-doc "`check/4` without the answer, for a class that Beamtalk 0.11 compiled.".
-spec check(atom(), atom(), snapshot()) -> ok.
check(ClassName, Selector, Before) ->
    check(ClassName, Selector, Before, nil).

-spec reported() -> [tie()].
reported() ->
    case get(?REPORTED) of
        undefined -> [];
        Reported -> Reported
    end.

%% So the list doesn't grow in a process that lives long.
-spec still_there([tie()], [{atom(), list()}]) -> [tie()].
still_there(Reported, [{links, Links}, {monitors, Monitors}]) ->
    Self = self(),
    lists:filter(
        fun
            ({link, Link}) -> lists:member(Link, Links);
            ({monitor, Monitored}) -> lists:keymember(Monitored, 2, Monitors);
            ({table, {_Name, Table}}) -> ets:info(Table, owner) =:= Self
        end,
        Reported
    ).

-doc """
The link that `Selector` may leave: `startLink` and `startLink:` answer the process that they
link to the caller, as an actor, a supervisor, a pid or a `Result` of one.
""".
-spec linked_answer(atom(), term()) -> [{link, pid()}].
linked_answer(Selector, Answer) when Selector =:= startLink; Selector =:= 'startLink:' ->
    case Answer of
        #{?BT_CLASS_TAG_KEY := 'Result', okValue := Value} -> linked_answer(Selector, Value);
        {ok, Value} -> linked_answer(Selector, Value);
        #beamtalk_object{pid = Pid} when is_pid(Pid) -> [{link, Pid}];
        {beamtalk_supervisor, _ClassName, _Module, Pid} when is_pid(Pid) -> [{link, Pid}];
        Pid when is_pid(Pid) -> [{link, Pid}];
        _ -> []
    end;
linked_answer(_Selector, _Answer) ->
    [].

-doc "The ETS tables that the calling process owns. Looks at every table of the node.".
-spec owned_tables() -> [ets:table()].
owned_tables() ->
    Self = self(),
    [Table || Table <- ets:all(), ets:info(Table, owner) =:= Self].

-spec new_ties([{atom(), list()}], [{atom(), list()}]) -> [tie()].
new_ties(Same, Same) ->
    [];
new_ties([{links, Links0}, {monitors, Monitors0}], [{links, Links}, {monitors, Monitors}]) ->
    [{link, Link} || Link <- Links -- Links0] ++
        [{monitor, Monitored} || {_Type, Monitored} <- Monitors -- Monitors0].

-spec new_tables(non_neg_integer(), non_neg_integer()) -> [tie()].
new_tables(Before, Now) when Now > Before ->
    %% By its id: a named table that is made again after a deletion is another one.
    [{table, {ets:info(Table, name), ets:info(Table, id)}} || Table <- owned_tables()];
new_tables(_Before, _Now) ->
    [].

-spec warn(atom(), atom(), [tie()]) -> ok.
warn(ClassName, Selector, Left) ->
    ?LOG_WARNING(
        "~ts class >> ~ts ran in the calling process ~tp and left there: ~ts. It ends with that "
        "process. Create it in an Actor, which then owns it",
        [ClassName, Selector, self(), lists:join(", ", [describe(Tie) || Tie <- Left])],
        #{
            domain => [beamtalk, runtime],
            class => ClassName,
            selector => Selector,
            left => Left
        }
    ),
    ok.

-spec describe(tie()) -> iolist().
describe({link, Linked}) -> io_lib:format("a link to ~tp", [Linked]);
describe({monitor, Monitored}) -> io_lib:format("a monitor of ~tp", [Monitored]);
describe({table, {Name, Table}}) -> io_lib:format("the ETS table ~tp (~tp)", [Name, Table]).
