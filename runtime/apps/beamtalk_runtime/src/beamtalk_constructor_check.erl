%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_constructor_check).

%%% **DDD Context:** Object System Context

-moduledoc """
The development check of a constructor that runs in the caller (ADR 0167 §4).

The compiler lets a class-side constructor run in the caller only when its allow-list proves
that the constructor creates nothing tied to the process that runs it. The list can be wrong.
In a build that is not optimised, codegen (`constructor_check.rs`) puts `snapshot/0` and
`check/3` around the body of such a constructor, and around the generated `new` of a `Value`
class whose field defaults run code. When the constructor left a link, a monitor or an ETS
table with its process, `check/3` logs a warning that names the class, the selector and the
resource.

No call to this module is in an optimised build (`beamtalk release`, an escript,
`--optimize`) or in the stdlib. The module itself is part of the runtime everywhere, so a class
from a development build can still be loaded into a release.

## Limits

- `ets_count` is of the whole node. When another process creates a table meanwhile, a table
  that the caller owned before is reported too; when another process deletes one, a new table
  is missed.
- `links` also grows when another process links to the caller meanwhile.
- A timer is not seen, and nothing is checked when the constructor raises.

`beamtalk_constructor_sweep` tests the constructors of the stdlib and of the example packages
without these limits.
""".

-include_lib("kernel/include/logger.hrl").

-export([snapshot/0, check/3]).

-export_type([snapshot/0]).

-opaque snapshot() :: {Process :: [{links | monitors, list()}], Tables :: non_neg_integer()}.

-doc "What the calling process is tied to now, for `check/3`.".
-spec snapshot() -> snapshot().
snapshot() ->
    {process_info(self(), [links, monitors]), erlang:system_info(ets_count)}.

-doc """
Warn when the constructor `Selector` of `ClassName`, which has just run in the calling process,
left something there that `snapshot/0` did not see. In a constructor owner that is what the
owner is for (`beamtalk_constructor_owner`), so it is not reported.
""".
-spec check(atom(), atom(), snapshot()) -> ok.
check(ClassName, Selector, {ProcessBefore, TablesBefore}) ->
    ProcessNow = process_info(self(), [links, monitors]),
    TablesNow = erlang:system_info(ets_count),
    case new_ties(ProcessBefore, ProcessNow) ++ new_tables(TablesBefore, TablesNow) of
        [] ->
            ok;
        Left ->
            case beamtalk_constructor_owner:is_owner() of
                true -> ok;
                false -> warn(ClassName, Selector, Left)
            end
    end.

-spec new_ties([{atom(), list()}], [{atom(), list()}]) -> [{atom(), term()}].
new_ties(Same, Same) ->
    [];
new_ties([{links, Links0}, {monitors, Monitors0}], [{links, Links}, {monitors, Monitors}]) ->
    [{link, Link} || Link <- Links -- Links0] ++
        [{monitor, Monitored} || {_Type, Monitored} <- Monitors -- Monitors0].

-spec new_tables(non_neg_integer(), non_neg_integer()) -> [{table, term()}].
new_tables(Before, Now) when Now > Before ->
    [{table, {ets:info(Table, name), Table}} || Table <- beamtalk_constructor_owner:owned_tables()];
new_tables(_Before, _Now) ->
    [].

-spec warn(atom(), atom(), [{atom(), term()}]) -> ok.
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

-spec describe({atom(), term()}) -> iolist().
describe({link, Linked}) -> io_lib:format("a link to ~tp", [Linked]);
describe({monitor, Monitored}) -> io_lib:format("a monitor of ~tp", [Monitored]);
describe({table, {Name, Table}}) -> io_lib:format("the ETS table ~tp (~tp)", [Name, Table]).
