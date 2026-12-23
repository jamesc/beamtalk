%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_late_spawn).

%%% **DDD Context:** Runtime Context — shared leaf

-moduledoc """
Helper processes for long-lived servers when the node is at its process limit (BT-6917).

`spawn` raises `system_limit` in the process that calls it. In a `gen_server` callback that
ends the server, its restart needs a process too, and so a supervisor can give up over work
that could have waited. A server that hands work to a helper process therefore says what
happens when there is no room:

- `attempt/1` answers `system_limit` instead of raising it, for a caller that then does the
  work itself, refuses the request (`no_room_error/2`) or keeps the work in its own state.
- `attempt_or_later/3` puts the work off: the calling process gets `Msg` after
  `?RETRY_MS`, and its handler for `Msg` calls `attempt_or_later/3` again, with
  `again`. Nothing is lost while the server lives.

`Msg` waits for as long as the node is full, so make it data, never a fun of the server's
module: a process that holds a fun of a module's old code is killed when that code is purged,
and hot loading would end the server.
""".

-include("beamtalk.hrl").
-include_lib("kernel/include/logger.hrl").

-export([attempt/1, attempt_or_later/3, later/2, no_room_error/2]).

-export_type([turn/0]).

%% `first`, or `again` for a try that `Msg` started. Only the first is logged.
-type turn() :: first | again.

-define(RETRY_MS, 100).

-doc "`{ok, Spawn()}`, or `system_limit` if the node has no room for the process `Spawn` starts.".
-spec attempt(fun(() -> T)) -> {ok, T} | system_limit.
attempt(Spawn) ->
    try
        {ok, Spawn()}
    catch
        error:system_limit -> system_limit
    end.

-doc "`attempt/1`; without room, the calling process gets `Msg` later, to try again.".
-spec attempt_or_later(turn(), fun(() -> T), term()) -> {ok, T} | later.
attempt_or_later(Try, Spawn, Msg) ->
    case attempt(Spawn) of
        {ok, _} = Started ->
            Started;
        system_limit ->
            ok = later(Try, Msg),
            later
    end.

-doc "Send the calling process `Msg` later, to try again.".
-spec later(turn(), term()) -> ok.
later(Try, Msg) ->
    case Try of
        first ->
            ?LOG_WARNING("Process limit reached: work of a runtime process is put off", #{
                work => work(Msg), domain => [beamtalk, runtime]
            });
        again ->
            ok
    end,
    _ = erlang:send_after(?RETRY_MS, self(), Msg),
    ok.

%% The message's tag only: the rest can hold user values.
-spec work(term()) -> term().
work(Msg) when is_tuple(Msg), tuple_size(Msg) > 0 -> element(1, Msg);
work(Msg) when is_atom(Msg) -> Msg;
work(_Msg) -> unknown.

-doc "The error for a request that needs a process the node has no room for.".
-spec no_room_error(atom(), atom()) -> #beamtalk_error{}.
no_room_error(Class, Selector) ->
    beamtalk_error:with_details(
        beamtalk_error:with_hint(
            beamtalk_error:with_message(
                beamtalk_error:new(resource_error, Class, Selector),
                <<"the node is at its process limit">>
            ),
            <<"Try again when other processes have ended, or raise the limit (`erl +P`).">>
        ),
        #{reason => system_limit}
    ).
