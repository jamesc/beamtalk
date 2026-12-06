%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_eunit_progress).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc """
EUnit progress listener (BT-5865): names the module, fixture and test that
an EUnit run is stuck in.

A hanging test used to show nothing: EUnit's tty prints a dot per passing
test, and the Windows `test-runtime` recipe held all output until rebar3
exited, so a job cancelled at its timeout logged no hint of where it hung.
This listener, added to every runtime EUnit run by `rebar.config`'s
`eunit_opts`, prints:

- a line when each test module starts and ends, with its duration, and
- every `?STALL` seconds, while any test or fixture has run longer than that,
  the stack of open groups and tests from the module down to the stuck test.

It prints nothing unless `BEAMTALK_EUNIT_PROGRESS` is set (to anything but
`0` or empty), so local runs keep EUnit's terse output. The stall threshold
in seconds is `BEAMTALK_EUNIT_PROGRESS_STALL_S` (default 60). Output goes to
`user` so it appears even while a test redirects its group leader.

The decision what to report is the pure `stalled/3`, unit-tested in
`beamtalk_eunit_progress_tests`.
""".

-behaviour(eunit_listener).

-export([start/0, start/1]).
-export([init/1, handle_begin/3, handle_end/3, handle_cancel/3, terminate/2]).
-export([stalled/3, label/2]).

-define(DEFAULT_STALL_S, 60).
-define(TICK_MS, 5000).

-type entry() :: #{label := string(), started := integer(), reported := integer()}.

%% eunit_listener entry points (`{report, {beamtalk_eunit_progress, []}}`).
-spec start() -> pid().
start() -> start([]).

-spec start(list()) -> pid().
start(Options) -> eunit_listener:start(?MODULE, Options).

init(_Options) ->
    case enabled() of
        false ->
            disabled;
        true ->
            StallS = stall_seconds(),
            Watchdog = spawn_link(fun() -> watchdog(StallS * 1000, #{}) end),
            #{watchdog => Watchdog}
    end.

handle_begin(_Kind, _Data, disabled) ->
    disabled;
handle_begin(Kind, Data, #{watchdog := W} = St) ->
    Label = label(Kind, Data),
    case module_of(Kind, Data) of
        {ok, Mod} -> out("start ~ts~n", [Mod]);
        error -> ok
    end,
    W ! {open, id(Data), Label, now_ms()},
    St.

handle_end(_Kind, _Data, disabled) ->
    disabled;
handle_end(Kind, Data, #{watchdog := W} = St) ->
    case module_of(Kind, Data) of
        {ok, Mod} -> out("end   ~ts (~.1f s)~n", [Mod, proplists:get_value(time, Data, 0) / 1000]);
        error -> ok
    end,
    W ! {close, id(Data)},
    St.

handle_cancel(_Kind, _Data, disabled) ->
    disabled;
handle_cancel(Kind, Data, #{watchdog := W} = St) ->
    out("cancelled ~ts: ~tp~n", [label(Kind, Data), proplists:get_value(reason, Data)]),
    W ! {close, id(Data)},
    St.

terminate(_Result, disabled) ->
    ok;
terminate(_Result, #{watchdog := W}) ->
    unlink(W),
    exit(W, shutdown),
    ok.

-doc """
The open entries, outermost first, that have run at least `StallMs` at
`Now` and were last reported at least `StallMs` ago; returns them with
their `reported` time moved to `Now`. Entries are keyed by EUnit id (a list
of integers, a child's id extending its parent's), so sorting by id puts a
module before its fixtures and a fixture before its tests.
""".
-spec stalled(#{list() => entry()}, integer(), pos_integer()) ->
    {[{list(), string(), integer()}], #{list() => entry()}}.
stalled(Open, Now, StallMs) ->
    Due = lists:sort([
        Id
     || Id := #{started := S, reported := R} <- Open,
        Now - S >= StallMs,
        Now - R >= StallMs
    ]),
    case Due of
        [] ->
            {[], Open};
        _ ->
            %% Report the whole open stack so the stuck test has its module
            %% and fixture beside it, not only the entries newly due.
            Stack = [
                {Id, L, (Now - S) div 1000}
             || {Id, #{label := L, started := S}} <- lists:sort(maps:to_list(Open)),
                Now - S >= StallMs
            ],
            {Stack,
                maps:map(
                    fun(Id, E) ->
                        case lists:member(Id, Due) of
                            true -> E#{reported := Now};
                            false -> E
                        end
                    end,
                    Open
                )}
    end.

-doc "A one-line description of an EUnit group or test from its listener data.".
-spec label(group | test, list()) -> string().
label(group, Data) ->
    case desc(Data) of
        "" -> "group";
        D -> D
    end;
label(test, Data) ->
    Where =
        case proplists:get_value(source, Data) of
            {M, F, A} -> io_lib:format("~tp:~tp/~p", [M, F, A]);
            _ -> "test"
        end,
    Line =
        case proplists:get_value(line, Data, 0) of
            N when is_integer(N), N > 0 -> io_lib:format(":~p", [N]);
            _ -> ""
        end,
    Desc =
        case desc(Data) of
            "" -> "";
            D -> " (" ++ D ++ ")"
        end,
    lists:flatten([Where, Line, Desc]).

%%% Internal

watchdog(StallMs, Open) ->
    receive
        {open, Id, Label, T} ->
            watchdog(StallMs, Open#{Id => #{label => Label, started => T, reported => T}});
        {close, Id} ->
            watchdog(StallMs, maps:remove(Id, Open))
    after ?TICK_MS ->
        {Stack, Open1} = stalled(Open, now_ms(), StallMs),
        case Stack of
            [] ->
                ok;
            _ ->
                out("STILL RUNNING (open groups and tests, outermost first):~n", []),
                %% Unnamed groups (EUnit's own nesting) add lines, not information.
                [out("  ~6B s  ~ts~n", [Secs, L]) || {_Id, L, Secs} <- Stack, L =/= "group"]
        end,
        watchdog(StallMs, Open1)
    end.

module_of(group, Data) ->
    case desc(Data) of
        "module '" ++ _ = D -> {ok, D};
        _ -> error
    end;
module_of(test, _Data) ->
    error.

desc(Data) ->
    case proplists:get_value(desc, Data) of
        undefined -> "";
        B when is_binary(B) -> unicode:characters_to_list(B);
        L when is_list(L) -> lists:flatten(io_lib:format("~ts", [L]));
        Other -> lists:flatten(io_lib:format("~tp", [Other]))
    end.

id(Data) -> proplists:get_value(id, Data, []).

enabled() ->
    case os:getenv("BEAMTALK_EUNIT_PROGRESS") of
        false -> false;
        "" -> false;
        "0" -> false;
        _ -> true
    end.

stall_seconds() ->
    case os:getenv("BEAMTALK_EUNIT_PROGRESS_STALL_S") of
        false ->
            ?DEFAULT_STALL_S;
        S ->
            case string:to_integer(S) of
                {N, ""} when N > 0 -> N;
                _ -> ?DEFAULT_STALL_S
            end
    end.

now_ms() -> erlang:monotonic_time(millisecond).

out(Fmt, Args) ->
    io:format(user, "[eunit-progress] " ++ Fmt, Args).
