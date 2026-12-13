%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_eunit_progress).

%%% **DDD Context:** Runtime Context (test support)

-moduledoc """
EUnit progress listener (BT-5865): names the module, fixture and test that
an EUnit run is stuck in.

A hanging test used to show nothing: rebar3's reporter prints a dot per
passing test, and the Windows `test-runtime` recipe held all output until
rebar3 exited, so a job cancelled at its timeout logged no hint of where it
hung. This listener prints:

- a line when each test module starts and ends, with its duration, and
- once a test has run past the stall threshold, or nothing has started or
  ended for that long (a stuck fixture setup), and again each threshold
  after, the open stack from the module down to the stuck test or fixture.

`rebar.config.script` adds it to the test profile's `eunit_opts`, beside
rebar3's own reporter, only when `BEAMTALK_EUNIT_PROGRESS` is set (nightly.yml's
Windows job sets it for `test-runtime`), so other runs print as before. The
stall threshold in seconds is `BEAMTALK_EUNIT_PROGRESS_STALL_S` (default
60). Like `eunit_tty`, it writes test-run console output, not log events,
so it uses `io:format/3` to `user`, which a test that redirects its group
leader does not swallow.

The decision what to report is the pure `stalled/4`, unit-tested in
`beamtalk_eunit_progress_tests`.
""".

-behaviour(eunit_listener).

-export([start/0, start/1]).
-export([init/1, handle_begin/3, handle_end/3, handle_cancel/3, terminate/2]).
-export([stalled/4, label/2]).

-define(DEFAULT_STALL_S, 60).
-define(TICK_MS, 5000).
-define(UNNAMED, "unnamed group or fixture").

-type entry() :: #{kind := group | test, label := string(), started := integer()}.
-type watch() :: #{last_event := integer(), last_report := integer()}.

%% eunit_listener entry points (`{report, {beamtalk_eunit_progress, []}}`).
-spec start() -> pid().
start() -> start([]).

-spec start(list()) -> pid().
start(Options) -> eunit_listener:start(?MODULE, Options).

init(_Options) ->
    StallMs = stall_seconds() * 1000,
    Watchdog = spawn_link(fun() ->
        {ok, _} = timer:send_interval(?TICK_MS, tick),
        T = now_ms(),
        watchdog(StallMs, #{}, #{last_event => T, last_report => T})
    end),
    #{watchdog => Watchdog}.

handle_begin(Kind, Data, #{watchdog := W} = St) ->
    Label = label(Kind, Data),
    case module_of(Kind, Data) of
        {ok, Mod} -> out("start ~ts~n", [Mod]);
        error -> ok
    end,
    W ! {open, id(Data), Kind, Label, now_ms()},
    St.

handle_end(Kind, Data, #{watchdog := W} = St) ->
    case module_of(Kind, Data) of
        {ok, Mod} -> out("end   ~ts (~.1f s)~n", [Mod, proplists:get_value(time, Data, 0) / 1000]);
        error -> ok
    end,
    W ! {close, id(Data), now_ms()},
    St.

handle_cancel(Kind, Data, #{watchdog := W} = St) ->
    out("cancelled ~ts: ~tp~n", [label(Kind, Data), proplists:get_value(reason, Data)]),
    W ! {close, id(Data), now_ms()},
    St.

terminate(_Result, #{watchdog := W}) ->
    unlink(W),
    exit(W, shutdown),
    ok.

-doc """
What to report at `Now`, given the open entries and the watchdog's state
`#{last_event, last_report}` (the times of the latest begin/end/cancel and
of the latest report). The run counts as stalled when a test has been open
for at least `StallMs`, or when no event has arrived for `StallMs` (a
fixture's setup or cleanup that never returns). A long-running module or
application group alone is not a stall: its tests keep producing events.

A stalled run is reported at most once per `StallMs`: the open entries,
outermost first, with how long each has run, and `last_report` moves to
`Now`. Entries are keyed by EUnit id (a list of integers, a child's id
extending its parent's), so sorting by id puts a module before its
fixtures and a fixture before its tests. An unnamed group (EUnit's own
nesting) is shown only when nothing inside it is open, which is then a
fixture whose setup is what is stuck.
""".
-spec stalled(#{list() => entry()}, watch(), integer(), pos_integer()) ->
    {[{list(), string(), integer()}], watch()}.
stalled(Open, #{last_event := LastEvent, last_report := LastReport} = Watch, Now, StallMs) ->
    TestStuck = lists:any(
        fun(#{kind := K, started := S}) -> K =:= test andalso Now - S >= StallMs end,
        maps:values(Open)
    ),
    Quiet = Now - LastEvent >= StallMs,
    case (TestStuck orelse Quiet) andalso Now - LastReport >= StallMs andalso map_size(Open) > 0 of
        false ->
            {[], Watch};
        true ->
            Ids = lists:sort(maps:keys(Open)),
            Stack = [
                {Id, L, (Now - S) div 1000}
             || Id <- Ids,
                #{label := L, started := S} <- [maps:get(Id, Open)],
                L =/= ?UNNAMED orelse not has_open_child(Id, Ids)
            ],
            {Stack, Watch#{last_report := Now}}
    end.

has_open_child(Id, Ids) ->
    lists:any(fun(Other) -> Other =/= Id andalso lists:prefix(Id, Other) end, Ids).

-doc "A one-line description of an EUnit group or test from its listener data.".
-spec label(group | test, list()) -> string().
label(group, Data) ->
    case desc(Data) of
        "" -> ?UNNAMED;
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

%% A fixed `tick` (not a `receive ... after`, which every open/close would
%% restart) so a stuck test is reported while sibling tests keep running.
watchdog(StallMs, Open, Watch) ->
    receive
        {open, Id, Kind, Label, T} ->
            Entry = #{kind => Kind, label => Label, started => T},
            watchdog(StallMs, Open#{Id => Entry}, Watch#{last_event := T});
        {close, Id, T} ->
            watchdog(StallMs, maps:remove(Id, Open), Watch#{last_event := T});
        tick ->
            {Stack, Watch1} = stalled(Open, Watch, now_ms(), StallMs),
            case Stack of
                [] ->
                    ok;
                _ ->
                    out("STILL RUNNING (open groups and tests, outermost first):~n", []),
                    [out("  ~6B s  ~ts~n", [Secs, L]) || {_Id, L, Secs} <- Stack]
            end,
            watchdog(StallMs, Open, Watch1)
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
