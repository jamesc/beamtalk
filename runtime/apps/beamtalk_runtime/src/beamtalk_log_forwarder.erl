%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Runtime Context

-module(beamtalk_log_forwarder).
-moduledoc """
Redact a log event before it leaves this node (BT-6958).

OTP also sends an event to the node of the group leader of the process it is
about. A process started from another node has a group leader there: from a
release's `remote_console`, any `erl -remsh`, an `rpc`, or an attached IDE. OTP
sends the event before the primary filters run, so a crash report arrived there
with the actor's `secretState` and queued `secretSelectors` messages in the
clear, and that node need not have the filters or the classes to redact it.

Everything OTP forwards passes through one kernel process, `logger_proxy`, which
calls a callback module for each event. `install/0` replaces that process with
one that calls this module from the start. It redacts as the primary filter does
(`beamtalk_actor_redaction:crash_report_filter/2`) and leaves the rest,
overload protection included, to OTP. So it covers every process and every
client, whatever that client runs.

## What this relies on

OTP has no hook for this. `start_link/0` starts the process as OTP's
`logger_proxy:start_link/0` does, but for the callback module, in its place under
`logger_sup`, and `handle_load/2` knows the two request shapes. This was checked
on OTP 28; CI runs the tests on the newest OTP of `otp-support.toml` too. If OTP
changes this, `beamtalk_log_forwarder_tests:install_test/0` and `console_test_/0`
fail.

- **It cannot be installed:** OTP's process is stopped by then, and `install/0`
  logs a warning. Nothing is sent to another node, and this node does not show
  what another node sends it. Its own log is not affected.
- **A request of an unknown shape** is dropped, never sent as it is.
- **The process ends.** OTP starts it once (`restart => temporary`), so after a
  crash nothing is forwarded. Only a stop for overload, if that is configured,
  starts it again, through `restart/0`, with this module. Its supervisor does
  not restart without the whole node.
- **This module is reloaded.** OTP calls it by name for each event, so the next
  event runs the new code, and no process keeps the old one alive.

## Limits

An event of the emulator itself (a crashed plain process) is redacted, sent on,
and then logged here with a local group leader. Until the runtime starts,
events are forwarded by OTP alone.
""".

-include_lib("kernel/include/logger.hrl").

-export([install/0, restart/0, start_link/0]).
%% The callbacks of `logger_olp`, OTP's overload-protected logger process.
-export([init/1, handle_load/2, handle_info/2, terminate/2, notify/2]).

-define(PROXY, logger_proxy).

-doc """
Redact what this node forwards, from now on, or forward nothing if that is not
possible. Called when the runtime starts; again is a no-op. Never undone, as actors outlive the runtime application.
""".
-spec install() -> ok.
install() ->
    case installed() of
        true ->
            ok;
        false ->
            %% It handles what it has first. Stopping it also deletes its entry.
            _ = supervisor:terminate_child(logger_sup, ?PROXY),
            _ = restart(),
            installed() orelse
                ?LOG_WARNING(
                    "Log events of processes started from another node are not sent to that node: "
                    "OTP's logger_proxy could not be replaced by one that redacts them",
                    #{domain => [beamtalk, runtime]}
                ),
            ok
    end.

-spec installed() -> boolean().
installed() ->
    case supervisor:get_childspec(logger_sup, ?PROXY) of
        {ok, #{start := {?MODULE, _, _}}} -> true;
        _ -> false
    end.

-doc "Start the process when there is none: at install, and after a stop for overload.".
-spec restart() -> {ok, term()} | {error, term()}.
restart() ->
    %% As `logger_proxy:child_spec/0`, which a later OTP may not have.
    Spec = #{
        id => ?PROXY,
        start => {?MODULE, start_link, []},
        restart => temporary,
        shutdown => 2000,
        type => worker,
        modules => [?MODULE]
    },
    case supervisor:start_child(logger_sup, Spec) of
        {ok, _Pid, Olp} -> {ok, Olp};
        {ok, _Pid} -> {error, unknown_process};
        {error, _} = Error -> Error
    end.

-doc false.
-spec start_link() -> {ok, pid(), term()} | {error, term()}.
start_link() ->
    logger_olp:start_link(?PROXY, ?MODULE, [], logger:get_proxy_config()).

-doc false.
-spec init(term()) -> {ok, term()}.
init(Args) -> logger_proxy:init(Args).

-doc false.
-spec handle_load(term(), term()) -> term().
handle_load({remote, Node, Request}, State) ->
    forward(Node, Request, State);
%% From the emulator or another node. OTP would log it, and so forward it from
%% within this process, past the clause above.
handle_load(Request, State) ->
    case remote_leader(Request) of
        none ->
            logger_proxy:handle_load(Request, State);
        {Node, Level} ->
            case logger:allow(Level, ?PROXY) of
                true -> forward(Node, Request, State);
                false -> ok
            end,
            logger_proxy:handle_load(with_leader(group_leader(), Request), State)
    end.

-doc false.
-spec handle_info(term(), term()) -> term().
handle_info(Msg, State) -> logger_proxy:handle_info(Msg, State).

-doc false.
-spec terminate(term(), term()) -> term().
terminate(overloaded, State) ->
    _ = logger_proxy:terminate(overloaded, State),
    {ok, fun ?MODULE:restart/0};
terminate(Reason, State) ->
    logger_proxy:terminate(Reason, State).

-doc false.
-spec notify(term(), term()) -> term().
notify(Note, State) -> logger_proxy:notify(Note, State).

%%% Internal

-spec forward(node(), term(), term()) -> term().
forward(Node, Request, State) ->
    case redact(Request) of
        drop -> State;
        Redacted -> logger_proxy:handle_load({remote, Node, Redacted}, State)
    end.

%% A request with its event redacted, or `drop`.
-spec redact(term()) -> tuple() | drop.
redact({log, Level, Format, Args, Meta}) when is_map(Meta) ->
    redact(Level, {Format, Args}, Meta);
redact({log, Level, Msg, Meta}) when is_map(Meta) ->
    case is_map(Msg) orelse logger_report(Msg) of
        true -> redact(Level, {report, Msg}, Meta);
        false -> redact(Level, {string, Msg}, Meta)
    end;
redact(_) ->
    drop.

-spec redact(logger:level(), term(), map()) -> tuple() | drop.
redact(Level, Msg, Meta) ->
    Event = #{level => Level, msg => Msg, meta => Meta},
    try beamtalk_actor_redaction:crash_report_filter(Event, []) of
        ignore -> request(Event);
        Redacted -> request(Redacted)
    catch
        _:_ -> drop
    end.

-spec request(map()) -> tuple().
request(#{level := Level, msg := {Kind, Msg}, meta := Meta}) when
    Kind =:= report; Kind =:= string
->
    {log, Level, Msg, Meta};
request(#{level := Level, msg := {Format, Args}, meta := Meta}) ->
    {log, Level, Format, Args, Meta}.

%% OTP's own test for a report that is a list.
-spec logger_report(term()) -> boolean().
logger_report([Item | _]) -> is_tuple(Item);
logger_report(_) -> false.

-spec remote_leader(term()) -> {node(), logger:level()} | none.
remote_leader(Request) when is_tuple(Request), element(1, Request) =:= log ->
    case element(tuple_size(Request), Request) of
        #{gl := Leader} when is_pid(Leader), node(Leader) =/= node() ->
            {node(Leader), element(2, Request)};
        _ ->
            none
    end;
remote_leader(_) ->
    none.

-spec with_leader(pid(), tuple()) -> tuple().
with_leader(Leader, Request) ->
    Last = tuple_size(Request),
    setelement(Last, Request, (element(Last, Request))#{gl := Leader}).
