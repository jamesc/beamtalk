%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Object System Context

-module(beamtalk_stderr_handler).
-moduledoc """
The logger handler of a program's log on stderr
(`beamtalk_logging_config:log_to_stderr/0`, BT-6934): OTP's `logger_std_h`,
except that a stderr that cannot be written ends the log, not the program.

`logger` runs a handler in the process that logs. When the reader of stderr goes
away (`2>&1 | head -1`), the process behind `logger_std_h` dies, and an event
that meets it dying raises in `logger_std_h:log/2`. OTP then removes the handler
and reports that with `erlang:display_string/1`, which writes to the same closed
stderr and raises `badarg`, now out of `logger:log/4`: a `Logger warning:` in the
program failed. `beamtalk_std_handler:log/3` has the handler removed and returns.

`divert/1` lets `beamtalk test` keep events that belong to a test.

Everything else is `logger_std_h`'s: its process, its registered name and its
configuration.
""".

-behaviour(logger_handler).

-export([log/2, adding_handler/1, changing_config/3, removing_handler/1, filter_config/1]).
-export([filesync/1, divert/1]).

-define(DIVERSION_KEY, {?MODULE, diversion}).

-type diversion() :: fun((logger:log_event(), unicode:chardata()) -> boolean()).

-doc """
Ask `Diversion` first where each event goes: it gets the event and its text, as
the handler's formatter writes it, in the process that logs. `true` means it took
the event; `false` leaves it to stderr. The node's log level, filters and format
apply to both. `beamtalk test` keeps the log of a test this way
(`beamtalk_test_report`). `none` ends it.
""".
-spec divert(diversion() | none) -> ok.
divert(none) ->
    _ = persistent_term:erase(?DIVERSION_KEY),
    ok;
divert(Diversion) when is_function(Diversion, 2) ->
    persistent_term:put(?DIVERSION_KEY, Diversion).

-spec log(logger:log_event(), logger:handler_config()) -> ok.
log(Event, Config) ->
    case diverted(Event, Config) of
        true ->
            ok;
        false ->
            %% `{error, _}`: another process that logs was first.
            beamtalk_std_handler:log(Event, Config, fun logger:remove_handler/1)
    end.

%% A diversion that fails must not lose the event.
diverted(Event, #{formatter := {Formatter, FormatterConfig}}) ->
    case persistent_term:get(?DIVERSION_KEY, undefined) of
        undefined ->
            false;
        Diversion ->
            try
                Diversion(Event, Formatter:format(Event, FormatterConfig))
            catch
                _:_ -> false
            end
    end;
diverted(_Event, _Config) ->
    false.

-doc "Write what is still queued: `beamtalk_script_harness:flush_loggers/0`.".
-spec filesync(logger:handler_id()) -> ok | {error, term()}.
filesync(Id) ->
    logger_std_h:filesync(Id).

-spec adding_handler(logger:handler_config()) -> {ok, logger:handler_config()} | {error, term()}.
adding_handler(Config) -> beamtalk_std_handler:adding_handler(?MODULE, Config).

-spec changing_config(set | update, logger:handler_config(), logger:handler_config()) ->
    {ok, logger:handler_config()} | {error, term()}.
changing_config(SetOrUpdate, Old, New) ->
    beamtalk_std_handler:changing_config(?MODULE, SetOrUpdate, Old, New).

-spec removing_handler(logger:handler_config()) -> ok.
removing_handler(Config) -> beamtalk_std_handler:removing_handler(Config).

-spec filter_config(logger:handler_config()) -> logger:handler_config().
filter_config(Config) -> logger_std_h:filter_config(Config).
