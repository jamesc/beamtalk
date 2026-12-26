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
program failed. `log/2` here removes the handler itself and returns.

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
        true -> ok;
        false -> write(Event, Config)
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

write(Event, #{id := Id} = Config) ->
    try
        _ = logger_std_h:log(Event, Config),
        ok
    catch
        _:_ ->
            %% `{error, _}`: another process that logs was first.
            _ = logger:remove_handler(Id),
            ok
    end.

-doc "Write what is still queued: `beamtalk_script_harness:flush_loggers/0`.".
-spec filesync(logger:handler_id()) -> ok | {error, term()}.
filesync(Id) ->
    logger_std_h:filesync(Id).

-spec adding_handler(logger:handler_config()) -> {ok, logger:handler_config()} | {error, term()}.
adding_handler(Config) ->
    own(logger_std_h:adding_handler(std(Config))).

-spec changing_config(set | update, logger:handler_config(), logger:handler_config()) ->
    {ok, logger:handler_config()} | {error, term()}.
changing_config(SetOrUpdate, Old, New) ->
    own(logger_std_h:changing_config(SetOrUpdate, std(Old), std(New))).

-spec removing_handler(logger:handler_config()) -> ok.
removing_handler(Config) ->
    _ = logger_std_h:removing_handler(std(Config)),
    ok.

-spec filter_config(logger:handler_config()) -> logger:handler_config().
filter_config(Config) ->
    logger_std_h:filter_config(Config).

%% `logger_std_h` calls back the module that the configuration names.
-spec std(logger:handler_config()) -> logger:handler_config().
std(#{module := _} = Config) -> Config#{module := logger_std_h};
std(Config) -> Config.

-spec own({ok, logger:handler_config()} | {error, term()}) ->
    {ok, logger:handler_config()} | {error, term()}.
own({ok, #{module := _} = Config}) -> {ok, Config#{module := ?MODULE}};
own(Result) -> Result.
