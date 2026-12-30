%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%%% **DDD Context:** Runtime Context

-module(beamtalk_std_handler).
-moduledoc """
What the logger handlers that are built on OTP's `logger_std_h` share
(`beamtalk_stderr_handler`, `beamtalk_log_files`).

`logger_std_h` calls back the module that a handler's configuration names, so
each function here gives it its own name, and puts `Module`, the handler's, into the
configuration that it answers. The configuration itself may not have it yet: one that
was read from another handler has that one's.
""".

-export([log/2, adding_handler/2, changing_config/4, removing_handler/1]).

-doc """
Write an event. `logger` runs this in the process that logs. When the process
behind the handler has died, `logger_std_h:log/2` raises, so the handler is
removed here and the caller carries on.
""".
-spec log(logger:log_event(), logger:handler_config()) -> ok.
log(Event, #{id := Id} = Config) ->
    try
        _ = logger_std_h:log(Event, Config),
        ok
    catch
        _:_ ->
            %% `{error, _}`: another process that logs was first.
            _ = logger:remove_handler(Id),
            ok
    end.

-spec adding_handler(module(), logger:handler_config()) ->
    {ok, logger:handler_config()} | {error, term()}.
adding_handler(Module, Config) ->
    own(Module, logger_std_h:adding_handler(std(Config))).

-spec changing_config(
    module(), set | update, logger:handler_config(), logger:handler_config()
) -> {ok, logger:handler_config()} | {error, term()}.
changing_config(Module, SetOrUpdate, Old, New) ->
    own(Module, logger_std_h:changing_config(SetOrUpdate, std(Old), std(New))).

-spec removing_handler(logger:handler_config()) -> ok.
removing_handler(Config) ->
    _ = logger_std_h:removing_handler(std(Config)),
    ok.

-spec std(logger:handler_config()) -> logger:handler_config().
std(#{module := _} = Config) -> Config#{module := logger_std_h};
std(Config) -> Config.

-spec own(module(), {ok, logger:handler_config()} | {error, term()}) ->
    {ok, logger:handler_config()} | {error, term()}.
own(Module, {ok, #{module := _} = Config}) -> {ok, Config#{module := Module}};
own(_Module, Result) -> Result.
