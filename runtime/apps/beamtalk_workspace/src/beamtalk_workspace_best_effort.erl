%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_best_effort).

%%% **DDD Context:** Workspace Context

-moduledoc """
The one "best effort, never raise" wrapper of the workspace's advisory work
(ADR 0105's re-check, findings store and publishing: diagnostic plumbing that
must never fail the install or reload that triggered it).

`run/4` runs `Fun`; a raise is logged as a warning (`Message` and `Meta`, plus
the exception) and answers `Default`. A leaf module, so
`beamtalk_recheck` and `beamtalk_repl_loader_recheck` share it instead of each
writing the same `try`/`catch`.
""".

-include_lib("kernel/include/logger.hrl").

-export([run/4]).

-doc """
`Fun()`, or `Default` if it raises. The raise is logged at warning level with
`Message`, `Meta` and `error_class`, `reason`, `stack`.
""".
-spec run(fun(() -> T), D, string(), map()) -> T | D.
run(Fun, Default, Message, Meta) ->
    try
        Fun()
    catch
        Class:Reason:Stack ->
            ?LOG_WARNING(
                Message,
                Meta#{
                    error_class => Class,
                    reason => Reason,
                    stack => Stack,
                    domain => [beamtalk, runtime]
                }
            ),
            Default
    end.
