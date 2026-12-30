%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_original_path).

%%% **DDD Context:** Runtime Context

-moduledoc """
The `PATH` a release was started with (BT-7460).

`erlexec` puts the directories of its own Erlang in front of `PATH`, so every
program that a node starts finds that Erlang first. In a release it has only the
libraries the application needs. Setting `PATH` before the start doesn't help,
as `erlexec` moves its directories to the front again.

So the release's start script records the `PATH` it was called with in
`BEAMTALK_ORIG_PATH`, as `set:<value>` or `unset`. `capture/0` takes it out of
the environment when the runtime starts: a program that the release starts, which
can be another Beamtalk program with a `PATH` of its own, must not inherit it.
""".

-export([capture/0, get/0]).

-doc "Remember the `PATH` the start script recorded, if it did, and clear its variable.".
-spec capture() -> ok.
capture() ->
    case beamtalk_cookie_home:take_original("PATH") of
        none -> ok;
        Original -> persistent_term:put(?MODULE, Original)
    end.

-doc """
The `PATH` from before the start in a release, and the node's own otherwise.
`false` if there was none, as `os:getenv/1`.
""".
-spec get() -> string() | false.
get() ->
    case persistent_term:get(?MODULE, none) of
        none -> os:getenv("PATH");
        unset -> false;
        {set, Path} -> Path
    end.
