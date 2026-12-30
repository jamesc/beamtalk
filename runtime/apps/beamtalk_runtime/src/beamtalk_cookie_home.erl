%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_cookie_home).

%%% **DDD Context:** Runtime Context

-moduledoc """
Undo the private boot home the CLI and the release launcher start a node
with (BT-5185).

A node must never be reachable with a cookie that appears in its command
line, and `-setcookie`, `ERL_AFLAGS` and `-args_file` all land there, where
any local user can read them with `ps`. So the launcher writes the real
cookie to `.erlang.cookie` in a private (0700) directory and starts `erl`
with that directory as its home: `HOME` on Unix, `HOMEDRIVE` + `HOMEPATH` on
Windows, the only variables `erlexec` derives `-home` from. OTP's `auth`
reads the cookie from there as the kernel boots, before distribution
accepts its first connection, so there is no window with any other cookie.

The launcher records what it changed:

* `BEAMTALK_COOKIE_HOME`: the private directory;
* `BEAMTALK_ORIG_<VAR>`: `set:<value>` or `unset`, for each home variable it
  replaced.

`restore/0` puts those variables back, removes the cookie file and the
(then empty) directory, and clears its own variables, so nothing the node
starts later sees the private home. It is the first `-eval` of every
CLI-started node and the first step of `beamtalk_runtime_app:start/2` (the
earliest Beamtalk code in a release); a second call is a no-op.

In a release, applications the boot script starts before `beamtalk_runtime`
still see the private `HOME`. Two things stay as they were at boot:
`init:get_argument(home)` names the (removed) private directory, so code
should read `HOME` instead; and a
`~/.erlang` file in the real home is not evaluated at boot. Ports and epmd
started before `restore/0` inherit the private `HOME`.
""".

-export([
    restore/0,
    take_original/1,
    booted_with_cookie/0,
    home_env/0,
    orig_prefix/0,
    cookie_dir_prefix/0,
    home_vars/0
]).

-define(HOME_ENV, "BEAMTALK_COOKIE_HOME").
-define(ORIG_PREFIX, "BEAMTALK_ORIG_").
-define(COOKIE_DIR_PREFIX, "beamtalk-cookie-").

-doc "The variable naming the private home (the Rust side checks the name).".
-spec home_env() -> string().
home_env() -> ?HOME_ENV.

-doc "Prefix of the variables recording each replaced home variable.".
-spec orig_prefix() -> string().
orig_prefix() -> ?ORIG_PREFIX.

-doc """
Name prefix of every private cookie home (Rust: `cookie_env::COOKIE_DIR_PREFIX`,
which also names the launchers' directories). `restore/0` deletes nothing in a
directory without it.
""".
-spec cookie_dir_prefix() -> string().
cookie_dir_prefix() -> ?COOKIE_DIR_PREFIX.

-doc "Every variable `erlexec` derives `-home` from, on any platform.".
-spec home_vars() -> [string()].
home_vars() -> ["HOME", "HOMEDRIVE", "HOMEPATH"].

-doc """
Restore the home variables and remove the private cookie home. `restored`
when there was one, else `none`.
""".
-spec restore() -> restored | none.
restore() ->
    case os:getenv(?HOME_ENV) of
        Dir when is_list(Dir), Dir =/= "" ->
            lists:foreach(fun restore_var/1, home_vars()),
            Removed = remove_cookie_home(Dir),
            true = os:unsetenv(?HOME_ENV),
            %% Only a cookie file the launcher actually wrote counts as a
            %% configured cookie; a stale variable alone does not.
            Removed =:= ok andalso persistent_term:put({?MODULE, booted_with_cookie}, true),
            restored;
        _ ->
            none
    end.

-doc """
True when this node booted with its cookie from a private cookie home, i.e.
the operator supplied one (`RELEASE_COOKIE`) rather than OTP falling back to
`~/.erlang.cookie`. `beamtalk_workspace_app` accepts it like `-setcookie`.
""".
-spec booted_with_cookie() -> boolean().
booted_with_cookie() ->
    persistent_term:get({?MODULE, booted_with_cookie}, false).

%% Only a directory named like one we create, only the one file we wrote, and
%% a non-recursive rmdir: a stale or hand-set variable naming some other
%% directory (say the real home) never costs its `.erlang.cookie`.
remove_cookie_home(Dir) ->
    case lists:prefix(?COOKIE_DIR_PREFIX, filename:basename(Dir)) of
        true ->
            Removed = file:delete(filename:join(Dir, ".erlang.cookie")),
            _ = file:del_dir(Dir),
            Removed;
        false ->
            {error, not_a_cookie_home}
    end.

restore_var(Var) ->
    case take_original(Var) of
        none -> ok;
        {set, Value} -> true = os:putenv(Var, Value);
        unset -> true = os:unsetenv(Var)
    end.

-doc """
What the launcher recorded for `Var` in `BEAMTALK_ORIG_<Var>`, or `none`. Clears
the record, so that no program this node starts inherits it.
""".
-spec take_original(string()) -> {set, string()} | unset | none.
take_original(Var) ->
    Key = ?ORIG_PREFIX ++ Var,
    Recorded = os:getenv(Key),
    true = os:unsetenv(Key),
    case Recorded of
        false -> none;
        "set:" ++ Value -> {set, Value};
        _Unset -> unset
    end.
