#!/usr/bin/env escript
%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

%% Read the Beamtalk version from the VERSION file and optionally append
%% a channel suffix when the build is not a release.
%%
%% Used by rebar3 {vsn, {cmd, "escript ../../../scripts/version.escript"}}
%% in .app.src files so that all Erlang OTP applications share a single
%% version source. Path is relative to each app dir (runtime/apps/*/).
%%
%% The rule is `beamtalk_build::compose_version` (crates/beamtalk-build), the
%% CLI's `BEAMTALK_VERSION`; its test
%% `runtime_vsn_matches_cli_version_for_channel_builds` runs this script and
%% fails if the two disagree.
%%
%% Output (no trailing newline):
%%   "0.2.0"               — when HEAD is tagged v0.2.0 and no channel is set
%%   "0.2.0-edge+abc1234"  — when BEAMTALK_BUILD_CHANNEL=edge (edge.yml /
%%                           nightly.yml set it), tagged or not (BT-5378)
%%   "0.2.0-dev+abc1234"   — otherwise, when HEAD is not on a release tag
%%
%% The commit is BEAMTALK_BUILD_COMMIT (cut to 7 characters) when set, else
%% `git rev-parse --short HEAD`.

main(_Args) ->
    %% Locate VERSION relative to this script's directory.
    ScriptDir = filename:dirname(escript:script_name()),
    VersionFile = filename:join(filename:dirname(ScriptDir), "VERSION"),
    BaseVersion = read_version(VersionFile),
    FullVersion = maybe_append_git_suffix(BaseVersion),
    io:format("~s", [FullVersion]).

read_version(Path) ->
    case file:read_file(Path) of
        {ok, Bin} ->
            string:trim(binary_to_list(Bin));
        {error, Reason} ->
            io:format(standard_error, "Failed to read ~s: ~p~n", [Path, Reason]),
            halt(1)
    end.

maybe_append_git_suffix(BaseVersion) ->
    Channel = build_channel(),
    HasGit = os:find_executable("git") =/= false,
    %% An explicit channel beats the tag check, as in the CLI.
    OnTag =
        HasGit andalso Channel =:= none andalso
            git_succeeds(["describe", "--exact-match", "--tags", "HEAD"]),
    case {OnTag, build_commit(HasGit)} of
        {false, {ok, ShortSha}} ->
            Label =
                case Channel of
                    none -> "dev";
                    _ -> Channel
                end,
            BaseVersion ++ "-" ++ Label ++ "+" ++ ShortSha;
        _ ->
            BaseVersion
    end.

%% `BEAMTALK_BUILD_COMMIT` cut to 7 characters when set, else
%% `git rev-parse --short HEAD` — the CLI's `build_commit()`.
build_commit(HasGit) ->
    case string:trim(os:getenv("BEAMTALK_BUILD_COMMIT", "")) of
        "" when HasGit -> git_commit(["rev-parse", "--short", "HEAD"]);
        "" -> error;
        Commit -> {ok, lists:sublist(Commit, 7)}
    end.

%% `BEAMTALK_BUILD_CHANNEL` (`edge` / `nightly`), trimmed; `none` when unset
%% or empty. It ends up in a semver pre-release identifier, so anything
%% outside [A-Za-z0-9-] fails the build, as the CLI's build script does.
build_channel() ->
    case string:trim(os:getenv("BEAMTALK_BUILD_CHANNEL", "")) of
        "" ->
            none;
        Channel ->
            Valid = lists:all(
                fun(C) ->
                    (C >= $a andalso C =< $z) orelse (C >= $A andalso C =< $Z) orelse
                        (C >= $0 andalso C =< $9) orelse C =:= $-
                end,
                Channel
            ),
            case Valid of
                true ->
                    Channel;
                false ->
                    io:format(
                        standard_error,
                        "BEAMTALK_BUILD_CHANNEL must match [A-Za-z0-9-]+: ~tp~n",
                        [Channel]
                    ),
                    halt(1)
            end
    end.

%% One port answers either git's exit status or its output, never both: on Windows
%% a port with `exit_status` can end before its output has been read, which gave
%% a version without its commit (BT-7118; see `beamtalk_exec_port`).
git_succeeds(Args) ->
    Port = open_git(Args, exit_status),
    receive
        {Port, {exit_status, Status}} -> Status =:= 0
    end.

%% The commit id git prints. Anything else (an error, no output) is no commit.
git_commit(Args) ->
    Port = open_git(Args, eof),
    case lists:search(fun is_commit/1, lines(Port, [])) of
        {value, Sha} -> {ok, Sha};
        false -> error
    end.

open_git(Args, End) ->
    open_port({spawn, "git " ++ string:join(Args, " ")}, [End, stderr_to_stdout, {line, 256}]).

lines(Port, Acc) ->
    receive
        {Port, {data, {_, Line}}} -> lines(Port, [string:trim(Line) | Acc]);
        {Port, eof} -> lists:reverse(Acc)
    end.

is_commit(Line) ->
    re:run(Line, "^[0-9a-f]{4,64}$", [{capture, none}]) =:= match.
