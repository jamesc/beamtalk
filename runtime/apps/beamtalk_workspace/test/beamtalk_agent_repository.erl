%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_agent_repository).
-moduledoc """
The project of `beamtalk_edited_project` as a Git repository, in which a hosted agent works on the
question `q1` with the key `key-1`. Its Git operations go by a permit of the IDE (ADR 0169
Amendment 6, BT-7490).
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").

-import(beamtalk_edited_project, [request/4]).

-export([in_repository/2, git/2, path/2, write/3, append/2, hook/3]).
-export([agent/3, agent/4, person/3, permit/3, use/2]).
-export([head/1, log/2, invalid/2, nothing_done/3]).

-define(IDE, [read, change, save, admin]).
-define(KEY, <<"key-1">>).

in_repository(#{tmp := Tmp} = Ctx, Test) ->
    ok = beamtalk_workspace_meta:set_setting(autoflush, false),
    Servers = [beamtalk_workspace_turns, beamtalk_workspace_agent_work],
    [beamtalk_test_boot:ensure_server(S) || S <- Servers],
    git(Ctx, ["init", "-q", "-b", "work"]),
    [
        git(Ctx, ["config", Name, Value])
     || {Name, Value} <- [
            {"user.email", "test@example.com"},
            {"user.name", "Test"},
            {"commit.gpgsign", "false"},
            {"core.autocrlf", "false"}
        ]
    ],
    %% What else the folder has is none of these tests' business.
    ok = file:write_file(filename:join([Tmp, ".git", "info", "exclude"]), "/*\n!/src\n!/docs\n"),
    git(Ctx, ["add", "src"]),
    git(Ctx, ["commit", "-q", "-m", "first"]),
    try
        ok = beamtalk_workspace_turns:open(?KEY, <<"q1">>, self()),
        Test(Ctx)
    after
        [beamtalk_test_proc:stop_registered(S) || S <- Servers],
        beamtalk_test_fs:rm_rf(filename:join(Tmp, ".git")),
        beamtalk_test_fs:rm_rf(filename:join(Tmp, "docs")),
        beamtalk_test_fs:rm_rf(filename:join(Tmp, "src"))
    end.

git(#{tmp := Tmp}, Args) ->
    Git = os:find_executable("git"),
    Port = open_port({spawn_executable, Git}, [
        {args, ["-C", Tmp | Args]}, exit_status, binary, stderr_to_stdout, hide
    ]),
    case output(Port, <<>>) of
        {0, Text} -> string:trim(Text, trailing);
        Failed -> error({git, Args, Failed})
    end.

output(Port, Text) ->
    receive
        {Port, {data, More}} -> output(Port, <<Text/binary, More/binary>>);
        {Port, {exit_status, Status}} -> {Status, Text}
    end.

path(#{tmp := Tmp}, Path) ->
    filename:join(Tmp, Path).

write(Ctx, Path, Text) ->
    Full = path(Ctx, Path),
    ok = filelib:ensure_dir(Full),
    ok = file:write_file(Full, Text).

append(Ctx, Path) ->
    {ok, Text} = file:read_file(path(Ctx, Path)),
    write(Ctx, Path, [Text, "\n"]).

hook(Ctx, Name, Lines) ->
    File = path(Ctx, ".git/hooks/" ++ Name),
    ok = filelib:ensure_dir(File),
    ok = file:write_file(File, ["#!/bin/sh\n" | [[L, "\n"] || L <- Lines]]),
    ok = file:change_mode(File, 8#755).

agent(#{shell := Shell}, Grant, Op, Params) ->
    beamtalk_refactor_support:without_save(fun() ->
        beamtalk_refactor_support:in_turn(<<"q1">>, fun() ->
            case beamtalk_repl_ops:check_access(Op, [read, change]) of
                ok -> request(Grant, Shell, Op, Params);
                {error, _} = Refusal -> Refusal
            end
        end)
    end).

agent(Ctx, Op, Params) -> agent(Ctx, [read, change, save], Op, Params).

person(#{shell := Shell}, Op, Params) -> request([read, change, save], Shell, Op, Params).

permit(#{shell := Shell}, Kind, Operation) ->
    request(?IDE, Shell, <<"agent-permit">>, #{
        key => ?KEY, turn => <<"q1">>, kind => Kind, operation => Operation
    }).

use(Ctx, Kind) -> agent(Ctx, <<"use-permit">>, #{kind => Kind}).

head(Ctx) -> git(Ctx, ["rev-parse", "HEAD"]).

log(Ctx, Format) -> git(Ctx, ["log", "-1", "--format=" ++ Format]).

invalid(Part, Answer) ->
    ?assertMatch({error, #beamtalk_error{kind = invalid_argument}}, Answer),
    {error, #beamtalk_error{message = {beamtalk_string, Message}}} = Answer,
    ?assertNotEqual({Part, nomatch}, {Part, binary:match(Message, Part)}, Message).

nothing_done(Ctx, Before, Answer) ->
    ?assertMatch({error, #beamtalk_error{kind = permission_denied}}, Answer),
    ?assertEqual(Before, head(Ctx)).
