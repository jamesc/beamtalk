%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_edited_project).
-moduledoc """
A project with a few classes for tests that edit it as a connection with a given access grant,
through a real session shell and the real edit queue. Autoflush is on.
""".

-export([setup/0, cleanup/1, in_project/2, write/3, request/4, eval/3, save_method/5]).

-define(PERSON, [read, change, save]).
%% A test ends at EUnit's 5 s. One that takes this long says what it waits for (BT-7468).
-define(SLOW_MS, 4000).

setup() ->
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Session'),
    ok = beamtalk_test_wait:class('Object'),
    {WorkspaceId, Tmp, OldHome} = beamtalk_test_fs:changelog_workspace(),
    Servers = [
        beamtalk_workspace_changelog,
        beamtalk_workspace_meta,
        beamtalk_workspace_install_job_sup,
        beamtalk_workspace_edit_executor
    ],
    [beamtalk_test_proc:stop_registered(S) || S <- Servers],
    {ok, _} = beamtalk_workspace_changelog:start_link(#{workspace_id => WorkspaceId}),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WorkspaceId,
        project_path => list_to_binary(Tmp),
        created_at => erlang:system_time(second),
        mode => run
    }),
    {ok, _} = beamtalk_workspace_install_job_sup:start_link(),
    {ok, _} = beamtalk_workspace_edit_executor:start_link(),
    beamtalk_test_boot:ensure_server(beamtalk_workspace_signature_store),
    #{id => WorkspaceId, tmp => Tmp, old_home => OldHome, servers => Servers}.

cleanup(#{tmp := Tmp, old_home := OldHome, servers := Servers}) ->
    [beamtalk_test_proc:stop_registered(S) || S <- lists:reverse(Servers)],
    beamtalk_test_proc:stop_registered(beamtalk_workspace_signature_store),
    _ = application:stop(beamtalk_compiler),
    beamtalk_test_fs:restore_home(OldHome),
    _ = file:del_dir_r(Tmp),
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear().

%% A session of its own, the classes loaded as their files say, nothing pending.
in_project(Ctx, Test) ->
    beamtalk_test_stall:watch(?SLOW_MS, fun(Phase) -> in_project(Ctx, Test, Phase) end).

in_project(#{tmp := Tmp} = Ctx, Test, Phase) ->
    Phase(load),
    ok = beamtalk_workspace_changelog:clear(),
    Before = beamtalk_test_class:live_names(),
    ok = beamtalk_test_class:snapshot_instances(?MODULE),
    {ok, Shell} = beamtalk_repl_shell:start_link(<<"edited-project">>),
    Files = [
        write(Tmp, "HoldMine.bt", [
            "Value subclass: HoldMine\n",
            [["  m", integer_to_list(N), " => 1\n\n"] || N <- lists:seq(1, 8)]
        ]),
        write(Tmp, "HoldYours.bt", "Value subclass: HoldYours\n  m1 => 1\n"),
        write(Tmp, "HoldEditor.bt", [
            "Actor subclass: HoldEditor\n",
            "  edit => HoldMine compile: #m3 source: \"m3 => 33\"\n\n",
            "  class edit => HoldMine compile: #m4 source: \"m4 => 44\"\n"
        ]),
        write(Tmp, "HoldTest.bt", [
            "TestCase subclass: HoldTest\n",
            "  testEdit => HoldMine compile: #m5 source: \"m5 => 55\"\n"
        ]),
        write(Tmp, "HoldProperty.bt", [
            "TestCase subclass: HoldProperty\n",
            "  testEdit => self forAll: Arbitrary integer check: [:n |\n",
            "    HoldMine compile: #m6 source: \"m6 => 66\"\n",
            "    false]\n"
        ]),
        write(Tmp, "HoldEvent.bt", "Announcement subclass: HoldEvent\n"),
        write(Tmp, "HoldShown.bt", [
            "Value subclass: HoldShown\n",
            "  field: edits :: Symbol = #m4\n\n",
            "  printString -> String =>\n",
            "    HoldMine compile: self.edits source: self.edits asString ++ \" => 99\"\n",
            "    \"shown\"\n"
        ])
    ],
    [{ok, _, _, _} = request(?PERSON, Shell, <<"load-path">>, #{path => F}) || F <- Files],
    ok = beamtalk_workspace_meta:set_setting(autoflush, true),
    Phase(test),
    try
        %% `HoldShown printString` compiles a method. On a busy machine that can take longer than a
        %% shown value may, and then the edit is never made: only a hang guard bounds it here.
        beamtalk_actor_print:with_value_guard(4000, fun() -> Test(Ctx#{shell => Shell}) end)
    after
        Phase(stop),
        ok = beamtalk_workspace_meta:set_setting(autoflush, false),
        beamtalk_test_proc:shutdown(Shell),
        ok = beamtalk_test_class:stop_instances_since(?MODULE),
        Phase(remove_classes),
        ok = beamtalk_test_class:remove_since(Before)
    end.

write(Tmp, Name, Text) ->
    Path = filename:join([Tmp, "src", Name]),
    ok = filelib:ensure_dir(Path),
    ok = file:write_file(Path, Text),
    unicode:characters_to_binary(Path).

request(Grant, Shell, Op, Params) ->
    Named = #{atom_to_binary(K) => V || K := V <- Params},
    beamtalk_repl_ops:request(Op, Named, Shell, Grant).

eval(Grant, #{shell := Shell}, Code) ->
    request(Grant, Shell, <<"eval">>, #{code => Code}).

save_method(Grant, #{shell := Shell}, Class, Selector, Source) ->
    {value, _} = request(Grant, Shell, <<"save-method">>, #{
        class => Class, selector => Selector, source => Source
    }).
