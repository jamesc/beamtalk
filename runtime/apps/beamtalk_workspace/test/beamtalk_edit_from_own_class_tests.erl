%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_edit_from_own_class_tests).

%%% **DDD Context:** Workspace Context

-moduledoc """
A class can rename, recompile and remove itself (BT-6714).

The code that asks may be a class method or a constructor. Both run in their caller (ADR 0167
§4), and either may run inside an edit. None of them waits on itself.
""".

-include_lib("eunit/include/eunit.hrl").
-include_lib("beamtalk_runtime/include/beamtalk.hrl").
-include_lib("beamtalk_test_support/include/beamtalk_test_assert.hrl").

own_class_test_() ->
    {setup, fun setup/0, fun teardown/1, [
        {"a constructor removes its class, whose running code stays", fun() ->
            ?assertBtError(runtime_error, removes_itself("#((self removeFromSystem), 1)", false))
        end},
        {"one that removes it last leaves no running code, without the development check", fun() ->
            ?assertEqual(nil, removes_itself("self removeFromSystem", false)),
            ?assertBtError(runtime_error, removes_itself("self removeFromSystem", true))
        end}
        | [
            {
                lists:concat([Edit, " from ", Where, ", ", How]),
                fun() -> edits_itself(Edit, Selector, How) end
            }
         || {Where, Selectors} <- [
                {"a class method", [{rename, 'moveTo:'}, {compile, 'patch:'}]},
                {"a constructor", [{rename, 'startLink:'}, {compile, startLink}]}
            ],
            {Edit, Selector} <- Selectors,
            How <- ["alone", "inside an edit"]
        ]
    ]}.

%% The constructor's answer, or what it raises. The class is gone either way.
removes_itself(Body, Checked) ->
    Name = beamtalk_test_unique:atom("Bt7203Own"),
    {ok, _} = beamtalk_test_boot:with_app_env(
        beamtalk_compiler, constructor_check, Checked, fun() ->
            eval(["Value subclass: ", atom_to_list(Name), "\n  class startLink => ", Body])
        end
    ),
    try
        beamtalk_class_dispatch:class_send(Name, startLink, [])
    after
        ?assertNot(beamtalk_class_registry:class_exists(Name))
    end.

edits_itself(Edit, Selector, How) ->
    Name = beamtalk_test_unique:atom("Bt6714Own"),
    New = beamtalk_test_unique:atom("Bt6714Moved"),
    ok = define(Name),
    Args =
        case Selector of
            startLink -> [];
            _ -> [New]
        end,
    Send = fun() ->
        beamtalk_message_dispatch:send(beamtalk_class_object:new(Name), Selector, Args)
    end,
    %% The answer is the class itself and the process that ran the method.
    {Sender, [Class, Ran]} = in_worker(fun() ->
        case How of
            "alone" ->
                {self(), Send()};
            "inside an edit" ->
                {ok, Answer} = beamtalk_workspace_edit_executor:run(#{keys => []}, fun() ->
                    {self(), Send()}
                end),
                Answer
        end
    end),
    Now =
        case Edit of
            rename -> New;
            compile -> Name
        end,
    ?assertEqual(beamtalk_class_object:new(Now), Class),
    ?assertEqual(Now =:= Name, beamtalk_class_registry:class_exists(Name)),
    ?assertEqual(Sender, Ran),
    ?assertEqual(
        Edit =:= compile,
        lists:member(w, beamtalk_object_class:local_instance_methods(Now))
    ),
    ?assertEqual({ok, 1}, eval([atom_to_list(Now), " new v"])),
    nil = beamtalk_behaviour_intrinsics:classRemoveFromSystemByName(Now),
    ok.

%%% Helpers

define(Name) ->
    {ok, _} = eval([
        "Value subclass: ",
        atom_to_list(Name),
        "\n"
        "  v => 1\n"
        "  class moveTo: aName => #((self renameTo: aName), Erlang erlang self)\n"
        "  class patch: aName => #((self compile: #w source: \"w => 2\"), Erlang erlang self)\n"
        "  class startLink: aName => #((self renameTo: aName), Erlang erlang self)\n"
        "  class startLink => #((self compile: #w source: \"w => 2\"), Erlang erlang self)"
    ]),
    ok.

eval(Code) ->
    case
        beamtalk_repl_eval:do_eval(
            unicode:characters_to_list(iolist_to_binary(Code)), beamtalk_repl_state:new()
        )
    of
        {ok, Value, _, _, _} -> {ok, Value};
        Error -> Error
    end.

%% `Fun`'s answer, from a process of its own: an edit that waited on itself fails here, by name.
in_worker(Fun) ->
    {Pid, Ref} = spawn_monitor(fun() -> exit({answer, Fun()}) end),
    receive
        {'DOWN', Ref, process, Pid, {answer, Answer}} -> Answer;
        {'DOWN', Ref, process, Pid, Reason} -> erlang:error(Reason)
    after 4000 -> erlang:error({waits, erlang:process_info(Pid, current_stacktrace)})
    end.

setup() ->
    {ok, _} = beamtalk_test_boot:start_app(beamtalk_runtime),
    ok = beamtalk_test_boot:boot_real_stdlib('Value'),
    beamtalk_test_boot:compiler(),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    ChangelogWs = beamtalk_test_fs:start_changelog_workspace(),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    %% A directory of its own: a rename reads every source file of the project.
    ProjDir = beamtalk_test_fs:tmp_dir("own_class"),
    {ok, Meta} = beamtalk_workspace_meta:start_link(#{
        workspace_id => <<"own_class_ws">>,
        project_path => list_to_binary(ProjDir),
        created_at => erlang:system_time(second),
        mode => run
    }),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_edit_executor),
    beamtalk_test_proc:stop_registered(beamtalk_workspace_install_job_sup),
    {ok, Sup} = beamtalk_workspace_install_job_sup:start_link(),
    {ok, Executor} = beamtalk_workspace_edit_executor:start_link(),
    #{changelog_ws => ChangelogWs, proj_dir => ProjDir, servers => [Executor, Sup, Meta]}.

teardown(#{changelog_ws := ChangelogWs, proj_dir := ProjDir, servers := Servers}) ->
    lists:foreach(fun beamtalk_test_proc:shutdown/1, Servers),
    beamtalk_test_fs:rm_rf(ProjDir),
    beamtalk_test_fs:stop_changelog_workspace(ChangelogWs),
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear().
