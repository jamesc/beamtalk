%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_flush_test_helpers).

-moduledoc """
The fixture, the edits and the flushes that `beamtalk_workspace_flush_renamed_edits_tests`,
`beamtalk_workspace_flush_edit_rename_orders_tests`,
`beamtalk_workspace_flush_conflict_advice_tests`,
`beamtalk_workspace_flush_two_class_orders_tests` and `beamtalk_workspace_flush_format_tests`
share.
""".

-include_lib("eunit/include/eunit.hrl").

-export([
    accounted/1,
    caller/2,
    eval/1,
    fixture/1,
    follow_advice/1,
    in_steps/0,
    load/2,
    methods/2,
    rename_class/2,
    pending_seqs/0,
    revert/3,
    save/4,
    sequence_name/1,
    start_text/2,
    step/4,
    text/3,
    undo/3,
    with_failing/4
]).

%% The test `Cases`, each a function of the context `case_setup/0` returns, that answers a named
%% test, a list of them, or a `setup` fixture of its own.
fixture(Cases) ->
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun case_setup/0, fun case_teardown/1, [
            fun(Ctx) -> cleaned(Case(Ctx), Ctx) end
         || Case <- Cases
        ]}}.

%% Each test takes its classes and files away again. A compile, a load and a rename look at
%% every class there is, so with those of all earlier tests the last of 120 took 1.7 times
%% as long as the first (BT-7332).
cleaned(Tests, Ctx) when is_list(Tests) ->
    [cleaned(Test, Ctx) || Test <- Tests];
cleaned({Name, Test}, #{project := Project, classes := Classes}) when is_function(Test, 0) ->
    {Name, fun() ->
        try
            Test()
        after
            ok = beamtalk_test_class:remove_since(Classes),
            beamtalk_test_fs:rm_rf(Project),
            ok = file:make_dir(Project)
        end
    end};
%% A fixture of a case's own: `case_teardown/1` cleans up after it.
cleaned(Fixture, _Ctx) when element(1, Fixture) =:= setup ->
    Fixture.

suite_setup() ->
    ok = beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Value'),
    ok = beamtalk_test_wait:class('Value'),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    beamtalk_test_boot:without_optimiser().

suite_teardown(Options) ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear(),
    ok = beamtalk_test_boot:stop_compiler(Options).

case_setup() ->
    {WorkspaceId, _Home, _OldHome} = Handle = beamtalk_test_fs:start_changelog_workspace(),
    Project = beamtalk_test_fs:tmp_dir("flush_renamed"),
    ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WorkspaceId,
        project_path => list_to_binary(Project),
        created_at => erlang:system_time(second)
    }),
    #{
        handle => Handle,
        project => Project,
        unique => beamtalk_test_unique:id(),
        classes => beamtalk_test_class:live_names()
    }.

case_teardown(#{handle := Handle, project := Project, classes := Classes}) ->
    try
        ok = beamtalk_test_class:remove_since(Classes)
    after
        ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
        ok = beamtalk_test_fs:stop_changelog_workspace(Handle),
        beamtalk_test_fs:rm_rf(Project)
    end.

%% Edits first. An edit or method rename from before another rename goes before it, as
%% the conflicts say.
in_steps() ->
    [
        accounted(fun beamtalk_workspace_flush:flush/0),
        beamtalk_workspace_flush:flush('rename-method', true),
        accounted(fun beamtalk_workspace_flush:flush/0),
        #{conflicts := []} = accounted(fun beamtalk_workspace_flush:flush_including_destructive/0)
    ].

%% Flush what `Filter` takes, and what the conflict says, in turns until there is none.
follow_advice(Filter) ->
    Command =
        case Filter of
            all ->
                "Workspace flushIncludingDestructive";
            _ ->
                lists:flatten(
                    io_lib:format("Workspace flush: #'~ts' confirmDestructive: true", [Filter])
                )
        end,
    follow_advice(Command, Command, 9, []).

follow_advice(_Command, _All, 0, Done) ->
    error({advice_does_not_help, lists:reverse(Done)});
follow_advice(Command, All, Tries, Done) ->
    #{conflicts := Conflicts} = eval(Command),
    case Conflicts of
        [] when Command =:= All ->
            ok;
        [] ->
            follow_advice(All, All, Tries - 1, [Command | Done]);
        [#{detail := {beamtalk_string, Detail}} | _] ->
            follow_advice(advice(Detail), All, Tries - 1, [{Command, Detail} | Done])
    end.

%% The command that the text of a conflict gives.
advice(Detail) ->
    {{match, [Command]}, _} =
        {re:run(Detail, "`(Workspace [^`]*)`", [{capture, all_but_first, list}]), Detail},
    Command.

%% Flush, and check that every entry pending before is marked or named.
accounted(Flush) ->
    Before = pending_seqs(),
    {ok, #{skipped := Skipped, conflicts := Conflicts} = Summary} = Flush(),
    Named =
        [Seq || #{seq := Seq} <- Skipped] ++
            lists:append([Seqs || #{seqs := Seqs} <- Conflicts]),
    StillPending = pending_seqs(),
    ?assertEqual([], (Before -- StillPending) -- (Before -- Named)),
    case Conflicts of
        [] ->
            Shadowed = [
                Seq
             || {Seq, Key} <- pending_keys(),
                lists:any(fun({S, K}) -> K =:= Key andalso S > Seq end, pending_keys())
            ],
            ?assertEqual([], (StillPending -- Named) -- Shadowed);
        _ ->
            %% A conflict stops the whole flush.
            ?assertEqual(Before, StillPending)
    end,
    Summary.

pending_seqs() ->
    [Seq || {Seq, _} <- pending_keys()].

pending_keys() ->
    [
        {beamtalk_workspace_changelog:entry_seq(E), beamtalk_workspace_changelog:shadow_key(E)}
     || E <- beamtalk_workspace_changelog:active_entries()
    ].

sequence_name(Parts) ->
    lists:flatten(lists:join(" ", [io_lib:format("~0p", [P]) || P <- Parts])).

start_text(Class, Side) ->
    text(Class, Side, [{"aa", "1"}, {"sum", caller(Side, "aa")}]).

caller(_Side, Selector) ->
    "self " ++ Selector ++ " + 1".

text(Class, Side, Methods) ->
    iolist_to_binary([
        ["Value subclass: ", Class, "\n"],
        [["\n  ", side_prefix(Side), Selector, " => ", Body, "\n"] || {Selector, Body} <- Methods]
    ]).

side_prefix(class) -> "class ";
side_prefix(instance) -> "".

%% The edits call what `>>`, `removeSelector:` and `renameSelector:to:` run, as compiling and
%% loading a module for each expression took most of their time. The expressions themselves
%% are `beamtalk_workspace_flush_edits_tests`' and `tests/repl-protocol`'s.
step(Class, Side, {save, Selector}, Value) ->
    save(Class, Side, atom_to_list(Selector), integer_to_list(Value));
step(Class, Side, {remove, Selector}, _Value) ->
    beamtalk_class_refactor:classRemoveSelector(class_object(Class, Side), Selector);
step(Class, Side, {rename, Old, New}, _Value) ->
    beamtalk_selector_refactor:classRenameSelector(class_object(Class, Side), Old, New).

save(Class, Side, Selector, Body) ->
    beamtalk_class_refactor:classCompileSource(
        class_object(Class, Side),
        list_to_atom(Selector),
        list_to_binary([Selector, " => ", Body])
    ).

undo(Class, Selector, Side) ->
    {ok, _} = revert(Class, Selector, Side).

revert(Class, Selector, Side) ->
    beamtalk_workspace_revert:revert_method(
        list_to_binary(Class), atom_to_binary(Selector), atom_to_binary(Side)
    ).

rename_class(Class, New) ->
    beamtalk_class_refactor:classRenameTo(class_object(Class, instance), list_to_atom(New)).

class_object(Class, instance) -> beamtalk_class_object:new(list_to_atom(Class));
class_object(Class, class) -> beamtalk_class_object:new_meta(list_to_atom(Class)).

eval(Expression) ->
    {ok, Value, _, _, _} = beamtalk_repl_eval:do_eval(
        lists:flatten(Expression), beamtalk_repl_state:new()
    ),
    Value.

load(Path, Source) ->
    ok = file:write_file(Path, Source),
    {ok, _, _} = beamtalk_repl_loader:handle_load(
        Path, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
    ),
    ok.

%% The class's own methods on `Side` with their answers. `sum` has no answer while
%% the method it calls is removed.
methods(Class, Side) ->
    ClassName = list_to_atom(Class),
    ClassObject = beamtalk_class_registry:resolve_class_object(ClassName),
    {Receiver, Selectors} =
        case Side of
            instance ->
                {
                    beamtalk_message_dispatch:send(ClassObject, new, []),
                    beamtalk_runtime_api:local_instance_methods(ClassName)
                };
            class ->
                {ClassObject, beamtalk_runtime_api:local_class_methods(ClassName)}
        end,
    lists:sort([{Selector, answer(Receiver, Selector)} || Selector <- Selectors]).

answer(Receiver, Selector) ->
    try
        beamtalk_message_dispatch:send(Receiver, Selector, [])
    catch
        error:_ -> no_answer
    end.

%% Run `Fun` while `Module:Function` fails, for the path given as its last
%% argument or for `any`.
with_failing(Module, Function, Target, Fun) ->
    ok = meck:new(Module, [passthrough]),
    try
        Answer = fun(Args, Path) ->
            case Target =:= any orelse iolist_to_binary(Path) =:= iolist_to_binary(Target) of
                true -> {error, enospc};
                false -> meck:passthrough(Args)
            end
        end,
        ok =
            case Function of
                %% The flush commits with a helper as the first argument.
                commit -> meck:expect(Module, commit, fun(H, A, B) -> Answer([H, A, B], B) end);
                _ -> meck:expect(Module, Function, fun(A, B) -> Answer([A, B], B) end)
            end,
        Fun()
    after
        meck:unload(Module)
    end.
