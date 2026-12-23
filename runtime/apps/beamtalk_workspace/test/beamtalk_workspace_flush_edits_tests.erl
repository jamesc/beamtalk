%% Copyright 2026 James Casey
%% SPDX-License-Identifier: Apache-2.0

-module(beamtalk_workspace_flush_edits_tests).

-moduledoc """
What `Workspace flush` writes for a live method edit, over the whole table of
ways to make one (ADR 0082).

Each case edits a class loaded from a real `.bt` file through one of the three
doors a user has (`>>`, `compile:source:` and the `save-method` op that the
LiveView IDE and MCP send), flushes, and checks:

  - the file's exact bytes,
  - that no entry is left pending,
  - that reloading the file gives the methods and answers the live class had.

`beamtalk_workspace_flush_tests` covers the splice itself with hand-built
entries; the entries here are the ones the real install path records.
""".

-include_lib("eunit/include/eunit.hrl").

%%====================================================================
%% Fixtures
%%====================================================================

flush_edits_test_() ->
    {setup, fun suite_setup/0, fun suite_teardown/1,
        {foreach, fun case_setup/0, fun case_teardown/1, [
            fun modified_method_keeps_its_side/1,
            fun new_method_keeps_its_side/1,
            fun one_selector_on_both_sides/1,
            fun modifiers_and_comments_stay_with_a_class_side_method/1,
            fun method_defined_after_the_class_body/1
        ]}}.

suite_setup() ->
    beamtalk_test_boot:compiler(),
    ok = beamtalk_test_boot:boot_real_stdlib('Value'),
    ok = beamtalk_test_wait:class('Value'),
    ok = beamtalk_capability:set(#{mode => workspace, include_compiler => true}),
    ok = beamtalk_workspace_callback:register(beamtalk_workspace_callback_impl),
    ok.

suite_teardown(_) ->
    ok = beamtalk_workspace_callback:unregister(),
    ok = beamtalk_capability:clear(),
    _ = application:stop(beamtalk_compiler),
    ok.

case_setup() ->
    {WorkspaceId, _Home, _OldHome} = Handle = beamtalk_test_fs:start_changelog_workspace(),
    Project = beamtalk_test_fs:tmp_dir("flush_edits"),
    ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    {ok, _} = beamtalk_workspace_meta:start_link(#{
        workspace_id => WorkspaceId,
        project_path => list_to_binary(Project),
        created_at => erlang:system_time(second)
    }),
    #{handle => Handle, project => Project, unique => beamtalk_test_unique:id()}.

case_teardown(#{handle := Handle, project := Project}) ->
    ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
    ok = beamtalk_test_fs:stop_changelog_workspace(Handle),
    beamtalk_test_fs:rm_rf(Project).

%%====================================================================
%% Which side, through which door
%%====================================================================

%% `make` exists on both sides, so writing to the wrong one is visible in the
%% bytes as well as after the reload.
modified_method_keeps_its_side(Ctx) ->
    [
        edit_case(
            Ctx,
            {Door, Side, Form},
            ["  make => 1\n", "\n", "  class make => 2\n"],
            [{Door, Side, "make", Form, "3"}],
            case Side of
                instance -> ["  make => 3\n", "\n", "  class make => 2\n"];
                class -> ["  make => 1\n", "\n", "  class make => 3\n"]
            end
        )
     || {Door, Side, Form} <- doors()
    ].

new_method_keeps_its_side(Ctx) ->
    [
        edit_case(
            Ctx,
            {Door, Side, Form},
            ["  one => 1\n"],
            [{Door, Side, "build", Form, "4"}],
            ["  one => 1\n", "\n", ["  ", side_prefix(Side), "build => 4\n"]]
        )
     || {Door, Side, Form} <- doors()
    ].

%% Two new methods with one selector are two targets: neither entry shadows the
%% other, and each is written with its own side.
one_selector_on_both_sides(Ctx) ->
    edit_case(
        Ctx,
        both_sides,
        ["  one => 1\n"],
        [
            {compile_source, class, "build", bare, "4"},
            {compile_source, instance, "build", bare, "5"}
        ],
        ["  one => 1\n", "\n", "  build => 5\n", "\n", "  class build => 4\n"]
    ).

%% `class` goes after the doc comment and before `sealed`.
modifiers_and_comments_stay_with_a_class_side_method(Ctx) ->
    edit_case(
        Ctx,
        modifiers,
        ["  class make => 1\n"],
        [
            {source, class, "make", "/// Makes one.\nsealed make -> Integer => 3"},
            {source, class, "build:", "build: n :: Integer => n + 4"}
        ],
        [
            "  /// Makes one.\n",
            "  class sealed make -> Integer => 3\n",
            "\n",
            "  class build: n :: Integer => n + 4\n"
        ]
    ).

%% A method written as `Thing class >> make => ...` after the class body is part
%% of the class. Its whole definition is replaced, and the replacement still
%% says which side it is on. (The compiler allows one class per file, so this is
%% the only other place a class's method can stand.)
method_defined_after_the_class_body(#{project := Project, unique := U}) ->
    Class = "FlushAfter" ++ U,
    Path = filename:join(Project, Class ++ ".bt"),
    Before = [class_source(Class, ["  one => 1\n"]), "\n"],
    load(Path, iolist_to_binary([Before, Class, " class >> make => 2\n"])),
    save(compile_source, Class, class, "make", "3"),
    check("after the class body", Class, Path, iolist_to_binary([Before, "class make => 3\n"])).

%%====================================================================
%% The case driver
%%====================================================================

%% Every door with every form of source it takes: `>>` always carries a header,
%% the other two take a bare body, a header without its side, or (class side)
%% a header that says `class`.
doors() ->
    [
        {Door, Side, Form}
     || Side <- [instance, class],
        {Door, Forms} <- [
            {patch, [header]},
            {compile_source, [bare, header, sided_header]},
            {save_op, [bare, header, sided_header]}
        ],
        Form <- Forms,
        not (Side =:= instance andalso Form =:= sided_header)
    ].

%% Load a class with `Members`, make `Edits`, flush, and compare the file with
%% the class with `Expected` members. The live and the reloaded class must have
%% the same methods with the same answers.
edit_case(#{project := Project, unique := U}, Label, Members, Edits, Expected) ->
    Class = "FlushEdit" ++ U ++ "x" ++ integer_to_list(erlang:phash2(Label)),
    Path = filename:join(Project, Class ++ ".bt"),
    load(Path, class_source(Class, Members)),
    lists:foreach(fun(Edit) -> edit(Class, Edit) end, Edits),
    Name = lists:flatten(io_lib:format("~0p", [Label])),
    check(Name, Class, Path, class_source(Class, Expected)).

%% Flush, then compare the file with `Expected`, and what reloading it gives
%% with what was live before the flush.
check(Name, Class, Path, Expected) ->
    Live = methods(Class),
    flush(),
    {ok, After} = file:read_file(Path),
    Pending = beamtalk_workspace_changelog:active_entries(),
    reload(Path),
    Reloaded = methods(Class),
    [
        {Name ++ " bytes", ?_assertEqual(Expected, After)},
        {Name ++ " pending", ?_assertEqual([], Pending)},
        {Name ++ " reload", ?_assertEqual(Live, Reloaded)}
    ].

class_source(Class, Members) ->
    iolist_to_binary(["Value subclass: ", Class, "\n\n", Members]).

side_prefix(class) -> "class ";
side_prefix(instance) -> "".

edit(Class, {source, Side, Selector, Source}) ->
    save(compile_source, Class, Side, Selector, Source);
edit(Class, {Door, Side, Selector, Form, Body}) ->
    save(Door, Class, Side, Selector, source(Form, Side, Selector, Body)).

source(bare, _Side, _Selector, Body) -> Body;
source(header, _Side, Selector, Body) -> Selector ++ " => " ++ Body;
source(sided_header, Side, Selector, Body) -> side_prefix(Side) ++ Selector ++ " => " ++ Body.

%% One live edit through a door.
save(patch, Class, Side, _Selector, Source) ->
    eval(receiver(Class, Side) ++ " >> " ++ Source);
save(compile_source, Class, Side, Selector, Source) ->
    Self = class_object(Class, Side),
    Self = beamtalk_class_refactor:classCompileSource(
        Self, list_to_atom(Selector), list_to_binary(Source)
    );
save(save_op, Class, Side, Selector, Source) ->
    {value, _} = beamtalk_repl_ops_edit:handle_term(
        <<"save-method">>,
        #{
            <<"class">> => list_to_binary(Class),
            <<"selector">> => list_to_binary(Selector),
            <<"source">> => list_to_binary(Source),
            <<"side">> => atom_to_binary(Side)
        },
        undefined,
        self()
    ).

receiver(Class, instance) -> Class;
receiver(Class, class) -> Class ++ " class".

class_object(Class, Side) ->
    Name = list_to_atom(Class),
    Pid = beamtalk_runtime_api:whereis_class(Name),
    case Side of
        instance -> beamtalk_class_object:new(Name, Pid);
        class -> beamtalk_class_object:new_meta(Name, Pid)
    end.

eval(Expression) ->
    {ok, Value, _, _, _} = beamtalk_repl_eval:do_eval(Expression, beamtalk_repl_state:new()),
    Value.

flush() ->
    {ok, #{conflicts := []}} = beamtalk_workspace_flush:flush(),
    ok.

load(Path, Source) ->
    ok = file:write_file(Path, Source),
    reload(Path).

%% The file is the only input: what the workspace held for its classes is
%% replaced by the file's text.
reload(Path) ->
    {ok, _, _} = beamtalk_repl_loader:handle_load(
        Path, beamtalk_repl_state:new(), beamtalk_repl_compiler:build_class_indexes()
    ),
    ok.

%% The class's own methods on each side with the answers of the unary ones.
methods(Class) ->
    Pid = beamtalk_runtime_api:whereis_class(list_to_atom(Class)),
    #{
        instance => answers(
            Class ++ " new ", beamtalk_runtime_api:local_instance_methods(Pid)
        ),
        class => answers(Class ++ " ", beamtalk_runtime_api:local_class_methods(Pid))
    }.

answers(Receiver, Selectors) ->
    lists:sort([
        case lists:member($:, atom_to_list(Selector)) of
            true -> {Selector, keyword};
            false -> {Selector, eval(Receiver ++ atom_to_list(Selector))}
        end
     || Selector <- Selectors
    ]).
