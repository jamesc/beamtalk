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
            fun a_changed_method_keeps_its_doc_comment/1,
            fun a_doc_comment_is_replaced_or_deleted_on_request/1,
            fun a_whole_text_from_the_editor_keeps_what_it_shows/1,
            fun a_provided_method_keeps_its_doc_comment/1,
            fun an_undo_brings_back_the_doc_comment/1,
            fun new_method_goes_to_the_end_of_the_class_body/1,
            fun new_methods_keep_their_order/1,
            fun new_method_in_a_protocol/1,
            fun extension_stays_an_extension/1,
            fun extension_and_new_method_together/1,
            fun undone_extension_patch/1,
            fun removed_before_it_was_flushed/1,
            fun removed_from_the_file/1,
            fun methods_on_one_line/1,
            fun class_typed_on_one_line/1,
            fun protocol_on_one_line/1,
            fun rename_on_a_shared_line/1,
            fun extensions_on_one_line/1,
            fun a_changed_method_leaves_the_others_on_its_line/1,
            fun edits_of_an_unsaved_class_are_saved_with_it/1,
            fun unsaved_class_with_a_relative_path/1,
            fun unsaved_class_in_a_linked_project/1,
            fun flush_that_leaves_out_an_unsaved_class/1,
            fun undo_in_an_unsaved_class/1,
            fun rename_in_an_unsaved_class/1,
            fun flush_reports_what_it_cannot_write/1,
            fun older_patch_is_not_written_for_one_that_cannot_be/1
        ]}}.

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
    Project = beamtalk_test_fs:tmp_dir("flush_edits"),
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
            added(Side, "  one => 1\n", "build => 4\n")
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
        ["  class build => 4\n", "\n", "  one => 1\n", "\n", "  build => 5\n"]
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

%% A new text without a `///` comment or an `@expect` says nothing about those that stand
%% above the method (BT-7103). They stay, in the class as well, and with a flush after
%% each change. A bare body says nothing about the header either.
a_changed_method_keeps_its_doc_comment(Ctx) ->
    Above = "  // A note.\n  /// Make one.\n  ///\n  /// It is new.\n  @expect unused\n",
    Before = ["  /// One.\n  one => 1\n\n"],
    After = ["\n  /// Two.\n  two => 2\n"],
    [
        begin
            Header = [
                "  ",
                side_prefix(Side),
                case Form of
                    bare -> "sealed make -> Integer => ";
                    _ -> "make => "
                end
            ],
            Text = fun(Body) -> [Before, Above, Header, Body, "\n", After] end,
            edit_case(
                Ctx,
                {documented, Door, Side, Form},
                Text("2"),
                [{Door, Side, "make", Form, "3"}, flush, {Door, Side, "make", Form, "4"}],
                Text("4")
            )
        end
     || {Door, Side, Form} <- doors(),
        %% One text for the compiler, as `header`.
        Form =/= sided_header
    ] ++
        [
            file_case(
                Ctx,
                {documented_extension, Side},
                ["  one => 1\n\n/// Make one.\n", Header, " >> make => 2\n"],
                [{compile_source, Side, "make", header, "3"}],
                ["  one => 1\n\n/// Make one.\n", Header, " >> make => 3\n"]
            )
         || Side <- [instance, class],
            Header <- [string:trim("CLASS " ++ side_prefix(Side))]
        ] ++
        [
            file_case(
                Ctx,
                {extension_with_an_expect, Side},
                ["  one => 1\n\n/// Make one.\n", Header, " >> make => 2\n"],
                [
                    {compile_source, Side, "make", header, "3"},
                    {source, Side, "make", "@expect unused\nmake => 4"},
                    flush,
                    {compile_source, Side, "make", header, "5"},
                    flush,
                    {compile_source, Side, "make", header, "6"}
                ],
                ["  one => 1\n\n/// Make one.\n@expect unused\n", Header, " >> make => 6\n"]
            )
         || Side <- [instance, class],
            Header <- [string:trim("CLASS " ++ side_prefix(Side))]
        ] ++
        [
            edit_case(
                Ctx,
                removed_with_its_expect,
                [Before, Above, "  make => 2\n", After],
                [{remove, instance, "make"}],
                [Before, "  // A note.\n", After]
            ),
            edit_case(
                Ctx,
                comments_at_the_expect,
                ["  /// One.\n  @expect unused // Why.\n  // A note.\n  make => 2\n"],
                [{compile_source, instance, "make", header, "3"}],
                ["  // Why.\n  // A note.\n\n  /// One.\n  @expect unused\n  make => 3\n"]
            )
        ].

%% A new comment replaces the old one. Only a sender that started from the whole text of
%% the method, and says so with its version, deletes a comment by leaving it out.
a_doc_comment_is_replaced_or_deleted_on_request(Ctx) ->
    Old = "  /// Old.\n",
    [
        [
            edit_case(
                Ctx,
                {Label, Side},
                [Old, "  ", side_prefix(Side), "make => 2\n"],
                Edits,
                [Doc, "  ", side_prefix(Side), "make => 3\n"]
            )
         || {Label, Edits, Doc} <- [
                {replaced, [{source, Side, "make", "/// New.\nmake => 3"}], "  /// New.\n"},
                {replaced_over_a_bare_body, [{source, Side, "make", "/// New.\n3"}],
                    "  /// New.\n"},
                {replaced_then_kept,
                    [
                        {source, Side, "make", "/// New.\nmake => 1"},
                        {source, Side, "make", "make => 3"}
                    ],
                    "  /// New.\n"},
                {typed_above, [{typed, "/// New.\n", Side, "make => 3"}], "  /// New.\n"},
                {deleted, [{whole, Side, "make", "make => 3"}], ""},
                {whole_text_with_comment, [{whole, Side, "make", "/// New.\nmake => 3"}],
                    "  /// New.\n"}
            ]
        ]
     || Side <- [instance, class]
    ].

%% An editor deletes what it leaves out, so the text it starts from must have it all: from
%% the file, and after a change.
a_whole_text_from_the_editor_keeps_what_it_shows(Ctx) ->
    Text = fun(Side, Body) ->
        ["  /// Make.\n  @expect unused\n  ", side_prefix(Side), "make => ", Body, "\n"]
    end,
    [
        edit_case(
            Ctx,
            {edited_as_shown, Side},
            Text(Side, "2"),
            [
                {as_shown, Side, "make", "2", "3"},
                {compile_source, Side, "make", bare, "4"},
                {as_shown, Side, "make", "4", "5"}
            ],
            Text(Side, "5")
        )
     || Side <- [instance, class]
    ].

%% The provided methods of a protocol follow the same rule.
a_provided_method_keeps_its_doc_comment(#{project := Project, unique := U}) ->
    [
        begin
            Protocol = "FlushDocProtocol" ++ Label ++ U,
            Path = filename:join(Project, Protocol ++ ".bt"),
            Text = fun(Doc, Body) ->
                iolist_to_binary([
                    "Protocol define: ", Protocol, "\n\n", Doc, "  one => ", Body, "\n"
                ])
            end,
            load(Path, Text("  /// One.\n", "1")),
            Edit(Protocol),
            flush(),
            {ok, After} = file:read_file(Path),
            [
                {Label, ?_assertEqual(Text(Doc, "2"), After)},
                ?_assertEqual(ok, reload(Path))
            ]
        end
     || {Label, Edit, Doc} <- [
            {"Kept", fun(P) -> eval(P ++ " >> one => 2") end, "  /// One.\n"},
            {"Bare", fun(P) -> save(save_op, P, instance, "one", "2") end, "  /// One.\n"},
            {"Replaced", fun(P) -> eval("/// New.\n" ++ P ++ " >> one => 2") end, "  /// New.\n"}
        ]
    ].

%% An undo installs the text that was there, comment included or not.
an_undo_brings_back_the_doc_comment(#{project := Project, unique := U}) ->
    [
        begin
            Class = "FlushDocUndo" ++ Label ++ atom_to_list(Side) ++ U,
            Path = filename:join(Project, Class ++ ".bt"),
            Source = class_source(Class, [Doc, "  ", side_prefix(Side), "make => 2\n"]),
            load(Path, Source),
            save(compile_source, Class, Side, "make", Edit),
            {ok, _} = beamtalk_workspace_revert:revert_method(
                list_to_binary(Class), <<"make">>, Side
            ),
            check("undo " ++ Label, Class, Path, Source)
        end
     || Side <- [instance, class],
        {Label, Doc, Edit} <- [
            {"Kept", "  /// Old.\n", "make => 3"},
            {"Replaced", "  /// Old.\n", "/// New.\nmake => 3"},
            {"Added", "", "/// New.\nmake => 3"}
        ]
    ].

%%====================================================================
%% Several methods on one line (BT-7129, BT-7141)
%%====================================================================

%% A removal leaves the rest of the line. A changed method gets lines of its own, so that a
%% comment in it can't take in the next method.
methods_on_one_line(#{project := Project, unique := U}) ->
    Line = " one => 1. class two => 2. three => 3\n",
    Below = " one => 1. class two => 2 // Two.\n  three => 3\n",
    Own = "\n  one => 1. class two => \"2. x\". three => 3\n  four => 4\n",
    [
        begin
            Class = lists:concat(["FlushLine", N, "x", U]),
            Path = filename:join(Project, Class ++ ".bt"),
            Text = fun(Rest) -> iolist_to_binary(["Value subclass: ", Class, Rest]) end,
            load(Path, Text(Members)),
            lists:foreach(fun(Edit) -> edit(Class, Edit) end, Edits),
            check(lists:flatten(io_lib:format("~0p", [Edits])), Class, Path, Text(Expected))
        end
     || {N, {Members, Edits, Expected}} <- lists:enumerate([
            {Line, [{remove, instance, "one"}], " class two => 2. three => 3\n"},
            {Line, [{remove, class, "two"}], " one => 1. three => 3\n"},
            {Line, [{remove, instance, "three"}], " one => 1. class two => 2. \n"},
            {Line, [{remove, instance, "one"}, {remove, instance, "three"}], " class two => 2. \n"},
            {Below, [{remove, class, "two"}], " one => 1. \n  three => 3\n"},
            {
                Line,
                [{source, instance, "one", "one => 5 // Five."}],
                " \n  one => 5  // Five.\n  class two => 2. three => 3\n"
            },
            {
                Line,
                [{source, class, "two", "/// Two.\ntwo => 5"}],
                " one => 1. \n  /// Two.\n  class two => 5\n  three => 3\n"
            },
            %% The class of BT-7141: the header has a line of its own.
            {Own, [{remove, instance, "one"}],
                "\n  class two => \"2. x\". three => 3\n  four => 4\n"},
            {Own, [{remove, class, "two"}], "\n  one => 1. three => 3\n  four => 4\n"},
            {Own, [{remove, instance, "three"}],
                "\n  one => 1. class two => \"2. x\". \n  four => 4\n"},
            {
                Own,
                [{source, instance, "one", "one => 5"}],
                "\n  one => 5\n  class two => \"2. x\". three => 3\n  four => 4\n"
            },
            {
                Own,
                [{source, class, "two", "two => 5"}],
                "\n  one => 1. \n  class two => 5\n  three => 3\n  four => 4\n"
            },
            {
                Own,
                [{source, instance, "five", "five => 5"}],
                "\n  one => 1. class two => \"2. x\". three => 3\n  four => 4\n\n  five => 5\n"
            },
            %% The line can be the last one of a long body, or end in a cast.
            {
                "\n  one =>\n    3. two => 2\n  three => 3\n",
                [{source, instance, "two", "two => 5"}],
                "\n  one =>\n    3. \n  two => 5\n  three => 3\n"
            },
            {
                "\n  one =>\n    3. @expect unused two => 2\n  three => 3\n",
                [{source, instance, "two", "two => 5"}],
                "\n  one =>\n    3. \n  @expect unused\n  two => 5\n  three => 3\n"
            },
            %% Blank lines and comments in that body do not end the search for a member.
            {
                "\n  one =>\n    3\n\r\n// No.\n    4. @expect unused two => 2\n",
                [{source, instance, "two", "two => 5"}],
                "\n  one =>\n    3\n\r\n// No.\n    4. \n  @expect unused\n  two => 5\n"
            },
            {
                "\n    one =>\n      3\n\r\n// No.\n      4. two => 2\n",
                [{source, instance, "two", "two => 5"}],
                "\n    one =>\n      3\n\r\n// No.\n      4. \n    two => 5\n"
            },
            {
                "\n  one => 1\n  poke => self foo!\n  two => 2\n",
                [{remove, instance, "poke"}],
                "\n  one => 1\n  two => 2\n"
            },
            {
                "\n  one => 1\n  poke: x =>\n    x foo!  // Go.\n  two => 2\n",
                [{source, instance, "poke:", "poke: x => x bar!"}],
                "\n  one => 1\n  poke: x => x bar!\n  two => 2\n"
            },
            %% An undo before the flush leaves the file as it was.
            {Own, [{source, instance, "one", "one => 5"}, {undo, instance, "one"}], Own},
            {Own, [{source, class, "two", "two => 5"}, {undo, class, "two"}], Own},
            {Own, [{source, instance, "three", "three => 5"}, {undo, instance, "three"}], Own},
            {Own, [{remove, class, "two"}, {undo, class, "two"}], Own},
            {
                Line,
                [{source, instance, "three", "three => 5"}],
                " one => 1. class two => 2. \n  three => 5\n"
            },
            {
                Line,
                [{source, instance, "three", "three => 5"}, {remove, class, "two"}],
                " one => 1. \n  three => 5\n"
            }
        ])
    ].

class_typed_on_one_line(#{unique := U}) ->
    [
        begin
            Class = lists:concat(["FlushTyped", N, "x", U]),
            _ = eval("Value subclass: " ++ Class ++ " one => 1. class two => 2. three => 3"),
            edit(Class, Edit),
            {
                lists:flatten(io_lib:format("~0p", [Edit])),
                ?_assertEqual(#{instance => Instance, class => ClassSide}, methods(Class))
            }
        end
     || {N, {Edit, Instance, ClassSide}} <- lists:enumerate([
            {{remove, instance, "one"}, [{three, 3}], [{two, 2}]},
            {{remove, class, "two"}, [{one, 1}, {three, 3}], []},
            {{remove, instance, "three"}, [{one, 1}], [{two, 2}]},
            {{source, instance, "one", "one => 5 // Five."}, [{one, 5}, {three, 3}], [{two, 2}]}
        ])
    ].

%% The sites of a rename keep their place when a method before them on the line goes.
rename_on_a_shared_line(#{project := Project, unique := U}) ->
    Line = "\n  one => 1. two => self uno. uno => 3\n  four => self uno\n",
    %% What the rename changed has the line to itself before the rename is written (BT-7154).
    Alone = [
        {
            "\n  one => 1. two => self uno\n  uno => 3\n",
            [],
            [{remove, instance, "one"}],
            "\n  two => self tre\n  tre => 3\n"
        },
        {
            "\n  one => 1. two => self uno; uno\n  uno => 3\n",
            [],
            [{source, instance, "one", "one => 5"}],
            "\n  one => 5\n  two => self tre; tre\n  tre => 3\n"
        },
        {
            "\n  one => 1. uno => 3\n  two => self uno\n",
            [],
            [{remove, instance, "one"}],
            "\n  tre => 3\n  two => self tre\n"
        },
        {
            "\n  uno => 3. one => 1\n  two => self uno\n",
            [],
            [{remove, instance, "one"}],
            "\n  tre => 3. \n  two => self tre\n"
        }
    ],
    [
        begin
            Class = lists:concat(["FlushLineRename", N, "x", U]),
            Path = filename:join(Project, Class ++ ".bt"),
            Text = fun(Members) -> iolist_to_binary(["Value subclass: ", Class, Members]) end,
            load(Path, Text(Members0)),
            [edit(Class, Edit) || Edit <- Before],
            _ = beamtalk_selector_refactor:classRenameSelector(
                class_object(Class, instance), uno, tre
            ),
            [edit(Class, Edit) || Edit <- After],
            %% A flush with a rename takes no other edit of the file, so these go first.
            {ok, #{conflicts := []}} = beamtalk_workspace_flush:flush(),
            {ok, #{conflicts := Conflicts}} =
                beamtalk_workspace_flush:flush_including_destructive(),
            {ok, Written} = file:read_file(Path),
            {integer_to_list(N), ?_assertEqual({[], Text(Expected)}, {Conflicts, Written})}
        end
     || {N, {Members0, Before, After, Expected}} <- lists:enumerate(
            Alone ++
                [
                    {Line, B, A, E}
                 || {B, A, E} <- [
                        {[], [], "\n  one => 1. two => self tre. tre => 3\n  four => self tre\n"},
                        {
                            [],
                            [{remove, instance, "one"}],
                            "\n  two => self tre. tre => 3\n  four => self tre\n"
                        },
                        {
                            [{remove, instance, "one"}],
                            [],
                            "\n  two => self tre. tre => 3\n  four => self tre\n"
                        },
                        {
                            [],
                            [{remove, instance, "one"}, {remove, instance, "two"}],
                            "\n  tre => 3\n  four => self tre\n"
                        },
                        {
                            [],
                            [{source, instance, "one", "one => 5"}],
                            "\n  one => 5\n  two => self tre. tre => 3\n  four => self tre\n"
                        },
                        {
                            [],
                            [{source, instance, "two", "two => 5"}],
                            "\n  one => 1. \n  two => 5\n  tre => 3\n  four => self tre\n"
                        }
                    ]
                ]
        )
    ].

protocol_on_one_line(#{project := Project, unique := U}) ->
    [
        begin
            Protocol = lists:concat(["FlushLineProtocol", N, "x", U]),
            Path = filename:join(Project, Protocol ++ ".bt"),
            Text = fun(Members) -> iolist_to_binary(["Protocol define: ", Protocol, Members]) end,
            load(Path, Text(" one => 1. two => 2. three => 3\n")),
            Edit(Protocol),
            flush(),
            {ok, After} = file:read_file(Path),
            {integer_to_list(N), ?_assertEqual(Text(Expected), After)}
        end
     || {N, {Edit, Expected}} <- lists:enumerate([
            {fun(P) -> eval(P ++ " >> one => 5") end, " \n  one => 5\n  two => 2. three => 3\n"},
            {fun(P) -> eval(P ++ " >> two => 5") end, " one => 1. \n  two => 5\n  three => 3\n"},
            {fun(P) -> eval(P ++ " removeSelector: #one") end, " two => 2. three => 3\n"},
            {fun(P) -> eval(P ++ " removeSelector: #two") end, " one => 1. three => 3\n"},
            {fun(P) -> eval(P ++ " removeSelector: #three") end, " one => 1. two => 2. \n"}
        ])
    ].

%% Methods written outside the class body.
extensions_on_one_line(#{project := Project, unique := U}) ->
    [
        begin
            Class = lists:concat(["FlushLineExtension", N, "x", U]),
            Path = filename:join(Project, Class ++ ".bt"),
            Text = fun(Members) ->
                class_source(Class, ["  zero => 0\n\n", string:replace(Members, "C", Class, all)])
            end,
            load(Path, Text("C >> one => 1. C >> two => 2. C >> three => 3\n")),
            edit(Class, Edit),
            check(lists:flatten(io_lib:format("~0p", [Edit])), Class, Path, Text(Expected))
        end
     || {N, {Edit, Expected}} <- lists:enumerate([
            {{remove, instance, "one"}, "C >> two => 2. C >> three => 3\n"},
            {{remove, instance, "two"}, "C >> one => 1. C >> three => 3\n"},
            {{remove, instance, "three"}, "C >> one => 1. C >> two => 2. \n"},
            {
                {source, instance, "one", "one => 5"},
                "C >> one => 5\nC >> two => 2. C >> three => 3\n"
            },
            {
                {source, instance, "two", "two => 5"},
                "C >> one => 1. \nC >> two => 5\nC >> three => 3\n"
            }
        ])
    ].

%% Generated layouts: each method in turn is changed, and the others keep their text.
a_changed_method_leaves_the_others_on_its_line(_Ctx) ->
    One = {<<"one">>, instance, "one", "\"1. two => 2 // x\""},
    Long = {<<"one">>, instance, "one", "\n    3 foo.\n    4"},
    Cascade = {<<"one">>, instance, "one", "self foo; bar"},
    Two = {<<"two:">>, class, "class two: n", "n foo. ^n bar"},
    Expecting = {<<"two:">>, class, "@expect dnu class two: n", "n foo"},
    Three = {<<"three">>, instance, "three", "[:x | x. 3.5]"},
    Poke = {<<"three">>, instance, "three", "self foo!"},
    News = [
        fun(Header) -> [Header, " => 5 // n. z => 1"] end,
        fun(Header) -> ["/// New.\n", Header, " =>\n  a := 1\n  self foo: a!"] end
    ],
    Sources = [
        {Methods, layout(Head, Methods, First, Second, End)}
     || Methods <- [
            [One, Two, Three],
            [Long, Two, Three],
            [Cascade, Two, Poke],
            [Long, Expecting, Poke],
            [{<<"one">>, instance, "one", "self foo: 1!"}, Two, Poke],
            [Expecting, Cascade, Three]
        ],
        {Head, Indent} <- [
            {" ", "  "},
            {" ", "    "},
            {"\n  ", "  "},
            {"\n    ", "    "},
            {"\n\n  /// Doc.\n  ", "  "}
        ],
        %% A long body in a class with members at four spaces has to be deeper than them.
        not (lists:member(Long, Methods) andalso Indent =:= "    "),
        Between <- [["", "    ", ["\n\n", Indent], [" // n. z => 1\n", Indent]]],
        First <- Between,
        Second <- Between,
        End <- ["", "\n"]
    ],
    Wrong = [
        {Selector, Source, Changed}
     || {Methods, Source} <- Sources,
        {Selector, Side, Header, Body} = Changing <- Methods,
        New <- News,
        Changed <- [
            change_text(Source, Selector, Side, iolist_to_binary(New(Header))),
            %% And changed back, as an undo does.
            change_text(
                change_text(Source, Selector, Side, iolist_to_binary(New(Header))),
                Selector,
                Side,
                iolist_to_binary([Header, " => ", Body])
            )
        ],
        not (is_binary(Changed) andalso is_binary(text_of(Changed, Changing)) andalso
            text_in(Source, Methods -- [Changing]) =:= text_in(Changed, Methods -- [Changing]))
    ],
    [?_assertEqual(832, length(Sources)), ?_assertEqual([], Wrong)].

layout(Head, Methods, First, Second, End) ->
    [A, B, C] = [[Header, " => ", Body, ends(Body)] || {_, _, Header, Body} <- Methods],
    iolist_to_binary(["Value subclass: C", Head, A, First, B, Second, C, End]).

%% What ends a method before the next one on the line: a cast has its own `!`.
ends(Body) ->
    case lists:last(Body) of
        $! -> " ";
        _ -> ". "
    end.

%% The text of a class with one method changed, as a flush and the live class get it.
change_text(Source, Selector, Side, Method) ->
    maybe
        {ok, #{start := Start, 'end' := End} = Span, Replaced} ?=
            beamtalk_compiler:resolve_method_span(Source, <<"C">>, Selector, Side),
        {ok, New} ?=
            beamtalk_repl_loader_changelog_entries:drop_in(
                Method, Source, Span, Replaced, undefined
            ),
        <<Before:Start/binary, _:(End - Start)/binary, After/binary>> = Source,
        <<Before/binary, New/binary, After/binary>>
    end.

text_in(Source, Methods) ->
    [text_of(Source, Method) || Method <- Methods].

%% A method's text, without the space around it and the `.` that ends it.
text_of(Source, {Selector, Side, _, _}) ->
    case beamtalk_compiler:resolve_method_span(Source, <<"C">>, Selector, Side) of
        {ok, _Span, Text} -> string:trim(Text, both, " .\n");
        {error, _, _} = Error -> Error
    end.

%%====================================================================
%% Files with something after the class body
%%====================================================================

%% Whatever follows the class body stays behind the new method, byte for byte.
%% In a file that `beamtalk fmt` leaves as it is, a class-side method goes before the
%% instance ones, where `fmt` wants it (BT-7486). The other files get it at the end.
new_method_goes_to_the_end_of_the_class_body(Ctx) ->
    Formatted = [
        nothing,
        comment,
        alias,
        alias_with_comments,
        alias_without_blank_line,
        extension,
        class_extension,
        long_last_method
    ],
    [
        file_case(
            Ctx,
            {Label, Side},
            Members ++ Tail,
            [{compile_source, Side, "build", bare, "4"}],
            case Side =:= class andalso lists:member(Label, Formatted) of
                true -> [added(class, Members, "build => 4\n"), Expected];
                false -> [Members, Separator, "  ", side_prefix(Side), "build => 4\n", Expected]
            end
        )
     || Side <- [instance, class],
        {Label, Members, Tail, Separator, Expected} <- [
            {nothing, "  one => 1\n", "", "\n", ""},
            {no_newline, "  one => 1", "", "\n\n", ""},
            {blank_lines, "  one => 1\n", "\n\n", "\n", "\n\n"},
            {comment, "  one => 1\n", "\n// The end\n", "\n", "\n// The end\n"},
            {alias, "  one => 1\n", "\ntype Sign = #plus | #minus\n", "\n",
                "\ntype Sign = #plus | #minus\n"},
            {alias_with_comments, "  one => 1\n",
                "\n// Signs\n/// A sign.\ntype Sign = #plus | #minus\n", "\n",
                "\n// Signs\n/// A sign.\ntype Sign = #plus | #minus\n"},
            {alias_without_blank_line, "  one => 1\n", "type Sign = #plus | #minus\n", "\n",
                "\ntype Sign = #plus | #minus\n"},
            {extension, "  one => 1\n", "\nCLASS >> three => 3\n", "\n", "\nCLASS >> three => 3\n"},
            {class_extension, "  one => 1\n", "\nCLASS class >> three => 3\n", "\n",
                "\nCLASS class >> three => 3\n"},
            {comment_on_the_last_method, "  one => 1\n  // It is one.\n",
                "\ntype Sign = #plus | #minus\n", "\n", "\ntype Sign = #plus | #minus\n"},
            {long_last_method, "  one =>\n    a := 0\n    a + 1\n",
                "\ntype Sign = #plus | #minus\n", "\n", "\ntype Sign = #plus | #minus\n"},
            {class_method_last, "  class make => 1\n", "\ntype Sign = #plus | #minus\n", "\n",
                "\ntype Sign = #plus | #minus\n"},
            {field_only, "  field: size :: Integer = 0\n", "\ntype Sign = #plus | #minus\n", "\n",
                "\ntype Sign = #plus | #minus\n"},
            {empty_class, "", "type Sign = #plus | #minus\n", "", "\ntype Sign = #plus | #minus\n"},
            {empty_class_and_long_extension, "", "CLASS >> three =>\n    a := 2\n    a + 1\n", "",
                "\nCLASS >> three =>\n    a := 2\n    a + 1\n"}
        ]
    ].

new_methods_keep_their_order(Ctx) ->
    file_case(
        Ctx,
        order,
        "  one => 1\n\ntype Sign = #plus | #minus\n",
        [
            {compile_source, instance, "two", bare, "2"},
            {compile_source, class, "three", bare, "3"},
            {compile_source, instance, "one", bare, "11"},
            {compile_source, instance, "four", bare, "4"}
        ],
        "  class three => 3\n\n  one => 11\n\n  two => 2\n\n  four => 4\n"
        "\ntype Sign = #plus | #minus\n"
    ).

%% A protocol's provided methods are written the same way (ADR 0127).
new_method_in_a_protocol(#{project := Project, unique := U}) ->
    Protocol = "FlushProtocol" ++ U,
    Path = filename:join(Project, Protocol ++ ".bt"),
    Body = iolist_to_binary(["Protocol define: ", Protocol, "\n\n  one => 1\n"]),
    Alias = <<"\ntype Sign = #plus | #minus\n">>,
    load(Path, <<Body/binary, Alias/binary>>),
    _ = eval(Protocol ++ " >> two => 2"),
    flush(),
    {ok, After} = file:read_file(Path),
    [
        ?_assertEqual(<<Body/binary, "\n  two => 2\n", Alias/binary>>, After),
        ?_assertEqual(ok, reload(Path))
    ].

%% A method written as `Thing >> two => 2` after the class body is part of the
%% class. A patch replaces it where it stands, with its header. (The compiler
%% allows one class per file, so this is the only other place a class's method can
%% stand.)
extension_stays_an_extension(Ctx) ->
    [
        file_case(
            Ctx,
            {extension, Door, Side, Form, length(Between)},
            ["  one => 1\n\n", Between, Header, " >> make => 2\n"],
            [{Door, Side, "make", Form, "3"}],
            ["  one => 1\n\n", Between, Header, " >> make => 3\n"]
        )
     || {Door, Side, Form} <- doors(),
        Header <- [string:trim("CLASS " ++ side_prefix(Side))],
        Between <- ["", "CLASS >> two => 2\n\n", "type Sign = #plus | #minus\n\n"]
    ] ++
        [
            file_case(
                Ctx,
                {documented, Side},
                ["  one => 1\n\n/// Old.\n", Header, " >> make: n => n\n"],
                [{source, Side, "make:", "/// New.\nmake: n :: Integer -> Integer => n + 1"}],
                [
                    "  one => 1\n\n/// New.\n",
                    Header,
                    " >> make: n :: Integer -> Integer => n + 1\n"
                ]
            )
         || Side <- [instance, class],
            Header <- [string:trim("CLASS " ++ side_prefix(Side))]
        ].

extension_and_new_method_together(Ctx) ->
    file_case(
        Ctx,
        together,
        "  one => 1\nCLASS >> two => 2\n\nCLASS class >> make => 3\n",
        [
            {compile_source, instance, "extra", bare, "4"},
            {compile_source, instance, "two", bare, "22"},
            {compile_source, class, "make", bare, "33"},
            {compile_source, instance, "one", bare, "11"}
        ],
        "  one => 11\n\n  extra => 4\n\nCLASS >> two => 22\n\nCLASS class >> make => 33\n"
    ).

%% `ChangeLog revert:` re-installs the text that stood in the file.
undone_extension_patch(#{project := Project, unique := U}) ->
    [
        begin
            Class = "FlushUndo" ++ atom_to_list(Side) ++ U,
            Path = filename:join(Project, Class ++ ".bt"),
            Source = class_source(Class, [
                "  one => 1\n\n", Class, " ", side_prefix(Side), ">> make => 2\n"
            ]),
            load(Path, Source),
            save(compile_source, Class, Side, "make", "3"),
            {ok, _} = beamtalk_workspace_revert:revert_method(
                list_to_binary(Class), <<"make">>, Side
            ),
            check("undone extension patch", Class, Path, Source)
        end
     || Side <- [instance, class]
    ].

%%====================================================================
%% Methods that were removed, or never saved (BT-6901)
%%====================================================================

%% A method that never reached the file leaves nothing to write: neither the
%% addition nor a later patch of it (BT-6901).
removed_before_it_was_flushed(#{project := Project, unique := U} = Ctx) ->
    Members = ["  one => 1\n"],
    [
        [
            edit_case(
                Ctx,
                {removed, Door, Side, Form},
                Members,
                [
                    {Door, Side, "extra", Form, "3"},
                    {remove, Side, "extra"}
                ],
                Members
            )
         || {Door, Side, Form} <- doors()
        ],
        [
            [
                edit_case(
                    Ctx,
                    {patched_and_removed, Side},
                    Members,
                    [
                        {compile_source, Side, "extra", bare, "3"},
                        {save_op, Side, "extra", bare, "4"},
                        {remove, Side, "extra"}
                    ],
                    Members
                ),
                edit_case(
                    Ctx,
                    {added_again, Side},
                    Members,
                    [
                        {compile_source, Side, "extra", bare, "3"},
                        {remove, Side, "extra"},
                        {compile_source, Side, "extra", bare, "5"}
                    ],
                    added(Side, Members, "extra => 5\n")
                ),
                edit_case(
                    Ctx,
                    {other_side_stays, Side},
                    Members,
                    [
                        {compile_source, instance, "extra", bare, "3"},
                        {compile_source, class, "extra", bare, "3"},
                        {remove, Side, "extra"}
                    ],
                    added(other(Side), Members, "extra => 3\n")
                )
            ]
         || Side <- [instance, class]
        ],
        begin
            Class = "FlushAudit" ++ U,
            load(filename:join(Project, Class ++ ".bt"), class_source(Class, Members)),
            save(compile_source, Class, class, "extra", "3"),
            save(compile_source, Class, class, "extra", "4"),
            remove(Class, class, "extra"),
            {"the audit log keeps the retired entries",
                ?_assertEqual(
                    [{class, true}, {class, true}],
                    [
                        {
                            beamtalk_workspace_changelog:entry_kind(E),
                            beamtalk_workspace_changelog:entry_cancelled(E)
                        }
                     || E <- beamtalk_workspace_changelog:entries(),
                        beamtalk_workspace_changelog:entry_class(E) =:= list_to_binary(Class)
                    ]
                )}
        end
    ].

%% A method that is in the file is taken out of it, whether or not it was
%% patched first.
removed_from_the_file(Ctx) ->
    [
        edit_case(
            Ctx,
            {Label, Side},
            ["  one => 1\n", "\n", "  ", side_prefix(Side), "extra => 2\n"],
            Edits ++ [{remove, Side, "extra"}],
            case Side of
                instance -> ["  one => 1\n"];
                %% `beamtalk fmt` would move `extra`, so the rest of the file stays as it is,
                %% with the blank line that was above `extra`.
                class -> ["  one => 1\n", "\n"]
            end
        )
     || Side <- [instance, class],
        {Label, Edits} <- [
            {on_disk, []},
            {on_disk_and_patched, [{compile_source, Side, "extra", bare, "3"}]}
        ]
    ].

%%====================================================================
%% Classes that are not on disk yet (ADR 0082, "New-class flush")
%%====================================================================

%% `newClass:at:`, then edits, then one flush: the file holds the class as it is
%% live (BT-6912), laid out as `beamtalk fmt` does it: class-side methods first (BT-7486).
edits_of_an_unsaved_class_are_saved_with_it(Ctx) ->
    One = "  one => 1\n",
    [
        [
            [
                new_class_case(
                    Ctx,
                    {unsaved_modified, Door, Side, Form},
                    ["  make => 1\n", "\n", "  class make => 2\n"],
                    [{Door, Side, "make", Form, "3"}],
                    case Side of
                        instance -> ["  class make => 2\n", "\n", "  make => 3\n"];
                        class -> ["  class make => 3\n", "\n", "  make => 1\n"]
                    end
                ),
                new_class_case(
                    Ctx,
                    {unsaved_new, Door, Side, Form},
                    [One],
                    [{Door, Side, "build", Form, "4"}],
                    added(Side, One, "build => 4\n")
                )
            ]
         || {Door, Side, Form} <- doors()
        ],
        [
            new_class_case(Ctx, {unsaved, Label, Side}, Members, Edits, Expected)
         || Side <- [instance, class],
            Extra <- [["  ", side_prefix(Side), "extra => 2\n"]],
            {Label, Members, Edits, Expected} <- [
                {removed, [One, "\n", Extra], [{remove, Side, "extra"}], [One]},
                {patched_and_removed, [One, "\n", Extra],
                    [{compile_source, Side, "extra", bare, "3"}, {remove, Side, "extra"}], [One]},
                {added_and_removed, [One],
                    [{compile_source, Side, "more", bare, "3"}, {remove, Side, "more"}], [One]},
                {patched_twice, [Extra, "\n", One],
                    [
                        {compile_source, Side, "extra", bare, "33333"},
                        {compile_source, Side, "extra", bare, "4"}
                    ],
                    ["  ", side_prefix(Side), "extra => 4\n", "\n", One]},
                {several, [Extra, "\n", One],
                    [
                        {compile_source, instance, "one", bare, "11111"},
                        {compile_source, Side, "more", bare, "5"},
                        {remove, Side, "extra"}
                    ],
                    added(Side, "  one => 11111\n", "more => 5\n")}
            ]
        ]
    ].

%% `newClass:at:` usually gets a path relative to the project. The class and its
%% patches still go into one file.
unsaved_class_with_a_relative_path(#{project := Project, unique := U}) ->
    Class = "FlushRelative" ++ U,
    Path = filename:join(Project, Class ++ ".bt"),
    {ok, Cwd} = file:get_cwd(),
    ok = file:set_cwd(Project),
    try
        new_class(Class ++ ".bt", class_source(Class, ["  one => 1\n"])),
        save(compile_source, Class, instance, "one", "2"),
        save(compile_source, Class, class, "two", "3")
    after
        ok = file:set_cwd(Cwd)
    end,
    Files = lists:usort([
        beamtalk_workspace_changelog:entry_source_file(E)
     || E <- beamtalk_workspace_changelog:active_entries()
    ]),
    [
        ?_assertMatch([_], Files),
        check(
            "relative path",
            Class,
            Path,
            class_source(Class, ["  class two => 3\n", "\n", "  one => 2\n"])
        )
    ].

%% The project is reached through a link, as every project under the temporary directory
%% of macOS is. A new class and its patches go into one file and one module, whichever
%% name of the file `newClass:at:` gets.
unsaved_class_in_a_linked_project(#{project := Real, unique := U}) ->
    Link = Real ++ "-link",
    case file:make_symlink(Real, Link) of
        {error, Reason} ->
            %% Windows without the privilege to make links.
            {"no links here", ?_assertMatch({win32, _, _}, {element(1, os:type()), links, Reason})};
        ok ->
            try
                ok = filelib:ensure_path(filename:join(Real, "src")),
                ok = application:set_env(beamtalk_runtime, root_package, <<"linked">>),
                ok = beamtalk_test_proc:stop_registered(beamtalk_workspace_meta),
                {ok, _} = beamtalk_workspace_meta:start_link(#{
                    workspace_id => <<"linked">>,
                    project_path => list_to_binary(Link),
                    created_at => erlang:system_time(second)
                }),
                Names = [{"link", Link}, {"real", Real}, {"relative", ""}],
                [
                    linked_case(Label, Dir, Link, U)
                 || {Label, Dir} <- Names
                ] ++ [linked_load([Dir || {_, Dir} <- Names], Link, U)]
            after
                ok = application:unset_env(beamtalk_runtime, root_package),
                ok = beamtalk_test_fs:rm_rf(Link)
            end
    end.

%% A load of a file in a subdirectory of `src`, by each name of it, is one module (BT-7025).
linked_load(Dirs, Link, U) ->
    Class = "FlushLinkedLoad" ++ U,
    File = filename:join(["src", "sub", Class ++ ".bt"]),
    ok = filelib:ensure_dir(filename:join(Link, File)),
    ok = file:write_file(filename:join(Link, File), class_source(Class, ["  one => 1\n"])),
    {ok, Cwd} = file:get_cwd(),
    ok = file:set_cwd(Link),
    Modules =
        try
            [
                begin
                    {ok, _} = beamtalk_repl_loader_reload:reload_class_file(
                        filename:join([Dir || Dir =/= ""] ++ [File])
                    ),
                    beamtalk_object_class:module_name_safe(list_to_existing_atom(Class))
                end
             || Dir <- Dirs
            ]
        after
            ok = file:set_cwd(Cwd)
        end,
    {"load", [
        ?_assertMatch([_], lists:usort(Modules)),
        ?_assertMatch("bt@linked@sub@" ++ _, atom_to_list(hd(Modules)))
    ]}.

linked_case(Label, Dir, Link, U) ->
    Class = "FlushLinked" ++ Label ++ U,
    File = filename:join("src", Class ++ ".bt"),
    {ok, Cwd} = file:get_cwd(),
    %% The working directory answers the name without the link.
    ok = file:set_cwd(Link),
    try
        new_class(
            filename:join([Dir || Dir =/= ""] ++ [File]), class_source(Class, ["  one => 1\n"])
        )
    after
        ok = file:set_cwd(Cwd)
    end,
    Module = beamtalk_object_class:module_name_safe(
        list_to_existing_atom(Class)
    ),
    save(compile_source, Class, instance, "one", "2"),
    save(compile_source, Class, class, "two", "3"),
    Files = [
        beamtalk_workspace_changelog:entry_source_file(E)
     || E <- beamtalk_workspace_changelog:active_entries()
    ],
    [
        {
            Label ++ " file",
            ?_assertEqual([list_to_binary(filename:join(Link, File))], lists:usort(Files))
        },
        {Label ++ " module", ?_assertMatch("bt@linked@" ++ _, atom_to_list(Module))},
        check(
            Label,
            Class,
            filename:join(Link, File),
            class_source(Class, ["  class two => 3\n", "\n", "  one => 2\n"])
        )
    ].

%% A filter can select a patch and not the class it belongs to. There is no file
%% to splice into, so the patch waits, and the next flush writes it.
flush_that_leaves_out_an_unsaved_class(#{project := Project, unique := U}) ->
    Class = "FlushWaits" ++ U,
    Path = filename:join(Project, Class ++ ".bt"),
    new_class(Path, class_source(Class, ["  one => 1\n"])),
    save(compile_source, Class, instance, "one", "2"),
    {ok, Partial} = beamtalk_workspace_flush:flush(#{file => list_to_binary(Path)}),
    ClassName = list_to_binary(Class),
    [
        ?_assertMatch(#{flushed := 2, skipped := []}, Partial),
        begin
            Other = Class ++ "b",
            OtherPath = filename:join(Project, Other ++ ".bt"),
            new_class(OtherPath, class_source(Other, ["  one => 1\n"])),
            save(compile_source, Other, instance, "one", "2"),
            {ok, Waiting} = beamtalk_workspace_flush:flush_kinds([instance]),
            Exists = filelib:is_file(OtherPath),
            [
                ?_assertMatch(
                    #{flushed := 0, conflicts := [#{reason := <<"new_class_not_flushed">>}]},
                    Waiting
                ),
                ?_assertNot(Exists),
                begin
                    %% The other way round: the class first, its patch after.
                    {ok, First} = beamtalk_workspace_flush:flush('new-class'),
                    [
                        ?_assertMatch(#{flushed := 1, newClasses := 1}, First),
                        check(
                            "class first", Other, OtherPath, class_source(Other, ["  one => 2\n"])
                        )
                    ]
                end
            ]
        end,
        ?_assertEqual([], [
            E
         || E <- beamtalk_workspace_changelog:active_entries(),
            beamtalk_workspace_changelog:entry_class(E) =:= ClassName
        ])
    ].

%% Undoing an edit of an unsaved class goes back to the class as it was created.
undo_in_an_unsaved_class(#{project := Project, unique := U}) ->
    [
        begin
            Class = "FlushUndo" ++ atom_to_list(Side) ++ U,
            Path = filename:join(Project, Class ++ ".bt"),
            Source = class_source(Class, ["  ", side_prefix(Side), "one => 1\n"]),
            new_class(Path, Source),
            save(compile_source, Class, Side, "one", "2"),
            save(compile_source, Class, Side, "extra", "3"),
            [
                {ok, _} = beamtalk_workspace_interface_primitives:revert_method(
                    list_to_binary(Class), Selector, Side
                )
             || Selector <- [<<"one">>, <<"extra">>]
            ],
            check("undo " ++ atom_to_list(Side), Class, Path, Source)
        end
     || Side <- [instance, class]
    ].

%% A rename is applied only by a destructive flush, which needs the file.
rename_in_an_unsaved_class(#{project := Project, unique := U}) ->
    Class = "FlushRenameNew" ++ U,
    Path = filename:join(Project, Class ++ ".bt"),
    new_class(Path, class_source(Class, ["  one => 1\n"])),
    _ = beamtalk_selector_refactor:classRenameSelector(class_object(Class, instance), one, uno),
    flush(),
    {ok, #{conflicts := Conflicts}} = beamtalk_workspace_flush:flush_including_destructive(),
    [
        ?_assertEqual([], Conflicts),
        check("rename", Class, Path, class_source(Class, ["  uno => 1\n"]))
    ].

%% Nothing that stays pending is left out of the summary (ADR 0082, "`Workspace
%% flush` selection rule").
flush_reports_what_it_cannot_write(#{project := Project, unique := U}) ->
    Class = "FlushReports" ++ U,
    Path = filename:join(Project, Class ++ ".bt"),
    Source = class_source(Class, ["  one => 1\n"]),
    load(Path, Source),
    %% A whole class body typed at the prompt, with a new field, then a method that
    %% uses it. The class now comes from the prompt and not from the file, so
    %% neither can be written to it.
    eval(binary_to_list(class_source(Class, ["  field: size = 7\n", "\n", "  one => 1\n"]))),
    save(compile_source, Class, instance, "one", "self.size"),
    Answer = eval(Class ++ " new one"),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    Pending = [
        beamtalk_workspace_changelog:entry_seq(E)
     || E <- beamtalk_workspace_changelog:active_entries()
    ],
    Skipped = maps:get(skipped, Summary),
    ok = beamtalk_workspace_changelog:clear(),
    [
        ?_assertEqual(7, Answer),
        ?_assertEqual(Pending, [Seq || #{seq := Seq} <- Skipped]),
        ?_assertEqual(
            [<<"not flushable (dynamic)">>, <<"not flushable (dynamic)">>],
            [Reason || #{reason := Reason} <- Skipped]
        )
    ].

%% The newest entry of a method decides, also when it can't be written: writing an
%% older one would save a body that is not the live one.
older_patch_is_not_written_for_one_that_cannot_be(#{project := Project, unique := U}) ->
    Class = "FlushOlder" ++ U,
    Path = filename:join(Project, Class ++ ".bt"),
    Source = class_source(Class, ["  one => 1\n"]),
    load(Path, Source),
    save(compile_source, Class, instance, "one", "2"),
    %% The file is out of reach for one edit, as while an editor replaces it.
    ok = file:delete(Path),
    save(compile_source, Class, instance, "one", "3"),
    ok = file:write_file(Path, Source),
    {ok, Summary} = beamtalk_workspace_flush:flush(),
    {ok, After} = file:read_file(Path),
    %% The next edit can be written again, and settles all three.
    save(compile_source, Class, instance, "one", "4"),
    [
        ?_assertMatch(
            #{flushed := 0, skipped := [#{reason := <<"not flushable (disk_read_failed)">>}]},
            Summary
        ),
        ?_assertEqual(Source, After),
        check("written later", Class, Path, class_source(Class, ["  one => 4\n"]))
    ].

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

%% `edit_case/5` for text that is not all members of the class: `CLASS` stands for
%% the class's name.
file_case(#{project := Project, unique := U}, Label, Text, Edits, Expected) ->
    Class = "FlushFile" ++ U ++ "x" ++ integer_to_list(erlang:phash2(Label)),
    Path = filename:join(Project, Class ++ ".bt"),
    Named = fun(T) ->
        class_source(Class, string:replace(lists:flatten(T), "CLASS", Class, all))
    end,
    load(Path, Named(Text)),
    lists:foreach(fun(Edit) -> edit(Class, Edit) end, Edits),
    check(lists:flatten(io_lib:format("~0p", [Label])), Class, Path, Named(Expected)).

%% As `edit_case/5` for a class made with `newClass:at:` and never saved.
new_class_case(#{project := Project, unique := U}, Label, Members, Edits, Expected) ->
    Class = "FlushNew" ++ U ++ "x" ++ integer_to_list(erlang:phash2(Label)),
    Path = filename:join(Project, Class ++ ".bt"),
    new_class(Path, class_source(Class, Members)),
    lists:foreach(fun(Edit) -> edit(Class, Edit) end, Edits),
    Name = lists:flatten(io_lib:format("~0p", [Label])),
    Early = filelib:is_file(Path),
    [
        {Name ++ " not written early", ?_assertNot(Early)},
        check(Name, Class, Path, class_source(Class, Expected))
    ].

new_class(Path, Source) ->
    {ok, [_]} = beamtalk_repl_loader_newclass:new_class(Source, list_to_binary(Path)),
    ok.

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

%% The members of a formatted class with `Method` added to `Members`.
added(instance, Members, Method) -> [Members, "\n  ", Method];
added(class, Members, Method) -> ["  class ", Method, "\n", Members].

side_prefix(class) -> "class ";
side_prefix(instance) -> "".

edit(Class, {remove, Side, Selector}) ->
    remove(Class, Side, Selector);
edit(Class, {undo, Side, Selector}) ->
    {ok, _} = beamtalk_workspace_revert:revert_method(
        list_to_binary(Class), list_to_binary(Selector), Side
    ),
    ok;
edit(_Class, flush) ->
    flush();
edit(Class, {typed, Above, Side, Source}) ->
    eval(Above ++ receiver(Class, Side) ++ " >> " ++ Source);
edit(Class, {whole, Side, Selector, Source}) ->
    edit_shown(Class, Side, Selector, fun(_Shown) -> list_to_binary(Source) end);
edit(Class, {as_shown, Side, Selector, Old, New}) ->
    edit_shown(Class, Side, Selector, fun(Shown) ->
        [Before, After] = binary:split(Shown, list_to_binary("=> " ++ Old)),
        iolist_to_binary([Before, "=> ", New, After])
    end);
edit(Class, {source, Side, Selector, Source}) ->
    save(compile_source, Class, Side, Selector, Source);
edit(Class, {Door, Side, Selector, Form, Body}) ->
    save(Door, Class, Side, Selector, source(Form, Side, Selector, Body)).

%% What a method editor does: ask for the text, save the edited one with its version.
edit_shown(Class, Side, Selector, Edited) ->
    Request = #{
        <<"class">> => list_to_binary(Class),
        <<"selector">> => list_to_binary(Selector),
        <<"side">> => atom_to_binary(Side)
    },
    {value, #{<<"version">> := Version, <<"source">> := Shown}} =
        beamtalk_repl_ops_browse:handle_term(
            <<"browse-method-source">>, Request, undefined, self()
        ),
    save_op(Request#{<<"base_version">> => Version, <<"source">> => Edited(Shown)}).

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
    save_op(#{
        <<"class">> => list_to_binary(Class),
        <<"selector">> => list_to_binary(Selector),
        <<"source">> => list_to_binary(Source),
        <<"side">> => atom_to_binary(Side)
    }).

save_op(Request) ->
    {value, _} = beamtalk_repl_ops_edit:handle_term(
        <<"save-method">>, Request, undefined, self()
    ).

%% `removeSelector:` is the one way to remove a method; every surface sends it.
remove(Class, Side, Selector) ->
    Self = class_object(Class, Side),
    Self = beamtalk_class_refactor:classRemoveSelector(Self, list_to_atom(Selector)),
    ok.

other(instance) -> class;
other(class) -> instance.

receiver(Class, instance) -> Class;
receiver(Class, class) -> Class ++ " class".

class_object(Class, Side) ->
    Name = list_to_atom(Class),
    case Side of
        instance -> beamtalk_class_object:new(Name);
        class -> beamtalk_class_object:new_meta(Name)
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
    ClassName = list_to_atom(Class),
    ClassObject = beamtalk_class_registry:resolve_class_object(ClassName),
    #{
        instance => answers(
            beamtalk_message_dispatch:send(ClassObject, new, []),
            beamtalk_runtime_api:local_instance_methods(ClassName)
        ),
        class => answers(ClassObject, beamtalk_runtime_api:local_class_methods(ClassName))
    }.

answers(Receiver, Selectors) ->
    lists:sort([
        case lists:member($:, atom_to_list(Selector)) of
            true -> {Selector, keyword};
            false -> {Selector, beamtalk_message_dispatch:send(Receiver, Selector, [])}
        end
     || Selector <- Selectors
    ]).
